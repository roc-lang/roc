//! Keep the waiting activations of compiler-written recursion on a
//! heap-backed stack (design.md "Heap Frames").
//!
//! A derived parser, encoder, equality, hash or inspection calls itself once
//! per level of the value it follows. Lowering emits that recursion as
//! ordinary direct calls. This pass finds the cycles those calls form and
//! gives them a second form that uses constant native stack.
//!
//! Each procedure of such a cycle is cut at its calls into the cycle, into
//! **segments**. A segment runs from one cut to the next in its own native
//! frame. At a cut it writes the locals a later segment needs into the
//! activation's **record** on a `builtins.frame_stack`, writes the point to
//! resume at, and replaces its own frame with the callee's (design.md
//! "Frame-Replacing Calls"). A segment that finishes the procedure pops the
//! record and replaces its frame with the segment the caller's record names,
//! passing the result on.
//!
//! The procedure other code calls keeps its signature and runs its first
//! segment in its own native frame. Only when that segment reaches a cut does
//! it enter a frame stack, so a value with nothing nested in it costs
//! nothing.
//!
//! The pass runs after ARC and moves values as bytes: a record's slot holds
//! exactly what the local held, so every reference count, borrow and transfer
//! ARC placed means the same thing on both sides of a cut.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const invariant = base.invariant;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;
const CFStmt = LIR.CFStmt;
const CFStmtId = LIR.CFStmtId;
const ProcId = LIR.LirProcSpecId;
const BitSet = std.bit_set.DynamicBitSetUnmanaged;

/// Rewrite every cycle of compiler-written procedures that follows the
/// structure of a type. Returns how many cycles were rewritten.
pub fn run(gpa: Allocator, store: *LirStore, layouts: *layout_mod.Store) Allocator.Error!usize {
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const cycles = try findCycles(arena_state.allocator(), store);
    for (cycles) |members| {
        var cycle_arena = std.heap.ArenaAllocator.init(gpa);
        defer cycle_arena.deinit();
        try Cycle.rewrite(cycle_arena.allocator(), store, layouts, members);
    }
    return cycles.len;
}

/// The procedures of each cycle to rewrite: strongly connected through direct
/// calls between bodies the compiler or Builtin wrote, one of which follows
/// the structure of a type, with a call that must return to its caller.
fn findCycles(arena: Allocator, store: *const LirStore) Allocator.Error![]const []const ProcId {
    const proc_count = store.procSpecCount();
    var any_derived = false;
    for (0..proc_count) |index| {
        if (followsStructure(store.getProcSpecImmediate(procAt(index)))) any_derived = true;
    }
    if (!any_derived) return &.{};

    var edges = std.ArrayList([2]u32).empty;
    var visited = try BitSet.initEmpty(arena, store.cfStmtCount());
    var work = std.ArrayList(CFStmtId).empty;
    for (0..proc_count) |index| {
        const spec = store.getProcSpecImmediate(procAt(index));
        if (spec.origin == .program) continue;
        const body = spec.arcBody() orelse continue;
        try work.append(arena, body);
        while (work.pop()) |stmt_id| {
            if (visited.isSet(@backingInt(stmt_id))) continue;
            visited.set(@backingInt(stmt_id));
            switch (store.getCFStmtImmediate(stmt_id).*) {
                .assign_call => |call| {
                    const callee = store.getProcSpecImmediate(call.proc);
                    if (callee.origin != .program and callee.arcBody() != null) {
                        try edges.append(arena, .{ @intCast(index), @backingInt(call.proc) });
                    }
                },
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
            }
            try body_clone.appendSuccessors(store, &work, stmt_id, arena);
        }
    }

    // `edges` is grouped by caller, in caller order.
    const starts = try arena.alloc(u32, proc_count + 1);
    const targets = try arena.alloc(u32, edges.items.len);
    var edge: usize = 0;
    for (0..proc_count) |index| {
        starts[index] = @intCast(edge);
        while (edge < edges.items.len and edges.items[edge][0] == index) : (edge += 1) targets[edge] = edges.items[edge][1];
    }
    starts[proc_count] = @intCast(edge);
    const reversed = try collections.csr.transpose(arena, starts, targets);
    const components = try collections.scc.compute(arena, starts, targets, reversed.starts, reversed.targets);

    var cycles = std.ArrayList([]const ProcId).empty;
    for (0..components.count()) |component| {
        const nodes = components.membersOf(component);
        var derived = false;
        for (nodes) |node| derived = derived or followsStructure(store.getProcSpecImmediate(procAt(node)));
        if (!derived) continue;
        if (nodes.len == 1 and std.mem.findScalar(u32, targets[starts[nodes[0]]..starts[nodes[0] + 1]], nodes[0]) == null) continue;
        const members = try arena.alloc(ProcId, nodes.len);
        for (members, nodes) |*member, node| member.* = procAt(node);
        // Every procedure this pass adds is numbered after its cycle's, so
        // the order of the members decides their numbers.
        std.mem.sort(ProcId, members, {}, struct {
            fn lessThan(_: void, a: ProcId, b: ProcId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lessThan);
        try cycles.append(arena, members);
    }
    return cycles.items;
}

/// Whether the procedure's body follows the structure of a type: a derived
/// operation, or Builtin code one was substituted into.
fn followsStructure(spec: *const LIR.LirProcSpec) bool {
    return switch (spec.origin) {
        .program => false,
        .builtin => spec.shapes.structural_op,
        .derived => true,
    };
}

/// Origin of a statement that stands for no statement of `proc`'s source.
fn scaffoldOrigin(store: *const LirStore, proc: ProcId) LIR.StmtOrigin {
    return .{ .loc = store.procLoc(proc), .region = base.Region.zero(), .inline_scope = .none, .kind = .scaffold };
}

fn procAt(index: usize) ProcId {
    return @fromBackingInt(@as(u32, @intCast(index)));
}

/// One statement a segment can contain. Jumps and statements that end the
/// procedure are not nodes: every edge to one is resolved to where it leads.
const Node = struct {
    stmt: CFStmtId,
    /// Position among the locals of the procedure's calls into the cycle, for
    /// a node that is such a call.
    cut: collections.OptionalU32 = .none,
};

/// Where a control-flow edge leads.
const Edge = union(enum) {
    node: u32,
    /// A statement that ends the procedure.
    terminal: CFStmtId,
};

/// The first node of a segment, other than the procedure's entry.
const Head = struct {
    node: u32,
    /// The procedure that continues the activation there: after the call for
    /// a cut, and at the statement for a merge point of several segments.
    proc: ProcId,
    /// The resume point a cut writes; none for a merge point, which is only
    /// entered by the activation's own segments.
    resume_point: collections.OptionalU32,
};

/// One procedure of the cycle, cut into segments.
const Body = struct {
    source: ProcId,
    /// Takes the procedure's arguments and the frame stack; the first segment
    /// of an activation the cycle itself starts.
    entry: ProcId = undefined, // set once every member's segments are known
    nodes: []const Node,
    index_of: collections.DenseMap(CFStmtId, u32),
    /// The body of each join, whose first statement is not a jump, or the
    /// jump it starts with.
    joins: collections.DenseMap(LIR.JoinPointId, JoinInfo),
    /// The segment of each node, as a position in `heads` plus one; the
    /// entry's segment is zero.
    segment_of: []const u32,
    heads: []Head,
    /// The locals more than one segment mentions, ascending.
    shared: []const LocalId,
    /// For segment `s` and shared local `l`, at `s * shared.len + l`: whether
    /// the segment needs the local's value on entry, whether it assigns it,
    /// and whether it mentions it at all.
    live_in: BitSet,
    assigned: BitSet,
    mentioned: BitSet,
    /// The record's slot of each shared local that some later segment needs.
    slot_of: []const collections.OptionalU32,
    /// `Ptr` to the record, and to each slot.
    record_ptr: layout_mod.Idx,
    slot_ptrs: []const layout_mod.Idx,
    frame_group: u32 = undefined, // set once every member's returns are known

    const JoinInfo = struct { stmt: CFStmtId, body: CFStmtId, order: u32 };

    fn liveIn(self: *const Body, segment: usize, shared: usize) bool {
        return self.live_in.isSet(segment * self.shared.len + shared);
    }

    fn assigns(self: *const Body, segment: usize, shared: usize) bool {
        return self.assigned.isSet(segment * self.shared.len + shared);
    }

    fn mentions(self: *const Body, segment: usize, shared: usize) bool {
        return self.mentioned.isSet(segment * self.shared.len + shared);
    }

    /// Follow jumps from `stmt`, the target of a control-flow edge.
    fn resolve(self: *const Body, store: *const LirStore, stmt: CFStmtId) Edge {
        var current = stmt;
        while (true) {
            switch (store.getCFStmtImmediate(current).*) {
                .jump => |jump| current = (self.joins.getPtrConst(jump.target) orelse
                    invariant("heap frames reached a jump to a join its procedure does not declare", .{})).body,
                .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => return .{ .terminal = current },
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .dyn, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join => return .{ .node = self.index_of.get(current).? },
            }
        }
    }

    /// The head an edge to `node` leaves the segment `segment` through, if it
    /// does.
    fn exitTo(self: *const Body, segment: u32, node: u32) ?u32 {
        const target = self.segment_of[node];
        if (target == 0) return null;
        const head = self.heads[target - 1];
        // A segment can loop back to its own first node.
        if (head.node == node) return target - 1;
        std.debug.assert(target == segment);
        return null;
    }
};

const Cycle = struct {
    arena: Allocator,
    store: *LirStore,
    layouts: *layout_mod.Store,
    bodies: []Body,
    /// The body of each member, by procedure.
    body_of: collections.DenseMapUnmanaged(ProcId, u32),
    /// The tail group of every procedure this pass adds for the cycle.
    group: LIR.TailGroupId,
    /// For each set of members that hand one another their result through
    /// frame-replacing calls, the procedure that resumes whoever waits for it.
    resumes: []ProcId,
    frames: LocalId,
    unit: LocalId,

    fn rewrite(arena: Allocator, store: *LirStore, layouts: *layout_mod.Store, members: []const ProcId) Allocator.Error!void {
        var self: Cycle = .{
            .arena = arena,
            .store = store,
            .layouts = layouts,
            .bodies = try arena.alloc(Body, members.len),
            .body_of = .{},
            .group = @fromBackingInt(@as(u32, @intCast(store.procSpecCount()))),
            .resumes = undefined, // set below, once the groups are known
            .frames = undefined, // set below, once the cycle is known to wait
            .unit = undefined, // set below, once the cycle is known to wait
        };
        for (members, 0..) |member, index| try self.body_of.put(arena, member, @intCast(index));

        // Members joined by a frame-replacing call return to the same waiting
        // activation, so one numbering of resume points covers them.
        var returns = try collections.DisjointSets.init(arena, members.len);
        var waits = false;
        for (members, self.bodies, 0..) |member, *body, index| {
            body.* = try self.analyze(member, &returns, @intCast(index));
            for (body.nodes) |node| waits = waits or node.cut != .none;
        }
        // A cycle whose every call replaces its caller's frame already runs
        // in constant stack.
        if (!waits) return;
        self.frames = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        self.unit = try store.addLocal(.{ .layout_idx = .zst });

        const groups = try arena.alloc(collections.OptionalU32, members.len);
        @memset(groups, .none);
        var group_results = std.ArrayList(layout_mod.Idx).empty;
        for (self.bodies, 0..) |*body, index| {
            const group = &groups[returns.find(@intCast(index))];
            if (group.* == .none) {
                group.* = .some(@intCast(group_results.items.len));
                try group_results.append(arena, store.getProcSpecImmediate(body.source).ret_layout);
            }
            body.frame_group = group.get().?;
        }

        // Every procedure is created before any body is built, so bodies can
        // name one another.
        for (self.bodies) |*body| {
            body.entry = try self.addProc(body.source, .entry, 0);
            for (body.heads, 0..) |*head, index| head.proc = try self.addProc(body.source, .segment, @intCast(index));
        }
        self.resumes = try arena.alloc(ProcId, group_results.items.len);
        const points = try arena.alloc(std.ArrayList(ProcId), group_results.items.len);
        for (self.resumes, points, 0..) |*resume_proc, *list, group| {
            const owner = for (self.bodies) |*body| {
                if (body.frame_group == group) break body.source;
            } else unreachable; // every group was created for a member
            resume_proc.* = try self.addProc(owner, .resume_waiting, 0);
            list.* = .empty;
        }
        for (self.bodies) |*body| {
            for (body.heads) |*head| {
                if (body.nodes[head.node].cut == .none) continue;
                const callee = store.getCFStmtImmediate(body.nodes[head.node].stmt).assign_call.proc;
                const list = &points[self.bodies[self.body_of.get(callee).?].frame_group];
                try list.append(arena, head.proc);
                // Zero is the bottom record's.
                head.resume_point = .some(@intCast(list.items.len));
            }
        }
        for (self.resumes, points, group_results.items) |resume_proc, list, result| {
            try self.buildResume(resume_proc, list.items, result);
        }
        for (self.bodies) |*body| {
            for (0..body.heads.len + 1) |segment| try self.buildSegment(body, @intCast(segment), .machine);
            try self.buildSegment(body, 0, .native);
        }
    }

    const Role = enum(u8) { entry, segment, resume_waiting, start };

    /// Add a procedure this pass derives from `source`'s body, without a body
    /// or arguments. All but a `start` belong to the cycle's tail group and
    /// return nothing: a result is handed to whoever waits for it.
    fn addProc(self: *Cycle, source: ProcId, role: Role, index: u32) Allocator.Error!ProcId {
        const store = self.store;
        const spec = store.getProcSpec(source);
        var key: [5]u8 = undefined;
        key[0] = @backingInt(role);
        std.mem.writeInt(u32, key[1..5], index, .little);
        const identity = spec.identity.derived("heap-frames", &key);
        const id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = identity,
            .code_key = if (spec.code_key) |code_key| (LIR.ProcIdentity{ .bytes = code_key }).derived("heap-frames-code", &identity.bytes).bytes else null,
            .args = .empty(),
            .ret_layout = if (role == .start) spec.ret_layout else .zst,
            .emission_unit = spec.emission_unit,
            .tail_group = if (role == .start) .none else .some(self.group),
            .shapes = spec.shapes.merged(.{ .switch_stmt = true, .struct_build = true }),
            .origin = spec.origin,
            .stack_probe = spec.stack_probe,
        }, store.procLoc(source));
        try store.copyProcDebugInfo(id, source);
        return id;
    }

    // -- Analysis --

    fn analyze(self: *Cycle, member: ProcId, returns: *collections.DisjointSets, member_index: u32) Allocator.Error!Body {
        const arena = self.arena;
        const store = self.store;
        const spec = store.getProcSpec(member);
        if (spec.abi != .roc) invariant("heap frames reached a direct call of a procedure without the Roc ABI", .{});

        var body: Body = .{
            .source = member,
            .nodes = &.{},
            .index_of = .init(arena),
            .joins = .init(arena),
            .segment_of = &.{},
            .heads = &.{},
            .shared = &.{},
            .live_in = .{},
            .assigned = .{},
            .mentioned = .{},
            .slot_of = &.{},
            .record_ptr = undefined, // set below, once the slots are known
            .slot_ptrs = &.{},
        };

        // Nodes in discovery order; a join is found before any jump to it,
        // which it encloses, so jumps resolve as they are found.
        var nodes = std.ArrayList(Node).empty;
        var raw_edges = std.ArrayList([2]u32).empty;
        var work = std.ArrayList(CFStmtId).empty;
        var targets = std.ArrayList(CFStmtId).empty;
        var cut_count: u32 = 0;
        try targets.append(arena, spec.arcBody().?);
        var from: u32 = 0;
        while (true) {
            for (targets.items) |target| {
                var current = target;
                const resolved = while (true) switch (store.getCFStmtImmediate(current).*) {
                    .jump => |jump| current = body.joins.get(jump.target).?.body,
                    .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => break null,
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .dyn, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join => break current,
                } else unreachable; // the loop leaves only through `break`
                const node_stmt = resolved orelse continue;
                const entry = try body.index_of.getOrPut(node_stmt);
                if (!entry.found_existing) {
                    entry.value_ptr.* = @intCast(nodes.items.len + 1);
                    var node: Node = .{ .stmt = node_stmt };
                    switch (store.getCFStmtImmediate(node_stmt).*) {
                        .assign_call => |call| if (self.body_of.get(call.proc)) |callee| {
                            if (store.stmtRowOrDefault(call.extra).frame_call == .ordinary) {
                                node.cut = .some(cut_count);
                                cut_count += 1;
                            } else {
                                returns.unite(member_index, callee);
                            }
                        },
                        .join => |join| try body.joins.put(join.id, .{ .stmt = node_stmt, .body = join.body, .order = undefined }), // set below from the reverse postorder
                        .init_uninitialized, .assign_ref, .assign_literal, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => {},
                    }
                    try nodes.append(arena, node);
                    try work.append(arena, node_stmt);
                }
                try raw_edges.append(arena, .{ from, body.index_of.get(node_stmt).? });
            }
            targets.clearRetainingCapacity();
            const next = work.pop() orelse break;
            from = body.index_of.get(next).?;
            try body_clone.appendSuccessorsInOrder(store, &targets, next, arena, .{ .switch_edges = .arms_only, .join_body = false });
        }
        // Node zero stands for the procedure's entry.
        try nodes.insert(arena, 0, .{ .stmt = spec.arcBody().? });
        body.nodes = nodes.items;
        const node_count = nodes.items.len;

        const succ = try groupEdges(arena, node_count, raw_edges.items, 0);
        const pred = try groupEdges(arena, node_count, raw_edges.items, 1);
        const order = try reversePostorder(arena, succ);
        for (order.nodes, 0..) |node, position| {
            const stmt = store.getCFStmtImmediate(body.nodes[node].stmt);
            if (node != 0 and stmt.* == .join) body.joins.getPtr(stmt.join.id).?.order = @intCast(position);
        }

        const is_head = try cutSegments(arena, body.nodes, pred, order);
        var heads = std.ArrayList(Head).empty;
        const segment_of = try arena.alloc(u32, node_count);
        for (order.nodes) |node| {
            if (node == 0) {
                segment_of[node] = 0;
            } else if (is_head.isSet(node)) {
                try heads.append(arena, .{ .node = node, .proc = undefined, .resume_point = .none }); // the procedure is added once every member is analyzed
                segment_of[node] = @intCast(heads.items.len);
            } else {
                segment_of[node] = segment_of[order.dominator[node]];
            }
        }
        body.heads = heads.items;
        body.segment_of = segment_of;

        try self.solveLocals(&body, succ, pred, order, spec.args);
        try self.layOutRecord(&body);
        return body;
    }

    /// Find what each segment needs from the segments before it.
    fn solveLocals(self: *Cycle, body: *Body, succ: Adjacency, pred: Adjacency, order: Order, args: LIR.LocalSpan) Allocator.Error!void {
        const arena = self.arena;
        const store = self.store;
        const segment_count = body.heads.len + 1;

        // A local only one segment mentions never leaves it.
        var first_segment = collections.DenseMap(LocalId, u32).init(arena);
        var shared_set = collections.DenseMap(LocalId, void).init(arena);
        const Sharing = struct {
            first: *collections.DenseMap(LocalId, u32),
            shared: *collections.DenseMap(LocalId, void),
            segment: u32,

            fn note(ctx: *@This(), local: LocalId) Allocator.Error!void {
                const entry = try ctx.first.getOrPut(local);
                if (!entry.found_existing) {
                    entry.value_ptr.* = ctx.segment;
                } else if (entry.value_ptr.* != ctx.segment) {
                    try ctx.shared.put(local, {});
                }
            }
        };
        var sharing: Sharing = .{ .first = &first_segment, .shared = &shared_set, .segment = 0 };
        const params = store.getLocalSpan(args);
        for (0..params.len) |index| try sharing.note(GuardedList.at(params, index));
        for (body.nodes, 0..) |node, index| {
            sharing.segment = body.segment_of[index];
            if (index != 0) {
                const stmt = store.getCFStmt(node.stmt);
                // A cut's arguments belong to the segments that reach it.
                if (node.cut == .none) try body_clone.tryForEachStmtRead(store, stmt, &sharing, Sharing.note);
                try body_clone.tryForEachStmtDef(store, stmt, &sharing, Sharing.note);
            }
            try self.forEachEdgeRead(body, @intCast(index), &sharing, Sharing.note);
        }
        const shared = try arena.alloc(LocalId, shared_set.count());
        var keys = shared_set.constKeyIterator();
        for (shared) |*local| local.* = keys.next().?;
        std.mem.sort(LocalId, shared, {}, body_clone.localIdLessThan);
        body.shared = shared;
        var shared_index = collections.DenseMap(LocalId, u32).init(arena);
        for (shared, 0..) |local, index| try shared_index.put(local, @intCast(index));

        body.live_in = try BitSet.initEmpty(arena, segment_count * shared.len);
        body.assigned = try BitSet.initEmpty(arena, segment_count * shared.len);
        body.mentioned = try BitSet.initEmpty(arena, segment_count * shared.len);
        if (shared.len == 0) return;

        // Liveness over straight-line runs of nodes.
        const starts_run = try arena.alloc(bool, body.nodes.len);
        for (starts_run, 0..) |*starts, node| {
            const sources = pred.of(@intCast(node));
            starts.* = node == 0 or sources.len != 1 or succ.of(sources[0]).len != 1 or
                (body.segment_of[node] != 0 and body.heads[body.segment_of[node] - 1].node == node);
        }
        const run_of = try arena.alloc(u32, body.nodes.len);
        var runs = std.ArrayList(u32).empty;
        for (order.nodes) |node| {
            if (!starts_run[node]) continue;
            run_of[node] = @intCast(runs.items.len);
            try runs.append(arena, node);
        }
        var needed = try BitSet.initEmpty(arena, runs.items.len * shared.len);
        var killed = try BitSet.initEmpty(arena, runs.items.len * shared.len);
        const run_end = try arena.alloc(u32, runs.items.len);
        const Facts = struct {
            index: *const collections.DenseMap(LocalId, u32),
            needed: *BitSet,
            killed: *BitSet,
            assigned: *BitSet,
            mentioned: *BitSet,
            run: usize,
            segment: usize,

            fn read(ctx: *@This(), local: LocalId) Allocator.Error!void {
                const at = ctx.index.get(local) orelse return;
                ctx.mentioned.set(ctx.segment + at);
                if (!ctx.killed.isSet(ctx.run + at)) ctx.needed.set(ctx.run + at);
            }

            fn write(ctx: *@This(), local: LocalId) Allocator.Error!void {
                const at = ctx.index.get(local) orelse return;
                ctx.mentioned.set(ctx.segment + at);
                ctx.assigned.set(ctx.segment + at);
                ctx.killed.set(ctx.run + at);
            }

            fn update(ctx: *@This(), local: LocalId) void {
                const at = ctx.index.get(local) orelse return;
                ctx.assigned.set(ctx.segment + at);
            }
        };
        for (runs.items, 0..) |first, run_index| {
            var facts: Facts = .{
                .index = &shared_index,
                .needed = &needed,
                .killed = &killed,
                .assigned = &body.assigned,
                .mentioned = &body.mentioned,
                .run = run_index * shared.len,
                .segment = body.segment_of[first] * shared.len,
            };
            var node = first;
            while (true) {
                if (node == 0) {
                    for (0..params.len) |index| try facts.write(GuardedList.at(store.getLocalSpan(args), index));
                } else {
                    const stmt = store.getCFStmt(body.nodes[node].stmt);
                    if (body.nodes[node].cut == .none) {
                        try body_clone.tryForEachStmtRead(store, stmt, &facts, Facts.read);
                        // A write through a local reads and changes it.
                        if (body_clone.definedTarget(stmt) == null) {
                            if (body_clone.writtenLocal(stmt)) |local| facts.update(local);
                        }
                    }
                    try body_clone.tryForEachStmtDef(store, stmt, &facts, Facts.write);
                }
                try self.forEachEdgeRead(body, node, &facts, Facts.read);
                const next = succ.of(node);
                if (next.len != 1 or starts_run[next[0]]) break;
                node = next[0];
            }
            run_end[run_index] = node;
        }

        var live = needed;
        var changed = true;
        while (changed) {
            changed = false;
            var position = runs.items.len;
            while (position != 0) {
                position -= 1;
                for (succ.of(run_end[position])) |next| {
                    const from = run_of[next] * shared.len;
                    const to = position * shared.len;
                    for (0..shared.len) |local| {
                        if (!live.isSet(from + local) or killed.isSet(to + local) or live.isSet(to + local)) continue;
                        live.set(to + local);
                        changed = true;
                    }
                }
            }
        }
        for (0..segment_count) |segment| {
            const first = if (segment == 0) 0 else body.heads[segment - 1].node;
            for (0..shared.len) |local| {
                if (live.isSet(run_of[first] * shared.len + local)) body.live_in.set(segment * shared.len + local);
            }
        }
    }

    /// Call `note` for every local read where control leaves `node` for the
    /// end of the procedure or for a cut: the operands of a statement that
    /// ends the procedure, and a cut's arguments.
    fn forEachEdgeRead(self: *Cycle, body: *const Body, node: u32, ctx: anytype, comptime note: fn (@TypeOf(ctx), LocalId) Allocator.Error!void) Allocator.Error!void {
        var targets = std.ArrayList(CFStmtId).empty;
        defer targets.deinit(self.arena);
        if (node == 0) {
            try targets.append(self.arena, body.nodes[0].stmt);
        } else {
            try body_clone.appendSuccessorsInOrder(self.store, &targets, body.nodes[node].stmt, self.arena, .{ .switch_edges = .arms_only, .join_body = false });
        }
        for (targets.items) |target| switch (body.resolve(self.store, target)) {
            .terminal => |stmt| try body_clone.tryForEachStmtRead(self.store, self.store.getCFStmt(stmt), ctx, note),
            .node => |next| if (body.nodes[next].cut != .none) {
                try body_clone.tryForEachStmtRead(self.store, self.store.getCFStmt(body.nodes[next].stmt), ctx, note);
            },
        };
    }

    /// Give every local a later segment needs a slot of the record.
    fn layOutRecord(self: *Cycle, body: *Body) Allocator.Error!void {
        const slot_of = try self.arena.alloc(collections.OptionalU32, body.shared.len);
        var fields = std.ArrayList(layout_mod.StructField).empty;
        var slot_ptrs = std.ArrayList(layout_mod.Idx).empty;
        for (body.shared, slot_of, 0..) |local, *slot, index| {
            slot.* = .none;
            const needed = for (1..body.heads.len + 1) |segment| {
                if (body.liveIn(segment, index)) break true;
            } else false;
            if (!needed) continue;
            const value = self.store.getLocal(local);
            if (value.dyn != null) invariant("heap frames reached a dynamic value that outlives a segment", .{});
            if (value.layout_idx == .zst) continue;
            slot.* = .some(@intCast(fields.items.len));
            try fields.append(self.arena, .{ .index = @intCast(fields.items.len), .layout = value.layout_idx });
            try slot_ptrs.append(self.arena, try self.layouts.insertPtr(value.layout_idx));
        }
        body.slot_of = slot_of;
        body.slot_ptrs = slot_ptrs.items;
        body.record_ptr = try self.layouts.insertPtr(try self.layouts.putStructFields(fields.items));
    }

    // -- Construction --

    /// Hand `value`, a member's result, to the waiting activation: the record
    /// on top of the frame stack.
    fn buildResume(self: *Cycle, proc: ProcId, points: []const ProcId, result: layout_mod.Idx) Allocator.Error!void {
        const store = self.store;
        const origin = scaffoldOrigin(store, proc);
        const value = try store.addLocal(.{ .layout_idx = result });
        const point = try store.addLocal(.{ .layout_idx = .u64 });

        const branches = try self.arena.alloc(LIR.CFSwitchBranch, points.len);
        for (points, branches, 1..) |segment, *branch, number| branch.* = .{
            .value = number,
            .body = try self.replaceFrame(segment, &.{ value, self.frames }, origin),
        };
        // The bottom record holds the address the whole walk's result goes
        // to.
        const cell_ptr = try self.layouts.insertPtr(result);
        const bottom = try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(try self.bottomRecord(result)) });
        const cell_slot = try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(cell_ptr) });
        const cell = try store.addLocal(.{ .layout_idx = cell_ptr });
        var chain: Chain = .{ .cycle = self, .origin = origin };
        try chain.lowLevel(bottom, .frame_top, &.{self.frames}, 0);
        try chain.lowLevel(cell_slot, .ptr_field, &.{bottom}, 0);
        try chain.lowLevel(cell, .ptr_load, &.{cell_slot}, 0);
        try chain.lowLevel(self.unit, .ptr_store, &.{ cell, value }, 0);
        try chain.lowLevel(self.unit, .frame_pop, &.{ self.frames, bottom }, 0);
        const done = try chain.finish(try self.returnUnit(origin));

        var entry: Chain = .{ .cycle = self, .origin = origin };
        try entry.lowLevel(point, .frame_resume, &.{self.frames}, 0);
        const first = try entry.finish(try store.addCFStmt(.{ .switch_stmt = .{
            .cond = point,
            .branches = try store.addCFSwitchBranches(branches),
            .default_branch = done,
        } }, origin));
        try self.setBody(proc, &.{ value, self.frames }, first, &.{});
    }

    fn bottomRecord(self: *Cycle, result: layout_mod.Idx) Allocator.Error!layout_mod.Idx {
        return self.layouts.putStructFields(&.{.{ .index = 0, .layout = try self.layouts.insertPtr(result) }});
    }

    /// `callee(args)` in place of the running procedure's frame.
    fn replaceFrame(self: *Cycle, callee: ProcId, args: []const LocalId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        const store = self.store;
        return store.addCFStmt(.{ .assign_call = .{
            .target = self.unit,
            .proc = callee,
            .args = try store.addLocalSpan(args),
            .extra = try store.addOptionalStmtRow(LIR.CallExtra, .{ .frame_call = .forward }),
            .next = try store.addCFStmt(.{ .ret = .{ .value = self.unit } }, origin),
        } }, origin);
    }

    fn returnUnit(self: *Cycle, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(.{ .assign_struct = .{
            .target = self.unit,
            .fields = .empty(),
            .next = try self.store.addCFStmt(.{ .ret = .{ .value = self.unit } }, origin),
        } }, origin);
    }

    fn buildSegment(self: *Cycle, body: *Body, segment: u32, mode: Mode) Allocator.Error!void {
        var builder: SegmentBuilder = .{
            .cycle = self,
            .body = body,
            .segment = segment,
            .mode = mode,
            .record = try self.store.addLocal(.{ .layout_idx = body.record_ptr }),
            .stmts = .init(self.arena),
        };
        try builder.build();
    }

    /// Give `proc` its arguments and body, and the locals and joins the body
    /// mentions.
    fn setBody(self: *Cycle, proc: ProcId, args: []const LocalId, first: CFStmtId, joins: []const LIR.JoinPoint) Allocator.Error!void {
        const store = self.store;
        const Collect = struct {
            locals: std.ArrayList(LocalId) = .empty,
            seen: collections.DenseMap(LocalId, void),
            arena: Allocator,

            fn note(ctx: *@This(), local: LocalId) Allocator.Error!void {
                if ((try ctx.seen.getOrPut(local)).found_existing) return;
                try ctx.locals.append(ctx.arena, local);
            }
        };
        var collect: Collect = .{ .seen = .init(self.arena), .arena = self.arena };
        for (args) |arg| try collect.note(arg);
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, first, self.arena);
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            try body_clone.tryForEachStmtRead(store, stmt, &collect, Collect.note);
            try body_clone.tryForEachStmtDef(store, stmt, &collect, Collect.note);
        }
        std.mem.sort(LocalId, collect.locals.items, {}, body_clone.localIdLessThan);
        const args_span = try store.addLocalSpan(args);
        const frame_locals = try store.addLocalSpan(collect.locals.items);
        const join_points = try store.addJoinPointSpan(joins);
        const spec = store.getProcSpecPtr(proc);
        spec.args = args_span;
        spec.frame_locals = frame_locals;
        spec.join_points = join_points;
        spec.body = .some(first);
    }
};

const Mode = enum {
    /// Runs on the frame stack, in place of whoever called it.
    machine,
    /// The first segment of the procedure other code calls, in its own native
    /// frame and with no record yet.
    native,
};

/// Statements in execution order, linked once the last one's successor is
/// known.
const Chain = struct {
    cycle: *Cycle,
    origin: LIR.StmtOrigin,
    stmts: std.ArrayList(CFStmt) = .empty,

    fn append(self: *Chain, stmt: CFStmt) Allocator.Error!void {
        try self.stmts.append(self.cycle.arena, stmt);
    }

    fn lowLevel(self: *Chain, target: LocalId, op: LIR.LowLevel, args: []const LocalId, immediate: u32) Allocator.Error!void {
        const store = self.cycle.store;
        try self.append(.{
            .assign_low_level = .{
                .target = target,
                .op = op,
                .rc_effect = try store.addRcEffect(op.rcEffect()),
                .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .immediate = immediate }),
                .args = try store.addLocalSpan(args),
                .next = undefined, // `finish` links the chain
            },
        });
    }

    fn finish(self: *Chain, last: CFStmtId) Allocator.Error!CFStmtId {
        var next = last;
        while (self.stmts.pop()) |stmt| {
            var linked = stmt;
            body_clone.setLinearNext(&linked, next);
            next = try self.cycle.store.addCFStmt(linked, self.origin);
        }
        return next;
    }
};

/// Copies one segment into a procedure of its own.
const SegmentBuilder = struct {
    cycle: *Cycle,
    body: *Body,
    segment: u32,
    mode: Mode,
    /// The activation's record, in every segment but the first.
    record: LocalId,
    /// The copy of each statement already reached. A statement's copy exists
    /// before its contents do, so cycles close.
    stmts: collections.DenseMap(CFStmtId, CFStmtId),
    work: std.ArrayList(CFStmtId) = .empty,
    joins: std.ArrayList(LIR.JoinPoint) = .empty,

    fn hasRecord(self: *const SegmentBuilder) bool {
        return self.segment != 0;
    }

    fn build(self: *SegmentBuilder) Allocator.Error!void {
        const store = self.cycle.store;
        const arena = self.cycle.arena;
        const body = self.body;
        const spec = store.getProcSpec(body.source);
        const origin = scaffoldOrigin(store, body.source);

        var args = std.ArrayList(LocalId).empty;
        var first: CFStmtId = undefined; // set by both arms below
        if (self.segment == 0) {
            const params = store.getLocalSpan(spec.args);
            for (0..params.len) |index| try args.append(arena, GuardedList.at(params, index));
            first = try self.edge(body.nodes[0].stmt);
        } else {
            const head = body.heads[self.segment - 1];
            const node = body.nodes[head.node];
            if (node.cut != .none) {
                const call = store.getCFStmtImmediate(node.stmt).assign_call;
                try args.append(arena, call.target);
                first = try self.edge(call.next);
            } else {
                first = try self.startAt(node.stmt);
            }
        }
        if (self.mode == .machine) try args.append(arena, self.cycle.frames);
        try self.drain();
        first = try self.declareOuterJoins(first, origin);
        try self.drain();

        var chain: Chain = .{ .cycle = self.cycle, .origin = origin };
        if (self.hasRecord()) {
            try chain.lowLevel(self.record, .frame_top, &.{self.cycle.frames}, 0);
            for (body.shared, 0..) |local, index| {
                if (!body.liveIn(self.segment, index) or !body.mentions(self.segment, index)) continue;
                try self.loadSlot(&chain, local, body.slot_of[index].get());
            }
        } else {
            // A local with no value on some path to a cut that saves it.
            const live_base = self.segment * body.shared.len;
            for (body.shared, 0..) |local, index| {
                if (!body.live_in.isSet(live_base + index)) continue;
                try chain.append(.{ .init_uninitialized = .{ .target = local, .next = undefined } }); // `finish` links the chain
            }
        }
        first = try chain.finish(first);

        const proc = if (self.mode == .native)
            body.source
        else if (self.segment == 0)
            body.entry
        else
            body.heads[self.segment - 1].proc;
        try self.cycle.setBody(proc, args.items, first, self.joins.items);
    }

    fn loadSlot(self: *SegmentBuilder, chain: *Chain, local: LocalId, slot: ?u32) Allocator.Error!void {
        const index = slot orelse return chain.append(.{
            .assign_struct = .{
                .target = local,
                .fields = .empty(),
                .next = undefined, // `finish` links the chain
            },
        });
        try chain.lowLevel(local, .ptr_load, &.{try self.slotAddress(chain, self.record, index)}, 0);
    }

    /// The address of slot `index` of `record`.
    fn slotAddress(self: *SegmentBuilder, chain: *Chain, record: LocalId, index: u32) Allocator.Error!LocalId {
        const address = try self.cycle.store.addLocal(.{ .layout_idx = self.body.slot_ptrs[index] });
        try chain.lowLevel(address, .ptr_field, &.{record}, index);
        return address;
    }

    /// Whether `join`, whose statement is in this procedure, is declared by
    /// the copy of this segment: the segment its body lies in declares it.
    fn declares(self: *const SegmentBuilder, body_stmt: CFStmtId) bool {
        const node = self.body.index_of.get(body_stmt) orelse return false;
        return self.body.segment_of[node] == self.segment and self.body.exitTo(self.segment, node) == null;
    }

    /// Declare the joins this segment jumps to whose statements lie in an
    /// earlier segment, around the segment's first statement. Every one of
    /// them encloses the whole segment, so their nesting is their order.
    fn declareOuterJoins(self: *SegmentBuilder, start: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        const body = self.body;
        if (self.segment == 0) return start;
        var outer = std.ArrayList(Body.JoinInfo).empty;
        var joins = body.joins.constIterator();
        while (joins.next()) |entry| {
            const info = entry.value;
            if (body.segment_of[body.index_of.get(info.stmt).?] == self.segment) continue;
            if (self.declares(info.body)) try outer.append(self.cycle.arena, info);
        }
        std.mem.sort(Body.JoinInfo, outer.items, {}, struct {
            fn lessThan(_: void, a: Body.JoinInfo, b: Body.JoinInfo) bool {
                return a.order > b.order;
            }
        }.lessThan);
        var first = start;
        for (outer.items) |info| {
            const join = self.cycle.store.getCFStmt(info.stmt).join;
            const join_body = try self.copyOf(info.body);
            try self.joins.append(self.cycle.arena, .{ .id = join.id, .params = join.params, .body = join_body });
            first = try self.cycle.store.addCFStmt(.{ .join = .{
                .id = join.id,
                .params = join.params,
                .extra = join.extra,
                .body = join_body,
                .remainder = first,
            } }, origin);
        }
        return first;
    }

    /// The segment's own first statement. Only the segment's entry leads
    /// there: a path of the segment that comes back to it leaves the segment.
    fn startAt(self: *SegmentBuilder, stmt: CFStmtId) Allocator.Error!CFStmtId {
        const store = self.cycle.store;
        switch (store.getCFStmt(stmt)) {
            .join => |join| if (!self.declares(join.body)) return self.edge(join.remainder),
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => {},
        }
        return store.addCFStmt(try self.copyContents(stmt), store.stmtOrigin(stmt));
    }

    /// The copy of node `stmt`, which this segment contains.
    fn copyOf(self: *SegmentBuilder, stmt: CFStmtId) Allocator.Error!CFStmtId {
        // A join this segment does not declare is only its remainder here.
        switch (self.cycle.store.getCFStmtImmediate(stmt).*) {
            .join => |join| if (!self.declares(join.body)) return self.edge(join.remainder),
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => {},
        }
        return self.reserve(stmt);
    }

    fn reserve(self: *SegmentBuilder, stmt: CFStmtId) Allocator.Error!CFStmtId {
        const entry = try self.stmts.getOrPut(stmt);
        if (!entry.found_existing) {
            entry.value_ptr.* = try self.cycle.store.addCFStmt(.runtime_error, self.cycle.store.stmtOrigin(stmt));
            try self.work.append(self.cycle.arena, stmt);
        }
        return entry.value_ptr.*;
    }

    /// The statement that does what the source's edge to `target` does.
    fn edge(self: *SegmentBuilder, target: CFStmtId) Allocator.Error!CFStmtId {
        const store = self.cycle.store;
        switch (self.body.resolve(store, target)) {
            // Copied like a node, so paths that end alike share one end.
            .terminal => |stmt| return self.reserve(stmt),
            .node => |node| {
                if (self.body.exitTo(self.segment, node) != null) return self.reserve(self.body.nodes[node].stmt);
                const is_jump = store.getCFStmtImmediate(target).* == .jump;
                if (!is_jump) return self.copyOf(target);
                // The last jump of a chain names the join that holds the node.
                var jump = target;
                while (true) {
                    const next = self.body.joins.getPtrConst(store.getCFStmtImmediate(jump).jump.target).?.body;
                    if (store.getCFStmtImmediate(next).* != .jump) break;
                    jump = next;
                }
                return store.addCFStmt(store.getCFStmt(jump), store.stmtOrigin(jump));
            },
        }
    }

    fn drain(self: *SegmentBuilder) Allocator.Error!void {
        const store = self.cycle.store;
        while (self.work.pop()) |source| {
            const contents = try self.contentsOf(source);
            try store.replaceCFStmt(self.stmts.get(source).?, contents, store.stmtOrigin(source));
        }
    }

    fn contentsOf(self: *SegmentBuilder, source: CFStmtId) Allocator.Error!CFStmt {
        if (self.body.index_of.get(source)) |node| {
            if (self.body.exitTo(self.segment, node)) |head| return self.exit(head, self.cycle.store.stmtOrigin(source));
        }
        return self.copyContents(source);
    }

    /// `source` with every successor replaced by what the edge to it does.
    fn copyContents(self: *SegmentBuilder, source: CFStmtId) Allocator.Error!CFStmt {
        const store = self.cycle.store;
        const arena = self.cycle.arena;
        const body = self.body;
        var stmt = store.getCFStmt(source);
        switch (stmt) {
            .ret => |ret| {
                if (self.mode == .native) return stmt;
                const origin = store.stmtOrigin(source);
                const resume_proc = self.cycle.resumes[body.frame_group];
                const finish = try self.cycle.replaceFrame(resume_proc, &.{ ret.value, self.cycle.frames }, origin);
                return self.takeStmt(try self.popRecord(finish, origin));
            },
            .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => return stmt,
            .jump => unreachable, // edges resolve jumps
            .join => |*join| {
                const join_body = try self.copyOf(join.body);
                try self.joins.append(arena, .{ .id = join.id, .params = join.params, .body = join_body });
                join.body = join_body;
                join.remainder = try self.edge(join.remainder);
                return stmt;
            },
            .switch_stmt => |*s| {
                const count = store.getCFSwitchBranches(s.branches).len;
                const branches = try arena.alloc(LIR.CFSwitchBranch, count);
                for (branches, 0..) |*branch, index| {
                    branch.* = GuardedList.at(store.getCFSwitchBranches(s.branches), index);
                    branch.body = try self.edge(branch.body);
                }
                s.branches = try store.addCFSwitchBranches(branches);
                s.default_branch = try self.edge(s.default_branch);
                s.continuation = if (s.continuation) |continuation| try self.continuationOf(continuation) else null;
                return stmt;
            },
            .switch_initialized_payload => |*s| {
                s.initialized_branch = try self.edge(s.initialized_branch);
                s.uninitialized_branch = try self.edge(s.uninitialized_branch);
                return stmt;
            },
            .str_match => |*s| {
                s.on_match = try self.edge(s.on_match);
                s.on_miss = try self.edge(s.on_miss);
                return stmt;
            },
            .str_match_set => |*s| {
                const count = store.getStrMatchArms(s.arms).len;
                const arms = try arena.alloc(LIR.StrMatchArm, count);
                for (arms, 0..) |*arm, index| {
                    arm.* = GuardedList.at(store.getStrMatchArms(s.arms), index);
                    arm.on_match = try self.edge(arm.on_match);
                }
                s.arms = try store.addStrMatchArms(arms);
                s.on_miss = try self.edge(s.on_miss);
                return stmt;
            },
            .assign_call => |*call| {
                call.tail_call = .none;
                if (self.mode == .native) {
                    call.next = try self.edge(call.next);
                    return stmt;
                }
                var extra = store.stmtRowOrDefault(call.extra);
                if (extra.frame_call != .ordinary) {
                    if (self.cycle.body_of.get(call.proc)) |callee| {
                        const args = store.getLocalSpan(call.args);
                        const passed = try arena.alloc(LocalId, args.len + 1);
                        for (passed[0..args.len], 0..) |*arg, index| arg.* = GuardedList.at(args, index);
                        passed[args.len] = self.cycle.frames;
                        const origin = store.stmtOrigin(source);
                        const replace = try self.cycle.replaceFrame(self.cycle.bodies[callee].entry, passed, origin);
                        return self.takeStmt(try self.popRecord(replace, origin));
                    }
                    // The callee returns to this segment, which hands its
                    // result to the waiting activation.
                    extra.frame_call = .ordinary;
                    call.extra = try store.addOptionalStmtRow(LIR.CallExtra, extra);
                }
                call.next = try self.edge(call.next);
                return stmt;
            },
            .assign_call_erased => |*call| {
                var data = store.stmtRow(call.data);
                call.next = try self.edge(call.next);
                if (self.mode == .native or !data.deferred) return stmt;
                // Nothing awaits this segment that could make a pending call,
                // so it makes the call itself, then drops the reference the
                // pending call would have owned.
                data.deferred = false;
                if (!data.reuse_closure) call.next = try store.addCFStmt(.{ .decref = .{
                    .value = data.closure,
                    .rc = try store.addRcHelperRef(LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = store.localLayout(data.closure) })),
                    .next = call.next,
                } }, store.stmtOrigin(source));
                call.data = try store.addStmtRow(LIR.ErasedCallData, data);
                return stmt;
            },
            .assign_low_level => |*s| {
                if (s.op == .ptr_alloca and self.addressOutlivesSegment(s.target)) invariant("heap frames reached a native frame cell that outlives a segment", .{});
                s.next = try self.edge(s.next);
                return stmt;
            },
            .dyn => invariant("heap frames reached a dynamic operation", .{}),
            inline .init_uninitialized, .assign_ref, .assign_literal, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |*s| {
                s.next = try self.edge(s.next);
                return stmt;
            },
        }
    }

    fn addressOutlivesSegment(self: *const SegmentBuilder, local: LocalId) bool {
        const index = std.sort.binarySearch(LocalId, self.body.shared, local, struct {
            fn order(wanted: LocalId, item: LocalId) std.math.Order {
                return std.math.order(@backingInt(wanted), @backingInt(item));
            }
        }.order) orelse return false;
        return self.body.slot_of[index] != .none;
    }

    /// The point `continuation`, where a switch's arms meet, if they still
    /// meet there in this copy.
    fn continuationOf(self: *SegmentBuilder, continuation: CFStmtId) Allocator.Error!?CFStmtId {
        const node = self.body.index_of.get(continuation) orelse return null;
        if (self.body.segment_of[node] != self.segment or self.body.exitTo(self.segment, node) != null) return null;
        return try self.copyOf(continuation);
    }

    /// The contents of `stmt`, a statement built only to become another's.
    fn takeStmt(self: *SegmentBuilder, stmt: CFStmtId) CFStmt {
        return self.cycle.store.getCFStmt(stmt);
    }

    /// Pop the activation's record, if it has one, then do `next`.
    fn popRecord(self: *SegmentBuilder, next: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        if (!self.hasRecord()) return next;
        var chain: Chain = .{ .cycle = self.cycle, .origin = origin };
        try chain.lowLevel(self.cycle.unit, .frame_pop, &.{ self.cycle.frames, self.record }, 0);
        return chain.finish(next);
    }

    /// Leave the segment for head `index`: save what the activation's later
    /// segments need, then run the callee or the next segment.
    fn exit(self: *SegmentBuilder, index: u32, origin: LIR.StmtOrigin) Allocator.Error!CFStmt {
        const cycle = self.cycle;
        const body = self.body;
        const head = body.heads[index];
        const target_segment = index + 1;
        var saved = std.ArrayList(u32).empty;
        for (0..body.shared.len) |shared| {
            if (body.liveIn(target_segment, shared) and body.assigns(self.segment, shared)) try saved.append(cycle.arena, @intCast(shared));
        }
        if (self.mode == .native) return self.takeStmt(try self.enterCycle(index, saved.items, origin));

        var chain: Chain = .{ .cycle = cycle, .origin = origin };
        try self.saveActivation(&chain, head, saved.items);
        const callee, const args = try self.calleeOf(head);
        return self.takeStmt(try chain.finish(try cycle.replaceFrame(callee, args, origin)));
    }

    fn saveActivation(self: *SegmentBuilder, chain: *Chain, head: Head, saved: []const u32) Allocator.Error!void {
        if (!self.hasRecord()) try chain.lowLevel(self.record, .frame_push, &.{self.cycle.frames}, 0);
        for (saved) |shared| {
            const slot = self.body.slot_of[shared].get() orelse continue;
            const address = try self.slotAddress(chain, self.record, slot);
            try chain.lowLevel(self.cycle.unit, .ptr_store, &.{ address, self.body.shared[shared] }, 0);
        }
        if (head.resume_point.get()) |point| try chain.lowLevel(self.cycle.unit, .frame_set_resume, &.{self.record}, point);
    }

    /// What runs when a segment is left for `head`, and its arguments.
    fn calleeOf(self: *SegmentBuilder, head: Head) Allocator.Error!struct { ProcId, []const LocalId } {
        const cycle = self.cycle;
        if (head.resume_point == .none) return .{ head.proc, try cycle.arena.dupe(LocalId, &.{cycle.frames}) };
        const call = cycle.store.getCFStmtImmediate(self.body.nodes[head.node].stmt).assign_call;
        const args = cycle.store.getLocalSpan(call.args);
        const passed = try cycle.arena.alloc(LocalId, args.len + 1);
        for (passed[0..args.len], 0..) |*arg, position| arg.* = GuardedList.at(args, position);
        passed[args.len] = cycle.frames;
        return .{ cycle.bodies[cycle.body_of.get(call.proc).?].entry, passed };
    }

    /// Leave the native first segment: call a procedure that owns a frame
    /// stack for the rest of the walk and returns the procedure's result.
    /// One native frame holds the stack's storage however many cuts the
    /// segment reaches.
    fn enterCycle(self: *SegmentBuilder, index: u32, saved: []const u32, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        const cycle = self.cycle;
        const store = cycle.store;
        const body = self.body;
        const head = body.heads[index];
        const result = store.getProcSpecImmediate(body.source).ret_layout;

        const callee, const args = try self.calleeOf(head);
        var params = std.ArrayList(LocalId).empty;
        for (saved) |shared| try params.append(cycle.arena, body.shared[shared]);
        for (args[0 .. args.len - 1]) |arg| try params.append(cycle.arena, arg);
        std.mem.sort(LocalId, params.items, {}, body_clone.localIdLessThan);
        params.shrinkRetainingCapacity(body_clone.uniqueSortedLocals(params.items));

        const start = try cycle.addProc(body.source, .start, index);
        const cell_ptr = try cycle.layouts.insertPtr(result);
        const cell = try store.addLocal(.{ .layout_idx = cell_ptr });
        const bottom = try store.addLocal(.{ .layout_idx = try cycle.layouts.insertPtr(try cycle.bottomRecord(result)) });
        const cell_slot = try store.addLocal(.{ .layout_idx = try cycle.layouts.insertPtr(cell_ptr) });
        const value = try store.addLocal(.{ .layout_idx = result });
        var chain: Chain = .{ .cycle = cycle, .origin = origin };
        try chain.lowLevel(cell, .ptr_alloca, &.{}, 0);
        try chain.lowLevel(cycle.frames, .frame_stack_enter, &.{}, 0);
        try chain.lowLevel(bottom, .frame_push, &.{cycle.frames}, 0);
        try chain.lowLevel(cell_slot, .ptr_field, &.{bottom}, 0);
        try chain.lowLevel(cycle.unit, .ptr_store, &.{ cell_slot, cell }, 0);
        try chain.lowLevel(cycle.unit, .frame_set_resume, &.{bottom}, 0);
        try self.saveActivation(&chain, head, saved);
        try chain.append(.{
            .assign_call = .{
                .target = cycle.unit,
                .proc = callee,
                .args = try store.addLocalSpan(args),
                .next = undefined, // `finish` links the chain
            },
        });
        try chain.lowLevel(cycle.unit, .frame_stack_leave, &.{cycle.frames}, 0);
        try chain.lowLevel(value, .ptr_load, &.{cell}, 0);
        const first = try chain.finish(try store.addCFStmt(.{ .ret = .{ .value = value } }, origin));
        try cycle.setBody(start, params.items, first, &.{});

        const returned = try store.addLocal(.{ .layout_idx = result });
        return store.addCFStmt(.{ .assign_call = .{
            .target = returned,
            .proc = start,
            .args = try store.addLocalSpan(params.items),
            .next = try store.addCFStmt(.{ .ret = .{ .value = returned } }, origin),
        } }, origin);
    }
};

// -- Graph helpers --

const Adjacency = struct {
    starts: []const u32,
    targets: []const u32,

    fn of(self: Adjacency, node: u32) []const u32 {
        return self.targets[self.starts[node]..self.starts[node + 1]];
    }
};

/// Group `edges` by their endpoint `key`, listing the other endpoints.
fn groupEdges(arena: Allocator, node_count: usize, edges: []const [2]u32, comptime key: usize) Allocator.Error!Adjacency {
    const starts = try arena.alloc(u32, node_count + 1);
    @memset(starts, 0);
    for (edges) |edge| starts[edge[key] + 1] += 1;
    for (1..starts.len) |index| starts[index] += starts[index - 1];
    const next = try arena.dupe(u32, starts[0..node_count]);
    const targets = try arena.alloc(u32, edges.len);
    for (edges) |edge| {
        targets[next[edge[key]]] = edge[1 - key];
        next[edge[key]] += 1;
    }
    return .{ .starts = starts, .targets = targets };
}

const Order = struct {
    /// Every node, in reverse postorder from node zero.
    nodes: []const u32,
    position: []const u32,
    /// The immediate dominator of each node; node zero's is itself.
    dominator: []u32,
};

fn reversePostorder(arena: Allocator, succ: Adjacency) Allocator.Error!Order {
    const node_count = succ.starts.len - 1;
    const Frame = struct { node: u32, next: u32 };
    var frames = std.ArrayList(Frame).empty;
    var seen = try BitSet.initEmpty(arena, node_count);
    const nodes = try arena.alloc(u32, node_count);
    var remaining = node_count;
    seen.set(0);
    try frames.append(arena, .{ .node = 0, .next = 0 });
    while (frames.items.len != 0) {
        const frame = &frames.items[frames.items.len - 1];
        const targets = succ.of(frame.node);
        if (frame.next < targets.len) {
            const target = targets[frame.next];
            frame.next += 1;
            if (seen.isSet(target)) continue;
            seen.set(target);
            try frames.append(arena, .{ .node = target, .next = 0 });
            continue;
        }
        remaining -= 1;
        nodes[remaining] = frame.node;
        _ = frames.pop();
    }
    std.debug.assert(remaining == 0);
    const position = try arena.alloc(u32, node_count);
    for (nodes, 0..) |node, index| position[node] = @intCast(index);
    return .{ .nodes = nodes, .position = position, .dominator = try arena.alloc(u32, node_count) };
}

/// Decide which nodes start a segment: every cut, and every node that two
/// segments reach. Fills in `order.dominator`.
fn cutSegments(arena: Allocator, nodes: []const Node, pred: Adjacency, order: Order) Allocator.Error!BitSet {
    const unset = std.math.maxInt(u32);
    const dominator = order.dominator;
    @memset(dominator, unset);
    dominator[0] = 0;
    var changed = true;
    while (changed) {
        changed = false;
        for (order.nodes[1..]) |node| {
            var nearest: u32 = unset;
            for (pred.of(node)) |source| {
                if (dominator[source] == unset) continue;
                if (nearest == unset) {
                    nearest = source;
                    continue;
                }
                var a = source;
                while (a != nearest) {
                    while (order.position[a] > order.position[nearest]) a = dominator[a];
                    while (order.position[nearest] > order.position[a]) nearest = dominator[nearest];
                }
            }
            if (dominator[node] != nearest) {
                dominator[node] = nearest;
                changed = true;
            }
        }
    }

    var is_head = try BitSet.initEmpty(arena, nodes.len);
    for (nodes, 0..) |node, index| {
        if (node.cut != .none) is_head.set(index);
    }
    // A node belongs to the nearest head that dominates it, unless some path
    // reaches it through another head first.
    const owner = try arena.alloc(u32, nodes.len);
    owner[0] = 0;
    changed = true;
    while (changed) {
        changed = false;
        for (order.nodes[1..]) |node| owner[node] = if (is_head.isSet(node)) node else owner[dominator[node]];
        for (order.nodes[1..]) |node| {
            if (is_head.isSet(node)) continue;
            for (pred.of(node)) |source| {
                if (owner[source] == owner[node]) continue;
                is_head.set(node);
                owner[node] = node;
                changed = true;
                break;
            }
        }
    }
    return is_head;
}

test {
    std.testing.refAllDecls(@This());
}
