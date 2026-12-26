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
//! Those segments are for deep values only. The procedure's own body stays
//! ordinary native recursion, as its **native form**, with one more parameter:
//! how many bytes of native frames may still wait. Each call into the cycle
//! passes that less the caller's own frame. When the caller's frame takes more
//! than that, the activation moves to a frame stack instead: a **leaving**
//! procedure of that call writes the activation's record, and the segments make
//! the call and do the rest of the activation. The procedure other code calls
//! keeps its id and signature and starts a native form with a fixed number of
//! bytes.
//!
//! The pass runs after ARC and moves values as bytes: a record's slot holds
//! exactly what the local held, so every reference count, borrow and transfer
//! ARC placed means the same thing on both sides of a cut.
//!
//! A dynamic local's bytes do not move at all. An activation on a frame stack
//! has its dynamic frame region there too, below its record, so each such
//! local has one address for the whole activation and a record saves that
//! address. The segments take the address of a dynamic
//! argument, and of the storage a dynamic result goes to, as ordinary
//! pointers. Anything else whose address outlives a segment is a slot of the
//! record: a closed value a dynamic parameter receives, a closed target a
//! dynamic result is written to, the bytes a view points into, a
//! `ptr_alloca` cell and a loop's step slot.

const std = @import("std");
const base = @import("base");
const builtins = @import("builtins");
const collections = @import("collections");
const layout_mod = @import("layout");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const OverflowFusion = @import("overflow_fusion.zig");
const invariant = base.invariant;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;
const CFStmt = LIR.CFStmt;
const CFStmtId = LIR.CFStmtId;
const ProcId = LIR.LirProcSpecId;
const CompilerCall = @import("arc.zig").CompilerCall;
const BitSet = std.bit_set.DynamicBitSetUnmanaged;

/// The native frames one walk of a cycle may have waiting before it continues
/// on a frame stack. A walk pays more per level beyond this, so it holds the
/// values programs commonly nest, such as a balanced tree of millions of
/// items, and it is a small share of the 8 MiB a main thread usually has.
const native_walk_bytes: u64 = 256 * 1024;

/// What a native frame takes besides its locals: the return address and saved
/// registers.
const frame_overhead_bytes: u64 = 64;

/// Rewrite every cycle of compiler-written procedures that follows the
/// structure of a type. `calls` holds every direct call between procedures
/// program source did not write, grouped by caller in procedure order
/// (`arc.InsertOptions.compiler_calls_out`). Returns how many cycles were
/// rewritten.
pub fn run(gpa: Allocator, store: *LirStore, layouts: *layout_mod.Store, calls: []const CompilerCall) Allocator.Error!usize {
    if (calls.len == 0) return 0;
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();
    const cycles = try findCycles(arena_state.allocator(), store, calls);
    for (cycles) |members| {
        var cycle_arena = std.heap.ArenaAllocator.init(gpa);
        defer cycle_arena.deinit();
        try Cycle.rewrite(cycle_arena.allocator(), store, layouts, members);
    }
    return cycles.len;
}

/// The procedures of each cycle to rewrite: strongly connected through direct
/// calls between bodies the compiler or Builtin wrote, one of which may follow
/// the structure of a type.
fn findCycles(arena: Allocator, store: *const LirStore, calls: []const CompilerCall) Allocator.Error![]const []const ProcId {
    const proc_count = store.procSpecCount();
    // A call to a procedure another object defines never comes back to a
    // cycle through a direct call.
    var edges = try std.ArrayList([2]u32).initCapacity(arena, calls.len);
    var any_structural = false;
    for (calls) |call| {
        const callee = store.getProcSpecImmediate(call.callee);
        if (callee.arcBody() == null) continue;
        any_structural = any_structural or callee.origin.followsStructure();
        edges.appendAssumeCapacity(.{ @backingInt(call.caller), @backingInt(call.callee) });
    }
    if (!any_structural) return &.{};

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
        var structural = false;
        for (nodes) |node| structural = structural or store.getProcSpecImmediate(procAt(node)).origin.followsStructure();
        if (!structural) continue;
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
    /// For a cut, the record's slot for each argument that is a closed value
    /// a dynamic parameter receives, and for a closed target a dynamic result
    /// is written to.
    arg_slots: []const SlotRef = &.{},
    result_slot: SlotRef = .none,
};

/// Where a value of the activation's record is.
const SlotRef = union(enum) {
    none,
    /// The value has no bytes.
    zero_sized,
    slot: u32,
};

/// A field of a shared local that a later segment reads, and its slot.
const SavedField = struct {
    index: u32,
    layout: layout_mod.Idx,
    slot: SlotRef,
};

/// One procedure of the cycle, cut into segments.
const Body = struct {
    source: ProcId,
    /// Takes the procedure's arguments and the frame stack; the first segment
    /// of an activation the cycle itself starts.
    entry: ProcId = undefined, // set once every member's segments are known
    /// The native form and the bytes one activation of it is counted as. Set
    /// for a cycle that has native forms.
    native: ProcId = undefined,
    native_bytes: u64 = undefined,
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
    /// The record's slot of each shared local that some later segment needs:
    /// of its value, or of a dynamic local's address.
    slot_of: []const collections.OptionalU32,
    /// For each shared local whose record holds some of its fields instead of
    /// its value, those fields; empty for the rest.
    fields_of: []const []const SavedField,
    /// In the segments that need such a local on entry: the slot each
    /// `assign_ref` of one of those fields reads, and `none` for an
    /// `assign_ref` that names the local again only for such reads.
    field_reads: collections.DenseMapUnmanaged(CFStmtId, SlotRef),
    /// The dynamic locals the procedure's `frame_alloc` places.
    region_locals: []const LocalId,
    /// The local holding the start of the region those take on the frame
    /// stack, and its slot, for a procedure that is cut.
    region: ?Region = null,
    /// The procedure's dynamic result local, and the parameter that brings
    /// its address to an activation on the frame stack.
    result: ?Result = null,
    /// The record's slot of each statement whose storage outlives its
    /// segment.
    pins: collections.DenseMapUnmanaged(CFStmtId, SlotRef),
    /// Whether the first segment has such a statement, and so needs its
    /// record from the start.
    pins_first: bool = false,
    /// `Ptr` to the record, and to each slot.
    record_ptr: layout_mod.Idx,
    slot_ptrs: []const layout_mod.Idx,
    frame_group: u32 = undefined, // set once every member's returns are known

    const JoinInfo = struct { stmt: CFStmtId, body: CFStmtId, order: u32 };
    const Region = struct { start: LocalId, slot: u32 };
    const Result = struct { local: LocalId, address: LocalId };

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
    /// The bytes of the largest frame among the members, as `nativeBytes`
    /// counts them.
    largest_native_bytes: u64 = 0,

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
        // The layout of the result each group hands to whoever waits, or null
        // when a dynamic result was written where it belongs.
        var group_results = std.ArrayList(?layout_mod.Idx).empty;
        for (self.bodies, 0..) |*body, index| {
            const group = &groups[returns.find(@intCast(index))];
            if (group.* == .none) {
                group.* = .some(@intCast(group_results.items.len));
                try group_results.append(arena, if (body.result == null) store.getProcSpecImmediate(body.source).ret_layout else null);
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
        // Segments copy the members' bodies, which the native forms then take.
        for (self.bodies) |*body| {
            for (0..body.heads.len + 1) |segment| try self.buildSegment(body, @intCast(segment));
        }
        const fits = for (self.bodies) |*body| {
            body.native_bytes = self.nativeBytes(body) orelse break false;
            self.largest_native_bytes = @max(self.largest_native_bytes, body.native_bytes);
        } else self.largest_native_bytes <= native_walk_bytes;
        if (!fits) {
            for (self.bodies) |*body| try self.buildDeep(body);
            return;
        }
        for (self.bodies) |*body| body.native = try self.addNative(body.source);
        for (self.bodies) |*body| {
            try self.buildNative(body);
            try self.buildStart(body);
        }
    }

    /// The bytes a native activation of `body` is counted as, or null if it
    /// has a dynamic frame region, whose size only the running program knows.
    /// A backend may give locals that are never live together the same bytes,
    /// so its frame can be smaller.
    fn nativeBytes(self: *const Cycle, body: *const Body) ?u64 {
        if (body.region_locals.len != 0) return null;
        var bytes = frame_overhead_bytes;
        const locals = self.store.getLocalSpan(self.store.getProcSpecImmediate(body.source).frame_locals);
        for (0..locals.len) |index| {
            const local = GuardedList.at(locals, index);
            const size = if (self.store.localDyn(local) != null)
                self.layouts.targetUsize().size()
            else
                self.layouts.layoutSize(self.layouts.getLayout(self.store.localLayout(local)));
            bytes += std.mem.alignForward(u64, size, 8);
        }
        return bytes;
    }

    const Role = enum(u8) { entry, segment, resume_waiting, native, leave };

    fn derivedIdentity(spec: *const LIR.LirProcSpec, role: Role, index: u32) struct { LIR.ProcIdentity, ?[32]u8 } {
        var key: [5]u8 = undefined;
        key[0] = @backingInt(role);
        std.mem.writeInt(u32, key[1..5], index, .little);
        const identity = spec.identity.derived("heap-frames", &key);
        return .{ identity, if (spec.code_key) |code_key| (LIR.ProcIdentity{ .bytes = code_key }).derived("heap-frames-code", &identity.bytes).bytes else null };
    }

    /// Add a procedure this pass derives from `source`'s body, without a body
    /// or arguments. All but a `leave` belong to the cycle's tail group and
    /// return nothing: a result is handed to whoever waits for it. A `leave`
    /// returns what `source` does, or nothing when that is dynamic and so was
    /// written where it belongs.
    fn addProc(self: *Cycle, source: ProcId, role: Role, index: u32) Allocator.Error!ProcId {
        const store = self.store;
        const spec = store.getProcSpec(source);
        const identity, const code_key = derivedIdentity(&spec, role, index);
        const leave = role == .leave;
        const id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = identity,
            .code_key = code_key,
            .args = .empty(),
            .ret_layout = if (leave and spec.dyn_result == .none) spec.ret_layout else .zst,
            .emission_unit = spec.emission_unit,
            .tail_group = if (leave) .none else .some(self.group),
            .shapes = spec.shapes.merged(.{ .switch_stmt = true, .struct_build = true, .carries_saved_locals = role != .resume_waiting, .rarely_called = leave }),
            .origin = spec.origin,
            .stack_probe = spec.stack_probe,
        }, store.procLoc(source));
        try store.copyProcDebugInfo(id, source);
        return id;
    }

    /// Add the native form of `source`: everything `source` is, under an
    /// identity of its own.
    fn addNative(self: *Cycle, source: ProcId) Allocator.Error!ProcId {
        const store = self.store;
        var spec = store.getProcSpec(source);
        spec.identity, spec.code_key = derivedIdentity(&spec, .native, 0);
        spec.name = store.freshSyntheticSymbol();
        spec.shapes = spec.shapes.merged(.{ .switch_stmt = true });
        const id = try store.addProcSpec(spec, store.procLoc(source));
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
            .fields_of = &.{},
            .field_reads = .empty,
            .region_locals = &.{},
            .pins = .empty,
            .record_ptr = undefined, // set below, once the slots are known
            .slot_ptrs = &.{},
        };
        if (spec.dyn_result.get()) |result| {
            body.result = .{ .local = result, .address = try store.addLocal(.{ .layout_idx = .opaque_ptr }) };
        }
        {
            var region_locals = std.ArrayList(LocalId).empty;
            const frame_locals = store.getLocalSpan(spec.frame_locals);
            for (0..frame_locals.len) |index| {
                const local = GuardedList.at(frame_locals, index);
                const dyn = store.localDyn(local) orelse continue;
                if (dyn.storage == .frame or dyn.storage == .frame_callable) try region_locals.append(arena, local);
            }
            body.region_locals = region_locals.items;
        }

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
                            switch (store.stmtRowOrDefault(call.extra).frame_call) {
                                // The bytes of a relocated argument are in
                                // the caller's region, so the caller waits.
                                .ordinary, .transfer, .relocate => {
                                    node.cut = .some(cut_count);
                                    cut_count += 1;
                                },
                                .forward => returns.unite(member_index, callee),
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

        var field_reads = std.ArrayList(FieldRead).empty;
        var read_whole = BitSet{};
        try self.solveLocals(&body, succ, pred, order, spec.args, &field_reads, &read_whole);
        try self.layOutRecord(&body, field_reads.items, read_whole);
        return body;
    }

    /// An `assign_ref` of one field of a closed shared local, or one that
    /// gives the local another name for such reads.
    const FieldRead = struct { shared: u32, segment: u32, stmt: CFStmtId };

    /// Find what each segment needs from the segments before it. Lists the
    /// reads of single fields of shared locals in `field_reads`, and records
    /// in `read_whole`, laid out as `body.live_in`, which locals each segment
    /// reads in any other way.
    fn solveLocals(self: *Cycle, body: *Body, succ: Adjacency, pred: Adjacency, order: Order, args: LIR.LocalSpan, field_reads: *std.ArrayList(FieldRead), read_whole: *BitSet) Allocator.Error!void {
        const arena = self.arena;
        const segment_count = body.heads.len + 1;

        // A local only one segment mentions never leaves it, unless a statement
        // reads it only if it has a value. The segment can then give it that
        // value, wait, and read it once it resumes at its own start.
        const Mentions = struct { first_segment: u32, writes: u32 = 0, read_whole: bool = false };
        const Alias = struct { name: LocalId, source: LocalId };
        var mentions = collections.DenseMap(LocalId, Mentions).init(arena);
        var shared_set = collections.DenseMap(LocalId, void).init(arena);
        var aliases = std.ArrayList(Alias).empty;
        const Sharing = struct {
            mentions: *collections.DenseMap(LocalId, Mentions),
            shared: *collections.DenseMap(LocalId, void),
            aliases: *std.ArrayList(Alias),
            arena: Allocator,
            segment: u32,

            fn mention(ctx: *@This(), local: LocalId) Allocator.Error!*Mentions {
                const entry = try ctx.mentions.getOrPut(local);
                if (!entry.found_existing) {
                    entry.value_ptr.* = .{ .first_segment = ctx.segment };
                } else if (entry.value_ptr.first_segment != ctx.segment) {
                    try ctx.shared.put(local, {});
                }
                return entry.value_ptr;
            }

            fn read(ctx: *@This(), local: LocalId) Allocator.Error!void {
                (try ctx.mention(local)).read_whole = true;
            }

            const update = read;

            fn write(ctx: *@This(), local: LocalId) Allocator.Error!void {
                (try ctx.mention(local)).writes += 1;
            }

            fn readField(ctx: *@This(), local: LocalId, _: CFStmtId) Allocator.Error!void {
                _ = try ctx.mention(local);
            }

            fn readAlias(ctx: *@This(), source: LocalId, name: LocalId, _: CFStmtId) Allocator.Error!void {
                _ = try ctx.mention(source);
                try ctx.aliases.append(ctx.arena, .{ .name = name, .source = source });
            }
        };
        for (body.nodes, 0..) |_, index| {
            var sharing: Sharing = .{ .mentions = &mentions, .shared = &shared_set, .aliases = &aliases, .arena = arena, .segment = body.segment_of[index] };
            try self.forEachUse(body, @intCast(index), args, &sharing);
            if (index == 0) continue;
            const stmt = self.store.getCFStmtImmediate(body.nodes[index].stmt);
            if (stmt.* == .switch_initialized_payload) try shared_set.put(stmt.switch_initialized_payload.payload, {});
            if (stmt.* == .decref_if_initialized) try shared_set.put(stmt.decref_if_initialized.value, {});
        }
        // The names one statement gives another local, whose every use reads a
        // field in the same segment: such a read is of the other local. The
        // use can be of a name given to the name. That one is later in the
        // list, since a node is found after every node that dominates it.
        var source_of = collections.DenseMap(LocalId, LocalId).init(arena);
        var remaining = aliases.items.len;
        while (remaining != 0) {
            remaining -= 1;
            const alias = aliases.items[remaining];
            const uses = mentions.get(alias.name).?;
            if (uses.writes == 1 and !uses.read_whole and !shared_set.contains(alias.name)) {
                try source_of.put(alias.name, alias.source);
            } else {
                mentions.getPtr(alias.source).?.read_whole = true;
            }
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
        read_whole.* = try BitSet.initEmpty(arena, segment_count * shared.len);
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
            read_whole: *BitSet,
            field_reads: *std.ArrayList(FieldRead),
            source_of: *const collections.DenseMap(LocalId, LocalId),
            arena: Allocator,
            run: usize,
            segment: usize,

            fn read(ctx: *@This(), local: LocalId) Allocator.Error!void {
                const at = ctx.index.get(local) orelse return;
                ctx.read_whole.set(ctx.segment + at);
                ctx.need(at);
            }

            fn readField(ctx: *@This(), local: LocalId, stmt: CFStmtId) Allocator.Error!void {
                try ctx.readThrough(local, stmt);
            }

            fn readAlias(ctx: *@This(), source: LocalId, name: LocalId, stmt: CFStmtId) Allocator.Error!void {
                if (ctx.source_of.contains(name)) try ctx.readThrough(source, stmt) else try ctx.read(source);
            }

            /// `stmt` needs only fields of what `name` names.
            fn readThrough(ctx: *@This(), name: LocalId, stmt: CFStmtId) Allocator.Error!void {
                var local = name;
                while (ctx.source_of.get(local)) |source| local = source;
                const at = ctx.index.get(local) orelse return;
                try ctx.field_reads.append(ctx.arena, .{ .shared = at, .segment = @intCast(ctx.segment / ctx.index.count()), .stmt = stmt });
                ctx.need(at);
            }

            fn need(ctx: *@This(), at: u32) void {
                ctx.mentioned.set(ctx.segment + at);
                if (!ctx.killed.isSet(ctx.run + at)) ctx.needed.set(ctx.run + at);
            }

            fn write(ctx: *@This(), local: LocalId) Allocator.Error!void {
                const at = ctx.index.get(local) orelse return;
                ctx.mentioned.set(ctx.segment + at);
                ctx.assigned.set(ctx.segment + at);
                ctx.killed.set(ctx.run + at);
            }

            fn update(ctx: *@This(), local: LocalId) Allocator.Error!void {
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
                .read_whole = read_whole,
                .field_reads = field_reads,
                .source_of = &source_of,
                .arena = arena,
                .run = run_index * shared.len,
                .segment = body.segment_of[first] * shared.len,
            };
            var node = first;
            while (true) {
                try self.forEachUse(body, node, args, &facts);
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

    /// Tell `uses` what node `index` reads and writes, reads first, then what
    /// is read where control leaves it.
    ///
    /// The value of a dynamic local here is the address of its bytes. It is
    /// written once: by the statement that places the region, on entry for a
    /// parameter or the result, or by the statement defining a view. A
    /// statement that writes the local's bytes reads its address.
    fn forEachUse(self: *Cycle, body: *const Body, index: u32, args: LIR.LocalSpan, uses: anytype) Allocator.Error!void {
        const store = self.store;
        const Visit = struct {
            store: *const LirStore,
            uses: @TypeOf(uses),

            fn read(ctx: *@This(), local: LocalId) Allocator.Error!void {
                try ctx.uses.read(local);
                try readDescription(ctx.store, local, ctx.uses);
            }

            fn write(ctx: *@This(), local: LocalId) Allocator.Error!void {
                const dyn = ctx.store.localDyn(local) orelse return ctx.uses.write(local);
                if (dyn.storage != .view) return ctx.read(local);
                try readDescription(ctx.store, local, ctx.uses);
                try ctx.uses.write(local);
            }
        };
        var visit: Visit = .{ .store = store, .uses = uses };
        const node = body.nodes[index];
        if (index == 0) {
            const params = store.getLocalSpan(args);
            for (0..params.len) |position| try uses.write(GuardedList.at(params, position));
            if (body.result) |result| try uses.write(result.local);
        } else if (node.cut != .none) {
            // A cut's arguments belong to the segments that reach it.
            const call = store.getCFStmtImmediate(node.stmt).assign_call;
            if (store.localDyn(call.target) == null) {
                try uses.write(call.target);
            } else if (store.getProcSpecImmediate(call.proc).dyn_result == .none) {
                try visit.read(call.target);
            }
        } else if (self.placesRegion(node.stmt)) {
            for (body.region_locals) |local| try readDescription(store, local, uses);
            for (body.region_locals) |local| try uses.write(local);
        } else {
            const stmt = store.getCFStmt(node.stmt);
            if (self.readsClosedStruct(stmt, .field)) {
                try uses.readField(stmt.assign_ref.op.source, node.stmt);
            } else if (self.readsClosedStruct(stmt, .local)) {
                try uses.readAlias(stmt.assign_ref.op.source, stmt.assign_ref.target, node.stmt);
            } else {
                try body_clone.tryForEachStmtRead(store, stmt, &visit, Visit.read);
            }
            // A write through a local reads and changes it.
            if (body_clone.definedTarget(stmt) == null) {
                if (body_clone.writtenLocal(stmt)) |local| try uses.update(local);
            }
            // A join writes nothing: the jumps' `set_local`s write the
            // parameters they give a value, which need not be all of them.
            if (stmt != .join) try body_clone.tryForEachStmtDef(store, stmt, &visit, Visit.write);
        }

        // The operands of a statement that ends the procedure, and a cut's
        // arguments, are read by the segments that lead there.
        var targets = std.ArrayList(CFStmtId).empty;
        defer targets.deinit(self.arena);
        if (index == 0) {
            try targets.append(self.arena, node.stmt);
        } else {
            try body_clone.appendSuccessorsInOrder(store, &targets, node.stmt, self.arena, .{ .switch_edges = .arms_only, .join_body = false });
        }
        for (targets.items) |target| switch (body.resolve(store, target)) {
            .terminal => |stmt_id| {
                const stmt = store.getCFStmt(stmt_id);
                try body_clone.tryForEachStmtRead(store, stmt, &visit, Visit.read);
                if (stmt == .ret) if (body.result) |result| try visit.read(result.local);
            },
            .node => |next| if (body.nodes[next].cut != .none) {
                const stmt = store.getCFStmt(body.nodes[next].stmt);
                try body_clone.tryForEachStmtRead(store, stmt, &visit, Visit.read);
                const call = stmt.assign_call;
                if (store.localDyn(call.target) != null and store.getProcSpecImmediate(call.proc).dyn_result != .none) try visit.read(call.target);
            },
        };
    }

    /// Whether `stmt` only copies a field of a closed struct, or, for `.local`,
    /// the struct.
    fn readsClosedStruct(self: *const Cycle, stmt: CFStmt, kind: LIR.RefOp.Kind) bool {
        if (stmt != .assign_ref) return false;
        const read = stmt.assign_ref;
        return read.op.kind == kind and read.extra == .none and
            self.store.localDyn(read.op.source) == null and self.store.localDyn(read.target) == null and
            self.layouts.getLayout(self.store.localLayout(read.op.source)).tag == .struct_;
    }

    /// Whether `stmt` is the `frame_alloc` of a procedure.
    fn placesRegion(self: *const Cycle, stmt_id: CFStmtId) bool {
        const stmt = self.store.getCFStmtImmediate(stmt_id);
        return stmt.* == .dyn and self.store.stmtRow(stmt.dyn.data) == .frame_alloc;
    }

    /// The record of an activation, as its slots are added.
    const RecordLayout = struct {
        cycle: *Cycle,
        fields: std.ArrayList(layout_mod.StructField) = .empty,
        slot_ptrs: std.ArrayList(layout_mod.Idx) = .empty,

        fn add(self: *RecordLayout, value: layout_mod.Idx) Allocator.Error!u32 {
            const index: u32 = @intCast(self.fields.items.len);
            try self.fields.append(self.cycle.arena, .{ .index = @intCast(index), .layout = value });
            try self.slot_ptrs.append(self.cycle.arena, try self.cycle.layouts.insertPtr(value));
            return index;
        }

        fn addValue(self: *RecordLayout, value: layout_mod.Idx) Allocator.Error!SlotRef {
            return if (value == .zst) .zero_sized else .{ .slot = try self.add(value) };
        }
    };

    /// The fields later segments read of closed shared local `index`, or null
    /// when the record holds the whole value: when some segment that needs the
    /// local uses it otherwise, or the fields are most of its bytes, which one
    /// copy of the whole moves with less code.
    fn fieldsToSave(self: *Cycle, body: *const Body, index: usize, reads: []const FieldRead, read_whole: BitSet) Allocator.Error!?[]SavedField {
        const store = self.store;
        if (reads.len == 0 or body.liveIn(0, index)) return null;
        for (1..body.heads.len + 1) |segment| {
            if (!body.liveIn(segment, index)) continue;
            if (body.assigns(segment, index) or read_whole.isSet(segment * body.shared.len + index)) return null;
        }
        var fields = std.ArrayList(SavedField).empty;
        var bytes: u64 = 0;
        for (reads) |read| {
            if (!body.liveIn(read.segment, index)) continue;
            const stmt = store.getCFStmtImmediate(read.stmt).assign_ref;
            if (stmt.op.kind == .local) continue;
            const field_layout = store.localLayout(stmt.target);
            if (savedField(fields.items, stmt.op.index, field_layout) != null) continue;
            try fields.append(self.arena, .{ .index = stmt.op.index, .layout = field_layout, .slot = undefined }); // set once the record has the field
            bytes += self.layouts.layoutSize(self.layouts.getLayout(field_layout));
        }
        if (fields.items.len == 0) return null;
        const whole = self.layouts.layoutSize(self.layouts.getLayout(store.localLayout(body.shared[index])));
        return if (2 * bytes <= whole) fields.items else null;
    }

    fn savedField(fields: []const SavedField, index: u32, value: layout_mod.Idx) ?*const SavedField {
        for (fields) |*field| if (field.index == index and field.layout == value) return field;
        return null;
    }

    /// Give every local a later segment needs, and everything else that
    /// outlives a segment, a slot of the record.
    fn layOutRecord(self: *Cycle, body: *Body, field_reads: []FieldRead, read_whole: BitSet) Allocator.Error!void {
        const store = self.store;
        const slot_of = try self.arena.alloc(collections.OptionalU32, body.shared.len);
        const fields_of = try self.arena.alloc([]const SavedField, body.shared.len);
        body.fields_of = fields_of;
        std.mem.sort(FieldRead, field_reads, {}, struct {
            fn lessThan(_: void, a: FieldRead, b: FieldRead) bool {
                return if (a.shared != b.shared) a.shared < b.shared else @backingInt(a.stmt) < @backingInt(b.stmt);
            }
        }.lessThan);
        var next_read: usize = 0;
        var record: RecordLayout = .{ .cycle = self };
        for (body.shared, slot_of, fields_of, 0..) |local, *slot, *saved_fields, index| {
            slot.* = .none;
            saved_fields.* = &.{};
            const first_read = next_read;
            while (next_read < field_reads.len and field_reads[next_read].shared == index) next_read += 1;
            const needed = for (1..body.heads.len + 1) |segment| {
                if (body.liveIn(segment, index)) break true;
            } else false;
            if (!needed) continue;
            if (try self.fieldsToSave(body, index, field_reads[first_read..next_read], read_whole)) |fields| {
                for (fields) |*field| field.slot = try record.addValue(field.layout);
                for (field_reads[first_read..next_read]) |read| {
                    if (!body.liveIn(read.segment, index)) continue;
                    const stmt = store.getCFStmtImmediate(read.stmt).assign_ref;
                    try body.field_reads.put(self.arena, read.stmt, if (stmt.op.kind == .local) .none else savedField(fields, stmt.op.index, store.localLayout(stmt.target)).?.slot);
                }
                saved_fields.* = fields;
                continue;
            }
            const value = store.getLocal(local);
            const saved = if (value.dyn != null) .opaque_ptr else value.layout_idx;
            if (saved == .zst) continue;
            slot.* = .some(try record.add(saved));
        }
        body.slot_of = slot_of;
        if (body.heads.len != 0) {
            if (body.region_locals.len != 0) {
                body.region = .{ .start = try store.addLocal(.{ .layout_idx = .opaque_ptr }), .slot = try record.add(.opaque_ptr) };
            }
            try self.addPins(body, &record);
            for (body.heads) |*head| {
                if (body.nodes[head.node].cut == .none) continue;
                const call = store.getCFStmtImmediate(body.nodes[head.node].stmt).assign_call;
                const callee = store.getProcSpecImmediate(call.proc).*;
                const args = try self.localsOf(call.args);
                const arg_slots = try self.arena.alloc(SlotRef, args.len);
                for (arg_slots, args, try self.localsOf(callee.args)) |*slot, arg, param| {
                    slot.* = if (store.localDyn(param) != null and store.localDyn(arg) == null)
                        try record.addValue(store.localLayout(arg))
                    else
                        .none;
                }
                head.arg_slots = arg_slots;
                if (callee.dyn_result != .none and store.localDyn(call.target) == null) {
                    head.result_slot = try record.addValue(store.localLayout(call.target));
                }
            }
        }
        body.slot_ptrs = record.slot_ptrs.items;
        body.record_ptr = try self.layouts.insertPtr(try self.layouts.putStructFields(record.fields.items));
    }

    /// Give each statement whose storage outlives its segment a slot. A
    /// `ptr_alloca` cell's address and a step slot can reach any later
    /// segment inside other values, so every one counts.
    fn addPins(self: *Cycle, body: *Body, record: *RecordLayout) Allocator.Error!void {
        const arena = self.arena;
        const store = self.store;
        const word_size = self.layouts.targetUsize().size();

        const ViewDef = struct { node: u32, base: LocalId, next: collections.OptionalU32 };
        var views = std.ArrayList(ViewDef).empty;
        var views_of = collections.DenseMap(LocalId, u32).init(arena);
        for (body.nodes[1..], 1..) |node, index| {
            if (node.cut != .none) continue;
            const stmt = store.getCFStmt(node.stmt);
            switch (stmt) {
                .assign_low_level => |assign| if (assign.op == .ptr_alloca) {
                    try self.pin(body, @intCast(index), try record.addValue(self.pointee(store.localLayout(assign.target))));
                },
                .dyn, .assign_ref => {
                    const target, const base_local = if (stmt == .assign_ref)
                        .{ stmt.assign_ref.target, stmt.assign_ref.op.source }
                    else switch (store.stmtRow(stmt.dyn.data)) {
                        .field_addr => |field| .{ stmt.dyn.target.?, field.base },
                        .tag_payload_addr => |payload| .{ stmt.dyn.target.?, payload.base },
                        .erased_slot => |slot| {
                            try self.pin(body, @intCast(index), .{ .slot = try record.add(try self.stepSlotLayout(word_size, slot.capacity)) });
                            continue;
                        },
                        // The other views are of heap storage.
                        .frame_alloc, .frame_region, .place, .address, .table_entry, .copy, .list_item_addr, .box_payload_addr, .tag_discriminant, .record, .record_update, .tag, .list, .box, .slot_alloc, .slot_store, .eq, .hash, .inspect, .call_erased, .closure, .view, .adapt => continue,
                    };
                    const dyn = store.localDyn(target) orelse continue;
                    if (dyn.storage != .view) continue;
                    const entry = try views_of.getOrPut(target);
                    try views.append(arena, .{ .node = @intCast(index), .base = base_local, .next = if (entry.found_existing) .some(entry.value_ptr.*) else .none });
                    entry.value_ptr.* = @intCast(views.items.len - 1);
                },
                .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
            }
        }
        if (views.items.len == 0) return;

        // A view whose address outlives its segment, and each view it was
        // read through, back to a closed value.
        var work = std.ArrayList(LocalId).empty;
        try work.appendSlice(arena, body.shared);
        for (body.heads) |head| {
            if (body.nodes[head.node].cut == .none) continue;
            try work.appendSlice(arena, try self.localsOf(store.getCFStmtImmediate(body.nodes[head.node].stmt).assign_call.args));
        }
        while (work.pop()) |local| {
            // Each view's definitions are followed once.
            const first = views_of.get(local) orelse continue;
            _ = views_of.remove(local);
            var next: collections.OptionalU32 = .some(first);
            while (next.get()) |position| {
                const view = views.items[position];
                next = view.next;
                if (store.localDyn(view.base) != null) {
                    try work.append(arena, view.base);
                    continue;
                }
                if (store.getCFStmtImmediate(body.nodes[view.node].stmt).* != .dyn) invariant("heap frames reached a view of a closed value that no descriptor describes", .{});
                try self.pin(body, view.node, try record.addValue(store.localLayout(view.base)));
            }
        }
    }

    fn pin(self: *Cycle, body: *Body, node: u32, slot: SlotRef) Allocator.Error!void {
        try body.pins.put(self.arena, body.nodes[node].stmt, slot);
        if (body.segment_of[node] == 0) body.pins_first = true;
    }

    /// Storage for a loop step slot, aligned as a payload is.
    fn stepSlotLayout(self: *Cycle, word_size: u32, capacity: u32) Allocator.Error!layout_mod.Idx {
        const unit = builtins.erased_callable.payload_alignment;
        const count = std.math.divCeil(u32, builtins.erased_callable.slotStorageSize(word_size, capacity), unit) catch unreachable; // the unit is a nonzero constant
        const fields = try self.arena.alloc(layout_mod.StructField, count);
        for (fields, 0..) |*field, index| field.* = .{ .index = @intCast(index), .layout = .u128 };
        return self.layouts.putStructFields(fields);
    }

    fn localsOf(self: *const Cycle, span: LIR.LocalSpan) Allocator.Error![]const LocalId {
        const stored = self.store.getLocalSpan(span);
        const locals = try self.arena.alloc(LocalId, stored.len);
        for (locals, 0..) |*local, index| local.* = GuardedList.at(stored, index);
        return locals;
    }

    fn pointee(self: *const Cycle, ptr: layout_mod.Idx) layout_mod.Idx {
        return self.layouts.getLayout(ptr).getIdx();
    }

    // -- Construction --

    /// Return to the waiting activation, the record on top of the frame
    /// stack, with the callee's result: a value of layout `result`, or
    /// nothing when a dynamic result was written where it belongs.
    fn buildResume(self: *Cycle, proc: ProcId, points: []const ProcId, result: ?layout_mod.Idx) Allocator.Error!void {
        const store = self.store;
        const origin = scaffoldOrigin(store, proc);
        const point = try store.addLocal(.{ .layout_idx = .u64 });
        const value: ?LocalId = if (result) |result_layout| try store.addLocal(.{ .layout_idx = result_layout }) else null;
        const both: [2]LocalId = .{ value orelse self.frames, self.frames };
        const args: []const LocalId = if (value == null) both[1..] else &both;

        const branches = try self.arena.alloc(LIR.CFSwitchBranch, points.len);
        for (points, branches, 1..) |segment, *branch, number| branch.* = .{
            .value = number,
            .body = try self.replaceFrame(segment, args, origin),
        };
        var chain: Chain = .{ .cycle = self, .origin = origin };
        if (value) |returned| {
            // The bottom record, which goes away with the frame stack, holds
            // the address the whole walk's result goes to.
            const bottom = try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(try self.bottomRecord(result)) });
            try chain.lowLevel(bottom, .frame_top, &.{self.frames}, 0);
            const cell_ptr = try self.layouts.insertPtr(result.?);
            const cell_slot = try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(cell_ptr) });
            const cell = try store.addLocal(.{ .layout_idx = cell_ptr });
            try chain.lowLevel(cell_slot, .ptr_field, &.{bottom}, 0);
            try chain.lowLevel(cell, .ptr_load, &.{cell_slot}, 0);
            try chain.lowLevel(self.unit, .ptr_store, &.{ cell, returned }, 0);
        }
        const done = try chain.finish(try self.returnUnit(origin));

        var entry: Chain = .{ .cycle = self, .origin = origin };
        try entry.lowLevel(point, .frame_resume, &.{self.frames}, 0);
        const first = try entry.finish(try store.addCFStmt(.{ .switch_stmt = .{
            .cond = point,
            .branches = try store.addCFSwitchBranches(branches),
            .default_branch = done,
        } }, origin));
        try self.setBody(proc, args, first, &.{}, &.{});
    }

    fn bottomRecord(self: *Cycle, result: ?layout_mod.Idx) Allocator.Error!layout_mod.Idx {
        const value = result orelse return self.layouts.putStructFields(&.{});
        return self.layouts.putStructFields(&.{.{ .index = 0, .layout = try self.layouts.insertPtr(value) }});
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

    /// Give a member's native form the member's own statements, calling the
    /// native forms of the cycle.
    ///
    /// Every native activation has room for the cycle's largest frame, which
    /// the number it gets leaves out. A call that waits passes on what its own
    /// frame does not take, and when its frame takes more than there is, the
    /// activation leaves the native stack. So one subtraction both checks and
    /// makes the callee's number. The caller checks, so an activation that
    /// calls nothing checks nothing, and leaving ends the native form, so
    /// nothing on its other paths has to survive a second call.
    fn buildNative(self: *Cycle, body: *Body) Allocator.Error!void {
        const store = self.store;
        const spec = store.getProcSpec(body.source);
        const room = try store.addLocal(.{ .layout_idx = .u64 });
        for (body.nodes[1..], 1..) |node, index| {
            const stmt = store.getCFStmt(node.stmt);
            if (stmt != .assign_call) continue;
            const callee = &self.bodies[self.body_of.get(stmt.assign_call.proc) orelse continue];
            const origin = store.stmtOrigin(node.stmt);
            var native = stmt;
            native.assign_call.proc = callee.native;
            if (store.stmtRowOrDefault(stmt.assign_call.extra).frame_call != .ordinary) {
                native.assign_call.args = try self.argsAnd(stmt.assign_call.args, room);
                try store.replaceCFStmt(node.stmt, native, origin);
                continue;
            }
            const own = try store.addLocal(.{ .layout_idx = .u64 });
            const less = try store.addLocal(.{ .layout_idx = .u64 });
            const exceeded = try store.addLocal(.{ .layout_idx = .bool });
            native.assign_call.args = try self.argsAnd(stmt.assign_call.args, less);
            const leave = try self.leaveNative(body, body.segment_of[index] - 1, origin);
            // A backend computes the predicate and the difference at once
            // (`OverflowFusion`).
            var wait: Chain = .{ .cycle = self, .origin = origin };
            try wait.lowLevel(less, .num_int_sub_proven_cannot_overflow, &.{ room, own }, 0);
            var chain: Chain = .{ .cycle = self, .origin = origin };
            try chain.literal(own, body.native_bytes);
            try chain.lowLevel(exceeded, .num_int_sub_overflows, &.{ room, own }, 0);
            const first = try chain.finish(try store.addCFStmt(.{ .switch_stmt = .{
                .cond = exceeded,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = try wait.finish(try store.addCFStmt(native, origin)) }}),
                .default_branch = leave,
                .default_is_cold = true,
            } }, origin));
            try store.replaceCFStmt(node.stmt, store.getCFStmt(first), origin);
        }

        var entry: Chain = .{ .cycle = self, .origin = scaffoldOrigin(store, body.source) };
        try self.startWithoutValues(body, &entry);
        const joins = store.getJoinPointSpan(spec.join_points);
        const kept = try self.arena.alloc(LIR.JoinPoint, joins.len);
        for (kept, 0..) |*join, index| join.* = GuardedList.at(joins, index);
        try self.setBody(body.native, try self.localsOf(try self.argsAnd(spec.args, room)), try entry.finish(spec.arcBody().?), kept, &.{});
    }

    /// Declare the locals that have no value on some path to a cut that saves
    /// them.
    fn startWithoutValues(self: *Cycle, body: *const Body, chain: *Chain) Allocator.Error!void {
        for (body.shared, 0..) |local, index| {
            if (!body.liveIn(0, index)) continue;
            if (self.store.localDyn(local) != null) invariant("heap frames reached a dynamic local used before it has an address", .{});
            try chain.append(.{ .init_uninitialized = .{ .target = local, .next = undefined } }); // `finish` links the chain
        }
    }

    /// End an activation of `body`'s native form at the cut `head`: a
    /// procedure of the cut's own makes the call and does the rest of the
    /// activation on a frame stack, starting from the activation's record.
    fn leaveNative(self: *Cycle, body: *Body, head: u32, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        const store = self.store;
        const proc = try self.addProc(body.source, .leave, head);
        var builder: SegmentBuilder = .{
            .cycle = self,
            .body = body,
            .segment = 0,
            .record = try store.addLocal(.{ .layout_idx = body.record_ptr }),
            .stmts = .init(self.arena),
            .addresses = .init(self.arena),
        };

        // The native form reads what the procedure takes: every saved value,
        // and the call's own arguments. A dynamic value goes by address.
        var reads: Chain = .{ .cycle = self, .origin = origin };
        var saved = std.ArrayList(u32).empty;
        for (0..body.shared.len) |shared| {
            if (body.liveIn(head + 1, shared)) try saved.append(self.arena, @intCast(shared));
        }
        const call = store.getCFStmtImmediate(body.nodes[body.heads[head].node].stmt).assign_call;
        const saves = try builder.readSaved(&reads, saved.items);
        var passed = collections.DenseMap(LocalId, void).init(self.arena);
        for (saves) |save| try passed.put(save.value, {});
        for (try self.localsOf(call.args)) |arg| {
            try passed.put(if (store.localDyn(arg) == null) arg else try builder.addressOf(&reads, arg), {});
        }
        if (store.localDyn(call.target) != null and store.getProcSpecImmediate(call.proc).dyn_result != .none) {
            try passed.put(try builder.addressOf(&reads, call.target), {});
        }
        const params = try self.arena.alloc(LocalId, passed.count());
        var keys = passed.constKeyIterator();
        for (params) |*param| param.* = keys.next().?;
        std.mem.sort(LocalId, params, {}, body_clone.localIdLessThan);

        const scaffold = scaffoldOrigin(store, body.source);
        const result = self.closedResult(body);
        var chain: Chain = .{ .cycle = self, .origin = scaffold };
        const cell = try self.enterFrames(&chain, result);
        try chain.lowLevel(builder.record, .frame_push, &.{self.frames}, 0);
        try builder.writeRecord(&chain, body.heads[head], saves);
        const callee, const args = try builder.calleeOf(&chain, body.heads[head]);
        const first = try self.runFrames(&chain, callee, args, cell, scaffold, self.unit);
        try self.setBody(proc, params, first, &.{}, &.{});

        // A dynamic result is already where the caller wants it.
        const target = if (result) |result_layout| try store.addLocal(.{ .layout_idx = result_layout }) else self.unit;
        return reads.finish(try store.addCFStmt(.{ .assign_call = .{
            .target = target,
            .proc = proc,
            .args = try store.addLocalSpan(params),
            .next = try store.addCFStmt(.{ .ret = .{ .value = if (body.result) |own| own.local else target } }, origin),
        } }, origin));
    }

    /// Make the procedure other code calls start its native form.
    fn buildStart(self: *Cycle, body: *Body) Allocator.Error!void {
        const store = self.store;
        const origin = scaffoldOrigin(store, body.source);
        const room = try store.addLocal(.{ .layout_idx = .u64 });
        const args = store.getProcSpecImmediate(body.source).args;
        var chain: Chain = .{ .cycle = self, .origin = origin };
        try chain.literal(room, native_walk_bytes - self.largest_native_bytes);
        const target = if (body.result) |result| result.local else try store.addLocal(.{ .layout_idx = store.getProcSpecImmediate(body.source).ret_layout });
        const first = try chain.finish(try store.addCFStmt(.{ .assign_call = .{
            .target = target,
            .proc = body.native,
            .args = try self.argsAnd(args, room),
            .next = try store.addCFStmt(.{ .ret = .{ .value = target } }, origin),
        } }, origin));
        self.dropTailCalls(body.source);
        try self.setBody(body.source, try self.localsOf(args), first, &.{}, &.{});
    }

    /// The procedure other code calls makes none of its member's
    /// frame-replacing calls.
    fn dropTailCalls(self: *Cycle, source: ProcId) void {
        const spec = self.store.getProcSpecPtr(source);
        spec.tail_group = .none;
        spec.tail_carry = false;
        spec.tail_calls = .none;
    }

    /// `args` and then `last`.
    fn argsAnd(self: *Cycle, args: LIR.LocalSpan, last: LocalId) Allocator.Error!LIR.LocalSpan {
        const store = self.store;
        const locals = store.getLocalSpan(args);
        const all = try self.arena.alloc(LocalId, locals.len + 1);
        for (all[0..locals.len], 0..) |*local, index| local.* = GuardedList.at(locals, index);
        all[locals.len] = last;
        return store.addLocalSpan(all);
    }

    /// Make the procedure other code calls run the member's segments on a frame
    /// stack of its own.
    fn buildDeep(self: *Cycle, body: *Body) Allocator.Error!void {
        const store = self.store;
        const origin = scaffoldOrigin(store, body.source);
        const params = try self.localsOf(store.getProcSpecImmediate(body.source).args);
        var chain: Chain = .{ .cycle = self, .origin = origin };
        var passed = std.ArrayList(LocalId).empty;
        for (params) |param| {
            if (store.localDyn(param) == null) {
                try passed.append(self.arena, param);
                continue;
            }
            const address = try store.addLocal(.{ .layout_idx = .opaque_ptr });
            try chain.dyn(address, .{ .address = .{ .value = param } });
            try passed.append(self.arena, address);
        }
        if (body.result) |own| {
            try chain.dyn(own.address, .{ .address = .{ .value = own.local } });
            try passed.append(self.arena, own.address);
        }
        try passed.append(self.arena, self.frames);

        const cell = try self.enterFrames(&chain, self.closedResult(body));
        // A dynamic result is already where the caller wants it.
        const first = try self.runFrames(&chain, body.entry, passed.items, cell, origin, if (body.result) |own| own.local else self.unit);
        self.dropTailCalls(body.source);
        try self.setBody(body.source, params, first, &.{}, &.{});
    }

    /// The layout of a member's result, or null when it is dynamic.
    fn closedResult(self: *const Cycle, body: *const Body) ?layout_mod.Idx {
        return if (body.result == null) self.store.getProcSpecImmediate(body.source).ret_layout else null;
    }

    /// Start a frame stack in `chain`, with the bottom record that ends a walk
    /// whose result has layout `result`. Returns the cell that result goes to,
    /// unless it is dynamic.
    fn enterFrames(self: *Cycle, chain: *Chain, result: ?layout_mod.Idx) Allocator.Error!?LocalId {
        const store = self.store;
        const bottom = try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(try self.bottomRecord(result)) });
        const cell: ?LocalId = if (result) |result_layout| try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(result_layout) }) else null;
        if (cell) |own| try chain.lowLevel(own, .ptr_alloca, &.{}, 0);
        try chain.lowLevel(self.frames, .frame_stack_enter, &.{}, 0);
        try chain.lowLevel(bottom, .frame_push, &.{self.frames}, 0);
        if (cell) |own| {
            const cell_slot = try store.addLocal(.{ .layout_idx = try self.layouts.insertPtr(store.localLayout(own)) });
            try chain.lowLevel(cell_slot, .ptr_field, &.{bottom}, 0);
            try chain.lowLevel(self.unit, .ptr_store, &.{ cell_slot, own }, 0);
        }
        try chain.lowLevel(self.unit, .frame_set_resume, &.{bottom}, 0);
        return cell;
    }

    /// Finish `chain`, which started a frame stack: run `callee(args)` on it,
    /// end it, and return what `cell` then holds, or `otherwise` without one.
    fn runFrames(self: *Cycle, chain: *Chain, callee: ProcId, args: []const LocalId, cell: ?LocalId, origin: LIR.StmtOrigin, otherwise: LocalId) Allocator.Error!CFStmtId {
        const store = self.store;
        try chain.append(.{
            .assign_call = .{
                .target = self.unit,
                .proc = callee,
                .args = try store.addLocalSpan(args),
                .next = undefined, // `finish` links the chain
            },
        });
        try chain.lowLevel(self.unit, .frame_stack_leave, &.{self.frames}, 0);
        const returned = if (cell) |own| blk: {
            const value = try store.addLocal(.{ .layout_idx = self.pointee(store.localLayout(own)) });
            try chain.lowLevel(value, .ptr_load, &.{own}, 0);
            break :blk value;
        } else otherwise;
        return chain.finish(try store.addCFStmt(.{ .ret = .{ .value = returned } }, origin));
    }

    fn buildSegment(self: *Cycle, body: *Body, segment: u32) Allocator.Error!void {
        var builder: SegmentBuilder = .{
            .cycle = self,
            .body = body,
            .segment = segment,
            .record = try self.store.addLocal(.{ .layout_idx = body.record_ptr }),
            .stmts = .init(self.arena),
        };
        try builder.build();
    }

    /// Give `proc` its arguments and body, and the locals and joins the body
    /// mentions, `region_locals` among them: the locals a region the body
    /// allocates has room for.
    fn setBody(self: *Cycle, proc: ProcId, args: []const LocalId, first: CFStmtId, joins: []const LIR.JoinPoint, region_locals: []const LocalId) Allocator.Error!void {
        const store = self.store;
        const Collect = struct {
            locals: std.ArrayList(LocalId) = .empty,
            seen: collections.DenseMap(LocalId, void),
            arena: Allocator,
            store: *const LirStore,

            fn note(ctx: *@This(), local: LocalId) Allocator.Error!void {
                if (try ctx.add(local)) try readDescription(ctx.store, local, ctx);
            }

            /// What describes a dynamic local is a closed local.
            fn read(ctx: *@This(), local: LocalId) Allocator.Error!void {
                _ = try ctx.add(local);
            }

            fn add(ctx: *@This(), local: LocalId) Allocator.Error!bool {
                if ((try ctx.seen.getOrPut(local)).found_existing) return false;
                try ctx.locals.append(ctx.arena, local);
                return true;
            }
        };
        var collect: Collect = .{ .seen = .init(self.arena), .arena = self.arena, .store = store };
        for (args) |arg| try collect.note(arg);
        for (region_locals) |local| try collect.note(local);
        if (store.getProcSpecImmediate(proc).dyn_result.get()) |result| try collect.note(result);
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, first, self.arena);
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            try body_clone.tryForEachStmtRead(store, stmt, &collect, Collect.note);
            try body_clone.tryForEachStmtDef(store, stmt, &collect, Collect.note);
        }
        std.mem.sort(LocalId, collect.locals.items, {}, body_clone.localIdLessThan);
        const args_span = try store.addLocalSpan(args);
        const frame_locals = try store.addLocalSpan(collect.locals.items);
        const sorted_joins = try self.arena.dupe(LIR.JoinPoint, joins);
        std.mem.sort(LIR.JoinPoint, sorted_joins, {}, struct {
            fn lessThan(_: void, a: LIR.JoinPoint, b: LIR.JoinPoint) bool {
                return @backingInt(a.id) < @backingInt(b.id);
            }
        }.lessThan);
        const join_points = try store.addJoinPointSpan(sorted_joins);
        const spec = store.getProcSpecPtr(proc);
        spec.args = args_span;
        spec.frame_locals = frame_locals;
        spec.join_points = join_points;
        spec.body = .some(first);
    }
};

/// Read what a statement reads through dynamic `local` besides its bytes: its
/// descriptor, and an open row's record's field positions.
fn readDescription(store: *const LirStore, local: LocalId, uses: anytype) Allocator.Error!void {
    const dyn = store.localDyn(local) orelse return;
    try uses.read(dyn.desc);
    const product = store.getLocal(local).product;
    if (product == .none) return;
    const positions = store.getLocalSpan(store.stmtRow(product).positions);
    for (0..positions.len) |index| try uses.read(GuardedList.at(positions, index));
}

/// Statements in execution order, linked once the last one's successor is
/// known.
const Chain = struct {
    cycle: *Cycle,
    origin: LIR.StmtOrigin,
    stmts: std.ArrayList(CFStmt) = .empty,

    fn append(self: *Chain, stmt: CFStmt) Allocator.Error!void {
        try self.stmts.append(self.cycle.arena, stmt);
    }

    fn literal(self: *Chain, target: LocalId, value: u64) Allocator.Error!void {
        try self.append(.{
            .assign_literal = .{
                .target = target,
                .value = .{ .i64_literal = .{ .value = @intCast(value), .layout_idx = .u64 } },
                .next = undefined, // `finish` links the chain
            },
        });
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

    fn dyn(self: *Chain, target: ?LocalId, op: LIR.DynOp) Allocator.Error!void {
        try self.append(.{
            .dyn = .{
                .target = target,
                .data = try self.cycle.store.addStmtRow(LIR.DynOp, op),
                .next = undefined, // `finish` links the chain
            },
        });
    }

    /// `address` as an `opaque_ptr`.
    fn opaquePtr(self: *Chain, address: LocalId) Allocator.Error!LocalId {
        const result = try self.cycle.store.addLocal(.{ .layout_idx = .opaque_ptr });
        try self.lowLevel(result, .ptr_cast, &.{address}, 0);
        return result;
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

/// Copies one segment into a procedure of its own, or writes the record an
/// activation leaves the native stack with.
const SegmentBuilder = struct {
    cycle: *Cycle,
    body: *Body,
    segment: u32,
    /// The activation's record.
    record: LocalId,
    /// The copy of each statement already reached. A statement's copy exists
    /// before its contents do, so cycles close.
    stmts: collections.DenseMap(CFStmtId, CFStmtId),
    work: std.ArrayList(CFStmtId) = .empty,
    joins: std.ArrayList(LIR.JoinPoint) = .empty,
    /// The address of each dynamic local that has been taken, where one
    /// address serves every use.
    addresses: ?collections.DenseMap(LocalId, LocalId) = null,

    /// Whether the activation's record is on the frame stack throughout the
    /// segment. The first segment pushes it where it leaves, unless something
    /// in it needs a slot.
    fn hasRecord(self: *const SegmentBuilder) bool {
        return self.segment != 0 or self.body.pins_first;
    }

    fn build(self: *SegmentBuilder) Allocator.Error!void {
        const store = self.cycle.store;
        const arena = self.cycle.arena;
        const body = self.body;
        const spec = store.getProcSpec(body.source);
        const origin = scaffoldOrigin(store, body.source);

        var args = std.ArrayList(LocalId).empty;
        // What the segment does before its own statements.
        var chain: Chain = .{ .cycle = self.cycle, .origin = origin };
        var first: CFStmtId = undefined; // set by both arms below
        if (self.segment == 0) {
            for (try self.cycle.localsOf(spec.args)) |param| {
                if (store.localDyn(param) == null) {
                    try args.append(arena, param);
                } else {
                    const address = try store.addLocal(.{ .layout_idx = .opaque_ptr });
                    try args.append(arena, address);
                    try chain.dyn(param, .{ .place = .{ .address = address } });
                }
            }
            if (body.result) |result| {
                try args.append(arena, result.address);
                try chain.dyn(result.local, .{ .place = .{ .address = result.address } });
            }
            try self.cycle.startWithoutValues(body, &chain);
            // A region goes below the record, so the statement placing the
            // region pushes the record.
            if (self.hasRecord() and body.region == null) try chain.lowLevel(self.record, .frame_push, &.{self.cycle.frames}, 0);
            first = try self.edge(body.nodes[0].stmt);
        } else {
            const head = body.heads[self.segment - 1];
            const node = body.nodes[head.node];
            try chain.lowLevel(self.record, .frame_top, &.{self.cycle.frames}, 0);
            for (body.shared, 0..) |local, index| {
                if (!body.liveIn(self.segment, index) or !body.mentions(self.segment, index)) continue;
                // Each read of a saved field loads its slot where it is.
                if (body.fields_of[index].len != 0) continue;
                if (store.localDyn(local) != null) {
                    const address = try store.addLocal(.{ .layout_idx = .opaque_ptr });
                    try self.loadSlot(&chain, address, body.slot_of[index].get());
                    try chain.dyn(local, .{ .place = .{ .address = address } });
                } else {
                    try self.loadSlot(&chain, local, body.slot_of[index].get());
                }
            }
            if (node.cut != .none) {
                const call = store.getCFStmtImmediate(node.stmt).assign_call;
                first = try self.edge(call.next);
                if (store.getProcSpecImmediate(call.proc).dyn_result != .none) {
                    switch (head.result_slot) {
                        .none => {},
                        .zero_sized => try self.loadSlot(&chain, call.target, null),
                        .slot => |slot| try self.loadSlot(&chain, call.target, slot),
                    }
                } else if (store.localDyn(call.target) != null) {
                    const value = try store.addLocal(.{ .layout_idx = store.getProcSpecImmediate(call.proc).ret_layout });
                    try args.append(arena, value);
                    first = try store.addCFStmt(.{ .set_local = .{ .target = call.target, .value = value, .mode = .replace_existing, .next = first } }, origin);
                } else {
                    try args.append(arena, call.target);
                }
            } else {
                first = try self.startAt(node.stmt);
            }
        }
        try args.append(arena, self.cycle.frames);
        try self.drain();
        first = try self.declareOuterJoins(first, origin);
        try self.drain();
        first = try chain.finish(first);

        const proc = if (self.segment == 0) body.entry else body.heads[self.segment - 1].proc;
        try self.cycle.setBody(proc, args.items, first, self.joins.items, if (self.segment == 0) body.region_locals else &.{});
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

    /// The address of `slot` of the record as an `opaque_ptr`. A value with
    /// no bytes is anywhere.
    fn slotStorage(self: *SegmentBuilder, chain: *Chain, slot: SlotRef) Allocator.Error!LocalId {
        return chain.opaquePtr(switch (slot) {
            .none => invariant("heap frames reached storage its record has no slot for", .{}),
            .zero_sized => self.record,
            .slot => |index| try self.slotAddress(chain, self.record, index),
        });
    }

    /// Store closed `value` in `slot` and return the slot's address.
    fn storeInSlot(self: *SegmentBuilder, chain: *Chain, slot: SlotRef, value: LocalId) Allocator.Error!LocalId {
        switch (slot) {
            .none, .zero_sized => {},
            .slot => |index| try chain.lowLevel(self.cycle.unit, .ptr_store, &.{ try self.slotAddress(chain, self.record, index), value }, 0),
        }
        return self.slotStorage(chain, slot);
    }

    /// The address of dynamic local `local`'s bytes.
    fn addressOf(self: *SegmentBuilder, chain: *Chain, local: LocalId) Allocator.Error!LocalId {
        if (self.addresses) |*addresses| {
            if (addresses.get(local)) |address| return address;
        }
        const address = try self.cycle.store.addLocal(.{ .layout_idx = .opaque_ptr });
        try chain.dyn(address, .{ .address = .{ .value = local } });
        if (self.addresses) |*addresses| try addresses.put(local, address);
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
            const info = entry.value_ptr.*;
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
                const origin = store.stmtOrigin(source);
                const resume_proc = self.cycle.resumes[body.frame_group];
                const result = body.result orelse {
                    const finish = try self.cycle.replaceFrame(resume_proc, &.{ ret.value, self.cycle.frames }, origin);
                    return self.takeStmt(try self.popActivation(finish, origin));
                };
                var chain: Chain = .{ .cycle = self.cycle, .origin = origin };
                if (ret.value != result.local) try chain.dyn(result.local, .{ .copy = .{ .src = ret.value, .desc = store.localDyn(result.local).?.desc } });
                const finish = try self.cycle.replaceFrame(resume_proc, &.{self.cycle.frames}, origin);
                return self.takeStmt(try chain.finish(try self.popActivation(finish, origin)));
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
                var extra = store.stmtRowOrDefault(call.extra);
                if (extra.frame_call != .ordinary) {
                    if (self.cycle.body_of.get(call.proc)) |callee| {
                        // Every dynamic argument is one of this
                        // procedure's parameters, whose bytes outlive the
                        // activation (`LIR.FrameCall.forward`).
                        const origin = store.stmtOrigin(source);
                        var chain: Chain = .{ .cycle = self.cycle, .origin = origin };
                        var passed = std.ArrayList(LocalId).empty;
                        for (try self.cycle.localsOf(call.args)) |arg| {
                            try passed.append(arena, if (store.localDyn(arg) == null) arg else try self.addressOf(&chain, arg));
                        }
                        if (body.result) |result| try passed.append(arena, try self.addressOf(&chain, result.local));
                        try passed.append(arena, self.cycle.frames);
                        const replace = try self.cycle.replaceFrame(self.cycle.bodies[callee].entry, passed.items, origin);
                        return self.takeStmt(try chain.finish(try self.popActivation(replace, origin)));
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
                if (!data.deferred) return stmt;
                // Nothing awaits this segment that could make a pending call,
                // so it makes the call itself, then drops the reference the
                // pending call would have owned.
                data.deferred = false;
                if (!data.reuse_closure) call.next = try self.releaseClosure(data.closure, call.next, store.stmtOrigin(source));
                call.data = try store.addStmtRow(LIR.ErasedCallData, data);
                return stmt;
            },
            .assign_low_level => |*s| {
                s.next = try self.edge(s.next);
                const pinned = body.pins.get(source) orelse return stmt;
                var chain: Chain = .{ .cycle = self.cycle, .origin = store.stmtOrigin(source) };
                switch (pinned) {
                    .slot => |slot| try chain.lowLevel(s.target, .ptr_field, &.{self.record}, slot),
                    .none, .zero_sized => try chain.lowLevel(s.target, .ptr_cast, &.{self.record}, 0),
                }
                return self.takeStmt(try chain.finish(s.next));
            },
            .dyn => |*s| {
                s.next = try self.edge(s.next);
                return self.machineDyn(source, stmt);
            },
            .assign_ref => |*s| {
                s.next = try self.edge(s.next);
                const slot = body.field_reads.get(source) orelse return stmt;
                var chain: Chain = .{ .cycle = self.cycle, .origin = store.stmtOrigin(source) };
                try self.loadSlot(&chain, s.target, switch (slot) {
                    // The reads of this name load their own slots.
                    .none => return .{ .init_uninitialized = .{ .target = s.target, .next = s.next } },
                    .zero_sized => null,
                    .slot => |index| index,
                });
                return self.takeStmt(try chain.finish(s.next));
            },
            inline .init_uninitialized, .assign_literal, .assign_packed_erased_fn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |*s| {
                s.next = try self.edge(s.next);
                return stmt;
            },
        }
    }

    /// Dynamic operation `source`, copied as `stmt`, for an activation on the
    /// frame stack.
    fn machineDyn(self: *SegmentBuilder, source: CFStmtId, stmt: CFStmt) Allocator.Error!CFStmt {
        const store = self.cycle.store;
        const origin = store.stmtOrigin(source);
        var op = store.stmtRow(stmt.dyn.data);
        var target = stmt.dyn.target;
        var next = stmt.dyn.next;
        var chain: Chain = .{ .cycle = self.cycle, .origin = origin };
        switch (op) {
            .frame_alloc => {
                // An activation that is never cut keeps its region in its
                // native frame.
                const region = self.body.region orelse return stmt;
                if (self.segment != 0) invariant("heap frames reached a dynamic frame region allocated after a cut", .{});
                target = region.start;
                op = .{ .frame_region = .{ .frames = self.cycle.frames } };
                if (self.hasRecord()) {
                    var push: Chain = .{ .cycle = self.cycle, .origin = origin };
                    try push.lowLevel(self.record, .frame_push, &.{self.cycle.frames}, 0);
                    next = try push.finish(next);
                }
            },
            .erased_slot => |*slot| slot.storage = try self.slotStorage(&chain, self.body.pins.get(source) orelse return stmt),
            inline .field_addr, .tag_payload_addr => |*component| {
                const pinned = self.body.pins.get(source) orelse return stmt;
                // The view is of a copy of the closed value it reads.
                const copy = try store.addLocal(.{
                    .layout_idx = store.localLayout(target.?),
                    .dyn = .{ .desc = component.desc, .storage = .view },
                });
                try chain.dyn(copy, .{ .place = .{ .address = try self.storeInSlot(&chain, pinned, component.base) } });
                component.base = copy;
            },
            // As for `assign_call_erased`.
            .call_erased => |*call| {
                if (!call.deferred) return stmt;
                call.deferred = false;
                if (!call.reuse_closure) next = try self.releaseClosure(call.closure, next, origin);
            },
            .frame_region, .place, .address, .table_entry, .copy, .list_item_addr, .box_payload_addr, .tag_discriminant, .record, .record_update, .tag, .list, .box, .slot_alloc, .slot_store, .eq, .hash, .inspect, .closure, .view, .adapt => return stmt,
        }
        try chain.dyn(target, op);
        return self.takeStmt(try chain.finish(next));
    }

    fn releaseClosure(self: *SegmentBuilder, closure: LocalId, next: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        const store = self.cycle.store;
        return store.addCFStmt(.{ .decref = .{
            .value = closure,
            .rc = try store.addRcHelperRef(LIR.RcHelper.fromConcrete(.{ .op = .decref, .layout_idx = store.localLayout(closure) })),
            .next = next,
        } }, origin);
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

    /// Pop what the activation has on the frame stack, then do `next`.
    fn popActivation(self: *SegmentBuilder, next: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        const cycle = self.cycle;
        var chain: Chain = .{ .cycle = cycle, .origin = origin };
        if (self.body.region) |region| if (self.segment != 0) try self.loadSlot(&chain, region.start, region.slot);
        if (self.hasRecord()) try chain.lowLevel(cycle.unit, .frame_pop, &.{ cycle.frames, self.record }, 0);
        if (self.body.region) |region| try chain.lowLevel(cycle.unit, .frame_pop, &.{ cycle.frames, region.start }, 0);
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

        var chain: Chain = .{ .cycle = cycle, .origin = origin };
        try self.saveActivation(&chain, head, saved.items);
        const callee, const args = try self.calleeOf(&chain, head);
        return self.takeStmt(try chain.finish(try cycle.replaceFrame(callee, args, origin)));
    }

    /// A closed value and the record's slot it goes to.
    const Save = struct { slot: u32, value: LocalId };

    fn saveActivation(self: *SegmentBuilder, chain: *Chain, head: Head, saved: []const u32) Allocator.Error!void {
        if (!self.hasRecord()) try chain.lowLevel(self.record, .frame_push, &.{self.cycle.frames}, 0);
        try self.writeRecord(chain, head, try self.readSaved(chain, saved));
    }

    /// Read what the record holds of the shared locals `saved`.
    fn readSaved(self: *SegmentBuilder, chain: *Chain, saved: []const u32) Allocator.Error![]const Save {
        const cycle = self.cycle;
        var saves = std.ArrayList(Save).empty;
        for (saved) |shared| {
            const local = self.body.shared[shared];
            for (self.body.fields_of[shared]) |field| {
                const slot = switch (field.slot) {
                    .none => invariant("heap frames reached a saved field without a slot", .{}),
                    .zero_sized => continue,
                    .slot => |index| index,
                };
                const value = try cycle.store.addLocal(.{ .layout_idx = field.layout });
                try chain.append(.{ .assign_ref = .{ .target = value, .op = .field(local, field.index), .next = undefined } }); // `finish` links the chain
                try saves.append(cycle.arena, .{ .slot = slot, .value = value });
            }
            const slot = self.body.slot_of[shared].get() orelse continue;
            try saves.append(cycle.arena, .{ .slot = slot, .value = if (cycle.store.localDyn(local) == null) local else try self.addressOf(chain, local) });
        }
        return saves.items;
    }

    /// Fill the activation's record for the segment at `head`.
    fn writeRecord(self: *SegmentBuilder, chain: *Chain, head: Head, saves: []const Save) Allocator.Error!void {
        const cycle = self.cycle;
        for (saves) |save| {
            try chain.lowLevel(cycle.unit, .ptr_store, &.{ try self.slotAddress(chain, self.record, save.slot), save.value }, 0);
        }
        // The first segment placed the region.
        if (self.segment == 0) if (self.body.region) |region| {
            const address = try self.slotAddress(chain, self.record, region.slot);
            try chain.lowLevel(cycle.unit, .ptr_store, &.{ address, region.start }, 0);
        };
        if (head.resume_point.get()) |point| try chain.lowLevel(cycle.unit, .frame_set_resume, &.{self.record}, point);
    }

    /// What runs when a segment is left for `head`, and its arguments. The
    /// record is on the frame stack.
    fn calleeOf(self: *SegmentBuilder, chain: *Chain, head: Head) Allocator.Error!struct { ProcId, []const LocalId } {
        const cycle = self.cycle;
        const store = cycle.store;
        var passed = std.ArrayList(LocalId).empty;
        if (head.resume_point == .none) {
            try passed.append(cycle.arena, cycle.frames);
            return .{ head.proc, passed.items };
        }
        const call = store.getCFStmtImmediate(self.body.nodes[head.node].stmt).assign_call;
        for (head.arg_slots, try cycle.localsOf(call.args)) |slot, arg| {
            try passed.append(cycle.arena, if (slot != .none)
                try self.storeInSlot(chain, slot, arg)
            else if (store.localDyn(arg) != null)
                try self.addressOf(chain, arg)
            else
                arg);
        }
        const callee = &cycle.bodies[cycle.body_of.get(call.proc).?];
        if (callee.result != null) try passed.append(cycle.arena, if (head.result_slot == .none)
            try self.addressOf(chain, call.target)
        else
            try self.slotStorage(chain, head.result_slot));
        try passed.append(cycle.arena, cycle.frames);
        return .{ callee.entry, passed.items };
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
    // reaches it through another head first. In reverse postorder the owners a
    // forward edge joins are both known for the heads found so far. A back
    // edge's source comes later, so back edges are compared once every owner
    // is known, and a head one of them adds takes another sweep.
    const owner = try arena.alloc(u32, nodes.len);
    owner[0] = 0;
    changed = true;
    while (changed) {
        changed = false;
        for (order.nodes[1..]) |node| {
            owner[node] = if (is_head.isSet(node)) node else owner[dominator[node]];
            for (pred.of(node)) |source| {
                if (order.position[source] >= order.position[node] or owner[source] == owner[node]) continue;
                is_head.set(node);
                owner[node] = node;
            }
        }
        for (order.nodes[1..]) |node| {
            if (is_head.isSet(node)) continue;
            for (pred.of(node)) |source| {
                if (owner[source] == owner[node]) continue;
                is_head.set(node);
                changed = true;
                break;
            }
        }
    }
    return is_head;
}

// Tests

const testing = std.testing;

const Fixture = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    next_identity: u8 = 1,

    fn init() Allocator.Error!Fixture {
        return .{ .store = LirStore.init(testing.allocator), .layouts = try layout_mod.Store.init(testing.allocator, .u64) };
    }

    fn deinit(self: *Fixture) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn local(self: *Fixture, layout_idx: layout_mod.Idx) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = layout_idx });
    }

    fn stmt(self: *Fixture, contents: CFStmt) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(contents, .test_fixture);
    }

    fn ret(self: *Fixture, value: LocalId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .ret = .{ .value = value } });
    }

    /// Give join parameter `param` the value of `value`.
    fn set(self: *Fixture, param: LocalId, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .set_local = .{ .target = param, .value = value, .mode = .initialize_join_param, .next = next } });
    }

    fn call(self: *Fixture, target: LocalId, callee: ProcId, args: []const LocalId, frame_call: LIR.FrameCall, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .assign_call = .{
            .target = target,
            .proc = callee,
            .args = try self.store.addLocalSpan(args),
            .extra = try self.store.addOptionalStmtRow(LIR.CallExtra, .{ .frame_call = frame_call }),
            .next = next,
        } });
    }

    /// `if (param == 0) param else nested`.
    fn unlessZero(self: *Fixture, param: LocalId, nested: CFStmtId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .switch_stmt = .{
            .cond = param,
            .branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = try self.ret(param) }}),
            .default_branch = nested,
        } });
    }

    /// A procedure without a body, so that bodies can call one another.
    fn declare(self: *Fixture, params: []const LocalId, origin: @FieldType(LIR.LirProcSpec, "origin")) Allocator.Error!ProcId {
        const identity = LIR.ProcIdentity.forTest(self.next_identity);
        self.next_identity += 1;
        return self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = identity,
            .args = try self.store.addLocalSpan(params),
            .ret_layout = .u64,
            .origin = origin,
        }, .none);
    }

    fn define(self: *Fixture, proc: ProcId, body: CFStmtId) void {
        self.store.getProcSpecPtr(proc).body = .some(body);
    }

    /// Rewrite the cycles of the fixture's procedures.
    fn rewrite(self: *Fixture, arena: Allocator) Allocator.Error!usize {
        var calls = std.ArrayList(CompilerCall).empty;
        for (0..self.store.procSpecCount()) |index| {
            if (self.store.getProcSpecImmediate(procAt(index)).origin == .program) continue;
            for (try self.callsOf(arena, procAt(index))) |reached| {
                if (self.store.getProcSpecImmediate(reached.proc).origin == .program) continue;
                try calls.append(arena, .{ .caller = procAt(index), .callee = reached.proc });
            }
        }
        return run(testing.allocator, &self.store, &self.layouts, calls.items);
    }

    /// Every direct call `proc` can reach.
    fn callsOf(self: *Fixture, arena: Allocator, proc: ProcId) Allocator.Error![]const @FieldType(CFStmt, "assign_call") {
        var calls = std.ArrayList(@FieldType(CFStmt, "assign_call")).empty;
        var walk = try body_clone.ReachableStmts.initWithAllocator(&self.store, self.store.getProcSpecImmediate(proc).body.get().?, arena);
        while (try walk.next()) |stmt_id| {
            const reached = self.store.getCFStmt(stmt_id);
            if (reached == .assign_call) try calls.append(arena, reached.assign_call);
        }
        return calls.items;
    }

    /// The segments added after `before` wait only on the frame stack: a call
    /// among those of the cycle's tail group replaces its caller's frame, and
    /// each of them takes only closed values.
    fn expectConstantStack(self: *Fixture, arena: Allocator, before: usize) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
        for (before..self.store.procSpecCount()) |index| {
            const spec = self.store.getProcSpec(procAt(index));
            if (spec.tail_group == .none) continue;
            const params = self.store.getLocalSpan(spec.args);
            for (0..params.len) |position| try testing.expect(self.store.localDyn(GuardedList.at(params, position)) == null);
            try testing.expect(spec.dyn_result == .none);
            for (try self.callsOf(arena, procAt(index))) |reached| {
                if (self.store.getProcSpecImmediate(reached.proc).tail_group == .none) continue;
                try testing.expectEqual(LIR.FrameCall.forward, self.store.stmtRowOrDefault(reached.extra).frame_call);
            }
        }
    }
};

test "a derived procedure that waits for itself keeps its activations on the frame stack" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const param = try f.local(.u64);
    const nested = try f.local(.u64);
    const proc = try f.declare(&.{param}, .derived);
    // The parameter is needed after the call.
    f.define(proc, try f.unlessZero(param, try f.call(nested, proc, &.{param}, .ordinary, try f.ret(param))));
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena.allocator()));

    try f.expectConstantStack(arena.allocator(), before);
    // Other code still calls the procedure, which reaches the cycle through
    // one call of a procedure outside the tail group.
    const calls = try f.callsOf(arena.allocator(), proc);
    try testing.expectEqual(@as(usize, 1), calls.len);
    try testing.expect(@backingInt(calls[0].proc) >= before);
    try testing.expect(f.store.getProcSpecImmediate(calls[0].proc).tail_group == .none);
    try testing.expectEqual(layout_mod.Idx.u64, f.store.getProcSpecImmediate(proc).ret_layout);
}

test "a walk starts in native frames and continues on a frame stack once no more may wait there" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const param = try f.local(.u64);
    const nested = try f.local(.u64);
    const proc = try f.declare(&.{param}, .derived);
    f.define(proc, try f.unlessZero(param, try f.call(nested, proc, &.{param}, .ordinary, try f.ret(param))));
    const frame_locals = try f.store.addLocalSpan(&.{ param, nested });
    f.store.getProcSpecPtr(proc).frame_locals = frame_locals;

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena.allocator()));

    const start = f.store.getCFStmt(f.store.getProcSpecImmediate(proc).body.get().?).assign_literal;
    // The first frame's own two `U64` locals are already taken out.
    const frame_bytes = frame_overhead_bytes + 16;
    try testing.expectEqual(@as(i64, native_walk_bytes - frame_bytes), start.value.i64_literal.value);
    const native = (try f.callsOf(arena.allocator(), proc))[0].proc;
    // If its frame takes more than may still wait, the activation ends in a
    // procedure of the call's own, which gets what the rest of it reads.
    // Otherwise it waits for the native form, which gets what is left.
    const native_args = f.store.getLocalSpan(f.store.getProcSpecImmediate(native).args);
    try testing.expectEqual(@as(usize, 2), native_args.len);
    const calls = try f.callsOf(arena.allocator(), native);
    try testing.expectEqual(@as(usize, 2), calls.len);
    const native_call, const leave_call = if (calls[0].proc == native) .{ calls[0], calls[1] } else .{ calls[1], calls[0] };
    try testing.expectEqual(native, native_call.proc);
    const leave_args = f.store.getLocalSpan(leave_call.args);
    try testing.expectEqual(@as(usize, 1), leave_args.len);
    try testing.expectEqual(param, GuardedList.at(leave_args, 0));
    try testing.expectEqual(leave_call.target, f.store.getCFStmt(leave_call.next).ret.value);
    try testing.expect(f.store.getProcSpecImmediate(leave_call.proc).shapes.rarely_called);
    const own = f.store.getCFStmt(f.store.getCFStmt(f.store.getProcSpecImmediate(native).body.get().?).switch_stmt.default_branch).assign_literal;
    try testing.expectEqual(@as(i64, frame_bytes), own.value.i64_literal.value);
    const exceeded = f.store.getCFStmt(own.next).assign_low_level;
    try testing.expectEqual(LIR.LowLevel.num_int_sub_overflows, exceeded.op);
    const choose = f.store.getCFStmt(exceeded.next).switch_stmt;
    try testing.expect(choose.default_is_cold);
    // The difference comes from the subtraction that checks.
    const fused = OverflowFusion.findResultConsumer(&f.store, own.next).?;
    try testing.expectEqual(GuardedList.at(f.store.getCFSwitchBranches(choose.branches), 0).body, fused.consumer_stmt);
    const left = f.store.getCFStmt(fused.consumer_stmt).assign_low_level;
    try testing.expectEqual(GuardedList.at(native_args, 1), GuardedList.at(f.store.getLocalSpan(left.args), 0));
    try testing.expectEqual(left.target, GuardedList.at(f.store.getLocalSpan(native_call.args), 1));
    // A value that calls nothing returns without looking at its room.
    try expectAssignedBeforeRead(&f, arena.allocator(), native);
    // The procedure it ends in enters the cycle's tail group.
    const deep_calls = try f.callsOf(arena.allocator(), leave_call.proc);
    try testing.expectEqual(@as(usize, 1), deep_calls.len);
    try testing.expect(f.store.getProcSpecImmediate(deep_calls[0].proc).tail_group != .none);
}

test "a procedure whose locals are too large for one level to wait natively starts on a frame stack" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const param = try f.local(.u64);
    const nested = try f.local(.u64);
    const proc = try f.declare(&.{param}, .derived);
    f.define(proc, try f.unlessZero(param, try f.call(nested, proc, &.{param}, .ordinary, try f.ret(param))));
    const locals = try arena.allocator().alloc(LocalId, native_walk_bytes / 8);
    locals[0] = param;
    locals[1] = nested;
    for (locals[2..]) |*local| local.* = try f.local(.u64);
    const frame_locals = try f.store.addLocalSpan(locals);
    f.store.getProcSpecPtr(proc).frame_locals = frame_locals;
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena.allocator()));

    try f.expectConstantStack(arena.allocator(), before);
    const calls = try f.callsOf(arena.allocator(), proc);
    try testing.expectEqual(@as(usize, 1), calls.len);
    try testing.expect(f.store.getProcSpecImmediate(calls[0].proc).tail_group != .none);
}

test "a procedure with a dynamic frame region starts on a frame stack" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const desc = try f.local(.opaque_ptr);
    const param = try f.local(.u64);
    const nested = try f.local(.u64);
    const value = try f.store.addLocal(.{ .layout_idx = try f.layouts.dynamicLayout(), .dyn = .{ .desc = desc, .storage = .frame } });
    const proc = try f.declare(&.{ desc, param }, .derived);
    const recurse = try f.unlessZero(param, try f.call(nested, proc, &.{ desc, param }, .ordinary, try f.ret(param)));
    f.define(proc, try f.stmt(.{ .dyn = .{ .target = null, .data = try f.store.addStmtRow(LIR.DynOp, .frame_alloc), .next = recurse } }));
    const frame_locals = try f.store.addLocalSpan(&.{ desc, param, nested, value });
    f.store.getProcSpecPtr(proc).frame_locals = frame_locals;
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena.allocator()));

    try f.expectConstantStack(arena.allocator(), before);
    const calls = try f.callsOf(arena.allocator(), proc);
    try testing.expectEqual(@as(usize, 1), calls.len);
    try testing.expect(f.store.getProcSpecImmediate(calls[0].proc).tail_group != .none);
}

test "mutually recursive derived procedures share one tail group" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    var params: [2]LocalId = undefined;
    var procs: [2]ProcId = undefined;
    for (&params, &procs) |*param, *proc| {
        param.* = try f.local(.u64);
        proc.* = try f.declare(&.{param.*}, .derived);
    }
    for (params, procs, 0..) |param, proc, index| {
        const nested = try f.local(.u64);
        f.define(proc, try f.unlessZero(param, try f.call(nested, procs[1 - index], &.{param}, .ordinary, try f.ret(param))));
    }
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena.allocator()));

    try f.expectConstantStack(arena.allocator(), before);
    var group: ?LIR.TailGroupId = null;
    for (before..f.store.procSpecCount()) |index| {
        const own = f.store.getProcSpecImmediate(procAt(index)).tail_group.get() orelse continue;
        try testing.expectEqual(group orelse own, own);
        group = own;
    }
    try testing.expect(group != null);
}

test "recursion that follows no type's structure, or already runs in constant stack, is left as it is" {
    for ([_]struct { origin: base.ProcOrigin, frame_call: LIR.FrameCall }{
        .{ .origin = .program, .frame_call = .ordinary },
        .{ .origin = .builtin, .frame_call = .ordinary },
        .{ .origin = .derived, .frame_call = .forward },
    }) |case| {
        var f = try Fixture.init();
        defer f.deinit();
        var arena = std.heap.ArenaAllocator.init(testing.allocator);
        defer arena.deinit();
        const param = try f.local(.u64);
        const nested = try f.local(.u64);
        const proc = try f.declare(&.{param}, case.origin);
        const body = try f.unlessZero(param, try f.call(nested, proc, &.{param}, case.frame_call, try f.ret(nested)));
        f.define(proc, body);
        const before = f.store.procSpecCount();
        _ = try f.rewrite(arena.allocator());
        try testing.expectEqual(before, f.store.procSpecCount());
        try testing.expectEqual(body, f.store.getProcSpecImmediate(proc).body.get().?);
    }
}

test "a dynamic argument reaches the procedures of the frame stack as an address" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const desc = try f.local(.opaque_ptr);
    const count = try f.local(.u64);
    const value = try f.store.addLocal(.{ .layout_idx = try f.layouts.dynamicLayout(), .dyn = .{ .desc = desc, .storage = .param } });
    const nested = try f.local(.u64);
    const address = try f.local(.opaque_ptr);
    const proc = try f.declare(&.{ desc, count, value }, .derived);
    // The dynamic value is read again after the call.
    const read = try f.store.addDynStmt(address, .{ .address = .{ .value = value } }, try f.ret(count), .test_fixture);
    f.define(proc, try f.unlessZero(count, try f.call(nested, proc, &.{ desc, count, value }, .ordinary, read)));
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena.allocator()));

    try f.expectConstantStack(arena.allocator(), before);
    // The procedure other code calls keeps its dynamic parameter.
    const params = f.store.getLocalSpan(f.store.getProcSpecImmediate(proc).args);
    try testing.expect(f.store.localDyn(GuardedList.at(params, 2)) != null);
}

/// Every path through `proc`, whose body has no loop, assigns each local before
/// reading it and jumps only to joins the procedure lists, in id order.
fn expectAssignedBeforeRead(f: *const Fixture, arena: Allocator, proc: ProcId) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const store = &f.store;
    const spec = store.getProcSpec(proc);
    const joins = store.getJoinPointSpan(spec.join_points);
    var bodies = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(arena);
    for (0..joins.len) |index| {
        const join = GuardedList.at(joins, index);
        if (index != 0) try testing.expect(@backingInt(GuardedList.at(joins, index - 1).id) < @backingInt(join.id));
        try bodies.put(join.id, join.body);
    }

    const Assigned = collections.DenseMap(LocalId, void);
    const Path = struct { stmt: CFStmtId, assigned: Assigned };
    const Visit = struct {
        assigned: *Assigned,
        missing: bool = false,

        fn read(ctx: *@This(), local: LocalId) Allocator.Error!void {
            if (!ctx.assigned.contains(local)) ctx.missing = true;
        }

        fn write(ctx: *@This(), local: LocalId) Allocator.Error!void {
            try ctx.assigned.put(local, {});
        }
    };
    var paths = std.ArrayList(Path).empty;
    var on_entry = Assigned.init(arena);
    const params = store.getLocalSpan(spec.args);
    for (0..params.len) |index| try on_entry.put(GuardedList.at(params, index), {});
    try paths.append(arena, .{ .stmt = spec.body.get().?, .assigned = on_entry });
    while (paths.pop()) |popped| {
        var path = popped;
        const stmt = store.getCFStmt(path.stmt);
        if (stmt == .jump) {
            try testing.expect(bodies.contains(stmt.jump.target));
            try paths.append(arena, .{ .stmt = bodies.get(stmt.jump.target).?, .assigned = path.assigned });
            continue;
        }
        var visit: Visit = .{ .assigned = &path.assigned };
        if (stmt != .join) {
            try body_clone.tryForEachStmtRead(store, stmt, &visit, Visit.read);
            try testing.expect(!visit.missing);
            try body_clone.tryForEachStmtDef(store, stmt, &visit, Visit.write);
        }
        var next = std.ArrayList(CFStmtId).empty;
        try body_clone.appendSuccessorsInOrder(store, &next, path.stmt, arena, .{ .switch_edges = .arms_only, .join_body = false });
        for (next.items) |successor| {
            var assigned = Assigned.init(arena);
            var keys = path.assigned.constKeyIterator();
            while (keys.next()) |local| try assigned.put(local, {});
            try paths.append(arena, .{ .stmt = successor, .assigned = assigned });
        }
    }
}

test "a join parameter only some jumps give a value crosses a cut" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const param = try f.local(.u64);
    const present = try f.local(.u64);
    const payload = try f.local(.u64);
    const early = try f.local(.u64);
    const nested = try f.local(.u64);
    const proc = try f.declare(&.{param}, .derived);
    const early_id: LIR.JoinPointId = @fromBackingInt(1);
    const late_id: LIR.JoinPointId = @fromBackingInt(2);

    // The later join waits for the cycle, then reads `payload` if `present`.
    const waits = try f.call(nested, proc, &.{param}, .ordinary, try f.unlessZero(present, try f.ret(payload)));
    const to_late = try f.stmt(.{ .jump = .{ .target = late_id } });
    const with_payload = try f.set(present, early, try f.set(payload, early, to_late));
    const without_payload = try f.set(present, param, to_late);
    const to_early = try f.set(early, param, try f.stmt(.{ .jump = .{ .target = early_id } }));
    const early_join = try f.stmt(.{ .join = .{
        .id = early_id,
        .params = try f.store.addLocalSpan(&.{early}),
        .body = with_payload,
        .remainder = try f.stmt(.{ .switch_stmt = .{
            .cond = param,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 0, .body = without_payload }}),
            .default_branch = to_early,
        } }),
    } });
    const body = try f.stmt(.{ .join = .{
        .id = late_id,
        .params = try f.store.addLocalSpan(&.{ present, payload }),
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(&.{payload}),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(&.{present}),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(&.{1}),
        }),
        .body = waits,
        .remainder = early_join,
    } });
    f.define(proc, body);
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena));

    try f.expectConstantStack(arena, before);
    try expectAssignedBeforeRead(&f, arena, proc);
    // The native form keeps the statements above, which read `payload` only
    // where it has a value.
    const native = (try f.callsOf(arena, proc))[0].proc;
    for (before..f.store.procSpecCount()) |index| {
        if (procAt(index) != native) try expectAssignedBeforeRead(&f, arena, procAt(index));
    }
}

test "a value given only if a flag says so crosses the cut its one segment loops through" {
    var f = try Fixture.init();
    defer f.deinit();
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const param = try f.local(.u64);
    const present = try f.local(.u64);
    const payload = try f.local(.u64);
    const nested = try f.local(.u64);
    const proc = try f.declare(&.{param}, .derived);
    const loop_id: LIR.JoinPointId = @fromBackingInt(1);

    // Each turn waits for the cycle. Then it returns `payload` if `present`,
    // and otherwise gives `payload` its value for the next turn.
    const again = try f.set(present, nested, try f.set(payload, nested, try f.stmt(.{ .jump = .{ .target = loop_id } })));
    const waits = try f.call(nested, proc, &.{param}, .ordinary, try f.stmt(.{ .switch_initialized_payload = .{
        .cond = present,
        .cond_mask = 1,
        .payload = payload,
        .initialized_branch = try f.ret(payload),
        .uninitialized_branch = again,
    } }));
    f.define(proc, try f.unlessZero(param, try f.stmt(.{ .join = .{
        .id = loop_id,
        .params = try f.store.addLocalSpan(&.{ present, payload }),
        .extra = try f.store.addOptionalStmtRow(LIR.JoinExtra, .{
            .maybe_uninitialized_params = try f.store.addLocalSpan(&.{payload}),
            .maybe_uninitialized_conditions = try f.store.addLocalSpan(&.{present}),
            .maybe_uninitialized_condition_masks = try f.store.addU64Span(&.{1}),
        }),
        .body = waits,
        .remainder = try f.set(present, param, try f.stmt(.{ .jump = .{ .target = loop_id } })),
    } })));
    const before = f.store.procSpecCount();

    try testing.expectEqual(@as(usize, 1), try f.rewrite(arena));

    try f.expectConstantStack(arena, before);
    try expectAssignedBeforeRead(&f, arena, proc);
    // The native form keeps the statements above, which read `payload` only
    // where it has a value.
    const native = (try f.callsOf(arena, proc))[0].proc;
    for (before..f.store.procSpecCount()) |index| {
        if (procAt(index) != native) try expectAssignedBeforeRead(&f, arena, procAt(index));
    }
}

/// What happens to a struct after a call that waits.
const LaterUse = enum {
    /// One field is read.
    field,
    /// The field is read through another name of the struct.
    through_name,
    /// The field is read through a name of another name.
    through_two_names,
    /// The field is read, and a name of another name of the struct is
    /// returned whole.
    whole_name,
};

test "a record holds a struct's one field a later segment reads, not the struct" {
    for (std.enums.values(LaterUse)) |later| {
        var f = try Fixture.init();
        defer f.deinit();
        var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
        defer arena_state.deinit();
        const arena = arena_state.allocator();
        var struct_fields: [4]layout_mod.StructField = undefined;
        for (&struct_fields, 0..) |*field, index| field.* = .{ .index = @intCast(index), .layout = .u64 };
        const wide = try f.layouts.putStructFields(&struct_fields);
        const wide_ptr = try f.layouts.insertPtr(wide);
        const param = try f.local(.u64);
        const value = try f.local(wide);
        const target = try f.local(wide_ptr);
        const names: [2]LocalId = .{ try f.local(wide), try f.local(wide) };
        const before_call = try f.local(.u64);
        const after_call = try f.local(.u64);
        const nested = try f.local(.u64);
        const proc = try f.declare(&.{ param, value, target }, .derived);
        var rest = try f.ret(after_call);
        if (later == .whole_name) rest = try f.stmt(.{ .assign_low_level = .{
            .target = try f.local(.zst),
            .op = .ptr_store,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.ptr_store.rcEffect()),
            .args = try f.store.addLocalSpan(&.{ target, names[1] }),
            .next = rest,
        } });
        const read_from = switch (later) {
            .field => value,
            .through_name, .whole_name => names[0],
            .through_two_names => names[1],
        };
        rest = try f.stmt(.{ .assign_ref = .{ .target = after_call, .op = .field(read_from, 2), .next = rest } });
        if (later == .through_two_names or later == .whole_name) {
            rest = try f.stmt(.{ .assign_ref = .{ .target = names[1], .op = .local(names[0]), .next = rest } });
        }
        if (later != .field) rest = try f.stmt(.{ .assign_ref = .{ .target = names[0], .op = .local(value), .next = rest } });
        const call = try f.call(nested, proc, &.{ before_call, value, target }, .ordinary, rest);
        const body = try f.stmt(.{ .assign_ref = .{ .target = before_call, .op = .field(value, 1), .next = call } });
        f.define(proc, try f.unlessZero(param, body));
        const before = f.store.procSpecCount();

        try testing.expectEqual(@as(usize, 1), try f.rewrite(arena));

        try f.expectConstantStack(arena, before);
        var saved_fields: usize = 0;
        var saved_structs: usize = 0;
        for (before..f.store.procSpecCount()) |index| {
            try expectAssignedBeforeRead(&f, arena, procAt(index));
            var walk = try body_clone.ReachableStmts.initWithAllocator(&f.store, f.store.getProcSpecImmediate(procAt(index)).body.get().?, arena);
            while (try walk.next()) |stmt_id| {
                const stmt = f.store.getCFStmt(stmt_id);
                if (stmt != .assign_low_level or stmt.assign_low_level.op != .ptr_store) continue;
                const args = f.store.getLocalSpan(stmt.assign_low_level.args);
                // The body's own write is not a save.
                if (GuardedList.at(args, 0) == target) continue;
                const stored = f.store.localLayout(GuardedList.at(args, 1));
                saved_fields += @intFromBool(stored == .u64);
                saved_structs += @intFromBool(stored == wide);
            }
        }
        // An activation is saved where it leaves the native stack and where it
        // waits on a frame stack. The walk's result goes to whoever started it.
        try testing.expectEqual(@as(usize, if (later == .whole_name) 1 else 3), saved_fields);
        try testing.expectEqual(@as(usize, if (later == .whole_name) 2 else 0), saved_structs);
    }
}

/// Check which nodes of the graph with `edges` start a segment when the nodes
/// in `cuts` are calls that wait.
fn expectHeads(node_count: usize, edges: []const [2]u32, cuts: []const u32, expected: []const u32) (Allocator.Error || error{TestExpectedEqual})!void {
    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const nodes = try arena.alloc(Node, node_count);
    @memset(nodes, .{ .stmt = undefined }); // cutting reads only the graph and the cuts
    for (cuts, 0..) |node, position| nodes[node].cut = .some(@intCast(position));
    const order = try reversePostorder(arena, try groupEdges(arena, node_count, edges, 0));
    const is_head = try cutSegments(arena, nodes, try groupEdges(arena, node_count, edges, 1), order);
    var heads = std.ArrayList(u32).empty;
    for (0..node_count) |node| if (is_head.isSet(node)) try heads.append(arena, @intCast(node));
    try testing.expectEqualSlices(u32, expected, heads.items);
}

test "only a cut and the first node two segments share start a segment" {
    // A loop at node 1 that waits at node 3: the loop's start is shared, and
    // the straight-line code around the call stays with what leads to it.
    try expectHeads(8, &.{ .{ 0, 1 }, .{ 1, 2 }, .{ 2, 3 }, .{ 3, 4 }, .{ 4, 5 }, .{ 5, 1 }, .{ 1, 6 }, .{ 6, 7 } }, &.{3}, &.{ 1, 3 });
    // A merge below a merge: node 4 is reached with and without waiting, and
    // node 6 with and without passing node 4.
    try expectHeads(8, &.{ .{ 0, 1 }, .{ 1, 2 }, .{ 1, 3 }, .{ 2, 4 }, .{ 3, 4 }, .{ 3, 5 }, .{ 4, 6 }, .{ 5, 6 }, .{ 6, 7 } }, &.{2}, &.{ 2, 4, 6 });
    // Nothing waits, so nothing is cut.
    try expectHeads(4, &.{ .{ 0, 1 }, .{ 1, 2 }, .{ 2, 1 }, .{ 1, 3 } }, &.{}, &.{});
}

test {
    std.testing.refAllDecls(@This());
}
