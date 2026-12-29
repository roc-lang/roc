//! Keeps a value nothing reads out of the records it is stored in.
//!
//! Storing a list in a record is a use of the list, whether or not anything
//! reads it out of the record again. When a record is built to be passed to a
//! helper that never reads one of its lists, and that list has a consuming use
//! earlier on the path (`b = s.b.append(x)`, then `helper({ ..s, b })` whose
//! `s.a` was consumed too), ARC must retain the list for the store, and the
//! consuming use sees a shared list it must copy. Storing an empty list there
//! instead removes that use. A helper that only asks how long the list is gets
//! a list of the same length that holds no items and no allocation.
//!
//! This pass runs over the whole program once, right before ARC. One walk over
//! every body records which locals flow into which: a product's ownership slots
//! into the locals its fields are read into, an operand into the product it is
//! stored in, an argument into the callee's parameter, a write into the join
//! parameter it writes, and a returned value into the results of the calls
//! returning it, when only direct calls enter the procedure. Every other use
//! reads the local. `Use` says how each ownership slot is read, solved over
//! those flows until nothing changes.
//!
//! Then each value stored in a slot that nothing reads is replaced. The value a
//! caller passes in a parameter of its own is replaced only when it is also
//! consumed somewhere, since passing it costs nothing otherwise. A callee's
//! body decides what its callers store, and never the other way around for a
//! procedure whose signature is fixed by its types.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const arc_dismantle = @import("arc_dismantle.zig");
const arc_read_slots = @import("arc_read_slots.zig");
const PruneProcParams = @import("prune_proc_params.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const ParamSlots = arc_read_slots.ParamSlots;
const ProductFields = arc_dismantle.ProductFields;

/// How the program reads each ownership slot of one local.
const Use = struct {
    /// The slot's value itself is read.
    read: u64 = 0,
    /// The slot's list is asked for its length.
    measured: u64 = 0,
    /// The slot's value is consumed, or goes where nothing here follows it.
    /// Always also in `read`.
    taken: u64 = 0,

    fn whole(slots: u64) Use {
        return .{ .read = slots, .taken = slots };
    }

    fn map(self: Use, edge: *const Edge, store: *const LirStore) Use {
        return .{ .read = edge.slots(store, self.read), .measured = edge.slots(store, self.measured), .taken = edge.slots(store, self.taken) };
    }
};

/// One flow of `source` into the local whose `Entry` chains it.
const Edge = struct {
    source: u32,
    next: collections.OptionalU32,
    /// How the slots of the two lie in each other.
    kind: union(enum) {
        same,
        /// The target is field `first..first + count` of the source.
        field_of: Range,
        /// The source is field `first..first + count` of the target.
        stored_in: Range,
        /// The source is an argument for a parameter of another shape.
        argument: ParamSlots,
    },

    const Range = struct { first: u32, count: u32 };

    /// The source's slots that a use of `target_slots` uses.
    fn slots(self: *const Edge, store: *const LirStore, target_slots: u64) u64 {
        return switch (self.kind) {
            .same => target_slots,
            .field_of => |range| (target_slots & arc_read_slots.allSlots(range.count)) << @intCast(range.first),
            .stored_in => |range| (target_slots >> @intCast(range.first)) & arc_read_slots.allSlots(range.count),
            .argument => |held| held.read(store, target_slots).?,
        };
    }
};

const Kind = enum(u8) {
    /// Holds nothing refcounted: its uses do not matter.
    plain,
    /// Refcounted, and not followed: what flows into it is read.
    opaque_rc,
    list,
    str,
    /// A tag union some variant of which can be built holding nothing.
    tag,
    /// A product of at most 64 ownership slots.
    product,
    unknown,
};

/// One followed local.
const Entry = struct {
    use: Use = .{},
    slot_count: u8,
    kind: Kind,
    queued: bool = false,
    /// Some statement here builds the product.
    built: bool = false,
    /// The flows into this local.
    edges: collections.OptionalU32 = .none,
};

const no_entry: u32 = std.math.maxInt(u32);
/// `Pass.defs` entries: no definition seen, and more than one.
const no_def: u32 = std.math.maxInt(u32);
const many_defs: u32 = std.math.maxInt(u32) - 1;

/// Replace every stored value nothing reads. `entered` marks the procedures
/// something other than a direct call enters, by procedure id.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    entered: *const std.bit_set.DynamicBitSetUnmanaged,
) Allocator.Error!void {
    var pass = Pass{ .allocator = allocator, .store = store, .layouts = layouts, .entered = entered };
    defer pass.deinit();
    try pass.init();
    try pass.collect();
    try pass.solve();
    try pass.rewrite();
}

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    entered: *const std.bit_set.DynamicBitSetUnmanaged,
    /// The `Kind` of each layout, `unknown` until asked.
    kinds: []Kind = &.{},
    /// Each local's entry, or `no_entry`.
    index: []u32 = &.{},
    entries: std.ArrayList(Entry) = .empty,
    edges: std.ArrayList(Edge) = .empty,
    /// Each followed local's single definition.
    defs: []u32 = &.{},
    /// Results of the direct calls of each procedure only direct calls enter,
    /// chained by callee, and what each such procedure returns.
    results: std.ArrayList(Result) = .empty,
    first_result: []collections.OptionalU32 = &.{},
    returned: std.ArrayList(Returned) = .empty,
    /// Statements that can store a value in a slot nothing reads.
    sites: std.ArrayList(Site) = .empty,
    work: std.ArrayList(u32) = .empty,
    /// The statements that go before the one being rewritten, and its new
    /// operands.
    before: std.ArrayList(LIR.CFStmt) = .empty,
    operands: std.ArrayList(LocalId) = .empty,
    /// Locals added to the procedure being rewritten.
    added: std.ArrayList(LocalId) = .empty,

    const Site = struct { proc: u32, stmt: CFStmtId };
    const Result = struct { target: LocalId, next: collections.OptionalU32 };
    const Returned = struct { proc: u32, value: LocalId };

    fn init(self: *Pass) Allocator.Error!void {
        self.kinds = try self.allocator.alloc(Kind, self.layouts.layouts.len());
        @memset(self.kinds, .unknown);
        self.index = try self.allocator.alloc(u32, self.store.localCount());
        @memset(self.index, no_entry);
        self.defs = try self.allocator.alloc(u32, self.store.localCount());
        @memset(self.defs, no_def);
        self.first_result = try self.allocator.alloc(collections.OptionalU32, self.store.procSpecCount());
        @memset(self.first_result, .none);
    }

    fn deinit(self: *Pass) void {
        self.allocator.free(self.kinds);
        self.allocator.free(self.index);
        self.allocator.free(self.defs);
        self.allocator.free(self.first_result);
        self.entries.deinit(self.allocator);
        self.edges.deinit(self.allocator);
        self.results.deinit(self.allocator);
        self.returned.deinit(self.allocator);
        self.sites.deinit(self.allocator);
        self.work.deinit(self.allocator);
        self.before.deinit(self.allocator);
        self.operands.deinit(self.allocator);
        self.added.deinit(self.allocator);
    }

    fn layoutKind(self: *Pass, layout_idx: layout_mod.Idx) Kind {
        const kind = &self.kinds[@backingInt(layout_idx)];
        if (kind.* == .unknown) {
            const layout = self.layouts.getLayout(layout_idx);
            kind.* = switch (layout.tag) {
                .list => .list,
                .tag_union => if (!self.layouts.layoutContainsRefcounted(layout))
                    .plain
                else if (self.emptyVariant(layout) != null)
                    .tag
                else
                    .opaque_rc,
                .struct_ => if (!self.layouts.layoutContainsRefcounted(layout))
                    .plain
                else if (self.layouts.ownershipSlotCount(layout_idx) > 64)
                    .opaque_rc
                else
                    .product,
                else => if (layout_idx == .str)
                    .str
                else if (self.layouts.layoutContainsRefcounted(layout))
                    .opaque_rc
                else
                    .plain,
            };
        }
        return kind.*;
    }

    fn localKind(self: *Pass, local: LocalId) Kind {
        const value = self.store.getLocal(local);
        if (value.product == .none) return if (value.dyn != null) .opaque_rc else self.layoutKind(value.layout_idx);
        return if (arc_read_slots.trackedSlotCount(self.store, self.layouts, local) != null) .product else .opaque_rc;
    }

    /// The entry of `local`, or null when it is not followed.
    fn entryOf(self: *Pass, local: LocalId) Allocator.Error!?u32 {
        const known = self.index[@backingInt(local)];
        if (known != no_entry) return known;
        const kind = self.localKind(local);
        const slot_count: u32 = switch (kind) {
            .plain, .opaque_rc => return null,
            .list, .str, .tag => 1,
            .product => ProductFields.of(self.store, self.layouts, local).?.slotCount(),
            .unknown => unreachable,
        };
        const entry: u32 = @intCast(self.entries.items.len);
        try self.entries.append(self.allocator, .{ .slot_count = @intCast(slot_count), .kind = kind });
        self.index[@backingInt(local)] = entry;
        return entry;
    }

    fn slotsOf(self: *const Pass, entry: u32) u64 {
        return arc_read_slots.allSlots(self.entries.items[entry].slot_count);
    }

    fn use(self: *Pass, entry: u32, used: Use) Allocator.Error!void {
        const item = &self.entries.items[entry];
        const before = item.use;
        item.use = .{ .read = before.read | used.read, .measured = before.measured | used.measured, .taken = before.taken | used.taken };
        if (item.queued or std.meta.eql(before, item.use)) return;
        item.queued = true;
        try self.work.append(self.allocator, entry);
    }

    fn take(self: *Pass, local: LocalId) Allocator.Error!void {
        const entry = try self.entryOf(local) orelse return;
        try self.use(entry, .whole(self.slotsOf(entry)));
    }

    fn observe(self: *Pass, local: LocalId) Allocator.Error!void {
        const entry = try self.entryOf(local) orelse return;
        try self.use(entry, .{ .read = self.slotsOf(entry) });
    }

    fn takeSpan(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |position| try self.take(GuardedList.at(locals, position));
    }

    fn flow(self: *Pass, target: u32, source: u32, kind: @FieldType(Edge, "kind")) Allocator.Error!void {
        const edge: u32 = @intCast(self.edges.items.len);
        try self.edges.append(self.allocator, .{ .source = source, .next = self.entries.items[target].edges, .kind = kind });
        self.entries.items[target].edges = .some(edge);
        // A target already solved over passes its uses on through the new flow.
        if (std.meta.eql(self.entries.items[target].use, Use{}) or self.entries.items[target].queued) return;
        self.entries.items[target].queued = true;
        try self.work.append(self.allocator, target);
    }

    /// `source`'s value becomes `target`'s.
    fn alias(self: *Pass, target: LocalId, source: LocalId) Allocator.Error!void {
        const from = try self.entryOf(source) orelse return;
        const to = try self.entryOf(target);
        if (to != null and arc_read_slots.sameSlots(self.store, target, source)) return self.flow(to.?, from, .same);
        try self.take(source);
    }

    fn collect(self: *Pass) Allocator.Error!void {
        const store = self.store;
        var scratch = BodyClone.AnalysisScratch.init(self.allocator);
        defer scratch.deinit();
        for (0..store.procSpecCount()) |proc_index| {
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(proc_index)));
            const body = proc.body.get() orelse continue;
            if (proc.erased_reuse_arg.get()) |marker| try self.take(marker);
            if (proc.erased_capture_arg.get()) |marker| try self.take(marker);
            var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, &scratch);
            defer walk.deinit();
            const join_points = store.getJoinPointSpan(proc.join_points);
            for (0..join_points.len) |index| try walk.work.append(walk.allocator, GuardedList.at(join_points, index).body);
            while (try walk.next()) |stmt_id| {
                try self.note(@intCast(proc_index), stmt_id);
            }
        }
        for (self.returned.items) |returned| {
            var cursor = self.first_result[returned.proc].get();
            while (cursor) |index| {
                const result = self.results.items[index];
                try self.alias(result.target, returned.value);
                cursor = result.next.get();
            }
        }
    }

    /// Whether every use of what `proc` returns is a direct call's result in
    /// this program, and what the procedure compiles to may depend on them.
    fn followsResult(self: *const Pass, proc: u32) bool {
        return !self.entered.isSet(proc) and PruneProcParams.mayChangeParams(self.store.getProcSpecImmediate(@fromBackingInt(proc)));
    }

    fn note(self: *Pass, proc: u32, stmt_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (BodyClone.definedTarget(stmt.*)) |target| {
            const def = &self.defs[@backingInt(target)];
            def.* = if (def.* == no_def) @backingInt(stmt_id) else many_defs;
        }
        switch (stmt.*) {
            .assign_ref => |assign| {
                const source = try self.entryOf(assign.op.source) orelse return;
                switch (assign.op.kind) {
                    .local => try self.alias(assign.target, assign.op.source),
                    .field => {
                        const slots = arc_read_slots.fieldSlots(store, self.layouts, assign.op.source, assign.op.index, assign.target);
                        if (slots == 0 or self.localKind(assign.target) == .plain) return;
                        const boxable = ProductFields.of(store, self.layouts, assign.op.source).?.at(assign.op.index).boxable;
                        const target = if (boxable) null else try self.entryOf(assign.target);
                        if (target) |entry| if (self.entries.items[entry].slot_count == @popCount(slots)) {
                            return self.flow(entry, source, .{ .field_of = .{ .first = @ctz(slots), .count = @popCount(slots) } });
                        };
                        try self.use(source, .whole(slots));
                    },
                    .discriminant => try self.observe(assign.op.source),
                    .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => try self.take(assign.op.source),
                }
            },
            .assign_struct => |assign| {
                const fields = store.getLocalSpan(assign.fields);
                const target = try self.entryOf(assign.target) orelse {
                    try self.takeSpan(assign.fields);
                    return;
                };
                self.entries.items[target].built = true;
                const product = ProductFields.of(store, self.layouts, assign.target).?;
                var follows = false;
                for (0..fields.len) |position| {
                    const field = GuardedList.at(fields, position);
                    const entry = try self.entryOf(field) orelse continue;
                    const slot_count = self.entries.items[entry].slot_count;
                    const range = Edge.Range{ .first = product.slotBase(@intCast(position)), .count = slot_count };
                    if (product.shape != null and product.slotBase(@intCast(position + 1)) - range.first != slot_count) {
                        try self.take(field);
                        continue;
                    }
                    follows = true;
                    try self.flow(target, entry, .{ .stored_in = range });
                }
                if (follows) try self.sites.append(self.allocator, .{ .proc = proc, .stmt = stmt_id });
            },
            .set_local => |assign| {
                try self.alias(assign.target, assign.value);
                if (try self.entryOf(assign.value) != null) try self.sites.append(self.allocator, .{ .proc = proc, .stmt = stmt_id });
            },
            .assign_call => |*assign| {
                const callee = store.getProcSpecImmediate(assign.proc);
                const params = store.getLocalSpan(callee.args);
                const args = store.getLocalSpan(assign.args);
                var follows = false;
                for (0..args.len) |position| {
                    const arg = GuardedList.at(args, position);
                    const entry = try self.entryOf(arg) orelse continue;
                    if (position >= params.len) {
                        try self.take(arg);
                        continue;
                    }
                    const slots: ?ParamSlots = if (self.entries.items[entry].kind == .product)
                        ParamSlots.of(store, self.layouts, assign, position)
                    else if (arc_read_slots.sameSlots(store, arg, GuardedList.at(params, position)))
                        .same
                    else
                        null;
                    if (slots == null) {
                        try self.take(arg);
                    } else if (callee.body.get() != null) {
                        const param = try self.entryOf(GuardedList.at(params, position)) orelse {
                            try self.take(arg);
                            continue;
                        };
                        try self.flow(param, entry, .{ .argument = slots.? });
                        if (self.entries.items[entry].kind == .list) follows = true;
                    } else {
                        // An object this one links with published which slots
                        // its procedure reads; it may measure any other.
                        const reads = arc_read_slots.publishedReads(store, callee, position) orelse {
                            try self.take(arg);
                            continue;
                        };
                        const all = self.slotsOf(entry);
                        const read = slots.?.read(store, reads).? & all;
                        try self.use(entry, .{ .read = read, .taken = read, .measured = all });
                    }
                }
                if (follows) try self.sites.append(self.allocator, .{ .proc = proc, .stmt = stmt_id });
                if (self.followsResult(@backingInt(assign.proc))) {
                    const first = &self.first_result[@backingInt(assign.proc)];
                    try self.results.append(self.allocator, .{ .target = assign.target, .next = first.* });
                    first.* = .some(@intCast(self.results.items.len - 1));
                }
            },
            .assign_low_level => |assign| {
                const args = store.getLocalSpan(assign.args);
                const effect = store.stmtRow(assign.rc_effect);
                const keeps = effect.consume_args | effect.retain_args;
                if (assign.op == .list_map_prepare_reuse) {
                    // The result is the list it was given.
                    const list = GuardedList.at(args, 0);
                    try self.alias(assign.target, list);
                    if (self.localKind(list) == .list) try self.sites.append(self.allocator, .{ .proc = proc, .stmt = stmt_id });
                    return;
                }
                for (0..args.len) |position| {
                    const arg = GuardedList.at(args, position);
                    if (position == 0 and measures(assign.op)) {
                        const entry = try self.entryOf(arg) orelse continue;
                        try self.use(entry, .{ .measured = 1 });
                    } else if (position >= 64 or (keeps >> @intCast(position)) & 1 != 0) {
                        try self.take(arg);
                    } else {
                        try self.observe(arg);
                    }
                }
            },
            .ret => |ret| {
                if (self.followsResult(proc)) {
                    try self.returned.append(self.allocator, .{ .proc = proc, .value = ret.value });
                } else try self.take(ret.value);
            },
            .join => |join| {
                const extra = store.stmtRowOrDefault(join.extra);
                try self.takeSpan(extra.retained);
                try self.takeSpan(extra.maybe_uninitialized_params);
                try self.takeSpan(extra.maybe_uninitialized_conditions);
            },
            else => try BodyClone.tryForEachStmtRead(store, stmt.*, self, Pass.take),
        }
    }

    /// Whether `op` answers for a list that holds no allocation as well as for
    /// the list itself wherever nothing else reads the list. The two ownership
    /// queries answer zero for it, which states nothing: their answers only
    /// choose how a later operation on the list runs.
    fn measures(op: LIR.LowLevel) bool {
        return switch (op) {
            .list_len, .list_slack_unique, .list_owned_unique => true,
            else => false,
        };
    }

    fn solve(self: *Pass) Allocator.Error!void {
        while (self.work.pop()) |entry| {
            self.entries.items[entry].queued = false;
            const used = self.entries.items[entry].use;
            var cursor = self.entries.items[entry].edges.get();
            while (cursor) |index| {
                const edge = &self.edges.items[index];
                cursor = edge.next.get();
                try self.use(edge.source, used.map(edge, self.store));
            }
        }
    }

    /// The uses of `count` slots of `target` from `first`.
    fn usesAt(self: *const Pass, target: u32, first: u32, count: u32) Use {
        const edge = Edge{ .source = 0, .next = .none, .kind = .{ .stored_in = .{ .first = first, .count = count } } };
        return self.entries.items[target].use.map(&edge, self.store);
    }

    fn rewrite(self: *Pass) Allocator.Error!void {
        for (self.sites.items, 0..) |site, site_index| {
            try self.rewriteSite(site.stmt);
            // The walk collected each procedure's sites together.
            if (site_index + 1 < self.sites.items.len and self.sites.items[site_index + 1].proc == site.proc) continue;
            try self.addFrameLocals(@fromBackingInt(site.proc));
        }
    }

    /// Declare the locals rewriting `proc_id`'s statements added.
    fn addFrameLocals(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        if (self.added.items.len == 0) return;
        try self.copyOperands(self.store.getProcSpecImmediate(proc_id).frame_locals);
        // The added locals are the store's newest, so the inventory stays
        // sorted.
        try self.operands.appendSlice(self.allocator, self.added.items);
        const span = try self.store.addLocalSpan(self.operands.items);
        self.store.getProcSpecPtr(proc_id).frame_locals = span;
        self.added.clearRetainingCapacity();
    }

    fn addLocal(self: *Pass, value: LIR.Local) Allocator.Error!LocalId {
        const local = try self.store.addLocal(value);
        try self.added.append(self.allocator, local);
        return local;
    }

    fn rewriteSite(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        self.before.clearRetainingCapacity();
        var stmt = self.store.getCFStmt(stmt_id);
        switch (stmt) {
            .assign_struct => |*assign| {
                const target = self.index[@backingInt(assign.target)];
                const fields = ProductFields.of(self.store, self.layouts, assign.target).?;
                try self.copyOperands(assign.fields);
                var changed = false;
                for (self.operands.items, 0..) |*operand, position| {
                    const entry = self.index[@backingInt(operand.*)];
                    if (entry == no_entry) continue;
                    const slot_count = self.entries.items[entry].slot_count;
                    const first = fields.slotBase(@intCast(position));
                    if (fields.shape != null and fields.slotBase(@intCast(position + 1)) - first != slot_count) continue;
                    if (try self.stripped(operand.*, self.usesAt(target, first, slot_count))) |local| {
                        operand.* = local;
                        changed = true;
                    }
                }
                if (!changed) return;
                assign.fields = try self.store.addLocalSpan(self.operands.items);
            },
            .set_local => |*assign| {
                const target = self.index[@backingInt(assign.target)];
                if (target == no_entry or !self.consumed(assign.value, .counts)) return;
                assign.value = try self.stripped(assign.value, self.entries.items[target].use) orelse return;
            },
            .assign_low_level => |*assign| {
                const list = GuardedList.at(self.store.getLocalSpan(assign.args), 0);
                const target = self.index[@backingInt(assign.target)];
                if (target == no_entry or !self.consumed(list, .does_not_count)) return;
                try self.copyOperands(assign.args);
                self.operands.items[0] = try self.stripped(list, self.entries.items[target].use) orelse return;
                assign.args = try self.store.addLocalSpan(self.operands.items);
            },
            .assign_call => |*assign| {
                const param_span = self.store.getProcSpecImmediate(assign.proc).args;
                try self.copyOperands(assign.args);
                var changed = false;
                for (self.operands.items, 0..) |*operand, position| {
                    if (position >= param_span.len) break;
                    const entry = self.index[@backingInt(operand.*)];
                    const param = self.index[@backingInt(GuardedList.at(self.store.getLocalSpan(param_span), position))];
                    if (entry == no_entry or param == no_entry or self.entries.items[entry].kind != .list) continue;
                    if (!self.consumed(operand.*, .does_not_count)) continue;
                    if (try self.stripped(operand.*, self.entries.items[param].use)) |local| {
                        operand.* = local;
                        changed = true;
                    }
                }
                if (!changed) return;
                assign.args = try self.store.addLocalSpan(self.operands.items);
            },
            else => unreachable,
        }
        try self.splice(@backingInt(stmt_id), stmt);
    }

    fn copyOperands(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        self.operands.clearRetainingCapacity();
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |position| try self.operands.append(self.allocator, GuardedList.at(locals, position));
    }

    /// Whether something consumes `local`'s value, or the field of the product
    /// it was read out of. A caller can consume what a parameter was given,
    /// and learns what the procedure reads of it only where the parameter is
    /// followed to every read (design.md "Borrowed Read Slots"), so a use that
    /// is not followed asks for `param` to count.
    fn consumed(self: *const Pass, local: LocalId, param: enum { counts, does_not_count }) bool {
        var current = local;
        var slots: u64 = arc_read_slots.allSlots(self.entries.items[self.index[@backingInt(local)]].slot_count);
        while (true) {
            if (self.entries.items[self.index[@backingInt(current)]].use.taken & slots != 0) return true;
            if (self.defs[@backingInt(current)] == no_def) return param == .counts;
            const stmt = self.definition(current) orelse return false;
            if (stmt.* != .assign_ref) return false;
            const assign = stmt.assign_ref;
            if (self.index[@backingInt(assign.op.source)] == no_entry) return false;
            switch (assign.op.kind) {
                .local => if (!arc_read_slots.sameSlots(self.store, current, assign.op.source)) return false,
                .field => {
                    const field = arc_read_slots.fieldSlots(self.store, self.layouts, assign.op.source, assign.op.index, current);
                    slots <<= @intCast(@ctz(field));
                },
                .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return false,
            }
            current = assign.op.source;
        }
    }

    fn define(self: *Pass, stmt: LIR.CFStmt) Allocator.Error!void {
        try self.before.append(self.allocator, stmt);
    }

    /// Read nothing into `local` where every use of it stores it in a slot
    /// nothing reads: its definition is no longer a use of what it read.
    fn emptyDefinition(self: *Pass, local: LocalId) Allocator.Error!void {
        switch (self.localKind(local)) {
            .list, .str, .tag => {},
            .plain, .opaque_rc, .product => return,
            .unknown => unreachable,
        }
        const own = self.entries.items[self.index[@backingInt(local)]].use;
        if (own.read | own.measured != 0) return;
        const def = self.definition(local) orelse return;
        if (def.* != .assign_ref) return;
        const next = def.assign_ref.next;
        const outer = self.before;
        self.before = .empty;
        defer {
            self.before.deinit(self.allocator);
            self.before = outer;
        }
        try self.emptyInto(local);
        var last = self.before.pop().?;
        setNext(&last, next);
        try self.splice(self.defs[@backingInt(local)], last);
    }

    /// Put the statements in `before`, then `stmt`, in the place of `stmt_id`.
    fn splice(self: *Pass, stmt_id: u32, stmt: LIR.CFStmt) Allocator.Error!void {
        const place: CFStmtId = @fromBackingInt(stmt_id);
        const origin = self.store.stmtOrigin(place);
        if (self.before.items.len == 0) return self.store.replaceCFStmt(place, stmt, origin);
        var next = try self.store.addCFStmt(stmt, origin);
        var index = self.before.items.len;
        while (index != 0) {
            index -= 1;
            const added = &self.before.items[index];
            setNext(added, next);
            if (index == 0) {
                try self.store.replaceCFStmt(place, added.*, origin);
            } else next = try self.store.addCFStmt(added.*, origin);
        }
    }

    fn setNext(stmt: *LIR.CFStmt, next: CFStmtId) void {
        switch (stmt.*) {
            inline .assign_ref, .assign_list, .assign_literal, .assign_low_level, .assign_struct, .assign_tag => |*assign| assign.next = next,
            else => unreachable,
        }
    }

    /// A value for `local` to be stored as, whose slots `uses` does not read
    /// hold nothing, defined in `before`. Null when every slot is read.
    fn stripped(self: *Pass, local: LocalId, uses: Use) Allocator.Error!?LocalId {
        const store = self.store;
        if (@backingInt(local) < self.defs.len) try self.emptyDefinition(local);
        const value = store.getLocal(local);
        switch (self.localKind(local)) {
            .list => {
                if (uses.read != 0 or self.holdsNothing(local)) return null;
                const empty = try self.emptyValue(value.layout_idx);
                if (uses.measured == 0) return empty;
                const len = try self.addLocal(.{ .layout_idx = .u64 });
                try self.define(try self.lowLevel(len, .list_len, &.{local}));
                const sized = try self.addLocal(value);
                try self.define(try self.lowLevel(sized, .list_set_len_unsafe, &.{ empty, len }));
                return sized;
            },
            .str, .tag => {
                if (uses.read | uses.measured != 0 or self.holdsNothing(local)) return null;
                return try self.emptyValue(value.layout_idx);
            },
            .product => {
                const product = ProductFields.of(store, self.layouts, local).?;
                // A dynamic product's fields are read through its descriptors.
                if (product.shape != null) return null;
                // Every slot no use of the local reads was already left empty
                // where a statement here built it.
                var needed = uses;
                if (self.builtHere(local)) |own| {
                    needed.read |= ~own.read;
                }
                if (!self.hasStrippable(product, needed)) return null;
                var fields = std.ArrayList(LocalId).empty;
                defer fields.deinit(self.allocator);
                const struct_idx = self.layouts.getLayout(product.layout_idx).getStruct().idx;
                var count: u32 = 0;
                for (0..product.len()) |position| {
                    if (!product.at(@intCast(position)).is_padding) count += 1;
                }
                for (0..count) |field_index| {
                    const field_layout = self.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, @intCast(field_index));
                    const stored = self.narrowed(needed, product, @intCast(field_index), field_layout);
                    if (self.emptyFor(field_layout, stored)) {
                        try fields.append(self.allocator, try self.emptyValue(field_layout));
                        continue;
                    }
                    const field = try self.addLocal(.{ .layout_idx = field_layout });
                    try self.define(.{ .assign_ref = .{ .target = field, .op = .field(local, @intCast(field_index)), .next = undefined } });
                    try fields.append(self.allocator, try self.stripped(field, stored) orelse field);
                }
                const rebuilt = try self.addLocal(value);
                try self.define(.{ .assign_struct = .{ .target = rebuilt, .fields = try store.addLocalSpan(fields.items), .next = undefined } });
                return rebuilt;
            },
            .plain, .opaque_rc => return null,
            .unknown => unreachable,
        }
    }

    /// The uses of `local` when its one definition is a statement here that
    /// builds it, else null.
    fn builtHere(self: *const Pass, local: LocalId) ?Use {
        if (@backingInt(local) >= self.defs.len or self.defs[@backingInt(local)] == many_defs) return null;
        const entry = &self.entries.items[self.index[@backingInt(local)]];
        return if (entry.built) entry.use else null;
    }

    /// The one statement defining `local`, unless a rewrite put another
    /// definition in its place.
    fn definition(self: *const Pass, local: LocalId) ?*const LIR.CFStmt {
        if (@backingInt(local) >= self.defs.len) return null;
        const def = self.defs[@backingInt(local)];
        if (def == no_def or def == many_defs) return null;
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(def));
        return if (BodyClone.definedTarget(stmt.*) == local) stmt else null;
    }

    /// The uses of the slots of `product`'s field `index`.
    fn narrowed(self: *const Pass, uses: Use, product: ProductFields, index: u32, field_layout: layout_mod.Idx) Use {
        const count = self.layouts.ownershipSlotCount(field_layout);
        const edge = Edge{ .source = 0, .next = .none, .kind = .{ .stored_in = .{ .first = product.slotBase(index), .count = count } } };
        return uses.map(&edge, self.store);
    }

    /// Whether a value of its own that nothing reads or measures is stored.
    fn emptyFor(self: *Pass, field_layout: layout_mod.Idx, uses: Use) bool {
        return switch (self.layoutKind(field_layout)) {
            .list, .str, .tag => uses.read | uses.measured == 0,
            .plain, .opaque_rc, .product => false,
            .unknown => unreachable,
        };
    }

    /// Whether `emptyValue` can build a value of this layout.
    fn canBeEmpty(self: *const Pass, layout_idx: layout_mod.Idx) bool {
        const layout = self.layouts.getLayout(layout_idx);
        return switch (layout.tag) {
            .list => true,
            .tag_union => self.emptyVariant(layout) != null,
            .struct_ => {
                const fields = self.layouts.getStructInfo(layout).fields;
                for (0..fields.len) |position| {
                    const field = fields.get(position);
                    if (!field.is_padding and !self.canBeEmpty(field.layout)) return false;
                }
                return true;
            },
            .scalar => switch (layout.getScalar().tag) {
                .str, .int, .frac => true,
                .opaque_ptr, .vector => false,
            },
            .box, .box_of_zst, .list_of_zst, .closure, .erased_callable, .zst, .ptr, .hole, .dynamic => false,
        };
    }

    /// The first variant of a tag union layout that has no payload, or whose
    /// payload `emptyValue` can build.
    fn emptyVariant(self: *const Pass, layout: layout_mod.Layout) ?u32 {
        const variants = self.layouts.getTagUnionInfo(layout).variants;
        for (0..variants.len) |variant| {
            if (self.layouts.isZeroSized(self.layouts.getLayout(variants.get(variant).payload_layout))) return @intCast(variant);
        }
        for (0..variants.len) |variant| {
            if (self.canBeEmpty(variants.get(variant).payload_layout)) return @intCast(variant);
        }
        return null;
    }

    /// Define, in `before`, a value of this layout that holds no allocation.
    fn emptyValue(self: *Pass, layout_idx: layout_mod.Idx) Allocator.Error!LocalId {
        const target = try self.addLocal(.{ .layout_idx = layout_idx });
        try self.emptyInto(target);
        return target;
    }

    fn emptyInto(self: *Pass, target: LocalId) Allocator.Error!void {
        const layout_idx = self.store.getLocal(target).layout_idx;
        const layout = self.layouts.getLayout(layout_idx);
        switch (layout.tag) {
            .list => try self.define(.{ .assign_list = .{ .target = target, .elems = .empty(), .next = undefined } }),
            .tag_union => {
                const variant = self.emptyVariant(layout).?;
                const payload_layout = self.layouts.getTagUnionInfo(layout).variants.get(variant).payload_layout;
                const payload: ?LocalId = if (self.layouts.isZeroSized(self.layouts.getLayout(payload_layout))) null else try self.emptyValue(payload_layout);
                try self.define(.{ .assign_tag = .{ .target = target, .variant_index = variant, .discriminant = variant, .payload = payload, .next = undefined } });
            },
            .struct_ => {
                const struct_idx = layout.getStruct().idx;
                const all = self.layouts.getStructInfo(layout).fields;
                var count: u32 = 0;
                for (0..all.len) |position| count += @intFromBool(!all.get(position).is_padding);
                const fields = try self.allocator.alloc(LocalId, count);
                defer self.allocator.free(fields);
                for (fields, 0..) |*field, index| field.* = try self.emptyValue(self.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, @intCast(index)));
                try self.define(.{ .assign_struct = .{ .target = target, .fields = try self.store.addLocalSpan(fields), .next = undefined } });
            },
            .scalar => try self.define(.{ .assign_literal = .{ .target = target, .value = try self.emptyScalar(layout_idx, layout.getScalar()), .next = undefined } }),
            .box, .box_of_zst, .list_of_zst, .closure, .erased_callable, .zst, .ptr, .hole, .dynamic => unreachable,
        }
    }

    fn emptyScalar(self: *Pass, layout_idx: layout_mod.Idx, scalar: layout_mod.Scalar) Allocator.Error!LIR.LiteralValue {
        return switch (scalar.tag) {
            .str => .{ .str_literal = .{ .backing = try self.store.insertString(""), .offset = 0, .len = 0 } },
            .int => switch (scalar.getInt()) {
                .u128, .i128 => .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = 0, .layout_idx = layout_idx }) },
                .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64 => .{ .i64_literal = .{ .value = 0, .layout_idx = layout_idx } },
            },
            .frac => switch (scalar.getFrac()) {
                .f32 => .{ .f32_literal = 0 },
                .f64 => .{ .f64_literal = 0 },
                .dec => .{ .dec_literal = 0 },
            },
            .opaque_ptr, .vector => unreachable,
        };
    }

    /// Whether `stripped` would leave some slot of `product` empty.
    fn hasStrippable(self: *Pass, product: ProductFields, uses: Use) bool {
        for (0..product.len()) |position| {
            const field = product.at(@intCast(position));
            if (field.is_padding) continue;
            const stored = self.narrowed(uses, product, field.index, field.layout);
            switch (self.layoutKind(field.layout)) {
                .list => if (stored.read == 0) return true,
                .str, .tag => if (stored.read | stored.measured == 0) return true,
                .product => {
                    const nested = ProductFields{ .store = self.store, .layouts = self.layouts, .layout_idx = field.layout, .shape = null };
                    if (self.hasStrippable(nested, stored)) return true;
                },
                .plain, .opaque_rc => {},
                .unknown => unreachable,
            }
        }
        return false;
    }

    /// Whether `local`'s one definition builds a list or string without an
    /// allocation.
    fn holdsNothing(self: *const Pass, local: LocalId) bool {
        const def = self.definition(local) orelse return false;
        return switch (def.*) {
            .assign_list => |assign| assign.elems.isEmpty(),
            .assign_tag => |assign| assign.payload == null or self.emptied(local),
            .assign_literal => true,
            else => false,
        };
    }

    /// Whether every use of `local` leaves it unread, so that
    /// `emptyDefinition` defined it as holding nothing.
    fn emptied(self: *const Pass, local: LocalId) bool {
        const own = self.entries.items[self.index[@backingInt(local)]].use;
        return own.read | own.measured == 0;
    }

    fn lowLevel(self: *Pass, target: LocalId, op: LIR.LowLevel, args: []const LocalId) Allocator.Error!LIR.CFStmt {
        return .{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.store.addRcEffect(op.rcEffect()),
            .args = try self.store.addLocalSpan(args),
            .next = undefined,
        } };
    }
};
