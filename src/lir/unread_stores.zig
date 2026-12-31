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
//! those flows until nothing changes. It also says which slots a procedure may
//! change, and which ones a caller may change once they come back in a result.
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
const decided_returns = @import("decided_returns.zig");
const early_part_reads = @import("early_part_reads.zig");
const outcome_rereads = @import("outcome_rereads.zig");
const PruneProcParams = @import("prune_proc_params.zig");

const DynOps = core.DynOps;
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
    /// The slot's value may be updated before its procedure returns, or goes
    /// where nothing here follows it. Always also in `taken`.
    changed: u64 = 0,
    /// Of a tag union in `changed`, the slots of its payload that may be
    /// updated: every one of them where that is not known.
    changed_inside: u64 = 0,
    /// The slot's value may be in what its procedure returns, and a caller may
    /// update it there.
    changed_after: u64 = 0,

    const everything = ~@as(u64, 0);

    fn whole(slots: u64) Use {
        return .{ .read = slots, .taken = slots, .changed = slots, .changed_inside = everything };
    }

    /// The slots are stored somewhere that is followed on its own, or handed
    /// to the caller.
    fn stored(slots: u64) Use {
        return .{ .read = slots, .taken = slots };
    }

    fn merged(self: Use, other: Use) Use {
        return .{ .read = self.read | other.read, .measured = self.measured | other.measured, .taken = self.taken | other.taken, .changed = self.changed | other.changed, .changed_inside = self.changed_inside | other.changed_inside, .changed_after = self.changed_after | other.changed_after };
    }

    fn map(self: Use, edge: *const Edge, store: *const LirStore) Use {
        switch (edge.kind) {
            .payload => |payload| {
                var passed: Use = .{ .changed_after = if (self.changed_after == 0) 0 else payload.slots };
                if (self.changed == 0) return passed;
                passed.changed = payload.slots;
                passed.changed_inside = everything;
                if (payload.first) |first| switch (payload.direction) {
                    .stored => passed.changed &= self.changed_inside >> first,
                    .read => passed.changed_inside = self.changed << first,
                };
                return passed;
            },
            .returned_apart => |slots| return .{ .changed_after = if (self.changed | self.changed_after == 0) 0 else slots },
            .lent => unreachable, // `Pass.passed` settles what the call's argument is given back in
            .same, .returned, .field_of, .stored_in, .argument => {},
        }
        const changed = if (edge.kind == .returned) 0 else edge.slots(store, self.changed);
        return .{
            .changed_after = switch (edge.kind) {
                .returned => self.changed | self.changed_after,
                .argument => 0,
                .same, .field_of, .stored_in => edge.slots(store, self.changed_after),
                .payload, .returned_apart, .lent => unreachable, // settled above
            },
            .read = edge.slots(store, self.read),
            .measured = edge.slots(store, self.measured),
            .taken = edge.slots(store, self.taken),
            .changed = changed,
            .changed_inside = if (changed == 0) 0 else if (edge.kind == .same) self.changed_inside else everything,
        };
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
        /// The source is a call's argument, and the target the parameter
        /// that takes it.
        argument: Argument,
        /// The target is a call's result, and the source an argument it can
        /// be, or be read out of.
        lent: Lent,
        /// The source is returned, and the target is a call's result, which
        /// the caller changes only after the procedure is done with it.
        returned,
        /// As `returned`, where the slots of the two do not match. These are
        /// the source's.
        returned_apart: u64,
        /// One of the two is a tag union or a dynamic value, and the other its
        /// payload or a component of it. The one that holds the other reads
        /// and takes it where it is built, and is read and taken where the
        /// other is read out of it; a change to either changes these slots of
        /// the source.
        payload: Payload,
    },

    const Argument = struct {
        slots: ParamSlots,
        /// The entry of the call's result.
        result: collections.OptionalU32,
    };

    const Lent = struct {
        slots: ParamSlots,
        /// The entry of the parameter.
        param: u32,
    };

    const Payload = struct {
        slots: u64,
        direction: Direction,
        /// The payload's first slot among those of all that the tag's variant
        /// holds, where that is known.
        first: ?u6,

        /// Whether the source is stored in the target, or the target read out
        /// of it.
        const Direction = enum { stored, read };
    };

    const Range = struct { first: u32, count: u32 };

    /// The source's slots that a use of `target_slots` uses.
    fn slots(self: *const Edge, store: *const LirStore, target_slots: u64) u64 {
        return switch (self.kind) {
            .same, .returned => target_slots,
            .payload, .returned_apart, .lent => unreachable, // `Use.map` and `Pass.passed` settle what these pass on
            .field_of => |range| (target_slots & arc_read_slots.allSlots(range.count)) << @intCast(range.first),
            .stored_in => |range| (target_slots >> @intCast(range.first)) & arc_read_slots.allSlots(range.count),
            .argument => |argument| argument.slots.read(store, target_slots).?,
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
    /// A tag union whose every variant holds something.
    full_tag,
    /// A product of at most 64 ownership slots.
    product,
    /// A value whose type its procedure knows only by descriptor, held in one
    /// slot.
    dynamic,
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
    /// Some record built here holds the local.
    is_stored: bool = false,
    /// The local's one definition was replaced by one that holds nothing.
    emptied: bool = false,
    /// The flows into this local.
    edges: collections.OptionalU32 = .none,
};

/// Notices a walk from definition to definition that goes around in a cycle,
/// as it does from a local a loop hands on to itself: it comes back to the
/// local remembered after as many steps as the cycle is long.
const Trail = struct {
    remembered: LocalId,
    steps: usize = 0,

    /// Whether the walk, now at `local`, was there before.
    fn isCycle(self: *Trail, local: LocalId) bool {
        if (local == self.remembered) return true;
        self.steps += 1;
        if (std.math.isPowerOfTwo(self.steps)) self.remembered = local;
        return false;
    }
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
    try pass.decideReturns();
    try pass.rewrite();
    try pass.readPartsEarly();
    // What is read back out of a record has to be in it, so this comes after
    // the rewrite left out what the callee does not read.
    try pass.rereadOutcomes();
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
    /// Each local's single definition.
    defs: []u32 = &.{},
    /// Results of the direct calls of each procedure, chained by callee, and
    /// what each procedure returns.
    results: std.ArrayList(Result) = .empty,
    first_result: []collections.OptionalU32 = &.{},
    returned: std.ArrayList(Returned) = .empty,
    /// Statements that can store a value in a slot nothing reads.
    sites: std.ArrayList(Site) = .empty,
    /// Direct calls given a product.
    calls: std.ArrayList(Call) = .empty,
    /// Direct calls given a tag union.
    tag_calls: std.ArrayList(Call) = .empty,
    /// Direct calls given a list or a string.
    list_calls: std.ArrayList(Call) = .empty,
    /// Direct calls whose procedure returns their result at once.
    returned_calls: std.ArrayList(Site) = .empty,
    /// The statement now holding each rewritten call that others were put in
    /// front of.
    moved_calls: collections.DenseMapUnmanaged(CFStmtId, CFStmtId) = .empty,
    work: std.ArrayList(u32) = .empty,
    /// The statements that go before the one being rewritten, and its new
    /// operands.
    before: std.ArrayList(LIR.CFStmt) = .empty,
    operands: std.ArrayList(LocalId) = .empty,
    /// Whether statements of the procedure being rewritten were added or
    /// replaced.
    is_spliced: bool = false,
    /// Locals added to the procedure being rewritten.
    added: std.ArrayList(LocalId) = .empty,
    /// The records and tags the current `shareOf` has looked into, and the slots
    /// it was asked about in each.
    shared_builds: collections.DenseMapUnmanaged(LocalId, u64) = .empty,

    const Site = struct { proc: u32, stmt: CFStmtId };
    const Call = struct { proc: u32, stmt: CFStmtId, arg: LocalId, position: u32 };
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
        self.calls.deinit(self.allocator);
        self.tag_calls.deinit(self.allocator);
        self.list_calls.deinit(self.allocator);
        self.returned_calls.deinit(self.allocator);
        self.moved_calls.deinit(self.allocator);
        self.work.deinit(self.allocator);
        self.before.deinit(self.allocator);
        self.operands.deinit(self.allocator);
        self.added.deinit(self.allocator);
        self.shared_builds.deinit(self.allocator);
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
                    .full_tag,
                .struct_ => if (!self.layouts.layoutContainsRefcounted(layout))
                    .plain
                else if (self.layouts.ownershipSlotCount(layout_idx) > 64)
                    .opaque_rc
                else
                    .product,
                .scalar,
                .box,
                .box_of_zst,
                .list_of_zst,
                .closure,
                .erased_callable,
                .zst,
                .ptr,
                .hole,
                .dynamic,
                => if (layout_idx == .str)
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
        if (value.product == .none) return if (value.dyn != null) .dynamic else self.layoutKind(value.layout_idx);
        return if (arc_read_slots.trackedSlotCount(self.store, self.layouts, local) != null) .product else .opaque_rc;
    }

    /// The entry of `local`, or null when it is not followed.
    fn entryOf(self: *Pass, local: LocalId) Allocator.Error!?u32 {
        const known = self.index[@backingInt(local)];
        if (known != no_entry) return known;
        const kind = self.localKind(local);
        const slot_count: u32 = switch (kind) {
            .plain, .opaque_rc => return null,
            .list, .str, .tag, .full_tag, .dynamic => 1,
            .product => ProductFields.of(self.store, self.layouts, local).?.slotCount(),
            .unknown => unreachable, // layoutKind settles every kind it returns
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
        item.use = before.merged(used);
        if (item.queued or std.meta.eql(before, item.use)) return;
        item.queued = true;
        try self.work.append(self.allocator, entry);
    }

    fn take(self: *Pass, local: LocalId) Allocator.Error!void {
        const entry = try self.entryOf(local) orelse return;
        try self.use(entry, .whole(self.slotsOf(entry)));
    }

    /// `local` is stored somewhere followed on its own, or handed to the
    /// caller.
    fn keep(self: *Pass, local: LocalId) Allocator.Error!void {
        const entry = try self.entryOf(local) orelse return;
        try self.use(entry, .stored(self.slotsOf(entry)));
    }

    /// Where `payload` lies among the slots of all that a variant of `tag`
    /// holds: at the first where it is all of it, else at those of its payload
    /// `index`. Null where the layouts do not say.
    fn payloadSlot(self: *const Pass, tag: LocalId, payload: LocalId, variant_index: u32, index: ?u32) ?u6 {
        const union_layout = self.layouts.getLayout(self.store.getLocal(tag).layout_idx);
        if (union_layout.tag != .tag_union) return null;
        const held = self.layouts.getTagUnionInfo(union_layout).variants.get(variant_index).payload_layout;
        if (held == self.store.getLocal(payload).layout_idx) return 0;
        if (self.layouts.getLayout(held).tag != .struct_ or self.layouts.ownershipSlotCount(held) > 64) return null;
        return std.math.cast(u6, self.layouts.ownershipSlotBase(held, index orelse return null));
    }

    /// Follow what changes `payload`, stored in or read out of the tag union
    /// or dynamic value `tag`, in the direction of the value. `first` is its
    /// first slot among those of all that the tag's variant holds, if known.
    fn followPayload(self: *Pass, tag: LocalId, payload: LocalId, direction: Edge.Payload.Direction, first: ?u6) Allocator.Error!void {
        const from, const into = switch (direction) {
            .stored => .{ payload, tag },
            .read => .{ tag, payload },
        };
        const source = try self.entryOf(from) orelse return;
        if (try self.entryOf(into)) |target| {
            try self.keep(from);
            try self.flow(target, source, .{ .payload = .{ .slots = self.slotsOf(source), .direction = direction, .first = first } });
        } else if (self.localKind(into) == .plain) {
            try self.keep(from);
        } else {
            try self.take(from);
        }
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
            while (try walk.next()) |stmt_id| {
                try self.note(@intCast(proc_index), stmt_id);
            }
        }
        for (self.returned.items) |returned| {
            var cursor = self.first_result[returned.proc].get();
            while (cursor) |index| {
                const result = self.results.items[index];
                if (try self.entryOf(returned.value)) |source| {
                    const target = try self.entryOf(result.target);
                    if (target != null and arc_read_slots.sameSlots(self.store, result.target, returned.value)) {
                        try self.flow(target.?, source, .returned);
                    } else {
                        try self.keep(returned.value);
                        if (target) |entry| try self.flow(entry, source, .{ .returned_apart = self.slotsOf(source) });
                    }
                }
                cursor = result.next.get();
            }
        }
    }

    /// Whether every use of what `proc` returns is a direct call's result in
    /// this program, and what the procedure compiles to may depend on them.
    fn followsResult(self: *const Pass, proc: u32) bool {
        return !self.entered.isSet(proc) and PruneProcParams.mayChangeParams(self.store.getProcSpecImmediate(@fromBackingInt(proc)));
    }

    fn noteDefinition(self: *Pass, stmt: CFStmtId) void {
        const target = BodyClone.definedTarget(self.store.getCFStmtImmediate(stmt).*) orelse return;
        const def = &self.defs[@backingInt(target)];
        def.* = if (def.* == no_def) @backingInt(stmt) else many_defs;
    }

    /// Find the definitions of the locals of `proc` again, whose statements
    /// changed.
    fn redefine(self: *Pass, proc: LIR.LirProcSpecId) Allocator.Error!void {
        const known = self.defs.len;
        if (known < self.store.localCount()) {
            self.defs = try self.allocator.realloc(self.defs, self.store.localCount());
            @memset(self.defs[known..], no_def);
        }
        var stmts = std.ArrayList(CFStmtId).empty;
        defer stmts.deinit(self.allocator);
        var walk = try BodyClone.ReachableStmts.initWithAllocator(self.store, self.store.getProcSpecImmediate(proc).body.get().?, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt| {
            try stmts.append(self.allocator, stmt);
            if (BodyClone.definedTarget(self.store.getCFStmtImmediate(stmt).*)) |target| self.defs[@backingInt(target)] = no_def;
        }
        for (stmts.items) |stmt| self.noteDefinition(stmt);
    }

    fn note(self: *Pass, proc: u32, stmt_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const stmt = store.getCFStmtImmediate(stmt_id);
        self.noteDefinition(stmt_id);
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
                    .tag_payload => try self.followPayload(assign.op.source, assign.target, .read, self.payloadSlot(assign.op.source, assign.target, assign.op.variant_index, assign.op.index)),
                    .tag_payload_struct => try self.followPayload(assign.op.source, assign.target, .read, self.payloadSlot(assign.op.source, assign.target, assign.op.variant_index, null)),
                    .list_reinterpret, .nominal => try self.take(assign.op.source),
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
                    self.entries.items[entry].is_stored = true;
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
                const after = store.getCFStmtImmediate(assign.next);
                if (after.* == .ret and after.ret.value == assign.target and decided_returns.hasOutcomes(store, self.layouts, assign.target)) {
                    try self.returned_calls.append(self.allocator, .{ .proc = proc, .stmt = stmt_id });
                }
                for (0..args.len) |position| {
                    const arg = GuardedList.at(args, position);
                    const entry = try self.entryOf(arg) orelse continue;
                    const noted = Call{ .proc = proc, .stmt = stmt_id, .arg = arg, .position = @intCast(position) };
                    switch (self.entries.items[entry].kind) {
                        .product => try self.calls.append(self.allocator, noted),
                        .tag, .full_tag => try self.tag_calls.append(self.allocator, noted),
                        .list, .str => try self.list_calls.append(self.allocator, noted),
                        .dynamic => {},
                        .plain, .opaque_rc, .unknown => unreachable, // `entryOf` follows none of these
                    }
                    if (position >= params.len) {
                        try self.take(arg);
                        continue;
                    }
                    const slots = self.slotsGiven(assign, position);
                    if (slots == null) {
                        try self.take(arg);
                    } else if (callee.body.get() != null) {
                        const param = try self.entryOf(GuardedList.at(params, position)) orelse {
                            try self.take(arg);
                            continue;
                        };
                        const result = try self.entryOf(assign.target);
                        try self.flow(param, entry, .{ .argument = .{ .slots = slots.?, .result = if (result) |index| .some(index) else .none } });
                        if (result) |index| try self.flow(index, entry, .{ .lent = .{ .slots = slots.?, .param = param } });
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
                        try self.use(entry, .{ .read = read, .taken = read, .changed = read, .measured = all });
                    }
                }
                if (follows) try self.sites.append(self.allocator, .{ .proc = proc, .stmt = stmt_id });
                if (callee.body.get() != null) {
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
                try self.returned.append(self.allocator, .{ .proc = proc, .value = ret.value });
                if (!self.followsResult(proc)) try self.keep(ret.value);
            },
            .assign_tag => |assign| if (assign.payload) |payload| try self.followPayload(assign.target, payload, .stored, self.payloadSlot(assign.target, payload, assign.variant_index, null)),
            .dyn => |dyn_stmt| try self.noteDyn(dyn_stmt.target, store.stmtRow(dyn_stmt.data)),
            .join => |join| {
                const extra = store.stmtRowOrDefault(join.extra);
                try self.takeSpan(extra.retained);
                try self.takeSpan(extra.maybe_uninitialized_params);
                try self.takeSpan(extra.maybe_uninitialized_conditions);
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .crash,
            => try BodyClone.tryForEachStmtRead(store, stmt.*, self, Pass.take),
        }
    }

    /// What a dynamic operation does with its operands.
    fn noteDyn(self: *Pass, defined: ?LocalId, op: LIR.DynOp) Allocator.Error!void {
        const store = self.store;
        const operands = DynOps.Operands.of(op);
        switch (DynOps.ownership(op)) {
            .none, .borrow_operands => try operands.each(store, self, Pass.observe),
            .count_component, .call_erased => try operands.each(store, self, Pass.take),
            .alias => |source| try self.alias(defined.?, source),
            .borrow_component => |source| if (op == .list_item_addr or self.localKind(defined.?) == .plain) {
                try self.observe(source);
            } else {
                try self.followPayload(source, defined.?, .read, null);
            },
            .construct => switch (op) {
                .record => |record| try self.followStored(defined.?, record.fields),
                .record_update => |update| {
                    try self.followPayload(defined.?, update.base, .stored, null);
                    try self.followStored(defined.?, update.values);
                },
                .tag => |tag| try self.followStored(defined.?, tag.payloads),
                .list, .box, .closure => try operands.each(store, self, Pass.take),
                .frame_alloc, .erased_slot, .table_entry, .copy, .field_addr, .count_field, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .eq, .hash, .inspect, .call_erased, .view, .adapt => unreachable, // only these operations construct a value
            },
        }
    }

    /// Follow what changes each of `values`, stored in the value `target`.
    fn followStored(self: *Pass, target: LocalId, values: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(values);
        for (0..locals.len) |position| try self.followPayload(target, GuardedList.at(locals, position), .stored, null);
    }

    /// Whether `op` answers for a list that holds no allocation as well as for
    /// the list itself wherever nothing else reads the list. The two ownership
    /// queries answer zero for it, which states nothing: their answers only
    /// choose how a later operation on the list runs.
    fn measures(op: LIR.LowLevel) bool {
        return op == .list_len or op == .list_slack_unique or op == .list_owned_unique;
    }

    /// What `edge` passes on to its source of the uses of its target.
    fn passed(self: *const Pass, used: Use, edge: *const Edge) Use {
        const slots, const param_use, const result_use = switch (edge.kind) {
            .argument => |argument| .{ argument.slots, used, if (argument.result.get()) |result| self.entries.items[result].use else return used.map(edge, self.store) },
            .lent => |lent| .{ lent.slots, self.entries.items[lent.param].use, used },
            .same, .field_of, .stored_in, .returned, .returned_apart, .payload => return used.map(edge, self.store),
        };
        // What the callee returns of the argument is changed where the
        // call's result is.
        const given_back = slots.read(self.store, param_use.changed_after).?;
        var argument_use: Use = if (edge.kind == .argument) used.map(edge, self.store) else .{};
        if (given_back == 0) return argument_use;
        if (result_use.changed != 0) {
            argument_use.taken |= given_back;
            argument_use.read |= given_back;
            argument_use.changed |= given_back;
            argument_use.changed_inside = Use.everything;
        }
        if (result_use.changed_after != 0) argument_use.changed_after |= given_back;
        return argument_use;
    }

    fn solve(self: *Pass) Allocator.Error!void {
        while (self.work.pop()) |entry| {
            self.entries.items[entry].queued = false;
            const used = self.entries.items[entry].use;
            var cursor = self.entries.items[entry].edges.get();
            while (cursor) |index| {
                const edge = &self.edges.items[index];
                cursor = edge.next.get();
                try self.use(edge.source, self.passed(used, edge));
            }
        }
    }

    /// Where a returned call may change something the procedure was given while
    /// the procedure still holds the rest, switch on its result before returning
    /// it (`decided_returns.zig`).
    fn decideReturns(self: *Pass) Allocator.Error!void {
        var calls = std.ArrayList(decided_returns.Call).empty;
        defer calls.deinit(self.allocator);
        for (self.returned_calls.items) |site| {
            const proc: LIR.LirProcSpecId = @fromBackingInt(site.proc);
            if (BodyClone.editableProcBody(self.store, proc) == null or !try self.changesSomeOfParams(proc, site.stmt)) continue;
            try calls.append(self.allocator, .{ .proc = proc, .stmt = site.stmt });
        }
        try decided_returns.run(self.allocator, self.store, self.layouts, calls.items);
    }

    /// Whether the callee of `call` may change a part of a parameter of `proc`,
    /// which holds the call, or a whole one while `proc` keeps another.
    fn changesSomeOfParams(self: *Pass, proc: LIR.LirProcSpecId, call: CFStmtId) Allocator.Error!bool {
        const assign = &self.store.getCFStmtImmediate(call).assign_call;
        const callee = self.store.getProcSpecImmediate(assign.proc);
        const callee_params = self.store.getLocalSpan(callee.args);
        const args = self.store.getLocalSpan(assign.args);
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc).args);
        var changes_param = false;
        for (0..@min(args.len, callee_params.len)) |position| {
            const arg = GuardedList.at(args, position);
            if (self.index[@backingInt(arg)] == no_entry) continue;
            if (self.paramUse(callee, position).changed == 0) continue;
            for (0..params.len) |index| {
                switch (try self.shareOf(arg, GuardedList.at(params, index), try self.readBy(proc, call, position))) {
                    .nothing => {},
                    .part => return true,
                    .whole => changes_param = true,
                }
            }
        }
        if (!changes_param) return false;
        for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            const entry = self.index[@backingInt(param)];
            if (entry == no_entry) continue;
            const item = &self.entries.items[entry];
            // A parameter that is only looked at belongs to the caller
            // throughout.
            if (item.use.taken == 0 and !item.is_stored) continue;
            for (0..args.len) |position| {
                const is_taken = position >= callee_params.len or self.paramUse(callee, position).taken != 0;
                if (is_taken and try self.shareOf(GuardedList.at(args, position), param, try self.readBy(proc, call, position)) != .nothing) break;
            } else return true;
        }
        return false;
    }

    /// What `callee` does with the slots of its parameter at `position`.
    fn paramUse(self: *const Pass, callee: *const LIR.LirProcSpec, position: usize) Use {
        const all = ~@as(u64, 0);
        if (callee.body.get() == null) return .whole(arc_read_slots.publishedReads(self.store, callee, position) orelse all);
        const param = self.index[@backingInt(GuardedList.at(self.store.getLocalSpan(callee.args), position))];
        return if (param == no_entry) .whole(all) else self.entries.items[param].use;
    }

    /// The slots of `call`'s argument at `position` whose value the callee
    /// reads, where the argument is a record built here.
    fn readBy(self: *Pass, proc: LIR.LirProcSpecId, call: CFStmtId, position: usize) Allocator.Error!u64 {
        const arg = GuardedList.at(self.store.getLocalSpan(self.store.getCFStmtImmediate(call).assign_call.args), position);
        if (self.index[@backingInt(arg)] == no_entry) return Use.everything;
        const build = self.definition((try self.originOf(arg) orelse return Use.everything).value) orelse return Use.everything;
        if (build.* != .assign_struct) return Use.everything;
        return self.takenBy(.{ .proc = @backingInt(proc), .stmt = call, .arg = arg, .position = @intCast(position) }).read;
    }

    /// How much of `param` the value of `local` holds, as itself or in what it
    /// was built of. Of a record built here only the slots in `read` count: the
    /// others will hold nothing.
    fn shareOf(self: *Pass, local: LocalId, param: LocalId, read: u64) Allocator.Error!Share {
        self.shared_builds.clearRetainingCapacity();
        return self.shareWithin(local, param, read);
    }

    const Share = enum { nothing, part, whole };

    fn shareWithin(self: *Pass, local: LocalId, param: LocalId, read: u64) Allocator.Error!Share {
        const origin = try self.originOf(local) orelse return .nothing;
        if (origin.value == param) {
            if (self.defs[@backingInt(param)] != no_def) return .nothing;
            if (origin.is_part) return .part;
            return if (try self.isAll(param, read)) .whole else .part;
        }
        const build = self.definition(origin.value) orelse return .nothing;
        if (build.* != .assign_tag and build.* != .assign_struct) return .nothing;
        // A loop can build a value out of what it built the last time around,
        // and one value can lie in another in several places.
        const seen = try self.shared_builds.getOrPut(self.allocator, origin.value);
        if (!seen.found_existing) {
            seen.value_ptr.* = read;
        } else {
            if (read & ~seen.value_ptr.* == 0) return .nothing;
            seen.value_ptr.* |= read;
        }
        if (build.* == .assign_tag) return if (build.assign_tag.payload) |payload| self.shareWithin(payload, param, Use.everything) else .nothing;
        const is_product = self.localKind(origin.value) == .product;
        const fields = self.store.getLocalSpan(build.assign_struct.fields);
        for (0..fields.len) |index| {
            const field = GuardedList.at(fields, index);
            const within = if (is_product) within: {
                const slots = self.heldSlots(field) orelse 1;
                const shown = self.withinField(origin.value, @intCast(index), field, slots, read);
                // Nothing the callee reads lies in this field.
                if (shown == 0) continue;
                break :within if (shown == slots) Use.everything else shown;
            } else Use.everything;
            const share = try self.shareWithin(field, param, within);
            if (share != .nothing) return share;
        }
        return .nothing;
    }

    /// Whether `slots` are every slot of `local` that can hold a unit.
    fn isAll(self: *Pass, local: LocalId, slots: u64) Allocator.Error!bool {
        if (slots == Use.everything or self.localKind(local) != .product) return true;
        return try arc_read_slots.refcountedSlots(self.allocator, self.store, self.layouts, local) & ~slots == 0;
    }

    const Origin = struct {
        value: LocalId,
        /// The followed local is only a part of `value`.
        is_part: bool = false,
    };

    /// What `local` names, or was read out of: the first value on the way that
    /// is neither a copy of another nor read out of one. Null when a loop hands
    /// the value on to itself.
    fn originOf(self: *Pass, local: LocalId) Allocator.Error!?Origin {
        var origin = Origin{ .value = local };
        var trail = Trail{ .remembered = local };
        while (self.definition(origin.value)) |stmt| {
            origin.value = BodyClone.copiedLocal(stmt.*) orelse source: {
                if (stmt.* != .assign_ref) return origin;
                const op = stmt.assign_ref.op;
                switch (op.kind) {
                    .field => if (self.definition(op.source)) |build| if (build.* == .assign_struct) {
                        const field = GuardedList.at(self.store.getLocalSpan(build.assign_struct.fields), op.index);
                        // The record will hold only what something reads out of it.
                        const record = self.index[@backingInt(op.source)];
                        if (!origin.is_part and record != no_entry and self.entries.items[record].kind == .product and self.localKind(field) == .product) {
                            const slots = arc_read_slots.fieldSlots(self.store, self.layouts, op.source, op.index, origin.value);
                            const kept = self.withinField(op.source, op.index, field, self.heldSlots(field).?, self.entries.items[record].use.read);
                            if (slots != 0) origin.is_part = !try self.isAll(field, kept);
                        }
                        break :source field;
                    },
                    .tag_payload, .tag_payload_struct => {},
                    .local, .discriminant, .list_reinterpret, .nominal => return origin,
                }
                origin.is_part = true;
                break :source op.source;
            };
            if (trail.isCycle(origin.value)) return null;
        }
        return origin;
    }

    /// Where a call consumes a record or tag built for it, let the arms of its
    /// outcome read what that was built from back out of it
    /// (`outcome_rereads.zig`).
    fn rereadOutcomes(self: *Pass) Allocator.Error!void {
        var builds = std.ArrayList(outcome_rereads.Build).empty;
        defer builds.deinit(self.allocator);
        var calls = self.callsByProc(&.{ self.calls.items, self.tag_calls.items, self.list_calls.items });
        while (calls.next()) |call| try self.addBuild(&builds, call);
        try outcome_rereads.run(self.allocator, self.store, self.layouts, builds.items, .{ .by_local = self.defs, .none = no_def, .many = many_defs });
    }

    /// Every call of some lists, those of one procedure together.
    const CallsByProc = struct {
        pass: *const Pass,
        /// What is left of each list, in the order the procedures were walked.
        lists: [3][]const Call,

        fn next(self: *CallsByProc) ?Call {
            var first: ?*[]const Call = null;
            for (&self.lists) |*list| {
                if (list.len == 0) continue;
                if (first == null or list.*[0].proc < first.?.*[0].proc) first = list;
            }
            const list = first orelse return null;
            const call = list.*[0];
            list.* = list.*[1..];
            return self.pass.asRewritten(call);
        }
    };

    fn callsByProc(self: *const Pass, lists: []const []const Call) CallsByProc {
        var calls = CallsByProc{ .pass = self, .lists = @splat(&.{}) };
        @memcpy(calls.lists[0..lists.len], lists);
        return calls;
    }

    /// `call` with the statement that holds it now.
    fn asRewritten(self: *const Pass, call: Call) Call {
        var moved = call;
        if (self.moved_calls.get(call.stmt)) |stmt| moved.stmt = stmt;
        return moved;
    }

    fn addBuild(self: *const Pass, builds: *std.ArrayList(outcome_rereads.Build), call: Call) Allocator.Error!void {
        const used = self.entries.items[self.index[@backingInt(call.arg)]].use;
        if (used.changed == 0) return;
        const definition_stmt = self.definition(call.arg) orelse return;
        const is_built = definition_stmt.* == .assign_struct or definition_stmt.* == .assign_tag;
        if (!is_built and !self.leavesTag(call.arg)) return;
        try builds.append(self.allocator, .{
            .proc = @fromBackingInt(call.proc),
            .value = call.arg,
            .build = if (is_built) @fromBackingInt(self.defs[@backingInt(call.arg)]) else call.stmt,
            .call = call.stmt,
            .changed = used.changed,
        });
    }

    /// Whether `local` was read out of a tag.
    fn leavesTag(self: *const Pass, local: LocalId) bool {
        var trail = Trail{ .remembered = local };
        var part = local;
        while (self.definition(part)) |stmt| {
            if (stmt.* != .assign_ref) return false;
            const op = stmt.assign_ref.op;
            switch (op.kind) {
                .local, .field => {},
                .tag_payload, .tag_payload_struct => return true,
                .discriminant, .list_reinterpret, .nominal => return false,
            }
            part = op.source;
            if (trail.isCycle(part)) return false;
        }
        return false;
    }

    /// Where some outcomes of a call need the record it was given, let the
    /// others read its remaining parts before the call (`early_part_reads.zig`).
    fn readPartsEarly(self: *Pass) Allocator.Error!void {
        var calls = std.ArrayList(early_part_reads.Call).empty;
        defer calls.deinit(self.allocator);
        var noted = self.callsByProc(&.{ self.calls.items, self.tag_calls.items });
        while (noted.next()) |call| {
            const taken = self.takenBy(call);
            try self.addGiven(&calls, .{
                .proc = @fromBackingInt(call.proc),
                .call = call.stmt,
                .taker = call.stmt,
                .record = GuardedList.at(self.store.getLocalSpan(self.store.getCFStmtImmediate(call.stmt).assign_call.args), call.position),
                .taken = taken.taken,
                .changed = taken.changed,
            }, taken.changed_inside);
        }
        var changed = std.ArrayList(LIR.LirProcSpecId).empty;
        defer changed.deinit(self.allocator);
        try early_part_reads.run(self.allocator, self.store, self.layouts, calls.items, &changed);
        for (changed.items) |proc| try self.redefine(proc);
    }

    /// Add the record `given` gives a call to `calls`, and before it each record
    /// stored in it. Where `given` is a tag union, only those: `changed_inside`
    /// are the slots of its payload the callee can update.
    fn addGiven(self: *Pass, calls: *std.ArrayList(early_part_reads.Call), given: early_part_reads.Call, changed_inside: u64) Allocator.Error!void {
        if (given.taken == 0) return;
        const is_product = self.localKind(given.record) == .product;
        if (self.definition(given.record)) |build| {
            var part = given;
            part.taker = @fromBackingInt(self.defs[@backingInt(given.record)]);
            if (is_product and build.* == .assign_struct) {
                const fields = self.store.getLocalSpan(build.assign_struct.fields);
                for (0..fields.len) |index| {
                    part.record = GuardedList.at(fields, index);
                    const slots = self.heldSlots(part.record) orelse continue;
                    part.taken = self.withinField(given.record, @intCast(index), part.record, slots, given.taken);
                    part.changed = self.withinField(given.record, @intCast(index), part.record, slots, given.changed);
                    try self.addGiven(calls, part, if (part.changed == 0) 0 else Use.everything);
                }
            } else if (!is_product and build.* == .assign_tag) if (build.assign_tag.payload) |payload| {
                if (self.heldSlots(payload)) |slots| {
                    const first = self.payloadSlot(given.record, payload, build.assign_tag.variant_index, null);
                    part.record = payload;
                    part.taken = slots;
                    part.changed = if (first) |slot| (changed_inside >> slot) & slots else slots;
                    try self.addGiven(calls, part, if (part.changed == 0) 0 else Use.everything);
                }
            };
        }
        if (is_product) try calls.append(self.allocator, given);
    }

    /// The ownership slots of `local` where it can hold a record.
    fn heldSlots(self: *Pass, local: LocalId) ?u64 {
        return switch (self.localKind(local)) {
            .product => arc_read_slots.allSlots(ProductFields.of(self.store, self.layouts, local).?.slotCount()),
            .tag, .full_tag => 1,
            .plain, .opaque_rc, .list, .str, .dynamic => null,
            .unknown => unreachable, // layoutKind settles every kind it returns
        };
    }

    /// The slots in `slots`, those of the record `record`, that lie in its field
    /// `index`, as slots of the field's value `value`, which holds `held`.
    fn withinField(self: *const Pass, record: LocalId, index: u32, value: LocalId, held: u64, slots: u64) u64 {
        const field = arc_read_slots.fieldSlots(self.store, self.layouts, record, index, value);
        const within = slots & field;
        if (within == 0) return 0;
        if (!arc_read_slots.sharesSlots(self.store, self.layouts, record, index, value)) return held;
        return within >> @intCast(@ctz(field));
    }

    /// How the slots of `call`'s argument at `position` lie in the callee's
    /// parameter, or null where nothing here follows them there.
    fn slotsGiven(self: *Pass, call: *const @FieldType(LIR.CFStmt, "assign_call"), position: usize) ?ParamSlots {
        const arg = GuardedList.at(self.store.getLocalSpan(call.args), position);
        if (self.localKind(arg) == .product) return ParamSlots.of(self.store, self.layouts, call, position);
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(call.proc).args);
        if (position >= params.len) return null;
        const param = GuardedList.at(params, position);
        if (arc_read_slots.sameSlots(self.store, arg, param) or self.localKind(param) == .dynamic) return .same;
        // A procedure many item types share takes its list by a layout of its
        // own. The one slot of either is the list.
        return if (self.localKind(arg) == .list and self.localKind(param) == .list) .same else null;
    }

    /// What the callee does with the slots of a call's argument.
    fn takenBy(self: *Pass, call: Call) Use {
        const assign = &self.store.getCFStmtImmediate(call.stmt).assign_call;
        const all = self.slotsOf(self.index[@backingInt(call.arg)]);
        const slots = self.slotsGiven(assign, call.position) orelse return .whole(all);
        const used = self.paramUse(self.store.getProcSpecImmediate(assign.proc), call.position);
        return .{ .read = slots.read(self.store, used.read).? & all, .taken = slots.read(self.store, used.taken).? & all, .changed = slots.read(self.store, used.changed).? & all, .changed_inside = used.changed_inside };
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
            if (!self.is_spliced) continue;
            try self.redefine(@fromBackingInt(site.proc));
            self.is_spliced = false;
        }
    }

    /// Declare the locals rewriting `proc_id`'s statements added.
    fn addFrameLocals(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        try BodyClone.addFrameLocals(self.allocator, self.store, proc_id, self.added.items);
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
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => unreachable, // `note` records only these four as sites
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
        var trail = Trail{ .remembered = local };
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
                    slots = if (arc_read_slots.sharesSlots(self.store, self.layouts, assign.op.source, assign.op.index, current))
                        slots << @intCast(@ctz(field))
                    else
                        field;
                },
                .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return false,
            }
            current = assign.op.source;
            if (trail.isCycle(current)) return false;
        }
    }

    fn define(self: *Pass, stmt: LIR.CFStmt) Allocator.Error!void {
        try self.before.append(self.allocator, stmt);
    }

    /// Define `local` as holding nothing where every use of it stores it in a
    /// slot nothing reads: its definition is no longer a use of what it read or
    /// was built from.
    fn emptyDefinition(self: *Pass, local: LocalId) Allocator.Error!void {
        switch (self.localKind(local)) {
            .list, .str, .tag => {},
            .plain, .opaque_rc, .full_tag, .product, .dynamic => return,
            .unknown => unreachable, // layoutKind settles every kind it returns
        }
        const entry = &self.entries.items[self.index[@backingInt(local)]];
        if (entry.emptied or entry.use.read | entry.use.measured != 0) return;
        const def = self.definition(local) orelse return;
        const next = switch (def.*) {
            .assign_ref => |assign| assign.next,
            .assign_tag => |assign| if (assign.payload == null) return else assign.next,
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => return,
        };
        entry.emptied = true;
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
        self.is_spliced = true;
        const origin = self.store.stmtOrigin(place);
        if (self.before.items.len == 0) return self.store.replaceCFStmt(place, stmt, origin);
        var next = try self.store.addCFStmt(stmt, origin);
        if (stmt == .assign_call) try self.moved_calls.put(self.allocator, place, next);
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
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => unreachable, // `define` splices only the pure definitions above
        }
    }

    /// A value for `local` to be stored as, whose slots `uses` does not read
    /// hold nothing, defined in `before`. Null when every slot is read.
    fn stripped(self: *Pass, local: LocalId, uses: Use) Allocator.Error!?LocalId {
        const store = self.store;
        if (@backingInt(local) < self.index.len) try self.emptyDefinition(local);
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
            .plain, .opaque_rc, .full_tag, .dynamic => return null,
            .unknown => unreachable, // layoutKind settles every kind it returns
        }
    }

    /// The uses of `local` when its one definition is a statement here that
    /// builds it, else null.
    fn builtHere(self: *const Pass, local: LocalId) ?Use {
        if (@backingInt(local) >= self.index.len or self.defs[@backingInt(local)] == many_defs) return null;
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
            .plain, .opaque_rc, .full_tag, .product, .dynamic => false,
            .unknown => unreachable, // layoutKind settles every kind it returns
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
            .box, .box_of_zst, .list_of_zst, .closure, .erased_callable, .zst, .ptr, .hole, .dynamic => unreachable, // `canBeEmpty` rejects these layouts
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
            .opaque_ptr, .vector => unreachable, // `canBeEmpty` rejects these scalars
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
                .plain, .opaque_rc, .full_tag, .dynamic => {},
                .unknown => unreachable, // layoutKind settles every kind it returns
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
            .assign_tag => |assign| assign.payload == null or self.entries.items[self.index[@backingInt(local)]].emptied,
            .assign_literal => true,
            .init_uninitialized,
            .assign_ref,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_struct,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => false,
        };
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

const UnreadStores = @This();
const TestProgram = @import("test_program.zig");

/// Run the pass over a test's program, where only `entered_procs` are entered
/// from outside.
pub fn runTest(program: *TestProgram, entered_procs: []const LIR.LirProcSpecId) Allocator.Error!void {
    const gpa = std.testing.allocator;
    var entered = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(gpa, program.store.procSpecCount());
    defer entered.deinit(gpa);
    for (entered_procs) |entered_proc| entered.set(@backingInt(entered_proc));
    try UnreadStores.run(gpa, &program.store, &program.layouts, &entered);
}

test "a list the callee never reads is left out of the record built for it" {
    for ([_]bool{ false, true }) |reads_second| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.layouts.putStructFields(&.{
            .{ .index = 0, .layout = program.list },
            .{ .index = 1, .layout = program.list },
        });
        const param = try program.local(pair);
        const taken = try program.local(program.list);
        const helper = try program.proc(&.{param}, try program.field(taken, param, @intFromBool(reads_second), try program.ret(taken)), program.list);

        const first = try program.local(program.list);
        const second = try program.local(program.list);
        const built = try program.local(pair);
        const result = try program.local(program.list);
        const caller = try program.proc(&.{ first, second }, try program.build(built, &.{ first, second }, try program.call(result, helper, &.{built}, try program.ret(result))), program.list);
        try runTest(&program, &.{caller});

        const read: usize = @intFromBool(reads_second);
        const unread = 1 - read;
        try std.testing.expectEqual(if (reads_second) second else first, try program.storedAt(caller, built, read));
        try program.expectEmptyList(caller, try program.storedAt(caller, built, unread));
    }
}

test "a list only asked for its length is stored as an empty list of that length, whichever layout asks" {
    // A procedure many item types share takes its list by another layout.
    for ([_]bool{ false, true }) |shared| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.layouts.putStructFields(&.{
            .{ .index = 0, .layout = program.list },
            .{ .index = 1, .layout = program.list },
        });
        // The question passes through a second helper that receives the list alone.
        const measured_param = try program.local(if (shared) try program.layouts.insertList(.u8) else program.list);
        const inner_len = try program.local(.u64);
        const measure = try program.proc(&.{measured_param}, try program.lowLevel(inner_len, .list_len, &.{measured_param}, try program.ret(inner_len)), .u64);
        const param = try program.local(pair);
        const field = try program.local(program.list);
        const len = try program.local(.u64);
        const helper = try program.proc(&.{param}, try program.field(field, param, 1, try program.call(len, measure, &.{field}, try program.ret(len))), .u64);

        const first = try program.local(program.list);
        const second = try program.local(program.list);
        const built = try program.local(pair);
        const result = try program.local(.u64);
        const caller = try program.proc(&.{ first, second }, try program.build(built, &.{ first, second }, try program.call(result, helper, &.{built}, try program.ret(result))), .u64);
        try runTest(&program, &.{caller});

        try program.expectEmptyList(caller, try program.storedAt(caller, built, 0));
        const sized = (try program.definitionOf(caller, try program.storedAt(caller, built, 1))).assign_low_level;
        try std.testing.expectEqual(LIR.LowLevel.list_set_len_unsafe, sized.op);
        const sized_args = program.store.getLocalSpan(sized.args);
        try program.expectEmptyList(caller, GuardedList.at(sized_args, 0));
        const asked = (try program.definitionOf(caller, GuardedList.at(sized_args, 1))).assign_low_level;
        try std.testing.expectEqual(LIR.LowLevel.list_len, asked.op);
        try std.testing.expectEqual(second, GuardedList.at(program.store.getLocalSpan(asked.args), 0));
    }
}

test "a string and a tag union nothing reads are left out, whole records field by field" {
    var program = try TestProgram.init();
    defer program.deinit();
    const maybe = try program.layouts.putTagUnion(&.{ .zst, program.list });
    const inner = try program.layouts.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = maybe },
        .{ .index = 2, .layout = program.list },
    });
    const outer = try program.layouts.putStructFields(&.{
        .{ .index = 0, .layout = inner },
        .{ .index = 1, .layout = program.list },
    });
    const param = try program.local(outer);
    const part = try program.local(inner);
    const taken = try program.local(program.list);
    const helper = try program.proc(&.{param}, try program.field(part, param, 0, try program.field(taken, part, 2, try program.ret(taken))), program.list);

    const nested = try program.local(inner);
    const beside = try program.local(program.list);
    const built = try program.local(outer);
    const result = try program.local(program.list);
    const caller = try program.proc(&.{ nested, beside }, try program.build(built, &.{ nested, beside }, try program.call(result, helper, &.{built}, try program.ret(result))), program.list);
    try runTest(&program, &.{caller});

    try program.expectEmptyList(caller, try program.storedAt(caller, built, 1));
    const rebuilt = try program.storedAt(caller, built, 0);
    try std.testing.expect(rebuilt != nested);
    const text = (try program.definitionOf(caller, try program.storedAt(caller, rebuilt, 0))).assign_literal;
    try std.testing.expectEqual(@as(u32, 0), text.value.str_literal.len);
    const tag = (try program.definitionOf(caller, try program.storedAt(caller, rebuilt, 1))).assign_tag;
    try std.testing.expect(tag.payload == null);
    const kept = (try program.definitionOf(caller, try program.storedAt(caller, rebuilt, 2))).assign_ref;
    try std.testing.expectEqual(nested, kept.op.source);
    try std.testing.expectEqual(@as(u32, 2), kept.op.index);
}

test "a tag union built only to be stored where nothing reads it holds nothing" {
    var program = try TestProgram.init();
    defer program.deinit();
    const maybe = try program.layouts.putTagUnion(&.{ .zst, program.list });
    const pair = try program.layouts.putStructFields(&.{
        .{ .index = 0, .layout = program.list },
        .{ .index = 1, .layout = maybe },
    });
    const param = try program.local(pair);
    const taken = try program.local(program.list);
    const helper = try program.proc(&.{param}, try program.field(taken, param, 0, try program.ret(taken)), program.list);

    const first = try program.local(program.list);
    const second = try program.local(program.list);
    const held = try program.local(maybe);
    const built = try program.local(pair);
    const result = try program.local(program.list);
    const caller = try program.proc(&.{ first, second }, try program.add(.{ .assign_tag = .{
        .target = held,
        .variant_index = 1,
        .discriminant = 1,
        .payload = second,
        .next = try program.build(built, &.{ first, held }, try program.call(result, helper, &.{built}, try program.ret(result))),
    } }), program.list);
    try runTest(&program, &.{caller});

    try std.testing.expectEqual(held, try program.storedAt(caller, built, 1));
    try std.testing.expect((try program.definitionOf(caller, held)).assign_tag.payload == null);
}

test "a list read only to be stored where nothing reads it is not read at all" {
    var program = try TestProgram.init();
    defer program.deinit();
    const pair = try program.layouts.putStructFields(&.{
        .{ .index = 0, .layout = program.list },
        .{ .index = 1, .layout = program.list },
    });
    const param = try program.local(pair);
    const taken = try program.local(program.list);
    const helper = try program.proc(&.{param}, try program.field(taken, param, 0, try program.ret(taken)), program.list);

    const state = try program.local(pair);
    const first = try program.local(program.list);
    const second = try program.local(program.list);
    const built = try program.local(pair);
    const result = try program.local(program.list);
    const caller = try program.proc(&.{state}, try program.field(first, state, 0, try program.field(second, state, 1, try program.build(
        built,
        &.{ first, second },
        try program.call(result, helper, &.{built}, try program.ret(result)),
    ))), program.list);
    try runTest(&program, &.{caller});

    try std.testing.expect((try program.definitionOf(caller, first)) == .assign_ref);
    try program.expectEmptyList(caller, second);
}

test "a list passed on its own is replaced only where something else consumes it" {
    for ([_]bool{ false, true }) |consumes| {
        var program = try TestProgram.init();
        defer program.deinit();
        const param = try program.local(program.list);
        const len = try program.local(.u64);
        const measure = try program.proc(&.{param}, try program.lowLevel(len, .list_len, &.{param}, try program.ret(len)), .u64);

        // caller(list) = { n = measure(list); if consumes list else [] }
        const list = try program.local(program.list);
        const result = try program.local(.u64);
        const other = try program.local(program.list);
        const returned = if (consumes) list else other;
        const call = try program.call(result, measure, &.{list}, try program.ret(returned));
        const caller = try program.proc(&.{list}, try program.add(.{ .assign_list = .{ .target = other, .elems = .empty(), .next = call } }), program.list);
        try runTest(&program, &.{caller});

        const passed = GuardedList.at(program.store.getLocalSpan((try program.definitionOf(caller, result)).assign_call.args), 0);
        try std.testing.expectEqual(!consumes, passed == list);
        if (!consumes) continue;
        // The new locals are declared in the procedure that uses them.
        const frame = program.store.getLocalSpan(program.store.getProcSpecImmediate(caller).frame_locals);
        var declared = false;
        for (0..frame.len) |index| declared = declared or GuardedList.at(frame, index) == passed;
        try std.testing.expect(declared);
    }
}

test "what a procedure entered from outside returns stays in its record" {
    for ([_]bool{ false, true }) |entered| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.layouts.putStructFields(&.{
            .{ .index = 0, .layout = program.list },
            .{ .index = 1, .layout = program.list },
        });
        const first = try program.local(program.list);
        const second = try program.local(program.list);
        const built = try program.local(pair);
        const make = try program.proc(&.{ first, second }, try program.build(built, &.{ first, second }, try program.ret(built)), pair);

        const left = try program.local(program.list);
        const right = try program.local(program.list);
        const made = try program.local(pair);
        const result = try program.local(program.list);
        const caller = try program.proc(&.{ left, right }, try program.call(made, make, &.{ left, right }, try program.field(result, made, 0, try program.ret(result))), program.list);
        try runTest(&program, if (entered) &.{ caller, make } else &.{caller});

        try std.testing.expectEqual(first, try program.storedAt(make, built, 0));
        const stored = try program.storedAt(make, built, 1);
        if (entered) try std.testing.expectEqual(second, stored) else try program.expectEmptyList(make, stored);
    }
}

test "a payload is placed among a tag's slots only where a mask can hold them all" {
    // `Tag(List, rest)`, where `rest` alone fills a mask in the wide one.
    for ([_]bool{ false, true }) |wide| {
        var program = try TestProgram.init();
        defer program.deinit();
        const eight = try program.record(&@as([8]layout_mod.Idx, @splat(program.list)));
        const rest = if (wide) try program.record(&@as([8]layout_mod.Idx, @splat(eight))) else eight;
        const held = try program.record(&.{ program.list, rest });
        const tag = try program.local(try program.result(held));
        const entered = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(std.testing.allocator, 0);
        const pass = Pass{ .allocator = std.testing.allocator, .store = &program.store, .layouts = &program.layouts, .entered = &entered };
        for ([_]layout_mod.Idx{ program.list, rest }, 0..) |layout_idx, index| {
            const payload = try program.local(layout_idx);
            const base = program.layouts.ownershipSlotBase(held, @intCast(index));
            try std.testing.expectEqual(if (wide) null else @as(?u6, @intCast(base)), pass.payloadSlot(tag, payload, 1, @intCast(index)));
        }
    }
}

test {
    std.testing.refAllDecls(@This());
}

test "a record that a loop builds out of its last one is looked into once" {
    var program = try TestProgram.init();
    defer program.deinit();
    const change = try program.fallible(try program.record(&.{ program.list, program.list }));
    const tag_layout = try program.result(program.list);
    const other = try program.local(program.list);
    const fails = try program.local(.u64);
    const tag = try program.local(tag_layout);
    const held = try program.local(program.list);
    const made = try program.local(try program.record(&.{ program.list, program.list }));
    const items = try program.local(program.list);
    const outcome = try program.local(change.result);
    const changed = try program.local(program.list);
    // `loop { made = { held of tag, other }; tag = Ok(made.0); match change(made, fails) { Ok(r) => return r, Err(_) => {} } }`.
    const match = try program.match(outcome, try program.payload(changed, outcome, try program.ret(changed)), try program.jump(0));
    var round = try program.field(items, made, 0, try program.tag(tag, items, try program.call(outcome, change.proc, &.{ made, fails }, match)));
    round = try program.payload(held, tag, try program.build(made, &.{ held, other }, round));
    const proc = try program.proc(&.{ other, fails }, try program.join(0, &.{}, round, try program.jump(0)), program.list);
    try runTest(&program, &.{proc});
    const record = program.store.getCFStmt(try program.first(round, .assign_struct)).assign_struct;
    try std.testing.expectEqual(held, GuardedList.at(program.store.getLocalSpan(record.fields), 0));
}
