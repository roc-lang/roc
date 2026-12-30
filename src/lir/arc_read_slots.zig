//! Borrowed read slots (design.md "Borrowed Read Slots").
//!
//! For each product parameter ARC solves as borrowed, or as owned only for
//! the parts its procedure consumes, the refcounted
//! ownership slots the procedure's body may read: the slots of the fields it
//! reads, and the read slots of every position it forwards the parameter, or a
//! product read out of it, to. Any other use of the parameter, or of such a
//! product, reads every slot it holds. A caller may then give
//! away a field its callee never reads before the call, and pass the rest of
//! the container. Where a signature owns such a parameter, the call moves
//! only the units of the slots the callee reads.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const arc_sig = @import("arc_sig.zig");
const arc_dismantle = @import("arc_dismantle.zig");
const arc_solve = @import("arc_solve.zig");
const body_clone = @import("body_clone.zig");

const LIR = core.LIR;
const OptionalU32 = collections.OptionalU32;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const ProductFields = arc_dismantle.ProductFields;

/// The payload of a direct call statement.
pub const DirectCall = @FieldType(LIR.CFStmt, "assign_call");

/// The ownership slot count of a parameter whose read slots are tracked: a
/// product with refcounted fields and at most 64 ownership slots, either a
/// plain struct or a dynamic product whose shape names its fields.
pub fn trackedSlotCount(store: *const LirStore, layouts: *const layout_mod.Store, param: LIR.LocalId) ?u32 {
    const fields = ProductFields.of(store, layouts, param) orelse return null;
    if (!layouts.layoutContainsRefcounted(layouts.getLayout(fields.layout_idx))) return null;
    const count = fields.slotCount();
    if (count == 0 or count > 64) return null;
    return count;
}

/// Every ownership slot of a tracked product.
pub fn allSlots(slot_count: u32) u64 {
    return if (slot_count == 64) ~@as(u64, 0) else (@as(u64, 1) << @intCast(slot_count)) - 1;
}

/// The ownership slots of `product`, a product of at most 64 slots, that
/// hold refcounted units.
pub fn refcountedSlots(gpa: Allocator, store: *const LirStore, layouts: *const layout_mod.Store, product: LIR.LocalId) Allocator.Error!u64 {
    var slots = std.ArrayList(layout_mod.Store.RcSlot).empty;
    defer slots.deinit(gpa);
    try ProductFields.of(store, layouts, product).?.appendRcSlots(gpa, &slots);
    var mask: u64 = 0;
    for (slots.items) |slot| mask |= @as(u64, 1) << @intCast(slot.slot);
    return mask;
}

/// The ownership slots of `source`, a product of at most 64 slots, a read of
/// its field `field_index` into `target` observes.
pub fn fieldSlots(store: *const LirStore, layouts: *const layout_mod.Store, source: LIR.LocalId, field_index: u32, target: LIR.LocalId) u64 {
    const fields = ProductFields.of(store, layouts, source).?;
    const first = fields.slotBase(field_index);
    const count = if (fields.shape != null)
        fields.slotBase(field_index + 1) - first
    else
        layouts.ownershipSlotCount(store.getLocal(target).layout_idx);
    return if (count == 0) 0 else allSlots(count) << @intCast(first);
}

/// How many ownership slots `value` has of its own.
fn slotCount(store: *const LirStore, layouts: *const layout_mod.Store, value: LIR.LocalId) u32 {
    if (ProductFields.of(store, layouts, value)) |product| return product.slotCount();
    const local = store.getLocal(value);
    return if (local.dyn != null) 1 else layouts.ownershipSlotCount(local.layout_idx);
}

/// Whether the ownership slots of `value` are, one for one, those that
/// `product` counts for its field `field_index`, which `value` was read out of
/// or stored in. The shape of an open record counts one slot for a field whose
/// value can be a record with several of its own: such a slot stands for the
/// whole value, and says nothing about which slot of the value is meant.
pub fn sharesSlots(store: *const LirStore, layouts: *const layout_mod.Store, product: LIR.LocalId, field_index: u32, value: LIR.LocalId) bool {
    return @popCount(fieldSlots(store, layouts, product, field_index, value)) == slotCount(store, layouts, value);
}

/// Whether two locals of one procedure have the same ownership slots.
pub fn sameSlots(store: *const LirStore, a: LIR.LocalId, b: LIR.LocalId) bool {
    const left = store.getLocal(a);
    const right = store.getLocal(b);
    return left.layout_idx == right.layout_idx and left.product == right.product;
}

/// How the ownership slots of a direct call's argument lie in the callee's
/// parameter.
pub const ParamSlots = union(enum) {
    /// The two have one committed struct layout, so the same slots.
    same,
    /// The parameter's slot holding each of the argument's slots
    /// (`LIR.CallExtra.param_slots`).
    held_in: LIR.U32Span,

    /// Null when the call does not say.
    pub fn of(store: *const LirStore, layouts: *const layout_mod.Store, call: *const DirectCall, position: usize) ?ParamSlots {
        if (store.positionGroup(store.stmtRowOrDefault(call.extra).param_slots, position)) |slots| {
            if (builtin.mode == .debug) {
                const arg = GuardedList.at(store.getLocalSpan(call.args), position);
                const fields = ProductFields.of(store, layouts, arg) orelse base.invariant("a call records the slots of argument {d}, which is no product", .{position});
                if (fields.slotCount() != slots.len) base.invariant("a call records {d} slots of argument {d}, which has {d}", .{ slots.len, position, fields.slotCount() });
            }
            return .{ .held_in = slots };
        }
        const params = store.getLocalSpan(store.getProcSpecImmediate(call.proc).args);
        if (position >= GuardedList.borrowLen(params)) return null;
        const layout_idx = store.getLocal(GuardedList.at(store.getLocalSpan(call.args), position)).layout_idx;
        if (store.getLocal(GuardedList.at(params, position)).layout_idx != layout_idx) return null;
        if (layouts.getLayout(layout_idx).tag != .struct_) return null;
        return .same;
    }

    /// Whether `param_reads`, a set of the parameter's slots, reads the
    /// argument's slot `arg_slot`.
    pub fn reads(self: ParamSlots, store: *const LirStore, param_reads: u64, arg_slot: u32) bool {
        const slot = switch (self) {
            .same => arg_slot,
            .held_in => |span| GuardedList.at(store.getU32Span(span), arg_slot),
        };
        return (param_reads >> @intCast(slot)) & 1 != 0;
    }

    /// The argument's slots that `param_reads`, a set of the parameter's
    /// slots, reads, or null when the argument has more than 64 slots.
    pub fn read(self: ParamSlots, store: *const LirStore, param_reads: u64) ?u64 {
        const slots = switch (self) {
            .same => return param_reads,
            .held_in => |span| if (span.len > 64) return null else store.getU32Span(span),
        };
        var arg_reads: u64 = 0;
        for (0..GuardedList.borrowLen(slots)) |slot| {
            if ((param_reads >> @intCast(GuardedList.at(slots, slot))) & 1 != 0) arg_reads |= @as(u64, 1) << @intCast(slot);
        }
        return arg_reads;
    }
};

/// The parameter's slots the object defining `spec`, a body-less external
/// procedure, published `position` as reading, or null when it published
/// none unread.
pub fn publishedReads(store: *const LirStore, spec: *const LIR.LirProcSpec, position: usize) ?u64 {
    const unread = store.getU32Span(store.positionGroup(spec.rc_param_unread_slots, position) orelse return null);
    var reads = ~@as(u64, 0);
    for (0..GuardedList.borrowLen(unread)) |index| reads &= ~(@as(u64, 1) << @intCast(GuardedList.at(unread, index)));
    return reads;
}

/// One tracked parameter: a product position, solved borrowed or owned only
/// for the parts its procedure consumes, of a procedure whose signature is not
/// pinned. `mask` holds the slots it reads directly.
pub const Entry = struct {
    proc: u32,
    position: u32,
    slot_count: u32,
    /// Every emission owns the parameter (`Solution.ownsConsumedParts`).
    owns_consumed: bool = false,
    mask: u64 = 0,
    /// The slots an owned emission moves or releases together, as dismantling
    /// committed them, so that it reads all of a set holding a slot it reads.
    joined: std.ArrayList(u64) = .empty,
    /// Whether the procedure, or one it forwards the parameter to, may read
    /// some refcounted slot of it (`settleUnread`).
    reads_some: bool = true,

    /// Whether the procedure never reads some refcounted slot of `param`,
    /// the entry's parameter.
    pub fn leavesSlots(self: *const Entry, gpa: Allocator, store: *const LirStore, layouts: *const layout_mod.Store, param: LIR.LocalId) Allocator.Error!bool {
        const refcounted = try refcountedSlots(gpa, store, layouts, param);
        return self.mask & refcounted != refcounted;
    }

    /// Add the pieces and moves of `container`, which holds the parameter's
    /// unit and whose slots start at `slot_base` in the parameter.
    pub fn addContainer(self: *Entry, gpa: Allocator, container: arc_dismantle.Container, slot_base: u32) Allocator.Error!void {
        for ([_][]const arc_dismantle.SlotRange{ container.pieces, container.moved_ranges }) |ranges| {
            for (ranges) |range| {
                if (range.count > 1) try self.joined.append(gpa, allSlots(range.count) << @intCast(slot_base + range.first));
            }
        }
    }

    /// Read all of each joined set holding a slot already read.
    fn joinSlots(self: *Entry) void {
        while (true) {
            const before = self.mask;
            for (self.joined.items) |slots| {
                if (self.mask & slots != 0) self.mask |= slots;
            }
            if (self.mask == before) return;
        }
    }

    pub fn readsAll(self: *Entry) void {
        self.mask = allSlots(self.slot_count);
    }
};

/// Follows some parameters of one procedure, and every product the procedure
/// borrows out of them, through its statements, and reports what each
/// statement reads of them. Statements are visited in an order that reaches a
/// statement only after the statements that dominate it, so a binding's one
/// definition comes before its uses.
///
/// `context` answers and receives, with a parameter named by its `entry`:
/// `holds(target)`, how the procedure holds what it reads into `target`;
/// `read(entry, slots)`, a read of the parameter's slots `slots`; and
/// `forward(entry, call, position, slots, member)`, a call that passes
/// `member` on, whose slots lie in the callee's parameter as `slots` says.
pub const ReadWalk = struct {
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    /// The member each local is.
    member_of: []OptionalU32,
    members: std.ArrayList(Member) = .empty,

    /// A parameter or a product borrowed out of one.
    pub const Member = struct {
        local: LIR.LocalId,
        entry: u32,
        /// The parameter's slots the product holds, and the first of them.
        slots: u64,
        base: u32,
    };

    pub const Holds = enum {
        /// The target reads its source in place.
        borrowed,
        /// The target holds a unit of its own.
        owned,
        /// The target holds nothing refcounted, or only a copy of a list's
        /// representation.
        representation,
    };

    pub fn init(gpa: Allocator, store: *const LirStore, layouts: *const layout_mod.Store) Allocator.Error!ReadWalk {
        const member_of = try gpa.alloc(OptionalU32, store.localCount());
        @memset(member_of, .none);
        return .{ .store = store, .layouts = layouts, .member_of = member_of };
    }

    pub fn deinit(self: *ReadWalk, gpa: Allocator) void {
        gpa.free(self.member_of);
        self.members.deinit(gpa);
    }

    /// Forget the followed parameters, before another procedure.
    pub fn reset(self: *ReadWalk) void {
        for (self.members.items) |member| self.member_of[@backingInt(member.local)] = .none;
        self.members.clearRetainingCapacity();
    }

    /// Follow `param`, whose ownership slots number `slot_count`.
    pub fn follow(self: *ReadWalk, gpa: Allocator, param: LIR.LocalId, entry: u32, slot_count: u32) Allocator.Error!void {
        try self.add(gpa, .{ .local = param, .entry = entry, .slots = allSlots(slot_count), .base = 0 });
    }

    fn add(self: *ReadWalk, gpa: Allocator, member: Member) Allocator.Error!void {
        try self.members.append(gpa, member);
        self.member_of[@backingInt(member.local)] = .some(@intCast(self.members.items.len - 1));
    }

    pub fn memberOf(self: *const ReadWalk, local: LIR.LocalId) ?Member {
        return self.members.items[self.member_of[@backingInt(local)].get() orelse return null];
    }

    pub fn visit(self: *ReadWalk, gpa: Allocator, stmt: *const LIR.CFStmt, context: anytype) Allocator.Error!void {
        switch (stmt.*) {
            .assign_call => |*call| {
                const args = self.store.getLocalSpan(call.args);
                for (0..GuardedList.borrowLen(args)) |position| {
                    const member = self.memberOf(GuardedList.at(args, position)) orelse continue;
                    if (ParamSlots.of(self.store, self.layouts, call, position)) |slots| {
                        try context.forward(member.entry, call, position, slots, member);
                    } else {
                        context.read(member.entry, member.slots);
                    }
                }
            },
            .assign_ref => |assign| {
                const member = self.memberOf(assign.op.source) orelse return;
                const read = switch (assign.op.kind) {
                    .local => if (sameSlots(self.store, assign.target, assign.op.source)) member else return context.read(member.entry, member.slots),
                    .field => field: {
                        const slots = fieldSlots(self.store, self.layouts, assign.op.source, assign.op.index, assign.target) << @intCast(member.base);
                        // A field that can sit in a recursion box is read
                        // through that box, whatever the target holds of it.
                        const boxable = ProductFields.of(self.store, self.layouts, assign.op.source).?.at(assign.op.index).boxable;
                        if (boxable) return context.read(member.entry, slots);
                        break :field Member{ .local = assign.target, .entry = member.entry, .slots = slots, .base = @min(@ctz(slots), 63) };
                    },
                    .nominal, .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret => return context.read(member.entry, member.slots),
                };
                if (read.slots == 0) return;
                switch (context.holds(assign.target)) {
                    .representation => return,
                    .owned => return context.read(member.entry, read.slots),
                    .borrowed => {},
                }
                // A binding of another shape than the slots it holds, or one
                // that several statements define, reads all it holds.
                if (self.memberOf(assign.target)) |other| {
                    context.read(other.entry, other.slots);
                    return context.read(member.entry, read.slots);
                }
                if (trackedSlotCount(self.store, self.layouts, assign.target)) |count| {
                    if (count == @popCount(read.slots)) return self.add(gpa, .{ .local = assign.target, .entry = read.entry, .slots = read.slots, .base = read.base });
                }
                context.read(member.entry, read.slots);
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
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
            => {
                const Mentions = struct {
                    walk: *const ReadWalk,
                    context: @TypeOf(context),

                    fn note(mentions: @This(), local: LIR.LocalId) void {
                        const member = mentions.walk.memberOf(local) orelse return;
                        mentions.context.read(member.entry, member.slots);
                    }
                };
                body_clone.forEachStmtRead(self.store, stmt.*, Mentions{ .walk = self, .context = context }, Mentions.note);
            },
        }
    }
};

/// The tracked parameters of every procedure and the positions each
/// forwards its parameter, or a product read out of it, to. `summarize`
/// records them from each procedure's statements. Signatures can still turn borrowed positions owned
/// while dismantle solves call-graph components, callees first, so each
/// component's masks are solved once its signatures are final
/// (`publishComponent`): a caller then reads only final rows, and a call
/// into a component not yet published reads every slot.
pub const Summary = struct {
    entries: std.ArrayList(Entry) = .empty,
    /// First entry of each procedure; a procedure's entries are consecutive
    /// and ordered by position.
    first_entry: []u32 = &.{},
    /// Forwarding calls, by the entry that makes them.
    forwards: collections.CsrGroups(Forward) = .{},
    /// Each procedure's progress through `publishComponent`.
    states: []ProcState = &.{},

    pub const Forward = struct {
        /// The callee's entry for the forwarded position.
        to: u32,
        /// Where the forwarded product's slots lie in the callee's parameter.
        slots: ParamSlots,
        /// The forwarded product's first slot in the entry's parameter.
        base: u32,

        /// The entry's slots the callee reads, where it reads `param_reads`
        /// of its own parameter.
        fn reads(self: Forward, store: *const LirStore, param_reads: u64) u64 {
            return self.slots.read(store, param_reads).? << @intCast(self.base);
        }
    };

    pub const ProcState = enum(u8) { pending, solving, published };

    /// Every position of a procedure without a pinned signature that borrows
    /// its parameter, or owns only the parts it consumes, and whose parameter
    /// is a refcounted product of at most 64 slots.
    pub fn init(
        gpa: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        rc_local: []const bool,
        solution: *const arc_solve.Solution,
    ) Allocator.Error!Summary {
        const proc_count = solution.sigs.len;
        var summary = Summary{ .first_entry = try gpa.alloc(u32, proc_count + 1) };
        errdefer summary.deinit(gpa);
        summary.states = try gpa.alloc(ProcState, proc_count);
        @memset(summary.states, .pending);
        for (0..proc_count) |proc_index| {
            summary.first_entry[proc_index] = @intCast(summary.entries.items.len);
            const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
            if (solution.isPinnedProc(proc)) continue;
            const spec = store.getProcSpecImmediate(proc);
            if (spec.arcBody() == null) continue;
            const sig = solution.sigs[proc_index];
            const params = store.getLocalSpan(spec.args);
            for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
                const owns_consumed = solution.ownsConsumedParts(proc, position);
                if (sig.paramMode(position) != .borrowed and !owns_consumed) continue;
                const param = GuardedList.at(params, position);
                if (!rc_local[@backingInt(param)]) continue;
                const slot_count = trackedSlotCount(store, layouts, param) orelse continue;
                try summary.entries.append(gpa, .{ .proc = @intCast(proc_index), .position = @intCast(position), .slot_count = slot_count, .owns_consumed = owns_consumed });
            }
        }
        summary.first_entry[proc_count] = @intCast(summary.entries.items.len);
        return summary;
    }

    pub fn deinit(self: *Summary, gpa: Allocator) void {
        for (self.entries.items) |*entry| entry.joined.deinit(gpa);
        self.entries.deinit(gpa);
        self.forwards.deinit(gpa);
        gpa.free(self.first_entry);
        gpa.free(self.states);
    }

    /// The entries of procedure `proc_index`.
    pub fn entriesOf(self: *Summary, proc_index: usize) []Entry {
        if (proc_index + 1 >= self.first_entry.len) return &.{};
        return self.entries.items[self.first_entry[proc_index]..self.first_entry[proc_index + 1]];
    }

    /// The entry of procedure `proc_index`'s parameter at `position`, if it is
    /// tracked.
    pub fn entryOf(self: *Summary, proc_index: usize, position: usize) ?*Entry {
        return &self.entries.items[self.entryAt(proc_index, position) orelse return null];
    }

    fn entryAt(self: *const Summary, proc_index: usize, position: usize) ?u32 {
        if (proc_index + 1 >= self.first_entry.len) return null;
        for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
            if (self.entries.items[entry_index].position == position) return @intCast(entry_index);
        }
        return null;
    }

    /// Record what each procedure's statements read of its entries' slots, and
    /// where they forward them.
    pub fn summarize(
        self: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        rc_local: []const bool,
        solution: *const arc_solve.Solution,
    ) Allocator.Error!void {
        if (self.entries.items.len == 0) return;
        var forwards = collections.CsrGroups(Forward).Builder.init(self.entries.items.len);
        defer forwards.deinit(gpa);
        var walk = try ReadWalk.init(gpa, store, layouts);
        defer walk.deinit(gpa);
        const context: Recorder = .{ .summary = self, .gpa = gpa, .store = store, .rc_local = rc_local, .solution = solution, .forwards = &forwards };
        for (0..self.first_entry.len - 1) |proc_index| {
            const entries = self.entriesOf(proc_index);
            if (entries.len == 0) continue;
            const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
            const params = store.getLocalSpan(store.getProcSpecImmediate(proc).args);
            walk.reset();
            for (entries, self.first_entry[proc_index]..) |entry, index| {
                try walk.follow(gpa, GuardedList.at(params, entry.position), @intCast(index), entry.slot_count);
            }
            for (solution.procStatements(proc)) |stmt| {
                try walk.visit(gpa, store.getCFStmtImmediate(stmt), context);
                // A restitution boundary hands each restituted parameter back
                // to the caller whole, wherever its units are by then.
                for (solution.restitutionPartsAt(stmt)) |part| {
                    for (entries) |*entry| {
                        if (GuardedList.at(params, entry.position) == part.param) entry.readsAll();
                    }
                }
                const restituted = solution.restitutionParamsAt(stmt);
                if (restituted == 0) continue;
                for (entries) |*entry| {
                    if (restituted & arc_sig.paramBit(entry.position).? != 0) entry.readsAll();
                }
            }
        }
        self.forwards = try forwards.build(gpa);
    }

    /// Receives a procedure's reads and forwards from the walk.
    const Recorder = struct {
        summary: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        rc_local: []const bool,
        solution: *const arc_solve.Solution,
        forwards: *collections.CsrGroups(Forward).Builder,

        pub fn holds(self: Recorder, target: LIR.LocalId) ReadWalk.Holds {
            if (!self.rc_local[@backingInt(target)] or self.solution.isRepresentationField(target)) return .representation;
            return if (self.solution.isBorrowed(target) and self.solution.mergeSourcesOf(target).len == 0) .borrowed else .owned;
        }

        pub fn read(self: Recorder, entry: u32, slots: u64) void {
            self.summary.entries.items[entry].mask |= slots;
        }

        pub fn forward(self: Recorder, entry: u32, call: *const DirectCall, position: usize, slots: ParamSlots, member: ReadWalk.Member) Allocator.Error!void {
            const spec = self.store.getProcSpecImmediate(call.proc);
            if (spec.external) {
                const reads = if (publishedReads(self.store, spec, position)) |published| slots.read(self.store, published) else null;
                return self.read(entry, if (reads) |known| known << @intCast(member.base) & member.slots else member.slots);
            }
            // A position without an entry may read every slot.
            const to = self.summary.entryAt(@backingInt(call.proc), position) orelse return self.read(entry, member.slots);
            try self.forwards.add(self.gpa, entry, .{ .to = to, .slots = slots, .base = member.base });
        }
    };

    /// Whether the final signature of `proc` lends its borrowed `position`
    /// back through the result, whose readers read any slot of it.
    fn lentBack(solution: *const arc_solve.Solution, proc: u32, position: u32) bool {
        const sig = solution.sigOf(@fromBackingInt(proc));
        return sig.ret_mode == .borrowed and sig.paramMode(position) == .borrowed and (sig.ret_lenders & arc_sig.paramBit(position).?) != 0;
    }

    /// The slots of its argument at `position` that `call`'s callee may
    /// read, or null when that is not yet known to be fewer than every slot:
    /// the callee's component is unpublished, the position is untracked, or
    /// the call does not say how the argument's slots lie in the parameter.
    pub fn argReads(
        self: *const Summary,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        call: *const DirectCall,
        position: usize,
    ) ?u64 {
        const callee = @backingInt(call.proc);
        if (callee >= self.states.len or position >= arc_sig.tracked_param_count) return null;
        const spec = store.getProcSpecImmediate(call.proc);
        const reads = if (spec.external)
            publishedReads(store, spec, position) orelse return null
        else if (self.states[callee] == .published)
            self.entries.items[self.entryAt(callee, position) orelse return null].mask
        else
            return null;
        const slots = ParamSlots.of(store, layouts, call, position) orelse return null;
        return slots.read(store, reads);
    }

    /// Decide which parameters of one call-graph component no emission reads a
    /// refcounted slot of (`Entry.reads_some`), before the component's
    /// signatures are final. Owning a position only adds the slots stored
    /// beside one already read, so a position that reads none here reads none
    /// in its published mask.
    pub fn settleUnread(self: *Summary, solution: *const arc_solve.Solution, procs: []const u32) void {
        for (procs) |proc_index| {
            for (self.entriesOf(proc_index)) |*entry| entry.reads_some = entry.mask != 0 or lentBack(solution, proc_index, entry.position);
        }
        var changed = true;
        while (changed) {
            changed = false;
            for (procs) |proc_index| {
                for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
                    const entry = &self.entries.items[entry_index];
                    if (entry.reads_some) continue;
                    for (self.forwards.group(entry_index)) |forward| {
                        const target = &self.entries.items[forward.to];
                        if (if (self.states[target.proc] == .published) target.mask != 0 else target.reads_some) entry.reads_some = true;
                    }
                    if (entry.reads_some) changed = true;
                }
            }
        }
    }

    /// Solve the masks of the procedures of one call-graph component, whose
    /// signatures and those of every callee outside it are final: a forward
    /// into another component takes its published mask, and a forward within
    /// the component is solved as a least fixed point.
    pub fn publishComponent(
        self: *Summary,
        store: *const LirStore,
        solution: *const arc_solve.Solution,
        procs: []const u32,
    ) void {
        for (procs) |proc_index| {
            self.states[proc_index] = .solving;
            for (self.entriesOf(proc_index)) |*entry| {
                if (lentBack(solution, proc_index, entry.position)) entry.readsAll();
                entry.joinSlots();
            }
        }
        var intra = false;
        for (procs) |proc_index| {
            for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
                const entry = &self.entries.items[entry_index];
                for (self.forwards.group(entry_index)) |forward| {
                    const target = self.entries.items[forward.to];
                    switch (self.states[target.proc]) {
                        .published => entry.mask |= forward.reads(store, target.mask),
                        .solving => intra = true,
                        .pending => base.invariant("ARC read slots forwarded into a component solved later", .{}),
                    }
                }
                entry.joinSlots();
            }
        }
        // Masks only grow, so sweeping the component's own forwards until
        // none changes reaches the least fixed point.
        var changed = intra;
        while (changed) {
            changed = false;
            for (procs) |proc_index| {
                for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
                    for (self.forwards.group(entry_index)) |forward| {
                        const target = self.entries.items[forward.to];
                        if (self.states[target.proc] != .solving) continue;
                        const entry = &self.entries.items[entry_index];
                        const merged = entry.mask | forward.reads(store, target.mask);
                        if (merged == entry.mask) continue;
                        entry.mask = merged;
                        entry.joinSlots();
                        changed = true;
                    }
                }
            }
        }
        for (procs) |proc_index| self.states[proc_index] = .published;
    }

    /// Record in `solution` the rows that name fewer than every refcounted
    /// slot, an external procedure's being the ones its object published.
    pub fn writeRows(
        self: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        solution: *arc_solve.Solution,
    ) Allocator.Error!void {
        const proc_count = self.first_entry.len - 1;
        var rows = std.ArrayList(arc_sig.ParamReadSlots).empty;
        defer rows.deinit(gpa);
        const spans = try gpa.alloc(arc_sig.ReadSlotSpan, proc_count);
        errdefer gpa.free(spans);
        @memset(spans, .empty);
        for (0..proc_count) |proc_index| {
            const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
            const spec = store.getProcSpecImmediate(proc);
            const row_start = rows.items.len;
            if (spec.external and spec.rc_param_unread_slots.len != 0) {
                for (0..arc_sig.tracked_param_count) |position| {
                    const reads = publishedReads(store, spec, position) orelse continue;
                    try rows.append(gpa, .{ .position = @intCast(position), .slots = reads });
                }
                if (rows.items.len != row_start) spans[proc_index] = .{ .start = @intCast(row_start), .len = @intCast(rows.items.len - row_start) };
                continue;
            }
            const proc_entries = self.entriesOf(proc_index);
            if (proc_entries.len == 0) continue;
            if (self.states[proc_index] != .published) base.invariant("ARC read slots of a procedure no component published", .{});
            const params = store.getLocalSpan(spec.args);
            for (proc_entries) |entry| {
                const param = GuardedList.at(params, entry.position);
                if (!try entry.leavesSlots(gpa, store, layouts, param)) continue;
                try rows.append(gpa, .{ .position = entry.position, .slots = entry.mask & try refcountedSlots(gpa, store, layouts, param) });
            }
            if (rows.items.len == row_start) continue;
            spans[proc_index] = .{ .start = @intCast(row_start), .len = @intCast(rows.items.len - row_start) };
        }
        const table = try rows.toOwnedSlice(gpa);
        gpa.free(solution.read_slots);
        gpa.free(solution.read_slot_spans);
        solution.read_slots = table;
        solution.read_slot_spans = spans;
    }
};
