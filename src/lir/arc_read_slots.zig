//! Borrowed read slots (design.md "Borrowed Read Slots").
//!
//! For each product parameter ARC solves as borrowed, or as owned only for
//! the parts its procedure consumes, the refcounted
//! ownership slots the procedure's body may read: the slots of the fields it
//! reads, and the read slots of every position it forwards the parameter to.
//! Any other use of the parameter reads every slot. A caller may then give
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

const LIR = core.LIR;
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
    /// The field places dismantling committed for the parameter, when it
    /// takes any. An owned emission moves and releases whole pieces, so a
    /// piece holding a read slot is read whole.
    pieces: []const arc_dismantle.SlotRange = &.{},

    /// Whether the procedure never reads some refcounted slot of `param`,
    /// the entry's parameter.
    pub fn leavesSlots(self: *const Entry, gpa: Allocator, store: *const LirStore, layouts: *const layout_mod.Store, param: LIR.LocalId) Allocator.Error!bool {
        const refcounted = try refcountedSlots(gpa, store, layouts, param);
        return self.mask & refcounted != refcounted;
    }

    fn roundToPieces(self: *Entry) void {
        for (self.pieces) |piece| {
            const slots = allSlots(piece.count) << @intCast(piece.first);
            if (self.mask & slots != 0) self.mask |= slots;
        }
    }

    pub fn readsAll(self: *Entry) void {
        self.mask = allSlots(self.slot_count);
    }
};

/// The tracked parameters of every procedure and the positions each
/// forwards its parameter to. A producer fills `entries[i].mask` with
/// the slots the parameter's own reads touch and records each forwarding
/// call (`addForward`). Signatures can still turn borrowed positions owned
/// while dismantle solves call-graph components, callees first, so each
/// component's masks are solved once its signatures are final
/// (`publishComponent`): a caller then reads only final rows, and a call
/// into a component not yet published reads every slot.
pub const Summary = struct {
    entries: std.ArrayList(Entry) = .empty,
    /// First entry of each procedure; a procedure's entries are consecutive
    /// and ordered by position.
    first_entry: []u32 = &.{},
    /// Forwarding calls, grouped by the entry that makes them.
    forwards: std.ArrayList(Forward) = .empty,
    /// First forward of each entry, once `finishForwards` has run.
    forward_starts: []u32 = &.{},
    /// Each procedure's progress through `publishComponent`.
    states: []ProcState = &.{},

    pub const Forward = struct {
        from: u32,
        /// The callee's entry for the forwarded position.
        to: u32,
        /// Where the forwarded parameter's slots lie in the callee's.
        slots: ParamSlots,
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
        self.entries.deinit(gpa);
        self.forwards.deinit(gpa);
        gpa.free(self.first_entry);
        gpa.free(self.forward_starts);
        gpa.free(self.states);
    }

    /// The entries of procedure `proc_index`.
    pub fn entriesOf(self: *Summary, proc_index: usize) []Entry {
        if (proc_index + 1 >= self.first_entry.len) return &.{};
        return self.entries.items[self.first_entry[proc_index]..self.first_entry[proc_index + 1]];
    }

    fn entryAt(self: *const Summary, proc_index: usize, position: usize) ?u32 {
        if (proc_index + 1 >= self.first_entry.len) return null;
        for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
            if (self.entries.items[entry_index].position == position) return @intCast(entry_index);
        }
        return null;
    }

    /// Record that entry `from` passes its parameter to `call`'s callee at
    /// `position`. False means the call may read every slot: the position is
    /// not a tracked parameter, or the call does not say how the two
    /// parameters' slots correspond. Entries must record their forwards in
    /// entry order.
    pub fn addForward(
        self: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        from: u32,
        call: *const DirectCall,
        position: usize,
    ) Allocator.Error!bool {
        const slots = ParamSlots.of(store, layouts, call, position) orelse return false;
        const spec = store.getProcSpecImmediate(call.proc);
        if (spec.external) {
            const reads = publishedReads(store, spec, position) orelse return false;
            const entry = &self.entries.items[from];
            entry.mask |= slots.read(store, reads).? & allSlots(entry.slot_count);
            return true;
        }
        const to = self.entryAt(@backingInt(call.proc), position) orelse return false;
        if (self.forwards.items.len != 0 and self.forwards.items[self.forwards.items.len - 1].from > from) {
            base.invariant("ARC read-slot forwards were recorded out of entry order", .{});
        }
        try self.forwards.append(gpa, .{ .from = from, .to = to, .slots = slots });
        return true;
    }

    /// Index the recorded forwards by the entry that makes them.
    pub fn finishForwards(self: *Summary, gpa: Allocator) Allocator.Error!void {
        self.forward_starts = try gpa.alloc(u32, self.entries.items.len + 1);
        @memset(self.forward_starts, 0);
        for (self.forwards.items) |forward| self.forward_starts[forward.from + 1] += 1;
        for (1..self.forward_starts.len) |index| self.forward_starts[index] += self.forward_starts[index - 1];
    }

    fn forwardsOf(self: *const Summary, entry_index: usize) []const Forward {
        return self.forwards.items[self.forward_starts[entry_index]..self.forward_starts[entry_index + 1]];
    }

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
                entry.roundToPieces();
            }
        }
        var intra = false;
        for (procs) |proc_index| {
            for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
                const entry = &self.entries.items[entry_index];
                for (self.forwardsOf(entry_index)) |forward| {
                    const target = self.entries.items[forward.to];
                    switch (self.states[target.proc]) {
                        .published => entry.mask |= forward.slots.read(store, target.mask).?,
                        .solving => intra = true,
                        .pending => base.invariant("ARC read slots forwarded into a component solved later", .{}),
                    }
                }
                entry.roundToPieces();
            }
        }
        // Masks only grow, so sweeping the component's own forwards until
        // none changes reaches the least fixed point.
        var changed = intra;
        while (changed) {
            changed = false;
            for (procs) |proc_index| {
                for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
                    for (self.forwardsOf(entry_index)) |forward| {
                        const target = self.entries.items[forward.to];
                        if (self.states[target.proc] != .solving) continue;
                        const entry = &self.entries.items[entry_index];
                        const merged = entry.mask | forward.slots.read(store, target.mask).?;
                        if (merged == entry.mask) continue;
                        entry.mask = merged;
                        entry.roundToPieces();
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
