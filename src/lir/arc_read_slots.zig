//! Borrowed read slots (design.md "Borrowed Read Slots").
//!
//! For each borrowed struct parameter of a procedure whose signature ARC
//! solves, the refcounted ownership slots the procedure's body may read: the
//! slots of the fields it reads, and the read slots of every borrowed
//! position it forwards the parameter to. Any other use of the parameter
//! reads every slot. A caller may then give away a field its callee never
//! reads before a borrowed call, and pass the rest of the container.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const arc_sig = @import("arc_sig.zig");
const arc_solve = @import("arc_solve.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

/// The ownership slot count of a parameter whose read slots are tracked: a
/// plain struct with refcounted fields and at most 64 ownership slots.
pub fn trackedSlotCount(store: *const LirStore, layouts: *const layout_mod.Store, param: LIR.LocalId) ?u32 {
    const value = store.getLocal(param);
    if (value.product != .none) return null;
    const layout = layouts.getLayout(value.layout_idx);
    if (layout.tag != .struct_ or !layouts.layoutContainsRefcounted(layout)) return null;
    const count = layouts.ownershipSlotCount(value.layout_idx);
    if (count == 0 or count > 64) return null;
    return count;
}

/// Every ownership slot of a tracked layout.
pub fn allSlots(slot_count: u32) u64 {
    return if (slot_count == 64) ~@as(u64, 0) else (@as(u64, 1) << @intCast(slot_count)) - 1;
}

/// The ownership slots of `layout_idx` that hold refcounted units.
pub fn refcountedSlots(gpa: Allocator, layouts: *const layout_mod.Store, layout_idx: layout_mod.Idx) Allocator.Error!u64 {
    var slots = std.ArrayList(layout_mod.Store.RcSlot).empty;
    defer slots.deinit(gpa);
    try layouts.appendRcSlots(gpa, layout_idx, 0, &slots);
    var mask: u64 = 0;
    for (slots.items) |slot| mask |= @as(u64, 1) << @intCast(slot.slot);
    return mask;
}

/// The ownership slots of `source_layout` a read of field `field_index`
/// into a local of `target_layout` observes.
pub fn fieldSlots(layouts: *const layout_mod.Store, source_layout: layout_mod.Idx, field_index: u32, target_layout: layout_mod.Idx) u64 {
    const count = layouts.ownershipSlotCount(target_layout);
    if (count == 0) return 0;
    const first = layouts.ownershipSlotBase(source_layout, field_index);
    return allSlots(count) << @intCast(first);
}

/// One tracked borrowed parameter: a plain struct position of a procedure
/// whose signature is not pinned. `mask` holds the slots it reads directly.
pub const Entry = struct {
    proc: u32,
    position: u32,
    slot_count: u32,
    mask: u64 = 0,

    pub fn readsAll(self: *Entry) void {
        self.mask = allSlots(self.slot_count);
    }
};

/// The tracked parameters of every procedure and the borrowed positions
/// each forwards its parameter to. A producer fills `entries[i].mask` with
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
    };

    pub const ProcState = enum(u8) { pending, solving, published };

    /// Every borrowed position of a procedure without a pinned signature
    /// whose parameter is a refcounted plain struct of at most 64 slots.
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
                if (sig.paramMode(position) != .borrowed) continue;
                const param = GuardedList.at(params, position);
                if (!rc_local[@backingInt(param)]) continue;
                const slot_count = trackedSlotCount(store, layouts, param) orelse continue;
                try summary.entries.append(gpa, .{ .proc = @intCast(proc_index), .position = @intCast(position), .slot_count = slot_count });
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

    /// Record that entry `from` passes `arg` to `callee` at `position`.
    /// False means the call may read every slot: the position is not a
    /// tracked borrowed position of a parameter with `arg`'s layout. Entries
    /// must record their forwards in entry order.
    pub fn addForward(
        self: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        from: u32,
        callee: LIR.LirProcSpecId,
        arg: LIR.LocalId,
        position: usize,
    ) Allocator.Error!bool {
        const callee_params = store.getLocalSpan(store.getProcSpecImmediate(callee).args);
        if (position >= GuardedList.borrowLen(callee_params)) return false;
        if (store.getLocal(GuardedList.at(callee_params, position)).layout_idx != store.getLocal(arg).layout_idx) return false;
        const to = self.entryAt(@backingInt(callee), position) orelse return false;
        if (self.forwards.items.len != 0 and self.forwards.items[self.forwards.items.len - 1].from > from) {
            base.invariant("ARC read-slot forwards were recorded out of entry order", .{});
        }
        try self.forwards.append(gpa, .{ .from = from, .to = to });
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

    /// Whether `callee`'s final signature borrows `position` without lending
    /// it back through the result.
    fn lendsOnly(solution: *const arc_solve.Solution, callee: u32, position: u32) bool {
        const sig = solution.sigOf(@fromBackingInt(callee));
        if (sig.paramMode(position) != .borrowed) return false;
        const bit = arc_sig.paramBit(position).?;
        return !(sig.ret_mode == .borrowed and (sig.ret_lenders & bit) != 0);
    }

    /// The slots `callee` may read of the struct it borrows at `position`,
    /// or null when that is not yet known to be fewer than every slot: the
    /// callee's component is unpublished, or its final signature does not
    /// borrow the position.
    pub fn paramReads(self: *const Summary, solution: *const arc_solve.Solution, callee: LIR.LirProcSpecId, position: usize) ?u64 {
        const callee_index = @backingInt(callee);
        if (callee_index >= self.states.len or self.states[callee_index] != .published) return null;
        if (position >= arc_sig.tracked_param_count or !lendsOnly(solution, callee_index, @intCast(position))) return null;
        const entry_index = self.entryAt(callee_index, position) orelse return null;
        return self.entries.items[entry_index].mask;
    }

    /// Solve the masks of the procedures of one call-graph component, whose
    /// signatures and those of every callee outside it are final: a forward
    /// into another component takes its published mask, a forward within
    /// the component is solved as a least fixed point, and a forward to a
    /// position the final signature does not borrow reads every slot.
    pub fn publishComponent(
        self: *Summary,
        solution: *const arc_solve.Solution,
        procs: []const u32,
    ) void {
        for (procs) |proc_index| self.states[proc_index] = .solving;
        var intra = false;
        for (procs) |proc_index| {
            for (self.first_entry[proc_index]..self.first_entry[proc_index + 1]) |entry_index| {
                const entry = &self.entries.items[entry_index];
                for (self.forwardsOf(entry_index)) |forward| {
                    const target = self.entries.items[forward.to];
                    if (!lendsOnly(solution, target.proc, target.position)) {
                        entry.readsAll();
                        continue;
                    }
                    switch (self.states[target.proc]) {
                        .published => entry.mask |= target.mask,
                        .solving => intra = true,
                        .pending => base.invariant("ARC read slots forwarded into a component solved later", .{}),
                    }
                }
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
                        if (self.states[target.proc] != .solving or !lendsOnly(solution, target.proc, target.position)) continue;
                        const entry = &self.entries.items[entry_index];
                        const merged = entry.mask | target.mask;
                        if (merged == entry.mask) continue;
                        entry.mask = merged;
                        changed = true;
                    }
                }
            }
        }
        for (procs) |proc_index| self.states[proc_index] = .published;
    }

    /// Record in `solution` the rows of positions the final signatures still
    /// borrow that name fewer than every refcounted slot.
    pub fn writeRows(
        self: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        solution: *arc_solve.Solution,
    ) Allocator.Error!void {
        if (self.entries.items.len == 0) return;
        const proc_count = self.first_entry.len - 1;
        var rows = std.ArrayList(arc_sig.ParamReadSlots).empty;
        defer rows.deinit(gpa);
        const spans = try gpa.alloc(arc_sig.ReadSlotSpan, proc_count);
        errdefer gpa.free(spans);
        @memset(spans, .empty);
        for (0..proc_count) |proc_index| {
            const proc_entries = self.entriesOf(proc_index);
            if (proc_entries.len == 0) continue;
            if (self.states[proc_index] != .published) base.invariant("ARC read slots of a procedure no component published", .{});
            const params = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index))))).args);
            const row_start = rows.items.len;
            for (proc_entries) |entry| {
                if (solution.sigs[proc_index].paramMode(entry.position) != .borrowed) continue;
                const param = GuardedList.at(params, entry.position);
                const refcounted = try refcountedSlots(gpa, layouts, store.getLocal(param).layout_idx);
                if (entry.mask & refcounted == refcounted) continue;
                try rows.append(gpa, .{ .position = entry.position, .slots = entry.mask & refcounted });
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
