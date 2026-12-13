//! Borrowed read slots (design.md "Borrowed Read Slots").
//!
//! For each borrowed struct parameter of a procedure whose signature ARC
//! solves, the refcounted ownership slots the procedure's body may read: the
//! slots of the fields it reads, and the read slots of every borrowed
//! position it forwards the parameter to. Any other use of the parameter
//! reads every slot. A caller may then give away a field its callee never
//! reads before a borrowed call, and pass the rest of the container.

const std = @import("std");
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
/// the slots the parameter's own reads touch and adds an edge for each
/// forwarding call (`forwardTarget`); `publish` solves the rest.
pub const Summary = struct {
    entries: std.ArrayList(Entry) = .empty,
    /// First entry of each procedure; a procedure's entries are consecutive
    /// and ordered by position.
    first_entry: []u32 = &.{},
    edges: std.ArrayList(Edge) = .empty,

    pub const Edge = struct {
        from: u32,
        to: u32,
    };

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
        self.edges.deinit(gpa);
        gpa.free(self.first_entry);
    }

    /// The entries of procedure `proc_index`.
    pub fn entriesOf(self: *Summary, proc_index: usize) []Entry {
        if (proc_index + 1 >= self.first_entry.len) return &.{};
        return self.entries.items[self.first_entry[proc_index]..self.first_entry[proc_index + 1]];
    }

    /// The entry a call forwards `arg` to at `position`: a borrowed position
    /// of the same layout whose callee neither lends it back nor has a
    /// pinned signature. Null means the call may read every slot.
    pub fn forwardTarget(
        self: *const Summary,
        store: *const LirStore,
        solution: *const arc_solve.Solution,
        callee: LIR.LirProcSpecId,
        arg: LIR.LocalId,
        position: usize,
    ) ?u32 {
        const callee_sig = solution.sigOf(callee);
        if (callee_sig.paramMode(position) != .borrowed) return null;
        const bit = arc_sig.paramBit(position).?;
        if (callee_sig.ret_mode == .borrowed and (callee_sig.ret_lenders & bit) != 0) return null;
        const callee_params = store.getLocalSpan(store.getProcSpecImmediate(callee).args);
        if (position >= GuardedList.borrowLen(callee_params)) return null;
        if (store.getLocal(GuardedList.at(callee_params, position)).layout_idx != store.getLocal(arg).layout_idx) return null;
        const callee_index = @backingInt(callee);
        if (callee_index + 1 >= self.first_entry.len) return null;
        for (self.first_entry[callee_index]..self.first_entry[callee_index + 1]) |entry_index| {
            if (self.entries.items[entry_index].position == position) return @intCast(entry_index);
        }
        return null;
    }

    /// Solve each entry's reads as the least fixed point over its forwarding
    /// edges, and record in `solution` the rows that name fewer than every
    /// refcounted slot.
    pub fn publish(
        self: *Summary,
        gpa: Allocator,
        store: *const LirStore,
        layouts: *const layout_mod.Store,
        solution: *arc_solve.Solution,
    ) Allocator.Error!void {
        const entries = self.entries.items;
        if (entries.len == 0) return;
        // Masks only grow, so a worklist over the reversed edges settles them.
        const reverse_starts = try gpa.alloc(u32, entries.len + 1);
        defer gpa.free(reverse_starts);
        @memset(reverse_starts, 0);
        for (self.edges.items) |edge| reverse_starts[edge.to + 1] += 1;
        for (1..reverse_starts.len) |index| reverse_starts[index] += reverse_starts[index - 1];
        const reverse = try gpa.alloc(u32, self.edges.items.len);
        defer gpa.free(reverse);
        const fill = try gpa.dupe(u32, reverse_starts[0..entries.len]);
        defer gpa.free(fill);
        for (self.edges.items) |edge| {
            reverse[fill[edge.to]] = edge.from;
            fill[edge.to] += 1;
        }
        var work = std.ArrayList(u32).empty;
        defer work.deinit(gpa);
        try work.ensureTotalCapacity(gpa, entries.len);
        for (0..entries.len) |index| work.appendAssumeCapacity(@intCast(index));
        while (work.pop()) |changed| {
            const mask = entries[changed].mask;
            for (reverse[reverse_starts[changed]..reverse_starts[changed + 1]]) |from| {
                const merged = entries[from].mask | mask;
                if (merged == entries[from].mask) continue;
                entries[from].mask = merged;
                try work.append(gpa, from);
            }
        }

        const proc_count = self.first_entry.len - 1;
        var rows = std.ArrayList(arc_sig.ParamReadSlots).empty;
        defer rows.deinit(gpa);
        const spans = try gpa.alloc(arc_sig.ReadSlotSpan, proc_count);
        errdefer gpa.free(spans);
        @memset(spans, .empty);
        for (0..proc_count) |proc_index| {
            const proc_entries = self.entriesOf(proc_index);
            if (proc_entries.len == 0) continue;
            const params = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index))))).args);
            const row_start = rows.items.len;
            for (proc_entries) |entry| {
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
