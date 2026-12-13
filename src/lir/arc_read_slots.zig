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
const body_clone = @import("body_clone.zig");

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

const Entry = struct {
    proc: u32,
    position: u32,
    slot_count: u32,
    mask: u64 = 0,
};

const Edge = struct {
    from: u32,
    to: u32,
};

/// Solve every non-pinned procedure's borrowed read slots and record the
/// rows that name fewer than every refcounted slot in `solution`.
pub fn solve(
    gpa: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    solution: *arc_solve.Solution,
) Allocator.Error!void {
    const proc_count = solution.sigs.len;
    var entries = std.ArrayList(Entry).empty;
    defer entries.deinit(gpa);
    // First entry of each procedure; its entries are consecutive.
    const first_entry = try gpa.alloc(u32, proc_count + 1);
    defer gpa.free(first_entry);
    for (0..proc_count) |proc_index| {
        first_entry[proc_index] = @intCast(entries.items.len);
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
            try entries.append(gpa, .{ .proc = @intCast(proc_index), .position = @intCast(position), .slot_count = slot_count });
        }
    }
    first_entry[proc_count] = @intCast(entries.items.len);
    if (entries.items.len == 0) return;

    var edges = std.ArrayList(Edge).empty;
    defer edges.deinit(gpa);
    var aliases = std.AutoHashMapUnmanaged(u32, u32).empty;
    defer aliases.deinit(gpa);
    for (0..proc_count) |proc_index| {
        const start = first_entry[proc_index];
        const end = first_entry[proc_index + 1];
        if (start == end) continue;
        const proc: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        const params = store.getLocalSpan(store.getProcSpecImmediate(proc).args);
        const stmts = solution.procStatements(proc);
        aliases.clearRetainingCapacity();
        for (start..end) |entry_index| {
            const param = GuardedList.at(params, entries.items[entry_index].position);
            try aliases.put(gpa, @backingInt(param), @intCast(entry_index));
        }
        // Borrowed same-layout aliases read what their source reads. An
        // alias two parameters both define reads either one, so each
        // reads every slot.
        while (true) {
            var added = false;
            for (stmts) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .local) continue;
                const assign = stmt.assign_ref;
                const source_entry = aliases.get(@backingInt(assign.op.source)) orelse continue;
                if (!isAlias(store, solution, assign.target, assign.op.source)) continue;
                const slot = try aliases.getOrPut(gpa, @backingInt(assign.target));
                if (!slot.found_existing) {
                    slot.value_ptr.* = source_entry;
                    added = true;
                } else if (slot.value_ptr.* != source_entry) {
                    readsAll(&entries.items[slot.value_ptr.*]);
                    readsAll(&entries.items[source_entry]);
                }
            }
            if (!added) break;
        }
        for (stmts) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id).*;
            switch (stmt) {
                .assign_ref => |assign| {
                    const source_entry = aliases.get(@backingInt(assign.op.source)) orelse continue;
                    const entry = &entries.items[source_entry];
                    switch (assign.op.kind) {
                        .local => if (!isAlias(store, solution, assign.target, assign.op.source)) readsAll(entry),
                        .field => entry.mask |= fieldSlots(
                            layouts,
                            store.getLocal(assign.op.source).layout_idx,
                            assign.op.index,
                            store.getLocal(assign.target).layout_idx,
                        ),
                        .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => readsAll(entry),
                    }
                },
                .assign_call => |call| {
                    const args = store.getLocalSpan(call.args);
                    const callee_sig = solution.sigOf(call.proc);
                    const callee_params = store.getLocalSpan(store.getProcSpecImmediate(call.proc).args);
                    for (0..GuardedList.borrowLen(args)) |position| {
                        const arg = GuardedList.at(args, position);
                        const source_entry = aliases.get(@backingInt(arg)) orelse continue;
                        const target_entry = forwardTarget(store, entries.items, first_entry, callee_sig, call.proc, callee_params, arg, position) orelse {
                            readsAll(&entries.items[source_entry]);
                            continue;
                        };
                        try edges.append(gpa, .{ .from = source_entry, .to = target_entry });
                    }
                },
                else => {
                    var probe = AliasProbe{ .aliases = &aliases, .entries = entries.items };
                    body_clone.forEachStmtRead(store, stmt, &probe, AliasProbe.note);
                },
            }
        }
    }

    // Each entry reads what every position it forwards to reads, solved to
    // the least fixed point: masks only grow, so a worklist over the
    // reversed edges settles it.
    const reverse_starts = try gpa.alloc(u32, entries.items.len + 1);
    defer gpa.free(reverse_starts);
    @memset(reverse_starts, 0);
    for (edges.items) |edge| reverse_starts[edge.to + 1] += 1;
    for (1..reverse_starts.len) |index| reverse_starts[index] += reverse_starts[index - 1];
    const reverse = try gpa.alloc(u32, edges.items.len);
    defer gpa.free(reverse);
    const fill = try gpa.dupe(u32, reverse_starts[0..entries.items.len]);
    defer gpa.free(fill);
    for (edges.items) |edge| {
        reverse[fill[edge.to]] = edge.from;
        fill[edge.to] += 1;
    }
    var work = std.ArrayList(u32).empty;
    defer work.deinit(gpa);
    try work.ensureTotalCapacity(gpa, entries.items.len);
    for (0..entries.items.len) |index| work.appendAssumeCapacity(@intCast(index));
    while (work.pop()) |changed| {
        const mask = entries.items[changed].mask;
        for (reverse[reverse_starts[changed]..reverse_starts[changed + 1]]) |from| {
            const merged = entries.items[from].mask | mask;
            if (merged == entries.items[from].mask) continue;
            entries.items[from].mask = merged;
            try work.append(gpa, from);
        }
    }

    var rows = std.ArrayList(arc_sig.ParamReadSlots).empty;
    defer rows.deinit(gpa);
    const spans = try gpa.alloc(arc_sig.ReadSlotSpan, proc_count);
    errdefer gpa.free(spans);
    @memset(spans, .empty);
    for (0..proc_count) |proc_index| {
        const start = first_entry[proc_index];
        const end = first_entry[proc_index + 1];
        if (start == end) continue;
        const params = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index))))).args);
        const row_start = rows.items.len;
        for (entries.items[start..end]) |entry| {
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

fn readsAll(entry: *Entry) void {
    entry.mask = allSlots(entry.slot_count);
}

/// A borrowed binding of `source`'s layout: it reads only what `source`
/// does, and adds no holder.
fn isAlias(store: *const LirStore, solution: *const arc_solve.Solution, target: LIR.LocalId, source: LIR.LocalId) bool {
    return solution.isBorrowed(target) and store.getLocal(target).layout_idx == store.getLocal(source).layout_idx;
}

/// The tracked entry a call forwards `arg` to at `position`: a borrowed
/// position of the same layout whose callee neither lends it back nor
/// receives it at any owned position.
fn forwardTarget(
    store: *const LirStore,
    entries: []const Entry,
    first_entry: []const u32,
    callee_sig: arc_sig.RcSig,
    callee: LIR.LirProcSpecId,
    callee_params: anytype,
    arg: LIR.LocalId,
    position: usize,
) ?u32 {
    if (callee_sig.paramMode(position) != .borrowed) return null;
    const bit = arc_sig.paramBit(position).?;
    if (callee_sig.ret_mode == .borrowed and (callee_sig.ret_lenders & bit) != 0) return null;
    if (position >= GuardedList.borrowLen(callee_params)) return null;
    if (store.getLocal(GuardedList.at(callee_params, position)).layout_idx != store.getLocal(arg).layout_idx) return null;
    const callee_index = @backingInt(callee);
    if (callee_index + 1 >= first_entry.len) return null;
    for (first_entry[callee_index]..first_entry[callee_index + 1]) |entry_index| {
        if (entries[entry_index].position == position) return @intCast(entry_index);
    }
    return null;
}

const AliasProbe = struct {
    aliases: *const std.AutoHashMapUnmanaged(u32, u32),
    entries: []Entry,

    fn note(self: *AliasProbe, local: LIR.LocalId) void {
        const entry = self.aliases.get(@backingInt(local)) orelse return;
        readsAll(&self.entries[entry]);
    }
};
