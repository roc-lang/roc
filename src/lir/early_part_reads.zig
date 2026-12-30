//! Reads the parts of a record a call is given before the call, where only
//! some of the call's outcomes need the rest of the record.
//!
//! `match push(s.pair, x) { Ok(a) => { ..s.pair, a }, Err(_) => s.pair }` gives
//! `push` a record, reads its other fields once `push` succeeds, and uses it
//! whole when `push` fails. A procedure that leaves its argument whole on an
//! outcome can hand it back there (design.md "Outcome-Conditioned Argument
//! Restitution"), but only to a caller that reads nothing of it on the outcomes
//! that do not. So where the callee never updates what the success arm reads,
//! this pass moves those reads in front of the call. ARC then retains the parts
//! read there, moves the record in, and gets it back on the failing arm. A part
//! the callee only stores in its result costs a retain either way. One it
//! updates in place stays unread: the callee may update it on the failing
//! outcome alone, and hand the record back untouched on the other.
//!
//! The same holds of a record in one of the procedure's own parameters where an
//! arm does nothing with it: the procedure can then hand the parameter back to
//! its caller there, once it has it back from the call.
//!
//! A read moves only where the place it reads holds one value from the call to
//! the read, and where the call is the only way to the read.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const arc_dismantle = @import("arc_dismantle.zig");
const arc_read_slots = @import("arc_read_slots.zig");
const arc_solve = @import("arc_solve.zig");
const UseOrder = @import("use_order.zig").UseOrder;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const ProductFields = arc_dismantle.ProductFields;

/// A direct call given a record.
pub const Call = struct {
    proc: LIR.LirProcSpecId,
    call: CFStmtId,
    record: LocalId,
    /// The record's ownership slots whose value the callee can consume.
    taken: u64,
    /// Those of them the callee can update in place.
    changed: u64,
};

/// Move reads in front of each of `calls` that gains from it. The calls of one
/// procedure lie together.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store, calls: []const Call) Allocator.Error!void {
    var pass: ?Pass = null;
    defer if (pass) |*current| current.deinit();
    for (calls) |call| {
        if (call.taken == 0 or BodyClone.editableProcBody(store, call.proc) == null) continue;
        const assign = store.getCFStmtImmediate(call.call).assign_call;
        const result_switch = try arc_solve.findResultSwitch(allocator, store, layouts, assign.target, assign.next, .absent) orelse continue;
        if (pass) |*current| if (current.proc != call.proc) {
            current.deinit();
            pass = null;
        };
        if (pass == null) {
            pass = .{ .allocator = allocator, .store = store, .layouts = layouts, .proc = call.proc, .places = .init(allocator), .given = .init(allocator), .order = undefined };
            errdefer pass = null;
            errdefer pass.?.deinitPlaces();
            pass.?.order = try UseOrder.initFromStore(allocator, store, call.proc);
            errdefer pass.?.order.deinit();
            pass.?.order.join_entry = .keeps_params;
            try pass.?.collectStmts();
        }
        // A rewritten procedure is ordered again for its next call.
        if (try pass.?.moveReads(call, result_switch)) {
            pass.?.deinit();
            pass = null;
        }
    }
}

/// What a local names: a value some local holds, or a part of one.
const Place = struct {
    root: LocalId,
    /// The fields leading from the root's value to the part, in `Pass.fields`.
    start: u32,
    len: u32,
};

/// How the place a statement reads lies to the record the call is given.
const Relation = enum {
    /// Neither holds the other.
    apart,
    /// It holds the record, or is it.
    around,
    /// It is a part of the record.
    within,
};

const Arm = struct {
    head: CFStmtId,
    /// Something here needs the record, or a part the callee can update.
    needs_record: bool = false,
    /// Something here names the record or reads any of it.
    uses_record: bool = false,
};

/// A read of a part the callee does not update.
const PartRead = struct {
    arm: u32,
    stmt: u32,
};

/// The statements control can reach from the call before the place the record
/// was read from is written again.
const Region = struct {
    /// Whether each statement writes that place's root.
    members: collections.DenseMap(CFStmtId, bool),
    arm: collections.DenseMap(CFStmtId, void),
    work: std.ArrayList(u32) = .empty,
    arms: std.ArrayList(Arm) = .empty,
    reads: std.ArrayList(PartRead) = .empty,
    /// Reads out of parts the callee does not update.
    nested: std.ArrayList(PartRead) = .empty,
    /// Reads that only name the record, what holds it, or a part of it.
    names: std.ArrayList(PartRead) = .empty,

    fn deinit(self: *Region, allocator: Allocator) void {
        self.members.deinit();
        self.arm.deinit();
        self.work.deinit(allocator);
        self.arms.deinit(allocator);
        self.reads.deinit(allocator);
        self.nested.deinit(allocator);
        self.names.deinit(allocator);
    }
};

/// The record one call is given, and its place.
const Record = struct {
    local: LocalId,
    place: Place,
    changed: u64,
    /// Whether the record holds every refcounted part of its root, so handing
    /// it over hands over the root, and what lies beside it in the root is read
    /// before the call too.
    holds_root: bool,
};

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    proc: LIR.LirProcSpecId,
    order: UseOrder,
    stmts: std.ArrayList(CFStmtId) = .empty,
    places: collections.DenseMap(LocalId, Place),
    fields: std.ArrayList(u32) = .empty,
    /// The parameters of the procedure and of its joins, which are given values
    /// no statement defining them shows.
    given: collections.DenseMap(LocalId, void),

    fn deinitPlaces(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.places.deinit();
        self.fields.deinit(self.allocator);
        self.given.deinit();
    }

    fn deinit(self: *Pass) void {
        self.order.deinit();
        self.deinitPlaces();
    }

    /// Collect the procedure's statements, and the parameters among its locals.
    fn collectStmts(self: *Pass) Allocator.Error!void {
        const proc = self.store.getProcSpecImmediate(self.proc);
        try self.giveAll(proc.args);
        var walk = try BodyClone.ReachableStmts.initWithAllocator(self.store, proc.body.get().?, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            try self.stmts.append(self.allocator, stmt_id);
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .join) try self.giveAll(stmt.join.params);
        }
    }

    fn giveAll(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..GuardedList.borrowLen(locals)) |index| try self.given.put(GuardedList.at(locals, index), {});
    }

    /// The field or alias read that is `local`'s one definition.
    fn readDefining(self: *const Pass, local: LocalId) ?@FieldType(LIR.CFStmt, "assign_ref") {
        if (self.given.contains(local) or self.store.getLocal(local).dyn != null) return null;
        const definitions = self.order.topology.defs_of.row(local);
        if (definitions.len != 1) return null;
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
        if (stmt.* != .assign_ref) return null;
        switch (stmt.assign_ref.op.kind) {
            .field, .local => {},
            .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return null,
        }
        return if (self.store.getLocal(stmt.assign_ref.op.source).dyn == null) stmt.assign_ref else null;
    }

    fn countsValue(self: *const Pass, local: LocalId) bool {
        return self.layouts.layoutContainsRefcounted(self.layouts.getLayout(self.store.getLocal(local).layout_idx));
    }

    /// The place `local` names wherever it is read. A local read after its root
    /// has another value names a value of its own.
    fn placeOf(self: *Pass, local: LocalId) Allocator.Error!Place {
        if (self.places.get(local)) |place| return place;
        // The locals between this one and the first whose place is known.
        var chain = std.ArrayList(LocalId).empty;
        defer chain.deinit(self.allocator);
        var cursor = local;
        var place = while (true) {
            if (self.places.get(cursor)) |known| break known;
            try chain.append(self.allocator, cursor);
            const read = if (self.countsValue(cursor)) self.readDefining(cursor) else null;
            cursor = (read orelse break Place{ .root = cursor, .start = 0, .len = 0 }).op.source;
        };
        while (chain.pop()) |named| {
            if (named != place.root) {
                const read = self.readDefining(named).?;
                if (try self.followsRoot(place.root, named)) {
                    if (read.op.kind == .field) {
                        const start: u32 = @intCast(self.fields.items.len);
                        for (0..place.len) |index| try self.fields.append(self.allocator, self.fields.items[place.start + index]);
                        try self.fields.append(self.allocator, read.op.index);
                        place = .{ .root = place.root, .start = start, .len = place.len + 1 };
                    }
                } else place = .{ .root = named, .start = 0, .len = 0 };
            }
            try self.places.put(named, place);
        }
        return place;
    }

    /// Whether the record named `local` holds every refcounted part of the root
    /// of its place.
    fn holdsRoot(self: *const Pass, local: LocalId) bool {
        var part = local;
        while (self.places.get(part).?.len != 0) {
            const read = self.readDefining(part).?;
            if (read.op.kind == .field and !arc_dismantle.projectionOwnsAllRc(self.store, self.layouts, read.op.source, part, arc_dismantle.encodeProjection(read.op).?)) return false;
            part = read.op.source;
        }
        return true;
    }

    fn followsRoot(self: *Pass, root: LocalId, local: LocalId) Allocator.Error!bool {
        for (self.order.topology.defs_of.row(root)) |definition| {
            if (try self.order.usesAfter(definition, local)) return false;
        }
        return true;
    }

    fn path(self: *const Pass, place: Place) []const u32 {
        return self.fields.items[place.start..][0..place.len];
    }

    fn relate(self: *const Pass, record: Record, place: Place, field: ?u32) Relation {
        if (place.root != record.place.root) return .apart;
        const own = self.path(record.place);
        const other = self.path(place);
        const shared = @min(own.len, other.len);
        if (!std.mem.eql(u32, own[0..shared], other[0..shared])) return .apart;
        if (other.len >= own.len) return if (other.len == own.len and field == null) .around else .within;
        return if (field == null or own[other.len] == field.?) .around else .apart;
    }

    /// The record's slot where the part `local` names starts.
    fn firstSlot(self: *const Pass, record: Record, local: LocalId) u32 {
        var first: u32 = 0;
        var cursor = local;
        while (self.places.get(cursor).?.len != record.place.len) {
            const read = self.readDefining(cursor).?;
            if (read.op.kind == .field) first += ProductFields.of(self.store, self.layouts, read.op.source).?.slotBase(read.op.index);
            cursor = read.op.source;
        }
        return first;
    }

    fn changesIn(self: *const Pass, record: Record, first: u32, local: LocalId) bool {
        const count = self.layouts.ownershipSlotCount(self.store.getLocal(local).layout_idx);
        return count != 0 and (record.changed >> @intCast(first)) & arc_read_slots.allSlots(count) != 0;
    }

    /// Whether the callee can update some of the part of `record` that `local`
    /// names.
    fn changesPart(self: *const Pass, record: Record, local: LocalId) bool {
        return self.changesIn(record, self.firstSlot(record, local), local);
    }

    const Use = enum { nothing, name, part, nested, record };

    /// What `stmt` needs of the record.
    fn useAt(self: *Pass, record: Record, stmt: *const LIR.CFStmt) Allocator.Error!Use {
        if (stmt.* == .assign_ref) read: {
            const assign = stmt.assign_ref;
            const field: ?u32 = switch (assign.op.kind) {
                .field => assign.op.index,
                .local => null,
                .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => break :read,
            };
            const source = try self.placeOf(assign.op.source);
            switch (self.relate(record, source, null)) {
                .apart => return .nothing,
                // A record read out of the given one is a view of it, so what
                // is read through the view follows it in front of the call.
                .within => if (!self.changesPart(record, assign.op.source)) {
                    return if (field == null) .name else if (self.readDefining(assign.target) != null) .nested else .nothing;
                },
                .around => {},
            }
            // A name for the record, or for what holds it, is followed to its
            // own reads.
            const follows = (try self.placeOf(assign.target)).root == record.place.root;
            switch (self.relate(record, source, field)) {
                .apart => return if (record.holds_root and !self.countsValue(assign.target) and self.readDefining(assign.target) != null) .part else .nothing,
                .around => return if (follows) .name else .record,
                .within => {
                    if (self.readDefining(assign.target) == null) return .record;
                    const base = if (field) |index| ProductFields.of(self.store, self.layouts, assign.op.source).?.slotBase(index) else 0;
                    if (!self.changesIn(record, self.firstSlot(record, assign.op.source) + base, assign.target)) return .part;
                    return if (follows and ProductFields.of(self.store, self.layouts, assign.target) != null) .name else .record;
                },
            }
        }
        const Reads = struct {
            pass: *Pass,
            record: Record,
            needs: bool = false,

            fn note(reads: *@This(), local: LocalId) Allocator.Error!void {
                if (reads.needs or reads.pass.store.getLocal(local).dyn != null) return;
                reads.needs = switch (reads.pass.relate(reads.record, try reads.pass.placeOf(local), null)) {
                    .apart => false,
                    .around => true,
                    .within => reads.pass.changesPart(reads.record, local),
                };
            }
        };
        var reads = Reads{ .pass = self, .record = record };
        try BodyClone.tryForEachStmtRead(self.store, stmt.*, &reads, Reads.note);
        return if (reads.needs) .record else .nothing;
    }

    fn moveReads(self: *Pass, call: Call, result_switch: CFStmtId) Allocator.Error!bool {
        const store = self.store;
        const value = store.getLocal(call.record);
        if (value.dyn != null or value.product != .none) return false;
        const record = Record{ .local = call.record, .place = try self.placeOf(call.record), .changed = call.changed, .holds_root = self.holdsRoot(call.record) };
        if (self.order.defines(@backingInt(call.call), record.place.root)) return false;
        // Only the call may lead to the switch.
        var between = result_switch;
        while (between != call.call) {
            const preds = self.order.topology.preds.rowAt(@backingInt(between));
            if (preds.len != 1) return false;
            between = @fromBackingInt(preds[0]);
        }

        var region = Region{ .members = .init(self.allocator), .arm = .init(self.allocator) };
        defer region.deinit(self.allocator);
        const switch_stmt = store.getCFStmtImmediate(result_switch).switch_stmt;
        const branches = store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| try self.walkArm(&region, record, GuardedList.at(branches, index).body);
        try self.walkArm(&region, record, switch_stmt.default_branch);

        for (region.reads.items) |read| {
            if (region.arms.items[read.arm].needs_record) continue;
            if (!try self.onlyThroughCall(&region, result_switch, read.stmt)) region.arms.items[read.arm].needs_record = true;
        }
        const can_hand_back = self.canHandBack(record.place.root);
        for (region.arms.items) |arm| {
            if (arm.needs_record or (can_hand_back and !arm.uses_record)) break;
        } else return false;

        var moved = Moved{ .pass = self, .record = record, .next = .init(self.allocator) };
        defer moved.deinit();
        for (region.reads.items) |read| {
            if (!region.arms.items[read.arm].needs_record) try moved.move(@fromBackingInt(read.stmt));
        }
        for (region.nested.items) |read| {
            if (region.arms.items[read.arm].needs_record) continue;
            if (try self.onlyThroughCall(&region, result_switch, read.stmt)) try moved.move(@fromBackingInt(read.stmt));
        }
        // A name nothing reads from is still a read of the record.
        var index = region.names.items.len;
        while (index != 0) {
            index -= 1;
            const name = region.names.items[index];
            if (!region.arms.items[name.arm].needs_record) try moved.dropUnread(store.getCFStmtImmediate(@fromBackingInt(name.stmt)).assign_ref.target);
        }
        if (moved.next.count() == 0) return false;
        try moved.commit(call.call);
        return true;
    }

    fn walkArm(self: *Pass, region: *Region, record: Record, head: CFStmtId) Allocator.Error!void {
        for (region.arms.items) |arm| {
            if (arm.head == head) return;
        }
        switch (self.store.getCFStmtImmediate(head).*) {
            .crash, .runtime_error, .comptime_exhaustiveness_failed => return,
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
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
            => {},
        }
        const arm: u32 = @intCast(region.arms.items.len);
        try region.arms.append(self.allocator, .{ .head = head });
        region.arm.clearRetainingCapacity();
        region.work.clearRetainingCapacity();
        try region.work.append(self.allocator, @backingInt(head));
        while (region.work.pop()) |stmt_id| {
            const id: CFStmtId = @fromBackingInt(stmt_id);
            if ((try region.arm.getOrPut(id)).found_existing) continue;
            const use = try self.useAt(record, self.store.getCFStmtImmediate(id));
            if (use != .nothing) region.arms.items[arm].uses_record = true;
            switch (use) {
                .nothing => {},
                .name => try region.names.append(self.allocator, .{ .arm = arm, .stmt = stmt_id }),
                .part => try region.reads.append(self.allocator, .{ .arm = arm, .stmt = stmt_id }),
                .nested => try region.nested.append(self.allocator, .{ .arm = arm, .stmt = stmt_id }),
                .record => region.arms.items[arm].needs_record = true,
            }
            const writes = self.order.defines(stmt_id, record.place.root);
            try region.members.put(id, writes);
            if (writes) continue;
            const Successors = struct {
                allocator: Allocator,
                work: *std.ArrayList(u32),
                err: ?Allocator.Error = null,

                fn note(successors: *@This(), successor: u32) void {
                    if (successors.err != null) return;
                    successors.work.append(successors.allocator, successor) catch |err| {
                        successors.err = err;
                    };
                }
            };
            var successors = Successors{ .allocator = self.allocator, .work = &region.work };
            const unresolved = UseOrder.forEachSuccessor(self.store, self.order.topology.tables, stmt_id, &successors, Successors.note);
            if (successors.err) |err| return err;
            if (unresolved) region.arms.items[arm].needs_record = true;
        }
    }

    /// Whether `local` is a parameter the procedure can hand back on some of
    /// its outcomes, which are the variants of the tag union it returns.
    fn canHandBack(self: *const Pass, local: LocalId) bool {
        const proc = self.store.getProcSpec(self.proc);
        if (proc.dyn_result == .none) {
            const result = self.layouts.getLayout(proc.ret_layout);
            if (result.tag != .tag_union or self.layouts.getTagUnionInfo(result).variants.len < 2) return false;
        }
        const params = self.store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |index| {
            if (GuardedList.at(params, index) == local) return true;
        }
        return false;
    }

    /// Whether every way to `stmt` passes the switch, and then no write of the
    /// record's root.
    fn onlyThroughCall(self: *Pass, region: *Region, result_switch: CFStmtId, stmt: u32) Allocator.Error!bool {
        region.arm.clearRetainingCapacity();
        region.work.clearRetainingCapacity();
        try region.work.append(self.allocator, stmt);
        while (region.work.pop()) |stmt_id| {
            if ((try region.arm.getOrPut(@fromBackingInt(stmt_id))).found_existing) continue;
            const preds = self.order.topology.preds.rowAt(stmt_id);
            if (preds.len == 0) return false;
            for (preds) |pred| {
                if (pred == @backingInt(result_switch)) continue;
                const writes = region.members.get(@fromBackingInt(pred)) orelse return false;
                if (writes) return false;
                try region.work.append(self.allocator, pred);
            }
        }
        return true;
    }
};

/// The reads moved in front of one call.
const Moved = struct {
    pass: *Pass,
    record: Record,
    before: std.ArrayList(LIR.CFStmt) = .empty,
    /// The parts of the record `before` reads.
    parts: std.ArrayList(Part) = .empty,
    /// Locals added to the procedure.
    added: std.ArrayList(LocalId) = .empty,
    /// The statement each deleted one is passed over to, and the first moved
    /// read for the call.
    next: collections.DenseMap(CFStmtId, CFStmtId),

    /// `local` holds field `index` of `source`.
    const Part = struct { source: LocalId, index: u32, local: LocalId };

    fn deinit(self: *Moved) void {
        self.before.deinit(self.pass.allocator);
        self.parts.deinit(self.pass.allocator);
        self.added.deinit(self.pass.allocator);
        self.next.deinit();
    }

    fn move(self: *Moved, stmt_id: CFStmtId) Allocator.Error!void {
        if (self.next.contains(stmt_id)) return;
        const pass = self.pass;
        const assign = pass.store.getCFStmtImmediate(stmt_id).assign_ref;
        const source = try self.readBefore(assign.op.source);
        if (self.partAt(source, assign.op.index)) |part| {
            var stmt = pass.store.getCFStmt(stmt_id);
            if (stmt.assign_ref.op.kind == .local and stmt.assign_ref.op.source == part) return;
            stmt.assign_ref.op = LIR.RefOp.local(part);
            try pass.store.replaceCFStmt(stmt_id, stmt, pass.store.stmtOrigin(stmt_id));
            return;
        }
        try self.read(assign.target, source, assign.op.index);
        try self.next.put(stmt_id, assign.next);
        try self.dropUnread(assign.op.source);
    }

    /// Delete the read defining `local`, and those it was read out of, where
    /// nothing reads them any more.
    fn dropUnread(self: *Moved, local: LocalId) Allocator.Error!void {
        const pass = self.pass;
        var unread = local;
        while (unread != self.record.local) {
            const definition = pass.readDefining(unread) orelse return;
            const definition_stmt: CFStmtId = @fromBackingInt(pass.order.topology.defs_of.row(unread)[0]);
            if (self.next.contains(definition_stmt)) return;
            for (pass.order.topology.reads_of.row(unread)) |reader| {
                if (!self.next.contains(@fromBackingInt(reader))) return;
            }
            try self.next.put(definition_stmt, definition.next);
            unread = definition.op.source;
        }
    }

    /// The local holding, before the call, what `local` names after it.
    fn readBefore(self: *Moved, local: LocalId) Allocator.Error!LocalId {
        const pass = self.pass;
        const place = pass.places.get(local).?;
        if (pass.relate(self.record, place, null) == .around) {
            // The record was read out of a local naming the same place.
            var holder = self.record.local;
            while (pass.places.get(holder).?.len != place.len) holder = pass.readDefining(holder).?.op.source;
            return holder;
        }
        const definition = pass.readDefining(local).?;
        const source = try self.readBefore(definition.op.source);
        if (definition.op.kind == .local) return source;
        if (self.partAt(source, definition.op.index)) |part| return part;
        const part = try pass.store.addLocal(pass.store.getLocal(local));
        try self.added.append(pass.allocator, part);
        try self.read(part, source, definition.op.index);
        return part;
    }

    fn partAt(self: *const Moved, source: LocalId, index: u32) ?LocalId {
        for (self.parts.items) |part| {
            if (part.source == source and part.index == index) return part.local;
        }
        return null;
    }

    fn read(self: *Moved, target: LocalId, source: LocalId, index: u32) Allocator.Error!void {
        try self.parts.append(self.pass.allocator, .{ .source = source, .index = index, .local = target });
        try self.before.append(self.pass.allocator, .{ .assign_ref = .{ .target = target, .op = .field(source, index), .next = undefined } });
    }

    fn commit(self: *Moved, call: CFStmtId) Allocator.Error!void {
        const store = self.pass.store;
        const origin = store.stmtOrigin(call);
        var head = call;
        while (self.before.pop()) |added| {
            var stmt = added;
            stmt.assign_ref.next = head;
            head = try store.addCFStmt(stmt, origin);
        }
        try self.next.put(call, head);
        for (self.pass.stmts.items) |stmt_id| BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        const proc_id = self.pass.proc;
        const bodies = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
        for (0..bodies.len) |index| {
            const join_point = GuardedList.atPtr(bodies, index);
            join_point.body = self.resolve(join_point.body);
        }
        const body = store.getProcSpecImmediate(proc_id).body.get().?;
        store.getProcSpecPtr(proc_id).body = .some(self.resolve(body));
        if (self.added.items.len == 0) return;
        // The added locals are the store's newest, so the inventory stays
        // sorted.
        var frame = std.ArrayList(LocalId).empty;
        defer frame.deinit(self.pass.allocator);
        const locals = store.getLocalSpan(store.getProcSpecImmediate(proc_id).frame_locals);
        for (0..locals.len) |index| try frame.append(self.pass.allocator, GuardedList.at(locals, index));
        try frame.appendSlice(self.pass.allocator, self.added.items);
        const span = try store.addLocalSpan(frame.items);
        store.getProcSpecPtr(proc_id).frame_locals = span;
    }

    fn resolve(self: *Moved, stmt_id: CFStmtId) CFStmtId {
        var target = stmt_id;
        while (self.next.get(target)) |next| target = next;
        return target;
    }
};
