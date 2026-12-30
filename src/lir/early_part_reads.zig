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
//! the callee only stores in its result costs a retain either way. So does one
//! it can update in place where every arm that does not need the record uses
//! that part. Where some arm uses neither, the part stays unread: the callee
//! may update it on that arm's outcome alone, and hand the record back untouched
//! on the others.
//!
//! The same holds of a record in one of the procedure's own parameters where an
//! arm does nothing with it: the procedure can then hand the parameter back to
//! its caller there, once it has it back from the call.
//!
//! A record read out of a longer-lived one before the procedure branches can be
//! given to a call on one branch and used up on another. A call that some
//! outcome needs the longer-lived record after then makes that read itself, so
//! that each branch takes the part, and gets it back, on its own.
//!
//! The record may also be given to the call inside another record or a tag built
//! for it, as in `push({ pair: s.pair, limit }, x)`. The statement that stores it there is the
//! one that takes it, so its other parts are read in front of that.
//!
//! A read moves only where the place it reads holds one value from there to
//! the read. Where paths that do not pass the call join the way to the read, as
//! when two calls' results lead to the same arm, those paths make the read
//! themselves as they join it.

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
const SlotRange = arc_dismantle.SlotRange;

/// A direct call given a record.
pub const Call = struct {
    proc: LIR.LirProcSpecId,
    call: CFStmtId,
    /// The statement that takes the record: the call, or the one that stores it
    /// in the record the call is given.
    taker: CFStmtId,
    record: LocalId,
    /// The record's ownership slots whose value the callee can consume.
    taken: u64,
    /// Those of them the callee can update in place.
    changed: u64,
};

/// Move reads in front of each of `calls` that gains from it. The calls of one
/// procedure lie together. Each procedure that gained is appended to `changed`.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store, calls: []const Call, changed: *std.ArrayList(LIR.LirProcSpecId)) Allocator.Error!void {
    var pass: ?Pass = null;
    defer if (pass) |*current| current.deinit();
    for (calls) |call| {
        if (call.taken == 0 or BodyClone.editableProcBody(store, call.proc) == null) continue;
        const assign = store.getCFStmtImmediate(call.call).assign_call;
        const result_switch = try arc_solve.findResultSwitch(allocator, store, layouts, assign.target, assign.next, null) orelse continue;
        if (pass) |*current| if (current.proc != call.proc) {
            current.deinit();
            pass = null;
        };
        if (pass == null) {
            pass = .{ .allocator = allocator, .store = store, .layouts = layouts, .proc = call.proc, .places = .init(allocator), .given = .init(allocator), .before_frame = .init(allocator), .order = undefined };
            errdefer pass = null;
            errdefer pass.?.deinitPlaces();
            pass.?.order = try UseOrder.initFromStore(allocator, store, call.proc);
            errdefer pass.?.order.deinit();
            pass.?.order.join_entry = .keeps_params;
            try pass.?.collectStmts();
        }
        // A rewritten procedure is ordered again for its next call.
        if (try pass.?.moveReads(call, result_switch)) {
            if (changed.getLastOrNull() != call.proc) try changed.append(allocator, call.proc);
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

/// A read of a part of the record.
const PartRead = struct {
    arm: u32,
    stmt: u32,
};

/// A use in an arm of a part the callee can update.
const ChangedUse = struct {
    arm: u32,
    /// The part itself, read here or before the call.
    place: Place,
    /// The statement reading it out of the record, where that is the use.
    read: ?u32,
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
    /// Uses of parts the callee can update.
    changed: std.ArrayList(ChangedUse) = .empty,
    /// Reads out of parts the callee does not update.
    nested: std.ArrayList(PartRead) = .empty,
    /// Reads that only name the record, what holds it, or a part of it.
    names: std.ArrayList(PartRead) = .empty,
    /// Where paths that do not pass the call join the way to one of the reads,
    /// in the order they were found.
    entries: std.AutoArrayHashMapUnmanaged(Entry, void) = .empty,

    fn deinit(self: *Region, allocator: Allocator) void {
        self.members.deinit();
        self.arm.deinit();
        self.work.deinit(allocator);
        self.arms.deinit(allocator);
        self.reads.deinit(allocator);
        self.changed.deinit(allocator);
        self.nested.deinit(allocator);
        self.names.deinit(allocator);
        self.entries.deinit(allocator);
    }

    /// Whether going from `from` on to `to` joins the way at an entry.
    fn entersAt(self: *const Region, from: CFStmtId, to: CFStmtId) bool {
        return self.entries.contains(.{ .from = from, .to = null }) or self.entries.contains(.{ .from = from, .to = to });
    }
};

/// Where a path joins the way to a read.
const Entry = struct {
    from: CFStmtId,
    /// The statement on the way that `from` goes on to. Null where `from` is a
    /// jump, which goes nowhere else.
    to: ?CFStmtId,
};

/// What the statements between a call and the switch on its result read of the
/// record the call is given.
const OnTheWay = struct {
    reads: std.ArrayList(u32) = .empty,
    /// Reads that only name the record, what holds it, or a part of it.
    names: std.ArrayList(u32) = .empty,

    fn deinit(self: *OnTheWay, allocator: Allocator) void {
        self.reads.deinit(allocator);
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
    /// The locals defined before the procedure allocates its dynamic frame.
    before_frame: collections.DenseMap(LocalId, void),

    fn deinitPlaces(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.places.deinit();
        self.fields.deinit(self.allocator);
        self.given.deinit();
        self.before_frame.deinit();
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
        try self.collectBeforeFrame();
    }

    fn giveAll(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..GuardedList.borrowLen(locals)) |index| try self.given.put(GuardedList.at(locals, index), {});
    }

    /// Collect the locals the procedure defines before it allocates its dynamic
    /// frame, which it does at its start.
    fn collectBeforeFrame(self: *Pass) Allocator.Error!void {
        const proc = self.store.getProcSpecImmediate(self.proc);
        const params = self.store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |index| try self.before_frame.put(GuardedList.at(params, index), {});
        var cursor = proc.body.get().?;
        while (true) {
            const stmt = self.store.getCFStmtImmediate(cursor);
            if (stmt.* == .dyn and self.store.stmtRow(stmt.dyn.data) == .frame_alloc) return;
            const target = BodyClone.definedTarget(stmt.*) orelse return;
            try self.before_frame.put(target, {});
            cursor = switch (stmt.*) {
                .dyn => |dyn_stmt| dyn_stmt.next,
                .assign_literal => |assign| assign.next,
                .init_uninitialized,
                .assign_ref,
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
                .join,
                .jump,
                .ret,
                .crash,
                => return,
            };
        }
    }

    /// Whether `local` holds a part read out of a dynamic product, in the
    /// procedure's own frame or in a view that can be held there instead.
    fn isDynamicPart(self: *const Pass, local: LocalId) bool {
        const dyn = self.store.getLocal(local).dyn orelse return false;
        switch (dyn.storage) {
            .frame => {},
            .view => if (!self.before_frame.contains(dyn.desc)) return false,
            .param, .result, .frame_callable => return false,
        }
        const definitions = self.order.topology.defs_of.row(local);
        if (definitions.len != 1) return false;
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
        return stmt.* == .assign_ref and stmt.assign_ref.op.kind == .field;
    }

    /// The field or alias read that is `local`'s one definition.
    fn readDefining(self: *const Pass, local: LocalId) ?@FieldType(LIR.CFStmt, "assign_ref") {
        if (self.given.contains(local) or (self.store.getLocal(local).dyn != null and !self.isDynamicPart(local))) return null;
        const definitions = self.order.topology.defs_of.row(local);
        if (definitions.len != 1) return null;
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
        if (stmt.* != .assign_ref) return null;
        switch (stmt.assign_ref.op.kind) {
            .field, .local => {},
            .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return null,
        }
        return stmt.assign_ref;
    }

    /// Whether each statement defining `local` gives it a value of its own, so
    /// that a read among them can be made elsewhere.
    fn isRead(self: *const Pass, local: LocalId) bool {
        return !self.given.contains(local) and (self.store.getLocal(local).dyn == null or self.isDynamicPart(local));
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

    /// The record's slots that hold the part `local` names.
    fn slotsOf(self: *const Pass, record: Record, local: LocalId) SlotRange {
        // The first slot of `local` that the part named so far starts at.
        var first: u32 = 0;
        var count = self.slotCount(local);
        var cursor = local;
        while (self.places.get(cursor).?.len != record.place.len) {
            const read = self.readDefining(cursor).?;
            if (read.op.kind == .field) {
                const base = ProductFields.of(self.store, self.layouts, read.op.source).?.slotBase(read.op.index);
                if (arc_read_slots.sharesSlots(self.store, self.layouts, read.op.source, read.op.index, cursor)) {
                    first += base;
                } else {
                    first = base;
                    count = @popCount(arc_read_slots.fieldSlots(self.store, self.layouts, read.op.source, read.op.index, cursor));
                }
            }
            cursor = read.op.source;
        }
        return .{ .first = first, .count = count };
    }

    fn slotCount(self: *const Pass, local: LocalId) u32 {
        const value = self.store.getLocal(local);
        if (value.product != .none) return ProductFields.of(self.store, self.layouts, local).?.slotCount();
        return if (value.dyn != null) 1 else self.layouts.ownershipSlotCount(value.layout_idx);
    }

    /// Whether the callee can update some of the part of `record` that `local`
    /// names.
    fn changesPart(self: *const Pass, record: Record, local: LocalId) bool {
        return record.changed & self.slotsOf(record, local).mask() != 0;
    }

    /// Whether the callee can update some of what a read of `source`, or of its
    /// field, gives `target`.
    fn changesRead(self: *const Pass, record: Record, source: LocalId, field: ?u32, target: LocalId) bool {
        const held = self.slotsOf(record, source);
        const index = field orelse return record.changed & held.mask() != 0;
        if (held.count != self.slotCount(source)) return record.changed & held.mask() != 0;
        return (record.changed >> @intCast(held.first)) & arc_read_slots.fieldSlots(self.store, self.layouts, source, index, target) != 0;
    }

    /// The value whose representation alone `stmt` reads for a result that
    /// holds no count: a tag union asked for its tag, or a list for its length.
    /// It is the same in front of the call, whatever the callee updates.
    fn lookedAt(self: *const Pass, stmt: *const LIR.CFStmt) ?LocalId {
        const value, const target = if (stmt.* == .assign_ref and stmt.assign_ref.op.kind == .discriminant)
            .{ stmt.assign_ref.op.source, stmt.assign_ref.target }
        else if (stmt.* == .assign_low_level and stmt.assign_low_level.op.representationArgs() == 1 and stmt.assign_low_level.args.len == 1)
            .{ GuardedList.at(self.store.getLocalSpan(stmt.assign_low_level.args), 0), stmt.assign_low_level.target }
        else
            return null;
        return if (self.isRead(target) and !self.countsValue(target)) value else null;
    }

    /// Whether every use of `local` is a look.
    fn isOnlyLookedAt(self: *const Pass, local: LocalId) bool {
        for (self.order.topology.reads_of.row(local)) |reader| {
            if (self.lookedAt(self.store.getCFStmtImmediate(@fromBackingInt(reader))) != local) return false;
        }
        return true;
    }

    const Use = enum { nothing, name, part, nested, changed, record };

    /// What the statement `stmt_id` in `arm` needs of the record. Its uses of
    /// parts the callee can update are added to `changed`.
    fn useAt(self: *Pass, record: Record, changed: *std.ArrayList(ChangedUse), arm: u32, stmt_id: u32) Allocator.Error!Use {
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(stmt_id));
        if (self.lookedAt(stmt)) |value| {
            return if (self.relate(record, try self.placeOf(value), null) == .apart) .nothing else .part;
        }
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
                .apart => return if (record.holds_root and !self.countsValue(assign.target) and self.isRead(assign.target)) .part else .nothing,
                .around => return if (follows) .name else .record,
                .within => {
                    if (!self.isRead(assign.target)) return .record;
                    if (!self.changesRead(record, assign.op.source, field, assign.target)) return .part;
                    if (!follows) return .record;
                    if (ProductFields.of(self.store, self.layouts, assign.target) != null or self.isOnlyLookedAt(assign.target)) return .name;
                    try changed.append(self.allocator, .{ .arm = arm, .place = try self.placeOf(assign.target), .read = stmt_id });
                    return .changed;
                },
            }
        }
        const Reads = struct {
            pass: *Pass,
            record: Record,
            changed: *std.ArrayList(ChangedUse),
            arm: u32,
            use: Use = .nothing,

            fn note(reads: *@This(), local: LocalId) Allocator.Error!void {
                const place = try reads.pass.placeOf(local);
                switch (reads.pass.relate(reads.record, place, null)) {
                    .apart => {},
                    .around => reads.use = .record,
                    .within => if (reads.pass.changesPart(reads.record, local)) {
                        try reads.changed.append(reads.pass.allocator, .{ .arm = reads.arm, .place = place, .read = null });
                        if (reads.use == .nothing) reads.use = .changed;
                    },
                }
            }
        };
        var reads = Reads{ .pass = self, .record = record, .changed = changed, .arm = arm };
        try BodyClone.tryForEachStmtRead(self.store, stmt.*, &reads, Reads.note);
        return reads.use;
    }

    fn moveReads(self: *Pass, call: Call, result_switch: CFStmtId) Allocator.Error!bool {
        const store = self.store;
        const record = Record{ .local = call.record, .place = try self.placeOf(call.record), .changed = call.changed, .holds_root = self.holdsRoot(call.record) };
        var region = Region{ .members = .init(self.allocator), .arm = .init(self.allocator) };
        defer region.deinit(self.allocator);
        var on_the_way = OnTheWay{};
        defer on_the_way.deinit(self.allocator);
        if (!try self.collectOnTheWay(&region, &on_the_way, record, call.taker, result_switch)) return false;
        const switch_stmt = store.getCFStmtImmediate(result_switch).switch_stmt;
        const branches = store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| try self.walkArm(&region, record, GuardedList.at(branches, index).body);
        try self.walkArm(&region, record, switch_stmt.default_branch);

        for (region.reads.items) |read| {
            if (region.arms.items[read.arm].needs_record) continue;
            if (!try self.canPrecede(&region, record, result_switch, read.stmt)) region.arms.items[read.arm].needs_record = true;
        }
        try self.settleChanged(&region, record, result_switch);
        const can_hand_back = self.canHandBack(record);
        var uses_record = false;
        const gains = for (region.arms.items) |arm| {
            uses_record = uses_record or arm.uses_record;
            if (arm.needs_record or (can_hand_back and !arm.uses_record)) break true;
        } else false;
        if (!gains and !uses_record) return false;
        // A dynamic view holds no unit a call could take.
        const reads_record = call.taker == call.call and store.getLocal(call.record).dyn == null and try self.sharesRecord(record, call.call);
        if (!gains and !reads_record) return false;

        var moving = std.ArrayList(u32).empty;
        defer moving.deinit(self.allocator);
        region.entries.clearRetainingCapacity();
        if (gains) for ([_][]const PartRead{ region.reads.items, region.nested.items }) |reads| {
            for (reads) |read| {
                if (region.arms.items[read.arm].needs_record) continue;
                if (try self.canPrecede(&region, record, result_switch, read.stmt)) try moving.append(self.allocator, read.stmt);
            }
        };
        if (gains) for (region.changed.items) |use| {
            const read = use.read orelse continue;
            if (region.arms.items[use.arm].needs_record) continue;
            if (try self.canPrecede(&region, record, result_switch, read)) try moving.append(self.allocator, read);
        };
        for (moving.items) |read| {
            if (try self.targetIsFree(&region, call.taker, read) and self.agreesWith(moving.items, read)) continue;
            moving.clearRetainingCapacity();
            break;
        }
        if (gains) try moving.appendSlice(self.allocator, on_the_way.reads.items);
        var moved = Moved{ .pass = self, .record = record, .next = .init(self.allocator) };
        defer moved.deinit();
        for (moving.items) |read| try moved.move(@fromBackingInt(read));
        // A name nothing reads from is still a read of the record.
        var index = region.names.items.len;
        while (index != 0) {
            index -= 1;
            const name = region.names.items[index];
            if (!region.arms.items[name.arm].needs_record) try moved.dropUnread(store.getCFStmtImmediate(@fromBackingInt(name.stmt)).assign_ref.target);
        }
        if (gains) for (on_the_way.names.items) |name| {
            try moved.dropUnread(store.getCFStmtImmediate(@fromBackingInt(name)).assign_ref.target);
        };
        if (moved.next.count() == 0 and !reads_record) return false;
        if (moving.items.len == 0) region.entries.clearRetainingCapacity();
        try moved.commit(call.taker, region.entries.keys(), reads_record);
        return true;
    }

    /// Collect what the statements between the taker and the switch on the call's
    /// result read of the record. The callee holds the record there, so each of
    /// those reads goes in front of the call. False when one of the statements
    /// needs the record itself, or can be reached without the taker, or gives
    /// the place the record was read from another value.
    fn collectOnTheWay(self: *Pass, region: *Region, on_the_way: *OnTheWay, record: Record, taker: CFStmtId, result_switch: CFStmtId) Allocator.Error!bool {
        region.arm.clearRetainingCapacity();
        region.work.clearRetainingCapacity();
        try region.work.append(self.allocator, @backingInt(result_switch));
        while (region.work.pop()) |stmt_id| {
            const preds = self.order.topology.preds.rowAt(stmt_id);
            if (preds.len == 0) return false;
            for (preds) |pred| {
                const id: CFStmtId = @fromBackingInt(pred);
                if (id == taker or (try region.arm.getOrPut(id)).found_existing) continue;
                if (self.order.defines(pred, record.place.root)) return false;
                switch (try self.useAt(record, &region.changed, 0, pred)) {
                    .nothing => {},
                    .part, .nested => {
                        const target = BodyClone.writtenLocal(self.store.getCFStmtImmediate(id).*).?;
                        if (self.order.topology.defs_of.row(target).len != 1) return false;
                        try on_the_way.reads.append(self.allocator, pred);
                    },
                    .name => try on_the_way.names.append(self.allocator, pred),
                    .changed, .record => return false,
                }
                try region.work.append(self.allocator, pred);
            }
        }
        return true;
    }

    /// Decide which arms need the record for the sake of a part the callee can
    /// update. Where the callee updates the part and gives such an arm its
    /// result, the arm needs a unit of the part's own however it is read. But
    /// another arm that needs neither the part nor the record can be given the
    /// result of an update, which a unit held for this one would turn into a
    /// copy. So the part is read before the call only where every arm uses it
    /// or needs the record.
    fn settleChanged(self: *Pass, region: *Region, record: Record, result_switch: CFStmtId) Allocator.Error!void {
        for (region.changed.items) |use| {
            const read = use.read orelse continue;
            if (region.arms.items[use.arm].needs_record) continue;
            if (!try self.canPrecede(region, record, result_switch, read)) region.arms.items[use.arm].needs_record = true;
        }
        // An arm found to need the record leaves fewer that must use a part, so
        // an answer holds once no arm changes.
        var settled = false;
        while (!settled) {
            settled = true;
            for (region.changed.items) |use| {
                if (region.arms.items[use.arm].needs_record or self.isUsedInEvery(region, use.place)) continue;
                region.arms.items[use.arm].needs_record = true;
                settled = false;
            }
        }
    }

    /// Whether every arm that does not need the record uses all of the part at
    /// `place`.
    fn isUsedInEvery(self: *const Pass, region: *const Region, place: Place) bool {
        const part = self.path(place);
        for (region.arms.items, 0..) |arm, index| {
            if (arm.needs_record) continue;
            for (region.changed.items) |use| {
                if (use.arm == index and std.mem.startsWith(u32, part, self.path(use.place))) break;
            } else return false;
        }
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
            const use = try self.useAt(record, &region.changed, arm, stmt_id);
            if (use != .nothing) region.arms.items[arm].uses_record = true;
            switch (use) {
                .nothing, .changed => {},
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

    /// Whether the procedure can hand something the callee may update back to
    /// its own caller on some of its outcomes, which are the variants of the tag
    /// union it returns: the record lies in one of its parameters, or was built
    /// of them.
    fn canHandBack(self: *const Pass, record: Record) bool {
        const proc = self.store.getProcSpec(self.proc);
        if (!BodyClone.returnsVariants(self.layouts, proc)) return false;
        return self.isParam(proc, record.place.root) or
            (record.place.len == 0 and self.isBuiltOfParams(proc, record.place.root, record.changed));
    }

    fn isParam(self: *const Pass, proc: LIR.LirProcSpec, local: LocalId) bool {
        const params = self.store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |index| {
            if (GuardedList.at(params, index) == local) return true;
        }
        return false;
    }

    /// Whether the one statement that defines `local` builds a record that
    /// holds a parameter in one of its ownership slots `slots`.
    fn isBuiltOfParams(self: *const Pass, proc: LIR.LirProcSpec, local: LocalId, slots: u64) bool {
        const definitions = self.order.topology.defs_of.row(local);
        if (definitions.len != 1) return false;
        const build = self.store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
        if (build.* != .assign_struct) return false;
        const product = ProductFields.of(self.store, self.layouts, local) orelse return false;
        if (product.shape != null) return false;
        const fields = self.store.getLocalSpan(build.assign_struct.fields);
        for (0..GuardedList.borrowLen(fields)) |index| {
            const field = GuardedList.at(fields, index);
            if (!self.countsValue(field)) continue;
            const count = self.slotCount(field);
            const within = (slots >> @intCast(product.slotBase(@intCast(index)))) & arc_read_slots.allSlots(count);
            if (within != 0 and (self.isParam(proc, field) or self.isBuiltOfParams(proc, field, within))) return true;
        }
        return false;
    }

    /// Whether the read `stmt` can be made before the call instead. Every way
    /// to it either passes the switch, and then no write of the record's root,
    /// or joins such a way at a statement, which is then one of the region's
    /// entries.
    fn canPrecede(self: *Pass, region: *Region, record: Record, result_switch: CFStmtId, stmt: u32) Allocator.Error!bool {
        const first_entry = region.entries.count();
        if (try self.findEntries(region, record, result_switch, stmt)) return true;
        region.entries.shrinkRetainingCapacity(first_entry);
        return false;
    }

    fn findEntries(self: *Pass, region: *Region, record: Record, result_switch: CFStmtId, stmt: u32) Allocator.Error!bool {
        region.arm.clearRetainingCapacity();
        region.work.clearRetainingCapacity();
        try region.work.append(self.allocator, stmt);
        while (region.work.pop()) |stmt_id| {
            if ((try region.arm.getOrPut(@fromBackingInt(stmt_id))).found_existing) continue;
            const preds = self.order.topology.preds.rowAt(stmt_id);
            if (preds.len == 0) return false;
            for (preds) |pred| {
                if (pred == @backingInt(result_switch)) continue;
                const writes = region.members.get(@fromBackingInt(pred)) orelse {
                    const from: CFStmtId = @fromBackingInt(pred);
                    const jumps = self.store.getCFStmtImmediate(from).* == .jump;
                    const entry = Entry{ .from = from, .to = if (jumps) null else @fromBackingInt(stmt_id) };
                    if (region.entries.contains(entry)) continue;
                    if (!try self.isWrittenBefore(pred, record.place.root)) return false;
                    try region.entries.put(self.allocator, entry, {});
                    continue;
                };
                if (writes) return false;
                try region.work.append(self.allocator, pred);
            }
        }
        return true;
    }

    /// Whether the record the call is given is part of another, read out of it
    /// where a path that does not pass the call begins too, and the call is the
    /// last to use it.
    fn sharesRecord(self: *Pass, record: Record, call: CFStmtId) Allocator.Error!bool {
        if (record.place.len == 0 or try self.order.usesAfter(@backingInt(call), record.local)) return false;
        const definition = self.order.topology.defs_of.row(record.local)[0];
        var cursor: u32 = @backingInt(call);
        while (cursor != definition) {
            const preds = self.order.topology.preds.rowAt(cursor);
            if (preds.len != 1) return true;
            cursor = preds[0];
            switch (self.store.getCFStmtImmediate(@fromBackingInt(cursor)).*) {
                .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set => return true,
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
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .join,
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
        return false;
    }

    /// Whether `local` has a value on every way to `stmt`.
    fn isWrittenBefore(self: *Pass, stmt: u32, local: LocalId) Allocator.Error!bool {
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(self.proc).args);
        for (0..GuardedList.borrowLen(params)) |index| {
            if (GuardedList.at(params, index) == local) return true;
        }
        for (self.order.topology.defs_of.row(local)) |definition| {
            if (self.store.getCFStmtImmediate(@fromBackingInt(definition)).* == .init_uninitialized) return false;
        }
        var seen = collections.DenseMap(CFStmtId, void).init(self.allocator);
        defer seen.deinit();
        var work = std.ArrayList(u32).empty;
        defer work.deinit(self.allocator);
        try work.append(self.allocator, stmt);
        while (work.pop()) |stmt_id| {
            if ((try seen.getOrPut(@fromBackingInt(stmt_id))).found_existing) continue;
            if (self.order.defines(stmt_id, local) and self.store.getCFStmtImmediate(@fromBackingInt(stmt_id)).* != .join) continue;
            const preds = self.order.topology.preds.rowAt(stmt_id);
            if (preds.len == 0) return false;
            try work.appendSlice(self.allocator, preds);
        }
        return true;
    }

    /// Whether the local the read `stmt` defines can take its value at `taker`
    /// and at every entry instead: nothing reads an earlier value of it from
    /// there on, and nothing on the way from there to the read gives it another.
    /// Another arm may give it a value of its own.
    fn targetIsFree(self: *Pass, region: *Region, taker: CFStmtId, stmt: u32) Allocator.Error!bool {
        const target = BodyClone.writtenLocal(self.store.getCFStmtImmediate(@fromBackingInt(stmt)).*).?;
        const definitions = self.order.topology.defs_of.row(target);
        if (definitions.len == 1 and region.entries.count() == 0) return true;
        if (definitions.len != 1 and try self.isWrittenOnTheWay(region, taker, stmt, target)) return false;
        if (try self.order.usesAfter(@backingInt(taker), target)) return false;
        for (region.entries.keys()) |entry| {
            const to: u32 = @backingInt(entry.to orelse {
                if (try self.order.usesAfter(@backingInt(entry.from), target)) return false;
                continue;
            });
            if (self.order.reads(to, target)) return false;
            if (!self.order.defines(to, target) and try self.order.usesAfter(to, target)) return false;
        }
        return true;
    }

    /// Whether some statement between `taker` or an entry and the read `stmt`
    /// defines `target`.
    fn isWrittenOnTheWay(self: *Pass, region: *Region, taker: CFStmtId, stmt: u32, target: LocalId) Allocator.Error!bool {
        region.arm.clearRetainingCapacity();
        region.work.clearRetainingCapacity();
        try region.work.append(self.allocator, stmt);
        while (region.work.pop()) |stmt_id| {
            for (self.order.topology.preds.rowAt(stmt_id)) |pred| {
                const id: CFStmtId = @fromBackingInt(pred);
                if (id == taker or region.entersAt(id, @fromBackingInt(stmt_id)) or (try region.arm.getOrPut(id)).found_existing) continue;
                if (self.order.defines(pred, target)) return true;
                try region.work.append(self.allocator, pred);
            }
        }
        return false;
    }

    /// Whether every read of `moving` into the same local as `stmt` reads the
    /// same part, so that one read in front of the call serves them all.
    fn agreesWith(self: *const Pass, moving: []const u32, stmt: u32) bool {
        const read = self.store.getCFStmtImmediate(@fromBackingInt(stmt));
        const target = BodyClone.writtenLocal(read.*).?;
        if (self.order.topology.defs_of.row(target).len == 1) return true;
        for (moving) |other_id| {
            if (other_id == stmt) continue;
            const other = self.store.getCFStmtImmediate(@fromBackingInt(other_id));
            if (BodyClone.writtenLocal(other.*).? != target) continue;
            if (read.* != .assign_ref or other.* != .assign_ref or read.assign_ref.op.kind != .field or other.assign_ref.op.kind != .field) return false;
            if (read.assign_ref.op.index != other.assign_ref.op.index) return false;
            const place = self.places.get(read.assign_ref.op.source).?;
            const other_place = self.places.get(other.assign_ref.op.source).?;
            if (place.root != other_place.root or !std.mem.eql(u32, self.path(place), self.path(other_place))) return false;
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
    /// Those of them that hold parts at an entry.
    entry_locals: std.ArrayList(LocalId) = .empty,
    /// The statement each deleted one is passed over to, and the first moved
    /// read for the call.
    next: collections.DenseMap(CFStmtId, CFStmtId),

    /// The entries that are not jumps, each with the first of its reads in
    /// `joining_reads`. An entry's reads end where the next one's begin.
    joining: std.ArrayList(Joining) = .empty,
    joining_reads: std.ArrayList(LIR.CFStmt) = .empty,

    const Joining = struct { from: CFStmtId, to: CFStmtId, reads: u32 };

    /// `local` holds field `index` of `source`.
    const Part = struct { source: LocalId, index: u32, local: LocalId };

    fn deinit(self: *Moved) void {
        self.before.deinit(self.pass.allocator);
        self.parts.deinit(self.pass.allocator);
        self.added.deinit(self.pass.allocator);
        self.entry_locals.deinit(self.pass.allocator);
        self.joining.deinit(self.pass.allocator);
        self.joining_reads.deinit(self.pass.allocator);
        self.next.deinit();
    }

    fn move(self: *Moved, stmt_id: CFStmtId) Allocator.Error!void {
        if (self.next.contains(stmt_id)) return;
        const pass = self.pass;
        const look = pass.store.getCFStmt(stmt_id);
        if (pass.lookedAt(&look)) |value| {
            try self.before.append(pass.allocator, try self.withSource(look, try self.readBefore(value)));
            try self.next.put(stmt_id, BodyClone.linearNext(look));
            return self.dropUnread(value);
        }
        const assign = pass.store.getCFStmtImmediate(stmt_id).assign_ref;
        const source = try self.readBefore(assign.op.source);
        if (self.partAt(source, assign.op.index)) |part| {
            if (part == assign.target) {
                try self.next.put(stmt_id, assign.next);
                return self.dropUnread(assign.op.source);
            }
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

    /// What the moved statement `stmt` reads.
    fn sourceOf(self: *const Moved, stmt: *const LIR.CFStmt) LocalId {
        return if (stmt.* == .assign_ref) stmt.assign_ref.op.source else GuardedList.at(self.pass.store.getLocalSpan(stmt.assign_low_level.args), 0);
    }

    /// The moved statement `stmt`, reading `source` instead.
    fn withSource(self: *const Moved, stmt: LIR.CFStmt, source: LocalId) Allocator.Error!LIR.CFStmt {
        var changed = stmt;
        if (stmt == .assign_ref) {
            changed.assign_ref.op.source = source;
        } else if (self.sourceOf(&stmt) != source) {
            changed.assign_low_level.args = try self.pass.store.addLocalSpan(&.{source});
        }
        return changed;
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
        const store = self.pass.store;
        const value = store.getLocal(target);
        if (value.dyn == null or value.dyn.?.storage != .view or std.mem.findScalar(LocalId, self.added.items, target) != null) {
            return self.before.append(self.pass.allocator, .{ .assign_ref = .{ .target = target, .op = .field(source, index), .next = undefined } });
        }
        // The call takes the storage a view points into, so what is read
        // after it is held in the procedure's own frame.
        const view = try store.addLocal(value);
        try self.added.append(self.pass.allocator, view);
        try self.before.append(self.pass.allocator, .{ .assign_ref = .{ .target = view, .op = .field(source, index), .next = undefined } });
        try self.before.append(self.pass.allocator, .{ .assign_ref = .{ .target = target, .op = LIR.RefOp.local(view), .next = undefined } });
        store.getLocalPtr(target).dyn_storage = .frame;
    }

    /// Give the call a record it reads itself.
    fn readRecord(self: *Moved, call: CFStmtId) Allocator.Error!void {
        const pass = self.pass;
        const store = pass.store;
        var reads = std.ArrayList(LIR.CFStmt).empty;
        defer reads.deinit(pass.allocator);
        // The local the call's outcomes need, or else the one that has the
        // value everywhere.
        var kept = self.record.local;
        while (kept != self.record.place.root) {
            kept = pass.readDefining(kept).?.op.source;
            if (try pass.order.usesAfter(@backingInt(call), kept)) break;
        }
        const own = try self.holderFrom(&reads, kept, self.record.local);
        for (self.before.items) |*moved| {
            if (self.sourceOf(moved) == self.record.local) moved.* = try self.withSource(moved.*, own);
        }
        try reads.appendSlice(pass.allocator, self.before.items);
        std.mem.swap(std.ArrayList(LIR.CFStmt), &reads, &self.before);
        var args = std.ArrayList(LocalId).empty;
        defer args.deinit(pass.allocator);
        var stmt = store.getCFStmt(call);
        const given = store.getLocalSpan(stmt.assign_call.args);
        for (0..GuardedList.borrowLen(given)) |index| {
            const arg = GuardedList.at(given, index);
            try args.append(pass.allocator, if (arg == self.record.local) own else arg);
        }
        stmt.assign_call.args = try store.addLocalSpan(args.items);
        try store.replaceCFStmt(call, stmt, store.stmtOrigin(call));
    }

    /// Make every moved read at `entry`, starting from the root of the record's
    /// place: the locals the call's reads start from may have no value there.
    fn readAtEntry(self: *Moved, entry: Entry) Allocator.Error!void {
        const pass = self.pass;
        const allocator = pass.allocator;
        var reads = std.ArrayList(LIR.CFStmt).empty;
        defer reads.deinit(allocator);
        // The entry's own local for each local the moved reads read from.
        var own = collections.DenseMap(LocalId, LocalId).init(allocator);
        defer own.deinit();
        for (self.before.items) |*moved| {
            const held = self.sourceOf(moved);
            if (own.contains(held)) continue;
            // Every other source is a holder of the record.
            const place = pass.places.get(held) orelse continue;
            if (pass.relate(self.record, place, null) != .around) continue;
            try own.put(held, try self.holderFrom(&reads, self.record.place.root, held));
        }
        for (self.before.items) |*moved| {
            const target = BodyClone.writtenLocal(moved.*).?;
            var stmt = try self.withSource(moved.*, own.get(self.sourceOf(moved)).?);
            const shared = std.mem.findScalar(LocalId, self.added.items, target) == null;
            const source = for (self.before.items) |*other| {
                if (self.sourceOf(other) == target) break true;
            } else false;
            if (shared) try reads.append(allocator, stmt);
            if (!source) continue;
            stmt.assign_ref.target = try self.addLike(target);
            try own.put(target, stmt.assign_ref.target);
            try reads.append(allocator, stmt);
        }
        const to = entry.to orelse return self.insert(entry.from, &reads);
        if (reads.items.len == 0) return;
        try self.joining.append(allocator, .{ .from = entry.from, .to = to, .reads = @intCast(self.joining_reads.items.len) });
        try self.joining_reads.appendSlice(allocator, reads.items);
    }

    /// A local holding what `holder` does, read out of `from`: a local `holder`
    /// was read out of, or `holder` itself.
    fn holderFrom(self: *Moved, reads: *std.ArrayList(LIR.CFStmt), from: LocalId, holder: LocalId) Allocator.Error!LocalId {
        const pass = self.pass;
        // The field reads between them, innermost first.
        var chain = std.ArrayList(@FieldType(LIR.CFStmt, "assign_ref")).empty;
        defer chain.deinit(pass.allocator);
        var cursor = holder;
        while (cursor != from) {
            const definition = pass.readDefining(cursor).?;
            if (definition.op.kind == .field) try chain.append(pass.allocator, definition);
            cursor = definition.op.source;
        }
        var source = from;
        while (chain.pop()) |definition| {
            const part = try self.addLike(definition.target);
            try reads.append(pass.allocator, .{ .assign_ref = .{ .target = part, .op = .field(source, definition.op.index), .next = undefined } });
            source = part;
        }
        return source;
    }

    fn addLike(self: *Moved, local: LocalId) Allocator.Error!LocalId {
        const added = try self.pass.store.addLocal(self.pass.store.getLocal(local));
        try self.entry_locals.append(self.pass.allocator, added);
        return added;
    }

    /// Put `reads` in front of `stmt`.
    fn insert(self: *Moved, stmt: CFStmtId, reads: *std.ArrayList(LIR.CFStmt)) Allocator.Error!void {
        if (reads.items.len == 0) return;
        try self.next.put(stmt, try self.inFrontOf(reads.items, stmt, self.pass.store.stmtOrigin(stmt)));
    }

    /// Add `reads` in a row in front of `last`. The first of them.
    fn inFrontOf(self: *Moved, reads: []const LIR.CFStmt, last: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        var head = last;
        var remaining = reads.len;
        while (remaining > 0) {
            remaining -= 1;
            var stmt_before = reads[remaining];
            BodyClone.setLinearNext(&stmt_before, head);
            head = try self.pass.store.addCFStmt(stmt_before, origin);
        }
        return head;
    }

    /// Put the reads of each entry that is not a jump between the statement the
    /// path comes from and the one it joins the way at.
    fn joinWay(self: *Moved) Allocator.Error!void {
        const store = self.pass.store;
        for (self.joining.items, 0..) |joining, index| {
            const end = if (index + 1 == self.joining.items.len) self.joining_reads.items.len else self.joining.items[index + 1].reads;
            const to = self.resolve(joining.to);
            const head = try self.inFrontOf(self.joining_reads.items[joining.reads..end], to, store.stmtOrigin(joining.from));
            BodyClone.redirectSuccessors(store, joining.from, Rejoin{ .from = to, .to = head }, Rejoin.resolve);
        }
    }

    /// Go on to `to` where a statement went on to `from`.
    const Rejoin = struct {
        from: CFStmtId,
        to: CFStmtId,

        fn resolve(self: Rejoin, successor: CFStmtId) CFStmtId {
            return if (successor == self.from) self.to else successor;
        }
    };

    fn commit(self: *Moved, taker: CFStmtId, entries: []const Entry, reads_record: bool) Allocator.Error!void {
        const store = self.pass.store;
        for (entries) |entry| try self.readAtEntry(entry);
        if (reads_record) try self.readRecord(taker);
        try self.insert(taker, &self.before);
        for (self.pass.stmts.items) |stmt_id| BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        try self.joinWay();
        const proc_id = self.pass.proc;
        const bodies = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
        for (0..bodies.len) |index| {
            const join_point = GuardedList.atPtr(bodies, index);
            join_point.body = self.resolve(join_point.body);
        }
        const body = store.getProcSpecImmediate(proc_id).body.get().?;
        store.getProcSpecPtr(proc_id).body = .some(self.resolve(body));
        if (self.added.items.len == 0 and self.entry_locals.items.len == 0) return;
        // The added locals are the store's newest, so sorting them keeps the
        // inventory sorted.
        try self.added.appendSlice(self.pass.allocator, self.entry_locals.items);
        self.entry_locals.clearRetainingCapacity();
        std.mem.sort(LocalId, self.added.items, {}, BodyClone.localIdLessThan);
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

const TestProgram = @import("test_program.zig");

const UnreadStores = @import("unread_stores.zig");

/// `match change(s, fails) { Ok(a) => { a, b: s.b }, Err(_) => ... }`, whose
/// failing arm returns `s` where `keeps`, and a record of new lists where it
/// does not. Returns the procedure and the read of `s.b`.
fn updatePair(program: *TestProgram, keeps: bool) Allocator.Error!struct { proc: LIR.LirProcSpecId, record: LocalId, rest: LocalId } {
    const pair = try program.record(&.{ program.list, program.list });
    const change = try program.fallible(pair);
    // The record is read out of a parameter, so nothing else ends with it.
    const outer = try program.record(&.{ pair, .u64 });
    const s = try program.local(outer);
    const fails = try program.local(.u64);
    const inner = try program.local(pair);
    const outcome = try program.local(change.result);
    const changed = try program.local(program.list);
    const rest = try program.local(program.list);
    const made = try program.local(pair);
    const succeeded = try program.payload(changed, outcome, try program.field(rest, inner, 1, try program.build(made, &.{ changed, rest }, try program.ret(made))));
    const failed = if (keeps) try program.ret(inner) else none: {
        const nothing = try program.local(program.list);
        const empty = try program.local(pair);
        const built = try program.build(empty, &.{ nothing, nothing }, try program.ret(empty));
        break :none try program.add(.{ .assign_list = .{ .target = nothing, .elems = .empty(), .next = built } });
    };
    const body = try program.field(inner, s, 0, try program.call(outcome, change.proc, &.{ inner, fails }, try program.match(outcome, succeeded, failed)));
    return .{ .proc = try program.proc(&.{ s, fails }, body, pair), .record = inner, .rest = rest };
}

test "a part one outcome reads is read before the call another outcome undoes" {
    var program = try TestProgram.init();
    defer program.deinit();
    const update = try updatePair(&program, true);
    try UnreadStores.runTest(&program, &.{update.proc});
    // The read runs on every path now, before the call takes the record.
    const start = program.bodyOf(update.proc);
    try program.expectField(start, update.rest, update.record, 1);
    const succeeded, const failed = try program.arms(start);
    try std.testing.expectError(error.TestUnexpectedResult, program.definitionFrom(succeeded, update.rest));
    try std.testing.expectEqual(update.record, program.store.getCFStmt(try program.first(failed, .ret)).ret.value);
    var cursor = start;
    while (program.store.getCFStmt(cursor) != .assign_call) : (cursor = BodyClone.linearNextOrNull(program.store.getCFStmt(cursor)).?) {
        if (BodyClone.definedTarget(program.store.getCFStmt(cursor)) == update.rest) break;
    } else return error.TestUnexpectedResult;
}

test "a loop's record keeps its reads behind the call that changes it" {
    var program = try TestProgram.init();
    defer program.deinit();
    // Each round gives the cell the call's result, so what the cell holds in
    // front of the call is not what the read behind the write finds.
    const pair = try program.record(&.{ program.list, program.list });
    const change = try program.fallible(pair);
    const s = try program.local(pair);
    const fails = try program.local(.u64);
    const cell = try program.local(pair);
    const outcome = try program.local(change.result);
    const changed = try program.local(program.list);
    const stored = try program.local(pair);
    const rest = try program.local(program.list);
    const last = try program.local(pair);
    const write = try program.set(cell, stored, try program.field(rest, cell, 1, try program.build(last, &.{ rest, rest }, try program.ret(last))));
    const succeeded = try program.payload(changed, outcome, try program.build(stored, &.{ changed, changed }, write));
    const body = try program.call(outcome, change.proc, &.{ cell, fails }, try program.match(outcome, succeeded, try program.ret(cell)));
    const caller = try program.proc(&.{ s, fails }, try program.join(0, &.{cell}, body, try program.set(cell, s, try program.jump(0))), pair);
    try UnreadStores.runTest(&program, &.{caller});
    const joined = program.store.getCFStmt(program.bodyOf(caller)).join.body;
    const arms = try program.arms(joined);
    try program.expectField(arms[0], rest, cell, 1);
}

test "a local several statements write takes a part in front of the call only where it can hold it" {
    const Writes = enum { same_part, failing_arm, other_part, on_the_way };
    for (std.enums.values(Writes)) |writes| {
        var program = try TestProgram.init();
        defer program.deinit();
        const triple = try program.record(&.{ program.list, program.list, program.list });
        const change = try program.fallible(triple);
        const outer = try program.record(&.{ triple, .u64 });
        const s = try program.local(outer);
        const fails = try program.local(.u64);
        const inner = try program.local(triple);
        const outcome = try program.local(change.result);
        const changed = try program.local(program.list);
        const rest = try program.local(program.list);
        // `match change(s.inner, fails) { Ok(a) => if fails { a, rest: s.inner.b } else ..., Err(_) => s.inner }`,
        // where the second branch gives `rest` a value too, or the failing arm does.
        var successes: [2]CFStmtId = undefined;
        for (&successes, 0..) |*success, branch| {
            const made = try program.local(triple);
            const end = try program.build(made, &.{ changed, rest, rest }, try program.ret(made));
            const part: u32 = if (writes == .other_part and branch == 1) 2 else 1;
            success.* = try program.field(rest, inner, part, end);
            if (writes == .on_the_way and branch == 1) {
                const length = try program.local(.u64);
                success.* = try program.alias(rest, changed, try program.lowLevel(length, .list_len, &.{rest}, success.*));
            }
        }
        var failed = try program.ret(inner);
        if (writes == .failing_arm) {
            const length = try program.local(.u64);
            const empty = try program.lowLevel(length, .list_len, &.{rest}, failed);
            failed = try program.add(.{ .assign_list = .{ .target = rest, .elems = .empty(), .next = empty } });
        }
        const succeeded = try program.payload(changed, outcome, try program.branch(fails, successes[0], successes[1]));
        const body = try program.field(inner, s, 0, try program.call(outcome, change.proc, &.{ inner, fails }, try program.match(outcome, succeeded, failed)));
        const caller = try program.proc(&.{ s, fails }, body, triple);
        try UnreadStores.runTest(&program, &.{caller});
        const start = program.bodyOf(caller);
        switch (writes) {
            .same_part, .failing_arm => try program.expectField(start, rest, inner, 1),
            .other_part, .on_the_way => try std.testing.expectError(error.TestUnexpectedResult, program.definitionFrom(start, rest)),
        }
    }
}
