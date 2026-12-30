//! Finds the records and tags a procedure builds out of its own parameters.
//!
//! A procedure often gathers parameters into a record for a callee, or wraps
//! one in a tag, and the callee may hand that value back. Both are called
//! records here. The record's stored units are then the parameters', and
//! keeping them for the procedure's own caller hands those parameters back
//! (design.md "Outcome-Conditioned Argument Restitution"). A record can also
//! hold only some fields of a parameter, or a field's value beside other ones,
//! so the answers say which of its ownership slots are which of a parameter's.
//! ARC's outcome solve and its certifier both ask here; each decides for itself
//! where the units are.
//!
//! The answers hold wherever a value is in scope. A name counts only while
//! nothing gives it a second value: it has one definition, and any other only
//! reads back out of a record what was stored there under that name
//! (`outcome_rereads.zig`).

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");
const arc_dismantle = @import("arc_dismantle.zig");
const arc_sig = @import("arc_sig.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const ParamMask = arc_sig.ParamMask;
const ProductFields = arc_dismantle.ProductFields;
const SlotRange = arc_dismantle.SlotRange;

const ParamRecords = @This();

allocator: Allocator,
/// Each name the last procedure given to `collect` may build a record of.
names: collections.DenseMap(LocalId, Name),
/// The statements that build a counted record, or define a counted name by
/// reading a part or another name.
bindings: std.ArrayList(CFStmtId) = .empty,
/// The records made of parameters, in the order they were settled: each after
/// the ones inside it.
records: std.ArrayList(Record) = .empty,
/// Every name's parts, each name's together.
part_pool: std.ArrayList(Part) = .empty,
/// How many ownership slots each tracked parameter has.
param_slots: [arc_sig.tracked_param_count]u32 = @splat(0),
/// Scratch for the refcounted slots of one parameter.
rc_slots: std.ArrayList(layout_mod.Store.RcSlot) = .empty,

/// A record that holds units of its procedure's parameters.
pub const Record = struct {
    local: LocalId,
    /// The parameters whose every unit it holds, when it holds no other.
    /// Otherwise zero.
    made_of: ParamMask,
};

/// Slots of a value that hold units of one parameter of the procedure.
pub const Part = struct {
    /// The parameter's position.
    position: u8,
    /// Its slots.
    from: SlotRange,
    /// Where the value has them: as many slots in the same order, or the one
    /// slot of a tag that holds them all.
    at: SlotRange,
};

const Name = struct {
    /// How many statements give the name a value of its own. A parameter
    /// starts with one.
    definitions: u32 = 0,
    /// What the record its definition builds is made of.
    parts: union(enum) {
        none,
        fields: LIR.LocalSpan,
        payload: struct { local: LocalId, variant_index: u32 },
        /// It is a constant, an empty list, or a tag with nothing counted in
        /// it, which holds no unit.
        unowned,
    } = .none,
    /// The record built here that the name's value is, by the name it was
    /// built under, and what it was read from under another name.
    record: ?LocalId = null,
    read_from: ?LocalId = null,
    /// Whether what the value holds was found.
    is_settled: bool = false,
    /// Which of its slots hold units of parameters.
    first_part: u32 = 0,
    part_count: u32 = 0,
    /// Whether it may also hold a unit of something else.
    holds_others: bool = false,
    /// The parameters whose units the value is, or zero when it is only some
    /// of a parameter's, or holds others.
    made_of: ParamMask = 0,

    fn isRecord(self: *const Name) bool {
        return switch (self.parts) {
            .fields, .payload => true,
            .none, .unowned => false,
        };
    }
};

pub fn init(allocator: Allocator) ParamRecords {
    return .{ .allocator = allocator, .names = .init(allocator) };
}

/// Release every table.
pub fn deinit(self: *ParamRecords) void {
    self.names.deinit();
    self.bindings.deinit(self.allocator);
    self.records.deinit(self.allocator);
    self.part_pool.deinit(self.allocator);
    self.rc_slots.deinit(self.allocator);
}

/// Find the records the procedure with the statements `stmts` and the
/// parameters `params` builds. `counted` says by local id which locals hold a
/// reference count.
pub fn collect(
    self: *ParamRecords,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    stmts: []const CFStmtId,
    params: LIR.LocalSpan,
    counted: []const bool,
) Allocator.Error!void {
    self.names.clearRetainingCapacity();
    self.bindings.clearRetainingCapacity();
    self.records.clearRetainingCapacity();
    self.part_pool.clearRetainingCapacity();
    var builds_record = false;
    for (stmts) |stmt_id| switch (store.getCFStmtImmediate(stmt_id).*) {
        .assign_struct => |build| if (!build.borrowed and isCounted(counted, build.target)) {
            builds_record = true;
            try self.bindings.append(self.allocator, stmt_id);
            const name = try self.nameOf(build.target);
            name.parts = .{ .fields = build.fields };
        },
        .assign_tag => |tag| if (isCounted(counted, tag.target)) {
            const payload = tag.payload orelse {
                (try self.nameOf(tag.target)).parts = .unowned;
                continue;
            };
            if (!isCounted(counted, payload)) {
                (try self.nameOf(tag.target)).parts = .unowned;
                continue;
            }
            builds_record = true;
            try self.bindings.append(self.allocator, stmt_id);
            const name = try self.nameOf(tag.target);
            name.parts = .{ .payload = .{ .local = payload, .variant_index = tag.variant_index } };
        },
        .assign_ref => |read| switch (read.op.kind) {
            .local, .field, .tag_payload, .tag_payload_struct => if (isCounted(counted, read.target)) {
                try self.bindings.append(self.allocator, stmt_id);
                _ = try self.nameOf(read.target);
            },
            .discriminant, .list_reinterpret, .nominal => {},
        },
        .assign_literal => |literal| if (isCounted(counted, literal.target)) {
            (try self.nameOf(literal.target)).parts = .unowned;
        },
        .assign_list => |list| if (list.elems.len == 0 and isCounted(counted, list.target)) {
            (try self.nameOf(list.target)).parts = .unowned;
        },
        .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .set_local, .store_struct, .store_tag, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
    };
    if (!builds_record) {
        self.names.clearRetainingCapacity();
        return;
    }

    const args = store.getLocalSpan(params);
    for (0..GuardedList.borrowLen(args)) |position| {
        const param = GuardedList.at(args, position);
        if (!isCounted(counted, param)) continue;
        const name = try self.nameOf(param);
        name.definitions += 1;
        const bit = arc_sig.paramBit(position) orelse continue;
        const slots: SlotRange = .{ .first = 0, .count = slotCount(store, layouts, param) };
        self.param_slots[position] = slots.count;
        try self.setParts(name, &.{.{ .position = @intCast(position), .from = slots, .at = slots }});
        name.made_of = bit;
    }
    for (stmts) |stmt_id| body_clone.forEachStmtDef(store, store.getCFStmtImmediate(stmt_id).*, self, countDefinition);
    self.nameRecords(store);
    // Reading a part back into the name it was stored under gives that name
    // no new value, as long as the record itself has only one.
    for (self.bindings.items) |stmt_id| {
        if (self.putsBack(store, stmt_id)) |target| self.names.getPtr(target).?.definitions -= 1;
    }
    var settled = false;
    while (!settled) {
        settled = true;
        for (self.bindings.items) |stmt_id| {
            const target = self.putsBack(store, stmt_id) orelse continue;
            if (self.namesOneRecord(store.getCFStmtImmediate(stmt_id).assign_ref.op.source)) continue;
            // The record may be another one by then, and so may the field.
            const name = self.names.getPtr(target).?;
            if (name.definitions > 1) continue;
            name.definitions += 1;
            settled = false;
        }
    }

    // Each pass settles what is built of, or read out of, settled names. What
    // no pass settles was read out of something that is no parameter's.
    var gives_up = false;
    while (true) {
        settled = true;
        for (self.bindings.items) |stmt_id| {
            const target = body_clone.writtenLocal(store.getCFStmtImmediate(stmt_id).*).?;
            const name = self.names.getPtr(target).?;
            if (name.definitions != 1 or name.is_settled or self.putsBack(store, stmt_id) != null) continue;
            if (!try self.settle(store, layouts, args, stmt_id, target, counted, gives_up)) continue;
            if (name.isRecord() and name.part_count != 0) try self.records.append(self.allocator, .{ .local = target, .made_of = name.made_of });
            settled = false;
        }
        if (!settled) {
            gives_up = false;
        } else {
            if (gives_up) break;
            gives_up = true;
        }
    }
}

/// Find what the value `stmt` defines `target` as holds. False while something
/// it was built of, or read out of, is not settled; `gives_up` takes that as
/// holding no unit of a parameter.
fn settle(
    self: *ParamRecords,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    params: anytype,
    stmt: CFStmtId,
    target: LocalId,
    counted: []const bool,
    gives_up: bool,
) Allocator.Error!bool {
    var parts = std.ArrayList(Part).empty;
    defer parts.deinit(self.allocator);
    var holds_others = false;
    switch (self.names.get(target).?.parts) {
        .fields => |span| {
            const product = ProductFields.of(store, layouts, target);
            const fields = store.getLocalSpan(span);
            for (0..GuardedList.borrowLen(fields)) |index| {
                const field = GuardedList.at(fields, index);
                if (!isCounted(counted, field)) continue;
                const value = switch (self.valueOf(field, gives_up)) {
                    .waiting => return false,
                    .other => {
                        holds_others = true;
                        continue;
                    },
                    .unowned => continue,
                    .known => |value| value,
                };
                const at = if (product) |shape| fieldRange(store, layouts, shape, @intCast(index), field) else null;
                if (at == null or at.?.count != slotCount(store, layouts, field)) {
                    holds_others = true;
                    continue;
                }
                holds_others = holds_others or value.holds_others;
                for (self.partsOfName(&value)) |part| {
                    try parts.append(self.allocator, .{ .position = part.position, .from = part.from, .at = .{ .first = at.?.first + part.at.first, .count = part.at.count } });
                }
            }
            if (dropRepeated(&parts)) holds_others = true;
        },
        .payload => |payload| switch (self.valueOf(payload.local, gives_up)) {
            .waiting => return false,
            .other => holds_others = true,
            .unowned => {},
            // The tag has one slot for whatever it holds, so what is not all
            // of a parameter's has no slot of its own.
            .known => |value| if (value.made_of != 0) {
                for (self.partsOfName(&value)) |part| {
                    // Once for a parameter that lies in several places.
                    const is_first = for (parts.items) |earlier| {
                        if (earlier.position == part.position) break false;
                    } else true;
                    if (!is_first) continue;
                    try parts.append(self.allocator, .{
                        .position = part.position,
                        .from = .{ .first = 0, .count = self.param_slots[part.position] },
                        .at = .{ .first = 0, .count = 1 },
                    });
                }
            } else {
                holds_others = true;
            },
        },
        .none => {
            const op = store.getCFStmtImmediate(stmt).assign_ref.op;
            switch (op.kind) {
                .local => switch (self.valueOf(op.source, gives_up)) {
                    .waiting => return false,
                    .other => holds_others = true,
                    .unowned => {},
                    .known => |value| {
                        holds_others = value.holds_others;
                        try parts.appendSlice(self.allocator, self.partsOfName(&value));
                    },
                },
                .field => switch (self.valueOf(op.source, gives_up)) {
                    .waiting => return false,
                    .other => holds_others = true,
                    .unowned => {},
                    .known => |value| {
                        const product = ProductFields.of(store, layouts, op.source);
                        const range = if (product) |shape| fieldRange(store, layouts, shape, op.index, target) else null;
                        if (range == null or range.?.count != slotCount(store, layouts, target)) {
                            holds_others = true;
                        } else {
                            holds_others = value.holds_others;
                            for (self.partsOfName(&value)) |part| {
                                const read = partWithin(part, range.?) orelse continue;
                                try parts.append(self.allocator, read);
                                if (read.at.count == range.?.count) holds_others = false;
                            }
                        }
                    },
                },
                .tag_payload, .tag_payload_struct => if (self.partRead(store, op, target)) |stored| {
                    switch (self.valueOf(stored, gives_up)) {
                        .waiting => return false,
                        .other => holds_others = true,
                        .unowned => {},
                        .known => |value| {
                            holds_others = value.holds_others;
                            try parts.appendSlice(self.allocator, self.partsOfName(&value));
                        },
                    }
                } else {
                    holds_others = true;
                },
                .discriminant, .list_reinterpret, .nominal => holds_others = true,
            }
        },
        .unowned => {},
    }
    const made_of = if (holds_others) 0 else try self.wholeParams(store, layouts, params, parts.items);
    const name = self.names.getPtr(target).?;
    try self.setParts(name, parts.items);
    name.holds_others = holds_others;
    name.made_of = made_of;
    return true;
}

/// What is known of the value of `local`.
const Value = union(enum) {
    /// Not settled yet.
    waiting,
    /// It is no parameter's.
    other,
    /// It holds no unit.
    unowned,
    known: Name,
};

fn valueOf(self: *const ParamRecords, local: LocalId, gives_up: bool) Value {
    const name = self.names.get(local) orelse return .other;
    if (name.definitions != 1) return .other;
    if (name.parts == .unowned) return .unowned;
    if (!name.is_settled) return if (gives_up) .other else .waiting;
    if (name.part_count != 0) return .{ .known = name };
    return if (name.holds_others) .other else .unowned;
}

/// The parameters `parts` hold every unit of, when that is so of each one they
/// hold any of. Otherwise zero.
fn wholeParams(self: *ParamRecords, store: *const LirStore, layouts: *const layout_mod.Store, params: anytype, parts: []const Part) Allocator.Error!ParamMask {
    var whole: ParamMask = 0;
    for (parts) |part| {
        const bit = arc_sig.paramBit(part.position).?;
        if (whole & bit != 0) continue;
        if (!self.isWhole(part)) {
            const param = GuardedList.at(params, part.position);
            self.rc_slots.clearRetainingCapacity();
            try ProductFields.of(store, layouts, param).?.appendRcSlots(self.allocator, &self.rc_slots);
            for (self.rc_slots.items) |rc_slot| {
                for (parts) |other| {
                    if (other.position == part.position and other.from.contains(rc_slot.slot)) break;
                } else return 0;
            }
        }
        whole |= bit;
    }
    return whole;
}

/// Drop every part of a parameter some unit of which `parts` hold twice: one of
/// the two is a further unit. Returns whether there was one.
fn dropRepeated(parts: *std.ArrayList(Part)) bool {
    var repeated: ParamMask = 0;
    for (parts.items, 0..) |part, index| {
        for (parts.items[index + 1 ..]) |other| {
            if (part.position == other.position and part.from.first < other.from.end() and other.from.first < part.from.end()) {
                repeated |= arc_sig.paramBit(part.position).?;
            }
        }
    }
    if (repeated == 0) return false;
    var kept: usize = 0;
    for (parts.items) |part| {
        if (repeated & arc_sig.paramBit(part.position).? != 0) continue;
        parts.items[kept] = part;
        kept += 1;
    }
    parts.shrinkRetainingCapacity(kept);
    return true;
}

/// What of `part` lies in the slots `range` of its value, numbered from there.
fn partWithin(part: Part, range: SlotRange) ?Part {
    const first = @max(part.at.first, range.first);
    const end = @min(part.at.end(), range.end());
    if (first >= end) return null;
    const at: SlotRange = .{ .first = first - range.first, .count = end - first };
    if (part.at.count != part.from.count) return .{ .position = part.position, .from = part.from, .at = at };
    return .{ .position = part.position, .from = .{ .first = part.from.first + first - part.at.first, .count = end - first }, .at = at };
}

/// The slots of the field `index` of `product`, whose value `field` holds.
fn fieldRange(store: *const LirStore, layouts: *const layout_mod.Store, product: ProductFields, index: u32, field: LocalId) SlotRange {
    const first = product.slotBase(index);
    return .{ .first = first, .count = if (product.shape != null) product.slotBase(index + 1) - first else slotCount(store, layouts, field) };
}

fn slotCount(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) u32 {
    return if (ProductFields.of(store, layouts, local)) |product| product.slotCount() else 1;
}

fn setParts(self: *ParamRecords, name: *Name, parts: []const Part) Allocator.Error!void {
    name.first_part = @intCast(self.part_pool.items.len);
    name.part_count = @intCast(parts.len);
    name.is_settled = true;
    try self.part_pool.appendSlice(self.allocator, parts);
}

fn partsOfName(self: *const ParamRecords, name: *const Name) []const Part {
    return self.part_pool.items[name.first_part..][0..name.part_count];
}

/// Which slots of the value of `local`, a parameter, a record, or what was read
/// out of one, hold units of parameters.
pub fn partsOf(self: *const ParamRecords, local: LocalId) []const Part {
    const name = self.names.get(local) orelse return &.{};
    return if (name.definitions == 1) self.partsOfName(&name) else &.{};
}

/// Whether `part` is all of its parameter's slots.
pub fn isWhole(self: *const ParamRecords, part: Part) bool {
    return part.from.count == self.param_slots[part.position];
}

/// Whether `local` is a record or tag built here.
pub fn isRecord(self: *const ParamRecords, local: LocalId) bool {
    const name = self.names.get(local) orelse return false;
    return name.isRecord();
}

/// Whether the value of `local` holds units of the parameter at `position`.
pub fn holdsParam(self: *const ParamRecords, local: LocalId, position: usize) bool {
    for (self.partsOf(local)) |part| {
        if (part.position == position) return true;
    }
    return false;
}

/// The parameters whose units the record `local` is made of, or zero when it
/// is no such record.
pub fn madeOf(self: *const ParamRecords, local: LocalId) ParamMask {
    const name = self.names.get(local) orelse return 0;
    return if (name.isRecord() and name.definitions == 1) name.made_of else 0;
}

/// The parameters whose units the value of `local` is, as a parameter, a record
/// made of them, or what was read out of one. Zero when it is none of these.
pub fn paramsIn(self: *const ParamRecords, local: LocalId) ParamMask {
    const name = self.names.get(local) orelse return 0;
    return if (name.definitions == 1) name.made_of else 0;
}

/// Whether `stmt` reads a part of a record back into the name it was stored
/// under, which then holds the value it held before.
pub fn restores(self: *const ParamRecords, store: *const LirStore, stmt: CFStmtId) bool {
    const target = self.putsBack(store, stmt) orelse return false;
    return self.keepsValue(target) and self.namesOneRecord(store.getCFStmtImmediate(stmt).assign_ref.op.source);
}

/// Whether nothing gives the parameter or record `local` a second value. Known
/// only in a procedure that builds a record.
pub fn keepsValue(self: *const ParamRecords, local: LocalId) bool {
    const name = self.names.get(local) orelse return true;
    return name.definitions == 1;
}

/// The name `stmt` reads a part back into, when some statement stored that
/// name as that part.
fn putsBack(self: *const ParamRecords, store: *const LirStore, stmt: CFStmtId) ?LocalId {
    if (store.getCFStmtImmediate(stmt).* != .assign_ref) return null;
    const read = store.getCFStmtImmediate(stmt).assign_ref;
    return if (self.partRead(store, read.op, read.target) == read.target) read.target else null;
}

/// Find, for each name read out of a record built here, the record it names.
fn nameRecords(self: *ParamRecords, store: *const LirStore) void {
    var settled = false;
    while (!settled) {
        settled = true;
        for (self.bindings.items) |stmt_id| {
            const target = body_clone.writtenLocal(store.getCFStmtImmediate(stmt_id).*).?;
            const name = self.names.getPtr(target).?;
            if (name.record != null) continue;
            if (name.isRecord()) {
                name.record = target;
            } else {
                // A name built here and given a constant elsewhere names no
                // record.
                const defining = store.getCFStmtImmediate(stmt_id);
                if (defining.* != .assign_ref) continue;
                const read = defining.assign_ref.op;
                const value = if (read.kind == .local) read.source else self.partRead(store, read, target) orelse continue;
                if (value == target) continue;
                name.record = (self.names.get(value) orelse continue).record orelse continue;
                name.read_from = read.source;
            }
            settled = false;
        }
    }
}

/// Whether `local`, which names a record built here, has named that record
/// alone since it was built.
fn namesOneRecord(self: *const ParamRecords, local: LocalId) bool {
    var current = local;
    while (true) {
        const name = self.names.get(current).?;
        if (name.definitions != 1 or self.names.get(name.record.?).?.definitions != 1) return false;
        // What a name was read from was found to name a record before it was.
        current = name.read_from orelse return true;
    }
}

/// The local that `op`, which defines `target`, reads out of the record it was
/// built into.
fn partRead(self: *const ParamRecords, store: *const LirStore, op: LIR.RefOp, target: LocalId) ?LocalId {
    const source = self.names.get(op.source) orelse return null;
    switch (self.names.get(source.record orelse return null).?.parts) {
        .none, .unowned => return null,
        .fields => |fields| return if (op.kind == .field) GuardedList.at(store.getLocalSpan(fields), op.index) else null,
        .payload => |payload| {
            if (op.variant_index != payload.variant_index) return null;
            switch (op.kind) {
                .tag_payload_struct => return payload.local,
                .tag_payload => {
                    if (store.getLocal(target).layout_idx == store.getLocal(payload.local).layout_idx) return payload.local;
                    // One field of a payload that has several.
                    const inner = self.names.get(payload.local) orelse return null;
                    if (inner.definitions != 1 or inner.parts != .fields) return null;
                    return GuardedList.at(store.getLocalSpan(inner.parts.fields), op.index);
                },
                .local, .discriminant, .field, .list_reinterpret, .nominal => return null,
            }
        },
    }
}

fn countDefinition(self: *ParamRecords, local: LocalId) void {
    if (self.names.getPtr(local)) |name| name.definitions += 1;
}

fn nameOf(self: *ParamRecords, local: LocalId) Allocator.Error!*Name {
    const entry = try self.names.getOrPut(local);
    if (!entry.found_existing) entry.value_ptr.* = .{};
    return entry.value_ptr;
}

fn isCounted(counted: []const bool, local: LocalId) bool {
    const index = @backingInt(local);
    return index < counted.len and counted[index];
}

const TestProgram = @import("test_program.zig");

test "a record knows which of its slots are which parameters'" {
    var program = try TestProgram.init();
    defer program.deinit();
    const pair = try program.record(&.{ program.list, program.list });
    const three = try program.record(&.{ program.list, program.list, program.list });
    const held = try program.result(program.list);
    const s = try program.local(pair);
    const t = try program.local(program.list);
    const u = try program.local(program.list);
    const second = try program.local(program.list);
    const nothing = try program.local(program.list);
    const swapped = try program.local(three);
    const wrapped = try program.local(held);
    const back = try program.local(program.list);
    const bare = try program.local(held);
    const twice = try program.local(program.list);
    var stmts: [9]CFStmtId = undefined;
    stmts[8] = try program.ret(u);
    stmts[7] = try program.field(twice, s, 0, stmts[8]);
    stmts[6] = try program.alias(twice, t, stmts[7]);
    stmts[5] = try program.tag(bare, null, stmts[6]);
    stmts[4] = try program.payload(back, wrapped, stmts[5]);
    stmts[3] = try program.tag(wrapped, t, stmts[4]);
    stmts[2] = try program.build(swapped, &.{ second, nothing, t }, stmts[3]);
    stmts[1] = try program.add(.{ .assign_list = .{ .target = nothing, .elems = .empty(), .next = stmts[2] } });
    stmts[0] = try program.field(second, s, 1, stmts[1]);
    const params = try program.store.addLocalSpan(&.{ s, t });
    const counted: [10]bool = @splat(true);

    var records = ParamRecords.init(std.testing.allocator);
    defer records.deinit();
    try records.collect(&program.store, &program.layouts, &stmts, params, &counted);

    // One list of the first parameter, nothing, and the whole second one. It
    // lacks the first parameter's other list, so it is not made of the two.
    try std.testing.expect(records.isRecord(swapped));
    try std.testing.expectEqual(0, records.madeOf(swapped));
    const parts = records.partsOf(swapped);
    try std.testing.expectEqual(2, parts.len);
    for (parts) |part| {
        try std.testing.expectEqual(@as(u64, if (part.position == 0) 0b001 else 0b100), part.at.mask());
        try std.testing.expectEqual(@as(u64, if (part.position == 0) 0b10 else 0b1), part.from.mask());
        try std.testing.expectEqual(part.position == 1, records.isWhole(part));
    }
    // What is read back out of a tag is the parameter that went in.
    try std.testing.expectEqual(0b10, records.madeOf(wrapped));
    try std.testing.expect(records.holdsParam(back, 1));
    // A tag that holds nothing holds no parameter, and neither does a name
    // with two values.
    try std.testing.expectEqual(0, records.madeOf(bare));
    try std.testing.expectEqual(0, records.partsOf(twice).len);
}
