//! Finds the records a procedure builds out of its own parameters.
//!
//! A procedure often gathers parameters into a record for a callee, which may
//! hand that record back. The record's unit is then the parameters' units, and
//! handing it to the procedure's own caller hands back each of them (design.md
//! "Outcome-Conditioned Argument Restitution"). ARC's outcome solve and its
//! certifier both ask here which parameters a record is made of; each decides
//! for itself where the units are.
//!
//! The answers hold wherever a value is in scope. A name counts only while
//! nothing gives it a second value: it has one definition, and any other only
//! reads back out of a record what was stored there under that name
//! (`outcome_rereads.zig`).

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const arc_sig = @import("arc_sig.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const ParamMask = arc_sig.ParamMask;

const ParamRecords = @This();

allocator: Allocator,
/// Each name the last procedure given to `collect` may build a record of.
names: collections.DenseMap(LocalId, Name),
/// The statements that build a counted record, or define a counted name by
/// reading a field or another name.
bindings: std.ArrayList(CFStmtId) = .empty,
/// The records made of parameters, in the order they were settled: each after
/// the ones inside it.
records: std.ArrayList(Record) = .empty,

/// A record built of nothing counted but parameters of its procedure.
pub const Record = struct {
    local: LocalId,
    made_of: ParamMask,
};

const Name = struct {
    /// How many statements give the name a value of its own. A parameter
    /// starts with one.
    definitions: u32 = 0,
    /// The fields of the record its definition builds.
    fields: ?LIR.LocalSpan = null,
    /// The name of the same value it was read from, when that is known.
    stored_as: ?LocalId = null,
    /// The parameters whose units the value is, or zero when it holds anything
    /// else that is counted.
    made_of: ParamMask = 0,
};

pub fn init(allocator: Allocator) ParamRecords {
    return .{ .allocator = allocator, .names = .init(allocator) };
}

/// Release every table.
pub fn deinit(self: *ParamRecords) void {
    self.names.deinit();
    self.bindings.deinit(self.allocator);
    self.records.deinit(self.allocator);
}

/// Find the records the procedure with the statements `stmts` and the
/// parameters `params` builds. `counted` says by local id which locals hold a
/// reference count.
pub fn collect(self: *ParamRecords, store: *const LirStore, stmts: []const CFStmtId, params: LIR.LocalSpan, counted: []const bool) Allocator.Error!void {
    self.names.clearRetainingCapacity();
    self.bindings.clearRetainingCapacity();
    self.records.clearRetainingCapacity();
    var builds_record = false;
    for (stmts) |stmt_id| switch (store.getCFStmtImmediate(stmt_id).*) {
        .assign_struct => |build| if (!build.borrowed and isCounted(counted, build.target)) {
            builds_record = true;
            try self.bindings.append(self.allocator, stmt_id);
            const name = try self.nameOf(build.target);
            name.fields = build.fields;
        },
        .assign_ref => |read| switch (read.op.kind) {
            .local, .field => if (isCounted(counted, read.target)) {
                try self.bindings.append(self.allocator, stmt_id);
                _ = try self.nameOf(read.target);
            },
            .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => {},
        },
        .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_tag, .set_local, .store_struct, .store_tag, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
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
        name.made_of = arc_sig.paramBit(position) orelse 0;
    }
    for (stmts) |stmt_id| body_clone.forEachStmtDef(store, store.getCFStmtImmediate(stmt_id).*, self, countDefinition);
    // Reading a field back into the name it was stored under gives that name
    // no new value, as long as the record itself has only one.
    for (self.bindings.items) |stmt_id| {
        if (self.putsBack(store, stmt_id)) |target| self.names.getPtr(target).?.definitions -= 1;
    }
    var settled = false;
    while (!settled) {
        settled = true;
        for (self.bindings.items) |stmt_id| {
            const target = self.putsBack(store, stmt_id) orelse continue;
            const record = self.names.getPtr(store.getCFStmtImmediate(stmt_id).assign_ref.op.source).?;
            if (record.definitions == 1) continue;
            // The record may be another one by then, and so may the field.
            const name = self.names.getPtr(target).?;
            if (name.definitions > 1) continue;
            name.definitions += 1;
            settled = false;
        }
    }

    // Each pass settles what is built of, or read out of, settled names.
    settled = false;
    while (!settled) {
        settled = true;
        for (self.bindings.items) |stmt_id| {
            const target = body_clone.writtenLocal(store.getCFStmtImmediate(stmt_id).*).?;
            const name = self.names.getPtr(target).?;
            if (name.definitions != 1 or name.made_of != 0) continue;
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .assign_struct) {
                name.made_of = self.madeOfFields(store, stmt.assign_struct.fields, counted);
                if (name.made_of != 0) try self.records.append(self.allocator, .{ .local = target, .made_of = name.made_of });
            } else if (name.fields == null) if (self.valueRead(store, stmt.assign_ref.op)) |value| {
                name.stored_as = value;
                name.made_of = self.names.get(value).?.made_of;
            };
            if (name.made_of != 0) settled = false;
        }
    }
}

/// The parameters whose units the record `local` is made of, or zero when it
/// is no such record.
pub fn madeOf(self: *const ParamRecords, local: LocalId) ParamMask {
    const name = self.names.get(local) orelse return 0;
    return if (name.fields != null and name.definitions == 1) name.made_of else 0;
}

/// The parameters whose units the value of `local` is, as a parameter, a record
/// made of them, or what was read out of one. Zero when it is none of these.
pub fn paramsIn(self: *const ParamRecords, local: LocalId) ParamMask {
    const name = self.names.get(local) orelse return 0;
    return if (name.definitions == 1) name.made_of else 0;
}

/// Whether `stmt` reads a field of a record back into the name it was stored
/// under, which then holds the value it held before.
pub fn restores(self: *const ParamRecords, store: *const LirStore, stmt: CFStmtId) bool {
    const target = self.putsBack(store, stmt) orelse return false;
    return self.keepsValue(target) and self.names.get(store.getCFStmtImmediate(stmt).assign_ref.op.source).?.definitions == 1;
}

/// Whether nothing gives the parameter or record `local` a second value. Known
/// only in a procedure that builds a record.
pub fn keepsValue(self: *const ParamRecords, local: LocalId) bool {
    const name = self.names.get(local) orelse return true;
    return name.definitions == 1;
}

/// The name `stmt` reads a field back into, when some statement stored that
/// name in that field.
fn putsBack(self: *const ParamRecords, store: *const LirStore, stmt: CFStmtId) ?LocalId {
    if (store.getCFStmtImmediate(stmt).* != .assign_ref) return null;
    const read = store.getCFStmtImmediate(stmt).assign_ref;
    if (read.op.kind != .field) return null;
    const record = self.names.get(read.op.source) orelse return null;
    const fields = store.getLocalSpan(record.fields orelse return null);
    return if (GuardedList.at(fields, read.op.index) == read.target) read.target else null;
}

/// The parameter or record `op` reads whole, by its first name.
fn valueRead(self: *const ParamRecords, store: *const LirStore, op: LIR.RefOp) ?LocalId {
    const source = self.valueNamed(op.source) orelse return null;
    if (op.kind == .local) return source;
    const fields = self.names.get(source).?.fields orelse return null;
    return self.valueNamed(GuardedList.at(store.getLocalSpan(fields), op.index));
}

fn valueNamed(self: *const ParamRecords, local: LocalId) ?LocalId {
    const name = self.names.get(local) orelse return null;
    if (name.definitions != 1 or name.made_of == 0) return null;
    return name.stored_as orelse local;
}

fn madeOfFields(self: *const ParamRecords, store: *const LirStore, span: LIR.LocalSpan, counted: []const bool) ParamMask {
    const fields = store.getLocalSpan(span);
    var made_of: ParamMask = 0;
    for (0..GuardedList.borrowLen(fields)) |index| {
        const field = GuardedList.at(fields, index);
        if (!isCounted(counted, field)) continue;
        const value = self.valueNamed(field) orelse return 0;
        const inner = self.names.get(value).?.made_of;
        if (made_of & inner != 0) return 0;
        made_of |= inner;
    }
    return made_of;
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
