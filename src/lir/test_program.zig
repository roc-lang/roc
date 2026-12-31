//! A small LIR program for the unit tests of the passes that change it.
//!
//! Statements are built last to first, since each names the one after it. A
//! procedure owns every local and every statement added since the procedure
//! before it.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

const TestProgram = @This();

/// What an assertion about a program reports.
pub const Error = Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual };

store: LirStore,
layouts: layout_mod.Store,
/// A list of numbers.
list: layout_mod.Idx,
/// Where the rows of the procedure being built start.
mark: LirStore.BodyMark,
first_local: usize = 0,
joins: std.ArrayList(LIR.JoinPoint) = .empty,

/// An empty program.
pub fn init() Allocator.Error!TestProgram {
    const gpa = std.testing.allocator;
    var layouts = try layout_mod.Store.init(gpa, .u64);
    errdefer layouts.deinit();
    const list = try layouts.insertList(.i64);
    const store = LirStore.init(gpa);
    return .{ .store = store, .layouts = layouts, .list = list, .mark = store.bodyMark() };
}

/// Free the program.
pub fn deinit(self: *TestProgram) void {
    self.joins.deinit(std.testing.allocator);
    self.store.deinit();
    self.layouts.deinit();
}

/// The layout of a record of these fields.
pub fn record(self: *TestProgram, fields: []const layout_mod.Idx) Allocator.Error!layout_mod.Idx {
    var described: [8]layout_mod.StructField = undefined;
    for (fields, 0..) |layout_idx, index| described[index] = .{ .index = @intCast(index), .layout = layout_idx };
    return self.layouts.putStructFields(described[0..fields.len]);
}

/// The layout of a result: tag 0 holds nothing, and tag 1 holds `payload`.
pub fn result(self: *TestProgram, held: layout_mod.Idx) Allocator.Error!layout_mod.Idx {
    return self.layouts.putTagUnion(&.{ try self.layouts.ensureZstLayout(), held });
}

/// A new local of the procedure being built.
pub fn local(self: *TestProgram, layout_idx: layout_mod.Idx) Allocator.Error!LocalId {
    return self.store.addLocal(.{ .layout_idx = layout_idx });
}

/// Any statement.
pub fn add(self: *TestProgram, stmt: LIR.CFStmt) Allocator.Error!CFStmtId {
    return self.store.addCFStmt(stmt, .test_fixture);
}

/// Return `value`.
pub fn ret(self: *TestProgram, value: LocalId) Allocator.Error!CFStmtId {
    return self.add(.{ .ret = .{ .value = value } });
}

/// Another name for `source`.
pub fn alias(self: *TestProgram, target: LocalId, source: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_ref = .{ .target = target, .op = .local(source), .next = next } });
}

/// Read field `index` of `source`.
pub fn field(self: *TestProgram, target: LocalId, source: LocalId, index: u32, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_ref = .{ .target = target, .op = .field(source, index), .next = next } });
}

/// Read what tag 1 of `source` holds.
pub fn payload(self: *TestProgram, target: LocalId, source: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_ref = .{
        .target = target,
        .op = .{ .kind = .tag_payload, .source = source, .index = 0, .variant_index = 1, .tag_discriminant = 1 },
        .next = next,
    } });
}

/// Read everything tag 1 of `source` holds as one record.
pub fn wholePayload(self: *TestProgram, target: LocalId, source: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_ref = .{
        .target = target,
        .op = .{ .kind = .tag_payload_struct, .source = source, .index = 0, .variant_index = 1, .tag_discriminant = 1 },
        .next = next,
    } });
}

/// Build a record.
pub fn build(self: *TestProgram, target: LocalId, fields: []const LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_struct = .{ .target = target, .fields = try self.store.addLocalSpan(fields), .next = next } });
}

/// Build tag 1 of `held`, or tag 0 of nothing.
pub fn tag(self: *TestProgram, target: LocalId, held: ?LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    const variant: u16 = @intFromBool(held != null);
    return self.add(.{ .assign_tag = .{ .target = target, .variant_index = variant, .discriminant = variant, .payload = held, .next = next } });
}

/// Call a procedure of the program.
pub fn call(self: *TestProgram, target: LocalId, callee: LIR.LirProcSpecId, args: []const LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_call = .{ .target = target, .proc = callee, .args = try self.store.addLocalSpan(args), .next = next } });
}

/// Run a primitive operation.
pub fn lowLevel(self: *TestProgram, target: LocalId, op: LIR.LowLevel, args: []const LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .assign_low_level = .{
        .target = target,
        .op = op,
        .rc_effect = try self.store.addRcEffect(op.rcEffect()),
        .args = try self.store.addLocalSpan(args),
        .next = next,
    } });
}

/// Go on at `one` where `cond` is 1, and at `other` where it is not.
pub fn branch(self: *TestProgram, cond: LocalId, one: CFStmtId, other: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = one }}),
        .default_branch = other,
    } });
}

/// Go on at `held` where `union_local` is tag 1, and at `other` where it is
/// not.
pub fn match(self: *TestProgram, union_local: LocalId, held: CFStmtId, other: CFStmtId) Allocator.Error!CFStmtId {
    const discriminant = try self.local(.u32);
    return self.add(.{ .assign_ref = .{
        .target = discriminant,
        .op = .discriminant(union_local),
        .next = try self.branch(discriminant, held, other),
    } });
}

/// Run `remainder`, whose jumps to `id` give `params` their values and go on at
/// `body`.
pub fn join(self: *TestProgram, id: u32, params: []const LocalId, body: CFStmtId, remainder: CFStmtId) Allocator.Error!CFStmtId {
    const span = try self.store.addLocalSpan(params);
    try self.joins.append(std.testing.allocator, .{ .id = @fromBackingInt(id), .params = span, .body = body });
    return self.add(.{ .join = .{ .id = @fromBackingInt(id), .params = span, .body = body, .remainder = remainder } });
}

/// Give a join parameter its value.
pub fn set(self: *TestProgram, target: LocalId, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    return self.add(.{ .set_local = .{ .target = target, .value = value, .mode = .initialize_join_param, .next = next } });
}

/// Enter a join.
pub fn jump(self: *TestProgram, id: u32) Allocator.Error!CFStmtId {
    return self.add(.{ .jump = .{ .target = @fromBackingInt(id) } });
}

/// A procedure whose body `define` gives it, for one that calls itself.
pub fn declare(self: *TestProgram, args: []const LocalId, ret_layout: layout_mod.Idx) Allocator.Error!LIR.LirProcSpecId {
    return self.store.addProcSpec(.{
        .name = self.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(@intCast(self.store.procSpecCount())),
        .args = try self.store.addLocalSpan(args),
        .body = .none,
        .ret_layout = ret_layout,
    }, .none);
}

/// Whether the frame of `proc_id` holds `wanted`.
pub fn isInFrame(self: *const TestProgram, proc_id: LIR.LirProcSpecId, wanted: LocalId) bool {
    const frame = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).frame_locals);
    for (0..frame.len) |index| if (GuardedList.at(frame, index) == wanted) return true;
    return false;
}

/// Give a declared procedure its body.
pub fn define(self: *TestProgram, declared: LIR.LirProcSpecId, body: CFStmtId) Allocator.Error!void {
    const gpa = std.testing.allocator;
    const locals = try gpa.alloc(LocalId, self.store.localCount() - self.first_local);
    defer gpa.free(locals);
    for (locals, self.first_local..) |*slot, index| slot.* = @fromBackingInt(@intCast(index));
    const frame_locals = try self.store.addLocalSpan(locals);
    self.store.getProcSpecPtr(declared).frame_locals = frame_locals;
    self.store.setProcSpecBodyAndJoinPoints(declared, body, try self.store.addJoinPointSpan(self.joins.items));
    try self.store.recordBodyChunk(declared, self.mark);
    self.joins.clearRetainingCapacity();
    self.first_local = self.store.localCount();
    self.mark = self.store.bodyMark();
}

/// A procedure made of everything added since the last one.
pub fn proc(self: *TestProgram, args: []const LocalId, body: CFStmtId, ret_layout: layout_mod.Idx) Allocator.Error!LIR.LirProcSpecId {
    const declared = try self.declare(args, ret_layout);
    try self.define(declared, body);
    return declared;
}

/// A procedure of a value and a number, and its result.
pub const Fallible = struct { proc: LIR.LirProcSpecId, result: layout_mod.Idx };

/// `|value, fails| if fails == 1 Err else Ok(...)`, which leaves the value
/// whole where it fails and otherwise returns its list, or the first field of
/// a record of two lists, reversed.
pub fn fallible(self: *TestProgram, param_layout: layout_mod.Idx) Allocator.Error!Fallible {
    const outcome = try self.result(self.list);
    const value = try self.local(param_layout);
    const fails = try self.local(.u64);
    const items = if (param_layout == self.list) value else try self.local(self.list);
    const reversed = try self.local(self.list);
    const failed = try self.local(outcome);
    const done = try self.local(outcome);
    var change = try self.lowLevel(reversed, .list_reverse, &.{items}, try self.tag(done, reversed, try self.ret(done)));
    if (items != value) change = try self.field(items, value, 0, change);
    const body = try self.branch(fails, try self.tag(failed, null, try self.ret(failed)), change);
    return .{ .result = outcome, .proc = try self.proc(&.{ value, fails }, body, outcome) };
}

/// The statement that begins `proc_id`.
pub fn bodyOf(self: *const TestProgram, proc_id: LIR.LirProcSpecId) CFStmtId {
    return self.store.getProcSpecImmediate(proc_id).body.get().?;
}

/// The statement defining `target` on the straight line that begins `proc_id`.
pub fn definitionOf(self: *const TestProgram, proc_id: LIR.LirProcSpecId, target: LocalId) error{TestUnexpectedResult}!LIR.CFStmt {
    return self.definitionFrom(self.bodyOf(proc_id), target);
}

/// The statement defining `target` on the straight line that begins at `start`.
pub fn definitionFrom(self: *const TestProgram, start: CFStmtId, target: LocalId) error{TestUnexpectedResult}!LIR.CFStmt {
    var cursor = start;
    while (true) {
        const stmt = self.store.getCFStmt(cursor);
        if (BodyClone.definedTarget(stmt) == target) return stmt;
        cursor = BodyClone.linearNextOrNull(stmt) orelse return error.TestUnexpectedResult;
    }
}

/// What `product` is built with at field `index`.
pub fn storedAt(self: *const TestProgram, proc_id: LIR.LirProcSpecId, product: LocalId, index: usize) error{TestUnexpectedResult}!LocalId {
    const stmt = try self.definitionOf(proc_id, product);
    return GuardedList.at(self.store.getLocalSpan(stmt.assign_struct.fields), index);
}

/// Expect `value` to be a list built of nothing.
pub fn expectEmptyList(self: *const TestProgram, proc_id: LIR.LirProcSpecId, value: LocalId) error{TestUnexpectedResult}!void {
    const stmt = try self.definitionOf(proc_id, value);
    try std.testing.expect(stmt == .assign_list and stmt.assign_list.elems.isEmpty());
}

/// How many statements of one kind `proc_id` runs from its body.
pub fn count(self: *const TestProgram, proc_id: LIR.LirProcSpecId, kind: std.meta.Tag(LIR.CFStmt)) Allocator.Error!usize {
    return self.countFrom(self.bodyOf(proc_id), kind);
}

/// How many statements of one kind lie at or after `start`.
pub fn countFrom(self: *const TestProgram, start: CFStmtId, kind: std.meta.Tag(LIR.CFStmt)) Allocator.Error!usize {
    var walk = try BodyClone.ReachableStmts.initWithAllocator(&self.store, start, std.testing.allocator);
    defer walk.deinit();
    var found: usize = 0;
    while (try walk.next()) |stmt_id| found += @intFromBool(self.store.getCFStmtImmediate(stmt_id).* == kind);
    return found;
}

/// The first statement of one kind on the straight line that begins at `start`.
pub fn first(self: *const TestProgram, start: CFStmtId, kind: std.meta.Tag(LIR.CFStmt)) error{TestUnexpectedResult}!CFStmtId {
    var cursor = start;
    while (true) {
        const stmt = self.store.getCFStmt(cursor);
        if (stmt == kind) return cursor;
        cursor = BodyClone.linearNextOrNull(stmt) orelse return error.TestUnexpectedResult;
    }
}

/// Where the match at `start` goes on for tag 1, and for the other tag.
pub fn arms(self: *const TestProgram, start: CFStmtId) error{TestUnexpectedResult}![2]CFStmtId {
    const decision = self.store.getCFStmt(try self.first(start, .switch_stmt)).switch_stmt;
    const branches = self.store.getCFSwitchBranches(decision.branches);
    return .{ GuardedList.at(branches, 0).body, decision.default_branch };
}

/// Argument `index` of the call at `stmt`.
pub fn argument(self: *const TestProgram, stmt: CFStmtId, index: usize) LocalId {
    return GuardedList.at(self.store.getLocalSpan(self.store.getCFStmtImmediate(stmt).assign_call.args), index);
}

/// Expect `value` to be read, on the straight line from `start`, out of field
/// `index` of `source`.
pub fn expectField(self: *const TestProgram, start: CFStmtId, value: LocalId, source: LocalId, index: u32) Error!void {
    const stmt = try self.definitionFrom(start, value);
    try std.testing.expect(stmt == .assign_ref);
    try std.testing.expectEqual(LIR.RefOp.field(source, index), stmt.assign_ref.op);
}
