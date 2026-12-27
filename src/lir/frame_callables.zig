//! Function values built in their caller's frame (design.md "Function
//! Values", "Frame Callables").
//!
//! A `.boxy` function value is an erased callable, a heap allocation. A
//! callable that is only called, retained, released, captured by callables
//! that die with it, and passed to callee parameters that never let it
//! outlive their call needs no heap: it can live in the frame of the
//! procedure that builds it. This file decides where that holds, over
//! ARC-complete LIR, where every ownership transfer, deferred erased call and
//! frame-replacing call is explicit.
//!
//! It solves each procedure's `nonescaping_fn_params`: bit `i` is set when
//! parameter `i` is a function value the procedure only calls (never by a
//! deferred call), retains, releases, aliases, and passes to such parameters
//! of its callees. It is a greatest fixpoint over the procedures of one
//! store: every candidate bit starts set and is cleared when any use of the
//! parameter could let it outlive the call. A body-less procedure keeps the
//! mask its defining object published (`bindImportedInterface`); a procedure
//! with no published mask has none. When in doubt a parameter escapes.
//!
//! A function value stored into a capture record does not escape when the
//! record is only the capture of packings whose callables do not escape,
//! and whose procedures never let that capture field escape. The same
//! fixpoint solves, for each erased-callable procedure, which capture fields
//! its body keeps (`ProcUses.fields`). Such a body may call a capture field
//! by a deferred call: the erased-call runtime makes a pending call before
//! the erased call that invoked the body returns, and every call of a
//! callable that does not escape is made now, so that pending call runs
//! within the frame that called the callable.
//!
//! Every packing whose callable passes the same test then becomes a frame
//! packing: the backend builds the callable in storage the procedure
//! reserves. One whose capture record may hold reference-counted data is
//! counted there exactly as on the heap, so every retain, release and
//! transfer ARC placed for it stands, and its last release drops the
//! captures and frees nothing. One whose captures hold none needs no count,
//! and its retains, releases and transfers are dropped. Like
//! `immortal_locals`, this runs after ARC and the certifier and changes no
//! ownership decision; `verifyFrames` re-checks the result in a Debug
//! compiler.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const base = @import("base");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const ProcId = LIR.LirProcSpecId;

/// Parameter positions a mask can name.
pub const mask_positions = 64;

/// A worker and the outcome-restitution variant its object publishes. An
/// importer reaches the variant with the worker's published mask, so the two
/// share one mask.
pub const PublishedPair = struct {
    worker: ProcId,
    variant: ProcId,
};

fn frameInvariant(comptime message: []const u8) noreturn {
    base.invariant("{s}", .{"frame callables invariant violated: " ++ message});
}

fn isErased(store: *const LirStore, layouts: *const layout_mod.Store, local: LocalId) bool {
    return layouts.getLayout(store.localLayout(local)).tag == .erased_callable;
}

/// A read of capture field `index` of an erased-callable procedure's own
/// capture, into the function-valued local `local`.
const FieldRead = struct { index: u32, local: LocalId };

/// A statement reading, or defining, a local.
const LocalStmt = struct {
    local: LocalId,
    stmt: CFStmtId,

    fn lessThan(_: void, a: LocalStmt, b: LocalStmt) bool {
        if (a.local != b.local) return @backingInt(a.local) < @backingInt(b.local);
        return @backingInt(a.stmt) < @backingInt(b.stmt);
    }
};

/// Pairs sorted by local, as parallel columns: the statements of one local
/// are a contiguous run.
const LocalStmts = struct {
    locals: []const LocalId = &.{},
    stmts: []const CFStmtId = &.{},

    /// Sort `pairs` and copy them into `arena`, dropping repeats when
    /// `dedup` says a statement counts once.
    fn build(arena: Allocator, pairs: []LocalStmt, dedup: bool) Allocator.Error!LocalStmts {
        std.mem.sort(LocalStmt, pairs, {}, LocalStmt.lessThan);
        var count: usize = 0;
        for (pairs, 0..) |pair, index| {
            if (dedup and index != 0 and pairs[index - 1].local == pair.local and pairs[index - 1].stmt == pair.stmt) continue;
            count += 1;
        }
        const locals = try arena.alloc(LocalId, count);
        const stmts = try arena.alloc(CFStmtId, count);
        var out: usize = 0;
        for (pairs, 0..) |pair, index| {
            if (dedup and index != 0 and pairs[index - 1].local == pair.local and pairs[index - 1].stmt == pair.stmt) continue;
            locals[out] = pair.local;
            stmts[out] = pair.stmt;
            out += 1;
        }
        return .{ .locals = locals, .stmts = stmts };
    }

    fn of(self: LocalStmts, local: LocalId) []const CFStmtId {
        const key = @backingInt(local);
        var low: usize = 0;
        var high: usize = self.locals.len;
        while (low < high) {
            const mid = (low + high) / 2;
            if (@backingInt(self.locals[mid]) < key) low = mid + 1 else high = mid;
        }
        var end = low;
        while (end < self.locals.len and self.locals[end] == local) end += 1;
        return self.stmts[low..end];
    }
};

/// The statements of one procedure that read each function-valued local,
/// each record it builds from a function value, and its capture.
const ProcUses = struct {
    reads: LocalStmts = .{},
    /// The statements defining each record built from a function value and,
    /// in a procedure with a packing, each function-valued local.
    defs: LocalStmts = .{},
    /// The records built from function values.
    records: []const LocalId = &.{},
    /// The procedure's packing statements.
    packs: []const CFStmtId = &.{},
    /// The function-valued reads of an erased-callable procedure's capture
    /// fields; null when the procedure has no capture or uses it other than
    /// by reading fields, so every field may escape.
    fields: ?[]const FieldRead = null,

    fn defCount(self: *const ProcUses, local: LocalId) usize {
        return self.defs.of(local).len;
    }

    fn of(self: *const ProcUses, local: LocalId) []const CFStmtId {
        return self.reads.of(local);
    }
};

/// Storage the pass reuses for every procedure body it reads.
const Scratch = struct {
    visited: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,
    work: std.ArrayList(CFStmtId) = .empty,
    /// The statements control reaches from the body last walked.
    stmts: std.ArrayList(CFStmtId) = .empty,
    extra: collections.DenseMapUnmanaged(LocalId, void) = .empty,
    containers: std.ArrayList(LocalId) = .empty,
    reads: std.ArrayList(LocalStmt) = .empty,
    defs: std.ArrayList(LocalStmt) = .empty,
    fields: std.ArrayList(FieldRead) = .empty,
    records: std.ArrayList(LocalId) = .empty,
    packs: std.ArrayList(CFStmtId) = .empty,

    fn deinit(self: *Scratch, allocator: Allocator) void {
        self.visited.deinit(allocator);
        self.work.deinit(allocator);
        self.stmts.deinit(allocator);
        self.extra.deinit(allocator);
        self.containers.deinit(allocator);
        self.reads.deinit(allocator);
        self.defs.deinit(allocator);
        self.fields.deinit(allocator);
        self.records.deinit(allocator);
        self.packs.deinit(allocator);
    }

    /// Fill `stmts` with the statements control reaches from `body`, each
    /// once, as `BodyClone.ReachableStmts` visits them.
    fn walk(self: *Scratch, allocator: Allocator, store: *const LirStore, body: CFStmtId) Allocator.Error!void {
        self.visited.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
        self.stmts.clearRetainingCapacity();
        try self.work.append(allocator, body);
        while (self.work.pop()) |stmt_id| {
            if ((try self.visited.getOrPut(allocator, stmt_id)).found_existing) continue;
            try BodyClone.appendSuccessors(store, &self.work, stmt_id, allocator);
            try self.stmts.append(allocator, stmt_id);
        }
    }
};

const UseCollector = struct {
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    allocator: Allocator,
    out: *std.ArrayList(LocalStmt),
    /// The locals other than function values whose uses are collected.
    extra: *const collections.DenseMapUnmanaged(LocalId, void),
    stmt: CFStmtId = undefined,
    failure: ?Allocator.Error = null,

    fn note(self: *UseCollector, local: LocalId) void {
        if (self.failure != null) return;
        if (!self.extra.contains(local) and !isErased(self.store, self.layouts, local)) return;
        self.out.append(self.allocator, .{ .local = local, .stmt = self.stmt }) catch |err| {
            self.failure = err;
        };
    }
};

/// The record a statement builds from operands that include a function
/// value, and those operands in field order.
fn builtRecord(store: *const LirStore, stmt: LIR.CFStmt) ?struct { record: LocalId, fields: LIR.LocalSpan } {
    if (stmt == .assign_struct) return .{ .record = stmt.assign_struct.target, .fields = stmt.assign_struct.fields };
    if (stmt != .dyn) return null;
    const op = store.stmtRow(stmt.dyn.data);
    if (op != .record) return null;
    return .{ .record = stmt.dyn.target orelse frameInvariant("a record with no target"), .fields = op.record.fields };
}

/// The capture container `stmt` reads out of `capture`, an erased-callable
/// procedure's capture argument: a load of the capture record, or a view
/// over it. A frame call passes null, so a take acquires a separate record.
fn captureContainer(store: *const LirStore, stmt: LIR.CFStmt, capture: LocalId) ?LocalId {
    if (stmt == .assign_low_level) {
        const s = stmt.assign_low_level;
        if (s.op != .erased_capture_load_borrowed and s.op != .erased_capture_take) return null;
        const args = store.getLocalSpan(s.args);
        if (GuardedList.borrowLen(args) == 0 or GuardedList.at(args, 0) != capture) return null;
        return s.target;
    }
    if (stmt != .dyn) return null;
    const op = store.stmtRow(stmt.dyn.data);
    if (op != .view or op.view.address != capture) return null;
    return stmt.dyn.target orelse frameInvariant("a view with no target");
}

/// Collects the definitions of the locals in `extra`, and of function
/// values when `erased` is set.
const DefCollector = struct {
    allocator: Allocator,
    extra: *const collections.DenseMapUnmanaged(LocalId, void),
    out: *std.ArrayList(LocalStmt),
    erased: ?struct { store: *const LirStore, layouts: *const layout_mod.Store } = null,
    stmt: CFStmtId = undefined,
    failure: ?Allocator.Error = null,

    fn note(self: *DefCollector, local: LocalId) void {
        if (self.failure != null) return;
        const tracked = self.extra.contains(local) or if (self.erased) |e| isErased(e.store, e.layouts, local) else false;
        if (!tracked) return;
        self.out.append(self.allocator, .{ .local = local, .stmt = self.stmt }) catch |err| {
            self.failure = err;
        };
    }
};

fn isRcStmt(stmt: LIR.CFStmt) bool {
    return stmt == .incref or stmt == .decref or stmt == .free;
}

/// The capture field `stmt` reads out of `container`, if it reads one by
/// its index.
fn fieldRead(store: *const LirStore, stmt: LIR.CFStmt, container: LocalId) ?FieldRead {
    if (stmt == .assign_ref) {
        const r = stmt.assign_ref;
        if (r.op.kind != .field or r.op.source != container) return null;
        return .{ .index = r.op.index, .local = r.target };
    }
    if (stmt != .dyn) return null;
    const op = store.stmtRow(stmt.dyn.data);
    if (op != .field_addr or op.field_addr.base != container or op.field_addr.field_index != .immediate) return null;
    return .{ .index = op.field_addr.field_index.immediate, .local = stmt.dyn.target orelse frameInvariant("a field read with no target") };
}

/// Record every statement of `spec`'s body that reads a function-valued
/// local, a record built from one, or the procedure's capture, and the
/// procedure's reads of its capture fields, into `arena`.
fn collectUses(
    allocator: Allocator,
    arena: Allocator,
    scratch: *Scratch,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    spec: *const LIR.LirProcSpec,
    body: CFStmtId,
) Allocator.Error!ProcUses {
    try scratch.walk(allocator, store, body);
    scratch.extra.clearRetainingCapacity();
    scratch.containers.clearRetainingCapacity();
    scratch.reads.clearRetainingCapacity();
    scratch.defs.clearRetainingCapacity();
    scratch.records.clearRetainingCapacity();
    scratch.packs.clearRetainingCapacity();
    const capture = spec.erased_capture_arg.get();
    if (capture) |local| try scratch.extra.put(allocator, local, {});
    // The records built from function values and the capture's containers,
    // whose uses are collected beside the function values'.
    for (scratch.stmts.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (spec.shapes.erased_pack and Packing.of(store, stmt_id) != null) try scratch.packs.append(allocator, stmt_id);
        if (builtRecord(store, stmt)) |built| {
            const fields = store.getLocalSpan(built.fields);
            for (0..fields.len) |index| {
                if (!isErased(store, layouts, GuardedList.at(fields, index))) continue;
                if (!(try scratch.extra.getOrPut(allocator, built.record)).found_existing) try scratch.records.append(allocator, built.record);
                break;
            }
        }
        if (capture) |local| if (captureContainer(store, stmt, local)) |container| {
            try scratch.extra.put(allocator, container, {});
            try scratch.containers.append(allocator, container);
        };
    }
    var reads: UseCollector = .{ .store = store, .layouts = layouts, .allocator = allocator, .out = &scratch.reads, .extra = &scratch.extra };
    const has_packs = scratch.packs.items.len != 0;
    var defs: DefCollector = .{
        .allocator = allocator,
        .extra = &scratch.extra,
        .out = &scratch.defs,
        .erased = if (has_packs) .{ .store = store, .layouts = layouts } else null,
    };
    const track_defs = has_packs or scratch.records.items.len != 0;
    for (scratch.stmts.items) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        reads.stmt = stmt_id;
        BodyClone.forEachStmtRead(store, stmt, &reads, UseCollector.note);
        if (reads.failure) |err| return err;
        if (!track_defs) continue;
        defs.stmt = stmt_id;
        BodyClone.forEachStmtDef(store, stmt, &defs, DefCollector.note);
        // A store writes its destination in place.
        if (BodyClone.writtenLocal(stmt)) |written| if (BodyClone.definedTarget(stmt) == null) defs.note(written);
        if (defs.failure) |err| return err;
    }
    var uses: ProcUses = .{
        .reads = try LocalStmts.build(arena, scratch.reads.items, true),
        .defs = try LocalStmts.build(arena, scratch.defs.items, false),
        .records = try arena.dupe(LocalId, scratch.records.items),
        .packs = try arena.dupe(CFStmtId, scratch.packs.items),
    };

    const capture_local = capture orelse return uses;
    // The capture is only read into containers, and the containers only
    // have fields read out of them; otherwise any field may escape.
    for (uses.of(capture_local)) |stmt_id| {
        if (captureContainer(store, store.getCFStmt(stmt_id), capture_local) == null) return uses;
    }
    scratch.fields.clearRetainingCapacity();
    for (scratch.containers.items) |container| {
        // A dynamic record's load reads its descriptor, which holds no
        // field's value.
        if (store.localLayout(container) == .opaque_ptr and store.localDyn(container) == null) continue;
        for (uses.of(container)) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (isRcStmt(stmt)) continue;
            const field = fieldRead(store, stmt, container) orelse return uses;
            if (isErased(store, layouts, field.local)) try scratch.fields.append(allocator, field);
        }
    }
    uses.fields = try arena.dupe(FieldRead, scratch.fields.items);
    return uses;
}

/// How one statement uses a function value.
pub const Use = union(enum) {
    /// A retain or release, which does nothing to a frame callable.
    rc,
    /// An alias (`assign_ref` of the local or a transparent nominal, or a
    /// `set_local`) whose target holds the same callable.
    alias: LocalId,
    /// A call of the value. `deferred` calls are made after the procedure
    /// returns; `transfers` calls hand the callable to the callee through
    /// the erased ABI's reuse channel.
    call: struct { deferred: bool, transfers: bool },
    /// The value passed to a direct call, at every position `positions`
    /// names (positions at or past `mask_positions` escape).
    direct_arg: struct { callee: ProcId, positions: u64, replaces_frame: bool },
    /// The value stored as field `field` of the record `record`.
    captured: struct { record: LocalId, field: u32 },
    /// Anything that can let the value outlive the call: a return, a store
    /// into an aggregate other than as one field of a record, an argument
    /// to an erased call, a repack, a low-level operation, or a conditional
    /// release.
    escape,
};

/// Classify `stmt_id`'s use of `local`, which it reads.
pub fn classifyUse(store: *const LirStore, stmt_id: CFStmtId, local: LocalId) Use {
    const stmt = store.getCFStmt(stmt_id);
    return switch (stmt) {
        .incref => .rc,
        .decref => .rc,
        .free => .rc,
        .assign_ref => |s| switch (s.op.kind) {
            .local, .nominal => .{ .alias = s.target },
            .discriminant, .field, .tag_payload, .tag_payload_struct, .list_reinterpret => .escape,
        },
        .set_local => |s| if (s.value == local) .{ .alias = s.target } else .escape,
        .assign_call => |s| blk: {
            const args = store.getLocalSpan(s.args);
            var positions: u64 = 0;
            for (0..args.len) |position| {
                if (GuardedList.at(args, position) != local) continue;
                if (position >= mask_positions) break :blk .escape;
                positions |= @as(u64, 1) << @intCast(position);
            }
            if (positions == 0) frameInvariant("a direct call classified for a local it does not pass");
            break :blk .{ .direct_arg = .{
                .callee = s.proc,
                .positions = positions,
                .replaces_frame = store.stmtRowOrDefault(s.extra).frame_call != .ordinary,
            } };
        },
        .assign_call_erased => |s| blk: {
            const call = store.stmtRow(s.data);
            const args = store.getLocalSpan(call.args);
            for (0..args.len) |position| {
                if (GuardedList.at(args, position) == local) break :blk .escape;
            }
            break :blk .{ .call = .{ .deferred = call.deferred, .transfers = call.reuse_closure } };
        },
        .assign_struct => |s| capturedUse(store, s.target, s.fields, local),
        .dyn => |s| switch (store.stmtRow(s.data)) {
            .call_erased => |call| if (call.args != null and call.args.? == local)
                .escape
            else
                .{ .call = .{ .deferred = call.deferred, .transfers = call.reuse_closure } },
            .record => |r| if (r.desc == local)
                .escape
            else
                capturedUse(store, s.target orelse frameInvariant("a record with no target"), r.fields, local),
            .frame_alloc,
            .erased_slot,
            .table_entry,
            .copy,
            .field_addr,
            .list_item_addr,
            .box_payload_addr,
            .tag_discriminant,
            .tag_payload_addr,
            .record_update,
            .tag,
            .list,
            .box,
            .slot_alloc,
            .slot_store,
            .eq,
            .hash,
            .inspect,
            .closure,
            .view,
            .adapt,
            => .escape,
        },
        .init_uninitialized,
        .assign_literal,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_tag,
        .store_struct,
        .store_tag,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .decref_if_initialized,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        .crash,
        => .escape,
    };
}

/// A store of `local` into the record `record` built from `fields`: one
/// field, or an escape when it is several.
fn capturedUse(store: *const LirStore, record: LocalId, fields: LIR.LocalSpan, local: LocalId) Use {
    const operands = store.getLocalSpan(fields);
    var found: ?u32 = null;
    for (0..operands.len) |index| {
        if (GuardedList.at(operands, index) != local) continue;
        if (found != null) return .escape;
        found = @intCast(index);
    }
    return .{ .captured = .{ .record = record, .field = found orelse frameInvariant("a record classified for a local it does not hold") } };
}

/// The procedure a packing statement builds a callable of.
fn packingProc(store: *const LirStore, stmt_id: CFStmtId) ProcId {
    const stmt = store.getCFStmt(stmt_id);
    if (stmt == .assign_packed_erased_fn) return store.stmtRow(stmt.assign_packed_erased_fn.data).proc;
    if (stmt != .dyn) frameInvariant("a packing that is not a packing statement");
    return store.stmtRow(stmt.dyn.data).closure.proc;
}

/// The mask a call reads for `callee`: the solved mask of a procedure with a
/// body, or the one its defining object published.
fn calleeMask(store: *const LirStore, masks: []const u64, callee: ProcId) u64 {
    const spec = store.getProcSpecImmediate(callee);
    if (spec.body != .none) return masks[@backingInt(callee)];
    return spec.nonescaping_fn_params;
}

const ParamSolver = struct {
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    masks: []u64,
    /// Per erased-callable procedure, the capture fields its body keeps
    /// (bit `i` for field `i`).
    field_masks: []u64,
    members: collections.DenseMapUnmanaged(LocalId, void) = .empty,
    work: std.ArrayList(LocalId) = .empty,
    /// The locals `frameSite` follows, in discovery order.
    group: std.ArrayList(GroupMember) = .empty,
    /// `reachesItself`'s visited statements and worklist.
    visited: collections.DenseMapUnmanaged(CFStmtId, void) = .empty,
    walk: std.ArrayList(CFStmtId) = .empty,
    /// Exact structural work for regression tests, independent of wall time:
    /// every use statement `escapes` examines.
    use_visits: usize = 0,

    fn fieldMask(self: *const ParamSolver, proc: ProcId) u64 {
        // A procedure another object defines publishes no capture fields.
        if (self.store.getProcSpecImmediate(proc).body == .none) return 0;
        return self.field_masks[@backingInt(proc)];
    }

    /// The packings of the record `record`, when every use of it is a
    /// retain, a release or the capture of a packing, and one statement
    /// defines it; null otherwise.
    fn recordPackings(self: *const ParamSolver, uses: *const ProcUses, record: LocalId) ?[]const CFStmtId {
        if (uses.defCount(record) != 1) return null;
        const record_uses = uses.of(record);
        for (record_uses) |stmt_id| {
            if (isRcStmt(self.store.getCFStmt(stmt_id))) continue;
            const packing = Packing.of(self.store, stmt_id) orelse return null;
            if (packing.capture != record) return null;
        }
        return record_uses;
    }

    fn deinit(self: *ParamSolver) void {
        self.members.deinit(self.allocator);
        self.work.deinit(self.allocator);
        self.group.deinit(self.allocator);
        self.visited.deinit(self.allocator);
        self.walk.deinit(self.allocator);
    }

    /// Whether the value `param` holds on entry can outlive the call under
    /// the current masks. `deferred_ok` says a deferred call of it is made
    /// before the procedure's own invocation completes: for a capture field
    /// of a procedure the erased-call runtime invokes, which makes a pending
    /// call its body leaves before that invocation returns, while the
    /// field's value is still the one the invoking frame keeps alive.
    fn escapes(self: *ParamSolver, uses: *const ProcUses, param: LocalId, deferred_ok: bool) Allocator.Error!bool {
        self.members.clearRetainingCapacity();
        self.work.clearRetainingCapacity();
        try self.members.put(self.allocator, param, {});
        try self.work.append(self.allocator, param);
        while (self.work.pop()) |member| {
            for (uses.of(member)) |stmt_id| {
                self.use_visits += 1;
                switch (classifyUse(self.store, stmt_id, member)) {
                    .rc => {},
                    .alias => |target| {
                        // Whatever else the target holds, the value only
                        // escapes through what the target's uses do.
                        if (!(try self.members.getOrPut(self.allocator, target)).found_existing) {
                            try self.work.append(self.allocator, target);
                        }
                    },
                    .call => |call| if (call.deferred and !deferred_ok) return true,
                    .direct_arg => |arg| {
                        if ((calleeMask(self.store, self.masks, arg.callee) & arg.positions) != arg.positions) return true;
                    },
                    .captured => |cap| {
                        // The value stays inside each callable packed from
                        // the record, which must not escape, and whose body
                        // must keep the field.
                        if (cap.field >= mask_positions) return true;
                        const record_uses = self.recordPackings(uses, cap.record) orelse return true;
                        for (record_uses) |use| {
                            const packing = Packing.of(self.store, use) orelse continue;
                            if ((self.fieldMask(packingProc(self.store, use)) >> @intCast(cap.field)) & 1 == 0) return true;
                            if (!(try self.members.getOrPut(self.allocator, packing.target)).found_existing) {
                                try self.work.append(self.allocator, packing.target);
                            }
                        }
                    },
                    .escape => return true,
                }
            }
        }
        return false;
    }

    /// A local `frameSite` follows: one that may hold the packing's callable,
    /// or, when `callable` is false, a callable that captured it.
    const GroupMember = struct { local: LocalId, callable: bool };

    fn follow(self: *ParamSolver, local: LocalId, callable: bool) Allocator.Error!void {
        if ((try self.members.getOrPut(self.allocator, local)).found_existing) return;
        try self.group.append(self.allocator, .{ .local = local, .callable = callable });
    }

    /// How the callable `pack` builds is placed in `spec`'s frame, or null
    /// when some use could let it outlive the frame, or outlive the next
    /// time `pack` runs, which builds in the same storage.
    fn frameSite(self: *ParamSolver, arena: Allocator, spec: *const LIR.LirProcSpec, uses: *const ProcUses, pack: CFStmtId) Allocator.Error!?FrameSite {
        const store = self.store;
        const packing = Packing.of(store, pack) orelse frameInvariant("a frame candidate that is not a packing");
        // A dynamic record's frame storage is sized by its descriptor when
        // the frame region is placed, so the record must be a frame local,
        // whose descriptor is known by then.
        if (packing.dynamic) {
            const capture = packing.capture orelse frameInvariant("a dynamic closure with no capture record");
            const dyn = store.localDyn(capture) orelse frameInvariant("a closure whose capture record is not dynamic");
            if (dyn.storage != .frame) return null;
        }
        self.members.clearRetainingCapacity();
        self.group.clearRetainingCapacity();
        try self.follow(packing.target, true);
        // When every followed local has one definition, the packing or a copy
        // of such a local, each definition dominates its reads, so running
        // the packing again redefines a local before any read of it: nothing
        // reads the previous callable. A variable carries no such guarantee.
        var single_defs = true;
        var next: usize = 0;
        while (next < self.group.items.len) : (next += 1) {
            const member = self.group.items[next];
            if (uses.defCount(member.local) != 1) single_defs = false;
            for (uses.of(member.local)) |stmt_id| {
                switch (classifyUse(store, stmt_id, member.local)) {
                    .rc => {},
                    .alias => |target| {
                        if (store.getCFStmtImmediate(stmt_id).* != .assign_ref) single_defs = false;
                        try self.follow(target, member.callable);
                    },
                    .call => |call| if (call.deferred) return null,
                    .direct_arg => |arg| {
                        if (arg.replaces_frame) return null;
                        if ((calleeMask(store, self.masks, arg.callee) & arg.positions) != arg.positions) return null;
                    },
                    .captured => |cap| {
                        if (cap.field >= mask_positions) return null;
                        const record_uses = self.recordPackings(uses, cap.record) orelse return null;
                        for (record_uses) |use| {
                            const captor = Packing.of(store, use) orelse continue;
                            if ((self.fieldMask(packingProc(store, use)) >> @intCast(cap.field)) & 1 == 0) return null;
                            try self.follow(captor.target, false);
                        }
                    },
                    .escape => return null,
                }
            }
        }
        if (!single_defs and try self.reachesItself(spec, pack)) return null;

        const counted = packing.dynamic or if (packing.capture) |capture|
            self.layouts.layoutContainsRefcounted(self.layouts.getLayout(store.localLayout(capture)))
        else
            false;
        // An uncounted callable's retains, releases and transfers do
        // nothing, so they are dropped, unless a variable that may hold
        // another callable takes part in them.
        var group = std.ArrayList(LocalId).empty;
        if (!counted and single_defs) {
            for (self.group.items) |member| if (member.callable) try group.append(arena, member.local);
        }
        return .{ .pack = pack, .counted = counted, .uncounted_locals = group.items };
    }

    /// Whether control can reach `pack` again after it runs.
    fn reachesItself(self: *ParamSolver, spec: *const LIR.LirProcSpec, pack: CFStmtId) Allocator.Error!bool {
        const joins = self.store.getJoinPointSpan(spec.join_points);
        self.visited.clearRetainingCapacity();
        self.walk.clearRetainingCapacity();
        try self.walk.append(self.allocator, pack);
        while (self.walk.pop()) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            const first = self.walk.items.len;
            if (stmt == .jump) {
                for (0..joins.len) |index| {
                    const join = GuardedList.at(joins, index);
                    if (join.id != stmt.jump.target) continue;
                    try self.walk.append(self.allocator, join.body);
                    break;
                } else frameInvariant("a jump to a join its procedure does not define");
            } else {
                var collector: SuccessorCollector = .{ .allocator = self.allocator, .out = &self.walk };
                try BodyClone.forEachFlowSuccessor(self.store, stmt, &collector, SuccessorCollector.visit);
            }
            var kept = first;
            for (self.walk.items[first..]) |successor| {
                if (successor == pack) return true;
                if ((try self.visited.getOrPut(self.allocator, successor)).found_existing) continue;
                self.walk.items[kept] = successor;
                kept += 1;
            }
            self.walk.shrinkRetainingCapacity(kept);
        }
        return false;
    }
};

/// For the fixpoint's worklist: which candidates read each procedure's
/// masks, which procedures publish one mask together, and the queue of
/// candidates to examine again.
const Dependents = struct {
    /// Per procedure, the candidate slots whose uses read its masks (a
    /// direct call of it, or a packing of it), in `readers[reader_start[p]..
    /// reader_start[p + 1]]`.
    reader_start: []u32,
    readers: []u32,
    /// Per procedure, the procedures it shares a published mask with.
    partner_start: []u32,
    partners: []u32,
    queued: []bool,
    queue: std.ArrayList(u32) = .empty,
    head: usize = 0,
    pending: std.ArrayList(u32) = .empty,

    const Pair = struct { key: u32, value: u32 };

    fn build(
        allocator: Allocator,
        store: *const LirStore,
        proc_count: usize,
        candidates: []const u32,
        proc_uses: []const ProcUses,
        published: []const PublishedPair,
    ) Allocator.Error!Dependents {
        var edges = std.ArrayList(Pair).empty;
        defer edges.deinit(allocator);
        for (proc_uses, 0..) |*uses, slot| {
            for (uses.reads.stmts) |stmt_id| {
                const stmt = store.getCFStmt(stmt_id);
                const read: ProcId = if (stmt == .assign_call)
                    stmt.assign_call.proc
                else if (Packing.of(store, stmt_id) != null)
                    packingProc(store, stmt_id)
                else
                    continue;
                try edges.append(allocator, .{ .key = @backingInt(read), .value = @intCast(slot) });
            }
        }
        var pairs = std.ArrayList(Pair).empty;
        defer pairs.deinit(allocator);
        for (published) |pair| {
            try pairs.append(allocator, .{ .key = @backingInt(pair.worker), .value = @backingInt(pair.variant) });
            try pairs.append(allocator, .{ .key = @backingInt(pair.variant), .value = @backingInt(pair.worker) });
        }
        var self: Dependents = .{
            .reader_start = undefined,
            .readers = undefined,
            .partner_start = undefined,
            .partners = undefined,
            .queued = try allocator.alloc(bool, candidates.len),
        };
        errdefer allocator.free(self.queued);
        @memset(self.queued, false);
        self.reader_start, self.readers = try group(allocator, proc_count, edges.items);
        errdefer allocator.free(self.reader_start);
        errdefer allocator.free(self.readers);
        self.partner_start, self.partners = try group(allocator, proc_count, pairs.items);
        return self;
    }

    /// `items` grouped by key, each group sorted and without repeats.
    fn group(allocator: Allocator, key_count: usize, items: []Pair) Allocator.Error!struct { []u32, []u32 } {
        std.mem.sort(Pair, items, {}, struct {
            fn lessThan(_: void, a: Pair, b: Pair) bool {
                if (a.key != b.key) return a.key < b.key;
                return a.value < b.value;
            }
        }.lessThan);
        var count: usize = 0;
        for (items, 0..) |item, index| {
            if (index != 0 and std.meta.eql(items[index - 1], item)) continue;
            items[count] = item;
            count += 1;
        }
        const start = try allocator.alloc(u32, key_count + 1);
        errdefer allocator.free(start);
        const values = try allocator.alloc(u32, count);
        var cursor: usize = 0;
        for (0..key_count + 1) |key| {
            start[key] = @intCast(cursor);
            while (cursor < count and items[cursor].key == key) cursor += 1;
        }
        for (items[0..count], values) |item, *value| value.* = item.value;
        return .{ start, values };
    }

    fn deinit(self: *Dependents, allocator: Allocator) void {
        allocator.free(self.reader_start);
        allocator.free(self.readers);
        allocator.free(self.partner_start);
        allocator.free(self.partners);
        allocator.free(self.queued);
        self.queue.deinit(allocator);
        self.pending.deinit(allocator);
    }

    /// Queue every candidate, in order, for a fresh fixpoint.
    fn queueAll(self: *Dependents, allocator: Allocator) Allocator.Error!void {
        self.queue.clearRetainingCapacity();
        self.head = 0;
        for (0..self.queued.len) |slot| try self.queue.append(allocator, @intCast(slot));
        @memset(self.queued, true);
    }

    fn next(self: *Dependents) ?u32 {
        if (self.head == self.queue.items.len) return null;
        const slot = self.queue.items[self.head];
        self.head += 1;
        self.queued[slot] = false;
        return slot;
    }

    fn queueReaders(self: *Dependents, allocator: Allocator, proc: u32) Allocator.Error!void {
        for (self.readers[self.reader_start[proc]..self.reader_start[proc + 1]]) |slot| {
            if (self.queued[slot]) continue;
            self.queued[slot] = true;
            try self.queue.append(allocator, slot);
        }
    }

    /// `masks[proc]` lost bits: clear them for every procedure sharing a
    /// published mask with it, and queue the readers of each.
    fn changed(self: *Dependents, allocator: Allocator, masks: []u64, proc: u32) Allocator.Error!void {
        self.pending.clearRetainingCapacity();
        try self.pending.append(allocator, proc);
        while (self.pending.pop()) |member| {
            try self.queueReaders(allocator, member);
            for (self.partners[self.partner_start[member]..self.partner_start[member + 1]]) |partner| {
                const shared = masks[partner] & masks[member];
                if (masks[partner] == shared) continue;
                masks[partner] = shared;
                try self.pending.append(allocator, partner);
            }
        }
    }
};

/// The candidate positions of a procedure: its function-valued parameters
/// within the mask's reach, other than the erased ABI's reuse input, which
/// the body repacks or releases.
fn candidatePositions(store: *const LirStore, layouts: *const layout_mod.Store, spec: *const LIR.LirProcSpec) u64 {
    const args = store.getLocalSpan(spec.args);
    var mask: u64 = 0;
    for (0..@min(args.len, mask_positions)) |position| {
        const param = GuardedList.at(args, position);
        if (spec.erased_reuse_arg.get()) |reuse| if (reuse == param) continue;
        if (isErased(store, layouts, param)) mask |= @as(u64, 1) << @intCast(position);
    }
    return mask;
}

/// What `run` did: how many packings it placed in a frame, and the
/// structural work of its fixpoint, for regression tests.
pub const Outcome = struct {
    frame_packings: usize = 0,
    use_visits: usize = 0,
};

/// Solve `nonescaping_fn_params` for every procedure of `store` with a body,
/// and turn every packing whose callable never outlives its procedure's frame
/// into a frame packing. Each body that matters to either is read once.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    published: []const PublishedPair,
) Allocator.Error!Outcome {
    const proc_count = store.procSpecCount();
    const masks = try allocator.alloc(u64, proc_count);
    defer allocator.free(masks);
    @memset(masks, 0);
    const field_masks = try allocator.alloc(u64, proc_count);
    defer allocator.free(field_masks);
    @memset(field_masks, 0);

    var candidates = std.ArrayList(u32).empty;
    defer candidates.deinit(allocator);
    var proc_uses = std.ArrayList(ProcUses).empty;
    defer proc_uses.deinit(allocator);
    var arena_state = std.heap.ArenaAllocator.init(allocator);
    defer arena_state.deinit();
    var scratch: Scratch = .{};
    defer scratch.deinit(allocator);

    // The candidates: every procedure with a function-valued parameter or a
    // packing, and every erased-callable procedure a candidate packs a record
    // built from a function value with, whose capture fields that record's
    // escape reads. No other procedure's capture fields are ever read.
    const queued = try allocator.alloc(bool, proc_count);
    defer allocator.free(queued);
    @memset(queued, false);
    var pending = std.ArrayList(u32).empty;
    defer pending.deinit(allocator);
    for (0..proc_count) |index| {
        const spec = store.getProcSpecImmediate(@fromBackingInt(@intCast(index)));
        if (spec.body == .none) continue;
        const packs = spec.shapes.erased_pack and spec.arcBody() != null;
        if (!packs and candidatePositions(store, layouts, spec) == 0) continue;
        queued[index] = true;
        try pending.append(allocator, @intCast(index));
    }
    while (pending.pop()) |index| {
        const spec = store.getProcSpecImmediate(@fromBackingInt(index));
        const body = spec.body.get() orelse frameInvariant("a queued candidate with no body");
        masks[index] = candidatePositions(store, layouts, spec);
        try candidates.append(allocator, index);
        const uses = try collectUses(allocator, arena_state.allocator(), &scratch, store, layouts, spec, body);
        try proc_uses.append(allocator, uses);
        // Every field a body never reads into a function value it keeps.
        if (uses.fields != null) field_masks[index] = ~@as(u64, 0);
        for (uses.records) |record| {
            for (uses.of(record)) |stmt_id| {
                const packing = Packing.of(store, stmt_id) orelse continue;
                if (packing.capture != record) continue;
                const lambda = @backingInt(packingProc(store, stmt_id));
                if (queued[lambda] or store.getProcSpecImmediate(@fromBackingInt(lambda)).body == .none) continue;
                queued[lambda] = true;
                try pending.append(allocator, lambda);
            }
        }
    }

    var solver: ParamSolver = .{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .masks = masks,
        .field_masks = field_masks,
    };
    defer solver.deinit();

    var deps = try Dependents.build(allocator, store, proc_count, candidates.items, proc_uses.items, published);
    defer deps.deinit(allocator);

    // The greatest fixpoint: a candidate is examined again only when a mask
    // its uses read loses a bit.
    for (published) |pair| {
        try deps.changed(allocator, masks, @backingInt(pair.worker));
        try deps.changed(allocator, masks, @backingInt(pair.variant));
    }
    try deps.queueAll(allocator);
    while (deps.next()) |slot| {
        const index = candidates.items[slot];
        const uses = &proc_uses.items[slot];
        const args = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(index)).args);
        const old_mask = masks[index];
        var remaining = old_mask;
        while (remaining != 0) {
            const position: u6 = @intCast(@ctz(remaining));
            remaining &= remaining - 1;
            if (try solver.escapes(uses, GuardedList.at(args, position), false)) {
                masks[index] &= ~(@as(u64, 1) << position);
            }
        }
        const deferred_ok = switch (store.getProcSpecImmediate(@fromBackingInt(index)).abi) {
            .erased_callable, .erased_record => true,
            .roc => false,
        };
        const old_field_mask = field_masks[index];
        if (uses.fields) |fields| for (fields) |field| {
            if (field.index >= mask_positions) continue;
            const bit = @as(u64, 1) << @intCast(field.index);
            if (field_masks[index] & bit == 0) continue;
            if (try solver.escapes(uses, field.local, deferred_ok)) field_masks[index] &= ~bit;
        };
        if (field_masks[index] != old_field_mask) try deps.queueReaders(allocator, index);
        if (masks[index] != old_mask) try deps.changed(allocator, masks, index);
    }
    for (0..proc_count) |index| {
        const spec = store.getProcSpecPtr(@fromBackingInt(@intCast(index)));
        if (spec.body != .none) spec.nonescaping_fn_params = masks[index];
    }

    var outcome: Outcome = .{ .use_visits = solver.use_visits };
    var sites = std.ArrayList(FrameSite).empty;
    defer sites.deinit(allocator);
    for (candidates.items, proc_uses.items) |index, *uses| {
        const proc_id: ProcId = @fromBackingInt(index);
        if (uses.packs.len == 0 or store.getProcSpecImmediate(proc_id).arcBody() == null) continue;
        sites.clearRetainingCapacity();
        for (uses.packs) |pack| {
            if (try solver.frameSite(arena_state.allocator(), store.getProcSpecImmediate(proc_id), uses, pack)) |site| try sites.append(allocator, site);
        }
        if (sites.items.len == 0) continue;
        try rewriteSites(allocator, store, proc_id, uses, sites.items);
        outcome.frame_packings += sites.items.len;
    }
    if (std.debug.runtime_safety) try verifyFrames(&solver);
    return outcome;
}

const SuccessorCollector = struct {
    allocator: Allocator,
    out: *std.ArrayList(CFStmtId),

    fn visit(self: *SuccessorCollector, successor: CFStmtId) Allocator.Error!void {
        try self.out.append(self.allocator, successor);
    }
};

/// A packing whose callable never outlives its frame, and how it is placed.
const FrameSite = struct {
    pack: CFStmtId,
    /// Whether the callable's references are counted (`PackPlacement`).
    counted: bool,
    /// For an uncounted callable, the locals that hold it and nothing else.
    uncounted_locals: []const LocalId,
};

/// What a packing statement builds: an `assign_packed_erased_fn`, or a
/// `DynOp.closure` whose capture is a dynamic record.
const Packing = struct {
    target: LocalId,
    capture: ?LocalId,
    reuse: ?LocalId,
    dynamic: bool,
    placement: LIR.PackPlacement,

    fn of(store: *const LirStore, stmt_id: CFStmtId) ?Packing {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .assign_packed_erased_fn) {
            const data = store.stmtRow(stmt.assign_packed_erased_fn.data);
            return .{ .target = stmt.assign_packed_erased_fn.target, .capture = data.capture.get(), .reuse = data.reuse.get(), .dynamic = false, .placement = data.placement };
        }
        if (stmt != .dyn) return null;
        const op = store.stmtRow(stmt.dyn.data);
        if (op != .closure) return null;
        return .{
            .target = stmt.dyn.target orelse frameInvariant("a closure with no target"),
            .capture = op.closure.capture,
            .reuse = op.closure.reuse,
            .dynamic = true,
            .placement = if (op.closure.frame != null) .counted_frame else .heap,
        };
    }
};

fn rcHelperRef(store: *LirStore, op: layout_mod.RcOp, layout_idx: layout_mod.Idx) Allocator.Error!LIR.RcHelperRef {
    return store.addRcHelperRef(.{ .concrete = .{ .op = op, .layout_idx = layout_idx } });
}

fn releaseOrigin(store: *const LirStore, cause: CFStmtId, subject: LocalId) LIR.StmtOrigin {
    const source = store.stmtOrigin(cause);
    return .{
        .loc = source.loc,
        .region = source.region,
        .inline_scope = source.inline_scope,
        .kind = .{ .arc_decref = .{ .subject_local = subject, .reason = .dead_after_stmt } },
    };
}

/// Rewrite `sites` of one procedure: each packing becomes a frame packing
/// that takes no reuse allocation (releasing it instead), and the retains,
/// releases and transfers of an uncounted callable are dropped.
fn rewriteSites(allocator: Allocator, store: *LirStore, proc_id: ProcId, uses: *const ProcUses, sites: []const FrameSite) Allocator.Error!void {
    var dropped = collections.DenseMapUnmanaged(CFStmtId, CFStmtId).empty;
    defer dropped.deinit(allocator);
    for (sites) |site| for (site.uncounted_locals) |local| for (uses.of(local)) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        switch (stmt) {
            inline .incref, .decref, .free => |rc| try dropped.put(allocator, stmt_id, rc.next),
            .assign_call_erased => |call_stmt| {
                var call = store.stmtRow(call_stmt.data);
                if (call.closure != local or (!call.reuse_closure and !call.result_reuse)) continue;
                call.reuse_closure = false;
                call.result_reuse = false;
                const call_data = try store.addStmtRow(LIR.ErasedCallData, call);
                store.getCFStmtPtr(stmt_id).assign_call_erased.data = call_data;
            },
            .dyn => |dyn_stmt| {
                var op = store.stmtRow(dyn_stmt.data);
                if (op != .call_erased or op.call_erased.closure != local) continue;
                if (!op.call_erased.reuse_closure and !op.call_erased.result_reuse) continue;
                op.call_erased.reuse_closure = false;
                op.call_erased.result_reuse = false;
                const op_data = try store.addStmtRow(LIR.DynOp, op);
                store.getCFStmtPtr(stmt_id).dyn.data = op_data;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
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
            .decref_if_initialized,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
    };

    var frame_locals = std.ArrayList(LocalId).empty;
    defer frame_locals.deinit(allocator);
    for (sites) |site| {
        // The packing consumed one unit of its reuse allocation, which it no
        // longer repacks: release it.
        const packing = Packing.of(store, site.pack) orelse frameInvariant("a frame site that is not a packing");
        if (packing.dynamic) {
            const dyn_stmt = store.getCFStmtImmediate(site.pack).dyn;
            var op = store.stmtRow(dyn_stmt.data);
            const capture_dyn = store.localDyn(op.closure.capture) orelse frameInvariant("a closure whose capture record is not dynamic");
            const storage = try store.addLocal(.{
                .layout_idx = store.localLayout(op.closure.capture),
                .dyn = .{ .desc = capture_dyn.desc, .storage = .frame_callable },
            });
            try frame_locals.append(allocator, storage);
            op.closure.frame = storage;
            op.closure.reuse = null;
            op.closure.reuse_unique = false;
            const next = try releaseReuse(store, site.pack, packing.reuse, dyn_stmt.next);
            store.getCFStmtPtr(site.pack).dyn = .{
                .target = dyn_stmt.target,
                .data = try store.addStmtRow(LIR.DynOp, op),
                .next = next,
            };
        } else {
            const pack = store.getCFStmtImmediate(site.pack).assign_packed_erased_fn;
            var data = store.stmtRow(pack.data);
            data.placement = if (site.counted) .counted_frame else .frame;
            data.reuse = .none;
            data.reuse_unique = false;
            const next = try releaseReuse(store, site.pack, packing.reuse, pack.next);
            store.getCFStmtPtr(site.pack).assign_packed_erased_fn = .{
                .target = pack.target,
                .data = try store.addStmtRow(LIR.PackedErasedFnData, data),
                .next = next,
            };
        }
    }
    if (frame_locals.items.len != 0) {
        // Fresh locals have the largest ids, so appending them keeps the
        // inventory sorted.
        const spec = store.getProcSpecImmediate(proc_id);
        const existing = store.getLocalSpan(spec.frame_locals);
        var all = try std.ArrayList(LocalId).initCapacity(allocator, existing.len + frame_locals.items.len);
        defer all.deinit(allocator);
        for (0..existing.len) |index| all.appendAssumeCapacity(GuardedList.at(existing, index));
        all.appendSliceAssumeCapacity(frame_locals.items);
        const all_span = try store.addLocalSpan(all.items);
        store.getProcSpecPtr(proc_id).frame_locals = all_span;
    }

    if (dropped.count() == 0) return;
    // Point every dropped statement at the first kept statement after it,
    // so a run of dropped statements is followed once.
    {
        var chain = std.ArrayList(*CFStmtId).empty;
        defer chain.deinit(allocator);
        var it = dropped.iterator();
        while (it.next()) |entry| {
            chain.clearRetainingCapacity();
            var cursor = entry.value_ptr;
            while (dropped.getPtr(cursor.*)) |next| {
                try chain.append(allocator, cursor);
                cursor = next;
            }
            for (chain.items) |link| link.* = cursor.*;
        }
    }
    const Resolve = struct {
        dropped: *const collections.DenseMapUnmanaged(CFStmtId, CFStmtId),
        fn call(self: @This(), id: CFStmtId) CFStmtId {
            return self.dropped.get(id) orelse id;
        }
    };
    const resolve: Resolve = .{ .dropped = &dropped };
    const body = store.getProcSpecImmediate(proc_id).body.get() orelse frameInvariant("rewriting the frame sites of a procedure with no body");
    var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
    defer walk.deinit();
    var reachable = std.ArrayList(CFStmtId).empty;
    defer reachable.deinit(allocator);
    while (try walk.next()) |stmt_id| try reachable.append(allocator, stmt_id);
    for (reachable.items) |stmt_id| BodyClone.redirectSuccessors(store, stmt_id, resolve, Resolve.call);
    const spec = store.getProcSpecPtr(proc_id);
    spec.body = .some(resolve.call(body));
    const joins = store.getJoinPointSpanMut(spec.join_points);
    for (0..joins.len) |index| {
        const join = GuardedList.atPtr(joins, index);
        join.body = resolve.call(join.body);
    }
}

/// Debug check of every frame packing in the solver's store: its callable
/// still passes the test that placed it, an uncounted callable is never
/// retained, released or transferred by a local that holds nothing else, and
/// a dynamic closure's storage is sized by its capture record.
fn verifyFrames(solver: *ParamSolver) Allocator.Error!void {
    const allocator = solver.allocator;
    const store = solver.store;
    var arena_state = std.heap.ArenaAllocator.init(allocator);
    defer arena_state.deinit();
    var scratch: Scratch = .{};
    defer scratch.deinit(allocator);
    for (0..store.procSpecCount()) |index| {
        const spec = store.getProcSpecImmediate(@fromBackingInt(@intCast(index)));
        const body = spec.arcBody() orelse continue;
        if (!spec.shapes.erased_pack) {
            try scratch.walk(allocator, store, body);
            for (scratch.stmts.items) |stmt_id| {
                if (Packing.of(store, stmt_id) != null) frameInvariant("a procedure whose shapes exclude packings contains one");
            }
            continue;
        }
        _ = arena_state.reset(.retain_capacity);
        const uses = try collectUses(allocator, arena_state.allocator(), &scratch, store, solver.layouts, spec, body);
        for (uses.packs) |pack| {
            const packing = Packing.of(store, pack) orelse frameInvariant("a collected packing that is not a packing");
            if (packing.placement == .heap) continue;
            if (packing.reuse != null) frameInvariant("a frame packing repacks an allocation");
            if (packing.dynamic) {
                const op = store.stmtRow(store.getCFStmtImmediate(pack).dyn.data).closure;
                const storage = store.localDyn(op.frame.?) orelse frameInvariant("a frame closure's storage is not a dynamic local");
                if (storage.storage != .frame_callable) frameInvariant("a frame closure's storage is not frame-callable storage");
                const capture = store.localDyn(op.capture) orelse frameInvariant("a frame closure's capture record is not dynamic");
                if (capture.storage != .frame or capture.desc != storage.desc) frameInvariant("a frame closure's storage is not sized by its capture record");
            }
            const site = (try solver.frameSite(arena_state.allocator(), spec, &uses, pack)) orelse frameInvariant("a frame callable can outlive its frame");
            if (site.counted != (packing.placement == .counted_frame)) frameInvariant("a frame callable is counted exactly when its captures may be");
            for (site.uncounted_locals) |local| for (uses.of(local)) |stmt_id| switch (classifyUse(store, stmt_id, local)) {
                .rc => frameInvariant("an uncounted frame callable is retained or released"),
                .call => |call| if (call.transfers) frameInvariant("a call transfers an uncounted frame callable"),
                .alias, .direct_arg, .captured, .escape => {},
            };
        }
    }
}

/// Release `reuse`, the allocation a packing consumed and no longer
/// repacks, after `pack`; returns the packing's new successor.
fn releaseReuse(store: *LirStore, pack: CFStmtId, reuse: ?LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
    const local = reuse orelse return next;
    return store.addCFStmt(.{ .decref = .{
        .value = local,
        .rc = try rcHelperRef(store, .decref, store.localLayout(local)),
        .next = next,
    } }, releaseOrigin(store, pack, local));
}

// Tests

const testing = std.testing;

const Fixture = struct {
    store: LirStore,
    layouts: layout_mod.Store,
    erased: layout_mod.Idx,
    next_identity: u8 = 1,

    fn init() Allocator.Error!Fixture {
        var layouts = try layout_mod.Store.init(testing.allocator, .u64);
        errdefer layouts.deinit();
        const erased = try layouts.insertErasedCallable();
        return .{ .store = LirStore.init(testing.allocator), .layouts = layouts, .erased = erased };
    }

    fn deinit(self: *Fixture) void {
        self.store.deinit();
        self.layouts.deinit();
    }

    fn local(self: *Fixture, layout_idx: layout_mod.Idx) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = layout_idx });
    }

    fn fnLocal(self: *Fixture) Allocator.Error!LocalId {
        return self.local(self.erased);
    }

    fn stmt(self: *Fixture, s: LIR.CFStmt) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(s, .test_fixture);
    }

    fn proc(self: *Fixture, params: []const LocalId, body: ?CFStmtId) Allocator.Error!ProcId {
        const identity = LIR.ProcIdentity.forTest(self.next_identity);
        self.next_identity += 1;
        return self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = identity,
            .args = try self.store.addLocalSpan(params),
            .body = if (body) |b| .some(b) else .none,
            .ret_layout = .u64,
            // Bodies in these tests may pack callables.
            .shapes = .{ .erased_pack = true },
        }, .none);
    }

    fn external(self: *Fixture, params: []const LocalId, published_mask: u64) Allocator.Error!ProcId {
        const id = try self.proc(params, null);
        const spec = self.store.getProcSpecPtr(id);
        spec.external = true;
        spec.linked = true;
        spec.nonescaping_fn_params = published_mask;
        return id;
    }

    /// `result = f(arg)` through the erased ABI, then `next`.
    fn erasedCall(self: *Fixture, closure: LocalId, args: []const LocalId, result: LocalId, deferred: bool, next: CFStmtId) Allocator.Error!CFStmtId {
        var arg_layouts: [4]layout_mod.Idx = undefined;
        for (args, 0..) |arg, index| arg_layouts[index] = self.store.localLayout(arg);
        const plan = try self.store.internErasedCallArgsPlan(&self.layouts, arg_layouts[0..args.len]);
        return self.stmt(.{ .assign_call_erased = .{
            .target = result,
            .data = try self.store.addStmtRow(LIR.ErasedCallData, .{
                .closure = closure,
                .args = try self.store.addLocalSpan(args),
                .arg_plan = plan,
                .deferred = deferred,
            }),
            .next = next,
        } });
    }

    fn call(self: *Fixture, callee: ProcId, args: []const LocalId, result: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .assign_call = .{
            .target = result,
            .proc = callee,
            .args = try self.store.addLocalSpan(args),
            .next = next,
        } });
    }

    fn release(self: *Fixture, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .decref = .{
            .value = value,
            .rc = try self.store.addRcHelperRef(.{ .concrete = .{ .op = .decref, .layout_idx = self.erased } }),
            .next = next,
        } });
    }

    fn ret(self: *Fixture, value: LocalId) Allocator.Error!CFStmtId {
        return self.stmt(.{ .ret = .{ .value = value } });
    }

    fn solve(self: *Fixture, published: []const PublishedPair) Allocator.Error!void {
        _ = try run(testing.allocator, &self.store, &self.layouts, published);
    }

    fn mask(self: *const Fixture, id: ProcId) u64 {
        return self.store.getProcSpecImmediate(id).nonescaping_fn_params;
    }
};

test "a parameter the procedure only calls and releases does not escape" {
    var f = try Fixture.init();
    defer f.deinit();
    const param = try f.fnLocal();
    const result = try f.local(.u64);
    const body = try f.erasedCall(param, &.{}, result, false, try f.release(param, try f.ret(result)));
    const proc = try f.proc(&.{param}, body);
    try f.solve(&.{});
    try testing.expectEqual(@as(u64, 1), f.mask(proc));
}

test "returning, storing, or passing a parameter to an erased call lets it escape" {
    const Case = enum { returned, stored, erased_arg, captured, conditional_release };
    for (std.enums.values(Case)) |case| {
        var f = try Fixture.init();
        defer f.deinit();
        const param = try f.fnLocal();
        const other = try f.fnLocal();
        const result = try f.local(.u64);
        const body = switch (case) {
            .returned => try f.ret(param),
            .stored => blk: {
                const record = try f.local(try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.erased }}));
                break :blk try f.stmt(.{ .assign_struct = .{
                    .target = record,
                    .fields = try f.store.addLocalSpan(&.{param}),
                    .next = try f.ret(record),
                } });
            },
            .erased_arg => try f.erasedCall(other, &.{param}, result, false, try f.ret(result)),
            .captured => blk: {
                const record_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.erased }});
                const record = try f.local(record_layout);
                const packed_fn = try f.fnLocal();
                const worker = try f.proc(&.{}, try f.ret(result));
                const pack = try f.stmt(.{ .assign_packed_erased_fn = .{
                    .target = packed_fn,
                    .data = try f.store.addStmtRow(LIR.PackedErasedFnData, .{
                        .proc = worker,
                        .capture = .some(record),
                        .capture_layout = .some(record_layout),
                        .on_drop = .none,
                    }),
                    .next = try f.ret(packed_fn),
                } });
                break :blk try f.stmt(.{ .assign_struct = .{
                    .target = record,
                    .fields = try f.store.addLocalSpan(&.{param}),
                    .next = pack,
                } });
            },
            .conditional_release => try f.stmt(.{ .decref_if_initialized = .{
                .cond = result,
                .value = param,
                .data = try f.store.addStmtRow(LIR.DecrefIfInitializedData, .{
                    .rc = .{ .concrete = .{ .op = .decref, .layout_idx = f.erased } },
                }),
                .next = try f.ret(result),
            } }),
        };
        const proc = try f.proc(&.{ param, other }, body);
        try f.solve(&.{});
        try testing.expectEqual(@as(u64, 0), f.mask(proc) & 1);
    }
}

test "a parameter called by a deferred erased call escapes" {
    for ([_]bool{ false, true }) |deferred| {
        var f = try Fixture.init();
        defer f.deinit();
        const param = try f.fnLocal();
        const result = try f.local(.u64);
        const body = try f.erasedCall(param, &.{}, result, deferred, try f.ret(result));
        const proc = try f.proc(&.{param}, body);
        try f.solve(&.{});
        try testing.expectEqual(@as(u64, if (deferred) 0 else 1), f.mask(proc));
    }
}

test "a parameter captured by a callable that keeps it does not escape, wherever its body calls the field" {
    const Case = enum { called, deferred_call, body_returns_field, callable_returned, record_returned, external_body, roc_body_deferred };
    for (std.enums.values(Case)) |case| {
        var f = try Fixture.init();
        defer f.deinit();
        const record_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.erased }});

        // The packed procedure: it loads its capture and reads field 0.
        const capture_ptr = try f.local(.opaque_ptr);
        const self_ref = try f.fnLocal();
        const loaded = try f.local(record_layout);
        const field = try f.fnLocal();
        const field_result = try f.local(.u64);
        const after_read = switch (case) {
            .body_returns_field => try f.ret(field),
            .deferred_call, .roc_body_deferred => try f.erasedCall(field, &.{}, field_result, true, try f.ret(field_result)),
            .called, .callable_returned, .record_returned, .external_body => try f.erasedCall(field, &.{}, field_result, false, try f.ret(field_result)),
        };
        const read = try f.stmt(.{ .assign_ref = .{ .target = field, .op = LIR.RefOp.field(loaded, 0), .next = after_read } });
        const load = try f.stmt(.{ .assign_low_level = .{
            .target = loaded,
            .op = .erased_capture_load_borrowed,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.erased_capture_load_borrowed.rcEffect()),
            .args = try f.store.addLocalSpan(&.{ capture_ptr, self_ref }),
            .next = read,
        } });
        const lambda = try f.proc(&.{ capture_ptr, self_ref }, if (case == .external_body) null else load);
        {
            const spec = f.store.getProcSpecPtr(lambda);
            spec.erased_capture_arg = .some(capture_ptr);
            spec.erased_reuse_arg = .some(self_ref);
            spec.abi = if (case == .roc_body_deferred) .roc else .erased_callable;
        }

        // A callee that only calls its parameter.
        const keeps_param = try f.fnLocal();
        const keeps_result = try f.local(.u64);
        const keeps = try f.proc(&.{keeps_param}, try f.erasedCall(keeps_param, &.{}, keeps_result, false, try f.release(keeps_param, try f.ret(keeps_result))));

        // The packer: it stores its parameter into a record, packs the
        // procedure above with it, and passes the callable to `keeps`.
        const param = try f.fnLocal();
        const record = try f.local(record_layout);
        const callable = try f.fnLocal();
        const result = try f.local(.u64);
        const tail = switch (case) {
            .callable_returned => try f.ret(callable),
            .record_returned => try f.ret(record),
            .called, .deferred_call, .body_returns_field, .external_body, .roc_body_deferred => try f.ret(result),
        };
        const pass = try f.call(keeps, &.{callable}, result, tail);
        const pack = try f.stmt(.{ .assign_packed_erased_fn = .{
            .target = callable,
            .data = try f.store.addStmtRow(LIR.PackedErasedFnData, .{
                .proc = lambda,
                .capture = .some(record),
                .capture_layout = .some(record_layout),
                .on_drop = .{ .rc_helper = .{ .op = .decref, .layout_idx = record_layout } },
            }),
            .next = pass,
        } });
        const build = try f.stmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{param}), .next = pack } });
        const packer = try f.proc(&.{param}, build);
        try f.solve(&.{});
        const keeps_it = switch (case) {
            .called, .deferred_call => true,
            .body_returns_field, .callable_returned, .record_returned, .external_body, .roc_body_deferred => false,
        };
        try testing.expectEqual(@as(u64, @intFromBool(keeps_it)), f.mask(packer));
    }
}

test "forwarding follows the callee's mask, including a published one" {
    const Callee = enum { keeps, escapes, external_keeps, external_escapes, hosted };
    for (std.enums.values(Callee)) |kind| {
        var f = try Fixture.init();
        defer f.deinit();
        const callee_param = try f.fnLocal();
        const callee_result = try f.local(.u64);
        const callee = switch (kind) {
            .keeps => try f.proc(&.{callee_param}, try f.erasedCall(callee_param, &.{}, callee_result, false, try f.ret(callee_result))),
            .escapes => try f.proc(&.{callee_param}, try f.ret(callee_param)),
            .external_keeps => try f.external(&.{callee_param}, 1),
            .external_escapes => try f.external(&.{callee_param}, 0),
            .hosted => try f.proc(&.{callee_param}, null),
        };
        const param = try f.fnLocal();
        const alias = try f.fnLocal();
        const result = try f.local(.u64);
        const forward = try f.call(callee, &.{alias}, result, try f.ret(result));
        const body = try f.stmt(.{ .assign_ref = .{ .target = alias, .op = .local(param), .next = forward } });
        const proc = try f.proc(&.{param}, body);
        try f.solve(&.{});
        const keeps = kind == .keeps or kind == .external_keeps;
        try testing.expectEqual(@as(u64, @intFromBool(keeps)), f.mask(proc));
    }
}

test "recursion keeps a parameter unless some path lets it escape" {
    for ([_]bool{ false, true }) |escape_on_one_path| {
        var f = try Fixture.init();
        defer f.deinit();
        // a(p) = b(p); b(q) = a(q) or, on one variant, return q.
        const a_param = try f.fnLocal();
        const b_param = try f.fnLocal();
        const a_result = try f.local(.u64);
        const b_result = try f.local(.u64);
        const a = try f.proc(&.{a_param}, null);
        const b_body = if (escape_on_one_path)
            try f.ret(b_param)
        else
            try f.call(a, &.{b_param}, b_result, try f.ret(b_result));
        const b = try f.proc(&.{b_param}, b_body);
        f.store.setProcSpecBody(a, try f.call(b, &.{a_param}, a_result, try f.ret(a_result)));
        try f.solve(&.{});
        const expected: u64 = if (escape_on_one_path) 0 else 1;
        try testing.expectEqual(expected, f.mask(a));
        try testing.expectEqual(expected, f.mask(b));
    }
}

/// Use statements `run` examines for a chain of `depth` procedures
/// `p_i(f) = p_{i-1}(f)`, where `p_0(f)` returns `f`.
fn forwardingChainUseVisits(depth: usize) (Allocator.Error || error{TestExpectedEqual})!usize {
    var f = try Fixture.init();
    defer f.deinit();
    var procs = std.ArrayList(ProcId).empty;
    defer procs.deinit(testing.allocator);
    const first_param = try f.fnLocal();
    try procs.append(testing.allocator, try f.proc(&.{first_param}, try f.ret(first_param)));
    for (1..depth) |index| {
        const param = try f.fnLocal();
        const result = try f.local(.u64);
        const body = try f.call(procs.items[index - 1], &.{param}, result, try f.ret(result));
        try procs.append(testing.allocator, try f.proc(&.{param}, body));
    }
    const visits = (try run(testing.allocator, &f.store, &f.layouts, &.{})).use_visits;
    for (procs.items) |proc| try testing.expectEqual(@as(u64, 0), f.mask(proc));
    return visits;
}

test "solving a forwarding chain examines a number of uses linear in its depth" {
    const small = try forwardingChainUseVisits(16);
    const medium = try forwardingChainUseVisits(32);
    const large = try forwardingChainUseVisits(64);
    // Doubling the chain at most doubles the work, so the second increase
    // is at most twice the first.
    try testing.expect(medium > small);
    if (large - medium > 2 * (medium - small)) {
        std.debug.print("use visits at depth 16, 32, 64: {d}, {d}, {d}\n", .{ small, medium, large });
        return error.TestExpectedEqual;
    }
}

test "a published variant and its worker share one mask" {
    var f = try Fixture.init();
    defer f.deinit();
    const worker_param = try f.fnLocal();
    const variant_param = try f.fnLocal();
    const result = try f.local(.u64);
    const worker = try f.proc(&.{worker_param}, try f.erasedCall(worker_param, &.{}, result, false, try f.ret(result)));
    const variant = try f.proc(&.{variant_param}, try f.ret(variant_param));
    try f.solve(&.{.{ .worker = worker, .variant = variant }});
    try testing.expectEqual(@as(u64, 0), f.mask(worker));
    try testing.expectEqual(@as(u64, 0), f.mask(variant));
}

test "only function-valued parameters are candidates" {
    var f = try Fixture.init();
    defer f.deinit();
    const scalar = try f.local(.u64);
    const param = try f.fnLocal();
    const result = try f.local(.u64);
    const body = try f.erasedCall(param, &.{}, result, false, try f.ret(scalar));
    const proc = try f.proc(&.{ scalar, param }, body);
    try f.solve(&.{});
    try testing.expectEqual(@as(u64, 0b10), f.mask(proc));
}

/// A procedure that packs a callable capturing a string and hands it to
/// `use`, for the frame-packing tests.
const PackFixture = struct {
    f: Fixture,
    capture_layout: layout_mod.Idx,
    capture: LocalId,
    callable: LocalId,
    worker: ProcId,
    keeps: ProcId,
    escapes: ProcId,

    fn init() Allocator.Error!PackFixture {
        return initCapturing(.str);
    }

    fn initCapturing(captured: layout_mod.Idx) Allocator.Error!PackFixture {
        var f = try Fixture.init();
        errdefer f.deinit();
        const capture_layout = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = captured }});
        const worker_result = try f.local(.u64);
        const worker = try f.proc(&.{}, try f.ret(worker_result));
        const keeps_param = try f.fnLocal();
        const keeps_result = try f.local(.u64);
        const keeps = try f.proc(&.{keeps_param}, try f.erasedCall(keeps_param, &.{}, keeps_result, false, try f.release(keeps_param, try f.ret(keeps_result))));
        const escapes_param = try f.fnLocal();
        const escapes = try f.proc(&.{escapes_param}, try f.ret(escapes_param));
        return .{
            .capture_layout = capture_layout,
            .capture = try f.local(capture_layout),
            .callable = try f.fnLocal(),
            .worker = worker,
            .keeps = keeps,
            .escapes = escapes,
            .f = f,
        };
    }

    fn deinit(self: *PackFixture) void {
        self.f.deinit();
    }

    fn pack(self: *PackFixture, reuse: ?LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.f.stmt(.{ .assign_packed_erased_fn = .{
            .target = self.callable,
            .data = try self.f.store.addStmtRow(LIR.PackedErasedFnData, .{
                .proc = self.worker,
                .capture = .some(self.capture),
                .capture_layout = .some(self.capture_layout),
                .on_drop = if (self.f.layouts.layoutContainsRefcounted(self.f.layouts.getLayout(self.capture_layout)))
                    .{ .rc_helper = .{ .op = .decref, .layout_idx = self.capture_layout } }
                else
                    .none,
                .reuse = .of(reuse),
            }),
            .next = next,
        } });
    }

    fn frames(self: *PackFixture) Allocator.Error!usize {
        return (try run(testing.allocator, &self.f.store, &self.f.layouts, &.{})).frame_packings;
    }

    fn retain(self: *PackFixture, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.f.stmt(.{ .incref = .{
            .value = value,
            .rc = try self.f.store.addRcHelperRef(.{ .concrete = .{ .op = .incref, .layout_idx = self.f.erased } }),
            .next = next,
        } });
    }

    /// `result = closure()` through the erased ABI, transferring `closure`.
    fn transferringCall(self: *PackFixture, closure: LocalId, result: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.f.stmt(.{ .assign_call_erased = .{
            .target = result,
            .data = try self.f.store.addStmtRow(LIR.ErasedCallData, .{
                .closure = closure,
                .args = .empty(),
                .arg_plan = try self.f.store.internErasedCallArgsPlan(&self.f.layouts, &.{}),
                .reuse_closure = true,
            }),
            .next = next,
        } });
    }

    fn packData(self: *const PackFixture, pack_stmt: CFStmtId) LIR.PackedErasedFnData {
        return self.f.store.stmtRow(self.f.store.getCFStmtImmediate(pack_stmt).assign_packed_erased_fn.data);
    }

    /// The statements of `proc`'s body in flow order along `next` edges,
    /// as tags, ending at its terminal.
    fn chain(self: *const PackFixture, proc_id: ProcId, out: []std.meta.Tag(LIR.CFStmt)) []std.meta.Tag(LIR.CFStmt) {
        var current = self.f.store.getProcSpecImmediate(proc_id).body.get().?;
        var len: usize = 0;
        while (true) {
            const stmt = self.f.store.getCFStmt(current);
            out[len] = std.meta.activeTag(stmt);
            len += 1;
            current = switch (stmt) {
                inline .assign_packed_erased_fn, .assign_call, .assign_call_erased, .incref, .decref, .free, .assign_ref => |s| s.next,
                .init_uninitialized,
                .assign_literal,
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
                .decref_if_initialized,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                => return out[0..len],
            };
        }
    }
};

test "a callable passed only to a keeping parameter is built in the frame, counted when its captures may hold reference-counted data" {
    for ([_]layout_mod.Idx{ .str, .u64 }) |captured| {
        var p = try PackFixture.initCapturing(captured);
        defer p.deinit();
        const result = try p.f.local(.u64);
        const call = try p.f.call(p.keeps, &.{p.callable}, result, try p.f.ret(result));
        const second = try p.f.call(p.keeps, &.{p.callable}, result, try p.retain(p.callable, call));
        const pack = try p.pack(null, second);
        const proc = try p.f.proc(&.{}, pack);
        try testing.expectEqual(@as(usize, 1), try p.frames());
        const counted = captured == .str;
        try testing.expectEqual(@as(LIR.PackPlacement, if (counted) .counted_frame else .frame), p.packData(pack).placement);
        // A counted callable keeps every retain ARC placed; an uncounted one
        // needs none.
        var tags: [8]std.meta.Tag(LIR.CFStmt) = undefined;
        const expected: []const std.meta.Tag(LIR.CFStmt) = if (counted)
            &.{ .assign_packed_erased_fn, .assign_call, .incref, .assign_call, .ret }
        else
            &.{ .assign_packed_erased_fn, .assign_call, .assign_call, .ret };
        try testing.expectEqualSlices(std.meta.Tag(LIR.CFStmt), expected, p.chain(proc, &tags));
    }
}

test "a callable that escapes, or is passed to a frame-replacing call, stays on the heap" {
    const Case = enum { escaping_param, returned, replaces_frame, deferred_call };
    for (std.enums.values(Case)) |case| {
        var p = try PackFixture.init();
        defer p.deinit();
        const result = try p.f.local(.u64);
        const after = switch (case) {
            .escaping_param => try p.f.call(p.escapes, &.{p.callable}, result, try p.f.ret(result)),
            .returned => try p.f.ret(p.callable),
            .replaces_frame => try p.f.stmt(.{ .assign_call = .{
                .target = result,
                .proc = p.keeps,
                .args = try p.f.store.addLocalSpan(&.{p.callable}),
                .extra = try p.f.store.addOptionalStmtRow(LIR.CallExtra, .{ .frame_call = .forward }),
                .next = try p.f.ret(result),
            } }),
            .deferred_call => try p.f.erasedCall(p.callable, &.{}, result, true, try p.f.ret(result)),
        };
        const pack = try p.pack(null, after);
        _ = try p.f.proc(&.{}, pack);
        try testing.expectEqual(@as(usize, 0), try p.frames());
        try testing.expectEqual(LIR.PackPlacement.heap, p.packData(pack).placement);
    }
}

test "a frame packing releases the allocation it would have repacked" {
    for ([_]layout_mod.Idx{ .str, .u64 }) |captured| {
        var p = try PackFixture.initCapturing(captured);
        defer p.deinit();
        const reuse = try p.f.fnLocal();
        const result = try p.f.local(.u64);
        const call = try p.transferringCall(p.callable, result, try p.f.ret(result));
        const pack = try p.pack(reuse, call);
        const proc = try p.f.proc(&.{reuse}, pack);
        try testing.expectEqual(@as(usize, 1), try p.frames());
        try testing.expect(p.packData(pack).reuse == .none);
        var tags: [8]std.meta.Tag(LIR.CFStmt) = undefined;
        try testing.expectEqualSlices(std.meta.Tag(LIR.CFStmt), &.{ .assign_packed_erased_fn, .decref, .assign_call_erased, .ret }, p.chain(proc, &tags));
        // Only a counted callable has a reference the call can take over.
        const data = p.f.store.stmtRow(p.f.store.getCFStmt(call).assign_call_erased.data);
        try testing.expectEqual(captured == .str, data.reuse_closure);
    }
}

test "a callable a callee takes over is built in the frame" {
    var p = try PackFixture.init();
    defer p.deinit();
    // once(f) = f() with f dying at the call.
    const param = try p.f.fnLocal();
    const once_result = try p.f.local(.u64);
    const once = try p.f.proc(&.{param}, try p.transferringCall(param, once_result, try p.f.ret(once_result)));
    const result = try p.f.local(.u64);
    const pack = try p.pack(null, try p.f.call(once, &.{p.callable}, result, try p.f.ret(result)));
    _ = try p.f.proc(&.{}, pack);
    try testing.expectEqual(@as(usize, 1), try p.frames());
    try testing.expectEqual(@as(u64, 1), p.f.mask(once));
    try testing.expectEqual(LIR.PackPlacement.counted_frame, p.packData(pack).placement);
}

test "a callable captured by a callable built in the frame is built there too, unless the outer one escapes" {
    for ([_]bool{ false, true }) |outer_escapes| {
        var p = try PackFixture.init();
        defer p.deinit();
        const outer_layout = try p.f.layouts.putStructFields(&.{.{ .index = 0, .layout = p.f.erased }});

        // The outer procedure loads its capture and calls field 0.
        const capture_ptr = try p.f.local(.opaque_ptr);
        const self_ref = try p.f.fnLocal();
        const loaded = try p.f.local(outer_layout);
        const field = try p.f.fnLocal();
        const field_result = try p.f.local(.u64);
        const call_field = try p.f.erasedCall(field, &.{}, field_result, false, try p.f.ret(field_result));
        const read = try p.f.stmt(.{ .assign_ref = .{ .target = field, .op = LIR.RefOp.field(loaded, 0), .next = call_field } });
        const outer_worker = try p.f.proc(&.{ capture_ptr, self_ref }, try p.f.stmt(.{ .assign_low_level = .{
            .target = loaded,
            .op = .erased_capture_load_borrowed,
            .rc_effect = try p.f.store.addRcEffect(LIR.LowLevel.erased_capture_load_borrowed.rcEffect()),
            .args = try p.f.store.addLocalSpan(&.{ capture_ptr, self_ref }),
            .next = read,
        } }));
        {
            const spec = p.f.store.getProcSpecPtr(outer_worker);
            spec.erased_capture_arg = .some(capture_ptr);
            spec.erased_reuse_arg = .some(self_ref);
            spec.abi = .erased_callable;
        }

        const record = try p.f.local(outer_layout);
        const outer = try p.f.fnLocal();
        const result = try p.f.local(.u64);
        const callee = if (outer_escapes) p.escapes else p.keeps;
        const outer_pack = try p.f.stmt(.{ .assign_packed_erased_fn = .{
            .target = outer,
            .data = try p.f.store.addStmtRow(LIR.PackedErasedFnData, .{
                .proc = outer_worker,
                .capture = .some(record),
                .capture_layout = .some(outer_layout),
                .on_drop = .{ .rc_helper = .{ .op = .decref, .layout_idx = outer_layout } },
            }),
            .next = try p.f.call(callee, &.{outer}, result, try p.f.ret(result)),
        } });
        const build = try p.f.stmt(.{ .assign_struct = .{ .target = record, .fields = try p.f.store.addLocalSpan(&.{p.callable}), .next = outer_pack } });
        const inner_pack = try p.pack(null, build);
        _ = try p.f.proc(&.{}, inner_pack);
        const expected: LIR.PackPlacement = if (outer_escapes) .heap else .counted_frame;
        try testing.expectEqual(@as(usize, if (outer_escapes) 0 else 2), try p.frames());
        try testing.expectEqual(expected, p.packData(inner_pack).placement);
        try testing.expectEqual(expected, p.packData(outer_pack).placement);
    }
}

test "a callable a variable holds is built in the frame unless control reaches its packing again" {
    for ([_]bool{ false, true }) |in_loop| {
        for ([_]layout_mod.Idx{ .str, .u64 }) |captured| {
            var p = try PackFixture.initCapturing(captured);
            defer p.deinit();
            // The variable starts out holding a parameter, so an uncounted
            // callable cannot drop the variable's releases.
            const initial = try p.f.fnLocal();
            const variable = try p.f.fnLocal();
            const cond = try p.f.local(.u8);
            const result = try p.f.local(.u64);
            const join_id: LIR.JoinPointId = @fromBackingInt(0);
            const again = if (in_loop) try p.f.stmt(.{ .jump = .{ .target = join_id } }) else try p.f.ret(result);
            const release = try p.f.release(variable, again);
            const call = try p.f.erasedCall(variable, &.{}, result, false, release);
            const assign = try p.f.stmt(.{ .set_local = .{ .target = variable, .value = p.callable, .mode = .replace_existing, .next = call } });
            const pack = try p.pack(null, assign);
            const branches = try p.f.store.addCFSwitchBranches(&.{.{ .value = 0, .body = pack }});
            const body = try p.f.stmt(.{ .switch_stmt = .{ .cond = cond, .branches = branches, .default_branch = try p.f.ret(result) } });
            const join = try p.f.stmt(.{ .join = .{
                .id = join_id,
                .params = .empty(),
                .body = body,
                .remainder = try p.f.stmt(.{ .jump = .{ .target = join_id } }),
            } });
            const start = try p.f.stmt(.{ .set_local = .{ .target = variable, .value = initial, .mode = .initialize_join_param, .next = join } });
            const proc = try p.f.proc(&.{ initial, cond }, start);
            const join_points = try p.f.store.addJoinPointSpan(&.{.{ .id = join_id, .params = .empty(), .body = body }});
            p.f.store.getProcSpecPtr(proc).join_points = join_points;
            try testing.expectEqual(@as(usize, @intFromBool(!in_loop)), try p.frames());
            const placement: LIR.PackPlacement = if (in_loop) .heap else if (captured == .str) .counted_frame else .frame;
            try testing.expectEqual(placement, p.packData(pack).placement);
            try testing.expectEqual(release, p.f.store.getCFStmt(call).assign_call_erased.next);
        }
    }
}

test "a dynamic closure passed only to a keeping parameter gets frame storage sized by its capture record" {
    for ([_]LIR.DynStorage{ .frame, .param }) |capture_storage| {
        var p = try PackFixture.initCapturing(.u64);
        defer p.deinit();
        const dynamic = try p.f.layouts.dynamicLayout();
        const desc = try p.f.local(.opaque_ptr);
        const record = try p.f.store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = capture_storage } });
        const result = try p.f.local(.u64);
        const call = try p.f.call(p.keeps, &.{p.callable}, result, try p.f.ret(result));
        const closure = try p.f.store.addDynStmt(p.callable, .{ .closure = .{ .proc = p.worker, .capture = record } }, call, .test_fixture);
        const proc = try p.f.proc(&.{ desc, record }, closure);
        const packer_frame_locals = try p.f.store.addLocalSpan(&.{ desc, record, p.callable, result });
        p.f.store.getProcSpecPtr(proc).frame_locals = packer_frame_locals;
        const frame = capture_storage == .frame;
        try testing.expectEqual(@as(usize, @intFromBool(frame)), try p.frames());
        const op = p.f.store.stmtRow(p.f.store.getCFStmt(closure).dyn.data).closure;
        if (!frame) {
            try testing.expect(op.frame == null);
            continue;
        }
        const storage = op.frame.?;
        try testing.expectEqual(LIR.DynLocal{ .desc = desc, .storage = .frame_callable }, p.f.store.localDyn(storage).?);
        const frame_locals = p.f.store.getLocalSpan(p.f.store.getProcSpecImmediate(proc).frame_locals);
        try testing.expectEqual(storage, GuardedList.at(frame_locals, frame_locals.len - 1));
    }
}

test "a dynamic closure built in the frame keeps its retains, releases and transfers, and releases a repacked allocation" {
    for ([_]bool{ false, true }) |repacks| {
        var p = try PackFixture.initCapturing(.u64);
        defer p.deinit();
        const dynamic = try p.f.layouts.dynamicLayout();
        const desc = try p.f.local(.opaque_ptr);
        const record = try p.f.store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .frame } });
        const reuse = try p.f.fnLocal();
        const result = try p.f.local(.u64);
        const call = try p.transferringCall(p.callable, result, try p.f.release(p.callable, try p.f.ret(result)));
        const closure = try p.f.store.addDynStmt(p.callable, .{ .closure = .{
            .proc = p.worker,
            .capture = record,
            .reuse = if (repacks) reuse else null,
        } }, call, .test_fixture);
        const proc = try p.f.proc(&.{ desc, record, reuse }, closure);
        const packer_frame_locals = try p.f.store.addLocalSpan(&.{ desc, record, p.callable, result });
        p.f.store.getProcSpecPtr(proc).frame_locals = packer_frame_locals;
        try testing.expectEqual(@as(usize, 1), try p.frames());
        const op = p.f.store.stmtRow(p.f.store.getCFStmt(closure).dyn.data).closure;
        try testing.expect(op.frame != null and op.reuse == null);
        const next = p.f.store.getCFStmt(closure).dyn.next;
        if (repacks) {
            const release = p.f.store.getCFStmt(next).decref;
            try testing.expectEqual(reuse, release.value);
            try testing.expectEqual(call, release.next);
        } else try testing.expectEqual(call, next);
        // Only the descriptor says whether the captures hold
        // reference-counted data, so everything ARC placed stands.
        const erased_call = p.f.store.getCFStmt(call).assign_call_erased;
        try testing.expect(p.f.store.stmtRow(erased_call.data).reuse_closure);
        const after = p.f.store.getCFStmt(erased_call.next);
        try testing.expect(after == .decref and after.decref.value == p.callable);
    }
}
