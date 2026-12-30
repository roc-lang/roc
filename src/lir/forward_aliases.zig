//! Gives each refcounted value one name.
//!
//! Lowering binds a local for every variable and every read of one, so
//! `w = s` followed by `step(w)` reaches ARC as a chain of aliases of `s`. ARC
//! decides ownership per local: when a call consumes one name and a later path
//! reads another, it must see that the two are one value to let the call hand
//! it back, and nothing but the alias itself says so. Reading the value through
//! its first name everywhere leaves nothing to rediscover, and leaves ARC and
//! code generation fewer statements.
//!
//! An alias is forwarded when it and its source each have one definition, or
//! the source is a parameter nothing writes. Every read of the alias then
//! follows that definition of the source, and nothing gives either another
//! value in between. A join parameter is written on every edge into its join,
//! so an alias of one is a snapshot: it is forwarded only when nothing reads
//! it after a write of the parameter, and only where the parameter has another
//! name or read for ARC to tell apart from it. A parameter only one
//! statement ever gives a value, as when one path enters its join or a loop
//! hands it on unchanged, merges nothing: it is no parameter but that
//! statement's definition, and an alias if the statement moves another value
//! in. A record built of nothing but every field of another record, as
//! `{ a: s.a, b: s.b }` is of `s`, is an alias of that record.
//! Last, what was read out of a record for a call that can fail is read
//! again wherever else it is used (`own_reads.zig`). Runs in every mode, after
//! `ScopedGvn` where that runs, which leaves join parameters' aliases alone.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const LocalWrites = @import("LocalWrites.zig");
const OwnReads = @import("own_reads.zig").OwnReads;
const UseOrder = @import("use_order.zig").UseOrder;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

/// Forward the aliases of refcounted values in every procedure that may be
/// rewritten.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store) Allocator.Error!void {
    var scratch = BodyClone.AnalysisScratch.init(allocator);
    defer scratch.deinit();
    const writes = try allocator.alloc(Writes, store.localCount());
    defer allocator.free(writes);
    @memset(writes, .none);
    const definitions = try allocator.alloc(collections.OptionalU32, store.localCount());
    defer allocator.free(definitions);
    @memset(definitions, .none);
    var pass = Pass{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .writes = writes,
        .definitions = definitions,
        .snapshot_reads = .init(allocator),
        .param_writes = .init(allocator),
        .sources = .init(allocator),
        .deleted = .init(allocator),
        .parts = .init(allocator),
        .unread = .init(allocator),
        .undefined_locals = .init(allocator),
        .own_reads = .init(allocator, store, layouts),
    };
    defer pass.deinit();
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        const body = BodyClone.editableProcBody(store, proc_id) orelse continue;
        try pass.runProc(proc_id, body, &scratch);
    }
}

/// What a procedure writes to one of its locals.
const Writes = enum(u8) {
    none,
    /// One statement defines it.
    once,
    /// It is a join parameter, or more than one statement defines it.
    again,
    /// Something writes into storage it already has, or a read of it names the
    /// local itself rather than its value.
    pinned,
};

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    /// By local id.
    writes: []Writes,
    /// The last statement noted that reads a field or another local into each
    /// local, by local id.
    definitions: []collections.OptionalU32,
    stmts: std.ArrayList(CFStmtId) = .empty,
    /// The alias definitions of the current procedure.
    aliases: std.ArrayList(CFStmtId) = .empty,
    /// Those whose source is written more than once.
    snapshots: std.ArrayList(CFStmtId) = .empty,
    /// How often each such source is read.
    snapshot_reads: collections.DenseMap(LocalId, u32),
    /// The current procedure's reads of refcounted fields and the statements
    /// that build a refcounted record, and its direct calls and the operations that take an
    /// argument.
    stored_parts: std.ArrayList(CFStmtId) = .empty,
    consumers: std.ArrayList(CFStmtId) = .empty,
    /// The reads of a whole tag payload that holds more than one counted value.
    payload_reads: std.ArrayList(CFStmtId) = .empty,
    own_reads: OwnReads,
    /// The joins of the current procedure.
    joins: std.ArrayList(CFStmtId) = .empty,
    /// What gives each of their parameters its value.
    param_writes: collections.DenseMap(LocalId, ParamWrite),
    /// Each forwarded alias's source.
    sources: collections.DenseMap(LocalId, LocalId),
    /// Each forwarded alias's definition, and the statement after it.
    deleted: collections.DenseMap(CFStmtId, CFStmtId),
    /// The definitions of the current procedure `holds` looks through, once
    /// `has_parts` is set.
    parts: collections.DenseMap(LocalId, CFStmtId),
    has_parts: bool = false,
    /// The writes that store in a join parameter what it holds.
    handed_on: std.ArrayList(CFStmtId) = .empty,
    /// How often each value only such a write may have read is still read.
    unread: collections.DenseMap(LocalId, u32),
    /// The current procedure's locals whose one definition was dropped.
    undefined_locals: collections.DenseMap(LocalId, void),
    operands: std.ArrayList(LocalId) = .empty,

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.aliases.deinit(self.allocator);
        self.snapshots.deinit(self.allocator);
        self.snapshot_reads.deinit();
        self.stored_parts.deinit(self.allocator);
        self.consumers.deinit(self.allocator);
        self.payload_reads.deinit(self.allocator);
        self.own_reads.deinit();
        self.joins.deinit(self.allocator);
        self.param_writes.deinit();
        self.sources.deinit();
        self.deleted.deinit();
        self.parts.deinit();
        self.handed_on.deinit(self.allocator);
        self.unread.deinit();
        self.undefined_locals.deinit();
        self.operands.deinit(self.allocator);
    }

    fn runProc(self: *Pass, proc_id: LIR.LirProcSpecId, body: CFStmtId, scratch: *BodyClone.AnalysisScratch) Allocator.Error!void {
        const store = self.store;
        self.stmts.clearRetainingCapacity();
        self.aliases.clearRetainingCapacity();
        self.joins.clearRetainingCapacity();
        self.stored_parts.clearRetainingCapacity();
        self.consumers.clearRetainingCapacity();
        self.payload_reads.clearRetainingCapacity();
        var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, scratch);
        defer walk.deinit();
        const join_points = store.getJoinPointSpan(store.getProcSpecImmediate(proc_id).join_points);
        for (0..join_points.len) |index| try walk.work.append(walk.allocator, GuardedList.at(join_points, index).body);
        while (try walk.next()) |stmt_id| {
            try self.stmts.append(self.allocator, stmt_id);
            try self.note(stmt_id);
        }
        self.sources.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();
        self.handed_on.clearRetainingCapacity();
        self.undefined_locals.clearRetainingCapacity();
        self.has_parts = false;
        try self.nameWholeCopies(proc_id);
        try self.defineParams(proc_id);
        self.snapshots.clearRetainingCapacity();
        for (self.aliases.items) |stmt_id| {
            const alias = store.getCFStmtImmediate(stmt_id).assign_ref;
            if (self.writes[@backingInt(alias.target)] != .once) continue;
            switch (self.writes[@backingInt(alias.op.source)]) {
                .none, .once => try self.forward(stmt_id),
                .again => try self.snapshots.append(self.allocator, stmt_id),
                .pinned => {},
            }
        }
        try self.dropUnread();
        try self.rewrite(proc_id);
        try self.forwardSnapshots(proc_id);
        try self.readAtUses(proc_id);
        try self.dropFrameLocals(proc_id);
    }

    /// Take the locals nothing defines or reads any more out of the
    /// procedure's frame, where each would cost ARC a row and code generation
    /// a stack slot.
    fn dropFrameLocals(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        if (self.undefined_locals.count() == 0) return;
        self.operands.clearRetainingCapacity();
        const frame = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).frame_locals);
        for (0..frame.len) |index| {
            const local = GuardedList.at(frame, index);
            if (!self.undefined_locals.contains(local)) try self.operands.append(self.allocator, local);
        }
        const span = try self.store.addLocalSpan(self.operands.items);
        self.store.getProcSpecPtr(proc_id).frame_locals = span;
    }

    /// Let each use of what was read out of a record for a call read it itself
    /// (`own_reads.zig`).
    fn readAtUses(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        var kept_parts: usize = 0;
        for (self.stored_parts.items) |stmt_id| {
            if (self.writes[@backingInt(BodyClone.writtenLocal(self.store.getCFStmtImmediate(stmt_id).*).?)] != .once) continue;
            self.stored_parts.items[kept_parts] = stmt_id;
            kept_parts += 1;
        }
        self.stored_parts.shrinkRetainingCapacity(kept_parts);
        try self.own_reads.run(proc_id, self.stored_parts.items, self.consumers.items, self.payload_reads.items, self.stmts.items);
        if (self.own_reads.dead.items.len == 0) return;
        self.sources.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();
        for (self.own_reads.dead.items) |stmt_id| try self.deleted.put(stmt_id, BodyClone.linearNextOrNull(self.store.getCFStmtImmediate(stmt_id).*).?);
        try self.stmts.appendSlice(self.allocator, self.own_reads.moved.items);
        try self.rewrite(proc_id);
        // A read made later instead still defines what it reads.
        for (self.own_reads.late_reads.items) |read| {
            const target = self.store.getCFStmtImmediate(read).assign_ref.target;
            if (!self.own_reads.is_chosen.contains(target)) _ = self.undefined_locals.remove(target);
        }
    }

    /// Make each record built of every field of another one an alias of it.
    fn nameWholeCopies(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        const store = self.store;
        var order: ?UseOrder = null;
        defer if (order) |*built| built.deinit();
        var kept_parts: usize = 0;
        for (self.stored_parts.items) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .assign_struct and self.writes[@backingInt(stmt.assign_struct.target)] == .once) {
                const build = stmt.assign_struct;
                if (self.copiedRecord(build.target, build.fields)) |record| {
                    if (try self.holdsStill(&order, proc_id, record, build.fields)) {
                        try store.replaceCFStmt(stmt_id, .{ .assign_ref = .{
                            .target = build.target,
                            .op = LIR.RefOp.local(record),
                            .next = build.next,
                        } }, store.stmtOrigin(stmt_id));
                        self.definitions[@backingInt(build.target)] = .some(@backingInt(stmt_id));
                        try self.aliases.append(self.allocator, stmt_id);
                        continue;
                    }
                }
            }
            self.stored_parts.items[kept_parts] = stmt_id;
            kept_parts += 1;
        }
        self.stored_parts.shrinkRetainingCapacity(kept_parts);
    }

    /// The record of the same shape as `target` that each of `fields` was read
    /// out of at its own place.
    fn copiedRecord(self: *const Pass, target: LocalId, fields: LIR.LocalSpan) ?LocalId {
        const locals = self.store.getLocalSpan(fields);
        var record: ?LocalId = null;
        for (0..locals.len) |index| {
            const field = GuardedList.at(locals, index);
            if (self.layouts.getLayout(self.store.getLocal(field).layout_idx).tag == .zst) continue;
            const read = self.fieldRead(field) orelse return null;
            if (read.index != index) return null;
            const source = self.firstName(read.source);
            if (record) |found| {
                if (!self.isSamePlace(found, source)) return null;
            } else {
                if (!self.oneValue(target, source) or self.writes[@backingInt(source)] == .pinned) return null;
                record = source;
            }
        }
        return record;
    }

    /// The read of a field that gives `local` its one value, through names.
    fn fieldRead(self: *const Pass, local: LocalId) ?LIR.RefOp {
        const name = self.firstName(local);
        if (self.writes[@backingInt(name)] != .once) return null;
        const definition = self.definitions[@backingInt(name)].get() orelse return null;
        const read = self.store.getCFStmtImmediate(@fromBackingInt(definition)).assign_ref;
        return if (read.op.kind == .field) read.op else null;
    }

    /// The local `local` is an alias of, through every alias with one
    /// definition.
    fn firstName(self: *const Pass, local: LocalId) LocalId {
        var name = local;
        while (self.writes[@backingInt(name)] == .once) {
            const definition = self.definitions[@backingInt(name)].get() orelse break;
            const read = self.store.getCFStmtImmediate(@fromBackingInt(definition)).assign_ref;
            if (read.op.kind != .local or read.op.source == local) break;
            name = read.op.source;
        }
        return name;
    }

    /// Whether two records are the same local, or the same field of what is. A
    /// local written more than once may not have held the same record for both
    /// reads.
    fn isSamePlace(self: *const Pass, a: LocalId, b: LocalId) bool {
        var left = a;
        var right = b;
        while (left != right) {
            const left_read = self.fieldRead(left) orelse return false;
            const right_read = self.fieldRead(right) orelse return false;
            if (left_read.index != right_read.index) return false;
            left = self.firstName(left_read.source);
            right = self.firstName(right_read.source);
            if (left == right) return self.writes[@backingInt(left)] == .once or self.writes[@backingInt(left)] == .none;
        }
        return true;
    }

    /// Whether `record`, which each of `fields` was read out of, cannot have
    /// been given another value by the time those are stored: nothing on the
    /// way from it to one of them is used after such a write.
    fn holdsStill(self: *Pass, order: *?UseOrder, proc_id: LIR.LirProcSpecId, record: LocalId, fields: LIR.LocalSpan) Allocator.Error!bool {
        if (self.writes[@backingInt(record)] != .again) return true;
        if (order.* == null) order.* = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
        const uses = &order.*.?;
        const locals = self.store.getLocalSpan(fields);
        for (uses.topology.defs_of.row(record)) |write| {
            for (0..locals.len) |index| {
                var name = GuardedList.at(locals, index);
                while (name != record) {
                    if (try uses.usesAfter(write, name)) return false;
                    const definition = self.definitions[@backingInt(name)].get() orelse break;
                    name = self.store.getCFStmtImmediate(@fromBackingInt(definition)).assign_ref.op.source;
                }
            }
        }
        return true;
    }

    /// Take each parameter only one statement gives a value off its join, or
    /// only the procedure's caller. An entry that does not write it hands on
    /// what it holds, and so does one that writes an alias of it, so every read
    /// of it follows that statement.
    fn defineParams(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        const store = self.store;
        if (self.joins.items.len == 0) return;
        self.param_writes.clearRetainingCapacity();
        for (self.joins.items) |join_stmt| {
            const params = store.getLocalSpan(store.getCFStmtImmediate(join_stmt).join.params);
            for (0..params.len) |index| {
                const param = GuardedList.at(params, index);
                if (self.writes[@backingInt(param)] == .pinned or store.getLocal(param).dyn != null) continue;
                const entry = try self.param_writes.getOrPut(param);
                // A parameter of two joins has a value on two ways.
                entry.value_ptr.* = if (entry.found_existing) .many else .unwritten;
            }
        }
        if (self.param_writes.count() == 0) return;
        const args = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
        for (0..args.len) |index| {
            if (self.param_writes.getPtr(GuardedList.at(args, index))) |param| param.* = if (param.* == .unwritten) .caller else .many;
        }
        for (self.aliases.items) |stmt_id| {
            const alias = store.getCFStmtImmediate(stmt_id).assign_ref;
            if (self.writes[@backingInt(alias.target)] == .once) try self.sources.put(alias.target, alias.op.source);
        }
        for (self.stmts.items) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* == .join) continue;
            if (stmt.* == .set_local) {
                const write = stmt.set_local;
                if (self.param_writes.contains(write.target) and try self.holds(write.value, write.target)) {
                    try self.handed_on.append(self.allocator, stmt_id);
                    continue;
                }
            }
            var writer = ParamWriter{ .pass = self, .stmt = stmt_id };
            BodyClone.forEachStmtDef(store, stmt.*, &writer, ParamWriter.note);
        }
        self.sources.clearRetainingCapacity();
        for (self.handed_on.items) |stmt_id| {
            const write = store.getCFStmtImmediate(stmt_id).set_local;
            switch (self.param_writes.get(write.target).?) {
                .by, .caller => try self.deleted.put(stmt_id, write.next),
                .unwritten, .many => {},
            }
        }
        for (self.joins.items) |join_stmt| {
            var stmt = store.getCFStmt(join_stmt);
            self.operands.clearRetainingCapacity();
            const params = store.getLocalSpan(stmt.join.params);
            for (0..params.len) |index| {
                const param = GuardedList.at(params, index);
                const written = self.param_writes.get(param) orelse ParamWrite.many;
                switch (written) {
                    .by => |definition| try self.defineOnce(param, definition),
                    .caller => self.writes[@backingInt(param)] = .none,
                    .unwritten, .many => try self.operands.append(self.allocator, param),
                }
            }
            if (self.operands.items.len == params.len) continue;
            stmt.join.params = try store.addLocalSpan(self.operands.items);
            try store.replaceCFStmt(join_stmt, stmt, store.stmtOrigin(join_stmt));
            const points = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
            for (0..points.len) |index| {
                const point = GuardedList.atPtr(points, index);
                if (point.id == stmt.join.id) point.params = stmt.join.params;
            }
        }
    }

    /// Drop the reads and records that only the writes in `handed_on` read, so
    /// that nothing holds what those would have read.
    fn dropUnread(self: *Pass) Allocator.Error!void {
        if (!self.has_parts or self.handed_on.items.len == 0) return;
        self.unread.clearRetainingCapacity();
        self.operands.clearRetainingCapacity();
        for (self.handed_on.items) |stmt_id| {
            if (self.deleted.contains(stmt_id)) try self.noteUnread(self.store.getCFStmtImmediate(stmt_id).set_local.value);
        }
        var noted: usize = 0;
        while (noted < self.operands.items.len) : (noted += 1) {
            const definition = self.store.getCFStmtImmediate(self.parts.get(self.operands.items[noted]).?);
            if (definition.* == .assign_ref) {
                try self.noteUnread(definition.assign_ref.op.source);
                continue;
            }
            const fields = self.store.getLocalSpan(definition.assign_struct.fields);
            for (0..fields.len) |index| try self.noteUnread(GuardedList.at(fields, index));
        }
        if (self.operands.items.len == 0) return;
        for (self.stmts.items) |stmt_id| {
            if (!self.deleted.contains(stmt_id)) BodyClone.forEachStmtRead(self.store, self.store.getCFStmtImmediate(stmt_id).*, self, countRead);
        }
        // Deleting a value's definition can leave what it reads unread in turn.
        const DropReads = struct {
            pass: *Pass,

            fn note(reads: *@This(), local: LocalId) Allocator.Error!void {
                const name = reads.pass.named(local);
                const count = reads.pass.unread.getPtr(name) orelse return;
                count.* -= 1;
                if (count.* == 0) try reads.pass.operands.append(reads.pass.allocator, name);
            }
        };
        var unread_count: usize = 0;
        for (self.operands.items) |local| {
            if (self.unread.get(local).? != 0) continue;
            self.operands.items[unread_count] = local;
            unread_count += 1;
        }
        self.operands.shrinkRetainingCapacity(unread_count);
        while (self.operands.pop()) |local| {
            const definition = self.parts.get(local).?;
            if (self.deleted.contains(definition)) continue;
            const stmt = self.store.getCFStmtImmediate(definition).*;
            try self.deleted.put(definition, BodyClone.linearNext(stmt));
            var reads = DropReads{ .pass = self };
            try BodyClone.tryForEachStmtRead(self.store, stmt, &reads, DropReads.note);
        }
    }

    fn noteUnread(self: *Pass, local: LocalId) Allocator.Error!void {
        const name = self.named(local);
        if (!self.parts.contains(name)) return;
        const entry = try self.unread.getOrPut(name);
        if (entry.found_existing) return;
        entry.value_ptr.* = 0;
        try self.operands.append(self.allocator, name);
    }

    fn countRead(self: *Pass, local: LocalId) void {
        if (self.unread.getPtr(self.named(local))) |count| count.* += 1;
    }

    /// Whether `value` names what `param` holds, as an alias of it or a field
    /// it was stored in. Aliases are in `sources`.
    fn holds(self: *Pass, value: LocalId, param: LocalId) Allocator.Error!bool {
        var name = self.named(value);
        if (name == param) return true;
        if (!self.oneValue(name, param)) return false;
        if (!self.has_parts) try self.collectParts();
        // A value read out of a record it is stored in itself has no other
        // origin to find.
        for (0..self.parts.count()) |_| {
            const read = self.store.getCFStmtImmediate(self.parts.get(name) orelse return false);
            if (read.* != .assign_ref) return false;
            const build = self.store.getCFStmtImmediate(self.parts.get(self.named(read.assign_ref.op.source)) orelse return false);
            if (build.* != .assign_struct) return false;
            name = self.named(GuardedList.at(self.store.getLocalSpan(build.assign_struct.fields), read.assign_ref.op.index));
            if (name == param) return true;
        }
        return false;
    }

    /// Collect the one definition of each local that is read out of a field or
    /// built of fields.
    fn collectParts(self: *Pass) Allocator.Error!void {
        self.has_parts = true;
        self.parts.clearRetainingCapacity();
        for (self.stmts.items) |stmt_id| {
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            const target = switch (stmt.*) {
                .assign_ref => |read| if (read.op.kind == .field) read.target else continue,
                .assign_struct => |build| build.target,
                .init_uninitialized,
                .assign_literal,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_tag,
                .set_local,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                => continue,
            };
            if (self.writes[@backingInt(target)] == .once) try self.parts.put(target, stmt_id);
        }
    }

    /// `definition` is now the one statement that defines `param`.
    fn defineOnce(self: *Pass, param: LocalId, definition: CFStmtId) Allocator.Error!void {
        const store = self.store;
        self.writes[@backingInt(param)] = .once;
        const stmt = store.getCFStmt(definition);
        if (stmt != .set_local) return;
        const write = stmt.set_local;
        try store.replaceCFStmt(definition, .{ .assign_ref = .{
            .target = param,
            .op = LIR.RefOp.local(write.value),
            .next = write.next,
        } }, store.stmtOrigin(definition));
        if (self.oneValue(param, write.value)) try self.aliases.append(self.allocator, definition);
    }

    /// What gives a parameter of a join its value.
    const ParamWrite = union(enum) {
        unwritten,
        by: CFStmtId,
        /// It is a parameter of the procedure as well, and nothing in the
        /// procedure gives it another value.
        caller,
        many,
    };

    const ParamWriter = struct {
        pass: *Pass,
        stmt: CFStmtId,

        fn note(self: *ParamWriter, local: LocalId) void {
            const param = self.pass.param_writes.getPtr(local) orelse return;
            param.* = if (param.* == .unwritten) .{ .by = self.stmt } else .many;
        }
    };

    fn forward(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        const alias = self.store.getCFStmtImmediate(stmt_id).assign_ref;
        try self.sources.put(alias.target, alias.op.source);
        try self.deleted.put(stmt_id, alias.next);
    }

    /// Forward each snapshot of a local written more than once that nothing
    /// reads after such a write.
    fn forwardSnapshots(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        const store = self.store;
        if (self.snapshots.items.len == 0) return;
        self.snapshot_reads.clearRetainingCapacity();
        for (self.snapshots.items) |stmt_id| try self.snapshot_reads.put(store.getCFStmtImmediate(stmt_id).assign_ref.op.source, 0);
        for (self.stmts.items) |stmt_id| {
            if (!self.deleted.contains(stmt_id)) BodyClone.forEachStmtRead(store, store.getCFStmtImmediate(stmt_id).*, self, countSnapshotRead);
        }
        self.sources.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();
        var order: ?UseOrder = null;
        defer if (order) |*built| built.deinit();
        for (self.snapshots.items) |stmt_id| {
            const alias = store.getCFStmtImmediate(stmt_id).assign_ref;
            if (self.snapshot_reads.get(alias.op.source).? < 2) continue;
            if (order == null) order = try UseOrder.initFromStore(self.allocator, store, proc_id);
            const reads = for (order.?.topology.defs_of.row(alias.op.source)) |write| {
                if (try order.?.usesAfter(write, alias.target)) break true;
            } else false;
            if (!reads) try self.forward(stmt_id);
        }
        try self.rewrite(proc_id);
    }

    fn countSnapshotRead(self: *Pass, local: LocalId) void {
        if (self.snapshot_reads.getPtr(local)) |count| count.* += 1;
    }

    /// Read every alias in `sources` through its source, and drop the
    /// definitions in `deleted`.
    fn rewrite(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        const store = self.store;
        if (self.deleted.count() == 0) return;
        for (self.stmts.items) |stmt_id| {
            if (self.deleted.contains(stmt_id)) {
                // A dropped move into a join parameter leaves what gives the
                // parameter its value. Any other local a dropped statement
                // writes has no other definition.
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* != .set_local) try self.undefined_locals.put(BodyClone.writtenLocal(stmt.*).?, {});
                continue;
            }
            try self.rewriteReads(stmt_id);
            BodyClone.redirectSuccessors(store, stmt_id, self, kept);
        }
        const proc = store.getProcSpecPtr(proc_id);
        proc.body = .some(self.kept(proc.body.get().?));
        const bodies = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
        for (0..bodies.len) |index| {
            const join_point = GuardedList.atPtr(bodies, index);
            join_point.body = self.kept(join_point.body);
        }
    }

    fn note(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const stmt = store.getCFStmtImmediate(stmt_id);
        if (stmt.* == .join or stmt.* == .set_local) {
            BodyClone.forEachStmtDef(store, stmt.*, self, writeAgain);
        } else if (LocalWrites.reusesStorage(stmt.*)) {
            BodyClone.forEachStmtDef(store, stmt.*, self, pin);
        } else {
            BodyClone.forEachStmtDef(store, stmt.*, self, define);
        }
        switch (stmt.*) {
            .assign_ref => |assign| if (assign.extra == .none) switch (assign.op.kind) {
                .local, .field => self.definitions[@backingInt(assign.target)] = .some(@backingInt(stmt_id)),
                .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => {},
            },
            .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .set_local, .store_struct, .store_tag, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
        }
        switch (stmt.*) {
            .assign_ref => |assign| if (assign.extra == .none) switch (assign.op.kind) {
                .local => if (self.oneValue(assign.target, assign.op.source)) try self.aliases.append(self.allocator, stmt_id),
                .field => if (self.isCounted(assign.target)) try self.stored_parts.append(self.allocator, stmt_id),
                .tag_payload_struct => if (self.layouts.ownershipSlotCount(store.getLocal(assign.target).layout_idx) > 1) try self.payload_reads.append(self.allocator, stmt_id),
                .discriminant, .tag_payload, .list_reinterpret, .nominal => {},
            },
            .assign_struct => |build| if (self.isCounted(build.target)) try self.stored_parts.append(self.allocator, stmt_id),
            .assign_call => try self.consumers.append(self.allocator, stmt_id),
            .assign_low_level => |assign| if (store.stmtRow(assign.rc_effect).consume_args != 0) try self.consumers.append(self.allocator, stmt_id),
            inline .store_struct, .store_tag => |write| self.pin(write.dest),
            .switch_initialized_payload => |payload| self.pin(payload.payload),
            .join => |join| {
                try self.joins.append(self.allocator, stmt_id);
                const extra = store.stmtRowOrDefault(join.extra);
                self.pinSpan(extra.retained);
                self.pinSpan(extra.maybe_uninitialized_params);
                self.pinSpan(extra.maybe_uninitialized_conditions);
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }

    fn define(self: *Pass, local: LocalId) void {
        const writes = &self.writes[@backingInt(local)];
        writes.* = switch (writes.*) {
            .none => .once,
            .once, .again => .again,
            .pinned => .pinned,
        };
    }

    fn writeAgain(self: *Pass, local: LocalId) void {
        const writes = &self.writes[@backingInt(local)];
        if (writes.* != .pinned) writes.* = .again;
    }

    fn pin(self: *Pass, local: LocalId) void {
        self.writes[@backingInt(local)] = .pinned;
    }

    fn pinSpan(self: *Pass, span: LIR.LocalSpan) void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| self.pin(GuardedList.at(locals, index));
    }

    /// Whether both locals hold a refcounted value of one static shape.
    fn oneValue(self: *const Pass, target: LocalId, source: LocalId) bool {
        const left = self.store.getLocal(target);
        const right = self.store.getLocal(source);
        return left.layout_idx == right.layout_idx and left.product == right.product and right.dyn == null and self.isCounted(target);
    }

    fn isCounted(self: *const Pass, local: LocalId) bool {
        const value = self.store.getLocal(local);
        return value.dyn == null and self.layouts.layoutContainsRefcounted(self.layouts.getLayout(value.layout_idx));
    }

    /// The first statement at or after `id` that is not a forwarded alias's
    /// definition.
    fn kept(self: *Pass, id: CFStmtId) CFStmtId {
        var current = id;
        while (self.deleted.get(current)) |next| current = next;
        return current;
    }

    /// The local a read of `local` reads.
    fn named(self: *Pass, local: LocalId) LocalId {
        var root = local;
        while (self.sources.get(root)) |source| root = source;
        // Every alias on the way names the root directly from here on.
        var current = local;
        while (current != root) {
            const entry = self.sources.getPtr(current).?;
            current = entry.*;
            entry.* = root;
        }
        return root;
    }

    fn rewriteReads(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        try BodyClone.renameReads(self.allocator, self.store, stmt_id, self, named);
    }
};

const TestProgram = @import("test_program.zig");

test "every read of a value goes by its first name" {
    var program = try TestProgram.init();
    defer program.deinit();
    const given = try program.local(program.list);
    const len = try program.local(.u64);
    const measure = try program.proc(&.{given}, try program.lowLevel(len, .list_len, &.{given}, try program.ret(len)), .u64);

    const pair = try program.record(&.{ program.list, program.list });
    const s = try program.local(pair);
    const w = try program.local(pair);
    const part = try program.local(program.list);
    const named = try program.local(program.list);
    const result = try program.local(.u64);
    const caller = try program.proc(&.{s}, try program.alias(w, s, try program.field(part, w, 1, try program.alias(named, part, try program.call(result, measure, &.{named}, try program.ret(result))))), .u64);
    try run(std.testing.allocator, &program.store, &program.layouts);

    const start = program.bodyOf(caller);
    try program.expectField(start, part, s, 1);
    try std.testing.expectEqual(part, program.argument(try program.first(start, .assign_call), 0));
    // The other names have no definition left, and no place in the frame.
    for ([_]LocalId{ s, part, result }) |local| try std.testing.expect(program.isInFrame(caller, local));
    for ([_]LocalId{ w, named }) |local| try std.testing.expect(!program.isInFrame(caller, local));
}

test "a record built of every field of another is that record" {
    for ([_]bool{ true, false }) |is_whole| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.record(&.{ program.list, program.list });
        const given = try program.local(pair);
        const taken = try program.local(program.list);
        const callee = try program.proc(&.{given}, try program.field(taken, given, 0, try program.ret(taken)), program.list);

        const s = try program.local(pair);
        const a = try program.local(program.list);
        const b = try program.local(program.list);
        const again = try program.local(pair);
        const result = try program.local(program.list);
        // Swapping the fields makes another record.
        const second: u32 = if (is_whole) 1 else 0;
        const caller = try program.proc(&.{s}, try program.field(a, s, 0, try program.field(b, s, second, try program.build(again, &.{ a, b }, try program.call(result, callee, &.{again}, try program.ret(result))))), program.list);
        try run(std.testing.allocator, &program.store, &program.layouts);
        const passed = program.argument(try program.first(program.bodyOf(caller), .assign_call), 0);
        try std.testing.expectEqual(if (is_whole) s else again, passed);
    }
}

test "a name for a loop's value outlives a write of it only as its own value" {
    for ([_]bool{ false, true }) |reads_after_write| {
        var program = try TestProgram.init();
        defer program.deinit();
        const a = try program.local(program.list);
        const b = try program.local(program.list);
        const cond = try program.local(.u64);
        const cell = try program.local(program.list);
        const before = try program.local(program.list);
        const beside = try program.local(program.list);
        const pair = try program.record(&.{ program.list, program.list });
        const last = try program.local(pair);
        const one_len = try program.local(.u64);
        const other_len = try program.local(.u64);

        const leave = try program.build(last, &.{ cell, cell }, try program.ret(last));
        const jump = try program.jump(0);
        const written = if (reads_after_write)
            try program.set(cell, b, try program.lowLevel(other_len, .list_len, &.{before}, jump))
        else
            try program.lowLevel(other_len, .list_len, &.{before}, try program.set(cell, b, jump));
        const body = try program.alias(before, cell, try program.alias(beside, cell, try program.lowLevel(one_len, .list_len, &.{beside}, try program.branch(cond, leave, written))));
        const looping = try program.proc(&.{ a, b, cond }, try program.join(0, &.{cell}, body, try program.set(cell, a, try program.jump(0))), pair);
        try run(std.testing.allocator, &program.store, &program.layouts);

        // The length read in front of the write, or behind it, asks `before`
        // only where the loop's value is another one by then.
        var walk = try BodyClone.ReachableStmts.initWithAllocator(&program.store, program.bodyOf(looping), std.testing.allocator);
        defer walk.deinit();
        const asked = while (try walk.next()) |stmt_id| {
            const stmt = program.store.getCFStmt(stmt_id);
            if (stmt == .assign_low_level and stmt.assign_low_level.target == other_len) break GuardedList.at(program.store.getLocalSpan(stmt.assign_low_level.args), 0);
        } else return error.TestUnexpectedResult;
        try std.testing.expectEqual(if (reads_after_write) before else cell, asked);
    }
}
