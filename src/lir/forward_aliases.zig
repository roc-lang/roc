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
//! in. Last, each call given a field another call is given too gets its own
//! read of it (`call_field_reads.zig`). Runs in every mode, after
//! `ScopedGvn` where that runs, which leaves join parameters' aliases alone.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const CallFieldReads = @import("call_field_reads.zig").CallFieldReads;
const DynOps = core.DynOps;
const LocalWrites = @import("LocalWrites.zig");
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
    var pass = Pass{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .writes = writes,
        .snapshot_reads = .init(allocator),
        .param_writes = .init(allocator),
        .sources = .init(allocator),
        .deleted = .init(allocator),
        .parts = .init(allocator),
        .call_reads = .init(allocator),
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
    stmts: std.ArrayList(CFStmtId) = .empty,
    /// The alias definitions of the current procedure.
    aliases: std.ArrayList(CFStmtId) = .empty,
    /// Those whose source is written more than once.
    snapshots: std.ArrayList(CFStmtId) = .empty,
    /// How often each such source is read.
    snapshot_reads: collections.DenseMap(LocalId, u32),
    /// The current procedure's reads of refcounted fields, and its direct
    /// calls.
    field_reads: std.ArrayList(CFStmtId) = .empty,
    calls: std.ArrayList(CFStmtId) = .empty,
    call_reads: CallFieldReads,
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
    operands: std.ArrayList(LocalId) = .empty,

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.aliases.deinit(self.allocator);
        self.snapshots.deinit(self.allocator);
        self.snapshot_reads.deinit();
        self.field_reads.deinit(self.allocator);
        self.calls.deinit(self.allocator);
        self.call_reads.deinit();
        self.joins.deinit(self.allocator);
        self.param_writes.deinit();
        self.sources.deinit();
        self.deleted.deinit();
        self.parts.deinit();
        self.handed_on.deinit(self.allocator);
        self.operands.deinit(self.allocator);
    }

    fn runProc(self: *Pass, proc_id: LIR.LirProcSpecId, body: CFStmtId, scratch: *BodyClone.AnalysisScratch) Allocator.Error!void {
        const store = self.store;
        self.stmts.clearRetainingCapacity();
        self.aliases.clearRetainingCapacity();
        self.joins.clearRetainingCapacity();
        self.field_reads.clearRetainingCapacity();
        self.calls.clearRetainingCapacity();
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
        try self.rewrite(proc_id);
        try self.forwardSnapshots(proc_id);
        try self.readAtCalls(proc_id);
    }

    /// Give each call that shares a field read with another a read of its own
    /// (`call_field_reads.zig`).
    fn readAtCalls(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        var kept_reads: usize = 0;
        for (self.field_reads.items) |stmt_id| {
            if (self.writes[@backingInt(self.store.getCFStmtImmediate(stmt_id).assign_ref.target)] != .once) continue;
            self.field_reads.items[kept_reads] = stmt_id;
            kept_reads += 1;
        }
        self.field_reads.shrinkRetainingCapacity(kept_reads);
        try self.call_reads.run(self.store, self.layouts, proc_id, self.field_reads.items, self.calls.items);
        if (self.call_reads.dead.items.len == 0) return;
        self.sources.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();
        for (self.call_reads.dead.items) |read| try self.deleted.put(read, self.store.getCFStmtImmediate(read).assign_ref.next);
        try self.stmts.appendSlice(self.allocator, self.call_reads.moved.items);
        try self.rewrite(proc_id);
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
        self.handed_on.clearRetainingCapacity();
        self.has_parts = false;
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
            if (self.deleted.contains(stmt_id)) continue;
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
                .local => if (self.oneValue(assign.target, assign.op.source)) try self.aliases.append(self.allocator, stmt_id),
                .field => if (self.isCounted(assign.target)) try self.field_reads.append(self.allocator, stmt_id),
                .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => {},
            },
            .assign_call => try self.calls.append(self.allocator, stmt_id),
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
            .assign_low_level,
            .assign_list,
            .assign_struct,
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

    fn namedOperand(self: *Pass, local: LocalId) Allocator.Error!LocalId {
        return self.named(local);
    }

    fn namedSpan(self: *Pass, span: LIR.LocalSpan) Allocator.Error!LIR.LocalSpan {
        const locals = self.store.getLocalSpan(span);
        self.operands.clearRetainingCapacity();
        var changed = false;
        for (0..locals.len) |index| {
            const local = GuardedList.at(locals, index);
            const root = self.named(local);
            if (root != local) changed = true;
            try self.operands.append(self.allocator, root);
        }
        return if (changed) try self.store.addLocalSpan(self.operands.items) else span;
    }

    const ReadsAlias = struct {
        pass: *const Pass,
        found: bool = false,

        fn visit(self: *ReadsAlias, local: LocalId) void {
            if (self.pass.sources.contains(local)) self.found = true;
        }
    };

    fn rewriteReads(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        var stmt = store.getCFStmt(stmt_id);
        var reads = ReadsAlias{ .pass = self };
        BodyClone.forEachStmtRead(store, stmt, &reads, ReadsAlias.visit);
        if (!reads.found) return;
        switch (stmt) {
            .assign_ref => |*assign| assign.op.source = self.named(assign.op.source),
            inline .assign_call, .assign_low_level => |*assign| assign.args = try self.namedSpan(assign.args),
            .assign_list => |*assign| assign.elems = try self.namedSpan(assign.elems),
            inline .assign_struct, .store_struct => |*assign| assign.fields = try self.namedSpan(assign.fields),
            inline .assign_tag, .store_tag => |*assign| assign.payload = self.named(assign.payload.?),
            .assign_call_erased => |assign| {
                var call = store.stmtRow(assign.data);
                call.closure = self.named(call.closure);
                call.args = try self.namedSpan(call.args);
                if (call.reuse_source.get()) |source| call.reuse_source = .some(self.named(source));
                store.replaceStmtRow(assign.data, call);
            },
            .assign_packed_erased_fn => |assign| {
                var callable = store.stmtRow(assign.data);
                if (callable.capture.get()) |capture| callable.capture = .some(self.named(capture));
                if (callable.reuse.get()) |reuse| callable.reuse = .some(self.named(reuse));
                store.replaceStmtRow(assign.data, callable);
            },
            .dyn => |assign| store.replaceStmtRow(assign.data, try DynOps.remapOperands(store, store.stmtRow(assign.data), self, namedOperand)),
            inline .set_local, .ret => |*read| read.value = self.named(read.value),
            inline .debug, .expect_err => |*read| read.message = self.named(read.message),
            inline .str_match, .str_match_set => |*read| read.source = self.named(read.source),
            .crash => |*crash| crash.msg = .{ .local = self.named(crash.msg.local) },
            .expect,
            .switch_stmt,
            .switch_initialized_payload,
            .init_uninitialized,
            .assign_literal,
            .join,
            .jump,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            => unreachable, // these read no refcounted value by name
            .incref, .decref, .decref_if_initialized, .free => unreachable, // only ARC adds these, after this pass
        }
        store.getCFStmtPtr(stmt_id).* = stmt;
    }
};
