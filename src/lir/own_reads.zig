//! Lets each use of what was read out of a record read it itself.
//!
//! `if quick a(s.items) else b(s.items)` can reach ARC as one read of
//! `s.items` in front of both calls, and a second call that runs only after the
//! first failed can be given the same `{ items: s.items, count: s.count }`. A
//! read is either a look at a field or takes it out of its record, and what it
//! takes comes back at the switch on the result of the one call it was taken
//! for (design.md "Outcome-Conditioned Argument Restitution"). One read that
//! serves two calls can do neither for both, so it is a look, and the record it
//! lies in shares the list with each call. Reading the fields right before
//! each use gives each its own.
//!
//! That is done for a value that is a field of a record, or a record built of
//! such fields, when a call that can fail is given it, something else uses it
//! too, and the record it was read out of is used after the call. The fields
//! are read again only where that record cannot have changed since they were
//! first read: everything between only reads its fields, or does not touch it.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const UseOrder = @import("use_order.zig").UseOrder;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

/// The pass over one procedure after another.
pub const OwnReads = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    /// The one statement that defines each local read out of a field or built
    /// as a record, and what it was before anything was rewritten.
    definitions: collections.DenseMap(LocalId, Definition),
    /// The values every use reads itself, in the order they were chosen.
    chosen: std.AutoArrayHashMapUnmanaged(LocalId, void) = .empty,
    /// The record a field is read out of, and what holds it.
    holders: std.ArrayList(LocalId) = .empty,
    between: std.ArrayList(u32) = .empty,
    is_between: collections.DenseMap(u32, void),
    /// The statements that go in front of the use being rewritten.
    before: std.ArrayList(LIR.CFStmt) = .empty,
    added: std.ArrayList(LocalId) = .empty,
    /// The statements that define what nothing reads any more.
    dead: std.ArrayList(CFStmtId) = .empty,
    /// Statements this pass added that go on with the program.
    moved: std.ArrayList(CFStmtId) = .empty,

    const Definition = struct { stmt: CFStmtId, was: LIR.CFStmt };

    pub fn init(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store) OwnReads {
        return .{ .allocator = allocator, .store = store, .layouts = layouts, .definitions = .init(allocator), .is_between = .init(allocator) };
    }

    pub fn deinit(self: *OwnReads) void {
        self.definitions.deinit();
        self.chosen.deinit(self.allocator);
        self.holders.deinit(self.allocator);
        self.between.deinit(self.allocator);
        self.is_between.deinit();
        self.before.deinit(self.allocator);
        self.added.deinit(self.allocator);
        self.dead.deinit(self.allocator);
        self.moved.deinit(self.allocator);
    }

    /// Rewrite the uses in the procedure `proc_id`. `parts` are its reads of
    /// refcounted fields and its statements that build records, each the only
    /// definition of its target, and `calls` its direct calls. The definitions
    /// left without a use are in `dead` then, for the caller to drop, and the
    /// statements that take the place of rewritten ones in `moved`.
    pub fn run(self: *OwnReads, proc_id: LIR.LirProcSpecId, parts: []const CFStmtId, calls: []const CFStmtId) Allocator.Error!void {
        self.dead.clearRetainingCapacity();
        self.moved.clearRetainingCapacity();
        self.chosen.clearRetainingCapacity();
        if (parts.len == 0 or calls.len == 0) return;
        self.definitions.clearRetainingCapacity();
        for (parts) |part| {
            const was = self.store.getCFStmt(part);
            try self.definitions.put(BodyClone.writtenLocal(was).?, .{ .stmt = part, .was = was });
        }
        var order: ?UseOrder = null;
        defer if (order) |*built| built.deinit();
        for (calls) |call| {
            const assign = self.store.getCFStmtImmediate(call).assign_call;
            if (!BodyClone.returnsVariants(self.layouts, self.store.getProcSpecImmediate(assign.proc).*)) continue;
            const args = self.store.getLocalSpan(assign.args);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                if (self.chosen.contains(arg) or !self.isReadOut(arg)) continue;
                if (order == null) order = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
                if (try self.isShared(&order.?, call, arg)) try self.chosen.put(self.allocator, arg, {});
            }
        }
        if (self.chosen.count() == 0) return;
        try self.collectDead(&order.?);
        self.added.clearRetainingCapacity();
        for (self.chosen.keys()) |value| {
            for (order.?.topology.reads_of.row(value)) |use| try self.rewriteUse(&order.?, @fromBackingInt(use));
        }
        try BodyClone.addFrameLocals(self.allocator, self.store, proc_id, self.added.items);
    }

    /// Whether `value` is a field that was read out of a record, or a record
    /// that holds nothing counted but such fields.
    fn isReadOut(self: *const OwnReads, value: LocalId) bool {
        const definition = self.definitions.get(value) orelse return false;
        if (definition.was == .assign_ref) return true;
        const fields = self.store.getLocalSpan(definition.was.assign_struct.fields);
        var holds_field = false;
        for (0..fields.len) |position| {
            const field = GuardedList.at(fields, position);
            if (!self.isCounted(field)) continue;
            if (!self.isReadOut(field)) return false;
            holds_field = true;
        }
        return holds_field;
    }

    fn isCounted(self: *const OwnReads, local: LocalId) bool {
        const value = self.store.getLocal(local);
        return value.dyn != null or self.layouts.layoutContainsRefcounted(self.layouts.getLayout(value.layout_idx));
    }

    /// Whether something else uses the `value` that `call` is given, a record
    /// its fields were read out of is used after the call, and each use can
    /// read them itself.
    fn isShared(self: *OwnReads, order: *UseOrder, call: CFStmtId, value: LocalId) Allocator.Error!bool {
        const uses = order.topology.reads_of.row(value);
        if (uses.len < 2) return false;
        for (uses) |use| {
            switch (self.store.getCFStmtImmediate(@fromBackingInt(use)).*) {
                .assign_call, .assign_ref, .assign_struct, .assign_tag, .set_local => {},
                .init_uninitialized,
                .assign_literal,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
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
                => return false,
            }
        }
        var uses_holder = false;
        if (!try self.canReadAtUses(order, call, value, uses, &uses_holder)) return false;
        return uses_holder;
    }

    /// Whether each of `uses` can read the fields `value` holds itself. Sets
    /// `uses_holder` when a record one was read out of is used after `call`.
    fn canReadAtUses(self: *OwnReads, order: *UseOrder, call: CFStmtId, value: LocalId, uses: []const u32, uses_holder: *bool) Allocator.Error!bool {
        const definition = self.definitions.getPtr(value).?;
        if (definition.was == .assign_struct) {
            const fields = self.store.getLocalSpan(definition.was.assign_struct.fields);
            for (0..fields.len) |position| {
                const field = GuardedList.at(fields, position);
                if (self.isCounted(field) and !try self.canReadAtUses(order, call, field, uses, uses_holder)) return false;
            }
            return true;
        }
        try self.collectHolders(order, definition.was.assign_ref.op.source);
        for (self.holders.items) |holder| {
            uses_holder.* = uses_holder.* or try order.usesAfter(@backingInt(call), holder);
        }
        for (uses) |use| {
            if (!try self.canReadAt(order, definition.stmt, use)) return false;
        }
        return true;
    }

    fn collectHolders(self: *OwnReads, order: *const UseOrder, record: LocalId) Allocator.Error!void {
        self.holders.clearRetainingCapacity();
        var holder = record;
        while (std.mem.findScalar(LocalId, self.holders.items, holder) == null) {
            try self.holders.append(self.allocator, holder);
            const definitions = order.topology.defs_of.row(holder);
            if (definitions.len != 1) break;
            const definition = self.store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
            if (definition.* != .assign_ref) break;
            holder = definition.assign_ref.op.source;
        }
    }

    /// Whether nothing between `read` and `use` can change one of `holders`,
    /// or take it away.
    fn canReadAt(self: *OwnReads, order: *const UseOrder, read: CFStmtId, use: u32) Allocator.Error!bool {
        self.between.clearRetainingCapacity();
        self.is_between.clearRetainingCapacity();
        try self.between.append(self.allocator, use);
        var index: usize = 0;
        while (index < self.between.items.len) : (index += 1) {
            const stmt = self.between.items[index];
            if (index != 0 and !self.leavesHolders(order, stmt)) return false;
            const preds = order.topology.preds.rowAt(stmt);
            if (preds.len == 0) return false;
            for (preds) |pred| {
                if (pred == @backingInt(read)) continue;
                const entry = try self.is_between.getOrPut(pred);
                if (!entry.found_existing) try self.between.append(self.allocator, pred);
            }
        }
        return true;
    }

    fn leavesHolders(self: *const OwnReads, order: *const UseOrder, stmt: u32) bool {
        const only_looks = self.store.getCFStmtImmediate(@fromBackingInt(stmt)).* == .assign_ref;
        for (self.holders.items) |holder| {
            if (order.defines(stmt, holder) or (!only_looks and order.reads(stmt, holder))) return false;
        }
        return true;
    }

    /// Collect the definitions of the chosen values, and of the fields only
    /// they were built of.
    fn collectDead(self: *OwnReads, order: *const UseOrder) Allocator.Error!void {
        for (self.chosen.keys()) |value| try self.dead.append(self.allocator, self.definitions.getPtr(value).?.stmt);
        var index: usize = 0;
        while (index < self.dead.items.len) : (index += 1) {
            const dead = self.store.getCFStmtImmediate(self.dead.items[index]);
            if (dead.* != .assign_struct) continue;
            const fields = self.store.getLocalSpan(dead.assign_struct.fields);
            for (0..fields.len) |position| {
                const definition = self.definitions.getPtr(GuardedList.at(fields, position)) orelse continue;
                if (std.mem.findScalar(CFStmtId, self.dead.items, definition.stmt) != null) continue;
                const is_dead = for (order.topology.reads_of.row(GuardedList.at(fields, position))) |use| {
                    if (std.mem.findScalar(CFStmtId, self.dead.items, @fromBackingInt(use)) == null) break false;
                } else true;
                if (is_dead) try self.dead.append(self.allocator, definition.stmt);
            }
        }
    }

    /// Have the statement `use` read every chosen value it reads itself.
    fn rewriteUse(self: *OwnReads, order: *const UseOrder, use: CFStmtId) Allocator.Error!void {
        if (std.mem.findScalar(CFStmtId, self.dead.items, use) != null) return;
        const store = self.store;
        const origin = store.stmtOrigin(use);
        var stmt = store.getCFStmt(use);
        self.before.clearRetainingCapacity();
        switch (stmt) {
            .assign_call => |*call| call.args = try self.ownSpan(order, call.args),
            .assign_struct => |*build| build.fields = try self.ownSpan(order, build.fields),
            .assign_tag => |*tag| tag.payload = try self.own(order, tag.payload.?, null),
            .set_local => |*write| write.value = try self.own(order, write.value, null),
            .assign_ref => |*read| {
                // A use of two chosen values was rewritten for the first.
                if (!self.chosen.contains(read.op.source)) return;
                const source = self.definitions.getPtr(read.op.source).?.was;
                if (read.op.kind == .field and source == .assign_struct) {
                    // Read what was stored in the field instead.
                    const stored = GuardedList.at(store.getLocalSpan(source.assign_struct.fields), read.op.index);
                    if (self.isCounted(stored)) {
                        _ = try self.own(order, stored, read.target);
                        stmt = self.before.pop().?;
                        BodyClone.linearNextPtr(&stmt).?.* = store.getCFStmtImmediate(use).assign_ref.next;
                    } else read.op = .local(stored);
                } else read.op.source = try self.own(order, read.op.source, null);
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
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
            => unreachable, // `isShared` accepts only the uses above
        }
        if (self.before.items.len == 0) return store.replaceCFStmt(use, stmt, origin);
        var next = try store.addCFStmt(stmt, origin);
        try self.moved.append(self.allocator, next);
        while (self.before.pop()) |added| {
            var read = added;
            BodyClone.linearNextPtr(&read).?.* = next;
            if (self.before.items.len == 0) return store.replaceCFStmt(use, read, origin);
            next = try store.addCFStmt(read, origin);
        }
    }

    /// Whether `record` is used for nothing but its fields.
    fn isOnlyReadInto(self: *const OwnReads, order: *const UseOrder, record: LocalId) bool {
        for (order.topology.reads_of.row(record)) |use| {
            const stmt = self.store.getCFStmtImmediate(@fromBackingInt(use));
            if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .field) return false;
        }
        return true;
    }

    fn ownSpan(self: *OwnReads, order: *const UseOrder, span: LIR.LocalSpan) Allocator.Error!LIR.LocalSpan {
        const len = self.store.getLocalSpan(span).len;
        const owned = try self.allocator.alloc(LocalId, len);
        defer self.allocator.free(owned);
        for (owned, 0..) |*local, position| {
            local.* = GuardedList.at(self.store.getLocalSpan(span), position);
            for (0..position) |earlier| {
                if (GuardedList.at(self.store.getLocalSpan(span), earlier) != local.*) continue;
                local.* = owned[earlier];
                break;
            } else if (self.chosen.contains(local.*)) local.* = try self.own(order, local.*, null);
        }
        return self.store.addLocalSpan(owned);
    }

    /// Define, in `before`, a local that holds what `value` does: `target`, or
    /// a new one.
    fn own(self: *OwnReads, order: *const UseOrder, value: LocalId, target: ?LocalId) Allocator.Error!LocalId {
        var stmt = self.definitions.getPtr(value).?.was;
        const local = target orelse local: {
            const added = try self.store.addLocal(self.store.getLocal(value));
            try self.added.append(self.allocator, added);
            break :local added;
        };
        switch (stmt) {
            .assign_ref => |*read| {
                read.target = local;
                // A record read out of another one only for its fields is
                // read again with them, so that nothing looks at what the
                // earlier use takes.
                if (self.definitions.get(read.op.source)) |source| {
                    if (self.chosen.contains(read.op.source) or
                        (source.was == .assign_ref and self.isOnlyReadInto(order, read.op.source))) read.op.source = try self.own(order, read.op.source, null);
                }
            },
            .assign_struct => |*build| {
                build.target = local;
                const fields = try self.allocator.alloc(LocalId, self.store.getLocalSpan(build.fields).len);
                defer self.allocator.free(fields);
                for (fields, 0..) |*field, position| {
                    field.* = GuardedList.at(self.store.getLocalSpan(build.fields), position);
                    if (self.isCounted(field.*)) field.* = try self.own(order, field.*, null);
                }
                build.fields = try self.store.addLocalSpan(fields);
            },
            else => unreachable, // only these two define a part
        }
        try self.before.append(self.allocator, stmt);
        return local;
    }
};
