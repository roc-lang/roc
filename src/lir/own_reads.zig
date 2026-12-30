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
//!
//! `a = s.a`, then `if skip s else match step(a) { ... }`, reads `s.a` where
//! some paths go on to make no call. Such a read cannot take the field, since
//! no call gives it back on those paths. So a value read in front of a branch
//! and given to a call behind it is read right before the call as well, where
//! the record it lies in is used again or can be handed back to the caller.
//!
//! A value stored in a record that is built for such a call can go by one name in
//! front of the call and by another behind it, as `v` and `s.inner` do after
//! `v = s.inner`. It is given one name first, whether the second one reads the
//! same field again or reads the value back out of the record built for the call.
//!
//! `match s.tag { Pair(a, b) => ... }` reads the tag out of `s`, and then all
//! the tag holds at once. Where an arm gives a part of that away and another
//! path needs `s` again, the arm reads the tag from `s` itself, right in front of
//! the first use of a part.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");
const PlaceUses = @import("place_uses.zig").PlaceUses;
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
    /// The values every use reads itself, in the order they were chosen, and
    /// whether each value was.
    chosen: std.ArrayList(LocalId) = .empty,
    is_chosen: collections.DenseMap(LocalId, void),
    /// How often each field a statement here takes for good is used.
    use_counts: collections.DenseMap(LocalId, u32),
    /// The records the current field was read out of.
    place: PlaceUses,
    /// The record a field is read out of, and what holds it.
    holders: std.ArrayList(LocalId) = .empty,
    between: std.ArrayList(u32) = .empty,
    is_between: collections.DenseMap(u32, void),
    /// Whether some path through `between` can leave it at a branch.
    crosses_branch: bool = false,
    /// The branch, join, jump or end that each statement's straight line leads
    /// to.
    line_ends: collections.DenseMap(CFStmtId, CFStmtId),
    /// The statements that go in front of the use being rewritten.
    before: std.ArrayList(LIR.CFStmt) = .empty,
    added: std.ArrayList(LocalId) = .empty,
    /// The statements that define what nothing reads any more.
    dead: std.ArrayList(CFStmtId) = .empty,
    is_dead: collections.DenseMap(CFStmtId, void),
    /// Statements this pass added that go on with the program.
    moved: std.ArrayList(CFStmtId) = .empty,
    /// What `findLaterRead` follows: a tag payload and the parts read out of it.
    parts: std.ArrayList(LocalId) = .empty,
    /// The reads of tag payloads that go behind a branch they stand in front of,
    /// each followed by the reads of its parts that go with it.
    late_reads: std.ArrayList(CFStmtId) = .empty,
    late_payloads: std.ArrayList(LatePayload) = .empty,

    /// The reads `late_reads[first_read..end]`, which go right in front of
    /// `before`. That statement is `placed_before` once they are made.
    const LatePayload = struct { before: CFStmtId, first_read: u32, end: u32, placed_before: ?CFStmtId = null };
    const Definition = struct { stmt: CFStmtId, was: LIR.CFStmt };

    pub fn init(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store) OwnReads {
        return .{ .allocator = allocator, .store = store, .layouts = layouts, .definitions = .init(allocator), .use_counts = .init(allocator), .is_chosen = .init(allocator), .place = .{ .allocator = allocator }, .is_between = .init(allocator), .line_ends = .init(allocator), .is_dead = .init(allocator) };
    }

    fn choose(self: *OwnReads, value: LocalId) Allocator.Error!void {
        if ((try self.is_chosen.getOrPut(value)).found_existing) return;
        try self.chosen.append(self.allocator, value);
    }

    pub fn deinit(self: *OwnReads) void {
        self.definitions.deinit();
        self.use_counts.deinit();
        self.place.deinit();
        self.chosen.deinit(self.allocator);
        self.is_chosen.deinit();
        self.holders.deinit(self.allocator);
        self.between.deinit(self.allocator);
        self.is_between.deinit();
        self.line_ends.deinit();
        self.before.deinit(self.allocator);
        self.added.deinit(self.allocator);
        self.dead.deinit(self.allocator);
        self.is_dead.deinit();
        self.moved.deinit(self.allocator);
        self.late_payloads.deinit(self.allocator);
        self.late_reads.deinit(self.allocator);
        self.parts.deinit(self.allocator);
    }

    /// Rewrite the uses in the procedure `proc_id`. `parts` are its reads of
    /// refcounted fields and its statements that build records, each the only
    /// definition of its target, `consumers` its direct calls and the operations
    /// that take an argument, `payload_reads` its reads of a tag payload that
    /// holds more than one counted value, and `stmts` all its statements. The definitions
    /// left without a use are in `dead` then, for the caller to drop, and the
    /// statements that take the place of rewritten ones in `moved`.
    pub fn run(self: *OwnReads, proc_id: LIR.LirProcSpecId, parts: []const CFStmtId, consumers: []const CFStmtId, payload_reads: []const CFStmtId, stmts: []const CFStmtId) Allocator.Error!void {
        self.dead.clearRetainingCapacity();
        self.is_dead.clearRetainingCapacity();
        self.moved.clearRetainingCapacity();
        self.chosen.clearRetainingCapacity();
        self.is_chosen.clearRetainingCapacity();
        self.line_ends.clearRetainingCapacity();
        self.late_payloads.clearRetainingCapacity();
        self.late_reads.clearRetainingCapacity();
        if (parts.len == 0 or consumers.len == 0) return;
        try self.collectDefinitions(parts);
        var order: ?UseOrder = null;
        defer if (order) |*built| built.deinit();
        var renamed = false;
        for (consumers) |call| {
            const args = self.fallibleArgs(call) orelse continue;
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                if (try self.nameByRead(&order, proc_id, call, arg)) renamed = true;
                if (try self.nameByBuild(&order, proc_id, call, arg)) renamed = true;
            }
        }
        if (renamed) {
            order.?.deinit();
            order = null;
            try self.collectDefinitions(parts);
        }
        for (consumers) |call| {
            const args = self.fallibleArgs(call) orelse continue;
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                if (self.is_chosen.contains(arg) or !self.isReadOut(arg)) continue;
                if (order == null) order = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
                if (try self.isShared(&order.?, call, arg) or try self.isReadTooEarly(&order.?, proc_id, call, arg)) try self.choose(arg);
            }
        }
        try self.countUses(consumers, payload_reads, stmts);
        if (self.use_counts.count() != 0) for (consumers) |consumer| {
            const args = self.takenArgs(consumer);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                if (self.is_chosen.contains(arg)) continue;
                if ((self.use_counts.get(arg) orelse 0) < 2) continue;
                if (order == null) order = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
                if (try self.isLastUse(&order.?, consumer, arg)) try self.choose(arg);
            }
        };
        if (self.use_counts.count() != 0) for (payload_reads) |payload_read| {
            const read = self.store.getCFStmtImmediate(payload_read).assign_ref;
            const tag = read.op.source;
            if (self.is_chosen.contains(tag) or (self.use_counts.get(tag) orelse 0) < 2) continue;
            if (order == null) order = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
            if (!try self.isTakenApart(&order.?, read.target)) continue;
            if (std.mem.findScalar(CFStmtId, self.late_reads.items, payload_read) != null) continue;
            if (try self.findLaterRead(&order.?, payload_read, read.target)) |late| {
                // `isLastUse` leaves what holds the tag in `holders`.
                if (try self.isLastUse(&order.?, late.before, tag) and
                    try self.canReadAt(&order.?, self.definitions.getPtr(tag).?.stmt, @backingInt(late.before), .only_looks))
                {
                    try self.late_payloads.append(self.allocator, late);
                    try self.choose(tag);
                    continue;
                }
                self.late_reads.shrinkRetainingCapacity(late.first_read);
            }
            if (!try self.isLastUse(&order.?, payload_read, tag)) continue;
            try self.choose(tag);
        };
        if (self.chosen.items.len == 0) return;
        try self.collectDead(&order.?);
        for (self.late_reads.items) |read| try self.noteDead(read);
        self.added.clearRetainingCapacity();
        for (self.chosen.items) |value| {
            for (order.?.topology.reads_of.row(value)) |use| try self.rewriteUse(&order.?, @fromBackingInt(use));
        }
        for (0..self.late_payloads.items.len) |index| try self.readLater(&order.?, index);
        try BodyClone.addFrameLocals(self.allocator, self.store, proc_id, self.added.items);
    }

    fn collectDefinitions(self: *OwnReads, parts: []const CFStmtId) Allocator.Error!void {
        self.definitions.clearRetainingCapacity();
        for (parts) |part| {
            const was = self.store.getCFStmt(part);
            if (was == .assign_ref and was.assign_ref.op.kind != .field) continue;
            try self.definitions.put(BodyClone.writtenLocal(was).?, .{ .stmt = part, .was = was });
        }
    }

    /// The arguments of `consumer` when it is a direct call that can fail.
    fn fallibleArgs(self: *const OwnReads, consumer: CFStmtId) ?@TypeOf(self.store.getLocalSpan(LIR.LocalSpan.empty())) {
        const stmt = self.store.getCFStmtImmediate(consumer);
        if (stmt.* != .assign_call) return null;
        if (!BodyClone.returnsVariants(self.layouts, self.store.getProcSpecImmediate(stmt.assign_call.proc).*)) return null;
        return self.store.getLocalSpan(stmt.assign_call.args);
    }

    /// Give a value `call` takes one name. `r = { items: x, .. }` followed by
    /// `step(r.items)` gives the list a second name, and `x` used again after
    /// the call would keep it shared although the call can hand it back. Each
    /// use of `x` after the read becomes a use of what was read, and so for the
    /// records it lies in. Returns whether any did.
    fn nameByRead(self: *OwnReads, order: *?UseOrder, proc_id: LIR.LirProcSpecId, call: CFStmtId, arg: LocalId) Allocator.Error!bool {
        var renamed = false;
        var read = arg;
        while (self.definitions.get(read)) |definition| {
            if (definition.was != .assign_ref) break;
            if (self.storedIn(read)) |stored| if (self.isSameKind(stored, read)) {
                if (order.* == null) order.* = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
                const uses = &order.*.?;
                if (try uses.usesAfter(@backingInt(call), stored)) {
                    self.holders.clearRetainingCapacity();
                    try self.holders.append(self.allocator, stored);
                    for (uses.topology.reads_of.row(stored)) |use| {
                        if (!try self.canReadAt(uses, definition.stmt, use, .any_use)) continue;
                        try BodyClone.renameReads(self.allocator, self.store, @fromBackingInt(use), Rename{ .from = stored, .to = read }, Rename.name);
                        renamed = true;
                    }
                }
            };
            read = definition.was.assign_ref.op.source;
        }
        return renamed;
    }

    /// Give each value stored in a record built for `call` one name.
    /// `step({ items: x, .. })` may go on by using `x` on one outcome and
    /// reading `items` out of that record on another. The first needs the
    /// record back for the sake of `x`, and the second keeps the record shared.
    /// Each such read is dropped for `x`, and so for what `x` was built of.
    /// Returns whether any was.
    fn nameByBuild(self: *OwnReads, order: *?UseOrder, proc_id: LIR.LirProcSpecId, call: CFStmtId, arg: LocalId) Allocator.Error!bool {
        const built = self.definitions.get(arg) orelse return false;
        if (built.was != .assign_struct) return false;
        if (order.* == null) order.* = try UseOrder.initFromStore(self.allocator, self.store, proc_id);
        const uses = &order.*.?;
        var renamed = false;
        // `name` holds what the statement `build` built.
        const Named = struct { name: LocalId, build: Definition };
        var work = std.ArrayList(Named).empty;
        defer work.deinit(self.allocator);
        // A loop can build a record out of what it built before.
        var seen = collections.DenseMap(LocalId, void).init(self.allocator);
        defer seen.deinit();
        try work.append(self.allocator, .{ .name = arg, .build = built });
        while (work.pop()) |named| {
            if ((try seen.getOrPut(named.name)).found_existing) continue;
            const fields = self.store.getLocalSpan(named.build.was.assign_struct.fields);
            for (0..fields.len) |position| {
                const stored = GuardedList.at(fields, position);
                if (!self.isCounted(stored)) continue;
                const part = self.definitions.get(stored);
                const is_built = part != null and part.?.was == .assign_struct;
                const is_reused = try uses.usesAfter(@backingInt(call), stored);
                if (is_built) try work.append(self.allocator, .{ .name = stored, .build = part.? });
                if (!is_built and !is_reused) continue;
                for (uses.topology.reads_of.row(named.name)) |use| {
                    const read = self.store.getCFStmtPtr(@fromBackingInt(use));
                    if (read.* != .assign_ref or read.assign_ref.op.kind != .field or read.assign_ref.op.index != position) continue;
                    const target = read.assign_ref.target;
                    if (!self.isSameKind(stored, target)) continue;
                    if (is_built and uses.topology.defs_of.row(target).len == 1) try work.append(self.allocator, .{ .name = target, .build = part.? });
                    if (!is_reused) continue;
                    self.holders.clearRetainingCapacity();
                    try self.holders.append(self.allocator, stored);
                    if (!try self.canReadAt(uses, named.build.stmt, use, .any_use)) continue;
                    renamed = true;
                    if (try self.canNameReads(uses, named.build.stmt, target)) {
                        for (uses.topology.reads_of.row(target)) |reader| {
                            try BodyClone.renameReads(self.allocator, self.store, @fromBackingInt(reader), Rename{ .from = target, .to = stored }, Rename.name);
                        }
                        try self.noteDead(@fromBackingInt(use));
                    } else read.assign_ref.op = LIR.RefOp.local(stored);
                }
            }
        }
        return renamed;
    }

    /// Whether every use of `target`, which has one definition, can read what
    /// one of `holders` held at `build` instead.
    fn canNameReads(self: *OwnReads, order: *const UseOrder, build: CFStmtId, target: LocalId) Allocator.Error!bool {
        if (order.topology.defs_of.row(target).len != 1) return false;
        for (order.topology.reads_of.row(target)) |reader| {
            if (!try self.canReadAt(order, build, reader, .any_use)) return false;
        }
        return true;
    }

    const Rename = struct {
        from: LocalId,
        to: LocalId,

        fn name(self: Rename, local: LocalId) LocalId {
            return if (local == self.from) self.to else local;
        }
    };

    /// The local whose value was stored where the field `value` was read.
    fn storedIn(self: *const OwnReads, value: LocalId) ?LocalId {
        const definition = self.definitions.get(value) orelse return null;
        if (definition.was != .assign_ref) return null;
        const op = definition.was.assign_ref.op;
        const record = self.definitions.get(self.storedIn(op.source) orelse op.source) orelse return null;
        if (record.was != .assign_struct) return null;
        return GuardedList.at(self.store.getLocalSpan(record.was.assign_struct.fields), op.index);
    }

    fn isSameKind(self: *const OwnReads, a: LocalId, b: LocalId) bool {
        const left = self.store.getLocal(a);
        const right = self.store.getLocal(b);
        return left.layout_idx == right.layout_idx and left.product == right.product and left.dyn == null and right.dyn == null;
    }

    /// The arguments of `consumer` when it is one that can take them.
    fn takenArgs(self: *const OwnReads, consumer: CFStmtId) @TypeOf(self.store.getLocalSpan(LIR.LocalSpan.empty())) {
        const stmt = self.store.getCFStmtImmediate(consumer);
        return self.store.getLocalSpan(if (stmt.* == .assign_call) stmt.assign_call.args else stmt.assign_low_level.args);
    }

    /// Where the first use of `payload`, or of a part read out of it, stands
    /// behind a branch only one arm of which uses any of them, and
    /// `payload_read` in front of the branch: how to make `payload_read` and the
    /// reads of parts right in front of that use. Every other use follows it.
    fn findLaterRead(self: *OwnReads, order: *UseOrder, payload_read: CFStmtId, payload: LocalId) Allocator.Error!?LatePayload {
        self.parts.clearRetainingCapacity();
        try self.parts.append(self.allocator, payload);
        const first_read: u32 = @intCast(self.late_reads.items.len);
        try self.late_reads.append(self.allocator, payload_read);
        var found: ?LatePayload = null;
        var behind_branch = false;
        var cursor = self.store.getCFStmtImmediate(payload_read).assign_ref.next;
        while (order.topology.preds.rowAt(@backingInt(cursor)).len == 1) {
            const stmt = self.store.getCFStmtImmediate(cursor);
            if (self.readsPart(order, cursor)) {
                const goes_on = BodyClone.linearNextOrNull(stmt.*);
                const passes_on = stmt.* == .assign_ref and order.topology.defs_of.row(stmt.assign_ref.target).len == 1;
                if (behind_branch and (goes_on != null or stmt.* == .ret)) {
                    found = .{ .before = cursor, .first_read = first_read, .end = @intCast(self.late_reads.items.len) };
                    behind_branch = false;
                }
                if (!passes_on or self.is_chosen.contains(stmt.assign_ref.op.source)) break;
                try self.parts.append(self.allocator, stmt.assign_ref.target);
                if (!self.is_chosen.contains(stmt.assign_ref.target)) try self.late_reads.append(self.allocator, cursor);
                cursor = goes_on.?;
            } else if (stmt.* == .switch_stmt) {
                const switch_stmt = stmt.switch_stmt;
                if (switch_stmt.continuation != null) break;
                var only: ?CFStmtId = if (try self.usesPartFrom(order, switch_stmt.default_branch)) switch_stmt.default_branch else null;
                const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
                const shared = for (0..branches.len) |index| {
                    const arm = GuardedList.at(branches, index).body;
                    if (!try self.usesPartFrom(order, arm)) continue;
                    if (only != null) break true;
                    only = arm;
                } else false;
                if (shared) break;
                cursor = only orelse break;
                behind_branch = true;
            } else if (stmt.* == .join) {
                cursor = stmt.join.remainder;
            } else cursor = BodyClone.linearNextOrNull(stmt.*) orelse break;
        }
        if (found) |late| {
            if (!self.isPlaceOfLate(self.late_reads.items[first_read..late.end])) {
                self.late_reads.shrinkRetainingCapacity(late.end);
                return late;
            }
        }
        self.late_reads.shrinkRetainingCapacity(first_read);
        return null;
    }

    /// Whether other reads go right in front of one of `reads`, which then has
    /// to stay where it is.
    fn isPlaceOfLate(self: *const OwnReads, reads: []const CFStmtId) bool {
        for (self.late_payloads.items) |late| if (std.mem.findScalar(CFStmtId, reads, late.before) != null) return true;
        return false;
    }

    fn readsPart(self: *const OwnReads, order: *const UseOrder, stmt: CFStmtId) bool {
        for (self.parts.items) |part| if (order.reads(@backingInt(stmt), part)) return true;
        return false;
    }

    /// Whether `stmt` or something after it uses one of `parts`.
    fn usesPartFrom(self: *const OwnReads, order: *UseOrder, stmt: CFStmtId) Allocator.Error!bool {
        for (self.parts.items) |part| {
            if (order.reads(@backingInt(stmt), part) or try order.usesAfter(@backingInt(stmt), part)) return true;
        }
        return false;
    }

    /// Make the reads of the late payload at `index` where they belong, with a
    /// read of the tag of their own.
    fn readLater(self: *OwnReads, order: *const UseOrder, index: usize) Allocator.Error!void {
        const store = self.store;
        const late = self.late_payloads.items[index];
        // Reads made there for a tag this one may lie in come first.
        var place = late.before;
        for (self.late_payloads.items[0..index]) |earlier| {
            if (earlier.before == late.before) place = earlier.placed_before.?;
        }
        self.before.clearRetainingCapacity();
        const payload_read = self.late_reads.items[late.first_read];
        const tag = try self.own(order, store.getCFStmtImmediate(payload_read).assign_ref.op.source, null);
        for (self.late_reads.items[late.first_read..late.end], 0..) |read, position| {
            var stmt = store.getCFStmt(read);
            if (position == 0) stmt.assign_ref.op.source = tag;
            // Each use of a chosen part reads it itself.
            if (!self.is_chosen.contains(stmt.assign_ref.target)) try self.before.append(self.allocator, stmt);
        }
        const origin = store.stmtOrigin(payload_read);
        var next = try store.addCFStmt(store.getCFStmt(place), store.stmtOrigin(place));
        try self.moved.append(self.allocator, next);
        self.late_payloads.items[index].placed_before = next;
        while (self.before.pop()) |added| {
            var read = added;
            BodyClone.linearNextPtr(&read).?.* = next;
            if (self.before.items.len == 0) return store.replaceCFStmt(place, read, origin);
            next = try store.addCFStmt(read, origin);
        }
    }

    /// Whether something other than a read is given a counted value that lies in
    /// `payload`.
    fn isTakenApart(self: *OwnReads, order: *const UseOrder, payload: LocalId) Allocator.Error!bool {
        self.holders.clearRetainingCapacity();
        try self.holders.append(self.allocator, payload);
        var index: usize = 0;
        while (index < self.holders.items.len) : (index += 1) {
            for (order.topology.reads_of.row(self.holders.items[index])) |use| {
                const stmt = self.store.getCFStmtImmediate(@fromBackingInt(use));
                if (stmt.* != .assign_ref) {
                    if (index != 0) return true;
                    continue;
                }
                const part = stmt.assign_ref.target;
                if (!self.isCounted(part) or std.mem.findScalar(LocalId, self.holders.items, part) != null) continue;
                try self.holders.append(self.allocator, part);
            }
        }
        return false;
    }

    /// Count the uses of each field one of `consumers` is given, and of each one
    /// that `payload_reads` read out of.
    fn countUses(self: *OwnReads, consumers: []const CFStmtId, payload_reads: []const CFStmtId, stmts: []const CFStmtId) Allocator.Error!void {
        self.use_counts.clearRetainingCapacity();
        for (consumers) |consumer| {
            const args = self.takenArgs(consumer);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                const definition = self.definitions.getPtr(arg) orelse continue;
                if (definition.was == .assign_ref) try self.use_counts.put(arg, 0);
            }
        }
        for (payload_reads) |payload_read| {
            const tag = self.store.getCFStmtImmediate(payload_read).assign_ref.op.source;
            const definition = self.definitions.getPtr(tag) orelse continue;
            if (definition.was == .assign_ref) try self.use_counts.put(tag, 0);
        }
        if (self.use_counts.count() == 0) return;
        for (stmts) |stmt| BodyClone.forEachStmtRead(self.store, self.store.getCFStmtImmediate(stmt).*, self, countUse);
    }

    fn countUse(self: *OwnReads, local: LocalId) void {
        if (self.use_counts.getPtr(local)) |count| count.* += 1;
    }

    /// Whether nothing after `consumer` touches the field `value` holds in the
    /// record it was read out of, though something after the read does: only a
    /// read next to `consumer` can take it.
    fn isLastUse(self: *OwnReads, order: *UseOrder, consumer: CFStmtId, value: LocalId) Allocator.Error!bool {
        const definition = self.definitions.getPtr(value).?;
        self.place.chain.clearRetainingCapacity();
        var read = definition.was.assign_ref;
        while (true) {
            try self.place.chain.append(self.allocator, .{ .container = read.op.source, .part = read.op });
            const outer = self.definitions.getPtr(read.op.source) orelse break;
            if (outer.was != .assign_ref) break;
            read = outer.was.assign_ref;
        }
        if (!try self.place.usedAfter(self.store, order, @backingInt(definition.stmt))) return false;
        if (try self.place.usedAfter(self.store, order, @backingInt(consumer))) return false;
        var uses_holder = false;
        return self.usesCanRead(order.topology.reads_of.row(value)) and
            try self.canReadAtUses(order, consumer, value, order.topology.reads_of.row(value), &uses_holder);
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
        if (uses.len < 2 or !self.usesCanRead(uses)) return false;
        var uses_holder = false;
        if (!try self.canReadAtUses(order, call, value, uses, &uses_holder)) return false;
        return uses_holder;
    }

    /// Whether `value` was read in front of a branch that can pass by `call`,
    /// the record it was read out of is used elsewhere or can be handed back to
    /// the procedure's own caller, and each use can read the fields itself.
    fn isReadTooEarly(self: *OwnReads, order: *UseOrder, proc_id: LIR.LirProcSpecId, call: CFStmtId, value: LocalId) Allocator.Error!bool {
        const uses = order.topology.reads_of.row(value);
        if (!self.usesCanRead(uses) or try self.isOnLineOf(value, call)) return false;
        self.crosses_branch = false;
        var uses_holder = false;
        if (!try self.canReadAtUses(order, call, value, uses, &uses_holder) or !self.crosses_branch) return false;
        return uses_holder or try self.usesHolderBeside(order, proc_id, value);
    }

    /// Whether every field `value` holds is read on the straight line that
    /// leads to `call`.
    fn isOnLineOf(self: *OwnReads, value: LocalId, call: CFStmtId) Allocator.Error!bool {
        const definition = self.definitions.getPtr(value).?;
        if (definition.was == .assign_ref) return try self.lineEnd(definition.stmt) == try self.lineEnd(call);
        const fields = self.store.getLocalSpan(definition.was.assign_struct.fields);
        for (0..fields.len) |position| {
            const field = GuardedList.at(fields, position);
            if (self.isCounted(field) and !try self.isOnLineOf(field, call)) return false;
        }
        return true;
    }

    fn lineEnd(self: *OwnReads, stmt: CFStmtId) Allocator.Error!CFStmtId {
        self.between.clearRetainingCapacity();
        var end = stmt;
        while (true) {
            if (self.line_ends.get(end)) |known| {
                end = known;
                break;
            }
            const next = BodyClone.linearNextOrNull(self.store.getCFStmt(end)) orelse break;
            try self.between.append(self.allocator, @backingInt(end));
            end = next;
        }
        for (self.between.items) |passed| try self.line_ends.put(@fromBackingInt(passed), end);
        return end;
    }

    /// Whether a record that a field of `value` was read out of is used after
    /// the read, or is a parameter the procedure can hand back on some outcome.
    fn usesHolderBeside(self: *OwnReads, order: *UseOrder, proc_id: LIR.LirProcSpecId, value: LocalId) Allocator.Error!bool {
        const definition = self.definitions.getPtr(value).?;
        if (definition.was == .assign_struct) {
            const fields = self.store.getLocalSpan(definition.was.assign_struct.fields);
            for (0..fields.len) |position| {
                const field = GuardedList.at(fields, position);
                if (self.isCounted(field) and try self.usesHolderBeside(order, proc_id, field)) return true;
            }
            return false;
        }
        try self.collectHolders(order, definition.was.assign_ref.op);
        if (try self.place.usedAfter(self.store, order, @backingInt(definition.stmt))) return true;
        const proc = self.store.getProcSpec(proc_id);
        if (!BodyClone.returnsVariants(self.layouts, proc)) return false;
        const params = self.store.getLocalSpan(proc.args);
        const root = self.holders.getLast();
        for (0..params.len) |position| {
            if (GuardedList.at(params, position) == root) return true;
        }
        return false;
    }

    /// Whether `rewriteUse` can have each of `uses` read a value itself.
    fn usesCanRead(self: *const OwnReads, uses: []const u32) bool {
        for (uses) |use| {
            switch (self.store.getCFStmtImmediate(@fromBackingInt(use)).*) {
                .assign_call, .assign_low_level, .assign_ref, .assign_struct, .assign_tag, .set_local => {},
                .init_uninitialized,
                .assign_literal,
                .assign_call_erased,
                .assign_packed_erased_fn,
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
        return true;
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
        try self.collectHolders(order, definition.was.assign_ref.op);
        uses_holder.* = uses_holder.* or try self.place.usedAfter(self.store, order, @backingInt(call));
        for (uses) |use| {
            if (!try self.canReadAt(order, definition.stmt, use, .only_looks)) return false;
        }
        return true;
    }

    /// Collect the records and tags that hold what `read` reads, innermost
    /// first, and which part of each it lies in.
    fn collectHolders(self: *OwnReads, order: *const UseOrder, read: LIR.RefOp) Allocator.Error!void {
        self.holders.clearRetainingCapacity();
        self.place.chain.clearRetainingCapacity();
        var part = read;
        while (std.mem.findScalar(LocalId, self.holders.items, part.source) == null) {
            try self.holders.append(self.allocator, part.source);
            try self.place.chain.append(self.allocator, .{ .container = part.source, .part = part });
            const definitions = order.topology.defs_of.row(part.source);
            if (definitions.len != 1) break;
            const definition = self.store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
            if (definition.* != .assign_ref) break;
            part = definition.assign_ref.op;
        }
    }

    /// Whether every way to `use` passes `read`, and nothing in between gives
    /// one of `holders` another value, or uses it in a way `allowed` does not
    /// name.
    fn canReadAt(self: *OwnReads, order: *const UseOrder, read: CFStmtId, use: u32, allowed: HolderUses) Allocator.Error!bool {
        self.between.clearRetainingCapacity();
        self.is_between.clearRetainingCapacity();
        try self.between.append(self.allocator, use);
        var index: usize = 0;
        while (index < self.between.items.len) : (index += 1) {
            const stmt = self.between.items[index];
            if (index != 0) {
                if (!self.leavesHolders(order, stmt, allowed)) return false;
                switch (self.store.getCFStmtImmediate(@fromBackingInt(stmt)).*) {
                    .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set => self.crosses_branch = true,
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

    const HolderUses = enum {
        /// Reading their fields, which cannot take them away.
        only_looks,
        any_use,
    };

    fn leavesHolders(self: *const OwnReads, order: *const UseOrder, stmt: u32, allowed: HolderUses) bool {
        const only_looks = allowed == .any_use or self.store.getCFStmtImmediate(@fromBackingInt(stmt)).* == .assign_ref;
        for (self.holders.items) |holder| {
            if (order.defines(stmt, holder) or (!only_looks and order.reads(stmt, holder))) return false;
        }
        return true;
    }

    /// Collect the definitions of the chosen values, and of the fields only
    /// they were built of.
    fn collectDead(self: *OwnReads, order: *const UseOrder) Allocator.Error!void {
        for (self.chosen.items) |value| try self.noteDead(self.definitions.getPtr(value).?.stmt);
        var index: usize = 0;
        while (index < self.dead.items.len) : (index += 1) {
            const dead = self.store.getCFStmtImmediate(self.dead.items[index]);
            if (dead.* != .assign_struct) continue;
            const fields = self.store.getLocalSpan(dead.assign_struct.fields);
            for (0..fields.len) |position| {
                const definition = self.definitions.getPtr(GuardedList.at(fields, position)) orelse continue;
                if (self.is_dead.contains(definition.stmt)) continue;
                for (order.topology.reads_of.row(GuardedList.at(fields, position))) |use| {
                    if (!self.is_dead.contains(@fromBackingInt(use))) break;
                } else try self.noteDead(definition.stmt);
            }
        }
    }

    fn noteDead(self: *OwnReads, stmt: CFStmtId) Allocator.Error!void {
        try self.dead.append(self.allocator, stmt);
        try self.is_dead.put(stmt, {});
    }

    /// Have the statement `use` read every chosen value it reads itself.
    fn rewriteUse(self: *OwnReads, order: *const UseOrder, use: CFStmtId) Allocator.Error!void {
        if (self.is_dead.contains(use)) return;
        const store = self.store;
        const origin = store.stmtOrigin(use);
        var stmt = store.getCFStmt(use);
        self.before.clearRetainingCapacity();
        switch (stmt) {
            inline .assign_call, .assign_low_level => |*call| call.args = try self.ownSpan(order, call.args),
            .assign_struct => |*build| build.fields = try self.ownSpan(order, build.fields),
            .assign_tag => |*tag| tag.payload = try self.own(order, tag.payload.?, null),
            .set_local => |*write| write.value = try self.own(order, write.value, null),
            .assign_ref => |*read| {
                // A use of two chosen values was rewritten for the first.
                if (!self.is_chosen.contains(read.op.source)) return;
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
            => unreachable, // `usesCanRead` accepts only the uses above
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
            } else if (self.is_chosen.contains(local.*)) local.* = try self.own(order, local.*, null);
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
        if (stmt == .assign_ref) {
            const read = &stmt.assign_ref;
            read.target = local;
            // A record read out of another one only for its fields is read
            // again with them, so that nothing looks at what the earlier use
            // takes.
            if (self.definitions.get(read.op.source)) |source| {
                if (self.is_chosen.contains(read.op.source) or
                    (source.was == .assign_ref and self.isOnlyReadInto(order, read.op.source))) read.op.source = try self.own(order, read.op.source, null);
            }
        } else {
            const build = &stmt.assign_struct;
            build.target = local;
            const fields = try self.allocator.alloc(LocalId, self.store.getLocalSpan(build.fields).len);
            defer self.allocator.free(fields);
            for (fields, 0..) |*field, position| {
                field.* = GuardedList.at(self.store.getLocalSpan(build.fields), position);
                if (self.isCounted(field.*)) field.* = try self.own(order, field.*, null);
            }
            build.fields = try self.store.addLocalSpan(fields);
        }
        try self.before.append(self.allocator, stmt);
        return local;
    }
};

const TestProgram = @import("test_program.zig");

const ForwardAliases = @import("forward_aliases.zig");

test "each call on a branch reads the field it is given itself" {
    var program = try TestProgram.init();
    defer program.deinit();
    const append = try program.fallible(program.list);
    const pair = try program.record(&.{ program.list, program.list });

    // `if cond append(s.a) else append(s.a)`, each handing back `s` when it
    // fails, with one read of `s.a` in front of both.
    const s = try program.local(pair);
    const cond = try program.local(.u64);
    const part = try program.local(program.list);
    var calls: [2]CFStmtId = undefined;
    for (&calls) |*call| {
        const outcome = try program.local(append.result);
        const changed = try program.local(program.list);
        const rest = try program.local(program.list);
        const made = try program.local(pair);
        const succeeded = try program.payload(changed, outcome, try program.field(rest, s, 1, try program.build(made, &.{ changed, rest }, try program.ret(made))));
        call.* = try program.call(outcome, append.proc, &.{ part, cond }, try program.match(outcome, succeeded, try program.ret(s)));
    }
    const caller = try program.proc(&.{ s, cond }, try program.field(part, s, 0, try program.branch(cond, calls[0], calls[1])), pair);
    try ForwardAliases.run(std.testing.allocator, &program.store, &program.layouts);

    const start = program.bodyOf(caller);
    for (try program.arms(start)) |arm| {
        const call = try program.first(arm, .assign_call);
        try program.expectField(arm, program.argument(call, 0), s, 0);
    }
    try std.testing.expectError(error.TestUnexpectedResult, program.definitionFrom(start, part));
}

test "a field nothing else needs is read once" {
    var program = try TestProgram.init();
    defer program.deinit();
    const append = try program.fallible(program.list);
    const pair = try program.record(&.{ program.list, program.list });
    const s = try program.local(pair);
    const cond = try program.local(.u64);
    const part = try program.local(program.list);
    const outcome = try program.local(append.result);
    const caller = try program.proc(&.{ s, cond }, try program.field(part, s, 0, try program.call(outcome, append.proc, &.{ part, cond }, try program.ret(outcome))), append.result);
    try ForwardAliases.run(std.testing.allocator, &program.store, &program.layouts);
    const start = program.bodyOf(caller);
    try std.testing.expectEqual(part, program.argument(try program.first(start, .assign_call), 0));
    try program.expectField(start, part, s, 0);
    try std.testing.expectEqual(1, try program.count(caller, .assign_ref));
}

test "a tag is taken apart behind the branch whose other arm needs the state" {
    // `match s.tag { Pair(a, b) => if go { ..s, tag: Pair(a, change(b)) } else s, _ => s }`,
    // which reads the payload and `b` in front of the branch on `go`. Where the
    // other arm uses `a`, the reads have to stay in front of it.
    for ([_]bool{ true, false }) |only_one| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.record(&.{ program.list, program.list });
        const tag_layout = try program.result(pair);
        const state_layout = try program.record(&.{ tag_layout, program.list });

        const s = try program.local(state_layout);
        const go = try program.local(.u64);
        const tag = try program.local(tag_layout);
        const held = try program.local(pair);
        const a = try program.local(program.list);
        const b = try program.local(program.list);
        const log = try program.local(program.list);
        const changed = try program.local(program.list);
        const length = try program.local(.u64);
        const other = try program.local(program.list);
        const new_pair = try program.local(pair);
        const new_tag = try program.local(tag_layout);
        const new_state = try program.local(state_layout);
        var taken = try program.build(new_state, &.{ new_tag, log }, try program.ret(new_state));
        taken = try program.field(log, s, 1, try program.build(new_pair, &.{ a, changed }, try program.tag(new_tag, new_pair, taken)));
        taken = try program.lowLevel(changed, .list_reverse, &.{b}, try program.field(a, held, 0, taken));
        const kept = try program.ret(s);
        const looks = try program.field(other, held, 0, try program.lowLevel(length, .list_len, &.{other}, kept));
        const chosen = try program.branch(go, taken, if (only_one) kept else looks);
        const on_pair = try program.wholePayload(held, tag, try program.field(b, held, 1, chosen));
        const body = try program.field(tag, s, 0, try program.match(tag, on_pair, try program.ret(s)));
        const proc = try program.proc(&.{ s, go }, body, state_layout);
        try ForwardAliases.run(std.testing.allocator, &program.store, &program.layouts);

        const reads_tag, _ = try program.arms(program.bodyOf(proc));
        const takes, _ = try program.arms(reads_tag);
        if (only_one) {
            const payload_read = (try program.definitionFrom(takes, held)).assign_ref.op;
            try std.testing.expectEqual(LIR.RefOp.Kind.tag_payload_struct, payload_read.kind);
            try program.expectField(takes, payload_read.source, s, 0);
            try program.expectField(takes, b, held, 1);
            try std.testing.expectError(error.TestUnexpectedResult, program.definitionFrom(reads_tag, held));
            // The reads that moved still define what they read.
            try std.testing.expect(program.isInFrame(proc, held) and program.isInFrame(proc, b));
            try std.testing.expect(!program.isInFrame(proc, tag));
        } else {
            try std.testing.expectEqual(tag, (try program.definitionFrom(reads_tag, held)).assign_ref.op.source);
            try std.testing.expectError(error.TestUnexpectedResult, program.definitionFrom(takes, held));
        }
    }
}

test "an arm that takes a tag apart reads the tag itself where another arm needs the state" {
    // `match s.tag { Pair(a, b) if go => { ..s, tag: Pair(a, change(b)) }, _ => s }`
    // with one read of `s.tag` in front of the branch on `go`. The arm that only
    // counts what `b` holds takes nothing out of the tag.
    for ([_]bool{ true, false }) |takes| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.record(&.{ program.list, program.list });
        const tag_layout = try program.result(pair);
        const state_layout = try program.record(&.{ tag_layout, program.list });

        const s = try program.local(state_layout);
        const go = try program.local(.u64);
        const tag = try program.local(tag_layout);
        const held = try program.local(pair);
        const a = try program.local(program.list);
        const b = try program.local(program.list);
        const log = try program.local(program.list);
        const changed = try program.local(program.list);
        const length = try program.local(.u64);
        const new_pair = try program.local(pair);
        const new_tag = try program.local(tag_layout);
        const new_state = try program.local(state_layout);
        const on_pair = if (takes) changes: {
            var rest = try program.build(new_state, &.{ new_tag, log }, try program.ret(new_state));
            rest = try program.field(log, s, 1, try program.build(new_pair, &.{ a, changed }, try program.tag(new_tag, new_pair, rest)));
            rest = try program.field(b, held, 1, try program.lowLevel(changed, .list_reverse, &.{b}, rest));
            break :changes try program.wholePayload(held, tag, try program.field(a, held, 0, rest));
        } else try program.wholePayload(held, tag, try program.field(b, held, 1, try program.lowLevel(length, .list_len, &.{b}, try program.field(log, s, 1, try program.lowLevel(changed, .list_reverse, &.{log}, try program.ret(s))))));
        const guarded = try program.match(tag, on_pair, try program.ret(s));
        const body = try program.field(tag, s, 0, try program.branch(go, guarded, try program.ret(s)));
        const proc = try program.proc(&.{ s, go }, body, state_layout);
        try ForwardAliases.run(std.testing.allocator, &program.store, &program.layouts);

        const wanted, _ = try program.arms(program.bodyOf(proc));
        const reads_tag, _ = try program.arms(wanted);
        const read = program.store.getCFStmt(try program.first(reads_tag, .assign_ref)).assign_ref;
        if (takes) {
            try std.testing.expectEqual(LIR.RefOp.field(s, 0), read.op);
        } else {
            try std.testing.expectEqual(LIR.RefOp.Kind.tag_payload_struct, read.op.kind);
        }
    }
}

test "a field is read again only where something else reads or takes the same field" {
    // `match append(part) { Ok(new) => { new, part }, Err(_) => failed }` with
    // `part = s.a`, where `failed` is `s`, or `{ s.b, part }`, which leaves `s.a`
    // alone.
    for ([_]bool{ true, false }) |needs_field| {
        var program = try TestProgram.init();
        defer program.deinit();
        const append = try program.fallible(program.list);
        const pair = try program.record(&.{ program.list, program.list });
        const s = try program.local(pair);
        const fails = try program.local(.u64);
        const part = try program.local(program.list);
        const outcome = try program.local(append.result);
        const changed = try program.local(program.list);
        const made = try program.local(pair);
        const rest = try program.local(program.list);
        const kept = try program.local(pair);
        const succeeded = try program.payload(changed, outcome, try program.build(made, &.{ changed, part }, try program.ret(made)));
        const failed = if (needs_field) try program.ret(s) else try program.field(rest, s, 1, try program.build(kept, &.{ rest, part }, try program.ret(kept)));
        const call = try program.call(outcome, append.proc, &.{ part, fails }, try program.match(outcome, succeeded, failed));
        const caller = try program.proc(&.{ s, fails }, try program.field(part, s, 0, call), pair);
        try ForwardAliases.run(std.testing.allocator, &program.store, &program.layouts);
        const start = program.bodyOf(caller);
        const given = program.argument(try program.first(start, .assign_call), 0);
        try program.expectField(start, given, s, 0);
        try std.testing.expectEqual(needs_field, given != part);
    }
}

test "a loop's value stored in a record goes by one name after the call" {
    // `match change({ x, y }) { Ok(new) => new, Err(_) => if fails x else made.a }`
    // where `x` is what a loop carries and `made` the record built for the call.
    // Where `x` got another value since, `made.a` is still read.
    for ([_]bool{ false, true }) |is_written| {
        var program = try TestProgram.init();
        defer program.deinit();
        const pair = try program.record(&.{ program.list, program.list });
        const change = try program.fallible(pair);
        const y = try program.local(program.list);
        const z = try program.local(program.list);
        const fails = try program.local(.u64);
        const x = try program.local(program.list);
        const made = try program.local(pair);
        const outcome = try program.local(change.result);
        const changed = try program.local(program.list);
        const again = try program.local(program.list);
        var reads = try program.field(again, made, 0, try program.ret(again));
        if (is_written) reads = try program.set(x, z, reads);
        const failed = try program.branch(fails, try program.ret(x), reads);
        const call = try program.call(outcome, change.proc, &.{ made, fails }, try program.match(outcome, try program.payload(changed, outcome, try program.ret(changed)), failed));
        const body = try program.build(made, &.{ x, y }, call);
        const entered = try program.branch(fails, try program.set(x, y, try program.jump(0)), try program.set(x, z, try program.jump(0)));
        const proc = try program.proc(&.{ y, z, fails }, try program.join(0, &.{x}, body, entered), program.list);
        try ForwardAliases.run(std.testing.allocator, &program.store, &program.layouts);
        const loop = program.store.getCFStmt(try program.first(program.bodyOf(proc), .join)).join;
        _, const after_failure = try program.arms(loop.body);
        _, const read_again = try program.arms(after_failure);
        const returned = program.store.getCFStmt(try program.first(read_again, .ret)).ret.value;
        if (is_written) {
            try program.expectField(read_again, returned, made, 0);
        } else {
            try std.testing.expectEqual(x, returned);
        }
    }
}
