//! Lets each call that is given a field read the field itself.
//!
//! `if quick a(s.items) else b(s.items)` can reach ARC as one read of
//! `s.items` in front of both calls, and so can two calls where the second runs
//! only after the first failed. A read is either a look at the field or takes
//! it out of its record, and what it takes comes back at the switch on the
//! result of the one call it was taken for (design.md "Outcome-Conditioned
//! Argument Restitution"). One read serving two calls can do neither for both,
//! so it is a look, and each call shares the list with the record it lies in.
//! Reading the field right before each call gives each its own.
//!
//! The field is read again only where the record cannot have changed since the
//! first read: everything between the two reads fields of the record, or does
//! not touch it.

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

/// A call given what `read` reads out of a field.
const Site = struct {
    call: CFStmtId,
    read: CFStmtId,

    fn lessThan(_: void, a: Site, b: Site) bool {
        if (a.call != b.call) return @backingInt(a.call) < @backingInt(b.call);
        return @backingInt(a.read) < @backingInt(b.read);
    }
};

/// How the calls of the procedure use one field read.
const Uses = struct {
    calls: u32 = 0,
    /// Some call's result says which of several outcomes came back.
    has_outcomes: bool = false,
    /// The calls that can read the field themselves.
    sites: u32 = 0,
    /// Whether that is every use of the read.
    is_dead: bool = false,
};

/// Reads kept from one procedure to the next.
pub const CallFieldReads = struct {
    allocator: Allocator,
    /// The reads in question, by the local they define.
    reads: collections.DenseMap(LocalId, CFStmtId),
    uses: collections.DenseMap(LocalId, Uses),
    sites: std.ArrayList(Site) = .empty,
    /// The record a read reads, and what holds it.
    holders: std.ArrayList(LocalId) = .empty,
    between: std.ArrayList(u32) = .empty,
    is_between: collections.DenseMap(u32, void),
    args: std.ArrayList(LocalId) = .empty,
    added: std.ArrayList(LocalId) = .empty,
    /// The reads nothing reads any more.
    dead: std.ArrayList(CFStmtId) = .empty,
    /// The statements that hold the calls given their own reads.
    moved: std.ArrayList(CFStmtId) = .empty,

    pub fn init(allocator: Allocator) CallFieldReads {
        return .{ .allocator = allocator, .reads = .init(allocator), .uses = .init(allocator), .is_between = .init(allocator) };
    }

    pub fn deinit(self: *CallFieldReads) void {
        self.reads.deinit();
        self.uses.deinit();
        self.sites.deinit(self.allocator);
        self.holders.deinit(self.allocator);
        self.between.deinit(self.allocator);
        self.is_between.deinit();
        self.args.deinit(self.allocator);
        self.added.deinit(self.allocator);
        self.dead.deinit(self.allocator);
        self.moved.deinit(self.allocator);
    }

    /// Give each of `calls` in the procedure `proc_id` its own read of every
    /// field of `reads` it shares with another. Each of `reads` is the only
    /// definition of its target. The reads left without a use are in `dead`
    /// then, and the statements that now hold calls in `moved`.
    pub fn run(self: *CallFieldReads, store: *LirStore, layouts: *const layout_mod.Store, proc_id: LIR.LirProcSpecId, reads: []const CFStmtId, calls: []const CFStmtId) Allocator.Error!void {
        self.dead.clearRetainingCapacity();
        self.moved.clearRetainingCapacity();
        if (reads.len == 0 or calls.len < 2) return;
        self.reads.clearRetainingCapacity();
        self.uses.clearRetainingCapacity();
        for (reads) |read| try self.reads.put(store.getCFStmtImmediate(read).assign_ref.target, read);
        var shared = false;
        for (calls) |call| {
            const assign = store.getCFStmtImmediate(call).assign_call;
            const has_outcomes = BodyClone.returnsVariants(layouts, store.getProcSpecImmediate(assign.proc).*);
            const args = store.getLocalSpan(assign.args);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                if (!self.reads.contains(arg) or isRepeated(args, position)) continue;
                const entry = try self.uses.getOrPut(arg);
                if (!entry.found_existing) entry.value_ptr.* = .{};
                entry.value_ptr.calls += 1;
                entry.value_ptr.has_outcomes = entry.value_ptr.has_outcomes or has_outcomes;
                shared = shared or (entry.value_ptr.calls > 1 and entry.value_ptr.has_outcomes);
            }
        }
        if (!shared) return;
        try self.collectSites(store, proc_id, calls);
        try self.readAtSites(store, proc_id);
    }

    fn isRepeated(args: anytype, position: usize) bool {
        for (0..position) |earlier| {
            if (GuardedList.at(args, earlier) == GuardedList.at(args, position)) return true;
        }
        return false;
    }

    fn collectSites(self: *CallFieldReads, store: *const LirStore, proc_id: LIR.LirProcSpecId, calls: []const CFStmtId) Allocator.Error!void {
        var order = try UseOrder.initFromStore(self.allocator, store, proc_id);
        defer order.deinit();
        self.sites.clearRetainingCapacity();
        for (calls) |call| {
            const args = store.getLocalSpan(store.getCFStmtImmediate(call).assign_call.args);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                const uses = self.uses.get(arg) orelse continue;
                if (uses.calls < 2 or !uses.has_outcomes or isRepeated(args, position)) continue;
                const read = self.reads.get(arg).?;
                if (!try self.canReadAt(store, &order, read, call)) continue;
                try self.sites.append(self.allocator, .{ .call = call, .read = read });
                const entry = self.uses.getPtr(arg).?;
                entry.sites += 1;
                if (entry.sites != order.topology.reads_of.row(arg).len) continue;
                entry.is_dead = true;
                try self.dead.append(self.allocator, read);
            }
        }
        // A field something else uses too keeps its one read: the calls can
        // hand back what that read took.
        var kept: usize = 0;
        for (self.sites.items) |site| {
            if (!self.uses.get(store.getCFStmtImmediate(site.read).assign_ref.target).?.is_dead) continue;
            self.sites.items[kept] = site;
            kept += 1;
        }
        self.sites.shrinkRetainingCapacity(kept);
    }

    /// Whether nothing between `read` and `call` can change the record `read`
    /// reads, or take it away.
    fn canReadAt(self: *CallFieldReads, store: *const LirStore, order: *const UseOrder, read: CFStmtId, call: CFStmtId) Allocator.Error!bool {
        self.holders.clearRetainingCapacity();
        var holder = store.getCFStmtImmediate(read).assign_ref.op.source;
        while (true) {
            if (std.mem.findScalar(LocalId, self.holders.items, holder) != null) return false;
            try self.holders.append(self.allocator, holder);
            const definitions = order.topology.defs_of.row(holder);
            if (definitions.len != 1) break;
            const definition = store.getCFStmtImmediate(@fromBackingInt(definitions[0]));
            if (definition.* != .assign_ref) break;
            holder = definition.assign_ref.op.source;
        }
        self.between.clearRetainingCapacity();
        self.is_between.clearRetainingCapacity();
        try self.between.append(self.allocator, @backingInt(call));
        var index: usize = 0;
        while (index < self.between.items.len) : (index += 1) {
            const stmt = self.between.items[index];
            if (index != 0 and !self.leavesHolders(store, order, stmt)) return false;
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

    fn leavesHolders(self: *const CallFieldReads, store: *const LirStore, order: *const UseOrder, stmt: u32) bool {
        const only_looks = store.getCFStmtImmediate(@fromBackingInt(stmt)).* == .assign_ref;
        for (self.holders.items) |holder| {
            if (order.defines(stmt, holder) or (!only_looks and order.reads(stmt, holder))) return false;
        }
        return true;
    }

    fn readAtSites(self: *CallFieldReads, store: *LirStore, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        std.mem.sort(Site, self.sites.items, {}, Site.lessThan);
        self.added.clearRetainingCapacity();
        var start: usize = 0;
        while (start < self.sites.items.len) {
            const call_id = self.sites.items[start].call;
            var end = start + 1;
            while (end < self.sites.items.len and self.sites.items[end].call == call_id) end += 1;
            const sites = self.sites.items[start..end];
            start = end;
            var call = store.getCFStmt(call_id);
            const origin = store.stmtOrigin(call_id);
            self.args.clearRetainingCapacity();
            const args = store.getLocalSpan(call.assign_call.args);
            for (0..args.len) |position| try self.args.append(self.allocator, GuardedList.at(args, position));
            const first_added = self.added.items.len;
            for (sites) |site| {
                const field = store.getCFStmtImmediate(site.read).assign_ref.target;
                const own = try store.addLocal(store.getLocal(field));
                try self.added.append(self.allocator, own);
                for (self.args.items) |*arg| {
                    if (arg.* == field) arg.* = own;
                }
            }
            call.assign_call.args = try store.addLocalSpan(self.args.items);
            var next = try store.addCFStmt(call, origin);
            try self.moved.append(self.allocator, next);
            for (sites, 0..) |site, index| {
                var read = store.getCFStmt(site.read);
                read.assign_ref.target = self.added.items[first_added + index];
                read.assign_ref.next = next;
                if (index + 1 < sites.len) {
                    next = try store.addCFStmt(read, origin);
                } else try store.replaceCFStmt(call_id, read, origin);
            }
        }
        try BodyClone.addFrameLocals(self.allocator, store, proc_id, self.added.items);
    }
};
