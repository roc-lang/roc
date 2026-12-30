//! Reads values back out of a record a call was given, where the call's
//! outcome says the caller still needs them.
//!
//! `match step({ a, b }) { Ok(r) => ..., Err(_) => use(a, b) }` builds a record
//! only to pass it, and uses the values it was built from again when `step`
//! fails. That later use keeps both lists shared while `step` runs, so `step`
//! copies the list it changes even when it succeeds. The record holds the same
//! two values, and a procedure that leaves its argument whole on an outcome can
//! hand it back there (design.md "Outcome-Conditioned Argument Restitution").
//! So on each arm that uses such a value again, this pass defines the local
//! holding it again by reading it out of the record: the value's last use before
//! the call is then building the record, and ARC moves it in.
//!
//! Every definition added here gives a local the value it already has.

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

/// A record one statement builds and one direct call is passed.
pub const Build = struct {
    proc: LIR.LirProcSpecId,
    record: LocalId,
    build: CFStmtId,
    call: CFStmtId,
    /// The record's ownership slots whose value the callee can consume. A
    /// callee that only reads a slot borrows it, and shares nothing.
    taken: u64,
    /// Those of them the callee can update in place. Sharing any other with it
    /// copies nothing.
    changed: u64,
};

/// Read back what each of `builds` holds on the arms that use it again.
/// `definitions` names each local's single defining statement, by local id.
/// The builds of one procedure lie together.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    builds: []const Build,
    definitions: Definitions,
) Allocator.Error!void {
    var start: usize = 0;
    while (start < builds.len) {
        var end = start + 1;
        while (end < builds.len and builds[end].proc == builds[start].proc) end += 1;
        try runProc(allocator, store, layouts, builds[start..end], definitions);
        start = end;
    }
}

/// Each local's single defining statement.
pub const Definitions = struct {
    /// A statement id by local id, or one of the two marks below.
    by_local: []const u32,
    none: u32,
    many: u32,

    fn of(self: Definitions, store: *const LirStore, local: LocalId) ?*const LIR.CFStmt {
        if (@backingInt(local) >= self.by_local.len) return null;
        const definition = self.by_local[@backingInt(local)];
        if (definition == self.none or definition == self.many) return null;
        return store.getCFStmtImmediate(@fromBackingInt(definition));
    }

    /// The local whose value `local` names, through aliases with one
    /// definition.
    fn rootOf(self: Definitions, store: *const LirStore, local: LocalId) LocalId {
        var root = local;
        while (self.of(store, root)) |stmt| {
            if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .local) break;
            const source = stmt.assign_ref.op.source;
            if (source == root or !sameShape(store, source, root)) break;
            root = source;
        }
        return root;
    }
};

/// Whether two locals hold one value the same way.
fn sameShape(store: *const LirStore, a: LocalId, b: LocalId) bool {
    const left = store.getLocal(a);
    const right = store.getLocal(b);
    return left.layout_idx == right.layout_idx and left.product == right.product and left.dyn == null and right.dyn == null;
}

/// A call whose result a switch decides, with the record built for it.
const Site = struct {
    build: Build,
    result_switch: CFStmtId,
};

/// `alias` has one definition, an alias of `root`'s value.
const Alias = struct {
    root: LocalId,
    alias: LocalId,

    fn lessThan(_: void, lhs: Alias, rhs: Alias) bool {
        if (lhs.root != rhs.root) return @backingInt(lhs.root) < @backingInt(rhs.root);
        return @backingInt(lhs.alias) < @backingInt(rhs.alias);
    }
};

fn runProc(
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    builds: []const Build,
    definitions: Definitions,
) Allocator.Error!void {
    var sites = std.ArrayList(Site).empty;
    defer sites.deinit(allocator);
    for (builds) |build| {
        const call = store.getCFStmtImmediate(build.call).assign_call;
        const result_switch = try arc_solve.findResultSwitch(allocator, store, layouts, call.target, call.next, .absent) orelse continue;
        try sites.append(allocator, .{ .build = build, .result_switch = result_switch });
    }
    if (sites.items.len == 0) return;
    var pass = Pass{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .definitions = definitions,
        .is_between = .init(allocator),
        .order = try UseOrder.initFromStore(allocator, store, builds[0].proc),
    };
    defer pass.deinit();
    pass.order.join_entry = .keeps_params;
    try pass.collectAliases(builds[0].proc);
    for (sites.items) |site| try pass.rereadAt(site);
    try BodyClone.addFrameLocals(allocator, store, builds[0].proc, pass.added.items);
}

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    definitions: Definitions,
    order: UseOrder,
    /// Sorted by root.
    aliases: std.ArrayList(Alias) = .empty,
    /// The statements between the current site's build and its switch.
    between: std.ArrayList(u32) = .empty,
    is_between: collections.DenseMap(CFStmtId, void),
    /// The ownership slots of the current record to read back.
    slots: u64 = 0,
    /// The locals read back on the current arm.
    reread: std.ArrayList(LocalId) = .empty,
    /// The definitions going before the current arm.
    before: std.ArrayList(LIR.CFStmt) = .empty,
    /// Locals added to the procedure.
    added: std.ArrayList(LocalId) = .empty,

    fn deinit(self: *Pass) void {
        self.order.deinit();
        self.aliases.deinit(self.allocator);
        self.between.deinit(self.allocator);
        self.is_between.deinit();
        self.reread.deinit(self.allocator);
        self.before.deinit(self.allocator);
        self.added.deinit(self.allocator);
    }

    fn collectAliases(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        var walk = try BodyClone.ReachableStmts.initWithAllocator(self.store, self.store.getProcSpecImmediate(proc_id).body.get().?, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .local) continue;
            const alias = stmt.assign_ref.target;
            if (!self.countsValue(alias)) continue;
            const root = self.definitions.rootOf(self.store, alias);
            if (root != alias) try self.aliases.append(self.allocator, .{ .root = root, .alias = alias });
        }
        std.mem.sort(Alias, self.aliases.items, {}, Alias.lessThan);
    }

    fn countsValue(self: *const Pass, local: LocalId) bool {
        const value = self.store.getLocal(local);
        return value.dyn == null and self.layouts.layoutContainsRefcounted(self.layouts.getLayout(value.layout_idx));
    }

    fn aliasesOf(self: *const Pass, root: LocalId) []const Alias {
        var low: usize = 0;
        var high = self.aliases.items.len;
        while (low < high) {
            const middle = low + (high - low) / 2;
            if (@backingInt(self.aliases.items[middle].root) < @backingInt(root)) low = middle + 1 else high = middle;
        }
        var end = low;
        while (end < self.aliases.items.len and self.aliases.items[end].root == root) end += 1;
        return self.aliases.items[low..end];
    }

    /// Whether `local`'s value is read once control enters `arm`.
    fn usedFrom(self: *Pass, arm: CFStmtId, local: LocalId) Allocator.Error!bool {
        const stmt: u32 = @backingInt(arm);
        if (self.order.reads(stmt, local)) return true;
        if (self.order.defines(stmt, local)) return false;
        return self.order.usesAfter(stmt, local);
    }

    /// Whether `alias` still names `root`'s value wherever it is read: nothing
    /// reads it after a statement that gives `root` another value.
    fn followsRoot(self: *Pass, root: LocalId, alias: LocalId) Allocator.Error!bool {
        for (self.order.topology.defs_of.row(root)) |definition| {
            if (try self.order.usesAfter(definition, alias)) return false;
        }
        return true;
    }

    fn rereadAt(self: *Pass, site: Site) Allocator.Error!void {
        if (!try self.collectBetween(site)) return;

        var arms = std.ArrayList(CFStmtId).empty;
        defer arms.deinit(self.allocator);
        {
            const result_switch = self.store.getCFStmtImmediate(site.result_switch).switch_stmt;
            const branches = self.store.getCFSwitchBranches(result_switch.branches);
            for (0..branches.len) |index| try self.addArm(&arms, GuardedList.at(branches, index).body);
            try self.addArm(&arms, result_switch.default_branch);
        }
        // A record used again after the call keeps what it holds anyway.
        for (arms.items) |arm| {
            if (try self.usedFrom(arm, site.build.record)) return;
        }
        for (arms.items) |arm| {
            self.reread.clearRetainingCapacity();
            self.before.clearRetainingCapacity();
            const fields = self.store.getCFStmt(site.build.build).assign_struct.fields;
            // An arm that uses none of what the callee changes can share the
            // rest with it. One that does gets its values back whole.
            const added_before = self.added.items.len;
            self.slots = site.build.changed;
            try self.rereadFields(arms.items, arm, site.build.record, fields, 0);
            if (self.before.items.len == 0) continue;
            if (site.build.taken != site.build.changed) {
                self.added.shrinkRetainingCapacity(added_before);
                self.reread.clearRetainingCapacity();
                self.before.clearRetainingCapacity();
                self.slots = site.build.taken;
                try self.rereadFields(arms.items, arm, site.build.record, fields, 0);
            }
            const origin = self.store.stmtOrigin(site.build.call);
            var head = arm;
            while (self.before.pop()) |added| {
                var stmt = added;
                stmt.assign_ref.next = head;
                head = try self.store.addCFStmt(stmt, origin);
            }
            const Redirect = struct {
                from: CFStmtId,
                to: CFStmtId,
                fn resolve(ctx: @This(), successor: CFStmtId) CFStmtId {
                    return if (successor == ctx.from) ctx.to else successor;
                }
            };
            BodyClone.redirectSuccessors(self.store, site.result_switch, Redirect{ .from = arm, .to = head }, Redirect.resolve);
        }
    }

    /// Collect an arm that goes on with the program, once.
    fn addArm(self: *Pass, arms: *std.ArrayList(CFStmtId), arm: CFStmtId) Allocator.Error!void {
        switch (self.store.getCFStmtImmediate(arm).*) {
            .crash, .runtime_error, .comptime_exhaustiveness_failed => return,
            else => {},
        }
        if (std.mem.findScalar(CFStmtId, arms.items, arm) == null) try arms.append(self.allocator, arm);
    }

    /// Collect the statements that can run between building the record and the
    /// switch on the call's result. False when another path reaches them.
    fn collectBetween(self: *Pass, site: Site) Allocator.Error!bool {
        self.between.clearRetainingCapacity();
        self.is_between.clearRetainingCapacity();
        try self.is_between.put(site.result_switch, {});
        try self.between.append(self.allocator, @backingInt(site.result_switch));
        var index: usize = 0;
        while (index < self.between.items.len) : (index += 1) {
            const preds = self.order.topology.preds.rowAt(self.between.items[index]);
            if (preds.len == 0) return false;
            for (preds) |pred| {
                if (pred == @backingInt(site.build.build)) continue;
                const entry = try self.is_between.getOrPut(@fromBackingInt(@intCast(pred)));
                if (!entry.found_existing) try self.between.append(self.allocator, pred);
            }
        }
        return true;
    }

    /// Read back, into `before`, the fields of `record` that `arm` uses again.
    /// `fields` are the locals it was built from, and `first_slot` is where its
    /// ownership slots start in the record the call was given, null where it
    /// lies inside a tag.
    fn rereadFields(
        self: *Pass,
        arms: []const CFStmtId,
        arm: CFStmtId,
        record: LocalId,
        fields: LIR.LocalSpan,
        first_slot: ?u32,
    ) Allocator.Error!void {
        const product = ProductFields.of(self.store, self.layouts, record) orelse return;
        if (product.shape != null) return;
        for (0..fields.len) |position| {
            const operand = GuardedList.at(self.store.getLocalSpan(fields), position);
            if (!self.countsValue(operand)) continue;
            const slot = if (first_slot) |first| first + product.slotBase(@intCast(position)) else null;
            if (slot) |first| {
                const count = self.layouts.ownershipSlotCount(self.store.getLocal(operand).layout_idx);
                if (!self.wantsWithin(first, count)) continue;
            }
            try self.rereadPart(arms, arm, operand, LIR.RefOp.field(record, @intCast(position)), slot);
        }
    }

    /// Read back, into `before`, what `arm` uses again of the part `read` reads
    /// out of the record the call was given, which `operand` was built into.
    fn rereadPart(
        self: *Pass,
        arms: []const CFStmtId,
        arm: CFStmtId,
        operand: LocalId,
        read: LIR.RefOp,
        slot: ?u32,
    ) Allocator.Error!void {
        const root = self.definitions.rootOf(self.store, operand);
        if (try self.rereadValue(arms, arm, root, operand, read)) return;
        const definition = (self.definitions.of(self.store, root) orelse return).*;
        if (definition != .assign_struct and definition != .assign_tag) return;
        // A record or a tag built into this part, whose own parts are used
        // again.
        const added_before = self.before.items.len;
        const added_locals = self.added.items.len;
        const part = try self.addLocal(self.store.getLocal(root));
        try self.before.append(self.allocator, .{ .assign_ref = .{ .target = part, .op = read, .next = undefined } });
        if (definition == .assign_struct) {
            try self.rereadFields(arms, arm, part, definition.assign_struct.fields, slot);
        } else if (self.payloadRead(part, definition.assign_tag)) |payload_read| {
            // A tag's payload lies behind the slots of the union, and the
            // callee can update it with them.
            try self.rereadPart(arms, arm, definition.assign_tag.payload.?, payload_read, null);
        }
        if (self.before.items.len == added_before + 1) {
            self.before.shrinkRetainingCapacity(added_before);
            self.added.shrinkRetainingCapacity(added_locals);
        }
    }

    /// The read of the payload `tag` built its variant with out of `value`, null
    /// where the variant holds nothing counted in one piece.
    fn payloadRead(self: *const Pass, value: LocalId, tag: @FieldType(LIR.CFStmt, "assign_tag")) ?LIR.RefOp {
        const payload = tag.payload orelse return null;
        if (!self.countsValue(payload)) return null;
        const union_layout = self.layouts.getLayout(self.store.getLocal(value).layout_idx);
        if (union_layout.tag != .tag_union) return null;
        const stored = self.layouts.getTagUnionInfo(union_layout).variants.get(tag.variant_index).payload_layout;
        if (self.store.getLocal(payload).layout_idx != stored) return null;
        const variant: layout_mod.VariantIndex = @intCast(tag.variant_index);
        const discriminant: layout_mod.VariantIndex = @intCast(tag.discriminant);
        return if (self.layouts.getLayout(stored).tag == .struct_)
            LIR.RefOp.tagPayloadStruct(value, variant, discriminant)
        else
            LIR.RefOp.tagPayload(value, 0, variant, discriminant);
    }

    fn wantsWithin(self: *const Pass, first: u32, count: u32) bool {
        return (self.slots >> @intCast(first)) & arc_read_slots.allSlots(count) != 0;
    }

    /// Read `root`'s value back through `read` into the locals naming it that
    /// `arm` uses. Nothing is read back when every arm uses
    /// one: the caller then keeps the value whatever the call does. False when
    /// `arm` uses none.
    fn rereadValue(
        self: *Pass,
        arms: []const CFStmtId,
        arm: CFStmtId,
        root: LocalId,
        operand: LocalId,
        read: LIR.RefOp,
    ) Allocator.Error!bool {
        if (std.mem.findScalar(LocalId, self.reread.items, root) != null) return true;
        if (!try self.namesRoot(root, operand)) return false;
        for (self.between.items) |stmt| {
            if (self.order.defines(stmt, root)) return false;
        }
        for (arms) |other| {
            if (!try self.namedFrom(other, root)) break;
        } else return true;
        var first: ?LocalId = null;
        if (try self.usedFrom(arm, root)) try self.defineAgain(&first, root, read);
        for (self.aliasesOf(root)) |entry| {
            if (try self.namesRoot(root, entry.alias) and try self.usedFrom(arm, entry.alias)) try self.defineAgain(&first, entry.alias, read);
        }
        if (first == null) return false;
        try self.reread.append(self.allocator, root);
        return true;
    }

    fn namesRoot(self: *Pass, root: LocalId, local: LocalId) Allocator.Error!bool {
        return local == root or try self.followsRoot(root, local);
    }

    /// Whether `arm` uses `root`'s value through any local naming it.
    fn namedFrom(self: *Pass, arm: CFStmtId, root: LocalId) Allocator.Error!bool {
        if (try self.usedFrom(arm, root)) return true;
        for (self.aliasesOf(root)) |entry| {
            if (try self.usedFrom(arm, entry.alias)) return true;
        }
        return false;
    }

    fn defineAgain(self: *Pass, first: *?LocalId, local: LocalId, read: LIR.RefOp) Allocator.Error!void {
        const op = if (first.*) |defined| LIR.RefOp.local(defined) else read;
        if (first.* == null) first.* = local;
        try self.before.append(self.allocator, .{ .assign_ref = .{ .target = local, .op = op, .next = undefined } });
    }

    fn addLocal(self: *Pass, value: LIR.Local) Allocator.Error!LocalId {
        const local = try self.store.addLocal(value);
        try self.added.append(self.allocator, local);
        return local;
    }
};
