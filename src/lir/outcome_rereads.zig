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
//! A value can also be used again through what it was read out of:
//! `match step({ a: s.a, b: s.b }) { Ok(r) => ..., Err(_) => s }`. There the
//! arm builds `s` again from the parts the record held and from what `s` still
//! holds, so the reads in front of the call are the last uses of those parts.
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

/// One step from a value to what it was read out of.
const Link = struct {
    /// The record or tag union the read looks into.
    container: LocalId,
    part: LIR.RefOp,
};

/// A part of a record or tag union that an arm puts back.
const Refill = struct {
    container: LocalId,
    part: LIR.RefOp,
    /// The local holding the part on that arm.
    value: LocalId,
    /// How many containers around this one the arm needs built again.
    outer: u32,
};

/// The read of `from` in `stmt` reads `to` instead.
const RenamedRead = struct {
    stmt: CFStmtId,
    from: LocalId,
    to: LocalId,

    fn name(self: RenamedRead, local: LocalId) LocalId {
        return if (local == self.from) self.to else local;
    }
};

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
    /// The records and tags built into the current record that lead to the
    /// value being read back, outermost first.
    within: std.ArrayList(LocalId) = .empty,
    /// What that value was read out of, innermost first.
    chain: std.ArrayList(Link) = .empty,
    /// The uses of a container that touch a part of it.
    touching: std.ArrayList(u32) = .empty,
    refills: std.ArrayList(Refill) = .empty,
    /// The containers of the refills being put back together.
    refilled: std.ArrayList(LocalId) = .empty,
    /// Whether arms put parts back into what they were read out of.
    refills_containers: bool = true,
    /// The statements reached from an arm that still read a local named there.
    region: std.AutoArrayHashMapUnmanaged(u32, void) = .empty,
    /// The reads of a container that read the one the arm built instead.
    renamed_reads: std.ArrayList(RenamedRead) = .empty,
    /// The switch on the current call's result.
    result_switch: CFStmtId = undefined, // set for each site
    /// Whether reads were renamed since `order` was built.
    is_stale: bool = false,
    /// Locals added to the procedure.
    added: std.ArrayList(LocalId) = .empty,

    fn deinit(self: *Pass) void {
        self.order.deinit();
        self.aliases.deinit(self.allocator);
        self.between.deinit(self.allocator);
        self.is_between.deinit();
        self.reread.deinit(self.allocator);
        self.before.deinit(self.allocator);
        self.within.deinit(self.allocator);
        self.chain.deinit(self.allocator);
        self.touching.deinit(self.allocator);
        self.refills.deinit(self.allocator);
        self.refilled.deinit(self.allocator);
        self.region.deinit(self.allocator);
        self.renamed_reads.deinit(self.allocator);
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
        if (self.is_stale) {
            const order = try UseOrder.initFromStore(self.allocator, self.store, site.build.proc);
            self.order.deinit();
            self.order = order;
            self.order.join_entry = .keeps_params;
            self.aliases.clearRetainingCapacity();
            try self.collectAliases(site.build.proc);
            self.is_stale = false;
        }
        self.result_switch = site.result_switch;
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
            const added_before = self.added.items.len;
            try self.readBack(arms.items, arm, site.build);
            if (!try self.refillContainers(arm)) {
                self.added.shrinkRetainingCapacity(added_before);
                self.refills_containers = false;
                defer self.refills_containers = true;
                try self.readBack(arms.items, arm, site.build);
            }
            if (self.before.items.len == 0) continue;
            for (self.renamed_reads.items) |read| {
                try BodyClone.renameReads(self.allocator, self.store, read.stmt, read, RenamedRead.name);
                self.is_stale = true;
            }
            const origin = self.store.stmtOrigin(site.build.call);
            var head = arm;
            while (self.before.pop()) |added| {
                var stmt = added;
                BodyClone.linearNextPtr(&stmt).?.* = head;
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

    /// Collect, in `before`, what `arm` reads back out of the record of `build`.
    fn readBack(self: *Pass, arms: []const CFStmtId, arm: CFStmtId, build: Build) Allocator.Error!void {
        const fields = self.store.getCFStmt(build.build).assign_struct.fields;
        // An arm that uses none of what the callee changes can share the
        // rest with it. One that does gets its values back whole.
        const added_before = self.added.items.len;
        self.clearArm();
        self.slots = build.changed;
        try self.rereadFields(arms, arm, build.record, fields, 0);
        if (self.before.items.len == 0 or build.taken == build.changed) return;
        self.added.shrinkRetainingCapacity(added_before);
        self.clearArm();
        self.slots = build.taken;
        try self.rereadFields(arms, arm, build.record, fields, 0);
    }

    fn clearArm(self: *Pass) void {
        self.renamed_reads.clearRetainingCapacity();
        self.reread.clearRetainingCapacity();
        self.before.clearRetainingCapacity();
        self.refills.clearRetainingCapacity();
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
        const reread = try self.rereadValue(arms, arm, root, operand, read);
        const needed = if (self.refills_containers) try self.neededAround(arms, arm, root, operand) else null;
        if (needed) |outer| {
            const value = if (reread) root else value: {
                const part = try self.addLocal(self.store.getLocal(root));
                try self.before.append(self.allocator, .{ .assign_ref = .{ .target = part, .op = read, .next = undefined } });
                break :value part;
            };
            const link = self.chain.items[0];
            try self.refills.append(self.allocator, .{ .container = link.container, .part = link.part, .value = value, .outer = outer });
            return;
        }
        if (reread) return;
        const definition = (self.definitions.of(self.store, root) orelse return).*;
        if (definition != .assign_struct and definition != .assign_tag) return;
        // A record or a tag built into this part, whose own parts are used
        // again.
        const added_before = self.before.items.len;
        const added_locals = self.added.items.len;
        const part = try self.addLocal(self.store.getLocal(root));
        try self.before.append(self.allocator, .{ .assign_ref = .{ .target = part, .op = read, .next = undefined } });
        try self.within.append(self.allocator, root);
        defer _ = self.within.pop();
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

    /// How many containers around the innermost one that `root` was read out of
    /// must be built again on `arm`, because it uses the part of them that holds
    /// `root`'s value. Null when it uses none of them so, or when each arm does:
    /// the caller then keeps the value whatever the call does.
    fn neededAround(self: *Pass, arms: []const CFStmtId, arm: CFStmtId, root: LocalId, operand: LocalId) Allocator.Error!?u32 {
        self.chain.clearRetainingCapacity();
        var part = root;
        while (self.linkOf(part)) |link| {
            if (!try self.staysSince(link.container, part, root, operand)) break;
            try self.chain.append(self.allocator, link);
            part = link.container;
        }
        const outer = try self.outermostUsed(arm) orelse return null;
        for (arms) |other| {
            if (try self.outermostUsed(other) == null) return outer;
        }
        return null;
    }

    /// What `part` was read out of, where that can be built again.
    fn linkOf(self: *const Pass, part: LocalId) ?Link {
        const definition = self.definitions.of(self.store, part) orelse return null;
        if (definition.* != .assign_ref) return null;
        const op = definition.assign_ref.op;
        const container = self.definitions.rootOf(self.store, op.source);
        if (!sameShape(self.store, container, op.source)) return null;
        const holder = self.store.getLocal(container);
        const value = self.store.getLocal(part);
        if (holder.dyn != null or holder.product != .none or value.dyn != null or value.product != .none) return null;
        const layout = self.layouts.getLayout(holder.layout_idx);
        const stored = switch (op.kind) {
            .field => stored: {
                if (layout.tag != .struct_) return null;
                break :stored self.layouts.getStructFieldLayoutByOriginalIndex(layout.getStruct().idx, op.index);
            },
            .tag_payload_struct => stored: {
                if (layout.tag != .tag_union) return null;
                break :stored self.layouts.getTagUnionInfo(layout).variants.get(op.variant_index).payload_layout;
            },
            .local, .discriminant, .tag_payload, .list_reinterpret, .nominal => return null,
        };
        if (stored != value.layout_idx) return null;
        return .{ .container = container, .part = op.withSource(container) };
    }

    /// Whether `container` holds the same value from the read of `part` out of
    /// it until the switch on the call's result. `part` leads to `operand`,
    /// which names `root`'s value.
    fn staysSince(self: *Pass, container: LocalId, part: LocalId, root: LocalId, operand: LocalId) Allocator.Error!bool {
        for (self.between.items) |stmt| {
            if (self.order.defines(stmt, container)) return false;
        }
        if (!try self.followsRoot(container, part) or !try self.followsRoot(container, root) or !try self.followsRoot(container, operand)) return false;
        for (self.chain.items) |link| {
            if (!try self.followsRoot(container, link.container)) return false;
        }
        for (self.within.items) |built| {
            if (!try self.followsRoot(container, built)) return false;
        }
        return true;
    }

    /// The position in `chain` of the outermost container whose link `arm` uses.
    fn outermostUsed(self: *Pass, arm: CFStmtId) Allocator.Error!?u32 {
        var position = self.chain.items.len;
        while (position > 0) {
            position -= 1;
            const container = self.chain.items[position].container;
            if (try self.usesLink(arm, container, position)) return @intCast(position);
            for (self.aliasesOf(container)) |entry| {
                if (try self.namesRoot(container, entry.alias) and try self.usesLink(arm, entry.alias, position)) return @intCast(position);
            }
        }
        return null;
    }

    /// Whether `arm` uses `local`, which names the container of the link at
    /// `position`, other than for its other parts.
    fn usesLink(self: *Pass, arm: CFStmtId, local: LocalId, position: usize) Allocator.Error!bool {
        self.touching.clearRetainingCapacity();
        for (self.order.topology.reads_of.row(local)) |use| {
            if (self.touchesLink(use, position)) try self.touching.append(self.allocator, use);
        }
        const stmt: u32 = @backingInt(arm);
        if (std.mem.findScalar(u32, self.touching.items, stmt) != null) return true;
        if (self.touching.items.len == 0 or self.order.defines(stmt, local)) return false;
        try self.order.markAmong(local, self.touching.items);
        return self.order.after(stmt, local);
    }

    fn touchesLink(self: *const Pass, use: u32, position: usize) bool {
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(use));
        if (stmt.* != .assign_ref) return true;
        const op = stmt.assign_ref.op;
        const part = self.chain.items[position].part;
        switch (op.kind) {
            .discriminant => return false,
            .field => if (part.kind != .field or op.index != part.index) return false,
            .local, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => {},
        }
        if (position == 0 or op.kind != part.kind) return true;
        for (self.order.topology.reads_of.row(stmt.assign_ref.target)) |inner| {
            if (self.touchesLink(inner, position - 1)) return true;
        }
        return false;
    }

    /// Build the containers in `refills` again, each from the parts put back
    /// into it and what it still holds of the others.
    fn refillContainers(self: *Pass, arm: CFStmtId) Allocator.Error!bool {
        while (self.refills.items.len != 0) {
            // A container that lies in another one is built before it.
            var container = self.refills.items[0].container;
            var depth = self.depthOf(container);
            for (self.refills.items[1..]) |refill| {
                if (refill.container == container) continue;
                const other = self.depthOf(refill.container);
                if (other > depth) {
                    container = refill.container;
                    depth = other;
                }
            }
            const held = self.store.getLocal(container);
            const layout = self.layouts.getLayout(held.layout_idx);
            self.refilled.clearRetainingCapacity();
            var outer: u32 = 0;
            const target = try self.addLocal(held);
            if (layout.tag == .struct_) {
                const struct_idx = layout.getStruct().idx;
                const product = ProductFields.of(self.store, self.layouts, container).?;
                var count: u32 = 0;
                for (0..product.len()) |position| {
                    if (!product.at(@intCast(position)).is_padding) count += 1;
                }
                const fields = try self.allocator.alloc(LocalId, count);
                defer self.allocator.free(fields);
                for (fields, 0..) |*field, index| {
                    if (try self.takeRefill(container, @intCast(index), &outer)) |value| {
                        field.* = value;
                        continue;
                    }
                    const field_layout = self.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, @intCast(index));
                    field.* = try self.addLocal(.{ .layout_idx = field_layout });
                    try self.before.append(self.allocator, .{ .assign_ref = .{ .target = field.*, .op = .field(container, @intCast(index)), .next = undefined } });
                }
                try self.before.append(self.allocator, .{ .assign_struct = .{ .target = target, .fields = try self.store.addLocalSpan(fields), .next = undefined } });
            } else {
                const part = for (self.refills.items) |refill| {
                    if (refill.container == container) break refill.part;
                } else unreachable; // `container` came from `refills`
                const payload = (try self.takeRefill(container, 0, &outer)).?;
                try self.before.append(self.allocator, .{ .assign_tag = .{
                    .target = target,
                    .variant_index = part.variant_index,
                    .discriminant = part.tag_discriminant,
                    .payload = payload,
                    .next = undefined,
                } });
            }
            for (self.refilled.items) |rebuilt| {
                if (!try self.rename(arm, rebuilt, target)) return false;
                for (self.aliasesOf(rebuilt)) |entry| {
                    if (try self.namesRoot(rebuilt, entry.alias) and !try self.rename(arm, entry.alias, target)) return false;
                }
            }
            if (outer != 0) {
                const link = self.linkOf(container).?;
                try self.refills.append(self.allocator, .{ .container = link.container, .part = link.part, .value = target, .outer = outer - 1 });
            }
        }
        return true;
    }

    /// Note that `arm` reads `target` where it reads `local`. False where some
    /// such read can also be reached without `arm`.
    fn rename(self: *Pass, arm: CFStmtId, local: LocalId, target: LocalId) Allocator.Error!bool {
        if (!try self.usedFrom(arm, local)) return true;
        self.region.clearRetainingCapacity();
        try self.region.put(self.allocator, @backingInt(arm), {});
        var index: usize = 0;
        while (index < self.region.count()) : (index += 1) {
            const stmt = self.region.keys()[index];
            if (self.order.reads(stmt, local)) try self.renamed_reads.append(self.allocator, .{ .stmt = @fromBackingInt(stmt), .from = local, .to = target });
            if (self.order.defines(stmt, local)) continue;
            const Successors = struct {
                pass: *Pass,
                local: LocalId,
                failure: ?Allocator.Error = null,

                fn note(successors: *@This(), successor: u32) void {
                    if (successors.failure != null) return;
                    successors.add(successor) catch |err| {
                        successors.failure = err;
                    };
                }

                fn add(successors: *@This(), successor: u32) Allocator.Error!void {
                    if (try successors.pass.usedFrom(@fromBackingInt(successor), successors.local)) try successors.pass.region.put(successors.pass.allocator, successor, {});
                }
            };
            var successors = Successors{ .pass = self, .local = local };
            if (UseOrder.forEachSuccessor(self.store, self.order.topology.tables, stmt, &successors, Successors.note)) return false;
            if (successors.failure) |failure| return failure;
        }
        for (self.region.keys()) |stmt| {
            for (self.order.topology.preds.rowAt(stmt)) |pred| {
                if (stmt == @backingInt(arm)) {
                    if (pred != @backingInt(self.result_switch)) return false;
                } else if (!self.region.contains(pred) or self.order.defines(pred, local)) return false;
            }
        }
        return true;
    }

    /// Take the part at `index` of `container` out of `refills`, raising
    /// `outer` to what the arm needs around the container.
    fn takeRefill(self: *Pass, container: LocalId, index: u32, outer: *u32) Allocator.Error!?LocalId {
        var value: ?LocalId = null;
        var position: usize = 0;
        while (position < self.refills.items.len) {
            const refill = self.refills.items[position];
            if (refill.part.index != index or !self.samePlace(refill.container, container)) {
                position += 1;
                continue;
            }
            value = refill.value;
            outer.* = @max(outer.*, refill.outer);
            if (std.mem.findScalar(LocalId, self.refilled.items, refill.container) == null) try self.refilled.append(self.allocator, refill.container);
            _ = self.refills.swapRemove(position);
        }
        return value;
    }

    /// Whether two containers of refills are one, read out of the same place.
    fn samePlace(self: *const Pass, a: LocalId, b: LocalId) bool {
        if (a == b) return true;
        const left = self.linkOf(a) orelse return false;
        const right = self.linkOf(b) orelse return false;
        return left.part.kind == right.part.kind and left.part.index == right.part.index and
            left.part.variant_index == right.part.variant_index and self.samePlace(left.container, right.container);
    }

    /// How many containers `local` lies in.
    fn depthOf(self: *const Pass, local: LocalId) u32 {
        var depth: u32 = 0;
        var part = local;
        while (self.linkOf(part)) |link| {
            depth += 1;
            part = link.container;
        }
        return depth;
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
