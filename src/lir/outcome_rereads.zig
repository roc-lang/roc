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
//! `match step({ a: s.a, b: s.b }) { Ok(r) => ..., Err(_) => s }`. There each
//! use of `s` on the arm builds it again from the parts the record held and from
//! what `s` still holds, and each read of `s.a` reads it out of the record, so the
//! reads in front of the call are the last uses of those parts.
//!
//! The same is done for a value inside a tag built for the call, as in
//! `step(Wrap(a, b))`: it is read back out of the tag's payload.
//!
//! A call can also be given one list of a tag that holds two, as in
//! `match s.tag { Pair(a, b) => match step(b) { Ok(new) => ..., Err(_) => s } }`.
//! Ownership has one unit for all a tag holds, so taking `b` leaves the tag
//! without `a` too, and what is left of it can only be read before that. There
//! `a` is read in front of the call, and each use of the tag on the arm builds
//! it again from `a` and from `b`, which the call handed back.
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
const Link = @import("place_uses.zig").Link;
const PlaceUses = @import("place_uses.zig").PlaceUses;

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const ProductFields = arc_dismantle.ProductFields;

/// A record or tag one statement builds and one direct call is passed, or
/// a value read out of a tag that is.
pub const Build = struct {
    proc: LIR.LirProcSpecId,
    value: LocalId,
    /// The statement that builds it, or the call where it was not built.
    build: CFStmtId,
    call: CFStmtId,
    /// The value's ownership slots the callee can update in place. Sharing any
    /// other with it copies nothing.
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
    /// The values the call is given, `build` first, where none was built for it.
    given: []const Build,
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
    var index: usize = 0;
    while (index < builds.len) {
        const build = builds[index];
        var end = index + 1;
        if (build.build == build.call) {
            while (end < builds.len and builds[end].build == build.call) end += 1;
        }
        const given = builds[index..end];
        index = end;
        const call = store.getCFStmtImmediate(build.call).assign_call;
        const result_switch = try arc_solve.findResultSwitch(allocator, store, layouts, call.target, call.next, null) orelse continue;
        try sites.append(allocator, .{ .build = build, .given = given, .result_switch = result_switch });
    }
    if (sites.items.len == 0) return;
    var pass = Pass{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .definitions = definitions,
        .is_between = .init(allocator),
        .changed_switches = .init(allocator),
        .place = .{ .allocator = allocator },
        .edit_arena = .init(allocator),
        .order = try UseOrder.initFromStore(allocator, store, builds[0].proc),
    };
    defer pass.deinit();
    pass.order.join_entry = .keeps_params;
    try pass.collectAliases(builds[0].proc);
    for (sites.items) |site| try pass.rereadAt(site);
    pass.enterArms();
    try BodyClone.addFrameLocals(allocator, store, builds[0].proc, pass.added.items);
}

/// A part to put back into a record or tag union.
const Refill = struct {
    /// The reads that lead to the part, outermost first. Each names as its
    /// source what holds the part in front of the call.
    path: []const LIR.RefOp,
    /// Where the arm finds the part.
    read: LIR.RefOp,
};

/// A use on the current arm of something the value being read back lies in.
const Use = struct {
    stmt: u32,
    kind: enum {
        /// It reads that value, and can read it out of the record instead.
        value,
        /// It reads `local`, which holds the container at `position`, out of
        /// what that lies in.
        container,
        /// It uses `local`, which names the container at `position`.
        whole,
    },
    local: LocalId,
    position: u32,
};

/// A part of a tag read in front of a call: `read` gives it to `target`.
const Front = struct {
    target: LocalId,
    read: LIR.RefOp,
    /// Whether the procedure reads it there already.
    is_there: bool,
};

/// A statement that gets a container built again in front of it.
const Edit = struct {
    stmt: u32,
    /// What names the container in the statement.
    local: LocalId,
    /// Whether the statement is what reads the container into `local`.
    defines: bool,
    refills: std.ArrayList(Refill) = .empty,
};

/// A value read back on the current arm, and the local that names it there.
const Reread = struct {
    root: LocalId,
    name: LocalId,
};

/// The read of `from` in a statement reads `to` instead.
const RenamedRead = struct {
    from: LocalId,
    to: LocalId,

    fn name(self: RenamedRead, local: LocalId) LocalId {
        return if (local == self.from) self.to else local;
    }
};

/// Follow `to` where a statement went on with `from`.
const Redirect = struct {
    from: CFStmtId,
    to: CFStmtId,

    fn resolve(self: Redirect, successor: CFStmtId) CFStmtId {
        return if (successor == self.from) self.to else successor;
    }
};

/// Statements added in a row.
const Chain = struct { first: CFStmtId, last: CFStmtId };

/// What goes in front of `arm` where `result_switch` leads to it.
const ArmEntry = struct { result_switch: CFStmtId, arm: CFStmtId, chain: Chain };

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
    /// The values read back on the current arm.
    reread: std.ArrayList(Reread) = .empty,
    /// The definitions going before the current arm.
    before: std.ArrayList(LIR.CFStmt) = .empty,
    /// What the arms read in front of the current call out of a tag it takes
    /// something from.
    front: std.ArrayList(Front) = .empty,
    /// The records and tags built into the current record that lead to the
    /// value being read back, outermost first.
    within: std.ArrayList(LocalId) = .empty,
    /// What that value was read out of.
    place: PlaceUses,
    /// The uses of the containers of the current value on the current arm.
    uses: std.ArrayList(Use) = .empty,
    /// What the current arm changes: the reads of a value by a new name, the
    /// reads that read a part out of the record, and the statements that get a
    /// container built again.
    renames: std.ArrayList(struct { stmt: u32, rename: RenamedRead }) = .empty,
    value_reads: std.ArrayList(struct { stmt: u32, read: LIR.RefOp }) = .empty,
    edits: std.ArrayList(Edit) = .empty,
    /// How many parts were put back so far.
    refill_count: usize = 0,
    /// Owns the refills of `edits`.
    edit_arena: std.heap.ArenaAllocator,
    /// The statements reached from an arm that a use of one local follows.
    region: std.AutoArrayHashMapUnmanaged(u32, void) = .empty,
    /// Whether what follows the current call uses the value it is given through
    /// a tag that value was read out of, once that is known.
    uses_tag: ?bool = null,
    /// The build of the record the current call is given, or the call.
    current_build: CFStmtId = undefined, // set for each site
    /// The switch on the current call's result.
    result_switch: CFStmtId = undefined, // set for each site
    /// Whether the procedure was changed since `order` was built, other than by
    /// what `entries` still has to put in front of arms.
    is_stale: bool = false,
    /// What goes in front of arms once `order` is built again: `order` can
    /// answer only for the statements it was built from.
    entries: std.ArrayList(ArmEntry) = .empty,
    /// The switches in `entries`.
    changed_switches: collections.DenseMap(CFStmtId, void),
    /// Locals added to the procedure.
    added: std.ArrayList(LocalId) = .empty,

    fn deinit(self: *Pass) void {
        self.order.deinit();
        self.aliases.deinit(self.allocator);
        self.between.deinit(self.allocator);
        self.is_between.deinit();
        self.entries.deinit(self.allocator);
        self.changed_switches.deinit();
        self.reread.deinit(self.allocator);
        self.before.deinit(self.allocator);
        self.front.deinit(self.allocator);
        self.within.deinit(self.allocator);
        self.place.deinit();
        self.uses.deinit(self.allocator);
        self.renames.deinit(self.allocator);
        self.value_reads.deinit(self.allocator);
        self.edits.deinit(self.allocator);
        self.edit_arena.deinit();
        self.region.deinit(self.allocator);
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

    /// Have the switches lead to what was put in front of their arms.
    fn enterArms(self: *Pass) void {
        for (self.entries.items) |entry| {
            BodyClone.redirectSuccessors(self.store, entry.result_switch, Redirect{ .from = entry.arm, .to = entry.chain.first }, Redirect.resolve);
        }
        self.entries.clearRetainingCapacity();
    }

    /// Take in every change made to the procedure so far.
    fn refresh(self: *Pass, proc: LIR.LirProcSpecId) Allocator.Error!void {
        self.enterArms();
        const order = try UseOrder.initFromStore(self.allocator, self.store, proc);
        self.order.deinit();
        self.order = order;
        self.order.join_entry = .keeps_params;
        self.aliases.clearRetainingCapacity();
        try self.collectAliases(proc);
        self.is_stale = false;
        self.changed_switches.clearRetainingCapacity();
    }

    fn rereadAt(self: *Pass, site: Site) Allocator.Error!void {
        if (self.is_stale or self.changed_switches.contains(site.result_switch)) try self.refresh(site.build.proc);
        self.result_switch = site.result_switch;
        self.current_build = site.build.build;
        self.front.clearRetainingCapacity();
        self.uses_tag = null;
        if (!try self.collectBetween(site)) return;

        var arms = std.ArrayList(CFStmtId).empty;
        defer arms.deinit(self.allocator);
        {
            const result_switch = self.store.getCFStmtImmediate(site.result_switch).switch_stmt;
            const branches = self.store.getCFSwitchBranches(result_switch.branches);
            for (0..branches.len) |index| try self.addArm(&arms, GuardedList.at(branches, index).body);
            try self.addArm(&arms, result_switch.default_branch);
        }
        for (arms.items) |arm| {
            // A loop can lead from one arm to what was changed on another.
            if (self.is_stale) try self.refresh(site.build.proc);
            try self.readBack(arms.items, arm, site);
            if (!self.changesArm()) continue;
            try self.applyEdits(site.build.proc, arm);
            if (self.before.items.len == 0) continue;
            const chain = try self.chainStmts(self.before.items, arm, self.store.stmtOrigin(site.build.call));
            try self.entries.append(self.allocator, .{ .result_switch = site.result_switch, .arm = arm, .chain = chain });
            try self.changed_switches.put(site.result_switch, {});
        }
        if (self.front.items.len == 0) return;
        if (self.is_stale) try self.refresh(site.build.proc);
        self.is_stale = true;
        try self.nameFront(site.build);
        self.before.clearRetainingCapacity();
        for (self.front.items) |front| {
            if (!front.is_there) try self.before.append(self.allocator, .{ .assign_ref = .{ .target = front.target, .op = front.read, .next = undefined } });
        }
        if (self.before.items.len != 0) try self.insertBefore(site.build.proc, site.build.build, self.before.items);
    }

    /// Have what follows the build use the values that `front` reads, where it
    /// reads them out of the same payload: the call can take that one apart.
    fn nameFront(self: *Pass, build: Build) Allocator.Error!void {
        for (self.front.items) |front| {
            const payload = front.read.source;
            try self.nameReads(build, payload, payload, front);
            for (self.aliasesOf(payload)) |entry| {
                if (try self.namesRoot(payload, entry.alias)) try self.nameReads(build, payload, entry.alias, front);
            }
        }
    }

    fn nameReads(self: *Pass, build: Build, payload: LocalId, name: LocalId, front: Front) Allocator.Error!void {
        for (self.order.topology.reads_of.row(name)) |use| {
            const read = self.store.getCFStmtPtr(@fromBackingInt(use));
            if (read.* != .assign_ref or read.assign_ref.op != front.read.withSource(name)) continue;
            if (!sameShape(self.store, read.assign_ref.target, front.target)) continue;
            if (try self.onlyFollows(use, build.build, payload)) read.assign_ref.op = .local(front.target);
        }
    }

    /// Whether every way to `use` passes `build`, with `payload` holding one
    /// value from there on.
    fn onlyFollows(self: *Pass, use: u32, build: CFStmtId, payload: LocalId) Allocator.Error!bool {
        self.region.clearRetainingCapacity();
        try self.region.put(self.allocator, use, {});
        var index: usize = 0;
        while (index < self.region.count()) : (index += 1) {
            const stmt = self.region.keys()[index];
            if (stmt == @backingInt(build)) continue;
            if (self.order.defines(stmt, payload)) return false;
            const preds = self.order.topology.preds.rowAt(stmt);
            if (preds.len == 0) return false;
            for (preds) |pred| try self.region.put(self.allocator, pred, {});
        }
        return true;
    }

    /// Collect, in `before`, what `arm` reads back out of the record built for
    /// the call of `site`.
    fn readBack(self: *Pass, arms: []const CFStmtId, arm: CFStmtId, site: Site) Allocator.Error!void {
        // An arm that uses none of what the callee changes can share the
        // rest with it. One that does gets the whole record back, and with it
        // the values the callee never touches: keeping one of those from
        // before the call as well would take a second reference to it.
        const added_before = self.added.items.len;
        self.clearArm();
        self.slots = site.build.changed;
        try self.rereadBuilt(arms, arm, site);
        if (!self.changesArm()) return;
        self.added.shrinkRetainingCapacity(added_before);
        self.clearArm();
        self.slots = std.math.maxInt(u64);
        try self.rereadBuilt(arms, arm, site);
    }

    fn rereadBuilt(self: *Pass, arms: []const CFStmtId, arm: CFStmtId, site: Site) Allocator.Error!void {
        const build = site.build;
        const stmt = self.store.getCFStmt(build.build);
        if (stmt == .assign_struct) return self.rereadFields(arms, arm, build.value, stmt.assign_struct.fields, 0);
        if (stmt == .assign_call) {
            if (self.uses_tag == null) {
                self.uses_tag = for (site.given) |given| {
                    try self.collectPlace(self.definitions.rootOf(self.store, given.value), given.value);
                    if (try self.usesTag(arms)) break true;
                } else false;
            }
            if (!self.uses_tag.?) return;
            for (site.given) |given| {
                const root = self.definitions.rootOf(self.store, given.value);
                if (try self.isNeededAround(arms, arm, root, given.value)) try self.refill(arm, .local(given.value));
            }
            return;
        }
        const read = self.payloadRead(build.value, stmt.assign_tag) orelse return;
        try self.rereadPart(arms, arm, stmt.assign_tag.payload.?, read, null);
    }

    fn clearArm(self: *Pass) void {
        self.reread.clearRetainingCapacity();
        self.before.clearRetainingCapacity();
        self.renames.clearRetainingCapacity();
        self.value_reads.clearRetainingCapacity();
        self.edits.clearRetainingCapacity();
        _ = self.edit_arena.reset(.retain_capacity);
    }

    /// Whether the current arm reads anything back.
    fn changesArm(self: *const Pass) bool {
        return self.before.items.len != 0 or self.changesUses();
    }

    fn changesUses(self: *const Pass) bool {
        return self.renames.items.len != 0 or self.value_reads.items.len != 0 or self.edits.items.len != 0;
    }

    /// Collect an arm that goes on with the program, once.
    fn addArm(self: *Pass, arms: *std.ArrayList(CFStmtId), arm: CFStmtId) Allocator.Error!void {
        switch (self.store.getCFStmtImmediate(arm).*) {
            .crash, .runtime_error, .comptime_exhaustiveness_failed => return,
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
            => {},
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
        if (try self.isNeededAround(arms, arm, root, operand)) try self.refill(arm, if (reread) |name| .local(name) else read);
        if (reread != null) return;
        const definition = (self.definitions.of(self.store, root) orelse return).*;
        if (definition != .assign_struct and definition != .assign_tag) return;
        // A record or a tag built into this part, whose own parts are used
        // again.
        const added_before = self.before.items.len;
        const added_locals = self.added.items.len;
        const refills_before = self.refill_count;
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
        if (self.before.items.len == added_before + 1 and self.refill_count == refills_before) {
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

    /// Collect, in `place`, what `root` was read out of.
    fn collectPlace(self: *Pass, root: LocalId, operand: LocalId) Allocator.Error!void {
        self.place.chain.clearRetainingCapacity();
        var part = root;
        while (self.linkOf(part)) |link| {
            if (!try self.staysSince(link.container, part, root, operand)) break;
            try self.place.chain.append(self.allocator, link);
            part = link.container;
        }
    }

    /// Collect, in `place`, what `root` was read out of. Whether `arm` uses its
    /// value through one of those, and some other arm does not: the caller keeps
    /// what every arm uses whatever the call does.
    fn isNeededAround(self: *Pass, arms: []const CFStmtId, arm: CFStmtId, root: LocalId, operand: LocalId) Allocator.Error!bool {
        try self.collectPlace(root, operand);
        if (!try self.usesContainer(arm, 0)) return false;
        for (arms) |other| {
            if (!try self.usesContainer(other, 0)) return true;
        }
        return false;
    }

    /// Whether the current value was read out of a tag, and one of `arms` uses
    /// the value through that tag. Uses of the tag's payload alone need nothing
    /// here: a call hands a part of one back to it.
    fn usesTag(self: *Pass, arms: []const CFStmtId) Allocator.Error!bool {
        const chain = self.place.chain.items;
        const first = for (chain, 0..) |link, position| {
            if (link.part.kind != .field) break position;
        } else return false;
        for (arms) |arm| {
            if (try self.usesContainer(arm, first)) return true;
        }
        return false;
    }

    /// Whether `read` reads the payload of a tag that holds more than one
    /// counted value.
    fn isSharedPayload(self: *const Pass, read: LIR.RefOp) bool {
        return read.kind == .tag_payload_struct and self.layouts.ownershipSlotCount(self.partLayout(read).?) > 1;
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
        const read = op.withSource(container);
        if ((self.partLayout(read) orelse return null) != value.layout_idx) return null;
        return .{ .container = container, .part = read };
    }

    /// The layout of what `read` reads, where that can be put back.
    fn partLayout(self: *const Pass, read: LIR.RefOp) ?layout_mod.Idx {
        const layout = self.layouts.getLayout(self.store.getLocal(read.source).layout_idx);
        return switch (read.kind) {
            .field => if (layout.tag == .struct_) self.layouts.getStructFieldLayoutByOriginalIndex(layout.getStruct().idx, read.index) else null,
            .tag_payload, .tag_payload_struct => {
                if (layout.tag != .tag_union) return null;
                const held = self.layouts.getTagUnionInfo(layout).variants.get(read.variant_index).payload_layout;
                // One of several payloads cannot be put back by itself.
                if (read.kind == .tag_payload and self.layouts.getLayout(held).tag == .struct_) return null;
                return held;
            },
            .local, .discriminant, .list_reinterpret, .nominal => null,
        };
    }

    /// Whether `container` holds the same value from the read of `part` out of
    /// it until the switch on the call's result. `part` leads to `operand`,
    /// which names `root`'s value.
    fn staysSince(self: *Pass, container: LocalId, part: LocalId, root: LocalId, operand: LocalId) Allocator.Error!bool {
        for (self.between.items) |stmt| {
            if (self.order.defines(stmt, container)) return false;
        }
        if (!try self.followsRoot(container, part) or !try self.followsRoot(container, root) or !try self.followsRoot(container, operand)) return false;
        for (self.place.chain.items) |link| {
            if (!try self.followsRoot(container, link.container)) return false;
        }
        for (self.within.items) |built| {
            if (!try self.followsRoot(container, built)) return false;
        }
        return true;
    }

    /// Whether `arm` uses the current value through what it was read out of, from
    /// the container at `first` on.
    fn usesContainer(self: *Pass, arm: CFStmtId, first: usize) Allocator.Error!bool {
        for (self.place.chain.items[first..], first..) |link, position| {
            if (try self.place.usedFrom(self.store, &self.order, @backingInt(arm), link.container, position)) return true;
            for (self.aliasesOf(link.container)) |entry| {
                if (try self.namesRoot(link.container, entry.alias) and
                    try self.place.usedFrom(self.store, &self.order, @backingInt(arm), entry.alias, position)) return true;
            }
        }
        return false;
    }

    /// Have every use on `arm` of what the current value was read out of find
    /// the value at `read`. Changes nothing where such a use can also be
    /// reached without `arm`.
    fn refill(self: *Pass, arm: CFStmtId, read: LIR.RefOp) Allocator.Error!void {
        self.uses.clearRetainingCapacity();
        for (0..self.place.chain.items.len) |position| {
            const container = self.place.chain.items[position].container;
            if (!try self.collectUses(arm, container, @intCast(position))) return;
            for (self.aliasesOf(container)) |entry| {
                if (try self.namesRoot(container, entry.alias) and !try self.collectUses(arm, entry.alias, @intCast(position))) return;
            }
        }
        const arena = self.edit_arena.allocator();
        for (self.uses.items) |use| {
            if (use.kind == .value) {
                try self.value_reads.append(self.allocator, .{ .stmt = use.stmt, .read = read });
                continue;
            }
            const path = try arena.alloc(LIR.RefOp, use.position + 1);
            for (path, 0..) |*step, index| step.* = self.place.chain.items[use.position - index].part;
            const edit = for (self.edits.items) |*edit| {
                if (edit.stmt == use.stmt and edit.local == use.local) break edit;
            } else edit: {
                try self.edits.append(self.allocator, .{ .stmt = use.stmt, .local = use.local, .defines = use.kind == .container });
                break :edit &self.edits.items[self.edits.items.len - 1];
            };
            try edit.refills.append(arena, .{ .path = path, .read = read });
        }
        self.refill_count += 1;
    }

    /// Collect, in `uses`, what `arm` does with the current value through
    /// `local`, which names the container at `position`. False where some such
    /// use can also be reached without `arm`.
    fn collectUses(self: *Pass, arm: CFStmtId, local: LocalId, position: u32) Allocator.Error!bool {
        if (!try self.place.usedFrom(self.store, &self.order, @backingInt(arm), local, position)) return true;
        // `usedFrom` left the uses that touch the value marked.
        if (!try self.ownsUses(arm, local, touchesValue)) return false;
        const found_before = self.uses.items.len;
        for (self.region.keys()) |stmt| {
            if (self.place.isTouching(stmt)) try self.uses.append(self.allocator, .{ .stmt = stmt, .kind = .whole, .local = local, .position = position });
        }
        const found_end = self.uses.items.len;
        for (found_before..found_end) |found| try self.narrow(found);
        return true;
    }

    fn touchesValue(self: *const Pass, stmt: u32, _: LocalId) bool {
        return self.place.isTouching(stmt);
    }

    fn readsLocal(self: *const Pass, stmt: u32, local: LocalId) bool {
        return self.order.reads(stmt, local);
    }

    /// Collect, in `region`, the statements between the start of `arm` and the
    /// uses of `local` that `isUse` names, which `order` has marked. False where
    /// some of them can also be reached without `arm`.
    fn ownsUses(self: *Pass, arm: CFStmtId, local: LocalId, comptime isUse: fn (*const Pass, u32, LocalId) bool) Allocator.Error!bool {
        self.region.clearRetainingCapacity();
        try self.region.put(self.allocator, @backingInt(arm), {});
        var index: usize = 0;
        while (index < self.region.count()) : (index += 1) {
            const stmt = self.region.keys()[index];
            if (self.order.defines(stmt, local)) continue;
            const Successors = struct {
                pass: *Pass,
                local: LocalId,
                failure: ?Allocator.Error = null,

                fn note(successors: *@This(), successor: u32) void {
                    if (successors.failure != null) return;
                    const pass = successors.pass;
                    if (!isUse(pass, successor, successors.local) and
                        (pass.order.defines(successor, successors.local) or !pass.order.after(successor, successors.local))) return;
                    pass.region.put(pass.allocator, successor, {}) catch |err| {
                        successors.failure = err;
                    };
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

    /// Turn a whole use of a container that only reads a part of it into uses
    /// of that part, as far as only parts are used.
    fn narrow(self: *Pass, index: usize) Allocator.Error!void {
        const use = self.uses.items[index];
        const stmt = self.store.getCFStmtImmediate(@fromBackingInt(use.stmt));
        const part = self.place.chain.items[use.position].part;
        if (stmt.* != .assign_ref or stmt.assign_ref.op != part.withSource(use.local)) return;
        const target = stmt.assign_ref.target;
        if (use.position == 0) {
            self.uses.items[index].kind = .value;
            return;
        }
        const definition = self.definitions.of(self.store, target);
        const inner = use.position - 1;
        self.uses.items[index] = .{ .stmt = use.stmt, .kind = .container, .local = target, .position = inner };
        if (definition != stmt) return;
        const inner_part = self.place.chain.items[inner].part;
        try self.place.collectTouching(self.store, &self.order, target, inner);
        for (self.place.touching.items) |touching| {
            const reader = self.store.getCFStmtImmediate(@fromBackingInt(touching));
            if (reader.* != .assign_ref or reader.assign_ref.op != inner_part.withSource(target)) return;
        }
        // Nothing uses `target` itself.
        const reads = try self.allocator.dupe(u32, self.place.touching.items);
        defer self.allocator.free(reads);
        for (reads, 0..) |read, position| {
            const narrowed = Use{ .stmt = read, .kind = .whole, .local = target, .position = inner };
            if (position == 0) self.uses.items[index] = narrowed else try self.uses.append(self.allocator, narrowed);
            try self.narrow(if (position == 0) index else self.uses.items.len - 1);
        }
    }

    /// Change the uses in `renames`, `value_reads` and `edits`. What goes in front of
    /// `arm` itself ends up in `before`.
    fn applyEdits(self: *Pass, proc: LIR.LirProcSpecId, arm: CFStmtId) Allocator.Error!void {
        if (!self.changesUses()) return;
        self.is_stale = true;
        for (self.renames.items) |use| {
            try BodyClone.renameReads(self.allocator, self.store, @fromBackingInt(use.stmt), use.rename, RenamedRead.name);
        }
        for (self.value_reads.items) |use| self.store.getCFStmtPtr(@fromBackingInt(use.stmt)).assign_ref.op = use.read;
        var inserted = std.ArrayList(LIR.CFStmt).empty;
        defer inserted.deinit(self.allocator);
        for (self.edits.items, 0..) |first, index| {
            const is_first = for (self.edits.items[0..index]) |earlier| {
                if (earlier.stmt == first.stmt) break false;
            } else true;
            if (!is_first) continue;
            const stmt: CFStmtId = @fromBackingInt(first.stmt);
            inserted.clearRetainingCapacity();
            const out = if (stmt == arm) &self.before else &inserted;
            for (self.edits.items[index..]) |edit| {
                if (edit.stmt != first.stmt) continue;
                if (edit.defines) {
                    const read = &self.store.getCFStmtPtr(stmt).assign_ref;
                    const op = read.op;
                    const held = try self.addLocal(self.store.getLocal(edit.local));
                    try out.append(self.allocator, .{ .assign_ref = .{ .target = held, .op = op, .next = undefined } });
                    const read_index = out.items.len - 1;
                    const built = try self.rebuild(out, held, edit.refills.items, 0, false);
                    self.dropUnread(out, read_index);
                    self.store.getCFStmtPtr(stmt).assign_ref.op = .local(built);
                } else {
                    const built = try self.rebuild(out, edit.local, edit.refills.items, 0, false);
                    try BodyClone.renameReads(self.allocator, self.store, stmt, RenamedRead{ .from = edit.local, .to = built }, RenamedRead.name);
                }
            }
            if (stmt != arm) try self.insertBefore(proc, stmt, inserted.items);
        }
    }

    /// Build what `container` held again, in a new local, from `refills` and
    /// from what it still holds. Their paths lead from it after `depth` steps.
    /// What lies `in_tag` is gone from there after the call, so the rest of it is
    /// read in front.
    fn rebuild(self: *Pass, out: *std.ArrayList(LIR.CFStmt), container: LocalId, refills: []const Refill, depth: usize, in_tag: bool) Allocator.Error!LocalId {
        const held = self.store.getLocal(container);
        const layout = self.layouts.getLayout(held.layout_idx);
        if (layout.tag == .tag_union) {
            const part = refills[0].path[depth];
            const payload = try self.rebuildPart(out, part.withSource(container), refills, depth, in_tag);
            const target = try self.addLocal(held);
            try out.append(self.allocator, .{ .assign_tag = .{
                .target = target,
                .variant_index = part.variant_index,
                .discriminant = part.tag_discriminant,
                .payload = payload,
                .next = undefined,
            } });
            return target;
        }
        const product = ProductFields.of(self.store, self.layouts, container).?;
        var count: u32 = 0;
        for (0..product.len()) |position| {
            if (!product.at(@intCast(position)).is_padding) count += 1;
        }
        const fields = try self.allocator.alloc(LocalId, count);
        defer self.allocator.free(fields);
        for (fields, 0..) |*field, index| field.* = try self.rebuildPart(out, .field(container, @intCast(index)), refills, depth, in_tag);
        const target = try self.addLocal(held);
        try out.append(self.allocator, .{ .assign_struct = .{ .target = target, .fields = try self.store.addLocalSpan(fields), .next = undefined } });
        return target;
    }

    /// A new local holding what `read` reads out of its container, with those
    /// of `refills` that lie in it put back.
    fn rebuildPart(self: *Pass, out: *std.ArrayList(LIR.CFStmt), read: LIR.RefOp, refills: []const Refill, depth: usize, in_tag: bool) Allocator.Error!LocalId {
        var within = std.ArrayList(Refill).empty;
        defer within.deinit(self.allocator);
        var op = read;
        for (refills) |part| {
            if (part.path[depth].index != read.index) continue;
            if (part.path.len == depth + 1) {
                op = part.read;
                within.clearRetainingCapacity();
                break;
            }
            try within.append(self.allocator, part);
        }
        const into_tag = in_tag or self.isSharedPayload(read);
        // What the part was read out of still has a name from before the call.
        if (within.items.len != 0 and into_tag) return self.rebuild(out, within.items[0].path[depth + 1].source, within.items, depth + 1, true);
        if (in_tag and op == read) return self.readInFront(read);
        const target = try self.addLocal(.{ .layout_idx = self.partLayout(read).? });
        try out.append(self.allocator, .{ .assign_ref = .{ .target = target, .op = op, .next = undefined } });
        if (within.items.len == 0) return target;
        const read_index = out.items.len - 1;
        const built = try self.rebuild(out, target, within.items, depth + 1, false);
        self.dropUnread(out, read_index);
        return built;
    }

    /// Drop the read at `index` of `stmts` unless one after it uses what it
    /// reads: a container built entirely of parts put back is not looked at.
    fn dropUnread(self: *Pass, stmts: *std.ArrayList(LIR.CFStmt), index: usize) void {
        const Uses = struct {
            local: LocalId,
            found: bool = false,

            fn note(uses: *@This(), local: LocalId) void {
                if (local == uses.local) uses.found = true;
            }
        };
        var uses = Uses{ .local = stmts.items[index].assign_ref.target };
        for (stmts.items[index + 1 ..]) |stmt| BodyClone.forEachStmtRead(self.store, stmt, &uses, Uses.note);
        if (!uses.found) _ = stmts.orderedRemove(index);
    }

    /// A local that is given what `read` reads in front of the current call.
    fn readInFront(self: *Pass, read: LIR.RefOp) Allocator.Error!LocalId {
        for (self.front.items) |front| {
            if (front.read == read) return front.target;
        }
        const layout = self.partLayout(read).?;
        const is_there: ?LocalId = for (self.order.topology.reads_of.row(read.source)) |use| {
            const stmt = self.store.getCFStmtImmediate(@fromBackingInt(use));
            if (stmt.* != .assign_ref or stmt.assign_ref.op != read) continue;
            const target = stmt.assign_ref.target;
            const value = self.store.getLocal(target);
            if (value.layout_idx != layout or value.dyn != null or value.product != .none) continue;
            if (self.order.topology.defs_of.row(target).len != 1) continue;
            if (try self.onlyFollows(@backingInt(self.current_build), @fromBackingInt(use), read.source)) break target;
        } else null;
        const target = is_there orelse try self.addLocal(.{ .layout_idx = layout });
        try self.front.append(self.allocator, .{ .target = target, .read = read, .is_there = is_there != null });
        return target;
    }

    /// Add `stmts`, one or more, in a row in front of `next`.
    fn chainStmts(self: *Pass, stmts: []const LIR.CFStmt, next: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!Chain {
        var chain: Chain = undefined; // set by the first statement added
        var head = next;
        var remaining = stmts.len;
        while (remaining > 0) {
            remaining -= 1;
            var stmt = stmts[remaining];
            BodyClone.linearNextPtr(&stmt).?.* = head;
            head = try self.store.addCFStmt(stmt, origin);
            if (remaining == stmts.len - 1) chain.last = head;
        }
        chain.first = head;
        return chain;
    }

    /// Have everything that goes on to `stmt` go through `stmts` first.
    fn insertBefore(self: *Pass, proc: LIR.LirProcSpecId, stmt: CFStmtId, stmts: []const LIR.CFStmt) Allocator.Error!void {
        if (stmts.len == 0) return;
        const redirect = Redirect{ .from = stmt, .to = (try self.chainStmts(stmts, stmt, self.store.stmtOrigin(stmt))).first };
        const tables = self.order.topology.tables;
        for (self.order.topology.preds.rowAt(@backingInt(stmt))) |pred| {
            var pred_stmt: CFStmtId = @fromBackingInt(pred);
            for (self.entries.items) |entry| {
                if (entry.result_switch == pred_stmt and entry.arm == stmt) pred_stmt = entry.chain.last;
            }
            if (self.store.getCFStmtImmediate(pred_stmt).* != .jump) {
                BodyClone.redirectSuccessors(self.store, pred_stmt, redirect, Redirect.resolve);
                continue;
            }
            self.store.getCFStmtPtr(tables.jump_join.get(tables.stmtIndex(pred)).?).join.body = redirect.to;
            const bodies = self.store.getJoinPointSpanMut(self.store.getProcSpecImmediate(proc).join_points);
            for (0..bodies.len) |index| {
                const join_point = GuardedList.atPtr(bodies, index);
                join_point.body = redirect.resolve(join_point.body);
            }
        }
    }

    fn wantsWithin(self: *const Pass, first: u32, count: u32) bool {
        return (self.slots >> @intCast(first)) & arc_read_slots.allSlots(count) != 0;
    }

    /// Read `root`'s value back through `read` into the locals naming it that
    /// `arm` uses. Nothing is read back when every arm uses one: the caller then
    /// keeps the value whatever the call does. Returns a local that names the
    /// value on `arm`, or null when `arm` uses none.
    fn rereadValue(
        self: *Pass,
        arms: []const CFStmtId,
        arm: CFStmtId,
        root: LocalId,
        operand: LocalId,
        read: LIR.RefOp,
    ) Allocator.Error!?LocalId {
        for (self.reread.items) |reread| {
            if (reread.root == root) return reread.name;
        }
        if (!try self.namesRoot(root, operand)) return null;
        for (self.between.items) |stmt| {
            if (self.order.defines(stmt, root)) return null;
        }
        for (arms) |other| {
            if (!try self.namedFrom(other, root)) break;
        } else return root;
        var first: ?LocalId = null;
        if (try self.usedFrom(arm, root)) try self.defineAgain(&first, arm, root, read);
        for (self.aliasesOf(root)) |entry| {
            if (try self.namesRoot(root, entry.alias) and try self.usedFrom(arm, entry.alias)) try self.defineAgain(&first, arm, entry.alias, read);
        }
        const name = first orelse return null;
        try self.reread.append(self.allocator, .{ .root = root, .name = name });
        return name;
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

    /// Have the uses of `local` on `arm` use what `read` reads. Where only `arm`
    /// reaches them they read a local of their own, `first` once there is one:
    /// a record with a single definition can have its fields moved out of it.
    /// Otherwise `local` itself is defined again.
    fn defineAgain(self: *Pass, first: *?LocalId, arm: CFStmtId, local: LocalId, read: LIR.RefOp) Allocator.Error!void {
        // Marks the uses of `local`.
        _ = try self.order.usesAfter(@backingInt(arm), local);
        if (try self.ownsUses(arm, local, readsLocal)) {
            const name = first.* orelse name: {
                const added = try self.addLocal(self.store.getLocal(local));
                try self.before.append(self.allocator, .{ .assign_ref = .{ .target = added, .op = read, .next = undefined } });
                first.* = added;
                break :name added;
            };
            for (self.region.keys()) |stmt| {
                if (self.order.reads(stmt, local)) try self.renames.append(self.allocator, .{ .stmt = stmt, .rename = .{ .from = local, .to = name } });
            }
            return;
        }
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

const TestProgram = @import("test_program.zig");

const UnreadStores = @import("unread_stores.zig");

/// `match change({ a, b }, fails) { Ok(r) => r, Err(_) => a }`.
fn gatherAndRetry(program: *TestProgram, changes: bool) Allocator.Error!struct { proc: LIR.LirProcSpecId, record: LocalId, a: LocalId } {
    const pair = try program.record(&.{ program.list, program.list });
    const change = if (changes) try program.fallible(pair) else looks: {
        const outcome = try program.result(program.list);
        const value = try program.local(pair);
        const fails = try program.local(.u64);
        const items = try program.local(program.list);
        const done = try program.local(outcome);
        const failed = try program.local(outcome);
        const body = try program.branch(fails, try program.tag(failed, null, try program.ret(failed)), try program.field(items, value, 0, try program.tag(done, items, try program.ret(done))));
        break :looks TestProgram.Fallible{ .result = outcome, .proc = try program.proc(&.{ value, fails }, body, outcome) };
    };
    const a = try program.local(program.list);
    const b = try program.local(program.list);
    const fails = try program.local(.u64);
    const made = try program.local(pair);
    const outcome = try program.local(change.result);
    const changed = try program.local(program.list);
    const body = try program.build(made, &.{ a, b }, try program.call(outcome, change.proc, &.{ made, fails }, try program.match(outcome, try program.payload(changed, outcome, try program.ret(changed)), try program.ret(a))));
    return .{ .proc = try program.proc(&.{ a, b, fails }, body, program.list), .record = made, .a = a };
}

test "a value used again after a failure is read back out of the record" {
    var program = try TestProgram.init();
    defer program.deinit();
    const update = try gatherAndRetry(&program, true);
    try UnreadStores.runTest(&program, &.{update.proc});
    const succeeded, const failed = try program.arms(program.bodyOf(update.proc));
    const returned = program.store.getCFStmt(try program.first(failed, .ret)).ret.value;
    try program.expectField(failed, returned, update.record, 0);
    try std.testing.expectEqual(1, try program.countFrom(succeeded, .assign_ref));
}

test "a value a call never changes keeps its own name" {
    var program = try TestProgram.init();
    defer program.deinit();
    const update = try gatherAndRetry(&program, false);
    try UnreadStores.runTest(&program, &.{update.proc});
    _, const failed = try program.arms(program.bodyOf(update.proc));
    try std.testing.expectEqual(update.a, program.store.getCFStmt(try program.first(failed, .ret)).ret.value);
    try std.testing.expectEqual(0, try program.countFrom(failed, .assign_ref));
}

test "values used again are read back out of each record a call was given" {
    var program = try TestProgram.init();
    defer program.deinit();
    const pair = try program.record(&.{ program.list, program.list });
    const outcome_layout = try program.result(pair);
    const change = callee: {
        const left = try program.local(pair);
        const right = try program.local(pair);
        const fails = try program.local(.u64);
        const a = try program.local(program.list);
        const c = try program.local(program.list);
        const new_a = try program.local(program.list);
        const new_c = try program.local(program.list);
        const both = try program.local(pair);
        const done = try program.local(outcome_layout);
        const failed = try program.local(outcome_layout);
        var body = try program.build(both, &.{ new_a, new_c }, try program.tag(done, both, try program.ret(done)));
        body = try program.lowLevel(new_a, .list_reverse, &.{a}, try program.lowLevel(new_c, .list_reverse, &.{c}, body));
        body = try program.field(a, left, 0, try program.field(c, right, 0, body));
        body = try program.branch(fails, try program.tag(failed, null, try program.ret(failed)), body);
        break :callee try program.proc(&.{ left, right, fails }, body, outcome_layout);
    };
    // `match change({ a, b }, { a: c, b: d }, fails) { Ok(r) => r, Err(_) => { a, b: c } }`.
    const a = try program.local(program.list);
    const b = try program.local(program.list);
    const c = try program.local(program.list);
    const d = try program.local(program.list);
    const fails = try program.local(.u64);
    const left = try program.local(pair);
    const right = try program.local(pair);
    const outcome = try program.local(outcome_layout);
    const changed = try program.local(pair);
    const kept = try program.local(pair);
    var body = try program.match(outcome, try program.payload(changed, outcome, try program.ret(changed)), try program.build(kept, &.{ a, c }, try program.ret(kept)));
    body = try program.call(outcome, change, &.{ left, right, fails }, body);
    body = try program.build(left, &.{ a, b }, try program.build(right, &.{ c, d }, body));
    const proc = try program.proc(&.{ a, b, c, d, fails }, body, pair);
    try UnreadStores.runTest(&program, &.{proc});
    _, const failed = try program.arms(program.bodyOf(proc));
    const again = program.store.getCFStmt(try program.first(failed, .assign_struct)).assign_struct;
    for ([_]LocalId{ left, right }, 0..) |record, index| {
        const field = GuardedList.at(program.store.getLocalSpan(again.fields), index);
        try program.expectField(failed, field, record, 0);
    }
}

test "a tag a call takes one part of is built again where the caller still needs it" {
    // `match s.pair { Pair(a, b) => match change(b, fails) { Ok(r) => { ..s, pair: Pair(a, r) }, Err(_) => failed } }`,
    // where `failed` is `s`, or a record that holds `b` alone in both its places.
    for ([_]bool{ true, false }) |needs_state| {
        var program = try TestProgram.init();
        defer program.deinit();
        const change = try program.fallible(program.list);
        const pair = try program.record(&.{ program.list, program.list });
        const tag_layout = try program.result(pair);
        const state_layout = try program.record(&.{ tag_layout, tag_layout });

        const s = try program.local(state_layout);
        const fails = try program.local(.u64);
        const tag = try program.local(tag_layout);
        const held = try program.local(pair);
        const a = try program.local(program.list);
        const b = try program.local(program.list);
        const outcome = try program.local(change.result);
        const changed = try program.local(program.list);
        const other = try program.local(tag_layout);
        const new_pair = try program.local(pair);
        const new_tag = try program.local(tag_layout);
        const new_state = try program.local(state_layout);
        const kept_pair = try program.local(pair);
        const kept_tag = try program.local(tag_layout);
        const kept = try program.local(state_layout);

        const failed = if (needs_state)
            try program.ret(s)
        else
            try program.build(kept_pair, &.{ b, b }, try program.tag(kept_tag, kept_pair, try program.build(kept, &.{ kept_tag, kept_tag }, try program.ret(kept))));
        var succeeded = try program.build(new_state, &.{ new_tag, other }, try program.ret(new_state));
        succeeded = try program.build(new_pair, &.{ a, changed }, try program.tag(new_tag, new_pair, succeeded));
        succeeded = try program.payload(changed, outcome, try program.field(a, held, 0, try program.field(other, s, 1, succeeded)));
        const call = try program.call(outcome, change.proc, &.{ b, fails }, try program.match(outcome, succeeded, failed));
        const taken = try program.wholePayload(held, tag, try program.field(b, held, 1, call));
        const body = try program.field(tag, s, 0, try program.match(tag, taken, try program.ret(s)));
        const proc = try program.proc(&.{ s, fails }, body, state_layout);
        try UnreadStores.runTest(&program, &.{proc});

        const on_pair, _ = try program.arms(program.bodyOf(proc));
        const given = try program.first(on_pair, .assign_call);
        const on_success, const on_failure = try program.arms(given);
        const reads_in_front = try program.countFrom(on_pair, .assign_ref) - try program.countFrom(given, .assign_ref);
        if (!needs_state) {
            // The call hands `b` back by itself, and `a` is read where it is used.
            try std.testing.expectEqual(2, reads_in_front);
            try std.testing.expectEqual(0, try program.countFrom(on_failure, .assign_ref));
            continue;
        }
        // `a` is read in front of the call, so the success arm reads no tag, and
        // the failing arm builds the state from `a`, `b` and what `s` still holds.
        try std.testing.expectEqual(3, reads_in_front);
        try std.testing.expectEqual(2, try program.countFrom(on_success, .assign_ref));
        const again = program.store.getCFStmt(try program.first(on_failure, .ret)).ret.value;
        try std.testing.expect(again != s);
        const again_state = (try program.definitionFrom(on_failure, again)).assign_struct;
        const again_tag = (try program.definitionFrom(on_failure, GuardedList.at(program.store.getLocalSpan(again_state.fields), 0))).assign_tag;
        const again_pair = (try program.definitionFrom(on_failure, again_tag.payload.?)).assign_struct;
        const parts = program.store.getLocalSpan(again_pair.fields);
        try std.testing.expectEqual(b, GuardedList.at(parts, 1));
        try program.expectField(on_pair, GuardedList.at(parts, 0), held, 0);
        try program.expectField(on_failure, GuardedList.at(program.store.getLocalSpan(again_state.fields), 1), s, 1);
    }
}
