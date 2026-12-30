//! Sparse directed effect solving over explicit function formulas, shared by
//! type checking and the display of inferred types.
//!
//! Discovery assigns dense slots only to reachable type classes; reverse edges
//! propagate each positive or unresolved fact to callers. Cycles require no
//! recursion and do not create effects.
//!
//! `resolve` borrows an immutable type graph: reset before type mutations.
//! `resolveRecorded` follows a graph that changes between queries. The store
//! reports which solved classes changed, and only those and the callers that
//! reach them are solved again, so a chain of functions checked one at a time
//! costs one step per function rather than a walk of the chain so far.
//! Storage capacity survives a reset.

const std = @import("std");
const collections = @import("collections");
const types = @import("mod.zig");

/// The effect a function type's formula resolves to, ordered by strength.
pub const State = enum(u2) { pure, unresolved, effectful };
const SlotId = enum(u32) { _ };
/// The type store's index of a class's descriptor.
const Class = @FieldType(types.ResolvedVarDesc, "desc_idx");
const Slot = struct {
    /// A member of the class, for reading its content.
    var_: types.Var,
    class: Class,
    state: State = .pure,
    /// The first edge of the slot's caller list, if any.
    callers: collections.OptionalU32 = .none,
};
const Edge = struct { caller: SlotId, next: collections.OptionalU32 };

/// Solves directed function-effect formulas over sparse slots with an
/// iterative worklist, reusing its storage across sessions.
pub const Solver = struct {
    gpa: std.mem.Allocator,
    /// The current slot of each solved class. A class solved again takes a new
    /// slot, so an edge from an earlier slot reaches no current result.
    slot_by_class: collections.DenseMap(Class, SlotId),
    slots: std.ArrayList(Slot) = .empty,
    edges: std.ArrayList(Edge) = .empty,
    worklist: std.ArrayList(SlotId) = .empty,
    discovered: usize = 0,

    pub fn init(gpa: std.mem.Allocator) Solver {
        return .{ .gpa = gpa, .slot_by_class = .init(gpa) };
    }

    pub fn deinit(self: *Solver) void {
        self.slot_by_class.deinit();
        self.slots.deinit(self.gpa);
        self.edges.deinit(self.gpa);
        self.worklist.deinit(self.gpa);
    }

    pub fn reset(self: *Solver) void {
        self.slot_by_class.clearRetainingCapacity();
        self.slots.clearRetainingCapacity();
        self.edges.clearRetainingCapacity();
        self.worklist.clearRetainingCapacity();
        self.discovered = 0;
    }

    /// The state the last query left for a class it solved, whatever has been
    /// written to the class since.
    pub fn solvedState(self: *const Solver, class: Class) State {
        const id = self.slot_by_class.get(class).?;
        return self.slots.items[@backingInt(id)].state;
    }

    fn slot(self: *Solver, store: *const types.Store, var_: types.Var) std.mem.Allocator.Error!SlotId {
        const resolved = store.resolveVar(var_);
        if (self.slot_by_class.get(resolved.desc_idx)) |id| return id;
        const id: SlotId = @fromBackingInt(@intCast(self.slots.items.len));
        try self.slots.append(self.gpa, .{ .var_ = resolved.var_, .class = resolved.desc_idx });
        try self.slot_by_class.put(resolved.desc_idx, id);
        return id;
    }

    fn promote(self: *Solver, id: SlotId, state: State) std.mem.Allocator.Error!void {
        const current = &self.slots.items[@backingInt(id)].state;
        if (@backingInt(state) <= @backingInt(current.*)) return;
        try self.worklist.append(self.gpa, id);
        current.* = state;
    }

    fn depend(self: *Solver, store: *const types.Store, caller: SlotId, var_: types.Var) std.mem.Allocator.Error!void {
        const callee = try self.slot(store, var_);
        const callee_index = @backingInt(callee);
        const edge_index: u32 = @intCast(self.edges.items.len);
        try self.edges.append(self.gpa, .{ .caller = caller, .next = self.slots.items[callee_index].callers });
        self.slots.items[callee_index].callers = .some(edge_index);
        try self.promote(caller, self.slots.items[callee_index].state);
    }

    /// Forget each class the store reports as changed, and every class whose
    /// result rests on one. What stays rests only on classes that stay.
    fn forgetChanged(self: *Solver, store: *types.Store) std.mem.Allocator.Error!void {
        const changed = store.changedEffects() orelse {
            self.reset();
            store.clearChangedEffects();
            return;
        };
        if (changed.len == 0) return;
        for (changed) |class| try self.forget(class);
        var next: usize = 0;
        while (next < self.worklist.items.len) : (next += 1) {
            var next_edge = self.slots.items[@backingInt(self.worklist.items[next])].callers;
            while (next_edge.get()) |edge_index| {
                const edge = self.edges.items[edge_index];
                const caller = self.slots.items[@backingInt(edge.caller)].class;
                if (self.slot_by_class.get(caller) == edge.caller) try self.forget(caller);
                next_edge = edge.next;
            }
        }
        self.worklist.clearRetainingCapacity();
        store.clearChangedEffects();
        // Forgotten slots keep their storage until they outnumber the rest,
        // so solving the rest again costs no more than forgetting did.
        const kept = self.slot_by_class.count();
        if (self.slots.items.len - kept > kept) self.reset();
    }

    fn forget(self: *Solver, class: Class) std.mem.Allocator.Error!void {
        const id = self.slot_by_class.get(class) orelse return;
        try self.worklist.append(self.gpa, id);
        _ = self.slot_by_class.remove(class);
    }

    /// The state of a function whose own content decides it, which needs no
    /// slot, or null for a formula.
    fn terminalState(store: *const types.Store, var_: types.Var) ?State {
        return switch (store.resolveVar(var_).desc.content) {
            .alias => null,
            .err, .field_presence => .pure,
            .flex, .rigid => .unresolved,
            .structure => |flat| switch (flat) {
                .fn_pure => |func| {
                    std.debug.assert(func.effect_deps.len() == 0);
                    return .pure;
                },
                .fn_effectful => |func| {
                    std.debug.assert(func.effect_deps.len() == 0);
                    return .effectful;
                },
                .fn_unbound => |func| if (func.effect_deps.len() == 0) .unresolved else null,
                .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => .pure,
            },
        };
    }

    /// Multiple queries share discovery and propagation only while the source
    /// store is unchanged. Allocation failure discards the session as well.
    pub fn resolve(self: *Solver, store: *const types.Store, var_: types.Var) std.mem.Allocator.Error!State {
        return terminalState(store, var_) orelse self.resolveFormula(store, var_);
    }

    /// `resolve` for the one solver that follows `store` as it changes. All of
    /// that solver's queries go through here.
    pub fn resolveRecorded(self: *Solver, store: *types.Store, var_: types.Var) std.mem.Allocator.Error!State {
        if (terminalState(store, var_)) |state| return state;
        errdefer self.reset();
        try self.forgetChanged(store);
        const solved = self.slots.items.len;
        const state = try self.resolveFormula(store, var_);
        for (self.slots.items[solved..]) |added| try store.recordEffect(added.class);
        return state;
    }

    fn resolveFormula(self: *Solver, store: *const types.Store, var_: types.Var) std.mem.Allocator.Error!State {
        errdefer self.reset();
        const root = try self.slot(store, var_);
        while (self.discovered < self.slots.items.len) {
            const id: SlotId = @fromBackingInt(@intCast(self.discovered));
            const content = store.resolveVar(self.slots.items[self.discovered].var_).desc.content;
            self.discovered += 1;
            switch (content) {
                .alias => |alias| try self.depend(store, id, store.getAliasBackingVar(alias)),
                .flex, .rigid => try self.promote(id, .unresolved),
                .err, .field_presence => {},
                .structure => |flat| switch (flat) {
                    .fn_pure => |func| std.debug.assert(func.effect_deps.len() == 0),
                    .fn_effectful => |func| {
                        std.debug.assert(func.effect_deps.len() == 0);
                        try self.promote(id, .effectful);
                    },
                    .fn_unbound => |func| {
                        if (func.effect_deps.len() == 0) try self.promote(id, .unresolved);
                        for (store.sliceVars(func.effect_deps)) |dep| try self.depend(store, id, dep);
                    },
                    .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => {},
                },
            }
        }
        var next: usize = 0;
        while (next < self.worklist.items.len) : (next += 1) {
            const id = self.worklist.items[next];
            const state = self.slots.items[@backingInt(id)].state;
            var next_edge = self.slots.items[@backingInt(id)].callers;
            while (next_edge.get()) |edge_index| {
                const edge = self.edges.items[edge_index];
                try self.promote(edge.caller, state);
                next_edge = edge.next;
            }
        }
        self.worklist.clearRetainingCapacity();
        return self.slots.items[@backingInt(root)].state;
    }
};

test "effect solver propagates through every member of a cycle and keeps callers directed" {
    const gpa = std.testing.allocator;
    var store = try types.Store.init(gpa);
    defer store.deinit();
    const ret = try store.fresh();
    const a = try store.fresh();
    const b = try store.fresh();
    const effect = try store.freshFromContent(try store.mkFuncEffectful(&.{}, ret));
    try store.setVarContent(a, try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{ b, effect }));
    try store.setVarContent(b, try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{a}));
    var solver = Solver.init(gpa);
    defer solver.deinit();
    try std.testing.expectEqual(State.effectful, try solver.resolve(&store, a));
    try std.testing.expectEqual(State.effectful, try solver.resolve(&store, b));

    const pure = try store.freshFromContent(try store.mkFuncPure(&.{}, ret));
    const caller = try store.freshFromContent(try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{ pure, effect }));
    solver.reset();
    try std.testing.expectEqual(State.effectful, try solver.resolve(&store, caller));
    try std.testing.expectEqual(State.pure, try solver.resolve(&store, pure));
}

test "effect solver preserves unresolved cycles and reads mutations only in a new session" {
    const gpa = std.testing.allocator;
    var store = try types.Store.init(gpa);
    defer store.deinit();
    const ret = try store.fresh();
    const a = try store.fresh();
    const b = try store.fresh();
    const unknown = try store.freshFromContent(try store.mkFuncUnbound(&.{}, ret));
    try store.setVarContent(a, try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{ b, unknown }));
    try store.setVarContent(b, try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{a}));
    var solver = Solver.init(gpa);
    defer solver.deinit();
    try std.testing.expectEqual(State.unresolved, try solver.resolve(&store, a));
    try std.testing.expectEqual(State.unresolved, try solver.resolve(&store, b));
    try store.setVarContent(unknown, try store.mkFuncPure(&.{}, ret));
    solver.reset();
    try std.testing.expectEqual(State.pure, try solver.resolve(&store, a));
    try std.testing.expectEqual(State.pure, try solver.resolve(&store, b));
}

test "effect solver handles deep chains with linear discovery and bounded work" {
    const gpa = std.testing.allocator;
    var store = try types.Store.init(gpa);
    defer store.deinit();
    const ret = try store.fresh();
    var root = try store.freshFromContent(try store.mkFuncEffectful(&.{}, ret));
    for (0..10000) |_| {
        root = try store.freshFromContent(try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{root}));
    }
    var solver = Solver.init(gpa);
    defer solver.deinit();
    try std.testing.expectEqual(State.effectful, try solver.resolve(&store, root));
    try std.testing.expectEqual(@as(usize, 10001), solver.slots.items.len);
    try std.testing.expectEqual(@as(usize, 10000), solver.edges.items.len);
    try std.testing.expectEqual(State.effectful, try solver.resolve(&store, root));
    try std.testing.expectEqual(@as(usize, 10000), solver.edges.items.len);
}

test "effect solver terminal queries allocate no scratch" {
    const gpa = std.testing.allocator;
    var store = try types.Store.init(gpa);
    defer store.deinit();
    const ret = try store.fresh();
    const pure = try store.freshFromContent(try store.mkFuncPure(&.{}, ret));
    const effect = try store.freshFromContent(try store.mkFuncEffectful(&.{}, ret));
    const unknown = try store.freshFromContent(try store.mkFuncUnbound(&.{}, ret));
    var failing = std.testing.FailingAllocator.init(gpa, .{ .fail_index = 0 });
    var solver = Solver.init(failing.allocator());
    defer solver.deinit();
    try std.testing.expectEqual(State.pure, try solver.resolve(&store, pure));
    try std.testing.expectEqual(State.effectful, try solver.resolve(&store, effect));
    try std.testing.expectEqual(State.unresolved, try solver.resolve(&store, unknown));
    try std.testing.expectEqual(@as(usize, 0), solver.slots.items.len);
    try std.testing.expect(!failing.has_induced_failure);
}

test "recorded effects follow every kind of change to a random graph" {
    const gpa = std.testing.allocator;
    var prng = std.Random.DefaultPrng.init(15153);
    const random = prng.random();
    for (0..60) |_| {
        var store = try types.Store.init(gpa);
        defer store.deinit();
        const ret = try store.fresh();
        var recorded = Solver.init(gpa);
        defer recorded.deinit();
        var fresh = Solver.init(gpa);
        defer fresh.deinit();
        var vars: [24]types.Var = undefined;
        for (&vars) |*var_| var_.* = try store.freshFromContent(try store.mkFuncUnbound(&.{}, ret));
        for (0..200) |_| {
            const mark = if (random.uintLessThan(u8, 4) == 0) store.beginProbe() else null;
            for (0..1 + random.uintLessThan(usize, 3)) |_| {
                const unifier_entry = store.enterUnifier();
                defer store.leaveUnifier(unifier_entry);
                const target = vars[random.uintLessThan(usize, vars.len)];
                const deps = [_]types.Var{ vars[random.uintLessThan(usize, vars.len)], vars[random.uintLessThan(usize, vars.len)] };
                const content = switch (random.uintLessThan(u8, 12)) {
                    0 => try store.mkFuncEffectful(&.{}, ret),
                    1, 2 => try store.mkFuncPure(&.{}, ret),
                    3 => try store.mkFuncUnbound(&.{}, ret),
                    4 => types.Content{ .flex = types.Flex.init() },
                    else => try store.mkFuncUnboundWithEffectDeps(&.{}, ret, deps[0 .. 1 + random.uintLessThan(usize, 2)]),
                };
                if (random.uintLessThan(u8, 8) == 0 and !store.sameClass(target, deps[0])) {
                    try store.unifierUnion(target, deps[0], .{ .content = content, .rank = .outermost });
                } else if (mark != null) {
                    try store.unifierSetVarContent(target, content);
                } else if (random.uintLessThan(u8, 8) == 0) {
                    try store.resetVarToUnbound(target, .outermost);
                } else {
                    try store.setVarContent(target, content);
                }
                if (random.boolean()) {
                    const var_ = vars[random.uintLessThan(usize, vars.len)];
                    fresh.reset();
                    try std.testing.expectEqual(try fresh.resolve(&store, var_), try recorded.resolveRecorded(&store, var_));
                }
            }
            if (mark) |*open| if (random.boolean()) try store.endProbeYes() else store.endProbeNo(open);
            fresh.reset();
            for (0..4) |_| {
                const var_ = vars[random.uintLessThan(usize, vars.len)];
                try std.testing.expectEqual(try fresh.resolve(&store, var_), try recorded.resolveRecorded(&store, var_));
            }
        }
    }
}

test "recorded effects of a chain built one function at a time take one step each" {
    const gpa = std.testing.allocator;
    var store = try types.Store.init(gpa);
    defer store.deinit();
    const ret = try store.fresh();
    var solver = Solver.init(gpa);
    defer solver.deinit();
    var inner = try store.freshFromContent(try store.mkFuncUnbound(&.{}, ret));
    const depth = 5000;
    var steps: usize = 0;
    for (0..depth) |_| {
        // A callee that calls its parameter, passed the function so far.
        const param = try store.freshFromContent(try store.mkFuncUnbound(&.{}, ret));
        const callee = try store.freshFromContent(try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{param}));
        try store.union_(param, inner, store.resolveVar(inner).desc);
        const before = solver.discovered;
        try std.testing.expectEqual(State.unresolved, try solver.resolveRecorded(&store, callee));
        steps += if (solver.discovered >= before) solver.discovered - before else solver.discovered;
        inner = try store.freshFromContent(try store.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{callee}));
    }
    try std.testing.expect(steps <= 6 * depth);
}
