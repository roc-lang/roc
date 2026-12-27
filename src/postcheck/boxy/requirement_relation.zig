//! Determines the types of a scheme's variables from its requirements.
//!
//! A requirement whose dispatcher's head is known selects a method, as
//! checking selects it, and the method's own type and requirements relate to
//! the requirement's callable: `inner = |Wrap.W(x)| x.deep()` returns
//! whatever `deep` returns, which its type alone does not say (design.md
//! "Evidence the checker leaves to lowering").
//!
//! The relation unifies types over cells: `variable` nodes from `cell_base`
//! up, each standing for a type not yet determined, or determined only in
//! part (the `List(c)` of a method that returns `[]`). A type's own
//! variables, those of the scope whose body is lowered, are fixed types.
//!
//! The relation is over instances: a method with what a requirement knows of
//! its variables. Each instance is one entry of a table however many
//! requirements reach it, and one that determines more requeues the instances
//! that read it. A recursion among methods is therefore an instance that
//! reads itself, and the work is bounded by the instances rather than by the
//! paths between them. The relation stops as soon as the root's variables are
//! determined.

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const check = @import("check");

const InstanceOrder = @import("../instance_order.zig");
const lower = @import("lower.zig");
const types = @import("types.zig");

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;
const static_dispatch = check.StaticDispatchRegistry;
const ModuleIndex = types.ModuleIndex;
const Program = lower.Program;
const Related = lower.Related;
const TypeId = types.TypeId;
const WorkerId = lower.WorkerId;
const invariant = types.invariant;

/// Where cells start: a variable at or past this index is a cell of a
/// relation, never a worker's scope variable.
const cell_base: u32 = 1 << 30;

/// The scheme a relation determines the variables of.
pub const Scheme = struct {
    /// The scheme's worker, or null for a generalized-local scope's.
    target: ?WorkerId,
    module: ModuleIndex,
    vars: []const checked.CheckedTypeId,
    /// The records and tag unions at the last of `vars`, which follow from
    /// the variables before them (`Worker.row_nodes`).
    row_nodes: []const lower.RowNode,
    params: []const static_dispatch.EvidenceParamRecord,

    fn determinable(self: Scheme) usize {
        return self.vars.len - self.row_nodes.len;
    }
};

/// Whether the root's literals that nothing determines take checking's
/// defaults, and its other undetermined variables their seals.
pub const Defaults = enum { none, seal };

/// Fill the variables of `scheme` that `related` leaves unrelated from its
/// requirements. `scope` is the worker whose scope variables `related`
/// names, or null where it names none.
pub fn determine(program: *Program, scope: ?WorkerId, scheme: Scheme, related: []Related, defaults: Defaults) Allocator.Error!void {
    if (allDetermined(scheme, related)) return;
    var relation: Relation = .{ .program = program, .scope = scope, .arena_state = base.SingleThreadArena.init(program.allocator) };
    defer relation.arena_state.deinit();
    try relation.run(scheme, related, defaults);
}

fn allDetermined(scheme: Scheme, related: []const Related) bool {
    for (related[0..scheme.determinable()]) |ty| if (ty == .none) return false;
    return true;
}

const Relation = struct {
    program: *Program,
    scope: ?WorkerId,
    arena_state: base.SingleThreadArena,
    cells: std.ArrayList(Cell) = .empty,
    /// What each variable a type names is with every bound cell replaced,
    /// for the variables resolved since a cell was last bound.
    resolved: lower.HashedBindings = .empty,
    /// Pairs of types `unify` has yet to relate, and those it has related.
    pairs: std.ArrayList([2]TypeId) = .empty,
    related_pairs: std.AutoHashMapUnmanaged(Program.TypePairKey, void) = .empty,
    /// Cells before this one existed before the requirement being related;
    /// `news` is whether relating one bound such a cell since it was last
    /// cleared.
    settled_cells: u32 = 0,
    news: bool = false,
    instances: std.ArrayList(Instance) = .empty,
    by_entry: std.HashMapUnmanaged(EntryKey, InstanceId, EntryKeyContext, std.hash_map.default_max_load_percentage) = .empty,
    /// The instances whose requirements have yet to be related, the next one
    /// last.
    pending: std.ArrayList(InstanceId) = .empty,

    const InstanceId = u32;

    /// A type not yet determined.
    const Cell = struct {
        binding: Related = .none,
        origin: Origin,
    };

    /// The scheme variable a cell stands for, which says what the cell seals
    /// to where nothing determines it.
    const Origin = struct {
        module: ModuleIndex,
        variable: checked.CheckedTypeId,
        seal: Seal,

        /// How specific the seal is: a variable a literal or a row also is
        /// seals as that.
        const Seal = enum(u8) { unconstrained, row, literal };
    };

    /// Types with their undetermined cells numbered in the order the types
    /// name them, so that equal knowledge is equal data.
    const Known = struct {
        types: []const TypeId = &.{},
        cells: []const Origin = &.{},

        fn eql(left: Known, right: Known) bool {
            if (!std.mem.eql(TypeId, left.types, right.types) or left.cells.len != right.cells.len) return false;
            for (left.cells, right.cells) |a, b| if (a.seal != b.seal) return false;
            return true;
        }
    };

    const Instance = struct {
        scheme: Scheme,
        /// The type of each of the scheme's variables, over cells.
        bound: []const TypeId,
        /// The method's function type, over cells; null for the root.
        callable: ?TypeId,
        requirements: []Requirement,
        /// What is determined of the callable, or of the root's variables,
        /// and how often that changed.
        known: Known,
        version: u32 = 0,
        readers: std.ArrayList(InstanceId) = .empty,
        queued: bool = false,
    };

    const Requirement = struct {
        param: static_dispatch.EvidenceParamRecord,
        dispatcher: TypeId,
        callable: TypeId,
        state: State = .open,

        const State = union(enum) {
            /// No method is selected yet.
            open,
            /// The method's type is related to the requirement's callable,
            /// its variables being the `bound` types; `read` is the instance
            /// last read for what its requirements determine, at that
            /// version.
            selected: struct { target: WorkerId, formal: TypeId, bound: []const TypeId, read: ?struct { instance: InstanceId, version: u32 } = null },
            /// The requirement determines nothing more.
            done,
        };
    };

    const EntryKey = struct { target: WorkerId, entry: Known };

    const EntryKeyContext = struct {
        pub fn hash(_: EntryKeyContext, key: EntryKey) u64 {
            return std.hash.Wyhash.hash(@backingInt(key.target), std.mem.sliceAsBytes(key.entry.types));
        }

        pub fn eql(_: EntryKeyContext, left: EntryKey, right: EntryKey) bool {
            return left.target == right.target and left.entry.eql(right.entry);
        }
    };

    fn arena(self: *Relation) Allocator {
        return self.arena_state.allocator();
    }

    fn run(self: *Relation, scheme: Scheme, related: []Related, defaults: Defaults) Allocator.Error!void {
        const bound = try self.arena().alloc(TypeId, related.len);
        for (bound[0..scheme.determinable()], related[0..scheme.determinable()], 0..) |*slot, ty, index| {
            slot.* = ty.get() orelse try self.newCell(try self.originOf(scheme.module, scheme.vars[index]));
        }
        const root = try self.add(scheme, bound, null);
        while (!self.determined(root)) {
            if (self.pending.pop()) |id| {
                self.instances.items[id].queued = false;
                try self.relateInstance(id);
            } else if (!try self.defaultLiterals(root, defaults)) break;
        }
        for (related[0..scheme.determinable()], self.instances.items[root].bound[0..scheme.determinable()]) |*slot, ty| {
            if (slot.* != .none) continue;
            slot.* = try self.result(ty, defaults);
        }
    }

    /// What the relation determined of a root variable of type `ty`: none
    /// where it determined nothing, or where it leaves part of the type open
    /// and the caller, not this relation, seals.
    fn result(self: *Relation, ty: TypeId, defaults: Defaults) Allocator.Error!Related {
        const known = try self.canonical(&.{ty});
        if (known.cells.len == 0) return .some(known.types[0]);
        if (defaults == .none) return .none;
        // The caller seals the variable itself, as a variable or as a
        // field's kind.
        if (cellIndex(self.program, known.types[0]) != null and known.cells[0].seal == .unconstrained) return .none;
        var seals: lower.HashedBindings = .empty;
        for (known.cells, 0..) |origin, index| {
            try seals.put(self.arena(), cell_base + @as(u32, @intCast(index)), try self.program.converter().sealedScheme(origin.module, origin.variable));
        }
        return .some(try self.substituteHashed(known.types[0], &seals));
    }

    // Instances

    fn add(self: *Relation, scheme: Scheme, bound: []TypeId, formal: ?TypeId) Allocator.Error!InstanceId {
        const program = self.program;
        for (scheme.row_nodes) |node| bound[node.index] = try program.plainValue(node.ty, bound);
        const env: types.Env = .{ .module = scheme.module, .vars = scheme.vars, .bound = bound };
        const requirements = try self.arena().alloc(Requirement, scheme.params.len);
        for (scheme.params, requirements) |param, *requirement| requirement.* = .{
            .param = param,
            .dispatcher = try program.converter().convert(scheme.module, param.dispatcher_ty, env),
            .callable = try program.converter().convert(scheme.module, param.callable_ty, env),
        };
        const id: InstanceId = @intCast(self.instances.items.len);
        const callable = if (formal) |ty| try program.plainValue(ty, bound) else null;
        try self.instances.append(self.arena(), .{
            .scheme = scheme,
            .bound = bound,
            .callable = callable,
            .requirements = requirements,
            .known = try self.canonical(if (callable) |ty| &.{ty} else bound[0..scheme.determinable()]),
        });
        if (requirements.len != 0) try self.enqueue(id);
        return id;
    }

    /// The instance of `target` reached knowing `entry` of its variables,
    /// which `reader` reads.
    fn instanceAt(self: *Relation, target: WorkerId, formal: TypeId, entry: Known, reader: InstanceId) Allocator.Error!InstanceId {
        const found = try self.by_entry.getOrPut(self.arena(), .{ .target = target, .entry = entry });
        if (!found.found_existing) {
            found.value_ptr.* = @intCast(self.instances.items.len);
            const scheme = try self.program.targetScheme(self.arena(), target);
            const bound = try self.arena().alloc(TypeId, scheme.vars.len);
            @memcpy(bound[0..entry.types.len], try self.instantiate(entry));
            _ = try self.add(scheme, bound, formal);
        }
        const id = found.value_ptr.*;
        const readers = &self.instances.items[id].readers;
        if (std.mem.findScalar(InstanceId, readers.items, reader) == null) try readers.append(self.arena(), reader);
        return id;
    }

    fn enqueue(self: *Relation, id: InstanceId) Allocator.Error!void {
        const instance = &self.instances.items[id];
        if (instance.queued) return;
        instance.queued = true;
        try self.pending.append(self.arena(), id);
    }

    fn determined(self: *const Relation, id: InstanceId) bool {
        return self.instances.items[id].known.cells.len == 0;
    }

    /// Relate the requirements of `id` until they determine no more, and
    /// requeue its readers where they determined something.
    fn relateInstance(self: *Relation, id: InstanceId) Allocator.Error!void {
        if (self.determined(id)) return;
        while (true) {
            self.news = false;
            for (0..self.instances.items[id].requirements.len) |index| {
                self.settled_cells = @intCast(self.cells.items.len);
                try self.relateRequirement(id, index);
            }
            if (!self.news) break;
        }
        const instance = &self.instances.items[id];
        const known = try self.canonical(if (instance.callable) |ty| &.{ty} else instance.bound[0..instance.scheme.determinable()]);
        if (known.eql(instance.known)) return;
        instance.known = known;
        instance.version += 1;
        for (instance.readers.items) |reader| try self.enqueue(reader);
    }

    fn relateRequirement(self: *Relation, id: InstanceId, index: usize) Allocator.Error!void {
        // The table of instances can move, but an instance's requirements
        // stay.
        const requirement = &self.instances.items[id].requirements[index];
        if (requirement.state == .done) return;
        // A requirement that names no undetermined cell determines none.
        if (!try self.namesCell(requirement.callable)) {
            requirement.state = .done;
            return;
        }
        if (requirement.state == .open) {
            if (cellIndex(self.program, self.head(requirement.dispatcher)) != null) return;
            requirement.state = try self.select(self.instances.items[id].scheme.module, requirement.*);
        }
        const selected = switch (requirement.state) {
            .open => unreachable, // the selection above leaves no requirement open
            .done => return,
            .selected => |selected| selected,
        };
        const entry = try self.canonical(selected.bound);
        if (entry.cells.len == 0) {
            requirement.state = .done;
            return;
        }
        const method = try self.instanceAt(selected.target, selected.formal, entry, id);
        const read = &self.instances.items[method];
        if (selected.read) |last| if (last.instance == method and last.version == read.version) return;
        requirement.state.selected.read = .{ .instance = method, .version = read.version };
        try self.unify(requirement.callable, (try self.instantiate(read.known))[0]);
    }

    /// Select what answers `requirement`, whose dispatcher's head is known,
    /// and relate its type to the requirement's callable.
    fn select(self: *Relation, module: ModuleIndex, requirement: Requirement) Allocator.Error!Requirement.State {
        const program = self.program;
        const dispatcher = try self.resolve(requirement.dispatcher);
        const method = requirement.param.method;
        const target: WorkerId, const entry: WorkerId = switch (try program.resolveRequirement(.{
            .module = module,
            .method = method,
            .structural = requirement.param.structural.get(),
            .dispatcher = dispatcher,
            .callable = requirement.callable,
        })) {
            .target => |target| .{ target, target },
            // The wrapper's value is the method (`DictionaryWalk.visit`).
            .callable_eval => |eval| .{ eval.wrapper, eval.entry },
            .structural => |structural| {
                const interface = try self.scopeInterface(dispatcher, module, method) orelse
                    try program.overrideInterface(@backingInt(structural.method), dispatcher);
                try self.unify(requirement.callable, interface);
                return .done;
            },
            // The body's scope holds the method, at the type its own
            // requirement names.
            .scope_variable => {
                if (try self.scopeInterface(dispatcher, module, method)) |interface| try self.unify(requirement.callable, interface);
                return .done;
            },
            .crash, .evidence_only => return .done,
        };
        const formal = try program.entryFormal(entry);
        const worker = program.worker(target).*;
        const bound = try self.arena().alloc(TypeId, worker.scheme_vars.len);
        const determinable = bound[0 .. worker.scheme_vars.len - worker.row_nodes.len];
        for (determinable, worker.scheme_vars[0..determinable.len]) |*slot, variable| slot.* = try self.newCell(try self.originOf(worker.module, variable));
        for (worker.row_nodes) |node| bound[node.index] = try program.plainValue(node.ty, bound);
        try self.unify(requirement.callable, try program.plainValue(formal, bound));
        if (worker.dictionary_params.len == 0) return .done;
        return .{ .selected = .{ .target = target, .formal = formal, .bound = determinable } };
    }

    /// The type the body's scope holds `method` of `dispatcher` at, where
    /// the dispatcher is a scope variable the scope has a dictionary for.
    fn scopeInterface(self: *Relation, dispatcher: TypeId, module: ModuleIndex, method: check.CheckedNames.MethodNameId) Allocator.Error!?TypeId {
        const index = switch (self.program.store.get(dispatcher)) {
            .variable => |index| index,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => return null,
        };
        const scope = self.scope orelse return null;
        const held = try self.program.scopeRequirement(scope, index, module, method) orelse return null;
        return held.callable;
    }

    /// Give a literal nothing determines its default, in each instance whose
    /// turn it is (`InstanceOrder.nextToDefault`). A method's literal its
    /// callable names is its caller's to determine. Returns whether any was
    /// defaulted.
    fn defaultLiterals(self: *Relation, root: InstanceId, defaults: Defaults) Allocator.Error!bool {
        const literals = try self.program.allocator.alloc(?u32, self.instances.items.len);
        defer self.program.allocator.free(literals);
        const holds = try self.program.allocator.alloc(bool, literals.len);
        defer self.program.allocator.free(holds);
        var any = false;
        for (literals, holds, 0..) |*literal, *held, index| {
            const id: InstanceId = @intCast(index);
            literal.* = if (id == root and defaults == .none) null else try self.ownLiteral(id);
            held.* = literal.* != null;
            any = any or held.*;
        }
        if (!any) return false;
        var scratch = base.SingleThreadArena.init(self.program.allocator);
        defer scratch.deinit();
        var reads = InstanceOrder.Reads.init(literals.len);
        for (self.instances.items, 0..) |instance, read| {
            for (instance.readers.items) |reader| try reads.add(scratch.allocator(), reader, @intCast(read));
        }
        const first = struct {
            fn first(_: void, left: u32, right: u32) bool {
                return left < right;
            }
        }.first;
        for (try InstanceOrder.nextToDefault(scratch.allocator(), &reads, holds, {}, first)) |id| {
            const literal = literals[id].?;
            const origin = self.cells.items[literal].origin;
            const default = try self.program.converter().numericDefault(origin.module, origin.variable) orelse invariant("a literal's variable has no numeric default");
            self.bind(literal, default);
            try self.enqueue(id);
        }
        return true;
    }

    /// The first undetermined literal among `id`'s variables that its
    /// callable does not name.
    fn ownLiteral(self: *Relation, id: InstanceId) Allocator.Error!?u32 {
        const instance = &self.instances.items[id];
        if (self.determined(id)) return null;
        var public: std.ArrayList(u32) = .empty;
        defer public.deinit(self.program.allocator);
        if (instance.callable) |callable| try self.appendCells(callable, &public);
        for (instance.bound[0..instance.scheme.determinable()]) |ty| {
            const cell = cellIndex(self.program, self.head(ty)) orelse continue;
            if (self.cells.items[cell].origin.seal != .literal) continue;
            if (std.mem.findScalar(u32, public.items, cell) == null) return cell;
        }
        return null;
    }

    // Cells

    fn originOf(self: *Relation, module: ModuleIndex, variable: checked.CheckedTypeId) Allocator.Error!Origin {
        const seal: Origin.Seal = switch (self.program.module(module).types().payload(variable)) {
            .flex, .rigid => |payload| if (try self.program.converter().numericDefault(module, variable) != null) .literal else if (payload.row_default != null) .row else .unconstrained,
            .pending, .field_kind, .err, .alias, .record, .tuple, .nominal, .function, .empty_record, .tag_union, .empty_tag_union => .unconstrained,
        };
        return .{ .module = module, .variable = variable, .seal = seal };
    }

    fn newCell(self: *Relation, origin: Origin) Allocator.Error!TypeId {
        const index: u32 = @intCast(self.cells.items.len);
        try self.cells.append(self.arena(), .{ .origin = origin });
        return try self.program.store.variable(cell_base + index);
    }

    /// The types of `known`, each of its cells a new one.
    fn instantiate(self: *Relation, known: Known) Allocator.Error![]const TypeId {
        if (known.cells.len == 0) return known.types;
        var fresh: lower.HashedBindings = .empty;
        for (known.cells, 0..) |origin, index| try fresh.put(self.arena(), cell_base + @as(u32, @intCast(index)), try self.newCell(origin));
        const out = try self.arena().alloc(TypeId, known.types.len);
        for (known.types, out) |ty, *slot| slot.* = try self.substituteHashed(ty, &fresh);
        return out;
    }

    /// `ty` with the cells `bindings` binds replaced; a variable it does not
    /// bind is a scope's own and stays.
    fn substituteHashed(self: *Relation, ty: TypeId, bindings: *lower.HashedBindings) Allocator.Error!TypeId {
        if (self.program.store.isVariableFree(ty)) return ty;
        var named: std.ArrayList(u32) = .empty;
        defer named.deinit(self.program.allocator);
        try self.appendVariables(ty, &named);
        for (named.items) |index| {
            if (index >= cell_base) continue;
            const entry = try bindings.getOrPut(self.arena(), index);
            if (!entry.found_existing) entry.value_ptr.* = try self.program.store.variable(index);
        }
        return try self.program.substituteIn(self.program.allocator, ty, .{ .hashed = bindings });
    }

    fn canonical(self: *Relation, roots: []const TypeId) Allocator.Error!Known {
        const out = try self.arena().alloc(TypeId, roots.len);
        var named: std.ArrayList(u32) = .empty;
        defer named.deinit(self.program.allocator);
        for (roots, out) |ty, *slot| {
            slot.* = try self.resolve(ty);
            try self.appendCells(slot.*, &named);
        }
        if (named.items.len == 0) return .{ .types = out };
        var numbers: lower.HashedBindings = .empty;
        var cells: std.ArrayList(Origin) = .empty;
        for (named.items) |cell| {
            const entry = try numbers.getOrPut(self.arena(), cell_base + cell);
            if (entry.found_existing) continue;
            entry.value_ptr.* = try self.program.store.variable(cell_base + @as(u32, @intCast(cells.items.len)));
            try cells.append(self.arena(), self.cells.items[cell].origin);
        }
        for (out) |*slot| slot.* = try self.substituteHashed(slot.*, &numbers);
        return .{ .types = out, .cells = cells.items };
    }

    /// `ty`, or what the cell it is was determined to be.
    fn head(self: *const Relation, ty: TypeId) TypeId {
        var current = ty;
        while (cellIndex(self.program, current)) |cell| current = self.cells.items[cell].binding.get() orelse return current;
        return current;
    }

    /// `ty` with every determined cell replaced.
    fn resolve(self: *Relation, root: TypeId) Allocator.Error!TypeId {
        if (self.program.store.isVariableFree(root)) return root;
        const gpa = self.program.allocator;
        var stack: std.ArrayList(u32) = .empty;
        defer stack.deinit(gpa);
        try self.appendVariables(root, &stack);
        while (stack.items.len != 0) {
            const index = stack.items[stack.items.len - 1];
            if (self.resolved.contains(index)) {
                _ = stack.pop();
                continue;
            }
            const binding = if (index >= cell_base) self.cells.items[index - cell_base].binding.get() else null;
            const value = if (binding) |ty| blk: {
                const waiting = stack.items.len;
                try self.appendVariables(ty, &stack);
                const ready = for (stack.items[waiting..]) |inner| {
                    if (!self.resolved.contains(inner)) break false;
                } else true;
                if (!ready) continue;
                stack.shrinkRetainingCapacity(waiting);
                break :blk if (self.program.store.isVariableFree(ty)) ty else try self.program.substituteIn(gpa, ty, .{ .hashed = &self.resolved });
            } else try self.program.store.variable(index);
            try self.resolved.put(self.arena(), index, value);
            _ = stack.pop();
        }
        return try self.program.substituteIn(gpa, root, .{ .hashed = &self.resolved });
    }

    /// Append the undetermined cells of `ty`, whose determined ones are
    /// already replaced or are followed here, in the order it names them.
    fn appendCells(self: *Relation, ty: TypeId, out: *std.ArrayList(u32)) Allocator.Error!void {
        const gpa = self.program.allocator;
        var named: std.ArrayList(u32) = .empty;
        defer named.deinit(gpa);
        try self.appendVariables(try self.resolve(ty), &named);
        for (named.items) |index| if (index >= cell_base) try out.append(gpa, index - cell_base);
    }

    /// Append the variables `root` names, fields' kinds included, each once,
    /// in the order it names them.
    fn appendVariables(self: *Relation, root: TypeId, out: *std.ArrayList(u32)) Allocator.Error!void {
        const store = &self.program.store;
        const gpa = self.program.allocator;
        if (store.isVariableFree(root)) return;
        if (store.get(root) == .variable) return try out.append(gpa, store.get(root).variable);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(gpa);
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(gpa);
        try pending.append(gpa, root);
        const first = out.items.len;
        while (pending.pop()) |ty| {
            if (store.isVariableFree(ty) or (try seen.getOrPut(gpa, ty)).found_existing) continue;
            switch (store.get(ty)) {
                .variable => |index| try appendOnce(gpa, out, first, index),
                .record => |record| {
                    for (store.fieldSpan(record.fields)) |field| {
                        if (field.kind == .variable_slot) try appendOnce(gpa, out, first, field.slot_variable);
                        try pending.append(gpa, field.ty);
                    }
                    if (record.ext.get()) |ext| try pending.append(gpa, ext);
                    try pending.appendSlice(gpa, store.paddingTypes(record));
                },
                .tuple => |items| try pending.appendSlice(gpa, store.span(items)),
                .tag_union => |tag_union| {
                    for (store.tagSpan(tag_union.tags)) |tag| try pending.appendSlice(gpa, store.span(tag.payloads));
                    if (tag_union.ext) |ext| try pending.append(gpa, ext);
                },
                .list => |elem| try pending.append(gpa, elem),
                .box => |payload| try pending.append(gpa, payload),
                .nominal => |nominal| try pending.appendSlice(gpa, store.nominalArgs(nominal)),
                .function => |function| {
                    try pending.appendSlice(gpa, store.span(function.args));
                    try pending.append(gpa, function.ret);
                },
                .primitive, .empty_record => {},
            }
        }
    }

    fn appendOnce(gpa: Allocator, out: *std.ArrayList(u32), first: usize, index: u32) Allocator.Error!void {
        if (std.mem.findScalar(u32, out.items[first..], index) == null) try out.append(gpa, index);
    }

    fn namesCell(self: *Relation, ty: TypeId) Allocator.Error!bool {
        var named: std.ArrayList(u32) = .empty;
        defer named.deinit(self.program.allocator);
        try self.appendCells(ty, &named);
        return named.items.len != 0;
    }

    fn bind(self: *Relation, cell: u32, ty: TypeId) void {
        self.cells.items[cell].binding = .some(ty);
        self.resolved.clearRetainingCapacity();
        if (cell < self.settled_cells) self.news = true;
    }

    /// Make the undetermined cell `cell` the type `ty`, no part of which can
    /// be the cell itself in a finite type.
    fn determineCell(self: *Relation, cell: u32, ty: TypeId) Allocator.Error!void {
        const other = cellIndex(self.program, ty) orelse {
            var named: std.ArrayList(u32) = .empty;
            defer named.deinit(self.program.allocator);
            try self.appendCells(ty, &named);
            if (std.mem.findScalar(u32, named.items, cell) != null) return;
            return self.bind(cell, ty);
        };
        if (other == cell) return;
        // The older cell stays, so relating a type to a fresh instance of
        // itself determines nothing.
        const kept = @min(cell, other);
        const dropped = @max(cell, other);
        const seal = self.cells.items[dropped].origin.seal;
        if (@backingInt(seal) > @backingInt(self.cells.items[kept].origin.seal)) {
            self.cells.items[kept].origin = self.cells.items[dropped].origin;
            if (kept < self.settled_cells) self.news = true;
        }
        self.bind(dropped, try self.program.store.variable(cell_base + kept));
    }

    // Unification

    /// Relate two types that are equal, determining what either leaves open
    /// from the other. Positions that differ, as only a reported type error
    /// or a widened row makes them, relate nothing. Relating one pair of types
    /// again would determine nothing further, so each pair is related once,
    /// however many positions share it.
    fn unify(self: *Relation, left: TypeId, right: TypeId) Allocator.Error!void {
        const store = &self.program.store;
        std.debug.assert(self.pairs.items.len == 0);
        self.related_pairs.clearRetainingCapacity();
        try self.pair(left, right);
        while (self.pairs.pop()) |next| {
            const a = self.head(next[0]);
            const b = self.head(next[1]);
            if (a == b or (store.isVariableFree(a) and store.isVariableFree(b))) continue;
            if ((try self.related_pairs.getOrPut(self.arena(), .{ .left = a, .right = b })).found_existing) continue;
            if (@import("builtin").is_test) self.program.test_type_pairs += 1;
            if (cellIndex(self.program, a)) |cell| {
                try self.determineCell(cell, b);
                continue;
            }
            if (cellIndex(self.program, b)) |cell| {
                try self.determineCell(cell, a);
                continue;
            }
            const lhs = store.get(a);
            const rhs = store.get(b);
            if (isRecord(lhs) and isRecord(rhs)) {
                try self.unifyRecords(a, b);
                continue;
            }
            if (std.meta.activeTag(lhs) != std.meta.activeTag(rhs)) {
                // A nominal shares its backing's representation, and Bool is
                // the tag union `[False, True]`.
                if (lhs == .nominal and lhs.nominal.has_backing) {
                    try self.pair(try self.program.converter().backing(a), b);
                } else if (rhs == .nominal and rhs.nominal.has_backing) {
                    try self.pair(a, try self.program.converter().backing(b));
                } else if (lhs == .primitive and lhs.primitive == .bool and rhs == .tag_union) {
                    try self.pair(try self.program.boolUnion(), b);
                } else if (rhs == .primitive and rhs.primitive == .bool and lhs == .tag_union) {
                    try self.pair(a, try self.program.boolUnion());
                }
                continue;
            }
            switch (lhs) {
                .list => |elem| try self.pair(elem, rhs.list),
                .box => |payload| try self.pair(payload, rhs.box),
                .tuple => |items| try self.pairAll(store.span(items), store.span(rhs.tuple)),
                .function => |function| {
                    try self.pairAll(store.span(function.args), store.span(rhs.function.args));
                    try self.pair(function.ret, rhs.function.ret);
                },
                .nominal => |nominal| if (std.meta.eql(nominal.decl, rhs.nominal.decl)) try self.pairAll(store.nominalArgs(nominal), store.nominalArgs(rhs.nominal)),
                .tag_union => try self.unifyTagUnions(a, b),
                .record, .empty_record => unreachable, // two records relate above
                .primitive, .variable => {},
            }
        }
    }

    fn pair(self: *Relation, left: TypeId, right: TypeId) Allocator.Error!void {
        try self.pairs.append(self.arena(), .{ left, right });
    }

    fn pairAll(self: *Relation, left: []const TypeId, right: []const TypeId) Allocator.Error!void {
        if (left.len != right.len) return;
        for (left, right) |a, b| try self.pair(a, b);
    }

    fn unifyTagUnions(self: *Relation, left: TypeId, right: TypeId) Allocator.Error!void {
        const store = &self.program.store;
        var rows: [2]std.ArrayList(types.TagInput) = .{ .empty, .empty };
        var tails: [2]?TypeId = .{ null, null };
        for ([_]TypeId{ left, right }, &rows, &tails) |root, *row, *tail| {
            var current: TypeId = root;
            while (true) {
                const tag_union = switch (store.get(current)) {
                    .tag_union => |tag_union| tag_union,
                    .variable => {
                        tail.* = current;
                        break;
                    },
                    .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function => invariant("a tag row's remainder is not a tag row"),
                };
                for (store.tagSpan(tag_union.tags)) |tag| {
                    if (tagIn(row.items, tag.name, tag.payloads.len) == null) try row.append(self.arena(), .{ .name = tag.name, .payloads = store.span(tag.payloads) });
                }
                current = self.head(tag_union.ext orelse break);
            }
        }
        var only: [2]std.ArrayList(types.TagInput) = .{ .empty, .empty };
        for (rows[0].items) |tag| {
            if (tagIn(rows[1].items, tag.name, tag.payloads.len)) |other| try self.pairAll(tag.payloads, other.payloads) else try only[0].append(self.arena(), tag);
        }
        for (rows[1].items) |tag| if (tagIn(rows[0].items, tag.name, tag.payloads.len) == null) try only[1].append(self.arena(), tag);
        for (&only) |*extra| std.mem.sort(types.TagInput, extra.items, store, struct {
            fn lessThan(s: *types.Store, a: types.TagInput, b: types.TagInput) bool {
                return s.nameLessThan(a.name, b.name);
            }
        }.lessThan);
        try self.unifyTails(tails, .{ only[0].items.len != 0, only[1].items.len != 0 }, &only, struct {
            fn row(relation: *Relation, tags: *const std.ArrayList(types.TagInput), tail: ?TypeId) Allocator.Error!TypeId {
                return try relation.program.store.intern(.{ .tag_union = .{ .tags = tags.items, .ext = tail } });
            }
        }.row);
    }

    fn tagIn(tags: []const types.TagInput, name: types.NameId, arity: usize) ?types.TagInput {
        for (tags) |tag| if (tag.name == name and tag.payloads.len == arity) return tag;
        return null;
    }

    fn unifyRecords(self: *Relation, left: TypeId, right: TypeId) Allocator.Error!void {
        const store = &self.program.store;
        var rows: [2]std.ArrayList(types.Field) = .{ .empty, .empty };
        var tails: [2]?TypeId = .{ null, null };
        for ([_]TypeId{ left, right }, &rows, &tails) |root, *row, *tail| {
            var current: TypeId = root;
            while (true) {
                const record = switch (store.get(current)) {
                    .record => |record| record,
                    .empty_record => break,
                    .variable => {
                        tail.* = current;
                        break;
                    },
                    .primitive, .tag_union, .tuple, .list, .box, .nominal, .function => invariant("a record row's remainder is not a record"),
                };
                for (store.fieldSpan(record.fields)) |field| {
                    if (fieldIn(row.items, field.name) == null) try row.append(self.arena(), field);
                }
                current = self.head(record.ext.get() orelse break);
            }
        }
        const lhs = store.get(left);
        const rhs = store.get(right);
        if (lhs == .record and rhs == .record and lhs.record.declared.get() != null and rhs.record.declared.get() != null) {
            try self.pairAll(store.paddingTypes(lhs.record), store.paddingTypes(rhs.record));
        }
        var only: [2]std.ArrayList(types.Field) = .{ .empty, .empty };
        for (rows[0].items) |field| {
            const other = fieldIn(rows[1].items, field.name) orelse {
                try only[0].append(self.arena(), field);
                continue;
            };
            try self.pair(field.ty, other.ty);
            // A kind variable takes the field's storage on the other side.
            if (field.kind == .variable_slot or other.kind == .variable_slot) {
                const storage = try self.program.layouts.fieldStorage(field);
                const other_storage = try self.program.layouts.fieldStorage(other);
                if (cellIndex(self.program, self.head(storage)) != null or cellIndex(self.program, self.head(other_storage)) != null) try self.pair(storage, other_storage);
            }
        }
        for (rows[1].items) |field| if (fieldIn(rows[0].items, field.name) == null) try only[1].append(self.arena(), field);
        for (&only) |*extra| std.mem.sort(types.Field, extra.items, store, struct {
            fn lessThan(s: *types.Store, a: types.Field, b: types.Field) bool {
                return s.nameLessThan(a.name, b.name);
            }
        }.lessThan);
        try self.unifyTails(tails, .{ only[0].items.len != 0, only[1].items.len != 0 }, &only, struct {
            fn row(relation: *Relation, fields: *const std.ArrayList(types.Field), tail: ?TypeId) Allocator.Error!TypeId {
                if (fields.items.len == 0 and tail == null) return try relation.program.store.emptyRecord();
                return try relation.program.store.intern(.{ .record = .{ .fields = fields.items, .ext = tail } });
            }
        }.row);
    }

    fn fieldIn(fields: []const types.Field, name: types.NameId) ?types.Field {
        for (fields) |field| if (field.name == name) return field;
        return null;
    }

    /// Relate the remainders `tails` of two equal rows, null for a closed
    /// row's: each open one is what the other row lists (`only`, where
    /// `lists` says it lists anything) that its own does not, then the
    /// remainder they share.
    fn unifyTails(self: *Relation, tails: [2]?TypeId, lists: [2]bool, only: anytype, comptime row: anytype) Allocator.Error!void {
        const cells: [2]?u32 = .{
            if (tails[0]) |tail| cellIndex(self.program, tail) else null,
            if (tails[1]) |tail| cellIndex(self.program, tail) else null,
        };
        if (cells[0] != null and cells[0] == cells[1]) return;
        var shared = tails;
        if (cells[0] != null and cells[1] != null and lists[0] and lists[1]) {
            const rest = try self.newCell(self.cells.items[cells[0].?].origin);
            shared = .{ rest, rest };
        }
        for (cells, 0..) |maybe_cell, side| {
            const cell = maybe_cell orelse continue;
            const other = 1 - side;
            // Where only the other side's remainder is open to what this one
            // lists, that remainder names this one.
            if (cells[other] != null and lists[side] and !lists[other]) continue;
            try self.determineCell(cell, if (lists[other] or shared[other] == null) try row(self, &only[other], shared[other]) else shared[other].?);
            if (!lists[side] and !lists[other]) return;
        }
    }
};

fn isRecord(node: types.Node) bool {
    return switch (node) {
        .record, .empty_record => true,
        .primitive, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => false,
    };
}

/// The cell `ty` is, if it is one.
fn cellIndex(program: *const Program, ty: TypeId) ?u32 {
    return switch (program.store.get(ty)) {
        .variable => |index| if (index >= cell_base) index - cell_base else null,
        .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => null,
    };
}

/// What a cell `depth` pairs deep, each holding the one below it twice, is
/// determined to be where that type unifies with `actual`.
pub fn testUnifyNested(program: *Program, actual: TypeId, depth: usize) Allocator.Error!TypeId {
    var relation: Relation = .{ .program = program, .scope = null, .arena_state = base.SingleThreadArena.init(program.allocator) };
    defer relation.arena_state.deinit();
    const cell = try relation.newCell(.{ .module = @fromBackingInt(0), .variable = @fromBackingInt(0), .seal = .unconstrained });
    var root = cell;
    for (0..depth) |_| root = try program.store.intern(.{ .tuple = &.{ root, root } });
    try relation.unify(root, actual);
    return relation.head(cell);
}
