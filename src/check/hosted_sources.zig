//! Where a hosted declaration's type variables get their values from.
//!
//! The host implements one function for every instantiation of a hosted
//! declaration's type variables, and never learns which type a caller chose.
//! Every value the host gives Roc must therefore be one the host can build
//! from the values Roc gave it. Each position in the signature has a
//! direction: a value there flows either from Roc to the host or from the host
//! to Roc. The declaration's arguments flow to the host and its result flows
//! to Roc, and every function type reverses the direction of its own
//! arguments.
//!
//! A function flowing to the host is one Roc made (a callback): the host may
//! call it, and its result is then a value Roc gave the host, but only if the
//! host can build the callback's arguments. A function flowing to Roc is one
//! the host makes (a function it returns, or passes to a callback): Roc calls
//! it with arguments the host can use while building that function's result,
//! and nowhere else. A type variable at a position flowing to the host is
//! available where the host holds that position: a declaration argument
//! everywhere, a parameter of a host-made function inside that function, and
//! a callback's result wherever the host can call the callback. A type
//! variable at a position of the declaration's result, including the result
//! of every host-made function inside it, must be available there.
//! Positions inside a callback's arguments are not obligations of their own:
//! they decide only whether the host can call that callback.
//!
//! A nominal type's backing says where its arguments' values are, so the walk
//! opens the backing through a scoped type view, which substitutes the
//! arguments without touching the solver. An argument its declaration's
//! backing never mentions (through any structure, or through another nominal
//! type's argument that the other backing mentions) is a type parameter with
//! no value behind it, such as `a` in a typed handle `Capability(a) :=
//! [Capability(U64)]`: the type it names is fixed by the handle value itself,
//! so that argument has the nominal's own direction. `Box` and `List` hold
//! their arguments' values directly.

const std = @import("std");
const types = @import("types");
const TypeView = @import("type_view.zig");

const Var = types.Var;
const Allocator = std.mem.Allocator;

const Flow = enum { to_host, to_roc };

/// Interned sorted sets of function vars, each named by its index. A scope is
/// the set of host-made functions whose parameters the host holds at a
/// position; a guard set is the set of callbacks whose results a position is
/// part of.
const VarSets = struct {
    sets: std.ArrayList([]const Var) = .empty,
    index: std.HashMapUnmanaged([]const Var, u32, SetContext, std.hash_map.default_max_load_percentage) = .empty,
    scratch: std.ArrayList(Var) = .empty,

    fn deinit(self: *VarSets, gpa: Allocator) void {
        for (self.sets.items) |set| gpa.free(set);
        self.sets.deinit(gpa);
        self.index.deinit(gpa);
        self.scratch.deinit(gpa);
    }

    fn intern(self: *VarSets, gpa: Allocator, sorted: []const Var) Allocator.Error!u32 {
        if (self.index.get(sorted)) |id| return id;
        const owned = try gpa.dupe(Var, sorted);
        errdefer gpa.free(owned);
        try self.sets.ensureUnusedCapacity(gpa, 1);
        const id: u32 = @intCast(self.sets.items.len);
        try self.index.put(gpa, owned, id);
        self.sets.appendAssumeCapacity(owned);
        return id;
    }

    fn get(self: *const VarSets, id: u32) []const Var {
        return self.sets.items[id];
    }

    fn contains(self: *const VarSets, id: u32, var_: Var) bool {
        for (self.get(id)) |member| {
            if (member == var_) return true;
        }
        return false;
    }

    fn with(self: *VarSets, gpa: Allocator, id: u32, var_: Var) Allocator.Error!u32 {
        if (self.contains(id, var_)) return id;
        self.scratch.clearRetainingCapacity();
        try self.scratch.appendSlice(gpa, self.get(id));
        try self.scratch.append(gpa, var_);
        std.mem.sort(Var, self.scratch.items, {}, lessThan);
        return try self.intern(gpa, self.scratch.items);
    }

    fn unionOf(self: *VarSets, gpa: Allocator, a: u32, b: u32) Allocator.Error!u32 {
        if (a == b or self.isSubset(b, a)) return a;
        if (self.isSubset(a, b)) return b;
        self.scratch.clearRetainingCapacity();
        const left = self.get(a);
        const right = self.get(b);
        var i: usize = 0;
        var j: usize = 0;
        while (i < left.len or j < right.len) {
            if (j == right.len or (i < left.len and lessThan({}, left[i], right[j]))) {
                try self.scratch.append(gpa, left[i]);
                i += 1;
            } else if (i == left.len or lessThan({}, right[j], left[i])) {
                try self.scratch.append(gpa, right[j]);
                j += 1;
            } else {
                try self.scratch.append(gpa, left[i]);
                i += 1;
                j += 1;
            }
        }
        return try self.intern(gpa, self.scratch.items);
    }

    /// Whether every member of `a` is a member of `b`.
    fn isSubset(self: *const VarSets, a: u32, b: u32) bool {
        const small = self.get(a);
        const large = self.get(b);
        var j: usize = 0;
        for (small) |member| {
            while (j < large.len and lessThan({}, large[j], member)) j += 1;
            if (j == large.len or large[j] != member) return false;
            j += 1;
        }
        return true;
    }

    fn lessThan(_: void, a: Var, b: Var) bool {
        return @backingInt(a) < @backingInt(b);
    }

    const SetContext = struct {
        pub fn hash(_: SetContext, set: []const Var) u64 {
            var hasher = std.hash.Wyhash.init(0);
            for (set) |member| std.hash.autoHash(&hasher, member);
            return hasher.final();
        }

        pub fn eql(_: SetContext, a: []const Var, b: []const Var) bool {
            if (a.len != b.len) return false;
            for (a, b) |left, right| {
                if (left != right) return false;
            }
            return true;
        }
    };
};

/// A callback, at the scope where the host receives it.
const Callback = struct { function: Var, home: u32 };

const Position = struct {
    var_: Var,
    flow: Flow,
    scope: u32,
    /// The callbacks whose results this position is part of, in its scope.
    guards: u32,
    /// The innermost callback whose arguments this position is part of.
    owner: ?Callback,
};

/// A type variable at a position flowing to the host.
const Source = struct { var_: Var, scope: u32, guards: u32 };
/// A type variable at a position flowing to Roc.
const Need = struct { var_: Var, scope: u32 };
/// A type variable the host must supply to call `owner`.
const Prerequisite = struct { need: Need, owner: Callback };

/// For each nominal declaration, which of its formals its backing mentions,
/// directly or as an argument of another nominal whose backing mentions that
/// argument.
const MentionedFormals = struct {
    marks: std.AutoHashMapUnmanaged(types.NominalDecl.Idx, []bool) = .empty,

    fn deinit(self: *MentionedFormals, gpa: Allocator) void {
        var values = self.marks.valueIterator();
        while (values.next()) |marks| gpa.free(marks.*);
        self.marks.deinit(gpa);
    }

    /// The marks of `declaration`, computed with those of every declaration
    /// its backing reaches. Mentions only grow, so the computation repeats
    /// over every reached declaration until no mark changes.
    fn of(
        self: *MentionedFormals,
        gpa: Allocator,
        source: *const types.Store,
        declaration: types.NominalDecl.Idx,
        context: anytype,
    ) Allocator.Error![]const bool {
        if (self.marks.get(declaration)) |marks| return marks;
        var computing = std.AutoArrayHashMapUnmanaged(types.NominalDecl.Idx, []bool).empty;
        defer {
            for (computing.values()) |marks| gpa.free(marks);
            computing.deinit(gpa);
        }
        {
            const marks = try falseMarks(gpa, source, declaration);
            errdefer gpa.free(marks);
            try computing.put(gpa, declaration, marks);
        }
        var pending: std.ArrayList(Var) = .empty;
        defer pending.deinit(gpa);
        var visited: std.AutoHashMapUnmanaged(Var, void) = .empty;
        defer visited.deinit(gpa);
        var changed = true;
        while (changed) {
            changed = false;
            var index: usize = 0;
            while (index < computing.count()) : (index += 1) {
                const current = computing.keys()[index];
                const decl = source.getNominalDecl(current);
                const formals = source.sliceVars(decl.formals);
                visited.clearRetainingCapacity();
                pending.clearRetainingCapacity();
                try pending.append(gpa, decl.backing);
                while (pending.pop()) |var_| {
                    const resolved = source.resolveVar(var_);
                    if ((try visited.getOrPut(gpa, resolved.var_)).found_existing) continue;
                    switch (resolved.desc.content) {
                        .flex, .rigid => for (formals, 0..) |formal, formal_index| {
                            if (!formalMatches(source, formal, resolved)) continue;
                            const marks = computing.values()[index];
                            if (!marks[formal_index]) {
                                marks[formal_index] = true;
                                changed = true;
                            }
                        },
                        .err, .field_presence => {},
                        .alias => |alias| try pending.append(gpa, source.getAliasBackingVar(alias)),
                        .structure => |flat| switch (flat) {
                            .fn_pure, .fn_effectful, .fn_unbound => |func| {
                                try pending.appendSlice(gpa, source.sliceVars(func.args));
                                try pending.append(gpa, func.ret);
                            },
                            .record => |record| {
                                for (source.getRecordFieldsSlice(record.fields).items(.presence)) |presence| try pending.append(gpa, presence.typeVar());
                            },
                            .tuple => |tuple| try pending.appendSlice(gpa, source.sliceVars(tuple.elems)),
                            .tag_union => |tag_union| {
                                for (source.getTagsSlice(tag_union.tags).items(.args)) |tag_args| try pending.appendSlice(gpa, source.sliceVars(tag_args));
                            },
                            .empty_record, .empty_tag_union => {},
                            .nominal_type => |nominal| {
                                const args = source.sliceNominalArgs(nominal);
                                if (context.holdsArguments(nominal)) {
                                    try pending.appendSlice(gpa, args);
                                    continue;
                                }
                                const nested = context.declOf(nominal) orelse {
                                    try pending.appendSlice(gpa, args);
                                    continue;
                                };
                                const nested_marks = self.marks.get(nested) orelse computing.get(nested) orelse marks: {
                                    const marks = try falseMarks(gpa, source, nested);
                                    errdefer gpa.free(marks);
                                    try computing.put(gpa, nested, marks);
                                    changed = true;
                                    break :marks marks;
                                };
                                for (args, nested_marks) |arg, mentioned| {
                                    if (mentioned) try pending.append(gpa, arg);
                                }
                            },
                        },
                    }
                }
            }
        }
        try self.marks.ensureUnusedCapacity(gpa, @intCast(computing.count()));
        for (computing.keys(), computing.values()) |decl, marks| self.marks.putAssumeCapacity(decl, marks);
        computing.clearRetainingCapacity();
        return self.marks.get(declaration).?;
    }

    fn falseMarks(gpa: Allocator, source: *const types.Store, declaration: types.NominalDecl.Idx) Allocator.Error![]bool {
        const marks = try gpa.alloc(bool, source.getNominalDecl(declaration).formals.count);
        @memset(marks, false);
        return marks;
    }

    /// A template position stands for a formal when it is the formal's root,
    /// or a rigid of the same name, as `TypeView` substitutes it.
    fn formalMatches(source: *const types.Store, formal: Var, value: types.ResolvedVarDesc) bool {
        const resolved = source.resolveVar(formal);
        if (value.isRootedAt(resolved.var_)) return true;
        if (resolved.desc.content != .rigid or value.desc.content != .rigid) return false;
        return value.desc.content.rigid.name.eql(resolved.desc.content.rigid.name);
    }
};

/// The first type variable, in walk order, of a position of the hosted
/// signature `root`'s result that the host cannot obtain a value of, or null if
/// it can obtain every one. `root` is the hosted declaration's own function
/// type. `context.holdsArguments(nominal)` says whether a nominal is a builtin
/// container whose values are its arguments' values (`Box`, `List`), and
/// `context.declOf(nominal)` names the valid declaration whose backing the
/// view opens, or null for a nominal without one.
pub fn findUnsourcedVariable(
    gpa: Allocator,
    source: *const types.Store,
    root: Var,
    context: anytype,
) Allocator.Error!?Var {
    if (!try resultMentionsVariable(gpa, source, root)) return null;
    var view = TypeView.init(gpa, source);
    defer view.deinit();
    var mentioned: MentionedFormals = .{};
    defer mentioned.deinit(gpa);
    var scopes: VarSets = .{};
    defer scopes.deinit(gpa);
    var guard_sets: VarSets = .{};
    defer guard_sets.deinit(gpa);
    const empty_scope = try scopes.intern(gpa, &.{});
    const no_guards = try guard_sets.intern(gpa, &.{});

    var sources: std.ArrayList(Source) = .empty;
    defer sources.deinit(gpa);
    var obligations: std.ArrayList(Need) = .empty;
    defer obligations.deinit(gpa);
    var prerequisites: std.ArrayList(Prerequisite) = .empty;
    defer prerequisites.deinit(gpa);
    var callbacks: std.ArrayList(Callback) = .empty;
    defer callbacks.deinit(gpa);

    // Collect every position's role in one walk.
    var pending: std.ArrayList(Position) = .empty;
    defer pending.deinit(gpa);
    var visited: std.AutoHashMapUnmanaged(Position, void) = .empty;
    defer visited.deinit(gpa);
    try pending.append(gpa, .{ .var_ = root, .flow = .to_roc, .scope = empty_scope, .guards = no_guards, .owner = null });
    while (pending.pop()) |item| {
        const resolved = try view.resolveVar(item.var_);
        var position = item;
        position.var_ = resolved.var_;
        if ((try visited.getOrPut(gpa, position)).found_existing) continue;
        const start = pending.items.len;
        switch (resolved.desc.content) {
            .flex, .rigid => {
                // A view-only unknown belongs to a declaration's backing, not
                // to this signature.
                const variable = view.sourceVar(resolved.var_) orelse continue;
                const need = Need{ .var_ = variable, .scope = position.scope };
                switch (position.flow) {
                    .to_host => try sources.append(gpa, .{ .var_ = variable, .scope = position.scope, .guards = position.guards }),
                    .to_roc => if (position.owner) |owner| {
                        try prerequisites.append(gpa, .{ .need = need, .owner = owner });
                    } else {
                        try obligations.append(gpa, need);
                    },
                }
            },
            .err, .field_presence => {},
            .alias => |alias| try pending.append(gpa, at(position, view.getAliasBackingVar(alias))),
            .structure => |flat| switch (flat) {
                .fn_pure, .fn_effectful, .fn_unbound => |func| switch (position.flow) {
                    .to_roc => {
                        // A host-made function: its parameters are the host's
                        // inside its own result.
                        const inner = Position{
                            .var_ = func.ret,
                            .flow = .to_roc,
                            .scope = try scopes.with(gpa, position.scope, resolved.var_),
                            .guards = no_guards,
                            .owner = position.owner,
                        };
                        for (view.sliceVars(func.args)) |arg| {
                            var param = inner;
                            param.var_ = arg;
                            param.flow = .to_host;
                            try pending.append(gpa, param);
                        }
                        try pending.append(gpa, inner);
                    },
                    .to_host => {
                        // A callback: the host calls it with arguments it
                        // builds, and receives its result.
                        const callback = Callback{ .function = resolved.var_, .home = position.scope };
                        try callbacks.append(gpa, callback);
                        for (view.sliceVars(func.args)) |arg| {
                            var param = at(position, arg);
                            param.flow = .to_roc;
                            param.owner = callback;
                            try pending.append(gpa, param);
                        }
                        var result = at(position, func.ret);
                        result.guards = try guard_sets.with(gpa, position.guards, resolved.var_);
                        try pending.append(gpa, result);
                    },
                },
                .nominal_type => |nominal| {
                    const args = view.sliceNominalArgs(nominal);
                    if (context.holdsArguments(nominal)) {
                        for (args) |arg| try pending.append(gpa, at(position, arg));
                    } else if (context.declOf(nominal)) |declaration| {
                        try pending.append(gpa, at(position, (try view.openNominalBacking(nominal)).?));
                        const marks = try mentioned.of(gpa, source, declaration, context);
                        for (args, marks) |arg, is_mentioned| {
                            if (!is_mentioned) try pending.append(gpa, at(position, arg));
                        }
                    } else {
                        for (args) |arg| try pending.append(gpa, at(position, arg));
                    }
                },
                .record => |record| {
                    for (view.getRecordFieldsSlice(record.fields).items(.presence)) |presence|
                        try pending.append(gpa, at(position, presence.typeVar()));
                },
                .tuple => |tuple| {
                    for (view.sliceVars(tuple.elems)) |elem| try pending.append(gpa, at(position, elem));
                },
                .tag_union => |tag_union| {
                    for (view.getTagsSlice(tag_union.tags).items(.args)) |tag_args| {
                        for (view.sliceVars(tag_args)) |arg| try pending.append(gpa, at(position, arg));
                    }
                },
                .empty_record, .empty_tag_union => {},
            },
        }
        std.mem.reverse(Position, pending.items[start..]);
    }

    // Which variables are available in which scopes, and which callbacks the
    // host can call there. Both only grow, so the computation repeats until
    // neither changes. Scopes a callback's prerequisites need are added as
    // they are reached.
    const Available = struct { scope: u32, var_: Var };
    const Callable = struct { scope: u32, function: Var };
    var available: std.AutoHashMapUnmanaged(Available, void) = .empty;
    defer available.deinit(gpa);
    var callable: std.AutoHashMapUnmanaged(Callable, void) = .empty;
    defer callable.deinit(gpa);
    var changed = true;
    while (changed) {
        changed = false;
        var scope: u32 = 0;
        while (scope < scopes.sets.items.len) : (scope += 1) {
            for (sources.items) |entry| {
                if (available.contains(.{ .scope = scope, .var_ = entry.var_ })) continue;
                if (!scopes.isSubset(entry.scope, scope)) continue;
                const can_call = for (guard_sets.get(entry.guards)) |guard| {
                    if (!callable.contains(.{ .scope = scope, .function = guard })) break false;
                } else true;
                if (!can_call) continue;
                try available.put(gpa, .{ .scope = scope, .var_ = entry.var_ }, {});
                changed = true;
            }
            for (callbacks.items) |callback| {
                if (callable.contains(.{ .scope = scope, .function = callback.function })) continue;
                if (!scopes.isSubset(callback.home, scope)) continue;
                const can_build = for (prerequisites.items) |prerequisite| {
                    if (prerequisite.owner.function != callback.function or prerequisite.owner.home != callback.home) continue;
                    const built_in = try scopes.unionOf(gpa, scope, prerequisite.need.scope);
                    if (!available.contains(.{ .scope = built_in, .var_ = prerequisite.need.var_ })) break false;
                } else true;
                if (!can_build) continue;
                try callable.put(gpa, .{ .scope = scope, .function = callback.function }, {});
                changed = true;
            }
        }
    }

    for (obligations.items) |obligation| {
        if (!available.contains(.{ .scope = obligation.scope, .var_ = obligation.var_ })) return obligation.var_;
    }
    return null;
}

/// Whether the hosted signature's result mentions a type variable. Every
/// obligation is a variable in the result, and a nominal's backing reaches the
/// signature's variables only through the nominal's arguments, so this reads
/// structure and nominal arguments alone and never opens a backing: a
/// signature whose result mentions no variable owes nothing.
fn resultMentionsVariable(gpa: Allocator, source: *const types.Store, root: Var) Allocator.Error!bool {
    const signature = source.resolveThroughAliases(root);
    const func = switch (signature.desc.content) {
        .structure => |flat| switch (flat) {
            .fn_pure, .fn_effectful, .fn_unbound => |func| func,
            .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => return false,
        },
        .flex, .rigid, .alias, .field_presence, .err => return false,
    };
    var pending: std.ArrayList(Var) = .empty;
    defer pending.deinit(gpa);
    var visited: std.AutoHashMapUnmanaged(Var, void) = .empty;
    defer visited.deinit(gpa);
    try pending.append(gpa, func.ret);
    while (pending.pop()) |var_| {
        const resolved = source.resolveVar(var_);
        if ((try visited.getOrPut(gpa, resolved.var_)).found_existing) continue;
        switch (resolved.desc.content) {
            .flex, .rigid => return true,
            .err, .field_presence => {},
            .alias => |alias| try pending.append(gpa, source.getAliasBackingVar(alias)),
            .structure => |flat| switch (flat) {
                .fn_pure, .fn_effectful, .fn_unbound => |inner| {
                    try pending.appendSlice(gpa, source.sliceVars(inner.args));
                    try pending.append(gpa, inner.ret);
                },
                .nominal_type => |nominal| try pending.appendSlice(gpa, source.sliceNominalArgs(nominal)),
                .record => |record| {
                    for (source.getRecordFieldsSlice(record.fields).items(.presence)) |presence| try pending.append(gpa, presence.typeVar());
                },
                .tuple => |tuple| try pending.appendSlice(gpa, source.sliceVars(tuple.elems)),
                .tag_union => |tag_union| {
                    for (source.getTagsSlice(tag_union.tags).items(.args)) |tag_args| try pending.appendSlice(gpa, source.sliceVars(tag_args));
                },
                .empty_record, .empty_tag_union => {},
            },
        }
    }
    return false;
}

fn at(position: Position, var_: Var) Position {
    var next = position;
    next.var_ = var_;
    return next;
}
