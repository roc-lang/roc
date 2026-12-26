//! Structural comparison of the types two checks of one module inferred.
//!
//! The two type stores number their variables differently, so types compare by
//! structure: two rows are equal when they hold the same members in any order
//! and split, and two undetermined variables are equal when each stands for
//! the other everywhere in the module.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const types = @import("types");

const Allocator = std.mem.Allocator;
const Ident = base.Ident;
const ModuleEnv = can.ModuleEnv;
const StaticDispatchConstraint = types.StaticDispatchConstraint;
const Var = types.Var;

const Self = @This();

const Pair = struct { left: Var, right: Var };

gpa: Allocator,
scratch: std.heap.ArenaAllocator,
left: *const ModuleEnv,
right: *const ModuleEnv,
/// What an alias is compared as.
aliases: Aliases,
/// Pairs of classes already compared, or being compared further up: a
/// recursive type is equal when every other path through it is.
related: std.AutoHashMapUnmanaged(Pair, void) = .empty,
/// The variable of the other store each undetermined variable stands for.
left_variables: std.AutoHashMapUnmanaged(Var, Var) = .empty,
right_variables: std.AutoHashMapUnmanaged(Var, Var) = .empty,
/// What was added to the maps above, in order, so that a rejected candidate
/// can be taken back out of them.
trail: std.ArrayList(union(enum) { related: Pair, variables: Pair }) = .empty,
/// The innermost pair the last comparison that found a difference stopped at.
difference: ?Pair = null,

pub const Aliases = enum {
    /// A name of its own, which the other type must have too.
    named,
    /// The type it names.
    transparent,
};

pub fn init(gpa: Allocator, left: *const ModuleEnv, right: *const ModuleEnv, aliases: Aliases) Self {
    return .{ .gpa = gpa, .scratch = .init(gpa), .left = left, .right = right, .aliases = aliases };
}

pub fn deinit(self: *Self) void {
    self.related.deinit(self.gpa);
    self.left_variables.deinit(self.gpa);
    self.right_variables.deinit(self.gpa);
    self.trail.deinit(self.gpa);
    self.scratch.deinit();
}

fn undoTo(self: *Self, mark: usize) void {
    while (self.trail.items.len > mark) switch (self.trail.pop().?) {
        .related => |pair| _ = self.related.remove(pair),
        .variables => |pair| {
            _ = self.left_variables.remove(pair.left);
            _ = self.right_variables.remove(pair.right);
        },
    };
}

/// Whether `left` and `right` are one type. Types found different leave no
/// trace, so the next comparison is unaffected.
pub fn sameType(self: *Self, left: Var, right: Var) Allocator.Error!bool {
    const mark = self.trail.items.len;
    self.difference = null;
    if (try self.same(left, right)) return true;
    self.undoTo(mark);
    return false;
}

fn sameText(self: *const Self, left: Ident.Idx, right: Ident.Idx) bool {
    return std.mem.eql(u8, self.left.getIdentStoreConst().getText(left), self.right.getIdentStoreConst().getText(right));
}

fn sameModule(self: *const Self, left: base.ModuleIdentity.Idx, right: base.ModuleIdentity.Idx) bool {
    return std.mem.eql(u8, self.left.moduleIdentityHash(left), self.right.moduleIdentityHash(right));
}

fn same(self: *Self, left: Var, right: Var) Allocator.Error!bool {
    if (try self.sameStructure(left, right)) return true;
    if (self.difference == null) self.difference = .{ .left = left, .right = right };
    return false;
}

fn sameStructure(self: *Self, left_var: Var, right_var: Var) Allocator.Error!bool {
    const left = switch (self.aliases) {
        .named => self.left.types.resolveVar(left_var),
        .transparent => self.left.types.resolveThroughAliases(left_var),
    };
    const right = switch (self.aliases) {
        .named => self.right.types.resolveVar(right_var),
        .transparent => self.right.types.resolveThroughAliases(right_var),
    };
    const pair: Pair = .{ .left = left.var_, .right = right.var_ };
    const related = try self.related.getOrPut(self.gpa, pair);
    if (related.found_existing) return true;
    try self.trail.append(self.gpa, .{ .related = pair });

    switch (left.desc.content) {
        .err => return right.desc.content == .err,
        .flex => |left_flex| {
            if (right.desc.content != .flex) return false;
            const right_flex = right.desc.content.flex;
            if ((left_flex.name == null) != (right_flex.name == null)) return false;
            if (left_flex.name) |name| if (!self.sameText(name, right_flex.name.?)) return false;
            if (left_flex.literal != right_flex.literal) return false;
            if (!try self.sameVariables(pair)) return false;
            return self.sameConstraints(left_flex.constraints, right_flex.constraints);
        },
        .rigid => |left_rigid| {
            if (right.desc.content != .rigid) return false;
            const right_rigid = right.desc.content.rigid;
            if (!self.sameText(left_rigid.name, right_rigid.name)) return false;
            if (!try self.sameVariables(pair)) return false;
            return self.sameConstraints(left_rigid.constraints, right_rigid.constraints);
        },
        .field_presence => |left_presence| {
            if (right.desc.content != .field_presence) return false;
            const right_presence = right.desc.content.field_presence;
            return switch (left_presence) {
                .required => right_presence == .required,
                .optional => right_presence == .optional,
                .defaulted => |default| right_presence == .defaulted and
                    default.expr_node == right_presence.defaulted.expr_node and
                    self.sameModule(default.origin_module, right_presence.defaulted.origin_module),
            };
        },
        .alias => |left_alias| {
            if (right.desc.content != .alias) return false;
            const right_alias = right.desc.content.alias;
            if (!self.sameText(left_alias.ident.ident_idx, right_alias.ident.ident_idx)) return false;
            if (!self.sameModule(left_alias.origin_module, right_alias.origin_module)) return false;
            if (!try self.sameAll(self.left.types.sliceAliasAllArgs(left_alias), self.right.types.sliceAliasAllArgs(right_alias))) return false;
            return self.same(self.left.types.getAliasBackingVar(left_alias), self.right.types.getAliasBackingVar(right_alias));
        },
        .structure => |left_flat| {
            if (right.desc.content != .structure) return false;
            const right_flat = right.desc.content.structure;
            switch (left_flat) {
                .record, .empty_record => return (right_flat == .record or right_flat == .empty_record) and
                    try self.sameRecords(left.var_, right.var_),
                .tag_union, .empty_tag_union => return (right_flat == .tag_union or right_flat == .empty_tag_union) and
                    try self.sameTagUnions(left.var_, right.var_),
                .tuple => |tuple| return right_flat == .tuple and
                    try self.sameAll(self.left.types.sliceVars(tuple.elems), self.right.types.sliceVars(right_flat.tuple.elems)),
                .nominal_type => |nominal| {
                    if (right_flat != .nominal_type) return false;
                    const other = right_flat.nominal_type;
                    return nominal.source == other.source and
                        self.sameText(nominal.ident.ident_idx, other.ident.ident_idx) and
                        self.sameModule(nominal.origin_module, other.origin_module) and
                        try self.sameAll(self.left.types.sliceNominalArgs(nominal), self.right.types.sliceNominalArgs(other));
                },
                .fn_pure => |func| return right_flat == .fn_pure and try self.sameFuncs(func, right_flat.fn_pure),
                .fn_effectful => |func| return right_flat == .fn_effectful and try self.sameFuncs(func, right_flat.fn_effectful),
                .fn_unbound => |func| return right_flat == .fn_unbound and try self.sameFuncs(func, right_flat.fn_unbound),
            }
        },
    }
}

fn sameFuncs(self: *Self, left: types.Func, right: types.Func) Allocator.Error!bool {
    return try self.sameAll(self.left.types.sliceVars(left.args), self.right.types.sliceVars(right.args)) and
        try self.same(left.ret, right.ret);
}

fn sameAll(self: *Self, left: []const Var, right: []const Var) Allocator.Error!bool {
    if (left.len != right.len) return false;
    for (left, right) |left_var, right_var| if (!try self.same(left_var, right_var)) return false;
    return true;
}

/// Relate two undetermined variables, unless either already stands for
/// another one.
fn sameVariables(self: *Self, pair: Pair) Allocator.Error!bool {
    if (self.left_variables.contains(pair.left) or self.right_variables.contains(pair.right)) return false;
    try self.left_variables.put(self.gpa, pair.left, pair.right);
    try self.right_variables.put(self.gpa, pair.right, pair.left);
    try self.trail.append(self.gpa, .{ .variables = pair });
    return true;
}

/// Requirements are a set. Each relates to one of the other side's with the
/// same method, origin and callable type.
fn sameConstraints(self: *Self, left_range: StaticDispatchConstraint.SafeList.Range, right_range: StaticDispatchConstraint.SafeList.Range) Allocator.Error!bool {
    const left = self.left.types.sliceStaticDispatchConstraints(left_range);
    const right = self.right.types.sliceStaticDispatchConstraints(right_range);
    if (left.len != right.len) return false;
    const taken = try self.scratch.allocator().alloc(bool, right.len);
    @memset(taken, false);
    for (left) |constraint| {
        for (right, taken) |candidate, *is_taken| {
            if (is_taken.*) continue;
            if (!self.sameText(constraint.fn_name, candidate.fn_name)) continue;
            if (!std.meta.eql(constraint.origin, candidate.origin) or constraint.receiver != candidate.receiver) continue;
            if (!try self.sameType(constraint.fn_var, candidate.fn_var)) continue;
            is_taken.* = true;
            break;
        } else return false;
    }
    return true;
}

const Field = struct { name: []const u8, presence: ?Var, value: Var };

fn fieldBefore(_: void, a: Field, b: Field) bool {
    return std.mem.lessThan(u8, a.name, b.name);
}

const RecordRow = struct { fields: std.ArrayList(Field) = .empty, tail: ?Var = null };

/// The fields of a record, sorted, and the variable its row ends in unless it
/// is closed.
fn recordRow(self: *Self, env: *const ModuleEnv, record_var: Var) Allocator.Error!RecordRow {
    const arena = self.scratch.allocator();
    var row: RecordRow = .{};
    var seen: std.AutoHashMapUnmanaged(Var, void) = .empty;
    var current = record_var;
    while (true) {
        const resolved = env.types.resolveVar(current);
        if ((try seen.getOrPut(arena, resolved.var_)).found_existing) {
            row.tail = resolved.var_;
            break;
        }
        switch (resolved.desc.content) {
            .structure => |flat| switch (flat) {
                .record => |record| {
                    const fields = env.types.getRecordFieldsSlice(record.fields);
                    for (fields.items(.name), fields.items(.presence)) |name, presence| {
                        try row.fields.append(arena, .{
                            .name = env.getIdentStoreConst().getText(name),
                            .presence = presence.presenceVar(),
                            .value = presence.typeVar(),
                        });
                    }
                    current = record.ext;
                    continue;
                },
                .empty_record => break,
                .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union, .empty_tag_union => {},
            },
            .alias => |alias| {
                current = env.types.getAliasBackingVar(alias);
                continue;
            },
            .flex, .rigid, .field_presence, .err => {},
        }
        row.tail = resolved.var_;
        break;
    }
    std.mem.sort(Field, row.fields.items, {}, fieldBefore);
    return row;
}

/// A field with no kind variable is required, as is one whose kind variable
/// was determined to be.
fn samePresence(self: *Self, left: ?Var, right: ?Var) Allocator.Error!bool {
    const left_var = left orelse return right == null or isRequired(self.right, right.?);
    const right_var = right orelse return isRequired(self.left, left_var);
    return self.same(left_var, right_var);
}

fn isRequired(env: *const ModuleEnv, presence: Var) bool {
    const content = env.types.resolveVar(presence).desc.content;
    return content == .field_presence and content.field_presence == .required;
}

fn sameRecords(self: *Self, left_var: Var, right_var: Var) Allocator.Error!bool {
    const left = try self.recordRow(self.left, left_var);
    const right = try self.recordRow(self.right, right_var);
    if (left.fields.items.len != right.fields.items.len) return false;
    for (left.fields.items, right.fields.items) |field, other| {
        if (!std.mem.eql(u8, field.name, other.name)) return false;
        if (!try self.samePresence(field.presence, other.presence)) return false;
        if (!try self.same(field.value, other.value)) return false;
    }
    return self.sameTails(left.tail, right.tail);
}

fn sameTails(self: *Self, left: ?Var, right: ?Var) Allocator.Error!bool {
    const left_tail = left orelse return right == null;
    return self.same(left_tail, right orelse return false);
}

const Tag = struct { name: []const u8, args: []const Var };

fn tagBefore(_: void, a: Tag, b: Tag) bool {
    return std.mem.lessThan(u8, a.name, b.name);
}

const TagRow = struct { tags: std.ArrayList(Tag) = .empty, tail: ?Var = null };

/// The tags of a tag union, sorted, and the variable its row ends in unless
/// it is closed.
fn tagRow(self: *Self, env: *const ModuleEnv, union_var: Var) Allocator.Error!TagRow {
    const arena = self.scratch.allocator();
    var row: TagRow = .{};
    var seen: std.AutoHashMapUnmanaged(Var, void) = .empty;
    var current = union_var;
    while (true) {
        const resolved = env.types.resolveVar(current);
        if ((try seen.getOrPut(arena, resolved.var_)).found_existing) {
            row.tail = resolved.var_;
            break;
        }
        switch (resolved.desc.content) {
            .structure => |flat| switch (flat) {
                .tag_union => |tag_union| {
                    const tags = env.types.getTagsSlice(tag_union.tags);
                    for (tags.items(.name), tags.items(.args)) |name, args| {
                        try row.tags.append(arena, .{ .name = env.getIdentStoreConst().getText(name), .args = env.types.sliceVars(args) });
                    }
                    current = tag_union.ext;
                    continue;
                },
                .empty_tag_union => break,
                .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .record, .empty_record => {},
            },
            .alias => |alias| {
                current = env.types.getAliasBackingVar(alias);
                continue;
            },
            .flex, .rigid, .field_presence, .err => {},
        }
        row.tail = resolved.var_;
        break;
    }
    std.mem.sort(Tag, row.tags.items, {}, tagBefore);
    return row;
}

fn sameTagUnions(self: *Self, left_var: Var, right_var: Var) Allocator.Error!bool {
    const left = try self.tagRow(self.left, left_var);
    const right = try self.tagRow(self.right, right_var);
    if (left.tags.items.len != right.tags.items.len) return false;
    for (left.tags.items, right.tags.items) |tag, other| {
        if (!std.mem.eql(u8, tag.name, other.name)) return false;
        if (!try self.sameAll(tag.args, other.args)) return false;
    }
    return self.sameTails(left.tail, right.tail);
}
