//! Where a hosted declaration's type variables get their values from.
//!
//! The host implements one function for every instantiation of a hosted
//! declaration's type variables, and never learns which type a caller chose.
//! Every value the host hands to Roc must therefore come from a value Roc
//! handed to the host. Each occurrence of a type variable in the signature has
//! a direction: a value at that position flows either from Roc to the host or
//! from the host to Roc. The signature's arguments flow to the host and its
//! result flows to Roc, and every function type reverses the direction of its
//! arguments, so a callback's argument flows to Roc (the host supplies it when
//! it calls the callback) and a callback's result flows to the host. A type
//! variable with an occurrence flowing to Roc needs an occurrence flowing to
//! the host.
//!
//! A nominal type's backing says where its arguments' values live, so the walk
//! opens the backing (through a scoped type view, which substitutes the
//! arguments without touching the solver) rather than guessing. An argument
//! the backing never mentions is a type parameter with no value behind it, such
//! as a typed handle's `a` in `Capability(a)`: the type it names is fixed by
//! the handle value itself, so that argument flows in the handle's direction.
//! A builtin with no Roc-visible backing, such as `Box` or `List`, holds its
//! arguments' values directly, which is the same rule.

const std = @import("std");
const types = @import("types");
const TypeView = @import("type_view.zig");

/// The direction a value at a position flows across the host boundary.
const Flow = enum(u1) {
    /// Roc gives the host this value.
    to_host,
    /// The host gives Roc this value.
    to_roc,

    fn reversed(self: Flow) Flow {
        return switch (self) {
            .to_host => .to_roc,
            .to_roc => .to_host,
        };
    }
};

const Key = struct { var_: types.Var, flow: Flow };
const Occurrences = packed struct { to_host: bool = false, to_roc: bool = false };

/// The first type variable of the hosted signature `root`, in walk order, that
/// flows to Roc without ever flowing to the host, or null if every one has a
/// source. `root` is the hosted declaration's own function type, which the
/// host gives to Roc. `context.hasBacking(nominal)` says whether a nominal
/// type has a valid declaration whose backing the view can open.
pub fn findUnsourcedVariable(
    allocator: std.mem.Allocator,
    source: *const types.Store,
    root: types.Var,
    context: anytype,
) std.mem.Allocator.Error!?types.Var {
    var view = TypeView.init(allocator, source);
    defer view.deinit();
    var pending: std.ArrayList(Key) = .empty;
    defer pending.deinit(allocator);
    var visited: std.AutoHashMapUnmanaged(Key, void) = .empty;
    defer visited.deinit(allocator);
    var variables: std.AutoArrayHashMapUnmanaged(types.Var, Occurrences) = .empty;
    defer variables.deinit(allocator);

    try pending.append(allocator, .{ .var_ = root, .flow = .to_roc });
    while (pending.pop()) |item| {
        const resolved = try view.resolveVar(item.var_);
        const key = Key{ .var_ = resolved.var_, .flow = item.flow };
        if ((try visited.getOrPut(allocator, key)).found_existing) continue;
        switch (resolved.desc.content) {
            .flex, .rigid => {
                // A view-only unknown belongs to a declaration's backing, not
                // to this signature.
                const variable = view.sourceVar(resolved.var_) orelse continue;
                const entry = try variables.getOrPutValue(allocator, variable, .{});
                switch (item.flow) {
                    .to_host => entry.value_ptr.to_host = true,
                    .to_roc => entry.value_ptr.to_roc = true,
                }
            },
            .err, .field_presence => {},
            .alias => |alias| try pending.append(allocator, .{ .var_ = view.getAliasBackingVar(alias), .flow = item.flow }),
            .structure => |flat| switch (flat) {
                .fn_pure, .fn_effectful, .fn_unbound => |func| {
                    for (view.sliceVars(func.args)) |arg| try pending.append(allocator, .{ .var_ = arg, .flow = item.flow.reversed() });
                    try pending.append(allocator, .{ .var_ = func.ret, .flow = item.flow });
                },
                .nominal_type => |nominal| {
                    const args = view.sliceNominalArgs(nominal);
                    const mentioned: ?[]const bool = if (context.hasBacking(nominal)) mentioned: {
                        const backing = (try view.openNominalBacking(nominal)).?;
                        try pending.append(allocator, .{ .var_ = backing, .flow = item.flow });
                        break :mentioned (try view.backingMentionedFormals(nominal)).?;
                    } else null;
                    for (args, 0..) |arg, index| {
                        if (mentioned) |formals| {
                            if (formals[index]) continue;
                        }
                        try pending.append(allocator, .{ .var_ = arg, .flow = item.flow });
                    }
                },
                .record => |record| {
                    for (view.getRecordFieldsSlice(record.fields).items(.presence)) |presence|
                        try pending.append(allocator, .{ .var_ = presence.typeVar(), .flow = item.flow });
                    try pending.append(allocator, .{ .var_ = record.ext, .flow = item.flow });
                },
                .tuple => |tuple| {
                    for (view.sliceVars(tuple.elems)) |elem| try pending.append(allocator, .{ .var_ = elem, .flow = item.flow });
                },
                .tag_union => |tag_union| {
                    for (view.getTagsSlice(tag_union.tags).items(.args)) |tag_args| {
                        for (view.sliceVars(tag_args)) |arg| try pending.append(allocator, .{ .var_ = arg, .flow = item.flow });
                    }
                    try pending.append(allocator, .{ .var_ = tag_union.ext, .flow = item.flow });
                },
                .empty_record, .empty_tag_union => {},
            },
        }
    }
    for (variables.keys(), variables.values()) |variable, occurrences| {
        if (occurrences.to_roc and !occurrences.to_host) return variable;
    }
    return null;
}
