//! The Monotypes a row join can change (design.md "Row Joins"), found from
//! the program's join edges without solving any body.
//!
//! A row changes only where unification relates two types instantiated from
//! different Monotypes. Lambda Solved relates a value's Monotype to a
//! different destination Monotype only at a join edge, which every pass
//! records as it creates or rewrites one (`Mono.RowJoinEdge`). Every other
//! relation it makes relates two occurrences of one Monotype, or two types
//! already related through an edge. Relating the edges' types here the way
//! Lambda Solved unification relates them, but with one class per Monotype,
//! gives every pair of different Monotypes that solving the program relates:
//! sharing a node only adds relations. Debug builds check that every edge
//! form in the program was recorded (`verifyRecordedEdges`), and assert the
//! joined set is complete wherever unification meets a shared row-bearing
//! clone (`Solver.noteMonotypePair`).
const std = @import("std");
const names = @import("check").CheckedNames;

const Common = @import("../common.zig");
const MonoType = @import("../monotype/type.zig");
const Mono = @import("../monotype/ast.zig");
const Lifted = @import("../monotype_lifted/ast.zig");
const PayloadIdentity = @import("payload_identity.zig");

const Allocator = std.mem.Allocator;

/// Every Monotype that a join edge of `program` puts in a class with a
/// structurally different Monotype; the caller keeps the row-bearing ones.
pub fn joinedTypes(allocator: Allocator, program: *Lifted.Program) Allocator.Error!std.DynamicBitSetUnmanaged {
    if (@import("builtin").mode == .debug) {
        try verifyRecordedEdges(allocator, program);
        try verifyEdgeVariants(allocator, program);
    }
    var joins = try Joins.init(allocator, &program.types, &program.names);
    defer joins.deinit();
    for (program.row_join_edges.items) |edge| try joins.relate(edge.value, edge.destination);
    const joined = joins.joined;
    joins.joined = .{};
    return joined;
}

/// Debug check that every join edge the program's expressions, patterns and
/// statements make was recorded by the pass that made it, so a producer that
/// forgets to record fails wherever its output is solved, whether or not the
/// missing edge would have joined a row.
fn verifyRecordedEdges(allocator: Allocator, program: *Lifted.Program) Allocator.Error!void {
    var recorded: std.AutoHashMapUnmanaged(Mono.RowJoinEdge, void) = .empty;
    defer recorded.deinit(allocator);
    for (program.row_join_edges.items) |edge| try recorded.put(allocator, edge, {});
    for (0..program.exprs.len()) |index| {
        const edge = Mono.exprRowJoinEdge(program, program.exprs.get(index)) orelse continue;
        if (!recorded.contains(edge)) Common.invariantFmt("expression {d} makes a join edge no pass recorded", .{index});
    }
    for (0..program.pats.len()) |index| {
        const edge = Mono.patRowJoinEdge(program, program.pats.get(index)) orelse continue;
        if (!recorded.contains(edge)) Common.invariantFmt("pattern {d} makes a join edge no pass recorded", .{index});
    }
    for (0..program.stmts.len()) |index| {
        const edge = Mono.stmtRowJoinEdge(program, program.stmts.get(index)) orelse continue;
        if (!recorded.contains(edge)) Common.invariantFmt("statement {d} makes a join edge no pass recorded", .{index});
    }
}

/// Debug check that no join edge names one label at two payload identities.
/// A value and the destination it flows into agree on every label they share,
/// so an edge that does not would send a value to a reader of another variant.
fn verifyEdgeVariants(allocator: Allocator, program: *Lifted.Program) Allocator.Error!void {
    const types = program.types.view();
    var identities = PayloadIdentity.Identities.init(allocator);
    defer identities.deinit();
    var visited: std.AutoHashMapUnmanaged(Pair, void) = .empty;
    defer visited.deinit(allocator);
    var work: std.ArrayList(Pair) = .empty;
    defer work.deinit(allocator);
    const Push = struct {
        fn spans(list: *std.ArrayList(Pair), gpa: Allocator, view: MonoType.Store.View, left: MonoType.Span, right: MonoType.Span) Allocator.Error!void {
            if (left.len != right.len) return;
            for (view.span(left), view.span(right)) |left_ty, right_ty| try list.append(gpa, .{ .left = left_ty, .right = right_ty });
        }
    };
    for (program.row_join_edges.items) |edge| {
        try work.append(allocator, .{ .left = edge.value, .right = edge.destination });
        while (work.pop()) |pair| {
            if (pair.left == pair.right or (try visited.getOrPut(allocator, pair)).found_existing) continue;
            const left = types.get(pair.left);
            const right = types.get(pair.right);
            if (backingRelation(left, right)) |backing| {
                try work.append(allocator, .{ .left = backing, .right = pair.right });
                continue;
            }
            if (backingRelation(right, left)) |backing| {
                try work.append(allocator, .{ .left = pair.left, .right = backing });
                continue;
            }
            if (std.meta.activeTag(left) != std.meta.activeTag(right)) continue;
            switch (left) {
                .primitive, .zst, .hole, .erased => {},
                .list => |elem| try work.append(allocator, .{ .left = elem, .right = right.list }),
                .box => |elem| try work.append(allocator, .{ .left = elem, .right = right.box }),
                .tuple => |items| try Push.spans(&work, allocator, types, items, right.tuple),
                .func => |func| {
                    try Push.spans(&work, allocator, types, func.args, right.func.args);
                    try work.append(allocator, .{ .left = func.ret, .right = right.func.ret });
                },
                .record => |fields| {
                    const left_fields = types.fieldSpan(fields);
                    const right_fields = types.fieldSpan(right.record);
                    if (left_fields.len != right_fields.len) continue;
                    for (left_fields, right_fields) |left_field, right_field| {
                        try work.append(allocator, .{ .left = left_field.ty, .right = right_field.ty });
                        const left_value = left_field.value_ty.get() orelse continue;
                        const right_value = right_field.value_ty.get() orelse continue;
                        try work.append(allocator, .{ .left = left_value, .right = right_value });
                    }
                },
                .named => |named| {
                    try Push.spans(&work, allocator, types, named.args, right.named.args);
                    const left_backing = named.backing.get() orelse continue;
                    const right_backing = right.named.backing.get() orelse continue;
                    try work.append(allocator, .{ .left = left_backing.ty, .right = right_backing.ty });
                },
                .tag_union => |tags| for (types.tagSpan(tags)) |left_tag| {
                    for (types.tagSpan(right.tag_union)) |right_tag| {
                        if (left_tag.name != right_tag.name) continue;
                        if (!try identities.samePayloads(types, &program.names, left_tag.payloads, right_tag.payloads)) {
                            Common.invariantFmt("a join edge names the tag {s} at two payload types", .{program.names.tagLabelText(left_tag.name)});
                        }
                        try Push.spans(&work, allocator, types, left_tag.payloads, right_tag.payloads);
                    }
                },
            }
        }
    }
}

/// The backing through which unification relates `named` to `other`
/// (`Solver.unifyRoots`): a named type meeting anything but a named type
/// relates its backing instead, and a transparent alias always does. Null
/// when the two relate directly.
pub fn backingRelation(named: MonoType.Content, other: MonoType.Content) ?MonoType.TypeId {
    if (named != .named) return null;
    if (named.named.kind != .alias and other == .named) return null;
    const backing = named.named.backing.get() orelse return null;
    return backing.ty;
}

/// One union-find class over Monotypes.
const Class = struct {
    /// The equality digest every member shares; null once the class holds
    /// two structurally different Monotypes, when every member is joined.
    digest: ?names.TypeDigest,
    /// The member whose structure stands for the class's: a later member is
    /// related to it child by child.
    rep: u32,
    /// For a tag-union class, its labels and the payloads that stand for
    /// each, in `Joins.rows`.
    row: ?u32 = null,
};

const Pair = struct {
    left: MonoType.TypeId,
    right: MonoType.TypeId,
};

const RowTag = struct {
    name: names.TagNameId,
    payloads: MonoType.Span,
};

const Joins = struct {
    allocator: Allocator,
    types: *MonoType.Store,
    name_store: *const names.NameStore,
    /// Union-find parent of each Monotype; a root is its own parent.
    parents: []u32,
    /// Next member in each class's circular member list.
    next: []u32,
    /// The class of each root that has joined any other Monotype.
    classes: std.AutoHashMapUnmanaged(u32, Class) = .empty,
    rows: std.ArrayList(std.ArrayList(RowTag)) = .empty,
    joined: std.DynamicBitSetUnmanaged,
    work: std.ArrayList(Pair) = .empty,
    payload_identities: PayloadIdentity.Identities,

    fn init(allocator: Allocator, types: *MonoType.Store, name_store: *const names.NameStore) Allocator.Error!Joins {
        const count = types.view().types.len;
        const parents = try allocator.alloc(u32, count);
        errdefer allocator.free(parents);
        const next = try allocator.alloc(u32, count);
        errdefer allocator.free(next);
        for (parents, next, 0..) |*parent, *following, index| {
            parent.* = @intCast(index);
            following.* = @intCast(index);
        }
        return .{
            .allocator = allocator,
            .types = types,
            .name_store = name_store,
            .parents = parents,
            .next = next,
            .payload_identities = .init(allocator),
            .joined = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count),
        };
    }

    fn deinit(self: *Joins) void {
        self.allocator.free(self.parents);
        self.allocator.free(self.next);
        self.classes.deinit(self.allocator);
        for (self.rows.items) |*row| row.deinit(self.allocator);
        self.rows.deinit(self.allocator);
        self.joined.deinit(self.allocator);
        self.work.deinit(self.allocator);
        self.payload_identities.deinit();
    }

    fn find(self: *Joins, ty: u32) u32 {
        var root = ty;
        while (self.parents[root] != root) root = self.parents[root];
        var cursor = ty;
        while (self.parents[cursor] != root) {
            const parent = self.parents[cursor];
            self.parents[cursor] = root;
            cursor = parent;
        }
        return root;
    }

    fn content(self: *Joins, ty: u32) MonoType.Content {
        return self.types.get(@fromBackingInt(ty));
    }

    fn digest(self: *Joins, ty: u32) names.TypeDigest {
        return self.types.equalityDigest(self.name_store, @fromBackingInt(ty));
    }

    fn classOf(self: *Joins, root: u32) Class {
        return self.classes.get(root) orelse .{ .digest = self.digest(root), .rep = root };
    }

    fn relate(self: *Joins, value: MonoType.TypeId, destination: MonoType.TypeId) Allocator.Error!void {
        try self.push(value, destination);
        while (self.work.pop()) |pair| try self.step(@backingInt(pair.left), @backingInt(pair.right));
    }

    fn push(self: *Joins, left: MonoType.TypeId, right: MonoType.TypeId) Allocator.Error!void {
        try self.work.append(self.allocator, .{ .left = left, .right = right });
    }

    fn pushSpans(self: *Joins, left: MonoType.Span, right: MonoType.Span) Allocator.Error!void {
        if (left.len != right.len) return;
        const view = self.types.view();
        for (view.span(left), view.span(right)) |left_item, right_item| try self.push(left_item, right_item);
    }

    /// Relate two Monotypes as `Solver.processUnifyPair` relates two
    /// instances of them.
    fn step(self: *Joins, left: u32, right: u32) Allocator.Error!void {
        if (left == right) return;
        const left_content = self.content(left);
        const right_content = self.content(right);
        // A named type meeting anything but a named type relates through its
        // backing, and a transparent alias always does. A named type's rows
        // are its backing's, so only the backing's relation can join a row.
        if (backingRelation(left_content, right_content)) |backing| return self.push(backing, @fromBackingInt(right));
        if (backingRelation(right_content, left_content)) |backing| return self.push(@fromBackingInt(left), backing);
        const left_root = self.find(left);
        const right_root = self.find(right);
        if (left_root == right_root) return;
        try self.merge(left_root, right_root);
    }

    fn markMembers(self: *Joins, root: u32) void {
        var member = root;
        while (true) {
            self.joined.set(member);
            member = self.next[member];
            if (member == root) break;
        }
    }

    fn merge(self: *Joins, left_root: u32, right_root: u32) Allocator.Error!void {
        const left_class = self.classOf(left_root);
        const right_class = self.classOf(right_root);
        const digest_ = mixed: {
            const left_digest = left_class.digest orelse break :mixed null;
            const right_digest = right_class.digest orelse break :mixed null;
            break :mixed if (std.mem.eql(u8, &left_digest.bytes, &right_digest.bytes)) left_digest else null;
        };
        if (digest_ == null) {
            if (left_class.digest != null) self.markMembers(left_root);
            if (right_class.digest != null) self.markMembers(right_root);
        }
        // Splice the two circular member lists into one.
        const left_next = self.next[left_root];
        self.next[left_root] = self.next[right_root];
        self.next[right_root] = left_next;
        self.parents[right_root] = left_root;
        _ = self.classes.remove(right_root);

        var merged: Class = .{ .digest = digest_, .rep = left_class.rep, .row = left_class.row };
        try self.relateStructure(&merged, left_class, right_class);
        try self.classes.put(self.allocator, left_root, merged);
        if (right_class.row) |row| self.rows.items[row].clearAndFree(self.allocator);
    }

    /// Relate the children of two classes' structures, as unification of
    /// one instance of each relates them.
    fn relateStructure(self: *Joins, merged: *Class, left: Class, right: Class) Allocator.Error!void {
        const left_content = self.content(left.rep);
        const right_content = self.content(right.rep);
        if (std.meta.activeTag(left_content) != std.meta.activeTag(right_content)) return;
        const view = self.types.view();
        switch (left_content) {
            .primitive, .zst, .hole, .erased => {},
            .list => |elem| try self.push(elem, right_content.list),
            .box => |elem| try self.push(elem, right_content.box),
            .tuple => |items| try self.pushSpans(items, right_content.tuple),
            .func => |func| {
                try self.push(func.ret, right_content.func.ret);
                try self.pushSpans(func.args, right_content.func.args);
            },
            .record => |fields| {
                const left_fields = view.fieldSpan(fields);
                const right_fields = view.fieldSpan(right_content.record);
                if (left_fields.len != right_fields.len) return;
                for (left_fields, right_fields) |left_field, right_field| {
                    try self.push(left_field.ty, right_field.ty);
                    const left_value = left_field.value_ty.get() orelse continue;
                    const right_value = right_field.value_ty.get() orelse continue;
                    try self.push(left_value, right_value);
                }
            },
            .named => |named| {
                const right_named = right_content.named;
                if (named.backing.get()) |backing| {
                    if (right_named.backing.get()) |right_backing| try self.push(backing.ty, right_backing.ty);
                } else {
                    try self.pushSpans(named.args, right_named.args);
                }
            },
            .tag_union => {
                const row = merged.row orelse try self.newRow(left.rep);
                merged.row = row;
                if (right.row) |right_row| {
                    // Index into `rows` on every access: `newRow` may move it.
                    var index: usize = 0;
                    while (index < self.rows.items[right_row].items.len) : (index += 1) {
                        try self.mergeTag(row, self.rows.items[right_row].items[index]);
                    }
                } else {
                    for (view.tagSpan(right_content.tag_union)) |tag| {
                        try self.mergeTag(row, .{ .name = tag.name, .payloads = tag.payloads });
                    }
                }
            },
        }
    }

    fn newRow(self: *Joins, rep: u32) Allocator.Error!u32 {
        var tags = std.ArrayList(RowTag).empty;
        errdefer tags.deinit(self.allocator);
        const view = self.types.view();
        for (view.tagSpan(self.content(rep).tag_union)) |tag| {
            try tags.append(self.allocator, .{ .name = tag.name, .payloads = tag.payloads });
        }
        const index: u32 = @intCast(self.rows.items.len);
        try self.rows.append(self.allocator, tags);
        return index;
    }

    /// A variant both rows hold relates its payloads; any other tag joins the
    /// row as it is. Variants pair as `Solver.mergeTags` pairs them.
    fn mergeTag(self: *Joins, row: u32, tag: RowTag) Allocator.Error!void {
        for (self.rows.items[row].items) |existing| {
            if (existing.name != tag.name) continue;
            if (!try self.payload_identities.samePayloads(self.types.view(), self.name_store, existing.payloads, tag.payloads)) continue;
            return self.pushSpans(existing.payloads, tag.payloads);
        }
        try self.rows.items[row].append(self.allocator, tag);
    }
};
