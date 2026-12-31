//! Which variant of a repeated label a tag is (design.md "Row Joins", "One
//! label, two payload types").
//!
//! A row join changes two things in a tag's payload types: which tags their
//! tag unions list, and which functions their function values may hold. The
//! identity of a payload list is everything else about its Monotypes, so it is
//! the same before and after every join, and it is an equivalence: any two
//! payload lists with one identity can be unified, and no others can. Two tags
//! of one label are one variant exactly when their payloads have one identity.
//!
//! Every tag of a Lambda Solved row carries the Monotype payloads it was
//! lowered from (`Type.Tag.static_payloads`), and every constructor, pattern
//! and stored value has a Monotype of its own, so each of them names its
//! variant by identity and nothing compares solved types to find one.
const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const names = @import("check").CheckedNames;

const Common = @import("../common.zig");
const MonoType = @import("../monotype/type.zig");

const Allocator = std.mem.Allocator;

/// The identity of one payload type, or of one tag's payload list.
pub const Identity = names.TypeDigest;

/// The payload types the static Monotype `mono_ty` gives the tag `name`,
/// through named backings.
pub fn staticTagPayloads(types: MonoType.Store.View, mono_ty: MonoType.TypeId, name: names.TagNameId) MonoType.Span {
    var current = mono_ty;
    while (true) {
        switch (types.get(current)) {
            .tag_union => |tags| {
                for (types.tagSpan(tags)) |tag| {
                    if (tag.name == name) return tag.payloads;
                }
                Common.invariant("tag was absent from its static Monotype row");
            },
            .named => |named| current = (named.backing.get() orelse Common.invariant("tag operation's static type named no backing row")).ty,
            .primitive, .record, .tuple, .list, .box, .func, .erased, .zst, .hole => Common.invariant("tag operation's static type was not a tag union"),
        }
    }
}

/// `ty` without the transparent aliases around it: an alias is its backing.
fn withoutAliases(types: MonoType.Store.View, ty: MonoType.TypeId) MonoType.TypeId {
    var current = ty;
    while (true) {
        const content = types.get(current);
        if (content != .named or content.named.kind != .alias) return current;
        current = (content.named.backing.get() orelse Common.invariant("a transparent alias had no backing type")).ty;
    }
}

/// Payload identities of one Monotype store, each computed once.
pub const Identities = struct {
    /// Null while a type waits on its children's identities. No key is a
    /// transparent alias.
    known: collections.DenseMap(MonoType.TypeId, ?Identity),
    /// Types whose identities are being computed, each below the types it
    /// waits on, so type nesting never becomes native call depth.
    pending: std.ArrayList(MonoType.TypeId) = .empty,

    pub fn init(allocator: Allocator) Identities {
        return .{ .known = .init(allocator) };
    }

    pub fn deinit(self: *Identities) void {
        self.pending.deinit(self.known.allocator);
        self.known.deinit();
        self.* = undefined;
    }

    /// Whether two tags of one label with these payloads are one variant.
    pub fn samePayloads(
        self: *Identities,
        types: MonoType.Store.View,
        name_store: *const names.NameStore,
        left: MonoType.Span,
        right: MonoType.Span,
    ) Allocator.Error!bool {
        if (left.len != right.len) return false;
        for (types.span(left), types.span(right)) |left_ty, right_ty| {
            if (left_ty == right_ty) continue;
            const left_identity = try self.ofType(types, name_store, left_ty);
            const right_identity = try self.ofType(types, name_store, right_ty);
            if (!std.mem.eql(u8, &left_identity.bytes, &right_identity.bytes)) return false;
        }
        return true;
    }

    /// The identity of a tag's payload list.
    pub fn ofPayloads(
        self: *Identities,
        types: MonoType.Store.View,
        name_store: *const names.NameStore,
        payloads: MonoType.Span,
    ) Allocator.Error!Identity {
        var hasher = base.TypeDigestHasher.init();
        writeU32(&hasher, payloads.len);
        for (types.span(payloads)) |payload| {
            const identity = try self.ofType(types, name_store, payload);
            hasher.update(&identity.bytes);
        }
        return .{ .bytes = hasher.finalResult() };
    }

    fn ofType(
        self: *Identities,
        types: MonoType.Store.View,
        name_store: *const names.NameStore,
        start: MonoType.TypeId,
    ) Allocator.Error!Identity {
        const ty = withoutAliases(types, start);
        if (self.known.get(ty)) |identity| return identity.?;
        // An allocation failure part way leaves no type waiting.
        errdefer self.known.clearRetainingCapacity();
        self.pending.clearRetainingCapacity();
        try self.pending.append(self.known.allocator, ty);
        while (self.pending.items.len != 0) {
            const top = self.pending.items[self.pending.items.len - 1];
            const entry = try self.known.getOrPut(top);
            if (!entry.found_existing) {
                entry.value_ptr.* = null;
            } else if (entry.value_ptr.* != null) {
                _ = self.pending.pop();
                continue;
            }
            const waiting = self.pending.items.len;
            var walk: Walk = .{ .identities = self, .hasher = base.TypeDigestHasher.init() };
            try walk.node(types, name_store, types.get(top));
            if (self.pending.items.len != waiting) continue;
            _ = self.pending.pop();
            self.known.getPtr(top).?.* = .{ .bytes = walk.hasher.finalResult() };
        }
        return self.known.get(ty).?.?;
    }

    /// One node's encoding: its own content, then its children's identities.
    /// A child with no identity yet is put on `pending` instead, and the node
    /// is encoded again once every child has one.
    const Walk = struct {
        identities: *Identities,
        hasher: base.TypeDigestHasher,

        fn child(self: *Walk, types: MonoType.Store.View, start: MonoType.TypeId) Allocator.Error!void {
            const ty = withoutAliases(types, start);
            if (self.identities.known.get(ty)) |identity| {
                // A type reaches itself only through a named type's backing
                // or a tag union's payloads, and an identity reads neither.
                const settled = identity orelse Common.invariant("a payload type's identity reached itself");
                self.hasher.update(&settled.bytes);
            } else {
                try self.identities.pending.append(self.identities.known.allocator, ty);
            }
        }

        fn children(self: *Walk, types: MonoType.Store.View, span: MonoType.Span) Allocator.Error!void {
            writeU32(&self.hasher, span.len);
            for (types.span(span)) |ty| try self.child(types, ty);
        }

        fn node(self: *Walk, types: MonoType.Store.View, name_store: *const names.NameStore, content: MonoType.Content) Allocator.Error!void {
            writeBytes(&self.hasher, @tagName(content));
            switch (content) {
                .primitive => |primitive| writeBytes(&self.hasher, @tagName(primitive)),
                .zst, .hole => {},
                // A join can give any tag union any tags.
                .tag_union => {},
                .erased => |source| self.hasher.update(&source.bytes),
                .list, .box => |elem| try self.child(types, elem),
                .tuple => |items| try self.children(types, items),
                .func => |func| {
                    try self.children(types, func.args);
                    try self.child(types, func.ret);
                },
                .record => |fields| {
                    writeU32(&self.hasher, fields.len);
                    for (types.fieldSpan(fields)) |field| {
                        writeBytes(&self.hasher, name_store.recordFieldLabelText(field.name));
                        try self.child(types, field.ty);
                        const value_ty = field.value_ty.get();
                        writeU32(&self.hasher, @intFromBool(value_ty != null));
                        if (value_ty) |ty| try self.child(types, ty);
                    }
                },
                // The nominal and opaque views of one declaration are one
                // type, whatever backing each may read.
                .named => |named| {
                    writeBytes(&self.hasher, name_store.moduleIdentityBytes(named.def.module));
                    writeBytes(&self.hasher, name_store.typeNameText(named.def.type_name));
                    const source_decl = named.def.source_decl.get();
                    writeU32(&self.hasher, @intFromBool(source_decl != null));
                    if (source_decl) |decl| writeU32(&self.hasher, decl);
                    writeU32(&self.hasher, @intFromBool(named.def.site));
                    writeBytes(&self.hasher, if (named.builtin_owner.get()) |owner| @tagName(owner) else "");
                    try self.children(types, named.args);
                },
            }
        }
    };
};

fn writeU32(hasher: *base.TypeDigestHasher, value: u32) void {
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(u32, &bytes, value, .little);
    hasher.update(&bytes);
}

fn writeBytes(hasher: *base.TypeDigestHasher, bytes: []const u8) void {
    writeU32(hasher, @intCast(bytes.len));
    hasher.update(bytes);
}

test "a payload identity ignores tag rows and aliases, and nothing else" {
    const allocator = std.testing.allocator;
    var name_store = names.NameStore.init(allocator);
    defer name_store.deinit();
    var types = MonoType.Store.init(allocator);
    defer types.deinit();
    const ok = try name_store.internTagLabel("Ok");
    const err = try name_store.internTagLabel("Err");
    const field = try name_store.internRecordFieldLabel("value");
    const module = try name_store.internModuleIdentity(&(@as([32]u8, @splat(0x51))));
    const type_name = try name_store.internTypeName("Outcome");
    const str = try types.add(.{ .primitive = .str });
    const u64_ty = try types.add(.{ .primitive = .u64 });
    const ok_tag: MonoType.Tag = .{ .name = ok, .checked_name = ok, .payloads = try types.addSpan(&.{str}) };
    const err_tag: MonoType.Tag = .{ .name = err, .checked_name = err, .payloads = try types.addSpan(&.{u64_ty}) };
    const narrow = try types.add(.{ .tag_union = try types.addTags(&.{ok_tag}) });
    const wide = try types.add(.{ .tag_union = try types.addTags(&.{ err_tag, ok_tag }) });

    const Fixture = struct {
        types: *MonoType.Store,
        name_store: *names.NameStore,
        def: MonoType.TypeDef,
        field: names.RecordFieldNameId,

        fn named(self: @This(), kind: MonoType.NamedKind, backing: MonoType.TypeId, args: []const MonoType.TypeId) Allocator.Error!MonoType.TypeId {
            return try self.types.add(.{ .named = .{
                .named_type = .{ .module = .{} },
                .def = self.def,
                .kind = kind,
                .args = try self.types.addSpan(args),
                .backing = .some(.{ .ty = backing, .use = if (kind == .@"opaque") .runtime_layout_only else .inspectable }),
            } });
        }

        fn inRecord(self: @This(), ty: MonoType.TypeId) Allocator.Error!MonoType.TypeId {
            return try self.types.add(.{ .record = try self.types.addRecordFields(self.name_store, &.{
                .{ .name = self.field, .ty = ty, .default = .none },
            }) });
        }
    };
    const fixture: Fixture = .{ .types = &types, .name_store = &name_store, .def = .{ .module = module, .type_name = type_name }, .field = field };

    const Expected = struct { left: MonoType.TypeId, right: MonoType.TypeId, same: bool };
    const nominal = try fixture.named(.nominal, wide, &.{str});
    const str_fn = try types.add(.{ .func = .{ .args = try types.addSpan(&.{str}), .ret = str } });
    const u64_fn = try types.add(.{ .func = .{ .args = try types.addSpan(&.{u64_ty}), .ret = str } });
    const cases = [_]Expected{
        .{ .left = narrow, .right = wide, .same = true },
        .{ .left = try fixture.inRecord(narrow), .right = try fixture.inRecord(wide), .same = true },
        .{ .left = try fixture.named(.alias, wide, &.{}), .right = wide, .same = true },
        .{ .left = nominal, .right = try fixture.named(.@"opaque", wide, &.{str}), .same = true },
        .{ .left = nominal, .right = wide, .same = false },
        .{ .left = nominal, .right = try fixture.named(.nominal, wide, &.{u64_ty}), .same = false },
        .{ .left = str, .right = u64_ty, .same = false },
        .{ .left = try fixture.inRecord(str), .right = try fixture.inRecord(u64_ty), .same = false },
        .{ .left = str_fn, .right = u64_fn, .same = false },
    };
    var identities = Identities.init(allocator);
    defer identities.deinit();
    for (cases) |case| {
        const left = try types.addSpan(&.{case.left});
        const right = try types.addSpan(&.{case.right});
        const view = types.view();
        try std.testing.expectEqual(case.same, try identities.samePayloads(view, &name_store, left, right));
        const left_identity = try identities.ofPayloads(view, &name_store, left);
        const right_identity = try identities.ofPayloads(view, &name_store, right);
        try std.testing.expectEqual(case.same, std.mem.eql(u8, &left_identity.bytes, &right_identity.bytes));
    }
}
