//! Canonical, serializable model of a package's public API, used by `roc bump`
//! to classify the semver magnitude of a change (patch/minor/major), Elm-style.
//!
//! The model is deliberately independent of any single compiler run: type
//! identity is carried by names (package url id + major version, module path,
//! type path), never by content hashes or compiler-internal keys, so two
//! separately-compiled package versions can be compared.
//!
//! Type variables are normalized to binding-position indices (assigned by
//! first occurrence in a fixed canonical traversal). Alpha-equivalent type
//! schemes therefore produce byte-identical canonical S-expressions, which is
//! exactly Elm's "consistent and injective renaming" equivalence: comparing
//! canonical strings is the whole equality check.

const std = @import("std");
const collections = @import("collections");

const PackageApi = @This();

arena: std.heap.ArenaAllocator,
modules: std.ArrayListUnmanaged(ModuleApi),
types: std.ArrayListUnmanaged(ApiType),

/// Index into `types`.
pub const TypeId = enum(u32) { _ };

/// One exposed module's public items.
pub const ModuleApi = struct {
    /// The exposed module name from the package header, e.g. "Parser".
    name: []const u8,
    items: std.ArrayListUnmanaged(Item),
};

/// One public item: the exposed type itself, an associated method/constant,
/// or a nested associated type. `path` is the dotted path within the module,
/// e.g. "Parser", "Parser.map2", "Taxonomy.Domain.Kingdom.Phylum.Class.Order.Species.display".
pub const Item = struct {
    path: []const u8,
    kind: Kind,

    pub const Kind = union(enum) {
        /// A value, method, or constant; the payload is its type scheme root.
        value: TypeId,
        alias: Alias,
        nominal: Nominal,
        /// A method the compiler derives (`encoder_for : _`).
        derived: Derived,
    };

    pub const Alias = struct {
        /// The declaration's type parameters, in header order.
        /// Normalization numbers them first, so every variable in `target`
        /// is numbered by the parameter it is.
        formals: []const TypeId,
        target: TypeId,
    };

    pub const Nominal = struct {
        /// The declaration's type parameters, in header order.
        /// Normalization numbers them first, so every variable in `backing`
        /// is numbered by the parameter it is.
        formals: []const TypeId,
        is_opaque: bool,
        /// The declaration's tag list ends with `..`, so every match on it
        /// needs a default branch. Always false for an opaque type, whose
        /// tags no consumer can match on.
        non_exhaustive: bool = false,
        /// The declared backing type. Null iff `is_opaque`: an opaque type's
        /// backing is invisible to consumers. What the methods derived from
        /// it need of consumers is stated by those methods' own items.
        backing: ?TypeId,
    };
};

/// What a compiler-derived method needs of its callers (design.md "Derived
/// Methods In Package APIs"). The method is a dispatch and never a value, so
/// needing less than before breaks no caller.
pub const Derived = union(enum) {
    /// No caller's types can make the method exist.
    unavailable,
    /// Sorted by `Need.lessThan`, without repeats.
    needs: []const Need,
    /// The payload types a derived `map` chooses the mapped one from, sorted
    /// by `TypeText.lessThan`. Which one it maps follows from all of them at
    /// each use's arguments.
    payloads: []const TypeText,
};

/// One method that a type a derived method's caller chooses must have.
pub const Need = struct {
    /// Canonical text naming the caller's type and the method.
    method: []const u8,
    /// The canonical type the method must have, or null for a format's
    /// method, whose type the codec protocol gives.
    signature: ?[]const u8,
    rendered: []const u8,

    /// Orders by method, the needs that state a type first.
    pub fn lessThan(_: void, a: Need, b: Need) bool {
        return switch (std.mem.order(u8, a.method, b.method)) {
            .lt => true,
            .gt => false,
            .eq => if (a.signature) |a_signature|
                if (b.signature) |b_signature| std.mem.order(u8, a_signature, b_signature) == .lt else true
            else
                false,
        };
    }

    /// Whether a caller meeting `self` meets `other`.
    fn covers(self: Need, other: Need) bool {
        if (!std.mem.eql(u8, self.method, other.method)) return false;
        const signature = self.signature orelse return true;
        return std.mem.eql(u8, signature, other.signature orelse return true);
    }
};

/// A type written out, so it can be compared and shown without its nodes.
pub const TypeText = struct {
    canonical: []const u8,
    rendered: []const u8,

    /// Orders by canonical text.
    pub fn lessThan(_: void, a: TypeText, b: TypeText) bool {
        return std.mem.order(u8, a.canonical, b.canonical) == .lt;
    }
};

/// The first index of the variables that stand for types no caller chooses,
/// found in what a derived method reaches. They belong to no item, so
/// `normalize` never numbers them.
pub const first_backing_variable: u32 = 1 << 31;

/// A canonical structural type, stored in the `types` pool.
pub const ApiType = union(enum) {
    variable: Variable,
    function: Function,
    record: Record,
    tuple: []TypeId,
    tag_union: TagUnion,
    named: Named,
    empty_record,
    empty_tag_union,
};

/// A flex or rigid type variable. Multiple references to the same variable
/// within one item must share one `variable` node (one TypeId); variable
/// nodes must not be shared across items (normalization is per-item).
pub const Variable = struct {
    /// Binding-position index, assigned by `normalize`. Builders may leave 0.
    index: u32 = 0,
    /// Source name, used for human-readable rendering only; it never
    /// participates in canonical identity.
    display_name: ?[]const u8 = null,
    /// Static dispatch constraints (`where` clauses). Sorted by method name
    /// during normalization.
    constraints: []Constraint = &.{},
};

/// A static-dispatch (`where`) constraint on a type variable.
pub const Constraint = struct {
    method: []const u8,
    fn_ty: TypeId,
};

/// A function type; `unbound` purity collapses to pure at extraction time.
pub const Function = struct {
    effectful: bool,
    args: []TypeId,
    ret: TypeId,
};

/// A structural record type.
pub const Record = struct {
    /// Sorted by field name during normalization.
    fields: []Field,
    /// Extension variable for open records; null means closed.
    ext: ?TypeId,
};

/// One record field, including its complete published kind axis (design.md
/// "Field Kinds" and "Defaulted Fields"). Default literals are canonical Roc
/// source emitted from CIR, never compiler-local default identities. An
/// undetermined kind points at its presence variable in this API's type pool,
/// so ordinary per-item alpha normalization preserves sharing between every
/// occurrence of the same generalized field kind.
pub const Field = struct {
    name: []const u8,
    ty: TypeId,
    kind: Kind = .required,

    pub const Kind = union(enum) {
        required,
        optional,
        defaulted: []const u8,
        undetermined: TypeId,
    };
};

/// A structural tag union type.
pub const TagUnion = struct {
    /// Sorted by tag name during normalization.
    tags: []Tag,
    /// Extension variable for open unions; null means closed.
    ext: ?TypeId,
};

/// One tag of a tag union, with its payload types.
pub const Tag = struct {
    name: []const u8,
    args: []TypeId,
};

/// A reference to an alias or nominal type by stable identity. References are
/// never expanded: a change to the referenced declaration is reported at that
/// declaration's own item, not at every use site.
pub const Named = struct {
    origin: TypeOrigin,
    /// Qualified path: for `self`, "Module.Type[.Nested...]"; for builtins and
    /// external packages, the qualified type name as seen by consumers.
    path: []const u8,
    args: []TypeId,
};

/// Which package a named type reference belongs to.
pub const TypeOrigin = union(enum) {
    /// Declared in the package being diffed.
    self,
    /// Declared in the compiler builtins.
    builtin,
    /// Declared in a versioned URL dependency. The compatibility group is
    /// part of identity: pointing the public API at a different major (or a
    /// different 0.X group before 1.0.0) of the same dependency is a breaking
    /// change.
    external: External,

    pub const External = struct {
        url_id: []const u8,
        major: u32,
        /// The compatibility boundary within major 0; ignored from 1.0.0 on.
        minor: u32,
    };
};

pub fn init(gpa: std.mem.Allocator) PackageApi {
    return .{
        .arena = std.heap.ArenaAllocator.init(gpa),
        .modules = .empty,
        .types = .empty,
    };
}

pub fn deinit(self: *PackageApi) void {
    self.arena.deinit();
}

/// The arena allocator that owns all names, slices, and types in this API.
pub fn allocator(self: *PackageApi) std.mem.Allocator {
    return self.arena.allocator();
}

/// Append a type to the pool and return its id.
pub fn addType(self: *PackageApi, ty: ApiType) std.mem.Allocator.Error!TypeId {
    const id: TypeId = @fromBackingInt(@intCast(self.types.items.len));
    try self.types.append(self.arena.allocator(), ty);
    return id;
}

/// The pooled type for an id (mutable; normalization patches variables).
pub fn getType(self: *const PackageApi, id: TypeId) *ApiType {
    return &self.types.items[@backingInt(id)];
}

/// Returns the index of the added module.
pub fn addModule(self: *PackageApi, name: []const u8) std.mem.Allocator.Error!usize {
    try self.modules.append(self.arena.allocator(), .{ .name = name, .items = .empty });
    return self.modules.items.len - 1;
}

/// Append an item to the module at `module_index` (from `addModule`).
pub fn addItem(self: *PackageApi, module_index: usize, item: Item) std.mem.Allocator.Error!void {
    try self.modules.items[module_index].items.append(self.arena.allocator(), item);
}

/// Sort modules and items, sort record fields / tags / constraints, and
/// assign canonical binding-position indices to all type variables. Must be
/// called once, after building and before diffing or serializing.
pub fn normalize(self: *PackageApi) std.mem.Allocator.Error!void {
    std.mem.sort(ModuleApi, self.modules.items, {}, moduleLessThan);
    for (self.modules.items) |*module| {
        std.mem.sort(Item, module.items.items, {}, itemLessThan);
        for (module.items.items) |item| {
            try self.normalizeItem(item);
        }
    }
}

fn moduleLessThan(_: void, a: ModuleApi, b: ModuleApi) bool {
    return std.mem.order(u8, a.name, b.name) == .lt;
}

fn itemLessThan(_: void, a: Item, b: Item) bool {
    return std.mem.order(u8, a.path, b.path) == .lt;
}

fn fieldLessThan(_: void, a: Field, b: Field) bool {
    return std.mem.order(u8, a.name, b.name) == .lt;
}

fn tagLessThan(_: void, a: Tag, b: Tag) bool {
    return std.mem.order(u8, a.name, b.name) == .lt;
}

fn constraintLessThan(_: void, a: Constraint, b: Constraint) bool {
    return std.mem.order(u8, a.method, b.method) == .lt;
}

const NormalizeState = struct {
    next_index: u32,
    assigned: collections.DenseMapUnmanaged(TypeId, void),
    /// Set while `describeTypes` numbers only backing variables.
    describing: ?*BackingNumbers = null,
};

/// The numbers `describeTypes` gives backing variables, and how to undo them.
const BackingNumbers = struct {
    assigned: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    original: std.ArrayListUnmanaged(struct { id: TypeId, index: u32 }) = .empty,
};

/// Write `ids` out as one walk. A variable the caller chooses keeps its
/// number, and backing variables are numbered by first occurrence.
pub fn describeTypes(self: *PackageApi, ids: []const TypeId) std.mem.Allocator.Error!TypeText {
    const gpa = self.arena.child_allocator;
    var numbers = BackingNumbers{};
    defer numbers.assigned.deinit(gpa);
    defer numbers.original.deinit(gpa);
    defer for (numbers.original.items) |original| {
        self.getType(original.id).variable.index = original.index;
    };
    var state = NormalizeState{ .next_index = first_backing_variable, .assigned = .empty, .describing = &numbers };
    defer state.assigned.deinit(gpa);
    for (ids) |id| try self.normalizeType(id, &state);

    const canonical = try self.typesCanonicalString(gpa, ids);
    defer gpa.free(canonical);
    var visited = collections.DenseMapUnmanaged(TypeId, void).empty;
    defer visited.deinit(gpa);
    var render_state = SExprState{ .gpa = gpa, .visited = &visited };
    var rendered = std.Io.Writer.Allocating.init(gpa);
    defer rendered.deinit();
    for (ids, 0..) |id, i| {
        if (i > 0) rendered.writer.writeAll(", ") catch return error.OutOfMemory; // Allocating writer only fails on OOM.
        self.renderType(id, &rendered.writer, &render_state) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.WriteFailed => return error.OutOfMemory, // Allocating writer only fails on OOM.
        };
    }
    return .{
        .canonical = try self.allocator().dupe(u8, canonical),
        .rendered = try self.allocator().dupe(u8, rendered.written()),
    };
}

fn normalizeItem(self: *PackageApi, item: Item) std.mem.Allocator.Error!void {
    var state = NormalizeState{ .next_index = 0, .assigned = .{} };
    defer state.assigned.deinit(self.arena.child_allocator);

    switch (item.kind) {
        .value => |ty| try self.normalizeType(ty, &state),
        .alias => |alias| {
            for (alias.formals) |formal| try self.normalizeType(formal, &state);
            try self.normalizeType(alias.target, &state);
        },
        .nominal => |nominal| {
            for (nominal.formals) |formal| try self.normalizeType(formal, &state);
            if (nominal.backing) |backing| try self.normalizeType(backing, &state);
        },
        .derived => {},
    }
}

fn normalizeType(self: *PackageApi, id: TypeId, state: *NormalizeState) std.mem.Allocator.Error!void {
    const ty = self.getType(id);
    switch (ty.*) {
        .variable => |*variable| {
            // A variable already assigned in this item has been fully visited
            // (constraints included); stopping here also breaks the cycles
            // that self-referential constraints introduce.
            const gop = try state.assigned.getOrPut(self.arena.child_allocator, id);
            if (gop.found_existing) return;
            if (state.describing) |numbers| {
                if (variable.index >= first_backing_variable) {
                    try numbers.original.append(self.arena.child_allocator, .{ .id = id, .index = variable.index });
                    const number = try numbers.assigned.getOrPut(self.arena.child_allocator, variable.index);
                    if (!number.found_existing) {
                        number.value_ptr.* = state.next_index;
                        state.next_index += 1;
                    }
                    variable.index = number.value_ptr.*;
                }
            } else {
                variable.index = state.next_index;
                state.next_index += 1;
            }
            std.mem.sort(Constraint, variable.constraints, {}, constraintLessThan);
            for (variable.constraints) |constraint| {
                try self.normalizeType(constraint.fn_ty, state);
            }
        },
        .function => |function| {
            for (function.args) |arg| try self.normalizeType(arg, state);
            try self.normalizeType(function.ret, state);
        },
        .record => |*record| {
            std.mem.sort(Field, record.fields, {}, fieldLessThan);
            for (record.fields) |field| {
                if (field.kind == .undetermined) try self.normalizeType(field.kind.undetermined, state);
                try self.normalizeType(field.ty, state);
            }
            if (record.ext) |ext| try self.normalizeType(ext, state);
        },
        .tuple => |elems| {
            for (elems) |elem| try self.normalizeType(elem, state);
        },
        .tag_union => |*tag_union| {
            try self.flattenTagRow(tag_union);
            std.mem.sort(Tag, tag_union.tags, {}, tagLessThan);
            for (tag_union.tags) |tag| {
                for (tag.args) |arg| try self.normalizeType(arg, state);
            }
            if (tag_union.ext) |ext| try self.normalizeType(ext, state);
        },
        .named => |named| {
            for (named.args) |arg| try self.normalizeType(arg, state);
        },
        .empty_record, .empty_tag_union => {},
    }
}

/// Merge into `tag_union` the tags of the unions its extension chain
/// continues with, so a row checking split across extensions writes exactly
/// like the same row in one piece.
fn flattenTagRow(self: *PackageApi, tag_union: *TagUnion) std.mem.Allocator.Error!void {
    var count = tag_union.tags.len;
    var tail = tag_union.ext;
    while (tail) |id| {
        switch (self.getType(id).*) {
            .tag_union => |inner| {
                count += inner.tags.len;
                tail = inner.ext;
            },
            .empty_tag_union => tail = null,
            .variable, .function, .record, .tuple, .named, .empty_record => break,
        }
    }
    if (tail == tag_union.ext) return;
    const tags = try self.allocator().alloc(Tag, count);
    @memcpy(tags[0..tag_union.tags.len], tag_union.tags);
    var next = tag_union.tags.len;
    var ext = tag_union.ext;
    while (ext != tail) {
        switch (self.getType(ext.?).*) {
            .tag_union => |inner| {
                @memcpy(tags[next..][0..inner.tags.len], inner.tags);
                next += inner.tags.len;
                ext = inner.ext;
            },
            .empty_tag_union => ext = null,
            .variable, .function, .record, .tuple, .named, .empty_record => unreachable, // the first loop stopped at the first such extension
        }
    }
    std.debug.assert(next == count);
    tag_union.tags = tags;
    tag_union.ext = tail;
}

const WriteError = std.mem.Allocator.Error || std.Io.Writer.Error;

/// Write the canonical S-expression for one item. Requires `normalize` to
/// have run. Two items are API-equal iff their canonical S-expressions are
/// byte-identical.
pub fn writeItemSExpr(self: *const PackageApi, gpa: std.mem.Allocator, item: Item, writer: *std.Io.Writer) WriteError!void {
    var visited = collections.DenseMapUnmanaged(TypeId, void).empty;
    defer visited.deinit(gpa);
    var state = SExprState{ .gpa = gpa, .visited = &visited };

    switch (item.kind) {
        .value => |ty| {
            try writer.writeAll("(value ");
            try self.writeTypeSExpr(ty, writer, &state);
            try writer.writeAll(")");
        },
        .alias => |alias| {
            try writer.print("(alias (arity {d}) ", .{alias.formals.len});
            try self.writeTypeSExpr(alias.target, writer, &state);
            try writer.writeAll(")");
        },
        .nominal => |nominal| {
            try writer.print("(nominal (arity {d})", .{nominal.formals.len});
            if (nominal.non_exhaustive) try writer.writeAll(" (non-exhaustive)");
            if (nominal.is_opaque) {
                std.debug.assert(nominal.backing == null);
                try writer.writeAll(" (opaque)");
            } else {
                try writer.writeAll(" (backing ");
                try self.writeTypeSExpr(nominal.backing.?, writer, &state);
                try writer.writeAll(")");
            }
            try writer.writeAll(")");
        },
        .derived => |derived| {
            try writer.writeAll("(derived");
            switch (derived) {
                .unavailable => try writer.writeAll(" (unavailable)"),
                .needs => |needs| for (needs) |need| {
                    try writer.print(" (need {s} {s})", .{ need.method, need.signature orelse "(protocol)" });
                },
                .payloads => |payloads| for (payloads) |payload| {
                    try writer.print(" (payload {s})", .{payload.canonical});
                },
            }
            try writer.writeAll(")");
        },
    }
}

/// How a changed item affects the programs that use it.
pub const ItemChange = enum {
    none,
    /// Every program the old item accepted, the new one accepts.
    compatible,
    breaking,
};

/// How `new_item` of `new` changes `old_item` of `old`, the item at the same
/// path. Both APIs must have been normalized.
pub fn compareItems(old: *const PackageApi, gpa: std.mem.Allocator, old_item: Item, new: *const PackageApi, new_item: Item) std.mem.Allocator.Error!ItemChange {
    if (old_item.kind == .derived and new_item.kind == .derived) {
        return compareDerived(old_item.kind.derived, new_item.kind.derived);
    }
    const old_canonical = try old.itemCanonicalString(gpa, old_item);
    defer gpa.free(old_canonical);
    const new_canonical = try new.itemCanonicalString(gpa, new_item);
    defer gpa.free(new_canonical);
    if (std.mem.eql(u8, old_canonical, new_canonical)) return .none;
    return if (try old.keepsNonExhaustiveTags(gpa, old_item, new, new_item)) .compatible else .breaking;
}

fn compareDerived(old: Derived, new: Derived) ItemChange {
    switch (old) {
        .unavailable => return if (new == .unavailable) .none else .compatible,
        .needs => |old_needs| switch (new) {
            .unavailable => return .breaking,
            .needs => |new_needs| {
                if (!coversAll(old_needs, new_needs)) return .breaking;
                return if (coversAll(new_needs, old_needs)) .none else .compatible;
            },
            .payloads => unreachable, // the item's name decides which method is derived
        },
        .payloads => |old_payloads| switch (new) {
            .unavailable => return .breaking,
            .payloads => |new_payloads| {
                if (old_payloads.len != new_payloads.len) return .breaking;
                for (old_payloads, new_payloads) |old_payload, new_payload| {
                    if (!std.mem.eql(u8, old_payload.canonical, new_payload.canonical)) return .breaking;
                }
                return .none;
            },
            .needs => unreachable, // the item's name decides which method is derived
        },
    }
}

/// Whether a caller meeting all of `met` meets all of `asked`.
fn coversAll(met: []const Need, asked: []const Need) bool {
    for (asked) |need| {
        for (met) |other| {
            if (other.covers(need)) break;
        } else return false;
    }
    return true;
}

/// Whether `new_item` accepts every program `old_item`, a transparent
/// non-exhaustive nominal type of `old`, accepted: both are transparent
/// nominal types with the same parameters, and every tag `old_item` lists is
/// in `new_item` with the same payload. Every match on `old_item` has a
/// default branch and only an open tag row could hold its values, so neither
/// a tag it gains nor losing its `..` turns an accepted use into a rejected
/// one (design.md "Non-Exhaustive Nominal Tag Unions"). What a tag it gains
/// makes the type's derived methods need is stated by their own items.
fn keepsNonExhaustiveTags(old: *const PackageApi, gpa: std.mem.Allocator, old_item: Item, new: *const PackageApi, new_item: Item) std.mem.Allocator.Error!bool {
    const old_nominal = switch (old_item.kind) {
        .nominal => |nominal| nominal,
        .value, .alias, .derived => return false,
    };
    const new_nominal = switch (new_item.kind) {
        .nominal => |nominal| nominal,
        .value, .alias, .derived => return false,
    };
    if (!old_nominal.non_exhaustive or new_nominal.is_opaque) return false;
    if (old_nominal.formals.len != new_nominal.formals.len) return false;
    for (old_nominal.formals, new_nominal.formals) |old_formal, new_formal| {
        if (!try sameCanonicalTypes(old, gpa, &.{old_formal}, new, &.{new_formal})) return false;
    }
    const old_tags = old.closedBackingTags(old_nominal.backing.?) orelse unreachable; // a non-exhaustive declaration's backing is the closed union of its listed tags
    const new_tags = new.closedBackingTags(new_nominal.backing.?) orelse return false;
    // Both lists are sorted by name.
    var new_i: usize = 0;
    for (old_tags) |old_tag| {
        while (new_i < new_tags.len and std.mem.order(u8, new_tags[new_i].name, old_tag.name) == .lt) new_i += 1;
        if (new_i == new_tags.len or !std.mem.eql(u8, new_tags[new_i].name, old_tag.name)) return false;
        if (!try sameCanonicalTypes(old, gpa, old_tag.args, new, new_tags[new_i].args)) return false;
        new_i += 1;
    }
    return true;
}

/// Whether `old_types` of `old` and `new_types` of `new` have the same
/// canonical form, each sequence written as one walk.
fn sameCanonicalTypes(old: *const PackageApi, gpa: std.mem.Allocator, old_types: []const TypeId, new: *const PackageApi, new_types: []const TypeId) std.mem.Allocator.Error!bool {
    if (old_types.len != new_types.len) return false;
    const old_text = try old.typesCanonicalString(gpa, old_types);
    defer gpa.free(old_text);
    const new_text = try new.typesCanonicalString(gpa, new_types);
    defer gpa.free(new_text);
    return std.mem.eql(u8, old_text, new_text);
}

/// Allocate the canonical S-expression string for a sequence of types
/// written as one walk; caller frees.
fn typesCanonicalString(self: *const PackageApi, gpa: std.mem.Allocator, ids: []const TypeId) std.mem.Allocator.Error![]u8 {
    var visited = collections.DenseMapUnmanaged(TypeId, void).empty;
    defer visited.deinit(gpa);
    var state = SExprState{ .gpa = gpa, .visited = &visited };
    var out = std.Io.Writer.Allocating.init(gpa);
    defer out.deinit();
    for (ids) |id| {
        self.writeTypeSExpr(id, &out.writer, &state) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.WriteFailed => return error.OutOfMemory, // Allocating writer only fails on OOM.
        };
        out.writer.writeAll(" ") catch return error.OutOfMemory; // Allocating writer only fails on OOM.
    }
    return try out.toOwnedSlice();
}

const SExprState = struct {
    gpa: std.mem.Allocator,
    visited: *collections.DenseMapUnmanaged(TypeId, void),
};

/// The tags of a closed tag union backing, or null for any other type.
fn closedBackingTags(self: *const PackageApi, backing: TypeId) ?[]const Tag {
    return switch (self.getType(backing).*) {
        .tag_union => |tag_union| if (tag_union.ext == null) tag_union.tags else null,
        .empty_tag_union => &.{},
        .variable, .function, .record, .tuple, .named, .empty_record => null,
    };
}

fn writeTypeSExpr(self: *const PackageApi, id: TypeId, writer: *std.Io.Writer, state: *SExprState) WriteError!void {
    const ty = self.getType(id);
    switch (ty.*) {
        .variable => |variable| {
            // Constraints are written at the variable's first occurrence only;
            // later references are bare. This keeps the form canonical and
            // finite even when a constraint's signature mentions the variable
            // it constrains.
            const gop = try state.visited.getOrPut(state.gpa, id);
            if (gop.found_existing or variable.constraints.len == 0) {
                try writer.print("(var {d})", .{variable.index});
                return;
            }
            try writer.print("(var {d}", .{variable.index});
            for (variable.constraints) |constraint| {
                try writer.writeAll(" (where \"");
                try writeEscaped(writer, constraint.method);
                try writer.writeAll("\" ");
                try self.writeTypeSExpr(constraint.fn_ty, writer, state);
                try writer.writeAll(")");
            }
            try writer.writeAll(")");
        },
        .function => |function| {
            try writer.writeAll(if (function.effectful) "(fn!" else "(fn");
            for (function.args) |arg| {
                try writer.writeAll(" ");
                try self.writeTypeSExpr(arg, writer, state);
            }
            try writer.writeAll(" ");
            try self.writeTypeSExpr(function.ret, writer, state);
            try writer.writeAll(")");
        },
        .record => |record| {
            try writer.writeAll("(record");
            for (record.fields) |field| {
                try writer.writeAll(switch (field.kind) {
                    .required => " (field \"",
                    .optional => " (optional-field \"",
                    .defaulted => " (defaulted-field \"",
                    .undetermined => " (undetermined-field \"",
                });
                try writeEscaped(writer, field.name);
                switch (field.kind) {
                    .required, .optional => try writer.writeAll("\" "),
                    .defaulted => |default_literal| {
                        try writer.writeAll("\" \"");
                        try writeEscaped(writer, default_literal);
                        try writer.writeAll("\" ");
                    },
                    .undetermined => |kind_var| {
                        try writer.writeAll("\" ");
                        try self.writeTypeSExpr(kind_var, writer, state);
                        try writer.writeAll(" ");
                    },
                }
                try self.writeTypeSExpr(field.ty, writer, state);
                try writer.writeAll(")");
            }
            if (record.ext) |ext| {
                try writer.writeAll(" (ext ");
                try self.writeTypeSExpr(ext, writer, state);
                try writer.writeAll(")");
            }
            try writer.writeAll(")");
        },
        .tuple => |elems| {
            try writer.writeAll("(tuple");
            for (elems) |elem| {
                try writer.writeAll(" ");
                try self.writeTypeSExpr(elem, writer, state);
            }
            try writer.writeAll(")");
        },
        .tag_union => |tag_union| {
            try writer.writeAll("(tag-union");
            for (tag_union.tags) |tag| {
                try writer.writeAll(" (tag \"");
                try writeEscaped(writer, tag.name);
                try writer.writeAll("\"");
                for (tag.args) |arg| {
                    try writer.writeAll(" ");
                    try self.writeTypeSExpr(arg, writer, state);
                }
                try writer.writeAll(")");
            }
            if (tag_union.ext) |ext| {
                try writer.writeAll(" (ext ");
                try self.writeTypeSExpr(ext, writer, state);
                try writer.writeAll(")");
            }
            try writer.writeAll(")");
        },
        .named => |named| {
            try writer.writeAll("(named ");
            switch (named.origin) {
                .self => try writer.writeAll("self"),
                .builtin => try writer.writeAll("builtin"),
                .external => |external| {
                    try writer.writeAll("(pkg \"");
                    try writeEscaped(writer, external.url_id);
                    if (external.major == 0) {
                        try writer.print("\" 0.{d})", .{external.minor});
                    } else {
                        try writer.print("\" {d})", .{external.major});
                    }
                },
            }
            try writer.writeAll(" \"");
            try writeEscaped(writer, named.path);
            try writer.writeAll("\"");
            for (named.args) |arg| {
                try writer.writeAll(" ");
                try self.writeTypeSExpr(arg, writer, state);
            }
            try writer.writeAll(")");
        },
        .empty_record => try writer.writeAll("(empty-record)"),
        .empty_tag_union => try writer.writeAll("(empty-tag-union)"),
    }
}

fn writeEscaped(writer: *std.Io.Writer, text: []const u8) std.Io.Writer.Error!void {
    for (text) |char| {
        switch (char) {
            '"' => try writer.writeAll("\\\""),
            '\\' => try writer.writeAll("\\\\"),
            else => try writer.writeByte(char),
        }
    }
}

/// Allocate the canonical S-expression string for one item; caller frees.
pub fn itemCanonicalString(self: *const PackageApi, gpa: std.mem.Allocator, item: Item) std.mem.Allocator.Error![]u8 {
    var out = std.Io.Writer.Allocating.init(gpa);
    defer out.deinit();
    self.writeItemSExpr(gpa, item, &out.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.WriteFailed => return error.OutOfMemory, // Allocating writer only fails on OOM.
    };
    return try out.toOwnedSlice();
}

/// Render a human-readable signature for one item, for diff output. Variables
/// render as their source name when available, else `a`, `b`, ... by index.
pub fn renderItemSignature(self: *const PackageApi, gpa: std.mem.Allocator, item: Item, writer: *std.Io.Writer) WriteError!void {
    var visited = collections.DenseMapUnmanaged(TypeId, void).empty;
    defer visited.deinit(gpa);
    var state = SExprState{ .gpa = gpa, .visited = &visited };

    switch (item.kind) {
        .value => |ty| try self.renderType(ty, writer, &state),
        .alias => |alias| {
            try writer.writeAll("(alias for ");
            try self.renderType(alias.target, writer, &state);
            try writer.writeAll(")");
        },
        .nominal => |nominal| {
            if (nominal.is_opaque) {
                try writer.writeAll("(opaque type)");
            } else {
                try writer.writeAll(":= ");
                if (nominal.non_exhaustive) {
                    try self.renderNonExhaustiveBacking(nominal.backing.?, writer, &state);
                } else {
                    try self.renderType(nominal.backing.?, writer, &state);
                }
            }
        },
        .derived => |derived| {
            try writer.writeAll("_");
            switch (derived) {
                .unavailable => try writer.writeAll(" (cannot be derived)"),
                .needs => |needs| for (needs, 0..) |need, i| {
                    try writer.print("{s}{s}", .{ if (i == 0) " where " else ", ", need.rendered });
                },
                .payloads => |payloads| for (payloads, 0..) |payload, i| {
                    try writer.print("{s}{s}", .{ if (i == 0) " (from payloads " else ", ", payload.rendered });
                    if (i + 1 == payloads.len) try writer.writeAll(")");
                },
            }
            return;
        },
    }

    // Collect `where` clauses from every constrained variable reachable from
    // this item, in first-occurrence order.
    var where_out = std.Io.Writer.Allocating.init(gpa);
    defer where_out.deinit();
    var iter = state.visited.keyIterator();
    var constrained = std.ArrayListUnmanaged(TypeId).empty;
    defer constrained.deinit(gpa);
    while (iter.next()) |id| {
        if (self.getType(id.*).variable.constraints.len > 0) {
            try constrained.append(gpa, id.*);
        }
    }
    std.mem.sort(TypeId, constrained.items, self, variableIndexLessThan);
    var first = true;
    for (constrained.items) |id| {
        const variable = self.getType(id).variable;
        for (variable.constraints) |constraint| {
            try where_out.writer.writeAll(if (first) " where " else ", ");
            first = false;
            try renderVariableName(variable, &where_out.writer);
            try where_out.writer.print(".{s} : ", .{constraint.method});
            var inner_visited = collections.DenseMapUnmanaged(TypeId, void).empty;
            defer inner_visited.deinit(gpa);
            var inner_state = SExprState{ .gpa = gpa, .visited = &inner_visited };
            try self.renderType(constraint.fn_ty, &where_out.writer, &inner_state);
        }
    }
    try writer.writeAll(where_out.written());
}

fn variableIndexLessThan(self: *const PackageApi, a: TypeId, b: TypeId) bool {
    return self.getType(a).variable.index < self.getType(b).variable.index;
}

fn renderVariableName(variable: Variable, writer: *std.Io.Writer) WriteError!void {
    if (variable.index >= first_backing_variable) {
        try writer.writeAll("_");
    } else if (variable.display_name) |name| {
        try writer.writeAll(name);
    } else if (variable.index < 26) {
        try writer.writeByte('a' + @as(u8, @intCast(variable.index)));
    } else {
        try writer.print("t{d}", .{variable.index});
    }
}

fn renderTags(self: *const PackageApi, tags: []const Tag, writer: *std.Io.Writer, state: *SExprState) WriteError!void {
    for (tags, 0..) |tag, i| {
        if (i > 0) try writer.writeAll(", ");
        try writer.writeAll(tag.name);
        if (tag.args.len > 0) {
            try writer.writeAll("(");
            for (tag.args, 0..) |arg, j| {
                if (j > 0) try writer.writeAll(", ");
                try self.renderType(arg, writer, state);
            }
            try writer.writeAll(")");
        }
    }
}

/// Render a non-exhaustive declaration's backing: its tags, then `..`.
fn renderNonExhaustiveBacking(self: *const PackageApi, backing: TypeId, writer: *std.Io.Writer, state: *SExprState) WriteError!void {
    const tags = self.closedBackingTags(backing) orelse unreachable; // a non-exhaustive declaration's backing is the closed union of its listed tags, which normalization flattens into one node
    try writer.writeAll("[");
    try self.renderTags(tags, writer, state);
    try writer.writeAll(if (tags.len > 0) ", ..]" else "..]");
}

fn renderType(self: *const PackageApi, id: TypeId, writer: *std.Io.Writer, state: *SExprState) WriteError!void {
    const ty = self.getType(id);
    switch (ty.*) {
        .variable => |variable| {
            _ = try state.visited.getOrPut(state.gpa, id);
            try renderVariableName(variable, writer);
        },
        .function => |function| {
            for (function.args, 0..) |arg, i| {
                if (i > 0) try writer.writeAll(", ");
                try self.renderTypeParenthesized(arg, writer, state);
            }
            try writer.writeAll(if (function.effectful) " => " else " -> ");
            try self.renderTypeParenthesized(function.ret, writer, state);
        },
        .record => |record| {
            try writer.writeAll("{ ");
            for (record.fields, 0..) |field, i| {
                if (i > 0) try writer.writeAll(", ");
                switch (field.kind) {
                    .required, .defaulted => try writer.print("{s} : ", .{field.name}),
                    .optional => try writer.print("{s} ?: ", .{field.name}),
                    .undetermined => |kind_var| {
                        try writer.print("{s} ?", .{field.name});
                        try self.renderType(kind_var, writer, state);
                        try writer.writeAll(": ");
                    },
                }
                try self.renderType(field.ty, writer, state);
                if (field.kind == .defaulted) {
                    try writer.writeAll(" ?? ");
                    try writer.writeAll(field.kind.defaulted);
                }
            }
            if (record.ext) |ext| {
                try writer.writeAll(", ..");
                try self.renderType(ext, writer, state);
            }
            try writer.writeAll(" }");
        },
        .tuple => |elems| {
            try writer.writeAll("(");
            for (elems, 0..) |elem, i| {
                if (i > 0) try writer.writeAll(", ");
                try self.renderType(elem, writer, state);
            }
            try writer.writeAll(")");
        },
        .tag_union => |tag_union| {
            try writer.writeAll("[");
            try self.renderTags(tag_union.tags, writer, state);
            try writer.writeAll("]");
            if (tag_union.ext) |ext| {
                try self.renderType(ext, writer, state);
            }
        },
        .named => |named| {
            switch (named.origin) {
                .self, .builtin => {},
                .external => |external| if (external.major == 0) {
                    try writer.print("{s} (compat 0.{d}) : ", .{ external.url_id, external.minor });
                } else {
                    try writer.print("{s} (major {d}) : ", .{ external.url_id, external.major });
                },
            }
            try writer.writeAll(named.path);
            if (named.args.len > 0) {
                try writer.writeAll("(");
                for (named.args, 0..) |arg, i| {
                    if (i > 0) try writer.writeAll(", ");
                    try self.renderType(arg, writer, state);
                }
                try writer.writeAll(")");
            }
        },
        .empty_record => try writer.writeAll("{}"),
        .empty_tag_union => try writer.writeAll("[]"),
    }
}

fn renderTypeParenthesized(self: *const PackageApi, id: TypeId, writer: *std.Io.Writer, state: *SExprState) WriteError!void {
    const needs_parens = self.getType(id).* == .function;
    if (needs_parens) try writer.writeAll("(");
    try self.renderType(id, writer, state);
    if (needs_parens) try writer.writeAll(")");
}

test "alpha-equivalent schemes produce identical canonical S-expressions" {
    const gpa = std.testing.allocator;

    // f : a, (a -> b) -> b   vs   f : x, (x -> y) -> y
    var api_a = PackageApi.init(gpa);
    defer api_a.deinit();
    const a_var1 = try api_a.addType(.{ .variable = .{ .display_name = "a" } });
    const a_var2 = try api_a.addType(.{ .variable = .{ .display_name = "b" } });
    const a_inner_args = try api_a.allocator().dupe(TypeId, &.{a_var1});
    const a_inner = try api_a.addType(.{ .function = .{ .effectful = false, .args = a_inner_args, .ret = a_var2 } });
    const a_outer_args = try api_a.allocator().dupe(TypeId, &.{ a_var1, a_inner });
    const a_outer = try api_a.addType(.{ .function = .{ .effectful = false, .args = a_outer_args, .ret = a_var2 } });
    const module_a = try api_a.addModule("M");
    try api_a.addItem(module_a, .{ .path = "M.f", .kind = .{ .value = a_outer } });
    try api_a.normalize();

    var api_b = PackageApi.init(gpa);
    defer api_b.deinit();
    const b_var1 = try api_b.addType(.{ .variable = .{ .display_name = "x" } });
    const b_var2 = try api_b.addType(.{ .variable = .{ .display_name = "y" } });
    const b_inner_args = try api_b.allocator().dupe(TypeId, &.{b_var1});
    const b_inner = try api_b.addType(.{ .function = .{ .effectful = false, .args = b_inner_args, .ret = b_var2 } });
    const b_outer_args = try api_b.allocator().dupe(TypeId, &.{ b_var1, b_inner });
    const b_outer = try api_b.addType(.{ .function = .{ .effectful = false, .args = b_outer_args, .ret = b_var2 } });
    const module_b = try api_b.addModule("M");
    try api_b.addItem(module_b, .{ .path = "M.f", .kind = .{ .value = b_outer } });
    try api_b.normalize();

    const str_a = try api_a.itemCanonicalString(gpa, api_a.modules.items[0].items.items[0]);
    defer gpa.free(str_a);
    const str_b = try api_b.itemCanonicalString(gpa, api_b.modules.items[0].items.items[0]);
    defer gpa.free(str_b);

    try std.testing.expectEqualStrings(str_a, str_b);
}

test "collapsing two variables into one changes the canonical form" {
    const gpa = std.testing.allocator;

    // f : a -> b   vs   f : a -> a
    var api_a = PackageApi.init(gpa);
    defer api_a.deinit();
    const a_var1 = try api_a.addType(.{ .variable = .{} });
    const a_var2 = try api_a.addType(.{ .variable = .{} });
    const a_args = try api_a.allocator().dupe(TypeId, &.{a_var1});
    const a_fn = try api_a.addType(.{ .function = .{ .effectful = false, .args = a_args, .ret = a_var2 } });
    const module_a = try api_a.addModule("M");
    try api_a.addItem(module_a, .{ .path = "M.f", .kind = .{ .value = a_fn } });
    try api_a.normalize();

    var api_b = PackageApi.init(gpa);
    defer api_b.deinit();
    const b_var = try api_b.addType(.{ .variable = .{} });
    const b_args = try api_b.allocator().dupe(TypeId, &.{b_var});
    const b_fn = try api_b.addType(.{ .function = .{ .effectful = false, .args = b_args, .ret = b_var } });
    const module_b = try api_b.addModule("M");
    try api_b.addItem(module_b, .{ .path = "M.f", .kind = .{ .value = b_fn } });
    try api_b.normalize();

    const str_a = try api_a.itemCanonicalString(gpa, api_a.modules.items[0].items.items[0]);
    defer gpa.free(str_a);
    const str_b = try api_b.itemCanonicalString(gpa, api_b.modules.items[0].items.items[0]);
    defer gpa.free(str_b);

    try std.testing.expect(!std.mem.eql(u8, str_a, str_b));
}

test "record fields and tags are sorted during normalization" {
    const gpa = std.testing.allocator;

    var api_a = PackageApi.init(gpa);
    defer api_a.deinit();
    const a_str = try api_a.addType(.{ .named = .{ .origin = .builtin, .path = "Str", .args = &.{} } });
    const a_fields = try api_a.allocator().dupe(Field, &.{
        .{ .name = "zeta", .ty = a_str },
        .{ .name = "alpha", .ty = a_str },
    });
    const a_rec = try api_a.addType(.{ .record = .{ .fields = a_fields, .ext = null } });
    const module_a = try api_a.addModule("M");
    try api_a.addItem(module_a, .{ .path = "M.r", .kind = .{ .value = a_rec } });
    try api_a.normalize();

    var api_b = PackageApi.init(gpa);
    defer api_b.deinit();
    const b_str = try api_b.addType(.{ .named = .{ .origin = .builtin, .path = "Str", .args = &.{} } });
    const b_fields = try api_b.allocator().dupe(Field, &.{
        .{ .name = "alpha", .ty = b_str },
        .{ .name = "zeta", .ty = b_str },
    });
    const b_rec = try api_b.addType(.{ .record = .{ .fields = b_fields, .ext = null } });
    const module_b = try api_b.addModule("M");
    try api_b.addItem(module_b, .{ .path = "M.r", .kind = .{ .value = b_rec } });
    try api_b.normalize();

    const str_a = try api_a.itemCanonicalString(gpa, api_a.modules.items[0].items.items[0]);
    defer gpa.free(str_a);
    const str_b = try api_b.itemCanonicalString(gpa, api_b.modules.items[0].items.items[0]);
    defer gpa.free(str_b);

    try std.testing.expectEqualStrings(str_a, str_b);
}

test "every record field kind is part of the canonical form" {
    const gpa = std.testing.allocator;

    // Two records differing only in one field's kind (required vs optional,
    // design.md "Field Kinds (All-Dynamic Optional Fields)") must canonicalize
    // differently: flipping the kind is a signature change.
    var api_a = PackageApi.init(gpa);
    defer api_a.deinit();
    const a_str = try api_a.addType(.{ .named = .{ .origin = .builtin, .path = "Str", .args = &.{} } });
    const a_fields = try api_a.allocator().dupe(Field, &.{
        .{ .name = "world", .ty = a_str },
    });
    const a_rec = try api_a.addType(.{ .record = .{ .fields = a_fields, .ext = null } });
    const module_a = try api_a.addModule("M");
    try api_a.addItem(module_a, .{ .path = "M.r", .kind = .{ .value = a_rec } });
    try api_a.normalize();

    var api_b = PackageApi.init(gpa);
    defer api_b.deinit();
    const b_str = try api_b.addType(.{ .named = .{ .origin = .builtin, .path = "Str", .args = &.{} } });
    const b_fields = try api_b.allocator().dupe(Field, &.{
        .{ .name = "world", .ty = b_str, .kind = .optional },
    });
    const b_rec = try api_b.addType(.{ .record = .{ .fields = b_fields, .ext = null } });
    const module_b = try api_b.addModule("M");
    try api_b.addItem(module_b, .{ .path = "M.r", .kind = .{ .value = b_rec } });
    try api_b.normalize();

    const str_a = try api_a.itemCanonicalString(gpa, api_a.modules.items[0].items.items[0]);
    defer gpa.free(str_a);
    const str_b = try api_b.itemCanonicalString(gpa, api_b.modules.items[0].items.items[0]);
    defer gpa.free(str_b);
    try std.testing.expect(!std.mem.eql(u8, str_a, str_b));

    // And the human rendering shows the kind (`world ?: Str`).
    var rendered = std.Io.Writer.Allocating.init(gpa);
    defer rendered.deinit();
    try api_b.renderItemSignature(gpa, api_b.modules.items[0].items.items[0], &rendered.writer);
    try std.testing.expect(std.mem.find(u8, rendered.written(), "world ?: Str") != null);
}

test "default literal and generalized kind identity are canonical API data" {
    const gpa = std.testing.allocator;

    var default_ten = PackageApi.init(gpa);
    defer default_ten.deinit();
    const ten_u8 = try default_ten.addType(.{ .named = .{ .origin = .builtin, .path = "U8", .args = &.{} } });
    const ten_fields = try default_ten.allocator().dupe(Field, &.{
        .{ .name = "count", .ty = ten_u8, .kind = .{ .defaulted = "10" } },
    });
    const ten_record = try default_ten.addType(.{ .record = .{ .fields = ten_fields, .ext = null } });
    const ten_module = try default_ten.addModule("M");
    try default_ten.addItem(ten_module, .{ .path = "M.config", .kind = .{ .value = ten_record } });
    try default_ten.normalize();

    var default_twenty = PackageApi.init(gpa);
    defer default_twenty.deinit();
    const twenty_u8 = try default_twenty.addType(.{ .named = .{ .origin = .builtin, .path = "U8", .args = &.{} } });
    const twenty_fields = try default_twenty.allocator().dupe(Field, &.{
        .{ .name = "count", .ty = twenty_u8, .kind = .{ .defaulted = "20" } },
    });
    const twenty_record = try default_twenty.addType(.{ .record = .{ .fields = twenty_fields, .ext = null } });
    const twenty_module = try default_twenty.addModule("M");
    try default_twenty.addItem(twenty_module, .{ .path = "M.config", .kind = .{ .value = twenty_record } });
    try default_twenty.normalize();

    const ten_canonical = try default_ten.itemCanonicalString(gpa, default_ten.modules.items[0].items.items[0]);
    defer gpa.free(ten_canonical);
    const twenty_canonical = try default_twenty.itemCanonicalString(gpa, default_twenty.modules.items[0].items.items[0]);
    defer gpa.free(twenty_canonical);
    try std.testing.expect(!std.mem.eql(u8, ten_canonical, twenty_canonical));

    var generalized_a = PackageApi.init(gpa);
    defer generalized_a.deinit();
    const a_kind = try generalized_a.addType(.{ .variable = .{ .display_name = "presence_a" } });
    const a_payload = try generalized_a.addType(.{ .variable = .{ .display_name = "payload_a" } });
    const a_fields = try generalized_a.allocator().dupe(Field, &.{
        .{ .name = "value", .ty = a_payload, .kind = .{ .undetermined = a_kind } },
    });
    const a_record = try generalized_a.addType(.{ .record = .{ .fields = a_fields, .ext = null } });
    const a_module = try generalized_a.addModule("M");
    try generalized_a.addItem(a_module, .{ .path = "M.make", .kind = .{ .value = a_record } });
    try generalized_a.normalize();

    var generalized_b = PackageApi.init(gpa);
    defer generalized_b.deinit();
    const b_kind = try generalized_b.addType(.{ .variable = .{ .display_name = "presence_b" } });
    const b_payload = try generalized_b.addType(.{ .variable = .{ .display_name = "payload_b" } });
    const b_fields = try generalized_b.allocator().dupe(Field, &.{
        .{ .name = "value", .ty = b_payload, .kind = .{ .undetermined = b_kind } },
    });
    const b_record = try generalized_b.addType(.{ .record = .{ .fields = b_fields, .ext = null } });
    const b_module = try generalized_b.addModule("M");
    try generalized_b.addItem(b_module, .{ .path = "M.make", .kind = .{ .value = b_record } });
    try generalized_b.normalize();

    const generalized_a_canonical = try generalized_a.itemCanonicalString(gpa, generalized_a.modules.items[0].items.items[0]);
    defer gpa.free(generalized_a_canonical);
    const generalized_b_canonical = try generalized_b.itemCanonicalString(gpa, generalized_b.modules.items[0].items.items[0]);
    defer gpa.free(generalized_b_canonical);
    try std.testing.expectEqualStrings(generalized_a_canonical, generalized_b_canonical);
}

test "self-referential constraint does not loop" {
    const gpa = std.testing.allocator;

    // a where a.eq : a, a -> Bool
    var api = PackageApi.init(gpa);
    defer api.deinit();
    const bool_ty = try api.addType(.{ .named = .{ .origin = .builtin, .path = "Bool", .args = &.{} } });
    const var_id = try api.addType(.{ .variable = .{} });
    const eq_args = try api.allocator().dupe(TypeId, &.{ var_id, var_id });
    const eq_fn = try api.addType(.{ .function = .{ .effectful = false, .args = eq_args, .ret = bool_ty } });
    const constraints = try api.allocator().dupe(Constraint, &.{.{ .method = "eq", .fn_ty = eq_fn }});
    api.getType(var_id).variable.constraints = constraints;
    const module = try api.addModule("M");
    try api.addItem(module, .{ .path = "M.v", .kind = .{ .value = var_id } });
    try api.normalize();

    const str = try api.itemCanonicalString(gpa, api.modules.items[0].items.items[0]);
    defer gpa.free(str);

    try std.testing.expectEqualStrings(
        "(value (var 0 (where \"eq\" (fn (var 0) (var 0) (named builtin \"Bool\")))))",
        str,
    );
}
