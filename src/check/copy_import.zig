//! Cross-module type copying for imports.
//!
//! This module provides functionality to copy types from one module's type store
//! to another module's type store when importing. This ensures each module maintains
//! its own consistent type variable namespace while still being able to use types
//! from other modules.
//!
//! Copying a type across module envs is an identity REBASE boundary: nominal and
//! alias `origin_module` values are env-local indices into the source env's
//! module identity table, so the copy reads the 32-byte content identity hash
//! from the source table and getOrInserts it into the destination table. This is
//! the single cross-env identity resolution mechanism—no name matching.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const types_mod = @import("types");

const ModuleEnv = can.ModuleEnv;
const TypesStore = types_mod.Store;
const Var = types_mod.Var;
const Flex = types_mod.Flex;
const Rigid = types_mod.Rigid;
const StaticDispatchConstraint = types_mod.StaticDispatchConstraint;
const InterpolationPartMetadata = types_mod.InterpolationPartMetadata;
const Content = types_mod.Content;
const FlatType = types_mod.FlatType;
const Alias = types_mod.Alias;
const Func = types_mod.Func;
const Record = types_mod.Record;
const TagUnion = types_mod.TagUnion;
const RecordField = types_mod.RecordField;
const Tag = types_mod.Tag;
const NominalType = types_mod.NominalType;

/// A mapping from source type variables to destination type variables.
/// Callers may preseed exact source substitutions; copying reuses those
/// destination roots and memoizes every newly copied root in the same map.
const VarMapping = @import("collections").EpochMap(Var, Var);

/// The names a source type store refers to: its identifiers, and the content
/// identities its nominal types and aliases name their modules by.
pub const SourceNames = struct {
    idents: *const base.Ident.Store,
    identities: *const base.SerialStringInterner,
    /// One display identifier per identity.
    identity_displays: []const base.Ident.Idx,
    /// The identity of the module that owns the store.
    self_identity: @import("collections").OptionalId(base.ModuleIdentity.Idx),

    pub fn of(env: *const ModuleEnv) SourceNames {
        return .{
            .idents = env.getIdentStoreConst(),
            .identities = &env.module_identities,
            .identity_displays = env.module_identity_displays.items(),
            .self_identity = env.self_module_identity,
        };
    }

    pub fn ofView(view: can.ModuleView) SourceNames {
        return if (view.interface) |interface| .ofInterface(interface) else .of(view.env);
    }

    pub fn ofInterface(interface: *const can.ModuleInterface) SourceNames {
        return .{
            .idents = &interface.idents,
            .identities = &interface.identities,
            .identity_displays = interface.identity_displays.items(),
            .self_identity = interface.self_identity,
        };
    }

    pub fn identityHash(self: SourceNames, identity: base.ModuleIdentity.Idx) *const base.ModuleIdentity.Hash {
        const bytes = self.identities.getText(@backingInt(identity));
        std.debug.assert(bytes.len == @sizeOf(base.ModuleIdentity.Hash));
        return @ptrCast(bytes.ptr);
    }
};

/// The name tables a copy adds to as it writes types into a destination store.
pub const DestNames = struct {
    /// Allocates every table's growth.
    gpa: std.mem.Allocator,
    idents: *base.Ident.Store,
    identities: *base.SerialStringInterner,
    identity_displays: *@import("collections").SafeList(base.Ident.Idx),

    pub fn of(env: *ModuleEnv) DestNames {
        return .{
            .gpa = env.gpa,
            .idents = env.getIdentStore(),
            .identities = &env.module_identities,
            .identity_displays = &env.module_identity_displays,
        };
    }

    pub fn ofInterface(interface: *can.ModuleInterface, gpa: std.mem.Allocator) DestNames {
        return .{
            .gpa = gpa,
            .idents = &interface.idents,
            .identities = &interface.identities,
            .identity_displays = &interface.identity_displays,
        };
    }

    pub fn internIdentity(
        self: DestNames,
        hash: *const base.ModuleIdentity.Hash,
        display: base.Ident.Idx,
    ) std.mem.Allocator.Error!base.ModuleIdentity.Idx {
        try self.identity_displays.ensureUnusedCapacity(self.gpa, 1);
        const id = try self.identities.insert(self.gpa, hash);
        if (id == self.identity_displays.len()) _ = self.identity_displays.appendAssumeCapacity(display);
        std.debug.assert(self.identity_displays.len() == self.identities.count());
        return @fromBackingInt(id);
    }
};

/// Explicit source declaration identity for alias substitutions performed
/// while copying a type graph between module stores.
pub const AliasSource = struct {
    origin_module: base.ModuleIdentity.Idx,
    source_decl: u32,
};

const AliasSourceMapping = std.AutoHashMap(AliasSource, Var);

/// What a copy does with a rigid variable at the outermost rank, which no
/// scheme of the source module quantifies.
pub const UnquantifiedRigids = enum {
    /// The copy is quantified, like every other copied variable.
    quantify,
    /// The copy belongs to no scheme either, so each use of the copied scheme
    /// shares it: a variable a nested definition's annotation declares, in a
    /// requirement of the scheme enclosing the definition.
    keep,
};

/// Reusable heap buffers backing the copy's explicit worklist. A copy drains
/// every buffer back to its entry length, so nesting a nominal-declaration
/// copy inside a graph copy is safe.
const CopyScratch = struct {
    frames: std.ArrayList(Frame) = .empty,
    values: std.ArrayList(Var) = .empty,
    pending_fields: std.ArrayList(RecordField) = .empty,
    pending_tags: std.ArrayList(Tag) = .empty,
    pending_constraints: std.ArrayList(StaticDispatchConstraint) = .empty,
    pending_parts: std.ArrayList(InterpolationPartMetadata) = .empty,

    fn deinit(self: *CopyScratch, allocator: std.mem.Allocator) void {
        self.pending_parts.deinit(allocator);
        self.pending_constraints.deinit(allocator);
        self.pending_tags.deinit(allocator);
        self.pending_fields.deinit(allocator);
        self.values.deinit(allocator);
        self.frames.deinit(allocator);
    }
};

/// All state threaded through a single cross-module copy operation.
const CopyContext = struct {
    source_store: *const TypesStore,
    dest_store: *TypesStore,
    var_mapping: *VarMapping,
    alias_source_mapping: ?*const AliasSourceMapping,
    /// The destination's finished types, when copies of one share it.
    finished: ?*FinishedTypes,
    source_names: SourceNames,
    dest_names: DestNames,
    allocator: std.mem.Allocator,
    unquantified_rigids: UnquantifiedRigids,
    scratch: CopyScratch = .{},

    fn deinit(self: *CopyContext) void {
        self.scratch.deinit(self.allocator);
    }

    fn sourceIdents(self: *const CopyContext) *const base.Ident.Store {
        return self.source_names.idents;
    }

    fn copyIdent(self: *const CopyContext, source_ident: base.Ident.Idx) std.mem.Allocator.Error!base.Ident.Idx {
        const text = self.sourceIdents().getText(source_ident);
        const source_ident_value = base.Ident.for_text(text);
        const dest_idents = self.dest_names.idents;
        if (dest_idents.lookup(source_ident_value)) |existing| return existing;
        return try dest_idents.insert(self.dest_names.gpa, source_ident_value);
    }

    /// Rebase an env-local module identity index from the source env's
    /// identity table into the destination env's table via the 32-byte
    /// content identity hash.
    fn copyOriginModule(self: *const CopyContext, source_origin: base.ModuleIdentity.Idx) std.mem.Allocator.Error!base.ModuleIdentity.Idx {
        const hash = self.source_names.identityHash(source_origin);
        if (self.dest_names.identities.lookup(hash)) |existing| return @fromBackingInt(existing);
        const source_display = self.source_names.identity_displays[@backingInt(source_origin)];
        const display = if (source_display.isNone())
            base.Ident.Idx.NONE
        else
            try self.copyIdent(source_display);
        return try self.dest_names.internIdentity(hash, display);
    }
};

/// State shared by every frame that owns a destination placeholder: the var to
/// fill once its children are copied, and the descriptor flag carried over
/// from the source var.
const Fill = struct {
    /// The representative of the class being copied.
    source: Var,
    placeholder: Var,
    rank: types_mod.Rank,
    nominal_backing_structure: bool,
    /// A tag row a host-boundary annotation wrote is the same host row in
    /// every module that imports it (design.md "Row Joins").
    host_fixed_row: bool,
    /// An uncommitted record tail, and the marks of a copy of one and of an
    /// annotated tag union, describe the type in every module (design.md
    /// "Uncommitted Record Tails").
    uncommitted_record_tail: bool,
    uncommitted_copy: bool,
    record_pattern_tail: bool,
    compared_plain: bool,
    annotation_tag_union: bool,
    uncommitted_tag_tail: bool,
    requires_tag_row: bool,
    requires_record_row: bool,
    /// The tags a non-exhaustive declaration does not list yet are missing
    /// from a row in every module (design.md "Non-Exhaustive Nominal Tag
    /// Unions").
    unlisted_tags_tail: bool,

    /// Whether the class still records a decision a use of its type can make.
    fn isUndecided(self: Fill) bool {
        return self.uncommitted_record_tail or self.uncommitted_copy or self.record_pattern_tail or
            self.compared_plain or self.uncommitted_tag_tail or self.requires_tag_row or
            self.requires_record_row or self.unlisted_tags_tail;
    }
};

/// The finished types of a destination store, so copies of one type share it
/// (design.md "Publishing An Interface Early").
///
/// A finished type reaches no variable, no error, no undecided effect and no
/// row a use can still decide, so nothing can change it and equal ones are
/// interchangeable. Only a type with parts is shared. A row's end, a function
/// and a type that is just a name each stay the class they are in the source:
/// a relation can mark or reject such a class, which says something about the
/// positions that share it only.
pub const FinishedTypes = struct {
    /// The shape number of each finished variable: equal exactly when their
    /// types are.
    shapes: std.AutoHashMapUnmanaged(Var, u32) = .empty,
    /// Each shape by its description.
    by_description: std.HashMapUnmanaged(Description, Shape, DescriptionContext, std.hash_map.default_max_load_percentage) = .empty,
    /// The descriptions of every shape, then the one being written.
    descriptions: std.ArrayList(u32) = .empty,
    gpa: std.mem.Allocator,

    /// Where a description lies in `descriptions`.
    const Description = struct { start: u32, len: u32 };

    const DescriptionContext = struct {
        words: []const u32,

        fn of(self: DescriptionContext, description: Description) []const u32 {
            return self.words[description.start..][0..description.len];
        }

        pub fn hash(self: DescriptionContext, description: Description) u64 {
            return std.hash.Wyhash.hash(0, @ptrCast(self.of(description)));
        }

        pub fn eql(self: DescriptionContext, a: Description, b: Description) bool {
            if (a.len != b.len) return false;
            for (self.of(a), self.of(b)) |left, right| if (left != right) return false;
            return true;
        }
    };

    const Shape = struct {
        number: u32,
        first: Var,
        /// Whether copies of the type share its first one.
        shared: bool,
    };

    pub fn init(gpa: std.mem.Allocator) FinishedTypes {
        return .{ .gpa = gpa };
    }

    pub fn deinit(self: *FinishedTypes) void {
        self.shapes.deinit(self.gpa);
        self.by_description.deinit(self.gpa);
        self.descriptions.deinit(self.gpa);
    }

    /// Record that `fill`'s placeholder is about to hold `content`. Returns
    /// the variable already holding the same type, when copies share it.
    fn record(self: *FinishedTypes, store: *const TypesStore, fill: Fill, content: Content) std.mem.Allocator.Error!?Var {
        const start = self.descriptions.items.len;
        var described = false;
        defer if (!described) self.descriptions.shrinkRetainingCapacity(start);
        const shared = (try self.describe(store, fill, content)) orelse return null;
        try self.shapes.ensureUnusedCapacity(self.gpa, 1);
        const description = Description{ .start = @intCast(start), .len = @intCast(self.descriptions.items.len - start) };
        const entry = try self.by_description.getOrPutContext(self.gpa, description, .{ .words = self.descriptions.items });
        if (!entry.found_existing) {
            described = true;
            entry.value_ptr.* = .{ .number = self.by_description.count(), .first = fill.placeholder, .shared = shared };
        } else if (entry.value_ptr.shared) return entry.value_ptr.first;
        self.shapes.putAssumeCapacity(fill.placeholder, entry.value_ptr.number);
        return null;
    }

    /// Append a finished type's description to `descriptions`, naming its parts by shape
    /// number, and return whether copies share it. Null when it is not
    /// finished.
    fn describe(self: *FinishedTypes, store: *const TypesStore, fill: Fill, content: Content) std.mem.Allocator.Error!?bool {
        if (fill.isUndecided()) return null;
        const flags = @as(u32, @intFromBool(fill.nominal_backing_structure)) |
            @as(u32, @intFromBool(fill.host_fixed_row)) << 1 |
            @as(u32, @intFromBool(fill.annotation_tag_union)) << 2;
        try self.words(&.{ @backingInt(std.meta.activeTag(content)), flags });
        switch (content) {
            .flex, .rigid, .err => return null,
            .field_presence => |presence| {
                try self.words(&.{@backingInt(std.meta.activeTag(presence))});
                switch (presence) {
                    .required, .optional => {},
                    .defaulted => |id| try self.words(&.{ @backingInt(id.origin_module), @bitCast(id.expr_node) }),
                }
                return false;
            },
            .alias => |alias| {
                const args = store.sliceAliasAllArgs(alias);
                try self.words(&.{ @bitCast(alias.ident.ident_idx), @backingInt(alias.origin_module), @bitCast(alias.source_decl), alias.source_arg_count, @intCast(args.len) });
                if (!try self.parts(args)) return null;
                const backing = store.getAliasBackingVar(alias);
                if (!try self.parts(&.{backing})) return null;
                return sharesCopies(store, backing);
            },
            .structure => |flat| {
                try self.words(&.{@backingInt(std.meta.activeTag(flat))});
                switch (flat) {
                    .empty_record, .empty_tag_union => return false,
                    .fn_unbound => return null,
                    .fn_pure, .fn_effectful => |func| {
                        if (func.effect_deps.len() != 0) return null;
                        const args = store.sliceVars(func.args);
                        try self.words(&.{@intCast(args.len)});
                        return if (try self.parts(args) and try self.parts(&.{func.ret})) false else null;
                    },
                    .tuple => |tuple| return if (try self.parts(store.sliceVars(tuple.elems))) true else null,
                    .nominal_type => |nominal| {
                        const args = store.sliceNominalArgs(nominal);
                        try self.words(&.{ @bitCast(nominal.ident.ident_idx), @backingInt(nominal.origin_module), @bitCast(nominal.source) });
                        return if (try self.parts(args)) args.len != 0 else null;
                    },
                    .record => |record_type| {
                        for (0..record_type.fields.len()) |index| {
                            const field = store.record_fields.get(@fromBackingInt(@intCast(@backingInt(record_type.fields.start) + index)));
                            const presence = field.presence.presenceVar();
                            try self.words(&.{ @bitCast(field.name), @intFromBool(presence != null) });
                            if (!try self.parts(&.{field.presence.typeVar()})) return null;
                            if (presence) |presence_var| if (!try self.parts(&.{presence_var})) return null;
                        }
                        return if (try self.parts(&.{record_type.ext})) true else null;
                    },
                    .tag_union => |tag_union| {
                        for (0..tag_union.tags.len()) |index| {
                            const tag = store.tags.get(@fromBackingInt(@intCast(@backingInt(tag_union.tags.start) + index)));
                            try self.words(&.{ @bitCast(tag.name), @intCast(tag.args.len()) });
                            if (!try self.parts(store.sliceVars(tag.args))) return null;
                        }
                        return if (try self.parts(&.{tag_union.ext})) true else null;
                    },
                }
            },
        }
    }

    /// Whether an alias of `backing`, a finished type, is shared: when what it
    /// names is.
    fn sharesCopies(store: *const TypesStore, backing: Var) bool {
        var current = backing;
        while (true) switch (store.resolveVar(current).desc.content) {
            .alias => |alias| current = store.getAliasBackingVar(alias),
            .structure => |flat| return switch (flat) {
                .record, .tag_union, .tuple => true,
                .nominal_type => |nominal| store.sliceNominalArgs(nominal).len != 0,
                .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .empty_tag_union => false,
            },
            .flex, .rigid, .field_presence, .err => base.invariant("a finished alias names a type", .{}),
        };
    }

    fn words(self: *FinishedTypes, values: []const u32) std.mem.Allocator.Error!void {
        try self.descriptions.appendSlice(self.gpa, values);
    }

    /// Append each part's shape number. False when one is not finished.
    fn parts(self: *FinishedTypes, vars: []const Var) std.mem.Allocator.Error!bool {
        for (vars) |part| try self.words(&.{self.shapes.get(part) orelse return false});
        return true;
    }
};

const IdentityResult = enum { flex, rigid };

const FuncKind = enum { pure, effectful, unbound };
const FieldAxis = enum { type_var, presence_var };

/// One suspended step of the cross-module copy. Every frame that mints a
/// placeholder has already registered it in `var_mapping`, so a child that
/// re-reaches the frame's source var resolves to the placeholder instead of
/// descending again—the same cycle termination the recursion used.
///
/// Source runs are held as slices: the copy only ever writes to the
/// destination store, so a source run stays valid across the children that
/// suspend the frame holding it.
const Frame = union(enum) {
    alias_substitution: AliasSubstitutionFrame,
    identity: IdentityFrame,
    alias: AliasFrame,
    tuple: TupleFrame,
    nominal: NominalFrame,
    nominal_decl: NominalDeclFrame,
    func: FuncFrame,
    record: RecordFrame,
    tag_union: TagUnionFrame,
};

/// An alias replaced wholesale by an explicit destination root still copies
/// its children, because they are independently recorded platform identity
/// slots; their copies are discarded here.
const AliasSubstitutionFrame = struct {
    dest_var: Var,
    backing: Var,
    args: []const Var,
    idx: u32 = 0,
    values_base: u32,
    stage: enum { backing, args } = .backing,
};

/// A flex or rigid var, copying its static-dispatch constraint list one
/// constraint at a time.
const IdentityFrame = struct {
    fill: Fill,
    result: IdentityResult,
    name: ?base.Ident.Idx,
    source_constraints: []const StaticDispatchConstraint,
    idx: u32 = 0,
    /// Base of this frame's collected constraints in `pending_constraints`.
    cons_base: u32,
    /// Base of the current constraint's collected parts in `pending_parts`.
    parts_base: u32 = 0,
    part_idx: u32 = 0,
    pending: StaticDispatchConstraint = undefined,
    stage: enum { head, await_fn, await_value, parts, await_part, await_item, finish_constraint, finish } = .head,
};

const AliasFrame = struct {
    fill: Fill,
    source: Alias,
    translated_ident: base.Ident.Idx,
    backing: Var,
    args: []const Var,
    idx: u32 = 0,
    values_base: u32,
    stage: enum { backing, args } = .backing,
};

const TupleFrame = struct {
    fill: Fill,
    elems: []const Var,
    idx: u32 = 0,
    values_base: u32,
};

const NominalFrame = struct {
    fill: Fill,
    source: NominalType,
    translated_ident: base.Ident.Idx,
    translated_origin: base.ModuleIdentity.Idx,
    args: []const Var,
    idx: u32 = 0,
    values_base: u32,
    stage: enum { decl, args } = .decl,
};

/// One declaration-table entry crossing the boundary. This frame fills no
/// placeholder and leaves no value behind: it exists purely to copy the
/// entry's formals and backing template onto the reserved entry.
const NominalDeclFrame = struct {
    reserved_idx: types_mod.NominalDecl.Idx,
    formals: []const Var,
    backing: Var,
    idx: u32 = 0,
    values_base: u32,
    formals_range: Var.SafeList.Range = Var.SafeList.Range.empty(),
    stage: enum { formals, backing, finish } = .formals,
};

const FuncFrame = struct {
    fill: Fill,
    kind: FuncKind,
    args: []const Var,
    ret: Var,
    effect_deps: []const Var,
    idx: u32 = 0,
    values_base: u32,
    stage: enum { args, ret, effect_deps } = .args,
};

/// A record row. Field names are translated as each field is reached, keeping
/// destination identifier interning in the recursion's order; the copied field
/// vars land on the value stack and are zipped back onto the collected names.
const RecordFrame = struct {
    fill: Fill,
    source_fields: RecordField.SafeMultiList.Range,
    ext: Var,
    idx: u32 = 0,
    axis: FieldAxis = .type_var,
    fields_base: u32,
    values_base: u32,
    fields_range: RecordField.SafeMultiList.Range = undefined,
    stage: enum { fields, await_ext } = .fields,
};

const TagUnionFrame = struct {
    fill: Fill,
    source_tags: Tag.SafeMultiList.Range,
    ext: Var,
    tag_idx: u32 = 0,
    arg_idx: u32 = 0,
    /// Base of the current tag's copied payload vars in the value stack.
    values_base: u32,
    /// Base of this frame's collected tags in `pending_tags`.
    tags_base: u32,
    tags_range: Tag.SafeMultiList.Range = undefined,
    stage: enum { tag_head, tag_args, tags_done, await_ext } = .tag_head,
};

/// Copy a type from one module's type store to another module's type store.
/// Unmapped source roots receive fresh destination variables. Roots already in
/// `var_mapping` are exact substitutions and are reused without copying. When
/// `alias_source_mapping` is present, every alias carrying a matching explicit
/// declaration identity resolves directly to that destination root. When
/// `finished` is present, equal finished types share one copy.
///
/// Imported identifiers are interned directly into the destination module's
/// authoritative identifier store so all copied types in that module reference
/// one consistent `Ident.Store`; imported module identities are rebased into
/// the destination module's identity table the same way.
///
/// The graph copy runs on an explicit heap worklist, so copy depth is bounded
/// only by available memory, never by the native stack.
pub fn copyVar(
    source_store: *const TypesStore,
    dest_store: *TypesStore,
    source_var: Var,
    var_mapping: *VarMapping,
    alias_source_mapping: ?*const AliasSourceMapping,
    finished: ?*FinishedTypes,
    source_names: SourceNames,
    dest_names: DestNames,
    allocator: std.mem.Allocator,
    unquantified_rigids: UnquantifiedRigids,
) std.mem.Allocator.Error!Var {
    var ctx = CopyContext{
        .source_store = source_store,
        .dest_store = dest_store,
        .var_mapping = var_mapping,
        .alias_source_mapping = alias_source_mapping,
        .finished = finished,
        .source_names = source_names,
        .dest_names = dest_names,
        .allocator = allocator,
        .unquantified_rigids = unquantified_rigids,
    };
    defer ctx.deinit();
    return copyVarCtx(&ctx, source_var);
}

fn copyVarCtx(ctx: *CopyContext, source_var: Var) std.mem.Allocator.Error!Var {
    const frames_base = ctx.scratch.frames.items.len;
    const values_base = ctx.scratch.values.items.len;
    if (!try request(ctx, source_var)) {
        try drive(ctx, frames_base);
    }
    std.debug.assert(ctx.scratch.values.items.len == values_base + 1);
    return ctx.scratch.values.pop().?;
}

/// Run every frame above `frames_base` to completion.
fn drive(ctx: *CopyContext, frames_base: usize) std.mem.Allocator.Error!void {
    const machine = &ctx.scratch;
    while (machine.frames.items.len > frames_base) {
        const top = &machine.frames.items[machine.frames.items.len - 1];
        // A step either suspends after requesting exactly one child (having
        // already written its own resume state), or finishes without
        // requesting anything—so popping on finish always removes the frame
        // the step ran for.
        const finished = switch (top.*) {
            .alias_substitution => |*frame| try stepAliasSubstitution(ctx, frame),
            .identity => |*frame| try stepIdentity(ctx, frame),
            .alias => |*frame| try stepAlias(ctx, frame),
            .tuple => |*frame| try stepTuple(ctx, frame),
            .nominal => |*frame| try stepNominal(ctx, frame),
            .nominal_decl => |*frame| try stepNominalDecl(ctx, frame),
            .func => |*frame| try stepFunc(ctx, frame),
            .record => |*frame| try stepRecord(ctx, frame),
            .tag_union => |*frame| try stepTagUnion(ctx, frame),
        };
        if (finished) {
            machine.frames.items.len -= 1;
        }
    }
}

/// Copy the head of one source var: reuse an existing mapping, and otherwise
/// mint + register the placeholder and either fill it immediately (contents
/// with no children) or push the frame that will fill it. Returns true when
/// the result var is already on the value stack; false when a frame was
/// pushed.
fn request(ctx: *CopyContext, source_var: Var) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    const resolved = ctx.source_store.resolveVar(source_var);

    if (ctx.var_mapping.get(resolved.var_)) |dest_var| {
        try machine.values.append(ctx.allocator, dest_var);
        return true;
    }

    if (resolved.desc.content == .alias) {
        const source_alias = resolved.desc.content.alias;
        if (source_alias.source_decl.toOptional()) |source_decl| {
            const alias_source = AliasSource{
                .origin_module = source_alias.origin_module,
                .source_decl = source_decl,
            };
            if (if (ctx.alias_source_mapping) |mapping| mapping.get(alias_source) else null) |dest_var| {
                // Memoize before visiting children so recursive source graphs
                // terminate. The replacement drops the source alias payload,
                // but its children must still be copied/memoized because they
                // are independently recorded platform identity slots.
                try ctx.var_mapping.put(resolved.var_, dest_var);
                try machine.frames.append(ctx.allocator, .{ .alias_substitution = .{
                    .dest_var = dest_var,
                    .backing = ctx.source_store.getAliasBackingVar(source_alias),
                    .args = ctx.source_store.sliceAliasArgs(source_alias),
                    .values_base = @intCast(machine.values.items.len),
                } });
                return false;
            }
        }
    }

    const placeholder_var = try ctx.dest_store.fresh();
    try ctx.var_mapping.put(resolved.var_, placeholder_var);

    const fill = Fill{
        .source = resolved.var_,
        .placeholder = placeholder_var,
        .rank = switch (ctx.unquantified_rigids) {
            .quantify => .generalized,
            .keep => if (resolved.desc.content == .rigid and resolved.desc.rank == .outermost) .outermost else .generalized,
        },
        .nominal_backing_structure = resolved.desc.flags.nominal_backing_structure,
        .host_fixed_row = resolved.desc.flags.host_fixed_row,
        .uncommitted_record_tail = resolved.desc.flags.uncommitted_record_tail,
        .uncommitted_copy = resolved.desc.flags.uncommitted_copy,
        .record_pattern_tail = resolved.desc.flags.record_pattern_tail,
        .compared_plain = resolved.desc.flags.compared_plain,
        .annotation_tag_union = resolved.desc.flags.annotation_tag_union,
        .uncommitted_tag_tail = resolved.desc.flags.uncommitted_tag_tail,
        .requires_tag_row = resolved.desc.flags.requires_tag_row,
        .requires_record_row = resolved.desc.flags.requires_record_row,
        .unlisted_tags_tail = ctx.source_store.isUnlistedTagsTail(source_var),
    };

    // NOTE: a copied var whose content is a flex carrying a literal-conversion
    // constraint is an open literal in the destination module. Registering it on
    // the checker's open-literal worklist is the CALLER's job (see `Check.copyVar`,
    // which post-processes the destination store's allocation range)—this
    // module only copies type data between stores.
    return try pushContent(ctx, fill, resolved.desc.content);
}

/// Push the frame that copies `content`'s children, or fill the placeholder
/// outright when it has none. Returns true when the placeholder is already on
/// the value stack.
fn pushContent(ctx: *CopyContext, fill: Fill, content: Content) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    switch (content) {
        .err => {
            try finishFrame(ctx, fill, Content.err);
            return true;
        },
        .flex => |flex| {
            const translated_name = if (flex.name) |name_ident|
                try ctx.copyIdent(name_ident)
            else
                null;
            return try pushIdentity(ctx, fill, .flex, translated_name, flex.constraints);
        },
        .rigid => |rigid| {
            const translated_name = try ctx.copyIdent(rigid.name);
            return try pushIdentity(ctx, fill, .rigid, translated_name, rigid.constraints);
        },
        .alias => |alias| {
            const translated_ident = try ctx.copyIdent(alias.ident.ident_idx);
            try machine.frames.append(ctx.allocator, .{ .alias = .{
                .fill = fill,
                .source = alias,
                .translated_ident = translated_ident,
                .backing = ctx.source_store.getAliasBackingVar(alias),
                .args = ctx.source_store.sliceAliasAllArgs(alias),
                .values_base = @intCast(machine.values.items.len),
            } });
            return false;
        },
        .field_presence => |field_presence| {
            const copied_presence = switch (field_presence) {
                .required, .optional => field_presence,
                .defaulted => |id| types_mod.FieldPresence{ .defaulted = .{
                    .origin_module = try ctx.copyOriginModule(id.origin_module),
                    .expr_node = id.expr_node,
                } },
            };
            try finishFrame(ctx, fill, .{ .field_presence = copied_presence });
            return true;
        },
        .structure => |flat_type| switch (flat_type) {
            .empty_record => {
                try finishFrame(ctx, fill, Content{ .structure = FlatType.empty_record });
                return true;
            },
            .empty_tag_union => {
                try finishFrame(ctx, fill, Content{ .structure = FlatType.empty_tag_union });
                return true;
            },
            .tuple => |tuple| {
                try machine.frames.append(ctx.allocator, .{ .tuple = .{
                    .fill = fill,
                    .elems = ctx.source_store.sliceVars(tuple.elems),
                    .values_base = @intCast(machine.values.items.len),
                } });
                return false;
            },
            .nominal_type => |nominal| {
                const translated_ident = try ctx.copyIdent(nominal.ident.ident_idx);
                const translated_origin = try ctx.copyOriginModule(nominal.origin_module);
                try machine.frames.append(ctx.allocator, .{ .nominal = .{
                    .fill = fill,
                    .source = nominal,
                    .translated_ident = translated_ident,
                    .translated_origin = translated_origin,
                    .args = ctx.source_store.sliceNominalArgs(nominal),
                    .values_base = @intCast(machine.values.items.len),
                } });
                return false;
            },
            .fn_pure => |func| return try pushFunc(ctx, fill, .pure, func),
            .fn_effectful => |func| return try pushFunc(ctx, fill, .effectful, func),
            .fn_unbound => |func| return try pushFunc(ctx, fill, .unbound, func),
            .record => |record| {
                try machine.frames.append(ctx.allocator, .{ .record = .{
                    .fill = fill,
                    .source_fields = record.fields,
                    .ext = record.ext,
                    .fields_base = @intCast(machine.pending_fields.items.len),
                    .values_base = @intCast(machine.values.items.len),
                } });
                return false;
            },
            .tag_union => |tag_union| {
                try machine.frames.append(ctx.allocator, .{ .tag_union = .{
                    .fill = fill,
                    .source_tags = tag_union.tags,
                    .ext = tag_union.ext,
                    .values_base = @intCast(machine.values.items.len),
                    .tags_base = @intCast(machine.pending_tags.items.len),
                } });
                return false;
            },
        },
    }
}

fn pushIdentity(
    ctx: *CopyContext,
    fill: Fill,
    result: IdentityResult,
    name: ?base.Ident.Idx,
    constraints: StaticDispatchConstraint.SafeList.Range,
) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    if (constraints.len() == 0) {
        const empty = StaticDispatchConstraint.SafeList.Range.empty();
        const content: Content = switch (result) {
            .flex => Content{ .flex = Flex{ .name = name, .constraints = empty } },
            .rigid => Content{ .rigid = Rigid{ .name = name.?, .constraints = empty } },
        };
        try finishFrame(ctx, fill, content);
        return true;
    }
    try machine.frames.append(ctx.allocator, .{ .identity = .{
        .fill = fill,
        .result = result,
        .name = name,
        .source_constraints = ctx.source_store.sliceStaticDispatchConstraints(constraints),
        .cons_base = @intCast(machine.pending_constraints.items.len),
    } });
    return false;
}

fn pushFunc(
    ctx: *CopyContext,
    fill: Fill,
    kind: FuncKind,
    func: Func,
) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    try machine.frames.append(ctx.allocator, .{ .func = .{
        .fill = fill,
        .kind = kind,
        .args = ctx.source_store.sliceVars(func.args),
        .ret = func.ret,
        .effect_deps = ctx.source_store.sliceVars(func.effect_deps),
        .values_base = @intCast(machine.values.items.len),
    } });
    return false;
}

fn finishFrame(ctx: *CopyContext, fill: Fill, content: Content) std.mem.Allocator.Error!void {
    if (ctx.finished) |finished| if (try finished.record(ctx.dest_store, fill, content)) |existing| {
        // Every part is finished, so none of them names the placeholder.
        try ctx.var_mapping.put(fill.source, existing);
        try ctx.scratch.values.append(ctx.allocator, existing);
        return;
    };
    try ctx.dest_store.dangerousSetVarDesc(fill.placeholder, .{
        .content = content,
        .rank = fill.rank,
        .flags = .{
            .nominal_backing_structure = fill.nominal_backing_structure,
            .host_fixed_row = fill.host_fixed_row,
            .uncommitted_record_tail = fill.uncommitted_record_tail,
            .uncommitted_copy = fill.uncommitted_copy,
            .record_pattern_tail = fill.record_pattern_tail,
            .compared_plain = fill.compared_plain,
            .annotation_tag_union = fill.annotation_tag_union,
            .uncommitted_tag_tail = fill.uncommitted_tag_tail,
            .requires_tag_row = fill.requires_tag_row,
            .requires_record_row = fill.requires_record_row,
        },
    });
    if (fill.unlisted_tags_tail) try ctx.dest_store.markUnlistedTagsTail(fill.placeholder);
    try ctx.scratch.values.append(ctx.allocator, fill.placeholder);
}

fn stepAliasSubstitution(ctx: *CopyContext, frame: *AliasSubstitutionFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .backing => {
                frame.stage = .args;
                if (!try request(ctx, frame.backing)) return false;
            },
            .args => {
                if (frame.idx < frame.args.len) {
                    const arg_var = frame.args[frame.idx];
                    frame.idx += 1;
                    if (!try request(ctx, arg_var)) return false;
                    continue;
                }
                machine.values.items.len = frame.values_base;
                try machine.values.append(ctx.allocator, frame.dest_var);
                return true;
            },
        }
    }
}

fn stepIdentity(ctx: *CopyContext, frame: *IdentityFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .head => {
                if (frame.idx == frame.source_constraints.len) {
                    frame.stage = .finish;
                    continue;
                }
                const source_constraint = frame.source_constraints[frame.idx];
                frame.pending = source_constraint;
                frame.pending.fn_name = try ctx.copyIdent(source_constraint.fn_name);
                // Pool indexes name the source store's entries; the copy
                // re-pools its own.
                frame.pending.extra = .ofNumeral(.none);
                frame.stage = .await_fn;
                if (!try request(ctx, source_constraint.fn_var)) return false;
            },
            .await_fn => {
                frame.pending.fn_var = machine.values.pop().?;
                if (frame.source_constraints[frame.idx].openRowValue()) |value| {
                    frame.stage = .await_value;
                    if (!try request(ctx, value)) return false;
                    continue;
                }
                if (frame.source_constraints[frame.idx].interpolationIdx() == .none) {
                    frame.stage = .finish_constraint;
                    continue;
                }
                frame.parts_base = @intCast(machine.pending_parts.items.len);
                frame.part_idx = 0;
                frame.stage = .parts;
            },
            .await_value => {
                frame.pending.extra = .ofOpenRowValue(machine.values.pop().?);
                frame.stage = .finish_constraint;
            },
            .parts => {
                const metadata = ctx.source_store.getInterpolationMetadata(frame.source_constraints[frame.idx].interpolationIdx());
                const source_parts = ctx.source_store.sliceInterpolationParts(metadata.interpolated_parts);
                if (frame.part_idx < source_parts.len) {
                    frame.stage = .await_part;
                    if (!try request(ctx, source_parts[frame.part_idx].var_)) return false;
                    continue;
                }
                frame.stage = .await_item;
                if (!try request(ctx, metadata.item_var)) return false;
            },
            .await_part => {
                const source_parts = ctx.source_store.sliceInterpolationParts(
                    ctx.source_store.getInterpolationMetadata(frame.source_constraints[frame.idx].interpolationIdx()).interpolated_parts,
                );
                try machine.pending_parts.append(ctx.allocator, .{
                    .var_ = machine.values.pop().?,
                    .region = source_parts[frame.part_idx].region,
                });
                frame.part_idx += 1;
                frame.stage = .parts;
            },
            .await_item => {
                const dest_item_var = machine.values.pop().?;
                const dest_parts_range = try ctx.dest_store.appendInterpolationParts(
                    machine.pending_parts.items[frame.parts_base..],
                );
                machine.pending_parts.items.len = frame.parts_base;
                frame.pending.extra = .ofInterpolation(try ctx.dest_store.appendInterpolationMetadata(.{
                    .expr_region = ctx.source_store.getInterpolationMetadata(frame.source_constraints[frame.idx].interpolationIdx()).expr_region,
                    .item_var = dest_item_var,
                    .interpolated_parts = dest_parts_range,
                    .regions = .imported,
                }));
                frame.stage = .finish_constraint;
            },
            .finish_constraint => {
                if (ctx.source_store.constraintNumeralInfo(frame.source_constraints[frame.idx])) |info| {
                    frame.pending.extra = .ofNumeral(try ctx.dest_store.appendNumeralInfo(info));
                }
                // A copy of a derived `map`/`map!` relation's callable joins
                // the relation.
                if (ctx.source_store.derivedMapPlan(frame.source_constraints[frame.idx].fn_var)) |plan| {
                    try ctx.dest_store.setDerivedMapPlan(frame.pending.fn_var, .{
                        .tag_name = try ctx.copyIdent(plan.tag_name),
                        .payload_index = plan.payload_index,
                    });
                }
                // The introducing expression is module-scoped: its index refers to the
                // SOURCE module's CIR and is meaningless here. Clear it on the boundary
                // crossing so a consumer never dereferences a foreign expression index
                // against the destination module.
                frame.pending.provenance = .{};
                try machine.pending_constraints.append(ctx.allocator, frame.pending);
                frame.idx += 1;
                frame.stage = .head;
            },
            .finish => {
                const dest_range = try ctx.dest_store.appendStaticDispatchConstraints(
                    machine.pending_constraints.items[frame.cons_base..],
                );
                machine.pending_constraints.items.len = frame.cons_base;
                const content: Content = switch (frame.result) {
                    .flex => Content{ .flex = Flex{ .name = frame.name, .constraints = dest_range } },
                    .rigid => Content{ .rigid = Rigid{ .name = frame.name.?, .constraints = dest_range } },
                };
                try finishFrame(ctx, frame.fill, content);
                return true;
            },
        }
    }
}

fn stepAlias(ctx: *CopyContext, frame: *AliasFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .backing => {
                frame.stage = .args;
                if (!try request(ctx, frame.backing)) return false;
            },
            .args => {
                if (frame.idx < frame.args.len) {
                    const arg_var = frame.args[frame.idx];
                    frame.idx += 1;
                    if (!try request(ctx, arg_var)) return false;
                    continue;
                }
                // The backing copy leads the run, matching the alias layout's
                // backing-then-args ordering.
                const translated_origin = try ctx.copyOriginModule(frame.source.origin_module);
                const copied_vars = machine.values.items[frame.values_base..];
                const content = try ctx.dest_store.mkAliasWithPackedSourceDecl(
                    types_mod.TypeIdent{ .ident_idx = frame.translated_ident },
                    copied_vars[0],
                    copied_vars[1..],
                    frame.source.source_arg_count,
                    translated_origin,
                    frame.source.source_decl,
                );
                machine.values.items.len = frame.values_base;
                try finishFrame(ctx, frame.fill, content);
                return true;
            },
        }
    }
}

fn stepTuple(ctx: *CopyContext, frame: *TupleFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        if (frame.idx < frame.elems.len) {
            const elem_var = frame.elems[frame.idx];
            frame.idx += 1;
            if (!try request(ctx, elem_var)) return false;
            continue;
        }
        const dest_range = try ctx.dest_store.appendVars(machine.values.items[frame.values_base..]);
        machine.values.items.len = frame.values_base;
        try finishFrame(ctx, frame.fill, Content{ .structure = FlatType{ .tuple = types_mod.Tuple{ .elems = dest_range } } });
        return true;
    }
}

fn stepNominal(ctx: *CopyContext, frame: *NominalFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .decl => {
                frame.stage = .args;
                if (!try ensureNominalDeclCopied(ctx, frame.source, frame.translated_origin)) return false;
            },
            .args => {
                if (frame.idx < frame.args.len) {
                    const arg_var = frame.args[frame.idx];
                    frame.idx += 1;
                    if (!try request(ctx, arg_var)) return false;
                    continue;
                }
                const dest_args_range = try ctx.dest_store.appendVars(machine.values.items[frame.values_base..]);
                machine.values.items.len = frame.values_base;
                try finishFrame(ctx, frame.fill, Content{ .structure = FlatType{ .nominal_type = NominalType{
                    .ident = types_mod.TypeIdent{ .ident_idx = frame.translated_ident },
                    .args = dest_args_range,
                    .origin_module = frame.translated_origin,
                    .source = frame.source.source,
                } } });
                return true;
            },
        }
    }
}

fn stepNominalDecl(ctx: *CopyContext, frame: *NominalDeclFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .formals => {
                if (frame.idx < frame.formals.len) {
                    const formal_var = frame.formals[frame.idx];
                    frame.idx += 1;
                    if (!try request(ctx, formal_var)) return false;
                    continue;
                }
                frame.formals_range = try ctx.dest_store.appendVars(machine.values.items[frame.values_base..]);
                machine.values.items.len = frame.values_base;
                frame.stage = .backing;
            },
            .backing => {
                frame.stage = .finish;
                if (!try request(ctx, frame.backing)) return false;
            },
            .finish => {
                const dest_backing = machine.values.pop().?;
                var dest_entry = ctx.dest_store.getNominalDecl(frame.reserved_idx);
                dest_entry.formals = frame.formals_range;
                dest_entry.backing = dest_backing;
                ctx.dest_store.setNominalDecl(frame.reserved_idx, dest_entry);
                return true;
            },
        }
    }
}

fn stepFunc(ctx: *CopyContext, frame: *FuncFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .args => {
                if (frame.idx < frame.args.len) {
                    const arg_var = frame.args[frame.idx];
                    frame.idx += 1;
                    if (!try request(ctx, arg_var)) return false;
                    continue;
                }
                frame.idx = 0;
                frame.stage = .ret;
            },
            .ret => {
                frame.stage = .effect_deps;
                if (!try request(ctx, frame.ret)) return false;
            },
            .effect_deps => {
                if (frame.idx < frame.effect_deps.len) {
                    const effect_dep = frame.effect_deps[frame.idx];
                    frame.idx += 1;
                    if (!try request(ctx, effect_dep)) return false;
                    continue;
                }
                // The value run holds the copied args, then the copied return
                // type, then the copied effect dependencies.
                const values = machine.values.items;
                const args_end = frame.values_base + frame.args.len;
                const dest_args_range = try ctx.dest_store.appendVars(values[frame.values_base..args_end]);
                const dest_ret = values[args_end];
                const dest_effect_deps_range = try ctx.dest_store.appendVars(values[args_end + 1 ..]);
                machine.values.items.len = frame.values_base;
                const dest_func = Func{
                    .args = dest_args_range,
                    .ret = dest_ret,
                    .effect_deps = dest_effect_deps_range,
                };
                const content: Content = switch (frame.kind) {
                    .pure => Content{ .structure = FlatType{ .fn_pure = dest_func } },
                    .effectful => Content{ .structure = FlatType{ .fn_effectful = dest_func } },
                    .unbound => Content{ .structure = FlatType{ .fn_unbound = dest_func } },
                };
                try finishFrame(ctx, frame.fill, content);
                return true;
            },
        }
    }
}

/// Zip the copied field types back onto the names collected for this row and
/// append the finished run to the destination store.
fn finishRecordFields(
    ctx: *CopyContext,
    source_fields: RecordField.SafeMultiList.Range,
    fields_base: u32,
    values_base: u32,
) std.mem.Allocator.Error!RecordField.SafeMultiList.Range {
    const machine = &ctx.scratch;
    const fields = machine.pending_fields.items[fields_base..];
    var value_idx: usize = values_base;
    for (fields, 0..) |*field, i| {
        const source_field = ctx.source_store.record_fields.get(@fromBackingInt(@intCast(@backingInt(source_fields.start) + i)));
        const dest_type = machine.values.items[value_idx];
        value_idx += 1;
        field.presence = if (source_field.presence.presenceVar()) |_| blk: {
            const dest_presence = machine.values.items[value_idx];
            value_idx += 1;
            break :blk .unknown(dest_presence, dest_type);
        } else .required(dest_type);
    }
    const range = try ctx.dest_store.appendRecordFields(fields);
    machine.pending_fields.items.len = fields_base;
    machine.values.items.len = values_base;
    return range;
}

/// Translate one field's name, record it against its slot in this row's run,
/// and request the field's type.
fn requestRecordField(
    ctx: *CopyContext,
    source_fields: RecordField.SafeMultiList.Range,
    idx: *u32,
    axis: *FieldAxis,
) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    // Indexing through the run's start only happens when the record has
    // fields; an empty run's start addresses no row.
    const field = ctx.source_store.record_fields.get(@fromBackingInt(@intCast(@backingInt(source_fields.start) + idx.*)));
    return switch (axis.*) {
        .type_var => blk: {
            const translated_name = try ctx.copyIdent(field.name);
            try machine.pending_fields.append(ctx.allocator, .{ .name = translated_name, .presence = undefined });
            if (field.presence.presenceVar() != null) {
                axis.* = .presence_var;
            } else {
                idx.* += 1;
            }
            break :blk try request(ctx, field.presence.typeVar());
        },
        .presence_var => blk: {
            idx.* += 1;
            axis.* = .type_var;
            break :blk try request(ctx, field.presence.presenceVar().?);
        },
    };
}

fn stepRecord(ctx: *CopyContext, frame: *RecordFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .fields => {
                if (frame.idx < frame.source_fields.count) {
                    if (!try requestRecordField(ctx, frame.source_fields, &frame.idx, &frame.axis)) return false;
                    continue;
                }
                frame.fields_range = try finishRecordFields(ctx, frame.source_fields, frame.fields_base, frame.values_base);
                frame.stage = .await_ext;
                if (!try request(ctx, frame.ext)) return false;
            },
            .await_ext => {
                const dest_ext = machine.values.pop().?;
                try finishFrame(ctx, frame.fill, Content{ .structure = FlatType{ .record = Record{
                    .fields = frame.fields_range,
                    .ext = dest_ext,
                } } });
                return true;
            },
        }
    }
}

fn stepTagUnion(ctx: *CopyContext, frame: *TagUnionFrame) std.mem.Allocator.Error!bool {
    const machine = &ctx.scratch;
    while (true) {
        switch (frame.stage) {
            .tag_head => {
                if (frame.tag_idx == frame.source_tags.count) {
                    frame.stage = .tags_done;
                    continue;
                }
                frame.arg_idx = 0;
                frame.stage = .tag_args;
            },
            .tag_args => {
                // Indexing through the run's start only happens when the tag
                // union has tags; an empty run's start addresses no row.
                const tag = ctx.source_store.tags.get(@fromBackingInt(@intCast(@backingInt(frame.source_tags.start) + frame.tag_idx)));
                const args_slice = ctx.source_store.sliceVars(tag.args);
                if (frame.arg_idx < args_slice.len) {
                    const arg_var = args_slice[frame.arg_idx];
                    frame.arg_idx += 1;
                    if (!try request(ctx, arg_var)) return false;
                    continue;
                }
                const dest_args_range = try ctx.dest_store.appendVars(machine.values.items[frame.values_base..]);
                machine.values.items.len = frame.values_base;
                const translated_name = try ctx.copyIdent(tag.name);
                try machine.pending_tags.append(ctx.allocator, .{
                    .name = translated_name,
                    .args = dest_args_range,
                });
                frame.tag_idx += 1;
                frame.stage = .tag_head;
            },
            .tags_done => {
                frame.tags_range = try ctx.dest_store.appendTags(machine.pending_tags.items[frame.tags_base..]);
                machine.pending_tags.items.len = frame.tags_base;
                frame.stage = .await_ext;
                if (!try request(ctx, frame.ext)) return false;
            },
            .await_ext => {
                const dest_ext = machine.values.pop().?;
                try finishFrame(ctx, frame.fill, Content{ .structure = FlatType{ .tag_union = TagUnion{
                    .tags = frame.tags_range,
                    .ext = dest_ext,
                } } });
                return true;
            },
        }
    }
}

/// Ensure the destination store's nominal declaration table has an entry for
/// the declaration behind `source_nominal`, copying it from the source store's
/// table on first encounter. This runs once per (destination module,
/// declaration): every later application of the same declaration finds the
/// key already present and returns immediately, so declaration data crosses a
/// module boundary at most once regardless of how many applications do.
///
/// The entry is reserved (key registered) before its formals and backing are
/// copied so that self-referential backing templates terminate: copying the
/// template's own recursive application re-enters this function and finds the
/// key already present.
///
/// Returns true when nothing had to be copied; false when a frame was pushed
/// to copy the entry.
fn ensureNominalDeclCopied(
    ctx: *CopyContext,
    source_nominal: NominalType,
    translated_origin: base.ModuleIdentity.Idx,
) std.mem.Allocator.Error!bool {
    const source_decl = source_nominal.sourceDecl();
    // A nominal without a source declaration has no key and no declaration
    // table entry (only possible for hand-constructed types in tests).
    if (!source_decl.present) return true;

    if (ctx.dest_store.lookupNominalDeclByKey(translated_origin, source_decl.statement) != null) return true;

    const source_decl_idx = ctx.source_store.lookupNominalDecl(source_nominal) orelse {
        // Invariant: every nominal application in a store can resolve its
        // declaration in that store, so a keyed application without a source
        // table entry is a compiler bug.
        base.invariant(
            "copy_import invariant violated: nominal '{s}' has a source declaration but no declaration table entry in its source store",
            .{ctx.sourceIdents().getText(source_nominal.ident.ident_idx)},
        );
    };

    try pushNominalDeclEntry(ctx, ctx.source_store.getNominalDecl(source_decl_idx), translated_origin);
    return false;
}

/// Ensure the destination store has a declaration-table entry for the nominal
/// declaration at each of `statements` in the source module env, keyed under
/// the source module's own identity rebased into the destination env. A
/// statement the source store has no entry for (e.g. an alias declaration), or
/// the destination already has one for, copies nothing.
///
/// Newly created destination vars are recorded in `var_mapping`; the caller
/// owns follow-up bookkeeping for them (regions, worklists), exactly as with
/// `copyVar`.
pub fn ensureNominalDeclsForStatements(
    source_store: *const TypesStore,
    dest_store: *TypesStore,
    statements: []const u32,
    var_mapping: *VarMapping,
    finished: ?*FinishedTypes,
    source_names: SourceNames,
    dest_names: DestNames,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!void {
    var ctx = CopyContext{
        .source_store = source_store,
        .dest_store = dest_store,
        .var_mapping = var_mapping,
        .alias_source_mapping = null,
        .finished = finished,
        .source_names = source_names,
        .dest_names = dest_names,
        .allocator = allocator,
        .unquantified_rigids = .quantify,
    };
    defer ctx.deinit();

    const source_origin = source_names.self_identity.get() orelse
        base.invariant("types are imported from a module whose content identity is final", .{});
    for (statements) |statement| {
        const source_decl_idx = source_store.lookupNominalDeclByKey(source_origin, statement) orelse continue;
        const translated_origin = try ctx.copyOriginModule(source_origin);
        if (dest_store.lookupNominalDeclByKey(translated_origin, statement) != null) continue;

        const frames_base = ctx.scratch.frames.items.len;
        try pushNominalDeclEntry(&ctx, source_store.getNominalDecl(source_decl_idx), translated_origin);
        try drive(&ctx, frames_base);
    }
}

/// Reserve one declaration-table entry (formals + backing template) in the
/// destination store and push the frame that copies its graph. The key is
/// reserved before the graph copy so that self-referential backing templates
/// terminate: copying the template's own recursive application re-enters
/// `ensureNominalDeclCopied` and finds the key already present. Nothing reads
/// the reserved entry's formals/backing while the copy is in flight—lookups
/// only test key presence.
fn pushNominalDeclEntry(
    ctx: *CopyContext,
    source_entry: types_mod.NominalDecl,
    translated_origin: base.ModuleIdentity.Idx,
) std.mem.Allocator.Error!void {
    const translated_ident = try ctx.copyIdent(source_entry.ident.ident_idx);
    const reserved_idx = try ctx.dest_store.registerNominalDecl(.{
        .ident = types_mod.TypeIdent{ .ident_idx = translated_ident },
        .origin_module = translated_origin,
        .source = source_entry.source,
        .formals = Var.SafeList.Range.empty(),
        // Never read while the copy is in flight (see above); both fields are
        // filled in below once the graph copy completes.
        .backing = undefined,
        .flags = source_entry.flags,
    });

    try ctx.scratch.frames.append(ctx.allocator, .{ .nominal_decl = .{
        .reserved_idx = reserved_idx,
        .formals = ctx.source_store.sliceVars(source_entry.formals),
        .backing = source_entry.backing,
        .values_base = @intCast(ctx.scratch.values.items.len),
    } });
}
// Depth pin for the cross-module graph copy. Types crossing a module
// boundary are whatever the instantiator built, whose depth is bounded only by
// heap, so this copy must be too. A 40,000-node spine is past what a per-node
// native frame can hold on any ordinary 8 MiB stack: the recursive copy this
// replaced segfaulted on exactly this chain.
test "copy_import copies a spine deeper than any native-stack budget" {
    const allocator = std.testing.allocator;
    const depth: u32 = 40000;

    var source_env = try ModuleEnv.init(allocator, "");
    defer source_env.deinit();
    var dest_env = try ModuleEnv.init(allocator, "");
    defer dest_env.deinit();

    var source_store = try TypesStore.initCapacity(allocator, depth + 8, 8);
    defer source_store.deinit();
    var dest_store = try TypesStore.initCapacity(allocator, depth + 8, 8);
    defer dest_store.deinit();

    var current = try source_store.freshFromContent(.{ .structure = .empty_record });
    for (0..depth) |_| {
        const elems = try source_store.appendVars(&.{current});
        current = try source_store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = elems } } });
    }

    var mapping = VarMapping.init(allocator);
    defer mapping.deinit();

    const copied = try copyVar(&source_store, &dest_store, current, &mapping, null, null, .of(&source_env), .of(&dest_env), allocator, .quantify);
    try std.testing.expect(dest_store.resolveVar(copied).desc.content == .structure);
}

test "copy_import shares equal finished types and keeps every other class apart" {
    const allocator = std.testing.allocator;
    var source_env = try ModuleEnv.init(allocator, "");
    defer source_env.deinit();
    var dest_env = try ModuleEnv.init(allocator, "");
    defer dest_env.deinit();
    var source_store = try TypesStore.initCapacity(allocator, 32, 8);
    defer source_store.deinit();
    var dest_store = try TypesStore.initCapacity(allocator, 32, 8);
    defer dest_store.deinit();
    var mapping = VarMapping.init(allocator);
    defer mapping.deinit();
    var finished = FinishedTypes.init(allocator);
    defer finished.deinit();

    const Part = enum { finished, variable };
    var copies: [2][2]Var = undefined;
    for ([_]Part{ .finished, .variable }, &copies) |part, *pair| {
        for (pair) |*copied| {
            const element = switch (part) {
                .finished => try source_store.freshFromContent(.{ .structure = .empty_record }),
                .variable => try source_store.fresh(),
            };
            const elems = try source_store.appendVars(&.{ element, try source_store.freshFromContent(.{ .structure = .empty_tag_union }) });
            const tuple = try source_store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = elems } } });
            copied.* = try copyVar(&source_store, &dest_store, tuple, &mapping, null, &finished, .of(&source_env), .of(&dest_env), allocator, .quantify);
        }
    }
    try std.testing.expectEqual(copies[0][0], copies[0][1]);
    try std.testing.expect(copies[1][0] != copies[1][1]);

    // A type without parts is one class per position, even inside equal types.
    const first = dest_store.sliceVars(dest_store.resolveVar(copies[1][0]).desc.content.structure.tuple.elems)[1];
    const second = dest_store.sliceVars(dest_store.resolveVar(copies[1][1]).desc.content.structure.tuple.elems)[1];
    try std.testing.expect(first != second);
}
