//! Checked compile-time constant store.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const can = @import("can");
const collections = @import("collections");
const layout_shape = @import("layout_shape");

const checked_ids = @import("checked_ids.zig");
const names = @import("canonical_names.zig");
const artifact_serialize = @import("artifact_serialize.zig");
const static_dispatch = @import("static_dispatch_registry.zig");

const Allocator = std.mem.Allocator;

/// Identifier for a node in the checked const store.
pub const ConstNodeId = enum(u32) { _ };
/// Identifier for a function value in the checked const store.
pub const ConstFnId = enum(u32) { _ };
/// Identifier for stored immutable backing bytes in the checked const store.
pub const ConstBlobDataId = enum(u32) { _ };
/// Identifier for a stored monomorphic type used by checked constants.
pub const ConstTypeId = enum(u32) { _ };

/// `(start, len)` range into one of `ConstStore`'s flat side pools (transform B).
pub const ConstRange = extern struct { start: u32 = 0, len: u32 = 0 };

/// Scalar value stored by compile-time evaluation.
pub const ConstScalar = union(enum) {
    i8: i8,
    i16: i16,
    i32: i32,
    i64: i64,
    i128: i128,
    u8: u8,
    u16: u16,
    u32: u32,
    u64: u64,
    u128: u128,
    f32_bits: u32,
    f64_bits: u64,
    dec_bits: i128,
};

/// Target-independent scalar encoding of a packed list literal's items
/// (`Monotype.Ast` bytes literals), little-endian.
pub const ConstPackedScalar = enum(u8) {
    i8,
    i16,
    i32,
    i64,
    i128,
    u8,
    u16,
    u32,
    u64,
    u128,
    f32,
    f64,
    dec,
    u8x16,
    i8x16,
    u16x8,
    i16x8,
    u32x4,
    i32x4,
    u64x2,
    i64x2,

    pub fn byteWidth(self: ConstPackedScalar) u32 {
        return switch (self) {
            .i8, .u8 => 1,
            .i16, .u16 => 2,
            .i32, .u32, .f32 => 4,
            .i64, .u64, .f64 => 8,
            .i128,
            .u128,
            .dec,
            .u8x16,
            .i8x16,
            .u16x8,
            .i16x8,
            .u32x4,
            .i32x4,
            .u64x2,
            .i64x2,
            => 16,
        };
    }
};

/// Identity for a captured value inside a compile-time function value. This is
/// the same canonical/generated CaptureId carried through every post-check IR;
/// a compile-time closure's captures are either canonical (a checked binder) or
/// generated (a compiler-synthesized capturable local, minted during CTFE).
pub const CaptureId = checked_ids.CaptureId;

/// Primitive type stored at the ConstStore boundary. Aliased to the checked
/// artifact's `CheckedPrimitive` so the two cannot drift; Zig permits the
/// circular file import (`checked_artifact.zig` itself imports this file).
pub const Primitive = @import("checked_artifact.zig").CheckedPrimitive;

/// Named type definition owner for stored monomorphic type evidence.
pub const TypeDef = struct {
    /// Deep content identity of the declaring module (dense id in the owning
    /// name store's module identity table).
    module: names.ModuleIdentityId,
    /// Declared (module-relative) type name.
    type_name: names.TypeNameId,
    /// Declaring statement: within-module discriminator for same-named
    /// block-local declarations.
    source_decl: collections.OptionalU32 = .none,
};

/// How much of a stored named type's backing type later stages may inspect.
pub const TypeBackingUse = enum {
    inspectable,
    runtime_layout_only,
};

/// Authority retained for a stored named backing.
pub const TypeBackingAuthority = enum {
    checked_public,
    generated_private,
};

/// Backing type for a stored named type.
pub const TypeBacking = struct {
    ty: ConstTypeId,
    use: TypeBackingUse,
    authority: TypeBackingAuthority = .checked_public,
};

/// An optional `TypeBacking` at its own size.
pub const OptionalTypeBacking = collections.OptionalStruct(TypeBacking, "ty");

/// Kind of stored named type.
pub const TypeNamedKind = enum {
    nominal,
    @"opaque",
    alias,
};

/// `??` default identity carried on stored record type evidence, mirroring
/// Monotype `Type.FieldDefault`: rows disagreeing about defaults are
/// distinct monotypes, so restored evidence must reproduce the default to
/// reproduce the type.
pub const TypeFieldDefault = struct {
    module: names.ModuleIdentityId,
    expr_node: u32,
};

/// An optional `TypeFieldDefault` at its own size.
pub const OptionalTypeFieldDefault = collections.OptionalStruct(TypeFieldDefault, "expr_node");

/// Record field entry for stored monomorphic type evidence.
pub const TypeField = struct {
    name: names.RecordFieldNameId,
    ty: ConstTypeId,
    value_ty: collections.OptionalId(ConstTypeId) = .none,
    default: OptionalTypeFieldDefault,
};

/// Tag-union variant entry for stored monomorphic type evidence.
pub const TypeTag = struct {
    name: names.TagNameId,
    checked_name: names.TagNameId,
    payloads: ConstRange,
};

/// Explicit layout-order entry for a stored nominal record with padding.
pub const TypeDeclaredField = union(enum) {
    named: names.RecordFieldNameId,
    padding: ConstTypeId,
};

/// Monomorphic type evidence stored for compile-time roots and function captures.
pub const ConstType = union(enum) {
    primitive: Primitive,
    named: struct {
        named_type: NamedType,
        def: TypeDef,
        kind: TypeNamedKind,
        builtin_owner: collections.OptionalEnum(static_dispatch.BuiltinOwner) = .none,
        args: ConstRange,
        backing: OptionalTypeBacking = .none,
        declared_order: ConstRange = .{},
    },
    record: ConstRange,
    tuple: ConstRange,
    tag_union: ConstRange,
    list: ConstTypeId,
    box: ConstTypeId,
    func: struct {
        args: ConstRange,
        ret: ConstTypeId,
    },
    erased: names.TypeDigest,
    zst,
};

/// The recursive binding of one top-level compile-time root: the module that
/// owns the root and the root's id within that module.
pub const ConstRecursiveBinding = struct {
    module: names.CheckedModuleDigest,
    root: checked_ids.ComptimeRootId,
};

/// What a stored closure capture holds, recorded where the captured local was
/// bound rather than derived from the capture's binder.
pub const ConstCaptureKind = union(enum(u8)) {
    /// A lexical capture: a checked binder or a synthesized local of the
    /// closure's enclosing scope. A restored worker fills a capture slot from
    /// it.
    lexical,
    /// The recursive binding reserved for a top-level compile-time root while
    /// its body was lowered (a callable-eval binding or an active constant
    /// binding, including a hoisted extraction's result binding). A closure
    /// whose body refers back to that root captures it; a restored worker
    /// reaches the root through its own top-level reference instead, so this
    /// capture fills no slot.
    recursive_binding: ConstRecursiveBinding,

    pub fn eql(left: ConstCaptureKind, right: ConstCaptureKind) bool {
        return switch (left) {
            .lexical => right == .lexical,
            .recursive_binding => |a| switch (right) {
                .lexical => false,
                .recursive_binding => |b| std.meta.eql(a.module, b.module) and a.root == b.root,
            },
        };
    }
};

/// Checked capture identity, kind, type, and stored value for a compile-time
/// function value.
pub const ConstCapture = struct {
    id: CaptureId,
    kind: ConstCaptureKind,
    ty: ConstTypeId,
    value: ConstNodeId,
};

/// Durable source of a stored target's own evidence vector.
pub const ConstFnNestedEvidence = union(enum(u8)) {
    /// Flattened child-vector bounds for resolved nested evidence.
    resolved: struct {
        count: u32,
        subtree_len: u32,
    },
    /// Derive the target's declared requirements from the concrete callable
    /// supplied when this stored function is specialized.
    from_callable,
};

/// Exact checked callable relation attached to a stored target edge.
pub const ConstFnCallableInstantiation = struct {
    view: names.CheckedModuleDigest,
    /// Stable checked identity of `callable_ty`. The raw checked id remains
    /// replay payload and may differ between equivalent fresh instantiations.
    callable_key: names.CanonicalTypeKey,
    callable_ty: checked_ids.CheckedTypeId,
};

/// Exact checked structural edge retained by a stored function. Codec
/// derivations need the generated-contract identity when their runtime
/// function is restored after compile-time evaluation.
pub const ConstFnStructuralEvidence = struct {
    callable_contracts: u32 = 0,
    /// How many evidence trees follow the callable contracts: the evidence
    /// of each forwarded call of the codec contract, in the order lowering
    /// lists those calls.
    forwarded: u32 = 0,
    derivation: static_dispatch.StructuralDerivation,
    checked: ?CheckedStructuralEdge = null,

    pub fn identityEql(left: ConstFnStructuralEvidence, right: ConstFnStructuralEvidence) bool {
        if (left.callable_contracts != right.callable_contracts or left.forwarded != right.forwarded) return false;
        if (!std.meta.eql(left.derivation, right.derivation) or (left.checked == null) != (right.checked == null)) return false;
        const a = left.checked orelse return true;
        const b = right.checked.?;
        const a_content = a.codecContent();
        const b_content = b.codecContent();
        if ((a_content == null) != (b_content == null)) return false;
        const same_origin = if (a_content) |content|
            std.meta.eql(content, b_content.?)
        else
            std.meta.eql(a.recorded.view, b.recorded.view);
        return same_origin and
            std.meta.eql(a.dispatcherKey(), b.dispatcherKey()) and
            std.meta.eql(a.callableKey(), b.callableKey());
    }

    /// The form a `ConstStore` keeps. A codec edge names its contract by the
    /// contract's identity across checked modules, never by the module that
    /// recorded it: a specialization shared by equal contracts keeps the
    /// first recording module's edge, which a program reusing the storing
    /// module's values need not hold.
    pub fn storedForm(self: ConstFnStructuralEvidence) ConstFnStructuralEvidence {
        var stored = self;
        const checked = self.checked orelse return stored;
        switch (checked) {
            .recorded => |recorded| if (recorded.generated_codec_content) |content| {
                stored.checked = .{ .codec = .{
                    .content = content,
                    .dispatcher_key = recorded.dispatcher_key,
                    .callable_key = recorded.callable_key,
                } };
            },
            .codec => {},
        }
        return stored;
    }
};

/// The checked side of a retained structural edge.
pub const CheckedStructuralEdge = union(enum(u8)) {
    /// An edge read from the module that recorded it.
    recorded: RecordedStructuralEdge,
    /// A codec edge of a function stored in a `ConstStore`
    /// (`ConstFnStructuralEvidence.storedForm`). Restoration reads it from
    /// a module of the storing module's import closure that holds an equal
    /// contract.
    codec: StoredCodecEdge,

    pub fn codecContent(self: CheckedStructuralEdge) ?static_dispatch.GeneratedCodecContentDigest {
        return switch (self) {
            .recorded => |recorded| recorded.generated_codec_content,
            .codec => |codec| codec.content,
        };
    }

    pub fn dispatcherKey(self: CheckedStructuralEdge) names.CanonicalTypeKey {
        return switch (self) {
            .recorded => |recorded| recorded.dispatcher_key,
            .codec => |codec| codec.dispatcher_key,
        };
    }

    pub fn callableKey(self: CheckedStructuralEdge) names.CanonicalTypeKey {
        return switch (self) {
            .recorded => |recorded| recorded.callable_key,
            .codec => |codec| codec.callable_key,
        };
    }
};

/// A structural edge as the module that recorded it holds it.
pub const RecordedStructuralEdge = struct {
    /// The module that recorded the edge. Restoration reads the edge's
    /// checked types and contract from it; a codec edge's identity is its
    /// contract's content instead, so equal contracts recorded by different
    /// modules are one specialization.
    view: names.CheckedModuleDigest,
    dispatcher_key: names.CanonicalTypeKey,
    dispatcher_ty: checked_ids.CheckedTypeId,
    callable_key: names.CanonicalTypeKey,
    callable_ty: checked_ids.CheckedTypeId,
    generated_codec_derivation: collections.OptionalId(static_dispatch.GeneratedCodecDerivationId),
    generated_codec_content: ?static_dispatch.GeneratedCodecContentDigest,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(RecordedStructuralEdge) == 144);
}

/// A codec edge named by its contract's identity across checked modules and
/// the checked keys of its dispatcher and callable types.
pub const StoredCodecEdge = struct {
    content: static_dispatch.GeneratedCodecContentDigest,
    dispatcher_key: names.CanonicalTypeKey,
    callable_key: names.CanonicalTypeKey,
};

/// Exact checked method edge retained by a stored function. Target module
/// identities make every checked id explicitly relative to its owning checked
/// module when the function is restored in another compilation.
pub const ConstFnTargetEvidence = struct {
    view: names.CheckedModuleDigest,
    method: static_dispatch.MethodTarget,
    /// Stable checked identity of `method.callable_ty`.
    method_callable_key: names.CanonicalTypeKey,
    instantiation: ?ConstFnCallableInstantiation,
    nested: ConstFnNestedEvidence,
    callable_contracts: u32 = 0,
};

/// Dispatch evidence selected for a stored compile-time function value. The
/// two large payloads live in their vector's own columns
/// (`ConstFnEvidenceVector`), so an entry takes a few words.
pub const ConstFnEvidence = union(enum(u8)) {
    /// Index of the entry's payload in its vector's `targets`.
    target: u32,
    /// Index of the entry's payload in its vector's `structurals`.
    structural: u32,
    /// A callable-reachable requirement that must be resolved from the
    /// concrete function type when this stored function is restored. Its
    /// position in its evidence vector selects the owning schema parameter,
    /// independently of offsets in the flattened nested-evidence pool.
    from_callable: struct {
        independent_callable: bool = false,
        callable_contracts: u32 = 0,
    },
    /// Abstract local scheme parameter, supplied by the checked use edge.
    from_scheme: u32,
    unreachable_value,
    checked_error,
};

/// One stored function's flattened evidence entries with the target and
/// structural payloads they index. Entry indexes are relative to this
/// vector's own payload columns, so a vector copies as three plain slices.
pub const ConstFnEvidenceVector = struct {
    nodes: []const ConstFnEvidence = &.{},
    targets: []const ConstFnTargetEvidence = &.{},
    structurals: []const ConstFnStructuralEvidence = &.{},

    /// The target payload of a `.target` entry.
    pub fn target(self: ConstFnEvidenceVector, index: u32) *const ConstFnTargetEvidence {
        return &self.targets[index];
    }

    /// The structural payload of a `.structural` entry.
    pub fn structural(self: ConstFnEvidenceVector, index: u32) *const ConstFnStructuralEvidence {
        return &self.structurals[index];
    }

    /// How many evidence trees follow `entry`'s nested evidence: its
    /// callable contracts, then a structural entry's forwarded evidence.
    pub fn trailingTrees(self: ConstFnEvidenceVector, entry: ConstFnEvidence) u32 {
        return self.callableContracts(entry) + switch (entry) {
            .structural => |index| self.structurals[index].forwarded,
            .target, .from_callable, .from_scheme, .unreachable_value, .checked_error => 0,
        };
    }

    /// How many callable-contract trees follow `entry`'s nested evidence.
    pub fn callableContracts(self: ConstFnEvidenceVector, entry: ConstFnEvidence) u32 {
        return switch (entry) {
            .target => |index| self.targets[index].callable_contracts,
            .structural => |index| self.structurals[index].callable_contracts,
            .from_callable => |use| use.callable_contracts,
            .from_scheme, .unreachable_value, .checked_error => 0,
        };
    }
};

/// Growable `ConstFnEvidenceVector`.
pub const ConstFnEvidenceBuilder = struct {
    nodes: std.ArrayList(ConstFnEvidence) = .empty,
    targets: std.ArrayList(ConstFnTargetEvidence) = .empty,
    structurals: std.ArrayList(ConstFnStructuralEvidence) = .empty,

    /// Release every column.
    pub fn deinit(self: *ConstFnEvidenceBuilder, allocator: Allocator) void {
        self.nodes.deinit(allocator);
        self.targets.deinit(allocator);
        self.structurals.deinit(allocator);
    }

    /// The entries so far; invalidated by the next append.
    pub fn vector(self: *const ConstFnEvidenceBuilder) ConstFnEvidenceVector {
        return .{ .nodes = self.nodes.items, .targets = self.targets.items, .structurals = self.structurals.items };
    }

    /// Append a `.target` entry with its payload.
    pub fn appendTarget(self: *ConstFnEvidenceBuilder, allocator: Allocator, payload: ConstFnTargetEvidence) Allocator.Error!void {
        try self.targets.append(allocator, payload);
        try self.nodes.append(allocator, .{ .target = @intCast(self.targets.items.len - 1) });
    }

    /// Append a `.structural` entry with its payload.
    pub fn appendStructural(self: *ConstFnEvidenceBuilder, allocator: Allocator, payload: ConstFnStructuralEvidence) Allocator.Error!void {
        try self.structurals.append(allocator, payload);
        try self.nodes.append(allocator, .{ .structural = @intCast(self.structurals.items.len - 1) });
    }

    /// Append an entry with no out-of-line payload.
    pub fn appendSmall(self: *ConstFnEvidenceBuilder, allocator: Allocator, entry: ConstFnEvidence) Allocator.Error!void {
        switch (entry) {
            .target, .structural => constStoreInvariant("evidence payload entries are appended with their payload"),
            .from_callable, .from_scheme, .unreachable_value, .checked_error => {},
        }
        try self.nodes.append(allocator, entry);
    }

    /// Set the callable-contract count of the entry at `node_index`.
    pub fn setCallableContracts(self: *ConstFnEvidenceBuilder, node_index: usize, count: u32) void {
        switch (self.nodes.items[node_index]) {
            .target => |index| self.targets.items[index].callable_contracts = count,
            .structural => |index| self.structurals.items[index].callable_contracts = count,
            .from_callable => |*use| use.callable_contracts = count,
            .from_scheme, .unreachable_value, .checked_error => constStoreInvariant("evidence entry without callable contracts was given some"),
        }
    }

    /// Copy the columns into `allocator`-owned slices.
    pub fn dupe(self: *const ConstFnEvidenceBuilder, allocator: Allocator) Allocator.Error!ConstFnEvidenceVector {
        return dupeVector(allocator, self.vector());
    }
};

/// Copy `source`'s columns into `allocator`-owned slices.
pub fn dupeVector(allocator: Allocator, source: ConstFnEvidenceVector) Allocator.Error!ConstFnEvidenceVector {
    const nodes = try allocator.dupe(ConstFnEvidence, source.nodes);
    errdefer allocator.free(nodes);
    const targets = try allocator.dupe(ConstFnTargetEvidence, source.targets);
    errdefer allocator.free(targets);
    return .{ .nodes = nodes, .targets = targets, .structurals = try allocator.dupe(ConstFnStructuralEvidence, source.structurals) };
}

/// Free a vector made by `dupeVector`.
pub fn freeVector(allocator: Allocator, vector: ConstFnEvidenceVector) void {
    allocator.free(vector.nodes);
    allocator.free(vector.targets);
    allocator.free(vector.structurals);
}

/// Stable checked dispatch scope identity stored without depending on checked
/// artifact implementation types.
pub const ConstFnEvidenceScope = union(enum(u8)) {
    root,
    generalized: u32,
};

/// One lexical evidence frame. Root indexes address the enclosing function's
/// flat evidence vector; parent indexes address its `evidence_frames` slice.
pub const ConstFnEvidenceFrame = struct {
    scope_id: ConstFnEvidenceScope,
    parent: collections.OptionalU32,
    roots_start: u32,
    roots_len: u32,

    pub fn init(scope_id: ConstFnEvidenceScope, parent: ?u32, roots_start: u32, roots_len: u32) ConstFnEvidenceFrame {
        return .{ .scope_id = scope_id, .parent = .of(parent), .roots_start = roots_start, .roots_len = roots_len };
    }

    pub fn scope(self: ConstFnEvidenceFrame) ConstFnEvidenceScope {
        return self.scope_id;
    }
};

comptime {
    std.debug.assert(@sizeOf(ConstFnEvidenceFrame) == 20);
}

/// Function value stored by compile-time evaluation.
pub const ConstFn = struct {
    fn_def: FnDef,
    source_fn_ty: checked_ids.CheckedTypeId,
    source_fn_key: names.TypeDigest,
    /// For a nested function, the function type of the template specialization
    /// that built it. A variable of that template can reach neither this
    /// function's type nor its captures, such as the format of an encoder a
    /// generic method returned.
    owner_fn_ty: ?ConstTypeId = null,
    captures: []const ConstCapture = &.{},
    evidence: ConstFnEvidenceVector = .{},
    evidence_frames: []const ConstFnEvidenceFrame = &.{},
    evidence_frame_head: ?u32 = null,
};

/// Named type owner for a stored nominal constant.
pub const NamedType = struct {
    /// The checked module that declares the type.
    module: names.CheckedModuleDigest,
};

/// Checked function definition referenced by a stored function value.
pub const FnDef = union(enum) {
    local_template: names.ProcTemplate,
    imported_template: names.ProcTemplate,
    nested: NestedFnDef,
    local_hosted: names.ProcTemplate,
    imported_hosted: names.ProcTemplate,
    checked_generated: names.ProcTemplate,
    parser_runtime: struct {
        owner: names.ProcTemplate,
        expr: can.CIR.Expr.Idx,
    },
    encoder_for_runtime: struct {
        owner: names.ProcTemplate,
        expr: can.CIR.Expr.Idx,
    },
};

/// A stored function defined inside another procedure (`FnDef.nested`).
pub const NestedFnDef = struct {
    /// Checked template whose lowering recorded this stored function: the
    /// site's owning template for a template-owned site, or—when
    /// `default_root` is set—the template whose body materialized the
    /// defaulted-field expression (the lexical context the evidence
    /// frames were recorded against).
    owner: names.ProcTemplate,
    site: names.ProcSiteId,
    /// Set iff `site` is a DEFAULT-ROOT site: a lambda/closure inside a
    /// defaulted-field expression (design.md "Defaulted Fields"). The
    /// payload is the declaring module's 32-byte content identity;
    /// `site` indexes THAT module's `nested_proc_sites` table, and the
    /// site's owner there is `.default_root` (it belongs to no checked
    /// procedure template). Null for template-owned sites, where `owner`
    /// itself names the site's owning template.
    default_root: ?names.ModuleContentIdentity = null,
    context_fn_key: names.TypeDigest,
    local_proc_context_digest: ?names.TypeDigest = null,
};

/// A string's bytes: one content-interned blob holding exactly those bytes,
/// so equal strings share it and no string is a view into a longer one.
pub const ConstStr = ConstBlobDataId;

/// A list: its items and the capacity it was evaluated with. A list
/// holding no function is part of an image, so a list stored as nodes
/// holds a function, or is empty.
pub const ConstList = struct {
    items: []const ConstNodeId,
    /// How many items the list had room for when its evaluation finished,
    /// never fewer than it holds. Capacity is part of the value: the
    /// descriptor a runtime program reads records it, and the copy that
    /// first gives the program storage of its own keeps it, so a list
    /// built by `List.with_capacity` at compile time still reserves once.
    capacity: u64,
};

/// Identifier for a stored image (`ConstStore.image`).
pub const ConstImageId = enum(u32) { _ };

/// Width of every pointer word in a stored image: images are at the 64-bit
/// little-endian layout.
pub const image_word_size = 8;

/// A value that is data alone, stored as the memory it occupies: one block
/// holding the value at offset 0 and then every allocation it reaches, at
/// the 64-bit little-endian layout of the value's stored type. A word that
/// points at an allocation holds the block offset of the address it points
/// at, and `pointers` lists every such word. Allocations carry static
/// refcount headers, lists and strings keep their capacity, NaNs are Roc's
/// one NaN, and nothing is a seamless slice, so a reader copies the block
/// and relocates each listed word by the block's address, and does no work
/// per value.
pub const ConstImage = struct {
    /// The block, in `ConstStore.image_bytes`.
    bytes: ConstRange,
    /// Block offsets of the pointer words, ascending, in
    /// `ConstStore.image_pointers`.
    pointers: ConstRange,
    files: ConstRange,
    /// The block's alignment: the largest alignment of anything in it.
    alignment: u32,
    /// The size of the value at offset 0; the rest of the block is its
    /// allocations.
    root_size: u32,
    /// The type the value was stored at, in `ConstStore.type_store`: the
    /// type its bytes are read through.
    root_type: ConstTypeId,
    /// The content digest (`layout.digest`) of the value's layout, which is
    /// a function of its structure alone, the same in every program.
    layout_digest: [32]u8,
    /// The digest of the block: of `layout_digest`, the bytes, and the
    /// pointer offsets, computed once as the image is written. Everything
    /// that names the value by content reads it from here, with `root_type`
    /// where the type matters (`ConstStore.ValueHasher`).
    digest: [32]u8,
};

/// A stored image with its pools resolved (`ConstStore.image`).
pub const ConstImageView = struct {
    bytes: []const u8,
    pointers: []const u32,
    files: []const base.SourceDigest.Range = &.{},
    alignment: u32,
    root_size: u32,
    root_type: ConstTypeId,
    layout_digest: [32]u8,
    digest: [32]u8,

    /// The bytes of the value at offset 0.
    pub fn rootBytes(self: ConstImageView) []const u8 {
        return self.bytes[0..self.root_size];
    }

    /// Identity only for the exact bytes the reader supplied, never a slice.
    pub fn fileAt(self: ConstImageView, offset: u32, len: usize) ?base.SourceDigest {
        const i = std.sort.lowerBound(base.SourceDigest.Range, self.files, offset, base.SourceDigest.Range.orderOffset);
        if (i == self.files.len or self.files[i].offset != offset or self.files[i].len != len) return null;
        return .{ .bytes = self.files[i].digest };
    }

    /// The bytes of the `Str` whose 64-bit descriptor (bytes pointer,
    /// capacity shifted left by one, length) is at block offset `offset`:
    /// inline in a small string's descriptor, otherwise at the block offset
    /// its pointer word holds.
    pub fn strAt(self: ConstImageView, offset: u32) []const u8 {
        const descriptor = self.bytes[offset..][0 .. 3 * image_word_size];
        const last = descriptor[descriptor.len - 1];
        if (last & 0x80 != 0) return descriptor[0..(last & 0x7f)];
        const len = std.mem.readInt(u64, descriptor[2 * image_word_size ..][0..image_word_size], .little);
        if (len == 0) return &.{};
        const start = std.mem.readInt(u64, descriptor[0..image_word_size], .little);
        return self.bytes[@intCast(start)..][0..@intCast(len)];
    }

    /// The capacity of the `Str` whose 64-bit descriptor is at block offset
    /// `offset`: its length when it is held in its descriptor, otherwise
    /// its capacity word decoded (no image string is a seamless slice).
    pub fn strCapacityAt(self: ConstImageView, offset: u32) u64 {
        const descriptor = self.bytes[offset..][0 .. 3 * image_word_size];
        const last = descriptor[descriptor.len - 1];
        if (last & 0x80 != 0) return last & 0x7f;
        return std.mem.readInt(u64, descriptor[image_word_size..][0..image_word_size], .little) >> 1;
    }
};

/// A stored value that every reader keeps as a literal in LIR rather than as
/// static data, read from its image through the image's root type
/// (design.md "Stored Images"): a number (a vector's scalar is its 128
/// bits), a payload-free tag of a union
/// whose every payload is zero-sized, or a string. A reader decides from
/// its own layout whether a tag or string stays a literal.
pub const ImageLiteral = union(enum) {
    scalar: ConstScalar,
    /// The tag, as the root type's tag union names it.
    tag: names.TagNameId,
    str: struct { bytes: []const u8, capacity: u64, image: ConstImageId, file: ?base.SourceDigest },
};

/// Compile-time constant stored in checked module data.
pub const ConstValue = union(enum) {
    pending,
    /// A value that is data alone, as its image. Only a compile-time root's
    /// own node is one: a value holding a function or a failure is the only
    /// value stored as other nodes.
    image: ConstImageId,
    list: ConstList,
    box: ConstNodeId,
    tuple: []const ConstNodeId,
    record: []const ConstNodeId,
    crash: ConstStr,
    /// A value whose evaluation reached code checking rejected and already
    /// reported. Using it crashes with the message, as code checking
    /// rejected does.
    checked_error: ConstStr,
    tag: struct {
        tag_name: []const u8,
        payloads: []const ConstNodeId,
    },
    nominal: struct {
        named_type: NamedType,
        backing: ConstNodeId,
    },
    fn_value: ConstFnId,
    /// A function value a `.boxy` compile-time program evaluated to: its
    /// worker and descriptors' types (`recipe`, which `postcheck.Boxy.StoredFn`
    /// reads) and its captured values and dictionaries.
    boxy_fn: struct {
        recipe: ConstStr,
        captures: []const ConstNodeId,
    },
};

/// Internal, relocation-invariant (POD) form of `ConstValue`: variant slices are
/// replaced by `ConstRange`s into the store's flat pools. The public `ConstValue`
/// (with slices) is reconstructed on demand by `get`.
const StoredValue = union(enum) {
    pending,
    image: ConstImageId,
    list: struct {
        items: ConstRange,
        capacity: u64,
    },
    box: ConstNodeId,
    tuple: ConstRange,
    record: ConstRange,
    crash: ConstStr,
    checked_error: ConstStr,
    tag: struct { tag_name: ConstRange, payloads: ConstRange },
    /// Index into `ConstStore.nominal_pool`.
    nominal: u32,
    fn_value: ConstFnId,
    boxy_fn: struct { recipe: ConstStr, captures: ConstRange },
};

/// A nominal value's payload, held out of line in `ConstStore.nominal_pool`
/// so the declaring module's digest does not size every stored node.
const StoredNominal = struct { named_type: NamedType, backing: ConstNodeId };

/// `FnDef` as `ConstStore` keeps it: the large `nested` payload is held out
/// of line in `ConstStore.nested_fn_def_pool`, by index, so every other
/// definition takes a few words.
const StoredFnDef = union(enum) {
    local_template: names.ProcTemplate,
    imported_template: names.ProcTemplate,
    nested: u32,
    local_hosted: names.ProcTemplate,
    imported_hosted: names.ProcTemplate,
    checked_generated: names.ProcTemplate,
    parser_runtime: @FieldType(FnDef, "parser_runtime"),
    encoder_for_runtime: @FieldType(FnDef, "encoder_for_runtime"),
};

/// POD form of `ConstFn`: captures slice → range into `capture_pool`.
const StoredFn = struct {
    fn_def: StoredFnDef,
    source_fn_ty: checked_ids.CheckedTypeId,
    source_fn_key: names.TypeDigest,
    owner_fn_ty: collections.OptionalId(ConstTypeId) = .none,
    captures: ConstRange = .{},
    evidence: ConstRange = .{},
    evidence_targets: ConstRange = .{},
    evidence_structurals: ConstRange = .{},
    evidence_frames: ConstRange = .{},
    evidence_frame_head: collections.OptionalU32 = .none,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(StoredFn) == 132);
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(StoredValue) == 24);
}

/// A type node as `ConstTypeStore` keeps it: `ConstType` with its two large
/// payloads, `named` and `erased`, held out of line by index, so a node takes
/// a few words rather than the size of the largest payload.
pub const StoredConstType = union(enum) {
    primitive: Primitive,
    named: u32,
    record: ConstRange,
    tuple: ConstRange,
    tag_union: ConstRange,
    list: ConstTypeId,
    box: ConstTypeId,
    func: @FieldType(ConstType, "func"),
    erased: u32,
    zst,
};

/// Payload of a `named` const type node.
pub const ConstNamedType = @FieldType(ConstType, "named");

comptime {
    std.debug.assert(@sizeOf(TypeDef) == 12);
    std.debug.assert(@sizeOf(ConstNamedType) == 72);
    std.debug.assert(@sizeOf(TypeField) == 20);
}

/// Store of monomorphic type evidence attached to compile-time constants.
pub const ConstTypeStore = struct {
    allocator: Allocator,
    types: collections.SafeList(StoredConstType),
    /// Out-of-line payloads of `named` and `erased` nodes.
    named_pool: collections.SafeList(ConstNamedType),
    erased_pool: collections.SafeList(names.TypeDigest),
    /// Flat pool of `ConstTypeId`s for tuple/function args and tag payloads.
    type_pool: collections.SafeList(ConstTypeId),
    /// Flat pool of record fields.
    field_pool: collections.SafeList(TypeField),
    /// Flat pool of tag-union variants.
    tag_pool: collections.SafeList(TypeTag),
    /// Flat pool of nominal declared field entries.
    declared_field_pool: collections.SafeList(TypeDeclaredField),

    pub fn init(allocator: Allocator) ConstTypeStore {
        return .{
            .allocator = allocator,
            .types = .{},
            .named_pool = .{},
            .erased_pool = .{},
            .type_pool = .{},
            .field_pool = .{},
            .tag_pool = .{},
            .declared_field_pool = .{},
        };
    }

    pub fn reserve(self: *ConstTypeStore) Allocator.Error!ConstTypeId {
        const id: ConstTypeId = @fromBackingInt(@intCast(@as(u32, @intCast(self.types.items().len))));
        _ = try self.types.append(self.allocator, .zst);
        return id;
    }

    /// Install the content of a node `reserve` returned.
    pub fn fill(self: *ConstTypeStore, id: ConstTypeId, ty: ConstType) Allocator.Error!void {
        self.types.items()[@backingInt(id)] = switch (ty) {
            .named => |named| blk: {
                const index: u32 = @intCast(self.named_pool.items().len);
                _ = try self.named_pool.append(self.allocator, named);
                break :blk .{ .named = index };
            },
            .erased => |digest| blk: {
                const index: u32 = @intCast(self.erased_pool.items().len);
                _ = try self.erased_pool.append(self.allocator, digest);
                break :blk .{ .erased = index };
            },
            inline .primitive, .record, .tuple, .tag_union, .list, .box, .func, .zst => |payload, tag| @unionInit(StoredConstType, @tagName(tag), payload),
        };
    }

    pub fn append(self: *ConstTypeStore, ty: ConstType) Allocator.Error!ConstTypeId {
        const id = try self.reserve();
        try self.fill(id, ty);
        return id;
    }

    pub fn typeCount(self: *const ConstTypeStore) usize {
        return self.types.items().len;
    }

    pub fn appendTypeSpan(self: *ConstTypeStore, ids: []const ConstTypeId) Allocator.Error!ConstRange {
        return artifact_serialize.appendSpan(ConstRange, ConstTypeId, &self.type_pool, self.allocator, ids);
    }

    pub fn appendFieldSpan(self: *ConstTypeStore, fields: []const TypeField) Allocator.Error!ConstRange {
        return artifact_serialize.appendSpan(ConstRange, TypeField, &self.field_pool, self.allocator, fields);
    }

    pub fn appendTagSpan(self: *ConstTypeStore, tags: []const TypeTag) Allocator.Error!ConstRange {
        return artifact_serialize.appendSpan(ConstRange, TypeTag, &self.tag_pool, self.allocator, tags);
    }

    pub fn appendDeclaredFieldSpan(self: *ConstTypeStore, fields: []const TypeDeclaredField) Allocator.Error!ConstRange {
        return artifact_serialize.appendSpan(ConstRange, TypeDeclaredField, &self.declared_field_pool, self.allocator, fields);
    }

    pub fn get(self: *const ConstTypeStore, id: ConstTypeId) ConstType {
        return switch (self.types.items()[@backingInt(id)]) {
            .named => |index| .{ .named = self.named_pool.items()[index] },
            .erased => |index| .{ .erased = self.erased_pool.items()[index] },
            inline .primitive, .record, .tuple, .tag_union, .list, .box, .func, .zst => |payload, tag| @unionInit(ConstType, @tagName(tag), payload),
        };
    }

    pub fn typeSpan(self: *const ConstTypeStore, range: ConstRange) []const ConstTypeId {
        return self.type_pool.items()[range.start .. range.start + range.len];
    }

    pub fn fieldSpan(self: *const ConstTypeStore, range: ConstRange) []const TypeField {
        return self.field_pool.items()[range.start .. range.start + range.len];
    }

    pub fn tagSpan(self: *const ConstTypeStore, range: ConstRange) []const TypeTag {
        return self.tag_pool.items()[range.start .. range.start + range.len];
    }

    pub fn declaredFieldSpan(self: *const ConstTypeStore, range: ConstRange) []const TypeDeclaredField {
        return self.declared_field_pool.items()[range.start .. range.start + range.len];
    }

    /// What one writer has copied so far from one source store into one
    /// target store: for each of the source's types and of the names its
    /// types use, the copy in the target. A type or name the source refers
    /// to again is not copied again; the reference reads its copy here. The
    /// tables are indexed by the source's own ids and grow with it, so one
    /// translation serves one source and one target for as long as both
    /// only grow.
    pub const Translation = struct {
        allocator: Allocator,
        types: Column(ConstTypeId) = .{},
        record_field_names: Column(names.RecordFieldNameId) = .{},
        tag_names: Column(names.TagNameId) = .{},
        type_names: Column(names.TypeNameId) = .{},
        module_identities: Column(names.ModuleIdentityId) = .{},

        /// The target's id for each source id copied so far.
        fn Column(comptime Id: type) type {
            return struct {
                entries: std.ArrayList(collections.OptionalId(Id)) = .empty,

                fn get(self: *const @This(), source: Id) ?Id {
                    const index = @backingInt(source);
                    return if (index < self.entries.items.len) self.entries.items[index].get() else null;
                }

                fn put(self: *@This(), allocator: Allocator, source: Id, target: Id) Allocator.Error!void {
                    const index = @backingInt(source);
                    if (index >= self.entries.items.len) try self.entries.appendNTimes(allocator, .none, index + 1 - self.entries.items.len);
                    self.entries.items[index] = .some(target);
                }
            };
        }

        pub fn init(allocator: Allocator) Translation {
            return .{ .allocator = allocator };
        }

        pub fn deinit(self: *Translation) void {
            self.types.entries.deinit(self.allocator);
            self.record_field_names.entries.deinit(self.allocator);
            self.tag_names.entries.deinit(self.allocator);
            self.type_names.entries.deinit(self.allocator);
            self.module_identities.entries.deinit(self.allocator);
        }

        /// Forget every type whose copy is the target's node `first` or a
        /// later one: a copy that failed part way leaves those nodes
        /// unfinished.
        fn forgetTypesFrom(self: *Translation, first: usize) void {
            for (self.types.entries.items) |*entry| {
                const target = entry.get() orelse continue;
                if (@backingInt(target) >= first) entry.* = .none;
            }
        }
    };

    /// The copy in this store of `source`'s type `ty`, made now unless
    /// `translation` already holds it, with the names `source_names` gives
    /// its labels and types interned in `target_names`. `translation` is
    /// this store's and `source`'s (`Translation`).
    pub fn cloneTypeFromTranslated(
        self: *ConstTypeStore,
        source: *const ConstTypeStore,
        source_names: *const names.NameStore,
        target_names: *names.NameStore,
        translation: *Translation,
        ty: ConstTypeId,
    ) Allocator.Error!ConstTypeId {
        const first_new = self.typeCount();
        errdefer translation.forgetTypesFrom(first_new);
        const copy = try self.cloneTypeFromInner(source, .{
            .source = source_names,
            .target = target_names,
            .known = translation,
        }, ty);
        if (builtin.mode == .debug and !try self.isCopyOf(self.allocator, target_names, copy, source, source_names, ty)) {
            base.invariant("a stored constant type's copy differs from the type it was copied from", .{});
        }
        return copy;
    }

    /// Whether this store's type `copy` is the type `source` holds as `ty`,
    /// read through each store's own names: copying each alone into an
    /// empty store, with one name store between the two, gives the same
    /// tables.
    fn isCopyOf(
        self: *const ConstTypeStore,
        allocator: Allocator,
        self_names: *const names.NameStore,
        copy: ConstTypeId,
        source: *const ConstTypeStore,
        source_names: *const names.NameStore,
        ty: ConstTypeId,
    ) Allocator.Error!bool {
        var shared_names = names.NameStore.init(allocator);
        defer shared_names.deinit();
        var expected = ConstTypeStore.init(allocator);
        defer expected.deinit();
        var actual = ConstTypeStore.init(allocator);
        defer actual.deinit();
        var expected_translation = Translation.init(allocator);
        defer expected_translation.deinit();
        var actual_translation = Translation.init(allocator);
        defer actual_translation.deinit();
        const expected_root = try expected.cloneTypeFromInner(source, .{ .source = source_names, .target = &shared_names, .known = &expected_translation }, ty);
        const actual_root = try actual.cloneTypeFromInner(self, .{ .source = self_names, .target = &shared_names, .known = &actual_translation }, copy);
        return expected_root == actual_root and
            poolsEql(StoredConstType, &expected.types, &actual.types) and
            poolsEql(ConstNamedType, &expected.named_pool, &actual.named_pool) and
            poolsEql(names.TypeDigest, &expected.erased_pool, &actual.erased_pool) and
            poolsEql(ConstTypeId, &expected.type_pool, &actual.type_pool) and
            poolsEql(TypeField, &expected.field_pool, &actual.field_pool) and
            poolsEql(TypeTag, &expected.tag_pool, &actual.tag_pool) and
            poolsEql(TypeDeclaredField, &expected.declared_field_pool, &actual.declared_field_pool);
    }

    fn poolsEql(comptime T: type, left: *const collections.SafeList(T), right: *const collections.SafeList(T)) bool {
        const left_items = left.items();
        const right_items = right.items();
        if (left_items.len != right_items.len) return false;
        for (left_items, right_items) |a, b| {
            if (!std.meta.eql(a, b)) return false;
        }
        return true;
    }

    const NameTranslation = struct {
        source: *const names.NameStore,
        target: *names.NameStore,
        known: *Translation,
    };

    /// One step of cloning a type node, in the order a direct walk takes
    /// it: components are cloned, names translated, and spans appended in
    /// source order, so ids and interned names come out the same.
    const CloneOp = union(enum) {
        child: ConstTypeId,
        field_name: names.RecordFieldNameId,
        tag_name: names.TagNameId,
        default: ?TypeFieldDefault,
        def: TypeDef,
        /// Appends cloned components `start..start + len` as a type span.
        span: struct { start: u32, len: u32 },
    };

    /// A reserved type node whose components are being cloned. Results are
    /// kept in step order and read back in the same order when it is filled.
    const CloneFrame = struct {
        source_ty: ConstTypeId,
        out: ConstTypeId,
        ops: std.ArrayList(CloneOp) = .empty,
        next: usize = 0,
        types: std.ArrayList(ConstTypeId) = .empty,
        field_names: std.ArrayList(names.RecordFieldNameId) = .empty,
        tag_names: std.ArrayList(names.TagNameId) = .empty,
        defaults: std.ArrayList(?TypeFieldDefault) = .empty,
        def: ?TypeDef = null,
        spans: std.ArrayList(ConstRange) = .empty,

        fn deinit(self: *CloneFrame, allocator: Allocator) void {
            self.ops.deinit(allocator);
            self.types.deinit(allocator);
            self.field_names.deinit(allocator);
            self.tag_names.deinit(allocator);
            self.defaults.deinit(allocator);
            self.spans.deinit(allocator);
        }
    };

    fn cloneTypeFromInner(
        self: *ConstTypeStore,
        source: *const ConstTypeStore,
        name_translation: NameTranslation,
        root: ConstTypeId,
    ) Allocator.Error!ConstTypeId {
        const known = name_translation.known;
        var frames = std.ArrayList(CloneFrame).empty;
        defer {
            for (frames.items) |*frame| frame.deinit(self.allocator);
            frames.deinit(self.allocator);
        }
        const result = try self.startClone(source, root, known, &frames);
        while (frames.items.len > 0) {
            const top = frames.items.len - 1;
            const frame = &frames.items[top];
            if (frame.next < frame.ops.items.len) {
                const op = frame.ops.items[frame.next];
                frame.next += 1;
                switch (op) {
                    .child => |child| {
                        try frame.types.ensureUnusedCapacity(self.allocator, 1);
                        const cloned = try self.startClone(source, child, known, &frames);
                        frames.items[top].types.appendAssumeCapacity(cloned);
                    },
                    .field_name => |name| try frame.field_names.append(self.allocator, try translateRecordFieldName(name_translation, name)),
                    .tag_name => |name| try frame.tag_names.append(self.allocator, try translateTagName(name_translation, name)),
                    .default => |default| try frame.defaults.append(self.allocator, try translateFieldDefault(name_translation, default)),
                    .def => |def| frame.def = try translateTypeDef(name_translation, def),
                    .span => |range| try frame.spans.append(self.allocator, try self.appendTypeSpan(frame.types.items[range.start..][0..range.len])),
                }
                continue;
            }
            var finished = frames.pop().?;
            defer finished.deinit(self.allocator);
            try self.finishClone(source, &finished);
        }
        return result;
    }

    /// Reserves the clone of `ty`, filling it at once when it has no
    /// components and pushing the frame that clones them otherwise.
    fn startClone(
        self: *ConstTypeStore,
        source: *const ConstTypeStore,
        ty: ConstTypeId,
        known: *Translation,
        frames: *std.ArrayList(CloneFrame),
    ) Allocator.Error!ConstTypeId {
        if (known.types.get(ty)) |existing| return existing;

        const out = try self.reserve();
        try known.types.put(known.allocator, ty, out);

        var frame = CloneFrame{ .source_ty = ty, .out = out };
        errdefer frame.deinit(self.allocator);
        const ops = &frame.ops;
        switch (source.get(ty)) {
            .primitive => |primitive| {
                try self.fill(out, .{ .primitive = primitive });
                return out;
            },
            .zst => {
                try self.fill(out, .zst);
                return out;
            },
            .erased => |erased| {
                try self.fill(out, .{ .erased = erased });
                return out;
            },
            .list, .box => |elem| try ops.append(self.allocator, .{ .child = elem }),
            .tuple => |span| for (source.typeSpan(span)) |child| try ops.append(self.allocator, .{ .child = child }),
            .func => |function| {
                const args = source.typeSpan(function.args);
                for (args) |arg| try ops.append(self.allocator, .{ .child = arg });
                try ops.append(self.allocator, .{ .span = .{ .start = 0, .len = @intCast(args.len) } });
                try ops.append(self.allocator, .{ .child = function.ret });
            },
            .record => |span| for (source.fieldSpan(span)) |field| {
                try ops.append(self.allocator, .{ .field_name = field.name });
                try ops.append(self.allocator, .{ .child = field.ty });
                if (field.value_ty.get()) |value_ty| try ops.append(self.allocator, .{ .child = value_ty });
                try ops.append(self.allocator, .{ .default = field.default.get() });
            },
            .tag_union => |span| {
                var cloned: u32 = 0;
                for (source.tagSpan(span)) |tag| {
                    const payloads = source.typeSpan(tag.payloads);
                    for (payloads) |payload| try ops.append(self.allocator, .{ .child = payload });
                    try ops.append(self.allocator, .{ .tag_name = tag.name });
                    try ops.append(self.allocator, .{ .tag_name = tag.checked_name });
                    try ops.append(self.allocator, .{ .span = .{ .start = cloned, .len = @intCast(payloads.len) } });
                    cloned += @intCast(payloads.len);
                }
            },
            .named => |named| {
                const args = source.typeSpan(named.args);
                for (args) |arg| try ops.append(self.allocator, .{ .child = arg });
                for (source.declaredFieldSpan(named.declared_order)) |entry| switch (entry) {
                    .named => |name| try ops.append(self.allocator, .{ .field_name = name }),
                    .padding => |padding| try ops.append(self.allocator, .{ .child = padding }),
                };
                try ops.append(self.allocator, .{ .def = named.def });
                try ops.append(self.allocator, .{ .span = .{ .start = 0, .len = @intCast(args.len) } });
                if (named.backing.get()) |backing| try ops.append(self.allocator, .{ .child = backing.ty });
            },
        }
        try frames.append(self.allocator, frame);
        return out;
    }

    /// Fills a reserved clone from its components' results, read back in
    /// the order `startClone` listed their steps.
    fn finishClone(self: *ConstTypeStore, source: *const ConstTypeStore, frame: *const CloneFrame) Allocator.Error!void {
        const types = frame.types.items;
        const cloned: ConstType = switch (source.get(frame.source_ty)) {
            .primitive, .zst, .erased => unreachable, // startClone fills leaf types directly and pushes no frame for them
            .list => .{ .list = types[0] },
            .box => .{ .box = types[0] },
            .tuple => .{ .tuple = try self.appendTypeSpan(types) },
            .func => .{ .func = .{ .args = frame.spans.items[0], .ret = types[types.len - 1] } },
            .record => |span| blk: {
                const fields = source.fieldSpan(span);
                const cloned_fields = try self.allocator.alloc(TypeField, fields.len);
                defer self.allocator.free(cloned_fields);
                var type_cursor: usize = 0;
                for (fields, 0..) |field, i| {
                    const field_ty = types[type_cursor];
                    type_cursor += 1;
                    const value_ty: ?ConstTypeId = if (field.value_ty.get() != null) value: {
                        defer type_cursor += 1;
                        break :value types[type_cursor];
                    } else null;
                    cloned_fields[i] = .{
                        .name = frame.field_names.items[i],
                        .ty = field_ty,
                        .value_ty = .of(value_ty),
                        .default = .of(frame.defaults.items[i]),
                    };
                }
                break :blk .{ .record = try self.appendFieldSpan(cloned_fields) };
            },
            .tag_union => |span| blk: {
                const tags = source.tagSpan(span);
                const cloned_tags = try self.allocator.alloc(TypeTag, tags.len);
                defer self.allocator.free(cloned_tags);
                for (cloned_tags, 0..) |*tag, i| tag.* = .{
                    .name = frame.tag_names.items[2 * i],
                    .checked_name = frame.tag_names.items[2 * i + 1],
                    .payloads = frame.spans.items[i],
                };
                break :blk .{ .tag_union = try self.appendTagSpan(cloned_tags) };
            },
            .named => |named| blk: {
                const args_len = source.typeSpan(named.args).len;
                const declared = source.declaredFieldSpan(named.declared_order);
                const cloned_declared = try self.allocator.alloc(TypeDeclaredField, declared.len);
                defer self.allocator.free(cloned_declared);
                var type_cursor: usize = args_len;
                var name_cursor: usize = 0;
                for (declared, 0..) |entry, i| {
                    cloned_declared[i] = switch (entry) {
                        .named => named_field: {
                            defer name_cursor += 1;
                            break :named_field .{ .named = frame.field_names.items[name_cursor] };
                        },
                        .padding => padding: {
                            defer type_cursor += 1;
                            break :padding .{ .padding = types[type_cursor] };
                        },
                    };
                }
                break :blk .{ .named = .{
                    .named_type = named.named_type,
                    .def = frame.def.?,
                    .kind = named.kind,
                    .builtin_owner = named.builtin_owner,
                    .args = frame.spans.items[0],
                    .backing = .of(if (named.backing.get()) |backing| .{
                        .ty = types[type_cursor],
                        .use = backing.use,
                        .authority = backing.authority,
                    } else null),
                    .declared_order = try self.appendDeclaredFieldSpan(cloned_declared),
                } };
            },
        };
        try self.fill(frame.out, cloned);
    }

    fn translateRecordFieldName(translation: NameTranslation, id: names.RecordFieldNameId) Allocator.Error!names.RecordFieldNameId {
        const known = &translation.known.record_field_names;
        if (known.get(id)) |existing| return existing;
        const translated = try translation.target.internRecordFieldLabel(translation.source.recordFieldLabelText(id));
        try known.put(translation.known.allocator, id, translated);
        return translated;
    }

    fn translateTagName(translation: NameTranslation, id: names.TagNameId) Allocator.Error!names.TagNameId {
        const known = &translation.known.tag_names;
        if (known.get(id)) |existing| return existing;
        const translated = try translation.target.internTagLabel(translation.source.tagLabelText(id));
        try known.put(translation.known.allocator, id, translated);
        return translated;
    }

    fn translateTypeName(translation: NameTranslation, id: names.TypeNameId) Allocator.Error!names.TypeNameId {
        const known = &translation.known.type_names;
        if (known.get(id)) |existing| return existing;
        const translated = try translation.target.internTypeName(translation.source.typeNameText(id));
        try known.put(translation.known.allocator, id, translated);
        return translated;
    }

    fn translateModuleIdentity(translation: NameTranslation, id: names.ModuleIdentityId) Allocator.Error!names.ModuleIdentityId {
        const known = &translation.known.module_identities;
        if (known.get(id)) |existing| return existing;
        const translated = try translation.target.internModuleIdentity(translation.source.moduleIdentityBytes(id));
        try known.put(translation.known.allocator, id, translated);
        return translated;
    }

    fn translateFieldDefault(translation: NameTranslation, default: ?TypeFieldDefault) Allocator.Error!?TypeFieldDefault {
        const field_default = default orelse return null;
        return .{
            .module = try translateModuleIdentity(translation, field_default.module),
            .expr_node = field_default.expr_node,
        };
    }

    fn translateTypeDef(translation: NameTranslation, def: TypeDef) Allocator.Error!TypeDef {
        return .{
            .module = try translateModuleIdentity(translation, def.module),
            .type_name = try translateTypeName(translation, def.type_name),
            .source_decl = def.source_decl,
        };
    }

    pub const Serialized = extern struct {
        types: artifact_serialize.SerializedSlice(StoredConstType) = .{},
        named_pool: artifact_serialize.SerializedSlice(ConstNamedType) = .{},
        erased_pool: artifact_serialize.SerializedSlice(names.TypeDigest) = .{},
        type_pool: artifact_serialize.SerializedSlice(ConstTypeId) = .{},
        field_pool: artifact_serialize.SerializedSlice(TypeField) = .{},
        tag_pool: artifact_serialize.SerializedSlice(TypeTag) = .{},
        declared_field_pool: artifact_serialize.SerializedSlice(TypeDeclaredField) = .{},

        comptime {
            std.debug.assert(artifact_serialize.relocatablePointerCount(Serialized) == 7);
        }

        const Serde = artifact_serialize.SliceStoreSerde(ConstTypeStore, @This());
        pub const serialize = Serde.serialize;
        pub const deserializeWithAllocator = Serde.deserializeWithAllocator;
        pub const deserialize = Serde.deserializeWithAllocator;
    };

    /// Free the pools this store owns. A loaded store's pools borrow the
    /// relocated buffer, and a borrowed list frees nothing.
    pub fn deinit(self: *ConstTypeStore) void {
        self.types.deinit(self.allocator);
        self.named_pool.deinit(self.allocator);
        self.erased_pool.deinit(self.allocator);
        self.type_pool.deinit(self.allocator);
        self.field_pool.deinit(self.allocator);
        self.tag_pool.deinit(self.allocator);
        self.declared_field_pool.deinit(self.allocator);
        self.* = ConstTypeStore.init(self.allocator);
    }
};

/// Store of compile-time constants completed by checking finalization.
pub const ConstStore = struct {
    const VisitState = enum { unseen, active, done };

    allocator: Allocator,
    values: collections.SafeList(StoredValue),
    fns: collections.SafeList(StoredFn),
    /// Payloads of `.nominal` value nodes.
    nominal_pool: collections.SafeList(StoredNominal),
    /// Payloads of `.nested` function definitions.
    nested_fn_def_pool: collections.SafeList(NestedFnDef),
    /// Flat pool of `ConstNodeId`s for list/tuple/record/tag-payload ranges.
    node_pool: collections.SafeList(ConstNodeId),
    /// Flat pool of tag-name bytes.
    tag_name_pool: collections.SafeList(u8),
    /// Monomorphic type evidence for roots and function captures.
    type_store: ConstTypeStore,
    /// Flat pool of function captures.
    capture_pool: collections.SafeList(ConstCapture),
    /// Flat evidence vectors referenced by stored functions.
    evidence_pool: collections.SafeList(ConstFnEvidence),
    evidence_target_pool: collections.SafeList(ConstFnTargetEvidence),
    evidence_structural_pool: collections.SafeList(ConstFnStructuralEvidence),
    evidence_frame_pool: collections.SafeList(ConstFnEvidenceFrame),
    /// Flat pool of immutable backing bytes: strings', recipes' and failure
    /// messages'.
    blob_backing: collections.SafeList(u8),
    /// `ConstBlobDataId` -> range into `blob_backing`.
    blob_views: collections.SafeList(ConstRange),
    /// `ConstImageId` -> image.
    images: collections.SafeList(ConstImage),
    /// Flat pool of image blocks.
    image_bytes: collections.SafeList(u8),
    /// Flat pool of image pointer-word offsets.
    image_pointers: collections.SafeList(u32),
    /// Content index over the blobs, by their bytes: every blob is entered
    /// once, so equal bytes name one blob. Stored with the store, so a
    /// loaded store deduplicates new blobs against the ones it loaded.
    blob_index: collections.HashedProbeTable = .{},
    image_files: collections.SafeList(base.SourceDigest.Range) = .{},

    /// Compares a candidate's bytes with an indexed blob's.
    const BlobBytesContext = struct {
        store: *const ConstStore,
        bytes: []const u8,

        pub fn eql(self: BlobBytesContext, entry: u32) bool {
            // Local byte compare: `std.mem.eql` is banned in src/check.
            const stored = self.store.blobData(@fromBackingInt(entry));
            if (stored.len != self.bytes.len) return false;
            for (stored, self.bytes) |x, y| {
                if (x != y) return false;
            }
            return true;
        }
    };

    fn blobHash(bytes: []const u8) u32 {
        return @truncate(std.hash.Wyhash.hash(0, bytes));
    }

    pub fn init(allocator: Allocator) ConstStore {
        return .{
            .allocator = allocator,
            .values = .{},
            .fns = .{},
            .nominal_pool = .{},
            .nested_fn_def_pool = .{},
            .node_pool = .{},
            .tag_name_pool = .{},
            .type_store = ConstTypeStore.init(allocator),
            .capture_pool = .{},
            .evidence_pool = .{},
            .evidence_target_pool = .{},
            .evidence_structural_pool = .{},
            .evidence_frame_pool = .{},
            .blob_backing = .{},
            .blob_views = .{},
            .images = .{},
            .image_bytes = .{},
            .image_pointers = .{},
        };
    }

    /// What an image is made of (`appendImage`).
    pub const ImageInput = struct {
        bytes: []const u8,
        pointers: []const u32,
        files: []const base.SourceDigest.Range = &.{},
        alignment: u32,
        root_size: u32,
        root_type: ConstTypeId,
        layout_digest: [32]u8,
    };

    /// The digest of an image: of its layout digest, block and pointer
    /// offsets. It names the block, not the value: two values with the same
    /// layout and bytes at different types (`[A, B]` and `[C, D]`, or two
    /// nominal types with one backing) share it, and `ValueHasher` names the
    /// type beside it.
    pub fn imageDigest(input: ImageInput) [32]u8 {
        var hasher = base.Sha256.init(.{});
        hasher.update("roc.const.image.v3");
        hasher.update(&input.layout_digest);
        hasher.update(std.mem.asBytes(&input.root_size));
        hasher.update(std.mem.asBytes(&@as(u64, input.bytes.len)));
        hasher.update(input.bytes);
        hasher.update(std.mem.asBytes(&@as(u64, input.pointers.len)));
        for (input.pointers) |offset| hasher.update(std.mem.asBytes(&offset));
        return hasher.finalResult();
    }

    /// Store an image as the value of a new node, computing its digest.
    pub fn appendImage(self: *ConstStore, input: ImageInput) Allocator.Error!ConstNodeId {
        const image_id = try self.appendImageData(input);
        const node = try self.reserve();
        self.values.items()[@backingInt(node)] = .{ .image = image_id };
        return node;
    }

    /// Store an image as the value of `node`, a node `reserve` returned: a
    /// part holding no function of a value that holds one.
    pub fn fillImage(self: *ConstStore, node: ConstNodeId, input: ImageInput) Allocator.Error!void {
        const slot_index = @backingInt(node);
        if (self.values.items()[slot_index] != .pending) constStoreInvariant("const node filled more than once");
        const image_id = try self.appendImageData(input);
        self.values.items()[slot_index] = .{ .image = image_id };
    }

    /// The image `node` holds, when it is a value stored as an image.
    pub fn imageOf(self: *const ConstStore, node: ConstNodeId) ?ConstImageId {
        return switch (self.values.items()[@backingInt(node)]) {
            .image => |image_id| image_id,
            .pending, .list, .box, .tuple, .record, .crash, .checked_error, .tag, .nominal, .fn_value, .boxy_fn => null,
        };
    }

    /// Store an image, computing its digest.
    pub fn appendImageData(self: *ConstStore, input: ImageInput) Allocator.Error!ConstImageId {
        if (builtin.mode == .debug) {
            if (input.root_size > input.bytes.len) constStoreInvariant("an image's root is larger than its block");
            var previous: ?u32 = null;
            for (input.pointers) |offset| {
                if (previous) |before| if (offset <= before) constStoreInvariant("an image's pointer words are not ascending");
                if (@as(usize, offset) + image_word_size > input.bytes.len) constStoreInvariant("an image's pointer word is past its block");
                if (std.mem.readInt(u64, input.bytes[offset..][0..image_word_size], .little) > input.bytes.len) constStoreInvariant("an image's pointer is past its block");
                previous = offset;
            }
        }
        const bytes = try artifact_serialize.appendSpan(ConstRange, u8, &self.image_bytes, self.allocator, input.bytes);
        const pointers = try artifact_serialize.appendSpan(ConstRange, u32, &self.image_pointers, self.allocator, input.pointers);
        const files = try artifact_serialize.appendSpan(ConstRange, base.SourceDigest.Range, &self.image_files, self.allocator, input.files);
        const image_id: ConstImageId = @fromBackingInt(std.math.cast(u32, self.images.items().len) orelse return error.OutOfMemory);
        _ = try self.images.append(self.allocator, .{
            .bytes = bytes,
            .pointers = pointers,
            .files = files,
            .alignment = input.alignment,
            .root_size = input.root_size,
            .root_type = input.root_type,
            .layout_digest = input.layout_digest,
            .digest = imageDigest(input),
        });
        return image_id;
    }

    /// The image `id`, its pools resolved.
    pub fn image(self: *const ConstStore, id: ConstImageId) ConstImageView {
        const stored = self.images.items()[@backingInt(id)];
        return .{
            .bytes = self.image_bytes.items()[stored.bytes.start .. stored.bytes.start + stored.bytes.len],
            .pointers = self.image_pointers.items()[stored.pointers.start .. stored.pointers.start + stored.pointers.len],
            .files = self.image_files.items()[stored.files.start .. stored.files.start + stored.files.len],
            .alignment = stored.alignment,
            .root_size = stored.root_size,
            .root_type = stored.root_type,
            .layout_digest = stored.layout_digest,
            .digest = stored.digest,
        };
    }

    /// The literal form of image `id` (`ImageLiteral`), read through its
    /// root type, whose tag names are in its module's name store; null for a
    /// value that has none.
    pub fn imageLiteral(self: *const ConstStore, id: ConstImageId) ?ImageLiteral {
        const view = self.image(id);
        const bytes = view.rootBytes();
        var ty = view.root_type;
        while (true) switch (self.type_store.get(ty)) {
            .named => |named| ty = (named.backing.get() orelse return null).ty,
            .primitive => |primitive| return switch (primitive) {
                .str => blk: {
                    const text = view.strAt(0);
                    break :blk .{ .str = .{
                        .bytes = text,
                        .capacity = view.strCapacityAt(0),
                        .image = id,
                        .file = if (text.len == 0) null else view.fileAt(@intCast(@intFromPtr(text.ptr) - @intFromPtr(view.bytes.ptr)), text.len),
                    } };
                },
                .u8 => .{ .scalar = .{ .u8 = bytes[0] } },
                .i8 => .{ .scalar = .{ .i8 = @bitCast(bytes[0]) } },
                .u16 => .{ .scalar = .{ .u16 = std.mem.readInt(u16, bytes[0..2], .little) } },
                .i16 => .{ .scalar = .{ .i16 = std.mem.readInt(i16, bytes[0..2], .little) } },
                .u32 => .{ .scalar = .{ .u32 = std.mem.readInt(u32, bytes[0..4], .little) } },
                .i32 => .{ .scalar = .{ .i32 = std.mem.readInt(i32, bytes[0..4], .little) } },
                .u64 => .{ .scalar = .{ .u64 = std.mem.readInt(u64, bytes[0..8], .little) } },
                .i64 => .{ .scalar = .{ .i64 = std.mem.readInt(i64, bytes[0..8], .little) } },
                .u128 => .{ .scalar = .{ .u128 = std.mem.readInt(u128, bytes[0..16], .little) } },
                .i128 => .{ .scalar = .{ .i128 = std.mem.readInt(i128, bytes[0..16], .little) } },
                .f32 => .{ .scalar = .{ .f32_bits = std.mem.readInt(u32, bytes[0..4], .little) } },
                .f64 => .{ .scalar = .{ .f64_bits = std.mem.readInt(u64, bytes[0..8], .little) } },
                .dec => .{ .scalar = .{ .dec_bits = std.mem.readInt(i128, bytes[0..16], .little) } },
                // Bool is a named tag union in a stored type.
                .bool => constStoreInvariant("a stored type holds a primitive Bool"),
                // A vector's scalar is its 128 bits.
                .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .{ .scalar = .{ .u128 = std.mem.readInt(u128, bytes[0..16], .little) } },
            },
            .tag_union => |range| {
                const tags = self.type_store.tagSpan(range);
                // The union's every payload is zero-sized exactly when its
                // value is its discriminant alone.
                if (bytes.len != layout_shape.discriminantSize(tags.len)) return null;
                // The discriminant is the index of the tag among the union's
                // tags in byte-wise name order, which is the order a stored
                // tag union lists them in; a union of one tag has none.
                const index: usize = switch (bytes.len) {
                    0 => 0,
                    1 => bytes[0],
                    2 => std.mem.readInt(u16, bytes[0..2], .little),
                    else => constStoreInvariant("a discriminant-only tag union's image is wider than its discriminant"),
                };
                if (index >= tags.len) constStoreInvariant("an image's discriminant names no tag of its type");
                const tag = tags[index];
                if (tag.payloads.len != 0) return null;
                return .{ .tag = tag.name };
            },
            .record, .tuple, .list, .box, .func, .erased, .zst => return null,
        };
    }

    /// The primitive image `id`'s root type is, through any named types, or
    /// null when it is not one.
    pub fn imageRootPrimitive(self: *const ConstStore, id: ConstImageId) ?Primitive {
        var ty = self.image(id).root_type;
        while (true) switch (self.type_store.get(ty)) {
            .named => |named| ty = (named.backing.get() orelse return null).ty,
            .primitive => |primitive| return primitive,
            .record, .tuple, .tag_union, .list, .box, .func, .erased, .zst => return null,
        };
    }

    fn appendNodes(self: *ConstStore, nodes: []const ConstNodeId) Allocator.Error!ConstRange {
        return artifact_serialize.appendSpan(ConstRange, ConstNodeId, &self.node_pool, self.allocator, nodes);
    }

    pub fn reserve(self: *ConstStore) Allocator.Error!ConstNodeId {
        const id: ConstNodeId = @fromBackingInt(std.math.cast(u32, self.values.items().len) orelse return error.OutOfMemory);
        _ = try self.values.append(self.allocator, .pending);
        return id;
    }

    /// Store `value` at `id`. Any slices in `value` are copied into the store's
    /// pools; the caller retains ownership of the input slices and frees them.
    pub fn fill(self: *ConstStore, id: ConstNodeId, value: ConstValue) Allocator.Error!void {
        const slot = &self.values.items()[@backingInt(id)];
        if (slot.* != .pending) constStoreInvariant("const node filled more than once");
        slot.* = try self.storeValue(value);
    }

    fn storeValue(self: *ConstStore, value: ConstValue) Allocator.Error!StoredValue {
        return switch (value) {
            // `reserve` writes the `.pending` placeholder directly; `fill` always supplies
            // a concrete value, so filling a node *with* `.pending` is an invariant break.
            .pending => constStoreInvariant("cannot fill a const node with a pending value"),
            .image => constStoreInvariant("an image is stored by appendImage, which computes its digest"),
            .crash => |s| .{ .crash = s },
            .checked_error => |s| .{ .checked_error = s },
            .box => |n| .{ .box = n },
            .nominal => |n| blk: {
                const index: u32 = std.math.cast(u32, self.nominal_pool.items().len) orelse return error.OutOfMemory;
                _ = try self.nominal_pool.append(self.allocator, .{ .named_type = n.named_type, .backing = n.backing });
                break :blk .{ .nominal = index };
            },
            .fn_value => |f| .{ .fn_value = f },
            .boxy_fn => |function| .{ .boxy_fn = .{ .recipe = function.recipe, .captures = try self.appendNodes(function.captures) } },
            .list => |list| blk: {
                if (list.capacity < list.items.len) constStoreInvariant("list capacity is below its length");
                break :blk .{ .list = .{
                    .items = try self.appendNodes(list.items),
                    .capacity = list.capacity,
                } };
            },
            .tuple => |items| .{ .tuple = try self.appendNodes(items) },
            .record => |items| .{ .record = try self.appendNodes(items) },
            .tag => |tag| blk: {
                const name_range = try artifact_serialize.appendSpan(ConstRange, u8, &self.tag_name_pool, self.allocator, tag.tag_name);
                const payloads_range = try self.appendNodes(tag.payloads);
                break :blk .{ .tag = .{ .tag_name = name_range, .payloads = payloads_range } };
            },
        };
    }

    pub fn append(self: *ConstStore, value: ConstValue) Allocator.Error!ConstNodeId {
        const id = try self.reserve();
        try self.fill(id, value);
        return id;
    }

    /// Store `fn_value`; its `captures` are copied into the pool. The caller
    /// retains ownership of the input `captures` slice and frees it.
    pub fn appendFn(self: *ConstStore, fn_value: ConstFn) Allocator.Error!ConstFnId {
        try validateEvidenceFrames(self.allocator, fn_value);
        const id: ConstFnId = @fromBackingInt(std.math.cast(u32, self.fns.items().len) orelse return error.OutOfMemory);
        const captures_range = try artifact_serialize.appendSpan(ConstRange, ConstCapture, &self.capture_pool, self.allocator, fn_value.captures);
        const evidence_range = try artifact_serialize.appendSpan(ConstRange, ConstFnEvidence, &self.evidence_pool, self.allocator, fn_value.evidence.nodes);
        const evidence_targets = try artifact_serialize.appendSpan(ConstRange, ConstFnTargetEvidence, &self.evidence_target_pool, self.allocator, fn_value.evidence.targets);
        const stored_structurals = try self.allocator.alloc(ConstFnStructuralEvidence, fn_value.evidence.structurals.len);
        defer self.allocator.free(stored_structurals);
        for (stored_structurals, fn_value.evidence.structurals) |*stored, structural| stored.* = structural.storedForm();
        const evidence_structurals = try artifact_serialize.appendSpan(ConstRange, ConstFnStructuralEvidence, &self.evidence_structural_pool, self.allocator, stored_structurals);
        const evidence_frames = try artifact_serialize.appendSpan(ConstRange, ConstFnEvidenceFrame, &self.evidence_frame_pool, self.allocator, fn_value.evidence_frames);
        const fn_def: StoredFnDef = switch (fn_value.fn_def) {
            .nested => |nested| blk: {
                const index: u32 = std.math.cast(u32, self.nested_fn_def_pool.items().len) orelse return error.OutOfMemory;
                _ = try self.nested_fn_def_pool.append(self.allocator, nested);
                break :blk .{ .nested = index };
            },
            inline .local_template, .imported_template, .local_hosted, .imported_hosted, .checked_generated, .parser_runtime, .encoder_for_runtime => |payload, tag| @unionInit(StoredFnDef, @tagName(tag), payload),
        };
        _ = try self.fns.append(self.allocator, .{
            .fn_def = fn_def,
            .source_fn_ty = fn_value.source_fn_ty,
            .source_fn_key = fn_value.source_fn_key,
            .owner_fn_ty = .of(fn_value.owner_fn_ty),
            .captures = captures_range,
            .evidence = evidence_range,
            .evidence_targets = evidence_targets,
            .evidence_structurals = evidence_structurals,
            .evidence_frames = evidence_frames,
            .evidence_frame_head = .of(fn_value.evidence_frame_head),
        });
        return id;
    }

    /// Debug-only check of a compiler invariant; release builds skip it
    /// along with the scratch allocation it needs.
    fn validateEvidenceFrames(allocator: Allocator, fn_value: ConstFn) Allocator.Error!void {
        if (builtin.mode != .debug) return;
        if (!try evidenceFramesValid(allocator, fn_value)) {
            constStoreInvariant("stored function evidence frames were not one explicit lexical chain");
        }
    }

    fn evidenceFramesValid(allocator: Allocator, fn_value: ConstFn) Allocator.Error!bool {
        if (fn_value.evidence_frames.len == 0) {
            return switch (fn_value.fn_def) {
                .parser_runtime, .encoder_for_runtime => fn_value.evidence_frame_head == null and fn_value.evidence.nodes.len == 0,
                .local_template,
                .imported_template,
                .nested,
                .local_hosted,
                .imported_hosted,
                .checked_generated,
                => false,
            };
        }
        // Frames `0..=head` are the function's own lexical chain. Any frames
        // after the head are a second chain, rooted right after it: the
        // evidence of the template that declares the local procedures of
        // another template the function reaches.
        const head = fn_value.evidence_frame_head orelse return false;
        if (head >= fn_value.evidence_frames.len) return false;

        var cursor: usize = 0;
        for (fn_value.evidence_frames, 0..) |frame, index| {
            if (index == 0 or index == head + 1) {
                if (frame.scope() != .root or frame.parent != .none) return false;
            } else {
                switch (frame.scope()) {
                    .root => return false,
                    .generalized => {},
                }
                const parent = frame.parent.get() orelse return false;
                if (parent != index - 1) return false;
            }
            if (frame.roots_start != cursor) return false;
            cursor = try evidenceVectorEnd(allocator, fn_value.evidence, cursor, frame.roots_len) orelse return false;
        }
        return cursor == fn_value.evidence.nodes.len;
    }

    /// The end of a vector of `count` evidence trees starting at `start`, or
    /// null when a nested vector's declared subtree length disagrees with its
    /// entries. Open nested vectors are kept on an explicit stack.
    /// Callers validate node target/structural indices before this topology walk.
    pub fn evidenceVectorEnd(allocator: Allocator, evidence: ConstFnEvidenceVector, start: usize, count: u32) Allocator.Error!?usize {
        const nodes = evidence.nodes;
        const Open = struct {
            remaining: u32,
            /// Where a nested vector's entries start, and how many nodes they
            /// must span; null for the outermost vector.
            nested: ?struct { start: usize, subtree_len: u32 },
        };
        var open = std.ArrayList(Open).empty;
        defer open.deinit(allocator);
        try open.append(allocator, .{ .remaining = count, .nested = null });
        var cursor = start;
        while (open.items.len > 0) {
            const top = &open.items[open.items.len - 1];
            if (top.remaining == 0) {
                const done = open.pop().?;
                if (done.nested) |nested| {
                    if (cursor - nested.start != nested.subtree_len) return null;
                }
                continue;
            }
            top.remaining -= 1;
            if (cursor >= nodes.len) return null;
            const node = nodes[cursor];
            cursor += 1;
            // A node's nested vector precedes its callable contracts and
            // forwarded evidence, so those wait beneath it on the stack.
            const contracts = evidence.trailingTrees(node);
            if (contracts != 0) try open.append(allocator, .{ .remaining = contracts, .nested = null });
            switch (node) {
                .target => |target| {
                    switch (evidence.target(target).nested) {
                        .resolved => |nested| try open.append(allocator, .{
                            .remaining = nested.count,
                            .nested = .{ .start = cursor, .subtree_len = nested.subtree_len },
                        }),
                        .from_callable => {},
                    }
                },
                .structural, .from_callable, .from_scheme, .unreachable_value, .checked_error => {},
            }
        }
        return cursor;
    }

    test "callable-derived function evidence has no flattened child vector" {
        const targets = [_]ConstFnTargetEvidence{.{
            .view = .{},
            .method = undefined,
            .method_callable_key = .{},
            .instantiation = null,
            .nested = .from_callable,
        }};
        const nodes = [_]ConstFnEvidence{.{ .target = 0 }};
        try std.testing.expectEqual(@as(?usize, 1), try evidenceVectorEnd(std.testing.allocator, .{ .nodes = &nodes, .targets = &targets }, 0, 1));
    }

    test "issue 11737: stored evidence validates callable contract topology" {
        const nodes = [_]ConstFnEvidence{
            .{ .from_callable = .{ .callable_contracts = 1 } },
            .{ .from_callable = .{ .callable_contracts = 1 } },
            .checked_error,
            .unreachable_value,
        };
        try std.testing.expectEqual(@as(?usize, 4), try evidenceVectorEnd(std.testing.allocator, .{ .nodes = &nodes }, 0, 2));
        try std.testing.expectEqual(@as(?usize, null), try evidenceVectorEnd(std.testing.allocator, .{ .nodes = nodes[0..2] }, 0, 1));
        try std.testing.expectEqual(@as(?usize, null), try evidenceVectorEnd(std.testing.allocator, .{ .nodes = &nodes }, 0, 3));
    }

    /// Writable space for `len` candidate blob bytes at the end of the blob
    /// backing. `commitBlobData` interns what the caller writes there exactly
    /// as `addBlobData` interns a copy of it; nothing else may touch the blob
    /// table in between.
    pub fn reserveBlobData(self: *ConstStore, len: usize) Allocator.Error![]u8 {
        const start: usize = self.blob_backing.length;
        try self.blob_backing.resize(self.allocator, start + len);
        return self.blob_backing.items()[start..];
    }

    /// Intern the `len` bytes written into the space `reserveBlobData`
    /// returned, releasing that space when equal bytes are already interned.
    pub fn commitBlobData(self: *ConstStore, len: usize) Allocator.Error!ConstBlobDataId {
        const start = self.blob_backing.items().len - len;
        errdefer self.blob_backing.shrinkRetainingCapacity(start);
        const bytes = self.blob_backing.items()[start..];
        const hash = blobHash(bytes);
        if (self.blob_index.find(hash, BlobBytesContext{ .store = self, .bytes = bytes })) |existing| {
            self.blob_backing.shrinkRetainingCapacity(start);
            return @fromBackingInt(existing);
        }

        const raw_id = std.math.cast(u32, self.blob_views.items().len) orelse return error.OutOfMemory;
        // An empty blob owns no backing, as `artifact_serialize.appendSpan`
        // records it.
        const view: ConstRange = if (len == 0) .{ .start = 0, .len = 0 } else .{
            .start = std.math.cast(u32, start) orelse return error.OutOfMemory,
            .len = std.math.cast(u32, len) orelse return error.OutOfMemory,
        };
        _ = try self.blob_views.append(self.allocator, view);
        errdefer _ = self.blob_views.pop();
        try self.blob_index.insertNew(self.allocator, hash, raw_id);
        return @fromBackingInt(raw_id);
    }

    pub fn addBlobData(self: *ConstStore, bytes: []const u8) Allocator.Error!ConstBlobDataId {
        const hash = blobHash(bytes);
        if (self.blob_index.find(hash, BlobBytesContext{ .store = self, .bytes = bytes })) |existing| return @fromBackingInt(existing);

        const raw_id = std.math.cast(u32, self.blob_views.items().len) orelse return error.OutOfMemory;
        const backing_len = self.blob_backing.items().len;
        const view = try artifact_serialize.appendSpan(ConstRange, u8, &self.blob_backing, self.allocator, bytes);
        errdefer self.blob_backing.shrinkRetainingCapacity(backing_len);
        _ = try self.blob_views.append(self.allocator, view);
        errdefer _ = self.blob_views.pop();
        try self.blob_index.insertNew(self.allocator, hash, raw_id);
        return @fromBackingInt(raw_id);
    }

    fn nodeSlice(self: *const ConstStore, range: ConstRange) []const ConstNodeId {
        return self.node_pool.items()[range.start .. range.start + range.len];
    }

    /// How many nodes the store holds; every node id is below it.
    pub fn nodeCount(self: *const ConstStore) usize {
        return self.values.items().len;
    }

    pub fn get(self: *const ConstStore, id: ConstNodeId) ConstValue {
        return switch (self.values.items()[@backingInt(id)]) {
            .pending => .pending,
            .image => |image_id| .{ .image = image_id },
            .crash => |s| .{ .crash = s },
            .checked_error => |s| .{ .checked_error = s },
            .box => |n| .{ .box = n },
            .nominal => |index| blk: {
                const n = self.nominal_pool.items()[index];
                break :blk .{ .nominal = .{ .named_type = n.named_type, .backing = n.backing } };
            },
            .fn_value => |f| .{ .fn_value = f },
            .boxy_fn => |function| .{ .boxy_fn = .{ .recipe = function.recipe, .captures = self.nodeSlice(function.captures) } },
            .list => |list| .{ .list = .{
                .items = self.nodeSlice(list.items),
                .capacity = list.capacity,
            } },
            .tuple => |r| .{ .tuple = self.nodeSlice(r) },
            .record => |r| .{ .record = self.nodeSlice(r) },
            .tag => |tag| .{ .tag = .{
                .tag_name = self.tag_name_pool.items()[tag.tag_name.start .. tag.tag_name.start + tag.tag_name.len],
                .payloads = self.nodeSlice(tag.payloads),
            } },
        };
    }

    pub fn getFn(self: *const ConstStore, id: ConstFnId) ConstFn {
        const stored = self.fns.items()[@backingInt(id)];
        return .{
            .fn_def = switch (stored.fn_def) {
                .nested => |index| .{ .nested = self.nested_fn_def_pool.items()[index] },
                inline .local_template, .imported_template, .local_hosted, .imported_hosted, .checked_generated, .parser_runtime, .encoder_for_runtime => |payload, tag| @unionInit(FnDef, @tagName(tag), payload),
            },
            .source_fn_ty = stored.source_fn_ty,
            .source_fn_key = stored.source_fn_key,
            .owner_fn_ty = stored.owner_fn_ty.get(),
            .captures = self.capture_pool.items()[stored.captures.start .. stored.captures.start + stored.captures.len],
            .evidence = .{
                .nodes = self.evidence_pool.items()[stored.evidence.start .. stored.evidence.start + stored.evidence.len],
                .targets = self.evidence_target_pool.items()[stored.evidence_targets.start .. stored.evidence_targets.start + stored.evidence_targets.len],
                .structurals = self.evidence_structural_pool.items()[stored.evidence_structurals.start .. stored.evidence_structurals.start + stored.evidence_structurals.len],
            },
            .evidence_frames = self.evidence_frame_pool.items()[stored.evidence_frames.start .. stored.evidence_frames.start + stored.evidence_frames.len],
            .evidence_frame_head = stored.evidence_frame_head.get(),
        };
    }

    pub fn blobData(self: *const ConstStore, id: ConstBlobDataId) []const u8 {
        const index = @backingInt(id);
        if (@import("builtin").mode == .debug and index >= self.blob_views.items().len) {
            constStoreInvariant("blob backing id is out of range");
        }
        const view = self.blob_views.items()[index];
        return self.blob_backing.items()[view.start .. view.start + view.len];
    }

    /// Relocatable serialized form. Every field is a `SafeList`-equivalent POD
    /// slice, so the store relocates with a fixed number of base-pointer fixups.
    pub const Serialized = extern struct {
        values: artifact_serialize.SerializedSlice(StoredValue) = .{},
        fns: artifact_serialize.SerializedSlice(StoredFn) = .{},
        nominal_pool: artifact_serialize.SerializedSlice(StoredNominal) = .{},
        nested_fn_def_pool: artifact_serialize.SerializedSlice(NestedFnDef) = .{},
        node_pool: artifact_serialize.SerializedSlice(ConstNodeId) = .{},
        tag_name_pool: artifact_serialize.SerializedSlice(u8) = .{},
        type_store: ConstTypeStore.Serialized = .{},
        capture_pool: artifact_serialize.SerializedSlice(ConstCapture) = .{},
        evidence_pool: artifact_serialize.SerializedSlice(ConstFnEvidence) = .{},
        evidence_target_pool: artifact_serialize.SerializedSlice(ConstFnTargetEvidence) = .{},
        evidence_structural_pool: artifact_serialize.SerializedSlice(ConstFnStructuralEvidence) = .{},
        evidence_frame_pool: artifact_serialize.SerializedSlice(ConstFnEvidenceFrame) = .{},
        blob_backing: artifact_serialize.SerializedSlice(u8) = .{},
        blob_views: artifact_serialize.SerializedSlice(ConstRange) = .{},
        blob_index: collections.HashedProbeTable.Serialized = .{},
        images: artifact_serialize.SerializedSlice(ConstImage) = .{},
        image_bytes: artifact_serialize.SerializedSlice(u8) = .{},
        image_pointers: artifact_serialize.SerializedSlice(u32) = .{},
        image_files: artifact_serialize.SerializedSlice(base.SourceDigest.Range) = .{},

        comptime {
            // 17 value/function/image side lists + 7 nested type-store lists
            // + the blob index's cells.
            std.debug.assert(artifact_serialize.relocatablePointerCount(Serialized) == 25);
        }

        /// Every blob is indexed, so the index holds exactly as many entries
        /// as there are blobs. Constant time.
        pub fn validateShape(self: *const Serialized) error{CorruptArtifact}!void {
            if (self.blob_index.len != self.blob_views.len) return error.CorruptArtifact;
        }

        const Serde = artifact_serialize.SliceStoreSerde(ConstStore, @This());
        pub const serialize = Serde.serialize;
        pub const deserializeWithAllocator = Serde.deserializeWithAllocator;
        pub const deserialize = Serde.deserializeWithAllocator;
    };

    pub fn strBytes(self: *const ConstStore, str: ConstStr) []const u8 {
        return self.blobData(str);
    }

    /// Structural equality of two value graphs: scalars bitwise, blob and tag
    /// bytes, children in order, and named types by declaring module. A named
    /// type's checked occurrence (`named_type.ty`) is provenance, not value
    /// identity. An image is compared as its block, without the type it was
    /// stored at. Function values are never equal; no compared graph holds one.
    /// The walk's own tables live in `scratch`, never in either store's
    /// allocator, for the reason `ValueHasher` gives.
    pub fn graphEql(self: *const ConstStore, scratch: Allocator, root: ConstNodeId, other: *const ConstStore, other_root: ConstNodeId) Allocator.Error!bool {
        const Pair = struct { left: ConstNodeId, right: ConstNodeId };
        var seen = std.AutoHashMap(Pair, void).init(scratch);
        defer seen.deinit();
        var pending = std.ArrayList(Pair).empty;
        defer pending.deinit(scratch);
        try pending.append(scratch, .{ .left = root, .right = other_root });
        while (pending.pop()) |pair| {
            const entry = try seen.getOrPut(pair);
            if (entry.found_existing) continue;
            const left = self.get(pair.left);
            const right = other.get(pair.right);
            if (std.meta.activeTag(left) != std.meta.activeTag(right)) return false;
            switch (left) {
                .pending, .fn_value => return false,
                .image => |id| if (!sameBytes(&self.image(id).digest, &other.image(right.image).digest)) return false,
                .boxy_fn => |function| {
                    const right_function = right.boxy_fn;
                    if (!sameBytes(self.blobData(function.recipe), other.blobData(right_function.recipe))) return false;
                    if (function.captures.len != right_function.captures.len) return false;
                    for (function.captures, right_function.captures) |l, r| try pending.append(scratch, .{ .left = l, .right = r });
                },
                .crash => |str| if (!sameBytes(self.blobData(str), other.blobData(right.crash))) return false,
                .checked_error => |str| if (!sameBytes(self.blobData(str), other.blobData(right.checked_error))) return false,
                .box => |payload| try pending.append(scratch, .{ .left = payload, .right = right.box }),
                .nominal => |nominal| {
                    if (!std.meta.eql(nominal.named_type.module.bytes, right.nominal.named_type.module.bytes)) return false;
                    try pending.append(scratch, .{ .left = nominal.backing, .right = right.nominal.backing });
                },
                .list => |list| {
                    const right_list = right.list;
                    if (list.capacity != right_list.capacity) return false;
                    if (list.items.len != right_list.items.len) return false;
                    for (list.items, right_list.items) |l, r| try pending.append(scratch, .{ .left = l, .right = r });
                },
                inline .tuple, .record => |items, tag| {
                    const right_items = @field(right, @tagName(tag));
                    if (items.len != right_items.len) return false;
                    for (items, right_items) |l, r| try pending.append(scratch, .{ .left = l, .right = r });
                },
                .tag => |tag| {
                    if (!base.Ident.textEql(tag.tag_name, right.tag.tag_name) or tag.payloads.len != right.tag.payloads.len) return false;
                    for (tag.payloads, right.tag.payloads) |l, r| try pending.append(scratch, .{ .left = l, .right = r });
                },
            }
        }
        return true;
    }

    /// The modules a stored function's recipe names, by checked key: the
    /// recipe begins with their table (`postcheck.Boxy.StoredFn`).
    pub fn recipeModuleKeys(recipe: []const u8) []const [32]u8 {
        const count = std.mem.readInt(u32, recipe[0..4], .little);
        return @as([*]const [32]u8, @ptrCast(recipe[4..].ptr))[0..count];
    }

    /// The bytes of a stored function's recipe after its table of modules
    /// and the table of template positions that follows it: what names the
    /// function, its workers by identity. A template's position only
    /// locates it in the modules the recipe was stored with, which an edit
    /// elsewhere in its module moves, so it is no part of what the recipe
    /// names (`postcheck.Boxy.StoredFn`).
    pub fn recipeBody(recipe: []const u8) []const u8 {
        const positions_at = 4 + recipeModuleKeys(recipe).len * 32;
        const position_count = std.mem.readInt(u32, recipe[positions_at..][0..4], .little);
        return recipe[positions_at + 4 + @as(usize, position_count) * 4 ..];
    }

    /// Whether a `ValueHasher` hashes the types images were stored at.
    pub const ImageTypes = enum {
        hashed,
        /// Whatever the hash goes into already determines each image's type.
        determined,
    };

    /// Hashes stored values of one store by content: equal values at equal
    /// types feed equal bytes, whatever their node and type ids and wherever
    /// in their modules their types are declared. The values are ones a
    /// `.boxy` reader takes (`CompileTimeRoot.payloadFor`), whose functions
    /// are recipes.
    ///
    /// `Context` names what a value refers to outside the store.
    /// `moduleDigest(module: names.CheckedModuleDigest) [32]u8` gives the
    /// bytes naming a module, and `declarationOrdinal(module:
    /// names.CheckedModuleDigest, source_decl: u32) u32` the position of the
    /// nominal declaration at a statement of it among the module's
    /// declarations sharing its name.
    ///
    /// The walks' own tables live in `scratch`, never in the store's
    /// allocator: a completed store is read from any thread, while its
    /// allocator can be a single-threaded arena owned by its module (a
    /// reopened cache entry's evaluation columns, a pairing overlay).
    pub fn ValueHasher(comptime Context: type) type {
        return struct {
            const Self = @This();

            store: *const ConstStore,
            /// The names the store's types are written in.
            type_names: *const names.CanonicalNameStore,
            scratch: Allocator,
            context: Context,
            image_types: ImageTypes,
            /// The digest of each stored type hashed so far.
            types: collections.DenseMapUnmanaged(ConstTypeId, [32]u8) = .empty,
            /// The bytes of the type node being hashed.
            type_bytes: std.ArrayList(u8) = .empty,

            pub fn deinit(self: *Self) void {
                self.types.deinit(self.scratch);
                self.type_bytes.deinit(self.scratch);
            }

            /// Feed the value of `root` into `hasher`, shared nodes once each.
            pub fn hashNode(self: *Self, hasher: *base.Sha256, root: ConstNodeId) Allocator.Error!void {
                const store = self.store;
                // Most values are data alone, which is one node.
                if (store.imageOf(root)) |id| {
                    hashNodeTag(hasher, .image);
                    return try self.hashImage(hasher, id);
                }
                const scratch = self.scratch;
                var ordinals = collections.DenseMap(ConstNodeId, u32).init(scratch);
                defer ordinals.deinit();
                var next_ordinal: u32 = 0;
                var pending = std.ArrayList(ConstNodeId).empty;
                defer pending.deinit(scratch);
                try pending.append(scratch, root);
                while (pending.pop()) |node| {
                    const entry = try ordinals.getOrPut(node);
                    if (entry.found_existing) {
                        hasher.update("seen");
                        hasher.update(std.mem.asBytes(&entry.value_ptr.*));
                        continue;
                    }
                    entry.value_ptr.* = next_ordinal;
                    next_ordinal += 1;
                    const value = store.get(node);
                    hashNodeTag(hasher, value);
                    switch (value) {
                        .pending => {},
                        .image => |id| try self.hashImage(hasher, id),
                        .fn_value => constStoreInvariant("a hashed value holds a specialized function"),
                        inline .crash, .checked_error => |str| hashBytes(hasher, store.blobData(str)),
                        .box => |payload| try pending.append(scratch, payload),
                        .nominal => |nominal| {
                            hasher.update(&self.context.moduleDigest(nominal.named_type.module));
                            try pending.append(scratch, nominal.backing);
                        },
                        .list => |list| {
                            hasher.update(std.mem.asBytes(&list.capacity));
                            hasher.update(std.mem.asBytes(&@as(u32, @intCast(list.items.len))));
                            try pending.appendSlice(scratch, list.items);
                        },
                        inline .tuple, .record => |items| {
                            hasher.update(std.mem.asBytes(&@as(u32, @intCast(items.len))));
                            try pending.appendSlice(scratch, items);
                        },
                        .boxy_fn => |function| {
                            // The recipe names its modules by checked key; the
                            // identity names them as the context does.
                            const recipe = store.blobData(function.recipe);
                            const keys = recipeModuleKeys(recipe);
                            hasher.update(std.mem.asBytes(&@as(u32, @intCast(keys.len))));
                            for (keys) |key| hasher.update(&self.context.moduleDigest(.{ .bytes = key }));
                            hashBytes(hasher, recipeBody(recipe));
                            hasher.update(std.mem.asBytes(&@as(u32, @intCast(function.captures.len))));
                            try pending.appendSlice(scratch, function.captures);
                        },
                        .tag => |tag| {
                            hashBytes(hasher, tag.tag_name);
                            hasher.update(std.mem.asBytes(&@as(u32, @intCast(tag.payloads.len))));
                            try pending.appendSlice(scratch, tag.payloads);
                        },
                    }
                }
            }

            fn hashNodeTag(hasher: *base.Sha256, tag: std.meta.Tag(ConstValue)) void {
                hasher.update(@tagName(tag));
                hasher.update(&[_]u8{0});
            }

            /// Feed the value image `id` holds into `hasher`: its block, by
            /// the digest it was stored with, and its type where
            /// `image_types` asks for it.
            fn hashImage(self: *Self, hasher: *base.Sha256, id: ConstImageId) Allocator.Error!void {
                const stored = self.store.image(id);
                hasher.update(&stored.digest);
                switch (self.image_types) {
                    .hashed => hasher.update(&try self.typeDigest(stored.root_type)),
                    .determined => {},
                }
            }

            /// The digest of stored type `root` as the type of a value: its
            /// structure, with record field and tag names by their text and
            /// each named type by its declaring module, its name, its
            /// position among that module's declarations of the name, and
            /// its arguments. A named type's backing is its declaration's,
            /// which its declaring module's identity covers. Each node is
            /// hashed once, over its children's digests, however many types
            /// share it.
            fn typeDigest(self: *Self, root: ConstTypeId) Allocator.Error![32]u8 {
                if (self.types.get(root)) |known| return known;
                var pending: std.ArrayList(ConstTypeId) = .empty;
                defer pending.deinit(self.scratch);
                try pending.append(self.scratch, root);
                while (pending.items.len > 0) {
                    const id = pending.items[pending.items.len - 1];
                    // A type two pending ones share is hashed by the first
                    // to reach it.
                    if (!self.types.contains(id)) {
                        const waiting = pending.items.len;
                        try self.writeTypeNode(&pending, id);
                        if (pending.items.len > waiting) continue;
                        var hasher = base.Sha256.init(.{});
                        hasher.update(self.type_bytes.items);
                        try self.types.put(self.scratch, id, hasher.finalResult());
                    }
                    pending.items.len -= 1;
                }
                return self.types.get(root).?;
            }

            /// Write what names type node `id` to `type_bytes`, pushing onto
            /// `pending` each child whose digest that still lacks.
            fn writeTypeNode(self: *Self, pending: *std.ArrayList(ConstTypeId), id: ConstTypeId) Allocator.Error!void {
                const type_store = &self.store.type_store;
                const ty = type_store.get(id);
                self.type_bytes.clearRetainingCapacity();
                try self.type_bytes.appendSlice(self.scratch, "roc.const.type.v2");
                try self.writeTypeText(@tagName(std.meta.activeTag(ty)));
                switch (ty) {
                    .zst => {},
                    .primitive => |primitive| try self.writeTypeText(@tagName(primitive)),
                    .erased => |digest| try self.type_bytes.appendSlice(self.scratch, std.mem.asBytes(&digest)),
                    .list, .box => |item| try self.writeChildType(pending, item),
                    .tuple => |items| try self.writeChildTypes(pending, items),
                    .func => |func| {
                        try self.writeChildTypes(pending, func.args);
                        try self.writeChildType(pending, func.ret);
                    },
                    .record => |fields| {
                        try self.writeTypeCount(fields.len);
                        for (type_store.fieldSpan(fields)) |field| {
                            try self.writeTypeText(self.type_names.recordFieldLabelText(field.name));
                            try self.writeChildType(pending, field.ty);
                        }
                    },
                    .tag_union => |tags| {
                        try self.writeTypeCount(tags.len);
                        for (type_store.tagSpan(tags)) |tag| {
                            try self.writeTypeText(self.type_names.tagLabelText(tag.name));
                            try self.writeChildTypes(pending, tag.payloads);
                        }
                    },
                    .named => |named| {
                        const source_decl = named.def.source_decl.get() orelse constStoreInvariant("a hashed value's nominal type names no declaring statement");
                        try self.type_bytes.appendSlice(self.scratch, &self.context.moduleDigest(named.named_type.module));
                        try self.writeTypeText(self.type_names.typeNameText(named.def.type_name));
                        try self.writeTypeCount(self.context.declarationOrdinal(named.named_type.module, source_decl));
                        try self.writeChildTypes(pending, named.args);
                    },
                }
            }

            fn writeTypeCount(self: *Self, count: u32) Allocator.Error!void {
                try self.type_bytes.appendSlice(self.scratch, std.mem.asBytes(&count));
            }

            fn writeTypeText(self: *Self, text: []const u8) Allocator.Error!void {
                try self.writeTypeCount(@intCast(text.len));
                try self.type_bytes.appendSlice(self.scratch, text);
            }

            fn writeChildTypes(self: *Self, pending: *std.ArrayList(ConstTypeId), children: ConstRange) Allocator.Error!void {
                try self.writeTypeCount(children.len);
                for (self.store.type_store.typeSpan(children)) |child| try self.writeChildType(pending, child);
            }

            fn writeChildType(self: *Self, pending: *std.ArrayList(ConstTypeId), child: ConstTypeId) Allocator.Error!void {
                if (self.types.getPtrConst(child)) |digest| {
                    try self.type_bytes.appendSlice(self.scratch, digest);
                } else {
                    try pending.append(self.scratch, child);
                }
            }
        };
    }

    pub fn verifyComplete(self: *const ConstStore) Allocator.Error!void {
        if (@import("builtin").mode != .debug) return;
        for (self.values.items()) |value| {
            if (value == .pending) base.invariant("const store invariant violated: completed store contains a pending node", .{});
        }
        const value_state = try self.allocator.alloc(VisitState, self.values.items().len);
        defer self.allocator.free(value_state);
        @memset(value_state, .unseen);

        const fn_state = try self.allocator.alloc(VisitState, self.fns.items().len);
        defer self.allocator.free(fn_state);
        @memset(fn_state, .unseen);

        const value_delayed_depth = try self.allocator.alloc(usize, self.values.items().len);
        defer self.allocator.free(value_delayed_depth);
        @memset(value_delayed_depth, 0);

        const fn_delayed_depth = try self.allocator.alloc(usize, self.fns.items().len);
        defer self.allocator.free(fn_delayed_depth);
        @memset(fn_delayed_depth, 0);

        var pending = std.ArrayList(GraphVisit).empty;
        defer pending.deinit(self.allocator);
        const states: GraphStates = .{
            .value_state = value_state,
            .fn_state = fn_state,
            .value_delayed_depth = value_delayed_depth,
            .fn_delayed_depth = fn_delayed_depth,
        };
        for (self.values.items(), 0..) |_, index| {
            try self.verifyGraph(&pending, states, .{ .value = .{ .id = @fromBackingInt(@intCast(@as(u32, @intCast(index)))), .delayed_depth = 0 } });
        }
        for (self.fns.items(), 0..) |_, index| {
            try validateEvidenceFrames(self.allocator, self.getFn(@fromBackingInt(@intCast(@as(u32, @intCast(index))))));
            try self.verifyGraph(&pending, states, .{ .fn_value = .{ .id = @fromBackingInt(@intCast(@as(u32, @intCast(index)))), .delayed_depth = 0 } });
        }
    }

    pub fn deinit(self: *ConstStore) void {
        self.type_store.deinit();
        // A loaded store's pools and blob index borrow the relocated buffer, and a borrowed
        // list frees nothing.
        self.values.deinit(self.allocator);
        self.fns.deinit(self.allocator);
        self.nominal_pool.deinit(self.allocator);
        self.nested_fn_def_pool.deinit(self.allocator);
        self.node_pool.deinit(self.allocator);
        self.tag_name_pool.deinit(self.allocator);
        self.capture_pool.deinit(self.allocator);
        self.evidence_pool.deinit(self.allocator);
        self.evidence_target_pool.deinit(self.allocator);
        self.evidence_structural_pool.deinit(self.allocator);
        self.evidence_frame_pool.deinit(self.allocator);
        self.blob_backing.deinit(self.allocator);
        self.blob_views.deinit(self.allocator);
        self.blob_index.deinit(self.allocator);
        self.images.deinit(self.allocator);
        self.image_bytes.deinit(self.allocator);
        self.image_pointers.deinit(self.allocator);
        self.image_files.deinit(self.allocator);
        self.* = ConstStore.init(self.allocator);
    }

    const GraphStates = struct {
        value_state: []VisitState,
        fn_state: []VisitState,
        value_delayed_depth: []usize,
        fn_delayed_depth: []usize,
    };

    /// One step of the completeness walk. A node stays `active` from its
    /// visit until its exit step, so the states mark the current path.
    const GraphVisit = union(enum) {
        value: struct { id: ConstNodeId, delayed_depth: usize },
        fn_value: struct { id: ConstFnId, delayed_depth: usize },
        exit_value: usize,
        exit_fn: usize,
    };

    /// Verifies every node reachable from `root` is complete and that every
    /// cycle passes through a delayed function capture. Children are pushed
    /// in reverse so they are visited in order.
    fn verifyGraph(
        self: *const ConstStore,
        pending: *std.ArrayList(GraphVisit),
        states: GraphStates,
        root: GraphVisit,
    ) Allocator.Error!void {
        pending.clearRetainingCapacity();
        try pending.append(self.allocator, root);
        while (pending.pop()) |visit| switch (visit) {
            .exit_value => |index| states.value_state[index] = .done,
            .exit_fn => |index| states.fn_state[index] = .done,
            .value => |node| {
                const index = @backingInt(node.id);
                if (index >= self.values.items().len) constStoreInvariant("completed store contains an out-of-range value id");
                switch (states.value_state[index]) {
                    .done => continue,
                    .active => {
                        if (node.delayed_depth > states.value_delayed_depth[index]) continue;
                        constStoreInvariant("completed store contains a cycle without a delayed function capture");
                    },
                    .unseen => {},
                }

                states.value_state[index] = .active;
                states.value_delayed_depth[index] = node.delayed_depth;
                try pending.append(self.allocator, .{ .exit_value = index });
                const mark = pending.items.len;
                switch (self.get(node.id)) {
                    .pending => constStoreInvariant("completed store contains a pending node"),
                    .image => {},
                    .crash, .checked_error => |str| {
                        _ = self.strBytes(str);
                    },
                    .fn_value => |fn_id| try pending.append(self.allocator, .{ .fn_value = .{ .id = fn_id, .delayed_depth = node.delayed_depth } }),
                    .box => |child| try pending.append(self.allocator, .{ .value = .{ .id = child, .delayed_depth = node.delayed_depth } }),
                    .nominal => |nominal| try pending.append(self.allocator, .{ .value = .{ .id = nominal.backing, .delayed_depth = node.delayed_depth } }),
                    .list => |list| for (list.items) |child| {
                        try pending.append(self.allocator, .{ .value = .{ .id = child, .delayed_depth = node.delayed_depth } });
                    },
                    .boxy_fn => |function| {
                        _ = self.strBytes(function.recipe);
                        for (function.captures) |child| try pending.append(self.allocator, .{ .value = .{ .id = child, .delayed_depth = node.delayed_depth } });
                    },
                    .tuple,
                    .record,
                    => |children| for (children) |child| {
                        try pending.append(self.allocator, .{ .value = .{ .id = child, .delayed_depth = node.delayed_depth } });
                    },
                    .tag => |tag| for (tag.payloads) |payload| {
                        try pending.append(self.allocator, .{ .value = .{ .id = payload, .delayed_depth = node.delayed_depth } });
                    },
                }
                std.mem.reverse(GraphVisit, pending.items[mark..]);
            },
            .fn_value => |node| {
                const index = @backingInt(node.id);
                if (index >= self.fns.items().len) constStoreInvariant("completed store contains an out-of-range function id");
                switch (states.fn_state[index]) {
                    .done => continue,
                    .active => {
                        if (node.delayed_depth > states.fn_delayed_depth[index]) continue;
                        constStoreInvariant("completed store contains a function cycle without a delayed capture");
                    },
                    .unseen => {},
                }

                states.fn_state[index] = .active;
                states.fn_delayed_depth[index] = node.delayed_depth;
                try pending.append(self.allocator, .{ .exit_fn = index });
                const mark = pending.items.len;
                for (self.getFn(node.id).captures) |capture| {
                    if (@backingInt(capture.ty) >= self.type_store.typeCount()) {
                        constStoreInvariant("completed store contains an out-of-range capture type id");
                    }
                    try pending.append(self.allocator, .{ .value = .{ .id = capture.value, .delayed_depth = node.delayed_depth + 1 } });
                }
                std.mem.reverse(GraphVisit, pending.items[mark..]);
            },
        };
    }
};

fn constStoreInvariant(comptime message: []const u8) noreturn {
    base.invariant("const store invariant violated: {s}", .{message});
}

/// The images of a compilation's constant stores by digest, for the
/// constant pool a link or an in-process loader places them from (design.md
/// "Constant Pool"). A store is registered once; an image it stores after
/// registration is indexed at the first lookup that misses, so the index
/// follows stores evaluation is still filling. Equal digests name equal
/// blocks, so whichever store an image is found in, it is the same block.
pub const ImageIndex = struct {
    allocator: Allocator,
    stores: std.ArrayList(*const ConstStore) = .empty,
    /// For each registered store, how many of its images are indexed.
    indexed: std.ArrayList(u32) = .empty,
    by_digest: std.AutoHashMapUnmanaged([32]u8, Location) = .empty,

    const Location = struct { store: u32, image: ConstImageId };

    pub fn init(allocator: Allocator) ImageIndex {
        return .{ .allocator = allocator };
    }

    pub fn deinit(self: *ImageIndex) void {
        self.stores.deinit(self.allocator);
        self.indexed.deinit(self.allocator);
        self.by_digest.deinit(self.allocator);
    }

    /// Register `store`, once however often it is registered.
    pub fn addStore(self: *ImageIndex, store: *const ConstStore) Allocator.Error!void {
        for (self.stores.items) |existing| if (existing == store) return;
        try self.stores.ensureUnusedCapacity(self.allocator, 1);
        try self.indexed.ensureUnusedCapacity(self.allocator, 1);
        self.stores.appendAssumeCapacity(store);
        self.indexed.appendAssumeCapacity(0);
    }

    /// The image whose digest is `digest`, in any registered store.
    pub fn find(self: *ImageIndex, digest: [32]u8) Allocator.Error!?ConstImageView {
        if (self.by_digest.get(digest)) |found| return self.stores.items[found.store].image(found.image);
        for (self.stores.items, self.indexed.items, 0..) |store, *indexed, store_index| {
            const count: u32 = @intCast(store.images.items().len);
            while (indexed.* < count) : (indexed.* += 1) {
                const id: ConstImageId = @fromBackingInt(indexed.*);
                const gop = try self.by_digest.getOrPut(self.allocator, store.image(id).digest);
                if (!gop.found_existing) gop.value_ptr.* = .{ .store = @intCast(store_index), .image = id };
            }
        }
        const found = self.by_digest.get(digest) orelse return null;
        return self.stores.items[found.store].image(found.image);
    }
};

test "const store declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "ConstStore: build, serialize/relocate, and read back values, fns, strings" {
    const gpa = std.testing.allocator;
    const CompactWriter = @import("collections").CompactWriter;

    var store = ConstStore.init(gpa);
    defer store.deinit();

    // Leaves + a list + a tag (exercises node_pool + tag_name_pool).
    const a = try store.append(.{ .list = .{ .items = &.{}, .capacity = 7 } });
    const b = try store.append(.{ .list = .{ .items = &.{}, .capacity = 3 } });
    // The store copies inputs into its pools and never frees them, so this test
    // owns and frees the slices it hands to `append`/`appendFn`.
    const list_items = try gpa.dupe(ConstNodeId, &.{ a, b });
    defer gpa.free(list_items);
    const list = try store.append(.{ .list = .{ .items = list_items, .capacity = 8 } });
    const tag_payloads = try gpa.dupe(ConstNodeId, &.{a});
    defer gpa.free(tag_payloads);
    const tag_name = try gpa.dupe(u8, "Ok");
    defer gpa.free(tag_name);
    const tag = try store.append(.{ .tag = .{ .tag_name = tag_name, .payloads = tag_payloads } });
    // Strings share one content-deduplicated blob backing.
    const sd = try store.addBlobData("hello world");
    try std.testing.expectEqual(sd, try store.addBlobData("hello world"));
    const hello = try store.addBlobData("hello");
    const str = try store.append(.{ .crash = hello });
    const empty_list = try store.append(.{ .list = .{ .items = &.{}, .capacity = 4096 } });
    // A function value with a capture (exercises capture_pool).
    const capture_ty = try store.type_store.append(.{ .primitive = .u64 });
    const private_backing_ty = try store.type_store.append(.{ .record = .{} });
    const private_named_ty = try store.type_store.append(.{ .named = .{
        .named_type = .{ .module = .{} },
        .def = .{ .module = @fromBackingInt(@intCast(9)), .type_name = @fromBackingInt(@intCast(10)) },
        .kind = .@"opaque",
        .args = .{},
        .backing = .some(.{
            .ty = private_backing_ty,
            .use = .runtime_layout_only,
            .authority = .generated_private,
        }),
    } });
    var recursive_module: names.CheckedModuleDigest = .{};
    recursive_module.bytes[0] = 0x5A;
    const recursive_kind = ConstCaptureKind{ .recursive_binding = .{ .module = recursive_module, .root = @fromBackingInt(@intCast(7)) } };
    const caps = try gpa.dupe(ConstCapture, &.{
        .{ .id = CaptureId.fromBinder(@fromBackingInt(@intCast(1))), .kind = .lexical, .ty = capture_ty, .value = a },
        .{ .id = CaptureId.fromBinder(@fromBackingInt(@intCast(2))), .kind = recursive_kind, .ty = capture_ty, .value = a },
    });
    defer gpa.free(caps);
    var target_view: names.CheckedModuleDigest = .{};
    target_view.bytes[0] = 0xA1;
    var instantiation_view: names.CheckedModuleDigest = .{};
    instantiation_view.bytes[0] = 0xB2;
    var method_callable_key: names.CanonicalTypeKey = .{};
    method_callable_key.bytes[0] = 0xC3;
    var instantiation_callable_key: names.CanonicalTypeKey = .{};
    instantiation_callable_key.bytes[0] = 0xD4;
    const evidence_targets = [_]ConstFnTargetEvidence{
        .{
            .view = target_view,
            .method = .{
                .def_idx = @fromBackingInt(@intCast(5)),
                .kind = .{ .local_proc = .{
                    .module = target_view,
                    .binder = @fromBackingInt(@intCast(8)),
                    .expr = @fromBackingInt(@intCast(9)),
                    .context_anchor = @fromBackingInt(@intCast(10)),
                } },
                .callable_ty = @fromBackingInt(@intCast(6)),
            },
            .method_callable_key = method_callable_key,
            .instantiation = .{
                .view = instantiation_view,
                .callable_key = instantiation_callable_key,
                .callable_ty = @fromBackingInt(@intCast(7)),
            },
            .nested = .{ .resolved = .{ .count = 1, .subtree_len = 1 } },
        },
    };
    const evidence_structurals = [_]ConstFnStructuralEvidence{.{ .derivation = .equality }};
    const evidence = [_]ConstFnEvidence{
        .{ .target = 0 },
        .{ .structural = 0 },
        .checked_error,
        .{ .from_callable = .{ .independent_callable = true } },
        .{ .from_scheme = 3 },
    };
    const evidence_frames = [_]ConstFnEvidenceFrame{
        ConstFnEvidenceFrame.init(.root, null, 0, 1),
        ConstFnEvidenceFrame.init(.{ .generalized = 9 }, 0, 2, 3),
    };
    const fn_id = try store.appendFn(.{
        // Distinct non-zero ids: this test asserts captures round-trip; the fn_def
        // fields just need to survive, not be specific values.
        .fn_def = .{ .local_template = .{ .proc_base = @fromBackingInt(@intCast(1)), .template = @fromBackingInt(@intCast(2)) } },
        .source_fn_ty = @fromBackingInt(@intCast(3)),
        .source_fn_key = .{},
        .captures = caps,
        .evidence = .{ .nodes = &evidence, .targets = &evidence_targets, .structurals = &evidence_structurals },
        .evidence_frames = &evidence_frames,
        .evidence_frame_head = 1,
    });

    // Serialize → aligned buffer → deserialize.
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const aa = arena.allocator();
    var writer = CompactWriter.init();
    const hdr = try writer.appendAlloc(aa, ConstStore.Serialized);
    try hdr.serialize(&store, aa, &writer);

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);

    const ser: *const ConstStore.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var loaded = ser.deserialize(@intFromPtr(buffer.ptr), gpa);
    defer loaded.deinit();

    // Scalars
    try std.testing.expectEqual(@as(u64, 7), loaded.get(a).list.capacity);
    try std.testing.expectEqual(@as(u64, 3), loaded.get(b).list.capacity);
    // List range resolves to the same node ids
    try std.testing.expectEqualSlices(ConstNodeId, &.{ a, b }, loaded.get(list).list.items);
    try std.testing.expectEqual(@as(u64, 8), loaded.get(list).list.capacity);
    // Tag name + payloads
    const loaded_tag = loaded.get(tag).tag;
    try std.testing.expectEqualStrings("Ok", loaded_tag.tag_name);
    try std.testing.expectEqualSlices(ConstNodeId, &.{a}, loaded_tag.payloads);
    // String backing
    try std.testing.expectEqualStrings("hello", loaded.strBytes(loaded.get(str).crash));
    try std.testing.expectEqualStrings("hello world", loaded.blobData(sd));
    try std.testing.expectEqual(@as(usize, 0), loaded.get(empty_list).list.items.len);
    try std.testing.expectEqual(@as(u64, 4096), loaded.get(empty_list).list.capacity);
    // Function captures
    const loaded_fn = loaded.getFn(fn_id);
    try std.testing.expectEqual(@as(usize, 2), loaded_fn.captures.len);
    try std.testing.expectEqual(capture_ty, loaded_fn.captures[0].ty);
    try std.testing.expectEqual(ConstType{ .primitive = .u64 }, loaded.type_store.get(loaded_fn.captures[0].ty));
    try std.testing.expectEqual(TypeBackingAuthority.generated_private, loaded.type_store.get(private_named_ty).named.backing.get().?.authority);
    try std.testing.expectEqual(a, loaded_fn.captures[0].value);
    try std.testing.expectEqual(a, loaded_fn.captures[1].value);
    try std.testing.expect(loaded_fn.captures[0].kind.eql(.lexical));
    try std.testing.expect(loaded_fn.captures[1].kind.eql(recursive_kind));
    try loaded.verifyComplete();
    try std.testing.expectEqualSlices(ConstFnEvidence, &evidence, loaded_fn.evidence.nodes);
    const loaded_target = loaded_fn.evidence.target(loaded_fn.evidence.nodes[0].target);
    try std.testing.expectEqualSlices(u8, &target_view.bytes, &loaded_target.view.bytes);
    try std.testing.expectEqual(@as(u32, 5), @backingInt(loaded_target.method.def_idx));
    try std.testing.expectEqual(evidence_targets[0].method.kind, loaded_target.method.kind);
    try std.testing.expectEqual(@as(checked_ids.CheckedTypeId, @fromBackingInt(@intCast(6))), loaded_target.method.callable_ty);
    try std.testing.expectEqual(method_callable_key, loaded_target.method_callable_key);
    const loaded_instantiation = loaded_target.instantiation.?;
    try std.testing.expectEqualSlices(u8, &instantiation_view.bytes, &loaded_instantiation.view.bytes);
    try std.testing.expectEqual(instantiation_callable_key, loaded_instantiation.callable_key);
    try std.testing.expectEqual(@as(checked_ids.CheckedTypeId, @fromBackingInt(@intCast(7))), loaded_instantiation.callable_ty);
    const loaded_nested = loaded_target.nested.resolved;
    try std.testing.expectEqual(@as(u32, 1), loaded_nested.count);
    try std.testing.expectEqual(@as(u32, 1), loaded_nested.subtree_len);
    try std.testing.expectEqual(ConstFnStructuralEvidence{ .derivation = .equality }, loaded_fn.evidence.structural(loaded_fn.evidence.nodes[1].structural).*);
    try std.testing.expectEqualSlices(ConstFnEvidenceFrame, &evidence_frames, loaded_fn.evidence_frames);
    try std.testing.expectEqual(@as(?u32, 1), loaded_fn.evidence_frame_head);
    try std.testing.expectEqual(ConstFnEvidenceScope{ .generalized = 9 }, loaded_fn.evidence_frames[1].scope());

    const empty_frames = [_]ConstFnEvidenceFrame{
        ConstFnEvidenceFrame.init(.root, null, 0, 0),
        ConstFnEvidenceFrame.init(.{ .generalized = 3 }, 0, 0, 0),
        ConstFnEvidenceFrame.init(.{ .generalized = 4 }, 1, 0, 0),
    };
    var empty_chain = loaded_fn;
    empty_chain.evidence = .{};
    empty_chain.evidence_frames = &empty_frames;
    empty_chain.evidence_frame_head = 2;
    try std.testing.expect(try ConstStore.evidenceFramesValid(std.testing.allocator, empty_chain));

    var absent_chain = loaded_fn;
    absent_chain.evidence = .{};
    absent_chain.evidence_frames = &.{};
    absent_chain.evidence_frame_head = null;
    try std.testing.expect(!try ConstStore.evidenceFramesValid(std.testing.allocator, absent_chain));

    absent_chain.fn_def = .{ .parser_runtime = .{
        .owner = .{ .proc_base = @fromBackingInt(@intCast(1)), .template = @fromBackingInt(@intCast(2)) },
        .expr = @fromBackingInt(@intCast(11)),
    } };
    try std.testing.expect(try ConstStore.evidenceFramesValid(std.testing.allocator, absent_chain));

    var corrupt_head = loaded_fn;
    corrupt_head.evidence_frame_head = 0;
    try std.testing.expect(!try ConstStore.evidenceFramesValid(std.testing.allocator, corrupt_head));

    var corrupt_parent_frames = evidence_frames;
    corrupt_parent_frames[1].parent = .some(1);
    var corrupt_parent = loaded_fn;
    corrupt_parent.evidence_frames = &corrupt_parent_frames;
    try std.testing.expect(!try ConstStore.evidenceFramesValid(std.testing.allocator, corrupt_parent));

    var corrupt_range_frames = evidence_frames;
    corrupt_range_frames[1].roots_start = 99;
    var corrupt_range = loaded_fn;
    corrupt_range.evidence_frames = &corrupt_range_frames;
    try std.testing.expect(!try ConstStore.evidenceFramesValid(std.testing.allocator, corrupt_range));
}

test "a hashed image covers its type: equal blocks at other tag names, nominal types, modules or declarations differ" {
    const gpa = std.testing.allocator;
    var type_names = names.NameStore.init(gpa);
    defer type_names.deinit();
    var store = ConstStore.init(gpa);
    defer store.deinit();
    const Fixture = struct {
        type_names: *names.NameStore,
        store: *ConstStore,

        fn tags(self: @This(), first: []const u8, second: []const u8) Allocator.Error!ConstTypeId {
            const a = try self.type_names.internTagLabel(first);
            const b = try self.type_names.internTagLabel(second);
            return try self.store.type_store.append(.{ .tag_union = try self.store.type_store.appendTagSpan(&.{
                .{ .name = a, .checked_name = a, .payloads = .{} },
                .{ .name = b, .checked_name = b, .payloads = .{} },
            }) });
        }

        /// The nominal type `name` declared at statement `source_decl` of a
        /// module whose checked key is `key` repeated.
        fn nominal(self: @This(), key: [32]u8, name: []const u8, source_decl: u32) Allocator.Error!ConstTypeId {
            return try self.store.type_store.append(.{ .named = .{
                .named_type = .{ .module = .{ .bytes = key } },
                .def = .{ .module = try self.type_names.internModuleIdentity(&key), .type_name = try self.type_names.internTypeName(name), .source_decl = .some(source_decl) },
                .kind = .nominal,
                .args = .{},
                .backing = .some(.{ .ty = try self.store.type_store.append(.{ .primitive = .u8 }), .use = .inspectable }),
            } });
        }

        /// The hash of a one-byte image stored at `ty`.
        fn hash(self: @This(), ty: ConstTypeId) Allocator.Error![32]u8 {
            const node = try self.store.appendImage(.{
                .bytes = &.{0},
                .pointers = &.{},
                .alignment = 1,
                .root_size = 1,
                .root_type = ty,
                .layout_digest = @splat(0x77),
            });
            var values: ConstStore.ValueHasher(TestValueContext) = .{ .store = self.store, .type_names = self.type_names, .scratch = std.testing.allocator, .context = .{}, .image_types = .hashed };
            defer values.deinit();
            var hasher = base.Sha256.init(.{});
            try values.hashNode(&hasher, node);
            return hasher.finalResult();
        }
    };
    const fixture: Fixture = .{ .type_names = &type_names, .store = &store };
    const key: [32]u8 = @splat(0x11);
    const celsius = try fixture.hash(try fixture.nominal(key, "Celsius", 3));

    try std.testing.expectEqual(try fixture.hash(try fixture.tags("A", "B")), try fixture.hash(try fixture.tags("A", "B")));
    try std.testing.expect(!std.meta.eql(try fixture.hash(try fixture.tags("A", "B")), try fixture.hash(try fixture.tags("C", "D"))));
    try std.testing.expect(!std.meta.eql(celsius, try fixture.hash(try fixture.nominal(key, "Fahrenheit", 3))));
    try std.testing.expect(!std.meta.eql(celsius, try fixture.hash(try store.type_store.append(.{ .primitive = .u8 }))));
    // Another module's, and the next declaration of the name.
    try std.testing.expect(!std.meta.eql(celsius, try fixture.hash(try fixture.nominal(@splat(0x22), "Celsius", 3))));
    try std.testing.expect(!std.meta.eql(celsius, try fixture.hash(try fixture.nominal(key, "Celsius", 4))));
    // The same module and declaration after an edit to a body, which moves
    // the module's checked key and the declaration's statement.
    var edited_key: [32]u8 = @splat(0x33);
    edited_key[0] = 0x11;
    try std.testing.expectEqual(celsius, try fixture.hash(try fixture.nominal(edited_key, "Celsius", 13)));

    // A tuple's items count in order, and whether two items share a node
    // does not: pairs of pairs 64 deep hash one node a level.
    const types = &store.type_store;
    const byte = try types.append(.{ .primitive = .u8 });
    const other_byte = try types.append(.{ .primitive = .u8 });
    const word = try types.append(.{ .primitive = .u16 });
    const shared = try types.append(.{ .tuple = try types.appendTypeSpan(&.{ byte, byte }) });
    const apart = try types.append(.{ .tuple = try types.appendTypeSpan(&.{ byte, other_byte }) });
    const byte_first = try types.append(.{ .tuple = try types.appendTypeSpan(&.{ byte, word }) });
    const word_first = try types.append(.{ .tuple = try types.appendTypeSpan(&.{ word, byte }) });
    try std.testing.expectEqual(try fixture.hash(shared), try fixture.hash(apart));
    try std.testing.expect(!std.meta.eql(try fixture.hash(byte_first), try fixture.hash(word_first)));
    var deep = shared;
    for (0..64) |_| deep = try types.append(.{ .tuple = try types.appendTypeSpan(&.{ deep, deep }) });
    try std.testing.expect(!std.meta.eql(try fixture.hash(shared), try fixture.hash(deep)));
}

test "ConstTypeStore: one translation copies each shared type once and the copies survive serialization" {
    const gpa = std.testing.allocator;
    const CompactWriter = @import("collections").CompactWriter;

    // A program's types: a row type that a list, a recursive named type and
    // a tuple of the two all reach.
    var source_names = names.NameStore.init(gpa);
    defer source_names.deinit();
    var source = ConstTypeStore.init(gpa);
    defer source.deinit();
    const count_ty = try source.append(.{ .primitive = .u64 });
    const row = try source.append(.{ .record = try source.appendFieldSpan(&.{
        .{ .name = try source_names.internRecordFieldLabel("count"), .ty = count_ty, .default = .none },
        .{ .name = try source_names.internRecordFieldLabel("total"), .ty = count_ty, .default = .none },
    }) });
    const rows = try source.append(.{ .list = row });
    const tree = try source.reserve();
    const subtrees = try source.append(.{ .list = tree });
    const leaf = try source_names.internTagLabel("Leaf");
    const node = try source_names.internTagLabel("Node");
    const tree_backing = try source.append(.{ .tag_union = try source.appendTagSpan(&.{
        .{ .name = leaf, .checked_name = leaf, .payloads = try source.appendTypeSpan(&.{row}) },
        .{ .name = node, .checked_name = node, .payloads = try source.appendTypeSpan(&.{subtrees}) },
    }) });
    const declaring_module: [32]u8 = @splat(0x2A);
    try source.fill(tree, .{ .named = .{
        .named_type = .{ .module = .{} },
        .def = .{ .module = try source_names.internModuleIdentity(&declaring_module), .type_name = try source_names.internTypeName("Tree") },
        .kind = .nominal,
        .args = .{},
        .backing = .some(.{ .ty = tree_backing, .use = .inspectable }),
    } });
    const pair = try source.append(.{ .tuple = try source.appendTypeSpan(&.{ rows, tree }) });

    // The module's store names things by its own ids.
    var target_names = names.NameStore.init(gpa);
    defer target_names.deinit();
    _ = try target_names.internRecordFieldLabel("unrelated");
    _ = try target_names.internTagLabel("Unrelated");
    var store = ConstStore.init(gpa);
    defer store.deinit();

    // One writer's translation: every root, however many times it or a type
    // it shares is stored, adds each of the program's types once.
    var translation = ConstTypeStore.Translation.init(gpa);
    defer translation.deinit();
    const roots = [_]ConstTypeId{ rows, tree, pair, row, rows, pair };
    var copies: [roots.len]ConstTypeId = undefined;
    for (roots, &copies) |root, *copy| {
        copy.* = try store.type_store.cloneTypeFromTranslated(&source, &source_names, &target_names, &translation, root);
    }
    try std.testing.expectEqual(source.typeCount(), store.type_store.typeCount());
    try std.testing.expectEqual(copies[0], copies[4]);
    try std.testing.expectEqual(copies[2], copies[5]);
    try std.testing.expectEqual(copies[3], store.type_store.get(copies[0]).list);
    const pair_items = store.type_store.typeSpan(store.type_store.get(copies[2]).tuple);
    try std.testing.expectEqualSlices(ConstTypeId, &.{ copies[0], copies[1] }, pair_items);
    const row_fields = store.type_store.fieldSpan(store.type_store.get(copies[3]).record);
    try std.testing.expectEqualStrings("count", target_names.recordFieldLabelText(row_fields[0].name));
    try std.testing.expectEqualStrings("total", target_names.recordFieldLabelText(row_fields[1].name));

    // A translation per root copies what the roots share once per root.
    var unshared = ConstTypeStore.init(gpa);
    defer unshared.deinit();
    var unshared_names = names.NameStore.init(gpa);
    defer unshared_names.deinit();
    for (roots) |root| {
        var own = ConstTypeStore.Translation.init(gpa);
        defer own.deinit();
        _ = try unshared.cloneTypeFromTranslated(&source, &source_names, &unshared_names, &own, root);
    }
    try std.testing.expect(unshared.typeCount() > store.type_store.typeCount());

    // Serialize → aligned buffer → deserialize.
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const aa = arena.allocator();
    var writer = CompactWriter.init();
    const hdr = try writer.appendAlloc(aa, ConstStore.Serialized);
    try hdr.serialize(&store, aa, &writer);
    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);
    const ser: *const ConstStore.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var loaded = ser.deserialize(@intFromPtr(buffer.ptr), gpa);
    defer loaded.deinit();

    // Every stored type reads back as the program's type, shared or not.
    for (roots, copies) |root, copy| {
        try std.testing.expect(try loaded.type_store.isCopyOf(gpa, &target_names, copy, &source, &source_names, root));
    }
    try std.testing.expect(!try loaded.type_store.isCopyOf(gpa, &target_names, copies[0], &source, &source_names, tree));
    try std.testing.expect(!try loaded.type_store.isCopyOf(gpa, &target_names, copies[1], &source, &source_names, pair));
}

test "ConstStore: exact function capture back-edge survives serialization" {
    const gpa = std.testing.allocator;
    const CompactWriter = @import("collections").CompactWriter;

    var store = ConstStore.init(gpa);
    defer store.deinit();

    const unit_ty = try store.type_store.append(.zst);
    const fn_ty = try store.type_store.append(.{ .func = .{ .args = .{}, .ret = unit_ty } });
    const fn_node = try store.reserve();
    const captures = [_]ConstCapture{.{
        .id = CaptureId.fromBinder(@fromBackingInt(@intCast(1))),
        .kind = .lexical,
        .ty = fn_ty,
        .value = fn_node,
    }};
    const evidence_frames = [_]ConstFnEvidenceFrame{
        ConstFnEvidenceFrame.init(.root, null, 0, 0),
    };
    const fn_id = try store.appendFn(.{
        .fn_def = .{ .local_template = .{ .proc_base = @fromBackingInt(@intCast(1)), .template = @fromBackingInt(@intCast(2)) } },
        .source_fn_ty = @fromBackingInt(@intCast(3)),
        .source_fn_key = .{},
        .captures = &captures,
        .evidence_frames = &evidence_frames,
        .evidence_frame_head = 0,
    });
    try store.fill(fn_node, .{ .fn_value = fn_id });
    try store.verifyComplete();

    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var writer = CompactWriter.init();
    const header = try writer.appendAlloc(arena.allocator(), ConstStore.Serialized);
    try header.serialize(&store, arena.allocator(), &writer);

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);

    const serialized: *const ConstStore.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var loaded = serialized.deserialize(@intFromPtr(buffer.ptr), gpa);
    defer loaded.deinit();

    const loaded_fn_id = loaded.get(fn_node).fn_value;
    try std.testing.expectEqual(fn_id, loaded_fn_id);
    try std.testing.expectEqual(fn_node, loaded.getFn(loaded_fn_id).captures[0].value);
    try loaded.verifyComplete();
}

test "a loaded ConstStore keeps its blob ids and deduplicates new blobs against them" {
    const CompactWriter = collections.CompactWriter;
    const gpa = std.testing.allocator;
    var store = ConstStore.init(gpa);
    defer store.deinit();
    const hello = try store.addBlobData("hello");
    const world = try store.addBlobData("world");
    try std.testing.expectEqual(hello, try store.addBlobData("hello"));

    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var writer = CompactWriter.init();
    const header = try writer.appendAlloc(arena.allocator(), ConstStore.Serialized);
    try header.serialize(&store, arena.allocator(), &writer);
    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);
    const serialized: *ConstStore.Serialized = @ptrCast(@alignCast(buffer.ptr));
    try collections.validateSerializedRelocations(ConstStore.Serialized, serialized, buffer.len);

    var loaded = serialized.deserialize(@intFromPtr(buffer.ptr), gpa);
    defer loaded.deinit();
    try std.testing.expectEqual(hello, try loaded.addBlobData("hello"));
    try std.testing.expectEqual(world, try loaded.addBlobData("world"));
    const fresh = try loaded.addBlobData("fresh");
    try std.testing.expectEqual(fresh, try loaded.addBlobData("fresh"));
    const reserved = try loaded.reserveBlobData(5);
    @memcpy(reserved, "world");
    try std.testing.expectEqual(world, try loaded.commitBlobData(5));
    try std.testing.expectEqualStrings("fresh", loaded.blobData(fresh));
    try std.testing.expectEqual(@as(usize, 3), loaded.blob_views.items().len);

    serialized.blob_index.len -= 1;
    try std.testing.expectError(error.CorruptArtifact, collections.validateSerializedRelocations(ConstStore.Serialized, serialized, buffer.len));
}

test "ConstStore.appendFn: no leak or double-free under allocation failure" {
    // `appendFn` copies `captures` into the pool and does not free the input; the
    // caller owns it. Drive every allocation in that path to fail in turn and assert
    // no leak and no double-free (the testing allocator panics on a double-free, so
    // this would have caught the prior `defer free` + caller `errdefer free` overlap).
    const Helper = struct {
        fn run(allocator: Allocator) Allocator.Error!void {
            var store = ConstStore.init(allocator);
            defer store.deinit();
            const a = try store.append(.{ .list = .{ .items = &.{}, .capacity = 7 } });
            const capture_ty = try store.type_store.append(.{ .primitive = .u64 });
            const caps = try allocator.dupe(ConstCapture, &.{
                .{ .id = CaptureId.fromBinder(@fromBackingInt(@intCast(1))), .kind = .lexical, .ty = capture_ty, .value = a },
                .{ .id = CaptureId.fromBinder(@fromBackingInt(@intCast(2))), .kind = .lexical, .ty = capture_ty, .value = a },
            });
            defer allocator.free(caps);
            const evidence_frames = [_]ConstFnEvidenceFrame{
                ConstFnEvidenceFrame.init(.root, null, 0, 0),
            };
            _ = try store.appendFn(.{
                .fn_def = .{ .local_template = .{ .proc_base = @fromBackingInt(@intCast(1)), .template = @fromBackingInt(@intCast(2)) } },
                .source_fn_ty = @fromBackingInt(@intCast(3)),
                .source_fn_key = .{},
                .captures = caps,
                .evidence_frames = &evidence_frames,
                .evidence_frame_head = 0,
            });
        }
    };
    try std.testing.checkAllAllocationFailures(std.testing.allocator, Helper.run, .{});
}

test "ConstStore.append reports allocation failure while storing a value" {
    // Storing a tag appends its name and payloads to pools after the node is
    // reserved; each of those allocations failing must surface as
    // `error.OutOfMemory`, never as a violated compiler invariant.
    const Helper = struct {
        fn run(allocator: Allocator) Allocator.Error!void {
            var store = ConstStore.init(allocator);
            defer store.deinit();
            const items = try store.append(.{ .list = .{ .items = &.{}, .capacity = 0 } });
            const payload = try store.append(.{ .box = items });
            _ = try store.append(.{ .tag = .{ .tag_name = "Ok", .payloads = &.{payload} } });
        }
    };
    try std.testing.checkAllAllocationFailures(std.testing.allocator, Helper.run, .{});
}

/// Whether two byte strings stored in different stores hold the same bytes.
fn hashBytes(hasher: *base.Sha256, bytes: []const u8) void {
    hasher.update(std.mem.asBytes(&@as(u64, bytes.len)));
    hasher.update(bytes);
}

/// Names a module by its first byte, and the declaration at statement `n` as
/// declaration `n % 10` of its name.
const TestValueContext = struct {
    pub fn moduleDigest(_: @This(), module: names.CheckedModuleDigest) [32]u8 {
        return @splat(module.bytes[0]);
    }
    pub fn declarationOrdinal(_: @This(), _: names.CheckedModuleDigest, source_decl: u32) u32 {
        return source_decl % 10;
    }
};

test "ConstStore.ValueHasher: walks in the caller's scratch, not the store's allocator" {
    // A completed store is hashed from several threads at once while its own
    // allocator can be a single-threaded arena owned by its module. The store
    // here keeps an allocator that fails every request, so the hash succeeds
    // only when every table of the walk comes from `scratch`.
    const gpa = std.testing.allocator;
    var store = ConstStore.init(gpa);
    defer store.deinit();
    const a = try store.append(.{ .list = .{ .items = &.{}, .capacity = 7 } });
    const b = try store.append(.{ .box = a });
    const payloads = [_]ConstNodeId{ a, b };
    const tag = try store.append(.{ .tag = .{ .tag_name = "Pair", .payloads = &payloads } });
    const root = try store.append(.{ .record = &.{ tag, a } });

    var type_names = names.NameStore.init(gpa);
    defer type_names.deinit();
    var values: ConstStore.ValueHasher(TestValueContext) = .{ .store = &store, .type_names = &type_names, .scratch = gpa, .context = .{}, .image_types = .hashed };
    defer values.deinit();

    var expected = base.Sha256.init(.{});
    try values.hashNode(&expected, root);

    const owning = store.allocator;
    store.allocator = std.testing.failing_allocator;
    defer store.allocator = owning;
    var hasher = base.Sha256.init(.{});
    try values.hashNode(&hasher, root);
    try std.testing.expectEqual(expected.finalResult(), hasher.finalResult());
}

fn sameBytes(a: []const u8, b: []const u8) bool {
    if (a.len != b.len) return false;
    for (a, b) |left, right| {
        if (left != right) return false;
    }
    return true;
}
