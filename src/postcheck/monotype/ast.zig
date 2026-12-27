//! Monotype IR.
//!
//! This is closed, monomorphic, and source-level dispatch-free.

const std = @import("std");
const TypeDigestHasher = @import("base").TypeDigestHasher;
const base = @import("base");
const check = @import("check");
const can = @import("can");
const builtins = @import("builtins");
const collections = @import("collections");

const Common = @import("../common.zig");
const Type = @import("type.zig");

const checked = check.CheckedModule;
const names = check.CheckedNames;
const static_dispatch = check.StaticDispatchRegistry;
const GuardedList = collections.GuardedList;

/// Guarded growable list for mutable Monotype program storage.
pub fn ProgramList(comptime T: type, comptime field_name: []const u8) type {
    return GuardedList.List(T, "monotype.Program." ++ field_name);
}

/// Guarded immutable span borrow for a named Monotype program list.
pub fn ProgramSpanBorrow(comptime T: type, comptime field_name: []const u8) type {
    return GuardedList.BorrowSpan(T, "monotype.Program." ++ field_name);
}

/// Monotype ids are local to the `ProgramView` that owns the corresponding side
/// array and must not be interpreted against another program's arrays.
/// Identifier for an expression in Monotype IR.
pub const ExprId = enum(u32) { _ };
/// Identifier for a pattern in Monotype IR.
pub const PatId = enum(u32) { _ };
/// Identifier for a definition in Monotype IR.
pub const DefId = enum(u32) { _ };
/// Identifier for a nested definition in Monotype IR.
pub const NestedDefId = enum(u32) { _ };
/// Identifier for a function specialization in Monotype IR.
pub const FnId = enum(u32) { _ };
/// Identifier for a specialization record in a Monotype program.
pub const SpecId = enum(u32) { _ };
/// Identifier for a local binding in Monotype IR.
pub const LocalId = enum(u32) { _ };
/// Identifier for a lexically scoped Monotype Lifted join point.
///
/// Monotype itself never produces join points. The shared expression storage
/// carries this id so lifting and later lifted optimizations can represent
/// shared continuations without copying their expression bodies.
pub const JoinPointId = enum(u32) { _ };
/// Identifier assigned by Monotype lifting when this storage is consumed.
pub const LiftedFnId = enum(u32) { _ };
/// Identifier for an owned string literal.
pub const StringLiteralId = enum(u32) { _ };
/// Identifier for a compile-time-observed control-flow site.
pub const ComptimeSiteId = enum(u32) { _ };

/// An image-root string borrowed only while a body draft is being built.
pub const ImageStringView = struct {
    module_bytes: [32]u8,
    image: check.ConstStore.ConstImageId,
    bytes: []const u8,
};

/// Shared immutable storage for restored blobs. IR copies retain ownership;
/// they never copy the payload or retain a pointer into a checked module.
pub const SharedLiteralBacking = struct {
    allocator: std.mem.Allocator,
    bytes: []const u8,
    refs: std.atomic.Value(usize) = .init(1),

    fn init(allocator: std.mem.Allocator, bytes: []const u8) std.mem.Allocator.Error!*SharedLiteralBacking {
        const owned = try allocator.dupe(u8, bytes);
        errdefer allocator.free(owned);
        const self = try allocator.create(SharedLiteralBacking);
        self.* = .{ .allocator = allocator, .bytes = owned };
        return self;
    }

    /// A backing of `len` bytes for the caller to fill before adding views.
    pub fn initUnfilled(allocator: std.mem.Allocator, len: usize) std.mem.Allocator.Error!struct { owner: *SharedLiteralBacking, bytes: []u8 } {
        const bytes = try allocator.alloc(u8, len);
        errdefer allocator.free(bytes);
        const self = try allocator.create(SharedLiteralBacking);
        self.* = .{ .allocator = allocator, .bytes = bytes };
        return .{ .owner = self, .bytes = bytes };
    }
    /// Retain the immutable backing when another IR takes ownership.
    pub fn retain(self: *SharedLiteralBacking) void {
        _ = self.refs.fetchAdd(1, .monotonic);
    }
    /// Release ownership, freeing the backing after its final user.
    pub fn release(self: *SharedLiteralBacking) void {
        if (self.refs.fetchSub(1, .acq_rel) == 1) {
            const allocator = self.allocator;
            allocator.free(self.bytes);
            allocator.destroy(self);
        }
    }
};

const ImageStringKey = struct { module_bytes: [32]u8, image: check.ConstStore.ConstImageId };

/// Owned string bytes plus the exact slice used by this literal.
pub const StringLiteral = struct {
    backing: []const u8,
    shared: ?*SharedLiteralBacking = null,
    offset: u32,
    len: u32,

    /// Release this literal's owned or shared backing.
    pub fn deinit(self: StringLiteral, allocator: std.mem.Allocator) void {
        if (self.shared) |owner| owner.release() else allocator.free(self.backing);
    }

    /// Copy literal metadata and retain shared constant payloads.
    pub fn clone(self: StringLiteral, allocator: std.mem.Allocator) std.mem.Allocator.Error!StringLiteral {
        var result = self;
        if (self.shared) |owner| owner.retain() else result.backing = try allocator.dupe(u8, self.backing);
        return result;
    }

    pub fn text(self: StringLiteral) []const u8 {
        return self.backing[self.offset..][0..self.len];
    }

    /// No bytes and no backing to free; a local's name when it has none.
    pub const empty: StringLiteral = .{ .backing = "", .offset = 0, .len = 0 };

    /// An owned copy of `bytes`.
    pub fn initOwned(allocator: std.mem.Allocator, bytes: []const u8) std.mem.Allocator.Error!StringLiteral {
        if (bytes.len == 0) return .empty;
        return .{ .backing = try allocator.dupe(u8, bytes), .offset = 0, .len = @intCast(bytes.len) };
    }
};

/// Readonly packed list data carried without one expression per item.
pub const PackedListLiteral = struct {
    literal: StringLiteralId,
    len: u32,
    element: ?check.ConstStore.ConstPackedScalar,
    product_width: u32 = 0,
};

/// Slice descriptor over one of the program side arrays.
/// Span into one of this IR's flat side tables.
pub const Span = Common.Span;

/// Source-level name of a local, interned in a `LocalNameTable`. The table
/// issues ids from one: a name's id is its `spans` row plus one.
pub const LocalNameId = enum(u32) {
    /// A compiler-generated temporary with no source-level name.
    none = 0,
    _,
};

/// Interned source-level local names. Monotype produces the table and later
/// stages read it. Specialization gives many locals the same binder name, so
/// each distinct name is stored once.
pub const LocalNameTable = struct {
    bytes: std.ArrayList(u8) = .empty,
    spans: std.ArrayList(TextSpan) = .empty,
    /// Every interned name by its `LocalNameId` backing index.
    index: std.HashMapUnmanaged(u32, void, IdContext, std.hash_map.default_max_load_percentage) = .empty,

    const TextSpan = struct { start: u32, len: u32 };

    const IdContext = struct {
        table: *const LocalNameTable,

        pub fn hash(ctx: IdContext, id: u32) u64 {
            return std.hash.Wyhash.hash(0, ctx.table.text(@fromBackingInt(id)));
        }

        pub fn eql(_: IdContext, a: u32, b: u32) bool {
            return a == b;
        }
    };

    const TextContext = struct {
        table: *const LocalNameTable,

        pub fn hash(_: TextContext, name: []const u8) u64 {
            return std.hash.Wyhash.hash(0, name);
        }

        pub fn eql(ctx: TextContext, name: []const u8, id: u32) bool {
            return std.mem.eql(u8, name, ctx.table.text(@fromBackingInt(id)));
        }
    };

    /// The id of `name`, adding it when absent. An empty name is `none`.
    pub fn intern(self: *LocalNameTable, allocator: std.mem.Allocator, name: []const u8) std.mem.Allocator.Error!LocalNameId {
        if (name.len == 0) return .none;
        const entry = try self.index.getOrPutContextAdapted(
            allocator,
            name,
            TextContext{ .table = self },
            IdContext{ .table = self },
        );
        if (entry.found_existing) return @fromBackingInt(entry.key_ptr.*);
        errdefer self.index.removeByPtr(entry.key_ptr);
        const id_raw = std.math.cast(u32, self.spans.items.len + 1) orelse return error.OutOfMemory;
        const start = std.math.cast(u32, self.bytes.items.len) orelse return error.OutOfMemory;
        const len = std.math.cast(u32, name.len) orelse return error.OutOfMemory;
        try self.spans.ensureUnusedCapacity(allocator, 1);
        try self.bytes.appendSlice(allocator, name);
        const id: LocalNameId = @fromBackingInt(id_raw);
        self.spans.appendAssumeCapacity(.{ .start = start, .len = len });
        entry.key_ptr.* = @backingInt(id);
        return id;
    }

    /// The text of `id`; empty for `none`.
    pub fn text(self: *const LocalNameTable, id: LocalNameId) []const u8 {
        if (id == .none) return "";
        const span = self.spans.items[@backingInt(id) - 1];
        return self.bytes.items[span.start .. span.start + span.len];
    }

    pub fn clone(self: *const LocalNameTable, allocator: std.mem.Allocator) std.mem.Allocator.Error!LocalNameTable {
        var bytes = try self.bytes.clone(allocator);
        errdefer bytes.deinit(allocator);
        var spans = try self.spans.clone(allocator);
        errdefer spans.deinit(allocator);
        var result: LocalNameTable = .{ .bytes = bytes, .spans = spans };
        try result.index.ensureTotalCapacityContext(allocator, @intCast(spans.items.len), IdContext{ .table = &result });
        for (0..spans.items.len) |index| {
            result.index.putAssumeCapacityNoClobberContext(@intCast(index + 1), {}, IdContext{ .table = &result });
        }
        return result;
    }

    pub fn deinit(self: *LocalNameTable, allocator: std.mem.Allocator) void {
        self.index.deinit(allocator);
        self.spans.deinit(allocator);
        self.bytes.deinit(allocator);
        self.* = .{};
    }
};

/// Checked function definition used by a Monotype function template.
pub const FnDef = union(enum(u8)) {
    local_template: names.ProcTemplate,
    imported_template: names.ProcTemplate,
    nested: NestedFn,
    local_hosted: HostedFn,
    imported_hosted: HostedFn,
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

/// Hosted function metadata output by checking and carried through lowering.
pub const HostedFn = struct {
    template: names.ProcTemplate,
    external_symbol_name: names.ExternalSymbolNameId,
    dispatch_index: u32,
};

/// Nested function site inside an owner function template.
pub const NestedFn = struct {
    /// Checked template that lexically recorded the site: the site's owning
    /// template, or—when `default_root` is set—the template whose body
    /// materialized the defaulted-field expression containing the site.
    owner: names.ProcTemplate,
    site: names.ProcSiteId,
    /// Set iff `site` is a DEFAULT-ROOT site (a lambda/closure inside a
    /// defaulted-field expression, design.md "Defaulted Fields"): the
    /// declaring module's 32-byte content identity. `site` indexes THAT
    /// module's `nested_proc_sites` table, where the site's owner is
    /// `.default_root` (the site belongs to no procedure template).
    default_root: ?names.ModuleContentIdentity = null,
    context_fn_key: names.TypeDigest,
    /// Digest of every local-procedure declaration context visible inside this
    /// nested function. ConstStore restoration combines it with the restored
    /// function identity and a direct call's checked binder to derive stable
    /// local-procedure specialization identities.
    local_proc_context_digest: ?names.TypeDigest = null,
};

/// Stable identity of the explicit dispatch evidence captured by one
/// specialization. Equal callable/type requests with different evidence must
/// remain distinct specializations.
pub const EvidenceDigest = extern struct {
    bytes: [32]u8 = @as([32]u8, @splat(0)),
};

/// The structural codec derivation whose checked call contract identifies a
/// specialization context.
pub const CodecContractKind = enum(u8) {
    parser,
    encoder,
};

/// Collision-authoritative specialization context for a procedure whose body
/// is lowered beneath one exact checker-generated codec contract boundary.
pub const CodecContractIdentity = struct {
    module: names.CheckedModuleDigest,
    derivation: static_dispatch.GeneratedCodecDerivationId,
    kind: CodecContractKind,
    constructor_ty_digest: names.TypeDigest,
    constructor_ty: Type.TypeId,
    shape_ty_digest: names.TypeDigest,
    shape_ty: Type.TypeId,
};

/// An optional `CodecContractIdentity` at its own size.
pub const OptionalCodecContractIdentity = collections.OptionalStruct(CodecContractIdentity, "constructor_ty");

/// Function template plus source and monomorphic type identities.
/// What `FnTemplate.provided_low_level` records about a template's checked
/// provided low-level operation.
pub const ProvidedLowLevel = enum(u8) {
    none,
    operation,
    /// The operation has type-only operands (`LowLevel.typeOnlyOperands`).
    /// They have no runtime value, so every inline mode substitutes the body
    /// at its calls.
    operation_with_type_only_operands,

    /// What a template whose checked provided operation is `op` records.
    pub fn of(op: ?can.CIR.Expr.LowLevel) ProvidedLowLevel {
        const provided = op orelse return .none;
        return if (provided.typeOnlyOperands() == 0) .operation else .operation_with_type_only_operands;
    }
};

/// Data a specialized function carries about the checked template it comes
/// from.
pub const FnTemplate = struct {
    /// Identity in the common frozen Monotype owner, stamped by lifting.
    /// Consumer-specific symbols and layout specializations never replace it.
    frozen_fn: collections.OptionalId(FnId) = .none,
    fn_def: FnDef,
    source_fn_ty: checked.CheckedTypeId,
    source_fn_key: names.TypeDigest,
    mono_fn_ty: Type.TypeId,
    /// For a nested function, the function type of the template specialization
    /// it was lowered in, which names the variables a stored value of it keeps
    /// no other record of. Not part of the function's identity: a body that
    /// depended on one would have a different request or evidence.
    owner_fn_ty: collections.OptionalId(Type.TypeId) = .none,
    evidence_digest: EvidenceDigest = .{},
    /// `specIdentityKey` of the specialization this template was reserved
    /// for, computed before the body exists. Null for functions that are not template
    /// specializations.
    spec_key: ?names.TypeDigest = null,
    /// Set for a closed specialization of a Builtin template whose checked
    /// provided low-level operation is on `LowLevel.procedureKeyedByLayout`'s
    /// allow list. Direct LIR identifies the plain procedure of such a
    /// specialization by its argument and result layouts, so specializations
    /// whose closed types commit the same layouts share one procedure
    /// (design.md "Layout-Keyed Builtin Procedures").
    procedure_keyed_by_layout: bool = false,
    /// Whether this is a specialization of a Builtin template whose body is
    /// its checked provided low-level operation
    /// (`CheckedProcedureTemplate.provided_low_level`). The compiler defines
    /// that body, so a caller that substitutes it at a call depends on no
    /// source but its own.
    provided_low_level: ProvidedLowLevel = .none,
    /// The checked template is called at exactly one site of its module's
    /// source and from nowhere else (`templateHasSingleSourceCall`), stamped
    /// when Monotype finalizes the program. Dev inline analysis decides
    /// single-use inlining by this flag, which is the same in every program.
    single_source_call: bool = false,
    /// For a function of the root app module: the template it comes from (its
    /// own, or its nested owner's) named by module name and definition name
    /// rather than by the module's content key and template ordinals, so an
    /// edit elsewhere in the module leaves the procedure identities derived
    /// from it, and those of every specialization that receives it as a
    /// function value, unchanged. The procedure's own code is keyed by its
    /// `LIR.LirProcSpec.code_key`. Stamped when Monotype finalizes the
    /// program.
    site_identity: ?names.TypeDigest = null,
    /// `evidence_digest` with the root app module's views and method
    /// templates named by site (`fnEvidenceSiteDigest`), when the evidence
    /// names any; seeds procedure identity in place of `evidence_digest`.
    /// Stamped when Monotype finalizes the program.
    evidence_site_digest: ?EvidenceDigest = null,
    /// The procedure was lowered only for discovery (design.md "Demand-Driven
    /// Compile-Time Specialization"): a never-run stub, or a body whose
    /// requests may name such stubs. It is part of the procedure's identity,
    /// so such a procedure never stands for, or is merged with, the procedure
    /// an evaluation lowers from the same template and types.
    discovery: bool = false,
    /// Explicit dispatch selections captured when this specialization was
    /// created, retained for compile-time function values.
    const_evidence: ConstEvidenceSpans = .{},
    const_evidence_frames: Span(check.ConstStore.ConstFnEvidenceFrame) = Span(check.ConstStore.ConstFnEvidenceFrame).empty(),
    const_evidence_frame_head: collections.OptionalU32 = .none,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(FnTemplate) == 368);
}

/// A specialized Monotype function.
pub const Fn = struct {
    source: FnTemplate,
};

/// Direct function slot in a Monotype program.
pub const FnSlot = union(enum(u8)) {
    local: FnId,
};

/// Identifier for a hosted callable in durable specialization identities.
pub const HostedId = enum(u32) { _ };
/// Identifier for a compiler-generated callable in durable specialization identities.
pub const GeneratedId = enum(u32) { _ };

/// Stable callable identity used to reuse or cache a specialization.
pub const CallableIdentity = union(enum(u8)) {
    proc_template: struct {
        module: names.CheckedModuleDigest,
        proc_base: u32,
        template: u32,
    },
    nested_site: struct {
        module: names.CheckedModuleDigest,
        owner_proc_base: u32,
        owner_template: u32,
        owner_fn_digest: names.TypeDigest,
        site: u32,
        /// Set iff `site` is a default-root site: the declaring module's
        /// content identity (the site id is relative to THAT module's site
        /// table, so the identity must participate in the callable identity).
        default_root_module: ?names.ModuleContentIdentity = null,
    },
    hosted: HostedId,
    generated: GeneratedId,
};

/// Full specialization identity: the checked callable, the scope and context
/// its body resolves dispatch in, and the closed monomorphic function type
/// the reserving call site REQUESTED.
///
/// The checked source function type a call site instantiated the callable
/// from is deliberately absent. The callable says which checked body to
/// lower; that type is the requesting graph's instantiation context, which
/// the graph may memoize by. Two call sites reaching the same callable at the
/// same closed Monotype type, evidence, and codec context name
/// ONE specialization even when their checked source types differ—as they do
/// when one is annotated with a transparent alias of the other's type
/// (`design.md`). No identity derived from the record may reintroduce that
/// provenance either: the record keeps whichever requester reserved it, so a
/// derived identity that read it would disagree between programs.
///
/// The identity is immutable: it is written once when the record is reserved
/// and never rewritten. Body evidence that refines the requested type is data
/// on the `SpecRecord` (its `solved_fn_ty` view), reachable through an
/// additional lookup alias—never a rekey of this identity.
pub const SpecIdentity = struct {
    callable: CallableIdentity,
    evidence_digest: EvidenceDigest,
    /// Exact lowering-only context required by generated codec method bodies.
    /// Zero for ordinary specializations.
    codec_contract_digest: names.TypeDigest,
    /// Exact collision authority for `codec_contract_digest`.
    codec_contract: ?CodecContractIdentity,
    /// Cached typeEql digest; checked provenance stays on request_fn_ty.
    request_fn_ty_digest: names.TypeDigest,
    request_fn_ty: Type.TypeId,
};

/// Content key of a specialization identity: the callable rendered by tag
/// and content plus every digest field, so two modules requesting the same
/// specialization get one key.
/// The request type uses the same cached equality digest as local reservation,
/// so checked type ids and alias provenance do not change the key. Identical
/// for the same request in every program, and computable at reservation.
/// Because the identity carries no caller provenance, neither does this key:
/// a call site that reaches this specialization through a transparent alias
/// computes the same key as one that names the backing type.
pub fn specIdentityKey(identity: SpecIdentity) names.TypeDigest {
    var hasher = TypeDigestHasher.init();
    hasher.update("roc.monotype.spec-key.v4");
    switch (identity.callable) {
        .proc_template => |template| {
            hasher.update("proc_template");
            hasher.update(&template.module.bytes);
            writeU32(&hasher, template.proc_base);
            writeU32(&hasher, template.template);
        },
        .nested_site => |site| {
            hasher.update("nested_site");
            hasher.update(&site.module.bytes);
            writeU32(&hasher, site.owner_proc_base);
            writeU32(&hasher, site.owner_template);
            hasher.update(&site.owner_fn_digest.bytes);
            writeU32(&hasher, site.site);
            if (site.default_root_module) |module| {
                hasher.update("default_root");
                hasher.update(&module.bytes);
            } else {
                hasher.update("no_default_root");
            }
        },
        .hosted => |hosted| {
            hasher.update("hosted");
            writeU32(&hasher, @backingInt(hosted));
        },
        .generated => |generated| {
            hasher.update("generated");
            writeU32(&hasher, @backingInt(generated));
        },
    }
    hasher.update(&identity.evidence_digest.bytes);
    hasher.update(&identity.codec_contract_digest.bytes);
    hasher.update(&identity.request_fn_ty_digest.bytes);
    return .{ .bytes = hasher.finalResult() };
}

/// Lifecycle state for a specialization record.
pub const SpecStatus = enum(u8) {
    reserved,
    lowering,
    ready,
};

/// Durable record describing one reserved, lowering, or ready specialization.
///
/// `identity` is the immutable creation-time key, and its requested type is
/// the record's request view. `solved_fn_ty` is data: it mirrors the request
/// view until `.ready` records the body's solved type, which only ever makes
/// it more specific; a finished record is never widened (one-way snapshot
/// rule).
pub const SpecRecord = struct {
    identity: SpecIdentity,
    solved_fn_ty: Type.TypeId,
    solved_fn_ty_digest: names.TypeDigest,
    fn_id: FnId,
    status: SpecStatus,
};

/// The body key `source_fn_key` holds for a compiler-generated callable, or
/// null when `fn_def` already names the body.
///
/// The slot has two readings, decided by callable kind (`design.md`). For a
/// checked template, nested function, or hosted procedure it is the checked
/// type the REQUESTER instantiated the callable from: caller provenance, which
/// identity must drop, since a record keeps whichever requester reserved it.
/// For a generated body—an interpolation or field-names step, a parser or
/// encoder runtime, a generated encoder callback—the producer has no checked
/// declaration to name and writes the body's own identity there instead;
/// several such bodies share one `fn_def`, evidence, and Monotype type, so
/// identity must keep it.
///
/// `checked_generated` also covers an unavailable-hosted crash stub and a
/// result-row widening adapter, whose slot is provenance. Keying that kind
/// here keeps those two conservatively distinct per requester: it costs reuse
/// and cannot lose a distinction, and neither is an object-cache entry, so no
/// key can disagree with their identity.
pub fn generatedBodyKey(template: FnTemplate) ?names.TypeDigest {
    return switch (template.fn_def) {
        .checked_generated,
        .parser_runtime,
        .encoder_for_runtime,
        => template.source_fn_key,
        .local_template,
        .imported_template,
        .nested,
        .local_hosted,
        .imported_hosted,
        => null,
    };
}

/// Compare the fields that make two function templates identical for Monotype:
/// the checked callable, the generated-body key when the callable has one, its
/// dispatch evidence, and the Monotype type it was requested at. Caller
/// provenance is deliberately absent (see `generatedBodyKey`).
pub fn fnTemplateIdentityEql(lhs: FnTemplate, rhs: FnTemplate) bool {
    if (!std.meta.eql(lhs.fn_def, rhs.fn_def)) return false;
    const lhs_body = generatedBodyKey(lhs);
    const rhs_body = generatedBodyKey(rhs);
    if ((lhs_body == null) != (rhs_body == null)) return false;
    if (lhs_body) |lhs_key| {
        if (!std.mem.eql(u8, lhs_key.bytes[0..], rhs_body.?.bytes[0..])) return false;
    }
    return std.mem.eql(u8, lhs.evidence_digest.bytes[0..], rhs.evidence_digest.bytes[0..]) and
        lhs.mono_fn_ty == rhs.mono_fn_ty;
}

/// Where a function template's stored evidence vector sits in its program's
/// three evidence columns. Entry payload indexes are relative to the
/// template's own `targets` and `structurals` spans.
pub const ConstEvidenceSpans = struct {
    nodes: Span(check.ConstStore.ConstFnEvidence) = Span(check.ConstStore.ConstFnEvidence).empty(),
    targets: Span(check.ConstStore.ConstFnTargetEvidence) = Span(check.ConstStore.ConstFnTargetEvidence).empty(),
    structurals: Span(check.ConstStore.ConstFnStructuralEvidence) = Span(check.ConstStore.ConstFnStructuralEvidence).empty(),

    /// Whether the template retained no evidence entries.
    pub fn isEmpty(self: ConstEvidenceSpans) bool {
        return self.nodes.len == 0;
    }
};

/// Compute a digest for a Monotype function template, over exactly the fields
/// `fnTemplateIdentityEql` compares. Takes the type store mutable because type
/// digests are computed through the store's cache.
pub fn fnTemplateDigest(template: FnTemplate, types: *Type.Store, name_store: *const names.NameStore) names.TypeDigest {
    var hasher = TypeDigestHasher.init();
    writeFnDef(&hasher, name_store, template.fn_def);
    if (generatedBodyKey(template)) |body_key| {
        writeBytes(&hasher, "generated_body");
        writeBytes(&hasher, &body_key.bytes);
    } else {
        writeBytes(&hasher, "no_generated_body");
    }
    writeBytes(&hasher, &template.evidence_digest.bytes);
    const mono_digest = types.specializationDigest(name_store, template.mono_fn_ty);
    writeBytes(&hasher, &mono_digest.bytes);
    return .{ .bytes = hasher.finalResult() };
}

/// Compute the stable specialization digest from durable evidence topology,
/// checked callable type keys, and lexical frames carried by a function template.
pub fn fnEvidenceDigest(
    evidence: check.ConstStore.ConstFnEvidenceVector,
    frames: []const check.ConstStore.ConstFnEvidenceFrame,
    head: ?u32,
) EvidenceDigest {
    var hasher = TypeDigestHasher.init();
    writeFnEvidence(&hasher, evidence, frames, head, ContentEvidenceNames{});
    return .{ .bytes = hasher.finalResult() };
}

/// Name evidence's checked type views by explicit producer value contexts.
/// Procedure targets keep their exact body identities. Callers must exclude
/// local-procedure targets, whose view also owns the local body address.
pub fn fnEvidenceContextDigest(
    evidence: check.ConstStore.ConstFnEvidenceVector,
    frames: []const check.ConstStore.ConstFnEvidenceFrame,
    head: ?u32,
    contexts: anytype,
) EvidenceDigest {
    const ContextNames = struct {
        contexts: @TypeOf(contexts),
        fn module(_: @This(), _: *const [32]u8) ?void {
            return null;
        }
        fn template(_: @This(), _: names.ProcTemplate) ?names.TypeDigest {
            return null;
        }
        /// Producer context for an evidence view, when supplied.
        pub fn moduleContext(self: @This(), key: *const [32]u8) ?[32]u8 {
            return self.contexts.get(key.*);
        }
    };
    var hasher = TypeDigestHasher.init();
    writeFnEvidence(&hasher, evidence, frames, head, ContextNames{ .contexts = contexts });
    return .{ .bytes = hasher.finalResult() };
}

/// Names evidence's modules and method templates by content.
const ContentEvidenceNames = struct {
    fn module(_: ContentEvidenceNames, _: *const [32]u8) ?void {
        return null;
    }

    fn template(_: ContentEvidenceNames, _: names.ProcTemplate) ?names.TypeDigest {
        return null;
    }
};

/// The digest of retained function evidence with the root app module's
/// views and method templates named by site (`FnTemplate.site_identity`)
/// rather than content: `site_names.module(bytes)` is non-null for the app
/// module's key, and `site_names.template(template)` is a method template's
/// site identity. Seeds a procedure's identity, so a specialization that
/// dispatches to an app method keeps its identity across edits that leave
/// the method's declaration alone.
pub fn fnEvidenceSiteDigest(
    evidence: check.ConstStore.ConstFnEvidenceVector,
    frames: []const check.ConstStore.ConstFnEvidenceFrame,
    head: ?u32,
    site_names: anytype,
) EvidenceDigest {
    var hasher = TypeDigestHasher.init();
    writeFnEvidence(&hasher, evidence, frames, head, site_names);
    return .{ .bytes = hasher.finalResult() };
}

/// A fast hash of retained function evidence over exactly the bytes its
/// digest covers, for finding a stored conversion to compare with
/// `fnEvidenceEql`; never an identity by itself.
pub fn fnEvidenceBucket(
    evidence: check.ConstStore.ConstFnEvidenceVector,
    frames: []const check.ConstStore.ConstFnEvidenceFrame,
    head: ?u32,
) u64 {
    var hasher = std.hash.Wyhash.init(0);
    writeFnEvidence(&hasher, evidence, frames, head, ContentEvidenceNames{});
    return hasher.final();
}

fn writeFnEvidence(
    hasher: anytype,
    evidence: check.ConstStore.ConstFnEvidenceVector,
    frames: []const check.ConstStore.ConstFnEvidenceFrame,
    head: ?u32,
    site_names: anytype,
) void {
    writeBytes(hasher, "roc.monotype.fn_evidence.v8");
    writeU32(hasher, @intCast(evidence.nodes.len));
    for (evidence.nodes) |entry| {
        writeU8(hasher, @backingInt(entry));
        switch (entry) {
            .target => |target_index| {
                const target = evidence.target(target_index);
                writeU32(hasher, target.callable_contracts);
                writeEvidenceModule(hasher, &target.view.bytes, site_names);
                writeMethodTarget(hasher, target.method, target.method_callable_key, site_names);
                if (target.instantiation) |instantiation| {
                    writeU8(hasher, 1);
                    writeEvidenceModule(hasher, &instantiation.view.bytes, site_names);
                    writeBytes(hasher, &instantiation.callable_key.bytes);
                } else writeU8(hasher, 0);
                writeU8(hasher, @backingInt(target.nested));
                switch (target.nested) {
                    .resolved => |nested| {
                        writeU32(hasher, nested.count);
                        writeU32(hasher, nested.subtree_len);
                    },
                    .from_callable => {},
                }
            },
            .structural => |structural_index| {
                const structural = evidence.structural(structural_index);
                writeU32(hasher, structural.callable_contracts);
                writeStructuralDerivation(hasher, structural.derivation);
                if (structural.checked) |checked_structural| {
                    writeU8(hasher, 1);
                    if (checked_structural.codecContent()) |content| {
                        writeU8(hasher, 1);
                        writeBytes(hasher, &content.bytes);
                    } else {
                        writeU8(hasher, 0);
                        writeEvidenceModule(hasher, &checked_structural.recorded.view.bytes, site_names);
                    }
                    writeBytes(hasher, &checked_structural.dispatcherKey().bytes);
                    writeBytes(hasher, &checked_structural.callableKey().bytes);
                } else writeU8(hasher, 0);
            },
            .from_callable => |use| {
                writeU32(hasher, use.callable_contracts);
                writeU8(hasher, @intFromBool(use.independent_callable));
            },
            .from_scheme, .repeated => |index| writeU32(hasher, index),
            .unreachable_value, .checked_error => {},
        }
    }
    writeU32(hasher, @intCast(frames.len));
    for (frames) |frame| {
        writeU8(hasher, @backingInt(frame.scope_id));
        switch (frame.scope_id) {
            .root => {},
            .generalized => |scope| writeU32(hasher, scope),
        }
        writeOptionalU32(hasher, frame.parent.get());
        writeU32(hasher, frame.roots_start);
        writeU32(hasher, frame.roots_len);
    }
    writeOptionalU32(hasher, head);
}

/// Exact checked-identity equality for retained function evidence. Checked
/// callable ids are replay payload; their type keys are the durable identity.
pub fn fnEvidenceEql(
    left_evidence: check.ConstStore.ConstFnEvidenceVector,
    left_frames: []const check.ConstStore.ConstFnEvidenceFrame,
    left_head: ?u32,
    right_evidence: check.ConstStore.ConstFnEvidenceVector,
    right_frames: []const check.ConstStore.ConstFnEvidenceFrame,
    right_head: ?u32,
) bool {
    if (left_head != right_head or left_evidence.nodes.len != right_evidence.nodes.len or left_frames.len != right_frames.len) return false;
    if (left_evidence.nodes.ptr == right_evidence.nodes.ptr and left_evidence.targets.ptr == right_evidence.targets.ptr and
        left_evidence.structurals.ptr == right_evidence.structurals.ptr and left_frames.ptr == right_frames.ptr) return true;
    for (left_evidence.nodes, right_evidence.nodes) |left, right| {
        switch (left) {
            .target => |left_target| switch (right) {
                .target => |right_target| {
                    const left_payload = left_evidence.target(left_target);
                    const right_payload = right_evidence.target(right_target);
                    if (!fnEvidenceTargetEql(left_payload, right_payload) or !valueEql(left_payload.nested, right_payload.nested)) return false;
                },
                .structural, .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => return false,
            },
            .structural => |left_structural| switch (right) {
                .structural => |right_structural| if (!left_evidence.structural(left_structural).identityEql(right_evidence.structural(right_structural).*)) return false,
                .target, .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => return false,
            },
            .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => if (!std.meta.eql(left, right)) return false,
        }
    }
    for (left_frames, right_frames) |left, right| {
        if (!std.meta.eql(left, right)) return false;
    }
    return true;
}

/// Whether two target entries select the same target through the same checked
/// callable, whatever their nested evidence.
fn fnEvidenceTargetEql(left: *const check.ConstStore.ConstFnTargetEvidence, right: *const check.ConstStore.ConstFnTargetEvidence) bool {
    if (left.callable_contracts != right.callable_contracts) return false;
    if (!keyBytesEql(left.view, right.view)) return false;
    if (!methodTargetIdentityEql(left.method, left.method_callable_key, right.method, right.method_callable_key)) return false;
    if (left.instantiation) |left_instantiation| {
        const right_instantiation = right.instantiation orelse return false;
        if (!keyBytesEql(left_instantiation.view, right_instantiation.view)) return false;
        if (!keyBytesEql(left_instantiation.callable_key, right_instantiation.callable_key)) return false;
    } else if (right.instantiation != null) return false;
    return true;
}

/// Finds evidence a stored vector already holds, so its writer repeats that
/// evidence by index (`ConstFnEvidence.repeated`). Entries are matched by
/// content, under exactly the identity `fnEvidenceEql` compares, so how much
/// of the evidence shared memory while it was written never shows in the
/// stored form: equal evidence is written as equal vectors.
///
/// A written entry is represented by the node a later occurrence of it
/// takes: `.repeated` with its first node's index, or, for an entry with no
/// payload and no callable contracts, the node itself.
pub const FnEvidenceSharing = struct {
    const Entry = check.ConstStore.ConstFnEvidence;
    const Builder = check.ConstStore.ConstFnEvidenceBuilder;
    const Range = struct { start: u32, len: u32 };
    const Written = struct { node: u32, hash: u64, children: Range };
    /// A source vector by the address and length of its entries, which the
    /// writer keeps alive and unchanged while it writes.
    const Source = struct { address: usize, len: usize };

    /// The representatives of the entries written so far beneath each open
    /// vector, innermost last.
    open: std.ArrayList(Entry) = .empty,
    /// The representatives `written` and `vectors` name.
    representatives: std.ArrayList(Entry) = .empty,
    written: std.ArrayList(Written) = .empty,
    by_content: std.HashMapUnmanaged(u32, void, ByContent, std.hash_map.default_max_load_percentage) = .empty,
    vectors: std.AutoHashMapUnmanaged(Source, Range) = .empty,

    /// Hash an entry `written` holds.
    const ByContent = struct {
        written: []const Written,

        pub fn hash(self: ByContent, index: u32) u64 {
            return self.written[index].hash;
        }

        pub fn eql(_: ByContent, left: u32, right: u32) bool {
            return left == right;
        }
    };

    /// Compare a complete entry with those `written` holds.
    const Candidate = struct {
        node: u32,
        hash_value: u64,
        children: []const Entry,

        const Context = struct {
            sharing: *const FnEvidenceSharing,
            evidence: check.ConstStore.ConstFnEvidenceVector,

            pub fn hash(_: Context, candidate: Candidate) u64 {
                return candidate.hash_value;
            }

            pub fn eql(self: Context, candidate: Candidate, index: u32) bool {
                const earlier = self.sharing.written.items[index];
                if (earlier.hash != candidate.hash_value) return false;
                if (!payloadEql(self.evidence, candidate.node, earlier.node)) return false;
                const children = self.sharing.span(earlier.children);
                if (children.len != candidate.children.len) return false;
                for (children, candidate.children) |left, right| {
                    if (!std.meta.eql(left, right)) return false;
                }
                return true;
            }
        };
    };

    pub fn deinit(self: *FnEvidenceSharing, allocator: std.mem.Allocator) void {
        self.open.deinit(allocator);
        self.representatives.deinit(allocator);
        self.written.deinit(allocator);
        self.by_content.deinit(allocator);
        self.vectors.deinit(allocator);
    }

    /// Start a lexical chain, whose entries repeat only one another.
    pub fn beginChain(self: *FnEvidenceSharing, allocator: std.mem.Allocator) void {
        self.open.clearRetainingCapacity();
        self.representatives.clearRetainingCapacity();
        self.written.clearRetainingCapacity();
        // Clearing a map takes time in its capacity, which one large vector
        // must not charge to every later one.
        inline for (.{ &self.by_content, &self.vectors }) |map| {
            if (map.capacity() > 256) map.clearAndFree(allocator) else map.clearRetainingCapacity();
        }
    }

    fn span(self: *const FnEvidenceSharing, range: Range) []const Entry {
        return self.representatives.items[range.start..][0..range.len];
    }

    fn retain(self: *FnEvidenceSharing, allocator: std.mem.Allocator, entries: []const Entry) std.mem.Allocator.Error!Range {
        const start: u32 = @intCast(self.representatives.items.len);
        try self.representatives.appendSlice(allocator, entries);
        return .{ .start = start, .len = @intCast(entries.len) };
    }

    /// Write `entry`, which stands for itself wherever it occurs.
    pub fn appendSmall(self: *FnEvidenceSharing, allocator: std.mem.Allocator, nodes: *Builder, entry: Entry) std.mem.Allocator.Error!void {
        try nodes.appendSmall(allocator, entry);
        try self.open.append(allocator, entry);
    }

    /// Write `source` again if this chain already holds all of it. Returns
    /// whether it did.
    pub fn repeatVector(self: *FnEvidenceSharing, allocator: std.mem.Allocator, nodes: *Builder, source: anytype) std.mem.Allocator.Error!bool {
        const range = self.vectors.get(.{ .address = @intFromPtr(source.ptr), .len = source.len }) orelse return false;
        for (self.span(range)) |entry| try self.appendSmall(allocator, nodes, entry);
        return true;
    }

    /// Remember `source`, whose entries are the last ones written.
    pub fn finishVector(self: *FnEvidenceSharing, allocator: std.mem.Allocator, source: anytype) std.mem.Allocator.Error!void {
        const entries = try self.retain(allocator, self.open.items[self.open.items.len - source.len ..]);
        try self.vectors.put(allocator, .{ .address = @intFromPtr(source.ptr), .len = source.len }, entries);
    }

    /// Where an entry with a payload or callable contracts starts.
    pub const Start = struct { open: u32, node: u32, targets: u32, structurals: u32 };

    pub fn beginEntry(self: *const FnEvidenceSharing, nodes: *const Builder) Start {
        return .{
            .open = @intCast(self.open.items.len),
            .node = @intCast(nodes.nodes.items.len),
            .targets = @intCast(nodes.targets.items.len),
            .structurals = @intCast(nodes.structurals.items.len),
        };
    }

    /// Finish the entry begun at `start`, now that everything beneath it is
    /// written: keep it if this chain holds no equal entry, or else leave one
    /// node naming the equal entry in its place.
    pub fn finishEntry(self: *FnEvidenceSharing, allocator: std.mem.Allocator, nodes: *Builder, start: Start) std.mem.Allocator.Error!void {
        const children = self.open.items[start.open..];
        const evidence = nodes.vector();
        const candidate: Candidate = .{ .node = start.node, .hash_value = contentHash(evidence, start.node, children), .children = children };
        const found = try self.by_content.getOrPutContextAdapted(
            allocator,
            candidate,
            Candidate.Context{ .sharing = self, .evidence = evidence },
            ByContent{ .written = self.written.items },
        );
        if (found.found_existing) {
            const first = self.written.items[found.key_ptr.*].node;
            // Every entry beneath this one equals one beneath `first`, so
            // nothing that stays names a node this drops.
            nodes.nodes.shrinkRetainingCapacity(start.node);
            nodes.targets.shrinkRetainingCapacity(start.targets);
            nodes.structurals.shrinkRetainingCapacity(start.structurals);
            self.open.shrinkRetainingCapacity(start.open);
            return try self.appendSmall(allocator, nodes, .{ .repeated = first });
        }
        found.key_ptr.* = @intCast(self.written.items.len);
        try self.written.append(allocator, .{ .node = start.node, .hash = candidate.hash_value, .children = try self.retain(allocator, children) });
        self.open.shrinkRetainingCapacity(start.open);
        try self.open.append(allocator, .{ .repeated = start.node });
    }

    fn contentHash(evidence: check.ConstStore.ConstFnEvidenceVector, node: u32, children: []const Entry) u64 {
        var hasher = std.hash.Wyhash.init(0);
        const entry = evidence.nodes[node];
        writeU8(&hasher, @backingInt(entry));
        writeU32(&hasher, evidence.trailingTrees(entry));
        switch (entry) {
            .target => |index| {
                const target = evidence.target(index);
                writeU32(&hasher, @backingInt(target.method.def_idx));
                hasher.update(&target.view.bytes);
                hasher.update(&target.method_callable_key.bytes);
                if (target.instantiation) |instantiation| hasher.update(&instantiation.callable_key.bytes);
            },
            .structural => |index| if (evidence.structural(index).checked) |checked_structural| {
                hasher.update(&checked_structural.dispatcherKey().bytes);
                hasher.update(&checked_structural.callableKey().bytes);
            },
            .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => {},
        }
        for (children) |child| {
            writeU8(&hasher, @backingInt(child));
            switch (child) {
                .from_scheme, .repeated => |index| writeU32(&hasher, index),
                .target, .structural, .from_callable, .unreachable_value, .checked_error => {},
            }
        }
        return hasher.final();
    }

    /// Whether two entries of one vector are equal but for what is beneath
    /// them.
    fn payloadEql(evidence: check.ConstStore.ConstFnEvidenceVector, left_node: u32, right_node: u32) bool {
        const left = evidence.nodes[left_node];
        const right = evidence.nodes[right_node];
        return switch (left) {
            .target => |left_index| switch (right) {
                .target => |right_index| blk: {
                    const left_target = evidence.target(left_index);
                    const right_target = evidence.target(right_index);
                    if (!fnEvidenceTargetEql(left_target, right_target)) break :blk false;
                    break :blk switch (left_target.nested) {
                        .resolved => |nested| right_target.nested == .resolved and right_target.nested.resolved.count == nested.count,
                        .from_callable => right_target.nested == .from_callable,
                    };
                },
                .structural, .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => false,
            },
            .structural => |left_index| switch (right) {
                .structural => |right_index| evidence.structural(left_index).identityEql(evidence.structural(right_index).*),
                .target, .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => false,
            },
            .from_callable, .from_scheme, .unreachable_value, .checked_error, .repeated => std.meta.eql(left, right),
        };
    }
};

/// Whether two digest keys hold the same bytes, compared as whole slices
/// rather than element by element.
fn keyBytesEql(left: anytype, right: @TypeOf(left)) bool {
    return std.mem.eql(u8, &left.bytes, &right.bytes);
}

/// `std.meta.eql`, except that byte arrays (the digests identity values
/// carry) are compared as whole slices rather than one byte at a time.
pub fn valueEql(left: anytype, right: @TypeOf(left)) bool {
    const T = @TypeOf(left);
    switch (@typeInfo(T)) {
        .@"struct" => |info| {
            inline for (info.field_names) |field_name| {
                if (!valueEql(@field(left, field_name), @field(right, field_name))) return false;
            }
            return true;
        },
        .@"union" => |info| {
            if (info.tag_type == null) @compileError("valueEql needs a tagged union");
            const left_tag = std.meta.activeTag(left);
            if (left_tag != std.meta.activeTag(right)) return false;
            inline for (info.field_names) |field_name| {
                if (@field(std.meta.Tag(T), field_name) == left_tag) {
                    return valueEql(@field(left, field_name), @field(right, field_name));
                }
            }
            unreachable; // the loop visits every union field, so one of them is the active tag
        },
        .array => |info| {
            if (info.child == u8) return std.mem.eql(u8, &left, &right);
            for (left, right) |left_item, right_item| {
                if (!valueEql(left_item, right_item)) return false;
            }
            return true;
        },
        .optional => {
            const left_value = left orelse return right == null;
            const right_value = right orelse return false;
            return valueEql(left_value, right_value);
        },
        .type, .void, .bool, .noreturn, .int, .float, .pointer, .comptime_float, .comptime_int, .undefined, .null, .error_union, .error_set, .@"enum", .@"fn", .@"opaque", .frame, .@"anyframe", .vector, .enum_literal, .spirv => return std.meta.eql(left, right),
    }
}

fn methodTargetIdentityEql(
    left: static_dispatch.MethodTarget,
    left_callable_key: names.CanonicalTypeKey,
    right: static_dispatch.MethodTarget,
    right_callable_key: names.CanonicalTypeKey,
) bool {
    return left.def_idx == right.def_idx and
        valueEql(left.kind, right.kind) and
        keyBytesEql(left_callable_key, right_callable_key);
}

fn writeEvidenceModule(hasher: anytype, bytes: *const [32]u8, site_names: anytype) void {
    if (comptime @hasDecl(@TypeOf(site_names), "moduleContext")) {
        if (site_names.moduleContext(bytes)) |context| {
            writeBytes(hasher, "checked-value-context");
            writeBytes(hasher, &context);
            return;
        }
    }
    if (site_names.module(bytes)) |_| {
        writeBytes(hasher, "app-module");
    } else {
        writeBytes(hasher, bytes);
    }
}

fn writeMethodTarget(
    hasher: anytype,
    target: static_dispatch.MethodTarget,
    callable_key: names.CanonicalTypeKey,
    site_names: anytype,
) void {
    // A method of the root app module is named by its declaration.
    switch (target.kind) {
        .procedure => |procedure| if (site_names.template(procedure.template)) |site| {
            writeBytes(hasher, "site-method");
            writeBytes(hasher, &site.bytes);
            return;
        },
        .local_proc, .structural, .callable_binding => {},
    }
    writeU32(hasher, @backingInt(target.def_idx));
    writeU8(hasher, @backingInt(target.kind));
    switch (target.kind) {
        .procedure => |procedure| {
            const proc_module = names.procedureValueModuleDigest(procedure.proc);
            writeBytes(hasher, &proc_module.bytes);
            writeU32(hasher, @backingInt(procedure.proc.proc_base));
            const template_module = names.procTemplateModuleDigest(procedure.template);
            writeBytes(hasher, &template_module.bytes);
            writeU32(hasher, @backingInt(procedure.template.proc_base));
            writeU32(hasher, @backingInt(procedure.template.template));
        },
        .local_proc => |local| {
            writeEvidenceModule(hasher, &local.module.bytes, site_names);
            writeU32(hasher, @backingInt(local.binder));
            writeU32(hasher, @backingInt(local.expr));
        },
        .callable_binding => |binding| {
            writeBytes(hasher, &binding.module.bytes);
            writeU32(hasher, @backingInt(binding.template));
        },
        .structural => |kind| writeU8(hasher, @backingInt(kind)),
    }
    writeBytes(hasher, &callable_key.bytes);
}

fn writeStructuralDerivation(hasher: anytype, derivation: static_dispatch.StructuralDerivation) void {
    writeU8(hasher, @backingInt(derivation));
    switch (derivation) {
        .map, .map_effectful => |plan| {
            writeU32(hasher, @backingInt(plan.tag));
            writeU32(hasher, plan.payload_index);
        },
        .equality, .hash, .parser, .encoder => {},
    }
}

fn writeOptionalU32(hasher: anytype, value: ?u32) void {
    if (value) |actual| {
        writeU8(hasher, 1);
        writeU32(hasher, actual);
    } else writeU8(hasher, 0);
}

test "function evidence identity uses checked callable type keys" {
    var method_key: names.CanonicalTypeKey = .{};
    method_key.bytes[0] = 1;
    var instantiation_key: names.CanonicalTypeKey = .{};
    instantiation_key.bytes[0] = 2;
    const frames = [_]check.ConstStore.ConstFnEvidenceFrame{
        check.ConstStore.ConstFnEvidenceFrame.init(.root, null, 0, 1),
    };
    const nodes = [_]check.ConstStore.ConstFnEvidence{.{ .target = 0 }};
    const left_targets = [_]check.ConstStore.ConstFnTargetEvidence{.{
        .view = .{},
        .method = .{
            .def_idx = @fromBackingInt(@intCast(4)),
            .kind = .{ .structural = .parser },
            .callable_ty = @fromBackingInt(@intCast(5)),
        },
        .method_callable_key = method_key,
        .instantiation = .{
            .view = .{},
            .callable_key = instantiation_key,
            .callable_ty = @fromBackingInt(@intCast(6)),
        },
        .nested = .from_callable,
    }};
    var right_targets = left_targets;
    right_targets[0].method.callable_ty = @fromBackingInt(@intCast(7));
    right_targets[0].instantiation.?.callable_ty = @fromBackingInt(@intCast(8));
    const left: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &nodes, .targets = &left_targets };
    const right: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &nodes, .targets = &right_targets };

    try std.testing.expect(fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expectEqual(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0));

    right_targets[0].method_callable_key.bytes[0] = 9;
    try std.testing.expect(!fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expect(!std.meta.eql(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0)));

    right_targets[0].method_callable_key = method_key;
    right_targets[0].instantiation.?.callable_key.bytes[0] = 9;
    try std.testing.expect(!fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expect(!std.meta.eql(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0)));

    const symbolic_frames = [_]check.ConstStore.ConstFnEvidenceFrame{
        check.ConstStore.ConstFnEvidenceFrame.init(.root, null, 0, 2),
    };
    const symbolic_left_nodes = [_]check.ConstStore.ConstFnEvidence{
        .{ .from_callable = .{ .independent_callable = false } },
        .unreachable_value,
    };
    const symbolic_right_nodes = [_]check.ConstStore.ConstFnEvidence{
        .unreachable_value,
        .{ .from_callable = .{ .independent_callable = false } },
    };
    const symbolic_left: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &symbolic_left_nodes };
    const symbolic_right: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &symbolic_right_nodes };
    // The vector position owns the symbolic requirement's identity.
    try std.testing.expect(!fnEvidenceEql(symbolic_left, &symbolic_frames, 0, symbolic_right, &symbolic_frames, 0));
    try std.testing.expect(!std.meta.eql(
        fnEvidenceDigest(symbolic_left, &symbolic_frames, 0),
        fnEvidenceDigest(symbolic_right, &symbolic_frames, 0),
    ));
    var independent_nodes = symbolic_left_nodes;
    independent_nodes[0].from_callable.independent_callable = true;
    const independent: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &independent_nodes };
    try std.testing.expect(!fnEvidenceEql(symbolic_left, &symbolic_frames, 0, independent, &symbolic_frames, 0));
    try std.testing.expect(!std.meta.eql(
        fnEvidenceDigest(symbolic_left, &symbolic_frames, 0),
        fnEvidenceDigest(independent, &symbolic_frames, 0),
    ));
}

/// Evidence whose every entry is a target, for tests of its stored form.
const TestEvidence = struct {
    def: u32,
    nested: []const TestEvidence,

    /// `depth` layers of two methods that each require both methods of the
    /// layer below. With `share`, a layer's four references to the layer below
    /// are two uses of one vector; without it, each has a copy of its own.
    fn layers(arena: std.mem.Allocator, depth: u32, share: bool) std.mem.Allocator.Error![]const TestEvidence {
        if (depth == 0) return &.{};
        const below = try layers(arena, depth - 1, share);
        const vector = try arena.alloc(TestEvidence, 2);
        vector[0] = .{ .def = 2 * depth, .nested = below };
        vector[1] = .{ .def = 2 * depth + 1, .nested = if (share) below else try layers(arena, depth - 1, share) };
        return vector;
    }

    fn store(
        vector: []const TestEvidence,
        sharing: *FnEvidenceSharing,
        nodes: *check.ConstStore.ConstFnEvidenceBuilder,
    ) std.mem.Allocator.Error!void {
        const gpa = std.testing.allocator;
        if (vector.len == 0 or try sharing.repeatVector(gpa, nodes, vector)) return;
        for (vector) |entry| {
            const start = sharing.beginEntry(nodes);
            try nodes.appendTarget(gpa, .{
                .view = .{},
                .method = .{
                    .def_idx = @fromBackingInt(entry.def),
                    .kind = .{ .structural = .parser },
                    .callable_ty = @fromBackingInt(@intCast(5)),
                },
                .method_callable_key = .{},
                .instantiation = null,
                .nested = .from_callable,
            });
            try store(entry.nested, sharing, nodes);
            nodes.targets.items[start.targets].nested = .{ .resolved = .{
                .count = @intCast(entry.nested.len),
                .subtree_len = @intCast(nodes.nodes.items.len - start.node - 1),
            } };
            try sharing.finishEntry(gpa, nodes, start);
        }
        try sharing.finishVector(gpa, vector);
    }
};

test "issue 14847: equal evidence has one stored form, which holds each entry once" {
    const gpa = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    var sharing: FnEvidenceSharing = .{};
    defer sharing.deinit(gpa);
    var stored: [2]check.ConstStore.ConstFnEvidenceBuilder = .{ .{}, .{} };
    defer for (&stored) |*nodes| nodes.deinit(gpa);
    for (&stored, [_]bool{ true, false }) |*nodes, share| {
        sharing.beginChain(gpa);
        try TestEvidence.store(try TestEvidence.layers(arena.allocator(), 8, share), &sharing, nodes);
        // Eight layers of two entries, and what the second entry of each layer
        // but the last repeats.
        try std.testing.expectEqual(@as(usize, 16), nodes.targets.items.len);
        try std.testing.expectEqual(@as(usize, 16 + 14), nodes.nodes.items.len);
        try std.testing.expectEqual(
            @as(?usize, nodes.nodes.items.len),
            try check.ConstStore.ConstStore.evidenceVectorEnd(gpa, nodes.vector(), 0, 0, 2),
        );
    }
    const frames = [_]check.ConstStore.ConstFnEvidenceFrame{
        check.ConstStore.ConstFnEvidenceFrame.init(.root, null, 0, 2),
    };
    const left = stored[0].vector();
    const right = stored[1].vector();
    try std.testing.expect(fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expectEqual(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0));

    // One entry that differs is written, and so is everything above it.
    var other: check.ConstStore.ConstFnEvidenceBuilder = .{};
    defer other.deinit(gpa);
    const leaf = [_]TestEvidence{.{ .def = 1, .nested = &.{} }};
    const leaf_copy = [_]TestEvidence{.{ .def = 1, .nested = &.{} }};
    const different = [_]TestEvidence{.{ .def = 2, .nested = &.{} }};
    const roots = [_]TestEvidence{
        .{ .def = 3, .nested = &leaf },
        .{ .def = 3, .nested = &leaf_copy },
        .{ .def = 3, .nested = &different },
    };
    sharing.beginChain(gpa);
    try TestEvidence.store(&roots, &sharing, &other);
    try std.testing.expectEqualSlices(
        check.ConstStore.ConstFnEvidence,
        &.{ .{ .target = 0 }, .{ .target = 1 }, .{ .repeated = 0 }, .{ .target = 2 }, .{ .target = 3 } },
        other.nodes.items,
    );
}

fn writeFnDef(hasher: *TypeDigestHasher, name_store: *const names.NameStore, fn_def: FnDef) void {
    // Whether a template was requested from its own module or from an
    // importer changes nothing about the code it lowers to, so both spellings
    // digest alike.
    switch (fn_def) {
        .local_template => |template| {
            writeBytes(hasher, "template");
            writeProcTemplate(hasher, template);
        },
        .imported_template => |template| {
            writeBytes(hasher, "template");
            writeProcTemplate(hasher, template);
        },
        .nested => |nested| {
            writeBytes(hasher, "nested");
            writeProcTemplate(hasher, nested.owner);
            writeU32(hasher, @backingInt(nested.site));
            if (nested.default_root) |identity| {
                writeBytes(hasher, "default_root");
                writeBytes(hasher, &identity.bytes);
            } else {
                writeBytes(hasher, "no_default_root");
            }
            writeBytes(hasher, &nested.context_fn_key.bytes);
            if (nested.local_proc_context_digest) |digest| {
                writeBytes(hasher, "local_proc_contexts");
                writeBytes(hasher, &digest.bytes);
            } else {
                writeBytes(hasher, "no_local_proc_contexts");
            }
        },
        .local_hosted => |hosted| {
            writeBytes(hasher, "hosted");
            writeHostedFn(hasher, name_store, hosted);
        },
        .imported_hosted => |hosted| {
            writeBytes(hasher, "hosted");
            writeHostedFn(hasher, name_store, hosted);
        },
        .checked_generated => |template| {
            writeBytes(hasher, "checked_generated");
            writeProcTemplate(hasher, template);
        },
        .parser_runtime => |runtime| {
            writeBytes(hasher, "parser_runtime");
            writeProcTemplate(hasher, runtime.owner);
            writeU32(hasher, @backingInt(runtime.expr));
        },
        .encoder_for_runtime => |runtime| {
            writeBytes(hasher, "encoder_for_runtime");
            writeProcTemplate(hasher, runtime.owner);
            writeU32(hasher, @backingInt(runtime.expr));
        },
    }
}

fn writeHostedFn(hasher: *TypeDigestHasher, name_store: *const names.NameStore, hosted: HostedFn) void {
    // The dispatch slot is assigned per program and is not part of the code
    // the hosted function names.
    writeProcTemplate(hasher, hosted.template);
    writeBytes(hasher, name_store.externalSymbolNameText(hosted.external_symbol_name));
}

fn writeProcTemplate(hasher: *TypeDigestHasher, template: names.ProcTemplate) void {
    const module_digest = names.procTemplateModuleDigest(template);
    hasher.update(&module_digest.bytes);
    writeU32(hasher, @backingInt(template.proc_base));
    writeU32(hasher, @backingInt(template.template));
}

fn writeBytes(hasher: anytype, bytes: []const u8) void {
    writeU32(hasher, @intCast(bytes.len));
    hasher.update(bytes);
}

fn writeU8(hasher: anytype, value: u8) void {
    hasher.update(&.{value});
}

fn writeU32(hasher: anytype, value: u32) void {
    const little = std.mem.nativeToLittle(u32, value);
    hasher.update(std.mem.asBytes(&little));
}

/// Local binding with its symbol, type, and optional checked binder.
pub const Local = struct {
    id: LocalId,
    symbol: Common.Symbol,
    ty: Type.TypeId,
    identity: LocalIdentity = .{},
    /// Whether this local, when captured, is a lexical value or a top-level
    /// root's recursive binding; carried to `ConstStore` captures.
    capture_kind: checked.ConstCaptureKind = .lexical,
};

/// A local's optional checked identities. `CaptureId` uses every `u32`
/// value, so each identity's presence is its own bit beside its raw value.
pub const LocalIdentity = struct {
    binder_raw: u32 = 0,
    capture_raw: u32 = 0,
    checked_capture_raw: u32 = 0,
    present: packed struct(u8) {
        binder: bool = false,
        capture: bool = false,
        checked_capture: bool = false,
        _: u5 = 0,
    } = .{},

    pub fn init(binder_id: ?check.CheckedBodies.BinderId, capture_id: ?checked.CaptureId, checked_capture_id: ?checked.CaptureId) LocalIdentity {
        var result: LocalIdentity = .{};
        result.setBinder(binder_id);
        result.setCaptureId(capture_id);
        result.setCheckedCaptureId(checked_capture_id);
        return result;
    }

    pub fn binder(self: LocalIdentity) ?check.CheckedBodies.BinderId {
        return if (self.present.binder) @fromBackingInt(self.binder_raw) else null;
    }

    /// Identity of this local as a closure capture. During construction this
    /// may be a checked binder/generated identity; final Monotype output
    /// replaces every present value with the final local's program-global
    /// post-check identity.
    pub fn captureId(self: LocalIdentity) ?checked.CaptureId {
        return if (self.present.capture) @fromBackingInt(self.capture_raw) else null;
    }

    /// Checked capture provenance for pre-lift target-key normalization and
    /// `ConstStore` publication. Alternative binders use their arm's
    /// representative key; durable runtime capture identity remains separate.
    pub fn checkedCaptureId(self: LocalIdentity) ?checked.CaptureId {
        return if (self.present.checked_capture) @fromBackingInt(self.checked_capture_raw) else null;
    }

    pub fn setBinder(self: *LocalIdentity, value: ?check.CheckedBodies.BinderId) void {
        self.present.binder = value != null;
        self.binder_raw = if (value) |id| @backingInt(id) else 0;
    }

    pub fn setCaptureId(self: *LocalIdentity, value: ?checked.CaptureId) void {
        self.present.capture = value != null;
        self.capture_raw = if (value) |id| @backingInt(id) else 0;
    }

    pub fn setCheckedCaptureId(self: *LocalIdentity, value: ?checked.CaptureId) void {
        self.present.checked_capture = value != null;
        self.checked_capture_raw = if (value) |id| @backingInt(id) else 0;
    }
};

/// Local id paired with its monomorphic type.
pub const TypedLocal = struct {
    local: LocalId,
    ty: Type.TypeId,
};

/// Record field expression entry.
pub const FieldExpr = struct {
    name: names.RecordFieldNameId,
    value: ExprId,
};

/// A record update whose base supplies every field not present in `fields`.
pub const RecordUpdate = struct {
    base: ExprId,
    fields: Span(FieldExpr),
};
/// One source-ordered segment in a flattened record-field access path.
pub const FieldAccessSegment = struct {
    field: names.RecordFieldNameId,
};

/// Tag expression entry.
pub const TagExpr = struct {
    name: names.TagNameId,
    payloads: Span(ExprId),
};

/// Lambda expression before lifting.
pub const LambdaExpr = struct {
    fn_id: FnId,
    args: Span(TypedLocal),
    body: ExprId,
    /// The locals a stored value of this function holds whether or not its
    /// body reads them, each bound around the lambda. A generated codec
    /// names here its encoding and every renamed field name, which its
    /// restore reads by generated capture id (design.md "Stored Function
    /// Capture Contract").
    stored_captures: Span(TypedLocal) = .empty(),
};

/// Call through a function value before lambda solving.
pub const CallValue = struct {
    callee: ExprId,
    args: Span(ExprId),
};

/// One explicit capture operand supplied at a lifted function reference /
/// direct call site. `id` is the `CaptureId` of the target function's capture
/// slot this operand fills; `value` is the expression that supplies it. Operand
/// spans after lifting are sorted by `id`, parallel to the target's canonically-sorted
/// capture slots, so every operand↔slot join is an exact keyed lookup with no
/// load-bearing order. At the lift boundary, the id's namespace explicitly
/// distinguishes a provisional checked key from an already-lifted key.
pub const CaptureOperand = struct {
    id: checked.CaptureId,
    value: ExprId,
};

/// Reference to a lifted function value. `captures` contains the explicit
/// operands used to build the callable payload, keyed by `CaptureId` and sorted
/// to match that function's canonically-sorted capture slots.
pub const LiftedFunctionValue = struct {
    fn_id: LiftedFnId,
    captures: Span(CaptureOperand) = Span(CaptureOperand).empty(),
};

/// Explicit operand for one closure capture before lifting. The producer records
/// the target slot's provisional key independently of the supplying expression.
/// Lifting normalizes this key through the target slot's identity exactly once.
pub const FnDefCapture = CaptureOperand;

/// Reference to a Monotype function value before lifting. `captures` contains
/// keyed explicit values recorded at the checked closure creation site.
pub const MonotypeFunctionValue = struct {
    fn_id: FnId,
    captures: Span(FnDefCapture) = Span(FnDefCapture).empty(),
};

/// Direct call target before or after Monotype lifting.
pub const ProcCallee = union(enum(u8)) {
    func: FnSlot,
    lifted: LiftedFnId,
};

/// Construct a direct call target for a local Monotype function.
pub fn localProcCallee(fn_id: FnId) ProcCallee {
    return .{ .func = .{ .local = fn_id } };
}

/// Construct a direct call target from an already-resolved function slot.
pub fn procCalleeForSlot(slot: FnSlot) ProcCallee {
    return .{ .func = slot };
}

/// Direct call to a known function.
pub const CallProc = struct {
    callee: ProcCallee,
    args: Span(ExprId),
    /// Explicit operands for the callee's lifted captures, keyed by `CaptureId`
    /// and sorted to match that callee's canonically-sorted capture slots. Empty
    /// before Monotype lifting has resolved direct call targets.
    captures: Span(CaptureOperand) = Span(CaptureOperand).empty(),
    /// This direct call is on an explicitly generated cold path. Later stages
    /// may use this to avoid inlining and to attach backend cold-call metadata;
    /// they must not infer coldness from callee names or source paths.
    is_cold: bool = false,
    /// The callee is the specialization this call's request shaped by its
    /// template's demand (design.md "Specialization By Demand"): the
    /// arguments and result keep this call's own types, while the callee's
    /// parameters and result carry demand holes and layout representatives
    /// where the call's types do not. The callee's signature holds no function
    /// type, so no lambda set crosses the call: later stages relate nothing
    /// across it, and accept the call's layouts at the callee's holes.
    demand_shaped: bool = false,
};

/// Low-level builtin call.
pub const LowLevelCall = struct {
    op: can.CIR.Expr.LowLevel,
    args: Span(ExprId),
};

/// Match expression with pattern branches.
pub const MatchExpr = struct {
    scrutinee: ExprId,
    branches: Span(Branch),
    comptime_site: ?ComptimeSiteId = null,
};

/// If expression with one or more conditional branches.
pub const IfExpr = struct {
    branches: Span(IfBranch),
    final_else: ExprId,
};

/// Compiler-generated branch that ties an ordinary presence condition to the
/// payload local whose initialization that condition represents. The
/// initialized branch may read `payload`; the uninitialized branch must not.
///
/// `payload` is a use of an enclosing binding, never a binder: the producer
/// (Monotype's generated record parser) binds each payload local as a parser
/// loop parameter whose initial value is `uninitialized_payload`, and this
/// switch reads that existing local. Capture analysis therefore treats it as
/// a free-variable occurrence, exactly like a `local` expression.
pub const InitializedPayloadSwitch = struct {
    cond: ExprId,
    cond_mask: u64 = 1,
    payload: LocalId,
    uninitialized_is_cold: bool = false,
    initialized: ExprId,
    uninitialized: ExprId,
};

/// Compiler-generated Try sequencing. This preserves ordinary `Try` values in
/// user code while giving LIR lowering an explicit producer/consumer edge for
/// `Ok` continuation and `Err` propagation.
pub const TrySequence = struct {
    try_expr: ExprId,
    ok_local: LocalId,
    /// The Err propagation edge is compiler-proven cold. LIR lowering may
    /// preserve this as explicit branch metadata; backends must not infer it.
    err_is_cold: bool = false,
    /// Explicit enclosing continuation for compiler-generated shared error
    /// propagation. Its single parameter has the input Try's Err payload type.
    /// Null preserves ordinary inline Err construction.
    err_target: ?JoinPointId = null,
    ok_body: ExprId,
};

/// Compiler-generated Try sequencing whose Ok payload is an immediately
/// destructured record. LIR lowering can bind the requested record fields
/// directly from the Ok tag payload instead of first materializing the whole
/// payload record.
pub const TryRecordSequence = struct {
    try_expr: ExprId,
    value_local: LocalId,
    value_field: names.RecordFieldNameId,
    rest_local: LocalId,
    rest_field: names.RecordFieldNameId,
    /// The Err propagation edge is compiler-proven cold. LIR lowering may
    /// preserve this as explicit branch metadata; backends must not infer it.
    err_is_cold: bool = false,
    /// Explicit enclosing continuation for compiler-generated shared error
    /// propagation. Its single parameter has the input Try's Err payload type.
    /// Null preserves ordinary inline Err construction.
    err_target: ?JoinPointId = null,
    ok_body: ExprId,
};

/// Block expression with statements and a final expression.
pub const BlockExpr = struct {
    statements: Span(StmtId),
    final_expr: ExprId,
};

/// Loop expression with loop parameters and initial values.
pub const LoopExpr = struct {
    params: Span(TypedLocal),
    initial_values: Span(ExprId),
    body: ExprId,
};

/// Continue expression carrying next loop values.
pub const ContinueExpr = struct {
    values: Span(ExprId),
};

/// A typed shared continuation introduced by generated Monotype or a later
/// specialization pass.
///
/// `body` is evaluated when a matching `jump` supplies `params`; `remainder`
/// is the expression that may transfer control to the join point. Both have
/// the enclosing expression's result type.
pub const JoinPointExpr = struct {
    id: JoinPointId,
    params: Span(TypedLocal),
    /// Lexically enclosing locals whose ownership is transferred into the
    /// shared body even when the body's value computation does not read them.
    /// ARC performs their eventual release once in the body.
    retained: Span(TypedLocal) = Span(TypedLocal).empty(),
    body: ExprId,
    remainder: ExprId,
};

/// Transfer control to a lexically enclosing join point.
pub const JumpExpr = struct {
    target: JoinPointId,
    args: Span(ExprId),
    /// Explicit sparse rebinding of lexically enclosing loop parameters before
    /// the jump. `loop_params` and `loop_values` are parallel; all values are
    /// evaluated before any parameter is replaced.
    loop_params: Span(TypedLocal) = Span(TypedLocal).empty(),
    loop_values: Span(ExprId) = Span(ExprId).empty(),
};

/// Source control-flow construct observed during compile-time finalization.
pub const ComptimeSiteKind = enum(u8) {
    match,
    destructure,
};

/// Metadata for one compile-time-observed control-flow site.
pub const ComptimeSite = struct {
    kind: ComptimeSiteKind,
    /// Checked module whose exhaustiveness-site ids and source regions this
    /// site names. A specialization may lower an imported body, so the site's
    /// owner is not the program's root module and cannot be recovered from
    /// the procedure the site ends up in.
    owner: Common.LoweringModuleId,
    region: base.Region,
    checked_site: collections.OptionalId(checked.CheckedExhaustivenessSiteId) = .none,
};

comptime {
    std.debug.assert(@sizeOf(ComptimeSite) == 20);
}

/// Typed Monotype expression.
pub const Expr = struct {
    ty: Type.TypeId,
    data: ExprData,
};

/// An immutable root-slot read. The initializer supplies representation and
/// lambda-set evidence; it is never evaluated by the read itself.
pub const ComptimeValue = struct {
    root: Common.ComptimeValueRootId,
    initializer: ExprId,
};

/// A restored compile-time value that may lower to static data once the final
/// LIR const plan and target layout are known.
pub const StaticDataCandidate = struct {
    storage: Common.StaticDataStorage,
    static_data: Common.StaticDataId,
    value: StaticDataCandidateValue,
};

/// What a static data candidate's value is built from.
pub const StaticDataCandidateValue = union(enum) {
    /// Compiler-only data initializer. Runtime code reads its frozen value.
    runtime: ExprId,
    /// A non-empty list stored in a checked module's `ConstStore` whose items
    /// reach no function value, crash, or checked error, or a box or product
    /// stored as an image. Static data freezes it straight from its stored
    /// node or image, which the candidate's static data request names, so no
    /// expression builds it or any of its parts.
    stored,

    /// The compiler-only initializer expression, when one is needed.
    pub fn subexpression(self: StaticDataCandidateValue) ?ExprId {
        return switch (self) {
            .runtime => |expr| expr,
            .stored => null,
        };
    }

    /// Where the candidate's one subexpression is held, for a pass that
    /// rewrites it in place; null when it has none.
    pub fn subexpressionPtr(self: *StaticDataCandidateValue) ?*ExprId {
        return switch (self.*) {
            .runtime => |*expr| expr,
            .stored => null,
        };
    }
};

/// Explicit result relation between independently specialized Monotype graphs.
/// The child retains its producer-authored type; this expression's `ty` is the
/// consumer type. Lambda Solved preserves the unification the removed call
/// supplied, and LIR lowering performs the resulting typed assignment.
pub const TypedBoundary = struct {
    value: ExprId,
};

/// A checked row coercion (design.md "Row Coercion Primitive"): the child is a
/// value at its own closed tag row, and this expression's `ty` is the wider row
/// it is used at. A `Return` without control flow: Lambda Solved unifies the
/// child's type with this expression's, so the two rows become one row
/// (design.md "Row Joins"), and LIR lowering lowers the child straight into
/// the destination.
pub const RowWiden = struct {
    value: ExprId,
};

/// A checked early return plus the explicit target lambda return type.
pub const Return = struct {
    value: ExprId,
    target: Type.TypeId,
};

/// Monotype expression forms.
pub const ExprData = union(enum(u8)) {
    local: LocalId,
    unit,
    /// No value is produced because an earlier statement in the containing
    /// block terminates control flow. LIR lowering erases this marker after
    /// verifying the block's preceding statement chain.
    @"unreachable",
    int_lit: can.CIR.IntValue,
    frac_f32_lit: f32,
    frac_f64_lit: f64,
    dec_lit: builtins.dec.RocDec align(8),
    str_lit: StringLiteralId,
    bytes_lit: PackedListLiteral,
    static_data_candidate: StaticDataCandidate,
    comptime_value: ComptimeValue,
    typed_boundary: TypedBoundary,
    row_widen: RowWiden,
    list: Span(ExprId),
    tuple: Span(ExprId),
    record: Span(FieldExpr),
    record_update: RecordUpdate,
    tag: TagExpr,
    nominal: ExprId,
    let_: struct {
        bind: PatId,
        value: ExprId,
        rest: ExprId,
        comptime_site: ?ComptimeSiteId = null,
    },
    lambda: LambdaExpr,
    def_ref: DefId,
    fn_def: MonotypeFunctionValue,
    fn_ref: LiftedFunctionValue,
    call_value: CallValue,
    call_proc: CallProc,
    low_level: LowLevelCall,
    field_access: struct {
        receiver: ExprId,
        segments: Span(FieldAccessSegment),
    },
    tuple_access: struct {
        tuple: ExprId,
        elem_index: u32,
    },
    structural_eq: struct {
        lhs: ExprId,
        rhs: ExprId,
        negated: bool,
    },
    /// Structural hashing of a scalar leaf: feed `value` into `hasher`,
    /// producing a new Hasher. Aggregate types are decomposed before reaching
    /// this node, so it only ever wraps a primitive/str/zst value.
    structural_hash: struct {
        value: ExprId,
        hasher: ExprId,
    },
    match_: MatchExpr,
    if_: IfExpr,
    /// Compiler-generated uninitialized value marker. LIR lowering may leave
    /// the target local unbound instead of assigning a sentinel. This must only
    /// be generated in contexts that are dominated by an initialized-payload
    /// check before the value is read.
    uninitialized,
    uninitialized_payload: struct {
        condition: LocalId,
        mask: u64 = 1,
    },
    if_initialized_payload: InitializedPayloadSwitch,
    try_sequence: TrySequence,
    try_record_sequence: TryRecordSequence,
    block: BlockExpr,
    loop_: LoopExpr,
    break_: ?ExprId,
    continue_: ContinueExpr,
    join_point: JoinPointExpr,
    jump: JumpExpr,
    return_: Return,
    crash: StringLiteralId,
    /// Code that checking rejected and already reported. It crashes with its
    /// message; compile-time evaluation that reaches it discards the result
    /// instead of reporting the problem a second time.
    checked_error: StringLiteralId,
    comptime_exhaustiveness_failed: ComptimeSiteId,
    dbg: ExprId,
    expect_err: ExpectErrExpr,
    expect: ExprId,
    literal_rejected: LiteralRejected,

    /// Whether evaluating an expression of this form transfers control
    /// instead of producing a value.
    pub fn transfersControl(data: ExprData) bool {
        return switch (data) {
            .@"unreachable",
            .return_,
            .break_,
            .continue_,
            .jump,
            .crash,
            .checked_error,
            .expect_err,
            .literal_rejected,
            .comptime_exhaustiveness_failed,
            => true,
            .local,
            .unit,
            .int_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .dec_lit,
            .str_lit,
            .bytes_lit,
            .static_data_candidate,
            .comptime_value,
            .typed_boundary,
            .row_widen,
            .list,
            .tuple,
            .record,
            .record_update,
            .tag,
            .nominal,
            .let_,
            .lambda,
            .def_ref,
            .fn_def,
            .fn_ref,
            .call_value,
            .call_proc,
            .low_level,
            .field_access,
            .tuple_access,
            .structural_eq,
            .structural_hash,
            .match_,
            .if_,
            .uninitialized,
            .uninitialized_payload,
            .if_initialized_payload,
            .try_sequence,
            .try_record_sequence,
            .block,
            .loop_,
            .join_point,
            .dbg,
            .expect,
            => false,
        };
    }

    /// Whether an expression of this form has no expression inside it. Any
    /// number of consumers may name one such expression; an expression with
    /// expressions inside it has one parent (design.md "Operand
    /// Sequencing").
    pub fn isLeaf(data: ExprData) bool {
        return switch (data) {
            .local,
            .unit,
            .@"unreachable",
            .int_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .dec_lit,
            .str_lit,
            .bytes_lit,
            .def_ref,
            .uninitialized,
            .uninitialized_payload,
            .crash,
            .checked_error,
            .comptime_exhaustiveness_failed,
            => true,
            .static_data_candidate,
            .comptime_value,
            .typed_boundary,
            .row_widen,
            .list,
            .tuple,
            .record,
            .record_update,
            .tag,
            .nominal,
            .let_,
            .lambda,
            .fn_def,
            .fn_ref,
            .call_value,
            .call_proc,
            .low_level,
            .field_access,
            .tuple_access,
            .structural_eq,
            .structural_hash,
            .match_,
            .if_,
            .if_initialized_payload,
            .try_sequence,
            .try_record_sequence,
            .block,
            .loop_,
            .break_,
            .continue_,
            .join_point,
            .jump,
            .return_,
            .dbg,
            .expect_err,
            .expect,
            .literal_rejected,
            => false,
        };
    }
};

/// A literal conversion rejected its literal: the conversion returned `Err`
/// with `msg`. Compile-time evaluation reports the literal's own diagnostic;
/// at runtime it crashes with `msg`. Never returns.
pub const LiteralRejected = struct {
    /// String-typed expression producing the conversion's error message.
    msg: ExprId,
    site: Common.LiteralRejectionSite,
};

/// The Err arm of a `?` operator used directly inside a top-level `expect`.
/// Fails the enclosing expect at runtime with the pre-composed message and
/// the source region of the `?` itself. Never returns.
pub const ExpectErrExpr = struct {
    /// String-typed expression producing the failure message (includes the
    /// rendered Err value).
    msg: ExprId,
    /// Source region of the `?` expression, for failure reporting.
    region: base.Region,
};

/// Typed Monotype pattern.
pub const Pat = struct {
    ty: Type.TypeId,
    data: PatData,
};

/// Monotype pattern forms.
pub const PatData = union(enum(u8)) {
    bind: LocalId,
    wildcard,
    as: struct {
        pattern: PatId,
        local: LocalId,
    },
    record: Span(RecordDestruct),
    tuple: Span(PatId),
    list: ListPattern,
    tag: struct {
        name: names.TagNameId,
        payloads: Span(PatId),
    },
    nominal: PatId,
    int_lit: can.CIR.IntValue,
    dec_lit: builtins.dec.RocDec align(8),
    frac_f32_lit: f32,
    frac_f64_lit: f64,
    str_lit: StringLiteralId,
    str_pattern: StrPattern,
};

/// End behavior for a Monotype string interpolation pattern.
pub const StrPatternEnd = enum(u8) {
    exact,
    tail,
};

/// Monotype string interpolation pattern split into prefix and capture steps.
pub const StrPattern = struct {
    prefix: StringLiteralId,
    steps: Span(StrPatternStep),
    end: StrPatternEnd,
};

/// Delimited capture step inside a Monotype string interpolation pattern.
pub const StrPatternStep = struct {
    capture: collections.OptionalId(PatId),
    delimiter: StringLiteralId,
};

/// Record destructuring field pattern.
pub const RecordDestruct = struct {
    name: names.RecordFieldNameId,
    pattern: PatId,
};

/// List destructuring pattern: fixed element patterns plus an optional rest
/// that captures the remaining slice. The element patterns before the rest
/// match from the front; those at or after the rest's index match from the
/// back.
pub const ListPattern = struct {
    patterns: Span(PatId),
    rest: OptionalListRest(ListRestPattern),
};

/// The `..`/`.. as name` portion of a list pattern. `index` is how many fixed
/// element patterns precede it; `pattern` binds the captured slice when present.
pub const ListRestPattern = struct {
    index: u32,
    pattern: collections.OptionalId(PatId),
};

/// A list pattern's rest, or its absence, in eight bytes: the rest's index
/// is stored plus one, so all zeros means the list pattern has no rest.
pub fn OptionalListRest(comptime Rest: type) type {
    return collections.OptionalStruct(Rest, "index");
}

comptime {
    std.debug.assert(@sizeOf(ListPattern) == 16);
    std.debug.assert(@sizeOf(Pat) == 32);
    std.debug.assert(@sizeOf(Stmt) == 20);
    std.debug.assert(@sizeOf(Branch) == 20);
    std.debug.assert(@sizeOf(StrPatternStep) == 8);
}

/// Match branch.
pub const Branch = struct {
    pat: PatId,
    /// Irrefutable compiler-generated bindings evaluated after `pat` succeeds
    /// and before the user guard. Their locals remain in scope for the body.
    bindings: Span(StmtId) = Span(StmtId).empty(),
    guard: collections.OptionalId(ExprId) = .none,
    body: ExprId,
};

/// Conditional branch in an if expression.
pub const IfBranch = struct {
    cond: ExprId,
    body: ExprId,
};

/// Identifier for a statement in Monotype IR.
pub const StmtId = enum(u32) { _ };

/// Monotype statement forms.
pub const Stmt = union(enum(u8)) {
    uninitialized: PatId,
    let_: struct {
        pat: PatId,
        value: ExprId,
        recursive: bool = false,
        comptime_site: collections.OptionalId(ComptimeSiteId) = .none,
    },
    expr: ExprId,
    expect: ExprId,
    dbg: ExprId,
    return_: Return,
    crash: StringLiteralId,
    /// Code that checking rejected and already reported. It crashes with its
    /// message; compile-time evaluation that reaches it discards the result
    /// instead of reporting the problem a second time.
    checked_error: StringLiteralId,
};

/// Top-level or generated Monotype definition.
pub const Def = struct {
    symbol: Common.Symbol,
    /// The function specialization this definition lowers, whose
    /// `Fn.source` is the definition's function template.
    fn_id: collections.OptionalId(FnId) = .none,
    /// Content identity of a definition that has no function specialization:
    /// a static-data request thunk or a procedure-binding root, identified by
    /// the checked request that produced it. Null when `fn_id` is present.
    root_identity: ?names.TypeDigest = null,
    /// Where the function is defined: the lambda it was written as, or for a
    /// function that is not a source lambda, the expression it evaluates.
    /// Debug info names this as the procedure's declaration.
    decl_loc: base.SourceLoc,
    args: Span(TypedLocal),
    body: FnBody,
    ret: Type.TypeId,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(Def) == 80);
}

/// Body availability for a top-level or generated Monotype definition.
pub const FnBody = union(enum(u8)) {
    roc: ExprId,
    /// A hosted function has no body to relate its signature's positions, so
    /// it carries the occurrences of its declaration's type variables instead
    /// (`SignatureVarStep`).
    hosted: Span(SignatureVarStep),
};

/// One entry of a hosted function's signature variable occurrences: for every
/// type variable its checked declaration names more than once, the path from
/// the function type to each position the variable occupies. One variable's
/// positions hold one value's representation however its instantiation
/// changes (a row join, an erased callable), because the host may hand back
/// any of them as any other. Distinct variables stay unrelated even when they
/// instantiate to equal types.
///
/// An `occurrence` begins one position's path; the `child` entries after it,
/// up to the next `occurrence`, descend from the function type to the
/// position. A child index counts, by content: a function's arguments, then
/// its result; a list's or box's element (0); a record's fields; a tuple's
/// items; a tag union's payloads, tag after tag in order; a named type's
/// arguments.
pub const SignatureVarStep = union(enum(u8)) {
    /// Begins a path; the payload numbers the declaration variable, densely
    /// from 0 within one signature.
    occurrence: u32,
    child: u32,
};

/// Nested function definition discovered before lifting.
pub const NestedDef = struct {
    symbol: Common.Symbol,
    /// The function specialization this definition lowers, whose
    /// `Fn.source` is the definition's function template.
    fn_id: FnId,
    /// Where the function is defined: the lambda it was written as, or for a
    /// function that is not a source lambda, the expression it evaluates.
    /// Debug info names this as the procedure's declaration.
    decl_loc: base.SourceLoc,
    args: Span(TypedLocal),
    body: ExprId,
    ret: Type.TypeId,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(NestedDef) == 36);
}

/// Source procedure names for runtime diagnostics, keyed by generated symbol.
/// Procedure debug-name entry.
pub const ProcDebugName = struct {
    symbol: Common.Symbol,
    name: names.ExportNameId,
};

/// Builder-owned procedure debug-name table.
pub const ProcDebugNameMap = struct {
    allocator: std.mem.Allocator,
    /// The names in the order they were first given.
    items: std.ArrayList(ProcDebugName),
    /// Each named symbol's position in `items`, so a lookup is one direct
    /// index rather than a scan of every name.
    positions: collections.DenseMap(Common.Symbol, u32),

    pub fn init(allocator: std.mem.Allocator) ProcDebugNameMap {
        return .{
            .allocator = allocator,
            .items = .empty,
            .positions = collections.DenseMap(Common.Symbol, u32).init(allocator),
        };
    }

    pub fn deinit(self: *ProcDebugNameMap) void {
        self.items.deinit(self.allocator);
        self.positions.deinit();
    }

    pub fn get(self: *const ProcDebugNameMap, symbol: Common.Symbol) ?names.ExportNameId {
        const position = self.positions.get(symbol) orelse return null;
        return self.items.items[position].name;
    }

    pub fn view(self: *const ProcDebugNameMap) []const ProcDebugName {
        return self.items.items;
    }

    pub fn put(self: *ProcDebugNameMap, symbol: Common.Symbol, name: names.ExportNameId) std.mem.Allocator.Error!void {
        const entry = try self.positions.getOrPut(symbol);
        if (entry.found_existing) {
            self.items.items[entry.value_ptr.*].name = name;
            return;
        }
        errdefer _ = self.positions.remove(symbol);
        entry.value_ptr.* = @intCast(self.items.items.len);
        try self.items.append(self.allocator, .{
            .symbol = symbol,
            .name = name,
        });
    }

    /// Give every name in `entries`, in order.
    pub fn putAll(self: *ProcDebugNameMap, entries: []const ProcDebugName) std.mem.Allocator.Error!void {
        for (entries) |entry| try self.put(entry.symbol, entry.name);
    }
};

/// Root request bound to a Monotype definition.
pub const Root = struct {
    def: DefId,
    request: checked.RootRequest,
    /// Checked module that owns this request's compile-time root id and
    /// checked types. A lowering unions several modules' root requests, so
    /// concatenation position is not an owner.
    owner: Common.LoweringModuleId,
};

/// One literal root, at its `Common.LiteralRootId` position: a zero-argument
/// definition that converts one custom literal at the concrete type one
/// specialization gives it, and is evaluated at compile time.
pub const LiteralRoot = struct {
    def: DefId,
    /// Checked module that owns the literal.
    module: checked.ModuleId,
    site: Common.LiteralRejectionSite,
};

/// Runtime layout requested for a checked data value.
pub const LayoutRequest = struct {
    checked_type: checked.CheckedTypeId,
    ty: Type.TypeId,
    def: collections.OptionalId(DefId) = .none,
    const_locator: ?checked.ConstLocator = null,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(LayoutRequest) == 68);
}

/// Runtime schema requested for a named runtime value shape.
pub const RuntimeSchemaRequest = struct {
    def: Type.TypeDef,
    ty: Type.TypeId,
};

/// Request to make a Monotype value available as static data.
pub const StaticDataValue = union(enum) {
    /// A checked constant's stored value, or one stored node of it.
    stored: Common.StaticDataRequest,
    /// The stored image of a compile-time root that no constant names, such
    /// as a `literal_argument` root's (design.md "Stored Images").
    stored_root: StoredRootStaticData,
    /// A part holding no function of a stored value holding one, stored as
    /// an image of its own.
    stored_image: StoredImageStaticData,
    /// A value-form expression its body keeps
    /// (`CompileTimeRootTable.inline_literals`), built by the candidate's
    /// initializer expression.
    inline_literal: InlineLiteralStaticData,
};

/// The stored image `node` of `module`, at `checked_type` of that module.
pub const StoredRootStaticData = struct {
    module: checked.ModuleId,
    node: checked.ConstNodeId,
    checked_type: checked.CheckedTypeId,
};

/// The image node `node` of `module`'s constant store.
pub const StoredImageStaticData = struct {
    module: checked.ModuleId,
    node: checked.ConstNodeId,
};

/// The value-form expression `expr` of `module` that its body keeps, or a
/// non-empty list that is a part of one.
pub const InlineLiteralStaticData = struct {
    module: checked.ModuleId,
    expr: can.CIR.Expr.Idx,
};

/// Errors reported by Monotype program-view call-target verification.
pub const CallTargetVerifyError = enum {
    local_fn_out_of_bounds,
    local_fn_type_out_of_bounds,
    local_fn_type_not_function,
    local_fn_definition_arity_mismatch,
    local_call_arity_mismatch,
    lifted_fn_before_lifting,
};

/// Errors reported by completed Monotype program-view type-id verification.
pub const CompletedTypeIdVerifyError = enum {
    type_store_not_frozen,
    spec_type_out_of_bounds,
    fn_type_out_of_bounds,
    def_type_out_of_bounds,
    nested_def_type_out_of_bounds,
    expr_type_out_of_bounds,
    pat_type_out_of_bounds,
    local_type_out_of_bounds,
    typed_local_type_out_of_bounds,
    layout_request_type_out_of_bounds,
    runtime_schema_request_type_out_of_bounds,
};

/// Read-only Monotype program view.
///
/// This view borrows the builder-owned arrays in `Program`.
pub const ProgramView = struct {
    names: *const names.NameStore,
    types: Type.Store.View,
    specs: []const SpecRecord,
    fns: []const Fn,
    const_fn_evidence: []const check.ConstStore.ConstFnEvidence,
    const_fn_evidence_targets: []const check.ConstStore.ConstFnTargetEvidence,
    const_fn_evidence_structurals: []const check.ConstStore.ConstFnStructuralEvidence,
    const_fn_evidence_frames: []const check.ConstStore.ConstFnEvidenceFrame,
    defs: []const Def,
    nested_defs: []const NestedDef,
    exprs: []const Expr,
    pats: []const Pat,
    stmts: []const Stmt,
    locals: []const Local,
    expr_ids: []const ExprId,
    pat_ids: []const PatId,
    typed_locals: []const TypedLocal,
    stmt_ids: []const StmtId,
    field_exprs: []const FieldExpr,
    field_access_segments: []const FieldAccessSegment,
    fn_def_captures: []const FnDefCapture,
    capture_operands: []const CaptureOperand,
    record_destructs: []const RecordDestruct,
    str_pattern_steps: []const StrPatternStep,
    branches: []const Branch,
    if_branches: []const IfBranch,
    string_literals: []const StringLiteral,
    proc_debug_names: *const ProcDebugNameMap,
    roots: []const Root,
    literal_roots: []const LiteralRoot,
    layout_requests: []const LayoutRequest,
    /// Evaluated roots this program reads a completed value of, recorded once
    /// each. Whoever materializes those values consumes this instead of
    /// rediscovering the reads.
    comptime_value_reads: []const Common.ComptimeValueRoot,
    runtime_schema_requests: []const RuntimeSchemaRequest,
    static_data_values: []const StaticDataValue,
    comptime_value_roots: []const Common.ComptimeValueRoot,
    comptime_sites: []const ComptimeSite,
    /// See `ProgramBuilder.lowering_modules`.
    lowering_modules: []const checked.ModuleId,
    source_files: []const base.SourceFileEntry,
    expr_locs: []const base.SourceLoc,
    expr_regions: []const base.Region,
    stmt_locs: []const base.SourceLoc,
    stmt_regions: []const base.Region,
    local_names: []const LocalNameId,
    local_name_table: *const LocalNameTable,
    next_symbol: u32,

    pub fn getComptimeValueRoot(self: *const ProgramView, id: Common.ComptimeValueRootId) Common.ComptimeValueRoot {
        return self.comptime_value_roots[@backingInt(id)];
    }

    pub fn fnSource(self: *const ProgramView, id: FnId) FnTemplate {
        const raw = @backingInt(id);
        if (raw >= self.fns.len) Common.invariant("Monotype function id referenced a missing specialization");
        return self.fns[raw].source;
    }

    pub fn constFnEvidence(self: *const ProgramView, spans: ConstEvidenceSpans) check.ConstStore.ConstFnEvidenceVector {
        return .{
            .nodes = self.const_fn_evidence[spans.nodes.start..][0..spans.nodes.len],
            .targets = self.const_fn_evidence_targets[spans.targets.start..][0..spans.targets.len],
            .structurals = self.const_fn_evidence_structurals[spans.structurals.start..][0..spans.structurals.len],
        };
    }

    pub fn constFnEvidenceFrames(self: *const ProgramView, span: Span(check.ConstStore.ConstFnEvidenceFrame)) []const check.ConstStore.ConstFnEvidenceFrame {
        return self.const_fn_evidence_frames[span.start..][0..span.len];
    }

    pub fn procDebugName(self: *const ProgramView, symbol: Common.Symbol) ?names.ExportNameId {
        return self.proc_debug_names.get(symbol);
    }

    /// Verify that a completed program view refers only to durable type-store
    /// ids. Active snapshots are rejected by graph-scoped sealing while the
    /// graph maps still exist; completed views must additionally be frozen and
    /// contain only in-bounds final type ids.
    pub fn verifyCompletedTypeIds(self: *const ProgramView) ?CompletedTypeIdVerifyError {
        if (!self.types.frozen) return .type_store_not_frozen;

        for (self.specs) |spec| {
            if (!self.typeRefInBounds(spec.identity.request_fn_ty)) return .spec_type_out_of_bounds;
            if (spec.identity.codec_contract) |contract| {
                if (!self.typeRefInBounds(contract.constructor_ty) or !self.typeRefInBounds(contract.shape_ty)) return .spec_type_out_of_bounds;
            }
            if (!self.typeRefInBounds(spec.solved_fn_ty)) return .spec_type_out_of_bounds;
        }
        for (self.fns) |fn_| {
            if (!self.typeRefInBounds(fn_.source.mono_fn_ty)) return .fn_type_out_of_bounds;
        }
        for (self.defs) |def| {
            if (!self.typeRefInBounds(def.ret)) return .def_type_out_of_bounds;
        }
        for (self.nested_defs) |def| {
            if (!self.typeRefInBounds(def.ret)) return .nested_def_type_out_of_bounds;
        }
        for (self.exprs) |expr| {
            if (!self.typeRefInBounds(expr.ty)) return .expr_type_out_of_bounds;
        }
        for (self.pats) |pat| {
            if (!self.typeRefInBounds(pat.ty)) return .pat_type_out_of_bounds;
        }
        for (self.locals) |local| {
            if (!self.typeRefInBounds(local.ty)) return .local_type_out_of_bounds;
        }
        for (self.typed_locals) |typed_local| {
            if (!self.typeRefInBounds(typed_local.ty)) return .typed_local_type_out_of_bounds;
        }
        for (self.layout_requests) |request| {
            if (!self.typeRefInBounds(request.ty)) return .layout_request_type_out_of_bounds;
        }
        for (self.runtime_schema_requests) |request| {
            if (!self.typeRefInBounds(request.ty)) return .runtime_schema_request_type_out_of_bounds;
        }

        return null;
    }

    pub fn verifyCallTargets(self: *const ProgramView) ?CallTargetVerifyError {
        for (self.defs) |def| {
            if (def.fn_id.get()) |fn_id| {
                if (self.verifyFnDefinition(fn_id, def.args)) |err| return err;
            }
        }
        for (self.nested_defs) |def| {
            if (self.verifyFnDefinition(def.fn_id, def.args)) |err| return err;
        }

        for (self.exprs) |expr| {
            if (std.meta.activeTag(expr.data) != .call_proc) continue;
            const call = expr.data.call_proc;
            switch (call.callee) {
                .func => |slot| switch (slot) {
                    .local => |fn_id| {
                        const raw_fn = @backingInt(fn_id);
                        if (raw_fn >= self.fns.len) return .local_fn_out_of_bounds;
                        const raw_ty = @backingInt(self.fns[raw_fn].source.mono_fn_ty);
                        if (raw_ty >= self.types.types.len) return .local_fn_type_out_of_bounds;
                        const fn_ty = self.types.get(self.fns[raw_fn].source.mono_fn_ty);
                        if (std.meta.activeTag(fn_ty) != .func) return .local_fn_type_not_function;
                        if (fn_ty.func.args.len != call.args.len) return .local_call_arity_mismatch;
                    },
                },
                .lifted => return .lifted_fn_before_lifting,
            }
        }
        return null;
    }

    fn typeRefInBounds(self: *const ProgramView, ty: Type.TypeId) bool {
        return @backingInt(ty) < self.types.types.len;
    }

    fn verifyFnDefinition(self: *const ProgramView, fn_id: FnId, args: Span(TypedLocal)) ?CallTargetVerifyError {
        const raw_fn = @backingInt(fn_id);
        if (raw_fn >= self.fns.len) return .local_fn_out_of_bounds;
        const raw_ty = @backingInt(self.fns[raw_fn].source.mono_fn_ty);
        if (raw_ty >= self.types.types.len) return .local_fn_type_out_of_bounds;
        const fn_ty = self.types.get(self.fns[raw_fn].source.mono_fn_ty);
        if (std.meta.activeTag(fn_ty) != .func) return .local_fn_type_not_function;
        if (fn_ty.func.args.len != args.len) return .local_fn_definition_arity_mismatch;
        return null;
    }
};

/// One relation between a value's Monotype and its destination's that may
/// relate two different Monotypes, so a row join may change a row through it
/// (design.md "Row Joins"): a row widening, a typed boundary, a `return` and
/// its function's result, and a nominal expression's or pattern's backing and
/// its named type's backing. Every program records one for each of these it
/// holds when it creates or rewrites it, and Lambda Solved finds the
/// row-joined Monotypes from them (`RowJoins.joinedTypes`).
pub const RowJoinEdge = struct {
    value: Type.TypeId,
    destination: Type.TypeId,
};

/// The join edge `expr` makes, reading its children's types from `program`
/// (a Monotype or lifted program).
pub fn exprRowJoinEdge(program: anytype, expr: Expr) ?RowJoinEdge {
    return switch (expr.data) {
        .row_widen => |widen| .{ .value = program.getExpr(widen.value).ty, .destination = expr.ty },
        .typed_boundary => |boundary| .{ .value = program.getExpr(boundary.value).ty, .destination = expr.ty },
        .return_ => |ret| .{ .value = program.getExpr(ret.value).ty, .destination = ret.target },
        // A nominal value is solved against its named type's backing; a
        // named type without one, and a compiler-generated `Fields` or
        // `Field` backing, leave it unrelated.
        .nominal => |backing| if (nominalExprJoinDestination(&program.types, expr.ty)) |destination|
            .{ .value = program.getExpr(backing).ty, .destination = destination }
        else
            null,
        .local,
        .unit,
        .@"unreachable",
        .int_lit,
        .frac_f32_lit,
        .frac_f64_lit,
        .dec_lit,
        .str_lit,
        .bytes_lit,
        .static_data_candidate,
        .comptime_value,
        .list,
        .tuple,
        .record,
        .record_update,
        .tag,
        .let_,
        .lambda,
        .def_ref,
        .fn_def,
        .fn_ref,
        .call_value,
        .call_proc,
        .low_level,
        .field_access,
        .tuple_access,
        .structural_eq,
        .structural_hash,
        .match_,
        .if_,
        .uninitialized,
        .uninitialized_payload,
        .if_initialized_payload,
        .try_sequence,
        .try_record_sequence,
        .block,
        .loop_,
        .break_,
        .continue_,
        .join_point,
        .jump,
        .crash,
        .checked_error,
        .comptime_exhaustiveness_failed,
        .dbg,
        .expect_err,
        .literal_rejected,
        .expect,
        => null,
    };
}

/// The join edge `pat` makes: a nominal pattern's backing is bound against
/// its named type's backing, or against the named type itself when it has
/// none; a compiler-generated backing is bound at its own type.
pub fn patRowJoinEdge(program: anytype, pat: Pat) ?RowJoinEdge {
    return switch (pat.data) {
        .nominal => |backing| if (nominalPatJoinDestination(&program.types, pat.ty)) |destination|
            .{ .value = program.getPat(backing).ty, .destination = destination }
        else
            null,
        .bind,
        .wildcard,
        .as,
        .record,
        .tuple,
        .list,
        .tag,
        .int_lit,
        .dec_lit,
        .frac_f32_lit,
        .frac_f64_lit,
        .str_lit,
        .str_pattern,
        => null,
    };
}

/// The join edge `stmt` makes.
pub fn stmtRowJoinEdge(program: anytype, stmt: Stmt) ?RowJoinEdge {
    return switch (stmt) {
        .return_ => |ret| .{ .value = program.getExpr(ret.value).ty, .destination = ret.target },
        .uninitialized,
        .let_,
        .expr,
        .expect,
        .dbg,
        .crash,
        .checked_error,
        => null,
    };
}

/// What a nominal expression of type `ty` joins its backing's type against:
/// its named type's backing, or nothing when the named type has none or its
/// backing is compiler-generated.
pub fn nominalExprJoinDestination(types: *const Type.Store, ty: Type.TypeId) ?Type.TypeId {
    if (generatedBacking(types, ty)) return null;
    return namedBacking(types, ty);
}

/// What a nominal pattern of type `ty` binds its backing pattern's type
/// against: its named type's backing, or the named type itself when it has
/// none, and nothing when its backing is compiler-generated.
pub fn nominalPatJoinDestination(types: *const Type.Store, ty: Type.TypeId) ?Type.TypeId {
    if (generatedBacking(types, ty)) return null;
    return namedBacking(types, ty) orelse ty;
}

fn namedBacking(types: *const Type.Store, ty: Type.TypeId) ?Type.TypeId {
    const content = types.get(ty);
    if (content != .named) return null;
    return if (content.named.backing.get()) |backing| backing.ty else null;
}

/// Whether `ty` is a `Fields` or `Field` nominal, whose backing the compiler
/// generates.
fn generatedBacking(types: *const Type.Store, ty: Type.TypeId) bool {
    const content = types.get(ty);
    if (content != .named) return false;
    const owner = content.named.builtin_owner.get() orelse return false;
    return owner == .fields or owner == .field;
}

/// Mutable builder-side Monotype program storage plus side arrays.
pub const ProgramBuilder = struct {
    /// See `MonotypeLifted.Ast.Program.retains_declared_captures`.
    retains_declared_captures: bool = false,
    allocator: std.mem.Allocator,
    names: names.NameStore,
    next_symbol: u32,
    types: Type.Store,
    specs: ProgramList(SpecRecord, "specs"),
    fns: ProgramList(Fn, "fns"),
    const_fn_evidence: ProgramList(check.ConstStore.ConstFnEvidence, "const_fn_evidence"),
    const_fn_evidence_targets: ProgramList(check.ConstStore.ConstFnTargetEvidence, "const_fn_evidence_targets"),
    const_fn_evidence_structurals: ProgramList(check.ConstStore.ConstFnStructuralEvidence, "const_fn_evidence_structurals"),
    const_fn_evidence_frames: ProgramList(check.ConstStore.ConstFnEvidenceFrame, "const_fn_evidence_frames"),
    defs: ProgramList(Def, "defs"),
    nested_defs: ProgramList(NestedDef, "nested_defs"),
    exprs: ProgramList(Expr, "exprs"),
    pats: ProgramList(Pat, "pats"),
    stmts: ProgramList(Stmt, "stmts"),
    locals: ProgramList(Local, "locals"),
    expr_ids: ProgramList(ExprId, "expr_ids"),
    pat_ids: ProgramList(PatId, "pat_ids"),
    typed_locals: ProgramList(TypedLocal, "typed_locals"),
    stmt_ids: ProgramList(StmtId, "stmt_ids"),
    field_exprs: ProgramList(FieldExpr, "field_exprs"),
    field_access_segments: ProgramList(FieldAccessSegment, "field_access_segments"),
    fn_def_captures: ProgramList(FnDefCapture, "fn_def_captures"),
    /// Backing pool for `Span(CaptureOperand)` direct-call operands. Pre-lift
    /// Monotype stores producer-authored local-proc operands here; closure
    /// lifting appends finalized operands for every lifted call/reference.
    capture_operands: ProgramList(CaptureOperand, "capture_operands"),
    record_destructs: ProgramList(RecordDestruct, "record_destructs"),
    str_pattern_steps: ProgramList(StrPatternStep, "str_pattern_steps"),
    branches: ProgramList(Branch, "branches"),
    if_branches: ProgramList(IfBranch, "if_branches"),
    string_literals: ProgramList(StringLiteral, "string_literals"),
    /// Backing pool for `FnBody.hosted` spans.
    signature_var_steps: ProgramList(SignatureVarStep, "signature_var_steps") = .empty,
    image_strings: std.AutoHashMapUnmanaged(ImageStringKey, *SharedLiteralBacking) = .empty,
    file_backings: std.AutoHashMapUnmanaged([32]u8, *SharedLiteralBacking) = .empty,
    proc_debug_names: ProcDebugNameMap,
    roots: ProgramList(Root, "roots"),
    literal_roots: ProgramList(LiteralRoot, "literal_roots"),
    /// Each literal root by its definition's content identity: one literal
    /// converted at one type.
    literal_root_by_identity: std.AutoHashMapUnmanaged(names.TypeDigest, Common.LiteralRootId) = .empty,
    layout_requests: ProgramList(LayoutRequest, "layout_requests"),
    /// See `ProgramView.comptime_value_reads`.
    comptime_value_reads: ProgramList(Common.ComptimeValueRoot, "comptime_value_reads"),
    runtime_schema_requests: ProgramList(RuntimeSchemaRequest, "runtime_schema_requests"),
    static_data_values: ProgramList(StaticDataValue, "static_data_values"),
    /// Every join edge among this program's rows (`RowJoinEdge`).
    row_join_edges: std.ArrayList(RowJoinEdge) = .empty,
    /// Debug builds: whether a body's reserved rows still wait for their
    /// copy, during which nothing else may add, change or read rows.
    rows_copying: if (@import("builtin").mode == .debug) bool else void = if (@import("builtin").mode == .debug) false else {},
    /// Immutable descriptors live outside hot expression rows.
    comptime_value_roots: ProgramList(Common.ComptimeValueRoot, "comptime_value_roots") = .empty,
    comptime_sites: ProgramList(ComptimeSite, "comptime_sites"),
    /// Every checked module of this lowering's input, in one canonical order,
    /// addressed by `Common.LoweringModuleId`. Seeded once before any body is
    /// lowered and never appended to afterwards, so the rows that carry a
    /// module-local checked id name their owner explicitly.
    lowering_modules: ProgramList(checked.ModuleId, "lowering_modules") = .empty,
    /// See `Common.PlatformRequirementFilling`; null when no module of the
    /// input has platform requirements filled by an app.
    platform_requirement_filling: ?Common.PlatformRequirementFilling = null,
    /// Source file table for `SourceLoc.file` indices (module display and
    /// package-qualified names, owned by this program).
    source_files: ProgramList(base.SourceFileEntry, "source_files"),
    /// Source location per expression, parallel to `exprs`.
    expr_locs: ProgramList(base.SourceLoc, "expr_locs"),
    /// Checked source region per expression, parallel to `exprs`.
    expr_regions: ProgramList(base.Region, "expr_regions"),
    /// Source location per statement, parallel to `stmts`.
    stmt_locs: ProgramList(base.SourceLoc, "stmt_locs"),
    /// Checked source region per statement, parallel to `stmts`.
    stmt_regions: ProgramList(base.Region, "stmt_regions"),
    /// Source-level name per local, parallel to `locals` (`none` for
    /// compiler-generated temporaries).
    local_names: ProgramList(LocalNameId, "local_names"),
    /// Text of every `LocalNameId` in `local_names`.
    local_name_table: LocalNameTable,
    /// Ambient location recorded by `addExpr`/`addStmt`. Lowering sets this on
    /// entry to each source node, so synthetic glue nodes inherit the location
    /// of the source node they were derived from.
    current_loc: base.SourceLoc,
    /// Ambient checked source region recorded by `addExpr`/`addStmt`.
    current_region: base.Region,

    pub fn init(allocator: std.mem.Allocator) ProgramBuilder {
        return .{
            .allocator = allocator,
            .names = names.NameStore.init(allocator),
            .next_symbol = 0,
            .types = Type.Store.init(allocator),
            .specs = .empty,
            .fns = .empty,
            .const_fn_evidence = .empty,
            .const_fn_evidence_targets = .empty,
            .const_fn_evidence_structurals = .empty,
            .const_fn_evidence_frames = .empty,
            .defs = .empty,
            .nested_defs = .empty,
            .exprs = .empty,
            .pats = .empty,
            .stmts = .empty,
            .locals = .empty,
            .expr_ids = .empty,
            .pat_ids = .empty,
            .typed_locals = .empty,
            .stmt_ids = .empty,
            .field_exprs = .empty,
            .field_access_segments = .empty,
            .fn_def_captures = .empty,
            .capture_operands = .empty,
            .record_destructs = .empty,
            .str_pattern_steps = .empty,
            .branches = .empty,
            .if_branches = .empty,
            .string_literals = .empty,
            .proc_debug_names = ProcDebugNameMap.init(allocator),
            .roots = .empty,
            .literal_roots = .empty,
            .layout_requests = .empty,
            .comptime_value_reads = .empty,
            .runtime_schema_requests = .empty,
            .static_data_values = .empty,
            .comptime_sites = .empty,
            .lowering_modules = .empty,
            .source_files = .empty,
            .expr_locs = .empty,
            .expr_regions = .empty,
            .stmt_locs = .empty,
            .stmt_regions = .empty,
            .local_names = .empty,
            .local_name_table = .{},
            .current_loc = base.SourceLoc.none,
            .current_region = base.Region.zero(),
        };
    }

    /// Fork the immutable specialization output while preserving every id.
    /// The fork owns its arrays and diagnostic/literal bytes independently,
    /// and retains the shared constant payloads its literals view.
    pub fn cloneFrozen(self: *const ProgramBuilder, allocator: std.mem.Allocator) std.mem.Allocator.Error!ProgramBuilder {
        if (!self.types.isFrozen()) Common.invariant("Monotype cloning requires a frozen program");
        var result = ProgramBuilder.init(allocator);
        errdefer result.deinit();
        result.names = try self.names.clone(allocator);
        result.types = try self.types.cloneFrozen(allocator);
        try result.comptime_value_roots.appendSlice(allocator, self.comptime_value_roots.unsafeRawItemsForView());
        inline for (.{ "specs", "fns", "const_fn_evidence", "const_fn_evidence_targets", "const_fn_evidence_structurals", "const_fn_evidence_frames", "defs", "nested_defs", "exprs", "pats", "stmts", "locals", "expr_ids", "pat_ids", "typed_locals", "stmt_ids", "field_exprs", "field_access_segments", "fn_def_captures", "capture_operands", "record_destructs", "str_pattern_steps", "branches", "if_branches", "signature_var_steps", "roots", "literal_roots", "layout_requests", "comptime_value_reads", "runtime_schema_requests", "static_data_values", "lowering_modules", "expr_locs", "expr_regions", "stmt_locs", "stmt_regions" }) |field| {
            try @field(result, field).appendSlice(allocator, @field(self, field).unsafeRawItemsForView());
        }
        try result.proc_debug_names.putAll(self.proc_debug_names.view());
        for (self.string_literals.unsafeRawItemsForView()) |literal| {
            const copied = try literal.clone(allocator);
            result.string_literals.append(allocator, copied) catch |err| {
                copied.deinit(allocator);
                return err;
            };
        }
        for (self.source_files.unsafeRawItemsForView()) |file| {
            var copied = file;
            copied.name = try allocator.dupe(u8, file.name);
            copied.qualified_name = allocator.dupe(u8, file.qualified_name) catch |err| {
                allocator.free(copied.name);
                return err;
            };
            result.source_files.append(allocator, copied) catch |err| {
                allocator.free(copied.name);
                allocator.free(copied.qualified_name);
                return err;
            };
        }
        for (self.comptime_sites.unsafeRawItemsForView()) |site| {
            try result.comptime_sites.append(allocator, site);
        }
        try result.local_names.appendSlice(allocator, self.local_names.unsafeRawItemsForView());
        result.local_name_table = try self.local_name_table.clone(allocator);
        try result.row_join_edges.appendSlice(allocator, self.row_join_edges.items);
        result.next_symbol = self.next_symbol;
        result.current_loc = self.current_loc;
        result.current_region = self.current_region;
        return result;
    }

    pub fn deinit(self: *ProgramBuilder) void {
        self.row_join_edges.deinit(self.allocator);
        self.local_name_table.deinit(self.allocator);
        self.local_names.deinit(self.allocator);
        self.stmt_regions.deinit(self.allocator);
        self.stmt_locs.deinit(self.allocator);
        self.expr_regions.deinit(self.allocator);
        self.expr_locs.deinit(self.allocator);
        for (self.source_files.unsafeRawItemsForView()) |file| {
            self.allocator.free(file.name);
            self.allocator.free(file.qualified_name);
        }
        self.source_files.deinit(self.allocator);
        self.comptime_sites.deinit(self.allocator);
        self.lowering_modules.deinit(self.allocator);
        self.comptime_value_roots.deinit(self.allocator);
        self.static_data_values.deinit(self.allocator);
        self.runtime_schema_requests.deinit(self.allocator);
        self.comptime_value_reads.deinit(self.allocator);
        self.layout_requests.deinit(self.allocator);
        self.roots.deinit(self.allocator);
        self.literal_roots.deinit(self.allocator);
        self.literal_root_by_identity.deinit(self.allocator);
        self.proc_debug_names.deinit();
        for (self.string_literals.unsafeRawItemsForView()) |literal| literal.deinit(self.allocator);
        var backings = self.image_strings.valueIterator();
        while (backings.next()) |owner| owner.*.release();
        self.image_strings.deinit(self.allocator);
        var files = self.file_backings.valueIterator();
        while (files.next()) |owner| owner.*.release();
        self.file_backings.deinit(self.allocator);
        self.string_literals.deinit(self.allocator);
        self.signature_var_steps.deinit(self.allocator);
        self.if_branches.deinit(self.allocator);
        self.branches.deinit(self.allocator);
        self.str_pattern_steps.deinit(self.allocator);
        self.record_destructs.deinit(self.allocator);
        self.fn_def_captures.deinit(self.allocator);
        self.capture_operands.deinit(self.allocator);
        self.field_access_segments.deinit(self.allocator);
        self.field_exprs.deinit(self.allocator);
        self.stmt_ids.deinit(self.allocator);
        self.typed_locals.deinit(self.allocator);
        self.pat_ids.deinit(self.allocator);
        self.expr_ids.deinit(self.allocator);
        self.locals.deinit(self.allocator);
        self.stmts.deinit(self.allocator);
        self.pats.deinit(self.allocator);
        self.exprs.deinit(self.allocator);
        self.nested_defs.deinit(self.allocator);
        self.defs.deinit(self.allocator);
        self.fns.deinit(self.allocator);
        self.const_fn_evidence.deinit(self.allocator);
        self.const_fn_evidence_targets.deinit(self.allocator);
        self.const_fn_evidence_structurals.deinit(self.allocator);
        self.const_fn_evidence_frames.deinit(self.allocator);
        self.specs.deinit(self.allocator);
        self.types.deinit();
        self.names.deinit();
    }

    pub fn addFn(self: *ProgramBuilder, source: FnTemplate) std.mem.Allocator.Error!FnId {
        const id: FnId = @fromBackingInt(@intCast(@as(u32, @intCast(self.fns.len()))));
        try self.fns.append(self.allocator, .{ .source = source });
        return id;
    }

    pub fn addConstFnEvidence(self: *ProgramBuilder, values: check.ConstStore.ConstFnEvidenceVector) std.mem.Allocator.Error!ConstEvidenceSpans {
        const spans: ConstEvidenceSpans = .{
            .nodes = .{ .start = @intCast(self.const_fn_evidence.len()), .len = @intCast(values.nodes.len) },
            .targets = .{ .start = @intCast(self.const_fn_evidence_targets.len()), .len = @intCast(values.targets.len) },
            .structurals = .{ .start = @intCast(self.const_fn_evidence_structurals.len()), .len = @intCast(values.structurals.len) },
        };
        try self.const_fn_evidence.appendSlice(self.allocator, values.nodes);
        try self.const_fn_evidence_targets.appendSlice(self.allocator, values.targets);
        try self.const_fn_evidence_structurals.appendSlice(self.allocator, values.structurals);
        return spans;
    }

    pub fn addConstFnEvidenceFrames(self: *ProgramBuilder, values: []const check.ConstStore.ConstFnEvidenceFrame) std.mem.Allocator.Error!Span(check.ConstStore.ConstFnEvidenceFrame) {
        const start: u32 = @intCast(self.const_fn_evidence_frames.len());
        try self.const_fn_evidence_frames.appendSlice(self.allocator, values);
        return .{ .start = start, .len = @intCast(values.len) };
    }

    pub fn fnCount(self: *const ProgramBuilder) usize {
        return self.fns.len();
    }

    pub fn getFn(self: *const ProgramBuilder, id: FnId) Fn {
        return self.fns.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn setFn(self: *ProgramBuilder, id: FnId, fn_: Fn) void {
        self.fns.set(@backingInt(id), fn_);
    }

    pub fn setFnSource(self: *ProgramBuilder, id: FnId, source: FnTemplate) void {
        self.fns.getPtrImmediate(@backingInt(id)).source = source;
    }

    pub fn addSignatureVarSteps(self: *ProgramBuilder, steps: []const SignatureVarStep) std.mem.Allocator.Error!Span(SignatureVarStep) {
        return try Common.appendSpan(SignatureVarStep, &self.signature_var_steps, self.allocator, steps);
    }

    pub fn addDef(self: *ProgramBuilder, def: Def) std.mem.Allocator.Error!DefId {
        const id: DefId = @fromBackingInt(@intCast(@as(u32, @intCast(self.defs.len()))));
        try self.defs.append(self.allocator, def);
        return id;
    }

    pub fn defCount(self: *const ProgramBuilder) usize {
        return self.defs.len();
    }

    pub fn getDef(self: *const ProgramBuilder, id: DefId) Def {
        return self.defs.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn setDef(self: *ProgramBuilder, id: DefId, def: Def) void {
        self.defs.set(@backingInt(id), def);
    }

    pub fn nestedDefCount(self: *const ProgramBuilder) usize {
        return self.nested_defs.len();
    }

    pub fn getNestedDef(self: *const ProgramBuilder, id: NestedDefId) NestedDef {
        return self.nested_defs.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn nestedDefsView(self: *const ProgramBuilder) []const NestedDef {
        return self.nested_defs.unsafeRawItemsForView();
    }

    pub fn addSpec(self: *ProgramBuilder, record: SpecRecord) std.mem.Allocator.Error!SpecId {
        const id: SpecId = @fromBackingInt(@intCast(@as(u32, @intCast(self.specs.len()))));
        try self.specs.append(self.allocator, record);
        return id;
    }

    pub fn specsView(self: *const ProgramBuilder) []const SpecRecord {
        return self.specs.unsafeRawItemsForView();
    }

    pub fn fnSource(self: *const ProgramBuilder, id: FnId) FnTemplate {
        return self.view().fnSource(id);
    }

    pub fn verifyCallTargets(self: *const ProgramBuilder) ?CallTargetVerifyError {
        return self.view().verifyCallTargets();
    }

    pub fn freeze(self: *ProgramBuilder) void {
        self.types.freeze();
    }

    pub fn view(self: *const ProgramBuilder) ProgramView {
        return .{
            .names = &self.names,
            .types = self.types.view(),
            .specs = self.specs.unsafeRawItemsForView(),
            .fns = self.fns.unsafeRawItemsForView(),
            .const_fn_evidence = self.const_fn_evidence.unsafeRawItemsForView(),
            .const_fn_evidence_targets = self.const_fn_evidence_targets.unsafeRawItemsForView(),
            .const_fn_evidence_structurals = self.const_fn_evidence_structurals.unsafeRawItemsForView(),
            .const_fn_evidence_frames = self.const_fn_evidence_frames.unsafeRawItemsForView(),
            .defs = self.defs.unsafeRawItemsForView(),
            .nested_defs = self.nested_defs.unsafeRawItemsForView(),
            .exprs = self.exprs.unsafeRawItemsForView(),
            .pats = self.pats.unsafeRawItemsForView(),
            .stmts = self.stmts.unsafeRawItemsForView(),
            .locals = self.locals.unsafeRawItemsForView(),
            .expr_ids = self.expr_ids.unsafeRawItemsForView(),
            .pat_ids = self.pat_ids.unsafeRawItemsForView(),
            .typed_locals = self.typed_locals.unsafeRawItemsForView(),
            .stmt_ids = self.stmt_ids.unsafeRawItemsForView(),
            .field_exprs = self.field_exprs.unsafeRawItemsForView(),
            .field_access_segments = self.field_access_segments.unsafeRawItemsForView(),
            .fn_def_captures = self.fn_def_captures.unsafeRawItemsForView(),
            .capture_operands = self.capture_operands.unsafeRawItemsForView(),
            .record_destructs = self.record_destructs.unsafeRawItemsForView(),
            .str_pattern_steps = self.str_pattern_steps.unsafeRawItemsForView(),
            .branches = self.branches.unsafeRawItemsForView(),
            .if_branches = self.if_branches.unsafeRawItemsForView(),
            .string_literals = self.string_literals.unsafeRawItemsForView(),
            .proc_debug_names = &self.proc_debug_names,
            .roots = self.roots.unsafeRawItemsForView(),
            .literal_roots = self.literal_roots.unsafeRawItemsForView(),
            .layout_requests = self.layout_requests.unsafeRawItemsForView(),
            .comptime_value_reads = self.comptime_value_reads.unsafeRawItemsForView(),
            .runtime_schema_requests = self.runtime_schema_requests.unsafeRawItemsForView(),
            .static_data_values = self.static_data_values.unsafeRawItemsForView(),
            .comptime_value_roots = self.comptime_value_roots.unsafeRawItemsForView(),
            .comptime_sites = self.comptime_sites.unsafeRawItemsForView(),
            .lowering_modules = self.lowering_modules.unsafeRawItemsForView(),
            .source_files = self.source_files.unsafeRawItemsForView(),
            .expr_locs = self.expr_locs.unsafeRawItemsForView(),
            .expr_regions = self.expr_regions.unsafeRawItemsForView(),
            .stmt_locs = self.stmt_locs.unsafeRawItemsForView(),
            .stmt_regions = self.stmt_regions.unsafeRawItemsForView(),
            .local_names = self.local_names.unsafeRawItemsForView(),
            .local_name_table = &self.local_name_table,
            .next_symbol = self.next_symbol,
        };
    }

    pub fn getComptimeValueRoot(self: *const ProgramBuilder, id: Common.ComptimeValueRootId) Common.ComptimeValueRoot {
        return self.comptime_value_roots.get(@backingInt(id));
    }

    pub fn addComptimeValueRoot(self: *ProgramBuilder, root: Common.ComptimeValueRoot) std.mem.Allocator.Error!Common.ComptimeValueRootId {
        const id: Common.ComptimeValueRootId = @fromBackingInt(@intCast(@as(u32, @intCast(self.comptime_value_roots.len()))));
        try self.comptime_value_roots.append(self.allocator, root);
        return id;
    }

    /// Mark whether a body's reserved rows still wait for their copy.
    pub fn setRowsCopying(self: *ProgramBuilder, copying: bool) void {
        if (@import("builtin").mode == .debug) self.rows_copying = copying;
    }

    fn assertRowsNotCopying(self: *const ProgramBuilder) void {
        if (@import("builtin").mode == .debug and self.rows_copying) {
            Common.invariant("Monotype program rows were used while a body's reserved rows were unwritten");
        }
    }

    pub fn addExpr(self: *ProgramBuilder, expr: Expr) std.mem.Allocator.Error!ExprId {
        self.assertRowsNotCopying();
        const id: ExprId = @fromBackingInt(@intCast(@as(u32, @intCast(self.exprs.len()))));
        try self.exprs.append(self.allocator, expr);
        try self.expr_locs.append(self.allocator, self.current_loc);
        try self.expr_regions.append(self.allocator, self.current_region);
        if (exprRowJoinEdge(self, expr)) |edge| try self.row_join_edges.append(self.allocator, edge);
        return id;
    }

    /// The source location `addExpr` recorded for `id`.
    pub fn exprLoc(self: *const ProgramBuilder, id: ExprId) base.SourceLoc {
        return self.expr_locs.get(@backingInt(id));
    }

    pub fn exprsView(self: *const ProgramBuilder) []const Expr {
        return self.exprs.unsafeRawItemsForView();
    }

    pub fn exprCount(self: *const ProgramBuilder) usize {
        return self.exprs.len();
    }

    pub fn getExpr(self: *const ProgramBuilder, id: ExprId) Expr {
        self.assertRowsNotCopying();
        return self.exprs.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn getExprAt(self: *const ProgramBuilder, index: usize) Expr {
        return self.exprs.get(index);
    }

    pub fn setExpr(self: *ProgramBuilder, id: ExprId, expr: Expr) std.mem.Allocator.Error!void {
        self.assertRowsNotCopying();
        self.exprs.set(@backingInt(id), expr);
        if (exprRowJoinEdge(self, expr)) |edge| try self.row_join_edges.append(self.allocator, edge);
    }

    pub fn patCount(self: *const ProgramBuilder) usize {
        return self.pats.len();
    }

    pub fn getPat(self: *const ProgramBuilder, id: PatId) Pat {
        self.assertRowsNotCopying();
        return self.pats.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn getPatAt(self: *const ProgramBuilder, index: usize) Pat {
        return self.pats.get(index);
    }

    pub fn stmtCount(self: *const ProgramBuilder) usize {
        return self.stmts.len();
    }

    pub fn getStmtAt(self: *const ProgramBuilder, index: usize) Stmt {
        return self.stmts.get(index);
    }

    pub fn setProcDebugName(self: *ProgramBuilder, symbol: Common.Symbol, name: names.ExportNameId) std.mem.Allocator.Error!void {
        try self.proc_debug_names.put(symbol, name);
    }

    pub fn procDebugName(self: *const ProgramBuilder, symbol: Common.Symbol) ?names.ExportNameId {
        return self.proc_debug_names.get(symbol);
    }

    /// Register a source file (module display name, package-qualified module
    /// name, and module content identity) and return its index for
    /// `SourceLoc.file`. Callers deduplicate; this always appends.
    pub fn addSourceFile(self: *ProgramBuilder, file: base.SourceFileEntry) std.mem.Allocator.Error!u32 {
        const id: u32 = @intCast(self.source_files.len());
        const owned_name = try self.allocator.dupe(u8, file.name);
        errdefer self.allocator.free(owned_name);
        const owned_qualified = try self.allocator.dupe(u8, file.qualified_name);
        errdefer self.allocator.free(owned_qualified);
        try self.source_files.append(self.allocator, .{
            .name = owned_name,
            .qualified_name = owned_qualified,
            .module_identity = file.module_identity,
        });
        return id;
    }

    /// Publish one checked module of this lowering's input and return its
    /// dense id. Seeding deduplicates; this always appends.
    pub fn addLoweringModule(self: *ProgramBuilder, key: checked.ModuleId) std.mem.Allocator.Error!Common.LoweringModuleId {
        const id: Common.LoweringModuleId = @fromBackingInt(@intCast(@as(u32, @intCast(self.lowering_modules.len()))));
        try self.lowering_modules.append(self.allocator, key);
        return id;
    }

    pub fn addPat(self: *ProgramBuilder, pat: Pat) std.mem.Allocator.Error!PatId {
        self.assertRowsNotCopying();
        const id: PatId = @fromBackingInt(@intCast(@as(u32, @intCast(self.pats.len()))));
        try self.pats.append(self.allocator, pat);
        if (patRowJoinEdge(self, pat)) |edge| try self.row_join_edges.append(self.allocator, edge);
        return id;
    }

    pub fn addStmt(self: *ProgramBuilder, stmt: Stmt) std.mem.Allocator.Error!StmtId {
        self.assertRowsNotCopying();
        const id: StmtId = @fromBackingInt(@intCast(@as(u32, @intCast(self.stmts.len()))));
        try self.stmts.append(self.allocator, stmt);
        try self.stmt_locs.append(self.allocator, self.current_loc);
        try self.stmt_regions.append(self.allocator, self.current_region);
        if (stmtRowJoinEdge(self, stmt)) |edge| try self.row_join_edges.append(self.allocator, edge);
        return id;
    }

    pub fn addComptimeSite(
        self: *ProgramBuilder,
        kind: ComptimeSiteKind,
        owner: Common.LoweringModuleId,
        region: base.Region,
        checked_site: ?checked.CheckedExhaustivenessSiteId,
    ) std.mem.Allocator.Error!ComptimeSiteId {
        const id: ComptimeSiteId = @fromBackingInt(@intCast(@as(u32, @intCast(self.comptime_sites.len()))));
        try self.comptime_sites.append(self.allocator, .{
            .kind = kind,
            .owner = owner,
            .region = region,
            .checked_site = .of(checked_site),
        });
        return id;
    }

    pub fn comptimeSite(self: *const ProgramBuilder, id: ComptimeSiteId) ComptimeSite {
        return self.comptime_sites.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn addStringLiteral(self: *ProgramBuilder, text: []const u8) std.mem.Allocator.Error!StringLiteralId {
        return try self.addStringView(text, 0, @intCast(text.len));
    }

    /// The importer already identified these exact bytes. Give all modules'
    /// references one immutable owner, without comparing their copies again.
    pub fn addFileLiteral(self: *ProgramBuilder, digest: base.SourceDigest, bytes: []const u8) std.mem.Allocator.Error!StringLiteralId {
        const slot = try self.file_backings.getOrPut(self.allocator, digest.bytes);
        if (!slot.found_existing) {
            errdefer _ = self.file_backings.remove(digest.bytes);
            slot.value_ptr.* = try SharedLiteralBacking.init(self.allocator, bytes);
        }
        const owner = slot.value_ptr.*;
        std.debug.assert(owner.bytes.len == bytes.len);
        return self.addSharedStringView(owner, 0, @intCast(bytes.len), 0, @intCast(bytes.len));
    }

    /// Restore a string literal from a checked image, copying its bytes once.
    pub fn addImageString(self: *ProgramBuilder, module_bytes: [32]u8, image: check.ConstStore.ConstImageId, bytes: []const u8) std.mem.Allocator.Error!StringLiteralId {
        const len = std.math.cast(u32, bytes.len) orelse return error.OutOfMemory;
        const key = ImageStringKey{ .module_bytes = module_bytes, .image = image };
        const owner = self.image_strings.get(key) orelse blk: {
            const created = try SharedLiteralBacking.init(self.allocator, bytes);
            self.image_strings.put(self.allocator, key, created) catch |err| {
                created.release();
                return err;
            };
            break :blk created;
        };
        const id: StringLiteralId = @fromBackingInt(@intCast(@as(u32, @intCast(self.string_literals.len()))));
        try self.string_literals.append(self.allocator, .{ .backing = owner.bytes, .shared = owner, .offset = 0, .len = len });
        owner.retain();
        return id;
    }

    /// A literal whose backing is the `backing_len` bytes of `owner` at
    /// `backing_start`, retaining `owner` for as long as the literal lives.
    /// Many literals sharing one allocation cost one allocation while each
    /// keeps its own backing.
    pub fn addSharedStringView(self: *ProgramBuilder, owner: *SharedLiteralBacking, backing_start: u32, backing_len: u32, offset: u32, len: u32) std.mem.Allocator.Error!StringLiteralId {
        if (@as(u64, backing_start) + backing_len > owner.bytes.len) Common.invariant("string literal backing exceeded its shared allocation");
        if (@as(u64, offset) + len > backing_len) Common.invariant("string literal view exceeded its backing");
        const id: StringLiteralId = @fromBackingInt(@intCast(@as(u32, @intCast(self.string_literals.len()))));
        try self.string_literals.append(self.allocator, .{ .backing = owner.bytes[backing_start..][0..backing_len], .shared = owner, .offset = offset, .len = len });
        owner.retain();
        return id;
    }

    pub fn addStringView(self: *ProgramBuilder, backing: []const u8, offset: u32, len: u32) std.mem.Allocator.Error!StringLiteralId {
        const offset_usize: usize = offset;
        const len_usize: usize = len;
        if (offset_usize > backing.len or len_usize > backing.len - offset_usize) {
            Common.invariant("string literal view exceeded backing bytes");
        }

        const id: StringLiteralId = @fromBackingInt(@intCast(@as(u32, @intCast(self.string_literals.len()))));
        const owned = try self.allocator.dupe(u8, backing);
        errdefer self.allocator.free(owned);
        try self.string_literals.append(self.allocator, .{
            .backing = owned,
            .offset = offset,
            .len = len,
        });
        return id;
    }

    pub fn stringLiteral(self: *const ProgramBuilder, id: StringLiteralId) StringLiteral {
        return self.string_literals.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn stringLiteralText(self: *const ProgramBuilder, id: StringLiteralId) []const u8 {
        return self.stringLiteral(id).text();
    }

    pub fn addLocal(self: *ProgramBuilder, symbol: Common.Symbol, ty: Type.TypeId) std.mem.Allocator.Error!LocalId {
        return try self.addLocalWithBinder(symbol, ty, null);
    }

    pub fn addLocalWithBinder(
        self: *ProgramBuilder,
        symbol: Common.Symbol,
        ty: Type.TypeId,
        binder: ?check.CheckedBodies.BinderId,
    ) std.mem.Allocator.Error!LocalId {
        const id: LocalId = @fromBackingInt(@intCast(@as(u32, @intCast(self.locals.len()))));
        const checked_capture_id = if (binder) |b| checked.CaptureId.fromBinder(b) else null;
        try self.locals.append(self.allocator, .{
            .id = id,
            .symbol = symbol,
            .ty = ty,
            // A binder-backed local carries the exact capture identity of
            // its binding, so any function that captures it joins by CaptureId.
            .identity = .init(binder, checked_capture_id, checked_capture_id),
        });
        try self.local_names.append(self.allocator, .none);
        return id;
    }

    /// Assign a generated capture identity to a synthesized capturable local.
    /// `capture_id` is the per-owner generated index; it is stored in the
    /// generated range of `CaptureId`.
    pub fn setLocalCaptureId(self: *ProgramBuilder, id: LocalId, capture_id: u32) void {
        const checked_id = checked.CaptureId.generatedCheck(capture_id);
        const local = self.locals.getPtrImmediate(@backingInt(id));
        local.identity.setCaptureId(checked_id);
        local.identity.setCheckedCaptureId(checked_id);
    }

    /// Record the source-level name of a local (empty means none).
    pub fn setLocalName(self: *ProgramBuilder, id: LocalId, name: []const u8) std.mem.Allocator.Error!void {
        if (name.len == 0) return;
        self.local_names.getPtrImmediate(@backingInt(id)).* = try self.local_name_table.intern(self.allocator, name);
    }

    /// Source-level name of a local; empty for compiler-generated temporaries.
    pub fn localName(self: *const ProgramBuilder, id: LocalId) []const u8 {
        return self.local_name_table.text(self.local_names.unsafeRawItemsForView()[@backingInt(id)]);
    }

    pub fn localCount(self: *const ProgramBuilder) usize {
        return self.locals.len();
    }

    pub fn getLocal(self: *const ProgramBuilder, id: LocalId) Local {
        return self.locals.unsafeRawItemsForView()[@backingInt(id)];
    }

    pub fn typedLocalCount(self: *const ProgramBuilder) usize {
        return self.typed_locals.len();
    }

    pub fn rootsView(self: *const ProgramBuilder) []const Root {
        return self.roots.unsafeRawItemsForView();
    }

    pub fn addRoot(self: *ProgramBuilder, root: Root) std.mem.Allocator.Error!void {
        try self.roots.append(self.allocator, root);
    }

    /// The content identity of every literal root's definition.
    pub fn literalRootIdentities(self: *const ProgramBuilder) std.AutoHashMapUnmanaged(names.TypeDigest, Common.LiteralRootId).KeyIterator {
        return self.literal_root_by_identity.keyIterator();
    }

    pub fn addLiteralRoot(self: *ProgramBuilder, root: LiteralRoot) std.mem.Allocator.Error!Common.LiteralRootId {
        const id: Common.LiteralRootId = @fromBackingInt(@intCast(@as(u32, @intCast(self.literal_roots.len()))));
        try self.literal_roots.append(self.allocator, root);
        return id;
    }

    pub fn layoutRequestCount(self: *const ProgramBuilder) usize {
        return self.layout_requests.len();
    }

    pub fn addLayoutRequest(self: *ProgramBuilder, request: LayoutRequest) std.mem.Allocator.Error!void {
        try self.layout_requests.append(self.allocator, request);
    }

    /// Record that this program reads one evaluated root's completed value.
    /// One root is recorded once however many reads it has, which the caller
    /// owns deciding.
    pub fn addComptimeValueRead(self: *ProgramBuilder, root: Common.ComptimeValueRoot) std.mem.Allocator.Error!void {
        try self.comptime_value_reads.append(self.allocator, root);
    }

    pub fn runtimeSchemaRequestCount(self: *const ProgramBuilder) usize {
        return self.runtime_schema_requests.len();
    }

    pub fn runtimeSchemaRequestsView(self: *const ProgramBuilder) []const RuntimeSchemaRequest {
        return self.runtime_schema_requests.unsafeRawItemsForView();
    }

    pub fn addRuntimeSchemaRequest(self: *ProgramBuilder, request: RuntimeSchemaRequest) std.mem.Allocator.Error!void {
        try self.runtime_schema_requests.append(self.allocator, request);
    }

    /// Preflight static-data publication so parallel identity tables cannot
    /// diverge if allocation fails midway through a logical append.
    pub fn ensureStaticDataValueCapacity(
        self: *ProgramBuilder,
        additional: usize,
    ) std.mem.Allocator.Error!void {
        try self.static_data_values.ensureUnusedCapacity(self.allocator, additional);
    }

    pub fn addStaticDataValueAssumeCapacity(
        self: *ProgramBuilder,
        value: StaticDataValue,
    ) Common.StaticDataId {
        const id: Common.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(self.static_data_values.len()))));
        self.static_data_values.appendAssumeCapacity(value);
        return id;
    }

    pub fn comptimeSiteCount(self: *const ProgramBuilder) usize {
        return self.comptime_sites.len();
    }

    pub fn sourceFileCount(self: *const ProgramBuilder) usize {
        return self.source_files.len();
    }

    pub fn stringLiteralCount(self: *const ProgramBuilder) usize {
        return self.string_literals.len();
    }

    pub fn fieldExprCount(self: *const ProgramBuilder) usize {
        return self.field_exprs.len();
    }

    pub fn fieldAccessSegmentCount(self: *const ProgramBuilder) usize {
        return self.field_access_segments.len();
    }

    pub fn recordDestructCount(self: *const ProgramBuilder) usize {
        return self.record_destructs.len();
    }

    pub fn strPatternStepCount(self: *const ProgramBuilder) usize {
        return self.str_pattern_steps.len();
    }

    pub fn branchCount(self: *const ProgramBuilder) usize {
        return self.branches.len();
    }

    pub fn ifBranchCount(self: *const ProgramBuilder) usize {
        return self.if_branches.len();
    }

    pub fn exprIdCount(self: *const ProgramBuilder) usize {
        return self.expr_ids.len();
    }

    pub fn patIdCount(self: *const ProgramBuilder) usize {
        return self.pat_ids.len();
    }

    pub fn stmtIdCount(self: *const ProgramBuilder) usize {
        return self.stmt_ids.len();
    }

    pub fn fnDefCaptureCount(self: *const ProgramBuilder) usize {
        return self.fn_def_captures.len();
    }

    pub fn getFieldExprAt(self: *const ProgramBuilder, index: usize) FieldExpr {
        return self.field_exprs.get(index);
    }

    pub fn getRecordDestructAt(self: *const ProgramBuilder, index: usize) RecordDestruct {
        return self.record_destructs.get(index);
    }

    pub fn getStrPatternStepAt(self: *const ProgramBuilder, index: usize) StrPatternStep {
        return self.str_pattern_steps.get(index);
    }

    pub fn getBranchAt(self: *const ProgramBuilder, index: usize) Branch {
        return self.branches.get(index);
    }

    pub fn getIfBranchAt(self: *const ProgramBuilder, index: usize) IfBranch {
        return self.if_branches.get(index);
    }

    pub fn addExprSpan(self: *ProgramBuilder, ids: []const ExprId) std.mem.Allocator.Error!Span(ExprId) {
        return try Common.appendSpan(ExprId, &self.expr_ids, self.allocator, ids);
    }

    pub fn addStmtSpan(self: *ProgramBuilder, ids: []const StmtId) std.mem.Allocator.Error!Span(StmtId) {
        return try Common.appendSpan(StmtId, &self.stmt_ids, self.allocator, ids);
    }

    pub fn addPatSpan(self: *ProgramBuilder, ids: []const PatId) std.mem.Allocator.Error!Span(PatId) {
        return try Common.appendSpan(PatId, &self.pat_ids, self.allocator, ids);
    }

    pub fn addTypedLocalSpan(self: *ProgramBuilder, values: []const TypedLocal) std.mem.Allocator.Error!Span(TypedLocal) {
        const start: u32 = @intCast(self.typed_locals.len());
        try self.typed_locals.ensureUnusedCapacity(self.allocator, values.len);
        for (values) |value| {
            const local_ty = self.locals.unsafeRawItemsForView()[@backingInt(value.local)].ty;
            self.typed_locals.appendAssumeCapacity(.{ .local = value.local, .ty = local_ty });
        }
        return .{ .start = start, .len = @intCast(values.len) };
    }

    pub fn addFieldExprSpan(self: *ProgramBuilder, values: []const FieldExpr) std.mem.Allocator.Error!Span(FieldExpr) {
        return try Common.appendSpan(FieldExpr, &self.field_exprs, self.allocator, values);
    }

    pub fn addFieldAccessSegmentSpan(self: *ProgramBuilder, values: []const FieldAccessSegment) std.mem.Allocator.Error!Span(FieldAccessSegment) {
        return try Common.appendNonemptySpan(FieldAccessSegment, &self.field_access_segments, self.allocator, values, "field access segment span must be nonempty");
    }

    pub fn addBranchSpan(self: *ProgramBuilder, values: []const Branch) std.mem.Allocator.Error!Span(Branch) {
        return try Common.appendSpan(Branch, &self.branches, self.allocator, values);
    }

    pub fn typedLocalSpan(self: *const ProgramBuilder, span_: Span(TypedLocal)) ProgramSpanBorrow(TypedLocal, "typed_locals") {
        return self.typed_locals.borrowSpan(span_.start, span_.len);
    }

    pub fn fieldExprSpan(self: *const ProgramBuilder, span_: Span(FieldExpr)) ProgramSpanBorrow(FieldExpr, "field_exprs") {
        return self.field_exprs.borrowSpan(span_.start, span_.len);
    }

    pub fn fieldAccessSegmentAt(self: *const ProgramBuilder, span_: Span(FieldAccessSegment), index: usize) FieldAccessSegment {
        if (index >= span_.len) Common.invariant("field access segment index was outside span");
        return self.field_access_segments.get(span_.start + index);
    }

    pub fn addCaptureOperandSpan(self: *ProgramBuilder, values: []const CaptureOperand) std.mem.Allocator.Error!Span(CaptureOperand) {
        return try Common.appendSpan(CaptureOperand, &self.capture_operands, self.allocator, values);
    }

    /// Seal provisional identities on locals emitted outside a body
    /// materialization. Body drafts seal their own identity equivalence classes
    /// when committed; this final sweep handles direct generated definitions.
    pub fn sealRemainingCaptureIdentities(self: *ProgramBuilder) std.mem.Allocator.Error!void {
        var durable_by_checked = collections.DenseMap(checked.CaptureId, checked.CaptureId).init(self.allocator);
        defer durable_by_checked.deinit();
        for (0..self.locals.len()) |index| {
            const local = self.locals.getPtrImmediate(index);
            const provisional = local.identity.captureId() orelse continue;
            if (provisional.isGeneratedLift()) continue;
            if (index > checked.CaptureId.max_generated_index) {
                Common.invariant("Monotype program had too many locals for durable capture identity");
            }
            const entry = try durable_by_checked.getOrPut(provisional);
            if (!entry.found_existing) entry.value_ptr.* = checked.CaptureId.generatedLift(@intCast(index));
            local.identity.setCaptureId(entry.value_ptr.*);
        }
    }

    pub fn recordDestructSpan(self: *const ProgramBuilder, span_: Span(RecordDestruct)) ProgramSpanBorrow(RecordDestruct, "record_destructs") {
        return self.record_destructs.borrowSpan(span_.start, span_.len);
    }
};

/// Compatibility name for existing Monotype builder-owned program storage.
pub const Program = ProgramBuilder;

test "monotype ast declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "whole-file imports share their owner across modules" {
    var program = ProgramBuilder.init(std.testing.allocator);
    defer program.deinit();
    const a = "example";
    const b = try std.testing.allocator.dupe(u8, a);
    defer std.testing.allocator.free(b);
    const digest = base.SourceDigest.of(a);
    const first = try program.addFileLiteral(digest, a);
    const second = try program.addFileLiteral(digest, b);
    try std.testing.expectEqual(program.stringLiteral(first).shared.?, program.stringLiteral(second).shared.?);
    try std.testing.expectEqualStrings(a, program.stringLiteral(second).text());
}

test "restored image strings share storage across IR ownership transfers" {
    const gpa = std.testing.allocator;
    const image: check.ConstStore.ConstImageId = @fromBackingInt(7);

    var program = ProgramBuilder.init(gpa);
    var program_alive = true;
    defer if (program_alive) program.deinit();
    const a = try program.addImageString(@splat(0), image, "abcdefgh");
    const b = try program.addImageString(@splat(0), image, "abcdefgh");
    const first = program.string_literals.get(@backingInt(a));
    const second = program.string_literals.get(@backingInt(b));
    try std.testing.expectEqual(first.backing.ptr, second.backing.ptr);
    const cloned = try second.clone(gpa);
    defer cloned.deinit(gpa);
    program.deinit();
    program_alive = false;
    try std.testing.expectEqualStrings("abcdefgh", cloned.text());
}

test "final Monotype capture identities preserve direct aliases" {
    var program = Program.init(std.testing.allocator);
    defer program.deinit();

    const unit_ty = try program.types.add(.zst);
    const binder: check.CheckedBodies.BinderId = @fromBackingInt(@intCast(7));
    const first = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), unit_ty, binder);
    const second = try program.addLocalWithBinder(@fromBackingInt(@intCast(2)), unit_ty, binder);
    const uncaptured = try program.addLocal(@fromBackingInt(@intCast(3)), unit_ty);
    const generated = try program.addLocal(@fromBackingInt(@intCast(4)), unit_ty);
    program.setLocalCaptureId(generated, 0);

    try program.sealRemainingCaptureIdentities();

    try std.testing.expectEqual(checked.CaptureId.generatedLift(@backingInt(first)), program.getLocal(first).identity.captureId().?);
    try std.testing.expectEqual(program.getLocal(first).identity.captureId(), program.getLocal(second).identity.captureId());
    try std.testing.expectEqual(checked.CaptureId.fromBinder(binder), program.getLocal(first).identity.checkedCaptureId().?);
    try std.testing.expectEqual(checked.CaptureId.fromBinder(binder), program.getLocal(second).identity.checkedCaptureId().?);
    try std.testing.expectEqual(@as(?checked.CaptureId, null), program.getLocal(uncaptured).identity.captureId());
    try std.testing.expectEqual(checked.CaptureId.generatedLift(@backingInt(generated)), program.getLocal(generated).identity.captureId().?);
    try std.testing.expectEqual(checked.CaptureId.generatedCheck(0), program.getLocal(generated).identity.checkedCaptureId().?);
}

test "monotype program view exposes read-only side arrays" {
    var program = Program.init(std.testing.allocator);
    defer program.deinit();

    const unit_ty = try program.types.add(.zst);
    const fn_id = try program.addFn(testFnSource(unit_ty));
    _ = try program.addSpec(.{
        .identity = .{
            .callable = .{ .proc_template = .{ .module = .{}, .proc_base = 0, .template = 0 } },
            .evidence_digest = fnEvidenceDigest(.{}, &.{}, null),
            .codec_contract_digest = .{},
            .codec_contract = null,
            .request_fn_ty_digest = .{},
            .request_fn_ty = unit_ty,
        },
        .solved_fn_ty = unit_ty,
        .solved_fn_ty_digest = .{},
        .fn_id = fn_id,
        .status = .reserved,
    });
    const local = try program.addLocal(@fromBackingInt(@intCast(7)), unit_ty);
    _ = try program.addExpr(.{ .ty = unit_ty, .data = .unit });
    _ = try program.addTypedLocalSpan(&.{.{ .local = local, .ty = unit_ty }});
    program.next_symbol = 42;

    const view_ = program.view();
    try std.testing.expectEqual(@as(usize, 1), view_.types.types.len);
    try std.testing.expectEqual(@as(usize, 1), view_.types.type_digests.len);
    try std.testing.expectEqual(@as(usize, 1), view_.specs.len);
    try std.testing.expectEqual(fn_id, view_.specs[0].fn_id);
    try std.testing.expectEqual(@as(usize, 1), view_.locals.len);
    try std.testing.expectEqual(@as(usize, 1), view_.exprs.len);
    try std.testing.expectEqual(@as(usize, 1), view_.typed_locals.len);
    try std.testing.expectEqual(@as(u32, 42), view_.next_symbol);
    try std.testing.expect(!view_.types.frozen);

    program.freeze();
    try std.testing.expect(program.types.isFrozen());
    try std.testing.expect(program.view().types.frozen);
}

test "completed monotype type id verifier requires frozen in-bounds type ids" {
    var program = Program.init(std.testing.allocator);
    defer program.deinit();

    const unit_ty = try program.types.add(.zst);
    const expr_id = try program.addExpr(.{ .ty = unit_ty, .data = .unit });

    try std.testing.expectEqual(
        CompletedTypeIdVerifyError.type_store_not_frozen,
        program.view().verifyCompletedTypeIds().?,
    );

    program.freeze();
    try std.testing.expectEqual(@as(?CompletedTypeIdVerifyError, null), program.view().verifyCompletedTypeIds());

    var out_of_bounds_expr = program.getExpr(expr_id);
    out_of_bounds_expr.ty = @fromBackingInt(@intCast(99));
    try program.setExpr(expr_id, out_of_bounds_expr);
    try std.testing.expectEqual(
        CompletedTypeIdVerifyError.expr_type_out_of_bounds,
        program.view().verifyCompletedTypeIds().?,
    );
}

test "monotype call target verifier checks local slots" {
    {
        var program = Program.init(std.testing.allocator);
        defer program.deinit();

        const unit_ty = try program.types.add(.zst);
        const fn_ty = try program.types.add(.{ .func = .{
            .args = Type.Span.empty(),
            .ret = unit_ty,
        } });
        const fn_id = try program.addFn(testFnSource(fn_ty));
        _ = try program.addExpr(.{ .ty = unit_ty, .data = .{ .call_proc = .{
            .callee = localProcCallee(fn_id),
            .args = Span(ExprId).empty(),
        } } });
        try std.testing.expectEqual(@as(?CallTargetVerifyError, null), program.verifyCallTargets());
    }

    {
        var program = Program.init(std.testing.allocator);
        defer program.deinit();

        const unit_ty = try program.types.add(.zst);
        _ = try program.addExpr(.{ .ty = unit_ty, .data = .{ .call_proc = .{
            .callee = localProcCallee(@fromBackingInt(@intCast(99))),
            .args = Span(ExprId).empty(),
        } } });
        try std.testing.expectEqual(CallTargetVerifyError.local_fn_out_of_bounds, program.verifyCallTargets().?);
    }

    {
        var program = Program.init(std.testing.allocator);
        defer program.deinit();

        const unit_ty = try program.types.add(.zst);
        const fn_id = try program.addFn(testFnSource(unit_ty));
        _ = try program.addExpr(.{ .ty = unit_ty, .data = .{ .call_proc = .{
            .callee = localProcCallee(fn_id),
            .args = Span(ExprId).empty(),
        } } });
        try std.testing.expectEqual(CallTargetVerifyError.local_fn_type_not_function, program.verifyCallTargets().?);
    }

    {
        var program = Program.init(std.testing.allocator);
        defer program.deinit();

        const unit_ty = try program.types.add(.zst);
        const fn_ty = try program.types.add(.{ .func = .{
            .args = try program.types.addSpan(&.{unit_ty}),
            .ret = unit_ty,
        } });
        const fn_id = try program.addFn(testFnSource(fn_ty));
        try program.defs.append(std.testing.allocator, .{
            .symbol = undefined, // symbol is not inspected by the call-target verifier
            .fn_id = .some(fn_id),
            .decl_loc = base.SourceLoc.none,
            .args = Span(TypedLocal).empty(),
            .body = .{ .hosted = .empty() },
            .ret = unit_ty,
        });
        try std.testing.expectEqual(CallTargetVerifyError.local_fn_definition_arity_mismatch, program.verifyCallTargets().?);
    }

    {
        var program = Program.init(std.testing.allocator);
        defer program.deinit();

        const unit_ty = try program.types.add(.zst);
        const fn_ty = try program.types.add(.{ .func = .{
            .args = try program.types.addSpan(&.{unit_ty}),
            .ret = unit_ty,
        } });
        const fn_id = try program.addFn(testFnSource(fn_ty));
        _ = try program.addExpr(.{ .ty = unit_ty, .data = .{ .call_proc = .{
            .callee = localProcCallee(fn_id),
            .args = Span(ExprId).empty(),
        } } });
        try std.testing.expectEqual(CallTargetVerifyError.local_call_arity_mismatch, program.verifyCallTargets().?);
    }
}

test "fresh program view preserves builder local call graph" {
    var program = Program.init(std.testing.allocator);
    defer program.deinit();

    const unit_ty = try program.types.add(.zst);
    const fn_ty = try program.types.add(.{ .func = .{
        .args = Type.Span.empty(),
        .ret = unit_ty,
    } });
    const first_fn = try program.addFn(testFnSource(fn_ty));
    const second_fn = try program.addFn(testFnSource(fn_ty));

    _ = try program.addExpr(.{ .ty = unit_ty, .data = .{ .call_proc = .{
        .callee = localProcCallee(first_fn),
        .args = Span(ExprId).empty(),
    } } });
    _ = try program.addExpr(.{ .ty = unit_ty, .data = .{ .call_proc = .{
        .callee = localProcCallee(second_fn),
        .args = Span(ExprId).empty(),
    } } });

    var builder_targets = std.ArrayList(FnId).empty;
    defer builder_targets.deinit(std.testing.allocator);
    try collectSingleShardLocalCallTargets(std.testing.allocator, program.exprsView(), &builder_targets);

    const view_ = program.view();
    var view_targets = std.ArrayList(FnId).empty;
    defer view_targets.deinit(std.testing.allocator);
    try collectSingleShardLocalCallTargets(std.testing.allocator, view_.exprs, &view_targets);

    try std.testing.expectEqualSlices(FnId, builder_targets.items, view_targets.items);
}

test "setExpr resolves slot after RHS append" {
    var move_allocator = MoveAllocatorForResultLocationTest{};
    const allocator = move_allocator.allocator();
    var program = Program.init(allocator);
    defer program.deinit();

    const unit_ty = try program.types.add(.zst);
    try program.exprs.ensureTotalCapacityPrecise(allocator, 1);
    const target = try program.addExpr(.{ .ty = unit_ty, .data = .unit });
    const rhs = try program.addExpr(.{ .ty = unit_ty, .data = .uninitialized });

    try program.setExpr(target, .{ .ty = unit_ty, .data = .{ .nominal = rhs } });

    try std.testing.expectEqual(ExprData{ .nominal = rhs }, program.getExpr(target).data);
}

const MoveAllocatorForResultLocationTest = struct {
    const vtable = std.mem.Allocator.VTable{
        .alloc = alloc,
        .resize = resize,
        .remap = remap,
        .free = free,
    };

    fn allocator(self: *MoveAllocatorForResultLocationTest) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &vtable };
    }

    fn alloc(_: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        return std.heap.page_allocator.rawAlloc(len, alignment, ret_addr);
    }

    fn resize(_: *anyopaque, _: []u8, _: std.mem.Alignment, _: usize, _: usize) bool {
        return false;
    }

    fn remap(_: *anyopaque, _: []u8, _: std.mem.Alignment, _: usize, _: usize) ?[*]u8 {
        return null;
    }

    fn free(_: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        std.heap.page_allocator.rawFree(memory, alignment, ret_addr);
    }
};

fn collectSingleShardLocalCallTargets(
    allocator: std.mem.Allocator,
    exprs: []const Expr,
    out: *std.ArrayList(FnId),
) (std.mem.Allocator.Error || error{TestUnexpectedResult})!void {
    for (exprs) |expr| {
        if (std.meta.activeTag(expr.data) != .call_proc) continue;
        switch (expr.data.call_proc.callee) {
            .func => |slot| switch (slot) {
                .local => |fn_id| try out.append(allocator, fn_id),
            },
            .lifted => return error.TestUnexpectedResult,
        }
    }
}

fn testFnSource(mono_fn_ty: Type.TypeId) FnTemplate {
    return .{
        .fn_def = undefined, // call-target verifier tests do not inspect the source callable
        .source_fn_ty = undefined, // call-target verifier tests do not inspect the checked type id
        .source_fn_key = .{},
        .mono_fn_ty = mono_fn_ty,
    };
}

fn testProcTemplate(name_store: *names.NameStore, template_id: u32) std.mem.Allocator.Error!names.ProcTemplate {
    return .{
        .artifact = .{},
        .proc_base = try name_store.internProcBase(.{
            .module_name = try name_store.internModuleName("SourceDigest"),
            .export_name = .none,
            .kind = .checked_source,
            .ordinal = 0,
        }),
        .template = @fromBackingInt(@intCast(template_id)),
    };
}

fn testTemplateDigestKey(comptime byte: u8) names.TypeDigest {
    var digest: names.TypeDigest = .{};
    digest.bytes[0] = byte;
    return digest;
}

test "function template identity ignores the requester's checked source type" {
    var name_store = names.NameStore.init(std.testing.allocator);
    defer name_store.deinit();
    var types = Type.Store.init(std.testing.allocator);
    defer types.deinit();

    // Two call sites reserved the same checked template at the same closed
    // type with the same evidence; only the checked type each instantiated it
    // from differs, which is caller provenance and not identity.
    const mono_fn_ty = try types.add(.zst);
    const first: FnTemplate = .{
        .fn_def = .{ .local_template = try testProcTemplate(&name_store, 1) },
        .source_fn_ty = @fromBackingInt(@intCast(7)),
        .source_fn_key = testTemplateDigestKey(1),
        .mono_fn_ty = mono_fn_ty,
    };
    var second = first;
    second.source_fn_ty = @fromBackingInt(@intCast(9));
    second.source_fn_key = testTemplateDigestKey(2);

    try std.testing.expect(fnTemplateIdentityEql(first, second));
    try std.testing.expectEqual(
        fnTemplateDigest(first, &types, &name_store),
        fnTemplateDigest(second, &types, &name_store),
    );

    // The identity still separates a different callable and a different type.
    var other_callable = first;
    other_callable.fn_def = .{ .local_template = try testProcTemplate(&name_store, 2) };
    try std.testing.expect(!fnTemplateIdentityEql(first, other_callable));
    var other_type = first;
    other_type.mono_fn_ty = try types.add(.{ .primitive = .str });
    try std.testing.expect(!fnTemplateIdentityEql(first, other_type));
    var other_evidence = first;
    other_evidence.evidence_digest = .{ .bytes = testTemplateDigestKey(5).bytes };
    try std.testing.expect(!fnTemplateIdentityEql(first, other_evidence));
}

test "function template identity keeps generated bodies of one owner apart" {
    var name_store = names.NameStore.init(std.testing.allocator);
    defer name_store.deinit();
    var types = Type.Store.init(std.testing.allocator);
    defer types.deinit();

    // Every interpolation step of one expression, and every callback of one
    // generated encoder, shares its owner, its (empty) evidence, and its
    // Monotype type. The producer's generated-body key is the only thing that
    // says they are different code, so identity must carry it.
    const mono_fn_ty = try types.add(.zst);
    const first_step: FnTemplate = .{
        .fn_def = .{ .checked_generated = try testProcTemplate(&name_store, 1) },
        .source_fn_ty = @fromBackingInt(@intCast(7)),
        .source_fn_key = testTemplateDigestKey(1),
        .mono_fn_ty = mono_fn_ty,
    };
    var second_step = first_step;
    second_step.source_fn_key = testTemplateDigestKey(2);

    try std.testing.expect(!fnTemplateIdentityEql(first_step, second_step));
    try std.testing.expect(!std.meta.eql(
        fnTemplateDigest(first_step, &types, &name_store),
        fnTemplateDigest(second_step, &types, &name_store),
    ));

    // The same generated body reached twice is one callable.
    const repeated_step = first_step;
    try std.testing.expect(fnTemplateIdentityEql(first_step, repeated_step));
    try std.testing.expectEqual(
        fnTemplateDigest(first_step, &types, &name_store),
        fnTemplateDigest(repeated_step, &types, &name_store),
    );

    // Generated runtime callables carry the key the same way.
    const first_callback: FnTemplate = .{
        .fn_def = .{ .encoder_for_runtime = .{
            .owner = try testProcTemplate(&name_store, 1),
            .expr = @fromBackingInt(@intCast(3)),
        } },
        .source_fn_ty = @fromBackingInt(@intCast(7)),
        .source_fn_key = testTemplateDigestKey(1),
        .mono_fn_ty = mono_fn_ty,
    };
    var second_callback = first_callback;
    second_callback.source_fn_key = testTemplateDigestKey(2);
    try std.testing.expect(!fnTemplateIdentityEql(first_callback, second_callback));
    try std.testing.expect(!std.meta.eql(
        fnTemplateDigest(first_callback, &types, &name_store),
        fnTemplateDigest(second_callback, &types, &name_store),
    ));
}

test "codec function evidence identity excludes per-use replay addresses" {
    const allocator = std.testing.allocator;
    var types = checked.CheckedTypeStore{};
    defer types.deinit(allocator);
    types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(allocator, std.testing.io, 0));
    var key_names = check.CanonicalNames.CanonicalNameStore.init(allocator);
    defer key_names.deinit();
    types.key_names = &key_names;
    // Allocate distinct replay addresses with the same checked root key.
    var replay_types: [4]checked.CheckedTypeId = undefined;
    for (&replay_types) |*ty| {
        ty.* = try types.reserveSyntheticTypeRoot(allocator);
        try types.fillSyntheticTypeRoot(allocator, ty.*, .{ .flex = .{} });
    }
    var derivation_ids: [3]static_dispatch.GeneratedCodecDerivationId = undefined;
    for (&derivation_ids, 0..) |*id, index| id.* = @fromBackingInt(@intCast(index));
    const Evidence = check.ConstStore.ConstFnEvidence;
    const frames = [_]check.ConstStore.ConstFnEvidenceFrame{
        check.ConstStore.ConstFnEvidenceFrame.init(.root, null, 0, 1),
    };
    const nodes = [_]Evidence{.{ .structural = 0 }};
    const left_structurals = [_]check.ConstStore.ConstFnStructuralEvidence{.{
        .derivation = .encoder,
        .checked = .{ .recorded = .{
            .view = .{ .bytes = @as([32]u8, @splat(1)) },
            .dispatcher_key = try types.view().rootKey(replay_types[0]),
            .dispatcher_ty = replay_types[0],
            .callable_key = try types.view().rootKey(replay_types[1]),
            .callable_ty = replay_types[1],
            .generated_codec_derivation = .some(derivation_ids[0]),
            .generated_codec_content = .{ .bytes = @as([32]u8, @splat(4)) },
        } },
    }};
    var right_structurals = left_structurals;
    const left: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &nodes, .structurals = &left_structurals };
    const right: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &nodes, .structurals = &right_structurals };
    right_structurals[0].checked.?.recorded.dispatcher_ty = replay_types[2];
    right_structurals[0].checked.?.recorded.callable_ty = replay_types[3];
    right_structurals[0].checked.?.recorded.generated_codec_derivation = .some(derivation_ids[1]);
    try std.testing.expect(fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expectEqual(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0));
    // Equal contracts recorded by different modules are one identity.
    right_structurals[0].checked.?.recorded.view = .{ .bytes = @as([32]u8, @splat(5)) };
    try std.testing.expect(fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expectEqual(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0));
    // A ConstStore's form names the contract without its recording module
    // and keeps the identity.
    const stored_structurals = [_]check.ConstStore.ConstFnStructuralEvidence{right_structurals[0].storedForm()};
    try std.testing.expect(stored_structurals[0].checked.? == .codec);
    const stored: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &nodes, .structurals = &stored_structurals };
    try std.testing.expect(fnEvidenceEql(left, &frames, 0, stored, &frames, 0));
    try std.testing.expectEqual(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(stored, &frames, 0));
    right_structurals[0].checked.?.recorded.generated_codec_derivation = .some(derivation_ids[2]);
    right_structurals[0].checked.?.recorded.generated_codec_content = .{ .bytes = @as([32]u8, @splat(6)) };
    try std.testing.expect(!fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expect(!std.meta.eql(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0)));
}

fn cloneFrozenForAllocationTest(allocator: std.mem.Allocator, source: *const Program) std.mem.Allocator.Error!void {
    var copy = try source.cloneFrozen(allocator);
    defer copy.deinit();
}

test "compile-time descriptors stay outside compact expression rows" {
    comptime {
        std.debug.assert(@sizeOf(Expr) <= 64);
        std.debug.assert(@sizeOf(ExprData) <= 64);
    }
}

test "frozen Monotype forks retain identities and own literal and diagnostic storage" {
    const allocator = std.testing.allocator;
    var source = Program.init(allocator);
    var source_owned = true;
    defer if (source_owned) source.deinit();
    const ty = try source.types.add(.{ .primitive = .str });
    const literal = try source.addStringView("prefix-value-suffix", 7, 5);
    const expr = try source.addExpr(.{ .ty = ty, .data = .{ .str_lit = literal } });
    const local = try source.addLocal(@fromBackingInt(@intCast(1)), ty);
    try source.setLocalName(local, "value");
    const file = try source.addSourceFile(.{ .name = "App.roc", .qualified_name = "app/App.roc", .module_identity = @splat(0) });
    var owner_key = std.mem.zeroes(check.CheckedModule.ModuleId);
    owner_key.bytes[0] = 9;
    const owner = try source.addLoweringModule(owner_key);
    const site = try source.addComptimeSite(.match, owner, .zero(), null);
    const name = try source.names.internExportName("entry");
    try source.proc_debug_names.put(@fromBackingInt(@intCast(1)), name);
    const root_a: Common.ComptimeValueRoot = .{
        .module = std.mem.zeroes(check.CheckedModule.ModuleId),
        .root = .{ .checked = @fromBackingInt(@intCast(7)) },
        .const_locator = null,
    };
    var root_b = root_a;
    root_b.module.bytes[0] = 1;
    root_b.const_locator = .{
        .artifact = root_b.module,
        .owner = .{ .hoisted_root = .{ .module_idx = 1, .root = @fromBackingInt(@intCast(2)) } },
        .template = @fromBackingInt(@intCast(3)),
        .source_scheme = std.mem.zeroes(@FieldType(check.CheckedModule.ConstLocator, "source_scheme")),
    };
    const root_a_id = try source.addComptimeValueRoot(root_a);
    const root_b_id = try source.addComptimeValueRoot(root_b);
    try std.testing.expect(root_a_id != root_b_id);
    try std.testing.expectEqualDeep(root_a, source.view().getComptimeValueRoot(root_a_id));
    try std.testing.expectEqualDeep(root_b, source.getComptimeValueRoot(root_b_id));
    source.freeze();
    try std.testing.checkAllAllocationFailures(allocator, cloneFrozenForAllocationTest, .{&source});
    var copy = try source.cloneFrozen(allocator);
    defer copy.deinit();
    try std.testing.expect(source.view().comptime_value_roots.ptr != copy.view().comptime_value_roots.ptr);
    try std.testing.expect(source.stringLiteral(literal).backing.ptr != copy.stringLiteral(literal).backing.ptr);
    source.deinit();
    source_owned = false;
    try std.testing.expectEqualDeep(root_a, copy.getComptimeValueRoot(root_a_id));
    try std.testing.expectEqualDeep(root_b, copy.view().getComptimeValueRoot(root_b_id));
    try std.testing.expectEqual(ty, copy.getExpr(expr).ty);
    try std.testing.expectEqual(literal, copy.getExpr(expr).data.str_lit);
    try std.testing.expectEqualStrings("value", copy.stringLiteralText(literal));
    try std.testing.expectEqualStrings("value", copy.localName(local));
    try std.testing.expectEqualStrings("app/App.roc", copy.view().source_files[file].qualified_name);
    try std.testing.expectEqual(owner, copy.comptimeSite(site).owner);
    try std.testing.expectEqualDeep(owner_key, copy.view().lowering_modules[@backingInt(owner)]);
    try std.testing.expectEqual(name, copy.proc_debug_names.get(@fromBackingInt(@intCast(1))).?);
    try std.testing.expectEqual(name, try copy.names.internExportName("entry"));
    try std.testing.expect(copy.types.isFrozen());
}

test "issue 11737: callable contract topology distinguishes specialization identities" {
    const frames = [_]check.ConstStore.ConstFnEvidenceFrame{
        check.ConstStore.ConstFnEvidenceFrame.init(.root, null, 0, 2),
    };
    const left_nodes = [_]check.ConstStore.ConstFnEvidence{
        .{ .from_callable = .{ .callable_contracts = 1 } },
        .{ .from_callable = .{} },
        .checked_error,
    };
    const right_nodes = [_]check.ConstStore.ConstFnEvidence{
        .{ .from_callable = .{} },
        .{ .from_callable = .{ .callable_contracts = 1 } },
        .checked_error,
    };
    const left: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &left_nodes };
    const right: check.ConstStore.ConstFnEvidenceVector = .{ .nodes = &right_nodes };
    try std.testing.expect(!fnEvidenceEql(left, &frames, 0, right, &frames, 0));
    try std.testing.expect(!std.meta.eql(fnEvidenceDigest(left, &frames, 0), fnEvidenceDigest(right, &frames, 0)));
}
