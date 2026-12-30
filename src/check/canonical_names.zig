//! Canonical post-check names and procedure identities.
//!
//! These ids are checked-module boundary data. They are derived from source
//! spellings during checking finalization so post-check stages do not consume
//! module-local `Ident.Idx` values or raw `Symbol` values as checked identity.

const std = @import("std");
const base = @import("base");

const Allocator = std.mem.Allocator;
const Ident = base.Ident;

const collections = @import("collections");
const SafeList = collections.SafeList;
const CompactWriter = collections.CompactWriter;
const artifact_serialize = @import("artifact_serialize.zig");

/// Relocatable, serial-id string interner used to back the name stores so the
/// published artifact can be serialized and deserialized with a constant number
/// of relocation fixups.
/// Re-exported from `base` (a general collections-layer data structure, sibling
/// to `SmallStringInterner`). Kept under the `canonical.` namespace because
/// `CanonicalNameStore` is its primary consumer and call sites reference it as
/// `canonical.NameInterner`.
pub const NameInterner = base.SerialStringInterner;

/// Public `ModuleNameId` declaration.
pub const ModuleNameId = enum(u32) { _ };
/// Dense id of a 32-byte deep module content identity interned in a
/// `CanonicalNameStore` (see `base.module_identity`). Store-local: crossing
/// stores rebases through the 32-byte hash, never through name text.
pub const ModuleIdentityId = enum(u32) { _ };
/// Public `TypeNameId` declaration.
pub const TypeNameId = enum(u32) { _ };
/// Public `MethodNameId` declaration.
pub const MethodNameId = enum(u32) { _ };
/// Public `RecordFieldLabelId` declaration.
pub const RecordFieldLabelId = enum(u32) { _ };
/// A record field label and the label one field further out in its row that
/// names the same field (`CanonicalNameStore.internShadowedRecordFieldLabel`).
pub const ShadowedLabel = struct {
    label: RecordFieldLabelId,
    outer: RecordFieldLabelId,
};
/// Public `TagLabelId` declaration.
pub const TagLabelId = enum(u32) { _ };
/// Public `ExportNameId` declaration.
pub const ExportNameId = enum(u32) { _ };
/// Public `ExternalSymbolNameId` declaration.
pub const ExternalSymbolNameId = enum(u32) { _ };

/// Public `ProcBaseKeyRef` declaration.
pub const ProcBaseKeyRef = enum(u32) { _ };
/// Public `CheckedProcedureTemplateId` declaration.
pub const CheckedProcedureTemplateId = enum(u32) { _ };
/// Public `NestedProcSiteId` declaration.
pub const NestedProcSiteId = enum(u32) { _ };
/// Public `IntrinsicWrapperId` declaration.
pub const IntrinsicWrapperId = enum(u32) { _ };
/// Public `EntryWrapperId` declaration.
pub const EntryWrapperId = enum(u32) { _ };

/// A checked module artifact named by its identity digest
/// (`CheckedModuleArtifactKey.bytes`).
pub const ArtifactRef = extern struct {
    bytes: [32]u8 = @as([32]u8, @splat(0)),

    /// Equality over the digest's bytes.
    pub fn eql(a: ArtifactRef, b: ArtifactRef) bool {
        return base.byte_encoding.digestsEql(&a.bytes, &b.bytes);
    }
};

/// 32-byte deep module content identity carried raw at post-check boundaries
/// (the hash `base.module_identity` computes). Store-independent, unlike the
/// dense `ModuleIdentityId`: consumers resolve it against loaded module views
/// by content identity (design.md "Defaulted Fields", `moduleForIdentityHash`).
pub const ModuleContentIdentity = struct {
    bytes: [32]u8,
};

/// Digest for checked module identity at post-check boundaries.
pub const CheckedModuleDigest = ArtifactRef;

/// Public `ProcedureValueRef` declaration.
pub const ProcedureValueRef = struct {
    artifact: ArtifactRef = .{},
    proc_base: ProcBaseKeyRef,
};

/// Public `ProcedureTemplateRef` declaration.
pub const ProcedureTemplateRef = struct {
    artifact: ArtifactRef = .{},
    proc_base: ProcBaseKeyRef,
    template: CheckedProcedureTemplateId,
};

/// Short name for a checked procedure template reference.
pub const ProcTemplate = ProcedureTemplateRef;

/// Return the checked module digest that owns a procedure value.
pub fn procedureValueModuleDigest(procedure: ProcedureValueRef) CheckedModuleDigest {
    return procedure.artifact;
}

/// Return the checked module digest that owns a procedure template.
pub fn procTemplateModuleDigest(template: ProcTemplate) CheckedModuleDigest {
    return template.artifact;
}

/// Public `MonoSpecializationKey` declaration.
pub const MonoSpecializationKey = struct {
    template: ProcedureTemplateRef,
    requested_mono_fn_ty: CanonicalTypeKey,
};

/// Digest for a checked type shape at post-check boundaries.
pub const TypeDigest = CanonicalTypeKey;
/// Short name for the checked boundary name store.
pub const NameStore = CanonicalNameStore;
/// Short name used by post-check records for record field labels.
pub const RecordFieldNameId = RecordFieldLabelId;
/// Short name used by post-check records for tag labels.
pub const TagNameId = TagLabelId;
/// Short name used by post-check records for nested procedure sites.
pub const ProcSiteId = NestedProcSiteId;
/// Short name for a procedure template that may come from checked or lifted code.
pub const CallableProcTemplate = CallableProcedureTemplateRef;

/// Public `procedureValueRefEql` function.
pub fn procedureValueRefEql(a: ProcedureValueRef, b: ProcedureValueRef) bool {
    return std.meta.eql(a.artifact.bytes, b.artifact.bytes) and
        a.proc_base == b.proc_base;
}

/// Public `procedureTemplateRefEql` function.
pub fn procedureTemplateRefEql(a: ProcedureTemplateRef, b: ProcedureTemplateRef) bool {
    return std.meta.eql(a.artifact.bytes, b.artifact.bytes) and
        a.proc_base == b.proc_base and
        a.template == b.template;
}

/// Public `LiftedProcedureTemplateRef` declaration.
pub const LiftedProcedureTemplateRef = struct {
    owner_mono_specialization: MonoSpecializationKey,
    site: NestedProcSiteId,
};

/// Public `SyntheticProcedureTemplateRef` declaration.
pub const SyntheticProcedureTemplateRef = struct {
    template: ProcedureTemplateRef,
};

/// Public `CallableProcedureTemplateRef` declaration.
pub const CallableProcedureTemplateRef = union(enum) {
    checked: ProcedureTemplateRef,
    lifted: LiftedProcedureTemplateRef,
    synthetic: SyntheticProcedureTemplateRef,
};

/// Public `CanonicalTypeKey` declaration.
pub const CanonicalTypeKey = struct {
    bytes: [32]u8 = @as([32]u8, @splat(0)),
};

/// Public `CanonicalTypeSchemeKey` declaration.
pub const CanonicalTypeSchemeKey = struct {
    bytes: [32]u8 = @as([32]u8, @splat(0)),
};

/// Public `ProcBaseKind` declaration.
pub const ProcBaseKind = enum {
    checked_source,
    hosted_wrapper,
    intrinsic_wrapper,
    entry_wrapper,
    /// A local function binding promoted to a procedure of its own; the
    /// ordinal is its lambda's source expression.
    promoted_local,
};

/// Public `NestedProcSiteKey` declaration.
pub const NestedProcSiteKey = struct {
    owner_template: ProcedureTemplateRef,
    site: NestedProcSiteId,
};

/// An optional `NestedProcSiteKey` at its own size.
pub const OptionalNestedProcSiteKey = collections.OptionalStruct(NestedProcSiteKey, "site");

/// Public `ProcBaseKey` declaration.
pub const ProcBaseKey = struct {
    module_name: ModuleNameId,
    export_name: collections.OptionalId(ExportNameId),
    kind: ProcBaseKind,
    ordinal: u32,
    /// Source definition ordinal within the checked CIR module, when this
    /// procedure originates from a source definition.
    source_def_idx: collections.OptionalU32 = .none,
    /// Explicit nested source site for local functions, closures, and desugared
    /// nested procedures. Absent for ordinary top-level source procedures.
    nested_proc_site: OptionalNestedProcSiteKey = .none,
    /// Owning mono specialization for lifted local procedures. This is part of
    /// procedure identity because the same nested source site can be lifted from
    /// different monomorphic owner instantiations.
    owner_mono_specialization: ?MonoSpecializationKey = null,
};

comptime {
    std.debug.assert(@sizeOf(ProcBaseKey) == 140);
}

/// Public `NominalTypeKey` declaration.
///
/// Identifies a nominal type by (declaring module's deep content identity,
/// declaring statement). One statement declares exactly one type, and
/// statement indices are stable across artifacts because equal content
/// identities imply byte-identical module source, so the pair determines the
/// type. Neither the type's name nor any module name text participates: the
/// declared name is display metadata carried on the checked nominal payload
/// and declaration root. Renaming a type changes its module's source, and so
/// its content identity, which is the only way a rename changes identity; two
/// block-local declarations that share one name (e.g. two `Local :=` decls in
/// different blocks) are distinct by statement.
pub const NominalTypeKey = struct {
    module: ModuleIdentityId,
    source_decl: u32,
};

/// Public `CanonicalNameStore` declaration.
pub const CanonicalNameStore = struct {
    /// Allocator for interner inserts and for copies of borrowed lists. Not
    /// serialized; a loaded store carries the load allocator.
    allocator: Allocator,
    // Each name-kind is a relocatable, serial-id interner (transform C). Default
    // `.{}` is a valid empty interner that lazily initializes on first insert.
    module_names: NameInterner = .{},
    /// 32-byte deep module content identities (see `base.module_identity`),
    /// interned like names: dense ids, deduplicated, relocatable. The map
    /// compares full 256-bit values on insert, so a hash collision is
    /// detected (distinct entries), never silently merged.
    module_identities: NameInterner = .{},
    type_names: NameInterner = .{},
    method_names: NameInterner = .{},
    record_field_labels: NameInterner = .{},
    /// The labels that another field of the same record row shadows, in
    /// ascending label order. Only Monotype makes them. NOT serialized: a
    /// checked row has none.
    shadowed_record_fields: SafeList(ShadowedLabel) = .{},
    tag_labels: NameInterner = .{},
    record_field_text_rank: ?*base.TextRankCache = null,
    tag_text_rank: ?*base.TextRankCache = null,
    export_names: NameInterner = .{},
    external_symbol_names: NameInterner = .{},
    /// Serial id -> structured proc-base key. Relocatable (POD elements).
    proc_bases: SafeList(ProcBaseKey) = .{},
    /// Dedup index over `proc_bases`, hashed by each key's encoding
    /// (`internProcBase`). Stored with the store, so a loaded store interns
    /// new proc bases against the ones it loaded.
    proc_base_index: collections.HashedProbeTable = .{},
    /// Scratch buffer for proc-base key encoding and shadowed label text. NOT
    /// serialized.
    scratch_key: std.ArrayList(u8) = .empty,
    /// Query-only facade; its owner retains every allocation and must remain
    /// alive and unmodified until all borrowed readers have finished.
    borrowed_read_only: bool = false,
    /// Set on a store whose captured prefixes another thread reads in place
    /// (see `PrefixView`): growth of interned text, ranges, and proc bases
    /// keeps each superseded backing alive here instead of moving or freeing it.
    superseded: ?*collections.SupersededBackings = null,

    /// Scratch and process-local fields excluded from serialization: empty on
    /// a loaded store, so the mixin's `deserialize` resets them. Declared so a
    /// *data* field accidentally omitted from `Serialized` is a compile error.
    pub const serde_transient_fields = [_][]const u8{ "shadowed_record_fields", "scratch_key", "record_field_text_rank", "tag_text_rank", "borrowed_read_only", "superseded" };

    pub fn init(allocator: Allocator) CanonicalNameStore {
        return .{
            .allocator = allocator,
            .scratch_key = .empty,
        };
    }

    /// Copy all serial identities into an independently owned interning store.
    pub fn clone(self: *const CanonicalNameStore, allocator: Allocator) Allocator.Error!CanonicalNameStore {
        var result = CanonicalNameStore.init(allocator);
        errdefer result.deinit();
        inline for (.{ "module_names", "module_identities", "type_names", "method_names", "record_field_labels", "tag_labels", "export_names", "external_symbol_names" }) |field| {
            const source = &@field(self, field);
            const destination = &@field(result, field);
            destination.* = try source.clone(allocator);
        }
        result.shadowed_record_fields = try self.shadowed_record_fields.clone(allocator);
        result.proc_bases = try self.proc_bases.clone(allocator);
        result.proc_base_index = .{ .cells = try self.proc_base_index.cells.clone(allocator), .len = self.proc_base_index.len };
        return result;
    }

    /// Publish the exact label-rank generation before concurrent query-only
    /// borrows. Failed preparation leaves valid, owned cache state for retry.
    pub fn prepareForReadSharing(self: *CanonicalNameStore) Allocator.Error!void {
        self.assertMutable();
        if (self.record_field_text_rank == null) self.record_field_text_rank = try base.TextRankCache.create(self.allocator);
        if (self.tag_text_rank == null) self.tag_text_rank = try base.TextRankCache.create(self.allocator);
        _ = try labelTextRanks(&self.record_field_labels, self.record_field_text_rank.?);
        _ = try labelTextRanks(&self.tag_labels, self.tag_text_rank.?);
    }

    /// Allocation-free facade over immutable serial names and prepared ranks.
    pub fn borrowReadOnly(self: *const CanonicalNameStore, allocator: Allocator) CanonicalNameStore {
        _ = self.preparedRecordFieldRanks();
        _ = self.preparedTagRanks();
        var result = self.*;
        result.allocator = allocator;
        result.borrowed_read_only = true;
        result.scratch_key = .empty;
        return result;
    }

    fn assertMutable(self: *const CanonicalNameStore) void {
        if (self.borrowed_read_only) base.invariant("{s}", .{"borrowed canonical name store cannot be mutated"});
    }

    fn preparedRecordFieldRanks(self: *const CanonicalNameStore) []const u32 {
        const cache = self.record_field_text_rank orelse base.invariant("{s}", .{"canonical record field ranks not prepared for sharing"});
        return cache.current(self.record_field_labels.count()) orelse base.invariant("{s}", .{"borrowed canonical record field rank cache miss"});
    }

    fn preparedTagRanks(self: *const CanonicalNameStore) []const u32 {
        const cache = self.tag_text_rank orelse base.invariant("{s}", .{"canonical tag ranks not prepared for sharing"});
        return cache.current(self.tag_labels.count()) orelse base.invariant("{s}", .{"borrowed canonical tag rank cache miss"});
    }

    pub fn deinit(self: *CanonicalNameStore) void {
        if (self.borrowed_read_only) {
            self.* = CanonicalNameStore.init(self.allocator);
            return;
        }
        if (self.record_field_text_rank) |cache| cache.destroy();
        if (self.tag_text_rank) |cache| cache.destroy();
        // A loaded store's interners and `proc_bases` borrow the relocated
        // buffer, and a borrowed list frees nothing.
        self.module_names.deinit(self.allocator);
        self.module_identities.deinit(self.allocator);
        self.type_names.deinit(self.allocator);
        self.method_names.deinit(self.allocator);
        self.record_field_labels.deinit(self.allocator);
        self.shadowed_record_fields.deinit(self.allocator);
        self.tag_labels.deinit(self.allocator);
        self.export_names.deinit(self.allocator);
        self.external_symbol_names.deinit(self.allocator);
        self.proc_bases.deinit(self.allocator);
        self.proc_base_index.deinit(self.allocator);
        self.scratch_key.deinit(self.allocator);
        self.* = CanonicalNameStore.init(self.allocator);
    }

    /// Immutable append boundary for every canonical-id backing array.
    pub const EpochBoundary = struct {
        module_names: NameInterner.EpochBoundary,
        module_identities: NameInterner.EpochBoundary,
        type_names: NameInterner.EpochBoundary,
        method_names: NameInterner.EpochBoundary,
        record_field_labels: NameInterner.EpochBoundary,
        tag_labels: NameInterner.EpochBoundary,
        export_names: NameInterner.EpochBoundary,
        external_symbol_names: NameInterner.EpochBoundary,
        proc_bases: u32,
    };

    pub fn epochBoundary(self: *const CanonicalNameStore) EpochBoundary {
        return .{
            .module_names = self.module_names.epochBoundary(),
            .module_identities = self.module_identities.epochBoundary(),
            .type_names = self.type_names.epochBoundary(),
            .method_names = self.method_names.epochBoundary(),
            .record_field_labels = self.record_field_labels.epochBoundary(),
            .tag_labels = self.tag_labels.epochBoundary(),
            .export_names = self.export_names.epochBoundary(),
            .external_symbol_names = self.external_symbol_names.epochBoundary(),
            .proc_bases = @intCast(self.proc_bases.items().len),
        };
    }

    /// The interned names of one text domain below a captured boundary.
    pub const InternerPrefix = struct {
        bytes: []const u8,
        ends: []const u32,

        pub const empty: InternerPrefix = .{ .bytes = &.{}, .ends = &.{} };

        fn capture(interner: *const NameInterner) InternerPrefix {
            return .{ .bytes = interner.bytes.items(), .ends = interner.ends.items() };
        }

        fn borrow(self: InternerPrefix) NameInterner {
            return .{
                .bytes = .fromBorrowedSlice(@constCast(self.bytes)),
                .ends = .fromBorrowedSlice(@constCast(self.ends)),
            };
        }
    };

    /// Every canonical name below a captured boundary, read in place by
    /// another thread. A store that retains superseded backings never moves
    /// or rewrites these rows, so a view stays valid while its writer interns
    /// past it, until the writer releases the backings it was captured from.
    pub const PrefixView = struct {
        module_names: InternerPrefix,
        module_identities: InternerPrefix,
        type_names: InternerPrefix,
        method_names: InternerPrefix,
        record_field_labels: InternerPrefix,
        shadowed_record_fields: []const ShadowedLabel,
        tag_labels: InternerPrefix,
        export_names: InternerPrefix,
        external_symbol_names: InternerPrefix,
        proc_bases: []const ProcBaseKey,

        pub const empty: PrefixView = .{
            .module_names = .empty,
            .module_identities = .empty,
            .type_names = .empty,
            .method_names = .empty,
            .record_field_labels = .empty,
            .shadowed_record_fields = &.{},
            .tag_labels = .empty,
            .export_names = .empty,
            .external_symbol_names = .empty,
            .proc_bases = &.{},
        };

        pub fn boundary(self: PrefixView) EpochBoundary {
            var result: EpochBoundary = undefined;
            inline for (interner_fields) |field| {
                @field(result, field) = .{ .ids = @intCast(@field(self, field).ends.len), .bytes = @intCast(@field(self, field).bytes.len) };
            }
            result.proc_bases = @intCast(self.proc_bases.len);
            return result;
        }
    };

    const interner_fields = .{ "module_names", "module_identities", "type_names", "method_names", "record_field_labels", "tag_labels", "export_names", "external_symbol_names" };

    pub fn capturePrefix(self: *const CanonicalNameStore) PrefixView {
        var result: PrefixView = undefined;
        inline for (interner_fields) |field| @field(result, field) = InternerPrefix.capture(&@field(self, field));
        result.shadowed_record_fields = self.shadowed_record_fields.items();
        result.proc_bases = self.proc_bases.items();
        return result;
    }

    /// A read-only store over a captured prefix, for text lookups by id. It
    /// owns nothing and is valid exactly as long as the view.
    pub fn borrowPrefix(allocator: Allocator, prefix: PrefixView) CanonicalNameStore {
        var result = CanonicalNameStore.init(allocator);
        inline for (interner_fields) |field| @field(result, field) = @field(prefix, field).borrow();
        result.shadowed_record_fields = .fromBorrowedSlice(@constCast(prefix.shadowed_record_fields));
        result.proc_bases = .fromBorrowedSlice(@constCast(prefix.proc_bases));
        result.borrowed_read_only = true;
        return result;
    }

    /// Relocatable serialized form (scratch and process-local fields excluded).
    pub const Serialized = extern struct {
        module_names: NameInterner.Serialized,
        module_identities: NameInterner.Serialized,
        type_names: NameInterner.Serialized,
        method_names: NameInterner.Serialized,
        record_field_labels: NameInterner.Serialized,
        tag_labels: NameInterner.Serialized,
        export_names: NameInterner.Serialized,
        external_symbol_names: NameInterner.Serialized,
        proc_bases: SafeList(ProcBaseKey).Serialized,
        proc_base_index: collections.HashedProbeTable.Serialized,

        /// Every proc base is indexed. Constant time.
        pub fn validateShape(self: *const Serialized) error{CorruptArtifact}!void {
            if (self.proc_base_index.len != self.proc_bases.len) return error.CorruptArtifact;
        }

        const Serde = artifact_serialize.SliceStoreSerde(CanonicalNameStore, @This());
        pub const serialize = Serde.serialize;
        pub const deserialize = Serde.deserializeWithAllocator;
    };

    /// Insert into one of this store's interners. A store that retains
    /// superseded backings first reserves room for the text and its end offset, so
    /// the insert never moves interned names a prefix view may be reading.
    fn insertName(self: *CanonicalNameStore, interner: *NameInterner, text: []const u8) Allocator.Error!u32 {
        if (self.superseded) |superseded| {
            _ = try superseded.ensureUnusedSafeListCapacity(u8, &interner.bytes, self.allocator, text.len);
            _ = try superseded.ensureUnusedSafeListCapacity(u32, &interner.ends, self.allocator, 1);
        }
        return interner.insert(self.allocator, text);
    }

    pub fn internModuleName(self: *CanonicalNameStore, text: []const u8) Allocator.Error!ModuleNameId {
        self.assertMutable();
        return @fromBackingInt(@intCast(try self.insertName(&self.module_names, text)));
    }

    pub fn internModuleIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!ModuleNameId {
        return self.internModuleName(idents.getText(ident));
    }

    /// Intern a 32-byte deep module content identity, returning its dense id.
    pub fn internModuleIdentity(self: *CanonicalNameStore, hash: *const [32]u8) Allocator.Error!ModuleIdentityId {
        self.assertMutable();
        return @fromBackingInt(@intCast(try self.insertName(&self.module_identities, hash)));
    }

    /// Look up a module content identity without inserting. This is the single
    /// cross-artifact identity resolution operation (rebase): one map probe per
    /// distinct identity, comparing full 256-bit values.
    pub fn lookupModuleIdentity(self: *const CanonicalNameStore, hash: *const [32]u8) ?ModuleIdentityId {
        const id = self.module_identities.lookup(hash) orelse return null;
        return @fromBackingInt(@intCast(id));
    }

    /// The 32-byte content identity for a dense id in this store.
    pub fn moduleIdentityBytes(self: *const CanonicalNameStore, id: ModuleIdentityId) *const [32]u8 {
        const bytes = self.module_identities.getText(@backingInt(id));
        std.debug.assert(bytes.len == 32);
        return @ptrCast(bytes.ptr);
    }

    pub fn internTypeIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!TypeNameId {
        return self.internTypeName(idents.getText(ident));
    }

    pub fn internTypeName(self: *CanonicalNameStore, text: []const u8) Allocator.Error!TypeNameId {
        self.assertMutable();
        return @fromBackingInt(@intCast(try self.insertName(&self.type_names, text)));
    }

    pub fn internMethodIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!MethodNameId {
        return self.internMethodName(idents.getText(ident));
    }

    pub fn internMethodName(self: *CanonicalNameStore, text: []const u8) Allocator.Error!MethodNameId {
        self.assertMutable();
        return @fromBackingInt(@intCast(try self.insertName(&self.method_names, text)));
    }

    pub fn internRecordFieldIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!RecordFieldLabelId {
        return self.internRecordFieldLabel(idents.getText(ident));
    }

    pub fn internRecordFieldLabel(self: *CanonicalNameStore, text: []const u8) Allocator.Error!RecordFieldLabelId {
        self.assertMutable();
        if (self.record_field_text_rank == null) self.record_field_text_rank = try base.TextRankCache.create(self.allocator);
        return @fromBackingInt(@intCast(try self.insertName(&self.record_field_labels, text)));
    }

    /// The label of a record field that `depth` fields further out in its row
    /// also name `label` (design.md "Hidden Row Instances"). `label` itself is
    /// the outermost, at depth 0. Each step inward is a label of its own, whose
    /// text is the text of the label it is shadowed by and a control character,
    /// which no source identifier contains.
    pub fn internShadowedRecordFieldLabel(self: *CanonicalNameStore, label: RecordFieldLabelId, depth: usize) Allocator.Error!RecordFieldLabelId {
        var shadowed = label;
        for (0..depth) |_| shadowed = try self.internLabelShadowedBy(shadowed);
        return shadowed;
    }

    fn internLabelShadowedBy(self: *CanonicalNameStore, outer: RecordFieldLabelId) Allocator.Error!RecordFieldLabelId {
        self.scratch_key.clearRetainingCapacity();
        try self.scratch_key.appendSlice(self.allocator, self.recordFieldLabelText(outer));
        try self.scratch_key.append(self.allocator, 1);
        if (self.superseded) |superseded| {
            _ = try superseded.ensureUnusedSafeListCapacity(ShadowedLabel, &self.shadowed_record_fields, self.allocator, 1);
        } else {
            try self.shadowed_record_fields.ensureUnusedCapacity(self.allocator, 1);
        }
        const count = self.recordFieldLabelCount();
        const label = try self.internRecordFieldLabel(self.scratch_key.items);
        if (@backingInt(label) == count) {
            _ = self.shadowed_record_fields.appendAssumeCapacity(.{ .label = label, .outer = outer });
        } else {
            std.debug.assert(self.labelShadowing(label) == outer);
        }
        return label;
    }

    /// The label one field further out in the row of `label`, or null when
    /// `label` is a field's own.
    fn labelShadowing(self: *const CanonicalNameStore, label: RecordFieldLabelId) ?RecordFieldLabelId {
        const Order = struct {
            fn compare(target: u32, entry: ShadowedLabel) std.math.Order {
                return std.math.order(target, @backingInt(entry.label));
            }
        };
        const entries = self.shadowed_record_fields.items();
        const index = std.sort.binarySearch(ShadowedLabel, entries, @backingInt(label), Order.compare) orelse return null;
        return entries[index].outer;
    }

    /// How many fields further out in its row share the field of `label`.
    pub fn recordFieldLabelDepth(self: *const CanonicalNameStore, label: RecordFieldLabelId) usize {
        var depth: usize = 0;
        var outer = self.labelShadowing(label);
        while (outer) |next| : (depth += 1) outer = self.labelShadowing(next);
        return depth;
    }

    /// The label `depth` fields nearer the outside of its row than `label`.
    pub fn unshadowedRecordFieldLabel(self: *const CanonicalNameStore, label: RecordFieldLabelId, depth: usize) RecordFieldLabelId {
        var outer = label;
        for (0..depth) |_| outer = self.labelShadowing(outer) orelse base.invariant("{s}", .{"record field label unshadowed past the outside of its row"});
        return outer;
    }

    /// The field's own label, which every occurrence of the field in one row
    /// shadows or is.
    pub fn ownRecordFieldLabel(self: *const CanonicalNameStore, label: RecordFieldLabelId) RecordFieldLabelId {
        var own = label;
        while (self.labelShadowing(own)) |outer| own = outer;
        return own;
    }

    /// Intern another store's label, shadowed here as it is there.
    pub fn copyRecordFieldLabel(self: *CanonicalNameStore, source: *const CanonicalNameStore, label: RecordFieldLabelId) Allocator.Error!RecordFieldLabelId {
        const outer = source.labelShadowing(label) orelse return self.internRecordFieldLabel(source.recordFieldLabelText(label));
        return self.internLabelShadowedBy(try self.copyRecordFieldLabel(source, outer));
    }

    pub fn internTagIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!TagLabelId {
        return self.internTagLabel(idents.getText(ident));
    }

    pub fn internTagLabel(self: *CanonicalNameStore, text: []const u8) Allocator.Error!TagLabelId {
        self.assertMutable();
        if (self.tag_text_rank == null) self.tag_text_rank = try base.TextRankCache.create(self.allocator);
        return @fromBackingInt(@intCast(try self.insertName(&self.tag_labels, text)));
    }

    pub fn internExportIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!ExportNameId {
        return self.internExportName(idents.getText(ident));
    }

    pub fn internExportName(self: *CanonicalNameStore, text: []const u8) Allocator.Error!ExportNameId {
        self.assertMutable();
        return @fromBackingInt(@intCast(try self.insertName(&self.export_names, text)));
    }

    pub fn internExternalSymbolIdent(self: *CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) Allocator.Error!ExternalSymbolNameId {
        return self.internExternalSymbolName(idents.getText(ident));
    }

    pub fn internExternalSymbolName(self: *CanonicalNameStore, text: []const u8) Allocator.Error!ExternalSymbolNameId {
        self.assertMutable();
        return @fromBackingInt(@intCast(try self.insertName(&self.external_symbol_names, text)));
    }

    fn lookupId(comptime Id: type, it: *const NameInterner, text: []const u8) ?Id {
        return if (it.lookup(text)) |id| @as(Id, @fromBackingInt(@intCast(id))) else null;
    }

    pub fn lookupTypeIdent(self: *const CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) ?TypeNameId {
        return lookupId(TypeNameId, &self.type_names, idents.getText(ident));
    }

    pub fn lookupMethodIdent(self: *const CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) ?MethodNameId {
        return lookupId(MethodNameId, &self.method_names, idents.getText(ident));
    }

    pub fn lookupRecordFieldIdent(self: *const CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) ?RecordFieldLabelId {
        return lookupId(RecordFieldLabelId, &self.record_field_labels, idents.getText(ident));
    }

    pub fn lookupTagIdent(self: *const CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) ?TagLabelId {
        return lookupId(TagLabelId, &self.tag_labels, idents.getText(ident));
    }

    pub fn lookupExportIdent(self: *const CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) ?ExportNameId {
        return lookupId(ExportNameId, &self.export_names, idents.getText(ident));
    }

    pub fn lookupExternalSymbolIdent(self: *const CanonicalNameStore, idents: *const Ident.Store, ident: Ident.Idx) ?ExternalSymbolNameId {
        return lookupId(ExternalSymbolNameId, &self.external_symbol_names, idents.getText(ident));
    }

    pub fn lookupModuleName(self: *const CanonicalNameStore, text: []const u8) ?ModuleNameId {
        return lookupId(ModuleNameId, &self.module_names, text);
    }

    pub fn lookupTypeName(self: *const CanonicalNameStore, text: []const u8) ?TypeNameId {
        return lookupId(TypeNameId, &self.type_names, text);
    }

    pub fn lookupMethodName(self: *const CanonicalNameStore, text: []const u8) ?MethodNameId {
        return lookupId(MethodNameId, &self.method_names, text);
    }

    pub fn lookupRecordFieldLabel(self: *const CanonicalNameStore, text: []const u8) ?RecordFieldLabelId {
        return lookupId(RecordFieldLabelId, &self.record_field_labels, text);
    }

    pub fn lookupTagLabel(self: *const CanonicalNameStore, text: []const u8) ?TagLabelId {
        return lookupId(TagLabelId, &self.tag_labels, text);
    }

    pub fn internProcBase(self: *CanonicalNameStore, key: ProcBaseKey) Allocator.Error!ProcBaseKeyRef {
        self.assertMutable();
        self.scratch_key.clearRetainingCapacity();
        try self.scratch_key.print(self.allocator, "proc:{d}:{s}:{?d}:{d}:{?d}|", .{
            @backingInt(key.module_name),
            @tagName(key.kind),
            if (key.export_name.get()) |name| @as(?u32, @backingInt(name)) else null,
            key.ordinal,
            key.source_def_idx.get(),
        });
        try appendOptionalNestedProcSiteKey(&self.scratch_key, key.nested_proc_site.get(), self.allocator);
        try appendOptionalMonoSpecializationKey(&self.scratch_key, key.owner_mono_specialization, self.allocator);

        const hash: u32 = @truncate(std.hash.Wyhash.hash(0, self.scratch_key.items));
        if (self.proc_base_index.find(hash, ProcBaseContext{ .bases = self.proc_bases.items(), .key = key })) |existing| return @fromBackingInt(existing);

        const id: ProcBaseKeyRef = @fromBackingInt(@intCast(@as(u32, @intCast(self.proc_bases.items().len))));
        if (self.superseded) |superseded| _ = try superseded.ensureUnusedSafeListCapacity(ProcBaseKey, &self.proc_bases, self.allocator, 1);
        _ = try self.proc_bases.append(self.allocator, key);
        errdefer _ = self.proc_bases.pop();
        try self.proc_base_index.insertNew(self.allocator, hash, @backingInt(id));
        return id;
    }

    /// Compares a candidate proc-base key with an interned one. The key's
    /// encoding covers every field, so field equality is encoding equality.
    const ProcBaseContext = struct {
        bases: []const ProcBaseKey,
        key: ProcBaseKey,

        pub fn eql(self: ProcBaseContext, entry: u32) bool {
            return std.meta.eql(self.bases[entry], self.key);
        }
    };

    pub fn procBase(self: *const CanonicalNameStore, id: ProcBaseKeyRef) ProcBaseKey {
        return self.proc_bases.items()[@backingInt(id)];
    }

    pub fn exportNameText(self: *const CanonicalNameStore, id: ExportNameId) []const u8 {
        return self.export_names.getText(@backingInt(id));
    }

    pub fn moduleNameText(self: *const CanonicalNameStore, id: ModuleNameId) []const u8 {
        return self.module_names.getText(@backingInt(id));
    }

    pub fn typeNameText(self: *const CanonicalNameStore, id: TypeNameId) []const u8 {
        return self.type_names.getText(@backingInt(id));
    }

    pub fn methodNameText(self: *const CanonicalNameStore, id: MethodNameId) []const u8 {
        return self.method_names.getText(@backingInt(id));
    }

    /// Prepare transient lexicographic ranks for this label generation.
    pub fn recordFieldLabelTextRanks(self: *const CanonicalNameStore, scratch: *base.TextRankCache) Allocator.Error![]const u32 {
        if (self.borrowed_read_only) return self.preparedRecordFieldRanks();
        return labelTextRanks(&self.record_field_labels, self.record_field_text_rank orelse scratch);
    }

    pub fn recordFieldLabelTextRank(self: *const CanonicalNameStore, id: RecordFieldLabelId) u32 {
        return self.record_field_text_rank.?.current(self.record_field_labels.count()).?[@backingInt(id)];
    }

    pub fn recordFieldLabelText(self: *const CanonicalNameStore, id: RecordFieldLabelId) []const u8 {
        return self.record_field_labels.getText(@backingInt(id));
    }

    /// Whether a record field label id has interned text. Real compilation
    /// always interns every label; minimal test fixtures may reference label
    /// ids without registering their text.
    pub fn recordFieldLabelTextInterned(self: *const CanonicalNameStore, id: RecordFieldLabelId) bool {
        return @backingInt(id) < self.record_field_labels.count();
    }

    pub fn recordFieldLabelCount(self: *const CanonicalNameStore) u32 {
        return self.record_field_labels.count();
    }

    /// Compare two record field label ids by their canonical text.
    pub fn recordFieldLabelTextEql(self: *const CanonicalNameStore, a: RecordFieldLabelId, b: RecordFieldLabelId) bool {
        std.debug.assert(@backingInt(a) < self.record_field_labels.count());
        std.debug.assert(@backingInt(b) < self.record_field_labels.count());
        return a == b;
    }

    /// Order record field labels by their canonical text.
    pub fn recordFieldLabelTextLessThan(self: *const CanonicalNameStore, a: RecordFieldLabelId, b: RecordFieldLabelId) bool {
        if (self.record_field_text_rank) |cache| {
            if (cache.current(self.record_field_labels.count())) |ranks| return ranks[@backingInt(a)] < ranks[@backingInt(b)];
        }
        return Ident.textLessThan(self.recordFieldLabelText(a), self.recordFieldLabelText(b));
    }

    /// Prepare transient lexicographic ranks for this label generation.
    pub fn tagLabelTextRanks(self: *const CanonicalNameStore, scratch: *base.TextRankCache) Allocator.Error![]const u32 {
        if (self.borrowed_read_only) return self.preparedTagRanks();
        return labelTextRanks(&self.tag_labels, self.tag_text_rank orelse scratch);
    }

    pub fn tagLabelTextRank(self: *const CanonicalNameStore, id: TagLabelId) u32 {
        return self.tag_text_rank.?.current(self.tag_labels.count()).?[@backingInt(id)];
    }

    pub fn tagLabelText(self: *const CanonicalNameStore, id: TagLabelId) []const u8 {
        return self.tag_labels.getText(@backingInt(id));
    }

    pub fn tagLabelCount(self: *const CanonicalNameStore) u32 {
        return self.tag_labels.count();
    }

    /// Compare two tag label ids by their canonical text.
    pub fn tagLabelTextEql(self: *const CanonicalNameStore, a: TagLabelId, b: TagLabelId) bool {
        std.debug.assert(@backingInt(a) < self.tag_labels.count());
        std.debug.assert(@backingInt(b) < self.tag_labels.count());
        return a == b;
    }

    /// Order tag labels by their canonical text.
    pub fn tagLabelTextLessThan(self: *const CanonicalNameStore, a: TagLabelId, b: TagLabelId) bool {
        if (self.tag_text_rank) |cache| {
            if (cache.current(self.tag_labels.count())) |ranks| return ranks[@backingInt(a)] < ranks[@backingInt(b)];
        }
        return Ident.textLessThan(self.tagLabelText(a), self.tagLabelText(b));
    }

    pub fn externalSymbolNameText(self: *const CanonicalNameStore, id: ExternalSymbolNameId) []const u8 {
        return self.external_symbol_names.getText(@backingInt(id));
    }
};

/// Cumulative, store-qualified translation for dense canonical-name ids.
///
/// Type and syntax transfer can share this object so a source name is interned
/// in the destination once even when it appears in both representations. Name
/// interning is monotonic: an allocation failure may leave destination text
/// interned, while the corresponding id mapping is added only after it succeeds.
/// Procedure-base refs remain coordinator identities rather than body-local names.
pub const NameRelocation = struct {
    source: *const CanonicalNameStore,
    destination: *CanonicalNameStore,
    module_names: collections.DenseMap(ModuleNameId, ModuleNameId),
    module_identities: collections.DenseMap(ModuleIdentityId, ModuleIdentityId),
    type_names: collections.DenseMap(TypeNameId, TypeNameId),
    method_names: collections.DenseMap(MethodNameId, MethodNameId),
    record_field_labels: collections.DenseMap(RecordFieldLabelId, RecordFieldLabelId),
    tag_labels: collections.DenseMap(TagLabelId, TagLabelId),
    export_names: collections.DenseMap(ExportNameId, ExportNameId),
    external_symbol_names: collections.DenseMap(ExternalSymbolNameId, ExternalSymbolNameId),

    pub fn init(
        allocator: Allocator,
        source: *const CanonicalNameStore,
        destination: *CanonicalNameStore,
    ) NameRelocation {
        return .{
            .source = source,
            .destination = destination,
            .module_names = collections.DenseMap(ModuleNameId, ModuleNameId).init(allocator),
            .module_identities = collections.DenseMap(ModuleIdentityId, ModuleIdentityId).init(allocator),
            .type_names = collections.DenseMap(TypeNameId, TypeNameId).init(allocator),
            .method_names = collections.DenseMap(MethodNameId, MethodNameId).init(allocator),
            .record_field_labels = collections.DenseMap(RecordFieldLabelId, RecordFieldLabelId).init(allocator),
            .tag_labels = collections.DenseMap(TagLabelId, TagLabelId).init(allocator),
            .export_names = collections.DenseMap(ExportNameId, ExportNameId).init(allocator),
            .external_symbol_names = collections.DenseMap(ExternalSymbolNameId, ExternalSymbolNameId).init(allocator),
        };
    }

    pub fn deinit(self: *NameRelocation) void {
        self.external_symbol_names.deinit();
        self.export_names.deinit();
        self.tag_labels.deinit();
        self.record_field_labels.deinit();
        self.method_names.deinit();
        self.type_names.deinit();
        self.module_identities.deinit();
        self.module_names.deinit();
        self.* = undefined;
    }

    pub fn mappedCount(self: *const NameRelocation) usize {
        return self.module_names.count() +
            self.module_identities.count() +
            self.type_names.count() +
            self.method_names.count() +
            self.record_field_labels.count() +
            self.tag_labels.count() +
            self.export_names.count() +
            self.external_symbol_names.count();
    }

    fn requireSource(self: *const NameRelocation, source: *const CanonicalNameStore) void {
        if (source != self.source) {
            base.invariant("{s}", .{"canonical name relocation used with an unrelated source store"});
        }
    }

    fn relocateText(
        self: *NameRelocation,
        comptime Id: type,
        source: *const CanonicalNameStore,
        id: Id,
        map: *collections.DenseMap(Id, Id),
    ) Allocator.Error!Id {
        self.requireSource(source);
        if (source == self.destination) return id;
        if (map.get(id)) |mapped| return mapped;

        const mapped: Id = if (Id == ModuleNameId)
            try self.destination.internModuleName(source.moduleNameText(id))
        else if (Id == TypeNameId)
            try self.destination.internTypeName(source.typeNameText(id))
        else if (Id == MethodNameId)
            try self.destination.internMethodName(source.methodNameText(id))
        else if (Id == RecordFieldLabelId)
            try self.destination.copyRecordFieldLabel(source, id)
        else if (Id == TagLabelId)
            try self.destination.internTagLabel(source.tagLabelText(id))
        else if (Id == ExportNameId)
            try self.destination.internExportName(source.exportNameText(id))
        else if (Id == ExternalSymbolNameId)
            try self.destination.internExternalSymbolName(source.externalSymbolNameText(id))
        else
            @compileError("unsupported canonical text-name relocation domain");

        try map.put(id, mapped);
        return mapped;
    }

    pub fn relocateModuleName(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: ModuleNameId,
    ) Allocator.Error!ModuleNameId {
        return self.relocateText(ModuleNameId, source, id, &self.module_names);
    }

    pub fn relocateModuleIdentity(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: ModuleIdentityId,
    ) Allocator.Error!ModuleIdentityId {
        self.requireSource(source);
        if (source == self.destination) return id;
        if (self.module_identities.get(id)) |mapped| return mapped;
        const mapped = try self.destination.internModuleIdentity(source.moduleIdentityBytes(id));
        try self.module_identities.put(id, mapped);
        return mapped;
    }

    pub fn relocateTypeName(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: TypeNameId,
    ) Allocator.Error!TypeNameId {
        return self.relocateText(TypeNameId, source, id, &self.type_names);
    }

    pub fn relocateMethodName(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: MethodNameId,
    ) Allocator.Error!MethodNameId {
        return self.relocateText(MethodNameId, source, id, &self.method_names);
    }

    pub fn relocateRecordFieldLabel(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: RecordFieldLabelId,
    ) Allocator.Error!RecordFieldLabelId {
        return self.relocateText(RecordFieldLabelId, source, id, &self.record_field_labels);
    }

    pub fn relocateTagLabel(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: TagLabelId,
    ) Allocator.Error!TagLabelId {
        return self.relocateText(TagLabelId, source, id, &self.tag_labels);
    }

    pub fn relocateExportName(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: ExportNameId,
    ) Allocator.Error!ExportNameId {
        return self.relocateText(ExportNameId, source, id, &self.export_names);
    }

    pub fn relocateExternalSymbolName(
        self: *NameRelocation,
        source: *const CanonicalNameStore,
        id: ExternalSymbolNameId,
    ) Allocator.Error!ExternalSymbolNameId {
        return self.relocateText(ExternalSymbolNameId, source, id, &self.external_symbol_names);
    }
};

fn labelTextRanks(interner: *const NameInterner, cache: *base.TextRankCache) Allocator.Error![]const u32 {
    const Context = struct {
        interner: *const NameInterner,
        pub fn text(ctx: @This(), index: u32) []const u8 {
            return ctx.interner.getText(index);
        }
        pub fn next(_: @This(), index: u32, _: []const u8) u32 {
            return index + 1;
        }
    };
    return cache.ensure(0, interner.count(), interner.count(), Context{ .interner = interner });
}

fn appendOptionalNestedProcSiteKey(
    scratch: *std.ArrayList(u8),
    maybe_key: ?NestedProcSiteKey,
    allocator: Allocator,
) Allocator.Error!void {
    if (maybe_key) |key| {
        try scratch.append(allocator, 1);
        try appendProcedureTemplateRef(scratch, key.owner_template, allocator);
        try scratch.print(allocator, "site:{d}|", .{@backingInt(key.site)});
    } else {
        try scratch.append(allocator, 0);
    }
}

fn appendOptionalMonoSpecializationKey(
    scratch: *std.ArrayList(u8),
    maybe_key: ?MonoSpecializationKey,
    allocator: Allocator,
) Allocator.Error!void {
    if (maybe_key) |key| {
        try scratch.append(allocator, 1);
        try appendMonoSpecializationKey(scratch, key, allocator);
    } else {
        try scratch.append(allocator, 0);
    }
}

fn appendMonoSpecializationKey(
    scratch: *std.ArrayList(u8),
    key: MonoSpecializationKey,
    allocator: Allocator,
) Allocator.Error!void {
    try appendProcedureTemplateRef(scratch, key.template, allocator);
    try scratch.appendSlice(allocator, key.requested_mono_fn_ty.bytes[0..]);
    try scratch.append(allocator, '|');
}

fn appendProcedureTemplateRef(
    scratch: *std.ArrayList(u8),
    ref: ProcedureTemplateRef,
    allocator: Allocator,
) Allocator.Error!void {
    try scratch.print(allocator, "template:{d}:{d}:", .{
        @backingInt(ref.proc_base),
        @backingInt(ref.template),
    });
    try scratch.appendSlice(allocator, ref.artifact.bytes[0..]);
    try scratch.append(allocator, '|');
}

test "canonical names read sharing borrows names and prepared ranks without allocation" {
    var names = CanonicalNameStore.init(std.testing.allocator);
    defer names.deinit();
    const module = try names.internModuleName("Module");
    const identity = try names.internModuleIdentity(&(@as([32]u8, @splat(23))));
    const type_name = try names.internTypeName("Type");
    const method = try names.internMethodName("method");
    const export_name = try names.internExportName("main");
    const symbol = try names.internExternalSymbolName("roc_main");
    const field_z = try names.internRecordFieldLabel("z");
    const field_a = try names.internRecordFieldLabel("a");
    const tag_z = try names.internTagLabel("Z");
    const tag_a = try names.internTagLabel("A");
    const proc = try names.internProcBase(.{
        .module_name = module,
        .export_name = .some(export_name),
        .kind = .checked_source,
        .ordinal = 7,
    });
    for (0..4096) |index| {
        var buffer: [32]u8 = undefined;
        _ = try names.internTypeName(try std.fmt.bufPrint(&buffer, "Unrelated{d}", .{index}));
    }
    try names.prepareForReadSharing();
    const before = names.epochBoundary();
    const field_ranks = names.preparedRecordFieldRanks();
    const tag_ranks = names.preparedTagRanks();
    var failing = std.testing.FailingAllocator.init(std.testing.allocator, .{ .fail_index = 0 });
    var scratch = base.TextRankCache.init(failing.allocator());
    defer scratch.deinit();
    {
        var borrowed = names.borrowReadOnly(failing.allocator());
        defer borrowed.deinit();
        try std.testing.expectEqual(names.typeNameText(type_name).ptr, borrowed.typeNameText(type_name).ptr);
        try std.testing.expectEqualStrings("Module", borrowed.moduleNameText(module));
        try std.testing.expectEqual(identity, borrowed.lookupModuleIdentity(&(@as([32]u8, @splat(23)))).?);
        try std.testing.expectEqualSlices(u8, &(@as([32]u8, @splat(23))), borrowed.moduleIdentityBytes(identity));
        try std.testing.expectEqualStrings("Type", borrowed.typeNameText(type_name));
        try std.testing.expectEqualStrings("method", borrowed.methodNameText(method));
        try std.testing.expectEqualStrings("main", borrowed.exportNameText(export_name));
        try std.testing.expectEqualStrings("roc_main", borrowed.externalSymbolNameText(symbol));
        try std.testing.expectEqualDeep(names.procBase(proc), borrowed.procBase(proc));
        try std.testing.expectEqual(type_name, borrowed.lookupTypeName("Type").?);
        try std.testing.expectEqual(field_ranks.ptr, (try borrowed.recordFieldLabelTextRanks(&scratch)).ptr);
        try std.testing.expectEqual(tag_ranks.ptr, (try borrowed.tagLabelTextRanks(&scratch)).ptr);
        try std.testing.expectEqual(@as(u32, 0), borrowed.recordFieldLabelTextRank(field_a));
        try std.testing.expectEqual(@as(u32, 0), borrowed.tagLabelTextRank(tag_a));
        try std.testing.expect(borrowed.recordFieldLabelTextLessThan(field_a, field_z));
        try std.testing.expect(borrowed.tagLabelTextLessThan(tag_a, tag_z));
        var owned = try borrowed.clone(std.testing.allocator);
        defer owned.deinit();
        try std.testing.expect(!owned.borrowed_read_only);
        _ = try owned.internTypeName("OwnedOnly");
        try std.testing.expect(names.lookupTypeName("OwnedOnly") == null);
    }
    try std.testing.expectEqual(@as(usize, 0), failing.allocations);
    try std.testing.expectEqualDeep(before, names.epochBoundary());
    try std.testing.expectEqualSlices(u32, &.{ 1, 0 }, names.preparedRecordFieldRanks());
    try std.testing.expectEqualSlices(u32, &.{ 1, 0 }, names.preparedTagRanks());
    try std.testing.expectEqualStrings("Type", names.typeNameText(type_name));
    _ = try names.internRecordFieldLabel("b");
    try names.prepareForReadSharing();
    try std.testing.expectEqualSlices(u32, &.{ 2, 0, 1 }, names.preparedRecordFieldRanks());
}

test "canonical names read sharing preparation allocation failures clean owned state" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, struct {
        fn run(allocator: Allocator) (Allocator.Error || error{TestExpectedEqual})!void {
            var names = CanonicalNameStore.init(allocator);
            defer names.deinit();
            _ = try names.internRecordFieldLabel("field");
            _ = try names.internTagLabel("Tag");
            try names.prepareForReadSharing();
            var borrowed = names.borrowReadOnly(allocator);
            defer borrowed.deinit();
            try std.testing.expectEqualSlices(u32, &.{0}, borrowed.preparedRecordFieldRanks());
            try std.testing.expectEqualSlices(u32, &.{0}, borrowed.preparedTagRanks());
        }
    }.run, .{});
}

test "canonical names dedupe by text" {
    var names = CanonicalNameStore.init(std.testing.allocator);
    defer names.deinit();

    const a = try names.internModuleName("Main");
    const b = try names.internModuleName("Main");
    try std.testing.expectEqual(a, b);
}

test "a shadowed record field label keeps the label it is shadowed by in every copy of its store" {
    const allocator = std.testing.allocator;
    var store = CanonicalNameStore.init(allocator);
    defer store.deinit();

    const items = try store.internRecordFieldLabel("items");
    const innermost = try store.internShadowedRecordFieldLabel(items, 2);
    const inner = try store.internShadowedRecordFieldLabel(items, 1);
    const count = try store.internRecordFieldLabel("count");
    try std.testing.expect(inner != items and innermost != inner and innermost != items);
    try std.testing.expectEqual(items, try store.internShadowedRecordFieldLabel(items, 0));
    try std.testing.expectEqual(innermost, try store.internShadowedRecordFieldLabel(inner, 1));

    var cloned = try store.clone(allocator);
    defer cloned.deinit();
    const borrowed = CanonicalNameStore.borrowPrefix(allocator, store.capturePrefix());
    for ([_]*const CanonicalNameStore{ &store, &cloned, &borrowed }) |names| {
        try std.testing.expectEqual(@as(usize, 0), names.recordFieldLabelDepth(items));
        try std.testing.expectEqual(@as(usize, 1), names.recordFieldLabelDepth(inner));
        try std.testing.expectEqual(@as(usize, 2), names.recordFieldLabelDepth(innermost));
        try std.testing.expectEqual(inner, names.unshadowedRecordFieldLabel(innermost, 1));
        try std.testing.expectEqual(items, names.ownRecordFieldLabel(innermost));
        try std.testing.expectEqual(count, names.ownRecordFieldLabel(count));
    }

    var destination = CanonicalNameStore.init(allocator);
    defer destination.deinit();
    _ = try destination.internRecordFieldLabel("other");
    var relocation = NameRelocation.init(allocator, &store, &destination);
    defer relocation.deinit();
    const moved = try relocation.relocateRecordFieldLabel(&store, innermost);
    try std.testing.expectEqual(@as(usize, 2), destination.recordFieldLabelDepth(moved));
    try std.testing.expectEqual(destination.lookupRecordFieldLabel("items").?, destination.ownRecordFieldLabel(moved));
    try std.testing.expectEqual(destination.unshadowedRecordFieldLabel(moved, 1), try relocation.relocateRecordFieldLabel(&store, inner));
}

test "canonical name relocation qualifies every text domain by owning stores" {
    const allocator = std.testing.allocator;
    var source = CanonicalNameStore.init(allocator);
    defer source.deinit();
    var destination = CanonicalNameStore.init(allocator);
    defer destination.deinit();

    _ = try destination.internModuleName("Unrelated");
    _ = try destination.internModuleIdentity(&(@as([32]u8, @splat(0xFF))));
    _ = try destination.internTypeName("Unrelated");
    _ = try destination.internMethodName("unrelated");
    _ = try destination.internRecordFieldLabel("unrelated");
    _ = try destination.internTagLabel("Unrelated");
    _ = try destination.internExportName("unrelated!");
    _ = try destination.internExternalSymbolName("unrelated_external");

    const module_name = try source.internModuleName("Main");
    const module_identity = try source.internModuleIdentity(&(@as([32]u8, @splat(0xAB))));
    const type_name = try source.internTypeName("Model");
    const method_name = try source.internMethodName("render");
    const field_name = try source.internRecordFieldLabel("value");
    const tag_name = try source.internTagLabel("Value");
    const export_name = try source.internExportName("main!");
    const external_name = try source.internExternalSymbolName("roc_main");

    var relocation = NameRelocation.init(allocator, &source, &destination);
    defer relocation.deinit();

    const relocated_module_name = try relocation.relocateModuleName(&source, module_name);
    const relocated_module_identity = try relocation.relocateModuleIdentity(&source, module_identity);
    const relocated_type_name = try relocation.relocateTypeName(&source, type_name);
    const relocated_method_name = try relocation.relocateMethodName(&source, method_name);
    const relocated_field_name = try relocation.relocateRecordFieldLabel(&source, field_name);
    const relocated_tag_name = try relocation.relocateTagLabel(&source, tag_name);
    const relocated_export_name = try relocation.relocateExportName(&source, export_name);
    const relocated_external_name = try relocation.relocateExternalSymbolName(&source, external_name);

    try std.testing.expect(module_name != relocated_module_name);
    try std.testing.expect(module_identity != relocated_module_identity);
    try std.testing.expect(type_name != relocated_type_name);
    try std.testing.expect(method_name != relocated_method_name);
    try std.testing.expect(field_name != relocated_field_name);
    try std.testing.expect(tag_name != relocated_tag_name);
    try std.testing.expect(export_name != relocated_export_name);
    try std.testing.expect(external_name != relocated_external_name);
    try std.testing.expectEqualStrings("Main", destination.moduleNameText(relocated_module_name));
    try std.testing.expectEqualSlices(u8, source.moduleIdentityBytes(module_identity), destination.moduleIdentityBytes(relocated_module_identity));
    try std.testing.expectEqualStrings("Model", destination.typeNameText(relocated_type_name));
    try std.testing.expectEqualStrings("render", destination.methodNameText(relocated_method_name));
    try std.testing.expectEqualStrings("value", destination.recordFieldLabelText(relocated_field_name));
    try std.testing.expectEqualStrings("Value", destination.tagLabelText(relocated_tag_name));
    try std.testing.expectEqualStrings("main!", destination.exportNameText(relocated_export_name));
    try std.testing.expectEqualStrings("roc_main", destination.externalSymbolNameText(relocated_external_name));
    try std.testing.expectEqual(@as(usize, 8), relocation.mappedCount());

    try std.testing.expectEqual(relocated_field_name, try relocation.relocateRecordFieldLabel(&source, field_name));
    try std.testing.expectEqual(@as(usize, 8), relocation.mappedCount());

    var shared = NameRelocation.init(allocator, &source, &source);
    defer shared.deinit();
    try std.testing.expectEqual(tag_name, try shared.relocateTagLabel(&source, tag_name));
    try std.testing.expectEqual(@as(usize, 0), shared.mappedCount());
}

test "canonical name prefix views stay readable while their store grows" {
    const allocator = std.testing.allocator;
    var superseded: collections.SupersededBackings = .{};
    defer superseded.deinit(allocator);
    var source = CanonicalNameStore.init(allocator);
    defer source.deinit();
    source.superseded = &superseded;
    const empty = source.capturePrefix();
    try std.testing.expectEqual(@as(usize, 0), empty.proc_bases.len);

    const module_name = try source.internModuleName("Main");
    const module_identity = try source.internModuleIdentity(&(@as([32]u8, @splat(0xAB))));
    const type_name = try source.internTypeName("Model");
    const method_name = try source.internMethodName("render");
    const field_name = try source.internRecordFieldLabel("value");
    const tag_name = try source.internTagLabel("Value");
    const export_name = try source.internExportName("main!");
    const external_name = try source.internExternalSymbolName("roc_main");
    const proc_base = try source.internProcBase(.{
        .module_name = module_name,
        .export_name = .some(export_name),
        .kind = .checked_source,
        .ordinal = 7,
    });
    const first = source.capturePrefix();
    try std.testing.expect(std.meta.eql(first.boundary(), source.epochBoundary()));

    // Force every interner a view reads to grow after capture.
    superseded.generation = 1;
    var index: usize = 0;
    while (index < 256) : (index += 1) {
        var buffer: [32]u8 = undefined;
        const text = try std.fmt.bufPrint(&buffer, "growth_{d}", .{index});
        _ = try source.internRecordFieldLabel(text);
        _ = try source.internTagLabel(text);
    }
    try std.testing.expect(superseded.count() != 0);

    var view = CanonicalNameStore.borrowPrefix(allocator, first);
    defer view.deinit();
    try std.testing.expectEqualStrings("Main", view.moduleNameText(module_name));
    try std.testing.expectEqualSlices(u8, &(@as([32]u8, @splat(0xAB))), view.moduleIdentityBytes(module_identity));
    try std.testing.expectEqualStrings("Model", view.typeNameText(type_name));
    try std.testing.expectEqualStrings("render", view.methodNameText(method_name));
    try std.testing.expectEqualStrings("value", view.recordFieldLabelText(field_name));
    try std.testing.expectEqualStrings("Value", view.tagLabelText(tag_name));
    try std.testing.expectEqualStrings("main!", view.exportNameText(export_name));
    try std.testing.expectEqualStrings("roc_main", view.externalSymbolNameText(external_name));
    try std.testing.expectEqual(module_name, view.procBase(proc_base).module_name);
    try std.testing.expectEqual(export_name, view.procBase(proc_base).export_name.get().?);
}

test "proc base identity includes nested owner mono specialization" {
    var names = CanonicalNameStore.init(std.testing.allocator);
    defer names.deinit();

    const module_name = try names.internModuleName("Main");
    const owner_base = try names.internProcBase(.{
        .module_name = module_name,
        .export_name = .none,
        .kind = .checked_source,
        .ordinal = 1,
        .source_def_idx = .some(1),
    });
    const first_template_index: u32 = 0;
    const owner_template = ProcedureTemplateRef{
        .artifact = .{ .bytes = @as([32]u8, @splat(1)) },
        .proc_base = owner_base,
        .template = @fromBackingInt(@intCast(first_template_index)),
    };

    var i64_key = CanonicalTypeKey{};
    i64_key.bytes[0] = 1;
    var str_key = CanonicalTypeKey{};
    str_key.bytes[0] = 2;

    const first_site_index: u32 = 0;
    const nested_site = NestedProcSiteKey{
        .owner_template = owner_template,
        .site = @fromBackingInt(@intCast(first_site_index)),
    };
    const lifted_i64 = try names.internProcBase(.{
        .module_name = module_name,
        .export_name = .none,
        .kind = .checked_source,
        .ordinal = 2,
        .nested_proc_site = .some(nested_site),
        .owner_mono_specialization = .{
            .template = owner_template,
            .requested_mono_fn_ty = i64_key,
        },
    });
    const lifted_str = try names.internProcBase(.{
        .module_name = module_name,
        .export_name = .none,
        .kind = .checked_source,
        .ordinal = 2,
        .nested_proc_site = .some(nested_site),
        .owner_mono_specialization = .{
            .template = owner_template,
            .requested_mono_fn_ty = str_key,
        },
    });

    try std.testing.expect(lifted_i64 != lifted_str);
}

test "CanonicalNameStore: serialize/deserialize round-trip preserves names, ids, and proc bases" {
    const gpa = std.testing.allocator;
    var store = CanonicalNameStore.init(gpa);
    defer store.deinit();

    const m = try store.internModuleName("Builtin");
    const t_list = try store.internTypeName("List");
    const t_dict = try store.internTypeName("Dict");
    const meth = try store.internMethodName("map");
    const exp = try store.internExportName("main!");
    const tag = try store.internTagLabel("Ok");
    const field = try store.internRecordFieldLabel("x");

    const pb = try store.internProcBase(.{
        .module_name = m,
        .export_name = .some(exp),
        .kind = .checked_source,
        .ordinal = 7,
    });
    // dedup returns the same ref
    try std.testing.expectEqual(pb, try store.internProcBase(.{
        .module_name = m,
        .export_name = .some(exp),
        .kind = .checked_source,
        .ordinal = 7,
    }));

    // Serialize via CompactWriter into a 16-byte-aligned buffer, then deserialize.
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const aa = arena.allocator();
    var writer = collections.CompactWriter.init();
    const hdr = try writer.appendAlloc(aa, CanonicalNameStore.Serialized);
    try hdr.serialize(&store, aa, &writer);

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);

    const ser: *const CanonicalNameStore.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var loaded = ser.deserialize(@intFromPtr(buffer.ptr), gpa);
    defer loaded.deinit();
    try std.testing.expect(!loaded.borrowed_read_only);
    try loaded.prepareForReadSharing();
    {
        var borrowed = loaded.borrowReadOnly(gpa);
        defer borrowed.deinit();
        try std.testing.expect(borrowed.borrowed_read_only);
        try std.testing.expectEqualStrings("List", borrowed.typeNameText(t_list));
        try std.testing.expectEqual(@as(u32, 0), borrowed.recordFieldLabelTextRank(field));
    }

    // id -> text resolves against the relocated buffer
    try std.testing.expectEqualStrings("Builtin", loaded.moduleNameText(m));
    try std.testing.expectEqualStrings("List", loaded.typeNameText(t_list));
    try std.testing.expectEqualStrings("Dict", loaded.typeNameText(t_dict));
    try std.testing.expectEqualStrings("map", loaded.methodNameText(meth));
    try std.testing.expectEqualStrings("main!", loaded.exportNameText(exp));
    try std.testing.expectEqualStrings("Ok", loaded.tagLabelText(tag));
    try std.testing.expectEqualStrings("x", loaded.recordFieldLabelText(field));

    // text -> id (frozen lookup, no re-form) returns the same ids
    try std.testing.expectEqual(@as(?TypeNameId, t_list), loaded.lookupTypeName("List"));
    try std.testing.expectEqual(@as(?TypeNameId, t_dict), loaded.lookupTypeName("Dict"));
    try std.testing.expectEqual(@as(?TypeNameId, null), loaded.lookupTypeName("Set"));
    try std.testing.expectEqual(@as(?ModuleNameId, m), loaded.lookupModuleName("Builtin"));

    // proc base resolves by id against the relocated SafeList
    const loaded_pb = loaded.procBase(pb);
    try std.testing.expectEqual(m, loaded_pb.module_name);
    try std.testing.expectEqual(@as(?ExportNameId, exp), loaded_pb.export_name.get());
    try std.testing.expectEqual(@as(u32, 7), loaded_pb.ordinal);

    // The loaded store interns against its stored index: an existing proc
    // base keeps its id and a new one is deduplicated from then on.
    try std.testing.expectEqual(pb, try loaded.internProcBase(.{
        .module_name = m,
        .export_name = .some(exp),
        .kind = .checked_source,
        .ordinal = 7,
    }));
    const fresh = try loaded.internProcBase(.{ .module_name = m, .export_name = .some(exp), .kind = .checked_source, .ordinal = 8 });
    try std.testing.expect(fresh != pb);
    try std.testing.expectEqual(fresh, try loaded.internProcBase(.{ .module_name = m, .export_name = .some(exp), .kind = .checked_source, .ordinal = 8 }));
}

test "checked label text ranks preserve byte order and refresh after insertion" {
    var names = CanonicalNameStore.init(std.testing.allocator);
    defer names.deinit();
    var scratch = base.TextRankCache.init(std.testing.allocator);
    defer scratch.deinit();
    const texts = [_][]const u8{ "ab", "a", "é", "z", "あ", "_a", "a!", "\xff" };
    var fields: [texts.len]RecordFieldLabelId = undefined;
    var tags: [texts.len]TagLabelId = undefined;
    for (texts, &fields) |text, *id| id.* = try names.internRecordFieldLabel(text);
    // Deliberately give the two stores different insertion orders.
    for (0..texts.len) |i| tags[texts.len - 1 - i] = try names.internTagLabel(texts[texts.len - 1 - i]);
    _ = try names.recordFieldLabelTextRanks(&scratch);
    _ = try names.tagLabelTextRanks(&scratch);
    for (texts, 0..) |a, i| for (texts, 0..) |b, j| {
        const expected = Ident.textLessThan(a, b);
        try std.testing.expectEqual(expected, names.recordFieldLabelTextRank(fields[i]) < names.recordFieldLabelTextRank(fields[j]));
        try std.testing.expectEqual(expected, names.tagLabelTextRank(tags[i]) < names.tagLabelTextRank(tags[j]));
        try std.testing.expectEqual(expected, names.recordFieldLabelTextLessThan(fields[i], fields[j]));
        try std.testing.expectEqual(expected, names.tagLabelTextLessThan(tags[i], tags[j]));
    };
    const field = try names.internRecordFieldLabel("A");
    const tag = try names.internTagLabel("A");
    try std.testing.expect(names.recordFieldLabelTextLessThan(field, fields[0]));
    try std.testing.expect(names.tagLabelTextLessThan(tag, tags[0]));
    _ = try names.recordFieldLabelTextRanks(&scratch);
    _ = try names.tagLabelTextRanks(&scratch);
    try std.testing.expect(names.recordFieldLabelTextRank(field) < names.recordFieldLabelTextRank(fields[0]));
    try std.testing.expect(names.tagLabelTextRank(tag) < names.tagLabelTextRank(tags[0]));
}
