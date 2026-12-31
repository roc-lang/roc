//! Statement-only Low-level Intermediate Representation (LIR)
//!
//! This is the strongest-form LIR used before code generation.
//! It is explicitly statement-oriented:
//! - no block expressions
//! - no control-flow expressions
//! - no runtime patterns/destructuring
//! - all intermediate results flow through compact local ids
//! - global symbols only appear when materialized into locals
//! - all control flow is represented through `CFStmt`

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const check = @import("check");
const layout = @import("layout");
const hosted = @import("hosted.zig");

const StringLiteral = base.StringLiteral;

/// Capability established by lowering, preserved by artifacts, and consumed
/// mechanically by execution backends (design.md "Runtime Lowering Strategy").
pub const RuntimeContract = enum(u8) { specialized, boxy };

/// Global identifier (opaque 64-bit id).
pub const Symbol = packed struct(u64) {
    id: u64,

    comptime {
        std.debug.assert(@sizeOf(Symbol) == @sizeOf(u64));
        std.debug.assert(@alignOf(Symbol) == @alignOf(u64));
    }

    pub fn fromRaw(id: u64) Symbol {
        return .{ .id = id };
    }

    pub fn raw(self: Symbol) u64 {
        return self.id;
    }

    pub fn eql(a: Symbol, b: Symbol) bool {
        return a.id == b.id;
    }

    pub fn hash(self: Symbol) u64 {
        return self.id;
    }
};

/// Content identity of a lowered procedure: a digest of everything that
/// determines its compiled bytes (see `postcheck/proc_identity.zig`). It is
/// the same in every program that contains the procedure and is what its
/// symbol name is derived from, so separately compiled objects can refer to
/// one another.
pub const ProcIdentity = extern struct {
    bytes: [32]u8,

    /// Hex of the leading 128 bits, for symbol names.
    pub fn symbolHex(self: ProcIdentity) [32]u8 {
        return std.fmt.bytesToHex(self.bytes[0..16].*, .lower);
    }

    /// Bytes that every procedure symbol name begins with.
    pub const symbol_name_prefix = "roc__p";

    /// Length of a procedure symbol name. The identity encoding fixes it: the
    /// prefix plus the hex of the leading 128 bits.
    pub const symbol_name_len = symbol_name_prefix.len + 32;

    /// Write this procedure's object symbol into caller-owned storage.
    ///
    /// Naming a procedure is on the path that registers every procedure with a
    /// backend, so it does no formatting work: the length is known, and the
    /// two pieces are copied into place.
    pub fn writeSymbolName(self: ProcIdentity, buffer: *[symbol_name_len]u8) []u8 {
        @memcpy(buffer[0..symbol_name_prefix.len], symbol_name_prefix);
        buffer[symbol_name_prefix.len..].* = self.symbolHex();
        return buffer;
    }

    /// The object symbol that names this procedure in every program.
    pub fn symbolName(self: ProcIdentity, allocator: std.mem.Allocator) std.mem.Allocator.Error![]u8 {
        const name = try allocator.alloc(u8, symbol_name_len);
        return self.writeSymbolName(name[0..symbol_name_len]);
    }

    /// Identity of a procedure a pass derives from this one: the same role
    /// and key from the same origin yields the same identity.
    pub fn derived(self: ProcIdentity, role: []const u8, key: []const u8) ProcIdentity {
        var builder = self.deriving(role);
        builder.update(key);
        return builder.finish();
    }

    /// The code key (`LirProcSpec.code_key`) of the procedure `self` names,
    /// whose code is derived from that of a procedure with code key
    /// `source_key`: the source's code with the derivation, which `self`
    /// names. Null when the source's identity already names its code.
    pub fn derivedCodeKey(self: ProcIdentity, source_key: ?[32]u8) ?[32]u8 {
        const key = source_key orelse return null;
        return (ProcIdentity{ .bytes = key }).derived("derived-code", &self.bytes).bytes;
    }

    /// Streams the key of a derived identity: `finish` returns `derived(role,
    /// key)` for `key` the concatenation of every `update`.
    pub fn deriving(self: ProcIdentity, role: []const u8) DerivedBuilder {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.proc.derived.v1");
        hasher.update(&self.bytes);
        hasher.update(role);
        return .{ .hasher = hasher };
    }

    pub const DerivedBuilder = struct {
        hasher: base.TypeDigestHasher,

        pub fn update(self: *DerivedBuilder, key_part: []const u8) void {
            self.hasher.update(key_part);
        }

        pub fn finish(self: *DerivedBuilder) ProcIdentity {
            return .{ .bytes = self.hasher.finalResult() };
        }
    };

    /// Identity of the ownership variant of this procedure that a demand
    /// selects (design.md "Mode Specialization"): its parameter modes
    /// (`borrowed_params`, bit i set for a borrowed position i), its return
    /// mode (`ret_mode`, 0 borrowed and 1 owned), the positions it seeds
    /// born-unique, and then each of its outcome rows, through
    /// `OwnershipVariantBuilder.outcome`.
    pub fn ownershipVariant(self: ProcIdentity, borrowed_params: u16, ret_mode: u8, unique_params: u16) OwnershipVariantBuilder {
        var key = self.deriving("arc-variant");
        key.update(std.mem.asBytes(&std.mem.nativeToLittle(u16, borrowed_params)));
        key.update(&[_]u8{ret_mode});
        key.update(std.mem.asBytes(&std.mem.nativeToLittle(u16, unique_params)));
        return .{ .key = key };
    }

    pub const OwnershipVariantBuilder = struct {
        key: DerivedBuilder,

        /// Add one outcome row, in discriminant order.
        pub fn outcome(self: *OwnershipVariantBuilder, discriminant: u32, restituted_params: u16) void {
            self.key.update(std.mem.asBytes(&std.mem.nativeToLittle(u32, discriminant)));
            self.key.update(std.mem.asBytes(&std.mem.nativeToLittle(u16, restituted_params)));
        }

        pub fn finish(self: *OwnershipVariantBuilder) ProcIdentity {
            return self.key.finish();
        }
    };

    /// Identity of a procedure that exists only within one program and is
    /// never an object-cache entry. `raw` is the program-local symbol.
    pub fn programLocal(role: []const u8, raw: u64) ProcIdentity {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.proc.program-local.v1");
        hasher.update(role);
        hasher.update(std.mem.asBytes(&raw));
        return .{ .bytes = hasher.finalResult() };
    }

    /// Identity for procedures built directly by unit tests.
    pub fn forTest(ordinal: u32) ProcIdentity {
        return programLocal("test", ordinal);
    }
};

/// Identifier of a lowered LIR proc specification.
pub const LirProcSpecId = enum(u32) {
    /// The first procedure specification a store holds.
    first = 0,
    _,
};

/// Identifier of one LIR local.
pub const LocalId = enum(u32) {
    _,
};

/// Identifier of a stored statement/control-flow node.
pub const CFStmtId = enum(u32) {
    _,
};

/// Identifier of one virtual source frame introduced by inlining, or `none`.
/// A frame's id is its row in `LirStore.inline_scopes` as a
/// `collections.OptionalU32`, so a zeroed column holds `none`.
pub const InlineScopeId = enum(u32) {
    none = 0,
    _,

    /// The id of the frame at `inline_scopes` row `row_index`.
    pub fn fromRow(row_index: u32) InlineScopeId {
        return @fromBackingInt(@backingInt(collections.OptionalU32.some(row_index)));
    }

    /// The `inline_scopes` row of a frame.
    pub fn row(self: InlineScopeId) u32 {
        return @as(collections.OptionalU32, @fromBackingInt(@backingInt(self))).get().?;
    }
};

/// A virtual source frame retained independently of physical procedures.
pub const InlineScope = extern struct {
    /// Identity of the inlined procedure, which names its debug subprogram
    /// the same way in every program.
    source_identity: ProcIdentity,
    /// Whether the inlined procedure's identity names its template by site
    /// (`LirProcSpec.code_key`), so the code this scope copied is not named
    /// by the identity of the procedure it was copied into.
    copies_site_code: bool,
    _reserved: [3]u8 = @splat(0),
    source_name: StringLiteral.Idx,
    source_loc: base.SourceLoc,
    call_site: base.SourceLoc,
    parent: InlineScopeId,
};

/// Complete provenance of one stored statement. Every statement-creating call
/// states this explicitly; the store keeps no ambient provenance.
///
/// A pass that rewrites or copies an existing statement passes that
/// statement's origin (`LirStore.stmtOrigin(old)`), changing only what it
/// explicitly changes (inlining replaces `inline_scope`). Origins are copied by
/// value and never reference other statement ids, so statement compaction and
/// body-shard relocation cannot leave an origin dangling.
pub const StmtOrigin = struct {
    loc: base.SourceLoc,
    region: base.Region,
    inline_scope: InlineScopeId,
    kind: OriginKind,

    /// Origin of a statement a unit test builds by hand: scaffolding with no
    /// source construct. Production producers never use it.
    pub const test_fixture: StmtOrigin = .{
        .loc = base.SourceLoc.none,
        .region = base.Region.zero(),
        .inline_scope = InlineScopeId.none,
        .kind = .scaffold,
    };
};

/// Why a statement exists. Variants are derived from the statement-creating
/// sites that exist in the post-check lowerings and LIR passes; a pass that
/// only mutates a statement in place keeps that statement's existing kind.
pub const OriginKind = union(enum(u8)) {
    /// Lowered directly from the checked source construct named by the
    /// origin's `loc`/`region` (expression, statement, pattern, match arm).
    source,
    /// Control flow or representation glue that lowering introduces to realize
    /// the semantics of the source construct named by `loc`/`region`: joins and
    /// jumps for `if`/`match`/`?`, pattern-miss edges, discriminant switches,
    /// representation boundaries, iterator-loop glue.
    lowering_glue,
    /// Body of compiler-derived code with no user-written node of its own
    /// (derived equality, hashing, inspect, generated encoders/decoders).
    /// `loc`/`region` name the construct whose type demanded the derivation.
    derived,
    /// Procedure scaffolding with no source construct: host wrappers, callable
    /// and static-method adapters, workers, cached-proc forwarders, compile-time
    /// root accessors, static-initializer bodies, and compile-time constant
    /// value reconstruction.
    scaffold,
    /// ARC-inserted `incref` of `subject_local` for `reason`.
    arc_incref: ArcRc,
    /// ARC-inserted `decref`, `decref_if_initialized`, or `free` of
    /// `subject_local` for `reason`.
    arc_decref: ArcRc,
    /// Non-RC statement ARC synthesizes while dismantling `subject_local`
    /// (field loads and the tag-dispatch switch of a residual release).
    arc_dismantle: ArcLocal,
    /// `scalarize_joins`: field seeding and forwarding for a scalarized join
    /// parameter.
    join_scalarize,
    /// `box_reuse`: load and cast that replace a box allocation.
    box_reuse,
    /// `return_slot`: stores into, and the return of, a caller-provided slot.
    return_slot,
    /// `str_append`: fused in-place string-append rewrite.
    str_append_fuse,
    /// `loop_append_promote`: loop versioning, capacity seeding, and promoted
    /// append/set rewrites.
    loop_append_promote,
    /// `tag_case_fusion`: fused join and redirected producer edges.
    tag_case_fusion,
    /// `comptime_value_guards`: failure guard wrapped around a compile-time
    /// value use.
    comptime_value_guard,
    /// `trmc`: tail-call and tail-recursion-modulo-cons loop scaffolding (the
    /// loop join and its entry, parameter moves, hole cell allocation and
    /// stores) at the origin of the recursive site or body it replaces.
    trmc,
    /// `range_prove`: per-arm joins and per-site jumps that split a join over
    /// a proven boolean parameter, at the origin of the join or jump split.
    range_prove,

    /// True for statements ARC inserted (`arc_incref`, `arc_decref`,
    /// `arc_dismantle`). Their origin carries the location of the statement
    /// whose ownership decision produced them, but backends do not attribute
    /// them to a source line for debugger stepping: LLVM gives them line 0
    /// (compiler-generated) and the dev backend emits no line-table row for
    /// them. The decision is read from the stated origin kind only.
    pub fn isArcInserted(self: OriginKind) bool {
        return switch (self) {
            .arc_incref, .arc_decref, .arc_dismantle => true,
            .source, .lowering_glue, .derived, .scaffold, .join_scalarize, .box_reuse, .return_slot, .str_append_fuse, .loop_append_promote, .tag_case_fusion, .comptime_value_guard, .trmc, .range_prove => false,
        };
    }

    /// Subject of an ARC-inserted RC statement and the solver decision that
    /// produced it.
    pub const ArcRc = struct {
        /// Local whose ownership decision caused the statement. For a
        /// dismantled residual release this is the container, not the field
        /// load the statement operates on.
        subject_local: LocalId,
        reason: RcReason,
    };

    /// Subject of ARC-synthesized non-RC glue.
    pub const ArcLocal = struct {
        subject_local: LocalId,
    };

    /// This kind in its eight-byte stored form.
    pub fn pack(self: OriginKind) StoredOriginKind {
        return switch (self) {
            .arc_incref, .arc_decref => |rc| .{ .tag = std.meta.activeTag(self), .reason = @backingInt(rc.reason), .subject_local = @backingInt(rc.subject_local) },
            .arc_dismantle => |glue| .{ .tag = .arc_dismantle, .subject_local = @backingInt(glue.subject_local) },
            .source, .lowering_glue, .derived, .scaffold, .join_scalarize, .box_reuse, .return_slot, .str_append_fuse, .loop_append_promote, .tag_case_fusion, .comptime_value_guard, .trmc, .range_prove => .{ .tag = std.meta.activeTag(self) },
        };
    }
};

/// A statement's `OriginKind` as its provenance column stores it: the tag,
/// the RC reason and the subject local in eight bytes. Kinds without a
/// reason or subject store zero for them, so every byte is defined.
pub const StoredOriginKind = extern struct {
    tag: std.meta.Tag(OriginKind),
    /// An `RcReason` for `arc_incref` and `arc_decref`.
    reason: u8 = 0,
    padding: [2]u8 = .{ 0, 0 },
    /// A `LocalId` for the ARC kinds.
    subject_local: u32 = 0,

    pub fn unpack(self: StoredOriginKind) OriginKind {
        return switch (self.tag) {
            .arc_incref => .{ .arc_incref = .{ .subject_local = @fromBackingInt(self.subject_local), .reason = @fromBackingInt(self.reason) } },
            .arc_decref => .{ .arc_decref = .{ .subject_local = @fromBackingInt(self.subject_local), .reason = @fromBackingInt(self.reason) } },
            .arc_dismantle => .{ .arc_dismantle = .{ .subject_local = @fromBackingInt(self.subject_local) } },
            inline .source, .lowering_glue, .derived, .scaffold, .join_scalarize, .box_reuse, .return_slot, .str_append_fuse, .loop_append_promote, .tag_case_fusion, .comptime_value_guard, .trmc, .range_prove => |tag| tag,
        };
    }
};

/// Solver decision that produced an ARC RC statement. Every value names the
/// planned-emission datum in `arc.zig` (`ArcPlanStep`, `ArcPlanTerminal`,
/// `ReleaseDecision`) that the emitter already holds when it emits the
/// statement; no reason is reconstructed after the fact.
pub const RcReason = enum(u8) {
    // -- increfs --
    /// `ArcPlanStep.retain_assign_ref_target` / `retain_set_target`
    /// (`AliasBindTransfer.retain_target`): an alias binding whose source
    /// remains owned elsewhere.
    alias_bind,
    /// `ArcPlanStep.retain_call_result`: the callee's solved `RcSig.ret_mode`
    /// returns a borrow the caller must own.
    borrowed_call_result,
    /// `ArcPlanStep.pre_retain` from `transfer.args.retain_args`: the callee
    /// signature (`RcSig` param mode owned) demands ownership of an argument
    /// that stays live after the call. Where the callee reads only some of
    /// the argument's stored units, only those are raised.
    owned_param_demand,
    /// `ArcPlanStep.pre_retain` of a move site (`moveRetain`): the fields an
    /// aggregate keeps of what it moves into the call, struct, or binding,
    /// raised through supply reads.
    moved_aggregate_kept_fields,
    /// `ArcPlanStep.pre_retain` of the closure of a deferred erased call that
    /// does not transfer it: the pending call's own reference.
    closure_call_capture,
    /// `ArcPlanStep.pre_retain` of a reuse source that must survive
    /// (`preserve_reuse_source` / `transfer.preserve_reuse`).
    reuse_source_preserved,
    /// `ArcPlanStep.preserve_consumed_args`: a low-level op consumes an
    /// argument that is still live afterwards.
    low_level_consumed_arg_live,
    /// `LowLevel.RcEffect.retain_args` minus `transfer_mask`.
    low_level_arg_effect,
    /// `LowLevel.RcEffect.retain_result` without `skip_result_retain`.
    low_level_result_effect,
    /// Dead-lender read normalization (`box_unbox` to `box_unbox_borrowed`,
    /// `erased_capture_load` to `erased_capture_load_borrowed`): the result
    /// retain paired with the `consumed_lender` release of the allocation.
    dead_lender_normalize,
    /// `transfer_mask`/`transfer_positions` complement: an element stored into
    /// a newly built list, struct, or tag while still owned elsewhere.
    stored_in_aggregate,
    /// `transfer_single` false: a payload or capture stored while still owned
    /// elsewhere.
    stored_payload,
    /// `ArcPlanTerminal.str_match{,_set}.capture_retain_count(s)`.
    str_match_capture,
    /// `ArcPlanTerminal.terminal.retain_value`: a returned, crashed, or
    /// `expect_err` value that is borrowed at the terminal.
    terminal_value_borrowed,

    // -- decrefs --
    /// `ArcPlanStep.pre_release` (`release_old_target` / fresh-bind transfer):
    /// the previous owned value of a rebound target.
    rebind_old_value,
    /// `ArcPlanStep.post_release` (`postStmtDeaths` / unused call result): the
    /// value's last use is this statement.
    dead_after_stmt,
    /// `ArcPlanStep.pre_release_extra` (`releaseTailCallerFrame`): owned state
    /// of a frame that a tail call replaces.
    tail_call_frame,
    /// `ArcPlanStep.pre_release_extra`: the stored units of an argument moving
    /// into a call that its callee never reads and so does not receive.
    unread_arg_slots,
    /// The allocation a consuming dead-lender read takes its result out of:
    /// the box of a consuming unbox, the reuse argument of a consuming
    /// capture load.
    consumed_lender,
    /// `ArcPlanTerminal.stop.releases`: owned state minus the switch
    /// summary's common keep set.
    switch_branch_balance,
    /// `ArcPlanTerminal.jump.releases`: owned state minus the join body keep
    /// set (including restitution keeps).
    jump_balance,
    /// `ArcPlanTerminal.join.releases`: owned state minus the join entry keep.
    join_entry_balance,
    /// `ArcPlan.entry_releases`: owned state a control-split successor never
    /// reads, and the fields of a held container that nothing observes from
    /// the start of a plan (a split successor, a procedure body receiving
    /// its parameters, a join body receiving its join parameters).
    branch_entry,
    /// `ArcPlanTerminal.terminal.releases`: owned state not kept past a
    /// terminal statement.
    scope_exit,
};

comptime {
    std.debug.assert(@sizeOf(RcReason) == 1);
    std.debug.assert(@sizeOf(OriginKind) == 12);
    std.debug.assert(@sizeOf(StoredOriginKind) == 8);
}

/// Identifier of a compile-time-observed control-flow site.
pub const ComptimeSiteId = enum(u32) {
    _,
};

/// Dense identifier of one source `expect` observed by `roc test`.
pub const ExpectSiteId = enum(u32) {
    _,
};

/// Source metadata for one `expect` observation counter.
pub const ExpectSite = struct {
    loc: base.SourceLoc,
    region: base.Region,
};

pub const CheckedExhaustivenessSiteId = check.CheckedModule.CheckedExhaustivenessSiteId;

/// Dense id of one checked module inside a single lowering's module set.
///
/// `check.CheckedModule.ModuleId` is a large structural key, and the
/// module-local checked ids a post-check IR retains (compile-time roots,
/// exhaustiveness sites) name nothing without their owner. Monotype lowering
/// therefore publishes the lowering's checked modules once, as the
/// program-local `lowering_modules` table carried through to
/// `Program.Result`, and every row that keeps a module-local checked id
/// carries this dense id beside it. Consumers resolve an owner by indexing
/// that table. Row order, source location, and procedure membership are not
/// owners, and reading one as an owner is wrong as soon as a program contains
/// more than one module's code.
///
/// This domain is separate from a program's source-file table even though
/// both enumerate the same modules: source-file ordinals are remapped when
/// LIR images from different programs are packed together, while a lowering
/// module id is valid only inside its own program and never outlives it.
pub const LoweringModuleId = enum(u32) {
    /// The first row of a lowering's module table.
    first = 0,
    _,
};

/// The kind of literal whose checked conversion rejected it.
pub const LiteralRejectionKind = enum(u8) {
    numeral,
    quote,
    /// An interpolated string literal, whose conversion sees only the
    /// literal's segments.
    interpolation,
};

/// The source literal a literal-rejection crash reports: the literal, in its
/// owning module, whose `from_numeral`, `from_quote`, or
/// `from_interpolation` conversion returned `Err`.
pub const LiteralRejectionSite = struct {
    owner: LoweringModuleId,
    /// The literal's CIR node in `owner`: an expression, or a custom literal
    /// pattern.
    node: u32,
    kind: LiteralRejectionKind,
};

/// Program-local index of one literal root: a custom literal's conversion at
/// one specialization's concrete type, which only post-check lowering can name.
pub const LiteralRootId = enum(u32) { _ };

/// The producer of one compile-time value: a checked compile-time root of its
/// module, or a literal root of the lowered program.
pub const ComptimeProducer = union(enum) {
    checked: check.CheckedModule.ComptimeRootId,
    literal: LiteralRootId,

    pub fn eql(a: ComptimeProducer, b: ComptimeProducer) bool {
        return switch (a) {
            .checked => |root| switch (b) {
                .checked => |other| root == other,
                .literal => false,
            },
            .literal => |root| switch (b) {
                .checked => false,
                .literal => |other| root == other,
            },
        };
    }

    /// Feed this producer's tag and index to `hasher`.
    pub fn hash(self: ComptimeProducer, hasher: anytype) void {
        const tag: u8, const index: u32 = switch (self) {
            .checked => |root| .{ 0, @backingInt(root) },
            .literal => |root| .{ 1, @backingInt(root) },
        };
        hasher.update(&[_]u8{ tag, @truncate(index), @truncate(index >> 8), @truncate(index >> 16), @truncate(index >> 24) });
    }
};

/// Source control-flow construct observed during compile-time finalization.
pub const ComptimeSiteKind = enum {
    match,
    destructure,
};

/// Metadata for one compile-time-observed control-flow site.
pub const ComptimeSite = struct {
    kind: ComptimeSiteKind,
    /// Checked module whose `checked_site` id and source regions this site
    /// names. One lowered program contains procedures from several checked
    /// modules, so the site's owner is neither the program's root module nor
    /// the module of whichever compile-time root happens to execute it.
    owner: LoweringModuleId,
    region: base.Region,
    checked_site: collections.OptionalId(CheckedExhaustivenessSiteId) = .none,
    proc: LirProcSpecId,
};

comptime {
    std.debug.assert(@sizeOf(ComptimeSite) == 24);
}

/// Identifier of a join point targeted by `jump`.
pub const JoinPointId = enum(u32) {
    _,
};

/// One explicitly typed LIR local.
pub const Local = struct {
    layout_idx: layout.Idx,
    /// Set exactly for a local of `dynamic` layout.
    dyn: ?DynLocal = null,
    /// Checked, closed-row product structure, independent of runtime offsets.
    /// Present only for descriptor-sized records/tuples. Field layouts may
    /// themselves be dynamic; their descriptors are explicit producer data.
    product: StmtRowId(ProductShape) = .none,
};

/// Closed product ownership metadata. Physical offsets remain descriptor-defined.
pub const ProductShape = struct {
    /// Layout indices in semantic field order (not runtime offset order).
    layouts: U32Span,
    /// First ownership slot per field, followed by the total slot count.
    slots: U32Span,
    /// One descriptor per field, in the same order as `layouts`.
    descriptors: LocalSpan,
    /// One word per field, nonzero where the field's stored slot is a
    /// recursion box in some instantiation: a take of such a field moves its
    /// value out of the slot and releases the box (`RefExtra`). Empty when
    /// no field's slot can be boxed.
    boxable: U32Span = .empty(),
    /// Empty for a closed row's record or a tuple, whose field `i` is the
    /// descriptor's field `i`. For an open row's record, one local per
    /// field: each field the row names is at the descriptor position its
    /// `u32` local holds, and the last field is the rest of the record, the
    /// record's own bytes described by its `opaque_ptr` local, the record's
    /// descriptor with the fields the row names as padding (also the last
    /// of `descriptors`).
    positions: LocalSpan = .empty(),
};

/// What a `dynamic` local's value is (design.md "Dynamic Values In LIR"):
/// bytes described by the runtime descriptor in `desc`, a local defined
/// before the dynamic local's storage is allocated and before any statement
/// reads the local through it, `incref` and `decref` included. A `param`
/// local may be addressed earlier through an explicit descriptor operand: a
/// per-call argument record reads its type table, which its descriptor
/// composes from, that way.
pub const DynLocal = struct {
    desc: LocalId,
    storage: DynStorage,
};

/// Where the bytes of a `dynamic` local live, which decides how its address
/// is set.
pub const DynStorage = enum(u32) {
    /// The procedure's dynamic frame region. The backend reserves
    /// `desc.size` bytes at `desc.alignment` for the local when it executes
    /// the procedure's `dyn` `frame_alloc` statement, which follows every
    /// descriptor read the region's sizes depend on. Writing such a local
    /// (the target of a call or `dyn` operation, a join parameter a jump
    /// assigns, a `set_local` target) writes its bytes there.
    frame,
    /// A procedure parameter: the caller passes the address of storage it
    /// owns, and the local is that address.
    param,
    /// Storage inside another value: the `dyn` statement that defines the
    /// local sets its address. Such a local borrows from the value it points
    /// into.
    view,
    /// The procedure's own result storage (`LirProcSpec.dyn_result`): the
    /// caller passes its address after the explicit arguments.
    result,
    /// Frame storage for an erased callable whose capture record `desc`
    /// describes (design.md "Frame Callables"), placed by `frame_alloc`
    /// in the dynamic frame region beside the `frame` locals: 16 bytes
    /// ending in the callable's refcount word, then the erased-callable
    /// header and the capture, at 16-byte alignment. The local is the
    /// callable's data pointer; only a `DynOp.closure` naming it as its
    /// `frame` writes there.
    frame_callable,
};

/// Span into flat local-id storage.
pub const LocalSpan = extern struct {
    start: u32,
    len: u32,

    /// Returns an empty local-id span.
    pub fn empty() LocalSpan {
        return .{ .start = 0, .len = 0 };
    }

    /// Reports whether this span contains no local ids.
    pub fn isEmpty(self: LocalSpan) bool {
        return self.len == 0;
    }
};

/// Span into flat u64 storage.
pub const U64Span = extern struct {
    start: u32,
    len: u32,

    /// Returns an empty u64 span.
    pub fn empty() U64Span {
        return .{ .start = 0, .len = 0 };
    }

    /// Reports whether this span contains no u64 values.
    pub fn isEmpty(self: U64Span) bool {
        return self.len == 0;
    }
};

/// Explicit helper selected by ARC/lowering for one RC statement: the
/// canonical layout-keyed helper.
pub const RcHelper = union(enum) {
    concrete: layout.RcHelper,

    pub fn fromConcrete(helper: layout.RcHelper) RcHelper {
        return .{ .concrete = helper };
    }
};

/// Span into flat u32 storage.
pub const U32Span = extern struct {
    start: u32,
    len: u32,

    pub fn empty() U32Span {
        return .{ .start = 0, .len = 0 };
    }
};

/// One conditionally unique part of a proc's returned value, as stored in a
/// `LirProcSpec.rc_ret_conditions` span: the whole return when `field` is
/// `whole_value`, otherwise original struct field `field` (or bit 0 for a
/// tag union's single payload), unique whenever every argument position in
/// `params` was passed a unique value as its caller's last use.
pub const RcRetCondition = packed struct(u32) {
    field: u8,
    params: u16,
    reserved: u8 = 0,

    pub const whole_value: u8 = 255;
};

/// Identifier of one interned erased-call argument layout plan.
pub const ErasedCallArgsPlanId = enum(u32) { _ };

/// Exact packed-argument struct layout shared by an erased caller and callee.
pub const ErasedCallArgsPlan = extern struct {
    offsets: U32Span,
    size: u32,
    alignment: u32,
};

/// Builtin low-level operations reused from `base`.
pub const LowLevel = base.LowLevel;

/// LIR string literal view into one stored backing string.
pub const StrLiteral = struct {
    backing: StringLiteral.Idx,
    offset: u32,
    len: u32,
};

/// Identifier for one readonly data object emitted by static-data materialization.
pub const StaticDataId = enum(u32) {
    _,
};

/// How a string interpolation pattern must finish after its last step.
pub const StrPatternEnd = enum {
    exact,
    tail,
};

/// Whether a string-pattern step binds the captured bytes.
pub const StrMatchCapture = union(enum) {
    discard,
    /// A borrowed `Str` view into the `str_match.source` bytes on the match
    /// edge. This is not an eagerly materialized RocStr; consumers that need an
    /// owned string must materialize the view at the use site.
    view: LocalId,
};

/// One delimiter search in a string interpolation pattern.
///
/// The matcher captures the bytes from the current cursor up to the first
/// occurrence of `delimiter`, optionally binds that slice as a borrowed view,
/// and advances the cursor past the delimiter.
pub const StrMatchStep = struct {
    capture: StrMatchCapture,
    delimiter: StrLiteral,
};

/// Result of executing one string-pattern delimiter step.
pub const StrMatchStepResult = struct {
    capture_start: usize,
    capture_end: usize,
    next_cursor: usize,
};

/// Reports whether string-pattern matching may start with this prefix.
pub fn strMatchPrefixMatches(source: []const u8, prefix: []const u8) bool {
    return std.mem.startsWith(u8, source, prefix);
}

/// Executes one string-pattern delimiter step over source bytes.
pub fn strMatchStep(source: []const u8, cursor: usize, delimiter: []const u8, tail_capture: bool) ?StrMatchStepResult {
    if (cursor > source.len) return null;

    if (tail_capture) {
        return .{
            .capture_start = cursor,
            .capture_end = source.len,
            .next_cursor = source.len,
        };
    }

    const search = @import("builtins").delimiter;
    const found = if (delimiter.len <= search.max_inline_len)
        std.mem.findPos(u8, source, cursor, delimiter) orelse return null
    else blk: {
        const pos = search.Plan.init(delimiter).find(source, cursor, delimiter);
        break :blk if (pos != source.len) pos else return null;
    };
    return .{
        .capture_start = cursor,
        .capture_end = found,
        .next_cursor = found + delimiter.len,
    };
}

/// Reports whether a string-pattern arm accepts the current cursor as its end.
pub fn strMatchEndMatches(source_len: usize, cursor: usize, end: StrPatternEnd) bool {
    return switch (end) {
        .exact => cursor == source_len,
        .tail => cursor <= source_len,
    };
}

/// Span into flat string-match-step storage.
pub const StrMatchStepSpan = extern struct {
    start: u32,
    len: u32,

    pub fn empty() StrMatchStepSpan {
        return .{ .start = 0, .len = 0 };
    }

    pub fn isEmpty(self: StrMatchStepSpan) bool {
        return self.len == 0;
    }
};

/// One ordered arm in a grouped runtime string-pattern match.
///
/// Arms are tried in storage order. On the first successful arm, only that
/// arm's captured locals are initialized, and control jumps to `on_match`.
pub const StrMatchArm = struct {
    prefix: StrLiteral,
    steps: StrMatchStepSpan,
    end: StrPatternEnd,
    on_match: CFStmtId,
};

/// Span into flat string-match-arm storage.
pub const StrMatchArmSpan = extern struct {
    start: u32,
    len: u32,

    pub fn empty() StrMatchArmSpan {
        return .{ .start = 0, .len = 0 };
    }

    pub fn isEmpty(self: StrMatchArmSpan) bool {
        return self.len == 0;
    }
};

/// A flat scalar list backed by bytes in the shared literal store.
pub const ListLiteral = struct {
    bytes: StrLiteral,
    len: u32,
};

/// Literal RHS values supported by `assign_literal`.
/// The 64- and 128-bit payloads are 4-byte aligned so that a literal, and the
/// statement union holding one, aligns to 4.
pub const LiteralValue = union(enum) {
    i64_literal: struct {
        value: i64 align(4),
        layout_idx: layout.Idx,
    },
    /// A 128-bit integer literal, stored out of line: its value and layout
    /// are larger than every other literal.
    i128_literal: StmtRowId(I128Literal),
    f64_literal: f64 align(4),
    f32_literal: f32,
    dec_literal: i128 align(4),
    str_literal: StrLiteral,
    static_data: StaticDataLiteral,
    bytes_literal: ListLiteral,
    proc_ref: LirProcSpecId,
};

/// How a reference read interacts with its source's stored ownership unit.
/// Decided by ARC take solving after the borrow modes are final, baked into
/// each emitted statement, and consumed by the debug certifier, which never
/// re-infers it: an unstamped read either pays its own retain or stays a
/// borrow, and only a stamped read may consume the container's stored unit.
pub const TakeKind = enum(u8) {
    /// Ordinary read.
    none,
    /// Field take: the read consumes the dying container's stored unit for
    /// this field, and this emission pays no retain.
    take,
    /// Field supply: the read borrows the field like an ordinary read, and
    /// the `incref` of its result that ARC emits next gives the container one
    /// more unit of that field rather than giving the result a unit of its
    /// own. ARC raises the fields a container keeps across a whole-move site
    /// this way, so the container holds one further unit missing exactly the
    /// fields it gives up (design.md "Field Takes From Dying Aggregates"). A
    /// supply read of a struct field, when only some of that struct's fields
    /// are raised, is the source of the supply reads of those fields, and is
    /// not retained itself.
    supply,
};

/// Reference-producing operation lowered by `assign_ref`. Which fields carry
/// meaning depends on `kind`; a field a kind does not use is zero.
///
/// - `local`: `source` is the local read.
/// - `discriminant`: `source` is the tag union whose discriminant is read.
/// - `field`: `source` is the struct and `index` the field read.
/// - `tag_payload`: `source` is the tag union, `index` the payload read, and
///   `variant_index` and `tag_discriminant` name its variant.
/// - `tag_payload_struct`: as `tag_payload`, reading the variant's whole
///   payload struct; `index` is unused.
/// - `list_reinterpret`, `nominal`: `source` is the backing reference.
pub const RefOp = packed struct(u128) {
    kind: Kind,
    source: LocalId,
    index: u32 = 0,
    variant_index: layout.VariantIndex = 0,
    tag_discriminant: layout.VariantIndex = 0,
    reserved: u1 = 0,

    pub const Kind = enum(u3) {
        local,
        discriminant,
        field,
        tag_payload,
        tag_payload_struct,
        list_reinterpret,
        nominal,
    };

    pub fn local(source: LocalId) RefOp {
        return .{ .kind = .local, .source = source };
    }

    pub fn discriminant(source: LocalId) RefOp {
        return .{ .kind = .discriminant, .source = source };
    }

    pub fn field(source: LocalId, field_idx: u32) RefOp {
        return .{ .kind = .field, .source = source, .index = field_idx };
    }

    pub fn tagPayload(source: LocalId, payload_idx: u32, variant_index: layout.VariantIndex, tag_discriminant: layout.VariantIndex) RefOp {
        return .{ .kind = .tag_payload, .source = source, .index = payload_idx, .variant_index = variant_index, .tag_discriminant = tag_discriminant };
    }

    pub fn tagPayloadStruct(source: LocalId, variant_index: layout.VariantIndex, tag_discriminant: layout.VariantIndex) RefOp {
        return .{ .kind = .tag_payload_struct, .source = source, .variant_index = variant_index, .tag_discriminant = tag_discriminant };
    }

    pub fn listReinterpret(backing_ref: LocalId) RefOp {
        return .{ .kind = .list_reinterpret, .source = backing_ref };
    }

    pub fn nominal(backing_ref: LocalId) RefOp {
        return .{ .kind = .nominal, .source = backing_ref };
    }

    /// The same operation reading `source` instead.
    pub fn withSource(self: RefOp, source: LocalId) RefOp {
        var result = self;
        result.source = source;
        return result;
    }
};

/// Platform-hosted proc metadata used for external proc ABIs.
pub const HostedProc = hosted.Proc;

/// An optional `HostedProc` at its own size.
pub const OptionalHostedProc = collections.OptionalStruct(HostedProc, "dispatch_index");

/// One explicit switch branch keyed by an integer branch value.
pub const CFSwitchBranch = struct {
    value: u64,
    body: CFStmtId,
};

/// Span into flat switch-branch storage.
pub const CFSwitchBranchSpan = extern struct {
    start: u32,
    len: u32,

    /// Returns an empty switch-branch span.
    pub fn empty() CFSwitchBranchSpan {
        return .{ .start = 0, .len = 0 };
    }
};

/// One join target available in a proc.
pub const JoinPoint = extern struct {
    id: JoinPointId,
    params: LocalSpan,
    body: CFStmtId,
};

/// Span into flat join-point storage.
pub const JoinPointSpan = extern struct {
    start: u32,
    len: u32,

    /// Returns an empty join-point span.
    pub fn empty() JoinPointSpan {
        return .{ .start = 0, .len = 0 };
    }

    /// Reports whether this span contains no join points.
    pub fn isEmpty(self: JoinPointSpan) bool {
        return self.len == 0;
    }
};

/// A run of consecutive rows of one store column.
pub const RowRange = extern struct {
    start: u32 = 0,
    len: u32 = 0,

    /// The position of row `id` within this range, if the range holds it.
    pub inline fn offsetOf(self: RowRange, id: u32) ?u32 {
        const offset = id -% self.start;
        return if (offset < self.len) offset else null;
    }
};

/// The rows one appended run of a procedure's body occupies in each column a
/// procedure rewrite can write (design.md "Statement Storage"). Lowering
/// appends a body as one chunk, and each committed rewrite of the procedure
/// appends one more.
pub const BodyChunk = extern struct {
    cf_stmts: RowRange = .{},
    cf_switch_branches: RowRange = .{},
    str_match_arms: RowRange = .{},
    join_points: RowRange = .{},

    /// Whether the chunk holds no row at all.
    pub fn isEmpty(self: BodyChunk) bool {
        return self.cf_stmts.len == 0 and self.cf_switch_branches.len == 0 and
            self.str_match_arms.len == 0 and self.join_points.len == 0;
    }
};

/// A procedure's body chunks, in the order they were appended: a span of the
/// store's chunk list.
pub const BodyChunkSpan = extern struct {
    start: u32,
    len: u32,

    /// Returns an empty chunk span.
    pub fn empty() BodyChunkSpan {
        return .{ .start = 0, .len = 0 };
    }
};

/// Explicit ARC meaning of a `set_local` write. ARC insertion consumes this
/// directly; it must not derive the meaning from control-flow shape.
/// How an RC statement's count update must be performed. `atomic` is always
/// sound; `single_thread` is chosen only for allocations the visibility
/// analysis proves no host thread can ever touch, and lets the runtime use
/// plain loads and stores.
pub const RcAtomicity = enum(u1) {
    atomic,
    single_thread,
};

/// Where the join parameter an `initialize_join_param` write defines gets its
/// ownership unit.
pub const JoinParamUnit = enum(u8) {
    /// The value's own unit moves into the parameter. A value read out of a
    /// container leaves that container.
    moved,
    /// The retain ARC emits after the write supplies it. The value keeps its
    /// own unit, and a container it was read out of stays whole.
    retained,
    /// The parameter has none: it borrows the value.
    borrowed,
};

/// Why a `set_local` writes its target.
pub const SetLocalWriteMode = enum {
    replace_existing,
    initialize_join_param,
};

/// Explicit final-drop callback plan for a packed boxed erased callable.
///
/// This is selected before backend lowering. Backends materialize exactly this
/// plan into the `Payload.on_drop` slot; they must not infer final-drop behavior
/// from the capture layout.
pub const ErasedCallableOnDrop = union(enum) {
    none,
    rc_helper: layout.RcHelperKey,

    /// The producer's matching retain plan for an independently copied capture.
    pub fn copyCallback(self: ErasedCallableOnDrop) ErasedCallableOnDrop {
        return switch (self) {
            .none => .none,
            .rc_helper => |key| .{ .rc_helper = .{ .op = .incref, .layout_idx = key.layout_idx } },
        };
    }
};

/// Concrete callable ABI used to enter a LIR procedure.
pub const ProcAbi = enum {
    roc,
    erased_callable,
    /// The uniform erased-callable ABI as a `.boxy` worker receives it: the
    /// procedure has at most one explicit argument, the packed argument
    /// record itself (a closed struct, or a `param` dynamic local whose
    /// address is the `args` pointer), its capture pointer in
    /// `erased_capture_arg`, its reuse input in `erased_reuse_arg`, and its
    /// result written to the `ret` pointer (a `dyn_result` local when the
    /// result is dynamic). It writes no `out_desc`.
    erased_record,
};

/// The discriminant word of an outcome table's last row, which stands for
/// every variant of the result type that its procedure never returns
/// (design.md "Variants Never Returned"). No union has this many variants.
pub const never_returned_outcome: u32 = std.math.maxInt(u32);

/// Whether a published outcome table (`LirProcSpec.rc_outcomes`) hands a
/// parameter back on some variant its procedure returns, and so belongs to a
/// variant of its own. One that does not describes the procedure itself.
pub fn outcomeTableHasVariant(words: []const u32) bool {
    var row: usize = 0;
    while (row < words.len) : (row += 2) {
        if (words[row] != never_returned_outcome and words[row + 1] != 0) return true;
    }
    return false;
}

/// The unit a procedure is emitted with (design.md "Mode Specialization",
/// emission units). A direct call demands an ownership variant of its callee
/// only when the two procedures share a unit, except the outcome-restitution
/// variant a callee's object publishes (`LirProcSpec.rc_outcomes`), which a
/// call from any unit may demand; otherwise a call across units adapts to
/// the callee's solved base signature as a call to an object-cache procedure
/// does. The specialized lowering puts every procedure in `program`; `.boxy`
/// gives a module's own workers that module's unit and every worker that is
/// not one module's `isolated`, which shares with nothing.
pub const EmissionUnit = enum(u32) {
    program = 0,
    isolated = 1,
    _,

    /// The unit of lowering module `index`.
    pub fn module(index: u32) EmissionUnit {
        return @fromBackingInt(@intCast(index + 2));
    }

    /// Whether a call from a procedure in `caller` may demand a variant of a
    /// procedure in `callee`.
    pub fn shares(caller: EmissionUnit, callee: EmissionUnit) bool {
        if (caller == .isolated or callee == .isolated) return false;
        return caller == callee;
    }
};

/// Where the erased calls a callee left pending are run. A tail call through
/// an erased function value cannot replace its caller's frame, because the
/// erased-call runtime sits between the two and the callee returns its result
/// differently. Instead the call is recorded as pending and its procedure
/// returns; whoever is waiting on that procedure's result then makes the
/// pending call, and repeats while that call leaves another pending.
pub const PendingDrive = enum(u8) {
    /// Nothing can be pending after this statement.
    none,
    /// A call can be pending, and this procedure returns to a caller that
    /// makes it. While one is, the statement's target holds no value.
    handed_up,
    /// Every pending call is run here, and the last one's result replaces
    /// this statement's.
    always,
    /// In an erased-callable procedure: as `always` when the procedure was
    /// entered by anything but the erased-call runtime, which runs pending
    /// calls itself, and as `handed_up` otherwise.
    unless_caller_drives,

    /// Whether a call can still be pending once the statement has finished,
    /// leaving its target without a value.
    pub fn canLeavePending(self: PendingDrive) bool {
        return switch (self) {
            .none, .always => false,
            .handed_up, .unless_caller_drives => true,
        };
    }

    /// Whether the statement makes pending calls itself in some invocation of
    /// its procedure, which needs the procedure's frame afterwards.
    pub fn canDriveHere(self: PendingDrive) bool {
        return switch (self) {
            .none, .handed_up => false,
            .always, .unless_caller_drives => true,
        };
    }
};

/// Identity shared by procedures that reach one another through
/// frame-replacing calls. It names the group only; it is not a procedure id.
pub const TailGroupId = enum(u32) { _ };

/// Producer-proven self-tail sites, consumed by TRMC before ARC.
pub const TailCalls = struct {
    head: CFStmtId,
    /// The statement the loop begins at, when it is not the body's first:
    /// the statements before it run once per call.
    entry: collections.OptionalId(CFStmtId) = .none,
    /// The locals the loop carries, one per argument of a self call, when
    /// they are not the procedure's own arguments: a `.boxy` procedure
    /// carries a dynamic parameter that its self calls change in a frame
    /// local its entry copies the parameter into (design.md "Tail Return
    /// Continuations"). Empty when the loop carries the arguments.
    params: LocalSpan = .empty(),
};

/// An optional `TailCalls` at its own size.
pub const OptionalTailCalls = collections.OptionalStruct(TailCalls, "head");

/// Which tail-recursion rewrite the TRMC pass (src/lir/trmc.zig) applied to a
/// proc. Consumed by TRMC debug output, test assertions, and the interpreter's
/// debug validator (null box pointers are legal in-flight holes only inside
/// `.trmc` procs).
pub const TailTransform = enum(u8) {
    none,
    trmc,
    tce,
};

/// Whether native backends must probe this proc's stack frame page-by-page
/// before any frame-local access. This is a LIR contract, not a backend
/// policy decision: lowering sets it when a proc's logical locals/params/return can
/// force dangerous native-stack aggregate storage.
pub const StackProbe = enum(u8) {
    default,
    required,
};

/// Page-size threshold used when deciding whether a layout needs native stack probing.
pub const stack_probe_page_size: u32 = 4096;

/// Reports whether values of this layout are large enough to require stack probing.
pub fn layoutNeedsStackProbe(layouts: *const layout.Store, layout_idx: layout.Idx) bool {
    const layout_data = layouts.getLayout(layout_idx);
    const size = layouts.layoutSizeAlign(layout_data).size;
    return size >= stack_probe_page_size;
}

/// A compiler-generated static message or a source-level `Str` evaluated at runtime.
pub const CrashMessage = union(enum) {
    literal: StringLiteral.Idx,
    local: LocalId,

    pub fn localId(self: CrashMessage) ?LocalId {
        return switch (self) {
            .literal => null,
            .local => |local| local,
        };
    }
};

/// Identifier of one immutable row of an out-of-line statement column.
///
/// Every statement occupies one fixed-size slot, so a statement keeps its
/// small, frequently set fields inline and names the rest by one of these ids:
/// the payloads of rare, large statement kinds, and fields of common kinds that
/// most statements leave unset. Each row type has its own column in the LIR
/// store (`LirStore.stmt_row_types`). A row is never mutated: a rewrite that
/// changes one of its fields adds a new row and points the statement at it,
/// and statements copied from one another share their rows. `none` names no
/// row; it is valid only for an optional row, whose absence means every field
/// of the row has its default. A row's id is its position in its column plus
/// one, so a zeroed statement field holds `none`.
pub fn StmtRowId(comptime T: type) type {
    return enum(u32) {
        none = 0,
        _,

        const Self = @This();

        pub const Row = T;

        /// The id of position `index` of the row's column.
        pub fn fromPosition(index: u32) Self {
            return @fromBackingInt(@backingInt(collections.OptionalU32.some(index)));
        }

        /// The position of a row in its column.
        pub fn position(self: Self) u32 {
            return @as(collections.OptionalU32, @fromBackingInt(@backingInt(self))).get().?;
        }
    };
}

/// The fields of `CFStmt.assign_call` that most calls leave unset, stored
/// out of line: cold-path and frame-replacement flags and the tail-drive
/// pass's facts.
pub const CallExtra = struct {
    is_cold: bool = false,
    /// Set by ARC emission on a call to a procedure in the caller's own
    /// call-graph SCC whose next statement returns `target`: the caller
    /// frame owns nothing afterwards, so every backend must replace that
    /// frame with the callee's instead of growing the stack.
    frame_call: FrameCall = .ordinary,
    /// Set by the tail-drive pass on a call whose callee can return with
    /// an erased call pending.
    drive: PendingDrive = .none,
    /// Which slots of the callee's parameter hold the slots of an argument
    /// passed to it, for a parameter that is a dynamic product
    /// (`ProductShape`), whose fields need not be the argument's: an open
    /// row's record holds every field its row does not name in its last
    /// field, and a field of a type variable's type is one slot. For each
    /// such position, the position, the argument's ownership slot count,
    /// then for each of those slots the parameter's slot holding it. A call
    /// without a group for such a position says nothing of its slots
    /// (design.md "Borrowed Read Slots").
    param_slots: U32Span = .empty(),
};

/// The lifetime of dynamic argument addresses on a direct call. A carry
/// owns raw storage, not an extra reference to any Roc value in that storage.
pub const FrameCall = enum(u2) {
    ordinary,
    /// No carry is passed: every dynamic address outlives this frame.
    forward,
    /// Forward the addresses and hand the callee the incoming carry.
    transfer,
    /// Copy all dynamic arguments before releasing the old carry: even an
    /// unchanged argument may name bytes owned by that carry.
    relocate,
};

/// The fields of `CFStmt.crash` that most crashes leave unset, stored out of
/// line.
pub const CrashExtra = struct {
    /// Set when this crash is a literal conversion rejecting its literal:
    /// compile-time evaluation reports the literal's own diagnostic with
    /// `msg`, the conversion's error message.
    literal_rejection: ?LiteralRejectionSite = null,
    /// Set when this crash is the failure path of a read of a compile-time
    /// value whose producer failed.
    failed_value: ?ComptimeValueRef = null,
};

/// The ownership facts ARC stamps on a `CFStmt.assign_ref`, stored out of
/// line.
pub const RefExtra = struct {
    take_kind: TakeKind = .none,
    /// Semantic struct-field indices whose stored ownership units are
    /// absent from a same-layout representation-shell alias. ARC writes
    /// this exact path state; evaluators must not inspect those stale
    /// field bytes as live values.
    residual_shell_absent_fields: U32Span = .empty(),
    /// Set by lowering on a `tag_payload_struct` read of a dynamic tag union
    /// whose payload slot is a recursion box in some instantiation: the
    /// counterpart of `ProductShape.boxable` for a tag's only payload.
    payload_boxable: bool = false,
    /// Set by ARC on a take out of a dynamic value whose slot can be a
    /// recursion box: a field its product shape marks `boxable`, or a
    /// `payload_boxable` tag payload. The read moves the value into the
    /// target's own storage, and the slot it leaves is released with the
    /// source's descriptor: a slot that is a recursion box gives up its
    /// allocation, and any other slot holds nothing further.
    releases_recursion_box: bool = false,
    /// Set by ARC on a `.field` read of a concrete struct yielding a closed
    /// list or a struct (`isRepresentationField`) whose every use reads only
    /// the bytes copied here, when the allocations they name may already be
    /// released.
    representation_field: bool = false,
};

/// The fields of `CFStmt.assign_low_level` that only particular operations
/// set, stored out of line: ARC's uniqueness proofs for runtime uniqueness
/// checks, and facts single operations consume.
pub const LowLevelExtra = struct {
    /// Bit i set => argument i is named by the op's
    /// `may_runtime_uniqueness_check_args` and ARC emission proved its
    /// runtime count check redundant: the argument's value was born
    /// unique, its single ownership unit moves into this op (or is owned
    /// here, for a check that only reads the count), and no borrow of it
    /// is live here. Consumers may take the in-place path, or answer a
    /// count check with true, without inspecting the count; the runtime
    /// check is always sound, so a zero mask reproduces fully checked
    /// behavior. The proof covers a unique seamless slice and a list with no
    /// allocation, so `list_owned_unique` carries the bit only where
    /// `owned_query_gate.zig` shows that nothing the answer selects can tell
    /// such a list from one the runtime check answers true for.
    unique_args: u64 = 0,
    /// For `list_map_can_reuse`: whether the input and output element
    /// layouts are interchangeable in one allocation, computed per pointer
    /// width. Resolved at codegen for the target being built—a `false`
    /// width forces the op to a constant `0` (reuse statically impossible),
    /// so the in-place branch is never taken there. Target-independent
    /// because both widths are stored; ignored by every other op, and by
    /// the `dyn_elem_desc` form, which compares descriptors where it runs.
    interchangeable: layout.WidthValues(bool) = layout.WidthValues(bool).both(true, true),
    /// Committed output element layout for `list_map_can_reuse`. Consumers
    /// with different storage representations use this explicit fact rather
    /// than reconstructing the transform function return type.
    map_output_elem: collections.OptionalId(layout.Idx) = .none,
    /// Set on a list operation a `.boxy` generic body emits: its last
    /// argument is the `opaque_ptr` descriptor of the list's elements, which
    /// supplies the element width, alignment, and reference counting the
    /// monomorphic form reads from a static element layout. List arguments
    /// and results of such an operation may be dynamic locals (addresses of
    /// the list values). `list_map_can_reuse` takes the output list's element
    /// descriptor as well, between the list and its own element descriptor.
    dyn_elem_desc: bool = false,
    /// Exact in-range byte alignment count proved by range analysis.
    /// Only `simd_concat_shift_bytes` uses this; null retains the dynamic
    /// operation. Backends consume this fact without inspecting definitions.
    simd_concat_count: ?u5 = null,
};

/// The pattern of a `CFStmt.str_match`, stored out of line.
pub const StrMatchData = struct {
    prefix: StrLiteral,
    steps: StrMatchStepSpan,
    end: StrPatternEnd,
};

/// A read of a static data value.
pub const StaticDataLiteral = struct {
    id: StaticDataId,
    /// What the value's producer knows of it; `none` when nothing below is.
    facts: StmtRowId(LiteralExtra) = .none,
};

/// The reference-count helper of a `CFStmt.incref`, `decref`, or `free`:
/// a concrete layout helper inline.
pub const RcHelperRef = union(enum) {
    concrete: layout.RcHelper,
};

/// Whether a direct call is a producer-proven self-tail site, and the next
/// such site in its procedure's chain. Self-tail sites are consumed before
/// ARC; no backend tail-call inference is required.
pub const TailCallLink = enum(u32) {
    /// The call is not a self-tail site.
    none = 0,
    /// The call is the last self-tail site of its chain.
    last = 1,
    /// The call is a self-tail site; the value is the next site's
    /// `CFStmtId` plus `first_next`.
    _,

    const first_next: u32 = 2;

    /// The link of a self-tail site whose chain continues at `next`.
    pub fn site(next_site: ?CFStmtId) TailCallLink {
        const id = next_site orelse return .last;
        std.debug.assert(@backingInt(id) < max_cf_stmt_count);
        return @fromBackingInt(@backingInt(id) + first_next);
    }

    pub fn isSite(self: TailCallLink) bool {
        return self != .none;
    }

    /// The next self-tail site after this one, which must be a site.
    pub fn next(self: TailCallLink) ?CFStmtId {
        std.debug.assert(self != .none);
        if (self == .last) return null;
        return @fromBackingInt(@backingInt(self) - first_next);
    }
};

/// The largest statement count, so every `CFStmtId` plus
/// `TailCallLink.first_next` fits a `TailCallLink`.
pub const max_cf_stmt_count: u32 = std.math.maxInt(u32) - 1;

/// What the producer of a `LiteralValue.static_data` value knows of it,
/// stored out of line.
pub const LiteralExtra = struct {
    /// The statically known list length, for range proofs.
    list_len: ?u64 = null,
    /// The discriminant of the tag a tag union value holds. The read is then
    /// a constructor of that tag, as an `assign_tag` is.
    discriminant: ?u32 = null,
};

/// The outer ownership units a `CFStmt.join` transfers to its body and its
/// environment's maybe-uninitialized locals, stored out of line.
pub const JoinExtra = struct {
    /// Outer ownership units explicitly transferred to the shared body.
    /// They have no runtime ABI and need no assignments; ARC keeps them
    /// across every jump and emits their release once in the body.
    retained: LocalSpan = .empty(),
    /// Join-environment locals whose initial value is the compiler-only
    /// uninitialized marker. This includes rebound parameters and
    /// pass-through retained locals. ARC must release them only under
    /// their explicit initialization condition.
    maybe_uninitialized_params: LocalSpan = .empty(),
    /// Conditions parallel to `maybe_uninitialized_params`. Entry `i`
    /// proves whether `maybe_uninitialized_params[i]` is initialized.
    maybe_uninitialized_conditions: LocalSpan = .empty(),
    /// Presence masks parallel to `maybe_uninitialized_conditions`. This
    /// lets one condition local be a packed presence word rather than a
    /// separate Bool local per maybe-initialized payload.
    maybe_uninitialized_condition_masks: U64Span = .empty(),
};

/// The payload of `LiteralValue.i128_literal`, stored out of line.
pub const I128Literal = struct {
    value: i128,
    layout_idx: layout.Idx,
};

/// The fields of `CFStmt.assign_call_erased` other than its target and successor,
/// stored out of line (see `StmtRowId`).
pub const ErasedCallData = struct {
    closure: LocalId,
    args: LocalSpan,
    arg_plan: ErasedCallArgsPlanId,
    /// Set by ARC emission, never by lowering: the call transfers one owned
    /// unit of the allocation denoted by `closure` to the callee, because
    /// that unit dies at the call (design.md "Destination-Passing Results
    /// and Allocation Reuse"). The callee reads its captures out of the
    /// transferred allocation, may repack it as an erased-callable result,
    /// and otherwise releases it. At the machine ABI this passes the callable
    /// data pointer as the nullable fifth argument. Without it the call
    /// borrows `closure` and passes null.
    reuse_closure: bool = false,
    /// The local whose ownership unit a transfer moves. This may be an outer
    /// transparent nominal/tag wrapper of `closure`; both must denote the
    /// same erased-callable allocation, while this local carries its owned
    /// unit. Debug certification proves that allocation identity through
    /// the exact representation-transparent producer chain. Absent names
    /// `closure` itself.
    reuse_source: collections.OptionalId(LocalId) = .none,
    /// The call's result holds exactly one erased-callable slot, so the
    /// callee can repack a transferred allocation as its result. Such a call
    /// is solved as demanding its closure's unit.
    result_reuse: bool = false,
    /// Set by ARC emission on an erased call whose value the procedure
    /// returns: the call is left pending instead of made. The pending call owns the
    /// reference to `closure` this statement was given. The driver transfers
    /// it for `reuse_closure`, otherwise releases it after the call.
    /// `target` holds no value until a `drive` replaces it.
    deferred: bool = false,
    /// Set by the tail-drive pass: where calls pending after this
    /// statement are run.
    drive: PendingDrive = .none,
};

/// The fields of `CFStmt.assign_packed_erased_fn` other than its target and successor,
/// stored out of line (see `StmtRowId`).
pub const PackedErasedFnData = struct {
    proc: LirProcSpecId,
    capture: collections.OptionalId(LocalId),
    capture_layout: collections.OptionalId(layout.Idx),
    on_drop: ErasedCallableOnDrop,
    /// Explicit retain callback for copying the inline capture.
    on_copy: ErasedCallableOnDrop = .none,
    /// Frozen callbacks see the runtime prefix too, without a hot-reload adapter.
    frozen_capture_layout: collections.OptionalId(layout.Idx) = .none,
    /// Optional local containing a consumed erased callable allocation to
    /// repack. The local itself is present statically, but its runtime value
    /// may be null when an ABI caller declined to transfer ownership.
    ///
    /// When present, this statement returns a unique erased callable with
    /// the new proc/drop/capture. If `reuse_unique` is true, ARC proved the
    /// consumed allocation is uniquely owned at the statement. Otherwise,
    /// consumers must runtime-check uniqueness and take the fresh allocate
    /// path when the old allocation is shared.
    reuse: collections.OptionalId(LocalId) = .none,
    reuse_unique: bool = false,
    /// Set after ARC on a packing whose callable never outlives the frame
    /// building it (design.md "Frame Callables"): the callable lives in
    /// storage the procedure reserves for this statement, with the frame
    /// marker as its reference count, so retains and releases of it do
    /// nothing. Its capture record stays with the `capture` local, which
    /// releases it where the callable dies. A frame packing has no `reuse`.
    frame: bool = false,
};

/// The byte offset of word `index` of a type table whose words are
/// `ptr_bytes` wide. The table's producer writes
/// each word here and every consumer of `DynOp.table_entry` reads it here, so
/// this is the one place the table format names a word's position.
pub fn tableEntryOffset(index: u32, ptr_bytes: u32) u32 {
    return index * ptr_bytes;
}

/// How a `DynOp.count_field` changes the reference count its field holds.
pub const FieldCountChange = enum(u8) { retain, release };

/// One operation of a `CFStmt.dyn` statement, stored out of line (design.md
/// "Dynamic Values In LIR", "Type Descriptors", "Dictionaries").
///
/// Descriptor, plan, and type table operands are locals of `opaque_ptr`
/// layout: a `static_data` read, or a word of the procedure's type table
/// (`table_entry`). Descriptors, plans, and tables are immortal static data
/// and never reference counted. A field or variant is named by its position
/// (`DynIndex`), never by its name.
///
/// Ownership: an operation that defines a `view` target borrows the target
/// from its `base` operand, as an `assign_ref` of a component does; `copy`
/// makes its target an alias of `src`, as an `assign_ref` of a local does;
/// `record`, `tuple`, `tag`, `list`, and `box` consume their value operands
/// into the target, as `assign_struct`, `assign_tag`, and `assign_list` do;
/// `eq`, `hash`, `inspect`, and `tag_discriminant` borrow their value
/// operands; `call_erased` consumes `args` and borrows `closure`, or
/// consumes one unit of it when the call is owned (`reuse_closure`).
pub const DynOp = union(enum) {
    /// Allocate the procedure's dynamic frame region and set the address of
    /// every `frame` dynamic local. Exactly one per procedure with such
    /// locals, after every operation its descriptors depend on and before any
    /// use of those locals. Has no target.
    frame_alloc,

    // -- Type tables --

    /// Word `index` of the type table at `table` (an `opaque_ptr` local),
    /// read at `tableEntryOffset(index, pointer width)`. A table is
    /// immutable static data, so every read of a word yields the same value:
    /// a descriptor, a plan, or another table (target `opaque_ptr`), an
    /// immortal dictionary or literal thunk (target `erased_callable`), or a
    /// field's or variant's position (target `u32`, the word's low 32 bits
    /// on a little-endian target, whatever its pointer width). The target
    /// holds the word as a `static_data` literal read holds its value: image
    /// data, whose reference counting `immortal_locals` elides.
    table_entry: struct { table: LocalId, index: u32 },

    // -- Values --

    /// Copy `desc.size` bytes from `src` to the target. Reference counts are
    /// separate (`incref`/`decref` of the target as of any alias).
    copy: struct { src: LocalId, desc: LocalId },
    /// Field `field_index` (its semantic index) of the record or tuple
    /// `base` described by `desc`. The target is a `view` dynamic local, or
    /// a closed local the field's bytes are loaded into.
    field_addr: struct { base: LocalId, desc: LocalId, field_index: DynIndex },
    /// Retain or release the value field `field` (its index in `base`'s
    /// ownership shape, as `RefOp.field` names it) of the record or tuple
    /// `base` stores, in the slot itself: where the slot is a recursion box,
    /// the count that changes is the box's. Set only by ARC emission, which
    /// releases a field of a dying product that nothing took and retains one
    /// that a product keeps when its unit moves. Has no target.
    count_field: struct { base: LocalId, field: u32, change: FieldCountChange },
    /// Element `index` (a `u64` local) of the list `list`, whose elements
    /// `elem_desc` describes. The caller has checked the bound.
    list_item_addr: struct { list: LocalId, elem_desc: LocalId, index: LocalId },
    /// The payload of the box `box`, whose payload `desc` describes.
    box_payload_addr: struct { box: LocalId, desc: LocalId },
    /// The discriminant (target: `u32`) of the tag union `base`.
    tag_discriminant: struct { base: LocalId, desc: LocalId },
    /// Payload `payload_index` of the active tag in `base`, selected by its
    /// stored discriminant. The producer has established that this tag holds
    /// the target's payload type (a matched arm or a known constructor).
    /// The only payload of a tag whose payload can hold refcounted data is
    /// read by `assign_ref` `tag_payload_struct` instead, an
    /// ownership-complete projection (design.md "Resources Over Layouts").
    tag_payload_addr: struct { base: LocalId, desc: LocalId, payload_index: u32 },
    /// Build the record or tuple `desc` describes from `fields`, given in
    /// semantic index order.
    record: struct { desc: LocalId, fields: LocalSpan },
    /// Build the record `desc` describes from the record `base`, which
    /// `base_desc` describes, by the update plan `plan` (an `opaque_ptr`
    /// local; `boxy_runtime.desc.update_value_flag`): each field the plan
    /// gives a value takes that one of `values`, and every other field the
    /// base's field the plan names. The operation consumes the base before
    /// it returns and moves the replacements into the result. Supply their
    /// ownership before entry: a replacement may borrow from the base.
    record_update: struct { base: LocalId, base_desc: LocalId, desc: LocalId, plan: LocalId, values: LocalSpan },
    /// Build the variant whose discriminant is `discriminant` of the tag
    /// union `desc` describes from `payloads`.
    tag: struct { desc: LocalId, discriminant: DynIndex, payloads: LocalSpan },
    /// Build a list of `elems`, whose elements `elem_desc` describes.
    list: struct { elem_desc: LocalId, elems: LocalSpan },
    /// Box `payload`, which `desc` describes.
    box: struct { desc: LocalId, payload: LocalId },
    /// Structural equality (target: `Bool`) honoring nominal overrides.
    eq: struct { lhs: LocalId, rhs: LocalId, desc: LocalId },
    /// Structural hashing of `value` into `hasher` (target: the hasher's
    /// layout) honoring nominal overrides.
    hash: struct { hasher: LocalId, value: LocalId, desc: LocalId },
    /// `Str.inspect` rendering (target: `Str`) honoring nominal overrides.
    /// `names` (an `opaque_ptr` local) is the names block of `desc`'s type,
    /// which holds its labels and tag names (`boxy_runtime.desc.Names`;
    /// null for a type with neither).
    inspect: struct { value: LocalId, desc: LocalId, names: LocalId },
    /// Call the erased callable `closure` in the uniform erased-callable ABI:
    /// `args` holds the complete packed argument block, or is null for no
    /// arguments. A single argument may supply the block directly: its bytes
    /// have the same size and alignment, at offset zero. Such an operand must
    /// have frame or caller-provided storage, not be a dynamic view that a
    /// deferred call's pre-call releases can invalidate. ARC consumes that
    /// operand's ownership unit as usual. The result is written to the target.
    call_erased: struct {
        closure: LocalId,
        args: ?LocalId,
        /// Set by ARC emission, never by lowering: the call transfers one
        /// ownership unit of `closure`'s allocation to the callee through the
        /// erased ABI's reuse channel, because that unit dies at the call
        /// (design.md "Destination-Passing Results and Allocation Reuse").
        /// A deferred transferring call's pending record transfers the unit
        /// when the call is driven.
        reuse_closure: bool = false,
        /// The local whose ownership unit a transfer moves, which denotes
        /// `closure`'s allocation (`lir/erased_owner.zig`). Absent names
        /// `closure` itself.
        reuse_source: collections.OptionalId(LocalId) = .none,
        /// The call's result holds exactly one erased-callable slot, so the
        /// callee can repack a transferred allocation as its result. Such a
        /// call is solved as demanding its closure's unit.
        result_reuse: bool = false,
        /// Set by ARC emission on a call whose value the procedure returns:
        /// the call is left pending instead of made, owning one reference to
        /// `closure` and the argument record (design.md "Deferred Erased
        /// Calls"). The target holds no value until a `drive` replaces it.
        deferred: bool = false,
        /// Set by the tail-drive pass: where calls pending after this
        /// statement are run.
        drive: PendingDrive = .none,
    },
    /// An erased callable of `proc` (an `erased_record` procedure) whose
    /// capture is the dynamic record `capture`, consumed. The record's first
    /// word is its own descriptor and its second the allocation's capture
    /// capacity (design.md "Function Values"); the callable's `on_drop` is
    /// the runtime's shared capture drop, which releases the record through
    /// the first word. `reuse` is a consumed erased-callable allocation the
    /// runtime repacks in place when it is unique (or `reuse_unique` says
    /// ARC proved it) and the record fits its capacity; otherwise the
    /// callable is a fresh allocation and `reuse` is released. Its runtime
    /// value may be null, which transfers nothing.
    ///
    /// Set after ARC on a closure whose callable never outlives its frame
    /// (design.md "Frame Callables"): `frame` is a `frame_callable` local,
    /// the callable is built in its storage with the frame marker as its
    /// reference count, and its capture record stays with `capture`, which
    /// releases it where the callable dies. Such a closure has no `reuse`.
    ///
    /// With `heap_if_refcounted`, the placement is decided at run time from
    /// the capture record's descriptor: the callable is built in `frame`
    /// when the record holds no reference-counted data, and as a fresh
    /// allocation otherwise, which takes over the record's references. Every
    /// retain, release and transfer ARC placed for the callable stays, so a
    /// heap callable is handled exactly as one built without `frame`; on a
    /// frame callable they find the frame marker and do nothing. Such a
    /// closure has no `reuse`.
    closure: struct { proc: LirProcSpecId, capture: LocalId, reuse: ?LocalId = null, reuse_unique: bool = false, frame: ?LocalId = null, heap_if_refcounted: bool = false },
    /// A `for` loop's step slot (design.md "Loop Step Slots"): the target, an
    /// owned `erased_callable` local, is an empty erased callable in storage
    /// of the statement's own, which the backend reserves in the frame with
    /// room for `capacity` capture bytes (the hot-reload header included),
    /// laid out as a frame callable's. Its refcount word is
    /// `utils.REFCOUNT_SLOT_UNIQUE` and the word before it holds the
    /// capacity. The loop hands the slot to the call producing its iterator
    /// as that call's reuse allocation; a packing that does not fit it
    /// allocates on the heap and releases it. Releasing a slot's last
    /// reference drops its capture and frees nothing.
    erased_slot: struct { capacity: u32 },
    /// A `view` dynamic target over the bytes at `address` (an `opaque_ptr`
    /// local), which the target's descriptor describes; it borrows from
    /// whatever owns those bytes: `owner`, the local holding an ownership
    /// unit of the allocation the bytes are in (an erased worker's reuse
    /// argument for its capture record), or the address when the procedure
    /// holds no unit of them.
    view: struct { address: LocalId, owner: ?LocalId = null },
    /// The value `src` (borrowed) rebuilt as an owned value by the coercion
    /// plan `plan` (an `opaque_ptr` local; `boxy_runtime.desc.AdaptPlan`),
    /// which converts between two descriptors of one type whose record
    /// fields may differ in storage (design.md "Field Kinds"): a field the
    /// destination stores in a presence slot is wrapped `#Present`, and a
    /// presence slot it stores inline is unwrapped; the program crashes
    /// when that slot is `#Missing`. A tag row the destination widens is
    /// re-tagged by the plan's discriminants (design.md "Sealed Result
    /// Rows"); a conversion between two closed types is a static conversion
    /// worker instead.
    adapt: struct { src: LocalId, plan: LocalId },
};

/// An integer operand of a dynamic operation: a value lowering knows, or a
/// `u32` local holding a type table word (design.md "Type Tables"), for a
/// position a generic body's instantiation fixes.
pub const DynIndex = union(enum) {
    immediate: u32,
    local: LocalId,
};

/// The fields of `CFStmt.decref_if_initialized` other than its condition,
/// value, and successor, stored out of line (see `StmtRowId`).
pub const DecrefIfInitializedData = struct {
    cond_mask: u64 = 1,
    rc: RcHelper,
    atomicity: RcAtomicity = .atomic,
};

/// Single statement/control-flow language for all lowered code.
pub const CFStmt = union(enum) {
    init_uninitialized: struct {
        target: LocalId,
        next: CFStmtId,
    },
    assign_ref: struct {
        target: LocalId,
        op: RefOp align(4),
        /// The ownership facts ARC stamps on the read; `none` when it stamps
        /// none.
        extra: StmtRowId(RefExtra) = .none,
        next: CFStmtId,
    },
    assign_literal: struct {
        target: LocalId,
        value: LiteralValue,
        next: CFStmtId,
    },
    assign_call: struct {
        target: LocalId,
        proc: LirProcSpecId,
        args: LocalSpan,
        /// The fields most calls leave unset; `none` when all of them are.
        extra: StmtRowId(CallExtra) = .none,
        /// Producer-proven self-tail site, linked for procedure finalization.
        /// Consumed before ARC; no backend tail-call inference is required.
        tail_call: TailCallLink = .none,
        next: CFStmtId,
    },
    assign_call_erased: struct {
        target: LocalId,
        data: StmtRowId(ErasedCallData),
        next: CFStmtId,
    },
    assign_packed_erased_fn: struct {
        target: LocalId,
        data: StmtRowId(PackedErasedFnData),
        next: CFStmtId,
    },
    assign_low_level: struct {
        target: LocalId,
        op: LowLevel,
        /// The operation's reference-count effect, stored out of line.
        rc_effect: StmtRowId(LowLevel.RcEffect),
        /// The fields only particular operations set; `none` when none is.
        extra: StmtRowId(LowLevelExtra) = .none,
        args: LocalSpan,
        next: CFStmtId,
    },
    assign_list: struct {
        target: LocalId,
        elems: LocalSpan,
        next: CFStmtId,
    },
    assign_struct: struct {
        target: LocalId,
        /// One per field in checked field order; none when the target's
        /// layout is zero-sized, which stores no field.
        fields: LocalSpan,
        /// Set by ARC when the aggregate is a borrow of its single
        /// refcounted operand: it holds no unit, and the operand keeps its
        /// own.
        borrowed: bool = false,
        next: CFStmtId,
    },
    assign_tag: struct {
        target: LocalId,
        variant_index: u32,
        discriminant: u32,
        payload: ?LocalId,
        /// Set by ARC when the tag is a borrow of its refcounted payload: it
        /// holds no unit, and the payload keeps its own.
        borrowed: bool = false,
        next: CFStmtId,
    },
    store_struct: struct {
        dest: LocalId,
        struct_layout: layout.Idx,
        fields: LocalSpan,
        next: CFStmtId,
    },
    store_tag: struct {
        dest: LocalId,
        tag_layout: layout.Idx,
        variant_index: u32,
        discriminant: u32,
        payload: ?LocalId,
        next: CFStmtId,
    },
    set_local: struct {
        target: LocalId,
        value: LocalId,
        mode: SetLocalWriteMode,
        /// Set by ARC on an `initialize_join_param` write.
        param_unit: JoinParamUnit = .moved,
        next: CFStmtId,
    },
    debug: struct {
        message: LocalId,
        next: CFStmtId,
    },
    expect: struct {
        condition: LocalId,
        /// Present only in test-plan LIR. Other lowering modes retain the
        /// ordinary host notification behavior for a failed inline expect.
        site: ?ExpectSiteId = null,
        next: CFStmtId,
    },
    /// The Err arm of a `?` operator used directly inside a top-level expect.
    /// Fails the enclosing expect with the runtime-built message (which
    /// includes the rendered Err value). This is terminal.
    expect_err: struct {
        message: LocalId,
        /// Source region of the `?` expression, for failure reporting.
        region: base.Region,
    },
    /// An operation on dynamic values, descriptors, or type tables
    /// (`DynOp`). `target` is null only for `frame_alloc` and `count_field`.
    dyn: struct {
        target: ?LocalId,
        data: StmtRowId(DynOp),
        next: CFStmtId,
    },
    /// Compiler-generated impossible execution path. This is terminal.
    runtime_error: void,
    /// Pattern coverage failed during compile-time evaluation. This is
    /// terminal: it crashes, and compile-time finalization reports the crash
    /// as the empirical failure of `checked_site` in module `owner`.
    comptime_exhaustiveness_failed: struct {
        owner: LoweringModuleId,
        checked_site: ?CheckedExhaustivenessSiteId,
    },
    incref: struct {
        value: LocalId,
        rc: RcHelperRef,
        count: u32 = 1,
        atomicity: RcAtomicity = .atomic,
        next: CFStmtId,
    },
    decref: struct {
        value: LocalId,
        rc: RcHelperRef,
        atomicity: RcAtomicity = .atomic,
        next: CFStmtId,
    },
    /// Conditionally release a payload that may or may not have been initialized
    /// on this path. This is an ARC statement, not a user-control-flow
    /// statement: `cond` is the explicit compiler-produced presence proof, and
    /// consumers lower the single statement to "if cond then decref value".
    decref_if_initialized: struct {
        cond: LocalId,
        value: LocalId,
        data: StmtRowId(DecrefIfInitializedData),
        next: CFStmtId,
    },
    free: struct {
        value: LocalId,
        rc: RcHelperRef,
        atomicity: RcAtomicity = .atomic,
        next: CFStmtId,
    },
    switch_stmt: struct {
        cond: LocalId,
        branches: CFSwitchBranchSpan,
        default_branch: CFStmtId,
        /// Explicit provenance from lowering: this switch's default branch is
        /// expected to be cold. Backends may use this for branch weights or
        /// block placement, but must not infer it from source names or shapes.
        default_is_cold: bool = false,
        /// Common continuation used by structured branch-result switches. Direct
        /// lowering must provide this when branch bodies reach one exact shared
        /// suffix within the same control-flow region. `null` means there is no
        /// such same-region suffix; branches may still converge across a join.
        /// ARC insertion uses the continuation to release branch-local owned
        /// values before the shared suffix.
        continuation: ?CFStmtId = null,
    },
    /// Branch on a condition that is compiler-proven to describe whether
    /// `payload` has been initialized. The initialized branch may read
    /// `payload`; the uninitialized branch may not. ARC insertion and
    /// certification consume this explicit relationship instead of inferring it
    /// from field names, tag shapes, or backend codegen.
    switch_initialized_payload: struct {
        cond: LocalId,
        cond_mask: u64 align(4) = 1,
        payload: LocalId,
        uninitialized_is_cold: bool = false,
        initialized_branch: CFStmtId,
        uninitialized_branch: CFStmtId,
    },
    /// Runtime string-pattern match. On the match edge this initializes every
    /// captured local in `steps` as a borrowed `Str` view into `source`; on the
    /// miss edge no capture locals are initialized.
    str_match: struct {
        source: LocalId,
        /// The pattern, stored out of line.
        data: StmtRowId(StrMatchData),
        on_match: CFStmtId,
        on_miss: CFStmtId,
    },
    /// Ordered runtime string-pattern match set over one source. This is the
    /// multi-arm form of `str_match`: arms are attempted in order, the first
    /// successful arm takes its `on_match` edge, and if every arm misses the
    /// common `on_miss` edge is taken.
    str_match_set: struct {
        source: LocalId,
        arms: StrMatchArmSpan,
        on_miss: CFStmtId,
    },
    join: struct {
        id: JoinPointId,
        params: LocalSpan,
        /// The join's retained units and maybe-uninitialized locals; `none`
        /// when it has neither.
        extra: StmtRowId(JoinExtra) = .none,
        body: CFStmtId,
        remainder: CFStmtId,
    },
    jump: struct {
        target: JoinPointId,
    },
    ret: struct {
        value: LocalId,
    },
    crash: struct {
        msg: CrashMessage,
        /// Set when this crash is code checking rejected and already
        /// reported: compile-time evaluation that reaches it discards the
        /// result instead of reporting the problem a second time.
        checked_error: bool = false,
        /// What the crash reports beyond `msg`; `none` when it reports
        /// nothing more.
        extra: StmtRowId(CrashExtra) = .none,
    },
};

/// The crash message of a `comptime_exhaustiveness_failed` statement. Every
/// backend and the interpreter crash with it, so a compile-time evaluation
/// and a build of the same code fail identically; compile-time finalization
/// reports the failure by its checked site instead.
pub const comptime_exhaustiveness_failure_message = "non-exhaustive pattern match";

/// One compile-time value: its producer and the module owning it.
pub const ComptimeValueRef = struct {
    owner: LoweringModuleId,
    producer: ComptimeProducer,
};

/// What it means for generated code to fail at one statement, beyond
/// crashing there. Every identity but a literal producer's stays meaningful in
/// every compilation of the program (`LirStore.failureMeaning`): a module is
/// named by the identity its lowering gives it
/// (`LirStore.lowering_module_identities`), which a program's table reads back
/// as a checked key (`Program.Result.meaningByCheckedKey`).
pub const FailureMeaning = union(enum) {
    /// Code checking rejected and already reported.
    checked_error,
    /// A literal conversion rejecting the literal at CIR node `node`.
    literal_rejection: struct {
        module: [32]u8,
        node: u32,
        kind: LiteralRejectionKind,
    },
    /// An exhaustiveness failure at a checked site.
    exhaustiveness: struct {
        module: [32]u8,
        checked_site: ?CheckedExhaustivenessSiteId,
    },
    /// A read of a compile-time value whose producer failed.
    failed_value: struct {
        module: [32]u8,
        producer: ComptimeProducer,
    },
};

/// The local whose ownership unit an erased call transfers when its closure
/// dies at the call: the explicit reuse source, or the closure itself.
pub fn erasedCallOwner(assign: anytype) LocalId {
    return assign.reuse_source.get() orelse assign.closure;
}

/// What a procedure body contains, recorded by whoever emitted its statements.
///
/// Every later pass that rewrites one shape selects its procedures by these
/// shapes instead of opening every body to look for the shape. A shape flag is a
/// superset: it may be set for a body the pass then finds nothing to rewrite
/// in, but a body the pass would rewrite always carries the shape flag. The LIR
/// store sets the statement-level shapes as statements are appended, the
/// lowering sets the layout-dependent ones at its call sites, and a pass that
/// introduces a shape into a body it rewrites sets that shape's flag itself.
/// Debug builds verify the superset property by also running each pass on
/// the procedures its shapes excluded.
pub const ProcShapes = packed struct(u32) {
    /// A direct call to the procedure itself, in any position.
    self_call: bool = false,
    /// A loop: a join reached again by a back edge, whether lowered from a
    /// source loop or built by a tail-recursion rewrite.
    loop: bool = false,
    /// A direct call whose result has an interned layout, which is the only
    /// kind of layout a by-memory aggregate can have.
    interned_call_result: bool = false,
    /// A direct call whose result is a string.
    str_call: bool = false,
    /// A local assigned static data (a static-data literal, or a word of a
    /// type table) or a packed byte literal.
    static_literal: bool = false,
    /// A box allocation.
    box_box: bool = false,
    /// An arithmetic op from the checked behavior families.
    checked_arithmetic: bool = false,
    /// A switch statement.
    switch_stmt: bool = false,
    /// A join point with at least one parameter.
    join_param: bool = false,
    /// A join point with a parameter of interned or zero-sized layout, the
    /// only layouts a struct, tag union or unit parameter can have.
    join_aggregate_param: bool = false,
    /// A struct construction.
    struct_build: bool = false,
    /// A tag construction.
    tag_build: bool = false,
    /// An equality or ordering comparison of fixed-width unsigned integers of
    /// at most 64 bits, the only comparison a value-range proof can decide.
    unsigned_compare: bool = false,
    /// A SIMD byte concat-shift, whose count a value-range proof can fix.
    simd_concat_shift: bool = false,
    /// A checked integer division or remainder, whose divisor a value-range
    /// proof can show nonzero.
    checked_division: bool = false,
    /// A local assigned a string literal.
    str_literal: bool = false,
    /// An erased call, whose reuse source is resolved once every rewrite
    /// before ARC has run.
    erased_call: bool = false,
    /// A function value packing, which may be built in its frame, or a loop
    /// step slot, which is.
    erased_pack: bool = false,
    /// A 128-bit division, remainder or modulo, or a Dec multiplication,
    /// whose operand may be a literal (`LirStore.isLiteralOperandCandidate`).
    literal_operand_arithmetic: bool = false,
    /// A 128-bit integer or Dec literal, which such an operation may take as
    /// an operand.
    wide_literal: bool = false,
    reserved: u12 = 0,

    pub fn merged(self: ProcShapes, other: ProcShapes) ProcShapes {
        return @bitCast(@as(u32, @bitCast(self)) | @as(u32, @bitCast(other)));
    }
};

/// The parameter positions whose ownership modes ARC solves, one bit each.
/// Every refcounted parameter at a later position is owned.
pub const ParamMask = u16;
/// Number of parameter positions a `ParamMask` represents.
pub const tracked_param_count = @bitSizeOf(ParamMask);

/// Lowered proc specification rooted either at a statement body or at explicit
/// hosted-proc metadata.
pub const LirProcSpec = struct {
    name: Symbol,
    /// Content identity; every symbol emitted for this procedure derives from it.
    identity: ProcIdentity,
    /// Session-local code-generation provenance, not semantic identity.
    /// Compare only inside the same LIR producer domain, with matching target
    /// and emission policy; equal revisions across separate lowers prove nothing.
    native_code_revision: u64 = 0,
    args: LocalSpan,
    /// Hidden erased-callable ownership input. Every erased-callable ABI proc
    /// records its final argument here, regardless of whether its result can
    /// reuse the allocation. Its local has erased-callable layout so ARC always
    /// consumes a non-null transfer; its runtime pointer may be null when the
    /// caller declines reuse. Internal Roc-ABI destination variants preserve
    /// this marker when they forward the same input.
    erased_reuse_arg: collections.OptionalId(LocalId) = .none,
    /// Packed explicit-argument layout required by the erased-callable ABI.
    erased_call_args: collections.OptionalId(ErasedCallArgsPlanId) = .none,
    /// Complete producer-authored inventory, unique and sorted by LocalId.
    /// Passes adding fresh locals must preserve this ordering.
    frame_locals: LocalSpan = LocalSpan.empty(),
    join_points: JoinPointSpan = JoinPointSpan.empty(),
    body: collections.OptionalId(CFStmtId) = .none,
    /// Where the body's rows lie, from lowering until the procedure-local
    /// rewrites finish (`LirStore.procBodyChunks`); empty otherwise.
    body_chunks: BodyChunkSpan = BodyChunkSpan.empty(),
    ret_layout: layout.Idx,
    /// Hidden capture-pointer parameter for an erased callable procedure.
    erased_capture_arg: collections.OptionalId(LocalId) = .none,
    /// For a procedure whose result is dynamic (`ret_layout` is the dynamic
    /// layout): the `result` dynamic local addressing the storage the caller
    /// passes after the explicit arguments.
    dyn_result: collections.OptionalId(LocalId) = .none,
    abi: ProcAbi = .roc,
    /// The emission unit a direct call must share with this procedure to
    /// demand an ownership variant of it.
    emission_unit: EmissionUnit = .program,
    /// This closed proc exists only so target static-data materialization can
    /// execute its exact post-layout construction. Runtime backends register
    /// and emit only ordinary procedures.
    is_static_initializer: bool = false,
    /// Hosted call ABI metadata, when this proc is provided by the platform.
    hosted: OptionalHostedProc = .none,
    /// The procedure is supplied by another emission unit. Its `rc_*` fields
    /// carry the ownership facts declared by that unit.
    external: bool = false,
    /// For a procedure whose identity names its template by site rather than
    /// content (`Mono.FnTemplate.site_identity`): its identity together with
    /// its module's content key, which names its code. Cached code of the
    /// procedure is taken and placed only under an equal code key; a null key
    /// means the identity names the code. Set in every program whose code a
    /// pack can hold (`CheckedPipeline.TargetConfig.site_code_keys`), whether
    /// or not it uses the object cache.
    code_key: ?[32]u8 = null,
    /// A procedure with a code key that code without one can call: a member
    /// of a lambda set in such a procedure's signature, or an app function
    /// such a procedure's code reaches. That code keeps its identity across
    /// an edit of this procedure's body, so cached copies of it call this
    /// procedure's current body; ARC pins its base signature to the one its
    /// types determine (`Lowerer.markStableSignatures`).
    stable_signature: bool = false,
    /// Set with `external` on a procedure another object of the same link
    /// defines (design.md "Per-Module Output"): it has no body here, its
    /// symbol (`ProcIdentity.writeSymbolName`) is an undefined reference the
    /// linker resolves, and callers reach it with the backend's own Roc
    /// convention, exactly as they reach a procedure compiled beside them.
    /// Its `rc_*` fields carry the signature the defining object solved.
    linked: bool = false,
    /// A procedure this object defines for other objects of the link: its
    /// symbol has global binding and it is a root of reachability and ARC.
    exported: bool = false,
    /// Set by `.boxy` lowering on a worker another module's object may call:
    /// an exported worker of a module unit, or a program's worker of the
    /// kinds a module unit exports. ARC selects the same cross-unit base and
    /// outcome conventions whether or not the worker has a linker export.
    module_worker: bool = false,
    /// Exact self-tail sites produced by LIR construction, consumed by TRMC/TCE.
    tail_calls: OptionalTailCalls = .none,
    /// Set by the tail-drive pass on an erased-callable procedure with an
    /// `unless_caller_drives` statement: its entry records whether the
    /// erased-call runtime made the call.
    reads_caller_drives: bool = false,
    /// Set by the tail-drive pass on a procedure with a statement that defers
    /// an erased call or makes a call that can leave one pending. The
    /// procedure has a pending cell: its caller's (`takesPendingCell`), the
    /// runtime's, or one in its own frame.
    uses_pending_cell: bool = false,
    /// Producer-owned tail-drive summary. Cached bodies retain this fact so
    /// callers make a pending erased call before reading its result, and
    /// pass the cell it goes in (`takesPendingCell`).
    may_leave_pending: bool = false,
    /// Tail-recursion rewrite applied by the TRMC pass, if any.
    tail_transform: TailTransform = .none,
    /// Set by ARC on every procedure that makes or receives a same-SCC tail
    /// call; procedures connected by such calls share one identity. A value
    /// passed in memory to a frame-replacing call cannot live in the frame
    /// being replaced, so a backend that passes arguments that way gives
    /// every member of a group one storage contract for them.
    tail_group: collections.OptionalId(TailGroupId) = .none,
    /// Whether this procedure takes a tail carry (`takesTailCarry`). ARC sets
    /// it on dynamic-parameter members of a group that relocates storage.
    /// Wholly forwarding groups need no owner to pass or release. A body-less
    /// `external` proc gets the value its object published, because the
    /// group is a fact of bodies only the defining unit holds.
    tail_carry: bool = false,
    /// What the body contains, for pass admission.
    shapes: ProcShapes = .{},
    /// Explicit native-stack probing requirement for this proc.
    stack_probe: StackProbe = .default,
    /// Final ARC ownership signature persisted for indirect runtime dispatch.
    /// Ordinary direct calls have this information in their rewritten call
    /// sites.
    rc_borrowed_params: u64 = 0,
    rc_ret_borrowed: bool = false,
    rc_ret_lenders: u64 = 0,
    /// The uniqueness facts ARC solved for a base proc, which its callers'
    /// uniqueness inference reads: borrowed positions the body only reads,
    /// a return (or returned fields) whose allocation has count 1, and the
    /// parts of the return that are unique when particular arguments were
    /// passed unique dying values (each entry an `RcRetCondition`). An
    /// object-cache entry carries them, and a body-less `external` proc gets
    /// them back, so callers of a cached proc compile as they would against
    /// its body.
    rc_read_only_params: u16 = 0,
    /// The owned parameter positions whose unit may reach a runtime
    /// uniqueness check in the body (`arc_sig.RcSig.checked_params`). A
    /// caller holding a borrow of such an argument across the call detaches
    /// the borrow so the argument arrives unshared; an object-cache entry
    /// carries the mask so callers of a cached proc detach as they would
    /// against its body.
    rc_checked_params: u16 = 0,
    rc_ret_unique: bool = false,
    rc_ret_unique_fields: u64 = 0,
    rc_ret_conditions: U32Span = U32Span.empty(),
    /// The refcounted ownership slots of product parameters that the body
    /// never reads (design.md "Borrowed Read Slots"): for each such position,
    /// the position, the slot count, then the slots. A borrowed position's
    /// caller may have given them away before the call, and an owned
    /// position receives no unit of them. A body-less `external` proc gets
    /// the ones its object published.
    rc_param_unread_slots: U32Span = U32Span.empty(),
    /// The outcome table this procedure's object publishes (design.md
    /// "Outcome-Conditioned Argument Restitution", emission units), as one
    /// discriminant word and one restituted-parameter mask word per row,
    /// sorted by discriminant; empty when it publishes none. ARC sets it on a
    /// published exported worker, and a body-less `external` proc gets it back
    /// from the export record. Where the table hands something back
    /// (`outcomeTableHasVariant`), the object always emits an
    /// outcome-restitution variant, which a call in any unit may demand
    /// (`ProcIdentity.ownershipVariant` names it). Any other table describes
    /// this procedure as it is.
    rc_outcomes: U32Span = U32Span.empty(),
    /// Bit `i` set: parameter `i` is a function value this procedure never
    /// lets outlive its call (design.md "Frame Callables"), so a caller may
    /// pass it a callable built in the caller's own frame. Solved after ARC
    /// for a procedure with a body (`FrameCallables.solveParams`); a
    /// body-less `external` proc gets the mask its object published.
    nonescaping_fn_params: u64 = 0,
    /// Bit `i` set: some call may hand parameter `i`'s callable over to
    /// its callee through the erased ABI's reuse channel, whose body then
    /// finds the captures unshared when the callable dies there. A caller
    /// keeps a callable whose captures hold reference-counted data on the
    /// heap for such a parameter, so a capture the body updates is still
    /// updated in place. Solved and published with `nonescaping_fn_params`.
    capture_reuse_fn_params: u64 = 0,

    comptime {
        std.debug.assert(@sizeOf(LirProcSpec) == 256);
    }

    /// The body ARC analyzes and places reference counts in. A static
    /// initializer is construction-only LIR that the static data
    /// materializer evaluates and no backend emits, so nothing calls it and a
    /// reference count in it would never run: ARC sees it as having none.
    pub fn arcBody(self: *const LirProcSpec) ?CFStmtId {
        return if (self.is_static_initializer) null else self.body.get();
    }

    /// Whether direct calls pass this procedure the cell it leaves a pending
    /// call in, as a hidden parameter after every other. Only Roc code calls
    /// such a procedure. One anything else can enter makes its own pending
    /// calls, and an erased-callable one reads the cell from its invocation.
    pub fn takesPendingCell(self: LirProcSpec) bool {
        return self.abi == .roc and self.may_leave_pending;
    }

    /// Whether this procedure takes a tail carry: a hidden parameter after
    /// its arguments and dynamic result holding the storage a frame-replacing
    /// call moved its dynamic arguments into, because their bytes lived in
    /// the frame it replaced. The procedure releases its carry when it
    /// returns, or transfers it on a `transfer` edge. Ordinary callers pass null.
    pub fn takesTailCarry(self: LirProcSpec) bool {
        return self.abi == .roc and self.tail_carry;
    }
};

test "a statement occupies one 32-byte slot" {
    // A statement's inline fields fit in 28 bytes beside its 4-byte-aligned
    // tag; larger payloads live in out-of-line rows (`StmtRowId`).
    try std.testing.expectEqual(@as(usize, 32), @sizeOf(CFStmt));
    try std.testing.expectEqual(@as(usize, 4), @alignOf(CFStmt));
}

test "Symbol size and alignment" {
    try std.testing.expectEqual(@as(usize, 8), @sizeOf(Symbol));
    try std.testing.expectEqual(@as(usize, 8), @alignOf(Symbol));
}

/// Original evaluated failure site, retained when a frozen value propagates a crash.
pub const ComptimeFailureOrigin = struct {
    loc: ?base.SourceLoc,
    region: ?base.Region,
};
