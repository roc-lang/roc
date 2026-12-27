//! This module defines the core data structures for representing types in the compiler's
//! Hindley-Milner type inference system. It includes:
//!
//! - `Var`: unique type variable identifiers
//! - `Descriptor`: the rank, mark, and structure of a type
//! - `Content`: the semantic meaning of a type (flex var, alias, function, record, etc.)
//! - `FlatType`: the 'flat' shape of a type (tuples, numbers, tag unions, etc.)
//! - `Alias`: nominal or structural type aliases
//! - `Func`, `Record`, `TagUnion`: structured type forms
//!
//! Special care is taken to keep memory layouts small and efficient. When modifying
//! these types, please consider their size impact and unification performance.
//!
//! Note: In other HM compilers (Elm, Roc Rust), marks are used to track intermediate
//! metadata around type variables. Here, we intentionally do _not_ use them. The
//! idea being that because marks are not used after type checking, if we store them
//! on the type descriptor, then that memory has to stay allocated until the end
//! of the program, even though they're not used! Instead, we allocate intermediate
//! data structures during type checking to do the job that marks do, then deallocate
//! after the phase, freeing that memory.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const numeral_mod = @import("numeral.zig");

const Ident = base.Ident;
const ModuleIdentity = base.ModuleIdentity;
const MkSafeList = collections.SafeList;
const MkSafeMultiList = collections.SafeMultiList;

test {
    // If your changes caused this number to go down, great! Please update it to the lower number.
    // If it went up, please make sure your changes are absolutely required!
    // A rank counts nested generalization scopes in 13 bits. Source nesting
    // scopes deeper than `Rank.deepest` is reported as a problem, and the
    // scopes past it are checked without being generalized
    // (`VarPool.pushRank`).
    try std.testing.expectEqual(32, @sizeOf(Descriptor));
    // The stored form: one word of kind, flags and rank, then the payload.
    try std.testing.expectEqual(4, @sizeOf(Descriptor.Word));
    try std.testing.expectEqual(16, @sizeOf(Descriptor.Row));
    try std.testing.expectEqual(28, @sizeOf(Content));
    try std.testing.expectEqual(24, @sizeOf(Alias));
    try std.testing.expectEqual(24, @sizeOf(FlatType));
    try std.testing.expectEqual(12, @sizeOf(Record));
    try std.testing.expectEqual(20, @sizeOf(NominalType)); // Increased from 16 due to source identity and opacity bits
    // A constraint keeps its name, callable, origin kind, and introducing
    // expression inline, plus one 4-byte slot whose meaning its kind
    // selects: a numeric literal's facts in the type store's
    // `numeral_infos`, an interpolation's metadata in its
    // `interpolation_metadata`, or the value a row variable's requirement is
    // about. A derived map's payload selection belongs to its callable's
    // class in the type store, not to each constraint. Expect effects live in
    // checker-owned slots because they belong to call occurrences, not copied
    // type constraints.
    try std.testing.expectEqual(20, @sizeOf(StaticDispatchConstraint));
    // Directed effect dependencies must survive type generalization,
    // instantiation, and cross-module copying, so they live with the function
    // payload rather than in checker-only side state.
    try std.testing.expectEqual(20, @sizeOf(Func));
}

test "source declaration checked constructors enforce packed statement capacity" {
    const max_alias_statement = SourceDecl.max_statement;
    const max_alias_decl = try SourceDecl.fromStatementWithBuiltinOriginChecked(max_alias_statement, true);
    try std.testing.expectEqual(@as(?u32, max_alias_statement), max_alias_decl.toOptional());
    try std.testing.expect(max_alias_decl.originIsBuiltin());

    try std.testing.expectError(
        error.OutOfMemory,
        SourceDecl.fromStatementWithBuiltinOriginChecked(max_alias_statement + 1, false),
    );

    const max_nominal_statement = NominalType.Source.max_statement;
    const max_nominal_decl = try SourceDecl.fromStatementWithBuiltinOriginChecked(max_nominal_statement, true);
    const max_nominal_source = try NominalType.Source.initChecked(max_nominal_decl, true, true);
    try std.testing.expect(max_nominal_source.sourceDecl().eql(max_nominal_decl));
    try std.testing.expect(max_nominal_source.isOpaque());
    try std.testing.expect(max_nominal_source.originIsBuiltin());

    const too_large_for_nominal = try SourceDecl.fromStatementChecked(max_nominal_statement + 1);
    try std.testing.expectError(
        error.OutOfMemory,
        NominalType.Source.initChecked(too_large_for_nominal, false, false),
    );
}

/// A type variable
pub const Var = enum(u32) {
    _,

    /// A safe list of type variables
    pub const SafeList = MkSafeList(Var);

    /// Debug representation of a type variable, panics on allocation failure
    pub fn allocPrint(self: Var, gpa: std.mem.Allocator) std.mem.Allocator.Error![]u8 {
        return try std.fmt.allocPrint(gpa, "#{d}", .{@backingInt(self)});
    }
};

/// Whether `a` and `b` are the same occurrence of a type: one variable, not
/// only two in one class (design.md "Class Comparisons").
pub fn sameOccurrence(a: Var, b: Var) bool {
    return a == b;
}

/// Whether `a` was created after `b`. A store numbers its variables in the
/// order it creates them.
pub fn createdAfter(a: Var, b: Var) bool {
    return @backingInt(a) > @backingInt(b);
}

/// A mapping from polymorphic type variables to concrete type variables
pub const VarMap = std.hash_map.HashMap(Var, Var, std.hash_map.AutoContext(Var), 80);

/// Checker decisions a descriptor carries alongside its content. A stored
/// descriptor's word packs them by kind (`Descriptor.FlagBits`): a new flag
/// must find room there.
pub const DescriptorFlags = packed struct(u16) {
    /// Checking rejected a static-dispatch obligation whose constraint function
    /// type is this equivalence class. The marker rides the class rather than a
    /// raw variable index, so every site whose constraint callable unified into
    /// the same class reports the same rejection. See design.md's "Static
    /// Dispatch In Monotype" section.
    static_dispatch_rejected: bool = false,
    /// Definition-site implicit annotation openness. Codec derivation may
    /// close this tail before generalization; fresh uses do not inherit it.
    annotation_tag_ext: bool = false,
    /// The class is a frozen copy of a settled ground instance that several
    /// uses share (design.md "Concrete dispatch replay"). Its descriptor
    /// never changes while checking: merges keep it, and writes aimed at a
    /// member detach that member instead.
    frozen: bool = false,
    /// This class is structure written below the root of a nominal
    /// declaration's backing, reached by opening that declaration rather than
    /// by substituting one of its formals. The declaration fixes this
    /// structure, so a nominal value never lifts into it. See design.md's
    /// "Declared Backing Structure" section.
    nominal_backing_structure: bool = false,
    /// An implicitly opened row of an annotated definition: the annotation
    /// bounds the definition, so the class may close or stay open but never
    /// gain a tag (design.md "Polarity"). Instantiation never copies it, so
    /// uses of the definition widen freely.
    bounded_row_ext: bool = false,
    /// A defaulting decision—literal defaulting or a specialization default
    /// materialization—chose this class's type: the class held a variable
    /// that was still undetermined when its default was committed. The
    /// checker keeps that variable's pre-default content, so diagnostics
    /// describe the type the program wrote rather than the default owner.
    /// See design.md's "Diagnostics About Defaulted Types" section.
    default_decided: bool = false,
    /// A placeholder for a requirement callable that a use's instantiation
    /// deferred copying (design.md "Whole-use replay"). It stands only in
    /// requirement records; the checker links it to the callable's copy
    /// before anything reads it, and reading it unlinked is a compiler bug.
    deferred_callable: bool = false,
    /// A tag row a host-boundary annotation (a hosted declaration or a
    /// `provides` definition) wrote. The host was compiled against this row's
    /// representation, so the row never joins a wider one (design.md "Row
    /// Joins"): a value carrying it is never widened, and whatever it flows
    /// into must have exactly this row. A copy of the row is the same host
    /// row, so instantiation carries the flag.
    host_fixed_row: bool = false,
    /// A record row extension that still stands for "this record, possibly
    /// lifted into a nominal type or given optional or defaulted fields it
    /// omits": a record construction's or record pattern's tail (design.md
    /// "Uncommitted Record Tails"). Meaningful only on a flex class; it never
    /// stands for a required or undetermined field and never relates to a
    /// rigid. Copies carry it, and a merge keeps it while the class is a flex.
    uncommitted_record_tail: bool = false,
    /// The class holds a copy instantiation made of an uncommitted record
    /// tail: the record of a use of a binding that quantified the tail. Such
    /// a class commits, or lets its record lift into a nominal type whose
    /// backing has exactly the record's fields and is stored like it, and
    /// absorbs no field (design.md "Uncommitted Record Tails"). Copies carry
    /// it, and a merge keeps it while the class is a flex.
    uncommitted_copy: bool = false,
    /// The class is an uncommitted record tail a record pattern minted, met
    /// by no tail a construction minted: the record is one its binding takes
    /// apart rather than builds. Only a diagnostic about the record reads it
    /// (design.md "Uncommitted Record Tails"). Copies carry it.
    record_pattern_tail: bool = false,
    /// An empty record or tag union an uncommitted tail committed to because
    /// its binding compared or hashed the record or tag union it ends, as a
    /// plain one (design.md "Methods On Open Rows"). Only the report of a use
    /// that makes it a nominal type reads it. Copies carry it.
    compared_plain: bool = false,
    /// A tag union an annotation or type declaration wrote. Annotated
    /// structure never lifts into a nominal type, whatever its row's tail
    /// (design.md "Uncommitted Record Tails"). Copies carry it and a merge
    /// keeps it if either side had it.
    annotation_tag_union: bool = false,
    /// An empty tag union that closes an inferred tag row: checking closed it
    /// (an exhaustive match, a closed tag pattern), no annotation did. The
    /// row is closed for every purpose, but its union may still lift into a
    /// nominal type whose backing fits, and the class generalizes like a
    /// variable so each use of a binding owns its copy (design.md
    /// "Uncommitted Tag Tails"). Copies carry it; a merge keeps it unless the
    /// other side is an empty tag union without it.
    uncommitted_tag_tail: bool = false,
    /// This class occurs as a tag row's suffix, including when another
    /// position of a scheme names the same variable as an ordinary value.
    requires_tag_row: bool = false,
    /// This class ends a record row that the program also names as a value:
    /// a record pattern's `..rest` binder, or a type variable an annotation
    /// writes after a record's `..`. Whatever it becomes must still be a
    /// record row (design.md "Record Row Variables"). Meaningful only on a
    /// flex or rigid class; copies carry it, and a merge keeps it while the
    /// class is a flex or rigid that is not an uncommitted record tail.
    requires_record_row: bool = false,

    /// The flags a copy of this class carries: those that describe its type.
    /// The others record what happened to this class itself—a rejection, a
    /// defaulting decision, a freeze, the annotation that opened its row, a
    /// deferred copy—and a copy is a new class none of that happened to.
    /// Instantiation carries these (and `annotation_tag_ext` when asked to
    /// preserve it), and so does a frozen replay copy, which stands for a
    /// fresh instance (design.md "Concrete dispatch replay").
    pub fn copied(self: DescriptorFlags) DescriptorFlags {
        // A rigid that is both a record's and a tag union's `..` is reported
        // (`Check.requireAnnotatedRowExtKind`, `validateSettledValueRows`),
        // and its copies are record rows.
        return .{
            .nominal_backing_structure = self.nominal_backing_structure,
            .host_fixed_row = self.host_fixed_row,
            .uncommitted_record_tail = self.uncommitted_record_tail,
            .uncommitted_copy = self.uncommitted_copy,
            .record_pattern_tail = self.record_pattern_tail,
            .compared_plain = self.compared_plain,
            .annotation_tag_union = self.annotation_tag_union,
            .uncommitted_tag_tail = self.uncommitted_tag_tail,
            .requires_tag_row = self.requires_tag_row and !self.requires_record_row,
            .requires_record_row = self.requires_record_row,
        };
    }

    /// The flags a successful relation of this class can observe: all but
    /// `default_decided`, which only the report for a failed requirement
    /// reads (design.md "Diagnostics About Defaulted Types").
    pub fn relational(self: DescriptorFlags) DescriptorFlags {
        var flags = self;
        flags.default_decided = false;
        return flags;
    }

    /// These flags with each one content of kind `kind` cannot hold cleared:
    /// a write that replaces a class's content keeps only the flags its new
    /// kind holds (`Descriptor.FlagBits`). A flex-only flag describes a
    /// row variable and a structure-only flag describes the structure it
    /// marks, so neither means anything once the class is the other.
    pub fn forKind(self: DescriptorFlags, kind: ContentKind) DescriptorFlags {
        var flags = self;
        if (kind != .flex and kind != .rigid) flags.requires_record_row = false;
        if (kind == .flex or kind == .rigid) {
            flags.host_fixed_row = false;
            flags.compared_plain = false;
            flags.annotation_tag_union = false;
            flags.uncommitted_tag_tail = false;
        }
        if (kind != .flex) {
            flags.uncommitted_record_tail = false;
            flags.uncommitted_copy = false;
            flags.record_pattern_tail = false;
        }
        return flags;
    }

    /// Whether any flag meaningful only on a flex is set: an uncommitted
    /// record tail's marks. A stored word holds them only on a flex
    /// (`Descriptor.FlagBits`).
    pub fn flexOnly(self: DescriptorFlags) bool {
        return self.uncommitted_record_tail or self.uncommitted_copy or self.record_pattern_tail;
    }

    /// Whether any flag meaningful only on structure is set: an empty tag
    /// union's tail mark, a host-boundary row, a compared plain commitment, or
    /// an annotated tag union. A stored word holds them on every kind but a
    /// flex or rigid (`Descriptor.FlagBits`).
    pub fn structureOnly(self: DescriptorFlags) bool {
        return self.host_fixed_row or self.compared_plain or
            self.annotation_tag_union or self.uncommitted_tag_tail;
    }
};

/// A type descriptor: the decoded view of one stored row (`Descriptor.Row`).
pub const Descriptor = struct {
    content: Content,
    rank: Rank,
    flags: DescriptorFlags = .{},

    /// The first word of a stored descriptor: what kind of content the class
    /// holds, its flags and its rank, so a reader that needs only those
    /// decodes nothing else.
    pub const Word = packed struct(u32) {
        kind: ContentKind,
        /// The class's flags and, on a flex, its `Flex.literal`, laid out by
        /// kind (`FlagBits`). Read and written through `flags`, `setFlags`
        /// and `literal`.
        bits: FlagBits,
        /// Generalization's marks (`Generalizer.generalize`): the class is one
        /// the running pass is generalizing, and the pass has adjusted its
        /// rank. A pass sets them and clears them before it returns, so both
        /// are false in every descriptor outside a pass. They are the pass's
        /// scratch, not part of the descriptor: nothing that copies,
        /// compares, journals or stores a descriptor sees one set.
        generalizing: bool = false,
        rank_adjusted: bool = false,
        rank: Rank,

        /// A word of kind `kind` holding `flags`, a flex's `literal` (`.none`
        /// for every other kind) and `rank`.
        pub fn init(kind: ContentKind, flags_: DescriptorFlags, literal_: Flex.Literal, rank: Rank) Word {
            std.debug.assert(kind == .flex or literal_ == .none);
            return .{ .kind = kind, .bits = FlagBits.pack(kind, flags_, literal_), .rank = rank };
        }

        /// The class's flags.
        pub fn flags(self: Word) DescriptorFlags {
            return self.bits.unpack(self.kind);
        }

        /// Whether the class is a record or tag union tail no use has
        /// committed: `uncommitted_record_tail` on a flex and
        /// `uncommitted_tag_tail` on an empty tag union.
        pub fn uncommittedTail(self: Word) bool {
            return switch (self.kind) {
                .flex => self.flags().uncommitted_record_tail,
                .empty_tag_union => self.flags().uncommitted_tag_tail,
                .alias, .field_presence, .err, .rigid, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union => false,
            };
        }

        /// Replace the class's flags, keeping a flex's literal and the
        /// unlisted-tags tail mark.
        pub fn setFlags(self: *Word, flags_: DescriptorFlags) void {
            const unlisted = self.bits.unlisted_tags_tail;
            self.bits = FlagBits.pack(self.kind, flags_, self.literal());
            self.bits.unlisted_tags_tail = unlisted;
        }

        /// Whether the class is the empty tag union that stands for the tags
        /// a non-exhaustive nominal declaration does not list yet (design.md
        /// "Non-Exhaustive Nominal Tag Unions"). It has no tags, so every
        /// post-check stage reads it as the empty tag union, but checking
        /// never closes, extends, or lifts a row ending in it except into
        /// its own declaration, it relates only to another such tail, and a
        /// match on a row ending in it needs a default branch. The mark is
        /// held by the stored word alone, not by `DescriptorFlags`: a write
        /// of a whole row clears it, and the type store keeps it through a
        /// merge and a copy (`Store.markUnlistedTagsTail`).
        pub fn unlistedTagsTail(self: Word) bool {
            return self.bits.unlisted_tags_tail;
        }

        /// Set or clear the unlisted-tags tail mark (`unlistedTagsTail`).
        pub fn setUnlistedTagsTail(self: *Word, value: bool) void {
            const flags_ = self.flags();
            std.debug.assert(!value or (self.kind == .empty_tag_union and !flags_.annotation_tag_union and !flags_.uncommitted_tag_tail));
            self.bits.unlisted_tags_tail = value;
        }

        /// Set one of the class's flags, keeping the others.
        pub fn setFlag(self: *Word, comptime flag: std.meta.FieldEnum(DescriptorFlags), value: bool) void {
            var flags_ = self.flags();
            @field(flags_, @tagName(flag)) = value;
            self.setFlags(flags_);
        }

        /// A flex's `Flex.literal`; `.none` for every other kind.
        pub fn literal(self: Word) Flex.Literal {
            return if (self.kind == .flex) self.bits.flexBits().literal else .none;
        }

        pub fn requiresTagRow(self: Word) bool {
            return switch (self.kind) {
                .flex => self.bits.flexBits().tail == .tag,
                .rigid => self.bits.rigidBits().requires_tag_row,
                .alias, .field_presence, .err, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => self.bits.otherBits().requires_tag_row,
            };
        }

        pub fn requiresRecordRow(self: Word) bool {
            return switch (self.kind) {
                .flex => self.bits.flexBits().tail == .record_row,
                .rigid => self.bits.rigidBits().requires_record_row,
                .alias, .field_presence, .err, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => false,
            };
        }

        /// Whether the class must stay a row of one kind
        /// (`requiresTagRow`, `requiresRecordRow`).
        pub fn requiresRowKind(self: Word) bool {
            return self.requiresTagRow() or self.requiresRecordRow();
        }

        /// Whether either generalization mark is set.
        pub fn marked(self: Word) bool {
            return self.generalizing or self.rank_adjusted;
        }

        /// `Descriptor.liftsIntoNominal`, read from the word alone.
        pub fn liftsIntoNominal(self: Word) bool {
            if (self.bits.nominal_backing_structure) return false;
            return switch (self.kind) {
                .record, .tag_union, .empty_record, .empty_tag_union => true,
                .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .flex, .rigid, .alias, .field_presence, .err => false,
            };
        }
    };

    /// A stored descriptor's flags, packed by kind (design.md "Descriptor
    /// Words"). Seven flags are meaningful on every kind and keep their own
    /// bits. The remaining bits mean one thing on a flex, another on a
    /// rigid, and a third on every other kind: a flex's row-tail state and
    /// literal marker, a rigid's row-kind requirements, and the other kinds'
    /// empty-tag-union, host-row and annotated-union marks. A flag that has
    /// no bit on a kind is false on it: setting it there is a compiler bug
    /// (`pack`).
    pub const FlagBits = packed struct(u13) {
        frozen: bool = false,
        static_dispatch_rejected: bool = false,
        default_decided: bool = false,
        nominal_backing_structure: bool = false,
        bounded_row_ext: bool = false,
        deferred_callable: bool = false,
        annotation_tag_ext: bool = false,
        /// `FlexBits` on a flex, `RigidBits` on a rigid, `OtherBits` on
        /// every other kind.
        by_kind: u5 = 0,
        /// The class is a non-exhaustive nominal declaration's unlisted-tags
        /// tail (`Word.unlistedTagsTail`). Only the stored word holds it:
        /// `DescriptorFlags` does not, so `pack` leaves it clear and
        /// `unpack` ignores it.
        unlisted_tags_tail: bool = false,

        /// The bits shared by kind, as a flex holds them.
        pub fn flexBits(self: FlagBits) FlexBits {
            return @bitCast(self.by_kind);
        }

        /// The bits shared by kind, as a rigid holds them.
        pub fn rigidBits(self: FlagBits) RigidBits {
            return @bitCast(self.by_kind);
        }

        /// The bits shared by kind, as every kind but a flex holds them.
        pub fn otherBits(self: FlagBits) OtherBits {
            return @bitCast(self.by_kind);
        }

        /// The bits only a flex has.
        pub const FlexBits = packed struct(u5) {
            tail: Tail = .ordinary,
            literal: Flex.Literal = .none,

            // A record tail's copy and pattern marks qualify the record
            // state; neither is an independent property of a non-record. An
            // uncommitted record tail is a record row already, so it never
            // also states `record_row`.
            pub const Tail = enum(u3) {
                ordinary = 0,
                record = 1,
                record_row = 2,
                record_copy = 3,
                record_pattern = 5,
                tag = 6,
                record_pattern_copy = 7,

                fn of(flags: DescriptorFlags) Tail {
                    std.debug.assert(!(flags.requires_tag_row and flags.requires_record_row));
                    if (!flags.uncommitted_record_tail) {
                        std.debug.assert(!flags.uncommitted_copy and !flags.record_pattern_tail);
                        if (flags.requires_tag_row) return .tag;
                        return if (flags.requires_record_row) .record_row else .ordinary;
                    }
                    std.debug.assert(!flags.requires_tag_row and !flags.requires_record_row);
                    return if (flags.record_pattern_tail)
                        if (flags.uncommitted_copy) .record_pattern_copy else .record_pattern
                    else if (flags.uncommitted_copy) .record_copy else .record;
                }
            };
        };

        /// The bits a rigid has: which kinds of row it must stay. A rigid
        /// holds no structure mark, so the record-row requirement takes the
        /// first of their bits and the tag-row requirement keeps the bit
        /// every other kind has it at.
        pub const RigidBits = packed struct(u5) {
            requires_record_row: bool = false,
            _unused: u3 = 0,
            requires_tag_row: bool = false,
        };

        /// The bits every kind but a flex or rigid has.
        pub const OtherBits = packed struct(u5) {
            host_fixed_row: bool = false,
            compared_plain: bool = false,
            annotation_tag_union: bool = false,
            uncommitted_tag_tail: bool = false,
            requires_tag_row: bool = false,
        };

        /// `flags` and a flex's `literal` packed for a word of kind `kind`.
        /// A flag with no bit on `kind` must be false.
        pub fn pack(kind: ContentKind, flags: DescriptorFlags, literal: Flex.Literal) FlagBits {
            std.debug.assert(kind == .flex or !flags.flexOnly());
            std.debug.assert((kind != .flex and kind != .rigid) or !flags.structureOnly());
            std.debug.assert(kind == .flex or kind == .rigid or !flags.requires_record_row);
            return .{
                .frozen = flags.frozen,
                .static_dispatch_rejected = flags.static_dispatch_rejected,
                .default_decided = flags.default_decided,
                .nominal_backing_structure = flags.nominal_backing_structure,
                .bounded_row_ext = flags.bounded_row_ext,
                .deferred_callable = flags.deferred_callable,
                .annotation_tag_ext = flags.annotation_tag_ext,
                .by_kind = switch (kind) {
                    .flex => @bitCast(FlexBits{
                        .tail = FlexBits.Tail.of(flags),
                        .literal = literal,
                    }),
                    .rigid => @bitCast(RigidBits{
                        .requires_tag_row = flags.requires_tag_row,
                        .requires_record_row = flags.requires_record_row,
                    }),
                    .alias, .field_presence, .err, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => @bitCast(OtherBits{
                        .host_fixed_row = flags.host_fixed_row,
                        .compared_plain = flags.compared_plain,
                        .annotation_tag_union = flags.annotation_tag_union,
                        .uncommitted_tag_tail = flags.uncommitted_tag_tail,
                        .requires_tag_row = flags.requires_tag_row,
                    }),
                },
            };
        }

        /// The flags a word of kind `kind` holds.
        pub fn unpack(self: FlagBits, kind: ContentKind) DescriptorFlags {
            var flags: DescriptorFlags = .{
                .frozen = self.frozen,
                .static_dispatch_rejected = self.static_dispatch_rejected,
                .default_decided = self.default_decided,
                .nominal_backing_structure = self.nominal_backing_structure,
                .bounded_row_ext = self.bounded_row_ext,
                .deferred_callable = self.deferred_callable,
                .annotation_tag_ext = self.annotation_tag_ext,
            };
            switch (kind) {
                .flex => {
                    const flex = self.flexBits();
                    flags.requires_tag_row = flex.tail == .tag;
                    flags.requires_record_row = flex.tail == .record_row;
                    flags.uncommitted_record_tail = switch (flex.tail) {
                        .ordinary, .tag, .record_row => false,
                        .record, .record_copy, .record_pattern, .record_pattern_copy => true,
                    };
                    flags.uncommitted_copy = flex.tail == .record_copy or flex.tail == .record_pattern_copy;
                    flags.record_pattern_tail = flex.tail == .record_pattern or flex.tail == .record_pattern_copy;
                },
                .rigid => {
                    const rigid = self.rigidBits();
                    flags.requires_tag_row = rigid.requires_tag_row;
                    flags.requires_record_row = rigid.requires_record_row;
                },
                .alias, .field_presence, .err, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => {
                    const other = self.otherBits();
                    flags.host_fixed_row = other.host_fixed_row;
                    flags.compared_plain = other.compared_plain;
                    flags.annotation_tag_union = other.annotation_tag_union;
                    flags.uncommitted_tag_tail = other.uncommitted_tag_tail;
                    flags.requires_tag_row = other.requires_tag_row;
                },
            }
            return flags;
        }
    };

    /// The rest of a stored descriptor: the content's payload, laid out per
    /// kind by `encode`. Words a kind does not use are zero, so a row's bytes
    /// are a function of the descriptor alone.
    pub const Payload = [3]u32;

    /// The payload word a function row keeps its return variable in.
    pub const fn_ret_payload_word = 1;
    /// The payload word a record or tag union row keeps its extension
    /// variable in.
    pub const row_ext_payload_word = 2;

    /// A stored descriptor. Every byte belongs to a field.
    pub const Row = struct {
        word: Word,
        payload: Payload,
    };

    comptime {
        std.debug.assert(@bitSizeOf(ContentKind) + @bitSizeOf(FlagBits) + 2 + @bitSizeOf(Rank) == @bitSizeOf(Word));
        std.debug.assert(@bitSizeOf(FlagBits.FlexBits) == @bitSizeOf(FlagBits.OtherBits));
        std.debug.assert(@sizeOf(Row) == @sizeOf(Word) + @sizeOf(Payload));
    }

    /// This descriptor as a stored row in `store`, the type store that holds
    /// it. A nominal type or alias stores `identity`, the index of its
    /// identity row in that store (`NominalIdentity`, `AliasIdentity`); other
    /// kinds ignore it. A vars range keeps only its start
    /// (`Store.storedVarRange`).
    pub inline fn encode(self: Descriptor, identity: u32, store: anytype) Row {
        var payload: Payload = @splat(0);
        var literal: Flex.Literal = .none;
        const kind: ContentKind = switch (self.content) {
            .flex => |flex| kind: {
                payload[0] = @backingInt(collections.OptionalU32.of(if (flex.name) |name| name.denseIndex() else null));
                putRange(&payload, 1, flex.constraints);
                literal = flex.literal;
                break :kind .flex;
            },
            .rigid => |rigid| kind: {
                payload[0] = rigid.name.denseIndex();
                putRange(&payload, 1, rigid.constraints);
                break :kind .rigid;
            },
            .alias => |alias| kind: {
                payload[0] = identity;
                payload[1] = store.storedVarRange(alias.vars.nonempty);
                break :kind .alias;
            },
            .field_presence => |presence| kind: {
                switch (presence) {
                    .required => payload[0] = 0,
                    .optional => payload[0] = 1,
                    .defaulted => |id| {
                        payload[0] = 2;
                        payload[1] = @backingInt(id.origin_module);
                        payload[2] = id.expr_node;
                    },
                }
                break :kind .field_presence;
            },
            .err => .err,
            .structure => |flat| switch (flat) {
                .record => |record| kind: {
                    putRange(&payload, 0, record.fields);
                    payload[row_ext_payload_word] = @backingInt(record.ext);
                    break :kind .record;
                },
                .tuple => |tuple| kind: {
                    payload[0] = store.storedVarRange(tuple.elems);
                    break :kind .tuple;
                },
                .nominal_type => |nominal| kind: {
                    payload[0] = identity;
                    payload[1] = store.storedVarRange(nominal.args);
                    break :kind .nominal_type;
                },
                inline .fn_pure, .fn_effectful, .fn_unbound => |func, tag| kind: {
                    payload[0] = store.storedVarRange(func.args);
                    payload[fn_ret_payload_word] = @backingInt(func.ret);
                    payload[2] = store.storedVarRange(func.effect_deps);
                    break :kind @field(ContentKind, @tagName(tag));
                },
                .empty_record => .empty_record,
                .tag_union => |tag_union| kind: {
                    store.debugAssertTagsInNameOrder(tag_union.tags);
                    putRange(&payload, 0, tag_union.tags);
                    payload[row_ext_payload_word] = @backingInt(tag_union.ext);
                    break :kind .tag_union;
                },
                .empty_tag_union => .empty_tag_union,
            },
        };
        return .{ .word = .init(kind, self.flags, literal, self.rank), .payload = payload };
    }

    /// The descriptor a stored row holds. `store` is the type store that
    /// holds the row, which gives a nominal type's or alias's identity row by
    /// index (`nominalIdentity`, `aliasIdentity`) and a vars range by its
    /// stored start (`varRange`).
    pub inline fn decode(row: Row, store: anytype) Descriptor {
        const content: Content = switch (row.word.kind) {
            .flex => .{ .flex = decodeFlex(row) },
            .rigid => .{ .rigid = decodeRigid(row) },
            .alias => .{ .alias = decodeAlias(row, store) },
            .field_presence => .{ .field_presence = decodeFieldPresence(row) },
            .err => .err,
            .record => .{ .structure = .{ .record = decodeRecord(row) } },
            .tuple => .{ .structure = .{ .tuple = decodeTuple(row, store) } },
            .nominal_type => .{ .structure = .{ .nominal_type = decodeNominal(row, store) } },
            inline .fn_pure, .fn_effectful, .fn_unbound => |tag| .{ .structure = @unionInit(FlatType, @tagName(tag), decodeFunc(row, store)) },
            .empty_record => .{ .structure = .empty_record },
            .tag_union => .{ .structure = .{ .tag_union = decodeTagUnion(row) } },
            .empty_tag_union => .{ .structure = .empty_tag_union },
        };
        return .{ .content = content, .rank = row.word.rank, .flags = row.word.flags() };
    }

    // Each kind's payload, for a reader that has already switched on the
    // kind: `decode` for one kind, building nothing else.

    /// The flex a `.flex` row holds.
    pub inline fn decodeFlex(row: Row) Flex {
        std.debug.assert(row.word.kind == .flex);
        return .{
            .name = if (@as(collections.OptionalU32, @fromBackingInt(row.payload[0])).get()) |dense| Ident.Idx.fromDenseIndex(dense) else null,
            .constraints = getRange(StaticDispatchConstraint.SafeList.Range, row.payload, 1),
            .literal = row.word.literal(),
        };
    }

    /// The constraints a `.flex` or `.rigid` row holds, which both keep in
    /// the same payload words; none for a row of any other kind.
    pub inline fn variableConstraints(row: Row) StaticDispatchConstraint.SafeList.Range {
        const constraints = getRange(StaticDispatchConstraint.SafeList.Range, row.payload, 1);
        return switch (row.word.kind) {
            .flex, .rigid => constraints,
            .alias, .field_presence, .err, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => .empty(),
        };
    }

    /// The rigid a `.rigid` row holds.
    pub inline fn decodeRigid(row: Row) Rigid {
        std.debug.assert(row.word.kind == .rigid);
        return .{
            .name = Ident.Idx.fromDenseIndex(row.payload[0]),
            .constraints = getRange(StaticDispatchConstraint.SafeList.Range, row.payload, 1),
        };
    }

    /// The alias an `.alias` row holds.
    pub inline fn decodeAlias(row: Row, store: anytype) Alias {
        std.debug.assert(row.word.kind == .alias);
        const identity = store.aliasIdentity(row.payload[0]);
        return .{
            .ident = .{ .ident_idx = identity.ident },
            .vars = .{ .nonempty = store.varRange(row.payload[1]) },
            .source_arg_count = identity.source_arg_count,
            .origin_module = identity.origin_module,
            .source_decl = identity.source_decl,
        };
    }

    /// The field presence a `.field_presence` row holds.
    pub inline fn decodeFieldPresence(row: Row) FieldPresence {
        std.debug.assert(row.word.kind == .field_presence);
        const p = row.payload;
        return switch (p[0]) {
            0 => .required,
            1 => .optional,
            2 => .{ .defaulted = .{ .origin_module = @fromBackingInt(p[1]), .expr_node = p[2] } },
            else => unreachable, // `encode` writes only the three field-presence kinds
        };
    }

    /// The record a `.record` row holds.
    pub inline fn decodeRecord(row: Row) Record {
        std.debug.assert(row.word.kind == .record);
        return .{ .fields = getRange(RecordField.SafeMultiList.Range, row.payload, 0), .ext = @fromBackingInt(row.payload[row_ext_payload_word]) };
    }

    /// The tuple a `.tuple` row holds.
    pub inline fn decodeTuple(row: Row, store: anytype) Tuple {
        std.debug.assert(row.word.kind == .tuple);
        return .{ .elems = store.varRange(row.payload[0]) };
    }

    /// The nominal type a `.nominal_type` row holds.
    pub inline fn decodeNominal(row: Row, store: anytype) NominalType {
        std.debug.assert(row.word.kind == .nominal_type);
        const identity = store.nominalIdentity(row.payload[0]);
        return .{
            .ident = .{ .ident_idx = identity.ident },
            .args = store.varRange(row.payload[1]),
            .origin_module = identity.origin_module,
            .source = identity.source,
        };
    }

    /// The function a `.fn_pure`, `.fn_effectful` or `.fn_unbound` row holds.
    pub inline fn decodeFunc(row: Row, store: anytype) Func {
        std.debug.assert(row.word.kind == .fn_pure or row.word.kind == .fn_effectful or row.word.kind == .fn_unbound);
        return .{
            .args = store.varRange(row.payload[0]),
            .ret = @fromBackingInt(row.payload[fn_ret_payload_word]),
            .effect_deps = store.varRange(row.payload[2]),
        };
    }

    /// The tag union a `.tag_union` row holds.
    pub inline fn decodeTagUnion(row: Row) TagUnion {
        std.debug.assert(row.word.kind == .tag_union);
        return .{ .tags = getRange(Tag.SafeMultiList.Range, row.payload, 0), .ext = @fromBackingInt(row.payload[row_ext_payload_word]) };
    }

    inline fn putRange(payload: *Payload, at: usize, range: anytype) void {
        payload[at] = @backingInt(range.start);
        payload[at + 1] = range.count;
    }

    inline fn getRange(comptime Range: type, payload: Payload, at: usize) Range {
        return .{ .start = @fromBackingInt(payload[at]), .count = payload[at + 1] };
    }

    /// Whether unification can lift this class into a nominal type whose
    /// backing matches, rewriting it to that nominal: an anonymous record or
    /// tag union, empty ones included, other than structure written in an
    /// opened nominal backing, which never lifts (design.md "Declared Backing
    /// Structure"). Such a class can change while staying free of type
    /// variables, so sharing it shares that change (design.md "Anonymous
    /// Structure Is Copied Per Use").
    pub fn liftsIntoNominal(self: Descriptor) bool {
        return self.word().liftsIntoNominal();
    }

    /// The kind, flags and rank of this descriptor, as its stored word holds
    /// them.
    fn word(self: Descriptor) Word {
        const kind = ContentKind.of(self.content);
        const literal_: Flex.Literal = if (self.content == .flex) self.content.flex.literal else .none;
        return .init(kind, self.flags, literal_, self.rank);
    }
};

/// The identity of a nominal type application apart from its arguments. A
/// type store keeps one row per distinct identity its descriptors hold
/// (`Store.nominal_identities`), and a stored nominal descriptor names its
/// row. Every field is compared exactly, so a row stands for exactly one
/// combination of name, declaring module and source bits.
pub const NominalIdentity = extern struct {
    ident: Ident.Idx,
    origin_module: ModuleIdentity.Idx,
    source: NominalType.Source,

    pub const SafeList = MkSafeList(@This());

    pub fn of(nominal: NominalType) NominalIdentity {
        return .{ .ident = nominal.ident.ident_idx, .origin_module = nominal.origin_module, .source = nominal.source };
    }
};

/// The identity of an alias apart from its vars, interned like
/// `NominalIdentity` (`Store.alias_identities`).
pub const AliasIdentity = extern struct {
    ident: Ident.Idx,
    origin_module: ModuleIdentity.Idx,
    source_decl: SourceDecl,
    source_arg_count: u32,

    pub const SafeList = MkSafeList(@This());

    pub fn of(alias: Alias) AliasIdentity {
        return .{
            .ident = alias.ident.ident_idx,
            .origin_module = alias.origin_module,
            .source_decl = alias.source_decl,
            .source_arg_count = alias.source_arg_count,
        };
    }
};

/// The kind of a descriptor's content: the tags of `Content` and of its
/// `structure` payload `FlatType`, flattened into one. A stored descriptor
/// keeps it in its word (`Descriptor.Word`).
pub const ContentKind = enum(u4) {
    flex,
    rigid,
    alias,
    field_presence,
    err,
    record,
    tuple,
    nominal_type,
    fn_pure,
    fn_effectful,
    fn_unbound,
    empty_record,
    tag_union,
    empty_tag_union,

    /// The kind of `content`.
    pub fn of(content: Content) ContentKind {
        return switch (content) {
            .flex => .flex,
            .rigid => .rigid,
            .alias => .alias,
            .field_presence => .field_presence,
            .err => .err,
            .structure => |flat| switch (flat) {
                .record => .record,
                .tuple => .tuple,
                .nominal_type => .nominal_type,
                .fn_pure => .fn_pure,
                .fn_effectful => .fn_effectful,
                .fn_unbound => .fn_unbound,
                .empty_record => .empty_record,
                .tag_union => .tag_union,
                .empty_tag_union => .empty_tag_union,
            },
        };
    }
};

/// In general, the rank tracks the number of let-bindings a variable is "under".
/// Top-level definitions have rank 1. A let inside a top-level definition gets rank 2, and so on.
///
/// An example:
/// ```
/// foo = 3
///
/// plus_five = |arg| {
///    x = 5
///    arg + x
/// }
/// ```
/// Here the rank of `foo` is 1 because it is at the top level and the rank of `x` is 2 because it is under or inside `plus_five`.
///
/// Imported variables get rank 2.
///
/// Rank 0 is special, it is used for variables that are generalized (generic).
///
/// Keeping track of ranks makes type inference faster.
///
pub const Rank = enum(u13) {
    /// When the corresponding type is generic, like in `List.len`.
    generalized = 0,
    outermost = 1,
    /// The deepest rank a descriptor can record. The checker gives a
    /// generalization scope nested inside one at this rank no rank of its
    /// own (`VarPool.pushRank`): the scope is checked at this rank and not
    /// generalized, after the module reports that its definitions nest too
    /// deeply.
    deepest = std.math.maxInt(u13),
    _,

    /// Get the lowest rank
    pub fn min(a: Rank, b: Rank) Rank {
        return @fromBackingInt(@intCast(@min(@backingInt(a), @backingInt(b))));
    }

    /// Get the lowest rank
    pub fn max(a: Rank, b: Rank) Rank {
        return @fromBackingInt(@intCast(@max(@backingInt(a), @backingInt(b))));
    }

    /// Get the next rank. Only ranks below `deepest` have one; a scope the
    /// checker enters goes through `innerScope` instead.
    pub fn next(a: Rank) Rank {
        std.debug.assert(a != .deepest);
        return @fromBackingInt(@backingInt(a) + 1);
    }

    /// The rank of a generalization scope entered inside one at this rank:
    /// the next rank, or `deepest` itself inside a scope at `deepest`, where
    /// `VarPool.pushRank` gives the inner scope no rank of its own.
    pub fn innerScope(a: Rank) Rank {
        return if (a == .deepest) a else a.next();
    }

    /// Get the prev rank
    pub fn prev(a: Rank) Rank {
        std.debug.assert(a != .generalized);
        return @fromBackingInt(@backingInt(a) - 1);
    }
};

// content //

/// Represents what the a type *is*
pub const Content = union(enum(u8)) {
    const Self = @This();

    flex: Flex,
    rigid: Rigid,
    alias: Alias,
    field_presence: FieldPresence,
    structure: FlatType,
    err,

    // helpers //

    /// Unwrap a record or return null
    pub fn unwrapRecord(content: Self) ?Record {
        switch (content) {
            .structure => |flat_type| {
                switch (flat_type) {
                    .record => |record| {
                        return record;
                    },
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return null,
                }
            },
            .flex, .rigid, .alias, .field_presence, .err => return null,
        }
    }

    /// Unwrap a tag union or return null
    pub fn unwrapTagUnion(content: Self) ?TagUnion {
        switch (content) {
            .structure => |flat_type| {
                switch (flat_type) {
                    .tag_union => |tag_union| {
                        return tag_union;
                    },
                    .record,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .empty_record,
                    .empty_tag_union,
                    => return null,
                }
            },
            .flex, .rigid, .alias, .field_presence, .err => return null,
        }
    }

    /// Unwrap a nominal type or return null
    pub fn unwrapNominalType(content: Self) ?NominalType {
        switch (content) {
            .structure => |flat_type| {
                switch (flat_type) {
                    .nominal_type => |nominal_type| {
                        return nominal_type;
                    },
                    .record,
                    .tuple,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return null,
                }
            },
            .flex, .rigid, .alias, .field_presence, .err => return null,
        }
    }

    /// Unwrap a function (pure, eff, or unbound) and return it
    pub fn unwrapFunc(content: Self) ?Func {
        switch (content) {
            .structure => |flat_type| {
                switch (flat_type) {
                    inline .fn_pure, .fn_effectful, .fn_unbound => |func| return func,
                    .record,
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return null,
                }
            },
            .flex, .rigid, .alias, .field_presence, .err => return null,
        }
    }

    /// Unwrap a function (pure, eff, or unbound) and return it
    pub fn unwrapFuncFull(content: Self) ?struct { func: Func, ext: enum { unbound, pure, effectful } } {
        switch (content) {
            .structure => |flat_type| {
                switch (flat_type) {
                    .fn_pure => |func| return .{ .func = func, .ext = .pure },
                    .fn_effectful => |func| return .{ .func = func, .ext = .effectful },
                    .fn_unbound => |func| return .{ .func = func, .ext = .unbound },
                    .record,
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return null,
                }
            },
            .flex, .rigid, .alias, .field_presence, .err => return null,
        }
    }
};

// flex //

/// A flex var, with optional static dispatch constraints
pub const Flex = struct {
    name: ?Ident.Idx,
    constraints: StaticDispatchConstraint.SafeList.Range,
    /// Whether this variable is the still-undetermined type of a literal
    /// whose conversion requirement no constraint records yet (design.md
    /// "Deferred Literal Conversion"). A copy of the variable is not that
    /// literal's type, so only the variable's own class carries this.
    literal: Literal = .none,

    pub const Literal = enum(u2) {
        none,
        numeral,
        quote,
        /// A number literal's type and a string literal's type merged into
        /// this class. No type is both, so the class cannot check.
        numeral_and_quote,

        /// The marker of a class two flex classes merged into.
        pub fn merged(a: Literal, b: Literal) Literal {
            if (a == b or b == .none) return a;
            if (a == .none) return b;
            return .numeral_and_quote;
        }

        pub fn hasNumeral(self: Literal) bool {
            return self == .numeral or self == .numeral_and_quote;
        }

        pub fn hasQuote(self: Literal) bool {
            return self == .quote or self == .numeral_and_quote;
        }
    };

    pub fn init() Flex {
        return .{
            .name = null,
            .constraints = StaticDispatchConstraint.SafeList.Range.empty(),
        };
    }

    pub fn withConstraints(self: Flex, constraints: StaticDispatchConstraint.SafeList.Range) Flex {
        return .{
            .name = self.name,
            .constraints = constraints,
            .literal = self.literal,
        };
    }
};

// rigid //

/// A rigid var, with optional static dispatch constraints
pub const Rigid = struct {
    name: Ident.Idx,
    constraints: StaticDispatchConstraint.SafeList.Range,

    pub fn init(name: Ident.Idx) Rigid {
        return .{
            .name = name,
            .constraints = StaticDispatchConstraint.SafeList.Range.empty(),
        };
    }

    pub fn withConstraints(self: Rigid, constraints: StaticDispatchConstraint.SafeList.Range) Rigid {
        return .{
            .name = self.name,
            .constraints = constraints,
        };
    }
};

// alias //

/// A named alias to a different type
pub const Alias = struct {
    ident: TypeIdent,
    /// The backing var followed by the args: source arguments first, then
    /// hidden implicit-row parameters.
    vars: Var.SafeList.NonEmptyRange,
    /// How many of the args are source arguments.
    source_arg_count: u32,
    /// Env-local index of the declaring module's deep content identity in the
    /// owning module env's identity table (see `base.module_identity`).
    origin_module: ModuleIdentity.Idx,
    /// CIR statement index of the source declaration in origin_module, when
    /// this alias came from a concrete source declaration. A decl LOCATOR for
    /// resolving method tables in the owning env—never part of identity.
    source_decl: SourceDecl = .none,
};

/// Represents an ident of a type
/// TODO: Should this be something like CanIdent???
pub const TypeIdent = struct {
    const Self = @This();

    ident_idx: Ident.Idx,
};

/// Source statement identity for a local nominal/alias declaration.
///
/// This is stored in hot type payloads, so it deliberately uses one u32 slot.
/// Alias source identity stores a u30 statement plus presence and builtin-origin
/// bits. Nominal source identity stores a u29 statement plus presence, opacity,
/// and builtin-origin bits. Producer paths must use the checked constructors so
/// oversized CIR statement ids return `error.OutOfMemory` before release builds
/// can truncate packed fields.
pub const SourceDecl = packed struct(u32) {
    statement: u30,
    present: bool,
    builtin_origin: bool,

    pub const max_statement: u32 = std.math.maxInt(u30);

    pub const none: SourceDecl = .{ .statement = 0, .present = false, .builtin_origin = false };

    pub fn fromOptionalWithBuiltinOriginChecked(source_decl: ?u32, builtin_origin: bool) std.mem.Allocator.Error!SourceDecl {
        const statement = source_decl orelse return .none;
        return fromStatementWithBuiltinOriginChecked(statement, builtin_origin);
    }

    pub fn fromStatementChecked(statement: u32) std.mem.Allocator.Error!SourceDecl {
        return fromStatementWithBuiltinOriginChecked(statement, false);
    }

    pub fn fromStatementWithBuiltinOrigin(statement: u32, builtin_origin: bool) SourceDecl {
        std.debug.assert(statement <= max_statement);
        return .{ .statement = @intCast(statement), .present = true, .builtin_origin = builtin_origin };
    }

    pub fn fromStatementWithBuiltinOriginChecked(statement: u32, builtin_origin: bool) std.mem.Allocator.Error!SourceDecl {
        if (statement > max_statement) return error.OutOfMemory;
        return fromStatementWithBuiltinOrigin(statement, builtin_origin);
    }

    pub fn toOptional(self: SourceDecl) ?u32 {
        return if (self.present) self.statement else null;
    }

    pub fn originIsBuiltin(self: SourceDecl) bool {
        return self.present and self.builtin_origin;
    }

    pub fn eql(self: SourceDecl, other: SourceDecl) bool {
        if (self.present != other.present) return false;
        return !self.present or (self.statement == other.statement and self.builtin_origin == other.builtin_origin);
    }
};

const NominalSource = packed struct(u32) {
    statement: u29,
    present: bool,
    is_opaque: bool,
    builtin_origin: bool,

    pub const max_statement: u32 = std.math.maxInt(u29);

    pub fn init(source_decl: SourceDecl, is_opaque: bool, builtin_origin: bool) NominalSource {
        if (source_decl.toOptional()) |statement| {
            std.debug.assert(statement <= max_statement);
            return .{
                .statement = @intCast(statement),
                .present = true,
                .is_opaque = is_opaque,
                .builtin_origin = builtin_origin,
            };
        }

        return .{
            .statement = 0,
            .present = false,
            .is_opaque = is_opaque,
            .builtin_origin = builtin_origin,
        };
    }

    pub fn initChecked(source_decl: SourceDecl, is_opaque: bool, builtin_origin: bool) std.mem.Allocator.Error!NominalSource {
        if (source_decl.toOptional()) |statement| {
            if (statement > max_statement) return error.OutOfMemory;
        }

        return init(source_decl, is_opaque, builtin_origin);
    }

    pub fn sourceDecl(self: NominalSource) SourceDecl {
        return if (self.present) SourceDecl.fromStatementWithBuiltinOrigin(self.statement, self.builtin_origin) else .none;
    }

    pub fn isOpaque(self: NominalSource) bool {
        return self.is_opaque;
    }

    pub fn originIsBuiltin(self: NominalSource) bool {
        return self.builtin_origin;
    }
};

// field presence //

/// The solved KIND of a record field's presence axis (design.md "Field Kinds
/// (All-Dynamic Optional Fields)" and "Defaulted Fields").
///
/// `present` is a required field: always there, plain inline slot, read with
/// `.field`. `optional` is an optional field: may be missing AT RUNTIME,
/// tagged slot, read with `.?field`. `defaulted` is a required field whose
/// CONSTRUCTION may be omitted (the slot is materialized from the default):
/// inline slot, read with `.field`. In an ordinary value relation,
/// `required ~ defaulted` merges to `required`: a shared field is already
/// supplied, so the default identity is irrelevant to that value. The
/// checker's explicit required-access relation preserves a defaulted
/// declaration while accepting its inline slot. `required ~ optional` and
/// `optional ~ defaulted` are mismatches (one value has one layout), and two
/// defaulted kinds unify exactly when their default identities are equal.
///
pub const FieldPresence = union(enum) {
    required,
    optional,
    defaulted: DefaultId,
};

/// Stable identity of a defaulted field's default value (design.md
/// "Defaulted Fields"). The default expression itself never lives in the
/// type graph: the kind carries only this key—the declaring module's deep
/// content identity plus the canonical (CIR) node index of the default
/// expression in that module. Like `Alias.origin_module`, crossing a store
/// boundary rebases the origin half. Two defaulted kinds unify exactly when
/// their identities are equal: one written default is one default, and two
/// separately written defaults never merge (even if textually identical).
pub const DefaultId = struct {
    /// Env-local index of the declaring module's deep content identity in
    /// the owning store's identity table (see `base.module_identity`).
    origin_module: ModuleIdentity.Idx,
    /// The CIR expression node index of the default value in the declaring
    /// module—stable, deterministic, and directly resolvable to the
    /// expression for construction-site lowering.
    expr_node: u32,

    pub fn eql(a: DefaultId, b: DefaultId) bool {
        return a.origin_module == b.origin_module and a.expr_node == b.expr_node;
    }
};

// flat types //

/// Represents type without indirection, it's the concrete form that a type
/// takes after resolving type variables and aliases.
pub const FlatType = union(enum(u8)) {
    record: Record,
    tuple: Tuple,
    nominal_type: NominalType,
    fn_pure: Func,
    fn_effectful: Func,
    fn_unbound: Func,
    empty_record,
    tag_union: TagUnion,
    empty_tag_union,
};

// tuples //

/// Represents a tuple
pub const Tuple = struct {
    elems: Var.SafeList.Range,
};

// number types (used by layout and canonicalization) //

/// Integer types - used by layout.zig
pub const Int = struct {
    /// The exact precision of an Int
    pub const Precision = enum(u4) {
        u8 = 0,
        i8 = 1,
        u16 = 2,
        i16 = 3,
        u32 = 4,
        i32 = 5,
        u64 = 6,
        i64 = 7,
        u128 = 8,
        i128 = 9,

        /// Size in bytes
        pub fn size(self: @This()) u32 {
            // int values always have the same size as their alignment
            return @as(u32, @intCast(self.alignment().toByteUnits()));
        }

        /// Alignment
        pub fn alignment(self: @This()) std.mem.Alignment {
            // Both self and std.mem.Alignment are stored as log2(alignment) integers,
            // although we have to divide self by 2 to get to that exact representation.
            return @fromBackingInt(@intCast(@backingInt(self) / 2));
        }
    };
};

/// Floating-point types - used by layout.zig
pub const Frac = struct {
    pub const Precision = enum(u3) {
        f32 = 2,
        f64 = 3,
        dec = 4,

        /// Size in bytes
        pub fn size(self: @This()) u32 {
            // frac values always have the same size as their alignment
            return @as(u32, @intCast(self.alignment().toByteUnits()));
        }

        /// Alignment
        pub fn alignment(self: @This()) std.mem.Alignment {
            // Map precision values to log2(alignment):
            // f32 (2) -> 4 bytes -> log2(4) = 2
            // f64 (3) -> 8 bytes -> log2(8) = 3
            // dec (4) -> 16 bytes -> log2(16) = 4
            return @fromBackingInt(@intCast(@backingInt(self)));
        }
    };
};

// nominal types //

/// A nominal type application in the value type graph: the declaration's
/// identity plus the actual type arguments, and nothing else. The backing
/// type lives exclusively in the declaration table (see `NominalDecl`); code
/// that legitimately needs it instantiates the declaration's backing template
/// with these args substituted for the declaration's formals.
pub const NominalType = struct {
    pub const Source = NominalSource;

    ident: TypeIdent,
    /// The actual type arguments (may be empty).
    args: Var.SafeList.Range,
    /// Env-local index of the declaring module's deep content identity in the
    /// owning module env's identity table (see `base.module_identity`).
    origin_module: ModuleIdentity.Idx,
    /// Packed source-declaration and opacity bits. Together with
    /// `origin_module`, the statement is the declaration KEY for the
    /// declaration table; it also locates method tables in the owning env.
    source: NominalSource,

    pub fn sourceDecl(self: NominalType) SourceDecl {
        return self.source.sourceDecl();
    }

    pub fn sourceDeclOptional(self: NominalType) ?u32 {
        return self.source.sourceDecl().toOptional();
    }

    /// The statement index of this type's declaration in its origin module env.
    /// Every nominal type the checker produces names its declaration.
    pub fn statement(self: NominalType) u32 {
        const source_decl = self.source.sourceDecl();
        std.debug.assert(source_decl.present);
        return source_decl.statement;
    }

    pub fn isOpaque(self: NominalType) bool {
        return self.source.isOpaque();
    }

    pub fn originIsBuiltin(self: NominalType) bool {
        return self.source.originIsBuiltin();
    }

    /// Checks if backing types can unify directly with this nominal type
    pub fn canLiftInner(self: NominalType, cur_module_identity: ModuleIdentity.Idx) bool {
        if (self.isOpaque()) {
            // If opaque, then can only lift inner type if the current module is
            // the same
            return self.origin_module == cur_module_identity;
        }

        // If not opaque, then the inner type can always be lifted
        return true;
    }
};

/// A nominal type declaration: the single owner of the declaration's formal
/// type parameters and backing template within one type store.
///
/// Declarations are keyed by (origin module identity, source declaration
/// statement) in the store's declaration table (`Store.nominal_decls`). Local
/// declarations are registered when the checker processes the declaration
/// statement; imported declarations are copied into the destination store the
/// first time a nominal application of theirs crosses the module boundary
/// (see `copy_import.zig`), so every store is self-contained: any nominal
/// application present in a store can resolve its declaration in that same
/// store.
pub const NominalDecl = struct {
    /// Display name of the declaration. Never part of identity.
    ident: TypeIdent,
    /// Env-local index of the declaring module's deep content identity in the
    /// owning module env's identity table (see `base.module_identity`).
    origin_module: ModuleIdentity.Idx,
    /// Packed statement locator plus opacity and builtin-origin bits—the
    /// same bits nominal applications of this declaration carry. The
    /// statement must be present: a declaration entry without a source
    /// statement has no key and cannot be registered.
    source: NominalType.Source,
    /// The declaration's formal type parameters (rigid vars), in declaration
    /// order. Instantiating the backing for a nominal application substitutes
    /// the application's actual args for these, positionally. The last
    /// `flags.context_len` of them are the declaration's context variables
    /// (design.md "Body-Local Type Context"): the type variables of enclosing
    /// functions that a declaration in a function body depends on, which
    /// every application lists after its declared arguments.
    formals: Var.SafeList.Range,
    /// The declaration's backing template. It references `formals` and is
    /// never unified against directly—backing access instantiates a copy
    /// with actual args substituted for formals.
    backing: Var,
    /// Declaration flags, padding-free so serialized bytes are deterministic.
    flags: Flags,

    /// Declaration flags. Packed to a full u32 so `NominalDecl` has no
    /// implicit padding bytes (the declaration table serializes raw).
    pub const Flags = packed struct(u32) {
        /// False once the declaration is known invalid (malformed backing or
        /// invalid recursion). Applications of invalid declarations poison
        /// to err.
        valid: bool,
        /// How many trailing formals are context variables. Only a
        /// declaration in a function body has any.
        context_len: u16 = 0,
        /// The declaration's record backing has unnamed fields, so its
        /// values are stored in declared order with padding rather than like
        /// the record of its named fields (design.md "Nominal Record Field
        /// Order").
        padded: bool = false,
        /// The declaration's backing tag union ends its tag list with `..`:
        /// its author may add tags later, so exhaustiveness analysis treats
        /// its values as possibly having a tag it does not list (design.md
        /// "Non-Exhaustive Nominal Tag Unions"). Types, unification and
        /// layouts never read it.
        non_exhaustive: bool = false,
        /// A row in the declaration's backing ends at a type variable, so an
        /// argument of an application can put labels after the row's own
        /// (design.md "Row Union Normalization"). Says nothing about the
        /// backings of other declarations this one names. Set when the
        /// declaring module finishes validating its declarations.
        extends_rows: bool = false,
        _unused: u12 = 0,
    };

    /// How many of the declaration's formals it declares itself, before its
    /// context variables.
    pub fn declaredFormalCount(self: NominalDecl) u32 {
        std.debug.assert(self.flags.context_len <= self.formals.count);
        return self.formals.count - self.flags.context_len;
    }

    /// The statement index of this declaration in its origin module env.
    pub fn statement(self: NominalDecl) u32 {
        const source_decl = self.source.sourceDecl();
        std.debug.assert(source_decl.present);
        return source_decl.statement;
    }

    /// Whether this declaration is well-formed.
    pub fn isValid(self: NominalDecl) bool {
        return self.flags.valid;
    }

    /// A safe list of nominal declarations
    pub const SafeList = MkSafeList(@This());
    /// An index into a safe list of nominal declarations
    pub const Idx = SafeList.Idx;
};

// functions //

/// Represents a function
pub const Func = struct {
    args: Var.SafeList.Range,
    ret: Var,
    /// Function types whose effects flow into this function's effect.
    ///
    /// This is a directed dependency list, not type equality: an effectful
    /// dependency makes this function effectful, while an independently
    /// effectful caller does not make its dependencies effectful. The range is
    /// empty for functions whose effect kind is already self-contained.
    effect_deps: Var.SafeList.Range = Var.SafeList.Range.empty(),
};

// records //

/// Represents a record
pub const Record = struct {
    fields: RecordField.SafeMultiList.Range,
    ext: Var,

    const Self = @This();
};

/// A field on a record
pub const RecordField = struct {
    const Self = @This();

    /// The name of the field
    name: Ident.Idx,
    /// Whether the field is required or optional, and it's type
    presence: Presence,

    /// A function to be passed into std.mem.sort to sort fields by name
    pub fn sortByNameAsc(ident_store: *const Ident.Store, a: Self, b: Self) bool {
        return Self.orderByName(ident_store, a, b) == .lt;
    }

    /// Get the ordering of how a compares to b
    pub fn orderByName(store: *const Ident.Store, a: Self, b: Self) std.math.Order {
        return Ident.textOrder(store.getText(a.name), store.getText(b.name));
    }

    /// Whether a record field's kind is concretely required or still carried
    /// on a presence var (design.md "Field Kinds (All-Dynamic Optional
    /// Fields)").
    pub const Presence = struct {
        /// Every field has a value type variable.
        var_: Var,
        /// A field-kind variable, absent for a required field.
        presence_var: collections.OptionalId(Var),

        pub const Decoded = union(enum) {
            required: Var,
            unknown: struct {
                presence: Var,
                var_: Var,
            },
        };

        /// Construct a required field with no kind variable.
        pub fn required(var_: Var) @This() {
            return .{ .var_ = var_, .presence_var = .none };
        }

        /// Construct a field whose kind is carried by `presence`.
        pub fn unknown(presence: Var, var_: Var) @This() {
            return .{ .var_ = var_, .presence_var = .some(presence) };
        }

        /// Recover the semantic field-kind representation.
        pub fn decode(self: @This()) Decoded {
            const presence = self.presence_var.get() orelse return .{ .required = self.var_ };
            return .{ .unknown = .{ .presence = presence, .var_ = self.var_ } };
        }

        /// The field's value type variable. Every field carries one (unknown
        /// fields on the second axis, independent of the solved kind). Graph
        /// walks that only care about the type axis (rank adjustment, layout,
        /// most consumers) use this; walks that must visit every reachable
        /// variable also visit `presenceVar`.
        pub fn typeVar(self: @This()) Var {
            return self.var_;
        }

        /// The presence-axis variable of a kind-carrying field.
        ///
        /// Only fields with a dynamic kind carry one; a concrete `required`
        /// field has no presence variable. This variable resolves to a
        /// `Content.field_presence` (or stays flex) exactly like a type
        /// variable resolves to a structure.
        pub fn presenceVar(self: @This()) ?Var {
            return self.presence_var.get();
        }
    };

    /// Independently growing columns of record fields.
    pub const SafeMultiList = collections.ReservedColumns(Self, .dense);

    /// A safe list of record fields
    pub const SafeList = MkSafeList(Self);
};

/// Two record fields
pub const TwoRecordFields = struct {
    a: RecordField,
    b: RecordField,

    /// A safe list of tag union fields
    pub const SafeList = MkSafeList(@This());

    /// A safe multi list of tag union fields
    pub const SafeMultiList = MkSafeMultiList(@This());
};

test "record fields avoid tagged presence padding" {
    try std.testing.expectEqual(@as(usize, 8), @sizeOf(RecordField.Presence));
    try std.testing.expectEqual(@as(usize, 12), @sizeOf(RecordField));
}

// tag unions //

/// Represents a tag union
pub const TagUnion = struct {
    tags: Tag.SafeMultiList.Range,
    ext: Var,
};

/// A tag entry in a tag union row
pub const Tag = struct {
    /// The name of the tag (e.g. "Ok", "Err")
    name: Ident.Idx,

    /// A list of argument types for the tag (0 = no payload)
    args: Var.SafeList.Range,

    /// Whether this tag is in its row only because `match` branch patterns
    /// asked for it (design.md "Pattern-Only Tags"). A user-written match
    /// branch's tag pattern mints its tag marked; every other producer mints
    /// it unmarked, and unification keeps a shared tag marked only when both
    /// sides were. This is diagnostic METADATA: it never affects typing, and
    /// type identity (canonical and sealed type keys, digests, snapshot
    /// comparison, exhaustiveness, layouts) never reads it. A copy that drops
    /// it can only lose an unmatchable-pattern warning, never add one.
    pattern_only: bool = false,

    const Self = @This();

    /// A function to be passed into std.mem.sort to sort fields by name
    pub fn sortByNameAsc(ident_store: *const Ident.Store, a: Self, b: Self) bool {
        return Self.orderByName(ident_store, a, b) == .lt;
    }

    /// Get the ordering of how a compares to b
    pub fn orderByName(store: *const Ident.Store, a: Self, b: Self) std.math.Order {
        return Ident.textOrder(store.getText(a.name), store.getText(b.name));
    }

    /// A safe list of tags
    pub const SafeList = MkSafeList(@This());

    /// Independently growing columns of tag rows.
    pub const SafeMultiList = collections.ReservedColumns(@This(), .dense);

    /// First occurrence in a descriptor's lexicographically ordered tag run.
    pub fn findName(store: *const Ident.Store, names: []const Ident.Idx, name: Ident.Idx) ?usize {
        const text = store.getText(name);
        var lo: usize = 0;
        var hi = names.len;
        while (lo < hi) {
            const mid = lo + (hi - lo) / 2;
            if (Ident.textOrder(store.getText(names[mid]), text) == .lt) lo = mid + 1 else hi = mid;
        }
        return if (lo < names.len and names[lo].eql(name)) lo else null;
    }
};

/// Two tag union fields
pub const TwoTags = struct {
    a: Tag,
    b: Tag,

    /// A safe list of tag union fields
    pub const SafeList = MkSafeList(@This());

    /// A safe multi list of tag union fields
    pub const SafeMultiList = MkSafeMultiList(@This());
};

// content //

/// Value facts for a numeric literal, carried on its `from_numeral` dispatch
/// constraint.
///
/// Derived once from the parser's exact digit facts (the module env's numeral
/// table)—never from a pre-baked concrete value—so every stage that asks
/// "does this literal fit type T?" reads the same precomputed answer from the
/// same computation (src/types/numeral.zig). Conversions to concrete bits do
/// not read this struct at all; they consume the exact digits directly at
/// monotype lowering.
pub const NumeralInfo = struct {
    /// The digits with the decimal point removed (before·10^scale + after) as
    /// a u128 magnitude, when they fit; meaningful only when `has_magnitude`.
    /// This is value identity for canonical type keys, not a conversion
    /// source.
    magnitude: [16]u8,

    /// Whether `magnitude` holds the combined digits. False for literals
    /// whose digits exceed u128—their `fits` set is still exact.
    has_magnitude: bool,

    /// Count of decimal digits after the point (0 for integer literals).
    scale: u32,

    /// Which builtin numeric types can represent the exact value, computed
    /// once by `numeral.computeFitSet` and intersected when two literal vars
    /// unify.
    fits: numeral_mod.FitSet,

    /// Whether the literal had a leading minus sign.
    is_negative: bool,

    /// Whether the literal was written fractionally—with a decimal point or
    /// nonzero fractional digits. `1e5` is not fractional; `3.0` is.
    is_fractional: bool,

    /// Whether this literal had an explicit type suffix such as `12.U64`.
    explicit_suffix: bool = false,

    /// Whether the literal's exact digits were recorded and can be
    /// materialized as a `Num.Numeral` (a custom type's `from_numeral` needs
    /// the digit lists at runtime). False only for literals whose digit
    /// expansion exceeds the recordable bound (e.g. `3e6000000000`); such a
    /// literal also carries an empty `fits` set, since its exact value is
    /// unknowable.
    can_materialize_numeral: bool,

    /// Source region for error reporting
    region: base.Region,

    /// Build the constraint-carried facts from a literal's exact digits and
    /// its precomputed fit set.
    pub fn fromExact(exact: numeral_mod.Exact, fit_set: numeral_mod.FitSet, can_materialize_numeral: bool, region: base.Region) NumeralInfo {
        const combined = if (can_materialize_numeral) combinedMagnitude(exact) else null;
        return .{
            .magnitude = @bitCast(combined orelse 0),
            .has_magnitude = combined != null,
            .scale = exact.scale,
            .fits = fit_set,
            .is_negative = exact.is_negative,
            .is_fractional = exact.is_fractional,
            .can_materialize_numeral = can_materialize_numeral,
            .explicit_suffix = false,
            .region = region,
        };
    }

    /// The combined digit magnitude when meaningful.
    pub fn magnitudeU128(self: NumeralInfo) ?u128 {
        if (!self.has_magnitude) return null;
        return @bitCast(self.magnitude);
    }

    /// Merge two literals' facts when their type variables unify: the merged
    /// constraint must hold for both literals, so the fit sets intersect and
    /// the syntactic flags union. The base (magnitude, scale, region, suffix)
    /// comes from the side that refutes the canonical Dec default, if either
    /// does, so diagnostics anchor at the offending literal.
    pub fn merged(a: NumeralInfo, b: NumeralInfo) NumeralInfo {
        var result = if (!a.fits.contains(.dec)) a else b;
        result.fits = a.fits.intersectWith(b.fits);
        result.is_negative = a.is_negative or b.is_negative;
        result.is_fractional = a.is_fractional or b.is_fractional;
        result.can_materialize_numeral = a.can_materialize_numeral and b.can_materialize_numeral;
        return result;
    }

    /// Canonical key bytes for this literal's value facts, hashed into
    /// checked type keys: the combined magnitude, scale, fit set, and
    /// syntactic flags. Two literals with the same digit string hash the
    /// same; literals whose digits exceed u128 hash by their fit set alone.
    ///
    /// Identity is the recorded digits, NOT the normalized value: `1.50`
    /// records {magnitude 150, scale 2} and hashes differently from `1.5`'s
    /// {15, 1}. This is deliberate—leading/trailing-zero spellings are
    /// vanishingly rare in practice, so normalizing every literal's digits
    /// at key time to deduplicate them would be a net perf loss. The only
    /// cost of a missed match is a canonical-key/digest cache miss between
    /// equal-valued spellings, never a wrong type or wrong bits.
    pub fn keyBytes(self: NumeralInfo) [24]u8 {
        var bytes: [24]u8 = undefined;
        @memcpy(bytes[0..16], &self.magnitude);
        std.mem.writeInt(u32, bytes[16..20], self.scale, .little);
        std.mem.writeInt(u16, bytes[20..22], @as(u16, self.fits.bits.mask), .little);
        bytes[22] = @as(u8, @intFromBool(self.has_magnitude)) |
            (@as(u8, @intFromBool(self.is_negative)) << 1) |
            (@as(u8, @intFromBool(self.is_fractional)) << 2);
        bytes[23] = 0;
        return bytes;
    }

    fn combinedMagnitude(exact: numeral_mod.Exact) ?u128 {
        const before = numeral_mod.magnitudeU128(exact.before) orelse return null;
        const after = numeral_mod.magnitudeU128(exact.after) orelse return null;
        if (before == 0) return after;
        var shifted = before;
        var remaining = exact.scale;
        while (remaining > 0) : (remaining -= 1) {
            const product = @mulWithOverflow(shifted, 10);
            if (product[1] != 0) return null;
            shifted = product[0];
        }
        const sum = @addWithOverflow(shifted, after);
        if (sum[1] != 0) return null;
        return sum[0];
    }

    /// A type store's numeral facts, one row per numeric literal (and per
    /// merge of two literals' facts).
    pub const SafeList = MkSafeList(NumeralInfo);

    /// A row of a type store's `numeral_infos`, or none. A constraint carries
    /// one exactly when its origin is a numeric literal conversion.
    pub const OptIdx = collections.OptionalId(SafeList.Idx);

    /// Test-only convenience: facts for an integer literal given as a value,
    /// for unit tests that need a numeral constraint without parsing source.
    pub fn testOnlyInt(value: u128, is_negative: bool, region: base.Region) NumeralInfo {
        var bytes_be: [16]u8 = @bitCast(std.mem.nativeToBig(u128, value));
        var start: usize = 0;
        while (start < bytes_be.len and bytes_be[start] == 0) : (start += 1) {}
        const exact = numeral_mod.Exact{
            .before = bytes_be[start..],
            .after = &.{},
            .scale = 0,
            .is_negative = is_negative,
            .is_fractional = false,
        };
        var no_heap: [0]u8 = .{};
        var fba = std.heap.FixedBufferAllocator.init(&no_heap);
        const fit_set = numeral_mod.computeFitSet(fba.allocator(), exact) catch unreachable; // integer fit computation never allocates
        return fromExact(exact, fit_set, true, region);
    }
};

/// Metadata for one expression embedded in a string interpolation.
pub const InterpolationPartMetadata = struct {
    var_: Var,
    /// The interpolation use site's region. This remains stable when `var_` is
    /// remapped to a fresh variable during instantiation or cross-module copy.
    region: base.Region,

    pub const SafeList = MkSafeList(@This());
};

/// Represents a static dispatch constraints on a variable
///
/// sort  : List(a) -> List(a) where [a.ord : a -> Ord]
///                                   ^^^^^^^^^^^^^^^
pub const StaticDispatchConstraint = struct {
    const Self = @This();

    /// the dispatch fn name
    fn_name: Ident.Idx,
    /// the dispatch fn var, a function
    fn_var: Var,
    /// the origin of this constraint (operator, method call, where clause, or
    /// literal). Kind-specific flags (binop negation, literal kind) live
    /// *inside* the variant, so they can't exist without or apart from it.
    origin: Origin,
    /// Which value the method is called on.
    receiver: Receiver = .holder,
    /// The one fact a constraint's kind keeps beside it, read through
    /// `numeralIdx`, `interpolationIdx` and `openRowValue`, which its
    /// `origin` and `receiver` select between: they are never both
    /// relevant, because a literal's conversion is never a requirement a
    /// row variable holds (design.md "Methods On Open Rows").
    extra: Extra = .ofNumeral(.none),
    /// Where this constraint was introduced, so ambiguity can be reported at the
    /// user's own expression without reconstructing var->expr maps after the
    /// fact. Copied verbatim by instantiation and cross-module import. This is
    /// METADATA: it is deliberately excluded from type identity—canonical type
    /// keys (the checked artifact's type-key writer) and unification content-equality never read it,
    /// so two structurally identical constraints with different provenance stay
    /// equal.
    provenance: Provenance = .{},

    /// The introducing site of a static dispatch constraint. `intro_expr` is the
    /// raw `CIR.Expr.Idx` of the expression that created the constraint, stored
    /// as a plain index because `types` sits below `canonicalize` in the layering
    /// and cannot name `CIR.Expr.Idx`; the checker converts it back. It is
    /// module-local—after cross-module import it refers to the ORIGINATING
    /// module's CIR. It uses a `maxInt` sentinel for "absent" so the record is
    /// exactly one index. Effect context belongs to checker-owned effect slots,
    /// not constraint provenance: constraints are copied and merged, while an
    /// effect belongs to the expression occurrence that performs the call.
    pub const Provenance = struct {
        intro_expr: OptExprIdx = .none,

        /// An optional raw `CIR.Expr.Idx`. `none` marks a synthetic constraint
        /// with no introducing expression.
        pub const OptExprIdx = collections.OptionalU32;
    };

    /// An optional region whose start offset is stored zero-means-absent,
    /// avoiding the extra tag byte a Zig optional would add.
    pub const OptRegion = struct {
        start: collections.OptionalU32,
        end: base.Region.Position,

        pub const none = OptRegion{ .start = .none, .end = .{ .offset = 0 } };

        pub fn some(region: base.Region) OptRegion {
            return .{ .start = .some(region.start.offset), .end = region.end };
        }

        /// The region, or null when absent.
        pub fn get(self: OptRegion) ?base.Region {
            const start = self.start.get() orelse return null;
            return .{ .start = .{ .offset = start }, .end = self.end };
        }
    };

    pub const InterpolationMetadata = struct {
        expr_region: OptRegion,
        item_var: Var,
        interpolated_parts: InterpolationPartMetadata.SafeList.Range,
        /// Whose source `expr_region` and the parts' regions point into.
        regions: RegionSource,

        /// A module can render only its own source positions. Cross-module
        /// copying keeps the defining module's positions, so a report about an
        /// imported copy points at the use that instantiated it instead.
        pub const RegionSource = enum(u8) {
            this_module,
            imported,
        };

        pub fn isPresent(self: InterpolationMetadata) bool {
            return self.expr_region.get() != null;
        }

        /// The type store's pool of interpolation metadata.
        pub const MetadataList = MkSafeList(@This());

        /// Interpolation metadata in its type store's pool, or `none`.
        pub const OptIdx = collections.OptionalId(MetadataList.Idx);
    };

    /// The kinds of literal that desugar to open literal-conversion constraints.
    /// Adding a variant makes every kind-keyed `switch` fail to compile until
    /// handled—the exhaustiveness *is* the checklist.
    pub const LiteralKind = enum(u4) {
        numeral, // numeric literal, dispatches `from_numeral`
        quote, // string literal, dispatches `from_quote`
        interpolation, // interpolated string literal, dispatches `from_interpolation`
    };

    /// Tracks where a static dispatch constraint originated from
    /// Which value a static-dispatch constraint dispatches on.
    pub const Receiver = enum(u8) {
        /// The variable that holds the constraint.
        holder,
        /// The record or tag union whose row ends in the row variable that
        /// holds the constraint, which `extra` names (design.md "Methods On
        /// Open Rows"). The row variable carries the requirement
        /// through generalization, instantiation, and import copying, and the
        /// requirement is decided against that value once its type is known.
        open_row_value,
    };

    /// The fact `extra` holds, by the constraint's kind:
    /// - a numeric literal conversion (`origin` the `numeral` literal kind):
    ///   its facts in the owning type store's `numeral_infos`;
    /// - an interpolated string's conversion (`origin` the `interpolation`
    ///   literal kind): its checking metadata in the owning store's
    ///   `interpolation_metadata`, which travels with the constraint because
    ///   the checker re-checks interpolated part types after instantiation
    ///   and cross-module copying;
    /// - a requirement a row variable holds (`receiver` `open_row_value`):
    ///   the record or tag union it is about, which its method's type may
    ///   name anywhere or nowhere.
    /// Pool indexes are relative to the owning store, so a copy into another
    /// store copies the pooled facts too. Pooled facts are metadata, not type
    /// identity: canonical type keys and constraint equivalence read the
    /// numeral facts only through `NumeralInfo`'s key bytes and never read
    /// interpolation metadata.
    pub const Extra = enum(u32) {
        _,

        pub fn ofNumeral(idx: NumeralInfo.OptIdx) Extra {
            return @fromBackingInt(@intCast(@backingInt(idx)));
        }

        pub fn ofInterpolation(idx: InterpolationMetadata.OptIdx) Extra {
            return @fromBackingInt(@intCast(@backingInt(idx)));
        }

        pub fn ofOpenRowValue(value: Var) Extra {
            return @fromBackingInt(@intCast(@backingInt(value)));
        }
    };

    /// A numeric literal conversion's facts, or `none` for any other kind.
    pub fn numeralIdx(self: Self) NumeralInfo.OptIdx {
        return if (self.origin.literalKind() == .numeral) @fromBackingInt(@intCast(@backingInt(self.extra))) else .none;
    }

    /// An interpolated string conversion's metadata, or `none` for any other
    /// kind.
    pub fn interpolationIdx(self: Self) InterpolationMetadata.OptIdx {
        return if (self.origin.literalKind() == .interpolation) @fromBackingInt(@intCast(@backingInt(self.extra))) else .none;
    }

    /// The record or tag union a requirement a row variable holds is about;
    /// null for any other kind.
    pub fn openRowValue(self: Self) ?Var {
        return if (self.receiver == .open_row_value) @fromBackingInt(@intCast(@backingInt(self.extra))) else null;
    }

    /// This constraint held by a row variable as a requirement about `value`.
    pub fn heldAbout(self: Self, value: Var) Self {
        std.debug.assert(self.origin.literalKind() == null);
        var held = self;
        held.receiver = .open_row_value;
        held.extra = .ofOpenRowValue(value);
        return held;
    }

    /// This constraint as a relation on the value it is about, dispatching on
    /// its holder.
    pub fn onItsValue(self: Self) Self {
        std.debug.assert(self.receiver == .open_row_value);
        var at_value = self;
        at_value.receiver = .holder;
        at_value.extra = .ofNumeral(.none);
        return at_value;
    }

    pub const Origin = union(enum) {
        /// From binary operator desugaring (e.g., +, -, *). `negated` is true when
        /// the source operator was `!=` rather than `==`.
        desugared_binop: struct { negated: bool },
        desugared_unaryop, // From uniary operator desugaring (e.g., !)
        method_call, // From `.method()` syntax
        /// From a where clause in a type annotation. `body_required` is true when
        /// the originating scheme's body provably forces this method: during the
        /// scheme's own check a body dispatch of this method matched and unified
        /// against this where-clause. It distinguishes a contract the
        /// implementation actually dispatches (so an unpinnable instantiated
        /// receiver is a genuine ambiguity) from a phantom contract the body never
        /// uses (which stays a valid polymorphic signature). The bit rides the
        /// constraint itself through instantiation, including across module
        /// boundaries where the originating scheme's body is not otherwise
        /// visible—module-local provenance like `intro_expr` cannot substitute
        /// for it.
        where_clause: struct { body_required: bool = false },
        /// From a literal conversion (from_numeral, from_quote, or
        /// from_interpolation). A numeral's facts are the constraint's
        /// `numeral`; a string literal's bytes live in the dispatch plan, not
        /// the type store.
        from_literal: LiteralKind,

        /// The literal kind, if this origin is a literal conversion; null otherwise.
        pub fn literalKind(self: Origin) ?LiteralKind {
            return switch (self) {
                .from_literal => |lit| lit,
                .desugared_binop, .desugared_unaryop, .method_call, .where_clause => null,
            };
        }

        /// Whether this relation came from a desugared operator.
        pub fn isOperator(self: Origin) bool {
            return switch (self) {
                .desugared_binop, .desugared_unaryop => true,
                .method_call, .where_clause, .from_literal => false,
            };
        }

        /// Whether this is a `desugared_binop` whose source operator was `!=`
        /// rather than `==`; false otherwise.
        pub fn binopNegated(self: Origin) bool {
            return switch (self) {
                .desugared_binop => |binop| binop.negated,
                .desugared_unaryop, .method_call, .where_clause, .from_literal => false,
            };
        }
    };

    /// A safe list of static dispatch constraints
    pub const SafeList = MkSafeList(Self);

    /// A safe multi list of static dispatch constraints
    pub const SafeMultiList = MkSafeMultiList(Self);
};

/// The checking step that closed an inferred tag row to an uncommitted tag
/// tail (design.md "Uncommitted Tag Tails"): an index into the checker's own
/// list of closings, which says which match closed the row and which
/// combination of its patterns no branch covers. The type store keeps one
/// for each tail class a match closed (`Store.tag_tail_closings`). Only a
/// type mismatch's report reads it.
pub const TagTailClosing = enum(u32) { _ };

/// Source-type identity for the payload slot selected by derived mapping.
/// The type store keeps one for each class of relation callables
/// (`Store.derived_map_plans`). The checked artifact translates `tag_name`
/// into its canonical tag name.
pub const DerivedMapPlan = struct {
    tag_name: Ident.Idx,
    payload_index: u32,
};

/// Two record fields
pub const TwoStaticDispatchConstraints = struct {
    a: StaticDispatchConstraint,
    b: StaticDispatchConstraint,

    /// A safe list of tag union fields
    pub const SafeList = MkSafeList(@This());

    /// A safe multi list of tag union fields
    pub const SafeMultiList = MkSafeMultiList(@This());
};

/// Polarity of a type position: roughly, which side of an arrow it sits on.
///
/// This is walk state for annotation generation, instantiation, and display—it
/// is never stored in a type. The root of an annotation is positive
/// (output). A function's argument positions flip the surrounding polarity
/// and its return keeps it, so a callback's result is an input of the
/// function that receives the callback. Type application args, record
/// fields, tuple elements, and tag payloads inherit position.
pub const Polarity = enum {
    /// An input (negative) position: a value the annotated thing consumes.
    neg,
    /// An output (positive) position: a value the annotated thing produces.
    pos,

    /// The polarity of a function argument position whose function stands
    /// at `self`.
    pub fn flip(self: Polarity) Polarity {
        return switch (self) {
            .neg => .pos,
            .pos => .neg,
        };
    }
};

/// The ident text of the compiler-internal rigid var used as the extension of
/// extensionless tag unions written in alias declaration bodies (eg
/// `ParseErrs : [InvalidUtf8, InvalidU8]`).
///
/// Whether such a union is open or closed depends on the polarity of the
/// position the alias is used in, which is unknown at declaration time. The
/// declaration therefore defers the decision by storing this marker rigid as
/// the union's ext, and `Instantiator` resolves each marker when the alias is
/// instantiated at a use site: an anonymous open extension (the same `#others`
/// rigid a written `..` produces) in output positions, closed (`[]`) in input
/// positions. See `Instantiator.PolarityVarBehavior`.
///
/// The marker is an ordinary rigid—no new content kind—with a reserved
/// name. The `#` prefix guarantees no user-written type var can collide with
/// it, and idents are re-interned by text when types are copied across module
/// envs, so text identity (and per-env precomputed `Ident.Idx` identity) is
/// stable.
pub const polarity_var_text = "#polarity";

/// Which kinds a descriptor flag has a bit on (`Descriptor.FlagBits`).
const FlagDomain = enum { every_kind, flex_only, variable_only, structure_only };

fn flagApplies(domain: FlagDomain, kind: ContentKind) bool {
    return switch (domain) {
        .every_kind => true,
        .flex_only => kind == .flex,
        .variable_only => kind == .flex or kind == .rigid,
        .structure_only => kind != .flex and kind != .rigid,
    };
}

fn flagDomain(comptime flag: std.meta.FieldEnum(DescriptorFlags)) FlagDomain {
    return switch (flag) {
        .frozen, .static_dispatch_rejected, .default_decided, .nominal_backing_structure, .bounded_row_ext, .deferred_callable, .annotation_tag_ext, .requires_tag_row => .every_kind,
        .uncommitted_record_tail, .uncommitted_copy, .record_pattern_tail => .flex_only,
        .requires_record_row => .variable_only,
        .host_fixed_row, .compared_plain, .annotation_tag_union, .uncommitted_tag_tail => .structure_only,
    };
}

test "a descriptor word keeps each flag alone on every kind it applies to" {
    inline for (@typeInfo(DescriptorFlags).@"struct".field_names) |field_name| {
        const flag = @field(std.meta.FieldEnum(DescriptorFlags), field_name);
        for (std.enums.values(ContentKind)) |kind| {
            const applies = flagApplies(flagDomain(flag), kind);
            if (!applies) continue;
            const base_flags: DescriptorFlags = .{ .uncommitted_record_tail = flag == .uncommitted_copy or flag == .record_pattern_tail };
            var flags = base_flags;
            @field(flags, field_name) = true;
            const literals: []const Flex.Literal = if (kind == .flex) std.enums.values(Flex.Literal) else &.{.none};
            for (literals) |literal| {
                var word = Descriptor.Word.init(kind, flags, literal, .outermost);
                try std.testing.expectEqual(flags, word.flags());
                try std.testing.expectEqual(literal, word.literal());
                try std.testing.expectEqual(kind, word.kind);
                try std.testing.expectEqual(Rank.outermost, word.rank);
                word.setFlag(flag, false);
                try std.testing.expectEqual(base_flags, word.flags());
                try std.testing.expectEqual(literal, word.literal());
                word.setFlag(flag, true);
                try std.testing.expectEqual(flags, word.flags());
            }
        }
    }
}

test "a descriptor word keeps every flag its kind holds at once" {
    for (std.enums.values(ContentKind)) |kind| {
        var all: DescriptorFlags = .{};
        inline for (@typeInfo(DescriptorFlags).@"struct".field_names) |field_name| {
            const flag = @field(std.meta.FieldEnum(DescriptorFlags), field_name);
            const applies = flagApplies(flagDomain(flag), kind);
            if (applies) @field(all, field_name) = true;
        }
        // A flex has one row-tail state: an uncommitted record tail, a tag
        // row or a record row.
        if (kind == .flex) {
            all.requires_tag_row = false;
            all.requires_record_row = false;
        }
        const literal: Flex.Literal = if (kind == .flex) .quote else .none;
        const word = Descriptor.Word.init(kind, all, literal, Rank.deepest);
        try std.testing.expectEqual(all, word.flags());
        try std.testing.expectEqual(literal, word.literal());
        try std.testing.expectEqual(Rank.deepest, word.rank);
        try std.testing.expect(!word.marked());
    }
}

test "a descriptor word keeps the unlisted-tags tail mark apart from its flags" {
    var word = Descriptor.Word.init(.empty_tag_union, .{ .frozen = true }, .none, Rank.outermost);
    try std.testing.expect(!word.unlistedTagsTail());
    word.setUnlistedTagsTail(true);
    try std.testing.expect(word.unlistedTagsTail());
    try std.testing.expectEqual(DescriptorFlags{ .frozen = true }, word.flags());
    word.setFlag(.frozen, false);
    try std.testing.expect(word.unlistedTagsTail());
    try std.testing.expectEqual(DescriptorFlags{}, word.flags());
    try std.testing.expectEqual(Rank.outermost, word.rank);
    word.setUnlistedTagsTail(false);
    try std.testing.expect(!word.unlistedTagsTail());
}

test "a rigid keeps its tag-row requirement at the bit every other non-flex kind does" {
    const FlagBits = Descriptor.FlagBits;
    try std.testing.expectEqual(@bitOffsetOf(FlagBits.OtherBits, "requires_tag_row"), @bitOffsetOf(FlagBits.RigidBits, "requires_tag_row"));
}

test "a write's flags keep only those the new kind holds" {
    var flags: DescriptorFlags = .{};
    inline for (@typeInfo(DescriptorFlags).@"struct".field_names) |field_name| {
        @field(flags, field_name) = true;
    }
    const on_flex = flags.forKind(.flex);
    try std.testing.expect(!on_flex.structureOnly());
    try std.testing.expect(on_flex.uncommitted_record_tail and on_flex.uncommitted_copy and on_flex.record_pattern_tail);
    try std.testing.expect(on_flex.requires_record_row);
    const on_rigid = flags.forKind(.rigid);
    try std.testing.expect(!on_rigid.structureOnly() and !on_rigid.flexOnly());
    try std.testing.expect(on_rigid.requires_tag_row and on_rigid.requires_record_row);
    for (std.enums.values(ContentKind)) |kind| {
        if (kind == .flex or kind == .rigid) continue;
        const on_kind = flags.forKind(kind);
        try std.testing.expect(!on_kind.flexOnly());
        try std.testing.expect(!on_kind.requires_record_row);
        try std.testing.expect(on_kind.host_fixed_row and on_kind.compared_plain and
            on_kind.annotation_tag_union and on_kind.uncommitted_tag_tail);
    }
}
