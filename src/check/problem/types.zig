//! Problem data types for type checking errors
//!
//! This module contains all the problem/error types that can occur during
//! type checking. These are pure data structures - rendering to user-friendly
//! messages is handled by the report module.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const types_mod = @import("types");
const can = @import("can");

const snapshot = @import("../snapshot.zig");
const context_mod = @import("context.zig");

const CIR = can.CIR;
const Ident = base.Ident;
const Var = types_mod.Var;
const SnapshotContentIdx = snapshot.SnapshotContentIdx;

pub const Context = context_mod.Context;
pub const Category = context_mod.Category;
pub const CopiedRequirement = context_mod.CopiedRequirement;
pub const SharedMethodUses = context_mod.SharedMethodUses;

const ByteListRange = struct { start: u64, count: u64 };

/// Alias into the Store.extra_strings_backing array
pub const ExtraStringIdx = ByteListRange;

/// A range of patterns
pub const MissingPatternsRange = struct { start: u64, count: u64 };

/// The missing patterns a non-exhaustive report does not list.
pub const UnlistedMissingPatterns = union(enum) {
    /// The list holds every missing pattern.
    none,
    /// This many more patterns are missing.
    counted: u64,
    /// More patterns are missing; the check stopped before counting them.
    uncounted,
};

/// The checker relation that recorded a problem, or whose unification queued
/// a dispatch obligation whose problems then belong to it, unless the
/// obligation is an expression's own dispatch, which that expression's
/// relation owns wherever it is queued (design.md "Every Rejection Is
/// Explicit Recovery"). A relation is void at the settled state
/// when it read an erroneous value, and a void relation's problems are
/// withdrawn: an erroneous value relates to nothing. `kind` says which
/// values the relation read.
pub const RelationOwner = struct {
    kind: Kind = .none,
    /// The raw `CIR.Expr.Idx` of the expression that owns the relation.
    expr: u32 = 0,
    /// The item or branch position, for `list_prefix` and `branch`.
    index: u32 = 0,

    pub const Kind = enum(u8) {
        /// Not a relation over values: its problems are never withdrawn.
        none,
        /// The expression's evaluation operands, all read by one relation.
        operands,
        /// The expression's own value.
        value,
        /// A list literal's items up to and including `index`: an item
        /// relates to the item type its earlier items determined.
        list_prefix,
        /// A conditional's or match's branch at `index`, related to the
        /// result its earlier branches determined.
        branch,
    };

    pub const none: RelationOwner = .{};

    pub fn of(kind: Kind, expr: CIR.Expr.Idx, index: u32) RelationOwner {
        return .{ .kind = kind, .expr = @backingInt(expr), .index = index };
    }

    pub fn exprIdx(self: RelationOwner) CIR.Expr.Idx {
        return @fromBackingInt(self.expr);
    }

    pub fn eql(a: RelationOwner, b: RelationOwner) bool {
        return a.kind == b.kind and a.expr == b.expr and a.index == b.index;
    }
};

/// The kind of problem we're dealing with
pub const Problem = union(enum) {
    type_mismatch: TypeMismatch,
    type_apply_mismatch_arities: TypeApplyArityMismatch,
    static_dispatch: StaticDispatch,
    function_operand: FunctionOperand,
    cannot_access_opaque_nominal: CannotAccessOpaqueNominal,
    nominal_type_resolution_failed: NominalTypeResolutionFailed,
    alias_names_no_nominal_type: AliasNamesNoNominalType,
    recursive_alias: RecursiveAlias,
    not_a_where_alias: NotAWhereAlias,
    where_alias_in_type_position: WhereAliasInTypePosition,
    recursive_where_alias: RecursiveWhereAlias,
    where_clause_receiver_not_introduced: WhereClauseReceiverNotIntroduced,
    where_requirement_not_function: WhereRequirementNotFunction,
    redundant_open_tag_union: RedundantOpenTagUnion,
    invalid_nominal_decl_recursion: InvalidNominalDeclRecursion,
    infinite_recursion: VarWithSnapshot,
    anonymous_recursion: VarWithSnapshot,
    polymorphic_recursion: PolymorphicRecursion,
    local_type_escape: LocalTypeEscape,
    row_label_conflict: RowLabelConflict,
    polymorphic_value: VarWithSnapshot,
    polymorphic_var_annotation: PolymorphicVarAnnotation,
    polymorphic_value_annotation: PolymorphicValueAnnotation,
    effectful_top_level: EffectfulTopLevel,
    effectful_comptime_expression: EffectfulComptimeExpression,
    effectful_expect: EffectfulExpect,
    effectful_function_name: EffectfulFunctionName,
    annotation_only_value: AnnotationOnlyValue,
    annotation_only_value_use: AnnotationOnlyValueUse,
    hosted_where_requirement: HostedWhereRequirement,
    derived_method_value_use: DerivedMethodValueUse,
    capturing_method: CapturingMethod,
    unsupported_generated_method: UnsupportedGeneratedMethod,
    associated_item_not_found: AssociatedItemNotFound,
    hosted_unboxed_function: HostedUnboxedFunction,
    hosted_function_not_effectful: HostedFunctionNotEffectful,
    hosted_type_variable_not_boxed: HostedTypeVariableNotBoxed,
    hosted_type_variable_without_source: HostedTypeVariableWithoutSource,
    host_boundary_open_row: HostBoundaryOpenRow,
    host_boundary_optional_field: HostBoundaryOptionalField,
    polymorphic_provided_function: PolymorphicProvidedFunction,
    platform_def_not_found: PlatformDefNotFound,
    platform_hosted_section: PlatformHostedSection,
    comptime_crash: ComptimeCrash,
    comptime_invalid_numeral: ComptimeInvalidNumeral,
    comptime_invalid_quote: ComptimeInvalidQuote,
    comptime_invalid_interpolation: ComptimeInvalidInterpolation,
    comptime_expect_failed: ComptimeExpectFailed,
    comptime_eval_error: ComptimeEvalError,
    invalid_numeric_literal: InvalidNumericLiteral,
    tuple_access_needs_annotation: TupleAccessNeedsAnnotation,
    invalid_tuple_access: InvalidTupleAccess,
    optional_access_of_required_field: OptionalAccessOfRequiredField,
    unset_of_required_field: UnsetOfRequiredField,
    unset_of_defaulted_field: UnsetOfDefaultedField,
    effectful_default_value: EffectfulDefaultValue,
    default_constrains_type_parameter: DefaultConstrainsTypeParameter,
    recursive_default_value: RecursiveDefaultValue,
    circular_value_definition: CircularValueDefinition,
    invalid_recursion: InvalidRecursion,
    recursive_value: RecursiveValue,
    literal_defaulted: LiteralDefaulted,
    non_exhaustive_match: NonExhaustiveMatch,
    non_exhaustive_destructure: NonExhaustiveDestructure,
    redundant_pattern: RedundantPattern,
    unmatchable_pattern: UnmatchablePattern,
    match_alt_binder_missing: MatchAltBinderMissing,
    discarded_var_update: DiscardedVarUpdate,
    comptime_condition: ComptimeCondition,
    generalization_nesting_too_deep: GeneralizationNestingTooDeep,
    derived_parser_error_row: DerivedParserErrorRow,
    derived_codec_open_record: DerivedCodecOpenRecord,
    row_kind_type_argument: RowKindTypeArgument,
    row_kind_conflict: RowKindConflict,

    pub const Idx = enum(u32) { _ };
    pub const Tag = std.meta.Tag(@This());
};

// platform errors //

/// The platform's hosted section disagrees with the hosted functions its
/// exposed type modules declare, or maps a function to an invalid linker symbol.
pub const PlatformHostedSection = struct {
    /// The qualified function name or linker symbol the problem is about
    name: ExtraStringIdx,
    reason: enum {
        /// A hosted function is missing from the hosted section
        function_not_in_section,
        /// A section entry names a function that is not a hosted function
        unknown_function,
        /// A section entry names a function with a Roc implementation
        function_has_implementation,
        /// Two section entries name the same hosted function
        duplicate_function,
        /// Two hosted/provides entries use the same linker symbol
        duplicate_symbol,
        /// The symbol is not a valid external C identifier
        invalid_symbol,
        /// The symbol is one of the fixed runtime symbols (the roc_alloc family)
        reserved_symbol,
        /// The symbol starts with the internal roc__ namespace prefix
        reserved_prefix,
    },
};

/// Error for when a platform expects a def to be defined, but it's not there
pub const PlatformDefNotFound = struct {
    expected_def_ident: Ident.Idx,
    app_region: base.Region,
    platform_region: base.Region,
    ctx: enum { not_found, found_but_not_exported },
};

/// A use of a generic definition that is on a recursion cycle and gives the
/// definition different types from the ones it was itself used at (design.md
/// "Polymorphic Recursion").
pub const PolymorphicRecursion = struct {
    region: base.Region,
};

/// Host-visible functions must be boxed, and `Iter` and `Stream` directly boxed.
pub const HostedUnboxedFunction = struct {
    region: base.Region,
    path: ExtraStringIdx,
};

/// Every function the host provides is effectful, so a hosted declaration
/// must have an effectful function type (`=>`).
pub const HostedFunctionNotEffectful = struct {
    region: base.Region,
};

/// A hosted declaration's one C signature covers every use of it, so its type
/// variables may appear only where the host sees a pointer: inside a `Box`.
pub const HostedTypeVariableNotBoxed = struct {
    region: base.Region,
};

/// The host never learns which type a caller chose for a hosted declaration's
/// type variable, so it can hand Roc a value whose type mentions that variable
/// only if Roc handed it one too. `variable` names the rejected variable when
/// the annotation gave it a name.
pub const HostedTypeVariableWithoutSource = struct {
    region: base.Region,
    variable: ?Ident.Idx,
};

/// Host-bound types must not contain open record or tag-union rows.
pub const HostBoundaryOpenRow = struct {
    region: base.Region,
};

/// Host-bound types must not contain runtime-optional (`?:`) record fields.
pub const HostBoundaryOptionalField = struct {
    region: base.Region,
};

/// A host cannot choose an instantiation of a Roc-provided entrypoint.
pub const PolymorphicProvidedFunction = struct {
    region: base.Region,
    snapshot: SnapshotContentIdx,
    suggestion: ?struct {
        variable: Ident.Idx,
        alias: Ident.Idx,
    },
};

/// A standalone type annotation without an implementation cannot be used as a runtime value.
pub const AnnotationOnlyValue = struct {
    region: base.Region,
};

/// A lookup resolved to a declaration that names no value, so this site has
/// nothing to evaluate.
pub const AnnotationOnlyValueUse = struct {
    region: base.Region,
};

/// A hosted declaration was selected to satisfy a `where` requirement whose
/// result holds a tag union. The requiring function's body may use that union
/// as part of a wider one, and a host's unions have the representation the host
/// was compiled with, so a hosted declaration never serves such a requirement
/// (design.md "Row Joins").
pub const HostedWhereRequirement = struct {
    /// The use that selected the hosted declaration.
    region: base.Region,
    /// The dispatcher type that owns the hosted declaration.
    dispatcher_name: Ident.Idx,
    /// The method the requirement names.
    method_name: Ident.Idx,
};

/// A compiler-derived associated method was used as a value instead of being
/// called. A derived method is a dispatch on its owner type, and only a call
/// dispatches.
pub const DerivedMethodValueUse = struct {
    method_name: Ident.Idx,
    region: base.Region,
};

/// A method of a type declared in a function body refers to a value bound in
/// that function body, directly or through a local function that does.
/// Methods never capture values.
pub const CapturingMethod = struct {
    method_name: Ident.Idx,
    /// The name the method refers to at `region`.
    referenced_name: Ident.Idx,
    /// The value of the enclosing function body that the reference reaches:
    /// `referenced_name` itself, or a value a local function it names uses.
    captured_name: Ident.Idx,
    region: base.Region,
};

/// A bare underscore requested compiler generation for an unsupported associated method.
pub const UnsupportedGeneratedMethod = struct {
    method_name: Ident.Idx,
    region: base.Region,
};

/// A statically named associated constant or function was absent after
/// transparent aliases were resolved to their terminal type.
pub const AssociatedItemNotFound = struct {
    type_name: Ident.Idx,
    item_name: Ident.Idx,
    /// Whether the name was called, which makes it a function rather than a
    /// constant.
    called: bool,
    region: base.Region,
};

/// A mutable `var` whose annotation introduces an unbound type variable. A `var`
/// is never generalized, so a free type variable in its annotation can never be
/// bound—the variable must have a concrete type.
pub const PolymorphicVarAnnotation = struct {
    region: base.Region,
};

/// A value binding whose annotation introduces a type variable. Only a binding
/// whose right-hand side is a function (or a value alias) generalizes, so this
/// binding has exactly one type and cannot quantify the variable.
pub const PolymorphicValueAnnotation = struct {
    /// The binding's name as written, when its pattern is a plain identifier.
    name_region: ?base.Region,
    /// The whole annotation, name included.
    region: base.Region,
    /// The annotated type's text as the suggested thunk's result, without
    /// each `..` that would be redundant there.
    thunk_result: ExtraStringIdx,
    /// The annotation's where clause, from the end of its type through the
    /// end of its last clause (the closing `]` is not included), for the
    /// suggested thunk signature.
    where_region: ?base.Region,
    /// Whether the annotated type is itself a function type, which the
    /// suggested thunk signature must parenthesize.
    type_is_function: bool,
    /// The binding's right-hand side, for the suggested thunk body.
    rhs_region: base.Region,
    /// The annotated function type's arity, when the right-hand side is a
    /// placeholder (`...` or a `crash`) for a function that is not
    /// implemented yet; the report then suggests writing the placeholder
    /// inside a lambda of that arity.
    stub_arity: ?u32,
    /// Whether the annotation writes an anonymous `..` extension.
    writes_open_extension: bool,
    /// Whether the annotation writes a named type variable.
    writes_named_variable: bool,
};

/// The operation that makes checked code effectful, which effect
/// diagnostics name and highlight. When code holds several, it is the one
/// that starts first in the source (`earlier`).
pub const EffectCause = struct {
    kind: Kind,
    region: base.Region,

    pub const Kind = enum(u8) {
        /// A call of an effectful function, including a method call and an
        /// operator or literal whose method is effectful.
        effectful_call,
        /// A `for!` loop, which pulls each item with an effectful `next!`.
        stream_for_loop,
    };

    /// Of two causes, the one that starts first in the source; a cause
    /// nested in another at the same start (a call that is the receiver of
    /// an outer call) ends first and is the one evaluated first.
    pub fn earlier(a: ?EffectCause, b: ?EffectCause) ?EffectCause {
        const x = a orelse return b;
        const y = b orelse return a;
        if (y.region.start.offset != x.region.start.offset) {
            return if (y.region.start.offset < x.region.start.offset) y else x;
        }
        return if (y.region.end.offset < x.region.end.offset) y else x;
    }
};

/// A top-level value definition calls an effectful function or runs a `for!`
/// loop while initializing.
pub const EffectfulTopLevel = struct {
    region: base.Region,
    cause: EffectCause,
};

/// An explicitly selected interactive expression is effectful even though
/// its value must be produced during compile-time finalization.
pub const EffectfulComptimeExpression = struct {
    region: base.Region,
    cause: EffectCause,
};

/// An expect expression is effectful while evaluating its condition.
pub const EffectfulExpect = struct {
    region: base.Region,
    cause: EffectCause,
};

/// Warning for an effectful function binding whose name does not end in `!`.
pub const EffectfulFunctionName = struct {
    region: base.Region,
    cause: FunctionEffectCause,
};

/// Why a function binding is effectful.
pub const FunctionEffectCause = union(enum) {
    /// Its body performs this effectful operation.
    body: EffectCause,
    /// It is a hosted function, which the host provides.
    hosted,
};

/// Diagnostic-only provenance for a type mismatch whose actual value is a
/// function written in place (a lambda) with an effectful body, so the
/// report can show what makes it effectful when a pure function was
/// expected.
pub const EffectfulBody = struct {
    cause: EffectCause,
    /// Set when the expected type is this function's own annotation: the
    /// region of the annotation's type.
    annotation_region: ?base.Region,
    /// Whether the annotated binding's name lacks the trailing `!` an
    /// effectful function's name needs.
    name_lacks_bang: bool,
};

// comptime errors //

/// Declaring-module provenance of a compile-time failure that happened in
/// source inlined from another module (e.g. a `??` field default
/// materialized per specialization). The carrying problem's `region` then
/// highlights this module's consuming compile-time root, and the origin
/// carries the declaring module's exact resolved location as stamped on the
/// failing LIR statement by the lowerer. `module_name` is the declaring
/// module's display name, or its package-qualified name when the bare name
/// collides with the reporting module's.
pub const ComptimeOrigin = struct {
    module_name: ExtraStringIdx,
    line: u32,
    column: u32,
};

/// A crash that occurred during compile-time evaluation
pub const ComptimeCrash = struct {
    message: ExtraStringIdx,
    /// The definition whose compile-time evaluation crashed, or the crash
    /// itself when it lies inside that definition's source.
    region: base.Region,
    /// Where, in this module's source, the crash happened when that is
    /// outside the definition's source (in a helper function the definition
    /// called); the report shows it after the definition. Null when the
    /// crash lies inside the definition, or in another module (see
    /// `origin`).
    failure_region: ?base.Region = null,
    /// See `ComptimeOrigin`.
    origin: ?ComptimeOrigin = null,

    pub const Origin = ComptimeOrigin;
};

/// A numeric literal that a custom `from_numeral` implementation rejected
/// during compile-time evaluation
pub const ComptimeInvalidNumeral = struct {
    message: ExtraStringIdx,
    region: base.Region,
    /// See `ComptimeOrigin`. Structurally always null today: a numeral
    /// conversion root lives in the module that declares the literal, so its
    /// rejection is reported during that module's own finalization. Wired
    /// through the shared resolution anyway so the report cannot silently
    /// misrender if that ever changes.
    origin: ?ComptimeOrigin = null,
};

/// A string literal that a custom `from_quote` implementation rejected
/// during compile-time evaluation
pub const ComptimeInvalidQuote = struct {
    message: ExtraStringIdx,
    region: base.Region,
    /// See `ComptimeOrigin` and the note on `ComptimeInvalidNumeral.origin`.
    origin: ?ComptimeOrigin = null,
};

/// An interpolated string literal that a custom `from_interpolation`
/// implementation rejected during compile-time evaluation
pub const ComptimeInvalidInterpolation = struct {
    message: ExtraStringIdx,
    region: base.Region,
    /// See `ComptimeOrigin`. Reachable cross-module: an interpolation inside
    /// an imported function rejects while the consuming module's compile-time
    /// root evaluates it.
    origin: ?ComptimeOrigin = null,
};

/// An expect that failed during compile-time evaluation
pub const ComptimeExpectFailed = struct {
    message: ExtraStringIdx,
    /// The definition whose compile-time evaluation failed the expect, or
    /// the expect itself when it lies inside that definition's source.
    region: base.Region,
    /// See `ComptimeCrash.failure_region`.
    failure_region: ?base.Region = null,
    /// See `ComptimeOrigin`. Reachable cross-module: an inline `expect`
    /// inside a `??` field default fails while the consuming module's
    /// compile-time root evaluates the inlined copy.
    origin: ?ComptimeOrigin = null,
};

/// An error that occurred during compile-time evaluation
pub const ComptimeEvalError = struct {
    error_name: ExtraStringIdx,
    region: base.Region,
};

// nominal declaration errors //

/// A nominal type declaration whose backing recursion is invalid: the
/// declaration graph contains a cycle that is either structurally infinite
/// (never passes through a tag-union/record payload position), anonymous
/// (never passes back through a nominal declaration's backing), or applied
/// at growing type arguments (a recursive mention whose argument is neither
/// a formal parameter passed straight through nor a type without variables,
/// so no finite set of instantiations covers the declaration).
pub const InvalidNominalDeclRecursion = struct {
    /// The declaration statement's region, which the report highlights.
    region: base.Region,
    /// Snapshot of the offending cyclic type for display.
    snapshot: SnapshotContentIdx,
    /// The declared type's name.
    type_name: Ident.Idx,
    kind: Kind,

    pub const Kind = enum { infinite, anonymous, growing_args, reordered_args };
};

// generic errors //

/// A problem involving a single type variable, with a snapshot for error reporting.
/// Used for recursion errors, invalid extension types, etc.
pub const VarWithSnapshot = struct {
    var_: Var,
    /// The region the report highlights.
    region: base.Region,
    snapshot: SnapshotContentIdx,

    /// If this type was found in a top-level def, the name of that def
    def_name: ?Ident.Idx,
};

/// A binding whose type contains a type declared in a function body that
/// depends on a type variable of a function whose body the binding is not
/// inside, so values of that type would leave the only place its
/// instantiations can be told apart (design.md "Body-Local
/// Types Stay In Their Context").
pub const LocalTypeEscape = struct {
    /// The binding's name.
    region: base.Region,
    def_name: ?Ident.Idx,
    /// The binding's type.
    def_snapshot: SnapshotContentIdx,
    /// The body-local type and its declaration's header.
    type_name: Ident.Idx,
    type_region: base.Region,
    /// The type variable the body-local type depends on, and the binding
    /// that introduces it.
    var_name: Ident.Idx,
    owner_name: ?Ident.Idx,
};

/// One label repeated along a row's extension chain, whose occurrences cannot
/// be the same tag or field (design.md "Row Union Normalization").
pub const RowLabelConflict = struct {
    row_kind: enum { tag_union, record },
    label: Ident.Idx,
    /// The outer occurrence, as a closed single-label row, and the source of
    /// the row part that holds it.
    outer_snapshot: SnapshotContentIdx,
    outer_region: base.Region,
    /// The inner occurrence, likewise.
    inner_snapshot: SnapshotContentIdx,
    inner_region: base.Region,
    /// The value whose type holds the row, when the settled row walk reached
    /// it from one.
    value_region: ?base.Region,
};

// number problems //

/// Number literal doesn't fit in the expected type
pub const NumberDoesNotFit = struct {
    literal_var: Var,
    expected_type: SnapshotContentIdx,
};

/// Negative literal assigned to unsigned type
pub const NegativeUnsignedInt = struct {
    literal_var: Var,
    expected_type: SnapshotContentIdx,
};

/// Invalid numeric literal that cannot be converted to target type
pub const InvalidNumericLiteral = struct {
    literal_var: Var,
    expected_type: SnapshotContentIdx,
    is_fractional: bool,
    region: base.Region,
};

/// Tuple access on an unconstrained value cannot infer the tuple's full arity.
pub const TupleAccessNeedsAnnotation = struct {
    region: base.Region,
    elem_index: u32,
};

/// Optional access (`.?`) of a field whose presence resolved to the concrete
/// `present` fact: the field can never be missing, so the optional access is
/// almost certainly not what the user intended (design.md "Existential
/// Presence", definitely-present optional access).
pub const OptionalAccessOfRequiredField = struct {
    region: base.Region,
    field_name: Ident.Idx,
};

/// Unset (`x: _`) of a field whose presence resolved to `required`: the
/// field is always present, so there is no missing state to select
/// (design.md "In Progress: Unsetting an Optional Field").
pub const UnsetOfRequiredField = struct {
    region: base.Region,
    field_name: Ident.Idx,
};

/// Parser operations must agree on the format-owned error type. Locate the
/// mismatch at the codec relation, not inside a generic helper.
pub const DerivedParserErrorRow = struct {
    region: base.Region,
    /// Snapshot of the selected operation's error type.
    tags_snapshot: SnapshotContentIdx,
    /// Snapshot of the enclosing parser's error type.
    row_snapshot: SnapshotContentIdx,
};

/// A compiler-derived parser or encoder was requested for a record inferred
/// from field uses whose row is still open in its definition's type (a record
/// parameter, or a returned record). Callers may use that record with more
/// fields, so the derived codec's exact field set is not known.
pub const DerivedCodecOpenRecord = struct {
    region: base.Region,
    direction: enum { parse, encode },
    /// Snapshot of the value type the codec was requested for.
    record_snapshot: SnapshotContentIdx,
};

/// Unset (`x: _`) of a field whose presence resolved to `defaulted`: the
/// field is an inline slot with no missing state, and "unsetting" it would
/// have to rematerialize the default—construction behavior, not update
/// (design.md "In Progress: Unsetting an Optional Field").
pub const UnsetOfDefaultedField = struct {
    region: base.Region,
    field_name: Ident.Idx,
};

/// A record field default (`a : U8 ?? expr`) whose expression is effectful.
/// A default is materialized by the compiler at construction sites, so it
/// must be pure (design.md "Defaulted Fields").
pub const EffectfulDefaultValue = struct {
    region: base.Region,
    field_name: Ident.Idx,
    cause: EffectCause,
};

/// A `??` default whose check constrained one of the declaration's type
/// parameters—either a residual dispatch constraint (a literal's
/// `from_numeral`/`from_quote`, or a constraint arriving through a referenced
/// def's instantiated scheme), or a STRUCTURAL pin (the default's type forced
/// the parameter's copy to concrete structure, e.g. `?? []` on `value : a`).
/// Defaults may constrain NO type parameter: type declarations never carry
/// written `where` clauses and the compiler never infers such requirements
/// onto a type, so there is no place the constraint could live (design.md
/// "Defaulted Fields"). The default EXPRESSION may still be polymorphic
/// (e.g. `?? []` on `List(x)`)—it just may not demand anything of a
/// parameter.
pub const DefaultConstrainsTypeParameter = struct {
    region: base.Region,
    field_name: Ident.Idx,
    /// The demanded method for a residual-dispatch-constraint rejection;
    /// null for a structural pin (which demands no method but forces the
    /// parameter to a concrete type all the same) and for a parameter
    /// aliasing (which pins no structure but merges two parameters).
    method_name: ?Ident.Idx,
    type_param: Ident.Idx,
    /// The second parameter of a parameter-aliasing rejection: the default
    /// forces `type_param` and `aliased_param` to be the same type. Null for
    /// the dispatch-constraint and structural-pin forms, which convict a
    /// single parameter.
    aliased_param: ?Ident.Idx,
};

/// A record field default whose literal construction transitively omits the
/// same default again. Materializing such a default cannot terminate
/// (design.md "Defaulted Fields").
pub const RecursiveDefaultValue = struct {
    region: base.Region,
    field_name: Ident.Idx,
};

/// A top-level non-function value in a strict dependency cycle discovered
/// after type-directed dispatch targets have resolved.
pub const CircularValueDefinition = struct {
    ident: Ident.Idx,
    region: base.Region,
};

/// A local definition whose value is a function refers to itself from a
/// function inside it, but is not itself a lambda.
pub const InvalidRecursion = struct {
    ident: Ident.Idx,
    /// The first reference to `ident` inside its definition.
    region: base.Region,
    /// Whether that reference is called.
    called: bool,
    /// How a lambda around the definition can pass its arguments on to it.
    /// Null when that would change what the program does, because evaluating
    /// the definition performs effects or returns from the enclosing function,
    /// and when the definition binds more than `ident`.
    wrapping: ?Wrapping,

    pub const Wrapping = struct {
        /// The name as the definition writes it.
        name: base.Region,
        /// The definition's right-hand side.
        definition: base.Region,
        arity: u32,
        /// Whether the definition needs parentheses to be called.
        parenthesize: bool,
    };
};

/// A function inside a local value's definition refers to that value, which
/// is not a function.
pub const RecursiveValue = struct {
    ident: Ident.Idx,
    /// The first reference to `ident` inside its definition.
    region: base.Region,
};

/// Tuple access on a value whose resolved type proves the access is invalid.
pub const InvalidTupleAccess = struct {
    region: base.Region,
    elem_index: u32,
    reason: union(enum) {
        not_tuple,
        index_out_of_bounds: u32,
    },
};

/// Warning (the Haskell §4.3.4 / `-Wtype-defaults` analogue): an open literal
/// (number or string) unreachable from its definition's type was defaulted at the
/// generalization boundary. Such a literal is shared by every instantiation of the
/// def and can never adapt per call site; the warning lets the user pin a
/// different type with an annotation.
pub const LiteralDefaulted = struct {
    literal_var: Var,
    /// Which kind defaulted (numeral vs. quote), so the report can word the
    /// message and hint per kind.
    kind: types_mod.StaticDispatchConstraint.LiteralKind,
    /// Snapshot of the committed default type (e.g. `Dec`) for rendering.
    default_snapshot: SnapshotContentIdx,
    /// The literal's own source region.
    region: base.Region,
};

/// Error when a stmt expression returns a non-empty record value
pub const UnusedValue = struct {
    var_: Var,
    snapshot: SnapshotContentIdx,
};

// type mismatch //

/// Why the record of a use of a binding that quantified the record's tail
/// could not become the type the use asked for (design.md "Uncommitted
/// Record Tails"). A use may close that record or make it a nominal type
/// with exactly its fields stored the same way; the report names what else
/// the use asked for.
pub const RecordTailRefusal = union(enum) {
    /// The nominal type declares unnamed fields, so its values are not
    /// stored like the record.
    padded_nominal: PaddedNominal,
    /// The use asked for an optional or defaulted field the record was
    /// built without.
    added_field: AddedField,
    /// The binding compared or hashed the record as a plain one, so it stays
    /// one (design.md "Methods On Open Rows"). The payload is the nominal
    /// type the record was to become.
    compared_plain: Ident.Idx,
    /// The binding compared or hashed the tag union as a plain one, so it
    /// stays one. The payload is the nominal type the tag union was to
    /// become.
    compared_plain_tags: Ident.Idx,
    /// A nominal type over a record met a committed plain record (one an
    /// annotation wrote, or one committed after it was built): a plain record
    /// never becomes a nominal type, and a nominal type is never a plain
    /// record.
    plain_record: PlainRow,
    /// A nominal type over a tag union met a committed plain tag union.
    plain_tag_union: PlainRow,
    /// A non-exhaustive nominal type met a tag union whose row a match or
    /// pattern closed: the union has exactly the tags its branches handle,
    /// and the type may gain others (design.md "Non-Exhaustive Nominal Tag
    /// Unions"). The payload is the nominal type.
    closed_tags_non_exhaustive: Ident.Idx,

    /// Which refusal this is.
    pub const Kind = std.meta.Tag(RecordTailRefusal);

    /// A record the use asked to become a nominal type that declares unnamed
    /// fields.
    pub const PaddedNominal = struct {
        /// The nominal type the record was to become.
        nominal: Ident.Idx,
        /// The record is one the binding takes apart with a record pattern,
        /// rather than one it builds.
        taken_apart: bool,
        /// The nominal type has an optional or defaulted field the record
        /// lacks, so a nominal record pattern for it must end with `..`.
        omits_omittable_field: bool,
    };

    /// A record the use asked for a field it lacks.
    pub const AddedField = struct {
        /// The field the use asked for that the record lacks.
        field: Ident.Idx,
        /// The nominal type the record was to become, when it was one.
        nominal: ?Ident.Idx,
        /// The record is one the binding takes apart with a record pattern,
        /// rather than one it builds.
        taken_apart: bool,
    };

    /// A nominal type that met a committed plain row of its own kind, whose
    /// labels fit the nominal's.
    pub const PlainRow = struct {
        /// The nominal type.
        nominal: Ident.Idx,
        /// Which side of the relation was the plain row.
        plain_side: Side,
        /// The nominal type declares unnamed fields.
        nominal_padded: bool,
        /// The nominal type is opaque and this module is not its module, so
        /// its values can be neither built nor taken apart here.
        nominal_opaque: bool,

        pub const Side = enum { expected, actual };
    };

    /// Whether the record is one the binding takes apart with a record
    /// pattern, rather than one it builds.
    pub fn takenApart(self: RecordTailRefusal) bool {
        return switch (self) {
            .padded_nominal => |padded| padded.taken_apart,
            .added_field => |added| added.taken_apart,
            .compared_plain, .compared_plain_tags, .plain_record, .plain_tag_union, .closed_tags_non_exhaustive => false,
        };
    }
};

/// Why a failed relation follows from a body-local type leaving the
/// functions its identity depends on.
pub const LocalTypeEscapeCause = union(enum) {
    /// Two applications of the declaration disagreed at a context argument:
    /// values of two instantiations of its functions met.
    context_argument: types_mod.NominalDecl.Idx,
    /// A root operand, a side of the failed leaf pair, or a failed
    /// requirement's dispatcher was this context variable (its annotation's
    /// variable) in a relation checked after the binding owning it, which
    /// only a value of the type that left that binding's body could carry
    /// there.
    context_variable: Var,
};

/// These two variables mismatch. This should usually be cast into a more
/// specific error depending on context.
pub const TypeMismatch = struct {
    types: TypePair,
    /// The region of the actual operand, which the report highlights unless
    /// its context names a region of its own.
    actual_region: base.Region,
    /// Where this type mismatch occurred (for contextual error messages)
    context: Context = .none,
    /// Provenance for a failed method requirement copied from another definition.
    /// Only the recorded failure needs it, not each expression's expectation.
    copied_requirement: ?CopiedRequirement = null,
    /// Exact structural evidence retained by unification so reports can show
    /// a nested mismatch hidden behind the root operands. This is populated
    /// only for contexts that consume it.
    evidence: TypeMismatchEvidence = .none,
    /// The pair whose relation failed, snapshotted before the root operands
    /// were poisoned.
    leaf: ?TypePair = null,
    /// Set when `leaf` failed because the use gave one instantiated
    /// interpolation's values different types.
    interpolation_tie: ?InterpolationTie = null,
    /// Set when the actual type carries a tag row a host-boundary annotation
    /// wrote, which never widens (design.md "Row Joins"); the report says
    /// how to write the value again, tag by tag, instead.
    host_fixed_row: bool = false,
    /// The value whose host function `host_fixed_origin`, or a `?` context's
    /// `hosted_origin`, names, until the end of checking traces it.
    host_origin_value: ?CIR.Expr.Idx = null,
    /// The hosted function the actual value's row is forwarded from, when the
    /// forwarding path is unchanged. Diagnostic-only provenance.
    host_fixed_origin: ?Ident.Idx = null,
    /// Set when the relation failed because it required one type to have two
    /// different methods of the same name.
    method_conflict: ?MethodConflict = null,
    /// The body-local type whose escape this failure follows from, withdrawn
    /// once the escape rule reports that type (design.md "Body-Local Types
    /// Stay In Their Context").
    local_type_escape: ?LocalTypeEscapeCause = null,
    /// Set when the relation failed because a use's record asked for more
    /// than the record its binding built or took apart.
    record_tail_refusal: ?RecordTailRefusal = null,
    /// How the report suggests turning the actual value into the expected
    /// builtin `Str`.
    str_conversion: StrConversion = .none,
    /// Set while `str_conversion` waits for the solved types of the
    /// conversion methods (`StrMethod`) of a type declared in the module
    /// being checked; the checker decides `str_conversion` from them and
    /// clears this once every binding group is checked, before any report is
    /// built.
    pending_str_methods: ?PendingStrMethods = null,
    /// Set when the relation failed because a row variable's kind refused
    /// the type related to it (design.md "Record Row Variables").
    row_kind_refusal: ?RowKindRefusal = null,
    /// Set when the relation failed because a tag row a `match` closed by
    /// inference refused a tag (design.md "Uncommitted Tag Tails"): the
    /// report shows that match as the reason the row has only its tags.
    tag_tail_closing: ?TagTailClosing = null,
    /// Set when the actual value is a lambda whose body is effectful.
    effectful_body: ?EffectfulBody = null,
};

/// The two kinds of row a variable written after `..` can be (design.md
/// "Record Row Variables").
pub const RowKind = enum { record, tag_union };

/// A row variable whose kind refused the type a relation gave it.
pub const RowKindRefusal = struct {
    /// The variable, as the report names it.
    variable: SnapshotContentIdx,
    kind: RowKind,
};

/// A nominal type's argument for a formal its backing uses as a row's
/// extension is not a row of that kind, such as `T(U8)` for
/// `T(b) := { x : U8, ..b }`.
pub const RowKindTypeArgument = struct {
    /// The argument as written.
    region: base.Region,
    type_name: Ident.Idx,
    argument: SnapshotContentIdx,
    kind: RowKind,
};

/// A variable an annotation or type declaration writes after one kind of
/// row's `..` is already the extension of the other kind.
pub const RowKindConflict = struct {
    /// The variable, where it is written after this row's `..`.
    region: base.Region,
    variable: SnapshotContentIdx,
    /// The kind of the row whose `..` is at `region`.
    kind: RowKind,
};

/// A `match` that closed an inferred tag row to the tags its branches name.
pub const TagTailClosing = struct {
    match_expr: CIR.Expr.Idx,
    /// The values no branch matches once the row holds a tag no branch
    /// names, written as a pattern whose `<other>` stands for such a
    /// tag, when that is why the match closed the row rather than its
    /// branches naming every tag the row can hold.
    uncovered_row: ?ExtraStringIdx,

    /// What `uncovered_row` writes for a tag no branch names.
    pub const other_tag = "<other>";
};

/// Two requirements of one method on the same type that cannot agree. A type
/// has one method of each name, so no type can satisfy both.
pub const MethodConflict = struct {
    method_name: Ident.Idx,
    /// Whether one of the requirements came from an operator, which the
    /// report names alongside the method it calls.
    from_operator: bool,
    /// Display text of each required method type.
    first_type: ExtraStringIdx,
    second_type: ExtraStringIdx,
};

/// The conversion methods of a type declared in the module being checked,
/// whose solved types decide a type mismatch's `str_conversion`.
pub const PendingStrMethods = struct {
    /// The type of each `StrMethod` the type has, indexed by the method.
    method_vars: std.EnumArray(StrMethod, ?Var),
    /// The type's declaration in its module.
    owner_decl: ?u32,
    /// The conversion when the type has no `to_str` method and neither other
    /// method converts its values.
    absent: StrConversion,
};

/// A method that converts a value to a `Str`, by name. `to_str` is the
/// conventional one; a type without it may name a conversion that can fail
/// `try_to_str` or `to_str_try`.
pub const StrMethod = enum {
    to_str,
    try_to_str,
    to_str_try,

    /// The method's name, as written in source.
    pub fn text(self: StrMethod) []const u8 {
        return @tagName(self);
    }

    /// A call of the method on a value, as a hint writes it.
    pub fn callText(self: StrMethod) []const u8 {
        return switch (self) {
            .to_str => ".to_str()",
            .try_to_str => ".try_to_str()",
            .to_str_try => ".to_str_try()",
        };
    }
};

/// The way a report suggests turning a value into a `Str` when it is used
/// where the builtin `Str` is needed, decided by the checker from the value's
/// type and that type's methods.
pub const StrConversion = union(enum) {
    /// The value's type is not one a hint applies to.
    none,
    /// Calling the method on the value gives a `Str`.
    call: StrMethod,
    /// Calling the method on the value gives a `Try` whose `Ok` holds a
    /// `Str`, so the caller also handles its `Err` case.
    call_then_handle_err: StrMethod,
    /// The value's type is a nominal type declared in the module being
    /// checked, and it has no method that converts its values to a `Str`.
    define_to_str,
    /// The value's type has no method that converts it to a `Str`, and
    /// `Str.inspect` gives a representation of it for debugging.
    inspect,
};

/// A use of a generalized definition gave the values one of its
/// interpolations shares between them different types: the interpolation
/// converts them all with one `from_interpolation` call, so they have one
/// item type (design.md "Builtin Str Interpolation Part Compatibility").
pub const InterpolationTie = struct {
    /// The interpolation in this module's source, or null when the
    /// definition is in another module.
    interpolation_region: ?base.Region,
    /// The use that instantiated the definition.
    use_region: base.Region,
};

/// The expected and actual types in a type mismatch
pub const TypePair = struct {
    expected_var: Var,
    expected_snapshot: SnapshotContentIdx,
    actual_var: Var,
    actual_snapshot: SnapshotContentIdx,
};

/// Exact mismatch operands selected by unification after a record-backed
/// nominal application has been opened and instantiated. Root `TypePair`
/// snapshots preserve the user's named types; this evidence preserves the
/// structural reason those types failed to relate.
pub const TypeMismatchEvidence = union(enum) {
    none,
    record: struct {
        expected_snapshot: SnapshotContentIdx,
        actual_snapshot: SnapshotContentIdx,
    },
};

/// Problem data for platform requirement type mismatches
pub const IncompatiblePlatformRequirement = struct {
    /// The identifier that the platform requires
    required_ident: Ident.Idx,
};

/// Problem data for cross-module import type mismatches
pub const CrossModuleImport = struct {
    import_region: CIR.Expr.Idx,
    module_idx: CIR.Import.Idx,
};

/// Problem data for a non-exhaustive match expression
pub const NonExhaustiveMatch = struct {
    match_expr: CIR.Expr.Idx,
    /// Checked display text, retained independently of solver snapshots.
    condition_type: ExtraStringIdx,
    /// Range into the problems store's missing_patterns_backing for pattern indices
    missing_patterns: MissingPatternsRange,
    /// The missing patterns `missing_patterns` leaves out.
    unlisted_missing: UnlistedMissingPatterns,
    /// The name of a non-exhaustive nominal type whose unlisted tags a
    /// missing pattern needs; empty when no missing pattern needs one.
    unlisted_tags_type: ExtraStringIdx,
    /// This was discovered by compile-time evaluation taking the generated miss branch.
    empirical: bool = false,
};

/// Problem data for a non-exhaustive destructuring pattern
pub const NonExhaustiveDestructure = struct {
    pattern: CIR.Pattern.Idx,
    /// Checked display text, retained independently of solver snapshots.
    value_type: ExtraStringIdx,
    /// Range into the problems store's missing_patterns_backing for pattern indices
    missing_patterns: MissingPatternsRange,
    /// The missing patterns `missing_patterns` leaves out.
    unlisted_missing: UnlistedMissingPatterns,
    /// The name of a non-exhaustive nominal type whose unlisted tags a
    /// missing pattern needs; empty when no missing pattern needs one.
    unlisted_tags_type: ExtraStringIdx,
    /// This was discovered by compile-time evaluation taking the generated miss branch.
    empirical: bool = false,
};

/// Source nested generalization scopes deeper than a type descriptor's rank
/// can record (`types.Rank.deepest`). `region` is the definition or
/// expression whose scope first went past the limit. Reported once per
/// module.
pub const GeneralizationNestingTooDeep = struct {
    region: base.Region,
};

/// A conditional expression was known while checking, so it will always make the same choice.
pub const ComptimeCondition = struct {
    /// The checked value whose evaluation must succeed for this warning to stand.
    expr: CIR.Expr.Idx,
    kind: enum {
        if_condition,
        if_guard,
        match_scrutinee,
    },
    region: base.Region,
};

/// The part of a match branch that a redundant or unmatchable pattern problem
/// is about: either every `|` alternative of the branch, or one alternative.
/// Zero is the whole branch; an alternative stores its index plus one.
pub const MatchBranchPart = enum(u32) {
    whole_branch = 0,
    _,

    /// The alternative at this zero-based index within its branch.
    pub fn alternative(index: u32) MatchBranchPart {
        return @fromBackingInt(@backingInt(collections.OptionalU32.some(index)));
    }

    /// The zero-based alternative index, or null for the whole branch.
    pub fn alternativeIndex(self: MatchBranchPart) ?u32 {
        return @as(collections.OptionalU32, @fromBackingInt(@backingInt(self))).get();
    }
};

/// Problem data for a redundant pattern in a match
pub const RedundantPattern = struct {
    match_expr: CIR.Expr.Idx,
    branch_index: u32,
    part: MatchBranchPart,
};

/// Problem data for a match pattern that no value can ever match
pub const UnmatchablePattern = struct {
    match_expr: CIR.Expr.Idx,
    branch_index: u32,
    part: MatchBranchPart,
    reason: Reason = .uninhabited,

    /// Why no value can match the pattern.
    pub const Reason = union(enum) {
        /// The pattern matches a type that has no possible values.
        uninhabited,
        /// The pattern needs this tag, which the matched value's type holds
        /// only because `match` patterns asked for it: nothing in the module
        /// produces it (design.md "Pattern-Only Tags").
        tag_never_produced: Ident.Idx,
    };
};

/// A name bound by one `|` alternative of a match branch but not by another,
/// so the branch body could not know its value when the other alternative matched.
pub const MatchAltBinderMissing = struct {
    match_expr: CIR.Expr.Idx,
    binder_ident: Ident.Idx,
    /// The alternative that does not bind the name.
    missing_pattern: CIR.Pattern.Idx,
    branch_index: u32,
    /// Zero-based index of an alternative that binds the name.
    bound_pattern_index: u32,
    /// Zero-based index of the alternative that does not bind the name.
    missing_pattern_index: u32,
};

/// A statement that calls a method on a `var` and discards the result, which
/// could have been assigned back to that `var` (e.g. `$acc.append(e)`).
pub const DiscardedVarUpdate = struct {
    /// The discarded method call.
    expr_region: base.Region,
    /// The called method's name, without the `.` before it.
    method_name_region: base.Region,
    /// The `var` the method was called on.
    var_ident: Ident.Idx,
};

// static dispatch //

/// Error related to static dispatch
pub const StaticDispatch = union(enum) {
    dispatcher_not_nominal: DispatcherNotNominal,
    dispatcher_does_not_impl_method: DispatcherDoesNotImplMethod,
    type_does_not_support_equality: TypeDoesNotSupportEquality,
    type_does_not_support_map: TypeDoesNotSupportMap,
    undetermined_codec_type: UndeterminedCodecType,
    unresolved_dispatcher: UnresolvedDispatcher,
    recursive_dispatch: RecursiveDispatch,
    undetermined_type: UndeterminedType,
    local_value_method: LocalValueMethod,
};

/// A dispatch selected an associated binding of a type declared in a function
/// body that is a value of that body, not a local procedure: nothing
/// dispatches to such a binding (design.md "Methods Never Capture").
pub const LocalValueMethod = struct {
    dispatcher_snapshot: SnapshotContentIdx,
    fn_var: Var,
    /// The region of the dispatch's callable, which the report highlights.
    fn_region: base.Region,
    method_name: Ident.Idx,
};

/// A requirement failed on a type that never resolved to a concrete type: a
/// defaulting decision chose the type, and the chosen default cannot satisfy
/// every requirement on it. Reported once per defaulted type as a missing
/// method, in terms of the type as the program wrote it—never the default the
/// checker chose, which the user did not write.
pub const UndeterminedType = struct {
    /// Where the undetermined type comes from: the literal itself, or the
    /// expression that owns the failed requirement.
    region: base.Region,
    subject: Subject,
    /// The type before the default was committed, listing every requirement
    /// on it. Absent for a shared-literal conflict, whose only requirements
    /// are the two literals themselves.
    requirements_snapshot: ?SnapshotContentIdx,
    /// The requirement whose failure was observed first.
    method_name: Ident.Idx,
    /// The requirement came from a desugared operator, which the report names
    /// instead of its method.
    is_binop: bool,
    /// For a literal subject: none of the built-in types the literal's kind
    /// can default to has `method_name`, so an annotation naming a built-in
    /// type cannot help. Always false for other subjects.
    builtin_candidates_lack_method: bool = false,
    /// For a shared-literal subject: the two literals are arguments of two
    /// calls to one mutable variable, which is why they share a type.
    through_var: ?ThroughVar = null,

    /// A mutable variable two literals of different kinds were passed to.
    pub const ThroughVar = struct {
        /// The variable's name.
        ident: Ident.Idx,
        /// The other literal, passed in another call to the variable.
        other_literal_region: base.Region,
    };

    pub const Subject = enum {
        number_literal,
        string_literal,
        value,
        /// A string literal and a number literal share the type, and the
        /// failed requirement is the string literal's own conversion; the
        /// region is that string literal.
        string_literal_shared_with_number,
        /// The mirror case: the failed requirement is a number literal's own
        /// conversion, and the type is shared with a string literal.
        number_literal_shared_with_string,
    };
};

/// Error when a static dispatch method is called on a receiver whose type is an
/// unresolved type variable that no instantiation can ever pin down (an
/// "ambiguous type variable"). Examples: `poly().to_i128()` or `poly() == poly()`
/// where `poly` returns a free variable. Unresolved type variables have no
/// methods, so the dispatch is genuinely ambiguous.
pub const UnresolvedDispatcher = struct {
    /// Region of the offending dispatch call expression (the primary underline
    /// target).
    region: base.Region,
    /// Optional secondary region (the call/argument that left the receiver's type
    /// undetermined) for the per-instantiation, helper-hidden case. When non-null
    /// and distinct from `region`, the renderer shows a connecting note and a
    /// second source region (mirroring `buildNumberUsedAsNonNumber`). When null—
    /// or equal to `region`, i.e. the dispatch IS the call site—only the primary
    /// region is shown, so the direct cases render identically to before.
    secondary_region: ?base.Region,
    /// Snapshot of the dispatcher (receiver) type for rendering.
    dispatcher_snapshot: SnapshotContentIdx,
    /// The dispatch method's name (e.g. `to_i128` for a method call, or `is_eq` /
    /// `plus` / `is_lt` etc. for a desugared operator). When this is a desugared
    /// operator the renderer maps it back to the source operator symbol.
    method_name: Ident.Idx,
    /// True when this constraint originated from a desugared operator (`==`, `+`,
    /// `<`, etc.), in which case the renderer shows the operator symbol rather
    /// than the desugared method name.
    is_binop: bool,
    /// For desugared equality (`==`/`!=`), whether the source operator was `!=`.
    binop_negated: bool,
    /// True when checking inserted an explicit runtime-error node for this
    /// diagnostic, so post-check lowering can safely continue through it.
    runtime_error_inserted: bool,
};

/// Error when you try to static dispatch on something that's not a nominal type
pub const DispatcherNotNominal = struct {
    dispatcher_var: Var,
    /// The dispatcher's region, which a literal's report shows when the
    /// literal has no region of its own.
    dispatcher_region: base.Region,
    dispatcher_snapshot: SnapshotContentIdx,
    fn_var: Var,
    /// The region of the constraint's callable, highlighted when there is no
    /// `owner_region`.
    fn_region: base.Region,
    method_name: Ident.Idx,
    origin: types_mod.StaticDispatchConstraint.Origin,
    /// Region of the expression that owns the failed obligation (see
    /// `DispatcherDoesNotImplMethod.owner_region`).
    owner_region: ?base.Region = null,
    /// Numeric literal info for `from_literal` constraints of kind `numeral`
    num_literal: ?types_mod.NumeralInfo = null,
    /// Source region of the string literal for `from_literal` constraints of
    /// kind `quote` or `interpolation`
    string_literal_region: ?base.Region = null,
    /// Set when the obligation is a copy a use made out of another
    /// definition's type.
    copied: ?CopiedRequirement = null,
    /// Set when the dispatcher is a context variable of a body-local type
    /// (`TypeMismatch.local_type_escape`).
    local_type_escape: ?LocalTypeEscapeCause = null,
};

/// Error when you try to static dispatch but the dispatcher does not have that method
pub const DispatcherDoesNotImplMethod = struct {
    dispatcher_var: Var,
    /// The dispatcher's region (see `DispatcherNotNominal.dispatcher_region`).
    dispatcher_region: base.Region,
    dispatcher_snapshot: SnapshotContentIdx,
    dispatcher_type: DispatcherType,
    fn_var: Var,
    /// The region of the constraint's callable, highlighted when there is no
    /// `owner_region`.
    fn_region: base.Region,
    method_name: Ident.Idx,
    origin: types_mod.StaticDispatchConstraint.Origin,
    /// Region of the expression that owns the failed obligation: the use of a
    /// scheme whose instantiation created it (for example the call `f(x)` that
    /// passes `x` to a function whose `where` clause `x`'s type violates). The
    /// violation is reported there. Null for an ownerless definition-site
    /// constraint, which is reported at its own provenance.
    owner_region: ?base.Region = null,
    /// Optional numeric literal info for `from_literal` constraints of kind `numeral`
    num_literal: ?types_mod.NumeralInfo = null,
    /// Source region of the string literal for `from_literal` constraints of
    /// kind `quote` or `interpolation`
    string_literal_region: ?base.Region = null,
    /// How the report suggests turning the literal into the builtin `Str`
    /// when the dispatcher is `Str`.
    str_conversion: StrConversion = .none,
    /// Set when the obligation is a copy a use made out of another
    /// definition's type.
    copied: ?CopiedRequirement = null,
    /// Set when the dispatcher is a context variable of a body-local type
    /// (`TypeMismatch.local_type_escape`).
    local_type_escape: ?LocalTypeEscapeCause = null,
    /// Set when the method is called on a record or tag union whose row ends
    /// in a row variable an annotation names, whose `where` clause lacks it.
    annotated_row: ?AnnotatedRow = null,
    /// Set when the dispatcher's type would derive the method from the types
    /// it contains, but one of them can never support it.
    derive_blocker: ?DeriveBlocker = null,

    /// Type of the dispatcher
    pub const DispatcherType = enum { nominal, rigid };

    pub const AnnotatedRow = struct {
        /// The record or tag union the method is called on.
        value_snapshot: SnapshotContentIdx,
        /// The row variable's written name; null for an anonymous `..`.
        row_name: ?Ident.Idx,
        kind: Kind,

        pub const Kind = enum { record, tag_union };
    };
};

/// The part of a type that keeps a derived `is_eq` or `to_hash` from being
/// built from the types it contains.
pub const DeriveBlocker = struct {
    snapshot: SnapshotContentIdx,
    kind: Kind,

    pub const Kind = enum {
        /// A nominal type that has no such method.
        missing_method,
        /// A function type, which can never be compared or hashed.
        function,
    };
};

/// An operator used on a function (design.md "Function operand rejection").
/// `==` and `!=` report `TypeDoesNotSupportEquality` instead.
pub const FunctionOperand = struct {
    operator: Operator,
    operand_region: base.Region,
    operand_snapshot: SnapshotContentIdx,

    pub const Operator = union(enum) {
        binop: CIR.Expr.Binop.Op,
        /// Prefix `-`.
        negate,
        /// Prefix `!`.
        not,
        /// The operand before `?`.
        try_question,
        /// The operand before `??`.
        try_default,

        /// The operator as it is written in source.
        pub fn symbol(self: Operator) []const u8 {
            return switch (self) {
                .binop => |op| switch (op) {
                    .add => "+",
                    .sub => "-",
                    .mul => "*",
                    .div => "/",
                    .rem => "%",
                    .div_trunc => "//",
                    .lt => "<",
                    .gt => ">",
                    .le => "<=",
                    .ge => ">=",
                    .eq => "==",
                    .ne => "!=",
                    .@"and" => "and",
                    .@"or" => "or",
                    .range_exclusive => "..<",
                    .range_inclusive => "..=",
                },
                .negate => "-",
                .not => "!",
                .try_question => "?",
                .try_default => "??",
            };
        }
    };
};

/// Error when an anonymous type (record, tuple, tag union) doesn't support equality
/// because one or more of its components contain types that don't have is_eq
pub const TypeDoesNotSupportEquality = struct {
    dispatcher_var: Var,
    dispatcher_snapshot: SnapshotContentIdx,
    /// Set when the dispatcher's type derives `is_eq` from the types it
    /// contains, but one of them can never support it. For an anonymous
    /// structure, whose report explains each function inside it, only a
    /// nominal part is set here.
    derive_blocker: ?DeriveBlocker = null,
    fn_var: Var,
    /// The region of the constraint's callable, highlighted when there is no
    /// `owner_region`.
    fn_region: base.Region,
    origin: types_mod.StaticDispatchConstraint.Origin,
    /// Region of the expression that owns the failed obligation (see
    /// `DispatcherDoesNotImplMethod.owner_region`).
    owner_region: ?base.Region = null,
};

/// Error when compiler-derived `map`/`map!` cannot select one direct tag
/// payload to transform under the language's zero-sized-payload rules.
pub const TypeDoesNotSupportMap = struct {
    dispatcher_snapshot: SnapshotContentIdx,
    fn_var: Var,
    /// The region of the constraint's callable, highlighted when there is no
    /// `owner_region`.
    fn_region: base.Region,
    method_name: Ident.Idx,
    /// Region of the expression that owns the failed obligation (see
    /// `DispatcherDoesNotImplMethod.owner_region`).
    owner_region: ?base.Region = null,
};

/// Error when a compiler-derived `parser_for` or `encoder_for` is used at a type
/// part of which never resolves to a concrete type (for example the element
/// type of `List.parser_for(format)` when the parsed list is never used), so
/// that part has no method to derive the codec from.
pub const UndeterminedCodecType = struct {
    dispatcher_snapshot: SnapshotContentIdx,
    fn_var: Var,
    /// The region of the constraint's callable, highlighted when there is no
    /// `owner_region`.
    fn_region: base.Region,
    method_name: Ident.Idx,
    /// Region of the expression that owns the failed obligation (see
    /// `DispatcherDoesNotImplMethod.owner_region`).
    owner_region: ?base.Region = null,
};

/// Error when satisfying a static-dispatch constraint immediately requires the
/// same static-dispatch constraint again on the same dispatcher type, or on a
/// dispatcher that strictly structurally contains an earlier dispatcher on the
/// same derivation chain. `grown_from_snapshot` is that earlier, strictly
/// smaller dispatcher in the growing-receiver case.
pub const RecursiveDispatch = struct {
    dispatcher_snapshot: SnapshotContentIdx,
    fn_var: Var,
    /// The region of the dispatch's callable, which the report highlights.
    fn_region: base.Region,
    method_name: Ident.Idx,
    grown_from_snapshot: ?SnapshotContentIdx = null,
};

// nominal type errors //

/// Error when you try to use an opaque nominal type constructor
pub const CannotAccessOpaqueNominal = struct {
    var_: Var,
    /// The region of the use, which the report highlights.
    region: base.Region,
    nominal_type_name: Ident.Idx,
};

/// Compiler bug: a nominal type variable doesn't resolve to a nominal_type structure.
/// This should never happen because:
/// 1. The canonicalizer only creates nominal patterns/expressions for
///    s_nominal_decl and s_alias_decl statements, and an alias that names no
///    nominal type is reported as `alias_names_no_nominal_type`
/// 2. generateNominalDecl always sets the decl_var to a nominal_type structure
/// 3. instantiateVar and copyVar preserve the nominal_type structure
pub const NominalTypeResolutionFailed = struct {
    var_: Var,
    /// The region of the use, which the report highlights.
    region: base.Region,
    nominal_type_decl_var: Var,
};

/// Error when a nominal construction or pattern names an alias whose type is
/// not a nominal type, so there is no nominal type to construct or match.
pub const AliasNamesNoNominalType = struct {
    var_: Var,
    /// The region of the use, which the report highlights.
    region: base.Region,
    alias_name: Ident.Idx,
};

// type declaration errors //

/// Error when you try to apply the wrong number of arguments to a type in
/// an annotation
pub const TypeApplyArityMismatch = struct {
    type_name: base.Ident.Idx,
    region: base.Region,
    num_expected_args: u32,
    num_actual_args: u32,
};

/// Error when a type alias references itself (aliases cannot be recursive)
/// Use nominal types (:=) for recursive types instead
pub const RecursiveAlias = struct {
    type_name: base.Ident.Idx,
    region: base.Region,
};

/// Error when a where clause names something that is not a where alias, such as
/// an ordinary type (e.g. `where [a.Str]`).
pub const NotAWhereAlias = struct {
    name: base.Ident.Idx,
    region: base.Region,
};

/// Error when a where alias is used where a type is expected.
pub const WhereAliasInTypePosition = struct {
    name: base.Ident.Idx,
    region: base.Region,
};

/// Error when a where alias's constraints reach the alias itself, directly or
/// through other where aliases.
pub const RecursiveWhereAlias = struct {
    name: base.Ident.Idx,
    region: base.Region,
};

/// Error when a where clause attempts to add a constraint to a rigid type
/// variable introduced by a different annotation.
pub const WhereClauseReceiverNotIntroduced = struct {
    type_var_name: base.Ident.Idx,
    requirement: Requirement,
    region: base.Region,

    /// What the where clause tried to add to the receiver.
    pub const Requirement = union(enum) {
        /// A method constraint, by the method's name.
        method: base.Ident.Idx,
        /// A where alias reference, by the where alias's name.
        where_alias: base.Ident.Idx,
    };
};

/// Error when a where clause requires a method whose type is not a function.
pub const WhereRequirementNotFunction = struct {
    method_name: base.Ident.Idx,
    region: base.Region,
};

/// Warning for an explicit anonymous `..` on a tag union in an output position
/// of an annotation whose binding generalizes regardless (a function, a pure
/// signature, a value alias). Tag unions there are implicitly open, so the
/// `..` is redundant.
pub const RedundantOpenTagUnion = struct {
    /// The region of the `..` itself
    region: base.Region,
};
