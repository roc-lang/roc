//! Context and Category types for precise type error reporting.
//!
//! Inspired by Elm's Type/Error.hs, these types track:
//! - Context: WHERE a type error occurred (syntactic context)
//! - Category: WHAT kind of value/type is involved
//!
//! This enables error messages like "in the 2nd argument of `map`" instead of
//! generic "type mismatch" errors.

const base = @import("base");
const types_mod = @import("types");
const can = @import("can");

const snapshot = @import("../snapshot.zig");

const Ident = base.Ident;
const Var = types_mod.Var;
const CIR = can.CIR;

/// A requirement a use copied out of another definition's type, failing
/// because of the type that use gives it. The failure is reported at the use.
pub const CopiedRequirement = struct {
    /// The use the failure is reported at: the expression that owns the
    /// obligation, or else the use whose type copied the requirement.
    use_region: base.Region,
    /// The expression in the copied definition that introduced the
    /// requirement, when it has one.
    requirement_region: ?base.Region = null,
    /// The uses of one method that the copied definition's type made one
    /// requirement, when that requirement shares a type variable with this
    /// one other than the value both uses call it on.
    shared_method: ?SharedMethodUses = null,
};

/// Two uses of one method on one value whose type was not known where they
/// are, so the definition's type holds one requirement of that method for
/// both (design.md "Evidence params").
pub const SharedMethodUses = struct {
    method_name: Ident.Idx,
    first_region: base.Region,
    second_region: base.Region,
};

/// Where a type error occurred syntactically.
///
/// This tracks the syntactic context so error messages can say things like
/// "in the 2nd argument of `map`" or "in the condition of this if".
pub const Context = union(enum) {
    /// Top-level or unknown context
    none,

    // Function-related contexts
    /// Function call
    fn_call_arity: FnCallArityContext,
    /// Function call whose callee is not a function
    fn_call_non_function: FnCallNonFunctionContext,
    /// Argument to a function call
    fn_call_arg: FnCallArgContext,
    /// Two operands of one call that each fit the called function's declared
    /// type, but not both at once
    fn_call_args_conflict: FnCallArgsConflictContext,

    // Control flow contexts
    /// Condition of an if expression
    if_condition,
    /// Branch of an if expression
    if_branch: IfBranchContext,
    /// Pattern in a match branch
    match_pattern: MatchPatternContext,
    /// Shared binder across alternative patterns in one match branch
    match_alt_binder: MatchAltBinderContext,
    /// Body of a match branch
    match_branch: MatchBranchContext,

    // Data structure contexts
    /// Element in a list (0-indexed)
    list_entry: ListEntryContext,
    /// Expression embedded in a string interpolation. This stores the source
    /// region directly because an instantiated interpolation part has a fresh
    /// type variable whose region may belong to the expression that produced
    /// its value rather than this interpolation use site.
    interpolation_part: base.Region,

    // Type annotation contexts
    /// From a type annotation
    type_annotation,

    /// The definition produced a tag its implicitly opened annotation row
    /// does not list (design.md "Polarity"). Carries the reported region
    /// directly: the expression whose relation the bounded row refused, or the
    /// annotated union when a generated codec's demand added the tag.
    tag_not_in_annotation: TagNotInAnnotationContext,

    /// A record-destructure pattern binding (e.g. `{ x, y } = ...`). Tracked so
    /// the report can suggest `field: _` or `..` when the pattern is too narrow.
    record_destructure,

    // Operator contexts
    /// Left side of binary operator
    binop_lhs: BinopContext,
    /// Right side of binary operator
    binop_rhs: BinopContext,

    // Record contexts
    /// Dot access on a record
    record_access: RecordAccessContext,
    /// Dot access on a record
    record_update: RecordUpdateContext,

    // Special contexts
    /// The early return of a `?` operator, checked against the function body
    try_operator: TryReturnContext,
    /// The ? (try) operator with expression data (for invalid try operator errors)
    try_operator_expr: TryOperatorContext,
    /// The value a `?` operator unwraps to, checked against what its position expects
    try_operator_value: TryOperatorContext,
    /// An early return statement
    early_return,
    /// Statement expression (should be {})
    statement_value,
    /// The reassignment a var update call desugars to (design.md "Var
    /// Update Calls")
    var_update_call: VarUpdateCallContext,
    /// Nominal type constructor (tag, record, tuple, or value)
    nominal_constructor: NominalConstructorContext,
    /// Function arguments bound by same type variable have incompatible types
    fn_args_bound_var: FnArgsBoundVarContext,
    /// Platform requirement mismatch
    platform_requirement: PlatformRequirementContext,
    /// A platform-required function's return value. The lambda checker assigns
    /// this only to a recorded mismatch, after platform unification completes.
    platform_requirement_return: PlatformRequirementContext,
    /// Method type mismatch (where clause)
    method_type: MethodTypeContext,
    /// `expect` statements
    expect,
    /// recursive definition mismatch
    recursive_def: RecursiveDef,
    /// A use that instantiated an annotated definition's predeclared scheme
    /// relies on a type the definition's published scheme does not have
    /// (design.md "Predeclared Scheme Uses").
    predeclared_use: PredeclaredUseContext,

    /// Context for function call
    pub const FnCallArityContext = struct {
        /// Name of the function being called, if known
        fn_name: ?Ident.Idx,
        /// The number of args the fn expected
        expected_args: u32,
        /// The number of args the fn given
        actual_args: u32,
    };

    /// Context for a call whose callee is not a function
    pub const FnCallNonFunctionContext = struct {
        /// Name of the value being called, if known
        fn_name: ?Ident.Idx,
        /// The number of args the call gave
        actual_args: u32,
    };

    /// Context for function call arguments
    pub const FnCallArgContext = struct {
        /// Name of the function being called, if known
        fn_name: ?Ident.Idx,
        /// The whole call expr
        call_expr: CIR.Expr.Idx,
        /// The mutable variable the callee reads, when it reads one. Recorded
        /// while checking, because a call whose argument fails is replaced
        /// by a runtime error before the report is built.
        callee_var: ?CIR.Pattern.Idx = null,
        /// 0-based index of the argument
        arg_index: u32,
        /// Total number of arguments
        num_args: u32,
        /// Region of the argument
        arg_region: base.Region,
    };

    /// Context for two operands of one call that conflict with each other.
    /// The mismatch's expected type is the earlier operand's and its actual
    /// type is the later argument's.
    pub const FnCallArgsConflictContext = struct {
        /// Name of the function being called, if known
        fn_name: ?Ident.Idx,
        /// The earlier operand
        first: Operand,
        /// Region of the earlier operand
        first_region: base.Region,
        /// 0-based index of the later argument
        second_arg_index: u32,
        /// Region of the later argument
        second_region: base.Region,
        /// The called function's declared type
        fn_type: snapshot.SnapshotContentIdx,

        pub const Operand = union(enum) {
            /// The value a method is called on
            receiver,
            /// 0-based index of an argument
            arg: u32,
        };
    };

    /// What a rejected `if` or `match` branch was compared with.
    pub const BranchComparison = enum {
        /// The type the whole `if` or `match` is expected to have.
        expected_type,
        /// The type every earlier branch results in.
        previous_branches,
        /// The type of the only earlier branch that fits the expected type.
        /// The others already have reports of their own.
        previous_fitting_branch,
        /// The type of the earlier branches that fit the expected type. The
        /// others already have reports of their own.
        previous_fitting_branches,
    };

    /// Context for if branch type errors
    pub const IfBranchContext = struct {
        /// 0-based index of the branch
        branch_index: u32,
        /// Total number of branches
        num_branches: u32,
        /// Whether this is the else branch
        is_else: bool,
        /// The parent if expression (for source highlighting)
        parent_if_expr: CIR.Expr.Idx,
        /// The last if branch before the problem (for comparison display)
        last_if_branch: CIR.Expr.IfBranch.Idx,
        /// What the branch was compared with
        compared_with: BranchComparison,
    };

    /// Context for match pattern type errors
    pub const MatchPatternContext = struct {
        /// 0-based index of the branch
        branch_index: u32,
        /// 0-based index of the pattern within the branch
        pattern_index: u32,
        /// Total number of branches
        num_branches: u32,
        /// Total number of patterns in the branch
        num_patterns: u32,
        /// The match expression (for source highlighting)
        match_expr: CIR.Expr.Idx,
    };

    /// Context for a shared binder that appears in multiple alternative patterns
    /// within the same match branch but gets incompatible types.
    pub const MatchAltBinderContext = struct {
        /// 0-based index of the branch
        branch_index: u32,
        /// 0-based index of the first pattern that introduced the binder
        first_pattern_index: u32,
        /// 0-based index of the later pattern whose binder mismatched
        pattern_index: u32,
        /// Total number of branches
        num_branches: u32,
        /// Total number of patterns in the branch
        num_patterns: u32,
        /// The shared binder name
        binder_ident: Ident.Idx,
        /// The match expression (for source highlighting)
        match_expr: CIR.Expr.Idx,
    };

    /// Context for match branch body type errors
    pub const MatchBranchContext = struct {
        /// 0-based index of the branch
        branch_index: u32,
        /// Total number of branches
        num_branches: u32,
        /// The match expression (for source highlighting)
        match_expr: CIR.Expr.Idx,
        /// What the branch was compared with
        compared_with: BranchComparison,
    };

    /// Context for binary operator type errors
    pub const BinopContext = struct {
        operator: Binop,
        /// The binary operator expression (for source highlighting)
        binop_expr: CIR.Expr.Idx,

        /// `and` and `or` need `Bool` operands; an arithmetic operator's
        /// operand is reported when the other operand is a number literal and
        /// this one's type can't be a number.
        pub const Binop = enum {
            @"and",
            @"or",
            plus,
            minus,
            times,
            div,
            rem,
            div_trunc,
        };

        /// The operators that evaluate their right operand only when the left
        /// one does not decide the result.
        pub const ShortCircuit = enum { @"and", @"or" };
    };

    /// Context for record access type errors
    pub const RecordAccessContext = struct {
        /// Name of the record field
        field_name: Ident.Idx,
        /// Region of the record field
        /// We have to use the real region here, because the field does not
        /// have its own CIR node
        field_region: base.Region,
        /// Whether the access demanded a required field (`.name`) or an
        /// optional one (`.?name`)—reports use this to tell a kind
        /// mismatch from a missing field (design.md "Field Kinds").
        mode: enum { required, optional } = .required,
    };

    /// Context for record update type errors
    pub const RecordUpdateContext = struct {
        /// Name of the record field
        field_name: Ident.Idx,
        /// Region of the record field
        field_region: base.Region,
        /// Region of the record being update
        record_region: base.Region,
        /// Name of the record being update
        record_name: ?Ident.Idx,
    };

    /// Context for list element type errors
    pub const ListEntryContext = struct {
        /// 0-based index of the element
        elem_index: u32,
        /// Total number of elements in the list
        list_length: u32,
        /// The last element node (for highlighting)
        last_elem_idx: CIR.Node.Idx,
    };

    /// A var update call `$x->f(args)` whose method's result does not fit
    /// the reassignment it desugars to.
    pub const VarUpdateCallContext = struct {
        /// How the call is written, which decides its reassignment.
        form: Form,
        /// The `var` binding the call updates.
        var_ident: Ident.Idx,

        pub const Form = enum(u8) {
            /// Written as a statement: `$x = $x.f(args)`.
            statement,
            /// Used as a value: `(returned, $x) = $x.f(args)`.
            expression,
        };
    };

    /// Context for a `?` early return that does not match the function body
    pub const TryReturnContext = struct {
        /// Host declaration reached through the operand's unchanged forwarding
        /// path, interned in the reporting module. Diagnostic-only provenance.
        hosted_origin: ?Ident.Idx = null,
        /// A `?` that produces the function body's own value, when there is
        /// one. It unwraps the `Try` the body would otherwise return, so it is
        /// the likely cause of the mismatch being reported.
        body_tail_try: ?CIR.Expr.Idx,
    };

    /// Context for try operator type errors
    pub const TryOperatorContext = struct {
        /// The try expression (for source highlighting)
        expr: CIR.Expr.Idx,
    };

    /// Context for nominal type constructor errors
    pub const NominalConstructorContext = struct {
        backing_type: BackingType,

        pub const BackingType = enum { tag, record, tuple, value };
    };

    /// Context for function arguments bound by same type variable
    pub const FnArgsBoundVarContext = struct {
        /// Name of the function, if known
        fn_name: ?Ident.Idx,
        /// Type variable of the first argument
        first_arg_var: Var,
        /// Region of the second argument
        second_arg_region: base.Region,
        /// 0-based index of the first argument
        first_arg_index: u32,
        /// 0-based index of the second argument
        second_arg_index: u32,
        /// Total number of arguments
        num_args: u32,
    };

    /// Context for platform requirement mismatch
    pub const PlatformRequirementContext = struct {
        /// The identifier that the platform requires
        required_ident: Ident.Idx,
        /// Where the platform's requires clause declares this requirement.
        platform_region: base.Region,
    };

    /// Context for method type mismatch (where clause)
    pub const MethodTypeContext = struct {
        /// Region of the dispatcher type variable
        constraint_region: base.Region,
        /// Exact owning use for a copied relation. Direct constraints retain
        /// their historical type-var-derived region when this is null.
        source_region: ?base.Region = null,
        /// The name of the type being dispatched
        dispatcher_name: Ident.Idx,
        /// The method name
        method_name: Ident.Idx,
        /// The callable of the requirement the method's type is checked
        /// against, when that requirement is a dispatch obligation. Only a
        /// failure asks whether it is a copy (`copied`).
        requirement_fn_var: ?Var = null,
        /// The expression that owns the obligation, where a copy fails.
        owner_expr: ?CIR.Expr.Idx = null,
    };

    /// Context for method type mismatch (where clause)
    /// Context for a tag the definition produced beyond its annotation
    pub const TagNotInAnnotationContext = struct {
        /// The expression that produced the tag, the pattern that matched it,
        /// or the annotated tag union when a generated codec demanded it
        region: base.Region,
        /// The first tag the definition produced beyond the annotation
        tag_name: Ident.Idx,
        source: Source,

        pub const Source = enum {
            /// An expression in the definition's body produced the tag.
            expression,
            /// A pattern matched the tag on a value that an annotated
            /// definition also produces.
            pattern,
            /// A generated codec the definition introduced demands the tag.
            generated_codec,
        };
    };

    pub const RecursiveDef = struct {
        /// The def name
        def_name: ?Ident.Idx,
    };

    /// Context for a predeclared-scheme use rejected by the definition's
    /// published scheme
    pub const PredeclaredUseContext = struct {
        /// The use: the reference or the dispatching expression
        region: base.Region,
        /// The referenced definition's name, when the use names it
        def_name: ?Ident.Idx,
    };
};

/// What kind of value/type is involved in an error.
///
/// This helps generate more specific error messages by knowing what kind of
/// thing the user is working with.
pub const Category = union(enum) {
    // Literal values
    /// A number literal
    number,
    /// A string literal
    string,
    /// A list literal or List type
    list,
    /// A record literal or record type
    record,
    /// A tuple literal or tuple type
    tuple,
    /// A tag value (with tag name)
    tag: Ident.Idx,

    // Functions
    /// A lambda/closure
    lambda,
    /// A function call result
    fn_call,

    // Types
    /// A nominal type (with type name)
    nominal: Ident.Idx,
    /// A type alias (with alias name)
    alias: Ident.Idx,

    // Type variables
    /// An unbound/flex type variable
    flex_var,
    /// A bound/rigid type variable (with name)
    rigid_var: Ident.Idx,

    // Special
    /// Type was inferred, no specific category
    inferred,
};
