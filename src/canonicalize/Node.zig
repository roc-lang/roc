//! A single meaningful node in the Abstract Syntax Tree.
//! Should always be inserted and fetched from a Node Store.
//!
//! The Tag represents what type of Node it is, and
//! therefore how it's data and main_token fields should
//! be interpreted.

const std = @import("std");
const collections = @import("collections");

/// Typed payload - 16 bytes accessed via semantic field names per node type.
payload: Payload,
tag: Tag,

/// A list of nodes.
pub const List = collections.SafeMultiList(@This());

/// Create a new Node with the given tag and zeroed payload.
pub fn init(tag: Tag) @This() {
    return .{ .tag = tag, .payload = std.mem.zeroes(Payload) };
}

/// Get the payload for type-safe access to node data.
pub fn getPayload(self: *const @This()) Payload {
    return self.payload;
}

/// Set the payload from a typed union value.
pub fn setPayload(self: *@This(), p: Payload) void {
    self.payload = p;
}

/// Internal representation for where a node is stored
/// in the tree.
pub const Idx = List.Idx;

/// The raw index of the first node a store issues. Index zero holds the
/// reserved node (`Tag.reserved`), which every walk over a store's nodes
/// leaves out by starting here.
pub const first_idx: u32 = 1;

/// This is the tag associated with a raw Node in the list
pub const Tag = enum {
    /// The node every store holds at index zero. No statement, expression,
    /// pattern, annotation or diagnostic is ever stored there, so a zero
    /// index stored in a node-index field means "absent". It is the first
    /// tag so that an all-zero node is this node.
    reserved,

    // Statements
    statement_decl,
    statement_var,
    statement_var_uninitialized,
    statement_reassign,
    statement_crash,
    statement_dbg,
    statement_expr,
    statement_expect,
    statement_for,
    statement_while,
    statement_infinite_loop,
    statement_breakable_loop,
    statement_break,
    statement_continue,
    statement_return,
    statement_import,
    statement_alias_decl,
    statement_nominal_decl,
    statement_where_alias_decl,
    statement_type_anno,
    statement_type_var_alias,
    // Expressions
    expr_var,
    expr_tuple,
    expr_tuple_access,
    expr_list,
    expr_empty_list,
    expr_call,
    expr_record,
    expr_empty_record,
    record_field,
    record_unset_field,
    record_destruct,
    expr_field_access,
    field_access_segment,
    expr_method_call,
    expr_dispatch_call,
    expr_interpolation,
    expr_structural_eq,
    expr_structural_hash,
    expr_method_eq,
    expr_type_method_call,
    expr_type_dispatch_call,
    expr_type_dispatch_call_dispatcher,
    expr_static_dispatch,
    expr_external_lookup,
    expr_deferred_import_ref,
    expr_deferred_nominal_external,
    expr_associated_lookup_local,
    expr_associated_lookup,
    expr_associated_lookup_resolved,
    expr_required_lookup,
    expr_apply,
    expr_string,
    expr_string_segment,
    expr_bytes_literal,
    expr_num,
    expr_frac_f32,
    expr_frac_f64,
    expr_dec,
    expr_dec_small,
    expr_num_from_numeral,
    expr_typed_int,
    expr_typed_frac,
    expr_typed_num_from_numeral,
    expr_tag,
    expr_nominal,
    expr_nominal_external,
    expr_zero_argument_tag,
    expr_closure,
    expr_lambda,
    expr_record_update,
    expr_bin_op,
    expr_unary_minus,
    expr_suffix_single_question,
    expr_if_then_else,
    expr_match,
    expr_dbg,
    expr_crash,
    expr_expect_err,
    expr_block,
    expr_ellipsis,
    expr_anno_only,
    expr_derived_method,
    expr_hosted_lambda,
    expr_low_level,
    expr_run_low_level,
    expr_expect,
    expr_for,
    expr_record_builder,
    expr_return,
    expr_break,
    expr_continue,
    match_branch,
    match_branch_pattern,
    type_header,
    annotation,
    // Type Annotation
    ty_apply,
    ty_apply_external,
    ty_rigid_var,
    ty_rigid_var_lookup,
    ty_lookup,
    ty_underscore,
    ty_tag_union,
    ty_tag,
    ty_tuple,
    ty_record,
    ty_record_field,
    ty_record_field_defaulted,
    ty_fn,
    ty_parens,
    ty_lookup_external,
    ty_malformed,
    // Where clause
    where_method,
    where_alias,
    where_malformed,
    // Patterns
    pattern_identifier,
    pattern_var_identifier,
    pattern_as,
    pattern_applied_tag,
    pattern_nominal,
    pattern_nominal_external,
    pattern_deferred_import_ref,
    pattern_record_destructure,
    pattern_list,
    pattern_tuple,
    pattern_num_literal,
    pattern_dec_literal,
    pattern_num_from_numeral_literal,
    pattern_f32_literal,
    pattern_f64_literal,
    pattern_small_dec_literal,
    pattern_str_literal,
    pattern_str_interpolation,
    pattern_underscore,

    // Lambda Capture
    lambda_capture,

    // Definitions
    def,
    // Exposed Items
    exposed_item,

    // todo -- put me somewhere and rename maybe
    if_branch,

    // used to represent an extra node, solely for type-checking purposes
    type_var_slot,

    // Runtime Error Node
    //
    // Malformed nodes represent runtime errors in the IR following the "Inform Don't Block" principle.
    // They allow compilation to continue while preserving error information. When encountered during
    // execution, they will crash with the associated diagnostic.
    malformed,

    // Diagnostic Nodes
    //
    // Diagnostic nodes store error information separately from the main IR. They contain details
    // about compilation errors and are referenced by malformed nodes. These nodes are never
    // directly converted to IR - they exist only for error reporting and are accessed via
    // diagnostic indices stored in malformed nodes.
    diag_not_implemented,
    diag_invalid_num_literal,
    diag_empty_single_quote,
    diag_empty_tuple,
    diag_ident_already_in_scope,
    diag_ident_not_in_scope,
    diag_read_uninitialized_var,
    diag_self_referential_definition,
    diag_recursive_value,
    diag_circular_value_definition,
    diag_local_reference_before_definition,
    diag_mutually_recursive_local_definitions,
    diag_erroneous_value_use,
    diag_erroneous_value_expr,
    diag_qualified_ident_does_not_exist,
    diag_invalid_top_level_statement,
    diag_invalid_associated_statement,
    diag_expr_not_canonicalized,
    diag_expr_syntax_error,
    diag_unreachable_string_pattern_capture,
    diag_pattern_arg_invalid,
    diag_pattern_not_canonicalized,
    diag_malformed_type_annotation,
    diag_malformed_where_clause,
    diag_where_clause_not_allowed_in_type_decl,
    diag_where_alias_constraint_not_on_receiver,
    diag_open_ext_not_allowed_in_type_decl,
    diag_unnamed_field_not_allowed_in_structural_record,
    diag_optional_field_cannot_have_default,
    diag_record_default_reference_cycle,
    diag_type_module_missing_matching_type,
    diag_type_module_has_alias_not_nominal,
    diag_default_app_missing_main,
    diag_module_name_reserved,
    diag_default_app_wrong_arity,
    diag_cannot_import_default_app,
    diag_type_name_case_mismatch,
    diag_module_header_deprecated,
    diag_roc_version_mismatch,
    diag_redundant_expose_main_type,
    diag_invalid_main_type_rename_in_exposing,
    diag_var_across_function_boundary,
    diag_var_captured_by_function,
    diag_var_captured_by_method,
    diag_var_update_call_target_immutable,
    diag_var_update_call_target_field,
    diag_var_update_call_target_not_binding,
    diag_shadowing_warning,
    diag_binding_name_does_not_match_mutability,
    diag_var_in_binder_pattern,
    diag_punned_field_needs_var,
    diag_type_redeclared,
    diag_undeclared_type,
    diag_undeclared_type_var,
    diag_type_alias_but_needed_nominal,
    diag_type_alias_redeclared,
    diag_file_import_not_found,
    diag_file_import_io_error,
    diag_file_import_absolute_path,
    diag_file_import_not_utf8,
    diag_module_not_found,
    diag_value_not_exposed,
    diag_type_not_exposed,
    diag_private_type_in_exposed_type,
    diag_private_type_in_exposed_field,
    diag_type_from_missing_module,
    diag_module_not_imported,
    diag_public_type_not_defined,
    diag_nested_type_not_found,
    diag_internal_builtin_type,
    diag_nested_value_not_found,
    diag_record_builder_map2_not_found,
    diag_derived_traversal_ambiguous,
    diag_derived_traversal_unsupported,
    diag_too_many_exports,
    diag_nominal_type_redeclared,
    diag_type_shadowed_warning,
    diag_builtin_type_shadowed_warning,
    diag_builtin_import_conflict,
    diag_type_parameter_conflict,
    diag_unused_variable,
    diag_used_underscore_variable,
    diag_duplicate_record_field,
    diag_duplicate_pattern_binder,
    diag_duplicate_tag,
    diag_crash_expects_string,
    diag_f64_pattern_literal,
    diag_type_var_starting_with_dollar,
    diag_underscore_in_type_declaration,
    diagnostic_exposed_but_not_implemented,
    diag_provided_value_is_required,
    diag_redundant_exposed,
    diag_if_expr_without_else,
    diag_break_outside_loop,
    diag_continue_outside_loop,
    diag_effectful_expect_not_top_level,
    diag_infinite_loop_never_exits,
    diag_trailing_try_suffix,
    diag_return_outside_fn,
    diag_redundant_return,
    diag_unreachable_code,
    diag_control_flow_in_expect,
    diag_var_reassigned_in_expect,
    diag_mutually_recursive_type_aliases,
    diag_deprecated_number_suffix,
    diag_range_op_chained,
    diag_unnamed_field_cannot_have_default,
    diag_default_not_allowed_in_structural_record,
    diag_default_not_allowed_on_local_type_decl,
};

/// Typed payload union for accessing node data in a type-safe manner.
/// This is an extern union of exactly 16 bytes (4 × u32).
/// Each variant corresponds to a Node.Tag and provides semantic field names.
///
/// IMPORTANT: This must be an extern union to ensure consistent size across debug/release builds.
/// Every variant must be exactly 16 bytes (4 × u32) and must declare every one of
/// those bytes, filling out with an explicitly zero-defaulted `_padding`/`_reserved`
/// field where its meaningful data stops short. `Node.tag` names the active variant,
/// but it lives outside this union, so nothing in a payload value identifies which of
/// its bytes are live: a variant that stopped short would leave the remainder of the
/// union holding whatever the memory held before, and `setPayload` copies all 16 bytes.
/// The checked cache writes those bytes verbatim, so short variants made the compiler's
/// own baked output differ between runs. The comptime block at the end of this union
/// proves the property mechanically rather than by convention.
pub const Payload = extern union {
    /// Explicit opt-in for checked-cache raw-byte serialization. `Node.tag`
    /// stores the active variant outside this union; the native+wasm
    /// serialization-size check asserts the fixed physical size.
    pub const serialized_portable_extern_union = true;

    // === Statement payloads ===
    statement_decl: StatementDecl,
    statement_var: StatementVar,
    statement_var_uninitialized: StatementVarUninitialized,
    statement_reassign: StatementReassign,
    statement_crash: StatementCrash,
    statement_single_expr: StatementSingleExpr,
    statement_expect: StatementExpect,
    statement_for: StatementFor,
    statement_while: StatementWhile,
    statement_return: StatementReturn,
    statement_import: StatementImport,
    statement_alias_decl: StatementAliasDecl,
    statement_nominal_decl: StatementNominalDecl,
    statement_where_alias_decl: StatementWhereAliasDecl,
    statement_type_anno: StatementTypeAnno,
    statement_type_var_alias: StatementTypeVarAlias,

    // === Expression payloads ===
    expr_var: ExprVar,
    expr_external_lookup: ExprExternalLookup,
    expr_deferred_import_ref: ExprDeferredImportRef,
    expr_deferred_nominal_external: ExprDeferredNominalExternal,
    expr_associated_lookup_local: ExprAssociatedLookupLocal,
    expr_associated_lookup: ExprAssociatedLookup,
    expr_associated_lookup_resolved: ExprAssociatedLookupResolved,
    expr_required_lookup: ExprRequiredLookup,
    expr_tuple: ExprTuple,
    expr_tuple_access: ExprTupleAccess,
    expr_list: ExprList,
    expr_call: ExprCall,
    expr_record: ExprRecord,
    expr_tag: ExprTag,
    expr_closure: ExprClosure,
    expr_lambda: ExprLambda,
    expr_bin_op: ExprBinOp,
    expr_unary: ExprUnary,
    expr_block: ExprBlock,
    expr_if_then_else: ExprIfThenElse,
    expr_match: ExprMatch,
    expr_frac_f32: ExprFracF32,
    expr_frac_f64: ExprFracF64,
    expr_num: ExprNum,
    expr_dec: ExprDec,
    expr_dec_small: ExprDecSmall,
    expr_num_from_numeral: ExprNumFromNumeral,
    expr_string: ExprString,
    expr_field_access: ExprFieldAccess,
    field_access_segment: FieldAccessSegment,
    expr_method_call: ExprMethodCall,
    expr_dispatch_call: ExprDispatchCall,
    expr_interpolation: ExprInterpolation,
    expr_structural_eq: ExprStructuralEq,
    expr_structural_hash: ExprStructuralHash,
    expr_method_eq: ExprMethodEq,
    expr_type_method_call: ExprTypeMethodCall,
    expr_type_dispatch_call: ExprTypeDispatchCall,
    expr_hosted_lambda: ExprHostedLambda,
    expr_run_low_level: ExprRunLowLevel,
    expr_zero_argument_tag: ExprZeroArgumentTag,
    expr_for: ExprFor,
    expr_expect: ExprExpect,
    expr_typed_int: ExprTypedInt,
    expr_typed_frac: ExprTypedFrac,
    expr_typed_num_from_numeral: ExprTypedNumFromNumeral,
    expr_string_segment: ExprStringSegment,
    expr_nominal: ExprNominal,
    expr_nominal_external: ExprNominalExternal,
    expr_crash: ExprCrash,
    expr_dbg: ExprDbg,
    expr_expect_err: ExprExpectErr,
    expr_anno_only: ExprAnnoOnly,
    expr_derived_method: ExprDerivedMethod,
    expr_return: ExprReturn,
    // === Pattern payloads ===
    pattern_identifier: PatternIdentifier,
    pattern_var_identifier: PatternIdentifier,
    pattern_as: PatternAs,
    pattern_applied_tag: PatternAppliedTag,
    pattern_record_destructure: PatternRecordDestructure,
    pattern_list: PatternList,
    pattern_tuple: PatternTuple,
    pattern_num_literal: PatternNumLiteral,
    pattern_nominal: PatternNominal,
    pattern_nominal_external: PatternNominalExternal,
    pattern_deferred_import_ref: PatternDeferredImportRef,
    pattern_small_dec_literal: PatternSmallDecLiteral,
    pattern_dec_literal: PatternDecLiteral,
    pattern_num_from_numeral_literal: PatternNumFromNumeralLiteral,
    pattern_str_literal: PatternStrLiteral,
    pattern_str_interpolation: PatternStrInterpolation,
    pattern_frac_f32: PatternFracF32,
    pattern_frac_f64: PatternFracF64,

    // === Type annotation payloads ===
    ty_apply: TyApply,
    ty_tag_union: TyTagUnion,
    ty_tag: TyTag,
    ty_tuple: TyTuple,
    ty_record: TyRecord,
    ty_fn: TyFn,
    ty_lookup: TyLookup,
    ty_rigid_var: TyRigidVar,
    ty_rigid_var_lookup: TyRigidVarLookup,
    ty_parens: TyParens,
    ty_malformed: TyMalformed,

    // === Other payloads ===
    record_field: RecordField,
    record_unset_field: RecordUnsetField,
    record_destruct: RecordDestruct,
    match_branch: MatchBranch,
    match_branch_pattern: MatchBranchPattern,
    where_clause: WhereClause,
    where_alias: WhereAlias,
    where_malformed: WhereMalformed,
    def: Def,
    lambda_capture: LambdaCapture,
    annotation: Annotation,
    malformed: Malformed,
    // === Diagnostic payloads (typed variants) ===
    diag_empty: DiagEmpty,
    diag_single_ident: DiagSingleIdent,
    diag_single_value: DiagSingleValue,
    diag_two_idents: DiagTwoIdents,
    diag_three_idents: DiagThreeIdents,
    diag_internal_builtin_type: DiagInternalBuiltinType,
    diag_ident_with_region: DiagIdentWithRegion,
    diag_two_idents_extra: DiagTwoIdentsExtra,
    diag_single_ident_extra: DiagSingleIdentExtra,
    diag_two_enums: DiagTwoEnums,
    type_header: TypeHeader,
    ty_record_field: TyRecordField,
    ty_record_field_defaulted: TyRecordFieldDefaulted,
    exposed_item: ExposedItem,
    if_branch: IfBranch,

    // Payload struct definitions - all must be exactly 16 bytes, with every byte declared

    /// statement_decl, statement_decl_gen: pattern + expr + annotation info
    pub const StatementDecl = extern struct {
        pattern: u32,
        expr: u32,
        anno_span2_idx: u32, // Index into span2_data: (has_anno, anno_idx_or_zero)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// statement_var: pattern_idx + expr + annotation info
    pub const StatementVar = extern struct {
        pattern_idx: u32,
        expr: u32,
        anno_span2_idx: u32, // Index into span2_data: (has_anno, anno_idx_or_zero)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// statement_var_uninitialized: pattern_idx + annotation info
    pub const StatementVarUninitialized = extern struct {
        pattern_idx: u32,
        anno_span2_idx: u32, // Index into span2_data: (has_anno, anno_idx_or_zero)
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_reassign: pattern_idx + expr
    pub const StatementReassign = extern struct {
        pattern_idx: u32,
        expr: u32,
        form: u32,
        _padding: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// statement_crash: msg expr
    pub const StatementCrash = extern struct {
        msg: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_dbg, statement_expr, statement_expect: single expr/body
    pub const StatementSingleExpr = extern struct {
        expr: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_expect: body + kind
    pub const StatementExpect = extern struct {
        body: u32,
        kind: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_for: patt + expr + body
    pub const StatementFor = extern struct {
        patt: u32,
        expr: u32,
        body: u32,
        kind: u32,
    };

    /// statement_while: cond + body
    pub const StatementWhile = extern struct {
        cond: u32,
        body: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_return: expr + optional lambda
    pub const StatementReturn = extern struct {
        expr: u32,
        lambda: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_import: module_name_tok + import_data_idx
    pub const StatementImport = extern struct {
        module_name_tok: u32,
        import_data_idx: u32, // Index into import_data list
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_alias_decl: header + anno
    pub const StatementAliasDecl = extern struct {
        header: u32,
        anno: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// statement_nominal_decl: header + anno + is_opaque and is_non_exhaustive flags
    pub const StatementNominalDecl = extern struct {
        header: u32,
        anno: u32,
        is_opaque: u32, // 0 or 1
        is_non_exhaustive: u32, // 0 or 1
    };

    /// statement_where_alias_decl: header + receiver + where clause
    pub const StatementWhereAliasDecl = extern struct {
        header: u32,
        receiver: u32,
        where_span_idx: u32, // index into span_with_node_data
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// statement_type_anno: annotation + name + optional where clause
    pub const StatementTypeAnno = extern struct {
        anno: u32,
        name: u32,
        /// The where clause's index into span_with_node_data, if any.
        where_span2_idx: collections.OptionalU32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// statement_type_var_alias: alias_name + type_var_name + type_var_anno
    pub const StatementTypeVarAlias = extern struct {
        alias_name: u32,
        type_var_name: u32,
        type_var_anno: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    // --- Expressions ---

    /// expr_var: local variable lookup by pattern index
    pub const ExprVar = extern struct {
        pattern_idx: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_external_lookup: lookup from another module
    pub const ExprExternalLookup = extern struct {
        module_idx: u32,
        target_node_idx: u32,
        ident_idx: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };
    /// expr_deferred_import_ref: the deferred worklist entry that resolves
    /// this node.
    pub const ExprDeferredImportRef = extern struct {
        ref: u32,
        _unused: [2]u32 = .{ 0, 0 },
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };
    /// expr_deferred_nominal_external: the deferred worklist entry that
    /// resolves this node, and the backing value the imported nominal type is
    /// applied to.
    pub const ExprDeferredNominalExternal = extern struct {
        ref: u32,
        backing_span2_idx: u32, // Index into span2_data: (backing_expr, backing_type)
        _unused: u32 = 0,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// expr_associated_lookup_local: local type alias plus associated item.
    pub const ExprAssociatedLookupLocal = extern struct {
        type_node_idx: u32,
        type_ident: u32,
        item_ident: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// expr_associated_lookup: imported type declaration plus associated item.
    pub const ExprAssociatedLookup = extern struct {
        module_idx: u32,
        type_node_idx: u32,
        type_ident: u32,
        item_ident: u32,
    };

    /// expr_associated_lookup_resolved: checker-selected implementation.
    pub const ExprAssociatedLookupResolved = extern struct {
        module_identity: u32,
        target_node_idx: u32,
        target_def_idx: u32,
        source_ident: u32,
    };

    /// expr_required_lookup: lookup from platform requires clause
    pub const ExprRequiredLookup = extern struct {
        requires_idx: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_dec_small: small decimal value
    pub const ExprDecSmall = extern struct {
        numerator: u32,
        denom_power: u32,
        has_suffix: bool,
        _padding: [3]u8 = .{ 0, 0, 0 },
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    pub const ExprTuple = extern struct {
        elems_start: u32,
        elems_len: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprTupleAccess = extern struct {
        tuple: u32, // Index of the tuple expression being accessed
        elem_index: u32, // The 0-based index of the element to access
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprList = extern struct {
        elems_start: u32,
        elems_len: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprCall = extern struct {
        func: u32,
        args_span2_idx: u32,
        called_via: u32,
        constraint_fn_var: collections.OptionalU32,
    };

    pub const ExprRecord = extern struct {
        fields_ext_idx: u32, // Index into span_with_node_data: (fields.start, fields.len, ext_value)
        unsets_span2_idx: u32, // Index into span2_data: (unsets.start, unsets.len)
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprTag = extern struct {
        name: u32,
        args_start: u32,
        args_len: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprClosure = extern struct {
        closure_data_idx: u32, // Index into closure_data
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprLambda = extern struct {
        args_start: u32,
        args_len: u32,
        body: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprBinOp = extern struct {
        op: u32,
        lhs: u32,
        rhs: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprUnary = extern struct {
        expr: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprBlock = extern struct {
        stmts_start: u32,
        stmts_len: u32,
        final_expr: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprIfThenElse = extern struct {
        branches_else_idx: u32, // Index into if_data
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprMatch = extern struct {
        match_data_idx: u32, // Index into match_data: (cond, branches_start, branches_len, exhaustive, is_try_suffix, skip_exhaustiveness)
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprFracF32 = extern struct {
        value: u32,
        has_suffix: bool,
        _padding: [3]u8 = .{ 0, 0, 0 },
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprFracF64 = extern struct {
        value_lo: u32,
        value_hi: u32,
        has_suffix: bool,
        _padding: [3]u8 = .{ 0, 0, 0 },
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    /// expr_num: numeric literal with kind and value in int128_values
    pub const ExprNum = extern struct {
        kind: u32,
        val_kind: u32,
        int128_idx: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    /// expr_dec: decimal literal with value in int128_values
    pub const ExprDec = extern struct {
        int128_idx: u32,
        has_suffix: bool,
        _padding: [3]u8 = .{ 0, 0, 0 },
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprNumFromNumeral = extern struct {
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprString = extern struct {
        segments_start: u32,
        segments_len: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprFieldAccess = extern struct {
        receiver: u32,
        segments_start: u32,
        segments_len: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const FieldAccessSegment = extern struct {
        name: u32,
        mode: u8,
        _padding: [11]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprMethodCall = extern struct {
        receiver: u32,
        method_name: u32,
        method_call_data_idx: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExprDispatchCall = extern struct {
        receiver: u32,
        method_name: u32,
        method_call_data_idx: u32,
        constraint_fn_var: u32,
    };

    pub const ExprInterpolation = extern struct {
        first: u32,
        interpolation_data_idx: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprStructuralEq = extern struct {
        lhs: u32,
        rhs: u32,
        negated: u8,
        _padding: [7]u8 = .{ 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprStructuralHash = extern struct {
        value: u32,
        hasher: u32,
        _reserved: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprMethodEq = extern struct {
        lhs: u32,
        rhs: u32,
        negated: u8,
        _padding: [3]u8 = .{ 0, 0, 0 },
        constraint_fn_var: u32,
    };

    pub const ExprTypeMethodCall = extern struct {
        type_dispatch_stmt: u32,
        method_name: u32,
        method_call_data_idx: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// `expr_type_dispatch_call` stores a statement owner and
    /// `expr_type_dispatch_call_dispatcher` stores a dispatcher type var.
    pub const ExprTypeDispatchCall = extern struct {
        owner: u32,
        method_name: u32,
        method_call_data_idx: u32,
        constraint_fn_var: u32,
    };

    pub const ExprHostedLambda = extern struct {
        symbol_name: u32,
        args_span2_idx: u32, // Index into span2_data: (args.start, args.len)
        _reserved: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprRunLowLevel = extern struct {
        op: u32,
        args_span2_idx: u32, // Index into span2_data: (args.start, args.len)
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprZeroArgumentTag = extern struct {
        zero_arg_tag_idx: u32, // Index into zero_arg_tag_data
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const ExprFor = extern struct {
        patt: u32,
        expr: u32,
        body: u32,
        kind: u32,
    };

    pub const ExprExpect = extern struct {
        body: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_typed_int: typed integer with type name and value in int128_values
    pub const ExprTypedInt = extern struct {
        type_name: u32,
        val_kind: u32,
        int128_idx: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    /// expr_typed_frac: typed fraction with type name and value in int128_values
    pub const ExprTypedFrac = extern struct {
        type_name: u32,
        val_kind: u32,
        int128_idx: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    pub const ExprTypedNumFromNumeral = extern struct {
        type_name: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_string_segment: string segment reference
    pub const ExprStringSegment = extern struct {
        segment_idx: u32,
        file_dependency: collections.OptionalU32 = .none,
        _padding: [8]u8 = @splat(0),
    };

    /// expr_nominal: nominal type expression
    pub const ExprNominal = extern struct {
        nominal_type_decl: u32,
        backing_expr: u32,
        backing_type: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// expr_nominal_external: external nominal type
    pub const ExprNominalExternal = extern struct {
        /// An `Import.Idx` or a `ModuleIdentity.Idx`, as `module_kind` says.
        module_idx: u32,
        target_node_idx: u32,
        backing_span2_idx: u32, // Index into span2_data: (backing_expr, backing_type)
        module_kind: NominalExternalModuleKind,
    };

    /// expr_crash: crash expression with message
    pub const ExprCrash = extern struct {
        msg: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_dbg: debug expression
    pub const ExprDbg = extern struct {
        expr: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_expect_err: Err arm of `?` inside a top-level expect
    pub const ExprExpectErr = extern struct {
        expr: u32,
        snippet: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_anno_only: annotation-only expression
    pub const ExprAnnoOnly = extern struct {
        ident: u32,
        kind: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// expr_derived_method: compiler-derived associated method marker
    pub const ExprDerivedMethod = extern struct {
        ident: u32,
        kind: u32,
        owner: u32,
        _padding: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// expr_return: return expression
    pub const ExprReturn = extern struct {
        expr: u32,
        lambda: u32,
        context: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    // --- Patterns ---

    pub const PatternIdentifier = extern struct {
        ident: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternAs = extern struct {
        ident: u32,
        pattern: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternAppliedTag = extern struct {
        args_start: u32,
        args_len: u32,
        name: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const PatternRecordDestructure = extern struct {
        destructs_start: u32,
        destructs_len: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternList = extern struct {
        pattern_list_data_idx: u32, // Index into pattern_list_data list
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternTuple = extern struct {
        patterns_start: u32,
        patterns_len: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// pattern_num_literal: numeric pattern with value in int128_values
    pub const PatternNumLiteral = extern struct {
        kind: u32,
        value_kind: u32,
        int128_idx: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    pub const PatternNominal = extern struct {
        nominal_type_decl: u32,
        backing_pattern: u32,
        backing_type: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const PatternNominalExternal = extern struct {
        /// An `Import.Idx` or a `ModuleIdentity.Idx`, as `module_kind` says.
        module_idx: u32,
        target_node_idx: u32,
        backing_span2_idx: u32, // Index into span2_data: (backing_pattern, backing_type)
        module_kind: NominalExternalModuleKind,
    };

    /// Which index space an external nominal node's `module_idx` is in.
    pub const NominalExternalModuleKind = enum(u32) { import, identity };
    /// pattern_deferred_import_ref: the deferred worklist entry that resolves
    /// this node, and the backing pattern the imported nominal type is
    /// matched against.
    pub const PatternDeferredImportRef = extern struct {
        ref: u32,
        backing_span2_idx: u32, // Index into span2_data: (backing_pattern, backing_type)
        _unused: u32 = 0,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const PatternSmallDecLiteral = extern struct {
        numerator: u32,
        denominator_power: u32,
        has_suffix: bool,
        _padding: [3]u8 = .{ 0, 0, 0 },
        literal_dispatch_plan: collections.OptionalU32 = .none,
    };

    /// pattern_dec_literal: decimal pattern with value in int128_values
    pub const PatternDecLiteral = extern struct {
        int128_idx: u32,
        has_suffix: bool,
        _padding: [3]u8 = .{ 0, 0, 0 },
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const PatternStrLiteral = extern struct {
        literal: u32,
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternNumFromNumeralLiteral = extern struct {
        literal_dispatch_plan: collections.OptionalU32 = .none,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternStrInterpolation = extern struct {
        data_idx: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternFracF32 = extern struct {
        value: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const PatternFracF64 = extern struct {
        value_lo: u32,
        value_hi: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    // --- Type annotations ---

    pub const TyApply = extern struct {
        name: u32,
        args_start: u32,
        type_apply_data_idx: u32, // Index into type_apply_data list
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyTagUnion = extern struct {
        tags_start: u32,
        tags_len: u32,
        ext_plus_one: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyTag = extern struct {
        name: u32,
        args_start: u32,
        args_len: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyTuple = extern struct {
        elems_start: u32,
        elems_len: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const TyRecord = extern struct {
        fields_start: u32,
        fields_len: u32,
        ext_plus_one: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyFn = extern struct {
        args_start: u32,
        args_len: u32,
        fn_info_span2_idx: u32, // Index into span2_data: (effectful, ret_idx)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyLookup = extern struct {
        name: u32,
        base: u32, // LocalOrExternal.Tag
        base_span2_idx: u32, // Index into span2_data: (value1, value2) - value2=0 for non-external
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyRigidVar = extern struct {
        name: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// ty_rigid_var_lookup: lookup reference to a rigid type variable
    pub const TyRigidVarLookup = extern struct {
        ref: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const TyParens = extern struct {
        anno: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const TyMalformed = extern struct {
        diagnostic: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    // --- Other ---

    pub const RecordField = extern struct {
        name: u32,
        expr: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const RecordUnsetField = extern struct {
        name: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const RecordDestruct = extern struct {
        label: u32,
        ident: u32,
        kind_span2_idx: u32, // Index into span2_data: (kind_tag, pattern_idx)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const MatchBranch = extern struct {
        match_branch_idx: u32, // Index into match_branch_data
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const MatchBranchPattern = extern struct {
        pattern: u32,
        degenerate: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const WhereClause = extern struct {
        var_idx: u32,
        name: u32,
        anno: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const WhereMalformed = extern struct {
        diagnostic: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// A `.malformed` node, which may be a statement, expression, pattern, or
    /// type annotation. When it replaced a source node in place,
    /// `source_node` is that node's position in the store's
    /// `replaced_source_nodes`; it is absent when the node was malformed in
    /// source or settles a deferred import reference. A node malformed in
    /// source may still evaluate operands: an access with nothing after its
    /// dot evaluates its receiver.
    pub const Malformed = extern struct {
        diagnostic: u32,
        source_node: collections.OptionalU32 = .none,
        /// The expressions a retired expression or statement evaluates, in
        /// order, before it crashes (`CIR.Expr.e_runtime_error.evaluated`).
        evaluated_start: u32 = 0,
        evaluated_len: u32 = 0,
    };

    /// where_alias: a where alias applied to a type variable in a where clause
    pub const WhereAlias = extern struct {
        var_idx: u32,
        alias_idx: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const Def = extern struct {
        def_data_idx: u32, // Index into def_data
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const LambdaCapture = extern struct {
        name: u32,
        scope_depth: u32,
        pattern_idx: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const Annotation = extern struct {
        anno: u32,
        /// Index into span2_data: (where_start, where_len); meaningful only when
        /// `flags.has_where`.
        where_span2_idx: u32,
        /// Index into span2_data: (name_offset, name_byte_len) locating the
        /// annotated name token in source; meaningful only when
        /// `flags.has_name_region`.
        name_region_span2_idx: u32,
        /// The annotation's boolean properties.
        flags: Flags,
        /// Fills out the 16-byte union slot after the one-byte `flags`.
        _reserved: [3]u8 = .{ 0, 0, 0 },

        /// The annotation's boolean properties, packed into one byte.
        ///
        /// A fifth standalone `bool` would grow this payload past the 16-byte
        /// budget the `Payload` union enforces, so the flags share a backing
        /// integer instead of each taking their own byte.
        pub const Flags = packed struct(u8) {
            /// Whether the annotation has a `where` clause.
            has_where: bool = false,
            /// Whether the annotation mentions any type variable—a fresh
            /// `.rigid_var` or a `.rigid_var_lookup` reference to an enclosing one.
            mentions_type_var: bool = false,
            /// Whether the annotation *introduces* a type variable (`.rigid_var`), as
            /// opposed to only referencing one from an enclosing scope.
            introduces_type_var: bool = false,
            /// Whether the annotation (its type tree or any where-clause method
            /// signature) contains an `_` inference hole.
            contains_underscore: bool = false,
            /// Whether `name_region_span2_idx` locates a real name token. False
            /// for annotations the compiler synthesizes, which have no name in
            /// source.
            has_name_region: bool = false,
            /// Set by type checking when the annotation's generated type
            /// contains an error (see `CIR.Annotation.erroneous`).
            erroneous: bool = false,
            /// Unused bits, kept zero so the byte compares equal across builds.
            unused: u2 = 0,
        };
    };

    // === Diagnostic payload structs ===

    /// Diagnostics that only need region (stored separately), no payload data.
    /// Used by: diag_invalid_num_literal, diag_empty_tuple, diag_break_outside_loop, etc.
    pub const DiagEmpty = extern struct {
        _padding: [16]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// Diagnostics with a single identifier.
    /// Used by: diag_ident_not_in_scope, diag_undeclared_type, etc.
    pub const DiagSingleIdent = extern struct {
        ident: u32, // @bitCast(Ident.Idx)
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// Diagnostics with a single u32 value (feature ID, count, bool, enum, etc.)
    /// Used by: diag_not_implemented, diag_too_many_exports, diag_default_app_wrong_arity, etc.
    pub const DiagSingleValue = extern struct {
        value: u32,
        _padding: [12]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// Diagnostics with two identifiers.
    /// Used by: diag_value_not_exposed, diag_type_name_case_mismatch, diag_nested_type_not_found, etc.
    pub const DiagTwoIdents = extern struct {
        ident1: u32, // @bitCast(Ident.Idx)
        ident2: u32, // @bitCast(Ident.Idx)
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// Diagnostics with three identifiers.
    /// Used by: diag_private_type_in_exposed_field
    pub const DiagThreeIdents = extern struct {
        ident1: u32, // @bitCast(Ident.Idx)
        ident2: u32, // @bitCast(Ident.Idx)
        ident3: u32, // @bitCast(Ident.Idx)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// Internal builtin type diagnostic with its exact codec family.
    pub const DiagInternalBuiltinType = extern struct {
        parent_name: u32, // @bitCast(Ident.Idx)
        nested_name: u32, // @bitCast(Ident.Idx)
        kind: u32, // @backingInt(Diagnostic.InternalBuiltinTypeKind)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// Diagnostics with an identifier and inline region offsets.
    /// Used by: diag_shadowing_warning, diag_type_redeclared, diag_type_shadowed_warning, diag_duplicate_record_field, diag_duplicate_tag, etc.
    pub const DiagIdentWithRegion = extern struct {
        ident: u32, // @bitCast(Ident.Idx)
        region_start: u32, // offset
        region_end: u32, // offset
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// Diagnostics with two values plus region stored in span2_data.
    /// Used by: diag_type_parameter_conflict, diag_mutually_recursive_type_aliases
    pub const DiagTwoIdentsExtra = extern struct {
        ident1: u32, // @bitCast(Ident.Idx) or value
        ident2: u32, // @bitCast(Ident.Idx) or bool flag
        region_span2_idx: u32, // index into span2_data: (region_start, region_end)
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    /// Diagnostics with a single identifier plus region stored in span2_data.
    /// Used by: diag_redundant_exposed
    pub const DiagSingleIdentExtra = extern struct {
        ident: u32, // @bitCast(Ident.Idx)
        region_span2_idx: u32, // index into span2_data: (region_start, region_end)
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    /// Diagnostics with two enum values.
    /// Used by: diag_deprecated_number_suffix
    pub const DiagTwoEnums = extern struct {
        enum1: u32, // @backingInt
        enum2: u32, // @backingInt
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    pub const TypeHeader = extern struct {
        name: u32,
        relative_name: u32,
        packed_args: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const TyRecordField = extern struct {
        name: u32,
        ty: u32,
        is_optional: bool = false,
        is_unnamed: bool = false,
        _padding: [6]u8 = .{ 0, 0, 0, 0, 0, 0 },
    };

    /// A DEFAULTED record-annotation field (`a : U8 ?? 10`): never optional,
    /// never unnamed (both rejected at canonicalization), so the third word
    /// carries the canonicalized default expression instead of flags.
    pub const TyRecordFieldDefaulted = extern struct {
        name: u32,
        ty: u32,
        default_value: u32,
        _reserved: [4]u8 = .{ 0, 0, 0, 0 },
    };

    pub const ExposedItem = extern struct {
        name: u32,
        alias: u32,
        flags: u32,
        target: u32 = 0,
    };

    pub const IfBranch = extern struct {
        cond: u32,
        body: u32,
        _padding: [8]u8 = .{ 0, 0, 0, 0, 0, 0, 0, 0 },
    };

    // Compile-time size and byte-coverage verification.
    comptime {
        std.debug.assert(@sizeOf(Payload) == 16);
        // Every variant is exactly 16 bytes and declares every one of them, so the
        // union has no byte that a value leaves undefined. This is the same proof the
        // serialization boundary runs; asserting it here points at this file when a
        // new variant forgets its reserved tail.
        collections.serde_validation.assertFullyDefined(Payload, "Node.Payload");
        // anno + where_span2_idx + name_region_span2_idx (3 x u32) + a packed
        // flags byte + its explicit 3-byte tail. That fills the Payload union
        // exactly; assert the size so a stray field can't silently grow it past
        // the union budget.
        std.debug.assert(@sizeOf(Annotation) == 16);
    }
};

test "Payload: assigning a variant defines all 16 bytes, whatever the memory held before" {
    // `Node.tag` names the active variant, but it lives outside the payload union, so a
    // payload value carries nothing that says which of its bytes are live. The checked
    // cache writes all 16 verbatim. This is the property that makes that safe: the same
    // logical variant value, written over two different poison patterns, produces the
    // same 16 bytes. A variant that stopped short of 16 bytes fails here.
    inline for (@typeInfo(Payload).@"union".field_names, @typeInfo(Payload).@"union".field_types) |variant_name, variant_type| {
        var over_ones: [@sizeOf(Payload)]u8 align(@alignOf(Payload)) = undefined;
        var over_fives: [@sizeOf(Payload)]u8 align(@alignOf(Payload)) = undefined;
        @memset(&over_ones, 0xAA);
        @memset(&over_fives, 0x55);

        const value = @unionInit(Payload, variant_name, std.mem.zeroes(variant_type));
        @as(*Payload, @ptrCast(&over_ones)).* = value;
        @as(*Payload, @ptrCast(&over_fives)).* = value;

        try std.testing.expectEqualSlices(u8, &over_ones, &over_fives);
        // A zeroed variant value writes zeros, so any surviving poison byte shows up.
        try std.testing.expectEqualSlices(u8, repeated: {
            const pattern = &[_]u8{0};
            var result: [pattern.len * (@sizeOf(Payload))]@TypeOf(pattern[0]) = undefined;
            for (0..(@sizeOf(Payload))) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], pattern);
            break :repeated &result;
        }, &over_ones);
    }
}

test "Payload: setPayload through a poisoned Node leaves no undefined byte" {
    // The same property through the API canonicalization actually uses, including the
    // four-word variants whose last word is meaningful data rather than reserved bytes.
    //
    // Only the payload and the tag are compared: `Node` is an auto-layout struct whose
    // own trailing bytes are never serialized (the node list is a `SafeMultiList`, which
    // stores `payload` and `tag` as separate columns), so requiring those bytes to be
    // canonical would test something serialization does not depend on.
    var over_ones: [@sizeOf(@This())]u8 align(@alignOf(@This())) = undefined;
    var over_fives: [@sizeOf(@This())]u8 align(@alignOf(@This())) = undefined;
    @memset(&over_ones, 0xAA);
    @memset(&over_fives, 0x55);

    const node_ones: *@This() = @ptrCast(&over_ones);
    const node_fives: *@This() = @ptrCast(&over_fives);
    node_ones.* = init(.expr_var);
    node_fives.* = init(.expr_var);

    const Node = @This();
    const Compare = struct {
        fn serializedPartsMatch(one: *const Node, two: *const Node) error{TestExpectedEqual}!void {
            try std.testing.expectEqualSlices(
                u8,
                std.mem.asBytes(&one.payload),
                std.mem.asBytes(&two.payload),
            );
            try std.testing.expectEqual(one.tag, two.tag);
        }
    };

    // A one-word variant: its 12 reserved bytes must be written too.
    node_ones.setPayload(.{ .expr_var = .{ .pattern_idx = 0x11223344 } });
    node_fives.setPayload(.{ .expr_var = .{ .pattern_idx = 0x11223344 } });
    try Compare.serializedPartsMatch(node_ones, node_fives);

    // A four-word variant: every word carries data, and it must survive intact.
    const full = Payload.ExprCall{
        .func = 0xAABBCCDD,
        .args_span2_idx = 0x01020304,
        .called_via = 0x05060708,
        .constraint_fn_var = @fromBackingInt(0x090A0B0C),
    };
    node_ones.setPayload(.{ .expr_call = full });
    node_fives.setPayload(.{ .expr_call = full });
    try Compare.serializedPartsMatch(node_ones, node_fives);
    try std.testing.expectEqual(full, node_ones.getPayload().expr_call);
}

test "Node.List: serialization round-trips full-width payloads and ignores allocation history" {
    const gpa = std.testing.allocator;
    const CompactWriter = collections.CompactWriter;

    const Build = struct {
        /// The list plus the index each row was appended at, so the read-back
        /// below addresses rows by the identity the append produced.
        const Built = struct {
            nodes: List,
            call: Idx,
            var_node: Idx,
            annotation: Idx,
        };

        fn list(allocator: std.mem.Allocator, reserve: usize) std.mem.Allocator.Error!Built {
            var nodes = List{};
            errdefer nodes.deinit(allocator);
            if (reserve > 0) try nodes.ensureTotalCapacity(allocator, reserve);
            // A four-word payload whose last word is nonzero, so a serializer that
            // dropped or zeroed the fourth word would be caught.
            var call = init(.expr_call);
            call.setPayload(.{ .expr_call = .{
                .func = 0x11111111,
                .args_span2_idx = 0x22222222,
                .called_via = 0x33333333,
                .constraint_fn_var = @fromBackingInt(0x44444444),
            } });
            const call_idx = try nodes.append(allocator, call);
            // A one-word payload, whose reserved tail must serialize as zeros.
            var var_node = init(.expr_var);
            var_node.setPayload(.{ .expr_var = .{ .pattern_idx = 0x55555555 } });
            const var_idx = try nodes.append(allocator, var_node);
            var annotation = init(.annotation);
            annotation.setPayload(.{ .annotation = .{
                .anno = 0x66666666,
                .where_span2_idx = 0x77777777,
                .name_region_span2_idx = 0x0,
                .flags = .{ .has_where = true, .mentions_type_var = true },
            } });
            const annotation_idx = try nodes.append(allocator, annotation);
            return .{
                .nodes = nodes,
                .call = call_idx,
                .var_node = var_idx,
                .annotation = annotation_idx,
            };
        }

        fn serialize(allocator: std.mem.Allocator, nodes: *const List) (std.mem.Allocator.Error || error{BufferTooSmall})![]align(CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8 {
            var writer = CompactWriter.init();
            defer writer.deinit(allocator);
            const serialized = try writer.appendAlloc(allocator, List.Serialized);
            try serialized.serialize(nodes, allocator, &writer);
            const buffer = try allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
            errdefer allocator.free(buffer);
            _ = try writer.writeToBuffer(buffer);
            return buffer;
        }
    };

    var grown = try Build.list(gpa, 0);
    defer grown.nodes.deinit(gpa);
    var oversized = try Build.list(gpa, 4096);
    defer oversized.nodes.deinit(gpa);
    try std.testing.expect(grown.nodes.capacity() != oversized.nodes.capacity());

    const grown_bytes = try Build.serialize(gpa, &grown.nodes);
    defer gpa.free(grown_bytes);
    const oversized_bytes = try Build.serialize(gpa, &oversized.nodes);
    defer gpa.free(oversized_bytes);

    // Identical contents, different allocation history, identical bytes and length.
    try std.testing.expectEqualSlices(u8, grown_bytes, oversized_bytes);

    const serialized: *const List.Serialized = @ptrCast(@alignCast(grown_bytes.ptr));
    const loaded = serialized.deserializeInto(@intFromPtr(grown_bytes.ptr));
    try std.testing.expectEqual(@as(u32, 3), loaded.len());

    const call = loaded.get(grown.call);
    try std.testing.expectEqual(Tag.expr_call, call.tag);
    try std.testing.expectEqual(@as(u32, 0x44444444), @backingInt(call.getPayload().expr_call.constraint_fn_var));

    const var_node = loaded.get(grown.var_node);
    try std.testing.expectEqual(Tag.expr_var, var_node.tag);
    try std.testing.expectEqual(@as(u32, 0x55555555), var_node.getPayload().expr_var.pattern_idx);
    try std.testing.expectEqualSlices(u8, repeated: {
        const pattern = &[_]u8{0};
        var result: [pattern.len * (12)]@TypeOf(pattern[0]) = undefined;
        for (0..(12)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], pattern);
        break :repeated &result;
    }, &var_node.getPayload().expr_var._padding);

    const annotation = loaded.get(grown.annotation);
    try std.testing.expectEqual(Tag.annotation, annotation.tag);
    try std.testing.expectEqual(true, annotation.getPayload().annotation.flags.has_where);
    try std.testing.expectEqualSlices(u8, &[_]u8{ 0, 0, 0 }, &annotation.getPayload().annotation._reserved);
}
