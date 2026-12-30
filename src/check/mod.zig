//! Performs Hindley-Milner type inference with constraint solving and unification on the Canonical Intermediate Representation (CIR).
//!
//! This module implements constraint-based type inference.

const std = @import("std");

/// **Hindley-Milner+ Unification**
pub const unifier = @import("unify.zig");
/// **Type Snapshot**
pub const snapshot = @import("snapshot.zig");
/// **Recursion Checking**
pub const occurs = @import("occurs.zig");
/// **Problems**
pub const problem = @import("problem.zig");
/// **Reporting**
pub const report = @import("report.zig");
/// The reports of one module, phase by phase, in the order a build reports them.
pub const module_reports = @import("module_reports.zig");
/// **Exhaustiveness Checking**
pub const exhaustive = @import("exhaustive.zig");
pub const ExhaustivenessContext = @import("exhaustiveness_context.zig");
pub const TypedCIR = @import("typed_cir.zig");
pub const CheckedIds = @import("checked_ids.zig");
pub const CheckedTypeIds = @import("checked_type_ids.zig");
pub const CanonicalNames = @import("canonical_names.zig");
/// Checked boundary names exported under the post-check-facing name.
pub const CheckedNames = CanonicalNames;
pub const CanonicalTypeKeys = @import("canonical_type_keys.zig");
pub const StaticDispatchRegistry = @import("static_dispatch_registry.zig");
pub const CheckedTraverse = @import("checked_traverse.zig");
pub const CheckedReachability = @import("checked_reachability.zig");
pub const HoistRoots = @import("can").HoistRoots;
pub const RequirementSolution = @import("requirement_solution.zig");
pub const ConstStore = @import("const_store.zig");
pub const CheckedArtifact = @import("checked_artifact.zig");
/// The reader over a checked module's bodies.
pub const CheckedBodies = @import("checked_bodies.zig");
/// The body facts a checked module computes on first demand.
pub const BodyAnalyses = @import("body_analyses.zig");
/// Import-facing checking identities and explicit binding to current owners.
pub const CheckingDependencies = @import("checking_dependencies.zig");
pub const CheckingInterface = @import("checking_interface.zig");
/// The reports a checked module's checking and evaluation produced, stored
/// with its checked cache entry.
pub const CheckedReports = @import("checked_reports.zig");
/// Pre-evaluation inputs stored in the combined checking entry.
pub const CheckingReuse = @import("checking_reuse.zig");
/// Comptime layout fingerprint for a registered serialization root (recurses into
/// nested aggregates and `SerializedElement`s), so every admitted blob invalidates on
/// any layout change, not just a top-level one.
pub const rootLayoutVersionHash = @import("artifact_serialize.zig").rootLayoutVersionHash;
/// Bounds-check every relocatable marker of a serialized store.
pub const validateSerialized = @import("artifact_serialize.zig").validateSerialized;
/// Checked module data exported under the post-check-facing name.
pub const CheckedModule = CheckedArtifact;

pub const Check = @import("Check.zig");
pub const TestEnv = @import("test/TestEnv.zig");

pub const ReportBuilder = report.ReportBuilder;

test "check tests" {
    std.testing.refAllDecls(@import("callable_checking.zig"));
    std.testing.refAllDecls(@import("checking_dependencies.zig"));
    std.testing.refAllDecls(@import("checking_interface.zig"));
    std.testing.refAllDecls(@import("checked_reports.zig"));
    std.testing.refAllDecls(@import("checking_reuse.zig"));
    std.testing.refAllDecls(@import("Check.zig"));
    std.testing.refAllDecls(@import("exhaustive.zig"));
    std.testing.refAllDecls(@import("exhaustiveness_context.zig"));
    std.testing.refAllDecls(@import("occurs.zig"));
    std.testing.refAllDecls(@import("problem.zig"));
    std.testing.refAllDecls(@import("problem/context.zig"));
    std.testing.refAllDecls(@import("problem/store.zig"));
    std.testing.refAllDecls(@import("problem/types.zig"));
    std.testing.refAllDecls(@import("report.zig"));
    std.testing.refAllDecls(@import("static_dispatch_registry.zig"));
    std.testing.refAllDecls(@import("checked_traverse.zig"));
    std.testing.refAllDecls(@import("requirement_solution.zig"));
    std.testing.refAllDecls(@import("canonical_names.zig"));
    std.testing.refAllDecls(@import("canonical_type_keys.zig"));
    std.testing.refAllDecls(@import("codec_identity.zig"));
    std.testing.refAllDecls(@import("const_store.zig"));
    std.testing.refAllDecls(@import("artifact_serialize.zig"));
    std.testing.refAllDecls(@import("checked_artifact.zig"));
    std.testing.refAllDecls(@import("checked_bodies.zig"));
    std.testing.refAllDecls(@import("body_analyses.zig"));
    std.testing.refAllDecls(@import("sealed_type_view.zig"));
    std.testing.refAllDecls(@import("checked_type_ids.zig"));
    std.testing.refAllDecls(@import("evaluation_diagnostics.zig"));
    std.testing.refAllDecls(@import("checked_ids.zig"));
    std.testing.refAllDecls(@import("typed_cir.zig"));
    std.testing.refAllDecls(@import("snapshot.zig"));
    std.testing.refAllDecls(@import("unify.zig"));
    std.testing.refAllDecls(@import("var_regions.zig"));
    std.testing.refAllDecls(@import("void_relation_graph.zig"));
    std.testing.refAllDecls(@import("var_uses.zig"));
    std.testing.refAllDecls(@import("snapshot/diff.zig"));

    std.testing.refAllDecls(@import("test/cross_module_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13106_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13520_test.zig"));
    std.testing.refAllDecls(@import("test/type_checking_integration.zig"));
    std.testing.refAllDecls(@import("test/let_polymorphism_integration_test.zig"));
    std.testing.refAllDecls(@import("test/hoist_roots_test.zig"));
    std.testing.refAllDecls(@import("test/call_effect_dependencies_test.zig"));
    std.testing.refAllDecls(@import("test/bodyless_local_declaration_test.zig"));
    std.testing.refAllDecls(@import("test/capturing_method_test.zig"));
    std.testing.refAllDecls(@import("test/recursive_definition_test.zig"));
    std.testing.refAllDecls(@import("test/local_context_requirement_test.zig"));
    std.testing.refAllDecls(@import("test/local_type_escape_test.zig"));
    std.testing.refAllDecls(@import("test/local_value_method_test.zig"));
    std.testing.refAllDecls(@import("test/num_type_requirements_test.zig"));
    std.testing.refAllDecls(@import("test/custom_num_type_test.zig"));
    std.testing.refAllDecls(@import("test/builtin_low_level_types_test.zig"));
    std.testing.refAllDecls(@import("test/builtin_scope_test.zig"));
    std.testing.refAllDecls(@import("test/builtin_opacity_test.zig"));
    std.testing.refAllDecls(@import("test/num_type_inference_test.zig"));
    std.testing.refAllDecls(@import("test/unify_test.zig"));
    std.testing.refAllDecls(@import("test/instantiate_tag_union_test.zig"));
    std.testing.refAllDecls(@import("test/where_clause_test.zig"));
    std.testing.refAllDecls(@import("test/marker_choices_memo_test.zig"));
    std.testing.refAllDecls(@import("test/scheme_use_evidence_test.zig"));
    std.testing.refAllDecls(@import("test/dispatch_evidence_test.zig"));
    std.testing.refAllDecls(@import("test/codec_derivation_chain_test.zig"));
    std.testing.refAllDecls(@import("test/rejected_body_annotation_test.zig"));
    std.testing.refAllDecls(@import("dispatch_evidence.zig"));
    std.testing.refAllDecls(@import("test/range_test.zig"));
    std.testing.refAllDecls(@import("test/recursive_alias_test.zig"));
    std.testing.refAllDecls(@import("test/generalize_redirect_test.zig"));
    std.testing.refAllDecls(@import("test/row_union_normalization_test.zig"));
    std.testing.refAllDecls(@import("test/wide_row_growth_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13521_test.zig"));
    std.testing.refAllDecls(@import("test/exhaustiveness_test.zig"));
    std.testing.refAllDecls(@import("test/non_exhaustive_nominal_rows_test.zig"));
    std.testing.refAllDecls(@import("test/type_view_test.zig"));
    std.testing.refAllDecls(@import("test/issue_9705_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12720_test.zig"));
    std.testing.refAllDecls(@import("test/builtin_type_shadowing_test.zig"));
    std.testing.refAllDecls(@import("test/issue_9709_test.zig"));
    std.testing.refAllDecls(@import("test/issue_9710_test.zig"));
    std.testing.refAllDecls(@import("test/issue_9711_test.zig"));
    std.testing.refAllDecls(@import("test/issue_9728_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10093_test.zig"));
    std.testing.refAllDecls(@import("test/generalization_nesting_limit_test.zig"));
    std.testing.refAllDecls(@import("test/repros_test.zig"));
    std.testing.refAllDecls(@import("test/typed_cir_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10338_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13778_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10690_test.zig"));
    std.testing.refAllDecls(@import("test/try_ordinary_nominal_test.zig"));
    std.testing.refAllDecls(@import("test/where_method_row_extension_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10695_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10759_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10804_test.zig"));
    std.testing.refAllDecls(@import("test/ambiguous_instantiation_use_test.zig"));
    std.testing.refAllDecls(@import("test/late_rejected_literal_relation_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11444_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10824_test.zig"));
    std.testing.refAllDecls(@import("test/derived_codec_local_record_row_test.zig"));
    std.testing.refAllDecls(@import("test/derived_codec_shared_shape_test.zig"));
    std.testing.refAllDecls(@import("test/derived_codec_undetermined_argument_test.zig"));
    std.testing.refAllDecls(@import("test/derived_codec_optional_field_test.zig"));
    std.testing.refAllDecls(@import("test/lambda_param_pinning_frontier_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10853_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10875_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11057_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11128_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11229_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11960_test.zig"));
    std.testing.refAllDecls(@import("test/concrete_builtin_quote_test.zig"));
    std.testing.refAllDecls(@import("test/closed_operator_test.zig"));
    std.testing.refAllDecls(@import("test/closed_method_call_test.zig"));
    std.testing.refAllDecls(@import("test/deferred_literal_test.zig"));
    std.testing.refAllDecls(@import("test/literal_typing_rule_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11245_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11587_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11621_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11622_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11624_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11632_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11728_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11801_test.zig"));
    std.testing.refAllDecls(@import("test/redundant_open_fmt_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11640_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11602_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11625_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11246_test.zig"));
    std.testing.refAllDecls(@import("test/derived_codec_call_shape_test.zig"));
    std.testing.refAllDecls(@import("test/codec_scheme_relation_test.zig"));
    std.testing.refAllDecls(@import("test/codec_awaits_use_test.zig"));
    std.testing.refAllDecls(@import("test/recursive_group_requirements_test.zig"));
    std.testing.refAllDecls(@import("test/derived_comparison_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11730_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11838_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11948_test.zig"));
    std.testing.refAllDecls(@import("test/rejected_relation_owner_test.zig"));
    std.testing.refAllDecls(@import("test/erroneous_source_binder_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13342_test.zig"));
    std.testing.refAllDecls(@import("test/deferred_rejection_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12016_test.zig"));
    std.testing.refAllDecls(@import("test/value_binding_generalization_test.zig"));
    std.testing.refAllDecls(@import("test/destructured_scheme_alias_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11214_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11248_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11489_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11407_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11366_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13728_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11390_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11465_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11464_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11943_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11945_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12020_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12899_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12011_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13751_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13766_test.zig"));
    std.testing.refAllDecls(@import("test/row_kind_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12013_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12014_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12128_test.zig"));
    std.testing.refAllDecls(@import("test/var_update_call_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12024_test.zig"));
    std.testing.refAllDecls(@import("test/redundant_return_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12030_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12141_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12151_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12142_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12211_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12223_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12228_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12310_test.zig"));
    std.testing.refAllDecls(@import("test/issue_11886_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12318_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12309_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12489_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12553_test.zig"));
    std.testing.refAllDecls(@import("test/expect_capture_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12586_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13007_test.zig"));
    std.testing.refAllDecls(@import("test/generic_derived_codec_forwarding_test.zig"));
    std.testing.refAllDecls(@import("test/derived_codec_signature_test.zig"));
    std.testing.refAllDecls(@import("test/derived_method_needs_test.zig"));
    std.testing.refAllDecls(@import("test/where_clause_erroneous_type_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12999_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12587_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13734_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12677_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12794_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12873_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12881_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12881_work_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13545_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13187_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13776_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12883_test.zig"));
    std.testing.refAllDecls(@import("test/nominal_decl_growth_test.zig"));
    std.testing.refAllDecls(@import("test/frame_owned_judgment_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12887_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12953_test.zig"));
    std.testing.refAllDecls(@import("test/hosted_type_variable_source_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12951_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13467_test.zig"));
    std.testing.refAllDecls(@import("test/copied_dispatch_requirement_test.zig"));
    std.testing.refAllDecls(@import("test/uncommitted_record_tail_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12958_test.zig"));
    std.testing.refAllDecls(@import("test/builtin_published_alias_test.zig"));
    std.testing.refAllDecls(@import("test/alias_of_nominal_test.zig"));
    std.testing.refAllDecls(@import("test/default_cycle_alias_test.zig"));
    std.testing.refAllDecls(@import("test/defaulted_number_report_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14182_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12919_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12965_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12994_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13022_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13071_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13006_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13011_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13104_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13105_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13113_test.zig"));
    std.testing.refAllDecls(@import("test/interface_publishing_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13197_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13363_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13477_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13562_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13599_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13602_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13657_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13671_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13677_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13704_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13707_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13710_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13711_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14171_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13731_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13761_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14280_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13767_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13769_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14022_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13959_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14009_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14027_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14091_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14024_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14889_test.zig"));
    std.testing.refAllDecls(@import("test/derived_component_methods_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14080_test.zig"));
    std.testing.refAllDecls(@import("test/nested_type_names_test.zig"));
    std.testing.refAllDecls(@import("test/nested_type_shadowing_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14330_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14176_test.zig"));
    std.testing.refAllDecls(@import("test/issue_15066_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14556_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14357_test.zig"));
    std.testing.refAllDecls(@import("test/issue_15146_test.zig"));
    std.testing.refAllDecls(@import("test/withdrawn_reports_test.zig"));

    // Cross-module monomorphization tests
    std.testing.refAllDecls(@import("test/cross_module_mono_test.zig"));
}
