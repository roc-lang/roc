//! LSP integration spec root.
//!
//! This root intentionally lists the compiler-backed LSP specs consumed by the
//! parallel integration harness. It is expected to be slower than unit.zig
//! because these specs create SyntaxChecker, BuildEnv, real Roc source files,
//! compiled builtins, and platform/app checking state.
//!
//! Completion, hover, definition, document symbol, document highlight, parse
//! error, and diagnostic behavior that depends on checked Roc modules belongs
//! here. Keeping those tests separate makes the unit root a precise signal that
//! no compiler build environment is required.

pub const integration_spec = @import("integration_spec.zig");
pub const integration_env = @import("integration_env.zig");
const syntax_tests = @import("syntax_test.zig");
const parse_error_tests = @import("parse_error_test.zig");
const handler_integration_tests = @import("handler_integration_tests.zig");
const issue_10161_tests = @import("issue_10161_test.zig");
const missing_import_tests = @import("missing_import_test.zig");
const issue_11302_tests = @import("issue_11302_test.zig");
const issue_11521_tests = @import("issue_11521_test.zig");
const issue_11523_tests = @import("issue_11523_test.zig");
const issue_11974_tests = @import("issue_11974_test.zig");
const issue_12292_tests = @import("issue_12292_test.zig");
const issue_12252_tests = @import("issue_12252_test.zig");
const build_session_tests = @import("build_session_test.zig");
const issue_12407_tests = @import("issue_12407_test.zig");
const issue_12654_tests = @import("issue_12654_test.zig");
const issue_12832_tests = @import("issue_12832_test.zig");
const issue_13366_tests = @import("issue_13366_test.zig");
const issue_13544_tests = @import("issue_13544_test.zig");
const issue_13730_tests = @import("issue_13730_test.zig");
const issue_13802_tests = @import("issue_13802_test.zig");
const issue_13783_tests = @import("issue_13783_test.zig");
const issue_14404_tests = @import("issue_14404_test.zig");
const issue_14406_tests = @import("issue_14406_test.zig");
const issue_14407_tests = @import("issue_14407_test.zig");
const issue_14408_tests = @import("issue_14408_test.zig");
const written_annotation_tests = @import("written_annotation_test.zig");
const issue_14416_tests = @import("issue_14416_test.zig");
const issue_14444_tests = @import("issue_14444_test.zig");
const issue_14448_tests = @import("issue_14448_test.zig");
const rename_safety_tests = @import("rename_safety_test.zig");
const completion_current_build_tests = @import("completion_current_build_test.zig");

pub const Spec = integration_spec.Spec;
pub const SpecError = integration_spec.SpecError;
pub const specs = parse_error_tests.specs ++ syntax_tests.specs ++ handler_integration_tests.specs ++ issue_10161_tests.specs ++ missing_import_tests.specs ++ issue_11302_tests.specs ++ issue_11521_tests.specs ++ issue_11523_tests.specs ++ issue_11974_tests.specs ++ issue_12292_tests.specs ++ issue_12252_tests.specs ++ build_session_tests.specs ++ issue_12407_tests.specs ++ issue_12654_tests.specs ++ issue_12832_tests.specs ++ issue_13366_tests.specs ++ issue_13544_tests.specs ++ issue_13730_tests.specs ++ issue_13783_tests.specs ++ issue_13802_tests.specs ++ issue_14404_tests.specs ++ issue_14406_tests.specs ++ issue_14407_tests.specs ++ issue_14408_tests.specs ++ written_annotation_tests.specs ++ issue_14416_tests.specs ++ issue_14444_tests.specs ++ issue_14448_tests.specs ++ rename_safety_tests.specs ++ completion_current_build_tests.specs;
