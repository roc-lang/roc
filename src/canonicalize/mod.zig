//! This module contains the canonicalizer and the Canonical Intermediate Representation (CIR).

const std = @import("std");
const parse = @import("parse");

const AST = parse.AST;

/// The canonicalizer (the thing that canonicalizes the AST).
pub const Can = @import("Can.zig");
/// The Canonical Intermediate Representation (CIR)
pub const CIR = @import("CIR.zig");
/// The Module Environment after canonicalization (used also for type checking and serialization)
pub const ModuleEnv = @import("ModuleEnv.zig");
/// Scope management for canonicalization
pub const Scope = @import("Scope.zig");
/// Resolution of a module's deferred references into its imported modules
pub const ImportResolution = @import("ImportResolution.zig");
/// Read the module's `import "path" as name` file imports. See `ImportResolution`.
pub const resolveDeferredFileImports = ImportResolution.resolveDeferredFileImports;
/// Drain a module's deferred import worklist. See `ImportResolution`.
pub const resolveDeferredImports = ImportResolution.resolveDeferredImports;
/// Declared defaults materialized by nominal record construction.
pub const default_omissions = @import("default_omissions.zig");
/// Dependency graph and SCC (Strongly Connected Components) analysis
pub const DependencyGraph = @import("DependencyGraph.zig");
/// The types a module's importers read while checking.
pub const ModuleInterface = @import("ModuleInterface.zig");
/// One module as another module's import resolution and checking read it.
pub const ModuleView = @import("ModuleView.zig");
/// Hosted function compiler - replaces annotation-only with hosted lambdas
pub const HostedCompiler = @import("HostedCompiler.zig");
/// Builtin.roc low-level operation transform
pub const BuiltinLowLevel = @import("BuiltinLowLevel.zig");
/// Static embedded Builtin module views and validation
pub const BuiltinStatic = @import("BuiltinStatic.zig");
/// Roc code emitter - converts CIR to valid Roc source code
pub const RocEmitter = @import("RocEmitter.zig");
/// Shared syntactic refutability rules for Roc patterns.
pub const PatternRefutability = @import("pattern_refutability.zig");
/// Compile-time roots and promoted procedures checking selects
pub const HoistRoots = @import("hoist_roots.zig");
/// Node storage for CIR nodes (used internally by ModuleEnv)
pub const NodeStore = @import("NodeStore.zig");

/// Re-export CoreCtx for callers that need to create a canonicalizer
pub const CoreCtx = @import("ctx").CoreCtx;
/// Re-export AutoImportedType for callers
pub const AutoImportedType = Can.AutoImportedType;

/// Canonicalize a full module file.
///
/// This is the unified entry point for module canonicalization. It:
/// 1. Initializes the canonicalizer
/// 2. Canonicalizes the entire file
/// 3. Validates the result for type checking
/// 4. Cleans up canonicalizer resources
///
/// Results are stored in module_env (all_defs, all_statements, diagnostics, etc).
///
/// Memory ownership:
/// - roc_ctx: Caller provides and manages
/// - module_env: Caller provides; results stored here
/// - parse_ast: Caller provides and manages
/// - context: Builtin type context plus optional explicit imported module environments
pub fn canonicalizeModule(
    roc_ctx: CoreCtx,
    module_env: *ModuleEnv,
    parse_ast: *AST,
    context: Can.ModuleInitContext,
) std.mem.Allocator.Error!void {
    var czer = try Can.initModule(roc_ctx, module_env, parse_ast, context);
    defer czer.deinit();
    try czer.canonicalizeFile();
    try czer.validateForChecking();
}

/// Canonicalize a single expression (for REPL).
///
/// Returns the canonical expression result. An expression that failed to
/// parse or canonicalize is a runtime error node; check
/// module_env.getDiagnostics() for any errors.
///
/// Memory ownership:
/// - roc_ctx: Caller provides and manages
/// - module_env: Caller provides; results stored here
/// - parse_ast: Caller provides (root_node_idx should point to expression)
/// - context: Builtin type context plus optional explicit imported module environments
pub fn canonicalizeExpr(
    roc_ctx: CoreCtx,
    module_env: *ModuleEnv,
    parse_ast: *AST,
    context: Can.ModuleInitContext,
) std.mem.Allocator.Error!Can.CanonicalizedExpr {
    var czer = try Can.initModule(roc_ctx, module_env, parse_ast, context);
    defer czer.deinit();
    const expr_idx: AST.Expr.Idx = @fromBackingInt(@intCast(parse_ast.root_node_idx));
    const result = try czer.canonicalizeExpr(expr_idx);
    if (module_env.store.scratch != null) {
        module_env.diagnostics = try module_env.store.diagnosticSpanFrom(0);
    }
    return result;
}

test "compile tests" {
    std.testing.refAllDecls(@This());

    std.testing.refAllDecls(@import("Can.zig"));
    std.testing.refAllDecls(@import("CIR.zig"));
    std.testing.refAllDecls(@import("DependencyGraph.zig"));
    std.testing.refAllDecls(@import("ModuleInterface.zig"));
    std.testing.refAllDecls(@import("ModuleView.zig"));
    std.testing.refAllDecls(@import("ImportResolution.zig"));
    std.testing.refAllDecls(@import("Diagnostic.zig"));
    std.testing.refAllDecls(@import("Expression.zig"));
    std.testing.refAllDecls(@import("ExternalDecl.zig"));
    std.testing.refAllDecls(@import("ModuleEnv.zig"));
    std.testing.refAllDecls(@import("hoist_roots.zig"));
    std.testing.refAllDecls(@import("Node.zig"));
    std.testing.refAllDecls(@import("NodeStore.zig"));
    std.testing.refAllDecls(@import("Pattern.zig"));
    std.testing.refAllDecls(@import("Scope.zig"));
    std.testing.refAllDecls(@import("Statement.zig"));
    std.testing.refAllDecls(@import("TypeAnnotation.zig"));

    std.testing.refAllDecls(@import("test/bool_test.zig"));
    std.testing.refAllDecls(@import("test/diagnostic_publication_test.zig"));
    std.testing.refAllDecls(@import("test/frac_test.zig"));
    std.testing.refAllDecls(@import("test/forward_referenced_binder_region_test.zig"));
    std.testing.refAllDecls(@import("test/if_statement_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10151_test.zig"));
    std.testing.refAllDecls(@import("test/issue_10338_test.zig"));
    std.testing.refAllDecls(@import("test/issue_12962_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13553_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13600_test.zig"));
    std.testing.refAllDecls(@import("test/issue_13478_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14733_test.zig"));
    std.testing.refAllDecls(@import("test/issue_14862_test.zig"));
    std.testing.refAllDecls(@import("test/roc_version_test.zig"));
    std.testing.refAllDecls(@import("test/import_validation_test.zig"));
    std.testing.refAllDecls(@import("test/int_test.zig"));
    std.testing.refAllDecls(@import("test/range_test.zig"));
    std.testing.refAllDecls(@import("test/node_store_test.zig"));
    std.testing.refAllDecls(@import("test/optional_field_test.zig"));
    std.testing.refAllDecls(@import("test/import_store_test.zig"));
    std.testing.refAllDecls(@import("test/scope_test.zig"));
    std.testing.refAllDecls(@import("test/record_test.zig"));
    std.testing.refAllDecls(@import("test/string_pattern_test.zig"));
    std.testing.refAllDecls(@import("test/type_decl_stmt_test.zig"));
    std.testing.refAllDecls(@import("test/try_suffix_test.zig"));
    std.testing.refAllDecls(@import("test/expect_control_flow_test.zig"));
    std.testing.refAllDecls(@import("test/expect_capture_test.zig"));
    std.testing.refAllDecls(@import("test/local_let_scoping_test.zig"));
    std.testing.refAllDecls(@import("test/uninitialized_var_test.zig"));
    std.testing.refAllDecls(@import("test/var_capture_test.zig"));
    std.testing.refAllDecls(@import("test/while_loop_test.zig"));
    std.testing.refAllDecls(@import("test/where_clause_ownership_test.zig"));
    std.testing.refAllDecls(@import("test/type_shadowing_test.zig"));
    std.testing.refAllDecls(@import("test/value_binding_selection_test.zig"));

    // Backend tests (Roc emitter)
    std.testing.refAllDecls(@import("RocEmitter.zig"));
    std.testing.refAllDecls(@import("test/roc_emitter_test.zig"));
}
