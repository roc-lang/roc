//! Shared checked-stage data for top-level-equivalent compile-time roots.

const std = @import("std");
const collections = @import("collections");
const CIR = @import("CIR.zig");
const Allocator = std.mem.Allocator;

/// Body metadata for a root that extracts a value from a pattern match.
pub const PatternExtraction = struct {
    base_expr: CIR.Expr.Idx,
    scrutinee_pattern: CIR.Pattern.Idx,
    result_pattern: CIR.Pattern.Idx,
};

/// Body metadata for a unit-valued root that validates a refutable destructure.
pub const PatternValidation = struct {
    base_expr: CIR.Expr.Idx,
    scrutinee_pattern: CIR.Pattern.Idx,
    /// Whether successful finalization makes the source declaration dead at runtime.
    erase_runtime: bool,
};

/// Shape of the body used to evaluate a selected hoisted root.
pub const Body = union(enum) {
    expr,
    pattern_extraction: PatternExtraction,
    /// A rejected top-level destructure exports a crash for each binder.
    /// The payload retains the owning source pattern identity.
    pattern_error: CIR.Pattern.Idx,
    pattern_validation: PatternValidation,
    /// An unannotated top-level value that always crashes binds nothing. The
    /// root evaluates the binding's right-hand side for its effects, up to
    /// where it crashes, and archives nothing. The payload is the binding's
    /// pattern; the root does not materialize that binding.
    valueless_binding: CIR.Pattern.Idx,
};

/// The runtime value shape produced by a selected root.
///
/// This is decided by the checker after solving and consumed directly by
/// checked artifact publication. Source expressions and checked types are
/// validation inputs, not alternate sources for this fact.
pub const ValueKind = enum(u8) {
    data_constant,
    callable_binding,
    /// Validation succeeds or reports a diagnostic; it archives no runtime value.
    discarded,
    /// Post-solve selection proved the entire stored value free of callable slots.
    proven_data_constant,
};

/// A run of the destructure validations checking recorded in one module, by
/// the order it recorded them. Checking records a validation once its
/// right-hand side is checked, so those inside one expression are contiguous.
pub const ValidationRange = extern struct {
    start: u32 = 0,
    end: u32 = 0,
};

/// A root selected during checking for compile-time evaluation.
///
/// This is producer-side data, not a permanent analysis summary. It is passed
/// into checked artifact publication as a sparse hoisted const root. The
/// checker owns selection correctness before publication or cache storage.
pub const SelectedHoistedRoot = struct {
    /// Expression that should be evaluated at checking finalization.
    ///
    /// For `.expr` bodies this is the existing source expression. For
    /// `.pattern_extraction` and `.pattern_validation` bodies this is the base
    /// expression matched against the original source pattern.
    expr: CIR.Expr.Idx,
    /// Local binding pattern whose RHS is `expr`, when this root preserves local
    /// binding sharing. Null means the expression itself is the selected root.
    pattern: collections.OptionalId(CIR.Pattern.Idx) = .none,
    /// The root body shape. Pattern extraction and validation roots are sparse
    /// selected-root metadata; no per-expression hoistability summary is stored.
    body: Body = .expr,
    /// Whether finalization archives data, archives an exact callable, or
    /// discards a validation-only result.
    value_kind: ValueKind = .data_constant,
    /// The validations inside `expr`, which evaluating it decides. For a
    /// `.pattern_validation` body, `end` is the root's own position.
    validations: ValidationRange = .{},
    /// Whether the root's expression is reached only through a branch, guard,
    /// loop body, or expect body. A guarded root whose evaluation crashes is
    /// not a diagnostic: the original expression stays in runtime lowering.
    guarded: bool = false,
    /// Whether the root materializes a top-level binding. Checking records it
    /// with the root in `ModuleEnv.selected_hoisted_roots`.
    top_level: bool = false,
    /// Whether a root that checking kept reads this root's binding
    /// (`pattern`). Such a reader evaluates on its own and reads the binding
    /// by reference, so the binding stays a compile-time root whatever its
    /// right-hand side is.
    read_by_root: bool = false,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(SelectedHoistedRoot) == 36);
}

/// A local function binding the checker promoted to a procedure of its own.
///
/// Its lambda uses nothing from the function body that declares it: every
/// captured name is itself a promoted local function, and the lambda refers to
/// no type variable or type declaration of an enclosing function. Such a
/// function is a top-level procedure written inside another function, so
/// checked publication gives it its own procedure template and every use
/// references that procedure.
pub const PromotedLocalProcedure = struct {
    pattern: CIR.Pattern.Idx,
    /// The binding's lambda (`e_lambda`) or closure (`e_closure`) expression.
    expr: CIR.Expr.Idx,
};

/// Clones a hoisted-root body into the caller's allocator when needed.
pub fn cloneBody(_: Allocator, body: Body) Allocator.Error!Body {
    return switch (body) {
        .expr => .expr,
        .pattern_error => |pattern| .{ .pattern_error = pattern },
        .pattern_extraction => |extraction| .{ .pattern_extraction = extraction },
        .pattern_validation => |validation| .{ .pattern_validation = validation },
        .valueless_binding => |pattern| .{ .valueless_binding = pattern },
    };
}

/// Releases allocator-owned data inside a hoisted-root body.
pub fn deinitBody(_: Allocator, body: Body) void {
    switch (body) {
        .expr, .pattern_error, .valueless_binding => {},
        .pattern_extraction => {},
        .pattern_validation => {},
    }
}

/// Releases allocator-owned data inside a selected hoisted root.
pub fn deinitSelectedRoot(allocator: Allocator, root: *SelectedHoistedRoot) void {
    deinitBody(allocator, root.body);
    root.body = .expr;
}
