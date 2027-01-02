//! Output type roots that inference produced (design.md "Row Union
//! Normalization"). Checked-module publication and the checker's settled row
//! walk both enumerate them through these functions, so every row the checked
//! module publishes is one the checker normalized. A visitor provides
//! `visit(Var) Allocator.Error!void` and
//! `visitRequired(?Var, comptime []const u8) Allocator.Error!void`; the latter
//! receives a var checking must have recorded, with the invariant it states.

const std = @import("std");
const invariant = @import("base").invariant;
const can = @import("can");
const types = @import("types");

const Allocator = std.mem.Allocator;
const ModuleEnv = can.ModuleEnv;
const CIR = can.CIR;
const Var = types.Var;

/// The dispatcher type var of a checked type-dispatch call.
pub fn typeDispatchCallDispatcherVar(module: anytype, owner: CIR.TypeDispatchOwner) Var {
    return switch (owner) {
        .statement => |stmt_idx| typeDispatchOwnerVar(module, stmt_idx),
        .dispatcher => |dispatcher| dispatcher,
    };
}

/// The type var that owns a type-dispatch call's statement.
pub fn typeDispatchOwnerVar(module: anytype, stmt_idx: CIR.Statement.Idx) Var {
    return switch (module.getStatement(stmt_idx)) {
        .s_type_var_alias => |alias| ModuleEnv.varFrom(alias.type_var_anno),
        .s_alias_decl => ModuleEnv.varFrom(stmt_idx),
        .s_decl,
        .s_var,
        .s_var_uninitialized,
        .s_reassign,
        .s_crash,
        .s_dbg,
        .s_expr,
        .s_expect,
        .s_for,
        .s_while,
        .s_infinite_loop,
        .s_breakable_loop,
        .s_break,
        .s_continue,
        .s_return,
        .s_import,
        .s_nominal_decl,
        .s_where_alias_decl,
        .s_type_anno,
        .s_runtime_error,
        => invariant("{s}", .{"type dispatch owner statement was not a type-var alias or type alias"}),
    };
}

/// The roots a call or field-access expression publishes beyond its own type.
pub fn forEachCallTypeRoot(module_env: *const ModuleEnv, expr_idx: CIR.Expr.Idx, visitor: anytype) Allocator.Error!void {
    const kind = module_env.store.exprKind(expr_idx);
    if (kind == .e_call) {
        if (module_env.store.exprView(expr_idx).e_call.get(.constraint_fn_var)) |constraint_fn_var| try visitor.visit(constraint_fn_var);
    } else if (kind == .e_field_access) {
        const field_access = module_env.store.exprView(expr_idx).e_field_access.decode();
        var position: u32 = 0;
        while (position < field_access.segments.len) : (position += 1) {
            try visitor.visit(ModuleEnv.varFrom(module_env.store.fieldAccessSegmentAt(field_access.segments, position)));
        }
    }
}

/// The roots a statically dispatched expression publishes.
pub fn forEachStaticDispatchTypeRoot(module_env: *const ModuleEnv, expr_idx: CIR.Expr.Idx, visitor: anytype) Allocator.Error!void {
    const kind = module_env.store.exprKind(expr_idx);
    if (kind == .e_dispatch_call) {
        const dispatch_call = module_env.store.exprView(expr_idx).e_dispatch_call.decode();
        try visitor.visit(ModuleEnv.varFrom(dispatch_call.receiver));
        try visitor.visit(dispatch_call.constraint_fn_var);
    } else if (kind == .e_interpolation) {
        const interpolation = module_env.store.exprView(expr_idx).e_interpolation.decode();
        try visitor.visit(ModuleEnv.varFrom(expr_idx));
        // An interpolation introduced as the builtin `Str` has no dispatch
        // (design.md "Concrete Builtin Interpolation Introduction").
        if (interpolation.constraint_fn_var != null) {
            try visitor.visitRequired(interpolation.dispatcher_var, "checked interpolation expression had no static dispatch dispatcher type");
            try visitor.visitRequired(interpolation.constraint_fn_var, "checked interpolation expression had no static dispatch constraint type");
            try visitor.visitRequired(interpolation.assembler_fn_var, "checked interpolation expression had no assembler function type");
        }
    } else if (kind == .e_type_dispatch_call) {
        const type_dispatch_call = module_env.store.exprView(expr_idx).e_type_dispatch_call.decode();
        try visitor.visit(typeDispatchCallDispatcherVar(&module_env.store, type_dispatch_call.owner));
        try visitor.visit(type_dispatch_call.constraint_fn_var);
    } else if (kind == .e_method_eq) {
        const method_eq = module_env.store.exprView(expr_idx).e_method_eq.decode();
        try visitor.visit(ModuleEnv.varFrom(method_eq.lhs));
        try visitor.visit(method_eq.constraint_fn_var);
    }
}

/// The roots of recorded codec requirements, scheme uses, platform invocations,
/// generated codec derivations, derived method needs, and the component
/// comparisons of derived `is_eq`s and `to_hash`es.
pub fn forEachRecordedTypeRoot(module_env: *const ModuleEnv, visitor: anytype) Allocator.Error!void {
    for (module_env.platform_requirement_solutions.items()) |solution| {
        try forEachPlatformRequirementTypeRoot(solution.solved_var, module_env.platformRequirementIdentityVars(solution), visitor);
    }
    for (module_env.binding_scheme_codec_requirements.items()) |requirement| {
        const constraint = module_env.types.getStaticDispatchConstraintAt(requirement.constraint_index);
        try visitor.visit(@fromBackingInt(@intCast(requirement.receiver_var)));
        try visitor.visit(constraint.fn_var);
    }
    for (module_env.scheme_use_pairs.items()) |pair| {
        try visitor.visit(@fromBackingInt(@intCast(pair.fresh_var)));
    }
    for (module_env.structural_components.items()) |component| {
        inline for (.{ component.parent_fn_var, component.child_fn_var }) |raw_var| {
            const fn_var: Var = @fromBackingInt(@intCast(raw_var));
            try visitor.visit(fn_var);
            try visitor.visit(module_env.comparedOperandVar(fn_var));
        }
    }
    for (module_env.generated_codec_derivations.items()) |derivation| {
        inline for (.{
            derivation.source_constraint_fn_var,
            derivation.source_runtime_fn_var,
            derivation.source_shape_var,
            derivation.source_body_shape_var,
            derivation.source_encoding_var,
            derivation.source_state_var,
            derivation.source_error_var,
            derivation.constraint_fn_var,
            derivation.runtime_fn_var,
            derivation.shape_var,
            derivation.body_shape_var,
            derivation.encoding_var,
            derivation.state_var,
            derivation.error_var,
        }) |raw_var| {
            try visitor.visit(@fromBackingInt(@intCast(raw_var)));
        }
        const calls = module_env.generated_codec_calls.items()[derivation.calls_start..][0..derivation.calls_len];
        for (calls) |call| {
            inline for (.{ call.dispatcher_var, call.callable_var, call.evidence_var }) |raw_var| {
                try visitor.visit(@fromBackingInt(@intCast(raw_var)));
            }
            if (call.subject_var.get()) |subject_var| {
                try visitor.visit(@fromBackingInt(@intCast(subject_var)));
            }
        }
        const renamings = module_env.generated_codec_renamings.items()[derivation.renamings_start..][0..derivation.renamings_len];
        for (renamings) |renaming| {
            try visitor.visit(@fromBackingInt(@intCast(renaming.copy_var)));
        }
    }
    for (module_env.derived_method_needs.items()) |needs| try visitor.visit(needs.rootVar());
}

/// A platform invocation owns its solved type even when an empty substitution
/// and empty evidence vector need no scheme-use record.
pub fn forEachPlatformRequirementTypeRoot(solved: Var, identities: []const Var, visitor: anytype) Allocator.Error!void {
    try visitor.visit(solved);
    for (identities) |identity| try visitor.visit(identity);
}

/// The roots of every recorded scheme use: the instance a dispatch target,
/// where-method use, or stored nested function names, and each fresh var of
/// the use's substitution.
pub fn forEachSchemeUseTypeRoot(module_env: *const ModuleEnv, visitor: anytype) Allocator.Error!void {
    for (module_env.scheme_uses.items()) |record| {
        if (record.slot_kind == @backingInt(ModuleEnv.SchemeUseRecord.Slot.dispatch_target) or
            record.slot_kind == @backingInt(ModuleEnv.SchemeUseRecord.Slot.recursive_dispatch_target) or
            record.slot_kind == @backingInt(ModuleEnv.SchemeUseRecord.Slot.where_method_use) or
            record.slot_kind == @backingInt(ModuleEnv.SchemeUseRecord.Slot.platform_requirement) or
            record.slot_kind == @backingInt(ModuleEnv.SchemeUseRecord.Slot.nested_function_use))
        {
            try visitor.visit(@fromBackingInt(@intCast(record.slot_data)));
        }
        const pairs = module_env.scheme_use_pairs.items()[record.pairs_start .. record.pairs_start + record.pairs_len];
        for (pairs) |pair| {
            try visitor.visit(@fromBackingInt(@intCast(pair.fresh_var)));
        }
    }
}

/// The roots of a `for` loop's dispatch plan.
pub fn forEachForLoopDispatchTypeRoot(plan: ModuleEnv.ForLoopDispatchPlan, visitor: anytype) Allocator.Error!void {
    try visitor.visit(@fromBackingInt(@intCast(plan.iterator_var)));
    try visitor.visit(@fromBackingInt(@intCast(plan.step_var)));
    try visitor.visit(@fromBackingInt(@intCast(plan.iter_fn_var)));
    try visitor.visit(@fromBackingInt(@intCast(plan.next_fn_var)));
    try visitor.visit(@fromBackingInt(@intCast(plan.step_topology.one_payload_var)));
    try visitor.visit(@fromBackingInt(@intCast(plan.step_topology.skip_payload_var)));
}

/// The roots of every literal conversion that dispatches to a custom or
/// specialization-time callable: its target and callable, and a literal
/// pattern's equality callable. A direct builtin conversion needs neither.
pub fn forEachLiteralDispatchTypeRoot(module_env: *const ModuleEnv, visitor: anytype) Allocator.Error!void {
    for (module_env.store.literalDispatchPlans()) |plan| {
        switch (plan.dispatchResolution()) {
            .builtin_direct, .checked_error => continue,
            .custom_dispatch, .specialization_dispatch => {},
            .unresolved => {
                try visitor.visitRequired(null, "unresolved literal dispatch plan reached checked type publication");
                continue;
            },
        }
        try visitor.visit(@fromBackingInt(@intCast(plan.target_var)));
        try visitor.visit(plan.fnVar().?);
        if (plan.patternContext(&module_env.store)) |context| {
            try visitor.visit(context.equality_fn_var.get().?);
        }
    }
}
