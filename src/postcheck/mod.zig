//! Cor-style post-check pipeline from checked modules to LIR.

const std = @import("std");

/// Shared ids, inputs, and invariants for post-check stages.
pub const Common = @import("common.zig");
/// Which runtime specializations compile-time evaluation must lower.
pub const LiteralDemand = @import("literal_demand.zig");
/// Closed source-shape IR after checking has removed dispatch syntax.
pub const Monotype = struct {
    pub const Ast = @import("monotype/ast.zig");
    pub const Type = @import("monotype/type.zig");
    pub const Lower = @import("monotype/lower.zig");
    pub const Solve = @import("monotype/solve.zig");
    pub const Specialize = @import("monotype/specialize.zig");
    pub const LayoutKey = @import("monotype/layout_key.zig");
};
/// Monotype IR after nested function bodies are lifted.
pub const MonotypeLifted = struct {
    pub const Ast = @import("monotype_lifted/ast.zig");
    pub const Lift = @import("monotype_lifted/lift.zig");
    pub const SpecConstr = @import("monotype_lifted/spec_constr.zig");
    pub const IrExport = @import("monotype_lifted/ir_export.zig");
    pub const Observe = @import("monotype_lifted/observe.zig");
    pub const OwnCaptures = @import("monotype_lifted/own_captures.zig");
};
/// Lifted IR with lambda-set relationships solved in the type store.
pub const LambdaSolved = struct {
    pub const Ast = @import("lambda_solved/ast.zig");
    pub const Type = @import("lambda_solved/type.zig");
    pub const Solve = @import("lambda_solved/solve.zig");
    pub const Instances = @import("lambda_solved/instances.zig");
};
/// Lambda Mono types: the function-free runtime type store the direct
/// solved-to-LIR lowering commits layouts against.
pub const LambdaMono = struct {
    pub const Type = @import("lambda_mono/type.zig");
};
/// Decision-tree match compiler for the direct solved-to-LIR lowering.
pub const MatchTree = @import("match_tree.zig");
pub const SolvedInline = @import("solved_inline.zig");
pub const SolvedLirLower = @import("solved_lir_lower.zig");
pub const ComptimeScalarValues = @import("comptime_scalar_values.zig");
/// The erased callables completed compile-time values hold.
pub const CompletedErasedMembers = @import("completed_erased_members.zig").CompletedErasedMembers;
/// The compile-time producers each producer's evaluation reads.
pub const ComptimeRootGraph = @import("comptime_root_graph.zig");
/// Discovery summaries of a lowered program (design.md "Discovery Summaries").
/// `.boxy` runtime lowering (design.md "`.boxy` Runtime Lowering").
pub const Boxy = @import("boxy/mod.zig");
pub const StructuralTest = @import("structural_test.zig");

test "postcheck declarations are referenced" {
    std.testing.refAllDecls(@import("record_fields.zig"));
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(Boxy);
    std.testing.refAllDecls(@import("common.zig"));
    std.testing.refAllDecls(@import("literal_demand.zig"));
    std.testing.refAllDecls(@import("monotype/ast.zig"));
    std.testing.refAllDecls(@import("monotype/type.zig"));
    std.testing.refAllDecls(@import("monotype/lower.zig"));
    std.testing.refAllDecls(@import("monotype/worker_inputs.zig"));
    std.testing.refAllDecls(@import("monotype/solve.zig"));
    std.testing.refAllDecls(@import("monotype/specialize.zig"));
    std.testing.refAllDecls(@import("monotype/layout_key.zig"));
    std.testing.refAllDecls(@import("monotype/instance_order.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/ast.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/body_shard_test.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/body_copy.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/own_captures.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/lift.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/sequenced.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/spec_constr.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/ir_export.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/observe.zig"));
    std.testing.refAllDecls(@import("monotype_lifted/inline_crossing.zig"));
    std.testing.refAllDecls(@import("lambda_solved/ast.zig"));
    std.testing.refAllDecls(@import("lambda_solved/instances.zig"));
    std.testing.refAllDecls(@import("lambda_solved/type.zig"));
    std.testing.refAllDecls(@import("lambda_solved/solve.zig"));
    std.testing.refAllDecls(@import("lambda_mono/type.zig"));
    std.testing.refAllDecls(@import("match_tree.zig"));
    std.testing.refAllDecls(@import("solved_inline.zig"));
    std.testing.refAllDecls(@import("solved_lir_lower.zig"));
    std.testing.refAllDecls(@import("proc_identity.zig"));
    std.testing.refAllDecls(@import("structural_test.zig"));
    std.testing.refAllDecls(@import("comptime_root_graph.zig"));
    std.testing.refAllDecls(@import("fn_table_layout_test.zig"));
}

test "lambda solved unification loop is iterative" {
    const source = @embedFile("lambda_solved/solve.zig");
    const process_start = std.mem.find(u8, source, "    fn processUnifyPair(") orelse
        @panic("lambda solved processUnifyPair function not found");
    const apply_start = std.mem.findPos(u8, source, process_start, "    fn applyUnifyFinish(") orelse
        @panic("lambda solved applyUnifyFinish helper not found");
    const process_source = source[process_start..apply_start];

    try std.testing.expect(std.mem.find(u8, process_source, "try self.unify(") == null);
    try std.testing.expect(std.mem.find(u8, process_source, "try self.unifySpans(") == null);
    try std.testing.expect(std.mem.find(u8, process_source, "try self.mergeTags(") != null);
    try std.testing.expect(std.mem.find(u8, process_source, "try self.pushUnifyPair(") != null);
}
