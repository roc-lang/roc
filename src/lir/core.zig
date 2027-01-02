//! Core statement-only LIR data shared by lowering and LIR consumers.

const std = @import("std");

/// Core statement-only LIR type definitions.
pub const LIR = @import("LIR.zig");
/// Flat storage for statement-only LIR nodes and spans.
pub const LirStore = @import("LirStore.zig");
/// LIR-owned root metadata.
pub const RootMetadata = @import("root_metadata.zig");
/// Hosted ABI metadata carried by LIR proc specs.
pub const Hosted = @import("hosted.zig");
/// LIR program result shared by post-check lowering and consumers.
pub const Program = @import("program.zig");
/// Checked integer arithmetic metadata shared by LIR producers and consumers.
pub const CheckedArithmetic = @import("checked_arithmetic.zig");
/// Producer-owned proofs of self-tail return continuations.
pub const TailCallBuilder = @import("tail_call_builder.zig");
/// The representation-transparent `assign_ref` edge erased ownership follows.
pub const ErasedOwnerEdge = @import("erased_owner_edge.zig");
/// Operand and ownership facts of `dyn` statements.
pub const DynOps = @import("dyn_ops.zig");
/// Generic structural observation adapter for LIR.
pub const Observe = @import("observe.zig");

test "lir core declarations are referenced" {
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(LIR);
    std.testing.refAllDecls(LirStore);
    std.testing.refAllDecls(RootMetadata);
    std.testing.refAllDecls(Hosted);
    std.testing.refAllDecls(Program);
    std.testing.refAllDecls(CheckedArithmetic);
    std.testing.refAllDecls(ErasedOwnerEdge);
    std.testing.refAllDecls(DynOps);
    std.testing.refAllDecls(Observe);
}

/// Canonical packed product data and committed-layout copy plans.
pub const PackedData = @import("packed_data.zig");
