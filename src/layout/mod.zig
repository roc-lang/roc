//! Memory layout representations and stores for values in running Roc programs.
//!
//! This module provides the core layout system used by the Roc compiler to determine
//! how values are represented in memory. It includes:
//!
//! - Layout definitions for scalars, containers, structs (records/tuples), and closures
//! - A layout store that manages layout instances and their dependencies
//! - Canonical graph interning and RC-helper planning for ordinary data
//!
//! See the Layout Store for how these representations actually get created
//! (using type and target information from previous steps in compilation).
//!
//! Ordinary data layout is fully determined here and shared across compiler
//! phases.

const std = @import("std");

// Re-export the main layout types and functionality
pub const Layout = @import("layout.zig").Layout;
pub const rc_helper = @import("rc_helper.zig");
pub const Digests = @import("digest.zig").Digests;
pub const DigestCache = @import("digest.zig").DigestCache;
pub const LayoutDigest = @import("digest.zig").Digest;
pub const digestSymbolHex = @import("digest.zig").symbolHex;
pub const LayoutTag = @import("layout.zig").LayoutTag;
pub const LayoutData = @import("layout.zig").LayoutData;
pub const Idx = @import("layout.zig").Idx;
pub const Scalar = @import("layout.zig").Scalar;
pub const ScalarTag = @import("layout.zig").ScalarTag;
pub const Vector = @import("layout.zig").Vector;
pub const ScalarData = @import("layout.zig").ScalarData;
pub const Closure = @import("layout.zig").Closure;
// Unified struct types (records and tuples are both structs at the layout level)
pub const StructField = @import("layout.zig").StructField;
pub const StructLayout = @import("layout.zig").StructLayout;
pub const StructIdx = @import("layout.zig").StructIdx;
pub const StructData = @import("layout.zig").StructData;
// Backwards-compat aliases
pub const RecordField = @import("layout.zig").RecordField;
pub const RecordLayout = @import("layout.zig").RecordLayout;
pub const RecordIdx = @import("layout.zig").RecordIdx;
pub const RecordData = @import("layout.zig").RecordData;
pub const TupleField = @import("layout.zig").TupleField;
pub const TupleFieldLayout = @import("layout.zig").TupleFieldLayout;
pub const TupleLayout = @import("layout.zig").TupleLayout;
pub const TupleIdx = @import("layout.zig").TupleIdx;
pub const TupleData = @import("layout.zig").TupleData;
pub const TagUnionLayout = @import("layout.zig").TagUnionLayout;
pub const TagUnionIdx = @import("layout.zig").TagUnionIdx;
pub const TagUnionData = @import("layout.zig").TagUnionData;
pub const VariantIndex = @import("layout.zig").VariantIndex;
pub const max_tag_union_variants = @import("layout.zig").max_tag_union_variants;
pub const TagUnionVariant = @import("layout.zig").TagUnionVariant;
pub const ClosureLayout = @import("layout.zig").ClosureLayout;
pub const RocAlignment = @import("layout.zig").RocAlignment;
pub const SortKey = @import("layout.zig").SortKey;
pub const WidthValues = @import("layout.zig").WidthValues;
pub const SizeAlign = @import("layout.zig").SizeAlign;

// Re-export Info types
pub const ListInfo = @import("layout.zig").ListInfo;
pub const BoxInfo = @import("layout.zig").BoxInfo;
pub const StructInfo = @import("layout.zig").StructInfo;
// Backwards-compat aliases
pub const RecordInfo = @import("layout.zig").RecordInfo;
pub const TupleInfo = @import("layout.zig").TupleInfo;
pub const TagUnionInfo = @import("layout.zig").TagUnionInfo;
pub const ScalarInfo = @import("layout.zig").ScalarInfo;

// Per-target C-ABI parameter/return classification.
pub const abi = @import("abi/mod.zig");
pub const erased_call_abi = @import("erased_call_abi.zig");
/// Digest of the binary contract a platform entrypoint shares with its host.
pub const host_boundary_digest = @import("host_boundary_digest.zig");

// The std-only shape arithmetic (alignment classes, struct and tag union
// measuring) the layout store and the Boxy runtime share.
pub const shape = @import("layout_shape");

// Record field ordering used by the layout store when committing record
// layouts. `roc glue` consumes the committed order rather than reordering
// fields itself, so both describe the same memory layout.
pub const field_order = shape.field_order;

// The byte layout of an entrypoint's argument buffer, shared by the code that
// writes it and the code that reads it.
pub const entrypoint_args = @import("entrypoint_args.zig");

// Re-export store functionality
pub const Store = @import("store.zig").Store;
pub const Graph = @import("graph.zig").Graph;
pub const GraphNode = @import("graph.zig").Node;
pub const GraphNodeId = @import("graph.zig").NodeId;
/// Recursive-graph digest settled for a committed layout graph node.
pub const GraphDigest = @import("graph.zig").Digest;
pub const GraphRef = @import("graph.zig").Ref;
/// Input edge into a layout graph node.
pub const GraphInput = GraphRef;
pub const GraphField = @import("graph.zig").Field;
pub const GraphFieldSpan = @import("graph.zig").FieldSpan;
pub const GraphRefSpan = @import("graph.zig").RefSpan;
/// Span of input edges into layout graph nodes.
pub const GraphInputSpan = GraphRefSpan;
pub const RcOp = @import("rc_helper.zig").RcOp;
pub const RcHelperKey = @import("rc_helper.zig").HelperKey;
/// Identifier for an ARC helper plan.
pub const RcHelper = RcHelperKey;
pub const RcHelperPlan = @import("rc_helper.zig").Plan;
pub const RcStructPlan = @import("rc_helper.zig").StructPlan;
pub const RcTagUnionPlan = @import("rc_helper.zig").TagUnionPlan;
pub const RcListPlan = @import("rc_helper.zig").ListPlan;
pub const RcBoxPlan = @import("rc_helper.zig").BoxPlan;
/// RC plan for the queued teardown of a list on a cycle of its type.
pub const RcQueuedListPlan = @import("rc_helper.zig").QueuedListPlan;
/// RC plan for the queued teardown of a box on a cycle of its type.
pub const RcQueuedBoxPlan = @import("rc_helper.zig").QueuedBoxPlan;
pub const RcFieldPlan = @import("rc_helper.zig").FieldPlan;
pub const RcIncrefFn = @import("rc_helper.zig").RcIncrefFn;
pub const RcDecrefFn = @import("rc_helper.zig").RcDecrefFn;
pub const RcFreeFn = @import("rc_helper.zig").RcFreeFn;

/// Convert a committed layout id into a graph input.
pub fn committedGraphInput(idx: Idx) GraphInput {
    return .{ .canonical = idx };
}

/// Return the committed layout id for a graph input when it already has one.
pub fn graphInputCommitted(input: GraphInput) ?Idx {
    return switch (input) {
        .canonical => |idx| idx,
        .local => null,
    };
}

/// Convert a local graph node id into a graph input.
pub fn localGraphInput(node: GraphNodeId) GraphInput {
    return .{ .local = node };
}

/// Return the local graph node id for a graph input when it has one.
pub fn graphInputLocal(input: GraphInput) ?GraphNodeId {
    return switch (input) {
        .canonical => null,
        .local => |node| node,
    };
}

test "layout tests" {
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(@import("layout.zig"));
    std.testing.refAllDecls(@import("graph.zig"));
    std.testing.refAllDecls(@import("rc_helper.zig"));
    std.testing.refAllDecls(@import("capture_slots.zig"));
    std.testing.refAllDecls(@import("digest.zig"));
    std.testing.refAllDecls(@import("erased_call_abi.zig"));
    std.testing.refAllDecls(@import("host_boundary_digest.zig"));
    std.testing.refAllDecls(@import("store.zig"));
    std.testing.refAllDecls(@import("entrypoint_args.zig"));
    std.testing.refAllDecls(@import("abi/mod.zig"));
    std.testing.refAllDecls(@import("abi/aarch64.zig"));
    std.testing.refAllDecls(@import("abi/x86_64.zig"));
    std.testing.refAllDecls(@import("abi/wasm.zig"));
    std.testing.refAllDecls(@import("abi/call.zig"));
}
