//! Statement-only LIR module.

const std = @import("std");
const core = @import("lir_core");
const builtins = @import("builtins");

/// Core statement-only LIR type definitions.
pub const LIR = core.LIR;
/// Resolved source location recorded in LIR side tables.
pub const SourceLoc = @import("base").SourceLoc;
/// Flat storage for statement-only LIR nodes and spans.
pub const LirStore = core.LirStore;
/// LIR-owned root metadata.
pub const RootMetadata = core.RootMetadata;
/// Hosted ABI metadata carried by LIR proc specs.
pub const Hosted = core.Hosted;
/// LIR program result shared by post-check lowering and consumers.
pub const Program = core.Program;
/// Operand and ownership facts of `dyn` statements.
pub const DynOps = core.DynOps;
/// Public checked-module-to-LIR lowering entrypoint.
pub const CheckedPipeline = @import("checked_pipeline.zig");
/// One module's closed exports lowered as a program of their own.
/// Direct boxed update wrapper rewrite before ARC.
pub const BoxReuse = @import("box_reuse.zig");
/// Internal aggregate return-slot variants before ARC.
pub const ReturnSlot = @import("return_slot.zig");
/// Internal append-into-string variants before ARC.
pub const StrAppend = @import("str_append.zig");
/// 128-bit division by constants and Dec multiplication by literals lowered
/// to multiplies and shifts before ARC.
pub const ConstantOperands = @import("constant_operands.zig");
/// The multiply-and-shift plan for dividing by a constant.
pub const DivisionByConstant = @import("division_by_constant.zig");
/// Shared proc-body cloning and rewrite-soundness helpers before ARC.
pub const BodyClone = @import("body_clone.zig");
/// Exact procedure-local stack lifetimes, shared by the native and LLVM
/// backends.
pub const StackPlan = @import("StackPlan.zig");
pub const DynMetadata = @import("DynMetadata.zig");
pub const LocalWrites = @import("LocalWrites.zig");
/// Struct-typed join parameters split into per-field parameters before ARC.
pub const PruneJoinParams = @import("prune_join_params.zig");
pub const PruneProcParams = @import("prune_proc_params.zig");
pub const StableSignatures = @import("stable_signatures.zig");
/// Substitutes procedures that only arrange their arguments in their result.
pub const InlineBuilders = @import("inline_builders.zig");
pub const ScalarizeJoins = @import("scalarize_joins.zig");
pub const TagCaseFusion = @import("tag_case_fusion.zig");
pub const KnownTagJump = @import("known_tag_jump.zig");
pub const LoopAppendPromote = @import("loop_append_promote.zig");
/// Keeps proven `list_owned_unique` answers from reaching whole-allocation ops.
pub const OwnedQueryGate = @import("owned_query_gate.zig");
/// Always-safe check elision from proven unsigned value-range facts.
pub const RangeProve = @import("range_prove.zig");
pub const BranchExpectation = @import("branch_expectation.zig");
/// Switch branch pruning from explicit possible-tag analysis.
pub const TagReachability = @import("tag_reachability.zig");
/// Pre-ARC scoped GVN, beta-reduction, switch folding, and dead-code cleanup.
pub const ScopedGvn = @import("scoped_gvn.zig");
/// Pre-ARC forwarding of refcounted aliases, in every mode.
pub const ForwardAliases = @import("forward_aliases.zig");
/// Exact bottom-up `PureTotal` procedure summary before ARC.
pub const PureTotal = @import("pure_total.zig");
/// Whole-program summary of the procedures that can reach the host.
pub const HostReach = @import("host_reach.zig");
/// Exact single-arm `PureTotal` sinking before ARC.
pub const SinkPure = @import("sink_pure.zig");
pub const UnreadStores = @import("unread_stores.zig");
/// Demand-driven proc compaction before ARC and backend emission.
pub const LiteralBackings = @import("literal_backings.zig");
pub const ReachableProcs = @import("reachable_procs.zig");
/// ARC borrow inference and RC statement insertion over explicit LIR.
pub const Arc = @import("arc.zig");
/// Tail recursion modulo constructor + plain tail-call elimination.
pub const Trmc = @import("trmc.zig");
/// Producer-owned self-tail continuation proofs for LIR construction.
pub const TailCallBuilder = core.TailCallBuilder;
/// Compact textual LIR dumps for golden tests and debug flags.
pub const DebugPrint = @import("debug_print.zig");
/// Checked integer arithmetic metadata shared by LIR producers and consumers.
pub const CheckedArithmetic = core.CheckedArithmetic;
/// Exact predicate/result peephole shared by direct backends.
pub const OverflowFusion = @import("overflow_fusion.zig");
/// ARC-stage per-proc ownership signatures.
pub const ArcSig = @import("arc_sig.zig");
/// ARC borrow-inference solver over ownership-neutral LIR.
pub const ArcSolve = @import("arc_solve.zig");
/// Debug borrow certifier for ARC-complete LIR.
pub const ArcCertify = @import("arc_certify.zig");
/// The ownership unit an owned erased call transfers.
pub const ErasedOwner = @import("erased_owner.zig");
/// Field takes from dying aggregates, solved between ARC borrow inference
/// and RC statement emission.
pub const ArcDismantle = @import("arc_dismantle.zig");
/// The ownership slots each borrowed struct parameter's body may read.
pub const ArcReadSlots = @import("arc_read_slots.zig");
/// Shared-memory ARC-inserted LIR image for interpreter-shim execution.
pub const LirImage = @import("lir_image.zig");

test "LIR image tests" {
    @import("std").testing.refAllDecls(LirImage);
}

pub const ImmortalLocals = @import("immortal_locals.zig");
/// Decides where erased calls left pending by a tail call are run.
pub const TailDrive = @import("tail_drive.zig");
/// Function values built in their caller's frame.
pub const FrameCallables = @import("frame_callables.zig");
/// Final immutable failure-image guards and explicit completion.
pub const ComptimeValueGuards = @import("comptime_value_guards.zig");

/// Symbol identifiers used throughout statement-only LIR.
pub const Symbol = LIR.Symbol;
/// Content identity carried by every procedure spec; names the procedure symbol.
pub const ProcIdentity = LIR.ProcIdentity;
/// Explicit local metadata used throughout statement-only LIR.
pub const Local = LIR.Local;
/// Identifier of one LIR local.
pub const LocalId = LIR.LocalId;
/// Span into flat local-id storage.
pub const LocalSpan = LIR.LocalSpan;
/// Identifier for LIR join points.
pub const JoinPointId = LIR.JoinPointId;
/// Literal RHS values assignable in statement-only LIR.
pub const LiteralValue = LIR.LiteralValue;
/// Identifier for a materialized readonly static-data value.
pub const StaticDataId = LIR.StaticDataId;
/// Platform-hosted proc metadata.
pub const HostedProc = LIR.HostedProc;
/// Ref-producing operations lowerable by `assign_ref`.
pub const RefOp = LIR.RefOp;
/// Canonical statement/control-flow node.
pub const CFStmt = LIR.CFStmt;
/// Identifier of a stored `CFStmt`.
pub const CFStmtId = LIR.CFStmtId;
/// One explicit switch branch.
pub const CFSwitchBranch = LIR.CFSwitchBranch;
/// Span into flat switch-branch storage.
pub const CFSwitchBranchSpan = LIR.CFSwitchBranchSpan;
/// Stored proc specification rooted at a statement body.
pub const LirProcSpec = LIR.LirProcSpec;
/// Explicit proc-level native stack probing contract.
pub const StackProbe = LIR.StackProbe;
/// Native stack probe page-size threshold used by LIR producers/consumers.
pub const stack_probe_page_size = LIR.stack_probe_page_size;
/// Identifier of a stored proc specification.
pub const LirProcSpecId = LIR.LirProcSpecId;
/// Builtin low-level operation identifier reused from `base`.
pub const LowLevel = LIR.LowLevel;

/// Domain category byte mixed into a builtin Hasher for a `hasher_write_*`
/// low-level op. This is the single source of truth shared by the interpreter
/// and every backend, so their hashes stay identical. The mapping is total over
/// the hashing ops (bool, the fixed-width ints, f32, f64, Dec, bytes, and str);
/// callers only pass `hasher_write_*` ops.
pub fn hasherDomain(op: LowLevel) builtins.hash.HasherDomain {
    if (op == .hasher_write_bool) return .bool;
    if (op == .hasher_write_u8) return .u8;
    if (op == .hasher_write_u16) return .u16;
    if (op == .hasher_write_u32) return .u32;
    if (op == .hasher_write_u64) return .u64;
    if (op == .hasher_write_u128) return .u128;
    if (op == .hasher_write_i8) return .i8;
    if (op == .hasher_write_i16) return .i16;
    if (op == .hasher_write_i32) return .i32;
    if (op == .hasher_write_i64) return .i64;
    if (op == .hasher_write_i128) return .i128;
    if (op == .hasher_write_f32) return .f32;
    if (op == .hasher_write_f64) return .f64;
    if (op == .hasher_write_dec) return .dec;
    if (op == .hasher_write_bytes) return .bytes;
    if (op == .hasher_write_str) return .str;
    @import("base").invariant("LIR invariant violated: hasherDomain expects a hasher_write op, got {s}", .{@tagName(op)});
}

/// Byte width of the scalar handed to `hasher_write_u64` for a fixed-width
/// `hasher_write_*` op. Defined for the 1/2/4/8-byte scalar ops, including f32
/// and f64; the u128, Dec, bytes, and str ops travel their own wider paths and
/// never call this.
pub fn hasherU64Width(op: LowLevel) u8 {
    if (op == .hasher_write_bool or op == .hasher_write_u8 or op == .hasher_write_i8) return 1;
    if (op == .hasher_write_u16 or op == .hasher_write_i16) return 2;
    if (op == .hasher_write_u32 or op == .hasher_write_i32 or op == .hasher_write_f32) return 4;
    if (op == .hasher_write_u64 or op == .hasher_write_i64 or op == .hasher_write_f64) return 8;
    @import("base").invariant("LIR invariant violated: hasherU64Width expects a 1/2/4/8-byte hasher_write op, got {s}", .{@tagName(op)});
}

test "lir tests" {
    _ = @import("proc_passes_test.zig");
    _ = @import("arc_parallel_test.zig");
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(LIR);
    std.testing.refAllDecls(LirStore);
    std.testing.refAllDecls(RootMetadata);
    std.testing.refAllDecls(Hosted);
    std.testing.refAllDecls(Program);
    std.testing.refAllDecls(ReachableProcs);
    std.testing.refAllDecls(CheckedPipeline);
    std.testing.refAllDecls(BoxReuse);
    std.testing.refAllDecls(ReturnSlot);
    std.testing.refAllDecls(StrAppend);
    std.testing.refAllDecls(ConstantOperands);
    std.testing.refAllDecls(DivisionByConstant);
    std.testing.refAllDecls(BodyClone);
    std.testing.refAllDecls(StackPlan);
    std.testing.refAllDecls(DynMetadata);
    std.testing.refAllDecls(PruneJoinParams);
    std.testing.refAllDecls(PruneProcParams);
    std.testing.refAllDecls(StableSignatures);
    std.testing.refAllDecls(InlineBuilders);
    std.testing.refAllDecls(ScalarizeJoins);
    std.testing.refAllDecls(ComptimeValueGuards);
    std.testing.refAllDecls(RangeProve);
    std.testing.refAllDecls(TagReachability);
    std.testing.refAllDecls(ScopedGvn);
    std.testing.refAllDecls(ForwardAliases);
    std.testing.refAllDecls(PureTotal);
    std.testing.refAllDecls(HostReach);
    std.testing.refAllDecls(SinkPure);
    std.testing.refAllDecls(UnreadStores);
    std.testing.refAllDecls(@import("outcome_rereads.zig"));
    std.testing.refAllDecls(@import("param_records.zig"));
    std.testing.refAllDecls(@import("decided_returns.zig"));
    std.testing.refAllDecls(@import("own_reads.zig"));
    std.testing.refAllDecls(@import("own_exits.zig"));
    std.testing.refAllDecls(@import("place_uses.zig"));
    std.testing.refAllDecls(@import("early_part_reads.zig"));
    std.testing.refAllDecls(@import("result_walk.zig"));
    std.testing.refAllDecls(CheckedArithmetic);
    std.testing.refAllDecls(OverflowFusion);
    std.testing.refAllDecls(Arc);
    std.testing.refAllDecls(ArcSig);
    std.testing.refAllDecls(ArcSolve);
    std.testing.refAllDecls(ArcCertify);
    std.testing.refAllDecls(@import("arc_liveness.zig"));
    std.testing.refAllDecls(ArcDismantle);
    std.testing.refAllDecls(ArcReadSlots);
    std.testing.refAllDecls(OwnedQueryGate);
    std.testing.refAllDecls(LirImage);
    std.testing.refAllDecls(FrameCallables);
}

/// Canonical packed product data and committed-layout copy plans.
pub const PackedData = core.PackedData;
