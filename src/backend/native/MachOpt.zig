//! Target-independent virtual-register optimization passes over `MachIR`.
//!
//! Runs after `LirToMach` and before `Schedule` / `RegAlloc` / `EmitPipeline`,
//! so every native ISA (`aarch64`, `x86_64`, `riscv64`) benefits from:
//!   1. Single-def GPR & FPR copy propagation and self-move elimination.
//!   2. Constant folding, algebraic identities, power-of-two mul/udiv/urem
//!      strength reduction, and 12-bit immediate folding (`add_imm`, `sub_imm`,
//!      `*_trap_imm`, `cmp_imm`, `*_imm` shifts).
//!   3. Compare-and-branch fusion (`cmp`/`cmp_imm`/`fcmp` + optional `bool_not` +
//!      `branch_nz` -> `branch_cmp`/`branch_cmp_imm`/`branch_fcmp`, plus constant-branch folding).
//!   4. Branchless diamond if-conversion (`branch_cmp`/`branch_cmp_imm` over two
//!      pure single-assign GPR arms -> `select`/`select_imm`).
//!   5. Jump-only block threading and backward pure dead-instruction elimination (DCE).

const std = @import("std");
const MachIR = @import("MachIR.zig");
const Schedule = @import("Schedule.zig");
const Allocator = std.mem.Allocator;

/// Run all target-independent `MachIR` optimization passes in-place on `func`.
pub fn optimize(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    if (func.blocks.items.len == 0) return;

    const vreg_count: usize = func.vreg_count;
    if (vreg_count == 0) {
        threadJumps(func);
        return;
    }

    const def_count = try allocator.alloc(u32, vreg_count);
    defer allocator.free(def_count);
    const const_val = try allocator.alloc(?i64, vreg_count);
    defer allocator.free(const_val);
    const copy_src = try allocator.alloc(?MachIR.VReg, vreg_count);
    defer allocator.free(copy_src);

    // Stage 1: Exact single-def inventory (including function parameters).
    try analyzeSingleDefs(allocator, func, def_count, const_val, copy_src);

    // Stage 1.5: Intra-block stack-slot store-to-load forwarding (local struct/tag SROA).
    try forwardLocalStackSlots(allocator, func, def_count);

    // Refresh single-def facts after forwarding may have created new `mov`/`fmov` copies.
    try analyzeSingleDefs(allocator, func, def_count, const_val, copy_src);

    // Stage 2: Copy propagation, algebraic/constant/pow2 folding, and immediate folding.
    try foldAndPropagate(allocator, func, def_count, const_val, copy_src);

    // Stage 2.25: Intra-block pure CSE (Z3 #260) & pure LICM (Z3 #261).
    try hoistLoopInvariants(allocator, func);
    {
        const vc_cse: usize = func.vreg_count;
        const dc_cse = try allocator.alloc(u32, vc_cse);
        defer allocator.free(dc_cse);
        const cv_cse = try allocator.alloc(?i64, vc_cse);
        defer allocator.free(cv_cse);
        const cs_cse = try allocator.alloc(?MachIR.VReg, vc_cse);
        defer allocator.free(cs_cse);
        try analyzeSingleDefs(allocator, func, dc_cse, cv_cse, cs_cse);
        if (eliminateLocalCse(func, dc_cse)) {
            try analyzeSingleDefs(allocator, func, dc_cse, cv_cse, cs_cse);
            try foldAndPropagate(allocator, func, dc_cse, cv_cse, cs_cse);
        }
    }

    // Refresh single-def facts (note: `foldAndPropagate` may have allocated helper const VRegs).
    const new_vreg_count: usize = func.vreg_count;
    const def_count2 = try allocator.alloc(u32, new_vreg_count);
    defer allocator.free(def_count2);
    const const_val2 = try allocator.alloc(?i64, new_vreg_count);
    defer allocator.free(const_val2);
    const copy_src2 = try allocator.alloc(?MachIR.VReg, new_vreg_count);
    defer allocator.free(copy_src2);
    try analyzeSingleDefs(allocator, func, def_count2, const_val2, copy_src2);

    // Stage 2.5: Fuse rotates (`ror_imm`), 32-bit `add_wrap32`, integer `madd`/`msub`,
    //            shifted add/sub, and direct stack-slot (`load_stack`/`store_stack`) / indexed addressing.
    try fuseIdiomsAndAddressing(allocator, func, def_count2);
    try forwardAndCleanStackSlots(allocator, func);
    try eliminateDeadPureInsts(allocator, func);

    // Stage 2.6: Non-escaping stack-slot word SROA (Z3 #272) -> promote non-escaping
    //            RocList/RocStr/struct stack words into pure virtual registers, then
    //            canonicalize trap branches into `cmp_trap` & merge linear blocks (Z3 #279),
    //            clean redundant stack ops (Z3 #278), hoist loop-invariant `load_stack`,
    //            and re-fuse any newly exposed idioms.
    try pruneUnreachableBlocks(allocator, func);
    _ = try promoteNonEscapingStackSlots(allocator, func);
    {
        const vc3: usize = func.vreg_count;
        const dc3 = try allocator.alloc(u32, vc3);
        defer allocator.free(dc3);
        const cv3 = try allocator.alloc(?i64, vc3);
        defer allocator.free(cv3);
        const cs3 = try allocator.alloc(?MachIR.VReg, vc3);
        defer allocator.free(cs3);
        try analyzeSingleDefs(allocator, func, dc3, cv3, cs3);
        try foldAndPropagate(allocator, func, dc3, cv3, cs3);
        fuseCompareBranches(func, cv3);
        try canonicalizeTrapBranchesAndMerge(allocator, func);
        try forwardAndCleanStackSlots(allocator, func);
        try eliminateDeadPureInsts(allocator, func);
        try hoistLoopInvariants(allocator, func);
        {
            const vc4: usize = func.vreg_count;
            const dc4 = try allocator.alloc(u32, vc4);
            defer allocator.free(dc4);
            const cv4 = try allocator.alloc(?i64, vc4);
            defer allocator.free(cv4);
            const cs4 = try allocator.alloc(?MachIR.VReg, vc4);
            defer allocator.free(cs4);
            try analyzeSingleDefs(allocator, func, dc4, cv4, cs4);
            try foldAndPropagate(allocator, func, dc4, cv4, cs4);
            if (eliminateLocalCse(func, dc4)) {
                try analyzeSingleDefs(allocator, func, dc4, cv4, cs4);
                try foldAndPropagate(allocator, func, dc4, cv4, cs4);
            }
            const vc5: usize = func.vreg_count;
            const dc5 = try allocator.alloc(u32, vc5);
            defer allocator.free(dc5);
            const cv5 = try allocator.alloc(?i64, vc5);
            defer allocator.free(cv5);
            const cs5 = try allocator.alloc(?MachIR.VReg, vc5);
            defer allocator.free(cs5);
            try analyzeSingleDefs(allocator, func, dc5, cv5, cs5);
            try fuseIdiomsAndAddressing(allocator, func, dc5);
            try forwardAndCleanStackSlots(allocator, func);
        }
    }

    // Refresh single-def facts before compare-branch fusion and diamond if-conversion.
    {
        const final_vc: usize = func.vreg_count;
        const def_count_f = try allocator.alloc(u32, final_vc);
        defer allocator.free(def_count_f);
        const const_val_f = try allocator.alloc(?i64, final_vc);
        defer allocator.free(const_val_f);
        const copy_src_f = try allocator.alloc(?MachIR.VReg, final_vc);
        defer allocator.free(copy_src_f);
        try analyzeSingleDefs(allocator, func, def_count_f, const_val_f, copy_src_f);

        // Stage 3: Fuse `cmp`/`cmp_imm`/`fcmp`/`bit_and_imm` (+ optional `bool_not`) into fused branch terminators.
        fuseCompareBranches(func, const_val_f);
        threadConstBranchJumps(func);
        try eliminateNonNegFloatChecks(allocator, func);
        try canonicalizeTrapBranchesAndMerge(allocator, func);
        threadJumps(func);
        try eliminateDeadPureInsts(allocator, func);
        try coalesceDeadTempMoves(allocator, func);
        try foldRangeChecks(allocator, func);
        threadJumps(func);

        // Stage 4: Convert pure 2-arm scalar, indexed-load, 1-arm cond-inc/assign, and guarded-trap diamonds (Z3 #276, #282, #298, #304).
        const final_vc2: usize = func.vreg_count;
        const dc_if = try allocator.alloc(u32, final_vc2);
        defer allocator.free(dc_if);
        const cv_if = try allocator.alloc(?i64, final_vc2);
        defer allocator.free(cv_if);
        const cs_if = try allocator.alloc(?MachIR.VReg, final_vc2);
        defer allocator.free(cs_if);
        try analyzeSingleDefs(allocator, func, dc_if, cv_if, cs_if);
        try ifConvertDiamonds(allocator, func, dc_if, cv_if);
    }

    // Merge newly linearized blocks created by diamond if-conversion (e.g. 1-arm cond-inc into single loop block).
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    try forwardAndCleanStackSlots(allocator, func);
    try threadStackConstBranches(allocator, func);
    try propagateLocalCopies(allocator, func);
    try eliminateDominatedBoundsChecks(allocator, func);
    try canonicalizeTrapBranchesAndMerge(allocator, func);

    // Hoist any newly if-converted loop-invariant `select`/`const_i64` (e.g. sort base pointer)
    // and newly stack-cleaned `load_stack`s before loop rotation, then deduplicate hoisted constants.
    try hoistLoopInvariants(allocator, func);
    {
        const vc_post: usize = func.vreg_count;
        const dc_post = try allocator.alloc(u32, vc_post);
        defer allocator.free(dc_post);
        const cv_post = try allocator.alloc(?i64, vc_post);
        defer allocator.free(cv_post);
        const cs_post = try allocator.alloc(?MachIR.VReg, vc_post);
        defer allocator.free(cs_post);
        try analyzeSingleDefs(allocator, func, dc_post, cv_post, cs_post);
        if (eliminateLocalCse(func, dc_post)) {
            try analyzeSingleDefs(allocator, func, dc_post, cv_post, cs_post);
        }
        try foldAndPropagate(allocator, func, dc_post, cv_post, cs_post);
        fuseCompareBranches(func, cv_post);
    }

    // Stage 5: Eliminate dead `cmp`s BEFORE loop rotation so empty-header while loops rotate (Z3 #275),
    //          promote loop-local stack slots (Z3 #294/#301), collapse cross-block round-trip self-copies
    //          (Z3 #304/#307), hoist multi-block bounds checks (Z3 #285/#292/#297/#312) & div-zero checks (Z3 #295),
    //          fold range checks & 2-pass if-convert nested diamonds (Z3 #305/#306), unroll simple counted loops
    //          2x/4x (Z3 #302/#313), sink cold sibling loads, thread jumps, and clean up dead pure insts.
    threadJumps(func);
    try eliminateDeadPureInsts(allocator, func);
    try rotateLoops(allocator, func);
    fuseCompareBranches(func, &.{});
    threadConstBranchJumps(func);
    threadJumps(func);
    try duplicateTinyLoopLatches(allocator, func);
    threadJumps(func);
    try pruneUnreachableBlocks(allocator, func);
    try promoteLoopLocalStackSlots(allocator, func);
    try forwardAndCleanStackSlots(allocator, func);
    try propagateLocalCopies(allocator, func);
    try eliminateDeadPureInsts(allocator, func);
    try coalesceDeadTempMoves(allocator, func);
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    try hoistLoopInvariants(allocator, func);
    {
        const vc_licm: usize = func.vreg_count;
        const dc_licm = try allocator.alloc(u32, vc_licm);
        defer allocator.free(dc_licm);
        const cv_licm = try allocator.alloc(?i64, vc_licm);
        defer allocator.free(cv_licm);
        const cs_licm = try allocator.alloc(?MachIR.VReg, vc_licm);
        defer allocator.free(cs_licm);
        try analyzeSingleDefs(allocator, func, dc_licm, cv_licm, cs_licm);
        if (eliminateLocalCse(func, dc_licm)) {
            try analyzeSingleDefs(allocator, func, dc_licm, cv_licm, cs_licm);
            try foldAndPropagate(allocator, func, dc_licm, cv_licm, cs_licm);
        }
    }
    try hoistLoopBoundsChecks(allocator, func);
    try eliminateDominatedBoundsChecks(allocator, func);
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    {
        const vc_hb: usize = func.vreg_count;
        const dc_hb = try allocator.alloc(u32, vc_hb);
        defer allocator.free(dc_hb);
        const cv_hb = try allocator.alloc(?i64, vc_hb);
        defer allocator.free(cv_hb);
        const cs_hb = try allocator.alloc(?MachIR.VReg, vc_hb);
        defer allocator.free(cs_hb);
        try analyzeSingleDefs(allocator, func, dc_hb, cv_hb, cs_hb);
        if (eliminateLocalCse(func, dc_hb)) {
            try analyzeSingleDefs(allocator, func, dc_hb, cv_hb, cs_hb);
            try foldAndPropagate(allocator, func, dc_hb, cv_hb, cs_hb);
        }
    }
    try hoistLoopBoundsChecks(allocator, func);
    try hoistLoopDivZeroChecks(allocator, func);
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    try threadStackConstBranches(allocator, func);
    try forwardAndCleanStackSlots(allocator, func);
    try propagateLocalCopies(allocator, func);
    try eliminateDominatedBoundsChecks(allocator, func);
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    try coalesceDeadTempMoves(allocator, func);
    try foldRangeChecks(allocator, func);
    threadJumps(func);
    // 2 passes of late `ifConvertDiamonds` convert nested diamonds (e.g. `sort_100k` `if x5 { if x14 { 0 } else { x3 } } else { 1 }`).
    for (0..2) |_| {
        const vc_late: usize = func.vreg_count;
        const dc_late = try allocator.alloc(u32, vc_late);
        defer allocator.free(dc_late);
        const cv_late = try allocator.alloc(?i64, vc_late);
        defer allocator.free(cv_late);
        const cs_late = try allocator.alloc(?MachIR.VReg, vc_late);
        defer allocator.free(cs_late);
        try analyzeSingleDefs(allocator, func, dc_late, cv_late, cs_late);
        try ifConvertDiamonds(allocator, func, dc_late, cv_late);
        try canonicalizeTrapBranchesAndMerge(allocator, func);
    }
    try eliminateDominatedBoundsChecks(allocator, func);
    try factorSha256Maj(allocator, func);
    try eliminateRedundantMergeLoads(allocator, func);
    try hoistLoopInvariants(allocator, func);
    for (0..2) |_| {
        const vc_late2: usize = func.vreg_count;
        const dc_late2 = try allocator.alloc(u32, vc_late2);
        defer allocator.free(dc_late2);
        const cv_late2 = try allocator.alloc(?i64, vc_late2);
        defer allocator.free(cv_late2);
        const cs_late2 = try allocator.alloc(?MachIR.VReg, vc_late2);
        defer allocator.free(cs_late2);
        try analyzeSingleDefs(allocator, func, dc_late2, cv_late2, cs_late2);
        if (eliminateLocalCse(func, dc_late2)) {
            try analyzeSingleDefs(allocator, func, dc_late2, cv_late2, cs_late2);
        }
        try foldAndPropagate(allocator, func, dc_late2, cv_late2, cs_late2);
        fuseCompareBranches(func, cv_late2);
        threadConstBranchJumps(func);
        threadJumps(func);
    }
    try forwardAndCleanStackSlots(allocator, func);
    for (0..2) |_| {
        const vc_late3: usize = func.vreg_count;
        const dc_late3 = try allocator.alloc(u32, vc_late3);
        defer allocator.free(dc_late3);
        const cv_late3 = try allocator.alloc(?i64, vc_late3);
        defer allocator.free(cv_late3);
        const cs_late3 = try allocator.alloc(?MachIR.VReg, vc_late3);
        defer allocator.free(cs_late3);
        try analyzeSingleDefs(allocator, func, dc_late3, cv_late3, cs_late3);
        try foldAndPropagate(allocator, func, dc_late3, cv_late3, cs_late3);
        fuseCompareBranches(func, cv_late3);
        threadConstBranchJumps(func);
        threadJumps(func);
    }
    try eliminateDeadPureInsts(allocator, func);
    try eliminateLoopCopyCycles(allocator, func);
    try hoistGuardedHeapLoopBounds(allocator, func);
    try eliminateDominatedBoundsChecks(allocator, func);
    for (0..2) |_| {
        const vc_late4: usize = func.vreg_count;
        const dc_late4 = try allocator.alloc(u32, vc_late4);
        defer allocator.free(dc_late4);
        const cv_late4 = try allocator.alloc(?i64, vc_late4);
        defer allocator.free(cv_late4);
        const cs_late4 = try allocator.alloc(?MachIR.VReg, vc_late4);
        defer allocator.free(cs_late4);
        try analyzeSingleDefs(allocator, func, dc_late4, cv_late4, cs_late4);
        try foldAndPropagate(allocator, func, dc_late4, cv_late4, cs_late4);
        fuseCompareBranches(func, cv_late4);
        threadConstBranchJumps(func);
        threadJumps(func);
    }
    try eliminateDeadPureInsts(allocator, func);
    try pruneUnreachableBlocks(allocator, func);
    try foldKnownStackAddrAccesses(allocator, func);
    if (try promoteNonEscapingStackSlots(allocator, func)) {
        try forwardAndCleanStackSlots(allocator, func);
        for (0..2) |_| {
            const vc_late5: usize = func.vreg_count;
            const dc_late5 = try allocator.alloc(u32, vc_late5);
            defer allocator.free(dc_late5);
            const cv_late5 = try allocator.alloc(?i64, vc_late5);
            defer allocator.free(cv_late5);
            const cs_late5 = try allocator.alloc(?MachIR.VReg, vc_late5);
            defer allocator.free(cs_late5);
            try analyzeSingleDefs(allocator, func, dc_late5, cv_late5, cs_late5);
            try foldAndPropagate(allocator, func, dc_late5, cv_late5, cs_late5);
            fuseCompareBranches(func, cv_late5);
            threadConstBranchJumps(func);
            threadJumps(func);
        }
        try eliminateLoopCopyCycles(allocator, func);
        try canonicalizeTrapBranchesAndMerge(allocator, func);
        try eliminateDominatedBoundsChecks(allocator, func);
        try eliminateDeadPureInsts(allocator, func);
    } else {
        try forwardAndCleanStackSlots(allocator, func);
        try eliminateLoopCopyCycles(allocator, func);
        try canonicalizeTrapBranchesAndMerge(allocator, func);
        try eliminateDominatedBoundsChecks(allocator, func);
        try eliminateDeadPureInsts(allocator, func);
    }
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    try duplicateTinyLoopLatches(allocator, func);
    threadJumps(func);
    try hoistLoopInvariants(allocator, func);
    try strengthReduceStride24Loops(allocator, func);
    try eliminateAddShlCse(allocator, func);
    try foldVectorBaseOffsets(allocator, func);
    try propagateLocalCopies(allocator, func);
    try coalesceDeadTempMoves(allocator, func);
    try eliminateDeadPureInsts(allocator, func);
    try unrollSmallNestedLoops(allocator, func);
    try unrollSimpleCountedLoops(allocator, func);
    try canonicalizeTrapBranchesAndMerge(allocator, func);
    try forwardDisjointConstantOffsets(allocator, func);
    try propagateLocalCopies(allocator, func);
    try eliminateDeadPureInsts(allocator, func);
    try slpVectorizeF64Pairs(allocator, func);
    try propagateLocalCopies(allocator, func);
    try eliminateDeadPureInsts(allocator, func);
    try hoistLoopInvariants(allocator, func);
    try coalesceDeadTempMoves(allocator, func);
    try eliminateRedundantMergeLoads(allocator, func);
    try forwardSelectedMergeLoads(allocator, func);
    try forwardLoopCarriedIndexedLoads(allocator, func);
    try propagateLocalCopies(allocator, func);
    try eliminateDeadPureInsts(allocator, func);
    try sinkLoadsIntoUniqueSucc(allocator, func);
    try tailDuplicateJumpTableHeaders(allocator, func);
    try propagateLocalCopies(allocator, func);
    try coalesceDeadTempMoves(allocator, func);
    fuseCompareBranches(func, &.{});
    threadConstBranchJumps(func);
    threadJumps(func);
    try eliminateDeadPureInsts(allocator, func);
    try pruneUnreachableBlocks(allocator, func);
    try colorLocalStackSlots(allocator, func);
}

fn pruneUnreachableBlocks(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    if (n <= 1) return;
    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);
    if (sched.block_order.len == n) return;
    const reachable = try allocator.alloc(bool, n);
    defer allocator.free(reachable);
    @memset(reachable, false);
    for (sched.block_order) |bid| {
        reachable[bid.index()] = true;
    }
    for (func.blocks.items, 0..) |*blk, bi| {
        if (!reachable[bi]) {
            blk.insts.clearRetainingCapacity();
            blk.term = .{ .trap = 0 };
        }
    }
}

fn analyzeSingleDefs(
    allocator: Allocator,
    func: *const MachIR.Func,
    def_count: []u32,
    const_val: []?i64,
    copy_src: []?MachIR.VReg,
) Allocator.Error!void {
    @memset(def_count, 0);
    @memset(const_val, null);
    @memset(copy_src, null);

    const n = func.blocks.items.len;
    const vc = def_count.len;
    if (n == 0 or vc == 0) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    // Exact cycle-freedom check on reachable blocks (handles even irreducible CFGs conservatively).
    const rpo_pos = try allocator.alloc(u32, n);
    defer allocator.free(rpo_pos);
    const no_pos: u32 = std.math.maxInt(u32);
    @memset(rpo_pos, no_pos);
    for (sched.block_order, 0..) |bid, oi| {
        rpo_pos[bid.index()] = @intCast(oi);
    }
    var has_irreducible = false;
    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &sbuf)) |s| {
            const si = s.index();
            if (si < n and rpo_pos[si] <= rpo_pos[bi] and !sched.isInLoop(bid, s)) {
                has_irreducible = true;
            }
        }
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                const si = s.index();
                if (si < n and rpo_pos[si] <= rpo_pos[bi] and !sched.isInLoop(bid, s)) {
                    has_irreducible = true;
                }
            }
        }
    }

    const def_blk = try allocator.alloc(u32, vc);
    defer allocator.free(def_blk);
    const def_idx = try allocator.alloc(u32, vc);
    defer allocator.free(def_idx);
    const no_blk: u32 = std.math.maxInt(u32);
    @memset(def_blk, no_blk);
    @memset(def_idx, 0);

    // Bit 31 of `def_count` temporarily records whether a single-def VReg's value is dynamically
    // immutable across the entire function invocation (param, pure constant/stack_addr, or defined
    // in a non-cyclic block that executes at most once).
    const INV_FLAG: u32 = 0x8000_0000;
    const CNT_MASK: u32 = 0x7FFF_FFFF;
    for (func.params.items) |p| {
        if (p.index() < vc) {
            const c = def_count[p.index()] & CNT_MASK;
            def_count[p.index()] = (c +| 1) | INV_FLAG;
        }
    }
    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        const blk_once = if (has_irreducible) (bi == 0) else (sched.loop_depth[bi] == 0);
        for (blk.insts.items, 0..) |inst, ii| {
            const is_inv = blk_once or inst == .const_i64 or inst == .const_f64 or inst == .const_f32 or inst == .stack_addr;
            const ops = inst.operands();
            for (ops.defSlice()) |d| {
                if (d.index() >= vc) continue;
                const prev = def_count[d.index()];
                const c = (prev & CNT_MASK) +| 1;
                const inv: u32 = if (c == 1 and is_inv) INV_FLAG else 0;
                def_count[d.index()] = (c & CNT_MASK) | inv;
                if (c == 1) {
                    def_blk[d.index()] = @intCast(bi);
                    def_idx[d.index()] = @intCast(ii);
                } else {
                    def_blk[d.index()] = no_blk;
                }
            }
        }
    }
    // Precompute reachable predecessor adjacency (CSR) and per-VReg reachable use-block lists
    // so non-cyclic (`loop_depth == 0`) AND loop-local/nested-loop single-def copies (`nbody_f64`
    // `step -> i -> j`) can be proven 100% path-safe via exact backward BFS stopping at `def_blk[dst]`.
    const pred_counts = try allocator.alloc(u32, n);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    for (sched.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &sbuf)) |s| {
            if (s.index() < n) pred_counts[s.index()] +|= 1;
        }
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                if (s.index() < n) pred_counts[s.index()] +|= 1;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (blk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                if (tb.index() < n) pred_counts[tb.index()] +|= 1;
            }
        }
    }
    const pred_off = try allocator.alloc(u32, n + 1);
    defer allocator.free(pred_off);
    var total_preds: u32 = 0;
    for (0..n) |i| {
        pred_off[i] = total_preds;
        total_preds += pred_counts[i];
    }
    pred_off[n] = total_preds;
    const pred_list = try allocator.alloc(u32, total_preds);
    defer allocator.free(pred_list);
    const pred_cur = try allocator.alloc(u32, n);
    defer allocator.free(pred_cur);
    @memcpy(pred_cur, pred_off[0..n]);
    for (sched.block_order) |bid| {
        const bi: u32 = @intCast(bid.index());
        const blk = &func.blocks.items[bi];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &sbuf)) |s| {
            const si = s.index();
            if (si < n) {
                pred_list[pred_cur[si]] = bi;
                pred_cur[si] += 1;
            }
        }
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                const si = s.index();
                if (si < n) {
                    pred_list[pred_cur[si]] = bi;
                    pred_cur[si] += 1;
                }
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (blk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                const si = tb.index();
                if (si < n) {
                    pred_list[pred_cur[si]] = bi;
                    pred_cur[si] += 1;
                }
            }
        }
    }

    // Per-VReg reachable use-block CSR (used only when checking non-INV single-def copies).
    const use_blk_cnt = try allocator.alloc(u32, vc);
    defer allocator.free(use_blk_cnt);
    @memset(use_blk_cnt, 0);
    const last_use_blk = try allocator.alloc(u32, vc);
    defer allocator.free(last_use_blk);
    @memset(last_use_blk, no_blk);
    for (sched.block_order) |bid| {
        const bi: u32 = @intCast(bid.index());
        const blk = &func.blocks.items[bi];
        for (blk.insts.items) |inst| {
            for (inst.operands().useSlice()) |u| {
                if (u != .none and u.index() < vc and last_use_blk[u.index()] != bi) {
                    last_use_blk[u.index()] = bi;
                    use_blk_cnt[u.index()] +|= 1;
                }
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            const u = t_uses[k];
            if (u != .none and u.index() < vc and last_use_blk[u.index()] != bi) {
                last_use_blk[u.index()] = bi;
                use_blk_cnt[u.index()] +|= 1;
            }
        }
    }
    const use_off = try allocator.alloc(u32, vc + 1);
    defer allocator.free(use_off);
    var total_use_blks: u32 = 0;
    for (0..vc) |i| {
        use_off[i] = total_use_blks;
        total_use_blks += use_blk_cnt[i];
    }
    use_off[vc] = total_use_blks;
    const use_blks = try allocator.alloc(u32, total_use_blks);
    defer allocator.free(use_blks);
    const use_cur = try allocator.alloc(u32, vc);
    defer allocator.free(use_cur);
    @memcpy(use_cur, use_off[0..vc]);
    @memset(last_use_blk, no_blk);
    for (sched.block_order) |bid| {
        const bi: u32 = @intCast(bid.index());
        const blk = &func.blocks.items[bi];
        for (blk.insts.items) |inst| {
            for (inst.operands().useSlice()) |u| {
                if (u != .none and u.index() < vc and last_use_blk[u.index()] != bi) {
                    last_use_blk[u.index()] = bi;
                    use_blks[use_cur[u.index()]] = bi;
                    use_cur[u.index()] += 1;
                }
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            const u = t_uses[k];
            if (u != .none and u.index() < vc and last_use_blk[u.index()] != bi) {
                last_use_blk[u.index()] = bi;
                use_blks[use_cur[u.index()]] = bi;
                use_cur[u.index()] += 1;
            }
        }
    }
    // Per-VReg reachable def-block CSR for depth-safe multi-def copy propagation (never pulls a
    // multi-def outer-loop variable into a deeper nested loop, preserving `nbody_f64` register
    // pressure while unlocking `dict_100k` Robin-Hood copy coalescing).
    const def_blk_cnt = try allocator.alloc(u32, vc);
    defer allocator.free(def_blk_cnt);
    @memset(def_blk_cnt, 0);
    const last_def_blk = try allocator.alloc(u32, vc);
    defer allocator.free(last_def_blk);
    @memset(last_def_blk, no_blk);
    for (func.params.items) |p| {
        if (p.index() < vc and last_def_blk[p.index()] != 0) {
            last_def_blk[p.index()] = 0;
            def_blk_cnt[p.index()] +|= 1;
        }
    }
    for (sched.block_order) |bid| {
        const bi: u32 = @intCast(bid.index());
        const blk = &func.blocks.items[bi];
        for (blk.insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                if (d != .none and d.index() < vc and last_def_blk[d.index()] != bi) {
                    last_def_blk[d.index()] = bi;
                    def_blk_cnt[d.index()] +|= 1;
                }
            }
        }
    }
    const def_off = try allocator.alloc(u32, vc + 1);
    defer allocator.free(def_off);
    var total_def_blks: u32 = 0;
    for (0..vc) |i| {
        def_off[i] = total_def_blks;
        total_def_blks += def_blk_cnt[i];
    }
    def_off[vc] = total_def_blks;
    const def_blks = try allocator.alloc(u32, total_def_blks);
    defer allocator.free(def_blks);
    const def_cur = try allocator.alloc(u32, vc);
    defer allocator.free(def_cur);
    @memcpy(def_cur, def_off[0..vc]);
    @memset(last_def_blk, no_blk);
    for (func.params.items) |p| {
        if (p.index() < vc and last_def_blk[p.index()] != 0) {
            last_def_blk[p.index()] = 0;
            def_blks[def_cur[p.index()]] = 0;
            def_cur[p.index()] += 1;
        }
    }
    for (sched.block_order) |bid| {
        const bi: u32 = @intCast(bid.index());
        const blk = &func.blocks.items[bi];
        for (blk.insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                if (d != .none and d.index() < vc and last_def_blk[d.index()] != bi) {
                    last_def_blk[d.index()] = bi;
                    def_blks[def_cur[d.index()]] = bi;
                    def_cur[d.index()] += 1;
                }
            }
        }
    }

    const bfs_mark = try allocator.alloc(u32, n);
    defer allocator.free(bfs_mark);
    @memset(bfs_mark, 0);
    const src_def_mark = try allocator.alloc(u32, n);
    defer allocator.free(src_def_mark);
    @memset(src_def_mark, 0);
    var bfs_gen: u32 = 0;
    const bfs_q = try allocator.alloc(u32, n);
    defer allocator.free(bfs_q);
    const is_copy_target = try allocator.alloc(bool, vc);
    defer allocator.free(is_copy_target);
    @memset(is_copy_target, false);

    var max_func_loop_depth: u32 = 0;
    for (sched.block_order) |bid| {
        const d = sched.loop_depth[bid.index()];
        if (d > max_func_loop_depth) max_func_loop_depth = d;
    }

    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        for (blk.insts.items, 0..) |inst, ii| {
            switch (inst) {
                .const_i64 => |i| {
                    if (i.dst.index() < vc and (def_count[i.dst.index()] & CNT_MASK) == 1) {
                        const_val[i.dst.index()] = i.value;
                    }
                },
                .mov, .fmov => {
                    const dst_vr = if (inst == .mov) inst.mov.dst else inst.fmov.dst;
                    const src_vr = if (inst == .mov) inst.mov.src else inst.fmov.src;
                    if (dst_vr != src_vr and dst_vr.index() < vc and src_vr.index() < vc and
                        (def_count[dst_vr.index()] & CNT_MASK) == 1 and
                        (def_count[src_vr.index()] & CNT_MASK) >= 1)
                    {
                        const src_single = (def_count[src_vr.index()] & CNT_MASK) == 1;
                        // Walk existing copy chain to root to preserve transitive safety.
                        var root = src_vr;
                        var hops: u8 = 0;
                        while (hops < 16) : (hops += 1) {
                            const next_src = copy_src[root.index()] orelse break;
                            if (next_src == dst_vr or next_src == root) break;
                            root = next_src;
                        }
                        if ((def_count[root.index()] & INV_FLAG) != 0) {
                            copy_src[dst_vr.index()] = src_vr;
                            is_copy_target[src_vr.index()] = true;
                        } else if (src_vr == root and !is_copy_target[dst_vr.index()] and
                            src_single and def_blk[root.index()] == bi and def_idx[root.index()] < ii)
                        {
                            // Same-block single-def copy: safe iff `dst_vr` is never used and no
                            // trapping/call instruction lies strictly between `def(root)` and `mov(dst, src)`.
                            var safe_same_blk = true;
                            var tb_buf: [2]MachIR.BlockId = undefined;
                            for (blk.insts.items[def_idx[root.index()] + 1 .. ii]) |mid| {
                                const mops = mid.operands();
                                if (mops.is_call or mid.trapBlocks(&tb_buf).len > 0) {
                                    safe_same_blk = false;
                                    break;
                                }
                                for (mops.useSlice()) |u| {
                                    if (u == dst_vr) {
                                        safe_same_blk = false;
                                        break;
                                    }
                                }
                                if (!safe_same_blk) break;
                            }
                            if (safe_same_blk) {
                                copy_src[dst_vr.index()] = src_vr;
                                is_copy_target[src_vr.index()] = true;
                            }
                        } else if (src_vr == root and !is_copy_target[dst_vr.index()]) {
                            // In triply-nested loops (`max_func_loop_depth >= 3`, e.g. `nbody_f64`),
                            // do not stretch outer multi-def VRegs across deeper nested loops; in
                            // shallower loops (`dict_100k`, `sort_100k`), allow full multi-def BFS.
                            var depth_ok = true;
                            if (!src_single and max_func_loop_depth >= 3) {
                                const bi_depth = sched.loop_depth[bi];
                                for (use_blks[use_off[dst_vr.index()]..use_off[dst_vr.index() + 1]]) |ub| {
                                    if (sched.loop_depth[ub] > bi_depth) {
                                        depth_ok = false;
                                        break;
                                    }
                                }
                                if (depth_ok) {
                                    for (def_blks[def_off[src_vr.index()]..def_off[src_vr.index() + 1]]) |db| {
                                        if (sched.loop_depth[db] < bi_depth) {
                                            depth_ok = false;
                                            break;
                                        }
                                    }
                                }
                            }
                            if (depth_ok) {
                                var src_redef_after = false;
                                for (blk.insts.items[ii + 1 ..]) |later_i| {
                                    for (later_i.operands().defSlice()) |d| {
                                        if (d == src_vr) {
                                            src_redef_after = true;
                                            break;
                                        }
                                    }
                                    if (src_redef_after) break;
                                }
                                if (!src_redef_after) {
                                    bfs_gen +%= 1;
                                    if (bfs_gen == 0) {
                                        @memset(bfs_mark, 0);
                                        @memset(src_def_mark, 0);
                                        bfs_gen = 1;
                                    }
                                    var src_def_in_bi = false;
                                    for (def_blks[def_off[src_vr.index()]..def_off[src_vr.index() + 1]]) |db| {
                                        if (db == bi) {
                                            src_def_in_bi = true;
                                        } else {
                                            src_def_mark[db] = bfs_gen;
                                        }
                                    }
                                    var q_head: usize = 0;
                                    var q_tail: usize = 0;
                                    var hit_r = false;
                                    var used_before_ii = false;
                                    for (blk.insts.items[0..ii]) |prev_i| {
                                        for (prev_i.operands().useSlice()) |u| {
                                            if (u == dst_vr) {
                                                used_before_ii = true;
                                                break;
                                            }
                                        }
                                        if (used_before_ii) break;
                                    }
                                    if (used_before_ii) {
                                        if (src_def_in_bi) {
                                            hit_r = true;
                                        } else {
                                            for (pred_list[pred_off[bi]..pred_off[bi + 1]]) |p| {
                                                if (src_def_mark[p] == bfs_gen) {
                                                    hit_r = true;
                                                    break;
                                                }
                                                if (p != bi and bfs_mark[p] != bfs_gen) {
                                                    bfs_mark[p] = bfs_gen;
                                                    bfs_q[q_tail] = p;
                                                    q_tail += 1;
                                                }
                                            }
                                        }
                                    }
                                    if (!hit_r) {
                                        for (use_blks[use_off[dst_vr.index()]..use_off[dst_vr.index() + 1]]) |ub| {
                                            if (ub == bi) continue;
                                            if (src_def_mark[ub] == bfs_gen) {
                                                hit_r = true;
                                                break;
                                            }
                                            if (bfs_mark[ub] != bfs_gen) {
                                                bfs_mark[ub] = bfs_gen;
                                                bfs_q[q_tail] = ub;
                                                q_tail += 1;
                                            }
                                        }
                                    }
                                    while (!hit_r and q_head < q_tail) : (q_head += 1) {
                                        const cur = bfs_q[q_head];
                                        for (pred_list[pred_off[cur]..pred_off[cur + 1]]) |p| {
                                            if (p == bi) continue; // stop at `def_blk[dst]`!
                                            if (src_def_mark[p] == bfs_gen) {
                                                hit_r = true;
                                                break;
                                            }
                                            if (bfs_mark[p] != bfs_gen) {
                                                bfs_mark[p] = bfs_gen;
                                                bfs_q[q_tail] = p;
                                                q_tail += 1;
                                            }
                                        }
                                    }
                                    if (!hit_r) {
                                        copy_src[dst_vr.index()] = src_vr;
                                        is_copy_target[src_vr.index()] = true;
                                    }
                                }
                            }
                        }
                    }
                },
                .const_f64,
                .const_f32,
                .add_wrap,
                .add_wrap32,
                .sub_wrap,
                .mul_wrap,
                .add_imm,
                .sub_imm,
                .add_shl_imm,
                .sub_shl_imm,
                .cmp_trap,
                .sadd_trap,
                .uadd_trap,
                .ssub_trap,
                .usub_trap,
                .umul_trap,
                .smul_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
                .udiv_trap,
                .urem_trap,
                .umulh,
                .smulh,
                .sdiv_trap,
                .srem_trap,
                .udiv_unchecked,
                .urem_unchecked,
                .add_wrap128,
                .sub_wrap128,
                .sadd_trap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .cmp128,
                .sneg_trap,
                .sabs_trap,
                .check_narrow,
                .bit_and,
                .bit_bic,
                .bit_or,
                .bit_xor,
                .bit_and_imm,
                .bit_or_imm,
                .bit_xor_imm,
                .shl,
                .lsr,
                .asr,
                .ror,
                .shl_imm,
                .lsr_imm,
                .asr_imm,
                .ror_imm,
                .madd,
                .msub,
                .neg_wrap,
                .bit_not,
                .clz,
                .ctz,
                .zext,
                .sext,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .fcmp,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .small_str_is_inline,
                .small_str_len,
                .cmp,
                .cmp_imm,
                .select,
                .select_imm,
                .select_bit,
                .stack_addr,
                .load_caller_arg,
                .caller_arg_addr,
                .load_addr,
                .load_mem,
                .store_mem,
                .load_mem_idx,
                .store_mem_idx,
                .load_stack,
                .store_stack,
                .load64,
                .store64,
                .call_direct,
                .call_rc_helper,
                .call_builtin,
                .call_runtime_symbol,
                .call_indirect,
                .vmov,
                .vconst,
                .vload128,
                .vstore128,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                => {},
            }
        }
    }
    // Monotone constant-propagation lattice (`top -> known(K) -> bottom`) across reachable `const_i64`
    // and `mov` defs (proves loop-invariant constants carried across multi-def backedges, e.g.
    // `nbody_f64` `vx_unique == 1` and `vx.len == 5` across `step`/`i`/`j` loops!).
    {
        const ConstLat = union(enum) { top, known: i64, bottom };
        const lat = try allocator.alloc(ConstLat, vc);
        defer allocator.free(lat);
        @memset(lat, .top);
        for (func.params.items) |p| {
            if (p.index() < vc) lat[p.index()] = .bottom;
        }
        for (0..vc) |vi| {
            if ((def_count[vi] & CNT_MASK) == 0) lat[vi] = .bottom;
        }
        for (sched.block_order) |bid| {
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                if (inst == .const_i64 or inst == .mov) continue;
                for (inst.operands().defSlice()) |d| {
                    if (d.index() < vc) lat[d.index()] = .bottom;
                }
            }
        }
        for (0..16) |_| {
            var lat_changed = false;
            for (sched.block_order) |bid| {
                for (func.blocks.items[bid.index()].insts.items) |inst| {
                    if (inst == .const_i64) {
                        const di = inst.const_i64.dst.index();
                        if (di >= vc) continue;
                        const k = inst.const_i64.value;
                        switch (lat[di]) {
                            .top => {
                                lat[di] = .{ .known = k };
                                lat_changed = true;
                            },
                            .known => |prev_k| {
                                if (prev_k != k) {
                                    lat[di] = .bottom;
                                    lat_changed = true;
                                }
                            },
                            .bottom => {},
                        }
                    } else if (inst == .mov) {
                        const di = inst.mov.dst.index();
                        const si = inst.mov.src.index();
                        if (di >= vc or si >= vc or di == si) continue;
                        switch (lat[si]) {
                            .top => {},
                            .known => |k| switch (lat[di]) {
                                .top => {
                                    lat[di] = .{ .known = k };
                                    lat_changed = true;
                                },
                                .known => |prev_k| {
                                    if (prev_k != k) {
                                        lat[di] = .bottom;
                                        lat_changed = true;
                                    }
                                },
                                .bottom => {},
                            },
                            .bottom => {
                                if (lat[di] != .bottom) {
                                    lat[di] = .bottom;
                                    lat_changed = true;
                                }
                            },
                        }
                    }
                }
            }
            if (!lat_changed) break;
        }
        for (0..vc) |vi| {
            if (lat[vi] == .known and const_val[vi] == null) {
                const_val[vi] = lat[vi].known;
            }
        }
    }
    for (def_count) |*dc| dc.* &= CNT_MASK;
}

fn resolveCopy(copy_src: []const ?MachIR.VReg, vr: MachIR.VReg) MachIR.VReg {
    if (vr == .none or vr.index() >= copy_src.len) return vr;
    var cur = vr;
    var steps: u8 = 0;
    while (steps < 16) : (steps += 1) {
        if (cur.index() >= copy_src.len) break;
        const next = copy_src[cur.index()] orelse break;
        if (next == cur) break;
        cur = next;
    }
    return cur;
}

fn fitsU12(val: i64) ?u12 {
    if (val >= 0 and val <= 4095) return @intCast(val);
    return null;
}

fn evalCmp(cond: MachIR.CondKind, lhs: i64, rhs: i64) i64 {
    const lu: u64 = @bitCast(lhs);
    const ru: u64 = @bitCast(rhs);
    const res = switch (cond) {
        .eq => lhs == rhs,
        .ne => lhs != rhs,
        .lt_s => lhs < rhs,
        .le_s => lhs <= rhs,
        .gt_s => lhs > rhs,
        .ge_s => lhs >= rhs,
        .lt_u => lu < ru,
        .le_u => lu <= ru,
        .gt_u => lu > ru,
        .ge_u => lu >= ru,
    };
    return if (res) 1 else 0;
}

/// Rewrite every VReg use in `inst` through the `copy_src` mapping table.
pub fn rewriteInstUses(inst: *MachIR.Inst, copy_src: []const ?MachIR.VReg) void {
    switch (inst.*) {
        .const_i64, .const_f64, .const_f32, .stack_addr, .load_caller_arg, .caller_arg_addr, .load_addr => {},
        .mov => |*i| i.src = resolveCopy(copy_src, i.src),
        .fmov => |*i| i.src = resolveCopy(copy_src, i.src),
        .add_wrap, .add_wrap32, .sub_wrap, .mul_wrap, .umulh, .smulh, .udiv_unchecked, .urem_unchecked, .bit_and, .bit_bic, .bit_or, .bit_xor, .shl, .lsr, .asr, .ror => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .add_imm, .sub_imm => |*i| i.lhs = resolveCopy(copy_src, i.lhs),
        .add_shl_imm, .sub_shl_imm => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .cmp_trap => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .sadd_trap, .uadd_trap, .ssub_trap, .usub_trap, .umul_trap, .smul_trap, .udiv_trap, .urem_trap, .srem_trap => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .sdiv_trap => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .sadd_trap_imm, .uadd_trap_imm, .ssub_trap_imm, .usub_trap_imm => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
        },
        .add_wrap128, .sub_wrap128 => |*i| {
            i.a_lo = resolveCopy(copy_src, i.a_lo);
            i.a_hi = resolveCopy(copy_src, i.a_hi);
            i.b_lo = resolveCopy(copy_src, i.b_lo);
            i.b_hi = resolveCopy(copy_src, i.b_hi);
        },
        .sadd_trap128, .uadd_trap128, .ssub_trap128, .usub_trap128 => |*i| {
            i.a_lo = resolveCopy(copy_src, i.a_lo);
            i.a_hi = resolveCopy(copy_src, i.a_hi);
            i.b_lo = resolveCopy(copy_src, i.b_lo);
            i.b_hi = resolveCopy(copy_src, i.b_hi);
        },
        .cmp128 => |*i| {
            i.a_lo = resolveCopy(copy_src, i.a_lo);
            i.a_hi = resolveCopy(copy_src, i.a_hi);
            i.b_lo = resolveCopy(copy_src, i.b_lo);
            i.b_hi = resolveCopy(copy_src, i.b_hi);
        },
        .shl_imm, .lsr_imm, .asr_imm => |*i| i.lhs = resolveCopy(copy_src, i.lhs),
        .bit_and_imm, .bit_or_imm, .bit_xor_imm => |*i| i.lhs = resolveCopy(copy_src, i.lhs),
        .ror_imm => |*i| i.src = resolveCopy(copy_src, i.src),
        .madd => |*i| {
            i.mul_a = resolveCopy(copy_src, i.mul_a);
            i.mul_b = resolveCopy(copy_src, i.mul_b);
            i.addend = resolveCopy(copy_src, i.addend);
        },
        .msub => |*i| {
            i.mul_a = resolveCopy(copy_src, i.mul_a);
            i.mul_b = resolveCopy(copy_src, i.mul_b);
            i.minuend = resolveCopy(copy_src, i.minuend);
        },
        .neg_wrap, .bit_not, .clz, .ctz => |*i| i.src = resolveCopy(copy_src, i.src),
        .zext, .sext => |*i| i.src = resolveCopy(copy_src, i.src),
        .sneg_trap => |*i| i.src = resolveCopy(copy_src, i.src),
        .sabs_trap => |*i| i.src = resolveCopy(copy_src, i.src),
        .check_narrow => |*i| i.src = resolveCopy(copy_src, i.src),
        .fadd, .fsub, .fmul, .fdiv => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .fneg, .fabs, .fsqrt => |*i| i.src = resolveCopy(copy_src, i.src),
        .fcmp => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .int_to_float => |*i| i.src = resolveCopy(copy_src, i.src),
        .float_to_float => |*i| i.src = resolveCopy(copy_src, i.src),
        .float_to_bits => |*i| i.src = resolveCopy(copy_src, i.src),
        .bits_to_float => |*i| i.src = resolveCopy(copy_src, i.src),
        .small_str_is_inline, .small_str_len => |*i| i.word2 = resolveCopy(copy_src, i.word2),
        .cmp => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .cmp_imm => |*i| i.lhs = resolveCopy(copy_src, i.lhs),
        .select => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
            i.true_val = resolveCopy(copy_src, i.true_val);
            i.false_val = resolveCopy(copy_src, i.false_val);
        },
        .select_imm => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.true_val = resolveCopy(copy_src, i.true_val);
            i.false_val = resolveCopy(copy_src, i.false_val);
        },
        .select_bit => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.on_set = resolveCopy(copy_src, i.on_set);
            i.on_clear = resolveCopy(copy_src, i.on_clear);
        },
        .load_mem => |*i| i.base = resolveCopy(copy_src, i.base),
        .store_mem => |*i| {
            i.base = resolveCopy(copy_src, i.base);
            i.value = resolveCopy(copy_src, i.value);
        },
        .load_mem_idx => |*i| {
            i.base = resolveCopy(copy_src, i.base);
            i.index = resolveCopy(copy_src, i.index);
        },
        .store_mem_idx => |*i| {
            i.base = resolveCopy(copy_src, i.base);
            i.index = resolveCopy(copy_src, i.index);
            i.value = resolveCopy(copy_src, i.value);
        },
        .load_stack => {},
        .store_stack => |*i| i.value = resolveCopy(copy_src, i.value),
        .load64 => |*i| i.base = resolveCopy(copy_src, i.base),
        .store64 => |*i| {
            i.base = resolveCopy(copy_src, i.base);
            i.value = resolveCopy(copy_src, i.value);
        },
        .call_direct => |*i| {
            for (0..i.arg_count) |k| i.args[k] = resolveCopy(copy_src, i.args[k]);
        },
        .call_rc_helper => |*i| i.value_ptr = resolveCopy(copy_src, i.value_ptr),
        .call_builtin => |*i| {
            for (0..i.arg_count) |k| i.args[k] = resolveCopy(copy_src, i.args[k]);
        },
        .call_runtime_symbol => |*i| {
            for (0..i.arg_count) |k| i.args[k] = resolveCopy(copy_src, i.args[k]);
        },
        .call_indirect => |*i| {
            i.callee = resolveCopy(copy_src, i.callee);
            for (0..i.arg_count) |k| i.args[k] = resolveCopy(copy_src, i.args[k]);
        },
        .vconst => {},
        .vmov => |*i| i.src = resolveCopy(copy_src, i.src),
        .vload128 => |*i| i.base = resolveCopy(copy_src, i.base),
        .vstore128 => |*i| {
            i.base = resolveCopy(copy_src, i.base);
            i.value = resolveCopy(copy_src, i.value);
        },
        .mem_copy => |*i| {
            i.dst = resolveCopy(copy_src, i.dst);
            i.src = resolveCopy(copy_src, i.src);
        },
        .vsplat => |*i| i.src = resolveCopy(copy_src, i.src),
        .vpack_f64x2 => |*i| {
            i.lo = resolveCopy(copy_src, i.lo);
            i.hi = resolveCopy(copy_src, i.hi);
        },
        .vfrom_u128 => |*i| {
            i.lo = resolveCopy(copy_src, i.lo);
            i.hi = resolveCopy(copy_src, i.hi);
        },
        .vto_u128 => |*i| i.src = resolveCopy(copy_src, i.src),
        .vextract_lane => |*i| i.src = resolveCopy(copy_src, i.src),
        .vbitmask => |*i| i.src = resolveCopy(copy_src, i.src),
        .vsum_lanes => |*i| i.src = resolveCopy(copy_src, i.src),
        .vunop => |*i| i.src = resolveCopy(copy_src, i.src),
        .vbinop => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .vbit_select => |*i| {
            i.mask = resolveCopy(copy_src, i.mask);
            i.on_true = resolveCopy(copy_src, i.on_true);
            i.on_false = resolveCopy(copy_src, i.on_false);
        },
        .vext_imm => |*i| {
            i.lhs = resolveCopy(copy_src, i.lhs);
            i.rhs = resolveCopy(copy_src, i.rhs);
        },
        .vshift => |*i| {
            i.vec = resolveCopy(copy_src, i.vec);
            i.count = resolveCopy(copy_src, i.count);
        },
    }
}

/// Rewrite every VReg use in `term` through the `copy_src` mapping table.
pub fn rewriteTermUses(term: *MachIR.Terminator, copy_src: []const ?MachIR.VReg) void {
    switch (term.*) {
        .jump, .trap => {},
        .branch_nz => |*b| b.cond = resolveCopy(copy_src, b.cond),
        .branch_cmp => |*b| {
            b.lhs = resolveCopy(copy_src, b.lhs);
            b.rhs = resolveCopy(copy_src, b.rhs);
        },
        .branch_cmp_imm => |*b| b.lhs = resolveCopy(copy_src, b.lhs),
        .branch_bit => |*b| b.lhs = resolveCopy(copy_src, b.lhs),
        .jump_table => |*jt| jt.lhs = resolveCopy(copy_src, jt.lhs),
        .branch_fcmp => |*b| {
            b.lhs = resolveCopy(copy_src, b.lhs);
            b.rhs = resolveCopy(copy_src, b.rhs);
        },
        .ret => |*r| {
            for (0..r.count) |k| r.values[k] = resolveCopy(copy_src, r.values[k]);
        },
        .tail_call => |*tc| {
            for (0..tc.arg_count) |k| tc.args[k] = resolveCopy(copy_src, tc.args[k]);
        },
    }
}

fn constOf(const_val: []const ?i64, vr: MachIR.VReg) ?i64 {
    if (vr == .none or vr.index() >= const_val.len) return null;
    return const_val[vr.index()];
}

/// Intra-block store-to-load forwarding for single-def `stack_addr` local slots.
/// Turns `assign_struct` / `assign_tag` -> `assign_ref .field` / `.discriminant`
/// pairs in the same block into direct register copies (`mov`/`fmov`).
fn forwardLocalStackSlots(
    allocator: Allocator,
    func: *MachIR.Func,
    def_count: []const u32,
) Allocator.Error!void {
    if (func.local_stack_bytes == 0) return;
    const vreg_count = def_count.len;
    const slot_of = try allocator.alloc(?u32, vreg_count);
    defer allocator.free(slot_of);
    @memset(slot_of, null);

    // Identify single-def `stack_addr` VRegs.
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr) {
                const sa = inst.stack_addr;
                if (sa.dst.index() < vreg_count and def_count[sa.dst.index()] == 1) {
                    slot_of[sa.dst.index()] = sa.slot_offset;
                }
            }
        }
    }

    const Entry = struct {
        start: i64,
        end: i64,
        kind: MachIR.MemKind,
        val: MachIR.VReg,
    };

    for (func.blocks.items) |*blk| {
        var entries: [32]Entry = undefined;
        var entry_count: usize = 0;

        for (blk.insts.items) |*inst| {
            switch (inst.*) {
                .store_mem => |st| {
                    if (st.base.index() < vreg_count) {
                        if (slot_of[st.base.index()]) |base_slot| {
                            const s_start: i64 = @as(i64, base_slot) + @as(i64, st.offset_bytes);
                            const s_end: i64 = s_start + @as(i64, st.kind.byteSize());
                            // Invalidate any overlapping recorded entries.
                            var write_i: usize = 0;
                            for (0..entry_count) |ri| {
                                const e = entries[ri];
                                if (e.end <= s_start or e.start >= s_end) {
                                    entries[write_i] = e;
                                    write_i += 1;
                                }
                            }
                            entry_count = write_i;
                            // Only record single-def values so subsequent mutations can't stale the value.
                            if (st.value.index() < vreg_count and def_count[st.value.index()] == 1 and entry_count < entries.len) {
                                entries[entry_count] = .{
                                    .start = s_start,
                                    .end = s_end,
                                    .kind = st.kind,
                                    .val = st.value,
                                };
                                entry_count += 1;
                            }
                            continue;
                        }
                    }
                    // Unknown base store may alias any stack slot.
                    entry_count = 0;
                },
                .load_mem => |ld| {
                    if (ld.base.index() < vreg_count) {
                        if (slot_of[ld.base.index()]) |base_slot| {
                            const l_start: i64 = @as(i64, base_slot) + @as(i64, ld.offset_bytes);
                            const l_end: i64 = l_start + @as(i64, ld.kind.byteSize());
                            for (0..entry_count) |ri| {
                                const e = entries[ri];
                                if (e.start == l_start and e.end == l_end and e.kind == ld.kind and
                                    func.vregClass(ld.dst) == func.vregClass(e.val))
                                {
                                    inst.* = if (ld.kind.isFloat())
                                        .{ .fmov = .{ .dst = ld.dst, .src = e.val } }
                                    else
                                        .{ .mov = .{ .dst = ld.dst, .src = e.val } };
                                    break;
                                }
                            }
                        }
                    }
                },
                .store64, .store_mem_idx, .store_stack, .vstore128, .mem_copy, .call_direct, .call_rc_helper, .call_builtin, .call_runtime_symbol, .call_indirect => {
                    entry_count = 0;
                },
                .const_i64,
                .const_f64,
                .const_f32,
                .load_caller_arg,
                .caller_arg_addr,
                .mov,
                .fmov,
                .vmov,
                .vconst,
                .vload128,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                .add_wrap,
                .add_wrap32,
                .sub_wrap,
                .mul_wrap,
                .add_imm,
                .sub_imm,
                .add_shl_imm,
                .sub_shl_imm,
                .cmp_trap,
                .sadd_trap,
                .uadd_trap,
                .ssub_trap,
                .usub_trap,
                .umul_trap,
                .smul_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
                .udiv_trap,
                .urem_trap,
                .umulh,
                .smulh,
                .sdiv_trap,
                .srem_trap,
                .udiv_unchecked,
                .urem_unchecked,
                .add_wrap128,
                .sub_wrap128,
                .sadd_trap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .cmp128,
                .sneg_trap,
                .sabs_trap,
                .check_narrow,
                .bit_and,
                .bit_bic,
                .bit_or,
                .bit_xor,
                .bit_and_imm,
                .bit_or_imm,
                .bit_xor_imm,
                .shl,
                .lsr,
                .asr,
                .ror,
                .shl_imm,
                .lsr_imm,
                .asr_imm,
                .ror_imm,
                .madd,
                .msub,
                .neg_wrap,
                .bit_not,
                .clz,
                .ctz,
                .zext,
                .sext,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .fcmp,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .small_str_is_inline,
                .small_str_len,
                .cmp,
                .cmp_imm,
                .select,
                .select_imm,
                .select_bit,
                .stack_addr,
                .load_addr,
                .load_mem_idx,
                .load_stack,
                .load64,
                => {},
            }
        }
    }
}

/// Compute exact Granlund-Montgomery unsigned 64-bit division magic multiplier
/// and shift for any non-power-of-two divisor `3 <= d < 2^62` (Z3 #273).
fn granlundMontgomeryU64(d: u64) struct { magic: u64, shift: u6, add: bool } {
    std.debug.assert(d >= 3 and (d & (d - 1)) != 0 and d < (@as(u64, 1) << 62));
    const two64: u128 = @as(u128, 1) << 64;
    const d128: u128 = d;
    const nc: u128 = (two64 - 1) - ((two64 - 1) % d128) - 1;
    var p: u32 = 64;
    var q: u128 = two64 / d128;
    var r: u128 = two64 % d128;
    while (true) {
        const delta: u128 = if (r == 0) 0 else d128 - r;
        const two_p_val: u128 = q * d128 + r;
        if (two_p_val > nc * delta) {
            const magic: u128 = q + @as(u128, if (r == 0) 0 else 1);
            if (magic < two64) {
                return .{ .magic = @intCast(magic), .shift = @intCast(p - 64), .add = false };
            } else {
                return .{ .magic = @intCast(magic - two64), .shift = @intCast(p - 64 - 1), .add = true };
            }
        }
        p += 1;
        q *= 2;
        r *= 2;
        if (r >= d128) {
            q += 1;
            r -= d128;
        }
    }
}

/// Strength-reduce `dst = x *% k` for small constants using Z3-proven (#271)
/// shifts and shifted add/sub instructions, returning the final instruction
/// (after appending any intermediate instructions to `new_insts`).
fn emitStrengthReducedMul(
    func: *MachIR.Func,
    new_insts: *std.ArrayList(MachIR.Inst),
    dst: MachIR.VReg,
    x: MachIR.VReg,
    k: u64,
) Allocator.Error!?MachIR.Inst {
    if (k == 0) return .{ .const_i64 = .{ .dst = dst, .value = 0 } };
    if (k == 1) return .{ .mov = .{ .dst = dst, .src = x } };
    if ((k & (k - 1)) == 0) {
        return .{ .shl_imm = .{ .dst = dst, .lhs = x, .shift = @intCast(@ctz(k)) } };
    }
    return switch (k) {
        3 => .{ .add_shl_imm = .{ .dst = dst, .lhs = x, .rhs = x, .shift = 1 } },
        5 => .{ .add_shl_imm = .{ .dst = dst, .lhs = x, .rhs = x, .shift = 2 } },
        9 => .{ .add_shl_imm = .{ .dst = dst, .lhs = x, .rhs = x, .shift = 3 } },
        6 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .add_shl_imm = .{ .dst = t, .lhs = x, .rhs = x, .shift = 1 } });
            break :blk .{ .shl_imm = .{ .dst = dst, .lhs = t, .shift = 1 } };
        },
        7 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .shl_imm = .{ .dst = t, .lhs = x, .shift = 3 } });
            break :blk .{ .sub_wrap = .{ .dst = dst, .lhs = t, .rhs = x } };
        },
        10 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .add_shl_imm = .{ .dst = t, .lhs = x, .rhs = x, .shift = 2 } });
            break :blk .{ .shl_imm = .{ .dst = dst, .lhs = t, .shift = 1 } };
        },
        12 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .add_shl_imm = .{ .dst = t, .lhs = x, .rhs = x, .shift = 1 } });
            break :blk .{ .shl_imm = .{ .dst = dst, .lhs = t, .shift = 2 } };
        },
        14 => blk: {
            const t1 = func.newVReg();
            const t2 = func.newVReg();
            try new_insts.append(func.allocator, .{ .shl_imm = .{ .dst = t1, .lhs = x, .shift = 3 } });
            try new_insts.append(func.allocator, .{ .sub_wrap = .{ .dst = t2, .lhs = t1, .rhs = x } });
            break :blk .{ .shl_imm = .{ .dst = dst, .lhs = t2, .shift = 1 } };
        },
        15 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .shl_imm = .{ .dst = t, .lhs = x, .shift = 4 } });
            break :blk .{ .sub_wrap = .{ .dst = dst, .lhs = t, .rhs = x } };
        },
        24 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .add_shl_imm = .{ .dst = t, .lhs = x, .rhs = x, .shift = 1 } });
            break :blk .{ .shl_imm = .{ .dst = dst, .lhs = t, .shift = 3 } };
        },
        56 => blk: {
            const t = func.newVReg();
            try new_insts.append(func.allocator, .{ .shl_imm = .{ .dst = t, .lhs = x, .shift = 6 } });
            break :blk .{ .sub_shl_imm = .{ .dst = dst, .lhs = t, .rhs = x, .shift = 3 } };
        },
        else => null,
    };
}

fn foldAndPropagate(
    allocator: Allocator,
    func: *MachIR.Func,
    def_count: []const u32,
    const_val: []?i64,
    copy_src: []const ?MachIR.VReg,
) Allocator.Error!void {
    const LocalCmp = struct {
        dst: MachIR.VReg,
        cond: MachIR.CondKind,
        lhs: MachIR.VReg,
        rhs: ?MachIR.VReg,
        imm: ?u12,
    };
    const LocalZext = struct {
        dst: MachIR.VReg,
        bits: u8,
    };
    const LocalZextSub = struct {
        dst: MachIR.VReg,
        bits: u8,
        min_ok: i64,
    };
    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);
    for (sched.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        var new_insts: std.ArrayList(MachIR.Inst) = .empty;
        errdefer new_insts.deinit(func.allocator);
        try new_insts.ensureTotalCapacity(func.allocator, blk.insts.items.len);
        var local_bools: [32]MachIR.VReg = undefined;
        var local_bool_count: usize = 0;
        var local_cmps: [16]LocalCmp = undefined;
        var local_cmp_count: usize = 0;
        var local_zexts: [16]LocalZext = undefined;
        var local_zext_count: usize = 0;
        var local_zext_subs: [16]LocalZextSub = undefined;
        var local_zext_sub_count: usize = 0;

        const isKnownBool = struct {
            fn ok(arr: []const MachIR.VReg, cv: []const ?i64, vr: MachIR.VReg) bool {
                if (constOf(cv, vr)) |v| return v == 0 or v == 1;
                for (arr) |b| {
                    if (b == vr) return true;
                }
                return false;
            }
        }.ok;

        for (blk.insts.items) |orig| {
            var inst = orig;
            rewriteInstUses(&inst, copy_src);

            switch (inst) {
                .mov => |i| {
                    if (i.dst == i.src) continue;
                    if (constOf(const_val, i.src)) |sv| {
                        if ((sv >= -65535 and sv <= 65535) or
                            (i.src.index() < def_count.len and def_count[i.src.index()] > 1))
                        {
                            inst = .{ .const_i64 = .{ .dst = i.dst, .value = sv } };
                        }
                    }
                },
                .fmov => |i| {
                    if (i.dst == i.src) continue;
                },
                .add_wrap => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? +% rc.? } };
                    } else if (rc) |rv| {
                        if (rv == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else if (fitsU12(rv)) |imm| {
                            inst = .{ .add_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = imm } };
                        } else if (rv != std.math.minInt(i64)) {
                            if (fitsU12(-rv)) |neg_imm| {
                                inst = .{ .sub_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = neg_imm } };
                            }
                        }
                    } else if (lc) |lv| {
                        if (lv == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.rhs } };
                        } else if (fitsU12(lv)) |imm| {
                            inst = .{ .add_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = imm } };
                        } else if (lv != std.math.minInt(i64)) {
                            if (fitsU12(-lv)) |neg_imm| {
                                inst = .{ .sub_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = neg_imm } };
                            }
                        }
                    }
                },
                .add_wrap32 => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        const sum32: u32 = @truncate(@as(u64, @bitCast(lc.?)) +% @as(u64, @bitCast(rc.?)));
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @as(i64, sum32) } };
                    }
                },
                .sub_wrap => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? -% rc.? } };
                    } else if (i.lhs == i.rhs) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                    } else if (lc != null and lc.? == 1 and isKnownBool(local_bools[0..local_bool_count], const_val, i.rhs)) {
                        // Z3 #306: `1 - b == b ^ 1` when `b` is known 0/1 (eliminates `mov #1; sub`!).
                        inst = .{ .bit_xor_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = 1 } };
                    } else if (rc) |rv| {
                        if (rv == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else if (fitsU12(rv)) |imm| {
                            inst = .{ .sub_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = imm } };
                        } else if (rv != std.math.minInt(i64)) {
                            if (fitsU12(-rv)) |neg_imm| {
                                inst = .{ .add_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = neg_imm } };
                            }
                        }
                    }
                },
                .mul_wrap => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? *% rc.? } };
                    } else if (rc) |rv| {
                        if (try emitStrengthReducedMul(func, &new_insts, i.dst, i.lhs, @bitCast(rv))) |sr| {
                            inst = sr;
                        }
                    } else if (lc) |lv| {
                        if (try emitStrengthReducedMul(func, &new_insts, i.dst, i.rhs, @bitCast(lv))) |sr| {
                            inst = sr;
                        }
                    }
                },
                .umul_trap => |i| {
                    // Z3 #271: Constant-multiplier unsigned checked multiply -> `cmp_trap` + shift-add/mul.
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    const var_and_k: ?struct { x: MachIR.VReg, k: u64, k_vr: MachIR.VReg } = if (rc) |rv|
                        .{ .x = i.lhs, .k = @bitCast(rv), .k_vr = i.rhs }
                    else if (lc) |lv|
                        .{ .x = i.rhs, .k = @bitCast(lv), .k_vr = i.lhs }
                    else
                        null;
                    if (var_and_k) |vk| {
                        if (vk.k == 0) {
                            inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                        } else if (vk.k == 1) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = vk.x } };
                        } else if (vk.k == 2) {
                            // Z3 #274: `umul_trap(x, 2) == uadd_trap(x, x)` (2 insns, zero constants!).
                            inst = .{ .uadd_trap = .{ .dst = i.dst, .lhs = vk.x, .rhs = vk.x, .trap_block = i.trap_block } };
                        } else {
                            const limit: u64 = std.math.maxInt(u64) / vk.k;
                            const limit_vr = func.newVReg();
                            try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = limit_vr, .value = @bitCast(limit) } });
                            try new_insts.append(func.allocator, .{ .cmp_trap = .{
                                .cond = .gt_u,
                                .lhs = vk.x,
                                .rhs = limit_vr,
                                .trap_block = i.trap_block,
                            } });
                            inst = (try emitStrengthReducedMul(func, &new_insts, i.dst, vk.x, vk.k)) orelse
                                .{ .mul_wrap = .{ .dst = i.dst, .lhs = vk.x, .rhs = vk.k_vr } };
                        }
                    }
                },
                .smul_trap => |i| {
                    // Z3 #271 & #308: Constant-multiplier signed checked multiply.
                    // If operand `x` is a known `zext(8/16/32)` whose max product `((1<<bits)-1)*k`
                    // fits in `i64`, signed multiplication can NEVER overflow (Z3 #308).
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    const var_and_k: ?struct { x: MachIR.VReg, k: i64, k_vr: MachIR.VReg } = if (rc) |rv|
                        .{ .x = i.lhs, .k = rv, .k_vr = i.rhs }
                    else if (lc) |lv|
                        .{ .x = i.rhs, .k = lv, .k_vr = i.lhs }
                    else
                        null;
                    if (var_and_k) |vk| {
                        if (vk.k == 0) {
                            inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                        } else if (vk.k == 1) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = vk.x } };
                        } else if (vk.k == -1) {
                            inst = .{ .sneg_trap = .{ .dst = i.dst, .src = vk.x, .trap_block = i.trap_block } };
                        } else {
                            var provably_safe = false;
                            for (local_zexts[0..local_zext_count]) |lz| {
                                if (lz.dst == vk.x) {
                                    const abs_k: u64 = if (vk.k == std.math.minInt(i64))
                                        @as(u64, 1) << 63
                                    else
                                        @intCast(if (vk.k < 0) -vk.k else vk.k);
                                    const max_x: u64 = (@as(u64, 1) << @intCast(lz.bits)) - 1;
                                    const mul_res = @mulWithOverflow(max_x, abs_k);
                                    if (mul_res[1] == 0 and mul_res[0] <= @as(u64, std.math.maxInt(i64))) {
                                        provably_safe = true;
                                    }
                                    break;
                                }
                            }
                            if (provably_safe) {
                                inst = (try emitStrengthReducedMul(func, &new_insts, i.dst, vk.x, @bitCast(vk.k))) orelse
                                    .{ .mul_wrap = .{ .dst = i.dst, .lhs = vk.x, .rhs = vk.k_vr } };
                            } else if (vk.k >= 2) {
                                const min_ok: i64 = @divTrunc(std.math.minInt(i64), vk.k);
                                const max_ok: i64 = @divTrunc(std.math.maxInt(i64), vk.k);
                                const range_u: u64 = @as(u64, @bitCast(max_ok)) -% @as(u64, @bitCast(min_ok));
                                const min_vr = func.newVReg();
                                const range_vr = func.newVReg();
                                const shifted_vr = func.newVReg();
                                try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = min_vr, .value = min_ok } });
                                try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = range_vr, .value = @bitCast(range_u) } });
                                try new_insts.append(func.allocator, .{ .sub_wrap = .{ .dst = shifted_vr, .lhs = vk.x, .rhs = min_vr } });
                                try new_insts.append(func.allocator, .{ .cmp_trap = .{
                                    .cond = .gt_u,
                                    .lhs = shifted_vr,
                                    .rhs = range_vr,
                                    .trap_block = i.trap_block,
                                } });
                                inst = (try emitStrengthReducedMul(func, &new_insts, i.dst, vk.x, @bitCast(vk.k))) orelse
                                    .{ .mul_wrap = .{ .dst = i.dst, .lhs = vk.x, .rhs = vk.k_vr } };
                            }
                        }
                    }
                },
                .udiv_trap => |i| {
                    if (constOf(const_val, i.rhs)) |rv| {
                        const ru: u64 = @bitCast(rv);
                        if (ru == 1) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else if (ru > 1 and (ru & (ru - 1)) == 0) {
                            inst = .{ .lsr_imm = .{ .dst = i.dst, .lhs = i.lhs, .shift = @intCast(@ctz(ru)) } };
                        } else if (ru >= 3 and ru < (@as(u64, 1) << 62)) {
                            // Z3 #273: Granlund-Montgomery constant unsigned 64-bit division (`umulh` + shift).
                            const gm = granlundMontgomeryU64(ru);
                            const magic_vr = func.newVReg();
                            const hi_vr = func.newVReg();
                            try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = magic_vr, .value = @bitCast(gm.magic) } });
                            if (!gm.add) {
                                if (gm.shift == 0) {
                                    inst = .{ .umulh = .{ .dst = i.dst, .lhs = i.lhs, .rhs = magic_vr } };
                                } else {
                                    try new_insts.append(func.allocator, .{ .umulh = .{ .dst = hi_vr, .lhs = i.lhs, .rhs = magic_vr } });
                                    inst = .{ .lsr_imm = .{ .dst = i.dst, .lhs = hi_vr, .shift = gm.shift } };
                                }
                            } else {
                                const diff_vr = func.newVReg();
                                const half_vr = func.newVReg();
                                const sum_vr = func.newVReg();
                                try new_insts.append(func.allocator, .{ .umulh = .{ .dst = hi_vr, .lhs = i.lhs, .rhs = magic_vr } });
                                try new_insts.append(func.allocator, .{ .sub_wrap = .{ .dst = diff_vr, .lhs = i.lhs, .rhs = hi_vr } });
                                try new_insts.append(func.allocator, .{ .lsr_imm = .{ .dst = half_vr, .lhs = diff_vr, .shift = 1 } });
                                if (gm.shift == 0) {
                                    inst = .{ .add_wrap = .{ .dst = i.dst, .lhs = half_vr, .rhs = hi_vr } };
                                } else {
                                    try new_insts.append(func.allocator, .{ .add_wrap = .{ .dst = sum_vr, .lhs = half_vr, .rhs = hi_vr } });
                                    inst = .{ .lsr_imm = .{ .dst = i.dst, .lhs = sum_vr, .shift = gm.shift } };
                                }
                            }
                        }
                    }
                },
                .urem_trap => |i| {
                    if (constOf(const_val, i.rhs)) |rv| {
                        const ru: u64 = @bitCast(rv);
                        if (ru == 1) {
                            inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                        } else if (ru > 1 and (ru & (ru - 1)) == 0) {
                            const mask_vr = func.newVReg();
                            try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = mask_vr, .value = @bitCast(ru - 1) } });
                            inst = .{ .bit_and = .{ .dst = i.dst, .lhs = i.lhs, .rhs = mask_vr } };
                        } else if (ru >= 3 and ru < (@as(u64, 1) << 62)) {
                            // Z3 #273: Granlund-Montgomery constant unsigned 64-bit remainder (`x - q * d` -> `msub`).
                            const gm = granlundMontgomeryU64(ru);
                            const magic_vr = func.newVReg();
                            const hi_vr = func.newVReg();
                            const q_vr = func.newVReg();
                            const prod_vr = func.newVReg();
                            try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = magic_vr, .value = @bitCast(gm.magic) } });
                            if (!gm.add) {
                                if (gm.shift == 0) {
                                    try new_insts.append(func.allocator, .{ .umulh = .{ .dst = q_vr, .lhs = i.lhs, .rhs = magic_vr } });
                                } else {
                                    try new_insts.append(func.allocator, .{ .umulh = .{ .dst = hi_vr, .lhs = i.lhs, .rhs = magic_vr } });
                                    try new_insts.append(func.allocator, .{ .lsr_imm = .{ .dst = q_vr, .lhs = hi_vr, .shift = gm.shift } });
                                }
                            } else {
                                const diff_vr = func.newVReg();
                                const half_vr = func.newVReg();
                                const sum_vr = func.newVReg();
                                try new_insts.append(func.allocator, .{ .umulh = .{ .dst = hi_vr, .lhs = i.lhs, .rhs = magic_vr } });
                                try new_insts.append(func.allocator, .{ .sub_wrap = .{ .dst = diff_vr, .lhs = i.lhs, .rhs = hi_vr } });
                                try new_insts.append(func.allocator, .{ .lsr_imm = .{ .dst = half_vr, .lhs = diff_vr, .shift = 1 } });
                                if (gm.shift == 0) {
                                    try new_insts.append(func.allocator, .{ .add_wrap = .{ .dst = q_vr, .lhs = half_vr, .rhs = hi_vr } });
                                } else {
                                    try new_insts.append(func.allocator, .{ .add_wrap = .{ .dst = sum_vr, .lhs = half_vr, .rhs = hi_vr } });
                                    try new_insts.append(func.allocator, .{ .lsr_imm = .{ .dst = q_vr, .lhs = sum_vr, .shift = gm.shift } });
                                }
                            }
                            try new_insts.append(func.allocator, .{ .mul_wrap = .{ .dst = prod_vr, .lhs = q_vr, .rhs = i.rhs } });
                            inst = .{ .sub_wrap = .{ .dst = i.dst, .lhs = i.lhs, .rhs = prod_vr } };
                        }
                    }
                },
                .sadd_trap => |i| {
                    if (constOf(const_val, i.rhs)) |rv| {
                        if (fitsU12(rv)) |imm| {
                            inst = .{ .sadd_trap_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = imm, .trap_block = i.trap_block } };
                        }
                    } else if (constOf(const_val, i.lhs)) |lv| {
                        if (fitsU12(lv)) |imm| {
                            inst = .{ .sadd_trap_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = imm, .trap_block = i.trap_block } };
                        }
                    }
                },
                .uadd_trap => |i| {
                    if (constOf(const_val, i.rhs)) |rv| {
                        if (fitsU12(rv)) |imm| {
                            inst = .{ .uadd_trap_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = imm, .trap_block = i.trap_block } };
                        }
                    } else if (constOf(const_val, i.lhs)) |lv| {
                        if (fitsU12(lv)) |imm| {
                            inst = .{ .uadd_trap_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = imm, .trap_block = i.trap_block } };
                        }
                    }
                },
                .ssub_trap => |i| {
                    if (constOf(const_val, i.rhs)) |rv| {
                        if (fitsU12(rv)) |imm| {
                            inst = .{ .ssub_trap_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = imm, .trap_block = i.trap_block } };
                        }
                    }
                },
                .usub_trap => |i| {
                    if (constOf(const_val, i.rhs)) |rv| {
                        if (fitsU12(rv)) |imm| {
                            inst = .{ .usub_trap_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = imm, .trap_block = i.trap_block } };
                        }
                    }
                },
                .bit_and => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? & rc.? } };
                    } else if (rc != null and rc.? == 0) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                    } else if (lc != null and lc.? == 0) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                    } else if (rc != null and rc.? == -1) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                    } else if (lc != null and lc.? == -1) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.rhs } };
                    } else if (rc) |rv| {
                        const ru: u64 = @bitCast(rv);
                        if (isSingleRunBitmask64(ru)) {
                            inst = .{ .bit_and_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = ru } };
                        }
                    } else if (lc) |lv| {
                        const lu: u64 = @bitCast(lv);
                        if (isSingleRunBitmask64(lu)) {
                            inst = .{ .bit_and_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = lu } };
                        }
                    }
                },
                .bit_bic => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? & ~rc.? } };
                    }
                },
                .udiv_unchecked, .urem_unchecked => {},
                .bit_or => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? | rc.? } };
                    } else if (rc != null and rc.? == 0) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                    } else if (lc != null and lc.? == 0) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.rhs } };
                    } else if (rc) |rv| {
                        const ru: u64 = @bitCast(rv);
                        if (isSingleRunBitmask64(ru)) {
                            inst = .{ .bit_or_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = ru } };
                        }
                    } else if (lc) |lv| {
                        const lu: u64 = @bitCast(lv);
                        if (isSingleRunBitmask64(lu)) {
                            inst = .{ .bit_or_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = lu } };
                        }
                    }
                },
                .bit_xor => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? ^ rc.? } };
                    } else if (i.lhs == i.rhs) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 } };
                    } else if (rc != null and rc.? == 0) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                    } else if (lc != null and lc.? == 0) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.rhs } };
                    } else if (rc) |rv| {
                        const ru: u64 = @bitCast(rv);
                        if (isSingleRunBitmask64(ru)) {
                            inst = .{ .bit_xor_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = ru } };
                        }
                    } else if (lc) |lv| {
                        const lu: u64 = @bitCast(lv);
                        if (isSingleRunBitmask64(lu)) {
                            inst = .{ .bit_xor_imm = .{ .dst = i.dst, .lhs = i.rhs, .imm = lu } };
                        }
                    }
                },
                .bit_and_imm => |i| {
                    if (constOf(const_val, i.lhs)) |lv| {
                        const lu: u64 = @bitCast(lv);
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(lu & i.imm) } };
                    }
                },
                .bit_or_imm => |i| {
                    if (constOf(const_val, i.lhs)) |lv| {
                        const lu: u64 = @bitCast(lv);
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(lu | i.imm) } };
                    }
                },
                .bit_xor_imm => |i| {
                    if (constOf(const_val, i.lhs)) |lv| {
                        const lu: u64 = @bitCast(lv);
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(lu ^ i.imm) } };
                    }
                },
                .shl => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        const s: u6 = @truncate(@as(u64, @bitCast(rc.?)));
                        const lu: u64 = @bitCast(lc.?);
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(lu << s) } };
                    } else if (rc) |rv| {
                        const s: u6 = @truncate(@as(u64, @bitCast(rv)));
                        if (s == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else {
                            inst = .{ .shl_imm = .{ .dst = i.dst, .lhs = i.lhs, .shift = s } };
                        }
                    }
                },
                .lsr => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        const s: u6 = @truncate(@as(u64, @bitCast(rc.?)));
                        const lu: u64 = @bitCast(lc.?);
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(lu >> s) } };
                    } else if (rc) |rv| {
                        const s: u6 = @truncate(@as(u64, @bitCast(rv)));
                        if (s == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else {
                            inst = .{ .lsr_imm = .{ .dst = i.dst, .lhs = i.lhs, .shift = s } };
                        }
                    }
                },
                .asr => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        const s: u6 = @truncate(@as(u64, @bitCast(rc.?)));
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lc.? >> s } };
                    } else if (rc) |rv| {
                        const s: u6 = @truncate(@as(u64, @bitCast(rv)));
                        if (s == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else {
                            inst = .{ .asr_imm = .{ .dst = i.dst, .lhs = i.lhs, .shift = s } };
                        }
                    }
                },
                .ror => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        const lu: u64 = @bitCast(lc.?);
                        const s: u6 = @truncate(@as(u64, @bitCast(rc.?)));
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(std.math.rotr(u64, lu, s)) } };
                    } else if (rc) |rv| {
                        const s: u6 = @truncate(@as(u64, @bitCast(rv)));
                        if (s == 0) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else {
                            inst = .{ .ror_imm = .{ .dst = i.dst, .src = i.lhs, .shift = s, .is_32bit = false } };
                        }
                    }
                },
                .zext => |i| {
                    if (constOf(const_val, i.src)) |sv| {
                        const su: u64 = @bitCast(sv);
                        const masked: u64 = switch (i.from_bits) {
                            8 => su & 0xFF,
                            16 => su & 0xFFFF,
                            32 => su & 0xFFFF_FFFF,
                            else => su,
                        };
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = @bitCast(masked) } };
                    }
                },
                .sext => |i| {
                    if (constOf(const_val, i.src)) |sv| {
                        const extended: i64 = switch (i.from_bits) {
                            8 => @as(i8, @truncate(sv)),
                            16 => @as(i16, @truncate(sv)),
                            32 => @as(i32, @truncate(sv)),
                            else => sv,
                        };
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = extended } };
                    }
                },
                .cmp => |i| {
                    const lc = constOf(const_val, i.lhs);
                    const rc = constOf(const_val, i.rhs);
                    if (lc != null and rc != null) {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = evalCmp(i.cond, lc.?, rc.?) } };
                    } else if (rc) |rv| {
                        if (fitsU12(rv)) |imm| {
                            inst = .{ .cmp_imm = .{ .dst = i.dst, .cond = i.cond, .lhs = i.lhs, .imm = imm } };
                        }
                    } else if (lc) |lv| {
                        if (fitsU12(lv)) |imm| {
                            inst = .{ .cmp_imm = .{ .dst = i.dst, .cond = i.cond.swapOperands(), .lhs = i.rhs, .imm = imm } };
                        }
                    }
                },
                .neg_wrap => |i| {
                    if (constOf(const_val, i.src)) |sv| {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = 0 -% sv } };
                    }
                },
                .bit_not => |i| {
                    if (constOf(const_val, i.src)) |sv| {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = ~sv } };
                    }
                },
                .check_narrow => |i| {
                    if (constOf(const_val, i.src)) |sv| {
                        const fits = if (i.is_signed) switch (i.bits) {
                            8 => sv >= std.math.minInt(i8) and sv <= std.math.maxInt(i8),
                            16 => sv >= std.math.minInt(i16) and sv <= std.math.maxInt(i16),
                            32 => sv >= std.math.minInt(i32) and sv <= std.math.maxInt(i32),
                            else => true,
                        } else switch (i.bits) {
                            8 => sv >= 0 and sv <= std.math.maxInt(u8),
                            16 => sv >= 0 and sv <= std.math.maxInt(u16),
                            32 => sv >= 0 and sv <= std.math.maxInt(u32),
                            else => true,
                        };
                        if (fits) {
                            inst = .{ .const_i64 = .{ .dst = i.dst, .value = sv } };
                        }
                    }
                },
                .cmp128 => |i| {
                    const a_lo_val = constOf(const_val, i.a_lo);
                    const ahi = constOf(const_val, i.a_hi);
                    const blo = constOf(const_val, i.b_lo);
                    const bhi = constOf(const_val, i.b_hi);
                    if (a_lo_val != null and ahi != null and blo != null and bhi != null) {
                        const au: u128 = @as(u128, @as(u64, @bitCast(a_lo_val.?))) | (@as(u128, @as(u64, @bitCast(ahi.?))) << 64);
                        const bu: u128 = @as(u128, @as(u64, @bitCast(blo.?))) | (@as(u128, @as(u64, @bitCast(bhi.?))) << 64);
                        const as_: i128 = @bitCast(au);
                        const bs_: i128 = @bitCast(bu);
                        const res = switch (i.cond) {
                            .eq => au == bu,
                            .ne => au != bu,
                            .lt_s => as_ < bs_,
                            .le_s => as_ <= bs_,
                            .gt_s => as_ > bs_,
                            .ge_s => as_ >= bs_,
                            .lt_u => au < bu,
                            .le_u => au <= bu,
                            .gt_u => au > bu,
                            .ge_u => au >= bu,
                        };
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = if (res) 1 else 0 } };
                    }
                },
                .cmp_imm => |i| {
                    if (constOf(const_val, i.lhs)) |lv| {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = evalCmp(i.cond, lv, @as(i64, i.imm)) } };
                    } else if (i.imm == 0 and isKnownBool(local_bools[0..local_bool_count], const_val, i.lhs)) {
                        // Z3 #306: Redundant boolean normalization `cmp_imm(.ne/.eq, b, 0)` when `b` is known 0/1.
                        if (i.cond == .ne) {
                            inst = .{ .mov = .{ .dst = i.dst, .src = i.lhs } };
                        } else if (i.cond == .eq) {
                            inst = .{ .bit_xor_imm = .{ .dst = i.dst, .lhs = i.lhs, .imm = 1 } };
                        }
                    }
                },
                .select => |i| {
                    if (i.true_val == i.false_val) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.true_val } };
                    } else {
                        const lc = constOf(const_val, i.lhs);
                        const rc = constOf(const_val, i.rhs);
                        if (lc != null and rc != null) {
                            const taken = evalCmp(i.cond, lc.?, rc.?) != 0;
                            inst = .{ .mov = .{ .dst = i.dst, .src = if (taken) i.true_val else i.false_val } };
                        }
                    }
                },
                .select_imm => |i| {
                    if (i.true_val == i.false_val) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.true_val } };
                    } else if (constOf(const_val, i.lhs)) |lv| {
                        const taken = evalCmp(i.cond, lv, @as(i64, i.imm)) != 0;
                        inst = .{ .mov = .{ .dst = i.dst, .src = if (taken) i.true_val else i.false_val } };
                    } else if (i.imm == 0 and (i.cond == .ne or i.cond == .eq)) {
                        // Z3 #306: Fuse `c = cmp(cond, x, y); select_imm(.ne/.eq, c, 0, t, f)` -> `select(cond, x, y, t, f)`.
                        for (local_cmps[0..local_cmp_count]) |lc| {
                            if (lc.dst == i.lhs) {
                                const fused_cond = if (i.cond == .ne) lc.cond else lc.cond.invert();
                                if (lc.rhs) |rr| {
                                    inst = .{ .select = .{
                                        .dst = i.dst,
                                        .cond = fused_cond,
                                        .lhs = lc.lhs,
                                        .rhs = rr,
                                        .true_val = i.true_val,
                                        .false_val = i.false_val,
                                    } };
                                } else if (lc.imm) |imm| {
                                    inst = .{ .select_imm = .{
                                        .dst = i.dst,
                                        .cond = fused_cond,
                                        .lhs = lc.lhs,
                                        .imm = imm,
                                        .true_val = i.true_val,
                                        .false_val = i.false_val,
                                    } };
                                }
                                break;
                            }
                        }
                    }
                },
                .select_bit => |i| {
                    if (i.on_set == i.on_clear) {
                        inst = .{ .mov = .{ .dst = i.dst, .src = i.on_set } };
                    }
                },
                .add_imm => |i| {
                    if (constOf(const_val, i.lhs)) |lv| {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lv +% @as(i64, i.imm) } };
                    }
                },
                .sub_imm => |i| {
                    if (constOf(const_val, i.lhs)) |lv| {
                        inst = .{ .const_i64 = .{ .dst = i.dst, .value = lv -% @as(i64, i.imm) } };
                    }
                },
                .cmp_trap => |i| {
                    // Z3 #313: Elide provably-safe shifted range check `cmp_trap(.gt_u, sub_wrap(zext(W), min_ok), range)`
                    // when `min_ok <= 0` and `(1<<W)-1 - min_ok <= range` (e.g. `closure_pipe` `map` `r.tag.to_i64() * 7`!).
                    if (i.cond == .gt_u) {
                        if (constOf(const_val, i.rhs)) |rv| {
                            const range_u: u64 = @bitCast(rv);
                            var safe_zext_range = false;
                            for (local_zext_subs[0..local_zext_sub_count]) |zs| {
                                if (zs.dst == i.lhs and zs.min_ok <= 0) {
                                    const max_x: u64 = (@as(u64, 1) << @intCast(zs.bits)) - 1;
                                    const max_shifted: u64 = max_x -% @as(u64, @bitCast(zs.min_ok));
                                    if (max_shifted <= range_u and zs.min_ok != std.math.minInt(i64) and
                                        @as(u64, @intCast(-zs.min_ok)) <= range_u)
                                    {
                                        safe_zext_range = true;
                                    }
                                    break;
                                }
                            }
                            if (safe_zext_range) continue;
                        }
                    }
                },
                .store_stack => |i| {
                    if (!i.kind.isFloat() and func.vregClass(i.value) == .gpr and
                        i.value.index() < def_count.len and def_count[i.value.index()] > 1)
                    {
                        if (constOf(const_val, i.value)) |sv| {
                            if (sv >= -65535 and sv <= 65535) {
                                const fresh = func.newVReg();
                                try new_insts.append(func.allocator, .{ .const_i64 = .{ .dst = fresh, .value = sv } });
                                inst = .{ .store_stack = .{
                                    .slot_offset = i.slot_offset,
                                    .value = fresh,
                                    .kind = i.kind,
                                } };
                            }
                        }
                    }
                },
                .const_i64,
                .const_f64,
                .const_f32,
                .add_shl_imm,
                .sub_shl_imm,
                .umulh,
                .smulh,
                .sdiv_trap,
                .srem_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
                .add_wrap128,
                .sub_wrap128,
                .sadd_trap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .sneg_trap,
                .sabs_trap,
                .shl_imm,
                .lsr_imm,
                .asr_imm,
                .ror_imm,
                .madd,
                .msub,
                .clz,
                .ctz,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .fcmp,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .small_str_is_inline,
                .small_str_len,
                .stack_addr,
                .load_caller_arg,
                .caller_arg_addr,
                .load_addr,
                .load_mem,
                .store_mem,
                .load_mem_idx,
                .store_mem_idx,
                .load_stack,
                .load64,
                .store64,
                .call_direct,
                .call_rc_helper,
                .call_builtin,
                .call_runtime_symbol,
                .call_indirect,
                .vmov,
                .vconst,
                .vload128,
                .vstore128,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                => {},
            }

            // Maintain local known-boolean, known-cmp, and known-zext facts inside `blk`.
            const ops_track = inst.operands();
            if (ops_track.def_count > 0) {
                if (local_bool_count > 0) {
                    var wi: usize = 0;
                    for (local_bools[0..local_bool_count]) |bv| {
                        var clob = false;
                        for (ops_track.defSlice()) |d| {
                            if (d == bv) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            local_bools[wi] = bv;
                            wi += 1;
                        }
                    }
                    local_bool_count = wi;
                }
                if (local_cmp_count > 0) {
                    var wi: usize = 0;
                    for (local_cmps[0..local_cmp_count]) |lc| {
                        var clob = false;
                        for (ops_track.defSlice()) |d| {
                            if (d == lc.dst or d == lc.lhs or (lc.rhs != null and d == lc.rhs.?)) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            local_cmps[wi] = lc;
                            wi += 1;
                        }
                    }
                    local_cmp_count = wi;
                }
                if (local_zext_count > 0) {
                    var wi: usize = 0;
                    for (local_zexts[0..local_zext_count]) |lz| {
                        var clob = false;
                        for (ops_track.defSlice()) |d| {
                            if (d == lz.dst) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            local_zexts[wi] = lz;
                            wi += 1;
                        }
                    }
                    local_zext_count = wi;
                }
                if (local_zext_sub_count > 0) {
                    var wi: usize = 0;
                    for (local_zext_subs[0..local_zext_sub_count]) |zs| {
                        var clob = false;
                        for (ops_track.defSlice()) |d| {
                            if (d == zs.dst) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            local_zext_subs[wi] = zs;
                            wi += 1;
                        }
                    }
                    local_zext_sub_count = wi;
                }
            }
            if (inst == .sub_wrap and local_zext_sub_count < local_zext_subs.len) {
                const sw = inst.sub_wrap;
                if (constOf(const_val, sw.rhs)) |min_v| {
                    for (local_zexts[0..local_zext_count]) |lz| {
                        if (lz.dst == sw.lhs) {
                            local_zext_subs[local_zext_sub_count] = .{ .dst = sw.dst, .bits = lz.bits, .min_ok = min_v };
                            local_zext_sub_count += 1;
                            break;
                        }
                    }
                }
            }
            switch (inst) {
                .cmp => |c| {
                    if (local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = c.dst;
                        local_bool_count += 1;
                    }
                    if (c.dst != c.lhs and c.dst != c.rhs and local_cmp_count < local_cmps.len) {
                        local_cmps[local_cmp_count] = .{ .dst = c.dst, .cond = c.cond, .lhs = c.lhs, .rhs = c.rhs, .imm = null };
                        local_cmp_count += 1;
                    }
                },
                .cmp_imm => |c| {
                    if (local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = c.dst;
                        local_bool_count += 1;
                    }
                    if (c.dst != c.lhs and local_cmp_count < local_cmps.len) {
                        local_cmps[local_cmp_count] = .{ .dst = c.dst, .cond = c.cond, .lhs = c.lhs, .rhs = null, .imm = c.imm };
                        local_cmp_count += 1;
                    }
                },
                .fcmp => |c| {
                    if (local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = c.dst;
                        local_bool_count += 1;
                    }
                },
                .cmp128 => |c| {
                    if (local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = c.dst;
                        local_bool_count += 1;
                    }
                },
                .const_i64 => |c| {
                    if ((c.value == 0 or c.value == 1) and local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = c.dst;
                        local_bool_count += 1;
                    }
                },
                .bit_xor_imm => |x| {
                    if (x.imm == 1 and isKnownBool(local_bools[0..local_bool_count], const_val, x.lhs) and local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = x.dst;
                        local_bool_count += 1;
                    }
                },
                .select => |sel| {
                    if (isKnownBool(local_bools[0..local_bool_count], const_val, sel.true_val) and
                        isKnownBool(local_bools[0..local_bool_count], const_val, sel.false_val) and
                        local_bool_count < local_bools.len)
                    {
                        local_bools[local_bool_count] = sel.dst;
                        local_bool_count += 1;
                    }
                },
                .select_imm => |sel| {
                    if (isKnownBool(local_bools[0..local_bool_count], const_val, sel.true_val) and
                        isKnownBool(local_bools[0..local_bool_count], const_val, sel.false_val) and
                        local_bool_count < local_bools.len)
                    {
                        local_bools[local_bool_count] = sel.dst;
                        local_bool_count += 1;
                    }
                },
                .mov => |m| {
                    if (isKnownBool(local_bools[0..local_bool_count], const_val, m.src) and local_bool_count < local_bools.len) {
                        local_bools[local_bool_count] = m.dst;
                        local_bool_count += 1;
                    }
                },
                .zext => |z| {
                    if ((z.from_bits == 8 or z.from_bits == 16 or z.from_bits == 32) and local_zext_count < local_zexts.len) {
                        local_zexts[local_zext_count] = .{ .dst = z.dst, .bits = z.from_bits };
                        local_zext_count += 1;
                    }
                },
                .const_f64,
                .const_f32,
                .fmov,
                .add_wrap,
                .add_wrap32,
                .sub_wrap,
                .mul_wrap,
                .add_imm,
                .sub_imm,
                .add_shl_imm,
                .sub_shl_imm,
                .cmp_trap,
                .sadd_trap,
                .uadd_trap,
                .ssub_trap,
                .usub_trap,
                .umul_trap,
                .smul_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
                .udiv_trap,
                .urem_trap,
                .umulh,
                .smulh,
                .sdiv_trap,
                .srem_trap,
                .udiv_unchecked,
                .urem_unchecked,
                .add_wrap128,
                .sub_wrap128,
                .sadd_trap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .sneg_trap,
                .sabs_trap,
                .check_narrow,
                .bit_and,
                .bit_bic,
                .bit_or,
                .bit_xor,
                .bit_and_imm,
                .bit_or_imm,
                .shl,
                .lsr,
                .asr,
                .ror,
                .shl_imm,
                .lsr_imm,
                .asr_imm,
                .ror_imm,
                .madd,
                .msub,
                .neg_wrap,
                .bit_not,
                .clz,
                .ctz,
                .sext,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .small_str_is_inline,
                .small_str_len,
                .select_bit,
                .stack_addr,
                .load_caller_arg,
                .caller_arg_addr,
                .load_addr,
                .load_mem,
                .store_mem,
                .load_mem_idx,
                .store_mem_idx,
                .load_stack,
                .store_stack,
                .load64,
                .store64,
                .call_direct,
                .call_rc_helper,
                .call_builtin,
                .call_runtime_symbol,
                .call_indirect,
                .vmov,
                .vconst,
                .vload128,
                .vstore128,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                => {},
            }

            if (inst == .const_i64 and inst.const_i64.dst.index() < def_count.len and def_count[inst.const_i64.dst.index()] == 1) {
                const_val[inst.const_i64.dst.index()] = inst.const_i64.value;
            }
            if (inst == .mov and inst.mov.dst == inst.mov.src) continue;
            if (inst == .fmov and inst.fmov.dst == inst.fmov.src) continue;
            if (inst == .vmov and inst.vmov.dst == inst.vmov.src) continue;
            try new_insts.append(func.allocator, inst);
        }
        blk.insts.deinit(func.allocator);
        blk.insts = new_insts;
        rewriteTermUses(&blk.term, copy_src);
    }
}

fn fuseCompareBranches(
    func: *MachIR.Func,
    const_val: []const ?i64,
) void {
    for (func.blocks.items) |*blk| {
        switch (blk.term) {
            .branch_nz => |b| {
                if (constOf(const_val, b.cond)) |cv| {
                    blk.term = .{ .jump = if (cv != 0) b.if_nonzero else b.if_zero };
                    continue;
                }
                var target_vr = b.cond;
                var inverted = false;
                var idx: usize = blk.insts.items.len;
                var found_cmp: ?usize = null;
                while (idx > 0) {
                    idx -= 1;
                    const inst = blk.insts.items[idx];
                    switch (inst) {
                        .bit_xor => |x| {
                            if (x.dst == target_vr) {
                                if (constOf(const_val, x.rhs) == @as(?i64, 1)) {
                                    target_vr = x.lhs;
                                    inverted = !inverted;
                                    continue;
                                }
                                if (constOf(const_val, x.lhs) == @as(?i64, 1)) {
                                    target_vr = x.rhs;
                                    inverted = !inverted;
                                    continue;
                                }
                                break;
                            }
                        },
                        .bit_xor_imm => |x| {
                            if (x.dst == target_vr) {
                                if (x.imm == 1) {
                                    target_vr = x.lhs;
                                    inverted = !inverted;
                                    continue;
                                }
                                break;
                            }
                        },
                        .cmp, .cmp_imm, .fcmp, .bit_and_imm, .small_str_is_inline, .const_i64 => {
                            const d = inst.operands().defs[0];
                            if (d == target_vr) {
                                found_cmp = idx;
                                break;
                            }
                        },
                        .const_f64,
                        .const_f32,
                        .mov,
                        .fmov,
                        .add_wrap,
                        .add_wrap32,
                        .sub_wrap,
                        .mul_wrap,
                        .add_imm,
                        .sub_imm,
                        .add_shl_imm,
                        .sub_shl_imm,
                        .cmp_trap,
                        .sadd_trap,
                        .uadd_trap,
                        .ssub_trap,
                        .usub_trap,
                        .umul_trap,
                        .smul_trap,
                        .sadd_trap_imm,
                        .uadd_trap_imm,
                        .ssub_trap_imm,
                        .usub_trap_imm,
                        .udiv_trap,
                        .urem_trap,
                        .umulh,
                        .smulh,
                        .sdiv_trap,
                        .srem_trap,
                        .udiv_unchecked,
                        .urem_unchecked,
                        .add_wrap128,
                        .sub_wrap128,
                        .sadd_trap128,
                        .uadd_trap128,
                        .ssub_trap128,
                        .usub_trap128,
                        .cmp128,
                        .sneg_trap,
                        .sabs_trap,
                        .check_narrow,
                        .bit_and,
                        .bit_bic,
                        .bit_or,
                        .bit_or_imm,
                        .shl,
                        .lsr,
                        .asr,
                        .ror,
                        .shl_imm,
                        .lsr_imm,
                        .asr_imm,
                        .ror_imm,
                        .madd,
                        .msub,
                        .neg_wrap,
                        .bit_not,
                        .clz,
                        .ctz,
                        .zext,
                        .sext,
                        .fadd,
                        .fsub,
                        .fmul,
                        .fdiv,
                        .fneg,
                        .fabs,
                        .fsqrt,
                        .int_to_float,
                        .float_to_float,
                        .float_to_bits,
                        .bits_to_float,
                        .small_str_len,
                        .select,
                        .select_imm,
                        .select_bit,
                        .stack_addr,
                        .load_caller_arg,
                        .caller_arg_addr,
                        .load_addr,
                        .load_mem,
                        .store_mem,
                        .load_mem_idx,
                        .store_mem_idx,
                        .load_stack,
                        .store_stack,
                        .load64,
                        .store64,
                        .call_direct,
                        .call_rc_helper,
                        .call_builtin,
                        .call_runtime_symbol,
                        .call_indirect,
                        .vmov,
                        .vconst,
                        .vload128,
                        .vstore128,
                        .mem_copy,
                        .vsplat,
                        .vpack_f64x2,
                        .vfrom_u128,
                        .vto_u128,
                        .vextract_lane,
                        .vbitmask,
                        .vsum_lanes,
                        .vunop,
                        .vbinop,
                        .vbit_select,
                        .vext_imm,
                        .vshift,
                        => {
                            const ops = inst.operands();
                            var redefined = false;
                            for (ops.defSlice()) |d| {
                                if (d == target_vr) {
                                    redefined = true;
                                    break;
                                }
                            }
                            if (redefined) break;
                        },
                    }
                }
                if (found_cmp) |ci| {
                    if (blk.insts.items[ci] == .cmp) {
                        const c = blk.insts.items[ci].cmp;
                        if (!vregRedefinedAfter(blk.insts.items, ci + 1, c.lhs) and
                            !vregRedefinedAfter(blk.insts.items, ci + 1, c.rhs))
                        {
                            const cond = if (inverted) c.cond.invert() else c.cond;
                            blk.term = .{ .branch_cmp = .{
                                .cond = cond,
                                .lhs = c.lhs,
                                .rhs = c.rhs,
                                .if_true = b.if_nonzero,
                                .if_false = b.if_zero,
                            } };
                        }
                    } else if (blk.insts.items[ci] == .cmp_imm) {
                        const c = blk.insts.items[ci].cmp_imm;
                        if (!vregRedefinedAfter(blk.insts.items, ci + 1, c.lhs)) {
                            const cond = if (inverted) c.cond.invert() else c.cond;
                            var fused_bit = false;
                            if (c.imm == 0 and (cond == .eq or cond == .ne)) {
                                var bidx: usize = ci;
                                while (bidx > 0) {
                                    bidx -= 1;
                                    const bi = blk.insts.items[bidx];
                                    if (bi == .bit_and_imm and bi.bit_and_imm.dst == c.lhs) {
                                        const ba = bi.bit_and_imm;
                                        if (@popCount(ba.imm) == 1 and !vregRedefinedAfter(blk.insts.items, bidx + 1, ba.lhs)) {
                                            blk.term = .{ .branch_bit = .{
                                                .lhs = ba.lhs,
                                                .bit = @intCast(@ctz(ba.imm)),
                                                .if_set = if (cond == .ne) b.if_nonzero else b.if_zero,
                                                .if_clear = if (cond == .eq) b.if_nonzero else b.if_zero,
                                            } };
                                            fused_bit = true;
                                        }
                                        break;
                                    }
                                    var redef = false;
                                    for (bi.operands().defSlice()) |d| {
                                        if (d == c.lhs) {
                                            redef = true;
                                            break;
                                        }
                                    }
                                    if (redef) break;
                                }
                            }
                            if (!fused_bit) {
                                if (c.imm == 0 and (cond == .eq or cond == .ne)) {
                                    blk.term = .{ .branch_nz = .{
                                        .cond = c.lhs,
                                        .if_nonzero = if (cond == .ne) b.if_nonzero else b.if_zero,
                                        .if_zero = if (cond == .eq) b.if_nonzero else b.if_zero,
                                    } };
                                } else {
                                    blk.term = .{ .branch_cmp_imm = .{
                                        .cond = cond,
                                        .lhs = c.lhs,
                                        .imm = @as(i64, c.imm),
                                        .if_true = b.if_nonzero,
                                        .if_false = b.if_zero,
                                    } };
                                }
                            }
                        }
                    } else if (blk.insts.items[ci] == .bit_and_imm) {
                        const ba = blk.insts.items[ci].bit_and_imm;
                        if (@popCount(ba.imm) == 1 and !vregRedefinedAfter(blk.insts.items, ci + 1, ba.lhs)) {
                            const bit: u6 = @intCast(@ctz(ba.imm));
                            blk.term = .{ .branch_bit = .{
                                .lhs = ba.lhs,
                                .bit = bit,
                                .if_set = if (inverted) b.if_zero else b.if_nonzero,
                                .if_clear = if (inverted) b.if_nonzero else b.if_zero,
                            } };
                        }
                    } else if (blk.insts.items[ci] == .const_i64) {
                        // Z3 #328(a): Intra-block constant branch folding (works even when `def_count > 1`,
                        // e.g. loop-carried `done = 0; cbnz done` in `dict_100k`!).
                        const cv_val = blk.insts.items[ci].const_i64.value;
                        const nz = (cv_val != 0) != inverted;
                        blk.term = .{ .jump = if (nz) b.if_nonzero else b.if_zero };
                    } else if (blk.insts.items[ci] == .small_str_is_inline) {
                        // Z3 #326: `small_str_is_inline(w2)` is `(w2 >> 63) != 0` == bit 63 (`TBNZ`/`BT`).
                        const ssi = blk.insts.items[ci].small_str_is_inline;
                        if (!vregRedefinedAfter(blk.insts.items, ci + 1, ssi.word2)) {
                            blk.term = .{ .branch_bit = .{
                                .lhs = ssi.word2,
                                .bit = 63,
                                .if_set = if (inverted) b.if_zero else b.if_nonzero,
                                .if_clear = if (inverted) b.if_nonzero else b.if_zero,
                            } };
                        }
                    } else if (blk.insts.items[ci] == .fcmp) {
                        const c = blk.insts.items[ci].fcmp;
                        if (!vregRedefinedAfter(blk.insts.items, ci + 1, c.lhs) and
                            !vregRedefinedAfter(blk.insts.items, ci + 1, c.rhs))
                        {
                            // Preserve exact IEEE-754 NaN semantics via `invert_result` rather
                            // than swapping `CondKind`!
                            blk.term = .{ .branch_fcmp = .{
                                .cond = c.cond,
                                .lhs = c.lhs,
                                .rhs = c.rhs,
                                .is_f32 = c.is_f32,
                                .invert_result = inverted,
                                .if_true = b.if_nonzero,
                                .if_false = b.if_zero,
                            } };
                        }
                    }
                }
            },
            .branch_cmp => |b| {
                const lc = constOf(const_val, b.lhs);
                const rc = constOf(const_val, b.rhs);
                if (lc != null and rc != null) {
                    const taken = evalCmp(b.cond, lc.?, rc.?) != 0;
                    blk.term = .{ .jump = if (taken) b.if_true else b.if_false };
                } else if (rc) |rv| {
                    if (rv >= -4095 and rv <= 4095) {
                        blk.term = .{ .branch_cmp_imm = .{
                            .cond = b.cond,
                            .lhs = b.lhs,
                            .imm = rv,
                            .if_true = b.if_true,
                            .if_false = b.if_false,
                        } };
                    }
                } else if (lc) |lv| {
                    if (lv >= -4095 and lv <= 4095) {
                        blk.term = .{ .branch_cmp_imm = .{
                            .cond = b.cond.swapOperands(),
                            .lhs = b.rhs,
                            .imm = lv,
                            .if_true = b.if_true,
                            .if_false = b.if_false,
                        } };
                    }
                }
            },
            .branch_cmp_imm => |b| {
                var local_const: ?i64 = constOf(const_val, b.lhs);
                if (local_const == null) {
                    var cidx: usize = blk.insts.items.len;
                    while (cidx > 0) {
                        cidx -= 1;
                        const ci_inst = blk.insts.items[cidx];
                        if (ci_inst == .const_i64 and ci_inst.const_i64.dst == b.lhs) {
                            local_const = ci_inst.const_i64.value;
                            break;
                        }
                        var redef = false;
                        for (ci_inst.operands().defSlice()) |d| {
                            if (d == b.lhs) {
                                redef = true;
                                break;
                            }
                        }
                        if (redef) break;
                    }
                }
                if (local_const) |lv| {
                    const taken = evalCmp(b.cond, lv, b.imm) != 0;
                    blk.term = .{ .jump = if (taken) b.if_true else b.if_false };
                } else if (b.imm == 0 and (b.cond == .eq or b.cond == .ne)) {
                    const nz_tgt = if (b.cond == .ne) b.if_true else b.if_false;
                    const z_tgt = if (b.cond == .eq) b.if_true else b.if_false;
                    var fused_bit = false;
                    var idx: usize = blk.insts.items.len;
                    while (idx > 0) {
                        idx -= 1;
                        const inst = blk.insts.items[idx];
                        if (inst == .bit_and_imm and inst.bit_and_imm.dst == b.lhs) {
                            const ba = inst.bit_and_imm;
                            if (@popCount(ba.imm) == 1 and !vregRedefinedAfter(blk.insts.items, idx + 1, ba.lhs)) {
                                blk.term = .{ .branch_bit = .{
                                    .lhs = ba.lhs,
                                    .bit = @intCast(@ctz(ba.imm)),
                                    .if_set = nz_tgt,
                                    .if_clear = z_tgt,
                                } };
                                fused_bit = true;
                            }
                            break;
                        }
                        const ops = inst.operands();
                        var redef = false;
                        for (ops.defSlice()) |d| {
                            if (d == b.lhs) {
                                redef = true;
                                break;
                            }
                        }
                        if (redef) break;
                    }
                    if (!fused_bit) {
                        blk.term = .{ .branch_nz = .{
                            .cond = b.lhs,
                            .if_nonzero = nz_tgt,
                            .if_zero = z_tgt,
                        } };
                    }
                }
            },
            .branch_bit => |b| {
                if (constOf(const_val, b.lhs)) |lv| {
                    const lu: u64 = @bitCast(lv);
                    const set = ((lu >> b.bit) & 1) != 0;
                    blk.term = .{ .jump = if (set) b.if_set else b.if_clear };
                }
            },
            .jump_table => |jt| {
                if (constOf(const_val, jt.lhs)) |lv| {
                    const idx_u: u64 = @as(u64, @bitCast(lv)) -% @as(u64, @bitCast(jt.min_val));
                    const target = if (idx_u < jt.targets_len)
                        func.jumpTableTargets(jt.targets_start, jt.targets_len)[@intCast(idx_u)]
                    else
                        jt.default_block;
                    blk.term = .{ .jump = target };
                }
            },
            .branch_fcmp, .jump, .ret, .tail_call, .trap => {},
        }
    }
}

/// Z3 #331: Jump-thread `.jump -> J` when `J` is an empty block ending in `branch_nz` or
/// `branch_cmp_imm` and the predecessor block `B` just defined the tested VReg as a constant
/// (`const_i64`) or boolean comparison (`cmp` / `cmp_imm` producing `{0, 1}`). Collapses
/// `list_is_unique` diamonds (`dict_100k`, `sort_100k`, `closure_pipe`, `nbody_f64`) into
/// straight-line short-circuit branches with zero taken branches on the fast path!
fn threadConstBranchJumps(func: *MachIR.Func) void {
    const n = func.blocks.items.len;
    if (n < 2) return;
    for (func.blocks.items, 0..) |*blk, bi| {
        if (blk.term != .jump) continue;
        const tgt = blk.term.jump;
        if (tgt.index() == bi or tgt.index() >= n) continue;
        const jblk = &func.blocks.items[tgt.index()];
        if (jblk.insts.items.len != 0) continue;

        const TestKind = struct {
            vr: MachIR.VReg,
            is_nz: bool,
            cond: MachIR.CondKind,
            imm: i64,
            t_blk: MachIR.BlockId,
            f_blk: MachIR.BlockId,
        };
        if (jblk.term == .branch_cmp) {
            // Z3 #342(b): Thread `.jump -> J` when `J` is `branch_cmp` against an unsigned-zero
            // operand defined as `0` in `blk` (`x <u 0` always false, `x >=u 0` always true,
            // `0 >u x` always false, `0 <=u x` always true (e.g. `dijkstra_512` relax OOB arm!).
            const bc = jblk.term.branch_cmp;
            const check_rhs = (bc.cond == .lt_u or bc.cond == .ge_u);
            const check_lhs = (bc.cond == .gt_u or bc.cond == .le_u);
            if (check_rhs or check_lhs) {
                const target_vr = if (check_rhs) bc.rhs else bc.lhs;
                var idx_z: usize = blk.insts.items.len;
                while (idx_z > 0) {
                    idx_z -= 1;
                    const zinst = blk.insts.items[idx_z];
                    if (zinst == .const_i64 and zinst.const_i64.dst == target_vr) {
                        if (zinst.const_i64.value == 0) {
                            const always_true = (bc.cond == .ge_u or bc.cond == .le_u);
                            blk.term = .{ .jump = if (always_true) bc.if_true else bc.if_false };
                        }
                        break;
                    }
                    var redef_z = false;
                    for (zinst.operands().defSlice()) |d| {
                        if (d == target_vr) {
                            redef_z = true;
                            break;
                        }
                    }
                    if (redef_z) break;
                }
            }
            continue;
        }
        const test_info: TestKind = switch (jblk.term) {
            .branch_nz => |b| .{
                .vr = b.cond,
                .is_nz = true,
                .cond = .ne,
                .imm = 0,
                .t_blk = b.if_nonzero,
                .f_blk = b.if_zero,
            },
            .branch_cmp_imm => |b| .{
                .vr = b.lhs,
                .is_nz = false,
                .cond = b.cond,
                .imm = b.imm,
                .t_blk = b.if_true,
                .f_blk = b.if_false,
            },
            .jump, .branch_cmp, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => continue,
        };

        var idx: usize = blk.insts.items.len;
        while (idx > 0) {
            idx -= 1;
            const inst = blk.insts.items[idx];
            if (inst == .const_i64 and inst.const_i64.dst == test_info.vr) {
                const v = inst.const_i64.value;
                const taken = if (test_info.is_nz) (v != 0) else (evalCmp(test_info.cond, v, test_info.imm) != 0);
                blk.term = .{ .jump = if (taken) test_info.t_blk else test_info.f_blk };
                break;
            }
            if ((inst == .cmp_imm and inst.cmp_imm.dst == test_info.vr) or
                (inst == .cmp and inst.cmp.dst == test_info.vr))
            {
                // `cmp` / `cmp_imm` always produces `0` or `1`: map `J`'s test to exact boolean sense.
                const sense: ?bool = if (test_info.is_nz)
                    true
                else if (test_info.imm == 1 and test_info.cond == .eq)
                    true
                else if (test_info.imm == 1 and test_info.cond == .ne)
                    false
                else if (test_info.imm == 0 and test_info.cond == .ne)
                    true
                else if (test_info.imm == 0 and test_info.cond == .eq)
                    false
                else
                    null;
                if (sense) |is_direct| {
                    const t_out = if (is_direct) test_info.t_blk else test_info.f_blk;
                    const f_out = if (is_direct) test_info.f_blk else test_info.t_blk;
                    if (inst == .cmp_imm) {
                        const c = inst.cmp_imm;
                        if (!vregRedefinedAfter(blk.insts.items, idx + 1, c.lhs)) {
                            blk.term = .{ .branch_cmp_imm = .{
                                .cond = c.cond,
                                .lhs = c.lhs,
                                .imm = @as(i64, c.imm),
                                .if_true = t_out,
                                .if_false = f_out,
                            } };
                        }
                    } else {
                        const c = inst.cmp;
                        if (!vregRedefinedAfter(blk.insts.items, idx + 1, c.lhs) and
                            !vregRedefinedAfter(blk.insts.items, idx + 1, c.rhs))
                        {
                            blk.term = .{ .branch_cmp = .{
                                .cond = c.cond,
                                .lhs = c.lhs,
                                .rhs = c.rhs,
                                .if_true = t_out,
                                .if_false = f_out,
                            } };
                        }
                    }
                }
                break;
            }
            var redef = false;
            for (inst.operands().defSlice()) |d| {
                if (d == test_info.vr) {
                    redef = true;
                    break;
                }
            }
            if (redef) break;
        }
    }
}

fn vregRedefinedAfter(insts: []const MachIR.Inst, start_idx: usize, vr: MachIR.VReg) bool {
    for (insts[start_idx..]) |inst| {
        const ops = inst.operands();
        for (ops.defSlice()) |d| {
            if (d == vr) return true;
        }
    }
    return false;
}

const DiamondArm = struct {
    dst: MachIR.VReg,
    val: MachIR.VReg,
    join_block: MachIR.BlockId,
    hoist_const: ?struct { dst: MachIR.VReg, value: i64 } = null,
    direct_const: ?i64 = null,
};

fn matchDiamondArm(blk: *const MachIR.Block, def_count: []const u32) ?DiamondArm {
    const join_block = switch (blk.term) {
        .jump => |j| j,
        .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => return null,
    };
    if (blk.insts.items.len == 1) {
        if (blk.insts.items[0] == .mov) {
            const m = blk.insts.items[0].mov;
            return .{ .dst = m.dst, .val = m.src, .join_block = join_block };
        }
        if (blk.insts.items[0] == .const_i64) {
            const c = blk.insts.items[0].const_i64;
            return .{ .dst = c.dst, .val = .none, .join_block = join_block, .direct_const = c.value };
        }
        return null;
    }
    if (blk.insts.items.len == 2) {
        if (blk.insts.items[0] == .const_i64 and blk.insts.items[1] == .mov) {
            const c = blk.insts.items[0].const_i64;
            const m = blk.insts.items[1].mov;
            if (m.src == c.dst and c.dst != m.dst and c.dst.index() < def_count.len and def_count[c.dst.index()] == 1) {
                return .{
                    .dst = m.dst,
                    .val = c.dst,
                    .join_block = join_block,
                    .hoist_const = .{ .dst = c.dst, .value = c.value },
                    .direct_const = c.value,
                };
            }
        }
    }
    return null;
}

const LoadDiamondArm = struct {
    dst: MachIR.VReg,
    base: MachIR.VReg,
    index: MachIR.VReg,
    scale: u2,
    kind: MachIR.MemKind,
    join_block: MachIR.BlockId,
};

fn matchLoadDiamondArm(blk: *const MachIR.Block) ?LoadDiamondArm {
    const join_block = switch (blk.term) {
        .jump => |j| j,
        .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => return null,
    };
    if (blk.insts.items.len == 1 and blk.insts.items[0] == .load_mem_idx) {
        const ld = blk.insts.items[0].load_mem_idx;
        return .{
            .dst = ld.dst,
            .base = ld.base,
            .index = ld.index,
            .scale = ld.scale,
            .kind = ld.kind,
            .join_block = join_block,
        };
    }
    if (blk.insts.items.len == 2 and blk.insts.items[0] == .mov and blk.insts.items[1] == .load_mem_idx) {
        const m = blk.insts.items[0].mov;
        const ld = blk.insts.items[1].load_mem_idx;
        if (ld.base == m.dst and m.dst != ld.index) {
            return .{
                .dst = ld.dst,
                .base = m.src,
                .index = ld.index,
                .scale = ld.scale,
                .kind = ld.kind,
                .join_block = join_block,
            };
        }
    }
    return null;
}

/// Z3 #298: Signed range-check folding (`(x <s lo) || (x >s hi)` <-> `(x - lo) >u (hi - lo)`).
/// Folds two consecutive signed bounds branches on the same VReg into a single unsigned range
/// check so `ifConvertDiamonds` can convert the resulting single-condition diamond to branchless
/// `select` (eliminates 4 unpredictable branches per pair in `aoc_parse_160k`'s `is_safe` loop!).
fn foldRangeChecks(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    if (n < 2) return;

    const pred_counts = try allocator.alloc(u32, n);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    pred_counts[0] = 1;
    for (func.blocks.items) |blk| {
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &sbuf)) |s| pred_counts[s.index()] +|= 1;
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |t| {
                pred_counts[t.index()] +|= 1;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (blk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| pred_counts[tb.index()] +|= 1;
        }
    }

    const BoundCheck = struct {
        lhs: MachIR.VReg,
        is_lo: bool, // true => `x <s bound` goes to `oob`, false => `x >s bound` goes to `oob`
        bound: i64,
        oob: MachIR.BlockId,
        cont: MachIR.BlockId,
    };
    const extractBound = struct {
        fn get(term: MachIR.Terminator) ?BoundCheck {
            if (term != .branch_cmp_imm) return null;
            const b = term.branch_cmp_imm;
            if (b.if_true == b.if_false) return null;
            return switch (b.cond) {
                .lt_s => .{ .lhs = b.lhs, .is_lo = true, .bound = b.imm, .oob = b.if_true, .cont = b.if_false },
                .le_s => if (b.imm < std.math.maxInt(i64))
                    .{ .lhs = b.lhs, .is_lo = true, .bound = b.imm + 1, .oob = b.if_true, .cont = b.if_false }
                else
                    null,
                .gt_s => .{ .lhs = b.lhs, .is_lo = false, .bound = b.imm, .oob = b.if_true, .cont = b.if_false },
                .ge_s => if (b.imm > std.math.minInt(i64))
                    .{ .lhs = b.lhs, .is_lo = false, .bound = b.imm - 1, .oob = b.if_true, .cont = b.if_false }
                else
                    null,
                .eq, .ne, .lt_u, .le_u, .gt_u, .ge_u => null,
            };
        }
    }.get;

    for (func.blocks.items, 0..) |*blk, bi| {
        const b1 = extractBound(blk.term) orelse continue;
        const ci = b1.cont.index();
        if (ci == bi or ci >= n or pred_counts[ci] != 1) continue;
        const cblk = &func.blocks.items[ci];
        if (cblk.insts.items.len != 0) continue;
        const b2 = extractBound(cblk.term) orelse continue;
        if (b2.lhs != b1.lhs or b2.is_lo == b1.is_lo or b2.oob != b1.oob) continue;

        const lo: i64 = if (b1.is_lo) b1.bound else b2.bound;
        const hi: i64 = if (b1.is_lo) b2.bound else b1.bound;
        if (lo > hi) continue;
        const span_u: u64 = @as(u64, @bitCast(hi)) -% @as(u64, @bitCast(lo));
        if (span_u > 4095) continue;
        if (lo < -4095 or lo > 4095) continue;

        const shifted = func.newVReg();
        if (lo > 0) {
            try blk.insts.append(func.allocator, .{ .sub_imm = .{
                .dst = shifted,
                .lhs = b1.lhs,
                .imm = @intCast(lo),
            } });
        } else if (lo < 0) {
            try blk.insts.append(func.allocator, .{ .add_imm = .{
                .dst = shifted,
                .lhs = b1.lhs,
                .imm = @intCast(-lo),
            } });
        } else {
            try blk.insts.append(func.allocator, .{ .mov = .{
                .dst = shifted,
                .src = b1.lhs,
            } });
        }
        blk.term = .{ .branch_cmp_imm = .{
            .cond = .gt_u,
            .lhs = shifted,
            .imm = @intCast(span_u),
            .if_true = b1.oob,
            .if_false = b2.cont,
        } };
    }
}

fn ifConvertDiamonds(
    allocator: Allocator,
    func: *MachIR.Func,
    def_count: []const u32,
    const_val: []const ?i64,
) Allocator.Error!void {
    const n = func.blocks.items.len;
    const reachable = try allocator.alloc(bool, n);
    defer allocator.free(reachable);
    @memset(reachable, false);
    {
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        reachable[0] = true;
        try work.append(allocator, 0);
        var wi: usize = 0;
        while (wi < work.items.len) : (wi += 1) {
            const bi = work.items[wi];
            const b = &func.blocks.items[bi];
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(b.term, &sbuf)) |s| {
                const si = s.index();
                if (si < n and !reachable[si]) {
                    reachable[si] = true;
                    try work.append(allocator, @intCast(si));
                }
            }
            if (b.term == .jump_table) {
                const jt = b.term.jump_table;
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                    const si = tgt.index();
                    if (si < n and !reachable[si]) {
                        reachable[si] = true;
                        try work.append(allocator, @intCast(si));
                    }
                }
            }
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (b.insts.items) |inst| {
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    const si = tb.index();
                    if (si < n and !reachable[si]) {
                        reachable[si] = true;
                        try work.append(allocator, @intCast(si));
                    }
                }
            }
        }
    }

    const pred_counts = try allocator.alloc(u32, n);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    pred_counts[0] = 1; // entry block

    const vc: usize = func.vreg_count;
    const use_count = try allocator.alloc(u32, vc);
    defer allocator.free(use_count);
    @memset(use_count, 0);

    for (func.blocks.items, 0..) |blk, bi| {
        if (!reachable[bi]) continue;
        for (blk.insts.items) |inst| {
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (inst.trapBlocks(&tb_buf)) |tb| pred_counts[tb.index()] +|= 1;
            for (inst.operands().useSlice()) |u| {
                if (u != .none and u.index() < vc) use_count[u.index()] +|= 1;
            }
        }
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &succ_buf)) |s| pred_counts[s.index()] +|= 1;
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                pred_counts[tgt.index()] +|= 1;
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            if (t_uses[k] != .none and t_uses[k].index() < vc) use_count[t_uses[k].index()] +|= 1;
        }
    }

    var bi: usize = 0;
    while (bi < n) : (bi += 1) {
        if (!reachable[bi]) continue;
        // Z3 #282a: Guarded-trap speculative diamond if-conversion for `branch_bit`:
        // `if (bit) { cmp_trap(.gt_u, x, lim); t = add_shl_imm(x, x, 1); dst = uadd_trap_imm(t, 1) } else { dst = lsr_imm(x, s) }`
        // When `lim <= (2^64 - 1) / 3`, guard `x <u lim` to run both arms branchlessly + `select`,
        // falling back to the original cold branched arms if `x >=u lim`!
        if (func.blocks.items[bi].term == .branch_bit) {
            const bb = func.blocks.items[bi].term.branch_bit;
            const s_idx = bb.if_set.index();
            const c_idx = bb.if_clear.index();
            if (bb.if_set != bb.if_clear and s_idx < n and c_idx < n and
                s_idx != bi and c_idx != bi and
                pred_counts[s_idx] == 1 and pred_counts[c_idx] == 1)
            {
                const sblk = &func.blocks.items[s_idx];
                const cblk = &func.blocks.items[c_idx];
                if (sblk.term == .jump and cblk.term == .jump and sblk.term.jump == cblk.term.jump) {
                    // Match `cblk`: `lsr_imm(t, x, s)` optionally followed by `mov(dst, t)`.
                    const c_insts = cblk.insts.items;
                    const clr_match: ?struct { dst: MachIR.VReg, shift: u6 } = blk_c: {
                        if (c_insts.len == 1 and c_insts[0] == .lsr_imm and c_insts[0].lsr_imm.lhs == bb.lhs) {
                            break :blk_c .{ .dst = c_insts[0].lsr_imm.dst, .shift = c_insts[0].lsr_imm.shift };
                        }
                        if (c_insts.len == 2 and c_insts[0] == .lsr_imm and c_insts[0].lsr_imm.lhs == bb.lhs and
                            c_insts[1] == .mov and c_insts[1].mov.src == c_insts[0].lsr_imm.dst)
                        {
                            break :blk_c .{ .dst = c_insts[1].mov.dst, .shift = c_insts[0].lsr_imm.shift };
                        }
                        break :blk_c null;
                    };

                    // Match `sblk`: 0..2 `const_i64` + `cmp_trap(.gt_u, x, lim)` + `add_shl_imm(m, x, x, 1)` +
                    // `uadd_trap_imm(u, m, 1)` optionally followed by `mov(dst, u)`.
                    const s_insts = sblk.insts.items;
                    var si: usize = 0;
                    var local_lim_vr: MachIR.VReg = .none;
                    var local_lim_val: ?i64 = null;
                    while (si < s_insts.len and si < 2 and s_insts[si] == .const_i64) : (si += 1) {
                        local_lim_vr = s_insts[si].const_i64.dst;
                        local_lim_val = s_insts[si].const_i64.value;
                    }
                    const rem = s_insts.len - si;
                    if (clr_match != null and (rem == 3 or rem == 4) and
                        s_insts[si] == .cmp_trap and
                        s_insts[si + 1] == .add_shl_imm and
                        s_insts[si + 2] == .uadd_trap_imm)
                    {
                        const ct = s_insts[si].cmp_trap;
                        const ash = s_insts[si + 1].add_shl_imm;
                        const uai = s_insts[si + 2].uadd_trap_imm;
                        const s_dst: ?MachIR.VReg = if (rem == 3)
                            uai.dst
                        else if (s_insts[si + 3] == .mov and s_insts[si + 3].mov.src == uai.dst)
                            s_insts[si + 3].mov.dst
                        else
                            null;
                        const lim_c: ?i64 = if (ct.rhs == local_lim_vr) local_lim_val else constOf(const_val, ct.rhs);
                        if (s_dst != null and s_dst.? == clr_match.?.dst and
                            ct.cond == .gt_u and ct.lhs == bb.lhs and
                            lim_c != null and @as(u64, @bitCast(lim_c.?)) <= std.math.maxInt(u64) / 3 and
                            ash.lhs == bb.lhs and ash.rhs == bb.lhs and ash.shift == 1 and
                            uai.lhs == ash.dst and uai.imm == 1)
                        {
                            const join_blk = sblk.term.jump;
                            const orig_term = func.blocks.items[bi].term;
                            const guard_lim = func.newVReg();
                            try func.blocks.items[bi].insts.append(func.allocator, .{ .const_i64 = .{ .dst = guard_lim, .value = lim_c.? } });
                            const fast_blk = try func.newBlock(false);
                            const slow_blk = try func.newBlock(true);
                            func.blocks.items[bi].term = .{ .branch_cmp = .{
                                .cond = .lt_u,
                                .lhs = bb.lhs,
                                .rhs = guard_lim,
                                .if_true = fast_blk,
                                .if_false = slow_blk,
                            } };
                            func.blocks.items[slow_blk.index()].term = orig_term;

                            const even_v = func.newVReg();
                            const x_p1 = func.newVReg();
                            const x_sh1 = func.newVReg();
                            const odd_v = func.newVReg();
                            try func.appendInst(fast_blk, .{ .lsr_imm = .{ .dst = even_v, .lhs = bb.lhs, .shift = clr_match.?.shift } });
                            // Z3 #299: Tree-height reduction `(x + 1) + (x << 1) == 3*x + 1` (3c vs 4c on Apple Silicon).
                            try func.appendInst(fast_blk, .{ .add_imm = .{ .dst = x_p1, .lhs = bb.lhs, .imm = 1 } });
                            try func.appendInst(fast_blk, .{ .shl_imm = .{ .dst = x_sh1, .lhs = bb.lhs, .shift = 1 } });
                            try func.appendInst(fast_blk, .{ .add_wrap = .{ .dst = odd_v, .lhs = x_p1, .rhs = x_sh1 } });
                            try func.appendInst(fast_blk, .{ .select_bit = .{
                                .dst = clr_match.?.dst,
                                .lhs = bb.lhs,
                                .bit = bb.bit,
                                .on_set = odd_v,
                                .on_clear = even_v,
                            } });
                            func.blocks.items[fast_blk.index()].term = .{ .jump = join_blk };
                            continue;
                        }
                    }
                }
            }
        }

        const blk = &func.blocks.items[bi];
        const cond_info: ?struct {
            cond: MachIR.CondKind,
            lhs: MachIR.VReg,
            rhs: ?MachIR.VReg,
            imm: ?u12,
            t_blk: MachIR.BlockId,
            f_blk: MachIR.BlockId,
        } = switch (blk.term) {
            .branch_cmp => |b| .{
                .cond = b.cond,
                .lhs = b.lhs,
                .rhs = b.rhs,
                .imm = null,
                .t_blk = b.if_true,
                .f_blk = b.if_false,
            },
            .branch_cmp_imm => |b| if (fitsU12(b.imm)) |imm12| .{
                .cond = b.cond,
                .lhs = b.lhs,
                .rhs = null,
                .imm = imm12,
                .t_blk = b.if_true,
                .f_blk = b.if_false,
            } else null,
            .branch_nz => |b| .{
                .cond = .ne,
                .lhs = b.cond,
                .rhs = null,
                .imm = 0,
                .t_blk = b.if_nonzero,
                .f_blk = b.if_zero,
            },
            .branch_bit, .branch_fcmp, .jump_table, .jump, .ret, .tail_call, .trap => null,
        };
        const ci = cond_info orelse continue;
        if (ci.t_blk == ci.f_blk) continue;
        if (ci.t_blk.index() == bi or ci.f_blk.index() == bi) continue;

        // Z3 #282b + #298: 1-arm conditional `+1` (`if c { dst = uadd_trap_imm(dst, 1) }` or
        // `if c { t = uadd_trap_imm(dst, 1); dst = mov(t) }` -> `inc = cmp(c); dst = uadd_trap(dst, inc)`).
        const tryOneArmInc = struct {
            fn match(arm: *const MachIR.Block, join_tgt: MachIR.BlockId, uc: []const u32) ?struct { dst: MachIR.VReg, trap_block: ?MachIR.BlockId } {
                if (arm.term != .jump or arm.term.jump != join_tgt) return null;
                if (arm.insts.items.len == 1) {
                    const inst = arm.insts.items[0];
                    if (inst == .uadd_trap_imm) {
                        const u = inst.uadd_trap_imm;
                        if (u.dst == u.lhs and u.imm == 1) return .{ .dst = u.dst, .trap_block = u.trap_block };
                    } else if (inst == .add_imm) {
                        const a = inst.add_imm;
                        if (a.dst == a.lhs and a.imm == 1) return .{ .dst = a.dst, .trap_block = null };
                    }
                } else if (arm.insts.items.len == 2 and arm.insts.items[1] == .mov) {
                    const m = arm.insts.items[1].mov;
                    const inst = arm.insts.items[0];
                    if (inst == .uadd_trap_imm) {
                        const u = inst.uadd_trap_imm;
                        if (u.dst == m.src and u.lhs == m.dst and u.imm == 1 and
                            u.dst.index() < uc.len and uc[u.dst.index()] == 1)
                        {
                            return .{ .dst = m.dst, .trap_block = u.trap_block };
                        }
                    } else if (inst == .add_imm) {
                        const a = inst.add_imm;
                        if (a.dst == m.src and a.lhs == m.dst and a.imm == 1 and
                            a.dst.index() < uc.len and uc[a.dst.index()] == 1)
                        {
                            return .{ .dst = m.dst, .trap_block = null };
                        }
                    }
                }
                return null;
            }
        }.match;
        if (ci.t_blk.index() < n and pred_counts[ci.t_blk.index()] == 1) {
            if (tryOneArmInc(&func.blocks.items[ci.t_blk.index()], ci.f_blk, use_count)) |inc_info| {
                const inc_vr = func.newVReg();
                if (ci.rhs) |rhs| {
                    try blk.insts.append(func.allocator, .{ .cmp = .{ .dst = inc_vr, .cond = ci.cond, .lhs = ci.lhs, .rhs = rhs } });
                } else {
                    try blk.insts.append(func.allocator, .{ .cmp_imm = .{ .dst = inc_vr, .cond = ci.cond, .lhs = ci.lhs, .imm = ci.imm.? } });
                }
                if (inc_info.trap_block) |tb| {
                    try blk.insts.append(func.allocator, .{ .uadd_trap = .{ .dst = inc_info.dst, .lhs = inc_info.dst, .rhs = inc_vr, .trap_block = tb } });
                } else {
                    try blk.insts.append(func.allocator, .{ .add_wrap = .{ .dst = inc_info.dst, .lhs = inc_info.dst, .rhs = inc_vr } });
                }
                blk.term = .{ .jump = ci.f_blk };
                continue;
            }
        }
        if (ci.f_blk.index() < n and pred_counts[ci.f_blk.index()] == 1) {
            if (tryOneArmInc(&func.blocks.items[ci.f_blk.index()], ci.t_blk, use_count)) |inc_info| {
                const inc_vr = func.newVReg();
                if (ci.rhs) |rhs| {
                    try blk.insts.append(func.allocator, .{ .cmp = .{ .dst = inc_vr, .cond = ci.cond.invert(), .lhs = ci.lhs, .rhs = rhs } });
                } else {
                    try blk.insts.append(func.allocator, .{ .cmp_imm = .{ .dst = inc_vr, .cond = ci.cond.invert(), .lhs = ci.lhs, .imm = ci.imm.? } });
                }
                if (inc_info.trap_block) |tb| {
                    try blk.insts.append(func.allocator, .{ .uadd_trap = .{ .dst = inc_info.dst, .lhs = inc_info.dst, .rhs = inc_vr, .trap_block = tb } });
                } else {
                    try blk.insts.append(func.allocator, .{ .add_wrap = .{ .dst = inc_info.dst, .lhs = inc_info.dst, .rhs = inc_vr } });
                }
                blk.term = .{ .jump = ci.t_blk };
                continue;
            }
        }

        // Z3 #304 & #318: 1-arm scalar conditional assign (`if c { dst = val }` where the other branch jumps
        // directly to `join` OR through an empty `.jump` block to `join` -> `dst = select(c, val, dst)`,
        // making `aoc_parse_160k` `dec_ok` and `dijkstra_512` sift-down child-compare branchless!).
        const isEmptyJumpTo = struct {
            fn check(f: *const MachIR.Func, bid: MachIR.BlockId, target: MachIR.BlockId) bool {
                if (bid == target) return true;
                const b = &f.blocks.items[bid.index()];
                return b.insts.items.len == 0 and b.term == .jump and b.term.jump == target;
            }
        }.check;
        if (ci.t_blk.index() < n) {
            if (matchDiamondArm(&func.blocks.items[ci.t_blk.index()], def_count)) |t_arm| {
                if (isEmptyJumpTo(func, ci.f_blk, t_arm.join_block) and func.vregClass(t_arm.dst) == .gpr) {
                    var t_val = t_arm.val;
                    if (t_arm.hoist_const) |hc| {
                        if (pred_counts[ci.t_blk.index()] == 1) {
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = hc.dst, .value = hc.value } });
                        } else {
                            t_val = func.newVReg();
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = t_val, .value = hc.value } });
                        }
                    } else if (t_arm.direct_const) |dv| {
                        t_val = func.newVReg();
                        try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = t_val, .value = dv } });
                    }
                    if (ci.rhs) |rhs| {
                        try blk.insts.append(func.allocator, .{ .select = .{
                            .dst = t_arm.dst,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .rhs = rhs,
                            .true_val = t_val,
                            .false_val = t_arm.dst,
                        } });
                    } else {
                        try blk.insts.append(func.allocator, .{ .select_imm = .{
                            .dst = t_arm.dst,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .imm = ci.imm.?,
                            .true_val = t_val,
                            .false_val = t_arm.dst,
                        } });
                    }
                    blk.term = .{ .jump = t_arm.join_block };
                    continue;
                }
            }
        }
        if (ci.f_blk.index() < n) {
            if (matchDiamondArm(&func.blocks.items[ci.f_blk.index()], def_count)) |f_arm| {
                if (isEmptyJumpTo(func, ci.t_blk, f_arm.join_block) and func.vregClass(f_arm.dst) == .gpr) {
                    var f_val = f_arm.val;
                    if (f_arm.hoist_const) |hc| {
                        if (pred_counts[ci.f_blk.index()] == 1) {
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = hc.dst, .value = hc.value } });
                        } else {
                            f_val = func.newVReg();
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = f_val, .value = hc.value } });
                        }
                    } else if (f_arm.direct_const) |dv| {
                        f_val = func.newVReg();
                        try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = f_val, .value = dv } });
                    }
                    if (ci.rhs) |rhs| {
                        try blk.insts.append(func.allocator, .{ .select = .{
                            .dst = f_arm.dst,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .rhs = rhs,
                            .true_val = f_arm.dst,
                            .false_val = f_val,
                        } });
                    } else {
                        try blk.insts.append(func.allocator, .{ .select_imm = .{
                            .dst = f_arm.dst,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .imm = ci.imm.?,
                            .true_val = f_arm.dst,
                            .false_val = f_val,
                        } });
                    }
                    blk.term = .{ .jump = f_arm.join_block };
                    continue;
                }
            }
        }
        // Z3 #318: Pure 2-arm diamond (`mov`/`const_i64` -> `jump join`) even when one arm is shared
        // (`pred_counts > 1`, e.g. `dijkstra_512` sift-down child-compare where `else` is shared with `right >= n`!).
        if (ci.t_blk.index() < n and ci.f_blk.index() < n and
            (pred_counts[ci.t_blk.index()] != 1 or pred_counts[ci.f_blk.index()] != 1))
        {
            if (matchDiamondArm(&func.blocks.items[ci.t_blk.index()], def_count)) |t_arm| {
                if (matchDiamondArm(&func.blocks.items[ci.f_blk.index()], def_count)) |f_arm| {
                    if (t_arm.dst == f_arm.dst and t_arm.join_block == f_arm.join_block and func.vregClass(t_arm.dst) == .gpr) {
                        var t_val = t_arm.val;
                        var f_val = f_arm.val;
                        if (t_arm.hoist_const) |hc| {
                            t_val = func.newVReg();
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = t_val, .value = hc.value } });
                        } else if (t_arm.direct_const) |dv| {
                            t_val = func.newVReg();
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = t_val, .value = dv } });
                        }
                        if (f_arm.hoist_const) |hc| {
                            f_val = func.newVReg();
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = f_val, .value = hc.value } });
                        } else if (f_arm.direct_const) |dv| {
                            f_val = func.newVReg();
                            try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = f_val, .value = dv } });
                        }
                        if (ci.rhs) |rhs| {
                            try blk.insts.append(func.allocator, .{ .select = .{
                                .dst = t_arm.dst,
                                .cond = ci.cond,
                                .lhs = ci.lhs,
                                .rhs = rhs,
                                .true_val = t_val,
                                .false_val = f_val,
                            } });
                        } else {
                            try blk.insts.append(func.allocator, .{ .select_imm = .{
                                .dst = t_arm.dst,
                                .cond = ci.cond,
                                .lhs = ci.lhs,
                                .imm = ci.imm.?,
                                .true_val = t_val,
                                .false_val = f_val,
                            } });
                        }
                        blk.term = .{ .jump = t_arm.join_block };
                        continue;
                    }
                }
            }
        }

        // Z3 #305: Common-tail 1-arm conditional `+1` (`t_blk = [uadd_trap_imm(d, d, 1), tail...]` vs
        // `f_blk = [tail...]`) OR conditional `+val` (`uadd_trap(d, d, val)` / `add_wrap(d, d, val)`,
        // exact because `uadd_trap(d, 0)` never traps and returns `d` — e.g. `dijkstra_512` `sum` loop!).
        if (ci.t_blk.index() < n and ci.f_blk.index() < n and
            pred_counts[ci.t_blk.index()] == 1 and pred_counts[ci.f_blk.index()] == 1)
        {
            const tb_blk = &func.blocks.items[ci.t_blk.index()];
            const fb_blk = &func.blocks.items[ci.f_blk.index()];
            if (std.meta.eql(tb_blk.term, fb_blk.term)) {
                const matchHeadInc = struct {
                    fn check(f: *const MachIR.Func, longer: *const MachIR.Block, shorter: *const MachIR.Block) ?struct { dst: MachIR.VReg, val_vr: ?MachIR.VReg, trap_block: ?MachIR.BlockId } {
                        if (longer.insts.items.len != shorter.insts.items.len + 1) return null;
                        for (longer.insts.items[1..], shorter.insts.items) |la, sa| {
                            if (!std.meta.eql(la, sa)) return null;
                        }
                        const first = longer.insts.items[0];
                        if (first == .uadd_trap_imm and first.uadd_trap_imm.dst == first.uadd_trap_imm.lhs and first.uadd_trap_imm.imm == 1) {
                            return .{ .dst = first.uadd_trap_imm.dst, .val_vr = null, .trap_block = first.uadd_trap_imm.trap_block };
                        }
                        if (first == .add_imm and first.add_imm.dst == first.add_imm.lhs and first.add_imm.imm == 1) {
                            return .{ .dst = first.add_imm.dst, .val_vr = null, .trap_block = null };
                        }
                        if (first == .uadd_trap) {
                            const u = first.uadd_trap;
                            if (u.lhs == u.dst and u.rhs != u.dst and f.vregClass(u.dst) == .gpr and f.vregClass(u.rhs) == .gpr) {
                                return .{ .dst = u.dst, .val_vr = u.rhs, .trap_block = u.trap_block };
                            }
                            if (u.rhs == u.dst and u.lhs != u.dst and f.vregClass(u.dst) == .gpr and f.vregClass(u.lhs) == .gpr) {
                                return .{ .dst = u.dst, .val_vr = u.lhs, .trap_block = u.trap_block };
                            }
                        }
                        if (first == .add_wrap) {
                            const a = first.add_wrap;
                            if (a.lhs == a.dst and a.rhs != a.dst and f.vregClass(a.dst) == .gpr and f.vregClass(a.rhs) == .gpr) {
                                return .{ .dst = a.dst, .val_vr = a.rhs, .trap_block = null };
                            }
                            if (a.rhs == a.dst and a.lhs != a.dst and f.vregClass(a.dst) == .gpr and f.vregClass(a.lhs) == .gpr) {
                                return .{ .dst = a.dst, .val_vr = a.lhs, .trap_block = null };
                            }
                        }
                        return null;
                    }
                }.check;
                const emitHeadInc = struct {
                    fn emit(
                        f: *MachIR.Func,
                        b: *MachIR.Block,
                        cond: MachIR.CondKind,
                        lhs: MachIR.VReg,
                        rhs_opt: ?MachIR.VReg,
                        imm_opt: ?u12,
                        dst: MachIR.VReg,
                        val_opt: ?MachIR.VReg,
                        trap_blk: ?MachIR.BlockId,
                    ) Allocator.Error!void {
                        const addend_vr = f.newVReg();
                        if (val_opt) |val_vr| {
                            const z_vr = f.newVReg();
                            try b.insts.append(f.allocator, .{ .const_i64 = .{ .dst = z_vr, .value = 0 } });
                            if (rhs_opt) |rhs| {
                                try b.insts.append(f.allocator, .{ .select = .{
                                    .dst = addend_vr,
                                    .cond = cond,
                                    .lhs = lhs,
                                    .rhs = rhs,
                                    .true_val = val_vr,
                                    .false_val = z_vr,
                                } });
                            } else {
                                try b.insts.append(f.allocator, .{ .select_imm = .{
                                    .dst = addend_vr,
                                    .cond = cond,
                                    .lhs = lhs,
                                    .imm = imm_opt.?,
                                    .true_val = val_vr,
                                    .false_val = z_vr,
                                } });
                            }
                        } else {
                            if (rhs_opt) |rhs| {
                                try b.insts.append(f.allocator, .{ .cmp = .{ .dst = addend_vr, .cond = cond, .lhs = lhs, .rhs = rhs } });
                            } else {
                                try b.insts.append(f.allocator, .{ .cmp_imm = .{ .dst = addend_vr, .cond = cond, .lhs = lhs, .imm = imm_opt.? } });
                            }
                        }
                        if (trap_blk) |tb| {
                            try b.insts.append(f.allocator, .{ .uadd_trap = .{ .dst = dst, .lhs = dst, .rhs = addend_vr, .trap_block = tb } });
                        } else {
                            try b.insts.append(f.allocator, .{ .add_wrap = .{ .dst = dst, .lhs = dst, .rhs = addend_vr } });
                        }
                    }
                }.emit;
                if (matchHeadInc(func, tb_blk, fb_blk)) |inc_info| {
                    try emitHeadInc(func, blk, ci.cond, ci.lhs, ci.rhs, ci.imm, inc_info.dst, inc_info.val_vr, inc_info.trap_block);
                    blk.term = .{ .jump = ci.f_blk };
                    continue;
                }
                if (matchHeadInc(func, fb_blk, tb_blk)) |inc_info| {
                    try emitHeadInc(func, blk, ci.cond.invert(), ci.lhs, ci.rhs, ci.imm, inc_info.dst, inc_info.val_vr, inc_info.trap_block);
                    blk.term = .{ .jump = ci.t_blk };
                    continue;
                }
            }
        }

        if (ci.t_blk.index() >= n or ci.f_blk.index() >= n) continue;
        if (pred_counts[ci.t_blk.index()] != 1 or pred_counts[ci.f_blk.index()] != 1) continue;

        // Z3 #306: Factored 2-arm `sub_imm`/`add_imm` diamond:
        // `if c { dst = a - k } else { dst = b - k }` -> `tmp = select(c, a, b); dst = tmp - k` (e.g. `sort_100k`!).
        {
            const tb_blk = &func.blocks.items[ci.t_blk.index()];
            const fb_blk = &func.blocks.items[ci.f_blk.index()];
            if (tb_blk.term == .jump and fb_blk.term == .jump and tb_blk.term.jump == fb_blk.term.jump and
                tb_blk.insts.items.len == 1 and fb_blk.insts.items.len == 1)
            {
                const ti0 = tb_blk.insts.items[0];
                const fi0 = fb_blk.insts.items[0];
                if (ti0 == .sub_imm and fi0 == .sub_imm and ti0.sub_imm.dst == fi0.sub_imm.dst and ti0.sub_imm.imm == fi0.sub_imm.imm) {
                    const sel_vr = func.newVReg();
                    if (ci.rhs) |rhs| {
                        try blk.insts.append(func.allocator, .{ .select = .{
                            .dst = sel_vr,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .rhs = rhs,
                            .true_val = ti0.sub_imm.lhs,
                            .false_val = fi0.sub_imm.lhs,
                        } });
                    } else {
                        try blk.insts.append(func.allocator, .{ .select_imm = .{
                            .dst = sel_vr,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .imm = ci.imm.?,
                            .true_val = ti0.sub_imm.lhs,
                            .false_val = fi0.sub_imm.lhs,
                        } });
                    }
                    try blk.insts.append(func.allocator, .{ .sub_imm = .{ .dst = ti0.sub_imm.dst, .lhs = sel_vr, .imm = ti0.sub_imm.imm } });
                    blk.term = .{ .jump = tb_blk.term.jump };
                    continue;
                }
                if (ti0 == .add_imm and fi0 == .add_imm and ti0.add_imm.dst == fi0.add_imm.dst and ti0.add_imm.imm == fi0.add_imm.imm) {
                    const sel_vr = func.newVReg();
                    if (ci.rhs) |rhs| {
                        try blk.insts.append(func.allocator, .{ .select = .{
                            .dst = sel_vr,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .rhs = rhs,
                            .true_val = ti0.add_imm.lhs,
                            .false_val = fi0.add_imm.lhs,
                        } });
                    } else {
                        try blk.insts.append(func.allocator, .{ .select_imm = .{
                            .dst = sel_vr,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .imm = ci.imm.?,
                            .true_val = ti0.add_imm.lhs,
                            .false_val = fi0.add_imm.lhs,
                        } });
                    }
                    try blk.insts.append(func.allocator, .{ .add_imm = .{ .dst = ti0.add_imm.dst, .lhs = sel_vr, .imm = ti0.add_imm.imm } });
                    blk.term = .{ .jump = tb_blk.term.jump };
                    continue;
                }
            }
            // Z3 #306: Pure 2-arm diamond where one arm is `[const_i64(tmp), select/select_imm(dst, ...)]`
            // and the other arm is `[const_i64(dst, k)]` or `[mov(dst, v)]` (e.g. `sort_100k` merge select!).
            if (tb_blk.term == .jump and fb_blk.term == .jump and tb_blk.term.jump == fb_blk.term.jump) {
                const PureArm = struct {
                    dst: MachIR.VReg,
                    val: MachIR.VReg,
                    const_inst: ?MachIR.Inst,
                    sel_inst: ?MachIR.Inst,
                    direct_const: ?i64,
                };
                const matchPureSelArm = struct {
                    fn match(arm: *const MachIR.Block, uc: []const u32, cond_lhs: MachIR.VReg, cond_rhs: ?MachIR.VReg) ?PureArm {
                        const ilen = arm.insts.items.len;
                        if (ilen == 1) {
                            const inst0 = arm.insts.items[0];
                            if (inst0 == .const_i64) return .{ .dst = inst0.const_i64.dst, .val = .none, .const_inst = null, .sel_inst = null, .direct_const = inst0.const_i64.value };
                            if (inst0 == .mov) return .{ .dst = inst0.mov.dst, .val = inst0.mov.src, .const_inst = null, .sel_inst = null, .direct_const = null };
                            if (inst0 == .select_imm and inst0.select_imm.dst != cond_lhs and (cond_rhs == null or inst0.select_imm.dst != cond_rhs.?)) {
                                return .{ .dst = inst0.select_imm.dst, .val = inst0.select_imm.dst, .const_inst = null, .sel_inst = inst0, .direct_const = null };
                            }
                            if (inst0 == .select and inst0.select.dst != cond_lhs and (cond_rhs == null or inst0.select.dst != cond_rhs.?)) {
                                return .{ .dst = inst0.select.dst, .val = inst0.select.dst, .const_inst = null, .sel_inst = inst0, .direct_const = null };
                            }
                            return null;
                        }
                        if (ilen == 2) {
                            const inst0 = arm.insts.items[0];
                            const inst1 = arm.insts.items[1];
                            if (inst0 == .const_i64 and
                                (inst0.const_i64.dst.index() >= uc.len or uc[inst0.const_i64.dst.index()] <= 1))
                            {
                                if (inst1 == .select_imm and inst1.select_imm.dst != cond_lhs and (cond_rhs == null or inst1.select_imm.dst != cond_rhs.?)) {
                                    return .{ .dst = inst1.select_imm.dst, .val = inst1.select_imm.dst, .const_inst = inst0, .sel_inst = inst1, .direct_const = null };
                                }
                                if (inst1 == .select and inst1.select.dst != cond_lhs and (cond_rhs == null or inst1.select.dst != cond_rhs.?)) {
                                    return .{ .dst = inst1.select.dst, .val = inst1.select.dst, .const_inst = inst0, .sel_inst = inst1, .direct_const = null };
                                }
                            }
                        }
                        return null;
                    }
                }.match;
                if (matchPureSelArm(tb_blk, use_count, ci.lhs, ci.rhs)) |ta| {
                    if (matchPureSelArm(fb_blk, use_count, ci.lhs, ci.rhs)) |fa| {
                        if (ta.dst == fa.dst and ((ta.sel_inst != null) != (fa.sel_inst != null))) {
                            const sel_is_t = ta.sel_inst != null;
                            const spec_arm = if (sel_is_t) ta else fa;
                            const simple_arm = if (sel_is_t) fa else ta;
                            // Compute speculative select into fresh VRegs so we never clobber `dst` or shared constants!
                            const spec_res = func.newVReg();
                            var spec_sel = spec_arm.sel_inst.?;
                            if (spec_arm.const_inst) |cinst| {
                                const old_cvr = cinst.const_i64.dst;
                                const fresh_cvr = func.newVReg();
                                try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = fresh_cvr, .value = cinst.const_i64.value } });
                                if (spec_sel == .select_imm) {
                                    if (spec_sel.select_imm.lhs == old_cvr) spec_sel.select_imm.lhs = fresh_cvr;
                                    if (spec_sel.select_imm.true_val == old_cvr) spec_sel.select_imm.true_val = fresh_cvr;
                                    if (spec_sel.select_imm.false_val == old_cvr) spec_sel.select_imm.false_val = fresh_cvr;
                                } else {
                                    if (spec_sel.select.lhs == old_cvr) spec_sel.select.lhs = fresh_cvr;
                                    if (spec_sel.select.rhs == old_cvr) spec_sel.select.rhs = fresh_cvr;
                                    if (spec_sel.select.true_val == old_cvr) spec_sel.select.true_val = fresh_cvr;
                                    if (spec_sel.select.false_val == old_cvr) spec_sel.select.false_val = fresh_cvr;
                                }
                            }
                            if (spec_sel == .select_imm) spec_sel.select_imm.dst = spec_res else spec_sel.select.dst = spec_res;
                            try blk.insts.append(func.allocator, spec_sel);
                            var simple_val = simple_arm.val;
                            if (simple_arm.direct_const) |dv| {
                                simple_val = func.newVReg();
                                try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = simple_val, .value = dv } });
                            }
                            const tv = if (sel_is_t) spec_res else simple_val;
                            const fv = if (sel_is_t) simple_val else spec_res;
                            if (ci.rhs) |rhs| {
                                try blk.insts.append(func.allocator, .{ .select = .{
                                    .dst = ta.dst,
                                    .cond = ci.cond,
                                    .lhs = ci.lhs,
                                    .rhs = rhs,
                                    .true_val = tv,
                                    .false_val = fv,
                                } });
                            } else {
                                try blk.insts.append(func.allocator, .{ .select_imm = .{
                                    .dst = ta.dst,
                                    .cond = ci.cond,
                                    .lhs = ci.lhs,
                                    .imm = ci.imm.?,
                                    .true_val = tv,
                                    .false_val = fv,
                                } });
                            }
                            blk.term = .{ .jump = tb_blk.term.jump };
                            continue;
                        }
                    }
                }
            }
        }

        if (matchDiamondArm(&func.blocks.items[ci.t_blk.index()], def_count)) |t_arm| {
            if (matchDiamondArm(&func.blocks.items[ci.f_blk.index()], def_count)) |f_arm| {
                if (t_arm.dst == f_arm.dst and t_arm.join_block == f_arm.join_block) {
                    // Z3 #276: Direct `cmp`/`cmp_imm` (`cset`) when arms assign `1` vs `0`!
                    if (t_arm.direct_const != null and f_arm.direct_const != null) {
                        const tv = t_arm.direct_const.?;
                        const fv = f_arm.direct_const.?;
                        if ((tv == 1 and fv == 0) or (tv == 0 and fv == 1)) {
                            const cmp_cond = if (tv == 1) ci.cond else ci.cond.invert();
                            if (ci.rhs) |rhs| {
                                try blk.insts.append(func.allocator, .{ .cmp = .{
                                    .dst = t_arm.dst,
                                    .cond = cmp_cond,
                                    .lhs = ci.lhs,
                                    .rhs = rhs,
                                } });
                            } else {
                                try blk.insts.append(func.allocator, .{ .cmp_imm = .{
                                    .dst = t_arm.dst,
                                    .cond = cmp_cond,
                                    .lhs = ci.lhs,
                                    .imm = ci.imm.?,
                                } });
                            }
                            blk.term = .{ .jump = t_arm.join_block };
                            continue;
                        }
                    }

                    var t_val = t_arm.val;
                    var f_val = f_arm.val;
                    if (t_arm.hoist_const) |hc| {
                        try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = hc.dst, .value = hc.value } });
                    } else if (t_arm.direct_const) |dv| {
                        t_val = func.newVReg();
                        try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = t_val, .value = dv } });
                    }
                    if (f_arm.hoist_const) |hc| {
                        try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = hc.dst, .value = hc.value } });
                    } else if (f_arm.direct_const) |dv| {
                        f_val = func.newVReg();
                        try blk.insts.append(func.allocator, .{ .const_i64 = .{ .dst = f_val, .value = dv } });
                    }
                    if (ci.rhs) |rhs| {
                        try blk.insts.append(func.allocator, .{ .select = .{
                            .dst = t_arm.dst,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .rhs = rhs,
                            .true_val = t_val,
                            .false_val = f_val,
                        } });
                    } else {
                        try blk.insts.append(func.allocator, .{ .select_imm = .{
                            .dst = t_arm.dst,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .imm = ci.imm.?,
                            .true_val = t_val,
                            .false_val = f_val,
                        } });
                    }
                    blk.term = .{ .jump = t_arm.join_block };
                    continue;
                }
            }
        }

        // Z3 #338: General pure multi-output (1 or 2 GPR dsts) diamond if-conversion (`sort_100k`
        // `parity_merge` & `quad_swap` 2-level nested diamonds: `if c { d0=...; d1=... } else { d0=...; d1=... }`).
        {
            const tb_blk = &func.blocks.items[ci.t_blk.index()];
            const fb_blk = &func.blocks.items[ci.f_blk.index()];
            if (tb_blk.term == .jump and fb_blk.term == .jump and tb_blk.term.jump == fb_blk.term.jump and
                tb_blk.insts.items.len >= 1 and tb_blk.insts.items.len <= 8 and
                fb_blk.insts.items.len >= 1 and fb_blk.insts.items.len <= 8)
            {
                const Helper = struct {
                    fn isPureGprInst(f: *const MachIR.Func, inst: MachIR.Inst) bool {
                        if (inst == .const_i64) return f.vregClass(inst.const_i64.dst) == .gpr;
                        if (inst == .mov) return f.vregClass(inst.mov.dst) == .gpr;
                        if (inst == .select) return f.vregClass(inst.select.dst) == .gpr;
                        if (inst == .select_imm) return f.vregClass(inst.select_imm.dst) == .gpr;
                        if (inst == .cmp) return f.vregClass(inst.cmp.dst) == .gpr;
                        if (inst == .cmp_imm) return f.vregClass(inst.cmp_imm.dst) == .gpr;
                        if (inst == .add_imm) return f.vregClass(inst.add_imm.dst) == .gpr;
                        if (inst == .sub_imm) return f.vregClass(inst.sub_imm.dst) == .gpr;
                        if (inst == .bit_xor_imm) return f.vregClass(inst.bit_xor_imm.dst) == .gpr;
                        if (inst == .add_wrap) return f.vregClass(inst.add_wrap.dst) == .gpr;
                        if (inst == .sub_wrap) return f.vregClass(inst.sub_wrap.dst) == .gpr;
                        return false;
                    }
                    fn armLocalUses(arm: *const MachIR.Block, vr: MachIR.VReg) u32 {
                        var cnt: u32 = 0;
                        for (arm.insts.items) |inst| {
                            for (inst.operands().useSlice()) |u| {
                                if (u == vr) cnt += 1;
                            }
                        }
                        return cnt;
                    }
                    const MapEntry = struct { old: MachIR.VReg, cur: MachIR.VReg };
                    fn mapLookup(entries: []const MapEntry, vr: MachIR.VReg) MachIR.VReg {
                        var i: usize = entries.len;
                        while (i > 0) {
                            i -= 1;
                            if (entries[i].old == vr) return entries[i].cur;
                        }
                        return vr;
                    }
                    fn mapPut(entries: *[16]MapEntry, len: *usize, old: MachIR.VReg, cur: MachIR.VReg) void {
                        for (entries[0..len.*]) |*e| {
                            if (e.old == old) {
                                e.cur = cur;
                                return;
                            }
                        }
                        entries[len.*] = .{ .old = old, .cur = cur };
                        len.* += 1;
                    }
                    fn cloneArm(
                        f: *MachIR.Func,
                        dst_blk: *MachIR.Block,
                        arm: *const MachIR.Block,
                        entries: *[16]MapEntry,
                        len: *usize,
                    ) Allocator.Error!void {
                        for (arm.insts.items) |orig| {
                            if (orig == .mov) {
                                const src_mapped = mapLookup(entries[0..len.*], orig.mov.src);
                                mapPut(entries, len, orig.mov.dst, src_mapped);
                                continue;
                            }
                            var cloned = orig;
                            const fresh = f.newVReg();
                            if (cloned == .const_i64) {
                                mapPut(entries, len, cloned.const_i64.dst, fresh);
                                cloned.const_i64.dst = fresh;
                            } else if (cloned == .select) {
                                cloned.select.lhs = mapLookup(entries[0..len.*], cloned.select.lhs);
                                cloned.select.rhs = mapLookup(entries[0..len.*], cloned.select.rhs);
                                cloned.select.true_val = mapLookup(entries[0..len.*], cloned.select.true_val);
                                cloned.select.false_val = mapLookup(entries[0..len.*], cloned.select.false_val);
                                mapPut(entries, len, cloned.select.dst, fresh);
                                cloned.select.dst = fresh;
                            } else if (cloned == .select_imm) {
                                cloned.select_imm.lhs = mapLookup(entries[0..len.*], cloned.select_imm.lhs);
                                cloned.select_imm.true_val = mapLookup(entries[0..len.*], cloned.select_imm.true_val);
                                cloned.select_imm.false_val = mapLookup(entries[0..len.*], cloned.select_imm.false_val);
                                mapPut(entries, len, cloned.select_imm.dst, fresh);
                                cloned.select_imm.dst = fresh;
                            } else if (cloned == .cmp) {
                                cloned.cmp.lhs = mapLookup(entries[0..len.*], cloned.cmp.lhs);
                                cloned.cmp.rhs = mapLookup(entries[0..len.*], cloned.cmp.rhs);
                                mapPut(entries, len, cloned.cmp.dst, fresh);
                                cloned.cmp.dst = fresh;
                            } else if (cloned == .cmp_imm) {
                                cloned.cmp_imm.lhs = mapLookup(entries[0..len.*], cloned.cmp_imm.lhs);
                                mapPut(entries, len, cloned.cmp_imm.dst, fresh);
                                cloned.cmp_imm.dst = fresh;
                            } else if (cloned == .add_imm) {
                                cloned.add_imm.lhs = mapLookup(entries[0..len.*], cloned.add_imm.lhs);
                                mapPut(entries, len, cloned.add_imm.dst, fresh);
                                cloned.add_imm.dst = fresh;
                            } else if (cloned == .sub_imm) {
                                cloned.sub_imm.lhs = mapLookup(entries[0..len.*], cloned.sub_imm.lhs);
                                mapPut(entries, len, cloned.sub_imm.dst, fresh);
                                cloned.sub_imm.dst = fresh;
                            } else if (cloned == .bit_xor_imm) {
                                cloned.bit_xor_imm.lhs = mapLookup(entries[0..len.*], cloned.bit_xor_imm.lhs);
                                mapPut(entries, len, cloned.bit_xor_imm.dst, fresh);
                                cloned.bit_xor_imm.dst = fresh;
                            } else if (cloned == .add_wrap) {
                                cloned.add_wrap.lhs = mapLookup(entries[0..len.*], cloned.add_wrap.lhs);
                                cloned.add_wrap.rhs = mapLookup(entries[0..len.*], cloned.add_wrap.rhs);
                                mapPut(entries, len, cloned.add_wrap.dst, fresh);
                                cloned.add_wrap.dst = fresh;
                            } else if (cloned == .sub_wrap) {
                                cloned.sub_wrap.lhs = mapLookup(entries[0..len.*], cloned.sub_wrap.lhs);
                                cloned.sub_wrap.rhs = mapLookup(entries[0..len.*], cloned.sub_wrap.rhs);
                                mapPut(entries, len, cloned.sub_wrap.dst, fresh);
                                cloned.sub_wrap.dst = fresh;
                            } else {
                                unreachable; // guarded by isPureGprInst
                            }
                            try dst_blk.insts.append(f.allocator, cloned);
                        }
                    }
                };
                var all_pure = true;
                var outs: [4]MachIR.VReg = undefined;
                var out_cnt: usize = 0;
                const arms = [_]*const MachIR.Block{ tb_blk, fb_blk };
                for (arms) |arm| {
                    for (arm.insts.items) |inst| {
                        if (!Helper.isPureGprInst(func, inst)) {
                            all_pure = false;
                            break;
                        }
                        for (inst.operands().defSlice()) |d| {
                            const is_local = d.index() < def_count.len and
                                def_count[d.index()] == 1 and
                                Helper.armLocalUses(arm, d) == use_count[d.index()];
                            if (is_local) continue;
                            var dup = false;
                            for (outs[0..out_cnt]) |o| {
                                if (o == d) {
                                    dup = true;
                                    break;
                                }
                            }
                            if (!dup) {
                                if (out_cnt < outs.len) {
                                    outs[out_cnt] = d;
                                    out_cnt += 1;
                                } else {
                                    all_pure = false;
                                    break;
                                }
                            }
                        }
                    }
                    if (!all_pure) break;
                }
                if (all_pure and out_cnt >= 1 and out_cnt <= 2) {
                    var t_map: [16]Helper.MapEntry = undefined;
                    var t_len: usize = 0;
                    var f_map: [16]Helper.MapEntry = undefined;
                    var f_len: usize = 0;
                    try Helper.cloneArm(func, blk, tb_blk, &t_map, &t_len);
                    try Helper.cloneArm(func, blk, fb_blk, &f_map, &f_len);
                    var sel_tmps: [2]MachIR.VReg = undefined;
                    for (0..out_cnt) |ok| {
                        const d = outs[ok];
                        const tv = Helper.mapLookup(t_map[0..t_len], d);
                        const fv = Helper.mapLookup(f_map[0..f_len], d);
                        const need_tmp = out_cnt == 2 and ok == 0 and (d == ci.lhs or (ci.rhs != null and d == ci.rhs.?));
                        const dst_vr = if (need_tmp) func.newVReg() else d;
                        sel_tmps[ok] = dst_vr;
                        if (ci.rhs) |rhs| {
                            try blk.insts.append(func.allocator, .{ .select = .{
                                .dst = dst_vr,
                                .cond = ci.cond,
                                .lhs = ci.lhs,
                                .rhs = rhs,
                                .true_val = tv,
                                .false_val = fv,
                            } });
                        } else {
                            try blk.insts.append(func.allocator, .{ .select_imm = .{
                                .dst = dst_vr,
                                .cond = ci.cond,
                                .lhs = ci.lhs,
                                .imm = ci.imm.?,
                                .true_val = tv,
                                .false_val = fv,
                            } });
                        }
                    }
                    for (0..out_cnt) |ok| {
                        if (sel_tmps[ok] != outs[ok]) {
                            try blk.insts.append(func.allocator, .{ .mov = .{ .dst = outs[ok], .src = sel_tmps[ok] } });
                        }
                    }
                    blk.term = .{ .jump = tb_blk.term.jump };
                    continue;
                }
            }
        }

        // Z3 #276: 2-arm indexed-load diamond (`if c { load(b1, idx) } else { load(b2, idx) }`
        // -> `base = select(c, b1, b2); load(base, idx)`), exposing loop-invariant `select` to LICM!
        if (matchLoadDiamondArm(&func.blocks.items[ci.t_blk.index()])) |t_ld| {
            if (matchLoadDiamondArm(&func.blocks.items[ci.f_blk.index()])) |f_ld| {
                if (t_ld.dst == f_ld.dst and t_ld.index == f_ld.index and
                    t_ld.scale == f_ld.scale and t_ld.kind == f_ld.kind and
                    t_ld.join_block == f_ld.join_block)
                {
                    const base_vr = func.newVReg();
                    if (ci.rhs) |rhs| {
                        try blk.insts.append(func.allocator, .{ .select = .{
                            .dst = base_vr,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .rhs = rhs,
                            .true_val = t_ld.base,
                            .false_val = f_ld.base,
                        } });
                    } else {
                        try blk.insts.append(func.allocator, .{ .select_imm = .{
                            .dst = base_vr,
                            .cond = ci.cond,
                            .lhs = ci.lhs,
                            .imm = ci.imm.?,
                            .true_val = t_ld.base,
                            .false_val = f_ld.base,
                        } });
                    }
                    try blk.insts.append(func.allocator, .{ .load_mem_idx = .{
                        .dst = t_ld.dst,
                        .base = base_vr,
                        .index = t_ld.index,
                        .scale = t_ld.scale,
                        .kind = t_ld.kind,
                    } });
                    blk.term = .{ .jump = t_ld.join_block };
                }
            }
        }
    }
}

fn threadTarget(func: *const MachIR.Func, start: MachIR.BlockId) MachIR.BlockId {
    var cur = start;
    var steps: u8 = 0;
    while (steps < 16) : (steps += 1) {
        const blk = &func.blocks.items[cur.index()];
        if (blk.insts.items.len == 0 and blk.term == .jump) {
            const next = blk.term.jump;
            if (next == cur) break;
            cur = next;
        } else {
            break;
        }
    }
    return cur;
}

fn threadJumps(func: *MachIR.Func) void {
    for (func.blocks.items) |*blk| {
        switch (blk.term) {
            .jump => |*t| t.* = threadTarget(func, t.*),
            .branch_nz => |*b| {
                b.if_nonzero = threadTarget(func, b.if_nonzero);
                b.if_zero = threadTarget(func, b.if_zero);
                if (b.if_nonzero == b.if_zero) blk.term = .{ .jump = b.if_nonzero };
            },
            .branch_cmp => |*b| {
                b.if_true = threadTarget(func, b.if_true);
                b.if_false = threadTarget(func, b.if_false);
                if (b.if_true == b.if_false) blk.term = .{ .jump = b.if_true };
            },
            .branch_cmp_imm => |*b| {
                b.if_true = threadTarget(func, b.if_true);
                b.if_false = threadTarget(func, b.if_false);
                if (b.if_true == b.if_false) blk.term = .{ .jump = b.if_true };
            },
            .branch_bit => |*b| {
                b.if_set = threadTarget(func, b.if_set);
                b.if_clear = threadTarget(func, b.if_clear);
                if (b.if_set == b.if_clear) blk.term = .{ .jump = b.if_set };
            },
            .branch_fcmp => |*b| {
                b.if_true = threadTarget(func, b.if_true);
                b.if_false = threadTarget(func, b.if_false);
                if (b.if_true == b.if_false) blk.term = .{ .jump = b.if_true };
            },
            .jump_table => |*jt| {
                jt.default_block = threadTarget(func, jt.default_block);
                const slice = func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1];
                var all_same = true;
                for (slice[0..jt.targets_len]) |*t| {
                    t.* = threadTarget(func, t.*);
                    if (t.* != jt.default_block) all_same = false;
                }
                slice[jt.targets_len] = jt.default_block;
                if (all_same) blk.term = .{ .jump = jt.default_block };
            },
            .ret, .tail_call, .trap => {},
        }
    }
}

/// Z3 #299: Exact backward-liveness dead pure / `load_stack` / self-move / dead sibling-field
/// `load_mem` elimination. Eliminates dead definitions even on multi-def VRegs (e.g. dead entry
/// zero-inits in `sort_100k`, dead `stack_addr` inside `nbody_f64`'s `j` loop, dead second-field
/// `load_mem` in `dijkstra_512`).
fn eliminateDeadPureInsts(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const vreg_count: usize = func.vreg_count;
    const n_blocks: usize = func.blocks.items.len;
    if (vreg_count == 0 or n_blocks == 0) return;

    const n_words: usize = (vreg_count + 63) / 64;
    const live_in = try allocator.alloc(u64, n_blocks * n_words);
    defer allocator.free(live_in);
    const live_out = try allocator.alloc(u64, n_blocks * n_words);
    defer allocator.free(live_out);
    const blk_use = try allocator.alloc(u64, n_blocks * n_words);
    defer allocator.free(blk_use);
    const blk_def = try allocator.alloc(u64, n_blocks * n_words);
    defer allocator.free(blk_def);
    const cur_live = try allocator.alloc(u64, n_words);
    defer allocator.free(cur_live);
    var keep_buf = std.ArrayList(bool).empty;
    defer keep_buf.deinit(allocator);
    var prior_deref_buf = std.ArrayList(bool).empty;
    defer prior_deref_buf.deinit(allocator);
    var trap_edge_list = std.ArrayList(u32).empty;
    defer trap_edge_list.deinit(allocator);
    const trap_edge_start = try allocator.alloc(u32, n_blocks + 1);
    defer allocator.free(trap_edge_start);

    for (0..2) |_| {
        @memset(live_in, 0);
        @memset(live_out, 0);
        @memset(blk_use, 0);
        @memset(blk_def, 0);
        trap_edge_list.clearRetainingCapacity();

        // Precompute per-block `use` (upward-exposed) and `def` (killed) bitsets plus trap edges
        // ONCE per pass so the CFG dataflow fixpoint is pure bitset ops (50x faster on large funcs!).
        for (func.blocks.items, 0..) |blk, bi| {
            trap_edge_start[bi] = @intCast(trap_edge_list.items.len);
            const u_row = blk_use[bi * n_words .. (bi + 1) * n_words];
            const d_row = blk_def[bi * n_words .. (bi + 1) * n_words];
            for (blk.insts.items) |inst| {
                var tb_buf: [2]MachIR.BlockId = undefined;
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    if (tb.index() < n_blocks) {
                        const tid: u32 = @intCast(tb.index());
                        var dup = false;
                        for (trap_edge_list.items[trap_edge_start[bi]..]) |prev| {
                            if (prev == tid) {
                                dup = true;
                                break;
                            }
                        }
                        if (!dup) try trap_edge_list.append(allocator, tid);
                    }
                }
                const ops = inst.operands();
                for (ops.useSlice()) |u| {
                    if (u != .none and u.index() < vreg_count) {
                        const wi = u.index() >> 6;
                        const bit = @as(u64, 1) << @intCast(u.index() & 63);
                        if ((d_row[wi] & bit) == 0) u_row[wi] |= bit;
                    }
                }
                for (ops.defSlice()) |d| {
                    if (d != .none and d.index() < vreg_count) {
                        d_row[d.index() >> 6] |= @as(u64, 1) << @intCast(d.index() & 63);
                    }
                }
            }
            const t_uses = blk.term.uses();
            for (0..blk.term.useCount()) |k| {
                const u = t_uses[k];
                if (u != .none and u.index() < vreg_count) {
                    const wi = u.index() >> 6;
                    const bit = @as(u64, 1) << @intCast(u.index() & 63);
                    if ((d_row[wi] & bit) == 0) u_row[wi] |= bit;
                }
            }
            @memcpy(live_in[bi * n_words .. (bi + 1) * n_words], u_row);
        }
        trap_edge_start[n_blocks] = @intCast(trap_edge_list.items.len);

        // Exact backward dataflow liveness fixpoint (pure bitset OR/ANDNOT; skip for single-block funcs).
        var changed = (n_blocks > 1);
        var iter: usize = 0;
        while (changed and iter < 64) : (iter += 1) {
            changed = false;
            var bi: usize = n_blocks;
            while (bi > 0) {
                bi -= 1;
                const blk = &func.blocks.items[bi];
                const out_slice = live_out[bi * n_words .. (bi + 1) * n_words];
                const in_slice = live_in[bi * n_words .. (bi + 1) * n_words];
                const u_row = blk_use[bi * n_words .. (bi + 1) * n_words];
                const d_row = blk_def[bi * n_words .. (bi + 1) * n_words];
                @memset(cur_live, 0);

                var sbuf: [2]MachIR.BlockId = undefined;
                for (func.termSuccs(blk.term, &sbuf)) |s| {
                    const si = s.index();
                    if (si < n_blocks) {
                        const s_in = live_in[si * n_words .. (si + 1) * n_words];
                        for (0..n_words) |w| cur_live[w] |= s_in[w];
                    }
                }
                if (blk.term == .jump_table) {
                    const jt = blk.term.jump_table;
                    for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                        const si = tgt.index();
                        if (si < n_blocks) {
                            const s_in = live_in[si * n_words .. (si + 1) * n_words];
                            for (0..n_words) |w| cur_live[w] |= s_in[w];
                        }
                    }
                }
                @memcpy(out_slice, cur_live);
                // Trap blocks may be taken before later defs in `blk`, so their live-ins
                // must NOT be killed by `d_row`!
                for (0..n_words) |w| {
                    cur_live[w] = u_row[w] | (out_slice[w] & ~d_row[w]);
                }
                for (trap_edge_list.items[trap_edge_start[bi]..trap_edge_start[bi + 1]]) |ti| {
                    const s_in = live_in[@as(usize, ti) * n_words .. (@as(usize, ti) + 1) * n_words];
                    for (0..n_words) |w| cur_live[w] |= s_in[w];
                }
                for (0..n_words) |w| {
                    if (in_slice[w] != cur_live[w]) {
                        in_slice[w] = cur_live[w];
                        changed = true;
                    }
                }
            }
        }

        var removed_any = false;
        for (func.blocks.items, 0..) |*blk, bi| {
            const ilen = blk.insts.items.len;
            if (ilen == 0) continue;
            try keep_buf.resize(allocator, ilen);
            try prior_deref_buf.resize(allocator, ilen);
            @memset(keep_buf.items, true);
            @memset(prior_deref_buf.items, false);

            // Forward + backward same-block pass: record `load_mem` instructions whose `base` is
            // also dereferenced earlier or later in the same straight-line segment (without calls,
            // traps, or redefinition of `base`) within `|off2 - off| <= 16` (safe to delete if unused).
            var deref_bases: [16]MachIR.VReg = undefined;
            var deref_count: usize = 0;
            for (blk.insts.items, 0..) |inst, ii| {
                if (inst == .load_mem or inst == .mem_copy) {
                    const b = if (inst == .load_mem) inst.load_mem.base else inst.mem_copy.src;
                    var seen = false;
                    for (deref_bases[0..deref_count]) |db| {
                        if (db == b) {
                            seen = true;
                            break;
                        }
                    }
                    if (seen and inst == .load_mem) {
                        prior_deref_buf.items[ii] = true;
                    } else if (!seen and deref_count < deref_bases.len) {
                        deref_bases[deref_count] = b;
                        deref_count += 1;
                    }
                }
                const ops = inst.operands();
                if (ops.def_count > 0 and deref_count > 0) {
                    var wi: usize = 0;
                    for (deref_bases[0..deref_count]) |db| {
                        var clob = false;
                        for (ops.defSlice()) |d| {
                            if (d == db) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            deref_bases[wi] = db;
                            wi += 1;
                        }
                    }
                    deref_count = wi;
                }
            }
            // Backward sibling-field deref scan (e.g. `closure_pipe` `map` dead field-0 load followed by `+8` load,
            // or dead field loads preceding a `mem_copy` over `[0, size_bytes)` of the same base).
            const DerefSite = struct { base: MachIR.VReg, lo: i64, hi: i64 };
            var later_derefs: [16]DerefSite = undefined;
            var later_count: usize = 0;
            var bi_rev: usize = ilen;
            while (bi_rev > 0) {
                bi_rev -= 1;
                const inst = blk.insts.items[bi_rev];
                const ops = inst.operands();
                var tb_buf_rev: [2]MachIR.BlockId = undefined;
                if (ops.is_call or inst.trapBlocks(&tb_buf_rev).len > 0) {
                    later_count = 0;
                    continue;
                }
                if (ops.def_count > 0 and later_count > 0) {
                    var wi: usize = 0;
                    for (later_derefs[0..later_count]) |ld_s| {
                        var clob = false;
                        for (ops.defSlice()) |d| {
                            if (d == ld_s.base) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            later_derefs[wi] = ld_s;
                            wi += 1;
                        }
                    }
                    later_count = wi;
                }
                if (inst == .mem_copy) {
                    const mc = inst.mem_copy;
                    if (later_count < later_derefs.len) {
                        later_derefs[later_count] = .{ .base = mc.src, .lo = 0, .hi = @intCast(mc.size_bytes) };
                        later_count += 1;
                    }
                } else if (inst == .load_mem) {
                    const lm = inst.load_mem;
                    const l_lo: i64 = lm.offset_bytes;
                    const l_hi: i64 = l_lo + lm.kind.byteSize();
                    for (later_derefs[0..later_count]) |ld_s| {
                        if (ld_s.base == lm.base and l_lo >= ld_s.lo and l_hi <= ld_s.hi) {
                            prior_deref_buf.items[bi_rev] = true;
                            break;
                        }
                    }
                    if (later_count < later_derefs.len) {
                        later_derefs[later_count] = .{ .base = lm.base, .lo = l_lo - 16, .hi = l_hi + 16 };
                        later_count += 1;
                    }
                }
            }

            // Backward liveness pass within `blk` to delete dead pure / `load_stack` / self-move /
            // dead sibling `load_mem` instructions.
            @memcpy(cur_live, live_out[bi * n_words .. (bi + 1) * n_words]);
            const t_uses = blk.term.uses();
            for (0..blk.term.useCount()) |k| {
                const u = t_uses[k];
                if (u != .none and u.index() < vreg_count) {
                    cur_live[u.index() >> 6] |= @as(u64, 1) << @intCast(u.index() & 63);
                }
            }

            var ii: usize = ilen;
            while (ii > 0) {
                ii -= 1;
                const inst = blk.insts.items[ii];
                const is_self_mov = (inst == .mov and inst.mov.dst == inst.mov.src) or
                    (inst == .fmov and inst.fmov.dst == inst.fmov.src);
                if (is_self_mov) {
                    keep_buf.items[ii] = false;
                    removed_any = true;
                    continue;
                }
                const ops = inst.operands();
                const droppable = inst.isPure() or inst == .load_stack or
                    (inst == .load_mem and prior_deref_buf.items[ii]);
                if (droppable and ops.def_count > 0) {
                    var any_live = false;
                    for (ops.defSlice()) |d| {
                        if (d != .none and d.index() < vreg_count and
                            (cur_live[d.index() >> 6] & (@as(u64, 1) << @intCast(d.index() & 63))) != 0)
                        {
                            any_live = true;
                            break;
                        }
                    }
                    if (!any_live) {
                        keep_buf.items[ii] = false;
                        removed_any = true;
                        continue;
                    }
                }
                var tb_buf: [2]MachIR.BlockId = undefined;
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    const si = tb.index();
                    if (si < n_blocks) {
                        const s_in = live_in[si * n_words .. (si + 1) * n_words];
                        for (0..n_words) |w| cur_live[w] |= s_in[w];
                    }
                }
                for (ops.defSlice()) |d| {
                    if (d != .none and d.index() < vreg_count) {
                        cur_live[d.index() >> 6] &= ~(@as(u64, 1) << @intCast(d.index() & 63));
                    }
                }
                for (ops.useSlice()) |u| {
                    if (u != .none and u.index() < vreg_count) {
                        cur_live[u.index() >> 6] |= @as(u64, 1) << @intCast(u.index() & 63);
                    }
                }
            }

            var write_idx: usize = 0;
            for (0..ilen) |k| {
                if (keep_buf.items[k]) {
                    blk.insts.items[write_idx] = blk.insts.items[k];
                    write_idx += 1;
                }
            }
            blk.insts.shrinkRetainingCapacity(write_idx);
        }
        if (!removed_any) break;
    }
}

/// Return true iff `val` is a non-zero, non-all-ones single contiguous run of
/// 1-bits (possibly wrapping around bit 63 -> bit 0), which encodes in 1 instruction
/// as an AArch64 64-bit logical immediate (`N=1`) and is also a useful mask on x86-64.
pub fn isSingleRunBitmask64(val: u64) bool {
    if (val == 0 or val == std.math.maxInt(u64)) return false;
    const rot: u6 = if ((val & 1) == 0)
        @intCast(@ctz(val))
    else
        @intCast((64 - @as(u32, @clz(~val))) & 63);
    const rotated = std.math.rotr(u64, val, rot);
    return (rotated & (rotated + 1)) == 0;
}

/// Intra-block pure common subexpression elimination (Z3 #260).
/// Deduplicates pure single-def expressions within each basic block into `mov` copies.
fn eliminateLocalCse(func: *MachIR.Func, def_count: []const u32) bool {
    const CseKey = union(enum) {
        const_i64: i64,
        const_f64: u64,
        const_f32: u32,
        stack_addr: u32,
        add_imm: struct { lhs: MachIR.VReg, imm: u12 },
        sub_imm: struct { lhs: MachIR.VReg, imm: u12 },
        shl_imm: struct { lhs: MachIR.VReg, shift: u6 },
        lsr_imm: struct { lhs: MachIR.VReg, shift: u6 },
        asr_imm: struct { lhs: MachIR.VReg, shift: u6 },
        bit_and_imm: struct { lhs: MachIR.VReg, imm: u64 },
        bit_or_imm: struct { lhs: MachIR.VReg, imm: u64 },
        bit_xor_imm: struct { lhs: MachIR.VReg, imm: u64 },
        zext: struct { src: MachIR.VReg, bits: u8 },
        sext: struct { src: MachIR.VReg, bits: u8 },
        bin: struct { op: u8, a: MachIR.VReg, b: MachIR.VReg },
    };
    const CseEntry = struct {
        key: CseKey,
        dst: MachIR.VReg,
    };

    const isValid = struct {
        fn ok(vr: MachIR.VReg) bool {
            return vr != .none;
        }
    }.ok;
    const keyUsesVReg = struct {
        fn check(key: CseKey, vr: MachIR.VReg) bool {
            return switch (key) {
                .const_i64, .const_f64, .const_f32, .stack_addr => false,
                .add_imm => |k| k.lhs == vr,
                .sub_imm => |k| k.lhs == vr,
                .shl_imm => |k| k.lhs == vr,
                .lsr_imm => |k| k.lhs == vr,
                .asr_imm => |k| k.lhs == vr,
                .bit_and_imm => |k| k.lhs == vr,
                .bit_or_imm => |k| k.lhs == vr,
                .bit_xor_imm => |k| k.lhs == vr,
                .zext => |k| k.src == vr,
                .sext => |k| k.src == vr,
                .bin => |k| k.a == vr or k.b == vr,
            };
        }
    }.check;
    _ = def_count;

    const comm = struct {
        fn pair(a: MachIR.VReg, b: MachIR.VReg) struct { a: MachIR.VReg, b: MachIR.VReg } {
            return if (a.index() <= b.index()) .{ .a = a, .b = b } else .{ .a = b, .b = a };
        }
    }.pair;

    var changed = false;
    for (func.blocks.items) |*blk| {
        if (blk.insts.items.len < 2) continue;
        var table: [128]CseEntry = undefined;
        var count: usize = 0;

        for (blk.insts.items) |*inst| {
            const maybe_info: ?struct { key: CseKey, dst: MachIR.VReg, is_fp: bool } = switch (inst.*) {
                .const_i64 => |i| if (isValid(i.dst)) .{ .key = .{ .const_i64 = i.value }, .dst = i.dst, .is_fp = false } else null,
                .const_f64 => |i| if (isValid(i.dst)) .{ .key = .{ .const_f64 = i.bits }, .dst = i.dst, .is_fp = true } else null,
                .const_f32 => |i| if (isValid(i.dst)) .{ .key = .{ .const_f32 = i.bits }, .dst = i.dst, .is_fp = true } else null,
                .stack_addr => |i| if (isValid(i.dst)) .{ .key = .{ .stack_addr = i.slot_offset }, .dst = i.dst, .is_fp = false } else null,
                .add_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .add_imm = .{ .lhs = i.lhs, .imm = i.imm } }, .dst = i.dst, .is_fp = false } else null,
                .sub_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .sub_imm = .{ .lhs = i.lhs, .imm = i.imm } }, .dst = i.dst, .is_fp = false } else null,
                .shl_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .shl_imm = .{ .lhs = i.lhs, .shift = i.shift } }, .dst = i.dst, .is_fp = false } else null,
                .lsr_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .lsr_imm = .{ .lhs = i.lhs, .shift = i.shift } }, .dst = i.dst, .is_fp = false } else null,
                .asr_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .asr_imm = .{ .lhs = i.lhs, .shift = i.shift } }, .dst = i.dst, .is_fp = false } else null,
                .bit_and_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .bit_and_imm = .{ .lhs = i.lhs, .imm = i.imm } }, .dst = i.dst, .is_fp = false } else null,
                .bit_or_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .bit_or_imm = .{ .lhs = i.lhs, .imm = i.imm } }, .dst = i.dst, .is_fp = false } else null,
                .bit_xor_imm => |i| if (isValid(i.dst) and isValid(i.lhs)) .{ .key = .{ .bit_xor_imm = .{ .lhs = i.lhs, .imm = i.imm } }, .dst = i.dst, .is_fp = false } else null,
                .zext => |i| if (isValid(i.dst) and isValid(i.src)) .{ .key = .{ .zext = .{ .src = i.src, .bits = i.from_bits } }, .dst = i.dst, .is_fp = false } else null,
                .sext => |i| if (isValid(i.dst) and isValid(i.src)) .{ .key = .{ .sext = .{ .src = i.src, .bits = i.from_bits } }, .dst = i.dst, .is_fp = false } else null,
                .add_wrap => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) blk_k: {
                    const p = comm(i.lhs, i.rhs);
                    break :blk_k .{ .key = .{ .bin = .{ .op = 0, .a = p.a, .b = p.b } }, .dst = i.dst, .is_fp = false };
                } else null,
                .add_wrap32 => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) blk_k: {
                    const p = comm(i.lhs, i.rhs);
                    break :blk_k .{ .key = .{ .bin = .{ .op = 6, .a = p.a, .b = p.b } }, .dst = i.dst, .is_fp = false };
                } else null,
                .sub_wrap => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) .{ .key = .{ .bin = .{ .op = 1, .a = i.lhs, .b = i.rhs } }, .dst = i.dst, .is_fp = false } else null,
                .mul_wrap => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) blk_k: {
                    const p = comm(i.lhs, i.rhs);
                    break :blk_k .{ .key = .{ .bin = .{ .op = 2, .a = p.a, .b = p.b } }, .dst = i.dst, .is_fp = false };
                } else null,
                .bit_and => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) blk_k: {
                    const p = comm(i.lhs, i.rhs);
                    break :blk_k .{ .key = .{ .bin = .{ .op = 3, .a = p.a, .b = p.b } }, .dst = i.dst, .is_fp = false };
                } else null,
                .bit_or => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) blk_k: {
                    const p = comm(i.lhs, i.rhs);
                    break :blk_k .{ .key = .{ .bin = .{ .op = 4, .a = p.a, .b = p.b } }, .dst = i.dst, .is_fp = false };
                } else null,
                .bit_xor => |i| if (isValid(i.dst) and isValid(i.lhs) and isValid(i.rhs)) blk_k: {
                    const p = comm(i.lhs, i.rhs);
                    break :blk_k .{ .key = .{ .bin = .{ .op = 5, .a = p.a, .b = p.b } }, .dst = i.dst, .is_fp = false };
                } else null,
                .mov,
                .fmov,
                .add_shl_imm,
                .sub_shl_imm,
                .cmp_trap,
                .sadd_trap,
                .uadd_trap,
                .ssub_trap,
                .usub_trap,
                .umul_trap,
                .smul_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
                .udiv_trap,
                .urem_trap,
                .umulh,
                .smulh,
                .sdiv_trap,
                .srem_trap,
                .udiv_unchecked,
                .urem_unchecked,
                .bit_bic,
                .add_wrap128,
                .sub_wrap128,
                .sadd_trap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .cmp128,
                .shl,
                .lsr,
                .asr,
                .ror,
                .ror_imm,
                .madd,
                .msub,
                .neg_wrap,
                .bit_not,
                .clz,
                .ctz,
                .sneg_trap,
                .sabs_trap,
                .check_narrow,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .fcmp,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .small_str_is_inline,
                .small_str_len,
                .cmp,
                .cmp_imm,
                .select,
                .select_imm,
                .select_bit,
                .load_caller_arg,
                .caller_arg_addr,
                .load_addr,
                .load_mem,
                .store_mem,
                .load_mem_idx,
                .store_mem_idx,
                .load_stack,
                .store_stack,
                .load64,
                .store64,
                .call_direct,
                .call_rc_helper,
                .call_builtin,
                .call_runtime_symbol,
                .call_indirect,
                .vmov,
                .vconst,
                .vload128,
                .vstore128,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                => null,
            };
            const info = maybe_info orelse {
                // Non-SSA rotated-loop safety: if `inst` defines any VReg used by or produced by
                // an earlier CSE table entry, evict that stale entry immediately!
                const ops_ev = inst.operands();
                if (ops_ev.def_count > 0 and count > 0) {
                    var wi: usize = 0;
                    for (table[0..count]) |e| {
                        var clob = false;
                        for (ops_ev.defSlice()) |d| {
                            if (d == e.dst) {
                                clob = true;
                                break;
                            }
                            const uses_d = switch (e.key) {
                                .const_i64, .const_f64, .const_f32, .stack_addr => false,
                                .add_imm => |k| k.lhs == d,
                                .sub_imm => |k| k.lhs == d,
                                .shl_imm => |k| k.lhs == d,
                                .lsr_imm => |k| k.lhs == d,
                                .asr_imm => |k| k.lhs == d,
                                .bit_and_imm => |k| k.lhs == d,
                                .bit_or_imm => |k| k.lhs == d,
                                .bit_xor_imm => |k| k.lhs == d,
                                .zext => |k| k.src == d,
                                .sext => |k| k.src == d,
                                .bin => |k| k.a == d or k.b == d,
                            };
                            if (uses_d) {
                                clob = true;
                                break;
                            }
                        }
                        if (!clob) {
                            table[wi] = e;
                            wi += 1;
                        }
                    }
                    count = wi;
                }
                continue;
            };

            var hit: ?MachIR.VReg = null;
            for (table[0..count]) |e| {
                if (std.meta.eql(e.key, info.key)) {
                    hit = e.dst;
                    break;
                }
            }
            if (hit) |prev_dst| {
                inst.* = if (info.is_fp)
                    .{ .fmov = .{ .dst = info.dst, .src = prev_dst } }
                else
                    .{ .mov = .{ .dst = info.dst, .src = prev_dst } };
                changed = true;
            }
            // Evict any earlier entries invalidated by `info.dst` being redefined!
            if (count > 0) {
                var wi: usize = 0;
                for (table[0..count]) |e| {
                    const clob = (e.dst == info.dst) or switch (e.key) {
                        .const_i64, .const_f64, .const_f32, .stack_addr => false,
                        .add_imm => |k| k.lhs == info.dst,
                        .sub_imm => |k| k.lhs == info.dst,
                        .shl_imm => |k| k.lhs == info.dst,
                        .lsr_imm => |k| k.lhs == info.dst,
                        .asr_imm => |k| k.lhs == info.dst,
                        .bit_and_imm => |k| k.lhs == info.dst,
                        .bit_or_imm => |k| k.lhs == info.dst,
                        .bit_xor_imm => |k| k.lhs == info.dst,
                        .zext => |k| k.src == info.dst,
                        .sext => |k| k.src == info.dst,
                        .bin => |k| k.a == info.dst or k.b == info.dst,
                    };
                    if (!clob) {
                        table[wi] = e;
                        wi += 1;
                    }
                }
                count = wi;
            }
            if (hit == null and !keyUsesVReg(info.key, info.dst) and count < table.len) {
                table[count] = .{ .key = info.key, .dst = info.dst };
                count += 1;
            }
        }
    }
    return changed;
}

/// Flow-sensitive local + unique-predecessor CSE for `add_shl_imm` (e.g. `base + (idx << 4)`
/// across load/compare/store swap blocks in `dijkstra_512`'s sift-down and sift-up!).
/// Safely handles multi-def loop operands by invalidating any cached entry whose `lhs`, `rhs`,
/// or `dst` is redefined, and only inherits from a unique non-self predecessor.
fn eliminateAddShlCse(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    if (n == 0) return;

    const Entry = struct {
        lhs: MachIR.VReg,
        rhs: MachIR.VReg,
        shift: u6,
        dst: MachIR.VReg,
    };
    const State = struct {
        entries: [12]Entry = undefined,
        count: u8 = 0,
    };

    const pred_count = try allocator.alloc(u32, n);
    defer allocator.free(pred_count);
    @memset(pred_count, 0);
    const pred0 = try allocator.alloc(u32, n);
    defer allocator.free(pred0);
    @memset(pred0, 0);

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    for (sched.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &sbuf)) |s| {
            const si = s.index();
            if (pred_count[si] == 0) pred0[si] = @intCast(bid.index());
            pred_count[si] +|= 1;
        }
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                const si = tgt.index();
                if (pred_count[si] == 0) pred0[si] = @intCast(bid.index());
                pred_count[si] +|= 1;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (blk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                const si = tb.index();
                if (pred_count[si] == 0) pred0[si] = @intCast(bid.index());
                pred_count[si] +|= 1;
            }
        }
    }

    const exit_states = try allocator.alloc(State, n);
    defer allocator.free(exit_states);
    @memset(exit_states, .{});
    const computed = try allocator.alloc(bool, n);
    defer allocator.free(computed);
    @memset(computed, false);

    for (sched.block_order) |bid| {
        const bi = bid.index();
        var st: State = .{};
        if (pred_count[bi] == 1) {
            const pi = pred0[bi];
            if (pi != bi and computed[pi]) {
                st = exit_states[pi];
            }
        }
        const blk = &func.blocks.items[bi];
        for (blk.insts.items) |*inst| {
            if (inst.* == .add_shl_imm) {
                const ash = inst.add_shl_imm;
                var hit: ?MachIR.VReg = null;
                for (st.entries[0..st.count]) |e| {
                    if (e.lhs == ash.lhs and e.rhs == ash.rhs and e.shift == ash.shift) {
                        hit = e.dst;
                        break;
                    }
                }
                if (hit) |prev_dst| {
                    inst.* = .{ .mov = .{ .dst = ash.dst, .src = prev_dst } };
                } else {
                    var wi: usize = 0;
                    for (st.entries[0..st.count]) |e| {
                        if (e.dst != ash.dst and e.lhs != ash.dst and e.rhs != ash.dst) {
                            st.entries[wi] = e;
                            wi += 1;
                        }
                    }
                    st.count = @intCast(wi);
                    if (ash.dst != ash.lhs and ash.dst != ash.rhs) {
                        if (st.count == st.entries.len) {
                            std.mem.copyForwards(Entry, st.entries[0 .. st.entries.len - 1], st.entries[1..st.entries.len]);
                            st.count -= 1;
                        }
                        st.entries[st.count] = .{ .lhs = ash.lhs, .rhs = ash.rhs, .shift = ash.shift, .dst = ash.dst };
                        st.count += 1;
                    }
                    continue;
                }
            }
            const ops = inst.operands();
            if (ops.is_call) {
                st.count = 0;
                continue;
            }
            if (ops.def_count > 0) {
                var wi: usize = 0;
                for (st.entries[0..st.count]) |e| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == e.dst or d == e.lhs or d == e.rhs) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        st.entries[wi] = e;
                        wi += 1;
                    }
                }
                st.count = @intCast(wi);
            }
        }
        exit_states[bi] = st;
        computed[bi] = true;
    }
}

/// Pure `MachIR`-level Loop-Invariant Code Motion (Z3 #261):
/// Hoists pure single-def loop-invariant instructions (`const_i64`, `const_f32`/`f64`,
/// `stack_addr`, `load_addr`, invariant ALU/shift/address math) from natural loops
/// into a unique dominating preheader block (`ext_preds == 1`, `.jump = hdr`).
fn hoistLoopInvariants(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const b_count = func.blocks.items.len;
    const vreg_count: usize = func.vreg_count;
    if (b_count < 3 or vreg_count == 0) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const is_hdr = try allocator.alloc(bool, b_count);
    defer allocator.free(is_hdr);
    @memset(is_hdr, false);
    var any_loop = false;
    for (sched.loop_header) |mh| {
        if (mh) |h| {
            is_hdr[h.index()] = true;
            any_loop = true;
        }
    }
    if (!any_loop) return;

    const def_counts = try allocator.alloc(u32, vreg_count);
    defer allocator.free(def_counts);
    @memset(def_counts, 0);
    const def_block = try allocator.alloc(?MachIR.BlockId, vreg_count);
    defer allocator.free(def_block);
    @memset(def_block, null);
    // Z3 #345(b): Track VRegs whose EVERY definition in the entire function is the exact same
    // `const_i64(val)` or `stack_addr(slot_offset)` (and not a function parameter), so redundant
    // in-loop definitions (e.g. `4100` in `dijkstra_512` heap init or `stack_addr` in `aoc_parse_160k`!)
    // can be hoisted once to the loop preheader and deleted from the loop body.
    const UniformDef = union(enum) { none, const_i64: i64, stack_addr: u32, varied };
    const uniform_def = try allocator.alloc(UniformDef, vreg_count);
    defer allocator.free(uniform_def);
    @memset(uniform_def, .none);

    for (func.params.items) |p| {
        def_counts[p.index()] +|= 1;
        def_block[p.index()] = .entry;
        uniform_def[p.index()] = .varied;
    }
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                const di = d.index();
                def_counts[di] +|= 1;
                def_block[di] = bid;
                if (inst == .const_i64) {
                    const v = inst.const_i64.value;
                    uniform_def[di] = switch (uniform_def[di]) {
                        .none => .{ .const_i64 = v },
                        .const_i64 => |prev| if (prev == v) uniform_def[di] else .varied,
                        .stack_addr, .varied => .varied,
                    };
                } else if (inst == .stack_addr) {
                    const off = inst.stack_addr.slot_offset;
                    uniform_def[di] = switch (uniform_def[di]) {
                        .none => .{ .stack_addr = off },
                        .stack_addr => |prev| if (prev == off) uniform_def[di] else .varied,
                        .const_i64, .varied => .varied,
                    };
                } else {
                    uniform_def[di] = .varied;
                }
            }
        }
    }

    const in_this_loop = try allocator.alloc(bool, b_count);
    defer allocator.free(in_this_loop);
    const reaches_loop = try allocator.alloc(bool, b_count);
    defer allocator.free(reaches_loop);
    var bfs_queue: std.ArrayList(u32) = .empty;
    defer bfs_queue.deinit(allocator);
    const slot_count = func.stack_slots.items.len;
    const slot_unsafe = try allocator.alloc(bool, slot_count);
    defer allocator.free(slot_unsafe);

    // Precompute CSR predecessor lists over reachable blocks so backward reachability is O(V+E).
    const pred_counts = try allocator.alloc(u32, b_count);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    var total_edges: usize = 0;
    for (sched.block_order) |bid| {
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
            pred_counts[s.index()] += 1;
            total_edges += 1;
        }
    }
    const pred_offs = try allocator.alloc(u32, b_count + 1);
    defer allocator.free(pred_offs);
    pred_offs[0] = 0;
    for (0..b_count) |i| pred_offs[i + 1] = pred_offs[i] + pred_counts[i];
    const pred_fill = try allocator.alloc(u32, b_count);
    defer allocator.free(pred_fill);
    @memcpy(pred_fill, pred_offs[0..b_count]);
    const preds = try allocator.alloc(u32, total_edges);
    defer allocator.free(preds);
    for (sched.block_order) |bid| {
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
            preds[pred_fill[s.index()]] = @intCast(bid.index());
            pred_fill[s.index()] += 1;
        }
    }

    for (0..b_count) |h_idx| {
        if (!is_hdr[h_idx]) continue;
        const hdr: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(h_idx)));

        @memset(in_this_loop, false);
        var loop_has_call = false;
        var loop_has_mem_write = false;
        for (sched.block_order) |bid| {
            if (sched.isInLoop(bid, hdr)) {
                in_this_loop[bid.index()] = true;
                for (func.blocks.items[bid.index()].insts.items) |inst| {
                    if (inst.operands().is_call) loop_has_call = true;
                    if (inst.writesMemory()) loop_has_mem_write = true;
                }
                if (func.blocks.items[bid.index()].term == .tail_call) {
                    loop_has_call = true;
                    loop_has_mem_write = true;
                }
            }
        }

        // Require a unique external predecessor `ext_pred` (either `.jump = hdr` directly, or a
        // conditional branch whose single edge into `hdr` can be lazily split into a preheader
        // block when an invariant instruction is actually hoisted).
        var preheader: ?MachIR.BlockId = null;
        var splittable_pred: ?MachIR.BlockId = null;
        var ext_preds: u32 = 0;
        for (sched.block_order) |bid| {
            if (in_this_loop[bid.index()]) continue;
            var succ_buf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
                if (s == hdr) {
                    ext_preds += 1;
                    switch (func.blocks.items[bid.index()].term) {
                        .jump => preheader = bid,
                        .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit, .branch_fcmp => splittable_pred = bid,
                        .jump_table, .ret, .tail_call, .trap => {},
                    }
                }
            }
        }
        if (ext_preds != 1) continue;
        if (preheader == null and splittable_pred == null) continue;

        // Z3 #272 & #278: Determine which local stack slots are provably immutable across loop `L`:
        //   - Always unsafe if `store_stack` modifies slot `si` inside `L`, or `call_direct` stack-args /
        //     `tail_call` staging references `si` in a block reaching/inside `L`.
        //   - If `L` contains ANY call, also unsafe if `stack_addr(si)` exists in any block reaching/inside `L`.
        //   - If `L` is CALL-FREE (no `call_*` inside `L`), a `stack_addr(si)` BEFORE `L` only makes `si`
        //     unsafe if a VReg derived from `stack_addr(si)` is stored to memory as a value or used inside `L`
        //     (Roc calls never retain pointers to caller stack slots!).
        if (slot_count > 0) {
            @memset(reaches_loop, false);
            bfs_queue.clearRetainingCapacity();
            for (sched.block_order) |bid| {
                if (in_this_loop[bid.index()]) {
                    reaches_loop[bid.index()] = true;
                    try bfs_queue.append(allocator, @intCast(bid.index()));
                }
            }
            if (!loop_has_call and !loop_has_mem_write) {
                // A loop with zero calls and zero memory writes cannot mutate any
                // stack slot on any path, so every `load_stack` in `L` is invariant.
                @memset(slot_unsafe, false);
            } else {
                var q_head: usize = 0;
                while (q_head < bfs_queue.items.len) : (q_head += 1) {
                    const cur = bfs_queue.items[q_head];
                    for (preds[pred_offs[cur]..pred_offs[cur + 1]]) |p_idx| {
                        if (!reaches_loop[p_idx]) {
                            reaches_loop[p_idx] = true;
                            try bfs_queue.append(allocator, p_idx);
                        }
                    }
                }

                // Track VRegs derived from `stack_addr` (for call-free loop alias precision).
                const vr_slot = try allocator.alloc(i32, vreg_count);
                defer allocator.free(vr_slot);
                @memset(vr_slot, -1); // -1 = none, >=0 = slot index, -2 = unknown/multiple
                if (!loop_has_call) {
                    while (true) {
                        var ch = false;
                        for (sched.block_order) |bid| {
                            if (!reaches_loop[bid.index()]) continue;
                            for (func.blocks.items[bid.index()].insts.items) |inst| {
                                if (inst == .stack_addr) {
                                    const di = inst.stack_addr.dst.index();
                                    if (di >= vreg_count) continue;
                                    const sid: i32 = if (func.stackSlotContaining(inst.stack_addr.slot_offset)) |si| @intCast(si) else -2;
                                    const next: i32 = if (vr_slot[di] == -1) sid else if (vr_slot[di] == sid) sid else -2;
                                    if (vr_slot[di] != next) {
                                        vr_slot[di] = next;
                                        ch = true;
                                    }
                                } else if (inst == .load_mem or inst == .load_mem_idx or inst == .load64 or inst == .load_stack or inst == .vload128) {
                                    // Loading a value FROM a stack-derived pointer reads the slot's
                                    // data, not its address (any slot whose address was stored into
                                    // memory is already marked unsafe by `stored_val` below).
                                } else {
                                    const ops = inst.operands();
                                    if (ops.def_count == 0) continue;
                                    var src_sid: i32 = -1;
                                    for (ops.useSlice()) |u| {
                                        if (u.index() < vreg_count and vr_slot[u.index()] != -1) {
                                            const us = vr_slot[u.index()];
                                            src_sid = if (src_sid == -1) us else if (src_sid == us) us else -2;
                                        }
                                    }
                                    if (src_sid != -1) {
                                        for (ops.defSlice()) |d| {
                                            const di = d.index();
                                            if (di >= vreg_count) continue;
                                            const next: i32 = if (vr_slot[di] == -1) src_sid else if (vr_slot[di] == src_sid) src_sid else -2;
                                            if (vr_slot[di] != next) {
                                                vr_slot[di] = next;
                                                ch = true;
                                            }
                                        }
                                    }
                                }
                            }
                        }
                        if (!ch) break;
                    }
                }

                @memset(slot_unsafe, false);
                for (sched.block_order) |bid| {
                    const b_in = in_this_loop[bid.index()];
                    const b_reach = reaches_loop[bid.index()];
                    if (!b_reach) continue;
                    for (func.blocks.items[bid.index()].insts.items) |inst| {
                        if (inst == .stack_addr) {
                            if (loop_has_call or b_in) {
                                if (func.stackSlotContaining(inst.stack_addr.slot_offset)) |si| {
                                    slot_unsafe[si] = true;
                                } else {
                                    @memset(slot_unsafe, true);
                                }
                            }
                        } else if (inst == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                            if (func.stackSlotContaining(inst.call_direct.stack_args_slot_offset)) |si| {
                                slot_unsafe[si] = true;
                            } else {
                                @memset(slot_unsafe, true);
                            }
                        } else if (b_in and inst == .store_stack) {
                            const st = inst.store_stack;
                            if (func.stackSlotContaining(st.slot_offset)) |si| {
                                slot_unsafe[si] = true;
                            } else {
                                @memset(slot_unsafe, true);
                            }
                        }
                        if (!loop_has_call) {
                            // Mark slot unsafe if any stack-derived pointer is stored as a value to memory
                            // or passed to a call reaching `L` (which may store it to memory) OR used inside `L`.
                            const stored_val: ?MachIR.VReg = if (inst == .store_mem)
                                inst.store_mem.value
                            else if (inst == .store_mem_idx)
                                inst.store_mem_idx.value
                            else if (inst == .store64)
                                inst.store64.value
                            else if (inst == .store_stack)
                                inst.store_stack.value
                            else if (inst == .vstore128)
                                inst.vstore128.value
                            else
                                null;
                            if (stored_val) |sv| {
                                if (sv.index() < vreg_count and vr_slot[sv.index()] != -1) {
                                    const sid = vr_slot[sv.index()];
                                    if (sid >= 0) slot_unsafe[@intCast(sid)] = true else @memset(slot_unsafe, true);
                                }
                            }
                            const inst_ops = inst.operands();
                            if (b_in or inst_ops.is_call) {
                                for (inst_ops.useSlice()) |u| {
                                    if (u.index() < vreg_count and vr_slot[u.index()] != -1) {
                                        const sid = vr_slot[u.index()];
                                        if (sid >= 0) slot_unsafe[@intCast(sid)] = true else @memset(slot_unsafe, true);
                                    }
                                }
                            }
                        }
                    }
                    if (func.blocks.items[bid.index()].term == .tail_call) {
                        const tc = func.blocks.items[bid.index()].term.tail_call;
                        if (tc.copy_bytes > 0) {
                            if (func.stackSlotContaining(tc.staging_slot_offset)) |si| {
                                slot_unsafe[si] = true;
                            } else {
                                @memset(slot_unsafe, true);
                            }
                        }
                    }
                }
            }
        }

        const def_in_loop = try allocator.alloc(bool, vreg_count);
        defer allocator.free(def_in_loop);
        @memset(def_in_loop, false);
        for (sched.block_order) |bid| {
            if (!in_this_loop[bid.index()]) continue;
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                for (inst.operands().defSlice()) |d| {
                    if (d.index() < vreg_count) def_in_loop[d.index()] = true;
                }
            }
        }

        // Up to 3 waves to hoist short invariant chains (e.g. `load_stack` / `const` -> `add_imm` -> `shl_imm`).
        for (0..3) |_| {
            var hoisted_any = false;
            for (sched.block_order) |bid| {
                if (!in_this_loop[bid.index()]) continue;
                if (func.blocks.items[bid.index()].is_cold) continue;
                var write_i: usize = 0;
                const orig_inst_len = func.blocks.items[bid.index()].insts.items.len;
                for (0..orig_inst_len) |ii| {
                    const inst = func.blocks.items[bid.index()].insts.items[ii];
                    var can_hoist = (inst.isPure() and inst != .mov and inst != .fmov and inst != .vmov);
                    if (!can_hoist and inst == .load_stack and slot_count > 0) {
                        const ld = inst.load_stack;
                        if (func.stackSlotContaining(ld.slot_offset)) |si| {
                            const meta = func.stack_slots.items[si];
                            if (!slot_unsafe[si] and ld.slot_offset + ld.kind.byteSize() <= meta.offset + meta.size) {
                                can_hoist = true;
                            }
                        }
                    }
                    const ops = inst.operands();
                    var is_uniform_hoist = false;
                    if (can_hoist and ops.def_count == 1) {
                        const d = ops.defs[0];
                        if (loop_has_call and func.vregClass(d) == .vec128) {
                            // Never hoist caller-saved `.vec128` defs across calls in an enclosing loop.
                            can_hoist = false;
                        } else if (d.index() < vreg_count and def_counts[d.index()] > 1 and
                            ((inst == .const_i64 and uniform_def[d.index()] == .const_i64) or
                                (inst == .stack_addr and uniform_def[d.index()] == .stack_addr)))
                        {
                            is_uniform_hoist = true;
                        } else if (d.index() >= vreg_count or def_counts[d.index()] != 1) {
                            can_hoist = false;
                        } else {
                            for (ops.useSlice()) |u| {
                                if (u.index() >= vreg_count) {
                                    can_hoist = false;
                                    break;
                                }
                                if (def_counts[u.index()] == 1) {
                                    const ub = def_block[u.index()] orelse {
                                        can_hoist = false;
                                        break;
                                    };
                                    if (ub.index() < b_count and in_this_loop[ub.index()]) {
                                        can_hoist = false;
                                        break;
                                    }
                                } else if (bid == hdr and !def_in_loop[u.index()]) {
                                    // Loop-header instruction reading a loop-invariant multi-def VReg
                                    // (`flux_partition` `select_imm` on `x8, x6, x4`): guaranteed initialized at `pre`!
                                } else {
                                    can_hoist = false;
                                    break;
                                }
                            }
                        }
                    } else {
                        can_hoist = false;
                    }

                    if (can_hoist) {
                        const d = ops.defs[0];
                        if (!is_uniform_hoist or def_in_loop[d.index()]) {
                            const pre = preheader orelse blk_sp: {
                                const new_pre = try func.newBlock(false);
                                func.blocks.items[new_pre.index()].term = .{ .jump = hdr };
                                redirectEdge(func, splittable_pred.?, hdr, new_pre);
                                preheader = new_pre;
                                break :blk_sp new_pre;
                            };
                            try func.blocks.items[pre.index()].insts.append(func.allocator, inst);
                            def_block[d.index()] = pre;
                            def_in_loop[d.index()] = false;
                        }
                        hoisted_any = true;
                    } else {
                        func.blocks.items[bid.index()].insts.items[write_i] = inst;
                        write_i += 1;
                    }
                }
                func.blocks.items[bid.index()].insts.shrinkRetainingCapacity(write_i);
            }
            if (!hoisted_any) break;
        }
    }
}

/// Intra-block fusion of Z3-verified machine idioms:
///   - `ror_imm` (Z3 #257): `(x >>u k) | (x << (W - k))` for 64-bit and 32-bit rotates
///   - `madd` / `msub` (Z3 #258): single-use `mul_wrap` + `add_wrap` / `sub_wrap`
///   - `load_mem_idx` / `store_mem_idx` (Z3 #259): `[base + (idx << scale)]` addressing modes
fn fuseIdiomsAndAddressing(
    allocator: Allocator,
    func: *MachIR.Func,
    def_count: []const u32,
) Allocator.Error!void {
    const vreg_count = def_count.len;
    if (vreg_count == 0) return;

    // Exact global use counts so single-use fusion (`madd`/`msub`) never increases total ops.
    const use_count = try allocator.alloc(u32, vreg_count);
    defer allocator.free(use_count);
    @memset(use_count, 0);
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            for (inst.operands().useSlice()) |u| {
                if (u != .none and u.index() < vreg_count) use_count[u.index()] +|= 1;
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            if (t_uses[k] != .none and t_uses[k].index() < vreg_count) use_count[t_uses[k].index()] +|= 1;
        }
    }

    // Track single-def VRegs known to have upper 32 bits == 0 (for 32-bit `ror_imm`)
    // and exact constant `stack_addr` offsets across multi-def join params & `add_imm`
    // (for direct `[SP, #imm]` folding; Z3 #263).
    const is_u32_zext = try allocator.alloc(bool, vreg_count);
    defer allocator.free(is_u32_zext);
    @memset(is_u32_zext, false);
    const SaState = enum(u8) { unvisited, known, conflict };
    const sa_state = try allocator.alloc(SaState, vreg_count);
    defer allocator.free(sa_state);
    @memset(sa_state, .unvisited);
    const sa_val = try allocator.alloc(u32, vreg_count);
    defer allocator.free(sa_val);
    @memset(sa_val, 0);
    for (0..vreg_count) |vi| {
        if (def_count[vi] == 0) sa_state[vi] = .conflict;
    }
    for (func.params.items) |p| {
        if (p.index() < vreg_count) sa_state[p.index()] = .conflict;
    }
    // True fixed-point propagation (Z3 #263): a VReg has a unique known stack offset iff EVERY
    // definition yields the exact same constant stack slot offset (including loop-carried join params).
    // Monotonic lattice (`unvisited -> known -> conflict`), so convergence is guaranteed in O(V).
    while (true) {
        var sa_changed = false;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                if (ops.def_count == 0) continue;
                if (inst == .stack_addr) {
                    const sa = inst.stack_addr;
                    const di = sa.dst.index();
                    if (di >= vreg_count) continue;
                    switch (sa_state[di]) {
                        .unvisited => {
                            sa_state[di] = .known;
                            sa_val[di] = sa.slot_offset;
                            sa_changed = true;
                        },
                        .known => if (sa_val[di] != sa.slot_offset) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        },
                        .conflict => {},
                    }
                } else if (inst == .mov) {
                    const m = inst.mov;
                    const di = m.dst.index();
                    const si = m.src.index();
                    if (di >= vreg_count) continue;
                    if (si >= vreg_count or sa_state[si] == .conflict) {
                        if (sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    } else if (sa_state[si] == .known) {
                        const off = sa_val[si];
                        switch (sa_state[di]) {
                            .unvisited => {
                                sa_state[di] = .known;
                                sa_val[di] = off;
                                sa_changed = true;
                            },
                            .known => if (sa_val[di] != off) {
                                sa_state[di] = .conflict;
                                sa_changed = true;
                            },
                            .conflict => {},
                        }
                    }
                } else if (inst == .add_imm) {
                    const ai = inst.add_imm;
                    const di = ai.dst.index();
                    const si = ai.lhs.index();
                    if (di >= vreg_count) continue;
                    if (si >= vreg_count or sa_state[si] == .conflict) {
                        if (sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    } else if (sa_state[si] == .known) {
                        const sum_u64: u64 = @as(u64, sa_val[si]) + @as(u64, ai.imm);
                        if (sum_u64 <= std.math.maxInt(u32)) {
                            const off: u32 = @intCast(sum_u64);
                            switch (sa_state[di]) {
                                .unvisited => {
                                    sa_state[di] = .known;
                                    sa_val[di] = off;
                                    sa_changed = true;
                                },
                                .known => if (sa_val[di] != off) {
                                    sa_state[di] = .conflict;
                                    sa_changed = true;
                                },
                                .conflict => {},
                            }
                        } else if (sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    }
                } else {
                    for (ops.defSlice()) |d| {
                        const di = d.index();
                        if (di < vreg_count and sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    }
                }
            }
        }
        if (!sa_changed) {
            // Reject any remaining `.known` VReg that also has a def from an `.unvisited` (non-known) source.
            for (func.blocks.items) |blk| {
                for (blk.insts.items) |inst| {
                    if (inst == .mov) {
                        const m = inst.mov;
                        const di = m.dst.index();
                        const si = m.src.index();
                        if (di < vreg_count and sa_state[di] == .known and (si >= vreg_count or sa_state[si] != .known)) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    } else if (inst == .add_imm) {
                        const ai = inst.add_imm;
                        const di = ai.dst.index();
                        const si = ai.lhs.index();
                        if (di < vreg_count and sa_state[di] == .known and (si >= vreg_count or sa_state[si] != .known)) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    }
                }
            }
            if (!sa_changed) break;
        }
    }

    const stack_addr_off = try allocator.alloc(?u32, vreg_count);
    defer allocator.free(stack_addr_off);
    for (0..vreg_count) |vi| {
        stack_addr_off[vi] = if (sa_state[vi] == .known) sa_val[vi] else null;
    }

    // Monotonic fixed-point dataflow for 32-bit zero-extended VRegs (`0 <= v <= 0xFFFF_FFFF`):
    // true iff EVERY definition of `v` is guaranteed to clear bits 32..63 (handles loop-carried
    // `u32` state like SHA-256 `a..h` as well as single-def loads/zexts!).
    @memset(is_u32_zext, true);
    for (0..vreg_count) |vi| {
        if (def_count[vi] == 0) is_u32_zext[vi] = false;
    }
    for (func.params.items) |p| {
        if (p.index() < vreg_count) is_u32_zext[p.index()] = false;
    }
    while (true) {
        var z_changed = false;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                if (ops.def_count == 0) continue;
                const d = ops.defs[0];
                if (ops.def_count > 1) {
                    for (ops.defSlice()) |dd| {
                        if (dd.index() < vreg_count and is_u32_zext[dd.index()]) {
                            is_u32_zext[dd.index()] = false;
                            z_changed = true;
                        }
                    }
                    continue;
                }
                if (d.index() >= vreg_count or !is_u32_zext[d.index()]) continue;
                const produces_u32: bool = switch (inst) {
                    .zext => |z| z.from_bits <= 32,
                    .bit_and_imm => |ba| ba.imm <= std.math.maxInt(u32),
                    .const_i64 => |c| blk_c: {
                        const u: u64 = @bitCast(c.value);
                        break :blk_c u <= std.math.maxInt(u32);
                    },
                    .add_wrap32 => true,
                    .ror_imm => |r| r.is_32bit,
                    .lsr_imm => |s| s.shift >= 32 or (s.lhs.index() < vreg_count and is_u32_zext[s.lhs.index()]),
                    .load_mem => |ld| ld.kind == .u8 or ld.kind == .u16 or ld.kind == .u32,
                    .load_mem_idx => |ld| ld.kind == .u8 or ld.kind == .u16 or ld.kind == .u32,
                    .load_stack => |ld| ld.kind == .u8 or ld.kind == .u16 or ld.kind == .u32,
                    .mov => |m| m.src.index() < vreg_count and is_u32_zext[m.src.index()],
                    .bit_and => |b| (b.lhs.index() < vreg_count and is_u32_zext[b.lhs.index()]) or
                        (b.rhs.index() < vreg_count and is_u32_zext[b.rhs.index()]),
                    .bit_bic => |b| b.lhs.index() < vreg_count and is_u32_zext[b.lhs.index()],
                    .bit_or, .bit_xor => |b| (b.lhs.index() < vreg_count and is_u32_zext[b.lhs.index()]) and
                        (b.rhs.index() < vreg_count and is_u32_zext[b.rhs.index()]),
                    .select => |s| (s.true_val.index() < vreg_count and is_u32_zext[s.true_val.index()]) and
                        (s.false_val.index() < vreg_count and is_u32_zext[s.false_val.index()]),
                    .select_imm => |s| (s.true_val.index() < vreg_count and is_u32_zext[s.true_val.index()]) and
                        (s.false_val.index() < vreg_count and is_u32_zext[s.false_val.index()]),
                    .select_bit => |s| (s.on_set.index() < vreg_count and is_u32_zext[s.on_set.index()]) and
                        (s.on_clear.index() < vreg_count and is_u32_zext[s.on_clear.index()]),
                    .cmp, .cmp_imm, .fcmp, .cmp128, .small_str_is_inline, .small_str_len, .clz, .ctz => true,
                    .stack_addr,
                    .const_f64,
                    .const_f32,
                    .fmov,
                    .add_wrap,
                    .sub_wrap,
                    .mul_wrap,
                    .add_imm,
                    .sub_imm,
                    .add_shl_imm,
                    .sub_shl_imm,
                    .cmp_trap,
                    .sadd_trap,
                    .uadd_trap,
                    .ssub_trap,
                    .usub_trap,
                    .umul_trap,
                    .smul_trap,
                    .sadd_trap_imm,
                    .uadd_trap_imm,
                    .ssub_trap_imm,
                    .usub_trap_imm,
                    .udiv_trap,
                    .urem_trap,
                    .umulh,
                    .smulh,
                    .sdiv_trap,
                    .srem_trap,
                    .udiv_unchecked,
                    .urem_unchecked,
                    .add_wrap128,
                    .sub_wrap128,
                    .sadd_trap128,
                    .uadd_trap128,
                    .ssub_trap128,
                    .usub_trap128,
                    .bit_or_imm,
                    .bit_xor_imm,
                    .shl,
                    .lsr,
                    .asr,
                    .ror,
                    .shl_imm,
                    .asr_imm,
                    .madd,
                    .msub,
                    .neg_wrap,
                    .bit_not,
                    .sext,
                    .sneg_trap,
                    .sabs_trap,
                    .check_narrow,
                    .fadd,
                    .fsub,
                    .fmul,
                    .fdiv,
                    .fneg,
                    .fabs,
                    .fsqrt,
                    .int_to_float,
                    .float_to_float,
                    .float_to_bits,
                    .bits_to_float,
                    .load_caller_arg,
                    .caller_arg_addr,
                    .load_addr,
                    .store_mem,
                    .store_mem_idx,
                    .store_stack,
                    .load64,
                    .store64,
                    .call_direct,
                    .call_rc_helper,
                    .call_builtin,
                    .call_runtime_symbol,
                    .call_indirect,
                    .vmov,
                    .vconst,
                    .vload128,
                    .vstore128,
                    .mem_copy,
                    .vsplat,
                    .vpack_f64x2,
                    .vfrom_u128,
                    .vto_u128,
                    .vextract_lane,
                    .vbitmask,
                    .vsum_lanes,
                    .vunop,
                    .vbinop,
                    .vbit_select,
                    .vext_imm,
                    .vshift,
                    => false,
                };
                if (!produces_u32) {
                    is_u32_zext[d.index()] = false;
                    z_changed = true;
                }
            }
        }
        if (!z_changed) break;
    }

    const no_idx: u32 = std.math.maxInt(u32);
    const blk_def_idx = try allocator.alloc(u32, vreg_count);
    defer allocator.free(blk_def_idx);

    for (func.blocks.items) |*blk| {
        const insts = blk.insts.items;
        if (insts.len == 0) continue;
        @memset(blk_def_idx, no_idx);

        for (insts, 0..) |*inst_ptr, idx| {
            switch (inst_ptr.*) {
                .bit_or => |bo| {
                    // 1. Rotate-right recognition (Z3 #257 & #277):
                    //    `(lsr_imm x, k) | (shl_imm x, 64 - k)` -> `ror_imm(x, k, false)`
                    //    `(lsr_imm x32, k) | zext32(shl_imm x32, 32 - k)` -> `ror_imm(x32, k, true)`
                    //    `(lsr_imm x32, k) | (shl_imm x32, 32 - k)` + trailing zext32 -> `ror_imm(x32, k, true)`
                    if (bo.lhs.index() < vreg_count and bo.rhs.index() < vreg_count) {
                        const li = blk_def_idx[bo.lhs.index()];
                        const ri = blk_def_idx[bo.rhs.index()];
                        if (li != no_idx and ri != no_idx) {
                            const unwrapShl = struct {
                                fn run(all: []const MachIR.Inst, bdef: []const u32, pos: u32) ?struct { src: MachIR.VReg, shift: u6, def_pos: usize, masked32: bool } {
                                    const ins = all[pos];
                                    if (ins == .shl_imm) {
                                        return .{ .src = ins.shl_imm.lhs, .shift = ins.shl_imm.shift, .def_pos = pos, .masked32 = false };
                                    }
                                    const inner_vr: ?MachIR.VReg = if (ins == .zext and ins.zext.from_bits == 32)
                                        ins.zext.src
                                    else if (ins == .bit_and_imm and ins.bit_and_imm.imm == std.math.maxInt(u32))
                                        ins.bit_and_imm.lhs
                                    else
                                        null;
                                    if (inner_vr) |iv| {
                                        if (iv.index() < bdef.len) {
                                            const inner_pos = bdef[iv.index()];
                                            if (inner_pos != no_idx and inner_pos < pos and all[inner_pos] == .shl_imm) {
                                                return .{
                                                    .src = all[inner_pos].shl_imm.lhs,
                                                    .shift = all[inner_pos].shl_imm.shift,
                                                    .def_pos = inner_pos,
                                                    .masked32 = true,
                                                };
                                            }
                                        }
                                    }
                                    return null;
                                }
                            }.run;

                            const l_inst = insts[li];
                            const r_inst = insts[ri];
                            var lsr_src: ?MachIR.VReg = null;
                            var shl_src: ?MachIR.VReg = null;
                            var lsr_s: u6 = 0;
                            var shl_s: u6 = 0;
                            var lsr_idx: usize = 0;
                            var shl_masked32 = false;
                            if (l_inst == .lsr_imm) {
                                if (unwrapShl(insts, blk_def_idx, ri)) |sh| {
                                    lsr_src = l_inst.lsr_imm.lhs;
                                    lsr_s = l_inst.lsr_imm.shift;
                                    shl_src = sh.src;
                                    shl_s = sh.shift;
                                    lsr_idx = @min(@as(usize, li), sh.def_pos);
                                    shl_masked32 = sh.masked32;
                                }
                            } else if (r_inst == .lsr_imm) {
                                if (unwrapShl(insts, blk_def_idx, li)) |sh| {
                                    lsr_src = r_inst.lsr_imm.lhs;
                                    lsr_s = r_inst.lsr_imm.shift;
                                    shl_src = sh.src;
                                    shl_s = sh.shift;
                                    lsr_idx = @min(@as(usize, ri), sh.def_pos);
                                    shl_masked32 = sh.masked32;
                                }
                            }
                            if (lsr_src != null and lsr_src == shl_src and !vregRedefinedAfter(insts[0..idx], lsr_idx + 1, lsr_src.?)) {
                                const sum: u7 = @as(u7, lsr_s) + @as(u7, shl_s);
                                if (sum == 64 and lsr_s > 0 and !shl_masked32) {
                                    inst_ptr.* = .{ .ror_imm = .{ .dst = bo.dst, .src = lsr_src.?, .shift = lsr_s, .is_32bit = false } };
                                } else if (sum == 32 and lsr_s > 0 and lsr_src.?.index() < vreg_count and is_u32_zext[lsr_src.?.index()]) {
                                    if (shl_masked32) {
                                        inst_ptr.* = .{ .ror_imm = .{ .dst = bo.dst, .src = lsr_src.?, .shift = lsr_s, .is_32bit = true } };
                                        if (bo.dst.index() < vreg_count and def_count[bo.dst.index()] == 1) {
                                            is_u32_zext[bo.dst.index()] = true;
                                        }
                                    } else if (idx + 1 < insts.len) {
                                        const nxt = insts[idx + 1];
                                        const masks32 = (nxt == .zext and nxt.zext.src == bo.dst and nxt.zext.from_bits == 32) or
                                            (nxt == .bit_and_imm and nxt.bit_and_imm.lhs == bo.dst and nxt.bit_and_imm.imm == std.math.maxInt(u32));
                                        if (masks32 and use_count[bo.dst.index()] == 1) {
                                            inst_ptr.* = .{ .ror_imm = .{ .dst = bo.dst, .src = lsr_src.?, .shift = lsr_s, .is_32bit = true } };
                                            if (bo.dst.index() < vreg_count and def_count[bo.dst.index()] == 1) {
                                                is_u32_zext[bo.dst.index()] = true;
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                },
                .zext => |z| {
                    // Z3 #277: Eliminate redundant `zext32` on already-32-bit VRegs, and fuse
                    // `zext(add_wrap(a, b), 32)` -> `add_wrap32(a, b)` (AArch64 `ADD Wd, Wn, Wm`)!
                    if (z.from_bits == 32 and z.src.index() < vreg_count) {
                        if (is_u32_zext[z.src.index()]) {
                            inst_ptr.* = .{ .mov = .{ .dst = z.dst, .src = z.src } };
                        } else if (def_count[z.src.index()] == 1) {
                            const ai = blk_def_idx[z.src.index()];
                            if (ai != no_idx and insts[ai] == .add_wrap) {
                                const aw = insts[ai].add_wrap;
                                if (!vregRedefinedAfter(insts[0..idx], ai + 1, aw.lhs) and
                                    !vregRedefinedAfter(insts[0..idx], ai + 1, aw.rhs))
                                {
                                    inst_ptr.* = .{ .add_wrap32 = .{ .dst = z.dst, .lhs = aw.lhs, .rhs = aw.rhs } };
                                }
                            }
                        }
                    }
                },
                .add_wrap => |aw| {
                    // 2. Integer `madd` fusion (Z3 #258): `mul_wrap(a, b) + c` -> `madd(a, b, c)`
                    const tryFuse = struct {
                        fn run(
                            all: []const MachIR.Inst,
                            cur_i: usize,
                            bdef: []const u32,
                            dc: []const u32,
                            uc: []const u32,
                            cand_mul: MachIR.VReg,
                            addend: MachIR.VReg,
                            dst: MachIR.VReg,
                        ) ?MachIR.Inst {
                            if (cand_mul.index() >= dc.len) return null;
                            if (dc[cand_mul.index()] != 1 or uc[cand_mul.index()] != 1) return null;
                            const mi = bdef[cand_mul.index()];
                            if (mi == no_idx or all[mi] != .mul_wrap) return null;
                            const m = all[mi].mul_wrap;
                            if (vregRedefinedAfter(all[0..cur_i], mi + 1, m.lhs) or
                                vregRedefinedAfter(all[0..cur_i], mi + 1, m.rhs)) return null;
                            return .{ .madd = .{ .dst = dst, .mul_a = m.lhs, .mul_b = m.rhs, .addend = addend } };
                        }
                    }.run;
                    if (tryFuse(insts, idx, blk_def_idx, def_count, use_count, aw.lhs, aw.rhs, aw.dst)) |fused| {
                        inst_ptr.* = fused;
                    } else if (tryFuse(insts, idx, blk_def_idx, def_count, use_count, aw.rhs, aw.lhs, aw.dst)) |fused| {
                        inst_ptr.* = fused;
                    } else {
                        // 2b. Shifted-add fusion (Z3 #271): `x + (y << s)` -> `add_shl_imm(x, y, s)`
                        const tryShlAdd = struct {
                            fn run(
                                all: []const MachIR.Inst,
                                cur_i: usize,
                                bdef: []const u32,
                                dc: []const u32,
                                uc: []const u32,
                                cand_shl: MachIR.VReg,
                                base: MachIR.VReg,
                                dst: MachIR.VReg,
                            ) ?MachIR.Inst {
                                if (cand_shl.index() >= dc.len) return null;
                                if (dc[cand_shl.index()] != 1 or uc[cand_shl.index()] != 1) return null;
                                const si = bdef[cand_shl.index()];
                                if (si == no_idx or all[si] != .shl_imm) return null;
                                const sh = all[si].shl_imm;
                                if (vregRedefinedAfter(all[0..cur_i], si + 1, sh.lhs)) return null;
                                return .{ .add_shl_imm = .{ .dst = dst, .lhs = base, .rhs = sh.lhs, .shift = sh.shift } };
                            }
                        }.run;
                        if (tryShlAdd(insts, idx, blk_def_idx, def_count, use_count, aw.rhs, aw.lhs, aw.dst)) |fused| {
                            inst_ptr.* = fused;
                        } else if (tryShlAdd(insts, idx, blk_def_idx, def_count, use_count, aw.lhs, aw.rhs, aw.dst)) |fused| {
                            inst_ptr.* = fused;
                        }
                    }
                },
                .sub_wrap => |sw| {
                    // 3. Integer `msub` fusion (Z3 #258): `c - mul_wrap(a, b)` -> `msub(a, b, c)`
                    //    and shifted-sub fusion (Z3 #271): `c - (y << s)` -> `sub_shl_imm(c, y, s)`
                    if (sw.rhs.index() < vreg_count and def_count[sw.rhs.index()] == 1 and use_count[sw.rhs.index()] == 1) {
                        const mi = blk_def_idx[sw.rhs.index()];
                        if (mi != no_idx and insts[mi] == .mul_wrap) {
                            const m = insts[mi].mul_wrap;
                            if (!vregRedefinedAfter(insts[0..idx], mi + 1, m.lhs) and
                                !vregRedefinedAfter(insts[0..idx], mi + 1, m.rhs))
                            {
                                inst_ptr.* = .{ .msub = .{ .dst = sw.dst, .mul_a = m.lhs, .mul_b = m.rhs, .minuend = sw.lhs } };
                            }
                        } else if (mi != no_idx and insts[mi] == .shl_imm) {
                            const sh = insts[mi].shl_imm;
                            if (!vregRedefinedAfter(insts[0..idx], mi + 1, sh.lhs)) {
                                inst_ptr.* = .{ .sub_shl_imm = .{ .dst = sw.dst, .lhs = sw.lhs, .rhs = sh.lhs, .shift = sh.shift } };
                            }
                        }
                    }
                },
                .load_mem => |ld| {
                    // 4a. Direct stack-slot folding (Z3 #263): `load_mem(stack_addr(s), off)` -> `load_stack(s + off)`
                    const folded_stack = blk_ls: {
                        if (ld.base.index() < vreg_count) {
                            if (stack_addr_off[ld.base.index()]) |s_off| {
                                const sum: i64 = @as(i64, s_off) + @as(i64, ld.offset_bytes);
                                if (sum >= 0 and sum <= std.math.maxInt(u32)) {
                                    inst_ptr.* = .{ .load_stack = .{
                                        .dst = ld.dst,
                                        .slot_offset = @intCast(sum),
                                        .kind = ld.kind,
                                    } };
                                    break :blk_ls true;
                                }
                            }
                        }
                        break :blk_ls false;
                    };
                    // 4b. Indexed addressing mode folding (Z3 #259): `[base + (idx << scale)]`
                    // Keep base-offset `load_mem` when a nearby instruction in the same block loads
                    // `.u64` from `[base, #8]` so AArch64 pairs both into a single `LDP` (Z3 #303/#313)!
                    const next_pairs_ldp = ld.kind == .u64 and blk_ldp: {
                        const lim = @min(insts.len, idx + 4);
                        for (insts[idx + 1 .. lim]) |ni| {
                            if (ni == .load_mem and ni.load_mem.kind == .u64 and
                                ni.load_mem.base == ld.base and ni.load_mem.offset_bytes == 8)
                            {
                                break :blk_ldp true;
                            }
                            if (ni == .load64 and ni.load64.base == ld.base and ni.load64.offset_bytes == 8) {
                                break :blk_ldp true;
                            }
                        }
                        break :blk_ldp false;
                    };
                    if (!folded_stack and !next_pairs_ldp and ld.offset_bytes == 0) {
                        if (matchIndexedAddr(insts, idx, blk_def_idx, def_count, ld.base, ld.kind.byteSize())) |am| {
                            inst_ptr.* = .{ .load_mem_idx = .{
                                .dst = ld.dst,
                                .base = am.base,
                                .index = am.index,
                                .scale = am.scale,
                                .kind = ld.kind,
                            } };
                        }
                    }
                },
                .load64 => |ld| {
                    const folded_stack = blk_ls64: {
                        if (ld.base.index() < vreg_count) {
                            if (stack_addr_off[ld.base.index()]) |s_off| {
                                const sum: i64 = @as(i64, s_off) + @as(i64, ld.offset_bytes);
                                if (sum >= 0 and sum <= std.math.maxInt(u32)) {
                                    inst_ptr.* = .{ .load_stack = .{
                                        .dst = ld.dst,
                                        .slot_offset = @intCast(sum),
                                        .kind = .u64,
                                    } };
                                    break :blk_ls64 true;
                                }
                            }
                        }
                        break :blk_ls64 false;
                    };
                    const next_pairs_ldp64 = blk_ldp64: {
                        const lim = @min(insts.len, idx + 4);
                        for (insts[idx + 1 .. lim]) |ni| {
                            if ((ni == .load_mem and ni.load_mem.kind == .u64 and
                                ni.load_mem.base == ld.base and ni.load_mem.offset_bytes == 8) or
                                (ni == .load64 and ni.load64.base == ld.base and ni.load64.offset_bytes == 8))
                            {
                                break :blk_ldp64 true;
                            }
                        }
                        break :blk_ldp64 false;
                    };
                    if (!folded_stack and !next_pairs_ldp64 and ld.offset_bytes == 0) {
                        if (matchIndexedAddr(insts, idx, blk_def_idx, def_count, ld.base, 8)) |am| {
                            inst_ptr.* = .{ .load_mem_idx = .{
                                .dst = ld.dst,
                                .base = am.base,
                                .index = am.index,
                                .scale = am.scale,
                                .kind = .u64,
                            } };
                        }
                    }
                },
                .store_mem => |st| {
                    const folded_stack = blk_ss: {
                        if (st.base.index() < vreg_count) {
                            if (stack_addr_off[st.base.index()]) |s_off| {
                                const sum: i64 = @as(i64, s_off) + @as(i64, st.offset_bytes);
                                if (sum >= 0 and sum <= std.math.maxInt(u32)) {
                                    inst_ptr.* = .{ .store_stack = .{
                                        .slot_offset = @intCast(sum),
                                        .value = st.value,
                                        .kind = st.kind,
                                    } };
                                    break :blk_ss true;
                                }
                            }
                        }
                        break :blk_ss false;
                    };
                    const next_pairs_stp = st.kind == .u64 and blk_stp: {
                        const lim = @min(insts.len, idx + 4);
                        for (insts[idx + 1 .. lim]) |ni| {
                            if (ni == .store_mem and ni.store_mem.kind == .u64 and
                                ni.store_mem.base == st.base and ni.store_mem.offset_bytes == 8)
                            {
                                break :blk_stp true;
                            }
                        }
                        break :blk_stp false;
                    };
                    if (!folded_stack and !next_pairs_stp and st.offset_bytes == 0) {
                        if (matchIndexedAddr(insts, idx, blk_def_idx, def_count, st.base, st.kind.byteSize())) |am| {
                            inst_ptr.* = .{ .store_mem_idx = .{
                                .base = am.base,
                                .index = am.index,
                                .scale = am.scale,
                                .value = st.value,
                                .kind = st.kind,
                            } };
                        }
                    }
                },
                .store64 => |st| {
                    const folded_stack = blk_ss64: {
                        if (st.base.index() < vreg_count) {
                            if (stack_addr_off[st.base.index()]) |s_off| {
                                const sum: i64 = @as(i64, s_off) + @as(i64, st.offset_bytes);
                                if (sum >= 0 and sum <= std.math.maxInt(u32)) {
                                    inst_ptr.* = .{ .store_stack = .{
                                        .slot_offset = @intCast(sum),
                                        .value = st.value,
                                        .kind = .u64,
                                    } };
                                    break :blk_ss64 true;
                                }
                            }
                        }
                        break :blk_ss64 false;
                    };
                    if (!folded_stack and st.offset_bytes == 0) {
                        if (matchIndexedAddr(insts, idx, blk_def_idx, def_count, st.base, 8)) |am| {
                            inst_ptr.* = .{ .store_mem_idx = .{
                                .base = am.base,
                                .index = am.index,
                                .scale = am.scale,
                                .value = st.value,
                                .kind = .u64,
                            } };
                        }
                    }
                },
                .const_i64,
                .const_f64,
                .const_f32,
                .mov,
                .fmov,
                .add_wrap32,
                .mul_wrap,
                .add_imm,
                .sub_imm,
                .add_shl_imm,
                .sub_shl_imm,
                .cmp_trap,
                .sadd_trap,
                .uadd_trap,
                .ssub_trap,
                .usub_trap,
                .umul_trap,
                .smul_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
                .udiv_trap,
                .urem_trap,
                .umulh,
                .smulh,
                .sdiv_trap,
                .srem_trap,
                .udiv_unchecked,
                .urem_unchecked,
                .add_wrap128,
                .sub_wrap128,
                .sadd_trap128,
                .uadd_trap128,
                .ssub_trap128,
                .usub_trap128,
                .cmp128,
                => {},
                .bit_and => |ba| {
                    // Z3 #295: Fuse `bit_not(x) & y` -> `bit_bic(y, x)` and 32-bit
                    // `(x ^ 0xFFFFFFFF) & y` (with `is_u32_zext[y]`) -> `bit_bic(y, x)` (AArch64 `BIC`).
                    const tryBic = struct {
                        fn run(
                            all: []const MachIR.Inst,
                            cur_i: usize,
                            bdef: []const u32,
                            dc: []const u32,
                            z32: []const bool,
                            cand_inv: MachIR.VReg,
                            other: MachIR.VReg,
                            dst: MachIR.VReg,
                        ) ?MachIR.Inst {
                            if (cand_inv.index() >= dc.len or dc[cand_inv.index()] != 1) return null;
                            const ii = bdef[cand_inv.index()];
                            if (ii == no_idx) return null;
                            if (all[ii] == .bit_not) {
                                const bn = all[ii].bit_not;
                                if (!vregRedefinedAfter(all[0..cur_i], ii + 1, bn.src)) {
                                    return .{ .bit_bic = .{ .dst = dst, .lhs = other, .rhs = bn.src } };
                                }
                            } else if (all[ii] == .bit_xor_imm) {
                                const bx = all[ii].bit_xor_imm;
                                if (bx.imm == std.math.maxInt(u32) and
                                    other.index() < z32.len and z32[other.index()] and
                                    !vregRedefinedAfter(all[0..cur_i], ii + 1, bx.lhs))
                                {
                                    return .{ .bit_bic = .{ .dst = dst, .lhs = other, .rhs = bx.lhs } };
                                }
                            }
                            return null;
                        }
                    }.run;
                    if (tryBic(insts, idx, blk_def_idx, def_count, is_u32_zext, ba.lhs, ba.rhs, ba.dst)) |fused| {
                        inst_ptr.* = fused;
                    } else if (tryBic(insts, idx, blk_def_idx, def_count, is_u32_zext, ba.rhs, ba.lhs, ba.dst)) |fused| {
                        inst_ptr.* = fused;
                    }
                },
                .bit_bic,
                .bit_xor,
                .bit_and_imm,
                .bit_or_imm,
                .bit_xor_imm,
                .shl,
                .lsr,
                .asr,
                .ror,
                .shl_imm,
                .lsr_imm,
                .asr_imm,
                .ror_imm,
                .madd,
                .msub,
                .neg_wrap,
                .bit_not,
                .clz,
                .ctz,
                .sext,
                .sneg_trap,
                .sabs_trap,
                .check_narrow,
                .fadd,
                .fsub,
                .fmul,
                .fdiv,
                .fneg,
                .fabs,
                .fsqrt,
                .fcmp,
                .int_to_float,
                .float_to_float,
                .float_to_bits,
                .bits_to_float,
                .small_str_is_inline,
                .small_str_len,
                .cmp,
                .cmp_imm,
                .select,
                .select_imm,
                .select_bit,
                .stack_addr,
                .load_caller_arg,
                .caller_arg_addr,
                .load_addr,
                .load_mem_idx,
                .store_mem_idx,
                .load_stack,
                .store_stack,
                .call_direct,
                .call_rc_helper,
                .call_builtin,
                .call_runtime_symbol,
                .call_indirect,
                .vmov,
                .vconst,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
                .vextract_lane,
                .vbitmask,
                .vsum_lanes,
                .vunop,
                .vbinop,
                .vbit_select,
                .vext_imm,
                .vshift,
                => {},
                .vload128 => |*vl| {
                    if (foldVectorBaseOffset(insts, idx, blk_def_idx, def_count, vl.base, vl.offset_bytes)) |folded| {
                        vl.base = folded.base;
                        vl.offset_bytes = folded.offset_bytes;
                    }
                },
                .vstore128 => |*vs| {
                    if (foldVectorBaseOffset(insts, idx, blk_def_idx, def_count, vs.base, vs.offset_bytes)) |folded| {
                        vs.base = folded.base;
                        vs.offset_bytes = folded.offset_bytes;
                    }
                },
            }

            // Record block-local definition indices for subsequent instructions in this block.
            for (inst_ptr.operands().defSlice()) |d| {
                if (d != .none and d.index() < vreg_count) {
                    blk_def_idx[d.index()] = @intCast(idx);
                }
            }
        }
    }
}

const VectorBaseFold = struct {
    base: MachIR.VReg,
    offset_bytes: i32,
};

/// Standalone per-block pass folding `vload128`/`vstore128` base addresses via
/// `foldVectorBaseOffset`. Runs late after `hoistLoopInvariants` and
/// `eliminateAddShlCse` so unrolled vector loads/stores whose base pointer was
/// hoisted into a single loop-invariant VReg fold `add_shl_imm(ptr, iv + c, s)`
/// into `[p0, #(c << s)]`.
fn foldVectorBaseOffsets(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    var has_vec_mem = false;
    outer: for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .vload128 or inst == .vstore128) {
                has_vec_mem = true;
                break :outer;
            }
        }
    }
    if (!has_vec_mem) return;

    const vreg_count: usize = func.vreg_count;
    if (vreg_count == 0) return;

    const def_count = try allocator.alloc(u32, vreg_count);
    defer allocator.free(def_count);
    @memset(def_count, 0);
    for (func.params.items) |p| {
        if (p != .none and p.index() < vreg_count) {
            def_count[p.index()] +|= 1;
        }
    }
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                if (d != .none and d.index() < vreg_count) {
                    def_count[d.index()] +|= 1;
                }
            }
        }
    }

    const no_idx: u32 = std.math.maxInt(u32);
    const blk_def_idx = try allocator.alloc(u32, vreg_count);
    defer allocator.free(blk_def_idx);

    for (func.blocks.items) |*blk| {
        @memset(blk_def_idx, no_idx);
        const insts = blk.insts.items;
        for (insts, 0..) |*inst_ptr, idx| {
            if (inst_ptr.* == .vload128) {
                const vl = &inst_ptr.vload128;
                for (0..2) |_| {
                    const folded = foldVectorBaseOffset(insts, idx, blk_def_idx, def_count, vl.base, vl.offset_bytes) orelse break;
                    vl.base = folded.base;
                    vl.offset_bytes = folded.offset_bytes;
                }
            } else if (inst_ptr.* == .vstore128) {
                const vs = &inst_ptr.vstore128;
                for (0..2) |_| {
                    const folded = foldVectorBaseOffset(insts, idx, blk_def_idx, def_count, vs.base, vs.offset_bytes) orelse break;
                    vs.base = folded.base;
                    vs.offset_bytes = folded.offset_bytes;
                }
            }
            for (inst_ptr.operands().defSlice()) |d| {
                if (d != .none and d.index() < vreg_count) {
                    blk_def_idx[d.index()] = @intCast(idx);
                }
            }
        }
    }
}

fn isFastVecOffset(off: i64) bool {
    return (off >= 0 and (off & 15) == 0 and off <= 4095 * 16) or (off >= -256 and off <= 255);
}

/// Exact Z/(2^64)Z ring-distributivity base+offset folding for 128-bit vector loads/stores:
/// 1) `base = add_imm(p, imm)` -> `(p, cur_off + imm)`
/// 2) `base = add_shl_imm(ptr, add_imm(iv, c), s)` when an earlier live `p0 = add_shl_imm(ptr, iv, s)`
///    exists in the same block -> `(p0, cur_off + (c << s))`
/// 3) `base = add_wrap(ptr, add_imm(iv, c))` (scale 0) when an earlier live `p0 = add_wrap(ptr, iv)`
///    exists in the same block -> `(p0, cur_off + c)`.
/// Valid unconditionally for all 64-bit `ptr`, `iv`, `c`, and `s <= 3` because
/// `(ptr +% ((iv +% c) << s)) == ((ptr +% (iv << s)) +% (c << s))` mod 2^64.
fn foldVectorBaseOffset(
    insts: []const MachIR.Inst,
    cur_idx: usize,
    blk_def_idx: []const u32,
    def_count: []const u32,
    base_vr: MachIR.VReg,
    cur_off: i32,
) ?VectorBaseFold {
    const no_idx: u32 = std.math.maxInt(u32);
    if (base_vr == .none or base_vr.index() >= def_count.len) return null;
    if (def_count[base_vr.index()] != 1) return null;
    const ai = blk_def_idx[base_vr.index()];
    if (ai == no_idx or ai >= cur_idx) return null;

    if (insts[ai] == .add_imm) {
        const add = insts[ai].add_imm;
        const new_off: i64 = @as(i64, cur_off) + @as(i64, add.imm);
        if (!isFastVecOffset(new_off)) return null;
        if (vregRedefinedAfter(insts[0..cur_idx], ai, add.lhs)) return null;
        return .{ .base = add.lhs, .offset_bytes = @intCast(new_off) };
    }
    if (insts[ai] == .add_shl_imm) {
        const ash = insts[ai].add_shl_imm;
        if (ash.shift > 3) return null;
        if (ash.rhs == .none or ash.rhs.index() >= def_count.len) return null;
        if (def_count[ash.rhs.index()] != 1) return null;
        const ii = blk_def_idx[ash.rhs.index()];
        if (ii == no_idx or ii >= ai) return null;
        if (insts[ii] != .add_imm) return null;
        const idx_add = insts[ii].add_imm;
        const delta: i64 = @as(i64, idx_add.imm) << @intCast(ash.shift);
        const new_off: i64 = @as(i64, cur_off) + delta;
        if (!isFastVecOffset(new_off)) return null;
        for (0..ai) |pi| {
            if (insts[pi] != .add_shl_imm) continue;
            const prev = insts[pi].add_shl_imm;
            if (prev.lhs == ash.lhs and prev.rhs == idx_add.lhs and prev.shift == ash.shift) {
                const iv_lo: usize = @min(pi, @as(usize, ii));
                const iv_hi: usize = @max(pi, @as(usize, ii));
                if (!vregRedefinedAfter(insts[0..cur_idx], pi + 1, prev.dst) and
                    !vregRedefinedAfter(insts[0..ai], pi, ash.lhs) and
                    !vregRedefinedAfter(insts[0..iv_hi], iv_lo, idx_add.lhs))
                {
                    return .{ .base = prev.dst, .offset_bytes = @intCast(new_off) };
                }
            }
        }
        return null;
    }
    if (insts[ai] == .add_wrap) {
        const aw = insts[ai].add_wrap;
        const sides = [_][2]MachIR.VReg{
            .{ aw.lhs, aw.rhs },
            .{ aw.rhs, aw.lhs },
        };
        for (sides) |pair| {
            const ptr_v = pair[0];
            const idx_v = pair[1];
            if (idx_v == .none or idx_v.index() >= def_count.len) continue;
            if (def_count[idx_v.index()] != 1) continue;
            const ii = blk_def_idx[idx_v.index()];
            if (ii == no_idx or ii >= ai) continue;
            if (insts[ii] != .add_imm) continue;
            const idx_add = insts[ii].add_imm;
            const new_off: i64 = @as(i64, cur_off) + @as(i64, idx_add.imm);
            if (!isFastVecOffset(new_off)) continue;
            for (0..ai) |pi| {
                if (insts[pi] != .add_wrap) continue;
                const prev = insts[pi].add_wrap;
                const matches = (prev.lhs == ptr_v and prev.rhs == idx_add.lhs) or
                    (prev.lhs == idx_add.lhs and prev.rhs == ptr_v);
                if (matches) {
                    const iv_lo: usize = @min(pi, @as(usize, ii));
                    const iv_hi: usize = @max(pi, @as(usize, ii));
                    if (!vregRedefinedAfter(insts[0..cur_idx], pi + 1, prev.dst) and
                        !vregRedefinedAfter(insts[0..ai], pi, ptr_v) and
                        !vregRedefinedAfter(insts[0..iv_hi], iv_lo, idx_add.lhs))
                    {
                        return .{ .base = prev.dst, .offset_bytes = @intCast(new_off) };
                    }
                }
            }
        }
        return null;
    }
    return null;
}

const IndexedAddrMatch = struct {
    base: MachIR.VReg,
    index: MachIR.VReg,
    scale: u2,
};

fn matchIndexedAddr(
    insts: []const MachIR.Inst,
    cur_idx: usize,
    blk_def_idx: []const u32,
    def_count: []const u32,
    addr_vr: MachIR.VReg,
    elem_bytes: u32,
) ?IndexedAddrMatch {
    const no_idx: u32 = std.math.maxInt(u32);
    if (addr_vr == .none or addr_vr.index() >= def_count.len) return null;
    if (def_count[addr_vr.index()] != 1) return null;
    const ai = blk_def_idx[addr_vr.index()];
    if (ai == no_idx) return null;

    // Required scale `s` such that `(1 << s) == elem_bytes`.
    const req_scale: u2 = switch (elem_bytes) {
        1 => 0,
        2 => 1,
        4 => 2,
        8 => 3,
        else => return null,
    };

    if (insts[ai] == .add_shl_imm) {
        const ash = insts[ai].add_shl_imm;
        if (ash.shift == req_scale and
            !vregRedefinedAfter(insts[0..cur_idx], ai + 1, ash.lhs) and
            !vregRedefinedAfter(insts[0..cur_idx], ai + 1, ash.rhs))
        {
            return .{ .base = ash.lhs, .index = ash.rhs, .scale = req_scale };
        }
        return null;
    }

    if (insts[ai] != .add_wrap) return null;
    const add = insts[ai].add_wrap;

    if (req_scale == 0) {
        if (!vregRedefinedAfter(insts[0..cur_idx], ai + 1, add.lhs) and
            !vregRedefinedAfter(insts[0..cur_idx], ai + 1, add.rhs))
        {
            return .{ .base = add.lhs, .index = add.rhs, .scale = 0 };
        }
        return null;
    }

    // Check `add_wrap(base, shl_imm(idx, req_scale))` and commuted `add_wrap(shl_imm(idx, req_scale), base)`.
    const checkSide = struct {
        fn match(
            all: []const MachIR.Inst,
            ci: usize,
            add_i: usize,
            bdef: []const u32,
            dc: []const u32,
            base_v: MachIR.VReg,
            scaled_v: MachIR.VReg,
            rs: u2,
        ) ?IndexedAddrMatch {
            if (scaled_v.index() >= dc.len or dc[scaled_v.index()] != 1) return null;
            const si = bdef[scaled_v.index()];
            if (si == no_idx or all[si] != .shl_imm) return null;
            const sh = all[si].shl_imm;
            if (sh.shift != rs) return null;
            if (vregRedefinedAfter(all[0..ci], add_i + 1, base_v)) return null;
            if (vregRedefinedAfter(all[0..ci], si + 1, sh.lhs)) return null;
            return .{ .base = base_v, .index = sh.lhs, .scale = rs };
        }
    }.match;

    return checkSide(insts, cur_idx, ai, blk_def_idx, def_count, add.lhs, add.rhs, req_scale) orelse
        checkSide(insts, cur_idx, ai, blk_def_idx, def_count, add.rhs, add.lhs, req_scale);
}

/// Exact non-escaping stack-slot scalar promotion / SROA (Z3 #272):
/// Any 8-byte aligned word inside a local stack slot whose address never escapes
/// (zero remaining `stack_addr` instructions pointing into the slot) and whose
/// accesses are uniformly 8-byte `.u64` or `.f64` `load_stack`/`store_stack`
/// instructions is promoted directly into a virtual register (`mov`/`fmov`).
fn promoteNonEscapingStackSlots(allocator: Allocator, func: *MachIR.Func) Allocator.Error!bool {
    const slots = func.stack_slots.items;
    if (slots.len == 0) return false;

    const slot_escaped = try allocator.alloc(bool, slots.len);
    defer allocator.free(slot_escaped);
    @memset(slot_escaped, false);

    // 1. Identify escaped slots via remaining live `stack_addr` instructions and raw
    //    stack-slot references in `call_direct` stack-arg staging and `tail_call` staging.
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr) {
                if (func.stackSlotContaining(inst.stack_addr.slot_offset)) |si| {
                    slot_escaped[si] = true;
                } else {
                    // Unknown stack_addr outside tracked slot bounds: abort SROA conservatively.
                    return false;
                }
            } else if (inst == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                if (func.stackSlotContaining(inst.call_direct.stack_args_slot_offset)) |si| {
                    slot_escaped[si] = true;
                } else {
                    return false;
                }
            }
        }
        if (blk.term == .tail_call and blk.term.tail_call.copy_bytes > 0) {
            if (func.stackSlotContaining(blk.term.tail_call.staging_slot_offset)) |si| {
                slot_escaped[si] = true;
            } else {
                return false;
            }
        }
    }

    // 2. Assign dense word indices to 8-byte aligned non-escaped slots (up to 256 bytes each).
    const slot_word_base = try allocator.alloc(u32, slots.len);
    defer allocator.free(slot_word_base);
    const slot_word_count = try allocator.alloc(u32, slots.len);
    defer allocator.free(slot_word_count);
    var total_words: usize = 0;
    for (slots, 0..) |s, si| {
        if (!slot_escaped[si] and s.size > 0 and s.size <= 256 and (s.offset & 7) == 0 and (s.size & 7) == 0) {
            slot_word_base[si] = @intCast(total_words);
            const wc: u32 = s.size / 8;
            slot_word_count[si] = wc;
            total_words += wc;
        } else {
            slot_word_base[si] = 0;
            slot_word_count[si] = 0;
        }
    }
    if (total_words == 0) return false;

    const WordState = enum(u8) { unused, u64_ok, f64_ok, bad };
    const word_state = try allocator.alloc(WordState, total_words);
    defer allocator.free(word_state);
    @memset(word_state, .unused);
    const word_has_store = try allocator.alloc(bool, total_words);
    defer allocator.free(word_has_store);
    @memset(word_has_store, false);
    const word_needs_entry_init = try allocator.alloc(bool, total_words);
    defer allocator.free(word_needs_entry_init);
    @memset(word_needs_entry_init, false);
    const blk_written = try allocator.alloc(bool, total_words);
    defer allocator.free(blk_written);

    const recordAccess = struct {
        fn run(
            f: *const MachIR.Func,
            wb: []const u32,
            wc: []const u32,
            ws: []WordState,
            whs: []bool,
            bw: []bool,
            wnei: []bool,
            off: u32,
            kind: MachIR.MemKind,
            val_vr: MachIR.VReg,
            is_store: bool,
        ) void {
            const si = f.stackSlotContaining(off) orelse return;
            if (wc[si] == 0) return;
            const meta = f.stack_slots.items[si];
            const sz = kind.byteSize();
            const rel_start = off - meta.offset;
            const rel_end = @min(rel_start + sz, meta.size);
            const first_w = rel_start / 8;
            const last_w = (rel_end - 1) / 8;
            const class_ok = (kind == .u64 and f.vregClass(val_vr) == .gpr) or
                (kind == .f64 and f.vregClass(val_vr) == .fpr);
            if (first_w == last_w and (rel_start & 7) == 0 and rel_start + sz <= meta.size and class_ok) {
                const wi = wb[si] + first_w;
                const want: WordState = if (kind == .u64) .u64_ok else .f64_ok;
                if (ws[wi] == .unused) {
                    ws[wi] = want;
                } else if (ws[wi] != want) {
                    ws[wi] = .bad;
                }
                if (is_store) {
                    whs[wi] = true;
                    bw[wi] = true;
                } else if (!bw[wi]) {
                    wnei[wi] = true;
                }
            } else {
                var w = first_w;
                while (w <= last_w and w < wc[si]) : (w += 1) {
                    ws[wb[si] + w] = .bad;
                }
            }
        }
    }.run;

    const entry_written = try allocator.alloc(bool, total_words);
    defer allocator.free(entry_written);
    @memset(entry_written, false);
    const entry_read_before_write = try allocator.alloc(bool, total_words);
    defer allocator.free(entry_read_before_write);
    @memset(entry_read_before_write, false);

    for (func.blocks.items, 0..) |blk, bi| {
        @memset(blk_written, false);
        for (blk.insts.items) |inst| {
            if (inst == .load_stack) {
                recordAccess(func, slot_word_base, slot_word_count, word_state, word_has_store, blk_written, word_needs_entry_init, inst.load_stack.slot_offset, inst.load_stack.kind, inst.load_stack.dst, false);
                if (bi == 0) {
                    if (func.stackSlotContaining(inst.load_stack.slot_offset)) |si| {
                        if (slot_word_count[si] > 0) {
                            const wi = slot_word_base[si] + (inst.load_stack.slot_offset - slots[si].offset) / 8;
                            if (wi < total_words and !entry_written[wi]) entry_read_before_write[wi] = true;
                        }
                    }
                }
            } else if (inst == .store_stack) {
                recordAccess(func, slot_word_base, slot_word_count, word_state, word_has_store, blk_written, word_needs_entry_init, inst.store_stack.slot_offset, inst.store_stack.kind, inst.store_stack.value, true);
                if (bi == 0) {
                    if (func.stackSlotContaining(inst.store_stack.slot_offset)) |si| {
                        if (slot_word_count[si] > 0) {
                            const wi = slot_word_base[si] + (inst.store_stack.slot_offset - slots[si].offset) / 8;
                            if (wi < total_words) entry_written[wi] = true;
                        }
                    }
                }
            }
        }
    }

    // Entry block 0 dominates every reachable block: if block 0 unconditionally writes `wi`
    // before reading it, `wi` is already initialized everywhere without a redundant zero-init!
    for (0..total_words) |wi| {
        if (entry_written[wi] and !entry_read_before_write[wi]) {
            word_needs_entry_init[wi] = false;
        }
    }

    // 3. Allocate one VReg per promotable word and emit zero-init at entry only if needed.
    const word_vreg = try allocator.alloc(MachIR.VReg, total_words);
    defer allocator.free(word_vreg);
    @memset(word_vreg, .none);
    var promoted_count: usize = 0;
    var entry_inits: std.ArrayList(MachIR.Inst) = .empty;
    defer entry_inits.deinit(allocator);

    for (0..total_words) |wi| {
        if (!word_has_store[wi]) continue;
        if (word_state[wi] == .u64_ok) {
            const vr = func.newVReg();
            word_vreg[wi] = vr;
            promoted_count += 1;
            if (word_needs_entry_init[wi]) {
                try entry_inits.append(allocator, .{ .const_i64 = .{ .dst = vr, .value = 0 } });
            }
        } else if (word_state[wi] == .f64_ok) {
            const vr = try func.newFReg();
            word_vreg[wi] = vr;
            promoted_count += 1;
            if (word_needs_entry_init[wi]) {
                try entry_inits.append(allocator, .{ .const_f64 = .{ .dst = vr, .bits = 0 } });
            }
        }
    }
    if (promoted_count == 0) return false;

    if (entry_inits.items.len > 0) {
        const entry_blk = &func.blocks.items[0];
        var prepended: std.ArrayList(MachIR.Inst) = .empty;
        errdefer prepended.deinit(func.allocator);
        try prepended.ensureTotalCapacity(func.allocator, entry_inits.items.len + entry_blk.insts.items.len);
        prepended.appendSliceAssumeCapacity(entry_inits.items);
        prepended.appendSliceAssumeCapacity(entry_blk.insts.items);
        entry_blk.insts.deinit(func.allocator);
        entry_blk.insts = prepended;
    }

    // 4. Rewrite promoted `load_stack` / `store_stack` into pure register `mov` / `fmov`.
    for (func.blocks.items) |*blk| {
        for (blk.insts.items) |*inst| {
            if (inst.* == .load_stack) {
                const ld = inst.load_stack;
                if (func.stackSlotContaining(ld.slot_offset)) |si| {
                    if (slot_word_count[si] > 0) {
                        const wi = slot_word_base[si] + (ld.slot_offset - slots[si].offset) / 8;
                        const vr = word_vreg[wi];
                        if (vr != .none) {
                            inst.* = if (ld.kind == .f64)
                                .{ .fmov = .{ .dst = ld.dst, .src = vr } }
                            else
                                .{ .mov = .{ .dst = ld.dst, .src = vr } };
                        }
                    }
                }
            } else if (inst.* == .store_stack) {
                const st = inst.store_stack;
                if (func.stackSlotContaining(st.slot_offset)) |si| {
                    if (slot_word_count[si] > 0) {
                        const wi = slot_word_base[si] + (st.slot_offset - slots[si].offset) / 8;
                        const vr = word_vreg[wi];
                        if (vr != .none) {
                            inst.* = if (st.kind == .f64)
                                .{ .fmov = .{ .dst = vr, .src = st.value } }
                            else
                                .{ .mov = .{ .dst = vr, .src = st.value } };
                        }
                    }
                }
            }
        }
    }
    return true;
}

/// Empty-header while-loop rotation (Z3 #275):
/// When a natural loop header `hdr != .entry` contains zero instructions, terminates
/// in a 2-way branch separating loop body from loop exit, and every predecessor of
/// `hdr` ends in `.jump(hdr)`, clone `hdr.term` into every predecessor so the loop
/// latch branches directly back to the body with zero unconditional `b` back-edge!
fn rotateLoops(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const b_count = func.blocks.items.len;
    if (b_count < 3) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const is_trap_target = try allocator.alloc(bool, b_count);
    defer allocator.free(is_trap_target);
    @memset(is_trap_target, false);
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (inst.trapBlocks(&tb_buf)) |tb| {
                is_trap_target[tb.index()] = true;
            }
        }
    }

    const is_hdr = try allocator.alloc(bool, b_count);
    defer allocator.free(is_hdr);
    @memset(is_hdr, false);
    for (sched.loop_header) |mh| {
        if (mh) |h| is_hdr[h.index()] = true;
    }

    var jump_preds: std.ArrayList(MachIR.BlockId) = .empty;
    defer jump_preds.deinit(allocator);

    for (1..b_count) |h_idx| {
        if (!is_hdr[h_idx] or is_trap_target[h_idx]) continue;
        const hdr: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(h_idx)));
        const hblk = &func.blocks.items[h_idx];
        if (hblk.insts.items.len != 0) continue;
        const is_two_way = switch (hblk.term) {
            .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit => true,
            .jump, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
        };
        if (!is_two_way) continue;

        var succ_buf: [2]MachIR.BlockId = undefined;
        const hsuccs = func.termSuccs(hblk.term, &succ_buf);
        if (hsuccs.len != 2 or hsuccs[0] == hsuccs[1] or hsuccs[0] == hdr or hsuccs[1] == hdr) continue;
        const in0 = sched.isInLoop(hsuccs[0], hdr);
        const in1 = sched.isInLoop(hsuccs[1], hdr);
        if (in0 == in1) continue; // need exactly one body edge and one exit edge

        jump_preds.clearRetainingCapacity();
        var has_in_loop_jump = false;
        var has_non_jump_in_loop = false;
        var all_preds_jump = true;
        for (sched.block_order) |bid| {
            const pblk = &func.blocks.items[bid.index()];
            var ps_buf: [2]MachIR.BlockId = undefined;
            var targets_hdr = false;
            for (func.termSuccs(pblk.term, &ps_buf)) |s| {
                if (s == hdr) {
                    targets_hdr = true;
                    break;
                }
            }
            if (!targets_hdr) continue;
            if (bid == hdr) {
                all_preds_jump = false;
                has_non_jump_in_loop = true;
                break;
            }
            const in_loop = sched.isInLoop(bid, hdr);
            if (pblk.term != .jump) {
                all_preds_jump = false;
                if (in_loop) {
                    has_non_jump_in_loop = true;
                    break;
                }
            } else {
                if (in_loop) has_in_loop_jump = true;
                try jump_preds.append(allocator, bid);
            }
        }
        if (has_non_jump_in_loop or !has_in_loop_jump) continue;

        const cloned_term = hblk.term;
        if (all_preds_jump and jump_preds.items.len >= 2) {
            // Classic rotation: clone header branch into all `.jump` predecessors (both entry and back-edges).
            for (jump_preds.items) |pbid| {
                func.blocks.items[pbid.index()].term = cloned_term;
            }
        } else {
            // Conditional pre-entry rotation: clone header branch into all in-loop `.jump` back-edges,
            // keeping `hdr` intact as the entry guard for conditional external predecessors!
            for (jump_preds.items) |pbid| {
                if (sched.isInLoop(pbid, hdr)) {
                    func.blocks.items[pbid.index()].term = cloned_term;
                }
            }
        }
    }
}

/// Intra-block `load_stack`/`store_stack` forwarding, sub-word `.u64 -> .u8/.u16/.u32`
/// zero-extension forwarding, and redundant self-store deletion (Z3 #278).
fn forwardAndCleanStackSlots(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const slots = func.stack_slots.items;
    if (slots.len == 0) return;
    const slot_escaped = try allocator.alloc(bool, slots.len);
    defer allocator.free(slot_escaped);
    @memset(slot_escaped, false);

    // Z3 #288: Monotonic stack-pointer provenance (`vr_slot`) so disjoint heap stores
    // (`store_mem`/`store_mem_idx`/`store64`/`vstore128` whose base is NOT derived from
    // any `stack_addr`) do NOT invalidate forwarded/self-store stack entries for slots
    // whose address is never stored to memory!
    const vreg_count: usize = func.vreg_count;
    const vr_slot = try allocator.alloc(i32, vreg_count);
    defer allocator.free(vr_slot);
    @memset(vr_slot, -1); // -1 = non-stack, >= 0 = slot index, -2 = unknown/multiple
    const slot_addr_stored = try allocator.alloc(bool, slots.len);
    defer allocator.free(slot_addr_stored);
    @memset(slot_addr_stored, false);
    var any_unknown_addr_stored = false;

    if (slots.len > 0 and vreg_count > 0) {
        while (true) {
            var ch = false;
            for (func.blocks.items) |blk| {
                for (blk.insts.items) |inst| {
                    if (inst == .stack_addr) {
                        const di = inst.stack_addr.dst.index();
                        if (di >= vreg_count) continue;
                        const sid: i32 = if (func.stackSlotContaining(inst.stack_addr.slot_offset)) |si| @intCast(si) else -2;
                        const next: i32 = if (vr_slot[di] == -1) sid else if (vr_slot[di] == sid) sid else -2;
                        if (vr_slot[di] != next) {
                            vr_slot[di] = next;
                            ch = true;
                        }
                    } else {
                        const ops = inst.operands();
                        if (ops.def_count == 0) continue;
                        var src_sid: i32 = -1;
                        for (ops.useSlice()) |u| {
                            if (u.index() < vreg_count and vr_slot[u.index()] != -1) {
                                const us = vr_slot[u.index()];
                                src_sid = if (src_sid == -1) us else if (src_sid == us) us else -2;
                            }
                        }
                        if (src_sid != -1) {
                            for (ops.defSlice()) |d| {
                                const di = d.index();
                                if (di >= vreg_count) continue;
                                const next: i32 = if (vr_slot[di] == -1) src_sid else if (vr_slot[di] == src_sid) src_sid else -2;
                                if (vr_slot[di] != next) {
                                    vr_slot[di] = next;
                                    ch = true;
                                }
                            }
                        }
                    }
                }
            }
            if (!ch) break;
        }
    }

    var any_unknown_escape = false;
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr) {
                if (func.stackSlotContaining(inst.stack_addr.slot_offset)) |si| {
                    slot_escaped[si] = true;
                } else {
                    any_unknown_escape = true;
                }
            } else if (inst == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                if (func.stackSlotContaining(inst.call_direct.stack_args_slot_offset)) |si| {
                    slot_escaped[si] = true;
                    slot_addr_stored[si] = true;
                } else {
                    any_unknown_escape = true;
                    any_unknown_addr_stored = true;
                }
            }
            const stored_val: ?MachIR.VReg = if (inst == .store_mem)
                inst.store_mem.value
            else if (inst == .store_mem_idx)
                inst.store_mem_idx.value
            else if (inst == .store64)
                inst.store64.value
            else if (inst == .store_stack)
                inst.store_stack.value
            else
                null;
            if (stored_val) |sv| {
                if (sv.index() < vreg_count and vr_slot[sv.index()] != -1) {
                    const sid = vr_slot[sv.index()];
                    if (sid >= 0) slot_addr_stored[@intCast(sid)] = true else any_unknown_addr_stored = true;
                }
            }
        }
        if (blk.term == .tail_call and blk.term.tail_call.copy_bytes > 0) {
            if (func.stackSlotContaining(blk.term.tail_call.staging_slot_offset)) |si| {
                slot_escaped[si] = true;
                slot_addr_stored[si] = true;
            } else {
                any_unknown_escape = true;
                any_unknown_addr_stored = true;
            }
        }
    }

    const Entry = struct {
        start: u32,
        end: u32,
        kind: MachIR.MemKind,
        val: MachIR.VReg,
        slot_idx: ?usize,
    };

    // Z3 #300 + #328(b): Traverse reachable blocks in RPO order so unique-predecessor blocks
    // always inherit their predecessor's most recent 32 stack-slot entries (eliminates cross-block
    // `load_stack` -> `store_stack` round-trips in `nbody_f64` and `dict_100k`!).
    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    // Z3 #341: Joint VReg + non-escaped aligned `.u64` stack-word Kildall constant propagation
    // (proves loop-carried stack-stored list lengths like `nbody_f64` `x.len == y.len == z.len == 5`!).
    if (!any_unknown_escape and !any_unknown_addr_stored and vreg_count > 0) {
        const slot_eligible = try allocator.alloc(bool, slots.len);
        defer allocator.free(slot_eligible);
        for (slots, 0..) |_, si| {
            slot_eligible[si] = !slot_escaped[si] and !slot_addr_stored[si];
        }
        var word_offsets: std.ArrayList(u32) = .empty;
        defer word_offsets.deinit(allocator);
        for (sched.block_order) |bid| {
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                const access: ?struct { off: u32, kind: MachIR.MemKind } = if (inst == .store_stack)
                    .{ .off = inst.store_stack.slot_offset, .kind = inst.store_stack.kind }
                else if (inst == .load_stack)
                    .{ .off = inst.load_stack.slot_offset, .kind = inst.load_stack.kind }
                else
                    null;
                if (access) |acc| {
                    if (func.stackSlotContaining(acc.off)) |si| {
                        if (!slot_eligible[si]) continue;
                        if (acc.kind != .u64 or (acc.off - slots[si].offset) % 8 != 0) {
                            slot_eligible[si] = false;
                            continue;
                        }
                        if (inst == .store_stack) {
                            var found = false;
                            for (word_offsets.items) |wo| {
                                if (wo == acc.off) {
                                    found = true;
                                    break;
                                }
                            }
                            if (!found) try word_offsets.append(allocator, acc.off);
                        }
                    }
                }
            }
        }
        // Compact `word_offsets` to only offsets belonging to still-eligible slots.
        var w_write: usize = 0;
        for (word_offsets.items) |wo| {
            if (func.stackSlotContaining(wo)) |si| {
                if (slot_eligible[si]) {
                    word_offsets.items[w_write] = wo;
                    w_write += 1;
                }
            }
        }
        word_offsets.shrinkRetainingCapacity(w_write);

        if (word_offsets.items.len > 0) {
            const Lat = union(enum) { top, known: i64, bottom };
            const meetLat = struct {
                fn m(a: Lat, b: Lat) Lat {
                    return switch (a) {
                        .top => b,
                        .bottom => .bottom,
                        .known => |av| switch (b) {
                            .top => a,
                            .bottom => .bottom,
                            .known => |bv| if (av == bv) a else .bottom,
                        },
                    };
                }
                fn findWord(offs: []const u32, off: u32) ?usize {
                    for (offs, 0..) |o, idx| {
                        if (o == off) return idx;
                    }
                    return null;
                }
            };
            const vlat = try allocator.alloc(Lat, vreg_count);
            defer allocator.free(vlat);
            @memset(vlat, .top);
            for (func.params.items) |p| {
                if (p.index() < vreg_count) vlat[p.index()] = .bottom;
            }
            const wlat = try allocator.alloc(Lat, word_offsets.items.len);
            defer allocator.free(wlat);
            @memset(wlat, .top);

            var iter: usize = 0;
            while (iter < 16) : (iter += 1) {
                var ch = false;
                for (sched.block_order) |bid| {
                    for (func.blocks.items[bid.index()].insts.items) |inst| {
                        if (inst == .const_i64) {
                            const di = inst.const_i64.dst.index();
                            if (di < vreg_count) {
                                const next = meetLat.m(vlat[di], .{ .known = inst.const_i64.value });
                                if (!std.meta.eql(vlat[di], next)) {
                                    vlat[di] = next;
                                    ch = true;
                                }
                            }
                        } else if (inst == .mov) {
                            const di = inst.mov.dst.index();
                            const si_v = inst.mov.src.index();
                            if (di < vreg_count) {
                                const src_l: Lat = if (si_v < vreg_count) vlat[si_v] else .bottom;
                                const next = meetLat.m(vlat[di], src_l);
                                if (!std.meta.eql(vlat[di], next)) {
                                    vlat[di] = next;
                                    ch = true;
                                }
                            }
                        } else if (inst == .load_stack) {
                            const ls = inst.load_stack;
                            const di = ls.dst.index();
                            if (di < vreg_count) {
                                const src_l: Lat = if (ls.kind == .u64)
                                    if (meetLat.findWord(word_offsets.items, ls.slot_offset)) |wi| wlat[wi] else .bottom
                                else
                                    .bottom;
                                const next = meetLat.m(vlat[di], src_l);
                                if (!std.meta.eql(vlat[di], next)) {
                                    vlat[di] = next;
                                    ch = true;
                                }
                            }
                        } else if (inst == .store_stack) {
                            const ss = inst.store_stack;
                            if (ss.kind == .u64) {
                                if (meetLat.findWord(word_offsets.items, ss.slot_offset)) |wi| {
                                    const vi = ss.value.index();
                                    const val_l: Lat = if (vi < vreg_count) vlat[vi] else .bottom;
                                    const next = meetLat.m(wlat[wi], val_l);
                                    if (!std.meta.eql(wlat[wi], next)) {
                                        wlat[wi] = next;
                                        ch = true;
                                    }
                                }
                            }
                        } else {
                            for (inst.operands().defSlice()) |d| {
                                const di = d.index();
                                if (di < vreg_count and vlat[di] != .bottom) {
                                    vlat[di] = .bottom;
                                    ch = true;
                                }
                            }
                        }
                    }
                }
                if (!ch) break;
            }

            // Replace `load_stack` from proven-constant non-escaped `.u64` stack words with `const_i64`!
            for (sched.block_order) |bid| {
                for (func.blocks.items[bid.index()].insts.items) |*inst| {
                    if (inst.* == .load_stack and inst.load_stack.kind == .u64 and func.vregClass(inst.load_stack.dst) == .gpr) {
                        if (meetLat.findWord(word_offsets.items, inst.load_stack.slot_offset)) |wi| {
                            if (wlat[wi] == .known) {
                                const dst = inst.load_stack.dst;
                                inst.* = .{ .const_i64 = .{ .dst = dst, .value = wlat[wi].known } };
                            }
                        }
                    }
                }
            }
        }
    }

    // Record predecessors (up to 4) for RPO single-pred forwarding and multi-pred intersection meet (Z3 #350).
    const n_blocks = func.blocks.items.len;
    const pred_count = try allocator.alloc(u32, n_blocks);
    defer allocator.free(pred_count);
    const block_preds = try allocator.alloc([4]u32, n_blocks);
    defer allocator.free(block_preds);
    @memset(pred_count, 0);
    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        const b = func.blocks.items[pi];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(b.term, &sbuf)) |s| {
            const si = s.index();
            if (si < n_blocks) {
                const c = pred_count[si];
                if (c < 4) block_preds[si][c] = @intCast(pi);
                pred_count[si] = c + 1;
            }
        }
        if (b.term == .jump_table) {
            const jt = b.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                const si = tgt.index();
                if (si < n_blocks) {
                    const c = pred_count[si];
                    if (c < 4) block_preds[si][c] = @intCast(pi);
                    pred_count[si] = c + 1;
                }
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (b.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                const si = tb.index();
                if (si < n_blocks) {
                    const c = pred_count[si];
                    if (c < 4) block_preds[si][c] = @intCast(pi);
                    pred_count[si] = c + 1;
                }
            }
        }
    }

    const ExitState = struct {
        entries: [32]Entry = undefined,
        count: u8 = 0,
        computed: bool = false,
    };
    const exit_states = try allocator.alloc(ExitState, n_blocks);
    defer allocator.free(exit_states);
    @memset(exit_states, .{});

    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        var entries: [128]Entry = undefined;
        var count: usize = 0;
        if (pred_count[bi] == 1) {
            const pi = block_preds[bi][0];
            if (pi != bi and exit_states[pi].computed) {
                const ec: usize = exit_states[pi].count;
                @memcpy(entries[0..ec], exit_states[pi].entries[0..ec]);
                count = ec;
            }
        } else if (pred_count[bi] >= 2 and pred_count[bi] <= 4) {
            // Z3 #350: Exact intersection meet across all already-visited predecessors
            // (forwards `ldr [sp, #0xd0]` across inline `list_with_capacity` `cap == 0` diamond!).
            const pc = pred_count[bi];
            var all_ready = true;
            for (0..pc) |k| {
                const pk = block_preds[bi][k];
                if (pk == bi or !exit_states[pk].computed) {
                    all_ready = false;
                    break;
                }
            }
            if (all_ready) {
                const p0 = block_preds[bi][0];
                const ec0: usize = exit_states[p0].count;
                for (exit_states[p0].entries[0..ec0]) |e| {
                    var in_all = true;
                    for (1..pc) |k| {
                        const pk = block_preds[bi][k];
                        const eck: usize = exit_states[pk].count;
                        var found = false;
                        for (exit_states[pk].entries[0..eck]) |ek| {
                            if (ek.start == e.start and ek.end == e.end and ek.kind == e.kind and ek.val == e.val) {
                                found = true;
                                break;
                            }
                        }
                        if (!found) {
                            in_all = false;
                            break;
                        }
                    }
                    if (in_all and count < entries.len) {
                        entries[count] = e;
                        count += 1;
                    }
                }
            }
        }
        var new_insts: std.ArrayList(MachIR.Inst) = .empty;
        errdefer new_insts.deinit(func.allocator);
        try new_insts.ensureTotalCapacity(func.allocator, blk.insts.items.len);

        for (blk.insts.items) |orig| {
            var inst = orig;
            var drop_inst = false;
            var pack_pair: ?struct { lo: MachIR.VReg, hi: MachIR.VReg, dst: MachIR.VReg } = null;

            if (inst == .store_stack) {
                const st = inst.store_stack;
                const s_start = st.slot_offset;
                const s_end = s_start + st.kind.byteSize();
                // Check for exact redundant self-store (`slot` already holds `st.value`).
                for (entries[0..count]) |e| {
                    if (e.start == s_start and e.end == s_end and e.kind == st.kind and e.val == st.value) {
                        drop_inst = true;
                        break;
                    }
                }
                if (!drop_inst) {
                    // Invalidate overlapping entries.
                    var wi: usize = 0;
                    for (entries[0..count]) |e| {
                        if (e.end <= s_start or e.start >= s_end) {
                            entries[wi] = e;
                            wi += 1;
                        }
                    }
                    count = wi;
                    if (count == entries.len) {
                        std.mem.copyForwards(Entry, entries[0 .. entries.len - 1], entries[1..entries.len]);
                        count = entries.len - 1;
                    }
                    entries[count] = .{
                        .start = s_start,
                        .end = s_end,
                        .kind = st.kind,
                        .val = st.value,
                        .slot_idx = func.stackSlotContaining(s_start),
                    };
                    count += 1;
                }
            } else if (inst == .load_stack) {
                const ld = inst.load_stack;
                const l_start = ld.slot_offset;
                const l_end = l_start + ld.kind.byteSize();
                var forwarded = false;
                for (entries[0..count]) |e| {
                    if (e.start == l_start and e.end == l_end and e.kind == ld.kind and
                        func.vregClass(ld.dst) == func.vregClass(e.val))
                    {
                        inst = if (ld.kind.isFloat())
                            .{ .fmov = .{ .dst = ld.dst, .src = e.val } }
                        else
                            .{ .mov = .{ .dst = ld.dst, .src = e.val } };
                        forwarded = true;
                        break;
                    }
                    // Z3 #278: Little-endian sub-word load at offset +0 of a stored `.u64` -> `zext`.
                    if (e.start == l_start and e.kind == .u64 and
                        (ld.kind == .u8 or ld.kind == .u16 or ld.kind == .u32) and
                        func.vregClass(ld.dst) == .gpr and func.vregClass(e.val) == .gpr)
                    {
                        const bits: u8 = @intCast(ld.kind.byteSize() * 8);
                        inst = .{ .zext = .{ .dst = ld.dst, .src = e.val, .from_bits = bits } };
                        forwarded = true;
                        break;
                    }
                    // Z3 #293: Little-endian upper-32-bit load at offset +4 of a stored `.u64` -> `lsr_imm 32`.
                    if (e.start + 4 == l_start and e.kind == .u64 and ld.kind == .u32 and
                        func.vregClass(ld.dst) == .gpr and func.vregClass(e.val) == .gpr)
                    {
                        inst = .{ .lsr_imm = .{ .dst = ld.dst, .lhs = e.val, .shift = 32 } };
                        forwarded = true;
                        break;
                    }
                }
                // Z3 #324: Little-endian u32-pair stack-to-u64 forwarding (`dict_100k` Robin-Hood shift):
                // `store_stack(.u32, off, lo); store_stack(.u32, off+4, hi); load_stack(.u64, off)`
                // -> `zext32(lo) | (hi << 32)` (eliminates 14-cycle partial-store forwarding stall!).
                if (!forwarded and ld.kind == .u64 and func.vregClass(ld.dst) == .gpr) {
                    var lo_vr: ?MachIR.VReg = null;
                    var hi_vr: ?MachIR.VReg = null;
                    for (entries[0..count]) |e| {
                        if (e.start == l_start and e.end == l_start + 4 and (e.kind == .u32 or e.kind == .i32) and func.vregClass(e.val) == .gpr) {
                            lo_vr = e.val;
                        } else if (e.start == l_start + 4 and e.end == l_start + 8 and (e.kind == .u32 or e.kind == .i32) and func.vregClass(e.val) == .gpr) {
                            hi_vr = e.val;
                        }
                    }
                    if (lo_vr != null and hi_vr != null) {
                        pack_pair = .{ .lo = lo_vr.?, .hi = hi_vr.?, .dst = ld.dst };
                        forwarded = true;
                    }
                }
                if (!forwarded) {
                    // Record loaded value (after invalidating any stale entries whose `.val` is redefined below).
                    var wi: usize = 0;
                    for (entries[0..count]) |e| {
                        if (e.val != ld.dst) {
                            entries[wi] = e;
                            wi += 1;
                        }
                    }
                    count = wi;
                    if (count == entries.len) {
                        std.mem.copyForwards(Entry, entries[0 .. entries.len - 1], entries[1..entries.len]);
                        count = entries.len - 1;
                    }
                    entries[count] = .{
                        .start = l_start,
                        .end = l_end,
                        .kind = ld.kind,
                        .val = ld.dst,
                        .slot_idx = func.stackSlotContaining(l_start),
                    };
                    count += 1;
                } else {
                    // Forwarded `mov`/`fmov`/`zext` defines `ld.dst`: invalidate any entry using `ld.dst`.
                    var wi: usize = 0;
                    for (entries[0..count]) |e| {
                        if (e.val != ld.dst) {
                            entries[wi] = e;
                            wi += 1;
                        }
                    }
                    count = wi;
                }
            } else {
                const ops = inst.operands();
                if (ops.is_call) {
                    // Z3 #348(a): `roc_alloc(size, align)` allocates fresh heap memory and never reads
                    // or writes any caller local stack slot; preserve all cached stack-slot entries!
                    if (inst == .call_runtime_symbol and inst.call_runtime_symbol.symbol == .roc_alloc) {
                        var wi: usize = 0;
                        for (entries[0..count]) |e| {
                            var clobbered = false;
                            for (ops.defSlice()) |d| {
                                if (e.val == d) {
                                    clobbered = true;
                                    break;
                                }
                            }
                            if (!clobbered) {
                                entries[wi] = e;
                                wi += 1;
                            }
                        }
                        count = wi;
                    } else if (inst == .call_builtin and inst.call_builtin.builtin_fn == .list_with_capacity and
                        inst.call_builtin.arg_count >= 1)
                    {
                        const dst_vr = inst.call_builtin.args[0];
                        const dst_sid: i32 = if (dst_vr.index() < vreg_count) vr_slot[dst_vr.index()] else -2;
                        if (dst_sid >= 0) {
                            var wi: usize = 0;
                            for (entries[0..count]) |e| {
                                const hit_dst = if (e.slot_idx) |si| (@as(i32, @intCast(si)) == dst_sid) else true;
                                if (!hit_dst) {
                                    entries[wi] = e;
                                    wi += 1;
                                }
                            }
                            count = wi;
                        } else if (any_unknown_escape) {
                            count = 0;
                        } else {
                            var wi: usize = 0;
                            for (entries[0..count]) |e| {
                                const esc = if (e.slot_idx) |si| slot_escaped[si] else true;
                                if (!esc) {
                                    entries[wi] = e;
                                    wi += 1;
                                }
                            }
                            count = wi;
                        }
                    } else if (any_unknown_escape) {
                        count = 0;
                    } else {
                        var wi: usize = 0;
                        for (entries[0..count]) |e| {
                            const esc = if (e.slot_idx) |si| slot_escaped[si] else true;
                            if (!esc) {
                                entries[wi] = e;
                                wi += 1;
                            }
                        }
                        count = wi;
                    }
                } else if (inst == .store_mem or inst == .store_mem_idx or inst == .store64 or inst == .vstore128 or inst == .mem_copy) {
                    const base_vr: MachIR.VReg = if (inst == .store_mem)
                        inst.store_mem.base
                    else if (inst == .store_mem_idx)
                        inst.store_mem_idx.base
                    else if (inst == .store64)
                        inst.store64.base
                    else if (inst == .vstore128)
                        inst.vstore128.base
                    else
                        inst.mem_copy.dst;
                    const base_sid: i32 = if (base_vr.index() < vreg_count) vr_slot[base_vr.index()] else -2;
                    if (base_sid == -2) {
                        // Pointer may alias any escaped stack slot.
                        if (any_unknown_escape) {
                            count = 0;
                        } else {
                            var wi: usize = 0;
                            for (entries[0..count]) |e| {
                                const esc = if (e.slot_idx) |si| slot_escaped[si] else true;
                                if (!esc) {
                                    entries[wi] = e;
                                    wi += 1;
                                }
                            }
                            count = wi;
                        }
                    } else if (base_sid >= 0) {
                        // Pointer aliases ONLY stack slot `base_sid`!
                        const target_si: usize = @intCast(base_sid);
                        var wi: usize = 0;
                        for (entries[0..count]) |e| {
                            if (e.slot_idx != null and e.slot_idx.? != target_si) {
                                entries[wi] = e;
                                wi += 1;
                            }
                        }
                        count = wi;
                    } else {
                        // Disjoint heap pointer (`base_sid == -1`): can only alias a stack slot
                        // whose address was stored into memory (`slot_addr_stored`).
                        if (any_unknown_addr_stored) {
                            count = 0;
                        } else {
                            var wi: usize = 0;
                            for (entries[0..count]) |e| {
                                const aliased = if (e.slot_idx) |si| slot_addr_stored[si] else true;
                                if (!aliased) {
                                    entries[wi] = e;
                                    wi += 1;
                                }
                            }
                            count = wi;
                        }
                    }
                }
                if (ops.def_count > 0 and count > 0) {
                    var wi: usize = 0;
                    for (entries[0..count]) |e| {
                        var clobbered = false;
                        for (ops.defSlice()) |d| {
                            if (d == e.val) {
                                clobbered = true;
                                break;
                            }
                        }
                        if (!clobbered) {
                            entries[wi] = e;
                            wi += 1;
                        }
                    }
                    count = wi;
                }
            }

            if (pack_pair) |pp| {
                const lo32 = func.newVReg();
                const hi_sh = func.newVReg();
                try new_insts.append(func.allocator, .{ .zext = .{ .dst = lo32, .src = pp.lo, .from_bits = 32 } });
                try new_insts.append(func.allocator, .{ .shl_imm = .{ .dst = hi_sh, .lhs = pp.hi, .shift = 32 } });
                try new_insts.append(func.allocator, .{ .bit_or = .{ .dst = pp.dst, .lhs = lo32, .rhs = hi_sh } });
            } else if (!drop_inst) {
                try new_insts.append(func.allocator, inst);
            }
        }
        blk.insts.deinit(func.allocator);
        blk.insts = new_insts;
        const save_cnt: usize = @min(count, exit_states[bi].entries.len);
        if (save_cnt > 0) @memcpy(exit_states[bi].entries[0..save_cnt], entries[count - save_cnt .. count]);
        exit_states[bi].count = @intCast(save_cnt);
        exit_states[bi].computed = true;
    }

    // Z3 #309: Flow-sensitive dead unescaped stack-store elimination (DSE) at exact byte-range granularity.
    // 1. Collect all distinct `load_stack` byte ranges across reachable blocks (up to 64 tracked in a u64 bitmask;
    //    any overflow range is kept in `extra_reads` and treated conservatively as always live).
    // 2. Run backward block liveness (`live_in` / `live_out`) over tracked unescaped read ranges: a store
    //    completely covering a read range kills that bit; any trap block successor conservatively unions its `live_in`.
    // 3. Delete any unescaped `store_stack` whose byte range overlaps NO live tracked read and NO extra read
    //    (e.g. a dead `Try` tag store on a fast path whose only reader sits behind a cold path that overwrites it!).
    if (!any_unknown_escape and !any_unknown_addr_stored) {
        const ReadRange = struct { start: u32, end: u32 };
        var tracked: [64]ReadRange = undefined;
        var tracked_cnt: usize = 0;
        var extra_reads = std.ArrayList(ReadRange).empty;
        defer extra_reads.deinit(allocator);
        var any_unknown_read = false;
        for (sched.block_order) |bid| {
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                if (inst == .load_stack) {
                    const ld = inst.load_stack;
                    if (func.stackSlotContaining(ld.slot_offset) != null) {
                        const rr: ReadRange = .{
                            .start = ld.slot_offset,
                            .end = ld.slot_offset + ld.kind.byteSize(),
                        };
                        var found = false;
                        for (tracked[0..tracked_cnt]) |tr| {
                            if (tr.start == rr.start and tr.end == rr.end) {
                                found = true;
                                break;
                            }
                        }
                        if (!found) {
                            if (tracked_cnt < 64) {
                                tracked[tracked_cnt] = rr;
                                tracked_cnt += 1;
                            } else {
                                try extra_reads.append(allocator, rr);
                            }
                        }
                    } else {
                        any_unknown_read = true;
                    }
                }
            }
        }
        if (!any_unknown_read) {
            const nb = func.blocks.items.len;
            const live_in = try allocator.alloc(u64, nb);
            defer allocator.free(live_in);
            const live_out = try allocator.alloc(u64, nb);
            defer allocator.free(live_out);
            const blk_gen = try allocator.alloc(u64, nb);
            defer allocator.free(blk_gen);
            const blk_kill = try allocator.alloc(u64, nb);
            defer allocator.free(blk_kill);
            @memset(live_in, 0);
            @memset(live_out, 0);
            @memset(blk_gen, 0);
            @memset(blk_kill, 0);

            for (sched.block_order) |bid| {
                const bi = bid.index();
                var gen: u64 = 0;
                var kill: u64 = 0;
                for (func.blocks.items[bi].insts.items) |inst| {
                    if (inst == .load_stack) {
                        const ld = inst.load_stack;
                        const ls = ld.slot_offset;
                        const le = ls + ld.kind.byteSize();
                        for (tracked[0..tracked_cnt], 0..) |tr, ti| {
                            if (tr.start == ls and tr.end == le) {
                                const bit = @as(u64, 1) << @intCast(ti);
                                if ((kill & bit) == 0) gen |= bit;
                                break;
                            }
                        }
                    } else if (inst == .store_stack) {
                        const st = inst.store_stack;
                        if (func.stackSlotContaining(st.slot_offset)) |si| {
                            if (!slot_escaped[si] and !slot_addr_stored[si]) {
                                const ss = st.slot_offset;
                                const se = ss + st.kind.byteSize();
                                for (tracked[0..tracked_cnt], 0..) |tr, ti| {
                                    if (ss <= tr.start and se >= tr.end) {
                                        kill |= @as(u64, 1) << @intCast(ti);
                                    }
                                }
                            }
                        }
                    }
                }
                blk_gen[bi] = gen;
                blk_kill[bi] = kill;
                live_in[bi] = gen;
            }

            var dse_changed = true;
            var dse_iter: usize = 0;
            while (dse_changed and dse_iter < 64) : (dse_iter += 1) {
                dse_changed = false;
                var oi: usize = sched.block_order.len;
                while (oi > 0) {
                    oi -= 1;
                    const bi = sched.block_order[oi].index();
                    const blk = &func.blocks.items[bi];
                    var out_m: u64 = 0;
                    var sbuf: [2]MachIR.BlockId = undefined;
                    for (func.termSuccs(blk.term, &sbuf)) |s| out_m |= live_in[s.index()];
                    if (blk.term == .jump_table) {
                        const jt = blk.term.jump_table;
                        for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len]) |tgt| {
                            out_m |= live_in[tgt.index()];
                        }
                    }
                    var tb_buf: [2]MachIR.BlockId = undefined;
                    for (blk.insts.items) |inst| {
                        for (inst.trapBlocks(&tb_buf)) |tb| out_m |= live_in[tb.index()];
                    }
                    live_out[bi] = out_m;
                    const new_in = blk_gen[bi] | (out_m & ~blk_kill[bi]);
                    if (new_in != live_in[bi]) {
                        live_in[bi] = new_in;
                        dse_changed = true;
                    }
                }
            }

            for (sched.block_order) |bid| {
                const bi = bid.index();
                const blk = &func.blocks.items[bi];
                const n_insts = blk.insts.items.len;
                if (n_insts == 0) continue;
                const keep = try allocator.alloc(bool, n_insts);
                defer allocator.free(keep);
                @memset(keep, true);
                var live: u64 = live_out[bi];
                var ii: usize = n_insts;
                var any_dead = false;
                while (ii > 0) {
                    ii -= 1;
                    const inst = blk.insts.items[ii];
                    var tb_buf: [2]MachIR.BlockId = undefined;
                    for (inst.trapBlocks(&tb_buf)) |tb| live |= live_in[tb.index()];
                    if (inst == .store_stack) {
                        const st = inst.store_stack;
                        if (func.stackSlotContaining(st.slot_offset)) |si| {
                            if (!slot_escaped[si] and !slot_addr_stored[si]) {
                                const s_start = st.slot_offset;
                                const s_end = s_start + st.kind.byteSize();
                                var overlapped = false;
                                for (extra_reads.items) |rr| {
                                    if (rr.start < s_end and rr.end > s_start) {
                                        overlapped = true;
                                        break;
                                    }
                                }
                                if (!overlapped) {
                                    for (tracked[0..tracked_cnt], 0..) |tr, ti| {
                                        if ((live & (@as(u64, 1) << @intCast(ti))) != 0 and tr.start < s_end and tr.end > s_start) {
                                            overlapped = true;
                                            break;
                                        }
                                    }
                                }
                                if (!overlapped) {
                                    keep[ii] = false;
                                    any_dead = true;
                                } else {
                                    for (tracked[0..tracked_cnt], 0..) |tr, ti| {
                                        if (s_start <= tr.start and s_end >= tr.end) {
                                            live &= ~(@as(u64, 1) << @intCast(ti));
                                        }
                                    }
                                }
                            }
                        }
                    } else if (inst == .load_stack) {
                        const ld = inst.load_stack;
                        const ls = ld.slot_offset;
                        const le = ls + ld.kind.byteSize();
                        for (tracked[0..tracked_cnt], 0..) |tr, ti| {
                            if (tr.start == ls and tr.end == le) {
                                live |= @as(u64, 1) << @intCast(ti);
                                break;
                            }
                        }
                    }
                }
                if (any_dead) {
                    var wi: usize = 0;
                    for (blk.insts.items, 0..) |inst, idx| {
                        if (keep[idx]) {
                            blk.insts.items[wi] = inst;
                            wi += 1;
                        }
                    }
                    blk.insts.shrinkRetainingCapacity(wi);
                }
            }
        }
    }
}

/// Canonicalize `branch_cmp` to pure cold trap blocks into `cmp_trap` + `.jump`,
/// merge single-predecessor linear jump chains (`A -> B`), and eliminate intra-block
/// duplicate dominated `cmp_trap` bounds checks (Z3 #279).
fn canonicalizeTrapBranchesAndMerge(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    if (n < 2) return;

    // 1. Identify non-returning trap blocks (`term == .trap`, including cold `crash_str` blocks).
    const is_pure_trap = try allocator.alloc(bool, n);
    defer allocator.free(is_pure_trap);
    for (func.blocks.items, 0..) |blk, bi| {
        is_pure_trap[bi] = (blk.term == .trap);
    }

    // 2. Convert `branch_cmp` where one arm is a pure trap block into `cmp_trap` + `.jump`.
    for (func.blocks.items) |*blk| {
        if (blk.term == .branch_cmp) {
            const b = blk.term.branch_cmp;
            if (is_pure_trap[b.if_true.index()] and !is_pure_trap[b.if_false.index()]) {
                try blk.insts.append(func.allocator, .{ .cmp_trap = .{
                    .cond = b.cond,
                    .lhs = b.lhs,
                    .rhs = b.rhs,
                    .trap_block = b.if_true,
                } });
                blk.term = .{ .jump = b.if_false };
            } else if (is_pure_trap[b.if_false.index()] and !is_pure_trap[b.if_true.index()]) {
                try blk.insts.append(func.allocator, .{ .cmp_trap = .{
                    .cond = b.cond.invert(),
                    .lhs = b.lhs,
                    .rhs = b.rhs,
                    .trap_block = b.if_false,
                } });
                blk.term = .{ .jump = b.if_true };
            }
        }
    }

    // 3. Merge single-predecessor linear blocks (`A.term == .jump(B)` with `pred_count[B] == 1`).
    const pred_counts = try allocator.alloc(u32, n);
    defer allocator.free(pred_counts);
    const is_trap_target = try allocator.alloc(bool, n);
    defer allocator.free(is_trap_target);
    const merged = try allocator.alloc(bool, n);
    defer allocator.free(merged);
    @memset(merged, false);

    // Recompute exact predecessor counts across reachable blocks.
    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);
    @memset(pred_counts, 0);
    @memset(is_trap_target, false);
    pred_counts[0] = 1;
    for (sched.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        for (blk.insts.items) |inst| {
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (inst.trapBlocks(&tb_buf)) |tb| {
                pred_counts[tb.index()] +|= 1;
                is_trap_target[tb.index()] = true;
            }
        }
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &succ_buf)) |s| {
            pred_counts[s.index()] +|= 1;
        }
    }

    for (sched.block_order) |bid| {
        const ai = bid.index();
        if (merged[ai]) continue;
        while (func.blocks.items[ai].term == .jump) {
            const target = func.blocks.items[ai].term.jump;
            const ti = target.index();
            if (ti == 0 or ti == ai or merged[ti] or is_trap_target[ti] or pred_counts[ti] != 1) break;
            // Don't merge a cold block into a hot block (or vice versa).
            if (func.blocks.items[ai].is_cold != func.blocks.items[ti].is_cold) break;
            const t_insts = func.blocks.items[ti].insts.items;
            try func.blocks.items[ai].insts.appendSlice(func.allocator, t_insts);
            func.blocks.items[ai].term = func.blocks.items[ti].term;
            func.blocks.items[ti].insts.clearRetainingCapacity();
            func.blocks.items[ti].term = .{ .trap = 0 };
            merged[ti] = true;
        }
    }

    // 4. Intra-block dominated duplicate `cmp_trap` elimination (Z3 #279).
    const SeenCmp = struct {
        cond: MachIR.CondKind,
        lhs: MachIR.VReg,
        rhs: MachIR.VReg,
    };
    for (func.blocks.items) |*blk| {
        if (blk.insts.items.len < 2) continue;
        var seen: [32]SeenCmp = undefined;
        var seen_count: usize = 0;
        var write_i: usize = 0;

        for (blk.insts.items) |inst| {
            if (inst == .cmp_trap) {
                const ct = inst.cmp_trap;
                var dup = false;
                for (seen[0..seen_count]) |sc| {
                    if (sc.cond == ct.cond and sc.lhs == ct.lhs and sc.rhs == ct.rhs) {
                        dup = true;
                        break;
                    }
                }
                if (dup) continue;
                if (seen_count < seen.len) {
                    seen[seen_count] = .{ .cond = ct.cond, .lhs = ct.lhs, .rhs = ct.rhs };
                    seen_count += 1;
                }
            } else {
                const ops = inst.operands();
                if (ops.def_count > 0 and seen_count > 0) {
                    var wi: usize = 0;
                    for (seen[0..seen_count]) |sc| {
                        var clobbered = false;
                        for (ops.defSlice()) |d| {
                            if (d == sc.lhs or d == sc.rhs) {
                                clobbered = true;
                                break;
                            }
                        }
                        if (!clobbered) {
                            seen[wi] = sc;
                            wi += 1;
                        }
                    }
                    seen_count = wi;
                }
            }
            blk.insts.items[write_i] = inst;
            write_i += 1;
        }
        blk.insts.shrinkRetainingCapacity(write_i);
    }
}

/// Tail-duplicate tiny loop latches (1..3 cheap instructions + rotated 2-way branch)
/// into all `.jump` predecessors when every predecessor ends in `.jump(latch)` (Z3 #281).
/// Eliminates unconditional `b latch` inside branches like `collatz_400k`.
fn duplicateTinyLoopLatches(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const b_count = func.blocks.items.len;
    if (b_count < 3) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const is_trap_target = try allocator.alloc(bool, b_count);
    defer allocator.free(is_trap_target);
    @memset(is_trap_target, false);
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (inst.trapBlocks(&tb_buf)) |tb| is_trap_target[tb.index()] = true;
        }
    }

    var jump_preds: std.ArrayList(MachIR.BlockId) = .empty;
    defer jump_preds.deinit(allocator);

    for (1..b_count) |li| {
        if (is_trap_target[li] or sched.loop_depth[li] == 0) continue;
        const lbid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(li)));
        const lblk = &func.blocks.items[li];
        if (lblk.is_cold or lblk.insts.items.len > 3) continue;
        const is_two_way = switch (lblk.term) {
            .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit => true,
            .jump, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
        };
        if (!is_two_way) continue;

        var succ_buf: [2]MachIR.BlockId = undefined;
        const lsuccs = func.termSuccs(lblk.term, &succ_buf);
        if (lsuccs.len != 2 or lsuccs[0] == lbid or lsuccs[1] == lbid) continue;
        // Only duplicate genuine loop latches (at least one successor exits the loop or jumps to a
        // loop header), not interior diamond merges before another bounds check.
        const is_latch_branch = blk_lb: {
            for (lsuccs) |s| {
                const si = s.index();
                if (si < b_count and (sched.loop_depth[si] < sched.loop_depth[li] or sched.loop_header[si] == s)) {
                    break :blk_lb true;
                }
            }
            break :blk_lb false;
        };
        if (!is_latch_branch) continue;

        // Require every instruction in the latch to be tiny arithmetic/mov (no calls, no memory ops).
        var all_tiny = true;
        for (lblk.insts.items) |inst| {
            const ok = inst == .mov or inst == .add_imm or inst == .sub_imm or
                inst == .add_wrap or inst == .sub_wrap or
                inst == .sadd_trap_imm or inst == .uadd_trap_imm or
                inst == .ssub_trap_imm or inst == .usub_trap_imm;
            if (!ok) {
                all_tiny = false;
                break;
            }
        }
        if (!all_tiny) continue;

        jump_preds.clearRetainingCapacity();
        var all_jump_preds = true;
        for (sched.block_order) |bid| {
            const pblk = &func.blocks.items[bid.index()];
            var ps_buf: [2]MachIR.BlockId = undefined;
            var targets_l = false;
            for (func.termSuccs(pblk.term, &ps_buf)) |s| {
                if (s == lbid) {
                    targets_l = true;
                    break;
                }
            }
            if (!targets_l) continue;
            // Never duplicate a loop header (a block with an entry from a shallower loop depth)
            // into its preheader; only duplicate interior merge/latch blocks.
            if (bid == lbid or pblk.term != .jump or sched.loop_depth[bid.index()] < sched.loop_depth[li]) {
                all_jump_preds = false;
                break;
            }
            try jump_preds.append(allocator, bid);
        }
        if (!all_jump_preds or jump_preds.items.len < 2 or jump_preds.items.len > 3) continue;

        const cloned_term = lblk.term;
        for (jump_preds.items) |pbid| {
            try func.blocks.items[pbid.index()].insts.appendSlice(func.allocator, lblk.insts.items);
            func.blocks.items[pbid.index()].term = cloned_term;
        }
    }
}

const JtHeaderInfo = struct {
    hdr: MachIR.BlockId,
    hot_blk: ?MachIR.BlockId,
    cold_blk: ?MachIR.BlockId,
    dispatch_blk: MachIR.BlockId,
};

fn isClonableJtHeaderInst(
    inst: MachIR.Inst,
    hdr: MachIR.BlockId,
    hot_blk: ?MachIR.BlockId,
    dispatch_blk: ?MachIR.BlockId,
) bool {
    if (inst.operands().is_call or inst.writesMemory()) return false;
    var tb_buf: [2]MachIR.BlockId = undefined;
    for (inst.trapBlocks(&tb_buf)) |tb| {
        if (tb == hdr) return false;
        if (hot_blk) |hb| {
            if (tb == hb) return false;
        }
        if (dispatch_blk) |db| {
            if (tb == db) return false;
        }
    }
    return true;
}

fn replaceTwoWayBranchTarget(term: MachIR.Terminator, old_target: MachIR.BlockId, new_target: MachIR.BlockId) MachIR.Terminator {
    return switch (term) {
        .branch_nz => |b| .{ .branch_nz = .{
            .cond = b.cond,
            .if_nonzero = if (b.if_nonzero == old_target) new_target else b.if_nonzero,
            .if_zero = if (b.if_zero == old_target) new_target else b.if_zero,
        } },
        .branch_cmp => |b| .{ .branch_cmp = .{
            .cond = b.cond,
            .lhs = b.lhs,
            .rhs = b.rhs,
            .if_true = if (b.if_true == old_target) new_target else b.if_true,
            .if_false = if (b.if_false == old_target) new_target else b.if_false,
        } },
        .branch_cmp_imm => |b| .{ .branch_cmp_imm = .{
            .cond = b.cond,
            .lhs = b.lhs,
            .imm = b.imm,
            .if_true = if (b.if_true == old_target) new_target else b.if_true,
            .if_false = if (b.if_false == old_target) new_target else b.if_false,
        } },
        .branch_bit => |b| .{ .branch_bit = .{
            .lhs = b.lhs,
            .bit = b.bit,
            .if_set = if (b.if_set == old_target) new_target else b.if_set,
            .if_clear = if (b.if_clear == old_target) new_target else b.if_clear,
        } },
        .jump, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => unreachable, // only called for 2-way integer branch headers
    };
}

fn classifyJumpTableHeader(
    func: *const MachIR.Func,
    sched: *const Schedule.Layout,
    is_trap_target: []const bool,
    hbid: MachIR.BlockId,
) ?JtHeaderInfo {
    const hi = hbid.index();
    if (sched.loop_header[hi] != hbid or is_trap_target[hi]) return null;
    const hblk = &func.blocks.items[hi];
    if (hblk.is_cold) return null;

    // Shape 1: direct 1-block loop header ending in `.jump_table`.
    if (hblk.term == .jump_table) {
        const jt = hblk.term.jump_table;
        if (jt.targets_len < 4 or jt.targets_len > 32) return null;
        if (hblk.insts.items.len > 8) return null;
        for (hblk.insts.items) |inst| {
            if (!isClonableJtHeaderInst(inst, hbid, null, hbid)) return null;
        }
        return .{
            .hdr = hbid,
            .hot_blk = null,
            .cold_blk = null,
            .dispatch_blk = hbid,
        };
    }

    // Shape 2: guarded-fetch header `H -> (cold_blk | hot_blk [-> D])` ending in `.jump_table`.
    const is_two_way_int = switch (hblk.term) {
        .branch_nz, .branch_cmp, .branch_cmp_imm, .branch_bit => true,
        .jump, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
    };
    if (!is_two_way_int or hblk.insts.items.len > 4) return null;

    var succ_buf: [2]MachIR.BlockId = undefined;
    const succs = func.termSuccs(hblk.term, &succ_buf);
    if (succs.len != 2 or succs[0] == succs[1]) return null;
    const s0_side = func.blocks.items[succs[0].index()].is_cold or !sched.isInLoop(succs[0], hbid);
    const s1_side = func.blocks.items[succs[1].index()].is_cold or !sched.isInLoop(succs[1], hbid);
    if (s0_side == s1_side) return null;

    const cold_blk = if (s0_side) succs[0] else succs[1];
    const hot_blk = if (s0_side) succs[1] else succs[0];
    if (cold_blk == hbid or hot_blk == hbid) return null;
    if (is_trap_target[hot_blk.index()] or func.blocks.items[hot_blk.index()].is_cold or !sched.isInLoop(hot_blk, hbid)) return null;

    const hot_b = &func.blocks.items[hot_blk.index()];
    if (hot_b.term == .jump_table) {
        const jt = hot_b.term.jump_table;
        if (jt.targets_len < 4 or jt.targets_len > 32) return null;
        if (hot_b.insts.items.len > 8) return null;
        for (hblk.insts.items) |inst| {
            if (!isClonableJtHeaderInst(inst, hbid, hot_blk, hot_blk)) return null;
        }
        for (hot_b.insts.items) |inst| {
            if (!isClonableJtHeaderInst(inst, hbid, hot_blk, hot_blk)) return null;
        }
        return .{
            .hdr = hbid,
            .hot_blk = hot_blk,
            .cold_blk = cold_blk,
            .dispatch_blk = hot_blk,
        };
    }

    if (hot_b.term == .jump) {
        const dbid = hot_b.term.jump;
        if (dbid == hbid or dbid == hot_blk or dbid == cold_blk) return null;
        const dblk = &func.blocks.items[dbid.index()];
        if (dblk.is_cold or is_trap_target[dbid.index()] or !sched.isInLoop(dbid, hbid)) return null;
        if (dblk.term != .jump_table) return null;
        const jt = dblk.term.jump_table;
        if (jt.targets_len < 4 or jt.targets_len > 32) return null;
        if (hot_b.insts.items.len + dblk.insts.items.len > 8) return null;
        for (hblk.insts.items) |inst| {
            if (!isClonableJtHeaderInst(inst, hbid, hot_blk, dbid)) return null;
        }
        for (hot_b.insts.items) |inst| {
            if (!isClonableJtHeaderInst(inst, hbid, hot_blk, dbid)) return null;
        }
        for (dblk.insts.items) |inst| {
            if (!isClonableJtHeaderInst(inst, hbid, hot_blk, dbid)) return null;
        }
        return .{
            .hdr = hbid,
            .hot_blk = hot_blk,
            .cold_blk = cold_blk,
            .dispatch_blk = dbid,
        };
    }

    return null;
}

/// Tail-duplicate small `.jump_table` dispatch loop headers (and tiny unconditional
/// `.jump(hdr)` latches feeding them) into each hot in-loop `.jump` predecessor.
/// Converts centralized switch-dispatch loops (e.g. bytecode interpreters) into
/// threaded indirect-branch dispatch so each arm gets its own indirect branch site
/// for hardware BTB/ITTAGE prediction and eliminates two backedge branches per step.
fn tailDuplicateJumpTableHeaders(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    if (func.blocks.items.len < 3) return;
    var has_jt = false;
    for (func.blocks.items) |blk| {
        if (blk.term == .jump_table) {
            has_jt = true;
            break;
        }
    }
    if (!has_jt) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const b_count = func.blocks.items.len;
    const is_trap_target = try allocator.alloc(bool, b_count);
    defer allocator.free(is_trap_target);
    @memset(is_trap_target, false);
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (inst.trapBlocks(&tb_buf)) |tb| is_trap_target[tb.index()] = true;
        }
    }

    // Step 1: Fold tiny pure `.jump(H)` latches feeding a qualifying `.jump_table` header `H`
    // into every hot in-loop `.jump(L)` predecessor so each arm ends directly in `.jump(H)`.
    // Loop-carried join-param copies (`mov`/`fmov`/`const_i64`) coalesce away in RegAlloc, so
    // allow up to 16 total instructions when at most 3 are non-copy arithmetic ops.
    var latch_preds: std.ArrayList(MachIR.BlockId) = .empty;
    defer latch_preds.deinit(allocator);
    var folded_any = false;
    for (sched.block_order) |lbid| {
        const li = lbid.index();
        if (lbid == .entry or is_trap_target[li] or sched.loop_depth[li] == 0) continue;
        const lblk = &func.blocks.items[li];
        if (lblk.is_cold or lblk.insts.items.len > 16 or lblk.term != .jump) continue;
        const hbid = lblk.term.jump;
        if (hbid == lbid) continue;
        const info = classifyJumpTableHeader(func, &sched, is_trap_target, hbid) orelse continue;
        if (!sched.isInLoop(lbid, info.hdr)) continue;
        if (lbid == info.hdr or lbid == info.dispatch_blk) continue;
        if (info.hot_blk) |hb| {
            if (lbid == hb) continue;
        }
        if (info.cold_blk) |cb| {
            if (lbid == cb) continue;
        }

        var all_tiny = true;
        var arith_count: usize = 0;
        for (lblk.insts.items) |inst| {
            const is_copy = inst == .mov or inst == .fmov or inst == .const_i64;
            const is_arith = inst == .add_imm or inst == .sub_imm or
                inst == .add_wrap or inst == .sub_wrap;
            if (is_copy) continue;
            if (is_arith) {
                arith_count += 1;
                if (arith_count > 3) {
                    all_tiny = false;
                    break;
                }
                continue;
            }
            all_tiny = false;
            break;
        }
        if (!all_tiny) continue;

        latch_preds.clearRetainingCapacity();
        for (sched.block_order) |pbid| {
            if (pbid == lbid or pbid == info.hdr or pbid == info.dispatch_blk) continue;
            if (info.hot_blk) |hb| {
                if (pbid == hb) continue;
            }
            if (info.cold_blk) |cb| {
                if (pbid == cb) continue;
            }
            if (!sched.isInLoop(pbid, info.hdr)) continue;
            const pblk = &func.blocks.items[pbid.index()];
            if (pblk.is_cold or pblk.term != .jump or pblk.term.jump != lbid) continue;
            try latch_preds.append(allocator, pbid);
        }
        if (latch_preds.items.len == 0 or latch_preds.items.len > 32) continue;

        var latch_insts: [16]MachIR.Inst = undefined;
        const latch_len = lblk.insts.items.len;
        @memcpy(latch_insts[0..latch_len], lblk.insts.items);

        for (latch_preds.items) |pbid| {
            const pblk = &func.blocks.items[pbid.index()];
            try pblk.insts.appendSlice(func.allocator, latch_insts[0..latch_len]);
            pblk.term = .{ .jump = hbid };
            folded_any = true;
        }
    }

    // Recompute layout & trap targets if Step 1 rewired latches so dead latches drop out of `block_order`.
    if (folded_any) {
        sched.deinit(allocator);
        sched = try Schedule.orderBlocks(allocator, func);
        @memset(is_trap_target, false);
        for (sched.block_order) |bid| {
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                var tb_buf: [2]MachIR.BlockId = undefined;
                for (inst.trapBlocks(&tb_buf)) |tb| is_trap_target[tb.index()] = true;
            }
        }
    }

    // Step 2: Tail-duplicate each qualifying `.jump_table` header into every hot in-loop `.jump(H)` pred.
    const orig_b_count = func.blocks.items.len;
    const modified = try allocator.alloc(bool, orig_b_count);
    defer allocator.free(modified);
    @memset(modified, false);

    var hot_preds: std.ArrayList(MachIR.BlockId) = .empty;
    defer hot_preds.deinit(allocator);

    for (sched.block_order) |hbid| {
        if (hbid.index() >= orig_b_count or modified[hbid.index()]) continue;
        const info = classifyJumpTableHeader(func, &sched, is_trap_target, hbid) orelse continue;
        if (modified[info.hdr.index()] or modified[info.dispatch_blk.index()]) continue;
        if (info.hot_blk) |hb| {
            if (modified[hb.index()]) continue;
        }

        hot_preds.clearRetainingCapacity();
        for (sched.block_order) |pbid| {
            if (pbid.index() >= orig_b_count or modified[pbid.index()]) continue;
            if (pbid == info.hdr or pbid == info.dispatch_blk) continue;
            if (info.hot_blk) |hb| {
                if (pbid == hb) continue;
            }
            if (info.cold_blk) |cb| {
                if (pbid == cb) continue;
            }
            if (!sched.isInLoop(pbid, info.hdr)) continue;
            const pblk = &func.blocks.items[pbid.index()];
            if (pblk.is_cold or pblk.term != .jump or pblk.term.jump != info.hdr) continue;
            try hot_preds.append(allocator, pbid);
        }
        if (hot_preds.items.len < 2 or hot_preds.items.len > 32) continue;

        // Snapshot all header/dispatch instructions and jump-table targets before mutating `func`.
        var h_insts_buf: [8]MachIR.Inst = undefined;
        const h_insts_len = func.blocks.items[info.hdr.index()].insts.items.len;
        @memcpy(h_insts_buf[0..h_insts_len], func.blocks.items[info.hdr.index()].insts.items);
        const h_term = func.blocks.items[info.hdr.index()].term;

        var fetch_insts_buf: [8]MachIR.Inst = undefined;
        var fetch_insts_len: usize = 0;
        if (info.hot_blk) |hb| {
            const hb_items = func.blocks.items[hb.index()].insts.items;
            @memcpy(fetch_insts_buf[0..hb_items.len], hb_items);
            fetch_insts_len = hb_items.len;
            if (info.dispatch_blk != hb) {
                const db_items = func.blocks.items[info.dispatch_blk.index()].insts.items;
                @memcpy(fetch_insts_buf[fetch_insts_len .. fetch_insts_len + db_items.len], db_items);
                fetch_insts_len += db_items.len;
            }
        }

        const jt = func.blocks.items[info.dispatch_blk.index()].term.jump_table;
        var jt_targets_buf: [32]MachIR.BlockId = undefined;
        const jt_len: usize = jt.targets_len;
        @memcpy(jt_targets_buf[0..jt_len], func.jumpTableTargets(jt.targets_start, jt.targets_len));

        modified[info.hdr.index()] = true;
        modified[info.dispatch_blk.index()] = true;
        if (info.hot_blk) |hb| modified[hb.index()] = true;

        for (hot_preds.items) |pbid| {
            modified[pbid.index()] = true;
            const new_jt_start = try func.addJumpTable(jt_targets_buf[0..jt_len], jt.default_block);
            const new_jt_term: MachIR.Terminator = .{ .jump_table = .{
                .lhs = jt.lhs,
                .min_val = jt.min_val,
                .targets_start = new_jt_start,
                .targets_len = jt.targets_len,
                .default_block = jt.default_block,
            } };

            if (info.hot_blk) |hb| {
                const p_fetch = try func.newBlock(false);
                try func.blocks.items[p_fetch.index()].insts.appendSlice(func.allocator, fetch_insts_buf[0..fetch_insts_len]);
                func.blocks.items[p_fetch.index()].term = new_jt_term;

                try func.blocks.items[pbid.index()].insts.appendSlice(func.allocator, h_insts_buf[0..h_insts_len]);
                func.blocks.items[pbid.index()].term = replaceTwoWayBranchTarget(h_term, hb, p_fetch);
            } else {
                try func.blocks.items[pbid.index()].insts.appendSlice(func.allocator, h_insts_buf[0..h_insts_len]);
                func.blocks.items[pbid.index()].term = new_jt_term;
            }
        }
    }
}

/// Intra-block copy propagation for both single-def and multi-def sources (Z3 #283).
/// Z3 #304: Intra-block & single-predecessor cross-block copy propagation.
/// After `mov dst, src` (or `fmov dst, src`), every subsequent use of `dst` in the same
/// block, and across single-predecessor edges into successor blocks, before either `dst`
/// or `src` is redefined is replaced directly with `src`. Collapses round-trip self-copies
/// across `branch_cmp` traps (`sieve_2m`, `nbody_f64`) and aliased bounds checks (`dijkstra_512`).
fn propagateLocalCopies(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n_blocks = func.blocks.items.len;
    if (n_blocks == 0) return;

    const CopyPair = struct {
        dst: MachIR.VReg,
        src: MachIR.VReg,
    };

    const lookup = struct {
        fn find(pairs: []const CopyPair, vr: MachIR.VReg) MachIR.VReg {
            var cur = vr;
            var steps: u8 = 0;
            while (steps < 8) : (steps += 1) {
                var found = false;
                for (pairs) |p| {
                    if (p.dst == cur) {
                        cur = p.src;
                        found = true;
                        break;
                    }
                }
                if (!found) break;
            }
            return cur;
        }
    }.find;

    const pred_count = try allocator.alloc(u32, n_blocks);
    defer allocator.free(pred_count);
    const uniq_pred = try allocator.alloc(u32, n_blocks);
    defer allocator.free(uniq_pred);
    @memset(pred_count, 0);
    @memset(uniq_pred, 0);
    pred_count[0] = 2; // entry has external entry
    for (func.blocks.items, 0..) |b, pi| {
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(b.term, &sbuf)) |s| {
            if (s.index() < n_blocks) {
                pred_count[s.index()] +|= 1;
                uniq_pred[s.index()] = @intCast(pi);
            }
        }
        if (b.term == .jump_table) {
            const jt = b.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                if (tgt.index() < n_blocks) {
                    pred_count[tgt.index()] +|= 1;
                    uniq_pred[tgt.index()] = @intCast(pi);
                }
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (b.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                if (tb.index() < n_blocks) {
                    pred_count[tb.index()] +|= 1;
                    uniq_pred[tb.index()] = @intCast(pi);
                }
            }
        }
    }

    const ExitPairs = struct {
        pairs: [32]CopyPair = undefined,
        count: u8 = 0,
        computed: bool = false,
    };
    const exit_states = try allocator.alloc(ExitPairs, n_blocks);
    defer allocator.free(exit_states);
    @memset(exit_states, .{});

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    // Z3 #307: Single RPO pass propagates copies across arbitrarily long single-predecessor chains
    // (such as `nbody_f64` `j`-loop's 6 consecutive `branch_cmp` trap blocks!).
    var pairs = std.ArrayList(CopyPair).empty;
    defer pairs.deinit(allocator);
    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        pairs.clearRetainingCapacity();
        var local_consts: [32]MachIR.VReg = undefined;
        var local_const_count: usize = 0;
        if (pred_count[bi] == 1) {
            const pi = uniq_pred[bi];
            if (pi != bi and exit_states[pi].computed) {
                const ec: usize = exit_states[pi].count;
                if (ec > 0) {
                    try pairs.appendSlice(allocator, exit_states[pi].pairs[0..ec]);
                }
            }
        }

        for (blk.insts.items) |*inst| {
            if (pairs.items.len > 0) {
                rewriteInstUsesFn(inst, pairs.items, lookup);
            }
            const ops = inst.operands();
            if (ops.def_count > 0 and pairs.items.len > 0) {
                var wi: usize = 0;
                for (pairs.items) |p| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == p.dst or d == p.src) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        pairs.items[wi] = p;
                        wi += 1;
                    }
                }
                pairs.shrinkRetainingCapacity(wi);
            }
            if (inst.* == .const_i64 and local_const_count < local_consts.len) {
                local_consts[local_const_count] = inst.const_i64.dst;
                local_const_count += 1;
            } else if (inst.* == .mov) {
                const m = inst.mov;
                if (m.dst != m.src and func.vregClass(m.dst) == func.vregClass(m.src)) {
                    try pairs.append(allocator, .{ .dst = m.dst, .src = m.src });
                }
            } else if (inst.* == .fmov) {
                const m = inst.fmov;
                if (m.dst != m.src and func.vregClass(m.dst) == func.vregClass(m.src)) {
                    try pairs.append(allocator, .{ .dst = m.dst, .src = m.src });
                }
            } else if (inst.* == .vmov) {
                const m = inst.vmov;
                if (m.dst != m.src and func.vregClass(m.dst) == func.vregClass(m.src)) {
                    try pairs.append(allocator, .{ .dst = m.dst, .src = m.src });
                }
            }
        }
        if (pairs.items.len > 0) {
            rewriteTermUsesFn(&blk.term, pairs.items, lookup);
        }
        // Don't export copies whose `src` is a local `const_i64` across block edges (avoids
        // extending a constant's live range across loop preheaders on tight-register ISAs).
        var save_cnt: usize = 0;
        for (pairs.items) |p| {
            if (save_cnt >= exit_states[bi].pairs.len) break;
            var is_lc = false;
            for (local_consts[0..local_const_count]) |lc| {
                if (lc == p.src) {
                    is_lc = true;
                    break;
                }
            }
            if (!is_lc) {
                exit_states[bi].pairs[save_cnt] = p;
                save_cnt += 1;
            }
        }
        exit_states[bi].count = @intCast(save_cnt);
        exit_states[bi].computed = true;
    }
}

fn rewriteInstUsesFn(
    inst: *MachIR.Inst,
    ctx: anytype,
    comptime mapFn: fn (@TypeOf(ctx), MachIR.VReg) MachIR.VReg,
) void {
    switch (inst.*) {
        inline .mov, .fmov, .vmov, .neg_wrap, .bit_not, .clz, .ctz, .fneg, .fabs, .fsqrt, .float_to_bits, .bits_to_float => |*i| {
            i.src = mapFn(ctx, i.src);
        },
        inline .zext, .sext => |*i| i.src = mapFn(ctx, i.src),
        inline .sneg_trap, .sabs_trap => |*i| i.src = mapFn(ctx, i.src),
        .check_narrow => |*i| i.src = mapFn(ctx, i.src),
        .int_to_float => |*i| i.src = mapFn(ctx, i.src),
        .float_to_float => |*i| i.src = mapFn(ctx, i.src),
        inline .small_str_is_inline, .small_str_len => |*i| i.word2 = mapFn(ctx, i.word2),
        inline .add_wrap, .add_wrap32, .sub_wrap, .mul_wrap, .umulh, .smulh, .udiv_unchecked, .urem_unchecked, .bit_and, .bit_bic, .bit_or, .bit_xor, .shl, .lsr, .asr, .ror => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        inline .add_imm, .sub_imm => |*i| i.lhs = mapFn(ctx, i.lhs),
        inline .add_shl_imm, .sub_shl_imm => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        .cmp_trap => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        inline .bit_and_imm, .bit_or_imm, .bit_xor_imm => |*i| i.lhs = mapFn(ctx, i.lhs),
        inline .shl_imm, .lsr_imm, .asr_imm => |*i| i.lhs = mapFn(ctx, i.lhs),
        .ror_imm => |*i| i.src = mapFn(ctx, i.src),
        .madd => |*i| {
            i.mul_a = mapFn(ctx, i.mul_a);
            i.mul_b = mapFn(ctx, i.mul_b);
            i.addend = mapFn(ctx, i.addend);
        },
        .msub => |*i| {
            i.mul_a = mapFn(ctx, i.mul_a);
            i.mul_b = mapFn(ctx, i.mul_b);
            i.minuend = mapFn(ctx, i.minuend);
        },
        inline .sadd_trap, .uadd_trap, .ssub_trap, .usub_trap, .umul_trap, .smul_trap, .udiv_trap, .urem_trap, .sdiv_trap, .srem_trap => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        inline .sadd_trap_imm, .uadd_trap_imm, .ssub_trap_imm, .usub_trap_imm => |*i| i.lhs = mapFn(ctx, i.lhs),
        inline .add_wrap128, .sub_wrap128 => |*i| {
            i.a_lo = mapFn(ctx, i.a_lo);
            i.a_hi = mapFn(ctx, i.a_hi);
            i.b_lo = mapFn(ctx, i.b_lo);
            i.b_hi = mapFn(ctx, i.b_hi);
        },
        inline .sadd_trap128, .uadd_trap128, .ssub_trap128, .usub_trap128 => |*i| {
            i.a_lo = mapFn(ctx, i.a_lo);
            i.a_hi = mapFn(ctx, i.a_hi);
            i.b_lo = mapFn(ctx, i.b_lo);
            i.b_hi = mapFn(ctx, i.b_hi);
        },
        .cmp128 => |*i| {
            i.a_lo = mapFn(ctx, i.a_lo);
            i.a_hi = mapFn(ctx, i.a_hi);
            i.b_lo = mapFn(ctx, i.b_lo);
            i.b_hi = mapFn(ctx, i.b_hi);
        },
        inline .fadd, .fsub, .fmul, .fdiv => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        .fcmp => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        .cmp => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        .cmp_imm => |*i| i.lhs = mapFn(ctx, i.lhs),
        .select => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
            i.true_val = mapFn(ctx, i.true_val);
            i.false_val = mapFn(ctx, i.false_val);
        },
        .select_imm => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.true_val = mapFn(ctx, i.true_val);
            i.false_val = mapFn(ctx, i.false_val);
        },
        .select_bit => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.on_set = mapFn(ctx, i.on_set);
            i.on_clear = mapFn(ctx, i.on_clear);
        },
        .load_mem => |*i| i.base = mapFn(ctx, i.base),
        .store_mem => |*i| {
            i.base = mapFn(ctx, i.base);
            i.value = mapFn(ctx, i.value);
        },
        .load_mem_idx => |*i| {
            i.base = mapFn(ctx, i.base);
            i.index = mapFn(ctx, i.index);
        },
        .store_mem_idx => |*i| {
            i.base = mapFn(ctx, i.base);
            i.index = mapFn(ctx, i.index);
            i.value = mapFn(ctx, i.value);
        },
        .store_stack => |*i| i.value = mapFn(ctx, i.value),
        .load64 => |*i| i.base = mapFn(ctx, i.base),
        .store64 => |*i| {
            i.base = mapFn(ctx, i.base);
            i.value = mapFn(ctx, i.value);
        },
        .call_direct => |*i| {
            for (0..i.arg_count) |k| i.args[k] = mapFn(ctx, i.args[k]);
        },
        .call_rc_helper => |*i| i.value_ptr = mapFn(ctx, i.value_ptr),
        .call_builtin => |*i| {
            for (0..i.arg_count) |k| i.args[k] = mapFn(ctx, i.args[k]);
        },
        .call_runtime_symbol => |*i| {
            for (0..i.arg_count) |k| i.args[k] = mapFn(ctx, i.args[k]);
        },
        .call_indirect => |*i| {
            i.callee = mapFn(ctx, i.callee);
            for (0..i.arg_count) |k| i.args[k] = mapFn(ctx, i.args[k]);
        },
        .vload128 => |*i| i.base = mapFn(ctx, i.base),
        .vstore128 => |*i| {
            i.base = mapFn(ctx, i.base);
            i.value = mapFn(ctx, i.value);
        },
        .mem_copy => |*i| {
            i.dst = mapFn(ctx, i.dst);
            i.src = mapFn(ctx, i.src);
        },
        .vsplat => |*i| i.src = mapFn(ctx, i.src),
        .vpack_f64x2 => |*i| {
            i.lo = mapFn(ctx, i.lo);
            i.hi = mapFn(ctx, i.hi);
        },
        .vfrom_u128 => |*i| {
            i.lo = mapFn(ctx, i.lo);
            i.hi = mapFn(ctx, i.hi);
        },
        inline .vto_u128, .vextract_lane, .vbitmask, .vsum_lanes, .vunop => |*i| i.src = mapFn(ctx, i.src),
        .vbinop => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        .vbit_select => |*i| {
            i.mask = mapFn(ctx, i.mask);
            i.on_true = mapFn(ctx, i.on_true);
            i.on_false = mapFn(ctx, i.on_false);
        },
        .vext_imm => |*i| {
            i.lhs = mapFn(ctx, i.lhs);
            i.rhs = mapFn(ctx, i.rhs);
        },
        .vshift => |*i| {
            i.vec = mapFn(ctx, i.vec);
            i.count = mapFn(ctx, i.count);
        },
        .const_i64, .const_f64, .const_f32, .stack_addr, .load_caller_arg, .caller_arg_addr, .load_addr, .load_stack, .vconst => {},
    }
}

fn rewriteTermUsesFn(
    term: *MachIR.Terminator,
    ctx: anytype,
    comptime mapFn: fn (@TypeOf(ctx), MachIR.VReg) MachIR.VReg,
) void {
    switch (term.*) {
        .branch_nz => |*b| b.cond = mapFn(ctx, b.cond),
        .branch_cmp => |*b| {
            b.lhs = mapFn(ctx, b.lhs);
            b.rhs = mapFn(ctx, b.rhs);
        },
        .branch_cmp_imm => |*b| b.lhs = mapFn(ctx, b.lhs),
        .branch_bit => |*b| b.lhs = mapFn(ctx, b.lhs),
        .jump_table => |*jt| jt.lhs = mapFn(ctx, jt.lhs),
        .branch_fcmp => |*b| {
            b.lhs = mapFn(ctx, b.lhs);
            b.rhs = mapFn(ctx, b.rhs);
        },
        .ret => |*r| {
            for (0..r.count) |k| r.values[k] = mapFn(ctx, r.values[k]);
        },
        .tail_call => |*tc| {
            for (0..tc.arg_count) |k| tc.args[k] = mapFn(ctx, tc.args[k]);
        },
        .jump, .trap => {},
    }
}

fn redirectEdge(func: *MachIR.Func, pred: MachIR.BlockId, old_tgt: MachIR.BlockId, new_tgt: MachIR.BlockId) void {
    const blk = &func.blocks.items[pred.index()];
    switch (blk.term) {
        .jump => |*t| if (t.* == old_tgt) {
            t.* = new_tgt;
        },
        .branch_nz => |*b| {
            if (b.if_nonzero == old_tgt) b.if_nonzero = new_tgt;
            if (b.if_zero == old_tgt) b.if_zero = new_tgt;
        },
        .branch_cmp => |*b| {
            if (b.if_true == old_tgt) b.if_true = new_tgt;
            if (b.if_false == old_tgt) b.if_false = new_tgt;
        },
        .branch_cmp_imm => |*b| {
            if (b.if_true == old_tgt) b.if_true = new_tgt;
            if (b.if_false == old_tgt) b.if_false = new_tgt;
        },
        .branch_bit => |*b| {
            if (b.if_set == old_tgt) b.if_set = new_tgt;
            if (b.if_clear == old_tgt) b.if_clear = new_tgt;
        },
        .branch_fcmp => |*b| {
            if (b.if_true == old_tgt) b.if_true = new_tgt;
            if (b.if_false == old_tgt) b.if_false = new_tgt;
        },
        .jump_table => |*jt| {
            if (jt.default_block == old_tgt) jt.default_block = new_tgt;
            const slice = func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1];
            for (slice) |*t| if (t.* == old_tgt) {
                t.* = new_tgt;
            };
        },
        .ret, .tail_call, .trap => {},
    }
}

/// Multi-block & single-block loop-guard bounds-check hoisting (Z3 #285 + #292):
/// For any natural loop `L` with unique back-edge `latch -> hdr` (including single-block
/// self-loops `hdr == latch`) guarded on entry and back-edge by `iv <u lim` or `iv <=u lim`,
/// hoist every loop-invariant `cmp_trap(.ge_u, iv, len)` AND non-trap
/// `branch_cmp(.ge_u/.lt_u, iv, len, oob, ok)` encountered before `iv` is modified,
/// cloning an unchecked fast loop `L_fast` guarded in the preheader by `lim <=u len`
/// (for `<u`) or `lim <u len` (for `<=u`), falling back to original `L` if any guard fails!
fn hoistLoopBoundsChecks(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    if (orig_n < 2) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const in_loop = try allocator.alloc(bool, orig_n);
    defer allocator.free(in_loop);
    const iv_clean = try allocator.alloc(bool, orig_n);
    defer allocator.free(iv_clean);
    const fast_map = try allocator.alloc(MachIR.BlockId, orig_n);
    defer allocator.free(fast_map);

    const LoopGuard = struct {
        iv: MachIR.VReg,
        lim_vr: ?MachIR.VReg,
        lim_imm: ?i64,
        is_le: bool,
        exit_blk: MachIR.BlockId,
    };
    const extractGuard = struct {
        fn get(term: MachIR.Terminator, target: MachIR.BlockId) ?LoopGuard {
            return switch (term) {
                .branch_cmp => |b| if (b.if_true == target and (b.cond == .lt_u or b.cond == .le_u))
                    .{ .iv = b.lhs, .lim_vr = b.rhs, .lim_imm = null, .is_le = b.cond == .le_u, .exit_blk = b.if_false }
                else if (b.if_false == target and (b.cond == .ge_u or b.cond == .gt_u))
                    .{ .iv = b.lhs, .lim_vr = b.rhs, .lim_imm = null, .is_le = b.cond == .gt_u, .exit_blk = b.if_true }
                else
                    null,
                .branch_cmp_imm => |b| if (b.if_true == target and (b.cond == .lt_u or b.cond == .le_u))
                    .{ .iv = b.lhs, .lim_vr = null, .lim_imm = b.imm, .is_le = b.cond == .le_u, .exit_blk = b.if_false }
                else if (b.if_false == target and (b.cond == .ge_u or b.cond == .gt_u))
                    .{ .iv = b.lhs, .lim_vr = null, .lim_imm = b.imm, .is_le = b.cond == .gt_u, .exit_blk = b.if_true }
                else
                    null,
                .jump, .branch_nz, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => null,
            };
        }
    }.get;

    // Build single-def constant table over reachable blocks so hoisted constants (`mov lg.iv, zero_vr`)
    // in preheaders also satisfy constant loop-entry guards (`nbody_f64` `i = 0; i < 5`!).
    const vc: usize = func.vreg_count;
    const def_cnt = try allocator.alloc(u32, vc);
    defer allocator.free(def_cnt);
    const const_val = try allocator.alloc(?i64, vc);
    defer allocator.free(const_val);
    @memset(def_cnt, 0);
    @memset(const_val, null);
    for (func.params.items) |p| {
        if (p.index() < vc) def_cnt[p.index()] +|= 1;
    }
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                if (d.index() < vc) def_cnt[d.index()] +|= 1;
            }
        }
    }
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            if (inst == .const_i64 and inst.const_i64.dst.index() < vc and def_cnt[inst.const_i64.dst.index()] == 1) {
                const_val[inst.const_i64.dst.index()] = inst.const_i64.value;
            }
        }
    }

    // Build reverse-edge list (predecessors within original CFG) for natural loop discovery.
    const pred_counts = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        if (pi >= orig_n) continue;
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
            if (s.index() < orig_n) pred_counts[s.index()] += 1;
        }
    }

    var hdr_i: usize = 1;
    while (hdr_i < orig_n) : (hdr_i += 1) {
        const hdr_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(hdr_i)));
        if (func.blocks.items[hdr_i].is_cold) continue;

        // Find all back-edges `latch -> hdr` (in-loop preds) and unique external entry `pre -> hdr`.
        var back_latches: [4]MachIR.BlockId = undefined;
        var back_count: usize = 0;
        var back_overflow = false;
        var ext_pred: ?MachIR.BlockId = null;
        var ext_count: u32 = 0;
        for (sched.block_order) |pbid| {
            const pi = pbid.index();
            if (pi >= orig_n) continue;
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (sched.isInLoop(pbid, hdr_bid)) {
                        if (back_count < back_latches.len) {
                            back_latches[back_count] = pbid;
                            back_count += 1;
                        } else back_overflow = true;
                    } else {
                        ext_count += 1;
                        ext_pred = pbid;
                    }
                }
            }
        }
        if (back_count == 0 or back_overflow or ext_count != 1) continue;
        const pre = ext_pred orelse continue;

        const lg = extractGuard(func.blocks.items[back_latches[0].index()].term, hdr_bid) orelse continue;
        // Z3 #297: All back-edges into `hdr_bid` must enforce the exact same `(iv, lim, is_le)` guard.
        var all_back_match = true;
        for (back_latches[1..back_count]) |bl| {
            const bg = extractGuard(func.blocks.items[bl.index()].term, hdr_bid) orelse {
                all_back_match = false;
                break;
            };
            if (bg.iv != lg.iv or bg.is_le != lg.is_le or bg.lim_vr != lg.lim_vr or bg.lim_imm != lg.lim_imm) {
                all_back_match = false;
                break;
            }
        }
        if (!all_back_match) continue;

        // Verify `pre` (or `pre`'s unique unconditional-jump predecessor, e.g. from `promoteLoopLocalStackSlots`)
        // enforces the exact same `iv <u lim` / `iv <=u lim` guard on entry, also accepting copy-aliased
        // `mov iv, init; cmp init, lim` (Z3 #297, e.g. `sieve_2m` marking & counting loops!).
        var guard_pre = pre;
        var guard_tgt = hdr_bid;
        var pre_ok = false;
        for (0..2) |_| {
            if (extractGuard(func.blocks.items[guard_pre.index()].term, guard_tgt)) |pg| {
                if (pg.is_le == lg.is_le and pg.lim_vr == lg.lim_vr and pg.lim_imm == lg.lim_imm) {
                    if (pg.iv == lg.iv) {
                        pre_ok = true;
                        break;
                    }
                    // Check if `guard_pre` copies `pg.iv` into `lg.iv` (`mov lg.iv, pg.iv`) without
                    // redefining either `lg.iv` or `pg.iv` before `guard_pre.term`.
                    const pinsts = func.blocks.items[guard_pre.index()].insts.items;
                    var pk: usize = pinsts.len;
                    while (pk > 0) {
                        pk -= 1;
                        const pi_inst = pinsts[pk];
                        if (pi_inst == .mov and pi_inst.mov.dst == lg.iv and pi_inst.mov.src == pg.iv) {
                            pre_ok = true;
                            break;
                        }
                        var clob = false;
                        for (pi_inst.operands().defSlice()) |d| {
                            if (d == lg.iv or d == pg.iv) {
                                clob = true;
                                break;
                            }
                        }
                        if (clob) break;
                    }
                    if (pre_ok) break;
                }
            }
            // Z3 #330: If `lg.lim_imm` is a constant `K` and `guard_pre` initializes `lg.iv` to a
            // non-negative constant `c` satisfying `c < K` (or `c <= K`) with no later redef in
            // `guard_pre`, entry is guaranteed to satisfy the loop guard without an explicit branch
            // (e.g. `nbody_f64` `i = 0; i < 5` after `rotateLoops` + constant-branch folding!).
            if (!pre_ok and lg.lim_imm != null and lg.lim_imm.? >= 0) {
                const k_lim = lg.lim_imm.?;
                const pinsts = func.blocks.items[guard_pre.index()].insts.items;
                var pk: usize = pinsts.len;
                while (pk > 0) {
                    pk -= 1;
                    const pi_inst = pinsts[pk];
                    if (pi_inst == .const_i64 and pi_inst.const_i64.dst == lg.iv) {
                        const c = pi_inst.const_i64.value;
                        if (c >= 0 and (if (lg.is_le) c <= k_lim else c < k_lim)) {
                            pre_ok = true;
                        }
                        break;
                    }
                    if (pi_inst == .mov and pi_inst.mov.dst == lg.iv) {
                        if (constOf(const_val, pi_inst.mov.src)) |c| {
                            if (c >= 0 and (if (lg.is_le) c <= k_lim else c < k_lim)) {
                                pre_ok = true;
                            }
                        }
                        break;
                    }
                    var clob = false;
                    for (pi_inst.operands().defSlice()) |d| {
                        if (d == lg.iv) {
                            clob = true;
                            break;
                        }
                    }
                    if (clob) break;
                }
                if (pre_ok) break;
            }
            // Allow 1 unconditional `.jump` preheader hop if `guard_pre` does not modify `iv` or `lim`.
            if (func.blocks.items[guard_pre.index()].term == .jump and
                func.blocks.items[guard_pre.index()].term.jump == guard_tgt and
                pred_counts[guard_pre.index()] == 1)
            {
                var pre_mod = false;
                for (func.blocks.items[guard_pre.index()].insts.items) |inst| {
                    for (inst.operands().defSlice()) |d| {
                        if (d == lg.iv or (lg.lim_vr != null and d == lg.lim_vr.?)) {
                            pre_mod = true;
                            break;
                        }
                    }
                    if (pre_mod) break;
                }
                if (pre_mod) break;
                var pp_found: ?MachIR.BlockId = null;
                for (sched.block_order) |pp| {
                    const ppi = pp.index();
                    if (ppi >= orig_n) continue;
                    var sbuf: [2]MachIR.BlockId = undefined;
                    for (func.termSuccs(func.blocks.items[ppi].term, &sbuf)) |s| {
                        if (s == guard_pre) pp_found = pp;
                    }
                }
                if (pp_found) |pp| {
                    guard_tgt = guard_pre;
                    guard_pre = pp;
                    continue;
                }
            }
            break;
        }
        if (!pre_ok) continue;

        // Collect all blocks in the natural loop `L` via `sched.isInLoop`.
        @memset(in_loop, false);
        var loop_blocks: [128]u32 = undefined;
        var loop_count: usize = 0;
        var too_big = false;
        var has_inner_loop = false;
        const hdr_depth = sched.loop_depth[hdr_i];
        var max_rel_depth: u32 = 0;
        for (sched.block_order) |bid| {
            const bi = bid.index();
            if (bi < orig_n and sched.isInLoop(bid, hdr_bid)) {
                if (loop_count >= loop_blocks.len) {
                    too_big = true;
                    break;
                }
                if (sched.loop_header[bi] != hdr_bid) has_inner_loop = true;
                if (sched.loop_depth[bi] > hdr_depth) {
                    const rel = sched.loop_depth[bi] - hdr_depth;
                    if (rel > max_rel_depth) max_rel_depth = rel;
                }
                in_loop[bi] = true;
                loop_blocks[loop_count] = @intCast(bi);
                loop_count += 1;
            }
        }
        if (too_big or loop_count == 0 or !in_loop[hdr_i] or max_rel_depth > 1) continue;

        // Verify `L` has no non-cold calls, no `jump_table`, no `tail_call`, reasonable hot instruction count,
        // and does not modify `lim_vr`. Allow 1 level of inner loop (`max_rel_depth <= 1`, e.g.
        // `nbody_f64` `i`-loop containing `j`-loop) while ignoring cold fallback blocks in `total_insts`.
        var bad_loop = false;
        var total_insts: usize = 0;
        const inst_cap: usize = if (has_inner_loop) 360 else 160;
        for (loop_blocks[0..loop_count]) |lbi| {
            const b = &func.blocks.items[lbi];
            if (!b.is_cold) total_insts += b.insts.items.len;
            if (total_insts > inst_cap or b.term == .jump_table or b.term == .tail_call) {
                bad_loop = true;
                break;
            }
            for (b.insts.items) |inst| {
                const ops = inst.operands();
                if (ops.is_call and lbi == hdr_i) {
                    bad_loop = true;
                    break;
                }
                if (lg.lim_vr) |lvr| {
                    for (ops.defSlice()) |d| {
                        if (d == lvr) {
                            bad_loop = true;
                            break;
                        }
                    }
                }
                if (bad_loop) break;
            }
            if (bad_loop) break;
        }
        if (bad_loop) continue;

        // Forward reachability from `hdr` within `L` tracking blocks entered with unmodified `iv`.
        // `iv_clean[b]` is true iff EVERY path inside `L` from `hdr` to entry of `b` leaves `iv` unmodified.
        // Conservatively: mark `iv_dirty` if a block defines `iv`, and propagate dirtiness forward inside `L`.
        @memset(iv_clean, false);
        for (loop_blocks[0..loop_count]) |lbi| iv_clean[lbi] = true;
        var dirty_changed = true;
        while (dirty_changed) {
            dirty_changed = false;
            for (loop_blocks[0..loop_count]) |lbi| {
                const b = &func.blocks.items[lbi];
                var defs_iv = !iv_clean[lbi];
                if (!defs_iv) {
                    for (b.insts.items) |inst| {
                        for (inst.operands().defSlice()) |d| {
                            if (d == lg.iv) {
                                defs_iv = true;
                                break;
                            }
                        }
                        if (defs_iv) break;
                    }
                }
                if (defs_iv) {
                    var sbuf: [2]MachIR.BlockId = undefined;
                    for (func.termSuccs(b.term, &sbuf)) |s| {
                        const si = s.index();
                        if (si < orig_n and in_loop[si] and si != hdr_i and iv_clean[si]) {
                            iv_clean[si] = false;
                            dirty_changed = true;
                        }
                    }
                }
            }
        }

        // Collect all loop-invariant `len` VRegs checked via `cmp_trap(.ge_u, iv, len)` or
        // `branch_cmp(.ge_u/.lt_u, iv, len)` while `iv` is unmodified.
        var lens: [12]MachIR.VReg = undefined;
        var len_count: usize = 0;
        const addLen = struct {
            fn push(arr: *[12]MachIR.VReg, cnt: *usize, lv: MachIR.VReg, iv: MachIR.VReg) void {
                if (lv == iv or lv == .none) return;
                for (arr[0..cnt.*]) |prev| {
                    if (prev == lv) return;
                }
                if (cnt.* < arr.len) {
                    arr[cnt.*] = lv;
                    cnt.* += 1;
                }
            }
        }.push;

        for (loop_blocks[0..loop_count]) |lbi| {
            if (!iv_clean[lbi]) continue;
            const b = &func.blocks.items[lbi];
            var iv_mod_here = false;
            for (b.insts.items) |inst| {
                if (!iv_mod_here and inst == .cmp_trap) {
                    const ct = inst.cmp_trap;
                    if (ct.cond == .ge_u and ct.lhs == lg.iv) {
                        addLen(&lens, &len_count, ct.rhs, lg.iv);
                    }
                }
                for (inst.operands().defSlice()) |d| {
                    if (d == lg.iv) iv_mod_here = true;
                }
            }
            if (!iv_mod_here and b.term == .branch_cmp) {
                const bc = b.term.branch_cmp;
                if (bc.lhs == lg.iv and bc.if_true != bc.if_false) {
                    if (bc.cond == .ge_u and bc.if_false.index() < orig_n and in_loop[bc.if_false.index()]) {
                        addLen(&lens, &len_count, bc.rhs, lg.iv);
                    } else if (bc.cond == .lt_u and bc.if_true.index() < orig_n and in_loop[bc.if_true.index()]) {
                        addLen(&lens, &len_count, bc.rhs, lg.iv);
                    }
                }
            }
        }
        // Filter out any `len` VReg modified anywhere inside `L` (ignoring trivial self-moves and
        // definitions inside dead single-predecessor OOB blocks reached ONLY when `iv >= lv`, e.g. `nbody_f64`!).
        // Outer loops with 1 inner loop (`max_rel_depth <= 1`, guarded by `inst_cap <= 140`) are also
        // eligible so `nbody_f64`'s `i`-loop hoists its 7 direct `len` checks!
        var valid_len_count: usize = 0;
        {
            for (lens[0..len_count]) |lv| {
                var lv_mod = false;
                for (loop_blocks[0..loop_count]) |lbi| {
                    const is_oob_for_lv = pred_counts[lbi] == 1 and blk_oob: {
                        for (loop_blocks[0..loop_count]) |pbi| {
                            if (!iv_clean[pbi]) continue;
                            const pt = func.blocks.items[pbi].term;
                            if (pt == .branch_cmp and pt.branch_cmp.lhs == lg.iv and pt.branch_cmp.rhs == lv) {
                                const oob_tgt = if (pt.branch_cmp.cond == .ge_u)
                                    pt.branch_cmp.if_true
                                else if (pt.branch_cmp.cond == .lt_u)
                                    pt.branch_cmp.if_false
                                else
                                    continue;
                                if (oob_tgt.index() == lbi) break :blk_oob true;
                            }
                        }
                        break :blk_oob false;
                    };
                    if (is_oob_for_lv) continue;
                    for (func.blocks.items[lbi].insts.items) |inst| {
                        if (inst == .mov and inst.mov.dst == inst.mov.src) continue;
                        for (inst.operands().defSlice()) |d| {
                            if (d == lv) {
                                lv_mod = true;
                                break;
                            }
                        }
                        if (lv_mod) break;
                    }
                    if (lv_mod) break;
                }
                if (!lv_mod) {
                    lens[valid_len_count] = lv;
                    valid_len_count += 1;
                }
            }
        }

        // Z3 #312: Also detect all affine `idx = uadd_trap(base, iv)` (or `add_wrap(base, iv)`) where
        // `base` is loop-invariant and `idx` is bounds-checked against loop-invariant `len`s
        // (e.g. `matmul_f64` `row_a + k < len(a)` AND `row_b + k < len(bt)`, `dijkstra_512` `u*8 + e`).
        const AffineSpec = struct {
            base: MachIR.VReg,
            idx: MachIR.VReg,
            def_bi: usize,
            def_ii: usize,
            lens: [4]MachIR.VReg = undefined,
            len_count: usize = 0,

            fn dominatesInst(self: @This(), loop_hdr: usize, use_bi: usize, use_ii: usize) bool {
                return (use_bi == self.def_bi and use_ii > self.def_ii) or
                    (self.def_bi == loop_hdr and use_bi != loop_hdr);
            }

            fn dominatesTerm(self: @This(), loop_hdr: usize, use_bi: usize) bool {
                return use_bi == self.def_bi or (self.def_bi == loop_hdr and use_bi != loop_hdr);
            }
        };
        const max_affine_specs = 8;
        var affine_specs: [max_affine_specs]AffineSpec = undefined;
        var affine_spec_count: usize = 0;
        if (!lg.is_le) {
            for (loop_blocks[0..loop_count]) |lbi| {
                if (!iv_clean[lbi]) continue;
                const b = &func.blocks.items[lbi];
                var iv_mod_here = false;
                for (b.insts.items, 0..) |inst, def_ii| {
                    if (!iv_mod_here and affine_spec_count < max_affine_specs and (inst == .uadd_trap or inst == .add_wrap)) {
                        const dst = if (inst == .uadd_trap) inst.uadd_trap.dst else inst.add_wrap.dst;
                        const lhs = if (inst == .uadd_trap) inst.uadd_trap.lhs else inst.add_wrap.lhs;
                        const rhs = if (inst == .uadd_trap) inst.uadd_trap.rhs else inst.add_wrap.rhs;
                        const base_opt: ?MachIR.VReg = if (lhs == lg.iv and rhs != lg.iv)
                            rhs
                        else if (rhs == lg.iv and lhs != lg.iv)
                            lhs
                        else
                            null;
                        if (base_opt) |base_vr| {
                            var already_seen = false;
                            for (affine_specs[0..affine_spec_count]) |prev| {
                                if (prev.idx == dst) {
                                    already_seen = true;
                                    break;
                                }
                            }
                            if (!already_seen and dst != lg.iv and dst != base_vr) {
                                // Check `base_vr` is loop-invariant and `dst` is defined only once inside `L`.
                                var base_mod = false;
                                var dst_defs: u32 = 0;
                                for (loop_blocks[0..loop_count]) |cb| {
                                    for (func.blocks.items[cb].insts.items) |ci| {
                                        for (ci.operands().defSlice()) |d| {
                                            if (d == base_vr) base_mod = true;
                                            if (d == dst) dst_defs += 1;
                                        }
                                    }
                                }
                                if (!base_mod and dst_defs == 1) {
                                    var spec = AffineSpec{
                                        .base = base_vr,
                                        .idx = dst,
                                        .def_bi = lbi,
                                        .def_ii = def_ii,
                                    };
                                    // Collect loop-invariant `len`s checked against `dst` in `L` strictly
                                    // after `dst` is defined in the same iteration.
                                    for (loop_blocks[0..loop_count]) |cb| {
                                        const cblk = &func.blocks.items[cb];
                                        for (cblk.insts.items, 0..) |ci, ci_idx| {
                                            if (!spec.dominatesInst(hdr_i, cb, ci_idx)) continue;
                                            if (ci == .cmp_trap and ci.cmp_trap.cond == .ge_u and ci.cmp_trap.lhs == dst) {
                                                const lv = ci.cmp_trap.rhs;
                                                var lv_m = false;
                                                for (loop_blocks[0..loop_count]) |mb| {
                                                    for (func.blocks.items[mb].insts.items) |mi| {
                                                        for (mi.operands().defSlice()) |d| {
                                                            if (d == lv) lv_m = true;
                                                        }
                                                    }
                                                }
                                                if (!lv_m) {
                                                    var dup = false;
                                                    for (spec.lens[0..spec.len_count]) |prev| {
                                                        if (prev == lv) dup = true;
                                                    }
                                                    if (!dup and spec.len_count < spec.lens.len) {
                                                        spec.lens[spec.len_count] = lv;
                                                        spec.len_count += 1;
                                                    }
                                                }
                                            }
                                        }
                                        if (spec.dominatesTerm(hdr_i, cb) and
                                            cblk.term == .branch_cmp and cblk.term.branch_cmp.lhs == dst and
                                            cblk.term.branch_cmp.if_true != cblk.term.branch_cmp.if_false)
                                        {
                                            const bc = cblk.term.branch_cmp;
                                            const is_oob_chk = (bc.cond == .ge_u and bc.if_false.index() < orig_n and in_loop[bc.if_false.index()]) or
                                                (bc.cond == .lt_u and bc.if_true.index() < orig_n and in_loop[bc.if_true.index()]);
                                            if (is_oob_chk) {
                                                const lv = bc.rhs;
                                                var lv_m = false;
                                                for (loop_blocks[0..loop_count]) |mb| {
                                                    for (func.blocks.items[mb].insts.items) |mi| {
                                                        for (mi.operands().defSlice()) |d| {
                                                            if (d == lv) lv_m = true;
                                                        }
                                                    }
                                                }
                                                if (!lv_m) {
                                                    var dup = false;
                                                    for (spec.lens[0..spec.len_count]) |prev| {
                                                        if (prev == lv) dup = true;
                                                    }
                                                    if (!dup and spec.len_count < spec.lens.len) {
                                                        spec.lens[spec.len_count] = lv;
                                                        spec.len_count += 1;
                                                    }
                                                }
                                            }
                                        }
                                    }
                                    if (spec.len_count > 0) {
                                        affine_specs[affine_spec_count] = spec;
                                        affine_spec_count += 1;
                                    }
                                }
                            }
                        }
                    }
                    for (inst.operands().defSlice()) |d| {
                        if (d == lg.iv) iv_mod_here = true;
                    }
                }
                if (affine_spec_count >= max_affine_specs) break;
            }
        }
        if (valid_len_count == 0 and affine_spec_count == 0) continue;

        const isValidLen = struct {
            fn check(valid: []const MachIR.VReg, v: MachIR.VReg) bool {
                for (valid) |lv| {
                    if (lv == v) return true;
                }
                return false;
            }
        }.check;

        // Allocate fast clones for every block in `L`.
        for (loop_blocks[0..loop_count]) |lbi| {
            fast_map[lbi] = try func.newBlock(func.blocks.items[lbi].is_cold);
        }

        // Populate each cloned block, removing proven-safe bounds checks and remapping internal edges.
        for (loop_blocks[0..loop_count]) |lbi| {
            const dst_bid = fast_map[lbi];
            const orig_len = func.blocks.items[lbi].insts.items.len;
            var iv_seen_def = !iv_clean[lbi];
            for (0..orig_len) |ii| {
                var inst = func.blocks.items[lbi].insts.items[ii];
                var skip = false;
                if (!iv_seen_def and inst == .cmp_trap) {
                    const ct = inst.cmp_trap;
                    if (ct.cond == .ge_u and ct.lhs == lg.iv and isValidLen(lens[0..valid_len_count], ct.rhs)) {
                        skip = true;
                    }
                }
                for (affine_specs[0..affine_spec_count]) |aff| {
                    if (!iv_seen_def and lbi == aff.def_bi and ii == aff.def_ii and
                        inst == .uadd_trap and inst.uadd_trap.dst == aff.idx and
                        ((inst.uadd_trap.lhs == aff.base and inst.uadd_trap.rhs == lg.iv) or
                            (inst.uadd_trap.rhs == aff.base and inst.uadd_trap.lhs == lg.iv)))
                    {
                        inst = .{ .add_wrap = .{ .dst = aff.idx, .lhs = aff.base, .rhs = lg.iv } };
                        break;
                    } else if (aff.dominatesInst(hdr_i, lbi, ii) and
                        inst == .cmp_trap and inst.cmp_trap.cond == .ge_u and inst.cmp_trap.lhs == aff.idx and
                        isValidLen(aff.lens[0..aff.len_count], inst.cmp_trap.rhs))
                    {
                        skip = true;
                        break;
                    }
                }
                if (!skip) try func.appendInst(dst_bid, inst);
                for (inst.operands().defSlice()) |d| {
                    if (d == lg.iv) iv_seen_def = true;
                }
            }

            var new_term = func.blocks.items[lbi].term;
            if (!iv_seen_def and new_term == .branch_cmp) {
                const bc = new_term.branch_cmp;
                if (bc.lhs == lg.iv and bc.if_true != bc.if_false and isValidLen(lens[0..valid_len_count], bc.rhs)) {
                    if (bc.cond == .ge_u and bc.if_false.index() < orig_n and in_loop[bc.if_false.index()]) {
                        new_term = .{ .jump = bc.if_false };
                    } else if (bc.cond == .lt_u and bc.if_true.index() < orig_n and in_loop[bc.if_true.index()]) {
                        new_term = .{ .jump = bc.if_true };
                    }
                }
            }
            for (affine_specs[0..affine_spec_count]) |aff| {
                if (aff.dominatesTerm(hdr_i, lbi) and new_term == .branch_cmp) {
                    const bc = new_term.branch_cmp;
                    if (bc.lhs == aff.idx and bc.if_true != bc.if_false and isValidLen(aff.lens[0..aff.len_count], bc.rhs)) {
                        if (bc.cond == .ge_u and bc.if_false.index() < orig_n and in_loop[bc.if_false.index()]) {
                            new_term = .{ .jump = bc.if_false };
                            break;
                        } else if (bc.cond == .lt_u and bc.if_true.index() < orig_n and in_loop[bc.if_true.index()]) {
                            new_term = .{ .jump = bc.if_true };
                            break;
                        }
                    }
                }
            }
            // Remap any successor inside `L` to its fast clone!
            switch (new_term) {
                .jump => |*t| if (t.index() < orig_n and in_loop[t.index()]) {
                    t.* = fast_map[t.index()];
                },
                .branch_nz => |*b| {
                    if (b.if_nonzero.index() < orig_n and in_loop[b.if_nonzero.index()]) b.if_nonzero = fast_map[b.if_nonzero.index()];
                    if (b.if_zero.index() < orig_n and in_loop[b.if_zero.index()]) b.if_zero = fast_map[b.if_zero.index()];
                },
                .branch_cmp => |*b| {
                    if (b.if_true.index() < orig_n and in_loop[b.if_true.index()]) b.if_true = fast_map[b.if_true.index()];
                    if (b.if_false.index() < orig_n and in_loop[b.if_false.index()]) b.if_false = fast_map[b.if_false.index()];
                },
                .branch_cmp_imm => |*b| {
                    if (b.if_true.index() < orig_n and in_loop[b.if_true.index()]) b.if_true = fast_map[b.if_true.index()];
                    if (b.if_false.index() < orig_n and in_loop[b.if_false.index()]) b.if_false = fast_map[b.if_false.index()];
                },
                .branch_bit => |*b| {
                    if (b.if_set.index() < orig_n and in_loop[b.if_set.index()]) b.if_set = fast_map[b.if_set.index()];
                    if (b.if_clear.index() < orig_n and in_loop[b.if_clear.index()]) b.if_clear = fast_map[b.if_clear.index()];
                },
                .branch_fcmp => |*b| {
                    if (b.if_true.index() < orig_n and in_loop[b.if_true.index()]) b.if_true = fast_map[b.if_true.index()];
                    if (b.if_false.index() < orig_n and in_loop[b.if_false.index()]) b.if_false = fast_map[b.if_false.index()];
                },
                .jump_table, .ret, .tail_call, .trap => {},
            }
            func.blocks.items[dst_bid.index()].term = new_term;
        }

        // Build preheader guard chain: if ALL `lim <u len` (for <=) or `lim <=u len` (for <) pass,
        // and (if affine) `lim <=u U64_MAX - base` and `base + lim <=u aff_len`, enter `fast_map[hdr_i]`,
        // otherwise enter original checked `hdr_bid`.
        var next_ok = fast_map[hdr_i];
        var aff_i: usize = affine_spec_count;
        while (aff_i > 0) {
            aff_i -= 1;
            const aff = affine_specs[aff_i];
            // Compute `end_vr = base + lim` and check `end_vr <=u aff_len` for each `aff_len`,
            // preceded by overflow check `base <=u U64_MAX - lim` (Z3 #312).
            const end_vr = func.newVReg();
            var ai: usize = aff.len_count;
            while (ai > 0) {
                ai -= 1;
                const gblk = try func.newBlock(false);
                func.blocks.items[gblk.index()].term = .{ .branch_cmp = .{
                    .cond = .le_u,
                    .lhs = end_vr,
                    .rhs = aff.lens[ai],
                    .if_true = next_ok,
                    .if_false = hdr_bid,
                } };
                next_ok = gblk;
            }
            const ovf_blk = try func.newBlock(false);
            if (lg.lim_vr) |lvr| {
                const max_vr = func.newVReg();
                const slack_vr = func.newVReg();
                try func.appendInst(ovf_blk, .{ .const_i64 = .{ .dst = max_vr, .value = -1 } });
                try func.appendInst(ovf_blk, .{ .sub_wrap = .{ .dst = slack_vr, .lhs = max_vr, .rhs = aff.base } });
                try func.appendInst(ovf_blk, .{ .add_wrap = .{ .dst = end_vr, .lhs = aff.base, .rhs = lvr } });
                func.blocks.items[ovf_blk.index()].term = .{ .branch_cmp = .{
                    .cond = .le_u,
                    .lhs = lvr,
                    .rhs = slack_vr,
                    .if_true = next_ok,
                    .if_false = hdr_bid,
                } };
            } else {
                const k_imm = lg.lim_imm.?;
                const k_u: u64 = @bitCast(k_imm);
                const max_base: u64 = std.math.maxInt(u64) -% k_u;
                const max_base_vr = func.newVReg();
                try func.appendInst(ovf_blk, .{ .const_i64 = .{ .dst = max_base_vr, .value = @bitCast(max_base) } });
                if (fitsU12(k_imm)) |imm12| {
                    try func.appendInst(ovf_blk, .{ .add_imm = .{ .dst = end_vr, .lhs = aff.base, .imm = imm12 } });
                } else {
                    const k_vr = func.newVReg();
                    try func.appendInst(ovf_blk, .{ .const_i64 = .{ .dst = k_vr, .value = k_imm } });
                    try func.appendInst(ovf_blk, .{ .add_wrap = .{ .dst = end_vr, .lhs = aff.base, .rhs = k_vr } });
                }
                func.blocks.items[ovf_blk.index()].term = .{ .branch_cmp = .{
                    .cond = .le_u,
                    .lhs = aff.base,
                    .rhs = max_base_vr,
                    .if_true = next_ok,
                    .if_false = hdr_bid,
                } };
            }
            next_ok = ovf_blk;
        }
        var gi: usize = valid_len_count;
        while (gi > 0) {
            gi -= 1;
            const lv = lens[gi];
            const gblk = try func.newBlock(false);
            if (lg.lim_vr) |lvr| {
                func.blocks.items[gblk.index()].term = .{ .branch_cmp = .{
                    .cond = if (lg.is_le) .lt_u else .le_u,
                    .lhs = lvr,
                    .rhs = lv,
                    .if_true = next_ok,
                    .if_false = hdr_bid,
                } };
            } else {
                const k_imm = lg.lim_imm.?;
                if (fitsU12(k_imm) != null) {
                    func.blocks.items[gblk.index()].term = .{ .branch_cmp_imm = .{
                        .cond = if (lg.is_le) .gt_u else .ge_u,
                        .lhs = lv,
                        .imm = k_imm,
                        .if_true = next_ok,
                        .if_false = hdr_bid,
                    } };
                } else {
                    const kvr = func.newVReg();
                    try func.appendInst(gblk, .{ .const_i64 = .{ .dst = kvr, .value = k_imm } });
                    func.blocks.items[gblk.index()].term = .{ .branch_cmp = .{
                        .cond = if (lg.is_le) .lt_u else .le_u,
                        .lhs = kvr,
                        .rhs = lv,
                        .if_true = next_ok,
                        .if_false = hdr_bid,
                    } };
                }
            }
            next_ok = gblk;
        }
        redirectEdge(func, pre, hdr_bid, next_ok);
        // The original unhoisted loop is now strictly an OOB-fallback path; mark every block in it
        // cold so `RegAlloc` does not prioritize dead fallback `len` VRegs over hot loop registers
        // and `Schedule` lays it out after the hot path (`nbody_f64` hot-loop spill elimination!).
        for (loop_blocks[0..loop_count]) |lbi| {
            func.blocks.items[lbi].is_cold = true;
        }
    }
}

/// 2x unrolling of simple rotated single-block counted loops (Z3 #284):
/// Matches `body -> body` guarded by `iv <u lim` (with `pre` enforcing `iv <u lim` on entry),
/// `2 <= insts <= 8`, zero calls, zero `stack_addr`, single `+1` step at end of `body`,
/// and clones a 2x unrolled loop (`iv <u lim - 1`) falling through to the 1-elem cleanup loop!
fn unrollSimpleCountedLoops(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    if (orig_n < 2 or func.vreg_count == 0) return;

    const dc = try allocator.alloc(u32, func.vreg_count);
    defer allocator.free(dc);
    const cv = try allocator.alloc(?i64, func.vreg_count);
    defer allocator.free(cv);
    const cs = try allocator.alloc(?MachIR.VReg, func.vreg_count);
    defer allocator.free(cs);
    try analyzeSingleDefs(allocator, func, dc, cv, cs);

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    var bi: usize = 1;
    while (bi < orig_n) : (bi += 1) {
        const bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(bi)));
        const blk = &func.blocks.items[bi];
        const max_unroll_insts: usize = if (blk.term == .branch_cmp_imm and blk.term.branch_cmp_imm.imm >= 16)
            44
        else if (blk.term == .branch_cmp_imm and blk.term.branch_cmp_imm.imm >= 2 and blk.term.branch_cmp_imm.imm <= 6)
            32
        else if (blk.term == .branch_cmp and blk.term.branch_cmp.rhs.index() < cv.len and
            constOf(cv, blk.term.branch_cmp.rhs) != null and
            constOf(cv, blk.term.branch_cmp.rhs).? >= 2 and constOf(cv, blk.term.branch_cmp.rhs).? <= 6)
            32
        else
            12;
        if (blk.is_cold or blk.insts.items.len < 2 or blk.insts.items.len > max_unroll_insts) continue;

        const UnrollInfo = struct {
            iv: MachIR.VReg,
            lim_vr: ?MachIR.VReg,
            lim_imm: ?i64,
            is_le: bool,
            exit_blk: MachIR.BlockId,
        };
        const ui: UnrollInfo = switch (blk.term) {
            .branch_cmp => |b| if (b.if_true == bid and (b.cond == .lt_u or b.cond == .le_u))
                .{ .iv = b.lhs, .lim_vr = b.rhs, .lim_imm = null, .is_le = b.cond == .le_u, .exit_blk = b.if_false }
            else if (b.if_false == bid and (b.cond == .ge_u or b.cond == .gt_u))
                .{ .iv = b.lhs, .lim_vr = b.rhs, .lim_imm = null, .is_le = b.cond == .gt_u, .exit_blk = b.if_true }
            else
                continue,
            .branch_cmp_imm => |b| if (b.if_true == bid and (b.cond == .lt_u or b.cond == .le_u) and b.imm >= 2)
                .{ .iv = b.lhs, .lim_vr = null, .lim_imm = b.imm, .is_le = b.cond == .le_u, .exit_blk = b.if_false }
            else if (b.if_false == bid and (b.cond == .ge_u or b.cond == .gt_u) and b.imm >= 2)
                .{ .iv = b.lhs, .lim_vr = null, .lim_imm = b.imm, .is_le = b.cond == .gt_u, .exit_blk = b.if_true }
            else
                continue,
            .jump, .branch_nz, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => continue,
        };

        // Find unique external predecessor `pre` that already guards `iv <u lim` / `iv <=u lim`
        // (walking up to 4 hops through single-pred bounds-check preheaders inserted by `hoistLoopBoundsChecks`).
        var ext_pred: ?MachIR.BlockId = null;
        var ext_count: u32 = 0;
        for (sched.block_order) |pbid| {
            if (pbid == bid) continue;
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pbid.index()].term, &sbuf)) |s| {
                if (s == bid) {
                    ext_count += 1;
                    ext_pred = pbid;
                }
            }
        }
        if (ext_count != 1) continue;
        const pre = ext_pred orelse continue;
        var pre_guards_entry = false;
        var iv_init_zero = false;
        var cur_chk = pre;
        var cur_tgt = bid;
        const vregEqInBlock = struct {
            fn check(insts: []const MachIR.Inst, a: MachIR.VReg, b: MachIR.VReg) bool {
                if (a == b) return true;
                // Check copy alias (`mov a, b` or `mov b, a`) or identical `const_i64` in `insts` before term.
                var a_val: ?i64 = null;
                var b_val: ?i64 = null;
                var a_alias: MachIR.VReg = a;
                var b_alias: MachIR.VReg = b;
                var pk: usize = insts.len;
                var a_done = false;
                var b_done = false;
                while (pk > 0 and (!a_done or !b_done)) {
                    pk -= 1;
                    const pi = insts[pk];
                    if (!a_done) {
                        if (pi == .mov and pi.mov.dst == a_alias) {
                            a_alias = pi.mov.src;
                            if (a_alias == b_alias) return true;
                        } else if (pi == .const_i64 and pi.const_i64.dst == a_alias) {
                            a_val = pi.const_i64.value;
                            a_done = true;
                        } else {
                            for (pi.operands().defSlice()) |d| {
                                if (d == a_alias) a_done = true;
                            }
                        }
                    }
                    if (!b_done) {
                        if (pi == .mov and pi.mov.dst == b_alias) {
                            b_alias = pi.mov.src;
                            if (a_alias == b_alias) return true;
                        } else if (pi == .const_i64 and pi.const_i64.dst == b_alias) {
                            b_val = pi.const_i64.value;
                            b_done = true;
                        } else {
                            for (pi.operands().defSlice()) |d| {
                                if (d == b_alias) b_done = true;
                            }
                        }
                    }
                }
                if (a_alias == b_alias) return true;
                return a_val != null and b_val != null and a_val.? == b_val.?;
            }
        }.check;
        for (0..6) |_| {
            const ct = func.blocks.items[cur_chk.index()].term;
            const c_insts = func.blocks.items[cur_chk.index()].insts.items;
            const iv_is_zero_in_chk = blk_z: {
                var alias = ui.iv;
                var pk: usize = c_insts.len;
                while (pk > 0) {
                    pk -= 1;
                    const pi = c_insts[pk];
                    if (pi == .const_i64 and pi.const_i64.dst == alias) {
                        break :blk_z (pi.const_i64.value == 0);
                    }
                    if (pi == .mov and pi.mov.dst == alias) {
                        alias = pi.mov.src;
                        continue;
                    }
                    for (pi.operands().defSlice()) |d| {
                        if (d == alias) break :blk_z false;
                    }
                }
                break :blk_z (constOf(cv, alias) orelse 1) == 0;
            };
            if (iv_is_zero_in_chk) iv_init_zero = true;
            const matched = switch (ct) {
                .branch_cmp => |pb| ui.lim_vr != null and vregEqInBlock(c_insts, pb.rhs, ui.lim_vr.?) and
                    ((!ui.is_le and ((pb.if_true == cur_tgt and pb.cond == .lt_u) or (pb.if_false == cur_tgt and pb.cond == .ge_u))) or
                        (ui.is_le and ((pb.if_true == cur_tgt and pb.cond == .le_u) or (pb.if_false == cur_tgt and pb.cond == .gt_u)))) and
                    vregEqInBlock(c_insts, pb.lhs, ui.iv),
                .branch_cmp_imm => |pb| (ui.lim_imm != null and vregEqInBlock(c_insts, pb.lhs, ui.iv) and pb.imm == ui.lim_imm.? and
                    ((!ui.is_le and ((pb.if_true == cur_tgt and pb.cond == .lt_u) or (pb.if_false == cur_tgt and pb.cond == .ge_u))) or
                        (ui.is_le and ((pb.if_true == cur_tgt and pb.cond == .le_u) or (pb.if_false == cur_tgt and pb.cond == .gt_u))))) or
                    (ui.lim_vr != null and !ui.is_le and iv_is_zero_in_chk and pb.imm == 0 and vregEqInBlock(c_insts, pb.lhs, ui.lim_vr.?) and
                        ((pb.if_true == cur_tgt and (pb.cond == .gt_u or pb.cond == .ne)) or
                            (pb.if_false == cur_tgt and (pb.cond == .le_u or pb.cond == .eq)))),
                .branch_nz => |pb| ui.lim_vr != null and !ui.is_le and iv_is_zero_in_chk and
                    pb.if_nonzero == cur_tgt and vregEqInBlock(c_insts, pb.cond, ui.lim_vr.?),
                .jump, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
            };
            if (matched) {
                pre_guards_entry = true;
                // Keep walking up if `iv_init_zero` not yet proven (e.g. `pos`-loop where `mov u, 0`
                // sits 1 block above the loop entry guard `cmp u, 5; b.hs`).
                if (iv_init_zero or ui.lim_imm == null or ui.lim_imm.? > 8) break;
            }
            // Walk up 1 hop if `cur_chk` does not modify `iv`/`lim_vr` and has a unique predecessor.
            var mod_iv = false;
            for (func.blocks.items[cur_chk.index()].insts.items) |inst| {
                for (inst.operands().defSlice()) |d| {
                    if (d == ui.iv or (ui.lim_vr != null and d == ui.lim_vr.?)) {
                        mod_iv = true;
                        break;
                    }
                }
                if (mod_iv) break;
            }
            if (mod_iv) break;
            var p_cnt: u32 = 0;
            var p_only: ?MachIR.BlockId = null;
            for (sched.block_order) |pp| {
                var sbuf: [2]MachIR.BlockId = undefined;
                for (func.termSuccs(func.blocks.items[pp.index()].term, &sbuf)) |s| {
                    if (s == cur_chk) {
                        p_cnt += 1;
                        p_only = pp;
                    }
                }
            }
            if (p_cnt != 1 or p_only == null or p_only.? == cur_chk) break;
            cur_tgt = cur_chk;
            cur_chk = p_only.?;
        }
        const lim_const_opt: ?i64 = ui.lim_imm orelse (if (ui.lim_vr) |lv| constOf(cv, lv) else null);
        if (!pre_guards_entry and lim_const_opt == null) continue;

        // Verify `body` has no calls/stack_addr/cmp_trap, does not modify `lim_vr`, and has exactly one
        // `+1` step on `iv` (`add_imm` or `uadd_trap_imm`), with no other writes to `iv`!
        var iv_step_count: u32 = 0;
        var bad = false;
        var has_any_trap = false;
        var ssa_ok = true;
        for (blk.insts.items) |inst| {
            const ops = inst.operands();
            var tb_buf: [2]MachIR.BlockId = undefined;
            if (inst.trapBlocks(&tb_buf).len > 0) has_any_trap = true;
            if (ops.is_call or inst == .stack_addr) {
                bad = true;
                break;
            }
            if (ops.def_count > 1) ssa_ok = false;
            if (ops.def_count == 1) {
                const d0 = ops.defs[0];
                if (func.vregClass(d0) == .vec128) ssa_ok = false;
                if (inst != .mov and inst != .fmov and inst != .const_i64 and inst != .const_f64 and inst != .const_f32) {
                    var probe = inst;
                    if (!setInstSingleDst(&probe, d0)) ssa_ok = false;
                }
            }
            for (ops.defSlice()) |d| {
                if (ui.lim_vr != null and d == ui.lim_vr.?) {
                    bad = true;
                    break;
                }
                if (d == ui.iv) {
                    const is_step1 = (inst == .add_imm and inst.add_imm.lhs == ui.iv and inst.add_imm.imm == 1) or
                        (inst == .uadd_trap_imm and inst.uadd_trap_imm.lhs == ui.iv and inst.uadd_trap_imm.imm == 1);
                    if (!is_step1) {
                        bad = true;
                        break;
                    }
                    iv_step_count += 1;
                }
            }
            if (bad) break;
        }
        const inst_len = func.blocks.items[bi].insts.items.len;
        // Z3 #343, #348(b), #349: Full constant-trip unrolling for small pure single-block counted loops
        // (`while iv < K`, zero calls/traps, `+1` step after last `iv` use):
        //   - `2 <= K <= 6` (`<= 32` insts): direct replacement when `iv_init_zero`, or 1-inst
        //     `iv == 0` fast-path guard falling back to `bid` when `pre_guards_entry` (Z3 #348(b), `nbody_f64` `pos`-loop!).
        //   - `7 <= K <= 8` (`<= 12` insts, `iv_init_zero`): direct replacement + optional secondary `+1` IV
        //     pointer strength reduction (`p = base + (sec_iv << scale)`, Z3 #349, `sort_100k` `flux_partition`!).
        const full_unroll_k_ok = lim_const_opt != null and
            ((lim_const_opt.? >= 2 and lim_const_opt.? <= 6 and (iv_init_zero or pre_guards_entry)) or
                (lim_const_opt.? >= 7 and lim_const_opt.? <= 8 and inst_len <= 12 and iv_init_zero));
        if (!bad and !has_any_trap and iv_step_count == 1 and !ui.is_le and full_unroll_k_ok) {
            const b_insts = func.blocks.items[bi].insts.items;
            var step_idx_opt: ?usize = null;
            for (b_insts, 0..) |binst, ii| {
                if (binst == .add_imm and binst.add_imm.dst == ui.iv and binst.add_imm.lhs == ui.iv and binst.add_imm.imm == 1) {
                    step_idx_opt = ii;
                    break;
                }
            }
            if (step_idx_opt) |step_idx| {
                var iv_used_after_step = false;
                for (b_insts[step_idx + 1 ..]) |after_inst| {
                    for (after_inst.operands().useSlice()) |u| {
                        if (u == ui.iv) {
                            iv_used_after_step = true;
                            break;
                        }
                    }
                    if (iv_used_after_step) break;
                }
                if (!iv_used_after_step) {
                    const trip_k: usize = @intCast(lim_const_opt.?);
                    var needs_iv_const = false;
                    for (b_insts, 0..) |binst, ii| {
                        if (ii == step_idx) continue;
                        if (binst == .load_mem_idx and binst.load_mem_idx.index == ui.iv and binst.load_mem_idx.base != ui.iv) continue;
                        if (binst == .store_mem_idx and binst.store_mem_idx.index == ui.iv and binst.store_mem_idx.base != ui.iv and binst.store_mem_idx.value != ui.iv) continue;
                        for (binst.operands().useSlice()) |u| {
                            if (u == ui.iv) {
                                needs_iv_const = true;
                                break;
                            }
                        }
                        if (needs_iv_const) break;
                    }
                    // Z3 #349(b): Optional secondary `+1` index IV (`sec_iv != ui.iv`) used solely as
                    // `.index` of `load_mem_idx`/`store_mem_idx` with a single loop-invariant `base` and `scale`.
                    const SecIv = struct {
                        iv: MachIR.VReg,
                        step_idx: usize,
                        base: MachIR.VReg,
                        scale: u2,
                        ptr_vr: MachIR.VReg,
                    };
                    var sec_iv_opt: ?SecIv = null;
                    for (b_insts, 0..) |cand, c_idx| {
                        if (c_idx == step_idx) continue;
                        if (cand != .add_imm or cand.add_imm.dst != cand.add_imm.lhs or cand.add_imm.imm != 1) continue;
                        const siv = cand.add_imm.dst;
                        if (siv == ui.iv) continue;
                        var siv_defs: u32 = 0;
                        var siv_ok = true;
                        var common_base: ?MachIR.VReg = null;
                        var common_scale: u2 = 0;
                        var siv_mem_uses: u32 = 0;
                        for (b_insts, 0..) |bi_inst, j_idx| {
                            for (bi_inst.operands().defSlice()) |d| {
                                if (d == siv) siv_defs += 1;
                            }
                            if (j_idx == c_idx) continue;
                            var uses_siv = false;
                            for (bi_inst.operands().useSlice()) |u| {
                                if (u == siv) {
                                    uses_siv = true;
                                    break;
                                }
                            }
                            if (!uses_siv) continue;
                            if (j_idx > c_idx) {
                                siv_ok = false;
                                break;
                            }
                            if (bi_inst == .load_mem_idx and bi_inst.load_mem_idx.index == siv and bi_inst.load_mem_idx.base != siv) {
                                const l = bi_inst.load_mem_idx;
                                if (common_base) |cb| {
                                    if (cb != l.base or common_scale != l.scale) {
                                        siv_ok = false;
                                        break;
                                    }
                                } else {
                                    common_base = l.base;
                                    common_scale = l.scale;
                                }
                                siv_mem_uses += 1;
                            } else if (bi_inst == .store_mem_idx and bi_inst.store_mem_idx.index == siv and bi_inst.store_mem_idx.base != siv and bi_inst.store_mem_idx.value != siv) {
                                const s = bi_inst.store_mem_idx;
                                if (common_base) |cb| {
                                    if (cb != s.base or common_scale != s.scale) {
                                        siv_ok = false;
                                        break;
                                    }
                                } else {
                                    common_base = s.base;
                                    common_scale = s.scale;
                                }
                                siv_mem_uses += 1;
                            } else {
                                siv_ok = false;
                                break;
                            }
                        }
                        if (!siv_ok or siv_defs != 1 or siv_mem_uses == 0 or common_base == null) continue;
                        const cb = common_base.?;
                        if (cb == ui.iv or cb == siv) continue;
                        var cb_def = false;
                        for (b_insts) |bi_inst| {
                            for (bi_inst.operands().defSlice()) |d| {
                                if (d == cb) cb_def = true;
                            }
                        }
                        if (cb_def) continue;
                        const ptr_vr = func.newVReg();
                        sec_iv_opt = .{
                            .iv = siv,
                            .step_idx = c_idx,
                            .base = cb,
                            .scale = common_scale,
                            .ptr_vr = ptr_vr,
                        };
                        break;
                    }
                    var unrolled = std.ArrayList(MachIR.Inst).empty;
                    errdefer unrolled.deinit(func.allocator);
                    if (sec_iv_opt) |siv| {
                        if (siv.scale == 0) {
                            try unrolled.append(func.allocator, .{ .add_wrap = .{ .dst = siv.ptr_vr, .lhs = siv.base, .rhs = siv.iv } });
                        } else {
                            try unrolled.append(func.allocator, .{ .add_shl_imm = .{ .dst = siv.ptr_vr, .lhs = siv.base, .rhs = siv.iv, .shift = siv.scale } });
                        }
                    }
                    for (0..trip_k) |k| {
                        if (needs_iv_const) {
                            try unrolled.append(func.allocator, .{ .const_i64 = .{ .dst = ui.iv, .value = @intCast(k) } });
                        }
                        for (b_insts, 0..) |binst, ii| {
                            if (ii == step_idx) continue;
                            if (sec_iv_opt != null and ii == sec_iv_opt.?.step_idx) continue;
                            if (binst == .load_mem_idx and binst.load_mem_idx.index == ui.iv and binst.load_mem_idx.base != ui.iv) {
                                const l = binst.load_mem_idx;
                                const byte_off: i32 = @intCast(k << l.scale);
                                try unrolled.append(func.allocator, .{ .load_mem = .{
                                    .dst = l.dst,
                                    .base = l.base,
                                    .offset_bytes = byte_off,
                                    .kind = l.kind,
                                } });
                            } else if (binst == .store_mem_idx and binst.store_mem_idx.index == ui.iv and binst.store_mem_idx.base != ui.iv and binst.store_mem_idx.value != ui.iv) {
                                const s = binst.store_mem_idx;
                                const byte_off: i32 = @intCast(k << s.scale);
                                try unrolled.append(func.allocator, .{ .store_mem = .{
                                    .base = s.base,
                                    .offset_bytes = byte_off,
                                    .value = s.value,
                                    .kind = s.kind,
                                } });
                            } else if (sec_iv_opt != null and binst == .load_mem_idx and binst.load_mem_idx.index == sec_iv_opt.?.iv) {
                                const l = binst.load_mem_idx;
                                const byte_off: i32 = @intCast(k << l.scale);
                                try unrolled.append(func.allocator, .{ .load_mem = .{
                                    .dst = l.dst,
                                    .base = sec_iv_opt.?.ptr_vr,
                                    .offset_bytes = byte_off,
                                    .kind = l.kind,
                                } });
                            } else if (sec_iv_opt != null and binst == .store_mem_idx and binst.store_mem_idx.index == sec_iv_opt.?.iv) {
                                const s = binst.store_mem_idx;
                                const byte_off: i32 = @intCast(k << s.scale);
                                try unrolled.append(func.allocator, .{ .store_mem = .{
                                    .base = sec_iv_opt.?.ptr_vr,
                                    .offset_bytes = byte_off,
                                    .value = s.value,
                                    .kind = s.kind,
                                } });
                            } else {
                                try unrolled.append(func.allocator, binst);
                            }
                        }
                    }
                    if (sec_iv_opt) |siv| {
                        try unrolled.append(func.allocator, .{ .add_imm = .{ .dst = siv.iv, .lhs = siv.iv, .imm = @intCast(trip_k) } });
                    }
                    try unrolled.append(func.allocator, .{ .const_i64 = .{ .dst = ui.iv, .value = lim_const_opt.? } });
                    if (iv_init_zero) {
                        func.blocks.items[bi].insts.deinit(func.allocator);
                        func.blocks.items[bi].insts = unrolled;
                        func.blocks.items[bi].term = .{ .jump = ui.exit_blk };
                    } else {
                        // Z3 #348(b): Guarded full-unroll fast path (`iv == 0 -> unrolled` fallthrough,
                        // `iv != 0 -> cold scalar loop` out-of-line so `iv` does not steal callee-saved
                        // registers from outer loop counters like `nbody_f64` `step`!).
                        const guard_blk = try func.newBlock(false);
                        const unr_blk = try func.newBlock(false);
                        func.blocks.items[bi].is_cold = true;
                        func.blocks.items[unr_blk.index()].insts = unrolled;
                        func.blocks.items[unr_blk.index()].term = .{ .jump = ui.exit_blk };
                        func.blocks.items[guard_blk.index()].term = .{ .branch_cmp_imm = .{
                            .cond = .ne,
                            .lhs = ui.iv,
                            .imm = 0,
                            .if_true = bid,
                            .if_false = unr_blk,
                        } };
                        redirectEdge(func, pre, bid, guard_blk);
                    }
                    continue;
                }
            }
        }
        if (ui.lim_imm != null and ui.lim_imm.? < 8) continue;
        if (inst_len > 12 and (has_any_trap or !ssa_ok or ui.lim_imm == null)) continue;
        if (bad or iv_step_count != 1) continue;

        // Emit 8x unroll for large constant-count stride-16 bulk fills (`lim_const >= 64`; Z3 #347(c)),
        // 4x unroll for tiny loops (`2 <= insts <= 4`; Z3 #287), pure trap-free constant-count
        // loops (`insts <= 10`, `lim_const >= 8`), or pure trap-free constant-count rotation
        // loops (`13 <= insts <= 44`, `lim_imm >= 32`; Z3 #331), or 2x unroll.
        var factor: usize = if (inst_len <= 4)
            4
        else if (!has_any_trap and inst_len <= 10 and lim_const_opt != null and lim_const_opt.? >= 8)
            4
        else if (inst_len > 12 and ui.lim_imm != null and ui.lim_imm.? >= 32)
            4
        else
            2;
        var step_m1: u12 = @intCast(factor - 1);

        const unroll_guard = try func.newBlock(false);
        const body_unr = try func.newBlock(false);
        const epilogue_chk = try func.newBlock(false);

        // Z3 #302 & #313: Specialized 4x pointer-strided reduction for checked `u64` (`uadd_trap`,
        // dual-accumulator) and `i64` (`sadd_trap`, sequential overflow-exact) list sums:
        // pairs loads into `LDP`s and cuts loop overhead 4x (`list_sum_6m`, `closure_pipe` `fold`)!
        const dual_sum_match: ?struct {
            base: MachIR.VReg,
            acc: MachIR.VReg,
            is_signed: bool,
            trap_block: MachIR.BlockId,
            iv_is_trap: bool,
            iv_trap_block: MachIR.BlockId,
        } = blk_ds: {
            if (factor != 4 or inst_len != 3) break :blk_ds null;
            const inst0 = func.blocks.items[bi].insts.items[0];
            const inst1 = func.blocks.items[bi].insts.items[1];
            const inst2 = func.blocks.items[bi].insts.items[2];
            if (inst0 != .load_mem_idx or (inst1 != .uadd_trap and inst1 != .sadd_trap)) break :blk_ds null;
            const ld = inst0.load_mem_idx;
            const is_signed = (inst1 == .sadd_trap);
            const ua_dst = if (is_signed) inst1.sadd_trap.dst else inst1.uadd_trap.dst;
            const ua_lhs = if (is_signed) inst1.sadd_trap.lhs else inst1.uadd_trap.lhs;
            const ua_rhs = if (is_signed) inst1.sadd_trap.rhs else inst1.uadd_trap.rhs;
            const ua_tb = if (is_signed) inst1.sadd_trap.trap_block else inst1.uadd_trap.trap_block;
            if (ld.kind != .u64 or ld.scale != 3 or ld.index != ui.iv) break :blk_ds null;
            if (ld.base == ui.iv or ld.base == ld.dst) break :blk_ds null;
            const acc_vr: MachIR.VReg = if (ua_dst == ua_lhs and ua_rhs == ld.dst)
                ua_dst
            else if (ua_dst == ua_rhs and ua_lhs == ld.dst)
                ua_dst
            else
                break :blk_ds null;
            if (acc_vr == ld.base or acc_vr == ui.iv or acc_vr == ld.dst) break :blk_ds null;
            if (inst2 == .add_imm and inst2.add_imm.dst == ui.iv and inst2.add_imm.lhs == ui.iv and inst2.add_imm.imm == 1) {
                break :blk_ds .{
                    .base = ld.base,
                    .acc = acc_vr,
                    .is_signed = is_signed,
                    .trap_block = ua_tb,
                    .iv_is_trap = false,
                    .iv_trap_block = ua_tb,
                };
            }
            if (inst2 == .uadd_trap_imm and inst2.uadd_trap_imm.dst == ui.iv and inst2.uadd_trap_imm.lhs == ui.iv and inst2.uadd_trap_imm.imm == 1) {
                break :blk_ds .{
                    .base = ld.base,
                    .acc = acc_vr,
                    .is_signed = is_signed,
                    .trap_block = ua_tb,
                    .iv_is_trap = true,
                    .iv_trap_block = inst2.uadd_trap_imm.trap_block,
                };
            }
            break :blk_ds null;
        };

        // Z3 #346(a): Specialized 4x pointer-offset bulk fill for pure stride-8 (`u64`) and
        // stride-16 (`(u64, u64)`) list-init loops (`dijkstra_512` `dist` 512x and `heap` 4100x!):
        // pairs consecutive stores into `STP`s and replaces 4x per-element `add_shl_imm` + `+1`
        // steps with a single pointer advance (`add p, p, #32/#64`) + `add +4`.
        const BulkFillMatch = struct {
            base: MachIR.VReg,
            idx: MachIR.VReg,
            is_pair: bool,
            v0: MachIR.VReg,
            v1: MachIR.VReg,
        };
        const bulk_fill_match: ?BulkFillMatch = blk_bf: {
            if (factor != 4 or has_any_trap or dual_sum_match != null) break :blk_bf null;
            const b_insts = func.blocks.items[bi].insts.items;
            // Pattern A (stride-8 scalar fill, 2 or 3 insts):
            //   store_mem_idx(.u64, base, idx, scale=3, val)
            //   [add_imm(idx, idx, 1) if idx != iv]
            //   add_imm(iv, iv, 1)
            if (b_insts.len == 2 or b_insts.len == 3) {
                if (b_insts[0] == .store_mem_idx and b_insts[0].store_mem_idx.kind == .u64 and b_insts[0].store_mem_idx.scale == 3) {
                    const st = b_insts[0].store_mem_idx;
                    if (st.base != st.index and st.value != st.index and st.base != ui.iv and st.value != ui.iv) {
                        if (b_insts.len == 2 and st.index == ui.iv and
                            b_insts[1] == .add_imm and b_insts[1].add_imm.dst == ui.iv and b_insts[1].add_imm.lhs == ui.iv and b_insts[1].add_imm.imm == 1)
                        {
                            break :blk_bf .{ .base = st.base, .idx = ui.iv, .is_pair = false, .v0 = st.value, .v1 = st.value };
                        }
                        if (b_insts.len == 3 and st.index != ui.iv and
                            b_insts[1] == .add_imm and b_insts[1].add_imm.imm == 1 and b_insts[1].add_imm.dst == b_insts[1].add_imm.lhs and
                            b_insts[2] == .add_imm and b_insts[2].add_imm.imm == 1 and b_insts[2].add_imm.dst == b_insts[2].add_imm.lhs)
                        {
                            const d1 = b_insts[1].add_imm.dst;
                            const d2 = b_insts[2].add_imm.dst;
                            if ((d1 == st.index and d2 == ui.iv) or (d2 == st.index and d1 == ui.iv)) {
                                break :blk_bf .{ .base = st.base, .idx = st.index, .is_pair = false, .v0 = st.value, .v1 = st.value };
                            }
                        }
                    }
                }
            }
            // Pattern B (stride-16 pair fill, 4 or 5 insts):
            //   p = add_shl_imm(base, idx, shift=4)
            //   store_mem(.u64, p, 0, v0); store_mem(.u64, p, 8, v1)
            //   [add_imm(idx, idx, 1) if idx != iv]
            //   add_imm(iv, iv, 1)
            if (b_insts.len == 4 or b_insts.len == 5) {
                if (b_insts[0] == .add_shl_imm and b_insts[0].add_shl_imm.shift == 4 and
                    b_insts[1] == .store_mem and b_insts[1].store_mem.kind == .u64 and b_insts[1].store_mem.offset_bytes == 0 and
                    b_insts[2] == .store_mem and b_insts[2].store_mem.kind == .u64 and b_insts[2].store_mem.offset_bytes == 8)
                {
                    const ash = b_insts[0].add_shl_imm;
                    const s0 = b_insts[1].store_mem;
                    const s1 = b_insts[2].store_mem;
                    if (s0.base == ash.dst and s1.base == ash.dst and
                        ash.dst != ash.lhs and ash.dst != ash.rhs and ash.dst != ui.iv and
                        ash.lhs != ash.rhs and ash.lhs != ui.iv and
                        s0.value != ash.dst and s0.value != ash.rhs and s0.value != ui.iv and
                        s1.value != ash.dst and s1.value != ash.rhs and s1.value != ui.iv)
                    {
                        if (b_insts.len == 4 and ash.rhs == ui.iv and
                            b_insts[3] == .add_imm and b_insts[3].add_imm.dst == ui.iv and b_insts[3].add_imm.lhs == ui.iv and b_insts[3].add_imm.imm == 1)
                        {
                            break :blk_bf .{ .base = ash.lhs, .idx = ui.iv, .is_pair = true, .v0 = s0.value, .v1 = s1.value };
                        }
                        if (b_insts.len == 5 and ash.rhs != ui.iv and
                            b_insts[3] == .add_imm and b_insts[3].add_imm.imm == 1 and b_insts[3].add_imm.dst == b_insts[3].add_imm.lhs and
                            b_insts[4] == .add_imm and b_insts[4].add_imm.imm == 1 and b_insts[4].add_imm.dst == b_insts[4].add_imm.lhs)
                        {
                            const d1 = b_insts[3].add_imm.dst;
                            const d2 = b_insts[4].add_imm.dst;
                            if ((d1 == ash.rhs and d2 == ui.iv) or (d2 == ash.rhs and d1 == ui.iv)) {
                                break :blk_bf .{ .base = ash.lhs, .idx = ash.rhs, .is_pair = true, .v0 = s0.value, .v1 = s1.value };
                            }
                        }
                    }
                }
            }
            break :blk_bf null;
        };
        if (bulk_fill_match) |bf| {
            if (bf.is_pair and lim_const_opt != null and lim_const_opt.? >= 64) {
                factor = 8;
            }
        }

        // 64-byte SIMD bulk fill (`vsplat` + 4x `vstore128`) for counted 1-byte fill loops
        // (`List.repeat(byte, n)`, e.g. `sieve_2m` array initialization):
        //   store_mem_idx(.u8/.i8, base, idx, scale=0, val)
        //   [add_imm(idx, idx, 1) if idx != iv]
        //   add_imm(iv, iv, 1) | uadd_trap_imm(iv, iv, 1, tb)
        // Because `body_unr` runs strictly under `iv <u lim - 63`, `iv + 64 <= lim <= maxInt(u64)`
        // cannot overflow `u64`, so a trapping `+1` step on `iv` is proven trap-free in `body_unr`.
        const SimdByteFillMatch = struct {
            base: MachIR.VReg,
            idx: MachIR.VReg,
            val: MachIR.VReg,
        };
        const simd_byte_fill_match: ?SimdByteFillMatch = blk_sbf: {
            if (factor != 4 or dual_sum_match != null or bulk_fill_match != null) break :blk_sbf null;
            if (lim_const_opt != null and lim_const_opt.? >= 0 and lim_const_opt.? < 64) break :blk_sbf null;
            if (ui.lim_imm != null and ui.lim_imm.? < 64) break :blk_sbf null;
            const b_insts = func.blocks.items[bi].insts.items;
            if (b_insts.len != 2 and b_insts.len != 3) break :blk_sbf null;
            if (b_insts[0] != .store_mem_idx) break :blk_sbf null;
            const st = b_insts[0].store_mem_idx;
            if ((st.kind != .u8 and st.kind != .i8) or st.scale != 0) break :blk_sbf null;
            if (st.base == st.index or st.value == st.index or st.base == ui.iv or st.value == ui.iv) break :blk_sbf null;
            const isIvStep1 = struct {
                fn check(inst: MachIR.Inst, iv: MachIR.VReg) bool {
                    return (inst == .add_imm and inst.add_imm.dst == iv and inst.add_imm.lhs == iv and inst.add_imm.imm == 1) or
                        (inst == .uadd_trap_imm and inst.uadd_trap_imm.dst == iv and inst.uadd_trap_imm.lhs == iv and inst.uadd_trap_imm.imm == 1);
                }
            }.check;
            if (b_insts.len == 2) {
                if (st.index == ui.iv and isIvStep1(b_insts[1], ui.iv)) {
                    break :blk_sbf .{ .base = st.base, .idx = ui.iv, .val = st.value };
                }
            } else if (st.index != ui.iv) {
                const i1_idx = b_insts[1] == .add_imm and b_insts[1].add_imm.dst == st.index and b_insts[1].add_imm.lhs == st.index and b_insts[1].add_imm.imm == 1;
                const i2_idx = b_insts[2] == .add_imm and b_insts[2].add_imm.dst == st.index and b_insts[2].add_imm.lhs == st.index and b_insts[2].add_imm.imm == 1;
                if ((i1_idx and isIvStep1(b_insts[2], ui.iv)) or (i2_idx and isIvStep1(b_insts[1], ui.iv))) {
                    break :blk_sbf .{ .base = st.base, .idx = st.index, .val = st.value };
                }
            }
            break :blk_sbf null;
        };

        // 64-byte SIMD `u8` compare-and-count reduction (`4x vload128 + cmeq + add + neg/bias + vsum_lanes`)
        // for counted loops (`sieve_2m` prime-count loop):
        //   t = load_mem_idx(.u8, base, iv, scale=0)
        //   c = cmp_imm(.eq/.ne, t, imm)        (0 <= imm <= 255)
        //   acc = uadd_trap(acc, c, tb) | add_wrap(acc, c)
        //   iv = add_imm(iv, 1) | uadd_trap_imm(iv, 1, iv_tb)
        // Preserves exact `u64` overflow trap semantics: `acc + sum(64 bits)` overflows `u64` iff
        // one of the 64 scalar `acc += (0|1)` steps would overflow `u64`, with no intervening side effects.
        const SimdByteCountMatch = struct {
            base: MachIR.VReg,
            acc: MachIR.VReg,
            target_byte: u8,
            is_ne: bool,
            trap_block: ?MachIR.BlockId,
        };
        const simd_byte_count_match: ?SimdByteCountMatch = blk_sbc: {
            if (factor != 4 or dual_sum_match != null or bulk_fill_match != null or simd_byte_fill_match != null) break :blk_sbc null;
            if (lim_const_opt != null and lim_const_opt.? >= 0 and lim_const_opt.? < 64) break :blk_sbc null;
            if (ui.lim_imm != null and ui.lim_imm.? < 64) break :blk_sbc null;
            const b_insts = func.blocks.items[bi].insts.items;
            if (b_insts.len != 4) break :blk_sbc null;
            if (b_insts[0] != .load_mem_idx or b_insts[1] != .cmp_imm) break :blk_sbc null;
            const ld = b_insts[0].load_mem_idx;
            const cm = b_insts[1].cmp_imm;
            if (ld.kind != .u8 or ld.scale != 0 or ld.index != ui.iv) break :blk_sbc null;
            if (ld.base == ui.iv or ld.base == ld.dst) break :blk_sbc null;
            if ((cm.cond != .eq and cm.cond != .ne) or cm.lhs != ld.dst or cm.imm > 255) break :blk_sbc null;
            if (cm.dst == ld.base or cm.dst == ui.iv) break :blk_sbc null;

            const AccInfo = struct { acc: MachIR.VReg, trap_block: ?MachIR.BlockId };
            const acc_info: ?AccInfo = if (b_insts[2] == .uadd_trap) blk_ai: {
                const ua = b_insts[2].uadd_trap;
                if (ua.dst == ua.lhs and ua.rhs == cm.dst) break :blk_ai .{ .acc = ua.dst, .trap_block = ua.trap_block };
                if (ua.dst == ua.rhs and ua.lhs == cm.dst) break :blk_ai .{ .acc = ua.dst, .trap_block = ua.trap_block };
                break :blk_ai null;
            } else if (b_insts[2] == .add_wrap) blk_ai: {
                const aw = b_insts[2].add_wrap;
                if (aw.dst == aw.lhs and aw.rhs == cm.dst) break :blk_ai .{ .acc = aw.dst, .trap_block = null };
                if (aw.dst == aw.rhs and aw.lhs == cm.dst) break :blk_ai .{ .acc = aw.dst, .trap_block = null };
                break :blk_ai null;
            } else null;
            const ai = acc_info orelse break :blk_sbc null;
            if (ai.acc == ld.base or ai.acc == ui.iv or ai.acc == ld.dst or ai.acc == cm.dst) break :blk_sbc null;
            if (ai.trap_block) |tb| {
                const tb_blk = &func.blocks.items[tb.index()];
                if (tb_blk.insts.items.len != 0 or tb_blk.term != .trap) break :blk_sbc null;
            }

            const step_ok = (b_insts[3] == .add_imm and b_insts[3].add_imm.dst == ui.iv and b_insts[3].add_imm.lhs == ui.iv and b_insts[3].add_imm.imm == 1) or
                (b_insts[3] == .uadd_trap_imm and b_insts[3].uadd_trap_imm.dst == ui.iv and b_insts[3].uadd_trap_imm.lhs == ui.iv and b_insts[3].uadd_trap_imm.imm == 1);
            if (!step_ok) break :blk_sbc null;

            // Verify neither `ld.dst` nor `cm.dst` is live-in to `ui.exit_blk` (BFS from
            // `ui.exit_blk`, stopping along any path that redefines `vr` before using it).
            // Checking exact reachability from `ui.exit_blk` avoids false positives from
            // cloned cold bounds-check fallback loops that reuse the same VReg IDs.
            const vregLiveInAt = struct {
                fn check(
                    alloc: Allocator,
                    f: *const MachIR.Func,
                    start: MachIR.BlockId,
                    vr: MachIR.VReg,
                ) Allocator.Error!bool {
                    const nb = f.blocks.items.len;
                    const vis = try alloc.alloc(bool, nb);
                    defer alloc.free(vis);
                    @memset(vis, false);
                    var queue: std.ArrayList(MachIR.BlockId) = .empty;
                    defer queue.deinit(alloc);
                    vis[start.index()] = true;
                    try queue.append(alloc, start);
                    var qi: usize = 0;
                    while (qi < queue.items.len) : (qi += 1) {
                        const cur = queue.items[qi];
                        const cblk = &f.blocks.items[cur.index()];
                        var killed = false;
                        for (cblk.insts.items) |ci| {
                            const cops = ci.operands();
                            for (cops.useSlice()) |u| {
                                if (u == vr) return true;
                            }
                            var tb_buf: [2]MachIR.BlockId = undefined;
                            for (ci.trapBlocks(&tb_buf)) |tb| {
                                if (!vis[tb.index()]) {
                                    vis[tb.index()] = true;
                                    try queue.append(alloc, tb);
                                }
                            }
                            for (cops.defSlice()) |d| {
                                if (d == vr) {
                                    killed = true;
                                    break;
                                }
                            }
                            if (killed) break;
                        }
                        if (killed) continue;
                        const ct_uses = cblk.term.uses();
                        for (0..cblk.term.useCount()) |k| {
                            if (ct_uses[k] == vr) return true;
                        }
                        var sbuf: [2]MachIR.BlockId = undefined;
                        for (f.termSuccs(cblk.term, &sbuf)) |s| {
                            if (!vis[s.index()]) {
                                vis[s.index()] = true;
                                try queue.append(alloc, s);
                            }
                        }
                    }
                    return false;
                }
            }.check;
            if (try vregLiveInAt(allocator, func, ui.exit_blk, ld.dst)) break :blk_sbc null;
            if (cm.dst != ld.dst and try vregLiveInAt(allocator, func, ui.exit_blk, cm.dst)) break :blk_sbc null;

            break :blk_sbc .{
                .base = ld.base,
                .acc = ai.acc,
                .target_byte = @intCast(cm.imm),
                .is_ne = (cm.cond == .ne),
                .trap_block = ai.trap_block,
            };
        };

        if (simd_byte_fill_match != null or simd_byte_count_match != null) {
            factor = 64;
        }
        step_m1 = @intCast(factor - 1);

        // Z3 #347(a): Specialized 4x `LDP`/`STP` pointer-offset copy for pure stride-8 array copy loops
        // (`t = dst_off + iv; v = load_mem_idx(.u64, src, iv, 3); store_mem_idx(.u64, dst, t, 3, v); iv += 1`,
        // e.g. `sort_100k` FluxSort `swap <-> main` bulk copy!), guarded once by `((dst_p - src_p) + 31) >=u 63`.
        const BulkCopyMatch = struct {
            src_base: MachIR.VReg,
            dst_base: MachIR.VReg,
            dst_off: ?MachIR.VReg,
        };
        const bulk_copy_match: ?BulkCopyMatch = blk_bc: {
            if (factor != 4 or has_any_trap or dual_sum_match != null or bulk_fill_match != null or simd_byte_fill_match != null or simd_byte_count_match != null) break :blk_bc null;
            const b_insts = func.blocks.items[bi].insts.items;
            if (b_insts.len == 4 and
                b_insts[0] == .add_wrap and
                b_insts[1] == .load_mem_idx and b_insts[1].load_mem_idx.kind == .u64 and b_insts[1].load_mem_idx.scale == 3 and
                b_insts[2] == .store_mem_idx and b_insts[2].store_mem_idx.kind == .u64 and b_insts[2].store_mem_idx.scale == 3 and
                b_insts[3] == .add_imm and b_insts[3].add_imm.dst == ui.iv and b_insts[3].add_imm.lhs == ui.iv and b_insts[3].add_imm.imm == 1)
            {
                const aw = b_insts[0].add_wrap;
                const ld = b_insts[1].load_mem_idx;
                const st = b_insts[2].store_mem_idx;
                const dst_off: MachIR.VReg = if (aw.lhs == ui.iv) aw.rhs else if (aw.rhs == ui.iv) aw.lhs else break :blk_bc null;
                if (ld.index == ui.iv and st.index == aw.dst and st.value == ld.dst and
                    aw.dst != ui.iv and aw.dst != ld.base and aw.dst != st.base and aw.dst != dst_off and
                    ld.dst != ui.iv and ld.dst != ld.base and ld.dst != st.base and ld.dst != dst_off and ld.dst != aw.dst and
                    ld.base != ui.iv and st.base != ui.iv and dst_off != ui.iv)
                {
                    break :blk_bc .{ .src_base = ld.base, .dst_base = st.base, .dst_off = dst_off };
                }
            }
            if (b_insts.len == 3 and
                b_insts[0] == .load_mem_idx and b_insts[0].load_mem_idx.kind == .u64 and b_insts[0].load_mem_idx.scale == 3 and
                b_insts[1] == .store_mem_idx and b_insts[1].store_mem_idx.kind == .u64 and b_insts[1].store_mem_idx.scale == 3 and
                b_insts[2] == .add_imm and b_insts[2].add_imm.dst == ui.iv and b_insts[2].add_imm.lhs == ui.iv and b_insts[2].add_imm.imm == 1)
            {
                const ld = b_insts[0].load_mem_idx;
                const st = b_insts[1].store_mem_idx;
                if (ld.index == ui.iv and st.index == ui.iv and st.value == ld.dst and
                    ld.dst != ui.iv and ld.dst != ld.base and ld.dst != st.base and
                    ld.base != ui.iv and st.base != ui.iv)
                {
                    break :blk_bc .{ .src_base = ld.base, .dst_base = st.base, .dst_off = null };
                }
            }
            break :blk_bc null;
        };

        var alias_guard_blk: ?MachIR.BlockId = null;

        if (dual_sum_match) |ds| {
            const ptr_vr = func.newVReg();
            const v0 = func.newVReg();
            const v1 = func.newVReg();
            const v2 = func.newVReg();
            const v3 = func.newVReg();
            try func.appendInst(unroll_guard, .{ .add_shl_imm = .{
                .dst = ptr_vr,
                .lhs = ds.base,
                .rhs = ui.iv,
                .shift = 3,
            } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v0, .base = ptr_vr, .offset_bytes = 0, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v1, .base = ptr_vr, .offset_bytes = 8, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v2, .base = ptr_vr, .offset_bytes = 16, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v3, .base = ptr_vr, .offset_bytes = 24, .kind = .u64 } });
            if (ds.is_signed) {
                try func.appendInst(body_unr, .{ .sadd_trap = .{ .dst = ds.acc, .lhs = ds.acc, .rhs = v0, .trap_block = ds.trap_block } });
                try func.appendInst(body_unr, .{ .sadd_trap = .{ .dst = ds.acc, .lhs = ds.acc, .rhs = v1, .trap_block = ds.trap_block } });
                try func.appendInst(body_unr, .{ .sadd_trap = .{ .dst = ds.acc, .lhs = ds.acc, .rhs = v2, .trap_block = ds.trap_block } });
                try func.appendInst(body_unr, .{ .sadd_trap = .{ .dst = ds.acc, .lhs = ds.acc, .rhs = v3, .trap_block = ds.trap_block } });
            } else {
                const s0 = func.newVReg();
                const s1 = func.newVReg();
                const s01 = func.newVReg();
                try func.appendInst(body_unr, .{ .uadd_trap = .{ .dst = s0, .lhs = v0, .rhs = v2, .trap_block = ds.trap_block } });
                try func.appendInst(body_unr, .{ .uadd_trap = .{ .dst = s1, .lhs = v1, .rhs = v3, .trap_block = ds.trap_block } });
                try func.appendInst(body_unr, .{ .uadd_trap = .{ .dst = s01, .lhs = s0, .rhs = s1, .trap_block = ds.trap_block } });
                try func.appendInst(body_unr, .{ .uadd_trap = .{ .dst = ds.acc, .lhs = ds.acc, .rhs = s01, .trap_block = ds.trap_block } });
            }
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ptr_vr, .lhs = ptr_vr, .imm = 32 } });
            if (ds.iv_is_trap) {
                try func.appendInst(body_unr, .{ .uadd_trap_imm = .{ .dst = ui.iv, .lhs = ui.iv, .imm = 4, .trap_block = ds.iv_trap_block } });
            } else {
                try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ui.iv, .lhs = ui.iv, .imm = 4 } });
            }
        } else if (bulk_fill_match) |bf| {
            // Z3 #346(a) & #347(c): Emit 4x/8x pointer-offset bulk fill (`STP`-pairable stores + single `add +32/+64/+128`).
            const ptr_vr = func.newVReg();
            try func.appendInst(unroll_guard, .{ .add_shl_imm = .{
                .dst = ptr_vr,
                .lhs = bf.base,
                .rhs = bf.idx,
                .shift = if (bf.is_pair) 4 else 3,
            } });
            if (bf.is_pair) {
                for (0..factor) |k| {
                    const off: i32 = @intCast(k * 16);
                    try func.appendInst(body_unr, .{ .store_mem = .{ .base = ptr_vr, .offset_bytes = off, .value = bf.v0, .kind = .u64 } });
                    try func.appendInst(body_unr, .{ .store_mem = .{ .base = ptr_vr, .offset_bytes = off + 8, .value = bf.v1, .kind = .u64 } });
                }
                try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ptr_vr, .lhs = ptr_vr, .imm = @intCast(factor * 16) } });
            } else {
                for (0..factor) |k| {
                    const off: i32 = @intCast(k * 8);
                    try func.appendInst(body_unr, .{ .store_mem = .{ .base = ptr_vr, .offset_bytes = off, .value = bf.v0, .kind = .u64 } });
                }
                try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ptr_vr, .lhs = ptr_vr, .imm = @intCast(factor * 8) } });
            }
            if (bf.idx != ui.iv) {
                try func.appendInst(body_unr, .{ .add_imm = .{ .dst = bf.idx, .lhs = bf.idx, .imm = @intCast(factor) } });
            }
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ui.iv, .lhs = ui.iv, .imm = @intCast(factor) } });
        } else if (simd_byte_fill_match) |sbf| {
            const ptr_vr = func.newVReg();
            const v_splat = try func.newVecReg();
            try func.appendInst(unroll_guard, .{ .add_wrap = .{ .dst = ptr_vr, .lhs = sbf.base, .rhs = sbf.idx } });
            try func.appendInst(unroll_guard, .{ .vsplat = .{ .dst = v_splat, .src = sbf.val, .kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vstore128 = .{ .base = ptr_vr, .offset_bytes = 0, .value = v_splat } });
            try func.appendInst(body_unr, .{ .vstore128 = .{ .base = ptr_vr, .offset_bytes = 16, .value = v_splat } });
            try func.appendInst(body_unr, .{ .vstore128 = .{ .base = ptr_vr, .offset_bytes = 32, .value = v_splat } });
            try func.appendInst(body_unr, .{ .vstore128 = .{ .base = ptr_vr, .offset_bytes = 48, .value = v_splat } });
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ptr_vr, .lhs = ptr_vr, .imm = 64 } });
            if (sbf.idx != ui.iv) {
                try func.appendInst(body_unr, .{ .add_imm = .{ .dst = sbf.idx, .lhs = sbf.idx, .imm = 64 } });
            }
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ui.iv, .lhs = ui.iv, .imm = 64 } });
        } else if (simd_byte_count_match) |sbc| {
            const ptr_vr = func.newVReg();
            const v_target = try func.newVecReg();
            const rep_word: u64 = @as(u64, sbc.target_byte) *% 0x0101_0101_0101_0101;
            try func.appendInst(unroll_guard, .{ .add_wrap = .{ .dst = ptr_vr, .lhs = sbc.base, .rhs = ui.iv } });
            try func.appendInst(unroll_guard, .{ .vconst = .{ .dst = v_target, .lo = rep_word, .hi = rep_word } });
            const v_four_opt: ?MachIR.VReg = if (sbc.is_ne) blk_vf: {
                const vf = try func.newVecReg();
                const four_word: u64 = 0x0404_0404_0404_0404;
                try func.appendInst(unroll_guard, .{ .vconst = .{ .dst = vf, .lo = four_word, .hi = four_word } });
                break :blk_vf vf;
            } else null;

            const v0 = try func.newVecReg();
            const v1 = try func.newVecReg();
            const v2 = try func.newVecReg();
            const v3 = try func.newVecReg();
            const m0 = try func.newVecReg();
            const m1 = try func.newVecReg();
            const m2 = try func.newVecReg();
            const m3 = try func.newVecReg();
            const s01 = try func.newVecReg();
            const s23 = try func.newVecReg();
            const s_neg = try func.newVecReg();
            const s_pos = try func.newVecReg();
            const chunk_sum = func.newVReg();

            try func.appendInst(body_unr, .{ .vload128 = .{ .dst = v0, .base = ptr_vr, .offset_bytes = 0 } });
            try func.appendInst(body_unr, .{ .vload128 = .{ .dst = v1, .base = ptr_vr, .offset_bytes = 16 } });
            try func.appendInst(body_unr, .{ .vload128 = .{ .dst = v2, .base = ptr_vr, .offset_bytes = 32 } });
            try func.appendInst(body_unr, .{ .vload128 = .{ .dst = v3, .base = ptr_vr, .offset_bytes = 48 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .eq_lanes, .dst = m0, .lhs = v0, .rhs = v_target, .kind = .u8x16, .dst_kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .eq_lanes, .dst = m1, .lhs = v1, .rhs = v_target, .kind = .u8x16, .dst_kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .eq_lanes, .dst = m2, .lhs = v2, .rhs = v_target, .kind = .u8x16, .dst_kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .eq_lanes, .dst = m3, .lhs = v3, .rhs = v_target, .kind = .u8x16, .dst_kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .add_wrap, .dst = s01, .lhs = m0, .rhs = m1, .kind = .u8x16, .dst_kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .add_wrap, .dst = s23, .lhs = m2, .rhs = m3, .kind = .u8x16, .dst_kind = .u8x16 } });
            try func.appendInst(body_unr, .{ .vbinop = .{ .op = .add_wrap, .dst = s_neg, .lhs = s01, .rhs = s23, .kind = .u8x16, .dst_kind = .u8x16 } });
            if (v_four_opt) |v_four| {
                try func.appendInst(body_unr, .{ .vbinop = .{ .op = .add_wrap, .dst = s_pos, .lhs = s_neg, .rhs = v_four, .kind = .u8x16, .dst_kind = .u8x16 } });
            } else {
                try func.appendInst(body_unr, .{ .vunop = .{ .op = .neg_wrap, .dst = s_pos, .src = s_neg, .kind = .u8x16, .dst_kind = .u8x16 } });
            }
            try func.appendInst(body_unr, .{ .vsum_lanes = .{ .dst = chunk_sum, .src = s_pos, .kind = .u8x16 } });
            if (sbc.trap_block) |tb| {
                try func.appendInst(body_unr, .{ .uadd_trap = .{ .dst = sbc.acc, .lhs = sbc.acc, .rhs = chunk_sum, .trap_block = tb } });
            } else {
                try func.appendInst(body_unr, .{ .add_wrap = .{ .dst = sbc.acc, .lhs = sbc.acc, .rhs = chunk_sum } });
            }
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ptr_vr, .lhs = ptr_vr, .imm = 64 } });
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ui.iv, .lhs = ui.iv, .imm = 64 } });
        } else if (bulk_copy_match) |bc| {
            // Z3 #347(a): Disjoint 32-byte `LDP`/`STP` copy (`((dst_p - src_p) + 31) >=u 63`).
            const src_p = func.newVReg();
            const dst_p = func.newVReg();
            const diff_p = func.newVReg();
            const shifted_p = func.newVReg();
            const ag = try func.newBlock(false);
            alias_guard_blk = ag;
            try func.appendInst(unroll_guard, .{ .add_shl_imm = .{ .dst = src_p, .lhs = bc.src_base, .rhs = ui.iv, .shift = 3 } });
            if (bc.dst_off) |doff| {
                const di0 = func.newVReg();
                try func.appendInst(unroll_guard, .{ .add_wrap = .{ .dst = di0, .lhs = doff, .rhs = ui.iv } });
                try func.appendInst(unroll_guard, .{ .add_shl_imm = .{ .dst = dst_p, .lhs = bc.dst_base, .rhs = di0, .shift = 3 } });
            } else {
                try func.appendInst(unroll_guard, .{ .add_shl_imm = .{ .dst = dst_p, .lhs = bc.dst_base, .rhs = ui.iv, .shift = 3 } });
            }
            try func.appendInst(unroll_guard, .{ .sub_wrap = .{ .dst = diff_p, .lhs = dst_p, .rhs = src_p } });
            try func.appendInst(unroll_guard, .{ .add_imm = .{ .dst = shifted_p, .lhs = diff_p, .imm = 31 } });
            func.blocks.items[unroll_guard.index()].term = .{ .branch_cmp_imm = .{
                .cond = .ge_u,
                .lhs = shifted_p,
                .imm = 63,
                .if_true = ag,
                .if_false = bid,
            } };
            const v0 = func.newVReg();
            const v1 = func.newVReg();
            const v2 = func.newVReg();
            const v3 = func.newVReg();
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v0, .base = src_p, .offset_bytes = 0, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v1, .base = src_p, .offset_bytes = 8, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v2, .base = src_p, .offset_bytes = 16, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .load_mem = .{ .dst = v3, .base = src_p, .offset_bytes = 24, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .store_mem = .{ .base = dst_p, .offset_bytes = 0, .value = v0, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .store_mem = .{ .base = dst_p, .offset_bytes = 8, .value = v1, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .store_mem = .{ .base = dst_p, .offset_bytes = 16, .value = v2, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .store_mem = .{ .base = dst_p, .offset_bytes = 24, .value = v3, .kind = .u64 } });
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = src_p, .lhs = src_p, .imm = 32 } });
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = dst_p, .lhs = dst_p, .imm = 32 } });
            try func.appendInst(body_unr, .{ .add_imm = .{ .dst = ui.iv, .lhs = ui.iv, .imm = 4 } });
        } else if (inst_len > 12 and !has_any_trap and ssa_ok) {
            // Z3 #331: SSA-renamed unrolling for pure trap-free constant-count loops (`sha256_4mb`):
            // eliminates 100% of intermediate state-rotation `mov`s across all `factor` unrolled
            // iterations and writes back modified VRegs cycle-free at the end of `body_unr`.
            const orig_vc: usize = func.vreg_count;
            const cur_map = try allocator.alloc(?MachIR.VReg, orig_vc);
            defer allocator.free(cur_map);
            @memset(cur_map, null);
            const modified = try allocator.alloc(bool, orig_vc);
            defer allocator.free(modified);
            @memset(modified, false);

            const singleHopMap = struct {
                fn map(m: []const ?MachIR.VReg, vr: MachIR.VReg) MachIR.VReg {
                    if (vr.index() < m.len) {
                        return m[vr.index()] orelse vr;
                    }
                    return vr;
                }
            }.map;
            for (0..factor) |_| {
                for (0..inst_len) |ii| {
                    var inst = func.blocks.items[bi].insts.items[ii];
                    const orig_ops = inst.operands();
                    rewriteInstUsesFn(&inst, @as([]const ?MachIR.VReg, cur_map), singleHopMap);
                    if (inst == .mov) {
                        const od = orig_ops.defs[0];
                        cur_map[od.index()] = inst.mov.src;
                        modified[od.index()] = true;
                        continue;
                    }
                    if (inst == .fmov) {
                        const od = orig_ops.defs[0];
                        cur_map[od.index()] = inst.fmov.src;
                        modified[od.index()] = true;
                        continue;
                    }
                    if (orig_ops.def_count == 1) {
                        const od = orig_ops.defs[0];
                        const fresh = if (func.vregClass(od) == .fpr) try func.newFReg() else func.newVReg();
                        if (inst == .const_i64) {
                            inst.const_i64.dst = fresh;
                        } else if (inst == .const_f64) {
                            inst.const_f64.dst = fresh;
                        } else if (inst == .const_f32) {
                            inst.const_f32.dst = fresh;
                        } else {
                            const ok_set = setInstSingleDst(&inst, fresh);
                            std.debug.assert(ok_set);
                        }
                        try func.appendInst(body_unr, inst);
                        cur_map[od.index()] = fresh;
                        modified[od.index()] = true;
                    } else {
                        try func.appendInst(body_unr, inst);
                    }
                }
            }
            // Cycle-free parallel writeback of all modified original VRegs.
            for (0..orig_vc) |vi| {
                if (!modified[vi]) continue;
                const val = cur_map[vi] orelse continue;
                const ovr: MachIR.VReg = @fromBackingInt(@as(u32, @intCast(vi)));
                if (val == ovr) continue;
                if (val.index() < orig_vc and modified[val.index()]) {
                    const tmp = if (func.vregClass(ovr) == .fpr) try func.newFReg() else func.newVReg();
                    try func.appendInst(body_unr, if (func.vregClass(ovr) == .fpr)
                        .{ .fmov = .{ .dst = tmp, .src = val } }
                    else
                        .{ .mov = .{ .dst = tmp, .src = val } });
                    cur_map[vi] = tmp;
                }
            }
            for (0..orig_vc) |vi| {
                if (!modified[vi]) continue;
                const val = cur_map[vi] orelse continue;
                const ovr: MachIR.VReg = @fromBackingInt(@as(u32, @intCast(vi)));
                if (val == ovr) continue;
                try func.appendInst(body_unr, if (func.vregClass(ovr) == .fpr)
                    .{ .fmov = .{ .dst = ovr, .src = val } }
                else
                    .{ .mov = .{ .dst = ovr, .src = val } });
            }
        } else {
            for (0..factor) |_| {
                for (0..inst_len) |ii| {
                    const inst = func.blocks.items[bi].insts.items[ii];
                    try func.appendInst(body_unr, inst);
                }
            }
        }

        var entry_guard = unroll_guard;
        const guard_tail = alias_guard_blk orelse unroll_guard;
        const epilogue_cond: MachIR.CondKind = if (ui.is_le) .le_u else .lt_u;
        if (ui.lim_vr) |lvr| {
            const lim_m = func.newVReg();
            try func.appendInst(guard_tail, .{ .sub_imm = .{ .dst = lim_m, .lhs = lvr, .imm = step_m1 } });
            // Always use strict `.lt_u` against `lvr - (factor - 1)` for `guard_tail`/`body_unr`:
            // - when `!is_le`: `iv <= lvr - factor`, so `iv + factor <= lvr <= maxInt(u64)` (no wrap).
            // - when `is_le`: `iv <= lvr - factor`, so all `factor` elems are `< lvr` and `iv + factor <= lvr <= maxInt(u64)` (no wrap!).
            func.blocks.items[guard_tail.index()].term = .{ .branch_cmp = .{
                .cond = .lt_u,
                .lhs = ui.iv,
                .rhs = lim_m,
                .if_true = body_unr,
                .if_false = bid,
            } };
            func.blocks.items[body_unr.index()].term = .{ .branch_cmp = .{
                .cond = .lt_u,
                .lhs = ui.iv,
                .rhs = lim_m,
                .if_true = body_unr,
                .if_false = epilogue_chk,
            } };
            func.blocks.items[epilogue_chk.index()].term = .{ .branch_cmp = .{
                .cond = epilogue_cond,
                .lhs = ui.iv,
                .rhs = lvr,
                .if_true = bid,
                .if_false = ui.exit_blk,
            } };
            if (factor > 2 or ui.is_le) {
                // Guard `lvr > step_m1` before computing `lvr - step_m1` so unsigned subtraction never underflows!
                const min_guard = try func.newBlock(false);
                func.blocks.items[min_guard.index()].term = .{ .branch_cmp_imm = .{
                    .cond = .gt_u,
                    .lhs = lvr,
                    .imm = step_m1,
                    .if_true = unroll_guard,
                    .if_false = bid,
                } };
                entry_guard = min_guard;
            }
        } else {
            const k = ui.lim_imm.?;
            func.blocks.items[guard_tail.index()].term = .{ .branch_cmp_imm = .{
                .cond = .lt_u,
                .lhs = ui.iv,
                .imm = k - @as(i64, step_m1),
                .if_true = body_unr,
                .if_false = bid,
            } };
            func.blocks.items[body_unr.index()].term = .{ .branch_cmp_imm = .{
                .cond = .lt_u,
                .lhs = ui.iv,
                .imm = k - @as(i64, step_m1),
                .if_true = body_unr,
                .if_false = epilogue_chk,
            } };
            func.blocks.items[epilogue_chk.index()].term = .{ .branch_cmp_imm = .{
                .cond = epilogue_cond,
                .lhs = ui.iv,
                .imm = k,
                .if_true = bid,
                .if_false = ui.exit_blk,
            } };
        }
        redirectEdge(func, pre, bid, entry_guard);
    }
}

fn newVRegLike(func: *MachIR.Func, orig: MachIR.VReg) Allocator.Error!MachIR.VReg {
    return switch (func.vregClass(orig)) {
        .gpr => func.newVReg(),
        .fpr => try func.newFReg(),
        .vec128 => try func.newVecReg(),
    };
}

fn setAnySingleDst(inst: *MachIR.Inst, new_dst: MachIR.VReg) bool {
    if (setInstSingleDst(inst, new_dst)) return true;
    switch (inst.*) {
        inline .const_i64,
        .const_f64,
        .const_f32,
        .mov,
        .fmov,
        .vmov,
        .fcmp,
        .int_to_float,
        .float_to_float,
        .float_to_bits,
        .bits_to_float,
        .small_str_is_inline,
        .small_str_len,
        .vconst,
        .vload128,
        .vsplat,
        .vpack_f64x2,
        .vfrom_u128,
        .vextract_lane,
        .vbitmask,
        .vsum_lanes,
        .vunop,
        .vbinop,
        .vbit_select,
        .vext_imm,
        .vshift,
        => |*i| {
            i.dst = new_dst;
            return true;
        },
        .stack_addr,
        .load_caller_arg,
        .caller_arg_addr,
        .load_addr,
        .store_mem,
        .store_mem_idx,
        .store_stack,
        .store64,
        .vstore128,
        .mem_copy,
        .vto_u128,
        .call_direct,
        .call_rc_helper,
        .call_builtin,
        .call_runtime_symbol,
        .call_indirect,
        .cmp_trap,
        .umul_trap,
        .smul_trap,
        .udiv_trap,
        .urem_trap,
        .sdiv_trap,
        .srem_trap,
        .add_wrap128,
        .sub_wrap128,
        .sadd_trap128,
        .uadd_trap128,
        .ssub_trap128,
        .usub_trap128,
        .cmp128,
        .sneg_trap,
        .sabs_trap,
        .check_narrow,
        .add_imm,
        .sub_imm,
        .add_wrap,
        .add_wrap32,
        .sub_wrap,
        .mul_wrap,
        .umulh,
        .smulh,
        .udiv_unchecked,
        .urem_unchecked,
        .add_shl_imm,
        .sub_shl_imm,
        .bit_and,
        .bit_bic,
        .bit_or,
        .bit_xor,
        .bit_and_imm,
        .bit_or_imm,
        .bit_xor_imm,
        .shl,
        .lsr,
        .asr,
        .ror,
        .shl_imm,
        .lsr_imm,
        .asr_imm,
        .ror_imm,
        .madd,
        .msub,
        .neg_wrap,
        .bit_not,
        .clz,
        .ctz,
        .zext,
        .sext,
        .sadd_trap,
        .uadd_trap,
        .ssub_trap,
        .usub_trap,
        .sadd_trap_imm,
        .uadd_trap_imm,
        .ssub_trap_imm,
        .usub_trap_imm,
        .cmp,
        .cmp_imm,
        .select,
        .select_imm,
        .select_bit,
        .fadd,
        .fsub,
        .fmul,
        .fdiv,
        .fneg,
        .fabs,
        .fsqrt,
        .load_mem,
        .load_mem_idx,
        .load_stack,
        .load64,
        => return false,
    }
}

/// Full constant-trip unrolling of small pure 2-level rotated counted loop nests:
///   outer_pre (iv_out = 0) -> outer_hdr (iv_in = c or iv_out + c; branch iv_in < K_in ? inner_body : outer_latch)
///                             inner_body (iv_in += 1; branch iv_in < K_in ? inner_body : outer_latch)
///                             outer_latch (iv_out += 1; branch iv_out < K_out ? outer_hdr : outer_exit)
/// Also supports unguarded rectangular nests (`outer_hdr` jumps unconditionally to `inner_body`).
/// Replaces indexed loads/stores (`load_mem_idx`/`store_mem_idx`) by `iv_out`/`iv_in` with
/// constant-offset `load_mem`/`store_mem` and threads SSA values cleanly via fresh VRegs.
fn unrollSmallNestedLoops(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    if (orig_n < 4 or func.vreg_count == 0) return;

    const dc = try allocator.alloc(u32, func.vreg_count);
    defer allocator.free(dc);
    const cv = try allocator.alloc(?i64, func.vreg_count);
    defer allocator.free(cv);
    const cs = try allocator.alloc(?MachIR.VReg, func.vreg_count);
    defer allocator.free(cs);
    try analyzeSingleDefs(allocator, func, dc, cv, cs);

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const LtBranch = struct {
        iv: MachIR.VReg,
        lim: i64,
        if_lt: MachIR.BlockId,
        if_ge: MachIR.BlockId,
    };
    const matchConstLt = struct {
        fn run(term: MachIR.Terminator, const_vals: []const ?i64) ?LtBranch {
            return switch (term) {
                .branch_cmp_imm => |b| if (b.cond == .lt_u)
                    .{ .iv = b.lhs, .lim = b.imm, .if_lt = b.if_true, .if_ge = b.if_false }
                else if (b.cond == .ge_u)
                    .{ .iv = b.lhs, .lim = b.imm, .if_lt = b.if_false, .if_ge = b.if_true }
                else
                    null,
                .branch_cmp => |b| blk_c: {
                    const k = constOf(const_vals, b.rhs) orelse break :blk_c null;
                    if (b.cond == .lt_u) break :blk_c .{ .iv = b.lhs, .lim = k, .if_lt = b.if_true, .if_ge = b.if_false };
                    if (b.cond == .ge_u) break :blk_c .{ .iv = b.lhs, .lim = k, .if_lt = b.if_false, .if_ge = b.if_true };
                    break :blk_c null;
                },
                .jump, .branch_nz, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => null,
            };
        }
    }.run;

    const consumed = try allocator.alloc(bool, orig_n);
    defer allocator.free(consumed);
    @memset(consumed, false);

    // Precompute exact predecessor lists (up to 3 needed; >= 3 disqualifies).
    const PredInfo = struct {
        count: u32 = 0,
        p0: MachIR.BlockId = .entry,
        p1: MachIR.BlockId = .entry,
    };
    const preds = try allocator.alloc(PredInfo, orig_n);
    defer allocator.free(preds);
    @memset(preds, .{});
    preds[0].count = 1; // implicit function-entry caller edge into `.entry`
    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        if (pi >= orig_n) continue;
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
            const si = s.index();
            if (si >= orig_n) continue;
            if (preds[si].count == 0) preds[si].p0 = pbid else if (preds[si].count == 1) preds[si].p1 = pbid;
            preds[si].count += 1;
        }
        if (func.blocks.items[pi].term == .jump_table) {
            const jt = func.blocks.items[pi].term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                const si = s.index();
                if (si < orig_n) preds[si].count += 2;
            }
        }
        var tbuf_p: [2]MachIR.BlockId = undefined;
        for (func.blocks.items[pi].insts.items) |inst| {
            for (inst.trapBlocks(&tbuf_p)) |tb| {
                const si = tb.index();
                if (si < orig_n) preds[si].count += 2;
            }
        }
    }

    for (sched.block_order) |ol_bid| {
        const ol_i = ol_bid.index();
        if (ol_i >= orig_n or consumed[ol_i]) continue;
        const ol_blk = &func.blocks.items[ol_i];
        if (ol_blk.is_cold) continue;

        const out_br = matchConstLt(ol_blk.term, cv) orelse continue;
        if (out_br.lim < 2 or out_br.lim > 6) continue;
        const k_out: usize = @intCast(out_br.lim);
        const iv_out = out_br.iv;
        const oh_bid = out_br.if_lt;
        const oe_bid = out_br.if_ge;
        const oh_i = oh_bid.index();
        if (oh_i >= orig_n or oh_bid == .entry or ol_bid == .entry or oh_bid == ol_bid or oe_bid == oh_bid or oe_bid == ol_bid) continue;
        if (consumed[oh_i] or func.blocks.items[oh_i].is_cold) continue;

        // `oh` must have exactly 2 predecessors: `ol` (back-edge) and unique `outer_pre`.
        if (preds[oh_i].count != 2) continue;
        const outer_pre = if (preds[oh_i].p0 == ol_bid)
            preds[oh_i].p1
        else if (preds[oh_i].p1 == ol_bid)
            preds[oh_i].p0
        else
            continue;
        if (outer_pre == oh_bid or outer_pre == ol_bid) continue;

        // Determine `ib` and inner branch (`oh` either guards `iv_in < K_in` or jumps directly to `ib`).
        var ib_bid: MachIR.BlockId = undefined;
        var guarded_inner = false;
        const oh_term = func.blocks.items[oh_i].term;
        const oh_br_opt = matchConstLt(oh_term, cv);
        if (oh_br_opt) |oh_br| {
            if (oh_br.if_ge != ol_bid) continue;
            ib_bid = oh_br.if_lt;
            guarded_inner = true;
            if (preds[ol_i].count != 2) continue;
            if (!((preds[ol_i].p0 == oh_bid and preds[ol_i].p1 == ib_bid) or
                (preds[ol_i].p0 == ib_bid and preds[ol_i].p1 == oh_bid))) continue;
        } else if (oh_term == .jump) {
            ib_bid = oh_term.jump;
            guarded_inner = false;
            if (preds[ol_i].count != 1 or preds[ol_i].p0 != ib_bid) continue;
        } else {
            continue;
        }
        const ib_i = ib_bid.index();
        if (ib_i >= orig_n or ib_bid == .entry or ib_bid == oh_bid or ib_bid == ol_bid or ib_bid == oe_bid or ib_bid == outer_pre) continue;
        if (consumed[ib_i] or func.blocks.items[ib_i].is_cold) continue;

        // `ib` must have exactly 2 predecessors: `oh` and `ib` itself.
        if (preds[ib_i].count != 2) continue;
        if (!((preds[ib_i].p0 == oh_bid and preds[ib_i].p1 == ib_bid) or
            (preds[ib_i].p0 == ib_bid and preds[ib_i].p1 == oh_bid))) continue;

        const ib_br = matchConstLt(func.blocks.items[ib_i].term, cv) orelse continue;
        if (ib_br.if_lt != ib_bid or ib_br.if_ge != ol_bid) continue;
        if (ib_br.lim < 2 or ib_br.lim > 8) continue;
        const k_in: usize = @intCast(ib_br.lim);
        const iv_in = ib_br.iv;
        if (iv_in == iv_out) continue;
        if (oh_br_opt) |oh_br| {
            if (oh_br.iv != iv_in or oh_br.lim != ib_br.lim) continue;
        }

        // Prove `iv_out == 0` at exit of `outer_pre` (walking up single-pred blocks up to 4 hops).
        const iv_out_zero = blk_z: {
            var cur_b = outer_pre;
            var alias = iv_out;
            for (0..5) |_| {
                if (cur_b.index() >= orig_n or consumed[cur_b.index()]) break :blk_z false;
                const c_insts = func.blocks.items[cur_b.index()].insts.items;
                var pk: usize = c_insts.len;
                var resolved = false;
                while (pk > 0) {
                    pk -= 1;
                    const pi = c_insts[pk];
                    if (pi == .const_i64 and pi.const_i64.dst == alias) {
                        break :blk_z (pi.const_i64.value == 0);
                    }
                    if (pi == .mov and pi.mov.dst == alias) {
                        alias = pi.mov.src;
                        continue;
                    }
                    for (pi.operands().defSlice()) |d| {
                        if (d == alias) {
                            resolved = true;
                            break;
                        }
                    }
                    if (resolved) break :blk_z false;
                }
                if (constOf(cv, alias)) |v| break :blk_z (v == 0);
                if (cur_b == .entry or preds[cur_b.index()].count != 1 or preds[cur_b.index()].p0 == cur_b) break :blk_z false;
                cur_b = preds[cur_b.index()].p0;
            }
            break :blk_z false;
        };
        if (!iv_out_zero) continue;

        // Validate `oh`: single def of `iv_in` (`const_i64 c` or `add_imm(iv_out, c)`), no other uses of `iv_in`,
        // zero defs of `iv_out`, pure/trap-free/call-free/renamable.
        const oh_insts = func.blocks.items[oh_i].insts.items;
        const ib_insts = func.blocks.items[ib_i].insts.items;
        const ol_insts = func.blocks.items[ol_i].insts.items;

        var iv_in_init_idx: ?usize = null;
        var iv_in_from_out = false;
        var iv_in_offset: usize = 0;
        var bad = false;
        for (oh_insts, 0..) |inst, ii| {
            const ops = inst.operands();
            var tb_buf: [2]MachIR.BlockId = undefined;
            if (ops.is_call or inst == .stack_addr or inst.trapBlocks(&tb_buf).len > 0 or ops.def_count > 1) {
                bad = true;
                break;
            }
            if (ops.def_count == 1) {
                var probe = inst;
                if (!setAnySingleDst(&probe, ops.defs[0])) {
                    bad = true;
                    break;
                }
            }
            for (ops.useSlice()) |u| {
                if (u == iv_in) {
                    bad = true;
                    break;
                }
            }
            if (bad) break;
            for (ops.defSlice()) |d| {
                if (d == iv_out) {
                    bad = true;
                    break;
                }
                if (d == iv_in) {
                    if (iv_in_init_idx != null) {
                        bad = true;
                        break;
                    }
                    if (inst == .const_i64 and inst.const_i64.value >= 0 and inst.const_i64.value <= ib_br.lim) {
                        iv_in_init_idx = ii;
                        iv_in_from_out = false;
                        iv_in_offset = @intCast(inst.const_i64.value);
                    } else if (inst == .add_imm and inst.add_imm.lhs == iv_out and inst.add_imm.imm <= ib_br.lim) {
                        iv_in_init_idx = ii;
                        iv_in_from_out = true;
                        iv_in_offset = @intCast(inst.add_imm.imm);
                    } else {
                        bad = true;
                        break;
                    }
                }
            }
            if (bad) break;
        }
        if (bad or iv_in_init_idx == null) continue;

        // Validate `ib`: single `+1` step on `iv_in`, no uses of `iv_in` after step, zero defs of `iv_out`, pure/renamable.
        var in_step_idx: ?usize = null;
        for (ib_insts, 0..) |inst, ii| {
            const ops = inst.operands();
            var tb_buf: [2]MachIR.BlockId = undefined;
            if (ops.is_call or inst == .stack_addr or inst.trapBlocks(&tb_buf).len > 0 or ops.def_count > 1) {
                bad = true;
                break;
            }
            if (ops.def_count == 1) {
                var probe = inst;
                if (!setAnySingleDst(&probe, ops.defs[0])) {
                    bad = true;
                    break;
                }
            }
            if (in_step_idx != null) {
                for (ops.useSlice()) |u| {
                    if (u == iv_in) {
                        bad = true;
                        break;
                    }
                }
                if (bad) break;
            }
            for (ops.defSlice()) |d| {
                if (d == iv_out) {
                    bad = true;
                    break;
                }
                if (d == iv_in) {
                    if (in_step_idx != null or inst != .add_imm or inst.add_imm.lhs != iv_in or inst.add_imm.imm != 1) {
                        bad = true;
                        break;
                    }
                    in_step_idx = ii;
                }
            }
            if (bad) break;
        }
        if (bad or in_step_idx == null) continue;

        // Validate `ol`: single `+1` step on `iv_out`, no uses of `iv_out` after step, no def/use of `iv_in`, pure/renamable.
        var out_step_idx: ?usize = null;
        for (ol_insts, 0..) |inst, ii| {
            const ops = inst.operands();
            var tb_buf: [2]MachIR.BlockId = undefined;
            if (ops.is_call or inst == .stack_addr or inst.trapBlocks(&tb_buf).len > 0 or ops.def_count > 1) {
                bad = true;
                break;
            }
            if (ops.def_count == 1) {
                var probe = inst;
                if (!setAnySingleDst(&probe, ops.defs[0])) {
                    bad = true;
                    break;
                }
            }
            for (ops.useSlice()) |u| {
                if (u == iv_in or (out_step_idx != null and u == iv_out)) {
                    bad = true;
                    break;
                }
            }
            if (bad) break;
            for (ops.defSlice()) |d| {
                if (d == iv_in) {
                    bad = true;
                    break;
                }
                if (d == iv_out) {
                    if (out_step_idx != null or inst != .add_imm or inst.add_imm.lhs != iv_out or inst.add_imm.imm != 1) {
                        bad = true;
                        break;
                    }
                    out_step_idx = ii;
                }
            }
            if (bad) break;
        }
        if (bad or out_step_idx == null) continue;

        // Compute total inner iterations and check unguarded invariant + instruction budget.
        var total_in_trips: usize = 0;
        var final_iv_in: i64 = @intCast(k_in);
        for (0..k_out) |i_val| {
            const j_start = if (iv_in_from_out) i_val + iv_in_offset else iv_in_offset;
            if (!guarded_inner and j_start >= k_in) {
                bad = true;
                break;
            }
            if (j_start < k_in) {
                total_in_trips += k_in - j_start;
                final_iv_in = @intCast(k_in);
            } else {
                final_iv_in = @intCast(j_start);
            }
        }
        if (bad or total_in_trips == 0) continue;
        const est_insts = k_out * (oh_insts.len + ol_insts.len) + total_in_trips * ib_insts.len;
        if (est_insts > 512) continue;

        // Find all VRegs defined in `{oh, ib, ol}` that are used anywhere outside `{oh, ib, ol}`.
        const orig_vc: usize = func.vreg_count;
        const def_in_nest = try allocator.alloc(bool, orig_vc);
        defer allocator.free(def_in_nest);
        @memset(def_in_nest, false);
        for ([_][]const MachIR.Inst{ oh_insts, ib_insts, ol_insts }) |slice| {
            for (slice) |inst| {
                for (inst.operands().defSlice()) |d| {
                    if (d.index() < orig_vc) def_in_nest[d.index()] = true;
                }
            }
        }
        const used_outside = try allocator.alloc(bool, orig_vc);
        defer allocator.free(used_outside);
        @memset(used_outside, false);
        for (func.blocks.items, 0..) |*blk, b_idx| {
            if (b_idx == oh_i or b_idx == ib_i or b_idx == ol_i) continue;
            for (blk.insts.items) |inst| {
                for (inst.operands().useSlice()) |u| {
                    if (u.index() < orig_vc) used_outside[u.index()] = true;
                }
            }
            for (blk.term.uses()) |u| {
                if (u != .none and u.index() < orig_vc) used_outside[u.index()] = true;
            }
        }

        // Check if `iv_out` or `iv_in` is ever needed as a non-index scalar value.
        const ivNeededNonIdx = struct {
            fn check(insts: []const MachIR.Inst, iv: MachIR.VReg, skip_idx: usize) bool {
                for (insts, 0..) |inst, ii| {
                    if (ii == skip_idx) continue;
                    if (inst == .load_mem_idx and inst.load_mem_idx.index == iv and inst.load_mem_idx.base != iv) continue;
                    if (inst == .store_mem_idx and inst.store_mem_idx.index == iv and inst.store_mem_idx.base != iv and inst.store_mem_idx.value != iv) continue;
                    for (inst.operands().useSlice()) |u| {
                        if (u == iv) return true;
                    }
                }
                return false;
            }
        }.check;
        const need_out_const = ivNeededNonIdx(oh_insts, iv_out, iv_in_init_idx.?) or
            ivNeededNonIdx(ib_insts, iv_out, in_step_idx.?) or
            ivNeededNonIdx(ol_insts, iv_out, out_step_idx.?);
        const need_in_const = ivNeededNonIdx(ib_insts, iv_in, in_step_idx.?);

        // Emit fully unrolled SSA straight-line block with exact `cur_val` threading.
        const cur_val = try allocator.alloc(MachIR.VReg, orig_vc);
        defer allocator.free(cur_val);
        for (0..orig_vc) |vi| cur_val[vi] = @fromBackingInt(@as(u32, @intCast(vi)));

        const MapCtx = struct {
            cur: []const MachIR.VReg,
            fn map(self: @This(), vr: MachIR.VReg) MachIR.VReg {
                if (vr == .none or vr.index() >= self.cur.len) return vr;
                return self.cur[vr.index()];
            }
        };

        var unrolled = std.ArrayList(MachIR.Inst).empty;
        errdefer unrolled.deinit(func.allocator);
        try unrolled.ensureTotalCapacity(func.allocator, est_insts + 16);

        const emitMapped = struct {
            fn emit(
                f: *MachIR.Func,
                out_list: *std.ArrayList(MachIR.Inst),
                cv_map: []MachIR.VReg,
                raw_inst: MachIR.Inst,
                iv_o: MachIR.VReg,
                o_val: usize,
                iv_i: ?MachIR.VReg,
                i_val: usize,
            ) Allocator.Error!void {
                var inst = raw_inst;
                if (inst == .load_mem_idx) {
                    const l = inst.load_mem_idx;
                    if (l.index == iv_o and l.base != iv_o) {
                        inst = .{ .load_mem = .{
                            .dst = l.dst,
                            .base = l.base,
                            .offset_bytes = @intCast(o_val << l.scale),
                            .kind = l.kind,
                        } };
                    } else if (iv_i != null and l.index == iv_i.? and l.base != iv_i.?) {
                        inst = .{ .load_mem = .{
                            .dst = l.dst,
                            .base = l.base,
                            .offset_bytes = @intCast(i_val << l.scale),
                            .kind = l.kind,
                        } };
                    }
                } else if (inst == .store_mem_idx) {
                    const s = inst.store_mem_idx;
                    if (s.index == iv_o and s.base != iv_o and s.value != iv_o) {
                        inst = .{ .store_mem = .{
                            .base = s.base,
                            .offset_bytes = @intCast(o_val << s.scale),
                            .value = s.value,
                            .kind = s.kind,
                        } };
                    } else if (iv_i != null and s.index == iv_i.? and s.base != iv_i.? and s.value != iv_i.?) {
                        inst = .{ .store_mem = .{
                            .base = s.base,
                            .offset_bytes = @intCast(i_val << s.scale),
                            .value = s.value,
                            .kind = s.kind,
                        } };
                    }
                }
                const mctx = MapCtx{ .cur = cv_map };
                rewriteInstUsesFn(&inst, mctx, MapCtx.map);
                const ops = inst.operands();
                if (ops.def_count == 1) {
                    const orig_d = ops.defs[0];
                    const fresh_d = try newVRegLike(f, orig_d);
                    const ok = setAnySingleDst(&inst, fresh_d);
                    std.debug.assert(ok);
                    if (orig_d.index() < cv_map.len) cv_map[orig_d.index()] = fresh_d;
                }
                try out_list.append(f.allocator, inst);
            }
        }.emit;

        for (0..k_out) |i_val| {
            if (need_out_const) {
                const c_vr = func.newVReg();
                try unrolled.append(func.allocator, .{ .const_i64 = .{ .dst = c_vr, .value = @intCast(i_val) } });
                cur_val[iv_out.index()] = c_vr;
            }
            for (oh_insts, 0..) |inst, ii| {
                if (ii == iv_in_init_idx.?) continue;
                try emitMapped(func, &unrolled, cur_val, inst, iv_out, i_val, null, 0);
            }
            const j_start = if (iv_in_from_out) i_val + iv_in_offset else iv_in_offset;
            if (j_start < k_in) {
                for (j_start..k_in) |j_val| {
                    if (need_in_const) {
                        const j_vr = func.newVReg();
                        try unrolled.append(func.allocator, .{ .const_i64 = .{ .dst = j_vr, .value = @intCast(j_val) } });
                        cur_val[iv_in.index()] = j_vr;
                    }
                    for (ib_insts, 0..) |inst, ii| {
                        if (ii == in_step_idx.?) continue;
                        try emitMapped(func, &unrolled, cur_val, inst, iv_out, i_val, iv_in, j_val);
                    }
                }
            }
            for (ol_insts, 0..) |inst, ii| {
                if (ii == out_step_idx.?) continue;
                try emitMapped(func, &unrolled, cur_val, inst, iv_out, i_val, null, 0);
            }
        }

        // Restore live-out VRegs used outside `{oh, ib, ol}`.
        for (0..orig_vc) |vi| {
            if (!def_in_nest[vi] or !used_outside[vi]) continue;
            const orig_v: MachIR.VReg = @fromBackingInt(@as(u32, @intCast(vi)));
            if (orig_v == iv_out) {
                try unrolled.append(func.allocator, .{ .const_i64 = .{ .dst = iv_out, .value = @intCast(k_out) } });
            } else if (orig_v == iv_in) {
                try unrolled.append(func.allocator, .{ .const_i64 = .{ .dst = iv_in, .value = final_iv_in } });
            } else if (cur_val[vi] != orig_v) {
                switch (func.vregClass(orig_v)) {
                    .gpr => try unrolled.append(func.allocator, .{ .mov = .{ .dst = orig_v, .src = cur_val[vi] } }),
                    .fpr => try unrolled.append(func.allocator, .{ .fmov = .{ .dst = orig_v, .src = cur_val[vi] } }),
                    .vec128 => try unrolled.append(func.allocator, .{ .vmov = .{ .dst = orig_v, .src = cur_val[vi] } }),
                }
            }
        }

        func.blocks.items[oh_i].insts.deinit(func.allocator);
        func.blocks.items[oh_i].insts = unrolled;
        func.blocks.items[oh_i].term = .{ .jump = oe_bid };

        func.blocks.items[ib_i].insts.clearRetainingCapacity();
        func.blocks.items[ib_i].term = .{ .trap = 0 };
        func.blocks.items[ol_i].insts.clearRetainingCapacity();
        func.blocks.items[ol_i].term = .{ .trap = 0 };

        consumed[oh_i] = true;
        consumed[ib_i] = true;
        consumed[ol_i] = true;
    }
}

/// Shared exact non-loop `allocate_with_refcount` provenance analysis using a flat
/// constant-allocation lattice `{ 0 = top, 1..64 = unique alloc_id, CONFLICT = bottom }`.
/// Propagates across arbitrary `mov` join-param cycles (including loop back-edges), proving
/// exact disjointness of non-escaping fresh allocations even when `def_count > 1`.
const FreshAllocOrigin = struct {
    def_blk: u32,
    def_idx: usize,
};

const max_fresh_allocs: usize = 64;

fn computeFreshAllocProvenance(
    allocator: Allocator,
    func: *const MachIR.Func,
    sched: *const Schedule.Layout,
    origins_out: *[max_fresh_allocs]FreshAllocOrigin,
    vreg_alloc_out: []u32,
) Allocator.Error!usize {
    const nblocks = func.blocks.items.len;
    const vc = vreg_alloc_out.len;
    @memset(vreg_alloc_out, 0);
    if (nblocks == 0 or vc == 0) return 0;

    const conflict: u32 = std.math.maxInt(u32);
    const meet = struct {
        fn run(cur: u32, inc: u32) u32 {
            if (inc == 0) return cur;
            if (cur == 0) return inc;
            if (cur == inc) return cur;
            return conflict;
        }
    }.run;

    // Function parameters come from caller -> bottom (`conflict`).
    for (func.params.items) |p| {
        if (p.index() < vc) vreg_alloc_out[p.index()] = conflict;
    }

    var num_allocs: usize = 0;
    const has_any_def = try allocator.alloc(bool, vc);
    defer allocator.free(has_any_def);
    @memset(has_any_def, false);
    const vis = try allocator.alloc(bool, nblocks);
    defer allocator.free(vis);
    const bfs = try allocator.alloc(u32, nblocks);
    defer allocator.free(bfs);

    // Exact cycle check (handles both natural loops and irreducible CFGs): `bi` executes at most
    // once per function invocation iff `bi` is not reachable from any of its own CFG successors.
    const canReachSelf = struct {
        fn check(f: *const MachIR.Func, target: usize, visited: []bool, queue: []u32) bool {
            const nb = f.blocks.items.len;
            @memset(visited, false);
            var qh: usize = 0;
            var qt: usize = 0;
            const enqueue = struct {
                fn push(s: MachIR.BlockId, tgt: usize, n_b: usize, v: []bool, q: []u32, tail: *usize) bool {
                    const si = s.index();
                    if (si == tgt) return true;
                    if (si < n_b and !v[si]) {
                        v[si] = true;
                        q[tail.*] = @intCast(si);
                        tail.* += 1;
                    }
                    return false;
                }
            }.push;

            var sbuf: [2]MachIR.BlockId = undefined;
            for (f.termSuccs(f.blocks.items[target].term, &sbuf)) |s| {
                if (enqueue(s, target, nb, visited, queue, &qt)) return true;
            }
            if (f.blocks.items[target].term == .jump_table) {
                const jt = f.blocks.items[target].term.jump_table;
                for (f.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                    if (enqueue(s, target, nb, visited, queue, &qt)) return true;
                }
            }
            var tbuf: [2]MachIR.BlockId = undefined;
            for (f.blocks.items[target].insts.items) |inst| {
                for (inst.trapBlocks(&tbuf)) |tb| {
                    if (enqueue(tb, target, nb, visited, queue, &qt)) return true;
                }
            }

            while (qh < qt) : (qh += 1) {
                const cur = queue[qh];
                for (f.termSuccs(f.blocks.items[cur].term, &sbuf)) |s| {
                    if (enqueue(s, target, nb, visited, queue, &qt)) return true;
                }
                if (f.blocks.items[cur].term == .jump_table) {
                    const jt = f.blocks.items[cur].term.jump_table;
                    for (f.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                        if (enqueue(s, target, nb, visited, queue, &qt)) return true;
                    }
                }
                for (f.blocks.items[cur].insts.items) |inst| {
                    for (inst.trapBlocks(&tbuf)) |tb| {
                        if (enqueue(tb, target, nb, visited, queue, &qt)) return true;
                    }
                }
            }
            return false;
        }
    }.check;

    // Pass 0: seed acyclic (at-most-once) `allocate_with_refcount` results; mark all non-`mov` defs `conflict`.
    for (sched.block_order) |bid| {
        const bi = bid.index();
        var blk_once_checked = false;
        var blk_executes_once = false;
        for (func.blocks.items[bi].insts.items, 0..) |inst, ii| {
            if (inst == .call_builtin and inst.call_builtin.builtin_fn == .allocate_with_refcount and inst.call_builtin.ret_count >= 1) {
                const r0 = inst.call_builtin.rets[0];
                if (r0 != .none and r0.index() < vc) {
                    has_any_def[r0.index()] = true;
                    if (!blk_once_checked) {
                        blk_once_checked = true;
                        blk_executes_once = sched.loop_depth[bi] == 0 and !canReachSelf(func, bi, vis, bfs);
                    }
                    if (blk_executes_once and num_allocs < max_fresh_allocs) {
                        origins_out[num_allocs] = .{ .def_blk = @intCast(bi), .def_idx = ii };
                        num_allocs += 1;
                        vreg_alloc_out[r0.index()] = meet(vreg_alloc_out[r0.index()], @intCast(num_allocs));
                    } else {
                        vreg_alloc_out[r0.index()] = conflict;
                    }
                }
                if (inst.call_builtin.ret_count >= 2) {
                    const r1 = inst.call_builtin.rets[1];
                    if (r1 != .none and r1.index() < vc) {
                        has_any_def[r1.index()] = true;
                        vreg_alloc_out[r1.index()] = conflict;
                    }
                }
            } else if (inst == .mov) {
                if (inst.mov.dst.index() < vc) has_any_def[inst.mov.dst.index()] = true;
            } else {
                for (inst.operands().defSlice()) |d| {
                    if (d.index() < vc) {
                        has_any_def[d.index()] = true;
                        vreg_alloc_out[d.index()] = conflict;
                    }
                }
            }
        }
    }
    if (num_allocs == 0) {
        @memset(vreg_alloc_out, 0);
        return 0;
    }

    // Any undef/implicit VReg is conservatively `conflict`.
    for (0..vc) |vi| {
        if (!has_any_def[vi] and vreg_alloc_out[vi] == 0) vreg_alloc_out[vi] = conflict;
    }

    // Propagate across all `mov` instructions (including loop back-edge join copies) to exact fixed point
    // (lattice height is 2 per VReg: 0 -> alloc_id -> conflict, so guaranteed to terminate).
    while (true) {
        var changed = false;
        for (sched.block_order) |bid| {
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                if (inst == .mov) {
                    const d = inst.mov.dst;
                    const s = inst.mov.src;
                    if (d == s or d.index() >= vc or s.index() >= vc) continue;
                    const next = meet(vreg_alloc_out[d.index()], vreg_alloc_out[s.index()]);
                    if (next != vreg_alloc_out[d.index()]) {
                        vreg_alloc_out[d.index()] = next;
                        changed = true;
                    }
                }
            }
        }
        if (!changed) break;
    }

    for (vreg_alloc_out) |*slot| {
        if (slot.* == conflict) slot.* = 0;
    }
    return num_allocs;
}

/// Exact intra-block constant-offset load forwarding and dead-store elimination
/// over proven disjoint bases (fresh non-escaping `allocate_with_refcount` calls
/// outside loops, plus exact same-base constant offsets).
fn forwardDisjointConstantOffsets(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const nblocks = func.blocks.items.len;
    const vc: usize = func.vreg_count;
    if (nblocks == 0 or vc == 0) return;

    // Fast-skip: check if any non-cold block has >= 4 constant-offset `load_mem`/`store_mem`.
    var any_candidate = false;
    for (func.blocks.items) |*blk| {
        if (blk.is_cold or blk.insts.items.len < 4) continue;
        var mem_cnt: usize = 0;
        for (blk.insts.items) |inst| {
            if (inst == .load_mem or inst == .store_mem) {
                mem_cnt += 1;
                if (mem_cnt >= 4) {
                    any_candidate = true;
                    break;
                }
            }
        }
        if (any_candidate) break;
    }
    if (!any_candidate) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    // Build reverse-CFG adjacency list for exact path-scoped escape checks.
    const pred_counts = try allocator.alloc(u32, nblocks);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
            if (s.index() < nblocks) pred_counts[s.index()] += 1;
        }
        if (func.blocks.items[pi].term == .jump_table) {
            const jt = func.blocks.items[pi].term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                if (s.index() < nblocks) pred_counts[s.index()] += 1;
            }
        }
        var tbuf_c: [2]MachIR.BlockId = undefined;
        for (func.blocks.items[pi].insts.items) |inst| {
            for (inst.trapBlocks(&tbuf_c)) |tb| {
                if (tb.index() < nblocks) pred_counts[tb.index()] += 1;
            }
        }
    }
    const pred_offs = try allocator.alloc(u32, nblocks + 1);
    defer allocator.free(pred_offs);
    var total_preds: u32 = 0;
    for (0..nblocks) |bi| {
        pred_offs[bi] = total_preds;
        total_preds += pred_counts[bi];
    }
    pred_offs[nblocks] = total_preds;
    const pred_list = try allocator.alloc(u32, total_preds);
    defer allocator.free(pred_list);
    const pred_fill = try allocator.alloc(u32, nblocks);
    defer allocator.free(pred_fill);
    @memcpy(pred_fill, pred_offs[0..nblocks]);
    for (sched.block_order) |pbid| {
        const pi: u32 = @intCast(pbid.index());
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
            if (s.index() < nblocks) {
                pred_list[pred_fill[s.index()]] = pi;
                pred_fill[s.index()] += 1;
            }
        }
        if (func.blocks.items[pi].term == .jump_table) {
            const jt = func.blocks.items[pi].term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                if (s.index() < nblocks) {
                    pred_list[pred_fill[s.index()]] = pi;
                    pred_fill[s.index()] += 1;
                }
            }
        }
        var tbuf_f: [2]MachIR.BlockId = undefined;
        for (func.blocks.items[pi].insts.items) |inst| {
            for (inst.trapBlocks(&tbuf_f)) |tb| {
                if (tb.index() < nblocks) {
                    pred_list[pred_fill[tb.index()]] = pi;
                    pred_fill[tb.index()] += 1;
                }
            }
        }
    }

    const max_allocs = max_fresh_allocs;
    var origins: [max_allocs]FreshAllocOrigin = undefined;
    const vreg_alloc = try allocator.alloc(u32, vc);
    defer allocator.free(vreg_alloc);
    const num_allocs = try computeFreshAllocProvenance(allocator, func, &sched, &origins, vreg_alloc);

    const can_reach = try allocator.alloc(bool, nblocks);
    defer allocator.free(can_reach);
    const bfs_q = try allocator.alloc(u32, nblocks);
    defer allocator.free(bfs_q);

    const KnownMem = struct {
        base: MachIR.VReg,
        alloc_id: u32,
        offset_bytes: i32,
        kind: MachIR.MemKind,
        val_vr: MachIR.VReg,
        pending_store_idx: ?usize,
        from_store: bool,
    };
    var entries = std.ArrayList(KnownMem).empty;
    defer entries.deinit(allocator);
    var dead_stores = std.ArrayList(bool).empty;
    defer dead_stores.deinit(allocator);

    const MemHelpers = struct {
        fn sameBase(a_base: MachIR.VReg, a_id: u32, b_base: MachIR.VReg, b_id: u32) bool {
            if (a_id != 0 or b_id != 0) return a_id != 0 and a_id == b_id;
            return a_base == b_base;
        }
        fn disjointBase(a_base: MachIR.VReg, a_id: u32, b_base: MachIR.VReg, b_id: u32) bool {
            if (sameBase(a_base, a_id, b_base, b_id)) return false;
            return a_id != 0 or b_id != 0;
        }
        fn rangesOverlap(off1: i32, sz1: u32, off2: i32, sz2: u32) bool {
            const s1: i64 = off1;
            const e1: i64 = s1 + @as(i64, sz1);
            const s2: i64 = off2;
            const e2: i64 = s2 + @as(i64, sz2);
            return s1 < e2 and s2 < e1;
        }
        fn useEscapes(inst: MachIR.Inst, u: MachIR.VReg, v_alloc: []const u32, id: u32) bool {
            if (inst == .load_mem) return inst.load_mem.base != u;
            if (inst == .store_mem) return inst.store_mem.base != u or inst.store_mem.value == u;
            if (inst == .load_mem_idx) return inst.load_mem_idx.base != u or inst.load_mem_idx.index == u;
            if (inst == .store_mem_idx) return inst.store_mem_idx.base != u or inst.store_mem_idx.index == u or inst.store_mem_idx.value == u;
            if (inst == .vload128) return inst.vload128.base != u;
            if (inst == .vstore128) return inst.vstore128.base != u or inst.vstore128.value == u;
            if (inst == .mov) {
                const m = inst.mov;
                return !(m.src == u and m.dst.index() < v_alloc.len and v_alloc[m.dst.index()] == id);
            }
            if (inst == .cmp or inst == .cmp_imm) return false;
            return true;
        }
        fn termEscapes(term: MachIR.Terminator) bool {
            return switch (term) {
                .branch_nz, .branch_cmp, .branch_cmp_imm => false,
                .jump, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => true,
            };
        }
    };

    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        if (blk.is_cold or blk.insts.items.len < 4) continue;

        var mem_cnt: usize = 0;
        for (blk.insts.items) |inst| {
            if (inst == .load_mem or inst == .store_mem) mem_cnt += 1;
        }
        if (mem_cnt < 4) continue;

        // Compute which `alloc_id`s are proven non-escaping on all paths to `bid`.
        var valid_alloc: [max_allocs + 1]bool = @splat(false);
        if (num_allocs > 0) {
            @memset(can_reach, false);
            can_reach[bi] = true;
            bfs_q[0] = @intCast(bi);
            var qh: usize = 0;
            var qt: usize = 1;
            while (qh < qt) : (qh += 1) {
                const cur = bfs_q[qh];
                for (pred_list[pred_offs[cur]..pred_offs[cur + 1]]) |p| {
                    if (!can_reach[p]) {
                        can_reach[p] = true;
                        bfs_q[qt] = p;
                        qt += 1;
                    }
                }
            }

            for (0..num_allocs) |ai| {
                const id: u32 = @intCast(ai + 1);
                if (!can_reach[origins[ai].def_blk]) continue;
                var ok = true;
                for (0..qt) |qi| {
                    const r = bfs_q[qi];
                    const r_blk = &func.blocks.items[r];
                    const start_ii: usize = if (r == origins[ai].def_blk) origins[ai].def_idx + 1 else 0;
                    for (r_blk.insts.items[start_ii..]) |inst| {
                        for (inst.operands().useSlice()) |u| {
                            if (u.index() < vc and vreg_alloc[u.index()] == id) {
                                if (MemHelpers.useEscapes(inst, u, vreg_alloc, id)) {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if (!ok) break;
                    }
                    if (!ok) break;
                    if (r != bi) {
                        for (r_blk.term.uses()) |u| {
                            if (u != .none and u.index() < vc and vreg_alloc[u.index()] == id and MemHelpers.termEscapes(r_blk.term)) {
                                ok = false;
                                break;
                            }
                        }
                        if (!ok) break;
                    }
                }
                valid_alloc[id] = ok;
            }
        }

        const effectiveAlloc = struct {
            fn get(vr: MachIR.VReg, v_alloc: []const u32, valid: *const [max_allocs + 1]bool) u32 {
                if (vr.index() >= v_alloc.len) return 0;
                const id = v_alloc[vr.index()];
                return if (id != 0 and valid[id]) id else 0;
            }
        }.get;

        entries.clearRetainingCapacity();
        dead_stores.clearRetainingCapacity();
        try dead_stores.resize(allocator, blk.insts.items.len);
        @memset(dead_stores.items, false);
        var any_dead_store = false;

        for (blk.insts.items, 0..) |*inst_ptr, ii| {
            const inst = inst_ptr.*;
            if (inst == .load_mem) {
                const l = inst.load_mem;
                const l_id = effectiveAlloc(l.base, vreg_alloc, &valid_alloc);
                var hit_val: ?MachIR.VReg = null;
                for (entries.items) |e| {
                    // Store-to-load plain `mov` forwarding is only exact for full-width kinds
                    // (`.u64`, `.f32`, `.f64`); narrow integer stores require truncation + zero/sign-extension
                    // on load. Load-to-load forwarding is exact for all kinds since the first load extended.
                    const can_fwd = !e.from_store or (l.kind == .u64 or l.kind == .f32 or l.kind == .f64);
                    if (can_fwd and MemHelpers.sameBase(e.base, e.alloc_id, l.base, l_id) and
                        e.offset_bytes == l.offset_bytes and e.kind == l.kind)
                    {
                        hit_val = e.val_vr;
                        break;
                    }
                }
                if (hit_val) |hv| {
                    if (func.vregClass(l.dst) == func.vregClass(hv)) {
                        inst_ptr.* = switch (func.vregClass(l.dst)) {
                            .gpr => .{ .mov = .{ .dst = l.dst, .src = hv } },
                            .fpr => .{ .fmov = .{ .dst = l.dst, .src = hv } },
                            .vec128 => .{ .vmov = .{ .dst = l.dst, .src = hv } },
                        };
                        var ei: usize = entries.items.len;
                        while (ei > 0) {
                            ei -= 1;
                            if (entries.items[ei].val_vr == l.dst or entries.items[ei].base == l.dst) {
                                _ = entries.swapRemove(ei);
                            }
                        }
                        continue;
                    }
                }
                for (entries.items) |*e| {
                    if (e.pending_store_idx == null) continue;
                    if (MemHelpers.disjointBase(e.base, e.alloc_id, l.base, l_id)) continue;
                    if (MemHelpers.sameBase(e.base, e.alloc_id, l.base, l_id) and
                        !MemHelpers.rangesOverlap(e.offset_bytes, e.kind.byteSize(), l.offset_bytes, l.kind.byteSize()))
                    {
                        continue;
                    }
                    e.pending_store_idx = null;
                }
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    const e = entries.items[ei];
                    const same_slot = MemHelpers.sameBase(e.base, e.alloc_id, l.base, l_id) and
                        e.offset_bytes == l.offset_bytes and e.kind == l.kind;
                    if (e.val_vr == l.dst or e.base == l.dst or same_slot) {
                        _ = entries.swapRemove(ei);
                    }
                }
                // Never cache `[base + off] == dst` when `dst == base` (e.g. `p = p->next`),
                // because `base` now holds the NEW pointer rather than the address loaded from.
                if (l.dst != l.base and entries.items.len < 128) {
                    try entries.append(allocator, .{
                        .base = l.base,
                        .alloc_id = l_id,
                        .offset_bytes = l.offset_bytes,
                        .kind = l.kind,
                        .val_vr = l.dst,
                        .pending_store_idx = null,
                        .from_store = false,
                    });
                }
            } else if (inst == .store_mem) {
                const s = inst.store_mem;
                const s_id = effectiveAlloc(s.base, vreg_alloc, &valid_alloc);
                var updated = false;
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    const e = &entries.items[ei];
                    if (MemHelpers.sameBase(e.base, e.alloc_id, s.base, s_id)) {
                        if (e.offset_bytes == s.offset_bytes and e.kind == s.kind) {
                            if (e.pending_store_idx) |prev_si| {
                                dead_stores.items[prev_si] = true;
                                any_dead_store = true;
                            }
                            e.val_vr = s.value;
                            e.pending_store_idx = ii;
                            e.from_store = true;
                            updated = true;
                        } else if (MemHelpers.rangesOverlap(e.offset_bytes, e.kind.byteSize(), s.offset_bytes, s.kind.byteSize())) {
                            _ = entries.swapRemove(ei);
                        }
                    } else if (!MemHelpers.disjointBase(e.base, e.alloc_id, s.base, s_id)) {
                        _ = entries.swapRemove(ei);
                    }
                }
                if (!updated and entries.items.len < 128) {
                    try entries.append(allocator, .{
                        .base = s.base,
                        .alloc_id = s_id,
                        .offset_bytes = s.offset_bytes,
                        .kind = s.kind,
                        .val_vr = s.value,
                        .pending_store_idx = ii,
                        .from_store = true,
                    });
                }
            } else if (inst == .load_mem_idx) {
                const l = inst.load_mem_idx;
                const l_id = effectiveAlloc(l.base, vreg_alloc, &valid_alloc);
                for (entries.items) |*e| {
                    if (e.pending_store_idx != null and !MemHelpers.disjointBase(e.base, e.alloc_id, l.base, l_id)) {
                        e.pending_store_idx = null;
                    }
                }
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    if (entries.items[ei].val_vr == l.dst or entries.items[ei].base == l.dst) {
                        _ = entries.swapRemove(ei);
                    }
                }
            } else if (inst == .vload128) {
                const l = inst.vload128;
                const l_id = effectiveAlloc(l.base, vreg_alloc, &valid_alloc);
                for (entries.items) |*e| {
                    if (e.pending_store_idx == null) continue;
                    if (MemHelpers.disjointBase(e.base, e.alloc_id, l.base, l_id)) continue;
                    if (MemHelpers.sameBase(e.base, e.alloc_id, l.base, l_id) and
                        !MemHelpers.rangesOverlap(e.offset_bytes, e.kind.byteSize(), l.offset_bytes, 16))
                    {
                        continue;
                    }
                    e.pending_store_idx = null;
                }
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    if (entries.items[ei].val_vr == l.dst or entries.items[ei].base == l.dst) {
                        _ = entries.swapRemove(ei);
                    }
                }
            } else if (inst == .store_mem_idx) {
                const s = inst.store_mem_idx;
                const s_id = effectiveAlloc(s.base, vreg_alloc, &valid_alloc);
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    if (!MemHelpers.disjointBase(entries.items[ei].base, entries.items[ei].alloc_id, s.base, s_id)) {
                        _ = entries.swapRemove(ei);
                    }
                }
            } else if (inst == .vstore128) {
                const s = inst.vstore128;
                const s_id = effectiveAlloc(s.base, vreg_alloc, &valid_alloc);
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    const e = entries.items[ei];
                    if (MemHelpers.disjointBase(e.base, e.alloc_id, s.base, s_id)) continue;
                    if (MemHelpers.sameBase(e.base, e.alloc_id, s.base, s_id) and
                        !MemHelpers.rangesOverlap(e.offset_bytes, e.kind.byteSize(), s.offset_bytes, 16))
                    {
                        continue;
                    }
                    _ = entries.swapRemove(ei);
                }
            } else if (inst == .load64) {
                const l = inst.load64;
                for (entries.items) |*e| e.pending_store_idx = null;
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    if (entries.items[ei].val_vr == l.dst or entries.items[ei].base == l.dst) {
                        _ = entries.swapRemove(ei);
                    }
                }
            } else if (inst == .load_stack or inst == .load_caller_arg) {
                const dst_vr = if (inst == .load_stack) inst.load_stack.dst else inst.load_caller_arg.dst;
                for (entries.items) |*e| {
                    if (e.alloc_id == 0) e.pending_store_idx = null;
                }
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    if (entries.items[ei].val_vr == dst_vr or entries.items[ei].base == dst_vr) {
                        _ = entries.swapRemove(ei);
                    }
                }
            } else if (inst == .store_stack) {
                var ei: usize = entries.items.len;
                while (ei > 0) {
                    ei -= 1;
                    if (entries.items[ei].alloc_id == 0) _ = entries.swapRemove(ei);
                }
            } else if (inst == .store64 or inst == .mem_copy or inst.operands().is_call) {
                entries.clearRetainingCapacity();
            } else {
                var tb_buf: [2]MachIR.BlockId = undefined;
                if (inst.trapBlocks(&tb_buf).len > 0) {
                    for (entries.items) |*e| e.pending_store_idx = null;
                }
                const ops = inst.operands();
                if (ops.def_count > 0) {
                    var ei: usize = entries.items.len;
                    while (ei > 0) {
                        ei -= 1;
                        var hit = false;
                        for (ops.defSlice()) |d| {
                            if (entries.items[ei].val_vr == d or entries.items[ei].base == d) {
                                hit = true;
                                break;
                            }
                        }
                        if (hit) _ = entries.swapRemove(ei);
                    }
                }
            }
        }

        if (any_dead_store) {
            var old_def_idx: [max_allocs]usize = undefined;
            for (0..num_allocs) |ai| old_def_idx[ai] = origins[ai].def_idx;
            var write_idx: usize = 0;
            for (blk.insts.items, 0..) |inst, ii| {
                if (!dead_stores.items[ii]) {
                    for (0..num_allocs) |ai| {
                        if (origins[ai].def_blk == bi and old_def_idx[ai] == ii) {
                            origins[ai].def_idx = write_idx;
                        }
                    }
                    blk.insts.items[write_idx] = inst;
                    write_idx += 1;
                }
            }
            blk.insts.shrinkRetainingCapacity(write_idx);
        }
    }
}

/// General 2-wide `f64x2` SLP vectorizer for straight-line basic blocks containing
/// independent isomorphic `f64` `fdiv`/`fsqrt` expression trees (strict IEEE-754:
/// exact lane-wise `fadd`/`fsub`/`fmul`/`fdiv`/`fneg`/`fabs`/`fsqrt`, no FMA contraction,
/// no FP reassociation; scalar accumulation order outside paired trees is preserved verbatim).
fn slpVectorizeF64Pairs(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const nblocks = func.blocks.items.len;
    const orig_vc: usize = func.vreg_count;
    if (nblocks == 0 or orig_vc == 0) return;

    // Fast-skip: check if any non-cold block has >= 2 `f64` fdiv/fsqrt ops.
    var any_candidate = false;
    for (func.blocks.items) |*blk| {
        if (blk.is_cold or blk.insts.items.len < 4) continue;
        var expensive_fp: usize = 0;
        for (blk.insts.items) |inst| {
            if ((inst == .fdiv and !inst.fdiv.is_f32) or (inst == .fsqrt and !inst.fsqrt.is_f32)) {
                expensive_fp += 1;
                if (expensive_fp >= 2) {
                    any_candidate = true;
                    break;
                }
            }
        }
        if (any_candidate) break;
    }
    if (!any_candidate) return;

    const dc = try allocator.alloc(u32, orig_vc);
    defer allocator.free(dc);
    const cv = try allocator.alloc(?i64, orig_vc);
    defer allocator.free(cv);
    const cs = try allocator.alloc(?MachIR.VReg, orig_vc);
    defer allocator.free(cs);
    try analyzeSingleDefs(allocator, func, dc, cv, cs);

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const pred_counts = try allocator.alloc(u32, nblocks);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
            if (s.index() < nblocks) pred_counts[s.index()] += 1;
        }
        if (func.blocks.items[pi].term == .jump_table) {
            const jt = func.blocks.items[pi].term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                if (s.index() < nblocks) pred_counts[s.index()] += 1;
            }
        }
        var tbuf_c: [2]MachIR.BlockId = undefined;
        for (func.blocks.items[pi].insts.items) |inst| {
            for (inst.trapBlocks(&tbuf_c)) |tb| {
                if (tb.index() < nblocks) pred_counts[tb.index()] += 1;
            }
        }
    }
    const pred_offs = try allocator.alloc(u32, nblocks + 1);
    defer allocator.free(pred_offs);
    var total_preds: u32 = 0;
    for (0..nblocks) |bi| {
        pred_offs[bi] = total_preds;
        total_preds += pred_counts[bi];
    }
    pred_offs[nblocks] = total_preds;
    const pred_list = try allocator.alloc(u32, total_preds);
    defer allocator.free(pred_list);
    const pred_fill = try allocator.alloc(u32, nblocks);
    defer allocator.free(pred_fill);
    @memcpy(pred_fill, pred_offs[0..nblocks]);
    for (sched.block_order) |pbid| {
        const pi: u32 = @intCast(pbid.index());
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
            if (s.index() < nblocks) {
                pred_list[pred_fill[s.index()]] = pi;
                pred_fill[s.index()] += 1;
            }
        }
        if (func.blocks.items[pi].term == .jump_table) {
            const jt = func.blocks.items[pi].term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                if (s.index() < nblocks) {
                    pred_list[pred_fill[s.index()]] = pi;
                    pred_fill[s.index()] += 1;
                }
            }
        }
        var tbuf_f: [2]MachIR.BlockId = undefined;
        for (func.blocks.items[pi].insts.items) |inst| {
            for (inst.trapBlocks(&tbuf_f)) |tb| {
                if (tb.index() < nblocks) {
                    pred_list[pred_fill[tb.index()]] = pi;
                    pred_fill[tb.index()] += 1;
                }
            }
        }
    }

    const max_allocs = max_fresh_allocs;
    var origins: [max_allocs]FreshAllocOrigin = undefined;
    const vreg_alloc = try allocator.alloc(u32, orig_vc);
    defer allocator.free(vreg_alloc);
    const num_allocs = try computeFreshAllocProvenance(allocator, func, &sched, &origins, vreg_alloc);

    const SlpOp = enum { fadd, fsub, fmul, fdiv, fneg, fabs, fsqrt };
    const SlpInstInfo = struct {
        op: SlpOp,
        dst: MachIR.VReg,
        lhs: MachIR.VReg,
        rhs: MachIR.VReg, // .none for unary ops
        is_unary: bool,
    };
    const SlpHelpers = struct {
        fn decodeF64(inst: MachIR.Inst) ?SlpInstInfo {
            if (inst == .fadd and !inst.fadd.is_f32) return .{ .op = .fadd, .dst = inst.fadd.dst, .lhs = inst.fadd.lhs, .rhs = inst.fadd.rhs, .is_unary = false };
            if (inst == .fsub and !inst.fsub.is_f32) return .{ .op = .fsub, .dst = inst.fsub.dst, .lhs = inst.fsub.lhs, .rhs = inst.fsub.rhs, .is_unary = false };
            if (inst == .fmul and !inst.fmul.is_f32) return .{ .op = .fmul, .dst = inst.fmul.dst, .lhs = inst.fmul.lhs, .rhs = inst.fmul.rhs, .is_unary = false };
            if (inst == .fdiv and !inst.fdiv.is_f32) return .{ .op = .fdiv, .dst = inst.fdiv.dst, .lhs = inst.fdiv.lhs, .rhs = inst.fdiv.rhs, .is_unary = false };
            if (inst == .fneg and !inst.fneg.is_f32) return .{ .op = .fneg, .dst = inst.fneg.dst, .lhs = inst.fneg.src, .rhs = .none, .is_unary = true };
            if (inst == .fabs and !inst.fabs.is_f32) return .{ .op = .fabs, .dst = inst.fabs.dst, .lhs = inst.fabs.src, .rhs = .none, .is_unary = true };
            if (inst == .fsqrt and !inst.fsqrt.is_f32) return .{ .op = .fsqrt, .dst = inst.fsqrt.dst, .lhs = inst.fsqrt.src, .rhs = .none, .is_unary = true };
            return null;
        }
        fn useEscapes(inst: MachIR.Inst, u: MachIR.VReg, v_alloc: []const u32, id: u32) bool {
            if (inst == .load_mem) return inst.load_mem.base != u;
            if (inst == .store_mem) return inst.store_mem.base != u or inst.store_mem.value == u;
            if (inst == .load_mem_idx) return inst.load_mem_idx.base != u or inst.load_mem_idx.index == u;
            if (inst == .store_mem_idx) return inst.store_mem_idx.base != u or inst.store_mem_idx.index == u or inst.store_mem_idx.value == u;
            if (inst == .vload128) return inst.vload128.base != u;
            if (inst == .vstore128) return inst.vstore128.base != u or inst.vstore128.value == u;
            if (inst == .mov) {
                const m = inst.mov;
                return !(m.src == u and m.dst.index() < v_alloc.len and v_alloc[m.dst.index()] == id);
            }
            if (inst == .cmp or inst == .cmp_imm) return false;
            return true;
        }
        fn termEscapes(term: MachIR.Terminator) bool {
            return switch (term) {
                .branch_nz, .branch_cmp, .branch_cmp_imm => false,
                .jump, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => true,
            };
        }
        fn effectiveAlloc(vr: MachIR.VReg, v_alloc: []const u32, valid: *const [max_allocs + 1]bool) u32 {
            if (vr.index() >= v_alloc.len) return 0;
            const id = v_alloc[vr.index()];
            return if (id != 0 and valid[id]) id else 0;
        }
        fn sameBase(a_base: MachIR.VReg, a_id: u32, b_base: MachIR.VReg, b_id: u32) bool {
            if (a_id != 0 or b_id != 0) return a_id != 0 and a_id == b_id;
            return a_base == b_base;
        }
        fn disjointBase(a_base: MachIR.VReg, a_id: u32, b_base: MachIR.VReg, b_id: u32) bool {
            if (sameBase(a_base, a_id, b_base, b_id)) return false;
            return a_id != 0 or b_id != 0;
        }
        fn rangesOverlap(off1: i32, sz1: u32, off2: i32, sz2: u32) bool {
            const s1: i64 = off1;
            const e1: i64 = s1 + @as(i64, sz1);
            const s2: i64 = off2;
            const e2: i64 = s2 + @as(i64, sz2);
            return s1 < e2 and s2 < e1;
        }
    };

    const NodePair = struct {
        i0: usize,
        i1: usize,
        v0: MachIR.VReg,
        v1: MachIR.VReg,
        op: SlpOp,
        lhs0: MachIR.VReg,
        lhs1: MachIR.VReg,
        rhs0: MachIR.VReg,
        rhs1: MachIR.VReg,
        is_unary: bool,
        vec_vr: MachIR.VReg = .none,
    };
    const LeafPack = struct {
        lo: MachIR.VReg,
        hi: MachIR.VReg,
        vec_vr: MachIR.VReg,
    };

    const can_reach = try allocator.alloc(bool, nblocks);
    defer allocator.free(can_reach);
    const bfs_q = try allocator.alloc(u32, nblocks);
    defer allocator.free(bfs_q);
    const used_outside = try allocator.alloc(bool, orig_vc);
    defer allocator.free(used_outside);
    const def_in_blk = try allocator.alloc(usize, orig_vc);
    defer allocator.free(def_in_blk);

    const no_def: usize = std.math.maxInt(usize);

    for (sched.block_order) |bid| {
        const bi = bid.index();
        if (func.blocks.items[bi].is_cold or func.blocks.items[bi].insts.items.len < 4) continue;

        // Verify >= 2 f64 fdiv/fsqrt ops in `bid`.
        {
            var expensive_fp: usize = 0;
            for (func.blocks.items[bi].insts.items) |inst| {
                if ((inst == .fdiv and !inst.fdiv.is_f32) or (inst == .fsqrt and !inst.fsqrt.is_f32)) {
                    expensive_fp += 1;
                }
            }
            if (expensive_fp < 2) continue;
        }

        // Compute `valid_alloc` for `bid`.
        var valid_alloc: [max_allocs + 1]bool = @splat(false);
        if (num_allocs > 0) {
            @memset(can_reach, false);
            can_reach[bi] = true;
            bfs_q[0] = @intCast(bi);
            var qh: usize = 0;
            var qt: usize = 1;
            while (qh < qt) : (qh += 1) {
                const cur = bfs_q[qh];
                for (pred_list[pred_offs[cur]..pred_offs[cur + 1]]) |p| {
                    if (!can_reach[p]) {
                        can_reach[p] = true;
                        bfs_q[qt] = p;
                        qt += 1;
                    }
                }
            }
            for (0..num_allocs) |ai| {
                const id: u32 = @intCast(ai + 1);
                if (!can_reach[origins[ai].def_blk]) continue;
                var ok = true;
                for (0..qt) |qi| {
                    const r = bfs_q[qi];
                    const r_blk = &func.blocks.items[r];
                    const start_ii: usize = if (r == origins[ai].def_blk) origins[ai].def_idx + 1 else 0;
                    for (r_blk.insts.items[start_ii..]) |inst| {
                        for (inst.operands().useSlice()) |u| {
                            if (u.index() < orig_vc and vreg_alloc[u.index()] == id) {
                                if (SlpHelpers.useEscapes(inst, u, vreg_alloc, id)) {
                                    ok = false;
                                    break;
                                }
                            }
                        }
                        if (!ok) break;
                    }
                    if (!ok) break;
                    if (r != bi) {
                        for (r_blk.term.uses()) |u| {
                            if (u != .none and u.index() < orig_vc and vreg_alloc[u.index()] == id and SlpHelpers.termEscapes(r_blk.term)) {
                                ok = false;
                                break;
                            }
                        }
                        if (!ok) break;
                    }
                }
                valid_alloc[id] = ok;
            }
        }

        // Compute `used_outside` for `bid` (all uses in other blocks or in `bid.term`).
        @memset(used_outside, false);
        for (func.blocks.items, 0..) |*ob, ob_i| {
            if (ob_i == bi) {
                for (ob.term.uses()) |u| {
                    if (u != .none and u.index() < orig_vc) used_outside[u.index()] = true;
                }
                continue;
            }
            for (ob.insts.items) |inst| {
                for (inst.operands().useSlice()) |u| {
                    if (u.index() < orig_vc) used_outside[u.index()] = true;
                }
            }
            for (ob.term.uses()) |u| {
                if (u != .none and u.index() < orig_vc) used_outside[u.index()] = true;
            }
        }

        var pairs = std.ArrayList(NodePair).empty;
        defer pairs.deinit(allocator);
        var leaf_packs = std.ArrayList(LeafPack).empty;
        defer leaf_packs.deinit(allocator);
        var hoisted_loads = std.ArrayList(usize).empty;
        defer hoisted_loads.deinit(allocator);
        var roots = std.ArrayList(usize).empty;
        defer roots.deinit(allocator);

        // Iteratively pair and vectorize one isomorphic `fdiv`/`fsqrt` pair per round (bounded by 16 rounds).
        for (0..16) |_| {
            const insts = func.blocks.items[bi].insts.items;
            @memset(def_in_blk, no_def);
            for (insts, 0..) |inst, ii| {
                const ops = inst.operands();
                if (ops.def_count == 1) {
                    const d = ops.defs[0];
                    if (d.index() < orig_vc and dc[d.index()] == 1) {
                        def_in_blk[d.index()] = ii;
                    }
                }
            }

            // Collect candidate `fdiv` roots first, then `fsqrt` roots.
            roots.clearRetainingCapacity();
            for (insts, 0..) |inst, ii| {
                if (inst == .fdiv and !inst.fdiv.is_f32 and inst.fdiv.dst.index() < orig_vc and def_in_blk[inst.fdiv.dst.index()] == ii) {
                    try roots.append(allocator, ii);
                }
            }
            for (insts, 0..) |inst, ii| {
                if (inst == .fsqrt and !inst.fsqrt.is_f32 and inst.fsqrt.dst.index() < orig_vc and def_in_blk[inst.fsqrt.dst.index()] == ii) {
                    try roots.append(allocator, ii);
                }
            }
            if (roots.items.len < 2) break;

            var did_pair = false;
            var ri0: usize = 0;
            while (ri0 < roots.items.len and !did_pair) : (ri0 += 1) {
                const r0 = roots.items[ri0];
                const info0 = SlpHelpers.decodeF64(insts[r0]) orelse continue;

                var ri1: usize = ri0 + 1;
                while (ri1 < roots.items.len and !did_pair) : (ri1 += 1) {
                    const r1 = roots.items[ri1];
                    const info1 = SlpHelpers.decodeF64(insts[r1]) orelse continue;
                    if (info0.op != info1.op) continue;

                    // 1. Recursively match isomorphic upward FP DAG from `(r0, r1)`.
                    pairs.clearRetainingCapacity();
                    const MatchCtx = struct {
                        insts: []const MachIR.Inst,
                        def_idx: []const usize,
                        out_pairs: *std.ArrayList(NodePair),
                        alloc: Allocator,

                        fn matchVals(self: *@This(), v0: MachIR.VReg, v1: MachIR.VReg, depth: u8) Allocator.Error!bool {
                            if (v0 == v1 or depth >= 16 or self.out_pairs.items.len >= 32) return true;
                            for (self.out_pairs.items) |p| {
                                if (p.v0 == v0 and p.v1 == v1) return true;
                                if (p.v0 == v0 or p.v1 == v1 or p.v0 == v1 or p.v1 == v0) return true; // treat as pack leaf
                            }
                            if (v0.index() >= self.def_idx.len or v1.index() >= self.def_idx.len) return true;
                            const idx0 = self.def_idx[v0.index()];
                            const idx1 = self.def_idx[v1.index()];
                            if (idx0 == no_def or idx1 == no_def or idx0 == idx1) return true;
                            const d0 = SlpHelpers.decodeF64(self.insts[idx0]) orelse return true;
                            const d1 = SlpHelpers.decodeF64(self.insts[idx1]) orelse return true;
                            if (d0.op != d1.op) return true;
                            if (!try self.matchVals(d0.lhs, d1.lhs, depth + 1)) return false;
                            if (!d0.is_unary) {
                                if (!try self.matchVals(d0.rhs, d1.rhs, depth + 1)) return false;
                            }
                            // Re-check conflict after recursion.
                            for (self.out_pairs.items) |p| {
                                if (p.v0 == v0 and p.v1 == v1) return true;
                                if (p.i0 == idx0 or p.i1 == idx1 or p.i0 == idx1 or p.i1 == idx0) return true;
                            }
                            try self.out_pairs.append(self.alloc, .{
                                .i0 = idx0,
                                .i1 = idx1,
                                .v0 = v0,
                                .v1 = v1,
                                .op = d0.op,
                                .lhs0 = d0.lhs,
                                .lhs1 = d1.lhs,
                                .rhs0 = d0.rhs,
                                .rhs1 = d1.rhs,
                                .is_unary = d0.is_unary,
                            });
                            return true;
                        }
                    };
                    var mctx = MatchCtx{
                        .insts = insts,
                        .def_idx = def_in_blk,
                        .out_pairs = &pairs,
                        .alloc = allocator,
                    };
                    _ = try mctx.matchVals(info0.dst, info1.dst, 0);
                    if (pairs.items.len == 0) continue;

                    // 2. Extend downward across isomorphic pure `fmul` chains consuming paired values.
                    for (0..3) |_| {
                        var added_any = false;
                        const cur_len = pairs.items.len;
                        if (cur_len >= 48) break;
                        // Look for unclaimed f64 `fmul` pairs `(m0, m1)` whose lhs is an existing pair.
                        for (0..cur_len) |pi| {
                            if (pairs.items.len >= 48) break;
                            const pv0 = pairs.items[pi].v0;
                            const pv1 = pairs.items[pi].v1;
                            // Collect up to 4 fmul consumers of pv0 and pv1 in program order.
                            var c0s: [4]usize = undefined;
                            var c0_n: usize = 0;
                            var c1s: [4]usize = undefined;
                            var c1_n: usize = 0;
                            for (insts, 0..) |cand, ci| {
                                if (cand != .fmul or cand.fmul.is_f32) continue;
                                if (cand.fmul.dst.index() >= orig_vc or def_in_blk[cand.fmul.dst.index()] != ci) continue;
                                var already = false;
                                for (pairs.items) |ep| {
                                    if (ep.i0 == ci or ep.i1 == ci) {
                                        already = true;
                                        break;
                                    }
                                }
                                if (already) continue;
                                if (cand.fmul.lhs == pv0 and c0_n < 4) {
                                    c0s[c0_n] = ci;
                                    c0_n += 1;
                                }
                                if (cand.fmul.lhs == pv1 and c1_n < 4) {
                                    c1s[c1_n] = ci;
                                    c1_n += 1;
                                }
                            }
                            const n_match = @min(c0_n, c1_n);
                            for (0..n_match) |mi| {
                                if (pairs.items.len >= 48) break;
                                const ci0 = c0s[mi];
                                const ci1 = c1s[mi];
                                if (ci0 == ci1) continue;
                                var clash = false;
                                for (pairs.items) |ep| {
                                    if (ep.i0 == ci0 or ep.i1 == ci0 or ep.i0 == ci1 or ep.i1 == ci1) {
                                        clash = true;
                                        break;
                                    }
                                }
                                if (clash) continue;
                                const f0 = insts[ci0].fmul;
                                const f1 = insts[ci1].fmul;
                                // Only attach `fmul` pairs whose rhs is already paired or is a safe leaf/load (never
                                // pulling in an unhoistable scalar computation that would reject the root pair).
                                const rhsOk = struct {
                                    fn ok(rv: MachIR.VReg, ps: []const NodePair, d_map: []const usize, b_insts: []const MachIR.Inst) bool {
                                        for (ps) |ep| {
                                            if (ep.v0 == rv or ep.v1 == rv) return true;
                                        }
                                        if (rv.index() >= d_map.len) return true;
                                        const rdi = d_map[rv.index()];
                                        if (rdi == no_def) return true;
                                        return b_insts[rdi] == .load_mem and b_insts[rdi].load_mem.kind == .f64;
                                    }
                                }.ok;
                                if (!rhsOk(f0.rhs, pairs.items, def_in_blk, insts) or !rhsOk(f1.rhs, pairs.items, def_in_blk, insts)) continue;
                                try pairs.append(allocator, .{
                                    .i0 = ci0,
                                    .i1 = ci1,
                                    .v0 = f0.dst,
                                    .v1 = f1.dst,
                                    .op = .fmul,
                                    .lhs0 = f0.lhs,
                                    .lhs1 = f1.lhs,
                                    .rhs0 = f0.rhs,
                                    .rhs1 = f1.rhs,
                                    .is_unary = false,
                                });
                                added_any = true;
                            }
                        }
                        if (!added_any) break;
                    }

                    // 3. Build `in_pset` bitmap and find `first_ext_use` (earliest instruction outside
                    //    `P_set` that reads any `v0`/`v1` defined in `P_set`).
                    const in_pset = try allocator.alloc(bool, insts.len);
                    defer allocator.free(in_pset);
                    @memset(in_pset, false);
                    var min_pset_idx: usize = insts.len;
                    var max_pset_idx: usize = 0;
                    for (pairs.items) |p| {
                        in_pset[p.i0] = true;
                        in_pset[p.i1] = true;
                        if (p.i0 < min_pset_idx) min_pset_idx = p.i0;
                        if (p.i1 < min_pset_idx) min_pset_idx = p.i1;
                        if (p.i0 > max_pset_idx) max_pset_idx = p.i0;
                        if (p.i1 > max_pset_idx) max_pset_idx = p.i1;
                    }

                    var first_ext_use: usize = insts.len;
                    for (insts, 0..) |inst, ii| {
                        if (in_pset[ii]) continue;
                        var uses_p = false;
                        for (inst.operands().useSlice()) |u| {
                            if (u.index() < orig_vc) {
                                const di = def_in_blk[u.index()];
                                if (di != no_def and in_pset[di]) {
                                    uses_p = true;
                                    break;
                                }
                            }
                        }
                        if (uses_p) {
                            first_ext_use = ii;
                            break;
                        }
                    }

                    // Forbid moving any paired op or hoisted load across a call or trap (either hoisting OR sinking).
                    var crosses_hazard = false;
                    const haz_lo = @min(min_pset_idx, first_ext_use);
                    const haz_hi = @max(max_pset_idx + 1, first_ext_use);
                    if (haz_lo < haz_hi) {
                        for (insts[haz_lo..haz_hi]) |mid| {
                            var tb_buf: [2]MachIR.BlockId = undefined;
                            if (mid.operands().is_call or mid.trapBlocks(&tb_buf).len > 0) {
                                crosses_hazard = true;
                                break;
                            }
                        }
                    }
                    if (crosses_hazard) continue;

                    // 4. Verify EVERY external leaf operand of `P_set` is either already available before
                    //    `first_ext_use` OR is a safely-hoistable `load_mem` (disjoint from all intervening stores).
                    hoisted_loads.clearRetainingCapacity();
                    var sched_ok = true;
                    const checkLeaf = struct {
                        fn run(
                            lv: MachIR.VReg,
                            blk_insts: []const MachIR.Inst,
                            d_idx_map: []const usize,
                            p_set: []const bool,
                            ins_pos: usize,
                            max_p: usize,
                            v_alloc: []const u32,
                            v_valid: *const [max_allocs + 1]bool,
                            hoist_list: *std.ArrayList(usize),
                            alloc: Allocator,
                        ) Allocator.Error!bool {
                            if (lv == .none or lv.index() >= d_idx_map.len) return true;
                            const di = d_idx_map[lv.index()];
                            if (di == no_def) {
                                // Defined outside `blk` (or multi-def). Verify not redefined inside `blk`
                                // before either its original use (`max_p`) or the vector insertion point (`ins_pos`).
                                const redef_end = @max(max_p + 1, ins_pos);
                                for (blk_insts[0..redef_end]) |bi_inst| {
                                    for (bi_inst.operands().defSlice()) |d| {
                                        if (d == lv) return false;
                                    }
                                }
                                return true;
                            }
                            if (p_set[di]) return true; // internal paired node
                            if (di < ins_pos) return true; // already defined before `ins_pos`

                            // `di >= ins_pos`: allow hoisting ONLY for `load_mem(.f64)` with base unchanged in `[ins_pos .. di)`
                            // and zero aliasing stores/calls/traps in `[ins_pos .. di)`.
                            if (blk_insts[di] != .load_mem) return false;
                            const ld = blk_insts[di].load_mem;
                            if (ld.kind != .f64) return false;
                            for (blk_insts[ins_pos..di]) |mid_def| {
                                for (mid_def.operands().defSlice()) |d| {
                                    if (d == ld.base) return false;
                                }
                            }
                            const l_id = SlpHelpers.effectiveAlloc(ld.base, v_alloc, v_valid);
                            for (blk_insts[ins_pos..di]) |mid| {
                                if (mid == .store_mem) {
                                    const s = mid.store_mem;
                                    const s_id = SlpHelpers.effectiveAlloc(s.base, v_alloc, v_valid);
                                    if (SlpHelpers.disjointBase(ld.base, l_id, s.base, s_id)) continue;
                                    if (SlpHelpers.sameBase(ld.base, l_id, s.base, s_id) and
                                        !SlpHelpers.rangesOverlap(ld.offset_bytes, 8, s.offset_bytes, s.kind.byteSize()))
                                    {
                                        continue;
                                    }
                                    return false;
                                } else if (mid == .vstore128) {
                                    const s = mid.vstore128;
                                    const s_id = SlpHelpers.effectiveAlloc(s.base, v_alloc, v_valid);
                                    if (SlpHelpers.disjointBase(ld.base, l_id, s.base, s_id)) continue;
                                    if (SlpHelpers.sameBase(ld.base, l_id, s.base, s_id) and
                                        !SlpHelpers.rangesOverlap(ld.offset_bytes, 8, s.offset_bytes, 16))
                                    {
                                        continue;
                                    }
                                    return false;
                                } else if (mid == .store_mem_idx) {
                                    const s = mid.store_mem_idx;
                                    const s_id = SlpHelpers.effectiveAlloc(s.base, v_alloc, v_valid);
                                    if (!SlpHelpers.disjointBase(ld.base, l_id, s.base, s_id)) return false;
                                } else if (mid == .store_stack) {
                                    if (l_id == 0) return false;
                                } else if (mid == .store64 or mid == .mem_copy or mid.operands().is_call) {
                                    return false;
                                } else {
                                    var tb_buf: [2]MachIR.BlockId = undefined;
                                    if (mid.trapBlocks(&tb_buf).len > 0) return false;
                                }
                            }
                            for (hoist_list.items) |h| {
                                if (h == di) return true;
                            }
                            try hoist_list.append(alloc, di);
                            return true;
                        }
                    }.run;

                    for (pairs.items) |p| {
                        if (!try checkLeaf(p.lhs0, insts, def_in_blk, in_pset, first_ext_use, max_pset_idx, vreg_alloc, &valid_alloc, &hoisted_loads, allocator) or
                            !try checkLeaf(p.lhs1, insts, def_in_blk, in_pset, first_ext_use, max_pset_idx, vreg_alloc, &valid_alloc, &hoisted_loads, allocator))
                        {
                            sched_ok = false;
                            break;
                        }
                        if (!p.is_unary) {
                            if (!try checkLeaf(p.rhs0, insts, def_in_blk, in_pset, first_ext_use, max_pset_idx, vreg_alloc, &valid_alloc, &hoisted_loads, allocator) or
                                !try checkLeaf(p.rhs1, insts, def_in_blk, in_pset, first_ext_use, max_pset_idx, vreg_alloc, &valid_alloc, &hoisted_loads, allocator))
                            {
                                sched_ok = false;
                                break;
                            }
                        }
                    }
                    if (!sched_ok) continue;

                    // Verify topological order of `pairs` (every internal operand pair precedes its consumer).
                    for (pairs.items, 0..) |p, pi| {
                        const checkInternalOrder = struct {
                            fn ok(ps: []const NodePair, limit: usize, a: MachIR.VReg, b: MachIR.VReg, p_set: []const bool, d_map: []const usize) bool {
                                const a_in = a.index() < d_map.len and d_map[a.index()] != no_def and p_set[d_map[a.index()]];
                                const b_in = b.index() < d_map.len and d_map[b.index()] != no_def and p_set[d_map[b.index()]];
                                if (!a_in and !b_in) return true;
                                if (a_in and b_in) {
                                    for (ps[0..limit]) |prev| {
                                        if (prev.v0 == a and prev.v1 == b) return true;
                                    }
                                    return false;
                                }
                                // One lane in `P_set` and one outside: require the in-`P_set` lane to have an earlier def.
                                for (ps[0..limit]) |prev| {
                                    if ((a_in and (prev.v0 == a or prev.v1 == a)) or (b_in and (prev.v0 == b or prev.v1 == b))) return true;
                                }
                                return false;
                            }
                        }.ok;
                        if (!checkInternalOrder(pairs.items, pi, p.lhs0, p.lhs1, in_pset, def_in_blk)) {
                            sched_ok = false;
                            break;
                        }
                        if (!p.is_unary and !checkInternalOrder(pairs.items, pi, p.rhs0, p.rhs1, in_pset, def_in_blk)) {
                            sched_ok = false;
                            break;
                        }
                    }
                    if (!sched_ok) continue;

                    // 5. Check which scalar results in `pairs` need `vextract_lane` (used outside `P_set`,
                    //    or used in a mixed non-paired lane inside `P_set`).
                    const need_ext0 = try allocator.alloc(bool, pairs.items.len);
                    defer allocator.free(need_ext0);
                    const need_ext1 = try allocator.alloc(bool, pairs.items.len);
                    defer allocator.free(need_ext1);
                    @memset(need_ext0, false);
                    @memset(need_ext1, false);
                    for (pairs.items, 0..) |p, pi| {
                        if (used_outside[p.v0.index()]) need_ext0[pi] = true;
                        if (used_outside[p.v1.index()]) need_ext1[pi] = true;
                        for (insts, 0..) |inst, ii| {
                            if (in_pset[ii]) continue;
                            for (inst.operands().useSlice()) |u| {
                                if (u == p.v0) need_ext0[pi] = true;
                                if (u == p.v1) need_ext1[pi] = true;
                            }
                        }
                    }
                    // Also check mixed uses inside `pairs` (where a pair operand isn't an exact earlier `(v0, v1)` pair).
                    for (pairs.items, 0..) |p, pi| {
                        const markMixed = struct {
                            fn run(ps: []const NodePair, limit: usize, a: MachIR.VReg, b: MachIR.VReg, e0: []bool, e1: []bool) void {
                                for (ps[0..limit]) |prev| {
                                    if (prev.v0 == a and prev.v1 == b) return;
                                }
                                for (ps[0..limit], 0..) |prev, qi| {
                                    if (prev.v0 == a or prev.v0 == b) e0[qi] = true;
                                    if (prev.v1 == a or prev.v1 == b) e1[qi] = true;
                                }
                            }
                        }.run;
                        markMixed(pairs.items, pi, p.lhs0, p.lhs1, need_ext0, need_ext1);
                        if (!p.is_unary) markMixed(pairs.items, pi, p.rhs0, p.rhs1, need_ext0, need_ext1);
                    }

                    // 6. Emit the hoisted loads + packed leaves + vector ops + required lane extracts at `first_ext_use`!
                    var emitted = std.ArrayList(MachIR.Inst).empty;
                    defer emitted.deinit(allocator);
                    leaf_packs.clearRetainingCapacity();

                    const hoisted_mask = try allocator.alloc(bool, insts.len);
                    defer allocator.free(hoisted_mask);
                    @memset(hoisted_mask, false);
                    for (hoisted_loads.items) |hi| {
                        hoisted_mask[hi] = true;
                        try emitted.append(allocator, insts[hi]);
                    }

                    const resolveVecOperand = struct {
                        fn get(
                            f: *MachIR.Func,
                            out_emitted: *std.ArrayList(MachIR.Inst),
                            ps: []const NodePair,
                            limit: usize,
                            packs: *std.ArrayList(LeafPack),
                            a: MachIR.VReg,
                            b: MachIR.VReg,
                            alloc: Allocator,
                        ) Allocator.Error!MachIR.VReg {
                            for (ps[0..limit]) |prev| {
                                if (prev.v0 == a and prev.v1 == b) return prev.vec_vr;
                            }
                            for (packs.items) |lp| {
                                if (lp.lo == a and lp.hi == b) return lp.vec_vr;
                            }
                            const v = try f.newVecReg();
                            if (a == b) {
                                try out_emitted.append(alloc, .{ .vsplat = .{ .dst = v, .src = a, .kind = .f64x2 } });
                            } else {
                                try out_emitted.append(alloc, .{ .vpack_f64x2 = .{ .dst = v, .lo = a, .hi = b } });
                            }
                            try packs.append(alloc, .{ .lo = a, .hi = b, .vec_vr = v });
                            return v;
                        }
                    }.get;

                    for (pairs.items, 0..) |*p, pi| {
                        const vl = try resolveVecOperand(func, &emitted, pairs.items, pi, &leaf_packs, p.lhs0, p.lhs1, allocator);
                        const vd = try func.newVecReg();
                        p.vec_vr = vd;
                        if (p.is_unary) {
                            const uop: MachIR.SimdUnaryOp = switch (p.op) {
                                .fneg => .fneg,
                                .fabs => .fabs,
                                .fsqrt => .fsqrt,
                                .fadd, .fsub, .fmul, .fdiv => unreachable, // unary SLP ops are only fneg/fabs/fsqrt
                            };
                            try emitted.append(allocator, .{ .vunop = .{
                                .op = uop,
                                .dst = vd,
                                .src = vl,
                                .kind = .f64x2,
                                .dst_kind = .f64x2,
                            } });
                        } else {
                            const vr = try resolveVecOperand(func, &emitted, pairs.items, pi, &leaf_packs, p.rhs0, p.rhs1, allocator);
                            const bop: MachIR.SimdBinaryOp = switch (p.op) {
                                .fadd => .fadd,
                                .fsub => .fsub,
                                .fmul => .fmul,
                                .fdiv => .fdiv,
                                .fneg, .fabs, .fsqrt => unreachable, // binary SLP ops are only fadd/fsub/fmul/fdiv
                            };
                            try emitted.append(allocator, .{ .vbinop = .{
                                .op = bop,
                                .dst = vd,
                                .lhs = vl,
                                .rhs = vr,
                                .kind = .f64x2,
                                .dst_kind = .f64x2,
                            } });
                        }
                        // Emit lane 1 before lane 0 so `vd` dies at lane 0 and RegAlloc can coalesce `p.v0 == vd` (0 `fmov`s).
                        if (need_ext1[pi]) {
                            try emitted.append(allocator, .{ .vextract_lane = .{
                                .dst = p.v1,
                                .src = vd,
                                .kind = .f64x2,
                                .lane = 1,
                            } });
                        }
                        if (need_ext0[pi]) {
                            try emitted.append(allocator, .{ .vextract_lane = .{
                                .dst = p.v0,
                                .src = vd,
                                .kind = .f64x2,
                                .lane = 0,
                            } });
                        }
                    }

                    // 7. Rebuild `blk.insts` with `emitted` spliced at `first_ext_use` and `in_pset`/`hoisted_mask` removed.
                    var rebuilt = std.ArrayList(MachIR.Inst).empty;
                    errdefer rebuilt.deinit(func.allocator);
                    try rebuilt.ensureTotalCapacity(func.allocator, insts.len + emitted.items.len);
                    var old_def_idx: [max_allocs]usize = undefined;
                    for (0..num_allocs) |ai| old_def_idx[ai] = origins[ai].def_idx;
                    for (insts, 0..) |inst, ii| {
                        if (ii == first_ext_use) {
                            try rebuilt.appendSlice(func.allocator, emitted.items);
                        }
                        if (!in_pset[ii] and !hoisted_mask[ii]) {
                            for (0..num_allocs) |ai| {
                                if (origins[ai].def_blk == bi and old_def_idx[ai] == ii) {
                                    origins[ai].def_idx = rebuilt.items.len;
                                }
                            }
                            try rebuilt.append(func.allocator, inst);
                        }
                    }
                    if (first_ext_use == insts.len) {
                        try rebuilt.appendSlice(func.allocator, emitted.items);
                    }
                    func.blocks.items[bi].insts.deinit(func.allocator);
                    func.blocks.items[bi].insts = rebuilt;
                    did_pair = true;
                }
            }
            if (!did_pair) break;
        }
    }
}

fn setInstSingleDst(inst: *MachIR.Inst, new_dst: MachIR.VReg) bool {
    switch (inst.*) {
        inline .add_imm,
        .sub_imm,
        .add_wrap,
        .add_wrap32,
        .sub_wrap,
        .mul_wrap,
        .umulh,
        .smulh,
        .udiv_unchecked,
        .urem_unchecked,
        .add_shl_imm,
        .sub_shl_imm,
        .bit_and,
        .bit_bic,
        .bit_or,
        .bit_xor,
        .bit_and_imm,
        .bit_or_imm,
        .bit_xor_imm,
        .shl,
        .lsr,
        .asr,
        .ror,
        .shl_imm,
        .lsr_imm,
        .asr_imm,
        .ror_imm,
        .madd,
        .msub,
        .neg_wrap,
        .bit_not,
        .clz,
        .ctz,
        .zext,
        .sext,
        .sadd_trap,
        .uadd_trap,
        .ssub_trap,
        .usub_trap,
        .sadd_trap_imm,
        .uadd_trap_imm,
        .ssub_trap_imm,
        .usub_trap_imm,
        .cmp,
        .cmp_imm,
        .select,
        .select_imm,
        .select_bit,
        .fadd,
        .fsub,
        .fmul,
        .fdiv,
        .fneg,
        .fabs,
        .fsqrt,
        .load_mem,
        .load_mem_idx,
        .load_stack,
        .load64,
        => |*i| {
            i.dst = new_dst;
            return true;
        },
        .const_i64,
        .const_f64,
        .const_f32,
        .mov,
        .fmov,
        .vmov,
        .cmp_trap,
        .umul_trap,
        .smul_trap,
        .udiv_trap,
        .urem_trap,
        .sdiv_trap,
        .srem_trap,
        .add_wrap128,
        .sub_wrap128,
        .sadd_trap128,
        .uadd_trap128,
        .ssub_trap128,
        .usub_trap128,
        .cmp128,
        .sneg_trap,
        .sabs_trap,
        .check_narrow,
        .fcmp,
        .int_to_float,
        .float_to_float,
        .float_to_bits,
        .bits_to_float,
        .small_str_is_inline,
        .small_str_len,
        .stack_addr,
        .load_caller_arg,
        .caller_arg_addr,
        .load_addr,
        .store_mem,
        .store_mem_idx,
        .store_stack,
        .store64,
        .call_direct,
        .call_rc_helper,
        .call_builtin,
        .call_runtime_symbol,
        .call_indirect,
        .vconst,
        .vload128,
        .vstore128,
        .mem_copy,
        .vsplat,
        .vpack_f64x2,
        .vfrom_u128,
        .vto_u128,
        .vextract_lane,
        .vbitmask,
        .vsum_lanes,
        .vunop,
        .vbinop,
        .vbit_select,
        .vext_imm,
        .vshift,
        => return false,
    }
}

/// Z3 #287 + #293: Exact liveness-based non-adjacent dead-temp copy coalescing
/// (`t = op(...); [middle insts independent of dst]; mov(dst, t)` -> `dst = op(...)`).
/// Works even when `def_count[t] > 1` (e.g. after loop rotation / bounds-check cloning)
/// by computing exact backward `live_in`/`live_out` bitsets over `func`.
fn coalesceDeadTempMoves(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const vc: usize = func.vreg_count;
    const nblocks = func.blocks.items.len;
    if (vc == 0 or nblocks == 0) return;

    const words: usize = (vc + 63) / 64;
    const live_in = try allocator.alloc(u64, nblocks * words);
    defer allocator.free(live_in);
    const live_out = try allocator.alloc(u64, nblocks * words);
    defer allocator.free(live_out);
    const blk_use = try allocator.alloc(u64, nblocks * words);
    defer allocator.free(blk_use);
    const blk_def = try allocator.alloc(u64, nblocks * words);
    defer allocator.free(blk_def);
    @memset(live_in, 0);
    @memset(live_out, 0);
    @memset(blk_use, 0);
    @memset(blk_def, 0);

    for (func.blocks.items, 0..) |blk, bi| {
        const u_row = blk_use[bi * words .. (bi + 1) * words];
        const d_row = blk_def[bi * words .. (bi + 1) * words];
        for (blk.insts.items) |inst| {
            const ops = inst.operands();
            for (ops.useSlice()) |u| {
                if (u != .none and u.index() < vc) {
                    const wi = u.index() / 64;
                    const bit = @as(u64, 1) << @intCast(u.index() & 63);
                    if ((d_row[wi] & bit) == 0) u_row[wi] |= bit;
                }
            }
            for (ops.defSlice()) |d| {
                if (d != .none and d.index() < vc) {
                    const wi = d.index() / 64;
                    const bit = @as(u64, 1) << @intCast(d.index() & 63);
                    d_row[wi] |= bit;
                }
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            const u = t_uses[k];
            if (u != .none and u.index() < vc) {
                const wi = u.index() / 64;
                const bit = @as(u64, 1) << @intCast(u.index() & 63);
                if ((d_row[wi] & bit) == 0) u_row[wi] |= bit;
            }
        }
        @memcpy(live_in[bi * words .. (bi + 1) * words], u_row);
    }

    var changed = true;
    var iter: usize = 0;
    while (changed and iter < 64) : (iter += 1) {
        changed = false;
        var bi: usize = nblocks;
        while (bi > 0) {
            bi -= 1;
            const blk = &func.blocks.items[bi];
            const out_row = live_out[bi * words .. (bi + 1) * words];
            const in_row = live_in[bi * words .. (bi + 1) * words];
            const u_row = blk_use[bi * words .. (bi + 1) * words];
            const d_row = blk_def[bi * words .. (bi + 1) * words];

            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(blk.term, &sbuf)) |succ| {
                const s_in = live_in[succ.index() * words .. (succ.index() + 1) * words];
                for (0..words) |w| {
                    const merged = out_row[w] | s_in[w];
                    if (merged != out_row[w]) {
                        out_row[w] = merged;
                        changed = true;
                    }
                }
            }
            if (blk.term == .jump_table) {
                const jt = blk.term.jump_table;
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len]) |tgt| {
                    const s_in = live_in[tgt.index() * words .. (tgt.index() + 1) * words];
                    for (0..words) |w| {
                        const merged = out_row[w] | s_in[w];
                        if (merged != out_row[w]) {
                            out_row[w] = merged;
                            changed = true;
                        }
                    }
                }
            }
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (blk.insts.items) |inst| {
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    const s_in = live_in[tb.index() * words .. (tb.index() + 1) * words];
                    for (0..words) |w| {
                        const merged = out_row[w] | s_in[w];
                        if (merged != out_row[w]) {
                            out_row[w] = merged;
                            changed = true;
                        }
                    }
                }
            }
            for (0..words) |w| {
                const new_in = u_row[w] | (out_row[w] & ~d_row[w]);
                if (new_in != in_row[w]) {
                    in_row[w] = new_in;
                    changed = true;
                }
            }
        }
    }

    const setSingleDst = struct {
        fn set(inst: *MachIR.Inst, new_dst: MachIR.VReg) bool {
            return setInstSingleDst(inst, new_dst);
        }
    }.set;

    const ReplaceCtx = struct {
        old: MachIR.VReg,
        new: MachIR.VReg,
    };
    const replaceOne = struct {
        fn map(ctx: ReplaceCtx, vr: MachIR.VReg) MachIR.VReg {
            return if (vr == ctx.old) ctx.new else vr;
        }
    }.map;

    for (func.blocks.items, 0..) |*blk, bi| {
        if (blk.insts.items.len < 2) continue;
        const out_row = live_out[bi * words .. (bi + 1) * words];
        var i: usize = 0;
        while (i + 1 < blk.insts.items.len) : (i += 1) {
            const cur = blk.insts.items[i];
            const cur_ops = cur.operands();
            if (cur_ops.def_count != 1) continue;
            const t = cur_ops.defs[0];
            if (t == .none or t.index() >= vc) continue;

            // Find the first `mov(dst, t)` / `fmov(dst, t)` at `m > i` (before `t` is redefined)
            // such that `dst` is neither read nor written in `i+1 .. m-1`.
            var found_m: ?usize = null;
            var found_dst: MachIR.VReg = .none;
            var m: usize = i + 1;
            while (m < blk.insts.items.len) : (m += 1) {
                const mi_inst = blk.insts.items[m];
                const mov_info: ?struct { dst: MachIR.VReg, src: MachIR.VReg } = if (mi_inst == .mov)
                    .{ .dst = mi_inst.mov.dst, .src = mi_inst.mov.src }
                else if (mi_inst == .fmov)
                    .{ .dst = mi_inst.fmov.dst, .src = mi_inst.fmov.src }
                else
                    null;
                if (mov_info) |mi| {
                    if (mi.src == t and mi.dst != t and mi.dst.index() < vc and
                        func.vregClass(mi.dst) == func.vregClass(t))
                    {
                        // Check `mi.dst` is not read or written in `i+1 .. m-1`, nor live-in to any
                        // trap block of `i .. m-1`.
                        var mid_ok = true;
                        var k: usize = i + 1;
                        while (k < m) : (k += 1) {
                            const k_ops = blk.insts.items[k].operands();
                            for (k_ops.useSlice()) |u| {
                                if (u == mi.dst) {
                                    mid_ok = false;
                                    break;
                                }
                            }
                            if (!mid_ok) break;
                            for (k_ops.defSlice()) |d| {
                                if (d == mi.dst) {
                                    mid_ok = false;
                                    break;
                                }
                            }
                            if (!mid_ok) break;
                        }
                        if (mid_ok) {
                            var tb_buf: [2]MachIR.BlockId = undefined;
                            var tk: usize = i;
                            while (tk < m) : (tk += 1) {
                                for (blk.insts.items[tk].trapBlocks(&tb_buf)) |tb| {
                                    const tb_in = live_in[tb.index() * words .. (tb.index() + 1) * words];
                                    if ((tb_in[mi.dst.index() / 64] & (@as(u64, 1) << @intCast(mi.dst.index() & 63))) != 0) {
                                        mid_ok = false;
                                        break;
                                    }
                                }
                                if (!mid_ok) break;
                            }
                        }
                        if (mid_ok) {
                            found_m = m;
                            found_dst = mi.dst;
                            break;
                        }
                    }
                }
                // Stop scanning if `t` is redefined at `m`.
                var t_redef = false;
                for (mi_inst.operands().defSlice()) |d| {
                    if (d == t) {
                        t_redef = true;
                        break;
                    }
                }
                if (t_redef) break;
            }
            const mov_idx = found_m orelse continue;
            const dst = found_dst;

            // Verify `t` is dead after `i` (not live-out unless redefined later in `blk`) and never
            // used after `dst` is redefined before `t` is redefined.
            var dst_redef = false;
            var t_redef_after = false;
            var tail_ok = true;
            var j: usize = mov_idx + 1;
            while (j < blk.insts.items.len) : (j += 1) {
                const j_ops = blk.insts.items[j].operands();
                for (j_ops.useSlice()) |u| {
                    if (u == t and dst_redef) {
                        tail_ok = false;
                        break;
                    }
                }
                if (!tail_ok) break;
                for (j_ops.defSlice()) |d| {
                    if (d == t) {
                        t_redef_after = true;
                        break;
                    }
                }
                if (t_redef_after) break;
                for (j_ops.defSlice()) |d| {
                    if (d == dst) {
                        dst_redef = true;
                        break;
                    }
                }
            }
            if (!tail_ok) continue;
            if (!t_redef_after) {
                if ((out_row[t.index() / 64] & (@as(u64, 1) << @intCast(t.index() & 63))) != 0) continue;
                if (dst_redef) {
                    const t_uses = blk.term.uses();
                    var term_uses_t = false;
                    for (0..blk.term.useCount()) |tk| {
                        if (t_uses[tk] == t) {
                            term_uses_t = true;
                            break;
                        }
                    }
                    if (term_uses_t) continue;
                }
            }

            if (!setSingleDst(&blk.insts.items[i], dst)) continue;

            const rctx = ReplaceCtx{ .old = t, .new = dst };
            var rk: usize = i + 1;
            var stop_t_redef = false;
            while (rk < blk.insts.items.len) : (rk += 1) {
                if (rk == mov_idx) continue;
                rewriteInstUsesFn(&blk.insts.items[rk], rctx, replaceOne);
                for (blk.insts.items[rk].operands().defSlice()) |d| {
                    if (d == t) {
                        stop_t_redef = true;
                        break;
                    }
                }
                if (stop_t_redef) break;
            }
            if (!stop_t_redef) {
                rewriteTermUsesFn(&blk.term, rctx, replaceOne);
            }
            _ = blk.insts.orderedRemove(mov_idx);
        }
    }
}

/// Z3 #288: Eliminate IEEE-754 F64/F32 `< 0.0` branch checks on values proven
/// non-negative (`fmul(x, x)`, `fabs(x)`, `fadd(nonneg, nonneg)`, non-negative constants).
/// Removes `fcmp d1, 0.0; b.mi trap` before `fsqrt(dx*dx + dy*dy + dz*dz)` in `nbody_f64`.
fn eliminateNonNegFloatChecks(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const vc: usize = func.vreg_count;
    if (vc == 0) return;

    const def_count = try allocator.alloc(u32, vc);
    defer allocator.free(def_count);
    const is_fzero = try allocator.alloc(bool, vc);
    defer allocator.free(is_fzero);
    const is_nonneg_global = try allocator.alloc(bool, vc);
    defer allocator.free(is_nonneg_global);
    @memset(def_count, 0);
    @memset(is_fzero, false);
    @memset(is_nonneg_global, false);

    for (func.params.items) |p| {
        if (p.index() < vc) def_count[p.index()] +|= 1;
    }
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                if (d != .none and d.index() < vc) def_count[d.index()] +|= 1;
            }
        }
    }
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .const_f64) {
                const c = inst.const_f64;
                if (c.dst.index() < vc and def_count[c.dst.index()] == 1) {
                    if ((c.bits & 0x7FFF_FFFF_FFFF_FFFF) == 0) is_fzero[c.dst.index()] = true;
                    if ((c.bits >> 63) == 0) is_nonneg_global[c.dst.index()] = true;
                }
            } else if (inst == .const_f32) {
                const c = inst.const_f32;
                if (c.dst.index() < vc and def_count[c.dst.index()] == 1) {
                    if ((c.bits & 0x7FFF_FFFF) == 0) is_fzero[c.dst.index()] = true;
                    if ((c.bits >> 31) == 0) is_nonneg_global[c.dst.index()] = true;
                }
            }
        }
    }

    const local_nonneg = try allocator.alloc(bool, vc);
    defer allocator.free(local_nonneg);

    for (func.blocks.items) |*blk| {
        if (blk.term != .branch_fcmp) continue;
        const bf = blk.term.branch_fcmp;
        if (bf.cond != .lt_s) continue;
        if (bf.rhs.index() >= vc or !is_fzero[bf.rhs.index()]) continue;

        @memcpy(local_nonneg, is_nonneg_global);
        for (blk.insts.items) |inst| {
            const ops = inst.operands();
            if (ops.def_count == 0) continue;
            var produced_nonneg = false;
            if (inst == .fmul and inst.fmul.lhs == inst.fmul.rhs) {
                produced_nonneg = true;
            } else if (inst == .fabs) {
                produced_nonneg = true;
            } else if (inst == .fadd) {
                const a = inst.fadd;
                if (a.lhs.index() < vc and a.rhs.index() < vc and
                    local_nonneg[a.lhs.index()] and local_nonneg[a.rhs.index()])
                {
                    produced_nonneg = true;
                }
            } else if (inst == .fmov) {
                const m = inst.fmov;
                if (m.src.index() < vc and local_nonneg[m.src.index()]) produced_nonneg = true;
            } else if (inst == .const_f64 and (inst.const_f64.bits >> 63) == 0) {
                produced_nonneg = true;
            } else if (inst == .const_f32 and (inst.const_f32.bits >> 31) == 0) {
                produced_nonneg = true;
            }
            for (ops.defSlice()) |d| {
                if (d != .none and d.index() < vc) {
                    local_nonneg[d.index()] = produced_nonneg;
                }
            }
        }
        if (bf.lhs.index() < vc and local_nonneg[bf.lhs.index()]) {
            blk.term = .{ .jump = if (bf.invert_result) bf.if_true else bf.if_false };
        }
    }
}

/// Z3 #294: Jump-thread `store_stack(const)` into a single-instruction `load_stack` +
/// `branch_cmp_imm`/`branch_nz` join block (eliminates `Try(I64, InvalidNumStr)` tag
/// store/load/branch on the `int_from_str` fast path in `aoc_parse_160k`).
fn threadStackConstBranches(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const vc: usize = func.vreg_count;
    if (vc == 0 or func.stack_slots.items.len == 0) return;

    const use_count = try allocator.alloc(u32, vc);
    defer allocator.free(use_count);
    @memset(use_count, 0);
    const def_count = try allocator.alloc(u32, vc);
    defer allocator.free(def_count);
    const const_val = try allocator.alloc(?i64, vc);
    defer allocator.free(const_val);
    const copy_src = try allocator.alloc(?MachIR.VReg, vc);
    defer allocator.free(copy_src);
    try analyzeSingleDefs(allocator, func, def_count, const_val, copy_src);

    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            for (inst.operands().useSlice()) |u| {
                if (u != .none and u.index() < vc) use_count[u.index()] +|= 1;
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            if (t_uses[k] != .none and t_uses[k].index() < vc) use_count[t_uses[k].index()] +|= 1;
        }
    }

    for (func.blocks.items, 0..) |*pblk, pi| {
        if (pblk.term != .jump) continue;
        const jbid = pblk.term.jump;
        if (jbid.index() == pi) continue;
        const jblk = &func.blocks.items[jbid.index()];
        if (jblk.insts.items.len == 0 or jblk.insts.items.len > 2 or jblk.insts.items[0] != .load_stack) continue;
        const ld = jblk.insts.items[0].load_stack;
        if (ld.kind.isFloat() or ld.dst.index() >= vc or use_count[ld.dst.index()] != 1) continue;

        // Match either 1-inst `[load_stack]` + `branch_nz`/`branch_cmp_imm`,
        // or 2-inst `[load_stack, const_i64]` + `branch_cmp(ld.dst, c.dst)`.
        var cmp_cond_opt: ?MachIR.CondKind = null;
        var cmp_rhs_imm: i64 = 0;
        var t_tgt: MachIR.BlockId = undefined;
        var f_tgt: MachIR.BlockId = undefined;
        if (jblk.insts.items.len == 1) {
            switch (jblk.term) {
                .branch_nz => |b| if (b.cond == ld.dst) {
                    cmp_cond_opt = .ne;
                    cmp_rhs_imm = 0;
                    t_tgt = b.if_nonzero;
                    f_tgt = b.if_zero;
                },
                .branch_cmp_imm => |b| if (b.lhs == ld.dst) {
                    cmp_cond_opt = b.cond;
                    cmp_rhs_imm = b.imm;
                    t_tgt = b.if_true;
                    f_tgt = b.if_false;
                },
                .branch_cmp => |b| if (b.lhs == ld.dst and b.rhs.index() < vc and const_val[b.rhs.index()] != null) {
                    cmp_cond_opt = b.cond;
                    cmp_rhs_imm = const_val[b.rhs.index()].?;
                    t_tgt = b.if_true;
                    f_tgt = b.if_false;
                },
                .jump, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => {},
            }
        } else if (jblk.insts.items[1] == .const_i64 and jblk.term == .branch_cmp) {
            const ci = jblk.insts.items[1].const_i64;
            const bc = jblk.term.branch_cmp;
            if (bc.lhs == ld.dst and bc.rhs == ci.dst and ci.dst.index() < vc and use_count[ci.dst.index()] == 1) {
                cmp_cond_opt = bc.cond;
                cmp_rhs_imm = ci.value;
                t_tgt = bc.if_true;
                f_tgt = bc.if_false;
            }
        }
        const cmp_cond = cmp_cond_opt orelse continue;

        const l_start = ld.slot_offset;
        const l_end = l_start + ld.kind.byteSize();

        // Scan `pblk` backwards for the last write to `[l_start, l_end)`.
        var found_const: ?i64 = null;
        var k: usize = pblk.insts.items.len;
        while (k > 0) {
            k -= 1;
            const inst = pblk.insts.items[k];
            if (inst.operands().is_call or inst == .store_mem or inst == .store_mem_idx or inst == .store64 or inst == .vstore128 or inst == .mem_copy) {
                break;
            }
            if (inst == .store_stack) {
                const st = inst.store_stack;
                const s_start = st.slot_offset;
                const s_end = s_start + st.kind.byteSize();
                if (s_end <= l_start or s_start >= l_end) continue;
                if (s_start == l_start and (st.kind == ld.kind or st.kind == .u64)) {
                    // Resolve `st.value` via local backward scan (following `mov`) or global single-def `const_val` (LICM-hoisted!).
                    var cur_vr = st.value;
                    var ci: usize = k;
                    var clob_before = false;
                    while (ci > 0) {
                        ci -= 1;
                        const cinst = pblk.insts.items[ci];
                        if (cinst == .const_i64 and cinst.const_i64.dst == cur_vr) {
                            found_const = cinst.const_i64.value;
                            break;
                        }
                        if (cinst == .mov and cinst.mov.dst == cur_vr) {
                            cur_vr = cinst.mov.src;
                            continue;
                        }
                        var clob = false;
                        for (cinst.operands().defSlice()) |d| {
                            if (d == cur_vr) {
                                clob = true;
                                break;
                            }
                        }
                        if (clob) {
                            clob_before = true;
                            break;
                        }
                    }
                    if (found_const == null and !clob_before and cur_vr.index() < vc) {
                        found_const = const_val[cur_vr.index()];
                    }
                }
                break;
            }
        }
        const raw_val = found_const orelse continue;
        const uval: u64 = switch (ld.kind) {
            .u8 => @as(u64, @bitCast(raw_val)) & 0xFF,
            .i8 => @bitCast(@as(i64, @as(i8, @truncate(raw_val)))),
            .u16 => @as(u64, @bitCast(raw_val)) & 0xFFFF,
            .i16 => @bitCast(@as(i64, @as(i16, @truncate(raw_val)))),
            .u32 => @as(u64, @bitCast(raw_val)) & 0xFFFF_FFFF,
            .i32 => @bitCast(@as(i64, @as(i32, @truncate(raw_val)))),
            .u64 => @as(u64, @bitCast(raw_val)),
            .f32, .f64 => continue,
        };
        const sval: i64 = @bitCast(uval);
        const rhs_u: u64 = @bitCast(cmp_rhs_imm);
        const cond_met = switch (cmp_cond) {
            .eq => uval == rhs_u,
            .ne => uval != rhs_u,
            .lt_u => uval < rhs_u,
            .le_u => uval <= rhs_u,
            .gt_u => uval > rhs_u,
            .ge_u => uval >= rhs_u,
            .lt_s => sval < cmp_rhs_imm,
            .le_s => sval <= cmp_rhs_imm,
            .gt_s => sval > cmp_rhs_imm,
            .ge_s => sval >= cmp_rhs_imm,
        };
        pblk.term = .{ .jump = if (cond_met) t_tgt else f_tgt };
    }
}

/// Z3 #294 + #300: Eliminate duplicate dominated `branch_cmp(.ge_u/.lt_u, idx, len)` and
/// `cmp_trap(.ge_u, idx, len)` bounds checks along single-predecessor chains AND 2-predecessor
/// joins where ALL predecessors prove `idx <u len` (eliminates 3 duplicate heap bounds checks
/// per iteration in `dijkstra_512` sift-down / sift-up and `closure_pipe`).
fn eliminateDominatedBoundsChecks(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    if (n < 2) return;

    const pred_count = try allocator.alloc(u32, n);
    defer allocator.free(pred_count);
    const pred0 = try allocator.alloc(u32, n);
    defer allocator.free(pred0);
    const pred1 = try allocator.alloc(u32, n);
    defer allocator.free(pred1);
    const reachable = try allocator.alloc(bool, n);
    defer allocator.free(reachable);
    const vc: usize = func.vreg_count;
    const def_count = try allocator.alloc(u32, vc);
    defer allocator.free(def_count);
    const const_val = try allocator.alloc(?i64, vc);
    defer allocator.free(const_val);
    const copy_src = try allocator.alloc(?MachIR.VReg, vc);
    defer allocator.free(copy_src);

    const addPred = struct {
        fn add(pc: []u32, p0: []u32, p1: []u32, succ: usize, pred: u32) void {
            const c = pc[succ];
            if (c == 0) {
                p0[succ] = pred;
            } else if (c == 1) {
                if (p0[succ] == pred) return;
                p1[succ] = pred;
            }
            pc[succ] = c +| 1;
        }
    }.add;

    const Checker = struct {
        func: *const MachIR.Func,
        sched: *const Schedule.Layout,
        pred_count: []const u32,
        pred0: []const u32,
        pred1: []const u32,
        const_val: []const ?i64,

        fn vregModifiedInLoop(self: @This(), hdr_bid: MachIR.BlockId, vr: MachIR.VReg) bool {
            for (self.sched.block_order) |bid| {
                if (!self.sched.isInLoop(bid, hdr_bid)) continue;
                for (self.func.blocks.items[bid.index()].insts.items) |inst| {
                    if (inst == .mov and inst.mov.dst == inst.mov.src) continue;
                    for (inst.operands().defSlice()) |d| {
                        if (d == vr) return true;
                    }
                }
            }
            return false;
        }

        fn provenInBlockPrefix(self: @This(), bi: usize, limit: usize, idx_vr_in: MachIR.VReg, len_vr_in: MachIR.VReg, depth: u8, allow_eq: bool) bool {
            if (allow_eq and idx_vr_in == len_vr_in) return true;
            const blk = &self.func.blocks.items[bi];
            var idx_vr = idx_vr_in;
            var len_vr = len_vr_in;
            var k: usize = limit;
            while (k > 0) {
                k -= 1;
                const inst = blk.insts.items[k];
                if (inst == .cmp_trap and inst.cmp_trap.cond == .ge_u and
                    inst.cmp_trap.lhs == idx_vr and inst.cmp_trap.rhs == len_vr)
                {
                    return true;
                }
                if (inst == .mov) {
                    if (inst.mov.dst == idx_vr) {
                        idx_vr = inst.mov.src;
                        if (allow_eq and idx_vr == len_vr) return true;
                        continue;
                    }
                    if (inst.mov.dst == len_vr) {
                        len_vr = inst.mov.src;
                        if (allow_eq and idx_vr == len_vr) return true;
                        continue;
                    }
                }
                if (inst == .select and inst.select.dst == idx_vr and depth >= 1) {
                    const sel = inst.select;
                    return self.provenInBlockPrefix(bi, k, sel.true_val, len_vr, depth - 1, allow_eq) and
                        self.provenInBlockPrefix(bi, k, sel.false_val, len_vr, depth - 1, allow_eq);
                }
                if (inst == .select_imm and inst.select_imm.dst == idx_vr and depth >= 1) {
                    const sel = inst.select_imm;
                    return self.provenInBlockPrefix(bi, k, sel.true_val, len_vr, depth - 1, allow_eq) and
                        self.provenInBlockPrefix(bi, k, sel.false_val, len_vr, depth - 1, allow_eq);
                }
                for (inst.operands().defSlice()) |d| {
                    if (d == idx_vr or d == len_vr) return false;
                }
            }
            if (depth == 0) return false;
            return self.provenAtEntry(bi, idx_vr, len_vr, depth - 1, allow_eq);
        }

        fn resolveTrailingMov(self: @This(), bi_in: usize, vr_in: MachIR.VReg) MachIR.VReg {
            var cur = vr_in;
            var bi = bi_in;
            var visited: [3]usize = undefined;
            var hops: u8 = 0;
            while (hops < 3) : (hops += 1) {
                const insts = self.func.blocks.items[bi].insts.items;
                var clob = false;
                var k: usize = insts.len;
                while (k > 0) {
                    k -= 1;
                    const inst = insts[k];
                    if (inst == .mov and inst.mov.dst == cur) {
                        var src_clob = vregRedefinedAfter(insts, k + 1, inst.mov.src);
                        if (!src_clob) {
                            for (visited[0..hops]) |vbi| {
                                if (vregRedefinedAfter(self.func.blocks.items[vbi].insts.items, 0, inst.mov.src)) {
                                    src_clob = true;
                                    break;
                                }
                            }
                        }
                        if (src_clob) {
                            clob = true;
                            break;
                        }
                        cur = inst.mov.src;
                        continue;
                    }
                    for (inst.operands().defSlice()) |d| {
                        if (d == cur) {
                            clob = true;
                            break;
                        }
                    }
                    if (clob) break;
                }
                if (clob or self.pred_count[bi] != 1) break;
                visited[hops] = bi;
                const pi: usize = self.pred0[bi];
                var seen = false;
                for (visited[0 .. hops + 1]) |vbi| {
                    if (vbi == pi) seen = true;
                }
                if (seen) break;
                bi = pi;
            }
            return cur;
        }

        fn vregShrinkingParentInLoop(self: @This(), hdr_bid: MachIR.BlockId, vr: MachIR.VReg) bool {
            // Z3 #342(c): Verify every in-loop def of `vr` is a strictly-shrinking heap parent step
            // `vr = (vr - 1) >>u s` (`s >= 1`), matching `sub_imm(t, vr, 1); lsr_imm(p, t, s); mov(vr, p)`.
            var saw_def = false;
            for (self.sched.block_order) |bid| {
                if (!self.sched.isInLoop(bid, hdr_bid)) continue;
                const insts = self.func.blocks.items[bid.index()].insts.items;
                for (insts, 0..) |inst, idx| {
                    if (inst == .mov and inst.mov.dst == inst.mov.src) continue;
                    var defs_vr = false;
                    for (inst.operands().defSlice()) |d| {
                        if (d == vr) {
                            defs_vr = true;
                            break;
                        }
                    }
                    if (!defs_vr) continue;
                    saw_def = true;
                    if (inst != .mov or inst.mov.dst != vr) return false;
                    const p_vr = inst.mov.src;
                    // Walk backwards in `insts[0..idx]` (and up to 2 single-pred predecessors inside `hdr_bid`'s
                    // loop, e.g. `dijkstra_512` sift-up where `sub+lsr` sits in the header and `mov(vr, p)` sits
                    // in the swap block!) to match `p_vr = lsr_imm(t_vr, s >= 1)` then `t_vr = sub_imm(vr, 1)`.
                    var want_t: MachIR.VReg = .none;
                    var matched = false;
                    var scan_bi: usize = bid.index();
                    var scan_k: usize = idx;
                    var hops: u8 = 0;
                    scan: while (true) {
                        while (scan_k > 0) {
                            scan_k -= 1;
                            const pi = self.func.blocks.items[scan_bi].insts.items[scan_k];
                            if (want_t == .none) {
                                if (pi == .lsr_imm and pi.lsr_imm.dst == p_vr and pi.lsr_imm.shift >= 1) {
                                    want_t = pi.lsr_imm.lhs;
                                    continue;
                                }
                                for (pi.operands().defSlice()) |d| {
                                    if (d == p_vr or d == vr) break :scan;
                                }
                            } else {
                                if (pi == .sub_imm and pi.sub_imm.dst == want_t and pi.sub_imm.lhs == vr and pi.sub_imm.imm == 1) {
                                    matched = true;
                                    break :scan;
                                }
                                for (pi.operands().defSlice()) |d| {
                                    if (d == want_t or d == vr) break :scan;
                                }
                            }
                        }
                        if (hops >= 2 or self.pred_count[scan_bi] != 1) break;
                        const prev_bi = self.pred0[scan_bi];
                        if (prev_bi == scan_bi) break;
                        scan_bi = prev_bi;
                        scan_k = self.func.blocks.items[scan_bi].insts.items.len;
                        hops += 1;
                    }
                    if (!matched) return false;
                }
            }
            return saw_def;
        }

        fn provenOnEdge(self: @This(), pi: usize, cur_bid: MachIR.BlockId, idx_vr_in: MachIR.VReg, len_vr_in: MachIR.VReg, depth: u8, allow_eq: bool) bool {
            if (allow_eq and idx_vr_in == len_vr_in) return true;
            const pblk = &self.func.blocks.items[pi];
            const idx_e = self.resolveTrailingMov(pi, idx_vr_in);
            const len_e = self.resolveTrailingMov(pi, len_vr_in);
            if (allow_eq and idx_e == len_e) return true;
            if (pblk.term == .branch_cmp) {
                const pbc = pblk.term.branch_cmp;
                const edge_lt = (pbc.cond == .ge_u and pbc.if_false == cur_bid and pbc.if_true != cur_bid) or
                    (pbc.cond == .lt_u and pbc.if_true == cur_bid and pbc.if_false != cur_bid);
                const edge_le = edge_lt or
                    (pbc.cond == .gt_u and pbc.if_false == cur_bid and pbc.if_true != cur_bid) or
                    (pbc.cond == .le_u and pbc.if_true == cur_bid and pbc.if_false != cur_bid);
                if (allow_eq and edge_le and (pbc.lhs == idx_vr_in or pbc.lhs == idx_e) and (pbc.rhs == len_vr_in or pbc.rhs == len_e)) {
                    return true;
                }
                if (edge_lt) {
                    // Direct `idx <u len`:
                    if ((pbc.lhs == idx_vr_in or pbc.lhs == idx_e) and (pbc.rhs == len_vr_in or pbc.rhs == len_e)) return true;
                    // Z3 #321(a) & #334(a): Transitive `idx <u bound && bound <=u len => idx <u len`:
                    if ((pbc.lhs == idx_vr_in or pbc.lhs == idx_e) and pbc.rhs != len_vr_in and pbc.rhs != len_e and depth >= 1) {
                        if (self.provenInBlockPrefix(pi, pblk.insts.items.len, pbc.rhs, len_vr_in, depth - 1, true)) {
                            return true;
                        }
                    }
                    // Z3 #321(b) & #334(a): Binary-heap parent bound `2*p + 1 <u bound <=u len => p <u len`:
                    if (pbc.lhs != idx_vr_in and pbc.lhs != idx_e and depth >= 1) {
                        // Match `pbc.lhs = uadd_trap_imm/add_imm(p2, 1)` + `p2 = uadd_trap(idx, idx)` in `pblk`.
                        // Since `p2 = uadd_trap(idx, idx)` is even and did not overflow (`p2 <= 2^64 - 2`),
                        // `p2 + 1 <= 2^64 - 1` cannot overflow even when lowered to plain `add_imm(p2, 1)`.
                        var want_p2: MachIR.VReg = .none;
                        var matched_parent = false;
                        var m: usize = pblk.insts.items.len;
                        parent_scan: while (m > 0) {
                            m -= 1;
                            const mi = pblk.insts.items[m];
                            if (want_p2 == .none) {
                                if (mi == .uadd_trap_imm and mi.uadd_trap_imm.dst == pbc.lhs and mi.uadd_trap_imm.imm == 1) {
                                    want_p2 = mi.uadd_trap_imm.lhs;
                                    continue;
                                }
                                if (mi == .add_imm and mi.add_imm.dst == pbc.lhs and mi.add_imm.imm == 1) {
                                    want_p2 = mi.add_imm.lhs;
                                    continue;
                                }
                                for (mi.operands().defSlice()) |d| {
                                    if (d == pbc.lhs or d == idx_vr_in or d == idx_e) break :parent_scan;
                                }
                            } else {
                                if (mi == .uadd_trap and mi.uadd_trap.dst == want_p2 and
                                    ((mi.uadd_trap.lhs == idx_vr_in and mi.uadd_trap.rhs == idx_vr_in) or
                                        (mi.uadd_trap.lhs == idx_e and mi.uadd_trap.rhs == idx_e)))
                                {
                                    matched_parent = true;
                                    break :parent_scan;
                                }
                                for (mi.operands().defSlice()) |d| {
                                    if (d == want_p2 or d == idx_vr_in or d == idx_e) break :parent_scan;
                                }
                            }
                        }
                        if (matched_parent) {
                            if (pbc.rhs == len_vr_in or pbc.rhs == len_e or self.provenInBlockPrefix(pi, pblk.insts.items.len, pbc.rhs, len_vr_in, depth - 1, true)) {
                                return true;
                            }
                        }
                    }
                }
            }
            return self.provenInBlockPrefix(pi, pblk.insts.items.len, idx_vr_in, len_vr_in, depth, allow_eq);
        }

        fn uniqueExtPredForLoopHeader(self: @This(), cur_bid: MachIR.BlockId) ?struct { ext: usize, back_preds: [4]usize, back_count: usize } {
            var ext_p: ?usize = null;
            var ext_cnt: u32 = 0;
            var back_preds: [4]usize = undefined;
            var back_cnt: usize = 0;
            for (self.sched.block_order) |pbid| {
                const pi = pbid.index();
                const pblk = &self.func.blocks.items[pi];
                var enters = false;
                var sbuf: [2]MachIR.BlockId = undefined;
                for (self.func.termSuccs(pblk.term, &sbuf)) |s| {
                    if (s == cur_bid) enters = true;
                }
                if (pblk.term == .jump_table) {
                    const jt = pblk.term.jump_table;
                    for (self.func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                        if (tgt == cur_bid) enters = true;
                    }
                }
                var tb_buf: [2]MachIR.BlockId = undefined;
                for (pblk.insts.items) |inst| {
                    for (inst.trapBlocks(&tb_buf)) |tb| {
                        if (tb == cur_bid) return null;
                    }
                }
                if (!enters) continue;
                if (self.sched.isInLoop(pbid, cur_bid)) {
                    if (back_cnt >= back_preds.len) return null;
                    back_preds[back_cnt] = pi;
                    back_cnt += 1;
                } else {
                    if (pi == cur_bid.index()) return null;
                    ext_cnt += 1;
                    ext_p = pi;
                }
            }
            if (ext_cnt == 1 and back_cnt >= 1) {
                return .{ .ext = ext_p.?, .back_preds = back_preds, .back_count = back_cnt };
            }
            return null;
        }

        // Z3 #345(a): Check whether a natural loop headed at `hdr_bid` with unique external entry `lh.ext`
        // is a standard `for elem in list` loop on `(idx_vr, len_vr)`:
        //   - On `lh.ext -> hdr_bid`: either `idx_vr <u len_vr` directly, OR `idx_vr == 0` and the edge tests `idx_vr != len_vr` (`0 != len => 0 <u len`).
        //   - Inside the loop: `len_vr` is unmodified; `idx_vr` is ONLY updated by `mov(idx_vr, idx_next)` on each backedge where `idx_next = add_imm/uadd_trap_imm(idx_vr, 1)` (with no other defs of `idx_vr` or `idx_next`), and every backedge `bp -> hdr_bid` tests `idx_next != len_vr` (or `idx_next <u len_vr`).
        // By induction (`i <u len && i + 1 != len => i + 1 <u len`), `idx_vr <u len_vr` holds at `hdr_bid`!
        fn isForListNeLoop(self: @This(), hdr_bid: MachIR.BlockId, idx_vr: MachIR.VReg, len_vr: MachIR.VReg, ext_pi: usize, back_preds: []const usize, depth: u8) bool {
            // 1. Verify entry `ext_pi -> hdr_bid` proves `idx_vr <u len_vr` (either directly or via
            //    `idx_vr == 0 && idx_vr != len_vr`, walking up 0..2 single-pred `.jump` preheader blocks
            //    inserted by `promoteLoopLocalStackSlots` that don't clobber `idx_vr`/`len_vr`!).
            var entry_ok = self.provenOnEdge(ext_pi, hdr_bid, idx_vr, len_vr, depth, false);
            if (!entry_ok) {
                var cur_ext: usize = ext_pi;
                var cur_tgt: MachIR.BlockId = hdr_bid;
                var cur_idx: MachIR.VReg = idx_vr;
                var cur_len: MachIR.VReg = len_vr;
                var pre_hops: u8 = 0;
                while (pre_hops < 3) : (pre_hops += 1) {
                    const ext_blk = &self.func.blocks.items[cur_ext];
                    if (ext_blk.term == .branch_cmp) {
                        const ebc = ext_blk.term.branch_cmp;
                        const is_ne_edge = (ebc.cond == .ne and ebc.if_true == cur_tgt and ebc.if_false != cur_tgt) or
                            (ebc.cond == .eq and ebc.if_false == cur_tgt and ebc.if_true != cur_tgt);
                        const idx_e = self.resolveTrailingMov(cur_ext, cur_idx);
                        const len_e = self.resolveTrailingMov(cur_ext, cur_len);
                        if (is_ne_edge) {
                            const pair_matches = ((ebc.lhs == cur_idx or ebc.lhs == idx_e) and (ebc.rhs == cur_len or ebc.rhs == len_e)) or
                                ((ebc.rhs == cur_idx or ebc.rhs == idx_e) and (ebc.lhs == cur_len or ebc.lhs == len_e));
                            if (pair_matches and self.provenImmInBlockPrefix(cur_ext, ext_blk.insts.items.len, cur_idx, 1, false, depth)) {
                                entry_ok = true;
                            }
                        }
                        break;
                    }
                    if (ext_blk.term == .jump and self.pred_count[cur_ext] == 1 and self.pred0[cur_ext] != cur_ext) {
                        // Walk backward through the single-pred `.jump` preheader, translating `mov` aliases!
                        var clob = false;
                        var pk: usize = ext_blk.insts.items.len;
                        while (pk > 0) {
                            pk -= 1;
                            const pi = ext_blk.insts.items[pk];
                            if (pi == .mov and pi.mov.dst == cur_idx) {
                                cur_idx = pi.mov.src;
                                continue;
                            }
                            if (pi == .mov and pi.mov.dst == cur_len) {
                                cur_len = pi.mov.src;
                                continue;
                            }
                            for (pi.operands().defSlice()) |d| {
                                if (d == cur_idx or d == cur_len) {
                                    clob = true;
                                    break;
                                }
                            }
                            if (clob) break;
                        }
                        if (clob) break;
                        cur_tgt = @fromBackingInt(@as(u32, @intCast(cur_ext)));
                        cur_ext = self.pred0[cur_ext];
                    } else {
                        break;
                    }
                }
            }
            if (!entry_ok) return false;

            // 2. Find the unique `+1` step `idx_next = add_imm/uadd_trap_imm(idx_vr, 1)` in `hdr_bid`
            //    and confirm `idx_vr` is ONLY written by `mov(idx_vr, idx_next)` inside the loop,
            //    and `idx_next` is never redefined after that step inside the loop.
            var idx_next: MachIR.VReg = .none;
            for (self.func.blocks.items[hdr_bid.index()].insts.items) |inst| {
                if (inst == .uadd_trap_imm and inst.uadd_trap_imm.lhs == idx_vr and inst.uadd_trap_imm.imm == 1) {
                    idx_next = inst.uadd_trap_imm.dst;
                    break;
                }
                if (inst == .add_imm and inst.add_imm.lhs == idx_vr and inst.add_imm.imm == 1) {
                    idx_next = inst.add_imm.dst;
                    break;
                }
                for (inst.operands().defSlice()) |d| {
                    if (d == idx_vr) return false;
                }
            }
            if (idx_next == .none or idx_next == idx_vr) return false;

            var next_defs: u32 = 0;
            for (self.sched.block_order) |bid| {
                if (!self.sched.isInLoop(bid, hdr_bid)) continue;
                for (self.func.blocks.items[bid.index()].insts.items) |inst| {
                    if (inst == .mov and inst.mov.dst == inst.mov.src) continue;
                    for (inst.operands().defSlice()) |d| {
                        if (d == idx_next) next_defs += 1;
                        if (d == idx_vr) {
                            if (inst != .mov or inst.mov.src != idx_next) return false;
                        }
                    }
                }
            }
            if (next_defs != 1) return false;

            // 3. Every backedge `bp -> hdr_bid` must take `idx_next != len_vr` (or `idx_next <u len_vr`)
            //    after copying `mov(idx_vr, idx_next)` (allowing copy alias of `len_vr`!).
            for (back_preds) |bp| {
                const bblk = &self.func.blocks.items[bp];
                if (bblk.term != .branch_cmp) return false;
                const bbc = bblk.term.branch_cmp;
                const is_ne = (bbc.cond == .ne and bbc.if_true == hdr_bid and bbc.if_false != hdr_bid) or
                    (bbc.cond == .eq and bbc.if_false == hdr_bid and bbc.if_true != hdr_bid);
                const is_lt = (bbc.cond == .lt_u and bbc.if_true == hdr_bid and bbc.if_false != hdr_bid) or
                    (bbc.cond == .ge_u and bbc.if_false == hdr_bid and bbc.if_true != hdr_bid);
                if (!is_ne and !is_lt) return false;
                // Resolve copy alias of `bbc.lhs` / `bbc.rhs` in `bp` and `hdr_bid`.
                const resLen = struct {
                    fn isLen(chk_self: anytype, b_i: usize, h_i: usize, cand: MachIR.VReg, target: MachIR.VReg) bool {
                        if (cand == target) return true;
                        if (chk_self.resolveTrailingMov(b_i, cand) == target) return true;
                        if (chk_self.resolveTrailingMov(h_i, cand) == target) return true;
                        return false;
                    }
                }.isLen;
                const lhs_is_next = (bbc.lhs == idx_next or bbc.lhs == idx_vr);
                const rhs_is_next = (bbc.rhs == idx_next or bbc.rhs == idx_vr);
                const ok = if (is_lt)
                    (lhs_is_next and resLen(self, bp, hdr_bid.index(), bbc.rhs, len_vr))
                else
                    ((lhs_is_next and resLen(self, bp, hdr_bid.index(), bbc.rhs, len_vr)) or
                        (rhs_is_next and resLen(self, bp, hdr_bid.index(), bbc.lhs, len_vr)));
                if (!ok) return false;
            }
            return true;
        }

        fn provenAtEntry(self: @This(), bi: usize, idx_vr: MachIR.VReg, len_vr: MachIR.VReg, depth: u8, allow_eq: bool) bool {
            if (allow_eq and idx_vr == len_vr) return true;
            const pc = self.pred_count[bi];
            const cur_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(bi)));
            if (pc == 1) {
                const pi: usize = self.pred0[bi];
                if (pi == bi) return false;
                return self.provenOnEdge(pi, cur_bid, idx_vr, len_vr, depth, allow_eq);
            } else if (pc >= 2 and depth >= 1) {
                // Loop-invariant induction across natural loop header (with 1 external entry + 1..4 backedges,
                // e.g. `dijkstra_512` sift-down with 2 backedges!): if neither `idx_vr` nor `len_vr` is
                // modified in the loop, proving `idx_vr <u/<=u len_vr` on `ext` proves it on every iteration!
                if (self.uniqueExtPredForLoopHeader(cur_bid)) |lh| {
                    if (!self.vregModifiedInLoop(cur_bid, len_vr)) {
                        if (!self.vregModifiedInLoop(cur_bid, idx_vr)) {
                            return self.provenOnEdge(lh.ext, cur_bid, idx_vr, len_vr, depth - 1, allow_eq);
                        }
                        // Z3 #342(c): Shrinking heap-parent sift-up induction (`c > 0 && c <u len => ((c-1)>>u 1) <u len`):
                        if (!allow_eq and self.vregShrinkingParentInLoop(cur_bid, idx_vr) and
                            self.provenOnEdge(lh.ext, cur_bid, idx_vr, len_vr, depth - 1, false) and
                            self.provenImmAtEntry(bi, idx_vr, 1, true, depth - 1))
                        {
                            return true;
                        }
                        // Z3 #345(a): `for elem in list` `!=` induction (`0 != len && (i <u len && i + 1 != len => i + 1 <u len)`):
                        if (self.isForListNeLoop(cur_bid, idx_vr, len_vr, lh.ext, lh.back_preds[0..lh.back_count], depth - 1)) {
                            return true;
                        }
                    }
                    return false;
                }
                if (pc == 2) {
                    const pa: usize = self.pred0[bi];
                    const pb: usize = self.pred1[bi];
                    if (pa == bi or pb == bi) return false;
                    return self.provenOnEdge(pa, cur_bid, idx_vr, len_vr, depth - 1, allow_eq) and
                        self.provenOnEdge(pb, cur_bid, idx_vr, len_vr, depth - 1, allow_eq);
                }
            }
            return false;
        }

        // Z3 #337: Prove `vr <u k` (`need_ge == false`) or `vr >=u k` (`need_ge == true`), for `k >= 0`.
        fn provenImmInBlockPrefix(self: @This(), bi: usize, limit: usize, vr_in: MachIR.VReg, k: i64, need_ge: bool, depth: u8) bool {
            const blk = &self.func.blocks.items[bi];
            var vr = vr_in;
            if (constOf(self.const_val, vr)) |val| {
                if (val < 0) return false;
                return if (need_ge) (val >= k) else (val < k);
            }
            var i: usize = limit;
            while (i > 0) {
                i -= 1;
                const inst = blk.insts.items[i];
                if (inst == .const_i64 and inst.const_i64.dst == vr) {
                    const val = inst.const_i64.value;
                    if (val < 0) return false;
                    return if (need_ge) (val >= k) else (val < k);
                }
                if (inst == .mov and inst.mov.dst == vr) {
                    vr = inst.mov.src;
                    if (constOf(self.const_val, vr)) |val| {
                        if (val < 0) return false;
                        return if (need_ge) (val >= k) else (val < k);
                    }
                    continue;
                }
                for (inst.operands().defSlice()) |d| {
                    if (d == vr) return false;
                }
            }
            if (depth == 0) return false;
            return self.provenImmAtEntry(bi, vr, k, need_ge, depth - 1);
        }

        fn provenImmOnEdge(self: @This(), pi: usize, cur_bid: MachIR.BlockId, vr: MachIR.VReg, k: i64, need_ge: bool, depth: u8) bool {
            const pblk = &self.func.blocks.items[pi];
            if (pblk.term == .branch_cmp_imm) {
                const pbc = pblk.term.branch_cmp_imm;
                const vr_e = self.resolveTrailingMov(pi, vr);
                if ((pbc.lhs == vr or pbc.lhs == vr_e) and pbc.imm >= 0 and pbc.if_true != pbc.if_false) {
                    if (!need_ge) {
                        const edge_lt = (pbc.cond == .lt_u and pbc.if_true == cur_bid) or
                            (pbc.cond == .ge_u and pbc.if_false == cur_bid);
                        if (edge_lt and pbc.imm <= k) return true;
                        const edge_le = (pbc.cond == .le_u and pbc.if_true == cur_bid) or
                            (pbc.cond == .gt_u and pbc.if_false == cur_bid);
                        if (edge_le and pbc.imm < k) return true;
                    } else {
                        const edge_ge = (pbc.cond == .ge_u and pbc.if_true == cur_bid) or
                            (pbc.cond == .lt_u and pbc.if_false == cur_bid);
                        if (edge_ge and pbc.imm >= k) return true;
                        const edge_gt = (pbc.cond == .gt_u and pbc.if_true == cur_bid) or
                            (pbc.cond == .le_u and pbc.if_false == cur_bid);
                        if (edge_gt and pbc.imm < std.math.maxInt(i64) and pbc.imm + 1 >= k) return true;
                    }
                }
            } else if (need_ge and k == 1 and pblk.term == .branch_nz) {
                const bn = pblk.term.branch_nz;
                const vr_e = self.resolveTrailingMov(pi, vr);
                if ((bn.cond == vr or bn.cond == vr_e) and bn.if_nonzero == cur_bid and bn.if_zero != cur_bid) {
                    return true;
                }
            } else if (need_ge and k == 1 and pblk.term == .branch_cmp) {
                // Any unsigned `a <u b` proves `b >=u 1`.
                const pbc = pblk.term.branch_cmp;
                const vr_e = self.resolveTrailingMov(pi, vr);
                const edge_lt = (pbc.cond == .lt_u and pbc.if_true == cur_bid and pbc.if_false != cur_bid) or
                    (pbc.cond == .ge_u and pbc.if_false == cur_bid and pbc.if_true != cur_bid);
                if (edge_lt and (pbc.rhs == vr or pbc.rhs == vr_e)) return true;
            }
            return self.provenImmInBlockPrefix(pi, pblk.insts.items.len, vr, k, need_ge, depth);
        }

        fn provenImmAtEntry(self: @This(), bi: usize, vr: MachIR.VReg, k: i64, need_ge: bool, depth: u8) bool {
            const pc = self.pred_count[bi];
            const cur_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(bi)));
            if (pc == 1) {
                const pi: usize = self.pred0[bi];
                if (pi == bi) return false;
                return self.provenImmOnEdge(pi, cur_bid, vr, k, need_ge, depth);
            } else if (pc >= 2 and depth >= 1) {
                if (self.uniqueExtPredForLoopHeader(cur_bid)) |lh| {
                    if (!self.vregModifiedInLoop(cur_bid, vr)) {
                        return self.provenImmOnEdge(lh.ext, cur_bid, vr, k, need_ge, depth - 1);
                    }
                    // Loop IV bounded on entry AND every backedge (e.g. `nbody_f64` `i = 0; while i < 5`):
                    if (!self.provenImmOnEdge(lh.ext, cur_bid, vr, k, need_ge, depth - 1)) return false;
                    for (lh.back_preds[0..lh.back_count]) |bp| {
                        // Direct edge test only on backedges (depth = 0) so recursion cannot cycle!
                        const bblk = &self.func.blocks.items[bp];
                        if (bblk.term != .branch_cmp_imm) return false;
                        const bbc = bblk.term.branch_cmp_imm;
                        var matches_lhs = (bbc.lhs == vr);
                        if (!matches_lhs) {
                            var cur = vr;
                            var bi_k: usize = bblk.insts.items.len;
                            while (bi_k > 0) {
                                bi_k -= 1;
                                const binst = bblk.insts.items[bi_k];
                                if (binst == .mov and binst.mov.dst == cur) {
                                    if (vregRedefinedAfter(bblk.insts.items, bi_k + 1, binst.mov.src)) break;
                                    cur = binst.mov.src;
                                    if (bbc.lhs == cur) {
                                        matches_lhs = true;
                                        break;
                                    }
                                    continue;
                                }
                                var clob = false;
                                for (binst.operands().defSlice()) |d| {
                                    if (d == cur) {
                                        clob = true;
                                        break;
                                    }
                                }
                                if (clob) break;
                            }
                        }
                        if (!matches_lhs or bbc.imm < 0 or bbc.if_true == bbc.if_false) return false;
                        if (!need_ge) {
                            const ok = ((bbc.cond == .lt_u and bbc.if_true == cur_bid) or
                                (bbc.cond == .ge_u and bbc.if_false == cur_bid)) and bbc.imm <= k;
                            if (!ok) return false;
                        } else {
                            const ok_ge = ((bbc.cond == .ge_u and bbc.if_true == cur_bid) or
                                (bbc.cond == .lt_u and bbc.if_false == cur_bid)) and bbc.imm >= k;
                            const ok_gt = ((bbc.cond == .gt_u and bbc.if_true == cur_bid) or
                                (bbc.cond == .le_u and bbc.if_false == cur_bid)) and
                                bbc.imm < std.math.maxInt(i64) and bbc.imm + 1 >= k;
                            if (!ok_ge and !ok_gt) return false;
                        }
                    }
                    return true;
                }
                if (pc == 2) {
                    const pa: usize = self.pred0[bi];
                    const pb: usize = self.pred1[bi];
                    if (pa == bi or pb == bi) return false;
                    return self.provenImmOnEdge(pa, cur_bid, vr, k, need_ge, depth - 1) and
                        self.provenImmOnEdge(pb, cur_bid, vr, k, need_ge, depth - 1);
                }
            }
            return false;
        }
    };

    // Iterate to convergence (up to 8 passes) so cascading eliminations inside guarded loops
    // (e.g. `dijkstra_512` 6-check sift-down) collapse OOB predecessor merges step by step!
    for (0..8) |_| {
        @memset(pred_count, 0);
        @memset(pred0, 0);
        @memset(pred1, 0);
        @memset(reachable, false);

        var sched = try Schedule.orderBlocks(allocator, func);
        defer sched.deinit(allocator);
        for (sched.block_order) |bid| {
            reachable[bid.index()] = true;
        }
        for (sched.block_order) |bid| {
            const bi = bid.index();
            const blk = &func.blocks.items[bi];
            const p: u32 = @intCast(bi);
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(blk.term, &sbuf)) |s| {
                addPred(pred_count, pred0, pred1, s.index(), p);
            }
            if (blk.term == .jump_table) {
                const jt = blk.term.jump_table;
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |tgt| {
                    addPred(pred_count, pred0, pred1, tgt.index(), p);
                }
            }
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (blk.insts.items) |inst| {
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    addPred(pred_count, pred0, pred1, tb.index(), p);
                }
            }
        }

        try analyzeSingleDefs(allocator, func, def_count, const_val, copy_src);
        const chk = Checker{ .func = func, .sched = &sched, .pred_count = pred_count, .pred0 = pred0, .pred1 = pred1, .const_val = const_val };
        var changed = false;

        for (func.blocks.items, 0..) |*blk, bi| {
            if (!reachable[bi]) continue;
            // 1. Eliminate `cmp_trap(.ge_u, idx, len)` instructions proven by entry predecessors or earlier `cmp_trap` in `blk`,
            //    and (Z3 #345(a)) fold `uadd_trap_imm(i, 1)` -> `add_imm(i, 1)` and `usub_trap(len, i + 1)` -> `sub_wrap`
            //    when `i <u len` is proven at the step!
            var write_i: usize = 0;
            for (blk.insts.items, 0..) |inst_orig, orig_i| {
                var inst = inst_orig;
                var redundant = false;
                if (inst == .cmp_trap and inst.cmp_trap.cond == .ge_u) {
                    if (chk.provenInBlockPrefix(bi, write_i, inst.cmp_trap.lhs, inst.cmp_trap.rhs, 14, false)) {
                        redundant = true;
                    } else if (constOf(const_val, inst.cmp_trap.rhs)) |kv| {
                        if (kv >= 0 and chk.provenImmInBlockPrefix(bi, write_i, inst.cmp_trap.lhs, kv, false, 14)) {
                            redundant = true;
                        }
                    }
                } else if (inst == .uadd_trap_imm and inst.uadd_trap_imm.imm == 1) {
                    // Check if any `usub_trap(len_vr, dst)` follows in `blk` with `lhs <u len_vr` proven.
                    const uai = inst.uadd_trap_imm;
                    for (blk.insts.items[orig_i + 1 ..]) |later| {
                        if (later == .usub_trap and later.usub_trap.rhs == uai.dst) {
                            if (chk.provenInBlockPrefix(bi, write_i, uai.lhs, later.usub_trap.lhs, 14, false)) {
                                inst = .{ .add_imm = .{ .dst = uai.dst, .lhs = uai.lhs, .imm = 1 } };
                                changed = true;
                                break;
                            }
                        }
                    }
                } else if (inst == .usub_trap) {
                    const us = inst.usub_trap;
                    var scan_k: usize = write_i;
                    while (scan_k > 0) {
                        scan_k -= 1;
                        const prev_inst = blk.insts.items[scan_k];
                        const step_lhs: ?MachIR.VReg = if (prev_inst == .add_imm and prev_inst.add_imm.dst == us.rhs and prev_inst.add_imm.imm == 1)
                            prev_inst.add_imm.lhs
                        else if (prev_inst == .uadd_trap_imm and prev_inst.uadd_trap_imm.dst == us.rhs and prev_inst.uadd_trap_imm.imm == 1)
                            prev_inst.uadd_trap_imm.lhs
                        else
                            null;
                        if (step_lhs) |sl| {
                            if (chk.provenInBlockPrefix(bi, scan_k, sl, us.lhs, 14, false)) {
                                inst = .{ .sub_wrap = .{ .dst = us.dst, .lhs = us.lhs, .rhs = us.rhs } };
                                changed = true;
                            }
                            break;
                        }
                        var clob = false;
                        for (prev_inst.operands().defSlice()) |d| {
                            if (d == us.rhs or d == us.lhs) {
                                clob = true;
                                break;
                            }
                        }
                        if (clob) break;
                    }
                }
                if (!redundant) {
                    blk.insts.items[write_i] = inst;
                    write_i += 1;
                } else {
                    changed = true;
                }
            }
            blk.insts.shrinkRetainingCapacity(write_i);

            // 2. Eliminate redundant `branch_cmp(.ge_u/.lt_u, idx, len)` and `branch_cmp_imm(.ge_u/.lt_u, vr, K)` terminators.
            if (blk.term == .branch_cmp) {
                const bc = blk.term.branch_cmp;
                if (bc.cond == .ge_u or bc.cond == .lt_u) {
                    const lt_tgt = if (bc.cond == .lt_u) bc.if_true else bc.if_false;
                    const ge_tgt = if (bc.cond == .ge_u) bc.if_true else bc.if_false;
                    if (chk.provenInBlockPrefix(bi, blk.insts.items.len, bc.lhs, bc.rhs, 14, false)) {
                        blk.term = .{ .jump = lt_tgt };
                        changed = true;
                    } else if (constOf(const_val, bc.rhs)) |kv| {
                        if (kv >= 0) {
                            if (chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bc.lhs, kv, false, 14)) {
                                blk.term = .{ .jump = lt_tgt };
                                changed = true;
                            } else if (chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bc.lhs, kv, true, 14)) {
                                blk.term = .{ .jump = ge_tgt };
                                changed = true;
                            }
                        }
                    } else if (constOf(const_val, bc.lhs)) |kv| {
                        if (kv == 0 and chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bc.rhs, 1, true, 14)) {
                            blk.term = .{ .jump = lt_tgt };
                            changed = true;
                        }
                    }
                }
            } else if (blk.term == .branch_cmp_imm) {
                const bc = blk.term.branch_cmp_imm;
                if (bc.imm >= 0 and (bc.cond == .ge_u or bc.cond == .lt_u)) {
                    const lt_tgt = if (bc.cond == .lt_u) bc.if_true else bc.if_false;
                    const ge_tgt = if (bc.cond == .ge_u) bc.if_true else bc.if_false;
                    if (chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bc.lhs, bc.imm, false, 14)) {
                        blk.term = .{ .jump = lt_tgt };
                        changed = true;
                    } else if (chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bc.lhs, bc.imm, true, 14)) {
                        blk.term = .{ .jump = ge_tgt };
                        changed = true;
                    }
                } else if (bc.imm == 0 and (bc.cond == .eq or bc.cond == .ne or bc.cond == .gt_u or bc.cond == .le_u)) {
                    if (chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bc.lhs, 1, true, 14)) {
                        const nz_tgt = if (bc.cond == .ne or bc.cond == .gt_u) bc.if_true else bc.if_false;
                        blk.term = .{ .jump = nz_tgt };
                        changed = true;
                    }
                }
            } else if (blk.term == .branch_nz) {
                const bn = blk.term.branch_nz;
                if (bn.if_nonzero != bn.if_zero and chk.provenImmInBlockPrefix(bi, blk.insts.items.len, bn.cond, 1, true, 14)) {
                    blk.term = .{ .jump = bn.if_nonzero };
                    changed = true;
                }
            }
        }
        if (!changed) break;
    }
}

/// Lightweight late `stack_addr` -> `load_stack`/`store_stack` folding after dead OOB/slow-path
/// pruning removes conflicting `stack_addr` definitions on join-param VRegs.
fn foldKnownStackAddrAccesses(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const vreg_count: usize = func.vreg_count;
    if (vreg_count == 0 or func.stack_slots.items.len == 0) return;

    var has_sa = false;
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr) {
                has_sa = true;
                break;
            }
        }
        if (has_sa) break;
    }
    if (!has_sa) return;

    const SaState = enum(u8) { unvisited, known, conflict };
    const sa_state = try allocator.alloc(SaState, vreg_count);
    defer allocator.free(sa_state);
    @memset(sa_state, .unvisited);
    const sa_val = try allocator.alloc(u32, vreg_count);
    defer allocator.free(sa_val);
    @memset(sa_val, 0);
    for (func.params.items) |p| {
        if (p.index() < vreg_count) sa_state[p.index()] = .conflict;
    }

    while (true) {
        var sa_changed = false;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                if (ops.def_count == 0) continue;
                if (inst == .stack_addr) {
                    const di = inst.stack_addr.dst.index();
                    if (di >= vreg_count) continue;
                    const off = inst.stack_addr.slot_offset;
                    switch (sa_state[di]) {
                        .unvisited => {
                            sa_state[di] = .known;
                            sa_val[di] = off;
                            sa_changed = true;
                        },
                        .known => if (sa_val[di] != off) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        },
                        .conflict => {},
                    }
                } else if (inst == .mov) {
                    const m = inst.mov;
                    const di = m.dst.index();
                    const si = m.src.index();
                    if (di >= vreg_count) continue;
                    if (si >= vreg_count or sa_state[si] == .conflict) {
                        if (sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    } else if (sa_state[si] == .known) {
                        const off = sa_val[si];
                        switch (sa_state[di]) {
                            .unvisited => {
                                sa_state[di] = .known;
                                sa_val[di] = off;
                                sa_changed = true;
                            },
                            .known => if (sa_val[di] != off) {
                                sa_state[di] = .conflict;
                                sa_changed = true;
                            },
                            .conflict => {},
                        }
                    }
                } else if (inst == .add_imm) {
                    const ai = inst.add_imm;
                    const di = ai.dst.index();
                    const si = ai.lhs.index();
                    if (di >= vreg_count) continue;
                    if (si >= vreg_count or sa_state[si] == .conflict) {
                        if (sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    } else if (sa_state[si] == .known) {
                        const sum_u64: u64 = @as(u64, sa_val[si]) + @as(u64, ai.imm);
                        if (sum_u64 <= std.math.maxInt(u32)) {
                            const off: u32 = @intCast(sum_u64);
                            switch (sa_state[di]) {
                                .unvisited => {
                                    sa_state[di] = .known;
                                    sa_val[di] = off;
                                    sa_changed = true;
                                },
                                .known => if (sa_val[di] != off) {
                                    sa_state[di] = .conflict;
                                    sa_changed = true;
                                },
                                .conflict => {},
                            }
                        } else if (sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    }
                } else {
                    for (ops.defSlice()) |d| {
                        const di = d.index();
                        if (di < vreg_count and sa_state[di] != .conflict) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    }
                }
            }
        }
        if (!sa_changed) {
            for (func.blocks.items) |blk| {
                for (blk.insts.items) |inst| {
                    if (inst == .mov) {
                        const di = inst.mov.dst.index();
                        const si = inst.mov.src.index();
                        if (di < vreg_count and sa_state[di] == .known and (si >= vreg_count or sa_state[si] != .known)) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    } else if (inst == .add_imm) {
                        const di = inst.add_imm.dst.index();
                        const si = inst.add_imm.lhs.index();
                        if (di < vreg_count and sa_state[di] == .known and (si >= vreg_count or sa_state[si] != .known)) {
                            sa_state[di] = .conflict;
                            sa_changed = true;
                        }
                    }
                }
            }
            if (!sa_changed) break;
        }
    }

    for (func.blocks.items) |*blk| {
        for (blk.insts.items) |*inst_ptr| {
            if (inst_ptr.* == .load_mem) {
                const ld = inst_ptr.load_mem;
                if (ld.base.index() < vreg_count and sa_state[ld.base.index()] == .known) {
                    const sum: i64 = @as(i64, sa_val[ld.base.index()]) + @as(i64, ld.offset_bytes);
                    if (sum >= 0 and sum <= std.math.maxInt(i32)) {
                        inst_ptr.* = .{ .load_stack = .{ .dst = ld.dst, .slot_offset = @intCast(sum), .kind = ld.kind } };
                    }
                }
            } else if (inst_ptr.* == .load64) {
                const ld = inst_ptr.load64;
                if (ld.base.index() < vreg_count and sa_state[ld.base.index()] == .known) {
                    const sum: i64 = @as(i64, sa_val[ld.base.index()]) + @as(i64, ld.offset_bytes);
                    if (sum >= 0 and sum <= std.math.maxInt(i32)) {
                        inst_ptr.* = .{ .load_stack = .{ .dst = ld.dst, .slot_offset = @intCast(sum), .kind = .u64 } };
                    }
                }
            } else if (inst_ptr.* == .store_mem) {
                const st = inst_ptr.store_mem;
                if (st.base.index() < vreg_count and sa_state[st.base.index()] == .known) {
                    const sum: i64 = @as(i64, sa_val[st.base.index()]) + @as(i64, st.offset_bytes);
                    if (sum >= 0 and sum <= std.math.maxInt(i32)) {
                        inst_ptr.* = .{ .store_stack = .{ .slot_offset = @intCast(sum), .value = st.value, .kind = st.kind } };
                    }
                }
            } else if (inst_ptr.* == .store64) {
                const st = inst_ptr.store64;
                if (st.base.index() < vreg_count and sa_state[st.base.index()] == .known) {
                    const sum: i64 = @as(i64, sa_val[st.base.index()]) + @as(i64, st.offset_bytes);
                    if (sum >= 0 and sum <= std.math.maxInt(i32)) {
                        inst_ptr.* = .{ .store_stack = .{ .slot_offset = @intCast(sum), .value = st.value, .kind = .u64 } };
                    }
                }
            }
        }
    }
}

/// Z3 #336(a): Eliminate pure loop-local copy-cycles (`u1 = mov(v); u2 = mov(u1); v = mov(u2)`),
/// deleting no-op latch writebacks so loop-invariant list lengths (e.g. `dijkstra_512` `heap.len`
/// across `List.set` in sift-down & sift-up!) have zero defs inside the loop.
fn eliminateLoopCopyCycles(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    const vc: usize = func.vreg_count;
    if (n < 2 or vc == 0) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const in_loop = try allocator.alloc(bool, n);
    defer allocator.free(in_loop);
    // Per-VReg copy-equivalence origin inside current loop:
    // `.none` = not written in `L`, valid VReg = every in-loop def copies from this root, `invalid` = modified.
    const invalid_vr: MachIR.VReg = @fromBackingInt(std.math.maxInt(u32) - 1);
    const origin = try allocator.alloc(MachIR.VReg, vc);
    defer allocator.free(origin);
    const def_outside = try allocator.alloc(bool, vc);
    defer allocator.free(def_outside);

    var hdr_i: usize = 1;
    while (hdr_i < n) : (hdr_i += 1) {
        const hdr_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(hdr_i)));
        if (func.blocks.items[hdr_i].is_cold) continue;

        @memset(in_loop, false);
        var loop_blocks: [48]usize = undefined;
        var loop_count: usize = 0;
        var too_big = false;
        for (sched.block_order) |bid| {
            if (!sched.isInLoop(bid, hdr_bid)) continue;
            if (loop_count >= loop_blocks.len) {
                too_big = true;
                break;
            }
            in_loop[bid.index()] = true;
            loop_blocks[loop_count] = bid.index();
            loop_count += 1;
        }
        if (too_big or loop_count == 0 or !in_loop[hdr_i]) continue;

        // Track which VRegs are defined outside `L` (or are params) so we only collapse temps created inside `L`.
        @memset(def_outside, false);
        for (func.params.items) |p| {
            if (p.index() < vc) def_outside[p.index()] = true;
        }
        for (sched.block_order) |bid| {
            if (in_loop[bid.index()]) continue;
            for (func.blocks.items[bid.index()].insts.items) |inst| {
                for (inst.operands().defSlice()) |d| {
                    if (d.index() < vc) def_outside[d.index()] = true;
                }
            }
        }

        // Fixed-point: `origin[v]` is the unique VReg whose loop-entry value `v` holds on every in-loop def.
        // For every `v` with `def_outside[v]`, its entry value is `v`.
        // For every in-loop def `d`:
        //   - if `inst == .mov(d, s)`: `src_orig = if (origin[s] == .none) s else origin[s]`
        //     meet `origin[d]` with `src_orig` (ignoring `src_orig == d`!).
        //   - else: `origin[d] = invalid_vr`.
        @memset(origin, .none);
        for (loop_blocks[0..loop_count]) |lbi| {
            for (func.blocks.items[lbi].insts.items) |inst| {
                if (inst == .mov) continue;
                for (inst.operands().defSlice()) |d| {
                    if (d.index() < vc) origin[d.index()] = invalid_vr;
                }
            }
        }
        for (0..8) |_| {
            var changed = false;
            for (loop_blocks[0..loop_count]) |lbi| {
                for (func.blocks.items[lbi].insts.items) |inst| {
                    if (inst != .mov) continue;
                    const d = inst.mov.dst;
                    const s = inst.mov.src;
                    if (d == s or d.index() >= vc or s.index() >= vc) continue;
                    if (origin[d.index()] == invalid_vr) continue;
                    const s_orig = if (origin[s.index()] == .none) s else origin[s.index()];
                    if (s_orig == invalid_vr) {
                        origin[d.index()] = invalid_vr;
                        changed = true;
                    } else if (s_orig == d) {
                        // Self-cycle `d <- ... <- d`: if `d` is defined outside `L`, this preserves `d`!
                        if (origin[d.index()] == .none) {
                            origin[d.index()] = if (def_outside[d.index()]) d else invalid_vr;
                            changed = true;
                        } else if (origin[d.index()] != d) {
                            origin[d.index()] = invalid_vr;
                            changed = true;
                        }
                    } else {
                        if (origin[d.index()] == .none) {
                            origin[d.index()] = s_orig;
                            changed = true;
                        } else if (origin[d.index()] != s_orig) {
                            origin[d.index()] = invalid_vr;
                            changed = true;
                        }
                    }
                }
            }
            if (!changed) break;
        }

        // 1. Rewrite in-loop uses of loop-local copy-chain temps `u` (not defined outside `L`, where
        //    `origin[u] == d` and `def_outside[d] and origin[d] == d`) directly to `d` (eliminates
        //    aliased length VRegs like `x8 = mov(x3)` in `dijkstra_512` sift-up & `x0 = mov(x3)` in sift-down!).
        // 2. Delete any in-loop `mov(d, s)` where `origin[d] == d` and `d` is defined outside `L`
        //    and `s` also resolves to `d`.
        const RwCtx = struct { orig: []const MachIR.VReg, def_out: []const bool };
        const rewriteLoopTemp = struct {
            fn map(ctx: RwCtx, vr: MachIR.VReg) MachIR.VReg {
                if (vr == .none or vr.index() >= ctx.orig.len) return vr;
                if (ctx.def_out[vr.index()]) return vr;
                const o = ctx.orig[vr.index()];
                if (o != .none and o.index() < ctx.orig.len and ctx.def_out[o.index()] and ctx.orig[o.index()] == o) {
                    return o;
                }
                return vr;
            }
        }.map;
        const rw_ctx: RwCtx = .{ .orig = origin, .def_out = def_outside };
        for (loop_blocks[0..loop_count]) |lbi| {
            const blk = &func.blocks.items[lbi];
            var wi: usize = 0;
            for (blk.insts.items) |inst_in| {
                var inst = inst_in;
                rewriteInstUsesFn(&inst, rw_ctx, rewriteLoopTemp);
                var drop = false;
                if (inst == .mov) {
                    const d = inst.mov.dst;
                    const s = inst.mov.src;
                    if (d == s) {
                        drop = true;
                    } else if (d.index() < vc and s.index() < vc and def_outside[d.index()] and origin[d.index()] == d) {
                        const s_orig = if (origin[s.index()] == .none) s else origin[s.index()];
                        if (s_orig == d) drop = true;
                    }
                }
                if (!drop) {
                    blk.insts.items[wi] = inst;
                    wi += 1;
                }
            }
            blk.insts.shrinkRetainingCapacity(wi);
            rewriteTermUsesFn(&blk.term, rw_ctx, rewriteLoopTemp);
        }
    }
}

/// Z3 #334: Hoist loop-invariant bounds guards out of call-free top-tested & strictly-decreasing loops
/// (e.g. `dijkstra_512` binary-heap sift-down `heap_len <=u heap.len` and sift-up `cur <u heap.len`!).
fn hoistGuardedHeapLoopBounds(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    if (orig_n < 3) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const in_loop = try allocator.alloc(bool, orig_n);
    defer allocator.free(in_loop);
    const fast_map = try allocator.alloc(MachIR.BlockId, orig_n);
    defer allocator.free(fast_map);

    const vregEqInBlock = struct {
        fn check(insts: []const MachIR.Inst, a: MachIR.VReg, b: MachIR.VReg) bool {
            if (a == b) return true;
            var a_alias = a;
            var b_alias = b;
            var a_done = false;
            var b_done = false;
            var pk: usize = insts.len;
            while (pk > 0 and (!a_done or !b_done)) {
                pk -= 1;
                const pi = insts[pk];
                if (!a_done) {
                    if (pi == .mov and pi.mov.dst == a_alias) {
                        a_alias = pi.mov.src;
                        if (a_alias == b_alias) return true;
                    } else {
                        for (pi.operands().defSlice()) |d| {
                            if (d == a_alias) a_done = true;
                        }
                    }
                }
                if (!b_done) {
                    if (pi == .mov and pi.mov.dst == b_alias) {
                        b_alias = pi.mov.src;
                        if (a_alias == b_alias) return true;
                    } else {
                        for (pi.operands().defSlice()) |d| {
                            if (d == b_alias) b_done = true;
                        }
                    }
                }
            }
            return a_alias == b_alias;
        }
    }.check;

    const guardsPosZero = struct {
        fn check(blk: *const MachIR.Block, tgt: MachIR.BlockId, vr: MachIR.VReg) bool {
            return switch (blk.term) {
                .branch_cmp_imm => |bc| bc.imm == 0 and vregEqInBlock(blk.insts.items, bc.lhs, vr) and
                    ((bc.if_true == tgt and (bc.cond == .gt_u or bc.cond == .ne)) or
                        (bc.if_false == tgt and (bc.cond == .le_u or bc.cond == .eq))),
                .branch_nz => |bn| bn.if_nonzero == tgt and vregEqInBlock(blk.insts.items, bn.cond, vr),
                .jump, .branch_cmp, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
            };
        }
    }.check;

    var hdr_i: usize = 1;
    while (hdr_i < orig_n) : (hdr_i += 1) {
        const hdr_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(hdr_i)));
        if (func.blocks.items[hdr_i].is_cold) continue;

        var back_latches: [4]MachIR.BlockId = undefined;
        var back_count: usize = 0;
        var back_overflow = false;
        var ext_pred: ?MachIR.BlockId = null;
        var ext_count: u32 = 0;
        for (sched.block_order) |pbid| {
            const pi = pbid.index();
            if (pi >= orig_n) continue;
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (sched.isInLoop(pbid, hdr_bid)) {
                        if (back_count < back_latches.len) {
                            back_latches[back_count] = pbid;
                            back_count += 1;
                        } else back_overflow = true;
                    } else {
                        ext_count += 1;
                        ext_pred = pbid;
                    }
                }
            }
        }
        if (back_count == 0 or back_overflow or ext_count != 1) continue;
        const pre = ext_pred orelse continue;
        if (func.blocks.items[pre.index()].term == .jump_table) continue;

        @memset(in_loop, false);
        var loop_blocks: [32]usize = undefined;
        var loop_count: usize = 0;
        var total_insts: usize = 0;
        var bad_loop = false;
        for (sched.block_order) |bid| {
            const bi = bid.index();
            if (bi >= orig_n) continue;
            if (!sched.isInLoop(bid, hdr_bid)) continue;
            if (loop_count >= loop_blocks.len) {
                bad_loop = true;
                break;
            }
            in_loop[bi] = true;
            loop_blocks[loop_count] = bi;
            loop_count += 1;
            const b = &func.blocks.items[bi];
            total_insts += b.insts.items.len;
            if (b.term == .jump_table) {
                bad_loop = true;
                break;
            }
            for (b.insts.items) |inst| {
                if (inst.operands().is_call) {
                    bad_loop = true;
                    break;
                }
            }
            if (bad_loop) break;
        }
        if (bad_loop or loop_count == 0 or total_insts > 160) continue;

        const isLoopInvariant = struct {
            fn check(f: *const MachIR.Func, lbs: []const usize, vr: MachIR.VReg) bool {
                for (lbs) |lbi| {
                    for (f.blocks.items[lbi].insts.items) |inst| {
                        if (inst == .mov and inst.mov.dst == inst.mov.src) continue;
                        for (inst.operands().defSlice()) |d| {
                            if (d == vr) return false;
                        }
                    }
                }
                return true;
            }
        }.check;

        // Pattern B (Z3 #334b): Strictly-decreasing parent loop (`sift-up`):
        // `hdr` computes `t = sub_imm(cur, 1); parent = lsr_imm(t, 1)`, `cur >u 0` on entry & all backedges,
        // and the only in-loop write to `cur` is `mov(cur, parent)` in back-latches.
        var did_clone = false;
        pattern_b: {
            const hinsts = func.blocks.items[hdr_i].insts.items;
            var cur_vr: MachIR.VReg = .none;
            var parent_vr: MachIR.VReg = .none;
            var parent_def_idx: usize = 0;
            for (hinsts, 0..) |inst, ii| {
                if (inst == .lsr_imm and inst.lsr_imm.shift == 1) {
                    const t_vr = inst.lsr_imm.lhs;
                    const p_vr = inst.lsr_imm.dst;
                    var j: usize = ii;
                    while (j > 0) {
                        j -= 1;
                        const prev = hinsts[j];
                        if (prev == .sub_imm and prev.sub_imm.dst == t_vr and prev.sub_imm.imm == 1) {
                            cur_vr = prev.sub_imm.lhs;
                            parent_vr = p_vr;
                            parent_def_idx = ii;
                            break;
                        }
                        if (prev == .usub_trap_imm and prev.usub_trap_imm.dst == t_vr and prev.usub_trap_imm.imm == 1) {
                            cur_vr = prev.usub_trap_imm.lhs;
                            parent_vr = p_vr;
                            parent_def_idx = ii;
                            break;
                        }
                        var clob = false;
                        for (prev.operands().defSlice()) |d| {
                            if (d == t_vr) clob = true;
                        }
                        if (clob) break;
                    }
                    if (cur_vr != .none) break;
                }
            }
            if (cur_vr == .none or parent_vr == .none or cur_vr == parent_vr) break :pattern_b;
            // Verify `pre` and every backedge guard `cur >u 0` (via `cur` or `parent`).
            if (!guardsPosZero(&func.blocks.items[pre.index()], hdr_bid, cur_vr)) break :pattern_b;
            var back_ok = true;
            for (back_latches[0..back_count]) |bl| {
                if (!guardsPosZero(&func.blocks.items[bl.index()], hdr_bid, cur_vr)) {
                    back_ok = false;
                    break;
                }
            }
            if (!back_ok) break :pattern_b;
            // Verify `parent_vr` is defined only once in `L` and `cur_vr` is only written by `mov cur, parent`
            // in back-latches (after which `cur` is not used before the backedge, or checked > 0).
            var cur_writes_ok = true;
            var parent_defs: u32 = 0;
            for (loop_blocks[0..loop_count]) |lbi| {
                var is_latch = false;
                for (back_latches[0..back_count]) |bl| {
                    if (bl.index() == lbi) is_latch = true;
                }
                for (func.blocks.items[lbi].insts.items) |inst| {
                    for (inst.operands().defSlice()) |d| {
                        if (d == parent_vr) parent_defs += 1;
                        if (d == cur_vr) {
                            if (!is_latch or inst != .mov or inst.mov.src != parent_vr) {
                                cur_writes_ok = false;
                                break;
                            }
                        }
                    }
                    if (!cur_writes_ok) break;
                }
                if (!cur_writes_ok) break;
            }
            if (!cur_writes_ok or parent_defs != 1) break :pattern_b;
            // Find a loop-invariant `len_vr` bounds-checked against `cur_vr` or `parent_vr` in `L`.
            var len_vr: MachIR.VReg = .none;
            for (loop_blocks[0..loop_count]) |lbi| {
                const b = &func.blocks.items[lbi];
                if (b.term == .branch_cmp and (b.term.branch_cmp.lhs == cur_vr or b.term.branch_cmp.lhs == parent_vr) and
                    (b.term.branch_cmp.cond == .ge_u or b.term.branch_cmp.cond == .lt_u))
                {
                    const cand = b.term.branch_cmp.rhs;
                    if (cand != cur_vr and cand != parent_vr and isLoopInvariant(func, loop_blocks[0..loop_count], cand)) {
                        len_vr = cand;
                        break;
                    }
                }
                for (b.insts.items) |inst| {
                    if (inst == .cmp_trap and inst.cmp_trap.cond == .ge_u and
                        (inst.cmp_trap.lhs == cur_vr or inst.cmp_trap.lhs == parent_vr))
                    {
                        const cand = inst.cmp_trap.rhs;
                        if (cand != cur_vr and cand != parent_vr and isLoopInvariant(func, loop_blocks[0..loop_count], cand)) {
                            len_vr = cand;
                            break;
                        }
                    }
                }
                if (len_vr != .none) break;
            }
            if (len_vr == .none) break :pattern_b;

            // Clone `L -> fast_L` under preheader guard `cur_vr <u len_vr`, eliminating all `cur`/`parent <u len_vr` checks!
            for (loop_blocks[0..loop_count]) |lbi| {
                fast_map[lbi] = try func.newBlock(func.blocks.items[lbi].is_cold);
            }
            for (loop_blocks[0..loop_count]) |lbi| {
                const dst_bid = fast_map[lbi];
                const orig_len = func.blocks.items[lbi].insts.items.len;
                for (0..orig_len) |ii| {
                    const inst = func.blocks.items[lbi].insts.items[ii];
                    if (inst == .cmp_trap and inst.cmp_trap.cond == .ge_u and inst.cmp_trap.rhs == len_vr and
                        (inst.cmp_trap.lhs == cur_vr or (inst.cmp_trap.lhs == parent_vr and (lbi != hdr_i or ii > parent_def_idx))))
                    {
                        continue;
                    }
                    try func.appendInst(dst_bid, inst);
                }
                var t = func.blocks.items[lbi].term;
                if (t == .branch_cmp and t.branch_cmp.rhs == len_vr and
                    (t.branch_cmp.lhs == cur_vr or (t.branch_cmp.lhs == parent_vr and lbi != hdr_i or (lbi == hdr_i and t.branch_cmp.lhs == parent_vr))) and
                    (t.branch_cmp.cond == .ge_u or t.branch_cmp.cond == .lt_u))
                {
                    const ok_tgt = if (t.branch_cmp.cond == .ge_u) t.branch_cmp.if_false else t.branch_cmp.if_true;
                    t = .{ .jump = ok_tgt };
                }
                remapBlockTermInLoop(&t, orig_n, in_loop, fast_map);
                func.blocks.items[dst_bid.index()].term = t;
            }
            const guard_bid = try func.newBlock(false);
            func.blocks.items[guard_bid.index()].term = .{ .branch_cmp = .{
                .cond = .ge_u,
                .lhs = cur_vr,
                .rhs = len_vr,
                .if_true = hdr_bid,
                .if_false = fast_map[hdr_i],
            } };
            replaceTermTarget(&func.blocks.items[pre.index()].term, hdr_bid, guard_bid);
            for (loop_blocks[0..loop_count]) |lbi| {
                func.blocks.items[lbi].is_cold = true;
            }
            did_clone = true;
        }
        if (did_clone) continue;

        // Pattern A (Z3 #334a): Top-tested bound-guarded loop (`sift-down`):
        // Find loop-invariant `(bound_vr, len_vr)` where an in-loop `branch_cmp(.lt_u/.ge_u, idx, bound_vr)`
        // directly guards an in-loop bounds check on `idx` against `len_vr`!
        var found_bound: MachIR.VReg = .none;
        var found_len: MachIR.VReg = .none;
        for (loop_blocks[0..loop_count]) |lbi| {
            const b = &func.blocks.items[lbi];
            if (b.term != .branch_cmp) continue;
            const bc = b.term.branch_cmp;
            const ok_tgt: MachIR.BlockId = if (bc.cond == .lt_u)
                bc.if_true
            else if (bc.cond == .ge_u)
                bc.if_false
            else
                continue;
            if (ok_tgt.index() >= orig_n or !in_loop[ok_tgt.index()]) continue;
            const bnd = bc.rhs;
            if (!isLoopInvariant(func, loop_blocks[0..loop_count], bnd)) continue;
            // Check if `ok_tgt` (before redefining `bc.lhs`) bounds-checks `bc.lhs` against a different
            // loop-invariant `len_vr`!
            const next_b = &func.blocks.items[ok_tgt.index()];
            var lhs_mod = false;
            for (next_b.insts.items) |ni| {
                if (!lhs_mod and ni == .cmp_trap and ni.cmp_trap.cond == .ge_u and ni.cmp_trap.lhs == bc.lhs and ni.cmp_trap.rhs != bnd) {
                    if (isLoopInvariant(func, loop_blocks[0..loop_count], ni.cmp_trap.rhs)) {
                        found_bound = bnd;
                        found_len = ni.cmp_trap.rhs;
                        break;
                    }
                }
                for (ni.operands().defSlice()) |d| {
                    if (d == bc.lhs) lhs_mod = true;
                }
            }
            if (found_len != .none) break;
            if (!lhs_mod and next_b.term == .branch_cmp and next_b.term.branch_cmp.lhs == bc.lhs and
                next_b.term.branch_cmp.rhs != bnd and
                (next_b.term.branch_cmp.cond == .ge_u or next_b.term.branch_cmp.cond == .lt_u))
            {
                if (isLoopInvariant(func, loop_blocks[0..loop_count], next_b.term.branch_cmp.rhs)) {
                    found_bound = bnd;
                    found_len = next_b.term.branch_cmp.rhs;
                    break;
                }
            }
        }
        if (found_bound == .none or found_len == .none) continue;

        // Clone `L -> fast_L` under preheader guard `bound_vr <=u len_vr` (`gt_u -> orig_L, false -> fast_L`).
        // The immediately following `eliminateDominatedBoundsChecks` cascades and removes all proven checks in `fast_L`!
        for (loop_blocks[0..loop_count]) |lbi| {
            fast_map[lbi] = try func.newBlock(func.blocks.items[lbi].is_cold);
        }
        for (loop_blocks[0..loop_count]) |lbi| {
            const dst_bid = fast_map[lbi];
            const orig_len = func.blocks.items[lbi].insts.items.len;
            for (0..orig_len) |ii| {
                try func.appendInst(dst_bid, func.blocks.items[lbi].insts.items[ii]);
            }
            var t = func.blocks.items[lbi].term;
            remapBlockTermInLoop(&t, orig_n, in_loop, fast_map);
            func.blocks.items[dst_bid.index()].term = t;
        }
        const guard_bid = try func.newBlock(false);
        func.blocks.items[guard_bid.index()].term = .{ .branch_cmp = .{
            .cond = .gt_u,
            .lhs = found_bound,
            .rhs = found_len,
            .if_true = hdr_bid,
            .if_false = fast_map[hdr_i],
        } };
        replaceTermTarget(&func.blocks.items[pre.index()].term, hdr_bid, guard_bid);
        for (loop_blocks[0..loop_count]) |lbi| {
            func.blocks.items[lbi].is_cold = true;
        }
    }
}

fn remapBlockTermInLoop(t: *MachIR.Terminator, orig_n: usize, in_loop: []const bool, fast_map: []const MachIR.BlockId) void {
    const remap = struct {
        fn r(b: MachIR.BlockId, on: usize, il: []const bool, fm: []const MachIR.BlockId) MachIR.BlockId {
            return if (b.index() < on and il[b.index()]) fm[b.index()] else b;
        }
    }.r;
    switch (t.*) {
        .jump => |*j| j.* = remap(j.*, orig_n, in_loop, fast_map),
        .branch_nz => |*b| {
            b.if_nonzero = remap(b.if_nonzero, orig_n, in_loop, fast_map);
            b.if_zero = remap(b.if_zero, orig_n, in_loop, fast_map);
        },
        .branch_bit => |*b| {
            b.if_set = remap(b.if_set, orig_n, in_loop, fast_map);
            b.if_clear = remap(b.if_clear, orig_n, in_loop, fast_map);
        },
        .branch_cmp => |*b| {
            b.if_true = remap(b.if_true, orig_n, in_loop, fast_map);
            b.if_false = remap(b.if_false, orig_n, in_loop, fast_map);
        },
        .branch_cmp_imm => |*b| {
            b.if_true = remap(b.if_true, orig_n, in_loop, fast_map);
            b.if_false = remap(b.if_false, orig_n, in_loop, fast_map);
        },
        .branch_fcmp => |*b| {
            b.if_true = remap(b.if_true, orig_n, in_loop, fast_map);
            b.if_false = remap(b.if_false, orig_n, in_loop, fast_map);
        },
        .jump_table, .ret, .tail_call, .trap => {},
    }
}

fn replaceTermTarget(t: *MachIR.Terminator, old_tgt: MachIR.BlockId, new_tgt: MachIR.BlockId) void {
    switch (t.*) {
        .jump => |*j| {
            if (j.* == old_tgt) j.* = new_tgt;
        },
        .branch_nz => |*b| {
            if (b.if_nonzero == old_tgt) b.if_nonzero = new_tgt;
            if (b.if_zero == old_tgt) b.if_zero = new_tgt;
        },
        .branch_bit => |*b| {
            if (b.if_set == old_tgt) b.if_set = new_tgt;
            if (b.if_clear == old_tgt) b.if_clear = new_tgt;
        },
        .branch_cmp => |*b| {
            if (b.if_true == old_tgt) b.if_true = new_tgt;
            if (b.if_false == old_tgt) b.if_false = new_tgt;
        },
        .branch_cmp_imm => |*b| {
            if (b.if_true == old_tgt) b.if_true = new_tgt;
            if (b.if_false == old_tgt) b.if_false = new_tgt;
        },
        .branch_fcmp => |*b| {
            if (b.if_true == old_tgt) b.if_true = new_tgt;
            if (b.if_false == old_tgt) b.if_false = new_tgt;
        },
        .jump_table, .ret, .tail_call, .trap => {},
    }
}

/// Z3 #294: Loop-local stack-slot scalar promotion (SROA across call-free natural loops).
/// For any natural loop `L` with no calls and no aliasing heap/pointer accesses to slot `si`
/// (`!slot_addr_stored[si]`), promote `.u64` `load_stack`/`store_stack` words inside `L` into
/// a VReg loaded once in a preheader and written back once on each non-trap exit edge.
/// Eliminates all 18 stack loads + 9 stack stores in `nbody_f64`'s `j` loop and `[sp,#0x20/#0x38]`
/// reloads in `dict_100k`'s probe loop.
fn promoteLoopLocalStackSlots(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const slots = func.stack_slots.items;
    const orig_n = func.blocks.items.len;
    const vc: usize = func.vreg_count;
    if (slots.len == 0 or orig_n < 2 or vc == 0) return;

    // Monotonic stack-pointer provenance (`vr_slot`) + `slot_addr_stored`.
    const vr_slot = try allocator.alloc(i32, vc);
    defer allocator.free(vr_slot);
    @memset(vr_slot, -1);
    const slot_addr_stored = try allocator.alloc(bool, slots.len);
    defer allocator.free(slot_addr_stored);
    @memset(slot_addr_stored, false);
    var any_unknown_addr_stored = false;

    while (true) {
        var ch = false;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .stack_addr) {
                    const di = inst.stack_addr.dst.index();
                    if (di >= vc) continue;
                    const sid: i32 = if (func.stackSlotContaining(inst.stack_addr.slot_offset)) |si| @intCast(si) else -2;
                    const next: i32 = if (vr_slot[di] == -1) sid else if (vr_slot[di] == sid) sid else -2;
                    if (vr_slot[di] != next) {
                        vr_slot[di] = next;
                        ch = true;
                    }
                } else if (inst == .load_mem or inst == .load_mem_idx or inst == .load64 or inst == .load_stack or inst == .vload128) {
                    // Loading from memory yields the stored data, not the address of a stack slot
                    // (any stack-slot pointer stored into memory is tracked via `slot_addr_stored`).
                } else {
                    const ops = inst.operands();
                    if (ops.def_count == 0) continue;
                    var src_sid: i32 = -1;
                    for (ops.useSlice()) |u| {
                        if (u.index() < vc and vr_slot[u.index()] != -1) {
                            const us = vr_slot[u.index()];
                            src_sid = if (src_sid == -1) us else if (src_sid == us) us else -2;
                        }
                    }
                    if (src_sid != -1) {
                        for (ops.defSlice()) |d| {
                            const di = d.index();
                            if (di >= vc) continue;
                            const next: i32 = if (vr_slot[di] == -1) src_sid else if (vr_slot[di] == src_sid) src_sid else -2;
                            if (vr_slot[di] != next) {
                                vr_slot[di] = next;
                                ch = true;
                            }
                        }
                    }
                }
            }
        }
        if (!ch) break;
    }

    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                if (func.stackSlotContaining(inst.call_direct.stack_args_slot_offset)) |si| {
                    slot_addr_stored[si] = true;
                } else {
                    any_unknown_addr_stored = true;
                }
            }
            const ops = inst.operands();
            if (ops.is_call) {
                for (ops.useSlice()) |u| {
                    if (u.index() < vc and vr_slot[u.index()] != -1) {
                        const sid = vr_slot[u.index()];
                        if (sid >= 0) slot_addr_stored[@intCast(sid)] = true else any_unknown_addr_stored = true;
                    }
                }
            }
            const stored_val: ?MachIR.VReg = if (inst == .store_mem)
                inst.store_mem.value
            else if (inst == .store_mem_idx)
                inst.store_mem_idx.value
            else if (inst == .store64)
                inst.store64.value
            else if (inst == .store_stack)
                inst.store_stack.value
            else if (inst == .vstore128)
                inst.vstore128.value
            else
                null;
            if (stored_val) |sv| {
                if (sv.index() < vc and vr_slot[sv.index()] != -1) {
                    const sid = vr_slot[sv.index()];
                    if (sid >= 0) slot_addr_stored[@intCast(sid)] = true else any_unknown_addr_stored = true;
                }
            }
        }
    }
    if (any_unknown_addr_stored) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const in_loop = try allocator.alloc(bool, orig_n);
    defer allocator.free(in_loop);
    const block_promoted = try allocator.alloc(bool, orig_n);
    defer allocator.free(block_promoted);
    @memset(block_promoted, false);
    const blk_has_call = try allocator.alloc(bool, orig_n);
    defer allocator.free(blk_has_call);
    const call_free_reach = try allocator.alloc(bool, orig_n);
    defer allocator.free(call_free_reach);
    const slot_aliased = try allocator.alloc(bool, slots.len);
    defer allocator.free(slot_aliased);

    // Precompute single-def `load_stack` provenance & global use counts for Z3 #301 self-store elision.
    const vr_def_count = try allocator.alloc(u32, vc);
    defer allocator.free(vr_def_count);
    const vr_use_count = try allocator.alloc(u32, vc);
    defer allocator.free(vr_use_count);
    const vr_ld_off = try allocator.alloc(i64, vc);
    defer allocator.free(vr_ld_off);
    @memset(vr_def_count, 0);
    @memset(vr_use_count, 0);
    @memset(vr_ld_off, -1);
    for (func.params.items) |p| {
        if (p.index() < vc) vr_def_count[p.index()] +|= 1;
    }
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            const ops = inst.operands();
            for (ops.defSlice()) |d| {
                if (d != .none and d.index() < vc) vr_def_count[d.index()] +|= 1;
            }
            for (ops.useSlice()) |u| {
                if (u != .none and u.index() < vc) vr_use_count[u.index()] +|= 1;
            }
            if (inst == .load_stack and inst.load_stack.kind == .u64) {
                const di = inst.load_stack.dst.index();
                if (di < vc) vr_ld_off[di] = inst.load_stack.slot_offset;
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            if (t_uses[k] != .none and t_uses[k].index() < vc) vr_use_count[t_uses[k].index()] +|= 1;
        }
    }

    // Z3 #301: Process loops in RPO (outermost-first) so nested loops don't get double-promoted.
    for (sched.block_order) |hdr_bid| {
        const hdr_i = hdr_bid.index();
        if (hdr_i == 0 or hdr_i >= orig_n or block_promoted[hdr_i] or func.blocks.items[hdr_i].is_cold) continue;

        // Collect all back-edge latches and external entries into `hdr_bid`.
        var latch_count: usize = 0;
        var ext_preds: [8]u32 = undefined;
        var ext_count: usize = 0;
        var overflow_preds = false;
        for (sched.block_order) |pbid| {
            const pi = pbid.index();
            if (pi >= orig_n) continue;
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (sched.isInLoop(pbid, hdr_bid)) {
                        latch_count += 1;
                    } else {
                        if (ext_count < ext_preds.len) {
                            ext_preds[ext_count] = @intCast(pi);
                            ext_count += 1;
                        } else overflow_preds = true;
                    }
                }
            }
        }
        // Also scan any preheader/writeback blocks appended by earlier loop promotions in this pass.
        for (orig_n..func.blocks.items.len) |pi| {
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (ext_count < ext_preds.len) {
                        ext_preds[ext_count] = @intCast(pi);
                        ext_count += 1;
                    } else overflow_preds = true;
                }
            }
        }
        if (latch_count == 0 or ext_count == 0 or overflow_preds) continue;

        @memset(in_loop, false);
        var loop_blocks: [128]u32 = undefined;
        var loop_count: usize = 0;
        var bad_loop = false;
        for (sched.block_order) |bid| {
            const bi = bid.index();
            if (bi < orig_n and sched.isInLoop(bid, hdr_bid)) {
                if (loop_count >= loop_blocks.len or block_promoted[bi]) {
                    bad_loop = true;
                    break;
                }
                in_loop[bi] = true;
                loop_blocks[loop_count] = @intCast(bi);
                loop_count += 1;
            }
        }
        if (bad_loop or loop_count == 0 or !in_loop[hdr_i]) continue;

        // Check calls / tail_call inside `L` and find which slots have memory aliases in `L`.
        // Z3 #301: Allow calls inside non-header cold/slow blocks when a call-free path from `hdr_bid`
        // reaches a back-edge latch (spill-around-cold-call for `List.append`/`List.set` slow paths!).
        @memset(slot_aliased, false);
        var all_aliased = false;
        var loop_has_calls = false;
        var call_block_count: usize = 0;
        const WordCand = struct { off: u32, si: usize, has_load: bool, has_store: bool, has_real_store: bool, has_non_self_use: bool, bad: bool };
        var cands: [64]WordCand = undefined;
        var cand_count: usize = 0;

        for (loop_blocks[0..loop_count]) |lbi| {
            const b = &func.blocks.items[lbi];
            blk_has_call[lbi] = false;
            if (b.term == .tail_call) {
                bad_loop = true;
                break;
            }
            for (b.insts.items) |inst| {
                if (inst.operands().is_call) {
                    if (lbi == hdr_i) {
                        bad_loop = true;
                        break;
                    }
                    if (!blk_has_call[lbi]) {
                        blk_has_call[lbi] = true;
                        call_block_count += 1;
                    }
                    loop_has_calls = true;
                }
                const mem_base: ?MachIR.VReg = if (inst == .load_mem)
                    inst.load_mem.base
                else if (inst == .store_mem)
                    inst.store_mem.base
                else if (inst == .load_mem_idx)
                    inst.load_mem_idx.base
                else if (inst == .store_mem_idx)
                    inst.store_mem_idx.base
                else if (inst == .load64)
                    inst.load64.base
                else if (inst == .store64)
                    inst.store64.base
                else if (inst == .vload128)
                    inst.vload128.base
                else if (inst == .vstore128)
                    inst.vstore128.base
                else if (inst == .mem_copy)
                    inst.mem_copy.dst
                else
                    null;
                if (inst == .mem_copy) {
                    const src_sid: i32 = if (inst.mem_copy.src.index() < vc) vr_slot[inst.mem_copy.src.index()] else -2;
                    if (src_sid == -2) {
                        all_aliased = true;
                    } else if (src_sid >= 0) {
                        slot_aliased[@intCast(src_sid)] = true;
                    }
                }
                if (mem_base) |mb| {
                    const sid: i32 = if (mb.index() < vc) vr_slot[mb.index()] else -2;
                    if (sid == -2) {
                        all_aliased = true;
                    } else if (sid >= 0) {
                        slot_aliased[@intCast(sid)] = true;
                    }
                }
                if (inst == .load_stack or inst == .store_stack) {
                    const off: u32 = if (inst == .load_stack) inst.load_stack.slot_offset else inst.store_stack.slot_offset;
                    const kind: MachIR.MemKind = if (inst == .load_stack) inst.load_stack.kind else inst.store_stack.kind;
                    const is_store = (inst == .store_stack);
                    const sz = kind.byteSize();
                    for (cands[0..cand_count]) |*c| {
                        if (off < c.off + 8 and off + sz > c.off) {
                            if (off != c.off or kind != .u64) c.bad = true;
                        }
                    }
                    if (kind == .u64 and (off & 7) == 0) {
                        if (func.stackSlotContaining(off)) |si| {
                            const meta = slots[si];
                            if (!slot_addr_stored[si] and off + 8 <= meta.offset + meta.size) {
                                var found = false;
                                for (cands[0..cand_count]) |*c| {
                                    if (c.off == off) {
                                        if (is_store) c.has_store = true else c.has_load = true;
                                        found = true;
                                        break;
                                    }
                                }
                                if (!found and cand_count < cands.len) {
                                    cands[cand_count] = .{
                                        .off = off,
                                        .si = si,
                                        .has_load = !is_store,
                                        .has_store = is_store,
                                        .has_real_store = false,
                                        .has_non_self_use = false,
                                        .bad = false,
                                    };
                                    cand_count += 1;
                                }
                            }
                        }
                    }
                }
            }
            if (bad_loop or all_aliased) break;
        }
        if (bad_loop or all_aliased or cand_count == 0) continue;

        // If `L` contains calls, verify a call-free path exists from `hdr_bid` to a back-edge into `hdr_bid`,
        // and limit to loops with cold slow-path calls (`call_block_count <= 12`).
        if (loop_has_calls) {
            if (call_block_count > 12) continue;
            for (loop_blocks[0..loop_count]) |lbi| call_free_reach[lbi] = false;
            var q: [128]u32 = undefined;
            var qh: usize = 0;
            var qt: usize = 0;
            call_free_reach[hdr_i] = true;
            q[qt] = @intCast(hdr_i);
            qt += 1;
            var has_hot_backedge = false;
            while (qh < qt) {
                const cur_bi = q[qh];
                qh += 1;
                var sbuf: [2]MachIR.BlockId = undefined;
                for (func.termSuccs(func.blocks.items[cur_bi].term, &sbuf)) |s| {
                    const si = s.index();
                    if (si == hdr_i) {
                        has_hot_backedge = true;
                    } else if (si < orig_n and in_loop[si] and !blk_has_call[si] and !call_free_reach[si]) {
                        call_free_reach[si] = true;
                        q[qt] = @intCast(si);
                        qt += 1;
                    }
                }
            }
            if (!has_hot_backedge) continue;
        }

        // Z3 #301: Classify self-stores (`store_stack(off, val)` where `val` is a single-def `load_stack(off)`
        // and no call/modifying store intervenes) vs real modifying stores, and check whether each loaded
        // word has any non-self-store use!
        for (cands[0..cand_count]) |*c| {
            if (c.bad or slot_aliased[c.si]) continue;
            if (!c.has_store) {
                c.has_non_self_use = true;
                continue;
            }
            for (loop_blocks[0..loop_count]) |lbi| {
                for (func.blocks.items[lbi].insts.items) |inst| {
                    if (inst == .store_stack and inst.store_stack.slot_offset == c.off) {
                        const sv = inst.store_stack.value;
                        // Only treat as self-store if loaded inside THIS loop with no intervening store.
                        var is_self = false;
                        if (!loop_has_calls and sv.index() < vc and
                            vr_def_count[sv.index()] == 1 and vr_ld_off[sv.index()] == @as(i64, c.off))
                        {
                            for (func.blocks.items[lbi].insts.items) |prev_i| {
                                if (prev_i == .load_stack and prev_i.load_stack.dst == sv) {
                                    is_self = true;
                                    break;
                                }
                                if (prev_i == .store_stack and prev_i.store_stack.slot_offset == c.off) {
                                    break;
                                }
                            }
                        }
                        if (!is_self) {
                            c.has_real_store = true;
                            c.has_non_self_use = true;
                        }
                    } else if (inst == .load_stack and inst.load_stack.slot_offset == c.off) {
                        const lv = inst.load_stack.dst;
                        if (lv.index() >= vc or vr_def_count[lv.index()] != 1 or vr_use_count[lv.index()] != 1) {
                            c.has_non_self_use = true;
                        }
                    }
                }
            }
        }

        // Filter candidates: must not be aliased, must not have partial overlap, and cap register pressure.
        var promo_offs: [16]u32 = undefined;
        var promo_stored: [16]bool = undefined;
        var promo_vrs: [16]MachIR.VReg = undefined;
        var promo_count: usize = 0;
        var dead_self_offs: [16]u32 = undefined;
        var dead_self_count: usize = 0;
        var any_stored = false;
        const max_promo: usize = 12;
        for (cands[0..cand_count]) |c| {
            if (c.bad or slot_aliased[c.si]) continue;
            var overlap_bad = false;
            for (loop_blocks[0..loop_count]) |lbi| {
                for (func.blocks.items[lbi].insts.items) |inst| {
                    if (inst == .load_stack or inst == .store_stack) {
                        const off: u32 = if (inst == .load_stack) inst.load_stack.slot_offset else inst.store_stack.slot_offset;
                        const kind: MachIR.MemKind = if (inst == .load_stack) inst.load_stack.kind else inst.store_stack.kind;
                        const sz = kind.byteSize();
                        if (off < c.off + 8 and off + sz > c.off and (off != c.off or kind != .u64)) {
                            overlap_bad = true;
                            break;
                        }
                    }
                }
                if (overlap_bad) break;
            }
            if (overlap_bad) continue;
            // Pure dead self-copy word (e.g. `vx.cap` loaded only to store back unchanged): elide without allocating a VReg!
            if (!c.has_real_store and !c.has_non_self_use) {
                if (!loop_has_calls and dead_self_count < dead_self_offs.len) {
                    dead_self_offs[dead_self_count] = c.off;
                    dead_self_count += 1;
                }
                continue;
            }
            if (promo_count >= max_promo) continue;
            promo_offs[promo_count] = c.off;
            promo_stored[promo_count] = c.has_real_store;
            promo_vrs[promo_count] = func.newVReg();
            if (c.has_real_store) any_stored = true;
            promo_count += 1;
        }
        // Delete dead self-stores (their dead `load_stack`s will be cleaned by `eliminateDeadPureInsts`).
        if (dead_self_count > 0) {
            for (loop_blocks[0..loop_count]) |lbi| {
                const b = &func.blocks.items[lbi];
                var wi: usize = 0;
                for (b.insts.items) |inst| {
                    var drop = false;
                    if (inst == .store_stack) {
                        for (dead_self_offs[0..dead_self_count]) |doff| {
                            if (inst.store_stack.slot_offset == doff) {
                                drop = true;
                                break;
                            }
                        }
                    }
                    if (!drop) {
                        b.insts.items[wi] = inst;
                        wi += 1;
                    }
                }
                b.insts.shrinkRetainingCapacity(wi);
            }
        }
        if (promo_count == 0) continue;

        // Collect all distinct non-trap exit targets leaving `L`.
        var exit_targets: [16]MachIR.BlockId = undefined;
        var exit_count: usize = 0;
        var exit_overflow = false;
        if (any_stored) {
            for (loop_blocks[0..loop_count]) |lbi| {
                var sbuf: [2]MachIR.BlockId = undefined;
                for (func.termSuccs(func.blocks.items[lbi].term, &sbuf)) |s| {
                    if (s.index() >= orig_n or !in_loop[s.index()]) {
                        if (func.blocks.items[s.index()].term == .trap) continue;
                        var dup = false;
                        for (exit_targets[0..exit_count]) |et| {
                            if (et == s) {
                                dup = true;
                                break;
                            }
                        }
                        if (!dup) {
                            if (exit_count < exit_targets.len) {
                                exit_targets[exit_count] = s;
                                exit_count += 1;
                            } else {
                                exit_overflow = true;
                            }
                        }
                    }
                }
            }
        }
        if (exit_overflow) continue;

        // Mark blocks as promoted so nested inner loops aren't double-promoted.
        for (loop_blocks[0..loop_count]) |lbi| block_promoted[lbi] = true;

        // Create preheader loading all promoted words once, redirecting all external entries into `hdr_bid`.
        const pre_blk = try func.newBlock(false);
        for (0..promo_count) |pi| {
            try func.appendInst(pre_blk, .{ .load_stack = .{
                .dst = promo_vrs[pi],
                .slot_offset = promo_offs[pi],
                .kind = .u64,
            } });
        }
        func.blocks.items[pre_blk.index()].term = .{ .jump = hdr_bid };
        for (ext_preds[0..ext_count]) |ep| {
            redirectEdge(func, @fromBackingInt(ep), hdr_bid, pre_blk);
        }

        // Rewrite `load_stack` -> `mov(dst, vr)` and `store_stack` -> `mov(vr, val)` (or drop if self-store) inside `L`,
        // spilling modified promoted words before cold calls and reloading all promoted words after cold calls (Z3 #301).
        var rebuilt = std.ArrayList(MachIR.Inst).empty;
        defer rebuilt.deinit(allocator);
        for (loop_blocks[0..loop_count]) |lbi| {
            if (loop_has_calls and blk_has_call[lbi]) {
                rebuilt.clearRetainingCapacity();
                for (func.blocks.items[lbi].insts.items) |orig_inst| {
                    if (orig_inst == .load_stack) {
                        const ld = orig_inst.load_stack;
                        var matched = false;
                        for (0..promo_count) |pi| {
                            if (ld.slot_offset == promo_offs[pi]) {
                                try rebuilt.append(allocator, .{ .mov = .{ .dst = ld.dst, .src = promo_vrs[pi] } });
                                matched = true;
                                break;
                            }
                        }
                        if (!matched) try rebuilt.append(allocator, orig_inst);
                    } else if (orig_inst == .store_stack) {
                        const st = orig_inst.store_stack;
                        var matched = false;
                        for (0..promo_count) |pi| {
                            if (st.slot_offset == promo_offs[pi]) {
                                if (promo_stored[pi]) {
                                    try rebuilt.append(allocator, .{ .mov = .{ .dst = promo_vrs[pi], .src = st.value } });
                                }
                                matched = true;
                                break;
                            }
                        }
                        if (!matched) try rebuilt.append(allocator, orig_inst);
                    } else if (orig_inst.operands().is_call) {
                        for (0..promo_count) |pi| {
                            if (promo_stored[pi]) {
                                try rebuilt.append(allocator, .{ .store_stack = .{
                                    .slot_offset = promo_offs[pi],
                                    .value = promo_vrs[pi],
                                    .kind = .u64,
                                } });
                            }
                        }
                        try rebuilt.append(allocator, orig_inst);
                        for (0..promo_count) |pi| {
                            try rebuilt.append(allocator, .{ .load_stack = .{
                                .dst = promo_vrs[pi],
                                .slot_offset = promo_offs[pi],
                                .kind = .u64,
                            } });
                        }
                    } else {
                        try rebuilt.append(allocator, orig_inst);
                    }
                }
                func.blocks.items[lbi].insts.clearRetainingCapacity();
                try func.blocks.items[lbi].insts.appendSlice(func.allocator, rebuilt.items);
            } else {
                const b = &func.blocks.items[lbi];
                var wi: usize = 0;
                for (b.insts.items) |orig_inst| {
                    var inst = orig_inst;
                    var drop = false;
                    if (inst == .load_stack) {
                        const ld = inst.load_stack;
                        for (0..promo_count) |pi| {
                            if (ld.slot_offset == promo_offs[pi]) {
                                inst = .{ .mov = .{ .dst = ld.dst, .src = promo_vrs[pi] } };
                                break;
                            }
                        }
                    } else if (inst == .store_stack) {
                        const st = inst.store_stack;
                        for (0..promo_count) |pi| {
                            if (st.slot_offset == promo_offs[pi]) {
                                if (promo_stored[pi]) {
                                    inst = .{ .mov = .{ .dst = promo_vrs[pi], .src = st.value } };
                                } else {
                                    drop = true;
                                }
                                break;
                            }
                        }
                    }
                    if (!drop) {
                        b.insts.items[wi] = inst;
                        wi += 1;
                    }
                }
                b.insts.shrinkRetainingCapacity(wi);
            }
        }

        // Emit writeback blocks on all non-trap exit edges for stored words.
        if (any_stored) {
            for (exit_targets[0..exit_count]) |et| {
                const wb_blk = try func.newBlock(func.blocks.items[et.index()].is_cold);
                for (0..promo_count) |pi| {
                    if (promo_stored[pi]) {
                        try func.appendInst(wb_blk, .{ .store_stack = .{
                            .slot_offset = promo_offs[pi],
                            .value = promo_vrs[pi],
                            .kind = .u64,
                        } });
                    }
                }
                func.blocks.items[wb_blk.index()].term = .{ .jump = et };
                for (loop_blocks[0..loop_count]) |lbi| {
                    redirectEdge(func, @fromBackingInt(lbi), et, wb_blk);
                }
            }
        }
    }
}

/// Z3 #295: Hoist loop-invariant `udiv_trap`/`urem_trap` zero checks into a loop preheader
/// when the trap executes unconditionally at the loop header, rewriting in-loop `udiv_trap`/
/// `urem_trap` to `udiv_unchecked`/`urem_unchecked` (eliminates 5M `cbz` checks in `closure_pipe`).
fn hoistLoopDivZeroChecks(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    if (orig_n < 2) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    var hdr_i: usize = 1;
    while (hdr_i < orig_n) : (hdr_i += 1) {
        const hdr_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(hdr_i)));
        if (func.blocks.items[hdr_i].is_cold) continue;

        // Check quickly whether `hdr` has a `udiv_trap` or `urem_trap` before any earlier trap/call.
        var cand_rhs: ?MachIR.VReg = null;
        var cand_tb: MachIR.BlockId = .entry;
        for (func.blocks.items[hdr_i].insts.items) |inst| {
            if (inst == .urem_trap or inst == .udiv_trap) {
                const i = if (inst == .urem_trap) inst.urem_trap else inst.udiv_trap;
                cand_rhs = i.rhs;
                cand_tb = i.trap_block;
                break;
            }
            var tb_buf: [2]MachIR.BlockId = undefined;
            if (inst.operands().is_call or inst.trapBlocks(&tb_buf).len > 0) break;
        }
        const rhs_vr = cand_rhs orelse continue;

        var latch_count: usize = 0;
        var ext_preds: [8]u32 = undefined;
        var ext_count: usize = 0;
        var overflow_preds = false;
        for (sched.block_order) |pbid| {
            const pi = pbid.index();
            if (pi >= orig_n) continue;
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (sched.isInLoop(pbid, hdr_bid)) {
                        latch_count += 1;
                    } else {
                        if (ext_count < ext_preds.len) {
                            ext_preds[ext_count] = @intCast(pi);
                            ext_count += 1;
                        } else overflow_preds = true;
                    }
                }
            }
        }
        // Also scan any preheader/writeback blocks appended by earlier loop promotions in this pass.
        for (orig_n..func.blocks.items.len) |pi| {
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[pi].term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (ext_count < ext_preds.len) {
                        ext_preds[ext_count] = @intCast(pi);
                        ext_count += 1;
                    } else overflow_preds = true;
                }
            }
        }
        if (latch_count == 0 or ext_count == 0 or overflow_preds) continue;

        var loop_blocks: [32]u32 = undefined;
        var loop_count: usize = 0;
        var bad = false;
        for (sched.block_order) |bid| {
            const bi = bid.index();
            if (bi < orig_n and sched.isInLoop(bid, hdr_bid)) {
                if (loop_count >= loop_blocks.len) {
                    bad = true;
                    break;
                }
                loop_blocks[loop_count] = @intCast(bi);
                loop_count += 1;
            }
        }
        if (bad or loop_count == 0) continue;

        // Verify `rhs_vr` is never defined inside `L`.
        var rhs_mod = false;
        for (loop_blocks[0..loop_count]) |lbi| {
            for (func.blocks.items[lbi].insts.items) |inst| {
                for (inst.operands().defSlice()) |d| {
                    if (d == rhs_vr) {
                        rhs_mod = true;
                        break;
                    }
                }
                if (rhs_mod) break;
            }
            if (rhs_mod) break;
        }
        if (rhs_mod) continue;

        // Insert preheader `cmp_trap(.eq, rhs_vr, 0, cand_tb)` on entry to `hdr_bid`.
        const gblk = try func.newBlock(false);
        const zero_v = func.newVReg();
        try func.appendInst(gblk, .{ .const_i64 = .{ .dst = zero_v, .value = 0 } });
        try func.appendInst(gblk, .{ .cmp_trap = .{
            .cond = .eq,
            .lhs = rhs_vr,
            .rhs = zero_v,
            .trap_block = cand_tb,
        } });

        // Z3 #340: Granlund-Montgomery exact runtime divisibility hoisting (`(x % d) == 0` <->
        // `ror64(x * inv_odd(d), ctz(d)) <=u floor((2^64 - 1) / d)` for ALL u64 `x` and ALL `d >= 1`!).
        // Only fires on `urem_trap` results whose EVERY use in the function is a zero-equality test
        // (`== 0` / `!= 0`); general `urem_trap` lowers cleanly to `urem_unchecked`.
        var has_call = false;
        var div_test_rems: [8]MachIR.VReg = undefined;
        var div_test_cnt: usize = 0;
        for (loop_blocks[0..loop_count]) |lbi| {
            for (func.blocks.items[lbi].insts.items) |inst| {
                if (inst.operands().is_call) has_call = true;
            }
        }
        if (!has_call and loop_count <= loop_blocks.len) {
            const vc_d: usize = func.vreg_count;
            const dc_d = try allocator.alloc(u32, vc_d);
            defer allocator.free(dc_d);
            const cv_d = try allocator.alloc(?i64, vc_d);
            defer allocator.free(cv_d);
            const cs_d = try allocator.alloc(?MachIR.VReg, vc_d);
            defer allocator.free(cs_d);
            try analyzeSingleDefs(allocator, func, dc_d, cv_d, cs_d);

            for (loop_blocks[0..loop_count]) |lbi| {
                for (func.blocks.items[lbi].insts.items) |inst| {
                    if (inst == .urem_trap and inst.urem_trap.rhs == rhs_vr) {
                        const rv = inst.urem_trap.dst;
                        if (rv.index() >= vc_d or dc_d[rv.index()] != 1) continue;
                        var all_zero_eq = true;
                        var any_use = false;
                        for (func.blocks.items) |*chk_blk| {
                            for (chk_blk.insts.items) |ci| {
                                var uses_rv = false;
                                for (ci.operands().useSlice()) |u| {
                                    if (u == rv) uses_rv = true;
                                }
                                if (!uses_rv) continue;
                                any_use = true;
                                const is_z_cmp = (ci == .cmp_imm and ci.cmp_imm.lhs == rv and ci.cmp_imm.imm == 0 and (ci.cmp_imm.cond == .eq or ci.cmp_imm.cond == .ne)) or
                                    (ci == .cmp and (ci.cmp.cond == .eq or ci.cmp.cond == .ne) and
                                        ((ci.cmp.lhs == rv and constOf(cv_d, ci.cmp.rhs) == 0) or
                                            (ci.cmp.rhs == rv and constOf(cv_d, ci.cmp.lhs) == 0)));
                                if (!is_z_cmp) {
                                    all_zero_eq = false;
                                    break;
                                }
                            }
                            if (!all_zero_eq) break;
                            var term_uses_rv = false;
                            const tu = chk_blk.term.uses();
                            for (0..chk_blk.term.useCount()) |k| {
                                if (tu[k] == rv) term_uses_rv = true;
                            }
                            if (term_uses_rv) {
                                any_use = true;
                                const t = chk_blk.term;
                                const is_z_br = (t == .branch_nz and t.branch_nz.cond == rv) or
                                    (t == .branch_cmp_imm and t.branch_cmp_imm.lhs == rv and t.branch_cmp_imm.imm == 0 and (t.branch_cmp_imm.cond == .eq or t.branch_cmp_imm.cond == .ne)) or
                                    (t == .branch_cmp and (t.branch_cmp.cond == .eq or t.branch_cmp.cond == .ne) and
                                        ((t.branch_cmp.lhs == rv and constOf(cv_d, t.branch_cmp.rhs) == 0) or
                                            (t.branch_cmp.rhs == rv and constOf(cv_d, t.branch_cmp.lhs) == 0)));
                                if (!is_z_br) {
                                    all_zero_eq = false;
                                    break;
                                }
                            }
                        }
                        if (all_zero_eq and any_use and div_test_cnt < div_test_rems.len) {
                            div_test_rems[div_test_cnt] = rv;
                            div_test_cnt += 1;
                        }
                    }
                }
            }
        }

        var gm_inv_v: MachIR.VReg = .none;
        var gm_tz_v: MachIR.VReg = .none;
        var gm_lim_v: MachIR.VReg = .none;
        if (div_test_cnt > 0) {
            gm_tz_v = func.newVReg();
            const d_odd = func.newVReg();
            const two_v = func.newVReg();
            const max_v = func.newVReg();
            gm_lim_v = func.newVReg();
            try func.appendInst(gblk, .{ .ctz = .{ .dst = gm_tz_v, .src = rhs_vr } });
            try func.appendInst(gblk, .{ .lsr = .{ .dst = d_odd, .lhs = rhs_vr, .rhs = gm_tz_v } });
            try func.appendInst(gblk, .{ .const_i64 = .{ .dst = two_v, .value = 2 } });
            // 5 Newton-Raphson steps from `inv = d_odd` (`d_odd^2 == 1 mod 8`): 2^3 -> 2^6 -> 2^12 -> 2^24 -> 2^48 -> 2^96 >= 2^64.
            var cur_inv = d_odd;
            for (0..5) |_| {
                const p_v = func.newVReg();
                const f_v = func.newVReg();
                const nxt = func.newVReg();
                try func.appendInst(gblk, .{ .mul_wrap = .{ .dst = p_v, .lhs = d_odd, .rhs = cur_inv } });
                try func.appendInst(gblk, .{ .sub_wrap = .{ .dst = f_v, .lhs = two_v, .rhs = p_v } });
                try func.appendInst(gblk, .{ .mul_wrap = .{ .dst = nxt, .lhs = cur_inv, .rhs = f_v } });
                cur_inv = nxt;
            }
            gm_inv_v = cur_inv;
            try func.appendInst(gblk, .{ .const_i64 = .{ .dst = max_v, .value = -1 } });
            try func.appendInst(gblk, .{ .udiv_unchecked = .{ .dst = gm_lim_v, .lhs = max_v, .rhs = rhs_vr } });
        }

        func.blocks.items[gblk.index()].term = .{ .jump = hdr_bid };
        for (ext_preds[0..ext_count]) |ep| {
            redirectEdge(func, @fromBackingInt(ep), hdr_bid, gblk);
        }

        // Rewrite all `udiv_trap`/`urem_trap` using `rhs_vr` inside `L`.
        for (loop_blocks[0..loop_count]) |lbi| {
            if (div_test_cnt > 0) {
                var new_insts: std.ArrayList(MachIR.Inst) = .empty;
                errdefer new_insts.deinit(func.allocator);
                try new_insts.ensureTotalCapacity(func.allocator, func.blocks.items[lbi].insts.items.len + 4);
                for (func.blocks.items[lbi].insts.items) |inst| {
                    if (inst == .urem_trap and inst.urem_trap.rhs == rhs_vr) {
                        const u = inst.urem_trap;
                        var is_div_test = false;
                        for (div_test_rems[0..div_test_cnt]) |rv| {
                            if (rv == u.dst) is_div_test = true;
                        }
                        if (is_div_test) {
                            const prod_v = func.newVReg();
                            try new_insts.append(func.allocator, .{ .mul_wrap = .{ .dst = prod_v, .lhs = u.lhs, .rhs = gm_inv_v } });
                            try new_insts.append(func.allocator, .{ .ror = .{ .dst = u.dst, .lhs = prod_v, .rhs = gm_tz_v } });
                        } else {
                            try new_insts.append(func.allocator, .{ .urem_unchecked = .{ .dst = u.dst, .lhs = u.lhs, .rhs = u.rhs } });
                        }
                    } else if (inst == .udiv_trap and inst.udiv_trap.rhs == rhs_vr) {
                        const u = inst.udiv_trap;
                        try new_insts.append(func.allocator, .{ .udiv_unchecked = .{ .dst = u.dst, .lhs = u.lhs, .rhs = u.rhs } });
                    } else {
                        try new_insts.append(func.allocator, inst);
                    }
                }
                func.blocks.items[lbi].insts.deinit(func.allocator);
                func.blocks.items[lbi].insts = new_insts;
            } else {
                for (func.blocks.items[lbi].insts.items) |*inst| {
                    if (inst.* == .urem_trap and inst.urem_trap.rhs == rhs_vr) {
                        const u = inst.urem_trap;
                        inst.* = .{ .urem_unchecked = .{ .dst = u.dst, .lhs = u.lhs, .rhs = u.rhs } };
                    } else if (inst.* == .udiv_trap and inst.udiv_trap.rhs == rhs_vr) {
                        const u = inst.udiv_trap;
                        inst.* = .{ .udiv_unchecked = .{ .dst = u.dst, .lhs = u.lhs, .rhs = u.rhs } };
                    }
                }
            }
        }
        // Rewrite every zero-equality test on `div_test_rems` to `rot <=u gm_lim_v` (`== 0`) / `rot >u gm_lim_v` (`!= 0`).
        if (div_test_cnt > 0) {
            for (func.blocks.items) |*rw_blk| {
                for (rw_blk.insts.items) |*inst| {
                    if (inst.* == .cmp_imm) {
                        const ci = inst.cmp_imm;
                        var hit = false;
                        for (div_test_rems[0..div_test_cnt]) |rv| {
                            if (rv == ci.lhs) hit = true;
                        }
                        if (hit) {
                            inst.* = .{ .cmp = .{
                                .dst = ci.dst,
                                .cond = if (ci.cond == .eq) .le_u else .gt_u,
                                .lhs = ci.lhs,
                                .rhs = gm_lim_v,
                            } };
                        }
                    } else if (inst.* == .cmp) {
                        const ci = inst.cmp;
                        var hit_l = false;
                        var hit_r = false;
                        for (div_test_rems[0..div_test_cnt]) |rv| {
                            if (rv == ci.lhs) hit_l = true;
                            if (rv == ci.rhs) hit_r = true;
                        }
                        if (hit_l or hit_r) {
                            inst.* = .{ .cmp = .{
                                .dst = ci.dst,
                                .cond = if (ci.cond == .eq) .le_u else .gt_u,
                                .lhs = if (hit_l) ci.lhs else ci.rhs,
                                .rhs = gm_lim_v,
                            } };
                        }
                    }
                }
                if (rw_blk.term == .branch_nz) {
                    const bn = rw_blk.term.branch_nz;
                    var hit = false;
                    for (div_test_rems[0..div_test_cnt]) |rv| {
                        if (rv == bn.cond) hit = true;
                    }
                    if (hit) {
                        rw_blk.term = .{ .branch_cmp = .{
                            .cond = .gt_u,
                            .lhs = bn.cond,
                            .rhs = gm_lim_v,
                            .if_true = bn.if_nonzero,
                            .if_false = bn.if_zero,
                        } };
                    }
                } else if (rw_blk.term == .branch_cmp_imm) {
                    const bc = rw_blk.term.branch_cmp_imm;
                    var hit = false;
                    for (div_test_rems[0..div_test_cnt]) |rv| {
                        if (rv == bc.lhs) hit = true;
                    }
                    if (hit) {
                        rw_blk.term = .{ .branch_cmp = .{
                            .cond = if (bc.cond == .eq) .le_u else .gt_u,
                            .lhs = bc.lhs,
                            .rhs = gm_lim_v,
                            .if_true = bc.if_true,
                            .if_false = bc.if_false,
                        } };
                    }
                } else if (rw_blk.term == .branch_cmp) {
                    const bc = rw_blk.term.branch_cmp;
                    var hit_l = false;
                    var hit_r = false;
                    for (div_test_rems[0..div_test_cnt]) |rv| {
                        if (rv == bc.lhs) hit_l = true;
                        if (rv == bc.rhs) hit_r = true;
                    }
                    if (hit_l or hit_r) {
                        rw_blk.term = .{ .branch_cmp = .{
                            .cond = if (bc.cond == .eq) .le_u else .gt_u,
                            .lhs = if (hit_l) bc.lhs else bc.rhs,
                            .rhs = gm_lim_v,
                            .if_true = bc.if_true,
                            .if_false = bc.if_false,
                        } };
                    }
                }
            }
        }
    }
}

/// Sink single-use `load_mem` instructions past pure side-effect-free branches into a unique-pred
/// non-empty target block (skipping empty `branch_cmp` blocks so AArch64 `ccmp` fusion stays intact;
/// eliminates dead sibling-field loads on rejected elements in `closure_pipe` filter loops).
fn sinkLoadsIntoUniqueSucc(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    const vc: usize = func.vreg_count;
    if (n < 2 or vc == 0) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const pred_count = try allocator.alloc(u32, n);
    defer allocator.free(pred_count);
    @memset(pred_count, 0);
    pred_count[0] = 1;

    const use_count = try allocator.alloc(u32, vc);
    defer allocator.free(use_count);
    const use_blk = try allocator.alloc(u32, vc);
    defer allocator.free(use_blk);
    @memset(use_count, 0);
    const no_blk: u32 = std.math.maxInt(u32);
    @memset(use_blk, no_blk);

    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &sbuf)) |s| {
            if (s.index() < n) pred_count[s.index()] +|= 1;
        }
        if (blk.term == .jump_table) {
            const jt = blk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                if (s.index() < n) pred_count[s.index()] +|= 1;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (blk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                if (tb.index() < n) pred_count[tb.index()] +|= 1;
            }
            for (inst.operands().useSlice()) |u| {
                if (u != .none and u.index() < vc) {
                    use_count[u.index()] +|= 1;
                    use_blk[u.index()] = @intCast(bi);
                }
            }
        }
        const t_uses = blk.term.uses();
        for (0..blk.term.useCount()) |k| {
            const u = t_uses[k];
            if (u != .none and u.index() < vc) {
                use_count[u.index()] +|= 1;
                use_blk[u.index()] = @intCast(bi);
            }
        }
    }

    for (sched.block_order) |bid| {
        const bi = bid.index();
        const blk = &func.blocks.items[bi];
        var sbuf: [2]MachIR.BlockId = undefined;
        const succs = func.termSuccs(blk.term, &sbuf);
        if (succs.len != 2 or succs[0] == succs[1]) continue;

        // Collect eligible unique-pred non-empty sink targets reachable directly OR through 1 empty
        // unique-pred conditional branch block (preserves `ccmp` fusion on the intermediate block!).
        var sink_targets: [4]u32 = undefined;
        var sink_cnt: usize = 0;
        for (succs) |s| {
            const si = s.index();
            if (si >= n or si == bi or pred_count[si] != 1) continue;
            const sb = &func.blocks.items[si];
            if (sb.is_cold) continue;
            if (sb.insts.items.len > 0) {
                if (sink_cnt < sink_targets.len) {
                    sink_targets[sink_cnt] = @intCast(si);
                    sink_cnt += 1;
                }
            } else {
                var s2buf: [2]MachIR.BlockId = undefined;
                const s2s = func.termSuccs(sb.term, &s2buf);
                if (s2s.len == 2 and s2s[0] != s2s[1]) {
                    for (s2s) |s2| {
                        const s2i = s2.index();
                        if (s2i < n and s2i != bi and s2i != si and pred_count[s2i] == 1 and
                            !func.blocks.items[s2i].is_cold and func.blocks.items[s2i].insts.items.len > 0)
                        {
                            if (sink_cnt < sink_targets.len) {
                                sink_targets[sink_cnt] = @intCast(s2i);
                                sink_cnt += 1;
                            }
                        }
                    }
                }
            }
        }
        if (sink_cnt == 0) continue;

        // Walk backwards from end of `blk` stopping at any store/call/trap; sink eligible single-use `load_mem`s.
        var ii: usize = blk.insts.items.len;
        while (ii > 0) {
            ii -= 1;
            const inst = blk.insts.items[ii];
            const ops = inst.operands();
            var tb_buf: [2]MachIR.BlockId = undefined;
            if (ops.is_call or inst.trapBlocks(&tb_buf).len > 0) break;
            if (inst == .store_mem or inst == .store_mem_idx or inst == .store_stack or inst == .store64 or inst == .vstore128 or inst == .mem_copy) break;
            if (inst != .load_mem) continue;
            const ld = inst.load_mem;
            if (ld.dst == .none or ld.dst.index() >= vc or use_count[ld.dst.index()] != 1) continue;
            const tgt_bi = use_blk[ld.dst.index()];
            var is_sink_tgt = false;
            for (sink_targets[0..sink_cnt]) |st| {
                if (st == tgt_bi) {
                    is_sink_tgt = true;
                    break;
                }
            }
            if (!is_sink_tgt) continue;
            // Ensure `ld.base` is never redefined after `ii` in `blk` (and `ld.dst != ld.base`).
            if (ld.dst == ld.base) continue;
            var base_clob = false;
            for (blk.insts.items[ii + 1 ..]) |later| {
                for (later.operands().defSlice()) |d| {
                    if (d == ld.base) {
                        base_clob = true;
                        break;
                    }
                }
                if (base_clob) break;
            }
            if (base_clob) continue;
            // Move `inst` from `blk[ii]` to front of `func.blocks.items[tgt_bi]`.
            try func.blocks.items[tgt_bi].insts.insert(func.allocator, 0, inst);
            _ = func.blocks.items[bi].insts.orderedRemove(ii);
        }
    }
}

/// Z3 #315: Factor SHA-256 majority `((a & b) ^ (a & c)) ^ (b & c)` into `(a & (b | c)) | (b & c)`,
/// eliminating 1 instruction per compression round and shortening the critical dependency chain.
fn factorSha256Maj(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const AndRec = struct { dst: MachIR.VReg, a: MachIR.VReg, b: MachIR.VReg };
    const XorRec = struct { dst: MachIR.VReg, x: MachIR.VReg, y: MachIR.VReg };

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    for (sched.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        if (blk.insts.items.len < 5) continue;

        var and_recs: [24]AndRec = undefined;
        var and_cnt: usize = 0;
        var xors: [16]XorRec = undefined;
        var xor_cnt: usize = 0;
        var modified = false;

        var new_insts: std.ArrayList(MachIR.Inst) = .empty;
        errdefer new_insts.deinit(func.allocator);
        try new_insts.ensureTotalCapacity(func.allocator, blk.insts.items.len + 4);

        const findAnd = struct {
            fn get(arr: []const AndRec, vr: MachIR.VReg) ?AndRec {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i];
                }
                return null;
            }
        }.get;
        const findXor = struct {
            fn get(arr: []const XorRec, vr: MachIR.VReg) ?XorRec {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i];
                }
                return null;
            }
        }.get;
        const shareOne = struct {
            fn match(p1: AndRec, p2: AndRec) ?struct { common: MachIR.VReg, o1: MachIR.VReg, o2: MachIR.VReg } {
                if (p1.a == p2.a and p1.b != p2.b) return .{ .common = p1.a, .o1 = p1.b, .o2 = p2.b };
                if (p1.a == p2.b and p1.b != p2.a) return .{ .common = p1.a, .o1 = p1.b, .o2 = p2.a };
                if (p1.b == p2.a and p1.a != p2.b) return .{ .common = p1.b, .o1 = p1.a, .o2 = p2.b };
                if (p1.b == p2.b and p1.a != p2.a) return .{ .common = p1.b, .o1 = p1.a, .o2 = p2.a };
                return null;
            }
        }.match;

        for (blk.insts.items) |inst| {
            var rewritten = false;
            if (inst == .bit_xor) {
                const bx = inst.bit_xor;
                const pairs = [2]struct { x_vr: MachIR.VReg, a_vr: MachIR.VReg }{
                    .{ .x_vr = bx.lhs, .a_vr = bx.rhs },
                    .{ .x_vr = bx.rhs, .a_vr = bx.lhs },
                };
                for (pairs) |pr| {
                    const xr = findXor(xors[0..xor_cnt], pr.x_vr) orelse continue;
                    const p3 = findAnd(and_recs[0..and_cnt], pr.a_vr) orelse continue;
                    const p1 = findAnd(and_recs[0..and_cnt], xr.x) orelse continue;
                    const p2 = findAnd(and_recs[0..and_cnt], xr.y) orelse continue;
                    const sh = shareOne(p1, p2) orelse continue;
                    const matches_p3 = (p3.a == sh.o1 and p3.b == sh.o2) or (p3.a == sh.o2 and p3.b == sh.o1);
                    if (matches_p3 and sh.common != sh.o1 and sh.common != sh.o2) {
                        const or_bc = func.newVReg();
                        const and_a = func.newVReg();
                        try new_insts.append(func.allocator, .{ .bit_or = .{ .dst = or_bc, .lhs = sh.o1, .rhs = sh.o2 } });
                        try new_insts.append(func.allocator, .{ .bit_and = .{ .dst = and_a, .lhs = sh.common, .rhs = or_bc } });
                        try new_insts.append(func.allocator, .{ .bit_or = .{ .dst = bx.dst, .lhs = and_a, .rhs = p3.dst } });
                        rewritten = true;
                        modified = true;
                        break;
                    }
                }
            }
            if (!rewritten) {
                try new_insts.append(func.allocator, inst);
            }
            // Invalidate tracked entries whose `dst` or inputs are clobbered by `inst`.
            const ops = inst.operands();
            if (ops.def_count > 0) {
                var wi: usize = 0;
                for (and_recs[0..and_cnt]) |ar| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == ar.dst or d == ar.a or d == ar.b) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        and_recs[wi] = ar;
                        wi += 1;
                    }
                }
                and_cnt = wi;
                wi = 0;
                for (xors[0..xor_cnt]) |xr| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == xr.dst or d == xr.x or d == xr.y) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        xors[wi] = xr;
                        wi += 1;
                    }
                }
                xor_cnt = wi;
            }
            if (!rewritten) {
                if (inst == .bit_and and inst.bit_and.dst != inst.bit_and.lhs and inst.bit_and.dst != inst.bit_and.rhs and and_cnt < and_recs.len) {
                    and_recs[and_cnt] = .{ .dst = inst.bit_and.dst, .a = inst.bit_and.lhs, .b = inst.bit_and.rhs };
                    and_cnt += 1;
                } else if (inst == .bit_xor and inst.bit_xor.dst != inst.bit_xor.lhs and inst.bit_xor.dst != inst.bit_xor.rhs and xor_cnt < xors.len) {
                    xors[xor_cnt] = .{ .dst = inst.bit_xor.dst, .x = inst.bit_xor.lhs, .y = inst.bit_xor.rhs };
                    xor_cnt += 1;
                }
            }
        }
        if (modified) {
            blk.insts.deinit(func.allocator);
            blk.insts = new_insts;
        } else {
            new_insts.deinit(func.allocator);
        }
    }
}

/// Z3 #320: Eliminate the redundant 3rd indexed load in branchless merge (`sort_100k`):
/// when `v1 = load(base, i1)` (`i1 = x != 0 ? a : b`), `v2 = load(base, i2)` (`i2 = y == 0 ? a : b`),
/// `t = y == 0 ? 1 : (x == 0 ? 0 : cmp)`, and `i3 = t != 0 ? a : b`, replace
/// `v3 = load(base, i3)` with `v3 = select(.eq, i3, i1, v1, v2)` (zero memory loads!).
fn eliminateRedundantMergeLoads(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const vc: usize = func.vreg_count;
    if (vc == 0) return;

    const dc = try allocator.alloc(u32, vc);
    defer allocator.free(dc);
    const cv = try allocator.alloc(?i64, vc);
    defer allocator.free(cv);
    const cs = try allocator.alloc(?MachIR.VReg, vc);
    defer allocator.free(cs);
    try analyzeSingleDefs(allocator, func, dc, cv, cs);

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const CmpZ = struct { dst: MachIR.VReg, x: MachIR.VReg, is_eq0: bool };
    const CmpFull = struct { dst: MachIR.VReg, cond: MachIR.CondKind, lhs: MachIR.VReg, rhs: MachIR.VReg };
    const Xor1Rec = struct { dst: MachIR.VReg, src: MachIR.VReg };
    const SelZ = struct { dst: MachIR.VReg, cond_vr: MachIR.VReg, nz_val: MachIR.VReg, z_val: MachIR.VReg };
    const SelCmp = struct {
        dst: MachIR.VReg,
        cond: MachIR.CondKind,
        lhs: MachIR.VReg,
        rhs: MachIR.VReg,
        true_val: MachIR.VReg,
        false_val: MachIR.VReg,
    };
    const LdRec = struct {
        dst: MachIR.VReg,
        base: MachIR.VReg,
        raw_index: MachIR.VReg,
        raw_valid: bool,
        index: MachIR.VReg,
        delta: i64,
        off_valid: bool,
        scale: u2,
        kind: MachIR.MemKind,
    };
    const OffRec = struct { dst: MachIR.VReg, base_vr: MachIR.VReg, delta: i64 };
    const ConstRec = struct { dst: MachIR.VReg, val: i64 };

    for (sched.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        if (blk.insts.items.len < 4) continue;

        var cmps: [16]CmpZ = undefined;
        var cmp_cnt: usize = 0;
        var full_cmps: [16]CmpFull = undefined;
        var full_cmp_cnt: usize = 0;
        var xor1s: [16]Xor1Rec = undefined;
        var xor1_cnt: usize = 0;
        var sels: [24]SelZ = undefined;
        var sel_cnt: usize = 0;
        var sel_cmps: [24]SelCmp = undefined;
        var sel_cmp_cnt: usize = 0;
        var loads: [16]LdRec = undefined;
        var load_cnt: usize = 0;
        var offs: [16]OffRec = undefined;
        var off_cnt: usize = 0;
        var consts: [24]ConstRec = undefined;
        var const_cnt: usize = 0;

        const getConst = struct {
            fn find(local: []const ConstRec, global_cv: []const ?i64, vr: MachIR.VReg) ?i64 {
                var i: usize = local.len;
                while (i > 0) {
                    i -= 1;
                    if (local[i].dst == vr) return local[i].val;
                }
                return constOf(global_cv, vr);
            }
        }.find;
        const findSel = struct {
            fn get(arr: []const SelZ, vr: MachIR.VReg) ?SelZ {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i];
                }
                return null;
            }
        }.get;
        const findSelCmp = struct {
            fn get(arr: []const SelCmp, vr: MachIR.VReg) ?SelCmp {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i];
                }
                return null;
            }
        }.get;
        const findCmp = struct {
            fn get(arr: []const CmpZ, vr: MachIR.VReg) ?CmpZ {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i];
                }
                return null;
            }
        }.get;
        const findFullCmp = struct {
            fn get(arr: []const CmpFull, vr: MachIR.VReg) ?CmpFull {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i];
                }
                return null;
            }
        }.get;
        const findXor1 = struct {
            fn get(arr: []const Xor1Rec, vr: MachIR.VReg) ?MachIR.VReg {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return arr[i].src;
                }
                return null;
            }
        }.get;
        const findOffDelta = struct {
            fn get(arr: []const OffRec, base_vr: MachIR.VReg, delta: i64) ?MachIR.VReg {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].base_vr == base_vr and arr[i].delta == delta) return arr[i].dst;
                }
                return null;
            }
        }.get;
        const resolveOff = struct {
            fn get(arr: []const OffRec, vr: MachIR.VReg) struct { base_vr: MachIR.VReg, delta: i64 } {
                var i: usize = arr.len;
                while (i > 0) {
                    i -= 1;
                    if (arr[i].dst == vr) return .{ .base_vr = arr[i].base_vr, .delta = arr[i].delta };
                }
                return .{ .base_vr = vr, .delta = 0 };
            }
        }.get;

        var ii: usize = 0;
        while (ii < blk.insts.items.len) : (ii += 1) {
            var inst = &blk.insts.items[ii];
            var replaced = false;
            if (inst.* == .sub_wrap and func.vregClass(inst.sub_wrap.dst) == .gpr) {
                // Z3 #335(a): Backward merge `x - (cond ? 1 : 0) == (cond ? (x - 1) : x)` and
                // `y - ((cond ? 1 : 0) ^ 1) == (cond ? y : (y - 1))` when `x - 1` / `y - 1` is already live!
                const sw = inst.sub_wrap;
                if (findOffDelta(offs[0..off_cnt], sw.lhs, -1)) |lhs_m1| {
                    if (findFullCmp(full_cmps[0..full_cmp_cnt], sw.rhs)) |fc| {
                        inst.* = .{ .select = .{
                            .dst = sw.dst,
                            .cond = fc.cond,
                            .lhs = fc.lhs,
                            .rhs = fc.rhs,
                            .true_val = lhs_m1,
                            .false_val = sw.lhs,
                        } };
                        replaced = true;
                    } else if (findXor1(xor1s[0..xor1_cnt], sw.rhs)) |xsrc| {
                        if (findFullCmp(full_cmps[0..full_cmp_cnt], xsrc)) |fc| {
                            inst.* = .{ .select = .{
                                .dst = sw.dst,
                                .cond = fc.cond,
                                .lhs = fc.lhs,
                                .rhs = fc.rhs,
                                .true_val = sw.lhs,
                                .false_val = lhs_m1,
                            } };
                            replaced = true;
                        }
                    }
                }
            }
            if (!replaced and inst.* == .load_mem_idx) {
                const ld3 = inst.load_mem_idx;
                // Z3 #325: Intra-block pure `load_mem_idx` CSE (including `(x + k) - k == x` shifted loads
                // across 2x-unrolled adjacent-element loops like `aoc_parse_160k`!).
                const ro = resolveOff(offs[0..off_cnt], ld3.index);
                for (loads[0..load_cnt]) |lr| {
                    const match_raw = lr.raw_valid and lr.raw_index == ld3.index;
                    const match_off = lr.off_valid and lr.index == ro.base_vr and lr.delta == ro.delta;
                    if (lr.base == ld3.base and lr.scale == ld3.scale and lr.kind == ld3.kind and
                        (match_raw or match_off) and
                        func.vregClass(ld3.dst) == func.vregClass(lr.dst))
                    {
                        inst.* = if (ld3.kind.isFloat())
                            .{ .fmov = .{ .dst = ld3.dst, .src = lr.dst } }
                        else
                            .{ .mov = .{ .dst = ld3.dst, .src = lr.dst } };
                        replaced = true;
                        break;
                    }
                }
                if (!replaced and !ld3.kind.isFloat() and func.vregClass(ld3.dst) == .gpr) {
                    // Z3 #332: General `.select` redundant merge-load elimination (`sort_100k` forward & backward merge!):
                    // `M[base, cond(lhs, rhs) ? i1 : i2] == cond(lhs, rhs) ? M[base, i1] : M[base, i2]`.
                    if (findSelCmp(sel_cmps[0..sel_cmp_cnt], ld3.index)) |sc| {
                        const ro_a = resolveOff(offs[0..off_cnt], sc.true_val);
                        const ro_b = resolveOff(offs[0..off_cnt], sc.false_val);
                        var direct_a: ?MachIR.VReg = null;
                        var direct_b: ?MachIR.VReg = null;
                        for (loads[0..load_cnt]) |lr| {
                            if (lr.base != ld3.base or lr.scale != ld3.scale or lr.kind != ld3.kind) continue;
                            if ((lr.raw_valid and lr.raw_index == sc.true_val) or (lr.off_valid and lr.index == ro_a.base_vr and lr.delta == ro_a.delta)) direct_a = lr.dst;
                            if ((lr.raw_valid and lr.raw_index == sc.false_val) or (lr.off_valid and lr.index == ro_b.base_vr and lr.delta == ro_b.delta)) direct_b = lr.dst;
                        }
                        if (direct_a != null and direct_b != null) {
                            inst.* = .{ .select = .{
                                .dst = ld3.dst,
                                .cond = sc.cond,
                                .lhs = sc.lhs,
                                .rhs = sc.rhs,
                                .true_val = direct_a.?,
                                .false_val = direct_b.?,
                            } };
                            replaced = true;
                        }
                    }
                }
                if (!replaced) {
                    if (findSel(sels[0..sel_cnt], ld3.index)) |s3| {
                        // `s3`: `i3 = (t != 0) ? a : b`
                        const t_vr = s3.cond_vr;
                        const a_vr = s3.nz_val;
                        const b_vr = s3.z_val;
                        // Z3 #323(a): Direct select of two already-loaded indices (`sort_100k` backward merge!):
                        // `M[(t != 0) ? i1 : i2] == (t != 0) ? M[i1] : M[i2]`.
                        if (!ld3.kind.isFloat() and func.vregClass(ld3.dst) == .gpr) {
                            var direct_a: ?MachIR.VReg = null;
                            var direct_b: ?MachIR.VReg = null;
                            for (loads[0..load_cnt]) |lr| {
                                if (lr.base != ld3.base or lr.scale != ld3.scale or lr.kind != ld3.kind) continue;
                                if ((lr.raw_valid and lr.raw_index == a_vr) or (lr.off_valid and lr.delta == 0 and lr.index == a_vr)) direct_a = lr.dst;
                                if ((lr.raw_valid and lr.raw_index == b_vr) or (lr.off_valid and lr.delta == 0 and lr.index == b_vr)) direct_b = lr.dst;
                            }
                            if (direct_a != null and direct_b != null) {
                                inst.* = .{ .select_imm = .{
                                    .dst = ld3.dst,
                                    .cond = .ne,
                                    .lhs = t_vr,
                                    .imm = 0,
                                    .true_val = direct_a.?,
                                    .false_val = direct_b.?,
                                } };
                                replaced = true;
                            }
                        }
                        if (!replaced) {
                            if (findSel(sels[0..sel_cnt], t_vr)) |st| {
                                // `st`: `t = (y == 0) ? 1 : t_in`  <=>  `z_val == 1`, `nz_val == t_in`, `cond_vr == y`
                                const z_c = getConst(consts[0..const_cnt], cv, st.z_val);
                                if (z_c != null and z_c.? == 1) {
                                    const y_vr = st.cond_vr;
                                    if (findSel(sels[0..sel_cnt], st.nz_val)) |sin| {
                                        // `sin`: `t_in = (x == 0) ? 0 : cmp_v`
                                        var x_opt: ?MachIR.VReg = null;
                                        if (getConst(consts[0..const_cnt], cv, sin.z_val)) |zc| {
                                            if (zc == 0) x_opt = sin.cond_vr;
                                        }
                                        if (x_opt == null) {
                                            if (getConst(consts[0..const_cnt], cv, sin.nz_val)) |nzc| {
                                                if (nzc == 0) {
                                                    if (findCmp(cmps[0..cmp_cnt], sin.cond_vr)) |cz| {
                                                        if (cz.is_eq0) x_opt = cz.x;
                                                    }
                                                }
                                            }
                                        }
                                        if (x_opt) |x_vr| {
                                            // Find prior loads `ld1` (`i1 = x != 0 ? a : b`) and `ld2` (`i2 = y == 0 ? a : b`).
                                            var ld1_opt: ?LdRec = null;
                                            var ld2_opt: ?LdRec = null;
                                            for (loads[0..load_cnt]) |lr| {
                                                if (lr.base != ld3.base or lr.scale != ld3.scale or lr.kind != ld3.kind or !lr.raw_valid) continue;
                                                if (findSel(sels[0..sel_cnt], lr.raw_index)) |si| {
                                                    if (si.cond_vr == x_vr and si.nz_val == a_vr and si.z_val == b_vr) {
                                                        ld1_opt = lr;
                                                    }
                                                    if (si.cond_vr == y_vr and si.z_val == a_vr and si.nz_val == b_vr) {
                                                        ld2_opt = lr;
                                                    }
                                                }
                                            }
                                            if (ld1_opt != null and ld2_opt != null) {
                                                inst.* = .{ .select = .{
                                                    .dst = ld3.dst,
                                                    .cond = .eq,
                                                    .lhs = ld3.index,
                                                    .rhs = ld1_opt.?.raw_index,
                                                    .true_val = ld1_opt.?.dst,
                                                    .false_val = ld2_opt.?.dst,
                                                } };
                                                replaced = true;
                                            }
                                        }
                                    }
                                }
                            }
                        }
                        // Z3 #339: Nested-select 3rd-load elimination (`sort_100k` `parity_merge` & `quad_swap`):
                        // (a) Direct leaf loads: if every leaf of `ld3.index`'s select tree (depth <= 3) is in `{a, b}`
                        //     and both `M[a]` and `M[b]` were already loaded, `M[idx] == (idx == a) ? M[a] : M[b]`.
                        // (b) Guarded leaf loads: `idx = (y != 0) ? ((x == 0) ? b : sel(a, b)) : a` with
                        //     `ld1 = M[x != 0 ? a : b]` and `ld2 = M[y == 0 ? a : b]` -> `(idx == ld1.raw_index) ? ld1 : ld2`.
                        if (!replaced and !ld3.kind.isFloat() and func.vregClass(ld3.dst) == .gpr) {
                            const LeafCollector = struct {
                                sels_s: []const SelZ,
                                sel_cmps_s: []const SelCmp,
                                leaves: [2]MachIR.VReg = .{ .none, .none },
                                count: usize = 0,
                                ok: bool = true,

                                fn addLeaf(self: *@This(), v: MachIR.VReg) void {
                                    for (self.leaves[0..self.count]) |ex| {
                                        if (ex == v) return;
                                    }
                                    if (self.count < 2) {
                                        self.leaves[self.count] = v;
                                        self.count += 1;
                                    } else {
                                        self.ok = false;
                                    }
                                }

                                fn visit(self: *@This(), v: MachIR.VReg, depth: u8) void {
                                    if (!self.ok) return;
                                    if (depth > 0) {
                                        if (findSel(self.sels_s, v)) |sz| {
                                            self.visit(sz.nz_val, depth - 1);
                                            self.visit(sz.z_val, depth - 1);
                                            return;
                                        }
                                        if (findSelCmp(self.sel_cmps_s, v)) |sc| {
                                            self.visit(sc.true_val, depth - 1);
                                            self.visit(sc.false_val, depth - 1);
                                            return;
                                        }
                                    }
                                    self.addLeaf(v);
                                }
                            };
                            var lc = LeafCollector{ .sels_s = sels[0..sel_cnt], .sel_cmps_s = sel_cmps[0..sel_cmp_cnt] };
                            lc.visit(ld3.index, 3);
                            if (lc.ok and lc.count == 2) {
                                const la = lc.leaves[0];
                                const lb = lc.leaves[1];
                                var direct_la: ?MachIR.VReg = null;
                                var direct_lb: ?MachIR.VReg = null;
                                for (loads[0..load_cnt]) |lr| {
                                    if (lr.base != ld3.base or lr.scale != ld3.scale or lr.kind != ld3.kind) continue;
                                    if ((lr.raw_valid and lr.raw_index == la) or (lr.off_valid and lr.delta == 0 and lr.index == la)) direct_la = lr.dst;
                                    if ((lr.raw_valid and lr.raw_index == lb) or (lr.off_valid and lr.delta == 0 and lr.index == lb)) direct_lb = lr.dst;
                                }
                                if (direct_la != null and direct_lb != null) {
                                    // Z3 #343(b): Directly substitute `{la -> direct_la, lb -> direct_lb}` into the
                                    // depth-<=3 select tree so the index select tree (`x10`, `x6`) + `cmp x6, x2`
                                    // become completely dead (`sort_100k` `parity_merge` backward half!).
                                    const TreeSubst = struct {
                                        sels_s: []const SelZ,
                                        sel_cmps_s: []const SelCmp,
                                        la_vr: MachIR.VReg,
                                        lb_vr: MachIR.VReg,
                                        va_vr: MachIR.VReg,
                                        vb_vr: MachIR.VReg,
                                        f: *MachIR.Func,
                                        out: [7]MachIR.Inst = undefined,
                                        out_len: usize = 0,
                                        ok: bool = true,

                                        fn emit(self: *@This(), v: MachIR.VReg, depth: u8) MachIR.VReg {
                                            if (v == self.la_vr) return self.va_vr;
                                            if (v == self.lb_vr) return self.vb_vr;
                                            if (depth == 0 or !self.ok) {
                                                self.ok = false;
                                                return .none;
                                            }
                                            if (findSel(self.sels_s, v)) |sz| {
                                                const r_nz = self.emit(sz.nz_val, depth - 1);
                                                const r_z = self.emit(sz.z_val, depth - 1);
                                                if (!self.ok or self.out_len >= self.out.len) {
                                                    self.ok = false;
                                                    return .none;
                                                }
                                                if (r_nz == r_z) return r_nz;
                                                const dst = self.f.newVReg();
                                                self.out[self.out_len] = .{ .select_imm = .{
                                                    .dst = dst,
                                                    .cond = .ne,
                                                    .lhs = sz.cond_vr,
                                                    .imm = 0,
                                                    .true_val = r_nz,
                                                    .false_val = r_z,
                                                } };
                                                self.out_len += 1;
                                                return dst;
                                            }
                                            if (findSelCmp(self.sel_cmps_s, v)) |sc| {
                                                const r_t = self.emit(sc.true_val, depth - 1);
                                                const r_f = self.emit(sc.false_val, depth - 1);
                                                if (!self.ok or self.out_len >= self.out.len) {
                                                    self.ok = false;
                                                    return .none;
                                                }
                                                if (r_t == r_f) return r_t;
                                                const dst = self.f.newVReg();
                                                self.out[self.out_len] = .{ .select = .{
                                                    .dst = dst,
                                                    .cond = sc.cond,
                                                    .lhs = sc.lhs,
                                                    .rhs = sc.rhs,
                                                    .true_val = r_t,
                                                    .false_val = r_f,
                                                } };
                                                self.out_len += 1;
                                                return dst;
                                            }
                                            self.ok = false;
                                            return .none;
                                        }
                                    };
                                    var ts = TreeSubst{
                                        .sels_s = sels[0..sel_cnt],
                                        .sel_cmps_s = sel_cmps[0..sel_cmp_cnt],
                                        .la_vr = la,
                                        .lb_vr = lb,
                                        .va_vr = direct_la.?,
                                        .vb_vr = direct_lb.?,
                                        .f = func,
                                    };
                                    const root_res = ts.emit(ld3.index, 3);
                                    if (ts.ok and ts.out_len >= 1 and ts.out_len <= 3) {
                                        // Retarget final instruction's `dst` directly to `ld3.dst`.
                                        _ = setInstSingleDst(&ts.out[ts.out_len - 1], ld3.dst);
                                        blk.insts.items[ii] = ts.out[0];
                                        for (ts.out[1..ts.out_len], 1..) |extra_i, off_i| {
                                            try blk.insts.insert(func.allocator, ii + off_i, extra_i);
                                        }
                                        ii += ts.out_len - 1;
                                        inst = &blk.insts.items[ii];
                                        replaced = true;
                                    } else if (ts.ok and ts.out_len == 0 and root_res != .none) {
                                        inst.* = .{ .mov = .{ .dst = ld3.dst, .src = root_res } };
                                        replaced = true;
                                    } else {
                                        inst.* = .{ .select = .{
                                            .dst = ld3.dst,
                                            .cond = .eq,
                                            .lhs = ld3.index,
                                            .rhs = la,
                                            .true_val = direct_la.?,
                                            .false_val = direct_lb.?,
                                        } };
                                        replaced = true;
                                    }
                                } else {
                                    // Check guarded leaf pattern: `s3 = (y != 0) ? inner : a` where `inner = (x == 0) ? b : leaf(a, b)`.
                                    const y_vr = s3.cond_vr;
                                    const a_g = s3.z_val;
                                    const b_g = if (a_g == la) lb else la;
                                    if (findSel(sels[0..sel_cnt], s3.nz_val)) |sin| {
                                        var x_opt: ?MachIR.VReg = null;
                                        if (sin.z_val == b_g) {
                                            x_opt = sin.cond_vr;
                                        } else if (sin.nz_val == b_g) {
                                            if (findCmp(cmps[0..cmp_cnt], sin.cond_vr)) |cz| {
                                                if (cz.is_eq0) x_opt = cz.x;
                                            }
                                        }
                                        if (x_opt) |x_vr| {
                                            var ld1_opt: ?LdRec = null;
                                            var ld2_opt: ?LdRec = null;
                                            for (loads[0..load_cnt]) |lr| {
                                                if (lr.base != ld3.base or lr.scale != ld3.scale or lr.kind != ld3.kind or !lr.raw_valid) continue;
                                                if (findSel(sels[0..sel_cnt], lr.raw_index)) |si| {
                                                    if (si.cond_vr == x_vr and si.nz_val == a_g and si.z_val == b_g) {
                                                        ld1_opt = lr;
                                                    }
                                                    if (si.cond_vr == y_vr and si.z_val == a_g and si.nz_val == b_g) {
                                                        ld2_opt = lr;
                                                    }
                                                }
                                            }
                                            if (ld1_opt != null and ld2_opt != null) {
                                                // Z3 #342(a): Direct 2-select value collapse when inner choice is a `SelCmp`
                                                // over `{a_g, b_g}` (`sort_100k` `parity_merge`), eliminating the entire 3-level
                                                // index select tree (`x14`) + `cmp x14, x13`!
                                                const sin_inner = if (sin.z_val == b_g) sin.nz_val else sin.z_val;
                                                if (findSelCmp(sel_cmps[0..sel_cmp_cnt], sin_inner)) |sc| {
                                                    if ((sc.true_val == a_g and sc.false_val == b_g) or
                                                        (sc.true_val == b_g and sc.false_val == a_g))
                                                    {
                                                        const v_true = if (sc.true_val == a_g) ld1_opt.?.dst else ld2_opt.?.dst;
                                                        const v_false = if (sc.false_val == a_g) ld1_opt.?.dst else ld2_opt.?.dst;
                                                        const tmp_vr = func.newVReg();
                                                        blk.insts.items[ii] = .{ .select = .{
                                                            .dst = tmp_vr,
                                                            .cond = sc.cond,
                                                            .lhs = sc.lhs,
                                                            .rhs = sc.rhs,
                                                            .true_val = v_true,
                                                            .false_val = v_false,
                                                        } };
                                                        try blk.insts.insert(func.allocator, ii + 1, .{ .select_imm = .{
                                                            .dst = ld3.dst,
                                                            .cond = .eq,
                                                            .lhs = x_vr,
                                                            .imm = 0,
                                                            .true_val = ld2_opt.?.dst,
                                                            .false_val = tmp_vr,
                                                        } });
                                                        ii += 1;
                                                        inst = &blk.insts.items[ii];
                                                        replaced = true;
                                                    }
                                                } else if (findSel(sels[0..sel_cnt], sin_inner)) |ss| {
                                                    if ((ss.nz_val == a_g and ss.z_val == b_g) or
                                                        (ss.nz_val == b_g and ss.z_val == a_g))
                                                    {
                                                        const v_nz = if (ss.nz_val == a_g) ld1_opt.?.dst else ld2_opt.?.dst;
                                                        const v_z = if (ss.z_val == a_g) ld1_opt.?.dst else ld2_opt.?.dst;
                                                        const tmp_vr = func.newVReg();
                                                        blk.insts.items[ii] = .{ .select_imm = .{
                                                            .dst = tmp_vr,
                                                            .cond = .ne,
                                                            .lhs = ss.cond_vr,
                                                            .imm = 0,
                                                            .true_val = v_nz,
                                                            .false_val = v_z,
                                                        } };
                                                        try blk.insts.insert(func.allocator, ii + 1, .{ .select_imm = .{
                                                            .dst = ld3.dst,
                                                            .cond = .eq,
                                                            .lhs = x_vr,
                                                            .imm = 0,
                                                            .true_val = ld2_opt.?.dst,
                                                            .false_val = tmp_vr,
                                                        } });
                                                        ii += 1;
                                                        inst = &blk.insts.items[ii];
                                                        replaced = true;
                                                    }
                                                }
                                                if (!replaced) {
                                                    inst.* = .{ .select = .{
                                                        .dst = ld3.dst,
                                                        .cond = .eq,
                                                        .lhs = ld3.index,
                                                        .rhs = ld1_opt.?.raw_index,
                                                        .true_val = ld1_opt.?.dst,
                                                        .false_val = ld2_opt.?.dst,
                                                    } };
                                                    replaced = true;
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }

            // Invalidate tracked facts clobbered by `inst`.
            const ops = inst.operands();
            if (ops.is_call or inst.* == .store_mem or inst.* == .store_mem_idx or inst.* == .store_stack or inst.* == .store64 or inst.* == .vstore128 or inst.* == .mem_copy) {
                load_cnt = 0;
            }
            // Handle in-place `idx = add_imm(idx, k)` / `sub_imm(idx, k)` by shifting tracked load deltas!
            const self_shift: ?struct { vr: MachIR.VReg, step: i64 } = if (inst.* == .add_imm and inst.add_imm.dst == inst.add_imm.lhs)
                .{ .vr = inst.add_imm.dst, .step = @as(i64, inst.add_imm.imm) }
            else if (inst.* == .sub_imm and inst.sub_imm.dst == inst.sub_imm.lhs)
                .{ .vr = inst.sub_imm.dst, .step = -@as(i64, inst.sub_imm.imm) }
            else
                null;
            if (ops.def_count > 0) {
                var wi: usize = 0;
                for (cmps[0..cmp_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.x) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        cmps[wi] = r;
                        wi += 1;
                    }
                }
                cmp_cnt = wi;
                wi = 0;
                for (full_cmps[0..full_cmp_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.lhs or d == r.rhs) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        full_cmps[wi] = r;
                        wi += 1;
                    }
                }
                full_cmp_cnt = wi;
                wi = 0;
                for (xor1s[0..xor1_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.src) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        xor1s[wi] = r;
                        wi += 1;
                    }
                }
                xor1_cnt = wi;
                wi = 0;
                for (sels[0..sel_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.cond_vr or d == r.nz_val or d == r.z_val) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        sels[wi] = r;
                        wi += 1;
                    }
                }
                sel_cnt = wi;
                wi = 0;
                for (sel_cmps[0..sel_cmp_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.lhs or d == r.rhs or d == r.true_val or d == r.false_val) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        sel_cmps[wi] = r;
                        wi += 1;
                    }
                }
                sel_cmp_cnt = wi;
                wi = 0;
                for (loads[0..load_cnt]) |r_in| {
                    var r = r_in;
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.base) {
                            clob = true;
                            break;
                        }
                        if (r.raw_valid and d == r.raw_index) {
                            r.raw_valid = false;
                        }
                        if (r.off_valid and d == r.index) {
                            if (self_shift != null and self_shift.?.vr == r.index) {
                                r.delta -%= self_shift.?.step;
                            } else {
                                r.off_valid = false;
                            }
                        }
                    }
                    if (!clob and (r.raw_valid or r.off_valid)) {
                        loads[wi] = r;
                        wi += 1;
                    }
                }
                load_cnt = wi;
                wi = 0;
                for (offs[0..off_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst or d == r.base_vr) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        offs[wi] = r;
                        wi += 1;
                    }
                }
                off_cnt = wi;
                wi = 0;
                for (consts[0..const_cnt]) |r| {
                    var clob = false;
                    for (ops.defSlice()) |d| {
                        if (d == r.dst) {
                            clob = true;
                            break;
                        }
                    }
                    if (!clob) {
                        consts[wi] = r;
                        wi += 1;
                    }
                }
                const_cnt = wi;
            }

            if (!replaced) {
                if (inst.* == .const_i64 and const_cnt < consts.len) {
                    consts[const_cnt] = .{ .dst = inst.const_i64.dst, .val = inst.const_i64.value };
                    const_cnt += 1;
                } else if (inst.* == .add_imm and inst.add_imm.dst != inst.add_imm.lhs and off_cnt < offs.len) {
                    offs[off_cnt] = .{ .dst = inst.add_imm.dst, .base_vr = inst.add_imm.lhs, .delta = @as(i64, inst.add_imm.imm) };
                    off_cnt += 1;
                } else if (inst.* == .sub_imm and inst.sub_imm.dst != inst.sub_imm.lhs and off_cnt < offs.len) {
                    offs[off_cnt] = .{ .dst = inst.sub_imm.dst, .base_vr = inst.sub_imm.lhs, .delta = -@as(i64, inst.sub_imm.imm) };
                    off_cnt += 1;
                } else if (inst.* == .cmp and inst.cmp.dst != inst.cmp.lhs and inst.cmp.dst != inst.cmp.rhs and full_cmp_cnt < full_cmps.len) {
                    full_cmps[full_cmp_cnt] = .{
                        .dst = inst.cmp.dst,
                        .cond = inst.cmp.cond,
                        .lhs = inst.cmp.lhs,
                        .rhs = inst.cmp.rhs,
                    };
                    full_cmp_cnt += 1;
                } else if (inst.* == .bit_xor_imm and inst.bit_xor_imm.imm == 1 and inst.bit_xor_imm.dst != inst.bit_xor_imm.lhs and xor1_cnt < xor1s.len) {
                    xor1s[xor1_cnt] = .{ .dst = inst.bit_xor_imm.dst, .src = inst.bit_xor_imm.lhs };
                    xor1_cnt += 1;
                } else if (inst.* == .cmp_imm and inst.cmp_imm.imm == 0 and (inst.cmp_imm.cond == .eq or inst.cmp_imm.cond == .ne) and
                    inst.cmp_imm.dst != inst.cmp_imm.lhs and cmp_cnt < cmps.len)
                {
                    cmps[cmp_cnt] = .{ .dst = inst.cmp_imm.dst, .x = inst.cmp_imm.lhs, .is_eq0 = (inst.cmp_imm.cond == .eq) };
                    cmp_cnt += 1;
                } else if (inst.* == .select_imm and inst.select_imm.imm == 0 and (inst.select_imm.cond == .ne or inst.select_imm.cond == .eq) and sel_cnt < sels.len) {
                    const s = inst.select_imm;
                    const nz = if (s.cond == .ne) s.true_val else s.false_val;
                    const z = if (s.cond == .ne) s.false_val else s.true_val;
                    if (s.dst != s.lhs and s.dst != nz and s.dst != z) {
                        sels[sel_cnt] = .{ .dst = s.dst, .cond_vr = s.lhs, .nz_val = nz, .z_val = z };
                        sel_cnt += 1;
                    }
                } else if (inst.* == .select and sel_cmp_cnt < sel_cmps.len) {
                    const s = inst.select;
                    if (s.dst != s.lhs and s.dst != s.rhs and s.dst != s.true_val and s.dst != s.false_val) {
                        sel_cmps[sel_cmp_cnt] = .{
                            .dst = s.dst,
                            .cond = s.cond,
                            .lhs = s.lhs,
                            .rhs = s.rhs,
                            .true_val = s.true_val,
                            .false_val = s.false_val,
                        };
                        sel_cmp_cnt += 1;
                    }
                } else if (inst.* == .load_mem_idx and load_cnt < loads.len) {
                    const l = inst.load_mem_idx;
                    const ro2 = resolveOff(offs[0..off_cnt], l.index);
                    const raw_ok = l.dst != l.base and l.dst != l.index;
                    const off_ok = l.dst != l.base and l.dst != ro2.base_vr;
                    if (raw_ok or off_ok) {
                        loads[load_cnt] = .{
                            .dst = l.dst,
                            .base = l.base,
                            .raw_index = l.index,
                            .raw_valid = raw_ok,
                            .index = ro2.base_vr,
                            .delta = ro2.delta,
                            .off_valid = off_ok,
                            .scale = l.scale,
                            .kind = l.kind,
                        };
                        load_cnt += 1;
                    }
                }
            }
        }
    }
}

/// Cross-diamond selected-index load forwarding:
/// When a 2-predecessor merge block `M` (`P_sel`, `P_alt`) loads `[base + idx * (1<<sc) + off]`
/// before any store/call/trap, and `P_sel` (`.jump = M`) selects `idx = select(cond, idx_t, idx_f)`
/// after already loading BOTH `[base + idx_t * (1<<sc) + off]` (`val_t`) and
/// `[base + idx_f * (1<<sc) + off]` (`val_f`) with no intervening stores/calls/traps:
///   - In `P_sel` (right before the index `select`), emit `fwd = select(cond, val_t, val_f)` (0 loads!).
///   - On edge `P_alt -> M` (splitting the edge if `P_alt` is a 2-way branch), load `fwd` once.
///   - In `M`, replace the indexed load with `mov dst, fwd`.
/// Removes dependent L1 loads on mispredicted-branch critical paths (e.g. binary-heap sift-down).
fn forwardSelectedMergeLoads(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    if (orig_n < 3 or func.vreg_count == 0) return;

    // Fast-skip: require at least one non-cold `.select` or `.select_imm`.
    var any_sel = false;
    for (func.blocks.items) |*blk| {
        if (blk.is_cold) continue;
        for (blk.insts.items) |inst| {
            if (inst == .select or inst == .select_imm) {
                any_sel = true;
                break;
            }
        }
        if (any_sel) break;
    }
    if (!any_sel) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const pred_count = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred_count);
    const pred0 = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred0);
    const pred1 = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred1);
    const is_trap_target = try allocator.alloc(bool, orig_n);
    defer allocator.free(is_trap_target);
    const touched = try allocator.alloc(bool, orig_n);
    defer allocator.free(touched);
    @memset(pred_count, 0);
    @memset(pred0, 0);
    @memset(pred1, 0);
    @memset(is_trap_target, false);
    @memset(touched, false);
    pred_count[0] = 1; // implicit function-entry edge

    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        if (pi >= orig_n) continue;
        const pblk = &func.blocks.items[pi];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(pblk.term, &sbuf)) |s| {
            const si = s.index();
            if (si >= orig_n) continue;
            if (pred_count[si] == 0) {
                pred0[si] = @intCast(pi);
            } else if (pred_count[si] == 1) {
                pred1[si] = @intCast(pi);
            }
            pred_count[si] +|= 1;
        }
        if (pblk.term == .jump_table) {
            const jt = pblk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                const si = s.index();
                if (si < orig_n) pred_count[si] +|= 2;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (pblk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                const si = tb.index();
                if (si < orig_n) {
                    is_trap_target[si] = true;
                    pred_count[si] +|= 2;
                }
            }
        }
    }

    const SelHelpers = struct {
        fn hasHazard(inst: MachIR.Inst) bool {
            if (inst.writesMemory() or inst.operands().is_call) return true;
            var tb_buf: [2]MachIR.BlockId = undefined;
            return inst.trapBlocks(&tb_buf).len > 0;
        }
        fn defsVReg(inst: MachIR.Inst, vr: MachIR.VReg) bool {
            for (inst.operands().defSlice()) |d| {
                if (d == vr) return true;
            }
            return false;
        }
        fn matchIndexedLoadAt(
            insts: []const MachIR.Inst,
            ii: usize,
        ) ?struct { dst: MachIR.VReg, base: MachIR.VReg, idx: MachIR.VReg, sc: u6, off: i32, kind: MachIR.MemKind } {
            const inst = insts[ii];
            if (inst == .load_mem_idx) {
                const l = inst.load_mem_idx;
                return .{ .dst = l.dst, .base = l.base, .idx = l.index, .sc = l.scale, .off = 0, .kind = l.kind };
            }
            if (inst == .load_mem) {
                const l = inst.load_mem;
                var k: usize = ii;
                while (k > 0) {
                    k -= 1;
                    const prev = insts[k];
                    if (prev == .add_shl_imm and prev.add_shl_imm.dst == l.base and prev.add_shl_imm.shift <= 4) {
                        const a = prev.add_shl_imm;
                        if (vregRedefinedAfter(insts[0..ii], k + 1, a.lhs) or vregRedefinedAfter(insts[0..ii], k + 1, a.rhs)) {
                            return null;
                        }
                        return .{ .dst = l.dst, .base = a.lhs, .idx = a.rhs, .sc = a.shift, .off = l.offset_bytes, .kind = l.kind };
                    }
                    if (defsVReg(prev, l.base)) return null;
                }
            }
            return null;
        }
        fn findLoadBefore(
            f: *const MachIR.Func,
            insts: []const MachIR.Inst,
            limit: usize,
            base_vr: MachIR.VReg,
            cand_idx: MachIR.VReg,
            sc: u6,
            off: i32,
            kind: MachIR.MemKind,
        ) ?MachIR.VReg {
            var k: usize = limit;
            while (k > 0) {
                k -= 1;
                const inst = insts[k];
                if (hasHazard(inst)) return null;
                if (defsVReg(inst, base_vr) or defsVReg(inst, cand_idx)) return null;
                if (matchIndexedLoadAt(insts, k)) |m| {
                    if (m.base == base_vr and m.idx == cand_idx and m.sc == sc and m.off == off and m.kind == kind and
                        f.vregClass(m.dst) == .gpr and !vregRedefinedAfter(insts[0..limit], k + 1, m.dst))
                    {
                        return m.dst;
                    }
                }
            }
            return null;
        }
    };

    for (sched.block_order) |m_bid| {
        const m_i = m_bid.index();
        if (m_i == 0 or m_i >= orig_n or touched[m_i]) continue;
        if (pred_count[m_i] != 2 or is_trap_target[m_i]) continue;
        if (func.blocks.items[m_i].is_cold) continue;

        const p0: usize = pred0[m_i];
        const p1: usize = pred1[m_i];
        if (p0 >= orig_n or p1 >= orig_n or p0 == p1 or p0 == m_i or p1 == m_i) continue;
        if (touched[p0] or touched[p1]) continue;
        if (func.blocks.items[p0].is_cold or func.blocks.items[p1].is_cold) continue;
        if (func.blocks.items[p0].term == .jump_table or func.blocks.items[p1].term == .jump_table) continue;

        const m_insts = func.blocks.items[m_i].insts.items;
        var ld_ii: usize = 0;
        while (ld_ii < m_insts.len) : (ld_ii += 1) {
            if (SelHelpers.hasHazard(m_insts[ld_ii])) break;
            const ld_m = SelHelpers.matchIndexedLoadAt(m_insts, ld_ii) orelse continue;
            if (func.vregClass(ld_m.dst) != .gpr or ld_m.base == ld_m.idx) continue;
            // Require `base` and `idx` come unmodified from entry of `m_bid`.
            var entry_clob = false;
            for (m_insts[0..ld_ii]) |prev| {
                if (SelHelpers.defsVReg(prev, ld_m.base) or SelHelpers.defsVReg(prev, ld_m.idx)) {
                    entry_clob = true;
                    break;
                }
            }
            if (entry_clob) continue;

            // Try `(p_sel, p_alt)` in both orientations.
            var matched = false;
            for ([_][2]usize{ .{ p0, p1 }, .{ p1, p0 } }) |pair| {
                const ps = pair[0];
                const pa = pair[1];
                const ps_blk = &func.blocks.items[ps];
                const pa_blk = &func.blocks.items[pa];
                if (ps_blk.term != .jump or ps_blk.term.jump != m_bid) continue;
                const pa_valid_term = switch (pa_blk.term) {
                    .jump => |j| j == m_bid,
                    .branch_nz => |b| (b.if_nonzero == m_bid) != (b.if_zero == m_bid),
                    .branch_bit => |b| (b.if_set == m_bid) != (b.if_clear == m_bid),
                    .branch_cmp => |b| (b.if_true == m_bid) != (b.if_false == m_bid),
                    .branch_cmp_imm => |b| (b.if_true == m_bid) != (b.if_false == m_bid),
                    .branch_fcmp => |b| (b.if_true == m_bid) != (b.if_false == m_bid),
                    .jump_table, .ret, .tail_call, .trap => false,
                };
                if (!pa_valid_term) continue;

                // Walk backwards in `ps_blk` from end to find `select`/`select_imm` defining `ld_m.idx`
                // with zero intervening hazards or defs of `ld_m.base`.
                const ps_insts = ps_blk.insts.items;
                var cur_idx = ld_m.idx;
                var sel_ii_opt: ?usize = null;
                var k: usize = ps_insts.len;
                while (k > 0) {
                    k -= 1;
                    const pi = ps_insts[k];
                    if (SelHelpers.hasHazard(pi) or SelHelpers.defsVReg(pi, ld_m.base)) break;
                    if (pi == .mov and pi.mov.dst == cur_idx) {
                        if (vregRedefinedAfter(ps_insts, k + 1, pi.mov.src)) break;
                        cur_idx = pi.mov.src;
                        continue;
                    }
                    if ((pi == .select and pi.select.dst == cur_idx) or (pi == .select_imm and pi.select_imm.dst == cur_idx)) {
                        sel_ii_opt = k;
                        break;
                    }
                    if (SelHelpers.defsVReg(pi, cur_idx)) break;
                }
                const sel_ii = sel_ii_opt orelse continue;
                const sel_inst = ps_insts[sel_ii];
                const idx_t = if (sel_inst == .select) sel_inst.select.true_val else sel_inst.select_imm.true_val;
                const idx_f = if (sel_inst == .select) sel_inst.select.false_val else sel_inst.select_imm.false_val;
                if (idx_t == idx_f) continue;

                const val_t = SelHelpers.findLoadBefore(func, ps_insts, sel_ii, ld_m.base, idx_t, ld_m.sc, ld_m.off, ld_m.kind) orelse continue;
                const val_f = SelHelpers.findLoadBefore(func, ps_insts, sel_ii, ld_m.base, idx_f, ld_m.sc, ld_m.off, ld_m.kind) orelse continue;

                // Emit `fwd_val = select(cond, val_t, val_f)` right before `sel_ii` in `ps_blk`.
                const fwd_val = func.newVReg();
                const fwd_sel: MachIR.Inst = if (sel_inst == .select)
                    .{ .select = .{
                        .dst = fwd_val,
                        .cond = sel_inst.select.cond,
                        .lhs = sel_inst.select.lhs,
                        .rhs = sel_inst.select.rhs,
                        .true_val = val_t,
                        .false_val = val_f,
                    } }
                else
                    .{ .select_imm = .{
                        .dst = fwd_val,
                        .cond = sel_inst.select_imm.cond,
                        .lhs = sel_inst.select_imm.lhs,
                        .imm = sel_inst.select_imm.imm,
                        .true_val = val_t,
                        .false_val = val_f,
                    } };
                try func.blocks.items[ps].insts.insert(func.allocator, sel_ii, fwd_sel);

                // Emit the exact load on edge `pa -> m_bid` (splitting if `pa` has 2 successors).
                const load_target_bid: MachIR.BlockId = if (func.blocks.items[pa].term == .jump)
                    @fromBackingInt(@as(u32, @intCast(pa)))
                else blk_e: {
                    const edge_bid = try func.newBlock(false);
                    func.blocks.items[edge_bid.index()].term = .{ .jump = m_bid };
                    replaceTermTarget(&func.blocks.items[pa].term, m_bid, edge_bid);
                    break :blk_e edge_bid;
                };
                if (ld_m.off == 0 and ld_m.sc <= 3) {
                    try func.appendInst(load_target_bid, .{ .load_mem_idx = .{
                        .dst = fwd_val,
                        .base = ld_m.base,
                        .index = ld_m.idx,
                        .scale = @intCast(ld_m.sc),
                        .kind = ld_m.kind,
                    } });
                } else {
                    const tmp_a = func.newVReg();
                    try func.appendInst(load_target_bid, .{ .add_shl_imm = .{
                        .dst = tmp_a,
                        .lhs = ld_m.base,
                        .rhs = ld_m.idx,
                        .shift = ld_m.sc,
                    } });
                    try func.appendInst(load_target_bid, .{ .load_mem = .{
                        .dst = fwd_val,
                        .base = tmp_a,
                        .offset_bytes = ld_m.off,
                        .kind = ld_m.kind,
                    } });
                }

                // Replace `m_bid[ld_ii]` with `mov ld_dst, fwd_val`.
                func.blocks.items[m_i].insts.items[ld_ii] = .{ .mov = .{ .dst = ld_m.dst, .src = fwd_val } };
                touched[m_i] = true;
                touched[ps] = true;
                touched[pa] = true;
                matched = true;
                break;
            }
            if (matched) break;
        }
    }
}

/// Loop-carried indexed store-to-load forwarding:
/// Inside a call-free natural loop `L` with a unique external entry `pre` and back-latches `B_1..B_k`,
/// when a single-def `.u64` load `ld_dst = load [base + idx*(1<<sc) + off]` executes on a store-free
/// prefix from the header (with loop-invariant `base` and `idx` updated only by `mov(idx, idx_next)`
/// on back-latches), AND:
///   1. Every back-latch stores `ld_dst` to `[base + idx_next*(1<<sc) + off]` before `mov(idx, idx_next)`
///      with zero intervening potentially-aliasing writes (either the final store, non-overlapping offset,
///      or followed only by `[base + idx*(1<<sc) + ...]` where `idx_next = (idx - 1) >> s < idx` with `idx > 0`).
///   2. The preheader entry stores `init_val` to `[base + idx_0*(1<<sc) + off]` with zero intervening
///      potentially-aliasing writes.
/// Then `[base + idx*(1<<sc) + off] == init_val` is a loop invariant: save `init_val` into a fresh VReg
/// at the preheader store and replace the in-loop reload with `mov ld_dst, saved`.
fn forwardLoopCarriedIndexedLoads(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const orig_n = func.blocks.items.len;
    const orig_vc: usize = func.vreg_count;
    if (orig_n < 3 or orig_vc == 0) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    // Fast-skip: require at least one non-cold loop block with `.store_mem`.
    var any_loop_store = false;
    for (sched.block_order) |bid| {
        const bi = bid.index();
        if (bi >= orig_n or sched.loop_depth[bi] == 0 or func.blocks.items[bi].is_cold) continue;
        for (func.blocks.items[bi].insts.items) |inst| {
            if (inst == .store_mem) {
                any_loop_store = true;
                break;
            }
        }
        if (any_loop_store) break;
    }
    if (!any_loop_store) return;

    const pred_count = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred_count);
    const pred0 = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred0);
    const pred1 = try allocator.alloc(u32, orig_n);
    defer allocator.free(pred1);
    @memset(pred_count, 0);
    @memset(pred0, 0);
    @memset(pred1, 0);
    pred_count[0] = 1; // implicit caller entry
    for (sched.block_order) |pbid| {
        const pi = pbid.index();
        if (pi >= orig_n) continue;
        const pblk = &func.blocks.items[pi];
        var sbuf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(pblk.term, &sbuf)) |s| {
            const si = s.index();
            if (si >= orig_n) continue;
            if (pred_count[si] == 0)
                pred0[si] = @intCast(pi)
            else if (pred_count[si] == 1)
                pred1[si] = @intCast(pi);
            pred_count[si] +|= 1;
        }
        if (pblk.term == .jump_table) {
            const jt = pblk.term.jump_table;
            for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                const si = s.index();
                if (si < orig_n) pred_count[si] +|= 3;
            }
        }
        var tb_buf: [2]MachIR.BlockId = undefined;
        for (pblk.insts.items) |inst| {
            for (inst.trapBlocks(&tb_buf)) |tb| {
                const si = tb.index();
                if (si < orig_n) pred_count[si] +|= 3;
            }
        }
    }

    const in_loop = try allocator.alloc(bool, orig_n);
    defer allocator.free(in_loop);
    const has_prior_store = try allocator.alloc(bool, orig_n);
    defer allocator.free(has_prior_store);
    const blk_has_store = try allocator.alloc(bool, orig_n);
    defer allocator.free(blk_has_store);

    const LcHelpers = struct {
        fn defsVReg(inst: MachIR.Inst, vr: MachIR.VReg) bool {
            for (inst.operands().defSlice()) |d| {
                if (d == vr) return true;
            }
            return false;
        }
        fn rangesOverlap(off1: i32, sz1: u32, off2: i32, sz2: u32) bool {
            const s1: i64 = off1;
            const e1: i64 = s1 + @as(i64, sz1);
            const s2: i64 = off2;
            const e2: i64 = s2 + @as(i64, sz2);
            return s1 < e2 and s2 < e1;
        }
        const AddrMatch = struct { base: MachIR.VReg, idx: MachIR.VReg, sc: u6 };
        fn matchAddr(insts: []const MachIR.Inst, limit: usize, addr_vr: MachIR.VReg) ?AddrMatch {
            var cur = addr_vr;
            var k: usize = limit;
            while (k > 0) {
                k -= 1;
                const prev = insts[k];
                if (prev == .mov and prev.mov.dst == cur) {
                    if (vregRedefinedAfter(insts[0..limit], k + 1, prev.mov.src)) return null;
                    cur = prev.mov.src;
                    continue;
                }
                if (prev == .add_shl_imm and prev.add_shl_imm.dst == cur and prev.add_shl_imm.shift <= 4) {
                    const a = prev.add_shl_imm;
                    if (vregRedefinedAfter(insts[0..limit], k + 1, a.lhs) or vregRedefinedAfter(insts[0..limit], k + 1, a.rhs)) {
                        return null;
                    }
                    return .{ .base = a.lhs, .idx = a.rhs, .sc = a.shift };
                }
                if (defsVReg(prev, cur)) return null;
            }
            return null;
        }
        fn resolvesTo(insts: []const MachIR.Inst, limit: usize, vr: MachIR.VReg, target: MachIR.VReg) bool {
            var cur = vr;
            if (cur == target) return true;
            var k: usize = limit;
            while (k > 0) {
                k -= 1;
                const prev = insts[k];
                if (prev == .mov and prev.mov.dst == cur) {
                    if (vregRedefinedAfter(insts[0..limit], k + 1, prev.mov.src)) return false;
                    cur = prev.mov.src;
                    if (cur == target) return true;
                    continue;
                }
                if (defsVReg(prev, cur)) return false;
            }
            return false;
        }
        fn guardsNonZero(blk: *const MachIR.Block, tgt: MachIR.BlockId, vr_in: MachIR.VReg) bool {
            // Walk trailing `mov`s in `blk` to find alias checked by terminator.
            var vr = vr_in;
            const insts = blk.insts.items;
            var k: usize = insts.len;
            while (k > 0) {
                k -= 1;
                const pi = insts[k];
                if (pi == .mov and pi.mov.dst == vr) {
                    if (vregRedefinedAfter(insts, k + 1, pi.mov.src)) break;
                    vr = pi.mov.src;
                    continue;
                }
                if (defsVReg(pi, vr)) break;
            }
            return switch (blk.term) {
                .branch_nz => |bn| bn.if_nonzero == tgt and bn.if_zero != tgt and (bn.cond == vr_in or bn.cond == vr),
                .branch_cmp_imm => |bc| bc.imm == 0 and bc.if_true != bc.if_false and (bc.lhs == vr_in or bc.lhs == vr) and
                    ((bc.if_true == tgt and (bc.cond == .gt_u or bc.cond == .ne)) or
                        (bc.if_false == tgt and (bc.cond == .le_u or bc.cond == .eq))),
                .jump, .branch_cmp, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
            };
        }
        fn loopDefCount(f: *const MachIR.Func, lbs: []const usize, vr: MachIR.VReg) u32 {
            var cnt: u32 = 0;
            for (lbs) |lbi| {
                for (f.blocks.items[lbi].insts.items) |inst| {
                    if (defsVReg(inst, vr)) cnt +|= 1;
                }
            }
            return cnt;
        }
        fn matchAddrCrossBlock(
            f: *const MachIR.Func,
            bl_i: usize,
            limit: usize,
            addr_vr: MachIR.VReg,
            p_cnt: []const u32,
            p0: []const u32,
            in_l: []const bool,
        ) ?AddrMatch {
            const binsts = f.blocks.items[bl_i].insts.items;
            if (matchAddr(binsts, limit, addr_vr)) |am| return am;
            if (p_cnt[bl_i] != 1) return null;
            const pbi: usize = p0[bl_i];
            if (pbi >= in_l.len or !in_l[pbi] or pbi == bl_i) return null;
            // Trace `addr_vr` backwards through `mov`s in `binsts[0..limit]` to entry of `bl_i`.
            var cur = addr_vr;
            var k: usize = limit;
            while (k > 0) {
                k -= 1;
                const prev = binsts[k];
                if (prev == .mov and prev.mov.dst == cur) {
                    if (vregRedefinedAfter(binsts[0..limit], k + 1, prev.mov.src)) return null;
                    cur = prev.mov.src;
                    continue;
                }
                if (defsVReg(prev, cur)) return null;
            }
            const pinsts = f.blocks.items[pbi].insts.items;
            const am = matchAddr(pinsts, pinsts.len, cur) orelse return null;
            if (vregRedefinedAfter(binsts[0..limit], 0, am.base) or vregRedefinedAfter(binsts[0..limit], 0, am.idx)) {
                return null;
            }
            return am;
        }
        fn dominatesInLoop(
            f: *const MachIR.Func,
            hdr_i: usize,
            dom_bi: usize,
            target_bi: usize,
            lbs: []const usize,
            in_l: []const bool,
        ) bool {
            if (dom_bi == hdr_i or dom_bi == target_bi) return true;
            var vis: [32]bool = @splat(false);
            var q: [32]usize = undefined;
            var qh: usize = 0;
            var qt: usize = 0;
            const findSlot = struct {
                fn at(arr: []const usize, bi: usize) ?usize {
                    for (arr, 0..) |v, i| {
                        if (v == bi) return i;
                    }
                    return null;
                }
            }.at;
            const hdr_slot = findSlot(lbs, hdr_i) orelse return false;
            vis[hdr_slot] = true;
            q[qt] = hdr_i;
            qt += 1;
            while (qh < qt) : (qh += 1) {
                const cur = q[qh];
                if (cur == target_bi) return false;
                var sbuf: [2]MachIR.BlockId = undefined;
                for (f.termSuccs(f.blocks.items[cur].term, &sbuf)) |s| {
                    const si = s.index();
                    if (si >= in_l.len or !in_l[si] or si == dom_bi) continue;
                    const slot = findSlot(lbs, si) orelse continue;
                    if (!vis[slot]) {
                        vis[slot] = true;
                        q[qt] = si;
                        qt += 1;
                    }
                }
            }
            return true;
        }
        fn findShrinkingParentInLoop(
            f: *const MachIR.Func,
            lbs: []const usize,
            idx_vr: MachIR.VReg,
            next_vr: MachIR.VReg,
        ) ?struct { bi: usize, ii: usize } {
            if (loopDefCount(f, lbs, next_vr) != 1) return null;
            for (lbs) |lbi| {
                const insts = f.blocks.items[lbi].insts.items;
                for (insts, 0..) |inst, ii| {
                    if (inst == .lsr_imm and inst.lsr_imm.dst == next_vr and inst.lsr_imm.shift >= 1) {
                        const t_vr = inst.lsr_imm.lhs;
                        var j: usize = ii;
                        while (j > 0) {
                            j -= 1;
                            const prev = insts[j];
                            if ((prev == .sub_imm and prev.sub_imm.dst == t_vr and prev.sub_imm.lhs == idx_vr and prev.sub_imm.imm == 1) or
                                (prev == .usub_trap_imm and prev.usub_trap_imm.dst == t_vr and prev.usub_trap_imm.lhs == idx_vr and prev.usub_trap_imm.imm == 1))
                            {
                                if (!vregRedefinedAfter(insts[0..ii], j + 1, idx_vr)) {
                                    return .{ .bi = lbi, .ii = ii };
                                }
                                return null;
                            }
                            if (defsVReg(prev, t_vr) or defsVReg(prev, idx_vr)) return null;
                        }
                        return null;
                    }
                }
            }
            return null;
        }
    };

    var hdr_i: usize = 1;
    while (hdr_i < orig_n) : (hdr_i += 1) {
        const hdr_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(hdr_i)));
        if (func.blocks.items[hdr_i].is_cold) continue;

        var back_latches: [4]MachIR.BlockId = undefined;
        var back_count: usize = 0;
        var back_overflow = false;
        var ext_pred: ?MachIR.BlockId = null;
        var ext_count: u32 = 0;
        var has_trap_into_hdr = false;
        for (sched.block_order) |pbid| {
            const pi = pbid.index();
            if (pi >= orig_n) continue;
            const pblk = &func.blocks.items[pi];
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (pblk.insts.items) |inst| {
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    if (tb == hdr_bid) has_trap_into_hdr = true;
                }
            }
            if (pblk.term == .jump_table) {
                const jt = pblk.term.jump_table;
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                    if (s == hdr_bid) has_trap_into_hdr = true;
                }
            }
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(pblk.term, &sbuf)) |s| {
                if (s == hdr_bid) {
                    if (sched.isInLoop(pbid, hdr_bid)) {
                        if (back_count < back_latches.len) {
                            back_latches[back_count] = pbid;
                            back_count += 1;
                        } else back_overflow = true;
                    } else {
                        ext_count += 1;
                        ext_pred = pbid;
                    }
                }
            }
        }
        if (has_trap_into_hdr or back_count == 0 or back_overflow or ext_count != 1) continue;
        const pre_bid = ext_pred orelse continue;
        if (pre_bid.index() >= orig_n) continue;

        @memset(in_loop, false);
        var loop_blocks: [32]usize = undefined;
        var loop_count: usize = 0;
        var total_insts: usize = 0;
        var bad_loop = false;
        for (sched.block_order) |bid| {
            const bi = bid.index();
            if (bi >= orig_n or !sched.isInLoop(bid, hdr_bid)) continue;
            if (loop_count >= loop_blocks.len) {
                bad_loop = true;
                break;
            }
            in_loop[bi] = true;
            loop_blocks[loop_count] = bi;
            loop_count += 1;
            const b = &func.blocks.items[bi];
            total_insts += b.insts.items.len;
            if (b.term == .jump_table) {
                bad_loop = true;
                break;
            }
            var has_st = false;
            for (b.insts.items) |inst| {
                if (inst.operands().is_call) {
                    bad_loop = true;
                    break;
                }
                if (inst.writesMemory()) {
                    if (inst != .store_mem) {
                        bad_loop = true;
                        break;
                    }
                    has_st = true;
                }
            }
            blk_has_store[bi] = has_st;
            if (bad_loop) break;
        }
        if (bad_loop or loop_count == 0 or total_insts > 160) continue;

        // Compute `has_prior_store[bi]` for all blocks in `L` (exact forward propagation from `hdr_bid`).
        for (loop_blocks[0..loop_count]) |lbi| has_prior_store[lbi] = false;
        while (true) {
            var ch = false;
            for (loop_blocks[0..loop_count]) |lbi| {
                if (!has_prior_store[lbi] and !blk_has_store[lbi]) continue;
                var sbuf: [2]MachIR.BlockId = undefined;
                for (func.termSuccs(func.blocks.items[lbi].term, &sbuf)) |s| {
                    const si = s.index();
                    if (si < orig_n and in_loop[si] and si != hdr_i and !has_prior_store[si]) {
                        has_prior_store[si] = true;
                        ch = true;
                    }
                }
            }
            if (!ch) break;
        }

        // Scan store-free prefixes in `L` for `.u64` indexed loads whose value is preserved across iterations.
        for (loop_blocks[0..loop_count]) |ld_bi| {
            if (has_prior_store[ld_bi]) continue;
            const ld_insts = func.blocks.items[ld_bi].insts.items;
            for (ld_insts, 0..) |inst, ld_ii| {
                if (inst.writesMemory()) break;
                const cand: ?struct { dst: MachIR.VReg, base: MachIR.VReg, idx: MachIR.VReg, sc: u6, off: i32 } = if (inst == .load_mem and inst.load_mem.kind == .u64) blk_lm: {
                    const lm = inst.load_mem;
                    const am = LcHelpers.matchAddr(ld_insts, ld_ii, lm.base) orelse break :blk_lm null;
                    break :blk_lm .{ .dst = lm.dst, .base = am.base, .idx = am.idx, .sc = am.sc, .off = lm.offset_bytes };
                } else if (inst == .load_mem_idx and inst.load_mem_idx.kind == .u64) blk_lmi: {
                    const lm = inst.load_mem_idx;
                    break :blk_lmi .{ .dst = lm.dst, .base = lm.base, .idx = lm.index, .sc = lm.scale, .off = 0 };
                } else null;
                const c = cand orelse continue;
                if (c.base == c.idx or c.dst == c.base or c.dst == c.idx) continue;
                if (c.dst.index() >= orig_vc or LcHelpers.loopDefCount(func, loop_blocks[0..loop_count], c.dst) != 1) continue;
                if (func.vregClass(c.dst) != .gpr) continue;

                // Verify `c.base` is loop-invariant in `L` and `c.idx` is updated ONLY by `mov(idx, idx_next)`
                // on every back-latch (with no stores after that `mov`).
                var base_inv = true;
                var idx_ok = true;
                var bl_next: [4]MachIR.VReg = undefined;
                var bl_mov_i: [4]usize = undefined;
                var bl_has_mov: [4]bool = @splat(false);
                for (loop_blocks[0..loop_count]) |lbi| {
                    var bl_slot: ?usize = null;
                    for (back_latches[0..back_count], 0..) |bl, bi_k| {
                        if (bl.index() == lbi) bl_slot = bi_k;
                    }
                    const binsts = func.blocks.items[lbi].insts.items;
                    for (binsts, 0..) |bi_inst, ii| {
                        if (bi_inst == .mov and bi_inst.mov.dst == bi_inst.mov.src) continue;
                        if (LcHelpers.defsVReg(bi_inst, c.base)) {
                            base_inv = false;
                            break;
                        }
                        if (LcHelpers.defsVReg(bi_inst, c.idx)) {
                            const slot = bl_slot orelse {
                                idx_ok = false;
                                break;
                            };
                            if (bl_has_mov[slot] or bi_inst != .mov or bi_inst.mov.dst != c.idx or bi_inst.mov.src == c.idx) {
                                idx_ok = false;
                                break;
                            }
                            if (vregRedefinedAfter(binsts, ii + 1, bi_inst.mov.src)) {
                                idx_ok = false;
                                break;
                            }
                            for (binsts[ii + 1 ..]) |after| {
                                if (after.writesMemory()) {
                                    idx_ok = false;
                                    break;
                                }
                            }
                            bl_has_mov[slot] = true;
                            bl_next[slot] = bi_inst.mov.src;
                            bl_mov_i[slot] = ii;
                        }
                    }
                    if (!base_inv or !idx_ok) break;
                }
                if (!base_inv or !idx_ok) continue;
                var all_bl_mov = true;
                for (0..back_count) |k| {
                    if (!bl_has_mov[k]) all_bl_mov = false;
                }
                if (!all_bl_mov) continue;

                // Verify `ld_bi` dominates every back-latch inside `L` so `c.dst` always holds the
                // current iteration's loaded value on every path reaching any back-latch.
                var ld_dom_all = true;
                for (back_latches[0..back_count]) |bl| {
                    if (!LcHelpers.dominatesInLoop(func, hdr_i, ld_bi, bl.index(), loop_blocks[0..loop_count], in_loop)) {
                        ld_dom_all = false;
                        break;
                    }
                }
                if (!ld_dom_all) continue;

                // Part A: Verify EVERY back-latch stores `c.dst` to `[c.base + bl_next*(1<<sc) + off]`
                // with zero potentially-aliasing intervening stores before `bl_mov_i`.
                var latches_ok = true;
                for (0..back_count) |k| {
                    const bl_i = back_latches[k].index();
                    const binsts = func.blocks.items[bl_i].insts.items;
                    const nxt = bl_next[k];
                    const mov_i = bl_mov_i[k];

                    // Check whether `nxt < c.idx` is proven (strictly shrinking parent dominating `bl_i`,
                    // with `c.idx > 0` guarded on entry and every back-latch).
                    const shrink_def = blk_sp: {
                        const sd = LcHelpers.findShrinkingParentInLoop(func, loop_blocks[0..loop_count], c.idx, nxt) orelse break :blk_sp null;
                        if (!LcHelpers.dominatesInLoop(func, hdr_i, sd.bi, bl_i, loop_blocks[0..loop_count], in_loop)) break :blk_sp null;
                        // Check `c.idx > 0` on `pre_bid -> hdr_bid` (or single-pred parent of `pre_bid` if `pre_bid` is a guard block)
                        // AND on every back-latch `bl -> hdr_bid`.
                        var entry_nz = LcHelpers.guardsNonZero(&func.blocks.items[pre_bid.index()], hdr_bid, c.idx);
                        if (!entry_nz and pred_count[pre_bid.index()] == 1 and pre_bid != .entry) {
                            const pp = pred0[pre_bid.index()];
                            if (pp < orig_n and !in_loop[pp]) {
                                var p_clob = false;
                                var alias = c.idx;
                                var pk = func.blocks.items[pre_bid.index()].insts.items.len;
                                while (pk > 0) {
                                    pk -= 1;
                                    const pi = func.blocks.items[pre_bid.index()].insts.items[pk];
                                    if (pi == .mov and pi.mov.dst == alias) {
                                        alias = pi.mov.src;
                                    } else if (LcHelpers.defsVReg(pi, alias)) {
                                        p_clob = true;
                                        break;
                                    }
                                }
                                if (!p_clob) {
                                    entry_nz = LcHelpers.guardsNonZero(&func.blocks.items[pp], pre_bid, alias);
                                }
                            }
                        }
                        if (!entry_nz) break :blk_sp null;
                        for (back_latches[0..back_count]) |bl2| {
                            if (!LcHelpers.guardsNonZero(&func.blocks.items[bl2.index()], hdr_bid, c.idx)) break :blk_sp null;
                        }
                        break :blk_sp sd;
                    };

                    var found_st = false;
                    var j: usize = mov_i;
                    while (j > 0) {
                        j -= 1;
                        const bi_inst = binsts[j];
                        if (LcHelpers.defsVReg(bi_inst, nxt)) {
                            latches_ok = false;
                            break;
                        }
                        if (bi_inst != .store_mem) continue;
                        const st = bi_inst.store_mem;
                        const st_am = LcHelpers.matchAddrCrossBlock(func, bl_i, j, st.base, pred_count, pred0, in_loop) orelse {
                            latches_ok = false;
                            break;
                        };
                        if (st_am.base == c.base and st_am.idx == nxt and st_am.sc == c.sc) {
                            if (st.offset_bytes == c.off and st.kind == .u64 and LcHelpers.resolvesTo(binsts, j, st.value, c.dst)) {
                                found_st = true;
                                break;
                            }
                            if (LcHelpers.rangesOverlap(st.offset_bytes, st.kind.byteSize(), c.off, 8)) {
                                latches_ok = false;
                                break;
                            }
                            continue;
                        }
                        if (shrink_def) |sd| {
                            if (st_am.base == c.base and st_am.idx == c.idx and st_am.sc == c.sc and
                                c.sc >= 3 and c.off >= 0 and st.offset_bytes >= 0 and
                                @as(i64, c.off) + 8 <= (@as(i64, 1) << c.sc) + @as(i64, st.offset_bytes) and
                                (sd.bi != bl_i or sd.ii < j))
                            {
                                continue; // proven disjoint (`nxt < c.idx` with non-overlapping stride & offsets)
                            }
                        }
                        latches_ok = false;
                        break;
                    }
                    if (!found_st or !latches_ok) {
                        latches_ok = false;
                        break;
                    }
                }
                if (!latches_ok) continue;

                const EntryGuard = struct {
                    lhs: MachIR.VReg,
                    rhs: MachIR.VReg,
                    strict_lt: bool, // true: `lhs <u rhs`; false: `lhs <=u rhs`
                };
                const GuardHelpers = struct {
                    fn extract(term: MachIR.Terminator, tgt: MachIR.BlockId) ?EntryGuard {
                        if (term != .branch_cmp) return null;
                        const bc = term.branch_cmp;
                        if (bc.if_true == bc.if_false or bc.lhs == bc.rhs) return null;
                        if ((bc.cond == .lt_u and bc.if_true == tgt) or (bc.cond == .ge_u and bc.if_false == tgt)) {
                            return .{ .lhs = bc.lhs, .rhs = bc.rhs, .strict_lt = true };
                        }
                        if ((bc.cond == .le_u and bc.if_true == tgt) or (bc.cond == .gt_u and bc.if_false == tgt)) {
                            return .{ .lhs = bc.lhs, .rhs = bc.rhs, .strict_lt = false };
                        }
                        return null;
                    }
                    fn provenNonZeroAtEntry(
                        f: *const MachIR.Func,
                        bi: usize,
                        vr_in: MachIR.VReg,
                        depth: u8,
                        p_cnt: []const u32,
                        p0: []const u32,
                        p1: []const u32,
                    ) bool {
                        if (bi == 0 or bi >= p_cnt.len) return false;
                        const bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(bi)));
                        const pc = p_cnt[bi];
                        if (pc == 1) {
                            const pi: usize = p0[bi];
                            if (pi == bi or pi >= p_cnt.len) return false;
                            if (LcHelpers.guardsNonZero(&f.blocks.items[pi], bid, vr_in)) return true;
                            if (depth == 0) return false;
                            // Translate `vr_in` backwards across `pi` through `mov`s only.
                            var vr = vr_in;
                            const pinsts = f.blocks.items[pi].insts.items;
                            var k: usize = pinsts.len;
                            while (k > 0) {
                                k -= 1;
                                const p_inst = pinsts[k];
                                if (p_inst == .mov and p_inst.mov.dst == vr) {
                                    if (vregRedefinedAfter(pinsts, k + 1, p_inst.mov.src)) return false;
                                    vr = p_inst.mov.src;
                                    continue;
                                }
                                if (LcHelpers.defsVReg(p_inst, vr)) return false;
                            }
                            return provenNonZeroAtEntry(f, pi, vr, depth - 1, p_cnt, p0, p1);
                        }
                        if (pc == 2 and depth > 0) {
                            const pa: usize = p0[bi];
                            const pb: usize = p1[bi];
                            if (pa == pb or pa == bi or pb == bi or pa >= p_cnt.len or pb >= p_cnt.len) return false;
                            // Both predecessors must establish `vr_in != 0` on their edge to `bi`.
                            const checkEdge = struct {
                                fn ok(
                                    f2: *const MachIR.Func,
                                    pi: usize,
                                    tgt: MachIR.BlockId,
                                    vr_start: MachIR.VReg,
                                    d: u8,
                                    pc2: []const u32,
                                    p0_2: []const u32,
                                    p1_2: []const u32,
                                ) bool {
                                    if (LcHelpers.guardsNonZero(&f2.blocks.items[pi], tgt, vr_start)) return true;
                                    var vr = vr_start;
                                    const pinsts = f2.blocks.items[pi].insts.items;
                                    var k: usize = pinsts.len;
                                    while (k > 0) {
                                        k -= 1;
                                        const e_inst = pinsts[k];
                                        if (e_inst == .mov and e_inst.mov.dst == vr) {
                                            if (vregRedefinedAfter(pinsts, k + 1, e_inst.mov.src)) return false;
                                            vr = e_inst.mov.src;
                                            continue;
                                        }
                                        if (LcHelpers.defsVReg(e_inst, vr)) return false;
                                    }
                                    return provenNonZeroAtEntry(f2, pi, vr, d - 1, pc2, p0_2, p1_2);
                                }
                            }.ok;
                            return checkEdge(f, pa, bid, vr_in, depth, p_cnt, p0, p1) and
                                checkEdge(f, pb, bid, vr_in, depth, p_cnt, p0, p1);
                        }
                        return false;
                    }
                    fn isInfeasiblePred(
                        f: *const MachIR.Func,
                        cand_bi: usize,
                        target_bid: MachIR.BlockId,
                        g_in: EntryGuard,
                        p_cnt: []const u32,
                        p0: []const u32,
                        p1: []const u32,
                        in_l: []const bool,
                    ) bool {
                        if (cand_bi == 0 or cand_bi >= in_l.len or in_l[cand_bi]) return false;
                        if (cand_bi == target_bid.index()) return false;
                        const cblk = &f.blocks.items[cand_bi];
                        if (cblk.term != .jump or cblk.term.jump != target_bid) return false;
                        if (p_cnt[cand_bi] != 1) return false;
                        const pp: usize = p0[cand_bi];
                        if (pp >= in_l.len or in_l[pp] or pp == cand_bi or pp == target_bid.index()) return false;

                        // Translate `(g_in.lhs, g_in.rhs)` backwards across `cand_bi` through `mov`s only.
                        var gl = g_in.lhs;
                        var gr = g_in.rhs;
                        const cinsts = cblk.insts.items;
                        var k: usize = cinsts.len;
                        while (k > 0) {
                            k -= 1;
                            const c_inst = cinsts[k];
                            const defs_l = LcHelpers.defsVReg(c_inst, gl);
                            const defs_r = LcHelpers.defsVReg(c_inst, gr);
                            if (defs_l or defs_r) {
                                if (c_inst != .mov) return false;
                                const m = c_inst.mov;
                                if (defs_l) gl = m.src;
                                if (defs_r) gr = m.src;
                            }
                        }
                        const cand_bid: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(cand_bi)));
                        const pp_term = f.blocks.items[pp].term;
                        // Contradiction A: `pp -> cand_bi` enforces the exact negation of `gl <u gr` (or `gl <=u gr`).
                        if (pp_term == .branch_cmp) {
                            const bc = pp_term.branch_cmp;
                            if (bc.if_true != bc.if_false and bc.lhs == gl and bc.rhs == gr) {
                                if (g_in.strict_lt) {
                                    if ((bc.cond == .ge_u and bc.if_true == cand_bid) or
                                        (bc.cond == .lt_u and bc.if_false == cand_bid)) return true;
                                } else {
                                    if ((bc.cond == .gt_u and bc.if_true == cand_bid) or
                                        (bc.cond == .le_u and bc.if_false == cand_bid)) return true;
                                }
                            }
                        }
                        // Contradiction B: `pp -> cand_bi` enforces `gr == 0`, while entry guard requires `gr >=u 1`
                        // (either `gl <u gr` directly, or `gl <=u gr` with `gl != 0` proven at entry of `pp`).
                        const pp_forces_gr_zero = switch (pp_term) {
                            .branch_nz => |bn| bn.cond == gr and bn.if_zero == cand_bid and bn.if_nonzero != cand_bid,
                            .branch_cmp_imm => |bc| bc.imm == 0 and bc.lhs == gr and bc.if_true != bc.if_false and
                                ((bc.cond == .eq and bc.if_true == cand_bid) or
                                    (bc.cond == .ne and bc.if_false == cand_bid) or
                                    (bc.cond == .le_u and bc.if_true == cand_bid) or
                                    (bc.cond == .gt_u and bc.if_false == cand_bid)),
                            .jump, .branch_cmp, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
                        };
                        if (pp_forces_gr_zero) {
                            if (g_in.strict_lt) return true;
                            // Check `gl != 0` at end of `pp` (translate through `pp` then check `provenNonZeroAtEntry`).
                            var gl_pp = gl;
                            const pp_insts = f.blocks.items[pp].insts.items;
                            var pk: usize = pp_insts.len;
                            while (pk > 0) {
                                pk -= 1;
                                const pp_inst = pp_insts[pk];
                                if (pp_inst == .mov and pp_inst.mov.dst == gl_pp) {
                                    if (vregRedefinedAfter(pp_insts, pk + 1, pp_inst.mov.src)) return false;
                                    gl_pp = pp_inst.mov.src;
                                    continue;
                                }
                                if (LcHelpers.defsVReg(pp_inst, gl_pp)) return false;
                            }
                            if (provenNonZeroAtEntry(f, pp, gl_pp, 4, p_cnt, p0, p1)) return true;
                        }
                        return false;
                    }
                };

                // Part B: Walk backwards from end of `pre_bid` (up to 4 hops across single-pred blocks,
                // or at most one 2-pred merge whose sibling is mathematically proven infeasible by
                // `pre_bid -> hdr_bid`'s entry guard) to find the matching preheader store.
                var cur_bi: usize = pre_bid.index();
                var cur_base = c.base;
                var cur_idx = c.idx;
                var idx_is_zero = false;
                var entry_guard: ?EntryGuard = GuardHelpers.extract(func.blocks.items[cur_bi].term, hdr_bid);
                var dead_infeasible_bi: ?usize = null;
                var visited: [5]usize = undefined;
                var visited_cnt: usize = 0;
                var found_pre: ?struct { bi: usize, ii: usize, init_val: MachIR.VReg } = null;
                var pre_bad = false;

                for (0..5) |_| {
                    if (cur_bi >= orig_n or in_loop[cur_bi]) {
                        pre_bad = true;
                        break;
                    }
                    var already_vis = false;
                    for (visited[0..visited_cnt]) |vb| {
                        if (vb == cur_bi) already_vis = true;
                    }
                    if (already_vis) {
                        pre_bad = true;
                        break;
                    }
                    visited[visited_cnt] = cur_bi;
                    visited_cnt += 1;

                    const pinsts = func.blocks.items[cur_bi].insts.items;
                    var k: usize = pinsts.len;
                    while (k > 0) {
                        k -= 1;
                        const pi = pinsts[k];
                        if (pi.operands().is_call) {
                            pre_bad = true;
                            break;
                        }
                        if (pi.writesMemory()) {
                            if (pi != .store_mem) {
                                pre_bad = true;
                                break;
                            }
                            const st = pi.store_mem;
                            const same_slot_base = if (idx_is_zero)
                                (st.base == cur_base or
                                    LcHelpers.resolvesTo(pinsts, k, st.base, cur_base) or
                                    LcHelpers.resolvesTo(pinsts, k, cur_base, st.base))
                            else blk_am: {
                                const am = LcHelpers.matchAddr(pinsts, k, st.base) orelse break :blk_am false;
                                const base_eq = am.base == cur_base or LcHelpers.resolvesTo(pinsts, k, cur_base, am.base);
                                const idx_eq = am.idx == cur_idx or LcHelpers.resolvesTo(pinsts, k, cur_idx, am.idx);
                                break :blk_am (base_eq and idx_eq and am.sc == c.sc);
                            };
                            if (same_slot_base) {
                                if (st.offset_bytes == c.off and st.kind == .u64 and func.vregClass(st.value) == .gpr) {
                                    found_pre = .{ .bi = cur_bi, .ii = k, .init_val = st.value };
                                    break;
                                }
                                if (LcHelpers.rangesOverlap(st.offset_bytes, st.kind.byteSize(), c.off, 8)) {
                                    pre_bad = true;
                                    break;
                                }
                                continue;
                            }
                            pre_bad = true;
                            break;
                        }
                        if (pi == .mov and pi.mov.dst == pi.mov.src) continue;
                        if (entry_guard) |*eg| {
                            const dl = LcHelpers.defsVReg(pi, eg.lhs);
                            const dr = LcHelpers.defsVReg(pi, eg.rhs);
                            if (dl or dr) {
                                if (pi == .mov) {
                                    if (dl) eg.lhs = pi.mov.src;
                                    if (dr) eg.rhs = pi.mov.src;
                                } else {
                                    entry_guard = null;
                                }
                            }
                        }
                        const defs_b = LcHelpers.defsVReg(pi, cur_base);
                        const defs_i = !idx_is_zero and LcHelpers.defsVReg(pi, cur_idx);
                        if (defs_b or defs_i) {
                            if (pi == .mov) {
                                if (defs_b) cur_base = pi.mov.src;
                                if (defs_i) cur_idx = pi.mov.src;
                                continue;
                            }
                            if (!defs_b and defs_i and pi == .const_i64 and pi.const_i64.dst == cur_idx and pi.const_i64.value == 0) {
                                idx_is_zero = true;
                                continue;
                            }
                            pre_bad = true;
                            break;
                        }
                    }
                    if (found_pre != null or pre_bad) break;
                    if (cur_bi == 0) break;
                    if (pred_count[cur_bi] == 1) {
                        if (pred0[cur_bi] == cur_bi) break;
                        const next_bi: usize = pred0[cur_bi];
                        if (entry_guard == null) {
                            const cur_bid_tmp: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(cur_bi)));
                            entry_guard = GuardHelpers.extract(func.blocks.items[next_bi].term, cur_bid_tmp);
                        }
                        cur_bi = next_bi;
                    } else if (pred_count[cur_bi] == 2 and dead_infeasible_bi == null and entry_guard != null) {
                        const pa: usize = pred0[cur_bi];
                        const pb: usize = pred1[cur_bi];
                        if (pa == pb or pa == cur_bi or pb == cur_bi) break;
                        const cur_bid_tmp: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(cur_bi)));
                        const pa_dead = GuardHelpers.isInfeasiblePred(func, pa, cur_bid_tmp, entry_guard.?, pred_count, pred0, pred1, in_loop);
                        const pb_dead = GuardHelpers.isInfeasiblePred(func, pb, cur_bid_tmp, entry_guard.?, pred_count, pred0, pred1, in_loop);
                        if (pa_dead and !pb_dead) {
                            dead_infeasible_bi = pa;
                            cur_bi = pb;
                        } else if (pb_dead and !pa_dead) {
                            dead_infeasible_bi = pb;
                            cur_bi = pa;
                        } else {
                            break;
                        }
                    } else {
                        break;
                    }
                }

                const pre_match = found_pre orelse continue;
                // Rewrite: save `init_val` into fresh loop-invariant VReg at the preheader store and replace `ld`!
                const saved = func.newVReg();
                try func.blocks.items[pre_match.bi].insts.insert(func.allocator, pre_match.ii, .{ .mov = .{
                    .dst = saved,
                    .src = pre_match.init_val,
                } });
                if (dead_infeasible_bi) |dead_bi| {
                    // Static-def completeness for RegAlloc/RegAllocCertify along the dynamically
                    // infeasible sibling edge (which always branches away from `hdr_bid` at `pre_bid`).
                    try func.blocks.items[dead_bi].insts.append(func.allocator, .{ .const_i64 = .{
                        .dst = saved,
                        .value = 0,
                    } });
                }
                func.blocks.items[ld_bi].insts.items[ld_ii] = .{ .mov = .{
                    .dst = c.dst,
                    .src = saved,
                } };
            }
        }
    }
}

/// Z3 #322: Stride-24 pointer induction-variable strength reduction (`closure_pipe`, `aoc_parse_160k`):
/// Inside a natural loop with a unique `.jump = hdr` preheader, when a `+1`-stepped induction variable `iv`
/// computes `t = add_shl_imm(iv, iv, 1); ptr = add_shl_imm(base, t, 3)` (i.e. `base + iv * 24`) with
/// loop-invariant `base`, initialize `p_iv = base + iv * 24` in the preheader, replace `ptr` with `p_iv`,
/// and step `p_iv = add_imm(p_iv, 24)` alongside every `iv += 1` inside the loop.
fn strengthReduceStride24Loops(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const n = func.blocks.items.len;
    if (n < 2) return;

    var sched = try Schedule.orderBlocks(allocator, func);
    defer sched.deinit(allocator);

    const in_loop = try allocator.alloc(bool, n);
    defer allocator.free(in_loop);
    const iv_clean = try allocator.alloc(bool, n);
    defer allocator.free(iv_clean);

    for (sched.block_order) |hdr_bid| {
        if (sched.loop_header[hdr_bid.index()] != hdr_bid) continue;
        const hdr_i = hdr_bid.index();
        if (func.blocks.items[hdr_i].is_cold) continue;

        @memset(in_loop, false);
        var loop_blks: [24]usize = undefined;
        var loop_cnt: usize = 0;
        var too_big = false;
        for (sched.block_order) |bid| {
            if (sched.isInLoop(bid, hdr_bid)) {
                in_loop[bid.index()] = true;
                if (loop_cnt < loop_blks.len) {
                    loop_blks[loop_cnt] = bid.index();
                    loop_cnt += 1;
                } else {
                    too_big = true;
                    break;
                }
            }
        }
        if (too_big or loop_cnt == 0) continue;

        // Require a unique external predecessor `pre -> hdr_bid` (no calls in loop; split non-jump
        // preheader edges when needed so rotated `branch_cmp(..., hdr)` loops are also optimized).
        var ext_preds: u32 = 0;
        var pre_i: usize = 0;
        var has_call = false;
        for (sched.block_order) |bid| {
            const bi = bid.index();
            const blk = &func.blocks.items[bi];
            if (in_loop[bi]) {
                if (blk.term == .jump_table) {
                    has_call = true;
                    break;
                }
                if (!blk.is_cold) {
                    for (blk.insts.items) |inst| {
                        if (inst.operands().is_call) {
                            has_call = true;
                            break;
                        }
                    }
                }
                if (has_call) break;
                continue;
            }
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(blk.term, &sbuf)) |s| {
                if (s.index() == hdr_i) {
                    ext_preds += 1;
                    pre_i = bi;
                }
            }
            if (blk.term == .jump_table) {
                const jt = blk.term.jump_table;
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                    if (s.index() == hdr_i) {
                        ext_preds += 1;
                        pre_i = bi;
                    }
                }
            }
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (blk.insts.items) |inst| {
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    if (tb.index() == hdr_i) {
                        ext_preds += 1;
                        pre_i = bi;
                    }
                }
            }
        }
        if (has_call or ext_preds != 1) continue;
        if (func.blocks.items[pre_i].term == .jump_table) continue;

        // Find candidate `(iv, base)` pairs (at most 4 per loop to preserve register pressure).
        const Pair = struct { iv: MachIR.VReg, base: MachIR.VReg, step_next: ?MachIR.VReg };
        var pairs: [4]Pair = undefined;
        var pair_cnt: usize = 0;

        for (loop_blks[0..loop_cnt]) |lbi| {
            const blk = &func.blocks.items[lbi];
            for (blk.insts.items, 0..) |inst, ii| {
                if (inst != .add_shl_imm or inst.add_shl_imm.shift != 1) continue;
                const t_ash = inst.add_shl_imm;
                if (t_ash.lhs != t_ash.rhs or t_ash.dst == t_ash.lhs) continue;
                const cand_iv = t_ash.lhs;
                if (ii + 1 >= blk.insts.items.len) continue;
                const nxt = blk.insts.items[ii + 1];
                if (nxt != .add_shl_imm or nxt.add_shl_imm.shift != 3 or nxt.add_shl_imm.rhs != t_ash.dst) continue;
                const cand_base = nxt.add_shl_imm.lhs;
                if (cand_base == cand_iv or cand_base == t_ash.dst) continue;

                // Dedup `(cand_iv, cand_base)`.
                var dup = false;
                for (pairs[0..pair_cnt]) |p| {
                    if (p.iv == cand_iv and p.base == cand_base) {
                        dup = true;
                        break;
                    }
                }
                if (dup) continue;

                // Verify `cand_base` is strictly loop-invariant and `cand_iv` is ONLY defined inside `L`
                // either directly by `cand_iv = add_imm/uadd_trap_imm(cand_iv, 1)` or indirectly by
                // `cand_iv = mov(cand_next)` (at most once per block) where `cand_next` is uniquely
                // defined in `hdr_i` before any def of `cand_iv` as `add_imm/uadd_trap_imm(cand_iv, 1)`.
                var base_mod = false;
                var direct_step_cnt: u32 = 0;
                var mov_step_cnt: u32 = 0;
                var cand_next: ?MachIR.VReg = null;
                var iv_bad_def = false;
                for (loop_blks[0..loop_cnt]) |cbi| {
                    var block_mov_defs: u32 = 0;
                    for (func.blocks.items[cbi].insts.items) |ci| {
                        if (ci == .mov and ci.mov.dst == ci.mov.src) continue;
                        for (ci.operands().defSlice()) |d| {
                            if (d == cand_base) base_mod = true;
                            if (d == cand_iv) {
                                const is_inc1 = (ci == .add_imm and ci.add_imm.dst == cand_iv and ci.add_imm.lhs == cand_iv and ci.add_imm.imm == 1) or
                                    (ci == .uadd_trap_imm and ci.uadd_trap_imm.dst == cand_iv and ci.uadd_trap_imm.lhs == cand_iv and ci.uadd_trap_imm.imm == 1);
                                if (is_inc1) {
                                    direct_step_cnt += 1;
                                } else if (ci == .mov and ci.mov.dst == cand_iv and ci.mov.src != cand_iv and ci.mov.src != cand_base) {
                                    if (cand_next) |cn| {
                                        if (cn != ci.mov.src) iv_bad_def = true;
                                    } else {
                                        cand_next = ci.mov.src;
                                    }
                                    mov_step_cnt += 1;
                                    block_mov_defs += 1;
                                    if (block_mov_defs > 1) iv_bad_def = true;
                                } else {
                                    iv_bad_def = true;
                                }
                            }
                        }
                    }
                }
                if (base_mod or iv_bad_def) continue;
                var step_next: ?MachIR.VReg = null;
                if (direct_step_cnt > 0 and mov_step_cnt == 0) {
                    step_next = null;
                } else if (mov_step_cnt > 0 and direct_step_cnt == 0) {
                    const cn = cand_next orelse continue;
                    // Verify `cn` has exactly one def in `L`, inside `hdr_i` before any def of `cand_iv`,
                    // and that def is `cn = add_imm(cand_iv, 1)` or `cn = uadd_trap_imm(cand_iv, 1)`.
                    var cn_defs: u32 = 0;
                    var cn_ok_in_hdr = false;
                    for (loop_blks[0..loop_cnt]) |cbi| {
                        var iv_seen_in_blk = false;
                        for (func.blocks.items[cbi].insts.items) |ci| {
                            if (ci == .mov and ci.mov.dst == ci.mov.src) continue;
                            for (ci.operands().defSlice()) |d| {
                                if (d == cn) {
                                    cn_defs += 1;
                                    const is_cn_inc1 = (ci == .add_imm and ci.add_imm.dst == cn and ci.add_imm.lhs == cand_iv and ci.add_imm.imm == 1) or
                                        (ci == .uadd_trap_imm and ci.uadd_trap_imm.dst == cn and ci.uadd_trap_imm.lhs == cand_iv and ci.uadd_trap_imm.imm == 1);
                                    if (cbi == hdr_i and !iv_seen_in_blk and is_cn_inc1) {
                                        cn_ok_in_hdr = true;
                                    }
                                }
                                if (d == cand_iv) iv_seen_in_blk = true;
                            }
                        }
                    }
                    if (cn_defs != 1 or !cn_ok_in_hdr) continue;
                    step_next = cn;
                } else {
                    continue;
                }
                if (pair_cnt < pairs.len) {
                    pairs[pair_cnt] = .{ .iv = cand_iv, .base = cand_base, .step_next = step_next };
                    pair_cnt += 1;
                }
            }
        }
        if (pair_cnt == 0) continue;

        var init_pre_i: ?usize = null;

        for (pairs[0..pair_cnt]) |pr| {
            // Compute `iv_clean`: blocks inside `L` reachable from `hdr` before any `iv` step.
            @memset(iv_clean, true);
            var changed = true;
            while (changed) {
                changed = false;
                for (loop_blks[0..loop_cnt]) |lbi| {
                    var mod = !iv_clean[lbi];
                    if (!mod) {
                        for (func.blocks.items[lbi].insts.items) |ci| {
                            if (ci == .mov and ci.mov.dst == ci.mov.src) continue;
                            for (ci.operands().defSlice()) |d| {
                                if (d == pr.iv) {
                                    mod = true;
                                    break;
                                }
                            }
                            if (mod) break;
                        }
                    }
                    if (mod) {
                        var sbuf: [2]MachIR.BlockId = undefined;
                        for (func.termSuccs(func.blocks.items[lbi].term, &sbuf)) |s| {
                            const si = s.index();
                            if (si < n and in_loop[si] and si != hdr_i and iv_clean[si]) {
                                iv_clean[si] = false;
                                changed = true;
                            }
                        }
                    }
                }
            }

            // For indirect `iv = mov(step_next)` steps, every block defining `iv` must be reached
            // with `iv_clean` true so each iteration executes at most one step (`k -> k + 1`).
            if (pr.step_next != null) {
                var clean_steps = true;
                for (loop_blks[0..loop_cnt]) |lbi| {
                    if (iv_clean[lbi]) continue;
                    for (func.blocks.items[lbi].insts.items) |ci| {
                        if (ci == .mov and ci.mov.dst == ci.mov.src) continue;
                        for (ci.operands().defSlice()) |d| {
                            if (d == pr.iv) {
                                clean_steps = false;
                                break;
                            }
                        }
                        if (!clean_steps) break;
                    }
                    if (!clean_steps) break;
                }
                if (!clean_steps) continue;
            }

            const pre_target: usize = if (init_pre_i) |pi| pi else blk_pre: {
                var target = pre_i;
                if (func.blocks.items[pre_i].term != .jump or func.blocks.items[pre_i].term.jump != hdr_bid) {
                    const new_pre = try func.newBlock(false);
                    func.blocks.items[new_pre.index()].term = .{ .jump = hdr_bid };
                    redirectEdge(func, @fromBackingInt(@as(u32, @intCast(pre_i))), hdr_bid, new_pre);
                    target = new_pre.index();
                }
                init_pre_i = target;
                break :blk_pre target;
            };

            // Allocate pointer IV `p_iv`, initialize in `pre_target`, rewrite `base + (iv*3)*8` -> `mov p_iv`,
            // and step `p_iv += 24` right after every `iv` step inside the loop.
            const t0 = func.newVReg();
            const p_iv = func.newVReg();
            try func.blocks.items[pre_target].insts.append(func.allocator, .{ .add_shl_imm = .{ .dst = t0, .lhs = pr.iv, .rhs = pr.iv, .shift = 1 } });
            try func.blocks.items[pre_target].insts.append(func.allocator, .{ .add_shl_imm = .{ .dst = p_iv, .lhs = pr.base, .rhs = t0, .shift = 3 } });

            for (loop_blks[0..loop_cnt]) |lbi| {
                const blk = &func.blocks.items[lbi];
                // Replace `t = add_shl_imm(iv, iv, 1); ptr = add_shl_imm(base, t, 3)` with `mov(ptr, p_iv)`
                // while `iv` is unmodified (and `p_iv` equals `base + iv * 24`).
                var iv_mod_here = !iv_clean[lbi];
                var ii: usize = 0;
                while (ii < blk.insts.items.len) : (ii += 1) {
                    const inst = blk.insts.items[ii];
                    if (!iv_mod_here and inst == .add_shl_imm and inst.add_shl_imm.shift == 1 and
                        inst.add_shl_imm.lhs == pr.iv and inst.add_shl_imm.rhs == pr.iv and
                        ii + 1 < blk.insts.items.len)
                    {
                        const nxt = blk.insts.items[ii + 1];
                        if (nxt == .add_shl_imm and nxt.add_shl_imm.shift == 3 and
                            nxt.add_shl_imm.lhs == pr.base and nxt.add_shl_imm.rhs == inst.add_shl_imm.dst)
                        {
                            blk.insts.items[ii + 1] = .{ .mov = .{ .dst = nxt.add_shl_imm.dst, .src = p_iv } };
                        }
                    }
                    const is_step = if (pr.step_next) |sn|
                        (inst == .mov and inst.mov.dst == pr.iv and inst.mov.src == sn)
                    else
                        ((inst == .add_imm and inst.add_imm.dst == pr.iv and inst.add_imm.lhs == pr.iv and inst.add_imm.imm == 1) or
                            (inst == .uadd_trap_imm and inst.uadd_trap_imm.dst == pr.iv and inst.uadd_trap_imm.lhs == pr.iv and inst.uadd_trap_imm.imm == 1));
                    if (is_step) {
                        try blk.insts.insert(func.allocator, ii + 1, .{ .add_imm = .{ .dst = p_iv, .lhs = p_iv, .imm = 24 } });
                        ii += 1;
                        iv_mod_here = true;
                    }
                }
            }
        }
    }
}

/// Liveness-based stack-slot coloring and dead-slot compaction.
///
/// Computes exact VReg-to-slot provenance, forward reachability (`def_in`/`def_out`),
/// and backward liveness (`use_in`/`use_out`) across the CFG (including trap edges
/// and jump tables) so local stack slots with disjoint lifetimes—such as large
/// aggregate temporaries in mutually exclusive switch arms or sequential stages—
/// share stack offsets, and unreferenced slots are reclaimed to zero bytes.
fn colorLocalStackSlots(allocator: Allocator, func: *MachIR.Func) Allocator.Error!void {
    const slots = func.stack_slots.items;
    const slot_count = slots.len;
    if (slot_count == 0 or func.blocks.items.len == 0) return;

    const block_count = func.blocks.items.len;
    const vc: usize = func.vreg_count;
    const words: usize = (slot_count + 63) / 64;

    // Verify all explicit stack-offset operands fall within recorded `stack_slots`.
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr) {
                if (func.stackSlotContaining(inst.stack_addr.slot_offset) == null) return;
            } else if (inst == .load_stack) {
                if (func.stackSlotContaining(inst.load_stack.slot_offset) == null) return;
            } else if (inst == .store_stack) {
                if (func.stackSlotContaining(inst.store_stack.slot_offset) == null) return;
            } else if (inst == .call_direct) {
                if (inst.call_direct.stack_args_word_count > 0 and func.stackSlotContaining(inst.call_direct.stack_args_slot_offset) == null) return;
            }
        }
        if (blk.term == .tail_call) {
            const tc = blk.term.tail_call;
            if (tc.copy_bytes > 0 and func.stackSlotContaining(tc.staging_slot_offset) == null) return;
        }
    }

    // 1. Monotone fixpoint: track VReg -> unique stack slot provenance (`-1` none, `>= 0` slot, `-2` multi).
    const vreg_slot = try allocator.alloc(i32, vc);
    defer allocator.free(vreg_slot);
    @memset(vreg_slot, -1);

    const pinned = try allocator.alloc(bool, slot_count);
    defer allocator.free(pinned);
    @memset(pinned, false);

    const JoinCtx = struct {
        vreg_slot: []i32,
        pinned: []bool,
        changed: bool = false,

        fn pinVReg(self: *@This(), vr: MachIR.VReg) void {
            if (vr == .none or vr.index() >= self.vreg_slot.len) return;
            const s = self.vreg_slot[vr.index()];
            if (s >= 0) self.pinned[@intCast(s)] = true;
        }

        fn join(self: *@This(), dst: MachIR.VReg, src_slot: i32) void {
            if (dst == .none or dst.index() >= self.vreg_slot.len or src_slot == -1) return;
            const cur = self.vreg_slot[dst.index()];
            if (cur == -1) {
                self.vreg_slot[dst.index()] = src_slot;
                self.changed = true;
            } else if (cur != src_slot) {
                if (cur >= 0) self.pinned[@intCast(cur)] = true;
                if (src_slot >= 0) self.pinned[@intCast(src_slot)] = true;
                if (cur != -2) {
                    self.vreg_slot[dst.index()] = -2;
                    self.changed = true;
                }
            }
        }

        fn slotOf(self: *const @This(), vr: MachIR.VReg) i32 {
            if (vr == .none or vr.index() >= self.vreg_slot.len) return -1;
            return self.vreg_slot[vr.index()];
        }
    };

    var jctx = JoinCtx{ .vreg_slot = vreg_slot, .pinned = pinned };
    while (true) {
        jctx.changed = false;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .stack_addr) {
                    const si: i32 = @intCast(func.stackSlotContaining(inst.stack_addr.slot_offset).?);
                    jctx.join(inst.stack_addr.dst, si);
                } else if (inst == .mov) {
                    jctx.join(inst.mov.dst, jctx.slotOf(inst.mov.src));
                } else if (inst == .add_imm) {
                    jctx.join(inst.add_imm.dst, jctx.slotOf(inst.add_imm.lhs));
                } else if (inst == .sub_imm) {
                    jctx.join(inst.sub_imm.dst, jctx.slotOf(inst.sub_imm.lhs));
                } else if (inst == .add_wrap) {
                    jctx.join(inst.add_wrap.dst, jctx.slotOf(inst.add_wrap.lhs));
                    jctx.join(inst.add_wrap.dst, jctx.slotOf(inst.add_wrap.rhs));
                } else if (inst == .sub_wrap) {
                    jctx.join(inst.sub_wrap.dst, jctx.slotOf(inst.sub_wrap.lhs));
                    jctx.join(inst.sub_wrap.dst, jctx.slotOf(inst.sub_wrap.rhs));
                } else if (inst == .select) {
                    jctx.join(inst.select.dst, jctx.slotOf(inst.select.true_val));
                    jctx.join(inst.select.dst, jctx.slotOf(inst.select.false_val));
                } else if (inst == .select_imm) {
                    jctx.join(inst.select_imm.dst, jctx.slotOf(inst.select_imm.true_val));
                    jctx.join(inst.select_imm.dst, jctx.slotOf(inst.select_imm.false_val));
                } else if (inst == .select_bit) {
                    jctx.join(inst.select_bit.dst, jctx.slotOf(inst.select_bit.on_set));
                    jctx.join(inst.select_bit.dst, jctx.slotOf(inst.select_bit.on_clear));
                }
            }
        }
        if (!jctx.changed) break;
    }

    // Any slot whose address escapes to memory, return value, indirect call, deferred call,
    // or any unrecognized address-transforming instruction is pinned (interferes with all slots).
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr or inst == .mov or inst == .add_imm or inst == .sub_imm or
                inst == .add_wrap or inst == .sub_wrap or inst == .select or inst == .select_imm or
                inst == .select_bit or inst == .load_mem or inst == .vload128 or inst == .load64 or
                inst == .load_stack or inst == .mem_copy or inst == .call_direct or
                inst == .call_rc_helper or inst == .call_runtime_symbol or inst == .cmp or
                inst == .cmp_imm or inst == .cmp_trap)
            {
                continue;
            } else if (inst == .load_mem_idx) {
                jctx.pinVReg(inst.load_mem_idx.index);
            } else if (inst == .store_mem) {
                jctx.pinVReg(inst.store_mem.value);
            } else if (inst == .vstore128) {
                jctx.pinVReg(inst.vstore128.value);
            } else if (inst == .store64) {
                jctx.pinVReg(inst.store64.value);
            } else if (inst == .store_stack) {
                jctx.pinVReg(inst.store_stack.value);
            } else if (inst == .store_mem_idx) {
                jctx.pinVReg(inst.store_mem_idx.index);
                jctx.pinVReg(inst.store_mem_idx.value);
            } else if (inst == .call_builtin) {
                const cb = inst.call_builtin;
                if (cb.builtin_fn == .native_callable_defer) {
                    for (cb.args[0..cb.arg_count]) |a| jctx.pinVReg(a);
                }
            } else {
                const ops = inst.operands();
                for (ops.useSlice()) |u| jctx.pinVReg(u);
            }
        }
        if (blk.term == .ret) {
            const r = blk.term.ret;
            for (r.values[0..r.count]) |u| jctx.pinVReg(u);
        } else if (blk.term == .tail_call) {
            const tc = blk.term.tail_call;
            for (tc.args[0..tc.arg_count]) |u| jctx.pinVReg(u);
        }
    }

    const setBit = struct {
        inline fn f(bits: []u64, idx: usize) void {
            bits[idx >> 6] |= @as(u64, 1) << @as(u6, @intCast(idx & 63));
        }
    }.f;
    const hasBit = struct {
        inline fn f(bits: []const u64, idx: usize) bool {
            return (bits[idx >> 6] & (@as(u64, 1) << @as(u6, @intCast(idx & 63)))) != 0;
        }
    }.f;

    // 2. Per-block `def_gen` (any touch/def) and `use_gen` (any read/pointer-use).
    const def_gen = try allocator.alloc(u64, block_count * words);
    defer allocator.free(def_gen);
    @memset(def_gen, 0);

    const use_gen = try allocator.alloc(u64, block_count * words);
    defer allocator.free(use_gen);
    @memset(use_gen, 0);

    const referenced = try allocator.alloc(bool, slot_count);
    defer allocator.free(referenced);
    @memset(referenced, false);

    for (func.blocks.items, 0..) |blk, bi| {
        const dg = def_gen[bi * words .. (bi + 1) * words];
        const ug = use_gen[bi * words .. (bi + 1) * words];
        for (blk.insts.items) |inst| {
            if (inst == .stack_addr) {
                const si = func.stackSlotContaining(inst.stack_addr.slot_offset).?;
                setBit(dg, si);
                referenced[si] = true;
            } else if (inst == .store_stack) {
                const si = func.stackSlotContaining(inst.store_stack.slot_offset).?;
                setBit(dg, si);
                referenced[si] = true;
            } else if (inst == .load_stack) {
                const si = func.stackSlotContaining(inst.load_stack.slot_offset).?;
                setBit(dg, si);
                setBit(ug, si);
                referenced[si] = true;
            } else if (inst == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                const si = func.stackSlotContaining(inst.call_direct.stack_args_slot_offset).?;
                setBit(dg, si);
                setBit(ug, si);
                referenced[si] = true;
            }
            const ops = inst.operands();
            for (ops.useSlice()) |u| {
                const s = jctx.slotOf(u);
                if (s >= 0) {
                    const si: usize = @intCast(s);
                    setBit(dg, si);
                    setBit(ug, si);
                    referenced[si] = true;
                }
            }
            for (ops.defSlice()) |d| {
                const s = jctx.slotOf(d);
                if (s >= 0) {
                    const si: usize = @intCast(s);
                    setBit(dg, si);
                    referenced[si] = true;
                }
            }
        }
        if (blk.term == .tail_call) {
            const tc = blk.term.tail_call;
            if (tc.copy_bytes > 0) {
                const si = func.stackSlotContaining(tc.staging_slot_offset).?;
                setBit(dg, si);
                setBit(ug, si);
                referenced[si] = true;
            }
        }
        const tuses = blk.term.uses();
        for (tuses[0..blk.term.useCount()]) |u| {
            const s = jctx.slotOf(u);
            if (s >= 0) {
                const si: usize = @intCast(s);
                setBit(dg, si);
                setBit(ug, si);
                referenced[si] = true;
            }
        }
    }

    // 3. Forward `def_in`/`def_out` and backward `use_in`/`use_out` bitset dataflow.
    const def_in = try allocator.alloc(u64, block_count * words);
    defer allocator.free(def_in);
    @memset(def_in, 0);
    const def_out = try allocator.alloc(u64, block_count * words);
    defer allocator.free(def_out);
    @memset(def_out, 0);

    while (true) {
        var changed = false;
        for (func.blocks.items, 0..) |blk, bi| {
            const di = def_in[bi * words .. (bi + 1) * words];
            const dg = def_gen[bi * words .. (bi + 1) * words];
            const do = def_out[bi * words .. (bi + 1) * words];
            var out_changed = false;
            for (0..words) |w| {
                const nv = di[w] | dg[w];
                if (nv != do[w]) {
                    do[w] = nv;
                    out_changed = true;
                }
            }
            if (!out_changed) continue;
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(blk.term, &sbuf)) |succ| {
                const sdi = def_in[succ.index() * words .. (succ.index() + 1) * words];
                for (0..words) |w| {
                    const nv = sdi[w] | do[w];
                    if (nv != sdi[w]) {
                        sdi[w] = nv;
                        changed = true;
                    }
                }
            }
            var tbuf: [2]MachIR.BlockId = undefined;
            for (blk.insts.items) |inst| {
                for (inst.trapBlocks(&tbuf)) |tb| {
                    const sdi = def_in[tb.index() * words .. (tb.index() + 1) * words];
                    for (0..words) |w| {
                        const nv = sdi[w] | do[w];
                        if (nv != sdi[w]) {
                            sdi[w] = nv;
                            changed = true;
                        }
                    }
                }
            }
        }
        if (!changed) break;
    }

    const use_in = try allocator.alloc(u64, block_count * words);
    defer allocator.free(use_in);
    @memset(use_in, 0);
    const use_out = try allocator.alloc(u64, block_count * words);
    defer allocator.free(use_out);
    @memset(use_out, 0);

    while (true) {
        var changed = false;
        var bi: usize = block_count;
        while (bi > 0) {
            bi -= 1;
            const blk = func.blocks.items[bi];
            const uo = use_out[bi * words .. (bi + 1) * words];
            const ug = use_gen[bi * words .. (bi + 1) * words];
            const ui = use_in[bi * words .. (bi + 1) * words];
            var sbuf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(blk.term, &sbuf)) |succ| {
                const sui = use_in[succ.index() * words .. (succ.index() + 1) * words];
                for (0..words) |w| uo[w] |= sui[w];
            }
            var tbuf: [2]MachIR.BlockId = undefined;
            for (blk.insts.items) |inst| {
                for (inst.trapBlocks(&tbuf)) |tb| {
                    const sui = use_in[tb.index() * words .. (tb.index() + 1) * words];
                    for (0..words) |w| uo[w] |= sui[w];
                }
            }
            for (0..words) |w| {
                const nv = uo[w] | ug[w];
                if (nv != ui[w]) {
                    ui[w] = nv;
                    changed = true;
                }
            }
        }
        if (!changed) break;
    }

    // 4. Build symmetric slot interference graph using per-block exact [start, end] intervals.
    const interf = try allocator.alloc(u64, slot_count * words);
    defer allocator.free(interf);
    @memset(interf, 0);

    const first_touch = try allocator.alloc(u32, slot_count);
    defer allocator.free(first_touch);
    const last_touch = try allocator.alloc(u32, slot_count);
    defer allocator.free(last_touch);
    const touched_list = try allocator.alloc(u32, slot_count);
    defer allocator.free(touched_list);
    const whole_live = try allocator.alloc(u64, words);
    defer allocator.free(whole_live);
    const whole_list = try allocator.alloc(u32, slot_count);
    defer allocator.free(whole_list);

    const no_touch: u32 = std.math.maxInt(u32);
    @memset(first_touch, no_touch);

    for (func.blocks.items, 0..) |blk, bi| {
        const di = def_in[bi * words .. (bi + 1) * words];
        const uo = use_out[bi * words .. (bi + 1) * words];
        const n_insts: u32 = @intCast(blk.insts.items.len);

        var touched_len: usize = 0;
        const recordTouch = struct {
            inline fn f(
                si: usize,
                pos: u32,
                ft: []u32,
                lt: []u32,
                list: []u32,
                len: *usize,
            ) void {
                if (ft[si] == no_touch) {
                    ft[si] = pos;
                    lt[si] = pos;
                    list[len.*] = @intCast(si);
                    len.* += 1;
                } else {
                    lt[si] = pos;
                }
            }
        }.f;

        for (blk.insts.items, 0..) |inst, ii| {
            const pos: u32 = @intCast(ii);
            if (inst == .stack_addr) {
                recordTouch(func.stackSlotContaining(inst.stack_addr.slot_offset).?, pos, first_touch, last_touch, touched_list, &touched_len);
            } else if (inst == .store_stack) {
                recordTouch(func.stackSlotContaining(inst.store_stack.slot_offset).?, pos, first_touch, last_touch, touched_list, &touched_len);
            } else if (inst == .load_stack) {
                recordTouch(func.stackSlotContaining(inst.load_stack.slot_offset).?, pos, first_touch, last_touch, touched_list, &touched_len);
            } else if (inst == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                recordTouch(func.stackSlotContaining(inst.call_direct.stack_args_slot_offset).?, pos, first_touch, last_touch, touched_list, &touched_len);
            }
            const ops = inst.operands();
            for (ops.useSlice()) |u| {
                const s = jctx.slotOf(u);
                if (s >= 0) recordTouch(@intCast(s), pos, first_touch, last_touch, touched_list, &touched_len);
            }
            for (ops.defSlice()) |d| {
                const s = jctx.slotOf(d);
                if (s >= 0) recordTouch(@intCast(s), pos, first_touch, last_touch, touched_list, &touched_len);
            }
        }
        if (blk.term == .tail_call and blk.term.tail_call.copy_bytes > 0) {
            recordTouch(func.stackSlotContaining(blk.term.tail_call.staging_slot_offset).?, n_insts, first_touch, last_touch, touched_list, &touched_len);
        }
        const tuses = blk.term.uses();
        for (tuses[0..blk.term.useCount()]) |u| {
            const s = jctx.slotOf(u);
            if (s >= 0) recordTouch(@intCast(s), n_insts, first_touch, last_touch, touched_list, &touched_len);
        }

        // Extend each touched slot's interval to block entry/exit if in `def_in` / `use_out`.
        for (touched_list[0..touched_len]) |si_u32| {
            const si: usize = si_u32;
            if (hasBit(di, si)) first_touch[si] = 0;
            if (hasBit(uo, si)) last_touch[si] = n_insts;
        }

        // Slots live across the entire block (`def_in & use_out`).
        var whole_len: usize = 0;
        for (0..words) |w| {
            const mask = di[w] & uo[w];
            whole_live[w] = mask;
            var rem = mask;
            while (rem != 0) {
                const bit: usize = @ctz(rem);
                whole_list[whole_len] = @intCast(w * 64 + bit);
                whole_len += 1;
                rem &= rem - 1;
            }
        }

        // Pairwise interference among `whole_live`.
        for (whole_list[0..whole_len]) |a_u32| {
            const row = interf[@as(usize, a_u32) * words .. (@as(usize, a_u32) + 1) * words];
            for (0..words) |w| row[w] |= whole_live[w];
        }

        // Interference between each touched slot and `whole_live`, plus pairwise among touched slots.
        for (touched_list[0..touched_len], 0..) |a_u32, idx_a| {
            const a: usize = a_u32;
            const sa = first_touch[a];
            const ea = last_touch[a];
            const row_a = interf[a * words .. (a + 1) * words];
            for (0..words) |w| row_a[w] |= whole_live[w];
            for (whole_list[0..whole_len]) |b_u32| {
                setBit(interf[@as(usize, b_u32) * words .. (@as(usize, b_u32) + 1) * words], a);
            }
            for (touched_list[idx_a + 1 .. touched_len]) |b_u32| {
                const b: usize = b_u32;
                if (sa <= last_touch[b] and first_touch[b] <= ea) {
                    setBit(row_a, b);
                    setBit(interf[b * words .. (b + 1) * words], a);
                }
            }
        }

        // Reset touched markers for next block.
        for (touched_list[0..touched_len]) |si_u32| first_touch[si_u32] = no_touch;
    }

    // Pinned slots interfere with every other referenced slot.
    for (0..slot_count) |si| {
        if (!pinned[si] or !referenced[si]) continue;
        const row_s = interf[si * words .. (si + 1) * words];
        for (0..slot_count) |sj| {
            if (!referenced[sj] or sj == si) continue;
            setBit(row_s, sj);
            setBit(interf[sj * words .. (sj + 1) * words], si);
        }
    }

    // 5. Greedy first-fit stack-offset assignment sorted by slot size descending.
    const order = try allocator.alloc(u32, slot_count);
    defer allocator.free(order);
    var order_len: usize = 0;
    for (0..slot_count) |si| {
        if (referenced[si]) {
            order[order_len] = @intCast(si);
            order_len += 1;
        }
    }

    const SortCtx = struct {
        slots: []const MachIR.StackSlotMeta,
        fn lessThan(ctx: @This(), a: u32, b: u32) bool {
            const sa = ctx.slots[a];
            const sb = ctx.slots[b];
            if (sa.size != sb.size) return sa.size > sb.size;
            if (sa.align_bytes != sb.align_bytes) return sa.align_bytes > sb.align_bytes;
            return sa.offset < sb.offset;
        }
    };
    std.mem.sort(u32, order[0..order_len], SortCtx{ .slots = slots }, SortCtx.lessThan);

    const new_offset = try allocator.alloc(u32, slot_count);
    defer allocator.free(new_offset);
    @memset(new_offset, 0);
    const placed = try allocator.alloc(bool, slot_count);
    defer allocator.free(placed);
    @memset(placed, false);

    var max_end: u32 = 0;
    for (order[0..order_len]) |si_u32| {
        const si: usize = si_u32;
        const meta = slots[si];
        const align_b: u32 = @max(meta.align_bytes, 1);
        const row = interf[si * words .. (si + 1) * words];

        var cand: u32 = 0;
        while (true) {
            cand = (cand + align_b - 1) & ~(align_b - 1);
            const a0 = cand;
            const a1 = cand + meta.size;
            var bumped = false;
            for (0..words) |w| {
                var rem = row[w];
                while (rem != 0) {
                    const bit: usize = @ctz(rem);
                    const sj = w * 64 + bit;
                    rem &= rem - 1;
                    if (sj == si or !placed[sj]) continue;
                    const b0 = new_offset[sj];
                    const b1 = b0 + slots[sj].size;
                    if (a0 < b1 and b0 < a1) {
                        cand = b1;
                        bumped = true;
                        break;
                    }
                }
                if (bumped) break;
            }
            if (!bumped) break;
        }
        new_offset[si] = cand;
        placed[si] = true;
        max_end = @max(max_end, cand + meta.size);
    }

    if (std.debug.runtime_safety) {
        for (order[0..order_len]) |si_u32| {
            const si: usize = si_u32;
            const align_b: u32 = @max(slots[si].align_bytes, 1);
            std.debug.assert(new_offset[si] % align_b == 0);
            std.debug.assert(new_offset[si] + slots[si].size <= max_end);
            const row = interf[si * words .. (si + 1) * words];
            for (order[0..order_len]) |sj_u32| {
                const sj: usize = sj_u32;
                if (sj <= si) continue;
                if (hasBit(row, sj)) {
                    const a0 = new_offset[si];
                    const a1 = a0 + slots[si].size;
                    const b0 = new_offset[sj];
                    const b1 = b0 + slots[sj].size;
                    std.debug.assert(a1 <= b0 or b1 <= a0);
                }
            }
        }
    }

    // 6. Rewrite all stack-slot offsets and update `local_stack_bytes`.
    for (func.blocks.items) |*blk| {
        for (blk.insts.items) |*inst| {
            if (inst.* == .stack_addr) {
                const i = &inst.stack_addr;
                const si = func.stackSlotContaining(i.slot_offset).?;
                i.slot_offset = new_offset[si] + (i.slot_offset - slots[si].offset);
            } else if (inst.* == .load_stack) {
                const i = &inst.load_stack;
                const si = func.stackSlotContaining(i.slot_offset).?;
                i.slot_offset = new_offset[si] + (i.slot_offset - slots[si].offset);
            } else if (inst.* == .store_stack) {
                const i = &inst.store_stack;
                const si = func.stackSlotContaining(i.slot_offset).?;
                i.slot_offset = new_offset[si] + (i.slot_offset - slots[si].offset);
            } else if (inst.* == .call_direct and inst.call_direct.stack_args_word_count > 0) {
                const i = &inst.call_direct;
                const si = func.stackSlotContaining(i.stack_args_slot_offset).?;
                i.stack_args_slot_offset = new_offset[si] + (i.stack_args_slot_offset - slots[si].offset);
            }
        }
        if (blk.term == .tail_call and blk.term.tail_call.copy_bytes > 0) {
            const tc = &blk.term.tail_call;
            const si = func.stackSlotContaining(tc.staging_slot_offset).?;
            tc.staging_slot_offset = new_offset[si] + (tc.staging_slot_offset - slots[si].offset);
        }
    }

    func.local_stack_bytes = max_end;
    func.stack_slots.clearRetainingCapacity();
}

test "colorLocalStackSlots shares disjoint switch-arm slots and separates interfering slots" {
    const alloc = std.testing.allocator;
    var func = MachIR.Func.init(alloc, .roc_internal);
    defer func.deinit();

    const p_cond = func.newVReg();
    const p_val = func.newVReg();
    try func.params.append(alloc, p_cond);
    try func.params.append(alloc, p_val);

    // 3 large slots (704 bytes each): s_live stays live across the branch;
    // s_arm1 and s_arm2 are used only in mutually exclusive arms; s_dead is unreferenced.
    const s_live = try func.allocStackSlot(704, 16);
    const s_arm1 = try func.allocStackSlot(704, 16);
    const s_arm2 = try func.allocStackSlot(704, 16);
    _ = try func.allocStackSlot(704, 16); // s_dead
    try std.testing.expectEqual(@as(u32, 704 * 4), func.local_stack_bytes);

    const b_entry = try func.newBlock(false);
    const b_arm1 = try func.newBlock(false);
    const b_arm2 = try func.newBlock(false);
    const b_merge = try func.newBlock(false);

    try func.appendInst(b_entry, .{ .store_stack = .{ .slot_offset = s_live, .value = p_val, .kind = .u64 } });
    func.setTerm(b_entry, .{ .branch_nz = .{ .cond = p_cond, .if_nonzero = b_arm1, .if_zero = b_arm2 } });

    const a1 = func.newVReg();
    const r1 = func.newVReg();
    try func.appendInst(b_arm1, .{ .stack_addr = .{ .dst = a1, .slot_offset = s_arm1 } });
    try func.appendInst(b_arm1, .{ .store_mem = .{ .base = a1, .offset_bytes = 0, .value = p_val, .kind = .u64 } });
    try func.appendInst(b_arm1, .{ .load_mem = .{ .dst = r1, .base = a1, .offset_bytes = 0, .kind = .u64 } });
    func.setTerm(b_arm1, .{ .jump = b_merge });

    const a2 = func.newVReg();
    const r2 = func.newVReg();
    try func.appendInst(b_arm2, .{ .stack_addr = .{ .dst = a2, .slot_offset = s_arm2 } });
    try func.appendInst(b_arm2, .{ .store_mem = .{ .base = a2, .offset_bytes = 0, .value = p_val, .kind = .u64 } });
    try func.appendInst(b_arm2, .{ .load_mem = .{ .dst = r2, .base = a2, .offset_bytes = 0, .kind = .u64 } });
    func.setTerm(b_arm2, .{ .jump = b_merge });

    const out = func.newVReg();
    try func.appendInst(b_merge, .{ .load_stack = .{ .dst = out, .slot_offset = s_live, .kind = .u64 } });
    func.setTerm(b_merge, .{ .ret = .{ .values = .{ out, .none, .none }, .count = 1 } });

    try colorLocalStackSlots(alloc, &func);

    // s_dead reclaimed, s_arm1 & s_arm2 share one 704B slot, s_live gets the other -> 1408B total.
    try std.testing.expectEqual(@as(u32, 704 * 2), func.local_stack_bytes);
    const arm1_off = func.blocks.items[b_arm1.index()].insts.items[0].stack_addr.slot_offset;
    const arm2_off = func.blocks.items[b_arm2.index()].insts.items[0].stack_addr.slot_offset;
    const live_off = func.blocks.items[b_merge.index()].insts.items[0].load_stack.slot_offset;
    try std.testing.expectEqual(arm1_off, arm2_off);
    try std.testing.expect(arm1_off != live_off);
}

test "colorLocalStackSlots terminates and pins slots when one VReg joins two different slots" {
    const alloc = std.testing.allocator;
    var func = MachIR.Func.init(alloc, .c_abi);
    defer func.deinit();

    const p_cond = func.newVReg();
    const p_val = func.newVReg();
    try func.params.append(alloc, p_cond);
    try func.params.append(alloc, p_val);

    const s1 = try func.allocStackSlot(128, 16);
    const s2 = try func.allocStackSlot(128, 16);

    const b_entry = try func.newBlock(false);
    const b_arm1 = try func.newBlock(false);
    const b_arm2 = try func.newBlock(false);
    const b_merge = try func.newBlock(false);

    const join_ptr = func.newVReg();
    func.setTerm(b_entry, .{ .branch_nz = .{ .cond = p_cond, .if_nonzero = b_arm1, .if_zero = b_arm2 } });

    try func.appendInst(b_arm1, .{ .stack_addr = .{ .dst = join_ptr, .slot_offset = s1 } });
    try func.appendInst(b_arm1, .{ .store_mem = .{ .base = join_ptr, .offset_bytes = 0, .value = p_val, .kind = .u64 } });
    func.setTerm(b_arm1, .{ .jump = b_merge });

    try func.appendInst(b_arm2, .{ .stack_addr = .{ .dst = join_ptr, .slot_offset = s2 } });
    try func.appendInst(b_arm2, .{ .store_mem = .{ .base = join_ptr, .offset_bytes = 0, .value = p_val, .kind = .u64 } });
    func.setTerm(b_arm2, .{ .jump = b_merge });

    const out = func.newVReg();
    try func.appendInst(b_merge, .{ .load_mem = .{ .dst = out, .base = join_ptr, .offset_bytes = 0, .kind = .u64 } });
    func.setTerm(b_merge, .{ .ret = .{ .values = .{ out, .none, .none }, .count = 1 } });

    try colorLocalStackSlots(alloc, &func);

    // Both slots must remain pinned and disjoint (256B total).
    try std.testing.expectEqual(@as(u32, 256), func.local_stack_bytes);
    const off1 = func.blocks.items[b_arm1.index()].insts.items[0].stack_addr.slot_offset;
    const off2 = func.blocks.items[b_arm2.index()].insts.items[0].stack_addr.slot_offset;
    try std.testing.expect(off1 != off2);
}
