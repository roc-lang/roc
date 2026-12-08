//! Independent register-allocation certifier (modeled on
//! `src/lir/arc_certify.zig`).
//!
//! Independently verifies every invariant of a dual-class (GPR + FPR + Vec128)
//! multi-segment `RegAlloc.Plan` against the formal ISA metadata in `InternalAbi.zig`:
//!   1. Every physical GPR lies in `abi.allocatable_mask & ~reserved_gpr_mask` and
//!      never collides with `abi.scratch_mask`, `fp_reg`, or `sp_reg`.
//!   2. Every physical FPR/Vec128 lies in `abi.fp_allocatable_mask` and never collides
//!      with `abi.fp_scratch_mask`, and every VReg receives a register matching its
//!      `RegClass` (or a valid spill slot).
//!   3. Every VReg referenced by any parameter, reachable instruction, or terminator
//!      is assigned a legal location and its live segments cover that exact program point.
//!   4. No two VRegs with overlapping live segments share the same physical GPR,
//!      physical FPR/Vec128, or spill slot.
//!   5. No VReg whose live segments span a call site is assigned a clobbered
//!      caller-saved GPR or FPR (or any Vec128 register across any call).
//!   6. Every assigned callee-saved GPR/FPR is recorded in `callee_saved_used_mask`
//!      / `fp_callee_saved_used_mask`.

const std = @import("std");
const MachIR = @import("MachIR.zig");
const InternalAbi = @import("InternalAbi.zig");
const RegAlloc = @import("RegAlloc.zig");

/// Failure modes reported when a `RegAlloc.Plan` violates a register-allocation invariant.
pub const CertifyError = error{
    UnassignedVReg,
    IllegalPhysicalReg,
    CalleeSavedNotRecorded,
    CallerSavedAcrossCall,
    OverlappingLocationConflict,
};

/// Independently verify all register-allocation, call-clobber, and non-overlap invariants.
pub fn certify(
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    plan: *const RegAlloc.Plan,
) CertifyError!void {
    return certifyWithOptions(isa, func, null, plan, 0);
}

fn locationsConflict(a: RegAlloc.Location, b: RegAlloc.Location) bool {
    if (std.meta.eql(a, b)) return true;
    return switch (a) {
        .freg => |ra| switch (b) {
            .vreg => |rb| ra == rb,
            .unassigned, .reg, .freg, .spill, .vspill => false,
        },
        .vreg => |ra| switch (b) {
            .freg => |rb| ra == rb,
            .unassigned, .reg, .vreg, .spill, .vspill => false,
        },
        .unassigned, .reg, .spill, .vspill => false,
    };
}

fn segmentsContainPoint(segs: []const RegAlloc.LiveSeg, point: u32) bool {
    for (segs) |s| {
        if (s.start <= point and point <= s.end) return true;
        if (s.start > point) return false;
    }
    return false;
}

/// Independently verify all register-allocation invariants over reachable blocks,
/// additionally checking that no VReg is assigned to any physical GPR in `reserved_gpr_mask`.
pub fn certifyWithOptions(
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: ?[]const MachIR.BlockId,
    plan: *const RegAlloc.Plan,
    reserved_gpr_mask: u32,
) CertifyError!void {
    const abi = InternalAbi.abiSpec(isa, func.calling_conv);
    const effective_allocatable_mask: u32 = abi.allocatable_mask & ~reserved_gpr_mask;

    // 1. Check every referenced VReg in parameters and reachable blocks is assigned
    //    a legal location, and when `block_order` is provided verify exact point coverage.
    for (func.params.items) |p| {
        if (plan.locationOf(p) == .unassigned) return error.UnassignedVReg;
        if (!segmentsContainPoint(plan.segmentsOf(p), 0)) return error.UnassignedVReg;
    }

    const checkBlock = struct {
        fn run(blk: *const MachIR.Block, p: *const RegAlloc.Plan, inst_pos_opt: ?u32) CertifyError!void {
            var cur_pos = inst_pos_opt;
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                for (ops.useSlice()) |u| {
                    if (p.locationOf(u) == .unassigned) return error.UnassignedVReg;
                    if (cur_pos) |pt| {
                        if (!segmentsContainPoint(p.segmentsOf(u), pt)) return error.UnassignedVReg;
                    }
                }
                for (ops.defSlice()) |d| {
                    if (p.locationOf(d) == .unassigned) return error.UnassignedVReg;
                    if (cur_pos) |pt| {
                        const def_pt = if (ops.early_clobber_defs) pt else pt + 1;
                        if (!segmentsContainPoint(p.segmentsOf(d), def_pt)) return error.UnassignedVReg;
                    }
                    if (ops.early_clobber_defs) {
                        const dl = p.locationOf(d);
                        for (ops.useSlice()) |u| {
                            if (locationsConflict(dl, p.locationOf(u))) return error.OverlappingLocationConflict;
                        }
                    }
                }
                if (cur_pos) |pt| cur_pos = pt + 2;
            }
            const t_uses = blk.term.uses();
            for (0..blk.term.useCount()) |k| {
                if (p.locationOf(t_uses[k]) == .unassigned) return error.UnassignedVReg;
                if (cur_pos) |pt| {
                    if (!segmentsContainPoint(p.segmentsOf(t_uses[k]), pt)) return error.UnassignedVReg;
                }
            }
        }
    }.run;

    if (block_order) |order| {
        var pos: u32 = 1;
        for (order) |bid| {
            const blk = &func.blocks.items[bid.index()];
            pos += 1; // dedicated block-entry tick
            try checkBlock(blk, plan, pos);
            pos += @as(u32, @intCast(blk.insts.items.len)) * 2 + 2;
        }
    } else {
        for (func.blocks.items) |*blk| {
            try checkBlock(blk, plan, null);
        }
    }

    // 2. Check register class match, legality, callee-saved recording, and call-clobber safety.
    for (plan.intervals, 0..) |iv, vi| {
        const segs = plan.segments[iv.seg_start..][0..iv.seg_len];
        switch (plan.locations[vi]) {
            .unassigned => continue,
            .reg => |r| {
                if (iv.reg_class != .gpr) return error.IllegalPhysicalReg;
                if (r >= abi.num_gprs) return error.IllegalPhysicalReg;
                const bit = @as(u32, 1) << @intCast(r);
                if ((effective_allocatable_mask & bit) == 0) return error.IllegalPhysicalReg;
                if ((abi.scratch_mask & bit) != 0) return error.IllegalPhysicalReg;
                if (r == abi.sp_reg or r == abi.fp_reg) return error.IllegalPhysicalReg;
                if ((abi.callee_saved_mask & bit) != 0 and (plan.callee_saved_used_mask & bit) == 0) {
                    return error.CalleeSavedNotRecorded;
                }
                if (segs.len > 0) {
                    for (plan.call_sites) |cs| {
                        if (cs.pos <= iv.start or cs.pos >= iv.end) continue;
                        if ((cs.clobber_mask & bit) != 0 and RegAlloc.segmentsCrossPoint(segs, cs.pos)) {
                            return error.CallerSavedAcrossCall;
                        }
                    }
                }
            },
            .freg => |r| {
                if (iv.reg_class != .fpr) return error.IllegalPhysicalReg;
                if (r >= abi.num_fprs) return error.IllegalPhysicalReg;
                const bit = @as(u32, 1) << @intCast(r);
                if ((abi.fp_allocatable_mask & bit) == 0) return error.IllegalPhysicalReg;
                if ((abi.fp_scratch_mask & bit) != 0) return error.IllegalPhysicalReg;
                if ((abi.fp_callee_saved_mask & bit) != 0 and (plan.fp_callee_saved_used_mask & bit) == 0) {
                    return error.CalleeSavedNotRecorded;
                }
                if (segs.len > 0) {
                    for (plan.call_sites) |cs| {
                        if (cs.pos <= iv.start or cs.pos >= iv.end) continue;
                        if ((cs.fp_clobber_mask & bit) != 0 and RegAlloc.segmentsCrossPoint(segs, cs.pos)) {
                            return error.CallerSavedAcrossCall;
                        }
                    }
                }
            },
            .vreg => |r| {
                if (iv.reg_class != .vec128) return error.IllegalPhysicalReg;
                if (r >= abi.num_fprs) return error.IllegalPhysicalReg;
                const bit = @as(u32, 1) << @intCast(r);
                if ((abi.fp_allocatable_mask & bit) == 0) return error.IllegalPhysicalReg;
                if ((abi.fp_scratch_mask & bit) != 0) return error.IllegalPhysicalReg;
                if ((abi.fp_callee_saved_mask & bit) != 0 and (plan.fp_callee_saved_used_mask & bit) == 0) {
                    return error.CalleeSavedNotRecorded;
                }
                if (segs.len > 0) {
                    for (plan.call_sites) |cs| {
                        if (cs.pos <= iv.start or cs.pos >= iv.end) continue;
                        if (RegAlloc.segmentsCrossPoint(segs, cs.pos)) {
                            return error.CallerSavedAcrossCall;
                        }
                    }
                }
            },
            .spill => |slot| {
                if (iv.reg_class == .vec128) return error.IllegalPhysicalReg;
                if (slot >= plan.spill_slot_count) return error.IllegalPhysicalReg;
            },
            .vspill => |slot| {
                if (iv.reg_class != .vec128) return error.IllegalPhysicalReg;
                if (slot >= plan.vec_spill_slot_count) return error.IllegalPhysicalReg;
            },
        }
    }

    // 3. Check exact pairwise segment non-overlap of VRegs sharing a register or spill slot.
    for (plan.intervals, 0..) |a, i| {
        const loc_a = plan.locations[i];
        if (loc_a == .unassigned or a.seg_len == 0) continue;
        const segs_a = plan.segments[a.seg_start..][0..a.seg_len];
        for (plan.intervals[i + 1 ..], i + 1..) |b, j| {
            const loc_b = plan.locations[j];
            if (!locationsConflict(loc_a, loc_b) or b.seg_len == 0) continue;
            if (a.start > b.end or b.start > a.end) continue;
            const segs_b = plan.segments[b.seg_start..][0..b.seg_len];
            if (RegAlloc.segmentsOverlap(segs_a, segs_b)) {
                return error.OverlappingLocationConflict;
            }
        }
    }
}
