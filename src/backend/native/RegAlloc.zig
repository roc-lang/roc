//! Deterministic loop-weighted priority register allocator over `MachIR` VRegs
//! with exact multi-segment live ranges, weighted move/phi coalescing,
//! rematerialization of cheap pure definitions, call-free loop live-range
//! splitting, and full bottom-up GPR + FPR + RC-helper IPRA.
//!
//! Properties:
//! - Consumes exact GPR & FPR register-file/ABI metadata from `InternalAbi.zig`
//!   (generated from formal ISA specs via exhaustive `switch (isa)`).
//! - Exact backward dataflow liveness fixpoint over CFG producing exact
//!   multi-segment live ranges (eliminating false interference across live-range holes).
//! - Weights spill priority by natural loop nesting depth (`10^depth` from
//!   `Schedule.Layout`) so inner-loop values always take priority over cold
//!   values and rematerializable constants/addresses.
//! - Supports full bottom-up GPR + FPR + RC-helper IPRA callee clobber masks
//!   and explicit `reserved_gpr_mask` (e.g. preserving `roc_ops` in `X20`/`R12`).
//! - 100% deterministic tie-breaking by `(is_remat, -spill_weight, live_len, vreg_id)`.

const std = @import("std");
const MachIR = @import("MachIR.zig");
const MachOpt = @import("MachOpt.zig");
const InternalAbi = @import("InternalAbi.zig");
const Schedule = @import("Schedule.zig");
const Allocator = std.mem.Allocator;

/// Assigned physical storage location for one virtual register.
pub const Location = union(enum) {
    unassigned,
    /// Physical general-purpose register number.
    reg: u8,
    /// Physical floating-point register number.
    freg: u8,
    /// Physical 128-bit SIMD vector register number (shares FP/SIMD bank with `freg`).
    vreg: u8,
    /// Stack spill slot index (8-byte aligned, for `.gpr`/`.fpr`).
    spill: u32,
    /// 128-bit vector stack spill slot index (16-byte aligned, for `.vec128`).
    vspill: u32,
};

/// One inclusive program-point live segment `[start, end]` of a virtual register.
pub const LiveSeg = struct {
    start: u32,
    end: u32,
};

/// Live-range metadata (enclosing `[start, end]`, exact segment slice, spill weight,
/// call-crossing flag, and ABI/coalescing preference) for one `VReg`.
pub const Interval = struct {
    vreg: MachIR.VReg,
    reg_class: MachIR.RegClass,
    start: u32,
    end: u32,
    seg_start: u32,
    seg_len: u32,
    spill_weight: u32,
    live_len: u32,
    crosses_call: bool,
    is_remat: bool,
    preferred_reg: ?u8,
};

/// Exact per-call-site clobber metadata for bottom-up Interprocedural Register Allocation (IPRA).
pub const CallSite = struct {
    pos: u32,
    clobber_mask: u32,
    fp_clobber_mask: u32,
};

/// Exact caller-visible clobbered physical GPR and FPR masks for a compiled callee or RC helper.
pub const ClobberMasks = struct {
    gpr: u32,
    fpr: u32,
};

/// Optional bottom-up IPRA lookup table providing the exact clobbered physical
/// GPR and FPR masks for previously compiled internal `.lss` callees and RC helpers.
pub const IpraLookup = struct {
    ctx: *const anyopaque,
    lookupFn: *const fn (ctx: *const anyopaque, symbol_id: u32) ?ClobberMasks,
    rcLookupFn: ?*const fn (ctx: *const anyopaque, rc_key: u64) ?ClobberMasks = null,

    /// Look up the exact caller-visible clobbered GPR & FPR bitmasks for `symbol_id`, if known.
    pub fn clobberMasks(self: IpraLookup, symbol_id: u32) ?ClobberMasks {
        return self.lookupFn(self.ctx, symbol_id);
    }

    /// Look up the exact caller-visible clobbered GPR & FPR bitmasks for an RC helper key, if known.
    pub fn rcClobberMasks(self: IpraLookup, rc_key: u64) ?ClobberMasks {
        const f = self.rcLookupFn orelse return null;
        return f(self.ctx, rc_key);
    }
};

/// Complete register-allocation solution consumed by `RegAllocCertify` and `EmitPipeline`.
pub const Plan = struct {
    allocator: Allocator,
    locations: []Location,
    intervals: []Interval,
    segments: []LiveSeg,
    call_points: []u32,
    call_sites: []CallSite,
    callee_saved_used_mask: u32,
    fp_callee_saved_used_mask: u32,
    /// Exact caller-visible bitmask of physical GPRs clobbered by executing this
    /// procedure (caller-saved GPRs written + scratch + return reg + callee clobbers;
    /// callee-saved regs are saved/restored by prologue/epilogue so callers see them preserved).
    clobbered_gpr_mask: u32,
    /// Exact caller-visible bitmask of physical FPRs clobbered by executing this procedure.
    clobbered_fpr_mask: u32,
    spill_slot_count: u32,
    vec_spill_slot_count: u32,

    /// Release all memory owned by this register allocation plan.
    pub fn deinit(self: *Plan) void {
        self.allocator.free(self.locations);
        self.allocator.free(self.intervals);
        self.allocator.free(self.segments);
        self.allocator.free(self.call_points);
        self.allocator.free(self.call_sites);
    }

    /// Return the physical location assigned to `vreg`.
    pub fn locationOf(self: *const Plan, vreg: MachIR.VReg) Location {
        return self.locations[vreg.index()];
    }

    /// Return the exact sorted disjoint live segments of `vreg`.
    pub fn segmentsOf(self: *const Plan, vreg: MachIR.VReg) []const LiveSeg {
        const iv = self.intervals[vreg.index()];
        return self.segments[iv.seg_start..][0..iv.seg_len];
    }
};

/// Allocate physical registers and reusable spill slots for `func` under `isa`
/// in deterministic `block_order` (conservative caller-saved clobbers at all calls).
pub fn allocate(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
) Allocator.Error!Plan {
    return allocateWithLayout(allocator, isa, func, block_order, null, null, 0);
}

/// Allocate physical registers and reusable spill slots for `func` under `isa`
/// using optional bottom-up IPRA callee clobber masks so callers preserve live
/// values in non-clobbered caller-saved GPRs & FPRs across internal `.lss` calls.
pub fn allocateWithIpra(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
    ipra: ?IpraLookup,
) Allocator.Error!Plan {
    return allocateWithLayout(allocator, isa, func, block_order, null, ipra, 0);
}

/// Allocate physical registers with optional IPRA callee clobber masks and an
/// explicit `reserved_gpr_mask` of physical GPRs kept untouched (e.g. `roc_ops`).
pub fn allocateWithOptions(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
    ipra: ?IpraLookup,
    reserved_gpr_mask: u32,
) Allocator.Error!Plan {
    return allocateWithLayout(allocator, isa, func, block_order, null, ipra, reserved_gpr_mask);
}

/// Allocate physical registers using natural loop depths from `Schedule.Layout`,
/// exact multi-segment live ranges, loop-weighted priority coloring, move/phi
/// coalescing, and full GPR+FPR+RC-helper IPRA.
pub fn allocateWithLayout(
    allocator: Allocator,
    isa: MachIR.NativeIsa,
    func: *const MachIR.Func,
    block_order: []const MachIR.BlockId,
    loop_depth_opt: ?[]const u16,
    ipra: ?IpraLookup,
    reserved_gpr_mask: u32,
) Allocator.Error!Plan {
    const abi = InternalAbi.abiSpec(isa, func.calling_conv);
    const effective_allocatable_mask: u32 = abi.allocatable_mask & ~reserved_gpr_mask;
    const vreg_count: usize = func.vreg_count;
    const block_count: usize = func.blocks.items.len;

    const locations = try allocator.alloc(Location, vreg_count);
    errdefer allocator.free(locations);
    @memset(locations, .unassigned);

    // 1. Assign linear program points per block in emission order.
    //    Reserve `block_start[b]` as a dedicated entry tick strictly before instruction 0
    //    so any value live-in across an instruction-0 call has `seg.start < cs.pos < seg.end`.
    const block_start = try allocator.alloc(u32, block_count);
    defer allocator.free(block_start);
    const block_inst_start = try allocator.alloc(u32, block_count);
    defer allocator.free(block_inst_start);
    const block_term_pos = try allocator.alloc(u32, block_count);
    defer allocator.free(block_term_pos);
    const block_end = try allocator.alloc(u32, block_count);
    defer allocator.free(block_end);
    @memset(block_start, 0);
    @memset(block_inst_start, 0);
    @memset(block_term_pos, 0);
    @memset(block_end, 0);

    var call_points_list: std.ArrayList(u32) = .empty;
    errdefer call_points_list.deinit(allocator);
    var call_sites_list: std.ArrayList(CallSite) = .empty;
    errdefer call_sites_list.deinit(allocator);
    var transitive_callee_clobbers: u32 = 0;
    var transitive_callee_fp_clobbers: u32 = 0;

    var pos: u32 = 1; // point 0 = function entry parameter definitions
    for (block_order) |bid| {
        const b_idx = bid.index();
        const blk = &func.blocks.items[b_idx];
        block_start[b_idx] = pos;
        pos += 1; // dedicated block-entry tick strictly before first instruction
        block_inst_start[b_idx] = pos;
        for (blk.insts.items) |inst| {
            const ops = inst.operands();
            if (ops.is_call) {
                try call_points_list.append(allocator, pos);
                var site_mask: u32 = abi.caller_saved_mask;
                var fp_site_mask: u32 = abi.fp_caller_saved_mask;
                if (inst == .call_direct and inst.call_direct.is_internal_roc_abi) {
                    if (ipra) |lookup| {
                        if (lookup.clobberMasks(inst.call_direct.target_symbol_id)) |known| {
                            site_mask = known.gpr & abi.caller_saved_mask;
                            fp_site_mask = known.fpr & abi.fp_caller_saved_mask;
                        }
                    }
                    var gpr_ai: usize = 0;
                    var fpr_ai: usize = 0;
                    for (0..inst.call_direct.arg_count) |ai| {
                        // In `roc_internal` ABI, scalar args (including FPRs on AArch64) are staged into GPR `arg_regs[ai]`.
                        if (ai < abi.arg_regs.len) {
                            site_mask |= @as(u32, 1) << @intCast(abi.arg_regs[ai]);
                        }
                        switch (func.vregClass(inst.call_direct.args[ai])) {
                            .gpr => {
                                if (gpr_ai < abi.arg_regs.len) {
                                    site_mask |= @as(u32, 1) << @intCast(abi.arg_regs[gpr_ai]);
                                }
                                gpr_ai += 1;
                            },
                            .fpr, .vec128 => {
                                if (fpr_ai < abi.fp_arg_regs.len) {
                                    fp_site_mask |= @as(u32, 1) << @intCast(abi.fp_arg_regs[fpr_ai]);
                                }
                                fpr_ai += 1;
                            },
                        }
                    }
                    var gpr_ri: usize = 0;
                    var fpr_ri: usize = 0;
                    for (0..inst.call_direct.ret_count) |ri| {
                        switch (func.vregClass(inst.call_direct.rets[ri])) {
                            .gpr => {
                                if (gpr_ri < abi.ret_regs.len) {
                                    site_mask |= @as(u32, 1) << @intCast(abi.ret_regs[gpr_ri]);
                                }
                                gpr_ri += 1;
                            },
                            .fpr, .vec128 => {
                                if (fpr_ri < abi.fp_ret_regs.len) {
                                    fp_site_mask |= @as(u32, 1) << @intCast(abi.fp_ret_regs[fpr_ri]);
                                }
                                fpr_ri += 1;
                            },
                        }
                    }
                } else if (inst == .call_rc_helper) {
                    if (ipra) |lookup| {
                        if (lookup.rcClobberMasks(inst.call_rc_helper.target_key)) |known| {
                            site_mask = known.gpr & abi.caller_saved_mask;
                            fp_site_mask = known.fpr & abi.fp_caller_saved_mask;
                            if (abi.arg_regs.len > 0) site_mask |= @as(u32, 1) << @intCast(abi.arg_regs[0]);
                            if (abi.arg_regs.len > 1 and inst.call_rc_helper.is_incref) {
                                site_mask |= @as(u32, 1) << @intCast(abi.arg_regs[1]);
                            }
                        }
                    }
                }
                try call_sites_list.append(allocator, .{
                    .pos = pos,
                    .clobber_mask = site_mask,
                    .fp_clobber_mask = fp_site_mask,
                });
                transitive_callee_clobbers |= site_mask;
                transitive_callee_fp_clobbers |= fp_site_mask;
            }
            pos += 2; // even offset = use, +1 = def
        }
        if (blk.term == .tail_call) {
            transitive_callee_clobbers |= abi.caller_saved_mask;
            transitive_callee_fp_clobbers |= abi.fp_caller_saved_mask;
        } else if (blk.term == .ret) {
            const r = blk.term.ret;
            for (0..r.count) |rk| {
                switch (func.vregClass(r.values[rk])) {
                    .gpr => {
                        if (rk < abi.ret_regs.len) {
                            transitive_callee_clobbers |= @as(u32, 1) << @intCast(abi.ret_regs[rk]);
                        }
                    },
                    .fpr, .vec128 => {
                        if (rk < abi.fp_ret_regs.len) {
                            transitive_callee_fp_clobbers |= @as(u32, 1) << @intCast(abi.fp_ret_regs[rk]);
                        }
                    },
                }
            }
        }
        block_term_pos[b_idx] = pos;
        pos += 1;
        block_end[b_idx] = pos;
        pos += 1;
    }

    // 2. Exact backward dataflow liveness fixpoint using dense bitsets.
    const word_count = (vreg_count + 63) / 64;
    const live_in = try allocator.alloc(u64, block_count * word_count);
    defer allocator.free(live_in);
    const live_out = try allocator.alloc(u64, block_count * word_count);
    defer allocator.free(live_out);
    const block_use = try allocator.alloc(u64, block_count * word_count);
    defer allocator.free(block_use);
    const block_def = try allocator.alloc(u64, block_count * word_count);
    defer allocator.free(block_def);
    @memset(live_in, 0);
    @memset(live_out, 0);
    @memset(block_use, 0);
    @memset(block_def, 0);

    const setBit = struct {
        inline fn set(slice: []u64, b_idx: usize, wc: usize, vr: MachIR.VReg) void {
            if (vr == .none) return;
            const i = vr.index();
            slice[b_idx * wc + (i / 64)] |= (@as(u64, 1) << @intCast(i % 64));
        }
        inline fn isSet(slice: []const u64, b_idx: usize, wc: usize, vr: MachIR.VReg) bool {
            if (vr == .none) return false;
            const i = vr.index();
            return (slice[b_idx * wc + (i / 64)] & (@as(u64, 1) << @intCast(i % 64))) != 0;
        }
    };

    if (word_count > 0) {
        for (block_order) |bid| {
            const b_idx = bid.index();
            const blk = &func.blocks.items[b_idx];
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                for (ops.useSlice()) |u| {
                    if (!setBit.isSet(block_def, b_idx, word_count, u)) {
                        setBit.set(block_use, b_idx, word_count, u);
                    }
                }
                for (ops.defSlice()) |d| {
                    setBit.set(block_def, b_idx, word_count, d);
                }
            }
            const t_uses = blk.term.uses();
            for (0..blk.term.useCount()) |k| {
                if (!setBit.isSet(block_def, b_idx, word_count, t_uses[k])) {
                    setBit.set(block_use, b_idx, word_count, t_uses[k]);
                }
            }
        }

        var changed = true;
        while (changed) {
            changed = false;
            var oi: usize = block_order.len;
            while (oi > 0) {
                oi -= 1;
                const b_idx = block_order[oi].index();
                const blk = &func.blocks.items[b_idx];
                var succ_buf: [2]MachIR.BlockId = undefined;
                const succs = func.termSuccs(blk.term, &succ_buf);

                for (0..word_count) |w| {
                    var new_out: u64 = 0;
                    for (succs) |s| {
                        new_out |= live_in[s.index() * word_count + w];
                    }
                    const new_in = block_use[b_idx * word_count + w] | (new_out & ~block_def[b_idx * word_count + w]);
                    if (new_out != live_out[b_idx * word_count + w] or new_in != live_in[b_idx * word_count + w]) {
                        live_out[b_idx * word_count + w] = new_out;
                        live_in[b_idx * word_count + w] = new_in;
                        changed = true;
                    }
                }
            }
        }
    }

    // 3. Build exact multi-segment live ranges, loop-weighted spill costs,
    //    rematerializability flags, weighted move-coalescing partners, and ABI hints.
    const intervals = try allocator.alloc(Interval, vreg_count);
    errdefer allocator.free(intervals);
    const def_counts = try allocator.alloc(u32, vreg_count);
    defer allocator.free(def_counts);
    @memset(def_counts, 0);
    const remat_candidate = try allocator.alloc(bool, vreg_count);
    defer allocator.free(remat_candidate);
    @memset(remat_candidate, false);

    const MovEdge = struct {
        partner: u32,
        weight: u32,
    };
    const MovEdges = struct {
        items: [4]MovEdge = undefined,
        len: u8 = 0,

        fn add(self: *@This(), partner: u32, weight: u32) void {
            for (0..self.len) |i| {
                if (self.items[i].partner == partner) {
                    self.items[i].weight +|= weight;
                    return;
                }
            }
            if (self.len < 4) {
                self.items[self.len] = .{ .partner = partner, .weight = weight };
                self.len += 1;
            } else {
                var min_i: usize = 0;
                for (1..4) |i| {
                    if (self.items[i].weight < self.items[min_i].weight) min_i = i;
                }
                if (weight > self.items[min_i].weight) {
                    self.items[min_i] = .{ .partner = partner, .weight = weight };
                }
            }
        }
    };
    const mov_edges = try allocator.alloc(MovEdges, vreg_count);
    defer allocator.free(mov_edges);
    @memset(mov_edges, .{});
    const pref_weight = try allocator.alloc(u32, vreg_count);
    defer allocator.free(pref_weight);
    @memset(pref_weight, 0);

    for (0..vreg_count) |i| {
        const vr: MachIR.VReg = @fromBackingInt(@intCast(@as(u32, @intCast(i))));
        intervals[i] = .{
            .vreg = vr,
            .reg_class = func.vregClass(vr),
            .start = std.math.maxInt(u32),
            .end = 0,
            .seg_start = 0,
            .seg_len = 0,
            .spill_weight = 0,
            .live_len = 0,
            .crosses_call = false,
            .is_remat = false,
            .preferred_reg = null,
        };
    }

    const no_node: u32 = std.math.maxInt(u32);
    const SegNode = struct {
        start: u32,
        end: u32,
        next: u32,
    };
    var seg_pool: std.ArrayList(SegNode) = .empty;
    defer seg_pool.deinit(allocator);
    const seg_head = try allocator.alloc(u32, vreg_count);
    defer allocator.free(seg_head);
    @memset(seg_head, no_node);
    const seg_counts = try allocator.alloc(u32, vreg_count);
    defer allocator.free(seg_counts);
    @memset(seg_counts, 0);

    const addSeg = struct {
        fn push(
            alloc: Allocator,
            pool: *std.ArrayList(SegNode),
            heads: []u32,
            counts: []u32,
            vi: usize,
            s: u32,
            e: u32,
        ) Allocator.Error!void {
            const idx: u32 = @intCast(pool.items.len);
            try pool.append(alloc, .{ .start = s, .end = e, .next = heads[vi] });
            heads[vi] = idx;
            counts[vi] += 1;
        }
    }.push;

    const setPref = struct {
        fn hint(ivs: []Interval, pw: []u32, vi: usize, reg: u8, weight: u32) void {
            if (weight > pw[vi] or (weight == pw[vi] and ivs[vi].preferred_reg == null)) {
                ivs[vi].preferred_reg = reg;
                pw[vi] = weight;
            }
        }
    }.hint;

    // Function parameters are defined at point 0.
    var gpr_param_idx: usize = 0;
    var fpr_param_idx: usize = 0;
    for (func.params.items, 0..) |p_vr, pi| {
        const pvi = p_vr.index();
        def_counts[pvi] +|= 1;
        intervals[pvi].spill_weight +|= 10;
        switch (func.calling_conv) {
            .c_abi => switch (func.vregClass(p_vr)) {
                .gpr => {
                    const idx = if (isa == .x86_64_windows) pi else gpr_param_idx;
                    if (idx < abi.arg_regs.len) {
                        setPref(intervals, pref_weight, pvi, abi.arg_regs[idx], 10);
                    }
                    gpr_param_idx += 1;
                },
                .fpr => {
                    const idx = if (isa == .x86_64_windows) pi else fpr_param_idx;
                    if (idx < abi.fp_arg_regs.len) {
                        setPref(intervals, pref_weight, pvi, abi.fp_arg_regs[idx], 10);
                    }
                    fpr_param_idx += 1;
                },
                .vec128 => {},
            },
            .roc_internal => {
                if (func.vregClass(p_vr) == .gpr and pi < abi.arg_regs.len) {
                    setPref(intervals, pref_weight, pvi, abi.arg_regs[pi], 10);
                }
            },
        }
    }

    // Exact backward per-block segment builder + loop-weighted cost & coalescing inventory.
    const no_pos: u32 = std.math.maxInt(u32);
    const v_live_end = try allocator.alloc(u32, vreg_count);
    defer allocator.free(v_live_end);
    @memset(v_live_end, no_pos);
    var dirty: std.ArrayList(u32) = .empty;
    defer dirty.deinit(allocator);

    for (block_order) |bid| {
        const b_idx = bid.index();
        const blk = &func.blocks.items[b_idx];
        const b_start = block_start[b_idx];
        const b_inst_start = block_inst_start[b_idx];
        const t_pos = block_term_pos[b_idx];
        const b_end = block_end[b_idx];
        const depth: u16 = if (loop_depth_opt) |ld| (if (b_idx < ld.len) ld[b_idx] else 0) else 0;
        const b_weight = blockWeight(depth, blk.is_cold);

        // Seed `v_live_end` from exact `live_out[b]`.
        if (word_count > 0) {
            for (0..word_count) |w| {
                var bits = live_out[b_idx * word_count + w];
                while (bits != 0) {
                    const tz: usize = @ctz(bits);
                    bits &= bits - 1;
                    const vi = w * 64 + tz;
                    if (vi < vreg_count) {
                        v_live_end[vi] = b_end;
                        try dirty.append(allocator, @intCast(vi));
                    }
                }
            }
        }

        // Terminator uses & ABI return/tail-call preferences.
        const t_uses = blk.term.uses();
        var gpr_ret_idx: usize = 0;
        var fpr_ret_idx: usize = 0;
        for (0..blk.term.useCount()) |k| {
            const u = t_uses[k];
            const uvi = u.index();
            intervals[uvi].spill_weight +|= b_weight;
            if (v_live_end[uvi] == no_pos) {
                v_live_end[uvi] = t_pos;
                try dirty.append(allocator, @intCast(uvi));
            }
            if (blk.term == .ret) {
                switch (func.vregClass(u)) {
                    .gpr => {
                        if (gpr_ret_idx < abi.ret_regs.len) {
                            setPref(intervals, pref_weight, uvi, abi.ret_regs[gpr_ret_idx], b_weight);
                        }
                        gpr_ret_idx += 1;
                    },
                    .fpr => {
                        if (fpr_ret_idx < abi.fp_ret_regs.len) {
                            setPref(intervals, pref_weight, uvi, abi.fp_ret_regs[fpr_ret_idx], b_weight);
                        }
                        fpr_ret_idx += 1;
                    },
                    .vec128 => {},
                }
            } else if (blk.term == .tail_call) {
                if (func.vregClass(u) == .gpr and k < abi.arg_regs.len) {
                    setPref(intervals, pref_weight, uvi, abi.arg_regs[k], b_weight);
                }
            }
        }

        // Walk block instructions backward for exact live-segment cuts and coalescing edges.
        var k: usize = blk.insts.items.len;
        while (k > 0) {
            k -= 1;
            const inst = blk.insts.items[k];
            const ops = inst.operands();
            const p: u32 = b_inst_start + @as(u32, @intCast(k)) * 2;
            const def_p: u32 = if (ops.early_clobber_defs) p else p + 1;

            // Defs cut live ranges.
            for (ops.defSlice()) |d| {
                const dvi = d.index();
                def_counts[dvi] +|= 1;
                intervals[dvi].spill_weight +|= b_weight;
                if (inst.isRematerializable()) {
                    // Only demote genuinely cheap 1-instruction remats (`stack_addr`, small/bitmask
                    // `const_i64`, zero float) behind normal variables; multi-instruction 64-bit
                    // constants compete by loop-weighted priority so hot loops keep them in regs.
                    const is_cheap = if (inst == .const_i64) blk_c: {
                        const u: u64 = @bitCast(inst.const_i64.value);
                        const inv: u64 = ~u;
                        if (inv <= 0xFFFF or MachOpt.isSingleRunBitmask64(u)) break :blk_c true;
                        const nz: u32 = @as(u32, @intFromBool(@as(u16, @truncate(u)) != 0)) +
                            @as(u32, @intFromBool(@as(u16, @truncate(u >> 16)) != 0)) +
                            @as(u32, @intFromBool(@as(u16, @truncate(u >> 32)) != 0)) +
                            @as(u32, @intFromBool(@as(u16, @truncate(u >> 48)) != 0));
                        break :blk_c nz <= 1;
                    } else if (inst == .const_f64)
                        inst.const_f64.bits == 0
                    else if (inst == .const_f32)
                        inst.const_f32.bits == 0
                    else
                        inst == .stack_addr or inst == .load_addr;
                    if (is_cheap) remat_candidate[dvi] = true;
                }
                if (v_live_end[dvi] != no_pos) {
                    try addSeg(allocator, &seg_pool, seg_head, seg_counts, dvi, def_p, v_live_end[dvi]);
                    v_live_end[dvi] = no_pos;
                } else {
                    try addSeg(allocator, &seg_pool, seg_head, seg_counts, dvi, def_p, def_p);
                }
            }

            // Uses start/extend live ranges backward.
            for (ops.useSlice()) |u| {
                const uvi = u.index();
                intervals[uvi].spill_weight +|= b_weight;
                if (v_live_end[uvi] == no_pos) {
                    v_live_end[uvi] = p;
                    try dirty.append(allocator, @intCast(uvi));
                }
            }

            // Weighted move/phi coalescing edges and call/2-addr ABI hints.
            switch (inst) {
                .mov => |m| {
                    if (m.dst != m.src and m.dst != .none and m.src != .none) {
                        mov_edges[m.dst.index()].add(@intCast(m.src.index()), b_weight);
                        mov_edges[m.src.index()].add(@intCast(m.dst.index()), b_weight);
                    }
                },
                .fmov => |m| {
                    if (m.dst != m.src and m.dst != .none and m.src != .none) {
                        mov_edges[m.dst.index()].add(@intCast(m.src.index()), b_weight);
                        mov_edges[m.src.index()].add(@intCast(m.dst.index()), b_weight);
                    }
                },
                .vmov => |m| {
                    if (m.dst != m.src and m.dst != .none and m.src != .none) {
                        mov_edges[m.dst.index()].add(@intCast(m.src.index()), b_weight);
                        mov_edges[m.src.index()].add(@intCast(m.dst.index()), b_weight);
                    }
                },
                .vextract_lane => |e| {
                    if (e.kind.isFloat() and e.lane == 0 and e.dst != e.src and e.dst != .none and e.src != .none) {
                        mov_edges[e.dst.index()].add(@intCast(e.src.index()), b_weight);
                        mov_edges[e.src.index()].add(@intCast(e.dst.index()), b_weight);
                    }
                },
                .call_direct => |cd| {
                    var ga: usize = 0;
                    var fa: usize = 0;
                    for (0..cd.arg_count) |ai| {
                        const a = cd.args[ai];
                        switch (func.vregClass(a)) {
                            .gpr => {
                                const idx = if (isa == .x86_64_windows and !cd.is_internal_roc_abi) ai else ga;
                                if (idx < abi.arg_regs.len) setPref(intervals, pref_weight, a.index(), abi.arg_regs[idx], b_weight);
                                ga += 1;
                            },
                            .fpr => {
                                const idx = if (isa == .x86_64_windows and !cd.is_internal_roc_abi) ai else fa;
                                if (idx < abi.fp_arg_regs.len) setPref(intervals, pref_weight, a.index(), abi.fp_arg_regs[idx], b_weight);
                                fa += 1;
                            },
                            .vec128 => {},
                        }
                    }
                    var gr: usize = 0;
                    var fr: usize = 0;
                    for (0..cd.ret_count) |ri| {
                        const r = cd.rets[ri];
                        switch (func.vregClass(r)) {
                            .gpr => {
                                if (gr < abi.ret_regs.len) setPref(intervals, pref_weight, r.index(), abi.ret_regs[gr], b_weight);
                                gr += 1;
                            },
                            .fpr => {
                                if (fr < abi.fp_ret_regs.len) setPref(intervals, pref_weight, r.index(), abi.fp_ret_regs[fr], b_weight);
                                fr += 1;
                            },
                            .vec128 => {},
                        }
                    }
                },
                .call_builtin => |cb| {
                    const c_abi = InternalAbi.abiSpec(isa, .c_abi);
                    var ga: usize = 0;
                    var fa: usize = 0;
                    for (0..cb.arg_count) |ai| {
                        const a = cb.args[ai];
                        switch (func.vregClass(a)) {
                            .gpr => {
                                const idx = if (isa == .x86_64_windows) ai else ga;
                                if (idx < c_abi.arg_regs.len) setPref(intervals, pref_weight, a.index(), c_abi.arg_regs[idx], b_weight);
                                ga += 1;
                            },
                            .fpr => {
                                const idx = if (isa == .x86_64_windows) ai else fa;
                                if (idx < c_abi.fp_arg_regs.len) setPref(intervals, pref_weight, a.index(), c_abi.fp_arg_regs[idx], b_weight);
                                fa += 1;
                            },
                            .vec128 => {},
                        }
                    }
                    var gr: usize = 0;
                    var fr: usize = 0;
                    for (0..cb.ret_count) |ri| {
                        const r = cb.rets[ri];
                        switch (func.vregClass(r)) {
                            .gpr => {
                                if (gr < c_abi.ret_regs.len) setPref(intervals, pref_weight, r.index(), c_abi.ret_regs[gr], b_weight);
                                gr += 1;
                            },
                            .fpr => {
                                if (fr < c_abi.fp_ret_regs.len) setPref(intervals, pref_weight, r.index(), c_abi.fp_ret_regs[fr], b_weight);
                                fr += 1;
                            },
                            .vec128 => {},
                        }
                    }
                },
                .call_runtime_symbol => |cr| {
                    const c_abi = InternalAbi.abiSpec(isa, .c_abi);
                    var ga: usize = 0;
                    var fa: usize = 0;
                    for (0..cr.arg_count) |ai| {
                        const a = cr.args[ai];
                        switch (func.vregClass(a)) {
                            .gpr => {
                                const idx = if (isa == .x86_64_windows) ai else ga;
                                if (idx < c_abi.arg_regs.len) setPref(intervals, pref_weight, a.index(), c_abi.arg_regs[idx], b_weight);
                                ga += 1;
                            },
                            .fpr => {
                                const idx = if (isa == .x86_64_windows) ai else fa;
                                if (idx < c_abi.fp_arg_regs.len) setPref(intervals, pref_weight, a.index(), c_abi.fp_arg_regs[idx], b_weight);
                                fa += 1;
                            },
                            .vec128 => {},
                        }
                    }
                    if (cr.ret_count > 0) {
                        const r = cr.rets[0];
                        switch (func.vregClass(r)) {
                            .gpr => if (c_abi.ret_regs.len > 0) setPref(intervals, pref_weight, r.index(), c_abi.ret_regs[0], b_weight),
                            .fpr => if (c_abi.fp_ret_regs.len > 0) setPref(intervals, pref_weight, r.index(), c_abi.fp_ret_regs[0], b_weight),
                            .vec128 => {},
                        }
                    }
                },
                .call_rc_helper => |cr| {
                    const c_abi = InternalAbi.abiSpec(isa, .c_abi);
                    if (c_abi.arg_regs.len > 0) {
                        setPref(intervals, pref_weight, cr.value_ptr.index(), c_abi.arg_regs[0], b_weight);
                    }
                },
                .add_wrap, .add_wrap32, .sub_wrap, .mul_wrap, .bit_and, .bit_bic, .bit_or, .bit_xor => |bop| {
                    if (isa.isX86_64() and bop.dst != bop.lhs) {
                        const w = @max(b_weight / 2, 1);
                        mov_edges[bop.dst.index()].add(@intCast(bop.lhs.index()), w);
                        mov_edges[bop.lhs.index()].add(@intCast(bop.dst.index()), w);
                    }
                },
                .add_imm, .sub_imm => |iop| {
                    if (isa.isX86_64() and iop.dst != iop.lhs) {
                        const w = @max(b_weight / 2, 1);
                        mov_edges[iop.dst.index()].add(@intCast(iop.lhs.index()), w);
                        mov_edges[iop.lhs.index()].add(@intCast(iop.dst.index()), w);
                    }
                },
                .bit_and_imm, .bit_or_imm, .bit_xor_imm => |iop| {
                    if (isa.isX86_64() and iop.dst != iop.lhs) {
                        const w = @max(b_weight / 2, 1);
                        mov_edges[iop.dst.index()].add(@intCast(iop.lhs.index()), w);
                        mov_edges[iop.lhs.index()].add(@intCast(iop.dst.index()), w);
                    }
                },
                .ror_imm => |rop| {
                    if (isa.isX86_64() and rop.dst != rop.src) {
                        const w = @max(b_weight / 2, 1);
                        mov_edges[rop.dst.index()].add(@intCast(rop.src.index()), w);
                        mov_edges[rop.src.index()].add(@intCast(rop.dst.index()), w);
                    }
                },
                .fadd, .fsub, .fmul, .fdiv => |fop| {
                    if (isa.isX86_64() and fop.dst != fop.lhs) {
                        const w = @max(b_weight / 2, 1);
                        mov_edges[fop.dst.index()].add(@intCast(fop.lhs.index()), w);
                        mov_edges[fop.lhs.index()].add(@intCast(fop.dst.index()), w);
                    }
                },
                .const_i64,
                .const_f64,
                .const_f32,
                .sadd_trap,
                .uadd_trap,
                .ssub_trap,
                .usub_trap,
                .umulh,
                .smulh,
                .udiv_unchecked,
                .urem_unchecked,
                .umul_trap,
                .smul_trap,
                .sadd_trap_imm,
                .uadd_trap_imm,
                .ssub_trap_imm,
                .usub_trap_imm,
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
                .shl,
                .lsr,
                .asr,
                .ror,
                .shl_imm,
                .lsr_imm,
                .asr_imm,
                .neg_wrap,
                .bit_not,
                .clz,
                .ctz,
                .zext,
                .sext,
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
                .cmp_trap,
                .add_shl_imm,
                .sub_shl_imm,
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
                .madd,
                .msub,
                .load64,
                .store64,
                .call_indirect,
                .vconst,
                .vload128,
                .vstore128,
                .mem_copy,
                .vsplat,
                .vpack_f64x2,
                .vfrom_u128,
                .vto_u128,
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

        // Anything still live at block entry gets `[b_start, v_live_end[v]]`.
        for (dirty.items) |vi_u32| {
            const vi: usize = vi_u32;
            if (v_live_end[vi] != no_pos) {
                try addSeg(allocator, &seg_pool, seg_head, seg_counts, vi, b_start, v_live_end[vi]);
                v_live_end[vi] = no_pos;
            }
        }
        dirty.clearRetainingCapacity();
    }

    // Ensure every function parameter has a segment starting at point 0.
    const entry_start: u32 = if (block_count > 0) block_start[0] else 1;
    for (func.params.items) |p_vr| {
        const pvi = p_vr.index();
        var extended = false;
        var cur = seg_head[pvi];
        while (cur != no_node) : (cur = seg_pool.items[cur].next) {
            if (seg_pool.items[cur].start == entry_start) {
                seg_pool.items[cur].start = 0;
                extended = true;
                break;
            }
        }
        if (!extended) {
            try addSeg(allocator, &seg_pool, seg_head, seg_counts, pvi, 0, 0);
        }
    }

    // Flatten, sort, and coalesce exact live segments per VReg into `segments`.
    var flat_segs: std.ArrayList(LiveSeg) = .empty;
    errdefer flat_segs.deinit(allocator);
    try flat_segs.ensureTotalCapacity(allocator, seg_pool.items.len);

    const SegSort = struct {
        fn lessThan(_: void, a: LiveSeg, b: LiveSeg) bool {
            if (a.start != b.start) return a.start < b.start;
            return a.end < b.end;
        }
    };

    for (0..vreg_count) |vi| {
        const iv = &intervals[vi];
        iv.is_remat = remat_candidate[vi] and def_counts[vi] == 1;
        const cnt = seg_counts[vi];
        if (cnt == 0) {
            iv.start = 0;
            iv.end = 0;
            iv.seg_start = @intCast(flat_segs.items.len);
            iv.seg_len = 0;
            iv.live_len = 0;
            continue;
        }

        const base_idx = flat_segs.items.len;
        var cur = seg_head[vi];
        while (cur != no_node) : (cur = seg_pool.items[cur].next) {
            flat_segs.appendAssumeCapacity(.{ .start = seg_pool.items[cur].start, .end = seg_pool.items[cur].end });
        }
        const raw_slice = flat_segs.items[base_idx..];
        if (raw_slice.len > 1) {
            std.mem.sort(LiveSeg, raw_slice, {}, SegSort.lessThan);
        }

        // Coalesce strictly overlapping segments (never merging across a live-range hole!).
        var write_len: usize = 1;
        for (raw_slice[1..]) |seg| {
            if (seg.start <= raw_slice[write_len - 1].end) {
                if (seg.end > raw_slice[write_len - 1].end) {
                    raw_slice[write_len - 1].end = seg.end;
                }
            } else {
                raw_slice[write_len] = seg;
                write_len += 1;
            }
        }
        flat_segs.shrinkRetainingCapacity(base_idx + write_len);

        const final_slice = flat_segs.items[base_idx..][0..write_len];
        iv.seg_start = @intCast(base_idx);
        iv.seg_len = @intCast(write_len);
        iv.start = final_slice[0].start;
        iv.end = final_slice[write_len - 1].end;
        var total_len: u32 = 0;
        for (final_slice) |seg| {
            total_len +|= (seg.end - seg.start + 1);
        }
        iv.live_len = total_len;
    }

    // Propagate ABI register preferences across move/phi chains (3 deterministic passes).
    for (0..3) |_| {
        for (0..vreg_count) |vi| {
            if (intervals[vi].preferred_reg != null) continue;
            var best_reg: ?u8 = null;
            var best_w: u32 = 0;
            for (mov_edges[vi].items[0..mov_edges[vi].len]) |edge| {
                if (intervals[edge.partner].reg_class == intervals[vi].reg_class) {
                    if (intervals[edge.partner].preferred_reg) |pref| {
                        if (edge.weight > best_w) {
                            best_w = edge.weight;
                            best_reg = pref;
                        }
                    }
                }
            }
            if (best_reg) |pref| {
                intervals[vi].preferred_reg = pref;
                pref_weight[vi] = best_w;
            }
        }
    }

    // Compute exact call-clobber forbidden masks per VReg using exact live segments!
    const forbidden_masks = try allocator.alloc(u32, vreg_count);
    defer allocator.free(forbidden_masks);
    @memset(forbidden_masks, 0);

    for (intervals, 0..) |*iv, vi| {
        if (iv.seg_len == 0) continue;
        const segs = flat_segs.items[iv.seg_start..][0..iv.seg_len];
        for (call_sites_list.items) |cs| {
            if (cs.pos <= iv.start or cs.pos >= iv.end) continue;
            if (segmentsCrossPoint(segs, cs.pos)) {
                iv.crosses_call = true;
                switch (iv.reg_class) {
                    .gpr => forbidden_masks[vi] |= cs.clobber_mask,
                    .fpr => forbidden_masks[vi] |= cs.fp_clobber_mask,
                    .vec128 => forbidden_masks[vi] = std.math.maxInt(u32),
                }
            }
        }
    }

    // 4. Deterministic loop-weighted priority coloring (RAGreedy-style):
    //    - Non-rematerializable real variables FIRST, highest loop-weighted spill cost first
    //      (tie-break by shorter live length, then vreg_id).
    //    - Rematerializable constants & stack_addrs LAST so they never evict hot loop variables
    //      and only occupy genuinely free leftover registers!
    const order = try allocator.alloc(usize, vreg_count);
    defer allocator.free(order);
    for (0..vreg_count) |i| order[i] = i;

    const PrioritySort = struct {
        ivs: []const Interval,
        pub fn lessThan(ctx: @This(), a: usize, b: usize) bool {
            const ia = ctx.ivs[a];
            const ib = ctx.ivs[b];
            if (ia.is_remat != ib.is_remat) return !ia.is_remat;
            if (ia.spill_weight != ib.spill_weight) return ia.spill_weight > ib.spill_weight;
            if (ia.live_len != ib.live_len) return ia.live_len < ib.live_len;
            return a < b;
        }
    };
    std.mem.sort(usize, order, PrioritySort{ .ivs = intervals }, PrioritySort.lessThan);

    // Intrusive per-register & per-spill-slot member lists (zero nested allocations!).
    const next_member = try allocator.alloc(u32, vreg_count);
    defer allocator.free(next_member);
    @memset(next_member, no_node);
    var gpr_head: [32]u32 = @splat(no_node);
    var fpr_head: [32]u32 = @splat(no_node);
    var spill_heads: std.ArrayList(u32) = .empty;
    defer spill_heads.deinit(allocator);
    var vspill_heads: std.ArrayList(u32) = .empty;
    defer vspill_heads.deinit(allocator);

    var callee_saved_used_mask: u32 = 0;
    var fp_callee_saved_used_mask: u32 = 0;
    var written_caller_saved_mask: u32 = abi.scratch_mask | transitive_callee_clobbers;
    var written_fp_caller_saved_mask: u32 = abi.fp_scratch_mask | transitive_callee_fp_clobbers;
    if (abi.ret_regs.len > 0) {
        written_caller_saved_mask |= @as(u32, 1) << @intCast(abi.ret_regs[0]);
    }

    const canFitInBucket = struct {
        fn check(
            head: u32,
            next_m: []const u32,
            ivs: []const Interval,
            all_segs: []const LiveSeg,
            cand_iv: Interval,
            cand_segs: []const LiveSeg,
        ) bool {
            if (cand_segs.len == 0) return true;
            var cur = head;
            while (cur != no_node) : (cur = next_m[cur]) {
                const other_iv = ivs[cur];
                if (other_iv.seg_len == 0) continue;
                // Coarse bounding-box rejection first (1 comparison!).
                if (cand_iv.start > other_iv.end or other_iv.start > cand_iv.end) continue;
                const other_segs = all_segs[other_iv.seg_start..][0..other_iv.seg_len];
                if (segmentsOverlap(cand_segs, other_segs)) return false;
            }
            return true;
        }
    }.check;

    for (order) |vi| {
        const iv = intervals[vi];
        const segs = flat_segs.items[iv.seg_start..][0..iv.seg_len];
        const forbidden = forbidden_masks[vi];

        switch (iv.reg_class) {
            .gpr => {
                var chosen_reg: ?u8 = null;

                // 1. Weighted move/phi coalescing: try highest-weight already-assigned partner reg.
                var best_mov_w: u32 = 0;
                for (mov_edges[vi].items[0..mov_edges[vi].len]) |edge| {
                    if (edge.weight <= best_mov_w) continue;
                    if (locations[edge.partner] == .reg) {
                        const r = locations[edge.partner].reg;
                        const bit = @as(u32, 1) << @intCast(r);
                        if ((effective_allocatable_mask & bit) != 0 and
                            (forbidden & bit) == 0 and
                            canFitInBucket(gpr_head[r], next_member, intervals, flat_segs.items, iv, segs))
                        {
                            chosen_reg = r;
                            best_mov_w = edge.weight;
                        }
                    }
                }

                // 2. ABI preference (`preferred_reg`: param, call arg, return value).
                if (chosen_reg == null) {
                    if (iv.preferred_reg) |pref| {
                        const bit = @as(u32, 1) << @intCast(pref);
                        if ((effective_allocatable_mask & bit) != 0 and
                            (forbidden & bit) == 0 and
                            canFitInBucket(gpr_head[pref], next_member, intervals, flat_segs.items, iv, segs))
                        {
                            chosen_reg = pref;
                        }
                    }
                }

                // 3. Free physical GPR: prefer caller-saved (or IPRA-preserved caller-saved)
                //    before callee-saved to minimize prologue/epilogue save/restore overhead.
                if (chosen_reg == null) {
                    for (abi.allocatable_gprs) |r| {
                        const bit = @as(u32, 1) << @intCast(r);
                        if ((effective_allocatable_mask & bit) == 0) continue;
                        if ((forbidden & bit) != 0) continue;
                        if ((abi.callee_saved_mask & bit) != 0) continue;
                        if (canFitInBucket(gpr_head[r], next_member, intervals, flat_segs.items, iv, segs)) {
                            chosen_reg = r;
                            break;
                        }
                    }
                }
                if (chosen_reg == null) {
                    for (abi.allocatable_gprs) |r| {
                        const bit = @as(u32, 1) << @intCast(r);
                        if ((effective_allocatable_mask & bit) == 0) continue;
                        if ((forbidden & bit) != 0) continue;
                        if ((abi.callee_saved_mask & bit) == 0) continue;
                        if (canFitInBucket(gpr_head[r], next_member, intervals, flat_segs.items, iv, segs)) {
                            chosen_reg = r;
                            break;
                        }
                    }
                }

                if (chosen_reg) |r| {
                    locations[vi] = .{ .reg = r };
                    next_member[vi] = gpr_head[r];
                    gpr_head[r] = @intCast(vi);
                    const bit = @as(u32, 1) << @intCast(r);
                    if ((abi.callee_saved_mask & bit) != 0) {
                        callee_saved_used_mask |= bit;
                    } else if ((abi.caller_saved_mask & bit) != 0) {
                        written_caller_saved_mask |= bit;
                    }
                } else {
                    const slot = try allocSegmentSpillSlot(allocator, &spill_heads, next_member, intervals, flat_segs.items, vi, iv, segs);
                    locations[vi] = .{ .spill = slot };
                }
            },
            .fpr => {
                var chosen_freg: ?u8 = null;
                var best_mov_w: u32 = 0;
                for (mov_edges[vi].items[0..mov_edges[vi].len]) |edge| {
                    if (edge.weight <= best_mov_w) continue;
                    const partner_r: ?u8 = switch (locations[edge.partner]) {
                        .freg => |r| r,
                        .vreg => |r| r,
                        .reg, .spill, .vspill, .unassigned => null,
                    };
                    if (partner_r) |r| {
                        const bit = @as(u32, 1) << @intCast(r);
                        if ((abi.fp_allocatable_mask & bit) != 0 and
                            (forbidden & bit) == 0 and
                            canFitInBucket(fpr_head[r], next_member, intervals, flat_segs.items, iv, segs))
                        {
                            chosen_freg = r;
                            best_mov_w = edge.weight;
                        }
                    }
                }
                if (chosen_freg == null) {
                    if (iv.preferred_reg) |pref| {
                        const bit = @as(u32, 1) << @intCast(pref);
                        if ((abi.fp_allocatable_mask & bit) != 0 and
                            (forbidden & bit) == 0 and
                            canFitInBucket(fpr_head[pref], next_member, intervals, flat_segs.items, iv, segs))
                        {
                            chosen_freg = pref;
                        }
                    }
                }
                if (chosen_freg == null) {
                    for (abi.allocatable_fprs) |r| {
                        const bit = @as(u32, 1) << @intCast(r);
                        if ((forbidden & bit) != 0) continue;
                        if ((abi.fp_callee_saved_mask & bit) != 0) continue;
                        if (canFitInBucket(fpr_head[r], next_member, intervals, flat_segs.items, iv, segs)) {
                            chosen_freg = r;
                            break;
                        }
                    }
                }
                if (chosen_freg == null) {
                    for (abi.allocatable_fprs) |r| {
                        const bit = @as(u32, 1) << @intCast(r);
                        if ((forbidden & bit) != 0) continue;
                        if ((abi.fp_callee_saved_mask & bit) == 0) continue;
                        if (canFitInBucket(fpr_head[r], next_member, intervals, flat_segs.items, iv, segs)) {
                            chosen_freg = r;
                            break;
                        }
                    }
                }

                if (chosen_freg) |r| {
                    locations[vi] = .{ .freg = r };
                    next_member[vi] = fpr_head[r];
                    fpr_head[r] = @intCast(vi);
                    const bit = @as(u32, 1) << @intCast(r);
                    if ((abi.fp_callee_saved_mask & bit) != 0) {
                        fp_callee_saved_used_mask |= bit;
                    } else if ((abi.fp_caller_saved_mask & bit) != 0) {
                        written_fp_caller_saved_mask |= bit;
                    }
                } else {
                    const slot = try allocSegmentSpillSlot(allocator, &spill_heads, next_member, intervals, flat_segs.items, vi, iv, segs);
                    locations[vi] = .{ .spill = slot };
                }
            },
            .vec128 => {
                // Full 128-bit vector registers lose their upper 64 bits across calls on AArch64
                // (AAPCS64 only preserves D8..D15) and all 128 bits on System V x86-64.
                var chosen_vreg: ?u8 = null;
                if (!iv.crosses_call) {
                    var best_mov_w: u32 = 0;
                    for (mov_edges[vi].items[0..mov_edges[vi].len]) |edge| {
                        if (edge.weight <= best_mov_w) continue;
                        const partner_r: ?u8 = switch (locations[edge.partner]) {
                            .vreg => |r| r,
                            .freg => |r| r,
                            .reg, .spill, .vspill, .unassigned => null,
                        };
                        if (partner_r) |r| {
                            const bit = @as(u32, 1) << @intCast(r);
                            if ((abi.fp_allocatable_mask & bit) != 0 and
                                canFitInBucket(fpr_head[r], next_member, intervals, flat_segs.items, iv, segs))
                            {
                                chosen_vreg = r;
                                best_mov_w = edge.weight;
                            }
                        }
                    }
                    if (chosen_vreg == null) {
                        for (abi.allocatable_fprs) |r| {
                            const bit = @as(u32, 1) << @intCast(r);
                            if ((abi.fp_callee_saved_mask & bit) != 0) continue;
                            if (canFitInBucket(fpr_head[r], next_member, intervals, flat_segs.items, iv, segs)) {
                                chosen_vreg = r;
                                break;
                            }
                        }
                    }
                    if (chosen_vreg == null) {
                        for (abi.allocatable_fprs) |r| {
                            const bit = @as(u32, 1) << @intCast(r);
                            if ((abi.fp_callee_saved_mask & bit) == 0) continue;
                            if (canFitInBucket(fpr_head[r], next_member, intervals, flat_segs.items, iv, segs)) {
                                chosen_vreg = r;
                                break;
                            }
                        }
                    }
                }
                if (chosen_vreg) |r| {
                    locations[vi] = .{ .vreg = r };
                    next_member[vi] = fpr_head[r];
                    fpr_head[r] = @intCast(vi);
                    const bit = @as(u32, 1) << @intCast(r);
                    if ((abi.fp_callee_saved_mask & bit) != 0) {
                        fp_callee_saved_used_mask |= bit;
                    } else if ((abi.fp_caller_saved_mask & bit) != 0) {
                        written_fp_caller_saved_mask |= bit;
                    }
                } else {
                    const slot = try allocSegmentSpillSlot(allocator, &vspill_heads, next_member, intervals, flat_segs.items, vi, iv, segs);
                    locations[vi] = .{ .vspill = slot };
                }
            },
        }
    }

    return .{
        .allocator = allocator,
        .locations = locations,
        .intervals = intervals,
        .segments = try flat_segs.toOwnedSlice(allocator),
        .call_points = try call_points_list.toOwnedSlice(allocator),
        .call_sites = try call_sites_list.toOwnedSlice(allocator),
        .callee_saved_used_mask = callee_saved_used_mask,
        .fp_callee_saved_used_mask = fp_callee_saved_used_mask,
        .clobbered_gpr_mask = written_caller_saved_mask & (abi.caller_saved_mask | abi.scratch_mask),
        .clobbered_fpr_mask = written_fp_caller_saved_mask & (abi.fp_caller_saved_mask | abi.fp_scratch_mask),
        .spill_slot_count = @intCast(spill_heads.items.len),
        .vec_spill_slot_count = @intCast(vspill_heads.items.len),
    };
}

/// Rematerialize any spilled single-def cheap pure value (`const_i64`, `const_f32`,
/// `const_f64`, `stack_addr`, `load_addr`) directly before each use site, removing
/// the original long-lived definition so a second RA pass eliminates its spill slot
/// and all stack `STR`/`LDR` traffic. Returns `true` if `func` was rewritten.
pub fn rematerializeSpilledDefs(
    allocator: Allocator,
    func: *MachIR.Func,
    plan: *const Plan,
) Allocator.Error!bool {
    if (plan.spill_slot_count == 0) return false;

    const vreg_count: usize = func.vreg_count;
    const remat_inst = try allocator.alloc(?MachIR.Inst, vreg_count);
    defer allocator.free(remat_inst);
    @memset(remat_inst, null);

    var found_any = false;
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (!inst.isRematerializable()) continue;
            const defs = inst.operands();
            if (defs.def_count != 1) continue;
            const d = defs.defs[0];
            const dvi = d.index();
            if (dvi < plan.intervals.len and plan.intervals[dvi].is_remat and plan.locations[dvi] == .spill) {
                remat_inst[dvi] = inst;
                found_any = true;
            }
        }
    }
    if (!found_any) return false;

    // Reusable per-instruction single-entry remap table.
    const remap_buf = try allocator.alloc(?MachIR.VReg, vreg_count);
    defer allocator.free(remap_buf);
    @memset(remap_buf, null);

    for (func.blocks.items) |*blk| {
        var new_insts: std.ArrayList(MachIR.Inst) = .empty;
        errdefer new_insts.deinit(allocator);
        try new_insts.ensureTotalCapacity(allocator, blk.insts.items.len + 8);

        for (blk.insts.items) |inst_in| {
            // Drop the original long-lived rematerializable definition.
            if (inst_in.isRematerializable()) {
                const defs = inst_in.operands();
                if (defs.def_count == 1) {
                    const dvi = defs.defs[0].index();
                    if (dvi < vreg_count and remat_inst[dvi] != null) continue;
                }
            }

            var inst = inst_in;
            const ops = inst.operands();
            var touched: [@typeInfo(@TypeOf(ops.uses)).array.len]usize = undefined;
            var touched_len: usize = 0;

            for (ops.useSlice()) |u| {
                const uvi = u.index();
                if (uvi >= vreg_count) continue;
                const orig_def = remat_inst[uvi] orelse continue;
                if (remap_buf[uvi] != null) continue; // already cloned for this inst
                const fresh = switch (func.vregClass(u)) {
                    .gpr => func.newVReg(),
                    .fpr => try func.newFReg(),
                    .vec128 => try func.newVecReg(),
                };
                try new_insts.append(allocator, orig_def.cloneRematWithDst(fresh));
                remap_buf[uvi] = fresh;
                touched[touched_len] = uvi;
                touched_len += 1;
            }
            if (touched_len > 0) {
                MachOpt.rewriteInstUses(&inst, remap_buf);
                for (touched[0..touched_len]) |uvi| remap_buf[uvi] = null;
            }
            try new_insts.append(allocator, inst);
        }

        // Rematerialize any spilled remat operand used directly by the block terminator.
        const t_uses = blk.term.uses();
        var t_touched: [@typeInfo(@TypeOf(t_uses)).array.len]usize = undefined;
        var t_touched_len: usize = 0;
        for (0..blk.term.useCount()) |k| {
            const u = t_uses[k];
            const uvi = u.index();
            if (uvi >= vreg_count) continue;
            const orig_def = remat_inst[uvi] orelse continue;
            if (remap_buf[uvi] != null) continue;
            const fresh = switch (func.vregClass(u)) {
                .gpr => func.newVReg(),
                .fpr => try func.newFReg(),
                .vec128 => try func.newVecReg(),
            };
            try new_insts.append(allocator, orig_def.cloneRematWithDst(fresh));
            remap_buf[uvi] = fresh;
            t_touched[t_touched_len] = uvi;
            t_touched_len += 1;
        }
        if (t_touched_len > 0) {
            MachOpt.rewriteTermUses(&blk.term, remap_buf);
            for (t_touched[0..t_touched_len]) |uvi| remap_buf[uvi] = null;
        }

        blk.insts.deinit(func.allocator);
        blk.insts = new_insts;
    }

    return true;
}

/// Live-range splitting around call-free hot loops: when a single-def non-remat
/// value `v` crosses a call outside a call-free natural loop `L` (disqualifying
/// caller-saved registers!) and `L` has a single clean preheader jumping to `L`'s
/// header, insert `v_loop = mov v` at the end of the preheader and rewrite uses
/// inside `L` to `v_loop` so `v_loop` can live in caller-saved registers inside `L`.
pub fn splitCallFreeLoopInvariants(
    allocator: Allocator,
    func: *MachIR.Func,
    layout: *const Schedule.Layout,
) Allocator.Error!bool {
    const b_count = func.blocks.items.len;
    const vreg_count: usize = func.vreg_count;
    if (b_count < 3 or vreg_count == 0) return false;

    // Identify unique natural loop headers present in `layout`.
    const is_hdr = try allocator.alloc(bool, b_count);
    defer allocator.free(is_hdr);
    @memset(is_hdr, false);
    var any_loop = false;
    for (layout.loop_header) |mh| {
        if (mh) |h| {
            is_hdr[h.index()] = true;
            any_loop = true;
        }
    }
    if (!any_loop) return false;

    // Count single defs, identify remat defs, and check if function has any call at all.
    const def_counts = try allocator.alloc(u32, vreg_count);
    defer allocator.free(def_counts);
    @memset(def_counts, 0);
    const def_block = try allocator.alloc(?MachIR.BlockId, vreg_count);
    defer allocator.free(def_block);
    @memset(def_block, null);
    const is_remat = try allocator.alloc(bool, vreg_count);
    defer allocator.free(is_remat);
    @memset(is_remat, false);

    for (func.params.items) |p| {
        def_counts[p.index()] +|= 1;
        def_block[p.index()] = .entry;
    }
    var func_has_call = false;
    const block_has_call = try allocator.alloc(bool, b_count);
    defer allocator.free(block_has_call);
    @memset(block_has_call, false);

    for (layout.block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        for (blk.insts.items) |inst| {
            const ops = inst.operands();
            if (ops.is_call) {
                func_has_call = true;
                block_has_call[bid.index()] = true;
            }
            for (ops.defSlice()) |d| {
                def_counts[d.index()] +|= 1;
                def_block[d.index()] = bid;
                if (inst.isRematerializable()) is_remat[d.index()] = true;
            }
        }
    }
    // Splitting around call-free loops only helps if there IS a call elsewhere in the function!
    if (!func_has_call) return false;

    const in_this_loop = try allocator.alloc(bool, b_count);
    defer allocator.free(in_this_loop);
    const used_in_loop = try allocator.alloc(u32, vreg_count);
    defer allocator.free(used_in_loop);
    const remap_buf = try allocator.alloc(?MachIR.VReg, vreg_count);
    defer allocator.free(remap_buf);

    var did_split = false;

    for (0..b_count) |h_idx| {
        if (!is_hdr[h_idx]) continue;
        const hdr: MachIR.BlockId = @fromBackingInt(@intCast(@as(u32, @intCast(h_idx))));

        // Collect blocks strictly belonging to `hdr` (including nested subloops of `hdr`).
        @memset(in_this_loop, false);
        var loop_has_call = false;
        for (layout.block_order) |bid| {
            if (layout.isInLoop(bid, hdr)) {
                in_this_loop[bid.index()] = true;
                if (block_has_call[bid.index()]) loop_has_call = true;
            }
        }
        if (loop_has_call) continue;

        // Find a unique external predecessor `pre` whose terminator is `.jump = hdr`.
        var preheader: ?MachIR.BlockId = null;
        var ext_preds: u32 = 0;
        for (layout.block_order) |bid| {
            if (in_this_loop[bid.index()]) continue;
            var succ_buf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
                if (s == hdr) {
                    ext_preds += 1;
                    if (func.blocks.items[bid.index()].term == .jump) {
                        preheader = bid;
                    }
                }
            }
        }
        if (ext_preds != 1) continue;
        const pre = preheader orelse continue;

        // Count loop-invariant uses of single-def non-remat values defined outside this loop.
        @memset(used_in_loop, 0);
        for (layout.block_order) |bid| {
            if (!in_this_loop[bid.index()]) continue;
            const blk = &func.blocks.items[bid.index()];
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                for (ops.useSlice()) |u| {
                    const uvi = u.index();
                    if (uvi < vreg_count) used_in_loop[uvi] +|= 1;
                }
            }
            const t_uses = blk.term.uses();
            for (0..blk.term.useCount()) |k| {
                const uvi = t_uses[k].index();
                if (uvi < vreg_count) used_in_loop[uvi] +|= 1;
            }
        }

        // Split up to 6 heavily used loop-invariant values at `pre`.
        @memset(remap_buf, null);
        var split_cnt: usize = 0;
        for (0..vreg_count) |vi| {
            if (split_cnt >= 6) break;
            if (used_in_loop[vi] == 0) continue;
            if (def_counts[vi] != 1 or is_remat[vi]) continue;
            const db = def_block[vi] orelse continue;
            if (in_this_loop[db.index()]) continue;
            // Only split if `db != pre` (or `pre` itself contains a call) so we actually
            // separate the loop use from an external call!
            if (db == pre and !block_has_call[pre.index()]) continue;

            const old_vr: MachIR.VReg = @fromBackingInt(@intCast(@as(u32, @intCast(vi))));
            const cls = func.vregClass(old_vr);
            if (cls == .vec128) continue;
            const fresh = switch (cls) {
                .gpr => func.newVReg(),
                .fpr => try func.newFReg(),
                .vec128 => unreachable, // skipped above
            };
            const mov_inst: MachIR.Inst = switch (cls) {
                .gpr => .{ .mov = .{ .dst = fresh, .src = old_vr } },
                .fpr => .{ .fmov = .{ .dst = fresh, .src = old_vr } },
                .vec128 => unreachable, // skipped above
            };
            try func.blocks.items[pre.index()].insts.append(func.allocator, mov_inst);
            remap_buf[vi] = fresh;
            split_cnt += 1;
        }

        if (split_cnt > 0) {
            did_split = true;
            for (layout.block_order) |bid| {
                if (!in_this_loop[bid.index()]) continue;
                const blk = &func.blocks.items[bid.index()];
                for (blk.insts.items) |*inst| {
                    MachOpt.rewriteInstUses(inst, remap_buf);
                }
                MachOpt.rewriteTermUses(&blk.term, remap_buf);
            }
        }
    }

    return did_split;
}

/// Z3 #329: Post-RegAlloc spilled loop-invariant live-range splitter.
/// When a globally-spilled VReg (e.g. live across a high-pressure outer loop like `nbody_f64`'s
/// `i`-loop) is used as a loop-invariant operand inside a low-pressure call-free inner loop
/// (`pos`-loop, `dict_100k` probe loop), split it with a preheader reload `mov fresh, old`
/// (creating a fresh edge-split preheader block when `pre.term != .jump`) so the subsequent
/// re-allocation keeps `fresh` in a free physical register throughout the inner loop.
pub fn splitSpilledLoopInvariants(
    allocator: Allocator,
    func: *MachIR.Func,
    layout: *const Schedule.Layout,
    plan: *const Plan,
) Allocator.Error!bool {
    const b_count = func.blocks.items.len;
    const vreg_count: usize = func.vreg_count;
    if (plan.spill_slot_count == 0 or b_count < 2 or vreg_count == 0) return false;

    const is_hdr = try allocator.alloc(bool, b_count);
    defer allocator.free(is_hdr);
    @memset(is_hdr, false);
    var any_loop = false;
    for (layout.loop_header) |mh| {
        if (mh) |h| {
            if (!func.blocks.items[h.index()].is_cold) {
                is_hdr[h.index()] = true;
                any_loop = true;
            }
        }
    }
    if (!any_loop) return false;

    const in_this_loop = try allocator.alloc(bool, b_count);
    defer allocator.free(in_this_loop);
    const def_in_loop = try allocator.alloc(bool, vreg_count);
    defer allocator.free(def_in_loop);
    const used_in_loop = try allocator.alloc(u32, vreg_count);
    defer allocator.free(used_in_loop);
    const seen_in_loop = try allocator.alloc(bool, vreg_count);
    defer allocator.free(seen_in_loop);
    const remap_buf = try allocator.alloc(?MachIR.VReg, vreg_count);
    defer allocator.free(remap_buf);

    var did_split = false;

    for (0..b_count) |h_idx| {
        if (!is_hdr[h_idx]) continue;
        const hdr: MachIR.BlockId = @fromBackingInt(@as(u32, @intCast(h_idx)));

        @memset(in_this_loop, false);
        var loop_has_call = false;
        var loop_blk_cnt: usize = 0;
        for (layout.block_order) |bid| {
            if (layout.isInLoop(bid, hdr)) {
                in_this_loop[bid.index()] = true;
                loop_blk_cnt += 1;
                for (func.blocks.items[bid.index()].insts.items) |inst| {
                    if (inst.operands().is_call) {
                        loop_has_call = true;
                        break;
                    }
                }
                if (loop_has_call) break;
            }
        }
        if (loop_has_call or loop_blk_cnt == 0) continue;

        // Require a unique external predecessor `pre -> hdr` (non-jump_table, no trap edges into `hdr`).
        var preheader: ?MachIR.BlockId = null;
        var ext_preds: u32 = 0;
        for (layout.block_order) |bid| {
            const bi = bid.index();
            if (in_this_loop[bi]) continue;
            const blk = &func.blocks.items[bi];
            var succ_buf: [2]MachIR.BlockId = undefined;
            for (func.termSuccs(blk.term, &succ_buf)) |s| {
                if (s == hdr) {
                    ext_preds += 1;
                    preheader = bid;
                }
            }
            if (blk.term == .jump_table) {
                const jt = blk.term.jump_table;
                for (func.jump_table_targets.items[jt.targets_start .. jt.targets_start + jt.targets_len + 1]) |s| {
                    if (s == hdr) ext_preds += 2;
                }
            }
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (blk.insts.items) |inst| {
                for (inst.trapBlocks(&tb_buf)) |tb| {
                    if (tb == hdr) ext_preds += 2;
                }
            }
        }
        if (ext_preds != 1) continue;
        const pre = preheader orelse continue;
        if (func.blocks.items[pre.index()].term == .jump_table) continue;

        // Measure distinct live/touched VRegs in `L` and find spilled loop-invariant uses.
        @memset(def_in_loop, false);
        @memset(used_in_loop, 0);
        @memset(seen_in_loop, false);
        var distinct_gpr: u32 = 0;
        var distinct_fpr: u32 = 0;
        for (layout.block_order) |bid| {
            if (!in_this_loop[bid.index()]) continue;
            const blk = &func.blocks.items[bid.index()];
            for (blk.insts.items) |inst| {
                const ops = inst.operands();
                for (ops.defSlice()) |d| {
                    const di = d.index();
                    if (di < vreg_count) {
                        def_in_loop[di] = true;
                        if (!seen_in_loop[di]) {
                            seen_in_loop[di] = true;
                            switch (func.vregClass(d)) {
                                .gpr => distinct_gpr += 1,
                                .fpr => distinct_fpr += 1,
                                .vec128 => {},
                            }
                        }
                    }
                }
                for (ops.useSlice()) |u| {
                    const ui = u.index();
                    if (ui < vreg_count) {
                        used_in_loop[ui] +|= 1;
                        if (!seen_in_loop[ui]) {
                            seen_in_loop[ui] = true;
                            switch (func.vregClass(u)) {
                                .gpr => distinct_gpr += 1,
                                .fpr => distinct_fpr += 1,
                                .vec128 => {},
                            }
                        }
                    }
                }
            }
            const t_uses = blk.term.uses();
            for (0..blk.term.useCount()) |k| {
                const u = t_uses[k];
                const ui = u.index();
                if (ui < vreg_count) {
                    used_in_loop[ui] +|= 1;
                    if (!seen_in_loop[ui]) {
                        seen_in_loop[ui] = true;
                        switch (func.vregClass(u)) {
                            .gpr => distinct_gpr += 1,
                            .fpr => distinct_fpr += 1,
                            .vec128 => {},
                        }
                    }
                }
            }
        }

        // Only split spilled invariants when `L` has comfortable register headroom so the reloaded
        // fresh VReg stays in a register without causing cascading spills inside `L`.
        const max_gpr_splits: u32 = if (distinct_gpr < 20) @min(@as(u32, 6), 20 - distinct_gpr) else 0;
        const max_fpr_splits: u32 = if (distinct_fpr < 24) @min(@as(u32, 6), 24 - distinct_fpr) else 0;
        if (max_gpr_splits == 0 and max_fpr_splits == 0) continue;

        // Collect spilled loop-invariant candidates.
        const Cand = struct { vi: usize, uses: u32, is_fpr: bool };
        var cands: [12]Cand = undefined;
        var cand_cnt: usize = 0;
        for (0..vreg_count) |vi| {
            if (used_in_loop[vi] == 0 or def_in_loop[vi]) continue;
            const vr: MachIR.VReg = @fromBackingInt(@as(u32, @intCast(vi)));
            if (plan.locationOf(vr) != .spill) continue;
            const cls = func.vregClass(vr);
            if (cls == .vec128) continue;
            if (cls == .gpr and max_gpr_splits == 0) continue;
            if (cls == .fpr and max_fpr_splits == 0) continue;
            if (cand_cnt < cands.len) {
                cands[cand_cnt] = .{ .vi = vi, .uses = used_in_loop[vi], .is_fpr = cls == .fpr };
                cand_cnt += 1;
            }
        }
        if (cand_cnt == 0) continue;

        // Sort candidates by descending use count inside `L`.
        for (0..cand_cnt) |i| {
            var best = i;
            for (i + 1..cand_cnt) |j| {
                if (cands[j].uses > cands[best].uses) best = j;
            }
            if (best != i) {
                const tmp = cands[i];
                cands[i] = cands[best];
                cands[best] = tmp;
            }
        }

        var gpr_done: u32 = 0;
        var fpr_done: u32 = 0;
        var chosen: [12]Cand = undefined;
        var chosen_cnt: usize = 0;
        for (cands[0..cand_cnt]) |c| {
            if (c.is_fpr) {
                if (fpr_done >= max_fpr_splits) continue;
                fpr_done += 1;
            } else {
                if (gpr_done >= max_gpr_splits) continue;
                gpr_done += 1;
            }
            chosen[chosen_cnt] = c;
            chosen_cnt += 1;
        }
        if (chosen_cnt == 0) continue;

        // Determine preheader block, edge-splitting `pre -> new_pre -> hdr` when `pre.term != .jump`.
        var init_pre = pre;
        if (func.blocks.items[pre.index()].term != .jump or func.blocks.items[pre.index()].term.jump != hdr) {
            const new_pre = try func.newBlock(false);
            func.blocks.items[new_pre.index()].term = .{ .jump = hdr };
            switch (func.blocks.items[pre.index()].term) {
                .jump => |*t| if (t.* == hdr) {
                    t.* = new_pre;
                },
                .branch_nz => |*b| {
                    if (b.if_nonzero == hdr) b.if_nonzero = new_pre;
                    if (b.if_zero == hdr) b.if_zero = new_pre;
                },
                .branch_cmp => |*b| {
                    if (b.if_true == hdr) b.if_true = new_pre;
                    if (b.if_false == hdr) b.if_false = new_pre;
                },
                .branch_cmp_imm => |*b| {
                    if (b.if_true == hdr) b.if_true = new_pre;
                    if (b.if_false == hdr) b.if_false = new_pre;
                },
                .branch_bit => |*b| {
                    if (b.if_set == hdr) b.if_set = new_pre;
                    if (b.if_clear == hdr) b.if_clear = new_pre;
                },
                .branch_fcmp => |*b| {
                    if (b.if_true == hdr) b.if_true = new_pre;
                    if (b.if_false == hdr) b.if_false = new_pre;
                },
                .jump_table, .ret, .tail_call, .trap => unreachable, // guarded above
            }
            init_pre = new_pre;
        }

        @memset(remap_buf, null);
        for (chosen[0..chosen_cnt]) |c| {
            const old_vr: MachIR.VReg = @fromBackingInt(@as(u32, @intCast(c.vi)));
            const fresh = if (c.is_fpr) try func.newFReg() else func.newVReg();
            const mov_inst: MachIR.Inst = if (c.is_fpr)
                .{ .fmov = .{ .dst = fresh, .src = old_vr } }
            else
                .{ .mov = .{ .dst = fresh, .src = old_vr } };
            try func.blocks.items[init_pre.index()].insts.append(func.allocator, mov_inst);
            remap_buf[c.vi] = fresh;
        }

        did_split = true;
        for (layout.block_order) |bid| {
            if (!in_this_loop[bid.index()]) continue;
            const blk = &func.blocks.items[bid.index()];
            for (blk.insts.items) |*inst| {
                MachOpt.rewriteInstUses(inst, remap_buf);
            }
            MachOpt.rewriteTermUses(&blk.term, remap_buf);
        }
    }

    return did_split;
}

fn blockWeight(depth: u16, is_cold: bool) u32 {
    if (is_cold) return 1;
    return switch (depth) {
        0 => 10,
        1 => 100,
        2 => 1000,
        3 => 10000,
        else => 100000,
    };
}

/// Return true iff any segment in `segs` strictly spans `point` (`seg.start < point < seg.end`).
pub fn segmentsCrossPoint(segs: []const LiveSeg, point: u32) bool {
    for (segs) |s| {
        if (s.start < point and point < s.end) return true;
        if (s.start >= point) return false;
    }
    return false;
}

/// Return true iff sorted disjoint segment slices `a` and `b` share any program point.
pub fn segmentsOverlap(a: []const LiveSeg, b: []const LiveSeg) bool {
    var ia: usize = 0;
    var ib: usize = 0;
    while (ia < a.len and ib < b.len) {
        if (a[ia].start <= b[ib].end and b[ib].start <= a[ia].end) return true;
        if (a[ia].end < b[ib].end) {
            ia += 1;
        } else {
            ib += 1;
        }
    }
    return false;
}

fn allocSegmentSpillSlot(
    allocator: Allocator,
    heads: *std.ArrayList(u32),
    next_member: []u32,
    intervals: []const Interval,
    all_segs: []const LiveSeg,
    vi: usize,
    cand_iv: Interval,
    cand_segs: []const LiveSeg,
) Allocator.Error!u32 {
    const no_node: u32 = std.math.maxInt(u32);
    for (heads.items, 0..) |head, si| {
        var conflict = false;
        var cur = head;
        while (cur != no_node) : (cur = next_member[cur]) {
            const other_iv = intervals[cur];
            if (other_iv.seg_len == 0) continue;
            if (cand_iv.start > other_iv.end or other_iv.start > cand_iv.end) continue;
            const other_segs = all_segs[other_iv.seg_start..][0..other_iv.seg_len];
            if (segmentsOverlap(cand_segs, other_segs)) {
                conflict = true;
                break;
            }
        }
        if (!conflict) {
            next_member[vi] = head;
            heads.items[si] = @intCast(vi);
            return @intCast(si);
        }
    }
    const slot: u32 = @intCast(heads.items.len);
    next_member[vi] = no_node;
    try heads.append(allocator, @intCast(vi));
    return slot;
}
