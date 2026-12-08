//! Deterministic loop-aware block layout (loop-contiguous RPO with cold-trap
//! outlining) and latency/pressure-aware intra-block instruction scheduling for `MachIR`.
//!
//! Properties:
//! - Computes exact dominators (Cooper-Harvey-Kennedy iterative algorithm) and
//!   natural loop nesting depths on the reachable `MachIR` CFG.
//! - Orders hot blocks in loop-contiguous Reverse Post-Order so every natural
//!   loop's blocks stay contiguous in instruction cache and exit blocks never
//!   split a loop or create false call-crossing live ranges.
//! - Sinks cold blocks (`is_cold == true`) to the very end of the function.
//! - Performs dependency-preserving, latency- and pressure-aware list scheduling
//!   over pure instruction regions within each basic block.

const std = @import("std");
const MachIR = @import("MachIR.zig");
const Allocator = std.mem.Allocator;

/// Deterministic emission layout and loop metadata produced by `orderBlocks`.
pub const Layout = struct {
    /// Deterministic emission order of all reachable blocks (hot loop-contiguous RPO first, cold last).
    block_order: []MachIR.BlockId,
    /// Natural loop nesting depth per block (indexed by `BlockId.index()`).
    loop_depth: []u16,
    /// Innermost natural loop header per block (indexed by `BlockId.index()`), or `null` outside loops.
    loop_header: []?MachIR.BlockId,
    /// Strictly enclosing outer loop header for each loop header (indexed by `BlockId.index()`), or `null` if outermost.
    loop_parent: []?MachIR.BlockId,

    /// Return true iff `bid` belongs to the natural loop headed by `hdr` (including nested subloops).
    pub fn isInLoop(self: *const Layout, bid: MachIR.BlockId, hdr: MachIR.BlockId) bool {
        var cur = self.loop_header[bid.index()];
        while (cur) |lh| {
            if (lh == hdr) return true;
            cur = self.loop_parent[lh.index()];
        }
        return false;
    }

    /// Release all memory owned by this layout.
    pub fn deinit(self: *Layout, allocator: Allocator) void {
        allocator.free(self.block_order);
        allocator.free(self.loop_depth);
        allocator.free(self.loop_header);
        allocator.free(self.loop_parent);
    }
};

const no_rpo: u32 = std.math.maxInt(u32);

/// Compute exact natural loop depths and deterministic loop-contiguous RPO
/// (hot first, cold last) block order from `MachIR.Func`.
pub fn orderBlocks(allocator: Allocator, func: *const MachIR.Func) Allocator.Error!Layout {
    const n = func.blocks.items.len;
    if (n == 0) {
        return .{
            .block_order = &.{},
            .loop_depth = &.{},
            .loop_header = &.{},
            .loop_parent = &.{},
        };
    }

    const loop_depth = try allocator.alloc(u16, n);
    errdefer allocator.free(loop_depth);
    @memset(loop_depth, 0);

    const loop_header = try allocator.alloc(?MachIR.BlockId, n);
    errdefer allocator.free(loop_header);
    @memset(loop_header, null);

    const loop_parent = try allocator.alloc(?MachIR.BlockId, n);
    errdefer allocator.free(loop_parent);
    @memset(loop_parent, null);

    // 1. Discover all reachable blocks (including cold trap targets referenced by checked ops)
    //    and compute iterative DFS post-order over CFG terminator edges for RPO + dominators.
    const cfg_visited = try allocator.alloc(bool, n);
    defer allocator.free(cfg_visited);
    @memset(cfg_visited, false);

    const Frame = struct {
        bid: MachIR.BlockId,
        next_child: u32,
    };
    var dfs_stack: std.ArrayList(Frame) = .empty;
    defer dfs_stack.deinit(allocator);
    var postorder: std.ArrayList(MachIR.BlockId) = .empty;
    defer postorder.deinit(allocator);

    cfg_visited[0] = true;
    try dfs_stack.append(allocator, .{ .bid = .entry, .next_child = 0 });
    while (dfs_stack.items.len > 0) {
        const top = &dfs_stack.items[dfs_stack.items.len - 1];
        const blk = &func.blocks.items[top.bid.index()];
        var succ_buf: [2]MachIR.BlockId = undefined;
        const succs = func.termSuccs(blk.term, &succ_buf);

        // Prefer visiting cold successors first in DFS so hot successors finish earlier
        // in postorder -> appear FIRST in Reverse Post-Order!
        const sc = succs.len;
        const swap_two = sc == 2 and !func.blocks.items[succs[0].index()].is_cold and func.blocks.items[succs[1].index()].is_cold;

        var pushed = false;
        while (top.next_child < sc) {
            const idx = if (swap_two) 1 - top.next_child else top.next_child;
            const child = succs[idx];
            top.next_child += 1;
            if (!cfg_visited[child.index()]) {
                cfg_visited[child.index()] = true;
                try dfs_stack.append(allocator, .{ .bid = child, .next_child = 0 });
                pushed = true;
                break;
            }
        }
        if (!pushed) {
            try postorder.append(allocator, top.bid);
            _ = dfs_stack.pop();
        }
    }

    const rpo_len = postorder.items.len;
    const rpo = try allocator.alloc(MachIR.BlockId, rpo_len);
    defer allocator.free(rpo);
    const rpo_idx = try allocator.alloc(u32, n);
    defer allocator.free(rpo_idx);
    @memset(rpo_idx, no_rpo);
    for (0..rpo_len) |i| {
        const bid = postorder.items[rpo_len - 1 - i];
        rpo[i] = bid;
        rpo_idx[bid.index()] = @intCast(i);
    }

    // 2. Build CSR predecessor lists over reachable CFG edges.
    const pred_counts = try allocator.alloc(u32, rpo_len);
    defer allocator.free(pred_counts);
    @memset(pred_counts, 0);
    var total_edges: usize = 0;
    for (rpo) |bid| {
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
            const sr = rpo_idx[s.index()];
            if (sr != no_rpo) {
                pred_counts[sr] += 1;
                total_edges += 1;
            }
        }
    }
    const pred_offs = try allocator.alloc(u32, rpo_len + 1);
    defer allocator.free(pred_offs);
    pred_offs[0] = 0;
    for (0..rpo_len) |i| pred_offs[i + 1] = pred_offs[i] + pred_counts[i];
    const pred_fill = try allocator.alloc(u32, rpo_len);
    defer allocator.free(pred_fill);
    @memcpy(pred_fill, pred_offs[0..rpo_len]);
    const preds = try allocator.alloc(u32, total_edges);
    defer allocator.free(preds);
    for (rpo, 0..) |bid, ur| {
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
            const sr = rpo_idx[s.index()];
            if (sr != no_rpo) {
                preds[pred_fill[sr]] = @intCast(ur);
                pred_fill[sr] += 1;
            }
        }
    }

    // 3. Exact Cooper-Harvey-Kennedy iterative immediate dominators (indexed in RPO).
    const idom = try allocator.alloc(u32, rpo_len);
    defer allocator.free(idom);
    @memset(idom, no_rpo);
    if (rpo_len > 0) idom[0] = 0;

    const domHelpers = struct {
        fn intersect(dom: []const u32, a_in: u32, b_in: u32) u32 {
            var f1 = a_in;
            var f2 = b_in;
            while (f1 != f2) {
                while (f1 > f2) f1 = dom[f1];
                while (f2 > f1) f2 = dom[f2];
            }
            return f1;
        }
        fn dominates(dom: []const u32, h: u32, u_in: u32) bool {
            var cur = u_in;
            while (true) {
                if (cur == h) return true;
                if (cur == 0 or cur == no_rpo) return false;
                cur = dom[cur];
            }
        }
    };

    var dom_changed = true;
    while (dom_changed) {
        dom_changed = false;
        for (1..rpo_len) |i| {
            var new_idom: u32 = no_rpo;
            for (preds[pred_offs[i]..pred_offs[i + 1]]) |p| {
                if (idom[p] == no_rpo) continue;
                new_idom = if (new_idom == no_rpo) p else domHelpers.intersect(idom, p, new_idom);
            }
            if (new_idom != idom[i]) {
                idom[i] = new_idom;
                dom_changed = true;
            }
        }
    }

    // 4. Discover natural loops from all backedges `u -> h` where `h` dominates `u`.
    //    Deduplicate per loop header `h` so multi-latch loops only count once for depth.
    const is_header = try allocator.alloc(bool, rpo_len);
    defer allocator.free(is_header);
    @memset(is_header, false);
    for (rpo, 0..) |bid, ur| {
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
            const hr = rpo_idx[s.index()];
            if (hr != no_rpo and domHelpers.dominates(idom, hr, @intCast(ur))) {
                is_header[hr] = true;
            }
        }
    }

    const in_loop = try allocator.alloc(bool, rpo_len);
    defer allocator.free(in_loop);
    var loop_work: std.ArrayList(u32) = .empty;
    defer loop_work.deinit(allocator);

    // Process headers from outermost (smallest RPO) to innermost (largest RPO)
    // so `loop_header[b]` naturally records the innermost enclosing header.
    for (0..rpo_len) |hr| {
        if (!is_header[hr]) continue;
        @memset(in_loop, false);
        in_loop[hr] = true;
        loop_work.clearRetainingCapacity();

        for (preds[pred_offs[hr]..pred_offs[hr + 1]]) |p| {
            if (domHelpers.dominates(idom, @intCast(hr), p) and !in_loop[p]) {
                in_loop[p] = true;
                try loop_work.append(allocator, p);
            }
        }
        while (loop_work.pop()) |cur| {
            for (preds[pred_offs[cur]..pred_offs[cur + 1]]) |p| {
                if (!in_loop[p]) {
                    in_loop[p] = true;
                    try loop_work.append(allocator, p);
                }
            }
        }

        const header_bid = rpo[hr];
        // Because headers are processed outermost-to-innermost (dominators always precede
        // dominated blocks in RPO), `loop_header[header_bid]` currently holds this loop's
        // immediate enclosing parent header (or `null` if outermost).
        loop_parent[header_bid.index()] = loop_header[header_bid.index()];
        for (0..rpo_len) |br| {
            if (in_loop[br]) {
                const bid = rpo[br];
                loop_depth[bid.index()] +|= 1;
                loop_header[bid.index()] = header_bid;
            }
        }
    }

    // 5. Loop-contiguous RPO layout: emit hot blocks keeping every loop's hot body
    //    strictly contiguous before any exit block, then append all cold blocks
    //    (including cold trap targets reachable only via checked-op `trap_block`).
    var hot: std.ArrayList(MachIR.BlockId) = .empty;
    defer hot.deinit(allocator);
    var cold: std.ArrayList(MachIR.BlockId) = .empty;
    defer cold.deinit(allocator);

    const emitted = try allocator.alloc(bool, n);
    defer allocator.free(emitted);
    @memset(emitted, false);

    // Ready frontier of hot blocks discovered from already-emitted blocks.
    var ready: std.ArrayList(u32) = .empty;
    defer ready.deinit(allocator);
    const in_ready = try allocator.alloc(bool, rpo_len);
    defer allocator.free(in_ready);
    @memset(in_ready, false);

    const headerMatchDepth = struct {
        fn check(lh: []const ?MachIR.BlockId, lp: []const ?MachIR.BlockId, ld: []const u16, bid: MachIR.BlockId, active_hdr: ?MachIR.BlockId) u32 {
            if (active_hdr) |ah| {
                if (lh[bid.index()] == ah) return 1000 + ld[bid.index()];
                // Inner loop nested inside `active_hdr`: walk strictly enclosing parent headers.
                var cur = lh[bid.index()];
                while (cur) |h| {
                    if (h == ah) return 2000 + ld[bid.index()];
                    cur = lp[h.index()];
                }
            }
            return ld[bid.index()];
        }
    }.check;

    if (rpo_len > 0) {
        in_ready[0] = true;
        try ready.append(allocator, 0);
    }

    var current_header: ?MachIR.BlockId = null;
    while (ready.items.len > 0) {
        // Pick the best ready hot block:
        //   1. Prefer blocks inside the currently active loop (innermost loops first)
        //      so loop bodies stay strictly contiguous and exit blocks come AFTER loops.
        //   2. Tie-break by smallest RPO index (preserves natural top-down flow).
        var best_pos: usize = 0;
        var best_score: u32 = 0;
        var best_rpo: u32 = no_rpo;
        for (ready.items, 0..) |rr, ri| {
            const bid = rpo[rr];
            const score = headerMatchDepth(loop_header, loop_parent, loop_depth, bid, current_header);
            if (score > best_score or (score == best_score and rr < best_rpo)) {
                best_score = score;
                best_rpo = rr;
                best_pos = ri;
            }
        }
        const chosen_rpo = ready.orderedRemove(best_pos);
        const bid = rpo[chosen_rpo];
        if (emitted[bid.index()]) continue;
        emitted[bid.index()] = true;
        try hot.append(allocator, bid);
        current_header = loop_header[bid.index()];

        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(func.blocks.items[bid.index()].term, &succ_buf)) |s| {
            const sr = rpo_idx[s.index()];
            if (sr != no_rpo and !emitted[s.index()] and !in_ready[sr]) {
                if (!func.blocks.items[s.index()].is_cold) {
                    in_ready[sr] = true;
                    try ready.append(allocator, sr);
                }
            }
        }
    }

    // Any remaining reachable non-cold blocks (e.g. only reachable via cold edges)
    // and all cold blocks (plus trap targets referenced by checked ops).
    for (rpo) |bid| {
        if (!emitted[bid.index()] and !func.blocks.items[bid.index()].is_cold) {
            emitted[bid.index()] = true;
            try hot.append(allocator, bid);
        }
    }
    for (rpo) |bid| {
        if (!emitted[bid.index()]) {
            emitted[bid.index()] = true;
            try cold.append(allocator, bid);
        }
    }

    // Discover trap blocks reachable only from checked instructions (`trapBlocks`).
    var trap_scan_idx: usize = 0;
    const hot_len = hot.items.len;
    while (trap_scan_idx < hot_len + cold.items.len) : (trap_scan_idx += 1) {
        const bid = if (trap_scan_idx < hot_len) hot.items[trap_scan_idx] else cold.items[trap_scan_idx - hot_len];
        const blk = &func.blocks.items[bid.index()];
        for (blk.insts.items) |inst| {
            var tb_buf: [2]MachIR.BlockId = undefined;
            for (inst.trapBlocks(&tb_buf)) |tb| {
                if (!emitted[tb.index()]) {
                    emitted[tb.index()] = true;
                    try cold.append(allocator, tb);
                }
            }
        }
        var succ_buf: [2]MachIR.BlockId = undefined;
        for (func.termSuccs(blk.term, &succ_buf)) |s| {
            if (!emitted[s.index()]) {
                emitted[s.index()] = true;
                try cold.append(allocator, s);
            }
        }
    }

    const total = hot.items.len + cold.items.len;
    const out = try allocator.alloc(MachIR.BlockId, total);
    @memcpy(out[0..hot.items.len], hot.items);
    @memcpy(out[hot.items.len..], cold.items);
    return .{
        .block_order = out,
        .loop_depth = loop_depth,
        .loop_header = loop_header,
        .loop_parent = loop_parent,
    };
}

/// Latency- and register-pressure-aware intra-block list scheduling over pure
/// instruction regions in `func`. Preserves all RAW/WAR/WAW VReg dependencies
/// and never crosses side-effecting or memory/trap barriers.
pub fn scheduleInstructions(func: *MachIR.Func, block_order: []const MachIR.BlockId) void {
    const max_region: usize = 48;

    for (block_order) |bid| {
        const blk = &func.blocks.items[bid.index()];
        if (blk.is_cold or blk.insts.items.len < 4) continue;

        const insts = blk.insts.items;
        var reg_start: usize = 0;
        while (reg_start < insts.len) {
            if (!isSchedulablePure(insts[reg_start])) {
                reg_start += 1;
                continue;
            }
            var reg_end = reg_start + 1;
            while (reg_end < insts.len and (reg_end - reg_start) < max_region and isSchedulablePure(insts[reg_end])) {
                reg_end += 1;
            }
            const len = reg_end - reg_start;
            if (len >= 3) {
                schedulePureRegion(insts[reg_start..reg_end]);
            }
            reg_start = reg_end;
        }
    }
}

fn isSchedulablePure(inst: MachIR.Inst) bool {
    return inst.isPure();
}

fn schedulePureRegion(region: []MachIR.Inst) void {
    const n = region.len;
    std.debug.assert(n <= 48);

    // Exact RAW/WAR/WAW dependency matrix over `region` (`dep_mask[j]` has bit `i`
    // set if instruction `i < j` must precede `j`).
    var pred_mask: [48]u64 = @splat(0);
    var succ_mask: [48]u64 = @splat(0);
    var rem_preds: [48]u8 = @splat(0);
    var lat: [48]u16 = @splat(1);
    var height: [48]u16 = @splat(0);
    var orig: [48]MachIR.Inst = undefined;
    var ops_cache: [48]MachIR.Inst.Operands = undefined;
    var last_local_use: [48]u64 = @splat(0);

    for (0..n) |i| {
        orig[i] = region[i];
        ops_cache[i] = region[i].operands();
        lat[i] = region[i].latency();
    }

    // Build exact RAW, WAW, and WAR edges between every pair `i < j`.
    for (0..n) |i| {
        const defs_i = ops_cache[i].defSlice();
        const uses_i = ops_cache[i].useSlice();
        for (i + 1..n) |j| {
            const defs_j = ops_cache[j].defSlice();
            const uses_j = ops_cache[j].useSlice();
            var dep = false;

            // RAW: `i` defines something `j` uses.
            for (defs_i) |d| {
                for (uses_j) |u| {
                    if (d == u) {
                        dep = true;
                        break;
                    }
                }
                if (dep) break;
            }
            // WAW: `i` and `j` define the same VReg.
            if (!dep) {
                for (defs_i) |di| {
                    for (defs_j) |dj| {
                        if (di == dj) {
                            dep = true;
                            break;
                        }
                    }
                    if (dep) break;
                }
            }
            // WAR: `i` uses something `j` overwrites.
            if (!dep) {
                for (uses_i) |u| {
                    for (defs_j) |d| {
                        if (u == d) {
                            dep = true;
                            break;
                        }
                    }
                    if (dep) break;
                }
            }
            // Keep upper float lane extracts before lane-0 extracts from the same vector so
            // `src` dies at lane 0 and RegAlloc can coalesce `dst == src` with zero `fmov`s.
            if (!dep and orig[i] == .vextract_lane and orig[j] == .vextract_lane) {
                const ei = orig[i].vextract_lane;
                const ej = orig[j].vextract_lane;
                if (ei.src == ej.src and ei.kind.isFloat() and ej.kind.isFloat() and ei.lane > 0 and ej.lane == 0) {
                    dep = true;
                }
            }
            if (dep) {
                pred_mask[j] |= (@as(u64, 1) << @intCast(i));
                succ_mask[i] |= (@as(u64, 1) << @intCast(j));
                rem_preds[j] += 1;
            }
        }
    }

    // Track which instructions are the final intra-region user of a def from `i`
    // so pressure-aware selection can immediately free dead local temps.
    for (0..n) |i| {
        for (ops_cache[i].defSlice()) |d| {
            var last_u: ?usize = null;
            var redefined = false;
            for (i + 1..n) |j| {
                for (ops_cache[j].useSlice()) |u| {
                    if (u == d) last_u = j;
                }
                for (ops_cache[j].defSlice()) |dj| {
                    if (dj == d) {
                        redefined = true;
                        break;
                    }
                }
                if (redefined) break;
            }
            if (last_u) |lu| {
                last_local_use[lu] |= (@as(u64, 1) << @intCast(i));
            }
        }
    }

    // Critical-path height (backward DP).
    var bi: usize = n;
    while (bi > 0) {
        bi -= 1;
        var best_s: u16 = 0;
        var sm = succ_mask[bi];
        while (sm != 0) {
            const s: usize = @ctz(sm);
            sm &= sm - 1;
            if (height[s] > best_s) best_s = height[s];
        }
        height[bi] = lat[bi] + best_s;
    }

    // List scheduling balancing critical-path latency hiding vs live-temp pressure.
    var scheduled: [48]bool = @splat(false);
    var ready_time: [48]u16 = @splat(0);
    var out_idx: usize = 0;
    var cycle: u16 = 0;
    var live_local_defs: u64 = 0;
    const pressure_limit: u32 = 8;

    while (out_idx < n) {
        const cur_pressure: u32 = @popCount(live_local_defs);
        var best: ?usize = null;
        var best_score: i32 = std.math.minInt(i32);

        for (0..n) |i| {
            if (scheduled[i] or rem_preds[i] != 0) continue;
            const kills: i32 = @intCast(@popCount(last_local_use[i] & live_local_defs));
            const defs_c: i32 = @intCast(ops_cache[i].def_count);
            const delta_pressure: i32 = defs_c - kills;
            const stall: i32 = if (ready_time[i] > cycle) @intCast(ready_time[i] - cycle) else 0;
            // Cheap zero-operand defs (`const_i64`, `stack_addr`, etc.) should be deferred
            // until their consumers are close so they do not bloat register pressure.
            const zero_op_penalty: i32 = if (orig[i].isRematerializable()) -6 else 0;

            var score: i32 = @as(i32, height[i]) * 4 - stall * 8 + zero_op_penalty;
            if (cur_pressure >= pressure_limit) {
                score -= delta_pressure * 16;
            } else {
                score -= delta_pressure * 2;
            }

            if (best == null or score > best_score) {
                best = i;
                best_score = score;
            }
        }

        const pick = best.?;
        scheduled[pick] = true;
        region[out_idx] = orig[pick];
        out_idx += 1;

        if (ready_time[pick] > cycle) cycle = ready_time[pick];
        const finish_cycle = cycle + lat[pick];
        cycle += 1;

        // Update live local defs mask.
        live_local_defs &= ~last_local_use[pick];
        if (ops_cache[pick].def_count > 0 and succ_mask[pick] != 0) {
            live_local_defs |= (@as(u64, 1) << @intCast(pick));
        }

        var sm = succ_mask[pick];
        while (sm != 0) {
            const s: usize = @ctz(sm);
            sm &= sm - 1;
            rem_preds[s] -= 1;
            if (finish_cycle > ready_time[s]) ready_time[s] = finish_cycle;
        }
    }
}
