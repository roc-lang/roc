//! Bridge between the shared dev object/JIT driver (`LirCodeGen`) and the
//! optimizing native `MachIR` backend (`LirToMach -> MachOpt -> Schedule -> RegAlloc -> EmitPipeline`).
//!
//! Keeps `src/backend/dev/LirCodeGen.zig` surgical by hosting:
//! - Bottom-up IPRA call-graph ordering (`computeBottomUpProcOrder`)
//! - Structural eligibility checking (`isPureScalarNativePipelineEligible`)
//! - `MachIR` lowering, relocation/patch wiring, and SEH/unwind registration (`compileProcWithNativeMachPipeline`)
//! - AArch64 zero-frame / shrinkwrapped RC helper fast paths (`tryEmitAArch64ShrinkwrapRcHelper`)

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const builtins = @import("builtins");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");

const MachIR = @import("MachIR.zig");
const NativeEmitPipeline = @import("EmitPipeline.zig");
const NativeLirToMach = @import("LirToMach.zig");
const NativeRegAlloc = @import("RegAlloc.zig");
const LowLevelBuiltins = base.LowLevelBuiltins;
const numeric_conversion = base.numeric_conversion;
const relocation_mod = @import("../dev/Relocation.zig");
const SymbolTable = @import("../dev/SymbolTable.zig");

const Allocator = std.mem.Allocator;
const LIR = lir.LIR;
const CFStmtId = lir.LIR.CFStmtId;
const LirProcSpec = lir.LIR.LirProcSpec;
const GuardedList = lir.LirStore.GuardedList;
const BuiltinFn = builtins.builtin_registry.BuiltinFn;
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;

const str_bytes_offset: i32 = @intCast(RocStr.targetFieldOffset(.bytes, 8));
const str_len_offset: i32 = @intCast(RocStr.targetFieldOffset(.length, 8));
const str_capacity_offset: i32 = @intCast(RocStr.targetFieldOffset(.capacity_or_alloc_ptr, 8));
const list_bytes_offset: i32 = @intCast(RocList.targetFieldOffset(.bytes, 8));
const list_len_offset: i32 = @intCast(RocList.targetFieldOffset(.length, 8));
const list_capacity_offset: i32 = @intCast(RocList.targetFieldOffset(.capacity_or_alloc_ptr, 8));

const UnwrappedRcChild = struct {
    key: layout.RcHelperKey,
    offset: u32,
    needs_zero_x1: bool,
};

/// Unwrap single-child RC wrapper layers (1-RC-field structs, 1-variant or uniform
/// multi-variant tag unions where every variant shares the same child key, and closures)
/// down to the inner `RcHelperKey` and accumulated byte offset. Stops if the accumulated
/// offset would exceed AArch64's 12-bit immediate (`4095`), if a layer has incompatible
/// `incref` polarity, or after a bounded depth to guard against cyclic layouts.
fn unwrapTrivialRcChild(
    layout_store: *const layout.Store,
    parent_op: layout.RcOp,
    start_key: layout.RcHelperKey,
    start_offset: u32,
) UnwrappedRcChild {
    var cur = start_key;
    var off = start_offset;
    var needs_zero_x1 = (start_key.op == .decref_queued and parent_op != .decref_queued);
    var depth: u32 = 0;
    while (depth < 16) : (depth += 1) {
        switch (layout_store.rcHelperPlan(cur)) {
            .struct_ => |sp| {
                const fc = layout_store.rcHelperStructFieldCount(sp);
                var rc_cnt: u32 = 0;
                var only_offset: u32 = 0;
                var only_child: layout.RcHelperKey = undefined;
                var fi: u32 = 0;
                while (fi < fc) : (fi += 1) {
                    if (layout_store.rcHelperStructFieldPlan(sp, fi)) |fp| {
                        rc_cnt += 1;
                        if (rc_cnt > 1) break;
                        only_offset = fp.offset;
                        only_child = fp.child;
                    }
                }
                if (rc_cnt != 1) break;
                if (only_child.op == .host_drop) break;
                if ((cur.op == .incref) != (only_child.op == .incref)) break;
                const next_off = std.math.add(u32, off, only_offset) catch break;
                if (next_off > 4095) break;
                if (only_child.op == .decref_queued and cur.op != .decref_queued) {
                    needs_zero_x1 = true;
                }
                cur = only_child;
                off = next_off;
            },
            .tag_union => |tp| {
                const vc = layout_store.rcHelperTagUnionVariantCount(tp);
                if (vc == 0) break;
                const first = layout_store.rcHelperTagUnionVariantPlan(tp, 0) orelse break;
                var all_same = true;
                var vi: u32 = 1;
                while (vi < vc) : (vi += 1) {
                    const vp = layout_store.rcHelperTagUnionVariantPlan(tp, vi) orelse {
                        all_same = false;
                        break;
                    };
                    if (vp.encode() != first.encode()) {
                        all_same = false;
                        break;
                    }
                }
                if (!all_same) break;
                if (first.op == .host_drop) break;
                if ((cur.op == .incref) != (first.op == .incref)) break;
                if (first.op == .decref_queued and cur.op != .decref_queued) {
                    needs_zero_x1 = true;
                }
                cur = first;
            },
            .closure => |child_key| {
                if (child_key.op == .host_drop) break;
                if ((cur.op == .incref) != (child_key.op == .incref)) break;
                if (child_key.op == .decref_queued and cur.op != .decref_queued) {
                    needs_zero_x1 = true;
                }
                cur = child_key;
            },
            .noop,
            .str_incref,
            .str_decref,
            .str_free,
            .list_incref,
            .list_decref,
            .list_free,
            .list_decref_queued,
            .list_free_queued,
            .box_incref,
            .box_decref,
            .box_free,
            .box_decref_queued,
            .box_free_queued,
            .erased_callable_incref,
            .erased_callable_decref,
            .erased_callable_free,
            => break,
        }
    }
    return .{ .key = cur, .offset = off, .needs_zero_x1 = needs_zero_x1 };
}

/// Instantiate the `MachIR` dev-driver bridge for a concrete `LirCodeGen(machine_abi)` type.
pub fn Bridge(comptime CG: type) type {
    const Hooks = CG.NativeBridgeHooks;
    const machine_abi = CG.code_abi;
    const isa = machine_abi.isa();
    const CodeGen = Hooks.TargetCodeGen;
    const GeneralReg = Hooks.TargetGeneralReg;
    const CompiledProc = Hooks.TargetCompiledProc;
    const StaticDataSymbol = Hooks.TargetStaticDataSymbol;
    const RcHelperVariant = Hooks.TargetRcHelperVariant;

    return struct {
        /// Compute a deterministic bottom-up call-graph post-order over `proc_specs`
        /// (callees before callers) so bottom-up IPRA observes exact callee GPR & FPR
        /// clobber masks on non-recursive direct calls.
        pub fn computeBottomUpProcOrder(self: *const CG, proc_specs: []const LirProcSpec) Allocator.Error![]u32 {
            const n = proc_specs.len;
            var edge_offs = try self.allocator.alloc(u32, n + 1);
            defer self.allocator.free(edge_offs);
            var edges: std.ArrayList(u32) = .empty;
            defer edges.deinit(self.allocator);
            var stmt_stack: std.ArrayList(CFStmtId) = .empty;
            defer stmt_stack.deinit(self.allocator);
            var stmt_seen = collections.DenseMap(u32, void).init(self.allocator);
            defer stmt_seen.deinit();

            for (proc_specs, 0..) |proc, pi| {
                edge_offs[pi] = @intCast(edges.items.len);
                const body = proc.body.get() orelse continue;
                if (proc.is_static_initializer or proc.linked or proc.external) continue;
                stmt_stack.clearRetainingCapacity();
                stmt_seen.clearRetainingCapacity();
                try stmt_stack.append(self.allocator, body);
                while (stmt_stack.pop()) |sid| {
                    const sk: u32 = @backingInt(sid);
                    if (stmt_seen.contains(sk)) continue;
                    try stmt_seen.put(sk, {});
                    switch (self.store.getCFStmt(sid)) {
                        .assign_call => |c| {
                            const callee_idx: u32 = @backingInt(c.proc);
                            if (callee_idx < n and callee_idx != pi) {
                                try edges.append(self.allocator, callee_idx);
                            }
                            try stmt_stack.append(self.allocator, c.next);
                        },
                        .init_uninitialized => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_literal => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_low_level => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_ref => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_list => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_struct => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_tag => |s| try stmt_stack.append(self.allocator, s.next),
                        .store_struct => |s| try stmt_stack.append(self.allocator, s.next),
                        .store_tag => |s| try stmt_stack.append(self.allocator, s.next),
                        .set_local => |s| try stmt_stack.append(self.allocator, s.next),
                        .incref => |s| try stmt_stack.append(self.allocator, s.next),
                        .decref => |s| try stmt_stack.append(self.allocator, s.next),
                        .decref_if_initialized => |s| try stmt_stack.append(self.allocator, s.next),
                        .free => |s| try stmt_stack.append(self.allocator, s.next),
                        inline .arena_enter, .arena_exit => |s| try stmt_stack.append(self.allocator, s.next),
                        .debug => |s| try stmt_stack.append(self.allocator, s.next),
                        .expect => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_call_erased => |s| try stmt_stack.append(self.allocator, s.next),
                        .assign_packed_erased_fn => |s| try stmt_stack.append(self.allocator, s.next),
                        .dyn => |s| try stmt_stack.append(self.allocator, s.next),
                        .join => |s| {
                            try stmt_stack.append(self.allocator, s.body);
                            try stmt_stack.append(self.allocator, s.remainder);
                        },
                        .switch_stmt => |s| {
                            const brs = self.store.getCFSwitchBranches(s.branches);
                            for (0..GuardedList.borrowLen(brs)) |bi| {
                                try stmt_stack.append(self.allocator, GuardedList.at(brs, bi).body);
                            }
                            try stmt_stack.append(self.allocator, s.default_branch);
                        },
                        .switch_initialized_payload => |s| {
                            try stmt_stack.append(self.allocator, s.initialized_branch);
                            try stmt_stack.append(self.allocator, s.uninitialized_branch);
                        },
                        .str_match => |s| {
                            try stmt_stack.append(self.allocator, s.on_match);
                            try stmt_stack.append(self.allocator, s.on_miss);
                        },
                        .str_match_set => |s| {
                            const arms = self.store.getStrMatchArms(s.arms);
                            for (0..arms.len) |ai| {
                                try stmt_stack.append(self.allocator, GuardedList.at(arms, ai).on_match);
                            }
                            try stmt_stack.append(self.allocator, s.on_miss);
                        },
                        .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
                    }
                }
            }
            edge_offs[n] = @intCast(edges.items.len);

            // Iterative DFS post-order (deterministic by proc index).
            const state = try self.allocator.alloc(u8, n); // 0=unvisited, 1=active, 2=done
            defer self.allocator.free(state);
            @memset(state, 0);

            const Frame = struct { node: u32, next_edge: u32 };
            var dfs: std.ArrayList(Frame) = .empty;
            defer dfs.deinit(self.allocator);
            const out = try self.allocator.alloc(u32, n);
            errdefer self.allocator.free(out);
            var out_len: usize = 0;

            for (0..n) |start| {
                if (state[start] != 0) continue;
                state[start] = 1;
                try dfs.append(self.allocator, .{ .node = @intCast(start), .next_edge = edge_offs[start] });
                while (dfs.items.len > 0) {
                    const top = &dfs.items[dfs.items.len - 1];
                    const end_e = edge_offs[top.node + 1];
                    var pushed = false;
                    while (top.next_edge < end_e) {
                        const child = edges.items[top.next_edge];
                        top.next_edge += 1;
                        if (state[child] == 0) {
                            state[child] = 1;
                            try dfs.append(self.allocator, .{ .node = child, .next_edge = edge_offs[child] });
                            pushed = true;
                            break;
                        }
                    }
                    if (!pushed) {
                        state[top.node] = 2;
                        out[out_len] = top.node;
                        out_len += 1;
                        _ = dfs.pop();
                    }
                }
            }
            std.debug.assert(out_len == n);
            return out;
        }

        /// Exact deterministic structural check for routing a `.lss` procedure
        /// directly through the certified virtual-register `src/backend/native/` pipeline
        /// (`LirToMach -> MachOpt -> Schedule -> RegAlloc (with IPRA) -> RegAllocCertify -> Emit`).
        /// Supports AArch64, System V x86-64, and Windows x86-64.
        pub fn isPureScalarNativePipelineEligible(self: *CG, proc: LirProcSpec) Allocator.Error!bool {
            const target_supported = comptime switch (isa) {
                .aarch64 => true,
                .x86_64 => true,
            };
            if (!target_supported) return false;
            if (!self.optimize_native) return false;
            if ((proc.abi != .roc and proc.abi != .erased_callable and proc.abi != .erased_record) or
                proc.external or proc.is_static_initializer) return false;
            if (proc.hosted.get() != null or proc.takesTailCarry() or proc.dyn_result.get() != null) return false;
            const body = proc.body.get() orelse return false;

            const ScalarKind = struct {
                fn isIntOrBool(l: layout.Idx) bool {
                    return l == .u8 or l == .i8 or l == .u16 or l == .i16 or
                        l == .u32 or l == .i32 or l == .u64 or l == .i64 or l == .bool;
                }
                fn isInt(l: layout.Idx) bool {
                    return l == .u8 or l == .i8 or l == .u16 or l == .i16 or
                        l == .u32 or l == .i32 or l == .u64 or l == .i64;
                }
                fn isSignedInt(l: layout.Idx) bool {
                    return l == .i8 or l == .i16 or l == .i32 or l == .i64;
                }
                fn isFloat(l: layout.Idx) bool {
                    return l == .f32 or l == .f64;
                }
                fn is128Bit(l: layout.Idx) bool {
                    return l == .i128 or l == .u128 or l == .dec;
                }
                fn unwrapClosure(ls: *const layout.Store, l: layout.Idx) layout.Idx {
                    var cur = l;
                    while (@backingInt(cur) < ls.layouts.len()) {
                        const lv = ls.getLayout(cur);
                        if (lv.tag == .closure) {
                            cur = lv.getClosure().captures_layout_idx;
                        } else {
                            return cur;
                        }
                    }
                    return cur;
                }
                fn isVector(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    if (@backingInt(r) >= ls.layouts.len()) return false;
                    const lv = ls.getLayout(r);
                    return lv.tag == .scalar and lv.getScalar().tag == .vector;
                }
                fn isSigned128(l: layout.Idx) bool {
                    return l == .i128 or l == .dec;
                }
                fn isScalar(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    return isIntOrBool(r) or isFloat(r) or isDiscOnlyTagUnion(ls, r);
                }
                fn isIntLike(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    return isIntOrBool(r) or isDiscOnlyTagUnion(ls, r);
                }
                fn isScalarOr128(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    return isScalar(ls, r) or is128Bit(r);
                }
                fn isPtrOrBox(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    if (r == .opaque_ptr) return true;
                    if (@backingInt(r) >= ls.layouts.len()) return false;
                    const tag = ls.getLayout(r).tag;
                    return tag == .ptr or tag == .box or tag == .box_of_zst or tag == .erased_callable;
                }
                fn isListLayout(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    if (@backingInt(r) >= ls.layouts.len()) return false;
                    const tag = ls.getLayout(r).tag;
                    return tag == .list or tag == .list_of_zst;
                }
                fn isDiscOnlyTagUnion(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    if (@backingInt(r) >= ls.layouts.len()) return false;
                    const lv = ls.getLayout(r);
                    if (lv.tag != .tag_union) return false;
                    const tu = ls.getTagUnionData(lv.getTagUnion().idx);
                    const sz = ls.layoutSizeAlign(lv).size;
                    const disc_off = tu.discriminant_offset.get(ls.targetUsize());
                    return disc_off == 0 and sz == tu.discriminant_size and
                        (tu.discriminant_size == 1 or tu.discriminant_size == 2 or tu.discriminant_size == 4 or tu.discriminant_size == 8);
                }
                fn isScalarAggregate(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    if (@backingInt(r) >= ls.layouts.len()) return false;
                    if (r == .str) return true;
                    const lv = ls.getLayout(r);
                    if (lv.tag == .list or lv.tag == .list_of_zst) return true;
                    const sa = ls.layoutSizeAlign(lv);
                    if (sa.size == 0) return false;
                    if (isDiscOnlyTagUnion(ls, r)) return false;
                    if (lv.tag == .struct_) return true;
                    if (lv.tag == .tag_union) {
                        const tu = ls.getTagUnionData(lv.getTagUnion().idx);
                        return tu.discriminant_size == 0 or tu.discriminant_size == 1 or tu.discriminant_size == 2 or tu.discriminant_size == 4 or tu.discriminant_size == 8;
                    }
                    return false;
                }
                fn isZst(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    if (@backingInt(r) >= ls.layouts.len()) return false;
                    const lv = ls.getLayout(r);
                    return lv.tag == .zst or ls.layoutSizeAlign(lv).size == 0;
                }
                fn isEligibleValue(ls: *const layout.Store, l: layout.Idx) bool {
                    const r = unwrapClosure(ls, l);
                    return isScalarOr128(ls, r) or isVector(ls, r) or isPtrOrBox(ls, r) or isZst(ls, r) or isScalarAggregate(ls, r);
                }
            };
            const proc_ret_layout = Hooks.runtimeRepresentationLayoutIdx(self, proc.ret_layout);
            if (!ScalarKind.isEligibleValue(self.layout_store, proc_ret_layout)) return false;
            const proc_args = self.store.getLocalSpan(proc.args);
            for (0..proc_args.len) |i| {
                const a = GuardedList.at(proc_args, i);
                if (Hooks.localDyn(self, a) != null) return false;
                const al = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, a));
                if (!ScalarKind.isEligibleValue(self.layout_store, al)) return false;
            }

            var seen = collections.DenseMap(u32, void).init(self.allocator);
            defer seen.deinit();
            var stack: std.ArrayList(lir.LIR.CFStmtId) = .empty;
            defer stack.deinit(self.allocator);
            try stack.append(self.allocator, body);

            while (stack.pop()) |sid| {
                const skey = @backingInt(sid);
                if (seen.contains(skey)) continue;
                try seen.put(skey, {});
                const stmt = self.store.getCFStmt(sid);
                switch (stmt) {
                    .init_uninitialized => |s| {
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const tl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        if (!ScalarKind.isEligibleValue(self.layout_store, tl)) return false;
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_literal => |s| {
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_layout = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        switch (s.value) {
                            .i64_literal => {
                                if (!ScalarKind.isIntLike(self.layout_store, t_layout) and !ScalarKind.isPtrOrBox(self.layout_store, t_layout) and !ScalarKind.isZst(self.layout_store, t_layout)) return false;
                            },
                            .i128_literal => |lit_id| {
                                if (ScalarKind.is128Bit(t_layout) or ScalarKind.isVector(self.layout_store, t_layout)) {
                                    // Full 128-bit literal supported as 2-VReg pair or 128-bit SIMD vector.
                                } else if (ScalarKind.isIntLike(self.layout_store, t_layout)) {
                                    const lit = self.store.stmtRow(lit_id);
                                    if (lit.value < std.math.minInt(i64) or lit.value > std.math.maxInt(u64)) return false;
                                } else {
                                    return false;
                                }
                            },
                            .dec_literal => {
                                if (!ScalarKind.is128Bit(t_layout)) return false;
                            },
                            .f64_literal => {
                                if (t_layout != .f64) return false;
                            },
                            .f32_literal => {
                                if (t_layout != .f32) return false;
                            },
                            .str_literal => {
                                if (t_layout != .str) return false;
                            },
                            .bytes_literal => {
                                if (!ScalarKind.isListLayout(self.layout_store, t_layout)) return false;
                            },
                            .static_data => {
                                if (!ScalarKind.isEligibleValue(self.layout_store, t_layout)) return false;
                            },
                            .proc_ref => {
                                if (!ScalarKind.isPtrOrBox(self.layout_store, t_layout) and !ScalarKind.isInt(t_layout)) return false;
                            },
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_ref => |s| {
                        const ref_extra = self.store.stmtRowOrDefault(s.extra);
                        if (ref_extra.releases_recursion_box) return false;
                        if (Hooks.localDyn(self, s.target) != null or Hooks.localDyn(self, s.op.source) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        const s_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.op.source));
                        switch (s.op.kind) {
                            .local, .nominal => {
                                if (!ScalarKind.isEligibleValue(self.layout_store, t_l) or !ScalarKind.isEligibleValue(self.layout_store, s_l)) return false;
                                if (ScalarKind.isZst(self.layout_store, t_l)) {
                                    // ZST result.
                                } else if (ScalarKind.isScalarAggregate(self.layout_store, t_l)) {
                                    // Aggregate copy.
                                } else if (ScalarKind.isScalarAggregate(self.layout_store, s_l)) {
                                    // Aggregate unwrapped to scalar/128-bit/ptr via nominal.
                                } else if (ScalarKind.isScalar(self.layout_store, t_l) and ScalarKind.isScalar(self.layout_store, s_l)) {
                                    if (ScalarKind.isFloat(t_l) != ScalarKind.isFloat(s_l)) return false;
                                } else if (ScalarKind.isPtrOrBox(self.layout_store, t_l) and ScalarKind.isPtrOrBox(self.layout_store, s_l)) {
                                    // 1-word pointer/box GPR move.
                                } else if (ScalarKind.is128Bit(t_l) and ScalarKind.is128Bit(s_l)) {
                                    // 128-bit 2-VReg move.
                                } else if (ScalarKind.isVector(self.layout_store, t_l) and ScalarKind.isVector(self.layout_store, s_l)) {
                                    // 128-bit SIMD vector move.
                                } else {
                                    return false;
                                }
                            },
                            .field => {
                                if (!ScalarKind.isScalarAggregate(self.layout_store, s_l)) return false;
                                const sv = self.layout_store.getLayout(s_l);
                                if (sv.tag != .struct_) return false;
                                const fl = Hooks.runtimeRepresentationLayoutIdx(self, self.layout_store.getStructFieldLayoutByOriginalIndex(sv.getStruct().idx, s.op.index));
                                const fsz = self.layout_store.getStructFieldSizeByOriginalIndex(sv.getStruct().idx, s.op.index);
                                if (fsz == 0) {
                                    if (!ScalarKind.isIntLike(self.layout_store, t_l) and !ScalarKind.isZst(self.layout_store, t_l)) return false;
                                } else if (ScalarKind.isScalarAggregate(self.layout_store, fl)) {
                                    if (t_l != fl) return false;
                                } else if (ScalarKind.isPtrOrBox(self.layout_store, fl)) {
                                    if (!ScalarKind.isPtrOrBox(self.layout_store, t_l)) return false;
                                } else if (ScalarKind.is128Bit(fl)) {
                                    if (!ScalarKind.is128Bit(t_l)) return false;
                                } else if (ScalarKind.isVector(self.layout_store, fl)) {
                                    if (!ScalarKind.isVector(self.layout_store, t_l)) return false;
                                } else if (!ScalarKind.isScalar(self.layout_store, fl) or !ScalarKind.isScalar(self.layout_store, t_l) or ScalarKind.isFloat(fl) != ScalarKind.isFloat(t_l)) {
                                    return false;
                                }
                            },
                            .discriminant => {
                                if (!ScalarKind.isIntLike(self.layout_store, t_l)) return false;
                                if (!ScalarKind.isIntLike(self.layout_store, s_l) and !ScalarKind.isScalarAggregate(self.layout_store, s_l)) return false;
                            },
                            .tag_payload => {
                                if (!ScalarKind.isScalarAggregate(self.layout_store, s_l)) return false;
                                if (!ScalarKind.isEligibleValue(self.layout_store, t_l)) return false;
                            },
                            .tag_payload_struct => {
                                if (!ScalarKind.isEligibleValue(self.layout_store, s_l) or !ScalarKind.isEligibleValue(self.layout_store, t_l)) return false;
                                const sv = self.layout_store.getLayout(s_l);
                                if (ScalarKind.isScalar(self.layout_store, s_l) and ScalarKind.isScalar(self.layout_store, t_l) and ScalarKind.isFloat(s_l) != ScalarKind.isFloat(t_l)) return false;
                                if (sv.tag != .tag_union and sv.tag != .box and sv.tag != .scalar and sv.tag != .zst) return false;
                            },
                            .list_reinterpret => {
                                if (!ScalarKind.isListLayout(self.layout_store, t_l) or !ScalarKind.isListLayout(self.layout_store, s_l)) return false;
                            },
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_struct => |s| {
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        if (ScalarKind.isZst(self.layout_store, t_l)) {
                            try stack.append(self.allocator, s.next);
                            continue;
                        }
                        if (!ScalarKind.isScalarAggregate(self.layout_store, t_l)) return false;
                        const tv = self.layout_store.getLayout(t_l);
                        if (tv.tag != .struct_) return false;
                        const fields = self.store.getLocalSpan(s.fields);
                        for (0..fields.len) |fi| {
                            const f = GuardedList.at(fields, fi);
                            if (Hooks.localDyn(self, f) != null) return false;
                            const fsz = self.layout_store.getStructFieldSizeByOriginalIndex(tv.getStruct().idx, @intCast(fi));
                            if (fsz > 0 and !ScalarKind.isEligibleValue(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, f)))) return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_tag => |s| {
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        if (ScalarKind.isZst(self.layout_store, t_l)) {
                            // ZST tag union.
                        } else if (ScalarKind.isIntLike(self.layout_store, t_l)) {
                            if (s.payload != null) return false;
                        } else if (ScalarKind.isScalarAggregate(self.layout_store, t_l)) {
                            const tv = self.layout_store.getLayout(t_l);
                            if (tv.tag != .tag_union) return false;
                            if (s.payload) |p| {
                                if (Hooks.localDyn(self, p) != null) return false;
                                const pl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, p));
                                const psz = self.layout_store.layoutSizeAlign(self.layout_store.getLayout(pl)).size;
                                if (psz > 0 and !ScalarKind.isEligibleValue(self.layout_store, pl)) return false;
                            }
                        } else {
                            return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_list => |s| {
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        if (!ScalarKind.isListLayout(self.layout_store, t_l)) return false;
                        const elems = self.store.getLocalSpan(s.elems);
                        if (elems.len > 0) {
                            const list_abi = self.layout_store.builtinListAbi(t_l);
                            if (list_abi.elem_size > 0) {
                                for (0..elems.len) |ei| {
                                    const e = GuardedList.at(elems, ei);
                                    if (Hooks.localDyn(self, e) != null) return false;
                                    const el = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, e));
                                    if (!ScalarKind.isEligibleValue(self.layout_store, el)) return false;
                                    if (self.layout_store.layoutSizeAlign(self.layout_store.getLayout(el)).size != list_abi.elem_size) return false;
                                }
                            }
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .set_local => |s| {
                        if (Hooks.localDyn(self, s.target) != null or Hooks.localDyn(self, s.value) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        const v_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.value));
                        if (ScalarKind.isZst(self.layout_store, t_l) and ScalarKind.isZst(self.layout_store, v_l)) {
                            try stack.append(self.allocator, s.next);
                            continue;
                        }
                        if (ScalarKind.isScalar(self.layout_store, t_l) and ScalarKind.isScalar(self.layout_store, v_l)) {
                            if (ScalarKind.isFloat(t_l) != ScalarKind.isFloat(v_l)) return false;
                        } else if (ScalarKind.isPtrOrBox(self.layout_store, t_l) and ScalarKind.isPtrOrBox(self.layout_store, v_l)) {
                            // 1-word pointer/box GPR copy.
                        } else if (ScalarKind.is128Bit(t_l) and ScalarKind.is128Bit(v_l)) {
                            // 128-bit 2-VReg copy.
                        } else if (ScalarKind.isVector(self.layout_store, t_l) and ScalarKind.isVector(self.layout_store, v_l)) {
                            // 128-bit SIMD vector copy.
                        } else if (t_l == v_l and ScalarKind.isScalarAggregate(self.layout_store, t_l)) {
                            // Aggregate copy.
                        } else {
                            return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .store_struct => |s| {
                        if (Hooks.localDyn(self, s.dest) != null) return false;
                        const dest_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.dest));
                        if (!ScalarKind.isPtrOrBox(self.layout_store, dest_l)) return false;
                        const sl_idx = Hooks.runtimeRepresentationLayoutIdx(self, s.struct_layout);
                        if (!ScalarKind.isScalarAggregate(self.layout_store, sl_idx)) return false;
                        const sl = self.layout_store.getLayout(sl_idx);
                        if (sl.tag != .struct_) return false;
                        const fields = self.store.getLocalSpan(s.fields);
                        for (0..fields.len) |fi| {
                            const f = GuardedList.at(fields, fi);
                            if (Hooks.localDyn(self, f) != null) return false;
                            const fsz = self.layout_store.getStructFieldSizeByOriginalIndex(sl.getStruct().idx, @intCast(fi));
                            if (fsz > 0 and !ScalarKind.isEligibleValue(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, f)))) return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .store_tag => |s| {
                        if (Hooks.localDyn(self, s.dest) != null) return false;
                        const dest_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.dest));
                        if (!ScalarKind.isPtrOrBox(self.layout_store, dest_l)) return false;
                        const tl_idx = Hooks.runtimeRepresentationLayoutIdx(self, s.tag_layout);
                        if (ScalarKind.isIntLike(self.layout_store, tl_idx)) {
                            if (s.payload != null) return false;
                        } else if (ScalarKind.isScalarAggregate(self.layout_store, tl_idx)) {
                            const tv = self.layout_store.getLayout(tl_idx);
                            if (tv.tag != .tag_union) return false;
                            if (s.payload) |p| {
                                if (Hooks.localDyn(self, p) != null) return false;
                                const pl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, p));
                                const psz = self.layout_store.layoutSizeAlign(self.layout_store.getLayout(pl)).size;
                                if (psz > 0 and !ScalarKind.isEligibleValue(self.layout_store, pl)) return false;
                            }
                        } else {
                            return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_low_level => |s| {
                        const extra = self.store.stmtRowOrDefault(s.extra);
                        if (extra.dyn_elem_desc) return false;
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        const args = self.store.getLocalSpan(s.args);
                        for (0..args.len) |i| {
                            if (Hooks.localDyn(self, GuardedList.at(args, i)) != null) return false;
                        }
                        if (NativeLirToMach.Builder.isSimdLowLevel(s.op)) {
                            try stack.append(self.allocator, s.next);
                            continue;
                        }
                        if (s.op == .list_prefetch) {
                            try stack.append(self.allocator, s.next);
                            continue;
                        }
                        if (s.op == .str_from_parts) {
                            if (t_l != .str) return false;
                            for (0..args.len) |i| {
                                if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, i))) != .str) return false;
                            }
                            try stack.append(self.allocator, s.next);
                            continue;
                        }
                        if (s.op == .erased_capture_load_borrowed and (args.len == 1 or args.len == 2)) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            if (ScalarKind.isPtrOrBox(self.layout_store, a0_l) and ScalarKind.isEligibleValue(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                        }
                        if (s.op == .erased_capture_take and args.len == 2) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            const a1_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 1)));
                            if (ScalarKind.isPtrOrBox(self.layout_store, a0_l) and ScalarKind.isPtrOrBox(self.layout_store, a1_l) and ScalarKind.isEligibleValue(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                        }
                        if (args.len == 0) {
                            if (s.op == .ptr_alloca and ScalarKind.isPtrOrBox(self.layout_store, t_l)) {
                                const lv = self.layout_store.getLayout(t_l);
                                if (lv.tag != .ptr) return false;
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .box_alloc_zeroed and ScalarKind.isPtrOrBox(self.layout_store, t_l)) {
                                const lv = self.layout_store.getLayout(t_l);
                                if (lv.tag == .box_of_zst or lv.tag == .box) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if (s.op == .dict_pseudo_seed and t_l == .u64) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .crypto_sha256_hasher_empty or s.op == .crypto_blake3_hasher_empty) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            return false;
                        }
                        if (args.len == 1) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            if (s.op == .ptr_cast and ScalarKind.isPtrOrBox(self.layout_store, a0_l) and ScalarKind.isPtrOrBox(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .ptr_load or s.op == .box_unbox_borrowed or s.op == .erased_capture_load_borrowed) and ScalarKind.isPtrOrBox(self.layout_store, a0_l) and ScalarKind.isEligibleValue(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .box_box and ScalarKind.isPtrOrBox(self.layout_store, t_l)) {
                                const lv = self.layout_store.getLayout(t_l);
                                if (lv.tag == .box_of_zst) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (lv.tag == .box) {
                                    const box_abi = self.layout_store.builtinBoxAbi(t_l);
                                    if (box_abi.elem_size == 0 or
                                        (ScalarKind.isEligibleValue(self.layout_store, a0_l) and
                                            self.layout_store.layoutSizeAlign(self.layout_store.getLayout(a0_l)).size == box_abi.elem_size))
                                    {
                                        try stack.append(self.allocator, s.next);
                                        continue;
                                    }
                                }
                            }
                            if (s.op == .list_with_capacity and a0_l == .u64 and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .box_prepare_update or s.op == .box_prepare_overwrite) and ScalarKind.isPtrOrBox(self.layout_store, a0_l) and ScalarKind.isPtrOrBox(self.layout_store, t_l)) {
                                const lv = self.layout_store.getLayout(t_l);
                                if (lv.tag == .box_of_zst or lv.tag == .box) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if ((s.op == .list_release_excess_capacity or s.op == .list_reverse or s.op == .list_clear or s.op == .list_map_prepare_reuse or s.op == .list_map_cast_unsafe or s.op == .list_prefetched) and ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .list_len or s.op == .list_capacity or s.op == .list_owned_unique or s.op == .list_slack_unique) and ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isInt(t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_with_capacity and a0_l == .u64 and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_to_utf8 and a0_l == .str and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_from_utf8 and ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isScalarAggregate(self.layout_store, t_l)) {
                                if (self.layout_store.getLayout(t_l).tag == .tag_union) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if ((s.op == .str_from_utf8_validated or
                                s.op == .str_from_utf8_lossy or
                                s.op == .str_from_utf16_le_short or
                                s.op == .str_from_utf16_be_short or
                                s.op == .str_from_utf32_le_short or
                                s.op == .str_from_utf32_be_short) and ScalarKind.isListLayout(self.layout_store, a0_l) and t_l == .str)
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .str_trim or
                                s.op == .str_trim_start or
                                s.op == .str_trim_end or
                                s.op == .str_release_excess_capacity or
                                s.op == .str_with_ascii_lowercased or
                                s.op == .str_with_ascii_uppercased or
                                s.op == .str_inspect) and a0_l == .str and t_l == .str)
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_count_utf8_bytes and a0_l == .str and t_l == .u64) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            const a0_is_hasher = a0_l == .u64 or (ScalarKind.isScalarAggregate(self.layout_store, a0_l) and self.layout_store.layoutSizeAlign(self.layout_store.getLayout(a0_l)).size == 8);
                            if (s.op == .hasher_finish and a0_is_hasher and t_l == .u64) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .crypto_sha256_hash_bytes or
                                s.op == .crypto_sha256_hasher_finish or
                                s.op == .crypto_blake3_hash_bytes or
                                s.op == .crypto_blake3_hasher_finish) and ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isListLayout(self.layout_store, t_l))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .u8_to_str or s.op == .i8_to_str or
                                s.op == .u16_to_str or s.op == .i16_to_str or
                                s.op == .u32_to_str or s.op == .i32_to_str or
                                s.op == .u64_to_str or s.op == .i64_to_str or
                                s.op == .u128_to_str or s.op == .i128_to_str) and (ScalarKind.isInt(a0_l) or ScalarKind.is128Bit(a0_l)) and t_l == .str)
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .dec_to_str and a0_l == .dec and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (((s.op == .f32_to_str and a0_l == .f32) or (s.op == .f64_to_str and a0_l == .f64)) and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .u8_to_dec or s.op == .u16_to_dec or s.op == .u32_to_dec or s.op == .u64_to_dec or
                                s.op == .i8_to_dec or s.op == .i16_to_dec or s.op == .i32_to_dec or s.op == .i64_to_dec) and ScalarKind.isInt(a0_l) and t_l == .dec)
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (base.numeric_conversion.getNumericParseSpec(s.op) != null and a0_l == .str and ScalarKind.isScalarAggregate(self.layout_store, t_l) and self.layout_store.getLayout(t_l).tag == .tag_union) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (base.numeric_conversion.getNumericPrefixParseSpec(s.op)) |pspec| {
                                const src_ok = switch (pspec.source) {
                                    .str => a0_l == .str,
                                    .utf8 => ScalarKind.isListLayout(self.layout_store, a0_l),
                                };
                                if (src_ok and ScalarKind.isScalarAggregate(self.layout_store, t_l) and self.layout_store.getLayout(t_l).tag == .struct_) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if (base.numeric_conversion.getConversionSpec(s.op)) |conv| {
                                if (conv.mode == .@"try" and conv.src.class() == .int and conv.dst.class() == .int and
                                    (ScalarKind.isInt(a0_l) or ScalarKind.is128Bit(a0_l)) and
                                    ScalarKind.isScalarAggregate(self.layout_store, t_l) and self.layout_store.getLayout(t_l).tag == .tag_union)
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (conv.mode == .try_unsafe and ScalarKind.isScalarOr128(self.layout_store, a0_l) and
                                    ScalarKind.isScalarAggregate(self.layout_store, t_l) and self.layout_store.getLayout(t_l).tag == .struct_)
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                        } else if (args.len == 2) {
                            const lhs_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            const rhs_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 1)));
                            if (s.op == .list_map_can_reuse and ScalarKind.isListLayout(self.layout_store, lhs_l) and ScalarKind.isIntLike(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .list_item_size_at_most and ScalarKind.isListLayout(self.layout_store, lhs_l) and ScalarKind.isInt(rhs_l) and ScalarKind.isIntLike(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .ptr_store and ScalarKind.isPtrOrBox(self.layout_store, lhs_l) and ScalarKind.isEligibleValue(self.layout_store, rhs_l) and (ScalarKind.isZst(self.layout_store, t_l) or ScalarKind.isIntLike(self.layout_store, t_l))) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .list_get_unsafe or s.op == .list_map_extract_unsafe or s.op == .list_move_out_unsafe) and ScalarKind.isListLayout(self.layout_store, lhs_l) and rhs_l == .u64) {
                                const list_lv = self.layout_store.getLayout(lhs_l);
                                const elem_l = if (s.op == .list_get_unsafe and list_lv.tag == .list) Hooks.runtimeRepresentationLayoutIdx(self, list_lv.getIdx()) else t_l;
                                if (!ScalarKind.isEligibleValue(self.layout_store, elem_l) or !ScalarKind.isEligibleValue(self.layout_store, t_l)) return false;
                                if (ScalarKind.isScalarAggregate(self.layout_store, elem_l)) {
                                    if (t_l != elem_l) return false;
                                } else if (ScalarKind.isPtrOrBox(self.layout_store, elem_l) != ScalarKind.isPtrOrBox(self.layout_store, t_l)) {
                                    return false;
                                } else if (ScalarKind.is128Bit(elem_l) != ScalarKind.is128Bit(t_l)) {
                                    return false;
                                } else if (ScalarKind.isScalar(self.layout_store, elem_l) and (!ScalarKind.isScalar(self.layout_store, t_l) or ScalarKind.isFloat(elem_l) != ScalarKind.isFloat(t_l))) {
                                    return false;
                                }
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_get_utf8_byte_unsafe and lhs_l == .str and rhs_l == .u64 and t_l == .u8) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .str_is_eq or
                                s.op == .str_contains or
                                s.op == .str_starts_with or
                                s.op == .str_ends_with or
                                s.op == .str_caseless_ascii_equals) and lhs_l == .str and rhs_l == .str and t_l == .bool)
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .str_split_first or s.op == .str_split_last or s.op == .str_drop_prefix_caseless_ascii) and lhs_l == .str and rhs_l == .str and ScalarKind.isScalarAggregate(self.layout_store, t_l) and self.layout_store.getLayout(t_l).tag == .struct_) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .str_repeat or s.op == .str_reserve) and lhs_l == .str and rhs_l == .u64 and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .str_drop_prefix or s.op == .str_drop_suffix or s.op == .str_concat or s.op == .str_append) and lhs_l == .str and rhs_l == .str and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_split_on and lhs_l == .str and rhs_l == .str and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .str_join_with and ScalarKind.isListLayout(self.layout_store, lhs_l) and rhs_l == .str and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            const lhs_is_hasher = lhs_l == .u64 or (ScalarKind.isScalarAggregate(self.layout_store, lhs_l) and self.layout_store.layoutSizeAlign(self.layout_store.getLayout(lhs_l)).size == 8);
                            const t_is_hasher = t_l == .u64 or (ScalarKind.isScalarAggregate(self.layout_store, t_l) and self.layout_store.layoutSizeAlign(self.layout_store.getLayout(t_l)).size == 8);
                            if (lhs_is_hasher and t_is_hasher) {
                                if ((s.op == .hasher_write_bool or s.op == .hasher_write_u8 or s.op == .hasher_write_u16 or
                                    s.op == .hasher_write_u32 or s.op == .hasher_write_u64 or
                                    s.op == .hasher_write_i8 or s.op == .hasher_write_i16 or
                                    s.op == .hasher_write_i32 or s.op == .hasher_write_i64) and ScalarKind.isIntLike(self.layout_store, rhs_l))
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (((s.op == .hasher_write_f32 and rhs_l == .f32) or (s.op == .hasher_write_f64 and rhs_l == .f64)) or
                                    ((s.op == .hasher_write_u128 or s.op == .hasher_write_i128 or s.op == .hasher_write_dec) and ScalarKind.is128Bit(rhs_l)) or
                                    (s.op == .hasher_write_bytes and ScalarKind.isListLayout(self.layout_store, rhs_l)) or
                                    (s.op == .hasher_write_str and rhs_l == .str))
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if ((s.op == .crypto_sha256_hasher_write or s.op == .crypto_blake3_hasher_write) and
                                ScalarKind.isListLayout(self.layout_store, lhs_l) and ScalarKind.isListLayout(self.layout_store, rhs_l) and ScalarKind.isListLayout(self.layout_store, t_l))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .list_append_unsafe or s.op == .list_prepend) and ScalarKind.isListLayout(self.layout_store, lhs_l) and ScalarKind.isEligibleValue(self.layout_store, rhs_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                const list_abi = self.layout_store.builtinListAbi(t_l);
                                if (list_abi.elem_size == 0 or self.layout_store.layoutSizeAlign(self.layout_store.getLayout(rhs_l)).size == list_abi.elem_size) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if ((s.op == .list_reserve or s.op == .list_reserve_for_append or s.op == .list_drop_at) and ScalarKind.isListLayout(self.layout_store, lhs_l) and rhs_l == .u64 and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .list_concat and ScalarKind.isListLayout(self.layout_store, lhs_l) and ScalarKind.isListLayout(self.layout_store, rhs_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .list_sublist or s.op == .list_sublist_borrowed) and ScalarKind.isListLayout(self.layout_store, lhs_l) and ScalarKind.isScalarAggregate(self.layout_store, rhs_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                if (self.layout_store.getLayout(rhs_l).tag == .struct_) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if (s.op == .num_from_le_bytes_unchecked and ScalarKind.isListLayout(self.layout_store, lhs_l) and rhs_l == .u64 and ScalarKind.isScalarOr128(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                        } else if (args.len == 3) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            const a1_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 1)));
                            const a2_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 2)));
                            if (s.op == .str_substring_unsafe and a0_l == .str and a1_l == .u64 and a2_l == .u64 and t_l == .str) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .list_map_write_unsafe and ScalarKind.isListLayout(self.layout_store, a0_l) and a1_l == .u64 and ScalarKind.isEligibleValue(self.layout_store, a2_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .list_set or s.op == .list_set_in_place_unsafe) and ScalarKind.isListLayout(self.layout_store, a0_l) and a1_l == .u64 and ScalarKind.isEligibleValue(self.layout_store, a2_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                const list_abi = self.layout_store.builtinListAbi(t_l);
                                if (list_abi.elem_size == 0 or self.layout_store.layoutSizeAlign(self.layout_store.getLayout(a2_l)).size == list_abi.elem_size) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if (s.op == .list_replace_unsafe and ScalarKind.isListLayout(self.layout_store, a0_l) and a1_l == .u64 and ScalarKind.isEligibleValue(self.layout_store, a2_l) and ScalarKind.isScalarAggregate(self.layout_store, t_l)) {
                                const ret_lv = self.layout_store.getLayout(t_l);
                                const list_abi = self.layout_store.builtinListAbi(a0_l);
                                if (ret_lv.tag == .struct_ and (list_abi.elem_size == 0 or self.layout_store.layoutSizeAlign(self.layout_store.getLayout(a2_l)).size == list_abi.elem_size)) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                            }
                            if ((s.op == .list_swap or s.op == .list_append_range_within or s.op == .list_append_range_within_unsafe or s.op == .list_append_le_bytes or s.op == .list_append_le_bytes_unsafe) and
                                ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isInt(a1_l) and ScalarKind.isInt(a2_l) and ScalarKind.isListLayout(self.layout_store, t_l))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            return false;
                        } else if (args.len == 4) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            const a1_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 1)));
                            const a2_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 2)));
                            const a3_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 3)));
                            if (s.op == .list_copy_range_within and ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isInt(a1_l) and ScalarKind.isInt(a2_l) and ScalarKind.isInt(a3_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (s.op == .list_append_sublist and ScalarKind.isListLayout(self.layout_store, a0_l) and ScalarKind.isListLayout(self.layout_store, a1_l) and ScalarKind.isInt(a2_l) and ScalarKind.isInt(a3_l) and ScalarKind.isListLayout(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .str_static_small_word_eq or s.op == .str_static_small_word_caseless_eq) and a0_l == .str and ScalarKind.isInt(a1_l) and ScalarKind.isInt(a2_l) and ScalarKind.isInt(a3_l) and ScalarKind.isIntLike(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            return false;
                        } else if (args.len == 5) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            const a1_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 1)));
                            const a2_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 2)));
                            const a3_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 3)));
                            const a4_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 4)));
                            if (s.op == .str_is_eq_static_small and a0_l == .str and ScalarKind.isInt(a1_l) and ScalarKind.isInt(a2_l) and ScalarKind.isInt(a3_l) and ScalarKind.isInt(a4_l) and ScalarKind.isIntLike(self.layout_store, t_l)) {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            return false;
                        }
                        if (!ScalarKind.isScalarOr128(self.layout_store, t_l)) return false;
                        for (0..args.len) |i| {
                            const a = GuardedList.at(args, i);
                            if (!ScalarKind.isScalarOr128(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, a)))) return false;
                        }
                        if (args.len == 1) {
                            const a0_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            if (ScalarKind.is128Bit(a0_l)) {
                                if (a0_l == t_l and
                                    (s.op == .num_bitwise_not or s.op == .num_negate or s.op == .num_abs or
                                        (ScalarKind.isSigned128(a0_l) and (s.op == .num_negate_checked or s.op == .num_abs_checked))))
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if ((s.op == .num_count_one_bits or s.op == .num_count_leading_zero_bits or s.op == .num_count_trailing_zero_bits) and ScalarKind.isInt(t_l)) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if ((s.op == .dec_to_attos or s.op == .dec_from_attos) and ScalarKind.is128Bit(t_l)) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (((s.op == .dec_to_f64 or s.op == .i128_to_f64 or s.op == .u128_to_f64) and t_l == .f64) or
                                    ((s.op == .dec_to_f32_wrap or s.op == .i128_to_f32 or s.op == .u128_to_f32) and t_l == .f32))
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (a0_l == .dec and t_l == .dec and (s.op == .num_sqrt or s.op == .num_sin or s.op == .num_cos or s.op == .num_tan or s.op == .num_asin or s.op == .num_acos or s.op == .num_atan)) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if ((s.op == .dec_to_i8_trunc or s.op == .dec_to_i16_trunc or s.op == .dec_to_i32_trunc or s.op == .dec_to_i64_trunc or s.op == .dec_to_i128_trunc or
                                    s.op == .dec_to_u8_trunc or s.op == .dec_to_u16_trunc or s.op == .dec_to_u32_trunc or s.op == .dec_to_u64_trunc or s.op == .dec_to_u128_trunc) and
                                    a0_l == .dec and (ScalarKind.isInt(t_l) or ScalarKind.is128Bit(t_l)))
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (base.numeric_conversion.getConversionSpec(s.op)) |conv| {
                                    if (conv.src.class() == .int and conv.dst.class() == .int and conv.src.bits() == 128) {
                                        if (conv.dst.bits() == 128 and (conv.mode == .wrap or conv.mode == .exact) and ScalarKind.is128Bit(t_l)) {
                                            try stack.append(self.allocator, s.next);
                                            continue;
                                        }
                                        if (conv.dst.bits() <= 64 and conv.mode == .wrap and ScalarKind.isInt(t_l)) {
                                            try stack.append(self.allocator, s.next);
                                            continue;
                                        }
                                    }
                                }
                                return false;
                            }
                            if (ScalarKind.is128Bit(t_l)) {
                                if (ScalarKind.isFloat(a0_l) and
                                    (s.op == .f32_to_i128_trunc or s.op == .f32_to_u128_trunc or
                                        s.op == .f64_to_i128_trunc or s.op == .f64_to_u128_trunc))
                                {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (base.numeric_conversion.getConversionSpec(s.op)) |conv| {
                                    if ((conv.mode == .exact or conv.mode == .wrap) and conv.src.class() == .int and conv.dst.class() == .int and
                                        conv.src.bits() <= 64 and conv.dst.bits() == 128 and ScalarKind.isInt(a0_l))
                                    {
                                        try stack.append(self.allocator, s.next);
                                        continue;
                                    }
                                }
                                return false;
                            }
                            if (ScalarKind.isFloat(a0_l) and ScalarKind.isInt(t_l) and
                                (s.op == .f32_to_i8_trunc or s.op == .f32_to_i16_trunc or s.op == .f32_to_i32_trunc or s.op == .f32_to_i64_trunc or
                                    s.op == .f32_to_u8_trunc or s.op == .f32_to_u16_trunc or s.op == .f32_to_u32_trunc or s.op == .f32_to_u64_trunc or
                                    s.op == .f64_to_i8_trunc or s.op == .f64_to_i16_trunc or s.op == .f64_to_i32_trunc or s.op == .f64_to_i64_trunc or
                                    s.op == .f64_to_u8_trunc or s.op == .f64_to_u16_trunc or s.op == .f64_to_u32_trunc or s.op == .f64_to_u64_trunc))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (ScalarKind.isFloat(a0_l) and a0_l == t_l and
                                (s.op == .num_negate or s.op == .num_abs or s.op == .num_sqrt or
                                    s.op == .num_sin or s.op == .num_cos or s.op == .num_tan or
                                    s.op == .num_asin or s.op == .num_acos or s.op == .num_atan or
                                    s.op == .num_floor or s.op == .num_ceiling))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if ((s.op == .f32_to_bits and a0_l == .f32 and t_l == .u32) or
                                (s.op == .f64_to_bits and a0_l == .f64 and t_l == .u64) or
                                (s.op == .f32_from_bits and a0_l == .u32 and t_l == .f32) or
                                (s.op == .f64_from_bits and a0_l == .u64 and t_l == .f64))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (ScalarKind.isIntLike(self.layout_store, a0_l) and ScalarKind.isIntLike(self.layout_store, t_l) and
                                (s.op == .bool_not or s.op == .bool_likely))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (ScalarKind.isInt(a0_l) and a0_l == t_l and
                                (s.op == .num_bitwise_not or s.op == .num_negate or s.op == .num_abs or
                                    (ScalarKind.isSignedInt(a0_l) and (s.op == .num_negate_checked or s.op == .num_abs_checked))))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (ScalarKind.isInt(a0_l) and ScalarKind.isInt(t_l) and
                                (s.op == .num_count_one_bits or s.op == .num_count_leading_zero_bits or s.op == .num_count_trailing_zero_bits))
                            {
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (base.numeric_conversion.getConversionSpec(s.op)) |conv| {
                                if (conv.mode == .exact or conv.mode == .wrap) {
                                    const ok_i2i = conv.src.class() == .int and conv.dst.class() == .int and
                                        conv.src.bits() <= 64 and conv.dst.bits() <= 64 and
                                        ScalarKind.isInt(a0_l) and ScalarKind.isInt(t_l);
                                    const ok_i2f = conv.src.class() == .int and conv.dst.class() == .float and
                                        conv.src.bits() <= 64 and ScalarKind.isInt(a0_l) and ScalarKind.isFloat(t_l);
                                    const ok_f2f = conv.src.class() == .float and conv.dst.class() == .float and
                                        ScalarKind.isFloat(a0_l) and ScalarKind.isFloat(t_l);
                                    if (ok_i2i or ok_i2f or ok_f2f) {
                                        try stack.append(self.allocator, s.next);
                                        continue;
                                    }
                                }
                            }
                            return false;
                        } else if (args.len == 2) {
                            const lhs_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 0)));
                            const rhs_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, GuardedList.at(args, 1)));
                            if (ScalarKind.is128Bit(lhs_l)) {
                                const is_128_shift = lhs_l != .dec and (s.op == .num_shift_left_by or s.op == .num_shift_right_by or s.op == .num_shift_right_zf_by) and ScalarKind.isInt(rhs_l) and t_l == lhs_l;
                                if (is_128_shift) {
                                    try stack.append(self.allocator, s.next);
                                    continue;
                                }
                                if (rhs_l != lhs_l) return false;
                                const is_128_cmp = ((s.op == .num_is_lt or s.op == .num_is_lte or s.op == .num_is_gt or s.op == .num_is_gte or s.op == .num_is_eq) and t_l == .bool) or
                                    (s.op == .compare and ScalarKind.isIntLike(self.layout_store, t_l));
                                const is_128_ov = (s.op == .num_int_add_overflows or s.op == .num_int_sub_overflows or s.op == .num_int_mul_overflows) and t_l == .bool;
                                const is_128_arith = (s.op == .num_int_add_wrap or s.op == .num_int_add_proven_cannot_overflow or
                                    s.op == .num_int_sub_wrap or s.op == .num_int_sub_proven_cannot_overflow or
                                    s.op == .num_int_add_crash_on_overflow or s.op == .num_plus or
                                    s.op == .num_int_sub_crash_on_overflow or s.op == .num_minus or
                                    s.op == .num_bitwise_and or s.op == .num_bitwise_or or s.op == .num_bitwise_xor or
                                    s.op == .num_abs_diff) and ScalarKind.is128Bit(t_l);
                                const is_128_builtin = t_l == lhs_l and
                                    ((lhs_l == .dec and (s.op == .dec_mul or s.op == .dec_mul_saturated or s.op == .num_div_by or s.op == .num_div_trunc_by or s.op == .num_pow or s.op == .num_atan2)) or
                                        (lhs_l != .dec and (s.op == .num_div_by or s.op == .num_div_by_checked or
                                            s.op == .num_div_trunc_by or s.op == .num_div_trunc_by_checked or
                                            s.op == .num_rem_by or s.op == .num_rem_by_checked or
                                            s.op == .num_int_mul_wrap or s.op == .num_int_mul_proven_cannot_overflow or
                                            s.op == .num_int_mul_crash_on_overflow or s.op == .num_times)) or
                                        s.op == .num_mod_by or s.op == .num_mod_by_checked);
                                if (!is_128_cmp and !is_128_ov and !is_128_arith and !is_128_builtin) return false;
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (ScalarKind.isFloat(lhs_l)) {
                                if (rhs_l != lhs_l) return false;
                                const is_fp_arith = (s.op == .num_plus or s.op == .num_float_add or
                                    s.op == .num_minus or s.op == .num_float_sub or
                                    s.op == .num_times or s.op == .num_float_mul or
                                    s.op == .num_div_by or s.op == .num_div_trunc_by or s.op == .num_rem_by or
                                    s.op == .num_pow or s.op == .num_atan2 or s.op == .num_abs_diff) and t_l == lhs_l;
                                const is_fp_cmp = ((s.op == .num_is_lt or s.op == .num_is_lte or s.op == .num_is_gt or s.op == .num_is_gte or s.op == .num_is_eq) and t_l == .bool) or
                                    (s.op == .compare and ScalarKind.isIntLike(self.layout_store, t_l));
                                if (!is_fp_arith and !is_fp_cmp) return false;
                                try stack.append(self.allocator, s.next);
                                continue;
                            }
                            if (!ScalarKind.isIntLike(self.layout_store, lhs_l) or !ScalarKind.isIntLike(self.layout_store, rhs_l) or !ScalarKind.isIntLike(self.layout_store, t_l)) return false;
                            const is_shift = s.op == .num_shift_left_by or s.op == .num_shift_right_by or s.op == .num_shift_right_zf_by;
                            if (!is_shift and lhs_l != rhs_l) return false;
                            const ok_bin = s.op == .num_int_add_wrap or s.op == .num_int_add_proven_cannot_overflow or
                                s.op == .num_int_sub_wrap or s.op == .num_int_sub_proven_cannot_overflow or
                                s.op == .num_int_mul_wrap or s.op == .num_int_mul_proven_cannot_overflow or
                                s.op == .num_int_add_overflows or s.op == .num_int_sub_overflows or s.op == .num_int_mul_overflows or
                                s.op == .num_int_add_crash_on_overflow or s.op == .num_plus or
                                s.op == .num_int_sub_crash_on_overflow or s.op == .num_minus or
                                s.op == .num_int_mul_crash_on_overflow or s.op == .num_times or
                                (ScalarKind.isInt(lhs_l) and (s.op == .num_div_by or s.op == .num_div_by_checked or
                                    s.op == .num_div_trunc_by or s.op == .num_div_trunc_by_checked or
                                    s.op == .num_rem_by or s.op == .num_rem_by_checked or
                                    s.op == .num_mod_by or s.op == .num_mod_by_checked or
                                    s.op == .num_abs_diff)) or
                                s.op == .num_bitwise_and or s.op == .num_bitwise_or or s.op == .num_bitwise_xor or
                                is_shift or
                                s.op == .compare or
                                s.op == .num_is_lt or s.op == .num_is_lte or s.op == .num_is_gt or s.op == .num_is_gte or s.op == .num_is_eq;
                            if (!ok_bin) return false;
                        } else {
                            return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_call => |s| {
                        const call_extra = self.store.stmtRowOrDefault(s.extra);
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        if (!ScalarKind.isEligibleValue(self.layout_store, t_l)) return false;
                        const callee = self.store.getProcSpec(s.proc);
                        if (callee.abi != .roc) return false;
                        if (call_extra.frame_call != .ordinary and (callee.linked or callee.hosted.get() != null or callee.ret_layout != proc.ret_layout)) return false;
                        if (callee.takesTailCarry() or callee.dyn_result.get() != null) return false;
                        const c_ret_l = Hooks.runtimeRepresentationLayoutIdx(self, callee.ret_layout);
                        if (!ScalarKind.isEligibleValue(self.layout_store, c_ret_l)) return false;
                        if (ScalarKind.isScalar(self.layout_store, t_l) != ScalarKind.isScalar(self.layout_store, c_ret_l)) return false;
                        if (ScalarKind.isPtrOrBox(self.layout_store, t_l) != ScalarKind.isPtrOrBox(self.layout_store, c_ret_l)) return false;
                        if (ScalarKind.is128Bit(t_l) != ScalarKind.is128Bit(c_ret_l)) return false;
                        if (ScalarKind.isVector(self.layout_store, t_l) != ScalarKind.isVector(self.layout_store, c_ret_l)) return false;
                        if (ScalarKind.isScalar(self.layout_store, t_l) and ScalarKind.isFloat(t_l) != ScalarKind.isFloat(c_ret_l)) return false;
                        if (ScalarKind.isScalarAggregate(self.layout_store, t_l) and t_l != c_ret_l) return false;
                        const args = self.store.getLocalSpan(s.args);
                        const callee_args = self.store.getLocalSpan(callee.args);
                        if (args.len != callee_args.len) return false;
                        for (0..args.len) |i| {
                            const a = GuardedList.at(args, i);
                            const ca = GuardedList.at(callee_args, i);
                            if (Hooks.localDyn(self, a) != null or Hooks.localDyn(self, ca) != null) return false;
                            const a_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, a));
                            const ca_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, ca));
                            if (!ScalarKind.isEligibleValue(self.layout_store, a_l) or !ScalarKind.isEligibleValue(self.layout_store, ca_l)) return false;
                            if (ScalarKind.isScalar(self.layout_store, a_l) != ScalarKind.isScalar(self.layout_store, ca_l)) return false;
                            if (ScalarKind.isPtrOrBox(self.layout_store, a_l) != ScalarKind.isPtrOrBox(self.layout_store, ca_l)) return false;
                            if (ScalarKind.is128Bit(a_l) != ScalarKind.is128Bit(ca_l)) return false;
                            if (ScalarKind.isVector(self.layout_store, a_l) != ScalarKind.isVector(self.layout_store, ca_l)) return false;
                            if (ScalarKind.isScalar(self.layout_store, a_l) and ScalarKind.isFloat(a_l) != ScalarKind.isFloat(ca_l)) return false;
                            if (ScalarKind.isScalarAggregate(self.layout_store, a_l) and a_l != ca_l) return false;
                        }
                        if (call_extra.frame_call == .ordinary) {
                            try stack.append(self.allocator, s.next);
                        }
                    },
                    .switch_stmt => |s| {
                        if (Hooks.localDyn(self, s.cond) != null or !ScalarKind.isIntLike(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.cond)))) return false;
                        const branches = self.store.getCFSwitchBranches(s.branches);
                        for (0..branches.len) |i| try stack.append(self.allocator, GuardedList.at(branches, i).body);
                        try stack.append(self.allocator, s.default_branch);
                    },
                    .switch_initialized_payload => |s| {
                        if (Hooks.localDyn(self, s.cond) != null or !ScalarKind.isIntLike(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.cond)))) return false;
                        try stack.append(self.allocator, s.initialized_branch);
                        try stack.append(self.allocator, s.uninitialized_branch);
                    },
                    .join => |s| {
                        const params = self.store.getLocalSpan(s.params);
                        for (0..params.len) |i| {
                            const p = GuardedList.at(params, i);
                            if (Hooks.localDyn(self, p) != null) return false;
                            const pl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, p));
                            if (!ScalarKind.isEligibleValue(self.layout_store, pl)) return false;
                        }
                        try stack.append(self.allocator, s.body);
                        try stack.append(self.allocator, s.remainder);
                    },
                    .jump => {},
                    .ret => |s| {
                        if (Hooks.localDyn(self, s.value) != null) return false;
                        const v_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.value));
                        if (!ScalarKind.isEligibleValue(self.layout_store, v_l)) return false;
                        if (ScalarKind.isScalar(self.layout_store, v_l) != ScalarKind.isScalar(self.layout_store, proc_ret_layout)) return false;
                        if (ScalarKind.isPtrOrBox(self.layout_store, v_l) != ScalarKind.isPtrOrBox(self.layout_store, proc_ret_layout)) return false;
                        if (ScalarKind.is128Bit(v_l) != ScalarKind.is128Bit(proc_ret_layout)) return false;
                        if (ScalarKind.isVector(self.layout_store, v_l) != ScalarKind.isVector(self.layout_store, proc_ret_layout)) return false;
                        if (ScalarKind.isScalar(self.layout_store, v_l) and ScalarKind.isFloat(v_l) != ScalarKind.isFloat(proc_ret_layout)) return false;
                        if (ScalarKind.isScalarAggregate(self.layout_store, v_l) and v_l != proc_ret_layout) return false;
                    },
                    .incref => |s| {
                        if (Hooks.localDyn(self, s.value) != null) return false;
                        const vl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.value));
                        if (!ScalarKind.isEligibleValue(self.layout_store, vl)) return false;
                        const key = self.store.rcHelper(s.rc).concrete;
                        if (key.op != .incref or self.layout_store.rcHelperPlan(key) == .noop) return false;
                        try stack.append(self.allocator, s.next);
                    },
                    .decref => |s| {
                        if (Hooks.localDyn(self, s.value) != null) return false;
                        const vl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.value));
                        if (!ScalarKind.isEligibleValue(self.layout_store, vl)) return false;
                        const key = self.store.rcHelper(s.rc).concrete;
                        if (key.op != .decref or self.layout_store.rcHelperPlan(key) == .noop) return false;
                        try stack.append(self.allocator, s.next);
                    },
                    .decref_if_initialized => |s| {
                        if (Hooks.localDyn(self, s.cond) != null or Hooks.localDyn(self, s.value) != null) return false;
                        if (!ScalarKind.isIntLike(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.cond)))) return false;
                        const vl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.value));
                        if (!ScalarKind.isEligibleValue(self.layout_store, vl)) return false;
                        const data = self.store.stmtRow(s.data);
                        const key = data.rc.concrete;
                        if (key.op != .decref or self.layout_store.rcHelperPlan(key) == .noop) return false;
                        try stack.append(self.allocator, s.next);
                    },
                    .free => |s| {
                        if (Hooks.localDyn(self, s.value) != null) return false;
                        const vl = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.value));
                        if (!ScalarKind.isEligibleValue(self.layout_store, vl)) return false;
                        const key = self.store.rcHelper(s.rc).concrete;
                        if (key.op != .free or self.layout_store.rcHelperPlan(key) == .noop) return false;
                        try stack.append(self.allocator, s.next);
                    },
                    inline .arena_enter, .arena_exit => |s| {
                        try stack.append(self.allocator, s.next);
                    },
                    .crash => |c| {
                        switch (c.msg) {
                            .literal => {},
                            .local => |msg_local| {
                                if (Hooks.localDyn(self, msg_local) != null) return false;
                                if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, msg_local)) != .str) return false;
                            },
                        }
                    },
                    .debug => |d| {
                        if (Hooks.localDyn(self, d.message) != null) return false;
                        if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, d.message)) != .str) return false;
                        try stack.append(self.allocator, d.next);
                    },
                    .expect => |e| {
                        if (Hooks.localDyn(self, e.condition) != null) return false;
                        if (!ScalarKind.isIntLike(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, e.condition)))) return false;
                        try stack.append(self.allocator, e.next);
                    },
                    .expect_err => |ee| {
                        if (Hooks.localDyn(self, ee.message) != null) return false;
                        if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, ee.message)) != .str) return false;
                    },
                    .str_match => |sm| {
                        if (Hooks.localDyn(self, sm.source) != null) return false;
                        if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, sm.source)) != .str) return false;
                        const data = self.store.stmtRow(sm.data);
                        const steps = self.store.getStrMatchSteps(data.steps);
                        for (0..steps.len) |si| {
                            switch (GuardedList.at(steps, si).capture) {
                                .discard => {},
                                .view => |local| {
                                    if (Hooks.localDyn(self, local) != null) return false;
                                    if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, local)) != .str) return false;
                                },
                            }
                        }
                        try stack.append(self.allocator, sm.on_match);
                        try stack.append(self.allocator, sm.on_miss);
                    },
                    .str_match_set => |sms| {
                        if (Hooks.localDyn(self, sms.source) != null) return false;
                        if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, sms.source)) != .str) return false;
                        const arms = self.store.getStrMatchArms(sms.arms);
                        for (0..arms.len) |ai| {
                            const arm = GuardedList.at(arms, ai);
                            const steps = self.store.getStrMatchSteps(arm.steps);
                            for (0..steps.len) |si| {
                                switch (GuardedList.at(steps, si).capture) {
                                    .discard => {},
                                    .view => |local| {
                                        if (Hooks.localDyn(self, local) != null) return false;
                                        if (Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, local)) != .str) return false;
                                    },
                                }
                            }
                            try stack.append(self.allocator, arm.on_match);
                        }
                        try stack.append(self.allocator, sms.on_miss);
                    },
                    .comptime_exhaustiveness_failed, .runtime_error => {},
                    .assign_call_erased => |s| {
                        const assign = self.store.stmtRow(s.data);
                        if (Hooks.localDyn(self, s.target) != null or Hooks.localDyn(self, assign.closure) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        const c_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, assign.closure));
                        if (!ScalarKind.isEligibleValue(self.layout_store, t_l)) return false;
                        if (!ScalarKind.isPtrOrBox(self.layout_store, c_l)) return false;
                        const call_args = self.store.getLocalSpan(assign.args);
                        for (0..call_args.len) |ai| {
                            const a = GuardedList.at(call_args, ai);
                            if (Hooks.localDyn(self, a) != null) return false;
                            if (!ScalarKind.isEligibleValue(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, a)))) return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .assign_packed_erased_fn => |s| {
                        const assign = self.store.stmtRow(s.data);
                        if (Hooks.localDyn(self, s.target) != null) return false;
                        const t_l = Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, s.target));
                        if (!ScalarKind.isPtrOrBox(self.layout_store, t_l)) return false;
                        if (assign.capture.get()) |cap| {
                            if (Hooks.localDyn(self, cap) != null) return false;
                            if (!ScalarKind.isEligibleValue(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, cap)))) return false;
                        }
                        if (assign.reuse.get()) |reuse_local| {
                            if (Hooks.localDyn(self, reuse_local) != null) return false;
                            if (!ScalarKind.isPtrOrBox(self.layout_store, Hooks.runtimeRepresentationLayoutIdx(self, Hooks.localLayout(self, reuse_local)))) return false;
                        }
                        try stack.append(self.allocator, s.next);
                    },
                    .dyn => return false,
                }
            }
            return true;
        }

        fn patchNativeDataSymbolAt(self: *CG, patch_off: usize, dst_reg: GeneralReg, symbol: SymbolTable.Id) Allocator.Error!void {
            var tmp_emit = @TypeOf(self.codegen.emit).init(self.allocator);
            defer tmp_emit.deinit();
            switch (isa) {
                .aarch64 => {
                    try tmp_emit.adrp(dst_reg);
                    try tmp_emit.addRegRegImm12(.w64, dst_reg, dst_reg, 0);
                    std.debug.assert(tmp_emit.buf.items.len <= 16);
                    @memcpy(self.codegen.emit.buf.items[patch_off..][0..tmp_emit.buf.items.len], tmp_emit.buf.items);
                    try self.codegen.relocations.append(self.codegen.allocator, .{
                        .linked_data = .{ .offset = @intCast(patch_off), .symbol = symbol, .kind = .page21 },
                    });
                    try self.codegen.relocations.append(self.codegen.allocator, .{
                        .linked_data = .{ .offset = @intCast(patch_off + 4), .symbol = symbol, .kind = .pageoff12 },
                    });
                },
                .x86_64 => {
                    try tmp_emit.leaRegRipRel(dst_reg, 0);
                    std.debug.assert(tmp_emit.buf.items.len <= 10);
                    @memcpy(self.codegen.emit.buf.items[patch_off..][0..tmp_emit.buf.items.len], tmp_emit.buf.items);
                    try self.codegen.relocations.append(self.codegen.allocator, .{
                        .linked_data = .{ .offset = @intCast(patch_off + 3), .symbol = symbol, .kind = .rel32 },
                    });
                },
            }
        }

        fn patchNativeImmAddrAt(self: *CG, patch_off: usize, dst_reg: GeneralReg, addr: usize) Allocator.Error!void {
            var tmp_emit = @TypeOf(self.codegen.emit).init(self.allocator);
            defer tmp_emit.deinit();
            switch (isa) {
                .aarch64 => {
                    try tmp_emit.movRegImm64(dst_reg, addr);
                    std.debug.assert(tmp_emit.buf.items.len <= 16);
                },
                .x86_64 => {
                    try tmp_emit.movRegImm64(dst_reg, @bitCast(@as(i64, @intCast(addr))));
                    std.debug.assert(tmp_emit.buf.items.len <= 10);
                },
            }
            @memcpy(self.codegen.emit.buf.items[patch_off..][0..tmp_emit.buf.items.len], tmp_emit.buf.items);
        }

        fn patchNativePcRelAt(self: *CG, patch_off: usize, dst_reg: GeneralReg, target_off: ?usize) Allocator.Error!void {
            var tmp_emit = @TypeOf(self.codegen.emit).init(self.allocator);
            defer tmp_emit.deinit();
            switch (isa) {
                .aarch64 => {
                    if (target_off) |to| {
                        const parts = CodeGen.pcRelParts(patch_off, to);
                        try tmp_emit.pcRelAddrSequence(dst_reg, .IP1, parts.lo16, parts.hi16, parts.subtract);
                    } else {
                        try tmp_emit.pcRelAddrSequence(dst_reg, .IP1, 0, 0, false);
                    }
                    std.debug.assert(tmp_emit.buf.items.len <= 16);
                },
                .x86_64 => {
                    const rel: i32 = if (target_off) |to|
                        @intCast(@as(i64, @intCast(to)) - @as(i64, @intCast(patch_off)) - 7)
                    else
                        0;
                    try tmp_emit.leaRegRipRel(dst_reg, rel);
                    std.debug.assert(tmp_emit.buf.items.len <= 10);
                },
            }
            @memcpy(self.codegen.emit.buf.items[patch_off..][0..tmp_emit.buf.items.len], tmp_emit.buf.items);
        }

        /// Compile `proc_id` via `src/backend/native/` (`LirToMach -> MachOpt -> Schedule -> RegAlloc -> EmitPipeline`),
        /// wiring direct call patches, cold `roc_crashed` trap stubs, and bottom-up IPRA clobber masks.
        pub fn compileProcWithNativeMachPipeline(self: *CG, proc_id: lir.LIR.LirProcSpecId, proc: LirProcSpec) Allocator.Error!void {
            const native_isa = switch (isa) {
                .aarch64 => if (comptime machine_abi.isWindows())
                    MachIR.NativeIsa.aarch64_windows
                else
                    MachIR.NativeIsa.aarch64,
                .x86_64 => if (comptime machine_abi.isWindows())
                    MachIR.NativeIsa.x86_64_windows
                else
                    MachIR.NativeIsa.x86_64,
            };
            // Reserve `roc_ops` (`X20` on AArch64, `R12` on x86-64) so calls into `LirCodeGen`
            // procs and cold `roc_crashed` trap stubs always see live `roc_ops`.
            const roc_ops_reserved_mask: u32 = switch (isa) {
                .aarch64 => @as(u32, 1) << 20,
                .x86_64 => @as(u32, 1) << 12,
            };
            const IpraCtx = struct {
                reg: *const collections.DenseMap(u32, CompiledProc),
                ext: []const ?NativeRegAlloc.ClobberMasks,
                layouts: *const layout.Store,
                optimize_native: bool,
                fn lookup(raw: *const anyopaque, sym_id: u32) ?NativeRegAlloc.ClobberMasks {
                    const ctx: *const @This() = @ptrCast(@alignCast(raw));
                    if (ctx.reg.get(sym_id)) |entry| {
                        const gpr = entry.clobbered_gpr_mask orelse return null;
                        const fpr = entry.clobbered_fpr_mask orelse return null;
                        return .{ .gpr = gpr, .fpr = fpr };
                    }
                    if (sym_id < ctx.ext.len) return ctx.ext[sym_id];
                    return null;
                }
                fn rcLookup(raw: *const anyopaque, rc_key: u64) ?NativeRegAlloc.ClobberMasks {
                    if (comptime !(isa == .aarch64 and !machine_abi.isWindows())) return null;
                    const ctx: *const @This() = @ptrCast(@alignCast(raw));
                    if (!ctx.optimize_native) return null;
                    const key = layout.RcHelperKey.decode(rc_key);
                    const unwrapped = unwrapTrivialRcChild(ctx.layouts, key.op, key, 0);
                    return switch (ctx.layouts.rcHelperPlan(unwrapped.key)) {
                        // Pure leaf zero-frame AArch64 helpers in `DevBridge` clobber only
                        // X0, X2, X3 (plus IP0/IP1 reserved for linker veneers) and zero FPRs.
                        .str_incref, .box_incref => if (unwrapped.offset <= 4095) .{
                            .gpr = (@as(u32, 1) << 0) | (@as(u32, 1) << 2) | (@as(u32, 1) << 3) | (@as(u32, 1) << 16) | (@as(u32, 1) << 17),
                            .fpr = 0,
                        } else null,
                        .noop,
                        .str_decref,
                        .str_free,
                        .list_incref,
                        .list_decref,
                        .list_free,
                        .list_decref_queued,
                        .list_free_queued,
                        .box_decref,
                        .box_free,
                        .box_decref_queued,
                        .box_free_queued,
                        .erased_callable_incref,
                        .erased_callable_decref,
                        .erased_callable_free,
                        .struct_,
                        .tag_union,
                        .closure,
                        => null,
                    };
                }
            };
            const StaticWordsCtx = struct {
                own: *const collections.DenseMap(lir.LIR.StaticDataId, StaticDataSymbol),
                borrowed: ?*const CG,
                fn lookup(ctx_ptr: *const anyopaque, id: lir.LIR.StaticDataId) NativeLirToMach.StaticDataConstWords {
                    const ctx: *const @This() = @ptrCast(@alignCast(ctx_ptr));
                    if (ctx.own.get(id)) |sym| {
                        return .{ .word1 = sym.word1_const, .word2 = sym.word2_const };
                    }
                    if (ctx.borrowed) |src| {
                        if (src.static_data_symbols.get(id)) |sym| {
                            return .{ .word1 = sym.word1_const, .word2 = sym.word2_const };
                        }
                    }
                    return .{};
                }
            };
            const static_words_ctx = StaticWordsCtx{ .own = &self.static_data_symbols, .borrowed = self.borrowed_static_data_symbols };
            const ipra_ctx = IpraCtx{
                .reg = &self.proc_registry,
                .ext = self.external_ipra_clobbers,
                .layouts = self.layout_store,
                .optimize_native = self.optimize_native,
            };
            const compiled_res = NativeEmitPipeline.compileLirProcWithOptions(
                self.allocator,
                native_isa,
                self.store,
                self.layout_store,
                proc_id,
                if (proc.abi == .erased_callable or proc.abi == .erased_record) .c_abi else .roc_internal,
                .{
                    .ipra = .{ .ctx = &ipra_ctx, .lookupFn = IpraCtx.lookup, .rcLookupFn = IpraCtx.rcLookup },
                    .reserved_gpr_mask = roc_ops_reserved_mask,
                    .emit_trap_stubs = true,
                    .run_mach_opt = true,
                    .max_in_reg_ret_bytes = if (comptime isa == .aarch64) 24 else 16,
                    .align_128bit_params = (comptime isa == .aarch64),
                    .erased_capture_prefix = self.erased_capture_prefix,
                    .is_baseline_v1 = (self.cpu_level == .v1),
                    .static_data_words = .{ .ctx = &static_words_ctx, .lookupFn = StaticWordsCtx.lookup },
                },
            );
            var compiled = compiled_res catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                // Invariant: `isPureScalarNativePipelineEligible` guarantees exact structural fit.
                error.UnsupportedStmt,
                error.BranchOutOfRange,
                error.UnassignedVReg,
                error.IllegalPhysicalReg,
                error.CalleeSavedNotRecorded,
                error.CallerSavedAcrossCall,
                error.OverlappingLocationConflict,
                => base.invariant("native MachIR pipeline failed on structurally eligible proc: {s}", .{@errorName(err)}),
            };
            defer compiled.deinit();

            const code_start = self.codegen.currentOffset();
            try self.codegen.emit.buf.appendSlice(self.allocator, compiled.code);

            // Register all branch/call sites in strictly increasing code-offset order (required on AArch64).
            if (comptime isa == .aarch64) {
                var ci: usize = 0;
                var ri: usize = 0;
                var bi: usize = 0;
                var rti: usize = 0;
                var ti: usize = 0;
                while (ci < compiled.call_patches.len or
                    ri < compiled.rc_helper_patches.len or
                    bi < compiled.builtin_call_patches.len or
                    rti < compiled.runtime_call_patches.len or
                    ti < compiled.trap_stubs.len)
                {
                    const c_off: usize = if (ci < compiled.call_patches.len) compiled.call_patches[ci].instr_offset else std.math.maxInt(usize);
                    const r_off: usize = if (ri < compiled.rc_helper_patches.len) compiled.rc_helper_patches[ri].instr_offset else std.math.maxInt(usize);
                    const b_off: usize = if (bi < compiled.builtin_call_patches.len) compiled.builtin_call_patches[bi].instr_offset else std.math.maxInt(usize);
                    const rt_off: usize = if (rti < compiled.runtime_call_patches.len) compiled.runtime_call_patches[rti].instr_offset else std.math.maxInt(usize);
                    const t_off: usize = if (ti < compiled.trap_stubs.len) compiled.trap_stubs[ti].patch_offset else std.math.maxInt(usize);
                    if (c_off <= r_off and c_off <= b_off and c_off <= rt_off and c_off <= t_off) {
                        const target_proc: lir.LIR.LirProcSpecId = @fromBackingInt(compiled.call_patches[ci].target_symbol_id);
                        const target_spec = self.store.getProcSpec(target_proc);
                        if (target_spec.linked) {
                            const sym = try Hooks.linkedProcSymbol(self, target_spec.identity);
                            const reloc_index: u32 = @intCast(self.codegen.relocations.items.len);
                            try self.codegen.relocations.append(self.codegen.allocator, .{
                                .linked_function = .{
                                    .offset = @intCast(code_start + c_off),
                                    .symbol = sym,
                                    .kind = .aarch64_call26,
                                },
                            });
                            try self.codegen.registerExternalExternCallSite(code_start + c_off, reloc_index);
                        } else {
                            try self.codegen.registerExternalBranchSite(code_start + c_off, .call);
                        }
                        ci += 1;
                    } else if (r_off <= b_off and r_off <= rt_off and r_off <= t_off) {
                        try self.codegen.registerExternalBranchSite(code_start + r_off, .call);
                        ri += 1;
                    } else if (b_off <= rt_off and b_off <= t_off) {
                        switch (self.generation_mode) {
                            .native_execution => {
                                try self.codegen.registerExternalBranchSite(code_start + b_off, .call);
                            },
                            .shim_execution, .object_file => {
                                const sym = try Hooks.builtinSymbol(self, compiled.builtin_call_patches[bi].builtin_fn);
                                const reloc_index: u32 = @intCast(self.codegen.relocations.items.len);
                                try self.codegen.relocations.append(self.codegen.allocator, .{
                                    .linked_function = .{
                                        .offset = @intCast(code_start + b_off),
                                        .symbol = sym,
                                        .kind = .aarch64_call26,
                                    },
                                });
                                try self.codegen.registerExternalExternCallSite(code_start + b_off, reloc_index);
                            },
                        }
                        bi += 1;
                    } else if (rt_off <= t_off) {
                        switch (self.generation_mode) {
                            .native_execution => {
                                try self.codegen.registerExternalBranchSite(code_start + rt_off, .call);
                            },
                            .shim_execution, .object_file => {
                                const sym = try self.codegen.symbols.intern(self.allocator, compiled.runtime_call_patches[rti].symbol.name(), .shared);
                                const reloc_index: u32 = @intCast(self.codegen.relocations.items.len);
                                try self.codegen.relocations.append(self.codegen.allocator, .{
                                    .linked_function = .{
                                        .offset = @intCast(code_start + rt_off),
                                        .symbol = sym,
                                        .kind = .aarch64_call26,
                                    },
                                });
                                try self.codegen.registerExternalExternCallSite(code_start + rt_off, reloc_index);
                            },
                        }
                        rti += 1;
                    } else {
                        try self.codegen.registerExternalBranchSite(code_start + t_off, .jump);
                        ti += 1;
                    }
                }
            }

            // Patch fixed-size 64-bit runtime address loads (`static_str`, `static_data`, `proc`, `rc_helper`).
            var scheduled_rc_addr = false;
            for (compiled.addr_patches) |ap| {
                const patch_off = code_start + ap.instr_offset;
                const dst_reg: GeneralReg = @fromBackingInt(@intCast(ap.dst_reg));
                switch (ap.target) {
                    .static_str => |backing| {
                        switch (self.generation_mode) {
                            .native_execution => {
                                const static_backing_bytes = Hooks.staticStringEntry(self, backing).bytes;
                                Hooks.verifyStaticStringBytes(static_backing_bytes);
                                try patchNativeImmAddrAt(self, patch_off, dst_reg, @intFromPtr(static_backing_bytes.ptr));
                            },
                            .shim_execution, .object_file => {
                                const sym = try Hooks.staticStringSymbol(self, backing);
                                try patchNativeDataSymbolAt(self, patch_off, dst_reg, sym);
                            },
                        }
                    },
                    .static_data => |sd_id| {
                        self.fragment_context.static_data = true;
                        switch (self.generation_mode) {
                            .native_execution => {
                                try patchNativeImmAddrAt(self, patch_off, dst_reg, Hooks.nativeStaticDataAddress(self, sd_id));
                            },
                            .shim_execution, .object_file => {
                                if (!self.static_data_symbols.contains(sd_id)) {
                                    if (self.borrowed_static_data_symbols) |source| {
                                        if (source.static_data_symbols.get(sd_id)) |entry| {
                                            try self.static_data_symbols.putNoClobber(sd_id, .{
                                                .name = entry.name,
                                                .is_all_zero = entry.is_all_zero,
                                            });
                                        }
                                    }
                                }
                                const entry = self.static_data_symbols.getPtr(sd_id) orelse {
                                    base.invariant("Dev/codegen invariant violated: static value {d} has no producer declaration", .{@backingInt(sd_id)});
                                };
                                if (entry.symbol == null) entry.symbol = try self.codegen.symbols.internInternal(self.allocator, entry.name, .program);
                                try patchNativeDataSymbolAt(self, patch_off, dst_reg, entry.symbol.?);
                            },
                        }
                    },
                    .proc => |target_proc| {
                        const spec = self.store.getProcSpec(target_proc);
                        if (spec.linked) {
                            try patchNativeDataSymbolAt(self, patch_off, dst_reg, try Hooks.linkedProcSymbol(self, spec.identity));
                        } else {
                            const compiled_target = try Hooks.compiledProcForId(self, target_proc);
                            if (compiled_target.code_start.get()) |target_off| {
                                try patchNativePcRelAt(self, patch_off, dst_reg, target_off);
                                try self.internal_addr_patches.append(self.allocator, .{
                                    .instr_offset = patch_off,
                                    .target_offset = target_off,
                                });
                                try self.code_refs.append(self.allocator, .{
                                    .site = patch_off,
                                    .form = .addr,
                                    .target = .{ .proc = compiled_target.id },
                                });
                            } else {
                                try patchNativePcRelAt(self, patch_off, dst_reg, null);
                                try self.pending_proc_addrs.append(self.allocator, .{
                                    .instr_offset = patch_off,
                                    .target_proc = target_proc,
                                });
                            }
                        }
                    },
                    .rc_helper => |rc_key| {
                        try patchNativePcRelAt(self, patch_off, dst_reg, null);
                        try self.pending_rc_addrs.append(self.allocator, .{
                            .instr_offset = patch_off,
                            .target_key = rc_key,
                        });
                        try Hooks.scheduleRcHelper(self, RcHelperVariant.decode(rc_key));
                        scheduled_rc_addr = true;
                    },
                    .message => |msg| {
                        const msg_offset = try Hooks.internMessage(self, msg);
                        try patchNativePcRelAt(self, patch_off, dst_reg, null);
                        try self.pending_message_addrs.append(self.allocator, .{
                            .instr_offset = patch_off,
                            .message_offset = msg_offset,
                        });
                    },
                    .expect_site => |site| {
                        if (self.relocatable_expect_sites) {
                            var tmp_emit = @TypeOf(self.codegen.emit).init(self.allocator);
                            defer tmp_emit.deinit();
                            switch (isa) {
                                .x86_64 => {
                                    try tmp_emit.movRegImm32ZeroExtend(dst_reg, site);
                                    std.debug.assert(tmp_emit.buf.items.len <= 10);
                                    @memcpy(self.codegen.emit.buf.items[patch_off..][0..tmp_emit.buf.items.len], tmp_emit.buf.items);
                                    try self.codegen.relocations.append(self.allocator, .{ .linked_data = .{
                                        .offset = @intCast(patch_off + tmp_emit.buf.items.len - 4),
                                        .symbol = try self.codegen.symbols.intern(self.allocator, relocation_mod.expect_site_base_symbol, .shared),
                                        .kind = .abs32_field,
                                    } });
                                },
                                .aarch64 => {
                                    try tmp_emit.ldrLiteral64(dst_reg, 8);
                                    try tmp_emit.b(12);
                                    try tmp_emit.literal64(site);
                                    std.debug.assert(tmp_emit.buf.items.len == 16);
                                    @memcpy(self.codegen.emit.buf.items[patch_off..][0..16], tmp_emit.buf.items);
                                    try self.codegen.relocations.append(self.allocator, .{ .linked_data = .{
                                        .offset = @intCast(patch_off + 8),
                                        .symbol = try self.codegen.symbols.intern(self.allocator, relocation_mod.expect_site_base_symbol, .shared),
                                        .kind = .abs64_field,
                                    } });
                                },
                            }
                        } else {
                            try patchNativeImmAddrAt(self, patch_off, dst_reg, site);
                        }
                    },
                    .builtin => |builtin_fn| {
                        switch (self.generation_mode) {
                            .native_execution => {
                                try patchNativeImmAddrAt(self, patch_off, dst_reg, builtin_fn.wrapperAddress());
                            },
                            .shim_execution, .object_file => {
                                try patchNativeDataSymbolAt(self, patch_off, dst_reg, try Hooks.builtinSymbol(self, builtin_fn));
                            },
                        }
                    },
                }
            }

            // Record relocatable direct internal calls for `patchPendingCalls` (or linker relocations for `linked`).
            for (compiled.call_patches) |cp| {
                const target_proc: lir.LIR.LirProcSpecId = @fromBackingInt(cp.target_symbol_id);
                const target_spec = self.store.getProcSpec(target_proc);
                if (target_spec.linked) {
                    if (comptime isa == .x86_64) {
                        const sym = try Hooks.linkedProcSymbol(self, target_spec.identity);
                        try self.codegen.relocations.append(self.codegen.allocator, .{
                            .linked_function = .{
                                .offset = @intCast(code_start + cp.instr_offset + 1),
                                .symbol = sym,
                                .kind = .x86_call_rel32,
                            },
                        });
                    }
                } else {
                    try self.pending_calls.append(self.allocator, .{
                        .call_site = code_start + cp.instr_offset,
                        .target_proc = target_proc,
                    });
                }
            }

            // Record explicit LIR RC helper call sites and schedule helpers for worklist compilation.
            for (compiled.rc_helper_patches) |rcp| {
                try self.pending_rc_calls.append(self.allocator, .{
                    .instr_offset = code_start + rcp.instr_offset,
                    .target_key = rcp.target_key,
                });
                try Hooks.scheduleRcHelper(self, RcHelperVariant.decode(rcp.target_key));
            }

            // Wire C-ABI builtin call sites (relocations for object/shim, tail trampolines for JIT).
            if (compiled.builtin_call_patches.len > 0) {
                switch (self.generation_mode) {
                    .native_execution => {
                        const TrampolineEntry = struct { builtin_fn: BuiltinFn, target: usize };
                        var seen: [16]TrampolineEntry = undefined;
                        var seen_len: usize = 0;
                        for (compiled.builtin_call_patches) |bp| {
                            var stub_target: ?usize = null;
                            for (seen[0..seen_len]) |entry| {
                                if (entry.builtin_fn == bp.builtin_fn) {
                                    stub_target = entry.target;
                                    break;
                                }
                            }
                            if (stub_target == null) {
                                const target = self.codegen.currentOffset();
                                switch (isa) {
                                    .aarch64 => {
                                        try self.codegen.emit.movRegImm64(.IP0, bp.builtin_fn.wrapperAddress());
                                        try self.codegen.emit.brReg(.IP0);
                                    },
                                    .x86_64 => {
                                        try self.codegen.emit.movRegImm64(.R11, @bitCast(@as(i64, @intCast(bp.builtin_fn.wrapperAddress()))));
                                        try self.codegen.emit.jmpReg(.R11);
                                    },
                                }
                                stub_target = target;
                                if (seen_len < seen.len) {
                                    seen[seen_len] = .{ .builtin_fn = bp.builtin_fn, .target = target };
                                    seen_len += 1;
                                }
                            }
                            try Hooks.patchCallTarget(self, code_start + bp.instr_offset, stub_target.?);
                        }
                    },
                    .shim_execution, .object_file => {
                        if (comptime isa == .x86_64) {
                            for (compiled.builtin_call_patches) |bp| {
                                const sym = try Hooks.builtinSymbol(self, bp.builtin_fn);
                                try self.codegen.relocations.append(self.codegen.allocator, .{
                                    .linked_function = .{
                                        .offset = @intCast(code_start + bp.instr_offset + 1),
                                        .symbol = sym,
                                        .kind = .x86_call_rel32,
                                    },
                                });
                            }
                        }
                    },
                }
            }

            // Wire host runtime symbol call sites (relocations for object/shim, tail trampolines for JIT).
            if (compiled.runtime_call_patches.len > 0) {
                switch (self.generation_mode) {
                    .native_execution => {
                        const RtTrampolineEntry = struct { symbol: builtins.in_process_host.Symbol, target: usize };
                        var seen: [8]RtTrampolineEntry = undefined;
                        var seen_len: usize = 0;
                        for (compiled.runtime_call_patches) |rp| {
                            var stub_target: ?usize = null;
                            for (seen[0..seen_len]) |entry| {
                                if (entry.symbol == rp.symbol) {
                                    stub_target = entry.target;
                                    break;
                                }
                            }
                            if (stub_target == null) {
                                const target = self.codegen.currentOffset();
                                switch (isa) {
                                    .aarch64 => {
                                        try self.codegen.emit.movRegImm64(.IP0, rp.symbol.address());
                                        try self.codegen.emit.brReg(.IP0);
                                    },
                                    .x86_64 => {
                                        try self.codegen.emit.movRegImm64(.R11, @bitCast(@as(i64, @intCast(rp.symbol.address()))));
                                        try self.codegen.emit.jmpReg(.R11);
                                    },
                                }
                                stub_target = target;
                                if (seen_len < seen.len) {
                                    seen[seen_len] = .{ .symbol = rp.symbol, .target = target };
                                    seen_len += 1;
                                }
                            }
                            try Hooks.patchCallTarget(self, code_start + rp.instr_offset, stub_target.?);
                        }
                    },
                    .shim_execution, .object_file => {
                        if (comptime isa == .x86_64) {
                            for (compiled.runtime_call_patches) |rp| {
                                const sym = try self.codegen.symbols.intern(self.allocator, rp.symbol.name(), .shared);
                                try self.codegen.relocations.append(self.codegen.allocator, .{
                                    .linked_function = .{
                                        .offset = @intCast(code_start + rp.instr_offset + 1),
                                        .symbol = sym,
                                        .kind = .x86_call_rel32,
                                    },
                                });
                            }
                        }
                    },
                }
            }

            // Emit cold `roc_crashed` stubs for overflow/crash traps and patch their branches.
            const uses_frame = compiled.uses_frame;
            if (compiled.trap_stubs.len > 0) {
                const saved_free_general = self.codegen.free_general;
                const saved_free_float = self.codegen.free_float;
                const saved_trap_stack_offset = self.codegen.stack_offset;
                defer {
                    self.codegen.free_general = saved_free_general;
                    self.codegen.free_float = saved_free_float;
                    self.codegen.stack_offset = saved_trap_stack_offset;
                }
                self.codegen.free_general = CodeGen.INITIAL_FREE_GENERAL;
                self.codegen.free_float = CodeGen.INITIAL_FREE_FLOAT;

                // Deduplicate cold `roc_crashed` stubs per `(message, checked_error)` within this procedure
                // so repeated overflow/bounds/division traps jump to one shared cold stub instead of
                // duplicating ~60 bytes of crash code per trap site.
                const EmittedTrapStub = struct {
                    message: []const u8,
                    checked_error: bool,
                    target: usize,
                };
                var emitted_stubs = std.ArrayList(EmittedTrapStub).empty;
                defer emitted_stubs.deinit(self.allocator);

                for (compiled.trap_stubs) |stub| {
                    var existing_target: ?usize = null;
                    for (emitted_stubs.items) |prev| {
                        if (prev.checked_error == stub.checked_error and std.mem.eql(u8, prev.message, stub.message)) {
                            existing_target = prev.target;
                            break;
                        }
                    }
                    const stub_target = existing_target orelse blk_new_stub: {
                        const t = self.codegen.currentOffset();
                        if (comptime isa == .x86_64) {
                            if (comptime machine_abi.isWindows()) {
                                // EmitPipeline guarantees a valid RBP frame for every Win64 proc with trap stubs.
                                // Allocate a 16-byte R12-save slot below the proc's frame so CallBuilder.init
                                // writes strictly inside allocated stack (zero red-zone access, 16B aligned).
                                std.debug.assert(uses_frame);
                                try self.codegen.emit.subRegImm32(.w64, .RSP, 16);
                                self.codegen.stack_offset = -@as(i32, @intCast(compiled.stack_alloc));
                            } else if (!uses_frame) {
                                // Align RSP to 0 mod 16 before CALL roc_crashed on leaf x86-64 procs.
                                try self.codegen.emit.push(.RBP);
                            }
                        }
                        if (stub.checked_error) {
                            try Hooks.emitCheckedErrorCrash(self, stub.message);
                        } else {
                            try Hooks.emitRocCrash(self, stub.message);
                        }
                        try Hooks.emitTrap(self);
                        try emitted_stubs.append(self.allocator, .{
                            .message = stub.message,
                            .checked_error = stub.checked_error,
                            .target = t,
                        });
                        break :blk_new_stub t;
                    };
                    switch (isa) {
                        .aarch64 => try self.codegen.patchJump(code_start + stub.patch_offset, stub_target),
                        .x86_64 => try self.codegen.patchJump(code_start + stub.patch_offset + 1, stub_target),
                    }
                }
            }

            self.last_compiled_clobbers = .{
                .gpr = compiled.clobbered_gpr_mask,
                .fpr = compiled.clobbered_fpr_mask,
            };

            const code_end = self.codegen.currentOffset();
            const key: u32 = @backingInt(proc_id);
            const entry_val: CompiledProc = .{
                .id = proc_id,
                .code_start = .some(@intCast(code_start)),
                .code_end = code_end,
                .name = proc.name,
                .args = proc.args,
                .prologue_size = compiled.prologue_size,
                .stack_alloc = compiled.stack_alloc,
                .frame_size = compiled.stack_alloc,
                .callee_saved_mask = compiled.callee_saved_used_mask,
                .epilogue_offset = compiled.epilogue_offset,
                .uses_frame_pointer = uses_frame,
                .clobbered_gpr_mask = compiled.clobbered_gpr_mask,
                .clobbered_fpr_mask = compiled.clobbered_fpr_mask,
            };
            try self.proc_registry.put(key, entry_val);
            try self.code_regions.append(self.allocator, .{
                .start = code_start,
                .end = code_end,
                .entry = 0,
                .kind = .{ .proc = proc_id },
            });
            try Hooks.recordUnwindFunction(
                self,
                code_start,
                code_end,
                compiled.prologue_size,
                compiled.stack_alloc,
                compiled.stack_alloc,
                compiled.callee_saved_used_mask,
                compiled.epilogue_offset,
                uses_frame,
            );
            try Hooks.registerAssembledProc(self, proc.identity, code_start);
            if (compiled.rc_helper_patches.len > 0 or scheduled_rc_addr) {
                try Hooks.maybeDrainRcHelpers(self);
            }
        }

        fn queuedDropMode(atomicity: lir.LIR.RcAtomicity) builtins.utils.DropMode {
            return switch (atomicity) {
                .atomic => .decref_atomic,
                .single_thread => .decref_single_thread,
            };
        }

        /// Result of emitting an AArch64 zero-frame / shrinkwrapped RC helper fast path.
        pub const ShrinkwrapResult = struct {
            sw_callee_mask: u32,
            ret_off: usize,
        };

        /// Emit Z3 rules #251 & #290 zero-frame tail-call and zero-spill AArch64 fast paths
        /// for hot RC helpers. Returns `null` when the helper falls back to the general RC emitter.
        /// Disabled on Windows ARM64, where SEH `.xdata` requires a frame prologue at offset 0.
        pub fn tryEmitAArch64ShrinkwrapRcHelper(
            self: *CG,
            payload: RcHelperVariant,
            helper_plan: layout.RcHelperPlan,
        ) Allocator.Error!?ShrinkwrapResult {
            if (comptime !(isa == .aarch64 and !machine_abi.isWindows())) return null;
            if (!self.optimize_native) return null;
            const single_thread = payload.atomicity == .single_thread;
            const rc_atomicity: LowLevelBuiltins.RcAtomicity = if (single_thread) .single_thread else .atomic;
            const emitA64BuiltinTailCall = struct {
                fn call(s: *CG, bfn: BuiltinFn) Allocator.Error!void {
                    switch (s.generation_mode) {
                        .native_execution => {
                            try s.codegen.emit.movRegImm64(.IP0, @bitCast(@as(u64, bfn.wrapperAddress())));
                            try s.codegen.emit.brReg(.IP0);
                        },
                        .shim_execution, .object_file => {
                            try s.codegen.emitExternTailCall(try Hooks.builtinSymbol(s, bfn));
                        },
                    }
                }
            }.call;
            const emitA64BuiltinCall = struct {
                fn call(s: *CG, bfn: BuiltinFn) Allocator.Error!void {
                    switch (s.generation_mode) {
                        .native_execution => {
                            try s.codegen.emit.movRegImm64(.IP0, @bitCast(@as(u64, bfn.wrapperAddress())));
                            try s.codegen.emit.blrReg(.IP0);
                        },
                        .shim_execution, .object_file => {
                            try s.codegen.emitExternCall(try Hooks.builtinSymbol(s, bfn));
                        },
                    }
                }
            }.call;
            const ShortBr = struct {
                fn word(cg: anytype, inst: u32) Allocator.Error!void {
                    const bytes: [4]u8 = @bitCast(inst);
                    try cg.emit.buf.appendSlice(cg.emit.allocator, &bytes);
                }
                fn cbz(cg: anytype, reg: GeneralReg) Allocator.Error!usize {
                    const off = cg.currentOffset();
                    try word(cg, 0xB400_0000 | @as(u32, reg.enc()));
                    return off;
                }
                fn cbzW(cg: anytype, reg: GeneralReg) Allocator.Error!usize {
                    const off = cg.currentOffset();
                    try word(cg, 0x3400_0000 | @as(u32, reg.enc()));
                    return off;
                }
                fn cbnzW(cg: anytype, reg: GeneralReg) Allocator.Error!usize {
                    const off = cg.currentOffset();
                    try word(cg, 0x3500_0000 | @as(u32, reg.enc()));
                    return off;
                }
                fn tbnz63(cg: anytype, reg: GeneralReg) Allocator.Error!usize {
                    const off = cg.currentOffset();
                    try word(cg, 0xB7F8_0000 | @as(u32, reg.enc()));
                    return off;
                }
                fn bcond(cg: anytype, cond: @TypeOf(cg.emit).Condition) Allocator.Error!usize {
                    const off = cg.currentOffset();
                    try cg.emit.bcond(cond, 0);
                    return off;
                }
                fn patch(cg: anytype, loc: usize, target: usize) void {
                    const delta_bytes: i32 = @as(i32, @intCast(target)) - @as(i32, @intCast(loc));
                    const imm19: u19 = @bitCast(@as(i19, @intCast(@divExact(delta_bytes, 4))));
                    const orig = std.mem.readInt(u32, cg.emit.buf.items[loc..][0..4], .little);
                    const patched = (orig & ~(@as(u32, 0x7FFFF) << 5)) | (@as(u32, imm19) << 5);
                    std.mem.writeInt(u32, cg.emit.buf.items[loc..][0..4], patched, .little);
                }
                fn patchTbnz(cg: anytype, loc: usize, target: usize) void {
                    const delta_bytes: i32 = @as(i32, @intCast(target)) - @as(i32, @intCast(loc));
                    const imm14: u14 = @bitCast(@as(i14, @intCast(@divExact(delta_bytes, 4))));
                    const orig = std.mem.readInt(u32, cg.emit.buf.items[loc..][0..4], .little);
                    const patched = (orig & ~(@as(u32, 0x3FFF) << 5)) | (@as(u32, imm14) << 5);
                    std.mem.writeInt(u32, cg.emit.buf.items[loc..][0..4], patched, .little);
                }
            };
            const InlineLeaf = struct {
                fn strIncref(s: *CG, is_single_thread: bool, check_null: bool, field_offset: u32) Allocator.Error!usize {
                    // Zero-frame, zero-call leaf AArch64 Str incref (clobbers only X0, X2, X3).
                    comptime std.debug.assert(str_bytes_offset == 0 and str_capacity_offset == 8 and str_len_offset == 16);
                    const null_ret: ?usize = if (check_null) try ShortBr.cbz(&s.codegen, .X0) else null;
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X2, .X0, str_len_offset);
                    const small_ret = try ShortBr.tbnz63(&s.codegen, .X2);
                    try ShortBr.word(&s.codegen, 0xA940_0800); // LDP X0, X2, [X0]
                    try ShortBr.word(&s.codegen, 0x927F_F843); // AND X3, X2, #-2
                    try ShortBr.word(&s.codegen, 0xF240_005F); // TST X2, #1
                    try ShortBr.word(&s.codegen, 0x9A83_0000); // CSEL X0, X0, X3, EQ
                    try ShortBr.word(&s.codegen, 0x927D_F000); // AND X0, X0, #-8
                    const zero_ret = try ShortBr.cbz(&s.codegen, .X0);
                    try s.codegen.emit.ldurRegMem(.w64, .X2, .X0, -8);
                    const imm_ret = try ShortBr.cbz(&s.codegen, .X2);
                    if (is_single_thread) {
                        try s.codegen.emit.addRegRegReg(.w64, .X2, .X2, .X1);
                        try s.codegen.emit.sturRegMem(.w64, .X2, .X0, -8);
                    } else if (comptime machine_abi == .aarch64_apple) {
                        try s.codegen.emit.subRegRegImm12(.w64, .X0, .X0, 8);
                        try ShortBr.word(&s.codegen, 0xF821_001F); // STADD X1, [X0]
                    } else {
                        try s.codegen.emit.subRegRegImm12(.w64, .X0, .X0, 8);
                        try ShortBr.word(&s.codegen, 0xC85F_7C02); // LDXR X2, [X0]
                        try s.codegen.emit.addRegRegReg(.w64, .X2, .X2, .X1);
                        try ShortBr.word(&s.codegen, 0xC803_7C02); // STXR W3, X2, [X0]
                        try ShortBr.word(&s.codegen, 0x35FF_FFA3); // CBNZ W3, -12
                    }
                    const ro = s.codegen.currentOffset();
                    if (null_ret) |nr| ShortBr.patch(&s.codegen, nr, ro);
                    ShortBr.patchTbnz(&s.codegen, small_ret, ro);
                    ShortBr.patch(&s.codegen, zero_ret, ro);
                    ShortBr.patch(&s.codegen, imm_ret, ro);
                    try s.codegen.emit.ret();
                    return ro;
                }

                fn strDecref(s: *CG, is_single_thread: bool, atom_ll: LowLevelBuiltins.RcAtomicity, check_null: bool, field_offset: u32) Allocator.Error!usize {
                    // Zero-frame single-hop AArch64 Str decref: inline fast path, tail-call
                    // `free_data_ptr` only when refcount reaches zero.
                    comptime std.debug.assert(str_bytes_offset == 0 and str_capacity_offset == 8 and str_len_offset == 16);
                    const null_ret: ?usize = if (check_null) try ShortBr.cbz(&s.codegen, .X0) else null;
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X2, .X0, str_len_offset);
                    const small_ret = try ShortBr.tbnz63(&s.codegen, .X2);
                    try ShortBr.word(&s.codegen, 0xA940_0800); // LDP X0, X2, [X0]
                    try ShortBr.word(&s.codegen, 0x927F_F843); // AND X3, X2, #-2
                    try ShortBr.word(&s.codegen, 0xF240_005F); // TST X2, #1
                    try ShortBr.word(&s.codegen, 0x9A83_0000); // CSEL X0, X0, X3, EQ
                    try ShortBr.word(&s.codegen, 0x927D_F000); // AND X0, X0, #-8
                    const zero_ret = try ShortBr.cbz(&s.codegen, .X0);
                    try s.codegen.emit.ldurRegMem(.w64, .X2, .X0, -8);
                    const imm_ret = try ShortBr.cbz(&s.codegen, .X2);
                    const free_jmp = if (is_single_thread) blk_st: {
                        try s.codegen.emit.subRegRegImm12(.w64, .X2, .X2, 1);
                        try s.codegen.emit.sturRegMem(.w64, .X2, .X0, -8);
                        break :blk_st try ShortBr.cbz(&s.codegen, .X2);
                    } else if (comptime machine_abi == .aarch64_apple) blk_lse: {
                        // Release-only atomic decrement on the hot path; the acquire fence (`DMB ISH`)
                        // runs only on the cold `old_rc == 1` free path below.
                        try s.codegen.emit.subRegRegImm12(.w64, .X3, .X0, 8);
                        try ShortBr.word(&s.codegen, 0x9280_0002); // MOV X2, #-1
                        try ShortBr.word(&s.codegen, 0xF862_0062); // LDADDL X2, X2, [X3]
                        try s.codegen.emit.cmpRegImm12(.w64, .X2, 1);
                        break :blk_lse try ShortBr.bcond(&s.codegen, .eq);
                    } else blk_llsc: {
                        try s.codegen.emit.subRegRegImm12(.w64, .X3, .X0, 8);
                        try ShortBr.word(&s.codegen, 0xC85F_7C62); // LDXR X2, [X3]
                        try s.codegen.emit.subRegRegImm12(.w64, .X4, .X2, 1);
                        try ShortBr.word(&s.codegen, 0xC805_FC64); // STLXR W5, X4, [X3]
                        try ShortBr.word(&s.codegen, 0x35FF_FFA5); // CBNZ W5, -12
                        try s.codegen.emit.cmpRegImm12(.w64, .X2, 1);
                        break :blk_llsc try ShortBr.bcond(&s.codegen, .eq);
                    };
                    const ro = s.codegen.currentOffset();
                    if (null_ret) |nr| ShortBr.patch(&s.codegen, nr, ro);
                    ShortBr.patchTbnz(&s.codegen, small_ret, ro);
                    ShortBr.patch(&s.codegen, zero_ret, ro);
                    ShortBr.patch(&s.codegen, imm_ret, ro);
                    try s.codegen.emit.ret();
                    ShortBr.patch(&s.codegen, free_jmp, s.codegen.currentOffset());
                    if (!is_single_thread) {
                        try ShortBr.word(&s.codegen, 0xD503_3BBF); // DMB ISH
                    }
                    try s.codegen.emitLoadImm(.X1, 1);
                    try s.codegen.emitLoadImm(.X2, 0);
                    try emitA64BuiltinTailCall(s, LowLevelBuiltins.rcHelper(.data_ptr_free, atom_ll));
                    return ro;
                }

                fn strFree(s: *CG, atom_ll: LowLevelBuiltins.RcAtomicity, check_null: bool, field_offset: u32) Allocator.Error!usize {
                    comptime std.debug.assert(str_bytes_offset == 0 and str_capacity_offset == 8 and str_len_offset == 16);
                    const null_ret: ?usize = if (check_null) try ShortBr.cbz(&s.codegen, .X0) else null;
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X2, .X0, str_len_offset);
                    const small_ret = try ShortBr.tbnz63(&s.codegen, .X2);
                    try ShortBr.word(&s.codegen, 0xA940_0800); // LDP X0, X2, [X0]
                    try ShortBr.word(&s.codegen, 0x927F_F843); // AND X3, X2, #-2
                    try ShortBr.word(&s.codegen, 0xF240_005F); // TST X2, #1
                    try ShortBr.word(&s.codegen, 0x9A83_0000); // CSEL X0, X0, X3, EQ
                    try s.codegen.emitLoadImm(.X1, 1);
                    try s.codegen.emitLoadImm(.X2, 0);
                    try emitA64BuiltinTailCall(s, LowLevelBuiltins.rcHelper(.data_ptr_free, atom_ll));
                    const ro = s.codegen.currentOffset();
                    if (null_ret) |nr| ShortBr.patch(&s.codegen, nr, ro);
                    ShortBr.patchTbnz(&s.codegen, small_ret, ro);
                    try s.codegen.emit.ret();
                    return ro;
                }

                fn boxIncref(s: *CG, is_single_thread: bool, check_null: bool, field_offset: u32) Allocator.Error!usize {
                    // Zero-frame, zero-call leaf AArch64 box incref (clobbers only X0, X2, X3).
                    const null_ret: ?usize = if (check_null) try ShortBr.cbz(&s.codegen, .X0) else null;
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X0, .X0, 0);
                    try ShortBr.word(&s.codegen, 0x927D_F000); // AND X0, X0, #-8
                    const zero_ret = try ShortBr.cbz(&s.codegen, .X0);
                    try s.codegen.emit.ldurRegMem(.w64, .X2, .X0, -8);
                    const imm_ret = try ShortBr.cbz(&s.codegen, .X2);
                    if (is_single_thread) {
                        try s.codegen.emit.addRegRegReg(.w64, .X2, .X2, .X1);
                        try s.codegen.emit.sturRegMem(.w64, .X2, .X0, -8);
                    } else if (comptime machine_abi == .aarch64_apple) {
                        try s.codegen.emit.subRegRegImm12(.w64, .X0, .X0, 8);
                        try ShortBr.word(&s.codegen, 0xF821_001F); // STADD X1, [X0]
                    } else {
                        try s.codegen.emit.subRegRegImm12(.w64, .X0, .X0, 8);
                        try ShortBr.word(&s.codegen, 0xC85F_7C02); // LDXR X2, [X0]
                        try s.codegen.emit.addRegRegReg(.w64, .X2, .X2, .X1);
                        try ShortBr.word(&s.codegen, 0xC803_7C02); // STXR W3, X2, [X0]
                        try ShortBr.word(&s.codegen, 0x35FF_FFA3); // CBNZ W3, -12
                    }
                    const ro = s.codegen.currentOffset();
                    if (null_ret) |nr| ShortBr.patch(&s.codegen, nr, ro);
                    ShortBr.patch(&s.codegen, zero_ret, ro);
                    ShortBr.patch(&s.codegen, imm_ret, ro);
                    try s.codegen.emit.ret();
                    return ro;
                }

                fn boxDecrefOrFreeTail(
                    s: *CG,
                    atom: LIR.RcAtomicity,
                    atom_ll: LowLevelBuiltins.RcAtomicity,
                    is_decref: bool,
                    box_plan: anytype,
                    field_offset: u32,
                ) Allocator.Error!void {
                    const bfn = LowLevelBuiltins.rcHelper(if (is_decref) .box_decref else .box_free, atom_ll);
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X0, .X0, 0);
                    try s.codegen.emitLoadImm(.X1, box_plan.elem_alignment);
                    if (box_plan.child) |child_key| {
                        const child = RcHelperVariant{ .key = child_key, .atomicity = atom };
                        const addr_off = s.codegen.currentOffset();
                        try s.codegen.emit.pcRelAddrSequence(.X2, .X5, 0, 0, false);
                        try s.pending_rc_addrs.append(s.allocator, .{ .instr_offset = addr_off, .target_key = child.encode() });
                        try Hooks.scheduleRcHelper(s, child);
                    } else {
                        try s.codegen.emitLoadImm(.X2, 0);
                    }
                    try emitA64BuiltinTailCall(s, bfn);
                }

                fn boxQueuedTail(
                    s: *CG,
                    atom: LIR.RcAtomicity,
                    is_decref: bool,
                    box_plan: anytype,
                    uv: UnwrappedRcChild,
                ) Allocator.Error!void {
                    const mode: builtins.utils.DropMode = if (is_decref) queuedDropMode(atom) else .free;
                    if (uv.offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(uv.offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X0, .X0, 0);
                    if (uv.key.op == .decref_queued and !uv.needs_zero_x1) {
                        try s.codegen.emit.movRegReg(.w64, .X3, .X1);
                    } else {
                        try s.codegen.emitLoadImm(.X3, 0);
                    }
                    const child = RcHelperVariant{ .key = box_plan.child, .atomicity = atom };
                    const addr_off = s.codegen.currentOffset();
                    try s.codegen.emit.pcRelAddrSequence(.X2, .X5, 0, 0, false);
                    try s.pending_rc_addrs.append(s.allocator, .{ .instr_offset = addr_off, .target_key = child.encode() });
                    try Hooks.scheduleRcHelper(s, child);
                    try s.codegen.emitLoadImm(.X1, box_plan.elem_alignment);
                    try s.codegen.emitLoadImm(.X4, @backingInt(mode));
                    try emitA64BuiltinTailCall(s, .box_drop_queued);
                }

                fn listIncrefTail(
                    s: *CG,
                    atom_ll: LowLevelBuiltins.RcAtomicity,
                    list_plan: anytype,
                    field_offset: u32,
                ) Allocator.Error!void {
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try s.codegen.emit.movRegReg(.w64, .X3, .X1);
                    try Hooks.emitLoad(s, .w64, .X1, .X0, list_len_offset);
                    try Hooks.emitLoad(s, .w64, .X2, .X0, list_capacity_offset);
                    try Hooks.emitLoad(s, .w64, .X0, .X0, list_bytes_offset);
                    try s.codegen.emitLoadImm(.X4, @intFromBool(list_plan.child != null));
                    try emitA64BuiltinTailCall(s, LowLevelBuiltins.rcHelper(.list_incref, atom_ll));
                }

                fn listDecrefOrFreeTail(
                    s: *CG,
                    atom: LIR.RcAtomicity,
                    atom_ll: LowLevelBuiltins.RcAtomicity,
                    is_decref: bool,
                    list_plan: anytype,
                    field_offset: u32,
                ) Allocator.Error!void {
                    const bfn = LowLevelBuiltins.rcHelper(if (is_decref) .list_decref else .list_free, atom_ll);
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X1, .X0, list_len_offset);
                    try Hooks.emitLoad(s, .w64, .X2, .X0, list_capacity_offset);
                    try Hooks.emitLoad(s, .w64, .X0, .X0, list_bytes_offset);
                    try s.codegen.emitLoadImm(.X3, list_plan.elem_alignment);
                    try s.codegen.emitLoadImm(.X4, @intCast(list_plan.elem_width));
                    if (list_plan.child) |child_key| {
                        const child = RcHelperVariant{ .key = child_key, .atomicity = atom };
                        const addr_off = s.codegen.currentOffset();
                        try s.codegen.emit.pcRelAddrSequence(.X5, .X6, 0, 0, false);
                        try s.pending_rc_addrs.append(s.allocator, .{ .instr_offset = addr_off, .target_key = child.encode() });
                        try Hooks.scheduleRcHelper(s, child);
                    } else {
                        try s.codegen.emitLoadImm(.X5, 0);
                    }
                    try emitA64BuiltinTailCall(s, bfn);
                }

                fn listQueuedTail(
                    s: *CG,
                    atom: LIR.RcAtomicity,
                    is_decref: bool,
                    list_plan: anytype,
                    uv: UnwrappedRcChild,
                ) Allocator.Error!void {
                    const mode: builtins.utils.DropMode = if (is_decref) queuedDropMode(atom) else .free;
                    if (uv.offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(uv.offset));
                    }
                    if (uv.key.op == .decref_queued and !uv.needs_zero_x1) {
                        try s.codegen.emit.movRegReg(.w64, .X4, .X1);
                    } else {
                        try s.codegen.emitLoadImm(.X4, 0);
                    }
                    try s.codegen.emitLoadImm(.X1, list_plan.elem_alignment);
                    try s.codegen.emitLoadImm(.X2, @intCast(list_plan.elem_width));
                    const child = RcHelperVariant{ .key = list_plan.child, .atomicity = atom };
                    const addr_off = s.codegen.currentOffset();
                    try s.codegen.emit.pcRelAddrSequence(.X3, .X6, 0, 0, false);
                    try s.pending_rc_addrs.append(s.allocator, .{ .instr_offset = addr_off, .target_key = child.encode() });
                    try Hooks.scheduleRcHelper(s, child);
                    try s.codegen.emitLoadImm(.X5, @backingInt(mode));
                    try emitA64BuiltinTailCall(s, .list_drop_queued);
                }

                fn erasedCallableTail(
                    s: *CG,
                    atom_ll: LowLevelBuiltins.RcAtomicity,
                    bfn_kind: enum { incref, decref, free },
                    field_offset: u32,
                ) Allocator.Error!void {
                    const bfn = switch (bfn_kind) {
                        .incref => LowLevelBuiltins.rcHelper(.erased_callable_incref, atom_ll),
                        .decref => LowLevelBuiltins.rcHelper(.erased_callable_decref, atom_ll),
                        .free => LowLevelBuiltins.rcHelper(.erased_callable_free, atom_ll),
                    };
                    if (field_offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(field_offset));
                    }
                    try Hooks.emitLoad(s, .w64, .X0, .X0, 0);
                    try emitA64BuiltinTailCall(s, bfn);
                }
            };

            const emitCompactStructBody = struct {
                fn emit(
                    s: *CG,
                    atom: LIR.RcAtomicity,
                    struct_plan: anytype,
                    parent_op: layout.RcOp,
                    parent_needs_zero_x1: bool,
                    check_null: bool,
                    base_offset: u32,
                    sw_callee_mask_out: *u32,
                ) Allocator.Error!?usize {
                    const field_count = s.layout_store.rcHelperStructFieldCount(struct_plan);
                    var fields_buf: [64]UnwrappedRcChild = undefined;
                    var n: usize = 0;
                    var fi: u32 = 0;
                    while (fi < field_count) : (fi += 1) {
                        if (s.layout_store.rcHelperStructFieldPlan(struct_plan, fi)) |fp| {
                            if (n >= fields_buf.len) return null;
                            if (fp.child.op == .host_drop or (parent_op == .incref) != (fp.child.op == .incref)) return null;
                            const abs_off = std.math.add(u32, base_offset, fp.offset) catch return null;
                            if (abs_off > 4095) return null;
                            var uf = unwrapTrivialRcChild(s.layout_store, parent_op, fp.child, abs_off);
                            if (parent_needs_zero_x1 and uf.key.op == .decref_queued) {
                                uf.needs_zero_x1 = true;
                            }
                            if (uf.offset > 4095 or uf.key.op == .host_drop or (parent_op == .incref) != (uf.key.op == .incref)) return null;
                            fields_buf[n] = uf;
                            n += 1;
                        }
                    }
                    if (n == 0) return null;
                    if (n == 1) {
                        const f0 = fields_buf[0];
                        const null_ret: ?usize = if (check_null) try ShortBr.cbz(&s.codegen, .X0) else null;
                        try s.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                        if (f0.offset != 0) {
                            try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(f0.offset));
                        }
                        if (f0.key.op == .decref_queued and (f0.needs_zero_x1 or parent_needs_zero_x1 or parent_op != .decref_queued)) {
                            try s.codegen.emitLoadImm(.X1, 0);
                        }
                        const cv = RcHelperVariant{ .key = f0.key, .atomicity = atom };
                        try Hooks.emitPendingRcCall(s, cv);
                        try Hooks.scheduleRcHelper(s, cv);
                        try s.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                        const ro = s.codegen.currentOffset();
                        if (null_ret) |nr| ShortBr.patch(&s.codegen, nr, ro);
                        try s.codegen.emit.ret();
                        return ro;
                    }
                    const needs_arg1 = (parent_op == .incref) or (parent_op == .decref_queued and !parent_needs_zero_x1);
                    const null_ret: ?usize = if (check_null) try ShortBr.cbz(&s.codegen, .X0) else null;
                    try s.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                    try s.codegen.emit.stpPreIndex(.w64, .X19, .X20, .ZRSP, -2);
                    try s.codegen.emit.movRegReg(.w64, .X19, .X0);
                    if (needs_arg1) {
                        try s.codegen.emit.movRegReg(.w64, .X20, .X1);
                    }
                    for (fields_buf[0..n], 0..) |f, idx| {
                        if (idx == 0) {
                            if (f.offset != 0) {
                                try s.codegen.emit.addRegRegImm12(.w64, .X0, .X19, @intCast(f.offset));
                            }
                            if (f.key.op == .decref_queued and (f.needs_zero_x1 or parent_needs_zero_x1 or !needs_arg1)) {
                                try s.codegen.emitLoadImm(.X1, 0);
                            }
                        } else {
                            if (f.offset != 0) {
                                try s.codegen.emit.addRegRegImm12(.w64, .X0, .X19, @intCast(f.offset));
                            } else {
                                try s.codegen.emit.movRegReg(.w64, .X0, .X19);
                            }
                            if (f.key.op == .incref) {
                                try s.codegen.emit.movRegReg(.w64, .X1, .X20);
                            } else if (f.key.op == .decref_queued) {
                                if (f.needs_zero_x1 or parent_needs_zero_x1 or !needs_arg1) {
                                    try s.codegen.emitLoadImm(.X1, 0);
                                } else {
                                    try s.codegen.emit.movRegReg(.w64, .X1, .X20);
                                }
                            }
                        }
                        const cv = RcHelperVariant{ .key = f.key, .atomicity = atom };
                        try Hooks.emitPendingRcCall(s, cv);
                        try Hooks.scheduleRcHelper(s, cv);
                    }
                    try s.codegen.emit.ldpPostIndex(.w64, .X19, .X20, .ZRSP, 2);
                    try s.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                    const ro = s.codegen.currentOffset();
                    if (null_ret) |nr| ShortBr.patch(&s.codegen, nr, ro);
                    try s.codegen.emit.ret();
                    sw_callee_mask_out.* |= (@as(u32, 1) << 19) | (@as(u32, 1) << 20);
                    return ro;
                }
            }.emit;

            const emitVariantHandler = struct {
                fn emit(
                    s: *CG,
                    atom: LIR.RcAtomicity,
                    is_single_thread: bool,
                    atom_ll: LowLevelBuiltins.RcAtomicity,
                    uv: UnwrappedRcChild,
                    sw_callee_mask_out: *u32,
                ) Allocator.Error!?usize {
                    switch (s.layout_store.rcHelperPlan(uv.key)) {
                        .str_incref => return try InlineLeaf.strIncref(s, is_single_thread, false, uv.offset),
                        .str_decref => return try InlineLeaf.strDecref(s, is_single_thread, atom_ll, false, uv.offset),
                        .str_free => return try InlineLeaf.strFree(s, atom_ll, false, uv.offset),
                        .box_incref => return try InlineLeaf.boxIncref(s, is_single_thread, false, uv.offset),
                        .box_decref => |bp| {
                            try InlineLeaf.boxDecrefOrFreeTail(s, atom, atom_ll, true, bp, uv.offset);
                            return null;
                        },
                        .box_free => |bp| {
                            try InlineLeaf.boxDecrefOrFreeTail(s, atom, atom_ll, false, bp, uv.offset);
                            return null;
                        },
                        .box_decref_queued => |bp| {
                            try InlineLeaf.boxQueuedTail(s, atom, true, bp, uv);
                            return null;
                        },
                        .box_free_queued => |bp| {
                            try InlineLeaf.boxQueuedTail(s, atom, false, bp, uv);
                            return null;
                        },
                        .list_incref => |lp| {
                            try InlineLeaf.listIncrefTail(s, atom_ll, lp, uv.offset);
                            return null;
                        },
                        .list_decref => |lp| {
                            try InlineLeaf.listDecrefOrFreeTail(s, atom, atom_ll, true, lp, uv.offset);
                            return null;
                        },
                        .list_free => |lp| {
                            try InlineLeaf.listDecrefOrFreeTail(s, atom, atom_ll, false, lp, uv.offset);
                            return null;
                        },
                        .list_decref_queued => |lp| {
                            try InlineLeaf.listQueuedTail(s, atom, true, lp, uv);
                            return null;
                        },
                        .list_free_queued => |lp| {
                            try InlineLeaf.listQueuedTail(s, atom, false, lp, uv);
                            return null;
                        },
                        .erased_callable_incref => {
                            try InlineLeaf.erasedCallableTail(s, atom_ll, .incref, uv.offset);
                            return null;
                        },
                        .erased_callable_decref => {
                            try InlineLeaf.erasedCallableTail(s, atom_ll, .decref, uv.offset);
                            return null;
                        },
                        .erased_callable_free => {
                            try InlineLeaf.erasedCallableTail(s, atom_ll, .free, uv.offset);
                            return null;
                        },
                        .struct_ => |sp| {
                            if (try emitCompactStructBody(s, atom, sp, uv.key.op, uv.needs_zero_x1, false, uv.offset, sw_callee_mask_out)) |ro| {
                                return ro;
                            }
                        },
                        .tag_union, .closure, .noop => {},
                    }
                    try s.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                    if (uv.offset != 0) {
                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(uv.offset));
                    }
                    if (uv.key.op == .decref_queued and uv.needs_zero_x1) {
                        try s.codegen.emitLoadImm(.X1, 0);
                    }
                    const cv = RcHelperVariant{ .key = uv.key, .atomicity = atom };
                    try Hooks.emitPendingRcCall(s, cv);
                    try Hooks.scheduleRcHelper(s, cv);
                    try s.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                    const ro = s.codegen.currentOffset();
                    try s.codegen.emit.ret();
                    return ro;
                }
            }.emit;

            const top_unwrapped = unwrapTrivialRcChild(self.layout_store, payload.key.op, payload.key, 0);
            const effective_key = top_unwrapped.key;
            const effective_plan = if (effective_key.encode() == payload.key.encode())
                helper_plan
            else
                self.layout_store.rcHelperPlan(effective_key);
            const base_offset = top_unwrapped.offset;

            var emitted_shrinkwrap = false;
            var ret_off: usize = 0;
            var sw_callee_mask: u32 = 0;
            switch (effective_plan) {
                .tag_union => |tag_plan| {
                    const variant_count = self.layout_store.rcHelperTagUnionVariantCount(tag_plan);
                    if (variant_count == 1) {
                        if (self.layout_store.rcHelperTagUnionVariantPlan(tag_plan, 0)) |rc_child_key| {
                            if (rc_child_key.op != .host_drop and (effective_key.op == .incref) == (rc_child_key.op == .incref)) {
                                const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                                if (base_offset != 0) {
                                    try self.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(base_offset));
                                }
                                try self.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                                if (rc_child_key.op == .decref_queued and (effective_key.op != .decref_queued or top_unwrapped.needs_zero_x1)) {
                                    try self.codegen.emitLoadImm(.X1, 0);
                                }
                                const child = RcHelperVariant{ .key = rc_child_key, .atomicity = payload.atomicity };
                                try Hooks.emitPendingRcCall(self, child);
                                try Hooks.scheduleRcHelper(self, child);
                                try self.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                                ret_off = self.codegen.currentOffset();
                                ShortBr.patch(&self.codegen, null_ret, ret_off);
                                try self.codegen.emit.ret();
                                emitted_shrinkwrap = true;
                            }
                        }
                    } else if (variant_count >= 2) {
                        const disc_offset = self.layout_store.rcHelperTagUnionDiscriminantOffset(tag_plan);
                        const disc_size = self.layout_store.rcHelperTagUnionDiscriminantSize(tag_plan);
                        if (disc_size == 1 and disc_offset <= 4095) {
                            var rc_variant_count: u32 = 0;
                            var rc_vi: u32 = 0;
                            var rc_child_key: layout.RcHelperKey = undefined;
                            var vi: u32 = 0;
                            while (vi < variant_count) : (vi += 1) {
                                if (self.layout_store.rcHelperTagUnionVariantPlan(tag_plan, vi)) |ck| {
                                    rc_variant_count += 1;
                                    rc_vi = vi;
                                    rc_child_key = ck;
                                }
                            }
                            if (rc_variant_count == 1 and rc_vi <= 4095 and rc_child_key.op != .host_drop and (effective_key.op == .incref) == (rc_child_key.op == .incref)) {
                                // If the single RC variant is a 2-field `.struct_` of boxes (e.g. `binary_trees` `Node(val, Box, Box)`),
                                // use the specialized inline / tail-call 2-box fast paths.
                                const child_plan = self.layout_store.rcHelperPlan(rc_child_key);
                                if (child_plan == .struct_) {
                                    const sp = child_plan.struct_;
                                    const fc = self.layout_store.rcHelperStructFieldCount(sp);
                                    var rf_cnt: u32 = 0;
                                    const FieldT = @TypeOf(self.layout_store.rcHelperStructFieldPlan(sp, 0).?);
                                    var rfs: [2]FieldT = undefined;
                                    var fi: u32 = 0;
                                    while (fi < fc) : (fi += 1) {
                                        if (self.layout_store.rcHelperStructFieldPlan(sp, fi)) |fp| {
                                            if (rf_cnt < 2) rfs[rf_cnt] = fp;
                                            rf_cnt += 1;
                                        }
                                    }
                                    if (rf_cnt == 2 and rfs[0].offset <= 4095 and rfs[1].offset <= 4095 and
                                        rfs[0].child.op != .host_drop and rfs[1].child.op != .host_drop and
                                        (effective_key.op == .incref) == (rfs[0].child.op == .incref) and
                                        (effective_key.op == .incref) == (rfs[1].child.op == .incref))
                                    {
                                        const fp0 = self.layout_store.rcHelperPlan(rfs[0].child);
                                        const fp1 = self.layout_store.rcHelperPlan(rfs[1].child);
                                        if (single_thread and fp0 == .box_incref and fp1 == .box_incref) {
                                            // Zero-frame inline single-thread incref for 2-box tag union (e.g. `binary_trees` `Node`):
                                            // uses compact local `cbz` / `b.cond` (zero `nop` padding; entire helper < 128B)
                                            // and single-instruction `and x3, x3, #-8` (0x927DF063).
                                            const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                                            if (base_offset != 0) {
                                                try self.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(base_offset));
                                            }
                                            try self.codegen.emit.ldrbRegMem(.X2, .X0, @intCast(disc_offset));
                                            try self.codegen.emit.cmpRegImm12(.w32, .X2, @intCast(rc_vi));
                                            const tag_ret = try ShortBr.bcond(&self.codegen, .ne);
                                            // Field 0:
                                            try Hooks.emitLoad(self, .w64, .X3, .X0, @intCast(rfs[0].offset));
                                            try ShortBr.word(&self.codegen, 0x927D_F063); // AND X3, X3, #-8
                                            const skip0_null = try ShortBr.cbz(&self.codegen, .X3);
                                            try self.codegen.emit.ldurRegMem(.w64, .X4, .X3, -8);
                                            const skip0_imm = try ShortBr.cbz(&self.codegen, .X4);
                                            try self.codegen.emit.addRegRegReg(.w64, .X4, .X4, .X1);
                                            try self.codegen.emit.sturRegMem(.w64, .X4, .X3, -8);
                                            const f1_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, skip0_null, f1_off);
                                            ShortBr.patch(&self.codegen, skip0_imm, f1_off);
                                            // Field 1:
                                            try Hooks.emitLoad(self, .w64, .X3, .X0, @intCast(rfs[1].offset));
                                            try ShortBr.word(&self.codegen, 0x927D_F063); // AND X3, X3, #-8
                                            const skip1_null = try ShortBr.cbz(&self.codegen, .X3);
                                            try self.codegen.emit.ldurRegMem(.w64, .X4, .X3, -8);
                                            const skip1_imm = try ShortBr.cbz(&self.codegen, .X4);
                                            try self.codegen.emit.addRegRegReg(.w64, .X4, .X4, .X1);
                                            try self.codegen.emit.sturRegMem(.w64, .X4, .X3, -8);
                                            ret_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                            ShortBr.patch(&self.codegen, tag_ret, ret_off);
                                            ShortBr.patch(&self.codegen, skip1_null, ret_off);
                                            ShortBr.patch(&self.codegen, skip1_imm, ret_off);
                                            try self.codegen.emit.ret();
                                            emitted_shrinkwrap = true;
                                        } else if (single_thread and (effective_key.op != .decref_queued or top_unwrapped.needs_zero_x1) and fp0 == .box_decref_queued and fp1 == .box_decref_queued) {
                                            // Zero-frame inline single-thread decref fast path (`rc > 1`) for 2-box tag union:
                                            // compact local `cbz` / `b.cond` (zero `nop`s; helper < 256B) + `AND X3, X3, #-8`.
                                            const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                                            if (base_offset != 0) {
                                                try self.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(base_offset));
                                            }
                                            try self.codegen.emit.ldrbRegMem(.X2, .X0, @intCast(disc_offset));
                                            try self.codegen.emit.cmpRegImm12(.w32, .X2, @intCast(rc_vi));
                                            const tag_ret = try ShortBr.bcond(&self.codegen, .ne);
                                            // Field 0:
                                            try Hooks.emitLoad(self, .w64, .X3, .X0, @intCast(rfs[0].offset));
                                            try ShortBr.word(&self.codegen, 0x927D_F063); // AND X3, X3, #-8
                                            const skip0_null = try ShortBr.cbz(&self.codegen, .X3);
                                            try self.codegen.emit.ldurRegMem(.w64, .X4, .X3, -8);
                                            const skip0_imm = try ShortBr.cbz(&self.codegen, .X4);
                                            try self.codegen.emit.cmpRegImm12(.w64, .X4, 1);
                                            const slow_both_jmp = try ShortBr.bcond(&self.codegen, .eq);
                                            try self.codegen.emit.subRegRegImm12(.w64, .X4, .X4, 1);
                                            try self.codegen.emit.sturRegMem(.w64, .X4, .X3, -8);
                                            const f1_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, skip0_null, f1_off);
                                            ShortBr.patch(&self.codegen, skip0_imm, f1_off);
                                            // Field 1:
                                            try Hooks.emitLoad(self, .w64, .X3, .X0, @intCast(rfs[1].offset));
                                            try ShortBr.word(&self.codegen, 0x927D_F063); // AND X3, X3, #-8
                                            const skip1_null = try ShortBr.cbz(&self.codegen, .X3);
                                            try self.codegen.emit.ldurRegMem(.w64, .X4, .X3, -8);
                                            const skip1_imm = try ShortBr.cbz(&self.codegen, .X4);
                                            try self.codegen.emit.cmpRegImm12(.w64, .X4, 1);
                                            const slow_f1_jmp = try ShortBr.bcond(&self.codegen, .eq);
                                            try self.codegen.emit.subRegRegImm12(.w64, .X4, .X4, 1);
                                            try self.codegen.emit.sturRegMem(.w64, .X4, .X3, -8);
                                            ret_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                            ShortBr.patch(&self.codegen, tag_ret, ret_off);
                                            ShortBr.patch(&self.codegen, skip1_null, ret_off);
                                            ShortBr.patch(&self.codegen, skip1_imm, ret_off);
                                            try self.codegen.emit.ret();
                                            // Slow path: only field 1 hit `rc == 1` (zero-frame tail call!).
                                            const slow_f1_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, slow_f1_jmp, slow_f1_off);
                                            const bp1 = fp1.box_decref_queued;
                                            const grand1 = RcHelperVariant{ .key = bp1.child, .atomicity = payload.atomicity };
                                            try Hooks.emitLoad(self, .w64, .X0, .X0, @intCast(rfs[1].offset));
                                            try self.codegen.emitLoadImm(.X3, 0);
                                            const addr1_off = self.codegen.currentOffset();
                                            try self.codegen.emit.pcRelAddrSequence(.X2, .X5, 0, 0, false);
                                            try self.pending_rc_addrs.append(self.allocator, .{ .instr_offset = addr1_off, .target_key = grand1.encode() });
                                            try Hooks.scheduleRcHelper(self, grand1);
                                            try self.codegen.emitLoadImm(.X1, bp1.elem_alignment);
                                            try self.codegen.emitLoadImm(.X4, @backingInt(queuedDropMode(payload.atomicity)));
                                            try emitA64BuiltinTailCall(self, .box_drop_queued);
                                            // Slow path: field 0 hit `rc == 1` (full frame, drop both field 0 and field 1).
                                            const slow_both_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, slow_both_jmp, slow_both_off);
                                            const bp0 = fp0.box_decref_queued;
                                            const grand0 = RcHelperVariant{ .key = bp0.child, .atomicity = payload.atomicity };
                                            try self.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                                            try self.codegen.emit.stpPreIndex(.w64, .X19, .X20, .ZRSP, -2);
                                            try self.codegen.emit.movRegReg(.w64, .X19, .X0);
                                            try Hooks.emitLoad(self, .w64, .X0, .X19, @intCast(rfs[0].offset));
                                            try self.codegen.emitLoadImm(.X3, 0);
                                            const addr0_off = self.codegen.currentOffset();
                                            try self.codegen.emit.pcRelAddrSequence(.X2, .X5, 0, 0, false);
                                            try self.pending_rc_addrs.append(self.allocator, .{ .instr_offset = addr0_off, .target_key = grand0.encode() });
                                            try Hooks.scheduleRcHelper(self, grand0);
                                            try self.codegen.emitLoadImm(.X1, bp0.elem_alignment);
                                            try self.codegen.emitLoadImm(.X4, @backingInt(queuedDropMode(payload.atomicity)));
                                            try emitA64BuiltinCall(self, .box_drop_queued);
                                            try Hooks.emitLoad(self, .w64, .X0, .X19, @intCast(rfs[1].offset));
                                            try self.codegen.emitLoadImm(.X3, 0);
                                            const addr1b_off = self.codegen.currentOffset();
                                            try self.codegen.emit.pcRelAddrSequence(.X2, .X5, 0, 0, false);
                                            try self.pending_rc_addrs.append(self.allocator, .{ .instr_offset = addr1b_off, .target_key = grand1.encode() });
                                            try self.codegen.emitLoadImm(.X1, bp1.elem_alignment);
                                            try self.codegen.emitLoadImm(.X4, @backingInt(queuedDropMode(payload.atomicity)));
                                            try self.codegen.emit.ldpPostIndex(.w64, .X19, .X20, .ZRSP, 2);
                                            try self.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                                            try emitA64BuiltinTailCall(self, .box_drop_queued);
                                            sw_callee_mask = (@as(u32, 1) << 19) | (@as(u32, 1) << 20);
                                            emitted_shrinkwrap = true;
                                        } else if (fp0 == .box_incref or fp1 == .box_incref or fp0 == .box_decref_queued or fp1 == .box_decref_queued) {
                                            const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                                            if (base_offset != 0) {
                                                try self.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(base_offset));
                                            }
                                            try self.codegen.emit.ldrbRegMem(.X2, .X0, @intCast(disc_offset));
                                            try self.codegen.emit.cmpRegImm12(.w32, .X2, @intCast(rc_vi));
                                            const tag_ret = try ShortBr.bcond(&self.codegen, .ne);
                                            try self.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                                            try self.codegen.emit.stpPreIndex(.w64, .X19, .X20, .ZRSP, -2);
                                            try self.codegen.emit.movRegReg(.w64, .X19, .X0);
                                            const needs_arg1 = (effective_key.op == .incref) or (effective_key.op == .decref_queued and !top_unwrapped.needs_zero_x1);
                                            if (needs_arg1) {
                                                try self.codegen.emit.movRegReg(.w64, .X20, .X1);
                                            }
                                            const emitFieldDispatch = struct {
                                                fn emit(
                                                    s: *CG,
                                                    field_off: u32,
                                                    field_child: layout.RcHelperKey,
                                                    atom: LIR.RcAtomicity,
                                                    parent_op: layout.RcOp,
                                                    parent_zero_x1: bool,
                                                    atom_ll: LowLevelBuiltins.RcAtomicity,
                                                    use_x20: bool,
                                                    is_tail: bool,
                                                ) Allocator.Error!bool {
                                                    const fplan = s.layout_store.rcHelperPlan(field_child);
                                                    if (fplan == .box_incref) {
                                                        try Hooks.emitLoad(s, .w64, .X0, .X19, @intCast(field_off));
                                                        if (use_x20) try s.codegen.emit.movRegReg(.w64, .X1, .X20);
                                                        const bfn = LowLevelBuiltins.rcHelper(.data_ptr_incref, atom_ll);
                                                        if (is_tail) {
                                                            try s.codegen.emit.ldpPostIndex(.w64, .X19, .X20, .ZRSP, 2);
                                                            try s.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                                                            try emitA64BuiltinTailCall(s, bfn);
                                                            return true;
                                                        }
                                                        try emitA64BuiltinCall(s, bfn);
                                                        return false;
                                                    }
                                                    if (fplan == .box_decref_queued) {
                                                        const bp = fplan.box_decref_queued;
                                                        const mode = queuedDropMode(atom);
                                                        try Hooks.emitLoad(s, .w64, .X0, .X19, @intCast(field_off));
                                                        if (parent_op == .decref_queued and !parent_zero_x1) {
                                                            try s.codegen.emit.movRegReg(.w64, .X3, .X20);
                                                        } else {
                                                            try s.codegen.emitLoadImm(.X3, 0);
                                                        }
                                                        const grand = RcHelperVariant{ .key = bp.child, .atomicity = atom };
                                                        const addr_off = s.codegen.currentOffset();
                                                        try s.codegen.emit.pcRelAddrSequence(.X2, .X5, 0, 0, false);
                                                        try s.pending_rc_addrs.append(s.allocator, .{ .instr_offset = addr_off, .target_key = grand.encode() });
                                                        try Hooks.scheduleRcHelper(s, grand);
                                                        try s.codegen.emitLoadImm(.X1, bp.elem_alignment);
                                                        try s.codegen.emitLoadImm(.X4, @backingInt(mode));
                                                        if (is_tail) {
                                                            try s.codegen.emit.ldpPostIndex(.w64, .X19, .X20, .ZRSP, 2);
                                                            try s.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                                                            try emitA64BuiltinTailCall(s, .box_drop_queued);
                                                            return true;
                                                        }
                                                        try emitA64BuiltinCall(s, .box_drop_queued);
                                                        return false;
                                                    }
                                                    if (field_off != 0) {
                                                        try s.codegen.emit.addRegRegImm12(.w64, .X0, .X19, @intCast(field_off));
                                                    } else {
                                                        try s.codegen.emit.movRegReg(.w64, .X0, .X19);
                                                    }
                                                    if (use_x20) {
                                                        try s.codegen.emit.movRegReg(.w64, .X1, .X20);
                                                    } else if (field_child.op == .decref_queued and (parent_op != .decref_queued or parent_zero_x1)) {
                                                        try s.codegen.emitLoadImm(.X1, 0);
                                                    }
                                                    const cv = RcHelperVariant{ .key = field_child, .atomicity = atom };
                                                    try Hooks.emitPendingRcCall(s, cv);
                                                    try Hooks.scheduleRcHelper(s, cv);
                                                    return false;
                                                }
                                            }.emit;

                                            _ = try emitFieldDispatch(self, rfs[0].offset, rfs[0].child, payload.atomicity, effective_key.op, top_unwrapped.needs_zero_x1, rc_atomicity, false, false);
                                            const tail_done = try emitFieldDispatch(self, rfs[1].offset, rfs[1].child, payload.atomicity, effective_key.op, top_unwrapped.needs_zero_x1, rc_atomicity, needs_arg1, true);
                                            if (!tail_done) {
                                                try self.codegen.emit.ldpPostIndex(.w64, .X19, .X20, .ZRSP, 2);
                                                try self.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                                            }
                                            ret_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                            ShortBr.patch(&self.codegen, tag_ret, ret_off);
                                            try self.codegen.emit.ret();
                                            sw_callee_mask = (@as(u32, 1) << 19) | (@as(u32, 1) << 20);
                                            emitted_shrinkwrap = true;
                                        }
                                    }
                                }
                            }
                            if (!emitted_shrinkwrap and rc_variant_count >= 1) {
                                const VariantEntry = struct {
                                    tag: u32,
                                    unwrapped: UnwrappedRcChild,
                                };
                                var variants_buf: [64]VariantEntry = undefined;
                                var rc_v_cnt: usize = 0;
                                var can_emit = (variant_count <= 256);
                                var v_idx: u32 = 0;
                                while (v_idx < variant_count) : (v_idx += 1) {
                                    if (self.layout_store.rcHelperTagUnionVariantPlan(tag_plan, v_idx)) |ck| {
                                        if (rc_v_cnt >= variants_buf.len or v_idx > 255 or ck.op == .host_drop or (effective_key.op == .incref) != (ck.op == .incref)) {
                                            can_emit = false;
                                            break;
                                        }
                                        var uv = unwrapTrivialRcChild(self.layout_store, effective_key.op, ck, 0);
                                        if (top_unwrapped.needs_zero_x1 and uv.key.op == .decref_queued) {
                                            uv.needs_zero_x1 = true;
                                        }
                                        if (uv.offset > 4095 or uv.key.op == .host_drop or (effective_key.op == .incref) != (uv.key.op == .incref)) {
                                            can_emit = false;
                                            break;
                                        }
                                        variants_buf[rc_v_cnt] = .{ .tag = v_idx, .unwrapped = uv };
                                        rc_v_cnt += 1;
                                    }
                                }
                                if (can_emit and rc_v_cnt >= 1) {
                                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                                    if (base_offset != 0) {
                                        try self.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(base_offset));
                                    }
                                    try self.codegen.emit.ldrbRegMem(.X2, .X0, @intCast(disc_offset));
                                    if (rc_v_cnt == 1) {
                                        const v0 = variants_buf[0];
                                        const tag_ret = if (v0.tag == 0)
                                            try ShortBr.cbnzW(&self.codegen, .X2)
                                        else blk_tag: {
                                            try self.codegen.emit.cmpRegImm12(.w32, .X2, @intCast(v0.tag));
                                            break :blk_tag try ShortBr.bcond(&self.codegen, .ne);
                                        };
                                        if (try emitVariantHandler(self, payload.atomicity, single_thread, rc_atomicity, v0.unwrapped, &sw_callee_mask)) |v_ret| {
                                            ret_off = v_ret;
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                            ShortBr.patch(&self.codegen, tag_ret, ret_off);
                                        } else {
                                            ret_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                            ShortBr.patch(&self.codegen, tag_ret, ret_off);
                                            try self.codegen.emit.ret();
                                        }
                                        emitted_shrinkwrap = true;
                                    } else if (rc_v_cnt == variant_count) {
                                        // Every variant is RC (e.g. `Result (Str, Str) Str`): dispatch 0..n-2
                                        // and fall straight through to variant n-1 (tag 1 = `Ok` in `Err | Ok`).
                                        var br_patches: [64]usize = undefined;
                                        for (variants_buf[0 .. rc_v_cnt - 1], 0..) |v, idx| {
                                            if (v.tag == 0) {
                                                br_patches[idx] = try ShortBr.cbzW(&self.codegen, .X2);
                                            } else {
                                                try self.codegen.emit.cmpRegImm12(.w32, .X2, @intCast(v.tag));
                                                br_patches[idx] = try ShortBr.bcond(&self.codegen, .eq);
                                            }
                                        }
                                        var any_ret: ?usize = try emitVariantHandler(
                                            self,
                                            payload.atomicity,
                                            single_thread,
                                            rc_atomicity,
                                            variants_buf[rc_v_cnt - 1].unwrapped,
                                            &sw_callee_mask,
                                        );
                                        for (variants_buf[0 .. rc_v_cnt - 1], 0..) |v, idx| {
                                            ShortBr.patch(&self.codegen, br_patches[idx], self.codegen.currentOffset());
                                            const v_ret = try emitVariantHandler(
                                                self,
                                                payload.atomicity,
                                                single_thread,
                                                rc_atomicity,
                                                v.unwrapped,
                                                &sw_callee_mask,
                                            );
                                            if (any_ret == null) any_ret = v_ret;
                                        }
                                        if (any_ret) |ro| {
                                            ret_off = ro;
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                        } else {
                                            ret_off = self.codegen.currentOffset();
                                            ShortBr.patch(&self.codegen, null_ret, ret_off);
                                            try self.codegen.emit.ret();
                                        }
                                        emitted_shrinkwrap = true;
                                    } else {
                                        var br_patches: [64]usize = undefined;
                                        for (variants_buf[0..rc_v_cnt], 0..) |v, idx| {
                                            if (v.tag == 0) {
                                                br_patches[idx] = try ShortBr.cbzW(&self.codegen, .X2);
                                            } else {
                                                try self.codegen.emit.cmpRegImm12(.w32, .X2, @intCast(v.tag));
                                                br_patches[idx] = try ShortBr.bcond(&self.codegen, .eq);
                                            }
                                        }
                                        ret_off = self.codegen.currentOffset();
                                        ShortBr.patch(&self.codegen, null_ret, ret_off);
                                        try self.codegen.emit.ret();
                                        for (variants_buf[0..rc_v_cnt], 0..) |v, idx| {
                                            ShortBr.patch(&self.codegen, br_patches[idx], self.codegen.currentOffset());
                                            _ = try emitVariantHandler(
                                                self,
                                                payload.atomicity,
                                                single_thread,
                                                rc_atomicity,
                                                v.unwrapped,
                                                &sw_callee_mask,
                                            );
                                        }
                                        emitted_shrinkwrap = true;
                                    }
                                }
                            }
                        }
                    }
                },
                .box_incref => {
                    ret_off = try InlineLeaf.boxIncref(self, single_thread, true, base_offset);
                    emitted_shrinkwrap = true;
                },
                .box_decref, .box_free => {
                    const box_plan = if (effective_plan == .box_decref) effective_plan.box_decref else effective_plan.box_free;
                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                    try InlineLeaf.boxDecrefOrFreeTail(self, payload.atomicity, rc_atomicity, effective_plan == .box_decref, box_plan, base_offset);
                    ret_off = self.codegen.currentOffset();
                    ShortBr.patch(&self.codegen, null_ret, ret_off);
                    try self.codegen.emit.ret();
                    emitted_shrinkwrap = true;
                },
                .box_decref_queued, .box_free_queued => {
                    const box_plan = if (effective_plan == .box_decref_queued)
                        effective_plan.box_decref_queued
                    else
                        effective_plan.box_free_queued;
                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                    try InlineLeaf.boxQueuedTail(self, payload.atomicity, effective_plan == .box_decref_queued, box_plan, top_unwrapped);
                    ret_off = self.codegen.currentOffset();
                    ShortBr.patch(&self.codegen, null_ret, ret_off);
                    try self.codegen.emit.ret();
                    emitted_shrinkwrap = true;
                },
                .list_incref => |list_plan| {
                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                    try InlineLeaf.listIncrefTail(self, rc_atomicity, list_plan, base_offset);
                    ret_off = self.codegen.currentOffset();
                    ShortBr.patch(&self.codegen, null_ret, ret_off);
                    try self.codegen.emit.ret();
                    emitted_shrinkwrap = true;
                },
                .list_decref, .list_free => {
                    const list_plan = if (effective_plan == .list_decref) effective_plan.list_decref else effective_plan.list_free;
                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                    try InlineLeaf.listDecrefOrFreeTail(self, payload.atomicity, rc_atomicity, effective_plan == .list_decref, list_plan, base_offset);
                    ret_off = self.codegen.currentOffset();
                    ShortBr.patch(&self.codegen, null_ret, ret_off);
                    try self.codegen.emit.ret();
                    emitted_shrinkwrap = true;
                },
                .list_decref_queued, .list_free_queued => {
                    const list_plan = if (effective_plan == .list_decref_queued) effective_plan.list_decref_queued else effective_plan.list_free_queued;
                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                    try InlineLeaf.listQueuedTail(self, payload.atomicity, effective_plan == .list_decref_queued, list_plan, top_unwrapped);
                    ret_off = self.codegen.currentOffset();
                    ShortBr.patch(&self.codegen, null_ret, ret_off);
                    try self.codegen.emit.ret();
                    emitted_shrinkwrap = true;
                },
                .str_incref => {
                    ret_off = try InlineLeaf.strIncref(self, single_thread, true, base_offset);
                    emitted_shrinkwrap = true;
                },
                .str_decref => {
                    ret_off = try InlineLeaf.strDecref(self, single_thread, rc_atomicity, true, base_offset);
                    emitted_shrinkwrap = true;
                },
                .str_free => {
                    ret_off = try InlineLeaf.strFree(self, rc_atomicity, true, base_offset);
                    emitted_shrinkwrap = true;
                },
                .erased_callable_incref, .erased_callable_decref, .erased_callable_free => {
                    const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                    try InlineLeaf.erasedCallableTail(
                        self,
                        rc_atomicity,
                        if (effective_plan == .erased_callable_incref)
                            .incref
                        else if (effective_plan == .erased_callable_decref)
                            .decref
                        else
                            .free,
                        base_offset,
                    );
                    ret_off = self.codegen.currentOffset();
                    ShortBr.patch(&self.codegen, null_ret, ret_off);
                    try self.codegen.emit.ret();
                    emitted_shrinkwrap = true;
                },
                .struct_ => |struct_plan| {
                    if (try emitCompactStructBody(
                        self,
                        payload.atomicity,
                        struct_plan,
                        effective_key.op,
                        top_unwrapped.needs_zero_x1,
                        true,
                        base_offset,
                        &sw_callee_mask,
                    )) |ro| {
                        ret_off = ro;
                        emitted_shrinkwrap = true;
                    }
                },
                .closure => |child_key| {
                    if (child_key.op != .host_drop and (effective_key.op == .incref) == (child_key.op == .incref)) {
                        const null_ret = try ShortBr.cbz(&self.codegen, .X0);
                        if (base_offset != 0) {
                            try self.codegen.emit.addRegRegImm12(.w64, .X0, .X0, @intCast(base_offset));
                        }
                        try self.codegen.emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, -2);
                        if (child_key.op == .decref_queued and (effective_key.op != .decref_queued or top_unwrapped.needs_zero_x1)) {
                            try self.codegen.emitLoadImm(.X1, 0);
                        }
                        const child = RcHelperVariant{ .key = child_key, .atomicity = payload.atomicity };
                        try Hooks.emitPendingRcCall(self, child);
                        try Hooks.scheduleRcHelper(self, child);
                        try self.codegen.emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, 2);
                        ret_off = self.codegen.currentOffset();
                        ShortBr.patch(&self.codegen, null_ret, ret_off);
                        try self.codegen.emit.ret();
                        emitted_shrinkwrap = true;
                    }
                },
                .noop => {},
            }
            if (emitted_shrinkwrap) {
                return .{ .sw_callee_mask = sw_callee_mask, .ret_off = ret_off };
            }
            return null;
        }
    };
}
