//! Compositional typed LIR fuzzer + tagged-pointer reference interpreter oracle
//! for `src/lir/escape_arena.zig`.
//!
//! Generates small typed LIR constructs (`u64`, `Box(u64)`, `List(u64)`,
//! `Box(List(u64))`, `Struct{Box(u64), u64}`, `Ptr(u64)`) and composes them
//! randomly into multi-procedure LIR programs featuring:
//! - Fresh box/list allocations, nested `Box(List(u64))`, struct wrapping/projection
//! - Read-only ops (`box_unbox_borrowed`, `box_unbox`, `list_len`, `list_get_unsafe`)
//! - Heap-requiring / mutating ops (`list_set`, `ptr_store`, `ptr_alloca`, `ptr_load`)
//! - Diamond `switch_stmt` + `join` merges (stressing bidirectional `heap_tainted`)
//! - Bounded loops & nested loops with optional loop-carried join params AND
//!   optional post-loop exit uses (stressing loop-backedge and loop-exit liveness)
//! - Direct calls (ordinary and `frame_call = .forward` frame-replacing tail calls)
//!   plus bounded recursive caller-arena builders
//!
//! For every generated program:
//! 1. Runs `EscapeArena.analyze` and independent `EscapeArena.verifyPlan`.
//! 2. Executes the program twice in an independent tagged-pointer LIR interpreter:
//!    once all-heap (reference semantics) and once strictly obeying `EscapeArena.Plan`
//!    (stack slots, proc-scoped arenas, per-iteration loop arenas, caller arenas).
//! 3. Asserts identical return values, zero UAF, zero RC/mutating ops on stack/arena,
//!    zero interior heap leaks from promoted containers, zero caller-arena heap leaks,
//!    and non-trivial coverage across every storage decision kind.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const EscapeArena = @import("escape_arena.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const GuardedList = LirStore.GuardedList;

const ValKind = enum {
    u64,
    box_u64,
    list_u64,
    box_list_u64,
    pair_box_u64,
    ptr_box_u64,
};

const TypeTable = struct {
    box_u64: layout_mod.Idx,
    list_u64: layout_mod.Idx,
    box_list_u64: layout_mod.Idx,
    pair_box_u64: layout_mod.Idx,
    ptr_box_u64: layout_mod.Idx,

    fn init(layouts: *layout_mod.Store) Allocator.Error!TypeTable {
        const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        const box_list_u64 = try layouts.insertLayout(layout_mod.Layout.box(list_u64));
        const pair_box_u64 = try layouts.putStructFields(&.{
            .{ .index = 0, .layout = box_u64 },
            .{ .index = 1, .layout = .u64 },
        });
        const ptr_box_u64 = try layouts.insertLayout(layout_mod.Layout.ptr(box_u64));
        return .{
            .box_u64 = box_u64,
            .list_u64 = list_u64,
            .box_list_u64 = box_list_u64,
            .pair_box_u64 = pair_box_u64,
            .ptr_box_u64 = ptr_box_u64,
        };
    }

    fn layoutOf(self: TypeTable, kind: ValKind) layout_mod.Idx {
        return switch (kind) {
            .u64 => .u64,
            .box_u64 => self.box_u64,
            .list_u64 => self.list_u64,
            .box_list_u64 => self.box_list_u64,
            .pair_box_u64 => self.pair_box_u64,
            .ptr_box_u64 => self.ptr_box_u64,
        };
    }
};

const ProcMeta = struct {
    id: LirProcSpecId,
    param_kinds: [3]ValKind = @splat(.u64),
    param_locals: [3]LocalId = undefined,
    param_count: u8 = 0,
    ret_kind: ValKind = .u64,
};

const ScopedLocal = struct {
    id: LocalId,
    kind: ValKind,
};

/// Compositional typed LIR builder emitting forward chains of statements via
/// a simple tail-patching helper so nested control flow (diamonds, loops, nested
/// loops) composes cleanly in forward execution order.
const CompositionalGen = struct {
    allocator: Allocator,
    rand: std.Random,
    store: *LirStore,
    types: TypeTable,
    procs: [4]ProcMeta = undefined,
    proc_count: u8 = 0,
    next_join_id: u32 = 1,

    fn newLocal(self: *CompositionalGen, kind: ValKind) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = self.types.layoutOf(kind) });
    }

    fn addStmt(self: *CompositionalGen, stmt: LIR.CFStmt) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(stmt, LIR.StmtOrigin.test_fixture);
    }

    fn rcRow(self: *CompositionalGen, op: LIR.LowLevel) Allocator.Error!LIR.StmtRowId(LIR.LowLevel.RcEffect) {
        return self.store.addStmtRow(LIR.LowLevel.RcEffect, op.rcEffect());
    }

    fn freshJoin(self: *CompositionalGen) JoinPointId {
        const id: JoinPointId = @fromBackingInt(self.next_join_id);
        self.next_join_id += 1;
        return id;
    }

    fn u64Lit(val: i64) LIR.LiteralValue {
        return .{ .i64_literal = .{ .value = val, .layout_idx = .u64 } };
    }

    fn pickLocal(self: *CompositionalGen, env: []const ScopedLocal, kind: ValKind) ?LocalId {
        var count: usize = 0;
        for (env) |e| {
            if (e.kind == kind) count += 1;
        }
        if (count == 0) return null;
        var target = self.rand.uintLessThan(usize, count);
        for (env) |e| {
            if (e.kind == kind) {
                if (target == 0) return e.id;
                target -= 1;
            }
        }
        return null;
    }

    const Seq = struct {
        head: ?CFStmtId = null,
        /// Pointer to the `next` field of the tail statement to patch when appending.
        tail_stmt: ?CFStmtId = null,

        fn append(self: *Seq, store: *LirStore, sid: CFStmtId) void {
            if (self.head == null) {
                self.head = sid;
                self.tail_stmt = sid;
                return;
            }
            patchNext(store, self.tail_stmt.?, sid);
            self.tail_stmt = sid;
        }

        fn finish(self: Seq, store: *LirStore, term: CFStmtId) CFStmtId {
            if (self.head) |h| {
                patchNext(store, self.tail_stmt.?, term);
                return h;
            }
            return term;
        }
    };

    fn patchNext(store: *LirStore, stmt_id: CFStmtId, next_id: CFStmtId) void {
        switch (store.getCFStmtPtr(stmt_id).*) {
            inline .assign_literal,
            .assign_ref,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_call,
            .set_local,
            => |*s| s.next = next_id,
            .join => |*s| s.remainder = next_id,
            .init_uninitialized,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_tag,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .arena_enter,
            .arena_exit,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => unreachable, // generator only appends linear statements to Seq
        }
    }

    /// Generate a complete multi-procedure program (`proc 0` is entry `() -> u64`).
    fn generateProgram(self: *CompositionalGen) Allocator.Error!void {
        self.proc_count = 1 + self.rand.uintLessThan(u8, 4); // 1..4 procs

        // Declare proc signatures first so calls can target earlier/later/self procs.
        for (0..self.proc_count) |pi| {
            var meta: ProcMeta = .{ .id = undefined };
            if (pi == 0) {
                meta.param_count = 0;
                meta.ret_kind = .u64;
            } else {
                meta.param_count = 1 + self.rand.uintLessThan(u8, 3); // 1..3 params
                // Param 0 is always a `u64` depth/fuel/value scalar so recursive calls terminate!
                meta.param_kinds[0] = .u64;
                for (1..meta.param_count) |ai| {
                    meta.param_kinds[ai] = switch (self.rand.uintLessThan(u8, 5)) {
                        0 => .u64,
                        1 => .box_u64,
                        2 => .list_u64,
                        3 => .box_list_u64,
                        else => .ptr_box_u64,
                    };
                }
                meta.ret_kind = switch (self.rand.uintLessThan(u8, 4)) {
                    0 => .u64,
                    1 => .box_u64,
                    2 => .list_u64,
                    else => .box_list_u64,
                };
            }
            for (0..meta.param_count) |ai| {
                meta.param_locals[ai] = try self.newLocal(meta.param_kinds[ai]);
            }
            const arg_span = try self.store.addLocalSpan(meta.param_locals[0..meta.param_count]);
            meta.id = try self.store.addProcSpec(.{
                .name = LIR.Symbol.fromRaw(pi + 1),
                .identity = LIR.ProcIdentity.forTest(@intCast(pi + 1)),
                .args = arg_span,
                .ret_layout = self.types.layoutOf(meta.ret_kind),
            }, base.SourceLoc.none);
            self.procs[pi] = meta;
        }

        // Emit body for each procedure by randomly composing small typed constructs.
        for (0..self.proc_count) |pi| {
            const meta = self.procs[pi];
            var env = std.ArrayList(ScopedLocal).empty;
            defer env.deinit(self.allocator);
            for (0..meta.param_count) |ai| {
                try env.append(self.allocator, .{
                    .id = meta.param_locals[ai],
                    .kind = meta.param_kinds[ai],
                });
            }
            // Roughly 1/3 of helper procedures use bounded self-recursion on param 0
            // (depth 0 -> base case, depth > 0 -> recursive self-call with depth - 1).
            const body = if (pi > 0 and self.rand.uintLessThan(u8, 3) == 0)
                try self.emitRecursiveProc(pi, &env, meta.ret_kind)
            else
                try self.emitBlock(pi, &env, meta.ret_kind, 0, true);
            self.store.setProcSpecBody(meta.id, body);
        }
    }

    /// Emit a bounded self-recursive helper procedure switching on `param 0`
    /// (`0` -> base case block, `default` -> decrement `param 0`, self-call, combine/return).
    fn emitRecursiveProc(
        self: *CompositionalGen,
        proc_idx: usize,
        env: *std.ArrayList(ScopedLocal),
        desired_kind: ValKind,
    ) Allocator.Error!CFStmtId {
        const meta = self.procs[proc_idx];
        const depth_param = meta.param_locals[0];
        const base_body = try self.emitBlock(proc_idx, env, desired_kind, 1, true);

        var rec_seq: Seq = .{};
        const saved_len = env.items.len;
        defer env.shrinkRetainingCapacity(saved_len);

        const one = try self.newLocal(.u64);
        rec_seq.append(self.store, try self.addStmt(.{ .assign_literal = .{
            .target = one,
            .value = u64Lit(1),
            .next = undefined,
        } }));
        const next_depth = try self.newLocal(.u64);
        rec_seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
            .target = next_depth,
            .op = .num_int_sub_wrap,
            .rc_effect = try self.rcRow(.num_int_sub_wrap),
            .args = try self.store.addLocalSpan(&.{ depth_param, one }),
            .next = undefined,
        } }));
        var args_buf: [3]LocalId = undefined;
        args_buf[0] = next_depth;
        for (1..meta.param_count) |ai| {
            args_buf[ai] = meta.param_locals[ai];
        }
        const rec_res = try self.newLocal(desired_kind);
        rec_seq.append(self.store, try self.addStmt(.{ .assign_call = .{
            .target = rec_res,
            .proc = meta.id,
            .args = try self.store.addLocalSpan(args_buf[0..meta.param_count]),
            .next = undefined,
        } }));
        try env.append(self.allocator, .{ .id = rec_res, .kind = desired_kind });
        const rec_tail = try self.emitBlock(proc_idx, env, desired_kind, 1, true);
        const rec_body = rec_seq.finish(self.store, rec_tail);

        // Clamp incoming `depth_param` by switching on 0, 1, 2 (default treats >= 3 as base
        // case so recursion depth is always strictly <= 2 regardless of caller's scalar value!).
        const branches = try self.store.addCFSwitchBranches(&.{
            .{ .value = 1, .body = rec_body },
            .{ .value = 2, .body = rec_body },
        });
        return try self.addStmt(.{ .switch_stmt = .{
            .cond = depth_param,
            .branches = branches,
            .default_branch = base_body,
        } });
    }

    /// Emit a typed sequence of statements ending in a `ret` (if `is_return`) or
    /// setting `out_join_param` and jumping to `out_join`!
    fn emitBlock(
        self: *CompositionalGen,
        proc_idx: usize,
        env: *std.ArrayList(ScopedLocal),
        desired_kind: ValKind,
        depth: u8,
        is_return: bool,
    ) Allocator.Error!CFStmtId {
        var seq: Seq = .{};
        const saved_env_len = env.items.len;
        defer env.shrinkRetainingCapacity(saved_env_len);

        // Seed a small `u64` constant so every block always has at least one `u64` in scope.
        const seed_u64 = try self.newLocal(.u64);
        const seed_val: i64 = @intCast(1 + self.rand.uintLessThan(u8, 17));
        seq.append(self.store, try self.addStmt(.{ .assign_literal = .{
            .target = seed_u64,
            .value = u64Lit(seed_val),
            .next = undefined,
        } }));
        try env.append(self.allocator, .{ .id = seed_u64, .kind = .u64 });

        const stmt_budget = 2 + self.rand.uintLessThan(u8, 6);
        for (0..stmt_budget) |_| {
            try self.emitRandomStep(proc_idx, &seq, env, depth);
        }

        // Optionally compose a nested structured control-flow construct (diamond or loop)
        // when depth permits!
        if (depth < 2 and self.rand.uintLessThan(u8, 10) < 6) {
            if (self.rand.boolean()) {
                try self.emitDiamond(proc_idx, &seq, env, depth + 1);
            } else {
                try self.emitLoop(proc_idx, &seq, env, depth + 1);
            }
        }

        // Optionally split into a multi-return `switch_stmt` (exercises mixed return paths).
        if (is_return and depth < 2 and self.rand.uintLessThan(u8, 4) == 0) {
            const cond = self.pickLocal(env.items, .u64).?;
            const arm_a = try self.emitBlock(proc_idx, env, desired_kind, depth + 1, true);
            const arm_b = try self.emitBlock(proc_idx, env, desired_kind, depth + 1, true);
            const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = arm_a }});
            const sw = try self.addStmt(.{ .switch_stmt = .{
                .cond = cond,
                .branches = branches,
                .default_branch = arm_b,
            } });
            return seq.finish(self.store, sw);
        }

        // Optionally emit a frame-replacing tail call on return (tests C7!).
        if (is_return and self.rand.uintLessThan(u8, 8) == 0) {
            if (try self.tryEmitTailCall(proc_idx, env.items, desired_kind)) |tc_stmt| {
                return seq.finish(self.store, tc_stmt);
            }
        }

        // Materialize a local of `desired_kind` and return it.
        const result_local = try self.ensureLocalOfKind(&seq, env, desired_kind);
        const ret_stmt = try self.addStmt(.{ .ret = .{ .value = result_local } });
        return seq.finish(self.store, ret_stmt);
    }

    fn tryEmitTailCall(
        self: *CompositionalGen,
        proc_idx: usize,
        env: []const ScopedLocal,
        desired_kind: ValKind,
    ) Allocator.Error!?CFStmtId {
        // Only tail-call strictly higher-indexed procs so call graph stays terminating.
        for (proc_idx + 1..self.proc_count) |ci| {
            const callee = self.procs[ci];
            if (callee.ret_kind != desired_kind) continue;
            var args_buf: [3]LocalId = undefined;
            var ok = true;
            for (0..callee.param_count) |ai| {
                if (self.pickLocal(env, callee.param_kinds[ai])) |lid| {
                    args_buf[ai] = lid;
                } else {
                    ok = false;
                    break;
                }
            }
            if (!ok) continue;
            const res = try self.newLocal(desired_kind);
            const s_ret = try self.addStmt(.{ .ret = .{ .value = res } });
            const extra = try self.store.addStmtRow(LIR.CallExtra, .{ .frame_call = .forward });
            return try self.addStmt(.{ .assign_call = .{
                .target = res,
                .proc = callee.id,
                .args = try self.store.addLocalSpan(args_buf[0..callee.param_count]),
                .extra = extra,
                .next = s_ret,
            } });
        }
        return null;
    }

    fn ensureLocalOfKind(
        self: *CompositionalGen,
        seq: *Seq,
        env: *std.ArrayList(ScopedLocal),
        kind: ValKind,
    ) Allocator.Error!LocalId {
        if (self.pickLocal(env.items, kind)) |existing| {
            if (self.rand.uintLessThan(u8, 4) < 3) return existing;
        }
        const u_loc = self.pickLocal(env.items, .u64).?;
        switch (kind) {
            .u64 => return u_loc,
            .box_u64 => {
                const dst = try self.newLocal(.box_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                    .target = dst,
                    .op = .box_box,
                    .rc_effect = try self.rcRow(.box_box),
                    .args = try self.store.addLocalSpan(&.{u_loc}),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .box_u64 });
                return dst;
            },
            .list_u64 => {
                const dst = try self.newLocal(.list_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_list = .{
                    .target = dst,
                    .elems = try self.store.addLocalSpan(&.{ u_loc, u_loc }),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .list_u64 });
                return dst;
            },
            .box_list_u64 => {
                const list_loc = try self.ensureLocalOfKind(seq, env, .list_u64);
                const dst = try self.newLocal(.box_list_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                    .target = dst,
                    .op = .box_box,
                    .rc_effect = try self.rcRow(.box_box),
                    .args = try self.store.addLocalSpan(&.{list_loc}),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .box_list_u64 });
                return dst;
            },
            .pair_box_u64 => {
                const b = try self.ensureLocalOfKind(seq, env, .box_u64);
                const dst = try self.newLocal(.pair_box_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_struct = .{
                    .target = dst,
                    .fields = try self.store.addLocalSpan(&.{ b, u_loc }),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .pair_box_u64 });
                return dst;
            },
            .ptr_box_u64 => {
                const dst = try self.newLocal(.ptr_box_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                    .target = dst,
                    .op = .ptr_alloca,
                    .rc_effect = try self.rcRow(.ptr_alloca),
                    .args = LIR.LocalSpan.empty(),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .ptr_box_u64 });
                return dst;
            },
        }
    }

    /// Emit one random typed LIR construct and append it to `seq`.
    fn emitRandomStep(
        self: *CompositionalGen,
        proc_idx: usize,
        seq: *Seq,
        env: *std.ArrayList(ScopedLocal),
        depth: u8,
    ) Allocator.Error!void {
        _ = depth;
        const choice = self.rand.uintLessThan(u8, 13);
        const u_a = self.pickLocal(env.items, .u64).?;
        const u_b = self.pickLocal(env.items, .u64).?;

        switch (choice) {
            0 => {
                // `box_box(u64)`
                const dst = try self.newLocal(.box_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                    .target = dst,
                    .op = .box_box,
                    .rc_effect = try self.rcRow(.box_box),
                    .args = try self.store.addLocalSpan(&.{u_a}),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .box_u64 });
            },
            1 => {
                // `assign_list([u_a, u_b])`
                const dst = try self.newLocal(.list_u64);
                seq.append(self.store, try self.addStmt(.{ .assign_list = .{
                    .target = dst,
                    .elems = try self.store.addLocalSpan(&.{ u_a, u_b }),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .list_u64 });
            },
            2 => {
                // `box_box(list_u64)` (nested Box(List(u64))!)
                if (self.pickLocal(env.items, .list_u64)) |l| {
                    const dst = try self.newLocal(.box_list_u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                        .target = dst,
                        .op = .box_box,
                        .rc_effect = try self.rcRow(.box_box),
                        .args = try self.store.addLocalSpan(&.{l}),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = dst, .kind = .box_list_u64 });
                }
            },
            3 => {
                // `box_unbox_borrowed` or `box_unbox` on `Box(u64)`
                if (self.pickLocal(env.items, .box_u64)) |b| {
                    const op: LIR.LowLevel = if (self.rand.boolean()) .box_unbox_borrowed else .box_unbox;
                    const dst = try self.newLocal(.u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                        .target = dst,
                        .op = op,
                        .rc_effect = try self.rcRow(op),
                        .args = try self.store.addLocalSpan(&.{b}),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = dst, .kind = .u64 });
                }
            },
            4 => {
                // `box_unbox_borrowed` on `Box(List(u64))` -> `List(u64)`
                if (self.pickLocal(env.items, .box_list_u64)) |bl| {
                    const dst = try self.newLocal(.list_u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                        .target = dst,
                        .op = .box_unbox_borrowed,
                        .rc_effect = try self.rcRow(.box_unbox_borrowed),
                        .args = try self.store.addLocalSpan(&.{bl}),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = dst, .kind = .list_u64 });
                }
            },
            5 => {
                // `list_len` or `list_get_unsafe` (index 0 on non-empty list)
                if (self.pickLocal(env.items, .list_u64)) |l| {
                    const dst = try self.newLocal(.u64);
                    if (self.rand.boolean()) {
                        seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                            .target = dst,
                            .op = .list_len,
                            .rc_effect = try self.rcRow(.list_len),
                            .args = try self.store.addLocalSpan(&.{l}),
                            .next = undefined,
                        } }));
                    } else {
                        const zero = try self.newLocal(.u64);
                        seq.append(self.store, try self.addStmt(.{ .assign_literal = .{
                            .target = zero,
                            .value = u64Lit(0),
                            .next = undefined,
                        } }));
                        seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                            .target = dst,
                            .op = .list_get_unsafe,
                            .rc_effect = try self.rcRow(.list_get_unsafe),
                            .args = try self.store.addLocalSpan(&.{ l, zero }),
                            .next = undefined,
                        } }));
                    }
                    try env.append(self.allocator, .{ .id = dst, .kind = .u64 });
                }
            },
            6 => {
                // `list_set(list, 0, u_a)` (heap-requiring runtimeUniqueness op!)
                if (self.pickLocal(env.items, .list_u64)) |l| {
                    const zero = try self.newLocal(.u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_literal = .{
                        .target = zero,
                        .value = u64Lit(0),
                        .next = undefined,
                    } }));
                    const dst = try self.newLocal(.list_u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                        .target = dst,
                        .op = .list_set,
                        .rc_effect = try self.rcRow(.list_set),
                        .args = try self.store.addLocalSpan(&.{ l, zero, u_a }),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = dst, .kind = .list_u64 });
                }
            },
            7 => {
                // `assign_struct({ box, u64 })` + optional `assign_ref(.field, 0)`
                if (self.pickLocal(env.items, .box_u64)) |b| {
                    const pair = try self.newLocal(.pair_box_u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_struct = .{
                        .target = pair,
                        .fields = try self.store.addLocalSpan(&.{ b, u_a }),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = pair, .kind = .pair_box_u64 });
                    const extracted = try self.newLocal(.box_u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_ref = .{
                        .target = extracted,
                        .op = LIR.RefOp.field(pair, 0),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = extracted, .kind = .box_u64 });
                }
            },
            8 => {
                // `assign_ref(.local)` alias of a random existing local
                const picked = env.items[self.rand.uintLessThan(usize, env.items.len)];
                const dst = try self.newLocal(picked.kind);
                seq.append(self.store, try self.addStmt(.{ .assign_ref = .{
                    .target = dst,
                    .op = LIR.RefOp.local(picked.id),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = picked.kind });
            },
            9 => {
                // `ptr_store(ptr, box)` + `ptr_load(ptr)` (tests C3!)
                if (self.pickLocal(env.items, .box_u64)) |b| {
                    const p = self.pickLocal(env.items, .ptr_box_u64) orelse blk: {
                        const np = try self.newLocal(.ptr_box_u64);
                        seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                            .target = np,
                            .op = .ptr_alloca,
                            .rc_effect = try self.rcRow(.ptr_alloca),
                            .args = LIR.LocalSpan.empty(),
                            .next = undefined,
                        } }));
                        try env.append(self.allocator, .{ .id = np, .kind = .ptr_box_u64 });
                        break :blk np;
                    };
                    const zst = try self.store.addLocal(.{ .layout_idx = .zst });
                    seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                        .target = zst,
                        .op = .ptr_store,
                        .rc_effect = try self.rcRow(.ptr_store),
                        .args = try self.store.addLocalSpan(&.{ p, b }),
                        .next = undefined,
                    } }));
                    const loaded = try self.newLocal(.box_u64);
                    seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                        .target = loaded,
                        .op = .ptr_load,
                        .rc_effect = try self.rcRow(.ptr_load),
                        .args = try self.store.addLocalSpan(&.{p}),
                        .next = undefined,
                    } }));
                    try env.append(self.allocator, .{ .id = loaded, .kind = .box_u64 });
                }
            },
            10, 11 => {
                // Direct `assign_call` to a strictly higher-indexed proc (guaranteed acyclic termination!)
                if (proc_idx + 1 < self.proc_count) {
                    const ci = proc_idx + 1 + self.rand.uintLessThan(usize, self.proc_count - proc_idx - 1);
                    const callee = self.procs[ci];
                    var args_buf: [3]LocalId = undefined;
                    var ok = true;
                    for (0..callee.param_count) |ai| {
                        if (self.pickLocal(env.items, callee.param_kinds[ai])) |lid| {
                            args_buf[ai] = lid;
                        } else {
                            ok = false;
                            break;
                        }
                    }
                    if (ok) {
                        const dst = try self.newLocal(callee.ret_kind);
                        seq.append(self.store, try self.addStmt(.{ .assign_call = .{
                            .target = dst,
                            .proc = callee.id,
                            .args = try self.store.addLocalSpan(args_buf[0..callee.param_count]),
                            .next = undefined,
                        } }));
                        try env.append(self.allocator, .{ .id = dst, .kind = callee.ret_kind });
                    }
                }
            },
            else => {
                // `num_int_add_wrap(u_a, u_b)`
                const dst = try self.newLocal(.u64);
                seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
                    .target = dst,
                    .op = .num_int_add_wrap,
                    .rc_effect = try self.rcRow(.num_int_add_wrap),
                    .args = try self.store.addLocalSpan(&.{ u_a, u_b }),
                    .next = undefined,
                } }));
                try env.append(self.allocator, .{ .id = dst, .kind = .u64 });
            },
        }
    }

    /// Compose a `switch_stmt` diamond merging two randomly constructed branches into
    /// a `join` parameter `merged`, then continuing sequentially in `join.body`!
    fn emitDiamond(
        self: *CompositionalGen,
        proc_idx: usize,
        seq: *Seq,
        env: *std.ArrayList(ScopedLocal),
        depth: u8,
    ) Allocator.Error!void {
        const cond = self.pickLocal(env.items, .u64).?;
        const merge_kind: ValKind = switch (self.rand.uintLessThan(u8, 3)) {
            0 => .box_u64,
            1 => .list_u64,
            else => .u64,
        };
        const merged = try self.newLocal(merge_kind);
        const jid = self.freshJoin();

        // Arm A:
        var arm_a_seq: Seq = .{};
        const env_len_before = env.items.len;
        try self.emitRandomStep(proc_idx, &arm_a_seq, env, depth);
        const val_a = try self.ensureLocalOfKind(&arm_a_seq, env, merge_kind);
        const jmp_a = try self.addStmt(.{ .jump = .{ .target = jid } });
        const set_a = try self.addStmt(.{ .set_local = .{
            .target = merged,
            .value = val_a,
            .mode = .initialize_join_param,
            .next = jmp_a,
        } });
        const arm_a_head = arm_a_seq.finish(self.store, set_a);
        env.shrinkRetainingCapacity(env_len_before);

        // Arm B:
        var arm_b_seq: Seq = .{};
        try self.emitRandomStep(proc_idx, &arm_b_seq, env, depth);
        const val_b = try self.ensureLocalOfKind(&arm_b_seq, env, merge_kind);
        const jmp_b = try self.addStmt(.{ .jump = .{ .target = jid } });
        const set_b = try self.addStmt(.{ .set_local = .{
            .target = merged,
            .value = val_b,
            .mode = .initialize_join_param,
            .next = jmp_b,
        } });
        const arm_b_head = arm_b_seq.finish(self.store, set_b);
        env.shrinkRetainingCapacity(env_len_before);

        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = arm_a_head }});
        const sw = try self.addStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = branches,
            .default_branch = arm_b_head,
        } });

        // Continuation lives in `join.body`! Emit a dummy `assign_ref` as `join.body` head
        // so `seq.tail_stmt` can continue appending right after the join!
        const cont_anchor = try self.newLocal(merge_kind);
        const anchor_stmt = try self.addStmt(.{ .assign_ref = .{
            .target = cont_anchor,
            .op = LIR.RefOp.local(merged),
            .next = undefined,
        } });
        const jstmt = try self.addStmt(.{ .join = .{
            .id = jid,
            .params = try self.store.addLocalSpan(&.{merged}),
            .body = anchor_stmt,
            .remainder = sw,
        } });

        // Attach `jstmt` onto `seq`, and then set `seq.tail_stmt = anchor_stmt`!
        if (seq.head == null) {
            seq.head = jstmt;
        } else {
            patchNext(self.store, seq.tail_stmt.?, jstmt);
        }
        seq.tail_stmt = anchor_stmt;
        try env.append(self.allocator, .{ .id = cont_anchor, .kind = merge_kind });
    }

    /// Compose a bounded counting loop (`trip_count = 3`) with:
    /// - Optional loop-carried pointer join param (may hold a loop-allocated value!)
    /// - Random body statements (allocs, calls, `list_set`, optional nested loop/diamond)
    /// - Optional exit-escaping local read in post-loop continuation (tests C6!)
    fn emitLoop(
        self: *CompositionalGen,
        proc_idx: usize,
        seq: *Seq,
        env: *std.ArrayList(ScopedLocal),
        depth: u8,
    ) Allocator.Error!void {
        const loop_jid = self.freshJoin();
        const exit_jid = self.freshJoin();

        const carry_ptr = self.rand.boolean();
        const carry_kind: ValKind = if (self.rand.boolean()) .list_u64 else .box_u64;
        const exit_carry = self.rand.boolean();
        const exit_kind: ValKind = if (self.rand.boolean()) .list_u64 else .box_u64;

        const cnt_param = try self.newLocal(.u64);
        const init_cnt = try self.newLocal(.u64);
        const one_lit = try self.newLocal(.u64);
        const next_cnt = try self.newLocal(.u64);

        const maybe_carry_param: ?LocalId = if (carry_ptr) try self.newLocal(carry_kind) else null;
        const maybe_exit_param: ?LocalId = if (exit_carry) try self.newLocal(exit_kind) else null;

        // Pre-loop entry sequence: initialize counter = 3 (and optional carry_param).
        var pre_seq: Seq = .{};
        pre_seq.append(self.store, try self.addStmt(.{ .assign_literal = .{
            .target = init_cnt,
            .value = u64Lit(3),
            .next = undefined,
        } }));
        pre_seq.append(self.store, try self.addStmt(.{ .assign_literal = .{
            .target = one_lit,
            .value = u64Lit(1),
            .next = undefined,
        } }));
        if (maybe_carry_param) |cp| {
            const init_carry = try self.ensureLocalOfKind(&pre_seq, env, carry_kind);
            pre_seq.append(self.store, try self.addStmt(.{ .set_local = .{
                .target = cp,
                .value = init_carry,
                .mode = .initialize_join_param,
                .next = undefined,
            } }));
        }
        const enter_jmp = try self.addStmt(.{ .jump = .{ .target = loop_jid } });
        const set_init_cnt = try self.addStmt(.{ .set_local = .{
            .target = cnt_param,
            .value = init_cnt,
            .mode = .initialize_join_param,
            .next = enter_jmp,
        } });
        const pre_head = pre_seq.finish(self.store, set_init_cnt);

        // Loop body sequence:
        const env_len_before = env.items.len;
        try env.append(self.allocator, .{ .id = cnt_param, .kind = .u64 });
        if (maybe_carry_param) |cp| {
            try env.append(self.allocator, .{ .id = cp, .kind = carry_kind });
        }

        var body_seq: Seq = .{};
        const body_steps = 2 + self.rand.uintLessThan(u8, 4);
        for (0..body_steps) |_| {
            try self.emitRandomStep(proc_idx, &body_seq, env, depth);
        }
        if (depth < 2 and self.rand.uintLessThan(u8, 4) == 0) {
            try self.emitLoop(proc_idx, &body_seq, env, depth + 1);
        }

        // Backedge branch (when `cnt_param != 0`): decrement counter, optionally update carry.
        var back_seq: Seq = .{};
        back_seq.append(self.store, try self.addStmt(.{ .assign_low_level = .{
            .target = next_cnt,
            .op = .num_int_sub_wrap,
            .rc_effect = try self.rcRow(.num_int_sub_wrap),
            .args = try self.store.addLocalSpan(&.{ cnt_param, one_lit }),
            .next = undefined,
        } }));
        if (maybe_carry_param) |cp| {
            // Randomly either keep `cp` or overwrite `cp` with a freshly allocated loop local!
            const next_carry = try self.ensureLocalOfKind(&back_seq, env, carry_kind);
            back_seq.append(self.store, try self.addStmt(.{ .set_local = .{
                .target = cp,
                .value = next_carry,
                .mode = .initialize_join_param,
                .next = undefined,
            } }));
        }
        const back_jmp = try self.addStmt(.{ .jump = .{ .target = loop_jid } });
        const set_next_cnt = try self.addStmt(.{ .set_local = .{
            .target = cnt_param,
            .value = next_cnt,
            .mode = .initialize_join_param,
            .next = back_jmp,
        } });
        const back_head = back_seq.finish(self.store, set_next_cnt);

        // Exit branch (when `cnt_param == 0`): optionally export a loop-allocated local via `exit_jid`!
        var exit_arm_seq: Seq = .{};
        if (maybe_exit_param) |ep| {
            const exit_val = try self.ensureLocalOfKind(&exit_arm_seq, env, exit_kind);
            exit_arm_seq.append(self.store, try self.addStmt(.{ .set_local = .{
                .target = ep,
                .value = exit_val,
                .mode = .initialize_join_param,
                .next = undefined,
            } }));
        }
        const exit_jmp = try self.addStmt(.{ .jump = .{ .target = exit_jid } });
        const exit_arm_head = exit_arm_seq.finish(self.store, exit_jmp);

        const sw_branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = exit_arm_head }});
        const sw = try self.addStmt(.{ .switch_stmt = .{
            .cond = cnt_param,
            .branches = sw_branches,
            .default_branch = back_head,
        } });
        const body_head = body_seq.finish(self.store, sw);
        env.shrinkRetainingCapacity(env_len_before);

        // Loop join wraps `pre_head` -> `body_head`.
        var loop_params_buf: [2]LocalId = undefined;
        var loop_params_len: usize = 0;
        loop_params_buf[loop_params_len] = cnt_param;
        loop_params_len += 1;
        if (maybe_carry_param) |cp| {
            loop_params_buf[loop_params_len] = cp;
            loop_params_len += 1;
        }
        const loop_join_stmt = try self.addStmt(.{ .join = .{
            .id = loop_jid,
            .params = try self.store.addLocalSpan(loop_params_buf[0..loop_params_len]),
            .body = body_head,
            .remainder = pre_head,
        } });

        // Post-loop continuation lives in `exit_jid.body`!
        const anchor_stmt = blk: {
            if (maybe_exit_param) |ep| {
                const post_alias = try self.newLocal(exit_kind);
                try env.append(self.allocator, .{ .id = post_alias, .kind = exit_kind });
                break :blk try self.addStmt(.{ .assign_ref = .{
                    .target = post_alias,
                    .op = LIR.RefOp.local(ep),
                    .next = undefined,
                } });
            } else {
                const post_u = try self.newLocal(.u64);
                try env.append(self.allocator, .{ .id = post_u, .kind = .u64 });
                break :blk try self.addStmt(.{ .assign_literal = .{
                    .target = post_u,
                    .value = u64Lit(0),
                    .next = undefined,
                } });
            }
        };
        const exit_params = if (maybe_exit_param) |ep|
            try self.store.addLocalSpan(&.{ep})
        else
            LIR.LocalSpan.empty();
        const exit_join_stmt = try self.addStmt(.{ .join = .{
            .id = exit_jid,
            .params = exit_params,
            .body = anchor_stmt,
            .remainder = loop_join_stmt,
        } });

        if (seq.head == null) {
            seq.head = exit_join_stmt;
        } else {
            patchNext(self.store, seq.tail_stmt.?, exit_join_stmt);
        }
        seq.tail_stmt = anchor_stmt;
    }
};

// Independent Tagged-Pointer Reference LIR Interpreter Oracle

const InterpError = Allocator.Error || error{
    UseAfterFree,
    InteriorHeapLeakFromNonHeapContainer,
    CallerArenaReturnedHeapValue,
    ArenaLifoViolation,
    CallerArenaWrongRegion,
    RcOpOnNonHeapMemory,
    EscapedNonHeapValueViaPtrStore,
    JoinStorageClassDisagreement,
    StepLimitExceeded,
};

const CellStorage = union(enum) {
    heap,
    stack: struct { frame_id: u32, stmt: CFStmtId },
    proc_arena: u32,
    loop_arena: struct { frame_id: u32, loop_id: JoinPointId },
};

const Value = union(enum) {
    uninit,
    u64_val: u64,
    cell: u32,
    pair: struct { first: u32, second: u64 },
    ptr_slot: u32,
    zst,
};

const CellPayload = union(enum) {
    box_val: Value,
    list_u64: []u64,
};

const Cell = struct {
    storage: CellStorage,
    alive: bool = true,
    payload: CellPayload,
};

const JoinObs = struct {
    local: LocalId,
    in_caller_arena: bool,
    param_heap_mask: u8,
    is_heap: bool,
};

const TaggedInterpreter = struct {
    allocator: Allocator,
    store: *const LirStore,
    plan: ?*const EscapeArena.Plan,
    cells: std.ArrayList(Cell) = .empty,
    /// Simulated stack slots for `ptr_alloca` (`ptr_slot -> Value`).
    ptr_slots: std.ArrayList(Value) = .empty,
    /// Cross-activation join-parameter storage-class tracker keyed by
    /// `(local, in_caller_arena, param_heap_mask)` so separate caller-arena
    /// specializations and read-only borrowed calls with distinct caller storage
    /// classes do not collide, while any mixed heap/non-heap join is caught.
    join_obs: std.ArrayList(JoinObs) = .empty,
    /// Every arena cell in allocation order. The runtime (`ScopedArena`) is ONE bump
    /// arena with mark/reset, not a set of independent regions, so a region can only be
    /// released by resetting to the mark taken when it began, and that releases
    /// everything allocated since, whatever region the plan meant it for.
    ///
    /// Discipline modelled here:
    /// - a procedure entered WITHOUT a caller arena marks at entry and resets at exit;
    /// - a procedure entered WITH a caller arena never resets at exit (its return value
    ///   sits above its own temporaries, so the caller's reset releases both);
    /// - a loop marks when it is entered and resets at every backedge and exit.
    arena_stack: std.ArrayList(u32) = .empty,
    /// Regions that are currently open, as the storage tag their cells carry. A reset
    /// that releases a cell of a region that is still open is a plan the single arena
    /// cannot honour (`error.ArenaLifoViolation`), whether or not the cell is used again.
    open_regions: std.ArrayList(CellStorage) = .empty,
    next_frame_id: u32 = 1,
    next_region_id: u32 = 1,
    step_count: usize = 0,

    fn init(allocator: Allocator, store: *const LirStore, plan: ?*const EscapeArena.Plan) TaggedInterpreter {
        return .{
            .allocator = allocator,
            .store = store,
            .plan = plan,
        };
    }

    fn deinit(self: *TaggedInterpreter) void {
        for (self.cells.items) |cell| {
            if (cell.payload == .list_u64) {
                self.allocator.free(cell.payload.list_u64);
            }
        }
        self.cells.deinit(self.allocator);
        self.ptr_slots.deinit(self.allocator);
        self.join_obs.deinit(self.allocator);
        self.arena_stack.deinit(self.allocator);
        self.open_regions.deinit(self.allocator);
    }

    fn allocCell(self: *TaggedInterpreter, storage: CellStorage, payload: CellPayload) InterpError!u32 {
        // If reusing a `.stack` slot in the same frame (inside a loop!), invalidate the
        // previous iteration's cell at `(frame_id, stmt)` so any dangling reference triggers UAF!
        if (storage == .stack) {
            for (self.cells.items) |*c| {
                if (c.alive and c.storage == .stack and
                    c.storage.stack.frame_id == storage.stack.frame_id and
                    c.storage.stack.stmt == storage.stack.stmt)
                {
                    try self.killCell(c);
                }
            }
        }
        const id: u32 = @intCast(self.cells.items.len);
        try self.cells.append(self.allocator, .{
            .storage = storage,
            .alive = true,
            .payload = payload,
        });
        if (storage == .proc_arena or storage == .loop_arena) {
            try self.arena_stack.append(self.allocator, id);
        }
        return id;
    }

    /// Kill a cell and check zero interior heap leak: a dying non-heap container
    /// (`stack` / `proc_arena` / `loop_arena`) MUST NOT hold a pointer to a `.heap` cell!
    fn killCell(self: *TaggedInterpreter, cell: *Cell) InterpError!void {
        if (!cell.alive) return;
        if (cell.storage != .heap) {
            switch (cell.payload) {
                .box_val => |v| try self.assertNoHeapChild(v),
                .list_u64 => {},
            }
        }
        cell.alive = false;
    }

    fn assertNoHeapChild(self: *const TaggedInterpreter, val: Value) InterpError!void {
        switch (val) {
            .cell => |cid| {
                const child = self.cells.items[cid];
                if (child.storage == .heap) return error.InteriorHeapLeakFromNonHeapContainer;
            },
            .pair => |p| {
                const child = self.cells.items[p.first];
                if (child.storage == .heap) return error.InteriorHeapLeakFromNonHeapContainer;
            },
            .u64_val, .ptr_slot, .zst, .uninit => {},
        }
    }

    fn assertValueAlive(self: *const TaggedInterpreter, val: Value) InterpError!void {
        switch (val) {
            .cell => |cid| {
                const c = self.cells.items[cid];
                if (!c.alive) return error.UseAfterFree;
                if (c.payload == .box_val) try self.assertValueAlive(c.payload.box_val);
            },
            .pair => |p| {
                const c = self.cells.items[p.first];
                if (!c.alive) return error.UseAfterFree;
                if (c.payload == .box_val) try self.assertValueAlive(c.payload.box_val);
            },
            .u64_val, .ptr_slot, .zst, .uninit => {},
        }
    }

    fn assertValueInRegion(self: *const TaggedInterpreter, val: Value, expected: CellStorage) InterpError!void {
        switch (val) {
            .cell => |cid| {
                const c = self.cells.items[cid];
                if (!c.alive) return error.UseAfterFree;
                if (c.storage == .heap) return error.CallerArenaReturnedHeapValue;
                if (!std.meta.eql(c.storage, expected)) return error.CallerArenaWrongRegion;
                if (c.payload == .box_val) try self.assertValueInRegion(c.payload.box_val, expected);
            },
            .pair => |p| try self.assertValueInRegion(.{ .cell = p.first }, expected),
            .u64_val, .ptr_slot, .zst, .uninit => {},
        }
    }

    /// Reset the single arena to `mark`: release every arena cell allocated since.
    /// `still_iterating` is the loop region whose iteration is ending, if any; its
    /// cells are meant to die here even though the region stays open.
    fn resetArenaTo(self: *TaggedInterpreter, mark: usize, still_iterating: ?CellStorage) InterpError!void {
        while (self.arena_stack.items.len > mark) {
            const cid = self.arena_stack.pop().?;
            const cell = &self.cells.items[cid];
            if (!cell.alive) continue;
            for (self.open_regions.items) |open| {
                if (!std.meta.eql(open, cell.storage)) continue;
                if (still_iterating) |iter| {
                    if (std.meta.eql(iter, open)) continue;
                }
                return error.ArenaLifoViolation;
            }
            try self.killCell(cell);
        }
    }

    /// End a frame: its stack slots die, its regions close, and, unless it was handed
    /// a caller arena, the arena is reset to where it stood at entry.
    fn teardownFrame(
        self: *TaggedInterpreter,
        frame_id: u32,
        entry_mark: usize,
        open_base: usize,
        entered_with_arena: bool,
    ) InterpError!void {
        for (self.cells.items) |*c| {
            if (!c.alive) continue;
            if (c.storage == .stack and c.storage.stack.frame_id == frame_id) try self.killCell(c);
        }
        self.open_regions.shrinkRetainingCapacity(open_base);
        if (!entered_with_arena) try self.resetArenaTo(entry_mark, null);
    }

    /// One answered question: can `from` reach `target` without passing through the
    /// headers of the `enclosing` outermost active loops?
    const ReachMemo = struct { from: CFStmtId, target: CFStmtId, enclosing: usize, reaches: bool };

    /// Whether `from` is still inside the loop headed by `target`, given the active
    /// loops `active_loops[0..enclosing]` around it: it is iff it can get back to the
    /// header without going through an enclosing loop's header. Plain reachability is
    /// not enough, because from just past an inner loop the outer backedge leads back
    /// into the inner loop again. Answers are memoised per frame; the enclosing loops of
    /// a given header do not change while that frame runs.
    fn stillInsideLoop(
        self: *const TaggedInterpreter,
        memo: *std.ArrayList(ReachMemo),
        join_bodies: *const collections.DenseMap(JoinPointId, CFStmtId),
        active_loops: []const JoinPointId,
        enclosing: usize,
        from: CFStmtId,
        target: CFStmtId,
    ) Allocator.Error!bool {
        for (memo.items) |m| {
            if (m.from == from and m.target == target and m.enclosing == enclosing) return m.reaches;
        }
        var avoid_buf: [16]CFStmtId = undefined;
        std.debug.assert(enclosing <= avoid_buf.len);
        for (active_loops[0..enclosing], 0..) |lid, i| avoid_buf[i] = join_bodies.get(lid).?;
        const reaches = try self.stmtCanReach(join_bodies, from, target, avoid_buf[0..enclosing]);
        try memo.append(self.allocator, .{ .from = from, .target = target, .enclosing = enclosing, .reaches = reaches });
        return reaches;
    }

    /// Control is moving to `dest`. Every active loop that `dest` is no longer inside
    /// has been left: close it and reset the arena to the mark taken at its entry.
    fn closeExitedLoops(
        self: *TaggedInterpreter,
        memo: *std.ArrayList(ReachMemo),
        join_bodies: *const collections.DenseMap(JoinPointId, CFStmtId),
        active_loops: *std.ArrayList(JoinPointId),
        loop_marks: *std.ArrayList(usize),
        dest: CFStmtId,
    ) InterpError!void {
        while (active_loops.items.len > 0) {
            const top = active_loops.items.len - 1;
            const top_hdr = join_bodies.get(active_loops.items[top]).?;
            if (dest == top_hdr) break;
            if (try self.stillInsideLoop(memo, join_bodies, active_loops.items, top, dest, top_hdr)) break;
            _ = active_loops.pop();
            const mark = loop_marks.pop().?;
            _ = self.open_regions.pop();
            try self.resetArenaTo(mark, null);
        }
    }

    fn storageForAlloc(
        self: *const TaggedInterpreter,
        proc_id: LirProcSpecId,
        stmt_id: CFStmtId,
        frame_id: u32,
        own_arena: u32,
        caller_arena: ?CellStorage,
    ) CellStorage {
        const plan = self.plan orelse return .heap;
        const site = plan.allocSiteOf(proc_id, stmt_id) orelse return .heap;
        return switch (site.decision) {
            .heap => .heap,
            .stack_promote => .{ .stack = .{ .frame_id = frame_id, .stmt = stmt_id } },
            .proc_scoped_arena => .{ .proc_arena = own_arena },
            .loop_iter_arena => |lid| .{ .loop_arena = .{ .frame_id = frame_id, .loop_id = lid } },
            .callee_return_arena_candidate => caller_arena orelse .heap,
        };
    }

    fn stmtCanReach(
        self: *const TaggedInterpreter,
        join_bodies: *const collections.DenseMap(JoinPointId, CFStmtId),
        from: CFStmtId,
        target: CFStmtId,
        /// Statements the path may not pass through (other than as `from`).
        avoid: []const CFStmtId,
    ) Allocator.Error!bool {
        var visited = collections.DenseMap(CFStmtId, void).init(self.allocator);
        defer visited.deinit();
        var stack = std.ArrayList(CFStmtId).empty;
        defer stack.deinit(self.allocator);
        try visited.put(from, {});
        try stack.append(self.allocator, from);

        const Push = struct {
            visited: *collections.DenseMap(CFStmtId, void),
            stack: *std.ArrayList(CFStmtId),
            allocator: Allocator,
            fn add(ctx: *@This(), s: CFStmtId) Allocator.Error!void {
                const gop = try ctx.visited.getOrPut(s);
                if (!gop.found_existing) try ctx.stack.append(ctx.allocator, s);
            }
        };
        var p: Push = .{ .visited = &visited, .stack = &stack, .allocator = self.allocator };
        const BodyClone = @import("body_clone.zig");

        while (stack.pop()) |u| {
            if (u != from and std.mem.indexOfScalar(CFStmtId, avoid, u) != null) continue;
            const st = self.store.getCFStmt(u);
            try BodyClone.forEachFlowSuccessor(self.store, st, &p, Push.add);
            if (st == .jump) {
                if (join_bodies.get(st.jump.target)) |jb| {
                    if (jb == target) return true;
                    try p.add(jb);
                }
            }
            if (u != from and u == target) return true;
        }
        return false;
    }

    fn evalProc(
        self: *TaggedInterpreter,
        proc_id: LirProcSpecId,
        arg_vals: []const Value,
        caller_arena: ?CellStorage,
    ) InterpError!Value {
        const spec = self.store.getProcSpec(proc_id);
        const entry = spec.body.get().?;

        const frame_id = self.next_frame_id;
        self.next_frame_id += 1;
        const own_arena = self.next_region_id;
        self.next_region_id += 1;
        var frame_torn_down = false;
        const entered_with_arena = caller_arena != null;
        const entry_mark = self.arena_stack.items.len;
        const open_base = self.open_regions.items.len;
        try self.open_regions.append(self.allocator, .{ .proc_arena = own_arena });

        var locals = collections.DenseMap(LocalId, Value).init(self.allocator);
        defer locals.deinit();
        const param_span = self.store.getLocalSpan(spec.args);
        var param_heap_mask: u8 = 0;
        for (0..param_span.len) |pi| {
            const av = arg_vals[pi];
            try locals.put(GuardedList.at(param_span, pi), av);
            if (pi < 8 and av == .cell and self.cells.items[av.cell].storage == .heap) {
                param_heap_mask |= @as(u8, 1) << @intCast(pi);
            }
        }

        // Pre-index ALL join bodies in this proc before execution so `stmtCanReach`
        // sees the complete CFG even for joins not yet reached dynamically.
        var join_bodies = collections.DenseMap(JoinPointId, CFStmtId).init(self.allocator);
        defer join_bodies.deinit();
        {
            const BodyClone = @import("body_clone.zig");
            var seen = collections.DenseMap(CFStmtId, void).init(self.allocator);
            defer seen.deinit();
            var st = std.ArrayList(CFStmtId).empty;
            defer st.deinit(self.allocator);
            try seen.put(entry, {});
            try st.append(self.allocator, entry);
            const Ctx = struct {
                seen: *collections.DenseMap(CFStmtId, void),
                st: *std.ArrayList(CFStmtId),
                allocator: Allocator,
                err: ?Allocator.Error = null,
                fn v(c: *@This(), s: CFStmtId) void {
                    if (c.err != null) return;
                    const gop = c.seen.getOrPut(s) catch |e| {
                        c.err = e;
                        return;
                    };
                    if (!gop.found_existing) c.st.append(c.allocator, s) catch |e| {
                        c.err = e;
                    };
                }
            };
            while (st.pop()) |sid| {
                const sptr = self.store.getCFStmtImmediate(sid);
                if (sptr.* == .join) try join_bodies.put(sptr.join.id, sptr.join.body);
                var ctx: Ctx = .{ .seen = &seen, .st = &st, .allocator = self.allocator };
                BodyClone.forEachSuccessor(self.store, sptr, .{ .switch_edges = .arms_only, .join_body = true }, &ctx, Ctx.v);
                if (ctx.err) |e| return e;
            }
        }
        var active_loops = std.ArrayList(JoinPointId).empty;
        defer active_loops.deinit(self.allocator);
        // Arena mark taken when each active loop was entered (parallel to `active_loops`).
        var loop_marks = std.ArrayList(usize).empty;
        defer loop_marks.deinit(self.allocator);
        var reach_memo = std.ArrayList(ReachMemo).empty;
        defer reach_memo.deinit(self.allocator);

        var cur_stmt = entry;
        while (true) {
            self.step_count += 1;
            if (self.step_count > 50_000) return error.StepLimitExceeded;

            // If we stepped onto a `join.body` of an active loop, reset that loop's arena!
            const stmt = self.store.getCFStmt(cur_stmt);
            switch (stmt) {
                .join => |s| {
                    try join_bodies.put(s.id, s.body);
                    cur_stmt = s.remainder;
                },
                .jump => |s| {
                    const dest = join_bodies.get(s.target).?;
                    // Check if jumping back to an active loop (backedge).
                    var found_idx: ?usize = null;
                    for (active_loops.items, 0..) |lid, idx| {
                        if (lid == s.target) {
                            found_idx = idx;
                            break;
                        }
                    }
                    if (found_idx) |idx| {
                        // Backedge to `s.target`: any loops nested inside it are left, and
                        // one reset to its entry mark ends the iteration for all of them.
                        const closed = active_loops.items.len - (idx + 1);
                        self.open_regions.shrinkRetainingCapacity(self.open_regions.items.len - closed);
                        active_loops.shrinkRetainingCapacity(idx + 1);
                        loop_marks.shrinkRetainingCapacity(idx + 1);
                        try self.resetArenaTo(loop_marks.items[idx], .{ .loop_arena = .{ .frame_id = frame_id, .loop_id = s.target } });
                    } else {
                        // Leave any active loop whose header is NO LONGER reachable from
                        // `dest` (true loop exit, never triggered by inner diamonds).
                        try self.closeExitedLoops(&reach_memo, &join_bodies, &active_loops, &loop_marks, dest);
                        // If `dest` heads a loop of its own (it can get back to itself
                        // without going through an enclosing loop's header), enter it.
                        if (!frame_torn_down and try self.stillInsideLoop(&reach_memo, &join_bodies, active_loops.items, active_loops.items.len, dest, dest)) {
                            try active_loops.append(self.allocator, s.target);
                            try loop_marks.append(self.allocator, self.arena_stack.items.len);
                            try self.open_regions.append(self.allocator, .{ .loop_arena = .{ .frame_id = frame_id, .loop_id = s.target } });
                        }
                    }
                    cur_stmt = dest;
                },
                .assign_literal => |s| {
                    const val: u64 = @bitCast(s.value.i64_literal.value);
                    try locals.put(s.target, .{ .u64_val = val });
                    cur_stmt = s.next;
                },
                .assign_ref => |s| {
                    const src_val = locals.get(s.op.source).?;
                    switch (s.op.kind) {
                        .local => try locals.put(s.target, src_val),
                        .field => {
                            try self.assertValueAlive(src_val);
                            const out: Value = if (s.op.index == 0)
                                .{ .cell = src_val.pair.first }
                            else
                                .{ .u64_val = src_val.pair.second };
                            try locals.put(s.target, out);
                        },
                        .discriminant,
                        .tag_payload,
                        .tag_payload_struct,
                        .list_reinterpret,
                        .nominal,
                        => unreachable, // generator only emits .local and .field
                    }
                    cur_stmt = s.next;
                },
                .set_local => |s| {
                    const v = locals.get(s.value).?;
                    if (self.plan != null and s.mode == .initialize_join_param and v == .cell) {
                        const is_heap = self.cells.items[v.cell].storage == .heap;
                        const in_ca = caller_arena != null;
                        var found = false;
                        for (self.join_obs.items) |obs| {
                            if (obs.local == s.target and obs.in_caller_arena == in_ca and obs.param_heap_mask == param_heap_mask) {
                                if (obs.is_heap != is_heap) return error.JoinStorageClassDisagreement;
                                found = true;
                                break;
                            }
                        }
                        if (!found) {
                            try self.join_obs.append(self.allocator, .{
                                .local = s.target,
                                .in_caller_arena = in_ca,
                                .param_heap_mask = param_heap_mask,
                                .is_heap = is_heap,
                            });
                        }
                    }
                    try locals.put(s.target, v);
                    cur_stmt = s.next;
                },
                .assign_struct => |s| {
                    const fields = self.store.getLocalSpan(s.fields);
                    const f0 = locals.get(GuardedList.at(fields, 0)).?;
                    const f1 = locals.get(GuardedList.at(fields, 1)).?;
                    try self.assertValueAlive(f0);
                    try locals.put(s.target, .{ .pair = .{ .first = f0.cell, .second = f1.u64_val } });
                    cur_stmt = s.next;
                },
                .assign_list => |s| {
                    const elems = self.store.getLocalSpan(s.elems);
                    const buf = try self.allocator.alloc(u64, elems.len);
                    for (0..elems.len) |ei| {
                        buf[ei] = locals.get(GuardedList.at(elems, ei)).?.u64_val;
                    }
                    const storage = self.storageForAlloc(proc_id, cur_stmt, frame_id, own_arena, caller_arena);
                    const cid = try self.allocCell(storage, .{ .list_u64 = buf });
                    try locals.put(s.target, .{ .cell = cid });
                    cur_stmt = s.next;
                },
                .assign_low_level => |s| {
                    const args = self.store.getLocalSpan(s.args);
                    if (s.op == .box_box) {
                        const payload = locals.get(GuardedList.at(args, 0)).?;
                        try self.assertValueAlive(payload);
                        const storage = self.storageForAlloc(proc_id, cur_stmt, frame_id, own_arena, caller_arena);
                        const cid = try self.allocCell(storage, .{ .box_val = payload });
                        try locals.put(s.target, .{ .cell = cid });
                    } else if (s.op == .box_unbox) {
                        const bv = locals.get(GuardedList.at(args, 0)).?;
                        const cell = self.cells.items[bv.cell];
                        if (!cell.alive) return error.UseAfterFree;
                        // Consuming `box_unbox` releases its box -> MUST be `.heap`!
                        if (self.plan != null and cell.storage != .heap) {
                            return error.RcOpOnNonHeapMemory;
                        }
                        try locals.put(s.target, cell.payload.box_val);
                    } else if (s.op == .box_unbox_borrowed) {
                        const bv = locals.get(GuardedList.at(args, 0)).?;
                        const cell = self.cells.items[bv.cell];
                        if (!cell.alive) return error.UseAfterFree;
                        // `box_unbox_borrowed` has `retain_result`: if payload is a pointer,
                        // ARC may emit `incref` on the extracted child -> child MUST be `.heap`!
                        if (self.plan != null and cell.payload.box_val == .cell) {
                            const child = self.cells.items[cell.payload.box_val.cell];
                            if (child.storage != .heap) return error.RcOpOnNonHeapMemory;
                        }
                        try locals.put(s.target, cell.payload.box_val);
                    } else if (s.op == .list_len) {
                        const lv = locals.get(GuardedList.at(args, 0)).?;
                        const cell = self.cells.items[lv.cell];
                        if (!cell.alive) return error.UseAfterFree;
                        try locals.put(s.target, .{ .u64_val = cell.payload.list_u64.len });
                    } else if (s.op == .list_get_unsafe) {
                        const lv = locals.get(GuardedList.at(args, 0)).?;
                        const idx = locals.get(GuardedList.at(args, 1)).?.u64_val;
                        const cell = self.cells.items[lv.cell];
                        if (!cell.alive) return error.UseAfterFree;
                        try locals.put(s.target, .{ .u64_val = cell.payload.list_u64[idx] });
                    } else if (s.op == .list_set) {
                        const lv = locals.get(GuardedList.at(args, 0)).?;
                        const idx = locals.get(GuardedList.at(args, 1)).?.u64_val;
                        const val = locals.get(GuardedList.at(args, 2)).?.u64_val;
                        const cell = self.cells.items[lv.cell];
                        if (!cell.alive) return error.UseAfterFree;
                        // `list_set` inspects refcount / may realloc or dealloc -> MUST be `.heap`!
                        if (self.plan != null and cell.storage != .heap) {
                            return error.RcOpOnNonHeapMemory;
                        }
                        const copy = try self.allocator.dupe(u64, cell.payload.list_u64);
                        copy[idx] = val;
                        const new_cid = try self.allocCell(.heap, .{ .list_u64 = copy });
                        try locals.put(s.target, .{ .cell = new_cid });
                    } else if (s.op == .ptr_alloca) {
                        const slot_id: u32 = @intCast(self.ptr_slots.items.len);
                        try self.ptr_slots.append(self.allocator, .uninit);
                        try locals.put(s.target, .{ .ptr_slot = slot_id });
                    } else if (s.op == .ptr_store) {
                        const p = locals.get(GuardedList.at(args, 0)).?;
                        const val = locals.get(GuardedList.at(args, 1)).?;
                        try self.assertValueAlive(val);
                        // `ptr_store` escapes into arbitrary pointer storage -> MUST be `.heap`!
                        if (self.plan != null and val == .cell and self.cells.items[val.cell].storage != .heap) {
                            return error.EscapedNonHeapValueViaPtrStore;
                        }
                        self.ptr_slots.items[p.ptr_slot] = val;
                        try locals.put(s.target, .zst);
                    } else if (s.op == .ptr_load) {
                        const p = locals.get(GuardedList.at(args, 0)).?;
                        const loaded = self.ptr_slots.items[p.ptr_slot];
                        try self.assertValueAlive(loaded);
                        try locals.put(s.target, loaded);
                    } else if (s.op == .num_int_add_wrap) {
                        const a = locals.get(GuardedList.at(args, 0)).?.u64_val;
                        const b = locals.get(GuardedList.at(args, 1)).?.u64_val;
                        try locals.put(s.target, .{ .u64_val = a +% b });
                    } else if (s.op == .num_int_sub_wrap) {
                        const a = locals.get(GuardedList.at(args, 0)).?.u64_val;
                        const b = locals.get(GuardedList.at(args, 1)).?.u64_val;
                        try locals.put(s.target, .{ .u64_val = a -% b });
                    } else {
                        unreachable; // generator emits only the above ops
                    }
                    cur_stmt = s.next;
                },
                .assign_call => |s| {
                    const args = self.store.getLocalSpan(s.args);
                    var arg_vals_buf: [3]Value = undefined;
                    for (0..args.len) |ai| {
                        arg_vals_buf[ai] = locals.get(GuardedList.at(args, ai)).?;
                        try self.assertValueAlive(arg_vals_buf[ai]);
                    }

                    // If frame-replacing tail call, tear down caller's frame & arena BEFORE entering callee!
                    if (s.extra != .none) {
                        if (self.store.stmtRow(s.extra).frame_call != .ordinary) {
                            active_loops.clearRetainingCapacity();
                            loop_marks.clearRetainingCapacity();
                            try self.teardownFrame(frame_id, entry_mark, open_base, entered_with_arena);
                            frame_torn_down = true;
                        }
                    }

                    var passed_arena: ?CellStorage = null;
                    if (self.plan) |plan| {
                        if (plan.callerArenaCallOf(proc_id, cur_stmt)) |cac| {
                            passed_arena = switch (cac.region) {
                                .proc_scope => .{ .proc_arena = own_arena },
                                .loop_iter => |lid| .{ .loop_arena = .{ .frame_id = frame_id, .loop_id = lid } },
                                .caller_arena => caller_arena,
                            };
                        }
                    }

                    const res = try self.evalProc(s.proc, arg_vals_buf[0..args.len], passed_arena);
                    try self.assertValueAlive(res);
                    if (passed_arena) |expected_region| {
                        try self.assertValueInRegion(res, expected_region);
                    }
                    try locals.put(s.target, res);
                    cur_stmt = s.next;
                },
                .switch_stmt => |s| {
                    const cv = locals.get(s.cond).?.u64_val;
                    const branches = self.store.getCFSwitchBranches(s.branches);
                    var next_branch = s.default_branch;
                    for (0..branches.len) |bi| {
                        const br = GuardedList.at(branches, bi);
                        if (br.value == cv) {
                            next_branch = br.body;
                            break;
                        }
                    }
                    // A switch arm can leave a loop without a jump (for example straight
                    // to a `ret`): the loop's iteration arena is released on that edge.
                    try self.closeExitedLoops(&reach_memo, &join_bodies, &active_loops, &loop_marks, next_branch);
                    cur_stmt = next_branch;
                },
                .ret => |s| {
                    const ret_val = locals.get(s.value).?;
                    if (!frame_torn_down) {
                        active_loops.clearRetainingCapacity();
                        loop_marks.clearRetainingCapacity();
                        try self.teardownFrame(frame_id, entry_mark, open_base, entered_with_arena);
                    }
                    // Returned value (and any nested pointers) MUST still be alive after own frame/arena reset!
                    try self.assertValueAlive(ret_val);
                    return ret_val;
                },
                .init_uninitialized,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_tag,
                .store_struct,
                .store_tag,
                .debug,
                .expect,
                .expect_err,
                .dyn,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .arena_enter,
                .arena_exit,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .crash,
                => unreachable, // generator emits only the above statements
            }
        }
    }
};

test "escape_arena compositional fuzzer + tagged-pointer interpreter oracle (500 seeds)" {
    const allocator = std.testing.allocator;
    var prng = std.Random.DefaultPrng.init(0xBEA7_C0DE_2026_1202);
    const rand = prng.random();

    var stat_stack: usize = 0;
    var stat_proc_arena: usize = 0;
    var stat_loop_arena: usize = 0;
    var stat_callee_ret: usize = 0;
    var stat_heap: usize = 0;
    var stat_caller_calls: usize = 0;

    for (0..500) |_| {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const types = try TypeTable.init(&layouts);

        var store = LirStore.init(allocator);
        defer store.deinit();

        var gen: CompositionalGen = .{
            .allocator = allocator,
            .rand = rand,
            .store = &store,
            .types = types,
        };
        try gen.generateProgram();

        var plan = try EscapeArena.analyze(allocator, &store, &layouts);
        defer plan.deinit();

        // 1. Independent structural certifier MUST accept every analyzed plan!
        try EscapeArena.verifyPlan(allocator, &store, &layouts, &plan);

        // Track decision coverage across the fuzz sweep.
        for (plan.alloc_sites) |site| {
            switch (site.decision) {
                .stack_promote => stat_stack += 1,
                .proc_scoped_arena => stat_proc_arena += 1,
                .loop_iter_arena => stat_loop_arena += 1,
                .callee_return_arena_candidate => stat_callee_ret += 1,
                .heap => stat_heap += 1,
            }
        }
        stat_caller_calls += plan.caller_arena_calls.len;

        // 2. Reference all-heap execution:
        var ref_interp = TaggedInterpreter.init(allocator, &store, null);
        defer ref_interp.deinit();
        const ref_val = try ref_interp.evalProc(gen.procs[0].id, &.{}, null);

        // 3. Plan-obeying tagged-pointer execution (enforcing stack/arena/loop-reset/no-UAF/no-RC/no-leak!):
        var plan_interp = TaggedInterpreter.init(allocator, &store, &plan);
        defer plan_interp.deinit();
        const plan_val = try plan_interp.evalProc(gen.procs[0].id, &.{}, null);

        // 4. Exact semantic equivalence:
        try std.testing.expectEqual(ref_val.u64_val, plan_val.u64_val);
    }

    // Ensure the compositional fuzzer genuinely exercised EVERY storage class & rejection path!
    try std.testing.expect(stat_stack > 50);
    try std.testing.expect(stat_proc_arena > 50);
    try std.testing.expect(stat_loop_arena > 50);
    try std.testing.expect(stat_callee_ret > 20);
    try std.testing.expect(stat_heap > 50);
    try std.testing.expect(stat_caller_calls > 10);
}

// Nested-loop regression tests.
//
// The random generator above only ever allocates a loop-carried value immediately
// before the back jump, so it never produces an allocation that is still referenced
// when its own site runs again. These fixed programs do.

const NestedLoopShape = enum {
    /// `cur = box(j)`; the iteration reads the PREVIOUS iteration's box through the
    /// inner join parameter `prev`, then sets `prev = cur`. Result (0 + 3 + 2) * 2 = 10.
    box_carried_across_inner_backedge,
    /// `cur = box(j)`; the iteration reads only its own box. Result (3 + 2 + 1) * 2 = 12.
    box_local_to_inner_iteration,
    /// `cur = [j]`; the iteration reads only its own list's length. Result 3 * 2 = 6.
    list_local_to_inner_iteration,
};

const NestedLoopTestError = InterpError || EscapeArena.VerifyError || error{
    TestExpectedEqual,
    TestExpectedError,
    TestUnexpectedError,
    TestUnexpectedResult,
};

/// Build a doubly nested counting loop and check the plan for the allocation made in
/// the inner loop. The outer loop (join `outer_raw`) runs twice; the inner loop (join
/// `inner_raw`) runs with j = 3, 2, 1. Which join has the lower id must not matter.
fn checkNestedLoop(outer_raw: u32, inner_raw: u32, shape: NestedLoopShape) NestedLoopTestError!void {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const types = try TypeTable.init(&layouts);
    var store = LirStore.init(allocator);
    defer store.deinit();
    var prng = std.Random.DefaultPrng.init(1);
    var g: CompositionalGen = .{ .allocator = allocator, .rand = prng.random(), .store = &store, .types = types };

    const p = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .ret_layout = types.layoutOf(.u64),
    }, base.SourceLoc.none);

    const one = try g.newLocal(.u64);
    const two = try g.newLocal(.u64);
    const three = try g.newLocal(.u64);
    const zero = try g.newLocal(.u64);
    const outer_count = try g.newLocal(.u64);
    const outer_next = try g.newLocal(.u64);
    const j = try g.newLocal(.u64);
    const j_next = try g.newLocal(.u64);
    const acc = try g.newLocal(.u64);
    const acc_next = try g.newLocal(.u64);
    const acc_outer = try g.newLocal(.u64);
    const x = try g.newLocal(.u64);
    const b0 = try g.newLocal(.box_u64);
    const prev = try g.newLocal(.box_u64);
    const cur_box = try g.newLocal(.box_u64);
    const cur_list = try g.newLocal(.list_u64);
    const j_out: JoinPointId = @fromBackingInt(outer_raw);
    const j_in: JoinPointId = @fromBackingInt(inner_raw);

    // Leaving the inner loop: return after the second outer pass, else jump to the outer loop.
    const s_ret = try g.addStmt(.{ .ret = .{ .value = acc_next } });
    const s_jmp_out = try g.addStmt(.{ .jump = .{ .target = j_out } });
    const s_set_acc_outer = try g.addStmt(.{ .set_local = .{ .target = acc_outer, .value = acc_next, .mode = .initialize_join_param, .next = s_jmp_out } });
    const s_set_outer_count = try g.addStmt(.{ .set_local = .{ .target = outer_count, .value = outer_next, .mode = .initialize_join_param, .next = s_set_acc_outer } });
    const br_out = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_ret }});
    const s_sw_out = try g.addStmt(.{ .switch_stmt = .{ .cond = outer_next, .branches = br_out, .default_branch = s_set_outer_count } });
    const s_outer_next = try g.addStmt(.{ .assign_low_level = .{ .target = outer_next, .op = .num_int_sub_wrap, .rc_effect = try g.rcRow(.num_int_sub_wrap), .args = try store.addLocalSpan(&.{ outer_count, one }), .next = s_sw_out } });

    // Inner backedge.
    const s_jmp_in = try g.addStmt(.{ .jump = .{ .target = j_in } });
    const s_set_acc = try g.addStmt(.{ .set_local = .{ .target = acc, .value = acc_next, .mode = .initialize_join_param, .next = s_jmp_in } });
    const s_set_j = try g.addStmt(.{ .set_local = .{ .target = j, .value = j_next, .mode = .initialize_join_param, .next = s_set_acc } });
    const carried: LocalId = if (shape == .box_carried_across_inner_backedge) cur_box else b0;
    const s_set_prev = try g.addStmt(.{ .set_local = .{ .target = prev, .value = carried, .mode = .initialize_join_param, .next = s_set_j } });
    const br_in = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_outer_next }});
    const s_sw_in = try g.addStmt(.{ .switch_stmt = .{ .cond = j_next, .branches = br_in, .default_branch = s_set_prev } });
    const s_j_next = try g.addStmt(.{ .assign_low_level = .{ .target = j_next, .op = .num_int_sub_wrap, .rc_effect = try g.rcRow(.num_int_sub_wrap), .args = try store.addLocalSpan(&.{ j, one }), .next = s_sw_in } });
    const s_acc_next = try g.addStmt(.{ .assign_low_level = .{ .target = acc_next, .op = .num_int_add_wrap, .rc_effect = try g.rcRow(.num_int_add_wrap), .args = try store.addLocalSpan(&.{ acc, x }), .next = s_j_next } });

    // Inner body head: the allocation under test, then the read that feeds `acc`.
    const s_x = switch (shape) {
        .box_carried_across_inner_backedge => try g.addStmt(.{ .assign_low_level = .{ .target = x, .op = .box_unbox_borrowed, .rc_effect = try g.rcRow(.box_unbox_borrowed), .args = try store.addLocalSpan(&.{prev}), .next = s_acc_next } }),
        .box_local_to_inner_iteration => try g.addStmt(.{ .assign_low_level = .{ .target = x, .op = .box_unbox_borrowed, .rc_effect = try g.rcRow(.box_unbox_borrowed), .args = try store.addLocalSpan(&.{cur_box}), .next = s_acc_next } }),
        .list_local_to_inner_iteration => try g.addStmt(.{ .assign_low_level = .{ .target = x, .op = .list_len, .rc_effect = try g.rcRow(.list_len), .args = try store.addLocalSpan(&.{cur_list}), .next = s_acc_next } }),
    };
    const s_cur = switch (shape) {
        .box_carried_across_inner_backedge, .box_local_to_inner_iteration => try g.addStmt(.{ .assign_low_level = .{ .target = cur_box, .op = .box_box, .rc_effect = try g.rcRow(.box_box), .args = try store.addLocalSpan(&.{j}), .next = s_x } }),
        .list_local_to_inner_iteration => try g.addStmt(.{ .assign_list = .{ .target = cur_list, .elems = try store.addLocalSpan(&.{j}), .next = s_x } }),
    };

    // Outer body: b0 = box(0), then enter the inner loop.
    const s_enter_in = try g.addStmt(.{ .jump = .{ .target = j_in } });
    const s_init_acc = try g.addStmt(.{ .set_local = .{ .target = acc, .value = acc_outer, .mode = .initialize_join_param, .next = s_enter_in } });
    const s_init_j = try g.addStmt(.{ .set_local = .{ .target = j, .value = three, .mode = .initialize_join_param, .next = s_init_acc } });
    const s_init_prev = try g.addStmt(.{ .set_local = .{ .target = prev, .value = b0, .mode = .initialize_join_param, .next = s_init_j } });
    const s_join_in = try g.addStmt(.{ .join = .{ .id = j_in, .params = try store.addLocalSpan(&.{ prev, j, acc }), .body = s_cur, .remainder = s_init_prev } });
    const s_b0 = try g.addStmt(.{ .assign_low_level = .{ .target = b0, .op = .box_box, .rc_effect = try g.rcRow(.box_box), .args = try store.addLocalSpan(&.{zero}), .next = s_join_in } });

    // Procedure entry.
    const s_enter_out = try g.addStmt(.{ .jump = .{ .target = j_out } });
    const s_entry_acc = try g.addStmt(.{ .set_local = .{ .target = acc_outer, .value = zero, .mode = .initialize_join_param, .next = s_enter_out } });
    const s_entry_count = try g.addStmt(.{ .set_local = .{ .target = outer_count, .value = two, .mode = .initialize_join_param, .next = s_entry_acc } });
    const s_zero = try g.addStmt(.{ .assign_literal = .{ .target = zero, .value = CompositionalGen.u64Lit(0), .next = s_entry_count } });
    const s_three = try g.addStmt(.{ .assign_literal = .{ .target = three, .value = CompositionalGen.u64Lit(3), .next = s_zero } });
    const s_two = try g.addStmt(.{ .assign_literal = .{ .target = two, .value = CompositionalGen.u64Lit(2), .next = s_three } });
    const s_one = try g.addStmt(.{ .assign_literal = .{ .target = one, .value = CompositionalGen.u64Lit(1), .next = s_two } });
    const s_join_out = try g.addStmt(.{ .join = .{ .id = j_out, .params = try store.addLocalSpan(&.{ outer_count, acc_outer }), .body = s_b0, .remainder = s_one } });
    store.setProcSpecBody(p, s_join_out);

    var plan = try EscapeArena.analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try EscapeArena.verifyPlan(allocator, &store, &layouts, &plan);

    const expected_result: u64 = switch (shape) {
        .box_carried_across_inner_backedge => 10,
        .box_local_to_inner_iteration => 12,
        .list_local_to_inner_iteration => 6,
    };
    var ref_interp = TaggedInterpreter.init(allocator, &store, null);
    defer ref_interp.deinit();
    const ref_val = try ref_interp.evalProc(p, &.{}, null);
    try std.testing.expectEqual(expected_result, ref_val.u64_val);

    var plan_interp = TaggedInterpreter.init(allocator, &store, &plan);
    defer plan_interp.deinit();
    const plan_val = try plan_interp.evalProc(p, &.{}, null);
    try std.testing.expectEqual(expected_result, plan_val.u64_val);

    const decision = plan.allocSiteOf(p, s_cur).?.decision;
    switch (shape) {
        .box_carried_across_inner_backedge => {
            // One reused frame slot would make `prev` and `cur` the same box.
            try std.testing.expectEqual(EscapeArena.StorageDecision.heap, decision);

            // The certifier must reject that plan on its own. Promote `b0` as well so the
            // only thing wrong with the plan is the slot reuse across the inner backedge.
            for (plan.alloc_sites) |*site| {
                if (site.stmt == s_cur or site.stmt == s_b0) site.decision = .stack_promote;
            }
            try std.testing.expectError(
                error.PromotedAllocationLoopCarried,
                EscapeArena.verifyPlan(allocator, &store, &layouts, &plan),
            );
        },
        .box_local_to_inner_iteration => {
            try std.testing.expectEqual(EscapeArena.StorageDecision.stack_promote, decision);
        },
        .list_local_to_inner_iteration => {
            // Reset per INNER iteration: tying the arena to the outer loop would let it
            // grow with the inner trip count.
            try std.testing.expectEqual(EscapeArena.StorageDecision{ .loop_iter_arena = j_in }, decision);

            for (plan.alloc_sites) |*site| {
                if (site.stmt == s_cur) site.decision = .{ .loop_iter_arena = j_out };
            }
            try std.testing.expectError(
                error.PromotedAllocationLoopCarried,
                EscapeArena.verifyPlan(allocator, &store, &layouts, &plan),
            );
        },
    }
}

test "escape_arena nested loops: box carried across the inner backedge stays heap" {
    try checkNestedLoop(1, 2, .box_carried_across_inner_backedge);
    try checkNestedLoop(2, 1, .box_carried_across_inner_backedge);
}

test "escape_arena nested loops: box local to one inner iteration is stack_promote" {
    try checkNestedLoop(1, 2, .box_local_to_inner_iteration);
    try checkNestedLoop(2, 1, .box_local_to_inner_iteration);
}

test "escape_arena nested loops: list local to one inner iteration uses the inner loop's arena" {
    try checkNestedLoop(1, 2, .list_local_to_inner_iteration);
    try checkNestedLoop(2, 1, .list_local_to_inner_iteration);
}

// Summary regression test: an unpromoted call result is a heap value.
//
//   rec(n)  = if n == 0 then { base = [n]; ret base }
//             else { r = rec(n - 1); t = list_set(r, 0, n); ret r }
//   main()  = { l = rec(2); ret list_len(l) }
//
// `list_set` needs a counted list, so the inner call must not be given an arena and
// `r` is a heap list. `rec` therefore returns heap memory on that path: its summary
// must say so, and no caller may hand `rec` an arena for its result. The base-case
// list alone would make `rec` look like a procedure that only returns fresh memory.
test "escape_arena summaries: a procedure returning an unpromoted call result returns heap" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const types = try TypeTable.init(&layouts);
    var store = LirStore.init(allocator);
    defer store.deinit();
    var prng = std.Random.DefaultPrng.init(1);
    var g: CompositionalGen = .{ .allocator = allocator, .rand = prng.random(), .store = &store, .types = types };

    const n = try g.newLocal(.u64);
    const rec = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{n}),
        .ret_layout = types.layoutOf(.list_u64),
    }, base.SourceLoc.none);
    const base_list = try g.newLocal(.list_u64);
    const one = try g.newLocal(.u64);
    const m = try g.newLocal(.u64);
    const r = try g.newLocal(.list_u64);
    const zero = try g.newLocal(.u64);
    const t = try g.newLocal(.list_u64);

    const s_ret_base = try g.addStmt(.{ .ret = .{ .value = base_list } });
    const s_base = try g.addStmt(.{ .assign_list = .{ .target = base_list, .elems = try store.addLocalSpan(&.{n}), .next = s_ret_base } });
    const s_ret_r = try g.addStmt(.{ .ret = .{ .value = r } });
    const s_set = try g.addStmt(.{ .assign_low_level = .{ .target = t, .op = .list_set, .rc_effect = try g.rcRow(.list_set), .args = try store.addLocalSpan(&.{ r, zero, n }), .next = s_ret_r } });
    const s_zero = try g.addStmt(.{ .assign_literal = .{ .target = zero, .value = CompositionalGen.u64Lit(0), .next = s_set } });
    const s_inner_call = try g.addStmt(.{ .assign_call = .{ .target = r, .proc = rec, .args = try store.addLocalSpan(&.{m}), .next = s_zero } });
    const s_m = try g.addStmt(.{ .assign_low_level = .{ .target = m, .op = .num_int_sub_wrap, .rc_effect = try g.rcRow(.num_int_sub_wrap), .args = try store.addLocalSpan(&.{ n, one }), .next = s_inner_call } });
    const s_one = try g.addStmt(.{ .assign_literal = .{ .target = one, .value = CompositionalGen.u64Lit(1), .next = s_m } });
    const brs = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_base }});
    const s_sw = try g.addStmt(.{ .switch_stmt = .{ .cond = n, .branches = brs, .default_branch = s_one } });
    store.setProcSpecBody(rec, s_sw);

    const main_proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .ret_layout = types.layoutOf(.u64),
    }, base.SourceLoc.none);
    const two = try g.newLocal(.u64);
    const l = try g.newLocal(.list_u64);
    const len = try g.newLocal(.u64);
    const s_ret_len = try g.addStmt(.{ .ret = .{ .value = len } });
    const s_len = try g.addStmt(.{ .assign_low_level = .{ .target = len, .op = .list_len, .rc_effect = try g.rcRow(.list_len), .args = try store.addLocalSpan(&.{l}), .next = s_ret_len } });
    const s_outer_call = try g.addStmt(.{ .assign_call = .{ .target = l, .proc = rec, .args = try store.addLocalSpan(&.{two}), .next = s_len } });
    const s_two = try g.addStmt(.{ .assign_literal = .{ .target = two, .value = CompositionalGen.u64Lit(2), .next = s_outer_call } });
    store.setProcSpecBody(main_proc, s_two);

    var plan = try EscapeArena.analyze(allocator, &store, &layouts);
    defer plan.deinit();
    try EscapeArena.verifyPlan(allocator, &store, &layouts, &plan);

    const summary = plan.summaryOf(rec);
    try std.testing.expect(summary.return_may_carry_non_param_heap);
    try std.testing.expect(!summary.isCallerArenaCallee());
    // The base-case list returns through a procedure that also returns heap memory,
    // so it cannot be placed in a caller's arena either.
    try std.testing.expectEqual(EscapeArena.StorageDecision.heap, plan.allocSiteOf(rec, s_base).?.decision);
    try std.testing.expect(plan.callerArenaCallOf(rec, s_inner_call) == null);
    try std.testing.expect(plan.callerArenaCallOf(main_proc, s_outer_call) == null);

    var ref_interp = TaggedInterpreter.init(allocator, &store, null);
    defer ref_interp.deinit();
    const ref_val = try ref_interp.evalProc(main_proc, &.{}, null);
    try std.testing.expectEqual(@as(u64, 1), ref_val.u64_val);

    var plan_interp = TaggedInterpreter.init(allocator, &store, &plan);
    defer plan_interp.deinit();
    const plan_val = try plan_interp.evalProc(main_proc, &.{}, null);
    try std.testing.expectEqual(@as(u64, 1), plan_val.u64_val);

    // The certifier must reject the unsound summary on its own.
    plan.summaries[@backingInt(rec)].return_may_carry_non_param_heap = false;
    try std.testing.expectError(
        error.SummaryNotSound,
        EscapeArena.verifyPlan(allocator, &store, &layouts, &plan),
    );
}
