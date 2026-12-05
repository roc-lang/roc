//! Compositional differential fuzzer for Roc's optimizing native compiler backend.
//!
//! Generates small typed Roc LIR constructs (constants, binary ops, bitwise ops,
//! comparisons, local aliases, and conditional `switch_stmt` branches) and composes
//! them randomly to arbitrary bounded depth (never catalog-style scenarios).
//!
//! For every composed program:
//!   1. Evaluates pre-optimization LIR on a reference interpreter oracle.
//!   2. Runs `PureGvnLicm` on the LIR.
//!   3. Compiles + runs `RegAllocCertify` across ALL native ISAs
//!      (`aarch64`, `aarch64_windows`, `x86_64`, `x86_64_windows`, `riscv64`) and asserts byte determinism.
//!   4. Executes the compiled AArch64 machine code LIVE on arm64 hardware and
//!      asserts bit-exact agreement with the reference oracle.

const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const layout_mod = @import("layout");
const dev = @import("../dev/mod.zig");
const MachIR = @import("MachIR.zig");
const EmitPipeline = @import("EmitPipeline.zig");

const LIR = lir.LIR;
const LirStore = lir.LirStore;

/// Small typed AST node composed randomly into typed LIR procedures.
const Expr = union(enum) {
    param: u8, // 0, 1, or 2
    lit: i64,
    bin: struct {
        op: BinOp,
        lhs: *const Expr,
        rhs: *const Expr,
    },
    if_lt: struct {
        a: *const Expr,
        b: *const Expr,
        then_e: *const Expr,
        else_e: *const Expr,
    },
};

const BinOp = enum {
    add_wrap,
    sub_wrap,
    mul_wrap,
    bit_and,
    bit_or,
    bit_xor,
};

fn genExpr(arena: std.mem.Allocator, rng: std.Random, depth: u8) std.mem.Allocator.Error!*const Expr {
    const node = try arena.create(Expr);
    if (depth == 0) {
        if (rng.boolean()) {
            node.* = .{ .param = rng.intRangeLessThan(u8, 0, 3) };
        } else {
            node.* = .{ .lit = rng.intRangeAtMost(i64, 0, 255) };
        }
        return node;
    }

    const choice = rng.intRangeLessThan(u8, 0, 10);
    if (choice < 2) {
        node.* = .{ .param = rng.intRangeLessThan(u8, 0, 3) };
    } else if (choice < 3) {
        node.* = .{ .lit = rng.intRangeAtMost(i64, 0, 255) };
    } else if (choice < 8) {
        const ops = [_]BinOp{ .add_wrap, .sub_wrap, .mul_wrap, .bit_and, .bit_or, .bit_xor };
        const lhs = try genExpr(arena, rng, depth - 1);
        // Occasionally reuse `lhs` as `rhs` or zero to exercise GVN and algebraic folds!
        const rhs = if (rng.intRangeLessThan(u8, 0, 5) == 0)
            lhs
        else
            try genExpr(arena, rng, depth - 1);
        node.* = .{ .bin = .{
            .op = ops[rng.intRangeLessThan(usize, 0, ops.len)],
            .lhs = lhs,
            .rhs = rhs,
        } };
    } else {
        node.* = .{ .if_lt = .{
            .a = try genExpr(arena, rng, depth - 1),
            .b = try genExpr(arena, rng, depth - 1),
            .then_e = try genExpr(arena, rng, depth - 1),
            .else_e = try genExpr(arena, rng, depth - 1),
        } };
    }
    return node;
}

fn evalOracle(expr: *const Expr, params: [3]u64) u64 {
    return switch (expr.*) {
        .param => |idx| params[idx],
        .lit => |v| @bitCast(v),
        .bin => |b| blk: {
            const l = evalOracle(b.lhs, params);
            const r = evalOracle(b.rhs, params);
            break :blk switch (b.op) {
                .add_wrap => l +% r,
                .sub_wrap => l -% r,
                .mul_wrap => l *% r,
                .bit_and => l & r,
                .bit_or => l | r,
                .bit_xor => l ^ r,
            };
        },
        .if_lt => |c| if (evalOracle(c.a, params) < evalOracle(c.b, params))
            evalOracle(c.then_e, params)
        else
            evalOracle(c.else_e, params),
    };
}

/// Lower a composed typed `Expr` directly into Roc `CFStmt` LIR ending at `cont(result_local)`.
fn lowerExprToLir(
    store: *LirStore,
    expr: *const Expr,
    param_locals: [3]LIR.LocalId,
    target: LIR.LocalId,
    next: LIR.CFStmtId,
) std.mem.Allocator.Error!LIR.CFStmtId {
    return switch (expr.*) {
        .param => |idx| try store.addCFStmt(.{ .assign_ref = .{
            .target = target,
            .op = .{ .kind = .local, .source = param_locals[idx] },
            .next = next,
        } }, .test_fixture),
        .lit => |v| try store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i64_literal = .{ .value = v, .layout_idx = .u64 } },
            .next = next,
        } }, .test_fixture),
        .bin => |b| blk: {
            const l_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const r_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const ll_op: lir.LowLevel = switch (b.op) {
                .add_wrap => .num_int_add_wrap,
                .sub_wrap => .num_int_sub_wrap,
                .mul_wrap => .num_int_mul_wrap,
                .bit_and => .num_bitwise_and,
                .bit_or => .num_bitwise_or,
                .bit_xor => .num_bitwise_xor,
            };
            const s_op = try store.addCFStmt(.{ .assign_low_level = .{
                .target = target,
                .op = ll_op,
                .rc_effect = try store.addRcEffect(.none()),
                .args = try store.addLocalSpan(&.{ l_loc, r_loc }),
                .next = next,
            } }, .test_fixture);
            const s_rhs = try lowerExprToLir(store, b.rhs, param_locals, r_loc, s_op);
            break :blk try lowerExprToLir(store, b.lhs, param_locals, l_loc, s_rhs);
        },
        .if_lt => |c| blk: {
            const a_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const b_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const cond_loc = try store.addLocal(.{ .layout_idx = .bool });
            const then_arm = try lowerExprToLir(store, c.then_e, param_locals, target, next);
            const else_arm = try lowerExprToLir(store, c.else_e, param_locals, target, next);
            const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
                .cond = cond_loc,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = then_arm }}),
                .default_branch = else_arm,
            } }, .test_fixture);
            const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
                .target = cond_loc,
                .op = .num_is_lt,
                .rc_effect = try store.addRcEffect(.none()),
                .args = try store.addLocalSpan(&.{ a_loc, b_loc }),
                .next = s_sw,
            } }, .test_fixture);
            const s_b = try lowerExprToLir(store, c.b, param_locals, b_loc, s_cmp);
            break :blk try lowerExprToLir(store, c.a, param_locals, a_loc, s_b);
        },
    };
}

test "compositional typed LIR differential fuzzer across all 4 native ISAs and live AArch64 execution" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    var prng = std.Random.DefaultPrng.init(0x524F43_2026_1122);
    const rng = prng.random();

    const sample_inputs = [_][3]u64{
        .{ 0, 0, 0 },
        .{ 1, 2, 3 },
        .{ 42, 17, 99 },
        .{ 0xFFFF_FFFF, 0x1234_5678, 7 },
        .{ std.math.maxInt(u64), 1, 0x8000_0000_0000_0000 },
    };

    const num_programs = 40;
    for (0..num_programs) |prog_idx| {
        var arena = std.heap.ArenaAllocator.init(allocator);
        defer arena.deinit();

        const expr = try genExpr(arena.allocator(), rng, 3);

        var store = LirStore.init(allocator);
        defer store.deinit();

        const p0 = try store.addLocal(.{ .layout_idx = .u64 });
        const p1 = try store.addLocal(.{ .layout_idx = .u64 });
        const p2 = try store.addLocal(.{ .layout_idx = .u64 });
        const out_loc = try store.addLocal(.{ .layout_idx = .u64 });

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_loc } }, .test_fixture);
        const body = try lowerExprToLir(&store, expr, .{ p0, p1, p2 }, out_loc, s_ret);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(@intCast(1000 + prog_idx)),
            .args = try store.addLocalSpan(&.{ p0, p1, p2 }),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);

        // Run Pure-Alias GVN / algebraic folding pass before codegen!
        _ = try lir.PureGvnLicm.runProc(&store, &layouts, proc, allocator, &.{});

        // Compile + RegAllocCertify across all native ISAs
        for (std.enums.values(MachIR.NativeIsa)) |isa| {
            var c1 = try EmitPipeline.compileLirProc(allocator, isa, &store, &layouts, proc, .c_abi);
            defer c1.deinit();
            var c2 = try EmitPipeline.compileLirProc(allocator, isa, &store, &layouts, proc, .c_abi);
            defer c2.deinit();
            try std.testing.expectEqualSlices(u8, c1.code, c2.code);
        }

        // Execute LIVE on Apple Silicon AArch64 and compare bit-for-bit against oracle!
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProc(allocator, .aarch64, &store, &layouts, proc, .c_abi);
            defer compiled.deinit();

            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            for (sample_inputs) |inp| {
                const expected = evalOracle(expr, inp);
                const actual = f(inp[0], inp[1], inp[2]);
                try std.testing.expectEqual(expected, actual);
            }
        }
    }
}

/// Extended Stage 1 compositional AST covering shifts, bit-counts (`clz`/`ctz`),
/// non-crashing overflow switches (`minus_saturated`), structs (`assign_struct` +
/// `field`), and `f64` round-trips.
const ExtExpr = union(enum) {
    param: u8,
    lit: i64,
    bin: struct {
        op: ExtBinOp,
        lhs: *const ExtExpr,
        rhs: *const ExtExpr,
    },
    unary: struct {
        op: ExtUnaryOp,
        src: *const ExtExpr,
    },
    pair_proj: struct {
        first: *const ExtExpr,
        second: *const ExtExpr,
        pick_second: bool,
    },
};

const ExtBinOp = enum {
    add_wrap,
    sub_sat,
    shl,
    shr,
    bit_xor,
};

const ExtUnaryOp = enum {
    clz,
    ctz,
    bit_not,
    f64_double_trunc,
};

fn genExtExpr(arena: std.mem.Allocator, rng: std.Random, depth: u8) std.mem.Allocator.Error!*const ExtExpr {
    const node = try arena.create(ExtExpr);
    if (depth == 0) {
        if (rng.boolean()) {
            node.* = .{ .param = rng.intRangeLessThan(u8, 0, 3) };
        } else {
            node.* = .{ .lit = rng.intRangeAtMost(i64, 0, 1024) };
        }
        return node;
    }
    const choice = rng.intRangeLessThan(u8, 0, 10);
    if (choice < 2) {
        node.* = .{ .param = rng.intRangeLessThan(u8, 0, 3) };
    } else if (choice < 6) {
        const ops = [_]ExtBinOp{ .add_wrap, .sub_sat, .shl, .shr, .bit_xor };
        node.* = .{ .bin = .{
            .op = ops[rng.intRangeLessThan(usize, 0, ops.len)],
            .lhs = try genExtExpr(arena, rng, depth - 1),
            .rhs = try genExtExpr(arena, rng, depth - 1),
        } };
    } else if (choice < 8) {
        const ops = [_]ExtUnaryOp{ .clz, .ctz, .bit_not, .f64_double_trunc };
        node.* = .{ .unary = .{
            .op = ops[rng.intRangeLessThan(usize, 0, ops.len)],
            .src = try genExtExpr(arena, rng, depth - 1),
        } };
    } else {
        node.* = .{ .pair_proj = .{
            .first = try genExtExpr(arena, rng, depth - 1),
            .second = try genExtExpr(arena, rng, depth - 1),
            .pick_second = rng.boolean(),
        } };
    }
    return node;
}

fn evalExtOracle(expr: *const ExtExpr, params: [3]u64) u64 {
    return switch (expr.*) {
        .param => |idx| params[idx],
        .lit => |v| @bitCast(v),
        .bin => |b| blk: {
            const l = evalExtOracle(b.lhs, params);
            const r = evalExtOracle(b.rhs, params);
            break :blk switch (b.op) {
                .add_wrap => l +% r,
                .sub_sat => l -| r,
                .shl => l << @truncate(r & 63),
                .shr => l >> @truncate(r & 63),
                .bit_xor => l ^ r,
            };
        },
        .unary => |u| blk: {
            const v = evalExtOracle(u.src, params);
            break :blk switch (u.op) {
                .clz => @clz(v),
                .ctz => @ctz(v),
                .bit_not => ~v,
                .f64_double_trunc => blk_f: {
                    const small: u64 = v & 0xFFFF;
                    const f: f64 = @floatFromInt(small);
                    const f2: f64 = f + f;
                    break :blk_f @bitCast(f2);
                },
            };
        },
        .pair_proj => |p| if (p.pick_second) evalExtOracle(p.second, params) else evalExtOracle(p.first, params),
    };
}

fn lowerExtExprToLir(
    store: *LirStore,
    pair_layout: layout_mod.Idx,
    jp_counter: *u32,
    expr: *const ExtExpr,
    param_locals: [3]LIR.LocalId,
    target: LIR.LocalId,
    next: LIR.CFStmtId,
) std.mem.Allocator.Error!LIR.CFStmtId {
    return switch (expr.*) {
        .param => |idx| try store.addCFStmt(.{ .assign_ref = .{
            .target = target,
            .op = .{ .kind = .local, .source = param_locals[idx] },
            .next = next,
        } }, .test_fixture),
        .lit => |v| try store.addCFStmt(.{ .assign_literal = .{
            .target = target,
            .value = .{ .i64_literal = .{ .value = v, .layout_idx = .u64 } },
            .next = next,
        } }, .test_fixture),
        .bin => |b| blk: {
            const l_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const r_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const tail = switch (b.op) {
                .add_wrap, .bit_xor => try store.addCFStmt(.{ .assign_low_level = .{
                    .target = target,
                    .op = if (b.op == .add_wrap) .num_int_add_wrap else .num_bitwise_xor,
                    .rc_effect = try store.addRcEffect(.none()),
                    .args = try store.addLocalSpan(&.{ l_loc, r_loc }),
                    .next = next,
                } }, .test_fixture),
                .shl, .shr => blk_sh: {
                    const mask_loc = try store.addLocal(.{ .layout_idx = .u64 });
                    const masked_r = try store.addLocal(.{ .layout_idx = .u64 });
                    const shift_u8 = try store.addLocal(.{ .layout_idx = .u8 });
                    const s_shift = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = target,
                        .op = if (b.op == .shl) .num_shift_left_by else .num_shift_right_zf_by,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{ l_loc, shift_u8 }),
                        .next = next,
                    } }, .test_fixture);
                    const s_cast = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = shift_u8,
                        .op = .u64_to_u8_wrap,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{masked_r}),
                        .next = s_shift,
                    } }, .test_fixture);
                    const s_and = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = masked_r,
                        .op = .num_bitwise_and,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{ r_loc, mask_loc }),
                        .next = s_cast,
                    } }, .test_fixture);
                    break :blk_sh try store.addCFStmt(.{ .assign_literal = .{
                        .target = mask_loc,
                        .value = .{ .i64_literal = .{ .value = 63, .layout_idx = .u64 } },
                        .next = s_and,
                    } }, .test_fixture);
                },
                .sub_sat => blk_sat: {
                    // Non-crashing overflow switch: `if sub_overflows(l, r) then 0 else l -% r`.
                    const ov = try store.addLocal(.{ .layout_idx = .bool });
                    const zero_v = try store.addLocal(.{ .layout_idx = .u64 });
                    const diff_v = try store.addLocal(.{ .layout_idx = .u64 });
                    const jp: LIR.JoinPointId = @fromBackingInt(@intCast(jp_counter.*));
                    jp_counter.* += 1;
                    const j_zero = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
                    const set_zero = try store.addCFStmt(.{ .set_local = .{ .target = target, .value = zero_v, .mode = .initialize_join_param, .next = j_zero } }, .test_fixture);
                    const s_zero = try store.addCFStmt(.{ .assign_literal = .{ .target = zero_v, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = set_zero } }, .test_fixture);
                    const j_diff = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
                    const set_diff = try store.addCFStmt(.{ .set_local = .{ .target = target, .value = diff_v, .mode = .initialize_join_param, .next = j_diff } }, .test_fixture);
                    const s_diff = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = diff_v,
                        .op = .num_int_sub_wrap,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{ l_loc, r_loc }),
                        .next = set_diff,
                    } }, .test_fixture);
                    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
                        .cond = ov,
                        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_zero }}),
                        .default_branch = s_diff,
                    } }, .test_fixture);
                    const s_ov = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = ov,
                        .op = .num_int_sub_overflows,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{ l_loc, r_loc }),
                        .next = s_sw,
                    } }, .test_fixture);
                    break :blk_sat try store.addCFStmt(.{ .join = .{
                        .id = jp,
                        .params = try store.addLocalSpan(&.{target}),
                        .body = next,
                        .remainder = s_ov,
                    } }, .test_fixture);
                },
            };
            const s_rhs = try lowerExtExprToLir(store, pair_layout, jp_counter, b.rhs, param_locals, r_loc, tail);
            break :blk try lowerExtExprToLir(store, pair_layout, jp_counter, b.lhs, param_locals, l_loc, s_rhs);
        },
        .unary => |u| blk: {
            const src_loc = try store.addLocal(.{ .layout_idx = .u64 });
            const tail = switch (u.op) {
                .clz, .ctz => blk_cnt: {
                    const cnt_u8 = try store.addLocal(.{ .layout_idx = .u8 });
                    const s_cast = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = target,
                        .op = .u8_to_u64,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{cnt_u8}),
                        .next = next,
                    } }, .test_fixture);
                    break :blk_cnt try store.addCFStmt(.{ .assign_low_level = .{
                        .target = cnt_u8,
                        .op = if (u.op == .clz) .num_count_leading_zero_bits else .num_count_trailing_zero_bits,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{src_loc}),
                        .next = s_cast,
                    } }, .test_fixture);
                },
                .bit_not => try store.addCFStmt(.{ .assign_low_level = .{
                    .target = target,
                    .op = .num_bitwise_not,
                    .rc_effect = try store.addRcEffect(.none()),
                    .args = try store.addLocalSpan(&.{src_loc}),
                    .next = next,
                } }, .test_fixture),
                .f64_double_trunc => blk_f: {
                    const mask_loc = try store.addLocal(.{ .layout_idx = .u64 });
                    const small_loc = try store.addLocal(.{ .layout_idx = .u64 });
                    const f_loc = try store.addLocal(.{ .layout_idx = .f64 });
                    const f2_loc = try store.addLocal(.{ .layout_idx = .f64 });
                    const s_f2i = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = target,
                        .op = .f64_to_bits,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{f2_loc}),
                        .next = next,
                    } }, .test_fixture);
                    const s_fadd = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = f2_loc,
                        .op = .num_float_add,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{ f_loc, f_loc }),
                        .next = s_f2i,
                    } }, .test_fixture);
                    const s_i2f = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = f_loc,
                        .op = .u64_to_f64,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{small_loc}),
                        .next = s_fadd,
                    } }, .test_fixture);
                    const s_and = try store.addCFStmt(.{ .assign_low_level = .{
                        .target = small_loc,
                        .op = .num_bitwise_and,
                        .rc_effect = try store.addRcEffect(.none()),
                        .args = try store.addLocalSpan(&.{ src_loc, mask_loc }),
                        .next = s_i2f,
                    } }, .test_fixture);
                    break :blk_f try store.addCFStmt(.{ .assign_literal = .{
                        .target = mask_loc,
                        .value = .{ .i64_literal = .{ .value = 0xFFFF, .layout_idx = .u64 } },
                        .next = s_and,
                    } }, .test_fixture);
                },
            };
            break :blk try lowerExtExprToLir(store, pair_layout, jp_counter, u.src, param_locals, src_loc, tail);
        },
        .pair_proj => |p| blk: {
            const f0 = try store.addLocal(.{ .layout_idx = .u64 });
            const f1 = try store.addLocal(.{ .layout_idx = .u64 });
            const pair_loc = try store.addLocal(.{ .layout_idx = pair_layout });
            const s_proj = try store.addCFStmt(.{ .assign_ref = .{
                .target = target,
                .op = .{ .kind = .field, .source = pair_loc, .index = if (p.pick_second) 1 else 0 },
                .next = next,
            } }, .test_fixture);
            const s_pack = try store.addCFStmt(.{ .assign_struct = .{
                .target = pair_loc,
                .fields = try store.addLocalSpan(&.{ f0, f1 }),
                .next = s_proj,
            } }, .test_fixture);
            const s_f1 = try lowerExtExprToLir(store, pair_layout, jp_counter, p.second, param_locals, f1, s_pack);
            break :blk try lowerExtExprToLir(store, pair_layout, jp_counter, p.first, param_locals, f0, s_f1);
        },
    };
}

test "compositional Stage 1 LIR fuzzer (floats, clz/ctz, shifts, sub_sat, structs) on AArch64 and x86-64" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    const pair_layout = try layouts.putCaptureStruct(&.{ .u64, .u64 });

    var prng = std.Random.DefaultPrng.init(0x524F43_2026_1130);
    const rng = prng.random();

    const sample_inputs = [_][3]u64{
        .{ 0, 0, 0 },
        .{ 1, 2, 3 },
        .{ 42, 17, 99 },
        .{ 0xFFFF_FFFF, 0x1234_5678, 7 },
        .{ std.math.maxInt(u64), 1, 0x8000_0000_0000_0000 },
    };

    const isas = [_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows };
    const num_programs = 40;
    for (0..num_programs) |prog_idx| {
        var arena = std.heap.ArenaAllocator.init(allocator);
        defer arena.deinit();

        const expr = try genExtExpr(arena.allocator(), rng, 3);

        var store = LirStore.init(allocator);
        defer store.deinit();

        const p0 = try store.addLocal(.{ .layout_idx = .u64 });
        const p1 = try store.addLocal(.{ .layout_idx = .u64 });
        const p2 = try store.addLocal(.{ .layout_idx = .u64 });
        const out_loc = try store.addLocal(.{ .layout_idx = .u64 });

        var jp_counter: u32 = 1;
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_loc } }, .test_fixture);
        const body = try lowerExtExprToLir(&store, pair_layout, &jp_counter, expr, .{ p0, p1, p2 }, out_loc, s_ret);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(@intCast(2000 + prog_idx)),
            .args = try store.addLocalSpan(&.{ p0, p1, p2 }),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);

        _ = try lir.PureGvnLicm.runProc(&store, &layouts, proc, allocator, &.{});

        for (isas) |isa| {
            var c1 = try EmitPipeline.compileLirProc(allocator, isa, &store, &layouts, proc, .c_abi);
            defer c1.deinit();
            var c2 = try EmitPipeline.compileLirProc(allocator, isa, &store, &layouts, proc, .c_abi);
            defer c2.deinit();
            try std.testing.expectEqualSlices(u8, c1.code, c2.code);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProc(allocator, .aarch64, &store, &layouts, proc, .c_abi);
            defer compiled.deinit();
            try std.testing.expectEqual(@as(usize, 0), compiled.builtin_call_patches.len);

            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            for (sample_inputs) |inp| {
                const expected = evalExtOracle(expr, inp);
                const actual = f(inp[0], inp[1], inp[2]);
                try std.testing.expectEqual(expected, actual);
            }
        }
    }
}
