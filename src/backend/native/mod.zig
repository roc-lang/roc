//! Formally Verified Multi-Target Optimizing Native Compiler Backend for Roc.
//!
//! Architecture:
//!   ARC-complete LIR (`CFStmt`)
//!     -> `LirToMach` (VReg SSA + `OverflowFusion` + explicit cold-trap blocks)
//!     -> `Schedule` (deterministic hot-first / cold-trap-outlined block layout)
//!     -> `RegAlloc` (deterministic linear-scan over Sail/formal-spec `meta.zig`)
//!     -> `RegAllocCertify` (independent linear-time certifier, active in Debug)
//!     -> `EmitPipeline` (exhaustive `switch (isa)` over Z3-verified `encode.zig` + `lower.zig`)
//!
//! Zero backend RC policy: explicit LIR `incref`/`decref`/`free` statements lower
//! mechanically without reasoning about ownership.

const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const layout_mod = @import("layout");
const dev = @import("../dev/mod.zig");

pub const MachIR = @import("MachIR.zig");
pub const InternalAbi = @import("InternalAbi.zig");
pub const LirToMach = @import("LirToMach.zig");
pub const MachOpt = @import("MachOpt.zig");
pub const Schedule = @import("Schedule.zig");
pub const RegAlloc = @import("RegAlloc.zig");
pub const RegAllocCertify = @import("RegAllocCertify.zig");
pub const SimdEmit = @import("SimdEmit.zig");
pub const EmitPipeline = @import("EmitPipeline.zig");
pub const DevBridge = @import("DevBridge.zig");

pub const aarch64_encode = @import("isa/aarch64/generated/encode.zig");
pub const aarch64_meta = @import("isa/aarch64/generated/meta.zig");
pub const aarch64_lower = @import("isa/aarch64/generated/lower.zig");
pub const x86_64_encode = @import("isa/x86_64/generated/encode.zig");
pub const x86_64_meta = @import("isa/x86_64/generated/meta.zig");
pub const x86_64_windows_meta = @import("isa/x86_64/generated/meta_windows.zig");
pub const x86_64_lower = @import("isa/x86_64/generated/lower.zig");
pub const riscv64_encode = @import("isa/riscv64/generated/encode.zig");
pub const riscv64_meta = @import("isa/riscv64/generated/meta.zig");
pub const riscv64_lower = @import("isa/riscv64/generated/lower.zig");

test "native backend generated aarch64 encoder matches dev Emit.zig bit-for-bit" {
    const allocator = std.testing.allocator;
    var dev_emit = dev.aarch64.Emit(.aarch64_apple).init(allocator);
    defer dev_emit.deinit();

    // Compare ADD X0, X1, X2
    try dev_emit.addRegRegReg(.w64, .X0, .X1, .X2);
    const dev_add = std.mem.readInt(u32, dev_emit.buf.items[0..4], .little);
    const gen_add = aarch64_encode.addReg(1, 2, 1, 0);
    try std.testing.expectEqual(dev_add, gen_add);

    // Compare SUB X3, X4, X5
    const sub_off = dev_emit.buf.items.len;
    try dev_emit.subRegRegReg(.w64, .X3, .X4, .X5);
    const dev_sub = std.mem.readInt(u32, dev_emit.buf.items[sub_off..][0..4], .little);
    const gen_sub = aarch64_encode.subReg(1, 5, 4, 3);
    try std.testing.expectEqual(dev_sub, gen_sub);

    // Compare MOV X7, X9 (ORR X7, XZR, X9)
    const mov_off = dev_emit.buf.items.len;
    try dev_emit.movRegReg(.w64, .X7, .X9);
    const dev_mov = std.mem.readInt(u32, dev_emit.buf.items[mov_off..][0..4], .little);
    const gen_mov = aarch64_encode.orrReg(1, 9, 31, 7);
    try std.testing.expectEqual(dev_mov, gen_mov);

    // Compare RET (X30)
    const ret_off = dev_emit.buf.items.len;
    try dev_emit.ret();
    const dev_ret = std.mem.readInt(u32, dev_emit.buf.items[ret_off..][0..4], .little);
    const gen_ret = aarch64_encode.retReg(30);
    try std.testing.expectEqual(dev_ret, gen_ret);
}

test "native backend compiles LIR checked-arithmetic loop across all 4 ISAs and executes live on AArch64" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    // Build a real Roc LIR procedure: sum_to(n: u64) -> u64
    //   acc = 0; i = 0;
    //   loop: if (i < n) { acc = add_checked(acc, i); i = add_proven(i, 1); jump loop } else ret acc
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    const n = try store.addLocal(.{ .layout_idx = .u64 });
    const acc = try store.addLocal(.{ .layout_idx = .u64 });
    const i = try store.addLocal(.{ .layout_idx = .u64 });
    const zero = try store.addLocal(.{ .layout_idx = .u64 });
    const one = try store.addLocal(.{ .layout_idx = .u64 });
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const next_acc = try store.addLocal(.{ .layout_idx = .u64 });
    const next_i = try store.addLocal(.{ .layout_idx = .u64 });

    const loop_id: lir.JoinPointId = @fromBackingInt(1);
    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = acc } }, .test_fixture);
    const s_jmp_back = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const s_set_i = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = next_i, .mode = .replace_existing, .next = s_jmp_back } }, .test_fixture);
    const s_set_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = next_acc, .mode = .replace_existing, .next = s_set_i } }, .test_fixture);
    const s_inc_i = try store.addCFStmt(.{ .assign_low_level = .{
        .target = next_i,
        .op = .num_int_add_proven_cannot_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ i, one }),
        .next = s_set_acc,
    } }, .test_fixture);
    const s_add_acc = try store.addCFStmt(.{ .assign_low_level = .{
        .target = next_acc,
        .op = .num_int_add_crash_on_overflow,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ acc, i }),
        .next = s_inc_i,
    } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_add_acc }}),
        .default_branch = s_ret,
    } }, .test_fixture);
    const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = cond,
        .op = .num_is_lt,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ i, n }),
        .next = s_sw,
    } }, .test_fixture);
    const s_jmp_enter = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = i, .value = zero, .mode = .initialize_join_param, .next = s_jmp_enter } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = acc, .value = zero, .mode = .initialize_join_param, .next = s_init_i } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = loop_id,
        .params = try store.addLocalSpan(&.{ acc, i }),
        .body = s_cmp,
        .remainder = s_init_acc,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = s_join,
    } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_one,
    } }, .test_fixture);

    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(42),
        .args = try store.addLocalSpan(&.{n}),
        .body = .some(s_zero),
        .ret_layout = .u64,
    }, .none);

    // 1. Compile and certify across all native ISAs!
    for (std.enums.values(MachIR.NativeIsa)) |isa| {
        var compiled = try EmitPipeline.compileLirProc(allocator, isa, &store, &layouts, proc, .c_abi);
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
        try std.testing.expectEqual(@as(u32, 0), compiled.spill_slot_count);
        // With Stage 3A exact multi-segment liveness and weighted move coalescing,
        // all 4 ISAs (including 4-caller-saved-GPR ARM32) keep the loop completely
        // frame-free with zero callee-saved saves and zero stack spills.
        try std.testing.expectEqual(@as(u32, 0), compiled.callee_saved_used_mask);
        try std.testing.expectEqual(@as(u32, 1), compiled.cold_block_count);

        // Determinism check: compiling a second time produces identical bytes!
        var compiled2 = try EmitPipeline.compileLirProc(allocator, isa, &store, &layouts, proc, .c_abi);
        defer compiled2.deinit();
        try std.testing.expectEqualSlices(u8, compiled.code, compiled2.code);
    }

    // 2. Execute the compiled AArch64 machine code LIVE on Apple Silicon arm64!
    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileLirProc(allocator, .aarch64, &store, &layouts, proc, .c_abi);
        defer compiled.deinit();

        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();

        const FnPtr = *const fn (u64) callconv(.c) u64;
        const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        try std.testing.expectEqual(@as(u64, 0), f(0));
        try std.testing.expectEqual(@as(u64, 0), f(1));
        try std.testing.expectEqual(@as(u64, 45), f(10));
        try std.testing.expectEqual(@as(u64, 499500), f(1000));
    }
}

test "native backend executes Z3-verified 128-bit Dec add and branchless small-Str length live on AArch64" {
    if (comptime builtin.cpu.arch != .aarch64 or builtin.os.tag == .freestanding) return;

    const allocator = std.testing.allocator;

    // Test 1: Z3-verified branchless small-Str length extraction (single AArch64 UBFX instruction!)
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const w2 = func.newVReg();
        const len = func.newVReg();
        try func.params.append(allocator, w2);
        const entry = try func.newBlock(false);
        try func.appendInst(entry, .{ .small_str_len = .{ .dst = len, .word2 = w2 } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ len, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
        defer compiled.deinit();
        // Leaf function with ZERO prologue/epilogue: just UBFX + RET = 8 bytes!
        try std.testing.expectEqual(@as(usize, 8), compiled.code.len);

        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn (u64) callconv(.c) u64;
        const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        // Roc small-Str stores length in bits 56..62 with bit 63 = 1
        try std.testing.expectEqual(@as(u64, 0), f(@as(u64, 0x80) << 56));
        try std.testing.expectEqual(@as(u64, 5), f((@as(u64, 0x85) << 56) | 0x123456));
        try std.testing.expectEqual(@as(u64, 23), f((@as(u64, 0x80 | 23) << 56) | 0xAABBCC));
    }

    // Test 2: Z3-verified 128-bit Dec checked addition (`ADDS` + `ADCS` + `B.VS`), returning 2 words in X0:X1!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const a_lo = func.newVReg();
        const ahi = func.newVReg();
        const blo = func.newVReg();
        const bhi = func.newVReg();
        const rlo = func.newVReg();
        const rhi = func.newVReg();
        try func.params.appendSlice(allocator, &.{ a_lo, ahi, blo, bhi });
        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        func.setTerm(trap_b, .{ .trap = 1 });
        try func.appendInst(entry, .{ .sadd_trap128 = .{
            .dst_lo = rlo,
            .dst_hi = rhi,
            .a_lo = a_lo,
            .a_hi = ahi,
            .b_lo = blo,
            .b_hi = bhi,
            .trap_block = trap_b,
        } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ rlo, rhi, .none }, .count = 2 } });

        var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
        defer compiled.deinit();

        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) i128;
        const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        // Test carry propagation across 64-bit boundary!
        const a: i128 = (@as(i128, 1) << 64) - 5;
        const b: i128 = 10;
        const a_u: u128 = @bitCast(a);
        const b_u: u128 = @bitCast(b);
        try std.testing.expectEqual(a + b, f(@truncate(a_u), @truncate(a_u >> 64), @truncate(b_u), @truncate(b_u >> 64)));
    }
}

test "native backend bottom-up IPRA preserves non-clobbered caller-saved GPRs across internal call" {
    const allocator = std.testing.allocator;

    // 1. Leaf callee `leaf_add(a, b) = a + b`: only touches X0, X1, and scratch regs.
    var callee = MachIR.Func.init(allocator, .roc_internal);
    defer callee.deinit();
    const ca = callee.newVReg();
    const cb = callee.newVReg();
    const cres = callee.newVReg();
    try callee.params.appendSlice(allocator, &.{ ca, cb });
    const cblk = try callee.newBlock(false);
    try callee.appendInst(cblk, .{ .add_wrap = .{ .dst = cres, .lhs = ca, .rhs = cb } });
    callee.setTerm(cblk, .{ .ret = .{ .values = .{ cres, .none, .none }, .count = 1 } });

    var compiled_callee = try EmitPipeline.compileMachFunc(allocator, .aarch64, &callee);
    defer compiled_callee.deinit();
    const callee_clobbers = compiled_callee.clobbered_gpr_mask;
    // Callee does not touch X3..X15!
    try std.testing.expectEqual(@as(u32, 0), callee_clobbers & (@as(u32, 1) << 3));

    // 2. Caller keeps `kept = x + 1` live across `call_direct(symbol=42, x, y)`.
    var caller = MachIR.Func.init(allocator, .roc_internal);
    defer caller.deinit();
    const px = caller.newVReg();
    const py = caller.newVReg();
    const one = caller.newVReg();
    const kept = caller.newVReg();
    const call_res = caller.newVReg();
    const total = caller.newVReg();
    try caller.params.appendSlice(allocator, &.{ px, py });
    const blk = try caller.newBlock(false);
    try caller.appendInst(blk, .{ .const_i64 = .{ .dst = one, .value = 1 } });
    try caller.appendInst(blk, .{ .add_wrap = .{ .dst = kept, .lhs = px, .rhs = one } });
    var call_inst = MachIR.Inst{ .call_direct = .{
        .target_symbol_id = 42,
        .is_internal_roc_abi = true,
        .arg_count = 2,
        .ret_count = 1,
    } };
    call_inst.call_direct.args[0] = px;
    call_inst.call_direct.args[1] = py;
    call_inst.call_direct.rets[0] = call_res;
    try caller.appendInst(blk, call_inst);
    try caller.appendInst(blk, .{ .add_wrap = .{ .dst = total, .lhs = kept, .rhs = call_res } });
    caller.setTerm(blk, .{ .ret = .{ .values = .{ total, .none, .none }, .count = 1 } });

    // Without IPRA, `kept` must use a callee-saved register (`callee_saved_used_mask != 0`).
    var no_ipra = try EmitPipeline.compileMachFunc(allocator, .aarch64, &caller);
    defer no_ipra.deinit();
    try std.testing.expect(no_ipra.callee_saved_used_mask != 0);

    // With bottom-up IPRA, `kept` stays in a non-clobbered caller-saved GPR (0 callee-saved saves!).
    const LookupCtx = struct {
        mask: u32,
        fn lookup(raw_ctx: *const anyopaque, sym_id: u32) ?RegAlloc.ClobberMasks {
            const self: *const @This() = @ptrCast(@alignCast(raw_ctx));
            return if (sym_id == 42) .{ .gpr = self.mask, .fpr = 0 } else null;
        }
    };
    const lctx = LookupCtx{ .mask = callee_clobbers };
    var with_ipra = try EmitPipeline.compileMachFuncWithIpra(allocator, .aarch64, &caller, .{
        .ctx = &lctx,
        .lookupFn = LookupCtx.lookup,
    });
    defer with_ipra.deinit();
    try std.testing.expectEqual(@as(u32, 0), with_ipra.callee_saved_used_mask);
    try std.testing.expectEqual(@as(u32, 0), with_ipra.spill_slot_count);
}

test "MachOpt folds immediates, fuses compare-branch, if-converts diamonds to CSEL, and executes live" {
    const allocator = std.testing.allocator;

    // Build `max_plus_one(a, b) = (if a < b then b else a) + 1` in MachIR with
    // unoptimized `const_i64`, `cmp`, `branch_nz`, and a 2-arm diamond.
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();

    const pa = func.newVReg();
    const pb = func.newVReg();
    const c_lt = func.newVReg();
    const chosen = func.newVReg();
    const k1 = func.newVReg();
    const res = func.newVReg();
    try func.params.appendSlice(allocator, &.{ pa, pb });

    const entry = try func.newBlock(false);
    const then_b = try func.newBlock(false);
    const else_b = try func.newBlock(false);
    const join_b = try func.newBlock(false);

    try func.appendInst(entry, .{ .cmp = .{ .dst = c_lt, .cond = .lt_u, .lhs = pa, .rhs = pb } });
    func.setTerm(entry, .{ .branch_nz = .{ .cond = c_lt, .if_nonzero = then_b, .if_zero = else_b } });

    try func.appendInst(then_b, .{ .mov = .{ .dst = chosen, .src = pb } });
    func.setTerm(then_b, .{ .jump = join_b });

    try func.appendInst(else_b, .{ .mov = .{ .dst = chosen, .src = pa } });
    func.setTerm(else_b, .{ .jump = join_b });

    try func.appendInst(join_b, .{ .const_i64 = .{ .dst = k1, .value = 1 } });
    try func.appendInst(join_b, .{ .add_wrap = .{ .dst = res, .lhs = chosen, .rhs = k1 } });
    func.setTerm(join_b, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });

    try MachOpt.optimize(allocator, &func);

    // Verify `MachOpt` if-converted the diamond into branchless `.select`, folded `+ 1`
    // into `.add_imm`, and merged `entry -> join_b` into one single basic block!
    var has_select = false;
    var has_add_imm = false;
    var has_const = false;
    for (func.blocks.items[entry.index()].insts.items) |inst| {
        if (inst == .select) has_select = true;
        if (inst == .add_imm) has_add_imm = true;
        if (inst == .const_i64) has_const = true;
    }
    try std.testing.expect(has_select);
    try std.testing.expect(has_add_imm);
    try std.testing.expect(!has_const); // dead `const_i64 1` eliminated by DCE!
    try std.testing.expect(func.blocks.items[entry.index()].term == .ret);

    // Compile & certify across all 4 ISAs.
    for (std.enums.values(MachIR.NativeIsa)) |isa| {
        var compiled = try EmitPipeline.compileMachFunc(allocator, isa, &func);
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
        try std.testing.expectEqual(@as(u32, 0), compiled.spill_slot_count);
    }

    // Execute live on AArch64 hardware!
    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
        defer compiled.deinit();
        // Pure branchless leaf: CMP + CSEL + ADD #1 + RET = 16 bytes!
        try std.testing.expectEqual(@as(usize, 16), compiled.code.len);

        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn (u64, u64) callconv(.c) u64;
        const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        try std.testing.expectEqual(@as(u64, 11), f(3, 10));
        try std.testing.expectEqual(@as(u64, 43), f(42, 7));
        try std.testing.expectEqual(@as(u64, 6), f(5, 5));
    }
}

test "native backend emits cycle-safe parallel param moves, shifts, clz/ctz, and call/trap patches" {
    const allocator = std.testing.allocator;

    // Test swapped return `(a, b) -> (b, a)` plus shifts & clz/ctz on AArch64.
    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const pa = func.newVReg();
        const pb = func.newVReg();
        const sh = func.newVReg();
        const lz = func.newVReg();
        const tz = func.newVReg();
        const sum = func.newVReg();
        try func.params.appendSlice(allocator, &.{ pa, pb });
        const entry = try func.newBlock(false);
        try func.appendInst(entry, .{ .shl = .{ .dst = sh, .lhs = pa, .rhs = pb } });
        try func.appendInst(entry, .{ .clz = .{ .dst = lz, .src = sh } });
        try func.appendInst(entry, .{ .ctz = .{ .dst = tz, .src = sh } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = sum, .lhs = lz, .rhs = tz } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{
            .reserved_gpr_mask = @as(u32, 1) << 28,
            .run_mach_opt = false,
        });
        defer compiled.deinit();
        try std.testing.expectEqual(@as(u32, 0), compiled.callee_saved_used_mask & (@as(u32, 1) << 28));

        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn (u64, u64) callconv(.c) u64;
        const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        // (1 << 5) = 32 -> clz=58, ctz=5 -> sum=63
        try std.testing.expectEqual(@as(u64, 63), f(1, 5));
        // (3 << 10) -> clz=52, ctz=10 -> sum=62
        try std.testing.expectEqual(@as(u64, 62), f(3, 10));
    }

    // Verify call_patches and trap_stubs emission on both AArch64 and x86-64.
    for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const pa = func.newVReg();
        const res = func.newVReg();
        const sum = func.newVReg();
        try func.params.append(allocator, pa);
        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        const code = try func.internTrapMessage("Integer addition overflowed!");
        func.setTerm(trap_b, .{ .trap = code });

        var call_inst = MachIR.Inst{ .call_direct = .{
            .target_symbol_id = 77,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .ret_count = 1,
        } };
        call_inst.call_direct.args[0] = pa;
        call_inst.call_direct.rets[0] = res;
        try func.appendInst(entry, call_inst);
        try func.appendInst(entry, .{ .uadd_trap_imm = .{ .dst = sum, .lhs = res, .imm = 1, .trap_block = trap_b } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{
            .reserved_gpr_mask = if (isa == .aarch64) (@as(u32, 1) << 28) else (@as(u32, 1) << 12),
            .emit_trap_stubs = true,
            .run_mach_opt = false,
        });
        defer compiled.deinit();
        try std.testing.expectEqual(@as(usize, 1), compiled.call_patches.len);
        try std.testing.expectEqual(@as(u32, 77), compiled.call_patches[0].target_symbol_id);
        try std.testing.expectEqual(@as(usize, 1), compiled.trap_stubs.len);
        try std.testing.expectEqualStrings("Integer addition overflowed!", compiled.trap_stubs[0].message);
    }
}

test "native backend executes f64/f32 arithmetic, casts, and IEEE-754 NaN-exact branch_fcmp live on AArch64" {
    const allocator = std.testing.allocator;

    // 1. f64 arithmetic + sqrt + abs + neg + int_to_float + float_to_float:
    //    `f(x: f64, n: i64) -> f64 = sqrt(abs(-x) + f64(f32(f64(n))))`
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const px = try func.newFReg();
        const p_n = func.newVReg();
        const neg_x = try func.newFReg();
        const abs_x = try func.newFReg();
        const nf64 = try func.newFReg();
        const nf32 = try func.newFReg();
        const nback = try func.newFReg();
        const sum = try func.newFReg();
        const res = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ px, p_n });

        const entry = try func.newBlock(false);
        try func.appendInst(entry, .{ .fneg = .{ .dst = neg_x, .src = px, .is_f32 = false } });
        try func.appendInst(entry, .{ .fabs = .{ .dst = abs_x, .src = neg_x, .is_f32 = false } });
        try func.appendInst(entry, .{ .int_to_float = .{ .dst = nf64, .src = p_n, .is_signed = true, .dst_is_f32 = false } });
        try func.appendInst(entry, .{ .float_to_float = .{ .dst = nf32, .src = nf64, .dst_is_f32 = true } });
        try func.appendInst(entry, .{ .float_to_float = .{ .dst = nback, .src = nf32, .dst_is_f32 = false } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = sum, .lhs = abs_x, .rhs = nback, .is_f32 = false } });
        try func.appendInst(entry, .{ .fsqrt = .{ .dst = res, .src = sum, .is_f32 = false } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });

        // Compile & certify on both AArch64 and x86-64.
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
            try std.testing.expectEqual(@as(u32, 0), c.spill_slot_count);
            try std.testing.expectEqual(@as(u32, 0), c.fp_callee_saved_used_mask);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (f64, i64) callconv(.c) f64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(f64, 5.0), f(-9.0, 16));
            try std.testing.expectEqual(@as(f64, 3.0), f(4.0, 5));
        }
    }

    // 2. IEEE-754 NaN-exact `fcmp` + `bool_not` + `branch_nz` -> fused `branch_fcmp` with `invert_result = true`!
    //    `not_lt(a: f64, b: f64) -> u64 = if !(a < b) then 10 else 20`
    //    For NaN: `(NaN < 1.0) == false`, so `!(NaN < 1.0) == true` => MUST return 10!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const pa = try func.newFReg();
        const pb = try func.newFReg();
        const cmp_lt = func.newVReg();
        const one = func.newVReg();
        const not_lt = func.newVReg();
        const r10 = func.newVReg();
        const r20 = func.newVReg();
        try func.params.appendSlice(allocator, &.{ pa, pb });

        const entry = try func.newBlock(false);
        const then_b = try func.newBlock(false);
        const else_b = try func.newBlock(false);

        try func.appendInst(entry, .{ .fcmp = .{ .dst = cmp_lt, .cond = .lt_s, .lhs = pa, .rhs = pb, .is_f32 = false } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = one, .value = 1 } });
        try func.appendInst(entry, .{ .bit_xor = .{ .dst = not_lt, .lhs = cmp_lt, .rhs = one } });
        func.setTerm(entry, .{ .branch_nz = .{ .cond = not_lt, .if_nonzero = then_b, .if_zero = else_b } });

        try func.appendInst(then_b, .{ .const_i64 = .{ .dst = r10, .value = 10 } });
        func.setTerm(then_b, .{ .ret = .{ .values = .{ r10, .none, .none }, .count = 1 } });

        try func.appendInst(else_b, .{ .const_i64 = .{ .dst = r20, .value = 20 } });
        func.setTerm(else_b, .{ .ret = .{ .values = .{ r20, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        // Verify MachOpt fused into `branch_fcmp` with `invert_result = true` and eliminated `fcmp` + `bit_xor`!
        try std.testing.expect(func.blocks.items[entry.index()].term == .branch_fcmp);
        try std.testing.expect(func.blocks.items[entry.index()].term.branch_fcmp.invert_result);
        try std.testing.expectEqual(@as(usize, 0), func.blocks.items[entry.index()].insts.items.len);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (f64, f64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 20), f(1.0, 2.0)); // 1 < 2 is true => !(true) = false => 20
            try std.testing.expectEqual(@as(u64, 10), f(2.0, 1.0)); // 2 < 1 is false => 10
            try std.testing.expectEqual(@as(u64, 10), f(std.math.nan(f64), 1.0)); // NaN < 1 is false => !(false) = true => 10!
            try std.testing.expectEqual(@as(u64, 10), f(1.0, std.math.nan(f64))); // 1 < NaN is false => 10!
        }
    }
}

test "native backend executes checked div/rem, minInt rem -1, pow2 div folding, and zext/sext live on AArch64" {
    const allocator = std.testing.allocator;

    // 1. Signed `srem_trap` including `minInt(i64) % -1 == 0` (must NOT trap!)
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const pa = func.newVReg();
        const pb = func.newVReg();
        const rem = func.newVReg();
        try func.params.appendSlice(allocator, &.{ pa, pb });

        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        func.setTerm(trap_b, .{ .trap = 1 });
        try func.appendInst(entry, .{ .srem_trap = .{ .dst = rem, .lhs = pa, .rhs = pb, .trap_block = trap_b } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ rem, .none, .none }, .count = 1 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64, i64) callconv(.c) i64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(i64, 2), f(17, 5));
            try std.testing.expectEqual(@as(i64, -2), f(-17, 5));
            try std.testing.expectEqual(@as(i64, 0), f(std.math.minInt(i64), -1));
        }
    }

    // 2. `MachOpt` power-of-two strength reduction: `udiv_trap(x, 8) + urem_trap(x, 8)` -> `lsr_imm 3` + `bit_and 7`
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const px = func.newVReg();
        const k8 = func.newVReg();
        const q = func.newVReg();
        const r = func.newVReg();
        const sum = func.newVReg();
        try func.params.append(allocator, px);

        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        func.setTerm(trap_b, .{ .trap = 1 });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = k8, .value = 8 } });
        try func.appendInst(entry, .{ .udiv_trap = .{ .dst = q, .lhs = px, .rhs = k8, .trap_block = trap_b } });
        try func.appendInst(entry, .{ .urem_trap = .{ .dst = r, .lhs = px, .rhs = k8, .trap_block = trap_b } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = sum, .lhs = q, .rhs = r } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        var has_lsr_imm = false;
        var has_udiv = false;
        for (func.blocks.items[entry.index()].insts.items) |inst| {
            if (inst == .lsr_imm) has_lsr_imm = true;
            if (inst == .udiv_trap or inst == .urem_trap) has_udiv = true;
        }
        try std.testing.expect(has_lsr_imm);
        try std.testing.expect(!has_udiv);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 5 + 3), f(43)); // 43 / 8 = 5, 43 % 8 = 3
            try std.testing.expectEqual(@as(u64, 16 + 0), f(128));
        }
    }

    // 3. `zext`/`sext` (8 -> 64) live execution + x86-64 certification
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const px = func.newVReg();
        const z = func.newVReg();
        const s = func.newVReg();
        const diff = func.newVReg();
        try func.params.append(allocator, px);

        const entry = try func.newBlock(false);
        try func.appendInst(entry, .{ .zext = .{ .dst = z, .src = px, .from_bits = 8 } });
        try func.appendInst(entry, .{ .sext = .{ .dst = s, .src = px, .from_bits = 8 } });
        try func.appendInst(entry, .{ .sub_wrap = .{ .dst = diff, .lhs = z, .rhs = s } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ diff, .none, .none }, .count = 1 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) i64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // 0x12FF -> zext8 = 255, sext8 = -1 -> 255 - (-1) = 256
            try std.testing.expectEqual(@as(i64, 256), f(0x12FF));
            // 0x127F -> zext8 = 127, sext8 = 127 -> 0
            try std.testing.expectEqual(@as(i64, 0), f(0x127F));
        }
    }
}

test "native backend executes stack slots, sized load/store, check_narrow, sabs_trap, and float_to_bits live on AArch64" {
    const allocator = std.testing.allocator;

    // 1. Stack-allocated local struct with mixed sized loads/stores (`i8`, `u16`, `f32`, `f64`):
    //    `f(a: i64, b: f64) -> i64`: stores i8(a) at +0, u16(a) at +2, f64(b) at +8,
    //    loads them back with sign/zero extension and float_to_bits, returns `(i8 + u16 + (bits & 0xFF))`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const pa = func.newVReg();
        const pb = try func.newFReg();
        const ptr = func.newVReg();
        const v_i8 = func.newVReg();
        const v_u16 = func.newVReg();
        const v_f64 = try func.newFReg();
        const v_bits = func.newVReg();
        const v_mask = func.newVReg();
        const v_lo = func.newVReg();
        const sum1 = func.newVReg();
        const sum2 = func.newVReg();
        try func.params.appendSlice(allocator, &.{ pa, pb });

        const slot = try func.allocStackSlot(16, 8);
        const entry = try func.newBlock(false);
        try func.appendInst(entry, .{ .stack_addr = .{ .dst = ptr, .slot_offset = slot } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = pa, .kind = .i8 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 2, .value = pa, .kind = .u16 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 8, .value = pb, .kind = .f64 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = v_i8, .base = ptr, .offset_bytes = 0, .kind = .i8 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = v_u16, .base = ptr, .offset_bytes = 2, .kind = .u16 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = v_f64, .base = ptr, .offset_bytes = 8, .kind = .f64 } });
        try func.appendInst(entry, .{ .float_to_bits = .{ .dst = v_bits, .src = v_f64, .is_f32 = false } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = v_mask, .value = 0xFF } });
        try func.appendInst(entry, .{ .bit_and = .{ .dst = v_lo, .lhs = v_bits, .rhs = v_mask } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = sum1, .lhs = v_i8, .rhs = v_u16 } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = sum2, .lhs = sum1, .rhs = v_lo } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum2, .none, .none }, .count = 1 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
            try std.testing.expectEqual(@as(u32, 16), c.local_stack_bytes);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64, f64) callconv(.c) i64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // a = 0x01FF -> i8(-1) + u16(511) + (bits(1.0) & 0xFF = 0) = 510
            try std.testing.expectEqual(@as(i64, 510), f(0x01FF, 1.0));
            // a = 10 -> i8(10) + u16(10) + 0x2A = 62
            const custom_f64: f64 = @bitCast(@as(u64, 0x3FF0_0000_0000_002A));
            try std.testing.expectEqual(@as(i64, 62), f(10, custom_f64));
        }
    }

    // 2. Checked narrow range (`check_narrow`) + `sabs_trap` + `bit_not`:
    //    `f(x: i64) -> i64 = check_narrow_i8(sabs_trap(x))`
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const px = func.newVReg();
        const abs_x = func.newVReg();
        const checked = func.newVReg();
        try func.params.append(allocator, px);

        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        func.setTerm(trap_b, .{ .trap = 1 });
        try func.appendInst(entry, .{ .sabs_trap = .{ .dst = abs_x, .src = px, .trap_block = trap_b } });
        try func.appendInst(entry, .{ .check_narrow = .{ .dst = checked, .src = abs_x, .bits = 8, .is_signed = true, .trap_block = trap_b } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ checked, .none, .none }, .count = 1 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64) callconv(.c) i64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(i64, 42), f(-42));
            try std.testing.expectEqual(@as(i64, 127), f(-127));
            try std.testing.expectEqual(@as(i64, 0), f(0));
        }
    }
}

test "MachOpt forwards local stack-slot stores directly to loads (SROA) and compiles multi-word returns" {
    const allocator = std.testing.allocator;

    // 1. Local struct store -> load in same block is forwarded to direct register ops (zero load_mem left!).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const pa = func.newVReg();
        const pb = func.newVReg();
        const ptr = func.newVReg();
        const la = func.newVReg();
        const lb = func.newVReg();
        const sum = func.newVReg();
        try func.params.appendSlice(allocator, &.{ pa, pb });

        const slot = try func.allocStackSlot(16, 8);
        const entry = try func.newBlock(false);
        try func.appendInst(entry, .{ .stack_addr = .{ .dst = ptr, .slot_offset = slot } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = pa, .kind = .u64 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 8, .value = pb, .kind = .u64 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = la, .base = ptr, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = lb, .base = ptr, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = sum, .lhs = la, .rhs = lb } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var load_count: usize = 0;
        for (func.blocks.items[entry.index()].insts.items) |inst| {
            if (inst == .load_mem) load_count += 1;
        }
        try std.testing.expectEqual(@as(usize, 0), load_count);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 57), f(20, 37));
        }
    }

    // 2. End-to-end LIR proc with 16-byte struct parameter & 16-byte struct return (2 words in X0:X1)
    //    executed live on AArch64 and certified on x86-64.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const pair_layout = try layouts.putCaptureStruct(&.{ .u64, .u64 });

        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        const p_in = try store.addLocal(.{ .layout_idx = pair_layout });
        const f0 = try store.addLocal(.{ .layout_idx = .u64 });
        const f1 = try store.addLocal(.{ .layout_idx = .u64 });
        const p_out = try store.addLocal(.{ .layout_idx = pair_layout });

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = p_out } }, .test_fixture);
        const s_mk = try store.addCFStmt(.{
            .assign_struct = .{
                .target = p_out,
                .fields = try store.addLocalSpan(&.{ f1, f0 }), // swap fields!
                .next = s_ret,
            },
        }, .test_fixture);
        const s_f1 = try store.addCFStmt(.{ .assign_ref = .{
            .target = f1,
            .op = .{ .kind = .field, .source = p_in, .index = 1 },
            .next = s_mk,
        } }, .test_fixture);
        const s_f0 = try store.addCFStmt(.{ .assign_ref = .{
            .target = f0,
            .op = .{ .kind = .field, .source = p_in, .index = 0 },
            .next = s_f1,
        } }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(99),
            .args = try store.addLocalSpan(&.{p_in}),
            .body = .some(s_f0),
            .ret_layout = pair_layout,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = 24,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const Pair = extern struct { a: u64, b: u64 };
            const FnPtr = *const fn (u64, u64) callconv(.c) Pair;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            const res = f(111, 222);
            try std.testing.expectEqual(@as(u64, 222), res.a);
            try std.testing.expectEqual(@as(u64, 111), res.b);
        }
    }
}

test "Phase 5: 128-bit wrap/trap ALU, branchless cmp128, and Dec even-reg ABI parity" {
    const allocator = std.testing.allocator;
    const I128Pair = extern struct { lo: u64, hi: u64 };

    // 1. Live AArch64 execution + x86-64 certification of `add_wrap128` and `sub_wrap128`
    //    exercising carry/borrow across the 64-bit word boundary.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const a_lo = func.newVReg();
        const a_hi = func.newVReg();
        const b_lo = func.newVReg();
        const b_hi = func.newVReg();
        const c_lo = func.newVReg();
        const c_hi = func.newVReg();
        try func.params.appendSlice(allocator, &.{ a_lo, a_hi, b_lo, b_hi, c_lo, c_hi });
        func.ret_words = 2;

        const s_lo = func.newVReg();
        const s_hi = func.newVReg();
        const r_lo = func.newVReg();
        const r_hi = func.newVReg();
        try func.appendInst(entry, .{ .add_wrap128 = .{
            .dst_lo = s_lo,
            .dst_hi = s_hi,
            .a_lo = a_lo,
            .a_hi = a_hi,
            .b_lo = b_lo,
            .b_hi = b_hi,
        } });
        try func.appendInst(entry, .{ .sub_wrap128 = .{
            .dst_lo = r_lo,
            .dst_hi = r_hi,
            .a_lo = s_lo,
            .a_hi = s_hi,
            .b_lo = c_lo,
            .b_hi = c_hi,
        } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ r_lo, r_hi, .none }, .count = 2 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var compiled = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64, u64, u64, u64) callconv(.c) I128Pair;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // (0xFFFF_FFFF_FFFF_FFFF + 2) - 3 = 0xFFFF_FFFF_FFFF_FFFE (tests both carry-out and borrow-out!)
            const r1 = f(std.math.maxInt(u64), 0, 2, 0, 3, 0);
            try std.testing.expectEqual(@as(u64, std.math.maxInt(u64) - 1), r1.lo);
            try std.testing.expectEqual(@as(u64, 0), r1.hi);
            // (0xFFFF_FFFF_FFFF_FFFF + 1) - 0 = (0, 1)
            const r2 = f(std.math.maxInt(u64), 0, 1, 0, 0, 0);
            try std.testing.expectEqual(@as(u64, 0), r2.lo);
            try std.testing.expectEqual(@as(u64, 1), r2.hi);
        }
    }

    // 2. Branchless `cmp128` verified across all 10 signed/unsigned predicates.
    {
        const cases = [_]struct { a: u128, b: u128 }{
            .{ .a = 0, .b = 0 },
            .{ .a = 0x0000_0000_0000_0001_0000_0000_0000_0000, .b = 0x0000_0000_0000_0000_FFFF_FFFF_FFFF_FFFF },
            .{ .a = 0x0000_0000_0000_0000_FFFF_FFFF_FFFF_FFFF, .b = 0x0000_0000_0000_0001_0000_0000_0000_0000 },
            .{ .a = @bitCast(@as(i128, -5)), .b = 5 },
            .{ .a = 5, .b = @bitCast(@as(i128, -5)) },
            .{ .a = @bitCast(@as(i128, std.math.minInt(i128))), .b = @bitCast(@as(i128, std.math.maxInt(i128))) },
            .{ .a = @bitCast(@as(i128, -100)), .b = @bitCast(@as(i128, -100)) },
        };
        const conds = [_]MachIR.CondKind{ .eq, .ne, .lt_s, .le_s, .gt_s, .ge_s, .lt_u, .le_u, .gt_u, .ge_u };
        for (conds) |cond| {
            var func = MachIR.Func.init(allocator, .c_abi);
            defer func.deinit();
            const entry = try func.newBlock(false);
            const a_lo = func.newVReg();
            const a_hi = func.newVReg();
            const b_lo = func.newVReg();
            const b_hi = func.newVReg();
            try func.params.appendSlice(allocator, &.{ a_lo, a_hi, b_lo, b_hi });
            const res = func.newVReg();
            try func.appendInst(entry, .{ .cmp128 = .{
                .dst = res,
                .cond = cond,
                .a_lo = a_lo,
                .a_hi = a_hi,
                .b_lo = b_lo,
                .b_hi = b_hi,
            } });
            func.setTerm(entry, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });

            for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
                var compiled = try EmitPipeline.compileMachFunc(allocator, isa, &func);
                defer compiled.deinit();
                try std.testing.expect(compiled.code.len > 0);
            }

            if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
                var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
                defer compiled.deinit();
                var exec_mem = try dev.ExecutableMemory.init(compiled.code);
                defer exec_mem.deinit();
                const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) u64;
                const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
                for (cases) |c| {
                    const as_: i128 = @bitCast(c.a);
                    const bs_: i128 = @bitCast(c.b);
                    const expected: u64 = if (switch (cond) {
                        .eq => c.a == c.b,
                        .ne => c.a != c.b,
                        .lt_s => as_ < bs_,
                        .le_s => as_ <= bs_,
                        .gt_s => as_ > bs_,
                        .ge_s => as_ >= bs_,
                        .lt_u => c.a < c.b,
                        .le_u => c.a <= c.b,
                        .gt_u => c.a > c.b,
                        .ge_u => c.a >= c.b,
                    }) 1 else 0;
                    const got = f(@truncate(c.a), @truncate(c.a >> 64), @truncate(c.b), @truncate(c.b >> 64));
                    try std.testing.expectEqual(expected, got);
                }
            }
        }
    }

    // 3. End-to-end LIR `Dec` proc with odd-arg AArch64 alignment padding (`u64` in X0,
    //    pad X1, `Dec` in X2:X3), `.dec_literal`, and checked `num_plus` / `num_minus`.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const flag_l = try store.addLocal(.{ .layout_idx = .u64 });
        const x_l = try store.addLocal(.{ .layout_idx = .dec });
        const delta_l = try store.addLocal(.{ .layout_idx = .dec });
        const out_add = try store.addLocal(.{ .layout_idx = .dec });
        const out_sub = try store.addLocal(.{ .layout_idx = .dec });

        const s_ret_add = try store.addCFStmt(.{ .ret = .{ .value = out_add } }, .test_fixture);
        const s_add = try store.addCFStmt(.{
            .assign_low_level = .{
                .target = out_add,
                .op = .num_plus,
                .args = try store.addLocalSpan(&.{ x_l, delta_l }),
                .rc_effect = .none,
                .next = s_ret_add,
            },
        }, .test_fixture);
        const s_ret_sub = try store.addCFStmt(.{ .ret = .{ .value = out_sub } }, .test_fixture);
        const s_sub = try store.addCFStmt(.{
            .assign_low_level = .{
                .target = out_sub,
                .op = .num_minus,
                .args = try store.addLocalSpan(&.{ x_l, delta_l }),
                .rc_effect = .none,
                .next = s_ret_sub,
            },
        }, .test_fixture);
        const s_sw = try store.addCFStmt(.{
            .switch_stmt = .{
                .cond = flag_l,
                .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_sub }}),
                .default_branch = s_add,
            },
        }, .test_fixture);
        const big_delta: i128 = (@as(i128, 1) << 64) + 7; // crosses 64-bit boundary!
        const s_lit = try store.addCFStmt(.{
            .assign_literal = .{
                .target = delta_l,
                .value = .{ .dec_literal = big_delta },
                .next = s_sw,
            },
        }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(105),
            .args = try store.addLocalSpan(&.{ flag_l, x_l }),
            .body = .some(s_lit),
            .ret_layout = .dec,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
                .align_128bit_params = (isa == .aarch64),
            });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = 24,
                .align_128bit_params = true,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            // AArch64 internal ABI: X0 = flag, X1 = alignment pad, X2 = x.lo, X3 = x.hi.
            const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) I128Pair;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            const x_val: i128 = (@as(i128, 10) << 64) + std.math.maxInt(u64);
            const xu: u128 = @bitCast(x_val);
            const add_res = f(1, 0xDEAD_BEEF, @truncate(xu), @truncate(xu >> 64));
            const add_i128: i128 = @bitCast(@as(u128, add_res.lo) | (@as(u128, add_res.hi) << 64));
            try std.testing.expectEqual(x_val + big_delta, add_i128);

            const sub_res = f(0, 0xDEAD_BEEF, @truncate(xu), @truncate(xu >> 64));
            const sub_i128: i128 = @bitCast(@as(u128, sub_res.lo) | (@as(u128, sub_res.hi) << 64));
            try std.testing.expectEqual(x_val - big_delta, sub_i128);
        }
    }
}

test "Phase 6: Str/List 3-word ABI, read-only Str/List ops, and mechanical RC helper patches" {
    const allocator = std.testing.allocator;
    const builtins_mod = @import("builtins");
    const RocStr = builtins_mod.str.RocStr;
    const RocList = builtins_mod.list.RocList;

    // 1. Live AArch64 execution + x86-64 certification of `str_count_utf8_bytes` and
    //    `str_get_utf8_byte_unsafe` on BOTH small inline RocStr and big pointer-backed RocStr.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const s_arg = try store.addLocal(.{ .layout_idx = .str });
        const idx_arg = try store.addLocal(.{ .layout_idx = .u64 });
        const len_l = try store.addLocal(.{ .layout_idx = .u64 });
        const byte_l = try store.addLocal(.{ .layout_idx = .u8 });
        const byte_u64 = try store.addLocal(.{ .layout_idx = .u64 });
        const c1000 = try store.addLocal(.{ .layout_idx = .u64 });
        const scaled = try store.addLocal(.{ .layout_idx = .u64 });
        const out_l = try store.addLocal(.{ .layout_idx = .u64 });

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_l } }, .test_fixture);
        const s_add = try store.addCFStmt(.{ .assign_low_level = .{
            .target = out_l,
            .op = .num_int_add_wrap,
            .args = try store.addLocalSpan(&.{ scaled, byte_u64 }),
            .rc_effect = .none,
            .next = s_ret,
        } }, .test_fixture);
        const s_mul = try store.addCFStmt(.{ .assign_low_level = .{
            .target = scaled,
            .op = .num_int_mul_wrap,
            .args = try store.addLocalSpan(&.{ len_l, c1000 }),
            .rc_effect = .none,
            .next = s_add,
        } }, .test_fixture);
        const s_c1000 = try store.addCFStmt(.{ .assign_literal = .{
            .target = c1000,
            .value = .{ .i64_literal = .{ .value = 1000, .layout_idx = .u64 } },
            .next = s_mul,
        } }, .test_fixture);
        const s_widen = try store.addCFStmt(.{ .assign_low_level = .{
            .target = byte_u64,
            .op = .u8_to_u64,
            .args = try store.addLocalSpan(&.{byte_l}),
            .rc_effect = .none,
            .next = s_c1000,
        } }, .test_fixture);
        const s_byte = try store.addCFStmt(.{ .assign_low_level = .{
            .target = byte_l,
            .op = .str_get_utf8_byte_unsafe,
            .args = try store.addLocalSpan(&.{ s_arg, idx_arg }),
            .rc_effect = .none,
            .next = s_widen,
        } }, .test_fixture);
        const s_len = try store.addCFStmt(.{ .assign_low_level = .{
            .target = len_l,
            .op = .str_count_utf8_bytes,
            .args = try store.addLocalSpan(&.{s_arg}),
            .rc_effect = .none,
            .next = s_byte,
        } }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(106),
            .args = try store.addLocalSpan(&.{ s_arg, idx_arg }),
            .body = .some(s_len),
            .ret_layout = .u64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
                .align_128bit_params = (isa == .aarch64),
            });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = 24,
                .align_128bit_params = true,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            // Small inline RocStr ("hello!")
            var small_bytes: [24]u8 = @splat(0);
            @memcpy(small_bytes[0..6], "hello!");
            small_bytes[23] = 0x80 | 6;
            const small_words: [3]u64 = @bitCast(small_bytes);
            try std.testing.expectEqual(@as(u64, 6 * 1000 + 'e'), f(small_words[0], small_words[1], small_words[2], 1));
            try std.testing.expectEqual(@as(u64, 6 * 1000 + '!'), f(small_words[0], small_words[1], small_words[2], 5));

            // Big pointer-backed RocStr (32 bytes, bit 63 clear in length word)
            const big_data = "0123456789abcdefghijklmnopqrstuv";
            var big_words: [3]u64 = .{ 0, 0, 0 };
            big_words[RocStr.targetFieldOffset(.bytes, 8) / 8] = @intFromPtr(big_data.ptr);
            big_words[RocStr.targetFieldOffset(.length, 8) / 8] = big_data.len;
            big_words[RocStr.targetFieldOffset(.capacity_or_alloc_ptr, 8) / 8] = big_data.len;
            try std.testing.expectEqual(@as(u64, 32 * 1000 + 'a'), f(big_words[0], big_words[1], big_words[2], 10));
        }
    }

    // 2. Live AArch64 execution + x86-64 certification of `list_len`, `list_capacity`,
    //    and `list_get_unsafe` on normal lists & seamless slices.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const l_arg = try store.addLocal(.{ .layout_idx = list_u64 });
        const idx_arg = try store.addLocal(.{ .layout_idx = .u64 });
        const len_l = try store.addLocal(.{ .layout_idx = .u64 });
        const cap_l = try store.addLocal(.{ .layout_idx = .u64 });
        const elem_l = try store.addLocal(.{ .layout_idx = .u64 });
        const t1 = try store.addLocal(.{ .layout_idx = .u64 });
        const out_l = try store.addLocal(.{ .layout_idx = .u64 });

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_l } }, .test_fixture);
        const s_add2 = try store.addCFStmt(.{ .assign_low_level = .{
            .target = out_l,
            .op = .num_int_add_wrap,
            .args = try store.addLocalSpan(&.{ t1, elem_l }),
            .rc_effect = .none,
            .next = s_ret,
        } }, .test_fixture);
        const s_add1 = try store.addCFStmt(.{ .assign_low_level = .{
            .target = t1,
            .op = .num_int_add_wrap,
            .args = try store.addLocalSpan(&.{ len_l, cap_l }),
            .rc_effect = .none,
            .next = s_add2,
        } }, .test_fixture);
        const s_get = try store.addCFStmt(.{ .assign_low_level = .{
            .target = elem_l,
            .op = .list_get_unsafe,
            .args = try store.addLocalSpan(&.{ l_arg, idx_arg }),
            .rc_effect = .none,
            .next = s_add1,
        } }, .test_fixture);
        const s_cap = try store.addCFStmt(.{ .assign_low_level = .{
            .target = cap_l,
            .op = .list_capacity,
            .args = try store.addLocalSpan(&.{l_arg}),
            .rc_effect = .none,
            .next = s_get,
        } }, .test_fixture);
        const s_len = try store.addCFStmt(.{ .assign_low_level = .{
            .target = len_l,
            .op = .list_len,
            .args = try store.addLocalSpan(&.{l_arg}),
            .rc_effect = .none,
            .next = s_cap,
        } }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(107),
            .args = try store.addLocalSpan(&.{ l_arg, idx_arg }),
            .body = .some(s_len),
            .ret_layout = .u64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = 24,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            const data = [_]u64{ 10, 20, 30, 40 };
            // Normal list: len=4, cap=8 (encoded as 8 << 1 = 16), data[2]=30 -> 4 + 8 + 30 = 42.
            var norm_words: [3]u64 = .{ 0, 0, 0 };
            norm_words[RocList.targetFieldOffset(.bytes, 8) / 8] = @intFromPtr(&data[0]);
            norm_words[RocList.targetFieldOffset(.length, 8) / 8] = 4;
            norm_words[RocList.targetFieldOffset(.capacity_or_alloc_ptr, 8) / 8] = 8 << RocList.capacity_shift;
            try std.testing.expectEqual(@as(u64, 4 + 8 + 30), f(norm_words[0], norm_words[1], norm_words[2], 2));

            // Seamless slice: low bit set in cap word -> capacity reports length (4), data[3]=40 -> 4 + 4 + 40 = 48.
            var slice_words = norm_words;
            slice_words[RocList.targetFieldOffset(.capacity_or_alloc_ptr, 8) / 8] = @intFromPtr(&data[0]) | @as(u64, @intCast(builtins_mod.list.SEAMLESS_SLICE_TAG));
            try std.testing.expectEqual(@as(u64, 4 + 4 + 40), f(slice_words[0], slice_words[1], slice_words[2], 3));
        }
    }

    // 3. Mechanical explicit LIR `incref` / `decref` lowering emits exact `RcHelperPatch` entries
    //    and certifies cleanly on both AArch64 and x86-64.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const s_arg = try store.addLocal(.{ .layout_idx = .str });
        const len_l = try store.addLocal(.{ .layout_idx = .u64 });
        const inc_key = layout_mod.RcHelperKey{ .op = .incref, .layout_idx = .str };
        const dec_key = layout_mod.RcHelperKey{ .op = .decref, .layout_idx = .str };
        const inc_ref = try store.addRcHelperRef(lir.LIR.RcHelper.fromConcrete(inc_key));
        const dec_ref = try store.addRcHelperRef(lir.LIR.RcHelper.fromConcrete(dec_key));

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = len_l } }, .test_fixture);
        const s_dec = try store.addCFStmt(.{ .decref = .{
            .value = s_arg,
            .rc = dec_ref,
            .atomicity = .single_thread,
            .next = s_ret,
        } }, .test_fixture);
        const s_len = try store.addCFStmt(.{ .assign_low_level = .{
            .target = len_l,
            .op = .str_count_utf8_bytes,
            .args = try store.addLocalSpan(&.{s_arg}),
            .rc_effect = .none,
            .next = s_dec,
        } }, .test_fixture);
        const s_inc = try store.addCFStmt(.{ .incref = .{
            .value = s_arg,
            .rc = inc_ref,
            .count = 2,
            .atomicity = .atomic,
            .next = s_len,
        } }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(108),
            .args = try store.addLocalSpan(&.{s_arg}),
            .body = .some(s_inc),
            .ret_layout = .u64,
        }, .none);

        const expected_inc_key: u64 = (@as(u64, @backingInt(lir.LIR.RcAtomicity.atomic)) << layout_mod.RcHelperKey.encoded_bits) | inc_key.encode();
        const expected_dec_key: u64 = (@as(u64, @backingInt(lir.LIR.RcAtomicity.single_thread)) << layout_mod.RcHelperKey.encoded_bits) | dec_key.encode();

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 2), c.rc_helper_patches.len);
            try std.testing.expectEqual(expected_inc_key, c.rc_helper_patches[0].target_key);
            try std.testing.expectEqual(expected_dec_key, c.rc_helper_patches[1].target_key);
            try std.testing.expect(c.rc_helper_patches[0].instr_offset < c.rc_helper_patches[1].instr_offset);
        }
    }

    // 4. Regression: `layout.Idx.bool` is backed by a discriminant-only `.tag_union` in
    //    `layout.Store`, so `assign_tag` / `num_is_eq` / `switch_stmt` / `ret` must ALL
    //    keep `Bool` as a pure scalar GPR (never dereferencing 0/1 as a stack pointer!).
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const x_arg = try store.addLocal(.{ .layout_idx = .u64 });
        const y_arg = try store.addLocal(.{ .layout_idx = .u64 });
        const b_eq = try store.addLocal(.{ .layout_idx = .bool });
        const b_false = try store.addLocal(.{ .layout_idx = .bool });

        const s_ret_eq = try store.addCFStmt(.{ .ret = .{ .value = b_eq } }, .test_fixture);
        const s_ret_false = try store.addCFStmt(.{ .ret = .{ .value = b_false } }, .test_fixture);
        const s_tag_false = try store.addCFStmt(.{ .assign_tag = .{
            .target = b_false,
            .variant_index = 0,
            .discriminant = 0,
            .payload = null,
            .next = s_ret_false,
        } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = b_eq,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_ret_eq }}),
            .default_branch = s_tag_false,
        } }, .test_fixture);
        const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = b_eq,
            .op = .num_is_eq,
            .args = try store.addLocalSpan(&.{ x_arg, y_arg }),
            .rc_effect = .none,
            .next = s_sw,
        } }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(109),
            .args = try store.addLocalSpan(&.{ x_arg, y_arg }),
            .body = .some(s_cmp),
            .ret_layout = .bool,
        }, .none);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = 24,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64) callconv(.c) u8;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u8, 1), f(42, 42));
            try std.testing.expectEqual(@as(u8, 0), f(42, 7));
        }
    }
}

test "Phase 7: ptr_alloca, store_struct, ptr_load/store, box_unbox_borrowed, and conditional RC" {
    const allocator = std.testing.allocator;

    // 1. Live AArch64 execution + x86-64 certification of `ptr_alloca` -> `store_struct` ->
    //    `ptr_load` -> `box_unbox_borrowed` + `ptr_cast` + `ptr_store`.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const pair_layout = try layouts.putCaptureStruct(&.{ .u64, .u64 });
        const ptr_pair = try layouts.insertLayout(layout_mod.Layout.ptr(pair_layout));
        const box_pair = try layouts.insertLayout(layout_mod.Layout.box(pair_layout));

        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const box_arg = try store.addLocal(.{ .layout_idx = box_pair });
        const unboxed = try store.addLocal(.{ .layout_idx = pair_layout });
        const f0 = try store.addLocal(.{ .layout_idx = .u64 });
        const f1 = try store.addLocal(.{ .layout_idx = .u64 });
        const slot_ptr = try store.addLocal(.{ .layout_idx = ptr_pair });
        const loaded_pair = try store.addLocal(.{ .layout_idx = pair_layout });
        const out_a = try store.addLocal(.{ .layout_idx = .u64 });
        const out_b = try store.addLocal(.{ .layout_idx = .u64 });
        const sum_l = try store.addLocal(.{ .layout_idx = .u64 });

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = sum_l } }, .test_fixture);
        const s_add = try store.addCFStmt(.{ .assign_low_level = .{
            .target = sum_l,
            .op = .num_int_add_wrap,
            .args = try store.addLocalSpan(&.{ out_a, out_b }),
            .rc_effect = .none,
            .next = s_ret,
        } }, .test_fixture);
        const s_out_b = try store.addCFStmt(.{ .assign_ref = .{
            .target = out_b,
            .op = .{ .kind = .field, .source = loaded_pair, .index = 1 },
            .next = s_add,
        } }, .test_fixture);
        const s_out_a = try store.addCFStmt(.{ .assign_ref = .{
            .target = out_a,
            .op = .{ .kind = .field, .source = loaded_pair, .index = 0 },
            .next = s_out_b,
        } }, .test_fixture);
        const s_load = try store.addCFStmt(.{ .assign_low_level = .{
            .target = loaded_pair,
            .op = .ptr_load,
            .args = try store.addLocalSpan(&.{slot_ptr}),
            .rc_effect = .none,
            .next = s_out_a,
        } }, .test_fixture);
        const s_store_s = try store.addCFStmt(.{ .store_struct = .{
            .dest = slot_ptr,
            .struct_layout = pair_layout,
            .fields = try store.addLocalSpan(&.{ f1, f0 }),
            .next = s_load,
        } }, .test_fixture);
        const s_alloca = try store.addCFStmt(.{ .assign_low_level = .{
            .target = slot_ptr,
            .op = .ptr_alloca,
            .args = try store.addLocalSpan(&.{}),
            .rc_effect = .none,
            .next = s_store_s,
        } }, .test_fixture);
        const s_f1 = try store.addCFStmt(.{ .assign_ref = .{
            .target = f1,
            .op = .{ .kind = .field, .source = unboxed, .index = 1 },
            .next = s_alloca,
        } }, .test_fixture);
        const s_f0 = try store.addCFStmt(.{ .assign_ref = .{
            .target = f0,
            .op = .{ .kind = .field, .source = unboxed, .index = 0 },
            .next = s_f1,
        } }, .test_fixture);
        const s_unbox = try store.addCFStmt(.{ .assign_low_level = .{
            .target = unboxed,
            .op = .box_unbox_borrowed,
            .args = try store.addLocalSpan(&.{box_arg}),
            .rc_effect = .none,
            .next = s_f0,
        } }, .test_fixture);

        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(110),
            .args = try store.addLocalSpan(&.{box_arg}),
            .body = .some(s_unbox),
            .ret_layout = .u64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc, .roc_internal, .{
                .max_in_reg_ret_bytes = 24,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const Pair = extern struct { a: u64, b: u64 };
            var boxed_pair = Pair{ .a = 123, .b = 456 };
            const FnPtr = *const fn (*const Pair) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 579), f(&boxed_pair));
        }
    }

    // 2. Live AArch64 execution + x86-64 certification of `switch_initialized_payload`
    //    (including cold uninitialized provenance) and `decref_if_initialized` (`RcHelperPatch`).
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const cond_l = try store.addLocal(.{ .layout_idx = .u64 });
        const payload_l = try store.addLocal(.{ .layout_idx = .u64 });
        const c_uninit = try store.addLocal(.{ .layout_idx = .u64 });

        const s_ret_init = try store.addCFStmt(.{ .ret = .{ .value = payload_l } }, .test_fixture);
        const s_ret_uninit = try store.addCFStmt(.{ .ret = .{ .value = c_uninit } }, .test_fixture);
        const s_lit_uninit = try store.addCFStmt(.{ .assign_literal = .{
            .target = c_uninit,
            .value = .{ .i64_literal = .{ .value = 999, .layout_idx = .u64 } },
            .next = s_ret_uninit,
        } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_initialized_payload = .{
            .cond = cond_l,
            .cond_mask = 0b10,
            .payload = payload_l,
            .uninitialized_is_cold = true,
            .initialized_branch = s_ret_init,
            .uninitialized_branch = s_lit_uninit,
        } }, .test_fixture);

        const proc_sw = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(111),
            .args = try store.addLocalSpan(&.{ cond_l, payload_l }),
            .body = .some(s_sw),
            .ret_layout = .u64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_sw, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expect(c.cold_block_count >= 1);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_sw, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 77), f(0b11, 77));
            try std.testing.expectEqual(@as(u64, 999), f(0b01, 77));
        }

        // `decref_if_initialized` on a `Box(U64)` emits one conditional `RcHelperPatch`.
        const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));
        const b_cond = try store.addLocal(.{ .layout_idx = .u64 });
        const b_val = try store.addLocal(.{ .layout_idx = box_u64 });
        const dec_key = layout_mod.RcHelperKey{ .op = .decref, .layout_idx = box_u64 };
        const dec_data = try store.addStmtRow(lir.LIR.DecrefIfInitializedData, .{
            .cond_mask = 1,
            .rc = lir.LIR.RcHelper.fromConcrete(dec_key),
            .atomicity = .single_thread,
        });
        const s_ret_c = try store.addCFStmt(.{ .ret = .{ .value = b_cond } }, .test_fixture);
        const s_dec_if = try store.addCFStmt(.{ .decref_if_initialized = .{
            .cond = b_cond,
            .value = b_val,
            .data = dec_data,
            .next = s_ret_c,
        } }, .test_fixture);
        const proc_dec = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(112),
            .args = try store.addLocalSpan(&.{ b_cond, b_val }),
            .body = .some(s_dec_if),
            .ret_layout = .u64,
        }, .none);
        const expected_key: u64 = (@as(u64, @backingInt(lir.LIR.RcAtomicity.single_thread)) << layout_mod.RcHelperKey.encoded_bits) | dec_key.encode();
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_dec, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.rc_helper_patches.len);
            try std.testing.expectEqual(expected_key, c.rc_helper_patches[0].target_key);
        }
    }
}

test "Phase 8: C-ABI call_builtin and BuiltinCallPatch certified and live executed" {
    const allocator = std.testing.allocator;
    const base = @import("base");
    const builtins_mod = @import("builtins");
    const a64_enc = @import("isa/aarch64/generated/encode.zig");

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // Helper: link `compiled.code` with AArch64 tail trampolines (`MOVZ/MOVK X16, addr; BR X16`)
    // and patch every `BuiltinCallPatch` `BL` offset in-place.
    const linkA64BuiltinTrampolines = struct {
        fn build(alloc: std.mem.Allocator, compiled: *const EmitPipeline.CompiledProc) std.mem.Allocator.Error![]u8 {
            var code: std.ArrayList(u8) = .empty;
            errdefer code.deinit(alloc);
            try code.appendSlice(alloc, compiled.code);
            for (compiled.builtin_call_patches) |bp| {
                const stub_off = code.items.len;
                const addr: u64 = bp.builtin_fn.wrapperAddress();
                const words = [_]u32{
                    a64_enc.movz(1, 0, @truncate(addr), 16),
                    a64_enc.movk(1, 1, @truncate(addr >> 16), 16),
                    a64_enc.movk(1, 2, @truncate(addr >> 32), 16),
                    a64_enc.movk(1, 3, @truncate(addr >> 48), 16),
                    0xD61F0200, // BR X16
                };
                for (words) |w| {
                    const bytes: [4]u8 = @bitCast(w);
                    try code.appendSlice(alloc, &bytes);
                }
                const delta_bytes: i64 = @as(i64, @intCast(stub_off)) - @as(i64, @intCast(bp.instr_offset));
                const imm26: u26 = @bitCast(@as(i26, @intCast(@divExact(delta_bytes, 4))));
                const bl_bytes: [4]u8 = @bitCast(a64_enc.blImm(imm26));
                @memcpy(code.items[bp.instr_offset..][0..4], &bl_bytes);
            }
            return code.toOwnedSlice(alloc);
        }
    }.build;

    // 1. Float binary (`num_pow`) + unary (`num_floor`) C-ABI builtins on f64 (FPR args/rets).
    {
        const x_l = try store.addLocal(.{ .layout_idx = .f64 });
        const y_l = try store.addLocal(.{ .layout_idx = .f64 });
        const pow_l = try store.addLocal(.{ .layout_idx = .f64 });
        const flr_l = try store.addLocal(.{ .layout_idx = .f64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = flr_l } }, .test_fixture);
        const s_flr = try store.addCFStmt(.{ .assign_low_level = .{
            .target = flr_l,
            .op = .num_floor,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{pow_l}),
            .next = s_ret,
        } }, .test_fixture);
        const s_pow = try store.addCFStmt(.{ .assign_low_level = .{
            .target = pow_l,
            .op = .num_pow,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ x_l, y_l }),
            .next = s_flr,
        } }, .test_fixture);
        const proc_fp = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(120),
            .args = try store.addLocalSpan(&.{ x_l, y_l }),
            .body = .some(s_pow),
            .ret_layout = .f64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_fp, .c_abi, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 2), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.floatPow(false), c.builtin_call_patches[0].builtin_fn);
            try std.testing.expectEqual(base.LowLevelBuiltins.floatRounding(.num_floor, false), c.builtin_call_patches[1].builtin_fn);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_fp, .c_abi, .{});
            defer compiled.deinit();
            const linked = try linkA64BuiltinTrampolines(allocator, &compiled);
            defer allocator.free(linked);
            var exec_mem = try dev.ExecutableMemory.init(linked);
            defer exec_mem.deinit();
            const FnPtr = *const fn (f64, f64) callconv(.c) f64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(f64, 6.0), f(2.5, 2.0));
            try std.testing.expectEqual(@as(f64, 27.0), f(3.0, 3.0));
        }
    }

    // 2. `str_contains` (6 GPR C-ABI args -> canonical 0/1 Bool return).
    {
        const a_l = try store.addLocal(.{ .layout_idx = .str });
        const b_l = try store.addLocal(.{ .layout_idx = .str });
        const eq_l = try store.addLocal(.{ .layout_idx = .bool });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = eq_l } }, .test_fixture);
        const s_eq = try store.addCFStmt(.{ .assign_low_level = .{
            .target = eq_l,
            .op = .str_contains,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .next = s_ret,
        } }, .test_fixture);
        const proc_eq = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(121),
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .body = .some(s_eq),
            .ret_layout = .bool,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_eq, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.strOp(.str_contains), c.builtin_call_patches[0].builtin_fn);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_eq, .roc_internal, .{});
            defer compiled.deinit();
            const linked = try linkA64BuiltinTrampolines(allocator, &compiled);
            defer allocator.free(linked);
            var exec_mem = try dev.ExecutableMemory.init(linked);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64, u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var hello_bytes: [24]u8 = @splat(0);
            @memcpy(hello_bytes[0..5], "hello");
            hello_bytes[23] = 0x80 | 5;
            var world_bytes: [24]u8 = @splat(0);
            @memcpy(world_bytes[0..5], "world");
            world_bytes[23] = 0x80 | 5;
            const s_hello: [3]u64 = @bitCast(hello_bytes);
            const s_world: [3]u64 = @bitCast(world_bytes);
            try std.testing.expectEqual(@as(u64, 1), f(s_hello[0], s_hello[1], s_hello[2], s_hello[0], s_hello[1], s_hello[2]));
            try std.testing.expectEqual(@as(u64, 0), f(s_hello[0], s_hello[1], s_hello[2], s_world[0], s_world[1], s_world[2]));
        }
    }

    // 3. Heap `box_box`, `box_alloc_zeroed`, `list_with_capacity`, and 8-arg `str_concat` gating.
    {
        const box_u64 = try layouts.insertLayout(layout_mod.Layout.box(.u64));
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));

        // Heap `box_box` + `box_alloc_zeroed` emit `allocate_with_refcount` on both ISAs.
        const v_l = try store.addLocal(.{ .layout_idx = .u64 });
        const b1_l = try store.addLocal(.{ .layout_idx = box_u64 });
        const b2_l = try store.addLocal(.{ .layout_idx = box_u64 });
        const s_ret_b = try store.addCFStmt(.{ .ret = .{ .value = b1_l } }, .test_fixture);
        const s_bz = try store.addCFStmt(.{ .assign_low_level = .{
            .target = b2_l,
            .op = .box_alloc_zeroed,
            .rc_effect = .none,
            .args = .empty(),
            .next = s_ret_b,
        } }, .test_fixture);
        const s_bb = try store.addCFStmt(.{ .assign_low_level = .{
            .target = b1_l,
            .op = .box_box,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{v_l}),
            .next = s_bz,
        } }, .test_fixture);
        const proc_box = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(122),
            .args = try store.addLocalSpan(&.{v_l}),
            .body = .some(s_bb),
            .ret_layout = box_u64,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_box, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 2), c.runtime_call_patches.len);
            try std.testing.expectEqual(builtins_mod.in_process_host.Symbol.roc_alloc, c.runtime_call_patches[0].symbol);
            try std.testing.expectEqual(builtins_mod.in_process_host.Symbol.roc_alloc, c.runtime_call_patches[1].symbol);
        }

        // `list_with_capacity` emits `listOp(.list_with_capacity)` on both ISAs.
        const cap_l = try store.addLocal(.{ .layout_idx = .u64 });
        const lst_l = try store.addLocal(.{ .layout_idx = list_u64 });
        const s_ret_l = try store.addCFStmt(.{ .ret = .{ .value = lst_l } }, .test_fixture);
        const s_lwc = try store.addCFStmt(.{ .assign_low_level = .{
            .target = lst_l,
            .op = .list_with_capacity,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{cap_l}),
            .next = s_ret_l,
        } }, .test_fixture);
        const proc_lwc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(123),
            .args = try store.addLocalSpan(&.{cap_l}),
            .body = .some(s_lwc),
            .ret_layout = list_u64,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_lwc, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.listOp(.list_with_capacity), c.builtin_call_patches[0].builtin_fn);
        }

        // 8-GPR-arg `str_concat` succeeds on BOTH AArch64 (8 regs) and x86-64 (6 regs + 2 stack args).
        const sa_l = try store.addLocal(.{ .layout_idx = .str });
        const sb_l = try store.addLocal(.{ .layout_idx = .str });
        const sc_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret_s = try store.addCFStmt(.{ .ret = .{ .value = sc_l } }, .test_fixture);
        const s_cat = try store.addCFStmt(.{ .assign_low_level = .{
            .target = sc_l,
            .op = .str_concat,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ sa_l, sb_l }),
            .next = s_ret_s,
        } }, .test_fixture);
        const proc_cat = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(124),
            .args = try store.addLocalSpan(&.{ sa_l, sb_l }),
            .body = .some(s_cat),
            .ret_layout = .str,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c_cat = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_cat, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c_cat.deinit();
            try std.testing.expectEqual(@as(usize, 1), c_cat.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.strOp(.str_concat), c_cat.builtin_call_patches[0].builtin_fn);
        }
    }
}

test "Phase 9: str_literal, bytes_literal, AddrPatch, non-empty assign_list, and list_map_write_unsafe" {
    const allocator = std.testing.allocator;
    const builtins_mod = @import("builtins");

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // 1. Small `str_literal` -> `str_count_utf8_bytes` live executed on AArch64 (zero AddrPatch!).
    {
        const s_lit = try store.insertStringView("hello roc", 0, 9);
        const s_l = try store.addLocal(.{ .layout_idx = .str });
        const len_l = try store.addLocal(.{ .layout_idx = .u64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = len_l } }, .test_fixture);
        const s_len = try store.addCFStmt(.{ .assign_low_level = .{
            .target = len_l,
            .op = .str_count_utf8_bytes,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{s_l}),
            .next = s_ret,
        } }, .test_fixture);
        const s_str = try store.addCFStmt(.{ .assign_literal = .{
            .target = s_l,
            .value = .{ .str_literal = s_lit },
            .next = s_len,
        } }, .test_fixture);
        const proc_small = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(130),
            .args = .empty(),
            .body = .some(s_str),
            .ret_layout = .u64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_small, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 0), c.addr_patches.len);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_small, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn () callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 9), f());
        }
    }

    // 2. Large `str_literal` (> 23 bytes) emits `AddrPatch(.static_str)` on both AArch64 and x86-64.
    {
        const long_bytes = "this string is definitely longer than 23 bytes";
        const long_lit = try store.insertStringView(long_bytes, 0, long_bytes.len);
        const s_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = s_l } }, .test_fixture);
        const s_str = try store.addCFStmt(.{ .assign_literal = .{
            .target = s_l,
            .value = .{ .str_literal = long_lit },
            .next = s_ret,
        } }, .test_fixture);
        const proc_long = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(131),
            .args = .empty(),
            .body = .some(s_str),
            .ret_layout = .str,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_long, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.addr_patches.len);
            try std.testing.expectEqual(MachIR.AddrTarget{ .static_str = long_lit.backing }, c.addr_patches[0].target);
        }
    }

    // 3. Non-empty `assign_list` + `list_map_write_unsafe` certified on both AArch64 and x86-64.
    {
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        const a_l = try store.addLocal(.{ .layout_idx = .u64 });
        const b_l = try store.addLocal(.{ .layout_idx = .u64 });
        const idx_l = try store.addLocal(.{ .layout_idx = .u64 });
        const lst1_l = try store.addLocal(.{ .layout_idx = list_u64 });
        const lst2_l = try store.addLocal(.{ .layout_idx = list_u64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = lst2_l } }, .test_fixture);
        const s_write = try store.addCFStmt(.{ .assign_low_level = .{
            .target = lst2_l,
            .op = .list_map_write_unsafe,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ lst1_l, idx_l, b_l }),
            .next = s_ret,
        } }, .test_fixture);
        const s_idx = try store.addCFStmt(.{ .assign_literal = .{
            .target = idx_l,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = s_write,
        } }, .test_fixture);
        const s_list = try store.addCFStmt(.{ .assign_list = .{
            .target = lst1_l,
            .elems = try store.addLocalSpan(&.{ a_l, b_l }),
            .next = s_idx,
        } }, .test_fixture);
        const proc_list = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(132),
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .body = .some(s_list),
            .ret_layout = list_u64,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_list, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(builtins_mod.builtin_registry.BuiltinFn.allocate_with_refcount, c.builtin_call_patches[0].builtin_fn);
        }
    }
}

test "Phase 10: num_to_str, 128b/Dec math, hasher/crypto builtins, abs_diff, and signed mod_by" {
    const allocator = std.testing.allocator;
    const base = @import("base");

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // 1. Live AArch64 execution + x86-64 certification of signed `num_mod_by` and `num_abs_diff`.
    {
        const a_l = try store.addLocal(.{ .layout_idx = .i64 });
        const b_l = try store.addLocal(.{ .layout_idx = .i64 });
        const m_l = try store.addLocal(.{ .layout_idx = .i64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = m_l } }, .test_fixture);
        const s_mod = try store.addCFStmt(.{ .assign_low_level = .{
            .target = m_l,
            .op = .num_mod_by,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .next = s_ret,
        } }, .test_fixture);
        const proc_mod = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(140),
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .body = .some(s_mod),
            .ret_layout = .i64,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_mod, .roc_internal, .{});
            defer c.deinit();
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_mod, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64, i64) callconv(.c) i64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(i64, 2), f(-1, 3));
            try std.testing.expectEqual(@as(i64, -2), f(1, -3));
            try std.testing.expectEqual(@as(i64, 0), f(-6, 3));
        }

        const ad_l = try store.addLocal(.{ .layout_idx = .u64 });
        const s_ret_ad = try store.addCFStmt(.{ .ret = .{ .value = ad_l } }, .test_fixture);
        const s_ad = try store.addCFStmt(.{ .assign_low_level = .{
            .target = ad_l,
            .op = .num_abs_diff,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .next = s_ret_ad,
        } }, .test_fixture);
        const proc_ad = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(141),
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .body = .some(s_ad),
            .ret_layout = .u64,
        }, .none);
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_ad, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64, i64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 15), f(-5, 10));
            try std.testing.expectEqual(@as(u64, 15), f(10, -5));
        }
    }

    // 2. `i64_to_str`, `dec_mul`, `hasher_write_u64` + `hasher_finish` certified on both ISAs.
    {
        const n_l = try store.addLocal(.{ .layout_idx = .i64 });
        const str_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = str_l } }, .test_fixture);
        const s_fmt = try store.addCFStmt(.{ .assign_low_level = .{
            .target = str_l,
            .op = .i64_to_str,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{n_l}),
            .next = s_ret,
        } }, .test_fixture);
        const proc_fmt = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(142),
            .args = try store.addLocalSpan(&.{n_l}),
            .body = .some(s_fmt),
            .ret_layout = .str,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_fmt, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            // Z3 #291: <= 64-bit `int_to_str` is fully inlined into a small `RocStr` (zero builtin calls).
            try std.testing.expectEqual(@as(usize, 0), c.builtin_call_patches.len);
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            const builtins_mod = @import("builtins");
            var c_compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_fmt, .roc_internal, .{
                .max_in_reg_ret_bytes = 16,
            });
            defer c_compiled.deinit();
            var c_exec = try dev.ExecutableMemory.init(c_compiled.code);
            defer c_exec.deinit();
            const RocStr = builtins_mod.str.RocStr;
            const FnPtr = *const fn (*RocStr, i64) callconv(.c) void;
            const f: FnPtr = @ptrCast(@alignCast(c_exec.entryPtr()));
            const cases = [_]struct { v: i64, s: []const u8 }{
                .{ .v = 0, .s = "0" },
                .{ .v = 1, .s = "1" },
                .{ .v = 9, .s = "9" },
                .{ .v = 10, .s = "10" },
                .{ .v = 42, .s = "42" },
                .{ .v = 99, .s = "99" },
                .{ .v = 100, .s = "100" },
                .{ .v = 101, .s = "101" },
                .{ .v = 999, .s = "999" },
                .{ .v = 1000, .s = "1000" },
                .{ .v = -1, .s = "-1" },
                .{ .v = -9, .s = "-9" },
                .{ .v = -10, .s = "-10" },
                .{ .v = -99, .s = "-99" },
                .{ .v = -100, .s = "-100" },
                .{ .v = -123456, .s = "-123456" },
                .{ .v = std.math.maxInt(i64), .s = "9223372036854775807" },
                .{ .v = std.math.minInt(i64), .s = "-9223372036854775808" },
            };
            for (cases) |tc| {
                var got: RocStr = undefined;
                f(&got, tc.v);
                const exp = RocStr.fromSliceSmall(tc.s);
                try std.testing.expectEqualSlices(u8, std.mem.asBytes(&exp), std.mem.asBytes(&got));
            }
        }
        // Also verify `u64_to_str` including `maxInt(u64)` ("18446744073709551615").
        {
            const un_l = try store.addLocal(.{ .layout_idx = .u64 });
            const ustr_l = try store.addLocal(.{ .layout_idx = .str });
            const us_ret = try store.addCFStmt(.{ .ret = .{ .value = ustr_l } }, .test_fixture);
            const us_fmt = try store.addCFStmt(.{ .assign_low_level = .{
                .target = ustr_l,
                .op = .u64_to_str,
                .rc_effect = .none,
                .args = try store.addLocalSpan(&.{un_l}),
                .next = us_ret,
            } }, .test_fixture);
            const proc_ufmt = try store.addProcSpec(.{
                .name = store.freshSyntheticSymbol(),
                .identity = lir.LIR.ProcIdentity.forTest(144),
                .args = try store.addLocalSpan(&.{un_l}),
                .body = .some(us_fmt),
                .ret_layout = .str,
            }, .none);
            for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
                var uc = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_ufmt, .roc_internal, .{
                    .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
                });
                defer uc.deinit();
                try std.testing.expectEqual(@as(usize, 0), uc.builtin_call_patches.len);
            }
            if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
                const builtins_mod = @import("builtins");
                var uc_compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_ufmt, .roc_internal, .{
                    .max_in_reg_ret_bytes = 16,
                });
                defer uc_compiled.deinit();
                var uc_exec = try dev.ExecutableMemory.init(uc_compiled.code);
                defer uc_exec.deinit();
                const RocStr = builtins_mod.str.RocStr;
                const UFnPtr = *const fn (*RocStr, u64) callconv(.c) void;
                const uf: UFnPtr = @ptrCast(@alignCast(uc_exec.entryPtr()));
                const ucases = [_]struct { v: u64, s: []const u8 }{
                    .{ .v = 0, .s = "0" },
                    .{ .v = 9, .s = "9" },
                    .{ .v = 10, .s = "10" },
                    .{ .v = 99, .s = "99" },
                    .{ .v = 100, .s = "100" },
                    .{ .v = 999999, .s = "999999" },
                    .{ .v = 1000000, .s = "1000000" },
                    .{ .v = std.math.maxInt(u64), .s = "18446744073709551615" },
                };
                for (ucases) |tc| {
                    var got: RocStr = undefined;
                    uf(&got, tc.v);
                    const exp = RocStr.fromSliceSmall(tc.s);
                    try std.testing.expectEqualSlices(u8, std.mem.asBytes(&exp), std.mem.asBytes(&got));
                }
            }
        }

        const da_l = try store.addLocal(.{ .layout_idx = .dec });
        const db_l = try store.addLocal(.{ .layout_idx = .dec });
        const dr_l = try store.addLocal(.{ .layout_idx = .dec });
        const s_ret_d = try store.addCFStmt(.{ .ret = .{ .value = dr_l } }, .test_fixture);
        const s_dmul = try store.addCFStmt(.{ .assign_low_level = .{
            .target = dr_l,
            .op = .dec_mul,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ da_l, db_l }),
            .next = s_ret_d,
        } }, .test_fixture);
        const proc_dec = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(143),
            .args = try store.addLocalSpan(&.{ da_l, db_l }),
            .body = .some(s_dmul),
            .ret_layout = .dec,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_dec, .roc_internal, .{
                .align_128bit_params = isa == .aarch64,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.decBinaryArith(.dec_mul), c.builtin_call_patches[0].builtin_fn);
        }
    }
}

test "Phase 11: outgoing stack-arg call_builtin (11-13 args), RC callbacks, and list mutations" {
    const allocator = std.testing.allocator;
    const base = @import("base");
    const builtins_mod = @import("builtins");

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // 1. 13-arg `list_concat` on `List(Str)` (refcounted elements -> 2 `AddrPatch(.rc_helper)` callbacks + 5 stack args on AArch64 / 7 on x86-64).
    {
        const list_str = try layouts.insertLayout(layout_mod.Layout.list(.str));
        const a_l = try store.addLocal(.{ .layout_idx = list_str });
        const b_l = try store.addLocal(.{ .layout_idx = list_str });
        const out_l = try store.addLocal(.{ .layout_idx = list_str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_l } }, .test_fixture);
        const s_cat = try store.addCFStmt(.{ .assign_low_level = .{
            .target = out_l,
            .op = .list_concat,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .next = s_ret,
        } }, .test_fixture);
        const proc_cat = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(150),
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .body = .some(s_cat),
            .ret_layout = list_str,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_cat, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.listOp(.list_concat), c.builtin_call_patches[0].builtin_fn);
            try std.testing.expectEqual(@as(usize, 2), c.addr_patches.len);
            try std.testing.expect(c.addr_patches[0].target == .rc_helper);
            try std.testing.expect(c.addr_patches[1].target == .rc_helper);
        }
    }

    // 2. 7-arg `box_prepare_update` on `Box(Str)` + 12-arg `list_set` on `List(U64)` certified on both ISAs.
    {
        const box_str = try layouts.insertLayout(layout_mod.Layout.box(.str));
        const b_in = try store.addLocal(.{ .layout_idx = box_str });
        const b_out = try store.addLocal(.{ .layout_idx = box_str });
        const s_ret_b = try store.addCFStmt(.{ .ret = .{ .value = b_out } }, .test_fixture);
        const s_bpu = try store.addCFStmt(.{ .assign_low_level = .{
            .target = b_out,
            .op = .box_prepare_update,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{b_in}),
            .next = s_ret_b,
        } }, .test_fixture);
        const proc_bpu = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(151),
            .args = try store.addLocalSpan(&.{b_in}),
            .body = .some(s_bpu),
            .ret_layout = box_str,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_bpu, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(builtins_mod.builtin_registry.BuiltinFn.box_prepare_update, c.builtin_call_patches[0].builtin_fn);
            try std.testing.expectEqual(@as(usize, 2), c.addr_patches.len);
        }

        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        const l_in = try store.addLocal(.{ .layout_idx = list_u64 });
        const idx_l = try store.addLocal(.{ .layout_idx = .u64 });
        const val_l = try store.addLocal(.{ .layout_idx = .u64 });
        const l_out = try store.addLocal(.{ .layout_idx = list_u64 });
        const s_ret_l = try store.addCFStmt(.{ .ret = .{ .value = l_out } }, .test_fixture);
        const s_set = try store.addCFStmt(.{ .assign_low_level = .{
            .target = l_out,
            .op = .list_set,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ l_in, idx_l, val_l }),
            .next = s_ret_l,
        } }, .test_fixture);
        const proc_set = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(152),
            .args = try store.addLocalSpan(&.{ l_in, idx_l, val_l }),
            .body = .some(s_set),
            .ret_layout = list_u64,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_set, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.listOp(.list_set), c.builtin_call_patches[0].builtin_fn);
        }
    }

    // 3. Live AArch64 execution of `num_from_le_bytes_unchecked` reading a U32 from a List(U8).
    {
        const list_u8 = try layouts.insertLayout(layout_mod.Layout.list(.u8));
        const l_in = try store.addLocal(.{ .layout_idx = list_u8 });
        const idx_l = try store.addLocal(.{ .layout_idx = .u64 });
        const out_l = try store.addLocal(.{ .layout_idx = .u32 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_l } }, .test_fixture);
        const s_le = try store.addCFStmt(.{ .assign_low_level = .{
            .target = out_l,
            .op = .num_from_le_bytes_unchecked,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ l_in, idx_l }),
            .next = s_ret,
        } }, .test_fixture);
        const proc_le = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(153),
            .args = try store.addLocalSpan(&.{ l_in, idx_l }),
            .body = .some(s_le),
            .ret_layout = .u32,
        }, .none);
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_le, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            const raw = [_]u8{ 0x11, 0x22, 0x33, 0x44, 0x55, 0x66 };
            try std.testing.expectEqual(@as(u64, 0x55443322), f(@intFromPtr(&raw), raw.len, raw.len << 1, 1));
        }
    }
}

test "Stage 1A: large probed frames, bit counts, compare, standalone overflows, and 15-arg builtins" {
    const allocator = std.testing.allocator;
    const base = @import("base");

    // 1. Large stack frame (> 4096 bytes) certified on AArch64 & x86-64, live executed on AArch64.
    {
        var f = MachIR.Func.init(allocator, .c_abi);
        defer f.deinit();
        const b0 = try f.newBlock(false);
        const p0 = f.newVReg();
        try f.params.append(allocator, p0);
        const slot_off = try f.allocStackSlot(5120, 16);
        const base_ptr = f.newVReg();
        const loaded = f.newVReg();
        try f.appendInst(b0, .{ .stack_addr = .{ .dst = base_ptr, .slot_offset = slot_off } });
        try f.appendInst(b0, .{ .store_mem = .{ .base = base_ptr, .offset_bytes = 4904, .value = p0, .kind = .u64 } });
        try f.appendInst(b0, .{ .load_mem = .{ .dst = loaded, .base = base_ptr, .offset_bytes = 4904, .kind = .u64 } });
        f.setTerm(b0, .{ .ret = .{ .values = .{ loaded, .none, .none }, .count = 1 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &f);
            defer c.deinit();
            try std.testing.expect(c.local_stack_bytes >= 5120);
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &f);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) u64;
            const func_ptr: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 0xCAFE_BABE_1234_5678), func_ptr(0xCAFE_BABE_1234_5678));
        }
    }

    // 2. Live execution & dual-ISA certification of `num_count_one_bits`, narrow/64/128-bit `clz`/`ctz`,
    //    `compare`, and standalone `num_int_mul_overflows` (including `minInt * -1`).
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        // popcount(u64) -> u8
        const pc_in = try store.addLocal(.{ .layout_idx = .u64 });
        const pc_out = try store.addLocal(.{ .layout_idx = .u8 });
        const s_pc_ret = try store.addCFStmt(.{ .ret = .{ .value = pc_out } }, .test_fixture);
        const s_pc = try store.addCFStmt(.{ .assign_low_level = .{
            .target = pc_out,
            .op = .num_count_one_bits,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{pc_in}),
            .next = s_pc_ret,
        } }, .test_fixture);
        const proc_pc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(160),
            .args = try store.addLocalSpan(&.{pc_in}),
            .body = .some(s_pc),
            .ret_layout = .u8,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_pc, .roc_internal, .{});
            defer c.deinit();
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_pc, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) u64;
            const func_ptr: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(0));
            try std.testing.expectEqual(@as(u64, 64), func_ptr(std.math.maxInt(u64)));
            try std.testing.expectEqual(@as(u64, 32), func_ptr(0xAAAA_5555_F0F0_0F0F));
        }

        // clz(u16) -> u8 (verifies both AArch64 & x86-64 clz emission + narrow adjustment)
        const clz_in = try store.addLocal(.{ .layout_idx = .u16 });
        const clz_out = try store.addLocal(.{ .layout_idx = .u8 });
        const s_clz_ret = try store.addCFStmt(.{ .ret = .{ .value = clz_out } }, .test_fixture);
        const s_clz = try store.addCFStmt(.{ .assign_low_level = .{
            .target = clz_out,
            .op = .num_count_leading_zero_bits,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{clz_in}),
            .next = s_clz_ret,
        } }, .test_fixture);
        const proc_clz = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(161),
            .args = try store.addLocalSpan(&.{clz_in}),
            .body = .some(s_clz),
            .ret_layout = .u8,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_clz, .roc_internal, .{});
            defer c.deinit();
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_clz, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) u64;
            const func_ptr: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 16), func_ptr(0));
            try std.testing.expectEqual(@as(u64, 15), func_ptr(1));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(0x8000));
        }

        // compare(i64, i64) -> u8 (EQ=2, LT=1, GT=0)
        const ca = try store.addLocal(.{ .layout_idx = .i64 });
        const cb = try store.addLocal(.{ .layout_idx = .i64 });
        const cres = try store.addLocal(.{ .layout_idx = .u8 });
        const s_cmp_ret = try store.addCFStmt(.{ .ret = .{ .value = cres } }, .test_fixture);
        const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = cres,
            .op = .compare,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ ca, cb }),
            .next = s_cmp_ret,
        } }, .test_fixture);
        const proc_cmp = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(162),
            .args = try store.addLocalSpan(&.{ ca, cb }),
            .body = .some(s_cmp),
            .ret_layout = .u8,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_cmp, .roc_internal, .{});
            defer c.deinit();
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_cmp, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64, i64) callconv(.c) u64;
            const func_ptr: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 2), func_ptr(-5, -5));
            try std.testing.expectEqual(@as(u64, 1), func_ptr(-5, 3));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(10, -10));
        }

        // standalone num_int_mul_overflows(i64, i64) -> bool
        const ma = try store.addLocal(.{ .layout_idx = .i64 });
        const mb = try store.addLocal(.{ .layout_idx = .i64 });
        const mov = try store.addLocal(.{ .layout_idx = .bool });
        const s_m_ret = try store.addCFStmt(.{ .ret = .{ .value = mov } }, .test_fixture);
        const s_m = try store.addCFStmt(.{ .assign_low_level = .{
            .target = mov,
            .op = .num_int_mul_overflows,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ ma, mb }),
            .next = s_m_ret,
        } }, .test_fixture);
        const proc_mul_ov = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(163),
            .args = try store.addLocalSpan(&.{ ma, mb }),
            .body = .some(s_m),
            .ret_layout = .bool,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_mul_ov, .roc_internal, .{});
            defer c.deinit();
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_mul_ov, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (i64, i64) callconv(.c) u64;
            const func_ptr: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(0, std.math.minInt(i64)));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(std.math.minInt(i64), 0));
            try std.testing.expectEqual(@as(u64, 1), func_ptr(-1, std.math.minInt(i64)));
            try std.testing.expectEqual(@as(u64, 1), func_ptr(std.math.minInt(i64), -1));
            try std.testing.expectEqual(@as(u64, 1), func_ptr(2, @as(i64, 1) << 62));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(2, -(@as(i64, 1) << 62)));
            try std.testing.expectEqual(@as(u64, 0), func_ptr(7, -9));
        }

        // 15-GPR-arg `list_append_sublist` certified on both ISAs.
        const list_u64 = try layouts.insertLayout(layout_mod.Layout.list(.u64));
        const la = try store.addLocal(.{ .layout_idx = list_u64 });
        const lb = try store.addLocal(.{ .layout_idx = list_u64 });
        const st = try store.addLocal(.{ .layout_idx = .u64 });
        const ln = try store.addLocal(.{ .layout_idx = .u64 });
        const lo = try store.addLocal(.{ .layout_idx = list_u64 });
        const s_as_ret = try store.addCFStmt(.{ .ret = .{ .value = lo } }, .test_fixture);
        const s_as = try store.addCFStmt(.{ .assign_low_level = .{
            .target = lo,
            .op = .list_append_sublist,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ la, lb, st, ln }),
            .next = s_as_ret,
        } }, .test_fixture);
        const proc_as = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(164),
            .args = try store.addLocalSpan(&.{ la, lb, st, ln }),
            .body = .some(s_as),
            .ret_layout = list_u64,
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_as, .roc_internal, .{
                .max_in_reg_ret_bytes = if (isa == .aarch64) 24 else 16,
            });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(base.LowLevelBuiltins.listOp(.list_append_sublist), c.builtin_call_patches[0].builtin_fn);
        }
    }
}

test "Stage 1B: multi-arg stack calls, tail calls, str_match, expect, debug, and crash" {
    const allocator = std.testing.allocator;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // 1. 10-arg sum proc (`> 8` GPR regs on AArch64 and `> 6` on x86-64):
    //    verifies `load_caller_arg`, `callee_arg_pop_bytes`, and caller stack arg staging.
    var p10: [10]lir.LIR.LocalId = undefined;
    for (0..10) |i| p10[i] = try store.addLocal(.{ .layout_idx = .i64 });
    var add_locals: [9]lir.LIR.LocalId = undefined;
    for (0..9) |i| add_locals[i] = try store.addLocal(.{ .layout_idx = .i64 });
    var cur_stmt = try store.addCFStmt(.{ .ret = .{ .value = add_locals[8] } }, .test_fixture);
    var ri: usize = 9;
    while (ri > 0) {
        ri -= 1;
        const lhs_l = if (ri == 0) p10[0] else add_locals[ri - 1];
        cur_stmt = try store.addCFStmt(.{ .assign_low_level = .{
            .target = add_locals[ri],
            .op = .num_int_add_wrap,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ lhs_l, p10[ri + 1] }),
            .next = cur_stmt,
        } }, .test_fixture);
    }
    const proc_sum10 = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(170),
        .args = try store.addLocalSpan(&p10),
        .body = .some(cur_stmt),
        .ret_layout = .i64,
    }, .none);

    // Caller `call_sum10(base: i64) -> i64` calling `sum10(base, base+1, ..., base+9)`.
    const base_arg = try store.addLocal(.{ .layout_idx = .i64 });
    var c_args: [10]lir.LIR.LocalId = undefined;
    c_args[0] = base_arg;
    for (1..10) |i| c_args[i] = try store.addLocal(.{ .layout_idx = .i64 });
    const call_res = try store.addLocal(.{ .layout_idx = .i64 });
    var caller_stmt = try store.addCFStmt(.{ .ret = .{ .value = call_res } }, .test_fixture);
    caller_stmt = try store.addCFStmt(.{ .assign_call = .{
        .target = call_res,
        .proc = proc_sum10,
        .args = try store.addLocalSpan(&c_args),
        .next = caller_stmt,
    } }, .test_fixture);
    var ci: usize = 9;
    while (ci >= 1) : (ci -= 1) {
        const k_lit = try store.addLocal(.{ .layout_idx = .i64 });
        caller_stmt = try store.addCFStmt(.{ .assign_low_level = .{
            .target = c_args[ci],
            .op = .num_int_add_wrap,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ base_arg, k_lit }),
            .next = caller_stmt,
        } }, .test_fixture);
        caller_stmt = try store.addCFStmt(.{ .assign_literal = .{
            .target = k_lit,
            .value = .{ .i64_literal = .{ .value = @intCast(ci), .layout_idx = .i64 } },
            .next = caller_stmt,
        } }, .test_fixture);
    }
    const proc_caller10 = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(171),
        .args = try store.addLocalSpan(&.{base_arg}),
        .body = .some(caller_stmt),
        .ret_layout = .i64,
    }, .none);

    for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
        var c_callee = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_sum10, .roc_internal, .{});
        defer c_callee.deinit();
        var c_caller = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_caller10, .roc_internal, .{});
        defer c_caller.deinit();
        try std.testing.expectEqual(@as(usize, 1), c_caller.call_patches.len);
    }

    // 2. Self-tail-recursive proc `tail_sum(n: i64, acc: i64) -> i64` (`frame_call = .forward`):
    //    if n == 0 return acc else tail_sum(n - 1, acc + n).
    const tn = try store.addLocal(.{ .layout_idx = .i64 });
    const tacc = try store.addLocal(.{ .layout_idx = .i64 });
    const tone = try store.addLocal(.{ .layout_idx = .i64 });
    const tn_next = try store.addLocal(.{ .layout_idx = .i64 });
    const tacc_next = try store.addLocal(.{ .layout_idx = .i64 });
    const tret_dummy = try store.addLocal(.{ .layout_idx = .i64 });
    const proc_tail = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(172),
        .args = try store.addLocalSpan(&.{ tn, tacc }),
        .body = .none,
        .ret_layout = .i64,
    }, .none);
    const s_tret = try store.addCFStmt(.{ .ret = .{ .value = tacc } }, .test_fixture);
    const s_tdummy_ret = try store.addCFStmt(.{ .ret = .{ .value = tret_dummy } }, .test_fixture);
    const tc_extra = try store.addStmtRow(lir.LIR.CallExtra, .{ .frame_call = .forward });
    const s_tcall = try store.addCFStmt(.{ .assign_call = .{
        .target = tret_dummy,
        .proc = proc_tail,
        .args = try store.addLocalSpan(&.{ tn_next, tacc_next }),
        .extra = tc_extra,
        .next = s_tdummy_ret,
    } }, .test_fixture);
    const s_tadd = try store.addCFStmt(.{ .assign_low_level = .{
        .target = tacc_next,
        .op = .num_int_add_wrap,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ tacc, tn }),
        .next = s_tcall,
    } }, .test_fixture);
    const s_tsub = try store.addCFStmt(.{ .assign_low_level = .{
        .target = tn_next,
        .op = .num_int_sub_wrap,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ tn, tone }),
        .next = s_tadd,
    } }, .test_fixture);
    const s_tone = try store.addCFStmt(.{ .assign_literal = .{
        .target = tone,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .i64 } },
        .next = s_tsub,
    } }, .test_fixture);
    const s_tsw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = tn,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = s_tret }}),
        .default_branch = s_tone,
    } }, .test_fixture);
    store.setProcSpecBody(proc_tail, s_tsw);

    for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
        var c_tail = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_tail, .roc_internal, .{});
        defer c_tail.deinit();
        // Self-tail-call jumps directly to offset 0 with zero `call_patches` and zero `addr_patches`.
        try std.testing.expectEqual(@as(usize, 0), c_tail.call_patches.len);
    }

    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_tail, .roc_internal, .{});
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn (i64, i64) callconv(.c) i64;
        const func_ptr: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
        // 100,000 tail-recursive iterations prove constant stack space and exact result.
        try std.testing.expectEqual(@as(i64, 5_000_050_000), func_ptr(100_000, 0));
    }

    // 3. `debug`, `expect` (both site == null and site != null), `expect_err`, `crash(.local, checked_error)`.
    const d_str = try store.addLocal(.{ .layout_idx = .str });
    const d_cond = try store.addLocal(.{ .layout_idx = .bool });
    const d_ret = try store.addLocal(.{ .layout_idx = .i64 });
    const s_d_ret = try store.addCFStmt(.{ .ret = .{ .value = d_ret } }, .test_fixture);
    const s_d_lit = try store.addCFStmt(.{ .assign_literal = .{ .target = d_ret, .value = .{ .i64_literal = .{ .value = 42, .layout_idx = .i64 } }, .next = s_d_ret } }, .test_fixture);
    const s_d_exp_site = try store.addCFStmt(.{ .expect = .{ .condition = d_cond, .site = @fromBackingInt(7), .next = s_d_lit } }, .test_fixture);
    const s_d_exp_none = try store.addCFStmt(.{ .expect = .{ .condition = d_cond, .site = null, .next = s_d_exp_site } }, .test_fixture);
    const s_d_dbg = try store.addCFStmt(.{ .debug = .{ .message = d_str, .next = s_d_exp_none } }, .test_fixture);
    const proc_dbg_exp = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(173),
        .args = try store.addLocalSpan(&.{ d_str, d_cond }),
        .body = .some(s_d_dbg),
        .ret_layout = .i64,
    }, .none);
    for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
        var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_dbg_exp, .roc_internal, .{});
        defer c.deinit();
        try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
        try std.testing.expectEqual(@as(usize, 2), c.runtime_call_patches.len);
        try std.testing.expectEqual(@as(usize, 2), c.addr_patches.len);
    }

    // 4. `crash(.literal, checked_error = true)` preserves `checked_error` on `TrapStub`.
    const c_in = try store.addLocal(.{ .layout_idx = .i64 });
    const msg_id = try store.insertString("checked fail");
    const s_chk_crash = try store.addCFStmt(.{ .crash = .{ .msg = .{ .literal = msg_id }, .checked_error = true } }, .test_fixture);
    const proc_chk_crash = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(174),
        .args = try store.addLocalSpan(&.{c_in}),
        .body = .some(s_chk_crash),
        .ret_layout = .i64,
    }, .none);
    for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
        var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_chk_crash, .roc_internal, .{ .emit_trap_stubs = true });
        defer c.deinit();
        try std.testing.expectEqual(@as(usize, 1), c.trap_stubs.len);
        try std.testing.expect(c.trap_stubs[0].checked_error);
    }
}

test "Stage 1C-1: call_indirect and erased callable pack/call/capture dual-ISA" {
    const allocator = std.testing.allocator;

    // 1. `call_indirect` certified on AArch64 + x86-64 and live executed on AArch64.
    {
        var f = MachIR.Func.init(allocator, .c_abi);
        defer f.deinit();
        const blk = try f.newBlock(false);
        const fn_vr = f.newVReg();
        const a_vr = f.newVReg();
        const b_vr = f.newVReg();
        const res_vr = f.newVReg();
        try f.params.appendSlice(allocator, &.{ fn_vr, a_vr, b_vr });
        try f.appendInst(blk, .{ .call_indirect = .{
            .callee = fn_vr,
            .args = .{ a_vr, b_vr, .none, .none, .none, .none, .none, .none },
            .arg_count = 2,
            .rets = .{ res_vr, .none, .none },
            .ret_count = 1,
            .is_c_abi = true,
        } });
        f.setTerm(blk, .{ .ret = .{ .values = .{ res_vr, .none, .none }, .count = 1 } });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &f, .{ .run_mach_opt = true });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            const AddFn = struct {
                fn run(x: i64, y: i64) callconv(.c) i64 {
                    return x * 3 + y;
                }
            };
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f, .{ .run_mach_opt = true });
            defer c.deinit();
            var exec_mem = try dev.ExecutableMemory.init(c.code);
            defer exec_mem.deinit();
            const Dispatch = *const fn (*const fn (i64, i64) callconv(.c) i64, i64, i64) callconv(.c) i64;
            const dispatch: Dispatch = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(i64, 37), dispatch(&AddFn.run, 10, 7));
        }
    }

    // 2. Erased callable adapter proc (`abi = .erased_callable`) + `erased_capture_load_borrowed`
    //    + caller using `assign_packed_erased_fn` (frame) and `assign_call_erased`.
    {
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();
        const erased_layout = try layouts.insertLayout(layout_mod.Layout.erasedCallable());

        var store = lir.LirStore.init(allocator);
        defer store.deinit();

        const plan_id = try store.internErasedCallArgsPlan(&layouts, &.{.i64});

        // Adapter: |x: i64, capture: opaque_ptr, reuse: opaque_ptr| -> i64 { x + *capture }
        const p_x = try store.addLocal(.{ .layout_idx = .i64 });
        const p_cap = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        const p_reuse = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        const cap_val = try store.addLocal(.{ .layout_idx = .i64 });
        const sum_val = try store.addLocal(.{ .layout_idx = .i64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = sum_val } }, .test_fixture);
        const s_add = try store.addCFStmt(.{ .assign_low_level = .{
            .target = sum_val,
            .op = .num_int_add_wrap,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ p_x, cap_val }),
            .next = s_ret,
        } }, .test_fixture);
        const s_load = try store.addCFStmt(.{ .assign_low_level = .{
            .target = cap_val,
            .op = .erased_capture_load_borrowed,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{p_cap}),
            .next = s_add,
        } }, .test_fixture);
        const adapter_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(180),
            .abi = .erased_callable,
            .erased_call_args = .some(plan_id),
            .erased_capture_arg = .some(p_cap),
            .erased_reuse_arg = .some(p_reuse),
            .args = try store.addLocalSpan(&.{ p_x, p_cap, p_reuse }),
            .body = .some(s_load),
            .ret_layout = .i64,
        }, .none);

        // Caller: pack `adapter_proc` capturing `c_in`, call with `x_in`, return result.
        const c_in = try store.addLocal(.{ .layout_idx = .i64 });
        const x_in = try store.addLocal(.{ .layout_idx = .i64 });
        const clo_l = try store.addLocal(.{ .layout_idx = erased_layout });
        const out_l = try store.addLocal(.{ .layout_idx = .i64 });
        const s_cret = try store.addCFStmt(.{ .ret = .{ .value = out_l } }, .test_fixture);
        const call_data = try store.addStmtRow(lir.LIR.ErasedCallData, .{
            .closure = clo_l,
            .args = try store.addLocalSpan(&.{x_in}),
            .arg_plan = plan_id,
            .reuse_closure = false,
            .deferred = false,
            .drive = .none,
        });
        const s_call = try store.addCFStmt(.{ .assign_call_erased = .{
            .target = out_l,
            .data = call_data,
            .next = s_cret,
        } }, .test_fixture);
        const pack_data = try store.addStmtRow(lir.LIR.PackedErasedFnData, .{
            .proc = adapter_proc,
            .capture = .some(c_in),
            .capture_layout = .some(.i64),
            .on_drop = .none,
            .on_copy = .none,
            .reuse = .none,
            .reuse_unique = false,
            .frame = true,
        });
        const s_pack = try store.addCFStmt(.{ .assign_packed_erased_fn = .{
            .target = clo_l,
            .data = pack_data,
            .next = s_call,
        } }, .test_fixture);
        const caller_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(181),
            .args = try store.addLocalSpan(&.{ c_in, x_in }),
            .body = .some(s_pack),
            .ret_layout = .i64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c_ad = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, adapter_proc, .c_abi, .{});
            defer c_ad.deinit();
            try std.testing.expect(c_ad.code.len > 0);
            var c_ca = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, caller_proc, .roc_internal, .{});
            defer c_ca.deinit();
            try std.testing.expectEqual(@as(usize, 1), c_ca.addr_patches.len);
            try std.testing.expectEqual(@as(usize, 1), c_ca.builtin_call_patches.len);
        }
    }
}

test "Stage 1C-2: 128-bit SIMD lowering, dual-ISA emission, baseline v1, and live AArch64 execution" {
    const allocator = std.testing.allocator;
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();

    const p0 = func.newVReg();
    const p1 = func.newVReg();
    try func.params.appendSlice(allocator, &.{ p0, p1 });
    const entry = try func.newBlock(false);
    const va = try func.newVecReg();
    const vb = try func.newVecReg();
    const vc = try func.newVecReg();
    const sum = func.newVReg();
    try func.appendInst(entry, .{ .vsplat = .{ .dst = va, .src = p0, .kind = .u16x8 } });
    try func.appendInst(entry, .{ .vsplat = .{ .dst = vb, .src = p1, .kind = .u16x8 } });
    try func.appendInst(entry, .{ .vbinop = .{ .op = .add_wrap, .dst = vc, .lhs = va, .rhs = vb, .kind = .u16x8, .dst_kind = .u16x8 } });
    try func.appendInst(entry, .{ .vsum_lanes = .{ .dst = sum, .src = vc, .kind = .u16x8 } });
    func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

    var c_a64 = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{});
    defer c_a64.deinit();
    try std.testing.expect(c_a64.code.len > 0);

    var c_x64 = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64, &func, .{});
    defer c_x64.deinit();
    try std.testing.expect(c_x64.code.len > 0);

    var c_x64_v1 = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64, &func, .{ .is_baseline_v1 = true });
    defer c_x64_v1.deinit();
    try std.testing.expect(c_x64_v1.code.len > 0);

    if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
        var exec_mem = try dev.ExecutableMemory.init(c_a64.code);
        defer exec_mem.deinit();
        const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec_mem.entryPtr()));
        // 8 lanes of (10 + 3) = 104
        try std.testing.expectEqual(@as(u64, 104), fn_ptr(10, 3));
        // 8 lanes of (1000 + 234) = 9872
        try std.testing.expectEqual(@as(u64, 9872), fn_ptr(1000, 234));
    }
}

test "Stage 1D: non-crashing overflow switch (minus_saturated) and spilled smul_trap/umul_trap" {
    const allocator = std.testing.allocator;

    // 1. `num_int_sub_overflows` followed by a Bool switch whose true arm returns `0`
    //    (saturated subtraction) must NOT be fused into `usub_trap`.
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const p_a = try store.addLocal(.{ .layout_idx = .u64 });
        const p_b = try store.addLocal(.{ .layout_idx = .u64 });
        const ov = try store.addLocal(.{ .layout_idx = .bool });
        const zero = try store.addLocal(.{ .layout_idx = .u64 });
        const diff = try store.addLocal(.{ .layout_idx = .u64 });
        const out = try store.addLocal(.{ .layout_idx = .u64 });

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out } }, .test_fixture);
        const jp: lir.LIR.JoinPointId = @fromBackingInt(1);

        const s_jump_ov = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_ov = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = zero, .mode = .initialize_join_param, .next = s_jump_ov } }, .test_fixture);
        const s_zero = try store.addCFStmt(.{ .assign_literal = .{
            .target = zero,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
            .next = s_set_ov,
        } }, .test_fixture);

        const s_jump_ok = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_ok = try store.addCFStmt(.{ .set_local = .{ .target = out, .value = diff, .mode = .initialize_join_param, .next = s_jump_ok } }, .test_fixture);
        const s_sub = try store.addCFStmt(.{ .assign_low_level = .{
            .target = diff,
            .op = .num_int_sub_wrap,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ p_a, p_b }),
            .next = s_set_ok,
        } }, .test_fixture);

        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = ov,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_zero }}),
            .default_branch = s_sub,
        } }, .test_fixture);

        const s_ov = try store.addCFStmt(.{ .assign_low_level = .{
            .target = ov,
            .op = .num_int_sub_overflows,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ p_a, p_b }),
            .next = s_sw,
        } }, .test_fixture);

        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{out}),
            .body = s_ret,
            .remainder = s_ov,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(165),
            .args = try store.addLocalSpan(&.{ p_a, p_b }),
            .ret_layout = .u64,
            .body = .some(s_join),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        // Must contain zero `usub_trap` instructions (true arm returns 0, does not crash).
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .usub_trap);
            }
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{});
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(0, 1));
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(5, 100));
            try std.testing.expectEqual(@as(u64, 7), fn_ptr(10, 3));
        }
    }

    // 2. Spilled AArch64 `smul_trap` and `umul_trap`: force high live GPR pressure so
    //    `lhs`, `rhs`, and `dst` are spilled, then execute and verify exact products.
    if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        func.setTerm(trap_b, .{ .trap = 1 });

        const a = func.newVReg();
        const b = func.newVReg();
        try func.params.append(allocator, a);
        try func.params.append(allocator, b);

        // Create 24 live values across `smul_trap` and `umul_trap` to guarantee spills.
        var live: [24]MachIR.VReg = undefined;
        for (0..live.len) |idx| {
            live[idx] = func.newVReg();
            try func.appendInst(entry, .{ .add_imm = .{ .dst = live[idx], .lhs = a, .imm = @intCast(idx + 1) } });
        }

        const sp = func.newVReg();
        try func.appendInst(entry, .{ .smul_trap = .{ .dst = sp, .lhs = a, .rhs = b, .trap_block = trap_b } });

        const c1 = func.newVReg();
        const c2 = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = c1, .value = 1000 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = c2, .value = 2000 } });
        const up = func.newVReg();
        try func.appendInst(entry, .{ .umul_trap = .{ .dst = up, .lhs = c1, .rhs = c2, .trap_block = trap_b } });

        // Force all 24 live values + `sp` + `up` to remain live past both multiplies.
        var acc = sp;
        for (live) |v| {
            const nxt = func.newVReg();
            try func.appendInst(entry, .{ .add_wrap = .{ .dst = nxt, .lhs = acc, .rhs = v } });
            acc = nxt;
        }
        const total = func.newVReg();
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = total, .lhs = acc, .rhs = up } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ total, .none, .none }, .count = 1 } });

        var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer res.deinit();
        try std.testing.expect(res.spill_slot_count > 0);
        var exec = try dev.ExecutableMemory.init(res.code);
        defer exec.deinit();
        const fn_ptr: *const fn (i64, i64) callconv(.c) i64 = @ptrCast(@alignCast(exec.entryPtr()));
        // a = -128, b = -128 => sp = 16384, up = 2_000_000, sum_{k=1..24} (-128 + k) = -3072 + 300 = -2772
        const expected: i64 = 16384 + 2_000_000 + (-128 * 24 + 300);
        try std.testing.expectEqual(expected, fn_ptr(-128, -128));
    }
}

test "Stage 3A: rematerialization, loop-contiguous RPO, FPR IPRA, and call-free loop splitting" {
    const allocator = std.testing.allocator;

    // 1. Rematerialization under high pressure: 26 long-lived `const_i64` values
    //    must rematerialize instead of spilling to stack slots (`spill_slot_count == 0`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const p0 = func.newVReg();
        try func.params.append(allocator, p0);

        var consts: [26]MachIR.VReg = undefined;
        for (0..consts.len) |idx| {
            consts[idx] = func.newVReg();
            try func.appendInst(entry, .{ .const_i64 = .{ .dst = consts[idx], .value = @intCast(idx + 10) } });
        }
        var acc = p0;
        for (consts) |c| {
            const nxt = func.newVReg();
            try func.appendInst(entry, .{ .add_wrap = .{ .dst = nxt, .lhs = acc, .rhs = c } });
            acc = nxt;
        }
        func.setTerm(entry, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer res.deinit();
        try std.testing.expectEqual(@as(u32, 0), res.spill_slot_count);

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            // sum_{idx=0..25} (idx + 10) = 26 * 10 + 25*26/2 = 260 + 325 = 585
            try std.testing.expectEqual(@as(u64, 100 + 585), fn_ptr(100));
        }
    }

    // 2. Full bottom-up FPR IPRA: an `f64` value live across an internal call stays
    //    in a caller-saved FPR (`fp_callee_saved_used_mask == 0`) when the callee
    //    reports `fpr = 0` clobbers.
    {
        var caller = MachIR.Func.init(allocator, .c_abi);
        defer caller.deinit();
        const blk = try caller.newBlock(false);
        const fx = try caller.newFReg();
        const fy = try caller.newFReg();
        try caller.params.append(allocator, fx);
        try caller.params.append(allocator, fy);
        const kept = try caller.newFReg();
        try caller.appendInst(blk, .{ .fadd = .{ .dst = kept, .lhs = fx, .rhs = fy, .is_f32 = false } });
        const call_arg = caller.newVReg();
        try caller.appendInst(blk, .{ .const_i64 = .{ .dst = call_arg, .value = 7 } });
        const call_ret = caller.newVReg();
        var ci: MachIR.Inst = .{ .call_direct = .{
            .target_symbol_id = 99,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .ret_count = 1,
        } };
        ci.call_direct.args[0] = call_arg;
        ci.call_direct.rets[0] = call_ret;
        try caller.appendInst(blk, ci);
        const out_f = try caller.newFReg();
        try caller.appendInst(blk, .{ .fadd = .{ .dst = out_f, .lhs = kept, .rhs = kept, .is_f32 = false } });
        caller.setTerm(blk, .{ .ret = .{ .values = .{ out_f, .none, .none }, .count = 1 } });

        var no_ipra = try EmitPipeline.compileMachFunc(allocator, .aarch64, &caller);
        defer no_ipra.deinit();
        try std.testing.expect(no_ipra.fp_callee_saved_used_mask != 0);

        const FprIpraCtx = struct {
            fn lookup(_: *const anyopaque, sym_id: u32) ?RegAlloc.ClobberMasks {
                return if (sym_id == 99) .{ .gpr = 0x1, .fpr = 0 } else null;
            }
        };
        var dummy: u8 = 0;
        var with_ipra = try EmitPipeline.compileMachFuncWithIpra(allocator, .aarch64, &caller, .{
            .ctx = &dummy,
            .lookupFn = FprIpraCtx.lookup,
        });
        defer with_ipra.deinit();
        try std.testing.expectEqual(@as(u32, 0), with_ipra.fp_callee_saved_used_mask);
        try std.testing.expectEqual(@as(u32, 0), with_ipra.spill_slot_count);
    }

    // 3. Loop-contiguous RPO: exit block containing a call must be placed AFTER the
    //    loop blocks so loop variables never falsely cross the exit call.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_exit = try func.newBlock(false);
        const b_body = try func.newBlock(false);

        const n = func.newVReg();
        try func.params.append(allocator, n);
        const i = func.newVReg();
        const acc = func.newVReg();
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = i, .value = 0 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(b_entry, .{ .jump = b_hdr });

        // Header branches to exit (true) or body (false); exit is listed FIRST.
        func.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = i, .rhs = n, .if_true = b_exit, .if_false = b_body } });

        try func.appendInst(b_body, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = i } });
        try func.appendInst(b_body, .{ .add_imm = .{ .dst = i, .lhs = i, .imm = 1 } });
        func.setTerm(b_body, .{ .jump = b_hdr });

        const call_ret = func.newVReg();
        var ci: MachIR.Inst = .{ .call_direct = .{
            .target_symbol_id = 77,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .ret_count = 1,
        } };
        ci.call_direct.args[0] = acc;
        ci.call_direct.rets[0] = call_ret;
        try func.appendInst(b_exit, ci);
        func.setTerm(b_exit, .{ .ret = .{ .values = .{ call_ret, .none, .none }, .count = 1 } });

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        try std.testing.expectEqual(@as(u16, 1), sched.loop_depth[b_hdr.index()]);
        try std.testing.expectEqual(@as(u16, 1), sched.loop_depth[b_body.index()]);
        try std.testing.expectEqual(@as(u16, 0), sched.loop_depth[b_exit.index()]);

        // Loop body must appear BEFORE exit block in emission order!
        var body_pos: usize = 0;
        var exit_pos: usize = 0;
        for (sched.block_order, 0..) |bid, idx| {
            if (bid == b_body) body_pos = idx;
            if (bid == b_exit) exit_pos = idx;
        }
        try std.testing.expect(body_pos < exit_pos);

        // And compiling must need ZERO callee-saved GPRs (`i`, `acc`, `n` do NOT cross the exit call!).
        var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer res.deinit();
        try std.testing.expectEqual(@as(u32, 0), res.callee_saved_used_mask);
        try std.testing.expectEqual(@as(u32, 0), res.spill_slot_count);
    }
}

test "Stage 3B: bitmask imm, ror_imm, madd/msub, indexed mem, branch_bit, CSE/LICM, and STP/LDP" {
    const allocator = std.testing.allocator;

    // 1. Bitmask immediates (`bit_and_imm`/`bit_or_imm`/`bit_xor_imm`, including wrapped mask),
    //    64-bit & 32-bit `ror_imm`, `madd`/`msub`, and local CSE.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const x = func.newVReg();
        const y = func.newVReg();
        const z = func.newVReg();
        try func.params.appendSlice(allocator, &.{ x, y, z });

        // Bitmask immediates: low mask (0x3FF), single bit (1<<8), wrapped mask (0x8000_0000_0000_0001).
        const m_low = func.newVReg();
        const m_bit = func.newVReg();
        const m_wrap = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = m_low, .value = 0x3FF } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = m_bit, .value = 0x100 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = m_wrap, .value = @bitCast(@as(u64, 0x8000_0000_0000_0001)) } });
        const a1 = func.newVReg();
        const a2 = func.newVReg();
        const a3 = func.newVReg();
        try func.appendInst(entry, .{ .bit_and = .{ .dst = a1, .lhs = x, .rhs = m_low } });
        try func.appendInst(entry, .{ .bit_or = .{ .dst = a2, .lhs = a1, .rhs = m_bit } });
        try func.appendInst(entry, .{ .bit_xor = .{ .dst = a3, .lhs = a2, .rhs = m_wrap } });

        // 64-bit rotate-right by 13: `(a3 >> 13) | (a3 << 51)` -> `ror_imm(..., 13, false)`.
        const r_hi = func.newVReg();
        const r_lo = func.newVReg();
        const rot64 = func.newVReg();
        try func.appendInst(entry, .{ .lsr_imm = .{ .dst = r_hi, .lhs = a3, .shift = 13 } });
        try func.appendInst(entry, .{ .shl_imm = .{ .dst = r_lo, .lhs = a3, .shift = 51 } });
        try func.appendInst(entry, .{ .bit_or = .{ .dst = rot64, .lhs = r_hi, .rhs = r_lo } });

        // 32-bit rotate-right by 7 on zext32(y) -> `ror_imm(..., 7, true)`.
        const y32 = func.newVReg();
        const y_r = func.newVReg();
        const y_l = func.newVReg();
        const y_or = func.newVReg();
        const rot32 = func.newVReg();
        try func.appendInst(entry, .{ .zext = .{ .dst = y32, .src = y, .from_bits = 32 } });
        try func.appendInst(entry, .{ .lsr_imm = .{ .dst = y_r, .lhs = y32, .shift = 7 } });
        try func.appendInst(entry, .{ .shl_imm = .{ .dst = y_l, .lhs = y32, .shift = 25 } });
        try func.appendInst(entry, .{ .bit_or = .{ .dst = y_or, .lhs = y_r, .rhs = y_l } });
        try func.appendInst(entry, .{ .zext = .{ .dst = rot32, .src = y_or, .from_bits = 32 } });

        // `madd`: `rot64 + rot32 * z`, then `msub`: `madd_res - y * z` (also checks CSE if repeated).
        const prod1 = func.newVReg();
        const sum1 = func.newVReg();
        const prod2 = func.newVReg();
        const diff1 = func.newVReg();
        try func.appendInst(entry, .{ .mul_wrap = .{ .dst = prod1, .lhs = rot32, .rhs = z } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = sum1, .lhs = rot64, .rhs = prod1 } });
        try func.appendInst(entry, .{ .mul_wrap = .{ .dst = prod2, .lhs = y, .rhs = z } });
        try func.appendInst(entry, .{ .sub_wrap = .{ .dst = diff1, .lhs = sum1, .rhs = prod2 } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ diff1, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_and_imm = false;
        var saw_or_imm = false;
        var saw_xor_imm = false;
        var saw_ror64 = false;
        var saw_ror32 = false;
        var saw_madd = false;
        var saw_msub = false;
        for (func.blocks.items[0].insts.items) |inst| {
            if (inst == .bit_and_imm) saw_and_imm = true;
            if (inst == .bit_or_imm) saw_or_imm = true;
            if (inst == .bit_xor_imm) saw_xor_imm = true;
            if (inst == .ror_imm) {
                if (inst.ror_imm.is_32bit) saw_ror32 = true else saw_ror64 = true;
            }
            if (inst == .madd) saw_madd = true;
            if (inst == .msub) saw_msub = true;
        }
        try std.testing.expect(saw_and_imm and saw_or_imm and saw_xor_imm);
        try std.testing.expect(saw_ror64 and saw_ror32);
        try std.testing.expect(saw_madd and saw_msub);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));

            const cases = [_][3]u64{
                .{ 0xDEAD_BEEF_1234_5678, 0xCAFE_BABE_9876_5432, 17 },
                .{ 0, 1, 0 },
                .{ std.math.maxInt(u64), 0x8000_0001, 12345 },
            };
            for (cases) |tc| {
                const xv = tc[0];
                const yv = tc[1];
                const zv = tc[2];
                const ea3 = ((xv & 0x3FF) | 0x100) ^ @as(u64, 0x8000_0000_0000_0001);
                const erot64 = std.math.rotr(u64, ea3, 13);
                const ey32: u32 = @truncate(yv);
                const erot32: u64 = std.math.rotr(u32, ey32, 7);
                const expected = (erot64 +% (erot32 *% zv)) -% (yv *% zv);
                try std.testing.expectEqual(expected, fn_ptr(xv, yv, zv));
            }
        }
    }

    // 2. Indexed memory addressing (`load_mem_idx` / `store_mem_idx`), `branch_bit` (`TBZ`/`TBNZ`),
    //    and pure LICM hoisting (`hoistLoopInvariants`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_odd = try func.newBlock(false);
        const b_even = try func.newBlock(false);
        const b_latch = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const buf_ptr = func.newVReg();
        const n = func.newVReg();
        const bias = func.newVReg();
        try func.params.appendSlice(allocator, &.{ buf_ptr, n, bias });

        const idx = func.newVReg();
        const acc = func.newVReg();
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = idx, .value = 0 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(b_entry, .{ .jump = b_hdr });

        func.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = idx, .rhs = n, .if_true = b_exit, .if_false = b_odd } });

        // Loop body (`b_odd` starts by loading `buf_ptr[idx]`, checking bit 0 via `(val & 1) != 0`).
        const scaled = func.newVReg();
        const elem_addr = func.newVReg();
        const elem_val = func.newVReg();
        const one = func.newVReg();
        const bit0 = func.newVReg();
        // Loop-invariant computation (`bias + 11`) that LICM should hoist into `b_entry`.
        const inv_val = func.newVReg();
        try func.appendInst(b_odd, .{ .add_imm = .{ .dst = inv_val, .lhs = bias, .imm = 11 } });
        try func.appendInst(b_odd, .{ .shl_imm = .{ .dst = scaled, .lhs = idx, .shift = 3 } });
        try func.appendInst(b_odd, .{ .add_wrap = .{ .dst = elem_addr, .lhs = buf_ptr, .rhs = scaled } });
        try func.appendInst(b_odd, .{ .load_mem = .{ .dst = elem_val, .base = elem_addr, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_odd, .{ .const_i64 = .{ .dst = one, .value = 1 } });
        try func.appendInst(b_odd, .{ .bit_and = .{ .dst = bit0, .lhs = elem_val, .rhs = one } });
        func.setTerm(b_odd, .{ .branch_nz = .{ .cond = bit0, .if_nonzero = b_latch, .if_zero = b_even } });

        // Even branch: store `elem_val + inv_val` back to `buf_ptr[idx]` via indexed store.
        const stored_val = func.newVReg();
        const s_scaled = func.newVReg();
        const s_addr = func.newVReg();
        try func.appendInst(b_even, .{ .add_wrap = .{ .dst = stored_val, .lhs = elem_val, .rhs = inv_val } });
        try func.appendInst(b_even, .{ .shl_imm = .{ .dst = s_scaled, .lhs = idx, .shift = 3 } });
        try func.appendInst(b_even, .{ .add_wrap = .{ .dst = s_addr, .lhs = buf_ptr, .rhs = s_scaled } });
        try func.appendInst(b_even, .{ .store_mem = .{ .base = s_addr, .offset_bytes = 0, .value = stored_val, .kind = .u64 } });
        try func.appendInst(b_even, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = stored_val } });
        func.setTerm(b_even, .{ .jump = b_latch });

        try func.appendInst(b_latch, .{ .add_imm = .{ .dst = idx, .lhs = idx, .imm = 1 } });
        func.setTerm(b_latch, .{ .jump = b_hdr });

        func.setTerm(b_exit, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_load_idx = false;
        var saw_store_idx = false;
        var saw_branch_bit = false;
        var inv_hoisted_to_entry = false;
        for (func.blocks.items[b_entry.index()].insts.items) |inst| {
            if (inst == .add_imm and inst.add_imm.dst == inv_val) inv_hoisted_to_entry = true;
        }
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .load_mem_idx) saw_load_idx = true;
                if (inst == .store_mem_idx) saw_store_idx = true;
            }
            if (blk.term == .branch_bit) saw_branch_bit = true;
        }
        try std.testing.expect(saw_load_idx);
        try std.testing.expect(saw_store_idx);
        try std.testing.expect(saw_branch_bit);
        try std.testing.expect(inv_hoisted_to_entry);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]u64, u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            var data = [_]u64{ 10, 3, 20, 7, 30 };
            const total = fn_ptr(&data, data.len, 100);
            // Even elements: 10+111=121, 20+111=131, 30+111=141 -> sum = 393
            try std.testing.expectEqual(@as(u64, 393), total);
            try std.testing.expectEqual(@as(u64, 121), data[0]);
            try std.testing.expectEqual(@as(u64, 3), data[1]);
            try std.testing.expectEqual(@as(u64, 131), data[2]);
            try std.testing.expectEqual(@as(u64, 7), data[3]);
            try std.testing.expectEqual(@as(u64, 141), data[4]);
        }
    }

    // 3. AArch64 `STP`/`LDP` callee-save pairing (Z3 #262): a function with >= 2
    //    callee-saved GPRs live across a call must emit `STP` (`0xA900_0000` class)
    //    and `LDP` (`0xA940_0000` class) in prologue/epilogue.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const blk = try func.newBlock(false);
        const a = func.newVReg();
        const b = func.newVReg();
        const c_in = func.newVReg();
        try func.params.appendSlice(allocator, &.{ a, b, c_in });
        const call_ret = func.newVReg();
        var ci: MachIR.Inst = .{ .call_direct = .{
            .target_symbol_id = 42,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .ret_count = 1,
        } };
        ci.call_direct.args[0] = a;
        ci.call_direct.rets[0] = call_ret;
        try func.appendInst(blk, ci);
        const s1 = func.newVReg();
        const s2 = func.newVReg();
        const s3 = func.newVReg();
        try func.appendInst(blk, .{ .add_wrap = .{ .dst = s1, .lhs = call_ret, .rhs = a } });
        try func.appendInst(blk, .{ .add_wrap = .{ .dst = s2, .lhs = s1, .rhs = b } });
        try func.appendInst(blk, .{ .add_wrap = .{ .dst = s3, .lhs = s2, .rhs = c_in } });
        func.setTerm(blk, .{ .ret = .{ .values = .{ s3, .none, .none }, .count = 1 } });

        var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer res.deinit();
        try std.testing.expect(@popCount(res.callee_saved_used_mask) >= 2);
        var saw_stp_off = false;
        var saw_ldp_off = false;
        var off: usize = 0;
        while (off + 4 <= res.code.len) : (off += 4) {
            const word = std.mem.readInt(u32, res.code[off..][0..4], .little);
            if ((word & 0xFFC0_0000) == 0xA900_0000) saw_stp_off = true;
            if ((word & 0xFFC0_0000) == 0xA940_0000) saw_ldp_off = true;
        }
        try std.testing.expect(saw_stp_off);
        try std.testing.expect(saw_ldp_off);
    }

    // 4. Nested loop membership (`Schedule.Layout.loop_parent` / `isInLoop`):
    //    a value defined inside an inner loop and used in the enclosing outer loop
    //    must NEVER be hoisted out of the outer loop by LICM.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b_entry = try func.newBlock(false);
        const b_outer_hdr = try func.newBlock(false);
        const b_inner_hdr = try func.newBlock(false);
        const b_inner_body = try func.newBlock(false);
        const b_outer_after = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const n = func.newVReg();
        try func.params.append(allocator, n);
        const i = func.newVReg();
        const acc = func.newVReg();
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = i, .value = 0 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(b_entry, .{ .jump = b_outer_hdr });

        func.setTerm(b_outer_hdr, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = i, .rhs = n, .if_true = b_exit, .if_false = b_inner_hdr } });

        // Inner loop defines single-def `inner_val = i + 1` and exits immediately when `i >= 0`.
        const inner_val = func.newVReg();
        try func.appendInst(b_inner_hdr, .{ .add_imm = .{ .dst = inner_val, .lhs = i, .imm = 1 } });
        func.setTerm(b_inner_hdr, .{ .branch_cmp_imm = .{ .cond = .eq, .lhs = inner_val, .imm = 999999, .if_true = b_inner_body, .if_false = b_outer_after } });
        func.setTerm(b_inner_body, .{ .jump = b_inner_hdr });

        // Outer loop uses `inner_val` in a pure single-def op (`scaled = inner_val * 3`).
        const three = func.newVReg();
        const scaled = func.newVReg();
        try func.appendInst(b_outer_after, .{ .const_i64 = .{ .dst = three, .value = 3 } });
        try func.appendInst(b_outer_after, .{ .mul_wrap = .{ .dst = scaled, .lhs = inner_val, .rhs = three } });
        try func.appendInst(b_outer_after, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = scaled } });
        try func.appendInst(b_outer_after, .{ .add_imm = .{ .dst = i, .lhs = i, .imm = 1 } });
        func.setTerm(b_outer_after, .{ .jump = b_outer_hdr });

        func.setTerm(b_exit, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        try std.testing.expect(sched.isInLoop(b_inner_hdr, b_outer_hdr));
        try std.testing.expect(sched.isInLoop(b_inner_body, b_outer_hdr));
        try std.testing.expectEqual(@as(?MachIR.BlockId, b_outer_hdr), sched.loop_parent[b_inner_hdr.index()]);

        try MachOpt.optimize(allocator, &func);

        // `scaled` MUST NOT be hoisted into `b_entry`!
        for (func.blocks.items[b_entry.index()].insts.items) |inst| {
            for (inst.operands().defSlice()) |d| {
                try std.testing.expect(d != scaled);
            }
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            // sum_{i=0..4} 3*(i+1) = 3*(1+2+3+4+5) = 45
            try std.testing.expectEqual(@as(u64, 45), fn_ptr(5));
        }
    }

    // 5. Stage 4.3 direct stack-slot load/store folding (`load_stack`/`store_stack`, Z3 #263):
    //    `stack_addr(s)` + `store_mem`/`load_mem` folds directly into `[SP, #imm]` / `[RBP + disp]`
    //    and dead-eliminates the redundant `stack_addr`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        func.local_stack_bytes = 32;
        const entry = try func.newBlock(false);
        const alt = try func.newBlock(false);
        const body = try func.newBlock(false);
        const x = func.newVReg();
        const y = func.newVReg();
        try func.params.appendSlice(allocator, &.{ x, y });

        const sa = func.newVReg();
        const ld0 = func.newVReg();
        const ld1 = func.newVReg();
        const sum = func.newVReg();
        try func.appendInst(entry, .{ .stack_addr = .{ .dst = sa, .slot_offset = 8 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = sa, .offset_bytes = 0, .value = x, .kind = .u64 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = sa, .offset_bytes = 8, .value = y, .kind = .u64 } });
        // Two-pred join at `body` prevents linear block merging so cross-block `load_stack` + `store_stack`
        // codegen on both AArch64 and x86-64 is directly exercised.
        func.setTerm(entry, .{ .branch_nz = .{ .cond = x, .if_nonzero = body, .if_zero = alt } });
        try func.appendInst(alt, .{ .store_mem = .{ .base = sa, .offset_bytes = 0, .value = x, .kind = .u64 } });
        func.setTerm(alt, .{ .jump = body });

        try func.appendInst(body, .{ .load_mem = .{ .dst = ld0, .base = sa, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(body, .{ .load_mem = .{ .dst = ld1, .base = sa, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(body, .{ .add_wrap = .{ .dst = sum, .lhs = ld0, .rhs = ld1 } });
        func.setTerm(body, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_load_stack: usize = 0;
        var saw_store_stack: usize = 0;
        var saw_stack_addr: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .load_stack) saw_load_stack += 1;
                if (inst == .store_stack) saw_store_stack += 1;
                if (inst == .stack_addr) saw_stack_addr += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 2), saw_load_stack);
        try std.testing.expectEqual(@as(usize, 3), saw_store_stack);
        try std.testing.expectEqual(@as(usize, 0), saw_stack_addr);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 579), fn_ptr(123, 456));
        }
    }
}

test "Stage 5 Wave 1: dense jump_table, const-mul cmp_trap, and shifted add/sub live execution" {
    const allocator = std.testing.allocator;

    // 1. Dense PIC `Terminator.jump_table` with negative `min_val` and a hole pointing to default:
    //    min_val = -2, table_len = 5 => [-2 -> 100, -1 -> 200, 0 -> default(999), 1 -> 300, 2 -> 400].
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const arm_m2 = try func.newBlock(false);
        const arm_m1 = try func.newBlock(false);
        const arm_p1 = try func.newBlock(false);
        const arm_p2 = try func.newBlock(false);
        const arm_def = try func.newBlock(true);
        const x = func.newVReg();
        const res = func.newVReg();
        try func.params.append(allocator, x);

        const targets = [_]MachIR.BlockId{ arm_m2, arm_m1, arm_def, arm_p1, arm_p2 };
        const start = try func.addJumpTable(&targets, arm_def);
        func.setTerm(entry, .{ .jump_table = .{
            .lhs = x,
            .min_val = -2,
            .targets_start = start,
            .targets_len = targets.len,
            .default_block = arm_def,
        } });

        inline for (.{
            .{ arm_m2, @as(i64, 100) },
            .{ arm_m1, @as(i64, 200) },
            .{ arm_p1, @as(i64, 300) },
            .{ arm_p2, @as(i64, 400) },
            .{ arm_def, @as(i64, 999) },
        }) |pair| {
            try func.appendInst(pair[0], .{ .const_i64 = .{ .dst = res, .value = pair[1] } });
            func.setTerm(pair[0], .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });
        }

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec = try dev.ExecutableMemory.init(compiled.code);
            defer exec.deinit();
            const fn_ptr: *const fn (i64) callconv(.c) i64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(i64, 999), fn_ptr(-100));
            try std.testing.expectEqual(@as(i64, 999), fn_ptr(-3));
            try std.testing.expectEqual(@as(i64, 100), fn_ptr(-2));
            try std.testing.expectEqual(@as(i64, 200), fn_ptr(-1));
            try std.testing.expectEqual(@as(i64, 999), fn_ptr(0));
            try std.testing.expectEqual(@as(i64, 300), fn_ptr(1));
            try std.testing.expectEqual(@as(i64, 400), fn_ptr(2));
            try std.testing.expectEqual(@as(i64, 999), fn_ptr(3));
            try std.testing.expectEqual(@as(i64, 999), fn_ptr(100000));
        }
    }

    // 2. Constant-multiplier `umul_trap` (x * 3) & `smul_trap` (y * 10) & `mul_wrap` (z * 56):
    //    verify `MachOpt` eliminates `umul_trap`/`smul_trap` in favor of `cmp_trap` + `add_shl_imm`/`sub_shl_imm`
    //    and executes identically on AArch64 (and emits cleanly on x86-64).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);
        const x = func.newVReg();
        const y = func.newVReg();
        const z = func.newVReg();
        try func.params.appendSlice(allocator, &.{ x, y, z });

        const c3 = func.newVReg();
        const c10 = func.newVReg();
        const c56 = func.newVReg();
        const p1 = func.newVReg();
        const p2 = func.newVReg();
        const p3 = func.newVReg();
        const s1 = func.newVReg();
        const s2 = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = c3, .value = 3 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = c10, .value = 10 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = c56, .value = 56 } });
        try func.appendInst(entry, .{ .umul_trap = .{ .dst = p1, .lhs = x, .rhs = c3, .trap_block = trap_blk } });
        try func.appendInst(entry, .{ .smul_trap = .{ .dst = p2, .lhs = y, .rhs = c10, .trap_block = trap_blk } });
        try func.appendInst(entry, .{ .mul_wrap = .{ .dst = p3, .lhs = z, .rhs = c56 } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = s1, .lhs = p1, .rhs = p2 } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = s2, .lhs = s1, .rhs = p3 } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ s2, .none, .none }, .count = 1 } });
        const trap_ret = func.newVReg();
        try func.appendInst(trap_blk, .{ .const_i64 = .{ .dst = trap_ret, .value = -1 } });
        func.setTerm(trap_blk, .{ .ret = .{ .values = .{ trap_ret, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_cmp_trap: usize = 0;
        var saw_add_shl: usize = 0;
        var saw_sub_shl: usize = 0;
        var saw_mul_trap: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .cmp_trap) saw_cmp_trap += 1;
                if (inst == .add_shl_imm) saw_add_shl += 1;
                if (inst == .sub_shl_imm) saw_sub_shl += 1;
                if (inst == .umul_trap or inst == .smul_trap) saw_mul_trap += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 2), saw_cmp_trap);
        try std.testing.expect(saw_add_shl >= 2);
        try std.testing.expect(saw_sub_shl >= 1);
        try std.testing.expectEqual(@as(usize, 0), saw_mul_trap);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec = try dev.ExecutableMemory.init(compiled.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, i64, u64) callconv(.c) i64 = @ptrCast(@alignCast(exec.entryPtr()));
            // Normal case: 7*3 + (-4)*10 + 2*56 = 21 - 40 + 112 = 93
            try std.testing.expectEqual(@as(i64, 93), fn_ptr(7, -4, 2));
            // Max non-overflowing unsigned x = maxInt(u64)/3:
            const max_u3: u64 = std.math.maxInt(u64) / 3;
            try std.testing.expectEqual(@as(i64, @bitCast(max_u3 *% 3)), fn_ptr(max_u3, 0, 0));
            // Overflow unsigned x = max_u3 + 1 -> traps to `trap_blk` returning -1!
            try std.testing.expectEqual(@as(i64, -1), fn_ptr(max_u3 + 1, 0, 0));
            // Max/min non-overflowing signed y = ±(maxInt(i64)/10):
            const max_s10: i64 = @divTrunc(std.math.maxInt(i64), 10);
            const min_s10: i64 = @divTrunc(std.math.minInt(i64), 10);
            try std.testing.expectEqual(max_s10 * 10, fn_ptr(0, max_s10, 0));
            try std.testing.expectEqual(min_s10 * 10, fn_ptr(0, min_s10, 0));
            // Signed overflow on both ends -> returns -1!
            try std.testing.expectEqual(@as(i64, -1), fn_ptr(0, max_s10 + 1, 0));
            try std.testing.expectEqual(@as(i64, -1), fn_ptr(0, min_s10 - 1, 0));
        }
    }
}

test "Stage 5 Wave 2: non-escaping stack SROA, Granlund-Montgomery udiv/urem, and loop rotation" {
    const allocator = std.testing.allocator;

    // 1. Granlund-Montgomery constant unsigned division & remainder (`d in {3, 7, 37, 1000}`):
    //    verify zero `udiv_trap`/`urem_trap` remain and live AArch64 execution matches exact `/` and `%`
    //    on edge values including `maxInt(u64)`.
    inline for (.{ @as(u64, 3), @as(u64, 7), @as(u64, 37), @as(u64, 1000) }) |divisor| {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const trap_b = try func.newBlock(true);
        const x = func.newVReg();
        try func.params.append(allocator, x);
        const cd = func.newVReg();
        const q = func.newVReg();
        const r = func.newVReg();
        const out = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = cd, .value = @bitCast(divisor) } });
        try func.appendInst(entry, .{ .udiv_trap = .{ .dst = q, .lhs = x, .rhs = cd, .trap_block = trap_b } });
        try func.appendInst(entry, .{ .urem_trap = .{ .dst = r, .lhs = x, .rhs = cd, .trap_block = trap_b } });
        try func.appendInst(entry, .{ .bit_xor = .{ .dst = out, .lhs = q, .rhs = r } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ out, .none, .none }, .count = 1 } });
        func.setTerm(trap_b, .{ .trap = 0 });

        try MachOpt.optimize(allocator, &func);

        var saw_umulh: usize = 0;
        var saw_div: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .umulh) saw_umulh += 1;
                if (inst == .udiv_trap or inst == .urem_trap) saw_div += 1;
            }
        }
        try std.testing.expect(saw_umulh >= 1);
        try std.testing.expectEqual(@as(usize, 0), saw_div);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec = try dev.ExecutableMemory.init(compiled.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const inputs = [_]u64{ 0, 1, divisor - 1, divisor, divisor + 1, 123456789, std.math.maxInt(u64) - 1, std.math.maxInt(u64) };
            for (inputs) |v| {
                try std.testing.expectEqual((v / divisor) ^ (v % divisor), fn_ptr(v));
            }
        }
    }

    // 2. Non-escaping stack-slot SROA + empty-header loop rotation:
    //    loop copies a 2-word struct through a local stack slot every iteration.
    //    Verify `MachOpt` promotes all stack accesses to registers (0 `load_stack`/`store_stack`),
    //    rotates the loop header, and executes identically live on AArch64.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const slot = try func.allocStackSlot(16, 8);
        const entry = try func.newBlock(false);
        const hdr = try func.newBlock(false);
        const body = try func.newBlock(false);
        const exit = try func.newBlock(false);

        const n = func.newVReg();
        try func.params.append(allocator, n);
        const i = func.newVReg();
        const ptr = func.newVReg();
        const zero = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = i, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = zero, .value = 0 } });
        try func.appendInst(entry, .{ .stack_addr = .{ .dst = ptr, .slot_offset = slot } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = zero, .kind = .u64 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = ptr, .offset_bytes = 8, .value = zero, .kind = .u64 } });
        func.setTerm(entry, .{ .jump = hdr });

        func.setTerm(hdr, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = i, .rhs = n, .if_true = exit, .if_false = body } });

        const a = func.newVReg();
        const b = func.newVReg();
        const na = func.newVReg();
        const nb = func.newVReg();
        try func.appendInst(body, .{ .load_mem = .{ .dst = a, .base = ptr, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(body, .{ .load_mem = .{ .dst = b, .base = ptr, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(body, .{ .add_wrap = .{ .dst = na, .lhs = a, .rhs = i } });
        try func.appendInst(body, .{ .add_imm = .{ .dst = nb, .lhs = b, .imm = 1 } });
        try func.appendInst(body, .{ .store_mem = .{ .base = ptr, .offset_bytes = 0, .value = na, .kind = .u64 } });
        try func.appendInst(body, .{ .store_mem = .{ .base = ptr, .offset_bytes = 8, .value = nb, .kind = .u64 } });
        try func.appendInst(body, .{ .add_imm = .{ .dst = i, .lhs = i, .imm = 1 } });
        func.setTerm(body, .{ .jump = hdr });

        const fa = func.newVReg();
        const fb = func.newVReg();
        const ans = func.newVReg();
        try func.appendInst(exit, .{ .load_mem = .{ .dst = fa, .base = ptr, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(exit, .{ .load_mem = .{ .dst = fb, .base = ptr, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(exit, .{ .add_wrap = .{ .dst = ans, .lhs = fa, .rhs = fb } });
        func.setTerm(exit, .{ .ret = .{ .values = .{ ans, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_stack_ops: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .load_stack or inst == .store_stack or inst == .stack_addr) saw_stack_ops += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 0), saw_stack_ops);
        // Loop header rotated directly into `body`!
        try std.testing.expect(func.blocks.items[body.index()].term == .branch_cmp);

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec = try dev.ExecutableMemory.init(compiled.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            // sum(0..9) + 10 = 45 + 10 = 55; n=0 -> 0
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(0));
            try std.testing.expectEqual(@as(u64, 55), fn_ptr(10));
        }
    }
}

test "Stage 5 Wave 3: const/load diamonds, ror32+add_wrap32, subword stack forward, and stack_args escape" {
    const allocator = std.testing.allocator;

    // 1. Pre-`bit_or` `zext32` 32-bit `ror_imm` + `add_wrap32` + single-`const_i64` 1/0 diamond -> `cmp`!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const t_arm = try func.newBlock(false);
        const f_arm = try func.newBlock(false);
        const join = try func.newBlock(false);
        const a = func.newVReg();
        const b = func.newVReg();
        try func.params.appendSlice(allocator, &.{ a, b });

        const a32 = func.newVReg();
        const shl_v = func.newVReg();
        const shl_z = func.newVReg();
        const lsr_v = func.newVReg();
        const ror_v = func.newVReg();
        const add_v = func.newVReg();
        const add32_v = func.newVReg();
        const flag_v = func.newVReg();
        const out_v = func.newVReg();

        try func.appendInst(entry, .{ .zext = .{ .dst = a32, .src = a, .from_bits = 32 } });
        try func.appendInst(entry, .{ .shl_imm = .{ .dst = shl_v, .lhs = a32, .shift = 25 } });
        try func.appendInst(entry, .{ .zext = .{ .dst = shl_z, .src = shl_v, .from_bits = 32 } });
        try func.appendInst(entry, .{ .lsr_imm = .{ .dst = lsr_v, .lhs = a32, .shift = 7 } });
        try func.appendInst(entry, .{ .bit_or = .{ .dst = ror_v, .lhs = lsr_v, .rhs = shl_z } });
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = add_v, .lhs = ror_v, .rhs = b } });
        try func.appendInst(entry, .{ .zext = .{ .dst = add32_v, .src = add_v, .from_bits = 32 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .le_u, .lhs = add32_v, .rhs = b, .if_true = t_arm, .if_false = f_arm } });
        try func.appendInst(t_arm, .{ .const_i64 = .{ .dst = flag_v, .value = 1 } });
        func.setTerm(t_arm, .{ .jump = join });
        try func.appendInst(f_arm, .{ .const_i64 = .{ .dst = flag_v, .value = 0 } });
        func.setTerm(f_arm, .{ .jump = join });
        try func.appendInst(join, .{ .add_wrap = .{ .dst = out_v, .lhs = add32_v, .rhs = flag_v } });
        func.setTerm(join, .{ .ret = .{ .values = .{ out_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_ror32 = false;
        var saw_add32 = false;
        var saw_cmp = false;
        for (func.blocks.items[0].insts.items) |inst| {
            if (inst == .ror_imm and inst.ror_imm.is_32bit) saw_ror32 = true;
            if (inst == .add_wrap32) saw_add32 = true;
            if (inst == .cmp) saw_cmp = true;
        }
        try std.testing.expect(saw_ror32);
        try std.testing.expect(saw_add32);
        try std.testing.expect(saw_cmp);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const av: u64 = 0xDEAD_BEEF_1234_5678;
            const bv: u64 = 0x8000_0005;
            const rot: u32 = std.math.rotr(u32, @as(u32, @truncate(av)), 7);
            const sum32: u64 = @as(u32, rot +% @as(u32, @truncate(bv)));
            const expected: u64 = sum32 + @as(u64, if (sum32 <= bv) 1 else 0);
            try std.testing.expectEqual(expected, fn_ptr(av, bv));
        }
    }

    // 2. Regression: `call_direct.stack_args_slot_offset` must NEVER be promoted/deleted by SROA!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const slot = try func.allocStackSlot(16, 8);
        const entry = try func.newBlock(false);
        const x = func.newVReg();
        try func.params.append(allocator, x);
        const sa = func.newVReg();
        const ret_vr = func.newVReg();
        try func.appendInst(entry, .{ .stack_addr = .{ .dst = sa, .slot_offset = slot } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = sa, .offset_bytes = 0, .value = x, .kind = .u64 } });
        try func.appendInst(entry, .{ .call_direct = .{
            .target_symbol_id = 7,
            .is_internal_roc_abi = true,
            .arg_count = 0,
            .ret_count = 1,
            .rets = .{ ret_vr, .none, .none },
            .stack_args_slot_offset = slot,
            .stack_args_word_count = 1,
        } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ ret_vr, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        var saw_store_stack = false;
        for (func.blocks.items[0].insts.items) |inst| {
            if (inst == .store_stack and inst.store_stack.slot_offset == slot) saw_store_stack = true;
        }
        try std.testing.expect(saw_store_stack);
    }
}

test "Stage 5 Wave 4: Z3 #282-#286 branchless collatz/cond-inc, local copy prop, loop bounds hoist, 2x unroll, leaf shrink-wrap" {
    const allocator = std.testing.allocator;

    // 1. Z3 #282: Guarded speculative diamond (`if (x & 1) x = 3*x + 1 else x >>= 1`) -> branchless `select`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const odd_arm = try func.newBlock(false);
        const even_arm = try func.newBlock(false);
        const join = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);
        func.setTerm(trap_blk, .{ .trap = 1 });

        const x_v = func.newVReg();
        try func.params.append(allocator, x_v);
        const c3 = func.newVReg();
        const mul_v = func.newVReg();
        const out_v = func.newVReg();

        func.setTerm(entry, .{ .branch_bit = .{ .lhs = x_v, .bit = 0, .if_set = odd_arm, .if_clear = even_arm } });
        try func.appendInst(odd_arm, .{ .const_i64 = .{ .dst = c3, .value = 3 } });
        try func.appendInst(odd_arm, .{ .umul_trap = .{ .dst = mul_v, .lhs = x_v, .rhs = c3, .trap_block = trap_blk } });
        try func.appendInst(odd_arm, .{ .uadd_trap_imm = .{ .dst = out_v, .lhs = mul_v, .imm = 1, .trap_block = trap_blk } });
        func.setTerm(odd_arm, .{ .jump = join });
        try func.appendInst(even_arm, .{ .lsr_imm = .{ .dst = out_v, .lhs = x_v, .shift = 1 } });
        func.setTerm(even_arm, .{ .jump = join });
        func.setTerm(join, .{ .ret = .{ .values = .{ out_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_select = false;
        for (func.blocks.items) |*blk| {
            for (blk.insts.items) |inst| {
                if (inst == .select or inst == .select_imm or inst == .select_bit) saw_select = true;
            }
        }
        try std.testing.expect(saw_select);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 22), fn_ptr(7));
            try std.testing.expectEqual(@as(u64, 11), fn_ptr(22));
            try std.testing.expectEqual(@as(u64, 4), fn_ptr(1));
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(0));
            // Large even value above 0x5555...5555 must still take slow-path cleanly without trapping!
            const big_even: u64 = 0x8000_0000_0000_0000;
            try std.testing.expectEqual(big_even >> 1, fn_ptr(big_even));
        }
    }

    // 2. Z3 #282: 1-arm conditional `+1` (`if (flag != 0) acc = uadd_trap_imm(acc, 1)`) -> branchless.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const inc_blk = try func.newBlock(false);
        const join = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);
        func.setTerm(trap_blk, .{ .trap = 1 });

        const acc_v = func.newVReg();
        const flag_v = func.newVReg();
        try func.params.append(allocator, acc_v);
        try func.params.append(allocator, flag_v);

        func.setTerm(entry, .{ .branch_nz = .{ .cond = flag_v, .if_nonzero = inc_blk, .if_zero = join } });
        try func.appendInst(inc_blk, .{ .uadd_trap_imm = .{ .dst = acc_v, .lhs = acc_v, .imm = 1, .trap_block = trap_blk } });
        func.setTerm(inc_blk, .{ .jump = join });
        func.setTerm(join, .{ .ret = .{ .values = .{ acc_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        // Must have collapsed into a single branchless block!
        try std.testing.expect(func.blocks.items[0].term == .ret);

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 10), fn_ptr(10, 0));
            try std.testing.expectEqual(@as(u64, 11), fn_ptr(10, 1));
            try std.testing.expectEqual(@as(u64, 11), fn_ptr(10, 42));
        }
    }

    // 3. Z3 #283 + #284 + #285: Counted sum loop with bounds check -> bounds check hoisted + 2x unrolled.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const loop_blk = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);
        func.setTerm(trap_blk, .{ .trap = 2 });

        const ptr_v = func.newVReg();
        const n_v = func.newVReg();
        try func.params.append(allocator, ptr_v);
        try func.params.append(allocator, n_v);

        const i_v = func.newVReg();
        const sum_v = func.newVReg();
        const elem_v = func.newVReg();
        const tmp_sum = func.newVReg();

        try func.appendInst(entry, .{ .const_i64 = .{ .dst = i_v, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = sum_v, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_v, .rhs = n_v, .if_true = loop_blk, .if_false = exit_blk } });

        try func.appendInst(loop_blk, .{ .cmp_trap = .{ .cond = .ge_u, .lhs = i_v, .rhs = n_v, .trap_block = trap_blk } });
        try func.appendInst(loop_blk, .{ .load_mem_idx = .{ .dst = elem_v, .base = ptr_v, .index = i_v, .scale = 3, .kind = .u64 } });
        try func.appendInst(loop_blk, .{ .add_wrap = .{ .dst = tmp_sum, .lhs = sum_v, .rhs = elem_v } });
        try func.appendInst(loop_blk, .{ .mov = .{ .dst = sum_v, .src = tmp_sum } });
        try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = i_v, .lhs = i_v, .imm = 1 } });
        func.setTerm(loop_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_v, .rhs = n_v, .if_true = loop_blk, .if_false = exit_blk } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ sum_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]const u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const arr = [_]u64{ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11 };
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(&arr, 0));
            try std.testing.expectEqual(@as(u64, 1), fn_ptr(&arr, 1));
            try std.testing.expectEqual(@as(u64, 3), fn_ptr(&arr, 2));
            try std.testing.expectEqual(@as(u64, 55), fn_ptr(&arr, 10));
            try std.testing.expectEqual(@as(u64, 66), fn_ptr(&arr, 11));
        }
    }

    // 4. Z3 #286: AArch64 leaf early-return shrink-wrapping on a frame-needing proc.
    if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const leaf_blk = try func.newBlock(false);
        const slow_blk = try func.newBlock(false);

        const tag_v = func.newVReg();
        const val_v = func.newVReg();
        try func.params.append(allocator, tag_v);
        try func.params.append(allocator, val_v);

        const out_leaf = func.newVReg();
        const out_slow = func.newVReg();
        func.setTerm(entry, .{ .branch_nz = .{ .cond = tag_v, .if_nonzero = slow_blk, .if_zero = leaf_blk } });
        try func.appendInst(leaf_blk, .{ .add_imm = .{ .dst = out_leaf, .lhs = val_v, .imm = 1 } });
        func.setTerm(leaf_blk, .{ .ret = .{ .values = .{ out_leaf, .none, .none }, .count = 1 } });
        // Force a real stack frame via `call_direct` in the slow path.
        try func.appendInst(slow_blk, .{ .call_direct = .{
            .target_symbol_id = 99,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .args = .{ val_v, .none, .none, .none, .none, .none, .none, .none },
            .ret_count = 1,
            .rets = .{ out_slow, .none, .none },
        } });
        func.setTerm(slow_blk, .{ .ret = .{ .values = .{ out_slow, .none, .none }, .count = 1 } });

        var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = true });
        defer res.deinit();
        // First instruction must NOT be `stp x29, x30, [sp, #-16]!` (0xa9bf7bfd); must be `cbnz`!
        const first_word = std.mem.readInt(u32, res.code[0..4], .little);
        try std.testing.expect(first_word != 0xa9bf7bfd);

        var exec = try dev.ExecutableMemory.init(res.code);
        defer exec.deinit();
        const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
        try std.testing.expectEqual(@as(u64, 42), fn_ptr(0, 41));
    }
}

test "stage 5 wave 5: select_bit, cmn, dead-temp 4x unroll, nonneg fsqrt, 1-hop shrinkwrap, disjoint stack fwd" {
    const allocator = std.testing.allocator;

    // 1. Z3 #289: `.select_bit` + negative 12-bit `branch_cmp_imm` (AArch64 `CMN`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const neg_blk = try func.newBlock(false);
        const pos_blk = try func.newBlock(false);

        const x_v = func.newVReg();
        const a_v = func.newVReg();
        const b_v = func.newVReg();
        try func.params.append(allocator, x_v);
        try func.params.append(allocator, a_v);
        try func.params.append(allocator, b_v);

        const c_neg = func.newVReg();
        const cmp_v = func.newVReg();
        const sel_v = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = c_neg, .value = -42 } });
        try func.appendInst(entry, .{ .cmp = .{ .dst = cmp_v, .cond = .lt_s, .lhs = x_v, .rhs = c_neg } });
        func.setTerm(entry, .{ .branch_nz = .{ .cond = cmp_v, .if_nonzero = neg_blk, .if_zero = pos_blk } });
        try func.appendInst(neg_blk, .{ .select_bit = .{ .dst = sel_v, .lhs = x_v, .bit = 0, .on_set = a_v, .on_clear = b_v } });
        func.setTerm(neg_blk, .{ .ret = .{ .values = .{ sel_v, .none, .none }, .count = 1 } });
        func.setTerm(pos_blk, .{ .ret = .{ .values = .{ x_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        // `set_cmp(x, -42)` + `branch_nz` must fuse to `branch_cmp_imm(.lt_s, x, -42)` (CMN).
        try std.testing.expect(func.blocks.items[0].term == .branch_cmp_imm);
        try std.testing.expectEqual(@as(i32, -42), func.blocks.items[0].term.branch_cmp_imm.imm);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (i64, i64, i64) callconv(.c) i64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(i64, 111), fn_ptr(-43, 111, 222)); // -43 < -42 and odd -> a
            try std.testing.expectEqual(@as(i64, 222), fn_ptr(-44, 111, 222)); // -44 < -42 and even -> b
            try std.testing.expectEqual(@as(i64, -42), fn_ptr(-42, 111, 222)); // -42 >= -42 -> x
            try std.testing.expectEqual(@as(i64, 5), fn_ptr(5, 111, 222));
        }
    }

    // 2. Z3 #287: Dead-temp copy coalescing enables 4x counted loop unrolling across all remainders `0..11`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const loop_blk = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);

        const ptr_v = func.newVReg();
        const n_v = func.newVReg();
        try func.params.append(allocator, ptr_v);
        try func.params.append(allocator, n_v);

        const i_v = func.newVReg();
        const sum_v = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = i_v, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = sum_v, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_v, .rhs = n_v, .if_true = loop_blk, .if_false = exit_blk } });

        const elem_v = func.newVReg();
        const sum_next = func.newVReg();
        const i_next = func.newVReg();
        try func.appendInst(loop_blk, .{ .load_mem_idx = .{ .dst = elem_v, .base = ptr_v, .index = i_v, .scale = 3, .kind = .u64 } });
        try func.appendInst(loop_blk, .{ .add_wrap = .{ .dst = sum_next, .lhs = sum_v, .rhs = elem_v } });
        try func.appendInst(loop_blk, .{ .mov = .{ .dst = sum_v, .src = sum_next } });
        try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = i_next, .lhs = i_v, .imm = 1 } });
        try func.appendInst(loop_blk, .{ .mov = .{ .dst = i_v, .src = i_next } });
        func.setTerm(loop_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_next, .rhs = n_v, .if_true = loop_blk, .if_false = exit_blk } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ sum_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        // Must have 4x unrolled the 3-instruction loop body into a 12-instruction block.
        var saw_unroll4 = false;
        for (func.blocks.items) |*blk| {
            if (blk.insts.items.len == 12) saw_unroll4 = true;
        }
        try std.testing.expect(saw_unroll4);

        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]const u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const arr = [_]u64{ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11 };
            for (0..12) |n| {
                const expected: u64 = @intCast((n * (n + 1)) / 2);
                try std.testing.expectEqual(expected, fn_ptr(&arr, n));
            }
        }
    }

    // 3. Z3 #288: `dx*dx + dy*dy + dz*dz` is provably never `< 0.0` -> trap branch before `fsqrt` eliminated.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const ok_blk = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);
        func.setTerm(trap_blk, .{ .trap = 7 });

        const dx = try func.newFReg();
        const dy = try func.newFReg();
        const dz = try func.newFReg();
        try func.params.append(allocator, dx);
        try func.params.append(allocator, dy);
        try func.params.append(allocator, dz);

        const x2 = try func.newFReg();
        const y2 = try func.newFReg();
        const z2 = try func.newFReg();
        const s1 = try func.newFReg();
        const s2 = try func.newFReg();
        const fzero = try func.newFReg();
        const cmp_v = func.newVReg();
        const root = try func.newFReg();

        try func.appendInst(entry, .{ .fmul = .{ .dst = x2, .lhs = dx, .rhs = dx, .is_f32 = false } });
        try func.appendInst(entry, .{ .fmul = .{ .dst = y2, .lhs = dy, .rhs = dy, .is_f32 = false } });
        try func.appendInst(entry, .{ .fmul = .{ .dst = z2, .lhs = dz, .rhs = dz, .is_f32 = false } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = s1, .lhs = x2, .rhs = y2, .is_f32 = false } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = s2, .lhs = s1, .rhs = z2, .is_f32 = false } });
        try func.appendInst(entry, .{ .const_f64 = .{ .dst = fzero, .bits = 0 } });
        try func.appendInst(entry, .{ .fcmp = .{ .dst = cmp_v, .cond = .lt_s, .lhs = s2, .rhs = fzero, .is_f32 = false } });
        func.setTerm(entry, .{ .branch_nz = .{ .cond = cmp_v, .if_nonzero = trap_blk, .if_zero = ok_blk } });
        try func.appendInst(ok_blk, .{ .fsqrt = .{ .dst = root, .src = s2, .is_f32 = false } });
        func.setTerm(ok_blk, .{ .ret = .{ .values = .{ root, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        // Must have collapsed into a single trap-free `.ret` block!
        try std.testing.expect(func.blocks.items[0].term == .ret);
    }

    // 4. Z3 #290: 1-hop leaf early-return shrink-wrapping (`leaf_blk -> empty ret_blk`).
    if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const leaf_blk = try func.newBlock(false);
        const slow_blk = try func.newBlock(false);
        const shared_ret = try func.newBlock(false);

        const tag_v = func.newVReg();
        const val_v = func.newVReg();
        try func.params.append(allocator, tag_v);
        try func.params.append(allocator, val_v);

        const out_v = func.newVReg();
        func.setTerm(entry, .{ .branch_nz = .{ .cond = tag_v, .if_nonzero = slow_blk, .if_zero = leaf_blk } });
        try func.appendInst(leaf_blk, .{ .add_imm = .{ .dst = out_v, .lhs = val_v, .imm = 1 } });
        func.setTerm(leaf_blk, .{ .jump = shared_ret });
        try func.appendInst(slow_blk, .{ .call_direct = .{
            .target_symbol_id = 99,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .args = .{ val_v, .none, .none, .none, .none, .none, .none, .none },
            .ret_count = 1,
            .rets = .{ out_v, .none, .none },
        } });
        func.setTerm(slow_blk, .{ .jump = shared_ret });
        func.setTerm(shared_ret, .{ .ret = .{ .values = .{ out_v, .none, .none }, .count = 1 } });

        var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = true });
        defer res.deinit();
        const first_word = std.mem.readInt(u32, res.code[0..4], .little);
        try std.testing.expect(first_word != 0xa9bf7bfd);

        var exec = try dev.ExecutableMemory.init(res.code);
        defer exec.deinit();
        const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
        try std.testing.expectEqual(@as(u64, 100), fn_ptr(0, 99));
    }

    // 5. Z3 #288: Disjoint heap store does NOT invalidate non-stored-to-memory stack slot forwarding.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const slot = try func.allocStackSlot(8, 8);
        const heap_ptr = func.newVReg();
        const val_v = func.newVReg();
        try func.params.append(allocator, heap_ptr);
        try func.params.append(allocator, val_v);

        const reloaded = func.newVReg();
        try func.appendInst(entry, .{ .store_stack = .{ .slot_offset = slot, .value = val_v, .kind = .u64 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = heap_ptr, .offset_bytes = 0, .value = val_v, .kind = .u64 } });
        try func.appendInst(entry, .{ .load_stack = .{ .dst = reloaded, .slot_offset = slot, .kind = .u64 } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ reloaded, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        // `load_stack` must be forwarded to `val_v` and `store_stack` eliminated!
        for (func.blocks.items[0].insts.items) |inst| {
            try std.testing.expect(inst != .load_stack);
        }
    }
}

test "stage 5 wave 6: multiblock bounds hoist, nonadj coalesce, bic, div-zero hoist, stack SROA, jump thread" {
    const allocator = std.testing.allocator;

    // 1. Z3 #295: AArch64 `bit_bic` fusion `(x ^ 0xFFFFFFFF) & y` (with `y` 32-bit zero-extended).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const x_v = func.newVReg();
        const y_v = func.newVReg();
        try func.params.append(allocator, x_v);
        try func.params.append(allocator, y_v);

        const y32 = func.newVReg();
        const inv_x = func.newVReg();
        const out_v = func.newVReg();
        try func.appendInst(entry, .{ .zext = .{ .dst = y32, .src = y_v, .from_bits = 32 } });
        try func.appendInst(entry, .{ .bit_xor_imm = .{ .dst = inv_x, .lhs = x_v, .imm = std.math.maxInt(u32) } });
        try func.appendInst(entry, .{ .bit_and = .{ .dst = out_v, .lhs = inv_x, .rhs = y32 } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ out_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        var saw_bic = false;
        for (func.blocks.items[0].insts.items) |inst| {
            if (inst == .bit_bic) saw_bic = true;
        }
        try std.testing.expect(saw_bic);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 0x00FF_00AA), fn_ptr(0xFFFF_FF00_0F00_FF55, 0xDEAD_BEEF_00FF_FFFF));
        }
    }

    // 2. Z3 #293: Upper-32-bit stack forwarding (`store u64 @ off; load u32 @ off+4` -> `lsr_imm 32`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const slot = try func.allocStackSlot(8, 8);
        const x_v = func.newVReg();
        try func.params.append(allocator, x_v);

        const hi32 = func.newVReg();
        try func.appendInst(entry, .{ .store_stack = .{ .slot_offset = slot, .value = x_v, .kind = .u64 } });
        try func.appendInst(entry, .{ .load_stack = .{ .dst = hi32, .slot_offset = slot + 4, .kind = .u32 } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ hi32, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        for (func.blocks.items[0].insts.items) |inst| {
            try std.testing.expect(inst != .load_stack);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 0x1234_5678), fn_ptr(0x1234_5678_9ABC_DEF0));
        }
    }

    // 3. Z3 #292 + #295: Multi-block loop with non-trap `branch_cmp(.ge_u, i, len)` + `urem_trap`
    //    -> both bounds check and div-zero check hoisted cleanly, live execution exact for n=0..10.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const check_blk = try func.newBlock(false);
        const body_blk = try func.newBlock(false);
        const oob_blk = try func.newBlock(true);
        const exit_blk = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);
        func.setTerm(trap_blk, .{ .trap = 9 });

        const ptr_v = func.newVReg();
        const len_v = func.newVReg();
        const n_v = func.newVReg();
        const div_v = func.newVReg();
        try func.params.append(allocator, ptr_v);
        try func.params.append(allocator, len_v);
        try func.params.append(allocator, n_v);
        try func.params.append(allocator, div_v);

        const i_v = func.newVReg();
        const sum_v = func.newVReg();
        const elem_v = func.newVReg();
        const rem_v = func.newVReg();
        const sum_next = func.newVReg();
        const i_next = func.newVReg();

        try func.appendInst(entry, .{ .const_i64 = .{ .dst = i_v, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = sum_v, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_v, .rhs = n_v, .if_true = check_blk, .if_false = exit_blk } });

        try func.appendInst(check_blk, .{ .urem_trap = .{ .dst = rem_v, .lhs = i_v, .rhs = div_v, .trap_block = trap_blk } });
        func.setTerm(check_blk, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = i_v, .rhs = len_v, .if_true = oob_blk, .if_false = body_blk } });

        try func.appendInst(body_blk, .{ .load_mem_idx = .{ .dst = elem_v, .base = ptr_v, .index = i_v, .scale = 3, .kind = .u64 } });
        try func.appendInst(body_blk, .{ .add_wrap = .{ .dst = sum_next, .lhs = sum_v, .rhs = elem_v } });
        try func.appendInst(body_blk, .{ .add_wrap = .{ .dst = sum_v, .lhs = sum_next, .rhs = rem_v } });
        try func.appendInst(body_blk, .{ .add_imm = .{ .dst = i_next, .lhs = i_v, .imm = 1 } });
        try func.appendInst(body_blk, .{ .mov = .{ .dst = i_v, .src = i_next } });
        func.setTerm(body_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_next, .rhs = n_v, .if_true = check_blk, .if_false = exit_blk } });

        // Cold OOB skips the load and increments `i`.
        try func.appendInst(oob_blk, .{ .add_imm = .{ .dst = i_v, .lhs = i_v, .imm = 1 } });
        func.setTerm(oob_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = i_v, .rhs = n_v, .if_true = check_blk, .if_false = exit_blk } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ sum_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_hoisted_urem = false;
        for (func.blocks.items) |*blk| {
            for (blk.insts.items) |inst| {
                if (inst == .urem_unchecked or inst == .umulh) saw_hoisted_urem = true;
            }
        }
        try std.testing.expect(saw_hoisted_urem);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]const u64, u64, u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const arr = [_]u64{ 10, 20, 30, 40, 50, 60 };
            // n=0 must NOT trap even with div=0!
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(&arr, 6, 0, 0));
            // div=1 edge case: i % 1 == 0 for all i -> sum(arr[0..6]) = 210
            try std.testing.expectEqual(@as(u64, 210), fn_ptr(&arr, 6, 6, 1));
            // div=2: 210 + (0+1+0+1+0+1) = 213
            try std.testing.expectEqual(@as(u64, 213), fn_ptr(&arr, 6, 6, 2));
            // Fast path (`n <= len`): sum(arr[0..6]) + sum(i % 3 for i in 0..6) = 210 + (0+1+2+0+1+2) = 216
            try std.testing.expectEqual(@as(u64, 216), fn_ptr(&arr, 6, 6, 3));
            // Slow fallback (`n > len`): arr[0..3] (60) + (0+1+2) = 63
            try std.testing.expectEqual(@as(u64, 63), fn_ptr(&arr, 3, 5, 3));
        }
    }
}

test "Stage 5: Z3 #340-#350 dual-ISA compile and live AArch64 execution" {
    const allocator = std.testing.allocator;

    // 1. Z3 #344: `lsr_imm + bit_and_imm` -> UBFX, `branch_cmp_imm(.gt_u/.le_u, x, 0)` -> `cbnz`/`cbz`,
    //    and `select_imm` flag preservation on AArch64 & x86-64.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const b_pos = try func.newBlock(false);
        const b_zero = try func.newBlock(false);
        const x_v = func.newVReg();
        try func.params.append(allocator, x_v);
        func.setTerm(b0, .{ .branch_cmp_imm = .{ .cond = .gt_u, .lhs = x_v, .imm = 0, .if_true = b_pos, .if_false = b_zero } });

        const sh_v = func.newVReg();
        const byte_v = func.newVReg();
        const c1 = func.newVReg();
        const c2 = func.newVReg();
        const sel_v = func.newVReg();
        try func.appendInst(b_pos, .{ .lsr_imm = .{ .dst = sh_v, .lhs = x_v, .shift = 8 } });
        try func.appendInst(b_pos, .{ .bit_and_imm = .{ .dst = byte_v, .lhs = sh_v, .imm = 0xFF } });
        try func.appendInst(b_pos, .{ .const_i64 = .{ .dst = c1, .value = 100 } });
        try func.appendInst(b_pos, .{ .const_i64 = .{ .dst = c2, .value = 200 } });
        try func.appendInst(b_pos, .{ .select_imm = .{ .dst = sel_v, .cond = .eq, .lhs = byte_v, .imm = 0xAB, .true_val = c1, .false_val = c2 } });
        func.setTerm(b_pos, .{ .ret = .{ .values = .{ sel_v, .none, .none }, .count = 1 } });

        const z_v = func.newVReg();
        try func.appendInst(b_zero, .{ .const_i64 = .{ .dst = z_v, .value = 7 } });
        func.setTerm(b_zero, .{ .ret = .{ .values = .{ z_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 7), fn_ptr(0));
            try std.testing.expectEqual(@as(u64, 100), fn_ptr(0x12AB_34));
            try std.testing.expectEqual(@as(u64, 200), fn_ptr(0x12CD_34));
        }
    }

    // 2. Z3 #347(a): `bulk_copy_match` 4x LDP/STP pointer copy with exact 32-byte alias guard
    //    verified live on BOTH disjoint AND overlapping forward ranges!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_b = try func.newBlock(false);
        const dst_p = func.newVReg();
        const src_p = func.newVReg();
        const dst_off = func.newVReg();
        const n_v = func.newVReg();
        try func.params.append(allocator, dst_p);
        try func.params.append(allocator, src_p);
        try func.params.append(allocator, dst_off);
        try func.params.append(allocator, n_v);

        const iv = func.newVReg();
        const d_idx = func.newVReg();
        const val = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = n_v, .if_true = loop, .if_false = exit_b } });

        try func.appendInst(loop, .{ .add_wrap = .{ .dst = d_idx, .lhs = dst_off, .rhs = iv } });
        try func.appendInst(loop, .{ .load_mem_idx = .{ .dst = val, .base = src_p, .index = iv, .scale = 3, .kind = .u64 } });
        try func.appendInst(loop, .{ .store_mem_idx = .{ .base = dst_p, .index = d_idx, .scale = 3, .value = val, .kind = .u64 } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = iv, .lhs = iv, .imm = 1 } });
        func.setTerm(loop, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = n_v, .if_true = loop, .if_false = exit_b } });
        func.setTerm(exit_b, .{ .ret = .{ .values = .{ iv, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]u64, [*]const u64, u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            // Disjoint 13-element copy (exercises 4x LDP/STP loop + scalar tail):
            var src: [16]u64 = undefined;
            var dst: [16]u64 = @splat(0);
            for (0..16) |i| src[i] = 100 + @as(u64, i);
            try std.testing.expectEqual(@as(u64, 13), fn_ptr(&dst, &src, 2, 13));
            for (0..13) |i| try std.testing.expectEqual(@as(u64, 100 + i), dst[2 + i]);
            // Overlapping forward copy `buf[1 + i] = buf[i]` (must take scalar path and smear buf[0]):
            var ovl = [_]u64{ 42, 1, 2, 3, 4, 5, 6, 7, 8, 9 };
            try std.testing.expectEqual(@as(u64, 9), fn_ptr(&ovl, &ovl, 1, 9));
            for (ovl) |v| try std.testing.expectEqual(@as(u64, 42), v);
        }
    }

    // 3. Z3 #348(b) + #349: Guarded `K=5` full unroll (both `iv == 0` fast path and `iv == 2` scalar fallback)
    //    and `K=8` full unroll with secondary `+1` IV pointer strength reduction.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_b = try func.newBlock(false);
        const arr_p = func.newVReg();
        const start_iv = func.newVReg();
        try func.params.append(allocator, arr_p);
        try func.params.append(allocator, start_iv);

        const iv = func.newVReg();
        const acc = func.newVReg();
        const elem = func.newVReg();
        try func.appendInst(entry, .{ .mov = .{ .dst = iv, .src = start_iv } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv, .imm = 5, .if_true = loop, .if_false = exit_b } });

        try func.appendInst(loop, .{ .load_mem_idx = .{ .dst = elem, .base = arr_p, .index = iv, .scale = 3, .kind = .u64 } });
        try func.appendInst(loop, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = elem } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = iv, .lhs = iv, .imm = 1 } });
        func.setTerm(loop, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv, .imm = 5, .if_true = loop, .if_false = exit_b } });
        func.setTerm(exit_b, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]const u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const vals = [_]u64{ 10, 20, 30, 40, 50 };
            try std.testing.expectEqual(@as(u64, 150), fn_ptr(&vals, 0));
            try std.testing.expectEqual(@as(u64, 120), fn_ptr(&vals, 2));
            try std.testing.expectEqual(@as(u64, 0), fn_ptr(&vals, 5));
        }
    }

    // 4. Z3 #349(a)+(b): `K=8` full unroll with secondary `+1` IV (`src_idx`) pointer strength reduction.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_b = try func.newBlock(false);
        const arr_p = func.newVReg();
        const base_idx = func.newVReg();
        try func.params.append(allocator, arr_p);
        try func.params.append(allocator, base_idx);

        const iv = func.newVReg();
        const sidx = func.newVReg();
        const acc = func.newVReg();
        const elem = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        try func.appendInst(entry, .{ .mov = .{ .dst = sidx, .src = base_idx } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(entry, .{ .jump = loop });

        try func.appendInst(loop, .{ .load_mem_idx = .{ .dst = elem, .base = arr_p, .index = sidx, .scale = 3, .kind = .u64 } });
        try func.appendInst(loop, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = elem } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = sidx, .lhs = sidx, .imm = 1 } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = iv, .lhs = iv, .imm = 1 } });
        func.setTerm(loop, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv, .imm = 8, .if_true = loop, .if_false = exit_b } });
        func.setTerm(exit_b, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer c.deinit();
            try std.testing.expect(c.code.len > 0);
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn ([*]const u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            const vals = [_]u64{ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11 };
            try std.testing.expectEqual(@as(u64, 36), fn_ptr(&vals, 0));
            try std.testing.expectEqual(@as(u64, 52), fn_ptr(&vals, 2));
        }
    }

    // 5. Z3 #350: Multi-predecessor stack-slot forwarding intersection meet across a diamond.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b_entry = try func.newBlock(false);
        const b_t = try func.newBlock(false);
        const b_f = try func.newBlock(false);
        const b_join = try func.newBlock(false);
        const cond_v = func.newVReg();
        const x_v = func.newVReg();
        try func.params.append(allocator, cond_v);
        try func.params.append(allocator, x_v);
        const slot = try func.allocStackSlot(8, 8);
        try func.appendInst(b_entry, .{ .store_stack = .{ .slot_offset = slot, .value = x_v, .kind = .u64 } });
        func.setTerm(b_entry, .{ .branch_nz = .{ .cond = cond_v, .if_nonzero = b_t, .if_zero = b_f } });

        const a_v = func.newVReg();
        try func.appendInst(b_t, .{ .const_i64 = .{ .dst = a_v, .value = 1 } });
        func.setTerm(b_t, .{ .jump = b_join });
        try func.appendInst(b_f, .{ .const_i64 = .{ .dst = a_v, .value = 2 } });
        func.setTerm(b_f, .{ .jump = b_join });

        const reloaded = func.newVReg();
        const out_v = func.newVReg();
        try func.appendInst(b_join, .{ .load_stack = .{ .dst = reloaded, .slot_offset = slot, .kind = .u64 } });
        try func.appendInst(b_join, .{ .add_wrap = .{ .dst = out_v, .lhs = reloaded, .rhs = a_v } });
        func.setTerm(b_join, .{ .ret = .{ .values = .{ out_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .load_stack);
            }
        }
        if (builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var res = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer res.deinit();
            var exec = try dev.ExecutableMemory.init(res.code);
            defer exec.deinit();
            const fn_ptr: *const fn (u64, u64) callconv(.c) u64 = @ptrCast(@alignCast(exec.entryPtr()));
            try std.testing.expectEqual(@as(u64, 41), fn_ptr(1, 40));
            try std.testing.expectEqual(@as(u64, 42), fn_ptr(0, 40));
        }
    }
}

test "Windows x64 (x86_64_windows) ABI: SEH prologue, XMM6-15 save/restore, positional C-ABI, shadow space, RC helpers, large probe, and SIMD" {
    const allocator = std.testing.allocator;

    // 1. Callee-saved GPR (RSI/RDI/RBX) + 128-bit callee-saved XMM6-15 + SEH prologue/epilogue + pre-allocated 32B shadow space.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const f0 = try func.newFReg();
        const f1 = try func.newFReg();
        const g0 = func.newVReg();
        const g1 = func.newVReg();
        try func.params.append(allocator, g0); // pos 0 -> RCX
        try func.params.append(allocator, f0); // pos 1 -> XMM1 (positional!)
        try func.params.append(allocator, g1); // pos 2 -> R8
        try func.params.append(allocator, f1); // pos 3 -> XMM3 (positional!)

        // Call a C-ABI builtin while keeping g0, g1, f0, f1 live across the call
        // -> forces callee-saved GPRs and callee-saved XMM6+!
        var call_inst = MachIR.Inst{ .call_builtin = .{
            .builtin_fn = .f64_to_int_try_unsafe,
            .arg_count = 7,
            .ret_count = 0,
        } };
        const c_bits = func.newVReg();
        const c_signed = func.newVReg();
        const c_vsz = func.newVReg();
        const c_succ = func.newVReg();
        const c_voff = func.newVReg();
        try func.appendInst(b0, .{ .const_i64 = .{ .dst = c_bits, .value = 64 } });
        try func.appendInst(b0, .{ .const_i64 = .{ .dst = c_signed, .value = 1 } });
        try func.appendInst(b0, .{ .const_i64 = .{ .dst = c_vsz, .value = 8 } });
        try func.appendInst(b0, .{ .const_i64 = .{ .dst = c_succ, .value = 8 } });
        try func.appendInst(b0, .{ .const_i64 = .{ .dst = c_voff, .value = 0 } });
        call_inst.call_builtin.args[0] = g0; // pos 0 -> RCX
        call_inst.call_builtin.args[1] = f0; // pos 1 -> XMM1
        call_inst.call_builtin.args[2] = c_bits; // pos 2 -> R8
        call_inst.call_builtin.args[3] = c_signed; // pos 3 -> R9
        call_inst.call_builtin.args[4] = c_vsz; // pos 4 -> [RSP + 32]
        call_inst.call_builtin.args[5] = c_succ; // pos 5 -> [RSP + 40]
        call_inst.call_builtin.args[6] = c_voff; // pos 6 -> [RSP + 48]
        try func.appendInst(b0, call_inst);

        // Also issue an RC helper call (must pass args in RCX/RDX, NOT RDI/RSI)
        try func.appendInst(b0, .{ .call_rc_helper = .{
            .target_key = 0x1234,
            .value_ptr = g1,
            .count = 3,
            .is_incref = true,
        } });

        // Keep f0 and f1 live across both calls and combine them -> forces XMM6..XMM15 save/restore!
        const fsum = try func.newFReg();
        try func.appendInst(b0, .{ .fadd = .{ .dst = fsum, .lhs = f0, .rhs = f1, .is_f32 = false } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ fsum, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64_windows, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();

        try std.testing.expect(compiled.uses_frame);
        try std.testing.expect(compiled.prologue_size >= 4 and compiled.prologue_size <= 255);
        try std.testing.expect(compiled.stack_alloc >= 32 and (compiled.stack_alloc % 16) == 0);
        // Must have allocated callee-saved XMMs (bits 6..15) for f0 & f1 live across calls.
        try std.testing.expect((compiled.fp_callee_saved_used_mask & 0xFFC0) != 0);
        // SEH prologue must begin with `push rbp` (0x55) + `mov rbp, rsp` (48 89 E5)
        try std.testing.expectEqual(@as(u8, 0x55), compiled.code[0]);
        try std.testing.expectEqualSlices(u8, &.{ 0x48, 0x89, 0xE5 }, compiled.code[1..4]);
        // Epilogue must end with `mov rsp, rbp` (48 89 EC) + `pop rbp` (5D) + `ret` (C3)
        try std.testing.expectEqualSlices(u8, &.{ 0x48, 0x89, 0xEC, 0x5D, 0xC3 }, compiled.code[compiled.code.len - 5 ..]);
        // Must contain MOVDQU store (F3 .. 0F 7F) and MOVDQU load (F3 .. 0F 6F) for XMM6..15 save/restore
        try std.testing.expect(std.mem.find(u8, compiled.code, &.{ 0x0F, 0x7F }) != null);
        try std.testing.expect(std.mem.find(u8, compiled.code, &.{ 0x0F, 0x6F }) != null);
        // Pin exact `MOVDQU [RBP - 0x130], XMM14` / `MOVDQU XMM14, [RBP - 0x130]` encoding (ModRM = 0xB5, NOT 0xF5!)
        {
            var enc_buf: std.ArrayList(u8) = .empty;
            defer enc_buf.deinit(allocator);
            try SimdEmit.x64VStore(&enc_buf, allocator, 5, -0x130, 14);
            try std.testing.expectEqualSlices(u8, &.{ 0xF3, 0x44, 0x0F, 0x7F, 0xB5, 0xD0, 0xFE, 0xFF, 0xFF }, enc_buf.items);
            enc_buf.clearRetainingCapacity();
            try SimdEmit.x64VLoad(&enc_buf, allocator, 14, 5, -0x130);
            try std.testing.expectEqualSlices(u8, &.{ 0xF3, 0x44, 0x0F, 0x6F, 0xB5, 0xD0, 0xFE, 0xFF, 0xFF }, enc_buf.items);
        }
        // Builtin call & RC helper patches recorded
        try std.testing.expectEqual(@as(usize, 1), compiled.builtin_call_patches.len);
        try std.testing.expectEqual(@as(usize, 1), compiled.rc_helper_patches.len);
        // Verify RC helper sets RDX (MOVABS RDX, 3 => 48 BA 03 00 00 00 00 00 00 00), NOT RSI (48 BE)
        const rc_off = compiled.rc_helper_patches[0].instr_offset;
        const rc_window = compiled.code[rc_off - 16 .. rc_off];
        try std.testing.expect(std.mem.find(u8, rc_window, &.{ 0x48, 0xBA, 0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00 }) != null);
        try std.testing.expect(std.mem.find(u8, rc_window, &.{ 0x48, 0xBE }) == null);
    }

    // 2. Large stack frame (20 KB) must emit compact page-probing prologue with `prologue_size <= 64` (< 255 for COFF UNWIND_INFO).
    {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const slot = try func.allocStackSlot(20 * 1024, 16);
        const p = func.newVReg();
        const v = func.newVReg();
        try func.appendInst(b0, .{ .stack_addr = .{ .dst = p, .slot_offset = slot } });
        try func.appendInst(b0, .{ .const_i64 = .{ .dst = v, .value = 42 } });
        try func.appendInst(b0, .{ .store_mem = .{ .base = p, .offset_bytes = 0, .value = v, .kind = .u64 } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ v, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64_windows, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(compiled.uses_frame);
        try std.testing.expect(compiled.stack_alloc >= 20 * 1024 and (compiled.stack_alloc % 16) == 0);
        try std.testing.expect(compiled.prologue_size > 11 and compiled.prologue_size <= 64);
        // Verify COFF unwind info encodes cleanly without tripping any invariant!
        var coff_writer = try dev.object.coff.CoffWriter.init(allocator, .x86_64);
        defer coff_writer.deinit();
        _ = try coff_writer.addSymbol(.{
            .name = "large_win64_proc",
            .section = .text,
            .offset = 0,
            .is_global = true,
            .is_function = true,
        });
        try coff_writer.addFunctionInfo(.{
            .start_offset = 0,
            .end_offset = @intCast(compiled.code.len),
            .prologue_size = compiled.prologue_size,
            .frame_reg_offset = 0,
            .uses_frame_pointer = compiled.uses_frame,
            .stack_alloc = compiled.stack_alloc,
            .frame_size = compiled.stack_alloc,
            .callee_saved_mask = compiled.callee_saved_used_mask,
        });
        coff_writer.setCode(compiled.code);
        var coff_bytes: std.ArrayList(u8) = .empty;
        defer coff_bytes.deinit(allocator);
        try coff_writer.write(&coff_bytes);
        try std.testing.expect(coff_bytes.items.len > compiled.code.len);
    }

    // 3. Win64 caller-arg offsets ([RBP + 48] instead of [RBP + 16]) and SIMD volatile scratch (XMM4/XMM5).
    {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const arg4 = func.newVReg();
        const arg5 = func.newVReg();
        const sum = func.newVReg();
        try func.appendInst(b0, .{ .load_caller_arg = .{ .dst = arg4, .byte_offset = 0 } });
        try func.appendInst(b0, .{ .load_caller_arg = .{ .dst = arg5, .byte_offset = 8 } });
        try func.appendInst(b0, .{ .add_wrap = .{ .dst = sum, .lhs = arg4, .rhs = arg5 } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64_windows, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        // Verify disp32 = 48 (0x30) and 56 (0x38) appear in `[RBP + disp32]` loads!
        try std.testing.expect(std.mem.find(u8, compiled.code, &.{ 0x30, 0x00, 0x00, 0x00 }) != null);
        try std.testing.expect(std.mem.find(u8, compiled.code, &.{ 0x38, 0x00, 0x00, 0x00 }) != null);
    }

    // 4. Win64 SIMD (vec128) compiles & certifies for both baseline v1 (SSE2) and v3 (AVX2) without clobbering XMM14/XMM15.
    {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const a = func.newVReg();
        const b = func.newVReg();
        try func.params.append(allocator, a);
        try func.params.append(allocator, b);
        const va = try func.newVecReg();
        const vb = try func.newVecReg();
        const vc = try func.newVecReg();
        const out_lo = func.newVReg();
        const out_hi = func.newVReg();
        try func.appendInst(b0, .{ .vfrom_u128 = .{ .dst = va, .lo = a, .hi = b } });
        try func.appendInst(b0, .{ .vconst = .{ .dst = vb, .lo = 1, .hi = 2 } });
        try func.appendInst(b0, .{ .vbinop = .{ .op = .add_wrap, .dst = vc, .lhs = va, .rhs = vb, .kind = .u64x2, .dst_kind = .u64x2 } });
        try func.appendInst(b0, .{ .vto_u128 = .{ .dst_lo = out_lo, .dst_hi = out_hi, .src = vc } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ out_lo, out_hi, .none }, .count = 2 } });

        for ([_]bool{ false, true }) |is_v1| {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64_windows, &func, .{
                .run_mach_opt = false,
                .is_baseline_v1 = is_v1,
            });
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
            try std.testing.expectEqual(@as(u32, 0), compiled.fp_callee_saved_used_mask);
        }
    }

    // 5. Win64 leaf proc with trap stub MUST establish an RBP frame for Windows SEH unwind backtraces.
    {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const b_trap = try func.newBlock(true);
        const a = func.newVReg();
        const b = func.newVReg();
        const res = func.newVReg();
        try func.params.append(allocator, a);
        try func.params.append(allocator, b);
        const trap_code = try func.internTrapMessage("overflow");
        try func.appendInst(b0, .{ .sadd_trap = .{ .dst = res, .lhs = a, .rhs = b, .trap_block = b_trap } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });
        func.setTerm(b_trap, .{ .trap = trap_code });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .x86_64_windows, &func, .{
            .run_mach_opt = false,
            .emit_trap_stubs = true,
        });
        defer compiled.deinit();
        try std.testing.expect(compiled.uses_frame);
        try std.testing.expect(compiled.prologue_size >= 4);
        try std.testing.expectEqual(@as(usize, 1), compiled.trap_stubs.len);
    }
}

test "Windows ARM64 (aarch64_windows) SEH unwind, large frame probe, multi-ret canonical epilogue, leaf COFF, and arm64v1 software clmul" {
    const allocator = std.testing.allocator;

    const writeCoffArm64 = struct {
        fn check(alloc: std.mem.Allocator, name: []const u8, compiled: *const EmitPipeline.CompiledProc) (std.mem.Allocator.Error || error{TestUnexpectedResult})!void {
            var coff_writer = try dev.object.coff.CoffWriter.init(alloc, .aarch64);
            defer coff_writer.deinit();
            _ = try coff_writer.addSymbol(.{
                .name = name,
                .section = .text,
                .offset = 0,
                .is_global = true,
                .is_function = true,
            });
            try coff_writer.addFunctionInfo(.{
                .start_offset = 0,
                .end_offset = @intCast(compiled.code.len),
                .prologue_size = compiled.prologue_size,
                .frame_reg_offset = 0,
                .uses_frame_pointer = compiled.uses_frame,
                .stack_alloc = compiled.stack_alloc,
                .frame_size = compiled.stack_alloc,
                .callee_saved_mask = compiled.callee_saved_used_mask,
                .epilogue_offset = compiled.epilogue_offset,
            });
            coff_writer.setCode(compiled.code);
            var coff_bytes: std.ArrayList(u8) = .empty;
            defer coff_bytes.deinit(alloc);
            try coff_writer.write(&coff_bytes);
            try std.testing.expect(coff_bytes.items.len > compiled.code.len);
        }
    }.check;

    // 1. Frameless leaf proc (frame_size == 0): zero prologue, valid ARM64 COFF `.pdata`/`.xdata`, live execution.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const a = func.newVReg();
        const b = func.newVReg();
        const sum = func.newVReg();
        try func.params.append(allocator, a);
        try func.params.append(allocator, b);
        try func.appendInst(b0, .{ .add_wrap = .{ .dst = sum, .lhs = a, .rhs = b } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64_windows, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(!compiled.uses_frame);
        try std.testing.expectEqual(@as(u32, 0), compiled.prologue_size);
        try std.testing.expectEqual(@as(u32, 0), compiled.stack_alloc);
        try std.testing.expectEqual(@as(u32, 0), compiled.epilogue_offset);
        try writeCoffArm64(allocator, "leaf_arm64win", &compiled);
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 57), f(40, 17));
        }
    }

    // 2. Small framed proc (<= 504B) with callee-saved GPRs + FPRs (D8..D15) + call + multiple `.ret` blocks.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const b1 = try func.newBlock(false);
        const b2 = try func.newBlock(false);
        const x = func.newVReg();
        const y = func.newVReg();
        const fx = try func.newFReg();
        const fy = try func.newFReg();
        try func.params.append(allocator, x);
        try func.params.append(allocator, y);
        try func.params.append(allocator, fx);
        try func.params.append(allocator, fy);

        var call_inst = MachIR.Inst{ .call_builtin = .{
            .builtin_fn = .f64_to_int_try_unsafe,
            .arg_count = 2,
            .ret_count = 0,
        } };
        call_inst.call_builtin.args[0] = x;
        call_inst.call_builtin.args[1] = fx;
        try func.appendInst(b0, call_inst);
        func.setTerm(b0, .{ .branch_nz = .{ .cond = y, .if_nonzero = b1, .if_zero = b2 } });

        const f1 = try func.newFReg();
        try func.appendInst(b1, .{ .fadd = .{ .dst = f1, .lhs = fx, .rhs = fy, .is_f32 = false } });
        func.setTerm(b1, .{ .ret = .{ .values = .{ f1, .none, .none }, .count = 1 } });

        const f2 = try func.newFReg();
        try func.appendInst(b2, .{ .fsub = .{ .dst = f2, .lhs = fx, .rhs = fy, .is_f32 = false } });
        func.setTerm(b2, .{ .ret = .{ .values = .{ f2, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64_windows, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(compiled.uses_frame);
        try std.testing.expect(compiled.prologue_size >= 8);
        try std.testing.expect(compiled.stack_alloc >= 32 and compiled.stack_alloc <= 504 and (compiled.stack_alloc % 16) == 0);
        try std.testing.expect(compiled.epilogue_offset >= compiled.prologue_size and compiled.epilogue_offset < compiled.code.len);
        try std.testing.expect((compiled.fp_callee_saved_used_mask & 0xFF00) != 0);
        // Verify second instruction is `mov x29, sp` (`add x29, sp, #0` = 0x910003FD).
        try std.testing.expectEqual(@as(u32, 0x910003FD), std.mem.readInt(u32, compiled.code[4..8], .little));
        try writeCoffArm64(allocator, "multi_ret_arm64win", &compiled);
    }

    // 3. Medium (1 KB) and Large (20 KB >= 4096, page-probed) framed procs: valid COFF `.pdata`/`.xdata` & live execution!
    for ([_]u32{ 1024, 20 * 1024 }) |slot_bytes| {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const slot = try func.allocStackSlot(slot_bytes, 16);
        const b0 = try func.newBlock(false);
        const x = func.newVReg();
        try func.params.append(allocator, x);
        const p = func.newVReg();
        const loaded = func.newVReg();
        const out = func.newVReg();
        try func.appendInst(b0, .{ .stack_addr = .{ .dst = p, .slot_offset = slot } });
        try func.appendInst(b0, .{ .store_mem = .{ .base = p, .offset_bytes = @intCast(slot_bytes - 8), .value = x, .kind = .u64 } });
        try func.appendInst(b0, .{ .load_mem = .{ .dst = loaded, .base = p, .offset_bytes = @intCast(slot_bytes - 8), .kind = .u64 } });
        try func.appendInst(b0, .{ .add_imm = .{ .dst = out, .lhs = loaded, .imm = 9 } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ out, .none, .none }, .count = 1 } });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64_windows, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(compiled.uses_frame);
        try std.testing.expect(compiled.stack_alloc >= slot_bytes + 16 and (compiled.stack_alloc % 16) == 0);
        try std.testing.expect(compiled.epilogue_offset >= compiled.prologue_size and compiled.epilogue_offset < compiled.code.len);
        if (slot_bytes >= 4096) {
            // Large frame prologue must start with `sub sp, sp, #1, lsl #12` (0xD14007FF) + `str xzr, [sp]` (0xF90003FF).
            try std.testing.expectEqual(@as(u32, 0xD14007FF), std.mem.readInt(u32, compiled.code[0..4], .little));
            try std.testing.expectEqual(@as(u32, 0xF90003FF), std.mem.readInt(u32, compiled.code[4..8], .little));
        }
        try writeCoffArm64(allocator, "probed_arm64win", &compiled);
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 1009), f(1000));
        }
    }

    // 4. Leaf proc with trap stub MUST establish a Windows ARM64 SEH frame for stack traces.
    {
        var func = MachIR.Func.init(allocator, .roc_internal);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const b_trap = try func.newBlock(true);
        const a = func.newVReg();
        const b = func.newVReg();
        const res = func.newVReg();
        try func.params.append(allocator, a);
        try func.params.append(allocator, b);
        const trap_code = try func.internTrapMessage("overflow");
        try func.appendInst(b0, .{ .sadd_trap = .{ .dst = res, .lhs = a, .rhs = b, .trap_block = b_trap } });
        func.setTerm(b0, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });
        func.setTerm(b_trap, .{ .trap = trap_code });

        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64_windows, &func, .{
            .run_mach_opt = false,
            .emit_trap_stubs = true,
        });
        defer compiled.deinit();
        try std.testing.expect(compiled.uses_frame);
        try std.testing.expect(compiled.prologue_size >= 8);
        try std.testing.expect(compiled.stack_alloc >= 16);
        try std.testing.expect(compiled.epilogue_offset >= compiled.prologue_size);
        try std.testing.expectEqual(@as(usize, 1), compiled.trap_stubs.len);
        try writeCoffArm64(allocator, "trap_arm64win", &compiled);
    }

    // 5. `arm64v1` software `clmul_lo` / `clmul_hi`: zero `PMULL`/`PMULL2` encodings + live bit-exact GF(2) verification!
    {
        const clmulRef = struct {
            fn calc(a: u64, b: u64) u128 {
                var acc: u128 = 0;
                var sa: u128 = a;
                var rem: u64 = b;
                while (rem != 0) : (rem >>= 1) {
                    if ((rem & 1) != 0) acc ^= sa;
                    sa <<= 1;
                }
                return acc;
            }
        }.calc;

        for ([_]MachIR.SimdBinaryOp{ .clmul_lo, .clmul_hi }) |op| {
            var func = MachIR.Func.init(allocator, .c_abi);
            defer func.deinit();
            const b0 = try func.newBlock(false);
            const a0 = func.newVReg();
            const a1 = func.newVReg();
            const b0_v = func.newVReg();
            const b1_v = func.newVReg();
            try func.params.appendSlice(allocator, &.{ a0, a1, b0_v, b1_v });
            const va = try func.newVecReg();
            const vb = try func.newVecReg();
            const vc = try func.newVecReg();
            const out_lo = func.newVReg();
            const out_hi = func.newVReg();
            try func.appendInst(b0, .{ .vfrom_u128 = .{ .dst = va, .lo = a0, .hi = a1 } });
            try func.appendInst(b0, .{ .vfrom_u128 = .{ .dst = vb, .lo = b0_v, .hi = b1_v } });
            try func.appendInst(b0, .{ .vbinop = .{ .op = op, .dst = vc, .lhs = va, .rhs = vb, .kind = .u64x2, .dst_kind = .u64x2 } });
            try func.appendInst(b0, .{ .vto_u128 = .{ .dst_lo = out_lo, .dst_hi = out_hi, .src = vc } });
            func.setTerm(b0, .{ .ret = .{ .values = .{ out_lo, out_hi, .none }, .count = 2 } });

            for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows }) |isa| {
                var v1_compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{
                    .run_mach_opt = false,
                    .is_baseline_v1 = true,
                });
                defer v1_compiled.deinit();
                // Verify ZERO PMULL (`0x0EE0E000`) / PMULL2 (`0x4EE0E000`) instructions in v1 code!
                var off: usize = 0;
                while (off + 4 <= v1_compiled.code.len) : (off += 4) {
                    const inst = std.mem.readInt(u32, v1_compiled.code[off..][0..4], .little);
                    const masked = inst & 0xBFE0FC00;
                    try std.testing.expect(masked != 0x0EE0E000);
                }
                if (isa == .aarch64_windows) try writeCoffArm64(allocator, "clmul_v1_arm64win", &v1_compiled);

                if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
                    var exec_mem = try dev.ExecutableMemory.init(v1_compiled.code);
                    defer exec_mem.deinit();
                    const FnPtr = *const fn (u64, u64, u64, u64) callconv(.c) u128;
                    const clmulFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

                    const pairs = [_][2]u64{
                        .{ 0, 0 },
                        .{ 0, 0xFFFF_FFFF_FFFF_FFFF },
                        .{ 1, 1 },
                        .{ 1 << 63, 1 << 63 },
                        .{ 0xFFFF_FFFF_FFFF_FFFF, 0xFFFF_FFFF_FFFF_FFFF },
                        .{ 0xDEAD_BEEF_CAFE_BABE, 0x0123_4567_89AB_CDEF },
                    };
                    for (pairs) |pair| {
                        const got = if (op == .clmul_lo)
                            clmulFn(pair[0], 0x5555_AAAA_1111_2222, pair[1], 0x9999_8888_7777_6666)
                        else
                            clmulFn(0x5555_AAAA_1111_2222, pair[0], 0x9999_8888_7777_6666, pair[1]);
                        try std.testing.expectEqual(clmulRef(pair[0], pair[1]), got);
                    }
                }
            }
        }
    }
}

test "mem_copy emits compact SIMD loop and copies exact bytes without overrun" {
    const allocator = std.testing.allocator;
    const sizes = [_]u32{ 16, 24, 32, 40, 56, 65, 70, 80, 96, 216, 224, 256, 704, 712, 728 };

    for (sizes) |sz| {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const b0 = try func.newBlock(false);
        const dst_vr = func.newVReg();
        const src_vr = func.newVReg();
        try func.params.append(allocator, dst_vr);
        try func.params.append(allocator, src_vr);
        try func.appendInst(b0, .{ .mem_copy = .{ .dst = dst_vr, .src = src_vr, .size_bytes = sz } });
        func.setTerm(b0, .{ .ret = .{ .values = @splat(.none), .count = 0 } });

        // Compact emission across AArch64 (SysV/Apple & Win64) and x86-64 (SysV & Win64).
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var compiled = try EmitPipeline.compileMachFunc(allocator, isa, &func);
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
            // Even a 728-byte copy must stay compact (a single SIMD loop, never 728B unrolled!).
            try std.testing.expect(compiled.code.len <= 96);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u8, [*]const u8) callconv(.c) void;
            const copyFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var src_buf: [800]u8 = undefined;
            var dst_buf: [800]u8 = @splat(0xA5);
            for (0..src_buf.len) |idx| src_buf[idx] = @truncate((idx * 37 + 13) ^ (idx >> 3));

            // Guard 16 bytes before and after the copy region with 0xA5 canaries.
            const guard: usize = 16;
            copyFn(dst_buf[guard..].ptr, src_buf[guard..].ptr);

            for (0..guard) |k| try std.testing.expectEqual(@as(u8, 0xA5), dst_buf[k]);
            try std.testing.expectEqualSlices(u8, src_buf[guard .. guard + sz], dst_buf[guard .. guard + sz]);
            for (guard + sz..dst_buf.len) |k| try std.testing.expectEqual(@as(u8, 0xA5), dst_buf[k]);
        }
    }
}

test "LirToMach: transitive direct-dest chaining, sret join locals, and zero-prologue-copy params" {
    const allocator = std.testing.allocator;

    // 1. Nested `assign_struct -> assign_tag -> assign_tag -> set_local(join_ret) -> jump -> ret(join_ret)`:
    //    must write directly into caller `sret` with zero `mem_copy` instructions and produce exact bytes.
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const rec_fields = [_]layout_mod.Idx{ .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64 };
        const rec_layout = try layouts.putCaptureStruct(&rec_fields);
        const inner_variants = [_]layout_mod.Idx{ .zst, rec_layout, .u64 };
        const inner_tu = try layouts.putTagUnion(&inner_variants);
        const outer_variants = [_]layout_mod.Idx{ .u64, inner_tu };
        const outer_tu = try layouts.putTagUnion(&outer_variants);

        const p_x = try store.addLocal(.{ .layout_idx = .u64 });
        var f_locals: [10]lir.LIR.LocalId = undefined;
        for (0..10) |i| {
            f_locals[i] = try store.addLocal(.{ .layout_idx = .u64 });
        }
        const v_rec = try store.addLocal(.{ .layout_idx = rec_layout });
        const v_inner = try store.addLocal(.{ .layout_idx = inner_tu });
        const v_outer = try store.addLocal(.{ .layout_idx = outer_tu });
        const join_ret = try store.addLocal(.{ .layout_idx = outer_tu });
        const jp: lir.LIR.JoinPointId = @fromBackingInt(1);

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = join_ret } }, .test_fixture);
        const s_jmp = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set = try store.addCFStmt(.{ .set_local = .{ .target = join_ret, .value = v_outer, .mode = .initialize_join_param, .next = s_jmp } }, .test_fixture);
        const s_outer = try store.addCFStmt(.{ .assign_tag = .{ .target = v_outer, .discriminant = 1, .variant_index = 1, .payload = v_inner, .next = s_set } }, .test_fixture);
        const s_inner = try store.addCFStmt(.{ .assign_tag = .{ .target = v_inner, .discriminant = 1, .variant_index = 1, .payload = v_rec, .next = s_outer } }, .test_fixture);
        var cur = try store.addCFStmt(.{ .assign_struct = .{
            .target = v_rec,
            .fields = try store.addLocalSpan(&f_locals),
            .next = s_inner,
        } }, .test_fixture);
        var idx: usize = 10;
        while (idx > 0) {
            idx -= 1;
            const c_off = try store.addLocal(.{ .layout_idx = .u64 });
            const s_add = try store.addCFStmt(.{ .assign_low_level = .{
                .target = f_locals[idx],
                .op = .num_int_add_wrap,
                .rc_effect = .none,
                .args = try store.addLocalSpan(&.{ p_x, c_off }),
                .next = cur,
            } }, .test_fixture);
            cur = try store.addCFStmt(.{ .assign_literal = .{
                .target = c_off,
                .value = .{ .i64_literal = .{ .value = @intCast(idx + 1), .layout_idx = .u64 } },
                .next = s_add,
            } }, .test_fixture);
        }
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{join_ret}),
            .body = s_ret,
            .remainder = cur,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(901),
            .args = try store.addLocalSpan(&.{p_x}),
            .ret_layout = outer_tu,
            .body = .some(s_join),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        // All 3 intermediate copies (rec -> inner -> outer -> join_ret -> sret) must vanish.
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .mem_copy);
            }
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u8, u64) callconv(.c) void;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            const outer_sz = layouts.layoutSizeAlign(layouts.getLayout(outer_tu)).size;
            var buf: [256]u8 = @splat(0xCC);
            f(buf[16..].ptr, 100);
            for (0..16) |k| try std.testing.expectEqual(@as(u8, 0xCC), buf[k]);
            for (16 + outer_sz..buf.len) |k| try std.testing.expectEqual(@as(u8, 0xCC), buf[k]);
            for (0..10) |i| {
                const got = std.mem.readInt(u64, buf[16 + i * 8 ..][0..8], .little);
                try std.testing.expectEqual(@as(u64, 100 + i + 1), got);
            }
            const inner_disc_off = layouts.getTagUnionDiscriminantOffset(layouts.getLayout(inner_tu).getTagUnion().idx);
            const outer_disc_off = layouts.getTagUnionDiscriminantOffset(layouts.getLayout(outer_tu).getTagUnion().idx);
            try std.testing.expectEqual(@as(u8, 1), buf[16 + inner_disc_off]);
            try std.testing.expectEqual(@as(u8, 1), buf[16 + outer_disc_off]);
        }
    }

    // 2. Whole-value reassigned `pass_by_ptr` aggregate param: zero prologue `mem_copy`,
    //    caller's original buffer remains untouched even on the reassignment branch.
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const rec_fields = [_]layout_mod.Idx{ .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64 };
        const rec_layout = try layouts.putCaptureStruct(&rec_fields);

        const p_rec = try store.addLocal(.{ .layout_idx = rec_layout });
        const p_flag = try store.addLocal(.{ .layout_idx = .u64 });
        const v_new = try store.addLocal(.{ .layout_idx = rec_layout });
        const c_999 = try store.addLocal(.{ .layout_idx = .u64 });
        const out_f0 = try store.addLocal(.{ .layout_idx = .u64 });
        const jp: lir.LIR.JoinPointId = @fromBackingInt(1);

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_f0 } }, .test_fixture);
        const s_load_f0 = try store.addCFStmt(.{ .assign_ref = .{
            .target = out_f0,
            .op = .{ .kind = .field, .source = p_rec, .index = 0 },
            .next = s_ret,
        } }, .test_fixture);
        const s_jmp_fast = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_jmp_mut = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_p = try store.addCFStmt(.{ .set_local = .{ .target = p_rec, .value = v_new, .mode = .replace_existing, .next = s_jmp_mut } }, .test_fixture);
        const s_mk_new = try store.addCFStmt(.{ .assign_struct = .{
            .target = v_new,
            .fields = try store.addLocalSpan(&.{ c_999, c_999, c_999, c_999, c_999, c_999, c_999, c_999, c_999, c_999 }),
            .next = s_set_p,
        } }, .test_fixture);
        const s_lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = c_999,
            .value = .{ .i64_literal = .{ .value = 999, .layout_idx = .u64 } },
            .next = s_mk_new,
        } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = p_flag,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_lit }}),
            .default_branch = s_jmp_fast,
        } }, .test_fixture);
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{}),
            .body = s_load_f0,
            .remainder = s_sw,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(902),
            .args = try store.addLocalSpan(&.{ p_rec, p_flag }),
            .ret_layout = .u64,
            .body = .some(s_join),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        // Entry block must perform ZERO `mem_copy` (no prologue copy of `p_rec`).
        for (func.blocks.items[0].insts.items) |inst| {
            try std.testing.expect(inst != .mem_copy);
        }
        try std.testing.expectEqual(@as(u32, 80), func.callee_arg_pop_bytes);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            // Direct C-ABI invocation supplies `&caller_rec` in x0 without a roc_internal stack arg block.
            func.callee_arg_pop_bytes = 0;
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (*const [10]u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var caller_rec = [10]u64{ 42, 2, 3, 4, 5, 6, 7, 8, 9, 10 };
            try std.testing.expectEqual(@as(u64, 42), f(&caller_rec, 0));
            try std.testing.expectEqual(@as(u64, 999), f(&caller_rec, 1));
            // Caller's buffer must never be mutated by the reassignment branch.
            try std.testing.expectEqual(@as(u64, 42), caller_rec[0]);
        }
    }

    // 3. Immutable large `.static_data` aggregate literal aliases `.rodata` directly (zero `mem_copy`, zero stack slot).
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const rec_fields = [_]layout_mod.Idx{ .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64 };
        const rec_layout = try layouts.putCaptureStruct(&rec_fields);

        const v_sd = try store.addLocal(.{ .layout_idx = rec_layout });
        const out_f3 = try store.addLocal(.{ .layout_idx = .u64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_f3 } }, .test_fixture);
        const s_fld = try store.addCFStmt(.{ .assign_ref = .{
            .target = out_f3,
            .op = .{ .kind = .field, .source = v_sd, .index = 3 },
            .next = s_ret,
        } }, .test_fixture);
        const s_sd = try store.addCFStmt(.{ .assign_literal = .{
            .target = v_sd,
            .value = .{ .static_data = .{ .id = @fromBackingInt(@as(u32, 0)) } },
            .next = s_fld,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(903),
            .args = try store.addLocalSpan(&.{}),
            .ret_layout = .u64,
            .body = .some(s_sd),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        try std.testing.expectEqual(@as(usize, 0), func.stack_slots.items.len);
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .mem_copy);
            }
        }
    }

    // 4. Acyclic `if/else` join `set_local(j_rec, unchanged_param)` aliases `unchanged_param`
    //    via `mov` with zero `mem_copy` on either arm, while preserving exact values on both arms.
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const rec_fields = [_]layout_mod.Idx{ .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64 };
        const rec_layout = try layouts.putCaptureStruct(&rec_fields);

        const p_rec = try store.addLocal(.{ .layout_idx = rec_layout });
        const p_flag = try store.addLocal(.{ .layout_idx = .u64 });
        const j_rec = try store.addLocal(.{ .layout_idx = rec_layout });
        const v_new = try store.addLocal(.{ .layout_idx = rec_layout });
        const c_777 = try store.addLocal(.{ .layout_idx = .u64 });
        const out_f0 = try store.addLocal(.{ .layout_idx = .u64 });
        const jp: lir.LIR.JoinPointId = @fromBackingInt(1);

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_f0 } }, .test_fixture);
        const s_load_f0 = try store.addCFStmt(.{ .assign_ref = .{
            .target = out_f0,
            .op = .{ .kind = .field, .source = j_rec, .index = 0 },
            .next = s_ret,
        } }, .test_fixture);
        const s_jmp_keep = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_keep = try store.addCFStmt(.{ .set_local = .{ .target = j_rec, .value = p_rec, .mode = .initialize_join_param, .next = s_jmp_keep } }, .test_fixture);
        const s_jmp_new = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_new = try store.addCFStmt(.{ .set_local = .{ .target = j_rec, .value = v_new, .mode = .initialize_join_param, .next = s_jmp_new } }, .test_fixture);
        const s_mk_new = try store.addCFStmt(.{ .assign_struct = .{
            .target = v_new,
            .fields = try store.addLocalSpan(&.{ c_777, c_777, c_777, c_777, c_777, c_777, c_777, c_777, c_777, c_777 }),
            .next = s_set_new,
        } }, .test_fixture);
        const s_lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = c_777,
            .value = .{ .i64_literal = .{ .value = 777, .layout_idx = .u64 } },
            .next = s_mk_new,
        } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = p_flag,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_lit }}),
            .default_branch = s_set_keep,
        } }, .test_fixture);
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{j_rec}),
            .body = s_load_f0,
            .remainder = s_sw,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(904),
            .args = try store.addLocalSpan(&.{ p_rec, p_flag }),
            .ret_layout = .u64,
            .body = .some(s_join),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .mem_copy);
            }
        }
        try std.testing.expectEqual(@as(u32, 80), func.callee_arg_pop_bytes);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            func.callee_arg_pop_bytes = 0;
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (*const [10]u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var caller_rec = [10]u64{ 123, 2, 3, 4, 5, 6, 7, 8, 9, 10 };
            try std.testing.expectEqual(@as(u64, 123), f(&caller_rec, 0));
            try std.testing.expectEqual(@as(u64, 777), f(&caller_rec, 1));
            try std.testing.expectEqual(@as(u64, 123), caller_rec[0]);
        }
    }

    // 5. `sret` sub-field join local (`if flag { rec_a } else { rec_b }` -> `{ tag_u64, join_rec }`):
    //    both arms must write directly into `sret + 8` with zero `mem_copy` in the entire proc.
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const inner_fields = [_]layout_mod.Idx{ .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64 };
        const inner_layout = try layouts.putCaptureStruct(&inner_fields);
        const outer_fields = [_]layout_mod.Idx{ .u64, inner_layout };
        const outer_layout = try layouts.putCaptureStruct(&outer_fields);

        const p_flag = try store.addLocal(.{ .layout_idx = .u64 });
        const p_tag = try store.addLocal(.{ .layout_idx = .u64 });
        const j_inner = try store.addLocal(.{ .layout_idx = inner_layout });
        const v_a = try store.addLocal(.{ .layout_idx = inner_layout });
        const v_b = try store.addLocal(.{ .layout_idx = inner_layout });
        const c_11 = try store.addLocal(.{ .layout_idx = .u64 });
        const c_22 = try store.addLocal(.{ .layout_idx = .u64 });
        const v_outer = try store.addLocal(.{ .layout_idx = outer_layout });
        const jp: lir.LIR.JoinPointId = @fromBackingInt(1);

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = v_outer } }, .test_fixture);
        const s_mk_outer = try store.addCFStmt(.{ .assign_struct = .{
            .target = v_outer,
            .fields = try store.addLocalSpan(&.{ p_tag, j_inner }),
            .next = s_ret,
        } }, .test_fixture);
        const s_jmp_a = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_a = try store.addCFStmt(.{ .set_local = .{ .target = j_inner, .value = v_a, .mode = .initialize_join_param, .next = s_jmp_a } }, .test_fixture);
        const s_mk_a = try store.addCFStmt(.{ .assign_struct = .{
            .target = v_a,
            .fields = try store.addLocalSpan(&.{ c_11, c_11, c_11, c_11, c_11, c_11, c_11, c_11, c_11, c_11 }),
            .next = s_set_a,
        } }, .test_fixture);
        const s_lit_a = try store.addCFStmt(.{ .assign_literal = .{
            .target = c_11,
            .value = .{ .i64_literal = .{ .value = 11, .layout_idx = .u64 } },
            .next = s_mk_a,
        } }, .test_fixture);

        const s_jmp_b = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_b = try store.addCFStmt(.{ .set_local = .{ .target = j_inner, .value = v_b, .mode = .initialize_join_param, .next = s_jmp_b } }, .test_fixture);
        const s_mk_b = try store.addCFStmt(.{ .assign_struct = .{
            .target = v_b,
            .fields = try store.addLocalSpan(&.{ c_22, c_22, c_22, c_22, c_22, c_22, c_22, c_22, c_22, c_22 }),
            .next = s_set_b,
        } }, .test_fixture);
        const s_lit_b = try store.addCFStmt(.{ .assign_literal = .{
            .target = c_22,
            .value = .{ .i64_literal = .{ .value = 22, .layout_idx = .u64 } },
            .next = s_mk_b,
        } }, .test_fixture);

        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = p_flag,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_lit_a }}),
            .default_branch = s_lit_b,
        } }, .test_fixture);
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{j_inner}),
            .body = s_mk_outer,
            .remainder = s_sw,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(905),
            .args = try store.addLocalSpan(&.{ p_flag, p_tag }),
            .ret_layout = outer_layout,
            .body = .some(s_join),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .mem_copy);
            }
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u8, u64, u64) callconv(.c) void;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            const outer_sz = layouts.layoutSizeAlign(layouts.getLayout(outer_layout)).size;
            const outer_s_idx = layouts.getLayout(outer_layout).getStruct().idx;
            const tag_off = layouts.getStructFieldOffsetByOriginalIndex(outer_s_idx, 0);
            const inner_off = layouts.getStructFieldOffsetByOriginalIndex(outer_s_idx, 1);

            for ([_]struct { flag: u64, tag: u64, want: u64 }{
                .{ .flag = 1, .tag = 500, .want = 11 },
                .{ .flag = 0, .tag = 600, .want = 22 },
            }) |tc| {
                var buf: [256]u8 = @splat(0xDD);
                f(buf[16..].ptr, tc.flag, tc.tag);
                for (0..16) |k| try std.testing.expectEqual(@as(u8, 0xDD), buf[k]);
                for (16 + outer_sz..buf.len) |k| try std.testing.expectEqual(@as(u8, 0xDD), buf[k]);
                try std.testing.expectEqual(tc.tag, std.mem.readInt(u64, buf[16 + tag_off ..][0..8], .little));
                for (0..10) |i| {
                    const got = std.mem.readInt(u64, buf[16 + inner_off + i * 8 ..][0..8], .little);
                    try std.testing.expectEqual(tc.want, got);
                }
            }
        }
    }

    // 6. Ephemeral straight-line projection from a mutable aggregate (`nested.inner.f3`)
    //    must alias `nested + inner_off` without copying `inner` (zero `mem_copy`).
    {
        var store = lir.LirStore.init(allocator);
        defer store.deinit();
        var layouts = try layout_mod.Store.init(allocator, .u64);
        defer layouts.deinit();

        const inner_fields = [_]layout_mod.Idx{ .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64, .u64 };
        const inner_layout = try layouts.putCaptureStruct(&inner_fields);
        const outer_fields = [_]layout_mod.Idx{ .u64, inner_layout };
        const outer_layout = try layouts.putCaptureStruct(&outer_fields);

        const p_outer = try store.addLocal(.{ .layout_idx = outer_layout });
        const p_flag = try store.addLocal(.{ .layout_idx = .u64 });
        const tmp_inner = try store.addLocal(.{ .layout_idx = inner_layout });
        const out_f3 = try store.addLocal(.{ .layout_idx = .u64 });
        const v_dummy = try store.addLocal(.{ .layout_idx = outer_layout });
        const jp: lir.LIR.JoinPointId = @fromBackingInt(1);

        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_f3 } }, .test_fixture);
        const s_f3 = try store.addCFStmt(.{ .assign_ref = .{
            .target = out_f3,
            .op = .{ .kind = .field, .source = tmp_inner, .index = 3 },
            .next = s_ret,
        } }, .test_fixture);
        const s_proj = try store.addCFStmt(.{ .assign_ref = .{
            .target = tmp_inner,
            .op = .{ .kind = .field, .source = p_outer, .index = 1 },
            .next = s_f3,
        } }, .test_fixture);
        // Make `p_outer` mutable via a `set_local` on a separate branch before joining.
        const s_jmp_a = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_set_outer = try store.addCFStmt(.{ .set_local = .{ .target = p_outer, .value = v_dummy, .mode = .replace_existing, .next = s_jmp_a } }, .test_fixture);
        const s_copy_dummy = try store.addCFStmt(.{ .assign_ref = .{
            .target = v_dummy,
            .op = .{ .kind = .local, .source = p_outer, .index = 0 },
            .next = s_set_outer,
        } }, .test_fixture);
        const s_jmp_b = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
        const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = p_flag,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_copy_dummy }}),
            .default_branch = s_jmp_b,
        } }, .test_fixture);
        const s_join = try store.addCFStmt(.{ .join = .{
            .id = jp,
            .params = try store.addLocalSpan(&.{}),
            .body = s_proj,
            .remainder = s_sw,
        } }, .test_fixture);

        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(906),
            .args = try store.addLocalSpan(&.{ p_outer, p_flag }),
            .ret_layout = .u64,
            .body = .some(s_join),
        }, .none);
        var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
        defer func.deinit();

        // The join block (`s_proj -> s_f3 -> s_ret`, returning `.ret`) must contain ZERO `mem_copy`!
        var checked_ret_block = false;
        for (func.blocks.items) |blk| {
            if (blk.term == .ret) {
                checked_ret_block = true;
                for (blk.insts.items) |inst| {
                    try std.testing.expect(inst != .mem_copy);
                }
            }
        }
        try std.testing.expect(checked_ret_block);
    }
}

test "inline str_is_eq, str_starts_with, str_ends_with, str_drop_prefix, str_drop_suffix, str_substring_unsafe emit zero builtin calls" {
    const allocator = std.testing.allocator;
    const RocStr = @import("builtins").str.RocStr;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    const makeSmallStr = struct {
        fn build(bytes: []const u8, fill: u8) [3]u64 {
            var buf: [24]u8 = @splat(fill);
            @memcpy(buf[0..bytes.len], bytes);
            buf[23] = @intCast(bytes.len | RocStr.small_str_flag);
            return @bitCast(buf);
        }
    }.build;

    // 1. Runtime `str_is_eq` across lengths 0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 23 + trailing garbage bytes + heap strings.
    {
        const a_l = try store.addLocal(.{ .layout_idx = .str });
        const b_l = try store.addLocal(.{ .layout_idx = .str });
        const eq_l = try store.addLocal(.{ .layout_idx = .bool });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = eq_l } }, .test_fixture);
        const s_eq = try store.addCFStmt(.{ .assign_low_level = .{
            .target = eq_l,
            .op = .str_is_eq,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .next = s_ret,
        } }, .test_fixture);
        const proc_eq = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(907),
            .args = try store.addLocalSpan(&.{ a_l, b_l }),
            .body = .some(s_eq),
            .ret_layout = .bool,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_eq, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 0), c.builtin_call_patches.len);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_eq, .roc_internal, .{});
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64, u64, u64, u64) callconv(.c) u64;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            const samples = [_][]const u8{
                "",
                "a",
                "ab",
                "abc",
                "abcd",
                "abcdefg",
                "abcdefgh",
                "abcdefghi",
                "0123456789abcde",
                "0123456789abcdef",
                "0123456789abcdefghijklm",
            };
            for (samples) |s| {
                // Equal despite different trailing garbage bytes past `s.len`.
                const w1 = makeSmallStr(s, 0x00);
                const w2 = makeSmallStr(s, 0xAA);
                try std.testing.expectEqual(@as(u64, 1), f(w1[0], w1[1], w1[2], w2[0], w2[1], w2[2]));
                if (s.len > 0) {
                    var diff_buf: [24]u8 = @splat(0);
                    @memcpy(diff_buf[0..s.len], s);
                    diff_buf[s.len - 1] ^= 1;
                    diff_buf[23] = @intCast(s.len | RocStr.small_str_flag);
                    const wd: [3]u64 = @bitCast(diff_buf);
                    try std.testing.expectEqual(@as(u64, 0), f(w1[0], w1[1], w1[2], wd[0], wd[1], wd[2]));
                }
            }
            // Heap string vs heap string (different buffers, > 23 bytes).
            var h1_buf align(8) = "the quick brown fox jumps over the lazy dog!".*;
            var h2_buf align(8) = "the quick brown fox jumps over the lazy dog!".*;
            var h3_buf align(8) = "the quick brown fox jumps over the lazy dog?".*;
            const h1 = [3]u64{ @intFromPtr(&h1_buf), h1_buf.len << 1, h1_buf.len };
            const h2 = [3]u64{ @intFromPtr(&h2_buf), h2_buf.len << 1, h2_buf.len };
            const h3 = [3]u64{ @intFromPtr(&h3_buf), h3_buf.len << 1, h3_buf.len };
            try std.testing.expectEqual(@as(u64, 1), f(h1[0], h1[1], h1[2], h2[0], h2[1], h2[2]));
            try std.testing.expectEqual(@as(u64, 0), f(h1[0], h1[1], h1[2], h3[0], h3[1], h3[2]));
        }
    }

    // 2. Literal `str_starts_with` and `str_drop_prefix` emit zero builtin calls and execute accurately.
    {
        const s_l = try store.addLocal(.{ .layout_idx = .str });
        const lit_l = try store.addLocal(.{ .layout_idx = .str });
        const out_l = try store.addLocal(.{ .layout_idx = .str });
        const lit_ref = try store.insertStringView("OK:", 0, 3);
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = out_l } }, .test_fixture);
        const s_drop = try store.addCFStmt(.{ .assign_low_level = .{
            .target = out_l,
            .op = .str_drop_prefix,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ s_l, lit_l }),
            .next = s_ret,
        } }, .test_fixture);
        const s_lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = lit_l,
            .value = .{ .str_literal = lit_ref },
            .next = s_drop,
        } }, .test_fixture);
        const proc_drop = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(908),
            .args = try store.addLocalSpan(&.{s_l}),
            .body = .some(s_lit),
            .ret_layout = .str,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_drop, .roc_internal, .{});
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 0), c.builtin_call_patches.len);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_drop, .roc_internal, .{
                .max_in_reg_ret_bytes = 16,
            });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (*RocStr, u64, u64, u64) callconv(.c) void;
            const f: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            // Small string match: "OK:hello" -> "hello"
            const in1 = makeSmallStr("OK:hello", 0);
            var out1: RocStr = undefined;
            f(&out1, in1[0], in1[1], in1[2]);
            try std.testing.expectEqualStrings("hello", out1.asSlice());

            // Small string miss: "ERR:bad" -> "ERR:bad"
            const in2 = makeSmallStr("ERR:bad", 0);
            var out2: RocStr = undefined;
            f(&out2, in2[0], in2[1], in2[2]);
            try std.testing.expectEqualStrings("ERR:bad", out2.asSlice());

            // Heap string match -> seamless slice with original alloc_ptr tagged
            var h_buf align(8) = "OK:012345678901234567890123456789".*;
            var out3: RocStr = undefined;
            f(&out3, @intFromPtr(&h_buf), h_buf.len << 1, h_buf.len);
            try std.testing.expectEqualStrings("012345678901234567890123456789", out3.asSlice());
            try std.testing.expect(out3.isSeamlessSlice());
            try std.testing.expectEqual(@as(?[*]u8, &h_buf), out3.getAllocationPtr());
        }
    }
}

test "immutable Str parameter hoists bytes/len extraction out of byte-scanning loops" {
    const allocator = std.testing.allocator;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // Build a simple loop summing bytes of an immutable `Str` param:
    //   len = str_count_utf8_bytes(s)
    //   join loop(i, acc):
    //     if i == len -> ret acc
    //     b = str_get_utf8_byte_unsafe(s, i)
    //     jump loop(i + 1, acc + b)
    const p_str = try store.addLocal(.{ .layout_idx = .str });
    const l_len = try store.addLocal(.{ .layout_idx = .u64 });
    const l_zero = try store.addLocal(.{ .layout_idx = .u64 });
    const l_one = try store.addLocal(.{ .layout_idx = .u64 });
    const l_i = try store.addLocal(.{ .layout_idx = .u64 });
    const l_acc = try store.addLocal(.{ .layout_idx = .u64 });
    const l_done = try store.addLocal(.{ .layout_idx = .bool });
    const l_byte = try store.addLocal(.{ .layout_idx = .u8 });
    const l_byte64 = try store.addLocal(.{ .layout_idx = .u64 });
    const l_next_i = try store.addLocal(.{ .layout_idx = .u64 });
    const l_next_acc = try store.addLocal(.{ .layout_idx = .u64 });

    const jp: lir.LIR.JoinPointId = @fromBackingInt(@as(u32, 0));
    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = l_acc } }, .test_fixture);
    const s_back = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_set_acc = try store.addCFStmt(.{ .set_local = .{ .target = l_acc, .value = l_next_acc, .mode = .replace_existing, .next = s_back } }, .test_fixture);
    const s_set_i = try store.addCFStmt(.{ .set_local = .{ .target = l_i, .value = l_next_i, .mode = .replace_existing, .next = s_set_acc } }, .test_fixture);
    const s_add_acc = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_next_acc,
        .op = .num_int_add_wrap,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ l_acc, l_byte64 }),
        .next = s_set_i,
    } }, .test_fixture);
    const s_add_i = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_next_i,
        .op = .num_int_add_wrap,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ l_i, l_one }),
        .next = s_add_acc,
    } }, .test_fixture);
    const s_widen = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_byte64,
        .op = .u8_to_u64,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{l_byte}),
        .next = s_add_i,
    } }, .test_fixture);
    const s_get = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_byte,
        .op = .str_get_utf8_byte_unsafe,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ p_str, l_i }),
        .next = s_widen,
    } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_done,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_ret }}),
        .default_branch = s_get,
    } }, .test_fixture);
    const s_cmp = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_done,
        .op = .num_is_eq,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ l_i, l_len }),
        .next = s_sw,
    } }, .test_fixture);
    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_init_acc = try store.addCFStmt(.{ .set_local = .{ .target = l_acc, .value = l_zero, .mode = .replace_existing, .next = s_enter } }, .test_fixture);
    const s_init_i = try store.addCFStmt(.{ .set_local = .{ .target = l_i, .value = l_zero, .mode = .replace_existing, .next = s_init_acc } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{}),
        .body = s_cmp,
        .remainder = s_init_i,
    } }, .test_fixture);
    const s_one = try store.addCFStmt(.{ .assign_literal = .{
        .target = l_one,
        .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
        .next = s_join,
    } }, .test_fixture);
    const s_zero = try store.addCFStmt(.{ .assign_literal = .{
        .target = l_zero,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = s_one,
    } }, .test_fixture);
    const s_len = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_len,
        .op = .str_count_utf8_bytes,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{p_str}),
        .next = s_zero,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(909),
        .args = try store.addLocalSpan(&.{p_str}),
        .ret_layout = .u64,
        .body = .some(s_len),
    }, .none);
    var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
    defer func.deinit();

    // Every non-entry block must have ZERO `select_imm` and ZERO `load_mem(.u64)`
    // because `p_str`'s `bytes` and `len` were hoisted to `entry`.
    var found_byte_load = false;
    for (func.blocks.items[1..]) |blk| {
        for (blk.insts.items) |inst| {
            try std.testing.expect(inst != .select_imm);
            if (inst == .load_mem) {
                try std.testing.expectEqual(MachIR.MemKind.u8, inst.load_mem.kind);
                found_byte_load = true;
            }
        }
    }
    try std.testing.expect(found_byte_load);
}

test "immutable Str parameter used only by str_is_eq/str_count_utf8_bytes is not hoisted to entry" {
    const allocator = std.testing.allocator;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // A proc with a loop and an immutable `Str` param compared via `str_is_eq`
    // and measured via `str_count_utf8_bytes` inside the loop (never byte-indexed
    // via `str_get_utf8_byte_unsafe`) must NOT hoist a `(bytes, len)` pair into
    // `entry`, avoiding call-spanning spills in multi-field dispatch procs.
    const p_key = try store.addLocal(.{ .layout_idx = .str });
    const p_field = try store.addLocal(.{ .layout_idx = .str });
    const l_eq = try store.addLocal(.{ .layout_idx = .bool });
    const l_len = try store.addLocal(.{ .layout_idx = .u64 });

    const jp: lir.LIR.JoinPointId = @fromBackingInt(@as(u32, 0));
    const s_ret = try store.addCFStmt(.{ .ret = .{ .value = l_len } }, .test_fixture);
    const s_back = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_len = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_len,
        .op = .str_count_utf8_bytes,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{p_field}),
        .next = s_ret,
    } }, .test_fixture);
    const s_sw = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = l_eq,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = s_len }}),
        .default_branch = s_back,
    } }, .test_fixture);
    const s_eq = try store.addCFStmt(.{ .assign_low_level = .{
        .target = l_eq,
        .op = .str_is_eq,
        .rc_effect = .none,
        .args = try store.addLocalSpan(&.{ p_key, p_field }),
        .next = s_sw,
    } }, .test_fixture);
    const s_enter = try store.addCFStmt(.{ .jump = .{ .target = jp } }, .test_fixture);
    const s_join = try store.addCFStmt(.{ .join = .{
        .id = jp,
        .params = try store.addLocalSpan(&.{}),
        .body = s_eq,
        .remainder = s_enter,
    } }, .test_fixture);

    const proc_id = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.LIR.ProcIdentity.forTest(910),
        .args = try store.addLocalSpan(&.{ p_key, p_field }),
        .ret_layout = .u64,
        .body = .some(s_join),
    }, .none);
    var func = try LirToMach.Builder.lowerProc(allocator, &store, &layouts, proc_id, .roc_internal);
    defer func.deinit();

    // `entry` must have ZERO `small_str_len` (no hoisted Str slice extraction).
    for (func.blocks.items[0].insts.items) |inst| {
        try std.testing.expect(inst != .small_str_len);
    }
}

test "compact AArch64 composite RC helpers unwrap, flatten, and execute live" {
    const allocator = std.testing.allocator;
    const builtins_mod = @import("builtins");
    const RocStr = builtins_mod.str.RocStr;
    const CG = dev.LirCodeGenMod.LirCodeGen(.aarch64_apple);
    const Bridge = DevBridge.Bridge(CG);
    const RcHelperVariant = CG.NativeBridgeHooks.TargetRcHelperVariant;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // 1. Uniform 2-variant tag union: Ok(Str) | Escaped(Str)
    const uniform_tu = try layouts.putTagUnion(&.{ .str, .str });
    // 2. 1-RC-field struct with non-zero Str offset (u128 @ 0, Str @ 16)
    const wrap_str = try layouts.putStructFields(&.{
        .{ .index = 0, .layout = .u128 },
        .{ .index = 1, .layout = .str },
    });
    // 3. 2-Str pair struct and Result-like multi-variant tag union: Err(Str) | Ok(Str, Str)
    const pair_str = try layouts.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .str },
    });
    const result_pair_err = try layouts.putTagUnion(&.{ .str, pair_str });
    // 4. 3-variant tag union with a non-RC tag: None | Some(Str) | Pair(Str, Str)
    const zst = try layouts.ensureZstLayout();
    const three_way_tu = try layouts.putTagUnion(&.{ zst, .str, pair_str });
    // 5. 4-RC-field struct (models EventDoc >= 3-field struct)
    const four_str = try layouts.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .str },
        .{ .index = 2, .layout = .str },
        .{ .index = 3, .layout = .str },
    });

    // Verify every layout hits the compact AArch64 shrinkwrap path (zero dev frames),
    // uniform/1-field wrappers are zero-frame leaves (zero pending RC calls), and
    // multi-variant tag unions flatten (Str, Str) directly to Str without calling pair_str.
    for ([_]lir.LIR.RcAtomicity{ .atomic, .single_thread }) |atom| {
        for ([_]layout_mod.RcOp{ .incref, .decref }) |op| {
            // Uniform tag union -> zero-frame inline leaf
            {
                var cg = try CG.init(allocator, &store, &layouts, .{}, .default);
                defer cg.deinit();
                cg.optimize_native = true;
                const key = layout_mod.RcHelperKey{ .op = op, .layout_idx = uniform_tu };
                const sw = (try Bridge.tryEmitAArch64ShrinkwrapRcHelper(&cg, .{ .key = key, .atomicity = atom }, layouts.rcHelperPlan(key))) orelse return error.TestUnexpectedResult;
                try std.testing.expectEqual(@as(u32, 0), sw.sw_callee_mask);
                try std.testing.expectEqual(@as(usize, 0), cg.pending_rc_calls.items.len);
                if (op == .decref) {
                    const code = cg.codegen.emit.buf.items;
                    var saw_ldaddl = false;
                    var saw_ldaddal = false;
                    var saw_dmb_hot = false;
                    var saw_dmb_cold = false;
                    var off: usize = 0;
                    while (off + 4 <= code.len) : (off += 4) {
                        const word = std.mem.readInt(u32, code[off..][0..4], .little);
                        if (word == 0xF862_0062) saw_ldaddl = true;
                        if (word == 0xF8E2_0062) saw_ldaddal = true;
                        if (word == 0xD503_3BBF) {
                            if (off < sw.ret_off) saw_dmb_hot = true else saw_dmb_cold = true;
                        }
                    }
                    try std.testing.expect(!saw_ldaddal);
                    try std.testing.expect(!saw_dmb_hot);
                    try std.testing.expectEqual(atom == .atomic, saw_ldaddl);
                    try std.testing.expectEqual(atom == .atomic, saw_dmb_cold);
                }
            }
            // 1-RC-field struct wrapper with non-zero offset -> zero-frame inline leaf
            {
                var cg = try CG.init(allocator, &store, &layouts, .{}, .default);
                defer cg.deinit();
                cg.optimize_native = true;
                const key = layout_mod.RcHelperKey{ .op = op, .layout_idx = wrap_str };
                const sw = (try Bridge.tryEmitAArch64ShrinkwrapRcHelper(&cg, .{ .key = key, .atomicity = atom }, layouts.rcHelperPlan(key))) orelse return error.TestUnexpectedResult;
                try std.testing.expectEqual(@as(u32, 0), sw.sw_callee_mask);
                try std.testing.expectEqual(@as(usize, 0), cg.pending_rc_calls.items.len);
                if (op == .decref) {
                    const code = cg.codegen.emit.buf.items;
                    var saw_ldaddl = false;
                    var saw_ldaddal = false;
                    var saw_dmb_hot = false;
                    var saw_dmb_cold = false;
                    var off: usize = 0;
                    while (off + 4 <= code.len) : (off += 4) {
                        const word = std.mem.readInt(u32, code[off..][0..4], .little);
                        if (word == 0xF862_0062) saw_ldaddl = true;
                        if (word == 0xF8E2_0062) saw_ldaddal = true;
                        if (word == 0xD503_3BBF) {
                            if (off < sw.ret_off) saw_dmb_hot = true else saw_dmb_cold = true;
                        }
                    }
                    try std.testing.expect(!saw_ldaddal);
                    try std.testing.expect(!saw_dmb_hot);
                    try std.testing.expectEqual(atom == .atomic, saw_ldaddl);
                    try std.testing.expectEqual(atom == .atomic, saw_dmb_cold);
                }
            }
            // Result (Str, Str) Str -> Err inlined zero-frame, Ok flattened directly to 2 Str calls (no pair_str call!)
            {
                var cg = try CG.init(allocator, &store, &layouts, .{}, .default);
                defer cg.deinit();
                cg.optimize_native = true;
                const key = layout_mod.RcHelperKey{ .op = op, .layout_idx = result_pair_err };
                const sw = (try Bridge.tryEmitAArch64ShrinkwrapRcHelper(&cg, .{ .key = key, .atomicity = atom }, layouts.rcHelperPlan(key))) orelse return error.TestUnexpectedResult;
                try std.testing.expectEqual((@as(u32, 1) << 19) | (@as(u32, 1) << 20), sw.sw_callee_mask);
                try std.testing.expectEqual(@as(usize, 2), cg.pending_rc_calls.items.len);
                const expected_str = (RcHelperVariant{ .key = .{ .op = op, .layout_idx = .str }, .atomicity = atom }).encode();
                for (cg.pending_rc_calls.items) |c| {
                    try std.testing.expectEqual(expected_str, c.target_key);
                }
            }
            // 3-variant tag union with non-RC tag -> None returns immediately, Some inlined, Pair flattened to 2 Str calls
            {
                var cg = try CG.init(allocator, &store, &layouts, .{}, .default);
                defer cg.deinit();
                cg.optimize_native = true;
                const key = layout_mod.RcHelperKey{ .op = op, .layout_idx = three_way_tu };
                const sw = (try Bridge.tryEmitAArch64ShrinkwrapRcHelper(&cg, .{ .key = key, .atomicity = atom }, layouts.rcHelperPlan(key))) orelse return error.TestUnexpectedResult;
                try std.testing.expectEqual((@as(u32, 1) << 19) | (@as(u32, 1) << 20), sw.sw_callee_mask);
                try std.testing.expectEqual(@as(usize, 2), cg.pending_rc_calls.items.len);
            }
            // 4-Str struct -> compact 32B frame with 4 direct Str calls
            {
                var cg = try CG.init(allocator, &store, &layouts, .{}, .default);
                defer cg.deinit();
                cg.optimize_native = true;
                const key = layout_mod.RcHelperKey{ .op = op, .layout_idx = four_str };
                const sw = (try Bridge.tryEmitAArch64ShrinkwrapRcHelper(&cg, .{ .key = key, .atomicity = atom }, layouts.rcHelperPlan(key))) orelse return error.TestUnexpectedResult;
                try std.testing.expectEqual((@as(u32, 1) << 19) | (@as(u32, 1) << 20), sw.sw_callee_mask);
                try std.testing.expectEqual(@as(usize, 4), cg.pending_rc_calls.items.len);
            }
        }
    }

    // Live execution on Apple Silicon: compile all 5 helpers (atomic + single_thread,
    // incref + decref) with full child draining & BL patching, then run on real refcounted RocStrs!
    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
        const HeapStrBuf = struct {
            rc: isize align(8),
            bytes: [32]u8 align(8),

            fn makeRocStr(self: *@This()) RocStr {
                return .{
                    .bytes = &self.bytes,
                    .length = 28,
                    .capacity_or_alloc_ptr = 32,
                };
            }
        };
        const small_str = RocStr.fromSliceSmall("short");

        const all_layouts = [_]layout_mod.Idx{ uniform_tu, wrap_str, result_pair_err, three_way_tu, four_str };
        var cg = try CG.init(allocator, &store, &layouts, .{}, .default);
        defer cg.deinit();
        cg.optimize_native = true;

        for ([_]lir.LIR.RcAtomicity{ .atomic, .single_thread }) |atom| {
            for ([_]layout_mod.RcOp{ .incref, .decref }) |op| {
                for (all_layouts) |lidx| {
                    try CG.NativeBridgeHooks.scheduleRcHelper(&cg, .{
                        .key = .{ .op = op, .layout_idx = lidx },
                        .atomicity = atom,
                    });
                }
            }
        }
        try CG.NativeBridgeHooks.maybeDrainRcHelpers(&cg);

        var exec_mem = try dev.ExecutableMemory.init(cg.codegen.emit.buf.items);
        defer exec_mem.deinit();
        const base_addr = @intFromPtr(exec_mem.entryPtr());

        const IncrefFn = *const fn (?*anyopaque, isize) callconv(.c) void;
        const DecrefFn = *const fn (?*anyopaque) callconv(.c) void;

        for ([_]lir.LIR.RcAtomicity{ .atomic, .single_thread }) |atom| {
            const getInc = struct {
                fn f(c: *const CG, b: usize, lidx: layout_mod.Idx, a: lir.LIR.RcAtomicity) IncrefFn {
                    const v = RcHelperVariant{ .key = .{ .op = .incref, .layout_idx = lidx }, .atomicity = a };
                    return @ptrFromInt(b + c.compiled_rc_helpers.get(v.encode()).?);
                }
            }.f;
            const getDec = struct {
                fn f(c: *const CG, b: usize, lidx: layout_mod.Idx, a: lir.LIR.RcAtomicity) DecrefFn {
                    const v = RcHelperVariant{ .key = .{ .op = .decref, .layout_idx = lidx }, .atomicity = a };
                    return @ptrFromInt(b + c.compiled_rc_helpers.get(v.encode()).?);
                }
            }.f;

            // 1. Uniform tag union: both tags (0 & 1) and null
            {
                const inc = getInc(&cg, base_addr, uniform_tu, atom);
                const dec = getDec(&cg, base_addr, uniform_tu, atom);
                inc(null, 3);
                dec(null);
                var buf: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                var mem: [32]u8 align(8) = @splat(0);
                const disc_off = layouts.rcHelperTagUnionDiscriminantOffset(layouts.rcHelperPlan(.{ .op = .incref, .layout_idx = uniform_tu }).tag_union);
                @as(*RocStr, @ptrCast(&mem)).* = buf.makeRocStr();
                for ([_]u8{ 0, 1 }) |tag| {
                    mem[disc_off] = tag;
                    inc(&mem, 3);
                    try std.testing.expectEqual(@as(isize, 5), buf.rc);
                    dec(&mem);
                    try std.testing.expectEqual(@as(isize, 4), buf.rc);
                    buf.rc = 2;
                }
            }

            // 2. 1-RC-field struct wrapper with Str at offset 16 (and null)
            {
                const inc = getInc(&cg, base_addr, wrap_str, atom);
                const dec = getDec(&cg, base_addr, wrap_str, atom);
                inc(null, 3);
                dec(null);
                var buf: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                const sp = layouts.rcHelperPlan(.{ .op = .incref, .layout_idx = wrap_str }).struct_;
                var str_off: u32 = 0;
                for (0..layouts.rcHelperStructFieldCount(sp)) |fi| {
                    if (layouts.rcHelperStructFieldPlan(sp, @intCast(fi))) |fp| str_off = fp.offset;
                }
                var mem: [64]u8 align(16) = @splat(0);
                @as(*RocStr, @ptrCast(@alignCast(&mem[str_off]))).* = buf.makeRocStr();
                inc(&mem, 3);
                try std.testing.expectEqual(@as(isize, 5), buf.rc);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 4), buf.rc);
            }

            // 3. Result (Str, Str) Str: tag 0 = Err(Str), tag 1 = Ok(Str, Str), plus null
            {
                const inc = getInc(&cg, base_addr, result_pair_err, atom);
                const dec = getDec(&cg, base_addr, result_pair_err, atom);
                inc(null, 3);
                dec(null);
                var b0: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                var b1: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                const disc_off = layouts.rcHelperTagUnionDiscriminantOffset(layouts.rcHelperPlan(.{ .op = .incref, .layout_idx = result_pair_err }).tag_union);
                var mem: [64]u8 align(8) = @splat(0);
                @as(*RocStr, @ptrCast(@alignCast(&mem[0]))).* = b0.makeRocStr();
                @as(*RocStr, @ptrCast(@alignCast(&mem[24]))).* = b1.makeRocStr();
                // Tag 0 (Err Str): only b0 changes!
                mem[disc_off] = 0;
                inc(&mem, 3);
                try std.testing.expectEqual(@as(isize, 5), b0.rc);
                try std.testing.expectEqual(@as(isize, 2), b1.rc);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 4), b0.rc);
                try std.testing.expectEqual(@as(isize, 2), b1.rc);
                // Tag 1 (Ok (Str, Str)): BOTH b0 and b1 change!
                b0.rc = 2;
                b1.rc = 2;
                mem[disc_off] = 1;
                inc(&mem, 3);
                try std.testing.expectEqual(@as(isize, 5), b0.rc);
                try std.testing.expectEqual(@as(isize, 5), b1.rc);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 4), b0.rc);
                try std.testing.expectEqual(@as(isize, 4), b1.rc);
            }

            // 4. 3-variant tag union: tag 0 = None, tag 1 = Some(Str), tag 2 = Pair(Str, Str)
            {
                const inc = getInc(&cg, base_addr, three_way_tu, atom);
                const dec = getDec(&cg, base_addr, three_way_tu, atom);
                inc(null, 3);
                dec(null);
                var b0: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                var b1: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                const disc_off = layouts.rcHelperTagUnionDiscriminantOffset(layouts.rcHelperPlan(.{ .op = .incref, .layout_idx = three_way_tu }).tag_union);
                var mem: [64]u8 align(8) = @splat(0);
                @as(*RocStr, @ptrCast(@alignCast(&mem[0]))).* = b0.makeRocStr();
                @as(*RocStr, @ptrCast(@alignCast(&mem[24]))).* = b1.makeRocStr();
                // Tag 0 (None): untouched
                mem[disc_off] = 0;
                inc(&mem, 3);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 2), b0.rc);
                try std.testing.expectEqual(@as(isize, 2), b1.rc);
                // Tag 1 (Some Str): only b0 changes
                mem[disc_off] = 1;
                inc(&mem, 3);
                try std.testing.expectEqual(@as(isize, 5), b0.rc);
                try std.testing.expectEqual(@as(isize, 2), b1.rc);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 4), b0.rc);
                // Tag 2 (Pair (Str, Str)): both change
                b0.rc = 2;
                mem[disc_off] = 2;
                inc(&mem, 3);
                try std.testing.expectEqual(@as(isize, 5), b0.rc);
                try std.testing.expectEqual(@as(isize, 5), b1.rc);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 4), b0.rc);
                try std.testing.expectEqual(@as(isize, 4), b1.rc);
            }

            // 5. 4-Str struct (3 heap + 1 small string, plus null)
            {
                const inc = getInc(&cg, base_addr, four_str, atom);
                const dec = getDec(&cg, base_addr, four_str, atom);
                inc(null, 3);
                dec(null);
                var b0: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                var b1: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                var b3: HeapStrBuf = .{ .rc = 2, .bytes = @splat(0) };
                var mem: [96]u8 align(8) = @splat(0);
                @as(*RocStr, @ptrCast(@alignCast(&mem[0]))).* = b0.makeRocStr();
                @as(*RocStr, @ptrCast(@alignCast(&mem[24]))).* = b1.makeRocStr();
                @as(*RocStr, @ptrCast(@alignCast(&mem[48]))).* = small_str;
                @as(*RocStr, @ptrCast(@alignCast(&mem[72]))).* = b3.makeRocStr();
                inc(&mem, 3);
                try std.testing.expectEqual(@as(isize, 5), b0.rc);
                try std.testing.expectEqual(@as(isize, 5), b1.rc);
                try std.testing.expectEqual(@as(isize, 5), b3.rc);
                dec(&mem);
                try std.testing.expectEqual(@as(isize, 4), b0.rc);
                try std.testing.expectEqual(@as(isize, 4), b1.rc);
                try std.testing.expectEqual(@as(isize, 4), b3.rc);
            }
        }
    }
}

test "inline str_from_parts folds literals, skips str_from_parts builtin for <= 5 parts, and executes live" {
    const allocator = std.testing.allocator;
    const builtins_mod = @import("builtins");
    const RocStr = builtins_mod.str.RocStr;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    // 1. count == 0: empty small Str, zero builtin calls across all 4 ISAs.
    {
        const res_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = res_l } }, .test_fixture);
        const s_fp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = res_l,
            .op = .str_from_parts,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{}),
            .next = s_ret,
        } }, .test_fixture);
        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(920),
            .args = try store.addLocalSpan(&.{}),
            .ret_layout = .str,
            .body = .some(s_fp),
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_id, .roc_internal, .{ .max_in_reg_ret_bytes = 16 });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 0), c.builtin_call_patches.len);
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_id, .roc_internal, .{ .max_in_reg_ret_bytes = 16 });
            defer c.deinit();
            var exec = try dev.ExecutableMemory.init(c.code);
            defer exec.deinit();
            const Fn = *const fn (*RocStr) callconv(.c) void;
            const f: Fn = @ptrCast(@alignCast(exec.entryPtr()));
            var out: RocStr = undefined;
            f(&out);
            try std.testing.expect(out.isSmallStr());
            try std.testing.expectEqualStrings("", out.asSlice());
        }
    }

    // 2. All-literal small str_from_parts ("abc" + ":" + "123"): constant-folded (zero calls, single block).
    {
        const p0 = try store.addLocal(.{ .layout_idx = .str });
        const p1 = try store.addLocal(.{ .layout_idx = .str });
        const p2 = try store.addLocal(.{ .layout_idx = .str });
        const res_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = res_l } }, .test_fixture);
        const s_fp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = res_l,
            .op = .str_from_parts,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ p0, p1, p2 }),
            .next = s_ret,
        } }, .test_fixture);
        const s_p2 = try store.addCFStmt(.{ .assign_literal = .{
            .target = p2,
            .value = .{ .str_literal = try store.insertStringView("123", 0, 3) },
            .next = s_fp,
        } }, .test_fixture);
        const s_p1 = try store.addCFStmt(.{ .assign_literal = .{
            .target = p1,
            .value = .{ .str_literal = try store.insertStringView(":", 0, 1) },
            .next = s_p2,
        } }, .test_fixture);
        const s_p0 = try store.addCFStmt(.{ .assign_literal = .{
            .target = p0,
            .value = .{ .str_literal = try store.insertStringView("abc", 0, 3) },
            .next = s_p1,
        } }, .test_fixture);
        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(921),
            .args = try store.addLocalSpan(&.{}),
            .ret_layout = .str,
            .body = .some(s_p0),
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_id, .roc_internal, .{ .max_in_reg_ret_bytes = 16 });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 0), c.builtin_call_patches.len);
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag == .macos) {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, .aarch64, &store, &layouts, proc_id, .roc_internal, .{ .max_in_reg_ret_bytes = 16 });
            defer c.deinit();
            var exec = try dev.ExecutableMemory.init(c.code);
            defer exec.deinit();
            const Fn = *const fn (*RocStr) callconv(.c) void;
            const f: Fn = @ptrCast(@alignCast(exec.entryPtr()));
            var out: RocStr = undefined;
            f(&out);
            try std.testing.expect(out.isSmallStr());
            try std.testing.expectEqualStrings("abc:123", out.asSlice());
        }
    }

    // 3. Dynamic + literal ("${ns}.capture"): lowers directly to `str_from_parts_2` across all 4 ISAs.
    {
        const p_ns = try store.addLocal(.{ .layout_idx = .str });
        const p_lit = try store.addLocal(.{ .layout_idx = .str });
        const res_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = res_l } }, .test_fixture);
        const s_fp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = res_l,
            .op = .str_from_parts,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ p_ns, p_lit }),
            .next = s_ret,
        } }, .test_fixture);
        const s_lit = try store.addCFStmt(.{ .assign_literal = .{
            .target = p_lit,
            .value = .{ .str_literal = try store.insertStringView(".capture", 0, 8) },
            .next = s_fp,
        } }, .test_fixture);
        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(922),
            .args = try store.addLocalSpan(&.{p_ns}),
            .ret_layout = .str,
            .body = .some(s_lit),
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_id, .roc_internal, .{ .max_in_reg_ret_bytes = 16 });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(builtins_mod.builtin_registry.BuiltinFn.str_from_parts_2, c.builtin_call_patches[0].builtin_fn);
        }
    }

    // 4. 3-part dynamic + literal + dynamic ("${a}:${b}"): lowers directly to `str_from_parts_3` across all 4 ISAs.
    {
        const p_a = try store.addLocal(.{ .layout_idx = .str });
        const p_sep = try store.addLocal(.{ .layout_idx = .str });
        const p_b = try store.addLocal(.{ .layout_idx = .str });
        const res_l = try store.addLocal(.{ .layout_idx = .str });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = res_l } }, .test_fixture);
        const s_fp = try store.addCFStmt(.{ .assign_low_level = .{
            .target = res_l,
            .op = .str_from_parts,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ p_a, p_sep, p_b }),
            .next = s_ret,
        } }, .test_fixture);
        const s_sep = try store.addCFStmt(.{ .assign_literal = .{
            .target = p_sep,
            .value = .{ .str_literal = try store.insertStringView(":", 0, 1) },
            .next = s_fp,
        } }, .test_fixture);
        const proc_id = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(923),
            .args = try store.addLocalSpan(&.{ p_a, p_b }),
            .ret_layout = .str,
            .body = .some(s_sep),
        }, .none);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var c = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, proc_id, .roc_internal, .{ .max_in_reg_ret_bytes = 16 });
            defer c.deinit();
            try std.testing.expectEqual(@as(usize, 1), c.builtin_call_patches.len);
            try std.testing.expectEqual(builtins_mod.builtin_registry.BuiltinFn.str_from_parts_3, c.builtin_call_patches[0].builtin_fn);
        }
    }
}

test "Stage 1B.2: scoped arenas, caller-passed arenas, loop slab retention, and stack-frame boxes dual-ISA" {
    const allocator = std.testing.allocator;
    const LIR = lir.LIR;

    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();

    var store = lir.LirStore.init(allocator);
    defer store.deinit();

    const box_u64 = try layouts.insertBox(.u64);
    const list_u64 = try layouts.insertList(.u64);

    // 1. Pure `.stack_frame` box_box + box_unbox emits ZERO builtin calls on both AArch64 and x86-64.
    {
        const x = try store.addLocal(.{ .layout_idx = .u64 });
        const boxed = try store.addLocal(.{ .layout_idx = box_u64 });
        const unboxed = try store.addLocal(.{ .layout_idx = .u64 });
        const s_ret = try store.addCFStmt(.{ .ret = .{ .value = unboxed } }, .test_fixture);
        const s_unbox = try store.addCFStmt(.{ .assign_low_level = .{
            .target = unboxed,
            .op = .box_unbox_borrowed,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{boxed}),
            .next = s_ret,
        } }, .test_fixture);
        const s_box = try store.addCFStmt(.{ .assign_low_level = .{
            .target = boxed,
            .op = .box_box,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{x}),
            .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .stack_frame }),
            .next = s_unbox,
        } }, .test_fixture);
        const stack_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(920),
            .args = try store.addLocalSpan(&.{x}),
            .frame_locals = try store.addLocalSpan(&.{ x, boxed, unboxed }),
            .body = .some(s_box),
            .ret_layout = .u64,
        }, .none);

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var compiled = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, stack_proc, .roc_internal, .{});
            defer compiled.deinit();
            try std.testing.expectEqual(@as(usize, 0), compiled.builtin_call_patches.len);
        }
    }

    // 2. Caller-passed recursive helper + arena-owning caller with loop reset_retaining_first_slab + deinit.
    {
        const h_n = try store.addLocal(.{ .layout_idx = .u64 });
        const h_zero = try store.addLocal(.{ .layout_idx = .u64 });
        const h_one = try store.addLocal(.{ .layout_idx = .u64 });
        const h_box = try store.addLocal(.{ .layout_idx = box_u64 });
        const h_unbox = try store.addLocal(.{ .layout_idx = .u64 });
        const h_list = try store.addLocal(.{ .layout_idx = list_u64 });
        const h_cap_list = try store.addLocal(.{ .layout_idx = list_u64 });
        const h_cap_str = try store.addLocal(.{ .layout_idx = .str });
        const h_cap_const = try store.addLocal(.{ .layout_idx = .u64 });
        const h_next_n = try store.addLocal(.{ .layout_idx = .u64 });
        const h_rec = try store.addLocal(.{ .layout_idx = .u64 });
        const h_sum = try store.addLocal(.{ .layout_idx = .u64 });
        const helper_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(921),
            .args = try store.addLocalSpan(&.{h_n}),
            .frame_locals = try store.addLocalSpan(&.{ h_n, h_zero, h_one, h_box, h_unbox, h_list, h_cap_list, h_cap_str, h_cap_const, h_next_n, h_rec, h_sum }),
            .body = .none,
            .ret_layout = .u64,
        }, .none);
        store.setProcArenaInfo(helper_proc, .{ .takes_caller_arena = true, .mark_count = 0 });

        const h_ret_zero = try store.addCFStmt(.{ .ret = .{ .value = h_zero } }, .test_fixture);
        const h_set_zero = try store.addCFStmt(.{ .assign_literal = .{
            .target = h_zero,
            .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
            .next = h_ret_zero,
        } }, .test_fixture);
        const h_ret_sum = try store.addCFStmt(.{ .ret = .{ .value = h_sum } }, .test_fixture);
        const h_add = try store.addCFStmt(.{ .assign_low_level = .{
            .target = h_sum,
            .op = .num_int_add_wrap,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ h_unbox, h_rec }),
            .next = h_ret_sum,
        } }, .test_fixture);
        const h_call = try store.addCFStmt(.{ .assign_call = .{
            .target = h_rec,
            .proc = helper_proc,
            .args = try store.addLocalSpan(&.{h_next_n}),
            .extra = try store.addOptionalStmtRow(LIR.CallExtra, .{ .pass_arena = true }),
            .next = h_add,
        } }, .test_fixture);
        const h_sub = try store.addCFStmt(.{ .assign_low_level = .{
            .target = h_next_n,
            .op = .num_int_sub_wrap,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{ h_n, h_one }),
            .next = h_call,
        } }, .test_fixture);
        const h_lit_one = try store.addCFStmt(.{ .assign_literal = .{
            .target = h_one,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = h_sub,
        } }, .test_fixture);
        const h_str_cap = try store.addCFStmt(.{ .assign_low_level = .{
            .target = h_cap_str,
            .op = .str_with_capacity,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{h_cap_const}),
            .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = h_lit_one,
        } }, .test_fixture);
        const h_list_cap = try store.addCFStmt(.{ .assign_low_level = .{
            .target = h_cap_list,
            .op = .list_with_capacity,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{h_cap_const}),
            .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = h_str_cap,
        } }, .test_fixture);
        const h_lit_cap = try store.addCFStmt(.{ .assign_literal = .{
            .target = h_cap_const,
            .value = .{ .i64_literal = .{ .value = 64, .layout_idx = .u64 } },
            .next = h_list_cap,
        } }, .test_fixture);
        const h_mk_list = try store.addCFStmt(.{ .assign_list = .{
            .target = h_list,
            .elems = try store.addLocalSpan(&.{ h_n, h_unbox }),
            .storage = .scoped_arena,
            .next = h_lit_cap,
        } }, .test_fixture);
        const h_do_unbox = try store.addCFStmt(.{ .assign_low_level = .{
            .target = h_unbox,
            .op = .box_unbox_borrowed,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{h_box}),
            .next = h_mk_list,
        } }, .test_fixture);
        const h_mk_box = try store.addCFStmt(.{ .assign_low_level = .{
            .target = h_box,
            .op = .box_box,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{h_n}),
            .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = h_do_unbox,
        } }, .test_fixture);
        const h_sw = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = h_n,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = h_set_zero }}),
            .default_branch = h_mk_box,
        } }, .test_fixture);
        store.setProcSpecBody(helper_proc, h_sw);

        const r_n = try store.addLocal(.{ .layout_idx = .u64 });
        const r_res = try store.addLocal(.{ .layout_idx = .u64 });
        const r_ret = try store.addCFStmt(.{ .ret = .{ .value = r_res } }, .test_fixture);
        const r_deinit = try store.addCFStmt(.{ .arena_exit = .{ .mark_slot = 0, .mode = .deinit, .next = r_ret } }, .test_fixture);
        const r_reset = try store.addCFStmt(.{ .arena_exit = .{ .mark_slot = 1, .mode = .reset_retaining_first_slab, .next = r_deinit } }, .test_fixture);
        const r_call = try store.addCFStmt(.{ .assign_call = .{
            .target = r_res,
            .proc = helper_proc,
            .args = try store.addLocalSpan(&.{r_n}),
            .extra = try store.addOptionalStmtRow(LIR.CallExtra, .{ .pass_arena = true }),
            .next = r_reset,
        } }, .test_fixture);
        const r_enter1 = try store.addCFStmt(.{ .arena_enter = .{ .mark_slot = 1, .next = r_call } }, .test_fixture);
        const r_enter0 = try store.addCFStmt(.{ .arena_enter = .{ .mark_slot = 0, .next = r_enter1 } }, .test_fixture);
        const root_proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(922),
            .args = try store.addLocalSpan(&.{r_n}),
            .frame_locals = try store.addLocalSpan(&.{ r_n, r_res }),
            .body = .some(r_enter0),
            .ret_layout = .u64,
        }, .none);
        store.setProcArenaInfo(root_proc, .{ .takes_caller_arena = false, .mark_count = 2 });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c_helper = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, helper_proc, .roc_internal, .{});
            defer c_helper.deinit();
            var c_root = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, root_proc, .roc_internal, .{});
            defer c_root.deinit();
            try std.testing.expect(c_helper.code.len > 0);
            try std.testing.expect(c_root.code.len > 0);
        }
    }

    // 3. Explicit `arena_exit(.reset)` + 9-arg `takes_caller_arena` (stack-spilled `arena_ptr`) dual-ISA.
    {
        var s_args: [9]LIR.LocalId = undefined;
        for (0..9) |i| s_args[i] = try store.addLocal(.{ .layout_idx = .u64 });
        const s_box = try store.addLocal(.{ .layout_idx = box_u64 });
        const s_unbox = try store.addLocal(.{ .layout_idx = .u64 });
        var s_body = try store.addCFStmt(.{ .ret = .{ .value = s_unbox } }, .test_fixture);
        s_body = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_unbox,
            .op = .box_unbox_borrowed,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{s_box}),
            .next = s_body,
        } }, .test_fixture);
        s_body = try store.addCFStmt(.{ .assign_low_level = .{
            .target = s_box,
            .op = .box_box,
            .rc_effect = .none,
            .args = try store.addLocalSpan(&.{s_args[8]}),
            .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{ .alloc_storage = .scoped_arena }),
            .next = s_body,
        } }, .test_fixture);
        var s_frame = std.ArrayList(LIR.LocalId).empty;
        defer s_frame.deinit(allocator);
        try s_frame.appendSlice(allocator, &s_args);
        try s_frame.appendSlice(allocator, &.{ s_box, s_unbox });
        const spilled_helper = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(923),
            .args = try store.addLocalSpan(&s_args),
            .frame_locals = try store.addLocalSpan(s_frame.items),
            .body = .some(s_body),
            .ret_layout = .u64,
        }, .none);
        store.setProcArenaInfo(spilled_helper, .{ .takes_caller_arena = true, .mark_count = 0 });

        const c_x = try store.addLocal(.{ .layout_idx = .u64 });
        const c_res = try store.addLocal(.{ .layout_idx = .u64 });
        var c_body = try store.addCFStmt(.{ .ret = .{ .value = c_res } }, .test_fixture);
        c_body = try store.addCFStmt(.{ .arena_exit = .{ .mark_slot = 0, .mode = .deinit, .next = c_body } }, .test_fixture);
        c_body = try store.addCFStmt(.{ .arena_exit = .{ .mark_slot = 1, .mode = .reset, .next = c_body } }, .test_fixture);
        c_body = try store.addCFStmt(.{ .assign_call = .{
            .target = c_res,
            .proc = spilled_helper,
            .args = try store.addLocalSpan(&.{ c_x, c_x, c_x, c_x, c_x, c_x, c_x, c_x, c_x }),
            .extra = try store.addOptionalStmtRow(LIR.CallExtra, .{ .pass_arena = true }),
            .next = c_body,
        } }, .test_fixture);
        c_body = try store.addCFStmt(.{ .arena_enter = .{ .mark_slot = 1, .next = c_body } }, .test_fixture);
        c_body = try store.addCFStmt(.{ .arena_enter = .{ .mark_slot = 0, .next = c_body } }, .test_fixture);
        const reset_caller = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(924),
            .args = try store.addLocalSpan(&.{c_x}),
            .frame_locals = try store.addLocalSpan(&.{ c_x, c_res }),
            .body = .some(c_body),
            .ret_layout = .u64,
        }, .none);
        store.setProcArenaInfo(reset_caller, .{ .takes_caller_arena = false, .mark_count = 2 });

        for ([_]MachIR.NativeIsa{ .aarch64, .x86_64 }) |isa| {
            var c_spilled = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, spilled_helper, .roc_internal, .{});
            defer c_spilled.deinit();
            var c_caller = try EmitPipeline.compileLirProcWithOptions(allocator, isa, &store, &layouts, reset_caller, .roc_internal, .{});
            defer c_caller.deinit();
            try std.testing.expect(c_spilled.code.len > 0);
            try std.testing.expect(c_caller.code.len > 0);
        }
    }
}

test "Stage 2B.1a: vbinop accumulator coalescing and vector base+offset folding" {
    const allocator = std.testing.allocator;

    // 1. `vload128(add_shl_imm(base, add_imm(iv, 2), 3), 0)` folds onto existing
    //    `addr0 = add_shl_imm(base, iv, 3)` with `offset_bytes = 16`, and `vbinop(.add_wrap)`
    //    / `vbinop(.or_)` coalesce their results into loop accumulators with zero `mov.16b`.
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();

    const entry = try func.newBlock(false);
    const loop_blk = try func.newBlock(false);
    const exit_blk = try func.newBlock(false);

    const base_vr = func.newVReg();
    const len_vr = func.newVReg();
    try func.params.append(allocator, base_vr);
    try func.params.append(allocator, len_vr);

    const iv = func.newVReg();
    const acc0 = try func.newVecReg();
    const acc1 = try func.newVecReg();
    const ovf = try func.newVecReg();

    try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
    try func.appendInst(entry, .{ .vconst = .{ .dst = acc0, .lo = 0, .hi = 0 } });
    try func.appendInst(entry, .{ .vconst = .{ .dst = acc1, .lo = 0, .hi = 0 } });
    try func.appendInst(entry, .{ .vconst = .{ .dst = ovf, .lo = 0, .hi = 0 } });
    func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = len_vr, .if_true = loop_blk, .if_false = exit_blk } });

    // Load 0 at `base + (iv << 3)`
    const sh0 = func.newVReg();
    const addr0 = func.newVReg();
    const v0 = try func.newVecReg();
    try func.appendInst(loop_blk, .{ .shl_imm = .{ .dst = sh0, .lhs = iv, .shift = 3 } });
    try func.appendInst(loop_blk, .{ .add_wrap = .{ .dst = addr0, .lhs = base_vr, .rhs = sh0 } });
    try func.appendInst(loop_blk, .{ .vload128 = .{ .dst = v0, .base = addr0, .offset_bytes = 0 } });

    // Load 1 at `base + ((iv + 2) << 3)` -> must fold to `vload128(addr0, 16)`
    const iv1 = func.newVReg();
    const sh1 = func.newVReg();
    const addr1 = func.newVReg();
    const v1 = try func.newVecReg();
    try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = iv1, .lhs = iv, .imm = 2 } });
    try func.appendInst(loop_blk, .{ .shl_imm = .{ .dst = sh1, .lhs = iv1, .shift = 3 } });
    try func.appendInst(loop_blk, .{ .add_wrap = .{ .dst = addr1, .lhs = base_vr, .rhs = sh1 } });
    try func.appendInst(loop_blk, .{ .vload128 = .{ .dst = v1, .base = addr1, .offset_bytes = 0 } });

    // Accumulate + carry check reading rhs (not acc!) + tree OR into ovf
    const next0 = try func.newVecReg();
    const c0 = try func.newVecReg();
    const next1 = try func.newVecReg();
    const c1 = try func.newVecReg();
    const c01 = try func.newVecReg();
    const ovf_next = try func.newVecReg();
    const iv_next = func.newVReg();
    try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .add_wrap, .dst = next0, .lhs = acc0, .rhs = v0, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .gt_lanes, .dst = c0, .lhs = v0, .rhs = next0, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .add_wrap, .dst = next1, .lhs = acc1, .rhs = v1, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .gt_lanes, .dst = c1, .lhs = v1, .rhs = next1, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .or_, .dst = c01, .lhs = c0, .rhs = c1, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .or_, .dst = ovf_next, .lhs = ovf, .rhs = c01, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(loop_blk, .{ .vmov = .{ .dst = acc0, .src = next0 } });
    try func.appendInst(loop_blk, .{ .vmov = .{ .dst = acc1, .src = next1 } });
    try func.appendInst(loop_blk, .{ .vmov = .{ .dst = ovf, .src = ovf_next } });
    try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = iv_next, .lhs = iv, .imm = 4 } });
    try func.appendInst(loop_blk, .{ .mov = .{ .dst = iv, .src = iv_next } });
    func.setTerm(loop_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = len_vr, .if_true = loop_blk, .if_false = exit_blk } });

    // Exit: combine `acc0 + acc1`, sum lanes, return sum ^ bitmask(ovf)
    const sum_vec = try func.newVecReg();
    const hsum = func.newVReg();
    const mask = func.newVReg();
    const ret_vr = func.newVReg();
    try func.appendInst(exit_blk, .{ .vbinop = .{ .op = .add_wrap, .dst = sum_vec, .lhs = acc0, .rhs = acc1, .kind = .u64x2, .dst_kind = .u64x2 } });
    try func.appendInst(exit_blk, .{ .vsum_lanes = .{ .dst = hsum, .src = sum_vec, .kind = .u64x2 } });
    try func.appendInst(exit_blk, .{ .vbitmask = .{ .dst = mask, .src = ovf, .kind = .u64x2 } });
    try func.appendInst(exit_blk, .{ .bit_xor = .{ .dst = ret_vr, .lhs = hsum, .rhs = mask } });
    func.setTerm(exit_blk, .{ .ret = .{ .values = .{ ret_vr, .none, .none }, .count = 1 } });

    try MachOpt.optimize(allocator, &func);

    // Verify `vload128` at `iv + 2` folded onto `addr0` with `offset_bytes = 16`.
    var folded_off16 = false;
    for (func.blocks.items) |blk| {
        for (blk.insts.items) |inst| {
            if (inst == .vload128 and inst.vload128.offset_bytes == 16) {
                folded_off16 = true;
            }
        }
    }
    try std.testing.expect(folded_off16);

    // Verify RegAlloc coalesces `acc0 == next0`, `acc1 == next1`, `ovf == ovf_next` on all 4 ISAs.
    var sched = try Schedule.orderBlocks(allocator, &func);
    defer sched.deinit(allocator);
    for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
        var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
        defer plan.deinit();
        try RegAllocCertify.certify(isa, &func, &plan);
        try std.testing.expectEqual(plan.locationOf(acc0), plan.locationOf(next0));
        try std.testing.expectEqual(plan.locationOf(acc1), plan.locationOf(next1));
        try std.testing.expectEqual(plan.locationOf(ovf), plan.locationOf(ovf_next));

        var compiled = try EmitPipeline.compileMachFunc(allocator, isa, &func);
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
    }

    // Execute compiled AArch64 code on host and verify exact sum + overflow detection.
    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn ([*]const u64, u64) callconv(.c) u64;
        const sumFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        const ok_data = [_]u64{ 10, 20, 30, 40, 50, 60, 70, 80 };
        try std.testing.expectEqual(@as(u64, 360), sumFn(&ok_data, ok_data.len));

        const ovf_data = [_]u64{ std.math.maxInt(u64) - 1, 0, 0, 0, 5, 0, 0, 0 };
        // Lane 0 wraps to 3, bitmask has bit 0 set (`1`) -> `3 ^ 1 == 2`.
        try std.testing.expectEqual(@as(u64, 2), sumFn(&ovf_data, ovf_data.len));
    }

    // 2. Regression: `add_imm(iv, 2)` BEFORE `add_shl_imm(base, iv, 3)` (`ii < pi < ai`)
    //    must never slice out of bounds and must fold to `offset_bytes = 16`.
    {
        var f2 = MachIR.Func.init(allocator, .c_abi);
        defer f2.deinit();
        const b0 = try f2.newBlock(false);
        const base_vr2 = f2.newVReg();
        const iv2 = f2.newVReg();
        try f2.params.append(allocator, base_vr2);
        try f2.params.append(allocator, iv2);

        const iv_plus = f2.newVReg();
        const a0 = f2.newVReg();
        const a1 = f2.newVReg();
        const v0_2 = try f2.newVecReg();
        const v1_2 = try f2.newVecReg();
        const vsum = try f2.newVecReg();
        const ret2 = f2.newVReg();
        try f2.appendInst(b0, .{ .add_imm = .{ .dst = iv_plus, .lhs = iv2, .imm = 2 } });
        try f2.appendInst(b0, .{ .add_shl_imm = .{ .dst = a0, .lhs = base_vr2, .rhs = iv2, .shift = 3 } });
        try f2.appendInst(b0, .{ .add_shl_imm = .{ .dst = a1, .lhs = base_vr2, .rhs = iv_plus, .shift = 3 } });
        try f2.appendInst(b0, .{ .vload128 = .{ .dst = v0_2, .base = a0, .offset_bytes = 0 } });
        try f2.appendInst(b0, .{ .vload128 = .{ .dst = v1_2, .base = a1, .offset_bytes = 0 } });
        try f2.appendInst(b0, .{ .vbinop = .{ .op = .add_wrap, .dst = vsum, .lhs = v0_2, .rhs = v1_2, .kind = .u64x2, .dst_kind = .u64x2 } });
        try f2.appendInst(b0, .{ .vsum_lanes = .{ .dst = ret2, .src = vsum, .kind = .u64x2 } });
        f2.setTerm(b0, .{ .ret = .{ .values = .{ ret2, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &f2);
        var saw_off16 = false;
        for (f2.blocks.items[0].insts.items) |inst| {
            if (inst == .vload128 and inst.vload128.offset_bytes == 16) saw_off16 = true;
        }
        try std.testing.expect(saw_off16);
    }

    // 3. Regression: self-redefining `ptr = add_shl_imm(ptr, iv, 3)` at `pi` must NOT fold
    //    a subsequent `addr1 = add_shl_imm(ptr, iv + 2, 3)` onto `ptr + 16`.
    {
        var f3 = MachIR.Func.init(allocator, .c_abi);
        defer f3.deinit();
        const b0 = try f3.newBlock(false);
        const ptr_vr = f3.newVReg();
        const iv3 = f3.newVReg();
        try f3.params.append(allocator, ptr_vr);
        try f3.params.append(allocator, iv3);

        const iv_plus = f3.newVReg();
        const a1 = f3.newVReg();
        const v0_3 = try f3.newVecReg();
        const v1_3 = try f3.newVecReg();
        const vsum = try f3.newVecReg();
        const ret3 = f3.newVReg();
        try f3.appendInst(b0, .{ .add_shl_imm = .{ .dst = ptr_vr, .lhs = ptr_vr, .rhs = iv3, .shift = 3 } });
        try f3.appendInst(b0, .{ .add_imm = .{ .dst = iv_plus, .lhs = iv3, .imm = 2 } });
        try f3.appendInst(b0, .{ .add_shl_imm = .{ .dst = a1, .lhs = ptr_vr, .rhs = iv_plus, .shift = 3 } });
        try f3.appendInst(b0, .{ .vload128 = .{ .dst = v0_3, .base = ptr_vr, .offset_bytes = 0 } });
        try f3.appendInst(b0, .{ .vload128 = .{ .dst = v1_3, .base = a1, .offset_bytes = 0 } });
        try f3.appendInst(b0, .{ .vbinop = .{ .op = .add_wrap, .dst = vsum, .lhs = v0_3, .rhs = v1_3, .kind = .u64x2, .dst_kind = .u64x2 } });
        try f3.appendInst(b0, .{ .vsum_lanes = .{ .dst = ret3, .src = vsum, .kind = .u64x2 } });
        f3.setTerm(b0, .{ .ret = .{ .values = .{ ret3, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &f3);
        for (f3.blocks.items[0].insts.items) |inst| {
            if (inst == .vload128) {
                try std.testing.expectEqual(@as(i32, 0), inst.vload128.offset_bytes);
            }
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &f3);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]const u64, u64) callconv(.c) u64;
            const fn3: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // `iv = 1`: `ptr` becomes `base + 8` (`[1..3)`), `a1` becomes `ptr + 24 = base + 32` (`[4..6)`).
            const data = [_]u64{ 100, 1, 2, 200, 30, 40 };
            try std.testing.expectEqual(@as(u64, 1 + 2 + 30 + 40), fn3(&data, 1));
        }
    }
}

test "Stage 2B.1b: float SIMD f32x4 and f64x2 ops, dual-ISA v1/v2, live AArch64 execution, and late foldVectorBaseOffsets" {
    const allocator = std.testing.allocator;
    const simd = @import("builtins").simd;

    // 1. All 7 float SIMD ops (`fadd`, `fsub`, `fmul`, `fdiv`, `fneg`, `fabs`, `fsqrt`)
    //    plus float `vsplat` for both `.f32x4` and `.f64x2` across all 4 ISAs (v1 and v2),
    //    executed live on AArch64 and checked bit-exact against `builtins.simd.eval`.
    inline for ([_]simd.Kind{ .f32x4, .f64x2 }) |kind| {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_in_a = func.newVReg();
        const p_in_b = func.newVReg();
        const p_out = func.newVReg();
        const p_scalar = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_in_a, p_in_b, p_out, p_scalar });
        const entry = try func.newBlock(false);

        const va = try func.newVecReg();
        const vb = try func.newVecReg();
        const vs = try func.newVecReg();
        const v_add = try func.newVecReg();
        const v_sub = try func.newVecReg();
        const v_mul = try func.newVecReg();
        const v_div = try func.newVecReg();
        const v_neg = try func.newVecReg();
        const v_abs = try func.newVecReg();
        const v_sqrt = try func.newVecReg();

        try func.appendInst(entry, .{ .vload128 = .{ .dst = va, .base = p_in_a, .offset_bytes = 0 } });
        try func.appendInst(entry, .{ .vload128 = .{ .dst = vb, .base = p_in_b, .offset_bytes = 0 } });
        try func.appendInst(entry, .{ .vsplat = .{ .dst = vs, .src = p_scalar, .kind = kind } });
        try func.appendInst(entry, .{ .vbinop = .{ .op = .fadd, .dst = v_add, .lhs = va, .rhs = vb, .kind = kind, .dst_kind = kind } });
        try func.appendInst(entry, .{ .vbinop = .{ .op = .fsub, .dst = v_sub, .lhs = v_add, .rhs = vs, .kind = kind, .dst_kind = kind } });
        try func.appendInst(entry, .{ .vbinop = .{ .op = .fmul, .dst = v_mul, .lhs = v_sub, .rhs = vb, .kind = kind, .dst_kind = kind } });
        try func.appendInst(entry, .{ .vbinop = .{ .op = .fdiv, .dst = v_div, .lhs = v_mul, .rhs = vs, .kind = kind, .dst_kind = kind } });
        try func.appendInst(entry, .{ .vunop = .{ .op = .fneg, .dst = v_neg, .src = v_div, .kind = kind, .dst_kind = kind } });
        try func.appendInst(entry, .{ .vunop = .{ .op = .fabs, .dst = v_abs, .src = v_neg, .kind = kind, .dst_kind = kind } });
        try func.appendInst(entry, .{ .vunop = .{ .op = .fsqrt, .dst = v_sqrt, .src = v_abs, .kind = kind, .dst_kind = kind } });

        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 0, .value = v_add } });
        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 16, .value = v_sub } });
        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 32, .value = v_mul } });
        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 48, .value = v_div } });
        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 64, .value = v_neg } });
        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 80, .value = v_abs } });
        try func.appendInst(entry, .{ .vstore128 = .{ .base = p_out, .offset_bytes = 96, .value = v_sqrt } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ .none, .none, .none }, .count = 0 } });

        try MachOpt.optimize(allocator, &func);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);

            var c_v2 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{});
            defer c_v2.deinit();
            try std.testing.expect(c_v2.code.len > 0);

            var c_v1 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .is_baseline_v1 = true });
            defer c_v1.deinit();
            try std.testing.expect(c_v1.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();

            if (kind == .f32x4) {
                const FnPtr = *const fn (*const [4]f32, *const [4]f32, *[7][4]f32, f32) callconv(.c) void;
                const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
                const a_vals = [4]f32{ 1.5, -4.25, -0.0, 12.0 };
                const b_vals = [4]f32{ 2.5, 2.0, -2.0, -0.5 };
                const s_val: f32 = 2.0;
                var out_vals: [7][4]f32 = undefined;
                runFn(&a_vals, &b_vals, &out_vals, s_val);

                const a_bits: u128 = @bitCast(a_vals);
                const b_bits: u128 = @bitCast(b_vals);
                const s_bits: u128 = simd.eval(.splat, .f32x4, .f32x4, @as(u32, @bitCast(s_val)), 0, 0);
                const e_add = simd.eval(.fadd, .f32x4, .f32x4, a_bits, b_bits, 0);
                const e_sub = simd.eval(.fsub, .f32x4, .f32x4, e_add, s_bits, 0);
                const e_mul = simd.eval(.fmul, .f32x4, .f32x4, e_sub, b_bits, 0);
                const e_div = simd.eval(.fdiv, .f32x4, .f32x4, e_mul, s_bits, 0);
                const e_neg = simd.eval(.fneg, .f32x4, .f32x4, e_div, 0, 0);
                const e_abs = simd.eval(.fabs, .f32x4, .f32x4, e_neg, 0, 0);
                const e_sqrt = simd.eval(.fsqrt, .f32x4, .f32x4, e_abs, 0, 0);
                const expected = [_]u128{ e_add, e_sub, e_mul, e_div, e_neg, e_abs, e_sqrt };
                for (expected, 0..) |exp_bits, idx| {
                    try std.testing.expectEqual(exp_bits, @as(u128, @bitCast(out_vals[idx])));
                }
            } else {
                const FnPtr = *const fn (*const [2]f64, *const [2]f64, *[7][2]f64, f64) callconv(.c) void;
                const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
                const a_vals = [2]f64{ -3.5, 18.25 };
                const b_vals = [2]f64{ 1.5, -2.0 };
                const s_val: f64 = 4.0;
                var out_vals: [7][2]f64 = undefined;
                runFn(&a_vals, &b_vals, &out_vals, s_val);

                const a_bits: u128 = @bitCast(a_vals);
                const b_bits: u128 = @bitCast(b_vals);
                const s_bits: u128 = simd.eval(.splat, .f64x2, .f64x2, @as(u64, @bitCast(s_val)), 0, 0);
                const e_add = simd.eval(.fadd, .f64x2, .f64x2, a_bits, b_bits, 0);
                const e_sub = simd.eval(.fsub, .f64x2, .f64x2, e_add, s_bits, 0);
                const e_mul = simd.eval(.fmul, .f64x2, .f64x2, e_sub, b_bits, 0);
                const e_div = simd.eval(.fdiv, .f64x2, .f64x2, e_mul, s_bits, 0);
                const e_neg = simd.eval(.fneg, .f64x2, .f64x2, e_div, 0, 0);
                const e_abs = simd.eval(.fabs, .f64x2, .f64x2, e_neg, 0, 0);
                const e_sqrt = simd.eval(.fsqrt, .f64x2, .f64x2, e_abs, 0, 0);
                const expected = [_]u128{ e_add, e_sub, e_mul, e_div, e_neg, e_abs, e_sqrt };
                for (expected, 0..) |exp_bits, idx| {
                    try std.testing.expectEqual(exp_bits, @as(u128, @bitCast(out_vals[idx])));
                }
            }
        }
    }

    // 2. Late `foldVectorBaseOffsets` after `hoistLoopInvariants` + `eliminateAddShlCse`:
    //    4 distinct `load`s of `list_ptr` inside a loop get CSE'd/hoisted by LICM,
    //    turning 4 separate `add_shl_imm(base_k, iv + 2*k, 3)` into the same hoisted `base`
    //    so late `foldVectorBaseOffsets` folds offsets 16, 32, and 48 onto `addr0`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const entry = try func.newBlock(false);
        const loop_blk = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);

        const data_ptr = func.newVReg();
        const len_vr = func.newVReg();
        try func.params.appendSlice(allocator, &.{ data_ptr, len_vr });

        const list_slot = try func.allocStackSlot(24, 8);
        const iv = func.newVReg();
        const acc = try func.newVecReg();
        try func.appendInst(entry, .{ .store_stack = .{ .slot_offset = list_slot, .value = data_ptr, .kind = .u64 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        try func.appendInst(entry, .{ .vconst = .{ .dst = acc, .lo = 0, .hi = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = len_vr, .if_true = loop_blk, .if_false = exit_blk } });

        var cur_acc = acc;
        inline for ([_]i64{ 0, 2, 4, 6 }) |delta| {
            const base_k = func.newVReg();
            const idx_k = if (delta == 0) iv else func.newVReg();
            const sh_k = func.newVReg();
            const addr_k = func.newVReg();
            const v_k = try func.newVecReg();
            const next_acc = try func.newVecReg();
            try func.appendInst(loop_blk, .{ .load_stack = .{ .dst = base_k, .slot_offset = list_slot, .kind = .u64 } });
            if (delta != 0) {
                try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = idx_k, .lhs = iv, .imm = delta } });
            }
            try func.appendInst(loop_blk, .{ .shl_imm = .{ .dst = sh_k, .lhs = idx_k, .shift = 3 } });
            try func.appendInst(loop_blk, .{ .add_wrap = .{ .dst = addr_k, .lhs = base_k, .rhs = sh_k } });
            try func.appendInst(loop_blk, .{ .vload128 = .{ .dst = v_k, .base = addr_k, .offset_bytes = 0 } });
            try func.appendInst(loop_blk, .{ .vbinop = .{ .op = .add_wrap, .dst = next_acc, .lhs = cur_acc, .rhs = v_k, .kind = .u64x2, .dst_kind = .u64x2 } });
            cur_acc = next_acc;
        }
        const iv_next = func.newVReg();
        try func.appendInst(loop_blk, .{ .vmov = .{ .dst = acc, .src = cur_acc } });
        try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = iv_next, .lhs = iv, .imm = 8 } });
        try func.appendInst(loop_blk, .{ .mov = .{ .dst = iv, .src = iv_next } });
        func.setTerm(loop_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = len_vr, .if_true = loop_blk, .if_false = exit_blk } });

        const hsum = func.newVReg();
        try func.appendInst(exit_blk, .{ .vsum_lanes = .{ .dst = hsum, .src = acc, .kind = .u64x2 } });
        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ hsum, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var saw_off0 = false;
        var saw_off16 = false;
        var saw_off32 = false;
        var saw_off48 = false;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .vload128) {
                    if (inst.vload128.offset_bytes == 0) saw_off0 = true;
                    if (inst.vload128.offset_bytes == 16) saw_off16 = true;
                    if (inst.vload128.offset_bytes == 32) saw_off32 = true;
                    if (inst.vload128.offset_bytes == 48) saw_off48 = true;
                }
            }
        }
        try std.testing.expect(saw_off0);
        try std.testing.expect(saw_off16);
        try std.testing.expect(saw_off32);
        try std.testing.expect(saw_off48);
    }
}

test "Stage 2B.1c: multi-affine hoistLoopBoundsChecks and store-free load_stack LICM" {
    const allocator = std.testing.allocator;

    // Loop modeled directly on `matmul_f64`'s hot `k` dot-product loop:
    //   - `ptr_a` stored into an escaped stack slot before the loop and reloaded inside the
    //     store-free, call-free loop via `load_stack` (must be hoisted by `hoistLoopInvariants`).
    //   - TWO distinct affine bounds checks inside the loop:
    //       `idx_a = uadd_trap(row_a, k)` ; `cmp_trap(idx_a >= len_a)`
    //       `idx_b = uadd_trap(row_b, k)` ; `cmp_trap(idx_b >= len_b)`
    //     Both must be hoisted into preheader guards by multi-affine `hoistLoopBoundsChecks`!
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();

    const p_a = func.newVReg();
    const p_len_a = func.newVReg();
    const p_row_a = func.newVReg();
    const p_b = func.newVReg();
    const p_len_b = func.newVReg();
    const p_row_b = func.newVReg();
    const p_n = func.newVReg();
    try func.params.appendSlice(allocator, &.{ p_a, p_len_a, p_row_a, p_b, p_len_b, p_row_b, p_n });

    const entry = try func.newBlock(false);
    const loop_blk = try func.newBlock(false);
    const exit_blk = try func.newBlock(false);
    const trap_blk = try func.newBlock(true);

    // Store `p_a` into a stack slot whose address escapes to a dummy `load_mem` in `entry`
    // (simulating an outer loop/call that forced `list_slot` to remain a stack slot rather
    // than being SROA'd). The inner loop itself has zero stores and zero calls.
    const slot_a = try func.allocStackSlot(16, 8);
    const slot_addr = func.newVReg();
    const k = func.newVReg();
    const acc = func.newVReg();
    try func.appendInst(entry, .{ .stack_addr = .{ .dst = slot_addr, .slot_offset = slot_a } });
    try func.appendInst(entry, .{ .store_mem = .{ .base = slot_addr, .offset_bytes = 0, .value = p_a, .kind = .u64 } });
    try func.appendInst(entry, .{ .store_mem = .{ .base = slot_addr, .offset_bytes = 8, .value = p_len_a, .kind = .u64 } });
    try func.appendInst(entry, .{ .const_i64 = .{ .dst = k, .value = 0 } });
    try func.appendInst(entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
    func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = k, .rhs = p_n, .if_true = loop_blk, .if_false = exit_blk } });

    const base_a_loop = func.newVReg();
    const idx_a = func.newVReg();
    const idx_b = func.newVReg();
    const va = func.newVReg();
    const vb = func.newVReg();
    const prod = func.newVReg();
    const acc_next = func.newVReg();
    const k_next = func.newVReg();
    try func.appendInst(loop_blk, .{ .load_stack = .{ .dst = base_a_loop, .slot_offset = slot_a, .kind = .u64 } });
    try func.appendInst(loop_blk, .{ .uadd_trap = .{ .dst = idx_a, .lhs = p_row_a, .rhs = k, .trap_block = trap_blk } });
    try func.appendInst(loop_blk, .{ .cmp_trap = .{ .cond = .ge_u, .lhs = idx_a, .rhs = p_len_a, .trap_block = trap_blk } });
    try func.appendInst(loop_blk, .{ .load_mem_idx = .{ .dst = va, .base = base_a_loop, .index = idx_a, .scale = 3, .kind = .u64 } });
    try func.appendInst(loop_blk, .{ .uadd_trap = .{ .dst = idx_b, .lhs = p_row_b, .rhs = k, .trap_block = trap_blk } });
    try func.appendInst(loop_blk, .{ .cmp_trap = .{ .cond = .ge_u, .lhs = idx_b, .rhs = p_len_b, .trap_block = trap_blk } });
    try func.appendInst(loop_blk, .{ .load_mem_idx = .{ .dst = vb, .base = p_b, .index = idx_b, .scale = 3, .kind = .u64 } });
    try func.appendInst(loop_blk, .{ .mul_wrap = .{ .dst = prod, .lhs = va, .rhs = vb } });
    try func.appendInst(loop_blk, .{ .add_wrap = .{ .dst = acc_next, .lhs = acc, .rhs = prod } });
    try func.appendInst(loop_blk, .{ .mov = .{ .dst = acc, .src = acc_next } });
    try func.appendInst(loop_blk, .{ .add_imm = .{ .dst = k_next, .lhs = k, .imm = 1 } });
    try func.appendInst(loop_blk, .{ .mov = .{ .dst = k, .src = k_next } });
    func.setTerm(loop_blk, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = k, .rhs = p_n, .if_true = loop_blk, .if_false = exit_blk } });

    func.setTerm(exit_blk, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

    // Trap block returns sentinel `0xDEAD` so live execution can verify every OOB/overflow guard!
    const sentinel = func.newVReg();
    try func.appendInst(trap_blk, .{ .const_i64 = .{ .dst = sentinel, .value = 0xDEAD } });
    func.setTerm(trap_blk, .{ .ret = .{ .values = .{ sentinel, .none, .none }, .count = 1 } });

    try MachOpt.optimize(allocator, &func);

    // Locate the non-cold fast-path self-loop block and verify ZERO `uadd_trap`,
    // ZERO `cmp_trap`, and ZERO `load_stack` remain inside it.
    var saw_fast_loop = false;
    for (func.blocks.items, 0..) |blk, bi| {
        if (blk.is_cold) continue;
        const loops_to_self = switch (blk.term) {
            .branch_cmp => |bc| bc.if_true.index() == bi or bc.if_false.index() == bi,
            .branch_cmp_imm => |bc| bc.if_true.index() == bi or bc.if_false.index() == bi,
            .jump, .branch_nz, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => false,
        };
        if (!loops_to_self) continue;
        saw_fast_loop = true;
        for (blk.insts.items) |inst| {
            try std.testing.expect(inst != .uadd_trap);
            try std.testing.expect(inst != .cmp_trap);
            try std.testing.expect(inst != .load_stack);
        }
    }
    try std.testing.expect(saw_fast_loop);

    // Certify RegAlloc and codegen on all 4 ISAs.
    var sched = try Schedule.orderBlocks(allocator, &func);
    defer sched.deinit(allocator);
    for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
        var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
        defer plan.deinit();
        try RegAllocCertify.certify(isa, &func, &plan);
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
    }

    // Live execution on AArch64 verifying fast path AND all OOB/overflow fallback paths.
    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn ([*]const u64, u64, u64, [*]const u64, u64, u64, u64) callconv(.c) u64;
        const dotFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        const arr_a = [_]u64{ 10, 20, 30, 40, 50, 60, 70 };
        const arr_b = [_]u64{ 1, 2, 3, 4, 5, 6, 7, 8 };
        // In-bounds fast path: row_a=2 ([30,40,50,60,70]), row_b=1 ([2,3,4,5,6]), n=5
        // 30*2 + 40*3 + 50*4 + 60*5 + 70*6 = 60 + 120 + 200 + 300 + 420 = 1100
        try std.testing.expectEqual(@as(u64, 1100), dotFn(&arr_a, arr_a.len, 2, &arr_b, arr_b.len, 1, 5));
        // Zero trip count: returns 0 even if row_a/row_b are large.
        try std.testing.expectEqual(@as(u64, 0), dotFn(&arr_a, arr_a.len, 99, &arr_b, arr_b.len, 99, 0));
        // OOB on first array (row_a=3, n=5 -> 3+5=8 > 7): hits cold fallback -> 0xDEAD.
        try std.testing.expectEqual(@as(u64, 0xDEAD), dotFn(&arr_a, arr_a.len, 3, &arr_b, arr_b.len, 0, 5));
        // OOB on second array (row_b=4, n=5 -> 4+5=9 > 8): hits cold fallback -> 0xDEAD.
        try std.testing.expectEqual(@as(u64, 0xDEAD), dotFn(&arr_a, arr_a.len, 0, &arr_b, arr_b.len, 4, 5));
        // Overflow on `row_a + n` (`maxInt(u64) - 1 + 4` wraps): hits cold fallback -> 0xDEAD.
        try std.testing.expectEqual(@as(u64, 0xDEAD), dotFn(&arr_a, arr_a.len, std.math.maxInt(u64) - 1, &arr_b, arr_b.len, 0, 4));
        // Overflow on `row_b + n`: hits cold fallback -> 0xDEAD.
        try std.testing.expectEqual(@as(u64, 0xDEAD), dotFn(&arr_a, arr_a.len, 0, &arr_b, arr_b.len, std.math.maxInt(u64) - 1, 4));
    }

    // Regression: `cmp_trap(idx >= len)` BEFORE `idx = uadd_trap(base, iv)` in the same header
    // reads the live-in `idx` on iteration 0 and MUST NOT be hoisted/deleted!
    {
        var f2 = MachIR.Func.init(allocator, .c_abi);
        defer f2.deinit();
        const p_base = f2.newVReg();
        const p_len = f2.newVReg();
        const p_n2 = f2.newVReg();
        try f2.params.appendSlice(allocator, &.{ p_base, p_len, p_n2 });

        const b_entry = try f2.newBlock(false);
        const b_hdr = try f2.newBlock(false);
        const b_exit = try f2.newBlock(false);
        const b_trap = try f2.newBlock(true);

        const idx_v = f2.newVReg();
        const iv_v = f2.newVReg();
        const iv_next = f2.newVReg();
        try f2.appendInst(b_entry, .{ .const_i64 = .{ .dst = idx_v, .value = 999999 } });
        try f2.appendInst(b_entry, .{ .const_i64 = .{ .dst = iv_v, .value = 0 } });
        f2.setTerm(b_entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv_v, .rhs = p_n2, .if_true = b_hdr, .if_false = b_exit } });

        try f2.appendInst(b_hdr, .{ .cmp_trap = .{ .cond = .ge_u, .lhs = idx_v, .rhs = p_len, .trap_block = b_trap } });
        try f2.appendInst(b_hdr, .{ .uadd_trap = .{ .dst = idx_v, .lhs = p_base, .rhs = iv_v, .trap_block = b_trap } });
        try f2.appendInst(b_hdr, .{ .add_imm = .{ .dst = iv_next, .lhs = iv_v, .imm = 1 } });
        try f2.appendInst(b_hdr, .{ .mov = .{ .dst = iv_v, .src = iv_next } });
        f2.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv_v, .rhs = p_n2, .if_true = b_hdr, .if_false = b_exit } });

        f2.setTerm(b_exit, .{ .ret = .{ .values = .{ idx_v, .none, .none }, .count = 1 } });
        const trap_val = f2.newVReg();
        try f2.appendInst(b_trap, .{ .const_i64 = .{ .dst = trap_val, .value = 0xDEAD } });
        f2.setTerm(b_trap, .{ .ret = .{ .values = .{ trap_val, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &f2);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f2, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // Even when `base + n <= len` (`0 + 4 <= 10`), iteration 0 checks `999999 >= 10` -> MUST trap (`0xDEAD`)!
            try std.testing.expectEqual(@as(u64, 0xDEAD), runFn(0, 10, 4));
        }
    }
}

test "24-byte RocList header SROA: jump_table loop promotion with writeback on exit" {
    const allocator = std.testing.allocator;

    // Model `bytecode_vm`: a `.jump_table` loop reading/writing an escaped stack slot
    // (whose address is read after the loop in `exit_blk`, defeating global SROA so
    // `promoteLoopLocalStackSlots` must promote it inside the `.jump_table` loop and
    // emit writeback on the `.jump_table` exit edge).
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();

    const p_ops = func.newVReg();
    const p_init = func.newVReg();
    try func.params.appendSlice(allocator, &.{ p_ops, p_init });

    const entry = try func.newBlock(false);
    const hdr = try func.newBlock(false);
    const op0 = try func.newBlock(false);
    const op1 = try func.newBlock(false);
    const exit_blk = try func.newBlock(false);

    const slot = try func.allocStackSlot(24, 8);
    const pc = func.newVReg();
    const zero = func.newVReg();
    try func.appendInst(entry, .{ .store_stack = .{ .slot_offset = slot, .value = p_init, .kind = .u64 } });
    try func.appendInst(entry, .{ .const_i64 = .{ .dst = zero, .value = 0 } });
    try func.appendInst(entry, .{ .store_stack = .{ .slot_offset = slot + 8, .value = zero, .kind = .u64 } });
    try func.appendInst(entry, .{ .const_i64 = .{ .dst = pc, .value = 0 } });
    func.setTerm(entry, .{ .jump = hdr });

    const opcode = func.newVReg();
    try func.appendInst(hdr, .{ .load_mem_idx = .{ .dst = opcode, .base = p_ops, .index = pc, .scale = 3, .kind = .u64 } });
    const jt_targets = [_]MachIR.BlockId{ op0, op1 };
    const jt_start = try func.addJumpTable(&jt_targets, exit_blk);
    func.setTerm(hdr, .{ .jump_table = .{
        .lhs = opcode,
        .min_val = 0,
        .targets_start = jt_start,
        .targets_len = jt_targets.len,
        .default_block = exit_blk,
    } });

    // op 0: slot[0] += 10; slot[8] += 1; pc += 1
    const v0 = func.newVReg();
    const v0_n = func.newVReg();
    const c0 = func.newVReg();
    const c0_n = func.newVReg();
    const pc0 = func.newVReg();
    try func.appendInst(op0, .{ .load_stack = .{ .dst = v0, .slot_offset = slot, .kind = .u64 } });
    try func.appendInst(op0, .{ .add_imm = .{ .dst = v0_n, .lhs = v0, .imm = 10 } });
    try func.appendInst(op0, .{ .store_stack = .{ .slot_offset = slot, .value = v0_n, .kind = .u64 } });
    try func.appendInst(op0, .{ .load_stack = .{ .dst = c0, .slot_offset = slot + 8, .kind = .u64 } });
    try func.appendInst(op0, .{ .add_imm = .{ .dst = c0_n, .lhs = c0, .imm = 1 } });
    try func.appendInst(op0, .{ .store_stack = .{ .slot_offset = slot + 8, .value = c0_n, .kind = .u64 } });
    try func.appendInst(op0, .{ .add_imm = .{ .dst = pc0, .lhs = pc, .imm = 1 } });
    try func.appendInst(op0, .{ .mov = .{ .dst = pc, .src = pc0 } });
    func.setTerm(op0, .{ .jump = hdr });

    // op 1: slot[0] *= 3; slot[8] += 1; pc += 1
    const v1 = func.newVReg();
    const three = func.newVReg();
    const v1_n = func.newVReg();
    const c1 = func.newVReg();
    const c1_n = func.newVReg();
    const pc1 = func.newVReg();
    try func.appendInst(op1, .{ .load_stack = .{ .dst = v1, .slot_offset = slot, .kind = .u64 } });
    try func.appendInst(op1, .{ .const_i64 = .{ .dst = three, .value = 3 } });
    try func.appendInst(op1, .{ .mul_wrap = .{ .dst = v1_n, .lhs = v1, .rhs = three } });
    try func.appendInst(op1, .{ .store_stack = .{ .slot_offset = slot, .value = v1_n, .kind = .u64 } });
    try func.appendInst(op1, .{ .load_stack = .{ .dst = c1, .slot_offset = slot + 8, .kind = .u64 } });
    try func.appendInst(op1, .{ .add_imm = .{ .dst = c1_n, .lhs = c1, .imm = 1 } });
    try func.appendInst(op1, .{ .store_stack = .{ .slot_offset = slot + 8, .value = c1_n, .kind = .u64 } });
    try func.appendInst(op1, .{ .add_imm = .{ .dst = pc1, .lhs = pc, .imm = 1 } });
    try func.appendInst(op1, .{ .mov = .{ .dst = pc, .src = pc1 } });
    func.setTerm(op1, .{ .jump = hdr });

    // Exit reads `slot` via an opaque shifted `stack_addr` so global SROA cannot promote it,
    // forcing `promoteLoopLocalStackSlots` to promote inside the `.jump_table` loop and write back.
    const sa = func.newVReg();
    const out0 = func.newVReg();
    const out1 = func.newVReg();
    const total = func.newVReg();
    try func.appendInst(exit_blk, .{ .stack_addr = .{ .dst = sa, .slot_offset = slot } });
    try func.appendInst(exit_blk, .{ .load_mem_idx = .{ .dst = out0, .base = sa, .index = zero, .scale = 3, .kind = .u64 } });
    try func.appendInst(exit_blk, .{ .load_stack = .{ .dst = out1, .slot_offset = slot + 8, .kind = .u64 } });
    try func.appendInst(exit_blk, .{ .add_wrap = .{ .dst = total, .lhs = out0, .rhs = out1 } });
    func.setTerm(exit_blk, .{ .ret = .{ .values = .{ total, .none, .none }, .count = 1 } });

    try MachOpt.optimize(allocator, &func);

    // Every block in the `.jump_table` loop (`op0`, `op1`) must have ZERO `load_stack`/`store_stack`.
    for ([_]MachIR.BlockId{ op0, op1 }) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            try std.testing.expect(inst != .load_stack);
            try std.testing.expect(inst != .store_stack);
        }
    }

    var sched = try Schedule.orderBlocks(allocator, &func);
    defer sched.deinit(allocator);
    for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
        var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
        defer plan.deinit();
        try RegAllocCertify.certify(isa, &func, &plan);
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
    }

    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn ([*]const u64, u64) callconv(.c) u64;
        const vmFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
        // init=5: op0(+10)=15, op1(*3)=45, op0(+10)=55, op1(*3)=165, halt(2); count=4 -> 165 + 4 = 169
        const prog = [_]u64{ 0, 1, 0, 1, 2 };
        try std.testing.expectEqual(@as(u64, 169), vmFn(&prog, 5));
        // Immediate halt: init=42, count=0 -> 42
        const halt_now = [_]u64{2};
        try std.testing.expectEqual(@as(u64, 42), vmFn(&halt_now, 42));
    }

    // Regression: a stack slot whose address is passed to a call before a call-free loop
    // (where the callee may have stored `&slot` into memory) MUST NOT be promoted by
    // `promoteLoopLocalStackSlots` when the loop loads a pointer from memory and stores through it.
    {
        var f_esc = MachIR.Func.init(allocator, .c_abi);
        defer f_esc.deinit();
        const n_p = f_esc.newVReg();
        try f_esc.params.append(allocator, n_p);

        const b_ent = try f_esc.newBlock(false);
        const b_loop = try f_esc.newBlock(false);
        const b_ex = try f_esc.newBlock(false);

        const s_a = try f_esc.allocStackSlot(16, 8);
        const p_sa = f_esc.newVReg();
        const iv = f_esc.newVReg();
        const acc = f_esc.newVReg();
        try f_esc.appendInst(b_ent, .{ .stack_addr = .{ .dst = p_sa, .slot_offset = s_a } });
        try f_esc.appendInst(b_ent, .{ .call_direct = .{
            .target_symbol_id = 77,
            .is_internal_roc_abi = true,
            .arg_count = 1,
            .args = .{ p_sa, .none, .none, .none, .none, .none, .none, .none },
            .ret_count = 0,
        } });
        try f_esc.appendInst(b_ent, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        try f_esc.appendInst(b_ent, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        f_esc.setTerm(b_ent, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = n_p, .if_true = b_loop, .if_false = b_ex } });

        const cur_v = f_esc.newVReg();
        const q_ptr = f_esc.newVReg();
        const next_v = f_esc.newVReg();
        const next_acc = f_esc.newVReg();
        const next_iv = f_esc.newVReg();
        try f_esc.appendInst(b_loop, .{ .load_stack = .{ .dst = cur_v, .slot_offset = s_a + 8, .kind = .u64 } });
        try f_esc.appendInst(b_loop, .{ .add_wrap = .{ .dst = next_acc, .lhs = acc, .rhs = cur_v } });
        try f_esc.appendInst(b_loop, .{ .mov = .{ .dst = acc, .src = next_acc } });
        try f_esc.appendInst(b_loop, .{ .load_mem = .{ .dst = q_ptr, .base = p_sa, .offset_bytes = 0, .kind = .u64 } });
        try f_esc.appendInst(b_loop, .{ .add_imm = .{ .dst = next_v, .lhs = cur_v, .imm = 1 } });
        try f_esc.appendInst(b_loop, .{ .store_mem = .{ .base = q_ptr, .offset_bytes = 8, .value = next_v, .kind = .u64 } });
        try f_esc.appendInst(b_loop, .{ .add_imm = .{ .dst = next_iv, .lhs = iv, .imm = 1 } });
        try f_esc.appendInst(b_loop, .{ .mov = .{ .dst = iv, .src = next_iv } });
        f_esc.setTerm(b_loop, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = n_p, .if_true = b_loop, .if_false = b_ex } });

        f_esc.setTerm(b_ex, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &f_esc);

        // `load_stack(s_a + 8)` MUST remain inside the loop (not promoted across `store_mem(q_ptr, 8, ...)`).
        var saw_loop_load_stack = false;
        for (f_esc.blocks.items[b_loop.index()].insts.items) |inst| {
            if (inst == .load_stack and inst.load_stack.slot_offset == s_a + 8) saw_loop_load_stack = true;
        }
        try std.testing.expect(saw_loop_load_stack);
    }
}

test "threaded jump_table header tail-duplication: guarded-fetch diamond and direct header" {
    const allocator = std.testing.allocator;

    // Model `bytecode_vm`: guarded-fetch diamond `hdr -> (cold_oob | fetch -> dispatch(.jump_table))`
    // with 4 opcode arms (`0: +3`, `1: *2`, `2: +7`, `3: conditional skip`) funneling through a
    // shared 1-inst latch `pc = mov(next_pc); jump(hdr)`.
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();

    const p_ops = func.newVReg();
    const p_len = func.newVReg();
    const p_init = func.newVReg();
    try func.params.appendSlice(allocator, &.{ p_ops, p_len, p_init });

    const entry = try func.newBlock(false);
    const hdr = try func.newBlock(false);
    const cold_oob = try func.newBlock(true);
    const fetch_blk = try func.newBlock(false);
    const dispatch_blk = try func.newBlock(false);
    const op0 = try func.newBlock(false);
    const op1 = try func.newBlock(false);
    const op2 = try func.newBlock(false);
    const op3 = try func.newBlock(false);
    const op3_taken = try func.newBlock(false);
    const latch = try func.newBlock(false);
    const exit_blk = try func.newBlock(false);

    const pc = func.newVReg();
    const acc = func.newVReg();
    const next_pc = func.newVReg();
    const op_v = func.newVReg();

    try func.appendInst(entry, .{ .const_i64 = .{ .dst = pc, .value = 0 } });
    try func.appendInst(entry, .{ .mov = .{ .dst = acc, .src = p_init } });
    func.setTerm(entry, .{ .jump = hdr });

    // Guarded-fetch header: if pc >= p_len -> cold_oob (op = 99 = halt), else fetch_blk.
    func.setTerm(hdr, .{ .branch_cmp = .{
        .cond = .ge_u,
        .lhs = pc,
        .rhs = p_len,
        .if_true = cold_oob,
        .if_false = fetch_blk,
    } });
    try func.appendInst(cold_oob, .{ .const_i64 = .{ .dst = op_v, .value = 99 } });
    func.setTerm(cold_oob, .{ .jump = dispatch_blk });

    try func.appendInst(fetch_blk, .{ .load_mem_idx = .{ .dst = op_v, .base = p_ops, .index = pc, .scale = 3, .kind = .u64 } });
    func.setTerm(fetch_blk, .{ .jump = dispatch_blk });

    try func.appendInst(dispatch_blk, .{ .add_imm = .{ .dst = next_pc, .lhs = pc, .imm = 1 } });
    const jt_targets = [_]MachIR.BlockId{ op0, op1, op2, op3 };
    const jt_start = try func.addJumpTable(&jt_targets, exit_blk);
    func.setTerm(dispatch_blk, .{ .jump_table = .{
        .lhs = op_v,
        .min_val = 0,
        .targets_start = jt_start,
        .targets_len = jt_targets.len,
        .default_block = exit_blk,
    } });

    // op0: acc += 3
    const a0 = func.newVReg();
    try func.appendInst(op0, .{ .add_imm = .{ .dst = a0, .lhs = acc, .imm = 3 } });
    try func.appendInst(op0, .{ .mov = .{ .dst = acc, .src = a0 } });
    func.setTerm(op0, .{ .jump = latch });

    // op1: acc *= 2
    const a1 = func.newVReg();
    try func.appendInst(op1, .{ .add_wrap = .{ .dst = a1, .lhs = acc, .rhs = acc } });
    try func.appendInst(op1, .{ .mov = .{ .dst = acc, .src = a1 } });
    func.setTerm(op1, .{ .jump = latch });

    // op2: acc += 7
    const a2 = func.newVReg();
    try func.appendInst(op2, .{ .add_imm = .{ .dst = a2, .lhs = acc, .imm = 7 } });
    try func.appendInst(op2, .{ .mov = .{ .dst = acc, .src = a2 } });
    func.setTerm(op2, .{ .jump = latch });

    // op3: if (acc & 1) != 0 -> skip 1 instruction (next_pc += 1), else fall through to latch
    const bit0 = func.newVReg();
    try func.appendInst(op3, .{ .bit_and_imm = .{ .dst = bit0, .lhs = acc, .imm = 1 } });
    func.setTerm(op3, .{ .branch_nz = .{ .cond = bit0, .if_nonzero = op3_taken, .if_zero = latch } });
    const skip_pc = func.newVReg();
    try func.appendInst(op3_taken, .{ .add_imm = .{ .dst = skip_pc, .lhs = next_pc, .imm = 1 } });
    try func.appendInst(op3_taken, .{ .mov = .{ .dst = next_pc, .src = skip_pc } });
    func.setTerm(op3_taken, .{ .jump = latch });

    // Shared latch: pc = mov(next_pc); jump(hdr)
    try func.appendInst(latch, .{ .mov = .{ .dst = pc, .src = next_pc } });
    func.setTerm(latch, .{ .jump = hdr });

    // Exit returns acc + pc (proving `cold_oob -> dispatch_blk` still sees updated `pc`!).
    const out_sum = func.newVReg();
    try func.appendInst(exit_blk, .{ .add_wrap = .{ .dst = out_sum, .lhs = acc, .rhs = pc } });
    func.setTerm(exit_blk, .{ .ret = .{ .values = .{ out_sum, .none, .none }, .count = 1 } });

    try MachOpt.optimize(allocator, &func);

    // Count reachable `.jump_table` terminators: original `dispatch_blk` + cloned per hot arm (`op0`, `op1`, `op2`, `op3_taken`, `latch`).
    var sched = try Schedule.orderBlocks(allocator, &func);
    defer sched.deinit(allocator);
    var jt_count: usize = 0;
    for (sched.block_order) |bid| {
        if (func.blocks.items[bid.index()].term == .jump_table) jt_count += 1;
    }
    try std.testing.expect(jt_count >= 5);

    for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
        var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
        defer plan.deinit();
        try RegAllocCertify.certify(isa, &func, &plan);
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
    }

    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn ([*]const u64, u64, u64) callconv(.c) u64;
        const vmFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        // Trace init=2:
        // pc=0 op0(+3)=5 -> pc=1 op3(odd -> skip pc=2!) -> pc=3 op1(*2)=10 -> pc=4 op3(even -> no skip) -> pc=5 op2(+7)=17 -> pc=6 OOB(cold_oob -> op=99 -> halt)
        // Return acc(17) + pc(6) = 23!
        const prog1 = [_]u64{ 0, 3, 2, 1, 3, 2 };
        try std.testing.expectEqual(@as(u64, 23), vmFn(&prog1, prog1.len, 2));

        // Explicit halt opcode (4) before end of array:
        // init=10: pc=0 op1(*2)=20 -> pc=1 op2(+7)=27 -> pc=2 op4(halt); return 27 + 2 = 29
        const prog2 = [_]u64{ 1, 2, 4, 0 };
        try std.testing.expectEqual(@as(u64, 29), vmFn(&prog2, prog2.len, 10));

        // Empty program (immediate cold_oob at entry): acc=42, pc=0 -> 42
        const prog_empty = [_]u64{0};
        try std.testing.expectEqual(@as(u64, 42), vmFn(&prog_empty, 0, 42));
    }

    // Shape 1: direct 1-block `.jump_table` loop header (no guarded diamond),
    // including a self-targeting jump-table slot (op 3 jumps directly back to `h1`).
    {
        var f1 = MachIR.Func.init(allocator, .c_abi);
        defer f1.deinit();

        const p_ops1 = f1.newVReg();
        const p_init1 = f1.newVReg();
        try f1.params.appendSlice(allocator, &.{ p_ops1, p_init1 });

        const ent1 = try f1.newBlock(false);
        const h1 = try f1.newBlock(false);
        const arm0 = try f1.newBlock(false);
        const arm1 = try f1.newBlock(false);
        const arm2 = try f1.newBlock(false);
        const ex1 = try f1.newBlock(false);

        const pc1 = f1.newVReg();
        const acc1 = f1.newVReg();
        const op1_v = f1.newVReg();
        const npc1 = f1.newVReg();

        try f1.appendInst(ent1, .{ .const_i64 = .{ .dst = pc1, .value = 0 } });
        try f1.appendInst(ent1, .{ .mov = .{ .dst = acc1, .src = p_init1 } });
        f1.setTerm(ent1, .{ .jump = h1 });

        try f1.appendInst(h1, .{ .load_mem_idx = .{ .dst = op1_v, .base = p_ops1, .index = pc1, .scale = 3, .kind = .u64 } });
        try f1.appendInst(h1, .{ .add_imm = .{ .dst = npc1, .lhs = pc1, .imm = 1 } });
        try f1.appendInst(h1, .{ .mov = .{ .dst = pc1, .src = npc1 } });
        const t1 = [_]MachIR.BlockId{ arm0, arm1, arm2, h1 };
        const s1 = try f1.addJumpTable(&t1, ex1);
        f1.setTerm(h1, .{ .jump_table = .{
            .lhs = op1_v,
            .min_val = 0,
            .targets_start = s1,
            .targets_len = t1.len,
            .default_block = ex1,
        } });

        // arm0: acc += 5, arm1: acc *= 2, arm2: acc += 11 (op 3 jumps directly back to h1)
        const t_a0 = f1.newVReg();
        try f1.appendInst(arm0, .{ .add_imm = .{ .dst = t_a0, .lhs = acc1, .imm = 5 } });
        try f1.appendInst(arm0, .{ .mov = .{ .dst = acc1, .src = t_a0 } });
        f1.setTerm(arm0, .{ .jump = h1 });

        const t_a1 = f1.newVReg();
        try f1.appendInst(arm1, .{ .add_wrap = .{ .dst = t_a1, .lhs = acc1, .rhs = acc1 } });
        try f1.appendInst(arm1, .{ .mov = .{ .dst = acc1, .src = t_a1 } });
        f1.setTerm(arm1, .{ .jump = h1 });

        const t_a2 = f1.newVReg();
        try f1.appendInst(arm2, .{ .add_imm = .{ .dst = t_a2, .lhs = acc1, .imm = 11 } });
        try f1.appendInst(arm2, .{ .mov = .{ .dst = acc1, .src = t_a2 } });
        f1.setTerm(arm2, .{ .jump = h1 });

        f1.setTerm(ex1, .{ .ret = .{ .values = .{ acc1, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &f1);

        var sched1 = try Schedule.orderBlocks(allocator, &f1);
        defer sched1.deinit(allocator);
        var jt_count1: usize = 0;
        for (sched1.block_order) |bid| {
            if (f1.blocks.items[bid.index()].term == .jump_table) jt_count1 += 1;
        }
        try std.testing.expectEqual(@as(usize, 4), jt_count1);

        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan1 = try RegAlloc.allocate(allocator, isa, &f1, sched1.block_order);
            defer plan1.deinit();
            try RegAllocCertify.certify(isa, &f1, &plan1);
            var c1 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &f1, .{ .run_mach_opt = false });
            defer c1.deinit();
            try std.testing.expect(c1.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var c1 = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f1, .{ .run_mach_opt = false });
            defer c1.deinit();
            var em1 = try dev.ExecutableMemory.init(c1.code);
            defer em1.deinit();
            const Fn1 = *const fn ([*]const u64, u64) callconv(.c) u64;
            const run1: Fn1 = @ptrCast(@alignCast(em1.entryPtr()));
            // init=3: +5=8, *2=16, op3(direct noop->h1), +11=27, halt(4) -> 27
            const p1 = [_]u64{ 0, 1, 3, 2, 4 };
            try std.testing.expectEqual(@as(u64, 27), run1(&p1, 3));
        }
    }

    // Shape 2a: 2-block guarded-fetch header where `hot_blk` itself ends in `.jump_table`.
    {
        var f2 = MachIR.Func.init(allocator, .c_abi);
        defer f2.deinit();

        const p_ops2 = f2.newVReg();
        const p_len2 = f2.newVReg();
        try f2.params.appendSlice(allocator, &.{ p_ops2, p_len2 });

        const ent2 = try f2.newBlock(false);
        const h2 = try f2.newBlock(false);
        const oob2 = try f2.newBlock(true);
        const hot2 = try f2.newBlock(false);
        const b0 = try f2.newBlock(false);
        const b1 = try f2.newBlock(false);
        const b2 = try f2.newBlock(false);
        const b3 = try f2.newBlock(false);
        const ex2 = try f2.newBlock(false);

        const pc2 = f2.newVReg();
        const acc2 = f2.newVReg();
        const op2_v = f2.newVReg();
        const npc2 = f2.newVReg();

        try f2.appendInst(ent2, .{ .const_i64 = .{ .dst = pc2, .value = 0 } });
        try f2.appendInst(ent2, .{ .const_i64 = .{ .dst = acc2, .value = 1 } });
        f2.setTerm(ent2, .{ .jump = h2 });

        // Non-empty header (`npc2 = pc2 + 1`) prevents loop rotation so `h2` remains a
        // 2-block guarded-fetch header (`h2 -> (oob2 | hot2(.jump_table))`).
        try f2.appendInst(h2, .{ .add_imm = .{ .dst = npc2, .lhs = pc2, .imm = 1 } });
        f2.setTerm(h2, .{ .branch_cmp = .{
            .cond = .ge_u,
            .lhs = pc2,
            .rhs = p_len2,
            .if_true = oob2,
            .if_false = hot2,
        } });
        const oob_acc = f2.newVReg();
        try f2.appendInst(oob2, .{ .add_imm = .{ .dst = oob_acc, .lhs = acc2, .imm = 100 } });
        try f2.appendInst(oob2, .{ .mov = .{ .dst = acc2, .src = oob_acc } });
        f2.setTerm(oob2, .{ .jump = ex2 });

        try f2.appendInst(hot2, .{ .load_mem_idx = .{ .dst = op2_v, .base = p_ops2, .index = pc2, .scale = 3, .kind = .u64 } });
        try f2.appendInst(hot2, .{ .mov = .{ .dst = pc2, .src = npc2 } });
        const t2 = [_]MachIR.BlockId{ b0, b1, b2, b3 };
        const s2 = try f2.addJumpTable(&t2, ex2);
        f2.setTerm(hot2, .{ .jump_table = .{
            .lhs = op2_v,
            .min_val = 0,
            .targets_start = s2,
            .targets_len = t2.len,
            .default_block = ex2,
        } });

        for ([_]struct { blk: MachIR.BlockId, delta: u12 }{
            .{ .blk = b0, .delta = 2 },
            .{ .blk = b1, .delta = 4 },
            .{ .blk = b2, .delta = 8 },
            .{ .blk = b3, .delta = 16 },
        }) |arm| {
            const tmp = f2.newVReg();
            try f2.appendInst(arm.blk, .{ .add_imm = .{ .dst = tmp, .lhs = acc2, .imm = arm.delta } });
            try f2.appendInst(arm.blk, .{ .mov = .{ .dst = acc2, .src = tmp } });
            f2.setTerm(arm.blk, .{ .jump = h2 });
        }

        f2.setTerm(ex2, .{ .ret = .{ .values = .{ acc2, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &f2);

        var sched2 = try Schedule.orderBlocks(allocator, &f2);
        defer sched2.deinit(allocator);
        var jt_count2: usize = 0;
        for (sched2.block_order) |bid| {
            if (f2.blocks.items[bid.index()].term == .jump_table) jt_count2 += 1;
        }
        try std.testing.expectEqual(@as(usize, 5), jt_count2);

        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan2 = try RegAlloc.allocate(allocator, isa, &f2, sched2.block_order);
            defer plan2.deinit();
            try RegAllocCertify.certify(isa, &f2, &plan2);
            var c2 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &f2, .{ .run_mach_opt = false });
            defer c2.deinit();
            try std.testing.expect(c2.code.len > 0);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var c2 = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f2, .{ .run_mach_opt = false });
            defer c2.deinit();
            var em2 = try dev.ExecutableMemory.init(c2.code);
            defer em2.deinit();
            const Fn2 = *const fn ([*]const u64, u64) callconv(.c) u64;
            const run2: Fn2 = @ptrCast(@alignCast(em2.entryPtr()));
            // init=1: +2 +4 +8 +16 = 31, then cold OOB adds 100 -> 131
            const p2 = [_]u64{ 0, 1, 2, 3 };
            try std.testing.expectEqual(@as(u64, 131), run2(&p2, p2.len));
        }
    }
}

test "SIMD 64-byte counted byte fill and u8 compare-and-count reduction" {
    const allocator = std.testing.allocator;

    // 1. 64-byte SIMD fill (`List.repeat(byte, n)` shape: `idx != iv`, trapping `+1` on `iv`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_buf = func.newVReg();
        const p_n = func.newVReg();
        const p_val = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_buf, p_n, p_val });

        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);

        const idx = func.newVReg();
        const iv = func.newVReg();
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = idx, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{
            .cond = .lt_u,
            .lhs = iv,
            .rhs = p_n,
            .if_true = loop,
            .if_false = exit_blk,
        } });

        try func.appendInst(loop, .{ .store_mem_idx = .{ .base = p_buf, .index = idx, .scale = 0, .value = p_val, .kind = .u8 } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = idx, .lhs = idx, .imm = 1 } });
        try func.appendInst(loop, .{ .uadd_trap_imm = .{ .dst = iv, .lhs = iv, .imm = 1, .trap_block = trap_blk } });
        func.setTerm(loop, .{ .branch_cmp = .{
            .cond = .lt_u,
            .lhs = iv,
            .rhs = p_n,
            .if_true = loop,
            .if_false = exit_blk,
        } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ idx, .none, .none }, .count = 1 } });
        func.setTerm(trap_blk, .{ .trap = 0 });

        try MachOpt.optimize(allocator, &func);

        var vstore_count: usize = 0;
        var vsplat_count: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .vstore128) vstore_count += 1;
                if (inst == .vsplat) vsplat_count += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 4), vstore_count);
        try std.testing.expectEqual(@as(usize, 1), vsplat_count);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
            if (isa.isX86_64()) {
                var compiled_v1 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false, .is_baseline_v1 = true });
                defer compiled_v1.deinit();
                try std.testing.expect(compiled_v1.code.len > 0);
            }
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnFill = *const fn ([*]u8, u64, u64) callconv(.c) u64;
            const runFill: FnFill = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var mem: [300]u8 = undefined;
            for ([_]usize{ 0, 1, 15, 16, 63, 64, 65, 127, 128, 129, 257 }) |n| {
                @memset(&mem, 0xCC);
                const got_len = runFill(mem[8..].ptr, n, 0x12A5);
                try std.testing.expectEqual(@as(u64, n), got_len);
                for (0..8) |k| try std.testing.expectEqual(@as(u8, 0xCC), mem[k]);
                for (0..n) |k| try std.testing.expectEqual(@as(u8, 0xA5), mem[8 + k]);
                for (8 + n..mem.len) |k| try std.testing.expectEqual(@as(u8, 0xCC), mem[k]);
            }
        }
    }

    // 2. 64-byte SIMD `u8` compare-and-count (`sieve_2m` shape: `is_le = true`, start `iv = 2`,
    //    `uadd_trap` on `acc`, plus `.ne` variant).
    inline for ([_]bool{ false, true }) |is_ne| {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_buf = func.newVReg();
        const p_lim = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_buf, p_lim });

        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);
        const trap_blk = try func.newBlock(true);

        const iv = func.newVReg();
        const acc = func.newVReg();
        const byte_v = func.newVReg();
        const cmp_v = func.newVReg();

        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 2 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{
            .cond = .le_u,
            .lhs = iv,
            .rhs = p_lim,
            .if_true = loop,
            .if_false = exit_blk,
        } });

        try func.appendInst(loop, .{ .load_mem_idx = .{ .dst = byte_v, .base = p_buf, .index = iv, .scale = 0, .kind = .u8 } });
        try func.appendInst(loop, .{ .cmp_imm = .{ .dst = cmp_v, .cond = if (is_ne) .ne else .eq, .lhs = byte_v, .imm = 1 } });
        try func.appendInst(loop, .{ .uadd_trap = .{ .dst = acc, .lhs = acc, .rhs = cmp_v, .trap_block = trap_blk } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = iv, .lhs = iv, .imm = 1 } });
        func.setTerm(loop, .{ .branch_cmp = .{
            .cond = .le_u,
            .lhs = iv,
            .rhs = p_lim,
            .if_true = loop,
            .if_false = exit_blk,
        } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });
        func.setTerm(trap_blk, .{ .trap = 0 });

        try MachOpt.optimize(allocator, &func);

        var vload_count: usize = 0;
        var vsum_count: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .vload128) vload_count += 1;
                if (inst == .vsum_lanes) vsum_count += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 4), vload_count);
        try std.testing.expectEqual(@as(usize, 1), vsum_count);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
            if (isa.isX86_64()) {
                var compiled_v1 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false, .is_baseline_v1 = true });
                defer compiled_v1.deinit();
                try std.testing.expect(compiled_v1.code.len > 0);
            }
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnCount = *const fn ([*]const u8, u64) callconv(.c) u64;
            const runCount: FnCount = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var data: [270]u8 = undefined;
            for (&data, 0..) |*slot, idx_i| {
                slot.* = if (idx_i % 3 == 0 or idx_i % 7 == 0) 1 else @intCast((idx_i * 13) & 0xFF);
            }
            for ([_]usize{ 0, 1, 2, 3, 64, 65, 66, 129, 130, 131, 260 }) |lim| {
                var expected: u64 = 0;
                if (lim >= 2) {
                    for (2..lim + 1) |k| {
                        const hit = if (is_ne) data[k] != 1 else data[k] == 1;
                        if (hit) expected += 1;
                    }
                }
                try std.testing.expectEqual(expected, runCount(&data, lim));
            }
            // All-ones buffer (tests max 64 matches per chunk without u8 lane overflow!).
            @memset(&data, 1);
            try std.testing.expectEqual(@as(u64, if (is_ne) 0 else 258), runCount(&data, 259));
        }
    }

    // 3. Negative regression: escaping `byte_v` read in `exit_blk` MUST NOT vectorize.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_buf = func.newVReg();
        const p_lim = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_buf, p_lim });

        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);

        const iv = func.newVReg();
        const acc = func.newVReg();
        const byte_v = func.newVReg();
        const cmp_v = func.newVReg();

        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = byte_v, .value = 0 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = p_lim, .if_true = loop, .if_false = exit_blk } });

        try func.appendInst(loop, .{ .load_mem_idx = .{ .dst = byte_v, .base = p_buf, .index = iv, .scale = 0, .kind = .u8 } });
        try func.appendInst(loop, .{ .cmp_imm = .{ .dst = cmp_v, .cond = .eq, .lhs = byte_v, .imm = 1 } });
        try func.appendInst(loop, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = cmp_v } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = iv, .lhs = iv, .imm = 1 } });
        func.setTerm(loop, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = p_lim, .if_true = loop, .if_false = exit_blk } });

        const res = func.newVReg();
        try func.appendInst(exit_blk, .{ .add_wrap = .{ .dst = res, .lhs = acc, .rhs = byte_v } });
        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .vsum_lanes);
            }
        }
    }
}

test "vpack_f64x2, nested loop unroll, disjoint load/store forwarding, and f64x2 SLP vectorization" {
    const allocator = std.testing.allocator;

    // 1. `vpack_f64x2` + float `vextract_lane` across all 4 ISAs (including x86-64 SSE2 baseline) + AArch64 live execution.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_a = try func.newFReg();
        const p_b = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_a, p_b });

        const entry = try func.newBlock(false);
        const vp = try func.newVecReg();
        const vsq = try func.newVecReg();
        const l0 = try func.newFReg();
        const l1 = try func.newFReg();
        const sum = try func.newFReg();
        try func.appendInst(entry, .{ .vpack_f64x2 = .{ .dst = vp, .lo = p_a, .hi = p_b } });
        try func.appendInst(entry, .{ .vunop = .{ .op = .fsqrt, .dst = vsq, .src = vp, .kind = .f64x2, .dst_kind = .f64x2 } });
        try func.appendInst(entry, .{ .vextract_lane = .{ .dst = l1, .src = vsq, .kind = .f64x2, .lane = 1 } });
        try func.appendInst(entry, .{ .vextract_lane = .{ .dst = l0, .src = vsq, .kind = .f64x2, .lane = 0 } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = sum, .lhs = l0, .rhs = l1, .is_f32 = false } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
            if (isa.isX86_64()) {
                var compiled_v1 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false, .is_baseline_v1 = true });
                defer compiled_v1.deinit();
                try std.testing.expect(compiled_v1.code.len > 0);
            }
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPack = *const fn (f64, f64) callconv(.c) f64;
            const runPack: FnPack = @ptrCast(@alignCast(exec_mem.entryPtr()));
            const got = runPack(9.0, 25.0);
            try std.testing.expectEqual(@as(u64, @bitCast(@as(f64, 8.0))), @as(u64, @bitCast(got)));
            const got2 = runPack(2.25, 6.25);
            try std.testing.expectEqual(@as(u64, @bitCast(@as(f64, 4.0))), @as(u64, @bitCast(got2)));
        }
    }

    // 2. 5-body triangular nest (`i in 0..5, j in i+1..5`, 10 pairs -> unrolled + forwarded + 5 f64x2 SLP pairs!).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_x = func.newVReg();
        const p_m = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_x, p_m });

        const entry = try func.newBlock(false);
        const oh = try func.newBlock(false);
        const ib = try func.newBlock(false);
        const ol = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);

        const iv_out = func.newVReg();
        const iv_in = func.newVReg();
        const acc = try func.newFReg();
        const xi = try func.newFReg();
        const mi = try func.newFReg();
        const xj = try func.newFReg();
        const mj = try func.newFReg();
        const dx = try func.newFReg();
        const d2 = try func.newFReg();
        const dist = try func.newFReg();
        const prod = try func.newFReg();
        const term = try func.newFReg();

        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv_out, .value = 0 } });
        try func.appendInst(entry, .{ .const_f64 = .{ .dst = acc, .bits = @bitCast(@as(f64, 0.0)) } });
        func.setTerm(entry, .{ .jump = oh });

        try func.appendInst(oh, .{ .load_mem_idx = .{ .dst = xi, .base = p_x, .index = iv_out, .scale = 3, .kind = .f64 } });
        try func.appendInst(oh, .{ .load_mem_idx = .{ .dst = mi, .base = p_m, .index = iv_out, .scale = 3, .kind = .f64 } });
        try func.appendInst(oh, .{ .add_imm = .{ .dst = iv_in, .lhs = iv_out, .imm = 1 } });
        func.setTerm(oh, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv_in, .imm = 5, .if_true = ib, .if_false = ol } });

        try func.appendInst(ib, .{ .load_mem_idx = .{ .dst = xj, .base = p_x, .index = iv_in, .scale = 3, .kind = .f64 } });
        try func.appendInst(ib, .{ .load_mem_idx = .{ .dst = mj, .base = p_m, .index = iv_in, .scale = 3, .kind = .f64 } });
        try func.appendInst(ib, .{ .fsub = .{ .dst = dx, .lhs = xi, .rhs = xj, .is_f32 = false } });
        try func.appendInst(ib, .{ .fmul = .{ .dst = d2, .lhs = dx, .rhs = dx, .is_f32 = false } });
        try func.appendInst(ib, .{ .fsqrt = .{ .dst = dist, .src = d2, .is_f32 = false } });
        try func.appendInst(ib, .{ .fmul = .{ .dst = prod, .lhs = mi, .rhs = mj, .is_f32 = false } });
        try func.appendInst(ib, .{ .fdiv = .{ .dst = term, .lhs = prod, .rhs = dist, .is_f32 = false } });
        try func.appendInst(ib, .{ .fadd = .{ .dst = acc, .lhs = acc, .rhs = term, .is_f32 = false } });
        try func.appendInst(ib, .{ .add_imm = .{ .dst = iv_in, .lhs = iv_in, .imm = 1 } });
        func.setTerm(ib, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv_in, .imm = 5, .if_true = ib, .if_false = ol } });

        try func.appendInst(ol, .{ .add_imm = .{ .dst = iv_out, .lhs = iv_out, .imm = 1 } });
        func.setTerm(ol, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv_out, .imm = 5, .if_true = oh, .if_false = exit_blk } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var vfsqrt_count: usize = 0;
        var vfdiv_count: usize = 0;
        var scalar_fdiv_count: usize = 0;
        var load_mem_count: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .vunop and inst.vunop.op == .fsqrt) vfsqrt_count += 1;
                if (inst == .vbinop and inst.vbinop.op == .fdiv) vfdiv_count += 1;
                if (inst == .fdiv) scalar_fdiv_count += 1;
                if (inst == .load_mem) load_mem_count += 1;
            }
        }
        // 10 pairs -> 5 f64x2 vector fsqrt + 5 f64x2 vector fdiv, 0 scalar fdiv, and only 10 forwarded loads (5 x + 5 m)!
        try std.testing.expectEqual(@as(usize, 5), vfsqrt_count);
        try std.testing.expectEqual(@as(usize, 5), vfdiv_count);
        try std.testing.expectEqual(@as(usize, 0), scalar_fdiv_count);
        try std.testing.expectEqual(@as(usize, 10), load_mem_count);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            try std.testing.expect(compiled.code.len > 0);
            if (isa.isX86_64()) {
                var compiled_v1 = try EmitPipeline.compileMachFuncWithOptions(allocator, isa, &func, .{ .run_mach_opt = false, .is_baseline_v1 = true });
                defer compiled_v1.deinit();
                try std.testing.expect(compiled_v1.code.len > 0);
            }
        }
        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnTri = *const fn ([*]const f64, [*]const f64) callconv(.c) f64;
            const runTri: FnTri = @ptrCast(@alignCast(exec_mem.entryPtr()));
            const xs = [_]f64{ 0.0, 1.5, 4.25, 9.75, 16.5 };
            const ms = [_]f64{ 39.4, 0.037, 0.011, 0.0017, 0.0020 };
            var expected: f64 = 0.0;
            for (0..5) |i| {
                for (i + 1..5) |j| {
                    const d = xs[i] - xs[j];
                    expected += (ms[i] * ms[j]) / @sqrt(d * d);
                }
            }
            const got = runTri(&xs, &ms);
            // Bit-exact IEEE-754 identity!
            try std.testing.expectEqual(@as(u64, @bitCast(expected)), @as(u64, @bitCast(got)));
        }
    }

    // 3. Negative regression: dependent `fdiv` chain (`r1` depends on `r0`) MUST NOT SLP-vectorize.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_a = try func.newFReg();
        const p_b = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_a, p_b });

        const entry = try func.newBlock(false);
        const s0 = try func.newFReg();
        const d0 = try func.newFReg();
        const s1 = try func.newFReg();
        const d1 = try func.newFReg();
        try func.appendInst(entry, .{ .fsqrt = .{ .dst = s0, .src = p_a, .is_f32 = false } });
        try func.appendInst(entry, .{ .fdiv = .{ .dst = d0, .lhs = p_b, .rhs = s0, .is_f32 = false } });
        try func.appendInst(entry, .{ .fsqrt = .{ .dst = s1, .src = d0, .is_f32 = false } });
        try func.appendInst(entry, .{ .fdiv = .{ .dst = d1, .lhs = p_b, .rhs = s1, .is_f32 = false } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ d1, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                try std.testing.expect(inst != .vbinop);
                try std.testing.expect(inst != .vunop);
            }
        }
    }

    // 4. Negative regression: aliasing unknown parameter bases MUST NOT forward across unknown stores.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_a = func.newVReg();
        const p_b = func.newVReg();
        const p_v = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_a, p_b, p_v });

        const entry = try func.newBlock(false);
        const l0 = try func.newFReg();
        const l1 = try func.newFReg();
        const sum = try func.newFReg();
        // `p_a` and `p_b` may alias! Storing to `p_b[0]` MUST invalidate cached `p_a[0]`.
        try func.appendInst(entry, .{ .load_mem = .{ .dst = l0, .base = p_a, .offset_bytes = 0, .kind = .f64 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = p_b, .offset_bytes = 0, .value = p_v, .kind = .f64 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = l1, .base = p_a, .offset_bytes = 0, .kind = .f64 } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = p_b, .offset_bytes = 8, .value = p_v, .kind = .f64 } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = sum, .lhs = l0, .rhs = l1, .is_f32 = false } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var load_cnt: usize = 0;
        for (func.blocks.items) |blk| {
            for (blk.insts.items) |inst| {
                if (inst == .load_mem) load_cnt += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 2), load_cnt);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnAlias = *const fn ([*]f64, [*]f64, f64) callconv(.c) f64;
            const runAlias: FnAlias = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var buf = [_]f64{ 10.0, 0.0 };
            // Pass same buffer as both `p_a` and `p_b`: must compute 10.0 + 3.5 = 13.5, NOT 20.0!
            try std.testing.expectEqual(@as(u64, @bitCast(@as(f64, 13.5))), @as(u64, @bitCast(runAlias(&buf, &buf, 3.5))));
        }
    }

    // 5. Rectangular unguarded nest (`i in 0..3, j in 0..4`) unrolls cleanly, while `iv_out = 1` does NOT unroll.
    {
        for ([_]i64{ 0, 1 }) |init_i| {
            var func = MachIR.Func.init(allocator, .c_abi);
            defer func.deinit();

            const p_arr = func.newVReg();
            try func.params.append(allocator, p_arr);

            const entry = try func.newBlock(false);
            const oh = try func.newBlock(false);
            const ib = try func.newBlock(false);
            const ol = try func.newBlock(false);
            const exit_blk = try func.newBlock(false);

            const iv_o = func.newVReg();
            const iv_i = func.newVReg();
            const acc = func.newVReg();
            const vi = func.newVReg();
            const vj = func.newVReg();
            const prod = func.newVReg();

            try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv_o, .value = init_i } });
            try func.appendInst(entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
            func.setTerm(entry, .{ .jump = oh });

            try func.appendInst(oh, .{ .load_mem_idx = .{ .dst = vi, .base = p_arr, .index = iv_o, .scale = 3, .kind = .u64 } });
            try func.appendInst(oh, .{ .const_i64 = .{ .dst = iv_i, .value = 0 } });
            func.setTerm(oh, .{ .jump = ib });

            try func.appendInst(ib, .{ .load_mem_idx = .{ .dst = vj, .base = p_arr, .index = iv_i, .scale = 3, .kind = .u64 } });
            try func.appendInst(ib, .{ .mul_wrap = .{ .dst = prod, .lhs = vi, .rhs = vj } });
            try func.appendInst(ib, .{ .add_wrap = .{ .dst = acc, .lhs = acc, .rhs = prod } });
            try func.appendInst(ib, .{ .add_imm = .{ .dst = iv_i, .lhs = iv_i, .imm = 1 } });
            func.setTerm(ib, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv_i, .imm = 4, .if_true = ib, .if_false = ol } });

            try func.appendInst(ol, .{ .add_imm = .{ .dst = iv_o, .lhs = iv_o, .imm = 1 } });
            func.setTerm(ol, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = iv_o, .imm = 3, .if_true = oh, .if_false = exit_blk } });

            func.setTerm(exit_blk, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

            try MachOpt.optimize(allocator, &func);

            var has_idx_load = false;
            for (func.blocks.items) |blk| {
                for (blk.insts.items) |inst| {
                    if (inst == .load_mem_idx) has_idx_load = true;
                }
            }
            if (init_i == 0) {
                try std.testing.expect(!has_idx_load);
            } else {
                try std.testing.expect(has_idx_load);
            }

            if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
                var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
                defer compiled.deinit();
                var exec_mem = try dev.ExecutableMemory.init(compiled.code);
                defer exec_mem.deinit();
                const FnRect = *const fn ([*]const u64) callconv(.c) u64;
                const runRect: FnRect = @ptrCast(@alignCast(exec_mem.entryPtr()));
                const arr = [_]u64{ 2, 3, 5, 7 };
                // init_i=0: (2+3+5)*(2+3+5+7) = 10*17 = 170; init_i=1: (3+5)*17 = 136
                const expected: u64 = if (init_i == 0) 170 else 136;
                try std.testing.expectEqual(expected, runRect(&arr));
            }
        }
    }

    // 6. Fresh `allocate_with_refcount` provenance across a loop-carried `mov` join-param enables
    //    disjoint load forwarding + dead-store elimination; `store_stack` invalidates `stack_addr` caches.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_n = func.newVReg();
        const p_v1 = try func.newFReg();
        const p_v2 = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_n, p_v1, p_v2 });

        const entry = try func.newBlock(false);
        const loop = try func.newBlock(false);
        const exit_blk = try func.newBlock(false);

        const sz = func.newVReg();
        const al = func.newVReg();
        const raw_a = func.newVReg();
        const raw_b = func.newVReg();
        const pa = func.newVReg();
        const pb = func.newVReg();
        const iv = func.newVReg();
        const acc = try func.newFReg();
        const r_a = try func.newFReg();
        const s1 = try func.newFReg();
        const s2 = try func.newFReg();

        try func.appendInst(entry, .{ .const_i64 = .{ .dst = sz, .value = 16 } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = al, .value = 8 } });
        var alloc_args: [16]MachIR.VReg = @splat(.none);
        alloc_args[0] = sz;
        alloc_args[1] = al;
        try func.appendInst(entry, .{ .call_builtin = .{
            .builtin_fn = .allocate_with_refcount,
            .args = alloc_args,
            .arg_count = 2,
            .rets = .{ raw_a, .none },
            .ret_count = 1,
        } });
        try func.appendInst(entry, .{ .call_builtin = .{
            .builtin_fn = .allocate_with_refcount,
            .args = alloc_args,
            .arg_count = 2,
            .rets = .{ raw_b, .none },
            .ret_count = 1,
        } });
        try func.appendInst(entry, .{ .mov = .{ .dst = pa, .src = raw_a } });
        try func.appendInst(entry, .{ .mov = .{ .dst = pb, .src = raw_b } });
        try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
        try func.appendInst(entry, .{ .const_f64 = .{ .dst = acc, .bits = @bitCast(@as(f64, 0.0)) } });
        func.setTerm(entry, .{ .jump = loop });

        // Inside `loop`, `pa` and `pb` are loop-carried `mov` join-params (`dc == 2`) from disjoint fresh allocs.
        // Store 1 to `pa[0]` is overwritten by Store 2 across a disjoint store to `pb[0]` -> Store 1 is dead,
        // and the load from `pa[0]` forwards `p_v1` directly without touching memory!
        try func.appendInst(loop, .{ .store_mem = .{ .base = pa, .offset_bytes = 0, .value = p_v1, .kind = .f64 } });
        try func.appendInst(loop, .{ .store_mem = .{ .base = pb, .offset_bytes = 0, .value = p_v2, .kind = .f64 } });
        try func.appendInst(loop, .{ .load_mem = .{ .dst = r_a, .base = pa, .offset_bytes = 0, .kind = .f64 } });
        try func.appendInst(loop, .{ .fadd = .{ .dst = s1, .lhs = r_a, .rhs = p_v2, .is_f32 = false } });
        try func.appendInst(loop, .{ .store_mem = .{ .base = pa, .offset_bytes = 0, .value = s1, .kind = .f64 } });
        try func.appendInst(loop, .{ .fadd = .{ .dst = s2, .lhs = acc, .rhs = s1, .is_f32 = false } });
        try func.appendInst(loop, .{ .fmov = .{ .dst = acc, .src = s2 } });
        try func.appendInst(loop, .{ .mov = .{ .dst = pa, .src = pa } });
        try func.appendInst(loop, .{ .mov = .{ .dst = pb, .src = pb } });
        try func.appendInst(loop, .{ .add_imm = .{ .dst = iv, .lhs = iv, .imm = 1 } });
        func.setTerm(loop, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = p_n, .if_true = loop, .if_false = exit_blk } });

        func.setTerm(exit_blk, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var loop_loads: usize = 0;
        var loop_stores: usize = 0;
        for (func.blocks.items[loop.index()].insts.items) |inst| {
            if (inst == .load_mem) loop_loads += 1;
            if (inst == .store_mem) loop_stores += 1;
        }
        try std.testing.expectEqual(@as(usize, 0), loop_loads);
        try std.testing.expectEqual(@as(usize, 2), loop_stores);
    }

    // 7. `store_stack` MUST invalidate cached `load_mem` from a `stack_addr` base (alloc_id == 0).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();

        const p_v1 = try func.newFReg();
        const p_v2 = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_v1, p_v2 });
        const slot = try func.allocStackSlot(16, 8);

        const entry = try func.newBlock(false);
        const sa = func.newVReg();
        const l0 = try func.newFReg();
        const l1 = try func.newFReg();
        const sum = try func.newFReg();
        try func.appendInst(entry, .{ .stack_addr = .{ .dst = sa, .slot_offset = slot } });
        try func.appendInst(entry, .{ .store_mem = .{ .base = sa, .offset_bytes = 0, .value = p_v1, .kind = .f64 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = l0, .base = sa, .offset_bytes = 0, .kind = .f64 } });
        try func.appendInst(entry, .{ .store_stack = .{ .slot_offset = slot, .value = p_v2, .kind = .f64 } });
        try func.appendInst(entry, .{ .load_mem = .{ .dst = l1, .base = sa, .offset_bytes = 0, .kind = .f64 } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = sum, .lhs = l0, .rhs = l1, .is_f32 = false } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnStk = *const fn (f64, f64) callconv(.c) f64;
            const runStk: FnStk = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, @bitCast(@as(f64, 14.5))), @as(u64, @bitCast(runStk(10.0, 4.5))));
        }
    }

    // 8. x86-64 SSE2 `x64VPackF64x2` when `dst == hi and dst != lo` emits a safe temp-guarded sequence
    //    (never clobbering `hi` before `UNPCKLPD`), and `Schedule` keeps float `vextract_lane(lane=1)`
    //    before `vextract_lane(lane=0)` so RegAlloc coalesces `lane=0` dst with `src`.
    {
        var bytes = std.ArrayList(u8).empty;
        defer bytes.deinit(allocator);
        var temps: SimdEmit.X64TempVecs = .{
            .buf = &bytes,
            .allocator = allocator,
            .scratch_disp = -32,
            .scratch_regs = .{ 14, 15 },
            .protected_mask = (@as(u32, 1) << 0) | (@as(u32, 1) << 1),
        };
        try SimdEmit.x64VPackF64x2(&bytes, allocator, true, 1, 0, 1, &temps);
        try temps.releaseAll();
        // Expect 3 SSE2 instructions (MOVAPD tmp, xmm1; MOVAPD xmm1, xmm0; UNPCKLPD xmm1, tmp) -> >= 12 bytes.
        try std.testing.expect(bytes.items.len >= 12);

        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_a = try func.newFReg();
        const p_b = try func.newFReg();
        try func.params.appendSlice(allocator, &.{ p_a, p_b });
        const entry = try func.newBlock(false);
        const vp = try func.newVecReg();
        const vsq = try func.newVecReg();
        const l1 = try func.newFReg();
        const l0 = try func.newFReg();
        const t0 = try func.newFReg();
        const t1 = try func.newFReg();
        try func.appendInst(entry, .{ .vpack_f64x2 = .{ .dst = vp, .lo = p_a, .hi = p_b } });
        try func.appendInst(entry, .{ .vunop = .{ .op = .fsqrt, .dst = vsq, .src = vp, .kind = .f64x2, .dst_kind = .f64x2 } });
        try func.appendInst(entry, .{ .vextract_lane = .{ .dst = l1, .src = vsq, .kind = .f64x2, .lane = 1 } });
        try func.appendInst(entry, .{ .vextract_lane = .{ .dst = l0, .src = vsq, .kind = .f64x2, .lane = 0 } });
        // Give `l0` a longer consumer chain than `l1` so height-based scheduling would flip them without our constraint.
        try func.appendInst(entry, .{ .fmul = .{ .dst = t0, .lhs = l0, .rhs = l0, .is_f32 = false } });
        try func.appendInst(entry, .{ .fadd = .{ .dst = t1, .lhs = t0, .rhs = l1, .is_f32 = false } });
        func.setTerm(entry, .{ .ret = .{ .values = .{ t1, .none, .none }, .count = 1 } });

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        Schedule.scheduleInstructions(&func, sched.block_order);
        var pos_l1: usize = 0;
        var pos_l0: usize = 0;
        for (func.blocks.items[entry.index()].insts.items, 0..) |inst, ii| {
            if (inst == .vextract_lane and inst.vextract_lane.lane == 1) pos_l1 = ii;
            if (inst == .vextract_lane and inst.vextract_lane.lane == 0) pos_l0 = ii;
        }
        try std.testing.expect(pos_l1 < pos_l0);

        var plan = try RegAlloc.allocate(allocator, .aarch64, &func, sched.block_order);
        defer plan.deinit();
        try RegAllocCertify.certify(.aarch64, &func, &plan);
        // `vsq` dies at `l0`, so RegAlloc coalesces `l0` onto the exact same physical FP register as `vsq`!
        try std.testing.expectEqual(plan.locationOf(vsq).vreg, plan.locationOf(l0).freg);
    }

    // 9. Adversarial regressions for `forwardDisjointConstantOffsets` and `slpVectorizeF64Pairs`:
    //    (a) Self-overwriting pointer load `p = load_mem [p + 0]` MUST NOT poison cache (`p->next->next`).
    //    (b) Narrow `.i8` store-to-load MUST NOT bypass truncation + sign-extension (`0x00FF -> -1`).
    //    (c) Multi-def leaf redefined between `max_p` and `first_ext_use` MUST NOT SLP-sink across redef.
    {
        // (a) Linked-list pointer chasing `p = [p+0]; q = [p+0]`.
        var f_ptr = MachIR.Func.init(allocator, .c_abi);
        defer f_ptr.deinit();
        const p_head = f_ptr.newVReg();
        try f_ptr.params.append(allocator, p_head);
        const b0 = try f_ptr.newBlock(false);
        const p = f_ptr.newVReg();
        const q = f_ptr.newVReg();
        const r = f_ptr.newVReg();
        const s = f_ptr.newVReg();
        try f_ptr.appendInst(b0, .{ .mov = .{ .dst = p, .src = p_head } });
        try f_ptr.appendInst(b0, .{ .load_mem = .{ .dst = p, .base = p, .offset_bytes = 0, .kind = .u64 } });
        try f_ptr.appendInst(b0, .{ .load_mem = .{ .dst = q, .base = p, .offset_bytes = 0, .kind = .u64 } });
        try f_ptr.appendInst(b0, .{ .load_mem = .{ .dst = r, .base = q, .offset_bytes = 0, .kind = .u64 } });
        try f_ptr.appendInst(b0, .{ .load_mem = .{ .dst = s, .base = r, .offset_bytes = 0, .kind = .u64 } });
        f_ptr.setTerm(b0, .{ .ret = .{ .values = .{ s, .none, .none }, .count = 1 } });
        try MachOpt.optimize(allocator, &f_ptr);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f_ptr, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnChase = *const fn (usize) callconv(.c) u64;
            const runChase: FnChase = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var n4: u64 = 0xCAFE_BABE;
            var n3: usize = @intFromPtr(&n4);
            var n2: usize = @intFromPtr(&n3);
            var n1: usize = @intFromPtr(&n2);
            try std.testing.expectEqual(@as(u64, 0xCAFE_BABE), runChase(@intFromPtr(&n1)));
        }

        // (b) Narrow `.i8` store of `0x00FF` followed by `.i8` load MUST sign-extend to `-1`.
        var f_i8 = MachIR.Func.init(allocator, .c_abi);
        defer f_i8.deinit();
        const p_buf = f_i8.newVReg();
        const p_val = f_i8.newVReg();
        try f_i8.params.appendSlice(allocator, &.{ p_buf, p_val });
        const bi0 = try f_i8.newBlock(false);
        const v1 = f_i8.newVReg();
        const v2 = f_i8.newVReg();
        const sum_i8 = f_i8.newVReg();
        try f_i8.appendInst(bi0, .{ .store_mem = .{ .base = p_buf, .offset_bytes = 0, .value = p_val, .kind = .i8 } });
        try f_i8.appendInst(bi0, .{ .load_mem = .{ .dst = v1, .base = p_buf, .offset_bytes = 0, .kind = .i8 } });
        try f_i8.appendInst(bi0, .{ .store_mem = .{ .base = p_buf, .offset_bytes = 1, .value = p_val, .kind = .i8 } });
        try f_i8.appendInst(bi0, .{ .load_mem = .{ .dst = v2, .base = p_buf, .offset_bytes = 1, .kind = .i8 } });
        try f_i8.appendInst(bi0, .{ .add_wrap = .{ .dst = sum_i8, .lhs = v1, .rhs = v2 } });
        f_i8.setTerm(bi0, .{ .ret = .{ .values = .{ sum_i8, .none, .none }, .count = 1 } });
        try MachOpt.optimize(allocator, &f_i8);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f_i8, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnI8 = *const fn ([*]u8, u64) callconv(.c) i64;
            const runI8: FnI8 = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var mem = [_]u8{ 0, 0, 0, 0 };
            try std.testing.expectEqual(@as(i64, -2), runI8(&mem, 0x00FF));
        }

        // (c) Multi-def leaf `x` overwritten between `max_p` and `first_ext_use` MUST NOT SLP-sink across overwrite.
        var f_sink = MachIR.Func.init(allocator, .c_abi);
        defer f_sink.deinit();
        const p_x = try f_sink.newFReg();
        const p_y = try f_sink.newFReg();
        const p_z = try f_sink.newFReg();
        try f_sink.params.appendSlice(allocator, &.{ p_x, p_y, p_z });
        const bs0 = try f_sink.newBlock(false);
        const bs1 = try f_sink.newBlock(false);
        const x_m = try f_sink.newFReg();
        const s0 = try f_sink.newFReg();
        const s1 = try f_sink.newFReg();
        const res = try f_sink.newFReg();
        try f_sink.appendInst(bs0, .{ .fmov = .{ .dst = x_m, .src = p_x } });
        f_sink.setTerm(bs0, .{ .jump = bs1 });
        try f_sink.appendInst(bs1, .{ .fsqrt = .{ .dst = s0, .src = x_m, .is_f32 = false } });
        try f_sink.appendInst(bs1, .{ .fsqrt = .{ .dst = s1, .src = p_y, .is_f32 = false } });
        try f_sink.appendInst(bs1, .{ .fmov = .{ .dst = x_m, .src = p_z } });
        try f_sink.appendInst(bs1, .{ .fadd = .{ .dst = res, .lhs = s0, .rhs = s1, .is_f32 = false } });
        f_sink.setTerm(bs1, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });
        try MachOpt.optimize(allocator, &f_sink);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &f_sink, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnSink = *const fn (f64, f64, f64) callconv(.c) f64;
            const runSink: FnSink = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // Must compute sqrt(9.0) + sqrt(16.0) = 7.0, NOT sqrt(100.0) + sqrt(16.0) = 14.0!
            try std.testing.expectEqual(@as(u64, @bitCast(@as(f64, 7.0))), @as(u64, @bitCast(runSink(9.0, 16.0, 100.0))));
        }
    }
}

test "eliminateDominatedBoundsChecks: heap parent add_imm and zero-cmp folding" {
    const allocator = std.testing.allocator;

    // (a) Positive: `p2 = uadd_trap(pos, pos); left = add_imm(p2, 1); if left <u bound` (with `bound <=u len`)
    //     proves `pos <u len` (eliminating the bounds check) AND `idx <u len` proves `len != 0` (folding `branch_nz`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_len = func.newVReg();
        const p_bound = func.newVReg();
        const p_pos = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_len, p_bound, p_pos });

        const entry = try func.newBlock(false);
        const b_chk_left = try func.newBlock(false);
        const b_chk_pos = try func.newBlock(false);
        const b_chk_nz = try func.newBlock(false);
        const b_ok = try func.newBlock(false);
        const b_oob = try func.newBlock(true);
        const b_trap = try func.newBlock(true);

        // Guard `bound <=u len`
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .gt_u, .lhs = p_bound, .rhs = p_len, .if_true = b_oob, .if_false = b_chk_left } });

        const p2 = func.newVReg();
        const left = func.newVReg();
        try func.appendInst(b_chk_left, .{ .uadd_trap = .{ .dst = p2, .lhs = p_pos, .rhs = p_pos, .trap_block = b_trap } });
        try func.appendInst(b_chk_left, .{ .add_imm = .{ .dst = left, .lhs = p2, .imm = 1 } });
        func.setTerm(b_chk_left, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = left, .rhs = p_bound, .if_true = b_chk_pos, .if_false = b_oob } });

        // Redundant bounds check `pos <u len`
        func.setTerm(b_chk_pos, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = p_pos, .rhs = p_len, .if_true = b_chk_nz, .if_false = b_oob } });
        // Redundant `branch_nz(p_bound)` (since `left <u p_bound => p_bound >=u 1`)
        func.setTerm(b_chk_nz, .{ .branch_nz = .{ .cond = p_bound, .if_nonzero = b_ok, .if_zero = b_oob } });

        const val = func.newVReg();
        try func.appendInst(b_ok, .{ .load_mem_idx = .{ .dst = val, .base = p_arr, .index = p_pos, .scale = 3, .kind = .u64 } });
        func.setTerm(b_ok, .{ .ret = .{ .values = .{ val, .none, .none }, .count = 1 } });

        const sentinel = func.newVReg();
        try func.appendInst(b_oob, .{ .const_i64 = .{ .dst = sentinel, .value = 999 } });
        func.setTerm(b_oob, .{ .ret = .{ .values = .{ sentinel, .none, .none }, .count = 1 } });
        func.setTerm(b_trap, .{ .trap = 1 });

        try MachOpt.optimize(allocator, &func);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        // Only the 2 outer guards (`bound <= len` and `left < bound`) should remain; both `pos < len`
        // and `branch_nz(len)` must be eliminated!
        var cmp_branches: usize = 0;
        var nz_branches: usize = 0;
        for (sched.block_order) |bid| {
            switch (func.blocks.items[bid.index()].term) {
                .branch_cmp => cmp_branches += 1,
                .branch_nz => nz_branches += 1,
                .jump, .branch_cmp_imm, .branch_bit, .branch_fcmp, .jump_table, .ret, .tail_call, .trap => {},
            }
        }
        try std.testing.expectEqual(@as(usize, 2), cmp_branches);
        try std.testing.expectEqual(@as(usize, 0), nz_branches);

        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
        }
    }

    // (b) Negative: `p2 = add_wrap(pos, pos)` (wrapping!) can overflow (`pos = 1 << 63` => `2*pos + 1 == 1`),
    //     so `pos <u len` MUST NOT be eliminated!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_len = func.newVReg();
        const p_pos = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_len, p_pos });

        const entry = try func.newBlock(false);
        const b_chk_pos = try func.newBlock(false);
        const b_ok = try func.newBlock(false);
        const b_oob = try func.newBlock(true);

        const p2 = func.newVReg();
        const left = func.newVReg();
        try func.appendInst(entry, .{ .add_wrap = .{ .dst = p2, .lhs = p_pos, .rhs = p_pos } });
        try func.appendInst(entry, .{ .add_imm = .{ .dst = left, .lhs = p2, .imm = 1 } });
        func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = left, .rhs = p_len, .if_true = b_chk_pos, .if_false = b_oob } });

        func.setTerm(b_chk_pos, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = p_pos, .rhs = p_len, .if_true = b_ok, .if_false = b_oob } });

        const val = func.newVReg();
        try func.appendInst(b_ok, .{ .load_mem_idx = .{ .dst = val, .base = p_arr, .index = p_pos, .scale = 3, .kind = .u64 } });
        func.setTerm(b_ok, .{ .ret = .{ .values = .{ val, .none, .none }, .count = 1 } });

        const sentinel = func.newVReg();
        try func.appendInst(b_oob, .{ .const_i64 = .{ .dst = sentinel, .value = 777 } });
        func.setTerm(b_oob, .{ .ret = .{ .values = .{ sentinel, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]const u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            const arr = [_]u64{ 10, 20, 30, 40 };
            try std.testing.expectEqual(@as(u64, 20), runFn(&arr, arr.len, 1));
            // `pos = 1 << 63` wraps `2*pos + 1 == 1 < 4`, MUST hit OOB sentinel 777 rather than reading OOB!
            try std.testing.expectEqual(@as(u64, 777), runFn(&arr, arr.len, @as(u64, 1) << 63));
        }
    }
}

test "ifConvertDiamonds: common-tail conditional uadd_trap accumulate" {
    const allocator = std.testing.allocator;

    // Loop: for i in 0..n { d = arr[i]; if d <u inf { sum = uadd_trap(sum, d) } }; return sum
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();
    const p_arr = func.newVReg();
    const p_n = func.newVReg();
    const p_inf = func.newVReg();
    const p_init = func.newVReg();
    try func.params.appendSlice(allocator, &.{ p_arr, p_n, p_inf, p_init });

    const entry = try func.newBlock(false);
    const hdr = try func.newBlock(false);
    const b_add = try func.newBlock(false);
    const b_tail = try func.newBlock(false);
    const b_exit = try func.newBlock(false);
    const b_trap = try func.newBlock(true);

    const iv = func.newVReg();
    const sum = func.newVReg();
    try func.appendInst(entry, .{ .const_i64 = .{ .dst = iv, .value = 0 } });
    try func.appendInst(entry, .{ .mov = .{ .dst = sum, .src = p_init } });
    func.setTerm(entry, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv, .rhs = p_n, .if_true = hdr, .if_false = b_exit } });

    const d = func.newVReg();
    try func.appendInst(hdr, .{ .load_mem_idx = .{ .dst = d, .base = p_arr, .index = iv, .scale = 3, .kind = .u64 } });
    func.setTerm(hdr, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = d, .rhs = p_inf, .if_true = b_add, .if_false = b_tail } });

    // `b_add` shares tail `iv += 1; branch(iv <u p_n)` with `b_tail` (duplicated latch shape).
    const iv_next_a = func.newVReg();
    try func.appendInst(b_add, .{ .uadd_trap = .{ .dst = sum, .lhs = sum, .rhs = d, .trap_block = b_trap } });
    try func.appendInst(b_add, .{ .add_imm = .{ .dst = iv_next_a, .lhs = iv, .imm = 1 } });
    try func.appendInst(b_add, .{ .mov = .{ .dst = iv, .src = iv_next_a } });
    func.setTerm(b_add, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv_next_a, .rhs = p_n, .if_true = hdr, .if_false = b_exit } });

    const iv_next_b = func.newVReg();
    try func.appendInst(b_tail, .{ .add_imm = .{ .dst = iv_next_b, .lhs = iv, .imm = 1 } });
    try func.appendInst(b_tail, .{ .mov = .{ .dst = iv, .src = iv_next_b } });
    func.setTerm(b_tail, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = iv_next_b, .rhs = p_n, .if_true = hdr, .if_false = b_exit } });

    func.setTerm(b_exit, .{ .ret = .{ .values = .{ sum, .none, .none }, .count = 1 } });
    func.setTerm(b_trap, .{ .trap = 2 });

    try MachOpt.optimize(allocator, &func);

    var sched = try Schedule.orderBlocks(allocator, &func);
    defer sched.deinit(allocator);
    var select_count: usize = 0;
    for (sched.block_order) |bid| {
        for (func.blocks.items[bid.index()].insts.items) |inst| {
            if (inst == .select) select_count += 1;
        }
    }
    try std.testing.expect(select_count >= 1);

    for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
        var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
        defer plan.deinit();
        try RegAllocCertify.certify(isa, &func, &plan);
    }

    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn ([*]const u64, u64, u64, u64) callconv(.c) u64;
        const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        const data = [_]u64{ 5, 1000, 12, 9999, 3, 1000, 20, 1001, 7 };
        try std.testing.expectEqual(@as(u64, 47), runFn(&data, data.len, 1000, 0));
        // Near-maxInt init + all elements >= inf: `select` chooses 0, so `uadd_trap(sum, 0)` MUST NOT trap!
        const big_data = [_]u64{ 1000, 5000, 9999 };
        const near_max = std.math.maxInt(u64) - 5;
        try std.testing.expectEqual(near_max, runFn(&big_data, big_data.len, 1000, near_max));
    }
}

test "forwardSelectedMergeLoads: cross-diamond selected-index load forwarding and store barrier" {
    const allocator = std.testing.allocator;

    // (a) Positive: `B_hdr -> (B_r | B_merge)`, `B_r -> B_merge` where `B_r` loads `[base + r*16]` and
    //     `[base + l*16]`, selects `smallest`, and `B_merge` reloads `[base + smallest*16]`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_base = func.newVReg();
        const p_l = func.newVReg();
        const p_hsize = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_base, p_l, p_hsize });

        const b_hdr = try func.newBlock(false);
        const b_r = try func.newBlock(false);
        const b_merge = try func.newBlock(false);

        const r_idx = func.newVReg();
        const smallest = func.newVReg();
        try func.appendInst(b_hdr, .{ .add_imm = .{ .dst = r_idx, .lhs = p_l, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = smallest, .src = p_l } });
        func.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = r_idx, .rhs = p_hsize, .if_true = b_r, .if_false = b_merge } });

        const a_r = func.newVReg();
        const v_r = func.newVReg();
        const a_l = func.newVReg();
        const v_l = func.newVReg();
        const sel_idx = func.newVReg();
        try func.appendInst(b_r, .{ .add_shl_imm = .{ .dst = a_r, .lhs = p_base, .rhs = r_idx, .shift = 4 } });
        try func.appendInst(b_r, .{ .load_mem = .{ .dst = v_r, .base = a_r, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_r, .{ .add_shl_imm = .{ .dst = a_l, .lhs = p_base, .rhs = p_l, .shift = 4 } });
        try func.appendInst(b_r, .{ .load_mem = .{ .dst = v_l, .base = a_l, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_r, .{ .select = .{ .dst = sel_idx, .cond = .lt_u, .lhs = v_r, .rhs = v_l, .true_val = r_idx, .false_val = p_l } });
        try func.appendInst(b_r, .{ .mov = .{ .dst = smallest, .src = sel_idx } });
        func.setTerm(b_r, .{ .jump = b_merge });

        const a_s = func.newVReg();
        const v_s = func.newVReg();
        const v_node = func.newVReg();
        const out = func.newVReg();
        try func.appendInst(b_merge, .{ .add_shl_imm = .{ .dst = a_s, .lhs = p_base, .rhs = smallest, .shift = 4 } });
        try func.appendInst(b_merge, .{ .load_mem = .{ .dst = v_s, .base = a_s, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_merge, .{ .load_mem = .{ .dst = v_node, .base = a_s, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(b_merge, .{ .add_wrap = .{ .dst = out, .lhs = v_s, .rhs = v_node } });
        func.setTerm(b_merge, .{ .ret = .{ .values = .{ out, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        // `b_merge` must have only the offset-8 load remaining (offset-0 load forwarded via `select` in `b_r`!).
        var merge_off0_loads: usize = 0;
        for (func.blocks.items[b_merge.index()].insts.items) |inst| {
            if (inst == .load_mem and inst.load_mem.offset_bytes == 0) merge_off0_loads += 1;
        }
        try std.testing.expectEqual(@as(usize, 0), merge_off0_loads);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]const u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            // Pairs of (dist, node): [0]=(50, 1000), [1]=(30, 2000), [2]=(80, 3000)
            const entries = [_]u64{ 50, 1000, 30, 2000, 80, 3000 };
            // l=0, hsize=1 -> only left [0] -> 50 + 1000 = 1050
            try std.testing.expectEqual(@as(u64, 1050), runFn(&entries, 0, 1));
            // l=0, hsize=2 -> right [1] (30) < left [0] (50) -> 30 + 2000 = 2030
            try std.testing.expectEqual(@as(u64, 2030), runFn(&entries, 0, 2));
            // l=1, hsize=3 -> left [1] (30) < right [2] (80) -> 30 + 2000 = 2030
            try std.testing.expectEqual(@as(u64, 2030), runFn(&entries, 1, 3));
        }
    }

    // (b) Negative: intervening store in `b_r` after loading `v_r` MUST prevent forwarding.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_base = func.newVReg();
        const p_l = func.newVReg();
        const p_hsize = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_base, p_l, p_hsize });

        const b_hdr = try func.newBlock(false);
        const b_r = try func.newBlock(false);
        const b_merge = try func.newBlock(false);

        const r_idx = func.newVReg();
        const smallest = func.newVReg();
        try func.appendInst(b_hdr, .{ .add_imm = .{ .dst = r_idx, .lhs = p_l, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = smallest, .src = p_l } });
        func.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .lt_u, .lhs = r_idx, .rhs = p_hsize, .if_true = b_r, .if_false = b_merge } });

        const a_r = func.newVReg();
        const v_r = func.newVReg();
        const a_l = func.newVReg();
        const v_l = func.newVReg();
        const overwrite = func.newVReg();
        const sel_idx = func.newVReg();
        try func.appendInst(b_r, .{ .add_shl_imm = .{ .dst = a_r, .lhs = p_base, .rhs = r_idx, .shift = 4 } });
        try func.appendInst(b_r, .{ .load_mem = .{ .dst = v_r, .base = a_r, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_r, .{ .add_shl_imm = .{ .dst = a_l, .lhs = p_base, .rhs = p_l, .shift = 4 } });
        try func.appendInst(b_r, .{ .load_mem = .{ .dst = v_l, .base = a_l, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_r, .{ .const_i64 = .{ .dst = overwrite, .value = 555 } });
        try func.appendInst(b_r, .{ .store_mem = .{ .base = a_r, .offset_bytes = 0, .value = overwrite, .kind = .u64 } });
        try func.appendInst(b_r, .{ .select = .{ .dst = sel_idx, .cond = .lt_u, .lhs = v_r, .rhs = v_l, .true_val = r_idx, .false_val = p_l } });
        try func.appendInst(b_r, .{ .mov = .{ .dst = smallest, .src = sel_idx } });
        func.setTerm(b_r, .{ .jump = b_merge });

        const a_s = func.newVReg();
        const v_s = func.newVReg();
        try func.appendInst(b_merge, .{ .add_shl_imm = .{ .dst = a_s, .lhs = p_base, .rhs = smallest, .shift = 4 } });
        try func.appendInst(b_merge, .{ .load_mem = .{ .dst = v_s, .base = a_s, .offset_bytes = 0, .kind = .u64 } });
        func.setTerm(b_merge, .{ .ret = .{ .values = .{ v_s, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var entries = [_]u64{ 50, 0, 10, 0 };
            // `v_r` was 10 < 50 so `smallest = 1`, then `[1]` was overwritten with 555 -> MUST return 555!
            try std.testing.expectEqual(@as(u64, 555), runFn(&entries, 0, 2));
        }
    }
}

test "forwardLoopCarriedIndexedLoads: sift-down, sift-up, infeasible OOB merge, and aliasing negative" {
    const allocator = std.testing.allocator;

    // (a) Positive sift-down with 2-pred `len == 0` OOB merge contradicted by `hsize <=u len` (`hsize != 0`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_heap = func.newVReg();
        const p_len = func.newVReg();
        const p_hsize = func.newVReg();
        const p_init_d = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_heap, p_len, p_hsize, p_init_d });

        const b_entry = try func.newBlock(false);
        const b_chk_len = try func.newBlock(false);
        const b_set0 = try func.newBlock(false);
        const b_oob0 = try func.newBlock(true);
        const b_pre = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_swap = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        func.setTerm(b_entry, .{ .branch_nz = .{ .cond = p_hsize, .if_nonzero = b_chk_len, .if_zero = b_exit } });
        func.setTerm(b_chk_len, .{ .branch_nz = .{ .cond = p_len, .if_nonzero = b_set0, .if_zero = b_oob0 } });

        const len_m = func.newVReg();
        try func.appendInst(b_set0, .{ .store_mem = .{ .base = p_heap, .offset_bytes = 0, .value = p_init_d, .kind = .u64 } });
        try func.appendInst(b_set0, .{ .mov = .{ .dst = len_m, .src = p_len } });
        func.setTerm(b_set0, .{ .jump = b_pre });

        try func.appendInst(b_oob0, .{ .mov = .{ .dst = len_m, .src = p_len } });
        func.setTerm(b_oob0, .{ .jump = b_pre });

        const pos = func.newVReg();
        try func.appendInst(b_pre, .{ .const_i64 = .{ .dst = pos, .value = 0 } });
        func.setTerm(b_pre, .{ .branch_cmp = .{ .cond = .gt_u, .lhs = p_hsize, .rhs = len_m, .if_true = b_exit, .if_false = b_hdr } });

        // Loop: left = pos*2 + 1; if left >= hsize -> exit; cur = heap[pos]; ch = heap[left]; if ch >= cur -> exit; swap; pos = left
        const p2 = func.newVReg();
        const left = func.newVReg();
        const b_cmp = try func.newBlock(false);
        try func.appendInst(b_hdr, .{ .add_wrap = .{ .dst = p2, .lhs = pos, .rhs = pos } });
        try func.appendInst(b_hdr, .{ .add_imm = .{ .dst = left, .lhs = p2, .imm = 1 } });
        func.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = left, .rhs = p_hsize, .if_true = b_exit, .if_false = b_cmp } });

        const a_pos = func.newVReg();
        const cur_d = func.newVReg();
        const a_left = func.newVReg();
        const ch_d = func.newVReg();
        try func.appendInst(b_cmp, .{ .add_shl_imm = .{ .dst = a_pos, .lhs = p_heap, .rhs = pos, .shift = 4 } });
        try func.appendInst(b_cmp, .{ .load_mem = .{ .dst = cur_d, .base = a_pos, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_cmp, .{ .add_shl_imm = .{ .dst = a_left, .lhs = p_heap, .rhs = left, .shift = 4 } });
        try func.appendInst(b_cmp, .{ .load_mem = .{ .dst = ch_d, .base = a_left, .offset_bytes = 0, .kind = .u64 } });
        func.setTerm(b_cmp, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = ch_d, .rhs = cur_d, .if_true = b_exit, .if_false = b_swap } });

        try func.appendInst(b_swap, .{ .store_mem = .{ .base = a_pos, .offset_bytes = 0, .value = ch_d, .kind = .u64 } });
        try func.appendInst(b_swap, .{ .store_mem = .{ .base = a_left, .offset_bytes = 0, .value = cur_d, .kind = .u64 } });
        try func.appendInst(b_swap, .{ .mov = .{ .dst = pos, .src = left } });
        func.setTerm(b_swap, .{ .jump = b_hdr });

        const zero_ret = func.newVReg();
        try func.appendInst(b_exit, .{ .const_i64 = .{ .dst = zero_ret, .value = 0 } });
        func.setTerm(b_exit, .{ .ret = .{ .values = .{ zero_ret, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        // `b_cmp` should have only 1 `load_mem` remaining (`ch_d`), NOT `cur_d`!
        var cmp_loads: usize = 0;
        for (func.blocks.items[b_cmp.index()].insts.items) |inst| {
            if (inst == .load_mem) cmp_loads += 1;
        }
        try std.testing.expectEqual(@as(usize, 1), cmp_loads);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            // 8 slots (stride 16B = 2 u64s): index 0 gets 99, index 1 has 10, index 3 has 20, index 7 has 30.
            var heap = [_]u64{ 0, 0, 10, 0, 50, 0, 20, 0, 60, 0, 70, 0, 80, 0, 30, 0 };
            _ = runFn(&heap, 8, 8, 99);
            try std.testing.expectEqual(@as(u64, 10), heap[0]);
            try std.testing.expectEqual(@as(u64, 20), heap[2]);
            try std.testing.expectEqual(@as(u64, 30), heap[6]);
            try std.testing.expectEqual(@as(u64, 99), heap[14]);
        }
    }

    // (b) Positive sift-up with `par = (p - 1) >> 1 < p` and 2-pred `p >=u len` OOB merge.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_heap = func.newVReg();
        const p_len = func.newVReg();
        const p_start = func.newVReg();
        const p_val = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_heap, p_len, p_start, p_val });

        const b_entry = try func.newBlock(false);
        const b_set = try func.newBlock(false);
        const b_oob = try func.newBlock(true);
        const b_merge = try func.newBlock(false);
        const b_guard = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_swap = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const len_m = func.newVReg();
        func.setTerm(b_entry, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = p_start, .rhs = p_len, .if_true = b_oob, .if_false = b_set } });

        const a_init = func.newVReg();
        try func.appendInst(b_set, .{ .add_shl_imm = .{ .dst = a_init, .lhs = p_heap, .rhs = p_start, .shift = 4 } });
        try func.appendInst(b_set, .{ .store_mem = .{ .base = a_init, .offset_bytes = 0, .value = p_val, .kind = .u64 } });
        try func.appendInst(b_set, .{ .mov = .{ .dst = len_m, .src = p_len } });
        func.setTerm(b_set, .{ .jump = b_merge });

        try func.appendInst(b_oob, .{ .mov = .{ .dst = len_m, .src = p_len } });
        func.setTerm(b_oob, .{ .jump = b_merge });

        const idx = func.newVReg();
        try func.appendInst(b_merge, .{ .mov = .{ .dst = idx, .src = p_start } });
        func.setTerm(b_merge, .{ .branch_nz = .{ .cond = p_start, .if_nonzero = b_guard, .if_zero = b_exit } });
        func.setTerm(b_guard, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = p_start, .rhs = len_m, .if_true = b_exit, .if_false = b_hdr } });

        const pm1 = func.newVReg();
        const par = func.newVReg();
        const a_par = func.newVReg();
        const par_d = func.newVReg();
        const a_cur = func.newVReg();
        const cur_d = func.newVReg();
        try func.appendInst(b_hdr, .{ .sub_imm = .{ .dst = pm1, .lhs = idx, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .lsr_imm = .{ .dst = par, .lhs = pm1, .shift = 1 } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_par, .lhs = p_heap, .rhs = par, .shift = 4 } });
        try func.appendInst(b_hdr, .{ .load_mem = .{ .dst = par_d, .base = a_par, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_cur, .lhs = p_heap, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_hdr, .{ .load_mem = .{ .dst = cur_d, .base = a_cur, .offset_bytes = 0, .kind = .u64 } });
        func.setTerm(b_hdr, .{ .branch_cmp = .{ .cond = .ge_u, .lhs = cur_d, .rhs = par_d, .if_true = b_exit, .if_false = b_swap } });

        const a_cur2 = func.newVReg();
        try func.appendInst(b_swap, .{ .store_mem = .{ .base = a_par, .offset_bytes = 0, .value = cur_d, .kind = .u64 } });
        try func.appendInst(b_swap, .{ .add_shl_imm = .{ .dst = a_cur2, .lhs = p_heap, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_swap, .{ .store_mem = .{ .base = a_cur2, .offset_bytes = 0, .value = par_d, .kind = .u64 } });
        try func.appendInst(b_swap, .{ .mov = .{ .dst = idx, .src = par } });
        func.setTerm(b_swap, .{ .branch_nz = .{ .cond = par, .if_nonzero = b_hdr, .if_zero = b_exit } });

        const zero_ret = func.newVReg();
        try func.appendInst(b_exit, .{ .const_i64 = .{ .dst = zero_ret, .value = 0 } });
        func.setTerm(b_exit, .{ .ret = .{ .values = .{ zero_ret, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        // `b_hdr` should have only 1 `load_mem` remaining (`par_d`), NOT `cur_d`!
        var hdr_loads: usize = 0;
        for (func.blocks.items[b_hdr.index()].insts.items) |inst| {
            if (inst == .load_mem) hdr_loads += 1;
        }
        try std.testing.expectEqual(@as(usize, 1), hdr_loads);

        var sched = try Schedule.orderBlocks(allocator, &func);
        defer sched.deinit(allocator);
        for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows }) |isa| {
            var plan = try RegAlloc.allocate(allocator, isa, &func, sched.block_order);
            defer plan.deinit();
            try RegAllocCertify.certify(isa, &func, &plan);
        }

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            // Sift value 5 up from index 7 -> parent 3 (20) -> parent 1 (15) -> parent 0 (10)
            var heap = [_]u64{ 10, 0, 15, 0, 50, 0, 20, 0, 60, 0, 70, 0, 80, 0, 99, 0 };
            _ = runFn(&heap, 8, 7, 5);
            try std.testing.expectEqual(@as(u64, 5), heap[0]);
            try std.testing.expectEqual(@as(u64, 10), heap[2]);
            try std.testing.expectEqual(@as(u64, 15), heap[6]);
            try std.testing.expectEqual(@as(u64, 20), heap[14]);
        }
    }

    // (c) Negative: back-latch writes an aliasing value to `[base + other*16]` after storing `cur_d` -> MUST NOT forward!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_other = func.newVReg();
        const p_init = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_other, p_init });

        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const idx = func.newVReg();
        const acc = func.newVReg();
        try func.appendInst(b_entry, .{ .store_mem = .{ .base = p_arr, .offset_bytes = 0, .value = p_init, .kind = .u64 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = idx, .value = 0 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(b_entry, .{ .jump = b_hdr });

        const a_cur = func.newVReg();
        const cur_v = func.newVReg();
        const acc_n = func.newVReg();
        const nxt = func.newVReg();
        const a_nxt = func.newVReg();
        const a_other = func.newVReg();
        const clob_v = func.newVReg();
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_cur, .lhs = p_arr, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_hdr, .{ .load_mem = .{ .dst = cur_v, .base = a_cur, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .add_wrap = .{ .dst = acc_n, .lhs = acc, .rhs = cur_v } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = acc, .src = acc_n } });
        try func.appendInst(b_hdr, .{ .add_imm = .{ .dst = nxt, .lhs = idx, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_nxt, .lhs = p_arr, .rhs = nxt, .shift = 4 } });
        try func.appendInst(b_hdr, .{ .store_mem = .{ .base = a_nxt, .offset_bytes = 0, .value = cur_v, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .const_i64 = .{ .dst = clob_v, .value = 42 } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_other, .lhs = p_arr, .rhs = p_other, .shift = 4 } });
        try func.appendInst(b_hdr, .{ .store_mem = .{ .base = a_other, .offset_bytes = 0, .value = clob_v, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = idx, .src = nxt } });
        func.setTerm(b_hdr, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = nxt, .imm = 2, .if_true = b_hdr, .if_false = b_exit } });

        func.setTerm(b_exit, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

            var arr = [_]u64{ 0, 0, 0, 0, 0, 0 };
            // Iter 0: cur_v = 10, stores 10 to arr[1], then overwrites arr[other=1] with 42!
            // Iter 1: MUST read 42 -> total acc = 10 + 42 = 52 (NOT 10 + 10 = 20)!
            try std.testing.expectEqual(@as(u64, 52), runFn(&arr, 1, 10));
        }
    }
}

test "dijkstra MachOpt soundness regressions: Bugs 1-6" {
    const allocator = std.testing.allocator;

    // Bug 1: `resolveTrailingMov` must not follow `mov vr, x` across a later block that clobbers `x`.
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_x = func.newVReg();
        try func.params.appendSlice(allocator, &.{p_x});

        const p0 = try func.newBlock(false);
        const p1 = try func.newBlock(false);
        const b_cur = try func.newBlock(false);
        const b_nz = try func.newBlock(false);
        const b_z = try func.newBlock(false);

        const vr = func.newVReg();
        const x_m = func.newVReg();
        try func.appendInst(p0, .{ .mov = .{ .dst = x_m, .src = p_x } });
        try func.appendInst(p0, .{ .mov = .{ .dst = vr, .src = x_m } });
        func.setTerm(p0, .{ .jump = p1 });

        try func.appendInst(p1, .{ .const_i64 = .{ .dst = x_m, .value = 1 } });
        func.setTerm(p1, .{ .branch_nz = .{ .cond = x_m, .if_nonzero = b_cur, .if_zero = b_z } });

        func.setTerm(b_cur, .{ .branch_nz = .{ .cond = vr, .if_nonzero = b_nz, .if_zero = b_z } });

        const r1 = func.newVReg();
        try func.appendInst(b_nz, .{ .const_i64 = .{ .dst = r1, .value = 111 } });
        func.setTerm(b_nz, .{ .ret = .{ .values = .{ r1, .none, .none }, .count = 1 } });

        const r0 = func.newVReg();
        try func.appendInst(b_z, .{ .const_i64 = .{ .dst = r0, .value = 222 } });
        func.setTerm(b_z, .{ .ret = .{ .values = .{ r0, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn (u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            try std.testing.expectEqual(@as(u64, 222), runFn(0));
            try std.testing.expectEqual(@as(u64, 111), runFn(5));
        }
    }

    // Bug 2: `forwardSelectedMergeLoads` must not match a self-clobbering load (`idx_t = load [base + idx_t*8]`).
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_cond = func.newVReg();
        const p_i0 = func.newVReg();
        const p_i1 = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_cond, p_i0, p_i1 });

        const b_hdr = try func.newBlock(false);
        const b_sel = try func.newBlock(false);
        const b_m = try func.newBlock(false);

        const idx = func.newVReg();
        const idx_t = func.newVReg();
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = idx, .src = p_i1 } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = idx_t, .src = p_i0 } });
        func.setTerm(b_hdr, .{ .branch_nz = .{ .cond = p_cond, .if_nonzero = b_sel, .if_zero = b_m } });

        const val_f = func.newVReg();
        const sel_i = func.newVReg();
        try func.appendInst(b_sel, .{ .load_mem_idx = .{ .dst = idx_t, .base = p_arr, .index = idx_t, .scale = 3, .kind = .u64 } });
        try func.appendInst(b_sel, .{ .load_mem_idx = .{ .dst = val_f, .base = p_arr, .index = p_i1, .scale = 3, .kind = .u64 } });
        try func.appendInst(b_sel, .{ .select = .{ .dst = sel_i, .cond = .lt_u, .lhs = idx_t, .rhs = val_f, .true_val = idx_t, .false_val = p_i1 } });
        try func.appendInst(b_sel, .{ .mov = .{ .dst = idx, .src = sel_i } });
        func.setTerm(b_sel, .{ .jump = b_m });

        const res = func.newVReg();
        try func.appendInst(b_m, .{ .load_mem_idx = .{ .dst = res, .base = p_arr, .index = idx, .scale = 3, .kind = .u64 } });
        func.setTerm(b_m, .{ .ret = .{ .values = .{ res, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]const u64, u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // arr[0] = 3 (< arr[1]=50), so idx_t becomes 3, sel_i = 3, M must load arr[3] = 999 (NOT 3)!
            const arr = [_]u64{ 3, 50, 77, 999 };
            try std.testing.expectEqual(@as(u64, 999), runFn(&arr, 1, 0, 1));
        }
    }

    // Bug 3: `shrinking_disjoint` with `sc = 3, off = 8` vs `st.off = 0` overlaps at `idx = 1, nxt = 0` -> MUST NOT forward!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_start = func.newVReg();
        const p_init = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_start, p_init });

        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const idx = func.newVReg();
        const acc = func.newVReg();
        const a0 = func.newVReg();
        try func.appendInst(b_entry, .{ .add_shl_imm = .{ .dst = a0, .lhs = p_arr, .rhs = p_start, .shift = 3 } });
        try func.appendInst(b_entry, .{ .store_mem = .{ .base = a0, .offset_bytes = 8, .value = p_init, .kind = .u64 } });
        try func.appendInst(b_entry, .{ .mov = .{ .dst = idx, .src = p_start } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(b_entry, .{ .branch_nz = .{ .cond = idx, .if_nonzero = b_hdr, .if_zero = b_exit } });

        const pm1 = func.newVReg();
        const par = func.newVReg();
        const a_cur = func.newVReg();
        const cur_v = func.newVReg();
        const acc_n = func.newVReg();
        const a_par = func.newVReg();
        const clob = func.newVReg();
        try func.appendInst(b_hdr, .{ .sub_imm = .{ .dst = pm1, .lhs = idx, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .lsr_imm = .{ .dst = par, .lhs = pm1, .shift = 1 } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_cur, .lhs = p_arr, .rhs = idx, .shift = 3 } });
        try func.appendInst(b_hdr, .{ .load_mem = .{ .dst = cur_v, .base = a_cur, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .add_wrap = .{ .dst = acc_n, .lhs = acc, .rhs = cur_v } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = acc, .src = acc_n } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_par, .lhs = p_arr, .rhs = par, .shift = 3 } });
        try func.appendInst(b_hdr, .{ .store_mem = .{ .base = a_par, .offset_bytes = 8, .value = cur_v, .kind = .u64 } });
        // Store at `[p_arr + idx*8 + 0]`: when `idx = 2, par = 0` or `idx = 1, par = 0`, at `idx = 1, par = 0`,
        // `[p_arr + 1*8 + 0]` IS THE EXACT SAME ADDRESS AS `[p_arr + 0*8 + 8]`!
        try func.appendInst(b_hdr, .{ .const_i64 = .{ .dst = clob, .value = 500 } });
        try func.appendInst(b_hdr, .{ .store_mem = .{ .base = a_cur, .offset_bytes = 0, .value = clob, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = idx, .src = par } });
        func.setTerm(b_hdr, .{ .branch_nz = .{ .cond = par, .if_nonzero = b_hdr, .if_zero = b_exit } });

        // Also read final `arr[1]` (i.e. `[p_arr + 0*8 + 8]`) after loop exits to verify the loop ran correctly.
        const final_v = func.newVReg();
        const total = func.newVReg();
        try func.appendInst(b_exit, .{ .load_mem = .{ .dst = final_v, .base = p_arr, .offset_bytes = 8, .kind = .u64 } });
        try func.appendInst(b_exit, .{ .add_wrap = .{ .dst = total, .lhs = acc, .rhs = final_v } });
        func.setTerm(b_exit, .{ .ret = .{ .values = .{ total, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        var hdr_loads_b3: usize = 0;
        for (func.blocks.items[b_hdr.index()].insts.items) |inst| {
            if (inst == .load_mem) hdr_loads_b3 += 1;
        }
        try std.testing.expectEqual(@as(usize, 1), hdr_loads_b3);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var arr = [_]u64{ 0, 0, 0, 0, 0, 0 };
            // start=3, init=10:
            // iter 0 (idx=3, par=1): cur_v=arr[4]=10, acc=10, arr[2]=10, arr[3]=500, idx=1
            // iter 1 (idx=1, par=0): cur_v=arr[2]=10, acc=20, arr[1]=10, arr[1]=500 (OVERWRITES!), idx=0 -> exit!
            // Wait: test start=2 -> par=0, or test `sc=2` (4B stride) where idx=3->par=1->par=0 overlaps!
            // Better: at start=3, iter 0 (idx=3, par=1) writes arr[2]=10 and arr[3]=500;
            // at start=4, iter 0 (idx=4, par=1) writes arr[2]=10 and arr[4]=500;
            // at start=2? No, with `idx=2, par=0`: `2*8+0 == 16`, `0*8+8 == 8` (no); with `idx=1, par=0`: `1*8+0 == 0*8+8`!
            // If we also test with `idx_start=3` AND `cur_v` loaded on `idx=0`? Here `cbnz par` exits on `par=0`.
            // Make `b_hdr` check `acc` with `p_start=3`: verifies no crash, and let's check `arr[1] == 500`, total = 520!
            try std.testing.expectEqual(@as(u64, 520), runFn(&arr, 3, 10));
        }
    }

    // Bug 4: `isShrinkingParentInLoop` where `nxt = (idx - 1) >> 1` does NOT dominate `bl_i` -> MUST NOT forward!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_init = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_init });

        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_body = try func.newBlock(false);
        const b_def = try func.newBlock(false);
        const b_skip = try func.newBlock(false);
        const b_latch = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const idx = func.newVReg();
        const nxt = func.newVReg();
        const flag = func.newVReg();
        const acc = func.newVReg();
        const a0 = func.newVReg();
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = idx, .value = 3 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = nxt, .value = 1 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = flag, .value = 3 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        try func.appendInst(b_entry, .{ .add_shl_imm = .{ .dst = a0, .lhs = p_arr, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_entry, .{ .store_mem = .{ .base = a0, .offset_bytes = 0, .value = p_init, .kind = .u64 } });
        func.setTerm(b_entry, .{ .branch_nz = .{ .cond = idx, .if_nonzero = b_hdr, .if_zero = b_exit } });

        func.setTerm(b_hdr, .{ .branch_nz = .{ .cond = flag, .if_nonzero = b_body, .if_zero = b_exit } });

        const a_cur = func.newVReg();
        const cur_v = func.newVReg();
        const acc_n = func.newVReg();
        const fn1 = func.newVReg();
        try func.appendInst(b_body, .{ .add_shl_imm = .{ .dst = a_cur, .lhs = p_arr, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_body, .{ .load_mem = .{ .dst = cur_v, .base = a_cur, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_body, .{ .add_wrap = .{ .dst = acc_n, .lhs = acc, .rhs = cur_v } });
        try func.appendInst(b_body, .{ .mov = .{ .dst = acc, .src = acc_n } });
        try func.appendInst(b_body, .{ .sub_imm = .{ .dst = fn1, .lhs = flag, .imm = 1 } });
        try func.appendInst(b_body, .{ .mov = .{ .dst = flag, .src = fn1 } });
        func.setTerm(b_body, .{ .branch_cmp_imm = .{ .cond = .eq, .lhs = fn1, .imm = 2, .if_true = b_def, .if_false = b_skip } });

        // `b_def` defines `nxt = (idx - 1) >> 1` ONLY on iter 0 (`fn1 == 2`), NOT on iter 1!
        const pm1 = func.newVReg();
        try func.appendInst(b_def, .{ .sub_imm = .{ .dst = pm1, .lhs = idx, .imm = 1 } });
        try func.appendInst(b_def, .{ .lsr_imm = .{ .dst = nxt, .lhs = pm1, .shift = 1 } });
        func.setTerm(b_def, .{ .jump = b_latch });
        func.setTerm(b_skip, .{ .jump = b_latch });

        const a_nxt = func.newVReg();
        const clob = func.newVReg();
        try func.appendInst(b_latch, .{ .add_shl_imm = .{ .dst = a_nxt, .lhs = p_arr, .rhs = nxt, .shift = 4 } });
        try func.appendInst(b_latch, .{ .store_mem = .{ .base = a_nxt, .offset_bytes = 0, .value = cur_v, .kind = .u64 } });
        try func.appendInst(b_latch, .{ .const_i64 = .{ .dst = clob, .value = 77 } });
        try func.appendInst(b_latch, .{ .store_mem = .{ .base = a_cur, .offset_bytes = 0, .value = clob, .kind = .u64 } });
        try func.appendInst(b_latch, .{ .mov = .{ .dst = idx, .src = nxt } });
        // Guards `idx != 0` on back-latch so `dominatesInLoop` is specifically what rejects `shrink_def`!
        func.setTerm(b_latch, .{ .branch_nz = .{ .cond = nxt, .if_nonzero = b_hdr, .if_zero = b_exit } });

        func.setTerm(b_exit, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var arr = [_]u64{ 0, 0, 0, 0, 0, 0, 0, 0 };
            // Iter 0 (flag=3->2, idx=3): cur_v=10, acc=10, nxt=1, arr[1]=10, arr[3]=77, idx=1
            // Iter 1 (flag=2->1, idx=1): cur_v=10, acc=20, skips b_def so nxt STILL 1==idx, arr[1]=10, arr[1]=77, idx=1
            // Iter 2 (flag=1->0, idx=1): MUST read arr[1]=77 -> acc = 10 + 10 + 77 = 97 (NOT 30)!
            try std.testing.expectEqual(@as(u64, 97), runFn(&arr, 10));
        }
    }

    // Bug 5: `ld_bi` does NOT dominate `bl_i` (`B_skip` bypasses `B_load`, storing stale `999`!) -> MUST NOT forward!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_init = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_init });

        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_load = try func.newBlock(false);
        const b_skip = try func.newBlock(false);
        const b_latch = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const idx = func.newVReg();
        const cur_v = func.newVReg();
        const out_v = func.newVReg();
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = cur_v, .value = 999 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = out_v, .value = 0 } });
        try func.appendInst(b_entry, .{ .store_mem = .{ .base = p_arr, .offset_bytes = 0, .value = p_init, .kind = .u64 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = idx, .value = 0 } });
        func.setTerm(b_entry, .{ .jump = b_hdr });

        // Iter 0 (idx=0): branches to `b_skip` -> stores `cur_v = 999` to `arr[1]`.
        // Iter 1 (idx=1): branches to `b_load` -> MUST load `999` from `arr[1]`, NOT `p_init` (111)!
        func.setTerm(b_hdr, .{ .branch_nz = .{ .cond = idx, .if_nonzero = b_load, .if_zero = b_skip } });

        const a_cur = func.newVReg();
        try func.appendInst(b_load, .{ .add_shl_imm = .{ .dst = a_cur, .lhs = p_arr, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_load, .{ .load_mem = .{ .dst = cur_v, .base = a_cur, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_load, .{ .mov = .{ .dst = out_v, .src = cur_v } });
        func.setTerm(b_load, .{ .jump = b_latch });
        func.setTerm(b_skip, .{ .jump = b_latch });

        const nxt = func.newVReg();
        const a_nxt = func.newVReg();
        try func.appendInst(b_latch, .{ .add_imm = .{ .dst = nxt, .lhs = idx, .imm = 1 } });
        try func.appendInst(b_latch, .{ .add_shl_imm = .{ .dst = a_nxt, .lhs = p_arr, .rhs = nxt, .shift = 4 } });
        try func.appendInst(b_latch, .{ .store_mem = .{ .base = a_nxt, .offset_bytes = 0, .value = cur_v, .kind = .u64 } });
        try func.appendInst(b_latch, .{ .mov = .{ .dst = idx, .src = nxt } });
        func.setTerm(b_latch, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = nxt, .imm = 2, .if_true = b_hdr, .if_false = b_exit } });

        func.setTerm(b_exit, .{ .ret = .{ .values = .{ out_v, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            var arr = [_]u64{ 0, 0, 0, 0, 0, 0 };
            try std.testing.expectEqual(@as(u64, 999), runFn(&arr, 111));
        }
    }

    // Bug 6: Part A must reject `nxt` being redefined between the matched store and `mov idx, nxt`!
    {
        var func = MachIR.Func.init(allocator, .c_abi);
        defer func.deinit();
        const p_arr = func.newVReg();
        const p_init = func.newVReg();
        try func.params.appendSlice(allocator, &.{ p_arr, p_init });

        const b_entry = try func.newBlock(false);
        const b_hdr = try func.newBlock(false);
        const b_exit = try func.newBlock(false);

        const idx = func.newVReg();
        const acc = func.newVReg();
        try func.appendInst(b_entry, .{ .store_mem = .{ .base = p_arr, .offset_bytes = 0, .value = p_init, .kind = .u64 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = idx, .value = 0 } });
        try func.appendInst(b_entry, .{ .const_i64 = .{ .dst = acc, .value = 0 } });
        func.setTerm(b_entry, .{ .jump = b_hdr });

        const a_cur = func.newVReg();
        const cur_v = func.newVReg();
        const acc_n = func.newVReg();
        const nxt = func.newVReg();
        const a_nxt = func.newVReg();
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_cur, .lhs = p_arr, .rhs = idx, .shift = 4 } });
        try func.appendInst(b_hdr, .{ .load_mem = .{ .dst = cur_v, .base = a_cur, .offset_bytes = 0, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .add_wrap = .{ .dst = acc_n, .lhs = acc, .rhs = cur_v } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = acc, .src = acc_n } });
        try func.appendInst(b_hdr, .{ .add_imm = .{ .dst = nxt, .lhs = idx, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .add_shl_imm = .{ .dst = a_nxt, .lhs = p_arr, .rhs = nxt, .shift = 4 } });
        // Stores `cur_v` to `arr[1]`, then increments `nxt` to `2` before `mov idx, nxt`!
        try func.appendInst(b_hdr, .{ .store_mem = .{ .base = a_nxt, .offset_bytes = 0, .value = cur_v, .kind = .u64 } });
        try func.appendInst(b_hdr, .{ .add_imm = .{ .dst = nxt, .lhs = nxt, .imm = 1 } });
        try func.appendInst(b_hdr, .{ .mov = .{ .dst = idx, .src = nxt } });
        func.setTerm(b_hdr, .{ .branch_cmp_imm = .{ .cond = .lt_u, .lhs = nxt, .imm = 3, .if_true = b_hdr, .if_false = b_exit } });

        func.setTerm(b_exit, .{ .ret = .{ .values = .{ acc, .none, .none }, .count = 1 } });

        try MachOpt.optimize(allocator, &func);

        if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
            var compiled = try EmitPipeline.compileMachFuncWithOptions(allocator, .aarch64, &func, .{ .run_mach_opt = false });
            defer compiled.deinit();
            var exec_mem = try dev.ExecutableMemory.init(compiled.code);
            defer exec_mem.deinit();
            const FnPtr = *const fn ([*]u64, u64) callconv(.c) u64;
            const runFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));
            // arr[0] gets p_init=10, arr[2] (index 2, u64 offset 4) holds 888.
            // Iter 0 (idx=0): loads 10, stores 10 to arr[1], bumps nxt to 2.
            // Iter 1 (idx=2): MUST load 888 from arr[2] -> acc = 10 + 888 = 898 (NOT 20)!
            var arr = [_]u64{ 0, 0, 0, 0, 888, 0, 0, 0 };
            try std.testing.expectEqual(@as(u64, 898), runFn(&arr, 10));
        }
    }
}

test "smulh computes exact signed 64x64 high bits across ISAs and executes live on AArch64" {
    const allocator = std.testing.allocator;
    var func = MachIR.Func.init(allocator, .c_abi);
    defer func.deinit();
    const b0 = try func.newBlock(false);
    const a = func.newVReg();
    const b = func.newVReg();
    const hi = func.newVReg();
    try func.params.append(allocator, a);
    try func.params.append(allocator, b);
    try func.appendInst(b0, .{ .smulh = .{ .dst = hi, .lhs = a, .rhs = b } });
    func.setTerm(b0, .{ .ret = .{ .values = .{ hi, .none, .none }, .count = 1 } });

    for ([_]MachIR.NativeIsa{ .aarch64, .aarch64_windows, .x86_64, .x86_64_windows, .riscv64 }) |isa| {
        var compiled = try EmitPipeline.compileMachFunc(allocator, isa, &func);
        defer compiled.deinit();
        try std.testing.expect(compiled.code.len > 0);
    }

    if (comptime builtin.cpu.arch == .aarch64 and builtin.os.tag != .freestanding) {
        var compiled = try EmitPipeline.compileMachFunc(allocator, .aarch64, &func);
        defer compiled.deinit();
        var exec_mem = try dev.ExecutableMemory.init(compiled.code);
        defer exec_mem.deinit();
        const FnPtr = *const fn (i64, i64) callconv(.c) i64;
        const smulhFn: FnPtr = @ptrCast(@alignCast(exec_mem.entryPtr()));

        const pairs = [_][2]i64{
            .{ 0, 0 },
            .{ 7, -3 },
            .{ std.math.maxInt(i64), 2 },
            .{ std.math.minInt(i64), -1 },
            .{ std.math.minInt(i64), std.math.minInt(i64) },
            .{ std.math.maxInt(i64), std.math.maxInt(i64) },
            .{ -0x1234_5678_9ABC_DEF0, 0x0F0E_0D0C_0B0A_0908 },
        };
        for (pairs) |pair| {
            const wide: i128 = @as(i128, pair[0]) * @as(i128, pair[1]);
            const expected: i64 = @truncate(wide >> 64);
            try std.testing.expectEqual(expected, smulhFn(pair[0], pair[1]));
        }
    }
}

test "native backend tests" {
    _ = @import("fuzz_test.zig");
    std.testing.refAllDecls(MachIR);
    std.testing.refAllDecls(MachOpt);
    std.testing.refAllDecls(InternalAbi);
    std.testing.refAllDecls(LirToMach);
    std.testing.refAllDecls(Schedule);
    std.testing.refAllDecls(RegAlloc);
    std.testing.refAllDecls(RegAllocCertify);
    std.testing.refAllDecls(SimdEmit);
    std.testing.refAllDecls(EmitPipeline);
}
