//! WebAssembly backend surface for statement-only LIR.
//!
//! The active wasm code generator consumes strongest-form LIR directly.
//! Ownership boundary:
//! - wasm may lower explicit LIR RC statements
//! - builtin/runtime helpers may perform primitive-internal RC
//! - ordinary wasm lowering is forbidden from inventing ownership policy

pub const WasmModule = @import("WasmModule.zig");
pub const WasmIR = @import("WasmIR.zig");
pub const WasmCertify = @import("WasmCertify.zig");
pub const WasmSroa = @import("WasmSroa.zig");
pub const WasmOpt = @import("WasmOpt.zig");
pub const WasmLoopOpt = @import("WasmLoopOpt.zig");
pub const WasmEmit = @import("WasmEmit.zig");
pub const WasmControlFlow = @import("WasmControlFlow.zig");
pub const WasmCodeGen = @import("WasmCodeGen.zig");
pub const WasmLayout = @import("WasmLayout.zig");
pub const WasmLinking = @import("WasmLinking.zig");
pub const Storage = @import("Storage.zig");
pub const CodeBuilder = @import("CodeBuilder.zig");
pub const BodyArtifact = @import("BodyArtifact.zig");
pub const BuiltinSignatures = @import("builtin_signatures.zig");
pub const BoxyRuntimeSignatures = @import("boxy_runtime_signatures.zig");
pub const StackSupport = @import("StackSupport.zig");
pub const StackRoom = @import("StackRoom.zig");
pub const WasmUnitImage = @import("WasmUnitImage.zig");
pub const UnitCompile = @import("UnitCompile.zig");
pub const ObjectImage = @import("ObjectImage.zig");

test "WasmIR round-trip preserves relocations, compact_signed deferreds, and bytecode" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    var cb = CodeBuilder.init();
    cb.frame_bytes = 16;
    cb.local_count = 3;
    defer cb.deinit(alloc);

    // 1 param (i32), 2 declared locals (i32, i64).
    try WasmModule.leb128WriteU32(alloc, &cb.preamble, 2);
    try WasmModule.leb128WriteU32(alloc, &cb.preamble, 1);
    try cb.preamble.append(alloc, @backingInt(WasmModule.ValType.i32));
    try WasmModule.leb128WriteU32(alloc, &cb.preamble, 1);
    try cb.preamble.append(alloc, @backingInt(WasmModule.ValType.i64));

    // i32.const <compact_signed deferred ref=7>
    try cb.code.append(alloc, Op.i32_const);
    try cb.addDeferred(alloc, .{
        .code_pos = @intCast(cb.code.items.len),
        .ref = 7,
        .addend = 4,
        .form = .compact_signed,
    });
    // local.set 1
    try cb.code.append(alloc, Op.local_set);
    try WasmModule.leb128WriteU32(alloc, &cb.code, 1);
    // call <relocated func 5>
    try cb.code.append(alloc, Op.call);
    try cb.import_relocations.append(alloc, .{ .index = .{
        .type_id = .function_index_leb,
        .code_pos = @intCast(cb.code.items.len),
        .symbol_index = @import("index_types.zig").SymbolIndex.fromRaw(3),
    } });
    try WasmEmit.writeU32Padded5(alloc, &cb.code, 5);
    // local.get 0; end
    try cb.code.append(alloc, Op.local_get);
    try WasmModule.leb128WriteU32(alloc, &cb.code, 0);
    try cb.code.append(alloc, Op.end);

    var ir = try WasmIR.fromCodeBuilder(alloc, &cb, &.{.i32}, &.{.i32});
    defer ir.deinit();

    try WasmCertify.verify(alloc, &ir, null);
    try std.testing.expectEqual(@as(usize, 5), ir.insts.items.len);
    try std.testing.expectEqual(@as(u32, 7), ir.insts.items[0].i32_const.deferred.?.ref);
    try std.testing.expectEqual(CodeBuilder.Deferred.Form.compact_signed, ir.insts.items[0].i32_const.deferred.?.form);

    var out = CodeBuilder.init();
    defer out.deinit(alloc);
    try WasmEmit.emitToCodeBuilder(alloc, &ir, &out);

    try std.testing.expectEqualSlices(u8, cb.preamble.items, out.preamble.items);
    try std.testing.expectEqualSlices(u8, cb.code.items, out.code.items);
    try std.testing.expectEqual(cb.import_relocations.items.len, out.import_relocations.items.len);
    try std.testing.expectEqual(cb.deferred.items.len, out.deferred.items.len);
    try std.testing.expectEqual(cb.deferred.items[0].code_pos, out.deferred.items[0].code_pos);
    try std.testing.expectEqual(cb.frame_bytes, out.frame_bytes);
}

test "WasmCertify rejects stack underflow, type mismatch, and bad branch depth" {
    const std = @import("std");
    const alloc = std.testing.allocator;

    // Type mismatch: returns i64 when result type is i32.
    var bad_ret = try WasmIR.Func.init(alloc, &.{}, &.{.i32});
    defer bad_ret.deinit();
    try bad_ret.append(.{ .i64_const = 42 });
    try bad_ret.append(.end);
    try std.testing.expectError(error.StackTypeMismatch, WasmCertify.verify(alloc, &bad_ret, null));

    // Invalid branch depth: br 2 inside single function frame.
    var bad_br = try WasmIR.Func.init(alloc, &.{}, &.{});
    defer bad_br.deinit();
    try bad_br.append(.{ .br = 2 });
    try bad_br.append(.end);
    try std.testing.expectError(error.InvalidBranchDepth, WasmCertify.verify(alloc, &bad_br, null));

    // Local out of bounds.
    var bad_loc = try WasmIR.Func.init(alloc, &.{.i32}, &.{.i32});
    defer bad_loc.deinit();
    try bad_loc.append(.{ .local_get = 5 });
    try bad_loc.append(.end);
    try std.testing.expectError(error.LocalOutOfBounds, WasmCertify.verify(alloc, &bad_loc, null));
}

test "WasmOpt folds bool compare masks, power-of-2, i32.rotr, select diamonds, and dead locals" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 1. Rotate recognition + const prop + dead local removal (Z3 W4, W5).
    var rot_fn = try WasmIR.Func.init(alloc, &.{.i32}, &.{.i32});
    defer rot_fn.deinit();
    const t_shift1 = try rot_fn.newLocal(.i32);
    const t_shift2 = try rot_fn.newLocal(.i32);
    const t_lo = try rot_fn.newLocal(.i32);
    const t_hi = try rot_fn.newLocal(.i32);
    try rot_fn.append(.{ .i32_const = .{ .value = 7 } });
    try rot_fn.append(.{ .local_set = t_shift1 });
    try rot_fn.append(.{ .local_get = 0 });
    try rot_fn.append(.{ .local_get = t_shift1 });
    try rot_fn.append(.{ .simple = Op.i32_shr_u });
    try rot_fn.append(.{ .local_set = t_lo });
    try rot_fn.append(.{ .i32_const = .{ .value = 25 } });
    try rot_fn.append(.{ .local_set = t_shift2 });
    try rot_fn.append(.{ .local_get = 0 });
    try rot_fn.append(.{ .local_get = t_shift2 });
    try rot_fn.append(.{ .simple = Op.i32_shl });
    try rot_fn.append(.{ .local_set = t_hi });
    try rot_fn.append(.{ .local_get = t_lo });
    try rot_fn.append(.{ .local_get = t_hi });
    try rot_fn.append(.{ .simple = Op.i32_or });
    try rot_fn.append(.end);

    try WasmCertify.verify(alloc, &rot_fn, null);
    try WasmOpt.optimize(alloc, &rot_fn);
    try WasmCertify.verify(alloc, &rot_fn, null);

    // Must collapse to: local.get 0; i32.const 7; i32.rotr; end (0 declared locals!).
    try std.testing.expectEqual(@as(usize, 1), rot_fn.local_types.items.len);
    try std.testing.expectEqual(@as(usize, 4), rot_fn.insts.items.len);
    try std.testing.expectEqual(Op.i32_rotr, rot_fn.insts.items[2].simple);
    try std.testing.expectEqual(@as(i32, 7), rot_fn.insts.items[1].i32_const.value);

    // 2. Bool compare mask + eqz inversion + pure diamond to select (Z3 W2, W8).
    var sel_fn = try WasmIR.Func.init(alloc, &.{ .i32, .i32 }, &.{.i32});
    defer sel_fn.deinit();
    const res = try sel_fn.newLocal(.i32);
    try sel_fn.append(.{ .local_get = 0 });
    try sel_fn.append(.{ .local_get = 1 });
    try sel_fn.append(.{ .simple = Op.i32_lt_s });
    try sel_fn.append(.{ .i32_const = .{ .value = 255 } });
    try sel_fn.append(.{ .simple = Op.i32_and });
    try sel_fn.append(.{ .i32_const = .{ .value = 1 } });
    try sel_fn.append(.{ .simple = Op.i32_eq });
    try sel_fn.append(.{ .if_then = .void });
    try sel_fn.append(.{ .local_get = 0 });
    try sel_fn.append(.{ .local_set = res });
    try sel_fn.append(.else_branch);
    try sel_fn.append(.{ .local_get = 1 });
    try sel_fn.append(.{ .local_set = res });
    try sel_fn.append(.end);
    try sel_fn.append(.{ .local_get = res });
    try sel_fn.append(.end);

    try WasmCertify.verify(alloc, &sel_fn, null);
    try WasmOpt.optimize(alloc, &sel_fn);
    try WasmCertify.verify(alloc, &sel_fn, null);

    var saw_select = false;
    for (sel_fn.insts.items) |inst| {
        if (inst == .select) saw_select = true;
        try std.testing.expect(inst != .if_then);
    }
    try std.testing.expect(saw_select);
}

test "WasmSroa promotes shadow-stack RocList slots with i64.load32_u and removes unused frame" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // Function: (bytes: i32, len: i32) -> i64
    // Allocates 16B stack frame, stores (bytes, len) at [fp+4], [fp+8],
    // copies [fp+4..12] -> [fp+12..16]? No, stores [fp+0]=bytes, [fp+4]=len,
    // reads len via `i64.load32_u offset=4`, and returns it.
    var f = try WasmIR.Func.init(alloc, &.{ .i32, .i32 }, &.{.i64});
    defer f.deinit();
    f.frame_bytes = 16;
    const fp = try f.newLocal(.i32);
    const p = try f.newLocal(.i32);
    const res = try f.newLocal(.i64);

    // Prologue
    try f.append(.{ .global_get = .{ .global_idx = 0 } });
    try f.append(.{ .i32_const = .{ .value = 16 } });
    try f.append(.{ .simple = Op.i32_sub });
    try f.append(.{ .local_tee = fp });
    try f.append(.{ .global_set = .{ .global_idx = 0 } });

    // p = fp + 4
    try f.append(.{ .local_get = fp });
    try f.append(.{ .i32_const = .{ .value = 4 } });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .local_set = p });

    // [p + 0] = param0; [p + 4] = param1
    try f.append(.{ .local_get = p });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .mem_store = .{ .opcode = Op.i32_store, .align_log2 = 2, .offset = 0 } });
    try f.append(.{ .local_get = p });
    try f.append(.{ .local_get = 1 });
    try f.append(.{ .mem_store = .{ .opcode = Op.i32_store, .align_log2 = 2, .offset = 4 } });

    // res = i64.load32_u(p + 4)
    try f.append(.{ .local_get = p });
    try f.append(.{ .mem_load = .{ .opcode = Op.i64_load32_u, .align_log2 = 2, .offset = 4 } });
    try f.append(.{ .local_set = res });

    // Epilogue
    try f.append(.{ .local_get = fp });
    try f.append(.{ .i32_const = .{ .value = 16 } });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .global_set = .{ .global_idx = 0 } });
    try f.append(.{ .local_get = res });
    try f.append(.end);

    const dummy_resolver: WasmCertify.SigResolver = .{
        .ctx = undefined,
        .funcSigFn = struct {
            fn f_(_: *const anyopaque, _: WasmIR.CallOp) ?WasmCertify.FuncSig {
                return null;
            }
        }.f_,
        .typeSigFn = struct {
            fn t_(_: *const anyopaque, _: u32) ?WasmCertify.FuncSig {
                return null;
            }
        }.t_,
        .globalTypeFn = struct {
            fn g_(_: *const anyopaque, _: WasmIR.GlobalOp) ?WasmModule.ValType {
                return .i32;
            }
        }.g_,
    };

    try WasmCertify.verify(alloc, &f, dummy_resolver);
    try WasmOpt.optimizeWithResolver(alloc, &f, dummy_resolver);
    try WasmCertify.verify(alloc, &f, dummy_resolver);

    // Shadow-stack frame must be completely eliminated!
    try std.testing.expectEqual(@as(u32, 0), f.frame_bytes);
    for (f.insts.items) |inst| {
        try std.testing.expect(inst != .mem_load);
        try std.testing.expect(inst != .mem_store);
        try std.testing.expect(inst != .global_get);
        try std.testing.expect(inst != .global_set);
    }
}

test "WasmSroa exact FrameSlot isolation keeps non-escaping slot promoted across call(fp+0)" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    var f = try WasmIR.Func.init(alloc, &.{.i32}, &.{.i32});
    defer f.deinit();
    f.frame_bytes = 32;
    const slots = [_]WasmIR.FrameSlot{
        .{ .start = 0, .size = 16 },
        .{ .start = 16, .size = 16 },
    };
    f.frame_slots = &slots;
    const fp = try f.newLocal(.i32);
    const out = try f.newLocal(.i32);

    // Prologue
    try f.append(.{ .global_get = .{ .global_idx = 0 } });
    try f.append(.{ .i32_const = .{ .value = 32 } });
    try f.append(.{ .simple = Op.i32_sub });
    try f.append(.{ .local_tee = fp });
    try f.append(.{ .global_set = .{ .global_idx = 0 } });

    // Store slot 1 ([fp + 16] = param0), then pass slot 0 (fp + 0) to call $0(i32) -> void
    try f.append(.{ .local_get = fp });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .mem_store = .{ .opcode = Op.i32_store, .align_log2 = 2, .offset = 16 } });
    try f.append(.{ .local_get = fp });
    try f.append(.{ .call = .{ .func_idx = 0 } });
    // Read slot 1 ([fp + 16])—must NOT be flushed/reloaded around call(fp + 0)!
    try f.append(.{ .local_get = fp });
    try f.append(.{ .mem_load = .{ .opcode = Op.i32_load, .align_log2 = 2, .offset = 16 } });
    try f.append(.{ .local_set = out });

    // Epilogue
    try f.append(.{ .local_get = fp });
    try f.append(.{ .i32_const = .{ .value = 32 } });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .global_set = .{ .global_idx = 0 } });
    try f.append(.{ .local_get = out });
    try f.append(.end);

    const resolver: WasmCertify.SigResolver = .{
        .ctx = undefined,
        .funcSigFn = struct {
            const p: []const WasmModule.ValType = &.{.i32};
            fn f_(_: *const anyopaque, _: WasmIR.CallOp) ?WasmCertify.FuncSig {
                return .{ .params = p, .results = &.{} };
            }
        }.f_,
        .typeSigFn = struct {
            fn t_(_: *const anyopaque, _: u32) ?WasmCertify.FuncSig {
                return null;
            }
        }.t_,
        .globalTypeFn = struct {
            fn g_(_: *const anyopaque, _: WasmIR.GlobalOp) ?WasmModule.ValType {
                return .i32;
            }
        }.g_,
    };

    try WasmCertify.verify(alloc, &f, resolver);
    try WasmOpt.optimizeWithResolver(alloc, &f, resolver);
    try WasmCertify.verify(alloc, &f, resolver);

    // Slot 1 must be promoted with ZERO mem_load or mem_store instructions remaining.
    for (f.insts.items) |inst| {
        try std.testing.expect(inst != .mem_load);
        try std.testing.expect(inst != .mem_store);
    }
}

test "WasmOpt backward liveness eliminates dead loop-reused local writes while preserving live backedge writes" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    var f = try WasmIR.Func.init(alloc, &.{.i32}, &.{.i32});
    defer f.deinit();
    const dead_tmp = try f.newLocal(.i32);
    const live_acc = try f.newLocal(.i32);

    // loop:
    //   dead_tmp = param0 + 1;
    //   live_acc = live_acc + dead_tmp;
    //   dead_tmp = 99;  // DEAD: overwritten at top of next iter and never read after loop!
    //   param0 = param0 - 1;
    //   br_if 0 (param0 != 0)
    // end
    // return live_acc
    try f.append(.{ .loop = .void });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .i32_const = .{ .value = 1 } });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .local_set = dead_tmp });
    try f.append(.{ .local_get = live_acc });
    try f.append(.{ .local_get = dead_tmp });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .local_set = live_acc });
    try f.append(.{ .i32_const = .{ .value = 99 } });
    try f.append(.{ .local_set = dead_tmp });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .i32_const = .{ .value = 1 } });
    try f.append(.{ .simple = Op.i32_sub });
    try f.append(.{ .local_tee = 0 });
    try f.append(.{ .br_if = 0 });
    try f.append(.end);
    try f.append(.{ .local_get = live_acc });
    try f.append(.end);

    try WasmCertify.verify(alloc, &f, null);
    try WasmOpt.optimize(alloc, &f);
    try WasmCertify.verify(alloc, &f, null);

    // The dead `i32.const 99` must have been eliminated completely, while `live_acc` write survives.
    for (f.insts.items) |inst| {
        if (inst == .i32_const) {
            try std.testing.expect(inst.i32_const.value != 99);
        }
    }
}

test "WasmOpt folds nested zero-flag join block diamonds into branchless select" {
    const std = @import("std");
    const alloc = std.testing.allocator;

    var f = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i32 }, &.{.i32});
    defer f.deinit();
    const dst = try f.newLocal(.i32);

    // block $b {
    //   if (p0) { dst = 1; br $b }
    //   else {
    //     if (p1) { dst = 0; br $b }
    //     else { dst = p2; br $b }
    //     unreachable
    //   }
    //   unreachable
    // }
    // return dst
    try f.append(.{ .block = .void });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .if_then = .void });
    try f.append(.{ .i32_const = .{ .value = 1 } });
    try f.append(.{ .local_set = dst });
    try f.append(.{ .br = 1 });
    try f.append(.else_branch);
    try f.append(.{ .local_get = 1 });
    try f.append(.{ .if_then = .void });
    try f.append(.{ .i32_const = .{ .value = 0 } });
    try f.append(.{ .local_set = dst });
    try f.append(.{ .br = 2 });
    try f.append(.else_branch);
    try f.append(.{ .local_get = 2 });
    try f.append(.{ .local_set = dst });
    try f.append(.{ .br = 2 });
    try f.append(.end);
    try f.append(.unreachable_op);
    try f.append(.end);
    try f.append(.unreachable_op);
    try f.append(.end);
    try f.append(.{ .local_get = dst });
    try f.append(.end);

    try WasmCertify.verify(alloc, &f, null);
    try WasmOpt.optimize(alloc, &f);
    try WasmCertify.verify(alloc, &f, null);

    var select_count: usize = 0;
    for (f.insts.items) |inst| {
        try std.testing.expect(inst != .if_then);
        try std.testing.expect(inst != .block);
        try std.testing.expect(inst != .br);
        if (inst == .select) select_count += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), select_count);
}

test "WasmOpt folds block-join diamonds without trailing unreachable_op (exact WasmCodeGen shape)" {
    const std = @import("std");
    const alloc = std.testing.allocator;

    var f = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i32 }, &.{.i32});
    defer f.deinit();
    const dst = try f.newLocal(.i32);

    // Exact bytecode emitted by WasmCodeGen/WasmControlFlow: NO `.unreachable_op` after `end`.
    try f.append(.{ .block = .void });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .if_then = .void });
    try f.append(.{ .local_get = 1 });
    try f.append(.{ .local_set = dst });
    try f.append(.{ .br = 1 });
    try f.append(.else_branch);
    try f.append(.{ .local_get = 2 });
    try f.append(.{ .local_set = dst });
    try f.append(.{ .br = 1 });
    try f.append(.end);
    try f.append(.end);
    try f.append(.{ .local_get = dst });
    try f.append(.end);

    try WasmCertify.verify(alloc, &f, null);
    try WasmOpt.optimize(alloc, &f);
    try WasmCertify.verify(alloc, &f, null);

    var saw_select = false;
    for (f.insts.items) |inst| {
        try std.testing.expect(inst != .if_then);
        try std.testing.expect(inst != .block);
        if (inst == .select) saw_select = true;
    }
    try std.testing.expect(saw_select);
}

test "WasmLoopOpt transforms Shape A strided i32.store8 and Shape B checked u64 sum with WasmCertify" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // Shape A: (base: i32, len32: i32, idx: i64, limit: i64, step: i64) -> void
    var fa = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i64, .i64, .i64 }, &.{});
    defer fa.deinit();
    const len64 = try fa.newLocal(.i64);
    const tmp_i32 = try fa.newLocal(.i32);
    const next_idx = try fa.newLocal(.i64);

    try fa.append(.{ .loop = .void });
    try fa.append(.{ .local_get = 3 }); // limit
    try fa.append(.{ .local_get = 2 }); // idx
    try fa.append(.{ .simple = Op.i64_ge_u });
    try fa.append(.{ .if_then = .void });
    try fa.append(.{ .local_get = 1 }); // len32
    try fa.append(.{ .simple = Op.i64_extend_i32_u });
    try fa.append(.{ .local_set = len64 });
    try fa.append(.{ .local_get = len64 });
    try fa.append(.{ .local_get = 2 }); // idx
    try fa.append(.{ .simple = Op.i64_gt_u });
    try fa.append(.{ .if_then = .void });
    try fa.append(.{ .local_get = 2 });
    try fa.append(.{ .simple = Op.i32_wrap_i64 });
    try fa.append(.{ .local_set = tmp_i32 });
    try fa.append(.{ .local_get = tmp_i32 });
    try fa.append(.{ .local_get = 0 }); // base
    try fa.append(.{ .simple = Op.i32_add });
    try fa.append(.{ .i32_const = .{ .value = 0 } });
    try fa.append(.{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });
    try fa.append(.{ .local_get = 2 });
    try fa.append(.{ .local_get = 4 }); // step
    try fa.append(.{ .local_get = 2 });
    try fa.append(.{ .simple = Op.i64_add });
    try fa.append(.{ .local_tee = next_idx });
    try fa.append(.{ .simple = Op.i64_gt_u });
    try fa.append(.{ .if_then = .void });
    try fa.append(.unreachable_op);
    try fa.append(.end);
    try fa.append(.{ .local_get = next_idx });
    try fa.append(.{ .local_set = 2 });
    try fa.append(.{ .br = 2 });
    try fa.append(.end);
    try fa.append(.end);
    try fa.append(.end);
    try fa.append(.end);

    try WasmCertify.verify(alloc, &fa, null);
    try std.testing.expect(try WasmLoopOpt.optimizeLoops(alloc, &fa, true));
    try WasmCertify.verify(alloc, &fa, null);
    var store8_count: usize = 0;
    for (fa.insts.items) |inst| {
        if (inst == .mem_store and inst.mem_store.opcode == Op.i32_store8) store8_count += 1;
    }
    // 1 original + 4 unrolled + 1 tail = 6
    try std.testing.expectEqual(@as(usize, 6), store8_count);

    // Shape B: (base: i32, idx: i64, limit: i64, sum: i64) -> i64
    var fb = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64 }, &.{.i64});
    defer fb.deinit();
    const b_tmp = try fb.newLocal(.i32);
    const b_elem = try fb.newLocal(.i64);
    const b_next = try fb.newLocal(.i64);

    try fb.append(.{ .loop = .void });
    try fb.append(.{ .local_get = 1 }); // idx
    try fb.append(.{ .local_get = 2 }); // limit
    try fb.append(.{ .simple = Op.i64_lt_u });
    try fb.append(.{ .if_then = .void });
    try fb.append(.{ .local_get = 1 });
    try fb.append(.{ .simple = Op.i32_wrap_i64 });
    try fb.append(.{ .local_set = b_tmp });
    try fb.append(.{ .local_get = b_tmp });
    try fb.append(.{ .i32_const = .{ .value = 3 } });
    try fb.append(.{ .simple = Op.i32_shl });
    try fb.append(.{ .local_get = 0 }); // base
    try fb.append(.{ .simple = Op.i32_add });
    try fb.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try fb.append(.{ .local_set = b_elem });
    try fb.append(.{ .local_get = 3 }); // sum
    try fb.append(.{ .local_get = 3 });
    try fb.append(.{ .local_get = b_elem });
    try fb.append(.{ .simple = Op.i64_add });
    try fb.append(.{ .local_tee = b_next });
    try fb.append(.{ .simple = Op.i64_gt_u });
    try fb.append(.{ .if_then = .void });
    try fb.append(.unreachable_op);
    try fb.append(.end);
    try fb.append(.{ .local_get = b_next });
    try fb.append(.{ .local_set = 3 });
    try fb.append(.{ .local_get = 1 });
    try fb.append(.{ .i64_const = 1 });
    try fb.append(.{ .simple = Op.i64_add });
    try fb.append(.{ .local_set = 1 });
    try fb.append(.{ .br = 1 });
    try fb.append(.end);
    try fb.append(.end);
    try fb.append(.{ .local_get = 3 });
    try fb.append(.end);

    try WasmCertify.verify(alloc, &fb, null);
    try std.testing.expect(try WasmLoopOpt.optimizeLoops(alloc, &fb, true));
    try WasmCertify.verify(alloc, &fb, null);
    var load24_seen = false;
    for (fb.insts.items) |inst| {
        if (inst == .mem_load and inst.mem_load.opcode == Op.i64_load and inst.mem_load.offset == 24) {
            load24_seen = true;
        }
    }
    try std.testing.expect(load24_seen);

    // Shape C (Z3 W20): (base: i32, len32: i32, idx: i64, limit: i64) -> void
    var fc = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i64, .i64 }, &.{});
    defer fc.deinit();
    const c_next_len = try fc.newLocal(.i32);
    const c_next_idx = try fc.newLocal(.i64);
    try fc.append(.{ .loop = .void });
    try fc.append(.{ .local_get = 3 }); // limit
    try fc.append(.{ .local_get = 2 }); // idx
    try fc.append(.{ .simple = Op.i64_gt_u });
    try fc.append(.{ .if_then = .void });
    try fc.append(.{ .local_get = 0 }); // base
    try fc.append(.{ .local_get = 1 }); // len32
    try fc.append(.{ .simple = Op.i32_add });
    try fc.append(.{ .i32_const = .{ .value = 1 } });
    try fc.append(.{ .mem_store = .{ .opcode = Op.i32_store8, .align_log2 = 0, .offset = 0 } });
    try fc.append(.{ .local_get = 1 });
    try fc.append(.{ .i32_const = .{ .value = 1 } });
    try fc.append(.{ .simple = Op.i32_add });
    try fc.append(.{ .local_set = c_next_len });
    try fc.append(.{ .local_get = 2 });
    try fc.append(.{ .i64_const = 1 });
    try fc.append(.{ .simple = Op.i64_add });
    try fc.append(.{ .local_tee = c_next_idx });
    try fc.append(.{ .local_get = 2 });
    try fc.append(.{ .simple = Op.i64_lt_u });
    try fc.append(.{ .if_then = .void });
    try fc.append(.unreachable_op);
    try fc.append(.end);
    try fc.append(.{ .local_get = c_next_len });
    try fc.append(.{ .local_set = 1 });
    try fc.append(.{ .local_get = c_next_idx });
    try fc.append(.{ .local_set = 2 });
    try fc.append(.{ .br = 1 });
    try fc.append(.end);
    try fc.append(.end);
    try fc.append(.end);

    try WasmCertify.verify(alloc, &fc, null);
    try std.testing.expect(try WasmLoopOpt.optimizeLoops(alloc, &fc, true));
    try WasmCertify.verify(alloc, &fc, null);
    var mem_fill_seen = false;
    for (fc.insts.items) |inst| {
        if (inst == .prefixed and inst.prefixed.prefix == Op.misc_prefix and inst.prefixed.sub_opcode == Op.memory_fill) {
            mem_fill_seen = true;
        }
    }
    try std.testing.expect(mem_fill_seen);

    // Shape D (Z3 W21): (base: i32, len64: i64, idx: i64, limit: i64, cnt: i64) -> i64
    var fd = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer fd.deinit();
    const d_tmp = try fd.newLocal(.i32);
    const d_elem = try fd.newLocal(.i32);
    const d_next_cnt = try fd.newLocal(.i64);
    try fd.append(.{ .loop = .void });
    try fd.append(.{ .local_get = 3 }); // limit
    try fd.append(.{ .local_get = 2 }); // idx
    try fd.append(.{ .simple = Op.i64_ge_u });
    try fd.append(.{ .if_then = .void });
    try fd.append(.{ .block = .void });
    try fd.append(.{ .local_get = 1 }); // len64
    try fd.append(.{ .local_get = 2 }); // idx
    try fd.append(.{ .simple = Op.i64_gt_u });
    try fd.append(.{ .if_then = .void });
    try fd.append(.{ .local_get = 2 });
    try fd.append(.{ .simple = Op.i32_wrap_i64 });
    try fd.append(.{ .local_set = d_tmp });
    try fd.append(.{ .local_get = d_tmp });
    try fd.append(.{ .local_get = 0 }); // base
    try fd.append(.{ .simple = Op.i32_add });
    try fd.append(.{ .mem_load = .{ .opcode = Op.i32_load8_u, .align_log2 = 0, .offset = 0 } });
    try fd.append(.{ .local_set = d_elem });
    try fd.append(.{ .br = 1 });
    try fd.append(.else_branch);
    try fd.append(.{ .i32_const = .{ .value = 0 } });
    try fd.append(.{ .local_set = d_elem });
    try fd.append(.{ .br = 1 });
    try fd.append(.end);
    try fd.append(.unreachable_op);
    try fd.append(.end);
    try fd.append(.{ .local_get = d_elem });
    try fd.append(.{ .i32_const = .{ .value = 1 } });
    try fd.append(.{ .simple = Op.i32_eq });
    try fd.append(.{ .if_then = .void });
    try fd.append(.{ .local_get = 4 }); // cnt
    try fd.append(.{ .i64_const = 1 });
    try fd.append(.{ .simple = Op.i64_add });
    try fd.append(.{ .local_tee = d_next_cnt });
    try fd.append(.{ .local_get = 4 });
    try fd.append(.{ .simple = Op.i64_lt_u });
    try fd.append(.{ .if_then = .void });
    try fd.append(.unreachable_op);
    try fd.append(.end);
    try fd.append(.{ .local_get = d_next_cnt });
    try fd.append(.{ .local_set = 4 });
    try fd.append(.{ .local_get = 2 });
    try fd.append(.{ .i64_const = 1 });
    try fd.append(.{ .simple = Op.i64_add });
    try fd.append(.{ .local_set = 2 });
    try fd.append(.{ .br = 2 });
    try fd.append(.else_branch);
    try fd.append(.{ .local_get = 2 });
    try fd.append(.{ .i64_const = 1 });
    try fd.append(.{ .simple = Op.i64_add });
    try fd.append(.{ .local_set = 2 });
    try fd.append(.{ .br = 2 });
    try fd.append(.end);
    try fd.append(.unreachable_op);
    try fd.append(.end);
    try fd.append(.end);
    try fd.append(.{ .local_get = 4 });
    try fd.append(.end);

    try WasmCertify.verify(alloc, &fd, null);
    try std.testing.expect(try WasmLoopOpt.optimizeLoops(alloc, &fd, true));
    try WasmCertify.verify(alloc, &fd, null);
    var load_off3_seen = false;
    for (fd.insts.items) |inst| {
        if (inst == .mem_load and inst.mem_load.opcode == Op.i32_load8_u and inst.mem_load.offset == 3) {
            load_off3_seen = true;
        }
    }
    try std.testing.expect(load_off3_seen);

    // Shape E (Z3 W25): (src_base: i32, dst_base: i32, src_off: i64, idx: i64, limit: i64) -> void
    var fe = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i64, .i64, .i64 }, &.{});
    defer fe.deinit();
    const e_src_idx = try fe.newLocal(.i64);
    const e_t1 = try fe.newLocal(.i32);
    const e_t2 = try fe.newLocal(.i32);
    const e_val = try fe.newLocal(.i64);
    try fe.append(.{ .loop = .void });
    try fe.append(.{ .local_get = 3 }); // idx
    try fe.append(.{ .local_get = 4 }); // limit
    try fe.append(.{ .simple = Op.i64_lt_u });
    try fe.append(.{ .if_then = .void });
    try fe.append(.{ .local_get = 2 }); // src_off
    try fe.append(.{ .local_get = 3 }); // idx
    try fe.append(.{ .simple = Op.i64_add });
    try fe.append(.{ .local_set = e_src_idx });
    try fe.append(.{ .local_get = e_src_idx });
    try fe.append(.{ .simple = Op.i32_wrap_i64 });
    try fe.append(.{ .local_set = e_t1 });
    try fe.append(.{ .local_get = e_t1 });
    try fe.append(.{ .i32_const = .{ .value = 3 } });
    try fe.append(.{ .simple = Op.i32_shl });
    try fe.append(.{ .local_get = 0 }); // src_base
    try fe.append(.{ .simple = Op.i32_add });
    try fe.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try fe.append(.{ .local_set = e_val });
    try fe.append(.{ .local_get = 3 }); // idx
    try fe.append(.{ .simple = Op.i32_wrap_i64 });
    try fe.append(.{ .local_set = e_t2 });
    try fe.append(.{ .local_get = e_t2 });
    try fe.append(.{ .i32_const = .{ .value = 3 } });
    try fe.append(.{ .simple = Op.i32_shl });
    try fe.append(.{ .local_get = 1 }); // dst_base
    try fe.append(.{ .simple = Op.i32_add });
    try fe.append(.{ .local_get = e_val });
    try fe.append(.{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });
    try fe.append(.{ .local_get = 3 });
    try fe.append(.{ .i64_const = 1 });
    try fe.append(.{ .simple = Op.i64_add });
    try fe.append(.{ .local_set = 3 });
    try fe.append(.{ .br = 1 });
    try fe.append(.end);
    try fe.append(.end);
    try fe.append(.end);

    try WasmCertify.verify(alloc, &fe, null);
    try std.testing.expect(try WasmLoopOpt.optimizeLoops(alloc, &fe, true));
    try WasmCertify.verify(alloc, &fe, null);
    var mem_copy_seen = false;
    for (fe.insts.items) |inst| {
        if (inst == .prefixed and inst.prefixed.prefix == Op.misc_prefix and inst.prefixed.sub_opcode == Op.memory_copy) {
            mem_copy_seen = true;
        }
    }
    try std.testing.expect(mem_copy_seen);
}

test "WasmOpt unwraps trivial blocks, hoists drop past mem_load+local.set, and folds bool eqz-eqz" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 1. Trivial nested blocks + bool select + double eqz -> straight-line without blocks or eqz.
    var f = try WasmIR.Func.init(alloc, &.{ .i32, .i32 }, &.{.i32});
    defer f.deinit();
    const b = try f.newLocal(.i32);

    try f.append(.{ .block = .void });
    try f.append(.{ .block = .void });
    try f.append(.{ .i32_const = .{ .value = 1 } });
    try f.append(.{ .i32_const = .{ .value = 0 } });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .local_get = 1 });
    try f.append(.{ .simple = Op.i32_lt_u });
    try f.append(.select);
    try f.append(.{ .local_set = b });
    try f.append(.{ .br = 0 });
    try f.append(.end);
    try f.append(.end);
    try f.append(.{ .local_get = b });
    try f.append(.{ .simple = Op.i32_eqz });
    try f.append(.{ .simple = Op.i32_eqz });
    try f.append(.end);

    try WasmCertify.verify(alloc, &f, null);
    try WasmOpt.optimize(alloc, &f);
    try WasmCertify.verify(alloc, &f, null);

    for (f.insts.items) |inst| {
        try std.testing.expect(inst != .block);
        try std.testing.expect(inst != .br);
        if (inst == .simple) try std.testing.expect(inst.simple != Op.i32_eqz);
    }

    // 2. Dead addr + local.tee + (local.get; i64.load; local.set; drop) -> eliminates addr, tee, and drop!
    var f2 = try WasmIR.Func.init(alloc, &.{ .i32, .i32 }, &.{.i64});
    defer f2.deinit();
    const dead_addr = try f2.newLocal(.i32);
    const loaded = try f2.newLocal(.i64);

    try f2.append(.{ .local_get = 0 });
    try f2.append(.{ .i32_const = .{ .value = 160 } });
    try f2.append(.{ .simple = Op.i32_add });
    try f2.append(.{ .local_tee = dead_addr });
    try f2.append(.{ .local_get = 1 });
    try f2.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f2.append(.{ .local_set = loaded });
    try f2.append(.drop);
    try f2.append(.{ .local_get = loaded });
    try f2.append(.end);

    try WasmCertify.verify(alloc, &f2, null);
    try WasmOpt.optimize(alloc, &f2);
    try WasmCertify.verify(alloc, &f2, null);

    for (f2.insts.items) |inst| {
        try std.testing.expect(inst != .drop);
        try std.testing.expect(inst != .local_tee);
        if (inst == .i32_const) try std.testing.expect(inst.i32_const.value != 160);
    }

    // 3. Z3 W26: Indexed load diamond block -> branchless `load(select(baseA, baseB, cond) + (wrap(idx) << 3))`.
    var f3 = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i32, .i64 }, &.{.i64});
    defer f3.deinit();
    const t_a = try f3.newLocal(.i32);
    const t_b = try f3.newLocal(.i32);
    const res = try f3.newLocal(.i64);
    try f3.append(.{ .block = .void });
    try f3.append(.{ .local_get = 0 }); // cond
    try f3.append(.{ .if_then = .void });
    try f3.append(.{ .local_get = 3 }); // idx
    try f3.append(.{ .simple = Op.i32_wrap_i64 });
    try f3.append(.{ .local_set = t_a });
    try f3.append(.{ .local_get = t_a });
    try f3.append(.{ .i32_const = .{ .value = 3 } });
    try f3.append(.{ .simple = Op.i32_shl });
    try f3.append(.{ .local_get = 1 }); // baseA
    try f3.append(.{ .simple = Op.i32_add });
    try f3.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f3.append(.{ .local_set = res });
    try f3.append(.{ .br = 1 });
    try f3.append(.else_branch);
    try f3.append(.{ .local_get = 3 }); // idx
    try f3.append(.{ .simple = Op.i32_wrap_i64 });
    try f3.append(.{ .local_set = t_b });
    try f3.append(.{ .local_get = t_b });
    try f3.append(.{ .i32_const = .{ .value = 3 } });
    try f3.append(.{ .simple = Op.i32_shl });
    try f3.append(.{ .local_get = 2 }); // baseB
    try f3.append(.{ .simple = Op.i32_add });
    try f3.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f3.append(.{ .local_set = res });
    try f3.append(.{ .br = 1 });
    try f3.append(.end);
    try f3.append(.unreachable_op);
    try f3.append(.end);
    try f3.append(.{ .local_get = res });
    try f3.append(.end);

    try WasmCertify.verify(alloc, &f3, null);
    try WasmOpt.optimize(alloc, &f3);
    try WasmCertify.verify(alloc, &f3, null);
    var saw_select = false;
    var load_cnt: usize = 0;
    for (f3.insts.items) |inst| {
        try std.testing.expect(inst != .if_then);
        try std.testing.expect(inst != .block);
        if (inst == .select) saw_select = true;
        if (inst == .mem_load) load_cnt += 1;
    }
    try std.testing.expect(saw_select);
    try std.testing.expectEqual(@as(usize, 1), load_cnt);
}

test "WasmSroa splits 8-byte i64.store/i64.load across two promoted 4-byte i32 halves" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // Function: (src_ptr: i32) -> i32
    // Allocates 16B stack frame, copies 8B via `i64.store` into [fp+0],
    // reads [fp+0] and [fp+4] via `i32.load`, and returns their sum.
    var f = try WasmIR.Func.init(alloc, &.{.i32}, &.{.i32});
    defer f.deinit();
    f.frame_bytes = 16;
    const fp = try f.newLocal(.i32);
    const out = try f.newLocal(.i32);

    try f.append(.{ .global_get = .{ .global_idx = 0 } });
    try f.append(.{ .i32_const = .{ .value = 16 } });
    try f.append(.{ .simple = Op.i32_sub });
    try f.append(.{ .local_tee = fp });
    try f.append(.{ .global_set = .{ .global_idx = 0 } });

    try f.append(.{ .local_get = fp });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 0, .offset = 0 } });
    try f.append(.{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 0, .offset = 0 } });

    try f.append(.{ .local_get = fp });
    try f.append(.{ .mem_load = .{ .opcode = Op.i32_load, .align_log2 = 2, .offset = 0 } });
    try f.append(.{ .local_get = fp });
    try f.append(.{ .mem_load = .{ .opcode = Op.i32_load, .align_log2 = 2, .offset = 4 } });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .local_set = out });

    try f.append(.{ .local_get = fp });
    try f.append(.{ .i32_const = .{ .value = 16 } });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .global_set = .{ .global_idx = 0 } });
    try f.append(.{ .local_get = out });
    try f.append(.end);

    const resolver: WasmCertify.SigResolver = .{
        .ctx = undefined,
        .funcSigFn = struct {
            fn f_(_: *const anyopaque, _: WasmIR.CallOp) ?WasmCertify.FuncSig {
                return null;
            }
        }.f_,
        .typeSigFn = struct {
            fn t_(_: *const anyopaque, _: u32) ?WasmCertify.FuncSig {
                return null;
            }
        }.t_,
        .globalTypeFn = struct {
            fn g_(_: *const anyopaque, _: WasmIR.GlobalOp) ?WasmModule.ValType {
                return .i32;
            }
        }.g_,
    };

    try WasmCertify.verify(alloc, &f, resolver);
    try WasmOpt.optimizeWithResolver(alloc, &f, resolver);
    try WasmCertify.verify(alloc, &f, resolver);

    // Shadow-stack frame must be completely eliminated, leaving zero mem_store and only the 1 external i64.load!
    try std.testing.expectEqual(@as(u32, 0), f.frame_bytes);
    var loads: usize = 0;
    for (f.insts.items) |inst| {
        try std.testing.expect(inst != .mem_store);
        if (inst == .mem_load) loads += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), loads);
}

test "WasmLoopOpt Shape D matches exact sieve_2m count loop" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // Exact instruction stream of sieve_2m $18 $label5:
    // params: 0: base(i32), 1: limit(i64), 2: len(i64)
    var f = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64 }, &.{.i64});
    defer f.deinit();
    const tmp12 = try f.newLocal(.i32);
    const elem14 = try f.newLocal(.i32);
    const cnt51 = try f.newLocal(.i64);
    const idx53 = try f.newLocal(.i64);
    const next56 = try f.newLocal(.i64);

    try f.append(.{ .i64_const = 0 });
    try f.append(.{ .local_set = cnt51 });
    try f.append(.{ .i64_const = 2 });
    try f.append(.{ .local_set = idx53 });
    try f.append(.{ .loop = .void });
    try f.append(.{ .local_get = 1 });
    try f.append(.{ .local_get = idx53 });
    try f.append(.{ .simple = Op.i64_ge_u });
    try f.append(.{ .if_then = .void });
    try f.append(.{ .block = .void });
    try f.append(.{ .local_get = 2 });
    try f.append(.{ .local_get = idx53 });
    try f.append(.{ .simple = Op.i64_gt_u });
    try f.append(.{ .if_then = .void });
    try f.append(.{ .local_get = idx53 });
    try f.append(.{ .simple = Op.i32_wrap_i64 });
    try f.append(.{ .local_set = tmp12 });
    try f.append(.{ .local_get = tmp12 });
    try f.append(.{ .local_get = 0 });
    try f.append(.{ .simple = Op.i32_add });
    try f.append(.{ .mem_load = .{ .opcode = Op.i32_load8_u, .align_log2 = 0, .offset = 0 } });
    try f.append(.{ .local_set = elem14 });
    try f.append(.{ .br = 1 });
    try f.append(.else_branch);
    try f.append(.{ .i32_const = .{ .value = 0 } });
    try f.append(.{ .local_set = elem14 });
    try f.append(.{ .br = 1 });
    try f.append(.end);
    try f.append(.unreachable_op);
    try f.append(.end);
    try f.append(.{ .local_get = elem14 });
    try f.append(.{ .i32_const = .{ .value = 1 } });
    try f.append(.{ .simple = Op.i32_eq });
    try f.append(.{ .if_then = .void });
    try f.append(.{ .local_get = cnt51 });
    try f.append(.{ .local_get = cnt51 });
    try f.append(.{ .i64_const = 1 });
    try f.append(.{ .simple = Op.i64_add });
    try f.append(.{ .local_tee = next56 });
    try f.append(.{ .simple = Op.i64_gt_u });
    try f.append(.{ .if_then = .void });
    try f.append(.unreachable_op);
    try f.append(.end);
    try f.append(.{ .local_get = next56 });
    try f.append(.{ .local_set = cnt51 });
    try f.append(.{ .local_get = idx53 });
    try f.append(.{ .i64_const = 1 });
    try f.append(.{ .simple = Op.i64_add });
    try f.append(.{ .local_set = idx53 });
    try f.append(.{ .br = 2 });
    try f.append(.else_branch);
    try f.append(.{ .local_get = idx53 });
    try f.append(.{ .i64_const = 1 });
    try f.append(.{ .simple = Op.i64_add });
    try f.append(.{ .local_set = idx53 });
    try f.append(.{ .br = 2 });
    try f.append(.end);
    try f.append(.unreachable_op);
    try f.append(.end);
    try f.append(.end);
    try f.append(.{ .local_get = cnt51 });
    try f.append(.end);

    try WasmOpt.optimize(alloc, &f);
    var saw_off3 = false;
    for (f.insts.items) |inst| {
        if (inst == .mem_load and inst.mem_load.opcode == Op.i32_load8_u and inst.mem_load.offset == 3) {
            saw_off3 = true;
        }
    }
    try std.testing.expect(saw_off3);
}

test "WasmOpt W29 eliminates even-plus-one overflow trap and W30 hoists common if/else tail copies" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 1. W29: `((x << 1) + 1) <u (x << 1)` is always 0, so the trap `if` is deleted.
    var f1 = try WasmIR.Func.init(alloc, &.{.i64}, &.{.i64});
    defer f1.deinit();
    const shl_t = try f1.newLocal(.i64);
    const dst = try f1.newLocal(.i64);
    try f1.append(.{ .local_get = 0 });
    try f1.append(.{ .i64_const = 1 });
    try f1.append(.{ .simple = Op.i64_shl });
    try f1.append(.{ .local_tee = shl_t });
    try f1.append(.{ .i64_const = 1 });
    try f1.append(.{ .simple = Op.i64_add });
    try f1.append(.{ .local_tee = dst });
    try f1.append(.{ .local_get = shl_t });
    try f1.append(.{ .simple = Op.i64_lt_u });
    try f1.append(.{ .if_then = .void });
    try f1.append(.unreachable_op);
    try f1.append(.end);
    try f1.append(.{ .local_get = dst });
    try f1.append(.end);

    try WasmCertify.verify(alloc, &f1, null);
    try WasmOpt.optimize(alloc, &f1);
    try WasmCertify.verify(alloc, &f1, null);
    for (f1.insts.items) |inst| {
        try std.testing.expect(inst != .if_then);
        try std.testing.expect(inst != .unreachable_op);
    }

    // 2. W30: `block { if (c) { store; dst = src; br 1 } else { dst = src; br 1 } unreachable }`
    //    hoists `dst = src` out of `if/else`, unwraps `block`, and propagates `dst -> src`.
    var f2 = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i64 }, &.{.i64});
    defer f2.deinit();
    const copy = try f2.newLocal(.i64);
    try f2.append(.{ .block = .void });
    try f2.append(.{ .local_get = 0 });
    try f2.append(.{ .if_then = .void });
    try f2.append(.{ .local_get = 1 });
    try f2.append(.{ .local_get = 2 });
    try f2.append(.{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });
    try f2.append(.{ .local_get = 2 });
    try f2.append(.{ .local_set = copy });
    try f2.append(.{ .br = 1 });
    try f2.append(.else_branch);
    try f2.append(.{ .local_get = 2 });
    try f2.append(.{ .local_set = copy });
    try f2.append(.{ .br = 1 });
    try f2.append(.end);
    try f2.append(.unreachable_op);
    try f2.append(.end);
    try f2.append(.{ .local_get = copy });
    try f2.append(.end);

    try WasmCertify.verify(alloc, &f2, null);
    try WasmOpt.optimize(alloc, &f2);
    try WasmCertify.verify(alloc, &f2, null);
    for (f2.insts.items) |inst| {
        try std.testing.expect(inst != .block);
        try std.testing.expect(inst != .else_branch);
        try std.testing.expect(inst != .unreachable_op);
    }
    try std.testing.expectEqual(@as(usize, 3), f2.local_types.items.len);
}

test "WasmOpt fallthrough W30 and i64.extend_i32_u CSE" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 1. Fallthrough W30 + flat `if/else` copy prop + `i64.extend_i32_u` CSE:
    //    `z1 = zext(len); copy = ptr; if (c) { store(copy, z1); ptr = copy } else { ptr = copy }; z2 = zext(len); return z1 + z2`
    var f1 = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i32 }, &.{.i64});
    defer f1.deinit();
    const z1 = try f1.newLocal(.i64);
    const z2 = try f1.newLocal(.i64);
    const copy = try f1.newLocal(.i32);
    try f1.append(.{ .local_get = 2 });
    try f1.append(.{ .simple = Op.i64_extend_i32_u });
    try f1.append(.{ .local_set = z1 });
    try f1.append(.{ .local_get = 1 });
    try f1.append(.{ .local_set = copy });
    try f1.append(.{ .local_get = 0 });
    try f1.append(.{ .if_then = .void });
    try f1.append(.{ .local_get = copy });
    try f1.append(.{ .local_get = z1 });
    try f1.append(.{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });
    try f1.append(.{ .local_get = copy });
    try f1.append(.{ .local_set = 1 });
    try f1.append(.else_branch);
    try f1.append(.{ .local_get = copy });
    try f1.append(.{ .local_set = 1 });
    try f1.append(.end);
    try f1.append(.{ .local_get = 2 });
    try f1.append(.{ .simple = Op.i64_extend_i32_u });
    try f1.append(.{ .local_set = z2 });
    try f1.append(.{ .local_get = z1 });
    try f1.append(.{ .local_get = z2 });
    try f1.append(.{ .simple = Op.i64_add });
    try f1.append(.end);

    try WasmCertify.verify(alloc, &f1, null);
    try WasmOpt.optimize(alloc, &f1);
    try WasmCertify.verify(alloc, &f1, null);
    var zext_count: usize = 0;
    for (f1.insts.items) |inst| {
        try std.testing.expect(inst != .else_branch);
        if (inst == .simple and inst.simple == Op.i64_extend_i32_u) zext_count += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), zext_count);
}

test "WasmOpt W27a Form 2c eliminates redundant select load" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 2. W27a Form 2c: `select; local.set idx_tmp; local.get base; local.get idx_tmp; i32.wrap_i64; i32.const 3; i32.shl; i32.add; i64.load 0; local.set dst`
    var f2 = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i32 }, &.{.i64});
    defer f2.deinit();
    const v1 = try f2.newLocal(.i64);
    const v2 = try f2.newLocal(.i64);
    const idx_tmp = try f2.newLocal(.i64);
    const dst = try f2.newLocal(.i64);
    // v1 = load64(base + (wrap(idx1) << 3))
    try f2.append(.{ .local_get = 0 });
    try f2.append(.{ .local_get = 1 });
    try f2.append(.{ .simple = Op.i32_wrap_i64 });
    try f2.append(.{ .i32_const = .{ .value = 3 } });
    try f2.append(.{ .simple = Op.i32_shl });
    try f2.append(.{ .simple = Op.i32_add });
    try f2.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f2.append(.{ .local_set = v1 });
    // v2 = load64(base + (wrap(idx2) << 3))
    try f2.append(.{ .local_get = 0 });
    try f2.append(.{ .local_get = 2 });
    try f2.append(.{ .simple = Op.i32_wrap_i64 });
    try f2.append(.{ .i32_const = .{ .value = 3 } });
    try f2.append(.{ .simple = Op.i32_shl });
    try f2.append(.{ .simple = Op.i32_add });
    try f2.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f2.append(.{ .local_set = v2 });
    // idx_tmp = select(idx1, idx2, pick); dst = load64(base + (wrap(idx_tmp) << 3))
    try f2.append(.{ .local_get = 1 });
    try f2.append(.{ .local_get = 2 });
    try f2.append(.{ .local_get = 3 });
    try f2.append(.select);
    try f2.append(.{ .local_set = idx_tmp });
    try f2.append(.{ .local_get = 0 });
    try f2.append(.{ .local_get = idx_tmp });
    try f2.append(.{ .simple = Op.i32_wrap_i64 });
    try f2.append(.{ .i32_const = .{ .value = 3 } });
    try f2.append(.{ .simple = Op.i32_shl });
    try f2.append(.{ .simple = Op.i32_add });
    try f2.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f2.append(.{ .local_set = dst });
    try f2.append(.{ .local_get = dst });
    try f2.append(.{ .local_get = v1 });
    try f2.append(.{ .simple = Op.i64_add });
    try f2.append(.{ .local_get = v2 });
    try f2.append(.{ .simple = Op.i64_add });
    try f2.append(.end);

    try WasmCertify.verify(alloc, &f2, null);
    try WasmOpt.optimize(alloc, &f2);
    try WasmCertify.verify(alloc, &f2, null);
    var load_count: usize = 0;
    for (f2.insts.items) |inst| {
        if (inst == .mem_load) load_count += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), load_count);
}

test "WasmLoopOpt Shape B base-first checked sum" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 3. Shape B (list_sum_6m) with base-first address `base + (wrap(idx) << 3)`
    var f3 = try WasmIR.Func.init(alloc, &.{ .i32, .i64 }, &.{.i64});
    defer f3.deinit();
    const idx = try f3.newLocal(.i64);
    const acc = try f3.newLocal(.i64);
    const elem = try f3.newLocal(.i64);
    const sum = try f3.newLocal(.i64);
    try f3.append(.{ .loop = .void });
    try f3.append(.{ .local_get = idx });
    try f3.append(.{ .local_get = 1 });
    try f3.append(.{ .simple = Op.i64_lt_u });
    try f3.append(.{ .if_then = .void });
    try f3.append(.{ .local_get = 0 });
    try f3.append(.{ .local_get = idx });
    try f3.append(.{ .simple = Op.i32_wrap_i64 });
    try f3.append(.{ .i32_const = .{ .value = 3 } });
    try f3.append(.{ .simple = Op.i32_shl });
    try f3.append(.{ .simple = Op.i32_add });
    try f3.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f3.append(.{ .local_set = elem });
    try f3.append(.{ .local_get = acc });
    try f3.append(.{ .local_get = elem });
    try f3.append(.{ .simple = Op.i64_add });
    try f3.append(.{ .local_tee = sum });
    try f3.append(.{ .local_get = acc });
    try f3.append(.{ .simple = Op.i64_lt_u });
    try f3.append(.{ .if_then = .void });
    try f3.append(.unreachable_op);
    try f3.append(.end);
    try f3.append(.{ .local_get = sum });
    try f3.append(.{ .local_set = acc });
    try f3.append(.{ .local_get = idx });
    try f3.append(.{ .i64_const = 1 });
    try f3.append(.{ .simple = Op.i64_add });
    try f3.append(.{ .local_set = idx });
    try f3.append(.{ .br = 1 });
    try f3.append(.end);
    try f3.append(.end);
    try f3.append(.{ .local_get = acc });
    try f3.append(.end);

    try WasmCertify.verify(alloc, &f3, null);
    try WasmOpt.optimize(alloc, &f3);
    try WasmCertify.verify(alloc, &f3, null);
    var saw_off24 = false;
    for (f3.insts.items) |inst| {
        if (inst == .mem_load and inst.mem_load.opcode == Op.i64_load and inst.mem_load.offset == 24) {
            saw_off24 = true;
        }
    }
    try std.testing.expect(saw_off24);
}

test "WasmLoopOpt Shape F base-first bidirectional merge with Form 2c" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 4. Shape F (glidesort `$31` bidirectional merge) with exact pre-Binaryen base-first IR + Form 2c front pick
    var f4 = try WasmIR.Func.init(alloc, &.{ .i32, .i32, .i64, .i64, .i64, .i64, .i64, .i64, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer f4.deinit();
    // Params: 0=src_base, 1=dst_base, 2=l_idx, 3=r_idx, 4=l_rem, 5=r_rem, 6=out_f, 7=rem_f, 8=out_b, 9=l_end, 10=r_end, 11=rem_b
    const le = try f4.newLocal(.i32);
    const re = try f4.newLocal(.i32);
    const fi1 = try f4.newLocal(.i64);
    const fi2 = try f4.newLocal(.i64);
    const fv1 = try f4.newLocal(.i64);
    const fv2 = try f4.newLocal(.i64);
    const fcmp = try f4.newLocal(.i32);
    const fpick = try f4.newLocal(.i32);
    const ftmp = try f4.newLocal(.i64);
    const fval = try f4.newLocal(.i64);
    const ftl = try f4.newLocal(.i64);
    const ftr = try f4.newLocal(.i64);
    const li_n = try f4.newLocal(.i64);
    const ri_n = try f4.newLocal(.i64);
    const lr_m = try f4.newLocal(.i64);
    const rr_m = try f4.newLocal(.i64);
    const of_n = try f4.newLocal(.i64);
    const rf_n = try f4.newLocal(.i64);
    const ob_n = try f4.newLocal(.i64);
    const leb = try f4.newLocal(.i32);
    const reb = try f4.newLocal(.i32);
    const bi1 = try f4.newLocal(.i64);
    const bi2 = try f4.newLocal(.i64);
    const bv1 = try f4.newLocal(.i64);
    const bv2 = try f4.newLocal(.i64);
    const bcmp = try f4.newLocal(.i32);
    const bpick = try f4.newLocal(.i32);
    const bval = try f4.newLocal(.i64);
    const btl = try f4.newLocal(.i64);
    const btr = try f4.newLocal(.i64);
    const le_n = try f4.newLocal(.i64);
    const re_n = try f4.newLocal(.i64);
    const lr_n = try f4.newLocal(.i64);
    const rr_n = try f4.newLocal(.i64);
    const rb_n = try f4.newLocal(.i64);

    try f4.append(.{ .loop = .void });
    try f4.append(.{ .local_get = 7 });
    try f4.append(.{ .i64_const = 0 });
    try f4.append(.{ .simple = Op.i64_ne });
    try f4.append(.{ .if_then = .void });
    // Front step
    try f4.append(.{ .local_get = 4 });
    try f4.append(.{ .simple = Op.i64_eqz });
    try f4.append(.{ .local_set = le });
    try f4.append(.{ .local_get = 5 });
    try f4.append(.{ .simple = Op.i64_eqz });
    try f4.append(.{ .local_set = re });
    try f4.append(.{ .local_get = 3 });
    try f4.append(.{ .local_get = 2 });
    try f4.append(.{ .local_get = le });
    try f4.append(.select);
    try f4.append(.{ .local_set = fi1 });
    try f4.append(.{ .local_get = 2 });
    try f4.append(.{ .local_get = 3 });
    try f4.append(.{ .local_get = re });
    try f4.append(.select);
    try f4.append(.{ .local_set = fi2 });
    // fv1 = load64(src + (wrap(fi1)<<3))
    try f4.append(.{ .local_get = 0 });
    try f4.append(.{ .local_get = fi1 });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f4.append(.{ .local_set = fv1 });
    // fv2 = load64(src + (wrap(fi2)<<3))
    try f4.append(.{ .local_get = 0 });
    try f4.append(.{ .local_get = fi2 });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f4.append(.{ .local_set = fv2 });
    // fcmp = fv1 <=u fv2; fpick = select(1, select(0, fcmp, le), re)
    try f4.append(.{ .local_get = fv1 });
    try f4.append(.{ .local_get = fv2 });
    try f4.append(.{ .simple = Op.i64_le_u });
    try f4.append(.{ .local_set = fcmp });
    try f4.append(.{ .i32_const = .{ .value = 1 } });
    try f4.append(.{ .i32_const = .{ .value = 0 } });
    try f4.append(.{ .local_get = fcmp });
    try f4.append(.{ .local_get = le });
    try f4.append(.select);
    try f4.append(.{ .local_get = re });
    try f4.append(.select);
    try f4.append(.{ .local_set = fpick });
    // Form 2c front pick load: ftmp = select(l_idx, r_idx, fpick); fval = load64(src + (wrap(ftmp)<<3))
    try f4.append(.{ .local_get = 2 });
    try f4.append(.{ .local_get = 3 });
    try f4.append(.{ .local_get = fpick });
    try f4.append(.select);
    try f4.append(.{ .local_set = ftmp });
    try f4.append(.{ .local_get = 0 });
    try f4.append(.{ .local_get = ftmp });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f4.append(.{ .local_set = fval });
    // store64(dst + (wrap(out_f)<<3), fval)
    try f4.append(.{ .local_get = 1 });
    try f4.append(.{ .local_get = 6 });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .local_get = fval });
    try f4.append(.{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });
    // Front updates
    try f4.append(.{ .local_get = fpick });
    try f4.append(.{ .simple = Op.i64_extend_i32_u });
    try f4.append(.{ .local_set = ftl });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .local_get = ftl });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = ftr });
    try f4.append(.{ .local_get = ftl });
    try f4.append(.{ .local_get = 2 });
    try f4.append(.{ .simple = Op.i64_add });
    try f4.append(.{ .local_set = li_n });
    try f4.append(.{ .local_get = ftr });
    try f4.append(.{ .local_get = 3 });
    try f4.append(.{ .simple = Op.i64_add });
    try f4.append(.{ .local_set = ri_n });
    try f4.append(.{ .local_get = 4 });
    try f4.append(.{ .local_get = ftl });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = lr_m });
    try f4.append(.{ .local_get = 5 });
    try f4.append(.{ .local_get = ftr });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = rr_m });
    try f4.append(.{ .local_get = 6 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_add });
    try f4.append(.{ .local_set = of_n });
    try f4.append(.{ .local_get = 7 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = rf_n });
    // Back half: if (rem_b != 0)
    try f4.append(.{ .local_get = 11 });
    try f4.append(.{ .i64_const = 0 });
    try f4.append(.{ .simple = Op.i64_ne });
    try f4.append(.{ .if_then = .void });
    try f4.append(.{ .local_get = 8 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = ob_n });
    try f4.append(.{ .local_get = lr_m });
    try f4.append(.{ .simple = Op.i64_eqz });
    try f4.append(.{ .local_set = leb });
    try f4.append(.{ .local_get = rr_m });
    try f4.append(.{ .simple = Op.i64_eqz });
    try f4.append(.{ .local_set = reb });
    // bi1 = select(r_end - 1, l_end - 1, leb); bi2 = select(l_end - 1, r_end - 1, reb)
    try f4.append(.{ .local_get = 10 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_get = 9 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_get = leb });
    try f4.append(.select);
    try f4.append(.{ .local_set = bi1 });
    try f4.append(.{ .local_get = 9 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_get = 10 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_get = reb });
    try f4.append(.select);
    try f4.append(.{ .local_set = bi2 });
    // bv1, bv2
    try f4.append(.{ .local_get = 0 });
    try f4.append(.{ .local_get = bi1 });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f4.append(.{ .local_set = bv1 });
    try f4.append(.{ .local_get = 0 });
    try f4.append(.{ .local_get = bi2 });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .mem_load = .{ .opcode = Op.i64_load, .align_log2 = 3, .offset = 0 } });
    try f4.append(.{ .local_set = bv2 });
    // bcmp = bv2 <u bv1; bpick = select(1, select(0, bcmp, leb), reb); bval = select(bv1, bv2, bpick)
    try f4.append(.{ .local_get = bv2 });
    try f4.append(.{ .local_get = bv1 });
    try f4.append(.{ .simple = Op.i64_lt_u });
    try f4.append(.{ .local_set = bcmp });
    try f4.append(.{ .i32_const = .{ .value = 1 } });
    try f4.append(.{ .i32_const = .{ .value = 0 } });
    try f4.append(.{ .local_get = bcmp });
    try f4.append(.{ .local_get = leb });
    try f4.append(.select);
    try f4.append(.{ .local_get = reb });
    try f4.append(.select);
    try f4.append(.{ .local_set = bpick });
    try f4.append(.{ .local_get = bv1 });
    try f4.append(.{ .local_get = bv2 });
    try f4.append(.{ .local_get = bpick });
    try f4.append(.select);
    try f4.append(.{ .local_set = bval });
    // store64(dst + (wrap(ob_n)<<3), bval)
    try f4.append(.{ .local_get = 1 });
    try f4.append(.{ .local_get = ob_n });
    try f4.append(.{ .simple = Op.i32_wrap_i64 });
    try f4.append(.{ .i32_const = .{ .value = 3 } });
    try f4.append(.{ .simple = Op.i32_shl });
    try f4.append(.{ .simple = Op.i32_add });
    try f4.append(.{ .local_get = bval });
    try f4.append(.{ .mem_store = .{ .opcode = Op.i64_store, .align_log2 = 3, .offset = 0 } });
    // Back updates
    try f4.append(.{ .local_get = bpick });
    try f4.append(.{ .simple = Op.i64_extend_i32_u });
    try f4.append(.{ .local_set = btl });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .local_get = btl });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = btr });
    try f4.append(.{ .local_get = 9 });
    try f4.append(.{ .local_get = btl });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = le_n });
    try f4.append(.{ .local_get = 10 });
    try f4.append(.{ .local_get = btr });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = re_n });
    try f4.append(.{ .local_get = lr_m });
    try f4.append(.{ .local_get = btl });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = lr_n });
    try f4.append(.{ .local_get = rr_m });
    try f4.append(.{ .local_get = btr });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = rr_n });
    try f4.append(.{ .local_get = 11 });
    try f4.append(.{ .i64_const = 1 });
    try f4.append(.{ .simple = Op.i64_sub });
    try f4.append(.{ .local_set = rb_n });
    // Tail copies + br 2
    const copies = [_][2]u32{
        .{ li_n, 2 }, .{ ri_n, 3 }, .{ lr_n, 4 }, .{ rr_n, 5 },  .{ of_n, 6 },
        .{ rf_n, 7 }, .{ ob_n, 8 }, .{ le_n, 9 }, .{ re_n, 10 }, .{ rb_n, 11 },
    };
    for (copies) |cp| {
        try f4.append(.{ .local_get = cp[0] });
        try f4.append(.{ .local_set = cp[1] });
    }
    try f4.append(.{ .br = 2 });
    try f4.append(.else_branch);
    try f4.append(.{ .local_get = li_n });
    try f4.append(.{ .local_set = 2 });
    try f4.append(.{ .local_get = ri_n });
    try f4.append(.{ .local_set = 3 });
    try f4.append(.{ .local_get = lr_m });
    try f4.append(.{ .local_set = 4 });
    try f4.append(.{ .local_get = rr_m });
    try f4.append(.{ .local_set = 5 });
    try f4.append(.{ .local_get = of_n });
    try f4.append(.{ .local_set = 6 });
    try f4.append(.{ .local_get = rf_n });
    try f4.append(.{ .local_set = 7 });
    try f4.append(.{ .br = 2 });
    try f4.append(.end);
    try f4.append(.end);
    try f4.append(.end);
    try f4.append(.{ .local_get = 6 });
    try f4.append(.end);

    try WasmCertify.verify(alloc, &f4, null);
    try WasmOpt.optimize(alloc, &f4);
    try WasmCertify.verify(alloc, &f4, null);
    var saw_xor = false;
    for (f4.insts.items) |inst| {
        if (inst == .simple and inst.simple == Op.i32_xor) saw_xor = true;
    }
    try std.testing.expect(saw_xor);
}

test "WasmOpt W31 tail block-exit diamond to select (br_if and if/else br 1)" {
    const std = @import("std");
    const alloc = std.testing.allocator;
    const Op = WasmModule.Op;

    // 1. W31 (`br_if 0` form): `block $outer { block $inner { br_if 0(c1); br_if 0(x >= y); dst = a; br 1 } dst = b; br 0 }`
    var f1 = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer f1.deinit();
    const dst = try f1.newLocal(.i64);
    try f1.append(.{ .block = .void });
    try f1.append(.{ .block = .void });
    try f1.append(.{ .local_get = 0 });
    try f1.append(.{ .br_if = 0 });
    try f1.append(.{ .local_get = 1 });
    try f1.append(.{ .local_get = 2 });
    try f1.append(.{ .simple = Op.i64_ge_u });
    try f1.append(.{ .br_if = 0 });
    try f1.append(.{ .local_get = 3 });
    try f1.append(.{ .local_set = dst });
    try f1.append(.{ .br = 1 });
    try f1.append(.end);
    try f1.append(.{ .local_get = 4 });
    try f1.append(.{ .local_set = dst });
    try f1.append(.{ .br = 0 });
    try f1.append(.end);
    try f1.append(.{ .local_get = dst });
    try f1.append(.end);

    try WasmCertify.verify(alloc, &f1, null);
    try WasmOpt.optimize(alloc, &f1);
    try WasmCertify.verify(alloc, &f1, null);
    var br_if_count: usize = 0;
    var select_count: usize = 0;
    for (f1.insts.items) |inst| {
        if (inst == .br_if) br_if_count += 1;
        if (inst == .select) select_count += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), br_if_count);
    try std.testing.expectEqual(@as(usize, 1), select_count);

    // 2. W31 (`if/else` with `br 1` form—exact `dijkstra_512` `$label7` shape):
    //    `block $outer { block $mid { block $inner { if (c1) { br 1 }; if (x < y) { dst = a; br 3 } else { br 1 } unreachable } dst = b; br 1 } unreachable }`
    var f2 = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer f2.deinit();
    const dst2 = try f2.newLocal(.i64);
    try f2.append(.{ .block = .void });
    try f2.append(.{ .block = .void });
    try f2.append(.{ .block = .void });
    try f2.append(.{ .local_get = 0 });
    try f2.append(.{ .if_then = .void });
    try f2.append(.{ .br = 1 });
    try f2.append(.end);
    try f2.append(.{ .local_get = 1 });
    try f2.append(.{ .local_get = 2 });
    try f2.append(.{ .simple = Op.i64_lt_u });
    try f2.append(.{ .if_then = .void });
    try f2.append(.{ .local_get = 3 });
    try f2.append(.{ .local_set = dst2 });
    try f2.append(.{ .br = 3 });
    try f2.append(.else_branch);
    try f2.append(.{ .br = 1 });
    try f2.append(.end);
    try f2.append(.unreachable_op);
    try f2.append(.end);
    try f2.append(.{ .local_get = 4 });
    try f2.append(.{ .local_set = dst2 });
    try f2.append(.{ .br = 1 });
    try f2.append(.end);
    try f2.append(.unreachable_op);
    try f2.append(.end);
    try f2.append(.{ .local_get = dst2 });
    try f2.append(.end);

    try WasmCertify.verify(alloc, &f2, null);
    try WasmOpt.optimize(alloc, &f2);
    try WasmCertify.verify(alloc, &f2, null);
    var if_count: usize = 0;
    var w31_select: usize = 0;
    for (f2.insts.items) |inst| {
        if (inst == .if_then) if_count += 1;
        if (inst == .select) w31_select += 1;
    }
    try std.testing.expectEqual(@as(usize, 0), if_count);
    try std.testing.expectEqual(@as(usize, 1), w31_select);

    // 3. W31 (exact WasmControlFlow form: `block $b { x < y; if { br 1 } else { br 2 } unreachable }; dst = a; br 2; end; dst = b; br 1`):
    var f3 = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer f3.deinit();
    const dst3 = try f3.newLocal(.i64);
    try f3.append(.{ .block = .void });
    try f3.append(.{ .block = .void });
    try f3.append(.{ .block = .void });
    try f3.append(.{ .local_get = 0 });
    try f3.append(.{ .if_then = .void });
    try f3.append(.{ .br = 1 });
    try f3.append(.end);
    try f3.append(.{ .block = .void });
    try f3.append(.{ .local_get = 1 });
    try f3.append(.{ .local_get = 2 });
    try f3.append(.{ .simple = Op.i64_lt_u });
    try f3.append(.{ .if_then = .void });
    try f3.append(.{ .br = 1 });
    try f3.append(.else_branch);
    try f3.append(.{ .br = 2 });
    try f3.append(.end);
    try f3.append(.unreachable_op);
    try f3.append(.end);
    try f3.append(.{ .local_get = 3 });
    try f3.append(.{ .local_set = dst3 });
    try f3.append(.{ .br = 2 });
    try f3.append(.end);
    try f3.append(.{ .local_get = 4 });
    try f3.append(.{ .local_set = dst3 });
    try f3.append(.{ .br = 1 });
    try f3.append(.end);
    try f3.append(.unreachable_op);
    try f3.append(.end);
    try f3.append(.{ .local_get = dst3 });
    try f3.append(.end);

    try WasmCertify.verify(alloc, &f3, null);
    try WasmOpt.optimize(alloc, &f3);
    try WasmCertify.verify(alloc, &f3, null);
    var br_if3: usize = 0;
    var sel3: usize = 0;
    for (f3.insts.items) |inst| {
        if (inst == .br_if) br_if3 += 1;
        if (inst == .select) sel3 += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), br_if3);
    try std.testing.expectEqual(@as(usize, 1), sel3);

    // 4. W31 Variant 5 (single-arm `if { val_a; dst; br 3 } end` falling through to `block` end):
    var f4 = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer f4.deinit();
    const dst4 = try f4.newLocal(.i64);
    try f4.append(.{ .block = .void });
    try f4.append(.{ .block = .void });
    try f4.append(.{ .block = .void });
    try f4.append(.{ .local_get = 0 });
    try f4.append(.{ .br_if = 0 });
    try f4.append(.{ .local_get = 1 });
    try f4.append(.{ .local_get = 2 });
    try f4.append(.{ .simple = Op.i64_lt_u });
    try f4.append(.{ .if_then = .void });
    try f4.append(.{ .local_get = 3 });
    try f4.append(.{ .local_set = dst4 });
    try f4.append(.{ .br = 3 });
    try f4.append(.end);
    try f4.append(.end);
    try f4.append(.{ .local_get = 4 });
    try f4.append(.{ .local_set = dst4 });
    try f4.append(.{ .br = 1 });
    try f4.append(.end);
    try f4.append(.unreachable_op);
    try f4.append(.end);
    try f4.append(.{ .local_get = dst4 });
    try f4.append(.end);

    try WasmCertify.verify(alloc, &f4, null);
    try WasmOpt.optimize(alloc, &f4);
    try WasmCertify.verify(alloc, &f4, null);
    var if4: usize = 0;
    var sel4: usize = 0;
    for (f4.insts.items) |inst| {
        if (inst == .if_then) if4 += 1;
        if (inst == .select) sel4 += 1;
    }
    try std.testing.expectEqual(@as(usize, 0), if4);
    try std.testing.expectEqual(@as(usize, 1), sel4);

    // 5. W31 Form D (short-circuit `if (A) { ... if (B) { val_a; dst; br 4 } else { br 2 } } else { br 1 } end; br 1; end; val_b; dst; br 1`):
    var f5 = try WasmIR.Func.init(alloc, &.{ .i32, .i64, .i64, .i64, .i64 }, &.{.i64});
    defer f5.deinit();
    const dst5 = try f5.newLocal(.i64);
    try f5.append(.{ .block = .void });
    try f5.append(.{ .block = .void });
    try f5.append(.{ .block = .void });
    try f5.append(.{ .local_get = 0 });
    try f5.append(.{ .if_then = .void });
    try f5.append(.{ .local_get = 1 });
    try f5.append(.{ .local_get = 2 });
    try f5.append(.{ .simple = Op.i64_lt_u });
    try f5.append(.{ .if_then = .void });
    try f5.append(.{ .local_get = 3 });
    try f5.append(.{ .local_set = dst5 });
    try f5.append(.{ .br = 4 });
    try f5.append(.else_branch);
    try f5.append(.{ .br = 2 });
    try f5.append(.end);
    try f5.append(.else_branch);
    try f5.append(.{ .br = 1 });
    try f5.append(.end);
    try f5.append(.{ .br = 1 });
    try f5.append(.end);
    try f5.append(.{ .local_get = 4 });
    try f5.append(.{ .local_set = dst5 });
    try f5.append(.{ .br = 1 });
    try f5.append(.end);
    try f5.append(.unreachable_op);
    try f5.append(.end);
    try f5.append(.{ .local_get = dst5 });
    try f5.append(.end);

    try WasmCertify.verify(alloc, &f5, null);
    try WasmOpt.optimize(alloc, &f5);
    try WasmCertify.verify(alloc, &f5, null);
    var sel5: usize = 0;
    for (f5.insts.items) |inst| {
        if (inst == .select) sel5 += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), sel5);
}
