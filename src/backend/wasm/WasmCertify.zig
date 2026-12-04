//! Structural and stack-type certifier for `WasmIR.Func`.
//!
//! Verifies every `WasmIR.Func` invariant before and after `WasmOpt` passes:
//! - Non-empty instruction stream closed by exactly one matching function `end`
//! - Balanced `block` / `loop` / `if` / `else` / `end` control frames
//! - Valid `br` / `br_if` / `br_table` label depths and matching target types
//! - In-bounds local indices (`local.get` / `local.set` / `local.tee`)
//! - Legal memory opcodes and `align_log2 <= natural_align_log2`
//! - Exact WebAssembly operand stack height and `ValType` discipline,
//!   including polymorphic stacks after unconditional transfers (`unreachable`,
//!   `br`, `br_table`, `return`).

const std = @import("std");
const Allocator = std.mem.Allocator;
const WasmIR = @import("WasmIR.zig");
const WasmModule = @import("WasmModule.zig");
const Op = WasmModule.Op;
const ValType = WasmModule.ValType;
const BlockType = WasmModule.BlockType;

/// Signature of a WebAssembly function or indirect call type.
pub const FuncSig = struct {
    params: []const ValType,
    results: []const ValType,
};

/// Optional module-level signature resolver for `call`, `call_indirect`, and globals.
pub const SigResolver = struct {
    ctx: *const anyopaque,
    funcSigFn: *const fn (ctx: *const anyopaque, op: WasmIR.CallOp) ?FuncSig,
    typeSigFn: *const fn (ctx: *const anyopaque, type_idx: u32) ?FuncSig,
    globalTypeFn: *const fn (ctx: *const anyopaque, op: WasmIR.GlobalOp) ?ValType,

    /// Look up a direct call's signature, or `null` if unknown.
    pub fn funcSig(self: SigResolver, op: WasmIR.CallOp) ?FuncSig {
        return self.funcSigFn(self.ctx, op);
    }

    /// Look up a `call_indirect` type signature, or `null` if unknown.
    pub fn typeSig(self: SigResolver, type_idx: u32) ?FuncSig {
        return self.typeSigFn(self.ctx, type_idx);
    }

    /// Look up a global's `ValType`, or `null` if unknown.
    pub fn globalType(self: SigResolver, op: WasmIR.GlobalOp) ?ValType {
        return self.globalTypeFn(self.ctx, op);
    }
};

/// Errors reported by `WasmCertify.verify`.
pub const VerifyError = Allocator.Error || error{
    EmptyFunction,
    TrailingInstructions,
    UnclosedControlFrame,
    UnexpectedElse,
    ElseWithoutIf,
    MissingElseForTypedIf,
    InvalidBranchDepth,
    LocalOutOfBounds,
    InvalidMemoryOpcode,
    InvalidMemoryAlignment,
    StackUnderflow,
    StackTypeMismatch,
    StackHeightMismatch,
    InvalidSimpleOpcode,
};

const StackVal = union(enum) {
    concrete: ValType,
    unknown,
};

const FrameKind = enum {
    func,
    block,
    loop,
    if_then,
    if_else,
};

const ControlFrame = struct {
    kind: FrameKind,
    start_height: usize,
    /// Results expected when exiting this frame at `end` (or `br` for non-loop).
    result_types: []const ValType,
    /// Stack height & polymorphism become unreachable after unconditional transfer.
    unreachable_stack: bool = false,
    /// Set when an unresolvable instruction (e.g. SIMD/deferred call without resolver)
    /// was encountered in this frame so stack checking relaxes cleanly to structural-only
    /// for the remainder of the frame.
    relaxed_stack: bool = false,
};

const void_slice: []const ValType = &.{};
const i32_slice: []const ValType = &.{.i32};
const i64_slice: []const ValType = &.{.i64};
const f32_slice: []const ValType = &.{.f32};
const f64_slice: []const ValType = &.{.f64};
const v128_slice: []const ValType = &.{.v128};

fn blockTypeResults(bt: BlockType) []const ValType {
    return switch (bt) {
        .void => void_slice,
        .i32 => i32_slice,
        .i64 => i64_slice,
        .f32 => f32_slice,
        .f64 => f64_slice,
        .v128 => v128_slice,
    };
}

/// Certify that `func` is structurally well-formed and operand-stack type-safe.
pub fn verify(allocator: Allocator, func: *const WasmIR.Func, resolver: ?SigResolver) VerifyError!void {
    if (func.insts.items.len == 0) return error.EmptyFunction;

    var frames: std.ArrayList(ControlFrame) = .empty;
    defer frames.deinit(allocator);
    var stack: std.ArrayList(StackVal) = .empty;
    defer stack.deinit(allocator);

    try frames.append(allocator, .{
        .kind = .func,
        .start_height = 0,
        .result_types = func.result_types.items,
    });

    for (func.insts.items, 0..) |inst, pc| {
        if (frames.items.len == 0) return error.TrailingInstructions;
        const top_frame = &frames.items[frames.items.len - 1];

        switch (inst) {
            .nop => {},
            .unreachable_op => {
                makeUnreachable(&stack, top_frame);
            },
            .block => |bt| {
                const start_h = stack.items.len;
                const relaxed = top_frame.relaxed_stack;
                try frames.append(allocator, .{
                    .kind = .block,
                    .start_height = start_h,
                    .result_types = blockTypeResults(bt),
                    .relaxed_stack = relaxed,
                });
            },
            .loop => |bt| {
                const start_h = stack.items.len;
                const relaxed = top_frame.relaxed_stack;
                try frames.append(allocator, .{
                    .kind = .loop,
                    .start_height = start_h,
                    .result_types = blockTypeResults(bt),
                    .relaxed_stack = relaxed,
                });
            },
            .if_then => |bt| {
                try popExpected(&stack, top_frame, .i32);
                const start_h = stack.items.len;
                const relaxed = top_frame.relaxed_stack;
                try frames.append(allocator, .{
                    .kind = .if_then,
                    .start_height = start_h,
                    .result_types = blockTypeResults(bt),
                    .relaxed_stack = relaxed,
                });
            },
            .else_branch => {
                if (top_frame.kind != .if_then) return error.ElseWithoutIf;
                try popFrameResults(&stack, top_frame);
                top_frame.kind = .if_else;
                top_frame.unreachable_stack = false;
                stack.shrinkRetainingCapacity(top_frame.start_height);
            },
            .end => {
                if (top_frame.kind == .if_then and top_frame.result_types.len != 0) {
                    return error.MissingElseForTypedIf;
                }
                const finished = frames.pop().?;
                try popFrameResults(&stack, &finished);
                stack.shrinkRetainingCapacity(finished.start_height);
                for (finished.result_types) |vt| {
                    try stack.append(allocator, .{ .concrete = vt });
                }
                if (frames.items.len == 0 and pc + 1 != func.insts.items.len) {
                    return error.TrailingInstructions;
                }
            },
            .br => |depth| {
                const target = try lookupBranchTarget(frames.items, depth);
                try checkBranchResults(&stack, top_frame, target);
                makeUnreachable(&stack, top_frame);
            },
            .br_if => |depth| {
                try popExpected(&stack, top_frame, .i32);
                const target = try lookupBranchTarget(frames.items, depth);
                try checkBranchResultsPeek(&stack, top_frame, target);
            },
            .br_table => |span| {
                try popExpected(&stack, top_frame, .i32);
                const labels = func.brTableSlice(span);
                const default_target = try lookupBranchTarget(frames.items, labels[labels.len - 1]);
                const expected = labelTypes(default_target);
                for (labels[0 .. labels.len - 1]) |lbl| {
                    const target = try lookupBranchTarget(frames.items, lbl);
                    const got = labelTypes(target);
                    if (got.len != expected.len) return error.StackHeightMismatch;
                    for (got, expected) |a, b| {
                        if (a != b) return error.StackTypeMismatch;
                    }
                }
                try checkBranchResults(&stack, top_frame, default_target);
                makeUnreachable(&stack, top_frame);
            },
            .ret => {
                const fn_frame = &frames.items[0];
                try checkBranchResults(&stack, top_frame, fn_frame);
                makeUnreachable(&stack, top_frame);
            },
            .call => |c| {
                if (resolver) |res| {
                    if (res.funcSig(c)) |sig| {
                        try applySig(allocator, &stack, top_frame, sig);
                    } else {
                        top_frame.relaxed_stack = true;
                    }
                } else {
                    top_frame.relaxed_stack = true;
                }
            },
            .call_indirect => |ci| {
                try popExpected(&stack, top_frame, .i32);
                if (resolver) |res| {
                    if (res.typeSig(ci.type_idx)) |sig| {
                        try applySig(allocator, &stack, top_frame, sig);
                    } else {
                        top_frame.relaxed_stack = true;
                    }
                } else {
                    top_frame.relaxed_stack = true;
                }
            },
            .drop => {
                _ = try popAny(&stack, top_frame);
            },
            .select => {
                try popExpected(&stack, top_frame, .i32);
                const v2 = try popAny(&stack, top_frame);
                const v1 = try popAny(&stack, top_frame);
                if (!top_frame.relaxed_stack) {
                    const merged = try unifyVals(v1, v2);
                    try stack.append(allocator, merged);
                } else {
                    try stack.append(allocator, .unknown);
                }
            },
            .local_get => |idx| {
                if (idx >= func.local_types.items.len) return error.LocalOutOfBounds;
                try stack.append(allocator, .{ .concrete = func.local_types.items[idx] });
            },
            .local_set => |idx| {
                if (idx >= func.local_types.items.len) return error.LocalOutOfBounds;
                try popExpected(&stack, top_frame, func.local_types.items[idx]);
            },
            .local_tee => |idx| {
                if (idx >= func.local_types.items.len) return error.LocalOutOfBounds;
                const vt = func.local_types.items[idx];
                try popExpected(&stack, top_frame, vt);
                try stack.append(allocator, .{ .concrete = vt });
            },
            .global_get => |g| {
                if (resolver) |res| {
                    if (res.globalType(g)) |vt| {
                        try stack.append(allocator, .{ .concrete = vt });
                    } else {
                        try stack.append(allocator, .unknown);
                    }
                } else {
                    try stack.append(allocator, .unknown);
                }
            },
            .global_set => |g| {
                if (resolver) |res| {
                    if (res.globalType(g)) |vt| {
                        try popExpected(&stack, top_frame, vt);
                    } else {
                        _ = try popAny(&stack, top_frame);
                    }
                } else {
                    _ = try popAny(&stack, top_frame);
                }
            },
            .mem_load => |m| {
                const res_vt = try memLoadResultType(m.opcode);
                if (m.align_log2 > WasmIR.Inst.memNaturalAlignLog2(m.opcode)) return error.InvalidMemoryAlignment;
                try popExpected(&stack, top_frame, .i32);
                try stack.append(allocator, .{ .concrete = res_vt });
            },
            .mem_store => |m| {
                const val_vt = try memStoreValueType(m.opcode);
                if (m.align_log2 > WasmIR.Inst.memNaturalAlignLog2(m.opcode)) return error.InvalidMemoryAlignment;
                try popExpected(&stack, top_frame, val_vt);
                try popExpected(&stack, top_frame, .i32);
            },
            .memory_size => {
                try stack.append(allocator, .{ .concrete = .i32 });
            },
            .memory_grow => {
                try popExpected(&stack, top_frame, .i32);
                try stack.append(allocator, .{ .concrete = .i32 });
            },
            .i32_const => try stack.append(allocator, .{ .concrete = .i32 }),
            .i64_const => try stack.append(allocator, .{ .concrete = .i64 }),
            .f32_const => try stack.append(allocator, .{ .concrete = .f32 }),
            .f64_const => try stack.append(allocator, .{ .concrete = .f64 }),
            .simple => |op| {
                const sig = try simpleOpcodeSig(op);
                try applySig(allocator, &stack, top_frame, sig);
            },
            .prefixed => |p| {
                if (p.prefix == Op.misc_prefix) {
                    switch (p.sub_opcode) {
                        0x00, 0x01 => try applySig(allocator, &stack, top_frame, .{ .params = f32_slice, .results = i32_slice }),
                        0x02, 0x03 => try applySig(allocator, &stack, top_frame, .{ .params = f64_slice, .results = i32_slice }),
                        0x04, 0x05 => try applySig(allocator, &stack, top_frame, .{ .params = f32_slice, .results = i64_slice }),
                        0x06, 0x07 => try applySig(allocator, &stack, top_frame, .{ .params = f64_slice, .results = i64_slice }),
                        Op.memory_copy, Op.memory_fill => {
                            try popExpected(&stack, top_frame, .i32);
                            try popExpected(&stack, top_frame, .i32);
                            try popExpected(&stack, top_frame, .i32);
                        },
                        else => top_frame.relaxed_stack = true,
                    }
                } else {
                    // SIMD128 (`0xFD`) has >250 sub-opcodes; relax operand tracking in this frame.
                    top_frame.relaxed_stack = true;
                }
            },
        }
    }

    if (frames.items.len != 0) return error.UnclosedControlFrame;
}

fn makeUnreachable(stack: *std.ArrayList(StackVal), frame: *ControlFrame) void {
    stack.shrinkRetainingCapacity(frame.start_height);
    frame.unreachable_stack = true;
}

fn labelTypes(frame: *const ControlFrame) []const ValType {
    return if (frame.kind == .loop) void_slice else frame.result_types;
}

fn lookupBranchTarget(frames: []const ControlFrame, depth: u32) VerifyError!*const ControlFrame {
    if (depth >= frames.len) return error.InvalidBranchDepth;
    return &frames[frames.len - 1 - depth];
}

fn popAny(stack: *std.ArrayList(StackVal), frame: *const ControlFrame) VerifyError!StackVal {
    if (stack.items.len == frame.start_height) {
        if (frame.unreachable_stack or frame.relaxed_stack) return .unknown;
        return error.StackUnderflow;
    }
    return stack.pop().?;
}

fn popExpected(stack: *std.ArrayList(StackVal), frame: *const ControlFrame, expected: ValType) VerifyError!void {
    const got = try popAny(stack, frame);
    if (frame.relaxed_stack) return;
    switch (got) {
        .unknown => {},
        .concrete => |vt| if (vt != expected) return error.StackTypeMismatch,
    }
}

fn unifyVals(a: StackVal, b: StackVal) VerifyError!StackVal {
    return switch (a) {
        .unknown => b,
        .concrete => |va| switch (b) {
            .unknown => a,
            .concrete => |vb| if (va == vb) a else error.StackTypeMismatch,
        },
    };
}

fn applySig(allocator: Allocator, stack: *std.ArrayList(StackVal), frame: *const ControlFrame, sig: FuncSig) VerifyError!void {
    var i: usize = sig.params.len;
    while (i > 0) {
        i -= 1;
        try popExpected(stack, frame, sig.params[i]);
    }
    for (sig.results) |vt| {
        try stack.append(allocator, .{ .concrete = vt });
    }
}

fn checkBranchResults(stack: *std.ArrayList(StackVal), frame: *const ControlFrame, target: *const ControlFrame) VerifyError!void {
    const expected = labelTypes(target);
    var i: usize = expected.len;
    while (i > 0) {
        i -= 1;
        try popExpected(stack, frame, expected[i]);
    }
}

fn checkBranchResultsPeek(stack: *std.ArrayList(StackVal), frame: *const ControlFrame, target: *const ControlFrame) VerifyError!void {
    const expected = labelTypes(target);
    if (expected.len == 0) return;
    const saved = stack.items.len;
    var i: usize = expected.len;
    while (i > 0) {
        i -= 1;
        try popExpected(stack, frame, expected[i]);
    }
    // Restore popped items when not unreachable (br_if falls through with label values on stack).
    if (!frame.unreachable_stack and !frame.relaxed_stack) {
        stack.items.len = saved;
    } else if (stack.items.len < saved) {
        stack.items.len = saved;
    }
}

fn popFrameResults(stack: *std.ArrayList(StackVal), frame: *const ControlFrame) VerifyError!void {
    if (frame.relaxed_stack) return;
    var i: usize = frame.result_types.len;
    while (i > 0) {
        i -= 1;
        try popExpected(stack, frame, frame.result_types[i]);
    }
    if (!frame.unreachable_stack and stack.items.len != frame.start_height) {
        return error.StackHeightMismatch;
    }
}

fn memLoadResultType(op: u8) VerifyError!ValType {
    const table = comptime blk: {
        var t: [256]?ValType = @splat(null);
        for ([_]u8{ Op.i32_load, Op.i32_load8_s, Op.i32_load8_u, Op.i32_load16_s, Op.i32_load16_u }) |k| t[k] = .i32;
        for ([_]u8{ Op.i64_load, Op.i64_load8_s, Op.i64_load8_u, Op.i64_load16_s, Op.i64_load16_u, Op.i64_load32_s, Op.i64_load32_u }) |k| t[k] = .i64;
        t[Op.f32_load] = .f32;
        t[Op.f64_load] = .f64;
        break :blk t;
    };
    return table[op] orelse error.InvalidMemoryOpcode;
}

fn memStoreValueType(op: u8) VerifyError!ValType {
    const table = comptime blk: {
        var t: [256]?ValType = @splat(null);
        for ([_]u8{ Op.i32_store, Op.i32_store8, Op.i32_store16 }) |k| t[k] = .i32;
        for ([_]u8{ Op.i64_store, Op.i64_store8, Op.i64_store16, Op.i64_store32 }) |k| t[k] = .i64;
        t[Op.f32_store] = .f32;
        t[Op.f64_store] = .f64;
        break :blk t;
    };
    return table[op] orelse error.InvalidMemoryOpcode;
}

const i32_i32: []const ValType = &.{ .i32, .i32 };
const i64_i64: []const ValType = &.{ .i64, .i64 };
const f32_f32: []const ValType = &.{ .f32, .f32 };
const f64_f64: []const ValType = &.{ .f64, .f64 };

fn simpleOpcodeSig(op: u8) VerifyError!FuncSig {
    return switch (op) {
        0x45 => .{ .params = i32_slice, .results = i32_slice }, // i32.eqz
        0x46...0x4F => .{ .params = i32_i32, .results = i32_slice }, // i32 cmp
        0x50 => .{ .params = i64_slice, .results = i32_slice }, // i64.eqz
        0x51...0x5A => .{ .params = i64_i64, .results = i32_slice }, // i64 cmp
        0x5B...0x60 => .{ .params = f32_f32, .results = i32_slice }, // f32 cmp
        0x61...0x66 => .{ .params = f64_f64, .results = i32_slice }, // f64 cmp
        0x67...0x69 => .{ .params = i32_slice, .results = i32_slice }, // i32 unary
        0x6A...0x78 => .{ .params = i32_i32, .results = i32_slice }, // i32 binop
        0x79...0x7B => .{ .params = i64_slice, .results = i64_slice }, // i64 unary
        0x7C...0x8A => .{ .params = i64_i64, .results = i64_slice }, // i64 binop
        0x8B...0x91 => .{ .params = f32_slice, .results = f32_slice }, // f32 unary
        0x92...0x98 => .{ .params = f32_f32, .results = f32_slice }, // f32 binop
        0x99...0x9F => .{ .params = f64_slice, .results = f64_slice }, // f64 unary
        0xA0...0xA6 => .{ .params = f64_f64, .results = f64_slice }, // f64 binop
        0xA7 => .{ .params = i64_slice, .results = i32_slice }, // i32.wrap_i64
        0xA8...0xA9 => .{ .params = f32_slice, .results = i32_slice }, // i32.trunc_f32_{s,u}
        0xAA...0xAB => .{ .params = f64_slice, .results = i32_slice }, // i32.trunc_f64_{s,u}
        0xAC...0xAD => .{ .params = i32_slice, .results = i64_slice }, // i64.extend_i32_{s,u}
        0xAE...0xAF => .{ .params = f32_slice, .results = i64_slice }, // i64.trunc_f32_{s,u}
        0xB0...0xB1 => .{ .params = f64_slice, .results = i64_slice }, // i64.trunc_f64_{s,u}
        0xB2...0xB3 => .{ .params = i32_slice, .results = f32_slice }, // f32.convert_i32_{s,u}
        0xB4...0xB5 => .{ .params = i64_slice, .results = f32_slice }, // f32.convert_i64_{s,u}
        0xB6 => .{ .params = f64_slice, .results = f32_slice }, // f32.demote_f64
        0xB7...0xB8 => .{ .params = i32_slice, .results = f64_slice }, // f64.convert_i32_{s,u}
        0xB9...0xBA => .{ .params = i64_slice, .results = f64_slice }, // f64.convert_i64_{s,u}
        0xBB => .{ .params = f32_slice, .results = f64_slice }, // f64.promote_f32
        0xBC => .{ .params = f32_slice, .results = i32_slice }, // i32.reinterpret_f32
        0xBD => .{ .params = f64_slice, .results = i64_slice }, // i64.reinterpret_f64
        0xBE => .{ .params = i32_slice, .results = f32_slice }, // f32.reinterpret_i32
        0xBF => .{ .params = i64_slice, .results = f64_slice }, // f64.reinterpret_i64
        0xC0...0xC1 => .{ .params = i32_slice, .results = i32_slice }, // i32.extend{8,16}_s
        0xC2...0xC4 => .{ .params = i64_slice, .results = i64_slice }, // i64.extend{8,16,32}_s
        else => error.InvalidSimpleOpcode,
    };
}
