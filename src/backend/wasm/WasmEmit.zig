//! Binary bytecode encoder from certified `WasmIR.Func` to `CodeBuilder`.
//!
//! Emits minimal grouped local declarations, compact LEB128 operands for
//! non-relocated immediates, 5-byte padded LEB128 for relocated/padded deferred
//! operands, and zero-byte insertion markers for `.compact_signed` deferred
//! operands—recomputing every `import_relocations` and `deferred` `code_pos`.

const std = @import("std");
const Allocator = std.mem.Allocator;
const WasmIR = @import("WasmIR.zig");
const WasmModule = @import("WasmModule.zig");
const CodeBuilder = @import("CodeBuilder.zig");
const Op = WasmModule.Op;

/// Encode `func` directly into `out` (replacing its `preamble`, `code`,
/// `import_relocations`, `deferred`, `frame_bytes`, and `local_count`).
pub fn emitToCodeBuilder(allocator: Allocator, func: *const WasmIR.Func, out: *CodeBuilder) Allocator.Error!void {
    out.preamble.clearRetainingCapacity();
    out.code.clearRetainingCapacity();
    out.import_relocations.clearRetainingCapacity();
    out.deferred.clearRetainingCapacity();
    out.frame_bytes = func.frame_bytes;
    out.local_count = @intCast(func.local_types.items.len);

    // 1. Encode compact grouped local declarations (skipping `0..param_count`).
    try encodeLocalsPreamble(allocator, func, &out.preamble);

    // 2. Encode instruction stream with exact relocations and deferred operands.
    try out.code.ensureTotalCapacity(allocator, func.insts.items.len * 2 + 16);
    for (func.insts.items) |inst| {
        switch (inst) {
            .unreachable_op => try out.code.append(allocator, Op.@"unreachable"),
            .nop => {},
            .block => |bt| {
                try out.code.append(allocator, Op.block);
                try out.code.append(allocator, @backingInt(bt));
            },
            .loop => |bt| {
                try out.code.append(allocator, Op.loop_);
                try out.code.append(allocator, @backingInt(bt));
            },
            .if_then => |bt| {
                try out.code.append(allocator, Op.@"if");
                try out.code.append(allocator, @backingInt(bt));
            },
            .else_branch => try out.code.append(allocator, Op.@"else"),
            .end => try out.code.append(allocator, Op.end),
            .br => |depth| {
                try out.code.append(allocator, Op.br);
                try WasmModule.leb128WriteU32(allocator, &out.code, depth);
            },
            .br_if => |depth| {
                try out.code.append(allocator, Op.br_if);
                try WasmModule.leb128WriteU32(allocator, &out.code, depth);
            },
            .br_table => |span| {
                try out.code.append(allocator, Op.br_table);
                try WasmModule.leb128WriteU32(allocator, &out.code, span.target_count);
                for (func.brTableSlice(span)) |lbl| {
                    try WasmModule.leb128WriteU32(allocator, &out.code, lbl);
                }
            },
            .ret => try out.code.append(allocator, Op.@"return"),
            .call => |c| {
                try out.code.append(allocator, Op.call);
                const pos: u32 = @intCast(out.code.items.len);
                try emitU32Operand(allocator, out, pos, c.func_idx, c.reloc, c.deferred);
            },
            .call_indirect => |ci| {
                try out.code.append(allocator, Op.call_indirect);
                try WasmModule.leb128WriteU32(allocator, &out.code, ci.type_idx);
                const pos: u32 = @intCast(out.code.items.len);
                try emitU32Operand(allocator, out, pos, ci.table_idx, ci.table_reloc, ci.table_deferred);
            },
            .drop => try out.code.append(allocator, Op.drop),
            .select => try out.code.append(allocator, Op.select),
            .local_get => |idx| {
                try out.code.append(allocator, Op.local_get);
                try WasmModule.leb128WriteU32(allocator, &out.code, idx);
            },
            .local_set => |idx| {
                try out.code.append(allocator, Op.local_set);
                try WasmModule.leb128WriteU32(allocator, &out.code, idx);
            },
            .local_tee => |idx| {
                try out.code.append(allocator, Op.local_tee);
                try WasmModule.leb128WriteU32(allocator, &out.code, idx);
            },
            .global_get => |g| {
                try out.code.append(allocator, Op.global_get);
                const pos: u32 = @intCast(out.code.items.len);
                try emitU32Operand(allocator, out, pos, g.global_idx, g.reloc, g.deferred);
            },
            .global_set => |g| {
                try out.code.append(allocator, Op.global_set);
                const pos: u32 = @intCast(out.code.items.len);
                try emitU32Operand(allocator, out, pos, g.global_idx, g.reloc, g.deferred);
            },
            .mem_load => |m| {
                try out.code.append(allocator, m.opcode);
                try WasmModule.leb128WriteU32(allocator, &out.code, m.align_log2);
                try WasmModule.leb128WriteU32(allocator, &out.code, m.offset);
            },
            .mem_store => |m| {
                try out.code.append(allocator, m.opcode);
                try WasmModule.leb128WriteU32(allocator, &out.code, m.align_log2);
                try WasmModule.leb128WriteU32(allocator, &out.code, m.offset);
            },
            .memory_size => |m| {
                try out.code.append(allocator, Op.memory_size);
                try out.code.append(allocator, m);
            },
            .memory_grow => |m| {
                try out.code.append(allocator, Op.memory_grow);
                try out.code.append(allocator, m);
            },
            .i32_const => |c| {
                try out.code.append(allocator, Op.i32_const);
                const pos: u32 = @intCast(out.code.items.len);
                if (c.reloc) |r| {
                    try out.import_relocations.append(allocator, r.toCodeBuilder(pos));
                }
                if (c.deferred) |d| {
                    try out.addDeferred(allocator, d.toCodeBuilder(pos));
                    switch (d.form) {
                        .compact_signed => {},
                        .padded_signed => try writeI32Padded5(allocator, &out.code, c.value),
                        .padded_unsigned => try writeU32Padded5(allocator, &out.code, @bitCast(c.value)),
                    }
                } else if (c.reloc != null) {
                    try writeI32Padded5(allocator, &out.code, c.value);
                } else {
                    try WasmModule.leb128WriteI32(allocator, &out.code, c.value);
                }
            },
            .i64_const => |v| {
                try out.code.append(allocator, Op.i64_const);
                try WasmModule.leb128WriteI64(allocator, &out.code, v);
            },
            .f32_const => |bits| {
                try out.code.append(allocator, Op.f32_const);
                var buf: [4]u8 = undefined;
                std.mem.writeInt(u32, &buf, bits, .little);
                try out.code.appendSlice(allocator, &buf);
            },
            .f64_const => |bits| {
                try out.code.append(allocator, Op.f64_const);
                var buf: [8]u8 = undefined;
                std.mem.writeInt(u64, &buf, bits, .little);
                try out.code.appendSlice(allocator, &buf);
            },
            .simple => |op| try out.code.append(allocator, op),
            .prefixed => |p| {
                try out.code.append(allocator, p.prefix);
                try WasmModule.leb128WriteU32(allocator, &out.code, p.sub_opcode);
                try out.code.appendSlice(allocator, func.extraSlice(p));
            },
        }
    }
}

fn emitU32Operand(
    allocator: Allocator,
    out: *CodeBuilder,
    pos: u32,
    val: u32,
    reloc: ?WasmIR.RelocSpec,
    deferred: ?WasmIR.DeferredSpec,
) Allocator.Error!void {
    if (reloc) |r| {
        try out.import_relocations.append(allocator, r.toCodeBuilder(pos));
    }
    if (deferred) |d| {
        try out.addDeferred(allocator, d.toCodeBuilder(pos));
    }
    if (reloc != null or deferred != null) {
        try writeU32Padded5(allocator, &out.code, val);
    } else {
        try WasmModule.leb128WriteU32(allocator, &out.code, val);
    }
}

/// Write a fixed 5-byte unsigned LEB128 encoding (required for relocatable/padded operands).
pub fn writeU32Padded5(allocator: Allocator, out: *std.ArrayList(u8), value: u32) Allocator.Error!void {
    const buf = [5]u8{
        @as(u8, @truncate(value & 0x7F)) | 0x80,
        @as(u8, @truncate((value >> 7) & 0x7F)) | 0x80,
        @as(u8, @truncate((value >> 14) & 0x7F)) | 0x80,
        @as(u8, @truncate((value >> 21) & 0x7F)) | 0x80,
        @as(u8, @truncate((value >> 28) & 0x0F)),
    };
    try out.appendSlice(allocator, &buf);
}

/// Write a fixed 5-byte signed LEB128 encoding (required for relocatable/padded i32 operands).
pub fn writeI32Padded5(allocator: Allocator, out: *std.ArrayList(u8), value: i32) Allocator.Error!void {
    var v = value;
    var buf: [5]u8 = undefined;
    for (0..4) |i| {
        buf[i] = @as(u8, @truncate(@as(u32, @bitCast(v)) & 0x7F)) | 0x80;
        v >>= 7;
    }
    buf[4] = @as(u8, @truncate(@as(u32, @bitCast(v)) & 0x7F));
    try out.appendSlice(allocator, &buf);
}

fn encodeLocalsPreamble(allocator: Allocator, func: *const WasmIR.Func, preamble: *std.ArrayList(u8)) Allocator.Error!void {
    if (func.local_types.items.len <= func.param_count) {
        try WasmModule.leb128WriteU32(allocator, preamble, 0);
        return;
    }
    const decls = func.local_types.items[func.param_count..];
    var group_count: u32 = 0;
    var i: usize = 0;
    while (i < decls.len) {
        const vt = decls[i];
        var cnt: u32 = 1;
        while (i + cnt < decls.len and decls[i + cnt] == vt) cnt += 1;
        group_count += 1;
        i += cnt;
    }
    try WasmModule.leb128WriteU32(allocator, preamble, group_count);
    i = 0;
    while (i < decls.len) {
        const vt = decls[i];
        var cnt: u32 = 1;
        while (i + cnt < decls.len and decls[i + cnt] == vt) cnt += 1;
        try WasmModule.leb128WriteU32(allocator, preamble, cnt);
        try preamble.append(allocator, @backingInt(vt));
        i += cnt;
    }
}
