//! Typed virtual-local structured WebAssembly IR (`WasmIR`).
//!
//! `WasmIR.Func` represents one WebAssembly function body with explicit typed
//! locals (`local_types`), structured control flow (`block`/`loop`/`if`/`else`/`end`),
//! and instruction-attached relocations and deferred entity operands.
//! Because relocations and deferred operands ride on the instructions that own
//! them rather than raw byte offsets, `WasmOpt` passes can freely fold, forward,
//! coalesce, reorder, renumber locals, and eliminate dead instructions or frames
//! while `WasmEmit` re-encodes compact LEB128 bytecode and exact relocations.

const std = @import("std");
const Allocator = std.mem.Allocator;
const WasmModule = @import("WasmModule.zig");
const WasmLinking = @import("WasmLinking.zig");
const CodeBuilder = @import("CodeBuilder.zig");
const index_types = @import("index_types.zig");
const Op = WasmModule.Op;
const ValType = WasmModule.ValType;
const BlockType = WasmModule.BlockType;
const SymbolIndex = index_types.SymbolIndex;

/// Relocation attached directly to an instruction operand (code offset recomputed on emit).
pub const RelocSpec = union(enum) {
    index: struct {
        type_id: WasmLinking.IndexRelocType,
        symbol_index: SymbolIndex,
    },
    offset: struct {
        type_id: WasmLinking.OffsetRelocType,
        symbol_index: SymbolIndex,
        addend: i32,
    },

    /// Convert a `CodeBuilder.Relocation` (dropping its byte offset).
    pub fn fromCodeBuilder(r: CodeBuilder.Relocation) RelocSpec {
        return switch (r) {
            .index => |i| .{ .index = .{ .type_id = i.type_id, .symbol_index = i.symbol_index } },
            .offset => |o| .{ .offset = .{ .type_id = o.type_id, .symbol_index = o.symbol_index, .addend = o.addend } },
        };
    }

    /// Convert back to a `CodeBuilder.Relocation` at `code_pos`.
    pub fn toCodeBuilder(self: RelocSpec, code_pos: u32) CodeBuilder.Relocation {
        return switch (self) {
            .index => |i| .{ .index = .{ .type_id = i.type_id, .code_pos = code_pos, .symbol_index = i.symbol_index } },
            .offset => |o| .{ .offset = .{ .type_id = o.type_id, .code_pos = code_pos, .symbol_index = o.symbol_index, .addend = o.addend } },
        };
    }
};

/// Deferred entity operand attached directly to an instruction (code offset recomputed on emit).
pub const DeferredSpec = struct {
    ref: u32,
    addend: i32 = 0,
    form: CodeBuilder.Deferred.Form,

    /// Convert a `CodeBuilder.Deferred` (dropping its byte offset).
    pub fn fromCodeBuilder(d: CodeBuilder.Deferred) DeferredSpec {
        return .{ .ref = d.ref, .addend = d.addend, .form = d.form };
    }

    /// Convert back to a `CodeBuilder.Deferred` at `code_pos`.
    pub fn toCodeBuilder(self: DeferredSpec, code_pos: u32) CodeBuilder.Deferred {
        return .{ .code_pos = code_pos, .ref = self.ref, .addend = self.addend, .form = self.form };
    }
};

/// Span into `Func.br_table_targets` (targets followed by default target as last element).
pub const BrTableSpan = struct {
    start: u32,
    /// Number of explicit table entries (excluding the mandatory trailing default label).
    target_count: u32,
};

/// Direct call instruction payload with optional relocation and deferred entity.
pub const CallOp = struct {
    func_idx: u32,
    reloc: ?RelocSpec = null,
    deferred: ?DeferredSpec = null,
};

/// Indirect call instruction payload with optional table relocation.
pub const CallIndirectOp = struct {
    type_idx: u32,
    table_idx: u32,
    table_reloc: ?RelocSpec = null,
    table_deferred: ?DeferredSpec = null,
};

/// Global access payload (`global.get` / `global.set`) with optional relocation/deferred entity.
pub const GlobalOp = struct {
    global_idx: u32,
    reloc: ?RelocSpec = null,
    deferred: ?DeferredSpec = null,
};

/// `i32.const` payload with optional relocation/deferred entity (including zero-byte `compact_signed`).
pub const I32ConstOp = struct {
    value: i32,
    reloc: ?RelocSpec = null,
    deferred: ?DeferredSpec = null,
};

/// Linear memory load/store operand (`opcode` is `0x28..0x3E`).
pub const MemOp = struct {
    opcode: u8,
    align_log2: u32,
    offset: u32,
};

/// Prefixed `0xFC` (misc / bulk-memory / saturating trunc) or `0xFD` (SIMD128) raw payload.
pub const PrefixedOp = struct {
    prefix: u8,
    sub_opcode: u32,
    extra_start: u32,
    extra_len: u32,
};

/// One typed structured WebAssembly IR instruction.
pub const Inst = union(enum) {
    unreachable_op,
    nop,
    block: BlockType,
    loop: BlockType,
    if_then: BlockType,
    else_branch,
    end,
    br: u32,
    br_if: u32,
    br_table: BrTableSpan,
    ret,
    call: CallOp,
    call_indirect: CallIndirectOp,
    drop,
    select,
    local_get: u32,
    local_set: u32,
    local_tee: u32,
    global_get: GlobalOp,
    global_set: GlobalOp,
    mem_load: MemOp,
    mem_store: MemOp,
    memory_size: u8,
    memory_grow: u8,
    i32_const: I32ConstOp,
    i64_const: i64,
    f32_const: u32,
    f64_const: u64,
    /// Any zero-immediate single-byte Wasm instruction (`0x45..0xC4`).
    simple: u8,
    /// Any `0xFC` (bulk memory / saturating trunc) or `0xFD` (SIMD128) instruction.
    prefixed: PrefixedOp,

    /// Whether this instruction is a pure 1-byte `i32` comparison returning `{0, 1}`.
    pub fn isI32BoolCmp(self: Inst) bool {
        if (self != .simple) return false;
        const table = comptime blk: {
            var t: [256]bool = @splat(false);
            for ([_]u8{
                Op.i32_eqz, Op.i32_eq, Op.i32_ne, Op.i32_lt_s, Op.i32_lt_u, Op.i32_gt_s, Op.i32_gt_u, Op.i32_le_s, Op.i32_le_u, Op.i32_ge_s, Op.i32_ge_u,
                Op.i64_eqz, Op.i64_eq, Op.i64_ne, Op.i64_lt_s, Op.i64_lt_u, Op.i64_gt_s, Op.i64_gt_u, Op.i64_le_s, Op.i64_le_u, Op.i64_ge_s, Op.i64_ge_u,
                Op.f32_eq,  Op.f32_ne, Op.f32_lt, Op.f32_gt,   Op.f32_le,   Op.f32_ge,   Op.f64_eq,   Op.f64_ne,   Op.f64_lt,   Op.f64_gt,   Op.f64_le,
                Op.f64_ge,
            }) |k| t[k] = true;
            break :blk t;
        };
        return table[self.simple];
    }

    /// Invert an integer comparison opcode (`i32.eq <-> i32.ne`, `lt_u <-> ge_u`, etc.).
    /// Float comparisons are NOT inverted because NaN breaks complementation.
    pub fn invertIntCmpOpcode(op: u8) ?u8 {
        const table = comptime blk: {
            var t: [256]?u8 = @splat(null);
            t[Op.i32_eq] = Op.i32_ne;
            t[Op.i32_ne] = Op.i32_eq;
            t[Op.i32_lt_s] = Op.i32_ge_s;
            t[Op.i32_ge_s] = Op.i32_lt_s;
            t[Op.i32_lt_u] = Op.i32_ge_u;
            t[Op.i32_ge_u] = Op.i32_lt_u;
            t[Op.i32_gt_s] = Op.i32_le_s;
            t[Op.i32_le_s] = Op.i32_gt_s;
            t[Op.i32_gt_u] = Op.i32_le_u;
            t[Op.i32_le_u] = Op.i32_gt_u;
            t[Op.i64_eq] = Op.i64_ne;
            t[Op.i64_ne] = Op.i64_eq;
            t[Op.i64_lt_s] = Op.i64_ge_s;
            t[Op.i64_ge_s] = Op.i64_lt_s;
            t[Op.i64_lt_u] = Op.i64_ge_u;
            t[Op.i64_ge_u] = Op.i64_lt_u;
            t[Op.i64_gt_s] = Op.i64_le_s;
            t[Op.i64_le_s] = Op.i64_gt_s;
            t[Op.i64_gt_u] = Op.i64_le_u;
            t[Op.i64_le_u] = Op.i64_gt_u;
            break :blk t;
        };
        return table[op];
    }

    /// Whether this instruction is a pure value-pushing leaf (pops 0, pushes 1, never traps, no side effects).
    pub fn isPureZeroPopPush(self: Inst) bool {
        return switch (self) {
            .local_get, .i32_const, .i64_const, .f32_const, .f64_const => true,
            .unreachable_op,
            .nop,
            .block,
            .loop,
            .if_then,
            .else_branch,
            .end,
            .br,
            .br_if,
            .br_table,
            .ret,
            .call,
            .call_indirect,
            .drop,
            .select,
            .local_set,
            .local_tee,
            .global_get,
            .global_set,
            .mem_load,
            .mem_store,
            .memory_size,
            .memory_grow,
            .simple,
            .prefixed,
            => false,
        };
    }

    /// Natural alignment log2 (maximum legal `align_log2`) for a memory opcode `0x28..0x3E`.
    pub fn memNaturalAlignLog2(op: u8) u32 {
        const table = comptime blk: {
            var t: [256]?u32 = @splat(null);
            for ([_]u8{ Op.i32_load8_s, Op.i32_load8_u, Op.i64_load8_s, Op.i64_load8_u, Op.i32_store8, Op.i64_store8 }) |k| t[k] = 0;
            for ([_]u8{ Op.i32_load16_s, Op.i32_load16_u, Op.i64_load16_s, Op.i64_load16_u, Op.i32_store16, Op.i64_store16 }) |k| t[k] = 1;
            for ([_]u8{ Op.i32_load, Op.f32_load, Op.i64_load32_s, Op.i64_load32_u, Op.i32_store, Op.f32_store, Op.i64_store32 }) |k| t[k] = 2;
            for ([_]u8{ Op.i64_load, Op.f64_load, Op.i64_store, Op.f64_store }) |k| t[k] = 3;
            break :blk t;
        };
        return table[op] orelse unreachable; // mem_load/mem_store only construct opcodes in 0x28..0x3E
    }
};

/// One disjoint persistent shadow-stack slot `[start, start + size)` allocated by `WasmCodeGen`.
pub const FrameSlot = struct {
    start: i32,
    size: u32,
};

/// A single WebAssembly function in typed virtual-local structured `WasmIR`.
pub const Func = struct {
    allocator: Allocator,
    /// Function parameter types (prefix of `local_types[0..param_count]`).
    param_count: u32,
    /// Function result types.
    result_types: std.ArrayList(ValType),
    /// All locals: `local_types[0..param_count]` are parameters; `local_types[param_count..]` are declared locals.
    local_types: std.ArrayList(ValType),
    /// Flat structured instruction stream (ends with the function-closing `.end` instruction).
    insts: std.ArrayList(Inst),
    /// Concatenated `br_table` label indices (each span has `target_count + 1` u32 entries).
    br_table_targets: std.ArrayList(u32),
    /// Raw immediate bytes for `0xFC` / `0xFD` prefixed instructions.
    extra_bytes: std.ArrayList(u8),
    /// Shadow-stack frame bytes reserved by this function's prologue (preserved on `CodeBuilder`).
    frame_bytes: u32 = 0,
    /// Explicit disjoint persistent frame slots allocated by `WasmCodeGen` (non-owning slice).
    frame_slots: []const FrameSlot = &.{},

    /// Initialize an empty `WasmIR.Func`.
    pub fn init(allocator: Allocator, param_types: []const ValType, result_types: []const ValType) Allocator.Error!Func {
        var f: Func = .{
            .allocator = allocator,
            .param_count = @intCast(param_types.len),
            .result_types = .empty,
            .local_types = .empty,
            .insts = .empty,
            .br_table_targets = .empty,
            .extra_bytes = .empty,
        };
        errdefer f.deinit();
        try f.result_types.appendSlice(allocator, result_types);
        try f.local_types.appendSlice(allocator, param_types);
        return f;
    }

    /// Release all owned buffers.
    pub fn deinit(self: *Func) void {
        self.result_types.deinit(self.allocator);
        self.local_types.deinit(self.allocator);
        self.insts.deinit(self.allocator);
        self.br_table_targets.deinit(self.allocator);
        self.extra_bytes.deinit(self.allocator);
    }

    /// Allocate a new typed virtual local and return its index.
    pub fn newLocal(self: *Func, vt: ValType) Allocator.Error!u32 {
        const idx: u32 = @intCast(self.local_types.items.len);
        try self.local_types.append(self.allocator, vt);
        return idx;
    }

    /// Append one instruction to the stream.
    pub fn append(self: *Func, inst: Inst) Allocator.Error!void {
        try self.insts.append(self.allocator, inst);
    }

    /// Slice of `br_table` labels (`target_count` entries + 1 trailing default entry).
    pub fn brTableSlice(self: *const Func, span: BrTableSpan) []const u32 {
        return self.br_table_targets.items[span.start .. span.start + span.target_count + 1];
    }

    /// Slice of raw immediate bytes for a prefixed instruction.
    pub fn extraSlice(self: *const Func, op: PrefixedOp) []const u8 {
        return self.extra_bytes.items[op.extra_start .. op.extra_start + op.extra_len];
    }
};

/// Errors possible when decoding a `CodeBuilder` into `WasmIR.Func`.
pub const DecodeError = Allocator.Error || error{InvalidWasmBytecode};

/// Losslessly decode a `CodeBuilder` (including all relocations and deferred operands) into `WasmIR.Func`.
pub fn fromCodeBuilder(
    allocator: Allocator,
    cb: *const CodeBuilder,
    param_types: []const ValType,
    result_types: []const ValType,
) DecodeError!Func {
    var func = try Func.init(allocator, param_types, result_types);
    errdefer func.deinit();
    func.frame_bytes = cb.frame_bytes;

    // 1. Decode local declarations from `cb.preamble`.
    if (cb.preamble.items.len > 0) {
        var p_pos: usize = 0;
        const group_count = try readU32(cb.preamble.items, &p_pos);
        for (0..group_count) |_| {
            const count = try readU32(cb.preamble.items, &p_pos);
            if (p_pos >= cb.preamble.items.len) return error.InvalidWasmBytecode;
            const vt = try valTypeFromByte(cb.preamble.items[p_pos]);
            p_pos += 1;
            try func.local_types.ensureUnusedCapacity(allocator, count);
            for (0..count) |_| {
                func.local_types.appendAssumeCapacity(vt);
            }
        }
    }

    // 2. Sort copies of relocations and deferred operands by `code_pos` for O(1) cursor lookup.
    const relocs = try allocator.dupe(CodeBuilder.Relocation, cb.import_relocations.items);
    defer allocator.free(relocs);
    std.mem.sort(CodeBuilder.Relocation, relocs, {}, struct {
        fn lessThan(_: void, a: CodeBuilder.Relocation, b: CodeBuilder.Relocation) bool {
            const pa = switch (a) {
                .index => |i| i.code_pos,
                .offset => |o| o.code_pos,
            };
            const pb = switch (b) {
                .index => |i| i.code_pos,
                .offset => |o| o.code_pos,
            };
            return pa < pb;
        }
    }.lessThan);
    var r_idx: usize = 0;

    const deferreds = try allocator.dupe(CodeBuilder.Deferred, cb.deferred.items);
    defer allocator.free(deferreds);
    std.mem.sort(CodeBuilder.Deferred, deferreds, {}, struct {
        fn lessThan(_: void, a: CodeBuilder.Deferred, b: CodeBuilder.Deferred) bool {
            return a.code_pos < b.code_pos;
        }
    }.lessThan);
    var d_idx: usize = 0;

    const takeRelocAt = struct {
        fn take(list: []const CodeBuilder.Relocation, idx: *usize, pos: usize) ?RelocSpec {
            if (idx.* >= list.len) return null;
            const p = switch (list[idx.*]) {
                .index => |i| i.code_pos,
                .offset => |o| o.code_pos,
            };
            if (p != pos) return null;
            const spec = RelocSpec.fromCodeBuilder(list[idx.*]);
            idx.* += 1;
            return spec;
        }
    }.take;

    const takeDeferredAt = struct {
        fn take(list: []const CodeBuilder.Deferred, idx: *usize, pos: usize) ?DeferredSpec {
            if (idx.* >= list.len) return null;
            if (list[idx.*].code_pos != pos) return null;
            const spec = DeferredSpec.fromCodeBuilder(list[idx.*]);
            idx.* += 1;
            return spec;
        }
    }.take;

    // 3. Decode instruction stream from `cb.code`.
    const bytes = cb.code.items;
    var pos: usize = 0;
    try func.insts.ensureTotalCapacity(allocator, bytes.len / 2 + 16);

    while (pos < bytes.len) {
        const op = bytes[pos];
        pos += 1;
        switch (op) {
            Op.@"unreachable" => try func.append(.unreachable_op),
            Op.nop => try func.append(.nop),
            Op.block => try func.append(.{ .block = try readBlockType(bytes, &pos) }),
            Op.loop_ => try func.append(.{ .loop = try readBlockType(bytes, &pos) }),
            Op.@"if" => try func.append(.{ .if_then = try readBlockType(bytes, &pos) }),
            Op.@"else" => try func.append(.else_branch),
            Op.end => try func.append(.end),
            Op.br => try func.append(.{ .br = try readU32(bytes, &pos) }),
            Op.br_if => try func.append(.{ .br_if = try readU32(bytes, &pos) }),
            Op.br_table => {
                const count = try readU32(bytes, &pos);
                const start: u32 = @intCast(func.br_table_targets.items.len);
                try func.br_table_targets.ensureUnusedCapacity(allocator, count + 1);
                for (0..count + 1) |_| {
                    func.br_table_targets.appendAssumeCapacity(try readU32(bytes, &pos));
                }
                try func.append(.{ .br_table = .{ .start = start, .target_count = count } });
            },
            Op.@"return" => try func.append(.ret),
            Op.call => {
                const reloc = takeRelocAt(relocs, &r_idx, pos);
                const def = takeDeferredAt(deferreds, &d_idx, pos);
                const fidx = try readU32(bytes, &pos);
                try func.append(.{ .call = .{ .func_idx = fidx, .reloc = reloc, .deferred = def } });
            },
            Op.call_indirect => {
                const type_idx = try readU32(bytes, &pos);
                const reloc = takeRelocAt(relocs, &r_idx, pos);
                const def = takeDeferredAt(deferreds, &d_idx, pos);
                const table_idx = try readU32(bytes, &pos);
                try func.append(.{ .call_indirect = .{
                    .type_idx = type_idx,
                    .table_idx = table_idx,
                    .table_reloc = reloc,
                    .table_deferred = def,
                } });
            },
            Op.drop => try func.append(.drop),
            Op.select => try func.append(.select),
            Op.local_get => try func.append(.{ .local_get = try readU32(bytes, &pos) }),
            Op.local_set => try func.append(.{ .local_set = try readU32(bytes, &pos) }),
            Op.local_tee => try func.append(.{ .local_tee = try readU32(bytes, &pos) }),
            Op.global_get => {
                const reloc = takeRelocAt(relocs, &r_idx, pos);
                const def = takeDeferredAt(deferreds, &d_idx, pos);
                const gidx = try readU32(bytes, &pos);
                try func.append(.{ .global_get = .{ .global_idx = gidx, .reloc = reloc, .deferred = def } });
            },
            Op.global_set => {
                const reloc = takeRelocAt(relocs, &r_idx, pos);
                const def = takeDeferredAt(deferreds, &d_idx, pos);
                const gidx = try readU32(bytes, &pos);
                try func.append(.{ .global_set = .{ .global_idx = gidx, .reloc = reloc, .deferred = def } });
            },
            Op.i32_load,
            Op.i64_load,
            Op.f32_load,
            Op.f64_load,
            Op.i32_load8_s,
            Op.i32_load8_u,
            Op.i32_load16_s,
            Op.i32_load16_u,
            Op.i64_load8_s,
            Op.i64_load8_u,
            Op.i64_load16_s,
            Op.i64_load16_u,
            Op.i64_load32_s,
            Op.i64_load32_u,
            => {
                const align_log2 = try readU32(bytes, &pos);
                const offset = try readU32(bytes, &pos);
                try func.append(.{ .mem_load = .{ .opcode = op, .align_log2 = align_log2, .offset = offset } });
            },
            Op.i32_store,
            Op.i64_store,
            Op.f32_store,
            Op.f64_store,
            Op.i32_store8,
            Op.i32_store16,
            Op.i64_store8,
            Op.i64_store16,
            Op.i64_store32,
            => {
                const align_log2 = try readU32(bytes, &pos);
                const offset = try readU32(bytes, &pos);
                try func.append(.{ .mem_store = .{ .opcode = op, .align_log2 = align_log2, .offset = offset } });
            },
            Op.memory_size => {
                if (pos >= bytes.len) return error.InvalidWasmBytecode;
                const mem_idx = bytes[pos];
                pos += 1;
                try func.append(.{ .memory_size = mem_idx });
            },
            Op.memory_grow => {
                if (pos >= bytes.len) return error.InvalidWasmBytecode;
                const mem_idx = bytes[pos];
                pos += 1;
                try func.append(.{ .memory_grow = mem_idx });
            },
            Op.i32_const => {
                const reloc = takeRelocAt(relocs, &r_idx, pos);
                const def = takeDeferredAt(deferreds, &d_idx, pos);
                const val: i32 = if (def != null and def.?.form == .compact_signed)
                    // `compact_signed` reserves zero bytes in `cb.code`; bytes are inserted at resolution time.
                    0
                else
                    try readI32(bytes, &pos);
                try func.append(.{ .i32_const = .{ .value = val, .reloc = reloc, .deferred = def } });
            },
            Op.i64_const => try func.append(.{ .i64_const = try readI64(bytes, &pos) }),
            Op.f32_const => {
                if (pos + 4 > bytes.len) return error.InvalidWasmBytecode;
                const bits = std.mem.readInt(u32, bytes[pos..][0..4], .little);
                pos += 4;
                try func.append(.{ .f32_const = bits });
            },
            Op.f64_const => {
                if (pos + 8 > bytes.len) return error.InvalidWasmBytecode;
                const bits = std.mem.readInt(u64, bytes[pos..][0..8], .little);
                pos += 8;
                try func.append(.{ .f64_const = bits });
            },
            Op.misc_prefix => {
                const sub = try readU32(bytes, &pos);
                const extra_start: u32 = @intCast(func.extra_bytes.items.len);
                const imm_start = pos;
                switch (sub) {
                    0...7 => {}, // saturating float-to-int truncations: 0 immediates
                    Op.memory_copy => {
                        if (pos + 2 > bytes.len) return error.InvalidWasmBytecode;
                        pos += 2;
                    },
                    Op.memory_fill => {
                        if (pos + 1 > bytes.len) return error.InvalidWasmBytecode;
                        pos += 1;
                    },
                    else => return error.InvalidWasmBytecode,
                }
                try func.extra_bytes.appendSlice(allocator, bytes[imm_start..pos]);
                try func.append(.{ .prefixed = .{
                    .prefix = Op.misc_prefix,
                    .sub_opcode = sub,
                    .extra_start = extra_start,
                    .extra_len = @intCast(pos - imm_start),
                } });
            },
            Op.simd_prefix => {
                const sub = try readU32(bytes, &pos);
                const extra_start: u32 = @intCast(func.extra_bytes.items.len);
                const imm_start = pos;
                try skipSimdImmediates(sub, bytes, &pos);
                try func.extra_bytes.appendSlice(allocator, bytes[imm_start..pos]);
                try func.append(.{ .prefixed = .{
                    .prefix = Op.simd_prefix,
                    .sub_opcode = sub,
                    .extra_start = extra_start,
                    .extra_len = @intCast(pos - imm_start),
                } });
            },
            0x45...0xC4 => try func.append(.{ .simple = op }),
            else => return error.InvalidWasmBytecode,
        }
    }

    if (r_idx != relocs.len or d_idx != deferreds.len) return error.InvalidWasmBytecode;
    return func;
}

fn valTypeFromByte(b: u8) DecodeError!ValType {
    return switch (b) {
        0x7F => .i32,
        0x7E => .i64,
        0x7D => .f32,
        0x7C => .f64,
        0x7B => .v128,
        else => error.InvalidWasmBytecode,
    };
}

fn readBlockType(bytes: []const u8, pos: *usize) DecodeError!BlockType {
    if (pos.* >= bytes.len) return error.InvalidWasmBytecode;
    const b = bytes[pos.*];
    pos.* += 1;
    return switch (b) {
        0x40 => .void,
        0x7F => .i32,
        0x7E => .i64,
        0x7D => .f32,
        0x7C => .f64,
        0x7B => .v128,
        else => error.InvalidWasmBytecode,
    };
}

fn readU32(bytes: []const u8, pos: *usize) DecodeError!u32 {
    var result: u32 = 0;
    var shift: u6 = 0;
    while (true) {
        if (pos.* >= bytes.len or shift >= 35) return error.InvalidWasmBytecode;
        const b = bytes[pos.*];
        pos.* += 1;
        result |= @as(u32, b & 0x7F) << @intCast(shift);
        if ((b & 0x80) == 0) return result;
        shift += 7;
    }
}

fn readI32(bytes: []const u8, pos: *usize) DecodeError!i32 {
    var result: u32 = 0;
    var shift: u6 = 0;
    while (true) {
        if (pos.* >= bytes.len or shift >= 35) return error.InvalidWasmBytecode;
        const b = bytes[pos.*];
        pos.* += 1;
        result |= @as(u32, b & 0x7F) << @intCast(shift);
        shift += 7;
        if ((b & 0x80) == 0) {
            if (shift < 32 and (b & 0x40) != 0) {
                result |= @as(u32, std.math.maxInt(u32)) << @intCast(shift);
            }
            return @bitCast(result);
        }
    }
}

fn readI64(bytes: []const u8, pos: *usize) DecodeError!i64 {
    var result: u64 = 0;
    var shift: u7 = 0;
    while (true) {
        if (pos.* >= bytes.len or shift >= 70) return error.InvalidWasmBytecode;
        const b = bytes[pos.*];
        pos.* += 1;
        result |= @as(u64, b & 0x7F) << @intCast(shift);
        shift += 7;
        if ((b & 0x80) == 0) {
            if (shift < 64 and (b & 0x40) != 0) {
                result |= @as(u64, std.math.maxInt(u64)) << @intCast(shift);
            }
            return @bitCast(result);
        }
    }
}

fn skipSimdImmediates(sub: u32, bytes: []const u8, pos: *usize) DecodeError!void {
    switch (sub) {
        // v128.load* / v128.store (memarg: align + offset)
        0x00...0x0B, 0x5C, 0x5D => {
            _ = try readU32(bytes, pos);
            _ = try readU32(bytes, pos);
        },
        // v128.const / i8x16.shuffle (16 raw bytes)
        0x0C, 0x0D => {
            if (pos.* + 16 > bytes.len) return error.InvalidWasmBytecode;
            pos.* += 16;
        },
        // extract_lane / replace_lane (1 lane-index byte)
        0x15...0x22 => {
            if (pos.* + 1 > bytes.len) return error.InvalidWasmBytecode;
            pos.* += 1;
        },
        // v128.load*_lane / v128.store*_lane (memarg + 1 lane byte)
        0x54...0x5B => {
            _ = try readU32(bytes, pos);
            _ = try readU32(bytes, pos);
            if (pos.* + 1 > bytes.len) return error.InvalidWasmBytecode;
            pos.* += 1;
        },
        // All remaining SIMD128 ALU/splat/shuffle/bitselect/conversion opcodes have 0 immediates.
        else => {},
    }
}
