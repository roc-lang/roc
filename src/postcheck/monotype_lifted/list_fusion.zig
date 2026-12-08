//! Exact, crash-preserving List pipeline fusion (deforestation) over
//! `monotype_lifted` IR.
//!
//! Fuses single-use, pure, acyclic chains of `Builtin.List` combinators
//! (`keep_if`, `drop_if`, `map` feeding `fold`, `count_if`, `any`, `all`,
//! `len`, `map`, `keep_if`, `drop_if`) into a single counted `loop_` over the
//! root list, eliminating intermediate list allocations.
//!
//! Soundness & exact crash-ordering contract:
//! - Only pure, terminating (loop-free, recursion-free), `dbg`/`expect`-free,
//!   concrete callbacks (including capture-resolved `fn_ref`s) participate.
//! - Short-circuiting (`any`, `all`) and dropping (`map |> len`) consumers
//!   require every skipped preceding stage to be `.total`.
//! - When a stage `m > 0` may trap and at least one preceding stage `0..m-1`
//!   may also trap, every trap site in stage `m` is guarded so the hot path
//!   executes the non-trapping op (fusing with `OverflowFusion` in backends),
//!   and the cold trap arm calls an out-of-line `is_cold` drain helper that
//!   evaluates stages `0..m-1` on `idx + 1 .. len - 1` in strict stage order
//!   before firing stage `m`'s exact original crash. Thus both non-crashing
//!   values and first-crash error messages/locations are bit-for-bit preserved.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");

const Ast = @import("ast.zig");
const BodyCopy = @import("body_copy.zig");
const Lift = @import("lift.zig");
const Common = @import("../common.zig");
const Mono = @import("../monotype/ast.zig");
const Type = @import("../monotype/type.zig");

const Allocator = std.mem.Allocator;
const BuiltinListOp = base.BuiltinListOp;
const GuardedList = collections.GuardedList;
const names = check.CheckedNames;

/// Summary statistics from one `ListFusion.run` pass.
pub const Stats = struct {
    /// Number of multi-stage list pipelines fused into a single loop.
    fused_chains: u32 = 0,
    /// Number of intermediate producer stages eliminated.
    eliminated_stages: u32 = 0,
};

/// Fast O(fns) pre-check: true iff the program contains any fusible `Builtin.List`
/// producer or root generator specialization.
pub fn hasCandidateCombinators(program: *const Ast.Program) bool {
    const fn_count = program.fnCount();
    for (0..fn_count) |index| {
        const fn_ = program.getFnAt(index);
        if (fn_.source) |src| {
            const op = src.builtinListOp();
            if (op.isProducer() or op.isRootProducer()) return true;
        }
    }
    return false;
}

/// Fuse eligible single-use `Builtin.List` pipelines across `program`.
pub fn run(allocator: Allocator, program: *Ast.Program) Allocator.Error!Stats {
    var stats: Stats = .{};
    if (!hasCandidateCombinators(program)) return stats;

    const u64_ty = findPrimitiveType(program, .u64) orelse return stats;
    const prim_bool_ty = findBoolType(program) orelse return stats;

    var ctx = Context{
        .allocator = allocator,
        .program = program,
        .symbols = .{ .next = program.next_symbol },
        .u64_ty = u64_ty,
        .prim_bool_ty = prim_bool_ty,
    };
    defer ctx.deinit();

    const orig_fn_count = program.fnCount();
    for (0..orig_fn_count) |fn_index| {
        const fn_id: Ast.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(fn_index))));
        const fn_ = program.getFn(fn_id);
        if (fn_.source) |src| {
            if (src.builtinListOp() != .none) continue;
        }
        const body_expr = switch (fn_.body) {
            .roc => |expr_id| expr_id,
            .hosted => continue,
        };
        const fn_stats = try ctx.fuseInFunction(fn_id, body_expr);
        stats.fused_chains += fn_stats.fused_chains;
        stats.eliminated_stages += fn_stats.eliminated_stages;
    }

    if (stats.fused_chains > 0) {
        program.next_symbol = ctx.symbols.next;
        try Lift.recomputeCaptures(allocator, program);
    }

    return stats;
}

fn findBoolType(program: *const Ast.Program) ?Type.TypeId {
    const type_count = program.types.types.len();
    var prim_fallback: ?Type.TypeId = null;
    for (0..type_count) |idx| {
        const ty: Type.TypeId = @fromBackingInt(@intCast(@as(u32, @intCast(idx))));
        switch (program.types.get(ty)) {
            .named => |n| {
                if (n.builtin_owner.get()) |owner| {
                    if (owner == .bool) return ty;
                }
            },
            .primitive => |p| if (p == .bool) {
                prim_fallback = ty;
            },
            .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .erased => {},
        }
    }
    return prim_fallback;
}

fn findPrimitiveType(program: *const Ast.Program, prim: Type.Primitive) ?Type.TypeId {
    const type_count = program.types.types.len();
    for (0..type_count) |idx| {
        const ty: Type.TypeId = @fromBackingInt(@intCast(@as(u32, @intCast(idx))));
        switch (program.types.get(ty)) {
            .primitive => |p| if (p == prim) return ty,
            .named, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .erased => {},
        }
    }
    return null;
}

fn intLiteralValue(val: u64) can.CIR.IntValue {
    const wide: u128 = val;
    return .{
        .bytes = @bitCast(wide),
        .kind = .u128,
    };
}

fn signedIntMinValue(prim: Type.Primitive) ?can.CIR.IntValue {
    const val: i128 = switch (prim) {
        .i8 => std.math.minInt(i8),
        .i16 => std.math.minInt(i16),
        .i32 => std.math.minInt(i32),
        .i64 => std.math.minInt(i64),
        .i128 => std.math.minInt(i128),
        .bool, .str, .u8, .u16, .u32, .u64, .u128, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => return null,
    };
    return .{ .bytes = @bitCast(val), .kind = .i128 };
}

fn signedIntNegOneValue() can.CIR.IntValue {
    const val: i128 = -1;
    return .{ .bytes = @bitCast(val), .kind = .i128 };
}

fn isIntegerPrimitive(prim: Type.Primitive) bool {
    return switch (prim) {
        .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128 => true,
        .bool, .str, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => false,
    };
}

fn isSignedIntPrimitive(prim: Type.Primitive) bool {
    return switch (prim) {
        .i8, .i16, .i32, .i64, .i128 => true,
        .bool, .str, .u8, .u16, .u32, .u64, .u128, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => false,
    };
}

fn isFloatPrimitive(prim: Type.Primitive) bool {
    return prim == .f32 or prim == .f64;
}

fn unwrapNamedBacking(program: *const Ast.Program, ty: Type.TypeId) Type.TypeId {
    var cur = ty;
    var depth: u32 = 0;
    while (depth < 32) : (depth += 1) {
        switch (program.types.get(cur)) {
            .named => |n| {
                if (n.backing.get()) |b| {
                    cur = b.ty;
                    continue;
                }
                return cur;
            },
            .primitive, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .erased => return cur,
        }
    }
    return cur;
}

fn primitiveOfType(program: *const Ast.Program, ty: Type.TypeId) ?Type.Primitive {
    const resolved = unwrapNamedBacking(program, ty);
    return switch (program.types.get(resolved)) {
        .primitive => |p| p,
        .named, .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .erased => null,
    };
}

/// Returns the primitive kind only for built-in numeric types (`U8..I128`, `F32`, `F64`),
/// rejecting user-defined nominal/opaque types that may override `plus`/`min`/`max`/`default`.
fn builtinNumericPrim(program: *const Ast.Program, ty: Type.TypeId) ?Type.Primitive {
    return switch (program.types.get(ty)) {
        .primitive => |p| if (isIntegerPrimitive(p) or isFloatPrimitive(p)) p else null,
        .named => |n| {
            if (n.backing.get() == null) return null;
            const owner = n.builtin_owner.get() orelse return null;
            return switch (owner) {
                .u8 => .u8,
                .i8 => .i8,
                .u16 => .u16,
                .i16 => .i16,
                .u32 => .u32,
                .i32 => .i32,
                .u64 => .u64,
                .i64 => .i64,
                .u128 => .u128,
                .i128 => .i128,
                .f32 => .f32,
                .f64 => .f64,
                .list,
                .box,
                .dict,
                .set,
                .fields,
                .field,
                .bool,
                .str,
                .dec,
                .u8x16,
                .i8x16,
                .u16x8,
                .i16x8,
                .u32x4,
                .i32x4,
                .u64x2,
                .i64x2,
                .parse_tag_union_spec,
                .crypto_sha256_digest,
                .crypto_sha256_hasher,
                .crypto_blake3_digest,
                .crypto_blake3_hasher,
                .iter,
                .stream,
                => null,
            };
        },
        .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .erased => null,
    };
}

/// Returns true only for the built-in `Str` type (primitive `.str` or
/// backed `.named` with `.builtin_owner == .str`).
fn isBuiltinStrType(program: *const Ast.Program, ty: Type.TypeId) bool {
    return switch (program.types.get(ty)) {
        .primitive => |p| p == .str,
        .named => |n| n.backing.get() != null and (n.builtin_owner.get() orelse return false) == .str,
        .record, .tuple, .tag_union, .list, .box, .func, .zst, .hole, .erased => false,
    };
}

/// Returns true for unit types (`{}` / `.zst`, or an empty `.record`).
fn isUnitType(program: *const Ast.Program, ty: Type.TypeId) bool {
    return switch (program.types.get(ty)) {
        .zst => true,
        .record => |fields| fields.len == 0,
        .primitive, .named, .tuple, .tag_union, .list, .box, .func, .hole, .erased => false,
    };
}

fn isTryConsumer(op: BuiltinListOp) bool {
    return switch (op) {
        .map_try, .keep_if_try, .fold_try, .map_try_bang, .keep_if_try_bang => true,
        .none,
        .keep_if,
        .drop_if,
        .map,
        .fold,
        .count_if,
        .any,
        .all,
        .len,
        .keep_oks,
        .keep_errs,
        .map_with_index,
        .fold_with_index,
        .find_first,
        .sum,
        .min,
        .max,
        .join_map,
        .take_first,
        .drop_first,
        .repeat,
        .str_join_with,
        .for_each_bang,
        => false,
    };
}

fn isEffectfulConsumer(op: BuiltinListOp) bool {
    return switch (op) {
        .for_each_bang, .map_try_bang, .keep_if_try_bang => true,
        .none,
        .keep_if,
        .drop_if,
        .map,
        .fold,
        .count_if,
        .any,
        .all,
        .len,
        .keep_oks,
        .keep_errs,
        .map_with_index,
        .fold_with_index,
        .find_first,
        .sum,
        .min,
        .max,
        .join_map,
        .take_first,
        .drop_first,
        .repeat,
        .str_join_with,
        .map_try,
        .keep_if_try,
        .fold_try,
        => false,
    };
}

fn isNonOneToOneProducer(op: BuiltinListOp) bool {
    return switch (op) {
        .keep_if, .drop_if, .keep_oks, .keep_errs, .join_map, .take_first, .drop_first => true,
        .none,
        .map,
        .map_with_index,
        .fold,
        .fold_with_index,
        .count_if,
        .any,
        .all,
        .len,
        .find_first,
        .sum,
        .min,
        .max,
        .repeat,
        .str_join_with,
        .map_try,
        .keep_if_try,
        .fold_try,
        .for_each_bang,
        .map_try_bang,
        .keep_if_try_bang,
        => false,
    };
}

const TryTypeInfo = struct {
    try_ty: Type.TypeId,
    is_named: bool,
    backing_ty: Type.TypeId,
    ok_tag: names.TagNameId,
    ok_payload_ty: Type.TypeId,
    err_tag: names.TagNameId,
    err_payload_ty: Type.TypeId,
};

fn builtinListOpOfExpr(program: *const Ast.Program, expr_id: Ast.ExprId) ?struct { op: BuiltinListOp, callee: Ast.FnId, call: Mono.CallProc } {
    const data = program.getExpr(expr_id).data;
    if (data != .call_proc) return null;
    const call = data.call_proc;
    if (call.captures.len != 0) return null;
    const callee = Ast.localDirectCallee(call) orelse return null;
    const callee_fn = program.getFn(callee);
    if (callee_fn.spec_constr_pattern != null) return null;
    const src = callee_fn.source orelse return null;
    const op = src.builtinListOp();
    if (op == .none) return null;
    return .{ .op = op, .callee = callee, .call = call };
}

fn sanitizedCloneSource(maybe_src: ?Mono.FnTemplate) ?Mono.FnTemplate {
    var src = maybe_src orelse return null;
    src.flags = .{};
    src.provided_low_level = .none;
    return src;
}

const TrapClass = enum {
    /// Pure, terminating, `dbg`/`expect`-free, guaranteed never to trap.
    total,
    /// Pure, terminating, `dbg`/`expect`-free; every trap site can be guarded
    /// with a pre-crash drain without hot-path penalty.
    may_trap_guardable,
    /// Pure, terminating, `dbg`/`expect`-free, but contains an unguardable trap
    /// (e.g. `Dec` op or `comptime_value`). Legal as stage 0 or after `.total` stages.
    may_trap_unguardable,
    /// Contains side effects, loops/recursion, unresolved indirect call, or unsupported form.
    rejected,

    fn merge(a: TrapClass, b: TrapClass) TrapClass {
        if (a == .rejected or b == .rejected) return .rejected;
        if (a == .may_trap_unguardable or b == .may_trap_unguardable) return .may_trap_unguardable;
        if (a == .may_trap_guardable or b == .may_trap_guardable) return .may_trap_guardable;
        return .total;
    }

    fn mayTrap(self: TrapClass) bool {
        return self == .may_trap_guardable or self == .may_trap_unguardable;
    }
};

const ResolvedFnRef = struct {
    fn_id: Ast.FnId,
    captures: Ast.Span(Ast.CaptureOperand),
};

const ResolvedCallback = struct {
    fn_id: Ast.FnId,
    captures: Ast.Span(Ast.CaptureOperand),
    trap_class: TrapClass,
};

const RootSource = union(enum) {
    list: Ast.ExprId,
    repeat: struct {
        val_expr: Ast.ExprId,
        count_expr: Ast.ExprId,
        stmt_index: usize,
    },
};

const LoopTarget = struct {
    ret_ty: Type.TypeId,
    next_idx: Ast.LocalId,
    is_inner: bool = false,
    jm_inner_list: ?Ast.LocalId = null,
    jm_next_inner_idx: ?Ast.LocalId = null,
};

const Stage = struct {
    op: BuiltinListOp,
    callee: Ast.FnId,
    call_expr: Ast.ExprId,
    /// Index in enclosing block's statements (`null` when consumer is `final_expr`).
    stmt_index: ?usize,
    /// Bound intermediate local (`null` for consumer).
    bound_local: ?Ast.LocalId,
    /// Callback (`null` for `.len`, `.sum`, `.min`, `.max`, `.take_first`, `.drop_first`, `.str_join_with`).
    callback: ?ResolvedCallback,
    /// Initial accumulator expression (only for `.fold`, `.fold_with_index`).
    init_expr: ?Ast.ExprId,
    /// Element count expression (only for `.take_first`, `.drop_first`).
    count_expr: ?Ast.ExprId = null,
    /// Separator expression (only for `.str_join_with`).
    sep_expr: ?Ast.ExprId = null,
    /// Result type of this stage's call expression.
    result_ty: Type.TypeId,
    /// Input element type of this stage.
    in_elem_ty: Type.TypeId,
    /// Output element type (for producers) or result type (for consumers).
    out_elem_ty: Type.TypeId,
};

const BoolLocals = struct {
    true_local: Ast.LocalId,
    false_local: Ast.LocalId,
};

const MaxCallbackDepth = 8;
const MaxGuardableBodyExprs = 128;

const Context = struct {
    allocator: Allocator,
    program: *Ast.Program,
    symbols: Common.SymbolGen,
    u64_ty: Type.TypeId,
    prim_bool_ty: Type.TypeId,
    chain_ordinal: u32 = 0,

    fn deinit(self: *Context) void {
        _ = self;
    }

    fn freshSymbol(self: *Context) Common.Symbol {
        return self.symbols.fresh();
    }

    fn freshLocal(self: *Context, ty: Type.TypeId) Allocator.Error!Ast.LocalId {
        return try self.program.addLocal(self.freshSymbol(), ty);
    }

    fn addLocalExpr(self: *Context, local: Ast.LocalId) Allocator.Error!Ast.ExprId {
        const ty = self.program.getLocal(local).ty;
        return try self.program.addExpr(.{ .ty = ty, .data = .{ .local = local } });
    }

    fn addIntLit(self: *Context, val: u64, ty: Type.TypeId) Allocator.Error!Ast.ExprId {
        return try self.program.addExpr(.{ .ty = ty, .data = .{ .int_lit = intLiteralValue(val) } });
    }

    fn addSignedIntLit(self: *Context, val: can.CIR.IntValue, ty: Type.TypeId) Allocator.Error!Ast.ExprId {
        return try self.program.addExpr(.{ .ty = ty, .data = .{ .int_lit = val } });
    }

    fn addLetLocal(self: *Context, local: Ast.LocalId, value: Ast.ExprId) Allocator.Error!Ast.StmtId {
        const ty = self.program.getLocal(local).ty;
        const pat = try self.program.addPat(.{ .ty = ty, .data = .{ .bind = local } });
        return try self.program.addStmt(.{ .let_ = .{ .pat = pat, .value = value } });
    }

    fn addLetWildcard(self: *Context, value: Ast.ExprId) Allocator.Error!Ast.StmtId {
        const ty = self.program.getExpr(value).ty;
        const pat = try self.program.addPat(.{ .ty = ty, .data = .wildcard });
        return try self.program.addStmt(.{ .let_ = .{ .pat = pat, .value = value } });
    }

    fn inspectTryType(self: *const Context, try_ty: Type.TypeId) ?TryTypeInfo {
        const ok_label = self.program.names.lookupTagLabel("Ok") orelse return null;
        const err_label = self.program.names.lookupTagLabel("Err") orelse return null;
        const is_named = self.program.types.get(try_ty) == .named;
        const backing_ty: Type.TypeId = if (is_named) blk: {
            const n = self.program.types.get(try_ty).named;
            if (n.kind != .nominal) return null;
            const b = n.backing.get() orelse return null;
            break :blk b.ty;
        } else try_ty;
        const tags_span = switch (self.program.types.get(backing_ty)) {
            .tag_union => |s| s,
            .primitive, .named, .record, .tuple, .list, .box, .func, .zst, .hole, .erased => return null,
        };
        if (tags_span.len != 2) return null;
        const tags = self.program.types.tagSpan(tags_span);
        var ok_payload: ?Type.TypeId = null;
        var err_payload: ?Type.TypeId = null;
        var ok_tag: names.TagNameId = undefined;
        var err_tag: names.TagNameId = undefined;
        for (0..2) |ti| {
            const tag = GuardedList.at(tags, ti);
            if (tag.payloads.len != 1) return null;
            const p_ty = GuardedList.at(self.program.types.span(tag.payloads), 0);
            if (tag.name == ok_label) {
                ok_tag = tag.name;
                ok_payload = p_ty;
            } else if (tag.name == err_label) {
                err_tag = tag.name;
                err_payload = p_ty;
            } else {
                return null;
            }
        }
        return .{
            .try_ty = try_ty,
            .is_named = is_named,
            .backing_ty = backing_ty,
            .ok_tag = ok_tag,
            .ok_payload_ty = ok_payload orelse return null,
            .err_tag = err_tag,
            .err_payload_ty = err_payload orelse return null,
        };
    }

    fn inspectUnitTagUnion(self: *const Context, ty: Type.TypeId, expected_label: []const u8) ?names.TagNameId {
        const label_id = self.program.names.lookupTagLabel(expected_label) orelse return null;
        const tags_span = switch (self.program.types.get(ty)) {
            .tag_union => |s| s,
            .primitive, .named, .record, .tuple, .list, .box, .func, .zst, .hole, .erased => return null,
        };
        if (tags_span.len != 1) return null;
        const tag = GuardedList.at(self.program.types.tagSpan(tags_span), 0);
        if (tag.name != label_id or tag.payloads.len != 0) return null;
        return tag.name;
    }

    fn addZeroNumericLit(self: *Context, elem_ty: Type.TypeId, prim: Type.Primitive) Allocator.Error!Ast.ExprId {
        const is_named = self.program.types.get(elem_ty) == .named;
        const prim_ty: Type.TypeId = if (is_named)
            self.program.types.get(elem_ty).named.backing.get().?.ty
        else
            elem_ty;
        const lit_expr: Ast.ExprId = if (prim == .f32)
            try self.program.addExpr(.{ .ty = prim_ty, .data = .{ .frac_f32_lit = 0.0 } })
        else if (prim == .f64)
            try self.program.addExpr(.{ .ty = prim_ty, .data = .{ .frac_f64_lit = 0.0 } })
        else
            try self.addIntLit(0, prim_ty);
        if (is_named) {
            return try self.program.addExpr(.{ .ty = elem_ty, .data = .{ .nominal = lit_expr } });
        }
        return lit_expr;
    }

    fn emitTryOk(self: *Context, info: TryTypeInfo, val_expr: Ast.ExprId) Allocator.Error!Ast.ExprId {
        const inner = try self.program.addExpr(.{ .ty = info.backing_ty, .data = .{ .tag = .{
            .name = info.ok_tag,
            .payloads = try self.program.addExprSpan(&.{val_expr}),
        } } });
        if (info.is_named) {
            return try self.program.addExpr(.{ .ty = info.try_ty, .data = .{ .nominal = inner } });
        }
        return inner;
    }

    fn emitTryErr(self: *Context, info: TryTypeInfo, err_expr: Ast.ExprId) Allocator.Error!Ast.ExprId {
        const inner = try self.program.addExpr(.{ .ty = info.backing_ty, .data = .{ .tag = .{
            .name = info.err_tag,
            .payloads = try self.program.addExprSpan(&.{err_expr}),
        } } });
        if (info.is_named) {
            return try self.program.addExpr(.{ .ty = info.try_ty, .data = .{ .nominal = inner } });
        }
        return inner;
    }

    fn emitTryUnitErr(self: *Context, info: TryTypeInfo, err_inner_tag: names.TagNameId) Allocator.Error!Ast.ExprId {
        const unit_err = try self.program.addExpr(.{ .ty = info.err_payload_ty, .data = .{ .tag = .{
            .name = err_inner_tag,
            .payloads = .empty(),
        } } });
        const outer = try self.program.addExpr(.{ .ty = info.backing_ty, .data = .{ .tag = .{
            .name = info.err_tag,
            .payloads = try self.program.addExprSpan(&.{unit_err}),
        } } });
        if (info.is_named) {
            return try self.program.addExpr(.{ .ty = info.try_ty, .data = .{ .nominal = outer } });
        }
        return outer;
    }

    fn emitTryMatch(
        self: *Context,
        info: TryTypeInfo,
        scrutinee_loc: Ast.LocalId,
        match_ok: bool,
        bind_loc: Ast.LocalId,
        matched_body: Ast.ExprId,
        unmatched_body: Ast.ExprId,
        res_ty: Type.TypeId,
    ) Allocator.Error!Ast.ExprId {
        const bind_ty = if (match_ok) info.ok_payload_ty else info.err_payload_ty;
        const bind_pat = try self.program.addPat(.{ .ty = bind_ty, .data = .{ .bind = bind_loc } });
        const inner_pat = try self.program.addPat(.{ .ty = info.backing_ty, .data = .{ .tag = .{
            .name = if (match_ok) info.ok_tag else info.err_tag,
            .payloads = try self.program.addPatSpan(&.{bind_pat}),
        } } });
        const matched_pat = if (info.is_named)
            try self.program.addPat(.{ .ty = info.try_ty, .data = .{ .nominal = inner_pat } })
        else
            inner_pat;
        const wildcard_pat = try self.program.addPat(.{ .ty = info.try_ty, .data = .wildcard });
        const branches = try self.program.addBranchSpan(&.{
            .{ .pat = matched_pat, .body = matched_body },
            .{ .pat = wildcard_pat, .body = unmatched_body },
        });
        return try self.program.addExpr(.{ .ty = res_ty, .data = .{ .match_ = .{
            .scrutinee = try self.addLocalExpr(scrutinee_loc),
            .branches = branches,
        } } });
    }

    fn emitTryMatchBoth(
        self: *Context,
        info: TryTypeInfo,
        scrutinee_loc: Ast.LocalId,
        ok_bind_loc: Ast.LocalId,
        ok_body: Ast.ExprId,
        err_bind_loc: Ast.LocalId,
        err_body: Ast.ExprId,
        res_ty: Type.TypeId,
    ) Allocator.Error!Ast.ExprId {
        const ok_pat_inner = try self.program.addPat(.{ .ty = info.backing_ty, .data = .{ .tag = .{
            .name = info.ok_tag,
            .payloads = try self.program.addPatSpan(&.{try self.program.addPat(.{ .ty = info.ok_payload_ty, .data = .{ .bind = ok_bind_loc } })}),
        } } });
        const ok_pat = if (info.is_named)
            try self.program.addPat(.{ .ty = info.try_ty, .data = .{ .nominal = ok_pat_inner } })
        else
            ok_pat_inner;

        const err_pat_inner = try self.program.addPat(.{ .ty = info.backing_ty, .data = .{ .tag = .{
            .name = info.err_tag,
            .payloads = try self.program.addPatSpan(&.{try self.program.addPat(.{ .ty = info.err_payload_ty, .data = .{ .bind = err_bind_loc } })}),
        } } });
        const err_pat = if (info.is_named)
            try self.program.addPat(.{ .ty = info.try_ty, .data = .{ .nominal = err_pat_inner } })
        else
            err_pat_inner;

        const branches = try self.program.addBranchSpan(&.{
            .{ .pat = ok_pat, .body = ok_body },
            .{ .pat = err_pat, .body = err_body },
        });
        return try self.program.addExpr(.{ .ty = res_ty, .data = .{ .match_ = .{
            .scrutinee = try self.addLocalExpr(scrutinee_loc),
            .branches = branches,
        } } });
    }

    fn emitListAppend(
        self: *Context,
        stmts: *std.ArrayList(Ast.StmtId),
        list_ty: Type.TypeId,
        list_loc: Ast.LocalId,
        elem_loc: Ast.LocalId,
        one_local: Ast.LocalId,
        needs_grow: bool,
    ) Allocator.Error!Ast.LocalId {
        const target_list: Ast.LocalId = if (needs_grow) blk: {
            const res_expr = try self.program.addExpr(.{ .ty = list_ty, .data = .{ .low_level = .{
                .op = .list_reserve_for_append,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(list_loc),
                    try self.addLocalExpr(one_local),
                }),
            } } });
            const res_loc = try self.freshLocal(list_ty);
            try stmts.append(self.allocator, try self.addLetLocal(res_loc, res_expr));
            break :blk res_loc;
        } else list_loc;
        const append_expr = try self.program.addExpr(.{ .ty = list_ty, .data = .{ .low_level = .{
            .op = .list_append_unsafe,
            .args = try self.program.addExprSpan(&.{
                try self.addLocalExpr(target_list),
                try self.addLocalExpr(elem_loc),
            }),
        } } });
        const next_out = try self.freshLocal(list_ty);
        try stmts.append(self.allocator, try self.addLetLocal(next_out, append_expr));
        return next_out;
    }

    fn makePatternDigest(
        self: *const Context,
        tag: []const u8,
        enclosing_fn: Ast.FnId,
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: u32,
    ) names.TypeDigest {
        var hasher = base.TypeDigestHasher.init();
        hasher.update(tag);
        const ids = [4]u32{ @backingInt(enclosing_fn), chain_ord, stage_ord, sub_ord };
        hasher.update(std.mem.asBytes(&ids));
        _ = self;
        return .{ .bytes = hasher.finalResult() };
    }

    /// Fuse all eligible list pipelines inside `fn_id`.
    fn fuseInFunction(self: *Context, fn_id: Ast.FnId, root_expr: Ast.ExprId) Allocator.Error!Stats {
        var stats: Stats = .{};

        // Quick check: does this function call any fusible `Builtin.List` producer?
        if (!try self.exprContainsListProducer(root_expr)) return stats;

        // Collect exact LocalId use counts across the entire function.
        var use_counts = collections.DenseMap(Ast.LocalId, u32).init(self.allocator);
        defer use_counts.deinit();
        try self.countLocalUses(root_expr, &use_counts);

        // Collect all blocks and top-of-chain `let_` expressions in post-order.
        var scopes: std.ArrayList(Ast.ExprId) = .empty;
        defer scopes.deinit(self.allocator);
        try self.collectScopesPostOrder(root_expr, &scopes);

        var any_changed = false;
        const outer_shapes = self.program.beginFnShapes(fn_id);
        var shapes_finished = false;
        errdefer if (!shapes_finished) {
            _ = self.program.finishFnShapes(outer_shapes);
        };

        for (scopes.items) |scope_expr_id| {
            const scope_data = self.program.getExpr(scope_expr_id).data;
            const bstats: Stats = if (scope_data == .block)
                try self.fuseInBlock(fn_id, scope_expr_id, &use_counts)
            else if (scope_data == .let_)
                try self.fuseInLetChain(fn_id, scope_expr_id, &use_counts)
            else
                .{};
            if (bstats.fused_chains > 0) {
                any_changed = true;
                stats.fused_chains += bstats.fused_chains;
                stats.eliminated_stages += bstats.eliminated_stages;
            }
        }

        const new_shapes = self.program.finishFnShapes(outer_shapes);
        shapes_finished = true;
        if (any_changed) {
            var fn_ = self.program.getFn(fn_id);
            fn_.shapes = fn_.shapes.merged(new_shapes);
            self.program.setFn(fn_id, fn_);
        }

        return stats;
    }

    fn exprContainsListProducer(self: *const Context, root: Ast.ExprId) Allocator.Error!bool {
        var stack: std.ArrayList(Ast.ExprId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        while (stack.pop()) |eid| {
            if (builtinListOpOfExpr(self.program, eid)) |info| {
                if (info.op.isProducer() or info.op.isRootProducer()) return true;
            }
            try self.pushExprChildren(eid, &stack);
        }
        return false;
    }

    fn collectScopesPostOrder(self: *const Context, root: Ast.ExprId, out: *std.ArrayList(Ast.ExprId)) Allocator.Error!void {
        const Frame = struct { expr: Ast.ExprId, expanded: bool, parent_is_let_rest: bool };
        var stack: std.ArrayList(Frame) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, .{ .expr = root, .expanded = false, .parent_is_let_rest = false });
        var children: std.ArrayList(Ast.ExprId) = .empty;
        defer children.deinit(self.allocator);

        while (stack.pop()) |frame| {
            const data = self.program.getExpr(frame.expr).data;
            if (frame.expanded) {
                if (data == .block or (data == .let_ and !frame.parent_is_let_rest)) {
                    try out.append(self.allocator, frame.expr);
                }
                continue;
            }
            try stack.append(self.allocator, .{ .expr = frame.expr, .expanded = true, .parent_is_let_rest = frame.parent_is_let_rest });
            if (data == .let_) {
                try stack.append(self.allocator, .{ .expr = data.let_.rest, .expanded = false, .parent_is_let_rest = true });
                try stack.append(self.allocator, .{ .expr = data.let_.value, .expanded = false, .parent_is_let_rest = false });
                continue;
            }
            children.clearRetainingCapacity();
            try self.pushExprChildren(frame.expr, &children);
            var i = children.items.len;
            while (i > 0) {
                i -= 1;
                try stack.append(self.allocator, .{ .expr = children.items[i], .expanded = false, .parent_is_let_rest = false });
            }
        }
    }

    fn pushExprChildren(self: *const Context, expr_id: Ast.ExprId, out: *std.ArrayList(Ast.ExprId)) Allocator.Error!void {
        switch (self.program.getExpr(expr_id).data) {
            .local,
            .unit,
            .@"unreachable",
            .int_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .dec_lit,
            .str_lit,
            .bytes_lit,
            .uninitialized,
            .uninitialized_payload,
            .crash,
            .checked_error,
            .comptime_exhaustiveness_failed,
            => {},
            .let_ => |l| {
                try out.append(self.allocator, l.value);
                try out.append(self.allocator, l.rest);
            },
            .lambda, .def_ref, .fn_def => unreachable, // lifted IR has no unlifted function forms
            .block => |b| {
                const stmts = self.program.stmtSpan(b.statements);
                for (0..b.statements.len) |i| {
                    try self.pushStmtChildren(GuardedList.at(stmts, i), out);
                }
                try out.append(self.allocator, b.final_expr);
            },
            .list, .tuple => |items| try self.pushExprSpan(items, out),
            .tag => |tag| try self.pushExprSpan(tag.payloads, out),
            .low_level => |ll| try self.pushExprSpan(ll.args, out),
            .continue_ => |c| try self.pushExprSpan(c.values, out),
            .jump => |j| {
                try self.pushExprSpan(j.loop_values, out);
                try self.pushExprSpan(j.args, out);
            },
            .record => |fields| {
                const span = self.program.fieldExprSpan(fields);
                for (0..fields.len) |i| try out.append(self.allocator, GuardedList.at(span, i).value);
            },
            .record_update => |upd| {
                try out.append(self.allocator, upd.base);
                const span = self.program.fieldExprSpan(upd.fields);
                for (0..upd.fields.len) |i| try out.append(self.allocator, GuardedList.at(span, i).value);
            },
            .fn_ref => |fr| {
                const caps = self.program.captureOperandSpan(fr.captures);
                for (0..fr.captures.len) |i| try out.append(self.allocator, GuardedList.at(caps, i).value);
            },
            .call_value => |cv| {
                try out.append(self.allocator, cv.callee);
                try self.pushExprSpan(cv.args, out);
            },
            .call_proc => |cp| {
                try self.pushExprSpan(cp.args, out);
                const caps = self.program.captureOperandSpan(cp.captures);
                for (0..cp.captures.len) |i| try out.append(self.allocator, GuardedList.at(caps, i).value);
            },
            .structural_eq => |eq| {
                try out.append(self.allocator, eq.lhs);
                try out.append(self.allocator, eq.rhs);
            },
            .structural_hash => |h| {
                try out.append(self.allocator, h.value);
                try out.append(self.allocator, h.hasher);
            },
            .loop_ => |lp| {
                try self.pushExprSpan(lp.initial_values, out);
                try out.append(self.allocator, lp.body);
            },
            .nominal => |v| try out.append(self.allocator, v),
            .field_access => |fa| try out.append(self.allocator, fa.receiver),
            .tuple_access => |ta| try out.append(self.allocator, ta.tuple),
            inline .expect_err, .literal_rejected => |f| try out.append(self.allocator, f.msg),
            .break_ => |mv| if (mv) |v| try out.append(self.allocator, v),
            .dbg => |v| try out.append(self.allocator, v),
            .typed_boundary => |tb| try out.append(self.allocator, tb.value),
            .row_widen => |rw| try out.append(self.allocator, rw.value),
            .return_ => |r| try out.append(self.allocator, r.value),
            .static_data_candidate => |sc| if (sc.value.subexpression()) |v| try out.append(self.allocator, v),
            .comptime_value => |cv| try out.append(self.allocator, cv.initializer),
            .expect => |c| try out.append(self.allocator, c),
            .join_point => |jp| {
                try out.append(self.allocator, jp.body);
                try out.append(self.allocator, jp.remainder);
            },
            .if_initialized_payload => |ip| {
                try out.append(self.allocator, ip.cond);
                try out.append(self.allocator, ip.initialized);
                try out.append(self.allocator, ip.uninitialized);
            },
            inline .try_sequence, .try_record_sequence => |ts| {
                try out.append(self.allocator, ts.try_expr);
                try out.append(self.allocator, ts.ok_body);
            },
            .match_ => |m| {
                try out.append(self.allocator, m.scrutinee);
                const branches = self.program.branchSpan(m.branches);
                for (0..m.branches.len) |i| {
                    const br = GuardedList.at(branches, i);
                    const bstmts = self.program.stmtSpan(br.bindings);
                    for (0..br.bindings.len) |si| try self.pushStmtChildren(GuardedList.at(bstmts, si), out);
                    if (br.guard.get()) |g| try out.append(self.allocator, g);
                    try out.append(self.allocator, br.body);
                }
            },
            .if_ => |cond| {
                const branches = self.program.ifBranchSpan(cond.branches);
                for (0..cond.branches.len) |i| {
                    const br = GuardedList.at(branches, i);
                    try out.append(self.allocator, br.cond);
                    try out.append(self.allocator, br.body);
                }
                try out.append(self.allocator, cond.final_else);
            },
        }
    }

    fn pushExprSpan(self: *const Context, span: Ast.Span(Ast.ExprId), out: *std.ArrayList(Ast.ExprId)) Allocator.Error!void {
        const items = self.program.exprSpan(span);
        for (0..span.len) |i| try out.append(self.allocator, GuardedList.at(items, i));
    }

    fn pushStmtChildren(self: *const Context, stmt_id: Ast.StmtId, out: *std.ArrayList(Ast.ExprId)) Allocator.Error!void {
        switch (self.program.getStmt(stmt_id)) {
            .let_ => |l| try out.append(self.allocator, l.value),
            .expr => |e| try out.append(self.allocator, e),
            .expect => |e| try out.append(self.allocator, e),
            .dbg => |e| try out.append(self.allocator, e),
            .return_ => |r| try out.append(self.allocator, r.value),
            .uninitialized, .crash, .checked_error => {},
        }
    }

    fn countLocalUses(
        self: *const Context,
        root: Ast.ExprId,
        counts: *collections.DenseMap(Ast.LocalId, u32),
    ) Allocator.Error!void {
        var stack: std.ArrayList(Ast.ExprId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        while (stack.pop()) |eid| {
            const data = self.program.getExpr(eid).data;
            switch (data) {
                .local => |l| {
                    const gop = try counts.getOrPut(l);
                    gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
                },
                .if_initialized_payload => |ip| {
                    const gop = try counts.getOrPut(ip.payload);
                    gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
                },
                .join_point => |jp| {
                    const retained = self.program.typedLocalSpan(jp.retained);
                    for (0..jp.retained.len) |i| {
                        const l = GuardedList.at(retained, i).local;
                        const gop = try counts.getOrPut(l);
                        gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
                    }
                },
                .uninitialized_payload => |up| {
                    const gop = try counts.getOrPut(up.condition);
                    gop.value_ptr.* = if (gop.found_existing) gop.value_ptr.* + 1 else 1;
                },
                .unit,
                .@"unreachable",
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .crash,
                .checked_error,
                .comptime_exhaustiveness_failed,
                .block,
                .list,
                .tuple,
                .tag,
                .low_level,
                .continue_,
                .jump,
                .record,
                .record_update,
                .fn_ref,
                .call_value,
                .call_proc,
                .structural_eq,
                .structural_hash,
                .loop_,
                .nominal,
                .field_access,
                .tuple_access,
                .expect_err,
                .literal_rejected,
                .break_,
                .dbg,
                .typed_boundary,
                .row_widen,
                .return_,
                .static_data_candidate,
                .comptime_value,
                .expect,
                .try_sequence,
                .try_record_sequence,
                .match_,
                .if_,
                .let_,
                .lambda,
                .def_ref,
                .fn_def,
                => {},
            }
            try self.pushExprChildren(eid, &stack);
        }
    }

    /// True iff `expr_id` is pure, terminating, `dbg`/`expect`-free, and cannot trap.
    /// Used to verify intervening statements between a producer and consumer may be
    /// reordered ahead of the fused loop without altering observable behavior.
    fn isExprPureTotal(self: *const Context, root: Ast.ExprId) Allocator.Error!bool {
        var stack: std.ArrayList(Ast.ExprId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        while (stack.pop()) |eid| {
            const expr = self.program.getExpr(eid);
            switch (expr.data) {
                .local,
                .unit,
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .uninitialized_payload,
                .list,
                .tuple,
                .tag,
                .record,
                .record_update,
                .fn_ref,
                .nominal,
                .field_access,
                .tuple_access,
                .typed_boundary,
                .row_widen,
                .static_data_candidate,
                => {},
                .low_level => |ll| {
                    if (!self.isLowLevelPureTotal(ll.op, ll.args, expr.ty, null)) return false;
                },
                .@"unreachable",
                .crash,
                .checked_error,
                .comptime_exhaustiveness_failed,
                .literal_rejected,
                .expect_err,
                .expect,
                .dbg,
                .return_,
                .break_,
                .continue_,
                .jump,
                .join_point,
                .loop_,
                .call_proc,
                .call_value,
                .structural_eq,
                .structural_hash,
                .comptime_value,
                .block,
                .if_,
                .if_initialized_payload,
                .match_,
                .try_sequence,
                .try_record_sequence,
                .let_,
                .lambda,
                .def_ref,
                .fn_def,
                => return false,
            }
            try self.pushExprChildren(eid, &stack);
        }
        return true;
    }

    fn isStmtPureTotal(self: *const Context, stmt_id: Ast.StmtId) Allocator.Error!bool {
        return switch (self.program.getStmt(stmt_id)) {
            .let_ => |l| !l.recursive and l.comptime_site == .none and try self.isExprPureTotal(l.value),
            .uninitialized => true,
            .expr, .expect, .dbg, .return_, .crash, .checked_error => false,
        };
    }

    fn stmtReadsAny(
        self: *const Context,
        stmt_id: Ast.StmtId,
        forbidden: *const collections.DenseMap(Ast.LocalId, void),
    ) Allocator.Error!bool {
        var stack: std.ArrayList(Ast.ExprId) = .empty;
        defer stack.deinit(self.allocator);
        try self.pushStmtChildren(stmt_id, &stack);
        while (stack.pop()) |eid| {
            switch (self.program.getExpr(eid).data) {
                .local => |l| if (forbidden.contains(l)) return true,
                .if_initialized_payload => |ip| if (forbidden.contains(ip.payload)) return true,
                .join_point => |jp| {
                    const retained = self.program.typedLocalSpan(jp.retained);
                    for (0..jp.retained.len) |i| {
                        if (forbidden.contains(GuardedList.at(retained, i).local)) return true;
                    }
                },
                .uninitialized_payload => |up| if (forbidden.contains(up.condition)) return true,
                .unit,
                .@"unreachable",
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .crash,
                .checked_error,
                .comptime_exhaustiveness_failed,
                .block,
                .list,
                .tuple,
                .tag,
                .low_level,
                .continue_,
                .jump,
                .record,
                .record_update,
                .fn_ref,
                .call_value,
                .call_proc,
                .structural_eq,
                .structural_hash,
                .loop_,
                .nominal,
                .field_access,
                .tuple_access,
                .expect_err,
                .literal_rejected,
                .break_,
                .dbg,
                .typed_boundary,
                .row_widen,
                .return_,
                .static_data_candidate,
                .comptime_value,
                .expect,
                .try_sequence,
                .try_record_sequence,
                .match_,
                .if_,
                .let_,
                .lambda,
                .def_ref,
                .fn_def,
                => {},
            }
            try self.pushExprChildren(eid, &stack);
        }
        return false;
    }

    fn isNonZeroConstInt(
        self: *const Context,
        expr_id: Ast.ExprId,
        forbid_neg_one: bool,
        local_int_lits: ?*const collections.DenseMap(Ast.LocalId, can.CIR.IntValue),
    ) bool {
        var cur = expr_id;
        var hops: u32 = 0;
        const val: can.CIR.IntValue = while (hops < 8) : (hops += 1) {
            switch (self.program.getExpr(cur).data) {
                .int_lit => |iv| break iv,
                .local => |l| {
                    const lits = local_int_lits orelse return false;
                    break lits.get(l) orelse return false;
                },
                .typed_boundary => |tb| cur = tb.value,
                .unit,
                .@"unreachable",
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .uninitialized_payload,
                .crash,
                .checked_error,
                .comptime_exhaustiveness_failed,
                .block,
                .list,
                .tuple,
                .tag,
                .low_level,
                .continue_,
                .jump,
                .record,
                .record_update,
                .fn_ref,
                .call_value,
                .call_proc,
                .structural_eq,
                .structural_hash,
                .loop_,
                .nominal,
                .field_access,
                .tuple_access,
                .expect_err,
                .literal_rejected,
                .break_,
                .dbg,
                .row_widen,
                .return_,
                .static_data_candidate,
                .comptime_value,
                .expect,
                .join_point,
                .if_initialized_payload,
                .try_sequence,
                .try_record_sequence,
                .match_,
                .if_,
                .let_,
                .lambda,
                .def_ref,
                .fn_def,
                => return false,
            }
        } else return false;

        switch (val.kind) {
            .u128 => {
                const u: u128 = @bitCast(val.bytes);
                return u != 0;
            },
            .i128 => {
                const s: i128 = @bitCast(val.bytes);
                if (s == 0) return false;
                if (forbid_neg_one and s == -1) return false;
                return true;
            },
        }
    }

    fn isLowLevelPureTotal(
        self: *const Context,
        op: base.LowLevel,
        args: Ast.Span(Ast.ExprId),
        result_ty: Type.TypeId,
        local_int_lits: ?*const collections.DenseMap(Ast.LocalId, can.CIR.IntValue),
    ) bool {
        if (op.mutatesMemory() or op.observesRefcount()) return false;
        switch (op.totality()) {
            .total => return true,
            .total_non_dec => {
                if (primitiveOfType(self.program, result_ty)) |p| {
                    if (p == .dec) return false;
                }
                const arg_items = self.program.exprSpan(args);
                for (0..args.len) |i| {
                    if (primitiveOfType(self.program, self.program.getExpr(GuardedList.at(arg_items, i)).ty)) |p| {
                        if (p == .dec) return false;
                    }
                }
                return true;
            },
            .partial => {
                // IEEE-754 float arithmetic never traps.
                if (args.len > 0) {
                    const first_arg = GuardedList.at(self.program.exprSpan(args), 0);
                    if (primitiveOfType(self.program, self.program.getExpr(first_arg).ty)) |p| {
                        if (isFloatPrimitive(p)) {
                            return op == .num_plus or
                                op == .num_minus or
                                op == .num_times or
                                op == .num_div_by or
                                op == .num_negate or
                                op == .num_abs;
                        }
                        if (args.len == 2 and isIntegerPrimitive(p)) {
                            const divisor = GuardedList.at(self.program.exprSpan(args), 1);
                            if (op == .num_rem_by or op == .num_rem_by_checked or op == .num_mod_by or op == .num_mod_by_checked) {
                                return self.isNonZeroConstInt(divisor, false, local_int_lits);
                            }
                            if (op == .num_div_by or op == .num_div_by_checked or op == .num_div_trunc_by or op == .num_div_trunc_by_checked) {
                                return self.isNonZeroConstInt(divisor, isSignedIntPrimitive(p), local_int_lits);
                            }
                        }
                    }
                }
                return false;
            },
        }
    }

    fn isLowLevelGuardableTrap(
        self: *const Context,
        op: base.LowLevel,
        args: Ast.Span(Ast.ExprId),
    ) bool {
        if (op == .crash) return true;
        if (args.len == 2) {
            const arg0 = GuardedList.at(self.program.exprSpan(args), 0);
            const prim = primitiveOfType(self.program, self.program.getExpr(arg0).ty) orelse return false;
            if (!isIntegerPrimitive(prim)) return false;
            return op == .num_plus or
                op == .num_minus or
                op == .num_times or
                op == .num_int_add_crash_on_overflow or
                op == .num_int_sub_crash_on_overflow or
                op == .num_int_mul_crash_on_overflow or
                op == .num_rem_by or
                op == .num_rem_by_checked or
                op == .num_mod_by or
                op == .num_mod_by_checked or
                op == .num_div_by or
                op == .num_div_by_checked or
                op == .num_div_trunc_by or
                op == .num_div_trunc_by_checked;
        }
        if (args.len == 1) {
            const arg0 = GuardedList.at(self.program.exprSpan(args), 0);
            const prim = primitiveOfType(self.program, self.program.getExpr(arg0).ty) orelse return false;
            if (!isSignedIntPrimitive(prim)) return false;
            return op == .num_negate or
                op == .num_negate_checked or
                op == .num_abs or
                op == .num_abs_checked;
        }
        return false;
    }

    fn resolveFnRef(
        self: *const Context,
        expr_id: Ast.ExprId,
        local_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        local_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
    ) ?ResolvedFnRef {
        var cur = expr_id;
        var hops: u32 = 0;
        while (hops < 16) : (hops += 1) {
            switch (self.program.getExpr(cur).data) {
                .fn_ref => |fr| return .{ .fn_id = fr.fn_id, .captures = fr.captures },
                .local => |l| {
                    var loc = l;
                    var ahops: u32 = 0;
                    while (ahops < 16) : (ahops += 1) {
                        if (local_fn_refs.get(loc)) |ref| return ref;
                        loc = local_aliases.get(loc) orelse return null;
                    }
                    return null;
                },
                .typed_boundary => |tb| cur = tb.value,
                .unit,
                .@"unreachable",
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .uninitialized_payload,
                .crash,
                .checked_error,
                .comptime_exhaustiveness_failed,
                .block,
                .list,
                .tuple,
                .tag,
                .low_level,
                .continue_,
                .jump,
                .record,
                .record_update,
                .call_value,
                .call_proc,
                .structural_eq,
                .structural_hash,
                .loop_,
                .nominal,
                .field_access,
                .tuple_access,
                .expect_err,
                .literal_rejected,
                .break_,
                .dbg,
                .row_widen,
                .return_,
                .static_data_candidate,
                .comptime_value,
                .expect,
                .join_point,
                .if_initialized_payload,
                .try_sequence,
                .try_record_sequence,
                .match_,
                .if_,
                .let_,
                .lambda,
                .def_ref,
                .fn_def,
                => return null,
            }
        }
        return null;
    }

    /// Analyze a callback function + its capture bindings for purity, acyclicity,
    /// and trap guardability. Recursively resolves capture-bound `fn_ref`s.
    fn analyzeCallback(
        self: *const Context,
        fn_id: Ast.FnId,
        captures: Ast.Span(Ast.CaptureOperand),
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        visiting: *collections.DenseMap(Ast.FnId, void),
        depth: u32,
        expr_budget: *u32,
    ) Allocator.Error!TrapClass {
        if (depth > MaxCallbackDepth) return .rejected;
        if (visiting.contains(fn_id)) return .rejected; // recursive callback
        const fn_ = self.program.getFn(fn_id);
        const body = switch (fn_.body) {
            .roc => |b| b,
            .hosted => return .rejected,
        };

        try visiting.put(fn_id, {});
        defer _ = visiting.remove(fn_id);

        // Map this function's capture slot locals to resolved fn_refs when their
        // capture operand in the caller resolves to a known fn_ref.
        var local_fn_refs = collections.DenseMap(Ast.LocalId, ResolvedFnRef).init(self.allocator);
        defer local_fn_refs.deinit();
        var local_aliases = collections.DenseMap(Ast.LocalId, Ast.LocalId).init(self.allocator);
        defer local_aliases.deinit();
        var local_int_lits = collections.DenseMap(Ast.LocalId, can.CIR.IntValue).init(self.allocator);
        defer local_int_lits.deinit();

        const fn_caps = self.program.typedLocalSpan(fn_.captures);
        const op_caps = self.program.captureOperandSpan(captures);
        if (fn_.captures.len != captures.len) return .rejected;
        for (0..fn_.captures.len) |ci| {
            const slot = GuardedList.at(fn_caps, ci);
            const op = GuardedList.at(op_caps, ci);
            if (self.resolveFnRef(op.value, outer_fn_refs, outer_aliases)) |resolved| {
                try local_fn_refs.put(slot.local, resolved);
            } else if (self.program.getExpr(op.value).data != .local) {
                if (!(try self.isExprPureTotal(op.value))) return .rejected;
            }
        }

        // Iterative walk of `body`, tracking block-local aliases/int_lits as we go.
        var stack: std.ArrayList(Ast.ExprId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, body);

        var result: TrapClass = .total;

        while (stack.pop()) |eid| {
            expr_budget.* +|= 1;
            const expr = self.program.getExpr(eid);
            var skip_default_children = false;
            switch (expr.data) {
                .local => |l| {
                    // A capture-bound `fn_ref` slot is devirtualized only at `call_value.callee`;
                    // any other read (return, aggregate, arg, nested capture) would dangle.
                    if (local_fn_refs.contains(l)) return .rejected;
                },
                .uninitialized_payload => |up| {
                    if (local_fn_refs.contains(up.condition)) return .rejected;
                },
                .if_initialized_payload => |ip| {
                    if (local_fn_refs.contains(ip.payload)) return .rejected;
                },
                .unit,
                .@"unreachable",
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .list,
                .tuple,
                .tag,
                .record,
                .record_update,
                .fn_ref,
                .nominal,
                .field_access,
                .tuple_access,
                .typed_boundary,
                .row_widen,
                .return_,
                .if_,
                .match_,
                .try_sequence,
                .try_record_sequence,
                .structural_eq,
                .structural_hash,
                .static_data_candidate,
                => {},
                .block => |b| {
                    const stmts = self.program.stmtSpan(b.statements);
                    for (0..b.statements.len) |si| {
                        const stmt_id = GuardedList.at(stmts, si);
                        switch (self.program.getStmt(stmt_id)) {
                            .let_ => |l| {
                                if (l.recursive or l.comptime_site != .none) return .rejected;
                                if (self.program.getPat(l.pat).data == .bind) {
                                    const bound = self.program.getPat(l.pat).data.bind;
                                    const val_data = self.program.getExpr(l.value).data;
                                    if (val_data == .int_lit) {
                                        try local_int_lits.put(bound, val_data.int_lit);
                                    }
                                }
                            },
                            .expr, .return_, .uninitialized => {},
                            .crash, .checked_error => result = result.merge(.may_trap_guardable),
                            .dbg, .expect => return .rejected,
                        }
                    }
                },
                .crash, .checked_error, .comptime_exhaustiveness_failed, .literal_rejected => {
                    result = result.merge(.may_trap_guardable);
                },
                .low_level => |ll| {
                    if (ll.op.mutatesMemory() or ll.op.observesRefcount()) return .rejected;
                    if (!self.isLowLevelPureTotal(ll.op, ll.args, expr.ty, &local_int_lits)) {
                        if (self.isLowLevelGuardableTrap(ll.op, ll.args)) {
                            result = result.merge(.may_trap_guardable);
                        } else {
                            result = result.merge(.may_trap_unguardable);
                        }
                    }
                },
                .call_proc => |cp| {
                    const callee = Ast.localDirectCallee(cp) orelse return .rejected;
                    const sub = try self.analyzeCallback(callee, cp.captures, &local_fn_refs, &local_aliases, visiting, depth + 1, expr_budget);
                    // Only capture-free direct callees are recursively cloned with drain params.
                    const effective = if (sub == .may_trap_guardable and cp.captures.len > 0) .may_trap_unguardable else sub;
                    result = result.merge(effective);
                    if (result == .rejected) return .rejected;
                },
                .call_value => |cv| {
                    const resolved = self.resolveFnRef(cv.callee, &local_fn_refs, &local_aliases) orelse return .rejected;
                    // Only capture-slot fn_refs (whose captures live in outer scope) or capture-free fn_refs can be cloned.
                    var unwrapped_callee = cv.callee;
                    while (self.program.getExpr(unwrapped_callee).data == .typed_boundary) {
                        unwrapped_callee = self.program.getExpr(unwrapped_callee).data.typed_boundary.value;
                    }
                    if (self.program.getExpr(unwrapped_callee).data == .fn_ref and resolved.captures.len > 0) return .rejected;
                    const sub = try self.analyzeCallback(resolved.fn_id, resolved.captures, outer_fn_refs, outer_aliases, visiting, depth + 1, expr_budget);
                    result = result.merge(sub);
                    if (result == .rejected) return .rejected;
                    // Push only arguments (not `cv.callee`) so `local_fn_refs` reads at `cv.callee` are permitted.
                    try self.pushExprSpan(cv.args, &stack);
                    skip_default_children = true;
                },
                .comptime_value => {
                    result = result.merge(.may_trap_unguardable);
                },
                .let_ => |l| {
                    if (l.comptime_site != null) return .rejected;
                    if (self.program.getPat(l.bind).data == .bind) {
                        const bound = self.program.getPat(l.bind).data.bind;
                        const val_data = self.program.getExpr(l.value).data;
                        if (val_data == .int_lit) {
                            try local_int_lits.put(bound, val_data.int_lit);
                        }
                    }
                },
                .dbg,
                .expect,
                .expect_err,
                .loop_,
                .continue_,
                .break_,
                .join_point,
                .jump,
                .lambda,
                .def_ref,
                .fn_def,
                => return .rejected,
            }
            if (!skip_default_children) {
                try self.pushExprChildren(eid, &stack);
            }
        }

        return result;
    }

    /// Verify exact callback parameter count and parameter/return `TypeId`s.
    fn callbackSignatureMatches(
        self: *const Context,
        op: BuiltinListOp,
        fn_id: Ast.FnId,
        in_elem_ty: Type.TypeId,
        out_elem_ty: Type.TypeId,
        result_ty: Type.TypeId,
    ) bool {
        const cb_fn = self.program.getFn(fn_id);
        const args = self.program.typedLocalSpan(cb_fn.args);
        return switch (op) {
            .keep_if, .drop_if => cb_fn.args.len == 1 and
                GuardedList.at(args, 0).ty == in_elem_ty and
                cb_fn.ret == self.prim_bool_ty and
                out_elem_ty == in_elem_ty,
            .map => cb_fn.args.len == 1 and
                GuardedList.at(args, 0).ty == in_elem_ty and
                cb_fn.ret == out_elem_ty,
            .join_map => cb_fn.args.len == 1 and
                GuardedList.at(args, 0).ty == in_elem_ty and
                cb_fn.ret == result_ty and
                (self.listElemType(cb_fn.ret) orelse return false) == out_elem_ty,
            .map_with_index => cb_fn.args.len == 2 and
                GuardedList.at(args, 0).ty == in_elem_ty and
                GuardedList.at(args, 1).ty == self.u64_ty and
                cb_fn.ret == out_elem_ty,
            .keep_oks => blk: {
                if (cb_fn.args.len != 1 or GuardedList.at(args, 0).ty != in_elem_ty) break :blk false;
                const info = self.inspectTryType(cb_fn.ret) orelse break :blk false;
                break :blk info.ok_payload_ty == out_elem_ty;
            },
            .keep_errs => blk: {
                if (cb_fn.args.len != 1 or GuardedList.at(args, 0).ty != in_elem_ty) break :blk false;
                const info = self.inspectTryType(cb_fn.ret) orelse break :blk false;
                break :blk info.err_payload_ty == out_elem_ty;
            },
            .fold => cb_fn.args.len == 2 and
                GuardedList.at(args, 0).ty == result_ty and
                GuardedList.at(args, 1).ty == in_elem_ty and
                cb_fn.ret == result_ty,
            .fold_with_index => cb_fn.args.len == 3 and
                GuardedList.at(args, 0).ty == result_ty and
                GuardedList.at(args, 1).ty == in_elem_ty and
                GuardedList.at(args, 2).ty == self.u64_ty and
                cb_fn.ret == result_ty,
            .count_if, .any, .all, .find_first => cb_fn.args.len == 1 and
                GuardedList.at(args, 0).ty == in_elem_ty and
                cb_fn.ret == self.prim_bool_ty,
            .map_try, .map_try_bang => blk: {
                if (cb_fn.args.len != 1 or GuardedList.at(args, 0).ty != in_elem_ty) break :blk false;
                const res_info = self.inspectTryType(result_ty) orelse break :blk false;
                const cb_info = self.inspectTryType(cb_fn.ret) orelse break :blk false;
                break :blk cb_info.ok_payload_ty == out_elem_ty and cb_info.err_payload_ty == res_info.err_payload_ty;
            },
            .keep_if_try, .keep_if_try_bang => blk: {
                if (cb_fn.args.len != 1 or GuardedList.at(args, 0).ty != in_elem_ty) break :blk false;
                const res_info = self.inspectTryType(result_ty) orelse break :blk false;
                const cb_info = self.inspectTryType(cb_fn.ret) orelse break :blk false;
                break :blk cb_info.ok_payload_ty == self.prim_bool_ty and cb_info.err_payload_ty == res_info.err_payload_ty;
            },
            .fold_try => blk: {
                if (cb_fn.args.len != 2 or GuardedList.at(args, 0).ty != out_elem_ty or GuardedList.at(args, 1).ty != in_elem_ty) break :blk false;
                const res_info = self.inspectTryType(result_ty) orelse break :blk false;
                const cb_info = self.inspectTryType(cb_fn.ret) orelse break :blk false;
                break :blk cb_info.ok_payload_ty == out_elem_ty and cb_info.err_payload_ty == res_info.err_payload_ty;
            },
            .for_each_bang => cb_fn.args.len == 1 and
                GuardedList.at(args, 0).ty == in_elem_ty and
                isUnitType(self.program, cb_fn.ret),
            .len,
            .sum,
            .min,
            .max,
            .take_first,
            .drop_first,
            .repeat,
            .str_join_with,
            .none,
            => false,
        };
    }

    fn fuseInLetChain(
        self: *Context,
        enclosing_fn: Ast.FnId,
        let_expr_id: Ast.ExprId,
        use_counts: *collections.DenseMap(Ast.LocalId, u32),
    ) Allocator.Error!Stats {
        // Flatten `let_ { bind, value, rest }` (plus any trailing `.block`) into a statement list,
        // run the exact same block fusion matcher, and write back as a `.block` only if fusion fired.
        var stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer stmts.deinit(self.allocator);
        var cur = let_expr_id;
        while (self.program.getExpr(cur).data == .let_) {
            const l = self.program.getExpr(cur).data.let_;
            const sid = try self.program.addStmt(.{ .let_ = .{
                .pat = l.bind,
                .value = l.value,
                .recursive = false,
                .comptime_site = if (l.comptime_site) |cs| .some(cs) else .none,
            } });
            try stmts.append(self.allocator, sid);
            cur = l.rest;
        }
        if (self.program.getExpr(cur).data == .block) {
            const b = self.program.getExpr(cur).data.block;
            const span = self.program.stmtSpan(b.statements);
            for (0..b.statements.len) |i| try stmts.append(self.allocator, GuardedList.at(span, i));
            cur = b.final_expr;
        }
        return try self.fuseInStmtList(enclosing_fn, let_expr_id, &stmts, cur, use_counts);
    }

    fn fuseInBlock(
        self: *Context,
        enclosing_fn: Ast.FnId,
        block_expr_id: Ast.ExprId,
        use_counts: *collections.DenseMap(Ast.LocalId, u32),
    ) Allocator.Error!Stats {
        const block = self.program.getExpr(block_expr_id).data.block;
        var stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer stmts.deinit(self.allocator);
        {
            const span = self.program.stmtSpan(block.statements);
            try stmts.ensureTotalCapacity(self.allocator, block.statements.len);
            for (0..block.statements.len) |i| {
                stmts.appendAssumeCapacity(GuardedList.at(span, i));
            }
        }
        return try self.fuseInStmtList(enclosing_fn, block_expr_id, &stmts, block.final_expr, use_counts);
    }

    fn fuseInStmtList(
        self: *Context,
        enclosing_fn: Ast.FnId,
        block_expr_id: Ast.ExprId,
        stmts: *std.ArrayList(Ast.StmtId),
        initial_final_expr: Ast.ExprId,
        use_counts: *collections.DenseMap(Ast.LocalId, u32),
    ) Allocator.Error!Stats {
        var stats: Stats = .{};
        var final_expr = initial_final_expr;

        var changed = true;
        while (changed) {
            changed = false;

            // Rebuild block-local maps for the current statement list.
            var local_fn_refs = collections.DenseMap(Ast.LocalId, ResolvedFnRef).init(self.allocator);
            defer local_fn_refs.deinit();
            var local_aliases = collections.DenseMap(Ast.LocalId, Ast.LocalId).init(self.allocator);
            defer local_aliases.deinit();
            var local_def_stmt = collections.DenseMap(Ast.LocalId, usize).init(self.allocator);
            defer local_def_stmt.deinit();

            for (stmts.items, 0..) |sid, si| {
                switch (self.program.getStmt(sid)) {
                    .let_ => |l| {
                        if (!l.recursive and l.comptime_site == .none and self.program.getPat(l.pat).data == .bind) {
                            const bound = self.program.getPat(l.pat).data.bind;
                            try local_def_stmt.put(bound, si);
                            if (self.resolveFnRef(l.value, &local_fn_refs, &local_aliases)) |r| {
                                try local_fn_refs.put(bound, r);
                            } else if (self.program.getExpr(l.value).data == .local) {
                                try local_aliases.put(bound, self.program.getExpr(l.value).data.local);
                            }
                        }
                    },
                    .uninitialized, .expr, .expect, .dbg, .return_, .crash, .checked_error => {},
                }
            }

            // Scan from the end (final_expr, then statements backward) so we match maximal chains first.
            var candidate_count: usize = stmts.items.len + 1;
            while (candidate_count > 0) {
                candidate_count -= 1;
                const is_final = (candidate_count == stmts.items.len);
                const cand_stmt_idx: ?usize = if (is_final) null else candidate_count;
                const cand_expr: Ast.ExprId = if (is_final)
                    final_expr
                else switch (self.program.getStmt(stmts.items[candidate_count])) {
                    .let_ => |l| if (!l.recursive and l.comptime_site == .none) l.value else continue,
                    .expr => |e| e,
                    .uninitialized, .expect, .dbg, .return_, .crash, .checked_error => continue,
                };

                const cons_info = builtinListOpOfExpr(self.program, cand_expr) orelse continue;
                if (!cons_info.op.isConsumer()) continue;

                // Try to build a chain ending at `cand_expr`.
                if (try self.tryFuseChain(
                    enclosing_fn,
                    stmts,
                    cand_stmt_idx,
                    cand_expr,
                    cons_info.op,
                    cons_info.callee,
                    cons_info.call,
                    &local_fn_refs,
                    &local_aliases,
                    &local_def_stmt,
                    use_counts,
                )) |fused| {
                    defer self.allocator.free(fused.prefix_stmts);
                    var elim = fused.eliminated_stmts;
                    defer elim.deinit();

                    // Replace consumer expression and remove eliminated producer statements.
                    if (is_final) {
                        final_expr = fused.replacement_expr;
                    } else {
                        const sidx = cand_stmt_idx.?;
                        switch (self.program.getStmt(stmts.items[sidx])) {
                            .let_ => |l| {
                                const new_stmt = try self.program.addStmt(.{ .let_ = .{
                                    .pat = l.pat,
                                    .value = fused.replacement_expr,
                                    .recursive = l.recursive,
                                    .comptime_site = l.comptime_site,
                                } });
                                stmts.items[sidx] = new_stmt;
                            },
                            .expr => {
                                stmts.items[sidx] = try self.program.addStmt(.{ .expr = fused.replacement_expr });
                            },
                            .uninitialized, .expect, .dbg, .return_, .crash, .checked_error => unreachable, // only .let_ and .expr candidates enter tryFuseChain
                        }
                    }

                    // Rebuild `stmts`: drop eliminated producer statements and insert any prep statements
                    // right before the consumer.
                    var next_stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer next_stmts.deinit(self.allocator);
                    const insert_pos = cand_stmt_idx orelse stmts.items.len;
                    for (stmts.items, 0..) |sid, si| {
                        if (si == insert_pos) {
                            try next_stmts.appendSlice(self.allocator, fused.prefix_stmts);
                        }
                        if (!elim.contains(@intCast(si))) {
                            try next_stmts.append(self.allocator, sid);
                        }
                    }
                    if (insert_pos == stmts.items.len) {
                        try next_stmts.appendSlice(self.allocator, fused.prefix_stmts);
                    }

                    stmts.clearRetainingCapacity();
                    try stmts.appendSlice(self.allocator, next_stmts.items);

                    stats.fused_chains += 1;
                    stats.eliminated_stages += fused.eliminated_count;
                    changed = true;
                    break;
                }
            }
        }

        if (stats.fused_chains > 0) {
            if (stmts.items.len == 0) {
                // `sequenced.zig` forbids empty blocks; unwrap to `final_expr`.
                const f = self.program.getExpr(final_expr);
                self.program.setExprData(block_expr_id, f.data);
            } else {
                const new_span = try self.program.addStmtSpan(stmts.items);
                self.program.setExprData(block_expr_id, .{ .block = .{
                    .statements = new_span,
                    .final_expr = final_expr,
                } });
            }
        }

        return stats;
    }

    const FusedResult = struct {
        replacement_expr: Ast.ExprId,
        prefix_stmts: []Ast.StmtId,
        eliminated_stmts: collections.DenseMap(u32, void),
        eliminated_count: u32,
    };

    fn listElemType(self: *const Context, list_ty: Type.TypeId) ?Type.TypeId {
        const resolved = unwrapNamedBacking(self.program, list_ty);
        return switch (self.program.types.get(resolved)) {
            .list => |elem| elem,
            .primitive, .named, .record, .tuple, .tag_union, .box, .func, .zst, .hole, .erased => null,
        };
    }

    fn tryFuseChain(
        self: *Context,
        enclosing_fn: Ast.FnId,
        stmts: *const std.ArrayList(Ast.StmtId),
        cons_stmt_idx: ?usize,
        cons_expr: Ast.ExprId,
        cons_op: BuiltinListOp,
        cons_callee: Ast.FnId,
        cons_call: Mono.CallProc,
        local_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        local_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        local_def_stmt: *const collections.DenseMap(Ast.LocalId, usize),
        use_counts: *const collections.DenseMap(Ast.LocalId, u32),
    ) Allocator.Error!?FusedResult {
        // Parse consumer arguments.
        const cons_args = self.program.exprSpan(cons_call.args);
        const expected_cons_arity: usize = switch (cons_op) {
            .len, .sum, .min, .max => 1,
            .keep_if, .drop_if, .map, .keep_oks, .keep_errs, .map_with_index, .count_if, .any, .all, .find_first, .join_map, .take_first, .drop_first, .str_join_with, .map_try, .keep_if_try, .for_each_bang, .map_try_bang, .keep_if_try_bang => 2,
            .fold, .fold_with_index, .fold_try => 3,
            .repeat,
            .none,
            => return null,
        };
        if (cons_call.args.len != expected_cons_arity) return null;

        const cons_list_arg = GuardedList.at(cons_args, 0);
        const cons_in_elem = self.listElemType(self.program.getExpr(cons_list_arg).ty) orelse return null;
        const cons_res_ty = self.program.getExpr(cons_expr).ty;
        const cons_out_elem: Type.TypeId = switch (cons_op) {
            .map, .map_with_index, .keep_if, .drop_if, .keep_oks, .keep_errs, .join_map, .take_first, .drop_first => self.listElemType(cons_res_ty) orelse return null,
            .fold, .fold_with_index, .count_if, .any, .all, .len, .find_first, .sum, .min, .max, .str_join_with => cons_res_ty,
            .map_try, .map_try_bang => blk_mt: {
                const info = self.inspectTryType(cons_res_ty) orelse return null;
                break :blk_mt self.listElemType(info.ok_payload_ty) orelse return null;
            },
            .keep_if_try, .keep_if_try_bang => blk_kit: {
                const info = self.inspectTryType(cons_res_ty) orelse return null;
                const elem = self.listElemType(info.ok_payload_ty) orelse return null;
                if (elem != cons_in_elem) return null;
                break :blk_kit elem;
            },
            .fold_try => (self.inspectTryType(cons_res_ty) orelse return null).ok_payload_ty,
            .for_each_bang => blk_fe: {
                if (!isUnitType(self.program, cons_res_ty)) return null;
                break :blk_fe cons_res_ty;
            },
            .repeat,
            .none,
            => return null,
        };

        if ((cons_op == .any or cons_op == .all) and cons_res_ty != self.prim_bool_ty) return null;
        if ((cons_op == .len or cons_op == .count_if) and cons_res_ty != self.u64_ty) return null;
        if ((cons_op == .take_first or cons_op == .drop_first) and cons_in_elem != cons_out_elem) return null;
        if (cons_op == .find_first) {
            const info = self.inspectTryType(cons_res_ty) orelse return null;
            if (info.ok_payload_ty != cons_in_elem) return null;
            if (self.inspectUnitTagUnion(info.err_payload_ty, "NotFound") == null) return null;
        }
        if (cons_op == .sum) {
            if (builtinNumericPrim(self.program, cons_in_elem) == null) return null;
            if (cons_res_ty != cons_in_elem) return null;
        }
        if (cons_op == .min or cons_op == .max) {
            if (builtinNumericPrim(self.program, cons_in_elem) == null) return null;
            const info = self.inspectTryType(cons_res_ty) orelse return null;
            if (info.ok_payload_ty != cons_in_elem) return null;
            if (self.inspectUnitTagUnion(info.err_payload_ty, "ListWasEmpty") == null) return null;
        }

        // For `List.fold` / `List.fold_with_index` / `List.fold_try`, `init_expr` is hoisted into
        // `prefix_stmts` ahead of the loop, so non-local `init_expr` must be pure & total.
        const fold_init_expr: ?Ast.ExprId = if (cons_op == .fold or cons_op == .fold_with_index or cons_op == .fold_try) blk_init: {
            const ie = GuardedList.at(cons_args, 1);
            if (self.program.getExpr(ie).ty != cons_out_elem) return null;
            if (self.program.getExpr(ie).data != .local and !(try self.isExprPureTotal(ie))) return null;
            break :blk_init ie;
        } else null;

        // For `List.take_first` / `List.drop_first`, `n_expr` is hoisted into `prefix_stmts`.
        const cons_count_expr: ?Ast.ExprId = if (cons_op == .take_first or cons_op == .drop_first) blk_cnt: {
            const ne = GuardedList.at(cons_args, 1);
            if (self.program.getExpr(ne).ty != self.u64_ty) return null;
            if (self.program.getExpr(ne).data != .local and !(try self.isExprPureTotal(ne))) return null;
            break :blk_cnt ne;
        } else null;

        // For `Str.join_with`, `sep_expr` is hoisted into `prefix_stmts`, so non-local
        // `sep_expr` must be pure & total to preserve exact crash ordering.
        const cons_sep_expr: ?Ast.ExprId = if (cons_op == .str_join_with) blk_sep: {
            if (!isBuiltinStrType(self.program, cons_res_ty)) return null;
            if (cons_in_elem != cons_res_ty) return null;
            const se = GuardedList.at(cons_args, 1);
            if (self.program.getExpr(se).ty != cons_res_ty) return null;
            if (self.program.getExpr(se).data != .local and !(try self.isExprPureTotal(se))) return null;
            break :blk_sep se;
        } else null;

        // Collect stages in reverse order (consumer first, walking back through single-use producers).
        var rev_stages: std.ArrayList(Stage) = .empty;
        defer rev_stages.deinit(self.allocator);

        var eliminated_locals = collections.DenseMap(Ast.LocalId, void).init(self.allocator);
        defer eliminated_locals.deinit();

        var visiting = collections.DenseMap(Ast.FnId, void).init(self.allocator);
        defer visiting.deinit();

        const cons_cb: ?ResolvedCallback = switch (cons_op) {
            .len, .sum, .min, .max, .take_first, .drop_first, .str_join_with => null,
            .keep_if, .drop_if, .map, .keep_oks, .keep_errs, .map_with_index, .count_if, .any, .all, .find_first, .join_map, .map_try, .keep_if_try => blk: {
                const ref = self.resolveFnRef(GuardedList.at(cons_args, 1), local_fn_refs, local_aliases) orelse return null;
                if (!self.callbackSignatureMatches(cons_op, ref.fn_id, cons_in_elem, cons_out_elem, cons_res_ty)) return null;
                var budget: u32 = 0;
                const tc = try self.analyzeCallback(ref.fn_id, ref.captures, local_fn_refs, local_aliases, &visiting, 0, &budget);
                if (tc == .rejected) return null;
                if (tc == .may_trap_guardable and budget > MaxGuardableBodyExprs) return null;
                break :blk .{ .fn_id = ref.fn_id, .captures = ref.captures, .trap_class = tc };
            },
            .fold, .fold_with_index, .fold_try => blk: {
                const ref = self.resolveFnRef(GuardedList.at(cons_args, 2), local_fn_refs, local_aliases) orelse return null;
                if (!self.callbackSignatureMatches(cons_op, ref.fn_id, cons_in_elem, cons_out_elem, cons_res_ty)) return null;
                var budget: u32 = 0;
                const tc = try self.analyzeCallback(ref.fn_id, ref.captures, local_fn_refs, local_aliases, &visiting, 0, &budget);
                if (tc == .rejected) return null;
                if (tc == .may_trap_guardable and budget > MaxGuardableBodyExprs) return null;
                break :blk .{ .fn_id = ref.fn_id, .captures = ref.captures, .trap_class = tc };
            },
            .for_each_bang, .map_try_bang, .keep_if_try_bang => blk_fx: {
                // Effectful consumer callbacks may contain hosted calls, loops, `dbg`/`expect`,
                // or indirect calls: we never clone or restrict their bodies, and we require every
                // preceding producer stage to be pure & `.total` (checked below).
                const ref = self.resolveFnRef(GuardedList.at(cons_args, 1), local_fn_refs, local_aliases) orelse return null;
                if (!self.callbackSignatureMatches(cons_op, ref.fn_id, cons_in_elem, cons_out_elem, cons_res_ty)) return null;
                const cb_fn = self.program.getFn(ref.fn_id);
                if (cb_fn.captures.len != ref.captures.len) return null;
                const fn_caps = self.program.typedLocalSpan(cb_fn.captures);
                const ref_caps = self.program.captureOperandSpan(ref.captures);
                for (0..ref.captures.len) |ci| {
                    const cap_param = GuardedList.at(fn_caps, ci);
                    const cap_op = GuardedList.at(ref_caps, ci);
                    if (cap_param.ty != self.program.getExpr(cap_op.value).ty) return null;
                    if (self.program.getExpr(cap_op.value).data != .local and !(try self.isExprPureTotal(cap_op.value))) return null;
                }
                break :blk_fx .{ .fn_id = ref.fn_id, .captures = ref.captures, .trap_class = .may_trap_unguardable };
            },
            .repeat,
            .none,
            => return null,
        };

        try rev_stages.append(self.allocator, .{
            .op = cons_op,
            .callee = cons_callee,
            .call_expr = cons_expr,
            .stmt_index = cons_stmt_idx,
            .bound_local = null,
            .callback = cons_cb,
            .init_expr = fold_init_expr,
            .count_expr = cons_count_expr,
            .sep_expr = cons_sep_expr,
            .result_ty = cons_res_ty,
            .in_elem_ty = cons_in_elem,
            .out_elem_ty = cons_out_elem,
        });

        var cur_list_expr = cons_list_arg;
        var cur_upper_stmt_idx: usize = cons_stmt_idx orelse stmts.items.len;
        var root_source: RootSource = .{ .list = cur_list_expr };
        var join_map_prod_count: u32 = 0;

        while (true) {
            const list_data = self.program.getExpr(cur_list_expr).data;
            if (list_data != .local) break;
            const list_local = list_data.local;
            if ((use_counts.get(list_local) orelse 0) != 1) break;
            const def_idx = local_def_stmt.get(list_local) orelse break;
            if (def_idx >= cur_upper_stmt_idx) break;

            // Verify every intervening statement between `def_idx` and `cur_upper_stmt_idx`
            // is pure & total and does not read any eliminated intermediate list local.
            var intervening_ok = true;
            for (def_idx + 1..cur_upper_stmt_idx) |mid| {
                if (!(try self.isStmtPureTotal(stmts.items[mid]))) {
                    intervening_ok = false;
                    break;
                }
                if (try self.stmtReadsAny(stmts.items[mid], &eliminated_locals)) {
                    intervening_ok = false;
                    break;
                }
            }
            if (!intervening_ok) break;

            const def_stmt = self.program.getStmt(stmts.items[def_idx]);
            const prod_expr = switch (def_stmt) {
                .let_ => |l| l.value,
                .uninitialized, .expr, .expect, .dbg, .return_, .crash, .checked_error => break,
            };
            const prod_info = builtinListOpOfExpr(self.program, prod_expr) orelse break;

            if (prod_info.op == .repeat) {
                if (prod_info.call.args.len != 2) break;
                const rep_args = self.program.exprSpan(prod_info.call.args);
                const val_expr = GuardedList.at(rep_args, 0);
                const cnt_expr = GuardedList.at(rep_args, 1);
                const rep_elem_ty = self.listElemType(self.program.getExpr(prod_expr).ty) orelse break;
                if (self.program.getExpr(val_expr).ty != rep_elem_ty) break;
                if (self.program.getExpr(cnt_expr).ty != self.u64_ty) break;
                if (self.program.getExpr(val_expr).data != .local and !(try self.isExprPureTotal(val_expr))) break;
                if (self.program.getExpr(cnt_expr).data != .local and !(try self.isExprPureTotal(cnt_expr))) break;
                try eliminated_locals.put(list_local, {});
                root_source = .{ .repeat = .{
                    .val_expr = val_expr,
                    .count_expr = cnt_expr,
                    .stmt_index = def_idx,
                } };
                break;
            }

            if (!prod_info.op.isProducer()) break;
            if (prod_info.call.args.len != 2) break;
            if (prod_info.op == .join_map and join_map_prod_count >= 1) break;

            const prod_args = self.program.exprSpan(prod_info.call.args);
            const prod_list_arg = GuardedList.at(prod_args, 0);
            const prod_in_elem = self.listElemType(self.program.getExpr(prod_list_arg).ty) orelse break;
            const prod_res_ty = self.program.getExpr(prod_expr).ty;
            const prod_out_elem = self.listElemType(prod_res_ty) orelse break;

            if (prod_info.op == .take_first or prod_info.op == .drop_first) {
                if (prod_in_elem != prod_out_elem) break;
                const ne = GuardedList.at(prod_args, 1);
                if (self.program.getExpr(ne).ty != self.u64_ty) break;
                if (self.program.getExpr(ne).data != .local and !(try self.isExprPureTotal(ne))) break;
                try eliminated_locals.put(list_local, {});
                try rev_stages.append(self.allocator, .{
                    .op = prod_info.op,
                    .callee = prod_info.callee,
                    .call_expr = prod_expr,
                    .stmt_index = def_idx,
                    .bound_local = list_local,
                    .callback = null,
                    .init_expr = null,
                    .count_expr = ne,
                    .result_ty = prod_res_ty,
                    .in_elem_ty = prod_in_elem,
                    .out_elem_ty = prod_out_elem,
                });
                cur_list_expr = prod_list_arg;
                root_source = .{ .list = cur_list_expr };
                cur_upper_stmt_idx = def_idx;
                continue;
            }

            const ref = self.resolveFnRef(GuardedList.at(prod_args, 1), local_fn_refs, local_aliases) orelse break;
            if (!self.callbackSignatureMatches(prod_info.op, ref.fn_id, prod_in_elem, prod_out_elem, prod_res_ty)) break;
            var budget: u32 = 0;
            const tc = try self.analyzeCallback(ref.fn_id, ref.captures, local_fn_refs, local_aliases, &visiting, 0, &budget);
            if (tc == .rejected) break;
            if (tc == .may_trap_guardable and budget > MaxGuardableBodyExprs) break;

            if (prod_info.op == .join_map) join_map_prod_count += 1;
            try eliminated_locals.put(list_local, {});
            try rev_stages.append(self.allocator, .{
                .op = prod_info.op,
                .callee = prod_info.callee,
                .call_expr = prod_expr,
                .stmt_index = def_idx,
                .bound_local = list_local,
                .callback = .{ .fn_id = ref.fn_id, .captures = ref.captures, .trap_class = tc },
                .init_expr = null,
                .count_expr = null,
                .result_ty = prod_res_ty,
                .in_elem_ty = prod_in_elem,
                .out_elem_ty = prod_out_elem,
            });
            cur_list_expr = prod_list_arg;
            root_source = .{ .list = cur_list_expr };
            cur_upper_stmt_idx = def_idx;
        }

        // Need at least 1 eliminated producer (either `len >= 2` or a `List.repeat` root).
        if (rev_stages.items.len < 2 and root_source != .repeat) return null;

        // Reverse into execution order: stages[0..k-2] are producers, stages[k-1] is consumer.
        std.mem.reverse(Stage, rev_stages.items);
        const stages = rev_stages.items;

        // Verify crash-ordering legality across the whole chain.
        const is_short_circuit = (cons_op == .any or cons_op == .all or cons_op == .find_first);
        const must_be_total_prefix = is_short_circuit or isTryConsumer(cons_op) or isEffectfulConsumer(cons_op);
        var earlier_may_trap = false;
        var has_join_map_prod = false;
        var has_any_counter = false;
        var seen_non_1to1 = false;
        for (stages, 0..) |st, si| {
            if (si + 1 < stages.len and st.op == .join_map) has_join_map_prod = true;
            if (st.op == .take_first or st.op == .drop_first or ((st.op == .map_with_index or st.op == .fold_with_index) and seen_non_1to1)) {
                has_any_counter = true;
            }
            if (isNonOneToOneProducer(st.op)) seen_non_1to1 = true;

            const st_tc: TrapClass = if (st.callback) |cb|
                cb.trap_class
            else if (st.op == .sum) blk_sum: {
                const p = builtinNumericPrim(self.program, st.in_elem_ty).?;
                break :blk_sum if (isIntegerPrimitive(p)) TrapClass.may_trap_guardable else TrapClass.total;
            } else .total;
            if (must_be_total_prefix and si + 1 < stages.len and st_tc.mayTrap()) {
                // Short-circuiting (`any`/`all`/`find_first`/`*_try`) and effectful (`*!`)
                // consumers cannot skip or reorder a preceding stage that may trap.
                return null;
            }
            if (cons_op == .len and (st.op == .map or st.op == .map_with_index) and st_tc.mayTrap()) {
                // Dropping a `map` / `map_with_index` before `len` cannot skip a trapping transform.
                return null;
            }
            if (si > 0 and earlier_may_trap and st_tc == .may_trap_unguardable) {
                return null;
            }
            if (st_tc.mayTrap()) earlier_may_trap = true;
        }
        // Short-circuit consumer inside `join_map` currently assumes zero extra loop state params;
        // `*_try` consumers combine accumulator state with early `Err` exit and decline `join_map`.
        if (has_join_map_prod and is_short_circuit and has_any_counter) return null;
        if (has_join_map_prod and isTryConsumer(cons_op)) return null;

        // Build fused loop + any cold-drain & guarded helpers!
        return try self.emitFusedPipeline(
            enclosing_fn,
            root_source,
            stages,
            local_fn_refs,
            local_aliases,
        );
    }

    /// Flatten all non-`fn_ref` leaf capture locals needed by a callback (recursively
    /// expanding any capture-bound `fn_ref`s) into `out_locals` (deduplicated).
    fn collectFlatCaptureLocals(
        self: *Context,
        fn_id: Ast.FnId,
        captures: Ast.Span(Ast.CaptureOperand),
        local_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        local_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        prefix_stmts: *std.ArrayList(Ast.StmtId),
        cap_expr_locals: *collections.DenseMap(Ast.ExprId, Ast.LocalId),
        out_locals: *std.ArrayList(Ast.LocalId),
        seen_locals: *collections.DenseMap(Ast.LocalId, void),
        depth: u32,
    ) Allocator.Error!void {
        if (depth > MaxCallbackDepth) return;
        const op_caps = self.program.captureOperandSpan(captures);
        for (0..captures.len) |ci| {
            const op = GuardedList.at(op_caps, ci);
            if (self.resolveFnRef(op.value, local_fn_refs, local_aliases)) |nested| {
                try self.collectFlatCaptureLocals(
                    nested.fn_id,
                    nested.captures,
                    local_fn_refs,
                    local_aliases,
                    prefix_stmts,
                    cap_expr_locals,
                    out_locals,
                    seen_locals,
                    depth + 1,
                );
            } else {
                const loc = try self.materializeCaptureLocal(op.value, prefix_stmts, cap_expr_locals);
                if (!seen_locals.contains(loc)) {
                    try seen_locals.put(loc, {});
                    try out_locals.append(self.allocator, loc);
                }
            }
        }
        _ = fn_id;
    }

    fn materializeCaptureLocal(
        self: *Context,
        expr_id: Ast.ExprId,
        prefix_stmts: *std.ArrayList(Ast.StmtId),
        cap_expr_locals: *collections.DenseMap(Ast.ExprId, Ast.LocalId),
    ) Allocator.Error!Ast.LocalId {
        if (self.program.getExpr(expr_id).data == .local) {
            return self.program.getExpr(expr_id).data.local;
        }
        if (cap_expr_locals.get(expr_id)) |existing| return existing;
        const copy_expr = try BodyCopy.copy(self.program, expr_id);
        const loc = try self.freshLocal(self.program.getExpr(copy_expr).ty);
        try prefix_stmts.append(self.allocator, try self.addLetLocal(loc, copy_expr));
        try cap_expr_locals.put(expr_id, loc);
        return loc;
    }

    fn emitFusedPipeline(
        self: *Context,
        enclosing_fn: Ast.FnId,
        root_source: RootSource,
        stages: []const Stage,
        local_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        local_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
    ) Allocator.Error!FusedResult {
        const chain_ord = self.chain_ordinal;
        self.chain_ordinal += 1;

        var prefix_stmts: std.ArrayList(Ast.StmtId) = .empty;
        errdefer prefix_stmts.deinit(self.allocator);

        var cap_expr_locals = collections.DenseMap(Ast.ExprId, Ast.LocalId).init(self.allocator);
        defer cap_expr_locals.deinit();

        const root_is_repeat = root_source == .repeat;
        // Bind root list (or repeated element value) and `len_local`.
        const xs_local: Ast.LocalId = switch (root_source) {
            .list => |root_list_expr| if (self.program.getExpr(root_list_expr).data == .local)
                self.program.getExpr(root_list_expr).data.local
            else blk: {
                const copy_xs = try BodyCopy.copy(self.program, root_list_expr);
                const loc = try self.freshLocal(self.program.getExpr(copy_xs).ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(loc, copy_xs));
                break :blk loc;
            },
            .repeat => |rep| if (self.program.getExpr(rep.val_expr).data == .local)
                self.program.getExpr(rep.val_expr).data.local
            else blk: {
                const copy_v = try BodyCopy.copy(self.program, rep.val_expr);
                const loc = try self.freshLocal(self.program.getExpr(copy_v).ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(loc, copy_v));
                break :blk loc;
            },
        };
        const xs_ty = self.program.getLocal(xs_local).ty;

        const len_local: Ast.LocalId = switch (root_source) {
            .list => blk: {
                const loc = try self.freshLocal(self.u64_ty);
                const xs_ref = try self.addLocalExpr(xs_local);
                const len_expr = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .list_len,
                    .args = try self.program.addExprSpan(&.{xs_ref}),
                } } });
                try prefix_stmts.append(self.allocator, try self.addLetLocal(loc, len_expr));
                break :blk loc;
            },
            .repeat => |rep| if (self.program.getExpr(rep.count_expr).data == .local)
                self.program.getExpr(rep.count_expr).data.local
            else blk: {
                const copy_c = try BodyCopy.copy(self.program, rep.count_expr);
                const loc = try self.freshLocal(self.u64_ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(loc, copy_c));
                break :blk loc;
            },
        };

        // `let zero_u64 = 0`, `let one_u64 = 1`
        const zero_local = try self.freshLocal(self.u64_ty);
        try prefix_stmts.append(self.allocator, try self.addLetLocal(zero_local, try self.addIntLit(0, self.u64_ty)));
        const one_local = try self.freshLocal(self.u64_ty);
        try prefix_stmts.append(self.allocator, try self.addLetLocal(one_local, try self.addIntLit(1, self.u64_ty)));

        // Hoist `take_first` / `drop_first` count limits once before the loop.
        const stage_limit_local = try self.allocator.alloc(?Ast.LocalId, stages.len);
        defer self.allocator.free(stage_limit_local);
        @memset(stage_limit_local, null);
        for (stages, 0..) |st, si| {
            if (st.count_expr) |ce| {
                const copy_ce = try BodyCopy.copy(self.program, ce);
                const loc: Ast.LocalId = if (self.program.getExpr(copy_ce).data == .local)
                    self.program.getExpr(copy_ce).data.local
                else blk: {
                    const l = try self.freshLocal(self.u64_ty);
                    try prefix_stmts.append(self.allocator, try self.addLetLocal(l, copy_ce));
                    break :blk l;
                };
                stage_limit_local[si] = loc;
            }
        }

        // If stage 0 is a `drop_first(n)` producer, clamp the root loop start index directly to `min(n, len)`.
        const start_stage: usize = if (stages.len >= 2 and stages[0].op == .drop_first) 1 else 0;
        const start_idx_local: Ast.LocalId = if (start_stage == 1) blk_s0: {
            const n_loc = stage_limit_local[0].?;
            const lt_loc = try self.freshLocal(self.prim_bool_ty);
            const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_lt,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(n_loc),
                    try self.addLocalExpr(len_local),
                }),
            } } });
            try prefix_stmts.append(self.allocator, try self.addLetLocal(lt_loc, lt_e));
            const clamped_loc = try self.freshLocal(self.u64_ty);
            const clamped_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .if_ = .{
                .branches = try self.program.addIfBranchSpan(&.{.{
                    .cond = try self.addLocalExpr(lt_loc),
                    .body = try self.addLocalExpr(n_loc),
                }}),
                .final_else = try self.addLocalExpr(len_local),
            } } });
            try prefix_stmts.append(self.allocator, try self.addLetLocal(clamped_loc, clamped_e));
            break :blk_s0 clamped_loc;
        } else zero_local;

        // Locate optional `join_map` producer stage (at most one per chain).
        var jm_stage_idx: ?usize = null;
        for (stages[0 .. stages.len - 1], 0..) |st, si| {
            if (st.op == .join_map) {
                jm_stage_idx = si;
                break;
            }
        }
        const has_join_map_prod = jm_stage_idx != null;
        const jm_inner_list_param: ?Ast.LocalId = if (jm_stage_idx) |jmi|
            try self.freshLocal(stages[jmi].result_ty)
        else
            null;
        const jm_next_inner_idx_param: ?Ast.LocalId = if (jm_stage_idx != null)
            try self.freshLocal(self.u64_ty)
        else
            null;

        // Pre-allocate `loop_params` / `loop_inits` before building cold drains so
        // per-stage `u64` counter params can be threaded through `drain_caps`.
        const consumer = stages[stages.len - 1];
        const idx_param = try self.freshLocal(self.u64_ty);

        var loop_params: std.ArrayList(Ast.TypedLocal) = .empty;
        defer loop_params.deinit(self.allocator);
        var loop_inits: std.ArrayList(Ast.ExprId) = .empty;
        defer loop_inits.deinit(self.allocator);

        try loop_params.append(self.allocator, .{ .local = idx_param, .ty = self.u64_ty });
        try loop_inits.append(self.allocator, try self.addLocalExpr(start_idx_local));

        var bool_locals: ?BoolLocals = null;
        const need_bool_locals = consumer.op == .any or
            consumer.op == .all or
            consumer.op == .min or
            consumer.op == .max or
            consumer.op == .str_join_with or
            (consumer.op == .sum and isFloatPrimitive(builtinNumericPrim(self.program, consumer.in_elem_ty).?));
        if (need_bool_locals) {
            const true_loc = try self.freshLocal(self.prim_bool_ty);
            const true_expr = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_eq,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(zero_local),
                    try self.addLocalExpr(zero_local),
                }),
            } } });
            try prefix_stmts.append(self.allocator, try self.addLetLocal(true_loc, true_expr));

            const false_loc = try self.freshLocal(self.prim_bool_ty);
            const false_expr = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_lt,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(zero_local),
                    try self.addLocalExpr(zero_local),
                }),
            } } });
            try prefix_stmts.append(self.allocator, try self.addLetLocal(false_loc, false_expr));
            bool_locals = .{ .true_local = true_loc, .false_local = false_loc };
        }

        const stage_counter_param = try self.allocator.alloc(?Ast.LocalId, stages.len);
        defer self.allocator.free(stage_counter_param);
        @memset(stage_counter_param, null);
        const stage_counter_slot = try self.allocator.alloc(?usize, stages.len);
        defer self.allocator.free(stage_counter_slot);
        @memset(stage_counter_slot, null);
        const take_header_early_break = try self.allocator.alloc(bool, stages.len);
        defer self.allocator.free(take_header_early_break);
        @memset(take_header_early_break, false);
        var counter_param_to_slot = collections.DenseMap(Ast.LocalId, usize).init(self.allocator);
        defer counter_param_to_slot.deinit();

        var seen_non_1to1 = false;
        var seen_trap_before_stage = false;
        for (stages, 0..) |st, si| {
            const needs_counter = (si >= start_stage) and (st.op == .take_first or
                st.op == .drop_first or
                ((st.op == .map_with_index or st.op == .fold_with_index) and seen_non_1to1));
            if (needs_counter) {
                const slot = loop_params.items.len - 1;
                const cp = try self.freshLocal(self.u64_ty);
                try loop_params.append(self.allocator, .{ .local = cp, .ty = self.u64_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(zero_local));
                stage_counter_param[si] = cp;
                stage_counter_slot[si] = slot;
                try counter_param_to_slot.put(cp, slot);
                if (st.op == .take_first and !seen_trap_before_stage and (jm_stage_idx == null or si < jm_stage_idx.?)) {
                    take_header_early_break[si] = true;
                }
            }
            if (isNonOneToOneProducer(st.op)) seen_non_1to1 = true;
            if (st.callback) |cb| {
                if (cb.trap_class.mayTrap()) seen_trap_before_stage = true;
            }
        }

        var acc_slot: ?usize = null;
        var has_val_slot: ?usize = null;
        var sep_local: ?Ast.LocalId = null;
        var unit_local: ?Ast.LocalId = null;
        switch (consumer.op) {
            .fold, .fold_with_index, .fold_try => {
                const acc_ty = consumer.out_elem_ty;
                const init_copy = try BodyCopy.copy(self.program, consumer.init_expr.?);
                const init_loc: Ast.LocalId = if (self.program.getExpr(init_copy).data == .local)
                    self.program.getExpr(init_copy).data.local
                else blk: {
                    const l = try self.freshLocal(acc_ty);
                    try prefix_stmts.append(self.allocator, try self.addLetLocal(l, init_copy));
                    break :blk l;
                };
                const ap = try self.freshLocal(acc_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = acc_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(init_loc));
            },
            .count_if, .len => {
                const ap = try self.freshLocal(self.u64_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = self.u64_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(zero_local));
            },
            .map, .map_with_index, .keep_if, .drop_if, .keep_oks, .keep_errs, .join_map, .take_first, .drop_first => {
                // Pre-allocate `list_with_capacity(len)` of output list type.
                const len_ref = try self.addLocalExpr(len_local);
                const out_init_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .low_level = .{
                    .op = .list_with_capacity,
                    .args = try self.program.addExprSpan(&.{len_ref}),
                } } });
                const out_init_loc = try self.freshLocal(consumer.result_ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(out_init_loc, out_init_expr));
                const ap = try self.freshLocal(consumer.result_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = consumer.result_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(out_init_loc));
            },
            .sum => {
                const prim = builtinNumericPrim(self.program, consumer.in_elem_ty).?;
                const zero_num = try self.addZeroNumericLit(consumer.in_elem_ty, prim);
                const zero_num_loc = try self.freshLocal(consumer.in_elem_ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(zero_num_loc, zero_num));
                if (isFloatPrimitive(prim)) {
                    const hv = try self.freshLocal(self.prim_bool_ty);
                    has_val_slot = loop_params.items.len - 1;
                    try loop_params.append(self.allocator, .{ .local = hv, .ty = self.prim_bool_ty });
                    try loop_inits.append(self.allocator, try self.addLocalExpr(bool_locals.?.false_local));
                }
                const ap = try self.freshLocal(consumer.in_elem_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = consumer.in_elem_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(zero_num_loc));
            },
            .min, .max => {
                const prim = builtinNumericPrim(self.program, consumer.in_elem_ty).?;
                const zero_num = try self.addZeroNumericLit(consumer.in_elem_ty, prim);
                const zero_num_loc = try self.freshLocal(consumer.in_elem_ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(zero_num_loc, zero_num));
                const hv = try self.freshLocal(self.prim_bool_ty);
                has_val_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = hv, .ty = self.prim_bool_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(bool_locals.?.false_local));
                const ap = try self.freshLocal(consumer.in_elem_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = consumer.in_elem_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(zero_num_loc));
            },
            .str_join_with => {
                const se = consumer.sep_expr.?;
                sep_local = if (self.program.getExpr(se).data == .local)
                    self.program.getExpr(se).data.local
                else blk_sep: {
                    const copy_se = try BodyCopy.copy(self.program, se);
                    const l = try self.freshLocal(consumer.result_ty);
                    try prefix_stmts.append(self.allocator, try self.addLetLocal(l, copy_se));
                    break :blk_sep l;
                };
                const init_str_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .low_level = .{
                    .op = .str_with_capacity,
                    .args = try self.program.addExprSpan(&.{try self.addLocalExpr(zero_local)}),
                } } });
                const init_str_loc = try self.freshLocal(consumer.result_ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(init_str_loc, init_str_expr));
                const hv = try self.freshLocal(self.prim_bool_ty);
                has_val_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = hv, .ty = self.prim_bool_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(bool_locals.?.false_local));
                const ap = try self.freshLocal(consumer.result_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = consumer.result_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(init_str_loc));
            },
            .map_try, .map_try_bang, .keep_if_try, .keep_if_try_bang => {
                const res_info = self.inspectTryType(consumer.result_ty).?;
                const out_list_ty = res_info.ok_payload_ty;
                const len_ref = try self.addLocalExpr(len_local);
                const out_init_expr = try self.program.addExpr(.{ .ty = out_list_ty, .data = .{ .low_level = .{
                    .op = .list_with_capacity,
                    .args = try self.program.addExprSpan(&.{len_ref}),
                } } });
                const out_init_loc = try self.freshLocal(out_list_ty);
                try prefix_stmts.append(self.allocator, try self.addLetLocal(out_init_loc, out_init_expr));
                const ap = try self.freshLocal(out_list_ty);
                acc_slot = loop_params.items.len - 1;
                try loop_params.append(self.allocator, .{ .local = ap, .ty = out_list_ty });
                try loop_inits.append(self.allocator, try self.addLocalExpr(out_init_loc));
            },
            .for_each_bang => {
                const u_loc = try self.freshLocal(consumer.result_ty);
                const u_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .unit });
                try prefix_stmts.append(self.allocator, try self.addLetLocal(u_loc, u_expr));
                unit_local = u_loc;
            },
            .any, .all, .find_first => {},
            .repeat,
            .none,
            => unreachable, // consumer.op.isConsumer() verified
        }

        // Prepare stage callees:
        const StageCallSpec = struct {
            callee: ?Ast.FnId = null,
            extra_args: []Ast.LocalId = &.{},
            pass_xs_and_next_idx: bool = false,
            raw_captures: Ast.Span(Ast.CaptureOperand) = .empty(),
            uses_raw_captures: bool = false,
        };
        const call_specs = try self.allocator.alloc(StageCallSpec, stages.len);
        defer {
            for (call_specs) |sp| {
                if (sp.extra_args.len > 0) self.allocator.free(sp.extra_args);
            }
            self.allocator.free(call_specs);
        }
        for (call_specs) |*sp| sp.* = .{};

        // Pre-collect flat capture locals per stage for cold drains & clones.
        const stage_flat_caps = try self.allocator.alloc([]Ast.LocalId, stages.len);
        @memset(stage_flat_caps, &.{});
        defer {
            for (stage_flat_caps) |s| {
                if (s.len > 0) self.allocator.free(s);
            }
            self.allocator.free(stage_flat_caps);
        }
        for (stages, 0..) |st, si| {
            if (st.callback) |cb| {
                if (isEffectfulConsumer(st.op)) {
                    // Hoist any non-local capture operands once before the loop while keeping
                    // raw captures intact for direct `call_proc` (never cloning effectful bodies).
                    const op_caps = self.program.captureOperandSpan(cb.captures);
                    for (0..cb.captures.len) |ci| {
                        const op = GuardedList.at(op_caps, ci);
                        _ = try self.materializeCaptureLocal(op.value, &prefix_stmts, &cap_expr_locals);
                    }
                    continue;
                }
                var cap_list: std.ArrayList(Ast.LocalId) = .empty;
                defer cap_list.deinit(self.allocator);
                var seen = collections.DenseMap(Ast.LocalId, void).init(self.allocator);
                defer seen.deinit();
                try self.collectFlatCaptureLocals(
                    cb.fn_id,
                    cb.captures,
                    local_fn_refs,
                    local_aliases,
                    &prefix_stmts,
                    &cap_expr_locals,
                    &cap_list,
                    &seen,
                    0,
                );
                stage_flat_caps[si] = try cap_list.toOwnedSlice(self.allocator);
            }
        }

        // Plain capture-free clones for stages (built lazily for `cold_drain` or devirtualization).
        const plain_clones = try self.allocator.alloc(?Ast.FnId, stages.len);
        defer self.allocator.free(plain_clones);
        @memset(plain_clones, null);

        var sum_drain_fn: ?Ast.FnId = null;
        var sum_drain_caps: []Ast.LocalId = &.{};
        defer if (sum_drain_caps.len > 0) self.allocator.free(sum_drain_caps);

        var earlier_may_trap = false;
        for (stages, 0..) |st, si| {
            const need_drain_here = if (st.callback) |cb|
                (earlier_may_trap and cb.trap_class == .may_trap_guardable)
            else
                (st.op == .sum and earlier_may_trap and isIntegerPrimitive(builtinNumericPrim(self.program, st.in_elem_ty).?));

            if (need_drain_here) {
                var drain_caps_list: std.ArrayList(Ast.LocalId) = .empty;
                defer drain_caps_list.deinit(self.allocator);
                var drain_seen = collections.DenseMap(Ast.LocalId, void).init(self.allocator);
                defer drain_seen.deinit();
                if (root_is_repeat) {
                    try drain_seen.put(len_local, {});
                    try drain_caps_list.append(self.allocator, len_local);
                }
                const drain_after_jm = jm_stage_idx != null and si > jm_stage_idx.?;
                if (drain_after_jm) {
                    try drain_seen.put(jm_inner_list_param.?, {});
                    try drain_caps_list.append(self.allocator, jm_inner_list_param.?);
                    try drain_seen.put(jm_next_inner_idx_param.?, {});
                    try drain_caps_list.append(self.allocator, jm_next_inner_idx_param.?);
                }
                for (start_stage..si) |pj| {
                    for (stage_flat_caps[pj]) |cloc| {
                        if (!drain_seen.contains(cloc)) {
                            try drain_seen.put(cloc, {});
                            try drain_caps_list.append(self.allocator, cloc);
                        }
                    }
                    if (stage_counter_param[pj]) |cp| {
                        if (!drain_seen.contains(cp)) {
                            try drain_seen.put(cp, {});
                            try drain_caps_list.append(self.allocator, cp);
                        }
                    }
                    if (stage_limit_local[pj]) |lim| {
                        if (!drain_seen.contains(lim)) {
                            try drain_seen.put(lim, {});
                            try drain_caps_list.append(self.allocator, lim);
                        }
                    }
                    if (stages[pj].callback) |pcb| {
                        if (plain_clones[pj] == null) {
                            plain_clones[pj] = try self.buildPlainClone(
                                enclosing_fn,
                                pcb.fn_id,
                                pcb.captures,
                                stage_flat_caps[pj],
                                local_fn_refs,
                                local_aliases,
                                &cap_expr_locals,
                                chain_ord,
                                @intCast(pj),
                            );
                        }
                    }
                }
                const drain_caps = drain_caps_list.items;
                const drain_fn = try self.buildColdDrainFn(
                    enclosing_fn,
                    xs_ty,
                    root_is_repeat,
                    if (root_is_repeat) len_local else null,
                    start_stage,
                    if (drain_after_jm) jm_stage_idx else null,
                    if (drain_after_jm) jm_inner_list_param else null,
                    if (drain_after_jm) jm_next_inner_idx_param else null,
                    stages[0..si],
                    plain_clones[0..si],
                    stage_flat_caps[0..si],
                    stage_counter_param[0..si],
                    stage_limit_local[0..si],
                    drain_caps,
                    chain_ord,
                    @intCast(si),
                );
                if (st.callback) |cb| {
                    var g_caps_list: std.ArrayList(Ast.LocalId) = .empty;
                    defer g_caps_list.deinit(self.allocator);
                    var g_seen = collections.DenseMap(Ast.LocalId, void).init(self.allocator);
                    defer g_seen.deinit();
                    for (stage_flat_caps[si]) |cloc| {
                        if (!g_seen.contains(cloc)) {
                            try g_seen.put(cloc, {});
                            try g_caps_list.append(self.allocator, cloc);
                        }
                    }
                    for (drain_caps) |cloc| {
                        if (!g_seen.contains(cloc)) {
                            try g_seen.put(cloc, {});
                            try g_caps_list.append(self.allocator, cloc);
                        }
                    }
                    const guarded_fn = try self.buildGuardedClone(
                        enclosing_fn,
                        cb.fn_id,
                        cb.captures,
                        g_caps_list.items,
                        drain_fn,
                        drain_caps,
                        xs_ty,
                        local_fn_refs,
                        local_aliases,
                        &cap_expr_locals,
                        chain_ord,
                        @intCast(si),
                    );
                    call_specs[si] = .{
                        .callee = guarded_fn,
                        .extra_args = try g_caps_list.toOwnedSlice(self.allocator),
                        .pass_xs_and_next_idx = true,
                        .uses_raw_captures = false,
                    };
                } else {
                    sum_drain_fn = drain_fn;
                    sum_drain_caps = try drain_caps_list.toOwnedSlice(self.allocator);
                }
            } else if (st.callback) |cb| {
                const has_fn_ref_capture = !isEffectfulConsumer(st.op) and self.hasResolvedFnRefCapture(cb.captures, local_fn_refs, local_aliases);
                if (has_fn_ref_capture) {
                    if (plain_clones[si] == null) {
                        plain_clones[si] = try self.buildPlainClone(
                            enclosing_fn,
                            cb.fn_id,
                            cb.captures,
                            stage_flat_caps[si],
                            local_fn_refs,
                            local_aliases,
                            &cap_expr_locals,
                            chain_ord,
                            @intCast(si),
                        );
                    }
                    call_specs[si] = .{
                        .callee = plain_clones[si].?,
                        .extra_args = try self.allocator.dupe(Ast.LocalId, stage_flat_caps[si]),
                        .pass_xs_and_next_idx = false,
                        .uses_raw_captures = false,
                    };
                } else {
                    call_specs[si] = .{
                        .callee = cb.fn_id,
                        .raw_captures = cb.captures,
                        .uses_raw_captures = true,
                    };
                }
            }

            if (st.callback) |cb| {
                if (cb.trap_class.mayTrap()) earlier_may_trap = true;
            }
        }

        // Initial extra loop state values (`loop_params[1..]`).
        const init_state_vals = try self.allocator.alloc(Ast.LocalId, loop_params.items.len - 1);
        defer self.allocator.free(init_state_vals);
        for (loop_params.items[1..], 0..) |lp, k| {
            init_state_vals[k] = lp.local;
        }

        const elem0_local: Ast.LocalId = if (root_is_repeat) xs_local else try self.freshLocal(stages[start_stage].in_elem_ty);
        const next_idx_local = try self.freshLocal(self.u64_ty);

        const outer_target: LoopTarget = .{
            .ret_ty = consumer.result_ty,
            .next_idx = next_idx_local,
            .is_inner = false,
        };
        const pipeline_expr = try self.emitStagesRecursive(
            stages,
            start_stage,
            elem0_local,
            idx_param,
            init_state_vals,
            stage_counter_slot,
            stage_limit_local,
            take_header_early_break,
            &counter_param_to_slot,
            jm_inner_list_param,
            jm_next_inner_idx_param,
            has_join_map_prod,
            acc_slot,
            has_val_slot,
            sum_drain_fn,
            sum_drain_caps,
            xs_local,
            next_idx_local,
            zero_local,
            one_local,
            outer_target,
            call_specs,
            &cap_expr_locals,
            bool_locals,
            sep_local,
        );

        var iter_stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer iter_stmts.deinit(self.allocator);
        {
            if (!root_is_repeat) {
                const xs_ref = try self.addLocalExpr(xs_local);
                const idx_ref = try self.addLocalExpr(idx_param);
                const get_expr = try self.program.addExpr(.{ .ty = stages[start_stage].in_elem_ty, .data = .{ .low_level = .{
                    .op = .list_get_unsafe,
                    .args = try self.program.addExprSpan(&.{ xs_ref, idx_ref }),
                } } });
                try iter_stmts.append(self.allocator, try self.addLetLocal(elem0_local, get_expr));
            }

            const idx_ref2 = try self.addLocalExpr(idx_param);
            const one_ref = try self.addLocalExpr(one_local);
            const inc_expr = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                .op = .num_int_add_wrap,
                .args = try self.program.addExprSpan(&.{ idx_ref2, one_ref }),
            } } });
            try iter_stmts.append(self.allocator, try self.addLetLocal(next_idx_local, inc_expr));
        }
        const iter_body = try self.wrapBlockIfNeeded(&iter_stmts, pipeline_expr);

        const break_stmt_expr: Ast.ExprId = switch (consumer.op) {
            .fold, .fold_with_index, .count_if, .len, .map, .map_with_index, .keep_if, .drop_if, .keep_oks, .keep_errs, .join_map, .take_first, .drop_first, .sum, .str_join_with => try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(init_state_vals[acc_slot.?]) } }),
            .any => try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(bool_locals.?.false_local) } }),
            .all => try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(bool_locals.?.true_local) } }),
            .find_first => blk_ff: {
                const info = self.inspectTryType(consumer.result_ty).?;
                const nf_tag = self.inspectUnitTagUnion(info.err_payload_ty, "NotFound").?;
                const err_loc = try self.freshLocal(consumer.result_ty);
                const err_e = try self.emitTryUnitErr(info, nf_tag);
                const brk = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(err_loc) } });
                break :blk_ff try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(err_loc, err_e)}),
                    .final_expr = brk,
                } } });
            },
            .min, .max => blk_mm: {
                const info = self.inspectTryType(consumer.result_ty).?;
                const empty_tag = self.inspectUnitTagUnion(info.err_payload_ty, "ListWasEmpty").?;
                const ok_loc = try self.freshLocal(consumer.result_ty);
                const ok_e = try self.emitTryOk(info, try self.addLocalExpr(init_state_vals[acc_slot.?]));
                const ok_brk = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(ok_loc, ok_e)}),
                    .final_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(ok_loc) } }),
                } } });
                const err_loc = try self.freshLocal(consumer.result_ty);
                const err_e = try self.emitTryUnitErr(info, empty_tag);
                const err_brk = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(err_loc, err_e)}),
                    .final_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(err_loc) } }),
                } } });
                break :blk_mm try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(init_state_vals[has_val_slot.?]),
                        .body = ok_brk,
                    }}),
                    .final_else = err_brk,
                } } });
            },
            .map_try, .map_try_bang, .keep_if_try, .keep_if_try_bang, .fold_try => blk_try_brk: {
                const info = self.inspectTryType(consumer.result_ty).?;
                const ok_loc = try self.freshLocal(consumer.result_ty);
                const ok_e = try self.emitTryOk(info, try self.addLocalExpr(init_state_vals[acc_slot.?]));
                break :blk_try_brk try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(ok_loc, ok_e)}),
                    .final_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(ok_loc) } }),
                } } });
            },
            .for_each_bang => try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .break_ = try self.addLocalExpr(unit_local.?) } }),
            .repeat,
            .none,
            => unreachable, // consumer.op.isConsumer() verified
        };

        // Wrap `iter_body` with any early-breaking `take_first` header guards (`taken_cnt < limit`).
        var guarded_iter = iter_body;
        var tsi: usize = stages.len;
        while (tsi > start_stage) {
            tsi -= 1;
            if (take_header_early_break[tsi]) {
                const t_slot = stage_counter_slot[tsi].?;
                const t_lim = stage_limit_local[tsi].?;
                const t_cond_loc = try self.freshLocal(self.prim_bool_ty);
                const t_cond_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = .num_is_lt,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(init_state_vals[t_slot]),
                        try self.addLocalExpr(t_lim),
                    }),
                } } });
                const t_if = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(t_cond_loc),
                        .body = guarded_iter,
                    }}),
                    .final_else = try BodyCopy.copyBindingOwnLocals(self.program, break_stmt_expr, &self.symbols),
                } } });
                guarded_iter = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(t_cond_loc, t_cond_e)}),
                    .final_expr = t_if,
                } } });
            }
        }

        const cond_local = try self.freshLocal(self.prim_bool_ty);
        const cond_expr = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
            .op = .num_is_lt,
            .args = try self.program.addExprSpan(&.{
                try self.addLocalExpr(idx_param),
                try self.addLocalExpr(len_local),
            }),
        } } });
        const cond_stmt = try self.addLetLocal(cond_local, cond_expr);
        const if_branch = try self.program.addIfBranchSpan(&.{.{
            .cond = try self.addLocalExpr(cond_local),
            .body = guarded_iter,
        }});
        const loop_if = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .if_ = .{
            .branches = if_branch,
            .final_else = break_stmt_expr,
        } } });
        const loop_body = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .block = .{
            .statements = try self.program.addStmtSpan(&.{cond_stmt}),
            .final_expr = loop_if,
        } } });

        const loop_expr = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .loop_ = .{
            .params = try self.program.addTypedLocalSpan(loop_params.items),
            .initial_values = try self.program.addExprSpan(loop_inits.items),
            .body = loop_body,
        } } });

        var eliminated_stmts = collections.DenseMap(u32, void).init(self.allocator);
        errdefer eliminated_stmts.deinit();
        var eliminated_count: u32 = 0;
        switch (root_source) {
            .list => {},
            .repeat => |rep| {
                try eliminated_stmts.put(@intCast(rep.stmt_index), {});
                eliminated_count += 1;
            },
        }
        for (stages[0 .. stages.len - 1]) |st| {
            if (st.stmt_index) |sidx| {
                try eliminated_stmts.put(@intCast(sidx), {});
                eliminated_count += 1;
            }
        }

        return .{
            .replacement_expr = loop_expr,
            .prefix_stmts = try prefix_stmts.toOwnedSlice(self.allocator),
            .eliminated_stmts = eliminated_stmts,
            .eliminated_count = eliminated_count,
        };
    }

    fn emitContinueState(self: *Context, ret_ty: Type.TypeId, next_idx: Ast.LocalId, state_vals: []const Ast.LocalId) Allocator.Error!Ast.ExprId {
        var vals: std.ArrayList(Ast.ExprId) = .empty;
        defer vals.deinit(self.allocator);
        try vals.ensureTotalCapacity(self.allocator, 1 + state_vals.len);
        vals.appendAssumeCapacity(try self.addLocalExpr(next_idx));
        for (state_vals) |sv| {
            vals.appendAssumeCapacity(try self.addLocalExpr(sv));
        }
        return try self.program.addExpr(.{ .ty = ret_ty, .data = .{ .continue_ = .{
            .values = try self.program.addExprSpan(vals.items),
        } } });
    }

    fn emitContinueReplacing(
        self: *Context,
        ret_ty: Type.TypeId,
        next_idx: Ast.LocalId,
        state_vals: []const Ast.LocalId,
        slot0: usize,
        val0: Ast.LocalId,
        maybe_slot1: ?usize,
        maybe_val1: ?Ast.LocalId,
    ) Allocator.Error!Ast.ExprId {
        var vals: std.ArrayList(Ast.ExprId) = .empty;
        defer vals.deinit(self.allocator);
        try vals.ensureTotalCapacity(self.allocator, 1 + state_vals.len);
        vals.appendAssumeCapacity(try self.addLocalExpr(next_idx));
        for (state_vals, 0..) |sv, k| {
            const loc = if (k == slot0)
                val0
            else if (maybe_slot1 != null and k == maybe_slot1.?)
                maybe_val1.?
            else
                sv;
            vals.appendAssumeCapacity(try self.addLocalExpr(loc));
        }
        return try self.program.addExpr(.{ .ty = ret_ty, .data = .{ .continue_ = .{
            .values = try self.program.addExprSpan(vals.items),
        } } });
    }

    fn wrapBlockIfNeeded(self: *Context, stmts: *std.ArrayList(Ast.StmtId), final_expr: Ast.ExprId) Allocator.Error!Ast.ExprId {
        // `sequenced.zig` forbids a `.block` as another block's `final_expr`: flatten if needed.
        if (self.program.getExpr(final_expr).data == .block) {
            const inner = self.program.getExpr(final_expr).data.block;
            const inner_stmts = self.program.stmtSpan(inner.statements);
            for (0..inner.statements.len) |i| {
                try stmts.append(self.allocator, GuardedList.at(inner_stmts, i));
            }
            const res_ty = self.program.getExpr(inner.final_expr).ty;
            return try self.program.addExpr(.{ .ty = res_ty, .data = .{ .block = .{
                .statements = try self.program.addStmtSpan(stmts.items),
                .final_expr = inner.final_expr,
            } } });
        }
        if (stmts.items.len == 0) return final_expr;
        const res_ty = self.program.getExpr(final_expr).ty;
        return try self.program.addExpr(.{ .ty = res_ty, .data = .{ .block = .{
            .statements = try self.program.addStmtSpan(stmts.items),
            .final_expr = final_expr,
        } } });
    }

    fn statePackType(self: *Context, vals: []const Ast.LocalId) Allocator.Error!Type.TypeId {
        if (vals.len == 0) return self.u64_ty;
        if (vals.len == 1) return self.program.getLocal(vals[0]).ty;
        const tys = try self.allocator.alloc(Type.TypeId, vals.len);
        defer self.allocator.free(tys);
        for (vals, 0..) |v, i| tys[i] = self.program.getLocal(v).ty;
        return try self.program.types.internTuple(&self.program.names, tys);
    }

    fn emitBreakPackedState(
        self: *Context,
        pack_ty: Type.TypeId,
        zero_local: Ast.LocalId,
        vals: []const Ast.LocalId,
    ) Allocator.Error!Ast.ExprId {
        if (vals.len == 0) {
            return try self.program.addExpr(.{ .ty = pack_ty, .data = .{ .break_ = try self.addLocalExpr(zero_local) } });
        }
        if (vals.len == 1) {
            return try self.program.addExpr(.{ .ty = pack_ty, .data = .{ .break_ = try self.addLocalExpr(vals[0]) } });
        }
        var items: std.ArrayList(Ast.ExprId) = .empty;
        defer items.deinit(self.allocator);
        try items.ensureTotalCapacity(self.allocator, vals.len);
        for (vals) |v| items.appendAssumeCapacity(try self.addLocalExpr(v));
        const tup_expr = try self.program.addExpr(.{ .ty = pack_ty, .data = .{ .tuple = try self.program.addExprSpan(items.items) } });
        const tup_loc = try self.freshLocal(pack_ty);
        const brk = try self.program.addExpr(.{ .ty = pack_ty, .data = .{ .break_ = try self.addLocalExpr(tup_loc) } });
        return try self.program.addExpr(.{ .ty = pack_ty, .data = .{ .block = .{
            .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(tup_loc, tup_expr)}),
            .final_expr = brk,
        } } });
    }

    fn unpackPackedState(
        self: *Context,
        stmts: *std.ArrayList(Ast.StmtId),
        res_loc: Ast.LocalId,
        template_vals: []const Ast.LocalId,
    ) Allocator.Error![]Ast.LocalId {
        const out = try self.allocator.alloc(Ast.LocalId, template_vals.len);
        errdefer self.allocator.free(out);
        if (template_vals.len == 0) return out;
        if (template_vals.len == 1) {
            out[0] = res_loc;
            return out;
        }
        for (template_vals, 0..) |tv, i| {
            const elem_ty = self.program.getLocal(tv).ty;
            const acc_e = try self.program.addExpr(.{ .ty = elem_ty, .data = .{ .tuple_access = .{
                .tuple = try self.addLocalExpr(res_loc),
                .elem_index = @intCast(i),
            } } });
            const loc = try self.freshLocal(elem_ty);
            try stmts.append(self.allocator, try self.addLetLocal(loc, acc_e));
            out[i] = loc;
        }
        return out;
    }

    fn resolveLiveExtraArg(
        loc: Ast.LocalId,
        state_vals: []const Ast.LocalId,
        counter_param_to_slot: *const collections.DenseMap(Ast.LocalId, usize),
        jm_inner_list_param: ?Ast.LocalId,
        jm_next_inner_idx_param: ?Ast.LocalId,
        loop_target: LoopTarget,
    ) Ast.LocalId {
        if (counter_param_to_slot.get(loc)) |slot| return state_vals[slot];
        if (jm_inner_list_param != null and loc == jm_inner_list_param.?) return loop_target.jm_inner_list.?;
        if (jm_next_inner_idx_param != null and loc == jm_next_inner_idx_param.?) return loop_target.jm_next_inner_idx.?;
        return loc;
    }

    fn emitStageCall(
        self: *Context,
        spec: anytype,
        primary_args: []const Ast.LocalId,
        state_vals: []const Ast.LocalId,
        counter_param_to_slot: *const collections.DenseMap(Ast.LocalId, usize),
        jm_inner_list_param: ?Ast.LocalId,
        jm_next_inner_idx_param: ?Ast.LocalId,
        loop_target: LoopTarget,
        xs_local: Ast.LocalId,
        outer_next_idx_local: Ast.LocalId,
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        ret_ty: Type.TypeId,
    ) Allocator.Error!Ast.ExprId {
        var call_args: std.ArrayList(Ast.ExprId) = .empty;
        defer call_args.deinit(self.allocator);
        for (primary_args) |loc| {
            try call_args.append(self.allocator, try self.addLocalExpr(loc));
        }
        if (!spec.uses_raw_captures) {
            for (spec.extra_args) |loc| {
                const live_loc = resolveLiveExtraArg(loc, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target);
                try call_args.append(self.allocator, try self.addLocalExpr(live_loc));
            }
            if (spec.pass_xs_and_next_idx) {
                try call_args.append(self.allocator, try self.addLocalExpr(xs_local));
                try call_args.append(self.allocator, try self.addLocalExpr(outer_next_idx_local));
            }
            return try self.program.addExpr(.{ .ty = ret_ty, .data = .{ .call_proc = .{
                .callee = .{ .lifted = spec.callee.? },
                .args = try self.program.addExprSpan(call_args.items),
                .captures = .empty(),
            } } });
        } else {
            const raw = self.program.captureOperandSpan(spec.raw_captures);
            var copied_caps = try self.allocator.alloc(Ast.CaptureOperand, spec.raw_captures.len);
            defer self.allocator.free(copied_caps);
            for (0..spec.raw_captures.len) |ci| {
                const op = GuardedList.at(raw, ci);
                const cap_val = if (self.program.getExpr(op.value).data == .local)
                    try self.addLocalExpr(self.program.getExpr(op.value).data.local)
                else if (cap_expr_locals.get(op.value)) |hoisted_loc|
                    try self.addLocalExpr(hoisted_loc)
                else
                    try BodyCopy.copy(self.program, op.value);
                copied_caps[ci] = .{
                    .id = op.id,
                    .value = cap_val,
                };
            }
            return try self.program.addExpr(.{ .ty = ret_ty, .data = .{ .call_proc = .{
                .callee = .{ .lifted = spec.callee.? },
                .args = try self.program.addExprSpan(call_args.items),
                .captures = try self.program.addCaptureOperandSpan(copied_caps),
            } } });
        }
    }

    fn emitStagesRecursive(
        self: *Context,
        stages: []const Stage,
        si: usize,
        cur_elem: Ast.LocalId,
        cur_idx_local: Ast.LocalId,
        state_vals: []const Ast.LocalId,
        stage_counter_slot: []const ?usize,
        stage_limit_local: []const ?Ast.LocalId,
        take_header_early_break: []const bool,
        counter_param_to_slot: *const collections.DenseMap(Ast.LocalId, usize),
        jm_inner_list_param: ?Ast.LocalId,
        jm_next_inner_idx_param: ?Ast.LocalId,
        needs_grow_append: bool,
        acc_slot: ?usize,
        has_val_slot: ?usize,
        sum_drain_fn: ?Ast.FnId,
        sum_drain_caps: []const Ast.LocalId,
        xs_local: Ast.LocalId,
        outer_next_idx_local: Ast.LocalId,
        zero_local: Ast.LocalId,
        one_local: Ast.LocalId,
        loop_target: LoopTarget,
        call_specs: anytype,
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        bool_locals: ?BoolLocals,
        sep_local: ?Ast.LocalId,
    ) Allocator.Error!Ast.ExprId {
        const consumer = stages[stages.len - 1];
        const loop_ret_ty = loop_target.ret_ty;
        const cont_idx = loop_target.next_idx;
        const st = stages[si];
        const is_last = (si + 1 == stages.len);

        if (!is_last) {
            switch (st.op) {
                .keep_if, .drop_if => {
                    const cb_fn = self.program.getFn(st.callback.?.fn_id);
                    const pred_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                    const pred_loc = try self.freshLocal(cb_fn.ret);
                    var stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer stmts.deinit(self.allocator);
                    try stmts.append(self.allocator, try self.addLetLocal(pred_loc, pred_call));

                    const keep_body = try self.emitStagesRecursive(
                        stages,
                        si + 1,
                        cur_elem,
                        cur_idx_local,
                        state_vals,
                        stage_counter_slot,
                        stage_limit_local,
                        take_header_early_break,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        needs_grow_append,
                        acc_slot,
                        has_val_slot,
                        sum_drain_fn,
                        sum_drain_caps,
                        xs_local,
                        outer_next_idx_local,
                        zero_local,
                        one_local,
                        loop_target,
                        call_specs,
                        cap_expr_locals,
                        bool_locals,
                        sep_local,
                    );
                    const skip_body = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);

                    const true_arm = if (st.op == .keep_if) keep_body else skip_body;
                    const false_arm = if (st.op == .keep_if) skip_body else keep_body;
                    const if_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(pred_loc),
                            .body = true_arm,
                        }}),
                        .final_else = false_arm,
                    } } });
                    return try self.wrapBlockIfNeeded(&stmts, if_expr);
                },
                .keep_oks, .keep_errs => {
                    const cb_fn = self.program.getFn(st.callback.?.fn_id);
                    const try_info = self.inspectTryType(cb_fn.ret).?;
                    const res_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                    const res_loc = try self.freshLocal(cb_fn.ret);
                    var stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer stmts.deinit(self.allocator);
                    try stmts.append(self.allocator, try self.addLetLocal(res_loc, res_call));

                    const next_elem = try self.freshLocal(st.out_elem_ty);
                    const keep_body = try self.emitStagesRecursive(
                        stages,
                        si + 1,
                        next_elem,
                        cur_idx_local,
                        state_vals,
                        stage_counter_slot,
                        stage_limit_local,
                        take_header_early_break,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        needs_grow_append,
                        acc_slot,
                        has_val_slot,
                        sum_drain_fn,
                        sum_drain_caps,
                        xs_local,
                        outer_next_idx_local,
                        zero_local,
                        one_local,
                        loop_target,
                        call_specs,
                        cap_expr_locals,
                        bool_locals,
                        sep_local,
                    );
                    const skip_body = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                    const match_expr = try self.emitTryMatch(
                        try_info,
                        res_loc,
                        st.op == .keep_oks,
                        next_elem,
                        keep_body,
                        skip_body,
                        loop_ret_ty,
                    );
                    return try self.wrapBlockIfNeeded(&stmts, match_expr);
                },
                .map, .map_with_index => {
                    const cb_fn = self.program.getFn(st.callback.?.fn_id);
                    var stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer stmts.deinit(self.allocator);

                    // Advance dedicated stage counter if present (must advance even when skipping total map before `.len`).
                    const next_state = try self.allocator.dupe(Ast.LocalId, state_vals);
                    defer self.allocator.free(next_state);
                    const stage_idx_loc: Ast.LocalId = if (stage_counter_slot[si]) |slot| blk_cnt: {
                        const cur_c = state_vals[slot];
                        const next_c = try self.freshLocal(self.u64_ty);
                        const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                            .op = .num_int_add_wrap,
                            .args = try self.program.addExprSpan(&.{
                                try self.addLocalExpr(cur_c),
                                try self.addLocalExpr(one_local),
                            }),
                        } } });
                        try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                        next_state[slot] = next_c;
                        break :blk_cnt cur_c;
                    } else cur_idx_local;

                    // Note: if consumer is `.len` and this map is `.total`, we can skip calling `f`!
                    if (consumer.op == .len and si + 1 == stages.len - 1 and st.callback.?.trap_class == .total) {
                        const rest = try self.emitStagesRecursive(
                            stages,
                            si + 1,
                            cur_elem,
                            cur_idx_local,
                            next_state,
                            stage_counter_slot,
                            stage_limit_local,
                            take_header_early_break,
                            counter_param_to_slot,
                            jm_inner_list_param,
                            jm_next_inner_idx_param,
                            needs_grow_append,
                            acc_slot,
                            has_val_slot,
                            sum_drain_fn,
                            sum_drain_caps,
                            xs_local,
                            outer_next_idx_local,
                            zero_local,
                            one_local,
                            loop_target,
                            call_specs,
                            cap_expr_locals,
                            bool_locals,
                            sep_local,
                        );
                        return try self.wrapBlockIfNeeded(&stmts, rest);
                    }
                    const map_call = if (st.op == .map)
                        try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret)
                    else
                        try self.emitStageCall(call_specs[si], &.{ cur_elem, stage_idx_loc }, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                    const next_elem = try self.freshLocal(st.out_elem_ty);
                    try stmts.append(self.allocator, try self.addLetLocal(next_elem, map_call));
                    const rest = try self.emitStagesRecursive(
                        stages,
                        si + 1,
                        next_elem,
                        cur_idx_local,
                        next_state,
                        stage_counter_slot,
                        stage_limit_local,
                        take_header_early_break,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        needs_grow_append,
                        acc_slot,
                        has_val_slot,
                        sum_drain_fn,
                        sum_drain_caps,
                        xs_local,
                        outer_next_idx_local,
                        zero_local,
                        one_local,
                        loop_target,
                        call_specs,
                        cap_expr_locals,
                        bool_locals,
                        sep_local,
                    );
                    return try self.wrapBlockIfNeeded(&stmts, rest);
                },
                .drop_first => {
                    const slot = stage_counter_slot[si].?;
                    const lim_loc = stage_limit_local[si].?;
                    const cur_c = state_vals[slot];
                    var stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer stmts.deinit(self.allocator);

                    const next_c = try self.freshLocal(self.u64_ty);
                    const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_wrap,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_c),
                            try self.addLocalExpr(one_local),
                        }),
                    } } });
                    try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));

                    const next_state = try self.allocator.dupe(Ast.LocalId, state_vals);
                    defer self.allocator.free(next_state);
                    next_state[slot] = next_c;

                    const drop_cond = try self.freshLocal(self.prim_bool_ty);
                    const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                        .op = .num_is_lt,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_c),
                            try self.addLocalExpr(lim_loc),
                        }),
                    } } });
                    try stmts.append(self.allocator, try self.addLetLocal(drop_cond, lt_e));

                    const skip_body = try self.emitContinueState(loop_ret_ty, cont_idx, next_state);
                    const keep_body = try self.emitStagesRecursive(
                        stages,
                        si + 1,
                        cur_elem,
                        cur_idx_local,
                        next_state,
                        stage_counter_slot,
                        stage_limit_local,
                        take_header_early_break,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        needs_grow_append,
                        acc_slot,
                        has_val_slot,
                        sum_drain_fn,
                        sum_drain_caps,
                        xs_local,
                        outer_next_idx_local,
                        zero_local,
                        one_local,
                        loop_target,
                        call_specs,
                        cap_expr_locals,
                        bool_locals,
                        sep_local,
                    );
                    const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(drop_cond),
                            .body = skip_body,
                        }}),
                        .final_else = keep_body,
                    } } });
                    return try self.wrapBlockIfNeeded(&stmts, if_e);
                },
                .take_first => {
                    const slot = stage_counter_slot[si].?;
                    const lim_loc = stage_limit_local[si].?;
                    const cur_c = state_vals[slot];
                    var stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer stmts.deinit(self.allocator);

                    const next_c = try self.freshLocal(self.u64_ty);
                    const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_wrap,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_c),
                            try self.addLocalExpr(one_local),
                        }),
                    } } });
                    const next_state = try self.allocator.dupe(Ast.LocalId, state_vals);
                    defer self.allocator.free(next_state);
                    next_state[slot] = next_c;

                    if (take_header_early_break[si]) {
                        // Outer header already guarantees `cur_c < lim_loc`!
                        try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                        const rest = try self.emitStagesRecursive(
                            stages,
                            si + 1,
                            cur_elem,
                            cur_idx_local,
                            next_state,
                            stage_counter_slot,
                            stage_limit_local,
                            take_header_early_break,
                            counter_param_to_slot,
                            jm_inner_list_param,
                            jm_next_inner_idx_param,
                            needs_grow_append,
                            acc_slot,
                            has_val_slot,
                            sum_drain_fn,
                            sum_drain_caps,
                            xs_local,
                            outer_next_idx_local,
                            zero_local,
                            one_local,
                            loop_target,
                            call_specs,
                            cap_expr_locals,
                            bool_locals,
                            sep_local,
                        );
                        return try self.wrapBlockIfNeeded(&stmts, rest);
                    }

                    const take_cond = try self.freshLocal(self.prim_bool_ty);
                    const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                        .op = .num_is_lt,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_c),
                            try self.addLocalExpr(lim_loc),
                        }),
                    } } });
                    try stmts.append(self.allocator, try self.addLetLocal(take_cond, lt_e));

                    var keep_stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer keep_stmts.deinit(self.allocator);
                    try keep_stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                    const rest = try self.emitStagesRecursive(
                        stages,
                        si + 1,
                        cur_elem,
                        cur_idx_local,
                        next_state,
                        stage_counter_slot,
                        stage_limit_local,
                        take_header_early_break,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        needs_grow_append,
                        acc_slot,
                        has_val_slot,
                        sum_drain_fn,
                        sum_drain_caps,
                        xs_local,
                        outer_next_idx_local,
                        zero_local,
                        one_local,
                        loop_target,
                        call_specs,
                        cap_expr_locals,
                        bool_locals,
                        sep_local,
                    );
                    const keep_body = try self.wrapBlockIfNeeded(&keep_stmts, rest);
                    const skip_body = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                    const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(take_cond),
                            .body = keep_body,
                        }}),
                        .final_else = skip_body,
                    } } });
                    return try self.wrapBlockIfNeeded(&stmts, if_e);
                },
                .join_map => {
                    const cb_fn = self.program.getFn(st.callback.?.fn_id);
                    const inner_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                    const inner_list = try self.freshLocal(cb_fn.ret);
                    var stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer stmts.deinit(self.allocator);
                    try stmts.append(self.allocator, try self.addLetLocal(inner_list, inner_call));

                    const inner_len = try self.freshLocal(self.u64_ty);
                    const inner_len_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                        .op = .list_len,
                        .args = try self.program.addExprSpan(&.{try self.addLocalExpr(inner_list)}),
                    } } });
                    try stmts.append(self.allocator, try self.addLetLocal(inner_len, inner_len_e));

                    const inner_idx = try self.freshLocal(self.u64_ty);
                    const next_inner_idx = try self.freshLocal(self.u64_ty);
                    const inner_elem = try self.freshLocal(st.out_elem_ty);

                    var inner_params: std.ArrayList(Ast.TypedLocal) = .empty;
                    defer inner_params.deinit(self.allocator);
                    var inner_inits: std.ArrayList(Ast.ExprId) = .empty;
                    defer inner_inits.deinit(self.allocator);
                    try inner_params.append(self.allocator, .{ .local = inner_idx, .ty = self.u64_ty });
                    try inner_inits.append(self.allocator, try self.addLocalExpr(zero_local));

                    const inner_state = try self.allocator.alloc(Ast.LocalId, state_vals.len);
                    defer self.allocator.free(inner_state);
                    for (state_vals, 0..) |sv, k| {
                        const sty = self.program.getLocal(sv).ty;
                        const ip = try self.freshLocal(sty);
                        try inner_params.append(self.allocator, .{ .local = ip, .ty = sty });
                        try inner_inits.append(self.allocator, try self.addLocalExpr(sv));
                        inner_state[k] = ip;
                    }

                    const is_sc = consumer.op == .any or consumer.op == .all or consumer.op == .find_first;
                    const inner_ret_ty: Type.TypeId = if (consumer.op == .any or consumer.op == .all)
                        self.prim_bool_ty
                    else if (consumer.op == .find_first)
                        consumer.result_ty
                    else
                        try self.statePackType(inner_state);

                    const inner_target: LoopTarget = .{
                        .ret_ty = inner_ret_ty,
                        .next_idx = next_inner_idx,
                        .is_inner = true,
                        .jm_inner_list = inner_list,
                        .jm_next_inner_idx = next_inner_idx,
                    };
                    const inner_pipe = try self.emitStagesRecursive(
                        stages,
                        si + 1,
                        inner_elem,
                        inner_idx,
                        inner_state,
                        stage_counter_slot,
                        stage_limit_local,
                        take_header_early_break,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        needs_grow_append,
                        acc_slot,
                        has_val_slot,
                        sum_drain_fn,
                        sum_drain_caps,
                        xs_local,
                        outer_next_idx_local,
                        zero_local,
                        one_local,
                        inner_target,
                        call_specs,
                        cap_expr_locals,
                        bool_locals,
                        sep_local,
                    );

                    var inner_iter_stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer inner_iter_stmts.deinit(self.allocator);
                    const inner_get = try self.program.addExpr(.{ .ty = st.out_elem_ty, .data = .{ .low_level = .{
                        .op = .list_get_unsafe,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(inner_list),
                            try self.addLocalExpr(inner_idx),
                        }),
                    } } });
                    try inner_iter_stmts.append(self.allocator, try self.addLetLocal(inner_elem, inner_get));
                    const inner_inc = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_wrap,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(inner_idx),
                            try self.addLocalExpr(one_local),
                        }),
                    } } });
                    try inner_iter_stmts.append(self.allocator, try self.addLetLocal(next_inner_idx, inner_inc));
                    const inner_iter_body = try self.wrapBlockIfNeeded(&inner_iter_stmts, inner_pipe);

                    const inner_break: Ast.ExprId = if (consumer.op == .any or consumer.op == .all)
                        try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .break_ = try self.addLocalExpr(bool_locals.?.false_local) } })
                    else if (consumer.op == .find_first) blk_iff: {
                        const info = self.inspectTryType(consumer.result_ty).?;
                        const nf_tag = self.inspectUnitTagUnion(info.err_payload_ty, "NotFound").?;
                        const err_loc = try self.freshLocal(consumer.result_ty);
                        const err_e = try self.emitTryUnitErr(info, nf_tag);
                        break :blk_iff try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .block = .{
                            .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(err_loc, err_e)}),
                            .final_expr = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .break_ = try self.addLocalExpr(err_loc) } }),
                        } } });
                    } else try self.emitBreakPackedState(inner_ret_ty, zero_local, inner_state);

                    const inner_cond_loc = try self.freshLocal(self.prim_bool_ty);
                    const inner_cond_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                        .op = .num_is_lt,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(inner_idx),
                            try self.addLocalExpr(inner_len),
                        }),
                    } } });
                    const inner_if = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(inner_cond_loc),
                            .body = inner_iter_body,
                        }}),
                        .final_else = inner_break,
                    } } });
                    const inner_body = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .block = .{
                        .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(inner_cond_loc, inner_cond_e)}),
                        .final_expr = inner_if,
                    } } });
                    const inner_loop = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .loop_ = .{
                        .params = try self.program.addTypedLocalSpan(inner_params.items),
                        .initial_values = try self.program.addExprSpan(inner_inits.items),
                        .body = inner_body,
                    } } });
                    const inner_res_loc = try self.freshLocal(inner_ret_ty);
                    try stmts.append(self.allocator, try self.addLetLocal(inner_res_loc, inner_loop));

                    if (!is_sc) {
                        const after_state = try self.unpackPackedState(&stmts, inner_res_loc, state_vals);
                        defer self.allocator.free(after_state);
                        const cont = try self.emitContinueState(loop_ret_ty, cont_idx, after_state);
                        return try self.wrapBlockIfNeeded(&stmts, cont);
                    } else if (consumer.op == .any or consumer.op == .all) {
                        const hit_val = if (consumer.op == .any) bool_locals.?.true_local else bool_locals.?.false_local;
                        const outer_brk = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = try self.addLocalExpr(hit_val) } });
                        const outer_cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                        const outer_if = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                            .branches = try self.program.addIfBranchSpan(&.{.{
                                .cond = try self.addLocalExpr(inner_res_loc),
                                .body = outer_brk,
                            }}),
                            .final_else = outer_cont,
                        } } });
                        return try self.wrapBlockIfNeeded(&stmts, outer_if);
                    } else {
                        // `.find_first`
                        const info = self.inspectTryType(consumer.result_ty).?;
                        const found_elem = try self.freshLocal(info.ok_payload_ty);
                        const ok_loc = try self.freshLocal(consumer.result_ty);
                        const ok_e = try self.emitTryOk(info, try self.addLocalExpr(found_elem));
                        const outer_brk = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .block = .{
                            .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(ok_loc, ok_e)}),
                            .final_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = try self.addLocalExpr(ok_loc) } }),
                        } } });
                        const outer_cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                        const outer_match = try self.emitTryMatch(info, inner_res_loc, true, found_elem, outer_brk, outer_cont, loop_ret_ty);
                        return try self.wrapBlockIfNeeded(&stmts, outer_match);
                    }
                },
                .none,
                .fold,
                .fold_with_index,
                .count_if,
                .any,
                .all,
                .len,
                .find_first,
                .sum,
                .min,
                .max,
                .repeat,
                .str_join_with,
                .map_try,
                .keep_if_try,
                .fold_try,
                .for_each_bang,
                .map_try_bang,
                .keep_if_try_bang,
                => unreachable, // non-last stages are producers
            }
        }

        // Consumer stage (`si == stages.len - 1`).
        var stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer stmts.deinit(self.allocator);
        switch (st.op) {
            .fold, .fold_with_index => {
                const a_slot = acc_slot.?;
                const cur_acc = state_vals[a_slot];
                const next_state = try self.allocator.dupe(Ast.LocalId, state_vals);
                defer self.allocator.free(next_state);
                const next_acc_call = if (st.op == .fold)
                    try self.emitStageCall(
                        call_specs[si],
                        &.{ cur_acc, cur_elem },
                        state_vals,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        loop_target,
                        xs_local,
                        outer_next_idx_local,
                        cap_expr_locals,
                        consumer.result_ty,
                    )
                else blk_fwi: {
                    const stage_idx_loc: Ast.LocalId = if (stage_counter_slot[si]) |slot| blk_c: {
                        const cur_c = state_vals[slot];
                        const next_c = try self.freshLocal(self.u64_ty);
                        const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                            .op = .num_int_add_wrap,
                            .args = try self.program.addExprSpan(&.{
                                try self.addLocalExpr(cur_c),
                                try self.addLocalExpr(one_local),
                            }),
                        } } });
                        try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                        next_state[slot] = next_c;
                        break :blk_c cur_c;
                    } else cur_idx_local;
                    break :blk_fwi try self.emitStageCall(
                        call_specs[si],
                        &.{ cur_acc, cur_elem, stage_idx_loc },
                        state_vals,
                        counter_param_to_slot,
                        jm_inner_list_param,
                        jm_next_inner_idx_param,
                        loop_target,
                        xs_local,
                        outer_next_idx_local,
                        cap_expr_locals,
                        consumer.result_ty,
                    );
                };
                const next_acc = try self.freshLocal(consumer.result_ty);
                try stmts.append(self.allocator, try self.addLetLocal(next_acc, next_acc_call));
                next_state[a_slot] = next_acc;
                const cont = try self.emitContinueState(loop_ret_ty, cont_idx, next_state);
                return try self.wrapBlockIfNeeded(&stmts, cont);
            },
            .len => {
                const a_slot = acc_slot.?;
                const inc_expr = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(state_vals[a_slot]),
                        try self.addLocalExpr(one_local),
                    }),
                } } });
                const next_acc = try self.freshLocal(self.u64_ty);
                try stmts.append(self.allocator, try self.addLetLocal(next_acc, inc_expr));
                const cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_acc, null, null);
                return try self.wrapBlockIfNeeded(&stmts, cont);
            },
            .count_if => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const pred_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const pred_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(pred_loc, pred_call));

                const inc_expr = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(state_vals[a_slot]),
                        try self.addLocalExpr(one_local),
                    }),
                } } });
                const next_acc = try self.freshLocal(self.u64_ty);
                var inc_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer inc_stmts.deinit(self.allocator);
                try inc_stmts.append(self.allocator, try self.addLetLocal(next_acc, inc_expr));
                const inc_cont = try self.wrapBlockIfNeeded(&inc_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_acc, null, null));
                const keep_cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);

                const if_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(pred_loc),
                        .body = inc_cont,
                    }}),
                    .final_else = keep_cont,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_expr);
            },
            .any, .all => {
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const pred_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const pred_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(pred_loc, pred_call));

                // When inside an inner `join_map` loop, `true` signals "short-circuit hit!" to the outer loop.
                const early_val = if (loop_target.is_inner or st.op == .any)
                    try self.addLocalExpr(bool_locals.?.true_local)
                else
                    try self.addLocalExpr(bool_locals.?.false_local);
                const early_break = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = early_val } });
                const cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);

                const true_arm = if (st.op == .any) early_break else cont;
                const false_arm = if (st.op == .any) cont else early_break;
                const if_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(pred_loc),
                        .body = true_arm,
                    }}),
                    .final_else = false_arm,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_expr);
            },
            .find_first => {
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const pred_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const pred_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(pred_loc, pred_call));

                const try_info = self.inspectTryType(loop_ret_ty).?;
                const ok_loc = try self.freshLocal(loop_ret_ty);
                const ok_val = try self.emitTryOk(try_info, try self.addLocalExpr(cur_elem));
                const early_break = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(ok_loc, ok_val)}),
                    .final_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = try self.addLocalExpr(ok_loc) } }),
                } } });
                const cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);

                const if_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(pred_loc),
                        .body = early_break,
                    }}),
                    .final_else = cont,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_expr);
            },
            .map, .map_with_index => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const next_state = try self.allocator.dupe(Ast.LocalId, state_vals);
                defer self.allocator.free(next_state);
                const map_call = if (st.op == .map)
                    try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret)
                else blk_mwi: {
                    const stage_idx_loc: Ast.LocalId = if (stage_counter_slot[si]) |slot| blk_c: {
                        const cur_c = state_vals[slot];
                        const next_c = try self.freshLocal(self.u64_ty);
                        const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                            .op = .num_int_add_wrap,
                            .args = try self.program.addExprSpan(&.{
                                try self.addLocalExpr(cur_c),
                                try self.addLocalExpr(one_local),
                            }),
                        } } });
                        try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                        next_state[slot] = next_c;
                        break :blk_c cur_c;
                    } else cur_idx_local;
                    break :blk_mwi try self.emitStageCall(call_specs[si], &.{ cur_elem, stage_idx_loc }, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                };
                const mapped_loc = try self.freshLocal(st.out_elem_ty);
                try stmts.append(self.allocator, try self.addLetLocal(mapped_loc, map_call));

                const next_out = try self.emitListAppend(&stmts, consumer.result_ty, state_vals[a_slot], mapped_loc, one_local, needs_grow_append);
                next_state[a_slot] = next_out;
                const cont = try self.emitContinueState(loop_ret_ty, cont_idx, next_state);
                return try self.wrapBlockIfNeeded(&stmts, cont);
            },
            .keep_if, .drop_if => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const pred_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const pred_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(pred_loc, pred_call));

                var app_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer app_stmts.deinit(self.allocator);
                const next_out = try self.emitListAppend(&app_stmts, consumer.result_ty, state_vals[a_slot], cur_elem, one_local, needs_grow_append);
                const app_cont = try self.wrapBlockIfNeeded(&app_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, null, null));
                const skip_cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);

                const true_arm = if (st.op == .keep_if) app_cont else skip_cont;
                const false_arm = if (st.op == .keep_if) skip_cont else app_cont;
                const if_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(pred_loc),
                        .body = true_arm,
                    }}),
                    .final_else = false_arm,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_expr);
            },
            .keep_oks, .keep_errs => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const try_info = self.inspectTryType(cb_fn.ret).?;
                const res_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const res_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(res_loc, res_call));

                const kept_loc = try self.freshLocal(st.out_elem_ty);
                var app_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer app_stmts.deinit(self.allocator);
                const next_out = try self.emitListAppend(&app_stmts, consumer.result_ty, state_vals[a_slot], kept_loc, one_local, needs_grow_append);
                const app_cont = try self.wrapBlockIfNeeded(&app_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, null, null));
                const skip_cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                const match_expr = try self.emitTryMatch(
                    try_info,
                    res_loc,
                    st.op == .keep_oks,
                    kept_loc,
                    app_cont,
                    skip_cont,
                    loop_ret_ty,
                );
                return try self.wrapBlockIfNeeded(&stmts, match_expr);
            },
            .join_map => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const inner_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const inner_loc = try self.freshLocal(consumer.result_ty);
                try stmts.append(self.allocator, try self.addLetLocal(inner_loc, inner_call));

                const concat_e = try self.program.addExpr(.{ .ty = consumer.result_ty, .data = .{ .low_level = .{
                    .op = .list_concat,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(state_vals[a_slot]),
                        try self.addLocalExpr(inner_loc),
                    }),
                } } });
                const next_out = try self.freshLocal(consumer.result_ty);
                try stmts.append(self.allocator, try self.addLetLocal(next_out, concat_e));
                const cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, null, null);
                return try self.wrapBlockIfNeeded(&stmts, cont);
            },
            .drop_first => {
                const a_slot = acc_slot.?;
                const slot = stage_counter_slot[si].?;
                const lim_loc = stage_limit_local[si].?;
                const cur_c = state_vals[slot];
                const next_c = try self.freshLocal(self.u64_ty);
                const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_c),
                        try self.addLocalExpr(one_local),
                    }),
                } } });
                try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));

                const next_state = try self.allocator.dupe(Ast.LocalId, state_vals);
                defer self.allocator.free(next_state);
                next_state[slot] = next_c;

                const drop_cond = try self.freshLocal(self.prim_bool_ty);
                const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = .num_is_lt,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_c),
                        try self.addLocalExpr(lim_loc),
                    }),
                } } });
                try stmts.append(self.allocator, try self.addLetLocal(drop_cond, lt_e));

                const skip_cont = try self.emitContinueState(loop_ret_ty, cont_idx, next_state);
                var app_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer app_stmts.deinit(self.allocator);
                const next_out = try self.emitListAppend(&app_stmts, consumer.result_ty, state_vals[a_slot], cur_elem, one_local, needs_grow_append);
                const app_cont = try self.wrapBlockIfNeeded(&app_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, next_state, a_slot, next_out, null, null));
                const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(drop_cond),
                        .body = skip_cont,
                    }}),
                    .final_else = app_cont,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_e);
            },
            .take_first => {
                const a_slot = acc_slot.?;
                const slot = stage_counter_slot[si].?;
                const lim_loc = stage_limit_local[si].?;
                const cur_c = state_vals[slot];
                const next_c = try self.freshLocal(self.u64_ty);
                const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_c),
                        try self.addLocalExpr(one_local),
                    }),
                } } });

                if (take_header_early_break[si]) {
                    try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                    const next_out = try self.emitListAppend(&stmts, consumer.result_ty, state_vals[a_slot], cur_elem, one_local, needs_grow_append);
                    const cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, slot, next_c);
                    return try self.wrapBlockIfNeeded(&stmts, cont);
                }

                const take_cond = try self.freshLocal(self.prim_bool_ty);
                const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = .num_is_lt,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_c),
                        try self.addLocalExpr(lim_loc),
                    }),
                } } });
                try stmts.append(self.allocator, try self.addLetLocal(take_cond, lt_e));

                var app_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer app_stmts.deinit(self.allocator);
                try app_stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                const next_out = try self.emitListAppend(&app_stmts, consumer.result_ty, state_vals[a_slot], cur_elem, one_local, needs_grow_append);
                const app_cont = try self.wrapBlockIfNeeded(&app_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, slot, next_c));
                const skip_cont = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(take_cond),
                        .body = app_cont,
                    }}),
                    .final_else = skip_cont,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_e);
            },
            .sum => {
                const a_slot = acc_slot.?;
                const cur_acc = state_vals[a_slot];
                const prim = builtinNumericPrim(self.program, st.in_elem_ty).?;
                if (isFloatPrimitive(prim)) {
                    const hv_slot = has_val_slot.?;
                    const add_expr = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .low_level = .{
                        .op = .num_float_add,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_acc),
                            try self.addLocalExpr(cur_elem),
                        }),
                    } } });
                    const next_acc = try self.freshLocal(st.in_elem_ty);
                    var add_stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer add_stmts.deinit(self.allocator);
                    try add_stmts.append(self.allocator, try self.addLetLocal(next_acc, add_expr));
                    const add_cont = try self.wrapBlockIfNeeded(&add_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_acc, hv_slot, bool_locals.?.true_local));
                    const first_cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, cur_elem, hv_slot, bool_locals.?.true_local);
                    return try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(state_vals[hv_slot]),
                            .body = add_cont,
                        }}),
                        .final_else = first_cont,
                    } } });
                } else if (sum_drain_fn) |drain_fn| {
                    const ov_loc = try self.freshLocal(self.prim_bool_ty);
                    const ov_expr = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_overflows,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_acc),
                            try self.addLocalExpr(cur_elem),
                        }),
                    } } });
                    try stmts.append(self.allocator, try self.addLetLocal(ov_loc, ov_expr));

                    var drain_args: std.ArrayList(Ast.ExprId) = .empty;
                    defer drain_args.deinit(self.allocator);
                    try drain_args.append(self.allocator, try self.addLocalExpr(xs_local));
                    try drain_args.append(self.allocator, try self.addLocalExpr(outer_next_idx_local));
                    for (sum_drain_caps) |dc| {
                        const live_dc = resolveLiveExtraArg(dc, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target);
                        try drain_args.append(self.allocator, try self.addLocalExpr(live_dc));
                    }
                    const drain_call = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .call_proc = .{
                        .callee = .{ .lifted = drain_fn },
                        .args = try self.program.addExprSpan(drain_args.items),
                        .captures = .empty(),
                        .is_cold = true,
                    } } });
                    const crash_add = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_crash_on_overflow,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_acc),
                            try self.addLocalExpr(cur_elem),
                        }),
                    } } });
                    const trap_block = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .block = .{
                        .statements = try self.program.addStmtSpan(&.{try self.addLetWildcard(drain_call)}),
                        .final_expr = crash_add,
                    } } });
                    const wrap_add = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_wrap,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_acc),
                            try self.addLocalExpr(cur_elem),
                        }),
                    } } });
                    const guarded_add = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(ov_loc),
                            .body = trap_block,
                        }}),
                        .final_else = wrap_add,
                    } } });
                    const next_acc = try self.freshLocal(st.in_elem_ty);
                    try stmts.append(self.allocator, try self.addLetLocal(next_acc, guarded_add));
                    const cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_acc, null, null);
                    return try self.wrapBlockIfNeeded(&stmts, cont);
                } else {
                    const add_expr = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_crash_on_overflow,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_acc),
                            try self.addLocalExpr(cur_elem),
                        }),
                    } } });
                    const next_acc = try self.freshLocal(st.in_elem_ty);
                    try stmts.append(self.allocator, try self.addLetLocal(next_acc, add_expr));
                    const cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_acc, null, null);
                    return try self.wrapBlockIfNeeded(&stmts, cont);
                }
            },
            .min, .max => {
                const a_slot = acc_slot.?;
                const hv_slot = has_val_slot.?;
                const cur_best = state_vals[a_slot];
                const cmp_op: base.LowLevel = if (st.op == .min) .num_is_lt else .num_is_gt;
                const cmp_expr = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = cmp_op,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_best),
                        try self.addLocalExpr(cur_elem),
                    }),
                } } });
                const cmp_loc = try self.freshLocal(self.prim_bool_ty);
                const pick_expr = try self.program.addExpr(.{ .ty = st.in_elem_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(cmp_loc),
                        .body = try self.addLocalExpr(cur_best),
                    }}),
                    .final_else = try self.addLocalExpr(cur_elem),
                } } });
                const next_best = try self.freshLocal(st.in_elem_ty);
                var cmp_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer cmp_stmts.deinit(self.allocator);
                try cmp_stmts.append(self.allocator, try self.addLetLocal(cmp_loc, cmp_expr));
                try cmp_stmts.append(self.allocator, try self.addLetLocal(next_best, pick_expr));
                const cmp_cont = try self.wrapBlockIfNeeded(&cmp_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_best, hv_slot, bool_locals.?.true_local));
                const first_cont = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, cur_elem, hv_slot, bool_locals.?.true_local);
                return try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(state_vals[hv_slot]),
                        .body = cmp_cont,
                    }}),
                    .final_else = first_cont,
                } } });
            },
            .str_join_with => {
                const a_slot = acc_slot.?;
                const hv_slot = has_val_slot.?;
                const cur_acc = state_vals[a_slot];
                const sep_loc = sep_local.?;

                // Subsequent emitted items (`has_val == true`): append separator then element.
                var sub_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer sub_stmts.deinit(self.allocator);
                const acc_sep_loc = try self.freshLocal(st.result_ty);
                const acc_sep_expr = try self.program.addExpr(.{ .ty = st.result_ty, .data = .{ .low_level = .{
                    .op = .str_append,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_acc),
                        try self.addLocalExpr(sep_loc),
                    }),
                } } });
                try sub_stmts.append(self.allocator, try self.addLetLocal(acc_sep_loc, acc_sep_expr));
                const acc_next_loc = try self.freshLocal(st.result_ty);
                const acc_next_expr = try self.program.addExpr(.{ .ty = st.result_ty, .data = .{ .low_level = .{
                    .op = .str_append,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(acc_sep_loc),
                        try self.addLocalExpr(cur_elem),
                    }),
                } } });
                try sub_stmts.append(self.allocator, try self.addLetLocal(acc_next_loc, acc_next_expr));
                const sub_cont = try self.wrapBlockIfNeeded(
                    &sub_stmts,
                    try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, acc_next_loc, hv_slot, bool_locals.?.true_local),
                );

                // First emitted item (`has_val == false`): append element directly onto empty accumulator.
                var first_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer first_stmts.deinit(self.allocator);
                const first_acc_loc = try self.freshLocal(st.result_ty);
                const first_acc_expr = try self.program.addExpr(.{ .ty = st.result_ty, .data = .{ .low_level = .{
                    .op = .str_append,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_acc),
                        try self.addLocalExpr(cur_elem),
                    }),
                } } });
                try first_stmts.append(self.allocator, try self.addLetLocal(first_acc_loc, first_acc_expr));
                const first_cont = try self.wrapBlockIfNeeded(
                    &first_stmts,
                    try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, first_acc_loc, hv_slot, bool_locals.?.true_local),
                );

                return try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(state_vals[hv_slot]),
                        .body = sub_cont,
                    }}),
                    .final_else = first_cont,
                } } });
            },
            .map_try, .map_try_bang => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const cb_info = self.inspectTryType(cb_fn.ret).?;
                const res_info = self.inspectTryType(consumer.result_ty).?;
                const res_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const res_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(res_loc, res_call));

                const ok_val = try self.freshLocal(cb_info.ok_payload_ty);
                var ok_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer ok_stmts.deinit(self.allocator);
                const next_out = try self.emitListAppend(&ok_stmts, res_info.ok_payload_ty, state_vals[a_slot], ok_val, one_local, needs_grow_append);
                const ok_body = try self.wrapBlockIfNeeded(&ok_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, null, null));

                const err_val = try self.freshLocal(cb_info.err_payload_ty);
                const err_loc = try self.freshLocal(consumer.result_ty);
                const err_e = try self.emitTryErr(res_info, try self.addLocalExpr(err_val));
                const err_body = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(err_loc, err_e)}),
                    .final_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = try self.addLocalExpr(err_loc) } }),
                } } });

                const match_expr = try self.emitTryMatchBoth(cb_info, res_loc, ok_val, ok_body, err_val, err_body, loop_ret_ty);
                return try self.wrapBlockIfNeeded(&stmts, match_expr);
            },
            .keep_if_try, .keep_if_try_bang => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const cb_info = self.inspectTryType(cb_fn.ret).?;
                const res_info = self.inspectTryType(consumer.result_ty).?;
                const res_call = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const res_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(res_loc, res_call));

                const ok_bool = try self.freshLocal(self.prim_bool_ty);
                var app_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer app_stmts.deinit(self.allocator);
                const next_out = try self.emitListAppend(&app_stmts, res_info.ok_payload_ty, state_vals[a_slot], cur_elem, one_local, needs_grow_append);
                const keep_arm = try self.wrapBlockIfNeeded(&app_stmts, try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, next_out, null, null));
                const skip_arm = try self.emitContinueState(loop_ret_ty, cont_idx, state_vals);
                const ok_body = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(ok_bool),
                        .body = keep_arm,
                    }}),
                    .final_else = skip_arm,
                } } });

                const err_val = try self.freshLocal(cb_info.err_payload_ty);
                const err_loc = try self.freshLocal(consumer.result_ty);
                const err_e = try self.emitTryErr(res_info, try self.addLocalExpr(err_val));
                const err_body = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(err_loc, err_e)}),
                    .final_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = try self.addLocalExpr(err_loc) } }),
                } } });

                const match_expr = try self.emitTryMatchBoth(cb_info, res_loc, ok_bool, ok_body, err_val, err_body, loop_ret_ty);
                return try self.wrapBlockIfNeeded(&stmts, match_expr);
            },
            .fold_try => {
                const a_slot = acc_slot.?;
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const cb_info = self.inspectTryType(cb_fn.ret).?;
                const res_info = self.inspectTryType(consumer.result_ty).?;
                const res_call = try self.emitStageCall(call_specs[si], &.{ state_vals[a_slot], cur_elem }, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                const res_loc = try self.freshLocal(cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetLocal(res_loc, res_call));

                const ok_state = try self.freshLocal(cb_info.ok_payload_ty);
                const ok_body = try self.emitContinueReplacing(loop_ret_ty, cont_idx, state_vals, a_slot, ok_state, null, null);

                const err_val = try self.freshLocal(cb_info.err_payload_ty);
                const err_loc = try self.freshLocal(consumer.result_ty);
                const err_e = try self.emitTryErr(res_info, try self.addLocalExpr(err_val));
                const err_body = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(err_loc, err_e)}),
                    .final_expr = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .break_ = try self.addLocalExpr(err_loc) } }),
                } } });

                const match_expr = try self.emitTryMatchBoth(cb_info, res_loc, ok_state, ok_body, err_val, err_body, loop_ret_ty);
                return try self.wrapBlockIfNeeded(&stmts, match_expr);
            },
            .for_each_bang => {
                const cb_fn = self.program.getFn(st.callback.?.fn_id);
                const call_e = try self.emitStageCall(call_specs[si], &.{cur_elem}, state_vals, counter_param_to_slot, jm_inner_list_param, jm_next_inner_idx_param, loop_target, xs_local, outer_next_idx_local, cap_expr_locals, cb_fn.ret);
                try stmts.append(self.allocator, try self.addLetWildcard(call_e));
                return try self.wrapBlockIfNeeded(&stmts, try self.emitContinueState(loop_ret_ty, cont_idx, state_vals));
            },
            .repeat,
            .none,
            => unreachable, // consumer.op.isConsumer() verified
        }
    }

    fn hasResolvedFnRefCapture(
        self: *const Context,
        captures: Ast.Span(Ast.CaptureOperand),
        local_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        local_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
    ) bool {
        const ops = self.program.captureOperandSpan(captures);
        for (0..captures.len) |i| {
            if (self.resolveFnRef(GuardedList.at(ops, i).value, local_fn_refs, local_aliases) != null) {
                return true;
            }
        }
        return false;
    }

    /// Build a capture-free cold drain helper function:
    ///   `drain(xs, start_idx, cap_0, cap_1, ...) -> U64`
    /// For each trapping stage `t` in `0..earlier_stages.len` (in strict stage order!),
    /// runs a loop `j = start_idx .. len - 1` executing stages `0..t` (discarding result).
    /// Because earlier loops already proved stages `0..t-1` never crash on `start_idx..len-1`,
    /// the very first crash encountered is guaranteed to be the exact earliest stage & index.
    fn buildColdDrainFn(
        self: *Context,
        enclosing_fn: Ast.FnId,
        xs_ty: Type.TypeId,
        root_is_repeat: bool,
        rep_len_local: ?Ast.LocalId,
        start_stage: usize,
        jm_stage_idx: ?usize,
        jm_inner_list_param: ?Ast.LocalId,
        jm_next_inner_idx_param: ?Ast.LocalId,
        earlier_stages: []const Stage,
        plain_clones: []const ?Ast.FnId,
        stage_flat_caps: []const []Ast.LocalId,
        stage_counter_params: []const ?Ast.LocalId,
        stage_limit_locals: []const ?Ast.LocalId,
        drain_caps: []const Ast.LocalId,
        chain_ord: u32,
        stage_ord: u32,
    ) Allocator.Error!Ast.FnId {
        const enc = self.program.getFn(enclosing_fn);
        const xs_param = try self.freshLocal(xs_ty);
        const start_param = try self.freshLocal(self.u64_ty);

        var params: std.ArrayList(Ast.TypedLocal) = .empty;
        defer params.deinit(self.allocator);
        try params.append(self.allocator, .{ .local = xs_param, .ty = xs_ty });
        try params.append(self.allocator, .{ .local = start_param, .ty = self.u64_ty });

        var cap_to_param = collections.DenseMap(Ast.LocalId, Ast.LocalId).init(self.allocator);
        defer cap_to_param.deinit();
        for (drain_caps) |cloc| {
            const cty = self.program.getLocal(cloc).ty;
            const p = try self.freshLocal(cty);
            try params.append(self.allocator, .{ .local = p, .ty = cty });
            try cap_to_param.put(cloc, p);
        }

        const fn_id = try self.program.addFn(.{
            .symbol = self.freshSymbol(),
            .source = sanitizedCloneSource(enc.source),
            .root_identity = enc.root_identity,
            .spec_constr_pattern = self.makePatternDigest("list_fusion_drain", enclosing_fn, chain_ord, stage_ord, 0),
            .args = try self.program.addTypedLocalSpan(params.items),
            .captures = .empty(),
            .body = .{ .hosted = .empty() },
            .ret = self.u64_ty,
        });

        const outer_shapes = self.program.beginFnShapes(fn_id);
        var shapes_open = true;
        errdefer if (shapes_open) {
            _ = self.program.finishFnShapes(outer_shapes);
        };
        var stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer stmts.deinit(self.allocator);

        const len_loc: Ast.LocalId = if (root_is_repeat)
            cap_to_param.get(rep_len_local.?).?
        else blk: {
            const l = try self.freshLocal(self.u64_ty);
            const len_expr = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                .op = .list_len,
                .args = try self.program.addExprSpan(&.{try self.addLocalExpr(xs_param)}),
            } } });
            try stmts.append(self.allocator, try self.addLetLocal(l, len_expr));
            break :blk l;
        };
        const one_loc = try self.freshLocal(self.u64_ty);
        try stmts.append(self.allocator, try self.addLetLocal(one_loc, try self.addIntLit(1, self.u64_ty)));
        const zero_loc = try self.freshLocal(self.u64_ty);
        try stmts.append(self.allocator, try self.addLetLocal(zero_loc, try self.addIntLit(0, self.u64_ty)));

        // Emit one sequential drain loop per trapping earlier stage `t`.
        for (earlier_stages, 0..) |st, t| {
            if (t < start_stage) continue;
            const cb = st.callback orelse continue;
            if (!cb.trap_class.mayTrap()) continue;

            // If `t` is strictly AFTER `join_map` at `jm_idx`, first drain the remaining elements
            // of the current inner list (`next_inner_idx .. len(cur_inner_list) - 1`), capturing
            // the updated post-`join_map` counters to seed the outer drain loop!
            var post_jm_init = collections.DenseMap(usize, Ast.LocalId).init(self.allocator);
            defer post_jm_init.deinit();

            if (jm_stage_idx) |jmi| {
                if (t > jmi) {
                    const cur_inner_p = cap_to_param.get(jm_inner_list_param.?).?;
                    const start_inner_p = cap_to_param.get(jm_next_inner_idx_param.?).?;
                    const cur_inner_len = try self.freshLocal(self.u64_ty);
                    const cur_inner_len_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                        .op = .list_len,
                        .args = try self.program.addExprSpan(&.{try self.addLocalExpr(cur_inner_p)}),
                    } } });
                    try stmts.append(self.allocator, try self.addLetLocal(cur_inner_len, cur_inner_len_e));

                    const jj_param = try self.freshLocal(self.u64_ty);
                    const next_jj = try self.freshLocal(self.u64_ty);
                    const inner_elem = try self.freshLocal(earlier_stages[jmi].out_elem_ty);

                    var a_params: std.ArrayList(Ast.TypedLocal) = .empty;
                    defer a_params.deinit(self.allocator);
                    var a_inits: std.ArrayList(Ast.ExprId) = .empty;
                    defer a_inits.deinit(self.allocator);
                    try a_params.append(self.allocator, .{ .local = jj_param, .ty = self.u64_ty });
                    try a_inits.append(self.allocator, try self.addLocalExpr(start_inner_p));

                    const a_cnt_slot = try self.allocator.alloc(?usize, t + 1);
                    defer self.allocator.free(a_cnt_slot);
                    @memset(a_cnt_slot, null);
                    var a_stage_ids: std.ArrayList(usize) = .empty;
                    defer a_stage_ids.deinit(self.allocator);
                    for (jmi + 1..t + 1) |pj| {
                        if (stage_counter_params[pj]) |cp| {
                            const slot = a_params.items.len - 1;
                            const dp = try self.freshLocal(self.u64_ty);
                            try a_params.append(self.allocator, .{ .local = dp, .ty = self.u64_ty });
                            try a_inits.append(self.allocator, try self.addLocalExpr(cap_to_param.get(cp).?));
                            a_cnt_slot[pj] = slot;
                            try a_stage_ids.append(self.allocator, pj);
                        }
                    }

                    const a_init_state = try self.allocator.alloc(Ast.LocalId, a_params.items.len - 1);
                    defer self.allocator.free(a_init_state);
                    for (a_params.items[1..], 0..) |dp, k| a_init_state[k] = dp.local;
                    const a_ret_ty = try self.statePackType(a_init_state);

                    const a_step = try self.emitDrainPrefixRecursive(
                        earlier_stages[0 .. t + 1],
                        plain_clones[0 .. t + 1],
                        stage_flat_caps[0 .. t + 1],
                        a_cnt_slot,
                        stage_limit_locals[0 .. t + 1],
                        &cap_to_param,
                        jmi + 1,
                        inner_elem,
                        jj_param,
                        next_jj,
                        zero_loc,
                        one_loc,
                        a_ret_ty,
                        a_init_state,
                    );

                    var a_iter_stmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer a_iter_stmts.deinit(self.allocator);
                    const a_get = try self.program.addExpr(.{ .ty = earlier_stages[jmi].out_elem_ty, .data = .{ .low_level = .{
                        .op = .list_get_unsafe,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(cur_inner_p),
                            try self.addLocalExpr(jj_param),
                        }),
                    } } });
                    try a_iter_stmts.append(self.allocator, try self.addLetLocal(inner_elem, a_get));
                    const a_inc = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                        .op = .num_int_add_wrap,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(jj_param),
                            try self.addLocalExpr(one_loc),
                        }),
                    } } });
                    try a_iter_stmts.append(self.allocator, try self.addLetLocal(next_jj, a_inc));
                    const a_iter_blk = try self.wrapBlockIfNeeded(&a_iter_stmts, a_step);

                    const a_cond = try self.freshLocal(self.prim_bool_ty);
                    const a_cond_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                        .op = .num_is_lt,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(jj_param),
                            try self.addLocalExpr(cur_inner_len),
                        }),
                    } } });
                    const a_brk = try self.emitBreakPackedState(a_ret_ty, zero_loc, a_init_state);
                    const a_if = try self.program.addExpr(.{ .ty = a_ret_ty, .data = .{ .if_ = .{
                        .branches = try self.program.addIfBranchSpan(&.{.{
                            .cond = try self.addLocalExpr(a_cond),
                            .body = a_iter_blk,
                        }}),
                        .final_else = a_brk,
                    } } });
                    const a_body = try self.program.addExpr(.{ .ty = a_ret_ty, .data = .{ .block = .{
                        .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(a_cond, a_cond_e)}),
                        .final_expr = a_if,
                    } } });
                    const a_lp = try self.program.addExpr(.{ .ty = a_ret_ty, .data = .{ .loop_ = .{
                        .params = try self.program.addTypedLocalSpan(a_params.items),
                        .initial_values = try self.program.addExprSpan(a_inits.items),
                        .body = a_body,
                    } } });
                    const a_res = try self.freshLocal(a_ret_ty);
                    try stmts.append(self.allocator, try self.addLetLocal(a_res, a_lp));
                    const a_unpacked = try self.unpackPackedState(&stmts, a_res, a_init_state);
                    defer self.allocator.free(a_unpacked);
                    for (a_stage_ids.items, 0..) |pj, k| {
                        try post_jm_init.put(pj, a_unpacked[k]);
                    }
                }
            }

            const j_param = try self.freshLocal(self.u64_ty);
            const next_j = try self.freshLocal(self.u64_ty);
            const elem0: Ast.LocalId = if (root_is_repeat) xs_param else try self.freshLocal(earlier_stages[start_stage].in_elem_ty);

            var d_loop_params: std.ArrayList(Ast.TypedLocal) = .empty;
            defer d_loop_params.deinit(self.allocator);
            var d_loop_inits: std.ArrayList(Ast.ExprId) = .empty;
            defer d_loop_inits.deinit(self.allocator);
            try d_loop_params.append(self.allocator, .{ .local = j_param, .ty = self.u64_ty });
            try d_loop_inits.append(self.allocator, try self.addLocalExpr(start_param));

            const d_cnt_slot = try self.allocator.alloc(?usize, t + 1);
            defer self.allocator.free(d_cnt_slot);
            @memset(d_cnt_slot, null);
            for (start_stage..t + 1) |pj| {
                if (stage_counter_params[pj]) |cp| {
                    const slot = d_loop_params.items.len - 1;
                    const dp = try self.freshLocal(self.u64_ty);
                    try d_loop_params.append(self.allocator, .{ .local = dp, .ty = self.u64_ty });
                    const init_loc = post_jm_init.get(pj) orelse cap_to_param.get(cp).?;
                    try d_loop_inits.append(self.allocator, try self.addLocalExpr(init_loc));
                    d_cnt_slot[pj] = slot;
                }
            }

            const d_init_state = try self.allocator.alloc(Ast.LocalId, d_loop_params.items.len - 1);
            defer self.allocator.free(d_init_state);
            for (d_loop_params.items[1..], 0..) |dp, k| d_init_state[k] = dp.local;

            const step_body = try self.emitDrainPrefixRecursive(
                earlier_stages[0 .. t + 1],
                plain_clones[0 .. t + 1],
                stage_flat_caps[0 .. t + 1],
                d_cnt_slot,
                stage_limit_locals[0 .. t + 1],
                &cap_to_param,
                start_stage,
                elem0,
                j_param,
                next_j,
                zero_loc,
                one_loc,
                self.u64_ty,
                d_init_state,
            );

            var iter_stmts: std.ArrayList(Ast.StmtId) = .empty;
            defer iter_stmts.deinit(self.allocator);
            {
                if (!root_is_repeat) {
                    const get_e = try self.program.addExpr(.{ .ty = earlier_stages[start_stage].in_elem_ty, .data = .{ .low_level = .{
                        .op = .list_get_unsafe,
                        .args = try self.program.addExprSpan(&.{
                            try self.addLocalExpr(xs_param),
                            try self.addLocalExpr(j_param),
                        }),
                    } } });
                    try iter_stmts.append(self.allocator, try self.addLetLocal(elem0, get_e));
                }

                const inc_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(j_param),
                        try self.addLocalExpr(one_loc),
                    }),
                } } });
                try iter_stmts.append(self.allocator, try self.addLetLocal(next_j, inc_e));
            }
            const iter_block = try self.wrapBlockIfNeeded(&iter_stmts, step_body);

            const cond_loc = try self.freshLocal(self.prim_bool_ty);
            const cond_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_lt,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(j_param),
                    try self.addLocalExpr(len_loc),
                }),
            } } });
            const break_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .break_ = try self.addLocalExpr(zero_loc) } });
            const lp_if = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .if_ = .{
                .branches = try self.program.addIfBranchSpan(&.{.{
                    .cond = try self.addLocalExpr(cond_loc),
                    .body = iter_block,
                }}),
                .final_else = break_e,
            } } });
            const lp_body = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .block = .{
                .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(cond_loc, cond_e)}),
                .final_expr = lp_if,
            } } });
            const lp = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .loop_ = .{
                .params = try self.program.addTypedLocalSpan(d_loop_params.items),
                .initial_values = try self.program.addExprSpan(d_loop_inits.items),
                .body = lp_body,
            } } });
            try stmts.append(self.allocator, try self.addLetWildcard(lp));
        }

        const body_expr = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .block = .{
            .statements = try self.program.addStmtSpan(stmts.items),
            .final_expr = try self.addLocalExpr(zero_loc),
        } } });
        shapes_open = false;
        const shapes = self.program.finishFnShapes(outer_shapes);
        var fn_ = self.program.getFn(fn_id);
        fn_.body = .{ .roc = body_expr };
        fn_.shapes = shapes;
        self.program.setFn(fn_id, fn_);
        return fn_id;
    }

    fn emitDrainPrefixRecursive(
        self: *Context,
        prefix_stages: []const Stage,
        plain_clones: []const ?Ast.FnId,
        stage_flat_caps: []const []Ast.LocalId,
        d_cnt_slot: []const ?usize,
        stage_limit_locals: []const ?Ast.LocalId,
        cap_to_param: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        si: usize,
        cur_elem: Ast.LocalId,
        j_param: Ast.LocalId,
        next_j: Ast.LocalId,
        zero_loc: Ast.LocalId,
        one_loc: Ast.LocalId,
        loop_ret_ty: Type.TypeId,
        d_state: []const Ast.LocalId,
    ) Allocator.Error!Ast.ExprId {
        const st = prefix_stages[si];
        var stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer stmts.deinit(self.allocator);

        // Handle callback-free slicing stages (`drop_first`, `take_first`) first.
        if (st.op == .drop_first) {
            const slot = d_cnt_slot[si].?;
            const lim_p = cap_to_param.get(stage_limit_locals[si].?).?;
            const cur_c = d_state[slot];
            const next_c = try self.freshLocal(self.u64_ty);
            const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                .op = .num_int_add_wrap,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(cur_c),
                    try self.addLocalExpr(one_loc),
                }),
            } } });
            try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
            const next_d_state = try self.allocator.dupe(Ast.LocalId, d_state);
            defer self.allocator.free(next_d_state);
            next_d_state[slot] = next_c;

            const cond_loc = try self.freshLocal(self.prim_bool_ty);
            const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_lt,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(cur_c),
                    try self.addLocalExpr(lim_p),
                }),
            } } });
            try stmts.append(self.allocator, try self.addLetLocal(cond_loc, lt_e));
            const skip = try self.emitContinueState(loop_ret_ty, next_j, next_d_state);
            const rest = try self.emitDrainPrefixRecursive(prefix_stages, plain_clones, stage_flat_caps, d_cnt_slot, stage_limit_locals, cap_to_param, si + 1, cur_elem, j_param, next_j, zero_loc, one_loc, loop_ret_ty, next_d_state);
            const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                .branches = try self.program.addIfBranchSpan(&.{.{
                    .cond = try self.addLocalExpr(cond_loc),
                    .body = skip,
                }}),
                .final_else = rest,
            } } });
            return try self.wrapBlockIfNeeded(&stmts, if_e);
        }
        if (st.op == .take_first) {
            const slot = d_cnt_slot[si].?;
            const lim_p = cap_to_param.get(stage_limit_locals[si].?).?;
            const cur_c = d_state[slot];
            const cond_loc = try self.freshLocal(self.prim_bool_ty);
            const lt_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_lt,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(cur_c),
                    try self.addLocalExpr(lim_p),
                }),
            } } });
            try stmts.append(self.allocator, try self.addLetLocal(cond_loc, lt_e));

            const next_c = try self.freshLocal(self.u64_ty);
            const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                .op = .num_int_add_wrap,
                .args = try self.program.addExprSpan(&.{
                    try self.addLocalExpr(cur_c),
                    try self.addLocalExpr(one_loc),
                }),
            } } });
            const next_d_state = try self.allocator.dupe(Ast.LocalId, d_state);
            defer self.allocator.free(next_d_state);
            next_d_state[slot] = next_c;
            var keep_stmts: std.ArrayList(Ast.StmtId) = .empty;
            defer keep_stmts.deinit(self.allocator);
            try keep_stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
            const rest = try self.emitDrainPrefixRecursive(prefix_stages, plain_clones, stage_flat_caps, d_cnt_slot, stage_limit_locals, cap_to_param, si + 1, cur_elem, j_param, next_j, zero_loc, one_loc, loop_ret_ty, next_d_state);
            const keep_body = try self.wrapBlockIfNeeded(&keep_stmts, rest);
            const skip = try self.emitContinueState(loop_ret_ty, next_j, d_state);
            const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                .branches = try self.program.addIfBranchSpan(&.{.{
                    .cond = try self.addLocalExpr(cond_loc),
                    .body = keep_body,
                }}),
                .final_else = skip,
            } } });
            return try self.wrapBlockIfNeeded(&stmts, if_e);
        }

        const clone_id = plain_clones[si].?;
        const ret_ty = self.program.getFn(clone_id).ret;

        const next_d_state = try self.allocator.dupe(Ast.LocalId, d_state);
        defer self.allocator.free(next_d_state);

        var call_args: std.ArrayList(Ast.ExprId) = .empty;
        defer call_args.deinit(self.allocator);
        try call_args.append(self.allocator, try self.addLocalExpr(cur_elem));
        if (st.op == .map_with_index) {
            const idx_loc: Ast.LocalId = if (d_cnt_slot[si]) |slot| blk_dc: {
                const cur_c = d_state[slot];
                const next_c = try self.freshLocal(self.u64_ty);
                const inc_c = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(cur_c),
                        try self.addLocalExpr(one_loc),
                    }),
                } } });
                try stmts.append(self.allocator, try self.addLetLocal(next_c, inc_c));
                next_d_state[slot] = next_c;
                break :blk_dc cur_c;
            } else j_param;
            try call_args.append(self.allocator, try self.addLocalExpr(idx_loc));
        }
        for (stage_flat_caps[si]) |cloc| {
            try call_args.append(self.allocator, try self.addLocalExpr(cap_to_param.get(cloc).?));
        }
        const call_e = try self.program.addExpr(.{ .ty = ret_ty, .data = .{ .call_proc = .{
            .callee = .{ .lifted = clone_id },
            .args = try self.program.addExprSpan(call_args.items),
            .captures = .empty(),
            .is_cold = true,
        } } });

        if (si + 1 == prefix_stages.len) {
            try stmts.append(self.allocator, try self.addLetWildcard(call_e));
            return try self.wrapBlockIfNeeded(&stmts, try self.emitContinueState(loop_ret_ty, next_j, next_d_state));
        }

        switch (st.op) {
            .keep_if, .drop_if => {
                const pred_loc = try self.freshLocal(ret_ty);
                try stmts.append(self.allocator, try self.addLetLocal(pred_loc, call_e));
                const rest = try self.emitDrainPrefixRecursive(
                    prefix_stages,
                    plain_clones,
                    stage_flat_caps,
                    d_cnt_slot,
                    stage_limit_locals,
                    cap_to_param,
                    si + 1,
                    cur_elem,
                    j_param,
                    next_j,
                    zero_loc,
                    one_loc,
                    loop_ret_ty,
                    next_d_state,
                );
                const skip = try self.emitContinueState(loop_ret_ty, next_j, next_d_state);
                const if_e = try self.program.addExpr(.{ .ty = loop_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(pred_loc),
                        .body = if (st.op == .keep_if) rest else skip,
                    }}),
                    .final_else = if (st.op == .keep_if) skip else rest,
                } } });
                return try self.wrapBlockIfNeeded(&stmts, if_e);
            },
            .keep_oks, .keep_errs => {
                const try_info = self.inspectTryType(ret_ty).?;
                const res_loc = try self.freshLocal(ret_ty);
                try stmts.append(self.allocator, try self.addLetLocal(res_loc, call_e));
                const next_elem = try self.freshLocal(st.out_elem_ty);
                const rest = try self.emitDrainPrefixRecursive(
                    prefix_stages,
                    plain_clones,
                    stage_flat_caps,
                    d_cnt_slot,
                    stage_limit_locals,
                    cap_to_param,
                    si + 1,
                    next_elem,
                    j_param,
                    next_j,
                    zero_loc,
                    one_loc,
                    loop_ret_ty,
                    next_d_state,
                );
                const skip = try self.emitContinueState(loop_ret_ty, next_j, next_d_state);
                const match_e = try self.emitTryMatch(
                    try_info,
                    res_loc,
                    st.op == .keep_oks,
                    next_elem,
                    rest,
                    skip,
                    loop_ret_ty,
                );
                return try self.wrapBlockIfNeeded(&stmts, match_e);
            },
            .map, .map_with_index => {
                const next_elem = try self.freshLocal(st.out_elem_ty);
                try stmts.append(self.allocator, try self.addLetLocal(next_elem, call_e));
                const rest = try self.emitDrainPrefixRecursive(
                    prefix_stages,
                    plain_clones,
                    stage_flat_caps,
                    d_cnt_slot,
                    stage_limit_locals,
                    cap_to_param,
                    si + 1,
                    next_elem,
                    j_param,
                    next_j,
                    zero_loc,
                    one_loc,
                    loop_ret_ty,
                    next_d_state,
                );
                return try self.wrapBlockIfNeeded(&stmts, rest);
            },
            .join_map => {
                const inner_list = try self.freshLocal(ret_ty);
                try stmts.append(self.allocator, try self.addLetLocal(inner_list, call_e));
                const inner_len = try self.freshLocal(self.u64_ty);
                const inner_len_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .list_len,
                    .args = try self.program.addExprSpan(&.{try self.addLocalExpr(inner_list)}),
                } } });
                try stmts.append(self.allocator, try self.addLetLocal(inner_len, inner_len_e));

                const jj = try self.freshLocal(self.u64_ty);
                const next_jj = try self.freshLocal(self.u64_ty);
                const inner_elem = try self.freshLocal(st.out_elem_ty);

                var inner_params: std.ArrayList(Ast.TypedLocal) = .empty;
                defer inner_params.deinit(self.allocator);
                var inner_inits: std.ArrayList(Ast.ExprId) = .empty;
                defer inner_inits.deinit(self.allocator);
                try inner_params.append(self.allocator, .{ .local = jj, .ty = self.u64_ty });
                try inner_inits.append(self.allocator, try self.addLocalExpr(zero_loc));

                const inner_state = try self.allocator.alloc(Ast.LocalId, next_d_state.len);
                defer self.allocator.free(inner_state);
                for (next_d_state, 0..) |sv, k| {
                    const ip = try self.freshLocal(self.u64_ty);
                    try inner_params.append(self.allocator, .{ .local = ip, .ty = self.u64_ty });
                    try inner_inits.append(self.allocator, try self.addLocalExpr(sv));
                    inner_state[k] = ip;
                }
                const inner_ret_ty = try self.statePackType(inner_state);

                const inner_step = try self.emitDrainPrefixRecursive(
                    prefix_stages,
                    plain_clones,
                    stage_flat_caps,
                    d_cnt_slot,
                    stage_limit_locals,
                    cap_to_param,
                    si + 1,
                    inner_elem,
                    jj,
                    next_jj,
                    zero_loc,
                    one_loc,
                    inner_ret_ty,
                    inner_state,
                );

                var inner_iter_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer inner_iter_stmts.deinit(self.allocator);
                const get_e = try self.program.addExpr(.{ .ty = st.out_elem_ty, .data = .{ .low_level = .{
                    .op = .list_get_unsafe,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(inner_list),
                        try self.addLocalExpr(jj),
                    }),
                } } });
                try inner_iter_stmts.append(self.allocator, try self.addLetLocal(inner_elem, get_e));
                const inc_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .low_level = .{
                    .op = .num_int_add_wrap,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(jj),
                        try self.addLocalExpr(one_loc),
                    }),
                } } });
                try inner_iter_stmts.append(self.allocator, try self.addLetLocal(next_jj, inc_e));
                const inner_iter_blk = try self.wrapBlockIfNeeded(&inner_iter_stmts, inner_step);

                const inner_cond = try self.freshLocal(self.prim_bool_ty);
                const inner_cond_e = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = .num_is_lt,
                    .args = try self.program.addExprSpan(&.{
                        try self.addLocalExpr(jj),
                        try self.addLocalExpr(inner_len),
                    }),
                } } });
                const inner_brk = try self.emitBreakPackedState(inner_ret_ty, zero_loc, inner_state);
                const inner_if = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(inner_cond),
                        .body = inner_iter_blk,
                    }}),
                    .final_else = inner_brk,
                } } });
                const inner_body = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{try self.addLetLocal(inner_cond, inner_cond_e)}),
                    .final_expr = inner_if,
                } } });
                const inner_lp = try self.program.addExpr(.{ .ty = inner_ret_ty, .data = .{ .loop_ = .{
                    .params = try self.program.addTypedLocalSpan(inner_params.items),
                    .initial_values = try self.program.addExprSpan(inner_inits.items),
                    .body = inner_body,
                } } });
                const inner_res = try self.freshLocal(inner_ret_ty);
                try stmts.append(self.allocator, try self.addLetLocal(inner_res, inner_lp));
                const after_d = try self.unpackPackedState(&stmts, inner_res, next_d_state);
                defer self.allocator.free(after_d);
                return try self.wrapBlockIfNeeded(&stmts, try self.emitContinueState(loop_ret_ty, next_j, after_d));
            },
            .none,
            .fold,
            .fold_with_index,
            .count_if,
            .any,
            .all,
            .len,
            .find_first,
            .sum,
            .min,
            .max,
            .take_first,
            .drop_first,
            .repeat,
            .str_join_with,
            .map_try,
            .keep_if_try,
            .fold_try,
            .for_each_bang,
            .map_try_bang,
            .keep_if_try_bang,
            => unreachable, // prefix stages are producers
        }
    }

    const GuardInfo = struct {
        drain_fn: Ast.FnId,
        xs_param: Ast.LocalId,
        next_idx_param: Ast.LocalId,
        drain_cap_params: []const Ast.LocalId,
    };

    /// Build a capture-free plain clone of `src_fn` (devirtualizing any capture-bound
    /// `call_value`s to direct `call_proc`s).
    fn buildPlainClone(
        self: *Context,
        enclosing_fn: Ast.FnId,
        src_fn_id: Ast.FnId,
        src_captures: Ast.Span(Ast.CaptureOperand),
        flat_caps: []const Ast.LocalId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
    ) Allocator.Error!Ast.FnId {
        var sub_ord: u32 = 1;
        return try self.buildClonedCallback(
            enclosing_fn,
            src_fn_id,
            src_captures,
            flat_caps,
            null,
            null,
            null,
            outer_fn_refs,
            outer_aliases,
            cap_expr_locals,
            chain_ord,
            stage_ord,
            &sub_ord,
            0,
        );
    }

    /// Build a capture-free guarded clone of `src_fn` where every trap site calls
    /// `drain_fn(xs, next_idx, ...)` before executing the original trapping op/crash.
    fn buildGuardedClone(
        self: *Context,
        enclosing_fn: Ast.FnId,
        src_fn_id: Ast.FnId,
        src_captures: Ast.Span(Ast.CaptureOperand),
        flat_caps: []const Ast.LocalId,
        drain_fn: Ast.FnId,
        drain_caps: []const Ast.LocalId,
        xs_ty: Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
    ) Allocator.Error!Ast.FnId {
        var sub_ord: u32 = 100;
        return try self.buildClonedCallback(
            enclosing_fn,
            src_fn_id,
            src_captures,
            flat_caps,
            drain_fn,
            drain_caps,
            xs_ty,
            outer_fn_refs,
            outer_aliases,
            cap_expr_locals,
            chain_ord,
            stage_ord,
            &sub_ord,
            0,
        );
    }

    fn buildClonedCallback(
        self: *Context,
        enclosing_fn: Ast.FnId,
        src_fn_id: Ast.FnId,
        src_captures: Ast.Span(Ast.CaptureOperand),
        flat_caps: []const Ast.LocalId,
        maybe_drain_fn: ?Ast.FnId,
        maybe_drain_caps: ?[]const Ast.LocalId,
        maybe_xs_ty: ?Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: *u32,
        depth: u32,
    ) Allocator.Error!Ast.FnId {
        const src_fn = self.program.getFn(src_fn_id);
        const src_body = switch (src_fn.body) {
            .roc => |b| b,
            .hosted => unreachable, // analyzeCallback rejects hosted
        };
        const my_sub_ord = sub_ord.*;
        sub_ord.* += 1;

        var params: std.ArrayList(Ast.TypedLocal) = .empty;
        defer params.deinit(self.allocator);

        var renames: BodyCopy.Renames = .empty;
        defer renames.deinit(self.allocator);

        // Original parameters.
        const orig_args = self.program.typedLocalSpan(src_fn.args);
        for (0..src_fn.args.len) |ai| {
            const a = GuardedList.at(orig_args, ai);
            const p = try self.freshLocal(a.ty);
            try params.append(self.allocator, .{ .local = p, .ty = a.ty });
            try renames.put(self.allocator, a.local, p);
        }

        // Flattened capture parameters (mapped from caller local -> new param local).
        var flat_cap_to_param = collections.DenseMap(Ast.LocalId, Ast.LocalId).init(self.allocator);
        defer flat_cap_to_param.deinit();
        for (flat_caps) |cloc| {
            const cty = self.program.getLocal(cloc).ty;
            const p = try self.freshLocal(cty);
            try params.append(self.allocator, .{ .local = p, .ty = cty });
            try flat_cap_to_param.put(cloc, p);
        }

        // Optional `(xs, next_idx)` parameters for guarded clones.
        var guard_info: ?GuardInfo = null;
        var drain_cap_params: std.ArrayList(Ast.LocalId) = .empty;
        defer drain_cap_params.deinit(self.allocator);
        if (maybe_drain_fn) |drain_fn| {
            const xs_p = try self.freshLocal(maybe_xs_ty.?);
            const idx_p = try self.freshLocal(self.u64_ty);
            try params.append(self.allocator, .{ .local = xs_p, .ty = maybe_xs_ty.? });
            try params.append(self.allocator, .{ .local = idx_p, .ty = self.u64_ty });
            for (maybe_drain_caps.?) |dc| {
                try drain_cap_params.append(self.allocator, flat_cap_to_param.get(dc).?);
            }
            guard_info = .{
                .drain_fn = drain_fn,
                .xs_param = xs_p,
                .next_idx_param = idx_p,
                .drain_cap_params = drain_cap_params.items,
            };
        }

        // Bind `src_fn.captures` to either `flat_cap_to_param` (for value captures)
        // or `slot_fn_refs` (for capture-bound `fn_ref`s to be devirtualized!).
        var slot_fn_refs = collections.DenseMap(Ast.LocalId, ResolvedFnRef).init(self.allocator);
        defer slot_fn_refs.deinit();
        const fn_caps = self.program.typedLocalSpan(src_fn.captures);
        const op_caps = self.program.captureOperandSpan(src_captures);
        for (0..src_fn.captures.len) |ci| {
            const slot = GuardedList.at(fn_caps, ci);
            const op = GuardedList.at(op_caps, ci);
            if (self.resolveFnRef(op.value, outer_fn_refs, outer_aliases)) |resolved| {
                try slot_fn_refs.put(slot.local, resolved);
            } else {
                const caller_loc: Ast.LocalId = if (self.program.getExpr(op.value).data == .local)
                    self.program.getExpr(op.value).data.local
                else
                    cap_expr_locals.get(op.value).?;
                try renames.put(self.allocator, slot.local, flat_cap_to_param.get(caller_loc).?);
            }
        }

        const fn_id = try self.program.addFn(.{
            .symbol = self.freshSymbol(),
            .source = sanitizedCloneSource(src_fn.source),
            .root_identity = src_fn.root_identity,
            .spec_constr_pattern = self.makePatternDigest(
                if (maybe_drain_fn != null) "list_fusion_guarded" else "list_fusion_plain",
                enclosing_fn,
                chain_ord,
                stage_ord,
                my_sub_ord,
            ),
            .args = try self.program.addTypedLocalSpan(params.items),
            .captures = .empty(),
            .body = .{ .hosted = .empty() },
            .ret = src_fn.ret,
        });

        const outer_shapes = self.program.beginFnShapes(fn_id);
        var shapes_open = true;
        errdefer if (shapes_open) {
            _ = self.program.finishFnShapes(outer_shapes);
        };
        var cloned_body = try BodyCopy.copyBindingOwnLocals(self.program, src_body, &self.symbols);
        cloned_body = try BodyCopy.copyRenamingReads(self.program, cloned_body, &renames);

        // Rewrite `call_value`s on capture-bound `fn_ref`s AND (if guarded) wrap all trap sites!
        const rewritten = try self.rewriteCloneBody(
            enclosing_fn,
            cloned_body,
            .scope,
            &slot_fn_refs,
            flat_caps,
            &flat_cap_to_param,
            guard_info,
            maybe_drain_fn,
            maybe_drain_caps,
            maybe_xs_ty,
            outer_fn_refs,
            outer_aliases,
            cap_expr_locals,
            chain_ord,
            stage_ord,
            sub_ord,
            depth,
        );

        shapes_open = false;
        const shapes = self.program.finishFnShapes(outer_shapes);
        var fn_ = self.program.getFn(fn_id);
        fn_.body = .{ .roc = rewritten };
        fn_.shapes = shapes;
        self.program.setFn(fn_id, fn_);
        return fn_id;
    }

    const RewritePos = enum { scope, operand, final };

    fn emitColdDrainStmt(self: *Context, gi: GuardInfo) Allocator.Error!Ast.StmtId {
        var args: std.ArrayList(Ast.ExprId) = .empty;
        defer args.deinit(self.allocator);
        try args.append(self.allocator, try self.addLocalExpr(gi.xs_param));
        try args.append(self.allocator, try self.addLocalExpr(gi.next_idx_param));
        for (gi.drain_cap_params) |p| {
            try args.append(self.allocator, try self.addLocalExpr(p));
        }
        const call_e = try self.program.addExpr(.{ .ty = self.u64_ty, .data = .{ .call_proc = .{
            .callee = .{ .lifted = gi.drain_fn },
            .args = try self.program.addExprSpan(args.items),
            .captures = .empty(),
            .is_cold = true,
        } } });
        return try self.addLetWildcard(call_e);
    }

    fn rewriteCloneBody(
        self: *Context,
        enclosing_fn: Ast.FnId,
        expr_id: Ast.ExprId,
        pos: RewritePos,
        slot_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        flat_caps: []const Ast.LocalId,
        flat_cap_to_param: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        guard_info: ?GuardInfo,
        maybe_drain_fn: ?Ast.FnId,
        maybe_drain_caps: ?[]const Ast.LocalId,
        maybe_xs_ty: ?Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: *u32,
        depth: u32,
    ) Allocator.Error!Ast.ExprId {
        var extra_stmts: std.ArrayList(Ast.StmtId) = .empty;
        defer extra_stmts.deinit(self.allocator);
        const res = try self.rewriteExprInto(
            enclosing_fn,
            expr_id,
            pos,
            &extra_stmts,
            slot_fn_refs,
            flat_caps,
            flat_cap_to_param,
            guard_info,
            maybe_drain_fn,
            maybe_drain_caps,
            maybe_xs_ty,
            outer_fn_refs,
            outer_aliases,
            cap_expr_locals,
            chain_ord,
            stage_ord,
            sub_ord,
            depth,
        );
        if (extra_stmts.items.len == 0) return res;
        // `pos == .scope` allows wrapping in a block.
        std.debug.assert(pos == .scope);
        return try self.wrapBlockIfNeeded(&extra_stmts, res);
    }

    fn rewriteExprInto(
        self: *Context,
        enclosing_fn: Ast.FnId,
        expr_id: Ast.ExprId,
        pos: RewritePos,
        hoist_stmts: *std.ArrayList(Ast.StmtId),
        slot_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        flat_caps: []const Ast.LocalId,
        flat_cap_to_param: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        guard_info: ?GuardInfo,
        maybe_drain_fn: ?Ast.FnId,
        maybe_drain_caps: ?[]const Ast.LocalId,
        maybe_xs_ty: ?Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: *u32,
        depth: u32,
    ) Allocator.Error!Ast.ExprId {
        const expr = self.program.getExpr(expr_id);
        switch (expr.data) {
            .local,
            .unit,
            .@"unreachable",
            .int_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .dec_lit,
            .str_lit,
            .bytes_lit,
            .uninitialized,
            .uninitialized_payload,
            => return expr_id,
            .crash, .checked_error, .comptime_exhaustiveness_failed => {
                if (guard_info) |gi| {
                    try hoist_stmts.append(self.allocator, try self.emitColdDrainStmt(gi));
                }
                return expr_id;
            },
            .literal_rejected => |lr| {
                const new_msg = try self.rewriteExprInto(enclosing_fn, lr.msg, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                if (new_msg != lr.msg) {
                    self.program.setExprData(expr_id, .{ .literal_rejected = .{ .msg = new_msg, .site = lr.site } });
                }
                if (guard_info) |gi| {
                    try hoist_stmts.append(self.allocator, try self.emitColdDrainStmt(gi));
                }
                return expr_id;
            },
            .block => |b| {
                var new_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer new_stmts.deinit(self.allocator);
                try self.rewriteStmtSpan(enclosing_fn, b.statements, &new_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const new_final = try self.rewriteExprInto(enclosing_fn, b.final_expr, .final, &new_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                if (pos == .final) {
                    try hoist_stmts.appendSlice(self.allocator, new_stmts.items);
                    return new_final;
                }
                self.program.setExprData(expr_id, .{ .block = .{
                    .statements = try self.program.addStmtSpan(new_stmts.items),
                    .final_expr = new_final,
                } });
                return expr_id;
            },
            .if_ => |cond| {
                const br_span = self.program.ifBranchSpan(cond.branches);
                var new_branches = try self.allocator.alloc(Ast.IfBranch, cond.branches.len);
                defer self.allocator.free(new_branches);
                for (0..cond.branches.len) |bi| {
                    const br = GuardedList.at(br_span, bi);
                    const new_cond = if (bi == 0)
                        try self.rewriteExprInto(enclosing_fn, br.cond, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth)
                    else
                        try self.rewriteCloneBody(enclosing_fn, br.cond, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    const new_then = try self.rewriteCloneBody(enclosing_fn, br.body, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    new_branches[bi] = .{ .cond = new_cond, .body = new_then };
                }
                const new_else = try self.rewriteCloneBody(enclosing_fn, cond.final_else, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(new_branches),
                    .final_else = new_else,
                } });
                return expr_id;
            },
            .match_ => |m| {
                const new_scrut = try self.rewriteExprInto(enclosing_fn, m.scrutinee, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const branches_span = self.program.branchSpan(m.branches);
                var new_branches = try self.allocator.alloc(Ast.Branch, m.branches.len);
                defer self.allocator.free(new_branches);
                for (0..m.branches.len) |bi| {
                    const br = GuardedList.at(branches_span, bi);
                    var bstmts: std.ArrayList(Ast.StmtId) = .empty;
                    defer bstmts.deinit(self.allocator);
                    try self.rewriteStmtSpan(enclosing_fn, br.bindings, &bstmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    var new_guard = br.guard;
                    if (br.guard.get()) |g| {
                        const ng = try self.rewriteExprInto(enclosing_fn, g, .operand, &bstmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                        new_guard = .some(ng);
                    }
                    const new_body = try self.rewriteCloneBody(enclosing_fn, br.body, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    new_branches[bi] = .{
                        .pat = br.pat,
                        .bindings = try self.program.addStmtSpan(bstmts.items),
                        .guard = new_guard,
                        .body = new_body,
                    };
                }
                self.program.setExprData(expr_id, .{ .match_ = .{
                    .scrutinee = new_scrut,
                    .branches = try self.program.addBranchSpan(new_branches),
                    .comptime_site = m.comptime_site,
                } });
                return expr_id;
            },
            .call_value => |cv| {
                // Rewrite arguments first.
                const new_args = try self.rewriteExprSpan(enclosing_fn, cv.args, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(new_args);

                // Resolve capture-bound `fn_ref` callee -> direct `call_proc`!
                const empty_aliases = collections.DenseMap(Ast.LocalId, Ast.LocalId).init(self.allocator);
                if (self.resolveFnRef(cv.callee, slot_fn_refs, &empty_aliases)) |resolved| {
                    const target_clone = try self.buildClonedCallback(
                        enclosing_fn,
                        resolved.fn_id,
                        resolved.captures,
                        flat_caps,
                        maybe_drain_fn,
                        maybe_drain_caps,
                        maybe_xs_ty,
                        outer_fn_refs,
                        outer_aliases,
                        cap_expr_locals,
                        chain_ord,
                        stage_ord,
                        sub_ord,
                        depth + 1,
                    );
                    var all_args: std.ArrayList(Ast.ExprId) = .empty;
                    defer all_args.deinit(self.allocator);
                    try all_args.appendSlice(self.allocator, new_args);
                    for (flat_caps) |cloc| {
                        try all_args.append(self.allocator, try self.addLocalExpr(flat_cap_to_param.get(cloc).?));
                    }
                    if (guard_info) |gi| {
                        try all_args.append(self.allocator, try self.addLocalExpr(gi.xs_param));
                        try all_args.append(self.allocator, try self.addLocalExpr(gi.next_idx_param));
                    }
                    self.program.setExprData(expr_id, .{ .call_proc = .{
                        .callee = .{ .lifted = target_clone },
                        .args = try self.program.addExprSpan(all_args.items),
                        .captures = .empty(),
                    } });
                    return expr_id;
                }
                unreachable; // analyzeCallback guaranteed all call_values resolve
            },
            .call_proc => |cp| {
                const new_args = try self.rewriteExprSpan(enclosing_fn, cp.args, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(new_args);
                const callee = Ast.localDirectCallee(cp).?;
                if (guard_info) |gi| {
                    if (cp.captures.len == 0) {
                        // Check if capture-free callee itself may trap; if so, clone callee with guard!
                        var vis = collections.DenseMap(Ast.FnId, void).init(self.allocator);
                        defer vis.deinit();
                        var empty_refs = collections.DenseMap(Ast.LocalId, ResolvedFnRef).init(self.allocator);
                        defer empty_refs.deinit();
                        var empty_aliases = collections.DenseMap(Ast.LocalId, Ast.LocalId).init(self.allocator);
                        defer empty_aliases.deinit();
                        var budget: u32 = 0;
                        const tc = try self.analyzeCallback(callee, cp.captures, &empty_refs, &empty_aliases, &vis, depth + 1, &budget);
                        if (tc == .may_trap_guardable) {
                            const target_clone = try self.buildClonedCallback(
                                enclosing_fn,
                                callee,
                                cp.captures,
                                flat_caps,
                                maybe_drain_fn,
                                maybe_drain_caps,
                                maybe_xs_ty,
                                outer_fn_refs,
                                outer_aliases,
                                cap_expr_locals,
                                chain_ord,
                                stage_ord,
                                sub_ord,
                                depth + 1,
                            );
                            var all_args: std.ArrayList(Ast.ExprId) = .empty;
                            defer all_args.deinit(self.allocator);
                            try all_args.appendSlice(self.allocator, new_args);
                            for (flat_caps) |cloc| {
                                try all_args.append(self.allocator, try self.addLocalExpr(flat_cap_to_param.get(cloc).?));
                            }
                            try all_args.append(self.allocator, try self.addLocalExpr(gi.xs_param));
                            try all_args.append(self.allocator, try self.addLocalExpr(gi.next_idx_param));
                            self.program.setExprData(expr_id, .{ .call_proc = .{
                                .callee = .{ .lifted = target_clone },
                                .args = try self.program.addExprSpan(all_args.items),
                                .captures = .empty(),
                                .is_cold = cp.is_cold,
                            } });
                            return expr_id;
                        }
                    }
                }
                const new_caps = try self.rewriteCaptureSpan(enclosing_fn, cp.captures, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(new_caps);
                self.program.setExprData(expr_id, .{ .call_proc = .{
                    .callee = cp.callee,
                    .args = try self.program.addExprSpan(new_args),
                    .captures = try self.program.addCaptureOperandSpan(new_caps),
                    .is_cold = cp.is_cold,
                    .demand_shaped = cp.demand_shaped,
                } });
                return expr_id;
            },
            .low_level => |ll| {
                const new_args = try self.rewriteExprSpan(enclosing_fn, ll.args, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(new_args);

                if (guard_info) |gi| {
                    if (!self.isLowLevelPureTotal(ll.op, ll.args, expr.ty, null)) {
                        return try self.emitGuardedLowLevel(expr_id, pos, expr.ty, ll.op, new_args, hoist_stmts, gi);
                    }
                }
                self.program.setExprData(expr_id, .{ .low_level = .{
                    .op = ll.op,
                    .args = try self.program.addExprSpan(new_args),
                } });
                return expr_id;
            },
            .field_access => |fa| {
                const nr = try self.rewriteExprInto(enclosing_fn, fa.receiver, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .field_access = .{ .receiver = nr, .segments = fa.segments } });
                return expr_id;
            },
            .tuple_access => |ta| {
                const nt = try self.rewriteExprInto(enclosing_fn, ta.tuple, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .tuple_access = .{ .tuple = nt, .elem_index = ta.elem_index } });
                return expr_id;
            },
            .nominal => |v| {
                const nv = try self.rewriteExprInto(enclosing_fn, v, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .nominal = nv });
                return expr_id;
            },
            .typed_boundary => |tb| {
                const nv = try self.rewriteExprInto(enclosing_fn, tb.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .typed_boundary = .{ .value = nv } });
                return expr_id;
            },
            .row_widen => |rw| {
                const nv = try self.rewriteExprInto(enclosing_fn, rw.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .row_widen = .{ .value = nv } });
                return expr_id;
            },
            .return_ => |r| {
                const nv = try self.rewriteExprInto(enclosing_fn, r.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .return_ = .{ .value = nv, .target = r.target } });
                return expr_id;
            },
            .list => |items| {
                const ni = try self.rewriteExprSpan(enclosing_fn, items, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(ni);
                self.program.setExprData(expr_id, .{ .list = try self.program.addExprSpan(ni) });
                return expr_id;
            },
            .tuple => |items| {
                const ni = try self.rewriteExprSpan(enclosing_fn, items, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(ni);
                self.program.setExprData(expr_id, .{ .tuple = try self.program.addExprSpan(ni) });
                return expr_id;
            },
            .tag => |tag| {
                const ni = try self.rewriteExprSpan(enclosing_fn, tag.payloads, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(ni);
                self.program.setExprData(expr_id, .{ .tag = .{ .name = tag.name, .payloads = try self.program.addExprSpan(ni) } });
                return expr_id;
            },
            .record => |fields| {
                const span = self.program.fieldExprSpan(fields);
                var nf = try self.allocator.alloc(Ast.FieldExpr, fields.len);
                defer self.allocator.free(nf);
                for (0..fields.len) |i| {
                    const fe = GuardedList.at(span, i);
                    nf[i] = .{ .name = fe.name, .value = try self.rewriteExprInto(enclosing_fn, fe.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth) };
                }
                self.program.setExprData(expr_id, .{ .record = try self.program.addFieldExprSpan(nf) });
                return expr_id;
            },
            .record_update => |upd| {
                const nb = try self.rewriteExprInto(enclosing_fn, upd.base, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const span = self.program.fieldExprSpan(upd.fields);
                var nf = try self.allocator.alloc(Ast.FieldExpr, upd.fields.len);
                defer self.allocator.free(nf);
                for (0..upd.fields.len) |i| {
                    const fe = GuardedList.at(span, i);
                    nf[i] = .{ .name = fe.name, .value = try self.rewriteExprInto(enclosing_fn, fe.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth) };
                }
                self.program.setExprData(expr_id, .{ .record_update = .{ .base = nb, .fields = try self.program.addFieldExprSpan(nf) } });
                return expr_id;
            },
            .structural_eq => |eq| {
                const nl = try self.rewriteExprInto(enclosing_fn, eq.lhs, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const nr = try self.rewriteExprInto(enclosing_fn, eq.rhs, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .structural_eq = .{ .lhs = nl, .rhs = nr, .negated = eq.negated } });
                return expr_id;
            },
            .structural_hash => |h| {
                const nv = try self.rewriteExprInto(enclosing_fn, h.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const nh = try self.rewriteExprInto(enclosing_fn, h.hasher, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .structural_hash = .{ .value = nv, .hasher = nh } });
                return expr_id;
            },
            .if_initialized_payload => |ip| {
                const nc = try self.rewriteExprInto(enclosing_fn, ip.cond, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const ni = try self.rewriteCloneBody(enclosing_fn, ip.initialized, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const nu = try self.rewriteCloneBody(enclosing_fn, ip.uninitialized, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .if_initialized_payload = .{
                    .cond = nc,
                    .cond_mask = ip.cond_mask,
                    .payload = ip.payload,
                    .uninitialized_is_cold = ip.uninitialized_is_cold,
                    .initialized = ni,
                    .uninitialized = nu,
                } });
                return expr_id;
            },
            .try_sequence => |ts| {
                const nt = try self.rewriteExprInto(enclosing_fn, ts.try_expr, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const nb = try self.rewriteCloneBody(enclosing_fn, ts.ok_body, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .try_sequence = .{
                    .try_expr = nt,
                    .ok_local = ts.ok_local,
                    .err_is_cold = ts.err_is_cold,
                    .err_target = ts.err_target,
                    .ok_body = nb,
                } });
                return expr_id;
            },
            .try_record_sequence => |ts| {
                const nt = try self.rewriteExprInto(enclosing_fn, ts.try_expr, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const nb = try self.rewriteCloneBody(enclosing_fn, ts.ok_body, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .try_record_sequence = .{
                    .try_expr = nt,
                    .value_local = ts.value_local,
                    .value_field = ts.value_field,
                    .rest_local = ts.rest_local,
                    .rest_field = ts.rest_field,
                    .err_is_cold = ts.err_is_cold,
                    .err_target = ts.err_target,
                    .ok_body = nb,
                } });
                return expr_id;
            },
            .let_ => |l| {
                const new_val = try self.rewriteExprInto(enclosing_fn, l.value, .operand, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                const new_rest = try self.rewriteCloneBody(enclosing_fn, l.rest, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                self.program.setExprData(expr_id, .{ .let_ = .{
                    .bind = l.bind,
                    .value = new_val,
                    .rest = new_rest,
                    .comptime_site = l.comptime_site,
                } });
                return expr_id;
            },
            .fn_ref => |fr| {
                if (fr.captures.len == 0) return expr_id;
                const new_caps = try self.rewriteCaptureSpan(enclosing_fn, fr.captures, hoist_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                defer self.allocator.free(new_caps);
                self.program.setExprData(expr_id, .{ .fn_ref = .{
                    .fn_id = fr.fn_id,
                    .captures = try self.program.addCaptureOperandSpan(new_caps),
                } });
                return expr_id;
            },
            .static_data_candidate => |sc| {
                switch (sc.value) {
                    .stored => return expr_id,
                    .runtime => |sub_e| {
                        const new_sub = try self.rewriteCloneBody(enclosing_fn, sub_e, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                        if (new_sub != sub_e) {
                            self.program.setExprData(expr_id, .{ .static_data_candidate = .{
                                .storage = sc.storage,
                                .static_data = sc.static_data,
                                .value = .{ .runtime = new_sub },
                            } });
                        }
                        return expr_id;
                    },
                }
            },
            .comptime_value => |cv| {
                std.debug.assert(guard_info == null);
                const new_init = try self.rewriteCloneBody(enclosing_fn, cv.initializer, .scope, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                if (new_init != cv.initializer) {
                    self.program.setExprData(expr_id, .{ .comptime_value = .{
                        .root = cv.root,
                        .initializer = new_init,
                    } });
                }
                return expr_id;
            },
            .dbg,
            .expect,
            .expect_err,
            .loop_,
            .continue_,
            .break_,
            .join_point,
            .jump,
            .lambda,
            .def_ref,
            .fn_def,
            => unreachable, // rejected by analyzeCallback for guardable callbacks
        }
    }

    fn rewriteStmtSpan(
        self: *Context,
        enclosing_fn: Ast.FnId,
        span: Ast.Span(Ast.StmtId),
        out_stmts: *std.ArrayList(Ast.StmtId),
        slot_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        flat_caps: []const Ast.LocalId,
        flat_cap_to_param: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        guard_info: ?GuardInfo,
        maybe_drain_fn: ?Ast.FnId,
        maybe_drain_caps: ?[]const Ast.LocalId,
        maybe_xs_ty: ?Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: *u32,
        depth: u32,
    ) Allocator.Error!void {
        const stmts = self.program.stmtSpan(span);
        for (0..span.len) |si| {
            const sid = GuardedList.at(stmts, si);
            switch (self.program.getStmt(sid)) {
                .let_ => |l| {
                    const new_val = try self.rewriteExprInto(enclosing_fn, l.value, .operand, out_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    if (new_val != l.value) {
                        try out_stmts.append(self.allocator, try self.program.addStmt(.{ .let_ = .{
                            .pat = l.pat,
                            .value = new_val,
                            .recursive = l.recursive,
                            .comptime_site = l.comptime_site,
                        } }));
                    } else {
                        try out_stmts.append(self.allocator, sid);
                    }
                },
                .expr => |e| {
                    const new_e = try self.rewriteExprInto(enclosing_fn, e, .operand, out_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    try out_stmts.append(self.allocator, if (new_e != e) try self.program.addStmt(.{ .expr = new_e }) else sid);
                },
                .return_ => |r| {
                    const new_v = try self.rewriteExprInto(enclosing_fn, r.value, .operand, out_stmts, slot_fn_refs, flat_caps, flat_cap_to_param, guard_info, maybe_drain_fn, maybe_drain_caps, maybe_xs_ty, outer_fn_refs, outer_aliases, cap_expr_locals, chain_ord, stage_ord, sub_ord, depth);
                    try out_stmts.append(self.allocator, if (new_v != r.value) try self.program.addStmt(.{ .return_ = .{ .value = new_v, .target = r.target } }) else sid);
                },
                .crash, .checked_error => {
                    if (guard_info) |gi| {
                        try out_stmts.append(self.allocator, try self.emitColdDrainStmt(gi));
                    }
                    try out_stmts.append(self.allocator, sid);
                },
                .uninitialized => try out_stmts.append(self.allocator, sid),
                .dbg, .expect => unreachable, // rejected by analyzeCallback
            }
        }
    }

    fn rewriteCaptureSpan(
        self: *Context,
        enclosing_fn: Ast.FnId,
        span: Ast.Span(Ast.CaptureOperand),
        hoist_stmts: *std.ArrayList(Ast.StmtId),
        slot_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        flat_caps: []const Ast.LocalId,
        flat_cap_to_param: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        guard_info: ?GuardInfo,
        maybe_drain_fn: ?Ast.FnId,
        maybe_drain_caps: ?[]const Ast.LocalId,
        maybe_xs_ty: ?Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: *u32,
        depth: u32,
    ) Allocator.Error![]Ast.CaptureOperand {
        const items = self.program.captureOperandSpan(span);
        const out = try self.allocator.alloc(Ast.CaptureOperand, span.len);
        errdefer self.allocator.free(out);
        for (0..span.len) |i| {
            const op = GuardedList.at(items, i);
            out[i] = .{
                .id = op.id,
                .value = try self.rewriteExprInto(
                    enclosing_fn,
                    op.value,
                    .operand,
                    hoist_stmts,
                    slot_fn_refs,
                    flat_caps,
                    flat_cap_to_param,
                    guard_info,
                    maybe_drain_fn,
                    maybe_drain_caps,
                    maybe_xs_ty,
                    outer_fn_refs,
                    outer_aliases,
                    cap_expr_locals,
                    chain_ord,
                    stage_ord,
                    sub_ord,
                    depth,
                ),
            };
        }
        return out;
    }

    fn rewriteExprSpan(
        self: *Context,
        enclosing_fn: Ast.FnId,
        span: Ast.Span(Ast.ExprId),
        hoist_stmts: *std.ArrayList(Ast.StmtId),
        slot_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        flat_caps: []const Ast.LocalId,
        flat_cap_to_param: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        guard_info: ?GuardInfo,
        maybe_drain_fn: ?Ast.FnId,
        maybe_drain_caps: ?[]const Ast.LocalId,
        maybe_xs_ty: ?Type.TypeId,
        outer_fn_refs: *const collections.DenseMap(Ast.LocalId, ResolvedFnRef),
        outer_aliases: *const collections.DenseMap(Ast.LocalId, Ast.LocalId),
        cap_expr_locals: *const collections.DenseMap(Ast.ExprId, Ast.LocalId),
        chain_ord: u32,
        stage_ord: u32,
        sub_ord: *u32,
        depth: u32,
    ) Allocator.Error![]Ast.ExprId {
        const items = self.program.exprSpan(span);
        const out = try self.allocator.alloc(Ast.ExprId, span.len);
        errdefer self.allocator.free(out);
        for (0..span.len) |i| {
            out[i] = try self.rewriteExprInto(
                enclosing_fn,
                GuardedList.at(items, i),
                .operand,
                hoist_stmts,
                slot_fn_refs,
                flat_caps,
                flat_cap_to_param,
                guard_info,
                maybe_drain_fn,
                maybe_drain_caps,
                maybe_xs_ty,
                outer_fn_refs,
                outer_aliases,
                cap_expr_locals,
                chain_ord,
                stage_ord,
                sub_ord,
                depth,
            );
        }
        return out;
    }

    fn ensureLocalOperand(
        self: *Context,
        expr_id: Ast.ExprId,
        hoist_stmts: *std.ArrayList(Ast.StmtId),
    ) Allocator.Error!Ast.LocalId {
        if (self.program.getExpr(expr_id).data == .local) {
            return self.program.getExpr(expr_id).data.local;
        }
        const loc = try self.freshLocal(self.program.getExpr(expr_id).ty);
        try hoist_stmts.append(self.allocator, try self.addLetLocal(loc, expr_id));
        return loc;
    }

    /// Rewrite one guardable trapping `low_level` into:
    ///   `if <trap_cond> { _ = cold_drain(...); <original_op> } else { <non_trapping_op> }`
    /// When `pos == .operand`, binds the `if_` immediately in `hoist_stmts` so sibling
    /// operands do not interleave their overflow predicates ahead of this `if_`.
    fn emitGuardedLowLevel(
        self: *Context,
        orig_expr_id: Ast.ExprId,
        pos: RewritePos,
        res_ty: Type.TypeId,
        op: base.LowLevel,
        args: []const Ast.ExprId,
        hoist_stmts: *std.ArrayList(Ast.StmtId),
        gi: GuardInfo,
    ) Allocator.Error!Ast.ExprId {
        if (op == .crash) {
            try hoist_stmts.append(self.allocator, try self.emitColdDrainStmt(gi));
            self.program.setExprData(orig_expr_id, .{ .low_level = .{
                .op = op,
                .args = try self.program.addExprSpan(args),
            } });
            return orig_expr_id;
        }

        // Bind operands to locals so we can use them in predicate, cold trap, and fast path
        // without sharing non-leaf expressions.
        if (args.len == 2) {
            const a_loc = try self.ensureLocalOperand(args[0], hoist_stmts);
            const b_loc = try self.ensureLocalOperand(args[1], hoist_stmts);
            const int_ty = self.program.getLocal(a_loc).ty;
            const prim = primitiveOfType(self.program, int_ty).?;

            const OvPair = struct { ov_op: base.LowLevel, wrap_op: base.LowLevel };
            const maybe_ov: ?OvPair = if (op == .num_plus or op == .num_int_add_crash_on_overflow)
                .{ .ov_op = .num_int_add_overflows, .wrap_op = .num_int_add_wrap }
            else if (op == .num_minus or op == .num_int_sub_crash_on_overflow)
                .{ .ov_op = .num_int_sub_overflows, .wrap_op = .num_int_sub_wrap }
            else if (op == .num_times or op == .num_int_mul_crash_on_overflow)
                .{ .ov_op = .num_int_mul_overflows, .wrap_op = .num_int_mul_wrap }
            else
                null;

            if (maybe_ov) |ov| {
                const ov_pred = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = ov.ov_op,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
                } } });
                const ov_loc = try self.freshLocal(self.prim_bool_ty);
                try hoist_stmts.append(self.allocator, try self.addLetLocal(ov_loc, ov_pred));

                const drain_stmt = try self.emitColdDrainStmt(gi);
                const crash_op = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
                    .op = op,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
                } } });
                const true_block = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{drain_stmt}),
                    .final_expr = crash_op,
                } } });
                const fast_op = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
                    .op = ov.wrap_op,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
                } } });

                self.program.setExprData(orig_expr_id, .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(ov_loc),
                        .body = true_block,
                    }}),
                    .final_else = fast_op,
                } });
                if (pos == .operand) {
                    const res_loc = try self.freshLocal(res_ty);
                    try hoist_stmts.append(self.allocator, try self.addLetLocal(res_loc, orig_expr_id));
                    return try self.addLocalExpr(res_loc);
                }
                return orig_expr_id;
            }

            // Division / remainder / modulo by zero (and signed MIN / -1 for div).
            const is_div = (op == .num_div_by or op == .num_div_by_checked or op == .num_div_trunc_by or op == .num_div_trunc_by_checked);
            const zero_e = try self.addIntLit(0, int_ty);
            const zero_loc = try self.freshLocal(int_ty);
            try hoist_stmts.append(self.allocator, try self.addLetLocal(zero_loc, zero_e));

            const eq_zero = try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                .op = .num_is_eq,
                .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(b_loc), try self.addLocalExpr(zero_loc) }),
            } } });
            const eq_zero_loc = try self.freshLocal(self.prim_bool_ty);
            try hoist_stmts.append(self.allocator, try self.addLetLocal(eq_zero_loc, eq_zero));

            const drain_stmt1 = try self.emitColdDrainStmt(gi);
            const crash_op1 = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
                .op = op,
                .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
            } } });
            const zero_trap_block = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .block = .{
                .statements = try self.program.addStmtSpan(&.{drain_stmt1}),
                .final_expr = crash_op1,
            } } });

            const fast_div_op = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
                .op = op,
                .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
            } } });

            var non_zero_branch = fast_div_op;
            if (is_div and isSignedIntPrimitive(prim)) {
                const min_val = signedIntMinValue(prim).?;
                const min_loc = try self.freshLocal(int_ty);
                const neg1_loc = try self.freshLocal(int_ty);
                const is_min_loc = try self.freshLocal(self.prim_bool_ty);
                const is_neg1_loc = try self.freshLocal(self.prim_bool_ty);
                var nz_stmts: std.ArrayList(Ast.StmtId) = .empty;
                defer nz_stmts.deinit(self.allocator);
                try nz_stmts.append(self.allocator, try self.addLetLocal(min_loc, try self.addSignedIntLit(min_val, int_ty)));
                try nz_stmts.append(self.allocator, try self.addLetLocal(neg1_loc, try self.addSignedIntLit(signedIntNegOneValue(), int_ty)));
                try nz_stmts.append(self.allocator, try self.addLetLocal(is_min_loc, try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = .num_is_eq,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(min_loc) }),
                } } })));
                try nz_stmts.append(self.allocator, try self.addLetLocal(is_neg1_loc, try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
                    .op = .num_is_eq,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(b_loc), try self.addLocalExpr(neg1_loc) }),
                } } })));

                const drain_stmt2 = try self.emitColdDrainStmt(gi);
                const crash_op2 = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
                    .op = op,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
                } } });
                const ov_trap_block = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .block = .{
                    .statements = try self.program.addStmtSpan(&.{drain_stmt2}),
                    .final_expr = crash_op2,
                } } });
                const fast_div_op2 = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
                    .op = op,
                    .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(b_loc) }),
                } } });
                const inner_if = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(is_neg1_loc),
                        .body = ov_trap_block,
                    }}),
                    .final_else = fast_div_op2,
                } } });
                const outer_if = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .if_ = .{
                    .branches = try self.program.addIfBranchSpan(&.{.{
                        .cond = try self.addLocalExpr(is_min_loc),
                        .body = inner_if,
                    }}),
                    .final_else = fast_div_op,
                } } });
                non_zero_branch = try self.wrapBlockIfNeeded(&nz_stmts, outer_if);
            }

            self.program.setExprData(orig_expr_id, .{ .if_ = .{
                .branches = try self.program.addIfBranchSpan(&.{.{
                    .cond = try self.addLocalExpr(eq_zero_loc),
                    .body = zero_trap_block,
                }}),
                .final_else = non_zero_branch,
            } });
            if (pos == .operand) {
                const res_loc = try self.freshLocal(res_ty);
                try hoist_stmts.append(self.allocator, try self.addLetLocal(res_loc, orig_expr_id));
                return try self.addLocalExpr(res_loc);
            }
            return orig_expr_id;
        }

        // Unary signed `num_negate` / `num_abs`: traps iff `a == MIN`.
        std.debug.assert(args.len == 1);
        const a_loc = try self.ensureLocalOperand(args[0], hoist_stmts);
        const int_ty = self.program.getLocal(a_loc).ty;
        const prim = primitiveOfType(self.program, int_ty).?;
        const min_val = signedIntMinValue(prim).?;
        const min_loc = try self.freshLocal(int_ty);
        try hoist_stmts.append(self.allocator, try self.addLetLocal(min_loc, try self.addSignedIntLit(min_val, int_ty)));
        const is_min_loc = try self.freshLocal(self.prim_bool_ty);
        try hoist_stmts.append(self.allocator, try self.addLetLocal(is_min_loc, try self.program.addExpr(.{ .ty = self.prim_bool_ty, .data = .{ .low_level = .{
            .op = .num_is_eq,
            .args = try self.program.addExprSpan(&.{ try self.addLocalExpr(a_loc), try self.addLocalExpr(min_loc) }),
        } } })));

        const drain_stmt = try self.emitColdDrainStmt(gi);
        const crash_op = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
            .op = op,
            .args = try self.program.addExprSpan(&.{try self.addLocalExpr(a_loc)}),
        } } });
        const trap_block = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .block = .{
            .statements = try self.program.addStmtSpan(&.{drain_stmt}),
            .final_expr = crash_op,
        } } });
        const fast_op = try self.program.addExpr(.{ .ty = res_ty, .data = .{ .low_level = .{
            .op = op,
            .args = try self.program.addExprSpan(&.{try self.addLocalExpr(a_loc)}),
        } } });
        self.program.setExprData(orig_expr_id, .{ .if_ = .{
            .branches = try self.program.addIfBranchSpan(&.{.{
                .cond = try self.addLocalExpr(is_min_loc),
                .body = trap_block,
            }}),
            .final_else = fast_op,
        } });
        if (pos == .operand) {
            const res_loc = try self.freshLocal(res_ty);
            try hoist_stmts.append(self.allocator, try self.addLetLocal(res_loc, orig_expr_id));
            return try self.addLocalExpr(res_loc);
        }
        return orig_expr_id;
    }
};
