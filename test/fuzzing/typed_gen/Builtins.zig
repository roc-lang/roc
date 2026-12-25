//! Data-driven builtin call inventory grounded in `Builtin.roc`.
//!
//! Every builtin entry parses its signature straight from `Builtin.roc` at
//! comptime via `BuiltinSurface.parseSignature`, so parameter counts, types,
//! effectfulness, and `where`-clause presence can never drift from the actual
//! compiler builtins.

const std = @import("std");
const BuiltinSurface = @import("../BuiltinSurface.zig");
const FuzzReader = @import("../FuzzReader.zig");
const Types = @import("Types.zig");

pub const TypeId = Types.TypeId;
pub const TypeTable = Types.TypeTable;
pub const ExprContext = Types.ExprContext;
pub const ParsedSignature = BuiltinSurface.ParsedSignature;
pub const SigNode = BuiltinSurface.SigNode;

pub const BuiltinEntry = struct {
    sig: ParsedSignature,
    /// Bitmask of signature type variables that require `is_eq` + `to_hash`
    /// (e.g., `Dict` keys and `Set` elements).
    hash_eq_vars: u8 = 0,
    /// Bitmask of signature type variables that require `is_eq`.
    eq_vars: u8 = 0,
};

fn entry(comptime owner: []const u8, comptime name: []const u8, comptime hash_eq_vars: u8, comptime eq_vars: u8) BuiltinEntry {
    const sig = BuiltinSurface.parseSignature(owner, name);
    if (sig.has_where and hash_eq_vars == 0 and eq_vars == 0) {
        @compileError("Builtin.roc signature for " ++ owner ++ "." ++ name ++ " has a where clause; declare its constrained type variables in Builtins.zig");
    }
    return .{
        .sig = sig,
        .hash_eq_vars = hash_eq_vars,
        .eq_vars = eq_vars,
    };
}

pub const has_json_to_str = BuiltinSurface.has("Json", "to_str");
pub const has_json_parse = BuiltinSurface.has("Json", "parse");
pub const has_dict_get = BuiltinSurface.has("Dict", "get");
pub const has_str_inspect = BuiltinSurface.has("Str", "inspect");
pub const has_list_set = BuiltinSurface.has("List", "set");
pub const has_list_update = BuiltinSurface.has("List", "update");
pub const has_list_sublist = BuiltinSurface.has("List", "sublist");

comptime {
    BuiltinSurface.require("Str", "inspect");
    BuiltinSurface.require("Dict", "get");
    BuiltinSurface.require("Json", "to_str");
    BuiltinSurface.require("Json", "parse");
    // List.set/update return `Try(List(a), [OutOfBounds])` and List.sublist takes
    // `{ start : U64, len : U64 }`, so they are verified here and emitted directly
    // by `TypedCodeGenerator`.
    BuiltinSurface.require("List", "set");
    BuiltinSurface.require("List", "update");
    BuiltinSurface.require("List", "sublist");
}

/// Inventory of safe, non-diverging, comptime-verified builtin functions.
/// Functions that can allocate unboundedly from a `U64` (like `List.repeat`
/// or `Str.repeat`) or crash on overflow/div-by-zero are intentionally omitted.
pub const inventory = [_]BuiltinEntry{
    // Bool
    entry("Bool", "not", 0, 0),
    entry("Bool", "is_eq", 0, 0),

    // Str
    entry("Str", "is_empty", 0, 0),
    entry("Str", "concat", 0, 0),
    entry("Str", "contains", 0, 0),
    entry("Str", "trim", 0, 0),
    entry("Str", "trim_start", 0, 0),
    entry("Str", "trim_end", 0, 0),
    entry("Str", "starts_with", 0, 0),
    entry("Str", "ends_with", 0, 0),
    entry("Str", "count_utf8_bytes", 0, 0),
    entry("Str", "inspect", 0, 0),
    entry("Str", "split_on", 0, 0),
    entry("Str", "replace_first", 0, 0),
    entry("Str", "replace_each", 0, 0),
    entry("Str", "join_with", 0, 0),
    entry("Str", "drop_prefix", 0, 0),
    entry("Str", "drop_suffix", 0, 0),

    // U8
    entry("U8", "plus_wrap", 0, 0),
    entry("U8", "minus_wrap", 0, 0),
    entry("U8", "times_wrap", 0, 0),
    entry("U8", "plus_saturated", 0, 0),
    entry("U8", "minus_saturated", 0, 0),
    entry("U8", "max", 0, 0),
    entry("U8", "min", 0, 0),
    entry("U8", "is_zero", 0, 0),
    entry("U8", "is_eq", 0, 0),
    entry("U8", "is_gt", 0, 0),
    entry("U8", "is_lt", 0, 0),
    entry("U8", "to_str", 0, 0),
    entry("U8", "to_u64", 0, 0),
    entry("U8", "to_i64", 0, 0),
    entry("U8", "to_dec", 0, 0),

    // I8
    entry("I8", "plus_wrap", 0, 0),
    entry("I8", "minus_wrap", 0, 0),
    entry("I8", "times_wrap", 0, 0),
    entry("I8", "plus_saturated", 0, 0),
    entry("I8", "minus_saturated", 0, 0),
    entry("I8", "max", 0, 0),
    entry("I8", "min", 0, 0),
    entry("I8", "is_zero", 0, 0),
    entry("I8", "is_eq", 0, 0),
    entry("I8", "is_gt", 0, 0),
    entry("I8", "is_lt", 0, 0),
    entry("I8", "to_str", 0, 0),
    entry("I8", "to_i64", 0, 0),
    entry("I8", "to_dec", 0, 0),

    // U16
    entry("U16", "plus_wrap", 0, 0),
    entry("U16", "minus_wrap", 0, 0),
    entry("U16", "times_wrap", 0, 0),
    entry("U16", "plus_saturated", 0, 0),
    entry("U16", "minus_saturated", 0, 0),
    entry("U16", "max", 0, 0),
    entry("U16", "min", 0, 0),
    entry("U16", "is_zero", 0, 0),
    entry("U16", "is_eq", 0, 0),
    entry("U16", "is_gt", 0, 0),
    entry("U16", "is_lt", 0, 0),
    entry("U16", "to_str", 0, 0),
    entry("U16", "to_u64", 0, 0),

    // I16
    entry("I16", "plus_wrap", 0, 0),
    entry("I16", "minus_wrap", 0, 0),
    entry("I16", "times_wrap", 0, 0),
    entry("I16", "plus_saturated", 0, 0),
    entry("I16", "minus_saturated", 0, 0),
    entry("I16", "max", 0, 0),
    entry("I16", "min", 0, 0),
    entry("I16", "is_zero", 0, 0),
    entry("I16", "is_eq", 0, 0),
    entry("I16", "is_gt", 0, 0),
    entry("I16", "is_lt", 0, 0),
    entry("I16", "to_str", 0, 0),
    entry("I16", "to_i64", 0, 0),

    // U32
    entry("U32", "plus_wrap", 0, 0),
    entry("U32", "minus_wrap", 0, 0),
    entry("U32", "times_wrap", 0, 0),
    entry("U32", "plus_saturated", 0, 0),
    entry("U32", "minus_saturated", 0, 0),
    entry("U32", "max", 0, 0),
    entry("U32", "min", 0, 0),
    entry("U32", "is_zero", 0, 0),
    entry("U32", "is_eq", 0, 0),
    entry("U32", "is_gt", 0, 0),
    entry("U32", "is_lt", 0, 0),
    entry("U32", "to_str", 0, 0),
    entry("U32", "to_u64", 0, 0),

    // I32
    entry("I32", "plus_wrap", 0, 0),
    entry("I32", "minus_wrap", 0, 0),
    entry("I32", "times_wrap", 0, 0),
    entry("I32", "plus_saturated", 0, 0),
    entry("I32", "minus_saturated", 0, 0),
    entry("I32", "max", 0, 0),
    entry("I32", "min", 0, 0),
    entry("I32", "is_zero", 0, 0),
    entry("I32", "is_eq", 0, 0),
    entry("I32", "is_gt", 0, 0),
    entry("I32", "is_lt", 0, 0),
    entry("I32", "to_str", 0, 0),
    entry("I32", "to_i64", 0, 0),

    // U64
    entry("U64", "plus_wrap", 0, 0),
    entry("U64", "minus_wrap", 0, 0),
    entry("U64", "times_wrap", 0, 0),
    entry("U64", "plus_saturated", 0, 0),
    entry("U64", "minus_saturated", 0, 0),
    entry("U64", "max", 0, 0),
    entry("U64", "min", 0, 0),
    entry("U64", "is_zero", 0, 0),
    entry("U64", "is_even", 0, 0),
    entry("U64", "is_odd", 0, 0),
    entry("U64", "is_eq", 0, 0),
    entry("U64", "is_gt", 0, 0),
    entry("U64", "is_gte", 0, 0),
    entry("U64", "is_lt", 0, 0),
    entry("U64", "is_lte", 0, 0),
    entry("U64", "to_str", 0, 0),
    entry("U64", "to_u8_wrap", 0, 0),
    entry("U64", "to_u16_wrap", 0, 0),
    entry("U64", "to_u32_wrap", 0, 0),
    entry("U64", "to_i32_wrap", 0, 0),
    entry("U64", "to_i64_wrap", 0, 0),

    // I64
    entry("I64", "plus_wrap", 0, 0),
    entry("I64", "minus_wrap", 0, 0),
    entry("I64", "times_wrap", 0, 0),
    entry("I64", "plus_saturated", 0, 0),
    entry("I64", "minus_saturated", 0, 0),
    entry("I64", "max", 0, 0),
    entry("I64", "min", 0, 0),
    entry("I64", "is_zero", 0, 0),
    entry("I64", "is_eq", 0, 0),
    entry("I64", "is_gt", 0, 0),
    entry("I64", "is_lt", 0, 0),
    entry("I64", "to_str", 0, 0),
    entry("I64", "to_i32_wrap", 0, 0),
    entry("I64", "to_u64_wrap", 0, 0),

    // U128
    entry("U128", "plus_wrap", 0, 0),
    entry("U128", "minus_wrap", 0, 0),
    entry("U128", "times_wrap", 0, 0),
    entry("U128", "plus_saturated", 0, 0),
    entry("U128", "minus_saturated", 0, 0),
    entry("U128", "max", 0, 0),
    entry("U128", "min", 0, 0),
    entry("U128", "is_zero", 0, 0),
    entry("U128", "is_eq", 0, 0),
    entry("U128", "is_gt", 0, 0),
    entry("U128", "is_lt", 0, 0),
    entry("U128", "to_str", 0, 0),

    // I128
    entry("I128", "plus_wrap", 0, 0),
    entry("I128", "minus_wrap", 0, 0),
    entry("I128", "times_wrap", 0, 0),
    entry("I128", "plus_saturated", 0, 0),
    entry("I128", "minus_saturated", 0, 0),
    entry("I128", "max", 0, 0),
    entry("I128", "min", 0, 0),
    entry("I128", "is_zero", 0, 0),
    entry("I128", "is_eq", 0, 0),
    entry("I128", "is_gt", 0, 0),
    entry("I128", "is_lt", 0, 0),
    entry("I128", "to_str", 0, 0),

    // Dec
    entry("Dec", "is_zero", 0, 0),
    entry("Dec", "is_eq", 0, 0),
    entry("Dec", "is_gt", 0, 0),
    entry("Dec", "is_gte", 0, 0),
    entry("Dec", "is_lt", 0, 0),
    entry("Dec", "is_lte", 0, 0),
    entry("Dec", "to_str", 0, 0),
    entry("Dec", "to_f64", 0, 0),

    // F32
    entry("F32", "is_zero", 0, 0),
    entry("F32", "is_negative", 0, 0),
    entry("F32", "is_positive", 0, 0),
    entry("F32", "is_gt", 0, 0),
    entry("F32", "is_gte", 0, 0),
    entry("F32", "is_lt", 0, 0),
    entry("F32", "is_lte", 0, 0),
    entry("F32", "negate", 0, 0),
    entry("F32", "abs", 0, 0),
    entry("F32", "to_str", 0, 0),
    entry("F32", "to_f64", 0, 0),

    // F64
    entry("F64", "is_zero", 0, 0),
    entry("F64", "is_negative", 0, 0),
    entry("F64", "is_positive", 0, 0),
    entry("F64", "is_gt", 0, 0),
    entry("F64", "is_gte", 0, 0),
    entry("F64", "is_lt", 0, 0),
    entry("F64", "is_lte", 0, 0),
    entry("F64", "negate", 0, 0),
    entry("F64", "abs", 0, 0),
    entry("F64", "to_str", 0, 0),

    // Box
    entry("Box", "box", 0, 0),
    entry("Box", "unbox", 0, 0),

    // List
    entry("List", "len", 0, 0),
    entry("List", "is_empty", 0, 0),
    entry("List", "concat", 0, 0),
    entry("List", "join", 0, 0),
    entry("List", "append", 0, 0),
    entry("List", "prepend", 0, 0),
    entry("List", "rev", 0, 0),
    entry("List", "intersperse", 0, 0),
    entry("List", "map", 0, 0),
    entry("List", "map_with_index", 0, 0),
    entry("List", "map2", 0, 0),
    entry("List", "join_map", 0, 0),
    entry("List", "keep_if", 0, 0),
    entry("List", "drop_if", 0, 0),
    entry("List", "count_if", 0, 0),
    entry("List", "fold", 0, 0),
    entry("List", "contains", 0, 1 << 0),
    entry("List", "take_first", 0, 0),
    entry("List", "take_last", 0, 0),
    entry("List", "drop_first", 0, 0),
    entry("List", "drop_last", 0, 0),

    // Try
    entry("Try", "is_ok", 0, 0),
    entry("Try", "is_err", 0, 0),
    entry("Try", "ok_or", 0, 0),
    entry("Try", "err_or", 0, 0),
    entry("Try", "map_ok", 0, 0),
    entry("Try", "map_ok!", 0, 0),
    entry("Try", "map_err", 0, 0),
    entry("Try", "map_err!", 0, 0),
    entry("Try", "map_both", 0, 0),
    entry("Try", "on_err", 0, 0),
    entry("Try", "catch", 0, 0),
    entry("Try", "collapse", 0, 0),

    // Dict (var 0 is key `k` on single/insert/remove/contains)
    entry("Dict", "empty", 0, 0),
    entry("Dict", "len", 0, 0),
    entry("Dict", "is_empty", 0, 0),
    entry("Dict", "clear", 0, 0),
    entry("Dict", "single", 1 << 0, 0),
    entry("Dict", "insert", 1 << 0, 0),
    entry("Dict", "remove", 1 << 0, 0),
    entry("Dict", "contains", 1 << 0, 0),
    entry("Dict", "keys", 0, 0),
    entry("Dict", "values", 0, 0),
    entry("Dict", "to_list", 0, 0),
    entry("Dict", "fold", 0, 0),
    entry("Dict", "keep_if", 1 << 0, 0),
    entry("Dict", "drop_if", 1 << 0, 0),

    // Set (var 0 is item `a` on single/insert/remove/contains/from_list/keep_if/drop_if/union/intersection/difference)
    entry("Set", "empty", 0, 0),
    entry("Set", "len", 0, 0),
    entry("Set", "is_empty", 0, 0),
    entry("Set", "clear", 0, 0),
    entry("Set", "single", 1 << 0, 0),
    entry("Set", "insert", 1 << 0, 0),
    entry("Set", "remove", 1 << 0, 0),
    entry("Set", "contains", 1 << 0, 0),
    entry("Set", "from_list", 1 << 0, 0),
    entry("Set", "keep_if", 1 << 0, 0),
    entry("Set", "drop_if", 1 << 0, 0),
    entry("Set", "to_list", 0, 0),
    entry("Set", "union", 1 << 0, 0),
    entry("Set", "intersection", 1 << 0, 0),
    entry("Set", "difference", 1 << 0, 0),
    entry("Set", "fold", 0, 0),
};

pub const MatchedCall = struct {
    owner: []const u8,
    name: []const u8,
    param_types: [BuiltinSurface.max_sig_params]TypeId,
    /// True when the corresponding parameter mentions a type variable not
    /// constrained by the return type (so emitting an unannotated polymorphic
    /// literal like `[]` or `Dict.empty()` could leave an unconstrained flex
    /// var unless ascribed).
    param_needs_typed_expr: [BuiltinSurface.max_sig_params]bool,
    param_len: u8,
    effectful: bool,
};

const SigSubst = [BuiltinSurface.max_sig_type_vars]?TypeId;

/// Pick a builtin from `inventory` whose return type unifies with `result_type`
/// and whose instantiated parameters are inhabited in `ctx`.
pub fn selectMatching(
    types: *TypeTable,
    result_type: TypeId,
    ctx: ExprContext,
    type_pool: []const TypeId,
    reader: *FuzzReader,
) std.mem.Allocator.Error!?MatchedCall {
    var specific_indices: [inventory.len]usize = undefined;
    var specific_count: usize = 0;
    var poly_indices: [inventory.len]usize = undefined;
    var poly_count: usize = 0;

    for (inventory, 0..) |item, idx| {
        if (item.sig.effectful and !ctx.effectful) continue;
        // `Try.ok_or` / `Try.err_or` infer their result type across an unconstrained
        // `Try` side; when `result_type` contains an optional record field and another
        // match/if branch emits `r3: _`, Roc can infer a narrower closed record on
        // the sibling branch and reject the `Try.*_or` branch with Type Mismatch.
        if (std.mem.eql(u8, item.sig.owner, "Try") and
            (std.mem.eql(u8, item.sig.name, "ok_or") or std.mem.eql(u8, item.sig.name, "err_or")) and
            types.containsOptionalField(result_type))
        {
            continue;
        }
        var subst: SigSubst = @splat(null);
        if (!matchSigNode(&item.sig, item.sig.result, types, result_type, &subst)) continue;
        if (!checkConstraints(types, item, subst)) continue;

        if (item.sig.nodes[item.sig.result] == .type_var) {
            poly_indices[poly_count] = idx;
            poly_count += 1;
        } else {
            specific_indices[specific_count] = idx;
            specific_count += 1;
        }
    }

    if (specific_count == 0 and poly_count == 0) return null;

    const chosen_idx = blk: {
        if (specific_count > 0 and (poly_count == 0 or reader.intRangeAtMost(u8, 0, 3) != 0)) {
            break :blk specific_indices[reader.intRangeLessThan(usize, 0, specific_count)];
        }
        break :blk poly_indices[reader.intRangeLessThan(usize, 0, poly_count)];
    };

    const chosen = inventory[chosen_idx];
    var subst: SigSubst = @splat(null);
    const matched = matchSigNode(&chosen.sig, chosen.sig.result, types, result_type, &subst);
    std.debug.assert(matched);

    const result_vars = sigNodeVars(&chosen.sig, chosen.sig.result);

    // Instantiate any signature type variable not determined by the return type.
    for (0..chosen.sig.type_var_count) |v| {
        if (subst[v] != null) continue;
        const bit: u8 = @as(u8, 1) << @intCast(v);
        const needs_hash_eq = (chosen.hash_eq_vars & bit) != 0;
        const needs_eq = (chosen.eq_vars & bit) != 0;
        subst[v] = pickConcreteVarType(types, type_pool, needs_hash_eq, needs_eq, reader);
    }

    var call: MatchedCall = .{
        .owner = chosen.sig.owner,
        .name = chosen.sig.name,
        .param_types = undefined,
        .param_needs_typed_expr = @splat(false),
        .param_len = chosen.sig.param_len,
        .effectful = chosen.sig.effectful,
    };

    for (0..chosen.sig.param_len) |i| {
        const param_node = chosen.sig.params[i];
        const param_type = try instantiateSigNode(&chosen.sig, param_node, types, subst);
        if (!types.isInhabited(param_type, ctx)) return null;
        // Avoid passing an effectful function expression inside a pure arg or
        // when the param itself is a non-lambda effectful function type unless
        // the builtin explicitly takes an effectful callback.
        call.param_types[i] = param_type;
        const param_vars = sigNodeVars(&chosen.sig, param_node);
        // Only ascribe non-function params whose type vars aren't fixed by the result.
        const is_func = chosen.sig.nodes[param_node] == .func;
        call.param_needs_typed_expr[i] = !is_func and ((param_vars & ~result_vars) != 0);
    }

    return call;
}

fn checkConstraints(types: *const TypeTable, item: BuiltinEntry, subst: SigSubst) bool {
    for (0..item.sig.type_var_count) |v| {
        const bound = subst[v] orelse continue;
        const bit: u8 = @as(u8, 1) << @intCast(v);
        if ((item.hash_eq_vars & bit) != 0 and !types.isHashableEq(bound)) return false;
        if ((item.eq_vars & bit) != 0 and !types.isEq(bound)) return false;
    }
    return true;
}

fn pickConcreteVarType(
    types: *const TypeTable,
    type_pool: []const TypeId,
    needs_hash_eq: bool,
    needs_eq: bool,
    reader: *FuzzReader,
) TypeId {
    const fallback = [_]TypeId{ types.u64_id, types.str_id, types.bool_id };
    var candidates: [64]TypeId = undefined;
    var count: usize = 0;

    for (type_pool) |typ| {
        if (count >= candidates.len) break;
        if (types.containsTypeVar(typ)) continue;
        if (types.containsEffectfulFunc(typ)) continue;
        if (types.containsOpenRow(typ)) continue;
        if (needs_hash_eq and !types.isHashableEq(typ)) continue;
        if (needs_eq and !types.isEq(typ)) continue;
        candidates[count] = typ;
        count += 1;
    }

    if (count == 0) {
        return fallback[reader.intRangeLessThan(usize, 0, fallback.len)];
    }
    return candidates[reader.intRangeLessThan(usize, 0, count)];
}

fn matchSigNode(
    sig: *const ParsedSignature,
    node_idx: u16,
    types: *const TypeTable,
    target: TypeId,
    subst: *SigSubst,
) bool {
    const node = sig.nodes[node_idx];
    if (node == .type_var) {
        const v = node.type_var;
        if (subst[v]) |existing| return existing == target;
        subst[v] = target;
        return true;
    }
    const term = types.get(target);
    return switch (node) {
        .bool => term == .bool,
        .str => term == .str,
        .u8 => term == .u8,
        .i8 => term == .i8,
        .u16 => term == .u16,
        .i16 => term == .i16,
        .u32 => term == .u32,
        .i32 => term == .i32,
        .u64 => term == .u64,
        .i64 => term == .i64,
        .u128 => term == .u128,
        .i128 => term == .i128,
        .f32 => term == .f32,
        .f64 => term == .f64,
        .dec => term == .dec,
        .empty_record => term == .empty_record,
        .list => |e| term == .list and matchSigNode(sig, e, types, term.list, subst),
        .box_type => |e| term == .box_type and matchSigNode(sig, e, types, term.box_type, subst),
        .set => |e| term == .set and matchSigNode(sig, e, types, term.set, subst),
        .try_type => |tr| term == .try_type and
            matchSigNode(sig, tr.ok, types, term.try_type.ok, subst) and
            matchSigNode(sig, tr.err, types, term.try_type.err, subst),
        .dict => |d| term == .dict and
            matchSigNode(sig, d.key, types, term.dict.key, subst) and
            matchSigNode(sig, d.value, types, term.dict.value, subst),
        .tuple => |tu| blk: {
            if (term != .tuple) break :blk false;
            const elems = types.typesOf(term.tuple);
            if (elems.len != tu.len) break :blk false;
            for (0..tu.len) |i| {
                if (!matchSigNode(sig, sig.extra[tu.start + i], types, elems[i], subst)) break :blk false;
            }
            break :blk true;
        },
        .func => |f| blk: {
            if (term != .func or term.func.effectful != f.effectful) break :blk false;
            const params = types.typesOf(term.func.params);
            if (params.len != f.param_len) break :blk false;
            for (0..f.param_len) |i| {
                if (!matchSigNode(sig, sig.extra[f.param_start + i], types, params[i], subst)) break :blk false;
            }
            break :blk matchSigNode(sig, f.result, types, term.func.result, subst);
        },
        .type_var => unreachable,
    };
}

fn instantiateSigNode(
    sig: *const ParsedSignature,
    node_idx: u16,
    types: *TypeTable,
    subst: SigSubst,
) std.mem.Allocator.Error!TypeId {
    return switch (sig.nodes[node_idx]) {
        .bool => types.bool_id,
        .str => types.str_id,
        .u8 => types.u8_id,
        .i8 => types.i8_id,
        .u16 => types.u16_id,
        .i16 => types.i16_id,
        .u32 => types.u32_id,
        .i32 => types.i32_id,
        .u64 => types.u64_id,
        .i64 => types.i64_id,
        .u128 => types.u128_id,
        .i128 => types.i128_id,
        .f32 => types.f32_id,
        .f64 => types.f64_id,
        .dec => types.dec_id,
        .empty_record => types.empty_record_id,
        .type_var => |v| subst[v].?,
        .list => |e| types.makeList(try instantiateSigNode(sig, e, types, subst)),
        .box_type => |e| types.makeBox(try instantiateSigNode(sig, e, types, subst)),
        .set => |e| types.makeSet(try instantiateSigNode(sig, e, types, subst)),
        .try_type => |tr| types.makeTry(
            try instantiateSigNode(sig, tr.ok, types, subst),
            try instantiateSigNode(sig, tr.err, types, subst),
        ),
        .dict => |d| types.makeDict(
            try instantiateSigNode(sig, d.key, types, subst),
            try instantiateSigNode(sig, d.value, types, subst),
        ),
        .tuple => |tu| blk: {
            var elems: [Types.max_tuple_elems]TypeId = undefined;
            for (0..tu.len) |i| {
                elems[i] = try instantiateSigNode(sig, sig.extra[tu.start + i], types, subst);
            }
            break :blk types.makeTuple(elems[0..tu.len]);
        },
        .func => |f| blk: {
            var params: [Types.max_func_params]TypeId = undefined;
            for (0..f.param_len) |i| {
                params[i] = try instantiateSigNode(sig, sig.extra[f.param_start + i], types, subst);
            }
            const res = try instantiateSigNode(sig, f.result, types, subst);
            break :blk types.makeFunc(params[0..f.param_len], res, f.effectful);
        },
    };
}

fn sigNodeVars(sig: *const ParsedSignature, node_idx: u16) u8 {
    return switch (sig.nodes[node_idx]) {
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => 0,
        .type_var => |v| @as(u8, 1) << @intCast(v),
        .list => |e| sigNodeVars(sig, e),
        .box_type => |e| sigNodeVars(sig, e),
        .set => |e| sigNodeVars(sig, e),
        .try_type => |tr| sigNodeVars(sig, tr.ok) | sigNodeVars(sig, tr.err),
        .dict => |d| sigNodeVars(sig, d.key) | sigNodeVars(sig, d.value),
        .tuple => |tu| blk: {
            var mask: u8 = 0;
            for (0..tu.len) |i| mask |= sigNodeVars(sig, sig.extra[tu.start + i]);
            break :blk mask;
        },
        .func => |f| blk: {
            var mask: u8 = sigNodeVars(sig, f.result);
            for (0..f.param_len) |i| mask |= sigNodeVars(sig, sig.extra[f.param_start + i]);
            break :blk mask;
        },
    };
}
