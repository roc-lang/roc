//! Builtin.roc low-level operation transform.
//!
//! The compiler-owned Builtin module declares primitive operations as annotations
//! in Roc source. This pass replaces those annotation-only definitions with CIR
//! lambdas that run the matching low-level operation before checking begins.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");

const CIR = @import("CIR.zig");
const ModuleEnv = @import("ModuleEnv.zig");

/// Returns whether this module is the compiler-owned Builtin module.
pub fn isBuiltinModule(env: *const ModuleEnv) bool {
    return env.module_role == .builtin;
}

/// Numeric builtin type names without the IEEE floats. These are the types
/// that register `is_eq` (float equality is only the explicit `is_float_eq`)
/// and the `to`/`until` bounded ranges (which need `minus_try`).
pub const non_float_numeric_type_names = [_][]const u8{ "U8", "I8", "U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128", "Dec" };

/// The IEEE float builtin type names.
pub const float_numeric_type_names = [_][]const u8{ "F32", "F64" };

/// Every numeric builtin type name.
pub const numeric_type_names = non_float_numeric_type_names ++ float_numeric_type_names;

/// Stable compiler-owned identity for each annotation-only Builtin intrinsic.
pub const IntrinsicId = enum(u8) {
    str_inspect,
    structural_eq,
    parse_tag_union,
    field_names_rename_fields,
    field_names_shortest_name,
    field_names_longest_name,
    field_names_iter,
    field_names_for_size,
    field_name,

    pub const RequestResultSource = union(enum(u8)) {
        declared_return,
        argument: u8,
    };

    /// Arity for intrinsics whose implementation is emitted at each checked
    /// call site, and as the body of the wrapper procedure a use of the
    /// intrinsic as a function value specializes. Null identifies wrappers
    /// lowered through another explicit checked protocol.
    pub fn callsiteArity(self: IntrinsicId) ?u8 {
        return switch (self) {
            .str_inspect, .structural_eq => null,
            .parse_tag_union, .field_names_rename_fields, .field_names_for_size => 2,
            .field_names_shortest_name,
            .field_names_longest_name,
            .field_names_iter,
            .field_name,
            => 1,
        };
    }

    pub const max_callsite_arity = 2;

    /// Explicit request-topology contract for compiler-owned intrinsic calls.
    pub fn requestResultSource(self: IntrinsicId) RequestResultSource {
        return if (self == .field_names_rename_fields) .{ .argument = 0 } else .declared_return;
    }
};

/// Producer-owned identity for an annotation-only compiler intrinsic.
pub fn intrinsicAnnotation(env: *const ModuleEnv, ident: base.Ident.Idx) ?IntrinsicId {
    if (ident.eql(env.idents.builtin_str_inspect)) return .str_inspect;

    const entries = [_]struct { name: []const u8, intrinsic: IntrinsicId }{
        .{ .name = "Builtin.StrUtf8Problem.is_eq", .intrinsic = .structural_eq },
        .{ .name = "Builtin.StrUtf16Problem.is_eq", .intrinsic = .structural_eq },
        .{ .name = "Builtin.StrUtf32Problem.is_eq", .intrinsic = .structural_eq },
        .{ .name = "Builtin.Encoding.ParseTagUnionSpec.parse", .intrinsic = .parse_tag_union },
        .{ .name = "Builtin.Encoding.FieldName.FieldNames.rename_fields", .intrinsic = .field_names_rename_fields },
        .{ .name = "Builtin.Encoding.FieldName.FieldNames.shortest_name", .intrinsic = .field_names_shortest_name },
        .{ .name = "Builtin.Encoding.FieldName.FieldNames.longest_name", .intrinsic = .field_names_longest_name },
        .{ .name = "Builtin.Encoding.FieldName.FieldNames.iter", .intrinsic = .field_names_iter },
        .{ .name = "Builtin.Encoding.FieldName.FieldNames.for_size", .intrinsic = .field_names_for_size },
        .{ .name = "Builtin.Encoding.FieldName.name", .intrinsic = .field_name },
    };
    for (entries) |entry| {
        if (env.common.findIdent(entry.name)) |intrinsic_ident| {
            if (ident.eql(intrinsic_ident)) return entry.intrinsic;
        }
    }
    return null;
}

/// A Builtin procedure that produces or adapts an `Iter` and whose steps a
/// `.boxy` `for` loop reproduces itself (design.md "Iterator `for`").
pub const IteratorProducer = enum(u8) {
    /// `Iter.iter`, which returns its iterator.
    iter_identity,
    list_iter,
    list_iter_rev,
    str_iter_utf8,
    /// `Range.iter`.
    range_iter,
    /// An integer type's `range_exclusive_to`, which `lower..<upper` calls.
    range_exclusive_to,
    /// An integer type's `range_inclusive_to`, which `lower..=upper` calls.
    range_inclusive_to,
    map,
    keep_if,
    drop_if,
    with_index,
    take_first,
    drop_first,
};

/// The integer types whose ranges step by one through `range_iter_standard`.
const range_producer_integer_names = [_][]const u8{ "U8", "I8", "U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128" };

const IteratorProducerName = struct { name: []const u8, producer: IteratorProducer };

/// Every Builtin definition that is an `IteratorProducer`, by its qualified
/// name in the Builtin module.
pub const iterator_producer_names = blk: {
    const fixed = [_]IteratorProducerName{
        .{ .name = "Builtin.Iter.iter", .producer = .iter_identity },
        .{ .name = "Builtin.List.iter", .producer = .list_iter },
        .{ .name = "Builtin.List.iter_rev", .producer = .list_iter_rev },
        .{ .name = "Builtin.Str.iter_utf8", .producer = .str_iter_utf8 },
        .{ .name = "Builtin.Num.Range.iter", .producer = .range_iter },
        .{ .name = "Builtin.Iter.map", .producer = .map },
        .{ .name = "Builtin.Iter.keep_if", .producer = .keep_if },
        .{ .name = "Builtin.Iter.drop_if", .producer = .drop_if },
        .{ .name = "Builtin.Iter.with_index", .producer = .with_index },
        .{ .name = "Builtin.Iter.take_first", .producer = .take_first },
        .{ .name = "Builtin.Iter.drop_first", .producer = .drop_first },
    };
    var entries: [fixed.len + 2 * range_producer_integer_names.len]IteratorProducerName = undefined;
    for (fixed, 0..) |entry, index| entries[index] = entry;
    for (range_producer_integer_names, 0..) |integer, index| {
        entries[fixed.len + 2 * index] = .{ .name = "Builtin.Num." ++ integer ++ ".range_exclusive_to", .producer = .range_exclusive_to };
        entries[fixed.len + 2 * index + 1] = .{ .name = "Builtin.Num." ++ integer ++ ".range_inclusive_to", .producer = .range_inclusive_to };
    }
    break :blk entries;
};

/// Producer-owned identity for a Builtin definition that is an iterator
/// producer.
pub fn iteratorProducerAnnotation(env: *const ModuleEnv, ident: base.Ident.Idx) ?IteratorProducer {
    for (iterator_producer_names) |entry| {
        if (env.common.findIdent(entry.name)) |producer_ident| {
            if (ident.eql(producer_ident)) return entry.producer;
        }
    }
    return null;
}

/// Returns whether an annotation-only Builtin declaration is handled as an intrinsic wrapper.
pub fn isIntrinsicAnnotation(env: *const ModuleEnv, ident: base.Ident.Idx) bool {
    return intrinsicAnnotation(env, ident) != null;
}

/// Replaces Builtin.roc annotation-only primitive declarations with low-level operation lambdas.
pub fn apply(env: *ModuleEnv) (Allocator.Error || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound })!void {
    var new_def_indices = try replaceProvidedByCompilerLowLevels(env);
    defer new_def_indices.deinit(env.gpa);
}

const LowLevelMap = std.AutoHashMap(base.Ident.Idx, CIR.Expr.LowLevel);

fn scratchFmt(
    scratch: *std.ArrayList(u8),
    gpa: std.mem.Allocator,
    comptime fmt: []const u8,
    args: anytype,
) std.mem.Allocator.Error![]const u8 {
    scratch.clearRetainingCapacity();
    const len = std.fmt.count(fmt, args);
    try scratch.resize(gpa, len);
    _ = std.fmt.bufPrint(scratch.items, fmt, args) catch unreachable; // scratch was resized to std.fmt.count of the same format and args
    return scratch.items;
}

/// A builtin's identifier text paired with the low-level operation that implements it.
const NamedLowLevel = struct { []const u8, CIR.Expr.LowLevel };

fn putLowLevelFmt(
    low_level_map: *LowLevelMap,
    env: *ModuleEnv,
    scratch: *std.ArrayList(u8),
    comptime fmt: []const u8,
    args: anytype,
    op: CIR.Expr.LowLevel,
) error{ OutOfMemory, LowLevelOperationsNotFound }!void {
    try putLowLevel(low_level_map, env, try scratchFmt(scratch, env.gpa, fmt, args), op);
}

/// Maps a builtin declaration to its low-level operation. Every mapped name
/// must be declared in Builtin.roc; a name that is not is a stale entry.
fn putLowLevel(
    low_level_map: *LowLevelMap,
    env: *ModuleEnv,
    name: []const u8,
    op: CIR.Expr.LowLevel,
) error{ OutOfMemory, LowLevelOperationsNotFound }!void {
    const ident = env.common.findIdent(name) orelse return error.LowLevelOperationsNotFound;
    try low_level_map.put(ident, op);
}

/// Replace specific `e_anno_only` builtin declarations with `e_lambda` wrappers
/// around `e_run_low_level` operations.
///
/// This keeps compiler-provided builtins in one uniform shape so later
/// lowering can recognize them generically instead of carrying per-builtin
/// exceptions.
/// Returns a list of new def indices created.
fn replaceProvidedByCompilerLowLevels(env: *ModuleEnv) (Allocator.Error || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound })!std.ArrayList(CIR.Def.Idx) {
    const gpa = env.gpa;
    var new_def_indices = std.ArrayList(CIR.Def.Idx).empty;

    // Ensure types array has entries for all existing nodes
    // This is necessary because varFrom(node_idx) assumes type_var index == node index
    const current_nodes = env.store.nodes.len();
    const current_types = env.types.len();
    if (current_types < current_nodes) {
        // Fill the gap with fresh type variables
        var i: u64 = current_types;
        while (i < current_nodes) : (i += 1) {
            _ = try env.types.fresh();
        }
    }

    // Build a hashmap of (qualified name -> low-level operation)
    var low_level_map = std.AutoHashMap(base.Ident.Idx, CIR.Expr.LowLevel).init(gpa);
    defer low_level_map.deinit();
    var name_scratch = std.ArrayList(u8).empty;
    defer name_scratch.deinit(gpa);

    // Add all low-level operations to the map using full qualified names
    // Associated items are stored as defs with qualified names like "Builtin.Str.is_empty"
    // We need to find the actual ident that was created during canonicalization
    for ([_]NamedLowLevel{
        .{ "Builtin.Str.is_eq", .str_is_eq },
        .{ "Builtin.Str.concat", .str_concat },
        .{ "Builtin.Str.contains", .str_contains },
        .{ "Builtin.Str.trim", .str_trim },
        .{ "Builtin.Str.trim_start", .str_trim_start },
        .{ "Builtin.Str.trim_end", .str_trim_end },
        .{ "Builtin.Str.caseless_ascii_equals", .str_caseless_ascii_equals },
        .{ "Builtin.Str.with_ascii_lowercased", .str_with_ascii_lowercased },
        .{ "Builtin.Str.with_ascii_uppercased", .str_with_ascii_uppercased },
        .{ "Builtin.Str.starts_with", .str_starts_with },
        .{ "Builtin.Str.ends_with", .str_ends_with },
        .{ "Builtin.Str.repeat", .str_repeat },
        .{ "Builtin.Str.drop_prefix", .str_drop_prefix },
        .{ "str_drop_prefix_caseless_ascii_raw", .str_drop_prefix_caseless_ascii },
        .{ "Builtin.Str.drop_suffix", .str_drop_suffix },
        .{ "str_split_first_raw", .str_split_first },
        .{ "str_split_last_raw", .str_split_last },
        .{ "Builtin.Str.count_utf8_bytes", .str_count_utf8_bytes },
        .{ "str_get_utf8_byte_unsafe", .str_get_utf8_byte_unsafe },
        .{ "str_substring_unsafe", .str_substring_unsafe },
        .{ "Builtin.Str.with_capacity", .str_with_capacity },
        .{ "Builtin.Str.reserve", .str_reserve },
        .{ "Builtin.Str.release_excess_capacity", .str_release_excess_capacity },
        .{ "Builtin.Str.to_utf8", .str_to_utf8 },
        .{ "str_from_utf8_validated", .str_from_utf8_validated },
        .{ "str_from_utf16_le_short", .str_from_utf16_le_short },
        .{ "str_from_utf16_be_short", .str_from_utf16_be_short },
        .{ "str_from_utf32_le_short", .str_from_utf32_le_short },
        .{ "str_from_utf32_be_short", .str_from_utf32_be_short },
        .{ "Builtin.Str.from_utf8_lossy", .str_from_utf8_lossy },
        .{ "str_from_utf8_raw", .str_from_utf8 },
        .{ "Builtin.Str.split_on", .str_split_on },
        .{ "Builtin.Str.join_with", .str_join_with },
        .{ "Builtin.Box.box", .box_box },
        .{ "Builtin.Box.unbox", .box_unbox },
        .{ "Builtin.List.len", .list_len },
        .{ "Builtin.List.capacity", .list_capacity },
        .{ "u8_list_len", .list_len },
        .{ "Builtin.List.concat", .list_concat },
        .{ "Builtin.List.with_capacity", .list_with_capacity },
        .{ "u8_list_with_capacity", .list_with_capacity },
        .{ "list_get_unsafe", .list_get_unsafe },
        .{ "u8_list_get_unsafe", .list_get_unsafe },
        .{ "list_prefetched", .list_prefetched },
        .{ "list_append_unsafe", .list_append_unsafe },
        .{ "u8_list_append_unsafe", .list_append_unsafe },
        .{ "list_reserve", .list_reserve },
        .{ "Builtin.Bool.not", .bool_not },
        .{ "bool_likely", .bool_likely },
        .{ "list_reserve_for_append", .list_reserve_for_append },
        .{ "list_append_range_within", .list_append_range_within },
        .{ "list_copy_range_within", .list_copy_range_within },
        .{ "list_append_sublist", .list_append_sublist },
        .{ "list_append_le_bytes", .list_append_le_bytes },
        .{ "u8_list_reserve", .list_reserve },
        .{ "u8_list_reserve_for_append", .list_reserve_for_append },
        .{ "list_release_excess_capacity", .list_release_excess_capacity },
        .{ "list_clear", .list_clear },
        .{ "list_reverse", .list_reverse },
        .{ "Builtin.List.drop_at", .list_drop_at },
        .{ "Builtin.List.sublist", .list_sublist },
        .{ "Builtin.List.prepend", .list_prepend },
        .{ "list_set_unsafe", .list_set },
        .{ "list_replace_unsafe", .list_replace_unsafe },
        .{ "list_swap_unsafe", .list_swap },
        .{ "list_map_prepare_reuse", .list_map_prepare_reuse },
        .{ "list_map_can_reuse", .list_map_can_reuse },
        .{ "list_map_cast_unsafe", .list_map_cast_unsafe },
        .{ "list_map_extract_unsafe", .list_map_extract_unsafe },
        .{ "list_map_write_unsafe", .list_map_write_unsafe },
        .{ "list_move_out_unsafe", .list_move_out_unsafe },
        .{ "list_move_in_unsafe", .list_map_write_unsafe },
        .{ "list_set_len_unsafe", .list_set_len_unsafe },
        .{ "list_owned_unique", .list_owned_unique },
        .{ "list_item_size_at_most", .list_item_size_at_most },
        .{ "plus_infallible", .num_int_add_proven_cannot_overflow },
        .{ "minus_infallible", .num_int_sub_proven_cannot_overflow },
        .{ "dict_pseudo_seed", .dict_pseudo_seed },
        .{ "hasher_finish", .hasher_finish },
        .{ "Builtin.Hasher.write_bool", .hasher_write_bool },
        .{ "Builtin.Hasher.write_u8", .hasher_write_u8 },
        .{ "Builtin.Hasher.write_u16", .hasher_write_u16 },
        .{ "Builtin.Hasher.write_u32", .hasher_write_u32 },
        .{ "Builtin.Hasher.write_u64", .hasher_write_u64 },
        .{ "Builtin.Hasher.write_u128", .hasher_write_u128 },
        .{ "Builtin.Hasher.write_i8", .hasher_write_i8 },
        .{ "Builtin.Hasher.write_i16", .hasher_write_i16 },
        .{ "Builtin.Hasher.write_i32", .hasher_write_i32 },
        .{ "Builtin.Hasher.write_i64", .hasher_write_i64 },
        .{ "Builtin.Hasher.write_i128", .hasher_write_i128 },
        .{ "Builtin.Hasher.write_f32", .hasher_write_f32 },
        .{ "Builtin.Hasher.write_f64", .hasher_write_f64 },
        .{ "Builtin.Hasher.write_dec", .hasher_write_dec },
        .{ "Builtin.Hasher.write_bytes", .hasher_write_bytes },
        .{ "Builtin.Hasher.write_str", .hasher_write_str },
        .{ "crypto_sha256_hash_bytes", .crypto_sha256_hash_bytes },
        .{ "crypto_sha256_hasher_empty", .crypto_sha256_hasher_empty },
        .{ "crypto_sha256_hasher_write", .crypto_sha256_hasher_write },
        .{ "crypto_sha256_hasher_finish", .crypto_sha256_hasher_finish },
        .{ "crypto_blake3_hash_bytes", .crypto_blake3_hash_bytes },
        .{ "crypto_blake3_hasher_empty", .crypto_blake3_hasher_empty },
        .{ "crypto_blake3_hasher_write", .crypto_blake3_hasher_write },
        .{ "crypto_blake3_hasher_finish", .crypto_blake3_hasher_finish },
        .{ "crypto_digest_is_eq", .crypto_digest_is_eq },
    }) |entry| {
        try putLowLevel(&low_level_map, env, entry[0], entry[1]);
    }
    const numeric_types = numeric_type_names;
    const signed_types = [_][]const u8{ "I8", "I16", "I32", "I64", "I128", "Dec", "F32", "F64" };
    // Numeric equality operations.
    // Float `is_eq` is deliberately not public; `is_float_eq` is the explicit IEEE 754 comparison.
    const eq_types = non_float_numeric_type_names;
    for (eq_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.is_eq", .{num_type}, .num_is_eq);
    }
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.F32.is_float_eq", .{}, .num_is_eq);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.F64.is_float_eq", .{}, .num_is_eq);

    // Numeric to_str operations (all numeric types)
    // Note: Types like Dec are nested under Num in Builtin.roc, so the canonical identifier is
    // "Builtin.Num.Dec.to_str". But Dec is auto-imported as "Dec", so user code
    // calling Dec.to_str looks up "Builtin.Dec.to_str". We need the canonical name here.
    for ([_]NamedLowLevel{
        .{ "Builtin.Num.U8.to_str", .u8_to_str },
        .{ "Builtin.Num.I8.to_str", .i8_to_str },
        .{ "Builtin.Num.U16.to_str", .u16_to_str },
        .{ "Builtin.Num.I16.to_str", .i16_to_str },
        .{ "Builtin.Num.U32.to_str", .u32_to_str },
        .{ "Builtin.Num.I32.to_str", .i32_to_str },
        .{ "Builtin.Num.U64.to_str", .u64_to_str },
        .{ "Builtin.Num.I64.to_str", .i64_to_str },
        .{ "Builtin.Num.U128.to_str", .u128_to_str },
        .{ "Builtin.Num.I128.to_str", .i128_to_str },
        .{ "Builtin.Num.Dec.to_str", .dec_to_str },
        .{ "Builtin.Num.F32.to_str", .f32_to_str },
        .{ "Builtin.Num.F64.to_str", .f64_to_str },
    }) |entry| {
        try putLowLevel(&low_level_map, env, entry[0], entry[1]);
    }
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.F32.to_bits", .{}, .f32_to_bits);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.F32.from_bits", .{}, .f32_from_bits);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.F64.to_bits", .{}, .f64_to_bits);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.F64.from_bits", .{}, .f64_from_bits);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.Dec.to_attos", .{}, .dec_to_attos);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.Dec.from_attos", .{}, .dec_from_attos);

    // Numeric comparison operations (all numeric types)
    for (numeric_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.is_gt", .{num_type}, .num_is_gt);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.is_gte", .{num_type}, .num_is_gte);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.is_lt", .{num_type}, .num_is_lt);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.is_lte", .{num_type}, .num_is_lte);
    }

    // Three-way ordering (every numeric type with a total order)
    for ([_][]const u8{ "u8", "i8", "u16", "i16", "u32", "i32", "u64", "i64", "u128", "i128", "dec" }) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "{s}_order_raw", .{num_type}, .compare);
    }

    const internal_from_str_primitives = [_]struct {
        name: []const u8,
        op: CIR.Expr.LowLevel,
    }{
        .{ .name = "u8_from_str_raw", .op = .u8_from_str },
        .{ .name = "i8_from_str_raw", .op = .i8_from_str },
        .{ .name = "u16_from_str_raw", .op = .u16_from_str },
        .{ .name = "i16_from_str_raw", .op = .i16_from_str },
        .{ .name = "u32_from_str_raw", .op = .u32_from_str },
        .{ .name = "i32_from_str_raw", .op = .i32_from_str },
        .{ .name = "u64_from_str_raw", .op = .u64_from_str },
        .{ .name = "i64_from_str_raw", .op = .i64_from_str },
        .{ .name = "u128_from_str_raw", .op = .u128_from_str },
        .{ .name = "i128_from_str_raw", .op = .i128_from_str },
        .{ .name = "dec_from_str_raw", .op = .dec_from_str },
        .{ .name = "f32_from_str_raw", .op = .f32_from_str },
        .{ .name = "f64_from_str_raw", .op = .f64_from_str },
        .{ .name = "u8_from_str_prefix_raw", .op = .u8_from_str_prefix },
        .{ .name = "u8_from_utf8_prefix_raw", .op = .u8_from_utf8_prefix },
        .{ .name = "i8_from_str_prefix_raw", .op = .i8_from_str_prefix },
        .{ .name = "i8_from_utf8_prefix_raw", .op = .i8_from_utf8_prefix },
        .{ .name = "u16_from_str_prefix_raw", .op = .u16_from_str_prefix },
        .{ .name = "u16_from_utf8_prefix_raw", .op = .u16_from_utf8_prefix },
        .{ .name = "i16_from_str_prefix_raw", .op = .i16_from_str_prefix },
        .{ .name = "i16_from_utf8_prefix_raw", .op = .i16_from_utf8_prefix },
        .{ .name = "u32_from_str_prefix_raw", .op = .u32_from_str_prefix },
        .{ .name = "u32_from_utf8_prefix_raw", .op = .u32_from_utf8_prefix },
        .{ .name = "i32_from_str_prefix_raw", .op = .i32_from_str_prefix },
        .{ .name = "i32_from_utf8_prefix_raw", .op = .i32_from_utf8_prefix },
        .{ .name = "u64_from_str_prefix_raw", .op = .u64_from_str_prefix },
        .{ .name = "u64_from_utf8_prefix_raw", .op = .u64_from_utf8_prefix },
        .{ .name = "i64_from_str_prefix_raw", .op = .i64_from_str_prefix },
        .{ .name = "i64_from_utf8_prefix_raw", .op = .i64_from_utf8_prefix },
        .{ .name = "u128_from_str_prefix_raw", .op = .u128_from_str_prefix },
        .{ .name = "u128_from_utf8_prefix_raw", .op = .u128_from_utf8_prefix },
        .{ .name = "i128_from_str_prefix_raw", .op = .i128_from_str_prefix },
        .{ .name = "i128_from_utf8_prefix_raw", .op = .i128_from_utf8_prefix },
        .{ .name = "dec_from_str_prefix_raw", .op = .dec_from_str_prefix },
        .{ .name = "dec_from_utf8_prefix_raw", .op = .dec_from_utf8_prefix },
        .{ .name = "f32_from_str_prefix_raw", .op = .f32_from_str_prefix },
        .{ .name = "f32_from_utf8_prefix_raw", .op = .f32_from_utf8_prefix },
        .{ .name = "f64_from_str_prefix_raw", .op = .f64_from_str_prefix },
        .{ .name = "f64_from_utf8_prefix_raw", .op = .f64_from_utf8_prefix },
    };
    for (internal_from_str_primitives) |primitive| {
        try putLowLevel(&low_level_map, env, primitive.name, primitive.op);
    }

    // Numeric arithmetic operations (all numeric types have plus, minus, times, div_by, rem_by)
    for (numeric_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.plus", .{num_type}, .num_plus);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.minus", .{num_type}, .num_minus);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.times", .{num_type}, .num_times);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.div_by", .{num_type}, .num_div_by);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.div_trunc_by", .{num_type}, .num_div_trunc_by);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.rem_by", .{num_type}, .num_rem_by);
    }

    // Integer-only numeric operations
    const integer_types = [_][]const u8{ "U8", "I8", "U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128" };
    for (integer_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.mod_by", .{num_type}, .num_mod_by);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.plus_wrap", .{num_type}, .num_int_add_wrap);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.minus_wrap", .{num_type}, .num_int_sub_wrap);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.times_wrap", .{num_type}, .num_int_mul_wrap);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.plus_overflows", .{num_type}, .num_int_add_overflows);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.minus_overflows", .{num_type}, .num_int_sub_overflows);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.times_overflows", .{num_type}, .num_int_mul_overflows);
    }

    const simd_types = [_][]const u8{ "U8x16", "I8x16", "U16x8", "I16x8", "U32x4", "I32x4", "U64x2", "I64x2" };
    const shared_simd_methods = [_]struct { name: []const u8, op: CIR.Expr.LowLevel }{
        .{ .name = "splat", .op = .simd_splat },
        .{ .name = "to_u128_bits", .op = .simd_to_u128_bits },
        .{ .name = "from_u128_bits", .op = .simd_from_u128_bits },
        .{ .name = "plus_wrap", .op = .simd_add_wrap },
        .{ .name = "minus_wrap", .op = .simd_sub_wrap },
        .{ .name = "bitwise_and", .op = .simd_and },
        .{ .name = "bitwise_or", .op = .simd_or },
        .{ .name = "bitwise_xor", .op = .simd_xor },
        .{ .name = "bitwise_not", .op = .simd_not },
        .{ .name = "bit_select", .op = .simd_bit_select },
        .{ .name = "eq_lanes", .op = .simd_eq_lanes },
        .{ .name = "to_bitmask", .op = .simd_bitmask },
        .{ .name = "shl_wrap", .op = .simd_shl_wrap },
        .{ .name = "shr_wrap", .op = .simd_shr_wrap },
        .{ .name = "shr_zf_wrap", .op = .simd_shr_zf_wrap },
        .{ .name = "interleave_lo", .op = .simd_interleave_lo },
        .{ .name = "interleave_hi", .op = .simd_interleave_hi },
        .{ .name = "reverse_lanes", .op = .simd_reverse_lanes },
        .{ .name = "append_to", .op = .simd_append_16 },
    };
    for (simd_types) |simd_type| {
        for (shared_simd_methods) |method| {
            try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.{s}", .{ simd_type, method.name }, method.op);
        }
    }

    const internal_simd_types = [_][]const u8{ "u8x16", "i8x16", "u16x8", "i16x8", "u32x4", "i32x4", "u64x2", "i64x2" };
    for (internal_simd_types) |simd_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_{s}_get_lane_unchecked", .{simd_type}, .simd_get_lane_unchecked);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_{s}_with_lane_unchecked", .{simd_type}, .simd_with_lane_unchecked);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_{s}_load_16_unchecked", .{simd_type}, .simd_load_16_unchecked);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_{s}_store_16_unchecked", .{simd_type}, .simd_store_16_unchecked);
    }
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_u8x16_concat_shift_bytes_unchecked", .{}, .simd_concat_shift_bytes);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_u16x8_load_units_unchecked", .{}, .simd_load_16_unchecked);
    try putLowLevelFmt(&low_level_map, env, &name_scratch, "simd_u32x4_load_units_unchecked", .{}, .simd_load_16_unchecked);

    const simd_method_mappings = [_]struct { owner: []const u8, name: []const u8, op: CIR.Expr.LowLevel }{
        .{ .owner = "U8x16", .name = "plus_saturated", .op = .simd_add_sat },
        .{ .owner = "I8x16", .name = "plus_saturated", .op = .simd_add_sat },
        .{ .owner = "U16x8", .name = "plus_saturated", .op = .simd_add_sat },
        .{ .owner = "I16x8", .name = "plus_saturated", .op = .simd_add_sat },
        .{ .owner = "U8x16", .name = "minus_saturated", .op = .simd_sub_sat },
        .{ .owner = "I8x16", .name = "minus_saturated", .op = .simd_sub_sat },
        .{ .owner = "U16x8", .name = "minus_saturated", .op = .simd_sub_sat },
        .{ .owner = "I16x8", .name = "minus_saturated", .op = .simd_sub_sat },
        .{ .owner = "I8x16", .name = "negate_wrap", .op = .simd_neg_wrap },
        .{ .owner = "I16x8", .name = "negate_wrap", .op = .simd_neg_wrap },
        .{ .owner = "I32x4", .name = "negate_wrap", .op = .simd_neg_wrap },
        .{ .owner = "I64x2", .name = "negate_wrap", .op = .simd_neg_wrap },
        .{ .owner = "I8x16", .name = "abs_wrap", .op = .simd_abs_wrap },
        .{ .owner = "I16x8", .name = "abs_wrap", .op = .simd_abs_wrap },
        .{ .owner = "I32x4", .name = "abs_wrap", .op = .simd_abs_wrap },
        .{ .owner = "U8x16", .name = "abs_diff", .op = .simd_abs_diff },
        .{ .owner = "U16x8", .name = "abs_diff", .op = .simd_abs_diff },
        .{ .owner = "U8x16", .name = "avg_rounded", .op = .simd_avg_rounded },
        .{ .owner = "U16x8", .name = "avg_rounded", .op = .simd_avg_rounded },
        .{ .owner = "U16x8", .name = "times_high", .op = .simd_mul_high },
        .{ .owner = "I16x8", .name = "times_high", .op = .simd_mul_high },
        .{ .owner = "I16x8", .name = "times_fixed_q15_saturated", .op = .simd_mul_q15_sat },
        .{ .owner = "I16x8", .name = "dot_pairs", .op = .simd_dot_pairs },
        .{ .owner = "U8x16", .name = "dot_pairs_saturated", .op = .simd_dot_pairs_sat },
        .{ .owner = "U8x16", .name = "sums_of_abs_diffs", .op = .simd_sad },
        .{ .owner = "I16x8", .name = "shift_right_rounded_by", .op = .simd_shr_rounded },
        .{ .owner = "I32x4", .name = "shift_right_rounded_by", .op = .simd_shr_rounded },
        .{ .owner = "U8x16", .name = "table_lookup", .op = .simd_table_lookup },
        .{ .owner = "U64x2", .name = "carryless_times_lo", .op = .simd_clmul_lo },
        .{ .owner = "U64x2", .name = "carryless_times_hi", .op = .simd_clmul_hi },
        .{ .owner = "U8x16", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "I8x16", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "U16x8", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "I16x8", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "U32x4", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "I32x4", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "I64x2", .name = "gt_lanes", .op = .simd_gt_lanes },
        .{ .owner = "U8x16", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "I8x16", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "U16x8", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "I16x8", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "U32x4", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "I32x4", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "I64x2", .name = "gte_lanes", .op = .simd_gte_lanes },
        .{ .owner = "U8x16", .name = "min", .op = .simd_min },
        .{ .owner = "I8x16", .name = "min", .op = .simd_min },
        .{ .owner = "U16x8", .name = "min", .op = .simd_min },
        .{ .owner = "I16x8", .name = "min", .op = .simd_min },
        .{ .owner = "U32x4", .name = "min", .op = .simd_min },
        .{ .owner = "I32x4", .name = "min", .op = .simd_min },
        .{ .owner = "U8x16", .name = "max", .op = .simd_max },
        .{ .owner = "I8x16", .name = "max", .op = .simd_max },
        .{ .owner = "U16x8", .name = "max", .op = .simd_max },
        .{ .owner = "I16x8", .name = "max", .op = .simd_max },
        .{ .owner = "U32x4", .name = "max", .op = .simd_max },
        .{ .owner = "I32x4", .name = "max", .op = .simd_max },
        .{ .owner = "U16x8", .name = "times_wrap", .op = .simd_mul_wrap },
        .{ .owner = "I16x8", .name = "times_wrap", .op = .simd_mul_wrap },
        .{ .owner = "U32x4", .name = "times_wrap", .op = .simd_mul_wrap },
        .{ .owner = "I32x4", .name = "times_wrap", .op = .simd_mul_wrap },
        .{ .owner = "U8x16", .name = "times_wide_lo", .op = .simd_mul_wide_lo },
        .{ .owner = "I8x16", .name = "times_wide_lo", .op = .simd_mul_wide_lo },
        .{ .owner = "U16x8", .name = "times_wide_lo", .op = .simd_mul_wide_lo },
        .{ .owner = "I16x8", .name = "times_wide_lo", .op = .simd_mul_wide_lo },
        .{ .owner = "U32x4", .name = "times_wide_lo", .op = .simd_mul_wide_lo },
        .{ .owner = "I32x4", .name = "times_wide_lo", .op = .simd_mul_wide_lo },
        .{ .owner = "U8x16", .name = "times_wide_hi", .op = .simd_mul_wide_hi },
        .{ .owner = "I8x16", .name = "times_wide_hi", .op = .simd_mul_wide_hi },
        .{ .owner = "U16x8", .name = "times_wide_hi", .op = .simd_mul_wide_hi },
        .{ .owner = "I16x8", .name = "times_wide_hi", .op = .simd_mul_wide_hi },
        .{ .owner = "U32x4", .name = "times_wide_hi", .op = .simd_mul_wide_hi },
        .{ .owner = "I32x4", .name = "times_wide_hi", .op = .simd_mul_wide_hi },
        .{ .owner = "U8x16", .name = "even_lanes", .op = .simd_even_lanes },
        .{ .owner = "I8x16", .name = "even_lanes", .op = .simd_even_lanes },
        .{ .owner = "U16x8", .name = "even_lanes", .op = .simd_even_lanes },
        .{ .owner = "I16x8", .name = "even_lanes", .op = .simd_even_lanes },
        .{ .owner = "U32x4", .name = "even_lanes", .op = .simd_even_lanes },
        .{ .owner = "I32x4", .name = "even_lanes", .op = .simd_even_lanes },
        .{ .owner = "U8x16", .name = "odd_lanes", .op = .simd_odd_lanes },
        .{ .owner = "I8x16", .name = "odd_lanes", .op = .simd_odd_lanes },
        .{ .owner = "U16x8", .name = "odd_lanes", .op = .simd_odd_lanes },
        .{ .owner = "I16x8", .name = "odd_lanes", .op = .simd_odd_lanes },
        .{ .owner = "U32x4", .name = "odd_lanes", .op = .simd_odd_lanes },
        .{ .owner = "I32x4", .name = "odd_lanes", .op = .simd_odd_lanes },
        .{ .owner = "U8x16", .name = "sum_lanes", .op = .simd_sum_lanes },
        .{ .owner = "I8x16", .name = "sum_lanes", .op = .simd_sum_lanes },
        .{ .owner = "U16x8", .name = "sum_lanes", .op = .simd_sum_lanes },
        .{ .owner = "I16x8", .name = "sum_lanes", .op = .simd_sum_lanes },
        .{ .owner = "U32x4", .name = "sum_lanes", .op = .simd_sum_lanes },
        .{ .owner = "I32x4", .name = "sum_lanes", .op = .simd_sum_lanes },
        .{ .owner = "U64x2", .name = "sum_lanes_wrap", .op = .simd_sum_lanes_wrap },
        .{ .owner = "I64x2", .name = "sum_lanes_wrap", .op = .simd_sum_lanes_wrap },
        .{ .owner = "U8x16", .name = "to_u16x8_lo", .op = .simd_widen_lo },
        .{ .owner = "I8x16", .name = "to_i16x8_lo", .op = .simd_widen_lo },
        .{ .owner = "U16x8", .name = "to_u32x4_lo", .op = .simd_widen_lo },
        .{ .owner = "I16x8", .name = "to_i32x4_lo", .op = .simd_widen_lo },
        .{ .owner = "U32x4", .name = "to_u64x2_lo", .op = .simd_widen_lo },
        .{ .owner = "I32x4", .name = "to_i64x2_lo", .op = .simd_widen_lo },
        .{ .owner = "U8x16", .name = "to_u16x8_hi", .op = .simd_widen_hi },
        .{ .owner = "I8x16", .name = "to_i16x8_hi", .op = .simd_widen_hi },
        .{ .owner = "U16x8", .name = "to_u32x4_hi", .op = .simd_widen_hi },
        .{ .owner = "I16x8", .name = "to_i32x4_hi", .op = .simd_widen_hi },
        .{ .owner = "U32x4", .name = "to_u64x2_hi", .op = .simd_widen_hi },
        .{ .owner = "I32x4", .name = "to_i64x2_hi", .op = .simd_widen_hi },
        .{ .owner = "U8x16", .name = "pairwise_plus_to_u16x8", .op = .simd_pairwise_add_widen },
        .{ .owner = "I8x16", .name = "pairwise_plus_to_i16x8", .op = .simd_pairwise_add_widen },
        .{ .owner = "U16x8", .name = "pairwise_plus_to_u32x4", .op = .simd_pairwise_add_widen },
        .{ .owner = "I16x8", .name = "pairwise_plus_to_i32x4", .op = .simd_pairwise_add_widen },
        .{ .owner = "U16x8", .name = "narrow_to_u8x16_wrap", .op = .simd_narrow_wrap },
        .{ .owner = "U32x4", .name = "narrow_to_u16x8_wrap", .op = .simd_narrow_wrap },
        .{ .owner = "U64x2", .name = "narrow_to_u32x4_wrap", .op = .simd_narrow_wrap },
        .{ .owner = "U16x8", .name = "narrow_to_u8x16_saturated", .op = .simd_narrow_sat },
        .{ .owner = "I16x8", .name = "narrow_to_u8x16_saturated", .op = .simd_narrow_sat },
        .{ .owner = "I16x8", .name = "narrow_to_i8x16_saturated", .op = .simd_narrow_sat },
        .{ .owner = "U32x4", .name = "narrow_to_u16x8_saturated", .op = .simd_narrow_sat },
        .{ .owner = "I32x4", .name = "narrow_to_u16x8_saturated", .op = .simd_narrow_sat },
        .{ .owner = "I32x4", .name = "narrow_to_i16x8_saturated", .op = .simd_narrow_sat },
    };
    for (simd_method_mappings) |mapping| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.{s}", .{ mapping.owner, mapping.name }, mapping.op);
    }

    // Numeric negate operation (signed types only)
    for (signed_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.negate", .{num_type}, .num_negate);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.abs", .{num_type}, .num_abs);
    }

    // Numeric abs_diff operation (all numeric types)
    for (numeric_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.abs_diff", .{num_type}, .num_abs_diff);
    }

    // Bitwise shift operations (integer types only);
    for (integer_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.shl_wrap", .{num_type}, .num_shift_left_by);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.shr_wrap", .{num_type}, .num_shift_right_by);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.shr_zf_wrap", .{num_type}, .num_shift_right_zf_by);
    }

    // Bit-counting operations (integer types only). The operand's layout carries
    // the width, so a single low-level op serves every integer type. Each returns
    // a U8 regardless of operand width.
    for (integer_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.count_one_bits", .{num_type}, .num_count_one_bits);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.count_leading_zero_bits", .{num_type}, .num_count_leading_zero_bits);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.count_trailing_zero_bits", .{num_type}, .num_count_trailing_zero_bits);
    }

    // Little-endian byte-list loads (multi-byte integer types only; a one-byte
    // load is List.get). The result's layout carries the width, so a single
    // low-level op serves every one of them.
    const multibyte_integer_types = [_][]const u8{ "u16", "i16", "u32", "i32", "u64", "i64", "u128", "i128" };
    for (multibyte_integer_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "{s}_from_le_bytes_unchecked", .{num_type}, .num_from_le_bytes_unchecked);
    }

    // Bitwise logical operations (integer types only)
    for (integer_types) |num_type| {
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.bitwise_and", .{num_type}, .num_bitwise_and);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.bitwise_or", .{num_type}, .num_bitwise_or);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.bitwise_xor", .{num_type}, .num_bitwise_xor);
        try putLowLevelFmt(&low_level_map, env, &name_scratch, "Builtin.Num.{s}.bitwise_not", .{num_type}, .num_bitwise_not);
    }

    // U8 conversion operations
    for ([_]NamedLowLevel{
        .{ "Builtin.Num.U8.to_i8_wrap", .u8_to_i8_wrap },
        .{ "u8_to_i8_try_raw", .u8_to_i8_try },
        .{ "Builtin.Num.U8.to_i16", .u8_to_i16 },
        .{ "Builtin.Num.U8.to_i32", .u8_to_i32 },
        .{ "Builtin.Num.U8.to_i64", .u8_to_i64 },
        .{ "Builtin.Num.U8.to_i128", .u8_to_i128 },
        .{ "Builtin.Num.U8.to_u16", .u8_to_u16 },
        .{ "Builtin.Num.U8.to_u32", .u8_to_u32 },
        .{ "Builtin.Num.U8.to_u64", .u8_to_u64 },
        .{ "Builtin.Num.U8.to_u128", .u8_to_u128 },
        .{ "Builtin.Num.U8.to_f32", .u8_to_f32 },
        .{ "Builtin.Num.U8.to_f64", .u8_to_f64 },
        .{ "Builtin.Num.U8.to_dec", .u8_to_dec },

        // I8 conversion operations
        .{ "Builtin.Num.I8.to_i16", .i8_to_i16 },
        .{ "Builtin.Num.I8.to_i32", .i8_to_i32 },
        .{ "Builtin.Num.I8.to_i64", .i8_to_i64 },
        .{ "Builtin.Num.I8.to_i128", .i8_to_i128 },
        .{ "Builtin.Num.I8.to_u8_wrap", .i8_to_u8_wrap },
        .{ "i8_to_u8_try_raw", .i8_to_u8_try },
        .{ "Builtin.Num.I8.to_u16_wrap", .i8_to_u16_wrap },
        .{ "i8_to_u16_try_raw", .i8_to_u16_try },
        .{ "Builtin.Num.I8.to_u32_wrap", .i8_to_u32_wrap },
        .{ "i8_to_u32_try_raw", .i8_to_u32_try },
        .{ "Builtin.Num.I8.to_u64_wrap", .i8_to_u64_wrap },
        .{ "i8_to_u64_try_raw", .i8_to_u64_try },
        .{ "Builtin.Num.I8.to_u128_wrap", .i8_to_u128_wrap },
        .{ "i8_to_u128_try_raw", .i8_to_u128_try },
        .{ "Builtin.Num.I8.to_f32", .i8_to_f32 },
        .{ "Builtin.Num.I8.to_f64", .i8_to_f64 },
        .{ "Builtin.Num.I8.to_dec", .i8_to_dec },

        // U16 conversion operations
        .{ "Builtin.Num.U16.to_i8_wrap", .u16_to_i8_wrap },
        .{ "u16_to_i8_try_raw", .u16_to_i8_try },
        .{ "Builtin.Num.U16.to_i16_wrap", .u16_to_i16_wrap },
        .{ "u16_to_i16_try_raw", .u16_to_i16_try },
        .{ "Builtin.Num.U16.to_i32", .u16_to_i32 },
        .{ "Builtin.Num.U16.to_i64", .u16_to_i64 },
        .{ "Builtin.Num.U16.to_i128", .u16_to_i128 },
        .{ "Builtin.Num.U16.to_u8_wrap", .u16_to_u8_wrap },
        .{ "u16_to_u8_try_raw", .u16_to_u8_try },
        .{ "Builtin.Num.U16.to_u32", .u16_to_u32 },
        .{ "Builtin.Num.U16.to_u64", .u16_to_u64 },
        .{ "Builtin.Num.U16.to_u128", .u16_to_u128 },
        .{ "Builtin.Num.U16.to_f32", .u16_to_f32 },
        .{ "Builtin.Num.U16.to_f64", .u16_to_f64 },
        .{ "Builtin.Num.U16.to_dec", .u16_to_dec },

        // I16 conversion operations
        .{ "Builtin.Num.I16.to_i8_wrap", .i16_to_i8_wrap },
        .{ "i16_to_i8_try_raw", .i16_to_i8_try },
        .{ "Builtin.Num.I16.to_i32", .i16_to_i32 },
        .{ "Builtin.Num.I16.to_i64", .i16_to_i64 },
        .{ "Builtin.Num.I16.to_i128", .i16_to_i128 },
        .{ "Builtin.Num.I16.to_u8_wrap", .i16_to_u8_wrap },
        .{ "i16_to_u8_try_raw", .i16_to_u8_try },
        .{ "Builtin.Num.I16.to_u16_wrap", .i16_to_u16_wrap },
        .{ "i16_to_u16_try_raw", .i16_to_u16_try },
        .{ "Builtin.Num.I16.to_u32_wrap", .i16_to_u32_wrap },
        .{ "i16_to_u32_try_raw", .i16_to_u32_try },
        .{ "Builtin.Num.I16.to_u64_wrap", .i16_to_u64_wrap },
        .{ "i16_to_u64_try_raw", .i16_to_u64_try },
        .{ "Builtin.Num.I16.to_u128_wrap", .i16_to_u128_wrap },
        .{ "i16_to_u128_try_raw", .i16_to_u128_try },
        .{ "Builtin.Num.I16.to_f32", .i16_to_f32 },
        .{ "Builtin.Num.I16.to_f64", .i16_to_f64 },
        .{ "Builtin.Num.I16.to_dec", .i16_to_dec },

        // U32 conversion operations
        .{ "Builtin.Num.U32.to_i8_wrap", .u32_to_i8_wrap },
        .{ "u32_to_i8_try_raw", .u32_to_i8_try },
        .{ "Builtin.Num.U32.to_i16_wrap", .u32_to_i16_wrap },
        .{ "u32_to_i16_try_raw", .u32_to_i16_try },
        .{ "Builtin.Num.U32.to_i32_wrap", .u32_to_i32_wrap },
        .{ "u32_to_i32_try_raw", .u32_to_i32_try },
        .{ "Builtin.Num.U32.to_i64", .u32_to_i64 },
        .{ "Builtin.Num.U32.to_i128", .u32_to_i128 },
        .{ "Builtin.Num.U32.to_u8_wrap", .u32_to_u8_wrap },
        .{ "u32_to_u8_try_raw", .u32_to_u8_try },
        .{ "Builtin.Num.U32.to_u16_wrap", .u32_to_u16_wrap },
        .{ "u32_to_u16_try_raw", .u32_to_u16_try },
        .{ "Builtin.Num.U32.to_u64", .u32_to_u64 },
        .{ "Builtin.Num.U32.to_u128", .u32_to_u128 },
        .{ "Builtin.Num.U32.to_f32", .u32_to_f32 },
        .{ "Builtin.Num.U32.to_f64", .u32_to_f64 },
        .{ "Builtin.Num.U32.to_dec", .u32_to_dec },

        // I32 conversion operations
        .{ "Builtin.Num.I32.to_i8_wrap", .i32_to_i8_wrap },
        .{ "i32_to_i8_try_raw", .i32_to_i8_try },
        .{ "Builtin.Num.I32.to_i16_wrap", .i32_to_i16_wrap },
        .{ "i32_to_i16_try_raw", .i32_to_i16_try },
        .{ "Builtin.Num.I32.to_i64", .i32_to_i64 },
        .{ "Builtin.Num.I32.to_i128", .i32_to_i128 },
        .{ "Builtin.Num.I32.to_u8_wrap", .i32_to_u8_wrap },
        .{ "i32_to_u8_try_raw", .i32_to_u8_try },
        .{ "Builtin.Num.I32.to_u16_wrap", .i32_to_u16_wrap },
        .{ "i32_to_u16_try_raw", .i32_to_u16_try },
        .{ "Builtin.Num.I32.to_u32_wrap", .i32_to_u32_wrap },
        .{ "i32_to_u32_try_raw", .i32_to_u32_try },
        .{ "Builtin.Num.I32.to_u64_wrap", .i32_to_u64_wrap },
        .{ "i32_to_u64_try_raw", .i32_to_u64_try },
        .{ "Builtin.Num.I32.to_u128_wrap", .i32_to_u128_wrap },
        .{ "i32_to_u128_try_raw", .i32_to_u128_try },
        .{ "Builtin.Num.I32.to_f32", .i32_to_f32 },
        .{ "Builtin.Num.I32.to_f64", .i32_to_f64 },
        .{ "Builtin.Num.I32.to_dec", .i32_to_dec },

        // U64 conversion operations
        .{ "Builtin.Num.U64.to_i8_wrap", .u64_to_i8_wrap },
        .{ "u64_to_i8_try_raw", .u64_to_i8_try },
        .{ "Builtin.Num.U64.to_i16_wrap", .u64_to_i16_wrap },
        .{ "u64_to_i16_try_raw", .u64_to_i16_try },
        .{ "Builtin.Num.U64.to_i32_wrap", .u64_to_i32_wrap },
        .{ "u64_to_i32_try_raw", .u64_to_i32_try },
        .{ "Builtin.Num.U64.to_i64_wrap", .u64_to_i64_wrap },
        .{ "u64_to_i64_try_raw", .u64_to_i64_try },
        .{ "Builtin.Num.U64.to_i128", .u64_to_i128 },
        .{ "Builtin.Num.U64.to_u8_wrap", .u64_to_u8_wrap },
        .{ "u64_to_u8_try_raw", .u64_to_u8_try },
        .{ "Builtin.Num.U64.to_u16_wrap", .u64_to_u16_wrap },
        .{ "u64_to_u16_try_raw", .u64_to_u16_try },
        .{ "Builtin.Num.U64.to_u32_wrap", .u64_to_u32_wrap },
        .{ "u64_to_u32_try_raw", .u64_to_u32_try },
        .{ "Builtin.Num.U64.to_u128", .u64_to_u128 },
        .{ "Builtin.Num.U64.to_f32", .u64_to_f32 },
        .{ "Builtin.Num.U64.to_f64", .u64_to_f64 },
        .{ "Builtin.Num.U64.to_dec", .u64_to_dec },

        // I64 conversion operations
        .{ "Builtin.Num.I64.to_i8_wrap", .i64_to_i8_wrap },
        .{ "i64_to_i8_try_raw", .i64_to_i8_try },
        .{ "Builtin.Num.I64.to_i16_wrap", .i64_to_i16_wrap },
        .{ "i64_to_i16_try_raw", .i64_to_i16_try },
        .{ "Builtin.Num.I64.to_i32_wrap", .i64_to_i32_wrap },
        .{ "i64_to_i32_try_raw", .i64_to_i32_try },
        .{ "Builtin.Num.I64.to_i128", .i64_to_i128 },
        .{ "Builtin.Num.I64.to_u8_wrap", .i64_to_u8_wrap },
        .{ "i64_to_u8_try_raw", .i64_to_u8_try },
        .{ "Builtin.Num.I64.to_u16_wrap", .i64_to_u16_wrap },
        .{ "i64_to_u16_try_raw", .i64_to_u16_try },
        .{ "Builtin.Num.I64.to_u32_wrap", .i64_to_u32_wrap },
        .{ "i64_to_u32_try_raw", .i64_to_u32_try },
        .{ "Builtin.Num.I64.to_u64_wrap", .i64_to_u64_wrap },
        .{ "i64_to_u64_try_raw", .i64_to_u64_try },
        .{ "Builtin.Num.I64.to_u128_wrap", .i64_to_u128_wrap },
        .{ "i64_to_u128_try_raw", .i64_to_u128_try },
        .{ "Builtin.Num.I64.to_f32", .i64_to_f32 },
        .{ "Builtin.Num.I64.to_f64", .i64_to_f64 },
        .{ "Builtin.Num.I64.to_dec", .i64_to_dec },

        // U128 conversion operations
        .{ "Builtin.Num.U128.to_i8_wrap", .u128_to_i8_wrap },
        .{ "u128_to_i8_try_raw", .u128_to_i8_try },
        .{ "Builtin.Num.U128.to_i16_wrap", .u128_to_i16_wrap },
        .{ "u128_to_i16_try_raw", .u128_to_i16_try },
        .{ "Builtin.Num.U128.to_i32_wrap", .u128_to_i32_wrap },
        .{ "u128_to_i32_try_raw", .u128_to_i32_try },
        .{ "Builtin.Num.U128.to_i64_wrap", .u128_to_i64_wrap },
        .{ "u128_to_i64_try_raw", .u128_to_i64_try },
        .{ "Builtin.Num.U128.to_i128_wrap", .u128_to_i128_wrap },
        .{ "u128_to_i128_try_raw", .u128_to_i128_try },
        .{ "Builtin.Num.U128.to_u8_wrap", .u128_to_u8_wrap },
        .{ "u128_to_u8_try_raw", .u128_to_u8_try },
        .{ "Builtin.Num.U128.to_u16_wrap", .u128_to_u16_wrap },
        .{ "u128_to_u16_try_raw", .u128_to_u16_try },
        .{ "Builtin.Num.U128.to_u32_wrap", .u128_to_u32_wrap },
        .{ "u128_to_u32_try_raw", .u128_to_u32_try },
        .{ "Builtin.Num.U128.to_u64_wrap", .u128_to_u64_wrap },
        .{ "u128_to_u64_try_raw", .u128_to_u64_try },
        .{ "Builtin.Num.U128.to_f32", .u128_to_f32 },
        .{ "Builtin.Num.U128.to_f64", .u128_to_f64 },
        .{ "u128_to_dec_try_unsafe", .u128_to_dec_try_unsafe },

        // I128 conversion operations
        .{ "Builtin.Num.I128.to_i8_wrap", .i128_to_i8_wrap },
        .{ "i128_to_i8_try_raw", .i128_to_i8_try },
        .{ "Builtin.Num.I128.to_i16_wrap", .i128_to_i16_wrap },
        .{ "i128_to_i16_try_raw", .i128_to_i16_try },
        .{ "Builtin.Num.I128.to_i32_wrap", .i128_to_i32_wrap },
        .{ "i128_to_i32_try_raw", .i128_to_i32_try },
        .{ "Builtin.Num.I128.to_i64_wrap", .i128_to_i64_wrap },
        .{ "i128_to_i64_try_raw", .i128_to_i64_try },
        .{ "Builtin.Num.I128.to_u8_wrap", .i128_to_u8_wrap },
        .{ "i128_to_u8_try_raw", .i128_to_u8_try },
        .{ "Builtin.Num.I128.to_u16_wrap", .i128_to_u16_wrap },
        .{ "i128_to_u16_try_raw", .i128_to_u16_try },
        .{ "Builtin.Num.I128.to_u32_wrap", .i128_to_u32_wrap },
        .{ "i128_to_u32_try_raw", .i128_to_u32_try },
        .{ "Builtin.Num.I128.to_u64_wrap", .i128_to_u64_wrap },
        .{ "i128_to_u64_try_raw", .i128_to_u64_try },
        .{ "Builtin.Num.I128.to_u128_wrap", .i128_to_u128_wrap },
        .{ "i128_to_u128_try_raw", .i128_to_u128_try },
        .{ "Builtin.Num.I128.to_f32", .i128_to_f32 },
        .{ "Builtin.Num.I128.to_f64", .i128_to_f64 },
        .{ "i128_to_dec_try_unsafe", .i128_to_dec_try_unsafe },

        // F32 conversion operations
        .{ "Builtin.Num.F32.to_i8_wrap", .f32_to_i8_trunc },
        .{ "f32_to_i8_try_unsafe", .f32_to_i8_try_unsafe },
        .{ "Builtin.Num.F32.to_i16_wrap", .f32_to_i16_trunc },
        .{ "f32_to_i16_try_unsafe", .f32_to_i16_try_unsafe },
        .{ "Builtin.Num.F32.to_i32_wrap", .f32_to_i32_trunc },
        .{ "f32_to_i32_try_unsafe", .f32_to_i32_try_unsafe },
        .{ "Builtin.Num.F32.to_i64_wrap", .f32_to_i64_trunc },
        .{ "f32_to_i64_try_unsafe", .f32_to_i64_try_unsafe },
        .{ "Builtin.Num.F32.to_i128_wrap", .f32_to_i128_trunc },
        .{ "f32_to_i128_try_unsafe", .f32_to_i128_try_unsafe },
        .{ "Builtin.Num.F32.to_u8_wrap", .f32_to_u8_trunc },
        .{ "f32_to_u8_try_unsafe", .f32_to_u8_try_unsafe },
        .{ "Builtin.Num.F32.to_u16_wrap", .f32_to_u16_trunc },
        .{ "f32_to_u16_try_unsafe", .f32_to_u16_try_unsafe },
        .{ "Builtin.Num.F32.to_u32_wrap", .f32_to_u32_trunc },
        .{ "f32_to_u32_try_unsafe", .f32_to_u32_try_unsafe },
        .{ "Builtin.Num.F32.to_u64_wrap", .f32_to_u64_trunc },
        .{ "f32_to_u64_try_unsafe", .f32_to_u64_try_unsafe },
        .{ "Builtin.Num.F32.to_u128_wrap", .f32_to_u128_trunc },
        .{ "f32_to_u128_try_unsafe", .f32_to_u128_try_unsafe },
        .{ "f32_sqrt_unsafe", .num_sqrt },
        .{ "f32_pow_unsafe", .num_pow },
        .{ "f32_sin_unsafe", .num_sin },
        .{ "f32_cos_unsafe", .num_cos },
        .{ "f32_tan_unsafe", .num_tan },
        .{ "f32_asin_unsafe", .num_asin },
        .{ "f32_acos_unsafe", .num_acos },
        .{ "f32_atan_unsafe", .num_atan },
        .{ "f32_atan2_unsafe", .num_atan2 },
        .{ "Builtin.Num.Dec.times_saturated", .dec_mul_saturated },
        .{ "dec_sqrt_unsafe", .num_sqrt },
        .{ "dec_pow_unsafe", .num_pow },
        .{ "dec_sin_unsafe", .num_sin },
        .{ "dec_cos_unsafe", .num_cos },
        .{ "dec_tan_unsafe", .num_tan },
        .{ "dec_asin_unsafe", .num_asin },
        .{ "dec_acos_unsafe", .num_acos },
        .{ "dec_atan_unsafe", .num_atan },
        .{ "dec_atan2_unsafe", .num_atan2 },
        .{ "f32_floor_unsafe", .num_floor },
        .{ "f32_ceiling_unsafe", .num_ceiling },
        .{ "Builtin.Num.F32.to_f64", .f32_to_f64 },

        // F64 conversion operations
        .{ "Builtin.Num.F64.to_i8_wrap", .f64_to_i8_trunc },
        .{ "f64_to_i8_try_unsafe", .f64_to_i8_try_unsafe },
        .{ "Builtin.Num.F64.to_i16_wrap", .f64_to_i16_trunc },
        .{ "f64_to_i16_try_unsafe", .f64_to_i16_try_unsafe },
        .{ "Builtin.Num.F64.to_i32_wrap", .f64_to_i32_trunc },
        .{ "f64_to_i32_try_unsafe", .f64_to_i32_try_unsafe },
        .{ "Builtin.Num.F64.to_i64_wrap", .f64_to_i64_trunc },
        .{ "f64_to_i64_try_unsafe", .f64_to_i64_try_unsafe },
        .{ "Builtin.Num.F64.to_i128_wrap", .f64_to_i128_trunc },
        .{ "f64_to_i128_try_unsafe", .f64_to_i128_try_unsafe },
        .{ "Builtin.Num.F64.to_u8_wrap", .f64_to_u8_trunc },
        .{ "f64_to_u8_try_unsafe", .f64_to_u8_try_unsafe },
        .{ "Builtin.Num.F64.to_u16_wrap", .f64_to_u16_trunc },
        .{ "f64_to_u16_try_unsafe", .f64_to_u16_try_unsafe },
        .{ "Builtin.Num.F64.to_u32_wrap", .f64_to_u32_trunc },
        .{ "f64_to_u32_try_unsafe", .f64_to_u32_try_unsafe },
        .{ "Builtin.Num.F64.to_u64_wrap", .f64_to_u64_trunc },
        .{ "f64_to_u64_try_unsafe", .f64_to_u64_try_unsafe },
        .{ "Builtin.Num.F64.to_u128_wrap", .f64_to_u128_trunc },
        .{ "f64_to_u128_try_unsafe", .f64_to_u128_try_unsafe },
        .{ "Builtin.Num.F64.to_f32_wrap", .f64_to_f32_wrap },
        .{ "f64_to_f32_try_unsafe", .f64_to_f32_try_unsafe },
        .{ "f64_sqrt_unsafe", .num_sqrt },
        .{ "f64_pow_unsafe", .num_pow },
        .{ "f64_sin_unsafe", .num_sin },
        .{ "f64_cos_unsafe", .num_cos },
        .{ "f64_tan_unsafe", .num_tan },
        .{ "f64_asin_unsafe", .num_asin },
        .{ "f64_acos_unsafe", .num_acos },
        .{ "f64_atan_unsafe", .num_atan },
        .{ "f64_atan2_unsafe", .num_atan2 },
        .{ "f64_floor_unsafe", .num_floor },
        .{ "f64_ceiling_unsafe", .num_ceiling },

        // Dec conversion functions
        .{ "Builtin.Num.Dec.to_i8_wrap", .dec_to_i8_trunc },
        .{ "dec_to_i8_try_unsafe", .dec_to_i8_try_unsafe },
        .{ "Builtin.Num.Dec.to_i16_wrap", .dec_to_i16_trunc },
        .{ "dec_to_i16_try_unsafe", .dec_to_i16_try_unsafe },
        .{ "Builtin.Num.Dec.to_i32_wrap", .dec_to_i32_trunc },
        .{ "dec_to_i32_try_unsafe", .dec_to_i32_try_unsafe },
        .{ "Builtin.Num.Dec.to_i64_wrap", .dec_to_i64_trunc },
        .{ "dec_to_i64_try_unsafe", .dec_to_i64_try_unsafe },
        .{ "Builtin.Num.Dec.to_i128", .dec_to_i128_trunc },
        .{ "Builtin.Num.Dec.to_u8_wrap", .dec_to_u8_trunc },
        .{ "dec_to_u8_try_unsafe", .dec_to_u8_try_unsafe },
        .{ "Builtin.Num.Dec.to_u16_wrap", .dec_to_u16_trunc },
        .{ "dec_to_u16_try_unsafe", .dec_to_u16_try_unsafe },
        .{ "Builtin.Num.Dec.to_u32_wrap", .dec_to_u32_trunc },
        .{ "dec_to_u32_try_unsafe", .dec_to_u32_try_unsafe },
        .{ "Builtin.Num.Dec.to_u64_wrap", .dec_to_u64_trunc },
        .{ "dec_to_u64_try_unsafe", .dec_to_u64_try_unsafe },
        .{ "Builtin.Num.Dec.to_u128_wrap", .dec_to_u128_trunc },
        .{ "dec_to_u128_try_unsafe", .dec_to_u128_try_unsafe },
        .{ "Builtin.Num.Dec.to_f32_wrap", .dec_to_f32_wrap },
        .{ "dec_to_f32_try_unsafe", .dec_to_f32_try_unsafe },
        .{ "Builtin.Num.Dec.to_f64", .dec_to_f64 },
    }) |entry| {
        try putLowLevel(&low_level_map, env, entry[0], entry[1]);
    }

    // Iterate through all defs and replace matching anno-only defs with low-level implementations
    // NOTE: We copy def indices to a separate list first, because operations inside the loop
    // may reallocate extra_data, which would invalidate any slice taken from it.
    const all_defs_slice = env.store.sliceDefs(env.all_defs);
    var def_indices = std.ArrayList(CIR.Def.Idx).empty;
    defer def_indices.deinit(gpa);
    try def_indices.appendSlice(gpa, all_defs_slice);

    for (def_indices.items) |def_idx| {
        const def = env.store.getDef(def_idx);
        const expr_kind = env.store.exprKind(def.expr);

        // Check if this is an anno-only def (e_anno_only expression)
        if (expr_kind == .e_anno_only and def.annotation != null) {
            // Get the identifier from the pattern
            const pattern = env.store.patternAs(def.pattern, .assign);
            if (pattern != null) {
                const ident = pattern.?.ident;

                // Check if this identifier matches a low-level operation
                const entry = low_level_map.fetchRemove(ident) orelse {
                    if (isIntrinsicAnnotation(env, ident)) continue;
                    return error.UnsupportedBuiltinAnnotationOnly;
                };
                const low_level_op = entry.value;

                // Get the number of parameters from the type annotation
                // The annotation must be a function type for low-level operations
                const annotation = env.store.getAnnotation(def.annotation.?);
                const type_anno = env.store.getTypeAnno(annotation.anno);
                if (type_anno != .@"fn") return error.BuiltinLowLevelAnnotationMustBeFunction;
                const num_params: u32 = type_anno.@"fn".args.span.len;

                // Create parameter patterns for the lambda
                const patterns_start = env.store.scratchTop("patterns");
                var i: u32 = 0;
                while (i < num_params) : (i += 1) {
                    const arg_name = try scratchFmt(&name_scratch, gpa, "_arg{d}", .{i});
                    const arg_ident = env.common.findIdent(arg_name) orelse try env.common.insertIdent(gpa, base.Ident.for_text(arg_name));
                    const arg_pattern_idx = try env.addPattern(.{ .assign = .{ .ident = arg_ident } }, base.Region.zero());
                    try env.store.scratch.?.patterns.append(arg_pattern_idx);
                }
                const args_span = try env.store.patternSpanFrom(patterns_start);

                // Create e_lookup_local expressions for each parameter
                const exprs_start = env.store.scratchExprTop();
                const param_patterns = env.store.slicePatterns(args_span);
                for (param_patterns) |pat_idx| {
                    const lookup_idx = try env.addExpr(.{ .e_lookup_local = .{
                        .pattern_idx = pat_idx,
                    } }, base.Region.zero());
                    try env.store.addScratchExpr(lookup_idx);
                }
                const lookup_span = try env.store.exprSpanFrom(exprs_start);

                // Create e_run_low_level body expression
                const body_idx = try env.addExpr(.{ .e_run_low_level = .{
                    .op = low_level_op,
                    .args = lookup_span,
                } }, base.Region.zero());

                // Create e_lambda expression wrapping the low-level body
                const expr_idx = try env.addExpr(.{ .e_lambda = .{
                    .args = args_span,
                    .body = body_idx,
                } }, base.Region.zero());

                // Now replace the e_anno_only expression with the e_lambda
                try env.setTopLevelDefExpr(def_idx, expr_idx);

                // Track this replaced def index
                try new_def_indices.append(gpa, def_idx);
                if (env.provided_low_level_defs.items().len > 0) {
                    const previous = env.provided_low_level_defs.items()[env.provided_low_level_defs.items().len - 1];
                    std.debug.assert(previous.def_idx < @backingInt(def_idx));
                }
                _ = try env.provided_low_level_defs.append(gpa, .{
                    .def_idx = @backingInt(def_idx),
                    .op = low_level_op,
                    ._padding = 0,
                });
            }
        }
    }

    // Verify all low-level operations were found in the builtins
    if (low_level_map.count() > 0) {
        return error.LowLevelOperationsNotFound;
    }

    return new_def_indices;
}

test "intrinsic call-site protocol classifies every intrinsic" {
    try std.testing.expectEqual(@as(?u8, null), IntrinsicId.str_inspect.callsiteArity());
    try std.testing.expectEqual(@as(?u8, null), IntrinsicId.structural_eq.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 2), IntrinsicId.parse_tag_union.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 2), IntrinsicId.field_names_rename_fields.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 1), IntrinsicId.field_names_shortest_name.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 1), IntrinsicId.field_names_longest_name.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 1), IntrinsicId.field_names_iter.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 2), IntrinsicId.field_names_for_size.callsiteArity());
    try std.testing.expectEqual(@as(?u8, 1), IntrinsicId.field_name.callsiteArity());
}
