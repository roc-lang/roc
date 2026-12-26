//! How the LLVM backend represents each local of one procedure.
//!
//! A local whose layout has a scalar LLVM type (a Bool, an integer, a float,
//! a Dec, or a SIMD vector) and whose every operand position the emitter reads
//! and writes through value helpers lives as LLVM SSA values instead of a
//! stack slot. Every other local keeps its addressable entry-block slot: its
//! layout has no scalar carrier, or some statement, call boundary, or builtin
//! needs its address. `Rep` records the choice.
//!
//! An SSA local is either `dominating` or `merged`. A dominating local has one
//! definition (a statement's write, or the prologue's for a parameter no
//! statement writes) that dominates every read: no path reaches a read without
//! passing the definition, which `lir.StackPlan` liveness proves by the local
//! not being live on entry to the procedure. Its value is recorded once and
//! read everywhere. Every other SSA local is merged: its current definition
//! depends on the path taken, so each control-flow merge point at which it is
//! live on entry receives a phi. The merge points are exactly the blocks the
//! emitter shares between several incoming edges: a join's body, entered by
//! the join's jumps, and a statement reached by more than one edge.
//!
//! The plan consumes only explicit LIR: statements and their operands, layouts,
//! join declarations, the emitter's shared-statement counts, and the callee
//! ABI placements the caller supplies. It is computed per procedure immediately
//! before that procedure's body is emitted and is invalid after it; the
//! store-indexed representation column is reset from the procedure's own local
//! inventory, so sibling specializations that reuse a `LocalId` never observe
//! each other's representations.
const std = @import("std");
const lir = @import("lir");

const Allocator = std.mem.Allocator;
const CFStmtId = lir.CFStmtId;
const LocalId = lir.LocalId;
const LocalSpan = lir.LocalSpan;
const LirStore = lir.LirStore;
const LowLevel = lir.LowLevel;
const GuardedList = LirStore.GuardedList;
const StackPlan = lir.StackPlan;
const numeric_conversion = @import("base").numeric_conversion;
const Self = @This();

/// A local's representation in the procedure being emitted.
pub const Rep = enum(u8) {
    /// An addressable entry-block slot.
    memory,
    /// SSA values; the single definition dominates every read.
    dominating,
    /// SSA values; merge points where the local is live get phis.
    merged,
};

/// A memory value can name an immutable byte range in another local instead
/// of owning another slot. Offsets come only from committed LIR layouts.
pub const View = struct { source: LocalId, offset: u32 };
/// Where a record or tag construction stores one operand: record field
/// `field` (its original index), or the payload of the tag whose
/// discriminant is `payload`.
pub const Construction = union(enum) { field: u32, payload: u32 };
/// One element of a list literal: element `index` of the `assign_list` `list`.
pub const ListElement = struct { list: CFStmtId, index: u32 };
/// The storage used by a memory local in the current procedure. A `view`'s
/// definition writes nothing: it names bytes its owner already holds. A
/// `part` is an operand of a record or tag construction whose own definition
/// writes its bytes where the construction stores them, inside the storage
/// owner, so the construction leaves them in place instead of copying them;
/// an operand placed in the caller's result storage may have many
/// definitions, every one of which writes it there.
/// A `carried` local is the value of a whole-value write into another local
/// (a `set_local`, such as a join parameter's initialization) whose every
/// definition writes the whole of that local's storage, so the write copies
/// nothing.
/// A `result` local lives in the caller's result storage: its definition
/// writes the procedure's result where the caller reads it, so the `ret`
/// that returns it copies nothing.
/// An `element` local lives in the allocation of the list literal that holds
/// it, which begins before the element's bytes are first written, so the
/// literal's statement leaves the element in place instead of copying it.
pub const Place = union(enum) { slot, parameter, result, element: ListElement, view: View, part: View, carried: View };

/// How the emitter accesses one operand.
pub const Access = enum {
    /// Only through the representation-agnostic value helpers.
    value,
    /// Through the address of the local's slot.
    address,
};

/// The operand accesses of one low-level operation's emitter.
const OpAccess = struct {
    /// Bit `i` is set when argument `i` is accessed by value.
    value_args: u64 = 0,
    value_target: bool = false,

    const all_values: OpAccess = .{ .value_args = std.math.maxInt(u64), .value_target = true };

    fn args(mask: u64, value_target: bool) OpAccess {
        return .{ .value_args = mask, .value_target = value_target };
    }

    pub fn arg(self: OpAccess, index: usize) Access {
        if (index >= 64) return .address;
        return if ((self.value_args >> @intCast(index)) & 1 != 0) .value else .address;
    }

    pub fn target(self: OpAccess) Access {
        return if (self.value_target) .value else .address;
    }
};

/// How the emitter accesses the operands of `op`. Each listed operation's
/// emitter reaches the listed operands only through the value helpers; every
/// other operand of every operation is read and written through its address,
/// which is what the remaining emitters (and the builtins they call with
/// pointers) require.
fn lowLevelAccess(op: LowLevel) OpAccess {
    if (numeric_conversion.getConversionSpec(op)) |spec| {
        // The wrapping float-to-integer builtin writes its result through a
        // pointer to the target.
        if (spec.src.class() == .float and spec.dst.class() == .int and spec.mode == .trunc) return OpAccess.args(1, false);
        return .all_values;
    }
    return switch (op) {
        .bool_not,
        .bool_likely,
        .num_is_eq,
        .num_is_gt,
        .num_is_gte,
        .num_is_lt,
        .num_is_lte,
        .compare,
        .num_int_add_wrap,
        .num_int_add_crash_on_overflow,
        .num_int_add_overflows,
        .num_int_add_proven_cannot_overflow,
        .num_int_sub_wrap,
        .num_int_sub_crash_on_overflow,
        .num_int_sub_overflows,
        .num_int_sub_proven_cannot_overflow,
        .num_int_mul_wrap,
        .num_int_mul_crash_on_overflow,
        .num_int_mul_overflows,
        .num_int_mul_proven_cannot_overflow,
        .u128_mul_high,
        .num_float_add,
        .num_float_sub,
        .num_float_mul,
        .dec_mul,
        .dec_mul_saturated,
        .num_div_by,
        .num_div_by_checked,
        .num_div_trunc_by,
        .num_div_trunc_by_checked,
        .num_rem_by,
        .num_rem_by_checked,
        .num_mod_by,
        .num_mod_by_checked,
        .num_shift_left_by,
        .num_shift_right_by,
        .num_shift_right_zf_by,
        .num_bitwise_and,
        .num_bitwise_or,
        .num_bitwise_xor,
        .num_bitwise_not,
        .num_count_one_bits,
        .num_count_leading_zero_bits,
        .num_count_trailing_zero_bits,
        .num_negate,
        .num_negate_checked,
        .num_abs,
        .num_abs_checked,
        .num_abs_diff,
        .num_pow,
        .num_atan2,
        .num_sqrt,
        .num_sin,
        .num_cos,
        .num_tan,
        .num_asin,
        .num_acos,
        .num_atan,
        .num_floor,
        .num_ceiling,
        .f32_to_bits,
        .f32_from_bits,
        .f64_to_bits,
        .f64_from_bits,
        .dec_from_attos,
        .dec_to_attos,
        .simd_splat,
        .simd_get_lane_unchecked,
        .simd_with_lane_unchecked,
        .simd_to_u128_bits,
        .simd_from_u128_bits,
        .simd_add_wrap,
        .simd_sub_wrap,
        .simd_add_sat,
        .simd_sub_sat,
        .simd_neg_wrap,
        .simd_abs_wrap,
        .simd_min,
        .simd_max,
        .simd_abs_diff,
        .simd_avg_rounded,
        .simd_mul_wrap,
        .simd_mul_high,
        .simd_mul_q15_sat,
        .simd_mul_wide_lo,
        .simd_mul_wide_hi,
        .simd_dot_pairs,
        .simd_dot_pairs_sat,
        .simd_sad,
        .simd_and,
        .simd_or,
        .simd_xor,
        .simd_not,
        .simd_bit_select,
        .simd_eq_lanes,
        .simd_gt_lanes,
        .simd_gte_lanes,
        .simd_bitmask,
        .simd_shl_wrap,
        .simd_shr_wrap,
        .simd_shr_zf_wrap,
        .simd_shr_rounded,
        .simd_interleave_lo,
        .simd_interleave_hi,
        .simd_even_lanes,
        .simd_odd_lanes,
        .simd_reverse_lanes,
        .simd_table_lookup,
        .simd_concat_shift_bytes,
        .simd_widen_lo,
        .simd_widen_hi,
        .simd_pairwise_add_widen,
        .simd_narrow_wrap,
        .simd_narrow_sat,
        .simd_sum_lanes,
        .simd_sum_lanes_wrap,
        .simd_clmul_lo,
        .simd_clmul_hi,
        => .all_values,
        // (list, index): the element loads from the list's bytes.
        .list_get_unsafe => OpAccess.args(0b10, true),
        // (bytes, index)
        .num_from_le_bytes_unchecked, .simd_load_16_unchecked => OpAccess.args(0b10, true),
        // (list, index)
        .list_prefetch => OpAccess.args(0b10, false),
        // (list, i, j)
        .list_swap => OpAccess.args(0b110, false),
        // (list, index, element): the builtin takes the element's address.
        .list_set, .list_set_in_place_unsafe, .list_replace_unsafe => OpAccess.args(0b010, false),
        // (list, element): the element's bytes are stored after the last.
        .list_append_unsafe => OpAccess.args(0b10, false),
        // (list, length): the list's words are copied, then its length set.
        .list_set_len_unsafe => OpAccess.args(0b10, false),
        .list_len, .list_capacity => OpAccess.args(0, true),
        // (vector, list, index)
        .simd_store_16_unchecked => OpAccess.args(0b101, false),
        // (vector, list)
        .simd_append_16 => OpAccess.args(0b01, false),
        .str_is_eq,
        .str_static_small_word_caseless_eq,
        .str_concat,
        .str_append,
        .str_contains,
        .str_trim,
        .str_trim_start,
        .str_trim_end,
        .str_caseless_ascii_equals,
        .str_with_ascii_lowercased,
        .str_with_ascii_uppercased,
        .str_starts_with,
        .str_ends_with,
        .str_repeat,
        .str_drop_prefix,
        .str_drop_prefix_caseless_ascii,
        .str_drop_suffix,
        .str_split_first,
        .str_split_last,
        .str_count_utf8_bytes,
        .str_get_utf8_byte_unsafe,
        .str_substring_unsafe,
        .str_with_capacity,
        .str_reserve,
        .str_reserve_for_append,
        .str_release_excess_capacity,
        .str_to_utf8,
        .str_from_utf8_lossy,
        .str_from_utf8_validated,
        .str_from_utf16_le_short,
        .str_from_utf16_be_short,
        .str_from_utf32_le_short,
        .str_from_utf32_be_short,
        .str_from_utf8,
        .str_split_on,
        .str_join_with,
        .str_from_parts,
        .str_from_parts_borrowed,
        .str_inspect,
        .u8_to_str,
        .i8_to_str,
        .u16_to_str,
        .i16_to_str,
        .u32_to_str,
        .i32_to_str,
        .u64_to_str,
        .i64_to_str,
        .u128_to_str,
        .i128_to_str,
        .dec_to_str,
        .f32_to_str,
        .f64_to_str,
        .list_prefetched,
        .list_concat,
        .list_append_range_within,
        .list_copy_range_within,
        .list_append_range_within_unsafe,
        .list_append_sublist,
        .list_append_le_bytes,
        .list_append_le_bytes_unsafe,
        .list_slack_unique,
        .list_owned_unique,
        .list_with_capacity,
        .list_drop_at,
        .list_sublist,
        .list_sublist_borrowed,
        .list_prepend,
        .list_reverse,
        .list_reserve,
        .list_reserve_for_append,
        .list_release_excess_capacity,
        .list_clear,
        .list_map_prepare_reuse,
        .list_map_can_reuse,
        .list_map_cast_unsafe,
        .list_map_extract_unsafe,
        .list_move_out_unsafe,
        .list_map_write_unsafe,
        .list_item_size_at_most,
        .dict_pseudo_seed,
        .hasher_finish,
        .hasher_write_bool,
        .hasher_write_u8,
        .hasher_write_u16,
        .hasher_write_u32,
        .hasher_write_u64,
        .hasher_write_u128,
        .hasher_write_i8,
        .hasher_write_i16,
        .hasher_write_i32,
        .hasher_write_i64,
        .hasher_write_i128,
        .hasher_write_f32,
        .hasher_write_f64,
        .hasher_write_dec,
        .hasher_write_bytes,
        .hasher_write_str,
        .crypto_sha256_hash_bytes,
        .crypto_sha256_hasher_empty,
        .crypto_sha256_hasher_write,
        .crypto_sha256_hasher_finish,
        .crypto_blake3_hash_bytes,
        .crypto_blake3_hasher_empty,
        .crypto_blake3_hasher_write,
        .crypto_blake3_hasher_finish,
        .crypto_digest_is_eq,
        .num_plus,
        .num_minus,
        .num_times,
        .u8_from_str,
        .i8_from_str,
        .u16_from_str,
        .i16_from_str,
        .u32_from_str,
        .i32_from_str,
        .u64_from_str,
        .i64_from_str,
        .u128_from_str,
        .i128_from_str,
        .dec_from_str,
        .f32_from_str,
        .f64_from_str,
        .u8_from_str_prefix,
        .u8_from_utf8_prefix,
        .i8_from_str_prefix,
        .i8_from_utf8_prefix,
        .u16_from_str_prefix,
        .u16_from_utf8_prefix,
        .i16_from_str_prefix,
        .i16_from_utf8_prefix,
        .u32_from_str_prefix,
        .u32_from_utf8_prefix,
        .i32_from_str_prefix,
        .i32_from_utf8_prefix,
        .u64_from_str_prefix,
        .u64_from_utf8_prefix,
        .i64_from_str_prefix,
        .i64_from_utf8_prefix,
        .u128_from_str_prefix,
        .u128_from_utf8_prefix,
        .i128_from_str_prefix,
        .i128_from_utf8_prefix,
        .dec_from_str_prefix,
        .dec_from_utf8_prefix,
        .f32_from_str_prefix,
        .f32_from_utf8_prefix,
        .f64_from_str_prefix,
        .f64_from_utf8_prefix,
        .u8_to_i8_wrap,
        .u8_to_i8_try,
        .u8_to_i16,
        .u8_to_i32,
        .u8_to_i64,
        .u8_to_i128,
        .u8_to_u16,
        .u8_to_u32,
        .u8_to_u64,
        .u8_to_u128,
        .u8_to_f32,
        .u8_to_f64,
        .u8_to_dec,
        .i8_to_i16,
        .i8_to_i32,
        .i8_to_i64,
        .i8_to_i128,
        .i8_to_u8_wrap,
        .i8_to_u8_try,
        .i8_to_u16_wrap,
        .i8_to_u16_try,
        .i8_to_u32_wrap,
        .i8_to_u32_try,
        .i8_to_u64_wrap,
        .i8_to_u64_try,
        .i8_to_u128_wrap,
        .i8_to_u128_try,
        .i8_to_f32,
        .i8_to_f64,
        .i8_to_dec,
        .u16_to_i8_wrap,
        .u16_to_i8_try,
        .u16_to_i16_wrap,
        .u16_to_i16_try,
        .u16_to_i32,
        .u16_to_i64,
        .u16_to_i128,
        .u16_to_u8_wrap,
        .u16_to_u8_try,
        .u16_to_u32,
        .u16_to_u64,
        .u16_to_u128,
        .u16_to_f32,
        .u16_to_f64,
        .u16_to_dec,
        .i16_to_i8_wrap,
        .i16_to_i8_try,
        .i16_to_i32,
        .i16_to_i64,
        .i16_to_i128,
        .i16_to_u8_wrap,
        .i16_to_u8_try,
        .i16_to_u16_wrap,
        .i16_to_u16_try,
        .i16_to_u32_wrap,
        .i16_to_u32_try,
        .i16_to_u64_wrap,
        .i16_to_u64_try,
        .i16_to_u128_wrap,
        .i16_to_u128_try,
        .i16_to_f32,
        .i16_to_f64,
        .i16_to_dec,
        .u32_to_i8_wrap,
        .u32_to_i8_try,
        .u32_to_i16_wrap,
        .u32_to_i16_try,
        .u32_to_i32_wrap,
        .u32_to_i32_try,
        .u32_to_i64,
        .u32_to_i128,
        .u32_to_u8_wrap,
        .u32_to_u8_try,
        .u32_to_u16_wrap,
        .u32_to_u16_try,
        .u32_to_u64,
        .u32_to_u128,
        .u32_to_f32,
        .u32_to_f64,
        .u32_to_dec,
        .i32_to_i8_wrap,
        .i32_to_i8_try,
        .i32_to_i16_wrap,
        .i32_to_i16_try,
        .i32_to_i64,
        .i32_to_i128,
        .i32_to_u8_wrap,
        .i32_to_u8_try,
        .i32_to_u16_wrap,
        .i32_to_u16_try,
        .i32_to_u32_wrap,
        .i32_to_u32_try,
        .i32_to_u64_wrap,
        .i32_to_u64_try,
        .i32_to_u128_wrap,
        .i32_to_u128_try,
        .i32_to_f32,
        .i32_to_f64,
        .i32_to_dec,
        .u64_to_i8_wrap,
        .u64_to_i8_try,
        .u64_to_i16_wrap,
        .u64_to_i16_try,
        .u64_to_i32_wrap,
        .u64_to_i32_try,
        .u64_to_i64_wrap,
        .u64_to_i64_try,
        .u64_to_i128,
        .u64_to_u8_wrap,
        .u64_to_u8_try,
        .u64_to_u16_wrap,
        .u64_to_u16_try,
        .u64_to_u32_wrap,
        .u64_to_u32_try,
        .u64_to_u128,
        .u64_to_f32,
        .u64_to_f64,
        .u64_to_dec,
        .i64_to_i8_wrap,
        .i64_to_i8_try,
        .i64_to_i16_wrap,
        .i64_to_i16_try,
        .i64_to_i32_wrap,
        .i64_to_i32_try,
        .i64_to_i128,
        .i64_to_u8_wrap,
        .i64_to_u8_try,
        .i64_to_u16_wrap,
        .i64_to_u16_try,
        .i64_to_u32_wrap,
        .i64_to_u32_try,
        .i64_to_u64_wrap,
        .i64_to_u64_try,
        .i64_to_u128_wrap,
        .i64_to_u128_try,
        .i64_to_f32,
        .i64_to_f64,
        .i64_to_dec,
        .u128_to_i8_wrap,
        .u128_to_i8_try,
        .u128_to_i16_wrap,
        .u128_to_i16_try,
        .u128_to_i32_wrap,
        .u128_to_i32_try,
        .u128_to_i64_wrap,
        .u128_to_i64_try,
        .u128_to_i128_wrap,
        .u128_to_i128_try,
        .u128_to_u8_wrap,
        .u128_to_u8_try,
        .u128_to_u16_wrap,
        .u128_to_u16_try,
        .u128_to_u32_wrap,
        .u128_to_u32_try,
        .u128_to_u64_wrap,
        .u128_to_u64_try,
        .u128_to_f32,
        .u128_to_f64,
        .u128_to_dec_try_unsafe,
        .i128_to_i8_wrap,
        .i128_to_i8_try,
        .i128_to_i16_wrap,
        .i128_to_i16_try,
        .i128_to_i32_wrap,
        .i128_to_i32_try,
        .i128_to_i64_wrap,
        .i128_to_i64_try,
        .i128_to_u8_wrap,
        .i128_to_u8_try,
        .i128_to_u16_wrap,
        .i128_to_u16_try,
        .i128_to_u32_wrap,
        .i128_to_u32_try,
        .i128_to_u64_wrap,
        .i128_to_u64_try,
        .i128_to_u128_wrap,
        .i128_to_u128_try,
        .i128_to_f32,
        .i128_to_f64,
        .i128_to_dec_try_unsafe,
        .f32_to_i8_trunc,
        .f32_to_i8_try_unsafe,
        .f32_to_i16_trunc,
        .f32_to_i16_try_unsafe,
        .f32_to_i32_trunc,
        .f32_to_i32_try_unsafe,
        .f32_to_i64_trunc,
        .f32_to_i64_try_unsafe,
        .f32_to_i128_trunc,
        .f32_to_i128_try_unsafe,
        .f32_to_u8_trunc,
        .f32_to_u8_try_unsafe,
        .f32_to_u16_trunc,
        .f32_to_u16_try_unsafe,
        .f32_to_u32_trunc,
        .f32_to_u32_try_unsafe,
        .f32_to_u64_trunc,
        .f32_to_u64_try_unsafe,
        .f32_to_u128_trunc,
        .f32_to_u128_try_unsafe,
        .f32_to_f64,
        .f64_to_i8_trunc,
        .f64_to_i8_try_unsafe,
        .f64_to_i16_trunc,
        .f64_to_i16_try_unsafe,
        .f64_to_i32_trunc,
        .f64_to_i32_try_unsafe,
        .f64_to_i64_trunc,
        .f64_to_i64_try_unsafe,
        .f64_to_i128_trunc,
        .f64_to_i128_try_unsafe,
        .f64_to_u8_trunc,
        .f64_to_u8_try_unsafe,
        .f64_to_u16_trunc,
        .f64_to_u16_try_unsafe,
        .f64_to_u32_trunc,
        .f64_to_u32_try_unsafe,
        .f64_to_u64_trunc,
        .f64_to_u64_try_unsafe,
        .f64_to_u128_trunc,
        .f64_to_u128_try_unsafe,
        .f64_to_f32_wrap,
        .f64_to_f32_try_unsafe,
        .dec_to_i8_trunc,
        .dec_to_i8_try_unsafe,
        .dec_to_i16_trunc,
        .dec_to_i16_try_unsafe,
        .dec_to_i32_trunc,
        .dec_to_i32_try_unsafe,
        .dec_to_i64_trunc,
        .dec_to_i64_try_unsafe,
        .dec_to_i128_trunc,
        .dec_to_u8_trunc,
        .dec_to_u8_try_unsafe,
        .dec_to_u16_trunc,
        .dec_to_u16_try_unsafe,
        .dec_to_u32_trunc,
        .dec_to_u32_try_unsafe,
        .dec_to_u64_trunc,
        .dec_to_u64_try_unsafe,
        .dec_to_u128_trunc,
        .dec_to_u128_try_unsafe,
        .dec_to_f32_wrap,
        .dec_to_f32_try_unsafe,
        .dec_to_f64,
        .box_box,
        .box_unbox,
        .box_unbox_borrowed,
        .box_prepare_update,
        .erased_capture_load,
        .erased_capture_load_borrowed,
        .erased_capture_take,
        .ptr_alloca,
        .box_alloc_zeroed,
        .ptr_store,
        .ptr_load,
        .ptr_cast,
        .frame_stack_enter,
        .frame_stack_leave,
        .frame_push,
        .frame_top,
        .frame_pop,
        .frame_set_resume,
        .frame_resume,
        .ptr_field,
        .crash,
        => .{},
    };
}

/// An operand of a direct call: one of its arguments, or its result.
pub const CallOperand = union(enum) {
    result,
    arg: usize,
};

/// One merge point's merged locals that are live on entry to it.
pub const Merge = struct { start: u32, len: u32 };

allocator: Allocator,
indexes: StackPlan.Indexes,
/// Each local's representation, by local id. Rows outside the current
/// procedure's inventory hold `.memory`.
reps: std.ArrayList(Rep) = .empty,
places: std.ArrayList(Place) = .empty,
inventory: std.ArrayList(LocalId) = .empty,
view_states: std.ArrayList(ViewState) = .empty,
view_work: std.ArrayList(LocalId) = .empty,
/// Locals taking part in deferred string-match captures, which the emitter
/// materializes outside the statements that LIR says access them.
deferred: std.AutoHashMapUnmanaged(u32, void) = .empty,
/// The metadata of the procedure's dynamic locals, which the emitter reads
/// at every access of those locals.
dyn_metadata: lir.DynMetadata = .empty,
/// Whole-value copies between locals, as (source, target).
copies: std.ArrayList([2]LocalId) = .empty,
/// The statement of each entry of `copies`.
copy_stmts: std.ArrayList(CFStmtId) = .empty,
/// By stack-plan node, the index in `copies` of the copy it plans; filled
/// only while carried values are placed.
copy_nodes: std.AutoHashMapUnmanaged(u32, u32) = .empty,
/// Construction operands the emitter could define in place, in walk order.
part_candidates: std.ArrayList(PartCandidate) = .empty,
/// Whole-value writes whose value could live in its target's storage, in
/// walk order.
carry_candidates: std.ArrayList(CarryCandidate) = .empty,
/// List literal elements that could be defined in the list's allocation, in
/// walk order.
element_candidates: std.ArrayList(ElementCandidate) = .empty,
/// Storage owners whose whole group was checked as a list element's, so each
/// group is walked at most once.
element_owners: std.AutoHashMapUnmanaged(u32, void) = .empty,
/// By stack-plan node, the owner placed in a list's allocation whose bytes
/// that node writes first; filled only while elements are placed.
element_nodes: std.AutoHashMapUnmanaged(u32, LocalId) = .empty,
/// By statement, the owner placed in a list's allocation whose bytes the
/// statement writes first.
element_starts: std.AutoHashMapUnmanaged(u32, LocalId) = .empty,
/// The stack-plan nodes that can reach the host, in position order; filled
/// only while elements are placed.
host_nodes: std.ArrayList(u32) = .empty,
/// Locals whose definition the procedure's `ret` of them follows directly,
/// which may live in the caller's result storage.
result_candidates: std.ArrayList(LocalId) = .empty,
/// The statements that may write the caller's result storage without
/// defining a local placed there, in walk order.
result_writes: std.ArrayList(ResultWrite) = .empty,
/// The most parts any `str_from_parts` of the procedure concatenates.
max_str_parts: u32 = 0,
/// By local id, the next member of its storage owner's group, or
/// `no_member`. Meaningful only for a procedure with part, carry or element
/// candidates.
group_next: std.ArrayList(u32) = .empty,
/// By storage owner, the last member of its group.
group_tail: std.ArrayList(u32) = .empty,
/// By storage owner, the part whose definition writes the owner first.
group_first: std.AutoHashMapUnmanaged(u32, LocalId) = .empty,
/// Parts whose definitions are the first writes of their owners' bytes.
first_parts: std.AutoHashMapUnmanaged(u32, void) = .empty,
/// Whether some operand of the current procedure needs the local's address,
/// by local id. Cleared from the procedure's inventory.
addressed: std.ArrayList(bool) = .empty,
/// The current procedure's SSA locals.
ssa_locals: std.ArrayList(LocalId) = .empty,
/// By merge-point statement, its span of `merge_locals`.
merges: std.AutoHashMapUnmanaged(u32, Merge) = .empty,
merge_locals: std.ArrayList(LocalId) = .empty,
visited: std.AutoHashMapUnmanaged(u32, void) = .empty,
work: std.ArrayList(CFStmtId) = .empty,
planned: std.ArrayList(CFStmtId) = .empty,
value_accesses: std.ArrayList(ValueAccesses) = .empty,
merge_nodes: std.ArrayList(MergeNode) = .empty,
pairs: std.ArrayList(MergePair) = .empty,
/// The locals that hold one string literal wherever they are read, in the
/// order their definitions were walked. During planning, every local a string
/// literal assignment or a copy of such a local defines.
str_literal_defs: std.ArrayList(StrLiteralDef) = .empty,
/// By local: one more than its index in `str_literal_defs`, or zero.
str_literal_slots: std.ArrayList(u32) = .empty,

const ValueAccesses = struct { start: u32, end: u32, definition: ?u32 = null };

const ViewState = enum { untracked, candidate, pending, visiting, resolved, parameter };
const no_member = std.math.maxInt(u32);
const PartCandidate = struct { target: LocalId, part: LocalId, offset: u32, stmt: CFStmtId };
const CarryCandidate = struct { target: LocalId, value: LocalId };
const ElementCandidate = struct { target: LocalId, value: LocalId, element: ListElement };
/// A statement that writes the caller's result storage other than by defining
/// a local placed there: a `ret` of `returned` (which writes nothing when
/// `returned` is placed there) or a frame-replacing call (`returned` null).
const ResultWrite = struct { stmt: CFStmtId, returned: ?LocalId };

const MergeNode = struct { position: u32, node: u32, stmt: u32 };
const MergePair = struct { stmt: u32, local: LocalId };

/// A local whose one definition assigns a string literal, so every read of
/// it reads that literal.
const StrLiteralDef = struct {
    local: LocalId,
    literal: lir.LIR.StrLiteral,
    /// The local this one copies, for a copy.
    source: ?LocalId,
};

pub fn init(allocator: Allocator) Self {
    return .{ .allocator = allocator, .indexes = StackPlan.Indexes.init(allocator) };
}

pub fn deinit(self: *Self) void {
    self.indexes.deinit();
    self.reps.deinit(self.allocator);
    self.str_literal_defs.deinit(self.allocator);
    self.str_literal_slots.deinit(self.allocator);
    self.places.deinit(self.allocator);
    self.inventory.deinit(self.allocator);
    self.view_states.deinit(self.allocator);
    self.view_work.deinit(self.allocator);
    self.deferred.deinit(self.allocator);
    self.dyn_metadata.deinit(self.allocator);
    self.copies.deinit(self.allocator);
    self.part_candidates.deinit(self.allocator);
    self.carry_candidates.deinit(self.allocator);
    self.element_candidates.deinit(self.allocator);
    self.element_owners.deinit(self.allocator);
    self.element_nodes.deinit(self.allocator);
    self.element_starts.deinit(self.allocator);
    self.host_nodes.deinit(self.allocator);
    self.copy_stmts.deinit(self.allocator);
    self.copy_nodes.deinit(self.allocator);
    self.result_candidates.deinit(self.allocator);
    self.result_writes.deinit(self.allocator);
    self.group_next.deinit(self.allocator);
    self.group_tail.deinit(self.allocator);
    self.group_first.deinit(self.allocator);
    self.first_parts.deinit(self.allocator);
    self.addressed.deinit(self.allocator);
    self.ssa_locals.deinit(self.allocator);
    self.merges.deinit(self.allocator);
    self.merge_locals.deinit(self.allocator);
    self.visited.deinit(self.allocator);
    self.work.deinit(self.allocator);
    self.planned.deinit(self.allocator);
    self.value_accesses.deinit(self.allocator);
    self.merge_nodes.deinit(self.allocator);
    self.pairs.deinit(self.allocator);
}

/// The representation of `local` in the planned procedure.
pub fn rep(self: *const Self, local: LocalId) Rep {
    const raw = @backingInt(local);
    if (raw >= self.reps.items.len) return .memory;
    return self.reps.items[raw];
}

/// The memory location selected for `local`.
pub fn place(self: *const Self, local: LocalId) Place {
    const raw = @backingInt(local);
    return if (raw < self.places.items.len) self.places.items[raw] else .slot;
}

/// The local owning the bytes read through `local`, after view flattening.
pub fn storageRoot(self: *const Self, local: LocalId) LocalId {
    return switch (self.place(local)) {
        .view, .part, .carried => |view| view.source,
        .slot, .parameter, .result, .element => local,
    };
}

/// Where `local`'s bytes start in its `storageRoot`'s.
pub fn storageOffset(self: *const Self, local: LocalId) u32 {
    return switch (self.place(local)) {
        .view, .part, .carried => |view| view.offset,
        .slot, .parameter, .result, .element => 0,
    };
}

/// The owner placed in a list literal's allocation whose bytes `stmt` writes
/// first: from that statement on, its storage group lives there.
pub fn elementStart(self: *const Self, stmt: CFStmtId) ?LocalId {
    return self.element_starts.get(@backingInt(stmt));
}

/// Whether `local`'s bytes are where the list literal of `element` stores
/// that element.
pub fn isListElement(self: *const Self, local: LocalId, element: ListElement) bool {
    return switch (self.place(self.storageRoot(local))) {
        .element => |placed| placed.list == element.list and placed.index == element.index,
        .slot, .parameter, .result => false,
        .view, .part, .carried => unreachable, // a storage root owns its bytes
    };
}

/// The locals sharing the storage of `owner`, itself first. Meaningful only
/// when `owner` is placed in a list literal's allocation.
pub fn storageGroup(self: *const Self, owner: LocalId) GroupIterator {
    return .{ .plan = self, .member = @backingInt(owner) };
}

/// Walks the locals of one storage group (`storageGroup`).
pub const GroupIterator = struct {
    plan: *const Self,
    member: u32,

    /// The group's next local, or null after the last.
    pub fn next(self: *GroupIterator) ?LocalId {
        if (self.member == no_member) return null;
        const local: LocalId = @fromBackingInt(@intCast(self.member));
        self.member = self.plan.group_next.items[self.member];
        return local;
    }
};

/// Whether the emitter writes `local`'s bytes, or reads them, outside the
/// statements LIR says access it, so it neither shares nor lends storage and
/// keeps its slot for the whole activation: it takes part in a deferred
/// string-match capture, which the emitter materializes lazily, or it is
/// metadata of a dynamic local (`lir.DynMetadata`), which every access of
/// that local reads.
pub fn isAccessedOutsideStatements(self: *const Self, local: LocalId) bool {
    return self.deferred.contains(@backingInt(local)) or self.dyn_metadata.contains(local);
}

/// How `local`'s definition writes the bytes of its `storageRoot`, for
/// lifetime solving over storage owners. A view's definition writes none of
/// them. A part's writes its own range: the owner's first part makes the
/// owner's bytes live, and every later part keeps the bytes before it live.
/// A carried value's writes all of them.
pub fn ownerDefinition(self: *const Self, local: LocalId) StackPlan.AliasDefinition {
    return switch (self.place(local)) {
        .part => if (self.first_parts.contains(@backingInt(local))) .writes else .updates,
        .carried => .writes,
        .slot, .parameter, .result, .element, .view => .reads,
    };
}

/// The merged locals live on entry to the merge point `stmt`: a join body or
/// a statement the emitter shares between several incoming edges.
pub fn mergeLocals(self: *const Self, stmt: CFStmtId) []const LocalId {
    const merge = self.merges.get(@backingInt(stmt)) orelse return &.{};
    return self.merge_locals.items[merge.start..][0..merge.len];
}

/// The planned procedure's SSA locals.
pub fn ssaLocals(self: *const Self) []const LocalId {
    return self.ssa_locals.items;
}

/// The string literal `local` holds wherever it is read: its only definition
/// assigns that literal, or copies a local that holds it. Null for a local
/// defined any other way. While the procedure is being planned, it answers
/// for every local some statement defines either way.
pub fn strLiteral(self: *const Self, local: LocalId) ?lir.LIR.StrLiteral {
    const raw = @backingInt(local);
    if (raw >= self.str_literal_slots.items.len) return null;
    const slot = self.str_literal_slots.items[raw];
    return if (slot == 0) null else self.str_literal_defs.items[slot - 1].literal;
}

/// Record that a statement defines `local` as `literal`, directly or by
/// copying `source`.
fn noteStrLiteralDef(self: *Self, local: LocalId, literal: lir.LIR.StrLiteral, source: ?LocalId) Allocator.Error!void {
    const slot = &self.str_literal_slots.items[@backingInt(local)];
    // A second definition disqualifies the local once definitions are counted.
    if (slot.* != 0) return;
    try self.str_literal_defs.append(self.allocator, .{ .local = local, .literal = literal, .source = source });
    slot.* = @intCast(self.str_literal_defs.items.len);
}

/// Forget the planned procedure.
pub fn clear(self: *Self) void {
    for (self.inventory.items) |local| {
        self.places.items[@backingInt(local)] = .slot;
        self.view_states.items[@backingInt(local)] = .untracked;
    }
    self.inventory.clearRetainingCapacity();
    for (self.str_literal_defs.items) |def| self.str_literal_slots.items[@backingInt(def.local)] = 0;
    self.str_literal_defs.clearRetainingCapacity();
    self.deferred.clearRetainingCapacity();
    self.dyn_metadata.clearRetainingCapacity();
    self.copies.clearRetainingCapacity();
    self.copy_stmts.clearRetainingCapacity();
    self.copy_nodes.clearRetainingCapacity();
    self.part_candidates.clearRetainingCapacity();
    self.carry_candidates.clearRetainingCapacity();
    self.element_candidates.clearRetainingCapacity();
    self.element_owners.clearRetainingCapacity();
    self.element_nodes.clearRetainingCapacity();
    self.element_starts.clearRetainingCapacity();
    self.host_nodes.clearRetainingCapacity();
    self.result_candidates.clearRetainingCapacity();
    self.result_writes.clearRetainingCapacity();
    self.max_str_parts = 0;
    self.group_first.clearRetainingCapacity();
    self.first_parts.clearRetainingCapacity();
    for (self.ssa_locals.items) |local| self.reps.items[@backingInt(local)] = .memory;
    self.ssa_locals.clearRetainingCapacity();
    self.merges.clearRetainingCapacity();
    self.merge_locals.clearRetainingCapacity();
}

/// Plan the representations of the procedure whose parameters are `params`,
/// whose other locals are `frame_locals`, and whose body is rooted at `root`.
///
/// `ops` supplies the facts the plan consumes from the emitter's contracts:
/// `isCandidate(local)` (the layout has a scalar carrier), `paramAccess(index)`
/// (how the prologue binds parameter `index`), `callAccess(call, operand)`
/// (how a direct call passes argument `operand.arg` or receives its result),
/// `isShared(stmt)` (the emitter enters `stmt` through a shared block),
/// `borrowParam(index)` (the ABI supplies stable parameter storage),
/// `memoryView(assign)` (the committed byte range of an aggregate alias),
/// `partOffset(target, operand, construction)` (where a record or tag
/// construction stores one operand in its target's own slot),
/// `carries(target, value)` (a whole-value write of `value` into `target`
/// copies exactly `target`'s storage), `slotSize(local)` (the bytes of a
/// memory local's storage), `storesElement(list, local)` (a list literal
/// `list` stores exactly `local`'s storage as an element),
/// `reachesHost(stmt)` (executing `stmt` can reach the host other than
/// through its allocator, so no allocation moves across it), `returnAccess()`
/// (how a `ret` reads its value), and `resultStorage(local)` (the procedure
/// writes its result through the caller's result pointer, in `local`'s
/// layout).
pub fn plan(
    self: *Self,
    store: *const LirStore,
    params: LocalSpan,
    frame_locals: LocalSpan,
    root: CFStmtId,
    ops: anytype,
) Allocator.Error!void {
    self.clear();
    const local_count = store.localCount();
    if (self.reps.items.len < local_count) {
        const old_len = self.reps.items.len;
        try self.reps.resize(self.allocator, local_count);
        @memset(self.reps.items[old_len..], .memory);
        try self.addressed.resize(self.allocator, local_count);
        @memset(self.addressed.items[old_len..], false);
    }
    if (self.str_literal_slots.items.len < local_count) {
        const old_len = self.str_literal_slots.items.len;
        try self.str_literal_slots.resize(self.allocator, local_count);
        @memset(self.str_literal_slots.items[old_len..], 0);
    }
    if (self.places.items.len < local_count) {
        const old_len = self.places.items.len;
        try self.places.resize(self.allocator, local_count);
        @memset(self.places.items[old_len..], .slot);
    }
    if (self.view_states.items.len < local_count) {
        const old_len = self.view_states.items.len;
        try self.view_states.resize(self.allocator, local_count);
        @memset(self.view_states.items[old_len..], .untracked);
    }
    const param_locals = store.getLocalSpan(params);
    const frame = store.getLocalSpan(frame_locals);
    defer {
        for (0..param_locals.len) |i| self.addressed.items[@backingInt(GuardedList.at(param_locals, i))] = false;
        for (0..frame.len) |i| self.addressed.items[@backingInt(GuardedList.at(frame, i))] = false;
    }

    // Record the complete reset inventory before changing any per-local
    // columns, including when a later allocation fails.
    try self.inventory.ensureTotalCapacity(self.allocator, param_locals.len + frame.len);
    for ([_]@TypeOf(frame){ param_locals, frame }) |locals| {
        for (0..locals.len) |i| self.inventory.appendAssumeCapacity(GuardedList.at(locals, i));
    }

    // Operands the emitter reaches through an address.
    for (0..param_locals.len) |i| {
        if (ops.borrowParam(i)) self.view_states.items[@backingInt(GuardedList.at(param_locals, i))] = .candidate;
        if (ops.paramAccess(i) == .address) self.addressed.items[@backingInt(GuardedList.at(param_locals, i))] = true;
    }
    self.visited.clearRetainingCapacity();
    self.work.clearRetainingCapacity();
    try self.work.append(self.allocator, root);
    while (self.work.pop()) |id| {
        if ((try self.visited.getOrPut(self.allocator, @backingInt(id))).found_existing) continue;
        const stmt = store.getCFStmt(id);
        self.noteAddressedOperands(store, stmt, ops);
        if (returnedDefinition(store, stmt)) |target| if (ops.resultStorage(target)) {
            self.view_states.items[@backingInt(target)] = .candidate;
            try self.result_candidates.append(self.allocator, target);
        };
        switch (stmt) {
            .assign_ref => |assign| {
                if (ops.memoryView(assign)) |view| {
                    self.view_states.items[@backingInt(assign.target)] = .candidate;
                    self.view_states.items[@backingInt(view.source)] = .candidate;
                }
                switch (assign.op.kind) {
                    .local, .list_reinterpret, .nominal => try self.noteCopy(id, assign.op.source, assign.target),
                    .discriminant, .field, .tag_payload, .tag_payload_struct => {},
                }
                // Only a copy walked after its source's definition is
                // recorded.
                if (assign.op.kind == .local) {
                    if (self.strLiteral(assign.op.source)) |literal| try self.noteStrLiteralDef(assign.target, literal, assign.op.source);
                }
            },
            .set_local => |assign| {
                try self.noteCopy(id, assign.value, assign.target);
                if (assign.value != assign.target and ops.carries(assign.target, assign.value)) {
                    self.view_states.items[@backingInt(assign.target)] = .candidate;
                    self.view_states.items[@backingInt(assign.value)] = .candidate;
                    try self.carry_candidates.append(self.allocator, .{ .target = assign.target, .value = assign.value });
                }
            },
            .str_match => |s| try self.noteDeferredCaptures(store, s.source, store.stmtRow(s.data).steps),
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| try self.noteDeferredCaptures(store, s.source, GuardedList.at(arms, i).steps);
            },
            .assign_low_level => |assign| if (assign.op == .str_from_parts or assign.op == .str_from_parts_borrowed) {
                self.max_str_parts = @max(self.max_str_parts, @as(u32, @intCast(assign.args.len)));
            },
            .assign_struct => |assign| {
                const fields = store.getLocalSpan(assign.fields);
                for (0..fields.len) |i| {
                    try self.notePartCandidate(id, assign.target, GuardedList.at(fields, i), .{ .field = @intCast(i) }, ops);
                }
            },
            .assign_tag => |assign| if (assign.payload) |payload| {
                try self.notePartCandidate(id, assign.target, payload, .{ .payload = assign.discriminant }, ops);
            },
            .assign_list => |assign| {
                const elems = store.getLocalSpan(assign.elems);
                for (0..elems.len) |i| {
                    const elem = GuardedList.at(elems, i);
                    if (!ops.storesElement(assign.target, elem)) continue;
                    self.view_states.items[@backingInt(elem)] = .candidate;
                    try self.element_candidates.append(self.allocator, .{ .target = assign.target, .value = elem, .element = .{ .list = id, .index = @intCast(i) } });
                }
            },
            .assign_literal => |assign| switch (assign.value) {
                .str_literal => |literal| try self.noteStrLiteralDef(assign.target, literal, null),
                .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .static_data, .bytes_literal, .proc_ref => {},
            },
            .assign_call => |call| if (store.stmtRowOrDefault(call.extra).frame_call != .ordinary) {
                try self.result_writes.append(self.allocator, .{ .stmt = id, .returned = null });
            },
            .ret => |ret| try self.result_writes.append(self.allocator, .{ .stmt = id, .returned = ret.value }),
            .init_uninitialized,
            .dyn,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .join,
            .jump,
            .crash,
            => {},
        }
        try lir.BodyClone.appendSuccessors(store, &self.work, id, self.allocator);
    }
    // A copy of a deferred capture defers too (the emitter's `copyLocal`).
    var changed = self.deferred.count() != 0;
    while (changed) {
        changed = false;
        for (self.copies.items) |copy| {
            if (self.deferred.contains(@backingInt(copy[0])) and !(try self.deferred.getOrPut(self.allocator, @backingInt(copy[1]))).found_existing) changed = true;
        }
    }

    var param_count: usize = 0;
    for ([_]@TypeOf(frame){ param_locals, frame }, 0..) |locals, list| {
        for (0..locals.len) |i| {
            const local = GuardedList.at(locals, i);
            if (!ops.isCandidate(local)) {
                // A dynamic local's layout has no scalar carrier.
                try self.dyn_metadata.note(self.allocator, store, local);
                continue;
            }
            if (self.addressed.items[@backingInt(local)]) continue;
            if (self.reps.items[@backingInt(local)] != .memory) continue;
            self.reps.items[@backingInt(local)] = .dominating;
            try self.ssa_locals.append(self.allocator, local);
        }
        if (list == 0) param_count = self.ssa_locals.items.len;
    }
    const has_memory_candidates = for (self.inventory.items) |local| {
        if (self.view_states.items[@backingInt(local)] == .candidate) break true;
    } else false;
    if (self.ssa_locals.items.len == 0 and !has_memory_candidates and self.str_literal_defs.items.len == 0) return;
    try self.classify(store, params, param_count, root, ops);
}

fn noteCopy(self: *Self, stmt: CFStmtId, source: LocalId, target: LocalId) Allocator.Error!void {
    try self.copies.append(self.allocator, .{ source, target });
    try self.copy_stmts.append(self.allocator, stmt);
}

/// The local `stmt` defines when the statements after it, other than
/// reference counting, return that local: the definition writes the value the
/// procedure returns, and nothing else runs before it is returned.
fn returnedDefinition(store: *const LirStore, stmt: lir.LIR.CFStmt) ?LocalId {
    const target, var next = switch (stmt) {
        .assign_call => |call| blk: {
            const extra = store.stmtRowOrDefault(call.extra);
            // A frame-replacing call already writes the caller's result
            // storage, and a pending drive writes the target later.
            if (extra.frame_call != .ordinary or extra.drive.canDriveHere()) return null;
            break :blk .{ call.target, call.next };
        },
        inline .assign_ref,
        .assign_literal,
        .assign_call_erased,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        => |assign| .{ assign.target, assign.next },
        .init_uninitialized,
        .assign_packed_erased_fn,
        .store_struct,
        .store_tag,
        .set_local,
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
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        .crash,
        => return null,
    };
    while (true) {
        switch (store.getCFStmt(next)) {
            .ret => |ret| return if (ret.value == target) target else null,
            inline .incref, .decref, .decref_if_initialized, .free => |rc| next = rc.next,
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .crash,
            => return null,
        }
    }
}

fn notePartCandidate(self: *Self, stmt: CFStmtId, target: LocalId, part: LocalId, construction: Construction, ops: anytype) Allocator.Error!void {
    const offset = ops.partOffset(target, part, construction) orelse return;
    self.view_states.items[@backingInt(target)] = .candidate;
    self.view_states.items[@backingInt(part)] = .candidate;
    try self.part_candidates.append(self.allocator, .{ .target = target, .part = part, .offset = offset, .stmt = stmt });
}

fn noteDeferredCaptures(self: *Self, store: *const LirStore, source: LocalId, steps: lir.LIR.StrMatchStepSpan) Allocator.Error!void {
    try self.deferred.put(self.allocator, @backingInt(source), {});
    const captures = store.getStrMatchSteps(steps);
    for (0..captures.len) |i| switch (GuardedList.at(captures, i).capture) {
        .discard => {},
        .view => |view| try self.deferred.put(self.allocator, @backingInt(view), {}),
    };
}

const Tracked = struct {
    plan: *const Self,

    pub fn tracks(self: Tracked, local: LocalId) bool {
        return self.plan.rep(local) != .memory or self.plan.view_states.items[@backingInt(local)] != .untracked or
            self.plan.strLiteral(local) != null;
    }

    pub fn statement(_: Tracked, _: *StackPlan, _: u32, _: lir.LIR.CFStmt) Allocator.Error!void {}
};

/// Share only immutable storage. A static single definition can execute again
/// in a loop: the view must not be live on entry to that definition. This is
/// checked against the ultimate storage owner, including through view chains.
fn planMemory(self: *Self, store: *const LirStore, stack: *StackPlan, params: LocalSpan, root: CFStmtId, ops: anytype) Allocator.Error!void {
    const accesses = stack.sortedAccesses();
    const entry = self.indexes.nodeOf(root).?;
    const param_locals = store.getLocalSpan(params);
    for (0..param_locals.len) |i| {
        const local = GuardedList.at(param_locals, i);
        self.view_states.items[@backingInt(local)] = .parameter;
        if (self.rep(local) != .memory) continue;
        const definitions = if (stack.localIndex(local)) |index| stack.values.items[index].definitions else 0;
        if (definitions == 0 and ops.borrowParam(i)) {
            self.places.items[@backingInt(local)] = .parameter;
        }
    }
    for (self.planned.items) |id| {
        const stmt = store.getCFStmt(id);
        if (stmt == .set_local and stmt.set_local.mode != .initialize_join_param) {
            if (stack.localIndex(stmt.set_local.target)) |index| stack.values.items[index].mutable = true;
        } else if (stmt == .init_uninitialized) {
            if (stack.localIndex(stmt.init_uninitialized.target)) |index| stack.values.items[index].mutable = true;
        }
    }
    for (self.planned.items) |id| {
        const stmt = store.getCFStmt(id);
        if (stmt != .assign_ref) continue;
        const target = stmt.assign_ref.target;
        if (self.rep(target) != .memory or self.view_states.items[@backingInt(target)] == .parameter) continue;
        const view = ops.memoryView(stmt.assign_ref) orelse continue;
        // A layout can also have an SSA carrier (Bool is a tag union). An
        // addressed alias must materialize that value, not borrow its address.
        if (self.rep(view.source) != .memory) continue;
        // The liveness of a local accessed outside its statements is not
        // what LIR lists: the emitter writes a deferred capture's bytes when
        // it first needs them, for example, not at its definition.
        if (self.isAccessedOutsideStatements(target) or self.isAccessedOutsideStatements(view.source)) continue;
        const t = stack.localIndex(target).?;
        const s = stack.localIndex(view.source).?;
        if (stack.values.items[t].definitions != 1 or stack.values.items[t].mutable or
            stack.values.items[s].definitions > 1 or stack.values.items[s].mutable) continue;
        if (stack.values.items[s].definitions == 0 and self.view_states.items[@backingInt(view.source)] != .parameter) continue;
        const span = self.value_accesses.items[t];
        if (stack.liveIn(t, accesses[span.start..span.end], entry)) continue;
        self.places.items[@backingInt(target)] = .{ .view = view };
        self.view_states.items[@backingInt(target)] = .pending;
    }
    self.view_work.clearRetainingCapacity();
    for (self.inventory.items) |local| {
        if (self.view_states.items[@backingInt(local)] != .pending) continue;
        var cursor = local;
        while (self.view_states.items[@backingInt(cursor)] == .pending) {
            self.view_states.items[@backingInt(cursor)] = .visiting;
            try self.view_work.append(self.allocator, cursor);
            cursor = self.places.items[@backingInt(cursor)].view.source;
        }
        if (self.view_states.items[@backingInt(cursor)] == .visiting) {
            // A cyclic alias definition has no immutable storage origin.
            for (self.view_work.items) |cyclic| {
                self.places.items[@backingInt(cyclic)] = .slot;
                self.view_states.items[@backingInt(cyclic)] = .resolved;
            }
            self.view_work.clearRetainingCapacity();
            continue;
        }
        while (self.view_work.pop()) |target| {
            const raw = @backingInt(target);
            var view = self.places.items[raw].view;
            if (self.place(view.source) == .view) {
                const parent = self.place(view.source).view;
                view.source = parent.source;
                view.offset += parent.offset;
            }
            const source_index = stack.localIndex(view.source).?;
            const target_index = stack.localIndex(target).?;
            const source_span = self.value_accesses.items[source_index];
            const target_span = self.value_accesses.items[target_index];
            const target_accesses = accesses[target_span.start..target_span.end];
            // Admission proved the owner has at most one static definition.
            // Its node was inventoried once with the accesses: do not rescan
            // every read of a wide, heavily projected owner for each view.
            const snapshot_needed = if (source_span.definition) |definition|
                stack.liveIn(target_index, target_accesses, definition)
            else
                false;
            self.places.items[raw] = if (snapshot_needed) .slot else .{ .view = view };
            self.view_states.items[raw] = .resolved;
        }
    }
    try self.placeParts(store, stack, ops);
    self.placeResults(stack);
    try self.placeCarries(stack, entry, ops);
    self.placeResultParts(stack, entry, ops);
    try self.placeElements(stack, ops);
}

/// Define each list literal element whose storage owner still has a slot of
/// its own in the list's allocation, where the literal stores it, so the
/// literal copies nothing.
///
/// The allocation begins right before the first statement that writes one of
/// the list's placed elements. Every statement that accesses a placed owner's
/// storage group is in the literal's straight-line block and no later than
/// the literal, so the allocation dominates each access, no path leaves
/// between the allocation and the literal except by crashing, and nothing
/// reads the element's bytes once the list owns them. The host sees when a
/// program allocates, so no statement from an element's first write to the
/// literal can reach the host. An element computed in an earlier block or
/// before such a statement, or read after the literal, keeps its slot and is
/// copied.
fn placeElements(self: *Self, stack: *const StackPlan, ops: anytype) Allocator.Error!void {
    if (self.element_candidates.items.len == 0) return;
    for (self.planned.items) |stmt| {
        if (ops.reachesHost(stmt)) try self.host_nodes.append(self.allocator, self.indexes.nodeOf(stmt).?);
    }
    std.mem.sortUnstable(u32, self.host_nodes.items, stack, struct {
        fn before(plan_: *const StackPlan, a: u32, b: u32) bool {
            return plan_.nodePosition(a) < plan_.nodePosition(b);
        }
    }.before);
    const accesses = stack.sortedAccesses();
    for (self.element_candidates.items) |candidate| {
        const owner = self.storageRoot(candidate.value);
        if (self.place(owner) != .slot or self.storageOffset(candidate.value) != 0) continue;
        if (owner != candidate.value and !ops.storesElement(candidate.target, owner)) continue;
        if (!self.singleDefinitionMemory(stack, owner)) continue;
        const literal = self.indexes.nodeOf(candidate.element.list).?;
        const span = self.value_accesses.items[stack.localIndex(candidate.value).?];
        if (accesses[span.end - 1].node != literal) continue;
        if ((try self.element_owners.getOrPut(self.allocator, @backingInt(owner))).found_existing) continue;
        const first = self.groupStartBefore(stack, accesses, owner, literal) orelse continue;
        if (self.reachesHostBetween(stack, first, literal)) continue;
        self.places.items[@backingInt(owner)] = .{ .element = candidate.element };
        try self.element_nodes.putNoClobber(self.allocator, first, owner);
    }
    if (self.element_nodes.count() == 0) return;
    for (self.planned.items) |stmt| {
        const owner = self.element_nodes.get(self.indexes.nodeOf(stmt).?) orelse continue;
        try self.element_starts.putNoClobber(self.allocator, @backingInt(stmt), owner);
    }
}

/// Whether a node from `first` up to `last`, a later node of its block, can
/// reach the host.
fn reachesHostBetween(self: *const Self, stack: *const StackPlan, first: u32, last: u32) bool {
    const Bound = struct {
        stack: *const StackPlan,
        position: u32,
        fn order(bound: @This(), node: u32) std.math.Order {
            return std.math.order(bound.position, bound.stack.nodePosition(node));
        }
    };
    const at = std.sort.lowerBound(u32, self.host_nodes.items, Bound{ .stack = stack, .position = stack.nodePosition(first) }, Bound.order);
    return at < self.host_nodes.items.len and stack.nodePosition(self.host_nodes.items[at]) < stack.nodePosition(last);
}

/// The node that first writes the bytes of `owner`'s storage group, when
/// every access of the group is in `last`'s straight-line block and no later
/// than `last`, and none of its members is live on entry to its own first
/// access.
fn groupStartBefore(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, owner: LocalId, last: u32) ?u32 {
    const block = stack.nodeBlock(last);
    var first = last;
    var members = self.storageGroup(owner);
    while (members.next()) |local| {
        const index = stack.localIndex(local).?;
        const span = self.value_accesses.items[index];
        const run = accesses[span.start..span.end];
        // A block's nodes have consecutive positions, so the first and last
        // accesses bound every one between them.
        const head = run[0].node;
        const tail = run[run.len - 1].node;
        if (stack.nodeBlock(head) != block or stack.nodeBlock(tail) != block) return null;
        if (stack.nodePosition(tail) > stack.nodePosition(last)) return null;
        if (stack.liveIn(index, run, head)) return null;
        if (stack.nodePosition(head) < stack.nodePosition(first)) first = head;
    }
    return first;
}

/// Define each returned local in the caller's result storage, and leave in
/// `result_candidates` only the locals placed there, once each. Every
/// definition of such a local is followed only by reference counting and the
/// `ret` of it, as in each branch of an `if` whose result the procedure
/// returns, so it is live nowhere another result local, or a part of one, is
/// written: any path through such a write returns that other local first.
/// Parts of a result local are written inside it, as for any storage owner.
fn placeResults(self: *Self, stack: *const StackPlan) void {
    const candidates = self.result_candidates.items;
    std.mem.sortUnstable(LocalId, candidates, {}, localLessThan);
    var placed: usize = 0;
    var run_start: usize = 0;
    while (run_start < candidates.len) {
        const local = candidates[run_start];
        var run_end = run_start + 1;
        while (run_end < candidates.len and candidates[run_end] == local) run_end += 1;
        defer run_start = run_end;
        // Each returned definition recorded the local once.
        if (self.place(local) != .slot or !self.returnedMemory(stack, local, run_end - run_start)) continue;
        self.places.items[@backingInt(local)] = .result;
        candidates[placed] = local;
        placed += 1;
    }
    self.result_candidates.shrinkRetainingCapacity(placed);
}

fn localLessThan(_: void, a: LocalId, b: LocalId) bool {
    return @backingInt(a) < @backingInt(b);
}

/// Whether `local` is a memory local, never replaced or captured lazily and
/// not a parameter, that has exactly `returned_definitions` definitions, all
/// of them returned.
fn returnedMemory(self: *const Self, stack: *const StackPlan, local: LocalId, returned_definitions: usize) bool {
    if (self.rep(local) != .memory or self.isAccessedOutsideStatements(local)) return false;
    if (self.view_states.items[@backingInt(local)] == .parameter) return false;
    const index = stack.localIndex(local) orelse return false;
    const value = stack.values.items[index];
    return value.definitions == returned_definitions and !value.mutable;
}

/// Define construction operands in place, inside the storage their record or
/// tag construction stores them in.
///
/// A part shares its owner's bytes from its own definition on, so the part's
/// definition and its owner's must both be the only definitions of
/// immutable, non-parameter locals, and no local that reads the bytes the
/// part's definitions write may be live on entry to any of those
/// definitions: neither the owner, nor a view of it, nor an enclosing
/// aggregate the owner is itself a part of. Every definition that writes an
/// owner's bytes lies in the owner's definition's block, so the earliest of
/// them is the first write on every path that reaches the owner's (see
/// `ownerDefinition`).
fn placeParts(self: *Self, store: *const LirStore, stack: *StackPlan, ops: anytype) Allocator.Error!void {
    const local_count = store.localCount();
    if (self.group_next.items.len < local_count) {
        try self.group_next.resize(self.allocator, local_count);
        try self.group_tail.resize(self.allocator, local_count);
    }
    if (self.part_candidates.items.len == 0 and self.carry_candidates.items.len == 0 and self.element_candidates.items.len == 0) return;
    for (self.inventory.items) |local| {
        self.group_next.items[@backingInt(local)] = no_member;
        self.group_tail.items[@backingInt(local)] = @backingInt(local);
    }
    for (self.inventory.items) |local| {
        if (self.place(local) != .view) continue;
        self.appendMember(self.storageRoot(local), local);
    }
    for (self.part_candidates.items) |candidate| {
        try self.placePart(stack, candidate.target, candidate.part, candidate.offset, ops);
    }
    var firsts = self.group_first.valueIterator();
    while (firsts.next()) |first| try self.first_parts.put(self.allocator, @backingInt(first.*), {});
}

fn appendMember(self: *Self, root: LocalId, member: LocalId) void {
    const tail = self.group_tail.items[@backingInt(root)];
    self.group_next.items[tail] = @backingInt(member);
    self.group_tail.items[@backingInt(root)] = self.group_tail.items[@backingInt(member)];
}

/// The definition node of `local`, which has exactly one.
fn definitionNode(self: *const Self, stack: *const StackPlan, local: LocalId) u32 {
    return self.value_accesses.items[stack.localIndex(local).?].definition.?;
}

/// Whether `local` may share storage it does not own the definition of:
/// a memory local defined once, never replaced, whose bytes only its LIR
/// statements access.
fn singleDefinitionMemory(self: *const Self, stack: *const StackPlan, local: LocalId) bool {
    if (self.rep(local) != .memory or self.isAccessedOutsideStatements(local)) return false;
    if (self.view_states.items[@backingInt(local)] == .parameter) return false;
    const index = stack.localIndex(local) orelse return false;
    const value = stack.values.items[index];
    return value.definitions == 1 and !value.mutable;
}

fn placePart(self: *Self, stack: *StackPlan, target: LocalId, part: LocalId, offset: u32, ops: anytype) Allocator.Error!void {
    if (part == target or self.place(part) != .slot) return;
    switch (self.place(target)) {
        .slot, .part => {},
        .parameter, .view => return,
        .carried => unreachable, // values are carried after every part is placed
        .result => unreachable, // results are placed after every part
        .element => unreachable, // elements are placed last
    }
    if (!self.singleDefinitionMemory(stack, part) or !self.singleDefinitionMemory(stack, target)) return;
    const root = self.storageRoot(target);
    if (root == part) return;
    const base = self.storageOffset(target) + offset;
    const part_definition = self.definitionNode(stack, part);
    const root_definition = self.definitionNode(stack, root);
    if (stack.nodeBlock(part_definition) != stack.nodeBlock(root_definition)) return;

    // No reader of the bytes the part's group writes may be live where one
    // of the group's definitions writes them.
    const accesses = stack.sortedAccesses();
    const end = base + ops.slotSize(part);
    var member = @backingInt(root);
    while (member != no_member) : (member = self.group_next.items[member]) {
        const reader: LocalId = @fromBackingInt(@intCast(member));
        const start = self.storageOffset(reader);
        if (start >= end or base >= start + ops.slotSize(reader)) continue;
        const reader_index = stack.localIndex(reader).?;
        const span = self.value_accesses.items[reader_index];
        var writer = @backingInt(part);
        while (writer != no_member) : (writer = self.group_next.items[writer]) {
            const local: LocalId = @fromBackingInt(@intCast(writer));
            if (local != part and self.place(local) != .part) continue;
            if (stack.liveIn(reader_index, accesses[span.start..span.end], self.definitionNode(stack, local))) return;
        }
    }

    var cursor = @backingInt(part);
    while (cursor != no_member) : (cursor = self.group_next.items[cursor]) {
        const place_ptr = &self.places.items[cursor];
        place_ptr.* = switch (place_ptr.*) {
            .slot => .{ .part = .{ .source = root, .offset = base } },
            .view => |view| .{ .view = .{ .source = root, .offset = base + view.offset } },
            .part => |view| .{ .part = .{ .source = root, .offset = base + view.offset } },
            .parameter, .result, .carried, .element => unreachable, // a part's group holds only its slot, views and parts; results, carried values and elements are placed after every part
        };
    }
    self.appendMember(root, part);

    const part_first = self.group_first.get(@backingInt(part)) orelse part;
    _ = self.group_first.remove(@backingInt(part));
    const entry = try self.group_first.getOrPut(self.allocator, @backingInt(root));
    if (!entry.found_existing or
        stack.nodePosition(self.definitionNode(stack, part_first)) < stack.nodePosition(self.definitionNode(stack, entry.value_ptr.*)))
    {
        entry.value_ptr.* = part_first;
    }
}

/// Give the value of a whole-value write its target's storage, so the write
/// copies nothing: the classic coalescing of a copy's two sides when they
/// never interfere.
///
/// The value `L` of `set T := L` joins the storage group of `T`'s owner when
/// both are memory locals the emitter accesses only at their LIR statements,
/// the value is a slot of its own that no procedure argument names, and the
/// two groups never need different bytes at once: no reader of the owner's
/// bytes (the owner, a view of it, or a part or value already carried into
/// it) is live on entry to any statement that writes the value's group, and
/// no reader of the value's group is live on entry to any statement that
/// writes the owner's. A whole copy between the two groups writes the bytes
/// it reads, so it interferes with nothing; it is how a write such as
/// `set T := L` itself, or `L` copying `T`'s current value, becomes a no-op.
/// When the owner is a procedure argument, the prologue writes it on entry,
/// where no reader of the value's group may be live.
fn placeCarries(self: *Self, stack: *StackPlan, entry: u32, ops: anytype) Allocator.Error!void {
    if (self.carry_candidates.items.len == 0) return;
    try self.copy_nodes.ensureTotalCapacity(self.allocator, @intCast(self.copy_stmts.items.len));
    for (self.copy_stmts.items, 0..) |stmt, index| {
        self.copy_nodes.putAssumeCapacity(self.indexes.nodeOf(stmt).?, @intCast(index));
    }
    for (self.carry_candidates.items) |candidate| {
        try self.placeCarry(stack, entry, candidate.target, candidate.value, ops);
    }
}

fn placeCarry(self: *Self, stack: *StackPlan, entry: u32, target: LocalId, value: LocalId, ops: anytype) Allocator.Error!void {
    if (self.place(value) != .slot) return;
    switch (self.place(target)) {
        .slot, .carried => {},
        .parameter, .view, .part => return,
        .result => unreachable, // every definition of a result is returned right after it, never a whole-value write like this one
        .element => unreachable, // elements are placed last
    }
    const root = self.storageRoot(target);
    if (root == value) return;
    if (!self.carryable(stack, value) or !self.carryable(stack, root)) return;
    if (self.view_states.items[@backingInt(value)] == .parameter) return;
    if (ops.slotSize(value) != ops.slotSize(root)) return;

    const accesses = stack.sortedAccesses();
    if (self.view_states.items[@backingInt(root)] == .parameter and self.groupLiveIn(stack, accesses, value, entry)) return;
    if (self.groupsInterfere(stack, accesses, root, value)) return;
    if (self.groupsInterfere(stack, accesses, value, root)) return;

    var cursor = @backingInt(value);
    while (cursor != no_member) : (cursor = self.group_next.items[cursor]) {
        const place_ptr = &self.places.items[cursor];
        place_ptr.* = switch (place_ptr.*) {
            .slot => .{ .carried = .{ .source = root, .offset = 0 } },
            .view => |view| .{ .view = .{ .source = root, .offset = view.offset } },
            .part => |view| .{ .part = .{ .source = root, .offset = view.offset } },
            .carried => |view| .{ .carried = .{ .source = root, .offset = view.offset } },
            .parameter, .result, .element => unreachable, // the value is a slot of its own, shared only by its views, parts and values carried into it
        };
    }
    self.appendMember(root, value);
}

/// Define, in the caller's result storage, each operand of a returned
/// construction whose storage owner still has a slot of its own, such as a
/// loop parameter the loop's exit returns wrapped in a tag: then neither
/// building the result nor returning it copies the operand. The owner's whole
/// storage group moves there, placed so the operand lands at its offset in
/// the construction, when the owner fits inside the result and is aligned
/// there.
///
/// The caller's result storage is one region of bytes, which every result
/// local of the procedure shares. Besides their definitions (and their
/// parts'), a `ret` of any other local and a frame-replacing call write it.
/// The owner's group joins it when the owner is memory the emitter accesses
/// only at LIR statements, and the two never need different bytes at once:
/// no reader of the owner's group is live on entry to a statement that writes
/// overlapping result bytes, where the construction itself overlaps only the
/// readers outside the operands it finds in place (see
/// `constructionInterferes`); no reader of overlapping result bytes is live on
/// entry to a statement that writes the owner's group; and, when the owner is
/// a procedure parameter, none is live on entry to the procedure, where the
/// prologue writes it. Result storage is not part of the frame, so no lifetime
/// of it is planned.
fn placeResultParts(self: *Self, stack: *StackPlan, entry: u32, ops: anytype) void {
    if (self.result_candidates.items.len == 0) return;
    const accesses = stack.sortedAccesses();
    for (self.part_candidates.items, 0..) |candidate, candidate_index| {
        const target = candidate.target;
        if (self.place(target) != .result) continue;
        const owner = self.storageRoot(candidate.part);
        if (self.place(owner) != .slot) continue;
        const operand_offset = self.storageOffset(candidate.part);
        if (operand_offset > candidate.offset) continue;
        const start = candidate.offset - operand_offset;
        const end = start + ops.slotSize(owner);
        if (end > ops.slotSize(target) or !self.carryable(stack, owner)) continue;
        const alignment = ops.slotAlignment(owner);
        if (alignment > ops.slotAlignment(target) or start % alignment != 0) continue;
        if (self.view_states.items[@backingInt(owner)] == .parameter and self.resultBytesLiveIn(stack, accesses, start, end, entry, ops)) continue;
        if (self.resultWritesInterfere(stack, accesses, candidate_index, owner, start, ops)) continue;
        if (self.ownerWritesInterfere(stack, accesses, owner, start, ops)) continue;

        var cursor = @backingInt(owner);
        while (cursor != no_member) : (cursor = self.group_next.items[cursor]) {
            const place_ptr = &self.places.items[cursor];
            place_ptr.* = switch (place_ptr.*) {
                .slot => .{ .part = .{ .source = target, .offset = start } },
                .view => |view| .{ .view = .{ .source = target, .offset = start + view.offset } },
                .part => |view| .{ .part = .{ .source = target, .offset = start + view.offset } },
                .carried => |view| .{ .carried = .{ .source = target, .offset = start + view.offset } },
                .parameter, .result, .element => unreachable, // the owner is a slot, shared only by its views, parts and values carried into it
            };
        }
        self.appendMember(target, owner);
    }
}

/// Whether a member of `owner`'s group, whose bytes would start at `start` in
/// the result storage, is live on entry to a statement that writes result
/// bytes they would overlap. The construction of the part candidate at
/// `candidate_index` writes only the bytes outside the operands it finds in
/// place.
fn resultWritesInterfere(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, candidate_index: usize, owner: LocalId, start: u32, ops: anytype) bool {
    const candidate = self.part_candidates.items[candidate_index];
    const target = candidate.target;
    const construction = self.indexes.nodeOf(candidate.stmt).?;
    if (self.constructionInterferes(stack, accesses, candidate_index, owner, start, ops)) return true;
    const end = start + ops.slotSize(owner);
    for (self.result_candidates.items) |result| {
        if (self.place(result) != .result) continue;
        var member = @backingInt(result);
        while (member != no_member) : (member = self.group_next.items[member]) {
            const local: LocalId = @fromBackingInt(@intCast(member));
            switch (self.place(local)) {
                .result, .part, .carried => {},
                .view => continue,
                .slot, .parameter, .element => unreachable, // a result's group holds the result, its views, and what is placed inside it
            }
            const offset = self.storageOffset(local);
            if (offset >= end or start >= offset + ops.slotSize(local)) continue;
            const span = self.value_accesses.items[stack.localIndex(local).?];
            for (accesses[span.start..span.end]) |access| {
                if (!access.write or (local == target and access.node == construction)) continue;
                if (self.groupLiveIn(stack, accesses, owner, access.node)) return true;
            }
        }
    }
    for (self.result_writes.items) |write| {
        if (write.returned) |returned| if (self.place(returned) == .result) continue;
        if (self.groupLiveIn(stack, accesses, owner, self.indexes.nodeOf(write.stmt).?)) return true;
    }
    return false;
}

/// Whether the construction of the part candidate at `candidate_index` would
/// overwrite bytes of `owner`'s group, starting at `start` in the result
/// storage, that a member live on entry to it reads. The construction leaves
/// each operand of the group that sits at its own offset in place and writes
/// everything else, so a live member must lie within one such operand. A
/// member that does not, such as an enclosing record the construction also
/// stores in another field, is still read while the construction writes its
/// other fields over it.
fn constructionInterferes(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, candidate_index: usize, owner: LocalId, start: u32, ops: anytype) bool {
    // The candidates of one construction are adjacent.
    const candidates = self.part_candidates.items;
    const stmt = candidates[candidate_index].stmt;
    var first = candidate_index;
    while (first > 0 and candidates[first - 1].stmt == stmt) first -= 1;
    var last = candidate_index + 1;
    while (last < candidates.len and candidates[last].stmt == stmt) last += 1;

    const construction = self.indexes.nodeOf(stmt).?;
    var member = @backingInt(owner);
    while (member != no_member) : (member = self.group_next.items[member]) {
        const reader: LocalId = @fromBackingInt(@intCast(member));
        const index = stack.localIndex(reader).?;
        const span = self.value_accesses.items[index];
        if (!stack.liveIn(index, accesses[span.start..span.end], construction)) continue;
        const reader_start = start + self.storageOffset(reader);
        const reader_end = reader_start + ops.slotSize(reader);
        for (candidates[first..last]) |operand| {
            if (self.storageRoot(operand.part) != owner) continue;
            if (start + self.storageOffset(operand.part) != operand.offset) continue;
            if (reader_start >= operand.offset and reader_end <= operand.offset + ops.slotSize(operand.part)) break;
        } else return true;
    }
    return false;
}

/// Whether a reader of result bytes that `owner`'s group, starting at `start`
/// in the result storage, would overlap is live on entry to a statement that
/// writes the group, other than a copy within the group that reads and writes
/// the same bytes.
fn ownerWritesInterfere(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, owner: LocalId, start: u32, ops: anytype) bool {
    var writer = @backingInt(owner);
    while (writer != no_member) : (writer = self.group_next.items[writer]) {
        const local: LocalId = @fromBackingInt(@intCast(writer));
        switch (self.place(local)) {
            .slot, .part, .carried => {},
            .view => continue,
            .parameter, .result, .element => unreachable, // the owner is a slot, shared only by its views, parts and values carried into it
        }
        const write_start = start + self.storageOffset(local);
        const write_end = write_start + ops.slotSize(local);
        const span = self.value_accesses.items[stack.localIndex(local).?];
        for (accesses[span.start..span.end]) |access| {
            if (!access.write) continue;
            if (self.isMergedSelfCopy(access.node, owner, owner)) continue;
            if (self.resultBytesLiveIn(stack, accesses, write_start, write_end, access.node, ops)) return true;
        }
    }
    return false;
}

/// Whether a local placed in the result storage whose bytes overlap
/// `start..end` there is live on entry to `at`.
fn resultBytesLiveIn(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, start: u32, end: u32, at: u32, ops: anytype) bool {
    for (self.result_candidates.items) |result| {
        if (self.place(result) != .result) continue;
        var member = @backingInt(result);
        while (member != no_member) : (member = self.group_next.items[member]) {
            const local: LocalId = @fromBackingInt(@intCast(member));
            const offset = self.storageOffset(local);
            if (offset >= end or start >= offset + ops.slotSize(local)) continue;
            const index = stack.localIndex(local).?;
            const span = self.value_accesses.items[index];
            if (stack.liveIn(index, accesses[span.start..span.end], at)) return true;
        }
    }
    return false;
}

/// Whether `local` is a memory local whose bytes only its LIR statements
/// access, written by definitions that never replace it.
fn carryable(self: *const Self, stack: *const StackPlan, local: LocalId) bool {
    if (self.rep(local) != .memory or self.isAccessedOutsideStatements(local)) return false;
    const index = stack.localIndex(local) orelse return false;
    return !stack.values.items[index].mutable;
}

/// Whether some member of `readers`' storage group is live on entry to `at`.
fn groupLiveIn(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, readers: LocalId, at: u32) bool {
    var member = @backingInt(readers);
    while (member != no_member) : (member = self.group_next.items[member]) {
        const index = stack.localIndex(@fromBackingInt(@intCast(member))).?;
        const span = self.value_accesses.items[index];
        if (stack.liveIn(index, accesses[span.start..span.end], at)) return true;
    }
    return false;
}

/// Whether a member of `readers`' storage group is live on entry to a
/// statement that writes `writers`' storage group, other than a copy that
/// would read and write the same bytes once the two groups share storage.
fn groupsInterfere(self: *const Self, stack: *const StackPlan, accesses: []const StackPlan.Access, readers: LocalId, writers: LocalId) bool {
    var writer = @backingInt(writers);
    while (writer != no_member) : (writer = self.group_next.items[writer]) {
        const local: LocalId = @fromBackingInt(@intCast(writer));
        switch (self.place(local)) {
            .slot, .parameter, .part, .carried => {},
            .view => continue,
            .element => unreachable, // elements are placed last
            .result => unreachable, // a carry joins the groups of a whole-value write's target and value, and neither is a result's
        }
        const span = self.value_accesses.items[stack.localIndex(local).?];
        for (accesses[span.start..span.end]) |access| {
            if (!access.write) continue;
            if (self.isMergedSelfCopy(access.node, readers, writers)) continue;
            if (self.groupLiveIn(stack, accesses, readers, access.node)) return true;
        }
    }
    return false;
}

/// Whether the statement at node `at` copies a whole value between two
/// locals of the storage groups of `a` and `b` that sit at the same offset
/// once the groups share storage: the copy writes the bytes it reads.
fn isMergedSelfCopy(self: *const Self, at: u32, a: LocalId, b: LocalId) bool {
    const index = self.copy_nodes.get(at) orelse return false;
    const source, const target = self.copies.items[index];
    return self.inGroups(target, a, b) and self.inGroups(source, a, b) and
        self.storageOffset(target) == self.storageOffset(source);
}

/// Whether `local`'s bytes belong to the storage of `a`'s or `b`'s group.
fn inGroups(self: *const Self, local: LocalId, a: LocalId, b: LocalId) bool {
    const owner = self.storageRoot(local);
    return owner == self.storageRoot(a) or owner == self.storageRoot(b);
}

/// Split the SSA locals into dominating and merged ones, and give every merge
/// point the merged locals live on entry to it.
/// The first `param_count` SSA locals are parameters.
fn classify(self: *Self, store: *const LirStore, params: LocalSpan, param_count: usize, root: CFStmtId, ops: anytype) Allocator.Error!void {
    var stack_plan = self.indexes.takePlan();
    defer self.indexes.keepPlan(&stack_plan);
    self.planned.clearRetainingCapacity();
    defer self.indexes.clear();
    try stack_plan.addProcGraph(store, &self.indexes, root, &self.planned, Tracked{ .plan = self });
    for (stack_plan.values.items) |*value| value.size = 1;
    try stack_plan.solveLifetimes();

    // Each solved value's run of the sorted accesses.
    const accesses = stack_plan.sortedAccesses();
    self.value_accesses.clearRetainingCapacity();
    try self.value_accesses.appendNTimes(self.allocator, .{ .start = 0, .end = 0 }, stack_plan.values.items.len);
    var begin: usize = 0;
    while (begin < accesses.len) {
        const value = accesses[begin].value;
        var end = begin;
        var definition: ?u32 = null;
        while (end < accesses.len and accesses[end].value == value) : (end += 1) {
            if (accesses[end].write) definition = accesses[end].node;
        }
        self.value_accesses.items[value] = .{ .start = @intCast(begin), .end = @intCast(end), .definition = definition };
        begin = end;
    }

    try self.planMemory(store, &stack_plan, params, root, ops);

    // Keep the locals whose candidate definition is their only one, and
    // whose copied local, walked before them, was kept.
    for (self.str_literal_defs.items) |def| {
        const value = stack_plan.values.items[stack_plan.localIndex(def.local).?];
        const copies_literal = if (def.source) |source| self.strLiteral(source) != null else true;
        if (value.definitions != 1 or value.mutable or !copies_literal) self.str_literal_slots.items[@backingInt(def.local)] = 0;
    }

    const entry = self.indexes.nodeOf(root).?;
    var any_merged = false;
    for (self.ssa_locals.items, 0..) |local, position| {
        const index = stack_plan.localIndex(local) orelse continue;
        const definitions = stack_plan.values.items[index].definitions;
        const is_param = position < param_count;
        const span = self.value_accesses.items[index];
        const dominating = if (is_param)
            definitions == 0
        else
            definitions == 1 and !stack_plan.liveIn(index, accesses[span.start..span.end], entry);
        if (!dominating) {
            // A merge point's phi covers only the reads LIR statements list.
            std.debug.assert(!self.isAccessedOutsideStatements(local));
            self.reps.items[@backingInt(local)] = .merged;
            any_merged = true;
        }
    }
    if (!any_merged) return;

    // The merge points, by solved position: every join body, entered only by
    // its jumps, and every statement the emitter shares between edges.
    self.merge_nodes.clearRetainingCapacity();
    var joins = self.indexes.joins.iterator();
    while (joins.next()) |join| try self.appendMergeNode(&stack_plan, join.value_ptr.*);
    for (self.planned.items) |stmt| {
        if (ops.isShared(stmt)) try self.appendMergeNode(&stack_plan, stmt);
    }
    if (self.merge_nodes.items.len == 0) return;
    std.mem.sort(MergeNode, self.merge_nodes.items, {}, struct {
        fn lessThan(_: void, a: MergeNode, b: MergeNode) bool {
            return a.position < b.position;
        }
    }.lessThan);

    // A merged local can be live only where its ranges cover a position.
    self.pairs.clearRetainingCapacity();
    for (self.ssa_locals.items) |local| {
        if (self.reps.items[@backingInt(local)] != .merged) continue;
        const index = stack_plan.localIndex(local) orelse continue;
        const span = self.value_accesses.items[index];
        const value_accesses = accesses[span.start..span.end];
        for (stack_plan.liveRanges(index)) |range| {
            var at = lowerBound(self.merge_nodes.items, range.start);
            while (at < self.merge_nodes.items.len and self.merge_nodes.items[at].position < range.end) : (at += 1) {
                const merge = self.merge_nodes.items[at];
                if (!stack_plan.liveIn(index, value_accesses, merge.node)) continue;
                try self.pairs.append(self.allocator, .{ .stmt = merge.stmt, .local = local });
            }
        }
    }
    std.mem.sort(MergePair, self.pairs.items, {}, struct {
        fn lessThan(_: void, a: MergePair, b: MergePair) bool {
            if (a.stmt != b.stmt) return a.stmt < b.stmt;
            return @backingInt(a.local) < @backingInt(b.local);
        }
    }.lessThan);
    var i: usize = 0;
    while (i < self.pairs.items.len) {
        const stmt = self.pairs.items[i].stmt;
        const start: u32 = @intCast(self.merge_locals.items.len);
        while (i < self.pairs.items.len and self.pairs.items[i].stmt == stmt) : (i += 1) {
            try self.merge_locals.append(self.allocator, self.pairs.items[i].local);
        }
        try self.merges.put(self.allocator, stmt, .{ .start = start, .len = @intCast(self.merge_locals.items.len - start) });
    }
}

fn appendMergeNode(self: *Self, stack_plan: *const StackPlan, stmt: CFStmtId) Allocator.Error!void {
    const node = self.indexes.nodeOf(stmt).?;
    try self.merge_nodes.append(self.allocator, .{ .position = stack_plan.nodePosition(node), .node = node, .stmt = @backingInt(stmt) });
}

fn lowerBound(nodes: []const MergeNode, position: u32) usize {
    var low: usize = 0;
    var high: usize = nodes.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (nodes[mid].position < position) low = mid + 1 else high = mid;
    }
    return low;
}

fn markAddressed(self: *Self, local: LocalId) void {
    const raw = @backingInt(local);
    if (raw < self.addressed.items.len) self.addressed.items[raw] = true;
}

fn noteAccess(self: *Self, local: LocalId, access: Access) void {
    if (access == .address) self.markAddressed(local);
}

fn noteAllAddressed(self: *Self, store: *const LirStore, stmt: lir.LIR.CFStmt) void {
    lir.BodyClone.forEachStmtRead(store, stmt, self, markAddressed);
    lir.BodyClone.forEachStmtDef(store, stmt, self, markAddressed);
}

/// Mark every operand of `stmt` the emitter reaches through its address.
fn noteAddressedOperands(self: *Self, store: *const LirStore, stmt: lir.LIR.CFStmt, ops: anytype) void {
    switch (stmt) {
        // Writes nothing: the local keeps whatever it held.
        .init_uninitialized => {},
        .assign_ref => |assign| if (store.getLocal(assign.target).dyn != null) {
            self.noteAllAddressed(store, stmt);
        } else switch (assign.op.kind) {
            // A copy reads and writes values in either representation.
            .local, .list_reinterpret, .nominal => {},
            // The aggregate is read in memory; the result is a value.
            .discriminant, .field, .tag_payload, .tag_payload_struct => self.markAddressed(assign.op.source),
        },
        .assign_literal => |assign| switch (assign.value) {
            .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal => {},
            .str_literal, .static_data, .bytes_literal, .proc_ref => self.markAddressed(assign.target),
        },
        .assign_call => |call| {
            const extra = store.stmtRowOrDefault(call.extra);
            // A pending drive writes the result through its address.
            if (extra.drive.canDriveHere()) self.markAddressed(call.target);
            if (extra.frame_call == .ordinary) self.noteAccess(call.target, ops.callAccess(call, .result));
            const args = store.getLocalSpan(call.args);
            for (0..args.len) |i| self.noteAccess(GuardedList.at(args, i), ops.callAccess(call, .{ .arg = i }));
        },
        // A list operation over an element descriptor reaches every
        // operand through its address.
        .assign_low_level => |assign| if (store.stmtRowOrDefault(assign.extra).dyn_elem_desc) {
            self.noteAllAddressed(store, stmt);
        } else {
            const access = lowLevelAccess(assign.op);
            self.noteAccess(assign.target, access.target());
            const args = store.getLocalSpan(assign.args);
            for (0..args.len) |i| self.noteAccess(GuardedList.at(args, i), access.arg(i));
        },
        // The aggregate is built in memory from field values.
        inline .assign_list, .assign_struct => |assign| self.markAddressed(assign.target),
        .assign_tag => |assign| self.markAddressed(assign.target),
        .store_struct => |assign| self.markAddressed(assign.dest),
        .store_tag => |assign| self.markAddressed(assign.dest),
        // A copy reads and writes values in either representation, except
        // a copy to or from a dynamic local, which copies the bytes at the
        // two addresses.
        .set_local => |assign| if (store.getLocal(assign.target).dyn != null or store.getLocal(assign.value).dyn != null) {
            self.markAddressed(assign.target);
            self.markAddressed(assign.value);
        },
        .expect => {},
        .switch_stmt => {},
        .switch_initialized_payload => |sw| self.markAddressed(sw.payload),
        .decref_if_initialized => |dec| self.markAddressed(dec.value),
        .ret => |ret| self.noteAccess(ret.value, ops.returnAccess()),
        .join, .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
        .assign_call_erased,
        .assign_packed_erased_fn,
        .dyn,
        .debug,
        .expect_err,
        .crash,
        .incref,
        .decref,
        .free,
        .str_match,
        .str_match_set,
        => self.noteAllAddressed(store, stmt),
    }
}

const TestOps = struct {
    store: *const LirStore,
    local_alias_views: bool = false,
    /// Construction operands that are not scalar carriers are stored at
    /// 8 bytes per operand index.
    parts: bool = false,
    /// The procedure returns every local's layout through a result pointer.
    result_storage: bool = false,
    /// Locals whose size or alignment is not 8 bytes.
    shapes: []const Shape = &.{},

    const Shape = struct { local: LocalId, size: u32 = 8, alignment: u32 = 8 };

    fn shape(self: TestOps, local: LocalId) Shape {
        for (self.shapes) |candidate| if (candidate.local == local) return candidate;
        return .{ .local = local };
    }

    pub fn isCandidate(self: TestOps, local: LocalId) bool {
        return switch (self.store.getLocal(local).layout_idx) {
            .bool, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .dec, .f32, .f64 => true,
            .str, .opaque_ptr, .zst, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, _ => false,
        };
    }

    pub fn paramAccess(_: TestOps, _: usize) Access {
        return .value;
    }

    pub fn borrowParam(self: TestOps, _: usize) bool {
        return self.local_alias_views;
    }

    pub fn memoryView(self: TestOps, assign: @FieldType(lir.LIR.CFStmt, "assign_ref")) ?View {
        if (self.local_alias_views and assign.op.kind == .local and !self.isCandidate(assign.target)) return .{ .source = assign.op.source, .offset = 0 };
        return null;
    }

    pub fn partOffset(self: TestOps, _: LocalId, operand: LocalId, construction: Construction) ?u32 {
        if (!self.parts or self.isCandidate(operand)) return null;
        return switch (construction) {
            .field => |index| index * 8,
            .payload => 0,
        };
    }

    pub fn carries(self: TestOps, _: LocalId, value: LocalId) bool {
        return self.parts and !self.isCandidate(value);
    }

    pub fn slotSize(self: TestOps, local: LocalId) u32 {
        return self.shape(local).size;
    }

    pub fn slotAlignment(self: TestOps, local: LocalId) u32 {
        return self.shape(local).alignment;
    }

    pub fn reachesHost(self: TestOps, stmt: CFStmtId) bool {
        return self.store.getCFStmt(stmt) == .debug;
    }

    pub fn storesElement(self: TestOps, _: LocalId, local: LocalId) bool {
        return self.parts and !self.isCandidate(local);
    }

    pub fn callAccess(_: TestOps, _: @FieldType(lir.LIR.CFStmt, "assign_call"), _: CallOperand) Access {
        return .value;
    }

    pub fn isShared(_: TestOps, _: CFStmtId) bool {
        return false;
    }

    pub fn returnAccess(_: TestOps) Access {
        return .value;
    }

    pub fn resultStorage(self: TestOps, _: LocalId) bool {
        return self.result_storage;
    }
};

/// Join point ids a fixture mints in order, like a lowerer's per-proc counter.
pub const JoinPointIds = struct {
    next: u32 = 0,

    pub fn fresh(self: *JoinPointIds) lir.LIR.JoinPointId {
        const id: lir.LIR.JoinPointId = @fromBackingInt(self.next);
        self.next += 1;
        return id;
    }
};

/// Test fixture: `loop(n)` swaps `a` and `b` and counts `i` up to `n`, then returns
/// `a - b`. `tmp` holds the old `a` within one iteration only.
pub const SwapLoop = struct {
    n: LocalId,
    a: LocalId,
    b: LocalId,
    i: LocalId,
    tmp: LocalId,
    body: CFStmtId,
    loop_body: CFStmtId,
    frame: LocalSpan,
    params: LocalSpan,

    pub fn build(store: *LirStore) Allocator.Error!SwapLoop {
        const local = struct {
            fn add(s: *LirStore) Allocator.Error!LocalId {
                return s.addLocal(.{ .layout_idx = .i64 });
            }
        }.add;
        const n = try local(store);
        const a = try local(store);
        const b = try local(store);
        const i = try local(store);
        const tmp = try local(store);
        const one = try local(store);
        const next_i = try local(store);
        const result = try local(store);
        const done = try store.addLocal(.{ .layout_idx = .bool });
        var join_points = JoinPointIds{};
        const loop_id = join_points.fresh();
        const write = struct {
            fn set(s: *LirStore, target: LocalId, value: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
                return s.addCFStmt(.{ .set_local = .{ .target = target, .value = value, .mode = .replace_existing, .next = next } }, .test_fixture);
            }
            fn literal(s: *LirStore, target: LocalId, value: i64, next: CFStmtId) Allocator.Error!CFStmtId {
                return s.addCFStmt(.{ .assign_literal = .{ .target = target, .value = .{ .i64_literal = .{ .value = value, .layout_idx = .i64 } }, .next = next } }, .test_fixture);
            }
        };

        const again = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
        var step = try write.set(store, i, next_i, again);
        step = try store.addLowLevelStmt(next_i, .num_int_add_wrap, &.{ i, one }, step, .test_fixture);
        step = try write.literal(store, one, 1, step);
        step = try write.set(store, b, tmp, step);
        step = try write.set(store, a, b, step);
        step = try store.addCFStmt(.{ .assign_ref = .{ .target = tmp, .op = lir.LIR.RefOp.local(a), .next = step } }, .test_fixture);
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const finish = try store.addLowLevelStmt(result, .num_int_sub_wrap, &.{ a, b }, ret, .test_fixture);
        const branch = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = done,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = finish }}),
            .default_branch = step,
        } }, .test_fixture);
        const loop_body = try store.addLowLevelStmt(done, .num_is_gte, &.{ i, n }, branch, .test_fixture);

        var start = try store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
        start = try write.literal(store, i, 0, start);
        start = try write.literal(store, b, 2, start);
        start = try write.literal(store, a, 1, start);
        const body = try store.addCFStmt(.{ .join = .{
            .id = loop_id,
            .params = try store.addLocalSpan(&.{ a, b, i }),
            .body = loop_body,
            .remainder = start,
        } }, .test_fixture);
        return .{
            .n = n,
            .a = a,
            .b = b,
            .i = i,
            .tmp = tmp,
            .body = body,
            .loop_body = loop_body,
            .frame = try store.addLocalSpan(&.{ a, b, i, tmp, one, next_i, result, done }),
            .params = try store.addLocalSpan(&.{n}),
        };
    }
};

test "loop-carried locals merge at the loop header and single definitions dominate" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const program = try SwapLoop.build(&store);

    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, program.params, program.frame, program.body, TestOps{ .store = &store });

    // The parameter only the prologue defines, and `tmp`, defined once per
    // iteration before every read, need no phi.
    try std.testing.expectEqual(Rep.dominating, value_plan.rep(program.n));
    try std.testing.expectEqual(Rep.dominating, value_plan.rep(program.tmp));
    // The swapped pair and the counter are redefined around the back edge.
    try std.testing.expectEqual(Rep.merged, value_plan.rep(program.a));
    try std.testing.expectEqual(Rep.merged, value_plan.rep(program.b));
    try std.testing.expectEqual(Rep.merged, value_plan.rep(program.i));
    try std.testing.expectEqualSlices(LocalId, &.{ program.a, program.b, program.i }, value_plan.mergeLocals(program.loop_body));

    value_plan.clear();
    try std.testing.expectEqual(Rep.memory, value_plan.rep(program.a));
    try std.testing.expectEqual(@as(usize, 0), value_plan.mergeLocals(program.loop_body).len);
}

test "an operand the emitter reads through an address keeps a scalar in memory" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    // `bits = to_i64_trunc(x)`: the wrapping builtin writes through a
    // pointer to `bits`, while it reads `x` as a value.
    const x = try store.addLocal(.{ .layout_idx = .f64 });
    const bits = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = bits } }, .test_fixture);
    const body = try store.addLowLevelStmt(bits, .f64_to_i64_trunc, &.{x}, ret, .test_fixture);

    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{x}), try store.addLocalSpan(&.{bits}), body, TestOps{ .store = &store });
    try std.testing.expectEqual(Rep.dominating, value_plan.rep(x));
    try std.testing.expectEqual(Rep.memory, value_plan.rep(bits));
}

test "a local live into a shared continuation from two arms merges there" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    // `v = if c then 1 else 2; ret v`, with both arms reaching one shared
    // return statement.
    const c = try store.addLocal(.{ .layout_idx = .bool });
    const v = try store.addLocal(.{ .layout_idx = .u8 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = v } }, .test_fixture);
    const literal = struct {
        fn add(s: *LirStore, target: LocalId, value: i64, next: CFStmtId) Allocator.Error!CFStmtId {
            return s.addCFStmt(.{ .assign_literal = .{ .target = target, .value = .{ .i64_literal = .{ .value = value, .layout_idx = .u8 } }, .next = next } }, .test_fixture);
        }
    }.add;
    const then_arm = try literal(&store, v, 1, ret);
    const else_arm = try literal(&store, v, 2, ret);
    const body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = c,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = then_arm }}),
        .default_branch = else_arm,
    } }, .test_fixture);

    const SharedReturn = struct {
        inner: TestOps,
        shared: CFStmtId,

        pub fn isCandidate(self: @This(), local: LocalId) bool {
            return self.inner.isCandidate(local);
        }
        pub fn paramAccess(self: @This(), index: usize) Access {
            return self.inner.paramAccess(index);
        }
        pub fn borrowParam(self: @This(), index: usize) bool {
            return self.inner.borrowParam(index);
        }
        pub fn memoryView(self: @This(), assign: @FieldType(lir.LIR.CFStmt, "assign_ref")) ?View {
            return self.inner.memoryView(assign);
        }
        pub fn partOffset(self: @This(), target: LocalId, operand: LocalId, construction: Construction) ?u32 {
            return self.inner.partOffset(target, operand, construction);
        }
        pub fn carries(self: @This(), target: LocalId, value: LocalId) bool {
            return self.inner.carries(target, value);
        }
        pub fn slotSize(self: @This(), local: LocalId) u32 {
            return self.inner.slotSize(local);
        }
        pub fn slotAlignment(self: @This(), local: LocalId) u32 {
            return self.inner.slotAlignment(local);
        }
        pub fn reachesHost(self: @This(), stmt: CFStmtId) bool {
            return self.inner.reachesHost(stmt);
        }
        pub fn storesElement(self: @This(), list: LocalId, local: LocalId) bool {
            return self.inner.storesElement(list, local);
        }
        pub fn callAccess(self: @This(), call: @FieldType(lir.LIR.CFStmt, "assign_call"), operand: CallOperand) Access {
            return self.inner.callAccess(call, operand);
        }
        pub fn isShared(self: @This(), stmt: CFStmtId) bool {
            return stmt == self.shared;
        }
        pub fn returnAccess(self: @This()) Access {
            return self.inner.returnAccess();
        }
        pub fn resultStorage(self: @This(), local: LocalId) bool {
            return self.inner.resultStorage(local);
        }
    };
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{c}), try store.addLocalSpan(&.{v}), body, SharedReturn{ .inner = .{ .store = &store }, .shared = ret });
    try std.testing.expectEqual(Rep.merged, value_plan.rep(v));
    try std.testing.expectEqualSlices(LocalId, &.{v}, value_plan.mergeLocals(ret));
}

test "issue 12505 memory aliases share immutable parameters but retain mutable snapshots" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    // The test policy admits whole-value aliases of an addressable layout,
    // as production admission does for strings.
    const input = try store.addLocal(.{ .layout_idx = .str });
    const replacement = try store.addLocal(.{ .layout_idx = .str });
    const snapshot = try store.addLocal(.{ .layout_idx = .str });
    const alias = try store.addLocal(.{ .layout_idx = .str });
    const params = try store.addLocalSpan(&.{ input, replacement });
    const frame = try store.addLocalSpan(&.{ snapshot, alias });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = alias } }, .test_fixture);
    const read_snapshot = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = lir.LIR.RefOp.local(snapshot), .next = ret } }, .test_fixture);
    const original = try store.addCFStmt(.{ .assign_ref = .{ .target = snapshot, .op = lir.LIR.RefOp.local(input), .next = read_snapshot } }, .test_fixture);
    var plan_value = Self.init(gpa);
    defer plan_value.deinit();
    const ops = TestOps{ .store = &store, .local_alias_views = true };
    try plan_value.plan(&store, params, frame, original, ops);
    try std.testing.expect(plan_value.place(input) == .parameter);
    try std.testing.expectEqual(input, plan_value.place(snapshot).view.source);
    try std.testing.expectEqual(input, plan_value.place(alias).view.source);

    // Replan the same local ids: snapshot must keep the old input bytes when
    // input changes; the later alias can still share the snapshot's storage.
    const mutate = try store.addCFStmt(.{ .set_local = .{ .target = input, .value = replacement, .mode = .replace_existing, .next = read_snapshot } }, .test_fixture);
    const modified = try store.addCFStmt(.{ .assign_ref = .{ .target = snapshot, .op = lir.LIR.RefOp.local(input), .next = mutate } }, .test_fixture);
    try plan_value.plan(&store, params, frame, modified, ops);
    try std.testing.expect(plan_value.place(input) == .slot);
    try std.testing.expect(plan_value.place(snapshot) == .slot);
    try std.testing.expectEqual(snapshot, plan_value.place(alias).view.source);

    // A parameter is initialized by the prologue even when its incoming
    // value is unused. A body assignment may not turn its slot into a view.
    const replace_parameter = try store.addCFStmt(.{ .assign_ref = .{ .target = input, .op = lir.LIR.RefOp.local(replacement), .next = original } }, .test_fixture);
    try plan_value.plan(&store, params, frame, replace_parameter, ops);
    try std.testing.expect(plan_value.place(input) == .slot);

    // A call may read the snapshot while overwriting its former owner.
    // Keeping those bytes separate also preserves the result's noalias ABI.
    const callee_param = try store.addLocal(.{ .layout_idx = .str });
    const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
    const overwrite = try store.addCFStmt(.{ .assign_call = .{ .target = input, .proc = callee, .args = try store.addLocalSpan(&.{snapshot}), .next = read_snapshot } }, .test_fixture);
    const before_call = try store.addCFStmt(.{ .assign_ref = .{ .target = snapshot, .op = lir.LIR.RefOp.local(input), .next = overwrite } }, .test_fixture);
    try plan_value.plan(&store, params, frame, before_call, ops);
    try std.testing.expect(plan_value.place(input) == .slot);
    try std.testing.expect(plan_value.place(snapshot) == .slot);
    try std.testing.expectEqual(snapshot, plan_value.place(alias).view.source);

    // Multiple incoming writes require a snapshot even when both incoming
    // values are themselves immutable.
    var join_points = JoinPointIds{};
    const join_id = join_points.fresh();
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const first = try store.addCFStmt(.{ .set_local = .{ .target = snapshot, .value = input, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const second = try store.addCFStmt(.{ .set_local = .{ .target = snapshot, .value = replacement, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const cond = try store.addLocal(.{ .layout_idx = .bool });
    const choose = try store.addCFStmt(.{ .switch_stmt = .{ .cond = cond, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = first }}), .default_branch = second } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = try store.addLocalSpan(&.{snapshot}), .body = read_snapshot, .remainder = choose } }, .test_fixture);
    try plan_value.plan(&store, try store.addLocalSpan(&.{ input, replacement, cond }), frame, join, ops);
    try std.testing.expect(plan_value.place(snapshot) == .slot);
    try std.testing.expect(plan_value.place(alias) == .slot);
}

test "issue 12819 single-definition join views are refreshed on each loop iteration" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const input = try store.addLocal(.{ .layout_idx = .str });
    const done = try store.addLocal(.{ .layout_idx = .bool });
    const joined = try store.addLocal(.{ .layout_idx = .str });
    const alias = try store.addLocal(.{ .layout_idx = .str });
    const chained = try store.addLocal(.{ .layout_idx = .str });
    var join_points = JoinPointIds{};
    const join_id = join_points.fresh();
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const initialize = try store.addCFStmt(.{ .set_local = .{ .target = joined, .value = input, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = chained } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret }}), .default_branch = initialize } }, .test_fixture);
    const chain = try store.addCFStmt(.{ .assign_ref = .{ .target = chained, .op = .local(alias), .next = branch } }, .test_fixture);
    const read = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(joined), .next = chain } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = try store.addLocalSpan(&.{joined}), .body = read, .remainder = initialize } }, .test_fixture);
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{ input, done }), try store.addLocalSpan(&.{ joined, alias, chained }), body, TestOps{ .store = &store, .local_alias_views = true });
    try std.testing.expectEqual(joined, value_plan.place(alias).view.source);
    try std.testing.expectEqual(joined, value_plan.place(chained).view.source);
}

/// A store with string locals, each defined by a call, for list literal tests.
const ListFixture = struct {
    store: LirStore,
    input: LocalId,
    callee: lir.LIR.LirProcSpecId,
    frame: std.ArrayList(LocalId) = .empty,

    fn init(gpa: Allocator) Allocator.Error!ListFixture {
        var store = LirStore.init(gpa);
        errdefer store.deinit();
        const input = try store.addLocal(.{ .layout_idx = .str });
        const param = try store.addLocal(.{ .layout_idx = .str });
        const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{param}), .ret_layout = .str }, .none);
        return .{ .store = store, .input = input, .callee = callee };
    }

    fn deinit(self: *ListFixture) void {
        self.frame.deinit(std.testing.allocator);
        self.store.deinit();
    }

    fn local(self: *ListFixture) Allocator.Error!LocalId {
        const added = try self.store.addLocal(.{ .layout_idx = .str });
        try self.frame.append(std.testing.allocator, added);
        return added;
    }

    fn call(self: *ListFixture, target: LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(.{ .assign_call = .{ .target = target, .proc = self.callee, .args = try self.store.addLocalSpan(&.{self.input}), .next = next } }, .test_fixture);
    }

    fn list(self: *ListFixture, target: LocalId, elems: []const LocalId, next: CFStmtId) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(.{ .assign_list = .{ .target = target, .elems = try self.store.addLocalSpan(elems), .next = next } }, .test_fixture);
    }

    fn ret(self: *ListFixture, value: LocalId) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    }

    fn plan(self: *ListFixture, body: CFStmtId) Allocator.Error!Self {
        var value_plan = Self.init(std.testing.allocator);
        errdefer value_plan.deinit();
        try value_plan.plan(&self.store, try self.store.addLocalSpan(&.{self.input}), try self.store.addLocalSpan(self.frame.items), body, TestOps{ .store = &self.store, .parts = true });
        return value_plan;
    }
};

test "list literal elements are defined in place in the list's allocation" {
    var fixture = try ListFixture.init(std.testing.allocator);
    defer fixture.deinit();
    const first = try fixture.local();
    const inner = try fixture.local();
    const second = try fixture.local();
    const result = try fixture.local();
    const build = try fixture.list(result, &.{ first, second }, try fixture.ret(result));
    // `second` is a construction, whose own operand starts its bytes.
    const wrap = try fixture.store.addCFStmt(.{ .assign_struct = .{ .target = second, .fields = try fixture.store.addLocalSpan(&.{inner}), .next = build } }, .test_fixture);
    const make_inner = try fixture.call(inner, wrap);
    const make_first = try fixture.call(first, make_inner);
    var value_plan = try fixture.plan(make_first);
    defer value_plan.deinit();
    try std.testing.expectEqual(ListElement{ .list = build, .index = 0 }, value_plan.place(first).element);
    try std.testing.expectEqual(ListElement{ .list = build, .index = 1 }, value_plan.place(second).element);
    try std.testing.expectEqual(View{ .source = second, .offset = 0 }, value_plan.place(inner).part);
    try std.testing.expect(value_plan.isListElement(second, .{ .list = build, .index = 1 }));
    try std.testing.expect(!value_plan.isListElement(second, .{ .list = build, .index = 0 }));
    try std.testing.expectEqual(first, value_plan.elementStart(make_first).?);
    try std.testing.expectEqual(second, value_plan.elementStart(make_inner).?);
    try std.testing.expectEqual(null, value_plan.elementStart(wrap));
    var group = value_plan.storageGroup(second);
    try std.testing.expectEqual(second, group.next().?);
    try std.testing.expectEqual(inner, group.next().?);
    try std.testing.expectEqual(null, group.next());
}

test "a list literal's own list is defined in place in the literal that holds it" {
    var fixture = try ListFixture.init(std.testing.allocator);
    defer fixture.deinit();
    const item = try fixture.local();
    const row = try fixture.local();
    const result = try fixture.local();
    const build = try fixture.list(result, &.{row}, try fixture.ret(result));
    const build_row = try fixture.list(row, &.{item}, build);
    const make_item = try fixture.call(item, build_row);
    var value_plan = try fixture.plan(make_item);
    defer value_plan.deinit();
    try std.testing.expectEqual(ListElement{ .list = build_row, .index = 0 }, value_plan.place(item).element);
    try std.testing.expectEqual(ListElement{ .list = build, .index = 0 }, value_plan.place(row).element);
    try std.testing.expectEqual(row, value_plan.elementStart(build_row).?);
}

test "a list literal copies an element it holds twice and one read after it" {
    var fixture = try ListFixture.init(std.testing.allocator);
    defer fixture.deinit();
    const twice = try fixture.local();
    const kept = try fixture.local();
    const result = try fixture.local();
    const after = try fixture.local();
    const read_after = try fixture.store.addCFStmt(.{ .assign_call = .{ .target = after, .proc = fixture.callee, .args = try fixture.store.addLocalSpan(&.{kept}), .next = try fixture.ret(result) } }, .test_fixture);
    const build = try fixture.list(result, &.{ twice, kept, twice }, read_after);
    const make_kept = try fixture.call(kept, build);
    const make_twice = try fixture.call(twice, make_kept);
    var value_plan = try fixture.plan(make_twice);
    defer value_plan.deinit();
    try std.testing.expect(value_plan.isListElement(twice, .{ .list = build, .index = 0 }));
    try std.testing.expect(!value_plan.isListElement(twice, .{ .list = build, .index = 2 }));
    try std.testing.expect(value_plan.place(kept) == .slot);
    try std.testing.expectEqual(null, value_plan.elementStart(make_kept));
}

test "a list literal copies an element computed before a statement that can reach the host" {
    var fixture = try ListFixture.init(std.testing.allocator);
    defer fixture.deinit();
    const early = try fixture.local();
    const late = try fixture.local();
    const result = try fixture.local();
    const build = try fixture.list(result, &.{ early, late }, try fixture.ret(result));
    const make_late = try fixture.call(late, build);
    const debug = try fixture.store.addCFStmt(.{ .debug = .{ .message = fixture.input, .next = make_late } }, .test_fixture);
    var value_plan = try fixture.plan(try fixture.call(early, debug));
    defer value_plan.deinit();

    try std.testing.expect(value_plan.place(early) == .slot);
    try std.testing.expectEqual(ListElement{ .list = build, .index = 1 }, value_plan.place(late).element);
    try std.testing.expectEqual(late, value_plan.elementStart(make_late).?);
}

test "a list literal copies an element computed in an earlier block" {
    var fixture = try ListFixture.init(std.testing.allocator);
    defer fixture.deinit();
    const cond = try fixture.store.addLocal(.{ .layout_idx = .u64 });
    try fixture.frame.append(std.testing.allocator, cond);
    const early = try fixture.local();
    const late = try fixture.local();
    const result = try fixture.local();
    const build = try fixture.list(result, &.{ early, late }, try fixture.ret(result));
    const make_late = try fixture.call(late, build);
    // The other branch returns without building the list.
    const leave = try fixture.ret(early);
    const branch = try fixture.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try fixture.store.addCFSwitchBranches(&.{.{ .value = 0, .body = leave }}),
        .default_branch = make_late,
    } }, .test_fixture);
    const make_early = try fixture.call(early, branch);
    const make_cond = try fixture.store.addCFStmt(.{ .assign_literal = .{ .target = cond, .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } }, .next = make_early } }, .test_fixture);
    var value_plan = try fixture.plan(make_cond);
    defer value_plan.deinit();
    try std.testing.expect(value_plan.place(early) == .slot);
    try std.testing.expectEqual(ListElement{ .list = build, .index = 1 }, value_plan.place(late).element);
}

test "construction operands are defined in place inside the aggregate that stores them" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const input = try store.addLocal(.{ .layout_idx = .str });
    const first = try store.addLocal(.{ .layout_idx = .str });
    const second = try store.addLocal(.{ .layout_idx = .str });
    const record = try store.addLocal(.{ .layout_idx = .str });
    const callee_param = try store.addLocal(.{ .layout_idx = .str });
    const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = record } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try store.addLocalSpan(&.{ first, second }), .next = ret } }, .test_fixture);
    const make_second = try store.addCFStmt(.{ .assign_call = .{ .target = second, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = build } }, .test_fixture);
    const make_first = try store.addCFStmt(.{ .assign_call = .{ .target = first, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = make_second } }, .test_fixture);
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{input}), try store.addLocalSpan(&.{ first, second, record }), make_first, TestOps{ .store = &store, .parts = true });
    try std.testing.expectEqual(View{ .source = record, .offset = 0 }, value_plan.place(first).part);
    try std.testing.expectEqual(View{ .source = record, .offset = 8 }, value_plan.place(second).part);
    try std.testing.expect(value_plan.place(record) == .slot);
    // The first part's definition begins the record's bytes; the second
    // keeps the first's alive.
    try std.testing.expectEqual(StackPlan.AliasDefinition.writes, value_plan.ownerDefinition(first));
    try std.testing.expectEqual(StackPlan.AliasDefinition.updates, value_plan.ownerDefinition(second));
    try std.testing.expectEqual(StackPlan.AliasDefinition.reads, value_plan.ownerDefinition(record));
}

test "issue 14071 a dynamic local's metadata keeps its own slot when a construction stores it" {
    const gpa = std.testing.allocator;
    for ([_]enum { record, list }{ .record, .list }) |construction| {
        var store = LirStore.init(gpa);
        defer store.deinit();
        const table = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        // Three words an aggregate stores: the dynamic value's descriptor, the
        // descriptor of the rest of its open row, and one no dynamic local reads.
        const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        const rest = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        const plain = try store.addLocal(.{ .layout_idx = .opaque_ptr });
        const shape = try store.addStmtRow(lir.LIR.ProductShape, .{
            .layouts = .empty(),
            .slots = .empty(),
            .descriptors = try store.addLocalSpan(&.{rest}),
            .positions = try store.addLocalSpan(&.{rest}),
        });
        const value = try store.addLocal(.{ .layout_idx = .str, .dyn = .{ .desc = desc, .storage = .param }, .product = shape });
        const aggregate = try store.addLocal(.{ .layout_idx = .str });
        const words = [_]LocalId{ desc, rest, plain };
        // Returning the dynamic value reads its metadata after the aggregate's
        // last use, though no statement names that metadata there.
        const ret = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
        const use = try store.addCFStmt(.{ .debug = .{ .message = aggregate, .next = ret } }, .test_fixture);
        const operands = try store.addLocalSpan(&words);
        const build = try store.addCFStmt(switch (construction) {
            .record => .{ .assign_struct = .{ .target = aggregate, .fields = operands, .next = use } },
            .list => .{ .assign_list = .{ .target = aggregate, .elems = operands, .next = use } },
        }, .test_fixture);
        var next = build;
        for (words, 0..) |word, index| {
            const entry = try store.addStmtRow(lir.LIR.DynOp, .{ .table_entry = .{ .table = table, .index = @intCast(index) } });
            next = try store.addCFStmt(.{ .dyn = .{ .target = word, .data = entry, .next = next } }, .test_fixture);
        }
        var value_plan = Self.init(gpa);
        defer value_plan.deinit();
        try value_plan.plan(&store, try store.addLocalSpan(&.{ value, table }), try store.addLocalSpan(&.{ desc, rest, plain, aggregate }), next, TestOps{ .store = &store, .parts = true });
        for ([_]LocalId{ desc, rest }) |metadata| {
            try std.testing.expect(value_plan.isAccessedOutsideStatements(metadata));
            try std.testing.expect(value_plan.place(metadata) == .slot);
        }
        try std.testing.expect(!value_plan.isAccessedOutsideStatements(plain));
        switch (construction) {
            .record => try std.testing.expectEqual(View{ .source = aggregate, .offset = 16 }, value_plan.place(plain).part),
            .list => try std.testing.expectEqual(ListElement{ .list = build, .index = 2 }, value_plan.place(plain).element),
        }
    }
}

test "a construction operand keeps its own slot while the previous aggregate is still read" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const input = try store.addLocal(.{ .layout_idx = .str });
    const done = try store.addLocal(.{ .layout_idx = .bool });
    const field = try store.addLocal(.{ .layout_idx = .str });
    const previous = try store.addLocal(.{ .layout_idx = .str });
    const record = try store.addLocal(.{ .layout_idx = .str });
    const callee_param = try store.addLocal(.{ .layout_idx = .str });
    const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
    var join_points = JoinPointIds{};
    const join_id = join_points.fresh();
    // Each iteration defines the field, then reads the record the previous
    // iteration built, then builds a new one: the field's definition must
    // not write into bytes the read still needs.
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = previous } }, .test_fixture);
    const branch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret }}), .default_branch = jump } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try store.addLocalSpan(&.{field}), .next = branch } }, .test_fixture);
    const read_previous = try store.addCFStmt(.{ .assign_call = .{ .target = previous, .proc = callee, .args = try store.addLocalSpan(&.{record}), .next = build } }, .test_fixture);
    const make_field = try store.addCFStmt(.{ .assign_call = .{ .target = field, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = read_previous } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = .empty(), .body = make_field, .remainder = jump } }, .test_fixture);
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{ input, done }), try store.addLocalSpan(&.{ field, previous, record }), body, TestOps{ .store = &store, .parts = true });
    try std.testing.expect(value_plan.place(field) == .slot);

    // Reading the record only after it is rebuilt lets the field live in it.
    const read_after = try store.addCFStmt(.{ .assign_call = .{ .target = previous, .proc = callee, .args = try store.addLocalSpan(&.{record}), .next = branch } }, .test_fixture);
    const build_first = try store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try store.addLocalSpan(&.{field}), .next = read_after } }, .test_fixture);
    const make_field_first = try store.addCFStmt(.{ .assign_call = .{ .target = field, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = build_first } }, .test_fixture);
    const reordered = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = .empty(), .body = make_field_first, .remainder = jump } }, .test_fixture);
    try value_plan.plan(&store, try store.addLocalSpan(&.{ input, done }), try store.addLocalSpan(&.{ field, previous, record }), reordered, TestOps{ .store = &store, .parts = true });
    try std.testing.expectEqual(View{ .source = record, .offset = 0 }, value_plan.place(field).part);
}

/// A loop whose parameter `param` each iteration passes to a call that
/// defines `previous`, and replaces with `next`, which the iteration defines
/// by a call or as a copy of `param`, before or after that read as `Order`
/// says.
const CarryLoop = struct {
    store: LirStore,
    input: LocalId,
    done: LocalId,
    param: LocalId,
    next: LocalId,
    previous: LocalId,

    const Order = enum { read_then_define, define_then_read, copy_param };

    fn init(gpa: Allocator) Allocator.Error!CarryLoop {
        var store = LirStore.init(gpa);
        errdefer store.deinit();
        return .{
            .input = try store.addLocal(.{ .layout_idx = .str }),
            .done = try store.addLocal(.{ .layout_idx = .bool }),
            .param = try store.addLocal(.{ .layout_idx = .str }),
            .next = try store.addLocal(.{ .layout_idx = .str }),
            .previous = try store.addLocal(.{ .layout_idx = .str }),
            .store = store,
        };
    }

    fn deinit(self: *CarryLoop) void {
        self.store.deinit();
    }

    fn plan(self: *CarryLoop, value_plan: *Self, order: Order) Allocator.Error!void {
        const store = &self.store;
        const callee_param = try store.addLocal(.{ .layout_idx = .str });
        const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
        var join_points = JoinPointIds{};
        const join_id = join_points.fresh();
        const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const write_back = try store.addCFStmt(.{ .set_local = .{ .target = self.param, .value = self.next, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
        const ret = try store.addCFStmt(.{ .ret = .{ .value = self.previous } }, .test_fixture);
        const branch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = self.done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = ret }}), .default_branch = write_back } }, .test_fixture);
        const first = switch (order) {
            .read_then_define, .copy_param => blk: {
                const define = switch (order) {
                    .copy_param => try store.addCFStmt(.{ .assign_ref = .{ .target = self.next, .op = .local(self.param), .next = branch } }, .test_fixture),
                    .read_then_define, .define_then_read => try store.addCFStmt(.{ .assign_call = .{ .target = self.next, .proc = callee, .args = try store.addLocalSpan(&.{self.input}), .next = branch } }, .test_fixture),
                };
                break :blk try store.addCFStmt(.{ .assign_call = .{ .target = self.previous, .proc = callee, .args = try store.addLocalSpan(&.{self.param}), .next = define } }, .test_fixture);
            },
            .define_then_read => blk: {
                const read = try store.addCFStmt(.{ .assign_call = .{ .target = self.previous, .proc = callee, .args = try store.addLocalSpan(&.{self.param}), .next = branch } }, .test_fixture);
                break :blk try store.addCFStmt(.{ .assign_call = .{ .target = self.next, .proc = callee, .args = try store.addLocalSpan(&.{self.input}), .next = read } }, .test_fixture);
            },
        };
        const enter = try store.addCFStmt(.{ .set_local = .{ .target = self.param, .value = self.input, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
        const loop = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = try store.addLocalSpan(&.{self.param}), .body = first, .remainder = enter } }, .test_fixture);
        try value_plan.plan(store, try store.addLocalSpan(&.{ self.input, self.done }), try store.addLocalSpan(&.{ self.param, self.next, self.previous }), loop, TestOps{ .store = store, .parts = true });
    }
};

test "issue 13472 a loop parameter's next value is defined in the parameter's storage" {
    const gpa = std.testing.allocator;
    var loop = try CarryLoop.init(gpa);
    defer loop.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try loop.plan(&value_plan, .read_then_define);
    try std.testing.expectEqual(View{ .source = loop.param, .offset = 0 }, value_plan.place(loop.next).carried);
    try std.testing.expect(value_plan.place(loop.param) == .slot);
    try std.testing.expectEqual(StackPlan.AliasDefinition.writes, value_plan.ownerDefinition(loop.next));
}

test "issue 13472 a loop parameter read after its next value is defined keeps the value apart" {
    const gpa = std.testing.allocator;
    var loop = try CarryLoop.init(gpa);
    defer loop.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try loop.plan(&value_plan, .define_then_read);
    try std.testing.expect(value_plan.place(loop.next) == .slot);
}

test "issue 13472 a loop parameter passed along unchanged is copied nowhere" {
    const gpa = std.testing.allocator;
    var loop = try CarryLoop.init(gpa);
    defer loop.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try loop.plan(&value_plan, .copy_param);
    try std.testing.expectEqual(View{ .source = loop.param, .offset = 0 }, value_plan.place(loop.next).carried);
}

test "a returned construction is built in the caller's result storage together with its parts" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const input = try store.addLocal(.{ .layout_idx = .str });
    const first = try store.addLocal(.{ .layout_idx = .str });
    const second = try store.addLocal(.{ .layout_idx = .str });
    const record = try store.addLocal(.{ .layout_idx = .str });
    const callee_param = try store.addLocal(.{ .layout_idx = .str });
    const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
    const ret = try store.addCFStmt(.{ .ret = .{ .value = record } }, .test_fixture);
    // Reference counting between the definition and the return writes no
    // local's bytes.
    const release = try store.addCFStmt(.{ .decref = .{
        .value = input,
        .rc = try store.addRcHelperRef(.{ .concrete = .{ .op = .decref, .layout_idx = .str } }),
        .next = ret,
    } }, .test_fixture);
    const build = try store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try store.addLocalSpan(&.{ first, second }), .next = release } }, .test_fixture);
    const make_second = try store.addCFStmt(.{ .assign_call = .{ .target = second, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = build } }, .test_fixture);
    const make_first = try store.addCFStmt(.{ .assign_call = .{ .target = first, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = make_second } }, .test_fixture);
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{input}), try store.addLocalSpan(&.{ first, second, record }), make_first, TestOps{ .store = &store, .parts = true, .result_storage = true });
    try std.testing.expect(value_plan.place(record) == .result);
    try std.testing.expectEqual(View{ .source = record, .offset = 0 }, value_plan.place(first).part);
    try std.testing.expectEqual(View{ .source = record, .offset = 8 }, value_plan.place(second).part);

    // Without a result pointer the record keeps its own slot.
    try value_plan.plan(&store, try store.addLocalSpan(&.{input}), try store.addLocalSpan(&.{ first, second, record }), make_first, TestOps{ .store = &store, .parts = true });
    try std.testing.expect(value_plan.place(record) == .slot);
}

test "only a call result the next statement returns is defined in the caller's result storage" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();
    const input = try store.addLocal(.{ .layout_idx = .str });
    const kept = try store.addLocal(.{ .layout_idx = .str });
    const returned = try store.addLocal(.{ .layout_idx = .str });
    const callee_param = try store.addLocal(.{ .layout_idx = .str });
    const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
    // `kept` is read by the second call before anything returns it, so it
    // must not occupy the storage the second call's result is written to.
    const ret = try store.addCFStmt(.{ .ret = .{ .value = returned } }, .test_fixture);
    const make_returned = try store.addCFStmt(.{ .assign_call = .{ .target = returned, .proc = callee, .args = try store.addLocalSpan(&.{kept}), .next = ret } }, .test_fixture);
    const make_kept = try store.addCFStmt(.{ .assign_call = .{ .target = kept, .proc = callee, .args = try store.addLocalSpan(&.{input}), .next = make_returned } }, .test_fixture);
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try value_plan.plan(&store, try store.addLocalSpan(&.{input}), try store.addLocalSpan(&.{ kept, returned }), make_kept, TestOps{ .store = &store, .result_storage = true });
    try std.testing.expect(value_plan.place(returned) == .result);
    try std.testing.expect(value_plan.place(kept) == .slot);
}

/// A loop whose exit returns its parameter wrapped in a record:
///
///     loop(param):
///         switch done:
///             1 => wrapped = { param }; ret wrapped
///                  (returns_argument_alias: alias = param; wrapped = { alias })
///             _ =>
///                 piece = callee(input)            (returns_piece_too)
///                 next = callee(param)
///                 switch done:                     (returns_piece_too)
///                     1 => other = { piece }; ret other
///                     _ => set param := next; jump loop
///     set param := input; jump loop
///
/// With `returns_argument_alias`, `param` is the procedure's own parameter,
/// as tail-call elimination leaves a self-recursive procedure, and the loop is
/// entered without setting it.
const ResultLoop = struct {
    store: LirStore,
    input: LocalId,
    done: LocalId,
    param: LocalId,
    next: LocalId,
    wrapped: LocalId,
    piece: LocalId,
    other: LocalId,
    alias: LocalId,

    const Shape = enum { returns_param, returns_piece_too, returns_argument_alias };

    fn init(gpa: Allocator) Allocator.Error!ResultLoop {
        var store = LirStore.init(gpa);
        errdefer store.deinit();
        return .{
            .input = try store.addLocal(.{ .layout_idx = .str }),
            .done = try store.addLocal(.{ .layout_idx = .bool }),
            .param = try store.addLocal(.{ .layout_idx = .str }),
            .next = try store.addLocal(.{ .layout_idx = .str }),
            .wrapped = try store.addLocal(.{ .layout_idx = .str }),
            .piece = try store.addLocal(.{ .layout_idx = .str }),
            .other = try store.addLocal(.{ .layout_idx = .str }),
            .alias = try store.addLocal(.{ .layout_idx = .str }),
            .store = store,
        };
    }

    fn deinit(self: *ResultLoop) void {
        self.store.deinit();
    }

    fn plan(self: *ResultLoop, value_plan: *Self, shape: Shape, result_storage: bool) Allocator.Error!void {
        const store = &self.store;
        const callee_param = try store.addLocal(.{ .layout_idx = .str });
        const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
        var join_points = JoinPointIds{};
        const join_id = join_points.fresh();
        const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const write_back = try store.addCFStmt(.{ .set_local = .{ .target = self.param, .value = self.next, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
        const after_next = switch (shape) {
            .returns_param, .returns_argument_alias => write_back,
            .returns_piece_too => blk: {
                const ret_other = try store.addCFStmt(.{ .ret = .{ .value = self.other } }, .test_fixture);
                const build_other = try store.addCFStmt(.{ .assign_struct = .{ .target = self.other, .fields = try store.addLocalSpan(&.{self.piece}), .next = ret_other } }, .test_fixture);
                break :blk try store.addCFStmt(.{ .switch_stmt = .{ .cond = self.done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = build_other }}), .default_branch = write_back } }, .test_fixture);
            },
        };
        const make_next = try store.addCFStmt(.{ .assign_call = .{ .target = self.next, .proc = callee, .args = try store.addLocalSpan(&.{self.param}), .next = after_next } }, .test_fixture);
        const step = switch (shape) {
            .returns_param, .returns_argument_alias => make_next,
            .returns_piece_too => try store.addCFStmt(.{ .assign_call = .{ .target = self.piece, .proc = callee, .args = try store.addLocalSpan(&.{self.input}), .next = make_next } }, .test_fixture),
        };
        const ret_wrapped = try store.addCFStmt(.{ .ret = .{ .value = self.wrapped } }, .test_fixture);
        const exit = switch (shape) {
            .returns_param, .returns_piece_too => try store.addCFStmt(.{ .assign_struct = .{ .target = self.wrapped, .fields = try store.addLocalSpan(&.{self.param}), .next = ret_wrapped } }, .test_fixture),
            .returns_argument_alias => blk: {
                const build_wrapped = try store.addCFStmt(.{ .assign_struct = .{ .target = self.wrapped, .fields = try store.addLocalSpan(&.{self.alias}), .next = ret_wrapped } }, .test_fixture);
                break :blk try store.addCFStmt(.{ .assign_ref = .{ .target = self.alias, .op = .local(self.param), .next = build_wrapped } }, .test_fixture);
            },
        };
        const branch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = self.done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = exit }}), .default_branch = step } }, .test_fixture);
        const enter = switch (shape) {
            .returns_param, .returns_piece_too => try store.addCFStmt(.{ .set_local = .{ .target = self.param, .value = self.input, .mode = .initialize_join_param, .next = jump } }, .test_fixture),
            .returns_argument_alias => jump,
        };
        const loop = try store.addCFStmt(.{ .join = .{ .id = join_id, .params = try store.addLocalSpan(&.{self.param}), .body = branch, .remainder = enter } }, .test_fixture);
        const params = switch (shape) {
            .returns_param, .returns_piece_too => try store.addLocalSpan(&.{ self.input, self.done }),
            .returns_argument_alias => try store.addLocalSpan(&.{ self.param, self.input, self.done }),
        };
        const frame = switch (shape) {
            .returns_param => try store.addLocalSpan(&.{ self.param, self.next, self.wrapped }),
            .returns_piece_too => try store.addLocalSpan(&.{ self.param, self.next, self.wrapped, self.piece, self.other }),
            .returns_argument_alias => try store.addLocalSpan(&.{ self.next, self.wrapped, self.alias }),
        };
        const local_alias_views = switch (shape) {
            .returns_param, .returns_piece_too => false,
            .returns_argument_alias => true,
        };
        try value_plan.plan(store, params, frame, loop, TestOps{ .store = store, .local_alias_views = local_alias_views, .parts = true, .result_storage = result_storage });
    }
};

test "issue 13472 a loop parameter the loop's exit returns wrapped lives in the caller's result storage" {
    const gpa = std.testing.allocator;
    var loop = try ResultLoop.init(gpa);
    defer loop.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try loop.plan(&value_plan, .returns_param, true);
    try std.testing.expect(value_plan.place(loop.wrapped) == .result);
    try std.testing.expectEqual(View{ .source = loop.wrapped, .offset = 0 }, value_plan.place(loop.param).part);

    // Without a result pointer the parameter keeps its own slot.
    try loop.plan(&value_plan, .returns_param, false);
    try std.testing.expect(value_plan.place(loop.param) == .slot);
}

test "issue 13472 a loop parameter read after another result's operand is written keeps apart from it" {
    const gpa = std.testing.allocator;
    var loop = try ResultLoop.init(gpa);
    defer loop.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try loop.plan(&value_plan, .returns_piece_too, true);
    // `piece` is written while the parameter is still to be read, and both
    // would occupy the first bytes of the result storage.
    try std.testing.expect(value_plan.place(loop.other) == .result);
    const param_in_result = value_plan.place(loop.param) == .part;
    const piece_in_result = value_plan.place(loop.piece) == .part;
    try std.testing.expect(param_in_result or piece_in_result);
    try std.testing.expect(!(param_in_result and piece_in_result));
}

test "issue 13472 a self-recursive procedure's parameter returned through an alias lives in the caller's result storage" {
    const gpa = std.testing.allocator;
    var loop = try ResultLoop.init(gpa);
    defer loop.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try loop.plan(&value_plan, .returns_argument_alias, true);
    try std.testing.expect(value_plan.place(loop.wrapped) == .result);
    try std.testing.expectEqual(View{ .source = loop.wrapped, .offset = 0 }, value_plan.place(loop.param).part);
    try std.testing.expectEqual(View{ .source = loop.wrapped, .offset = 0 }, value_plan.place(loop.alias).view);
}

/// Test fixture: `branches(input, done)` returns a record built in each branch
/// of a switch, from call results the branches or the code before the switch
/// compute from `input`.
const BranchReturns = struct {
    store: LirStore,
    input: LocalId,
    done: LocalId,
    first: LocalId,
    second: LocalId,
    wrapped: LocalId,

    const Shape = enum {
        /// Each branch calls, then returns its call's result wrapped.
        one_operand_per_branch,
        /// Both calls come first, and the branches wrap both results in
        /// opposite orders.
        swapped_operands,
    };

    fn init(gpa: Allocator) Allocator.Error!BranchReturns {
        var store = LirStore.init(gpa);
        errdefer store.deinit();
        return .{
            .input = try store.addLocal(.{ .layout_idx = .str }),
            .done = try store.addLocal(.{ .layout_idx = .bool }),
            .first = try store.addLocal(.{ .layout_idx = .str }),
            .second = try store.addLocal(.{ .layout_idx = .str }),
            .wrapped = try store.addLocal(.{ .layout_idx = .str }),
            .store = store,
        };
    }

    fn deinit(self: *BranchReturns) void {
        self.store.deinit();
    }

    fn plan(self: *BranchReturns, value_plan: *Self, shape: Shape) Allocator.Error!void {
        const store = &self.store;
        const callee_param = try store.addLocal(.{ .layout_idx = .str });
        const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
        const args = try store.addLocalSpan(&.{self.input});
        const ret_first = try store.addCFStmt(.{ .ret = .{ .value = self.wrapped } }, .test_fixture);
        const ret_second = try store.addCFStmt(.{ .ret = .{ .value = self.wrapped } }, .test_fixture);
        const body = switch (shape) {
            .one_operand_per_branch => blk: {
                const wrap_first = try store.addCFStmt(.{ .assign_struct = .{ .target = self.wrapped, .fields = try store.addLocalSpan(&.{self.first}), .next = ret_first } }, .test_fixture);
                const wrap_second = try store.addCFStmt(.{ .assign_struct = .{ .target = self.wrapped, .fields = try store.addLocalSpan(&.{self.second}), .next = ret_second } }, .test_fixture);
                const call_first = try store.addCFStmt(.{ .assign_call = .{ .target = self.first, .proc = callee, .args = args, .next = wrap_first } }, .test_fixture);
                const call_second = try store.addCFStmt(.{ .assign_call = .{ .target = self.second, .proc = callee, .args = args, .next = wrap_second } }, .test_fixture);
                break :blk try store.addCFStmt(.{ .switch_stmt = .{ .cond = self.done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = call_first }}), .default_branch = call_second } }, .test_fixture);
            },
            .swapped_operands => blk: {
                const wrap_in_order = try store.addCFStmt(.{ .assign_struct = .{ .target = self.wrapped, .fields = try store.addLocalSpan(&.{ self.first, self.second }), .next = ret_first } }, .test_fixture);
                const wrap_swapped = try store.addCFStmt(.{ .assign_struct = .{ .target = self.wrapped, .fields = try store.addLocalSpan(&.{ self.second, self.first }), .next = ret_second } }, .test_fixture);
                const branch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = self.done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = wrap_in_order }}), .default_branch = wrap_swapped } }, .test_fixture);
                const call_second = try store.addCFStmt(.{ .assign_call = .{ .target = self.second, .proc = callee, .args = args, .next = branch } }, .test_fixture);
                break :blk try store.addCFStmt(.{ .assign_call = .{ .target = self.first, .proc = callee, .args = args, .next = call_second } }, .test_fixture);
            },
        };
        const params = try store.addLocalSpan(&.{ self.input, self.done });
        const frame = try store.addLocalSpan(&.{ self.first, self.second, self.wrapped });
        try value_plan.plan(store, params, frame, body, TestOps{ .store = store, .parts = true, .result_storage = true });
    }
};

test "issue 13472 a result each branch defines and returns lives in the caller's result storage with its operands" {
    const gpa = std.testing.allocator;
    var branches = try BranchReturns.init(gpa);
    defer branches.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try branches.plan(&value_plan, .one_operand_per_branch);
    try std.testing.expect(value_plan.place(branches.wrapped) == .result);
    try std.testing.expectEqual(View{ .source = branches.wrapped, .offset = 0 }, value_plan.place(branches.first).part);
    try std.testing.expectEqual(View{ .source = branches.wrapped, .offset = 0 }, value_plan.place(branches.second).part);
}

test "issue 13472 an operand another definition of its result reads elsewhere keeps its own slot" {
    const gpa = std.testing.allocator;
    var branches = try BranchReturns.init(gpa);
    defer branches.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try branches.plan(&value_plan, .swapped_operands);
    // Each branch's definition writes the first bytes of the result while it
    // still reads the operand the other branch would keep there.
    try std.testing.expect(value_plan.place(branches.wrapped) == .result);
    try std.testing.expect(value_plan.place(branches.first) == .slot);
    try std.testing.expect(value_plan.place(branches.second) == .slot);
}

/// Test fixture: a procedure that builds an inner record of two operands and
/// returns an outer record that stores the first of them, one more operand,
/// and, for `.stores_inner`, the inner record itself.
const SharedOperand = struct {
    store: LirStore,
    input: LocalId,
    shared: LocalId,
    other: LocalId,
    inner: LocalId,
    outer: LocalId,

    const Use = enum { stores_inner, releases_inner_after, drops_inner };

    fn init(gpa: Allocator) Allocator.Error!SharedOperand {
        var store = LirStore.init(gpa);
        errdefer store.deinit();
        return .{
            .input = try store.addLocal(.{ .layout_idx = .str }),
            .shared = try store.addLocal(.{ .layout_idx = .str }),
            .other = try store.addLocal(.{ .layout_idx = .str }),
            .inner = try store.addLocal(.{ .layout_idx = .str }),
            .outer = try store.addLocal(.{ .layout_idx = .str }),
            .store = store,
        };
    }

    fn deinit(self: *SharedOperand) void {
        self.store.deinit();
    }

    /// The outer record's operands are 8 bytes each from offset 0, and the
    /// inner record's 16 bytes start with `shared`.
    fn plan(self: *SharedOperand, value_plan: *Self, use: Use, inner_alignment: u32) Allocator.Error!void {
        const store = &self.store;
        const callee_param = try store.addLocal(.{ .layout_idx = .str });
        const callee = try store.addProcSpec(.{ .name = .fromRaw(1), .identity = lir.LIR.ProcIdentity.forTest(1), .args = try store.addLocalSpan(&.{callee_param}), .ret_layout = .str }, .none);
        const args = try store.addLocalSpan(&.{self.input});
        var next = try store.addCFStmt(.{ .ret = .{ .value = self.outer } }, .test_fixture);
        if (use == .releases_inner_after) next = try store.addCFStmt(.{ .decref = .{
            .value = self.inner,
            .rc = try store.addRcHelperRef(.{ .concrete = .{ .op = .decref, .layout_idx = .str } }),
            .next = next,
        } }, .test_fixture);
        const fields = switch (use) {
            .stores_inner => try store.addLocalSpan(&.{ self.input, self.shared, self.input, self.inner }),
            .releases_inner_after, .drops_inner => try store.addLocalSpan(&.{ self.input, self.shared, self.input }),
        };
        next = try store.addCFStmt(.{ .assign_struct = .{ .target = self.outer, .fields = fields, .next = next } }, .test_fixture);
        next = try store.addCFStmt(.{ .assign_struct = .{ .target = self.inner, .fields = try store.addLocalSpan(&.{ self.shared, self.other }), .next = next } }, .test_fixture);
        next = try store.addCFStmt(.{ .assign_call = .{ .target = self.other, .proc = callee, .args = args, .next = next } }, .test_fixture);
        const body = try store.addCFStmt(.{ .assign_call = .{ .target = self.shared, .proc = callee, .args = args, .next = next } }, .test_fixture);
        // The outer record has two definitions, so its operands are placed as
        // a result's and not as a part's.
        const other_ret = try store.addCFStmt(.{ .ret = .{ .value = self.outer } }, .test_fixture);
        const other_build = try store.addCFStmt(.{ .assign_struct = .{ .target = self.outer, .fields = try store.addLocalSpan(&.{self.input}), .next = other_ret } }, .test_fixture);
        const done = try store.addLocal(.{ .layout_idx = .bool });
        const branch = try store.addCFStmt(.{ .switch_stmt = .{ .cond = done, .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = other_build }}), .default_branch = body } }, .test_fixture);
        const params = try store.addLocalSpan(&.{ self.input, done });
        const frame = try store.addLocalSpan(&.{ self.shared, self.other, self.inner, self.outer });
        try value_plan.plan(store, params, frame, branch, TestOps{ .store = store, .parts = true, .result_storage = true, .shapes = &.{
            .{ .local = self.inner, .size = 16, .alignment = inner_alignment },
            .{ .local = self.outer, .size = 40 },
        } });
    }
};

test "issue 14353 a record whose operand its enclosing result also stores is placed at its own offset" {
    const gpa = std.testing.allocator;
    var records = try SharedOperand.init(gpa);
    defer records.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    // Leaving `shared` at offset 8 of the result would put the inner record
    // where the result's third field is written.
    try records.plan(&value_plan, .stores_inner, 8);
    try std.testing.expect(value_plan.place(records.outer) == .result);
    try std.testing.expectEqual(View{ .source = records.outer, .offset = 24 }, value_plan.place(records.inner).part);
    try std.testing.expectEqual(View{ .source = records.outer, .offset = 24 }, value_plan.place(records.shared).part);
    try std.testing.expectEqual(View{ .source = records.outer, .offset = 32 }, value_plan.place(records.other).part);
}

test "issue 14353 a record read after its operand is stored in a result keeps its own slot" {
    const gpa = std.testing.allocator;
    var records = try SharedOperand.init(gpa);
    defer records.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try records.plan(&value_plan, .releases_inner_after, 8);
    try std.testing.expect(value_plan.place(records.inner) == .slot);

    // Nothing reads the record once the result stores its operand.
    try records.plan(&value_plan, .drops_inner, 8);
    try std.testing.expectEqual(View{ .source = records.outer, .offset = 8 }, value_plan.place(records.inner).part);
}

test "issue 14353 a record keeps its own slot where the result storage would not align it" {
    const gpa = std.testing.allocator;
    var records = try SharedOperand.init(gpa);
    defer records.deinit();
    var value_plan = Self.init(gpa);
    defer value_plan.deinit();
    try records.plan(&value_plan, .drops_inner, 16);
    try std.testing.expect(value_plan.place(records.inner) == .slot);
}
