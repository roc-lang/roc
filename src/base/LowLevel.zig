//! Shared canonical primitive-op vocabulary for canonicalization and LIR.
//!
//! This is the single source of truth for primitive names. Backends may still
//! reject specific ops that should have been lowered away earlier, but there is
//! no separate semantic/backend enum pair.

const std = @import("std");
const numeric_conversion = @import("numeric_conversion.zig");

/// Canonical primitive operations shared across canonicalization and LIR/codegen.
pub const LowLevel = enum(u16) {
    // String operations
    str_is_eq,
    str_static_small_word_caseless_eq,
    str_concat,
    /// `str_concat` for a piece a generated rendering joins onto the string
    /// it is building: the same result and the same ownership effect, reached
    /// through a backend entry point that is a bare call into the shared
    /// concatenation routine, with no small-string fast path for the
    /// optimizer to copy at each of the many sites a rendering has.
    str_append,
    str_contains,
    str_trim,
    str_trim_start,
    str_trim_end,
    str_caseless_ascii_equals,
    str_with_ascii_lowercased,
    str_with_ascii_uppercased,
    str_starts_with,
    str_ends_with,
    str_repeat,
    str_drop_prefix,
    str_drop_prefix_caseless_ascii,
    str_drop_suffix,
    str_split_first,
    str_split_last,
    str_count_utf8_bytes,
    str_get_utf8_byte_unsafe,
    str_substring_unsafe,
    str_with_capacity,
    str_reserve,
    str_release_excess_capacity,
    str_to_utf8,
    str_from_utf8_lossy,
    str_from_utf8_validated,
    str_from_utf16_le_short,
    str_from_utf16_be_short,
    str_from_utf32_le_short,
    str_from_utf32_be_short,
    str_from_utf8,
    str_split_on,
    str_join_with,
    /// An interpolated `Str` literal's parts (its non-empty segments and its
    /// values, in order, any number of them) written once: the lengths summed,
    /// one string allocated, each part copied in. Every part is borrowed.
    str_from_parts,
    str_inspect,

    // Numeric to_str operations
    u8_to_str,
    i8_to_str,
    u16_to_str,
    i16_to_str,
    u32_to_str,
    i32_to_str,
    u64_to_str,
    i64_to_str,
    u128_to_str,
    i128_to_str,
    dec_to_str,
    f32_to_str,
    f64_to_str,

    // List operations
    list_len,
    list_capacity,
    list_get_unsafe,
    /// `List.prefetched`: the same list, with a hint that the item at an
    /// index is about to be read or written. LIR lowering splits it into
    /// `list_prefetch` on the list and an alias of the list, so no later
    /// stage sees this operation.
    list_prefetched,
    /// The hint half of `list_prefetched`, created only by LIR lowering. It
    /// reads nothing and changes nothing; a backend with no prefetch
    /// instruction emits no code for it, and an index outside the list is
    /// harmless.
    list_prefetch,
    list_append_unsafe,
    list_concat,
    list_append_range_within,
    list_copy_range_within,
    list_append_range_within_unsafe,
    list_append_sublist,
    list_append_le_bytes,
    list_append_le_bytes_unsafe,
    list_slack_unique,
    list_owned_unique,
    list_set_in_place_unsafe,
    list_with_capacity,
    list_drop_at,
    list_sublist,
    list_sublist_borrowed,
    list_set,
    list_replace_unsafe,
    list_swap,
    list_prepend,
    list_reverse,
    list_reserve,
    list_reserve_for_append,
    list_release_excess_capacity,
    /// `List.clear`: the list with every item removed, keeping its
    /// allocation and capacity when it is uniquely owned, and allocating the
    /// capacity static data records when it is static data. Every backend
    /// runs it as the `listClear` builtin, whose result is never a slice and
    /// never shared, so unlike `list_sublist` the result is born unique.
    list_clear,
    list_map_prepare_reuse,
    /// Whether `List.map` may write its output into the prepared list's
    /// allocation. Its second operand is `typeOnlyOperands`' output list,
    /// whose item type is the one the in-place loop writes.
    list_map_can_reuse,
    /// Retypes the prepared list to the output list's type, which its
    /// type-only second operand has.
    list_map_cast_unsafe,
    /// `list_move_out_unsafe` for a buffer retyped to `List.map`'s output item.
    /// Its third operand is `typeOnlyOperands`' input list, the list the
    /// buffer was retyped from: the buffer's type does not say what its
    /// unwritten slots hold, so this operand tells Lambda Solved.
    list_map_extract_unsafe,
    list_map_write_unsafe,
    /// Moves the item at an index out of a uniquely owned list's buffer. The
    /// result is an item of the list's own type.
    list_move_out_unsafe,
    /// Sets a uniquely owned, non-slice list's length to one no greater than
    /// its current length, keeping its capacity and releasing nothing: the
    /// caller has already moved out or released every item past the new
    /// length.
    list_set_len_unsafe,
    /// Whether the list's item layout occupies at most the given number of
    /// bytes: 1 or 0. A `match` on it with a literal bound folds at lowering
    /// (see `layoutResolved`); anywhere else a backend answers it from the
    /// item layout it builds for.
    list_item_size_at_most,

    // Bool operations
    bool_not,
    /// The same Bool, marking the branch it decides as the one control is
    /// expected to take. `if` lowering erases it into the switch's cold
    /// default arm; anywhere else it is the identity.
    bool_likely,

    // Hasher operations
    dict_pseudo_seed,
    hasher_finish,
    hasher_write_bool,
    hasher_write_u8,
    hasher_write_u16,
    hasher_write_u32,
    hasher_write_u64,
    hasher_write_u128,
    hasher_write_i8,
    hasher_write_i16,
    hasher_write_i32,
    hasher_write_i64,
    hasher_write_i128,
    hasher_write_f32,
    hasher_write_f64,
    hasher_write_dec,
    hasher_write_bytes,
    hasher_write_str,

    // Crypto operations
    crypto_sha256_hash_bytes,
    crypto_sha256_hasher_empty,
    crypto_sha256_hasher_write,
    crypto_sha256_hasher_finish,
    crypto_blake3_hash_bytes,
    crypto_blake3_hasher_empty,
    crypto_blake3_hasher_write,
    crypto_blake3_hasher_finish,
    crypto_digest_is_eq,

    // Numeric comparison operations
    num_is_eq,
    num_is_gt,
    num_is_gte,
    num_is_lt,
    num_is_lte,

    // Numeric arithmetic operations
    num_negate,
    num_abs,
    num_abs_diff,
    num_plus,
    num_minus,
    num_times,
    num_int_add_wrap,
    num_int_add_crash_on_overflow,
    num_int_add_overflows,
    num_int_add_proven_cannot_overflow,
    num_int_sub_wrap,
    num_int_sub_crash_on_overflow,
    num_int_sub_overflows,
    num_int_sub_proven_cannot_overflow,
    num_int_mul_wrap,
    num_int_mul_crash_on_overflow,
    num_int_mul_overflows,
    num_int_mul_proven_cannot_overflow,
    /// The high 128 bits of the 256-bit product of two U128 operands. Only
    /// the compiler emits it, when it lowers a 128-bit division by a constant
    /// or a Dec multiplication by a literal (`src/lir/constant_operands.zig`).
    u128_mul_high,
    num_float_add,
    num_float_sub,
    num_float_mul,
    dec_mul,
    /// Multiply, rescale toward zero, and clamp to the signed Dec bounds.
    dec_mul_saturated,
    num_div_by,
    num_div_by_checked,
    num_div_trunc_by,
    num_div_trunc_by_checked,
    num_rem_by,
    num_rem_by_checked,
    num_mod_by,
    num_mod_by_checked,
    num_negate_checked,
    num_abs_checked,
    num_pow,
    num_atan2,
    num_sqrt,
    num_sin,
    num_cos,
    num_tan,
    num_asin,
    num_acos,
    num_atan,
    num_floor,
    num_ceiling,
    f32_to_bits,
    f32_from_bits,
    f64_to_bits,
    f64_from_bits,

    // Bitwise shift operations
    num_shift_left_by,
    num_shift_right_by,
    num_shift_right_zf_by,

    // Bitwise logical operations
    num_bitwise_and,
    num_bitwise_or,
    num_bitwise_xor,
    num_bitwise_not,

    // Bit-counting operations (integer types only). Each takes an integer
    // operand and returns a U8, regardless of the operand's width.
    num_count_one_bits,
    num_count_leading_zero_bits,
    num_count_trailing_zero_bits,

    // Read a little-endian integer out of a byte list. The result layout
    // carries the width, so a single low-level op serves every multi-byte
    // integer type. The bounds check lives in the Roc wrapper, so this op
    // requires the caller to have proven the bytes are in range.
    num_from_le_bytes_unchecked,

    // Fixed-width integer SIMD operations. Lane width and signedness are
    // carried by the operand/result layouts; these operations never encode a
    // concrete vector type in their identity.
    // Load 16 bytes from a list, indexed in its element units. The input list
    // layout commits the stride (bytes or typed integer lanes).
    simd_load_16_unchecked,
    simd_store_16_unchecked,
    simd_append_16,
    simd_splat,
    simd_get_lane_unchecked,
    simd_with_lane_unchecked,
    simd_to_u128_bits,
    simd_from_u128_bits,
    simd_add_wrap,
    simd_sub_wrap,
    simd_add_sat,
    simd_sub_sat,
    simd_neg_wrap,
    simd_abs_wrap,
    simd_min,
    simd_max,
    simd_abs_diff,
    simd_avg_rounded,
    simd_mul_wrap,
    simd_mul_high,
    simd_mul_q15_sat,
    simd_mul_wide_lo,
    simd_mul_wide_hi,
    simd_dot_pairs,
    simd_dot_pairs_sat,
    simd_sad,
    simd_and,
    simd_or,
    simd_xor,
    simd_not,
    simd_bit_select,
    simd_eq_lanes,
    simd_gt_lanes,
    simd_gte_lanes,
    simd_bitmask,
    simd_shl_wrap,
    simd_shr_wrap,
    simd_shr_zf_wrap,
    simd_shr_rounded,
    simd_interleave_lo,
    simd_interleave_hi,
    simd_even_lanes,
    simd_odd_lanes,
    simd_reverse_lanes,
    simd_table_lookup,
    simd_concat_shift_bytes,
    simd_widen_lo,
    simd_widen_hi,
    simd_pairwise_add_widen,
    simd_narrow_wrap,
    simd_narrow_sat,
    simd_sum_lanes,
    simd_sum_lanes_wrap,
    simd_clmul_lo,
    simd_clmul_hi,
    // Numeric parsing operations
    u8_from_str,
    i8_from_str,
    u16_from_str,
    i16_from_str,
    u32_from_str,
    i32_from_str,
    u64_from_str,
    i64_from_str,
    u128_from_str,
    i128_from_str,
    dec_from_str,
    dec_to_attos,
    dec_from_attos,
    f32_from_str,
    f64_from_str,
    // Prefix numeric parsing: parse the longest numeric prefix and return
    // `{ err : U8, rest : Str | List(U8), value : T }`.
    u8_from_str_prefix,
    u8_from_utf8_prefix,
    i8_from_str_prefix,
    i8_from_utf8_prefix,
    u16_from_str_prefix,
    u16_from_utf8_prefix,
    i16_from_str_prefix,
    i16_from_utf8_prefix,
    u32_from_str_prefix,
    u32_from_utf8_prefix,
    i32_from_str_prefix,
    i32_from_utf8_prefix,
    u64_from_str_prefix,
    u64_from_utf8_prefix,
    i64_from_str_prefix,
    i64_from_utf8_prefix,
    u128_from_str_prefix,
    u128_from_utf8_prefix,
    i128_from_str_prefix,
    i128_from_utf8_prefix,
    dec_from_str_prefix,
    dec_from_utf8_prefix,
    f32_from_str_prefix,
    f32_from_utf8_prefix,
    f64_from_str_prefix,
    f64_from_utf8_prefix,

    // Numeric conversion operations (U8)
    u8_to_i8_wrap,
    u8_to_i8_try,
    u8_to_i16,
    u8_to_i32,
    u8_to_i64,
    u8_to_i128,
    u8_to_u16,
    u8_to_u32,
    u8_to_u64,
    u8_to_u128,
    u8_to_f32,
    u8_to_f64,
    u8_to_dec,

    // Numeric conversion operations (I8)
    i8_to_i16,
    i8_to_i32,
    i8_to_i64,
    i8_to_i128,
    i8_to_u8_wrap,
    i8_to_u8_try,
    i8_to_u16_wrap,
    i8_to_u16_try,
    i8_to_u32_wrap,
    i8_to_u32_try,
    i8_to_u64_wrap,
    i8_to_u64_try,
    i8_to_u128_wrap,
    i8_to_u128_try,
    i8_to_f32,
    i8_to_f64,
    i8_to_dec,

    // Numeric conversion operations (U16)
    u16_to_i8_wrap,
    u16_to_i8_try,
    u16_to_i16_wrap,
    u16_to_i16_try,
    u16_to_i32,
    u16_to_i64,
    u16_to_i128,
    u16_to_u8_wrap,
    u16_to_u8_try,
    u16_to_u32,
    u16_to_u64,
    u16_to_u128,
    u16_to_f32,
    u16_to_f64,
    u16_to_dec,

    // Numeric conversion operations (I16)
    i16_to_i8_wrap,
    i16_to_i8_try,
    i16_to_i32,
    i16_to_i64,
    i16_to_i128,
    i16_to_u8_wrap,
    i16_to_u8_try,
    i16_to_u16_wrap,
    i16_to_u16_try,
    i16_to_u32_wrap,
    i16_to_u32_try,
    i16_to_u64_wrap,
    i16_to_u64_try,
    i16_to_u128_wrap,
    i16_to_u128_try,
    i16_to_f32,
    i16_to_f64,
    i16_to_dec,

    // Numeric conversion operations (U32)
    u32_to_i8_wrap,
    u32_to_i8_try,
    u32_to_i16_wrap,
    u32_to_i16_try,
    u32_to_i32_wrap,
    u32_to_i32_try,
    u32_to_i64,
    u32_to_i128,
    u32_to_u8_wrap,
    u32_to_u8_try,
    u32_to_u16_wrap,
    u32_to_u16_try,
    u32_to_u64,
    u32_to_u128,
    u32_to_f32,
    u32_to_f64,
    u32_to_dec,

    // Numeric conversion operations (I32)
    i32_to_i8_wrap,
    i32_to_i8_try,
    i32_to_i16_wrap,
    i32_to_i16_try,
    i32_to_i64,
    i32_to_i128,
    i32_to_u8_wrap,
    i32_to_u8_try,
    i32_to_u16_wrap,
    i32_to_u16_try,
    i32_to_u32_wrap,
    i32_to_u32_try,
    i32_to_u64_wrap,
    i32_to_u64_try,
    i32_to_u128_wrap,
    i32_to_u128_try,
    i32_to_f32,
    i32_to_f64,
    i32_to_dec,

    // Numeric conversion operations (U64)
    u64_to_i8_wrap,
    u64_to_i8_try,
    u64_to_i16_wrap,
    u64_to_i16_try,
    u64_to_i32_wrap,
    u64_to_i32_try,
    u64_to_i64_wrap,
    u64_to_i64_try,
    u64_to_i128,
    u64_to_u8_wrap,
    u64_to_u8_try,
    u64_to_u16_wrap,
    u64_to_u16_try,
    u64_to_u32_wrap,
    u64_to_u32_try,
    u64_to_u128,
    u64_to_f32,
    u64_to_f64,
    u64_to_dec,

    // Numeric conversion operations (I64)
    i64_to_i8_wrap,
    i64_to_i8_try,
    i64_to_i16_wrap,
    i64_to_i16_try,
    i64_to_i32_wrap,
    i64_to_i32_try,
    i64_to_i128,
    i64_to_u8_wrap,
    i64_to_u8_try,
    i64_to_u16_wrap,
    i64_to_u16_try,
    i64_to_u32_wrap,
    i64_to_u32_try,
    i64_to_u64_wrap,
    i64_to_u64_try,
    i64_to_u128_wrap,
    i64_to_u128_try,
    i64_to_f32,
    i64_to_f64,
    i64_to_dec,

    // Numeric conversion operations (U128)
    u128_to_i8_wrap,
    u128_to_i8_try,
    u128_to_i16_wrap,
    u128_to_i16_try,
    u128_to_i32_wrap,
    u128_to_i32_try,
    u128_to_i64_wrap,
    u128_to_i64_try,
    u128_to_i128_wrap,
    u128_to_i128_try,
    u128_to_u8_wrap,
    u128_to_u8_try,
    u128_to_u16_wrap,
    u128_to_u16_try,
    u128_to_u32_wrap,
    u128_to_u32_try,
    u128_to_u64_wrap,
    u128_to_u64_try,
    u128_to_f32,
    u128_to_f64,
    u128_to_dec_try_unsafe,

    // Numeric conversion operations (I128)
    i128_to_i8_wrap,
    i128_to_i8_try,
    i128_to_i16_wrap,
    i128_to_i16_try,
    i128_to_i32_wrap,
    i128_to_i32_try,
    i128_to_i64_wrap,
    i128_to_i64_try,
    i128_to_u8_wrap,
    i128_to_u8_try,
    i128_to_u16_wrap,
    i128_to_u16_try,
    i128_to_u32_wrap,
    i128_to_u32_try,
    i128_to_u64_wrap,
    i128_to_u64_try,
    i128_to_u128_wrap,
    i128_to_u128_try,
    i128_to_f32,
    i128_to_f64,
    i128_to_dec_try_unsafe,

    // Numeric conversion operations (F32)
    f32_to_i8_trunc,
    f32_to_i8_try_unsafe,
    f32_to_i16_trunc,
    f32_to_i16_try_unsafe,
    f32_to_i32_trunc,
    f32_to_i32_try_unsafe,
    f32_to_i64_trunc,
    f32_to_i64_try_unsafe,
    f32_to_i128_trunc,
    f32_to_i128_try_unsafe,
    f32_to_u8_trunc,
    f32_to_u8_try_unsafe,
    f32_to_u16_trunc,
    f32_to_u16_try_unsafe,
    f32_to_u32_trunc,
    f32_to_u32_try_unsafe,
    f32_to_u64_trunc,
    f32_to_u64_try_unsafe,
    f32_to_u128_trunc,
    f32_to_u128_try_unsafe,
    f32_to_f64,

    // Numeric conversion operations (F64)
    f64_to_i8_trunc,
    f64_to_i8_try_unsafe,
    f64_to_i16_trunc,
    f64_to_i16_try_unsafe,
    f64_to_i32_trunc,
    f64_to_i32_try_unsafe,
    f64_to_i64_trunc,
    f64_to_i64_try_unsafe,
    f64_to_i128_trunc,
    f64_to_i128_try_unsafe,
    f64_to_u8_trunc,
    f64_to_u8_try_unsafe,
    f64_to_u16_trunc,
    f64_to_u16_try_unsafe,
    f64_to_u32_trunc,
    f64_to_u32_try_unsafe,
    f64_to_u64_trunc,
    f64_to_u64_try_unsafe,
    f64_to_u128_trunc,
    f64_to_u128_try_unsafe,
    f64_to_f32_wrap,
    f64_to_f32_try_unsafe,

    // Numeric conversion operations (Dec)
    dec_to_i8_trunc,
    dec_to_i8_try_unsafe,
    dec_to_i16_trunc,
    dec_to_i16_try_unsafe,
    dec_to_i32_trunc,
    dec_to_i32_try_unsafe,
    dec_to_i64_trunc,
    dec_to_i64_try_unsafe,
    dec_to_i128_trunc,
    dec_to_u8_trunc,
    dec_to_u8_try_unsafe,
    dec_to_u16_trunc,
    dec_to_u16_try_unsafe,
    dec_to_u32_trunc,
    dec_to_u32_try_unsafe,
    dec_to_u64_trunc,
    dec_to_u64_try_unsafe,
    dec_to_u128_trunc,
    dec_to_u128_try_unsafe,
    dec_to_f32_wrap,
    dec_to_f32_try_unsafe,
    dec_to_f64,

    // Box operations
    box_box,
    box_unbox,
    /// ARC-only borrowing variant of box_unbox.
    box_unbox_borrowed,
    /// Box(T) -> Box(T): consume a box and return a unique box containing the
    /// same payload. Reuses the allocation when uniqueness is known or the
    /// runtime check succeeds; otherwise copies the payload into a fresh box,
    /// retains nested payload children, and releases the consumed input.
    box_prepare_update,
    /// (capture pointer, owner) -> captures: read an erased frame's capture
    /// record from the capture pointer. The owner is the frame's reuse
    /// argument, the erased-callable allocation holding the capture bytes
    /// whenever the caller transferred it. Like `box_unbox`, the neutral
    /// operation consumes its owner, taking the captures out of it.
    erased_capture_load,
    /// ARC-only borrowing variant of erased_capture_load.
    erased_capture_load_borrowed,
    /// Acquire a refcounted capture record independently of its owner's
    /// storage. A unique transferred owner becomes a drop-safe empty shell;
    /// otherwise retain the result's layout once. Never consumes the shell.
    erased_capture_take,

    // Compiler-internal pointer operations, introduced by the TRMC pass
    // (src/lir/trmc.zig). Never produced by user code or canonicalization.
    // Sizes always come from local layouts: the target local for ptr_alloca /
    // box_alloc_zeroed (inner of ptr/box) and ptr_load, the value arg for
    // ptr_store.
    /// () -> Ptr(T): reserve a zeroed stack/frame slot for T, yield its address.
    /// Emitted once per proc entry (pre-loop); backends may hoist to the prologue.
    ptr_alloca,
    /// () -> Box(T): heap cell via allocateWithRefcount (rc=1), payload zero-filled.
    /// Bit-identical to a box_box whose payload is all zeroes.
    box_alloc_zeroed,
    /// (Box(T) | Ptr(T), T) -> {}: copy sizeOf(T) bytes from the value into
    /// the pointed-at payload. A Box address is borrowed for the store, so the
    /// store keeps its allocation alive.
    ptr_store,
    /// (Ptr(T)) -> T: copy sizeOf(T) bytes out of *ptr.
    ptr_load,
    /// (Box(T) | Ptr(T)) -> Ptr(T): identity bits.
    ptr_cast,

    // Comparison
    compare,

    // Crash/panic
    crash,

    /// Index into `builtins.simd.Op`. The SIMD entries are intentionally one
    /// contiguous, order-pinned block so the interpreter and compile-time
    /// evaluator share the semantic oracle's operation vocabulary without a
    /// module cycle.
    pub fn simdOpIndex(self: LowLevel) ?u8 {
        const raw = @backingInt(self);
        const first = @backingInt(LowLevel.simd_load_16_unchecked);
        const last = @backingInt(LowLevel.simd_clmul_hi);
        if (raw < first or raw > last) return null;
        return @intCast(raw - first);
    }

    /// Reference-counting behavior exposed by this primitive before LIR ARC
    /// insertion. This is explicit primitive metadata, not backend policy.
    ///
    /// ## What a row promises
    ///
    /// Every row is a claim about the Zig builtin the op lowers to, and ARC
    /// generates code that is correct only if the claim is true. Writing a row
    /// means discharging these obligations for the implementation, not
    /// pattern-matching a neighboring row:
    ///
    /// - `may_allocate`: the op may call `allocateWithRefcount`. A row that
    ///   omits it promises the op never births an allocation.
    /// - `may_retain_or_release`: the op may change some allocation's count.
    ///   A row that omits it promises every count the op can reach is
    ///   untouched.
    /// - `may_runtime_uniqueness_check_args`: the op reads those arguments'
    ///   counts to choose between mutating in place and copying. ARC may prove
    ///   the check redundant and pass `unique_args`, which lets the builtin
    ///   take the in-place path unconditionally—so a named position must be
    ///   one the op consumes, and the in-place path must be sound whenever the
    ///   argument really is unique.
    /// - `consume_args`: the op takes one ownership unit of those arguments.
    ///   ARC stops accounting for them at this statement, so the op must
    ///   release each one (or move it into the result) on every path.
    /// - `result_aliases_consumed_args`: the unit taken from those consumed
    ///   arguments lives on in the result. Only consumed positions may appear.
    /// - `retain_args`: the op adds one count to those arguments—typically
    ///   because it stores a handle to them inside the result. ARC emits no
    ///   retain of its own, so an op that declares this and does not retain
    ///   leaves the stored handle undercounted.
    /// - `retain_result`: the result aliases storage that stays live (an
    ///   element, box payload, capture, or borrowed view), so ARC retains it
    ///   after the op rather than treating it as freshly owned.
    /// - `result_borrows_args`: the result points into those arguments'
    ///   payloads without owning them. ARC keeps the lender live across every
    ///   use of the result instead of retaining the result.
    /// - `result_shares_args`: the result is a fresh owned outer value whose
    ///   interior shares those arguments' allocations (seamless slices, byte
    ///   reinterpretations). Host-visibility analysis links result and
    ///   argument in both directions.
    /// - `result_unique`: the result's outermost allocation has count 1 on
    ///   return, so ARC records a birth. A result that shares an argument's
    ///   outer allocation is never unique; interior sharing is irrelevant.
    ///   The claim covers every path, including arguments that ask for no
    ///   change (equal indices, a zero count, a list too short to reorder):
    ///   such a path still makes a shared input unique before handing it
    ///   back. Debug builds hold the claim against the refcount wherever a
    ///   builtin produces the result: the list and string builtins
    ///   (`RocList.uniqueResult`, `RocStr.uniqueResult`), the SIMD list
    ///   wrappers, the in-place list replace and the box update. The
    ///   interpreter asserts it on its own SIMD and box update paths. Code
    ///   a backend emits inline instead of calling a builtin is not checked.
    /// - `args_stored_into`: the op stores its consumed arguments into the
    ///   memory those arguments hold or address. Host-visibility analysis links
    ///   each to every argument stored.
    ///
    /// ## What checks the claims
    ///
    /// - `base/rc_effect_rules.zig` rejects rows whose fields contradict each
    ///   other, over the whole table, at comptime.
    /// - `eval/rc_conformance.zig` runs each op through the interpreter and
    ///   compares the refcount traffic it actually produces against the row.
    pub const RcEffect = struct {
        may_allocate: bool = false,
        may_retain_or_release: bool = false,
        may_runtime_uniqueness_check_args: u64 = 0,
        consume_args: u64 = 0,
        result_aliases_consumed_args: u64 = 0,
        retain_args: u64 = 0,
        retain_result: bool = false,
        /// Argument positions whose payload data the result may point into
        /// without owning it. When ARC insertion solves the result's binding
        /// as borrowed, it emits no retain for the result and instead keeps
        /// the lender argument live across every use of the result.
        result_borrows_args: u64 = 0,
        /// Argument positions whose allocations the result may hold handles
        /// into even though unit accounting says nothing: the op returns a
        /// fresh owned outer value whose interior shares the argument's
        /// allocation (seamless slices, byte/string reinterpretations).
        /// Host-visibility analysis links the result to these arguments in
        /// both directions.
        result_shares_args: u64 = 0,
        /// The result's outermost allocation has count 1 on return. Runtime
        /// uniqueness-checking ops qualify on both of their paths (in place
        /// keeps an allocation whose count was already 1, the copy path
        /// returns a fresh one), as do ops that always allocate their
        /// outermost result—interior sharing described by
        /// `result_shares_args` is irrelevant to the outermost count.
        result_unique: bool = false,
        /// Argument positions whose memory the op stores its consumed arguments
        /// into. Host-visibility analysis links them to what is stored, in both
        /// directions, since a later load reads the one out of the other.
        args_stored_into: u64 = 0,

        pub fn none() RcEffect {
            return .{};
        }

        pub fn allocates() RcEffect {
            return .{
                .may_allocate = true,
                .result_unique = true,
            };
        }

        pub fn allocatesRetainingArgs(mask: u64) RcEffect {
            return .{
                .may_allocate = true,
                .may_retain_or_release = mask != 0,
                .retain_args = mask,
                .result_unique = true,
            };
        }

        pub fn allocatesConsumingArgs(mask: u64) RcEffect {
            return .{
                .may_allocate = true,
                .may_retain_or_release = mask != 0,
                .consume_args = mask,
                .result_unique = true,
            };
        }

        pub fn retainsResult() RcEffect {
            return .{
                .may_retain_or_release = true,
                .retain_result = true,
            };
        }

        pub fn retainsResultBorrowingArgs(mask: u64) RcEffect {
            return .{
                .may_retain_or_release = true,
                .retain_result = true,
                .result_borrows_args = mask,
            };
        }

        pub fn runtimeUniqueness(mask: u64) RcEffect {
            return .{
                .may_allocate = true,
                .may_retain_or_release = true,
                .may_runtime_uniqueness_check_args = mask,
                .consume_args = mask,
                .result_aliases_consumed_args = mask,
                .result_unique = true,
            };
        }

        pub fn runtimeUniquenessMaybeSharedResult(mask: u64) RcEffect {
            return .{
                .may_allocate = true,
                .may_retain_or_release = true,
                .may_runtime_uniqueness_check_args = mask,
                .consume_args = mask,
                .result_aliases_consumed_args = mask,
            };
        }

        pub fn runtimeUniquenessRetainingArgs(runtime_mask: u64, retain_mask: u64) RcEffect {
            return .{
                .may_allocate = true,
                .may_retain_or_release = true,
                .may_runtime_uniqueness_check_args = runtime_mask,
                .consume_args = runtime_mask,
                .result_aliases_consumed_args = runtime_mask,
                .retain_args = retain_mask,
                .result_unique = true,
            };
        }

        pub fn retainsOrReleasesSharingArgs(mask: u64) RcEffect {
            return .{
                .may_retain_or_release = true,
                .result_shares_args = mask,
            };
        }

        pub fn retainsSharingArgs(mask: u64) RcEffect {
            return .{
                .may_retain_or_release = mask != 0,
                .retain_args = mask,
                .result_shares_args = mask,
            };
        }

        pub fn allocatesAndRetainsOrReleasesSharingArgs(mask: u64) RcEffect {
            return .{
                .may_allocate = true,
                .may_retain_or_release = true,
                .result_shares_args = mask,
            };
        }

        pub fn consumesArgsRetainingArgs(consume_mask: u64, retain_mask: u64) RcEffect {
            return .{
                .may_retain_or_release = consume_mask != 0 or retain_mask != 0,
                .consume_args = consume_mask,
                .retain_args = retain_mask,
            };
        }

        pub fn consumesArgsReturningConsumedArgsRetainingArgs(consume_mask: u64, retain_mask: u64) RcEffect {
            return .{
                .may_retain_or_release = consume_mask != 0 or retain_mask != 0,
                .consume_args = consume_mask,
                .result_aliases_consumed_args = consume_mask,
                .retain_args = retain_mask,
                .result_unique = true,
            };
        }

        /// Move consumed ownership units into the result without claiming that
        /// their allocations are unique.
        pub fn consumesArgsReturningConsumedArgs(mask: u64) RcEffect {
            return .{
                .may_retain_or_release = mask != 0,
                .consume_args = mask,
                .result_aliases_consumed_args = mask,
            };
        }
    };

    /// The operations whose answer LIR lowering decides from committed
    /// layouts, so a `match` on one can keep only the arm that answer selects
    /// (design.md "In-Place List Transforms").
    pub const LayoutResolved = enum {
        list_map_can_reuse,
        list_item_size_at_most,
    };

    /// This operation as a layout-resolved one, or null for every other.
    pub fn layoutResolved(self: LowLevel) ?LayoutResolved {
        if (self == .list_map_can_reuse) return .list_map_can_reuse;
        if (self == .list_item_size_at_most) return .list_item_size_at_most;
        return null;
    }

    /// Operands read solely from their by-value representation. These reads
    /// need the saved descriptor, but never its backing allocation. Other
    /// operands retain their ordinary allocation-lifetime requirements.
    /// Kept as static operation data rather than widening every LIR statement.
    pub fn representationArgs(self: LowLevel) u64 {
        if (self == .list_len or self == .list_capacity or self == .list_prefetch) return argMask(&.{0});
        return 0;
    }

    /// Whether a Builtin procedure whose body is exactly this operation over its
    /// parameters is identified by its argument and result layouts instead of
    /// its types. This is the explicit allow list of design.md "Layout-Keyed
    /// Builtin Procedures": each member's lowering to LIR reads only the
    /// layouts of its operands and result, so every specialization of its
    /// wrapper whose closed request types commit the same layouts emits the
    /// same procedure. An operation whose lowering reads a solved type (for
    /// example `list_map_can_reuse`, which reads its type-only output list's
    /// type) or program-wide lowering state (`dict_pseudo_seed`) is not a
    /// member, and neither is any operation whose meaning depends on anything
    /// but its operands' runtime representation.
    pub fn procedureKeyedByLayout(self: LowLevel) bool {
        return op_info[@backingInt(self)].keyed_by_layout;
    }

    /// How many trailing operands exist only for their types. Lambda Solved
    /// reads them, every lowerer drops them unevaluated, and no later stage
    /// sees them.
    pub fn typeOnlyOperands(self: LowLevel) u32 {
        return op_info[@backingInt(self)].type_only_operands;
    }

    /// Whether this primitive is pure and total (never traps, crashes, reads
    /// non-deterministic state, mutates in-place without copy-on-write, or
    /// relies on caller-proven preconditions such as bounds, UTF-8 validity,
    /// or uniqueness). Defaults to `.partial` in `OpInfo` so new operations
    /// remain conservative until audited.
    pub const Totality = enum(u2) {
        /// May trap/crash, perform side effects, read non-deterministic state,
        /// mutate memory in place, or require a caller-proven precondition.
        partial,
        /// Pure and total on non-`Dec` layouts (`F32`/`F64`), but may crash on
        /// `Dec` inputs (for example `num_sqrt`, `num_pow`, and trig ops).
        total_non_dec,
        /// Pure and total on every legal operand layout.
        total,
    };

    /// Pure-totality classification of this primitive (`Totality`).
    pub fn totality(self: LowLevel) Totality {
        return op_info[@backingInt(self)].totality;
    }

    /// Whether this primitive mutates existing memory in place without
    /// copy-on-write (for example TRMC `ptr_store`, unchecked in-place list
    /// writers, or `box_prepare_update`). Pre-ARC code motion treats these as
    /// memory-mutation barriers.
    pub fn mutatesMemory(self: LowLevel) bool {
        return op_info[@backingInt(self)].mutates_memory;
    }

    /// Whether this primitive directly observes a value's runtime refcount and
    /// returns a uniqueness witness that later unchecked mutation primitives
    /// rely on (`list_owned_unique`, `list_slack_unique`, `list_map_can_reuse`).
    /// Pre-ARC code motion treats these as hard barriers because moving a
    /// refcount-retaining expression across them alters the observed count.
    pub fn observesRefcount(self: LowLevel) bool {
        return op_info[@backingInt(self)].observes_refcount;
    }

    /// Return the explicit RC metadata for this primitive. The masks identify
    /// argument positions whose refcount may be inspected for copy-on-write.
    pub fn rcEffect(self: LowLevel) RcEffect {
        return op_info[@backingInt(self)].rc_effect;
    }

    /// How much of a type variable a body asks for when a value whose type
    /// mentions that variable reaches one of its operations (design.md
    /// "Specialization By Demand").
    pub const ElementDemand = enum(u2) {
        /// The operation reads nothing that depends on the variable and never
        /// owns the value: a list header's length or capacity.
        none,
        /// The operation moves, stores, copies, or refcounts values of the
        /// variable's type, which needs only their layout.
        layout,
        /// The operation's behavior depends on the variable's type itself.
        full,
    };

    /// The demand this operation places on every type variable that argument
    /// `arg`'s type mentions. An argument whose type is fixed mentions no
    /// variable, so its entry is never consulted. The operation's result is
    /// not an argument: a value it produces is demanded by whatever consumes
    /// it.
    pub fn elementDemand(self: LowLevel, arg: usize) ElementDemand {
        const demands = op_info[@backingInt(self)].element_demands;
        if (arg >= demands.len) return .full;
        return demands[arg];
    }

    /// The most arguments `elementDemand` records separately; every later
    /// argument is `full`.
    const max_element_demand_args = 4;

    /// One operation's `elementDemand` entries by argument position.
    const ElementDemands = [max_element_demand_args]ElementDemand;

    /// The per-operation properties behind `procedureKeyedByLayout`,
    /// `rcEffect`, `elementDemand`, `typeOnlyOperands`, `totality`,
    /// `mutatesMemory`, and `observesRefcount`.
    const OpInfo = struct {
        keyed_by_layout: bool,
        rc_effect: RcEffect,
        element_demands: ElementDemands = @splat(.full),
        type_only_operands: u32 = 0,
        totality: Totality = .partial,
        mutates_memory: bool = false,
        observes_refcount: bool = false,

        /// This operation with the given argument demands, in argument
        /// order; arguments past the end stay `full`.
        fn elements(self: OpInfo, comptime demands: []const ElementDemand) OpInfo {
            var out = self;
            for (demands, 0..) |demand, index| out.element_demands[index] = demand;
            return out;
        }

        /// This operation with its last `count` operands existing only for
        /// their types.
        fn typeOnly(self: OpInfo, comptime count: u32) OpInfo {
            var out = self;
            out.type_only_operands = count;
            return out;
        }

        /// Mark this operation as pure and total on every legal operand layout.
        fn total(self: OpInfo) OpInfo {
            var out = self;
            out.totality = .total;
            return out;
        }

        /// Mark this operation as pure and total on non-`Dec` layouts only.
        fn totalNonDec(self: OpInfo) OpInfo {
            var out = self;
            out.totality = .total_non_dec;
            return out;
        }

        /// Mark this operation as mutating existing memory in place without
        /// copy-on-write.
        fn mutatesMemory(self: OpInfo) OpInfo {
            var out = self;
            out.mutates_memory = true;
            return out;
        }

        /// Mark this operation as directly observing a runtime refcount to
        /// produce a uniqueness witness for later unchecked mutation ops.
        fn observesRefcount(self: OpInfo) OpInfo {
            var out = self;
            out.observes_refcount = true;
            return out;
        }
    };

    /// An operation on `procedureKeyedByLayout`'s allow list.
    fn byLayout(rc_effect: RcEffect) OpInfo {
        return .{ .keyed_by_layout = true, .rc_effect = rc_effect };
    }

    /// An operation whose Builtin procedures are identified by their types.
    fn byType(rc_effect: RcEffect) OpInfo {
        return .{ .keyed_by_layout = false, .rc_effect = rc_effect };
    }

    /// The properties of every operation that converts between two machine
    /// number types, which `numeric_conversion.getConversionSpec` classifies
    /// from the operation's name at comptime. Its operands and result are
    /// scalars, so there is no refcount for it to touch. Only `.exact`,
    /// `.wrap`, and `.try` conversions are total; `.trunc` and `.try_unsafe`
    /// stay `.partial`.
    fn numericConversionInfo(spec: numeric_conversion.Conversion) OpInfo {
        var info = byType(.none());
        info.totality = switch (spec.mode) {
            .exact, .wrap, .@"try" => .total,
            .trunc, .try_unsafe => .partial,
        };
        return info;
    }

    /// Every operation's `OpInfo`, indexed by enum value.
    const op_info = blk: {
        @setEvalBranchQuota(1 << 14);
        const ops = std.enums.values(LowLevel);
        var infos: [ops.len]OpInfo = undefined;
        for (ops) |op| {
            infos[@backingInt(op)] = if (numeric_conversion.getConversionSpec(op)) |spec|
                numericConversionInfo(spec)
            else
                @field(explicit_op_info, @tagName(op));
        }
        break :blk infos;
    };

    /// A struct with one field for each operation that is not a numeric
    /// conversion, so `explicit_op_info` must give every such operation its
    /// own row and cannot give one to a numeric conversion.
    const ExplicitOpInfo = blk: {
        @setEvalBranchQuota(1 << 14);
        var names: []const []const u8 = &.{};
        for (std.enums.values(LowLevel)) |op| {
            if (numeric_conversion.getConversionSpec(op) == null) names = names ++ .{@tagName(op)};
        }
        break :blk @Struct(.auto, null, names, &@splat(OpInfo), &@splat(.{}));
    };

    const arg_0 = argMask(&.{0});
    const arg_1 = argMask(&.{1});
    const arg_2 = argMask(&.{2});

    /// The properties of every operation that is not a numeric conversion.
    const explicit_op_info: ExplicitOpInfo = .{
        .str_concat = byType(.runtimeUniqueness(arg_0)).total(),
        .str_append = byType(.runtimeUniqueness(arg_0)).total(),

        // Trimming a shared string returns a seamless slice of it rather
        // than copying, so the result's outermost allocation is the
        // argument's and its count is whatever the argument's was. Same
        // regime as the list slice ops below.
        .str_trim = byType(.runtimeUniquenessMaybeSharedResult(arg_0)).total(),
        .str_trim_start = byType(.runtimeUniquenessMaybeSharedResult(arg_0)).total(),
        .str_trim_end = byType(.runtimeUniquenessMaybeSharedResult(arg_0)).total(),

        .str_with_ascii_lowercased = byType(.runtimeUniqueness(arg_0)).total(),
        .str_with_ascii_uppercased = byType(.runtimeUniqueness(arg_0)).total(),
        .str_reserve = byType(.runtimeUniqueness(arg_0)),
        .str_release_excess_capacity = byType(.runtimeUniqueness(arg_0)).total(),

        // A cut of a string never allocates and never consumes it: the
        // result is the string itself or a seamless slice of its allocation.
        // ARC solves it as a borrow of the string, and retains the result
        // only where the cut must own its reference.
        .str_drop_prefix = byType(.retainsResultBorrowingArgs(arg_0)).total(),
        .str_drop_suffix = byType(.retainsResultBorrowingArgs(arg_0)).total(),
        .str_substring_unsafe = byType(.retainsResultBorrowingArgs(arg_0)),

        .str_drop_prefix_caseless_ascii = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .str_split_first = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .str_split_last = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),

        // Prefix number parsing borrows its input and returns `rest` as an
        // owned seamless slice of it: the builtin retains the source
        // allocation itself, exactly like `str_drop_prefix_caseless_ascii`.
        .u8_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u8_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i8_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i8_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u16_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u16_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i16_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i16_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u32_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u32_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i32_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i32_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u64_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u64_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i64_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i64_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u128_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .u128_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i128_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .i128_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .dec_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .dec_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .f32_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .f32_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .f64_from_str_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),
        .f64_from_utf8_prefix = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),

        .str_from_utf8 = byType(.retainsOrReleasesSharingArgs(arg_0)).total(),

        // Valid UTF-8 retains and shares the borrowed list allocation;
        // invalid UTF-8 allocates replacement bytes. Neither path consumes
        // the list, and a shared result is not born unique.
        .str_from_utf8_lossy = byType(.allocatesAndRetainsOrReleasesSharingArgs(arg_0)).total(),

        .str_to_utf8 = byType(.allocatesAndRetainsOrReleasesSharingArgs(arg_0)).total(),
        .str_from_utf8_validated = byType(.retainsOrReleasesSharingArgs(arg_0)),

        .list_drop_at = byLayout(.runtimeUniquenessMaybeSharedResult(arg_0)).elements(&.{ .layout, .none }).total(),
        .list_sublist = byLayout(.runtimeUniquenessMaybeSharedResult(arg_0)).elements(&.{ .layout, .none }).total(),

        .list_sublist_borrowed = byType(.retainsResultBorrowingArgs(arg_0)).elements(&.{ .layout, .none }),

        .list_reverse = byType(.runtimeUniqueness(arg_0)).elements(&.{.layout}).total(),
        .list_reserve = byLayout(.runtimeUniqueness(arg_0)).elements(&.{ .layout, .none }),
        .list_reserve_for_append = byLayout(.runtimeUniqueness(arg_0)).elements(&.{ .layout, .none }),
        .list_release_excess_capacity = byLayout(.runtimeUniqueness(arg_0)).elements(&.{.layout}).total(),
        .list_clear = byType(.runtimeUniqueness(arg_0)).elements(&.{.layout}).total(),

        // SIMD byte stores and appends consume/update their List(U8),
        // which is argument 1 in both primitive signatures.
        .simd_store_16_unchecked = byType(.runtimeUniqueness(arg_1)).mutatesMemory(),
        .simd_append_16 = byType(.runtimeUniqueness(arg_1)).total(),

        .list_prepend = byLayout(.runtimeUniquenessRetainingArgs(arg_0, arg_1)).elements(&.{ .layout, .layout }).total(),

        .list_append_unsafe = byLayout(.consumesArgsReturningConsumedArgsRetainingArgs(arg_0, arg_1)).elements(&.{ .layout, .layout }).mutatesMemory(),

        // Like `list_append_unsafe`: stores into a list the loop promotion
        // pass proved uniquely owned, so there is nothing to check at
        // runtime. The displaced element is released inside the builtin.
        .list_set_in_place_unsafe = byType(.consumesArgsReturningConsumedArgsRetainingArgs(arg_0, arg_2)).elements(&.{ .layout, .none, .layout }).mutatesMemory(),

        // Like `list_append_unsafe`: mutates a list the loop-append
        // promotion pass proved uniquely owned with enough capacity, so
        // there is nothing to check at runtime. Copied refcounted
        // elements gain their references inside the builtin.
        .list_append_range_within_unsafe = byType(.consumesArgsReturningConsumedArgsRetainingArgs(arg_0, 0)).elements(&.{ .layout, .none, .none }).mutatesMemory(),

        // Moves the list's ownership unit into a new local before the
        // reuse query, forcing ARC to preserve every later use first.
        // List.map, List.update, and loop promotion use this transfer.
        .list_map_prepare_reuse = byLayout(.consumesArgsReturningConsumedArgs(arg_0)).elements(&.{.layout}).mutatesMemory(),

        // The same list; LIR lowering replaces it with an alias, so this
        // describes the source-level operation only.
        .list_prefetched = byType(.consumesArgsReturningConsumedArgs(arg_0)).elements(&.{ .layout, .none }),

        // Reads the prepared list's refcount (and slice bit) without
        // changing it. List.map additionally gates this result on item
        // representation compatibility during lowering.
        .list_map_can_reuse = byType(.none()).observesRefcount().typeOnly(1),
        // The owned flag reads the list's count and nothing else; it is
        // the check a versioned loop dispatches on, so a list proven
        // unique makes it a constant.
        .list_owned_unique = byType(.{ .may_runtime_uniqueness_check_args = arg_0 }).elements(&.{.none}).observesRefcount(),

        // Retypes a unique non-slice list to the output element type,
        // keeping the same allocation. Only reachable behind a true
        // `list_map_can_reuse`, so the result's count is 1 on return.
        .list_map_cast_unsafe = byLayout(.consumesArgsReturningConsumedArgsRetainingArgs(arg_0, 0)).elements(&.{ .layout, .none }).typeOnly(1).mutatesMemory(),

        // Moves one element's ownership out of a unique list's buffer.
        // The buffer slot keeps stale bytes until `list_map_write_unsafe`
        // stores the replacement; the op itself performs no RC work. Its
        // input list operand exists for its type, so it reads nothing of it.
        .list_map_extract_unsafe = byLayout(.none()).elements(&.{ .layout, .none, .none }).typeOnly(1).mutatesMemory(),

        // The move `list_map_extract_unsafe` performs, on a list whose item
        // type does not change.
        .list_move_out_unsafe = byLayout(.none()).elements(&.{ .layout, .none }).mutatesMemory(),

        // Rewrites the length of a list the caller holds uniquely, so its
        // result is the consumed list itself; it touches no item.
        .list_set_len_unsafe = byLayout(.consumesArgsReturningConsumedArgs(arg_0)).elements(&.{ .none, .none }).mutatesMemory(),

        // Stores an owned element into the slot vacated by
        // `list_map_extract_unsafe`, mirroring `list_append_unsafe`.
        .list_map_write_unsafe = byLayout(.consumesArgsReturningConsumedArgsRetainingArgs(arg_0, arg_2)).elements(&.{ .layout, .none, .layout }).mutatesMemory(),

        // Reads the bound and the list's layout, never the list itself; the
        // bound is an operand value, so the operation is not layout-keyed.
        .list_item_size_at_most = byType(.none()).elements(&.{ .layout, .none }).total(),

        .list_swap = byLayout(.runtimeUniqueness(arg_0)).elements(&.{ .layout, .none, .none }).total(),

        .list_set = byLayout(.runtimeUniquenessRetainingArgs(arg_0, arg_2)).elements(&.{ .layout, .none, .layout }),
        .list_replace_unsafe = byLayout(.runtimeUniquenessRetainingArgs(arg_0, arg_2)).elements(&.{ .layout, .none, .layout }).mutatesMemory(),

        .list_concat = byLayout(.runtimeUniqueness(argMask(&.{ 0, 1 }))).elements(&.{ .layout, .layout }).total(),

        // Both appends mutate only their first list; `list_append_sublist`
        // reads its source without consuming or retaining it. The
        // within-list range copy mutates the one list it is given.
        .list_append_range_within = byLayout(.runtimeUniqueness(arg_0)).elements(&.{ .layout, .none, .none }),
        .list_copy_range_within = byLayout(.runtimeUniqueness(arg_0)).elements(&.{ .layout, .none, .none, .none }),
        .list_append_sublist = byLayout(.runtimeUniqueness(arg_0)).elements(&.{ .layout, .layout, .none, .none }),
        .list_append_le_bytes = byType(.runtimeUniqueness(arg_0)),
        // Like `list_append_unsafe`: stores a word into a list the
        // loop-append promotion pass proved uniquely owned with a word of
        // spare capacity, so there is nothing to check at runtime.
        .list_append_le_bytes_unsafe = byType(.consumesArgsReturningConsumedArgsRetainingArgs(arg_0, 0)).mutatesMemory(),

        .list_get_unsafe = byLayout(.retainsResultBorrowingArgs(arg_0)).elements(&.{ .layout, .none }),

        // Allocates the list of segments, and counts the source string
        // once per segment it slices out of it.
        .str_split_on = byType(.allocatesAndRetainsOrReleasesSharingArgs(arg_0)).total(),

        .str_repeat = byType(.allocates()),
        .str_from_utf16_le_short = byType(.allocates()),
        .str_from_utf16_be_short = byType(.allocates()),
        .str_from_utf32_le_short = byType(.allocates()),
        .str_from_utf32_be_short = byType(.allocates()),
        .str_with_capacity = byType(.allocates()),
        .str_inspect = byType(.allocates()).total(),
        .u8_to_str = byType(.allocates()).total(),
        .i8_to_str = byType(.allocates()).total(),
        .u16_to_str = byType(.allocates()).total(),
        .i16_to_str = byType(.allocates()).total(),
        .u32_to_str = byType(.allocates()).total(),
        .i32_to_str = byType(.allocates()).total(),
        .u64_to_str = byType(.allocates()).total(),
        .i64_to_str = byType(.allocates()).total(),
        .u128_to_str = byType(.allocates()).total(),
        .i128_to_str = byType(.allocates()).total(),
        .dec_to_str = byType(.allocates()).total(),
        .f32_to_str = byType(.allocates()).total(),
        .f64_to_str = byType(.allocates()).total(),
        .list_with_capacity = byLayout(.allocates()).elements(&.{.none}),
        .crypto_sha256_hash_bytes = byType(.allocates()).total(),
        .crypto_sha256_hasher_empty = byType(.allocates()).total(),
        .crypto_sha256_hasher_write = byType(.allocates()).total(),
        .crypto_sha256_hasher_finish = byType(.allocates()).total(),
        .crypto_blake3_hash_bytes = byType(.allocates()).total(),
        .crypto_blake3_hasher_empty = byType(.allocates()).total(),
        .crypto_blake3_hasher_write = byType(.allocates()).total(),
        .crypto_blake3_hasher_finish = byType(.allocates()).total(),
        .crypto_digest_is_eq = byType(.none()).total(),

        .str_join_with = byType(.allocatesConsumingArgs(arg_0)),
        .str_from_parts = byType(.allocates()).total(),

        .box_box = byLayout(.allocatesRetainingArgs(arg_0)).elements(&.{.layout}).total(),

        .box_unbox = byLayout(.{ .may_retain_or_release = true, .consume_args = arg_0, .result_shares_args = arg_0 }).elements(&.{.layout}).total(),

        .box_unbox_borrowed = byType(.retainsResultBorrowingArgs(arg_0)).elements(&.{.layout}),

        .box_prepare_update = byType(.runtimeUniqueness(arg_0)).mutatesMemory(),

        .erased_capture_load = byType(.{ .may_retain_or_release = true, .consume_args = arg_1, .result_shares_args = arg_1 }),
        .erased_capture_load_borrowed = byType(.retainsResultBorrowingArgs(arg_1)),
        .erased_capture_take = byType(.{ .may_retain_or_release = true, .result_shares_args = arg_1 }),

        .box_alloc_zeroed = byType(.allocates()),

        // The stored value's ownership transfers into the pointed-at structure.
        // A ptr address is never refcounted; a Box address is borrowed.
        .ptr_store = byType(.{ .may_retain_or_release = true, .consume_args = arg_1, .args_stored_into = arg_0 }).mutatesMemory(),

        .ptr_alloca = byType(.none()),
        .ptr_load = byType(.none()),
        .ptr_cast = byType(.none()),

        .str_is_eq = byType(.none()).total(),
        .str_static_small_word_caseless_eq = byType(.none()).total(),
        .str_contains = byType(.none()).total(),
        .str_caseless_ascii_equals = byType(.none()).total(),
        .str_starts_with = byType(.none()).total(),
        .str_ends_with = byType(.none()).total(),
        .str_count_utf8_bytes = byType(.none()).total(),
        .str_get_utf8_byte_unsafe = byType(.none()),
        .list_len = byLayout(.none()).elements(&.{.none}).total(),
        .list_capacity = byLayout(.none()).elements(&.{.none}).total(),
        .list_prefetch = byLayout(.none()).elements(&.{ .none, .none }),
        .list_slack_unique = byType(.none()).elements(&.{.none}).observesRefcount(),
        .bool_not = byType(.none()).total(),
        .bool_likely = byType(.none()).total(),
        .dict_pseudo_seed = byType(.none()),
        .hasher_finish = byType(.none()).total(),
        .hasher_write_bool = byType(.none()).total(),
        .hasher_write_u8 = byType(.none()).total(),
        .hasher_write_u16 = byType(.none()).total(),
        .hasher_write_u32 = byType(.none()).total(),
        .hasher_write_u64 = byType(.none()).total(),
        .hasher_write_u128 = byType(.none()).total(),
        .hasher_write_i8 = byType(.none()).total(),
        .hasher_write_i16 = byType(.none()).total(),
        .hasher_write_i32 = byType(.none()).total(),
        .hasher_write_i64 = byType(.none()).total(),
        .hasher_write_i128 = byType(.none()).total(),
        .hasher_write_f32 = byType(.none()).total(),
        .hasher_write_f64 = byType(.none()).total(),
        .hasher_write_dec = byType(.none()).total(),
        .hasher_write_bytes = byType(.none()).total(),
        .hasher_write_str = byType(.none()).total(),
        .num_is_eq = byType(.none()).total(),
        .num_is_gt = byType(.none()).total(),
        .num_is_gte = byType(.none()).total(),
        .num_is_lt = byType(.none()).total(),
        .num_is_lte = byType(.none()).total(),
        .num_negate = byType(.none()),
        .num_negate_checked = byType(.none()),
        .num_abs = byType(.none()),
        .num_abs_checked = byType(.none()),
        .num_abs_diff = byType(.none()),
        .num_plus = byType(.none()),
        .num_minus = byType(.none()),
        .num_times = byType(.none()),
        .num_int_add_wrap = byType(.none()).total(),
        .num_int_add_crash_on_overflow = byType(.none()),
        .num_int_add_overflows = byType(.none()).total(),
        .num_int_add_proven_cannot_overflow = byType(.none()),
        .num_int_sub_wrap = byType(.none()).total(),
        .num_int_sub_crash_on_overflow = byType(.none()),
        .num_int_sub_overflows = byType(.none()).total(),
        .num_int_sub_proven_cannot_overflow = byType(.none()),
        .num_int_mul_wrap = byType(.none()).total(),
        .u128_mul_high = byType(.none()).total(),
        .num_int_mul_crash_on_overflow = byType(.none()),
        .num_int_mul_overflows = byType(.none()).total(),
        .num_int_mul_proven_cannot_overflow = byType(.none()),
        .num_float_add = byType(.none()).total(),
        .num_float_sub = byType(.none()).total(),
        .num_float_mul = byType(.none()).total(),
        .dec_mul = byType(.none()),
        .dec_mul_saturated = byType(.none()).total(),
        .num_div_by = byType(.none()),
        .num_div_by_checked = byType(.none()),
        .num_div_trunc_by = byType(.none()),
        .num_div_trunc_by_checked = byType(.none()),
        .num_rem_by = byType(.none()),
        .num_rem_by_checked = byType(.none()),
        .num_mod_by = byType(.none()),
        .num_mod_by_checked = byType(.none()),
        .num_pow = byType(.none()).totalNonDec(),
        .num_atan2 = byType(.none()).totalNonDec(),
        .num_sqrt = byType(.none()).totalNonDec(),
        .num_sin = byType(.none()).totalNonDec(),
        .num_cos = byType(.none()).totalNonDec(),
        .num_tan = byType(.none()).totalNonDec(),
        .num_asin = byType(.none()).totalNonDec(),
        .num_acos = byType(.none()).totalNonDec(),
        .num_atan = byType(.none()).totalNonDec(),
        .num_floor = byType(.none()).totalNonDec(),
        .num_ceiling = byType(.none()).totalNonDec(),
        .f32_to_bits = byType(.none()).total(),
        .f32_from_bits = byType(.none()).total(),
        .f64_to_bits = byType(.none()).total(),
        .f64_from_bits = byType(.none()).total(),
        .dec_to_attos = byType(.none()).total(),
        .dec_from_attos = byType(.none()).total(),
        .num_shift_left_by = byType(.none()).total(),
        .num_shift_right_by = byType(.none()).total(),
        .num_shift_right_zf_by = byType(.none()).total(),
        .num_bitwise_and = byType(.none()).total(),
        .num_bitwise_or = byType(.none()).total(),
        .num_bitwise_xor = byType(.none()).total(),
        .num_bitwise_not = byType(.none()).total(),
        .num_count_one_bits = byType(.none()).total(),
        .num_count_leading_zero_bits = byType(.none()).total(),
        .num_count_trailing_zero_bits = byType(.none()).total(),
        .num_from_le_bytes_unchecked = byType(.none()),
        .simd_load_16_unchecked = byType(.none()),
        .simd_splat = byType(.none()).total(),
        .simd_get_lane_unchecked = byType(.none()),
        .simd_with_lane_unchecked = byType(.none()),
        .simd_to_u128_bits = byType(.none()).total(),
        .simd_from_u128_bits = byType(.none()).total(),
        .simd_add_wrap = byType(.none()).total(),
        .simd_sub_wrap = byType(.none()).total(),
        .simd_add_sat = byType(.none()).total(),
        .simd_sub_sat = byType(.none()).total(),
        .simd_neg_wrap = byType(.none()).total(),
        .simd_abs_wrap = byType(.none()).total(),
        .simd_min = byType(.none()).total(),
        .simd_max = byType(.none()).total(),
        .simd_abs_diff = byType(.none()).total(),
        .simd_avg_rounded = byType(.none()).total(),
        .simd_mul_wrap = byType(.none()).total(),
        .simd_mul_high = byType(.none()).total(),
        .simd_mul_q15_sat = byType(.none()).total(),
        .simd_mul_wide_lo = byType(.none()).total(),
        .simd_mul_wide_hi = byType(.none()).total(),
        .simd_dot_pairs = byType(.none()).total(),
        .simd_dot_pairs_sat = byType(.none()).total(),
        .simd_sad = byType(.none()).total(),
        .simd_and = byType(.none()).total(),
        .simd_or = byType(.none()).total(),
        .simd_xor = byType(.none()).total(),
        .simd_not = byType(.none()).total(),
        .simd_bit_select = byType(.none()).total(),
        .simd_eq_lanes = byType(.none()).total(),
        .simd_gt_lanes = byType(.none()).total(),
        .simd_gte_lanes = byType(.none()).total(),
        .simd_bitmask = byType(.none()).total(),
        .simd_shl_wrap = byType(.none()).total(),
        .simd_shr_wrap = byType(.none()).total(),
        .simd_shr_zf_wrap = byType(.none()).total(),
        .simd_shr_rounded = byType(.none()).total(),
        .simd_interleave_lo = byType(.none()).total(),
        .simd_interleave_hi = byType(.none()).total(),
        .simd_even_lanes = byType(.none()).total(),
        .simd_odd_lanes = byType(.none()).total(),
        .simd_reverse_lanes = byType(.none()).total(),
        .simd_table_lookup = byType(.none()).total(),
        .simd_concat_shift_bytes = byType(.none()),
        .simd_widen_lo = byType(.none()).total(),
        .simd_widen_hi = byType(.none()).total(),
        .simd_pairwise_add_widen = byType(.none()).total(),
        .simd_narrow_wrap = byType(.none()).total(),
        .simd_narrow_sat = byType(.none()).total(),
        .simd_sum_lanes = byType(.none()).total(),
        .simd_sum_lanes_wrap = byType(.none()).total(),
        .simd_clmul_lo = byType(.none()).total(),
        .simd_clmul_hi = byType(.none()).total(),
        .u8_from_str = byType(.none()).total(),
        .i8_from_str = byType(.none()).total(),
        .u16_from_str = byType(.none()).total(),
        .i16_from_str = byType(.none()).total(),
        .u32_from_str = byType(.none()).total(),
        .i32_from_str = byType(.none()).total(),
        .u64_from_str = byType(.none()).total(),
        .i64_from_str = byType(.none()).total(),
        .u128_from_str = byType(.none()).total(),
        .i128_from_str = byType(.none()).total(),
        .dec_from_str = byType(.none()).total(),
        .f32_from_str = byType(.none()).total(),
        .f64_from_str = byType(.none()).total(),
        .compare = byType(.none()).total(),
        .crash = byType(.none()),
    };

    /// ARC-only primitive variant whose result may borrow from an argument.
    /// Neutral LIR keeps the source operation; ARC uses this explicit mapping
    /// while solving and materializes exactly one of the two operations.
    pub fn arcBorrowedResultVariant(self: LowLevel) ?LowLevel {
        if (self == .list_sublist) return .list_sublist_borrowed;
        if (self == .box_unbox) return .box_unbox_borrowed;
        if (self == .erased_capture_load) return .erased_capture_load_borrowed;
        return null;
    }

    /// How a load of an erased callable's captures reads them.
    pub const CaptureLoad = enum {
        /// The loaded record owns its captures.
        take,
        /// The loaded record borrows the captures the allocation owns.
        borrow,
    };

    /// The way this operation loads a capture record, or null for every
    /// other operation, the load ARC has yet to decide among them. Every
    /// operation is named, so a new one is classified when it is added.
    pub fn captureLoad(self: LowLevel) ?CaptureLoad {
        return switch (self) {
            .erased_capture_take => .take,
            .erased_capture_load_borrowed => .borrow,
            .list_move_out_unsafe, .list_map_write_unsafe, .list_set_in_place_unsafe, .list_append_unsafe, .list_append_range_within_unsafe, .list_append_le_bytes_unsafe, .list_map_cast_unsafe, .list_map_extract_unsafe, .list_set_len_unsafe, .str_is_eq, .str_static_small_word_caseless_eq, .str_concat, .str_append, .str_contains, .str_trim, .str_trim_start, .str_trim_end, .str_caseless_ascii_equals, .str_with_ascii_lowercased, .str_with_ascii_uppercased, .str_starts_with, .str_ends_with, .str_repeat, .str_drop_prefix, .str_drop_prefix_caseless_ascii, .str_drop_suffix, .str_split_first, .str_split_last, .str_count_utf8_bytes, .str_get_utf8_byte_unsafe, .str_substring_unsafe, .str_with_capacity, .str_reserve, .str_release_excess_capacity, .str_to_utf8, .str_from_utf8_lossy, .str_from_utf8_validated, .str_from_utf16_le_short, .str_from_utf16_be_short, .str_from_utf32_le_short, .str_from_utf32_be_short, .str_from_utf8, .str_split_on, .str_join_with, .str_from_parts, .str_inspect, .u8_to_str, .i8_to_str, .u16_to_str, .i16_to_str, .u32_to_str, .i32_to_str, .u64_to_str, .i64_to_str, .u128_to_str, .i128_to_str, .dec_to_str, .f32_to_str, .f64_to_str, .list_len, .list_capacity, .list_get_unsafe, .list_prefetched, .list_prefetch, .list_concat, .list_append_range_within, .list_copy_range_within, .list_append_sublist, .list_append_le_bytes, .list_slack_unique, .list_owned_unique, .list_with_capacity, .list_drop_at, .list_sublist, .list_sublist_borrowed, .list_set, .list_replace_unsafe, .list_swap, .list_prepend, .list_reverse, .list_reserve, .list_reserve_for_append, .list_release_excess_capacity, .list_clear, .list_map_prepare_reuse, .list_map_can_reuse, .list_item_size_at_most, .bool_not, .bool_likely, .dict_pseudo_seed, .hasher_finish, .hasher_write_bool, .hasher_write_u8, .hasher_write_u16, .hasher_write_u32, .hasher_write_u64, .hasher_write_u128, .hasher_write_i8, .hasher_write_i16, .hasher_write_i32, .hasher_write_i64, .hasher_write_i128, .hasher_write_f32, .hasher_write_f64, .hasher_write_dec, .hasher_write_bytes, .hasher_write_str, .crypto_sha256_hash_bytes, .crypto_sha256_hasher_empty, .crypto_sha256_hasher_write, .crypto_sha256_hasher_finish, .crypto_blake3_hash_bytes, .crypto_blake3_hasher_empty, .crypto_blake3_hasher_write, .crypto_blake3_hasher_finish, .crypto_digest_is_eq, .num_is_eq, .num_is_gt, .num_is_gte, .num_is_lt, .num_is_lte, .num_negate, .num_abs, .num_abs_diff, .num_plus, .num_minus, .num_times, .num_int_add_wrap, .num_int_add_crash_on_overflow, .num_int_add_overflows, .num_int_add_proven_cannot_overflow, .num_int_sub_wrap, .num_int_sub_crash_on_overflow, .num_int_sub_overflows, .num_int_sub_proven_cannot_overflow, .num_int_mul_wrap, .num_int_mul_crash_on_overflow, .num_int_mul_overflows, .num_int_mul_proven_cannot_overflow, .u128_mul_high, .num_float_add, .num_float_sub, .num_float_mul, .dec_mul, .dec_mul_saturated, .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked, .num_rem_by, .num_rem_by_checked, .num_mod_by, .num_mod_by_checked, .num_negate_checked, .num_abs_checked, .num_pow, .num_atan2, .num_sqrt, .num_sin, .num_cos, .num_tan, .num_asin, .num_acos, .num_atan, .num_floor, .num_ceiling, .f32_to_bits, .f32_from_bits, .f64_to_bits, .f64_from_bits, .num_shift_left_by, .num_shift_right_by, .num_shift_right_zf_by, .num_bitwise_and, .num_bitwise_or, .num_bitwise_xor, .num_bitwise_not, .num_count_one_bits, .num_count_leading_zero_bits, .num_count_trailing_zero_bits, .num_from_le_bytes_unchecked, .simd_load_16_unchecked, .simd_store_16_unchecked, .simd_append_16, .simd_splat, .simd_get_lane_unchecked, .simd_with_lane_unchecked, .simd_to_u128_bits, .simd_from_u128_bits, .simd_add_wrap, .simd_sub_wrap, .simd_add_sat, .simd_sub_sat, .simd_neg_wrap, .simd_abs_wrap, .simd_min, .simd_max, .simd_abs_diff, .simd_avg_rounded, .simd_mul_wrap, .simd_mul_high, .simd_mul_q15_sat, .simd_mul_wide_lo, .simd_mul_wide_hi, .simd_dot_pairs, .simd_dot_pairs_sat, .simd_sad, .simd_and, .simd_or, .simd_xor, .simd_not, .simd_bit_select, .simd_eq_lanes, .simd_gt_lanes, .simd_gte_lanes, .simd_bitmask, .simd_shl_wrap, .simd_shr_wrap, .simd_shr_zf_wrap, .simd_shr_rounded, .simd_interleave_lo, .simd_interleave_hi, .simd_even_lanes, .simd_odd_lanes, .simd_reverse_lanes, .simd_table_lookup, .simd_concat_shift_bytes, .simd_widen_lo, .simd_widen_hi, .simd_pairwise_add_widen, .simd_narrow_wrap, .simd_narrow_sat, .simd_sum_lanes, .simd_sum_lanes_wrap, .simd_clmul_lo, .simd_clmul_hi, .u8_from_str, .i8_from_str, .u16_from_str, .i16_from_str, .u32_from_str, .i32_from_str, .u64_from_str, .i64_from_str, .u128_from_str, .i128_from_str, .dec_from_str, .dec_to_attos, .dec_from_attos, .f32_from_str, .f64_from_str, .u8_from_str_prefix, .u8_from_utf8_prefix, .i8_from_str_prefix, .i8_from_utf8_prefix, .u16_from_str_prefix, .u16_from_utf8_prefix, .i16_from_str_prefix, .i16_from_utf8_prefix, .u32_from_str_prefix, .u32_from_utf8_prefix, .i32_from_str_prefix, .i32_from_utf8_prefix, .u64_from_str_prefix, .u64_from_utf8_prefix, .i64_from_str_prefix, .i64_from_utf8_prefix, .u128_from_str_prefix, .u128_from_utf8_prefix, .i128_from_str_prefix, .i128_from_utf8_prefix, .dec_from_str_prefix, .dec_from_utf8_prefix, .f32_from_str_prefix, .f32_from_utf8_prefix, .f64_from_str_prefix, .f64_from_utf8_prefix, .u8_to_i8_wrap, .u8_to_i8_try, .u8_to_i16, .u8_to_i32, .u8_to_i64, .u8_to_i128, .u8_to_u16, .u8_to_u32, .u8_to_u64, .u8_to_u128, .u8_to_f32, .u8_to_f64, .u8_to_dec, .i8_to_i16, .i8_to_i32, .i8_to_i64, .i8_to_i128, .i8_to_u8_wrap, .i8_to_u8_try, .i8_to_u16_wrap, .i8_to_u16_try, .i8_to_u32_wrap, .i8_to_u32_try, .i8_to_u64_wrap, .i8_to_u64_try, .i8_to_u128_wrap, .i8_to_u128_try, .i8_to_f32, .i8_to_f64, .i8_to_dec, .u16_to_i8_wrap, .u16_to_i8_try, .u16_to_i16_wrap, .u16_to_i16_try, .u16_to_i32, .u16_to_i64, .u16_to_i128, .u16_to_u8_wrap, .u16_to_u8_try, .u16_to_u32, .u16_to_u64, .u16_to_u128, .u16_to_f32, .u16_to_f64, .u16_to_dec, .i16_to_i8_wrap, .i16_to_i8_try, .i16_to_i32, .i16_to_i64, .i16_to_i128, .i16_to_u8_wrap, .i16_to_u8_try, .i16_to_u16_wrap, .i16_to_u16_try, .i16_to_u32_wrap, .i16_to_u32_try, .i16_to_u64_wrap, .i16_to_u64_try, .i16_to_u128_wrap, .i16_to_u128_try, .i16_to_f32, .i16_to_f64, .i16_to_dec, .u32_to_i8_wrap, .u32_to_i8_try, .u32_to_i16_wrap, .u32_to_i16_try, .u32_to_i32_wrap, .u32_to_i32_try, .u32_to_i64, .u32_to_i128, .u32_to_u8_wrap, .u32_to_u8_try, .u32_to_u16_wrap, .u32_to_u16_try, .u32_to_u64, .u32_to_u128, .u32_to_f32, .u32_to_f64, .u32_to_dec, .i32_to_i8_wrap, .i32_to_i8_try, .i32_to_i16_wrap, .i32_to_i16_try, .i32_to_i64, .i32_to_i128, .i32_to_u8_wrap, .i32_to_u8_try, .i32_to_u16_wrap, .i32_to_u16_try, .i32_to_u32_wrap, .i32_to_u32_try, .i32_to_u64_wrap, .i32_to_u64_try, .i32_to_u128_wrap, .i32_to_u128_try, .i32_to_f32, .i32_to_f64, .i32_to_dec, .u64_to_i8_wrap, .u64_to_i8_try, .u64_to_i16_wrap, .u64_to_i16_try, .u64_to_i32_wrap, .u64_to_i32_try, .u64_to_i64_wrap, .u64_to_i64_try, .u64_to_i128, .u64_to_u8_wrap, .u64_to_u8_try, .u64_to_u16_wrap, .u64_to_u16_try, .u64_to_u32_wrap, .u64_to_u32_try, .u64_to_u128, .u64_to_f32, .u64_to_f64, .u64_to_dec, .i64_to_i8_wrap, .i64_to_i8_try, .i64_to_i16_wrap, .i64_to_i16_try, .i64_to_i32_wrap, .i64_to_i32_try, .i64_to_i128, .i64_to_u8_wrap, .i64_to_u8_try, .i64_to_u16_wrap, .i64_to_u16_try, .i64_to_u32_wrap, .i64_to_u32_try, .i64_to_u64_wrap, .i64_to_u64_try, .i64_to_u128_wrap, .i64_to_u128_try, .i64_to_f32, .i64_to_f64, .i64_to_dec, .u128_to_i8_wrap, .u128_to_i8_try, .u128_to_i16_wrap, .u128_to_i16_try, .u128_to_i32_wrap, .u128_to_i32_try, .u128_to_i64_wrap, .u128_to_i64_try, .u128_to_i128_wrap, .u128_to_i128_try, .u128_to_u8_wrap, .u128_to_u8_try, .u128_to_u16_wrap, .u128_to_u16_try, .u128_to_u32_wrap, .u128_to_u32_try, .u128_to_u64_wrap, .u128_to_u64_try, .u128_to_f32, .u128_to_f64, .u128_to_dec_try_unsafe, .i128_to_i8_wrap, .i128_to_i8_try, .i128_to_i16_wrap, .i128_to_i16_try, .i128_to_i32_wrap, .i128_to_i32_try, .i128_to_i64_wrap, .i128_to_i64_try, .i128_to_u8_wrap, .i128_to_u8_try, .i128_to_u16_wrap, .i128_to_u16_try, .i128_to_u32_wrap, .i128_to_u32_try, .i128_to_u64_wrap, .i128_to_u64_try, .i128_to_u128_wrap, .i128_to_u128_try, .i128_to_f32, .i128_to_f64, .i128_to_dec_try_unsafe, .f32_to_i8_trunc, .f32_to_i8_try_unsafe, .f32_to_i16_trunc, .f32_to_i16_try_unsafe, .f32_to_i32_trunc, .f32_to_i32_try_unsafe, .f32_to_i64_trunc, .f32_to_i64_try_unsafe, .f32_to_i128_trunc, .f32_to_i128_try_unsafe, .f32_to_u8_trunc, .f32_to_u8_try_unsafe, .f32_to_u16_trunc, .f32_to_u16_try_unsafe, .f32_to_u32_trunc, .f32_to_u32_try_unsafe, .f32_to_u64_trunc, .f32_to_u64_try_unsafe, .f32_to_u128_trunc, .f32_to_u128_try_unsafe, .f32_to_f64, .f64_to_i8_trunc, .f64_to_i8_try_unsafe, .f64_to_i16_trunc, .f64_to_i16_try_unsafe, .f64_to_i32_trunc, .f64_to_i32_try_unsafe, .f64_to_i64_trunc, .f64_to_i64_try_unsafe, .f64_to_i128_trunc, .f64_to_i128_try_unsafe, .f64_to_u8_trunc, .f64_to_u8_try_unsafe, .f64_to_u16_trunc, .f64_to_u16_try_unsafe, .f64_to_u32_trunc, .f64_to_u32_try_unsafe, .f64_to_u64_trunc, .f64_to_u64_try_unsafe, .f64_to_u128_trunc, .f64_to_u128_try_unsafe, .f64_to_f32_wrap, .f64_to_f32_try_unsafe, .dec_to_i8_trunc, .dec_to_i8_try_unsafe, .dec_to_i16_trunc, .dec_to_i16_try_unsafe, .dec_to_i32_trunc, .dec_to_i32_try_unsafe, .dec_to_i64_trunc, .dec_to_i64_try_unsafe, .dec_to_i128_trunc, .dec_to_u8_trunc, .dec_to_u8_try_unsafe, .dec_to_u16_trunc, .dec_to_u16_try_unsafe, .dec_to_u32_trunc, .dec_to_u32_try_unsafe, .dec_to_u64_trunc, .dec_to_u64_try_unsafe, .dec_to_u128_trunc, .dec_to_u128_try_unsafe, .dec_to_f32_wrap, .dec_to_f32_try_unsafe, .dec_to_f64, .box_box, .box_unbox, .box_unbox_borrowed, .box_prepare_update, .erased_capture_load, .ptr_alloca, .box_alloc_zeroed, .ptr_store, .ptr_load, .ptr_cast, .compare, .crash => null,
        };
    }

    /// The argument position of the allocation a dead-lender read takes its
    /// result out of: `box_unbox`'s box and `erased_capture_load`'s owner.
    /// Such an operation is solved as consuming that allocation, so its
    /// result has an ownership place of its own. Emission selects the
    /// borrowing variant while the allocation stays live, and otherwise
    /// normalizes the consuming form into the borrowing read, a retain of
    /// the result, and a release of the allocation.
    pub fn deadLenderArg(self: LowLevel) ?u32 {
        if (self == .box_unbox) return 0;
        if (self == .erased_capture_load) return 1;
        return null;
    }

    /// Ownership signature ARC solves for this neutral low-level statement.
    /// Operations without an ARC-only borrowed variant retain their declared
    /// statement effect, including synthetic effects used by focused tests.
    pub fn arcInferenceRcEffect(self: LowLevel, declared: RcEffect) RcEffect {
        // A dead-lender read must establish an independent result ownership
        // place in the solved graph. Emission may still select the borrowing
        // variant when the lender survives, but an owned variant must not
        // leave the result's unit keyed to the consumed allocation.
        // An erased frame's capture record is the exception: it borrows its
        // owner until something consumes a value of it, and an owned one is
        // acquired apart from its owner (`erased_capture_take`).
        if (!self.arcOwnedResultConsumesLender() and self != .erased_capture_load) return declared;
        return self.arcBorrowedResultVariant().?.rcEffect();
    }

    /// Ownership signature ARC solves for a dead-lender read when it may not
    /// consume the lender (`consume_dead_boxes` off), so emission always
    /// selects the borrowing variant.
    pub fn arcLiveLenderRcEffect(self: LowLevel) RcEffect {
        return self.arcBorrowedResultVariant().?.rcEffect();
    }

    /// Whether ARC solves this operation through its borrowed-result variant
    /// and materializes the ordinary operation, which consumes the lender
    /// argument, exactly when the result is owned. An ownership demand on such
    /// a result is therefore a demand on its lender's unit.
    pub fn arcOwnedResultConsumesLender(self: LowLevel) bool {
        if (self.deadLenderArg() != null) return false;
        return self.arcBorrowedResultVariant() != null;
    }

    /// What an operation assumes about the ownership of the list in its first
    /// argument, beyond what the operation checks for itself.
    pub const ListOwnershipAssumption = enum {
        /// Nothing. The operation reads the list, or checks its count and
        /// slice tag before writing, so it is correct for any list: shared or
        /// unique, a seamless slice or not, with or without an allocation.
        /// Every operation whose first argument is not a list is here too.
        none,
        /// The list is the only reference to the items in its window. The
        /// operation moves or overwrites individual slots at caller-valid
        /// indices without reading or changing the list's length, capacity,
        /// or slice tag (and without retyping slots), so a unique seamless
        /// slice and a list with no allocation satisfy it. A caller that
        /// created spare capacity itself (such as `sort_direct`'s scratch
        /// list `swap = List.with_capacity(len)`) may also address slots in
        /// that spare capacity while its length stays zero.
        window,
        /// The list alone owns an allocation that is not a seamless slice and
        /// has room past its length. Only a measurement of that room
        /// (`list_slack_unique`) or an operation that made it establishes
        /// this; a list's ownership alone never does.
        spare_capacity,
        /// The list alone owns an allocation that is not a seamless slice, and
        /// its slots can hold items of another type. Only `list_map_can_reuse`,
        /// which also compares the two item layouts, establishes this; a
        /// list's ownership alone never does.
        retypable_allocation,
        /// The list alone owns an allocation that is not a seamless slice: the
        /// operation changes how many of the allocation's slots the list
        /// covers, which a seamless slice cannot record.
        whole_allocation,
    };

    /// The ownership the list in this operation's first argument must have.
    /// Every operation is named, so a new one is classified when it is added.
    /// A list that `list_owned_unique` answers one for, when the answer comes
    /// from a proof of uniqueness rather than from the runtime check, only
    /// satisfies `window`; `owned_query_gate.zig` keeps such an answer from
    /// selecting code that assumes more.
    pub fn listOwnershipAssumption(self: LowLevel) ListOwnershipAssumption {
        return switch (self) {
            .list_move_out_unsafe, .list_map_write_unsafe, .list_set_in_place_unsafe => .window,
            .list_append_unsafe, .list_append_range_within_unsafe, .list_append_le_bytes_unsafe => .spare_capacity,
            .list_map_cast_unsafe, .list_map_extract_unsafe => .retypable_allocation,
            .list_set_len_unsafe => .whole_allocation,
            .str_is_eq, .str_static_small_word_caseless_eq, .str_concat, .str_append, .str_contains, .str_trim, .str_trim_start, .str_trim_end, .str_caseless_ascii_equals, .str_with_ascii_lowercased, .str_with_ascii_uppercased, .str_starts_with, .str_ends_with, .str_repeat, .str_drop_prefix, .str_drop_prefix_caseless_ascii, .str_drop_suffix, .str_split_first, .str_split_last, .str_count_utf8_bytes, .str_get_utf8_byte_unsafe, .str_substring_unsafe, .str_with_capacity, .str_reserve, .str_release_excess_capacity, .str_to_utf8, .str_from_utf8_lossy, .str_from_utf8_validated, .str_from_utf16_le_short, .str_from_utf16_be_short, .str_from_utf32_le_short, .str_from_utf32_be_short, .str_from_utf8, .str_split_on, .str_join_with, .str_from_parts, .str_inspect, .u8_to_str, .i8_to_str, .u16_to_str, .i16_to_str, .u32_to_str, .i32_to_str, .u64_to_str, .i64_to_str, .u128_to_str, .i128_to_str, .dec_to_str, .f32_to_str, .f64_to_str, .list_len, .list_capacity, .list_get_unsafe, .list_prefetched, .list_prefetch, .list_concat, .list_append_range_within, .list_copy_range_within, .list_append_sublist, .list_append_le_bytes, .list_slack_unique, .list_owned_unique, .list_with_capacity, .list_drop_at, .list_sublist, .list_sublist_borrowed, .list_set, .list_replace_unsafe, .list_swap, .list_prepend, .list_reverse, .list_reserve, .list_reserve_for_append, .list_release_excess_capacity, .list_clear, .list_map_prepare_reuse, .list_map_can_reuse, .list_item_size_at_most, .bool_not, .bool_likely, .dict_pseudo_seed, .hasher_finish, .hasher_write_bool, .hasher_write_u8, .hasher_write_u16, .hasher_write_u32, .hasher_write_u64, .hasher_write_u128, .hasher_write_i8, .hasher_write_i16, .hasher_write_i32, .hasher_write_i64, .hasher_write_i128, .hasher_write_f32, .hasher_write_f64, .hasher_write_dec, .hasher_write_bytes, .hasher_write_str, .crypto_sha256_hash_bytes, .crypto_sha256_hasher_empty, .crypto_sha256_hasher_write, .crypto_sha256_hasher_finish, .crypto_blake3_hash_bytes, .crypto_blake3_hasher_empty, .crypto_blake3_hasher_write, .crypto_blake3_hasher_finish, .crypto_digest_is_eq, .num_is_eq, .num_is_gt, .num_is_gte, .num_is_lt, .num_is_lte, .num_negate, .num_abs, .num_abs_diff, .num_plus, .num_minus, .num_times, .num_int_add_wrap, .num_int_add_crash_on_overflow, .num_int_add_overflows, .num_int_add_proven_cannot_overflow, .num_int_sub_wrap, .num_int_sub_crash_on_overflow, .num_int_sub_overflows, .num_int_sub_proven_cannot_overflow, .num_int_mul_wrap, .num_int_mul_crash_on_overflow, .num_int_mul_overflows, .num_int_mul_proven_cannot_overflow, .u128_mul_high, .num_float_add, .num_float_sub, .num_float_mul, .dec_mul, .dec_mul_saturated, .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked, .num_rem_by, .num_rem_by_checked, .num_mod_by, .num_mod_by_checked, .num_negate_checked, .num_abs_checked, .num_pow, .num_atan2, .num_sqrt, .num_sin, .num_cos, .num_tan, .num_asin, .num_acos, .num_atan, .num_floor, .num_ceiling, .f32_to_bits, .f32_from_bits, .f64_to_bits, .f64_from_bits, .num_shift_left_by, .num_shift_right_by, .num_shift_right_zf_by, .num_bitwise_and, .num_bitwise_or, .num_bitwise_xor, .num_bitwise_not, .num_count_one_bits, .num_count_leading_zero_bits, .num_count_trailing_zero_bits, .num_from_le_bytes_unchecked, .simd_load_16_unchecked, .simd_store_16_unchecked, .simd_append_16, .simd_splat, .simd_get_lane_unchecked, .simd_with_lane_unchecked, .simd_to_u128_bits, .simd_from_u128_bits, .simd_add_wrap, .simd_sub_wrap, .simd_add_sat, .simd_sub_sat, .simd_neg_wrap, .simd_abs_wrap, .simd_min, .simd_max, .simd_abs_diff, .simd_avg_rounded, .simd_mul_wrap, .simd_mul_high, .simd_mul_q15_sat, .simd_mul_wide_lo, .simd_mul_wide_hi, .simd_dot_pairs, .simd_dot_pairs_sat, .simd_sad, .simd_and, .simd_or, .simd_xor, .simd_not, .simd_bit_select, .simd_eq_lanes, .simd_gt_lanes, .simd_gte_lanes, .simd_bitmask, .simd_shl_wrap, .simd_shr_wrap, .simd_shr_zf_wrap, .simd_shr_rounded, .simd_interleave_lo, .simd_interleave_hi, .simd_even_lanes, .simd_odd_lanes, .simd_reverse_lanes, .simd_table_lookup, .simd_concat_shift_bytes, .simd_widen_lo, .simd_widen_hi, .simd_pairwise_add_widen, .simd_narrow_wrap, .simd_narrow_sat, .simd_sum_lanes, .simd_sum_lanes_wrap, .simd_clmul_lo, .simd_clmul_hi, .u8_from_str, .i8_from_str, .u16_from_str, .i16_from_str, .u32_from_str, .i32_from_str, .u64_from_str, .i64_from_str, .u128_from_str, .i128_from_str, .dec_from_str, .dec_to_attos, .dec_from_attos, .f32_from_str, .f64_from_str, .u8_from_str_prefix, .u8_from_utf8_prefix, .i8_from_str_prefix, .i8_from_utf8_prefix, .u16_from_str_prefix, .u16_from_utf8_prefix, .i16_from_str_prefix, .i16_from_utf8_prefix, .u32_from_str_prefix, .u32_from_utf8_prefix, .i32_from_str_prefix, .i32_from_utf8_prefix, .u64_from_str_prefix, .u64_from_utf8_prefix, .i64_from_str_prefix, .i64_from_utf8_prefix, .u128_from_str_prefix, .u128_from_utf8_prefix, .i128_from_str_prefix, .i128_from_utf8_prefix, .dec_from_str_prefix, .dec_from_utf8_prefix, .f32_from_str_prefix, .f32_from_utf8_prefix, .f64_from_str_prefix, .f64_from_utf8_prefix, .u8_to_i8_wrap, .u8_to_i8_try, .u8_to_i16, .u8_to_i32, .u8_to_i64, .u8_to_i128, .u8_to_u16, .u8_to_u32, .u8_to_u64, .u8_to_u128, .u8_to_f32, .u8_to_f64, .u8_to_dec, .i8_to_i16, .i8_to_i32, .i8_to_i64, .i8_to_i128, .i8_to_u8_wrap, .i8_to_u8_try, .i8_to_u16_wrap, .i8_to_u16_try, .i8_to_u32_wrap, .i8_to_u32_try, .i8_to_u64_wrap, .i8_to_u64_try, .i8_to_u128_wrap, .i8_to_u128_try, .i8_to_f32, .i8_to_f64, .i8_to_dec, .u16_to_i8_wrap, .u16_to_i8_try, .u16_to_i16_wrap, .u16_to_i16_try, .u16_to_i32, .u16_to_i64, .u16_to_i128, .u16_to_u8_wrap, .u16_to_u8_try, .u16_to_u32, .u16_to_u64, .u16_to_u128, .u16_to_f32, .u16_to_f64, .u16_to_dec, .i16_to_i8_wrap, .i16_to_i8_try, .i16_to_i32, .i16_to_i64, .i16_to_i128, .i16_to_u8_wrap, .i16_to_u8_try, .i16_to_u16_wrap, .i16_to_u16_try, .i16_to_u32_wrap, .i16_to_u32_try, .i16_to_u64_wrap, .i16_to_u64_try, .i16_to_u128_wrap, .i16_to_u128_try, .i16_to_f32, .i16_to_f64, .i16_to_dec, .u32_to_i8_wrap, .u32_to_i8_try, .u32_to_i16_wrap, .u32_to_i16_try, .u32_to_i32_wrap, .u32_to_i32_try, .u32_to_i64, .u32_to_i128, .u32_to_u8_wrap, .u32_to_u8_try, .u32_to_u16_wrap, .u32_to_u16_try, .u32_to_u64, .u32_to_u128, .u32_to_f32, .u32_to_f64, .u32_to_dec, .i32_to_i8_wrap, .i32_to_i8_try, .i32_to_i16_wrap, .i32_to_i16_try, .i32_to_i64, .i32_to_i128, .i32_to_u8_wrap, .i32_to_u8_try, .i32_to_u16_wrap, .i32_to_u16_try, .i32_to_u32_wrap, .i32_to_u32_try, .i32_to_u64_wrap, .i32_to_u64_try, .i32_to_u128_wrap, .i32_to_u128_try, .i32_to_f32, .i32_to_f64, .i32_to_dec, .u64_to_i8_wrap, .u64_to_i8_try, .u64_to_i16_wrap, .u64_to_i16_try, .u64_to_i32_wrap, .u64_to_i32_try, .u64_to_i64_wrap, .u64_to_i64_try, .u64_to_i128, .u64_to_u8_wrap, .u64_to_u8_try, .u64_to_u16_wrap, .u64_to_u16_try, .u64_to_u32_wrap, .u64_to_u32_try, .u64_to_u128, .u64_to_f32, .u64_to_f64, .u64_to_dec, .i64_to_i8_wrap, .i64_to_i8_try, .i64_to_i16_wrap, .i64_to_i16_try, .i64_to_i32_wrap, .i64_to_i32_try, .i64_to_i128, .i64_to_u8_wrap, .i64_to_u8_try, .i64_to_u16_wrap, .i64_to_u16_try, .i64_to_u32_wrap, .i64_to_u32_try, .i64_to_u64_wrap, .i64_to_u64_try, .i64_to_u128_wrap, .i64_to_u128_try, .i64_to_f32, .i64_to_f64, .i64_to_dec, .u128_to_i8_wrap, .u128_to_i8_try, .u128_to_i16_wrap, .u128_to_i16_try, .u128_to_i32_wrap, .u128_to_i32_try, .u128_to_i64_wrap, .u128_to_i64_try, .u128_to_i128_wrap, .u128_to_i128_try, .u128_to_u8_wrap, .u128_to_u8_try, .u128_to_u16_wrap, .u128_to_u16_try, .u128_to_u32_wrap, .u128_to_u32_try, .u128_to_u64_wrap, .u128_to_u64_try, .u128_to_f32, .u128_to_f64, .u128_to_dec_try_unsafe, .i128_to_i8_wrap, .i128_to_i8_try, .i128_to_i16_wrap, .i128_to_i16_try, .i128_to_i32_wrap, .i128_to_i32_try, .i128_to_i64_wrap, .i128_to_i64_try, .i128_to_u8_wrap, .i128_to_u8_try, .i128_to_u16_wrap, .i128_to_u16_try, .i128_to_u32_wrap, .i128_to_u32_try, .i128_to_u64_wrap, .i128_to_u64_try, .i128_to_u128_wrap, .i128_to_u128_try, .i128_to_f32, .i128_to_f64, .i128_to_dec_try_unsafe, .f32_to_i8_trunc, .f32_to_i8_try_unsafe, .f32_to_i16_trunc, .f32_to_i16_try_unsafe, .f32_to_i32_trunc, .f32_to_i32_try_unsafe, .f32_to_i64_trunc, .f32_to_i64_try_unsafe, .f32_to_i128_trunc, .f32_to_i128_try_unsafe, .f32_to_u8_trunc, .f32_to_u8_try_unsafe, .f32_to_u16_trunc, .f32_to_u16_try_unsafe, .f32_to_u32_trunc, .f32_to_u32_try_unsafe, .f32_to_u64_trunc, .f32_to_u64_try_unsafe, .f32_to_u128_trunc, .f32_to_u128_try_unsafe, .f32_to_f64, .f64_to_i8_trunc, .f64_to_i8_try_unsafe, .f64_to_i16_trunc, .f64_to_i16_try_unsafe, .f64_to_i32_trunc, .f64_to_i32_try_unsafe, .f64_to_i64_trunc, .f64_to_i64_try_unsafe, .f64_to_i128_trunc, .f64_to_i128_try_unsafe, .f64_to_u8_trunc, .f64_to_u8_try_unsafe, .f64_to_u16_trunc, .f64_to_u16_try_unsafe, .f64_to_u32_trunc, .f64_to_u32_try_unsafe, .f64_to_u64_trunc, .f64_to_u64_try_unsafe, .f64_to_u128_trunc, .f64_to_u128_try_unsafe, .f64_to_f32_wrap, .f64_to_f32_try_unsafe, .dec_to_i8_trunc, .dec_to_i8_try_unsafe, .dec_to_i16_trunc, .dec_to_i16_try_unsafe, .dec_to_i32_trunc, .dec_to_i32_try_unsafe, .dec_to_i64_trunc, .dec_to_i64_try_unsafe, .dec_to_i128_trunc, .dec_to_u8_trunc, .dec_to_u8_try_unsafe, .dec_to_u16_trunc, .dec_to_u16_try_unsafe, .dec_to_u32_trunc, .dec_to_u32_try_unsafe, .dec_to_u64_trunc, .dec_to_u64_try_unsafe, .dec_to_u128_trunc, .dec_to_u128_try_unsafe, .dec_to_f32_wrap, .dec_to_f32_try_unsafe, .dec_to_f64, .box_box, .box_unbox, .box_unbox_borrowed, .box_prepare_update, .erased_capture_load, .erased_capture_load_borrowed, .erased_capture_take, .ptr_alloca, .box_alloc_zeroed, .ptr_store, .ptr_load, .ptr_cast, .compare, .crash => .none,
        };
    }

    /// Bitmask of argument positions whose value or allocation this
    /// operation's result may hold, either directly (a slice, copy, alias,
    /// load, or extraction) or inside a container it returns. Exhaustive over
    /// every `LowLevel` so a new operation must declare what its result may
    /// hold. `ptr_store` returns nothing and instead declares `args_stored_into`
    /// in its `RcEffect`.
    pub fn resultMayHoldArgMask(self: LowLevel) u64 {
        return switch (self) {
            .str_concat,
            .str_append,
            .str_trim,
            .str_trim_start,
            .str_trim_end,
            .str_with_ascii_lowercased,
            .str_with_ascii_uppercased,
            .str_reserve,
            .str_release_excess_capacity,
            .str_drop_prefix,
            .str_drop_prefix_caseless_ascii,
            .str_drop_suffix,
            .str_split_first,
            .str_split_last,
            .str_substring_unsafe,
            .str_to_utf8,
            .str_from_utf8_lossy,
            .str_from_utf8_validated,
            .str_from_utf8,
            .str_split_on,
            .str_join_with,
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
            .list_get_unsafe,
            .list_prefetched,
            .list_append_range_within,
            .list_copy_range_within,
            .list_append_range_within_unsafe,
            .list_append_le_bytes,
            .list_append_le_bytes_unsafe,
            .list_drop_at,
            .list_sublist,
            .list_sublist_borrowed,
            .list_reverse,
            .list_reserve,
            .list_reserve_for_append,
            .list_release_excess_capacity,
            .list_clear,
            .list_map_prepare_reuse,
            .list_map_cast_unsafe,
            .list_map_extract_unsafe,
            .list_move_out_unsafe,
            .list_set_len_unsafe,
            .list_swap,
            .box_box,
            .box_unbox,
            .box_unbox_borrowed,
            .box_prepare_update,
            .ptr_load,
            .ptr_cast,
            => arg_0,
            .simd_store_16_unchecked,
            .simd_append_16,
            => arg_1,
            .list_append_unsafe,
            .list_prepend,
            .list_concat,
            .list_append_sublist,
            .erased_capture_load,
            .erased_capture_load_borrowed,
            .erased_capture_take,
            => arg_0 | arg_1,
            .list_set_in_place_unsafe,
            .list_set,
            .list_replace_unsafe,
            .list_map_write_unsafe,
            => arg_0 | arg_2,
            .str_is_eq,
            .str_static_small_word_caseless_eq,
            .str_contains,
            .str_caseless_ascii_equals,
            .str_starts_with,
            .str_ends_with,
            .str_repeat,
            .str_count_utf8_bytes,
            .str_get_utf8_byte_unsafe,
            .str_with_capacity,
            .str_from_utf16_le_short,
            .str_from_utf16_be_short,
            .str_from_utf32_le_short,
            .str_from_utf32_be_short,
            .str_from_parts,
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
            .list_len,
            .list_capacity,
            .list_prefetch,
            .list_slack_unique,
            .list_owned_unique,
            .list_with_capacity,
            .list_map_can_reuse,
            .list_item_size_at_most,
            .bool_not,
            .bool_likely,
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
            .num_is_eq,
            .num_is_gt,
            .num_is_gte,
            .num_is_lt,
            .num_is_lte,
            .num_negate,
            .num_abs,
            .num_abs_diff,
            .num_plus,
            .num_minus,
            .num_times,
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
            .num_negate_checked,
            .num_abs_checked,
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
            .num_from_le_bytes_unchecked,
            .simd_load_16_unchecked,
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
            .dec_to_attos,
            .dec_from_attos,
            .f32_from_str,
            .f64_from_str,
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
            .box_alloc_zeroed,
            .ptr_alloca,
            .ptr_store,
            .compare,
            .crash,
            => 0,
        };
    }

    /// Whether this operation joins two strings into one: `str_concat`, the
    /// join a program spells, or `str_append`, the join generated renderings
    /// use. Both have the same result and ownership effect.
    pub fn isStrJoin(self: LowLevel) bool {
        return self == .str_concat or self == .str_append;
    }

    /// Whether this primitive can consume borrowed string views directly,
    /// without first materializing them into RocStr values.
    pub fn acceptsStrViewArgs(self: LowLevel) bool {
        return self == .str_count_utf8_bytes or
            self == .str_is_eq or
            self == .str_contains or
            self == .str_starts_with or
            self == .str_ends_with or
            self == .str_caseless_ascii_equals or
            self == .str_drop_prefix or
            self == .str_drop_suffix;
    }

    fn argMask(comptime args: []const u6) u64 {
        comptime var mask: u64 = 0;
        inline for (args) |arg| {
            mask |= @as(u64, 1) << arg;
        }
        return mask;
    }
};

// Regression test for https://github.com/roc-lang/roc/issues/12204
// No builtin produces a single-element list split, and the LLVM backend has no
// lowering for one, so `LowLevel` must not declare `list_split_first` or
// `list_split_last`.
test "LowLevel declares no list_split_first or list_split_last op" {
    try std.testing.expect(!@hasField(LowLevel, "list_split_first"));
    try std.testing.expect(!@hasField(LowLevel, "list_split_last"));
}

test "str_append has str_concat's ownership effect" {
    try std.testing.expect(LowLevel.str_append.isStrJoin());
    try std.testing.expect(LowLevel.str_concat.isStrJoin());
    try std.testing.expect(!LowLevel.str_reserve.isStrJoin());
    try std.testing.expectEqual(LowLevel.str_concat.rcEffect(), LowLevel.str_append.rcEffect());
    try std.testing.expectEqual(LowLevel.str_concat.elementDemand(0), LowLevel.str_append.elementDemand(0));
    try std.testing.expectEqual(LowLevel.str_concat.elementDemand(1), LowLevel.str_append.elementDemand(1));
    try std.testing.expectEqual(LowLevel.str_concat.typeOnlyOperands(), LowLevel.str_append.typeOnlyOperands());
}

test "elementDemand gives every operation an entry for every argument" {
    // `explicit_op_info` has one field per operation that is not a numeric
    // conversion, so a missing row is a compile error; this walks the
    // finished table so every row is also evaluated.
    for (std.enums.values(LowLevel)) |op| {
        for (0..LowLevel.max_element_demand_args + 1) |arg| {
            _ = op.elementDemand(arg);
        }
        if (numeric_conversion.getConversionSpec(op) != null) {
            try std.testing.expectEqual(LowLevel.ElementDemand.full, op.elementDemand(0));
        }
    }
}

test "elementDemand distinguishes header reads, element moves, and inspection" {
    try std.testing.expectEqual(LowLevel.ElementDemand.none, LowLevel.list_len.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.none, LowLevel.list_capacity.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.layout, LowLevel.list_get_unsafe.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.layout, LowLevel.list_append_unsafe.elementDemand(1));
    try std.testing.expectEqual(LowLevel.ElementDemand.layout, LowLevel.box_box.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.layout, LowLevel.box_unbox.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.full, LowLevel.list_map_can_reuse.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.full, LowLevel.num_plus.elementDemand(0));
    try std.testing.expectEqual(LowLevel.ElementDemand.full, LowLevel.list_len.elementDemand(LowLevel.max_element_demand_args));
}

test "totality and mutatesMemory exclude crashing, precondition-bearing, and mutating ops" {
    try std.testing.expectEqual(LowLevel.Totality.total, LowLevel.str_concat.totality());
    try std.testing.expectEqual(LowLevel.Totality.total, LowLevel.u64_to_str.totality());
    try std.testing.expectEqual(LowLevel.Totality.total, LowLevel.u64_to_i8_wrap.totality());
    try std.testing.expectEqual(LowLevel.Totality.total, LowLevel.u64_to_i8_try.totality());
    try std.testing.expectEqual(LowLevel.Totality.total, LowLevel.u8_to_u64.totality());
    try std.testing.expectEqual(LowLevel.Totality.total_non_dec, LowLevel.num_sqrt.totality());
    try std.testing.expectEqual(LowLevel.Totality.total_non_dec, LowLevel.num_pow.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.num_negate_checked.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.num_abs_checked.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.str_repeat.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.list_with_capacity.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.list_append_unsafe.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.list_set.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.num_int_add_proven_cannot_overflow.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.str_from_utf8_validated.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.f64_to_i64_trunc.totality());
    try std.testing.expectEqual(LowLevel.Totality.partial, LowLevel.dict_pseudo_seed.totality());
    try std.testing.expect(LowLevel.ptr_store.mutatesMemory());
    try std.testing.expect(LowLevel.list_append_unsafe.mutatesMemory());
    try std.testing.expect(LowLevel.box_prepare_update.mutatesMemory());
    try std.testing.expect(!LowLevel.str_concat.mutatesMemory());
    try std.testing.expect(LowLevel.list_owned_unique.observesRefcount());
    try std.testing.expect(LowLevel.list_slack_unique.observesRefcount());
    try std.testing.expect(LowLevel.list_map_can_reuse.observesRefcount());
    try std.testing.expect(!LowLevel.str_concat.observesRefcount());
}

test "resultMayHoldArgMask tracks zero-effect loads, casts, and list moves without linking type-only args" {
    try std.testing.expectEqual(@as(u64, 1), LowLevel.ptr_load.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 1), LowLevel.ptr_cast.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 0), LowLevel.ptr_store.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 1), LowLevel.list_move_out_unsafe.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 1), LowLevel.list_map_extract_unsafe.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 1 | (1 << 2)), LowLevel.list_map_write_unsafe.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 1 << 1), LowLevel.simd_store_16_unchecked.resultMayHoldArgMask());
    try std.testing.expectEqual(@as(u64, 0), LowLevel.list_owned_unique.resultMayHoldArgMask());
}
