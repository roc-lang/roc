//! Single source of truth for the compiler's Zig-backed builtin wrappers.
//!
//! Every `roc_builtins_*` linker symbol the compiler can emit or resolve is a
//! member of `BuiltinFn`, and the member name IS the symbol suffix: the
//! linker symbol, the wrapper function reference, and payload membership are
//! all derived from the member at comptime. Registering a builtin means
//! adding its wrapper to `dev_wrappers.zig` and its member here; the export
//! lists, the dev JIT symbol table, the wasm signature table, and the LLVM
//! payload allowlists are generated from this enum, so forgetting any of
//! those formerly-manual steps is a compile error.
//!
//! Bidirectional comptime checks pin the enum to the `pub fn roc_builtins_*`
//! definitions in `dev_wrappers.zig`: a member without a wrapper or a
//! wrapper without a member fails the build.

const std = @import("std");
const dev_wrappers = @import("dev_wrappers.zig");
const num = @import("num.zig");
const RocList = @import("list.zig").RocList;
const RocStr = @import("str.zig").RocStr;

/// Prefix shared by every builtin wrapper linker symbol.
pub const symbol_prefix = "roc_builtins_";

/// One member per builtin wrapper, in `dev_wrappers.zig` definition order.
pub const BuiltinFn = enum {
    hasher_write_u64,
    hasher_write_u128,
    simd_store_16,
    simd_append_16,
    hasher_write_f32_bits,
    hasher_write_f64_bits,
    hasher_write_bytes,
    hasher_write_str,
    hasher_finish,
    dict_pseudo_seed,
    crypto_sha256_hash_bytes,
    crypto_sha256_hasher_empty,
    crypto_sha256_hasher_write,
    crypto_sha256_hasher_finish,
    crypto_blake3_hash_bytes,
    crypto_blake3_hasher_empty,
    crypto_blake3_hasher_write,
    crypto_blake3_hasher_finish,
    crypto_digest_is_eq,
    str_to_utf8,
    str_concat,
    str_append,
    str_contains,
    str_starts_with,
    str_ends_with,
    str_equal,
    str_static_small_word_caseless_eq,
    str_count_utf8_bytes,
    str_get_utf8_byte_unsafe,
    str_substring_unsafe,
    str_find_delimiter,
    str_split_first,
    str_split_last,
    str_drop_prefix_caseless_ascii,
    str_caseless_ascii_equals,
    str_repeat,
    str_trim,
    str_trim_start,
    str_trim_end,
    str_split,
    str_join_with,
    str_from_parts,
    str_from_parts_borrowed,
    str_reserve,
    str_release_excess_capacity,
    str_with_capacity,
    str_drop_prefix,
    str_drop_suffix,
    str_with_ascii_lowercased,
    str_with_ascii_uppercased,
    str_from_utf8_lossy,
    str_from_utf8_validated,
    str_from_utf16_le_short,
    str_from_utf16_be_short,
    str_from_utf32_le_short,
    str_from_utf32_be_short,

    str_from_utf8,
    str_from_utf8_result,
    str_escape_and_quote,
    crash_str,
    dbg_str,
    expect_err_str,
    checked_error_crashed,
    checked_error_crash_str,
    roc_expect_failed,
    roc_crashed,
    list_with_capacity,
    list_append_unsafe,
    list_map_can_reuse,
    list_concat,
    list_append_range_within,
    list_append_range_within_unsafe,
    list_copy_range_within,
    list_append_sublist,
    list_append_le_bytes,
    list_slack_unique,
    list_owned_unique,
    list_prepend,
    list_sublist,
    list_sublist_borrowed,
    list_clear,
    list_drop_at,
    list_replace,
    list_set,
    list_swap,
    list_reserve,
    list_reserve_for_append,
    list_release_excess_capacity,
    list_incref,
    list_incref_single_thread,
    list_decref_str,
    list_decref_with,
    list_decref_with_single_thread,
    list_free_with,
    list_drop_queued,
    box_prepare_update,
    box_decref_with,
    box_decref_with_single_thread,
    box_free_with,
    box_drop_queued,
    erased_callable_incref,
    erased_callable_incref_single_thread,
    erased_callable_decref,
    erased_callable_decref_single_thread,
    erased_callable_repack,
    erased_callable_slot_init,
    native_callable_call,
    native_callable_defer,
    native_callable_drive,
    native_callable_caller_cell,
    erased_callable_free,
    hot_reload_enter,
    hot_reload_leave,
    hot_reload_retain_current,
    hot_reload_erased_callable_drop,
    hot_reload_erased_callable_copy,
    allocate_with_refcount,
    incref_data_ptr,
    incref_data_ptr_single_thread,
    decref_data_ptr,
    decref_data_ptr_single_thread,
    free_data_ptr,
    dec_to_str,
    dec_to_i64_trunc,
    i64_to_dec,
    u64_to_dec,
    dec_to_f64,
    dec_to_f32,
    i128_to_f64,
    i128_to_f32,
    u128_to_f64,
    u128_to_f32,
    f64_to_i128_trunc,
    f64_to_u128_trunc,
    i128_try_convert,
    u128_try_convert,
    int_try_signed,
    int_try_unsigned,
    dec_to_int_try_unsafe,
    f64_to_int_try_unsafe,
    f32_to_int_try_unsafe,
    f32_to_int_wrap,
    f64_to_int_wrap,
    dec_to_f32_try_unsafe,
    f64_to_f32_try_unsafe,
    i128_to_dec_try_unsafe,
    u128_to_dec_try_unsafe,
    dec_mul,
    dec_mul_saturated,
    dec_div,
    dec_div_trunc,
    dec_pow,
    dec_atan2,
    dec_sqrt,
    dec_sin,
    dec_cos,
    dec_tan,
    dec_asin,
    dec_acos,
    dec_atan,
    num_mul_with_overflow_u128,
    num_mul_with_overflow_i128,
    num_div_trunc_u128,
    num_div_trunc_i128,
    num_rem_trunc_u128,
    num_rem_trunc_i128,
    num_mod_i128,
    int_to_str,
    float_to_str,
    float_floor_f32,
    float_floor,
    float_ceiling_f32,
    float_ceiling,
    float_div_trunc_f32,
    float_div_trunc,
    float_rem_f32,
    float_rem,
    float_pow_f32,
    float_atan2_f32,
    float_pow,
    float_atan2,
    float_sin_f32,
    float_sin,
    float_cos_f32,
    float_cos,
    float_tan_f32,
    float_tan,
    float_asin_f32,
    float_asin,
    float_acos_f32,
    float_acos,
    float_atan_f32,
    float_atan,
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
    f32_from_str,
    f64_from_str,
    dec_from_str,
    u8_from_str_prefix,
    i8_from_str_prefix,
    u16_from_str_prefix,
    i16_from_str_prefix,
    u32_from_str_prefix,
    i32_from_str_prefix,
    u64_from_str_prefix,
    i64_from_str_prefix,
    u128_from_str_prefix,
    i128_from_str_prefix,
    f32_from_str_prefix,
    f64_from_str_prefix,
    u8_from_utf8_prefix,
    i8_from_utf8_prefix,
    u16_from_utf8_prefix,
    i16_from_utf8_prefix,
    u32_from_utf8_prefix,
    i32_from_utf8_prefix,
    u64_from_utf8_prefix,
    i64_from_utf8_prefix,
    u128_from_utf8_prefix,
    i128_from_utf8_prefix,
    f32_from_utf8_prefix,
    f64_from_utf8_prefix,
    dec_from_str_prefix,
    dec_from_utf8_prefix,
    list_reverse,
    i32_mod_by,
    i8_mod_by,
    u8_mod_by,
    i16_mod_by,
    u16_mod_by,
    u32_mod_by,
    i64_mod_by,
    u64_mod_by,
    erased_capture_take,

    const symbol_names = blk: {
        var result: [@typeInfo(BuiltinFn).@"enum".field_names.len][:0]const u8 = undefined;
        for (std.meta.tags(BuiltinFn)) |builtin| {
            result[@backingInt(builtin)] = symbol_prefix ++ @tagName(builtin);
        }
        break :blk result;
    };

    /// The builtins through which generated code tracks the loaded image it
    /// runs in during a hot-reload session. Their behavior belongs to the
    /// process the code runs in: the machine-code shim defines them to track
    /// its images, and everywhere else they return at once.
    pub const image_tracking = [_]BuiltinFn{
        .hot_reload_enter,
        .hot_reload_leave,
        .hot_reload_retain_current,
        .hot_reload_erased_callable_drop,
        .hot_reload_erased_callable_copy,
    };

    /// The LLVM builds that inline a builtin at every call, whatever the size
    /// of the caller.
    pub const InlinePin = enum {
        /// LLVM's cost model decides each call.
        none,
        /// Speed builds. The common path is a few instructions, so a call
        /// costs more than the work, but each copy also carries the arguments
        /// of an out-of-line slow path, which a size build does not pay for.
        speed_build,
        /// Every build. On the paths that run it most, with the list already
        /// proved unique, a copy is about as small as a call.
        every_build,
    };

    /// The `InlinePin` of every builtin, indexed by the builtin.
    const inline_pins = blk: {
        var result: [@typeInfo(BuiltinFn).@"enum".field_names.len]InlinePin = @splat(.none);
        for ([_]BuiltinFn{
            .list_append_unsafe,
            .list_append_range_within_unsafe,
            .list_slack_unique,
            .list_replace,
            .list_owned_unique,
            // The small-into-small path is a few word operations that only
            // pay off in registers at the call site, and every other case is
            // a call to its never-inlined other half. `str_append`, which
            // generated renderings join their pieces with, is only the call
            // to that half, so a copy of it would replace a call with a call.
            .str_concat,
        }) |builtin| result[@backingInt(builtin)] = .every_build;
        // A uniqueness check and the write. Copying a shared list is a call
        // to a never-inlined function.
        for ([_]BuiltinFn{ .list_set, .list_swap }) |builtin| result[@backingInt(builtin)] = .speed_build;
        break :blk result;
    };

    /// The builds that inline this builtin at every call. LLVM's cost model
    /// alone would leave a pinned builtin out of line once its caller grows,
    /// which is exactly where a hot loop needs it inlined. A pinned builtin
    /// does not recurse, and leaves whatever is large out of line.
    pub fn inlinePin(self: BuiltinFn) InlinePin {
        return inline_pins[@backingInt(self)];
    }

    /// The linker symbol this builtin is exported and resolved under.
    pub fn symbolName(self: BuiltinFn) [:0]const u8 {
        return symbol_names[@backingInt(self)];
    }

    /// The builtin a linker symbol names, if any.
    pub fn fromSymbolName(name: []const u8) ?BuiltinFn {
        if (!std.mem.startsWith(u8, name, symbol_prefix)) return null;
        return std.meta.stringToEnum(BuiltinFn, name[symbol_prefix.len..]);
    }

    /// The wrapper function backing this builtin, typed per member.
    pub fn wrapper(comptime self: BuiltinFn) *const @TypeOf(@field(dev_wrappers, symbol_prefix ++ @tagName(self))) {
        return &@field(dev_wrappers, symbol_prefix ++ @tagName(self));
    }

    const wrapper_addresses = blk: {
        var result: [@typeInfo(BuiltinFn).@"enum".field_names.len]*const anyopaque = undefined;
        for (std.meta.tags(BuiltinFn)) |builtin| {
            result[@backingInt(builtin)] = @ptrCast(wrapper(builtin));
        }
        break :blk result;
    };

    /// Address of the wrapper function (dev-JIT native calls and symbol resolution).
    pub fn wrapperAddress(self: BuiltinFn) usize {
        return @intFromPtr(wrapper_addresses[@backingInt(self)]);
    }

    /// Which linkable builtins payloads carry a builtin's wrapper.
    pub const Payload = enum {
        /// Exported by the full payload only.
        full,
        /// Exported by both the full payload and the minimal core payload.
        core,
    };

    const payload_by_builtin = blk: {
        @setEvalBranchQuota(10_000);
        var result = @as([@typeInfo(BuiltinFn).@"enum".field_names.len]Payload, @splat(.full));
        for ([_]BuiltinFn{
            .allocate_with_refcount,
            .box_decref_with,
            .box_decref_with_single_thread,
            .box_drop_queued,
            .box_free_with,
            .box_prepare_update,
            .checked_error_crash_str,
            .checked_error_crashed,
            .crash_str,
            .dbg_str,
            .decref_data_ptr,
            .decref_data_ptr_single_thread,
            .erased_callable_decref,
            .erased_callable_decref_single_thread,
            .erased_callable_free,
            .erased_callable_incref,
            .erased_callable_incref_single_thread,
            .erased_callable_repack,
            .erased_callable_slot_init,
            .erased_capture_take,
            .native_callable_call,
            .native_callable_defer,
            .native_callable_drive,
            .native_callable_caller_cell,
            .expect_err_str,
            .free_data_ptr,
            .i16_mod_by,
            .i32_mod_by,
            .i64_mod_by,
            .i8_mod_by,
            .incref_data_ptr,
            .incref_data_ptr_single_thread,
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
            .int_to_str,
            .list_append_le_bytes,
            .list_append_range_within,
            .list_append_range_within_unsafe,
            .list_copy_range_within,
            .list_append_sublist,
            .list_append_unsafe,
            .list_concat,
            .list_decref_str,
            .list_decref_with,
            .list_decref_with_single_thread,
            .list_clear,
            .list_drop_at,
            .list_drop_queued,
            .list_free_with,
            .list_incref,
            .list_incref_single_thread,
            .list_prepend,
            .list_release_excess_capacity,
            .list_replace,
            .list_set,
            .list_reserve,
            .list_reserve_for_append,
            .list_reverse,
            .list_slack_unique,
            .list_owned_unique,
            .list_sublist,
            .list_sublist_borrowed,
            .list_swap,
            .list_with_capacity,
            .num_mul_with_overflow_i128,
            .num_mul_with_overflow_u128,
            .roc_crashed,
            .roc_expect_failed,
            .str_caseless_ascii_equals,
            .str_concat,
            .str_append,
            .str_contains,
            .str_count_utf8_bytes,
            .str_drop_prefix,
            .str_drop_prefix_caseless_ascii,
            .str_drop_suffix,
            .str_ends_with,
            .str_equal,
            .str_escape_and_quote,
            .str_get_utf8_byte_unsafe,
            .str_find_delimiter,
            .str_split_first,
            .str_split_last,
            .str_from_utf8,
            .str_from_utf8_lossy,
            .str_from_utf8_validated,
            .str_from_utf16_le_short,
            .str_from_utf16_be_short,
            .str_from_utf32_le_short,
            .str_from_utf32_be_short,

            .str_from_utf8_result,
            .str_join_with,
            .str_from_parts,
            .str_from_parts_borrowed,
            .str_release_excess_capacity,
            .str_repeat,
            .str_reserve,
            .str_split,
            .str_starts_with,
            .str_static_small_word_caseless_eq,
            .str_substring_unsafe,
            .str_to_utf8,
            .str_trim,
            .str_trim_end,
            .str_trim_start,
            .str_with_ascii_lowercased,
            .str_with_ascii_uppercased,
            .str_with_capacity,
            .u16_mod_by,
            .u32_mod_by,
            .u64_mod_by,
            .u8_mod_by,
        }) |builtin| result[@backingInt(builtin)] = .core;

        break :blk result;
    };

    /// Payload membership for this builtin. Members not listed here are
    /// `.full`: exported by the full payload and absent from the core one,
    /// the right default for a newly added builtin.
    pub fn payload(self: BuiltinFn) Payload {
        return payload_by_builtin[@backingInt(self)];
    }

    const writes_result_word_triple = blk: {
        @setEvalBranchQuota(20_000);
        var result = @as([@typeInfo(BuiltinFn).@"enum".field_names.len]bool, @splat(false));
        for ([_]BuiltinFn{
            .simd_store_16,
            .simd_append_16,
            .crypto_sha256_hash_bytes,
            .crypto_sha256_hasher_empty,
            .crypto_sha256_hasher_write,
            .crypto_sha256_hasher_finish,
            .crypto_blake3_hash_bytes,
            .crypto_blake3_hasher_empty,
            .crypto_blake3_hasher_write,
            .crypto_blake3_hasher_finish,
            .str_to_utf8,
            .str_concat,
            .str_append,
            .str_substring_unsafe,
            .str_repeat,
            .str_trim,
            .str_trim_start,
            .str_trim_end,
            .str_split,
            .str_join_with,
            .str_from_parts,
            .str_from_parts_borrowed,
            .str_reserve,
            .str_release_excess_capacity,
            .str_with_capacity,
            .str_drop_prefix,
            .str_drop_suffix,
            .str_with_ascii_lowercased,
            .str_with_ascii_uppercased,
            .str_from_utf8_validated,
            .str_from_utf16_le_short,
            .str_from_utf16_be_short,
            .str_from_utf32_le_short,
            .str_from_utf32_be_short,
            .str_from_utf8_lossy,
            .str_escape_and_quote,
            .list_with_capacity,
            .list_append_unsafe,
            .list_concat,
            .list_append_range_within,
            .list_copy_range_within,
            .list_append_range_within_unsafe,
            .list_append_sublist,
            .list_append_le_bytes,
            .list_prepend,
            .list_sublist,
            .list_sublist_borrowed,
            .list_clear,
            .list_drop_at,
            .list_replace,
            .list_set,
            .list_swap,
            .list_reserve,
            .list_reserve_for_append,
            .list_release_excess_capacity,
            .list_reverse,
            .dec_to_str,
            .int_to_str,
            .float_to_str,
        }) |builtin| {
            const Wrapper = @typeInfo(@TypeOf(@field(dev_wrappers, symbol_prefix ++ @tagName(builtin)))).@"fn";
            if (Wrapper.return_type != void or Wrapper.param_types.len == 0 or
                (Wrapper.param_types[0] != *RocList and Wrapper.param_types[0] != *RocStr))
            {
                @compileError("BuiltinFn." ++ @tagName(builtin) ++ " is declared to write a list or string result through its first parameter, but its wrapper does not take a *RocList or *RocStr first and return void");
            }
            result[@backingInt(builtin)] = true;
        }
        break :blk result;
    };

    /// Whether this builtin's wrapper returns void and writes a list or string
    /// (three machine words) through its first parameter without ever reading
    /// what that parameter points to. Code generation relies on the write-only
    /// guarantee to hand such a builtin a fresh slot and move the result out
    /// of it, so a wrapper that reads or updates its first parameter in place
    /// must not be listed.
    pub fn writesResultWordTriple(self: BuiltinFn) bool {
        return writes_result_word_triple[@backingInt(self)];
    }

    /// The `ParamWidths` of every builtin's wrapper, indexed by the builtin.
    /// It is built once at compile time, so `paramWidths` is a table lookup.
    const param_widths = blk: {
        @setEvalBranchQuota(100_000);
        var result: [@typeInfo(BuiltinFn).@"enum".field_names.len]ParamWidths = undefined;
        for (std.meta.tags(BuiltinFn)) |builtin| {
            result[@backingInt(builtin)] = .of(@TypeOf(@field(dev_wrappers, symbol_prefix ++ @tagName(builtin))));
        }
        break :blk result;
    };

    /// How many parameters this builtin's wrapper has, and which are `u64`
    /// or `i64` (see `ParamWidths`).
    pub fn paramWidths(self: BuiltinFn) ParamWidths {
        return param_widths[@backingInt(self)];
    }
};

/// How many parameters a C function has, and which of them are `u64` or
/// `i64`.
///
/// The dev backend uses this to check its calls in debug builds. A `u64` or
/// `i64` is 64 bits on every target, so the backend must pass it with a
/// `…Wide64` builder method. The call builder notes which arguments it got
/// that way, and `assertArgWidths` compares them with this.
pub const ParamWidths = struct {
    /// The number of parameters.
    count: u8,
    /// Bit i is set when parameter i is a `u64` or `i64`.
    wide64: u64,

    /// The parameters of the function type `F`, computed at compile time.
    pub fn of(comptime F: type) ParamWidths {
        return comptime blk: {
            const params = @typeInfo(F).@"fn".param_types;
            if (params.len > 64) @compileError("a builtin with more than 64 parameters does not fit `ParamWidths.wide64`");
            var wide64: u64 = 0;
            for (params, 0..) |T, i| {
                if (T == u64 or T == i64) wide64 |= @as(u64, 1) << i;
            }
            break :blk .{ .count = params.len, .wide64 = wide64 };
        };
    }
};

/// Which exported subset of the registry a payload root links.
pub const ExportSet = enum {
    /// Everything linkable: `.core` and `.full` members (`static_lib.zig`).
    all_linked,
    /// Only `.core` members (`static_lib_core.zig`).
    core,
};

/// `@export` every wrapper in `set` under its `symbolName`. Called from the
/// `comptime` block of a payload root.
pub fn exportWrappers(comptime set: ExportSet) void {
    @setEvalBranchQuota(100_000);
    inline for (comptime std.enums.values(BuiltinFn)) |f| {
        const included = switch (comptime f.payload()) {
            .full => set == .all_linked,
            .core => true,
        };
        if (included) @export(BuiltinFn.wrapper(f), .{ .name = f.symbolName() });
    }
}

// Overflow-arithmetic exports (`roc__num_*` scheme) present in every payload.
// One table drives both the `@export`s and the allowlist names, so the two
// cannot disagree.
const overflow_exports = .{
    .{ num.exportMulWithOverflow, "roc__num_mul_with_overflow_", i64 },
    .{ num.exportMulWithOverflow, "roc__num_mul_with_overflow_", i32 },
    .{ num.exportMulWithOverflow, "roc__num_mul_with_overflow_", i16 },
    .{ num.exportMulWithOverflow, "roc__num_mul_with_overflow_", i8 },
    .{ num.exportAddWithOverflow, "roc__num_add_with_overflow_", i128 },
    .{ num.exportSubWithOverflow, "roc__num_sub_with_overflow_", i128 },
};

/// `@export` the overflow helpers shipped alongside the wrapper exports in
/// every payload. Called from the `comptime` block of a payload root.
pub fn exportOverflowWrappers() void {
    inline for (overflow_exports) |e| e[0](e[2], e[1]);
}

/// Linker names of the overflow exports (each helper exports as
/// `base ++ @typeName(T)`).
pub const overflow_root_symbols = blk: {
    var names: [overflow_exports.len][:0]const u8 = undefined;
    for (overflow_exports, 0..) |e, i| names[i] = e[1] ++ @typeName(e[2]);
    const frozen = names;
    break :blk frozen;
};

/// Symbols an app may declare as roots while still linking the core payload:
/// every `.core` registry export plus the overflow helpers. Deriving this from
/// the enum keeps the root allowlist in step with what the core payload
/// actually exports.
pub const core_root_symbols: std.StaticStringMap(void) = blk: {
    @setEvalBranchQuota(100_000);
    var core_count: usize = 0;
    for (std.enums.values(BuiltinFn)) |f| {
        if (f.payload() == .core) core_count += 1;
    }
    const total = core_count + overflow_root_symbols.len;
    var kvs: [total]struct { []const u8 } = undefined;
    var i: usize = 0;
    for (std.enums.values(BuiltinFn)) |f| {
        if (f.payload() == .core) {
            kvs[i] = .{f.symbolName()};
            i += 1;
        }
    }
    for (overflow_root_symbols) |name| {
        kvs[i] = .{name};
        i += 1;
    }
    const frozen = kvs;
    break :blk std.StaticStringMap(void).initComptime(frozen);
};

comptime {
    @setEvalBranchQuota(200_000);
    // Every member is backed by a wrapper with the exact symbol name.
    for (std.enums.values(BuiltinFn)) |f| {
        const name = symbol_prefix ++ @tagName(f);
        if (!@hasDecl(dev_wrappers, name)) {
            @compileError("BuiltinFn." ++ @tagName(f) ++ " has no wrapper named " ++ name ++ " in dev_wrappers.zig");
        }
    }
    // Every wrapper is registered as a member.
    for (@typeInfo(dev_wrappers).@"struct".decl_names) |decl| {
        if (!std.mem.startsWith(u8, decl, symbol_prefix)) continue;
        if (@typeInfo(@TypeOf(@field(dev_wrappers, decl))) != .@"fn") continue;
        if (!@hasField(BuiltinFn, decl[symbol_prefix.len..])) {
            @compileError("dev_wrappers." ++ decl ++ " is not registered; add BuiltinFn." ++ decl[symbol_prefix.len..] ++ " to builtin_registry.zig");
        }
    }
}

test "ParamWidths marks the u64 and i64 parameters, in order" {
    const widths = ParamWidths.of(fn (*u64, u64, usize, i64, f64, u32) callconv(.c) void);
    try std.testing.expectEqual(6, widths.count);
    try std.testing.expectEqual(0b1010, widths.wide64);

    const capacity = BuiltinFn.list_with_capacity.paramWidths();
    try std.testing.expectEqual(5, capacity.count);
    try std.testing.expectEqual(0b10, capacity.wide64);
}

test "symbol names round-trip through the registry" {
    inline for (comptime std.enums.values(BuiltinFn)) |f| {
        const name = f.symbolName();
        try std.testing.expect(std.mem.startsWith(u8, name, symbol_prefix));
        try std.testing.expectEqual(f, std.meta.stringToEnum(BuiltinFn, name[symbol_prefix.len..]).?);
        try std.testing.expect(f.wrapperAddress() != 0);
    }
}
