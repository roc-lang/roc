//! x86-64 C-ABI parameter/return classification for Roc layouts—both the System V
//! (Linux/macOS) eightbyte algorithm and the Windows x64 convention.
//!
//! Adapted from the Zig compiler (MIT License, "Copyright (c) Zig contributors"):
//! `src/codegen/x86_64/abi.zig` @ 24fdd5b7a4 (Release 0.16.0). The classification
//! algorithms—System V's per-eightbyte INTEGER/SSE classification with struct/union
//! recursion and post-merge cleanup, and the Win64 size-based rules—are unchanged; they
//! have been rewritten to read Roc's layout store instead of Zig's `Type`/`Zcu`.
//!
//! Roc aggregates always use a C-compatible (extern-like) layout: fields are laid out at
//! natural alignment with no `auto`/`packed` distinction, which removes the packed-struct
//! branches present in the upstream code.

const std = @import("std");

const layout = @import("../layout.zig");
const store_mod = @import("../store.zig");

const Store = store_mod.Store;
const Idx = layout.Idx;
const Layout = layout.Layout;

/// One eightbyte's class. See the System V AMD64 ABI for the full definitions.
pub const Class = enum {
    integer,
    sse,
    sseup,
    x87,
    x87up,
    none,
    memory,
    /// A Win64 128-bit leaf: scalar integers and vectors are indirect as
    /// arguments and return in XMM0; the caller-facing lowering separately
    /// keeps generated C aggregates such as RocDec indirect on return.
    win_i128,
    /// An SSE eightbyte holding a single f32.
    float,
    /// An SSE eightbyte holding two f32s.
    float_combine,

    pub const one_integer: [8]Class = .{ .integer, .none, .none, .none, .none, .none, .none, .none };
    pub const two_integers: [8]Class = .{ .integer, .integer, .none, .none, .none, .none, .none, .none };
    pub const @"f32": [8]Class = .{ .float, .none, .none, .none, .none, .none, .none, .none };
    pub const @"f64": [8]Class = .{ .sse, .none, .none, .none, .none, .none, .none, .none };

    pub const stack: [8]Class = .{ .memory, .none, .none, .none, .none, .none, .none, .none };

    pub fn isX87(class: Class) bool {
        return class == .x87 or class == .x87up;
    }

    /// Combine a field's class with the eightbyte's running class (System V).
    fn combineSystemV(prev_class: Class, next_class: Class) Class {
        if (prev_class == next_class)
            return if (prev_class == .float) .float_combine else prev_class;
        if (prev_class == .none) return next_class;
        if (prev_class == .memory or next_class == .memory) return .memory;
        if (prev_class == .integer or next_class == .integer) return .integer;
        if (prev_class.isX87() or next_class.isX87()) return .memory;
        return .sse;
    }
};

/// Whether the value is being classified as an argument or a return value.
pub const Context = enum { ret, arg, other };

/// Classify under the Windows x64 calling convention.
/// "Any argument that doesn't fit in 8 bytes, or isn't 1, 2, 4, or 8 bytes, must be passed
/// by reference. … Structs and unions of size 8, 16, 32, or 64 bits … are passed as if they
/// were integers of the same size." Floats use the SSE registers.
pub fn classifyWindows(store: *const Store, start: Idx) Class {
    // Generated glue unwraps a single-variant tag union to its payload. A
    // zero-discriminant layout is therefore the same C ABI type, including
    // the otherwise special float and native-vector classes.
    var lay = store.getLayout(start);
    while (lay.tag == .tag_union) {
        const info = store.getTagUnionInfo(lay);
        if (info.variants.len != 1 or info.data.discriminant_size != 0) break;
        lay = store.getLayout(info.variants.get(0).payload_layout);
    }
    const size = store.layoutSize(lay);
    std.debug.assert(size > 0);

    switch (lay.tag) {
        .scalar => {
            const scalar = lay.getScalar();
            switch (scalar.tag) {
                .frac => switch (scalar.getFrac()) {
                    .f32, .f64 => return .sse,
                    // Dec is a 128-bit integer-backed value.
                    .dec => return .win_i128,
                },
                .int, .opaque_ptr => {},
                // RocStr is a 24-byte aggregate -> by reference.
                .str => return .memory,
                // A native 128-bit vector is indirect as an argument and XMM0 as a return;
                // the caller-facing lowering applies the context-sensitive half.
                .vector => return .win_i128,
            }
        },
        .box, .box_of_zst, .ptr, .dynamic => return .integer, // single pointer
        .list, .list_of_zst => return .memory, // 24-byte aggregate
        .struct_, .tag_union, .closure, .erased_callable => {},
        .zst, .hole => unreachable, // the size assertion above holds: callers never pass zero-sized values across the C ABI
    }

    if (size == 1 or size == 2 or size == 4 or size == 8) return .integer;
    return if (lay.tag == .scalar) .win_i128 else .memory;
}

/// Classify under the System V AMD64 ABI. Returns up to eight eightbyte classes; unused
/// trailing slots are `.none`.
pub fn classifySystemV(allocator: std.mem.Allocator, store: *const Store, idx: Idx, ctx: Context) std.mem.Allocator.Error![8]Class {
    // Roc has no ABI type whose System V classification depends on arg-vs-return
    // position; `ctx` is accepted for symmetry with the consumer.
    _ = ctx;
    const lay = store.getLayout(idx);
    const size = store.layoutSize(lay);
    std.debug.assert(size > 0);

    switch (lay.tag) {
        .scalar => {
            const scalar = lay.getScalar();
            switch (scalar.tag) {
                .opaque_ptr => return Class.one_integer,
                .int => return integerAggregateSysV(size),
                .frac => switch (scalar.getFrac()) {
                    .f32 => return Class.f32,
                    .f64 => return Class.f64,
                    .dec => return Class.two_integers, // i128-backed
                },
                // RocStr: three integer eightbytes -> exceeds 16 bytes -> memory.
                .str => return integerAggregateSysV(size),
                // One native 128-bit vector occupies one XMM register: SSE followed
                // by SSEUP, not two independent SSE registers.
                .vector => return .{ .sse, .sseup, .none, .none, .none, .none, .none, .none },
            }
        },
        // An erased callable is a refcounted pointer to its boxed payload,
        // exactly like a box. Classifying it as an aggregate would recurse
        // forever: classifyAggregateSysV has no case for it and would route
        // it right back here.
        .box, .box_of_zst, .ptr, .dynamic, .erased_callable => return Class.one_integer,
        .list, .list_of_zst => return integerAggregateSysV(size),
        .struct_, .tag_union, .closure => {
            if (size > 64) return Class.stack;
            var result: [8]Class = @splat(.none);
            try classifyAggregateSysV(allocator, store, &result, 0, idx);
            return finishSystemV(result, size);
        },
        .zst, .hole => unreachable, // the size assertion above holds: callers never pass zero-sized values across the C ABI
    }
}

/// An aggregate composed entirely of integer/pointer words, classified by size. More than
/// two eightbytes of integers is passed in memory under System V's post-merge rules.
fn integerAggregateSysV(size: u32) [8]Class {
    if (size <= 8) return Class.one_integer;
    if (size <= 16) return Class.two_integers;
    return Class.stack;
}

/// Classify an aggregate's eightbytes, combining each member into the
/// eightbyte it occupies. `base_offset` is the aggregate's start within the
/// top-level value. Combining is order-independent, so nested members wait on
/// an explicit worklist and aggregate nesting never becomes native call depth.
fn classifyAggregateSysV(allocator: std.mem.Allocator, store: *const Store, result: *[8]Class, base_offset: u32, idx: Idx) std.mem.Allocator.Error!void {
    const Member = struct { offset: u32, idx: Idx };
    // Aggregates classify in a few members, so the worklist starts on the stack.
    var pending_buffer: [256]u8 align(@alignOf(usize)) = undefined;
    var pending_state = std.heap.BufferFirstAllocator.init(&pending_buffer, allocator);
    const pending_allocator = pending_state.allocator();
    var pending: std.ArrayList(Member) = .empty;
    defer pending.deinit(pending_allocator);
    try pending.append(pending_allocator, .{ .offset = base_offset, .idx = idx });
    while (pending.pop()) |member| {
        const lay = store.getLayout(member.idx);
        switch (lay.tag) {
            .struct_ => {
                const struct_idx = lay.getStruct().idx;
                const field_count = store.getStructData(struct_idx).fields.count;
                var i: u32 = 0;
                while (i < field_count) : (i += 1) {
                    const field_off = member.offset + store.getStructFieldOffset(struct_idx, i);
                    // Unnamed padding holds uninitialized, alignment-1 bytes—not a
                    // typed member—so it classifies as INTEGER bytes (like a C
                    // `char[N]`), regardless of the type it borrowed its size from.
                    if (store.getStructFieldIsPadding(struct_idx, i)) {
                        classifyPaddingBytesSysV(result, field_off, store.getStructFieldSize(struct_idx, i));
                        continue;
                    }
                    try pending.append(pending_allocator, .{ .offset = field_off, .idx = store.getStructFieldLayout(struct_idx, i) });
                }
            },
            .tag_union => {
                const tu_idx = lay.getTagUnion().idx;
                const data = store.getTagUnionData(tu_idx);
                // Variant payloads overlap at the aggregate's start (union semantics).
                const variants = store.getTagUnionVariants(data);
                var v: usize = 0;
                while (v < variants.len) : (v += 1) {
                    const payload_idx = variants.get(v).payload_layout;
                    if (store.getLayout(payload_idx).tag == .zst) continue;
                    try pending.append(pending_allocator, .{ .offset = member.offset, .idx = payload_idx });
                }
                // The discriminant is an integer placed at its offset.
                if (data.discriminant_size > 0) {
                    const disc_off = member.offset + store.getTagUnionDiscriminantOffset(tu_idx);
                    combineInto(result, disc_off / 8, .integer);
                }
            },
            .closure => try pending.append(pending_allocator, .{ .offset = member.offset, .idx = lay.getClosure().captures_layout_idx }),
            // A zero-sized member occupies no bytes, so it contributes no eightbyte class.
            .zst, .hole => {},
            // A leaf member combines its own eightbyte classes.
            .scalar,
            .box,
            .box_of_zst,
            .list,
            .list_of_zst,
            .erased_callable,
            .ptr,
            .dynamic,
            => {
                const classes = try classifySystemV(allocator, store, member.idx, .other);
                var j: usize = 0;
                while (j < classes.len and classes[j] != .none) : (j += 1) {
                    combineInto(result, member.offset / 8 + j, classes[j]);
                }
            },
        }
    }
}

fn combineInto(result: *[8]Class, eightbyte: usize, class: Class) void {
    result[eightbyte] = Class.combineSystemV(result[eightbyte], class);
}

/// Classify `size` bytes of unnamed padding starting at `offset` as INTEGER,
/// marking every eightbyte the padding touches. Padding bytes are opaque
/// (alignment 1), so they behave like a C `char[N]` member for ABI purposes.
fn classifyPaddingBytesSysV(result: *[8]Class, offset: u32, size: u32) void {
    if (size == 0) return;
    var eightbyte = offset / 8;
    const last = (offset + size - 1) / 8;
    while (eightbyte <= last) : (eightbyte += 1) {
        combineInto(result, eightbyte, .integer);
    }
}

/// Apply System V's post-merge cleanup rules and return the final eightbyte classes.
fn finishSystemV(result_in: [8]Class, size: u32) [8]Class {
    var result = result_in;

    // "If one of the classes is MEMORY, the whole argument is passed in memory."
    // "If X87UP is not preceded by X87, the whole argument is passed in memory."
    for (result, 0..) |class, i| {
        if (class == .memory) return Class.stack;
        if (class == .x87up and (i == 0 or result[i - 1] != .x87)) return Class.stack;
    }

    // "If the size of the aggregate exceeds two eightbytes and the first eightbyte isn't SSE
    // or any other eightbyte isn't SSEUP, the whole argument is passed in memory."
    if (size > 16) {
        if (result[0] != .sse) return Class.stack;
        for (result[1..]) |class| {
            if (class != .sseup and class != .none) return Class.stack;
        }
    }

    // "If SSEUP is not preceded by SSE or SSEUP, it is converted to SSE."
    for (&result, 0..) |*item, i| {
        if (item.* == .sseup and result[i - 1] != .sse and result[i - 1] != .sseup) item.* = .sse;
    }
    return result;
}

const testing = std.testing;

fn testStruct(store: *Store, field_idxs: []const Idx) std.mem.Allocator.Error!Idx {
    var fields: [16]layout.StructField = undefined;
    for (field_idxs, 0..) |field_idx, i| {
        fields[i] = .{ .index = @intCast(i), .layout = field_idx };
    }
    return store.putStructFields(fields[0..field_idxs.len]);
}

test "x86_64 SysV: scalars" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, .i32, .arg));
    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, .i64, .arg));
    try testing.expectEqual(Class.two_integers, try classifySystemV(testing.allocator, &store, .i128, .arg));
    try testing.expectEqual(Class.two_integers, try classifySystemV(testing.allocator, &store, .dec, .arg));
    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, .opaque_ptr, .arg));
    try testing.expectEqual(Class.f32, try classifySystemV(testing.allocator, &store, .f32, .arg));
    try testing.expectEqual(Class.f64, try classifySystemV(testing.allocator, &store, .f64, .arg));
}

test "x86_64 SysV: native vectors use one SSE register recursively" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const vector_class = [8]Class{ .sse, .sseup, .none, .none, .none, .none, .none, .none };
    inline for (.{ Idx.u8x16, Idx.i8x16, Idx.u16x8, Idx.i16x8, Idx.u32x4, Idx.i32x4, Idx.u64x2, Idx.i64x2, Idx.f32x4, Idx.f64x2 }) |vector_idx| {
        try testing.expectEqual(vector_class, try classifySystemV(testing.allocator, &store, vector_idx, .arg));
        const wrapped = try testStruct(&store, &.{vector_idx});
        try testing.expectEqual(vector_class, try classifySystemV(testing.allocator, &store, wrapped, .ret));
    }

    const mixed = try testStruct(&store, &.{ .u8x16, .u8 });
    try testing.expectEqual(Class.stack, try classifySystemV(testing.allocator, &store, mixed, .arg));
}

test "x86_64 SysV: Plant and other small structs use registers" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Plant { i32, u32 } -> one INTEGER eightbyte.
    const plant = try testStruct(&store, &.{ .i32, .u32 });
    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, plant, .arg));

    // Two f32s share one eightbyte and become a single SSE (float_combine) slot.
    const two_f32 = try testStruct(&store, &.{ .f32, .f32 });
    const tf = try classifySystemV(testing.allocator, &store, two_f32, .arg);
    try testing.expectEqual(Class.float_combine, tf[0]);
    try testing.expectEqual(Class.none, tf[1]);

    // { f64, f64 } -> two SSE eightbytes.
    const two_f64 = try testStruct(&store, &.{ .f64, .f64 });
    try testing.expectEqual([8]Class{ .sse, .sse, .none, .none, .none, .none, .none, .none }, try classifySystemV(testing.allocator, &store, two_f64, .arg));

    // { i64, f64 } -> INTEGER then SSE.
    const mixed = try testStruct(&store, &.{ .i64, .f64 });
    try testing.expectEqual([8]Class{ .integer, .sse, .none, .none, .none, .none, .none, .none }, try classifySystemV(testing.allocator, &store, mixed, .arg));
}

test "x86_64 SysV: unnamed padding classifies as integer bytes, not its declared type" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // { x : U64, _ : F64 }—the second eightbyte is 8 bytes of unnamed, alignment-1
    // padding. It must classify as INTEGER (like a C `char[8]`), NOT SSE as a real
    // `double` member would, so a nominal mirroring `{ uint64_t; char[8]; }` is passed
    // in two integer registers rather than one integer + one SSE register.
    const padded = try store.putNominalStructFields(&.{
        .{ .index = 0, .layout = .u64 },
        .{ .index = 1, .layout = .f64, .is_padding = true },
    });
    try testing.expectEqual(Class.two_integers, try classifySystemV(testing.allocator, &store, padded, .arg));
}

test "x86_64 SysV: zero-sized members contribute no eightbyte class" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // { {}, U8 } -> the zero-sized field adds nothing; one INTEGER eightbyte.
    const pair = try testStruct(&store, &.{ .zst, .u8 });
    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, pair, .arg));

    // [Pair({}, U8), Nothing] -> the payload struct nests a zero-sized field.
    const union_idx = try store.putTagUnion(&.{ pair, .zst });
    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, union_idx, .arg));

    // { {}, F64 } -> the zero-sized field does not disturb the SSE eightbyte.
    const float_pair = try testStruct(&store, &.{ .zst, .f64 });
    try testing.expectEqual(Class.f64, try classifySystemV(testing.allocator, &store, float_pair, .arg));
}

test "x86_64 SysV: large aggregates go to memory" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // RocStr / RocList are 24 bytes -> memory.
    try testing.expectEqual(Class.stack, try classifySystemV(testing.allocator, &store, .str, .arg));
    const list_idx = try store.insertLayout(Layout.list(.u8));
    try testing.expectEqual(Class.stack, try classifySystemV(testing.allocator, &store, list_idx, .arg));

    // A 24-byte all-integer struct -> memory.
    const three_words = try testStruct(&store, &.{ .i64, .i64, .i64 });
    try testing.expectEqual(Class.stack, try classifySystemV(testing.allocator, &store, three_words, .arg));
}

test "x86_64 SysV: erased callable is passed as a pointer" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const erased_callable = try store.insertLayout(Layout.erasedCallable());

    try testing.expectEqual(Class.one_integer, try classifySystemV(testing.allocator, &store, erased_callable, .arg));
}

test "x86_64 Win64: size-based classification" {
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    try testing.expectEqual(Class.integer, classifyWindows(&store, .i32));
    try testing.expectEqual(Class.integer, classifyWindows(&store, .i64));
    try testing.expectEqual(Class.win_i128, classifyWindows(&store, .i128));
    try testing.expectEqual(Class.win_i128, classifyWindows(&store, .dec));
    try testing.expectEqual(Class.sse, classifyWindows(&store, .f64));
    try testing.expectEqual(Class.integer, classifyWindows(&store, .opaque_ptr));

    // Plant is 8 bytes -> passed by value as an integer.
    const plant = try testStruct(&store, &.{ .i32, .u32 });
    try testing.expectEqual(Class.integer, classifyWindows(&store, plant));

    // 16-byte struct: not in {1,2,4,8} -> by reference (memory).
    const two_words = try testStruct(&store, &.{ .i64, .i64 });
    try testing.expectEqual(Class.memory, classifyWindows(&store, two_words));

    // RocStr/RocList -> memory.
    try testing.expectEqual(Class.memory, classifyWindows(&store, .str));

    // A direct vector has Win64's vector argument/return rule; wrapping it in
    // a record makes it an ordinary 16-byte aggregate passed indirectly.
    try testing.expectEqual(Class.win_i128, classifyWindows(&store, .u8x16));
    const wrapped_vector = try testStruct(&store, &.{.u8x16});
    try testing.expectEqual(Class.memory, classifyWindows(&store, wrapped_vector));
}
