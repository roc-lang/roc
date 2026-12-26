//! arm32 (AAPCS32, VFP hard-float variant) C-ABI parameter/return
//! classification for Roc layouts, from the AAPCS32 specification (IHI0042).
//!
//! The classification is by kind; the register and stack assignment
//! (`call.assignPhysicalArgs`) applies the allocation rules:
//! - a fundamental integer or pointer of at most four bytes is one core
//!   register word; a 64-bit integer is an even core-register pair (C.3) and
//!   is never split;
//! - f32/f64 values and homogeneous floating-point aggregates of one to four
//!   members of one width, and a 128-bit vector (or an aggregate wrapping
//!   exactly one), are co-processor register candidates (VFP registers, with
//!   back-filling);
//! - every other composite, an aggregate of two or more vectors included
//!   (see `countVectors`), is a sequence of words that may be split between
//!   the last core registers and the stack (C.5);
//! - a composite result wider than four bytes is returned in memory through
//!   a pointer in r0.
//!
//! Roc's I128/U128/Dec have no C fundamental type on arm32: each is a 16-byte,
//! 16-aligned composite of two 64-bit words, which AAPCS32 passes 8-aligned
//! (it caps argument alignment at 8).

const std = @import("std");

const layout = @import("../layout.zig");
const store_mod = @import("../store.zig");

const Store = store_mod.Store;
const Idx = layout.Idx;
const Layout = layout.Layout;

/// How a value is passed or returned under AAPCS32 VFP.
pub const Class = union(enum) {
    /// Core-register words: `count` of them, holding the value's bytes in
    /// order. `fundamental` is a C integer or pointer, which is never split
    /// between registers and the stack; a composite may be.
    words: Words,
    /// f32/f64 scalars and homogeneous floating-point aggregates, in VFP
    /// registers.
    float_array: FloatArray,
    /// A 128-bit vector (or an aggregate transparently wrapping exactly one),
    /// in one Q register.
    vector: layout.Vector,
    /// Returned in memory through a result pointer (results only).
    memory,
};

/// A value's core-register words; see `Class.words`.
pub const Words = struct {
    /// AAPCS32 passes a composite of any size by value, so this is not
    /// bounded by the four core registers.
    count: u32,
    fundamental: bool,
};

/// A homogeneous aggregate of `count` floats, each `elem_bits` wide (32 or 64).
pub const FloatArray = struct {
    count: u8,
    elem_bits: u16,
};

/// AAPCS32 VFP passes a homogeneous float aggregate of at most four members
/// in VFP registers.
const max_hfa_members = 4;

/// Whether a value is an argument or the result.
pub const Position = enum { arg, ret };

/// Classify how the value of layout `idx` is passed (`.arg`) or returned
/// (`.ret`) under AAPCS32 VFP. The layout must have runtime bits.
pub fn classifyType(allocator: std.mem.Allocator, store: *const Store, idx: Idx, position: Position) std.mem.Allocator.Error!Class {
    const lay = store.getLayout(idx);
    const size = store.layoutSize(lay);
    std.debug.assert(size > 0);

    if (fundamentalKind(store, idx)) |kind| return switch (kind) {
        .word => .{ .words = .{ .count = 1, .fundamental = true } },
        .doubleword => .{ .words = .{ .count = 2, .fundamental = true } },
        .float => |bits| .{ .float_array = .{ .count = 1, .elem_bits = bits } },
        .vector => |vector| .{ .vector = vector },
    };

    // Composites.
    var maybe_vector_kind: ?layout.Vector = null;
    if (try countVectors(allocator, store, idx, &maybe_vector_kind) == 1) return .{ .vector = maybe_vector_kind.? };
    var maybe_float_bits: ?u16 = null;
    if (try countFloats(allocator, store, idx, &maybe_float_bits)) |float_count| {
        if (float_count >= 1 and float_count <= max_hfa_members) {
            return .{ .float_array = .{ .count = float_count, .elem_bits = maybe_float_bits.? } };
        }
    }
    if (position == .ret and size > 4) return .memory;
    return .{ .words = .{ .count = @intCast((size + 3) / 4), .fundamental = false } };
}

const Fundamental = union(enum) {
    word,
    doubleword,
    float: u16,
    vector: layout.Vector,
};

/// The C fundamental type glue gives `start`, or null for a composite.
fn fundamentalKind(store: *const Store, start: Idx) ?Fundamental {
    // Glue unwraps a single-variant union to its payload, which has no
    // runtime discriminant, and so does this. It loops, so wrapper nesting
    // never becomes native call depth.
    var lay = store.getLayout(start);
    while (lay.tag == .tag_union) {
        const info = store.getTagUnionInfo(lay);
        if (info.variants.len != 1 or info.data.discriminant_size != 0) break;
        lay = store.getLayout(info.variants.get(0).payload_layout);
    }
    return switch (lay.tag) {
        .scalar => {
            const scalar = lay.getScalar();
            return switch (scalar.tag) {
                .int => switch (store.layoutSize(lay)) {
                    1, 2, 4 => .word,
                    8 => .doubleword,
                    // I128/U128 are composites on arm32.
                    else => null,
                },
                .opaque_ptr => .word,
                .frac => switch (scalar.getFrac()) {
                    .f32 => .{ .float = 32 },
                    .f64 => .{ .float = 64 },
                    // Dec is a 16-byte composite on arm32.
                    .dec => null,
                },
                .vector => .{ .vector = scalar.getVector() },
                // RocStr is a three-word composite.
                .str => null,
            };
        },
        .box, .box_of_zst, .ptr, .dynamic, .erased_callable => .word,
        .tag_union => {
            // A payload-free union is its unsigned discriminant integer.
            const info = store.getTagUnionInfo(lay);
            for (0..info.variants.len) |i| {
                if (store.layoutSize(store.getLayout(info.variants.get(i).payload_layout)) != 0) return null;
            }
            return switch (store.layoutSize(lay)) {
                1, 2, 4 => .word,
                8 => .doubleword,
                else => null,
            };
        },
        .list, .list_of_zst, .struct_, .closure => null,
        .zst, .hole => unreachable, // classifyType asserts a non-zero size, and callers never pass zero-sized values across the C ABI
    };
}

/// Count the vector members of an aggregate whose leaves are all 128-bit
/// vectors, or null the moment any other member, or padding that reserves
/// bytes, is seen. A zero-sized field is no member: the struct a host
/// declares has no such field. Exactly one vector makes the aggregate a
/// transparent Q-register value.
///
/// Two or more make it an ordinary composite (core-register words as an
/// argument, memory as a result), although AAPCS32 VFP (section 6.1.2.1)
/// makes a homogeneous aggregate of two to four 128-bit vectors a VFP
/// register candidate. That is the host-boundary contract hosts compile to:
/// generated C glue spells the members of such an aggregate as vector/byte
/// unions, which clang passes in core registers and the stack and returns in
/// memory. Zig rejects vectors in an `extern struct` and stable Rust has no
/// 32-bit Arm vector types, so neither declares such an aggregate. A C struct
/// of bare vectors would take the VFP register rule, which is why glue does
/// not declare one.
///
/// Counting stops at two because higher counts classify alike. Members are
/// visited in order on an explicit stack, so aggregate nesting never becomes
/// native call depth.
fn countVectors(allocator: std.mem.Allocator, store: *const Store, idx: Idx, maybe_kind: *?layout.Vector) std.mem.Allocator.Error!?u8 {
    // Aggregates classify in a few members, so the worklist starts on the stack.
    var pending_buffer: [256]u8 align(@alignOf(usize)) = undefined;
    var pending_state = std.heap.BufferFirstAllocator.init(&pending_buffer, allocator);
    const pending_allocator = pending_state.allocator();
    var pending: std.ArrayList(Idx) = .empty;
    defer pending.deinit(pending_allocator);
    try pending.append(pending_allocator, idx);
    var count: u8 = 0;
    // Members are visited last first. The order cannot change the result:
    // only a count of exactly one matters, and a non-vector member or a
    // second vector rules it out wherever it sits.
    while (pending.pop()) |current| {
        const lay = store.getLayout(current);
        switch (lay.tag) {
            .struct_ => {
                const struct_idx = lay.getStruct().idx;
                const field_count = store.getStructData(struct_idx).fields.count;
                const start = pending.items.len;
                var i: u32 = 0;
                while (i < field_count) : (i += 1) {
                    const field = store.getStructField(struct_idx, i);
                    if (field.is_padding) {
                        // Zero-sized padding reserves no bytes: it is no member of
                        // the struct the host declares.
                        if (store.layoutSize(store.getLayout(field.layout)) == 0) continue;
                        return null;
                    }
                    try pending.append(pending_allocator, field.layout);
                }
                std.mem.reverse(Idx, pending.items[start..]);
            },
            .scalar => {
                const scalar = lay.getScalar();
                if (scalar.tag != .vector) return null;
                if (maybe_kind.* == null) maybe_kind.* = scalar.getVector();
                count += 1;
                if (count > 1) return count;
            },
            .tag_union => {
                const info = store.getTagUnionInfo(lay);
                if (info.variants.len != 1 or info.data.discriminant_size != 0) return null;
                try pending.append(pending_allocator, info.variants.get(0).payload_layout);
            },
            // A zero-sized field adds nothing, as in the AAPCS64 classifier.
            .zst, .hole => {},
            .box, .box_of_zst, .list, .list_of_zst, .closure, .erased_callable, .ptr, .dynamic => return null,
        }
    }
    return count;
}

/// Count the float members of a homogeneous aggregate, or null the moment a
/// member is not an f32/f64 of the aggregate's one width, padding reserves
/// bytes, a union has more than one variant or a discriminant, or there are
/// more than four members. Members are visited in order on an explicit
/// stack, so aggregate nesting never becomes native call depth.
fn countFloats(allocator: std.mem.Allocator, store: *const Store, idx: Idx, maybe_bits: *?u16) std.mem.Allocator.Error!?u8 {
    // Aggregates classify in a few members, so the worklist starts on the stack.
    var pending_buffer: [256]u8 align(@alignOf(usize)) = undefined;
    var pending_state = std.heap.BufferFirstAllocator.init(&pending_buffer, allocator);
    const pending_allocator = pending_state.allocator();
    var pending: std.ArrayList(Idx) = .empty;
    defer pending.deinit(pending_allocator);
    try pending.append(pending_allocator, idx);
    var count: u8 = 0;
    // Members are visited last first. The order cannot change the result:
    // every member must have the first width seen, and any mismatch gives
    // null.
    while (pending.pop()) |current| {
        const lay = store.getLayout(current);
        switch (lay.tag) {
            .struct_ => {
                const struct_idx = lay.getStruct().idx;
                const field_count = store.getStructData(struct_idx).fields.count;
                const start = pending.items.len;
                var i: u32 = 0;
                while (i < field_count) : (i += 1) {
                    const field = store.getStructField(struct_idx, i);
                    if (field.is_padding) {
                        // Zero-sized padding reserves no bytes: it is no member of
                        // the struct the host declares.
                        if (store.layoutSize(store.getLayout(field.layout)) == 0) continue;
                        return null;
                    }
                    try pending.append(pending_allocator, field.layout);
                }
                std.mem.reverse(Idx, pending.items[start..]);
            },
            .scalar => {
                const scalar = lay.getScalar();
                if (scalar.tag != .frac) return null;
                const bits: u16 = switch (scalar.getFrac()) {
                    .f32 => 32,
                    .f64 => 64,
                    .dec => return null,
                };
                if (maybe_bits.*) |existing| {
                    if (existing != bits) return null;
                } else maybe_bits.* = bits;
                count += 1;
                if (count > max_hfa_members) return null;
            },
            .tag_union => {
                const info = store.getTagUnionInfo(lay);
                if (info.variants.len != 1 or info.data.discriminant_size != 0) return null;
                try pending.append(pending_allocator, info.variants.get(0).payload_layout);
            },
            // A zero-sized field adds nothing, as in the AAPCS64 classifier.
            .zst, .hole => {},
            .box, .box_of_zst, .list, .list_of_zst, .closure, .erased_callable, .ptr, .dynamic => return null,
        }
    }
    return count;
}

const testing = std.testing;

/// Build a struct layout from the given field layout indices (in semantic order).
fn testStruct(store: *Store, field_idxs: []const Idx) std.mem.Allocator.Error!Idx {
    var fields: [16]layout.StructField = undefined;
    for (field_idxs, 0..) |field_idx, i| {
        fields[i] = .{ .index = @intCast(i), .layout = field_idx };
    }
    return store.putStructFields(fields[0..field_idxs.len]);
}

test "arm32 classify: fundamental types" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const word: Class = .{ .words = .{ .count = 1, .fundamental = true } };
    const pair: Class = .{ .words = .{ .count = 2, .fundamental = true } };
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, .u8, .arg));
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, .i32, .ret));
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, .opaque_ptr, .arg));
    try testing.expectEqual(pair, try classifyType(testing.allocator, &store, .u64, .arg));
    try testing.expectEqual(pair, try classifyType(testing.allocator, &store, .i64, .ret));
    try testing.expectEqual(Class{ .float_array = .{ .count = 1, .elem_bits = 32 } }, try classifyType(testing.allocator, &store, .f32, .arg));
    try testing.expectEqual(Class{ .float_array = .{ .count = 1, .elem_bits = 64 } }, try classifyType(testing.allocator, &store, .f64, .ret));
    try testing.expectEqual(Class{ .vector = .u8x16 }, try classifyType(testing.allocator, &store, .u8x16, .arg));
    // Bool is a payload-free union: its one-byte discriminant integer.
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, .bool, .ret));
    // A box, a dynamic value and an erased callable are each one pointer.
    const box = try store.insertLayout(Layout.box(.u8));
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, box, .arg));
    const dynamic = try store.insertLayout(Layout.dynamic());
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, dynamic, .arg));
    const erased_callable = try store.insertLayout(Layout.erasedCallable());
    try testing.expectEqual(word, try classifyType(testing.allocator, &store, erased_callable, .ret));
}

test "arm32 classify: 128-bit integers and Dec are composites" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const four: Class = .{ .words = .{ .count = 4, .fundamental = false } };
    try testing.expectEqual(four, try classifyType(testing.allocator, &store, .i128, .arg));
    try testing.expectEqual(four, try classifyType(testing.allocator, &store, .dec, .arg));
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, .u128, .ret));
}

test "arm32 classify: a composite over 1020 bytes is still words" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const u64s: [16]Idx = @splat(.u64);
    const row = try testStruct(&store, &u64s);
    const rows: [16]Idx = @splat(row);
    const table = try testStruct(&store, &rows);
    // 2048 bytes: 512 words, all passed by value.
    try testing.expectEqual(Class{ .words = .{ .count = 512, .fundamental = false } }, try classifyType(testing.allocator, &store, table, .arg));
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, table, .ret));
}

test "arm32 classify: RocStr and RocList are three-word composites" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const three: Class = .{ .words = .{ .count = 3, .fundamental = false } };
    try testing.expectEqual(three, try classifyType(testing.allocator, &store, .str, .arg));
    const list_idx = try store.insertLayout(Layout.list(.u8));
    try testing.expectEqual(three, try classifyType(testing.allocator, &store, list_idx, .arg));
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, .str, .ret));
}

test "arm32 classify: small composites return in r0, larger ones in memory" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const small = try testStruct(&store, &.{ .u16, .u8 });
    try testing.expectEqual(Class{ .words = .{ .count = 1, .fundamental = false } }, try classifyType(testing.allocator, &store, small, .ret));
    // A struct wrapping a U64 is a composite, unlike a bare U64.
    const wrapped = try testStruct(&store, &.{.u64});
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, wrapped, .ret));
    try testing.expectEqual(Class{ .words = .{ .count = 2, .fundamental = false } }, try classifyType(testing.allocator, &store, wrapped, .arg));
}

test "arm32 classify: homogeneous float aggregates and vectors" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const two_f32 = try testStruct(&store, &.{ .f32, .f32 });
    try testing.expectEqual(Class{ .float_array = .{ .count = 2, .elem_bits = 32 } }, try classifyType(testing.allocator, &store, two_f32, .ret));
    const four_f64 = try testStruct(&store, &.{ .f64, .f64, .f64, .f64 });
    try testing.expectEqual(Class{ .float_array = .{ .count = 4, .elem_bits = 64 } }, try classifyType(testing.allocator, &store, four_f64, .arg));
    const five_f32 = try testStruct(&store, &.{ .f32, .f32, .f32, .f32, .f32 });
    try testing.expectEqual(Class{ .words = .{ .count = 5, .fundamental = false } }, try classifyType(testing.allocator, &store, five_f32, .arg));
    const mixed = try testStruct(&store, &.{ .f32, .f64 });
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, mixed, .ret));
    const one_vector = try testStruct(&store, &.{.i32x4});
    try testing.expectEqual(Class{ .vector = .i32x4 }, try classifyType(testing.allocator, &store, one_vector, .ret));
    // The members of a nested aggregate count as members of the outer one.
    const nested = try testStruct(&store, &.{ two_f32, .f32 });
    try testing.expectEqual(Class{ .float_array = .{ .count = 3, .elem_bits = 32 } }, try classifyType(testing.allocator, &store, nested, .arg));
}

test "arm32 classify: two or more vectors are words as an argument and memory as a result" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const two_vectors = try testStruct(&store, &.{ .u8x16, .u8x16 });
    try testing.expectEqual(Class{ .words = .{ .count = 8, .fundamental = false } }, try classifyType(testing.allocator, &store, two_vectors, .arg));
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, two_vectors, .ret));
}

test "arm32 classify: a single-variant wrapper is its payload" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const wrapped_u64 = try store.putTagUnion(&.{.u64});
    try testing.expectEqual(Class{ .words = .{ .count = 2, .fundamental = true } }, try classifyType(testing.allocator, &store, wrapped_u64, .arg));
    const wrapped_f32 = try store.putTagUnion(&.{.f32});
    const floats = try testStruct(&store, &.{ wrapped_f32, .f32 });
    try testing.expectEqual(Class{ .float_array = .{ .count = 2, .elem_bits = 32 } }, try classifyType(testing.allocator, &store, floats, .arg));
    const wrapped_vector = try store.putTagUnion(&.{.u8x16});
    const one_vector = try testStruct(&store, &.{wrapped_vector});
    try testing.expectEqual(Class{ .vector = .u8x16 }, try classifyType(testing.allocator, &store, one_vector, .arg));
}

test "arm32 classify: deep nesting never becomes native call depth" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const depth = 100_000;
    var record: Idx = .f32;
    for (0..depth) |_| record = try testStruct(&store, &.{record});
    try testing.expectEqual(Class{ .float_array = .{ .count = 1, .elem_bits = 32 } }, try classifyType(testing.allocator, &store, record, .arg));
    var wrapper: Idx = .u64;
    for (0..depth) |_| wrapper = try store.putTagUnion(&.{wrapper});
    try testing.expectEqual(Class{ .words = .{ .count = 2, .fundamental = true } }, try classifyType(testing.allocator, &store, wrapper, .arg));
}

test "arm32 classify: zero-sized fields are not aggregate members" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    const float = try testStruct(&store, &.{ .zst, .f32 });
    try testing.expectEqual(try classifyType(testing.allocator, &store, .f32, .arg), try classifyType(testing.allocator, &store, float, .arg));
    const vector = try testStruct(&store, &.{ .zst, .u8x16 });
    try testing.expectEqual(Class{ .vector = .u8x16 }, try classifyType(testing.allocator, &store, vector, .arg));
    const words = try testStruct(&store, &.{ .zst, .u32, .u32 });
    const plain = try testStruct(&store, &.{ .u32, .u32 });
    try testing.expectEqual(try classifyType(testing.allocator, &store, plain, .arg), try classifyType(testing.allocator, &store, words, .arg));

    // { x : F64, y : F64, _ : {} }: the zero-sized `_` only opts the record
    // into declared order. The host's struct has no such member, so the
    // aggregate is a 2×f64 HFA (two d registers).
    const declared_order_floats = try store.putNominalStructFields(&.{
        .{ .index = 0, .layout = .f64 },
        .{ .index = 1, .layout = .f64 },
        .{ .index = 2, .layout = .zst, .is_padding = true },
    });
    const hfa: Class = .{ .float_array = .{ .count = 2, .elem_bits = 64 } };
    try testing.expectEqual(hfa, try classifyType(testing.allocator, &store, declared_order_floats, .arg));
    try testing.expectEqual(hfa, try classifyType(testing.allocator, &store, declared_order_floats, .ret));

    // { v : U8x16, _ : {} } is the host's one-vector struct, one Q register.
    const declared_order_vector = try store.putNominalStructFields(&.{
        .{ .index = 0, .layout = .u8x16 },
        .{ .index = 1, .layout = .zst, .is_padding = true },
    });
    try testing.expectEqual(Class{ .vector = .u8x16 }, try classifyType(testing.allocator, &store, declared_order_vector, .arg));
    try testing.expectEqual(Class{ .vector = .u8x16 }, try classifyType(testing.allocator, &store, declared_order_vector, .ret));
}

test "arm32 classify: padding that reserves bytes makes an aggregate neither an HFA nor a vector" {
    var store = try Store.init(testing.allocator, .u32);
    defer store.deinit();

    // Padding that reserves bytes is no float member, so
    // { a : F32, b : F32, _ : F32 } is three words, not a 3×f32 HFA.
    const floats = try store.putNominalStructFields(&.{
        .{ .index = 0, .layout = .f32 },
        .{ .index = 1, .layout = .f32 },
        .{ .index = 2, .layout = .f32, .is_padding = true },
    });
    try testing.expectEqual(Class{ .words = .{ .count = 3, .fundamental = false } }, try classifyType(testing.allocator, &store, floats, .arg));

    // Nor is it a vector member, so { v : U8x16, _ : U8 } is words as an
    // argument and memory as a result, not the host's one-vector struct. Roc
    // aligns a vector to 16 bytes, so the record is 32 bytes.
    const vector = try store.putNominalStructFields(&.{
        .{ .index = 0, .layout = .u8x16 },
        .{ .index = 1, .layout = .u8, .is_padding = true },
    });
    try testing.expectEqual(Class{ .words = .{ .count = 8, .fundamental = false } }, try classifyType(testing.allocator, &store, vector, .arg));
    try testing.expectEqual(Class.memory, try classifyType(testing.allocator, &store, vector, .ret));
}
