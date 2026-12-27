//! The descriptor operations compiled code performs through the runtime
//! rather than inline: component addresses by index or through a nominal's
//! backing, value construction, representation adaptation by coercion plan,
//! and the list operations a `.boxy` generic body emits with an element
//! descriptor (design.md "Dynamic Values In LIR"). Every field and variant
//! is reached by a position the compiler computed; nothing here looks one up
//! by name. `exports.zig` exposes each as a `roc_desc_*` C entry point.

const std = @import("std");
const builtins = @import("builtins");
const desc_mod = @import("desc.zig");
const walk = @import("walk.zig");

const RocOps = builtins.host_abi.RocOps;
const RocList = builtins.list.RocList;
const UpdateMode = builtins.utils.UpdateMode;
const list = builtins.list;
const utils = builtins.utils;
const erased_callable = builtins.erased_callable;

const TypeDesc = desc_mod.TypeDesc;
const Variant = desc_mod.Variant;
const AdaptPlan = desc_mod.AdaptPlan;

const invariant = walk.invariant;

/// A nominal shares its backing's layout; field and tag lookups read the
/// backing's entries.
pub fn backing(desc: *const TypeDesc) *const TypeDesc {
    var current = desc;
    while (current.kind == .nominal) current = current.child.?;
    return current;
}

fn recordOf(desc: *const TypeDesc, ops: *RocOps) *const TypeDesc {
    const record = backing(desc);
    if (record.kind != .record and record.kind != .tuple) invariant(ops, "a field address of a descriptor that is not a record or tuple");
    return record;
}

fn unionOf(desc: *const TypeDesc, ops: *RocOps) *const TypeDesc {
    const union_desc = backing(desc);
    if (union_desc.kind != .tag_union) invariant(ops, "a tag of a descriptor that is not a tag union");
    return union_desc;
}

/// The offset of argument `index` of `variant` within its union's bytes.
fn payloadOffset(variant: *const Variant, index: u32) u32 {
    if (variant.payload_count == 1) return 0;
    return variant.payload.fieldBySemanticIndex(index).offset;
}

fn payloadDesc(variant: *const Variant, index: u32) *const TypeDesc {
    if (variant.payload_count == 1) return variant.payload;
    return variant.payload.fieldBySemanticIndex(index).desc;
}

/// The address of the value a component slot `desc` describes holds: the
/// slot itself, or the payload of the box a recursive type's layout puts
/// in the slot.
pub fn componentAddr(desc: *const TypeDesc, slot: [*]u8) [*]u8 {
    if (desc.kind != .recursive_box) return slot;
    return boxPayloadAddr(desc.child.?, @ptrCast(@alignCast(slot)));
}

/// The most bytes `copySmall` copies.
const max_small_copy = 32;

/// Copy `size` bytes, at most `max_small_copy`, with loads and stores alone.
/// Every byte is loaded before any is stored. A word, by far the most common
/// component, takes one comparison.
inline fn copySmall(dst: [*]u8, src: [*]const u8, size: u32) void {
    std.debug.assert(size <= max_small_copy);
    if (size == 8) return copyEnds(u64, dst, src, 8);
    if (size > 16) return copyEnds(u128, dst, src, size);
    if (size > 8) return copyEnds(u64, dst, src, size);
    if (size >= 4) return copyEnds(u32, dst, src, size);
    if (size >= 2) return copyEnds(u16, dst, src, size);
    if (size == 1) dst[0] = src[0];
}

/// Copy `len` bytes, between one and two `T`s, by their first and last `T`.
inline fn copyEnds(comptime T: type, dst: [*]u8, src: [*]const u8, len: u32) void {
    const last = len - @sizeOf(T);
    const head = @as(*align(1) const T, @ptrCast(src)).*;
    const tail = @as(*align(1) const T, @ptrCast(src + last)).*;
    @as(*align(1) T, @ptrCast(dst)).* = head;
    @as(*align(1) T, @ptrCast(dst + last)).* = tail;
}

/// The most bytes `clearSmall` clears.
const max_small_clear = 16;

/// Zero `len` bytes, at most `max_small_clear`, with stores alone.
inline fn clearSmall(dst: [*]u8, len: u32) void {
    std.debug.assert(len <= max_small_clear);
    if (len == 0) return;
    if (len >= 8) return clearEnds(u64, dst, len);
    if (len >= 4) return clearEnds(u32, dst, len);
    if (len >= 2) return clearEnds(u16, dst, len);
    dst[0] = 0;
}

/// Zero `len` bytes, between one and two `T`s, by their first and last `T`.
inline fn clearEnds(comptime T: type, dst: [*]u8, len: u32) void {
    @as(*align(1) T, @ptrCast(dst)).* = 0;
    @as(*align(1) T, @ptrCast(dst + len - @sizeOf(T))).* = 0;
}

/// Move the value at `src` into the component slot `desc` describes,
/// boxing it when the slot is a recursive type's box.
fn writeComponent(desc: *const TypeDesc, slot: [*]u8, src: [*]const u8, ops: *RocOps) void {
    if (desc.kind == .recursive_box) return buildBox(desc.child.?, @ptrCast(@alignCast(slot)), src, ops);
    walk.copyBytes(slot, src, desc.size);
}

fn writeDiscriminant(desc: *const TypeDesc, bytes: [*]u8, discriminant: u32) void {
    const at = bytes + desc.discriminant_offset;
    switch (desc.discriminant_size) {
        0 => {},
        1 => at[0] = @intCast(discriminant),
        2 => std.mem.writeInt(u16, at[0..2], @intCast(discriminant), .little),
        4 => std.mem.writeInt(u32, at[0..4], discriminant, .little),
        8 => std.mem.writeInt(u64, at[0..8], discriminant, .little),
        else => unreachable, // the compiler only produces 0, 1, 2, 4, or 8
    }
}

// Component addresses.

/// The address of field `field_index` of the record or tuple at `base`.
pub fn fieldAddr(desc: *const TypeDesc, base: [*]u8, field_index: u32, ops: *RocOps) [*]u8 {
    const record = recordOf(desc, ops);
    if (field_index >= record.count) invariant(ops, "a field index past its record's fields");
    const field = record.fieldBySemanticIndex(field_index);
    return componentAddr(field.desc, base + field.offset);
}

/// Release the slot of field `field_index` of the record or tuple at `base`
/// once the field's value has moved out of it. A slot that is a recursion box
/// gives up its reference to the box: the last one frees the allocation
/// without releasing the value that left, and any other one leaves the box to
/// its remaining holders, whose value the moved copy now shares. Every other
/// slot is the value itself and holds nothing further.
pub fn fieldReleaseBox(desc: *const TypeDesc, base: [*]u8, field_index: u32, ops: *RocOps) void {
    const record = recordOf(desc, ops);
    if (field_index >= record.count) invariant(ops, "a field index past its record's fields");
    const field = record.fieldBySemanticIndex(field_index);
    releaseSlotBox(field.desc, base + field.offset, ops);
}

/// Move field `field_index` of the record or tuple at `base` to `dst`: its
/// value's bytes are copied there, and then its slot is released as
/// `fieldReleaseBox` does.
pub fn fieldTake(desc: *const TypeDesc, base: [*]u8, field_index: u32, dst: [*]u8, ops: *RocOps) void {
    const record = recordOf(desc, ops);
    if (field_index >= record.count) invariant(ops, "a field index past its record's fields");
    const field = record.fieldBySemanticIndex(field_index);
    const slot = base + field.offset;
    if (field.desc.kind != .recursive_box) return walk.copyBytes(dst, slot, field.desc.size);
    walk.copyBytes(dst, componentAddr(field.desc, slot), field.desc.child.?.size);
    releaseSlotBox(field.desc, slot, ops);
}

/// Retain the value field `field_index` of the record or tuple at `base`
/// stores, in its slot: a slot that is a recursion box takes a further
/// reference to the box, not to what the box holds.
pub fn fieldIncref(desc: *const TypeDesc, base: [*]u8, field_index: u32, ops: *RocOps) void {
    if (!desc.flags.contains_refcounted) return;
    const record = recordOf(desc, ops);
    if (field_index >= record.count) invariant(ops, "a field index past its record's fields");
    const field = record.fieldBySemanticIndex(field_index);
    if (field.desc.flags.contains_refcounted) walk.incref(field.desc, base + field.offset, 1, ops);
}

/// Release the value field `field_index` of the record or tuple at `base`
/// stores, in its slot: a slot that is a recursion box gives up its reference
/// to the box, and the last one releases what the box holds.
pub fn fieldDecref(desc: *const TypeDesc, base: [*]u8, field_index: u32, ops: *RocOps) void {
    if (!desc.flags.contains_refcounted) return;
    const record = recordOf(desc, ops);
    if (field_index >= record.count) invariant(ops, "a field index past its record's fields");
    const field = record.fieldBySemanticIndex(field_index);
    if (field.desc.flags.contains_refcounted) walk.decref(field.desc, base + field.offset, ops);
}

/// `fieldReleaseBox` for the only payload of the active variant of the tag
/// union at `base`.
pub fn tagPayloadReleaseBox(desc: *const TypeDesc, base: [*]u8, ops: *RocOps) void {
    const union_desc = unionOf(desc, ops);
    const variant = &union_desc.variants()[union_desc.readDiscriminant(base)];
    if (variant.payload_count != 1) invariant(ops, "a moved tag payload that is not its tag's only payload");
    releaseSlotBox(payloadDesc(variant, 0), base + payloadOffset(variant, 0), ops);
}

/// Release the component slot `desc` describes once its value has moved out.
fn releaseSlotBox(desc: *const TypeDesc, slot: [*]u8, ops: *RocOps) void {
    if (desc.kind != .recursive_box) return;
    const payload = desc.child.?;
    if (payload.size == 0) return;
    const box: ?[*]u8 = @as(*const ?[*]u8, @ptrCast(@alignCast(slot))).*;
    if (utils.isUnique(box, ops)) {
        utils.freeDataPtrC(box, payload.alignment, payload.flags.contains_refcounted, ops);
        return;
    }
    walk.incref(payload, boxPayloadAddr(payload, @ptrCast(@alignCast(slot))), 1, ops);
    walk.decref(desc, slot, ops);
}

/// The discriminant of the tag union value at `base`.
pub fn tagDiscriminant(desc: *const TypeDesc, base: [*]const u8, ops: *RocOps) u32 {
    const union_desc = backing(desc);
    if (union_desc.kind != .tag_union and union_desc.kind != .bool) invariant(ops, "a discriminant of a descriptor that is not a tag union");
    return union_desc.readDiscriminant(base);
}

/// The address of payload `payload_index` of the value's active variant.
/// Lowering establishes the variant before projecting its typed payload;
/// the stored discriminant indexes the union's variants.
pub fn tagPayloadAddr(desc: *const TypeDesc, base: [*]u8, payload_index: u32, ops: *RocOps) [*]u8 {
    const union_desc = backing(desc);
    if (union_desc.kind != .tag_union) invariant(ops, "a payload of a descriptor that is not a tag union");
    const variant = &union_desc.variants()[union_desc.readDiscriminant(base)];
    if (payload_index >= variant.payload_count) invariant(ops, "a tag argument index past its tag's arguments");
    return componentAddr(payloadDesc(variant, payload_index), base + payloadOffset(variant, payload_index));
}

/// The address of item `index` of a list whose items `elem` describes.
pub fn listElemAddr(elem: *const TypeDesc, roc_list: *const RocList, index: u64) [*]u8 {
    if (elem.size == 0) return walk.zeroSizedPtr();
    return roc_list.bytes.? + @as(usize, @intCast(index)) * elem.size;
}

/// The payload of a box whose payload `desc` describes. A box of a
/// zero-sized payload holds no allocation.
pub fn boxPayloadAddr(desc: *const TypeDesc, box: *const usize) [*]u8 {
    // A box of a function is the callable itself (design.md "Function Values").
    if (desc.kind == .erased_callable and desc.child == null) return @ptrCast(@constCast(box));
    const word = box.* & ~utils.DATA_PTR_TAG_MASK;
    if (desc.size == 0 or word == 0) return walk.zeroSizedPtr();
    return @ptrFromInt(word);
}

// Construction. Every value operand is the address of its bytes.

/// Write the record `desc` describes to `dst` from its fields' bytes.
pub fn buildRecord(desc: *const TypeDesc, dst: [*]u8, fields: []const [*]const u8, ops: *RocOps) void {
    const record = recordOf(desc, ops);
    if (fields.len > record.count) invariant(ops, "a record built from more fields than its descriptor has");
    if (!buildSmallRecord(record, dst, fields)) @call(.never_inline, buildAnyRecord, .{ record, dst, fields, ops });
}

/// `buildRecord` for a record without recursion boxes that is given all its
/// fields, each of them small, without a call. Returns false for any other
/// record, whose bytes are then unspecified. No field's value has moved or
/// been boxed by then, so the caller builds it from the start.
inline fn buildSmallRecord(record: *const TypeDesc, dst: [*]u8, fields: []const [*]const u8) bool {
    if (fields.len != record.count) return false;
    var initialized_size: u32 = 0;
    for (record.fields()) |*field| {
        const size = field.desc.size;
        if (size > max_small_copy or field.desc.kind == .recursive_box) return false;
        copySmall(dst + field.offset, fields[field.field_index], size);
        initialized_size += size;
    }
    const gap = record.size - initialized_size;
    if (gap == 0) return true;
    // Structural order sorts fields by descending alignment, so its only
    // unwritten bytes are the ones after the last field.
    if (record.flags.declared_order or gap > max_small_clear) return false;
    clearSmall(dst + initialized_size, gap);
    return true;
}

fn buildAnyRecord(record: *const TypeDesc, dst: [*]u8, fields: []const [*]const u8, ops: *RocOps) void {
    var initialized_size: u32 = 0;
    for (fields, 0..) |src, index| {
        const field = record.fieldBySemanticIndex(@intCast(index));
        writeComponent(field.desc, dst + field.offset, src, ops);
        initialized_size += field.desc.size;
    }
    // Keep operand and recursive-box allocation order. Dense records are
    // already complete; only layouts with unwritten bytes need a gap walk.
    std.debug.assert(initialized_size <= record.size);
    if (initialized_size == record.size) return;
    var end: u32 = 0;
    for (record.fields()) |field| {
        if (field.field_index >= fields.len) continue;
        if (end != field.offset) @memset(dst[end..field.offset], 0);
        end = field.offset + field.desc.size;
    }
    if (end != record.size) @memset(dst[end..record.size], 0);
}

/// Write to the component slot `to` describes, at `dst`, a value of its own
/// sharing the value in the component slot `from` describes, at `src`. A
/// record's descriptor stores a field in a recursion box where the record
/// is on a size cycle, so the two slots can disagree on boxing: the value
/// then leaves or enters a box, and a box written here is its own.
fn shareComponent(from: *const TypeDesc, src: [*]u8, to: *const TypeDesc, dst: [*]u8, ops: *RocOps) void {
    const from_boxed = from.kind == .recursive_box;
    const to_boxed = to.kind == .recursive_box;
    if (from_boxed == to_boxed) {
        walk.copyBytes(dst, src, to.size);
        walk.incref(to, dst, 1, ops);
    } else if (from_boxed) {
        walk.copyBytes(dst, componentAddr(from, src), to.size);
        walk.incref(to, dst, 1, ops);
    } else {
        writeComponent(to, dst, src, ops);
        walk.incref(to.child.?, componentAddr(to, dst), 1, ops);
    }
}

/// Build the record `desc` describes at `dst` from the record `base`
/// (described by `base_desc`) by the update plan `plan`
/// (`desc.update_value_flag`): each field the plan gives a value takes that
/// one of `values`, moved in, and every other field the base's field the
/// plan names, shared. `base` is released.
pub fn updateRecord(base_desc: *const TypeDesc, base: [*]u8, desc: *const TypeDesc, dst: [*]u8, plan: [*]const u32, values: []const [*]const u8, ops: *RocOps) void {
    const record = recordOf(desc, ops);
    const base_fields = recordOf(base_desc, ops).fields();
    var end: u32 = 0;
    for (record.fields(), 0..) |*field, slot| {
        if (field.is_padding != 0) continue;
        if (end != field.offset) @memset(dst[end..field.offset], 0);
        end = field.offset + field.desc.size;
        const entry = plan[slot];
        if (entry & desc_mod.update_value_flag != 0) {
            const position = entry & ~desc_mod.update_value_flag;
            if (position >= values.len) invariant(ops, "an update plan names a value past the update's values");
            writeComponent(field.desc, dst + field.offset, values[position], ops);
            continue;
        }
        if (entry >= base_fields.len) invariant(ops, "an update plan names a field past its base's fields");
        shareComponent(base_fields[entry].desc, base + base_fields[entry].offset, field.desc, dst + field.offset, ops);
    }
    if (end != record.size) @memset(dst[end..record.size], 0);
    walk.decref(base_desc, base, ops);
}

/// Write the variant whose discriminant is `discriminant` of `desc`'s union
/// to `dst` from its payloads' bytes.
pub fn buildTag(desc: *const TypeDesc, discriminant: u32, dst: [*]u8, payloads: []const [*]const u8, ops: *RocOps) void {
    const union_desc = unionOf(desc, ops);
    if (discriminant >= union_desc.count) invariant(ops, "a tag's discriminant is past its union's variants");
    const variant = &union_desc.variants()[discriminant];
    if (payloads.len != variant.payload_count) invariant(ops, "a tag built with a different number of arguments than its descriptor has");
    if (!buildSmallTag(union_desc, variant, dst, payloads)) @call(.never_inline, buildAnyTag, .{ union_desc, variant, dst, payloads, ops });
}

/// `buildTag` for a variant with at most one payload, a small one outside a
/// recursion box that leaves few bytes unused, without a call.
/// Returns false, having written nothing, for any other tag.
inline fn buildSmallTag(union_desc: *const TypeDesc, variant: *const Variant, dst: [*]u8, payloads: []const [*]const u8) bool {
    if (payloads.len > 1) return false;
    if (payloads.len == 1 and variant.payload.kind == .recursive_box) return false;
    const payload_size = if (payloads.len == 1) variant.payload.size else 0;
    const unused = union_desc.size - payload_size;
    if (unused > max_small_clear or payload_size > max_small_copy) return false;
    if (payloads.len == 1) {
        copySmall(dst, payloads[0], payload_size);
    }
    clearSmall(dst + payload_size, unused);
    if (union_desc.discriminant_size == 1) {
        dst[union_desc.discriminant_offset] = @intCast(variant.discriminant);
    } else {
        @call(.never_inline, writeDiscriminant, .{ union_desc, dst, variant.discriminant });
    }
    return true;
}

fn buildAnyTag(union_desc: *const TypeDesc, variant: *const Variant, dst: [*]u8, payloads: []const [*]const u8, ops: *RocOps) void {
    if (payloads.len == 1) {
        // A single payload starts at zero and writeComponent initializes
        // its entire slot, including a recursive box's pointer. Preserve
        // zeroes in the unused payload space, alignment gaps, and tail.
        const payload = variant.payload;
        writeComponent(payload, dst, payloads[0], ops);
        @memset(dst[payload.size..union_desc.size], 0);
    } else {
        @memset(dst[0..union_desc.size], 0);
        for (payloads, 0..) |src, index| {
            writeComponent(payloadDesc(variant, @intCast(index)), dst + payloadOffset(variant, @intCast(index)), src, ops);
        }
    }
    writeDiscriminant(union_desc, dst, variant.discriminant);
}

/// Write a list of the given items, which `elem` describes, to `dst`.
pub fn buildList(elem: *const TypeDesc, dst: *RocList, elems: []const [*]const u8, ops: *RocOps) void {
    if (elems.len == 0 or elem.size == 0) {
        dst.* = zstList(elems.len);
        return;
    }
    const data = utils.allocateWithRefcount(utils.checkedByteCount(elems.len, elem.size, ops), elem.alignment, elem.flags.contains_refcounted, ops);
    for (elems, 0..) |src, index| {
        walk.copyBytes(data + index * elem.size, src, elem.size);
    }
    dst.* = .{ .bytes = data, .length = elems.len, .capacity_or_alloc_ptr = RocList.encodeCapacity(elems.len) };
}

/// Write a box holding the payload `desc` describes to `dst`.
pub fn buildBox(desc: *const TypeDesc, dst: *usize, payload: [*]const u8, ops: *RocOps) void {
    // A box of a function is the callable itself (design.md "Function Values"), which
    // the box takes over.
    if (desc.kind == .erased_callable and desc.child == null) {
        dst.* = @as(*align(1) const usize, @ptrCast(payload)).*;
        return;
    }
    if (desc.size == 0) {
        dst.* = 0;
        return;
    }
    const data = utils.allocateWithRefcount(desc.size, desc.alignment, desc.flags.contains_refcounted, ops);
    walk.copyBytes(data, payload, desc.size);
    dst.* = @intFromPtr(data);
}

/// A box at `dst` whose payload `desc` describes, zeroed.
pub fn allocSlot(desc: *const TypeDesc, dst: *usize, ops: *RocOps) void {
    if (desc.size == 0) {
        dst.* = 0;
        return;
    }
    const data = utils.allocateWithRefcount(desc.size, desc.alignment, desc.flags.contains_refcounted, ops);
    @memset(data[0..desc.size], 0);
    dst.* = @intFromPtr(data);
}

/// Move the value at `value` into the zeroed payload of the box `slot`
/// holds, and write that box to `dst`.
pub fn storeSlot(desc: *const TypeDesc, slot: *const usize, value: [*]const u8, dst: *usize) void {
    if (desc.size != 0) {
        const data: [*]u8 = @ptrFromInt(slot.*);
        walk.copyBytes(data, value, desc.size);
    }
    dst.* = slot.*;
}

// Representation adaptation.

/// One value of an adaptation: the source bytes rebuilt at `dst` by `plan`.
const AdaptWork = struct { plan: *const AdaptPlan, src: [*]const u8, dst: [*]u8 };

/// Rebuild the value `src` (borrowed) at `dst` as an owned value by the
/// coercion plan `plan` (`desc.AdaptPlan`), which the compiler built for the
/// pair of descriptors the coercion converts between: record fields move by
/// offset, variants re-tag by discriminant, and presence slots wrap or
/// unwrap, a `#Missing` slot crashing where its destination requires the
/// field. Lists and boxes whose contents change storage are rebuilt, and a
/// value moves out of or into a recursion box where only one side stores it
/// in one; everything else is copied and retained.
pub fn adapt(plan: *const AdaptPlan, dst: [*]u8, src: [*]const u8, ops: *RocOps) void {
    var stack: walk.Stack(AdaptWork, 16) = undefined;
    stack.init();
    defer stack.deinit(ops);
    stack.push(.{ .plan = plan, .src = src, .dst = dst }, ops);
    while (stack.pop()) |work| {
        const node = work.plan;
        switch (node.kind) {
            .copy => {
                const t = node.to.?;
                walk.copyBytes(work.dst, work.src, t.size);
                walk.incref(t, work.dst, 1, ops);
            },
            .wrap => {
                const t = node.to.?;
                @memset(work.dst[0..t.size], 0);
                writeDiscriminant(t, work.dst, node.discriminant);
                stack.push(.{ .plan = node.child.?, .src = work.src, .dst = work.dst }, ops);
            },
            .unwrap => {
                if (node.from.?.readDiscriminant(work.src) != node.discriminant) ops.crash("an optional record field that is missing reached a position that requires it");
                stack.push(.{ .plan = node.child.?, .src = work.src, .dst = work.dst }, ops);
            },
            .missing => writeDiscriminant(node.to.?, work.dst, node.discriminant),
            .retag => {
                const t = node.to.?;
                const source = node.from.?.readDiscriminant(work.src);
                if (source >= node.count) invariant(ops, "a re-tagged value's discriminant is past its plan's variants");
                const target = node.variants()[source];
                const discriminant = target.discriminant.get() orelse invariant(ops, "a re-tagged variant is not in its destination's row");
                @memset(work.dst[0..t.size], 0);
                writeDiscriminant(t, work.dst, discriminant);
                if (target.plan) |payload| stack.push(.{ .plan = payload, .src = work.src, .dst = work.dst }, ops);
            },
            .record => {
                @memset(work.dst[0..node.to.?.size], 0);
                for (node.fields()) |field| {
                    stack.push(.{ .plan = field.plan, .src = work.src + field.from_offset, .dst = work.dst + field.to_offset }, ops);
                }
            },
            .list => {
                const source: *const RocList = @ptrCast(@alignCast(work.src));
                const target: *RocList = @ptrCast(@alignCast(work.dst));
                const from_elem = node.from.?.child.?;
                const to_elem = node.to.?.child.?;
                const len = source.len();
                if (len == 0 or to_elem.size == 0) {
                    target.* = zstList(len);
                    continue;
                }
                const data = utils.allocateWithRefcount(utils.checkedByteCount(len, to_elem.size, ops), to_elem.alignment, to_elem.flags.contains_refcounted, ops);
                target.* = .{ .bytes = data, .length = len, .capacity_or_alloc_ptr = RocList.encodeCapacity(len) };
                // A list of zero-sized elements has no bytes (`zstList`):
                // each element reads none, so any address stands for it.
                const elements: [*]u8 = source.bytes orelse elements: {
                    if (from_elem.size != 0) invariant(ops, "a list of sized elements has no bytes");
                    break :elements data;
                };
                for (0..len) |index| {
                    stack.push(.{ .plan = node.child.?, .src = elements + index * from_elem.size, .dst = data + index * to_elem.size }, ops);
                }
            },
            .box => {
                const payload_to = node.to.?.child.?;
                const target: *usize = @ptrCast(@alignCast(work.dst));
                if (payload_to.size == 0) {
                    target.* = 0;
                    continue;
                }
                // The source box holds an allocation. A box whose payload
                // stores nothing holds the word 0, but no conversion turns
                // such a payload into one that stores bytes: a box's payload
                // is outside every row conversion's reach (design.md "Sealed
                // Result Rows"), so its tag rows are the same on both sides,
                // and a record field's storage is fixed at an instantiation,
                // so a field gains its presence slot where the record is
                // built, before it is boxed.
                const word = @as(*const usize, @ptrCast(@alignCast(work.src))).* & ~utils.DATA_PTR_TAG_MASK;
                if (word == 0) invariant(ops, "a box whose payload stores nothing was adapted into a box whose payload stores bytes");
                const data = utils.allocateWithRefcount(payload_to.size, payload_to.alignment, payload_to.flags.contains_refcounted, ops);
                target.* = @intFromPtr(data);
                stack.push(.{ .plan = node.child.?, .src = @ptrFromInt(word), .dst = data }, ops);
            },
            .mismatch => invariant(ops, "adapted descriptors describe different kinds of value"),
            .unbox => stack.push(.{ .plan = node.child.?, .src = boxPayloadAddr(node.from.?.child.?, @ptrCast(@alignCast(work.src))), .dst = work.dst }, ops),
            .rebox => {
                const payload_to = node.to.?.child.?;
                const target: *usize = @ptrCast(@alignCast(work.dst));
                if (payload_to.size == 0) {
                    target.* = 0;
                    continue;
                }
                const data = utils.allocateWithRefcount(payload_to.size, payload_to.alignment, payload_to.flags.contains_refcounted, ops);
                target.* = @intFromPtr(data);
                stack.push(.{ .plan = node.child.?, .src = work.src, .dst = data }, ops);
            },
        }
    }
}

/// Bytes before a static callable's payload: alignment padding, then the
/// refcount word immediately before the payload.
pub const static_callable_header: usize = erased_callable.capture_alignment;

// List operations through an element descriptor.

/// The list operations compiled code performs with an element descriptor.
pub const ListOp = enum(u32) {
    capacity,
    slack_unique,
    owned_unique,
    get_unsafe,
    append_unsafe,
    concat,
    append_range_within,
    copy_range_within,
    append_range_within_unsafe,
    append_sublist,
    prepend,
    swap,
    map_can_reuse,
    item_size_at_most,
    map_cast_unsafe,
    map_extract_unsafe,
    map_write_unsafe,
    set_len_unsafe,
    sublist,
    sublist_borrowed,
    drop_at,
    replace_unsafe,
    set,
    set_in_place_unsafe,
    with_capacity,
    reserve,
    reserve_for_append,
    clear,
    release_excess_capacity,
    reverse,
};

/// One list operation's operands, which compiled code lays out in its frame.
pub const ListOpRequest = extern struct {
    op: ListOp,
    /// Bit 0: the first list operand is unique, bit 1: the second is.
    unique_args: u32,
    elem: *const TypeDesc,
    /// The result's bytes: a list, an element, a `U64`, or a `Bool`. For
    /// `replace_unsafe`, its list field.
    out: [*]u8,
    /// `replace_unsafe` only: its value field, when its result record has a
    /// static layout.
    out_value: ?[*]u8,
    /// For `replace_unsafe`, the descriptor of its result record when that
    /// record is dynamic; `out` is then the record's bytes. For
    /// `map_can_reuse`, the output list's element descriptor.
    ret_desc: ?*const TypeDesc,
    list: ?*const RocList,
    /// `concat`'s second list, `append_sublist`'s source.
    list2: ?*const RocList,
    /// The element operand's bytes.
    element: ?[*]u8,
    /// The integer operands, in the operation's operand order. Aligned to 8
    /// on every target, including those whose C ABI aligns `u64` to 4.
    n: [3]u64 align(8),
};

/// A list of `len` zero-sized items and no spare capacity.
fn zstList(len: usize) RocList {
    return RocList.zeroSized(len, len);
}

fn zstSublistLen(size: usize, start: u64, len: u64) usize {
    if (size == 0 or len == 0 or start >= @as(u64, @intCast(size))) return 0;
    return @intCast(@min(len, @as(u64, @intCast(size - @as(usize, @intCast(start))))));
}

const ElemFacts = struct {
    alignment: u32,
    width: usize,
    rc: bool,
    context: ?*anyopaque,
    inc: list.Inc,
    dec: list.Dec,

    fn of(elem: *const TypeDesc) ElemFacts {
        const rc = elem.flags.contains_refcounted;
        return .{
            .alignment = if (elem.size == 0) 1 else elem.alignment,
            .width = elem.size,
            .rc = rc,
            .context = if (rc) @ptrCast(@constCast(elem)) else null,
            .inc = if (rc) &walk.elemIncref else &list.rcNone,
            .dec = if (rc) &walk.elemDecref else &list.rcNone,
        };
    }
};

fn mode(unique_args: u32, bit: u5) UpdateMode {
    return if ((unique_args >> bit) & 1 != 0) .InPlace else .Immutable;
}

fn writeList(out: [*]u8, value: RocList) void {
    @as(*align(1) RocList, @ptrCast(out)).* = value;
}

fn writeU64(out: [*]u8, value: u64) void {
    std.mem.writeInt(u64, out[0..8], value, .little);
}

/// Run the list operation `req` names over items its descriptor describes.
pub fn listOp(req: *const ListOpRequest, ops: *RocOps) void {
    const e = ElemFacts.of(req.elem);
    const a: RocList = if (req.list) |l| l.* else RocList.empty();
    const m0 = mode(req.unique_args, 0);
    switch (req.op) {
        .capacity => writeU64(req.out, @intCast(a.getCapacity())),
        .slack_unique => writeU64(req.out, list.listSlackUnique(a, ops)),
        .owned_unique => writeU64(req.out, list.listOwnedUnique(a, ops)),
        .get_unsafe, .map_extract_unsafe => {
            if (e.width == 0 or a.bytes == null) return;
            const at = a.bytes.? + @as(usize, @intCast(req.n[0])) * e.width;
            walk.copyBytes(req.out, at, e.width);
        },
        .append_unsafe => writeList(req.out, if (e.width == 0)
            a.zeroSizedKeeping(RocList.checkedZeroSizedLen(@as(u64, a.len()) + 1, ops))
        else
            list.listAppendUnsafe(a, req.element, e.width, &walk.elemCopy)),
        .concat => {
            const b = req.list2.?.*;
            writeList(req.out, if (e.width == 0)
                a.zeroSizedKeeping(RocList.checkedZeroSizedLen(@as(u64, a.len()) + b.len(), ops))
            else
                list.listConcat(a, b, e.alignment, e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, mode(req.unique_args, 1), ops));
        },
        .append_range_within => {
            const count = req.n[1];
            writeList(req.out, if (e.width == 0)
                a.zeroSizedKeeping(RocList.checkedZeroSizedLen(@as(u64, a.len()) +| count, ops))
            else
                list.listAppendRangeWithin(a, req.n[0], count, e.alignment, e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, ops));
        },
        .copy_range_within => {
            const count = req.n[2];
            writeList(req.out, if (e.width == 0)
                a
            else
                list.listCopyRangeWithin(a, req.n[0], req.n[1], count, e.alignment, e.width, e.rc, e.context, e.inc, e.context, e.dec, ops));
        },
        .append_range_within_unsafe => {
            const count = req.n[1];
            writeList(req.out, if (e.width == 0)
                a.zeroSizedKeeping(RocList.checkedZeroSizedLen(@as(u64, a.len()) +| count, ops))
            else if (count == 0)
                a
            else
                list.listAppendRangeWithinUnsafe(a, req.n[0], count, e.width, e.rc, e.context, e.inc, ops));
        },
        .append_sublist => {
            const count = req.n[1];
            writeList(req.out, if (e.width == 0)
                a.zeroSizedKeeping(RocList.checkedZeroSizedLen(@as(u64, a.len()) +| count, ops))
            else
                list.listAppendSublist(a, req.list2.?.*, req.n[0], count, e.alignment, e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, ops));
        },
        .prepend => writeList(req.out, if (e.width == 0)
            a.zeroSizedKeeping(RocList.checkedZeroSizedLen(@as(u64, a.len()) + 1, ops))
        else
            list.listPrepend(a, e.alignment, req.element, e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, &walk.elemCopy, ops)),
        .swap => writeList(req.out, if (e.width == 0)
            a
        else
            list.listSwap(a, e.alignment, e.width, req.n[0], req.n[1], e.rc, e.context, e.inc, e.context, e.dec, m0, &walk.elemCopy, ops)),
        .map_can_reuse => req.out[0] = @intFromBool(req.elem.listItemsInterchangeable(req.ret_desc.?) and list.listMapCanReuse(a, ops)),
        .item_size_at_most => req.out[0] = @intFromBool(e.width <= req.n[0]),
        .map_cast_unsafe => writeList(req.out, a),
        .map_write_unsafe => {
            if (e.width != 0) {
                const at = a.bytes.? + @as(usize, @intCast(req.n[0])) * e.width;
                walk.copyBytes(at, req.element.?, e.width);
            }
            writeList(req.out, a);
        },
        .set_len_unsafe => {
            var out = a;
            out.length = @intCast(req.n[0]);
            writeList(req.out, out);
        },
        .clear => writeList(req.out, if (e.width == 0)
            a.zeroSizedKeeping(0)
        else
            list.listClear(a, e.alignment, e.width, e.rc, e.context, e.dec, m0, ops)),
        .sublist, .sublist_borrowed => {
            const start = req.n[0];
            const len = req.n[1];
            if (e.width == 0) {
                writeList(req.out, zstList(zstSublistLen(a.len(), start, len)));
            } else if (req.op == .sublist_borrowed) {
                writeList(req.out, list.listSublistBorrowed(a, e.width, start, len, e.rc, ops));
            } else {
                writeList(req.out, list.listSublist(a, e.alignment, e.width, e.rc, start, len, e.context, e.dec, m0, ops));
            }
        },
        .drop_at => {
            if (e.width == 0) {
                const size = a.len();
                writeList(req.out, a.zeroSizedKeeping(if (req.n[0] >= @as(u64, @intCast(size))) size else size -| 1));
            } else {
                writeList(req.out, list.listDropAt(a, e.alignment, e.width, e.rc, req.n[0], e.context, e.inc, e.context, e.dec, m0, ops));
            }
        },
        .replace_unsafe => {
            if (e.width == 0) {
                const list_out = if (req.ret_desc) |ret_desc| req.out + recordOf(ret_desc, ops).fieldBySemanticIndex(0).offset else req.out;
                writeList(list_out, a);
                return;
            }
            // The result is the record `{ list : List(a), value : a }`.
            var list_out = req.out;
            var value_out: [*]u8 = undefined;
            if (req.ret_desc) |ret_desc| {
                const record = recordOf(ret_desc, ops);
                if (record.count != 2) invariant(ops, "a list_replace_unsafe result descriptor is not a two-field record");
                value_out = req.out + record.fieldBySemanticIndex(1).offset;
                list_out = req.out + record.fieldBySemanticIndex(0).offset;
            } else {
                value_out = req.out_value.?;
            }
            writeList(list_out, if (m0 == .InPlace)
                list.listReplaceInPlace(a, req.n[0], req.element, e.width, value_out, &walk.elemCopy, ops)
            else
                list.listReplace(a, e.alignment, req.n[0], req.element, e.width, e.rc, e.context, e.inc, e.context, e.dec, value_out, &walk.elemCopy, ops));
        },
        .set, .set_in_place_unsafe => {
            if (e.width == 0) {
                writeList(req.out, a);
                return;
            }
            // `set` does not return the displaced element; `listSet` releases it.
            const set_mode: UpdateMode = if (req.op == .set_in_place_unsafe) .InPlace else m0;
            writeList(req.out, list.listSet(a, e.alignment, req.n[0], req.element, e.width, e.rc, e.context, e.inc, e.context, e.dec, set_mode, &walk.elemCopy, ops));
        },
        .with_capacity => writeList(req.out, if (e.width == 0)
            RocList.zeroSized(0, req.n[0])
        else
            list.listWithCapacity(req.n[0], e.alignment, e.width, e.rc, null, &list.rcNone, ops)),
        .reserve, .reserve_for_append => {
            if (e.width == 0) {
                writeList(req.out, a.zeroSizedReserving(req.n[0]));
                return;
            }
            const reserve = if (req.op == .reserve) &list.listReserve else &list.listReserveForAppend;
            writeList(req.out, reserve(a, e.alignment, req.n[0], e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, ops));
        },
        .release_excess_capacity => writeList(req.out, if (e.width == 0)
            zstList(a.len())
        else
            list.listReleaseExcessCapacity(a, e.alignment, e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, ops)),
        .reverse => writeList(req.out, if (e.width == 0)
            a
        else
            list.listReverse(a, e.alignment, e.width, e.rc, e.context, e.inc, e.context, e.dec, m0, &walk.elemCopy, ops)),
    }
}

test "list op requests and erased callable payloads at 32-bit" {
    // The dev backend lays these out at the target's pointer width; a 32-bit
    // target cannot build the backend yet, so pin the 32-bit layouts here.
    const request = desc_mod.externLayout(ListOpRequest, .u32);
    try std.testing.expectEqual(@as(u32, 0), request.of(.op));
    try std.testing.expectEqual(@as(u32, 4), request.of(.unique_args));
    try std.testing.expectEqual(@as(u32, 8), request.of(.elem));
    try std.testing.expectEqual(@as(u32, 12), request.of(.out));
    try std.testing.expectEqual(@as(u32, 32), request.of(.element));
    try std.testing.expectEqual(@as(u32, 40), request.of(.n));
    try std.testing.expectEqual(@as(u32, 64), request.size);

    const payload = desc_mod.externLayout(builtins.erased_callable.Payload, .u32);
    try std.testing.expectEqual(@as(u32, 4), payload.of(.on_drop));
    try std.testing.expectEqual(@as(u32, 8), payload.of(.on_copy));
    try std.testing.expectEqual(@as(u32, 12), payload.of(.capture_size));
    try std.testing.expectEqual(@as(u32, 16), payload.size);
    try std.testing.expectEqual(@as(u32, 16), std.mem.alignForward(u32, payload.size, builtins.erased_callable.capture_alignment));
    try std.testing.expectEqual(@as(u32, 16), builtins.erased_callable.captureOffset(4));
}
