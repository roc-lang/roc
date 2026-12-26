//! Descriptor-guided operations on values: copy, incref, decref, equality,
//! hashing, inspection, the shared capture drop, and the element callbacks
//! the builtin list functions take.
//!
//! Each walker reads a value at an address through its descriptor. Equality,
//! hashing, and inspection follow the shared value rules (`value_rules`), so a
//! value compared, hashed, or rendered here means what it means in
//! specialized code. They all keep their pending work on an explicit stack
//! allocated through `RocOps` rather than on the thread's call stack, except
//! that equality and hashing recurse for a value's outermost levels
//! (`structural.native_levels`). So that nesting through a `Dict` or `Set` is
//! bounded too, they compare, hash and render its entries themselves instead
//! of calling its methods (`desc.Collection`).

const std = @import("std");
const builtins = @import("builtins");
const value_rules = @import("value_rules");
const shape = @import("layout_shape");
const desc_mod = @import("desc.zig");

const RocOps = builtins.host_abi.RocOps;
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;
const RocDec = builtins.dec.RocDec;
const utils = builtins.utils;
const hash_mod = builtins.hash;
const erased_callable = builtins.erased_callable;
const structural = value_rules.structural;
const inspect_rules = value_rules.inspect;

const TypeDesc = desc_mod.TypeDesc;
const Name = desc_mod.Name;
const Names = desc_mod.Names;
const Field = desc_mod.Field;

/// A value of the type its descriptor describes, at an address.
pub const Value = struct {
    desc: *const TypeDesc,
    ptr: [*]u8,

    fn at(desc: *const TypeDesc, ptr: [*]u8) Value {
        return .{ .desc = desc, .ptr = ptr };
    }

    fn field(self: Value, f: *const Field) Value {
        return .{ .desc = f.desc, .ptr = self.ptr + f.offset };
    }

    fn word(self: Value) ?[*]u8 {
        return @as(*const ?[*]u8, @ptrCast(@alignCast(self.ptr))).*;
    }

    fn rocStr(self: Value) *RocStr {
        return @ptrCast(@alignCast(self.ptr));
    }

    fn rocList(self: Value) *const RocList {
        return @ptrCast(@alignCast(self.ptr));
    }

    /// A box's payload, read through the box pointer with any tag bits in its
    /// low bits cleared.
    fn boxPayload(self: Value) Value {
        const payload = self.desc.child.?;
        const raw: usize = @intFromPtr(self.word());
        const data = raw & ~utils.DATA_PTR_TAG_MASK;
        return .{ .desc = payload, .ptr = if (data == 0) zeroSizedPtr() else @ptrFromInt(data) };
    }

    /// The record a `Dict` or `Set` holds, whose fields are `desc.DictField`s.
    fn dictRecord(self: Value) Value {
        const dict: Value = switch (self.desc.flags.collection) {
            .none => unreachable, // only an unordered collection has entries
            .dict => self,
            .set => .at(self.desc.child.?, self.ptr),
        };
        return .at(dict.desc.child.?.variants()[0].payload, dict.ptr);
    }

    fn dictField(self: Value, which: desc_mod.DictField) Value {
        return self.field(self.desc.fieldBySemanticIndex(@backingInt(which)));
    }

    /// The entries of a `Dict` or `Set`: a list of key and value pairs.
    fn entries(self: Value) WalkedEntries {
        const list = self.dictRecord().dictField(.entries);
        return .{ .list = list.rocList().*, .pair = list.desc.child.? };
    }

    /// The argument `index` of the variant `variant` of a tag union value.
    fn tagPayload(self: Value, variant: *const desc_mod.Variant, index: u32) Value {
        if (variant.payload_count == 1) return .at(variant.payload, self.ptr);
        return Value.at(variant.payload, self.ptr).field(variant.payload.fieldBySemanticIndex(index));
    }
};

/// The entries of one unordered collection.
const WalkedEntries = struct {
    list: RocList,
    /// The descriptor of a (key, value) tuple.
    pair: *const TypeDesc,

    fn at(self: WalkedEntries, index: u64) Value {
        return listItem(self.list, self.pair, index);
    }

    fn key(self: WalkedEntries, index: u64) Value {
        return self.at(index).field(self.pair.fieldBySemanticIndex(0));
    }

    fn value(self: WalkedEntries, index: u64) Value {
        return self.at(index).field(self.pair.fieldBySemanticIndex(1));
    }
};

var zero_sized_storage: u8 align(16) = 0;

/// An address for a value that occupies no bytes.
pub fn zeroSizedPtr() [*]u8 {
    return @ptrCast(&zero_sized_storage);
}

/// An explicit work stack that keeps `inline_count` items inline and grows
/// through `ops` past that, so walks never recurse.
pub fn Stack(comptime T: type, comptime inline_count: usize) type {
    return struct {
        inline_items: [inline_count]T,
        heap: ?[*]T,
        capacity: usize,
        len: usize,

        const Self = @This();

        /// Initialize a fresh stack in place. Entries are written by push
        /// before being read; initializing them here would copy unused storage.
        pub fn init(self: *Self) void {
            self.heap = null;
            self.capacity = inline_count;
            self.len = 0;
        }

        fn items(self: *Self) [*]T {
            return self.heap orelse &self.inline_items;
        }

        pub fn push(self: *Self, item: T, ops: *RocOps) void {
            if (self.len == self.capacity) self.grow(ops);
            self.items()[self.len] = item;
            self.len += 1;
        }

        pub fn pop(self: *Self) ?T {
            if (self.len == 0) return null;
            self.len -= 1;
            return self.items()[self.len];
        }

        /// The item `pop` would return, in place until the next push.
        pub fn last(self: *Self) ?*T {
            if (self.len == 0) return null;
            return &self.items()[self.len - 1];
        }

        /// Remove the last item.
        pub fn drop(self: *Self) void {
            self.len -= 1;
        }

        /// Reverse the items pushed since the stack held `start` items, so
        /// items pushed in rendering order pop in rendering order.
        fn reverseFrom(self: *Self, start: usize) void {
            std.mem.reverse(T, self.items()[start..self.len]);
        }

        fn grow(self: *Self, ops: *RocOps) void {
            // The capacity stays within `utils.maxCollectionLen`, so doubling it
            // cannot overflow before the check.
            const new_capacity = self.capacity * 2;
            const new_bytes = utils.checkedByteCount(new_capacity, @sizeOf(T), ops);
            if (self.heap) |heap| {
                self.heap = @ptrCast(@alignCast(ops.realloc(@ptrCast(heap), new_bytes, @alignOf(T))));
            } else {
                const heap: [*]T = @ptrCast(@alignCast(ops.allocRaw(new_bytes, @alignOf(T))));
                @memcpy(heap[0..self.len], self.inline_items[0..self.len]);
                self.heap = heap;
            }
            self.capacity = new_capacity;
        }

        pub fn deinit(self: *Self, ops: *RocOps) void {
            if (self.heap) |heap| ops.dealloc(@ptrCast(heap), @alignOf(T));
        }
    };
}

// Copy.

/// Copy the `desc.size` bytes of a value described by `desc` from `src` to
/// `dst`. The two may overlap. Reference counts are untouched.
pub fn copy(desc: *const TypeDesc, dst: [*]u8, src: [*]const u8) void {
    copyBytes(dst, src, desc.size);
}

/// Copy `size` bytes from `src` to `dst`, which may overlap. A 1-, 2-, 4-,
/// 8-, 16-, or 24-byte value is loaded whole and then stored; other sizes
/// move through `@memmove`.
pub inline fn copyBytes(dst: [*]u8, src: [*]const u8, size: usize) void {
    switch (size) {
        0 => {},
        1 => dst[0] = src[0],
        2 => copyScalar(u16, dst, src),
        4 => copyScalar(u32, dst, src),
        8 => copyScalar(u64, dst, src),
        16 => copyScalar(u128, dst, src),
        24 => copyScalar([3]u64, dst, src),
        else => @memmove(dst[0..size], src[0..size]),
    }
}

/// Load all of `src`'s `T` before storing it, so overlapping operands copy
/// as `@memmove` copies them.
inline fn copyScalar(comptime T: type, dst: [*]u8, src: [*]const u8) void {
    const value = @as(*align(1) const T, @ptrCast(src)).*;
    @as(*align(1) T, @ptrCast(dst)).* = value;
}

/// The builtin list operations' element copy (`list.CopyFallbackFn`) for
/// elements a descriptor describes: `copyBytes` over the element width.
pub fn elemCopy(dst: ?[*]u8, src: ?[*]u8, width: usize) callconv(.c) void {
    copyBytes(dst.?, src.?, width);
}

// Incref.

/// Add `count` to every refcounted allocation the value holds directly: a
/// `Str`'s, a `List`'s, a non-zero-sized box's, or a function's own
/// allocation, through any records, tuples, tag payloads, and nominals that
/// contain them. A list's elements and a box's payload are not visited; they
/// are owned by their container's one allocation.
pub fn incref(desc: *const TypeDesc, ptr: [*]u8, count: isize, ops: *RocOps) void {
    if (!desc.flags.contains_refcounted) return;
    var d = desc;
    while (true) {
        const value = Value.at(d, ptr);
        switch (d.kind) {
            .zst, .scalar, .bool => return,
            .str => return value.rocStr().incref(@intCast(count), ops),
            .list => return value.rocList().incref(count, d.child.?.flags.contains_refcounted, ops),
            .box, .recursive_box => {
                if (d.child.?.size != 0) utils.increfDataPtr(value.word(), count, .atomic, ops);
                return;
            },
            .erased_callable => return erased_callable.incref(value.word(), count, ops),
            .nominal => d = d.child.?,
            .record, .tuple, .tag_union => return increfComposite(d, ptr, count, ops),
        }
    }
}

/// Keep the traversal's work buffer out of the direct retain path's frame.
noinline fn increfComposite(desc: *const TypeDesc, ptr: [*]u8, count: isize, ops: *RocOps) void {
    var stack: Stack(Value, 32) = undefined;
    stack.init();
    defer stack.deinit(ops);
    stack.push(.at(desc, ptr), ops);
    while (stack.pop()) |pending| {
        var value = pending;
        // Follow the next child directly; only siblings need scheduling.
        while (true) {
            const d = value.desc;
            switch (d.kind) {
                .zst, .scalar, .bool => {},
                .str => value.rocStr().incref(@intCast(count), ops),
                .list => value.rocList().incref(count, d.child.?.flags.contains_refcounted, ops),
                .box, .recursive_box => if (d.child.?.size != 0) utils.increfDataPtr(value.word(), count, .atomic, ops),
                .erased_callable => erased_callable.incref(value.word(), count, ops),
                .record, .tuple => {
                    const fields = d.fields();
                    const slots = d.refcountedFieldSlots();
                    if (slots.len != 0) {
                        // Retain visits fields in reverse physical order.
                        for (slots[0 .. slots.len - 1]) |slot| stack.push(value.field(&fields[slot]), ops);
                        value = value.field(&fields[slots[slots.len - 1]]);
                        continue;
                    }
                },
                .tag_union => {
                    const variant = &d.variants()[d.readDiscriminant(value.ptr)];
                    if (variant.payload.flags.contains_refcounted) {
                        value = .at(variant.payload, value.ptr);
                        continue;
                    }
                },
                .nominal => {
                    value = .at(d.child.?, value.ptr);
                    continue;
                },
            }
            break;
        }
    }
}

// Decref.

const DecrefWork = union(enum) {
    value: Value,
    /// The items of a list whose last reference was released, from `next`
    /// on; each is released before the ones after it.
    list_items: struct { next: [*]u8, remaining: usize, desc: *const TypeDesc },
    /// Free a box whose last reference was released, after its payload.
    free_box: struct { alloc: ?[*]u8, alignment: u32 },
    /// Free a list whose last reference was released, after its elements.
    free_list: struct { list: RocList, alignment: u32 },
};

/// Release one reference to the value. An allocation whose count reaches zero
/// releases its contents first: a list's elements, a box's payload, or a
/// function's capture (through its `on_drop`).
pub fn decref(desc: *const TypeDesc, ptr: [*]u8, ops: *RocOps) void {
    // Releasing a function's capture re-enters here through its `on_drop`.
    builtins.stack_guard.check();
    if (!desc.flags.contains_refcounted) return;
    var d = desc;
    while (true) {
        const value = Value.at(d, ptr);
        switch (d.kind) {
            .zst, .scalar, .bool => return,
            .str => return value.rocStr().decref(ops),
            .list => {
                const elem = d.child.?;
                // Reference-containing elements must retain the traversal's
                // ordering: release the elements before freeing their storage.
                if (elem.flags.contains_refcounted) return decrefComposite(d, ptr, ops);
                const alignment: u32 = if (elem.size == 0) 1 else elem.alignment;
                return value.rocList().decref(alignment, elem.size, false, null, &builtins.list.rcNone, ops);
            },
            .box, .recursive_box => {
                const payload = d.child.?;
                if (payload.size == 0) return;
                if (payload.flags.contains_refcounted) return decrefComposite(d, ptr, ops);
                return utils.decrefDataPtr(value.word(), payload.alignment, false, .atomic, ops);
            },
            .erased_callable => return erased_callable.decref(value.word(), ops),
            .nominal => d = d.child.?,
            .record, .tuple, .tag_union => return decrefComposite(d, ptr, ops),
        }
    }
}

/// Keep the traversal's work buffer out of the direct release path's frame.
/// A released list holds one work item that steps through its items, so the
/// buffer grows with the value's nesting, not with its lists' lengths.
noinline fn decrefComposite(desc: *const TypeDesc, ptr: [*]u8, ops: *RocOps) void {
    var stack: Stack(DecrefWork, 32) = undefined;
    stack.init();
    defer stack.deinit(ops);
    stack.push(.{ .value = .at(desc, ptr) }, ops);
    while (stack.pop()) |work| {
        var value = switch (work) {
            .free_box => |box| {
                utils.freeDataPtrC(box.alloc, box.alignment, true, ops);
                continue;
            },
            .free_list => |list| {
                list.list.freeAllocation(list.alignment, true, ops);
                continue;
            },
            .list_items => |items| item: {
                if (items.remaining > 1) stack.push(.{ .list_items = .{
                    .next = items.next + items.desc.size,
                    .remaining = items.remaining - 1,
                    .desc = items.desc,
                } }, ops);
                break :item Value.at(items.desc, items.next);
            },
            .value => |pending| pending,
        };
        // Keep cleanup sentinels and siblings pending while following a child.
        while (true) {
            const d = value.desc;
            switch (d.kind) {
                .zst, .scalar, .bool => {},
                .str => value.rocStr().decref(ops),
                .list => {
                    const elem = d.child.?;
                    const list = value.rocList().*;
                    const alignment: u32 = if (elem.size == 0) 1 else elem.alignment;
                    if (list.releaseAllocation(.atomic, ops)) {
                        if (elem.flags.contains_refcounted) {
                            stack.push(.{ .free_list = .{ .list = list, .alignment = alignment } }, ops);
                            const count = list.getAllocationElementCount(true, ops);
                            if (count != 0) stack.push(.{ .list_items = .{
                                .next = list.getAllocationDataPtr(ops).?,
                                .remaining = count,
                                .desc = elem,
                            } }, ops);
                        } else {
                            list.freeAllocation(alignment, false, ops);
                        }
                    }
                },
                .box, .recursive_box => {
                    const payload = d.child.?;
                    if (payload.size == 0) break;
                    const alloc = value.word();
                    if (utils.releaseDataPtr(alloc, .atomic, ops)) {
                        if (payload.flags.contains_refcounted) {
                            stack.push(.{ .free_box = .{ .alloc = alloc, .alignment = payload.alignment } }, ops);
                            stack.push(.{ .value = value.boxPayload() }, ops);
                        } else {
                            utils.freeDataPtrC(alloc, payload.alignment, false, ops);
                        }
                    }
                },
                .erased_callable => erased_callable.decref(value.word(), ops),
                .record, .tuple => {
                    const fields = d.fields();
                    const slots = d.refcountedFieldSlots();
                    if (slots.len != 0) {
                        // Release visits fields in forward physical order.
                        var index = slots.len;
                        while (index > 1) {
                            index -= 1;
                            stack.push(.{ .value = value.field(&fields[slots[index]]) }, ops);
                        }
                        value = value.field(&fields[slots[0]]);
                        continue;
                    }
                },
                .tag_union => {
                    const variant = &d.variants()[d.readDiscriminant(value.ptr)];
                    if (variant.payload.flags.contains_refcounted) {
                        value = .at(variant.payload, value.ptr);
                        continue;
                    }
                },
                .nominal => {
                    value = .at(d.child.?, value.ptr);
                    continue;
                },
            }
            break;
        }
    }
}

/// The shared `on_drop` of an erased callable whose capture record is
/// dynamic. The record's first word is its own descriptor; releasing the
/// record through it releases every capture.
pub fn captureDrop(capture: ?[*]u8, ops: *RocOps) callconv(.c) void {
    const record = capture.?;
    const record_desc: *const TypeDesc = @ptrCast(@alignCast(@as(*const ?*const anyopaque, @ptrCast(@alignCast(record))).*.?));
    decref(record_desc, record, ops);
}

/// Retain the independently copied references of a dynamic capture record.
pub fn captureIncref(capture: ?[*]u8, count: isize, ops: *RocOps) void {
    const record = capture.?;
    const record_desc: *const TypeDesc = @ptrCast(@alignCast(@as(*const ?*const anyopaque, @ptrCast(@alignCast(record))).*.?));
    incref(record_desc, record, count, ops);
}

// Builtin list element callbacks. The context is the element descriptor; the
// builtins pass no `RocOps`, so these reach the host through
// `in_process_host.ops()`.

/// Increment one list item, described by the context descriptor.
pub fn elemIncref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    const elem_desc: *const TypeDesc = @ptrCast(@alignCast(context.?));
    incref(elem_desc, element orelse zeroSizedPtr(), 1, builtins.in_process_host.ops());
}

/// Release one list item, described by the context descriptor.
pub fn elemDecref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    const elem_desc: *const TypeDesc = @ptrCast(@alignCast(context.?));
    decref(elem_desc, element orelse zeroSizedPtr(), builtins.in_process_host.ops());
}

// Method overrides.

/// Bytes for a method call's packed argument record or an element held for a
/// moment, aligned for any Roc value and inline when small.
pub const ArgsBuffer = struct {
    inline_bytes: [256]u8 align(16) = undefined,
    heap: ?[*]u8 = null,

    pub fn get(self: *ArgsBuffer, size: usize, ops: *RocOps) [*]u8 {
        if (size <= self.inline_bytes.len) return &self.inline_bytes;
        const bytes: [*]u8 = @ptrCast(ops.allocRaw(size, 16));
        self.heap = bytes;
        return bytes;
    }

    pub fn deinit(self: *ArgsBuffer, ops: *RocOps) void {
        if (self.heap) |bytes| ops.dealloc(@ptrCast(bytes), 16);
    }
};

/// Call the erased callable `callable` with the packed arguments at `args`,
/// writing its result to `ret`.
fn callMethod(callable: [*]u8, ret: ?[*]u8, args: ?[*]const u8, ops: *RocOps) void {
    var out_desc: ?*const anyopaque = null;
    erased_callable.payloadPtr(callable).callable_fn_ptr(ops, ret, args, erased_callable.capturePtr(callable), null, &out_desc);
}

fn argShape(d: *const TypeDesc) shape.StructFieldShape {
    return .{ .size = d.size, .alignment = d.alignment, .sort_key = @fromBackingInt(@as(u3, @intCast(d.sort_key))) };
}

/// `is_eq` through an override. The callee owns its arguments, so each
/// operand is retained for it.
fn callIsEq(callable: [*]u8, lhs: Value, rhs: Value, ops: *RocOps) bool {
    var measure: shape.StructMeasure = .{};
    const lhs_offset = measure.place(argShape(lhs.desc));
    const rhs_offset = measure.place(argShape(rhs.desc));
    var buffer: ArgsBuffer = .{};
    defer buffer.deinit(ops);
    const args = buffer.get(measure.finish().size, ops);
    copy(lhs.desc, args + lhs_offset, lhs.ptr);
    copy(rhs.desc, args + rhs_offset, rhs.ptr);
    incref(lhs.desc, lhs.ptr, 1, ops);
    incref(rhs.desc, rhs.ptr, 1, ops);
    var result: u8 = 0;
    callMethod(callable, @ptrCast(&result), args, ops);
    return result == 1;
}

/// `to_hash` through an override, with the `Hasher` record `{ state: U64 }`.
fn callToHash(callable: [*]u8, value: Value, hasher: u64, ops: *RocOps) u64 {
    var measure: shape.StructMeasure = .{};
    const value_offset = measure.place(argShape(value.desc));
    const hasher_offset = measure.place(argShape(desc_mod.scalarDesc(.u64)));
    var buffer: ArgsBuffer = .{};
    defer buffer.deinit(ops);
    const args = buffer.get(measure.finish().size, ops);
    copy(value.desc, args + value_offset, value.ptr);
    std.mem.writeInt(u64, (args + hasher_offset)[0..8], hasher, .little);
    incref(value.desc, value.ptr, 1, ops);
    var result: u64 = 0;
    callMethod(callable, @ptrCast(&result), args, ops);
    return result;
}

/// `to_inspect` through an override.
fn callToInspect(callable: [*]u8, value: Value, ops: *RocOps) RocStr {
    var buffer: ArgsBuffer = .{};
    defer buffer.deinit(ops);
    const args = buffer.get(value.desc.size, ops);
    copy(value.desc, args, value.ptr);
    incref(value.desc, value.ptr, 1, ops);
    var result: RocStr = RocStr.empty();
    callMethod(callable, @ptrCast(&result), args, ops);
    return result;
}

/// The override `method` of a descriptor, if it has one.
fn override(d: *const TypeDesc, comptime method: std.meta.FieldEnum(desc_mod.Methods)) ?[*]u8 {
    const all = d.methods orelse return null;
    return @field(all, @tagName(method));
}

// Equality.

const EqCtx = struct {
    ops: *RocOps,

    pub const Operand = Value;
    pub const WalkError = error{};
    pub const Aggregate = structural.OperandPair(Value);
    pub const TagUnion = structural.OperandPair(Value);
    pub const List = struct { lhs: RocList, rhs: RocList, elem: *const TypeDesc };
    pub const Entries = struct { lhs: [*]u8, rhs: [*]u8, desc: *const TypeDesc };
    pub const Lookup = KeySearch;

    const Eval = structural.EqEval(EqCtx);
    pub const Pending = PendingFrames(Eval.Frame);
    const Pair = structural.OperandPair(Value);

    pub inline fn checkStack(_: EqCtx) void {
        builtins.stack_guard.check();
    }

    /// Inline, so that comparing a run of simple values stays in one loop.
    pub inline fn eqLeaf(self: EqCtx, lhs: Value, rhs: Value) ?bool {
        return switch (lhs.desc.kind) {
            .zst => true,
            .scalar => scalarsEqual(lhs.desc.scalar, lhs.ptr, rhs.ptr, self.ops),
            .str => lhs.rocStr().eql(rhs.rocStr().*),
            .bool => lhs.ptr[0] == rhs.ptr[0],
            .list, .box, .recursive_box, .record, .tuple, .tag_union, .erased_callable, .nominal => null,
        };
    }

    pub inline fn eqStep(self: EqCtx, lhs: Value, rhs: Value) WalkError!Eval.Step {
        const d = lhs.desc;
        return switch (d.kind) {
            .zst, .scalar, .str, .bool => .{ .done = self.eqLeaf(lhs, rhs).? },
            .list => .{ .list = .{ .lhs = lhs.rocList().*, .rhs = rhs.rocList().*, .elem = d.child.? } },
            .box, .recursive_box => if (d.child.?.size == 0)
                .always_equal
            else
                .{ .retarget = .{ .lhs = lhs.boxPayload(), .rhs = rhs.boxPayload() } },
            .record, .tuple => .{ .components = .{ .lhs = lhs, .rhs = rhs } },
            .tag_union => .{ .tag_union = .{ .lhs = lhs, .rhs = rhs } },
            .erased_callable => invariant(self.ops, "a function value reached descriptor-guided equality"),
            .nominal => if (d.flags.collection != .none)
                .{ .entries = .{ .lhs = lhs.ptr, .rhs = rhs.ptr, .desc = d } }
            else if (override(d, .is_eq)) |is_eq|
                .{ .done = callIsEq(is_eq, lhs, rhs, self.ops) }
            else
                .{ .retarget = .{ .lhs = .at(d.child.?, lhs.ptr), .rhs = .at(d.child.?, rhs.ptr) } },
        };
    }

    /// Not inlined, so that the native levels above keep `pending` out of
    /// their frames.
    pub noinline fn eqPending(self: EqCtx, lhs: Value, rhs: Value) WalkError!bool {
        var pending: Pending = undefined;
        pending.init(self.ops);
        defer pending.deinit();
        return Eval.eqPending(self, &pending, lhs, rhs);
    }

    pub fn componentCount(_: EqCtx, aggregate: Aggregate) u32 {
        return aggregate.lhs.desc.count;
    }

    pub fn componentOperands(_: EqCtx, aggregate: Aggregate, index: u32) WalkError!?Pair {
        const f = aggregate.lhs.desc.fieldBySemanticIndex(index);
        if (f.is_padding != 0) return null;
        return .{ .lhs = aggregate.lhs.field(f), .rhs = aggregate.rhs.field(f) };
    }

    pub fn variants(_: EqCtx, tag_union: TagUnion) WalkError!structural.VariantPair(Value) {
        const d = tag_union.lhs.desc;
        const lhs = d.readDiscriminant(tag_union.lhs.ptr);
        if (lhs != d.readDiscriminant(tag_union.rhs.ptr)) return .different;
        return .{ .same = lhs };
    }

    pub fn payloadCount(_: EqCtx, tag_union: TagUnion, discriminant: u32) u32 {
        return tag_union.lhs.desc.variants()[discriminant].payload_count;
    }

    pub fn payloadOperands(_: EqCtx, tag_union: TagUnion, discriminant: u32, index: u32) WalkError!Pair {
        const variant = &tag_union.lhs.desc.variants()[discriminant];
        return .{ .lhs = tag_union.lhs.tagPayload(variant, index), .rhs = tag_union.rhs.tagPayload(variant, index) };
    }

    pub fn listLens(_: EqCtx, list: List) [2]u64 {
        return .{ list.lhs.len(), list.rhs.len() };
    }

    pub fn itemOperands(_: EqCtx, list: List, index: u64) WalkError!Pair {
        return .{ .lhs = listItem(list.lhs, list.elem, index), .rhs = listItem(list.rhs, list.elem, index) };
    }

    fn sidesOf(both: Entries) [2]WalkedEntries {
        return .{ Value.at(both.desc, both.lhs).entries(), Value.at(both.desc, both.rhs).entries() };
    }

    pub fn entryCounts(_: EqCtx, both: Entries) [2]u64 {
        const lhs, const rhs = sidesOf(both);
        return .{ lhs.list.len(), rhs.list.len() };
    }

    pub fn keyOperands(_: EqCtx, both: Entries, lhs_index: u64, rhs_index: u64) Pair {
        const lhs, const rhs = sidesOf(both);
        return .{ .lhs = rhs.key(rhs_index), .rhs = lhs.key(lhs_index) };
    }

    pub fn valueOperands(_: EqCtx, both: Entries, lhs_index: u64, rhs_index: u64) Pair {
        const lhs, const rhs = sidesOf(both);
        return .{ .lhs = lhs.value(lhs_index), .rhs = rhs.value(rhs_index) };
    }

    pub fn startLookup(self: EqCtx, both: Entries, lhs_index: u64) KeySearch {
        const lhs: Value = .at(both.desc, both.lhs);
        const rhs: Value = .at(both.desc, both.rhs);
        return KeySearch.start(rhs.dictRecord(), lhs.entries().key(lhs_index), self.ops);
    }

    pub fn nextCandidate(_: EqCtx, both: Entries, search: *KeySearch) ?u32 {
        return search.next(Value.at(both.desc, both.rhs).dictRecord().dictField(.buckets));
    }
};

/// A search of a `Dict`'s buckets for a key, which reads the buckets Builtin's
/// `Dict.get` reads (`dict_find`), in its order.
const KeySearch = struct {
    /// The next bucket to read. A `Dict` has at most 2^32.
    bucket: u32,
    /// What that bucket holds if it is the key's.
    dist_and_fingerprint: u32,

    /// Builtin's `dict_dist_inc`: a bucket keeps the low bits of its key's hash
    /// below this one, and one more than its distance from the key's first
    /// bucket above.
    const dist_inc: u32 = 1 << 8;
    /// Builtin's `dict_runtime_seed_bit`: set in the shifts of a `Dict` whose
    /// keys are hashed with the runtime's seed, and clear in one whose keys are
    /// hashed with zero.
    const runtime_seed_bit: u8 = 1 << 7;

    fn start(record: Value, key: Value, ops: *RocOps) KeySearch {
        const shifts = record.dictField(.shifts).ptr[0];
        const seed = if (shifts & runtime_seed_bit != 0) utils.dictPseudoSeed() else 0;
        const hashed = hash_mod.hasher_finish(hash(key.desc, seed, key.ptr, ops));
        return .{
            .bucket = @intCast(hashed >> @intCast(shifts & ~runtime_seed_bit)),
            .dist_and_fingerprint = (@as(u32, @truncate(hashed)) & (dist_inc - 1)) | dist_inc,
        };
    }

    fn next(self: *KeySearch, buckets: Value) ?u32 {
        const list = buckets.rocList().*;
        while (true) {
            const bucket = listItem(list, buckets.desc.child.?, self.bucket);
            const held = bucketField(bucket, .dist_and_fingerprint);
            // The key would have displaced a bucket nearer its first choice.
            if (self.dist_and_fingerprint > held) return null;
            const found = self.dist_and_fingerprint == held;
            self.bucket = if (@as(usize, self.bucket) + 1 == list.len()) 0 else self.bucket + 1;
            self.dist_and_fingerprint += dist_inc;
            if (found) return bucketField(bucket, .entry_index);
        }
    }

    fn bucketField(bucket: Value, which: desc_mod.DictBucketField) u32 {
        return readScalar(u32, bucket.field(bucket.desc.fieldBySemanticIndex(@backingInt(which))).ptr);
    }
};

/// The values a comparison or hash has not finished.
fn PendingFrames(comptime Frame: type) type {
    return struct {
        stack: Stack(Frame, 16),
        ops: *RocOps,

        const Self = @This();

        fn init(self: *Self, ops: *RocOps) void {
            self.stack.init();
            self.ops = ops;
        }

        pub fn push(self: *Self, frame: Frame) void {
            self.stack.push(frame, self.ops);
        }

        pub fn last(self: *Self) ?*Frame {
            return self.stack.last();
        }

        pub fn drop(self: *Self) void {
            self.stack.drop();
        }

        fn deinit(self: *Self) void {
            self.stack.deinit(self.ops);
        }
    };
}

fn listItem(list: RocList, elem: *const TypeDesc, index: u64) Value {
    if (elem.size == 0) return .at(elem, zeroSizedPtr());
    return .at(elem, list.bytes.? + @as(usize, @intCast(index)) * elem.size);
}

fn readScalar(comptime T: type, ptr: [*]const u8) T {
    return @as(*align(1) const T, @ptrCast(ptr)).*;
}

fn scalarsEqual(scalar: desc_mod.Scalar, lhs: [*]const u8, rhs: [*]const u8, ops: *RocOps) bool {
    return switch (scalar) {
        .u8, .i8 => lhs[0] == rhs[0],
        .u16, .i16 => readScalar(u16, lhs) == readScalar(u16, rhs),
        .u32, .i32 => readScalar(u32, lhs) == readScalar(u32, rhs),
        .u64, .i64 => readScalar(u64, lhs) == readScalar(u64, rhs),
        .u128, .i128, .dec => readScalar(u128, lhs) == readScalar(u128, rhs),
        .f32 => readScalar(f32, lhs) == readScalar(f32, rhs),
        .f64 => readScalar(f64, lhs) == readScalar(f64, rhs),
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => readScalar(u128, lhs) == readScalar(u128, rhs),
        .opaque_ptr => invariant(ops, "an opaque pointer reached descriptor-guided equality"),
    };
}

/// Structural equality of two values of the type `desc` describes, honoring
/// nominal `is_eq` overrides.
pub fn eq(desc: *const TypeDesc, lhs: [*]u8, rhs: [*]u8, ops: *RocOps) bool {
    // A custom `is_eq` can compare its own components through here.
    builtins.stack_guard.check();
    const ctx: EqCtx = .{ .ops = ops };
    return EqCtx.Eval.eq(ctx, .at(desc, lhs), .at(desc, rhs)) catch |err| switch (err) {};
}

// Hashing.

const HashCtx = struct {
    ops: *RocOps,

    pub const Operand = Value;
    pub const Hasher = u64;
    pub const WalkError = error{};
    pub const Aggregate = Value;
    pub const TagUnion = Value;
    pub const List = struct { list: RocList, elem: *const TypeDesc };
    pub const Entries = WalkedEntries;

    const Eval = structural.HashEval(HashCtx);
    pub const Pending = PendingFrames(Eval.Frame);

    pub inline fn checkStack(_: HashCtx) void {
        builtins.stack_guard.check();
    }

    /// Inline, so that hashing a run of simple values stays in one loop.
    pub inline fn hashLeaf(self: HashCtx, value: Value, hasher: u64) ?u64 {
        const d = value.desc;
        return switch (d.kind) {
            .zst => hasher,
            .scalar => hashScalar(d.scalar, value.ptr, hasher, self.ops),
            .str => blk: {
                const bytes = value.rocStr().asSlice();
                break :blk hash_mod.hasher_write_bytes(hasher, @backingInt(hash_mod.HasherDomain.str), bytes.ptr, bytes.len);
            },
            .bool => hash_mod.hasher_write_u64(hasher, @backingInt(hash_mod.HasherDomain.bool), value.ptr[0], 1),
            .list, .box, .recursive_box, .record, .tuple, .tag_union, .erased_callable, .nominal => null,
        };
    }

    pub inline fn hashStep(self: HashCtx, value: Value, hasher: u64) WalkError!Eval.Step {
        const d = value.desc;
        return switch (d.kind) {
            .zst, .scalar, .str, .bool => .{ .done = self.hashLeaf(value, hasher).? },
            .list => .{ .list = .{ .list = value.rocList().*, .elem = d.child.? } },
            .box, .recursive_box => if (d.child.?.size == 0) .nothing else .{ .retarget = value.boxPayload() },
            .record, .tuple => .{ .components = value },
            .tag_union => .{ .tag_union = value },
            .erased_callable => invariant(self.ops, "a function value reached descriptor-guided hashing"),
            .nominal => if (d.flags.collection != .none)
                .{ .entries = value.entries() }
            else if (d.flags.is_try)
                tryStep(.at(d.child.?, value.ptr))
            else if (override(d, .to_hash)) |to_hash|
                .{ .done = callToHash(to_hash, value, hasher, self.ops) }
            else
                .{ .retarget = .at(d.child.?, value.ptr) },
        };
    }

    /// Not inlined, so that the native levels above keep `pending` out of
    /// their frames.
    pub noinline fn hashPending(self: HashCtx, value: Value, hasher: u64) WalkError!u64 {
        var pending: Pending = undefined;
        pending.init(self.ops);
        defer pending.deinit();
        return Eval.hashPending(self, &pending, value, hasher);
    }

    /// The step for the tag union of a `Try`, whose discriminants number `Err`
    /// 0 and `Ok` 1 and whose hash numbers them the other way round.
    fn tryStep(tag_union: Value) Eval.Step {
        const discriminant = tag_union.desc.readDiscriminant(tag_union.ptr);
        return .{ .variant = .{ .tag_union = tag_union, .discriminant = discriminant, .index = 1 - discriminant } };
    }

    pub fn componentCount(_: HashCtx, aggregate: Aggregate) u32 {
        return aggregate.desc.count;
    }

    pub fn componentOperand(_: HashCtx, aggregate: Aggregate, index: u32) WalkError!?Value {
        const f = aggregate.desc.fieldBySemanticIndex(index);
        if (f.is_padding != 0) return null;
        return aggregate.field(f);
    }

    pub fn variant(_: HashCtx, tag_union: TagUnion) WalkError!structural.HashVariant(Value) {
        const discriminant = tag_union.desc.readDiscriminant(tag_union.ptr);
        return .{ .variant = .{ .discriminant = discriminant, .row_index = discriminant } };
    }

    pub fn payloadCount(_: HashCtx, tag_union: TagUnion, discriminant: u32) u32 {
        return tag_union.desc.variants()[discriminant].payload_count;
    }

    pub fn payloadOperand(_: HashCtx, tag_union: TagUnion, discriminant: u32, index: u32) WalkError!Value {
        return tag_union.tagPayload(&tag_union.desc.variants()[discriminant], index);
    }

    pub fn writeU64(_: HashCtx, hasher: u64, value: u64) u64 {
        return hash_mod.hasher_write_u64(hasher, @backingInt(hash_mod.HasherDomain.u64), value, 8);
    }

    pub fn listLen(_: HashCtx, list: List) u64 {
        return list.list.len();
    }

    pub fn itemOperand(_: HashCtx, list: List, index: u64) WalkError!Value {
        return listItem(list.list, list.elem, index);
    }

    pub fn entryCount(_: HashCtx, entries: Entries) u64 {
        return entries.list.len();
    }

    pub fn entryOperand(_: HashCtx, entries: Entries, index: u64) Value {
        return entries.at(index);
    }

    pub fn finish(_: HashCtx, hasher: u64) u64 {
        return hash_mod.hasher_finish(hasher);
    }
};

fn hashScalar(scalar: desc_mod.Scalar, ptr: [*]const u8, hasher: u64, ops: *RocOps) u64 {
    const D = hash_mod.HasherDomain;
    const write = hash_mod.hasher_write_u64;
    return switch (scalar) {
        .u8 => write(hasher, @backingInt(D.u8), ptr[0], 1),
        .i8 => write(hasher, @backingInt(D.i8), ptr[0], 1),
        .u16 => write(hasher, @backingInt(D.u16), readScalar(u16, ptr), 2),
        .i16 => write(hasher, @backingInt(D.i16), readScalar(u16, ptr), 2),
        .u32 => write(hasher, @backingInt(D.u32), readScalar(u32, ptr), 4),
        .i32 => write(hasher, @backingInt(D.i32), readScalar(u32, ptr), 4),
        .u64 => write(hasher, @backingInt(D.u64), readScalar(u64, ptr), 8),
        .i64 => write(hasher, @backingInt(D.i64), readScalar(u64, ptr), 8),
        .f32 => hash_mod.hasher_write_f32_bits(hasher, readScalar(u32, ptr)),
        .f64 => hash_mod.hasher_write_f64_bits(hasher, readScalar(u64, ptr)),
        .u128 => hash128(hasher, D.u128, ptr),
        .i128 => hash128(hasher, D.i128, ptr),
        .dec => hash128(hasher, D.dec, ptr),
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => hash128(hasher, D.u128, ptr),
        .opaque_ptr => invariant(ops, "an opaque pointer reached descriptor-guided hashing"),
    };
}

fn hash128(hasher: u64, domain: hash_mod.HasherDomain, ptr: [*]const u8) u64 {
    const bits = readScalar(u128, ptr);
    return hash_mod.hasher_write_u128(hasher, @backingInt(domain), @truncate(bits), @truncate(bits >> 64));
}

/// Feed a value of the type `desc` describes into the `Hasher` state
/// `hasher`, honoring nominal `to_hash` overrides.
pub fn hash(desc: *const TypeDesc, hasher: u64, ptr: [*]u8, ops: *RocOps) u64 {
    // A custom `to_hash` can hash its own components through here.
    builtins.stack_guard.check();
    const ctx: HashCtx = .{ .ops = ops };
    return HashCtx.Eval.hash(ctx, .at(desc, ptr), hasher) catch |err| switch (err) {};
}

// Inspection.

const InspectWork = union(enum) {
    literal: []const u8,
    label: *const Name,
    child: Named,
    /// The items of a list from `index` on, then its closing bracket.
    list_items: struct { list: RocList, elem: *const TypeDesc, names: ?*const Names, index: u64 },
    /// The items of a set, each the key of an entry, from `index` on, then the
    /// closing bracket. `pair` describes an entry, whose names `names` holds.
    set_items: struct { list: RocList, pair: *const TypeDesc, names: ?*const Names, index: u64 },
};

/// A value inspection renders and the names block of its type, which holds
/// the labels and tag names its descriptor does not (`desc.Names`).
const Named = struct {
    value: Value,
    names: ?*const Names,

    fn at(desc: *const TypeDesc, ptr: [*]u8, names: ?*const Names) Named {
        return .{ .value = .at(desc, ptr), .names = names };
    }

    /// The names of component `index` (a field's memory slot, or a
    /// variant), whose type has names only where this one does.
    fn entryNames(self: Named, index: usize) ?*const Names {
        const names = self.names orelse return null;
        return names.entry(index).names;
    }

    /// The label of component `index`, which a record field or variant
    /// always has.
    fn label(self: Named, index: usize, ops: *RocOps) *const Name {
        const names = self.names orelse invariant(ops, "a labeled component's type has no names block");
        return names.entry(index).label orelse invariant(ops, "a names block lacks a field's or variant's label");
    }

    /// The names of a list element, box payload, or nominal backing.
    fn childNames(self: Named) ?*const Names {
        const names = self.names orelse return null;
        return names.child;
    }

    /// The names of a (key, value) entry of a `Dict` or `Set`.
    fn entriesNames(self: Named) ?*const Names {
        const dict: Named = if (self.value.desc.flags.collection == .set)
            .at(self.value.desc.child.?, self.value.ptr, self.childNames())
        else
            self;
        const variants: Named = .at(dict.value.desc.child.?, dict.value.ptr, dict.childNames());
        const record: Named = .at(variants.value.desc.variants()[0].payload, dict.value.ptr, variants.entryNames(0));
        const list = record.value.desc.fieldBySemanticIndex(@backingInt(desc_mod.DictField.entries));
        return Named.at(list.desc, record.value.ptr, record.entryNames(record.slotOf(list))).childNames();
    }

    /// The memory slot of `field` among its record's fields.
    fn slotOf(self: Named, field: *const Field) usize {
        return field - self.value.desc.fields().ptr;
    }
};

const InspectCtx = struct {
    ops: *RocOps,

    pub const Ty = Named;
    pub const Primitive = Named;
    pub const Record = Named;
    pub const Tuple = Named;
    pub const TagUnion = Named;
    pub const PresenceSlot = Named;
    pub const Override = Named;
    pub const Child = Named;
    pub const Label = *const Name;

    const Spec = inspect_rules.InspectSpec(InspectCtx);

    pub fn inspectShape(self: InspectCtx, named: Named) Spec.Shape {
        const value = named.value;
        const d = value.desc;
        return switch (d.kind) {
            .zst => .empty_record,
            .scalar => if (d.scalar.isVector())
                .{ .nominal = .{ .override = if (override(d, .to_inspect) != null) named else invariant(self.ops, "a SIMD vector descriptor has no to_inspect"), .backing = null } }
            else
                .{ .primitive = named },
            .str => .{ .primitive = named },
            .bool => .bool,
            .list => .{ .list = named },
            .box => .{ .box = if (d.child.?.size == 0) .at(d.child.?, zeroSizedPtr(), named.childNames()) else .{ .value = value.boxPayload(), .names = named.childNames() } },
            .record => .{ .record = named },
            .tuple => .{ .tuple = named },
            .tag_union => if (d.flags.presence_slot) .{ .presence_slot = named } else .{ .tag_union = named },
            .erased_callable => if (d.child) |child_desc| .{ .box = .at(child_desc, value.ptr, null) } else .function,
            .nominal => .{ .nominal = .{
                .override = if (override(d, .to_inspect) != null) named else null,
                .backing = if (d.flags.inspect_opaque) null else .at(d.child.?, value.ptr, named.childNames()),
            } },
            .recursive_box => .{ .transparent = .{ .value = value.boxPayload(), .names = named.childNames() } },
        };
    }

    pub fn recordSlotCount(_: InspectCtx, record: Named) u32 {
        return record.value.desc.count;
    }

    pub fn recordField(self: InspectCtx, record: Named, slot: u32) ?inspect_rules.RecordField(InspectCtx) {
        const f = record.value.desc.fieldBySemanticIndex(slot);
        if (f.is_padding != 0) return null;
        const memory = record.slotOf(f);
        return .{ .label = record.label(memory, self.ops), .child = .{ .value = record.value.field(f), .names = record.entryNames(memory) } };
    }

    pub fn tupleElemCount(_: InspectCtx, tuple: Named) u32 {
        return tuple.value.desc.count;
    }

    pub fn tupleElem(_: InspectCtx, tuple: Named, index: u32) Named {
        const f = tuple.value.desc.fieldBySemanticIndex(index);
        return .{ .value = tuple.value.field(f), .names = tuple.entryNames(tuple.slotOf(f)) };
    }

    pub fn variantCount(_: InspectCtx, tag_union: Named) u32 {
        return tag_union.value.desc.count;
    }

    pub fn variantName(self: InspectCtx, tag_union: Named, variant: u32) *const Name {
        return tag_union.label(variant, self.ops);
    }

    pub fn payloadCount(_: InspectCtx, tag_union: Named, variant: u32) u32 {
        return tag_union.value.desc.variants()[variant].payload_count;
    }

    pub fn payload(_: InspectCtx, tag_union: Named, variant: u32, index: u32) Named {
        const v = &tag_union.value.desc.variants()[variant];
        const payload_names = tag_union.entryNames(variant);
        if (v.payload_count == 1) return .{ .value = tag_union.value.tagPayload(v, index), .names = payload_names };
        // Several payloads are the tuple the variant's payload descriptor is.
        const tuple: Named = .{ .value = .at(v.payload, tag_union.value.ptr), .names = payload_names };
        const f = v.payload.fieldBySemanticIndex(index);
        return .{ .value = tuple.value.field(f), .names = tuple.entryNames(tuple.slotOf(f)) };
    }
};

/// Collects a rendering's parts onto the work stack in rendering order.
const PartsSink = struct {
    stack: *Stack(InspectWork, 32),
    ops: *RocOps,

    pub const PartsError = error{};

    pub fn literal(self: *PartsSink, text: []const u8) PartsError!void {
        self.stack.push(.{ .literal = text }, self.ops);
    }

    pub fn label(self: *PartsSink, name: *const Name) PartsError!void {
        self.stack.push(.{ .label = name }, self.ops);
    }

    pub fn child(self: *PartsSink, value: Named) PartsError!void {
        self.stack.push(.{ .child = value }, self.ops);
    }
};

/// The text being rendered, grown geometrically through the builtin string
/// operations.
const Output = struct {
    str: RocStr = RocStr.empty(),
    /// Whether `str` is storage the output built itself, so bytes can be
    /// written into it. A string taken whole from an override may be
    /// shared, static, or a slice of another string's bytes.
    built: bool = true,

    fn append(self: *Output, bytes: []const u8, ops: *RocOps) void {
        if (bytes.len == 0) return;
        const len = self.str.len();
        const capacity = self.str.getCapacity();
        if (len + bytes.len > capacity or !self.built) {
            self.str = builtins.str.reserve(self.str, @max(bytes.len, capacity), if (self.built) .InPlace else .Immutable, ops);
            self.built = true;
        }
        @memcpy(self.str.asU8ptrMut()[len .. len + bytes.len], bytes);
        self.str.setLen(len + bytes.len);
    }

    /// Append a string the output takes ownership of. Into an empty output
    /// the string itself becomes the text, so a value whose inspection is
    /// its override's result alone allocates only what the override does.
    fn appendOwned(self: *Output, owned: RocStr, ops: *RocOps) void {
        if (self.str.len() == 0) {
            self.str.decref(ops);
            self.str = owned;
            self.built = false;
            return;
        }
        self.append(owned.asSlice(), ops);
        owned.decref(ops);
    }
};

fn appendPrimitive(out: *Output, named: Named, ops: *RocOps) void {
    const value = named.value;
    const d = value.desc;
    if (d.kind == .str) return out.appendOwned(builtins.str.strEscapeAndQuote(value.rocStr().*, ops), ops);
    var buffer: [builtins.compiler_rt_128.float_string_capacity]u8 = undefined;
    const ptr = value.ptr;
    const text: []const u8 = switch (d.scalar) {
        .u8 => intText(u8, &buffer, ptr),
        .i8 => intText(i8, &buffer, ptr),
        .u16 => intText(u16, &buffer, ptr),
        .i16 => intText(i16, &buffer, ptr),
        .u32 => intText(u32, &buffer, ptr),
        .i32 => intText(i32, &buffer, ptr),
        .u64 => intText(u64, &buffer, ptr),
        .i64 => intText(i64, &buffer, ptr),
        .u128 => intText(u128, &buffer, ptr),
        .i128 => intText(i128, &buffer, ptr),
        .f32 => builtins.str.floatToStrBytes(&buffer, readScalar(u32, ptr), true),
        .f64 => builtins.str.floatToStrBytes(&buffer, readScalar(u64, ptr), false),
        .dec => (RocDec{ .num = readScalar(i128, ptr) }).format_to_buf(buffer[0..RocDec.max_str_length]),
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => invariant(ops, "a SIMD vector renders through its to_inspect"),
        .opaque_ptr => invariant(ops, "an opaque pointer reached descriptor-guided inspection"),
    };
    out.append(text, ops);
}

fn intText(comptime T: type, buffer: []u8, ptr: [*]const u8) []const u8 {
    return builtins.compiler_rt_128.int_to_str(T, buffer, readScalar(T, ptr));
}

/// What `Str.inspect` renders for a value of the type `desc` describes, whose
/// labels and tag names `names` holds (null for a type with neither),
/// honoring nominal `to_inspect` overrides.
pub fn inspect(desc: *const TypeDesc, names: ?*const Names, ptr: [*]u8, ops: *RocOps) RocStr {
    // A custom `to_inspect` can inspect its own components through here.
    builtins.stack_guard.check();
    const ctx: InspectCtx = .{ .ops = ops };
    const Spec = InspectCtx.Spec;
    var out: Output = .{};
    var stack: Stack(InspectWork, 32) = undefined;
    stack.init();
    defer stack.deinit(ops);
    var sink: PartsSink = .{ .stack = &stack, .ops = ops };
    stack.push(.{ .child = .at(desc, ptr, names) }, ops);
    while (stack.pop()) |work| switch (work) {
        .literal => |text| out.append(text, ops),
        .label => |name| out.append(name.text(), ops),
        .list_items => |items| {
            if (items.index == items.list.len()) {
                out.append(inspect_rules.text.list_close, ops);
                continue;
            }
            stack.push(.{ .list_items = .{ .list = items.list, .elem = items.elem, .names = items.names, .index = items.index + 1 } }, ops);
            stack.push(.{ .child = .{ .value = listItem(items.list, items.elem, items.index), .names = items.names } }, ops);
            const separator = Spec.listSeparator(items.index);
            if (separator.len != 0) stack.push(.{ .literal = separator }, ops);
        },
        .set_items => |items| {
            if (items.index == items.list.len()) {
                out.append(inspect_rules.text.list_close, ops);
                continue;
            }
            stack.push(.{ .set_items = .{ .list = items.list, .pair = items.pair, .names = items.names, .index = items.index + 1 } }, ops);
            const pair: Named = .{ .value = listItem(items.list, items.pair, items.index), .names = items.names };
            stack.push(.{ .child = InspectCtx.tupleElem(ctx, pair, 0) }, ops);
            const separator = Spec.listSeparator(items.index);
            if (separator.len != 0) stack.push(.{ .literal = separator }, ops);
        },
        .child => |named| if (named.value.desc.kind == .nominal and named.value.desc.flags.collection != .none) {
            // `Dict.from_list([...])` or `Set.from_list([...])`.
            const is_set = named.value.desc.flags.collection == .set;
            const entries = named.value.entries();
            const entry_names = named.entriesNames();
            out.append(if (is_set) inspect_rules.text.set_open else inspect_rules.text.dict_open, ops);
            out.append(inspect_rules.text.list_open, ops);
            stack.push(.{ .literal = if (is_set) inspect_rules.text.set_close else inspect_rules.text.dict_close }, ops);
            stack.push(if (is_set)
                .{ .set_items = .{ .list = entries.list, .pair = entries.pair, .names = entry_names, .index = 0 } }
            else
                .{ .list_items = .{ .list = entries.list, .elem = entries.pair, .names = entry_names, .index = 0 } }, ops);
        } else {
            const start = stack.len;
            const value = named.value;
            switch (Spec.action(ctx, named)) {
                .literal => |text| out.append(text, ops),
                .primitive => |primitive| appendPrimitive(&out, primitive, ops),
                .bool => out.append(Spec.boolText(value.ptr[0] == 1), ops),
                .record => |record| Spec.recordParts(ctx, record, &sink) catch |err| switch (err) {},
                .tuple => |tuple| Spec.tupleParts(ctx, tuple, &sink) catch |err| switch (err) {},
                .tag_union => |tag_union| Spec.variantParts(ctx, tag_union, tag_union.value.desc.readDiscriminant(tag_union.value.ptr), &sink) catch |err| switch (err) {},
                .uninhabited => ops.crash(inspect_rules.text.uninhabited_crash),
                // Missing is the slot's first variant, Present its second.
                .presence_slot => |slot| if (slot.value.desc.readDiscriminant(slot.value.ptr) == 1)
                    stack.push(.{ .child = .{ .value = slot.value.tagPayload(&slot.value.desc.variants()[1], 0), .names = slot.entryNames(1) } }, ops)
                else
                    out.append(inspect_rules.text.missing, ops),
                .list => |list_value| {
                    out.append(inspect_rules.text.list_open, ops);
                    stack.push(.{ .list_items = .{ .list = list_value.value.rocList().*, .elem = list_value.value.desc.child.?, .names = list_value.childNames(), .index = 0 } }, ops);
                },
                .box => |payload| {
                    sink.literal(inspect_rules.text.box_open) catch |err| switch (err) {};
                    sink.child(payload) catch |err| switch (err) {};
                    sink.literal(inspect_rules.text.box_close) catch |err| switch (err) {};
                },
                .override => |overridden| out.appendOwned(callToInspect(override(overridden.value.desc, .to_inspect).?, overridden.value, ops), ops),
                .backing => |backing| stack.push(.{ .child = backing }, ops),
                .transparent => |inner| stack.push(.{ .child = inner }, ops),
                .descriptor => invariant(ops, "a descriptor described a value as dynamic"),
            }
            stack.reverseFrom(start);
        },
    };
    return out.str;
}

/// A violated compiler invariant. Builds with runtime safety crash through
/// `ops` naming it; optimized builds treat the path as unreachable.
pub fn invariant(ops: *RocOps, comptime message: []const u8) noreturn {
    if (std.debug.runtime_safety) ops.crash("boxy runtime invariant violated: " ++ message);
    unreachable; // only builds without runtime safety reach this, where design.md makes a violated invariant undefined
}
