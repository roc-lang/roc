//! Runtime implementation of Roc's List type with reference counting and memory optimization.
//!
//! Lists use copy-on-write semantics to minimize allocations when shared across contexts.
//! Seamless slice optimization reduces memory overhead for substring operations.
const std = @import("std");

const builtin = @import("builtin");
const utils = @import("utils.zig");
const stack_guard = @import("stack_guard.zig");
const UpdateMode = utils.UpdateMode;
const TestEnv = utils.TestEnv;
const RocOps = @import("host_abi.zig").RocOps;
const RocStr = @import("str.zig").RocStr;

/// Pointer to the bytes of a list element or similar data
pub const Opaque = ?[*]u8;
/// Function copying data between 2 Opaques with a slot for the element's width
pub const CopyFallbackFn = *const fn (Opaque, Opaque, usize) callconv(.c) void;

/// Retains one list element through an opaque layout-specific context.
pub const Inc = *const fn (?*anyopaque, ?[*]u8) callconv(.c) void;
/// Releases one list element through an opaque layout-specific context.
pub const Dec = *const fn (?*anyopaque, ?[*]u8) callconv(.c) void;

/// The low bit tags whether a List is a seamless slice.
pub const SEAMLESS_SLICE_TAG: usize = 1;
/// Runtime representation of Roc's List type with reference counting and seamless slice optimization.
pub const RocList = extern struct {
    bytes: ?[*]u8,
    length: usize,
    // For normal lists, contains the capacity shifted left by one.
    // For seamless slices contains the pointer to the original allocation with the low bit set.
    // This pointer is to the first element of the original list.
    capacity_or_alloc_ptr: usize,

    /// Number of pointer-sized words in a RocList's in-memory layout. The layout
    /// is target-width parameterized: its byte size is `word_count` times the
    /// target pointer width. Sites that build a RocList for a target of a
    /// different width than the host multiply this by the target word size.
    pub const word_count = 3;

    /// Big-list capacities are stored shifted left by this many bits so the low
    /// bit stays free for the seamless-slice tag.
    pub const capacity_shift = 1;

    /// Byte offset of `field` in a RocList laid out for a target whose words
    /// are `target_word_size` bytes.
    pub fn targetFieldOffset(comptime field: std.meta.FieldEnum(RocList), target_word_size: u32) u32 {
        return utils.targetWordOffset(@offsetOf(RocList, @tagName(field)), target_word_size);
    }

    comptime {
        std.debug.assert(word_count * @sizeOf(usize) == @sizeOf(RocList));
        std.debug.assert(targetFieldOffset(.bytes, @sizeOf(usize)) == @offsetOf(RocList, "bytes"));
        std.debug.assert(targetFieldOffset(.length, @sizeOf(usize)) == @offsetOf(RocList, "length"));
        std.debug.assert(targetFieldOffset(.capacity_or_alloc_ptr, @sizeOf(usize)) == @offsetOf(RocList, "capacity_or_alloc_ptr"));
    }

    fn encodeCapacityGeneric(comptime T: type, capacity: T) T {
        return capacity << capacity_shift;
    }

    /// The largest capacity, and the largest length, a list of zero-sized
    /// items records. Such a list holds no allocation, so its capacity is a
    /// count alone, bounded only by what the capacity word encodes.
    pub const max_zero_sized_capacity: usize = utils.maxCollectionLen(0);

    comptime {
        std.debug.assert(max_zero_sized_capacity == std.math.maxInt(usize) >> capacity_shift);
    }

    pub inline fn encodeCapacity(capacity: usize) usize {
        return encodeCapacityGeneric(usize, capacity);
    }

    /// Encode a big-list capacity for a target whose pointer width may differ
    /// from the host's. Applies the same shift as the host-width
    /// `encodeCapacity`, but on a `u64` so it can hold any target word's value.
    pub fn encodeCapacityForWidth(capacity: u64) u64 {
        return encodeCapacityGeneric(u64, capacity);
    }

    /// Decode a big-list capacity word read from a target whose pointer
    /// width may differ from the host's.
    pub fn decodeCapacityForWidth(encoded_capacity: u64) u64 {
        return encoded_capacity >> capacity_shift;
    }

    pub inline fn decodeCapacity(encoded_capacity: usize) usize {
        return encoded_capacity >> capacity_shift;
    }

    pub inline fn encodeSliceAllocationPtr(alloc_ptr: [*]u8) usize {
        return @intFromPtr(alloc_ptr) | SEAMLESS_SLICE_TAG;
    }

    pub inline fn decodeSliceAllocationPtr(encoded_alloc_ptr: usize) usize {
        return encoded_alloc_ptr & ~SEAMLESS_SLICE_TAG;
    }

    /// Returns the number of elements in the list.
    pub inline fn len(self: RocList) usize {
        return self.length;
    }

    /// Returns the total capacity of the list.
    pub fn getCapacity(self: RocList) usize {
        const list_capacity = decodeCapacity(self.capacity_or_alloc_ptr);
        const slice_capacity = self.length;
        const slice_mask = self.seamlessSliceMask();
        const capacity = (list_capacity & ~slice_mask) | (slice_capacity & slice_mask);
        return capacity;
    }

    /// Returns true if this list is a seamless slice.
    pub fn isSeamlessSlice(self: RocList) bool {
        return (self.capacity_or_alloc_ptr & SEAMLESS_SLICE_TAG) == SEAMLESS_SLICE_TAG;
    }

    // This returns all ones if the list is a seamless slice.
    // Otherwise, it returns all zeros.
    // This is done without branching for optimization purposes.
    pub fn seamlessSliceMask(self: RocList) usize {
        return 0 -% (self.capacity_or_alloc_ptr & SEAMLESS_SLICE_TAG);
    }

    pub fn isEmpty(self: RocList) bool {
        return self.len() == 0;
    }

    pub fn empty() RocList {
        return RocList{ .bytes = null, .length = 0, .capacity_or_alloc_ptr = 0 };
    }

    /// A list of `length` zero-sized items whose capacity is `capacity`, or
    /// `length` when that is larger. Such a list holds no allocation, so its
    /// data pointer is null and its capacity is a count alone, bounded by
    /// `max_zero_sized_capacity`. Callers that grow a length check it with
    /// `checkedZeroSizedLen` first.
    pub fn zeroSized(length: usize, capacity: u64) RocList {
        std.debug.assert(length <= max_zero_sized_capacity);
        const bounded: usize = @intCast(@min(@max(capacity, length), max_zero_sized_capacity));
        return .{ .bytes = null, .length = length, .capacity_or_alloc_ptr = encodeCapacity(bounded) };
    }

    /// `length` as the length of a list of zero-sized items, crashing when it
    /// exceeds `max_zero_sized_capacity`, as any other collection too large
    /// for its capacity word does.
    pub fn checkedZeroSizedLen(length: u64, roc_ops: *RocOps) usize {
        if (length > max_zero_sized_capacity) utils.crashAllocationTooLarge(roc_ops);
        return @intCast(length);
    }

    /// The list of `length` zero-sized items an operation makes of this list
    /// in place, which keeps the capacity this list has.
    pub fn zeroSizedKeeping(self: RocList, length: usize) RocList {
        return zeroSized(length, self.getCapacity());
    }

    /// This list of zero-sized items with room for `spare` more, or the
    /// capacity it already has when that is larger.
    pub fn zeroSizedReserving(self: RocList, spare: u64) RocList {
        const wanted = @as(u64, @intCast(self.len())) +| spare;
        return zeroSized(self.len(), @max(wanted, self.getCapacity()));
    }

    pub fn fromSlice(
        comptime T: type,
        slice: []const T,
        elements_refcounted: bool,
        roc_ops: *RocOps,
    ) RocList {
        if (slice.len == 0) {
            return RocList.empty();
        }

        const list = list_allocate(@alignOf(T), slice.len, @sizeOf(T), elements_refcounted, roc_ops);
        const dest = list.bytes orelse unreachable; // list_allocate returns non-null bytes for the nonzero length checked above
        const src = @as([*]const u8, @ptrCast(slice.ptr));
        const num_bytes = slice.len * @sizeOf(T);

        @memcpy(dest[0..num_bytes], src[0..num_bytes]);

        return list;
    }

    // returns a pointer to the original allocation.
    // This pointer points to the first element of the allocation.
    // The pointer is to just after the refcount.
    // For big lists, it just returns their bytes pointer.
    // For seamless slices, it returns the pointer stored in capacity_or_alloc_ptr.
    pub fn getAllocationDataPtr(self: RocList, _: *RocOps) ?[*]u8 {
        const list_alloc_ptr = @intFromPtr(self.bytes);
        const slice_alloc_ptr = decodeSliceAllocationPtr(self.capacity_or_alloc_ptr);
        const slice_mask = self.seamlessSliceMask();
        const alloc_ptr = (list_alloc_ptr & ~slice_mask) | (slice_alloc_ptr & slice_mask);

        return @as(?[*]u8, @ptrFromInt(alloc_ptr));
    }

    // Returns the number of elements to decref when freeing this list's allocation.
    // For seamless slices with refcounted elements, this reads the original allocation size from the heap.
    // For non-refcounted elements or non-slices, just returns the list length.
    pub fn getAllocationElementCount(self: RocList, elements_refcounted: bool, roc_ops: *RocOps) usize {
        // Only read from heap (-2) for seamless slices with refcounted elements.
        // The count is only written by setAllocationElementCount when elements_refcounted=true.
        if (self.isSeamlessSlice() and elements_refcounted) {
            const alloc_ptr = self.getAllocationDataPtr(roc_ops) orelse unreachable; // a seamless slice encodes the non-null pointer of the allocation it was cut from
            // - 1 is refcount.
            // - 2 is size on heap.
            const ptr: [*]usize = utils.alignedPtrCast([*]usize, alloc_ptr, @src());
            return (ptr - 2)[0];
        } else {
            return self.length;
        }
    }

    // This needs to be called when creating seamless slices from unique list.
    // It will put the allocation size on the heap to enable the seamless slice to free the underlying allocation.
    fn setAllocationElementCount(self: RocList, elements_refcounted: bool, roc_ops: *RocOps) void {
        if (elements_refcounted and !self.isSeamlessSlice()) {
            if (self.getAllocationDataPtr(roc_ops)) |alloc_ptr| {
                // - 1 is refcount.
                // - 2 is size on heap.
                const ptr: [*]usize = utils.alignedPtrCast([*]usize, alloc_ptr, @src());
                (ptr - 2)[0] = self.length;
            }
        }
    }

    /// Increments the list's refcount using the given count-update atomicity.
    pub fn increfWithAtomicity(self: RocList, amount: isize, elements_refcounted: bool, atomicity: utils.RcAtomicity, roc_ops: *RocOps) void {
        // Seamless slices of refcounted lists need the original allocation's element
        // count recorded in the heap header. Once a non-slice list becomes shared,
        // that count must already be present because later slice teardown will read it
        // from the shared allocation.
        // This writes whole-allocation element count metadata before a normal
        // list becomes shared. Slices already point at an allocation whose
        // teardown metadata must have been established by the original owner.
        if (elements_refcounted and self.canReuseAllocation(.Immutable, roc_ops)) {
            if (self.getAllocationDataPtr(roc_ops)) |source| {
                // - 1 is refcount.
                // - 2 is size on heap.
                const ptr: [*]usize = utils.alignedPtrCast([*]usize, source, @src());
                (ptr - 2)[0] = self.length;
            }
        }
        utils.increfDataPtr(self.getAllocationDataPtr(roc_ops), amount, atomicity, roc_ops);
    }

    /// Increments the list's refcount with atomic count updates.
    pub fn incref(self: RocList, amount: isize, elements_refcounted: bool, roc_ops: *RocOps) void {
        self.increfWithAtomicity(amount, elements_refcounted, .atomic, roc_ops);
    }

    /// Walk every element in the list's backing allocation and apply `dec` to
    /// each. This is the single definition of the "a dying unique refcounted
    /// list decrefs its children first" traversal: the compiled `decref` path
    /// and the interpreter's list teardown both route through it, so they
    /// cannot disagree about which elements are visited. For seamless slices,
    /// `getAllocationElementCount` reads the heap-stored whole-allocation
    /// element count, so teardown visits elements outside the visible slice
    /// window too. Callers invoke this only for an allocation they own
    /// exclusively: one whose last reference `releaseAllocation` just
    /// released, or one they hold the only reference to.
    pub fn decrefElements(
        self: RocList,
        element_width: usize,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) void {
        if (self.getAllocationDataPtr(roc_ops)) |source| {
            const count = self.getAllocationElementCount(true, roc_ops);

            var i: usize = 0;
            while (i < count) : (i += 1) {
                const element = source + i * element_width;
                dec(dec_context, element);
            }
        }
    }

    /// Releases one reference to the backing allocation, using the given
    /// count-update atomicity, and reports whether it was the last one. When
    /// it was, the caller releases the elements and then calls
    /// `freeAllocation`. Uses the raw capacity, so a seamless slice releases
    /// its reference to the allocation it points into.
    pub fn releaseAllocation(self: RocList, atomicity: utils.RcAtomicity, roc_ops: *RocOps) bool {
        if (self.capacity_or_alloc_ptr == 0) return false;
        const data = self.getAllocationDataPtr(roc_ops) orelse return false;
        const words: [*]isize = utils.alignedPtrCast([*]isize, data, @src());
        return utils.releaseRcPtr(&(words - 1)[0], atomicity, roc_ops);
    }

    /// Frees the backing allocation after `releaseAllocation` reported that
    /// its last reference was released.
    pub fn freeAllocation(self: RocList, alignment: u32, elements_refcounted: bool, roc_ops: *RocOps) void {
        utils.freeDataPtrC(self.getAllocationDataPtr(roc_ops), alignment, elements_refcounted, roc_ops);
    }

    /// Drops a list whose elements hold more lists of its own teardown,
    /// without nesting a native frame per list (see `utils.DropQueue`).
    ///
    /// `child` identifies what `dropElement` does, for
    /// `DropQueue.Teardown`. `dropElement` releases what one element holds
    /// and passes the queue it is given to every queued teardown it reaches.
    pub fn dropQueued(
        self: RocList,
        alignment: u32,
        element_width: usize,
        child: usize,
        outer: ?*utils.DropQueue,
        mode: utils.DropMode,
        context: anytype,
        comptime dropElement: fn (@TypeOf(context), [*]u8, *utils.DropQueue) void,
        roc_ops: *RocOps,
    ) void {
        stack_guard.check();
        switch (mode) {
            .decref_atomic => if (!self.releaseAllocation(.atomic, roc_ops)) return,
            .decref_single_thread => if (!self.releaseAllocation(.single_thread, roc_ops)) return,
            .free => {},
        }
        const data = self.getAllocationDataPtr(roc_ops) orelse return;
        // A queued allocation is visited without the list value that named
        // it, so its header carries its element count, as it does for a
        // seamless slice.
        allocationElementCountPtr(data).* = self.getAllocationElementCount(true, roc_ops);
        const teardown: utils.DropQueue.Teardown = .{ .child = child, .element_width = element_width, .alignment = alignment, .kind = .list };
        if (utils.DropQueue.enclosing(outer, teardown)) |queue| return queue.push(data);

        var queue: utils.DropQueue = .{ .outer = outer, .head = null, .teardown = teardown };
        var dying = data;
        while (true) {
            const count = allocationElementCountPtr(dying).*;
            var i: usize = 0;
            while (i < count) : (i += 1) dropElement(context, dying + i * element_width, &queue);
            utils.freeDataPtrC(dying, alignment, true, roc_ops);
            dying = queue.pop() orelse break;
        }
    }

    /// The header word holding the element count of an allocation whose
    /// elements are refcounted.
    fn allocationElementCountPtr(data: [*]u8) *usize {
        const words: [*]usize = utils.alignedPtrCast([*]usize, data, @src());
        return &(words - 2)[0];
    }

    /// Always uses atomic count updates: this entry serves primitive-internal
    /// RC inside runtime-checked list ops, which serve both modes and make no
    /// thread-confinement claim. Single-thread statement teardown instead goes
    /// through `roc_builtins_list_decref_with_single_thread` (whose caller
    /// passes element callbacks matching the statement's atomicity) or the
    /// interpreter's `decrefListElements`.
    pub fn decref(
        self: RocList,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) void {
        if (!self.releaseAllocation(.atomic, roc_ops)) return;
        if (elements_refcounted) {
            self.decrefElements(element_width, dec_context, dec, roc_ops);
        }
        self.freeAllocation(alignment, elements_refcounted, roc_ops);
    }

    fn decrefAfterMovingSliceElements(
        self: RocList,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) void {
        std.debug.assert(self.isSeamlessSlice());
        std.debug.assert(self.isUnique(roc_ops));

        if (elements_refcounted) {
            const alloc_ptr = self.getAllocationDataPtr(roc_ops) orelse unreachable; // asserted seamless above, and a seamless slice encodes a non-null allocation pointer
            const slice_ptr = self.bytes orelse utils.builtinInvariant(roc_ops, "decrefAfterMovingSliceElements on a seamless slice with null bytes");
            std.debug.assert(element_width > 0);

            const moved_start_bytes = @intFromPtr(slice_ptr) - @intFromPtr(alloc_ptr);
            std.debug.assert(moved_start_bytes % element_width == 0);

            const moved_start = moved_start_bytes / element_width;
            const moved_end = moved_start + self.len();
            const count = self.getAllocationElementCount(true, roc_ops);
            std.debug.assert(moved_end <= count);

            var i: usize = 0;
            while (i < moved_start) : (i += 1) {
                dec(dec_context, alloc_ptr + i * element_width);
            }
            i = moved_end;
            while (i < count) : (i += 1) {
                dec(dec_context, alloc_ptr + i * element_width);
            }
        }

        utils.decref(
            self.getAllocationDataPtr(roc_ops),
            self.capacity_or_alloc_ptr,
            alignment,
            elements_refcounted,
            .atomic,
            roc_ops,
        );
    }

    /// Frees a unique allocation whose visible elements were moved into
    /// another list, which now owns their references. Only elements outside
    /// the visible window (those a seamless slice does not show) are released.
    fn freeAfterMovingElements(
        self: RocList,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) void {
        std.debug.assert(self.isUnique(roc_ops));
        if (self.isSeamlessSlice()) {
            self.decrefAfterMovingSliceElements(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        } else {
            utils.decref(
                self.getAllocationDataPtr(roc_ops),
                self.capacity_or_alloc_ptr,
                alignment,
                elements_refcounted,
                .atomic,
                roc_ops,
            );
        }
    }

    /// Consumes `self` after its visible elements were copied to `copies`,
    /// leaving each copy owning one reference. A unique allocation hands its
    /// element references to the copies; a shared one keeps them, so each copy
    /// is retained.
    fn releaseAfterCopyingElements(
        self: RocList,
        copies: [*]u8,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        inc_context: ?*anyopaque,
        inc: Inc,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) void {
        if (elements_refcounted) {
            if (self.isUnique(roc_ops)) {
                self.freeAfterMovingElements(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
                return;
            }
            var i: usize = 0;
            while (i < self.len()) : (i += 1) {
                inc(inc_context, copies + i * element_width);
            }
        }
        self.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
    }

    pub fn elements(self: RocList, comptime T: type) ?[*]T {
        if (self.bytes) |bytes| {
            return utils.alignedPtrCast([*]T, bytes, @src());
        }
        return null;
    }

    pub fn isUnique(self: RocList, roc_ops: *RocOps) bool {
        return utils.rcUnique(@bitCast(self.refcount(roc_ops)));
    }

    /// Returns true when this value is the only live reference to its allocation,
    /// either because the caller proved that statically (`.InPlace`) or because
    /// the runtime refcount is 1. This permits consuming the value and mutating
    /// elements inside its visible window, but it does not mean the allocation
    /// can be resized, freed with partial element teardown, or reused wholesale:
    /// a seamless slice may be exclusive while still pointing into a larger
    /// allocation. Empty lists are vacuously exclusive because they have no
    /// allocation and no other possible owner.
    pub inline fn isExclusive(self: RocList, update_mode: UpdateMode, roc_ops: *RocOps) bool {
        if (update_mode == .InPlace) {
            // `.InPlace` is the compiler's claim that nothing else holds this
            // allocation, and it is the one path where the count is never
            // consulted. A wrong claim writes through a shared allocation and
            // corrupts whatever else points at it, with nothing downstream able
            // to notice. Debug builds hold the claim against the runtime truth
            // so a mistaken proof fails a test instead of silently corrupting
            // memory.
            if (comptime builtin.mode == .debug) {
                if (!self.isUnique(roc_ops)) {
                    roc_ops.crash("List written in place while another reference to it was live");
                }
            }
            return true;
        }
        return self.isUnique(roc_ops);
    }

    /// Returns true when treating this value's allocation as exclusively owned
    /// by the visible list is safe. For seamless slices, refcount 1 means sole
    /// ownership of the whole backing allocation, not ownership of only the
    /// slice window, so slices must not take allocation-reuse paths. Empty lists
    /// return true vacuously; callers already guard on `bytes` before touching
    /// memory.
    pub inline fn canReuseAllocation(self: RocList, update_mode: UpdateMode, roc_ops: *RocOps) bool {
        return !self.isSeamlessSlice() and self.isExclusive(update_mode, roc_ops);
    }

    /// Returns true when this list's storage is immutable static data: a
    /// literal or a completed compile-time value. Its allocation carries the
    /// static refcount, so it is never unique, never written and never freed.
    pub fn isStaticData(self: RocList, roc_ops: *RocOps) bool {
        return utils.rcConstant(@bitCast(self.refcount(roc_ops)));
    }

    /// The capacity a fresh copy of this list's items starts with.
    ///
    /// Static data stands for a value the program would otherwise have built
    /// for itself, and its descriptor records the capacity that value has. The
    /// copy that first gives the program storage of its own is that value, so
    /// it keeps the recorded capacity: a list built by `List.with_capacity`
    /// at compile time still reserves once at runtime. A copy of a list some
    /// other reference holds is sized by the items it copies instead, since
    /// that list's spare capacity belongs to whoever still owns it.
    pub fn copyCapacity(self: RocList, roc_ops: *RocOps) usize {
        return if (self.isStaticData(roc_ops)) self.getCapacity() else self.length;
    }

    fn refcount(self: RocList, roc_ops: *RocOps) usize {
        // Reduced debug output - only print on potential issues
        if (self.getCapacity() == 0 and !self.isSeamlessSlice()) {
            // the zero-capacity is Clone, copying it will not leak memory
            return 1;
        }
        // A list of zero-sized items records a capacity and holds no
        // allocation, so no other reference can share one with it.
        if (self.bytes == null and !self.isSeamlessSlice()) return 1;

        if (self.getAllocationDataPtr(roc_ops)) |non_null_ptr| {
            const ptr: [*]isize = utils.alignedPtrCast([*]isize, non_null_ptr, @src());
            return @bitCast(utils.loadRefcountForUniqueness(&(ptr - 1)[0]));
        } else {
            unreachable; // a seamless slice always points into an allocation, and a list without a data pointer returned above
        }
    }

    pub fn makeUnique(
        self: RocList,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        inc_context: ?*anyopaque,
        inc: Inc,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) RocList {
        // `makeUnique` guarantees a refcount-1 value that is safe for in-window
        // element writes. It intentionally may return a seamless slice; callers
        // that need to resize or reuse the allocation must use
        // canReuseAllocation/reallocate instead.
        if (self.isUnique(roc_ops)) {
            return self;
        }
        // The copy stays out of line so that a caller which inlines this
        // check grows only by the check, and the uniqueness test plus the
        // in-place write of an op like `List.set` stay small enough for LLVM
        // to inline into the loops that perform them.
        return @call(.never_inline, cloneShared, .{ self, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops });
    }

    /// The copy `makeUnique` makes of a list another reference also holds.
    fn cloneShared(
        self: RocList,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        inc_context: ?*anyopaque,
        inc: Inc,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) RocList {
        const capacity = self.copyCapacity(roc_ops);
        if (capacity == 0) {
            // Empty is not necessarily unique on it's own.
            // The list could have capacity and be shared.
            self.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
            return RocList.empty();
        }

        // unfortunately, we have to clone
        const new_list = RocList.allocateWithCapacity(alignment, self.length, capacity, element_width, elements_refcounted, roc_ops);

        // A nonzero capacity means both lists point into an allocation.
        var old_bytes: [*]u8 = @as([*]u8, @ptrCast(self.bytes));
        var new_bytes: [*]u8 = @as([*]u8, @ptrCast(new_list.bytes));

        const number_of_bytes = self.len() * element_width;
        @memcpy(new_bytes[0..number_of_bytes], old_bytes[0..number_of_bytes]);

        // Increment refcount of all elements now in a new list.
        if (elements_refcounted) {
            var i: usize = 0;
            while (i < self.len()) : (i += 1) {
                inc(inc_context, new_bytes + i * element_width);
            }
        }

        self.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);

        return new_list;
    }

    /// `makeUnique` for an op that consumes this list under `update_mode`:
    /// the list itself when it is exclusive (which `.InPlace` asserts in
    /// debug builds), and a copy otherwise.
    pub fn makeUniqueFor(
        self: RocList,
        update_mode: UpdateMode,
        alignment: u32,
        element_width: usize,
        elements_refcounted: bool,
        inc_context: ?*anyopaque,
        inc: Inc,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) RocList {
        // `makeUnique` makes the runtime check itself.
        if (update_mode == .InPlace and self.isExclusive(.InPlace, roc_ops)) return self;
        return self.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
    }

    /// This list as the result of an op whose `RcEffect` claims
    /// `result_unique` (`base/LowLevel.zig`). ARC records that result as a
    /// birth and lets later writes to it skip their runtime uniqueness
    /// checks, so a result another reference also holds would be written in
    /// place under that reference. A path whose arguments ask for no change
    /// (equal indices, a zero count, too few elements to move) is no
    /// exception: it returns the list made unique, like every other path.
    /// Debug builds hold the claim against the runtime count; release
    /// builds carry no check.
    pub inline fn uniqueResult(self: RocList, roc_ops: *RocOps) RocList {
        if (comptime builtin.mode == .debug) {
            if (!self.isUnique(roc_ops)) {
                utils.builtinInvariant(roc_ops, "an op whose row claims result_unique returned a list another reference still holds");
            }
        }
        return self;
    }

    pub fn list_allocate(
        elem_alignment: u32,
        length: usize,
        element_width: usize,
        elements_refcounted: bool,
        roc_ops: *RocOps,
    ) RocList {
        if (length == 0) {
            return empty();
        }

        return RocList{
            .bytes = utils.allocateWithRefcount(
                utils.checkedByteCount(length, element_width, roc_ops),
                elem_alignment,
                elements_refcounted,
                roc_ops,
            ),
            .length = length,
            .capacity_or_alloc_ptr = encodeCapacity(length),
        };
    }

    /// A list of `length` items in a fresh allocation with room for
    /// `capacity`, which is at least `length`. The items are uninitialized.
    pub fn allocateWithCapacity(
        elem_alignment: u32,
        length: usize,
        capacity: usize,
        element_width: usize,
        elements_refcounted: bool,
        roc_ops: *RocOps,
    ) RocList {
        std.debug.assert(length <= capacity);
        var list = list_allocate(elem_alignment, capacity, element_width, elements_refcounted, roc_ops);
        list.length = length;
        return list;
    }

    /// A list whose allocation holds at least `new_length` items, with this
    /// list's items at its start and `new_length` as its length. An
    /// allocation this list cannot reuse is copied, and the copy keeps the
    /// capacity `copyCapacity` gives it when that exceeds `new_length`.
    /// A copy with neither items nor capacity is the empty list, which holds
    /// no allocation.
    pub fn reallocate(
        self: RocList,
        alignment: u32,
        new_length: usize,
        element_width: usize,
        elements_refcounted: bool,
        inc_context: ?*anyopaque,
        inc: Inc,
        dec_context: ?*anyopaque,
        dec: Dec,
        update_mode: UpdateMode,
        roc_ops: *RocOps,
    ) RocList {
        if (self.bytes) |source_ptr| {
            if (self.canReuseAllocation(update_mode, roc_ops)) {
                const capacity = decodeCapacity(self.capacity_or_alloc_ptr);
                if (capacity >= new_length) {
                    const result = RocList{ .bytes = self.bytes, .length = new_length, .capacity_or_alloc_ptr = self.capacity_or_alloc_ptr };
                    return result;
                } else {
                    const new_source = utils.unsafeReallocate(source_ptr, alignment, capacity, new_length, element_width, elements_refcounted, roc_ops);
                    const result = RocList{ .bytes = new_source, .length = new_length, .capacity_or_alloc_ptr = encodeCapacity(new_length) };
                    return result;
                }
            }
            var copy = self.reallocateFresh(alignment, @max(new_length, self.copyCapacity(roc_ops)), element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
            copy.length = new_length;
            return copy;
        }
        return RocList.list_allocate(alignment, new_length, element_width, elements_refcounted, roc_ops);
    }

    /// reallocate by explicitly making a new allocation and copying elements over
    fn reallocateFresh(
        self: RocList,
        alignment: u32,
        new_length: usize,
        element_width: usize,
        elements_refcounted: bool,
        inc_context: ?*anyopaque,
        inc: Inc,
        dec_context: ?*anyopaque,
        dec: Dec,
        roc_ops: *RocOps,
    ) RocList {
        const old_length = self.length;

        const result = RocList.list_allocate(alignment, new_length, element_width, elements_refcounted, roc_ops);
        // A unique seamless slice can move its visible elements into `result`
        // without inc/dec traffic for those elements. The old backing allocation
        // is then consumed by decrefAfterMovingSliceElements, which decrefs only
        // the out-of-window elements before freeing the raw allocation.
        const move_slice_elements = self.isSeamlessSlice() and self.isUnique(roc_ops);

        // A zero `new_length` gives the empty list, which holds no
        // allocation. A list that owns an allocation but no elements, such
        // as a shared `List.with_capacity` result, then has nothing to copy:
        // the copy is the empty list, and the input is released below.
        if (result.bytes) |dest_ptr| {
            if (self.bytes) |source_ptr| {
                @memcpy(dest_ptr[0..(old_length * element_width)], source_ptr[0..(old_length * element_width)]);

                if (elements_refcounted and !move_slice_elements) {
                    var i: usize = 0;
                    while (i < old_length) : (i += 1) {
                        inc(inc_context, dest_ptr + i * element_width);
                    }
                }
            }
        } else if (old_length != 0) {
            utils.builtinInvariant(roc_ops, "reallocateFresh asked for fewer elements than the list holds");
        }

        if (move_slice_elements) {
            self.decrefAfterMovingSliceElements(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        } else {
            self.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        }

        return result;
    }
};

/// Increment the reference count.
pub fn listIncref(list: RocList, amount: isize, elements_refcounted: bool, roc_ops: *RocOps) callconv(.c) void {
    list.incref(amount, elements_refcounted, roc_ops);
}

/// Decrement reference count and deallocate when no longer shared.
pub fn listDecref(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    dec_context: ?*anyopaque,
    dec: Dec,
    roc_ops: *RocOps,
) callconv(.c) void {
    list.decref(
        alignment,
        element_width,
        elements_refcounted,
        dec_context,
        dec,
        roc_ops,
    );
}

/// Create an empty list with pre-allocated capacity to avoid reallocation during growth.
pub fn listWithCapacity(
    capacity: u64,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    return listReserve(
        RocList.empty(),
        alignment,
        capacity,
        element_width,
        elements_refcounted,
        inc_context,
        inc,
        null,
        rcNone,
        .InPlace,
        roc_ops,
    );
}

/// Ensure the list has capacity for additional elements to prevent reallocation.
pub fn listReserve(
    list: RocList,
    alignment: u32,
    spare: u64,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const original_len = list.len();

    const cap = @as(u64, @intCast(list.getCapacity()));

    // A list's length never exceeds its capacity, so the slack subtraction
    // cannot wrap and the hot no-growth check needs no saturating add.
    std.debug.assert(original_len <= cap);
    if (list.isExclusive(update_mode, roc_ops) and spare <= cap - @as(u64, @intCast(original_len))) {
        // For seamless slices, getCapacity() is the visible window length. This
        // branch can therefore only fire for a slice when no growth was
        // requested, so returning the unchanged slice touches no allocation.
        std.debug.assert(!list.isSeamlessSlice() or spare == 0);
        return list.uniqueResult(roc_ops);
    } else {
        const desired_cap = @as(u64, @intCast(original_len)) +| spare;
        // Make sure on 32-bit targets we don't accidentally wrap when we cast our U64 desired capacity to U32.
        const reserve_size: u64 = @min(desired_cap, @as(u64, @intCast(std.math.maxInt(usize))));

        var output = list.reallocate(
            alignment,
            @as(usize, @intCast(reserve_size)),
            element_width,
            elements_refcounted,
            inc_context,
            inc,
            dec_context,
            dec,
            update_mode,
            roc_ops,
        );
        output.length = original_len;
        return output.uniqueResult(roc_ops);
    }
}

/// The capacity to give `list` so it holds `needed` elements while keeping a
/// run of growing operations on it amortized-linear. An allocation that
/// already fits is kept as-is; otherwise the result is at least one geometric
/// step. Only an allocation that grows in place carries its slack into future
/// operations, so that path steps from the capacity, and so does the copy of
/// static data, which keeps the capacity its descriptor records
/// (`RocList.copyCapacity`). Any other fresh copy steps from the length
/// instead: its capacity then tracks the elements it holds, rather than
/// compounding on every operation on a list that stays shared.
fn amortizedCapacity(list: RocList, needed: usize, element_width: usize, update_mode: UpdateMode, roc_ops: *RocOps) usize {
    const reuses_allocation = list.canReuseAllocation(update_mode, roc_ops);
    const capacity = list.getCapacity();
    if (reuses_allocation and needed <= capacity) return needed;
    const keeps_capacity = reuses_allocation or list.isStaticData(roc_ops);
    if (keeps_capacity and needed <= capacity) return capacity;
    const growth_base: usize = if (keeps_capacity) capacity else list.len();
    return @max(needed, utils.geometricGrowth(growth_base, element_width));
}

/// Ensure capacity for `spare` more elements ahead of an append. Unlike
/// `listReserve`—the explicit user reserve, which trusts the request and
/// sizes the allocation exactly—growth here takes at least the geometric
/// step, so a loop of appends stays amortized-linear instead of reallocating
/// on every call once the list runs tight.
pub fn listReserveForAppend(
    list: RocList,
    alignment: u32,
    spare: u64,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const original_len = list.len();
    const cap = @as(u64, @intCast(list.getCapacity()));

    std.debug.assert(original_len <= cap);
    if (list.isExclusive(update_mode, roc_ops) and spare <= cap - @as(u64, @intCast(original_len))) {
        std.debug.assert(!list.isSeamlessSlice() or spare == 0);
        return list.uniqueResult(roc_ops);
    }

    const needed = @as(u64, @intCast(original_len)) +| spare;
    const clamped: usize = @intCast(@min(needed, @as(u64, @intCast(std.math.maxInt(usize)))));

    var output = list.reallocate(
        alignment,
        amortizedCapacity(list, clamped, element_width, update_mode, roc_ops),
        element_width,
        elements_refcounted,
        inc_context,
        inc,
        dec_context,
        dec,
        update_mode,
        roc_ops,
    );
    output.length = original_len;
    return output.uniqueResult(roc_ops);
}

/// Append `count` elements copied from the list itself beginning at `start`.
/// The copy reads through its own freshly appended elements, so a range past
/// the original end repeats the elements from `start` onward. The caller has
/// already verified `start < list.len()` whenever `count > 0`.
pub fn listAppendRangeWithin(
    list: RocList,
    start_u64: u64,
    count_u64: u64,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const start: usize = @intCast(start_u64);
    const count: usize = @intCast(@min(count_u64, @as(u64, @intCast(std.math.maxInt(usize)))));

    // Appending nothing still hands the list back as the result, so it is
    // made unique like any other (`RocList.uniqueResult`).
    if (count == 0) {
        return list.makeUniqueFor(update_mode, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops).uniqueResult(roc_ops);
    }

    // Reserve scratch beyond the appended range so every copy below may run
    // in bursts of whole-word stores that overshoot the range. The scratch
    // stays within capacity and outside the length.
    const slop_elements: u64 = (append_range_within_scratch_bytes + element_width - 1) / element_width;
    var output = listReserveForAppend(
        list,
        alignment,
        count_u64 +| slop_elements,
        element_width,
        elements_refcounted,
        inc_context,
        inc,
        dec_context,
        dec,
        update_mode,
        roc_ops,
    );
    appendRangeWithinCore(&output, start, count, element_width, elements_refcounted, inc_context, inc);
    return output.uniqueResult(roc_ops);
}

/// The bytes past an appended range that a range-within append's whole-word
/// stores may overshoot into, which its capacity must cover beyond the range.
pub const append_range_within_scratch_bytes: usize = 40;

/// Append `count` elements copied from the list itself beginning at `start`,
/// with every check already discharged by the caller: the list uniquely owns
/// a non-slice allocation whose capacity covers the appended range plus the
/// word-copy scratch. The loop-append promotion pass emits this on its hot
/// path after proving exactly those facts through its slack counter.
pub fn listAppendRangeWithinUnsafe(
    list: RocList,
    start_u64: u64,
    count_u64: u64,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const start: usize = @intCast(start_u64);
    const count: usize = @intCast(count_u64);

    std.debug.assert(!list.isSeamlessSlice());
    std.debug.assert(list.isUnique(roc_ops));
    std.debug.assert(list.getCapacity() * element_width >=
        (list.len() + count) * element_width + append_range_within_scratch_bytes);

    var output = list;
    appendRangeWithinCore(&output, start, count, element_width, elements_refcounted, inc_context, inc);
    return output;
}

/// Copy `count` elements within the list from `src_index` onward to
/// `dest_index` onward, overwriting the destination range. The caller has
/// already verified both whole ranges lie inside the list. The ranges may
/// overlap; every source element is read as it was before any destination
/// element was overwritten, like a memmove.
pub fn listCopyRangeWithin(
    list: RocList,
    dest_index_u64: u64,
    src_index_u64: u64,
    count_u64: u64,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const dest_index: usize = @intCast(dest_index_u64);
    const src_index: usize = @intCast(src_index_u64);
    const count: usize = @intCast(count_u64);

    // A copy that moves nothing still hands the list back as the result, so
    // it is made unique first like any other (`RocList.uniqueResult`).
    const output = list.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
    if (count == 0 or element_width == 0 or dest_index == src_index) return output.uniqueResult(roc_ops);
    const base = output.bytes.?;

    if (elements_refcounted) {
        // Retain every copied element before releasing any overwritten one,
        // so an element present in both ranges never reaches a zero count
        // mid-copy. The overwritten elements must be released before the
        // move clobbers their bytes.
        var i: usize = 0;
        while (i < count) : (i += 1) {
            inc(inc_context, base + (src_index + i) * element_width);
        }
        i = 0;
        while (i < count) : (i += 1) {
            dec(dec_context, base + (dest_index + i) * element_width);
        }
    }

    const total = count * element_width;
    const src = base[src_index * element_width ..][0..total];
    const dest = base[dest_index * element_width ..][0..total];
    @memmove(dest, src);
    return output.uniqueResult(roc_ops);
}

/// The copy-and-lengthen half of a range-within append. The capacity for the
/// range plus the overshoot scratch is already reserved.
inline fn appendRangeWithinCore(
    output: *RocList,
    start: usize,
    count: usize,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
) void {
    const original_len = output.len();
    const base = output.bytes.?;

    var src = base + start * element_width;
    var dst = base + original_len * element_width;
    const distance = (original_len - start) * element_width;
    const total = count * element_width;
    const end = dst + total;
    if (distance >= 8) {
        // A word read at offset i touches src[i..i+8), which stays at or
        // behind the write cursor, so every byte read is already
        // materialized. An unconditional five-word burst covers most ranges
        // without a branch; longer ranges continue in five-word strides.
        inline for (0..5) |_| {
            dst[0..8].* = src[0..8].*;
            src += 8;
            dst += 8;
        }
        if (@intFromPtr(dst) < @intFromPtr(end)) {
            // Only ranges longer than the burst reach here, so this branch
            // costs short copies nothing. Distances of sixteen or more
            // stream through vector registers; shorter distances stay on
            // word stores, whose reads overlap the just-written words
            // exactly and forward without stalling, where a doubled-reach
            // vector read would overlap them partially and stall.
            if (distance >= 16) {
                while (@intFromPtr(dst) < @intFromPtr(end)) {
                    dst[0..16].* = src[0..16].*;
                    dst[16..32].* = src[16..32].*;
                    dst[32..40].* = src[32..40].*;
                    src += 40;
                    dst += 40;
                }
            } else {
                while (@intFromPtr(dst) < @intFromPtr(end)) {
                    inline for (0..5) |_| {
                        dst[0..8].* = src[0..8].*;
                        src += 8;
                        dst += 8;
                    }
                }
            }
        }
    } else if (distance == 1) {
        // A run of one repeated byte: broadcast it and store whole words,
        // no loads at all.
        const v: u64 = @as(u64, 0x0101010101010101) *% src[0];
        inline for (0..4) |_| {
            dst[0..8].* = @bitCast(v);
            dst += 8;
        }
        while (@intFromPtr(dst) < @intFromPtr(end)) {
            inline for (0..4) |_| {
                dst[0..8].* = @bitCast(v);
                dst += 8;
            }
        }
    } else {
        // The range repeats with a period of 2-7 bytes. First materialize a
        // whole word of repeats with stores that advance by the period: each
        // store writes a full word but only its leading `distance` bytes are
        // final, so bytes before the cursor never change once written. The
        // trailing garbage of the last store sits at or past the cursor and
        // is overwritten below or left in the slop.
        var materialized: usize = 0;
        while (materialized < 8) {
            dst[0..8].* = src[0..8].*;
            src += distance;
            dst += distance;
            materialized += distance;
        }
        // Everything before the cursor is now final and repeats with a
        // word-sized period, so the rest runs in the same five-word bursts
        // as the long-distance case, reading one period multiple back.
        if (@intFromPtr(dst) < @intFromPtr(end)) {
            src = dst - materialized;
            while (true) {
                inline for (0..5) |_| {
                    dst[0..8].* = src[0..8].*;
                    src += 8;
                    dst += 8;
                }
                if (@intFromPtr(dst) >= @intFromPtr(end)) break;
            }
        }
    }

    if (elements_refcounted) {
        var i: usize = 0;
        while (i < count) : (i += 1) {
            inc(inc_context, base + (original_len + i) * element_width);
        }
    }

    output.length = original_len + count;
}

/// Append `len` elements of `src` beginning at `start` to `list`. The caller
/// has already clamped the range to `src`'s length. `src` is borrowed: its
/// refcount is untouched, and copied refcounted elements gain a reference.
pub fn listAppendSublist(
    list: RocList,
    src: RocList,
    start_u64: u64,
    len_u64: u64,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const count: usize = @intCast(len_u64);
    // Appending nothing still hands the list back as the result, so it is
    // made unique like any other (`RocList.uniqueResult`).
    if (count == 0) {
        return list.makeUniqueFor(update_mode, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops).uniqueResult(roc_ops);
    }
    const original_len = list.len();
    const start: usize = @intCast(start_u64);
    const source = src.bytes.? + start * element_width;
    const prefix_bytes = original_len * element_width;
    const range_bytes = count * element_width;

    // The source may be another view of the destination's allocation, with its
    // own start and length. Growing the destination may free that allocation,
    // and keeps only the destination's own items, as the output's prefix. A
    // range within those items is read from the prefix. Any other range of the
    // allocation is copied before the destination's reference is released.
    const same_allocation = list.getAllocationDataPtr(roc_ops) == src.getAllocationDataPtr(roc_ops);
    const prefix_offset: ?usize = if (same_allocation and @intFromPtr(source) >= @intFromPtr(list.bytes.?) and
        @intFromPtr(source) + range_bytes <= @intFromPtr(list.bytes.?) + prefix_bytes)
        @intFromPtr(source) - @intFromPtr(list.bytes.?)
    else
        null;
    const copies_both = same_allocation and prefix_offset == null;

    var output = if (copies_both) blk: {
        const capacity = amortizedCapacity(list, original_len +| count, element_width, update_mode, roc_ops);
        const fresh = RocList.allocateWithCapacity(alignment, original_len, capacity, element_width, elements_refcounted, roc_ops);
        @memcpy(fresh.bytes.?[0..prefix_bytes], list.bytes.?[0..prefix_bytes]);
        break :blk fresh;
    } else listReserveForAppend(
        list,
        alignment,
        len_u64,
        element_width,
        elements_refcounted,
        inc_context,
        inc,
        dec_context,
        dec,
        update_mode,
        roc_ops,
    );
    const base = output.bytes.?;
    const range = if (prefix_offset) |offset| base + offset else source;
    @memcpy((base + prefix_bytes)[0..range_bytes], range[0..range_bytes]);

    if (elements_refcounted) {
        var i: usize = 0;
        while (i < count) : (i += 1) {
            inc(inc_context, base + (original_len + i) * element_width);
        }
    }

    // The appended items hold their own references by now, so releasing the
    // original cannot free them.
    if (copies_both) {
        list.releaseAfterCopyingElements(base, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
    }

    output.length = original_len + count;
    return output.uniqueResult(roc_ops);
}

/// The number of elements that can be appended in place without any further
/// ownership or capacity check: capacity minus length when this list uniquely
/// owns a non-slice allocation, and zero otherwise (so the caller's next
/// append takes the checked path, which clones or grows as needed).
/// One when this list uniquely owns a non-slice allocation, so element
/// overwrites may skip their per-call ownership check; zero otherwise.
pub fn listOwnedUnique(
    list: RocList,
    roc_ops: *RocOps,
) callconv(.c) u64 {
    if (list.isSeamlessSlice()) return 0;
    if (list.bytes == null) return 0;
    if (!list.isUnique(roc_ops)) return 0;
    return 1;
}

/// Number of elements appendable in place without any further ownership or
/// capacity check: the unused capacity when the list is uniquely owned and
/// not a seamless slice, zero otherwise. A list that holds no allocation,
/// which includes every list of zero-sized items whatever capacity it
/// records, has no slack.
pub fn listSlackUnique(
    list: RocList,
    roc_ops: *RocOps,
) callconv(.c) u64 {
    if (list.isSeamlessSlice()) return 0;
    if (list.bytes == null) return 0;
    if (!list.isUnique(roc_ops)) return 0;
    return @intCast(list.getCapacity() - list.len());
}

/// Append the low `count` bytes of `value` to a byte list, least significant
/// byte first. The caller has already verified `count <= 8`. One uniqueness
/// and capacity check covers the whole write.
pub fn listAppendLeBytes(
    list: RocList,
    value: u64,
    count_u64: u64,
    alignment: u32,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const count: usize = @intCast(count_u64);
    // Appending no bytes still hands the list back as the result, so it is
    // made unique like any other (`RocList.uniqueResult`).
    if (count == 0) {
        return list.makeUniqueFor(update_mode, alignment, 1, false, null, @ptrCast(&utils.rcNone), null, @ptrCast(&utils.rcNone), roc_ops).uniqueResult(roc_ops);
    }
    const original_len = list.len();

    // A unique list with a full word of spare capacity takes one unaligned
    // little-endian store and a length bump: the low `count` bytes become the
    // appended data and the rest of the word lands in capacity slack, which
    // nothing can observe. Bit-writer flushes hit this path on every call.
    if (!list.isSeamlessSlice() and list.getCapacity() >= original_len + 8 and
        list.isExclusive(update_mode, roc_ops))
    {
        if (list.bytes) |bytes| {
            std.mem.writeInt(u64, bytes[original_len..][0..8], value, .little);
            var output = list;
            output.length = original_len + count;
            return output.uniqueResult(roc_ops);
        }
    }

    var output = listReserveForAppend(
        list,
        alignment,
        count_u64,
        1,
        false,
        null,
        @ptrCast(&utils.rcNone),
        null,
        @ptrCast(&utils.rcNone),
        update_mode,
        roc_ops,
    );
    const base = output.bytes.?;
    var i: usize = 0;
    var word = value;
    while (i < count) : (i += 1) {
        base[original_len + i] = @truncate(word);
        word >>= 8;
    }
    output.length = original_len + count;
    return output.uniqueResult(roc_ops);
}

/// Reduce memory usage by trimming unused capacity when list has shrunk significantly.
pub fn listReleaseExcessCapacity(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const old_length = list.len();

    if (list.canReuseAllocation(update_mode, roc_ops) and list.getCapacity() == old_length) {
        return list.uniqueResult(roc_ops);
    } else if (old_length == 0) {
        list.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        return RocList.empty();
    } else {
        const output = RocList.list_allocate(alignment, old_length, element_width, elements_refcounted, roc_ops);
        const source_ptr = list.bytes orelse unreachable; // old_length is nonzero in this branch, and a non-empty list has bytes
        const dest_ptr = output.bytes orelse unreachable; // old_length is nonzero in this branch, so list_allocate returns non-null bytes

        @memcpy(dest_ptr[0..(old_length * element_width)], source_ptr[0..(old_length * element_width)]);
        list.releaseAfterCopyingElements(dest_ptr, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
        return output.uniqueResult(roc_ops);
    }
}

/// Add element to end of list. Caller must ensure sufficient capacity exists.
pub fn listAppendUnsafe(
    list: RocList,
    element: Opaque,
    element_width: usize,
    copy: CopyFallbackFn,
) callconv(.c) RocList {
    const old_length = list.len();
    var output = list;
    output.length += 1;

    // The caller has discharged every check: the list uniquely owns an
    // allocation with a spare slot, so the data pointer cannot be null.
    // Zero-sized elements have no bytes to copy (and may pass null).
    if (element_width > 0) {
        const target = output.bytes.? + old_length * element_width;
        copy(target, element.?, element_width);
    }

    return output;
}

/// List.prepend - adds an element to the beginning of a list.
///
/// ## Ownership
/// - `list`: **consumes** - caller loses ownership
/// - `element`: **borrows** - copied into list, caller retains original
/// - Returns: **copy-on-write** - may be same allocation if unique with capacity
///
/// Reserves capacity if needed, shifts existing elements, then inserts element
/// at the front. If the list is unique with sufficient capacity, modifies in
/// place and returns same pointer.
///
/// An `.InPlace` update mode means the caller proved the list unique, so the
/// runtime uniqueness check inside the capacity reservation is skipped.
pub fn listPrepend(
    list: RocList,
    alignment: u32,
    element: Opaque,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    copy: CopyFallbackFn,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    // An exclusive seamless slice whose window starts after the start of its
    // backing allocation owns the slot just before the window, so the new
    // element can go there without moving the window's elements. For
    // refcounted elements that slot still holds a live element which the
    // slice's whole-allocation teardown would otherwise release, so it is
    // released here before being overwritten.
    if (list.isSeamlessSlice() and element_width > 0 and list.isExclusive(update_mode, roc_ops)) {
        const window_ptr = list.bytes orelse utils.builtinInvariant(roc_ops, "listPrepend on a seamless slice with null bytes");
        const alloc_ptr = list.getAllocationDataPtr(roc_ops) orelse unreachable; // a seamless slice encodes the non-null pointer of the allocation it was cut from
        if (@intFromPtr(window_ptr) - @intFromPtr(alloc_ptr) >= element_width) {
            const target = window_ptr - element_width;
            if (elements_refcounted) {
                dec(dec_context, target);
            }
            if (element) |source| {
                copy(target, source, element_width);
            }
            var result = list;
            result.bytes = target;
            result.length += 1;
            return result.uniqueResult(roc_ops);
        }
    }

    const old_length = list.len();
    var with_capacity = listReserveForAppend(
        list,
        alignment,
        1,
        element_width,
        elements_refcounted,
        inc_context,
        inc,
        dec_context,
        dec,
        update_mode,
        roc_ops,
    );
    with_capacity.length += 1;

    // can't use one memcpy here because source and target overlap
    if (with_capacity.bytes) |target| {
        const from = target;
        const to = target + element_width;
        const size = element_width * old_length;
        std.mem.copyBackwards(u8, to[0..size], from[0..size]);

        // finally copy in the new first element
        if (element) |source| {
            copy(target, source, element_width);
        }
    }

    return with_capacity.uniqueResult(roc_ops);
}

/// Exchange elements at two positions within the list.
pub fn listSwap(
    list: RocList,
    alignment: u32,
    element_width: usize,
    index_1: u64,
    index_2: u64,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    copy: CopyFallbackFn,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    // A swap that moves nothing (both indices name one slot, or one lies
    // outside the list) still hands the list back as the result, so the list
    // is made unique before deciding whether any element moves
    // (`RocList.uniqueResult`).
    const new_list = list.makeUniqueFor(update_mode, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);

    const size = @as(u64, @intCast(new_list.len()));
    if (element_width != 0 and index_1 != index_2 and index_1 < size and index_2 < size) {
        // Both indices are less than the stored list length, which is usize,
        // so casting them to usize is lossless, and a list with an element of
        // nonzero width has bytes.
        swapElements(new_list.bytes.?, element_width, @intCast(index_1), @intCast(index_2), copy);
    }

    return new_list.uniqueResult(roc_ops);
}

/// The `rest` of a numeric prefix parse (`T.from_utf8_prefix`): the bytes of
/// `list` after its first `consumed` bytes.
///
/// ## Ownership
/// - `list`: **borrows** - caller retains ownership
/// - Returns: **owned** - a retained seamless slice of `list`, or empty
pub fn listFromUtf8PrefixRest(list: RocList, consumed: usize, roc_ops: *RocOps) RocList {
    const list_len = list.len();
    std.debug.assert(consumed <= list_len);
    if (consumed == list_len) return RocList.empty();

    list.incref(1, false, roc_ops);
    return listSublistBorrowed(list, @sizeOf(u8), consumed, list_len - consumed, false, roc_ops);
}

/// Construct a sublist view borrowed from `list`.
///
/// This operation never changes a reference count or consumes `list`. ARC
/// keeps `list` live for the complete lifetime of the returned view. For
/// refcounted elements it initializes whole-allocation teardown metadata while
/// the source is exclusive, so a later owned occurrence can safely retain the
/// view. Shared sources already had that metadata initialized before sharing.
pub fn listSublistBorrowed(
    list: RocList,
    element_width: usize,
    start_u64: u64,
    len_u64: u64,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const size = list.len();
    if (size == 0 or len_u64 == 0 or start_u64 >= @as(u64, @intCast(size))) {
        return RocList.empty();
    }

    const source_ptr = list.bytes orelse return RocList.empty();
    const start: usize = @intCast(start_u64);
    const size_minus_start = size - start;
    const keep_len: usize = @intCast(@min(len_u64, @as(u64, @intCast(size_minus_start))));
    if (elements_refcounted and list.canReuseAllocation(.Immutable, roc_ops)) {
        list.setAllocationElementCount(elements_refcounted, roc_ops);
    }
    const list_alloc_ptr = RocList.encodeSliceAllocationPtr(source_ptr);
    const slice_alloc_ptr = list.capacity_or_alloc_ptr;
    const slice_mask = list.seamlessSliceMask();
    const alloc_ptr = (list_alloc_ptr & ~slice_mask) | (slice_alloc_ptr & slice_mask);

    return .{
        .bytes = source_ptr + start * element_width,
        .length = keep_len,
        .capacity_or_alloc_ptr = alloc_ptr,
    };
}

/// List.sublist - returns a sublist of the given list.
///
/// ## Ownership
/// - `list`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** or **seamless-slice** depending on input
///
/// If list is empty, or sublist range is empty/out-of-bounds:
/// - If unique: shrinks length to 0, returns same allocation
/// - Otherwise: decrefs original, returns empty list
///
/// If sublist starts at index 0 and list is unique:
/// - Shrinks length in place, returns same allocation
///
/// Otherwise: creates a seamless slice pointing into the original allocation.
///
/// An `.InPlace` update mode means the caller proved the list unique, so the
/// runtime uniqueness checks are skipped.
pub fn listSublist(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    start_u64: u64,
    len_u64: u64,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const size = list.len();
    const can_reuse_allocation = list.canReuseAllocation(update_mode, roc_ops);
    if (size == 0 or len_u64 == 0 or start_u64 >= @as(u64, @intCast(size))) {
        if (can_reuse_allocation) {
            // Decrement the reference counts of all elements.
            if (list.bytes) |source_ptr| {
                if (elements_refcounted) {
                    var i: usize = 0;
                    while (i < size) : (i += 1) {
                        const element = source_ptr + i * element_width;
                        dec(dec_context, element);
                    }
                }
            }

            var output = list;
            output.length = 0;
            return output;
        }
        list.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        return RocList.empty();
    }

    if (list.bytes) |source_ptr| {
        // This cast is lossless because we would have early-returned already
        // if `start_u64` were greater than `size`, and `size` fits in usize.
        const start: usize = @intCast(start_u64);

        // (size - start) can't overflow because we would have early-returned already
        // if `start` were greater than `size`.
        const size_minus_start = size - start;

        // This outer cast to usize is lossless. size, start, and size_minus_start all fit in usize,
        // and @min guarantees that if `len_u64` gets returned, it's because it was smaller
        // than something that fit in usize.
        const keep_len = @as(usize, @intCast(@min(len_u64, @as(u64, @intCast(size_minus_start)))));

        if (start == 0 and can_reuse_allocation) {
            // The list is unique, we actually have to decrement refcounts to elements we aren't keeping around.
            // Decrement the reference counts of elements after `start + keep_len`.
            if (elements_refcounted) {
                const drop_end_len = size_minus_start - keep_len;
                var i: usize = 0;
                while (i < drop_end_len) : (i += 1) {
                    const element = source_ptr + (start + keep_len + i) * element_width;
                    dec(dec_context, element);
                }
            }

            var output = list;
            output.length = keep_len;
            return output;
        } else {
            if (can_reuse_allocation) {
                // Store original element count for proper cleanup when the slice is freed.
                // When the seamless slice is later decreffed, it will decref ALL elements
                // starting from the original allocation pointer, not just the slice elements.
                list.setAllocationElementCount(elements_refcounted, roc_ops);
            }
            const list_alloc_ptr = RocList.encodeSliceAllocationPtr(source_ptr);
            const slice_alloc_ptr = list.capacity_or_alloc_ptr;
            const slice_mask = list.seamlessSliceMask();
            const alloc_ptr = (list_alloc_ptr & ~slice_mask) | (slice_alloc_ptr & slice_mask);

            return RocList{
                .bytes = source_ptr + start * element_width,
                .length = keep_len,
                .capacity_or_alloc_ptr = alloc_ptr,
            };
        }
    }

    return RocList.empty();
}

/// `List.clear`: the empty list that keeps `list`'s capacity.
///
/// A list whose allocation can be reused keeps it. Static data records the
/// capacity of the value it stands for (`RocList.copyCapacity`), so clearing
/// it allocates that capacity. Any other list leaves its allocation to its
/// other owners and clears to the empty list with no allocation. The result
/// is never a seamless slice and never shares an allocation, which is the
/// op's `result_unique` claim (`base/LowLevel.zig`).
pub fn listClear(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    if (list.canReuseAllocation(update_mode, roc_ops)) {
        if (elements_refcounted) {
            if (list.bytes) |source_ptr| {
                var i: usize = 0;
                while (i < list.len()) : (i += 1) {
                    dec(dec_context, source_ptr + i * element_width);
                }
            }
        }
        var output = list;
        output.length = 0;
        return output.uniqueResult(roc_ops);
    }
    // A slice's capacity is its window, which is no reservation to keep.
    const capacity = if (!list.isSeamlessSlice() and list.isStaticData(roc_ops)) list.getCapacity() else 0;
    list.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
    if (capacity == 0) return RocList.empty();
    return RocList.allocateWithCapacity(alignment, 0, capacity, element_width, elements_refcounted, roc_ops).uniqueResult(roc_ops);
}

/// Remove element at specified index, shifting remaining elements.
///
/// An `.InPlace` update mode means the caller proved the list unique, so the
/// runtime uniqueness check is skipped.
pub fn listDropAt(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    drop_index_u64: u64,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const size = list.len();
    const size_u64 = @as(u64, @intCast(size));

    // Empty lists lower to the canonical null-pointer representation. Since
    // listDropAt consumes its input, spend the ownership token and return the
    // canonical empty result.
    if (size == 0) {
        list.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        return RocList.empty();
    }

    if (drop_index_u64 >= size_u64) {
        return list;
    }

    if (size == 1) {
        list.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        return RocList.empty();
    }

    // If dropping the first or last element, return a seamless slice.
    // For simplicity, do this by calling listSublist.
    // In the future, we can test if it is faster to manually inline the important parts here.
    if (drop_index_u64 == 0) {
        return listSublist(
            list,
            alignment,
            element_width,
            elements_refcounted,
            1,
            size -| 1,
            dec_context,
            dec,
            update_mode,
            roc_ops,
        );
    } else if (drop_index_u64 == size_u64 - 1) { // It's fine if (size - 1) wraps on size == 0 here,
        // because if size is 0 then it's always fine for this branch to be taken; no
        // matter what drop_index was, we're size == 0, so empty list will always be returned.
        return listSublist(
            list,
            alignment,
            element_width,
            elements_refcounted,
            0,
            size -| 1,
            dec_context,
            dec,
            update_mode,
            roc_ops,
        );
    }

    if (list.bytes) |source_ptr| {
        if (drop_index_u64 >= size_u64) {
            return list;
        }

        // This cast must be lossless, because we would have just early-returned if drop_index
        // were >= than `size`, and we know `size` fits in usize.
        const drop_index: usize = @intCast(drop_index_u64);

        const can_reuse_allocation = list.canReuseAllocation(update_mode, roc_ops);
        if (can_reuse_allocation) {
            if (elements_refcounted) {
                const element = source_ptr + drop_index * element_width;
                dec(dec_context, element);
            }

            const copy_target = source_ptr + (drop_index * element_width);
            const copy_source = copy_target + element_width;
            const copy_size = (size - drop_index - 1) * element_width;
            std.mem.copyForwards(u8, copy_target[0..copy_size], copy_source[0..copy_size]);

            var new_list = list;

            new_list.length -= 1;
            return new_list;
        }

        const output = RocList.allocateWithCapacity(
            alignment,
            size - 1,
            list.copyCapacity(roc_ops),
            element_width,
            elements_refcounted,
            roc_ops,
        );
        const target_ptr = output.bytes orelse unreachable; // size >= 2 here, so the allocation holds at least one item and its bytes are non-null

        const head_size = drop_index * element_width;
        @memcpy(target_ptr[0..head_size], source_ptr[0..head_size]);

        const tail_target = target_ptr + drop_index * element_width;
        const tail_source = source_ptr + (drop_index + 1) * element_width;
        const tail_size = (size - drop_index - 1) * element_width;
        @memcpy(tail_target[0..tail_size], tail_source[0..tail_size]);

        if (elements_refcounted and list.isUnique(roc_ops)) {
            // A unique seamless slice: the kept elements move into `output`,
            // so only the dropped one is released here.
            dec(dec_context, source_ptr + drop_index * element_width);
            list.freeAfterMovingElements(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
            return output;
        }

        if (elements_refcounted) {
            var i: usize = 0;
            while (i < output.len()) : (i += 1) {
                const cloned_elem = target_ptr + i * element_width;
                inc(inc_context, cloned_elem);
            }
        }

        list.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);

        return output;
    } else {
        return RocList.empty();
    }
}

// SWAP ELEMENTS

/// The widest element a swap moves in one step through a buffer. Swapping
/// wider elements loops over chunks of this many bytes.
pub const max_single_step_swap_width: usize = 64;

fn swap(
    element_width: usize,
    p1: [*]u8,
    p2: [*]u8,
    copy: CopyFallbackFn,
) void {
    const threshold = max_single_step_swap_width;

    var buffer_actual: [threshold]u8 = undefined;
    const buffer: [*]u8 = buffer_actual[0..];

    if (element_width <= threshold) {
        copy(buffer, p1, element_width);
        copy(p1, p2, element_width);
        copy(p2, buffer, element_width);
        return;
    }

    var width = element_width;

    var ptr1 = p1;
    var ptr2 = p2;
    while (true) {
        if (width < threshold) {
            @memcpy(buffer[0..width], ptr1[0..width]);
            @memcpy(ptr1[0..width], ptr2[0..width]);
            @memcpy(ptr2[0..width], buffer[0..width]);
            return;
        } else {
            @memcpy(buffer[0..threshold], ptr1[0..threshold]);
            @memcpy(ptr1[0..threshold], ptr2[0..threshold]);
            @memcpy(ptr2[0..threshold], buffer[0..threshold]);

            ptr1 += threshold;
            ptr2 += threshold;

            width -= threshold;
        }
    }
}

fn swapElements(
    source_ptr: [*]u8,
    element_width: usize,
    index_1: usize,
    index_2: usize,
    copy: CopyFallbackFn,
) void {
    const element_at_i = source_ptr + (index_1 * element_width);
    const element_at_j = source_ptr + (index_2 * element_width);

    return swap(element_width, element_at_i, element_at_j, copy);
}

/// List.reverse - reverses the order of a list's elements.
///
/// ## Ownership
/// - `list`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** - same allocation when unique, fresh copy when shared
///
/// An `.InPlace` update mode means the caller proved the list unique, so the
/// runtime uniqueness check is skipped and the elements are reversed in place.
pub fn listReverse(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    copy: CopyFallbackFn,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    // A list too short to reorder still comes back as the result, so it is
    // made unique like any other (`RocList.uniqueResult`).
    const new_list = list.makeUniqueFor(update_mode, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);

    if (new_list.len() > 1) {
        if (new_list.bytes) |source_ptr| {
            var lo: usize = 0;
            var hi: usize = new_list.len() - 1;
            while (lo < hi) {
                swapElements(source_ptr, element_width, lo, hi, copy);
                lo += 1;
                hi -= 1;
            }
        }
    }

    return new_list.uniqueResult(roc_ops);
}

/// List.concat - concatenates two lists into one.
///
/// ## Ownership
/// - `list_a`: **consumes** - caller loses ownership
/// - `list_b`: **consumes** - caller loses ownership
/// - Returns: **independent** or **copy-on-write** - new allocation or extended list_a
///
/// This function handles cleanup of both input lists internally.
/// If list_a has capacity, may extend it and return (copy-on-write).
/// Otherwise allocates new list containing elements from both.
///
/// An `.InPlace` update mode for either argument means the caller proved that
/// argument unique, so its runtime uniqueness check is skipped.
pub fn listConcat(
    list_a: RocList,
    list_b: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode_a: UpdateMode,
    update_mode_b: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    // Early return for empty lists - avoid unnecessary allocations.
    //
    // The surviving side is handed back as the result, so it has to satisfy the
    // op's `result_unique` claim (`base/LowLevel.zig`): `makeUnique` returns it
    // as-is when nobody else holds its allocation, and clones it when they do.
    // Returning a shared allocation here would let ARC treat it as freshly
    // owned and hand a later op a static in-place path into memory someone else
    // is reading.
    //
    // An empty list_a whose own allocation can hold list_b's elements is not
    // dropped: it is the receiver of `List.with_capacity(n).concat(xs)`, and
    // the result keeps the capacity it reserved. The general path below
    // copies list_b into that allocation.
    if (list_a.isEmpty()) {
        if (list_b.isEmpty()) {
            // Both are empty, return list_a and clean up list_b
            list_b.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
            return list_a.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops).uniqueResult(roc_ops);
        } else if (list_a.getCapacity() < list_b.len() or !list_a.canReuseAllocation(update_mode_a, roc_ops)) {
            // list_a has no reusable room for list_b's elements - return list_b
            // list_a might still need decref if it has capacity
            list_a.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
            return list_b.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops).uniqueResult(roc_ops);
        }
    } else if (list_b.isEmpty()) {
        // list_b is empty, list_a has elements - return list_a
        // list_b might still need decref if it has capacity
        list_b.decref(alignment, element_width, elements_refcounted, dec_context, dec, roc_ops);
        return list_a.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops).uniqueResult(roc_ops);
    }

    // Check if both lists share the same underlying allocation.
    // This can happen when the same list is passed as both arguments (e.g., in repeat_helper).
    const same_allocation = blk: {
        const alloc_a = list_a.getAllocationDataPtr(roc_ops);
        const alloc_b = list_b.getAllocationDataPtr(roc_ops);
        break :blk (alloc_a != null and alloc_a == alloc_b);
    };

    // If they share the same allocation, we must:
    // 1. NOT use the unique paths (reallocate might free/move the allocation)
    // 2. Only decref once at the end (to avoid double-free)
    // Instead, fall through to the general path that allocates a new list.
    const can_consume_a = !same_allocation and list_a.isExclusive(update_mode_a, roc_ops);
    const can_consume_b = !same_allocation and list_b.isExclusive(update_mode_b, roc_ops);
    const a_reuses_allocation = !same_allocation and list_a.canReuseAllocation(update_mode_a, roc_ops);
    const b_reuses_allocation = !same_allocation and list_b.canReuseAllocation(update_mode_b, roc_ops);
    const use_a_path = a_reuses_allocation or (can_consume_a and !b_reuses_allocation);

    const total_length: usize = list_a.len() + list_b.len();

    // Past the checks above, list_b is non-empty and list_a either is
    // non-empty or has an allocation with room for list_b's elements, so
    // every list read below has non-null bytes.
    if (use_a_path) {
        var resized_list_a = list_a.reallocate(
            alignment,
            amortizedCapacity(list_a, total_length, element_width, update_mode_a, roc_ops),
            element_width,
            elements_refcounted,
            inc_context,
            inc,
            dec_context,
            dec,
            update_mode_a,
            roc_ops,
        );
        resized_list_a.length = total_length;

        const source_a = resized_list_a.bytes orelse unreachable; // see the note above `use_a_path`
        const source_b = list_b.bytes orelse unreachable; // see the note above `use_a_path`

        // Use @memmove instead of @memcpy to handle potential aliasing
        const dest_slice = source_a[(list_a.len() * element_width)..(total_length * element_width)];
        const src_slice = source_b[0..(list_b.len() * element_width)];
        @memmove(dest_slice, src_slice);

        list_b.releaseAfterCopyingElements(dest_slice.ptr, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);

        return resized_list_a.uniqueResult(roc_ops);
    } else if (can_consume_b) {
        var resized_list_b = list_b.reallocate(
            alignment,
            amortizedCapacity(list_b, total_length, element_width, update_mode_b, roc_ops),
            element_width,
            elements_refcounted,
            inc_context,
            inc,
            dec_context,
            dec,
            update_mode_b,
            roc_ops,
        );
        resized_list_b.length = total_length;

        const source_a = list_a.bytes orelse unreachable; // see the note above `use_a_path`
        const source_b = resized_list_b.bytes orelse unreachable; // see the note above `use_a_path`

        // This is a bit special, we need to first copy the elements of list_b to the end,
        // then copy the elements of list_a to the beginning.
        // This first call must use mem.copy because the slices might overlap.
        const byte_count_a = list_a.len() * element_width;
        const byte_count_b = list_b.len() * element_width;
        std.mem.copyBackwards(u8, source_b[byte_count_a .. byte_count_a + byte_count_b], source_b[0..byte_count_b]);
        @memcpy(source_b[0..byte_count_a], source_a[0..byte_count_a]);

        list_a.releaseAfterCopyingElements(source_b, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);

        return resized_list_b.uniqueResult(roc_ops);
    }

    // Neither allocation can be reused, so the items go into a fresh one. It
    // is sized as the consuming paths above size theirs when a side is static
    // data, which keeps its recorded capacity, and exactly otherwise.
    const output_capacity = if (list_a.isStaticData(roc_ops))
        amortizedCapacity(list_a, total_length, element_width, update_mode_a, roc_ops)
    else if (list_b.isStaticData(roc_ops))
        amortizedCapacity(list_b, total_length, element_width, update_mode_b, roc_ops)
    else
        total_length;
    const output = RocList.allocateWithCapacity(alignment, total_length, output_capacity, element_width, elements_refcounted, roc_ops);

    const target = output.bytes orelse unreachable; // total_length is nonzero because list_b is non-empty past the isEmpty checks above
    const source_a = list_a.bytes orelse unreachable; // see the note above `use_a_path`
    const source_b = list_b.bytes orelse unreachable; // see the note above `use_a_path`

    @memcpy(target[0..(list_a.len() * element_width)], source_a[0..(list_a.len() * element_width)]);
    @memcpy(target[(list_a.len() * element_width)..(total_length * element_width)], source_b[0..(list_b.len() * element_width)]);

    // Release both consumed lists. Even if both values share an allocation, they
    // are separate owned references at this call boundary: the first release
    // sees the allocation shared and retains its copies, and the second sees it
    // unique and hands its window over, releasing every element outside it.
    list_a.releaseAfterCopyingElements(target, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
    list_b.releaseAfterCopyingElements(target + list_a.len() * element_width, alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);

    return output.uniqueResult(roc_ops);
}

/// Replace element at index, returning original value, in a list the caller
/// proved unique (`.InPlace`). Debug builds hold that proof against the
/// refcount (`RocList.uniqueResult`).
pub fn listReplaceInPlace(
    list: RocList,
    index: u64,
    element: Opaque,
    element_width: usize,
    out_element: ?[*]u8,
    copy: CopyFallbackFn,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    // INVARIANT: bounds checking happens on the roc side
    //
    // at the time of writing, the function is implemented roughly as
    // `if inBounds then LowLevelListReplace input index item else input`
    // so we don't do a bounds check here. Hence, the list is also non-empty,
    // because inserting into an empty list is always out of bounds,
    // and it's always safe to cast index to usize.
    return listReplaceInPlaceHelp(list, @as(usize, @intCast(index)), element, element_width, out_element, copy).uniqueResult(roc_ops);
}

/// Replace element at index, ensuring list uniqueness through copy-on-write.
pub fn listReplace(
    list: RocList,
    alignment: u32,
    index: u64,
    element: Opaque,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    out_element: ?[*]u8,
    copy: CopyFallbackFn,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    // INVARIANT: bounds checking happens on the roc side
    //
    // at the time of writing, the function is implemented roughly as
    // `if inBounds then LowLevelListReplace input index item else input`
    // so we don't do a bounds check here. Hence, the list is also non-empty,
    // because inserting into an empty list is always out of bounds,
    // and it's always safe to cast index to usize.
    // because inserting into an empty list is always out of bounds
    return listReplaceInPlaceHelp(
        list.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops),
        @as(usize, @intCast(index)),
        element,
        element_width,
        out_element,
        copy,
    ).uniqueResult(roc_ops);
}

/// Replace an element and release the displaced value.
///
/// `listReplace` transfers the displaced element to its caller. `listSet`
/// instead implements the ownership contract for `List.set`, whose result does
/// not contain the old element.
pub fn listSet(
    list: RocList,
    alignment: u32,
    index: u64,
    element: Opaque,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    update_mode: UpdateMode,
    copy: CopyFallbackFn,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const output = if (update_mode == .InPlace)
        list
    else
        list.makeUnique(
            alignment,
            element_width,
            elements_refcounted,
            inc_context,
            inc,
            dec_context,
            dec,
            roc_ops,
        );

    const output_bytes = output.bytes orelse unreachable; // List.set calls list_set_unsafe only after checking index < len, so the list is non-empty
    const element_at_index = output_bytes + (@as(usize, @intCast(index)) * element_width);
    if (elements_refcounted) dec(dec_context, element_at_index);
    copy(element_at_index, element, element_width);
    return output.uniqueResult(roc_ops);
}

inline fn listReplaceInPlaceHelp(
    list: RocList,
    index: usize,
    element: Opaque,
    element_width: usize,
    out_element: ?[*]u8,
    copy: CopyFallbackFn,
) RocList {
    // the element we will replace
    const list_bytes = list.bytes orelse unreachable; // callers rely on the Roc-side bounds check, which makes the list non-empty
    const element_at_index = list_bytes + (index * element_width);

    // copy out the old element
    copy(out_element, element_at_index, element_width);

    // copy in the new element
    copy(element_at_index, element, element_width);

    return list;
}

/// Whether List.map may overwrite this list's elements in place: the list
/// must uniquely own its allocation and must not be a seamless slice into a
/// larger allocation (a slice's buffer start and header bookkeeping cover
/// the whole underlying allocation, not just the slice window).
pub fn listMapCanReuse(
    list: RocList,
    roc_ops: *RocOps,
) callconv(.c) bool {
    return list.canReuseAllocation(.Immutable, roc_ops);
}

/// Create independent copy for safe mutation when list is shared.
pub fn listClone(
    list: RocList,
    alignment: u32,
    element_width: usize,
    elements_refcounted: bool,
    inc_context: ?*anyopaque,
    inc: Inc,
    dec_context: ?*anyopaque,
    dec: Dec,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    return list.makeUnique(alignment, element_width, elements_refcounted, inc_context, inc, dec_context, dec, roc_ops);
}

/// No-op reference counting function for non-refcounted types
pub fn rcNone(_: ?*anyopaque, _: ?[*]u8) callconv(.c) void {}

/// Test helper: compare two lists' raw bytes (only valid for flat scalar elements).
fn testBytesEqual(a: RocList, b: RocList) bool {
    if (a.len() != b.len()) return false;
    if (a.isEmpty()) return true;
    const a_bytes = a.bytes orelse return false;
    const b_bytes = b.bytes orelse return false;
    return std.mem.eql(u8, a_bytes[0..a.len()], b_bytes[0..b.len()]);
}

/// Specialized copy fn which takes pointers as pointers to u8 and copies from src to dest.
pub fn copy_fallback(dest: Opaque, source: Opaque, width: usize) callconv(.c) void {
    const src: []u8 = source.?[0..width];
    const dst: []u8 = dest.?[0..width];
    @memmove(dst, src);
}

test "listConcat: non-unique with unique overlapping" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const nonUnique = RocList.fromSlice(u8, ([_]u8{1})[0..], false, test_env.getOps());
    const bytes: [*]u8 = @as([*]u8, @ptrCast(nonUnique.bytes));
    const refcount_ptr: [*]isize = utils.alignedPtrCast([*]isize, bytes - @sizeOf(usize), @src());
    utils.increfRcPtr(&refcount_ptr[0], 1, .atomic, test_env.getOps());
    // NOTE: nonUnique will be consumed by listConcat, so no defer decref needed

    const unique = RocList.fromSlice(u8, ([_]u8{ 2, 3, 4 })[0..], false, test_env.getOps());
    // NOTE: unique will be consumed by listConcat, so no defer decref needed

    var concatted = listConcat(nonUnique, unique, 1, 1, false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    var wanted = RocList.fromSlice(u8, ([_]u8{ 1, 2, 3, 4 })[0..], false, test_env.getOps());
    defer wanted.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(testBytesEqual(concatted, wanted));
}

test "listConcat onto a unique full list takes a geometric growth step" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list_a = RocList.fromSlice(u64, ([_]u64{ 1, 2, 3 })[0..], false, test_env.getOps());
    const list_b = RocList.fromSlice(u64, ([_]u64{ 4, 5 })[0..], false, test_env.getOps());

    const concatted = listConcat(list_a, list_b, @alignOf(u64), @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqualSlices(u64, &.{ 1, 2, 3, 4, 5 }, concatted.elements(u64).?[0..concatted.len()]);
    try std.testing.expectEqual(utils.geometricGrowth(3, @sizeOf(u64)), concatted.getCapacity());
}

test "listConcat prepending onto a unique full list takes a geometric growth step" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const shared_a = RocList.fromSlice(u64, ([_]u64{ 1, 2 })[0..], false, test_env.getOps());
    shared_a.incref(1, false, test_env.getOps());
    defer shared_a.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
    const list_b = RocList.fromSlice(u64, ([_]u64{ 3, 4, 5 })[0..], false, test_env.getOps());

    const concatted = listConcat(shared_a, list_b, @alignOf(u64), @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqualSlices(u64, &.{ 1, 2, 3, 4, 5 }, concatted.elements(u64).?[0..concatted.len()]);
    try std.testing.expectEqual(utils.geometricGrowth(3, @sizeOf(u64)), concatted.getCapacity());
}

// `List.with_capacity(n).concat(xs)` keeps the receiver's reserved capacity `n`
// rather than producing a list with only the capacity of `xs`.
test "listConcat onto an empty unique list with reserved capacity keeps that capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const reserved: u64 = 1000;
    const list_a = listWithCapacity(reserved, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqual(@as(usize, reserved), list_a.getCapacity());

    const shared_b = RocList.fromSlice(u8, ([_]u8{ 7, 7 })[0..], false, test_env.getOps());
    shared_b.incref(1, false, test_env.getOps());
    defer shared_b.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const concatted = listConcat(list_a, shared_b, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqualSlices(u8, &.{ 7, 7 }, concatted.elements(u8).?[0..concatted.len()]);
    try std.testing.expectEqual(@as(usize, reserved), concatted.getCapacity());
}

test "listConcat of a unique list onto an empty list with reserved capacity keeps the receiver's allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const reserved: u64 = 64;
    const list_a = listWithCapacity(reserved, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    const receiver_bytes = list_a.bytes;

    const list_b = RocList.fromSlice(u8, ([_]u8{ 1, 2, 3 })[0..], false, test_env.getOps());

    const concatted = listConcat(list_a, list_b, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqualSlices(u8, &.{ 1, 2, 3 }, concatted.elements(u8).?[0..concatted.len()]);
    try std.testing.expectEqual(receiver_bytes, concatted.bytes);
    try std.testing.expectEqual(@as(usize, reserved), concatted.getCapacity());
}

test "listConcat onto an empty list without room for the other list returns the other list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list_a = listWithCapacity(2, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const list_b = RocList.fromSlice(u8, ([_]u8{ 1, 2, 3 })[0..], false, test_env.getOps());
    const other_bytes = list_b.bytes;

    const concatted = listConcat(list_a, list_b, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqualSlices(u8, &.{ 1, 2, 3 }, concatted.elements(u8).?[0..concatted.len()]);
    try std.testing.expectEqual(other_bytes, concatted.bytes);
}

test "listConcat onto a shared empty list with reserved capacity leaves that list alone" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const shared_a = listWithCapacity(64, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    shared_a.incref(1, false, test_env.getOps());
    defer shared_a.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const list_b = RocList.fromSlice(u8, ([_]u8{ 1, 2, 3 })[0..], false, test_env.getOps());
    const other_bytes = list_b.bytes;

    const concatted = listConcat(shared_a, list_b, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer concatted.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqualSlices(u8, &.{ 1, 2, 3 }, concatted.elements(u8).?[0..concatted.len()]);
    try std.testing.expectEqual(other_bytes, concatted.bytes);
    try std.testing.expectEqual(@as(usize, 0), shared_a.len());
}

test "listConcat refcounted seamless slice releases backing allocation when reused" {
    const Counter = struct {
        fn inc(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }

        fn dec(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }
    };

    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const left_data = [_]u8{ 1, 2, 3, 4 };
    const right_data = [_]u8{ 9, 10 };
    const left = RocList.fromSlice(u8, left_data[0..], true, test_env.getOps());
    const right = RocList.fromSlice(u8, right_data[0..], true, test_env.getOps());
    var inc_count: usize = 0;
    var dec_count: usize = 0;

    const slice = listSublist(
        left,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        1,
        2,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );
    try std.testing.expect(slice.isSeamlessSlice());

    const result = listConcat(
        slice,
        right,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        &inc_count,
        Counter.inc,
        &dec_count,
        Counter.dec,
        .InPlace,
        .InPlace,
        test_env.getOps(),
    );
    defer result.decref(@alignOf(u8), @sizeOf(u8), true, &dec_count, Counter.dec, test_env.getOps());

    try std.testing.expect(!result.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 4), result.len());
    // The unique `right` hands its elements to the result, so only the
    // elements outside the slice's window are released.
    try std.testing.expectEqual(@as(usize, 0), inc_count);
    try std.testing.expectEqual(@as(usize, left_data.len - slice.len()), dec_count);

    const elements = result.elements(u8).?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 2), elements[0]);
    try std.testing.expectEqual(@as(u8, 3), elements[1]);
    try std.testing.expectEqual(@as(u8, 9), elements[2]);
    try std.testing.expectEqual(@as(u8, 10), elements[3]);
}

test "listConcat reuses non-slice allocation before cloning seamless slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const left_data = [_]u8{ 1, 2, 3, 4 };
    const right_data = [_]u8{ 9, 10 };
    const left = RocList.fromSlice(u8, left_data[0..], false, test_env.getOps());
    var right = RocList.fromSlice(u8, right_data[0..], false, test_env.getOps());
    right = listReserve(right, @alignOf(u8), 2, @sizeOf(u8), false, null, rcNone, null, rcNone, .InPlace, test_env.getOps());
    const right_bytes = right.bytes;

    const slice = listSublist(
        left,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        1,
        2,
        null,
        rcNone,
        .InPlace,
        test_env.getOps(),
    );
    try std.testing.expect(slice.isSeamlessSlice());

    const result = listConcat(
        slice,
        right,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        null,
        rcNone,
        null,
        rcNone,
        .InPlace,
        .InPlace,
        test_env.getOps(),
    );
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(right_bytes, result.bytes);
    try std.testing.expect(!result.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 4), result.len());

    const elements = result.elements(u8).?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 2), elements[0]);
    try std.testing.expectEqual(@as(u8, 3), elements[1]);
    try std.testing.expectEqual(@as(u8, 9), elements[2]);
    try std.testing.expectEqual(@as(u8, 10), elements[3]);
}

test "RocList empty list creation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const empty_list = RocList.empty();
    defer empty_list.decref(1, 1, false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), empty_list.len());
    try std.testing.expect(empty_list.isEmpty());
}

test "default-platform RocList view matches canonical RocList layout" {
    const View = @import("roc_str_view").RocList;

    try std.testing.expectEqual(@sizeOf(RocList), @sizeOf(View));
    try std.testing.expectEqual(@alignOf(RocList), @alignOf(View));

    const canonical_info = @typeInfo(RocList).@"struct";
    const view_info = @typeInfo(View).@"struct";
    try std.testing.expectEqual(canonical_info.field_names.len, view_info.field_names.len);
    inline for (canonical_info.field_names, canonical_info.field_types, view_info.field_names, view_info.field_types) |canonical_name, CanonicalType, view_name, ViewType| {
        try std.testing.expect(std.mem.eql(u8, canonical_name, view_name));
        try std.testing.expectEqual(CanonicalType, ViewType);
        try std.testing.expectEqual(@offsetOf(RocList, canonical_name), @offsetOf(View, view_name));
    }
}

test "RocList fromSlice basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]i32{ 10, 20, 30, 40 };
    const list = RocList.fromSlice(i32, data[0..], false, test_env.getOps());
    defer list.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), list.len());
    try std.testing.expect(!list.isEmpty());
}

test "RocList elements access" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4, 5 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const elements_ptr = list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]);
    try std.testing.expectEqual(@as(u8, 2), elements[1]);
    try std.testing.expectEqual(@as(u8, 3), elements[2]);
    try std.testing.expectEqual(@as(u8, 4), elements[3]);
    try std.testing.expectEqual(@as(u8, 5), elements[4]);
}

test "RocList capacity operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]i16{ 100, 200 };
    const list = RocList.fromSlice(i16, data[0..], false, test_env.getOps());
    defer list.decref(@alignOf(i16), @sizeOf(i16), false, null, rcNone, test_env.getOps());

    const capacity = list.getCapacity();
    try std.testing.expect(capacity >= list.len());
    try std.testing.expect(capacity >= 2);
}

test "RocList zeroSized holds the largest length its capacity word encodes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const largest = RocList.max_zero_sized_capacity;
    const list = RocList.zeroSized(RocList.checkedZeroSizedLen(largest, test_env.getOps()), 0);
    try std.testing.expectEqual(largest, list.len());
    try std.testing.expectEqual(largest, list.getCapacity());

    const reserved = list.zeroSizedReserving(std.math.maxInt(u64));
    try std.testing.expectEqual(largest, reserved.len());
    try std.testing.expectEqual(largest, reserved.getCapacity());
}

test "RocList equality operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data1 = [_]u8{ 1, 2, 3 };
    const data2 = [_]u8{ 1, 2, 3 };
    const data3 = [_]u8{ 1, 2, 4 };

    const list1 = RocList.fromSlice(u8, data1[0..], false, test_env.getOps());
    defer list1.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const list2 = RocList.fromSlice(u8, data2[0..], false, test_env.getOps());
    defer list2.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const list3 = RocList.fromSlice(u8, data3[0..], false, test_env.getOps());
    defer list3.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Equal lists should be equal
    try std.testing.expect(testBytesEqual(list1, list2));
    try std.testing.expect(testBytesEqual(list2, list1));

    // Different lists should not be equal
    try std.testing.expect(!testBytesEqual(list1, list3));
    try std.testing.expect(!testBytesEqual(list3, list1));

    // Empty lists should be equal
    const empty1 = RocList.empty();
    defer empty1.decref(1, 1, false, null, rcNone, test_env.getOps());
    const empty2 = RocList.empty();
    defer empty2.decref(1, 1, false, null, rcNone, test_env.getOps());
    try std.testing.expect(testBytesEqual(empty1, empty2));
}

test "RocList uniqueness and cloning" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]i32{ 10, 20, 30 };
    const list = RocList.fromSlice(i32, data[0..], false, test_env.getOps());

    // A freshly created list should be unique
    try std.testing.expect(list.isUnique(test_env.getOps()));

    // Make the list non-unique by incrementing reference count
    list.incref(1, false, test_env.getOps());
    defer list.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());
    try std.testing.expect(!list.isUnique(test_env.getOps()));

    // Clone the list (this will consume one reference to the original)
    const cloned = listClone(list, @alignOf(i32), @sizeOf(i32), false, null, rcNone, null, rcNone, test_env.getOps());
    defer cloned.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    // Both should be equal but different objects (since list was not unique)
    try std.testing.expect(testBytesEqual(list, cloned));
    try std.testing.expect(list.bytes != cloned.bytes);
}

test "listWithCapacity basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const capacity: usize = 10;
    const list = listWithCapacity(capacity, @alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());
    defer list.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    // Should have the requested capacity
    try std.testing.expect(list.getCapacity() >= capacity);
    // Should be empty initially
    try std.testing.expectEqual(@as(usize, 0), list.len());
    try std.testing.expect(list.isEmpty());
}

test "listReserve functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    const reserved_list = listReserve(list, @alignOf(u8), 20, @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    defer reserved_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Should have at least the requested capacity
    try std.testing.expect(reserved_list.getCapacity() >= 20);
    // Should preserve the original content
    try std.testing.expectEqual(@as(usize, 3), reserved_list.len());

    const elements_ptr = reserved_list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..reserved_list.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]);
    try std.testing.expectEqual(@as(u8, 2), elements[1]);
    try std.testing.expectEqual(@as(u8, 3), elements[2]);
}

test "listReserve is exact when the request is one past the capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Length 3 and capacity 3: reserving 1 asks for capacity + 1.
    const full = RocList.fromSlice(u64, ([_]u64{ 1, 2, 3 })[0..], false, test_env.getOps());
    const reserved_one = listReserve(full, @alignOf(u64), 1, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 4), reserved_one.getCapacity());

    // Length 2 and capacity 4: reserving 3 also lands on capacity + 1.
    var partial = listReserve(
        RocList.fromSlice(u64, ([_]u64{ 1, 2 })[0..], false, test_env.getOps()),
        @alignOf(u64),
        2,
        @sizeOf(u64),
        false,
        null,
        rcNone,
        null,
        rcNone,
        .Immutable,
        test_env.getOps(),
    );
    try std.testing.expectEqual(@as(usize, 4), partial.getCapacity());
    partial = listReserve(partial, @alignOf(u64), 3, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer partial.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 5), partial.getCapacity());

    reserved_one.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
}

test "listReserveForAppend takes a geometric growth step" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const empty_grown = listReserveForAppend(RocList.empty(), @alignOf(u64), 1, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer empty_grown.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqual(utils.geometricGrowth(0, @sizeOf(u64)), empty_grown.getCapacity());

    const full = RocList.fromSlice(u64, ([_]u64{ 1, 2, 3 })[0..], false, test_env.getOps());
    const grown = listReserveForAppend(full, @alignOf(u64), 2, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer grown.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 3), grown.len());
    try std.testing.expectEqual(utils.geometricGrowth(3, @sizeOf(u64)), grown.getCapacity());
}

test "listReserve refcounted seamless slice releases backing allocation when growing" {
    const Counter = struct {
        fn inc(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }

        fn dec(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }
    };

    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u8, data[0..], true, test_env.getOps());
    var inc_count: usize = 0;
    var dec_count: usize = 0;

    const slice = listSublist(
        list,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        1,
        2,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );
    try std.testing.expect(slice.isSeamlessSlice());

    const reserved = listReserve(
        slice,
        @alignOf(u8),
        1,
        @sizeOf(u8),
        true,
        &inc_count,
        Counter.inc,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );
    defer reserved.decref(@alignOf(u8), @sizeOf(u8), true, &dec_count, Counter.dec, test_env.getOps());

    try std.testing.expect(!reserved.isSeamlessSlice());
    try std.testing.expect(reserved.getCapacity() >= 3);
    try std.testing.expectEqual(@as(usize, 2), reserved.len());
    try std.testing.expectEqual(@as(usize, 0), inc_count);
    try std.testing.expectEqual(@as(usize, data.len - slice.len()), dec_count);

    const elements = reserved.elements(u8).?[0..reserved.len()];
    try std.testing.expectEqual(@as(u8, 2), elements[0]);
    try std.testing.expectEqual(@as(u8, 3), elements[1]);
}

test "RocList canReuseAllocation excludes seamless slices" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    try std.testing.expect(RocList.empty().isExclusive(.Immutable, test_env.getOps()));
    try std.testing.expect(RocList.empty().canReuseAllocation(.Immutable, test_env.getOps()));

    const plain_data = [_]u8{ 1, 2, 3 };
    const plain = RocList.fromSlice(u8, plain_data[0..], false, test_env.getOps());
    defer plain.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(plain.isExclusive(.Immutable, test_env.getOps()));
    try std.testing.expect(plain.canReuseAllocation(.Immutable, test_env.getOps()));
    try std.testing.expect(listMapCanReuse(plain, test_env.getOps()));

    const unique_data = [_]u8{ 4, 5, 6, 7 };
    const unique_source = RocList.fromSlice(u8, unique_data[0..], false, test_env.getOps());
    const unique_slice = listSublist(
        unique_source,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        1,
        2,
        null,
        rcNone,
        .InPlace,
        test_env.getOps(),
    );
    defer unique_slice.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(unique_slice.isSeamlessSlice());
    try std.testing.expect(unique_slice.isExclusive(.Immutable, test_env.getOps()));
    try std.testing.expect(!unique_slice.canReuseAllocation(.Immutable, test_env.getOps()));
    try std.testing.expect(!listMapCanReuse(unique_slice, test_env.getOps()));

    const shared_data = [_]u8{ 8, 9, 10, 11 };
    const shared_source = RocList.fromSlice(u8, shared_data[0..], false, test_env.getOps());
    shared_source.incref(1, false, test_env.getOps());
    defer shared_source.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const shared_slice = listSublist(
        shared_source,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        1,
        2,
        null,
        rcNone,
        .Immutable,
        test_env.getOps(),
    );
    defer shared_slice.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(shared_slice.isSeamlessSlice());
    try std.testing.expect(!shared_slice.isExclusive(.Immutable, test_env.getOps()));
    try std.testing.expect(!shared_slice.canReuseAllocation(.Immutable, test_env.getOps()));
}

test "listReserve keeps zero-spare seamless slice unchanged" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const slice = listSublist(
        list,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        1,
        2,
        null,
        rcNone,
        .InPlace,
        test_env.getOps(),
    );

    const slice_bytes = slice.bytes;
    const slice_alloc = slice.getAllocationDataPtr(test_env.getOps());
    const reserved = listReserve(
        slice,
        @alignOf(u8),
        0,
        @sizeOf(u8),
        false,
        null,
        rcNone,
        null,
        rcNone,
        .InPlace,
        test_env.getOps(),
    );
    defer reserved.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(reserved.isSeamlessSlice());
    try std.testing.expect(reserved.bytes == slice_bytes);
    try std.testing.expect(reserved.getAllocationDataPtr(test_env.getOps()) == slice_alloc);
    try std.testing.expectEqual(@as(usize, 2), reserved.len());
}

test "RocList list_allocate sizes the allocation exactly" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    for ([_]usize{ 1, 5 }) |exact_size| {
        const list = RocList.list_allocate(@alignOf(u64), exact_size, @sizeOf(u64), false, test_env.getOps());
        defer list.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, test_env.getOps());

        try std.testing.expectEqual(exact_size, list.getCapacity());
        try std.testing.expectEqual(exact_size, list.len());
        try std.testing.expect(!list.isEmpty());
    }
}

/// Static storage for one test list of `u64` items: a `u64`-aligned header
/// whose last word is the static refcount, then the items. `list` is the
/// frozen form of a value with `len` items and room for `capacity`.
fn StaticTestList(comptime len: usize) type {
    return extern struct {
        header: [@sizeOf(u64) / @sizeOf(usize)]usize align(@alignOf(u64)),
        items: [len]u64,

        fn init(items: [len]u64) @This() {
            return .{ .header = @splat(@bitCast(utils.REFCOUNT_STATIC_DATA)), .items = items };
        }

        fn list(self: *@This(), capacity: usize) RocList {
            return .{
                .bytes = @ptrCast(&self.items),
                .length = len,
                .capacity_or_alloc_ptr = RocList.encodeCapacity(capacity),
            };
        }
    };
}

test "a static list is never unique and its copy keeps the recorded capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    var storage = StaticTestList(2).init(.{ 10, 20 });
    const static_list = storage.list(100);
    try std.testing.expect(static_list.isStaticData(ops));
    try std.testing.expect(!static_list.isUnique(ops));
    try std.testing.expectEqual(@as(usize, 100), static_list.copyCapacity(ops));
    try std.testing.expectEqual(@as(u64, 0), listSlackUnique(static_list, ops));

    const owned = static_list.makeUnique(@alignOf(u64), @sizeOf(u64), false, null, rcNone, null, rcNone, ops);
    defer owned.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expect(owned.isUnique(ops));
    try std.testing.expectEqual(@as(usize, 2), owned.len());
    try std.testing.expectEqual(@as(usize, 100), owned.getCapacity());
    try std.testing.expectEqualSlices(u64, &.{ 10, 20 }, owned.elements(u64).?[0..2]);
    // The static storage is untouched.
    try std.testing.expectEqual(@as(usize, @bitCast(utils.REFCOUNT_STATIC_DATA)), storage.header[storage.header.len - 1]);
}

test "a shared list's copy is sized by its items" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    var shared = listWithCapacity(100, @alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    shared.length = 2;
    shared.elements(u64).?[0] = 10;
    shared.elements(u64).?[1] = 20;
    shared.incref(1, false, ops);
    defer shared.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expect(!shared.isStaticData(ops));
    try std.testing.expectEqual(@as(usize, 2), shared.copyCapacity(ops));

    const owned = shared.makeUnique(@alignOf(u64), @sizeOf(u64), false, null, rcNone, null, rcNone, ops);
    defer owned.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expectEqual(@as(usize, 2), owned.getCapacity());
}

test "appending to a static list reserves its recorded capacity once" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    // The frozen form of `List.with_capacity(100)`: no items, and a pointer
    // just past a static refcount word.
    var storage = StaticTestList(0).init(.{});
    var list = storage.list(100);
    try std.testing.expect(!list.isUnique(ops));

    list = listReserveForAppend(list, @alignOf(u64), 1, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
    defer list.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expect(list.isUnique(ops));
    try std.testing.expectEqual(@as(usize, 0), list.len());
    try std.testing.expectEqual(@as(usize, 100), list.getCapacity());

    // Every later append fits the one allocation.
    const allocation = list.bytes;
    var appended: usize = 0;
    while (appended < 100) : (appended += 1) {
        list = listReserveForAppend(list, @alignOf(u64), 1, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
        list.length += 1;
    }
    try std.testing.expect(list.bytes == allocation);
    try std.testing.expectEqual(@as(usize, 100), list.getCapacity());
}

test "a static list outgrown by one operation grows from its recorded capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    var storage = StaticTestList(3).init(.{ 1, 2, 3 });
    // A literal has no spare capacity, so the copy takes one geometric step
    // from its three items, as a uniquely owned list of three would.
    const literal = listReserveForAppend(storage.list(3), @alignOf(u64), 1, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
    defer literal.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expectEqual(utils.geometricGrowth(3, @sizeOf(u64)), literal.getCapacity());
    try std.testing.expectEqual(@as(usize, 3), literal.len());

    // An explicit reserve past the recorded capacity is sized exactly.
    const reserved = listReserve(storage.list(5), @alignOf(u64), 40, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
    defer reserved.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expectEqual(@as(usize, 43), reserved.getCapacity());

    // One within it keeps the recorded capacity.
    const kept = listReserve(storage.list(50), @alignOf(u64), 40, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
    defer kept.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expectEqual(@as(usize, 50), kept.getCapacity());
    try std.testing.expectEqual(@as(usize, 3), kept.len());
}

test "listClear keeps a unique allocation, a static list's capacity, and nothing of a shared list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    var unique = listWithCapacity(8, @alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    unique.length = 3;
    const unique_allocation = unique.bytes;
    const cleared_unique = listClear(unique, @alignOf(u64), @sizeOf(u64), false, null, rcNone, .Immutable, ops);
    defer cleared_unique.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expect(cleared_unique.bytes == unique_allocation);
    try std.testing.expectEqual(@as(usize, 0), cleared_unique.len());
    try std.testing.expectEqual(@as(usize, 8), cleared_unique.getCapacity());

    var storage = StaticTestList(2).init(.{ 10, 20 });
    const cleared_static = listClear(storage.list(100), @alignOf(u64), @sizeOf(u64), false, null, rcNone, .Immutable, ops);
    defer cleared_static.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    try std.testing.expect(cleared_static.isUnique(ops));
    try std.testing.expect(!cleared_static.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 0), cleared_static.len());
    try std.testing.expectEqual(@as(usize, 100), cleared_static.getCapacity());

    var shared = listWithCapacity(8, @alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    shared.length = 3;
    shared.incref(1, false, ops);
    defer shared.decref(@alignOf(u64), @sizeOf(u64), false, null, rcNone, ops);
    const cleared_shared = listClear(shared, @alignOf(u64), @sizeOf(u64), false, null, rcNone, .Immutable, ops);
    try std.testing.expectEqual(@as(usize, 0), cleared_shared.getCapacity());
    try std.testing.expect(cleared_shared.bytes == null);
}

test "listReleaseExcessCapacity functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with some data
    const data = [_]u8{ 1, 2, 3 };
    const list_with_data = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Reserve excess capacity for it
    const list_with_excess = listReserve(list_with_data, @alignOf(u8), 100, @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());

    // Verify it has excess capacity
    try std.testing.expect(list_with_excess.getCapacity() >= 100);
    try std.testing.expectEqual(@as(usize, 3), list_with_excess.len());

    // Release the excess capacity
    const released_list = listReleaseExcessCapacity(list_with_excess, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    defer released_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // The released list should have capacity close to its length and preserve the data
    try std.testing.expectEqual(@as(usize, 3), released_list.len());
    try std.testing.expect(released_list.getCapacity() >= released_list.len());
    try std.testing.expect(released_list.getCapacity() < 100); // Much less than the original excess

    // Verify data is preserved
    const elements_ptr = released_list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..released_list.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]);
    try std.testing.expectEqual(@as(u8, 2), elements[1]);
    try std.testing.expectEqual(@as(u8, 3), elements[2]);
}

test "listReleaseExcessCapacity clones seamless slice before releasing backing allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const slice = listSublist(
        list,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        1,
        2,
        null,
        rcNone,
        .InPlace,
        test_env.getOps(),
    );
    const slice_bytes = slice.bytes;

    const released = listReleaseExcessCapacity(
        slice,
        @alignOf(u8),
        @sizeOf(u8),
        false,
        null,
        rcNone,
        null,
        rcNone,
        .InPlace,
        test_env.getOps(),
    );
    defer released.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(!released.isSeamlessSlice());
    try std.testing.expect(released.bytes != slice_bytes);
    try std.testing.expectEqual(@as(usize, 2), released.len());

    const elements = released.elements(u8).?[0..released.len()];
    try std.testing.expectEqual(@as(u8, 2), elements[0]);
    try std.testing.expectEqual(@as(u8, 3), elements[1]);
}

test "randomized refcounted list slice operations match reference model" {
    const StrList = struct {
        fn inc(ctx: ?*anyopaque, elem: ?[*]u8) callconv(.c) void {
            const ops: *RocOps = @ptrCast(@alignCast(ctx.?));
            const str: *RocStr = @ptrCast(@alignCast(elem.?));
            str.incref(1, ops);
        }

        fn dec(ctx: ?*anyopaque, elem: ?[*]u8) callconv(.c) void {
            const ops: *RocOps = @ptrCast(@alignCast(ctx.?));
            const str: *RocStr = @ptrCast(@alignCast(elem.?));
            str.decref(ops);
        }

        fn bytesForId(id: u8, buf: []u8) []const u8 {
            const prefix = "item-";
            const suffix = "-abcdefghijklmnopqrstuvwxyz";
            const len = prefix.len + 3 + suffix.len;
            std.debug.assert(buf.len >= len);

            @memcpy(buf[0..prefix.len], prefix);
            buf[prefix.len] = '0' + (id / 100);
            buf[prefix.len + 1] = '0' + ((id / 10) % 10);
            buf[prefix.len + 2] = '0' + (id % 10);
            @memcpy(buf[prefix.len + 3 .. len], suffix);

            return buf[0..len];
        }

        fn strForId(id: u8, roc_ops: *RocOps) RocStr {
            var buf: [48]u8 = undefined;
            const bytes = bytesForId(id, buf[0..]);
            return RocStr.fromSlice(bytes, roc_ops);
        }

        fn listFromIds(ids: []const u8, roc_ops: *RocOps) RocList {
            var strs: [8]RocStr = undefined;
            std.debug.assert(ids.len <= strs.len);
            for (ids, 0..) |id, i| {
                strs[i] = strForId(id, roc_ops);
            }
            return RocList.fromSlice(RocStr, strs[0..ids.len], true, roc_ops);
        }

        fn expectList(list: RocList, expected: []const u8) error{ TestExpectedEqual, TestUnexpectedResult }!void {
            try std.testing.expectEqual(expected.len, list.len());
            if (expected.len == 0) {
                return;
            }

            const elems = list.elements(RocStr).?;
            for (expected, 0..) |id, i| {
                var buf: [48]u8 = undefined;
                const expected_bytes = bytesForId(id, buf[0..]);
                try std.testing.expect(elems[i].eqlSlice(expected_bytes));
            }
        }
    };

    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var prng = std.Random.DefaultPrng.init(0x9742_cafe_babe);
    const random = prng.random();

    var expected: [96]u8 = undefined;
    var expected_len: usize = 8;
    for (expected[0..expected_len], 0..) |*slot, i| {
        slot.* = @intCast(i);
    }

    var list = StrList.listFromIds(expected[0..expected_len], test_env.getOps());

    var step: usize = 0;
    while (step < 80) : (step += 1) {
        const share_before_op = random.boolean();
        const shared = list;
        if (share_before_op) {
            list.incref(1, true, test_env.getOps());
        }

        const update_mode: UpdateMode = if (!share_before_op and random.boolean()) .InPlace else .Immutable;
        const op = random.intRangeLessThan(u8, 0, 5);

        switch (op) {
            0 => {
                const old_len = expected_len;
                const start = if (old_len == 0) 0 else random.intRangeLessThan(usize, 0, old_len + 2);
                const keep = random.intRangeLessThan(usize, 0, old_len + 3);

                list = listSublist(
                    list,
                    @alignOf(RocStr),
                    @sizeOf(RocStr),
                    true,
                    @intCast(start),
                    @intCast(keep),
                    test_env.getOps(),
                    StrList.dec,
                    update_mode,
                    test_env.getOps(),
                );

                if (old_len == 0 or keep == 0 or start >= old_len) {
                    expected_len = 0;
                } else {
                    const new_len = @min(keep, old_len - start);
                    std.mem.copyForwards(u8, expected[0..new_len], expected[start .. start + new_len]);
                    expected_len = new_len;
                }
            },
            1 => {
                const old_len = expected_len;
                const index = if (old_len == 0) 0 else random.intRangeLessThan(usize, 0, old_len + 2);

                list = listDropAt(
                    list,
                    @alignOf(RocStr),
                    @sizeOf(RocStr),
                    true,
                    @intCast(index),
                    test_env.getOps(),
                    StrList.inc,
                    test_env.getOps(),
                    StrList.dec,
                    update_mode,
                    test_env.getOps(),
                );

                if (index < old_len) {
                    std.mem.copyForwards(u8, expected[index .. old_len - 1], expected[index + 1 .. old_len]);
                    expected_len = old_len - 1;
                }
            },
            2 => {
                if (expected_len + 3 < expected.len) {
                    var tail_ids: [3]u8 = undefined;
                    const tail_len = random.intRangeLessThan(usize, 0, tail_ids.len + 1);
                    for (tail_ids[0..tail_len], 0..) |*slot, i| {
                        slot.* = @intCast(40 + ((step * 3 + i) % 180));
                    }
                    const tail = StrList.listFromIds(tail_ids[0..tail_len], test_env.getOps());

                    list = listConcat(
                        list,
                        tail,
                        @alignOf(RocStr),
                        @sizeOf(RocStr),
                        true,
                        test_env.getOps(),
                        StrList.inc,
                        test_env.getOps(),
                        StrList.dec,
                        update_mode,
                        .InPlace,
                        test_env.getOps(),
                    );

                    @memcpy(expected[expected_len .. expected_len + tail_len], tail_ids[0..tail_len]);
                    expected_len += tail_len;
                } else {
                    list = listReleaseExcessCapacity(
                        list,
                        @alignOf(RocStr),
                        @sizeOf(RocStr),
                        true,
                        test_env.getOps(),
                        StrList.inc,
                        test_env.getOps(),
                        StrList.dec,
                        update_mode,
                        test_env.getOps(),
                    );
                }
            },
            3 => {
                const spare = random.intRangeLessThan(u64, 0, 4);
                list = listReserve(
                    list,
                    @alignOf(RocStr),
                    spare,
                    @sizeOf(RocStr),
                    true,
                    test_env.getOps(),
                    StrList.inc,
                    test_env.getOps(),
                    StrList.dec,
                    update_mode,
                    test_env.getOps(),
                );
            },
            else => {
                list = listReleaseExcessCapacity(
                    list,
                    @alignOf(RocStr),
                    @sizeOf(RocStr),
                    true,
                    test_env.getOps(),
                    StrList.inc,
                    test_env.getOps(),
                    StrList.dec,
                    update_mode,
                    test_env.getOps(),
                );
            },
        }

        if (share_before_op) {
            shared.decref(@alignOf(RocStr), @sizeOf(RocStr), true, test_env.getOps(), StrList.dec, test_env.getOps());
        }

        try StrList.expectList(list, expected[0..expected_len]);
    }

    list.decref(@alignOf(RocStr), @sizeOf(RocStr), true, test_env.getOps(), StrList.dec, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "listSublist basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4, 5, 6, 7, 8 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    // Note: listSublist consumes the original list

    // Extract middle portion
    const sublist = listSublist(list, @alignOf(u8), @sizeOf(u8), false, 2, 4, null, rcNone, .Immutable, test_env.getOps());
    defer sublist.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), sublist.len());

    const elements_ptr = sublist.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..sublist.len()];
    try std.testing.expectEqual(@as(u8, 3), elements[0]); // data[2]
    try std.testing.expectEqual(@as(u8, 4), elements[1]); // data[3]
    try std.testing.expectEqual(@as(u8, 5), elements[2]); // data[4]
    try std.testing.expectEqual(@as(u8, 6), elements[3]); // data[5]
}

test "borrowed sublist leaves source unique and initializes teardown metadata" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, &.{ 10, 20, 30, 40 }, true, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), true, null, rcNone, test_env.getOps());

    const sublist = listSublistBorrowed(list, @sizeOf(u8), 1, 2, true, test_env.getOps());

    try std.testing.expect(list.isUnique(test_env.getOps()));
    try std.testing.expectEqual(@as(usize, 4), sublist.getAllocationElementCount(true, test_env.getOps()));
    try std.testing.expect(sublist.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 2), sublist.len());
    try std.testing.expectEqualSlices(u8, &.{ 20, 30 }, sublist.elements(u8).?[0..sublist.len()]);
}

test "listSublist edge cases" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]i32{ 10, 20, 30 };
    const list = RocList.fromSlice(i32, data[0..], false, test_env.getOps());

    // Take empty sublist
    const empty_sublist = listSublist(list, @alignOf(i32), @sizeOf(i32), false, 1, 0, null, rcNone, .Immutable, test_env.getOps());
    defer empty_sublist.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), empty_sublist.len());
    try std.testing.expect(empty_sublist.isEmpty());
}

test "listSublist empty result from seamless slice releases backing allocation once" {
    const Counter = struct {
        fn dec(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }
    };

    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3 };
    const list = RocList.fromSlice(u8, data[0..], true, test_env.getOps());
    var dec_count: usize = 0;

    const suffix = listSublist(
        list,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        1,
        2,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );
    try std.testing.expect(suffix.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 0), dec_count);

    const empty = listSublist(
        suffix,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        0,
        0,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );

    try std.testing.expect(empty.isEmpty());
    try std.testing.expect(!empty.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, data.len), dec_count);
}

test "listSwap basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u16{ 100, 200, 300, 400 };
    const list = RocList.fromSlice(u16, data[0..], false, test_env.getOps());

    // Swap elements at indices 1 and 3
    // Proper copy function for u16 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u16, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u16, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    const swapped_list = listSwap(list, @alignOf(u16), @sizeOf(u16), 1, 3, false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, copy_fn, test_env.getOps());
    defer swapped_list.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), swapped_list.len());

    // Verify the swap actually worked
    const elements_ptr = swapped_list.elements(u16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..swapped_list.len()];
    try std.testing.expectEqual(@as(u16, 100), elements[0]); // unchanged
    try std.testing.expectEqual(@as(u16, 400), elements[1]); // was 200, now 400
    try std.testing.expectEqual(@as(u16, 300), elements[2]); // unchanged
    try std.testing.expectEqual(@as(u16, 200), elements[3]); // was 400, now 200
}

/// Runs `op` on a list of the bytes 1, 2, 3, 4, first while another
/// reference holds it and then while nothing else does, with arguments that
/// ask for no change. Every op here claims `result_unique`, so the shared
/// input must come back as a copy with the same bytes and the unique one as
/// itself.
fn expectNoOpKeepsResultUnique(comptime op: fn (RocList, *RocOps) RocList, len: usize) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    const bytes = [_]u8{ 1, 2, 3, 4 };

    const shared = RocList.fromSlice(u8, bytes[0..len], false, ops);
    shared.incref(1, false, ops);
    const copied = op(shared, ops);
    defer copied.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);
    defer shared.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);
    try std.testing.expect(copied.bytes != shared.bytes);
    try std.testing.expect(copied.isUnique(ops));
    try std.testing.expect(shared.isUnique(ops));
    try std.testing.expectEqualSlices(u8, bytes[0..len], shared.elements(u8).?[0..shared.len()]);
    try std.testing.expectEqualSlices(u8, bytes[0..len], copied.elements(u8).?[0..copied.len()]);

    const unique = RocList.fromSlice(u8, bytes[0..len], false, ops);
    const kept = op(unique, ops);
    defer kept.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);
    try std.testing.expect(kept.bytes == unique.bytes);
    try std.testing.expect(kept.isUnique(ops));
}

test "copy-on-write ops given no-op arguments copy a shared list and keep a unique one" {
    const w = @sizeOf(u8);
    const a = @alignOf(u8);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listSwap(list, a, w, 1, 1, false, null, rcNone, null, rcNone, .Immutable, &copy_fallback, ops);
        }
    }.run, 4);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listCopyRangeWithin(list, 1, 1, 2, a, w, false, null, rcNone, null, rcNone, ops);
        }
    }.run, 4);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listCopyRangeWithin(list, 0, 2, 0, a, w, false, null, rcNone, null, rcNone, ops);
        }
    }.run, 4);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listAppendSublist(list, RocList.empty(), 0, 0, a, w, false, null, rcNone, null, rcNone, .Immutable, ops);
        }
    }.run, 4);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listAppendLeBytes(list, 0xFF, 0, a, .Immutable, ops);
        }
    }.run, 4);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listAppendRangeWithin(list, 0, 0, a, w, false, null, rcNone, null, rcNone, .Immutable, ops);
        }
    }.run, 4);
    try expectNoOpKeepsResultUnique(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listReverse(list, a, w, false, null, rcNone, null, rcNone, .Immutable, &copy_fallback, ops);
        }
    }.run, 1);
}

/// Runs `op` on an empty list that has room for 4 elements of `width` bytes
/// while another reference holds it. The input owns an allocation but no
/// elements, so a copy of it may need no allocation at all.
fn expectSharedEmptyWithCapacity(comptime op: fn (RocList, *RocOps) RocList, width: usize, capacity: usize) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const shared = listWithCapacity(4, 8, width, false, null, rcNone, ops);
    shared.incref(1, false, ops);
    const copied = op(shared, ops);
    defer copied.decref(8, width, false, null, rcNone, ops);
    defer shared.decref(8, width, false, null, rcNone, ops);
    try std.testing.expect(copied.bytes != shared.bytes);
    try std.testing.expect(copied.isUnique(ops));
    try std.testing.expect(shared.isUnique(ops));
    try std.testing.expectEqual(@as(usize, 0), copied.len());
    try std.testing.expectEqual(capacity, copied.getCapacity());
    try std.testing.expectEqual(@as(usize, 4), shared.getCapacity());
}

test "growing ops on a shared empty list with capacity copy it into the requested room" {
    try expectSharedEmptyWithCapacity(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listReserve(list, 8, 0, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
        }
    }.run, @sizeOf(u64), 0);
    try expectSharedEmptyWithCapacity(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listReserve(list, 8, 5, @sizeOf(u64), false, null, rcNone, null, rcNone, .Immutable, ops);
        }
    }.run, @sizeOf(u64), 5);
    // An element wider than the first growth step leaves that step at zero.
    try expectSharedEmptyWithCapacity(struct {
        fn run(list: RocList, ops: *RocOps) RocList {
            return listReserveForAppend(list, 8, 0, 128, false, null, rcNone, null, rcNone, .Immutable, ops);
        }
    }.run, 128, 0);
}

test "listAppendUnsafe basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with some capacity
    var list = listWithCapacity(10, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Add some initial elements using listAppendUnsafe
    const element1: u8 = 42;
    list = listAppendUnsafe(list, @as(?[*]u8, @ptrCast(@constCast(&element1))), @sizeOf(u8), &copy_fallback);

    const element2: u8 = 84;
    list = listAppendUnsafe(list, @as(?[*]u8, @ptrCast(@constCast(&element2))), @sizeOf(u8), &copy_fallback);

    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 2), list.len());

    const elements_ptr = list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u8, 42), elements[0]);
    try std.testing.expectEqual(@as(u8, 84), elements[1]);
}

test "listReserve followed by listAppendUnsafe reuses reserved allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var list = RocList.empty();
    list = listReserve(list, @alignOf(u16), 2, @sizeOf(u16), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());

    const reserved_ptr = list.bytes;
    try std.testing.expect(list.getCapacity() >= 2);

    const first: u16 = 11;
    list = listAppendUnsafe(list, @as(?[*]u8, @ptrCast(@constCast(&first))), @sizeOf(u16), &copy_fallback);
    try std.testing.expectEqual(reserved_ptr, list.bytes);

    const second: u16 = 22;
    list = listAppendUnsafe(list, @as(?[*]u8, @ptrCast(@constCast(&second))), @sizeOf(u16), &copy_fallback);
    try std.testing.expectEqual(reserved_ptr, list.bytes);
    try std.testing.expectEqual(@as(usize, 2), list.len());

    const elements_ptr = list.elements(u16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u16, 11), elements[0]);
    try std.testing.expectEqual(@as(u16, 22), elements[1]);

    defer list.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());
}

test "listAppendSublist on a shared list sizes each copy by its length" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const src = RocList.fromSlice(u8, ([_]u8{7})[0..], false, ops);
    defer src.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);

    var items = RocList.empty();
    var step: usize = 0;
    while (step < 200) : (step += 1) {
        const kept = items;
        kept.incref(1, false, ops);
        items = listAppendSublist(items, src, 0, 1, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, ops);
        kept.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);

        try std.testing.expectEqual(step + 1, items.len());
        try std.testing.expect(items.getCapacity() <= @max(64, 2 * items.len()));
    }

    const elements = items.elements(u8).?[0..items.len()];
    for (elements) |byte| try std.testing.expectEqual(@as(u8, 7), byte);
    items.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);
}

test "listAppendSublist on an exclusive list grows geometrically in place" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const src = RocList.fromSlice(u8, ([_]u8{7})[0..], false, ops);
    defer src.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);

    var items = RocList.empty();
    var reallocations: usize = 0;
    var step: usize = 0;
    while (step < 1000) : (step += 1) {
        const capacity_before = items.getCapacity();
        items = listAppendSublist(items, src, 0, 1, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, ops);
        if (items.getCapacity() != capacity_before) reallocations += 1;
    }

    try std.testing.expectEqual(@as(usize, 1000), items.len());
    try std.testing.expect(reallocations <= 8);
    items.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, ops);
}

/// Retains and releases the heap strings of an aliasing test's lists, and
/// counts both.
const AliasTestStrs = struct {
    ops: *RocOps,
    incs: usize = 0,
    decs: usize = 0,

    fn inc(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
        const self: *AliasTestStrs = @ptrCast(@alignCast(context.?));
        const str: *RocStr = @ptrCast(@alignCast(element.?));
        str.incref(1, self.ops);
        self.incs += 1;
    }

    fn dec(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
        const self: *AliasTestStrs = @ptrCast(@alignCast(context.?));
        const str: *RocStr = @ptrCast(@alignCast(element.?));
        str.decref(self.ops);
        self.decs += 1;
    }

    /// The contents of item `index`, too long for a small string.
    fn bytesFor(index: usize, buf: *[64]u8) []const u8 {
        const text = "item __ of a list of heap strings";
        std.debug.assert(index < 100);
        @memcpy(buf[0..text.len], text);
        buf[5] = '0' + @as(u8, @intCast(index / 10));
        buf[6] = '0' + @as(u8, @intCast(index % 10));
        return buf[0..text.len];
    }
};

const alias_test_len = 64;

/// A view of a backing list: the whole list, the whole list with its length
/// cut to `shortened` in place, or a seamless slice of it.
const AliasTestView = union(enum) {
    whole,
    shortened: usize,
    slice: struct { start: usize, len: usize },

    fn of(view: AliasTestView, backing: RocList, width: usize, refcounted: bool, ops: *RocOps) RocList {
        return switch (view) {
            .whole => backing,
            .shortened => |len| .{ .bytes = backing.bytes, .length = len, .capacity_or_alloc_ptr = backing.capacity_or_alloc_ptr },
            .slice => |slice| listSublistBorrowed(backing, width, slice.start, slice.len, refcounted, ops),
        };
    }

    fn start(view: AliasTestView) usize {
        return switch (view) {
            .whole, .shortened => 0,
            .slice => |slice| slice.start,
        };
    }
};

fn expectAliasTestItems(comptime T: type, list: RocList, dest_start: usize, dest_len: usize, src_start: usize) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    for (list.elements(T).?[0..list.len()], 0..) |item, i| {
        const index = if (i < dest_len) dest_start + i else src_start + (i - dest_len);
        if (T == RocStr) {
            var buf: [64]u8 = undefined;
            try std.testing.expect(item.eqlSlice(AliasTestStrs.bytesFor(index, &buf)));
        } else {
            try std.testing.expectEqual(@as(T, @intCast(index)), item);
        }
    }
}

/// Appends `count` items of `src` from `start` onto `dest`, both views of one
/// list. When `shared`, the backing list holds its own reference and must
/// survive unchanged; otherwise the destination consumes the only one.
fn expectAppendSublistOfSameAllocation(
    comptime T: type,
    dest: AliasTestView,
    src: AliasTestView,
    start: usize,
    count: usize,
    shared: bool,
    spare: usize,
) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const refcounted = T == RocStr;
    const width = @sizeOf(T);
    const alignment = @alignOf(T);
    var strs: AliasTestStrs = .{ .ops = ops };
    const context: ?*anyopaque = if (refcounted) &strs else null;
    const inc: Inc = if (refcounted) AliasTestStrs.inc else rcNone;
    const dec: Dec = if (refcounted) AliasTestStrs.dec else rcNone;

    const backing = RocList.allocateWithCapacity(alignment, alias_test_len, alias_test_len + spare, width, refcounted, ops);
    for (backing.elements(T).?[0..alias_test_len], 0..) |*item, i| {
        if (T == RocStr) {
            var buf: [64]u8 = undefined;
            item.* = RocStr.fromSlice(AliasTestStrs.bytesFor(i, &buf), ops);
        } else {
            item.* = @intCast(i);
        }
    }

    if (shared) backing.incref(1, refcounted, ops);
    const dest_list = dest.of(backing, width, refcounted, ops);
    const src_list = src.of(backing, width, refcounted, ops);
    const update_mode: UpdateMode = if (shared) .Immutable else .InPlace;
    const result = listAppendSublist(dest_list, src_list, start, count, alignment, width, refcounted, context, inc, context, dec, update_mode, ops);

    try std.testing.expectEqual(dest_list.len() + count, result.len());
    try std.testing.expect(!result.isSeamlessSlice());
    try std.testing.expect(result.isUnique(ops));
    try expectAliasTestItems(T, result, dest.start(), dest_list.len(), src.start() + start);

    if (shared) {
        // The copy takes the amortized growth step from the items it copies.
        const growth = utils.geometricGrowth(dest_list.len(), width);
        try std.testing.expectEqual(@max(result.len(), growth), result.getCapacity());
        // Every item of the result is a new reference next to the backing's.
        try std.testing.expect(backing.isUnique(ops));
        try std.testing.expectEqual(if (refcounted) result.len() else 0, strs.incs);
        try std.testing.expectEqual(@as(usize, 0), strs.decs);
    } else {
        // The destination's items move, so only the appended ones are
        // retained, and the items outside its window are released.
        try std.testing.expectEqual(if (refcounted) count else 0, strs.incs);
        try std.testing.expectEqual(if (refcounted) alias_test_len - dest_list.len() else 0, strs.decs);
    }

    // Releasing the result leaves the backing's items readable.
    result.decref(alignment, width, refcounted, context, dec, ops);
    if (shared) {
        try expectAliasTestItems(T, backing, 0, alias_test_len, 0);
        backing.decref(alignment, width, refcounted, context, dec, ops);
    }
    if (refcounted) try std.testing.expectEqual(alias_test_len + strs.incs, strs.decs);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

const AliasTestCase = struct { dest: AliasTestView, src: AliasTestView, start: usize, count: usize };

fn expectAppendSublistAliasCases(cases: []const AliasTestCase) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    for (cases) |case| {
        for ([_]bool{ true, false }) |shared| {
            // An exclusive list cut short in place has released the items
            // past its new end, so there is no range there to read. A shared
            // list is cut in place only when ARC wrongly claims it is unique.
            if (!shared and case.dest == .shortened) continue;
            for ([_]usize{ 0, alias_test_len }) |spare| {
                inline for (.{ u8, u32, RocStr }) |T| {
                    try expectAppendSublistOfSameAllocation(T, case.dest, case.src, case.start, case.count, shared, spare);
                }
            }
        }
    }
}

test "listAppendSublist onto a slice reads the range from a sibling view of its allocation" {
    try expectAppendSublistAliasCases(&.{
        // The views start together, but the range lies past the destination.
        .{ .dest = .{ .slice = .{ .start = 0, .len = 2 } }, .src = .whole, .start = 40, .count = 8 },
        .{ .dest = .{ .slice = .{ .start = 0, .len = 2 } }, .src = .{ .slice = .{ .start = 0, .len = 60 } }, .start = 40, .count = 8 },
        .{ .dest = .{ .slice = .{ .start = 0, .len = 4 } }, .src = .whole, .start = 2, .count = 6 },
        // The source starts after, before and inside the destination.
        .{ .dest = .{ .slice = .{ .start = 10, .len = 4 } }, .src = .{ .slice = .{ .start = 30, .len = 20 } }, .start = 5, .count = 6 },
        .{ .dest = .{ .slice = .{ .start = 30, .len = 10 } }, .src = .{ .slice = .{ .start = 5, .len = 15 } }, .start = 2, .count = 9 },
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .{ .slice = .{ .start = 15, .len = 15 } }, .start = 0, .count = 10 },
        // The range starts before the destination and runs into it, and
        // starts in the destination and runs past its end.
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .whole, .start = 6, .count = 8 },
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .whole, .start = 16, .count = 8 },
        // The range misses the destination by one item at either edge, and
        // fills it exactly.
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .whole, .start = 9, .count = 5 },
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .whole, .start = 16, .count = 5 },
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .whole, .start = 10, .count = 10 },
        // The views are the same window.
        .{ .dest = .{ .slice = .{ .start = 10, .len = 10 } }, .src = .{ .slice = .{ .start = 10, .len = 10 } }, .start = 3, .count = 5 },
    });
}

test "listAppendSublist onto a whole list reads the range from a view of that list" {
    try expectAppendSublistAliasCases(&.{
        .{ .dest = .whole, .src = .whole, .start = 0, .count = alias_test_len },
        .{ .dest = .whole, .src = .whole, .start = 40, .count = 8 },
        .{ .dest = .whole, .src = .{ .slice = .{ .start = 0, .len = 10 } }, .start = 2, .count = 4 },
        .{ .dest = .whole, .src = .{ .slice = .{ .start = 30, .len = 20 } }, .start = 5, .count = 6 },
        .{ .dest = .whole, .src = .{ .slice = .{ .start = 50, .len = 14 } }, .start = 0, .count = 14 },
    });
}

test "listAppendSublist onto a list shorter than its allocation reads the range from a view past its end" {
    try expectAppendSublistAliasCases(&.{
        .{ .dest = .{ .shortened = 12 }, .src = .{ .slice = .{ .start = 12, .len = 12 } }, .start = 2, .count = 2 },
        .{ .dest = .{ .shortened = 12 }, .src = .whole, .start = 10, .count = 4 },
        .{ .dest = .{ .shortened = 12 }, .src = .whole, .start = 3, .count = 4 },
    });
}

test "listPrepend basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Start with a list containing some elements
    const initial_data = [_]u8{ 2, 3, 4 };
    const list = RocList.fromSlice(u8, initial_data[0..], false, test_env.getOps());

    // Prepend an element
    const element: u8 = 1;
    const result = listPrepend(list, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), result.len());

    const elements_ptr = result.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]); // prepended element
    try std.testing.expectEqual(@as(u8, 2), elements[1]); // original first
    try std.testing.expectEqual(@as(u8, 3), elements[2]); // original second
    try std.testing.expectEqual(@as(u8, 4), elements[3]); // original third
}

test "listPrepend to empty list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for i32 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*i32, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*i32, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Start with an empty list
    const empty_list = RocList.empty();

    // Prepend an element
    const element: i32 = 42;
    const result = listPrepend(empty_list, @alignOf(i32), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(i32), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());
    defer result.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 1), result.len());
    try std.testing.expect(!result.isEmpty());

    const elements_ptr = result.elements(i32);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(i32, 42), elements[0]);
}

test "listPrepend multiple elements" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u16 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u16, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u16, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Start with a single element
    const initial_data = [_]u16{100};
    var list = RocList.fromSlice(u16, initial_data[0..], false, test_env.getOps());

    // Prepend first element
    const element1: u16 = 200;
    list = listPrepend(list, @alignOf(u16), @as(?[*]u8, @ptrCast(@constCast(&element1))), @sizeOf(u16), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());

    // Prepend second element
    const element2: u16 = 300;
    list = listPrepend(list, @alignOf(u16), @as(?[*]u8, @ptrCast(@constCast(&element2))), @sizeOf(u16), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());

    defer list.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 3), list.len());

    const elements_ptr = list.elements(u16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u16, 300), elements[0]); // last prepended (most recent)
    try std.testing.expectEqual(@as(u16, 200), elements[1]); // first prepended
    try std.testing.expectEqual(@as(u16, 100), elements[2]); // original element
}

test "listDropAt basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with multiple elements
    const data = [_]u8{ 10, 20, 30, 40, 50 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Drop element at index 2 (value 30)
    const result = listDropAt(list, @alignOf(u8), @sizeOf(u8), false, 2, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), result.len());

    const elements_ptr = result.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 10), elements[0]);
    try std.testing.expectEqual(@as(u8, 20), elements[1]);
    try std.testing.expectEqual(@as(u8, 40), elements[2]); // 30 was dropped
    try std.testing.expectEqual(@as(u8, 50), elements[3]);
}

test "listDropAt middle element from seamless slice clones before shifting" {
    const Counter = struct {
        fn inc(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }

        fn dec(ctx: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const count: *usize = @ptrCast(@alignCast(ctx.?));
            count.* += 1;
        }
    };

    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u8, data[0..], true, test_env.getOps());
    var inc_count: usize = 0;
    var dec_count: usize = 0;

    const suffix = listSublist(
        list,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        1,
        3,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );
    try std.testing.expect(suffix.isSeamlessSlice());

    const dropped = listDropAt(
        suffix,
        @alignOf(u8),
        @sizeOf(u8),
        true,
        1,
        &inc_count,
        Counter.inc,
        &dec_count,
        Counter.dec,
        .InPlace,
        test_env.getOps(),
    );
    defer dropped.decref(@alignOf(u8), @sizeOf(u8), true, &dec_count, Counter.dec, test_env.getOps());

    try std.testing.expect(!dropped.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 2), dropped.len());
    // The unique slice moves its kept elements, so only the dropped element
    // and the one outside the window are released.
    try std.testing.expectEqual(@as(usize, 0), inc_count);
    try std.testing.expectEqual(@as(usize, data.len - dropped.len()), dec_count);

    const elements = dropped.elements(u8).?[0..dropped.len()];
    try std.testing.expectEqual(@as(u8, 2), elements[0]);
    try std.testing.expectEqual(@as(u8, 4), elements[1]);
}

test "listDropAt first element" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with multiple elements
    const data = [_]i32{ 100, 200, 300 };
    const list = RocList.fromSlice(i32, data[0..], false, test_env.getOps());

    // Drop first element (index 0)
    const result = listDropAt(list, @alignOf(i32), @sizeOf(i32), false, 0, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer result.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 2), result.len());

    const elements_ptr = result.elements(i32);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(i32, 200), elements[0]); // first element was dropped
    try std.testing.expectEqual(@as(i32, 300), elements[1]);
}

test "listDropAt last element" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with multiple elements
    const data = [_]u16{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u16, data[0..], false, test_env.getOps());

    // Drop last element (index 3)
    const result = listDropAt(list, @alignOf(u16), @sizeOf(u16), false, 3, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer result.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 3), result.len());

    const elements_ptr = result.elements(u16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u16, 1), elements[0]);
    try std.testing.expectEqual(@as(u16, 2), elements[1]);
    try std.testing.expectEqual(@as(u16, 3), elements[2]); // last element (4) was dropped
}

test "listDropAt single element list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with a single element
    const data = [_]u8{42};
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Drop the only element (index 0)
    const result = listDropAt(list, @alignOf(u8), @sizeOf(u8), false, 0, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), result.len());
    try std.testing.expect(result.isEmpty());
}

test "listDropAt out of bounds" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with 3 elements
    const data = [_]i16{ 10, 20, 30 };
    const list = RocList.fromSlice(i16, data[0..], false, test_env.getOps());

    // Try to drop at index 5 (out of bounds)
    const result = listDropAt(list, @alignOf(i16), @sizeOf(i16), false, 5, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    defer result.decref(@alignOf(i16), @sizeOf(i16), false, null, rcNone, test_env.getOps());

    // Should return the original list unchanged
    try std.testing.expectEqual(@as(usize, 3), result.len());

    const elements_ptr = result.elements(i16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(i16, 10), elements[0]);
    try std.testing.expectEqual(@as(i16, 20), elements[1]);
    try std.testing.expectEqual(@as(i16, 30), elements[2]);
}

test "listReplace basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Create a list with multiple elements
    const data = [_]u8{ 10, 20, 30, 40 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Replace element at index 2 (value 30) with 99
    const new_element: u8 = 99;
    var out_element: u8 = 0;
    const result = listReplace(list, @alignOf(u8), 2, @as(?[*]u8, @ptrCast(@constCast(&new_element))), @sizeOf(u8), false, null, rcNone, null, rcNone, @as(?[*]u8, @ptrCast(&out_element)), copy_fn, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), result.len());
    try std.testing.expectEqual(@as(u8, 30), out_element); // original value

    const elements_ptr = result.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 10), elements[0]);
    try std.testing.expectEqual(@as(u8, 20), elements[1]);
    try std.testing.expectEqual(@as(u8, 99), elements[2]); // replaced value
    try std.testing.expectEqual(@as(u8, 40), elements[3]);
}

test "listSet releases displaced refcounted element after copy-on-write" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const Counters = struct {
        increments: usize = 0,
        decrements: usize = 0,

        fn incref(context: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const self: *@This() = @ptrCast(@alignCast(context orelse unreachable)); // this test passes &counters as the incref context
            self.increments += 1;
        }

        fn decref(context: ?*anyopaque, _: ?[*]u8) callconv(.c) void {
            const self: *@This() = @ptrCast(@alignCast(context orelse unreachable)); // this test passes &counters as the decref context
            self.decrements += 1;
        }
    };

    var counters = Counters{};
    const data = [_]usize{ 10, 20, 30 };
    const list = RocList.fromSlice(usize, data[0..], true, test_env.getOps());
    list.incref(1, true, test_env.getOps());

    const replacement: usize = 99;
    const result = listSet(
        list,
        @alignOf(usize),
        1,
        @ptrCast(@constCast(&replacement)),
        @sizeOf(usize),
        true,
        @ptrCast(&counters),
        &Counters.incref,
        @ptrCast(&counters),
        &Counters.decref,
        .Immutable,
        &copy_fallback,
        test_env.getOps(),
    );
    defer list.decref(@alignOf(usize), @sizeOf(usize), true, @ptrCast(&counters), &Counters.decref, test_env.getOps());
    defer result.decref(@alignOf(usize), @sizeOf(usize), true, @ptrCast(&counters), &Counters.decref, test_env.getOps());

    try std.testing.expect(result.bytes != list.bytes);
    try std.testing.expectEqual(@as(usize, data.len), counters.increments);
    try std.testing.expectEqual(@as(usize, 1), counters.decrements);
    try std.testing.expectEqual(replacement, result.elements(usize).?[1]);
}

test "listReplace first element" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for i32 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*i32, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*i32, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Create a list with multiple elements
    const data = [_]i32{ 100, 200, 300 };
    const list = RocList.fromSlice(i32, data[0..], false, test_env.getOps());

    // Replace first element (index 0)
    const new_element: i32 = -999;
    var out_element: i32 = 0;
    const result = listReplace(list, @alignOf(i32), 0, @as(?[*]u8, @ptrCast(@constCast(&new_element))), @sizeOf(i32), false, null, rcNone, null, rcNone, @as(?[*]u8, @ptrCast(&out_element)), copy_fn, test_env.getOps());
    defer result.decref(@alignOf(i32), @sizeOf(i32), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 3), result.len());
    try std.testing.expectEqual(@as(i32, 100), out_element); // original value

    const elements_ptr = result.elements(i32);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(i32, -999), elements[0]); // replaced value
    try std.testing.expectEqual(@as(i32, 200), elements[1]);
    try std.testing.expectEqual(@as(i32, 300), elements[2]);
}

test "listReplace last element" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u16 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u16, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u16, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Create a list with multiple elements
    const data = [_]u16{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u16, data[0..], false, test_env.getOps());

    // Replace last element (index 3)
    const new_element: u16 = 9999;
    var out_element: u16 = 0;
    const result = listReplace(list, @alignOf(u16), 3, @as(?[*]u8, @ptrCast(@constCast(&new_element))), @sizeOf(u16), false, null, rcNone, null, rcNone, @as(?[*]u8, @ptrCast(&out_element)), copy_fn, test_env.getOps());
    defer result.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), result.len());
    try std.testing.expectEqual(@as(u16, 4), out_element); // original value

    const elements_ptr = result.elements(u16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u16, 1), elements[0]);
    try std.testing.expectEqual(@as(u16, 2), elements[1]);
    try std.testing.expectEqual(@as(u16, 3), elements[2]);
    try std.testing.expectEqual(@as(u16, 9999), elements[3]); // replaced value
}

test "listReplace single element list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Create a list with a single element
    const data = [_]u8{42};
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Replace the only element (index 0)
    const new_element: u8 = 84;
    var out_element: u8 = 0;
    const result = listReplace(list, @alignOf(u8), 0, @as(?[*]u8, @ptrCast(@constCast(&new_element))), @sizeOf(u8), false, null, rcNone, null, rcNone, @as(?[*]u8, @ptrCast(&out_element)), copy_fn, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 1), result.len());
    try std.testing.expectEqual(@as(u8, 42), out_element); // original value

    const elements_ptr = result.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 84), elements[0]); // replaced value
}
// Regression: prior to threading element_width through CopyFn, listReplace via
// the dev wrappers cast a 3-arg copy_fallback into a 2-arg pointer, leaving
// `width` to read garbage from an unpopulated argument register. Wide element
// types (records, anything reaching the copy_fallback branch in
// selectCopyFallbackFn) were silently corrupted. This test exercises that path
// end-to-end through listReplace + copy_fallback with a wide element to verify
// the contents are preserved.
test "listReplace with wide element through copy_fallback" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const Elem = [3]u64; // 24-byte element type—must use copy_fallback (not a specialized helper)
    const elem_align: u32 = @alignOf(Elem);
    const elem_width: usize = @sizeOf(Elem);

    const initial = [_]Elem{ .{ 1, 2, 3 }, .{ 4, 5, 6 }, .{ 7, 8, 9 } };
    const list = RocList.fromSlice(Elem, initial[0..], false, test_env.getOps());

    var out_element: Elem = .{ 0, 0, 0 };
    const new_element: Elem = .{ 100, 200, 300 };

    const result = listReplace(
        list,
        elem_align,
        1, // index
        @as(?[*]u8, @ptrCast(@constCast(&new_element))),
        elem_width,
        false,
        null,
        rcNone,
        null,
        rcNone,
        @as(?[*]u8, @ptrCast(&out_element)),
        &copy_fallback,
        test_env.getOps(),
    );
    defer result.decref(elem_align, elem_width, false, null, rcNone, test_env.getOps());

    // Old element should be fully copied out (all three u64s)
    try std.testing.expectEqual(@as(u64, 4), out_element[0]);
    try std.testing.expectEqual(@as(u64, 5), out_element[1]);
    try std.testing.expectEqual(@as(u64, 6), out_element[2]);

    // New element should be fully copied in (all three u64s)
    const elements_ptr = result.elements(Elem);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u64, 1), elements[0][0]);
    try std.testing.expectEqual(@as(u64, 100), elements[1][0]);
    try std.testing.expectEqual(@as(u64, 200), elements[1][1]);
    try std.testing.expectEqual(@as(u64, 300), elements[1][2]);
    try std.testing.expectEqual(@as(u64, 7), elements[2][0]);
}

test "edge case: listConcat with empty lists" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const empty1 = RocList.empty();
    const empty2 = RocList.empty();

    const result = listConcat(empty1, empty2, 1, 1, false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), result.len());
    try std.testing.expect(result.isEmpty());
}

test "edge case: listConcat one empty one non-empty" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const empty_list = RocList.empty();
    const data = [_]u8{ 1, 2, 3 };
    const non_empty = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Empty + non-empty
    const result1 = listConcat(empty_list, non_empty, 1, 1, false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer result1.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 3), result1.len());

    // Non-empty + empty
    const empty2 = RocList.empty();
    const non_empty2 = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const result2 = listConcat(non_empty2, empty2, 1, 1, false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());
    defer result2.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 3), result2.len());
}

test "edge case: listSublist entire list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]i16{ 10, 20, 30 };
    const list = RocList.fromSlice(i16, data[0..], false, test_env.getOps());

    // Extract entire list as sublist
    const sublist = listSublist(list, @alignOf(i16), @sizeOf(i16), false, 0, 3, null, rcNone, .Immutable, test_env.getOps());
    defer sublist.decref(@alignOf(i16), @sizeOf(i16), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 3), sublist.len());

    const elements_ptr = sublist.elements(i16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..sublist.len()];
    try std.testing.expectEqual(@as(i16, 10), elements[0]);
    try std.testing.expectEqual(@as(i16, 20), elements[1]);
    try std.testing.expectEqual(@as(i16, 30), elements[2]);
}

test "listSublist transfers ownership from a non-unique source to the returned slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    list.incref(1, false, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    const sublist = listSublist(list, @alignOf(u8), @sizeOf(u8), false, 1, 2, null, rcNone, .Immutable, test_env.getOps());
    try std.testing.expect(sublist.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    sublist.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "edge case: listPrepend to large list" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Create a larger list
    var large_data: [100]u8 = undefined;
    for (large_data[0..], 0..) |*elem, i| {
        elem.* = @as(u8, @intCast(i % 256));
    }
    const list = RocList.fromSlice(u8, large_data[0..], false, test_env.getOps());

    // Prepend an element
    const element: u8 = 255;
    const result = listPrepend(list, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 101), result.len());

    const elements_ptr = result.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 255), elements[0]); // prepended element
    try std.testing.expectEqual(@as(u8, 0), elements[1]); // original first element
    try std.testing.expectEqual(@as(u8, 1), elements[2]); // original second element
}

test "edge case: listWithCapacity zero capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = listWithCapacity(0, @alignOf(u32), @sizeOf(u32), false, null, rcNone, test_env.getOps());
    defer list.decref(@alignOf(u32), @sizeOf(u32), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), list.len());
    try std.testing.expect(list.isEmpty());
}

test "edge case: RocList equality with different capacities" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create two lists with same content but different capacities
    const data = [_]u8{ 1, 2, 3 };
    const list1 = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    defer list1.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Create list with larger capacity
    var list2 = listWithCapacity(10, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    // Manually set the same content
    list2.length = 3;
    if (list2.bytes) |bytes| {
        for (data, 0..) |val, i| {
            bytes[i] = val;
        }
    }
    defer list2.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Should be equal despite different capacities
    try std.testing.expect(testBytesEqual(list1, list2));
    try std.testing.expect(testBytesEqual(list2, list1));
}

test "seamless slice: seamlessSliceMask functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Regular list should have mask of all zeros
    const data = [_]u8{ 1, 2, 3 };
    const regular_list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    defer regular_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), regular_list.seamlessSliceMask());

    // Empty list should have mask of all zeros
    const empty_list = RocList.empty();
    defer empty_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 0), empty_list.seamlessSliceMask());
}

test "seamless slice: low-bit encoding matches RocStr convention" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const alloc_ptr: [*]u8 = @ptrFromInt(0x1000);

    const owned_list = RocList{
        .bytes = alloc_ptr,
        .length = 4,
        .capacity_or_alloc_ptr = RocList.encodeCapacity(8),
    };
    try std.testing.expect(!owned_list.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 8), owned_list.getCapacity());

    const slice_list = RocList{
        .bytes = alloc_ptr + 2,
        .length = 2,
        .capacity_or_alloc_ptr = RocList.encodeSliceAllocationPtr(alloc_ptr),
    };
    try std.testing.expect(slice_list.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 2), slice_list.getCapacity());
    try std.testing.expectEqual(@intFromPtr(alloc_ptr), @intFromPtr(slice_list.getAllocationDataPtr(test_env.getOps()).?));
}

test "seamless slice: manual creation and detection" {
    // Test creating a seamless slice manually by setting the low bit
    var seamless_list = RocList{
        .bytes = null,
        .length = 0,
        .capacity_or_alloc_ptr = SEAMLESS_SLICE_TAG,
    };

    try std.testing.expect(seamless_list.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, std.math.maxInt(usize)), seamless_list.seamlessSliceMask());
}

test "complex reference counting: clone behavior" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 5, 10, 15 };
    const original_list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Clone should create a new independent copy
    const cloned_list = listClone(original_list, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, test_env.getOps());
    defer cloned_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Cloned list should be unique and have same content
    try std.testing.expect(cloned_list.isUnique(test_env.getOps()));
    try std.testing.expect(testBytesEqual(cloned_list, original_list));
}

test "complex reference counting: empty list operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const empty_list = RocList.empty();
    defer empty_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Empty lists should handle basic operations gracefully
    try std.testing.expect(empty_list.isUnique(test_env.getOps()));
    try std.testing.expect(empty_list.isEmpty());
    try std.testing.expectEqual(@as(usize, 0), empty_list.len());
}

test "listReplaceInPlace basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Create a list with multiple elements
    const data = [_]u8{ 10, 20, 30, 40 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Replace element at index 2 (value 30) with 99
    const new_element: u8 = 99;
    var out_element: u8 = 0;
    const result = listReplaceInPlace(list, 2, @as(?[*]u8, @ptrCast(@constCast(&new_element))), @sizeOf(u8), @as(?[*]u8, @ptrCast(&out_element)), copy_fn, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 4), result.len());
    try std.testing.expectEqual(@as(u8, 30), out_element); // original value

    const elements_ptr = result.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 10), elements[0]);
    try std.testing.expectEqual(@as(u8, 20), elements[1]);
    try std.testing.expectEqual(@as(u8, 99), elements[2]); // replaced value
    try std.testing.expectEqual(@as(u8, 40), elements[3]);
}

test "listReplaceInPlace vs listReplace comparison" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    const data = [_]u8{ 1, 2, 3, 4, 5 };

    // Test listReplaceInPlace
    const list1 = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const new_element1: u8 = 99;
    var out_element1: u8 = 0;
    const result1 = listReplaceInPlace(list1, 2, @as(?[*]u8, @ptrCast(@constCast(&new_element1))), @sizeOf(u8), @as(?[*]u8, @ptrCast(&out_element1)), copy_fn, test_env.getOps());
    defer result1.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Test listReplace with same parameters
    const list2 = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const new_element2: u8 = 99;
    var out_element2: u8 = 0;
    const result2 = listReplace(list2, @alignOf(u8), 2, @as(?[*]u8, @ptrCast(@constCast(&new_element2))), @sizeOf(u8), false, null, rcNone, null, rcNone, @as(?[*]u8, @ptrCast(&out_element2)), copy_fn, test_env.getOps());
    defer result2.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Both should produce the same result
    try std.testing.expect(testBytesEqual(result1, result2));
    try std.testing.expectEqual(out_element1, out_element2);
}

test "listIncref and listDecref public functions" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 10, 20, 30 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Should be unique initially
    try std.testing.expect(list.isUnique(test_env.getOps()));

    // Use public listIncref function
    listIncref(list, 1, false, test_env.getOps());

    // Should no longer be unique
    try std.testing.expect(!list.isUnique(test_env.getOps()));

    // Use public listDecref function
    listDecref(list, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Should be unique again
    try std.testing.expect(list.isUnique(test_env.getOps()));

    // Final cleanup
    listDecref(list, @alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
}

test "integration: prepend then drop operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Start with a basic list
    const initial_data = [_]u8{ 5, 10, 15 };
    var list = RocList.fromSlice(u8, initial_data[0..], false, test_env.getOps());

    // Prepend multiple elements
    const element1: u8 = 1;
    list = listPrepend(list, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element1))), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());

    const element2: u8 = 2;
    list = listPrepend(list, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element2))), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, copy_fn, test_env.getOps());

    // Now we should have [2, 1, 5, 10, 15]
    try std.testing.expectEqual(@as(usize, 5), list.len());

    // Drop the middle element (index 2, value 5)
    list = listDropAt(list, @alignOf(u8), @sizeOf(u8), false, 2, null, rcNone, null, rcNone, .Immutable, test_env.getOps());

    // Now we should have [2, 1, 10, 15]
    try std.testing.expectEqual(@as(usize, 4), list.len());

    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const elements_ptr = list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u8, 2), elements[0]);
    try std.testing.expectEqual(@as(u8, 1), elements[1]);
    try std.testing.expectEqual(@as(u8, 10), elements[2]);
    try std.testing.expectEqual(@as(u8, 15), elements[3]);
}

test "integration: concat then sublist operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create two lists to concatenate
    const data1 = [_]i16{ 100, 200 };
    const list1 = RocList.fromSlice(i16, data1[0..], false, test_env.getOps());

    const data2 = [_]i16{ 300, 400, 500 };
    const list2 = RocList.fromSlice(i16, data2[0..], false, test_env.getOps());

    // Concatenate them
    const concatenated = listConcat(list1, list2, @alignOf(i16), @sizeOf(i16), false, null, rcNone, null, rcNone, .Immutable, .Immutable, test_env.getOps());

    // Should have [100, 200, 300, 400, 500]
    try std.testing.expectEqual(@as(usize, 5), concatenated.len());

    // Extract a sublist from the middle
    const sublist = listSublist(concatenated, @alignOf(i16), @sizeOf(i16), false, 1, 3, null, rcNone, .Immutable, test_env.getOps());
    defer sublist.decref(@alignOf(i16), @sizeOf(i16), false, null, rcNone, test_env.getOps());

    // Should have [200, 300, 400]
    try std.testing.expectEqual(@as(usize, 3), sublist.len());

    const elements_ptr = sublist.elements(i16);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..sublist.len()];
    try std.testing.expectEqual(@as(i16, 200), elements[0]);
    try std.testing.expectEqual(@as(i16, 300), elements[1]);
    try std.testing.expectEqual(@as(i16, 400), elements[2]);
}

test "integration: replace then swap operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u32 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u32, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u32, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    // Start with a list
    const data = [_]u32{ 10, 20, 30, 40 };
    var list = RocList.fromSlice(u32, data[0..], false, test_env.getOps());

    // Replace element at index 1 (20 -> 99)
    const new_element: u32 = 99;
    var out_element: u32 = 0;
    list = listReplace(list, @alignOf(u32), 1, @as(?[*]u8, @ptrCast(@constCast(&new_element))), @sizeOf(u32), false, null, rcNone, null, rcNone, @as(?[*]u8, @ptrCast(&out_element)), copy_fn, test_env.getOps());

    try std.testing.expectEqual(@as(u32, 20), out_element);

    // Now we should have [10, 99, 30, 40]
    // Swap elements at indices 0 and 2 (10 <-> 30)
    list = listSwap(list, @alignOf(u32), @sizeOf(u32), 0, 2, false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, copy_fn, test_env.getOps());

    defer list.decref(@alignOf(u32), @sizeOf(u32), false, null, rcNone, test_env.getOps());

    // Now we should have [30, 99, 10, 40]
    try std.testing.expectEqual(@as(usize, 4), list.len());

    const elements_ptr = list.elements(u32);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u32, 30), elements[0]); // swapped from index 2
    try std.testing.expectEqual(@as(u32, 99), elements[1]); // replaced value
    try std.testing.expectEqual(@as(u32, 10), elements[2]); // swapped from index 0
    try std.testing.expectEqual(@as(u32, 40), elements[3]); // unchanged
}

test "memory management: capacity boundary conditions" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with exact capacity
    const exact_capacity: usize = 10;
    var list = listWithCapacity(exact_capacity, @alignOf(u32), @sizeOf(u32), false, null, rcNone, test_env.getOps());

    try std.testing.expect(list.getCapacity() >= exact_capacity);
    try std.testing.expectEqual(@as(usize, 0), list.len());

    // Use listReserve to ensure we have exactly the capacity we want
    list = listReserve(list, @alignOf(u32), exact_capacity, @sizeOf(u32), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    defer list.decref(@alignOf(u32), @sizeOf(u32), false, null, rcNone, test_env.getOps());

    // Verify capacity management functions work correctly
    const initial_capacity = list.getCapacity();
    try std.testing.expect(initial_capacity >= exact_capacity);
}

test "memory management: release excess capacity edge cases" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Create a list with minimal data but large capacity
    const data = [_]u8{42};
    const small_list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Reserve much more capacity than needed
    const oversized_list = listReserve(small_list, @alignOf(u8), 1000, @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 1), oversized_list.len());
    try std.testing.expect(oversized_list.getCapacity() >= 1000);

    // Release excess capacity
    const trimmed_list = listReleaseExcessCapacity(oversized_list, @alignOf(u8), @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    defer trimmed_list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Should maintain content but reduce capacity
    try std.testing.expectEqual(@as(usize, 1), trimmed_list.len());
    try std.testing.expect(trimmed_list.getCapacity() < 1000);
    try std.testing.expect(trimmed_list.getCapacity() >= trimmed_list.len());

    // Verify content is preserved
    const elements_ptr = trimmed_list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..trimmed_list.len()];
    try std.testing.expectEqual(@as(u8, 42), elements[0]);
}

test "boundary conditions: swap with identical indices" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Copy function for u8 elements
    const copy_fn = struct {
        fn copy(dest: ?[*]u8, src: ?[*]u8, _: usize) callconv(.c) void {
            if (dest != null and src != null) {
                const dest_ptr = @as(*u8, @ptrCast(@alignCast(dest)));
                const src_ptr = @as(*u8, @ptrCast(@alignCast(src)));
                dest_ptr.* = src_ptr.*;
            }
        }
    }.copy;

    const data = [_]u8{ 10, 20, 30, 40 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Swap element with itself (index 2 with index 2)
    const swapped = listSwap(list, @alignOf(u8), @sizeOf(u8), 2, 2, false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, copy_fn, test_env.getOps());
    defer swapped.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Should be unchanged
    try std.testing.expectEqual(@as(usize, 4), swapped.len());
    const elements_ptr = swapped.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..swapped.len()];

    for (data, 0..) |expected, i| {
        try std.testing.expectEqual(expected, elements[i]);
    }
}

test "memory management: multiple reserve operations" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Start with a small list
    const data = [_]u8{ 1, 2 };
    var list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());

    // Reserve capacity multiple times, each time increasing
    list = listReserve(list, @alignOf(u8), 10, @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    try std.testing.expect(list.getCapacity() >= 12); // 2 existing + 10 spare

    list = listReserve(list, @alignOf(u8), 20, @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    try std.testing.expect(list.getCapacity() >= 22); // 2 existing + 20 spare

    list = listReserve(list, @alignOf(u8), 5, @sizeOf(u8), false, null, rcNone, null, rcNone, utils.UpdateMode.Immutable, test_env.getOps());
    // Should not decrease capacity, so still >= 22
    try std.testing.expect(list.getCapacity() >= 22);

    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    // Verify content is preserved through all operations
    try std.testing.expectEqual(@as(usize, 2), list.len());
    const elements_ptr = list.elements(u8);
    try std.testing.expect(elements_ptr != null);
    const elements = elements_ptr.?[0..list.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]);
    try std.testing.expectEqual(@as(u8, 2), elements[1]);
}

test "RocList single-thread incref pairs with single-thread decref" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, ([_]u8{ 1, 2, 3 })[0..], false, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    list.increfWithAtomicity(1, false, .single_thread, test_env.getOps());
    try std.testing.expect(!list.isUnique(test_env.getOps()));

    utils.decref(list.getAllocationDataPtr(test_env.getOps()), list.capacity_or_alloc_ptr, @alignOf(u8), false, .single_thread, test_env.getOps());
    try std.testing.expect(list.isUnique(test_env.getOps()));
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    utils.decref(list.getAllocationDataPtr(test_env.getOps()), list.capacity_or_alloc_ptr, @alignOf(u8), false, .single_thread, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "listSublist InPlace shrinks the unique allocation without a uniqueness check" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3, 4, 5 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const original_bytes = list.bytes;

    const sublist = listSublist(list, @alignOf(u8), @sizeOf(u8), false, 0, 3, null, rcNone, .InPlace, test_env.getOps());
    defer sublist.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(original_bytes, sublist.bytes);
    try std.testing.expect(!sublist.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 3), sublist.len());
    const elements = sublist.elements(u8).?[0..sublist.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]);
    try std.testing.expectEqual(@as(u8, 2), elements[1]);
    try std.testing.expectEqual(@as(u8, 3), elements[2]);
}

test "listPrepend InPlace reuses the unique allocation without a uniqueness check" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 2, 3, 4 };
    var list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    list = listReserve(list, @alignOf(u8), 1, @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
    const original_bytes = list.bytes;

    const element: u8 = 1;
    const result = listPrepend(list, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u8), false, null, rcNone, null, rcNone, .InPlace, &copy_fallback, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(original_bytes, result.bytes);
    try std.testing.expectEqual(@as(usize, 4), result.len());
    const elements = result.elements(u8).?[0..result.len()];
    try std.testing.expectEqual(@as(u8, 1), elements[0]);
    try std.testing.expectEqual(@as(u8, 2), elements[1]);
    try std.testing.expectEqual(@as(u8, 3), elements[2]);
    try std.testing.expectEqual(@as(u8, 4), elements[3]);
}

test "listPrepend Immutable copies a shared allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 2, 3, 4 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const original_bytes = list.bytes;

    // Hold a second reference so the checked path must copy.
    list.incref(1, false, test_env.getOps());

    const element: u8 = 1;
    const result = listPrepend(list, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, &copy_fallback, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(result.bytes != original_bytes);
    try std.testing.expectEqual(@as(usize, 4), result.len());
    const shared_elements = list.elements(u8).?[0..list.len()];
    try std.testing.expectEqual(@as(u8, 2), shared_elements[0]);
}

test "listPrepend writes into the open slot before a unique seamless slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u16{ 10, 20, 30, 40 };
    var list = RocList.fromSlice(u16, data[0..], false, test_env.getOps());
    const alloc_ptr = list.bytes;

    // Repeatedly pop the front and push a new front, as a stack would.
    var i: u16 = 0;
    while (i < 100) : (i += 1) {
        list = listDropAt(list, @alignOf(u16), @sizeOf(u16), false, 0, null, rcNone, null, rcNone, .Immutable, test_env.getOps());
        try std.testing.expect(list.isSeamlessSlice());
        const element: u16 = i;
        list = listPrepend(list, @alignOf(u16), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u16), false, null, rcNone, null, rcNone, .Immutable, &copy_fallback, test_env.getOps());
        try std.testing.expectEqual(alloc_ptr, list.bytes);
        try std.testing.expectEqual(@as(usize, 4), list.len());
    }
    defer list.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    const elements = list.elements(u16).?[0..list.len()];
    try std.testing.expectEqual(@as(u16, 99), elements[0]);
    try std.testing.expectEqual(@as(u16, 20), elements[1]);
    try std.testing.expectEqual(@as(u16, 30), elements[2]);
    try std.testing.expectEqual(@as(u16, 40), elements[3]);
}

test "listPrepend into a unique seamless slice releases the overwritten refcounted element" {
    const Counter = struct {
        fn dec(ctx: ?*anyopaque, elem: ?[*]u8) callconv(.c) void {
            const seen: *std.ArrayList(u8) = @ptrCast(@alignCast(ctx.?));
            seen.appendAssumeCapacity(elem.?[0]);
        }
    };

    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var decremented: std.ArrayList(u8) = .empty;
    defer decremented.deinit(std.testing.allocator);
    // Counter.dec runs as a C callback and cannot report allocation failure.
    try decremented.ensureTotalCapacity(std.testing.allocator, 8);

    const data = [_]u8{ 1, 2, 3 };
    const list = RocList.fromSlice(u8, data[0..], true, test_env.getOps());
    const alloc_ptr = list.bytes;

    const slice = listDropAt(list, @alignOf(u8), @sizeOf(u8), true, 0, null, rcNone, &decremented, Counter.dec, .Immutable, test_env.getOps());
    try std.testing.expect(slice.isSeamlessSlice());
    try std.testing.expectEqual(@as(usize, 0), decremented.items.len);

    const element: u8 = 9;
    const result = listPrepend(slice, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u8), true, null, rcNone, &decremented, Counter.dec, .Immutable, &copy_fallback, test_env.getOps());
    try std.testing.expectEqual(alloc_ptr, result.bytes);
    try std.testing.expectEqualSlices(u8, &.{1}, decremented.items);

    result.decref(@alignOf(u8), @sizeOf(u8), true, &decremented, Counter.dec, test_env.getOps());
    try std.testing.expectEqualSlices(u8, &.{ 1, 9, 2, 3 }, decremented.items);
}

test "listPrepend copies a shared seamless slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u8{ 1, 2, 3 };
    const list = RocList.fromSlice(u8, data[0..], false, test_env.getOps());
    const slice = listDropAt(list, @alignOf(u8), @sizeOf(u8), false, 0, null, rcNone, null, rcNone, .Immutable, test_env.getOps());

    // Hold a second reference so the front slot is not the slice's to reuse.
    slice.incref(1, false, test_env.getOps());
    defer slice.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    const element: u8 = 9;
    const result = listPrepend(slice, @alignOf(u8), @as(?[*]u8, @ptrCast(@constCast(&element))), @sizeOf(u8), false, null, rcNone, null, rcNone, .Immutable, &copy_fallback, test_env.getOps());
    defer result.decref(@alignOf(u8), @sizeOf(u8), false, null, rcNone, test_env.getOps());

    try std.testing.expect(!result.isSeamlessSlice());
    try std.testing.expectEqualSlices(u8, &.{ 9, 2, 3 }, result.elements(u8).?[0..result.len()]);
    try std.testing.expectEqual(@as(u8, 1), (slice.bytes.? - 1)[0]);
}

test "listReverse InPlace reverses the unique allocation without a uniqueness check" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u16{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u16, data[0..], false, test_env.getOps());
    const original_bytes = list.bytes;

    const result = listReverse(list, @alignOf(u16), @sizeOf(u16), false, null, rcNone, null, rcNone, .InPlace, &copy_fallback, test_env.getOps());
    defer result.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    try std.testing.expectEqual(original_bytes, result.bytes);
    const elements = result.elements(u16).?[0..result.len()];
    try std.testing.expectEqual(@as(u16, 4), elements[0]);
    try std.testing.expectEqual(@as(u16, 3), elements[1]);
    try std.testing.expectEqual(@as(u16, 2), elements[2]);
    try std.testing.expectEqual(@as(u16, 1), elements[3]);
}

test "listReverse Immutable copies a shared allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data = [_]u16{ 1, 2, 3, 4 };
    const list = RocList.fromSlice(u16, data[0..], false, test_env.getOps());
    const original_bytes = list.bytes;

    // Hold a second reference so the checked path must copy.
    list.incref(1, false, test_env.getOps());

    const result = listReverse(list, @alignOf(u16), @sizeOf(u16), false, null, rcNone, null, rcNone, .Immutable, &copy_fallback, test_env.getOps());
    defer result.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());
    defer list.decref(@alignOf(u16), @sizeOf(u16), false, null, rcNone, test_env.getOps());

    try std.testing.expect(result.bytes != original_bytes);
    const reversed = result.elements(u16).?[0..result.len()];
    try std.testing.expectEqual(@as(u16, 4), reversed[0]);
    try std.testing.expectEqual(@as(u16, 1), reversed[3]);
    const original = list.elements(u16).?[0..list.len()];
    try std.testing.expectEqual(@as(u16, 1), original[0]);
    try std.testing.expectEqual(@as(u16, 4), original[3]);
}
