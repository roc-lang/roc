//! Builtin string operations and data structures for the Roc runtime.
//!
//! This module provides the core implementation of Roc's Str type, including
//! operations for string manipulation, Unicode handling, formatting, and
//! memory management. It defines the RocStr structure and associated functions
//! that are called from compiled Roc code to handle string operations efficiently.
const std = @import("std");
const builtin = @import("builtin");

const RocList = @import("list.zig").RocList;
const RocOps = @import("host_abi.zig").RocOps;
const UpdateMode = @import("utils.zig").UpdateMode;
const TestEnv = @import("utils.zig").TestEnv;

const utils = @import("utils.zig");
const compiler_rt_128 = @import("compiler_rt_128.zig");
const parse_float = @import("vendor_parse_float");
const ascii = std.ascii;
const mem = std.mem;
const unicode = std.unicode;
const testing = std.testing;
const rcNone = @import("utils.zig").rcNone;
const utf8 = @import("utf8.zig");

const InPlace = enum(u8) {
    InPlace,
    Clone,
};

const MASK_ISIZE: isize = std.math.minInt(isize);
const SMALL_STR_BIT: usize = @as(usize, @bitCast(MASK_ISIZE));
const SEAMLESS_SLICE_TAG = @import("list.zig").SEAMLESS_SLICE_TAG;

/// TODO
pub const SMALL_STR_MAX_LENGTH = SMALL_STRING_SIZE - 1;

const SMALL_STRING_SIZE = @sizeOf(RocStr);

/// Runtime representation of Roc's Str value.
///
/// Small strings store their bytes inline across the full struct and mark the
/// final byte with the high bit. Big strings keep `bytes` as a directly
/// dereferenceable pointer. We deliberately do not tag `bytes`: string
/// operations, hosts, glue, and object relocations all need the byte pointer to
/// be usable as-is, and masking it on every read would put tag handling in the
/// hottest path. Slice tagging lives in `capacity_or_alloc_ptr` instead, which is
/// only inspected by capacity and reference-counting operations.
///
/// Big-string capacities are shifted left by one to keep the low bit available
/// for slice tagging. That makes the maximum representable capacity the maximum
/// signed pointer-sized integer: about 2 GiB on 32-bit targets and 8 EiB on
/// 64-bit targets.
pub const RocStr = extern struct {
    bytes: ?[*]u8,
    // For big strs, contains the capacity shifted left by one.
    // For seamless slices contains the pointer to the original allocation, tagged with 1.
    // This pointer is to the first character of the original string.
    capacity_or_alloc_ptr: usize,
    length: usize,

    pub const alignment = @alignOf(usize);

    /// Number of pointer-sized words in a RocStr's in-memory layout. The layout
    /// is target-width parameterized: its byte size is `word_count` times the
    /// target pointer width. Sites that build a RocStr for a target of a
    /// different width than the host multiply this by the target word size.
    pub const word_count = 3;

    /// The high bit of a RocStr's final byte marks the small-string
    /// representation. The low seven bits of that byte hold the small-string
    /// length.
    pub const small_str_flag: u8 = 0b1000_0000;

    /// Big-string capacities are stored shifted left by this many bits so the
    /// low bit stays free for the seamless-slice tag.
    pub const capacity_shift = 1;

    /// The low seven bits of a small RocStr's final byte: its length.
    pub const small_str_len_mask: u8 = ~small_str_flag;

    /// Byte offset of `field` in a RocStr laid out for a target whose words are
    /// `target_word_size` bytes.
    pub fn targetFieldOffset(comptime field: std.meta.FieldEnum(RocStr), target_word_size: u32) u32 {
        return utils.targetWordOffset(@offsetOf(RocStr, @tagName(field)), target_word_size);
    }

    /// Byte offset of the final byte (the small-string flag byte) of a RocStr
    /// laid out for a target whose words are `target_word_size` bytes.
    pub fn targetFlagByteOffset(target_word_size: u32) u32 {
        return word_count * target_word_size - 1;
    }

    /// The small-string flag as a bit of the `length` word, on a little-endian
    /// target whose words are `target_word_size` bytes. The flag byte is the
    /// final byte of the layout, which is the high byte of `length`.
    pub fn targetSmallStrBit(target_word_size: u32) u64 {
        return @as(u64, small_str_flag) << @intCast(target_word_size * 8 - 8);
    }

    comptime {
        std.debug.assert(word_count * @sizeOf(usize) == @sizeOf(RocStr));
        std.debug.assert(SMALL_STR_BIT == @as(usize, small_str_flag) << (@bitSizeOf(usize) - 8));
        std.debug.assert(SMALL_STR_BIT == targetSmallStrBit(@sizeOf(usize)));
        // The flag byte is the high byte of `length`, so `length` must be the final word.
        std.debug.assert(@offsetOf(RocStr, "length") + @sizeOf(usize) == @sizeOf(RocStr));
        std.debug.assert(targetFieldOffset(.length, @sizeOf(usize)) == @offsetOf(RocStr, "length"));
        std.debug.assert(targetFieldOffset(.capacity_or_alloc_ptr, @sizeOf(usize)) == @offsetOf(RocStr, "capacity_or_alloc_ptr"));
        std.debug.assert(targetFieldOffset(.bytes, @sizeOf(usize)) == @offsetOf(RocStr, "bytes"));
    }

    pub inline fn empty() RocStr {
        return RocStr{
            .bytes = null,
            .capacity_or_alloc_ptr = 0,
            .length = SMALL_STR_BIT,
        };
    }

    fn encodeCapacityGeneric(comptime T: type, capacity: T) T {
        return capacity << capacity_shift;
    }

    pub inline fn encodeCapacity(capacity: usize) usize {
        return encodeCapacityGeneric(usize, capacity);
    }

    /// Encode a big-string capacity for a target whose pointer width may differ
    /// from the host's. Applies the same shift as the host-width
    /// `encodeCapacity`, but on a `u64` so it can hold any target word's value.
    pub fn encodeCapacityForWidth(capacity: u64) u64 {
        return encodeCapacityGeneric(u64, capacity);
    }

    /// Decode a big-string capacity word read from a target whose pointer
    /// width may differ from the host's.
    pub fn decodeCapacityForWidth(encoded: u64) u64 {
        return encoded >> capacity_shift;
    }

    pub inline fn decodeCapacity(encoded: usize) usize {
        return encoded >> capacity_shift;
    }

    /// The final byte of a small RocStr: the small-string flag OR'd with the
    /// small-string length. Target-width independent, since the flag and length
    /// always live in the layout's final byte.
    pub fn smallStrFlagByte(length: usize) u8 {
        return @as(u8, @intCast(length)) | small_str_flag;
    }

    /// Recover the small-string length from a RocStr's final byte.
    pub fn smallStrLenFromFlagByte(byte: u8) u8 {
        return byte & small_str_len_mask;
    }

    pub inline fn encodeSliceAllocationPtr(ptr: [*]u8) usize {
        return @intFromPtr(ptr) | SEAMLESS_SLICE_TAG;
    }

    pub inline fn decodeSliceAllocationPtr(encoded: usize) usize {
        return encoded & ~SEAMLESS_SLICE_TAG;
    }

    // This clones the pointed-to bytes if they won't fit in a
    // small string, and returns a (pointer, len) tuple which points to them.
    pub fn init(
        bytes_ptr: [*]const u8,
        length: usize,
        roc_ops: *RocOps,
    ) RocStr {
        var result = RocStr.allocate(length, roc_ops);
        @memcpy(result.asU8ptrMut()[0..length], bytes_ptr[0..length]);

        return result;
    }

    // This requires that the list is non-null.
    // It also requires that start and count define a slice that does not go outside the bounds of the list.
    pub fn fromSubListUnsafe(list: RocList, start: usize, count: usize, update_mode: UpdateMode, roc_ops: *RocOps) RocStr {
        const start_byte = @as([*]u8, @ptrCast(list.bytes)) + start;
        if (list.isSeamlessSlice()) {
            const list_alloc_ptr = list.getAllocationDataPtr(roc_ops) orelse return RocStr.empty();
            return RocStr{
                .bytes = start_byte,
                .capacity_or_alloc_ptr = encodeSliceAllocationPtr(list_alloc_ptr),
                .length = count,
            };
        } else if (start == 0 and list.canReuseAllocation(update_mode, roc_ops)) {
            // Rare case, we can take over the original list.
            return RocStr{
                .bytes = start_byte,
                .capacity_or_alloc_ptr = list.capacity_or_alloc_ptr, // RocStr and RocList share owned capacity encoding.
                .length = count,
            };
        } else {
            // Create seamless slice pointing to the list.
            return RocStr{
                .bytes = start_byte,
                .capacity_or_alloc_ptr = encodeSliceAllocationPtr(list.bytes orelse return RocStr.empty()),
                .length = count,
            };
        }
    }

    pub fn isSeamlessSlice(self: RocStr) bool {
        return !self.isSmallStr() and (self.capacity_or_alloc_ptr & SEAMLESS_SLICE_TAG) == SEAMLESS_SLICE_TAG;
    }

    pub fn fromSlice(
        slice: []const u8,
        roc_ops: *RocOps,
    ) RocStr {
        return RocStr.init(slice.ptr, slice.len, roc_ops);
    }

    /// Create a small string from a slice. The slice must fit in a small string
    /// (length < SMALL_STRING_SIZE). This does not require roc_ops since small
    /// strings are stored inline and don't need heap allocation.
    /// Asserts in debug mode if the slice is too large.
    pub fn fromSliceSmall(slice: []const u8) RocStr {
        std.debug.assert(slice.len < SMALL_STRING_SIZE);
        var result = RocStr.empty();
        @memcpy(result.asU8ptrMut()[0..slice.len], slice);
        result.asU8ptrMut()[@sizeOf(RocStr) - 1] = smallStrFlagByte(slice.len);
        return result;
    }

    /// Returns true if the given length would fit in a small string (stored inline).
    pub fn fitsInSmallStr(length: usize) bool {
        return length < SMALL_STRING_SIZE;
    }

    fn allocateBig(
        length: usize,
        capacity: usize,
        roc_ops: *RocOps,
    ) RocStr {
        const first_element = @import("utils.zig").allocateWithRefcount(
            capacity,
            @sizeOf(usize),
            false,
            roc_ops,
        );

        return RocStr{
            .bytes = first_element,
            .capacity_or_alloc_ptr = encodeCapacity(capacity),
            .length = length,
        };
    }

    // allocate space for a (big or small) RocStr, but put nothing in it yet.
    // A big string's capacity is exactly its length.
    pub fn allocate(
        length: usize,
        roc_ops: *RocOps,
    ) RocStr {
        const result_is_big = length >= SMALL_STRING_SIZE;

        if (result_is_big) {
            return RocStr.allocateBig(length, length, roc_ops);
        } else {
            var string = RocStr.empty();

            string.asU8ptrMut()[@sizeOf(RocStr) - 1] = smallStrFlagByte(length);

            return string;
        }
    }

    // This returns all ones if the string is a seamless slice.
    // Otherwise, it returns all zeros.
    // This is done without branching for optimization purposes.
    pub fn seamlessSliceMask(self: RocStr) usize {
        return 0 -% (self.capacity_or_alloc_ptr & SEAMLESS_SLICE_TAG);
    }

    // returns a pointer to the original allocation.
    // This pointer points to the first element of the allocation.
    // The pointer is to just after the refcount.
    // For big strings, it just returns their bytes pointer.
    // For seamless slices, it returns the pointer stored in capacity_or_alloc_ptr.
    // This does not return a valid value if the input is a small string.
    pub fn getAllocationPtr(self: RocStr) ?[*]u8 {
        const str_alloc_ptr = @intFromPtr(self.bytes);
        const slice_alloc_ptr = decodeSliceAllocationPtr(self.capacity_or_alloc_ptr);
        const slice_mask = self.seamlessSliceMask();
        const alloc_ptr = (str_alloc_ptr & ~slice_mask) | (slice_alloc_ptr & slice_mask);

        // Verify the computed allocation pointer is properly aligned
        if (comptime builtin.mode == .debug) {
            if (alloc_ptr != 0 and alloc_ptr % @alignOf(usize) != 0) {
                unreachable; // allocateWithRefcount returns usize-aligned data pointers, so only a corrupted RocStr is misaligned
            }
        }

        return @as(?[*]u8, @ptrFromInt(alloc_ptr));
    }

    /// Increments the string's refcount using the given count-update atomicity.
    pub fn increfWithAtomicity(self: RocStr, n: usize, atomicity: utils.RcAtomicity, roc_ops: *RocOps) void {
        if (!self.isSmallStr()) {
            if (self.getAllocationPtr()) |alloc_ptr| {
                const isizes: [*]isize = utils.alignedPtrCast([*]isize, alloc_ptr, @src());
                utils.increfRcPtr(@as(*isize, @ptrCast(isizes - 1)), @as(isize, @intCast(n)), atomicity, roc_ops);
            }
        }
    }

    /// Increments the string's refcount with atomic count updates.
    pub fn incref(self: RocStr, n: usize, roc_ops: *RocOps) void {
        self.increfWithAtomicity(n, .atomic, roc_ops);
    }

    /// Decrements the string's refcount using the given count-update atomicity,
    /// freeing the allocation when the count reaches zero.
    pub fn decrefWithAtomicity(
        self: RocStr,
        atomicity: utils.RcAtomicity,
        roc_ops: *RocOps,
    ) void {
        if (!self.isSmallStr()) {
            utils.decref(self.getAllocationPtr(), self.capacity_or_alloc_ptr, RocStr.alignment, false, atomicity, roc_ops);
        }
    }

    /// Decrements the string's refcount with atomic count updates,
    /// freeing the allocation when the count reaches zero.
    pub fn decref(
        self: RocStr,
        roc_ops: *RocOps,
    ) void {
        self.decrefWithAtomicity(.atomic, roc_ops);
    }

    pub fn eql(self: RocStr, other: RocStr) bool {
        // For non-small strings, equal byte pointers and lengths imply equal
        // contents. Small strings store their payload across these same struct
        // fields, so they must always compare the inline bytes below.
        if (!self.isSmallStr() and !other.isSmallStr() and self.bytes == other.bytes and self.length == other.length) {
            return true;
        }

        const self_len = self.len();
        const other_len = other.len();

        // If their lengths are different, they're definitely unequal.
        if (self_len != other_len) {
            return false;
        }

        if (self.isSmallStr() and other.isSmallStr()) {
            const self_bytes: [@sizeOf(RocStr)]u8 = std.mem.asBytes(&self).*;
            const other_bytes: [@sizeOf(RocStr)]u8 = std.mem.asBytes(&other).*;
            return smallBytesEqual(self_bytes, other_bytes, self_len);
        }

        return bytesEqualFast(self.asU8ptr(), other.asU8ptr(), self_len);
    }

    /// Compare this RocStr with a byte slice for equality.
    pub fn eqlSlice(self: RocStr, slice: []const u8) bool {
        const self_len = self.len();

        if (self_len != slice.len) {
            return false;
        }

        return bytesEqualFast(self.asU8ptr(), slice.ptr, self_len);
    }

    /// Compare this RocStr against up to 24 static bytes packed little-endian
    /// into three u64 words. This is an internal compiler/runtime helper for
    /// generated record-field dispatch; it is not a user-facing primitive.
    ///
    /// The static side is already known by the compiler. The runtime side may be
    /// small, heap-backed, or a seamless slice, so all fixed-width loads stay
    /// inside the logical `self.len()` range. Short slices below one full word
    /// use a bounded byte build instead of over-reading past their allocation.
    pub fn eqlStaticSmall(self: RocStr, static_len: usize, word0: u64, word1: u64, word2: u64) bool {
        if (static_len > 24) return false;

        const self_len = self.len();
        if (self_len != static_len) return false;

        return bytesEqualStaticSmall(self.asU8ptr(), static_len, word0, word1, word2);
    }

    /// Compare one packed static word lane against this RocStr. This is an
    /// internal discriminator for generated field-name dispatch. It is separate
    /// from `eqlStaticSmall` so generated code can cheaply reject most fields
    /// with one selected lane before doing full verification on a rare hit.
    ///
    /// `active_len` says how many low byte lanes in `word` are meaningful. The
    /// runtime string may be small, heap-backed, or a seamless slice; every load
    /// is either proven in-bounds or assembled byte-by-byte.
    pub fn staticSmallWordEq(self: RocStr, offset: usize, active_len: usize, word: u64) bool {
        if (active_len > @sizeOf(u64)) return false;

        const self_len = self.len();
        if (offset > self_len) return false;
        if (active_len > self_len - offset) return false;

        const mask = lowBytesMask64(active_len);
        const runtime_word = staticSmallRuntimeWord(self, offset, active_len);
        return (runtime_word & mask) == (word & mask);
    }

    /// Compare one packed static word lane against this RocStr using the same
    /// ASCII-caseless semantics as `strCaselessAsciiEquals`.
    ///
    /// This is an internal discriminator for generated field-name dispatch. It
    /// does not lowercase, allocate, or normalize either side. Exact-equal byte
    /// lanes can contain any byte; differing lanes must differ by `0x20` and be
    /// ASCII letters.
    pub fn staticSmallWordCaselessEq(self: RocStr, offset: usize, active_len: usize, word: u64) bool {
        if (active_len > @sizeOf(u64)) return false;

        const self_len = self.len();
        if (offset > self_len) return false;
        if (active_len > self_len - offset) return false;

        const active = lowBytesMask64(active_len);
        const runtime_word = staticSmallRuntimeWord(self, offset, active_len);
        return wordCaselessAsciiEqualMasked(runtime_word, word, active);
    }

    pub fn clone(
        str: RocStr,
        roc_ops: *RocOps,
    ) RocStr {
        if (str.isSmallStr()) {
            // just return the bytes
            return str;
        } else {
            const length = str.len();
            const new_str = RocStr.allocateBig(length, str.copyCapacity(), roc_ops);

            const old_bytes: [*]u8 = @as([*]u8, @ptrCast(str.bytes));
            const new_bytes: [*]u8 = @as([*]u8, @ptrCast(new_str.bytes));

            @memcpy(new_bytes[0..length], old_bytes[0..length]);

            return new_str;
        }
    }

    /// An `.InPlace` update mode means the caller proved the string unique,
    /// so the runtime uniqueness check is skipped. Small strings and seamless
    /// slices still reallocate fresh: neither owns a growable big-string
    /// allocation, so the structural checks are not uniqueness checks. When
    /// growth is necessary, the resulting big string has exactly `new_length`
    /// capacity; append operations use `reallocateForAppend` instead. A copy
    /// of static data keeps the capacity its descriptor records when that
    /// exceeds `new_length` (`copyCapacity`).
    pub fn reallocate(
        self: RocStr,
        new_length: usize,
        update_mode: UpdateMode,
        roc_ops: *RocOps,
    ) RocStr {
        const element_width = 1;
        const old_capacity = self.getCapacity();

        if (!self.canReuseAllocation(update_mode)) {
            return self.copyKeepingCapacity(new_length, roc_ops);
        }

        if (self.bytes) |source_ptr| {
            if (old_capacity >= new_length) {
                var output = self;
                output.setLen(new_length);
                return output;
            }
            const new_capacity = new_length;
            const new_source = @import("utils.zig").unsafeReallocate(
                source_ptr,
                RocStr.alignment,
                old_capacity,
                new_capacity,
                element_width,
                false,
                roc_ops,
            );

            return RocStr{ .bytes = new_source, .capacity_or_alloc_ptr = encodeCapacity(new_capacity), .length = new_length };
        }
        return self.copyKeepingCapacity(new_length, roc_ops);
    }

    /// Grow for a concatenation that appends bytes to this string. Unlike an
    /// explicit reserve, an append takes at least the next geometric capacity
    /// step so a sequence of multi-byte appends remains amortized-linear.
    fn reallocateForAppend(
        self: RocStr,
        new_length: usize,
        update_mode: UpdateMode,
        roc_ops: *RocOps,
    ) RocStr {
        const old_length = self.len();
        const old_capacity = self.getCapacity();

        if (self.canReuseAllocation(update_mode)) {
            if (old_capacity >= new_length) {
                var output = self;
                output.setLen(new_length);
                return output;
            }

            const new_capacity = @max(new_length, utils.geometricGrowth(old_capacity, 1));
            const new_source = utils.unsafeReallocate(
                self.bytes.?,
                RocStr.alignment,
                old_capacity,
                new_capacity,
                1,
                false,
                roc_ops,
            );
            return RocStr{ .bytes = new_source, .capacity_or_alloc_ptr = encodeCapacity(new_capacity), .length = new_length };
        }

        // The capacity the copy has before it grows: a small string's is
        // its inline capacity, static data's is the capacity its descriptor
        // records, and any other string's is the bytes it holds.
        const kept_capacity = if (self.isSmallStr()) old_length else self.copyCapacity();
        const growth_base = if (self.isSmallStr()) old_capacity else kept_capacity;
        const new_capacity = if (new_length <= kept_capacity)
            kept_capacity
        else
            @max(new_length, utils.geometricGrowth(growth_base, 1));
        if (new_length >= SMALL_STRING_SIZE or kept_capacity >= SMALL_STRING_SIZE) {
            var result = RocStr.allocateBig(new_length, new_capacity, roc_ops);
            std.mem.copyForwards(u8, result.asU8ptrMut()[0..old_length], self.asU8ptr()[0..old_length]);
            self.decref(roc_ops);
            return result;
        }

        return self.reallocateFresh(new_length, roc_ops);
    }

    /// Returns true when this string's storage is immutable static data: a
    /// literal or a completed compile-time value. Its allocation carries the
    /// static refcount, so it is never unique, never written and never freed.
    /// A small string holds no allocation and is never static data.
    pub fn isStaticData(self: RocStr) bool {
        return utils.rcConstant(@bitCast(self.refcount()));
    }

    /// The capacity a fresh copy of this string's bytes starts with.
    ///
    /// Static data stands for a value the program would otherwise have built
    /// for itself, and its descriptor records the capacity that value has. The
    /// copy that first gives the program storage of its own is that value, so
    /// it keeps the recorded capacity: a string built by `Str.with_capacity`
    /// at compile time still reserves once at runtime. A copy of a string some
    /// other reference holds is sized by the bytes it copies instead, since
    /// that string's spare capacity belongs to whoever still owns it.
    pub fn copyCapacity(self: RocStr) usize {
        return if (self.isStaticData()) self.getCapacity() else self.len();
    }

    /// Consumes this string into a fresh one of `new_length` bytes that
    /// starts with its bytes, the rest zeroed, and that has room for at
    /// least `copyCapacity()`.
    fn copyKeepingCapacity(
        self: RocStr,
        new_length: usize,
        roc_ops: *RocOps,
    ) RocStr {
        const capacity = @max(new_length, self.copyCapacity());
        if (capacity == new_length or capacity < SMALL_STRING_SIZE) return self.reallocateFresh(new_length, roc_ops);
        const old_length = self.len();
        var result = RocStr.allocateBig(new_length, capacity, roc_ops);
        const dest_ptr = result.asU8ptrMut();
        std.mem.copyForwards(u8, dest_ptr[0..old_length], self.asU8ptr()[0..old_length]);
        @memset(dest_ptr[old_length..new_length], 0);
        self.decref(roc_ops);
        return result;
    }

    /// reallocate by explicitly making a new allocation and copying elements over
    fn reallocateFresh(
        self: RocStr,
        new_length: usize,
        roc_ops: *RocOps,
    ) RocStr {
        const old_length = self.len();

        const result_is_big = new_length >= SMALL_STRING_SIZE;

        if (result_is_big) {
            var result = RocStr.allocateBig(new_length, new_length, roc_ops);

            // transfer the memory

            const source_ptr = self.asU8ptr();
            const dest_ptr = result.asU8ptrMut();

            std.mem.copyForwards(u8, dest_ptr[0..old_length], source_ptr[0..old_length]);
            @memset(dest_ptr[old_length..new_length], 0);

            self.decref(roc_ops);

            return result;
        } else {
            var string = RocStr.empty();

            // I believe taking this reference on the stack here is important for correctness.
            // Doing it via a method call seemed to cause issues
            const dest_ptr = @as([*]u8, @ptrCast(&string));
            dest_ptr[@sizeOf(RocStr) - 1] = smallStrFlagByte(new_length);

            const source_ptr = self.asU8ptr();

            std.mem.copyForwards(u8, dest_ptr[0..old_length], source_ptr[0..old_length]);
            @memset(dest_ptr[old_length..new_length], 0);

            self.decref(roc_ops);

            return string;
        }
    }

    pub fn isSmallStr(self: RocStr) bool {
        return @as(isize, @bitCast(self.length)) < 0;
    }

    fn asArray(self: RocStr) [@sizeOf(RocStr)]u8 {
        const as_ptr = @as([*]const u8, @ptrCast(&self));
        const slice = as_ptr[0..@sizeOf(RocStr)];

        return slice.*;
    }

    pub fn is_empty(self: RocStr) bool {
        return self.len() == 0;
    }

    pub fn len(self: RocStr) usize {
        if (self.isSmallStr()) {
            return smallStrLenFromFlagByte(self.asArray()[@sizeOf(RocStr) - 1]);
        } else {
            return self.length;
        }
    }

    pub fn setLen(self: *RocStr, length: usize) void {
        if (self.isSmallStr()) {
            self.asU8ptrMut()[@sizeOf(RocStr) - 1] = smallStrFlagByte(length);
        } else {
            self.length = length;
        }
    }

    pub fn getCapacity(self: RocStr) usize {
        if (self.isSmallStr()) {
            return SMALL_STR_MAX_LENGTH;
        } else if (self.isSeamlessSlice()) {
            return self.length;
        } else {
            return decodeCapacity(self.capacity_or_alloc_ptr);
        }
    }

    // This does a small string check, but no bounds checking whatsoever!
    pub fn getUnchecked(self: RocStr, index: usize) u8 {
        if (self.isSmallStr()) {
            return self.asArray()[index];
        } else {
            const bytes = self.bytes orelse unreachable; // callers index below the length, and a non-small string with a nonzero length has non-null bytes

            return bytes[index];
        }
    }

    pub fn isEmpty(self: RocStr) bool {
        return self.len() == 0;
    }

    pub fn isUnique(self: RocStr) bool {
        // small strings can be copied
        if (self.isSmallStr()) {
            return true;
        }

        // otherwise, check if the refcount is one
        return @call(.always_inline, RocStr.isRefcountOne, .{self});
    }

    /// Returns true when this value is the only live reference to its backing
    /// bytes, either because the caller proved that statically (`.InPlace`) or
    /// because the runtime refcount is 1. This permits consuming the value,
    /// changing its visible length, and editing bytes inside its visible window.
    /// It does not mean the heap allocation can be resized or reused wholesale:
    /// seamless slices point into a larger allocation, and small strings have no
    /// heap allocation at all.
    pub inline fn isExclusive(self: RocStr, update_mode: UpdateMode) bool {
        return update_mode == .InPlace or self.isUnique();
    }

    /// Returns true when this string is a big string holding the only
    /// reference to its allocation, so allocation-resize/reuse paths are safe.
    /// The allocation can extend past the visible value: a string shortened
    /// in place keeps its capacity, and the first piece `strSplitOn` makes
    /// keeps the input's whole allocation while the later pieces are seamless
    /// slices of it.
    pub inline fn canReuseAllocation(self: RocStr, update_mode: UpdateMode) bool {
        return !self.isSmallStr() and !self.isSeamlessSlice() and self.isExclusive(update_mode);
    }

    fn isRefcountOne(self: RocStr) bool {
        return @import("utils.zig").rcUnique(@bitCast(self.refcount()));
    }

    fn refcount(self: RocStr) usize {
        const is_seamless_slice = self.isSeamlessSlice();
        if ((self.getCapacity() == 0 and !is_seamless_slice) or self.isSmallStr()) {
            return 1;
        }

        const data_ptr = if (is_seamless_slice)
            self.getAllocationPtr()
        else
            self.bytes;

        if (data_ptr) |non_null_ptr| {
            const ptr: [*]isize = utils.alignedPtrCast([*]isize, non_null_ptr, @src());
            return @bitCast(utils.loadRefcountForUniqueness(&(ptr - 1)[0]));
        } else {
            unreachable; // a seamless slice or a non-small string with nonzero capacity always points into an allocation
        }
    }

    pub fn asSlice(self: *const RocStr) []const u8 {
        return self.asU8ptr()[0..self.len()];
    }

    pub fn asU8ptr(self: *const RocStr) [*]const u8 {
        if (self.isSmallStr()) {
            return @as([*]const u8, @ptrCast(self));
        } else {
            return @as([*]const u8, @ptrCast(self.bytes));
        }
    }

    pub fn asU8ptrMut(self: *RocStr) [*]u8 {
        if (self.isSmallStr()) {
            return @as([*]u8, @ptrCast(self));
        } else {
            return @as([*]u8, @ptrCast(self.bytes));
        }
    }

    // Given a pointer to some bytes, write the first (len) bytes of this
    // RocStr's contents into it.
    //
    // One use for this function is writing into an `alloca` for a C string that
    // only needs to live long enough to be passed as an argument to
    // a C function - like the file path argument to `fopen`.
    pub fn memcpy(self: RocStr, dest: [*]u8) void {
        const src = self.asU8ptr();
        @memcpy(dest[0..self.len()], src[0..self.len()]);
    }
};

inline fn bytesEqualFast(left: [*]const u8, right: [*]const u8, len: usize) bool {
    const word_size = @sizeOf(u64);

    var index: usize = 0;
    while (index + word_size <= len) : (index += word_size) {
        const left_word = std.mem.readInt(u64, left[index..][0..word_size], .little);
        const right_word = std.mem.readInt(u64, right[index..][0..word_size], .little);
        if (left_word != right_word) return false;
    }

    const tail_len = len - index;
    if (tail_len != 0) {
        const mask = lowBytesMask64(tail_len);
        const left_tail = readTailU64(left, len, index, tail_len);
        const right_tail = readTailU64(right, len, index, tail_len);
        return (left_tail & mask) == (right_tail & mask);
    }

    return true;
}

inline fn bytesEqualStaticSmall(bytes: [*]const u8, len: usize, word0: u64, word1: u64, word2: u64) bool {
    const static_words = [3]u64{ word0, word1, word2 };
    const word_size = @sizeOf(u64);

    var index: usize = 0;
    while (index + word_size <= len) : (index += word_size) {
        const runtime_word = std.mem.readInt(u64, bytes[index..][0..word_size], .little);
        if (runtime_word != static_words[index / word_size]) return false;
    }

    const tail_len = len - index;
    if (tail_len == 0) return true;

    const mask = lowBytesMask64(tail_len);
    const runtime_tail = readTailU64(bytes, len, index, tail_len);
    return (runtime_tail & mask) == (static_words[index / word_size] & mask);
}

inline fn staticSmallRuntimeWord(str: RocStr, offset: usize, active_len: usize) u64 {
    if (str.isSmallStr()) {
        const bytes: [@sizeOf(RocStr)]u8 = std.mem.asBytes(&str).*;
        return readSmallStringU64(bytes, offset);
    }

    const bytes = str.asU8ptr();
    const len = str.len();
    if (offset + @sizeOf(u64) <= len) {
        return std.mem.readInt(u64, bytes[offset..][0..@sizeOf(u64)], .little);
    }

    return readTailU64(bytes, len, offset, active_len);
}

inline fn smallBytesEqual(left: [@sizeOf(RocStr)]u8, right: [@sizeOf(RocStr)]u8, len: usize) bool {
    const word_size = @sizeOf(u64);

    var index: usize = 0;
    while (index + word_size <= len) : (index += word_size) {
        const left_word = std.mem.readInt(u64, left[index..][0..word_size], .little);
        const right_word = std.mem.readInt(u64, right[index..][0..word_size], .little);
        if (left_word != right_word) return false;
    }

    const tail_len = len - index;
    if (tail_len == 0) return true;

    const left_tail = readSmallStringU64(left, index);
    const right_tail = readSmallStringU64(right, index);
    const mask = lowBytesMask64(tail_len);
    return (left_tail & mask) == (right_tail & mask);
}

inline fn readSmallStringU64(bytes: [@sizeOf(RocStr)]u8, index: usize) u64 {
    // Roc small strings store their bytes inline in the RocStr value and zero
    // unused inline bytes. That gives the hot equality path a real fixed-width
    // source to load from even when the logical string length is not a multiple
    // of eight.
    //
    // On 64-bit targets the inline buffer is 24 bytes, so every 8-byte SSO lane
    // can be loaded directly. On 32-bit targets the inline buffer is 12 bytes:
    // a string with 9-11 bytes has its tail starting at byte 8, where an
    // ordinary 8-byte load would run past the RocStr value. In that rare case,
    // load the final in-bounds u64 and shift the requested lane down to byte 0.
    if (index + @sizeOf(u64) <= @sizeOf(RocStr)) {
        return std.mem.readInt(u64, bytes[index..][0..@sizeOf(u64)], .little);
    }

    const load_index = @sizeOf(RocStr) - @sizeOf(u64);
    const shift = (index - load_index) * 8;
    const word = std.mem.readInt(u64, bytes[load_index..][0..@sizeOf(u64)], .little);
    return word >> @intCast(shift);
}

inline fn lowBytesMask64(byte_count: usize) u64 {
    if (byte_count >= @sizeOf(u64)) return std.math.maxInt(u64);
    return (@as(u64, 1) << @intCast(byte_count * 8)) - 1;
}

pub fn init(
    bytes_ptr: [*]const u8,
    length: usize,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return @call(.always_inline, RocStr.init, .{ bytes_ptr, length, roc_ops });
}

// Str.equal
/// TODO: Document strEqual.
pub fn strEqual(self: RocStr, other: RocStr) callconv(.c) bool {
    return self.eql(other);
}

/// Internal helper for compiler-generated static small string comparison.
pub fn strEqualStaticSmall(self: RocStr, static_len: u64, word0: u64, word1: u64, word2: u64) callconv(.c) bool {
    return self.eqlStaticSmall(@intCast(static_len), word0, word1, word2);
}

/// Internal helper for generated static small word-lane comparison.
pub fn strStaticSmallWordEq(self: RocStr, offset: u64, active_len: u64, word: u64) callconv(.c) bool {
    return self.staticSmallWordEq(@intCast(offset), @intCast(active_len), word);
}

/// Internal helper for generated static small ASCII-caseless word-lane comparison.
pub fn strStaticSmallWordCaselessEq(self: RocStr, offset: u64, active_len: u64, word: u64) callconv(.c) bool {
    return self.staticSmallWordCaselessEq(@intCast(offset), @intCast(active_len), word);
}

// Str.numberOfBytes
// Str.fromInt
// Str.fromFloat
/// Format a Roc float into caller-owned scratch bytes.
pub fn floatToStrBytes(buf: []u8, val_bits: u64, is_f32: bool) []const u8 {
    return if (is_f32) blk: {
        const f32_val: f32 = @bitCast(@as(u32, @truncate(val_bits)));
        break :blk compiler_rt_128.f32_to_str(buf, f32_val);
    } else blk: {
        const f64_val: f64 = @bitCast(val_bits);
        break :blk compiler_rt_128.f64_to_str(buf, f64_val);
    };
}

const FloatToStrTestError = error{
    InvalidCharacter,
    TestExpectedEqual,
};

fn expectFloatToStr(comptime T: type, value: T, expected: []const u8) FloatToStrTestError!void {
    var buf: [400]u8 = undefined;
    const val_bits: u64 = if (T == f32)
        @as(u64, @as(u32, @bitCast(value)))
    else
        @bitCast(value);
    const actual = floatToStrBytes(&buf, val_bits, T == f32);
    try testing.expectEqualStrings(expected, actual);

    if (std.math.isFinite(value)) {
        const parsed = try parse_float.parseFloat(T, actual);
        const Bits = @Int(.unsigned, @bitSizeOf(T));
        try testing.expectEqual(@as(Bits, @bitCast(value)), @as(Bits, @bitCast(parsed)));
    }
}

test "floatToStrBytes emits stable shortest representations" {
    try expectFloatToStr(f32, @as(f32, 0.0), "0");
    try expectFloatToStr(f32, @as(f32, -0.0), "-0");
    try expectFloatToStr(f32, @as(f32, 1.5), "1.5");
    try expectFloatToStr(f32, @as(f32, 0.1), "0.1");
    try expectFloatToStr(f32, @as(f32, @bitCast(@as(u32, 0x00000001))), "1e-45");
    try expectFloatToStr(f32, std.math.floatMax(f32), "3.4028235e38");
    try expectFloatToStr(f32, std.math.inf(f32), "inf");
    try expectFloatToStr(f32, -std.math.inf(f32), "-inf");
    try expectFloatToStr(f32, std.math.nan(f32), "nan");
    try expectFloatToStr(f32, @bitCast(@as(u32, 0xff80_0001)), "nan");
    try expectFloatToStr(f32, @bitCast(@as(u32, 0xffc1_2345)), "nan");

    try expectFloatToStr(f64, @as(f64, 0.0), "0");
    try expectFloatToStr(f64, @as(f64, -0.0), "-0");
    try expectFloatToStr(f64, @as(f64, 1.5), "1.5");
    try expectFloatToStr(f64, @as(f64, 0.1), "0.1");
    try expectFloatToStr(f64, @as(f64, @bitCast(@as(u64, 0x0000000000000001))), "5e-324");
    try expectFloatToStr(f64, std.math.floatMax(f64), "1.7976931348623157e308");
    try expectFloatToStr(f64, std.math.inf(f64), "inf");
    try expectFloatToStr(f64, -std.math.inf(f64), "-inf");
    try expectFloatToStr(f64, std.math.nan(f64), "nan");
    try expectFloatToStr(f64, @bitCast(@as(u64, 0xfff0_0000_0000_0001)), "nan");
    try expectFloatToStr(f64, @bitCast(@as(u64, 0xfff9_2345_6789_abcd)), "nan");
}

/// Format a Roc float into a RocStr using the same implementation used by
/// generated builtin calls.
pub fn floatToStrFromBits(val_bits: u64, is_f32: bool, roc_ops: *RocOps) RocStr {
    var buf: [400]u8 = undefined;
    const result = floatToStrBytes(&buf, val_bits, is_f32);
    return RocStr.init(result.ptr, result.len, roc_ops);
}

// Str.splitOn
/// Split `string` on every occurrence of `delimiter`, returning a `RocList` of `RocStr`s.
pub fn strSplitOn(
    string: RocStr,
    delimiter: RocStr,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    const delim = delimiter.asSlice();
    if (delim.len == 1) {
        const d = delim[0];
        const slice = string.asSlice();
        var split_pos: [64]usize = undefined;
        var delim_count: usize = 0;
        var pos: usize = 0;
        while (pos < slice.len) : (pos += 1) {
            if (slice[pos] == d) {
                if (delim_count < split_pos.len) {
                    split_pos[delim_count] = pos;
                }
                delim_count += 1;
            }
        }
        const segment_count = delim_count + 1;
        const list = RocList.list_allocate(@alignOf(RocStr), segment_count, @sizeOf(RocStr), true, roc_ops);
        if (list.bytes) |bytes| {
            const strings: [*]RocStr = utils.alignedPtrCast([*]RocStr, bytes, @src());
            if (delim_count <= split_pos.len) {
                fillSplitSegmentsFromOffsets(strings, string, slice, split_pos[0..delim_count], roc_ops);
            } else {
                strSplitOnHelpSingleByte(strings, string, slice, d, roc_ops);
            }
        }
        return list;
    }

    const segment_count = countSegments(string, delimiter);
    const list = RocList.list_allocate(@alignOf(RocStr), segment_count, @sizeOf(RocStr), true, roc_ops);

    if (list.bytes) |bytes| {
        const strings: [*]RocStr = utils.alignedPtrCast([*]RocStr, bytes, @src());
        strSplitOnHelp(strings, string, delimiter, roc_ops);
    }

    return list;
}

inline fn makeSplitPiece(
    string: RocStr,
    slice_ptr: [*]const u8,
    is_small: bool,
    big_ptr: ?[*]u8,
    big_alloc_ptr: usize,
    reuse_first: bool,
    start: usize,
    piece_len: usize,
) RocStr {
    if (is_small) {
        return smallStringFromPtr(slice_ptr + start, piece_len);
    }
    if (big_ptr) |source_ptr| {
        if (start == 0 and reuse_first) {
            var output = string;
            output.setLen(piece_len);
            return output;
        }
        return RocStr{
            .bytes = source_ptr + start,
            .capacity_or_alloc_ptr = big_alloc_ptr,
            .length = piece_len,
        };
    }
    return RocStr.empty();
}

fn fillSplitSegmentsFromOffsets(
    array: [*]RocStr,
    string: RocStr,
    slice: []const u8,
    split_offsets: []const usize,
    roc_ops: *RocOps,
) void {
    const is_small = string.isSmallStr();
    const big_ptr: ?[*]u8 = if (!is_small) string.bytes else null;
    const big_alloc_ptr: usize = if (big_ptr) |source_ptr|
        (if (string.isSeamlessSlice()) string.capacity_or_alloc_ptr else RocStr.encodeSliceAllocationPtr(source_ptr))
    else
        0;
    const reuse_first = !is_small and big_ptr != null and string.canReuseAllocation(.Immutable);

    var start: usize = 0;
    for (split_offsets, 0..) |delim_pos, idx| {
        array[idx] = makeSplitPiece(string, slice.ptr, is_small, big_ptr, big_alloc_ptr, reuse_first, start, delim_pos - start);
        start = delim_pos + 1;
    }
    array[split_offsets.len] = makeSplitPiece(string, slice.ptr, is_small, big_ptr, big_alloc_ptr, reuse_first, start, slice.len - start);

    if (!is_small) {
        string.incref(split_offsets.len + 1, roc_ops);
    }
}

fn strSplitOnHelpSingleByte(
    array: [*]RocStr,
    string: RocStr,
    slice: []const u8,
    d: u8,
    roc_ops: *RocOps,
) void {
    const is_small = string.isSmallStr();
    const big_ptr: ?[*]u8 = if (!is_small) string.bytes else null;
    const big_alloc_ptr: usize = if (big_ptr) |source_ptr|
        (if (string.isSeamlessSlice()) string.capacity_or_alloc_ptr else RocStr.encodeSliceAllocationPtr(source_ptr))
    else
        0;
    const reuse_first = !is_small and big_ptr != null and string.canReuseAllocation(.Immutable);

    var i: usize = 0;
    var start: usize = 0;
    var pos: usize = 0;
    while (pos < slice.len) : (pos += 1) {
        if (slice[pos] == d) {
            array[i] = makeSplitPiece(string, slice.ptr, is_small, big_ptr, big_alloc_ptr, reuse_first, start, pos - start);
            i += 1;
            start = pos + 1;
        }
    }
    array[i] = makeSplitPiece(string, slice.ptr, is_small, big_ptr, big_alloc_ptr, reuse_first, start, slice.len - start);
    i += 1;

    if (!is_small) {
        string.incref(i, roc_ops);
    }
}

/// Populate `array` with the split segments of `string` separated by `delimiter`.
pub fn strSplitOnHelp(
    array: [*]RocStr,
    string: RocStr,
    delimiter: RocStr,
    roc_ops: *RocOps,
) void {
    const delim = delimiter.asSlice();
    if (delim.len == 0) {
        string.incref(1, roc_ops);
        array[0] = string;
        return;
    }

    const slice = string.asSlice();
    if (delim.len == 1) {
        strSplitOnHelpSingleByte(array, string, slice, delim[0], roc_ops);
        return;
    }

    var it = std.mem.splitSequence(u8, slice, delim);

    var i: usize = 0;

    while (it.next()) |zig_slice| : (i += 1) {
        const slice_offset = @intFromPtr(zig_slice.ptr) - @intFromPtr(slice.ptr);
        const roc_slice = substringUnsafe(string, slice_offset, zig_slice.len, roc_ops);
        array[i] = roc_slice;
    }

    // Correct refcount for all of the splits made.
    string.incref(i, roc_ops); // i == array.len()
}

// This is used for `Str.splitOn : Str, Str -> List Str
// It is used to count how many segments the input `_str`
// needs to be broken into, so that we can allocate a array
// of that size. It always returns at least 1.
/// Count the number of segments produced by splitting `string` on `delimiter`.
pub fn countSegments(string: RocStr, delimiter: RocStr) callconv(.c) usize {
    const delim = delimiter.asSlice();
    if (delim.len == 0) {
        return 1;
    }
    const slice = string.asSlice();
    if (delim.len == 1) {
        const d = delim[0];
        var count: usize = 1;
        for (slice) |b| {
            count += @intFromBool(b == d);
        }
        return count;
    }

    var it = std.mem.splitSequence(u8, slice, delim);
    var count: usize = 0;

    while (it.next()) |_| : (count += 1) {}

    return count;
}

/// TODO: Document countUtf8Bytes.
pub fn countUtf8Bytes(string: RocStr) callconv(.c) u64 {
    return @intCast(string.len());
}

/// TODO: Document isEmpty.
pub fn isEmpty(string: RocStr) callconv(.c) bool {
    return string.isEmpty();
}

/// TODO: Document getCapacity.
pub fn getCapacity(string: RocStr) callconv(.c) usize {
    return string.getCapacity();
}

/// Str.substring - extracts a substring without bounds checking.
///
/// ## Ownership
/// - `string`: **borrows** - caller retains ownership
/// - Returns: **seamless-slice** - shares data with input string
///
/// **IMPORTANT**: This function does NOT call incref. The returned seamless
/// slice shares the input's allocation, but the caller is responsible for
/// ensuring the refcount is correct. This is typically used internally where
/// the caller handles refcount management.
///
/// For small strings: creates a new small string (copy).
/// For heap strings at start=0 with unique refcount: shrinks in place.
/// Otherwise: creates a seamless slice pointing into the original string.
pub fn substringUnsafeC(
    string: RocStr,
    start_u64: u64,
    length_u64: u64,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    const start: usize = @intCast(start_u64);
    const length: usize = @intCast(length_u64);

    return substringUnsafe(string, start, length, roc_ops);
}

/// Result layout for `Str.split_first`.
pub const SplitFirstResult = struct {
    before: RocStr,
    found: bool,
    after: RocStr,
};

/// Result layout for `Str.drop_prefix_caseless_ascii`.
pub const DropPrefixCaselessAsciiResult = struct {
    after: RocStr,
    found: bool,
};

fn retainedSlice(source: RocStr, start: usize, length: usize, roc_ops: *RocOps) RocStr {
    if (length == 0) return RocStr.empty();

    source.incref(1, roc_ops);
    return substringUnsafe(source, start, length, roc_ops);
}

/// The `rest` of a numeric prefix parse (`T.from_str_prefix`): the part of
/// `source` after its first `consumed` bytes.
///
/// ## Ownership
/// - `source`: **borrows** - caller retains ownership
/// - Returns: **owned** - a retained seamless slice of `source`, or empty
pub fn strFromStrPrefixRest(source: RocStr, consumed: usize, roc_ops: *RocOps) RocStr {
    const source_len = source.len();
    std.debug.assert(consumed <= source_len);
    return retainedSlice(source, consumed, source_len - consumed, roc_ops);
}

fn smallStringFromPtr(bytes: [*]const u8, length: usize) RocStr {
    std.debug.assert(length < SMALL_STRING_SIZE);

    var result = RocStr.empty();
    result.setLen(length);
    const dst = result.asU8ptrMut();
    var off: usize = 0;
    if (comptime SMALL_STRING_SIZE > 16) {
        if (length >= 16) {
            @as(*align(1) u64, @ptrCast(dst)).* = @as(*align(1) const u64, @ptrCast(bytes)).*;
            @as(*align(1) u64, @ptrCast(dst + 8)).* = @as(*align(1) const u64, @ptrCast(bytes + 8)).*;
            off = 16;
        } else if (length >= 8) {
            @as(*align(1) u64, @ptrCast(dst)).* = @as(*align(1) const u64, @ptrCast(bytes)).*;
            off = 8;
        }
    } else if (length >= 8) {
        @as(*align(1) u64, @ptrCast(dst)).* = @as(*align(1) const u64, @ptrCast(bytes)).*;
        off = 8;
    }
    if (length - off >= 4) {
        @as(*align(1) u32, @ptrCast(dst + off)).* = @as(*align(1) const u32, @ptrCast(bytes + off)).*;
        off += 4;
    }
    if (length - off >= 2) {
        @as(*align(1) u16, @ptrCast(dst + off)).* = @as(*align(1) const u16, @ptrCast(bytes + off)).*;
        off += 2;
    }
    if (off < length) {
        dst[off] = bytes[off];
    }
    return result;
}

/// Fast inline byte equality using overlapping 8-byte / 4-byte unaligned word loads
/// so single-CU `roc_builtins.o` avoids out-of-line `std.mem.eql` calls in tight loops.
/// Proven equivalent to byte-by-byte equality by Z3 rule #82.
inline fn bytesEqual(a: [*]const u8, b: [*]const u8, len: usize) bool {
    if (len >= 8) {
        var i: usize = 0;
        while (i + 8 <= len) : (i += 8) {
            const wa = @as(*align(1) const u64, @ptrCast(a + i)).*;
            const wb = @as(*align(1) const u64, @ptrCast(b + i)).*;
            if (wa != wb) return false;
        }
        const tail_a = @as(*align(1) const u64, @ptrCast(a + len - 8)).*;
        const tail_b = @as(*align(1) const u64, @ptrCast(b + len - 8)).*;
        return tail_a == tail_b;
    }
    if (len >= 4) {
        const wa = @as(*align(1) const u32, @ptrCast(a)).*;
        const wb = @as(*align(1) const u32, @ptrCast(b)).*;
        if (wa != wb) return false;
        const tail_a = @as(*align(1) const u32, @ptrCast(a + len - 4)).*;
        const tail_b = @as(*align(1) const u32, @ptrCast(b + len - 4)).*;
        return tail_a == tail_b;
    }
    var i: usize = 0;
    while (i < len) : (i += 1) {
        if (a[i] != b[i]) return false;
    }
    return true;
}

/// Fast first-occurrence substring search with first-byte + last-byte pre-filtering
/// and inline `bytesEqual` verification (proven sound by Z3 rule #82).
fn findBytesFirst(haystack: []const u8, needle: []const u8) ?usize {
    std.debug.assert(needle.len > 0);
    if (needle.len > haystack.len) return null;
    const first = needle[0];
    if (needle.len == 1) {
        return std.mem.findScalar(u8, haystack, first);
    }
    const last_idx = needle.len - 1;
    const last = needle[last_idx];
    const limit = haystack.len - needle.len + 1;
    const h = haystack.ptr;
    const d = needle.ptr;
    var pos: usize = 0;
    while (pos < limit) {
        if (limit - pos >= 32) {
            pos = std.mem.findScalarPos(u8, haystack[0..limit], pos, first) orelse return null;
        } else {
            while (pos < limit and h[pos] != first) : (pos += 1) {}
            if (pos >= limit) return null;
        }
        if (h[pos + last_idx] == last and bytesEqual(h + pos + 1, d + 1, needle.len - 2)) {
            return pos;
        }
        pos += 1;
    }
    return null;
}

/// Find the first delimiter occurrence and return seamless slices around it.
pub fn splitFirst(source: RocStr, delimiter: RocStr, roc_ops: *RocOps) SplitFirstResult {
    const source_bytes = source.asSlice();
    const delimiter_bytes = delimiter.asSlice();

    if (delimiter_bytes.len == 0) {
        return .{
            .before = RocStr.empty(),
            .found = true,
            .after = retainedSlice(source, 0, source_bytes.len, roc_ops),
        };
    }

    const index = findBytesFirst(source_bytes, delimiter_bytes) orelse {
        return .{
            .before = RocStr.empty(),
            .found = false,
            .after = RocStr.empty(),
        };
    };

    return .{
        .before = retainedSlice(source, 0, index, roc_ops),
        .found = true,
        .after = retainedSlice(source, index + delimiter_bytes.len, source_bytes.len - index - delimiter_bytes.len, roc_ops),
    };
}

/// Result layout for `Str.split_last`.
pub const SplitLastResult = struct {
    before: RocStr,
    found: bool,
    after: RocStr,
};

/// Find the last delimiter occurrence and return seamless slices around it.
pub fn splitLast(source: RocStr, delimiter: RocStr, roc_ops: *RocOps) SplitLastResult {
    const source_bytes = source.asSlice();
    const delimiter_bytes = delimiter.asSlice();

    if (delimiter_bytes.len == 0) {
        return .{
            .before = retainedSlice(source, 0, source_bytes.len, roc_ops),
            .found = true,
            .after = RocStr.empty(),
        };
    }

    const index = (if (delimiter_bytes.len == 1)
        std.mem.findScalarLast(u8, source_bytes, delimiter_bytes[0])
    else
        std.mem.findLast(u8, source_bytes, delimiter_bytes)) orelse {
        return .{
            .before = RocStr.empty(),
            .found = false,
            .after = RocStr.empty(),
        };
    };

    return .{
        .before = retainedSlice(source, 0, index, roc_ops),
        .found = true,
        .after = retainedSlice(source, index + delimiter_bytes.len, source_bytes.len - index - delimiter_bytes.len, roc_ops),
    };
}

/// See substringUnsafeC for ownership documentation.
pub fn substringUnsafe(
    string: RocStr,
    start: usize,
    length: usize,
    _: *RocOps,
) RocStr {
    if (string.isSmallStr()) {
        if (start == 0) {
            var output = string;
            output.setLen(length);
            return output;
        }
        return smallStringFromPtr(string.asU8ptr() + start, length);
    }
    if (string.bytes) |source_ptr| {
        if (start == 0 and string.canReuseAllocation(.Immutable)) {
            var output = string;
            output.setLen(length);
            return output;
        } else {
            const alloc_ptr = if (string.isSeamlessSlice())
                string.capacity_or_alloc_ptr
            else
                RocStr.encodeSliceAllocationPtr(source_ptr);
            return RocStr{
                .bytes = source_ptr + start,
                .capacity_or_alloc_ptr = alloc_ptr,
                .length = length,
            };
        }
    }
    return RocStr.empty();
}

/// TODO: Document getUnsafeC.
pub fn getUnsafeC(string: RocStr, index: u64) callconv(.c) u8 {
    return string.getUnchecked(@intCast(index));
}

// Str.startsWith
/// TODO: Document startsWith.
pub fn startsWith(string: RocStr, prefix: RocStr) callconv(.c) bool {
    const bytes_len = string.len();
    const bytes_ptr = string.asU8ptr();

    const prefix_len = prefix.len();
    const prefix_ptr = prefix.asU8ptr();

    if (prefix_len > bytes_len) {
        return false;
    }

    // we won't exceed bytes_len due to the previous check
    return bytesEqual(bytes_ptr, prefix_ptr, prefix_len);
}

/// Str.drop_prefix - Returns string with prefix removed, or original if no match.
///
/// ## Ownership
/// - `string`: **borrows** - caller retains ownership
/// - `prefix`: **borrows** - caller retains ownership
/// - Returns: **seamless-slice** - shares data with input string
///
/// If prefix doesn't match, returns the original string.
/// If prefix matches, returns a seamless slice of the remaining portion.
/// The caller is responsible for retaining `string` when the result is owned.
pub fn strDropPrefix(
    string: RocStr,
    prefix: RocStr,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    if (!startsWith(string, prefix)) {
        return string;
    }

    const prefix_len = prefix.len();
    const new_len = string.len() - prefix_len;

    return substringUnsafe(string, prefix_len, new_len, roc_ops);
}

/// Drop a prefix using the same ASCII-caseless semantics as
/// `strCaselessAsciiEquals`.
///
/// On success, the returned `after` string is a retained seamless slice of
/// `string`. On failure, `after` is empty and the source string is not retained.
/// This shape is important for parser field dispatch: a miss must be only byte
/// comparison work, not temporary string construction or refcount traffic.
pub fn strDropPrefixCaselessAscii(
    string: RocStr,
    prefix: RocStr,
    roc_ops: *RocOps,
) DropPrefixCaselessAsciiResult {
    const string_len = string.len();
    const prefix_len = prefix.len();

    if (prefix_len > string_len) {
        return .{ .after = RocStr.empty(), .found = false };
    }

    if (!bytesCaselessAsciiEqualFast(string.asU8ptr(), prefix.asU8ptr(), prefix_len)) {
        return .{ .after = RocStr.empty(), .found = false };
    }

    const after_len = string_len - prefix_len;
    string.incref(1, roc_ops);
    return .{
        .after = substringUnsafe(string, prefix_len, after_len, roc_ops),
        .found = true,
    };
}

/// Str.drop_suffix - Returns string with suffix removed, or original if no match.
///
/// ## Ownership
/// - `string`: **borrows** - caller retains ownership
/// - `suffix`: **borrows** - caller retains ownership
/// - Returns: **seamless-slice** - shares data with input string
///
/// If suffix doesn't match, returns the original string.
/// If suffix matches, returns a seamless slice of the remaining portion.
/// The caller is responsible for retaining `string` when the result is owned.
pub fn strDropSuffix(
    string: RocStr,
    suffix: RocStr,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    if (!endsWith(string, suffix)) {
        return string;
    }

    const suffix_len = suffix.len();
    const new_len = string.len() - suffix_len;

    return substringUnsafe(string, 0, new_len, roc_ops);
}

// Str.repeat
/// TODO: Document repeatC.
pub fn repeatC(
    string: RocStr,
    count_u64: u64,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    const bytes_len = string.len();
    if (count_u64 == 0 or bytes_len == 0) {
        return RocStr.empty();
    }

    const count = std.math.cast(usize, count_u64) orelse {
        roc_ops.crash("Str.repeat count exceeds the platform address space");
    };
    const repeated_len = std.math.mul(usize, count, bytes_len) catch {
        roc_ops.crash("Str.repeat result length overflowed");
    };
    const bytes_ptr = string.asU8ptr();
    var ret_string = RocStr.allocate(repeated_len, roc_ops);
    const ret_bytes = ret_string.asU8ptrMut()[0..repeated_len];

    if (bytes_len == 1) {
        @memset(ret_bytes, bytes_ptr[0]);
        return ret_string;
    }

    @memcpy(ret_bytes[0..bytes_len], bytes_ptr[0..bytes_len]);
    var initialized = bytes_len;
    while (initialized < repeated_len) {
        const copy_len = @min(initialized, repeated_len - initialized);
        @memcpy(
            ret_bytes[initialized..][0..copy_len],
            ret_bytes[0..copy_len],
        );
        initialized += copy_len;
    }

    return ret_string;
}

test "repeatC: empty string short-circuits" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const repeated = repeatC(RocStr.empty(), std.math.maxInt(u64), test_env.getOps());
    defer repeated.decref(test_env.getOps());

    try std.testing.expect(repeated.eql(RocStr.empty()));
}

test "repeatC: fills single-byte repetitions in bulk" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const repeated = repeatC(RocStr.fromSliceSmall("x"), 65536, test_env.getOps());
    defer repeated.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 65536), repeated.len());
    for (repeated.asSlice()) |byte| {
        try std.testing.expectEqual(@as(u8, 'x'), byte);
    }
}

test "repeatC: doubles multi-byte patterns without overlap" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const repeated = repeatC(RocStr.fromSliceSmall("abc"), 7, test_env.getOps());
    defer repeated.decref(test_env.getOps());

    try std.testing.expect(repeated.eqlSlice("abcabcabcabcabcabcabc"));
}

/// Str.endsWith
pub fn endsWith(string: RocStr, suffix: RocStr) callconv(.c) bool {
    const bytes_len = string.len();
    const bytes_ptr = string.asU8ptr();

    const suffix_len = suffix.len();
    const suffix_ptr = suffix.asU8ptr();

    if (suffix_len > bytes_len) {
        return false;
    }

    const offset: usize = bytes_len - suffix_len;
    return std.mem.eql(u8, bytes_ptr[offset..bytes_len], suffix_ptr[0..suffix_len]);
}

/// Str.concat - concatenates two strings.
///
/// ## Ownership
/// - `arg1`: **consumes** - may be reallocated if capacity insufficient
/// - `arg2`: **borrows** - caller retains ownership (not decrefd here)
/// - Returns: **independent** or **copy-on-write** depending on arg1's capacity
///
/// Note: arg1 is owned and may be returned directly if arg2 is empty,
/// or reallocated to accommodate the combined content. Growth takes at least
/// the next geometric capacity step so repeated concatenation is
/// amortized-linear in the bytes produced.
///
/// An `.InPlace` update mode means the caller proved arg1 unique, so the
/// runtime uniqueness check inside the reallocation is skipped. Small strings
/// have no refcount, so the mode only affects big strings.
pub fn strConcatC(
    arg1: RocStr,
    arg2: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return @call(.always_inline, strConcat, .{ arg1, arg2, update_mode, roc_ops });
}

/// See strConcatC for ownership documentation.
pub fn strConcat(
    arg1: RocStr,
    arg2: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) RocStr {
    // NOTE: we don't special-case the first argument being empty. That is because it is owned and
    // may have sufficient capacity to store the rest of the list.
    if (arg2.isEmpty() and arg1.isExclusive(update_mode)) {
        // The first argument is owned and nobody else holds its allocation, so
        // the result can be that value itself. Handing back a *shared* value
        // here would break the op's `result_unique` claim (`base/LowLevel.zig`)
        // and let ARC treat a shared allocation as freshly owned; a shared
        // first argument falls through to the copying path below.
        return arg1;
    } else {
        const combined_length = arg1.len() +| arg2.len();

        if (arg1.isSmallStr() and combined_length < SMALL_STRING_SIZE) {
            if (arg2.isSmallStr()) return concatSmall(arg1, arg2, combined_length);
            // A small first argument and a big (or sliced) second into a small
            // result: both written once into an empty (zeroed) small string. A
            // small `arg1` owns no allocation, so there is nothing to release.
            const arg1_length = arg1.len();
            var small = RocStr.empty();
            const dest: [*]u8 = @ptrCast(&small);
            @memcpy(dest[0..arg1_length], arg1.asU8ptr()[0..arg1_length]);
            @memcpy(dest[arg1_length..combined_length], arg2.asU8ptr()[0..arg2.len()]);
            dest[SMALL_STRING_SIZE - 1] = RocStr.smallStrFlagByte(combined_length);
            return small;
        }

        var result = arg1.reallocateForAppend(combined_length, update_mode, roc_ops);
        const src = arg2.asU8ptr()[0..arg2.len()];
        const dest = result.asU8ptrMut()[arg1.len()..combined_length];
        // `arg2` may be a seamless slice into the buffer `result` reuses.
        @memmove(dest, src);

        return result;
    }
}

/// A small string's three words, its first byte lowest. Kept as words, never
/// one 192-bit integer: LLVM shifts an integer wider than two registers by a
/// run-time amount through a stack temporary, and once this is inlined every
/// call site keeps its own (a recursive caller's frame grew by them,
/// test/fx/DeepStackParallel.roc).
pub const SmallWords = [3]usize;
const word_bits = @bitSizeOf(usize);
const WordShift = std.math.Log2Int(usize);

// The word arithmetic below (`concatSmall`) puts a string's
// first byte in the lowest bits of its first word, which holds only where the
// target is little-endian. A big-endian target fails here instead of
// scrambling every small concat.
comptime {
    if (builtin.cpu.arch.endian() != .little) {
        @compileError("small-string concat works on words in little-endian byte order");
    }
}

/// A small string's words, its bytes past the length and its flag byte as
/// they are.
pub inline fn smallWords(string: RocStr) SmallWords {
    return .{ @intFromPtr(string.bytes), string.capacity_or_alloc_ptr, string.length };
}

/// The small string whose words are `words`, the flag byte among them.
pub inline fn smallFromWords(words: SmallWords) RocStr {
    return .{
        .bytes = @ptrFromInt(words[0]),
        .capacity_or_alloc_ptr = words[1],
        .length = words[2],
    };
}

const DoubleWord = @Int(.unsigned, 2 * word_bits);
const DoubleWordShift = std.math.Log2Int(DoubleWord);

comptime {
    std.debug.assert(SMALL_STRING_SIZE == 3 * @sizeOf(usize));
}

/// Two small strings whose result is small, in whole words, with little
/// enough code to inline at every call site: the first masked to its length,
/// the second shifted up by it, and the result masked once to its own
/// length, which also clears whatever of the second lay past its length (its
/// flag byte too). Each shift is of the first two words as one integer of
/// twice their width, which a target does in registers; the masks come from
/// a table. No byte copies, and no wide load waiting on narrow stores.
pub inline fn concatSmall(arg1: RocStr, arg2: RocStr, combined_length: usize) RocStr {
    std.debug.assert(arg1.isSmallStr() and arg2.isSmallStr());
    std.debug.assert(combined_length < SMALL_STRING_SIZE);
    const first = smallWords(arg1);
    const first_mask = smallMask(arg1.len());
    const second = smallShiftedUpBytes(smallWords(arg2), arg1.len());
    const result_mask = smallMask(combined_length);
    var words: SmallWords = undefined;
    inline for (0..3) |index| {
        words[index] = ((first[index] & first_mask[index]) | second[index]) & result_mask[index];
    }
    words[2] |= @as(usize, RocStr.smallStrFlagByte(combined_length)) << (word_bits - 8);
    return smallFromWords(words);
}

/// The words of a small string whose first `length` bytes are all ones and
/// the rest zero. A table, so a mask at an inlined call site is three loads
/// of read-only data rather than shifts and selects (code LLVM weighs
/// against inlining).
inline fn smallMask(length: usize) SmallWords {
    std.debug.assert(length < SMALL_STRING_SIZE);
    return small_masks[length];
}

const small_masks: [SMALL_STRING_SIZE]SmallWords = blk: {
    var masks: [SMALL_STRING_SIZE]SmallWords = undefined;
    for (&masks, 0..) |*mask, length| {
        var bytes: [SMALL_STRING_SIZE]u8 = @splat(0);
        for (bytes[0..length]) |*byte| byte.* = 0xff;
        mask.* = @bitCast(bytes);
    }
    break :blk masks;
};

/// `words` shifted up by `byte_count` bytes, what passes the top dropped. A
/// shift of less than a word moves all three, the third by a funnel from
/// the second; a longer one leaves the third word's bytes past the top, so
/// the first two shifted as one integer, a word up, are all that remain.
inline fn smallShiftedUpBytes(words: SmallWords, byte_count: usize) SmallWords {
    std.debug.assert(byte_count < SMALL_STRING_SIZE);
    const word_bytes = @sizeOf(usize);
    const within_first_word = byte_count < word_bytes;
    const first_two = @as(DoubleWord, words[0]) | (@as(DoubleWord, words[1]) << word_bits);
    const two_bits: DoubleWordShift = @intCast(8 * (byte_count - @as(usize, if (within_first_word) 0 else word_bytes)));
    const shifted = first_two << two_bits;
    const low: usize = @truncate(shifted);
    const high: usize = @truncate(shifted >> word_bits);
    // `words[1] >> (word_bits - word_bits_shift)`, zero when the shift is zero.
    const word_bits_shift: WordShift = @intCast(8 * (byte_count % word_bytes));
    const third = (words[2] << word_bits_shift) | ((words[1] >> 1) >> (word_bits - 1 - word_bits_shift));
    return if (within_first_word) .{ low, high, third } else .{ 0, low, high };
}

/// Str.contains
pub fn strContains(haystack: RocStr, needle: RocStr) callconv(.c) bool {
    return std.mem.find(u8, haystack.asSlice(), needle.asSlice()) != null;
}

/// TODO: Document RocListStr.
pub const RocListStr = extern struct {
    list_elements: ?[*]RocStr,
    list_length: usize,
    list_capacity_or_alloc_ptr: usize,
};

/// Str.joinWith - joins a list of strings with a separator.
///
/// ## Ownership
/// - `list`: **consumes** - elements are borrowed, list is consumed
/// - `separator`: **borrows** - caller retains ownership
/// - Returns: **independent** - new allocation containing joined result
pub fn strJoinWithC(
    list: RocList,
    separator: RocStr,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    const list_elements: ?[*]RocStr = if (list.bytes) |bytes|
        utils.alignedPtrCast([*]RocStr, bytes, @src())
    else
        null;
    const roc_list_str = RocListStr{
        .list_elements = list_elements,
        .list_length = list.length,
        .list_capacity_or_alloc_ptr = list.capacity_or_alloc_ptr,
    };

    const result = @call(.always_inline, strJoinWith, .{ roc_list_str, separator, roc_ops });

    // Decref the consumed list. The list owns each element string, so when it is
    // unique we decref the elements before freeing the backing allocation.
    //
    // We do this inline with direct `RocStr.decref` calls rather than handing a
    // `&strDecref` callback to `RocList.decref`. Taking the address of that
    // internal builtin and calling it through a pointer is misresolved by the
    // COFF linker: the function pointer ends up aimed into `.rdata` instead of
    // `.text`, so the element loop never runs and every heap element string
    // leaks (verified on x64win). Direct calls relocate correctly, and this
    // mirrors `RocList.decref`'s own element-teardown logic for `List Str`.
    // Full teardown is slice-correct because getAllocationElementCount(true)
    // returns the whole backing allocation length for seamless slices. This is
    // intentionally kept as direct RocStr.decref calls rather than a callback
    // into RocList.decref because COFF misresolved that callback on x64win.
    if (list.isExclusive(.Immutable, roc_ops)) {
        if (list.getAllocationDataPtr(roc_ops)) |source| {
            const count = list.getAllocationElementCount(true, roc_ops);
            const elems: [*]RocStr = utils.alignedPtrCast([*]RocStr, source, @src());
            var i: usize = 0;
            while (i < count) : (i += 1) {
                elems[i].decref(roc_ops);
            }
        }
    }
    // Free the list's backing allocation. We pass elements_refcounted=true so the
    // allocation header is located the same way it was at allocation time; the
    // elements themselves were already decref'd above.
    utils.decref(
        list.getAllocationDataPtr(roc_ops),
        list.capacity_or_alloc_ptr,
        @alignOf(RocStr),
        true,
        .atomic,
        roc_ops,
    );

    return result;
}

/// See strJoinWithC for ownership documentation.
pub fn strJoinWith(
    list: RocListStr,
    separator: RocStr,
    roc_ops: *RocOps,
) RocStr {
    const len = list.list_length;

    if (len == 0) {
        return RocStr.empty();
    } else {
        const ptr = @as([*]RocStr, @ptrCast(list.list_elements));
        const slice: []RocStr = ptr[0..len];

        const total_size = joinedLength(slice, separator.len());

        var result = RocStr.allocate(total_size, roc_ops);
        const result_ptr = result.asU8ptrMut();

        var offset: usize = 0;
        for (slice[0 .. len - 1]) |substr| {
            substr.memcpy(result_ptr + offset);
            offset += substr.len();

            separator.memcpy(result_ptr + offset);
            offset += separator.len();
        }

        const substr = slice[len - 1];
        substr.memcpy(result_ptr + offset);

        return result;
    }
}

/// Byte length of `strs` joined by a separator. Saturates so an impossible
/// size reaches the allocation guard instead of wrapping to a buffer the
/// copies overrun. `strs` must not be empty.
fn joinedLength(strs: []const RocStr, separator_len: usize) usize {
    var total: usize = 0;
    for (strs) |str| total +|= str.len();
    return total +| separator_len *| (strs.len - 1);
}

/// An interpolated literal's parts written once: the lengths summed, one
/// small or heap string allocated, each part copied in. Every part is
pub inline fn copyStrBytesSmall(dest: [*]u8, src: [*]const u8, len: usize) void {
    var i: usize = 0;
    while (i + @sizeOf(u64) <= len) : (i += @sizeOf(u64)) {
        const word = mem.readInt(u64, src[i..][0..@sizeOf(u64)], .little);
        mem.writeInt(u64, dest[i..][0..@sizeOf(u64)], word, .little);
    }
    while (i < len) : (i += 1) {
        dest[i] = src[i];
    }
}

inline fn copyStrBytesFast(dest: [*]u8, src: [*]const u8, len: usize) void {
    if (len <= 64) {
        copyStrBytesSmall(dest, src, len);
    } else {
        @memcpy(dest[0..len], src[0..len]);
    }
}

/// Concatenate a slice of parts into one freshly allocated `RocStr`.
/// Every part is borrowed. The length saturates so an impossible total
/// reaches the allocation guard instead of wrapping to a buffer the copies
/// overrun.
pub fn strFromParts(parts: []const RocStr, roc_ops: *RocOps) RocStr {
    var total: usize = 0;
    for (parts) |part| total +|= part.len();
    var result = RocStr.allocate(total, roc_ops);
    const dest = result.asU8ptrMut();
    var offset: usize = 0;
    for (parts) |part| {
        const part_len = part.len();
        copyStrBytesFast(dest + offset, part.asU8ptr(), part_len);
        offset += part_len;
    }
    return result;
}

/// Heap allocation path for `strFromParts2` when `total >= @sizeOf(RocStr)`.
pub noinline fn strFromParts2Big(
    out: *RocStr,
    a: *const RocStr,
    b: *const RocStr,
    len_a: usize,
    len_b: usize,
    total: usize,
    roc_ops: *RocOps,
) void {
    const result = RocStr.allocateBig(total, total, roc_ops);
    const dest = result.bytes.?;
    copyStrBytesFast(dest, a.asU8ptr(), len_a);
    copyStrBytesFast(dest + len_a, b.asU8ptr(), len_b);
    out.* = result;
}

/// Heap allocation path for `strFromParts3` when `total >= @sizeOf(RocStr)`.
pub noinline fn strFromParts3Big(
    out: *RocStr,
    a: *const RocStr,
    b: *const RocStr,
    c: *const RocStr,
    len_a: usize,
    len_b: usize,
    len_c: usize,
    total: usize,
    roc_ops: *RocOps,
) void {
    const result = RocStr.allocateBig(total, total, roc_ops);
    const dest = result.bytes.?;
    copyStrBytesFast(dest, a.asU8ptr(), len_a);
    copyStrBytesFast(dest + len_a, b.asU8ptr(), len_b);
    copyStrBytesFast(dest + len_a + len_b, c.asU8ptr(), len_c);
    out.* = result;
}

/// Concatenate 2 borrowed `RocStr` parts directly by pointer without copying
/// them into a temporary stack array.
pub fn strFromParts2(a: *const RocStr, b: *const RocStr, roc_ops: *RocOps) RocStr {
    var out: RocStr = undefined;
    const len_a = a.len();
    const len_b = b.len();
    const total = len_a +| len_b;
    if (total >= SMALL_STRING_SIZE) {
        strFromParts2Big(&out, a, b, len_a, len_b, total, roc_ops);
        return out;
    }
    out = RocStr.empty();
    const dest = out.asU8ptrMut();
    copyStrBytesSmall(dest, a.asU8ptr(), len_a);
    copyStrBytesSmall(dest + len_a, b.asU8ptr(), len_b);
    dest[SMALL_STRING_SIZE - 1] = RocStr.smallStrFlagByte(total);
    return out;
}

/// Concatenate 3 borrowed `RocStr` parts directly by pointer without copying
/// them into a temporary stack array.
pub fn strFromParts3(a: *const RocStr, b: *const RocStr, c: *const RocStr, roc_ops: *RocOps) RocStr {
    var out: RocStr = undefined;
    const len_a = a.len();
    const len_b = b.len();
    const len_c = c.len();
    const total = len_a +| len_b +| len_c;
    if (total >= SMALL_STRING_SIZE) {
        strFromParts3Big(&out, a, b, c, len_a, len_b, len_c, total, roc_ops);
        return out;
    }
    out = RocStr.empty();
    const dest = out.asU8ptrMut();
    copyStrBytesSmall(dest, a.asU8ptr(), len_a);
    copyStrBytesSmall(dest + len_a, b.asU8ptr(), len_b);
    copyStrBytesSmall(dest + len_a + len_b, c.asU8ptr(), len_c);
    dest[SMALL_STRING_SIZE - 1] = RocStr.smallStrFlagByte(total);
    return out;
}

test "strFromParts: small, big and empty parts, none and one" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const small = [_]RocStr{ RocStr.fromSliceSmall("12"), RocStr.fromSliceSmall("."), RocStr.fromSliceSmall("05") };
    const small_result = strFromParts(&small, ops);
    defer small_result.decref(ops);
    try std.testing.expect(small_result.isSmallStr());
    try std.testing.expectEqualStrings("12.05", small_result.asSlice());

    const big_text = "abcdefghijklmnopqrstuvwxyz0123456789";
    const big = [_]RocStr{ RocStr.fromSlice(big_text, ops), RocStr.fromSliceSmall(""), RocStr.fromSliceSmall("-"), RocStr.fromSlice(big_text, ops) };
    defer for (big) |part| part.decref(ops);
    const big_result = strFromParts(&big, ops);
    defer big_result.decref(ops);
    try std.testing.expect(!big_result.isSmallStr());
    try std.testing.expectEqualStrings(big_text ++ "-" ++ big_text, big_result.asSlice());

    const crossing = [_]RocStr{ RocStr.fromSliceSmall("12345678901"), RocStr.fromSliceSmall("123456789012"), RocStr.fromSliceSmall("x") };
    const crossing_result = strFromParts(&crossing, ops);
    defer crossing_result.decref(ops);
    try std.testing.expect(!crossing_result.isSmallStr());
    try std.testing.expectEqualStrings("12345678901123456789012x", crossing_result.asSlice());

    const none = [_]RocStr{};
    const none_result = strFromParts(&none, ops);
    try std.testing.expect(none_result.isSmallStr());
    try std.testing.expectEqualStrings("", none_result.asSlice());

    const one = [_]RocStr{RocStr.fromSliceSmall("only")};
    const one_result = strFromParts(&one, ops);
    try std.testing.expectEqualStrings("only", one_result.asSlice());

    // strFromParts2 / strFromParts3: small, 23/24B boundary, big (>64B), and empty parts.
    {
        const ns = RocStr.fromSliceSmall("analytics");
        const suf = RocStr.fromSliceSmall(".capture");
        const r2_small = strFromParts2(&ns, &suf, ops);
        defer r2_small.decref(ops);
        try std.testing.expect(r2_small.isSmallStr());
        try std.testing.expectEqualStrings("analytics.capture", r2_small.asSlice());

        const b15 = RocStr.fromSliceSmall("123456789012345");
        const r2_23 = strFromParts2(&b15, &suf, ops);
        defer r2_23.decref(ops);
        try std.testing.expect(r2_23.isSmallStr());
        try std.testing.expectEqualStrings("123456789012345.capture", r2_23.asSlice());

        const b16 = RocStr.fromSliceSmall("1234567890123456");
        const r2_24 = strFromParts2(&b16, &suf, ops);
        defer r2_24.decref(ops);
        try std.testing.expect(!r2_24.isSmallStr());
        try std.testing.expectEqualStrings("1234567890123456.capture", r2_24.asSlice());

        const sep = RocStr.fromSliceSmall(":");
        const p3 = RocStr.fromSliceSmall("42");
        const r3_small = strFromParts3(&ns, &sep, &p3, ops);
        defer r3_small.decref(ops);
        try std.testing.expect(r3_small.isSmallStr());
        try std.testing.expectEqualStrings("analytics:42", r3_small.asSlice());

        const long_text = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789";
        const long_part = RocStr.fromSlice(long_text, ops);
        defer long_part.decref(ops);
        const r3_big = strFromParts3(&long_part, &sep, &long_part, ops);
        defer r3_big.decref(ops);
        try std.testing.expect(!r3_big.isSmallStr());
        try std.testing.expectEqualStrings(long_text ++ ":" ++ long_text, r3_big.asSlice());
    }
}

/// Str.toUtf8 - converts a string to a list of UTF-8 bytes.
///
/// ## Ownership
/// - `arg`: **borrows** - caller retains ownership
/// - Returns: **seamless-slice** - shares underlying data with input string
///
/// For heap strings, the returned list shares the same underlying allocation
/// as the input string. This function calls `incref` on the allocation to
/// account for the new reference. Small strings are copied to a new allocation.
///
/// The caller must decref the argument after call (we borrowed it but added
/// a reference to its data via the returned list).
pub fn strToUtf8C(
    arg: RocStr,
    roc_ops: *RocOps,
) callconv(.c) RocList {
    return strToBytes(arg, roc_ops);
}

inline fn strToBytes(
    arg: RocStr,
    roc_ops: *RocOps,
) RocList {
    const length = arg.len();
    if (length == 0) {
        return RocList.empty();
    } else if (arg.isSmallStr()) {
        const ptr = @import("utils.zig").allocateWithRefcount(length, RocStr.alignment, false, roc_ops);

        @memcpy(ptr[0..length], arg.asU8ptr()[0..length]);

        return RocList{ .length = length, .bytes = ptr, .capacity_or_alloc_ptr = RocList.encodeCapacity(length) };
    } else {
        // The returned list shares the same underlying allocation as the string.
        // We must incref the allocation since there's now an additional reference to it.
        arg.incref(1, roc_ops);
        const list_capacity_or_alloc_ptr = if (arg.isSeamlessSlice()) blk: {
            const alloc_ptr = arg.getAllocationPtr() orelse return RocList.empty();
            break :blk RocList.encodeSliceAllocationPtr(alloc_ptr);
        } else arg.capacity_or_alloc_ptr;
        return RocList{ .length = length, .bytes = arg.bytes, .capacity_or_alloc_ptr = list_capacity_or_alloc_ptr };
    }
}

/// TODO
pub const FromUtf8Try = extern struct {
    byte_index: u64,
    string: RocStr,
    is_ok: bool,
    problem_code: Utf8ByteProblem,
};

/// TODO: Document fromUtf8C.
pub fn fromUtf8C(
    list: RocList,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) FromUtf8Try {
    return fromUtf8(list, update_mode, roc_ops);
}

const UNICODE_REPLACEMENT: u21 = 0xfffd;

/// Borrows bytes whose producer guarantees valid UTF-8. No validation scan is
/// needed: copy inline output, or retain and share the existing byte allocation.
pub fn fromUtf8Validated(list: RocList, roc_ops: *RocOps) callconv(.c) RocStr {
    const len = list.len();
    if (len == 0) return RocStr.empty();
    if (RocStr.fitsInSmallStr(len)) return RocStr.fromSliceSmall(list.bytes.?[0..len]);
    list.incref(1, false, roc_ops);
    return .{ .bytes = list.bytes, .length = len, .capacity_or_alloc_ptr = list.capacity_or_alloc_ptr };
}

/// Largest lossy UTF-8 output the Roc wide-UTF decoders route to the scalar
/// short path. Matches the 64-bit inline capacity and `wide_utf_short_max_bytes`
/// in Builtin.roc; on 32-bit targets output above the inline capacity allocates once.
pub const WIDE_UTF_SHORT_MAX_BYTES = 23;

/// Borrows bytes whose lossy UTF-8 output was already sized to at most
/// WIDE_UTF_SHORT_MAX_BYTES. Bulk decoding remains in checked Roc SIMD code.
fn fromWideUtfShort(comptime Unit: type, comptime endian: std.builtin.Endian, list: RocList, roc_ops: *RocOps) RocStr {
    const len = list.len();
    if (len == 0) return RocStr.empty();
    const bytes = list.bytes.?[0..len];
    const unit_width = @sizeOf(Unit);
    var buffer: [WIDE_UTF_SHORT_MAX_BYTES]u8 = undefined;
    var written: usize = 0;
    var index: usize = 0;
    while (index < bytes.len) {
        var scalar: u21 = UNICODE_REPLACEMENT;
        if (bytes.len - index < unit_width) {
            index = bytes.len;
        } else {
            const unit = std.mem.readInt(Unit, bytes[index..][0..unit_width], endian);
            index += unit_width;
            if (Unit == u16) {
                if (unit >= 0xd800 and unit <= 0xdbff) {
                    if (bytes.len - index >= unit_width) {
                        const low = std.mem.readInt(Unit, bytes[index..][0..unit_width], endian);
                        if (low >= 0xdc00 and low <= 0xdfff) {
                            scalar = 0x10000 + ((@as(u21, unit) - 0xd800) << 10) + (low - 0xdc00);
                            index += unit_width;
                        }
                    }
                } else if (unit < 0xdc00 or unit > 0xdfff) {
                    scalar = unit;
                }
            } else if (unit <= 0x10ffff and (unit < 0xd800 or unit > 0xdfff)) {
                scalar = @intCast(unit);
            }
        }
        const width = unicode.utf8CodepointSequenceLength(scalar) catch unreachable; // scalar is U+FFFD or a decoded value at most 0x10FFFF outside the surrogate range
        std.debug.assert(buffer.len - written >= width);
        written += unicode.utf8Encode(scalar, buffer[written..]) catch unreachable; // scalar is U+FFFD or a decoded value at most 0x10FFFF outside the surrogate range
    }
    return RocStr.init(&buffer, written, roc_ops);
}

/// Lossy fixed-order UTF-16 byte decode for output already sized to at most 23 bytes.
pub fn fromUtf16LeShort(list: RocList, roc_ops: *RocOps) callconv(.c) RocStr {
    return fromWideUtfShort(u16, .little, list, roc_ops);
}

/// Lossy fixed-order UTF-16 byte decode for output already sized to at most 23 bytes.
pub fn fromUtf16BeShort(list: RocList, roc_ops: *RocOps) callconv(.c) RocStr {
    return fromWideUtfShort(u16, .big, list, roc_ops);
}

/// Lossy fixed-order UTF-32 byte decode for output already sized to at most 23 bytes.
pub fn fromUtf32LeShort(list: RocList, roc_ops: *RocOps) callconv(.c) RocStr {
    return fromWideUtfShort(u32, .little, list, roc_ops);
}

/// Lossy fixed-order UTF-32 byte decode for output already sized to at most 23 bytes.
pub fn fromUtf32BeShort(list: RocList, roc_ops: *RocOps) callconv(.c) RocStr {
    return fromWideUtfShort(u32, .big, list, roc_ops);
}

test "short wide UTF decoding: explicit byte order, replacements, and pairs" {
    var env = TestEnv.init(testing.allocator);
    defer env.deinit();
    const Case = struct { bytes: []const u8, expected: []const u8 };
    inline for (.{ .{ u16, fromUtf16LeShort, fromUtf16BeShort }, .{ u32, fromUtf32LeShort, fromUtf32BeShort } }) |spec| {
        const Unit = spec[0];
        const cases = if (Unit == u16) [_]Case{
            .{ .bytes = &.{}, .expected = "" },
            .{ .bytes = &.{ 82, 0, 111, 0, 99, 0, 0x3d, 0xd8, 0x26, 0xdc }, .expected = "Roc🐦" },
            .{ .bytes = &.{ 65, 0, 0, 0xd8, 66, 0 }, .expected = "A�B" },
            .{ .bytes = &.{ 0, 0xdc, 0, 0xd8 }, .expected = "��" },
            .{ .bytes = &.{ 0xff, 0xfe }, .expected = "\u{feff}" },
        } else [_]Case{
            .{ .bytes = &.{}, .expected = "" },
            .{ .bytes = &.{ 0x26, 0xf4, 1, 0 }, .expected = "🐦" },
            .{ .bytes = &.{ 65, 0, 0, 0, 0, 0xd8, 0, 0 }, .expected = "A�" },
            .{ .bytes = &.{ 0, 0, 0x11, 0, 255, 255, 255, 255 }, .expected = "��" },
            .{ .bytes = &.{ 0xff, 0xfe, 0, 0 }, .expected = "\u{feff}" },
        };
        for (cases) |case| {
            inline for (.{ spec[1], spec[2] }, 0..) |decode, order| {
                var input: [32]u8 = undefined;
                @memcpy(input[0..case.bytes.len], case.bytes);
                if (order == 1) {
                    var i: usize = 0;
                    while (i < case.bytes.len) : (i += @sizeOf(Unit)) std.mem.reverse(u8, input[i..][0..@sizeOf(Unit)]);
                }
                const list = RocList{ .bytes = &input, .length = case.bytes.len, .capacity_or_alloc_ptr = RocList.encodeCapacity(case.bytes.len) };
                const result = decode(list, env.getOps());
                defer result.decref(env.getOps());
                try testing.expectEqualStrings(case.expected, result.asSlice());
            }
        }
    }
    inline for (.{ fromUtf16LeShort, fromUtf16BeShort, fromUtf32LeShort, fromUtf32BeShort }) |decode| {
        var input = [_]u8{65};
        const result = decode(.{ .bytes = &input, .length = 1, .capacity_or_alloc_ptr = RocList.encodeCapacity(1) }, env.getOps());
        defer result.decref(env.getOps());
        try testing.expectEqualStrings("�", result.asSlice());
    }
    try testing.expectEqual(@as(usize, 0), env.getAllocationCount());
}

test "short wide UTF decoding: inline capacity boundaries" {
    inline for (.{ .{ u16, fromUtf16LeShort, std.builtin.Endian.little }, .{ u16, fromUtf16BeShort, std.builtin.Endian.big }, .{ u32, fromUtf32LeShort, std.builtin.Endian.little }, .{ u32, fromUtf32BeShort, std.builtin.Endian.big } }) |spec| {
        const Unit = spec[0];
        for ([_]usize{ 0, 7, 8, 11, 12, 22, 23 }) |len| {
            var env = TestEnv.init(testing.allocator);
            defer env.deinit();
            var input: [WIDE_UTF_SHORT_MAX_BYTES * @sizeOf(Unit) + 1]u8 = undefined;
            for (0..len) |i| std.mem.writeInt(Unit, input[1 + i * @sizeOf(Unit) ..][0..@sizeOf(Unit)], 65, spec[2]);
            const list = RocList{ .bytes = input[1..].ptr, .length = len * @sizeOf(Unit), .capacity_or_alloc_ptr = RocList.encodeCapacity(len * @sizeOf(Unit)) };
            const result = spec[1](list, env.getOps());
            defer result.decref(env.getOps());
            var expected: [WIDE_UTF_SHORT_MAX_BYTES]u8 = undefined;
            @memset(&expected, 65);
            try testing.expectEqualStrings(expected[0..len], result.asSlice());
            try testing.expectEqual(@as(usize, if (RocStr.fitsInSmallStr(len)) 0 else 1), env.getAllocationCount());
        }
    }
}

/// Convert borrowed bytes to an owned string, replacing invalid UTF-8 with U+FFFD.
/// Valid UTF-8 shares the input allocation without copying.
///
/// Each ill-formed sequence becomes one U+FFFD. A sequence whose lead byte
/// announces a length (C0-DF: 2, E0-EF: 3, F0-F7: 4) consumes its lead byte and
/// the continuation bytes that follow it, up to the first byte that is not a
/// continuation byte or the end of the input; when all of its bytes are
/// continuation bytes, it consumes the whole announced length. Any other
/// non-ASCII byte (80-BF or F8-FF) consumes itself together with the run of
/// such bytes that follows it.
pub fn fromUtf8Lossy(
    list: RocList,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    if (list.len() == 0) {
        return RocStr.empty();
    }

    const bytes = @as([*]const u8, @ptrCast(list.bytes))[0..list.len()];
    const first_error = validateUtf8(bytes) orelse return fromValidUtf8List(list, .Immutable, roc_ops);

    const len = lossyUtf8(bytes, first_error.index, null);
    var str = RocStr.allocate(len, roc_ops);
    const written = lossyUtf8(bytes, first_error.index, str.asU8ptrMut()[0..len]);
    std.debug.assert(written == len);
    return str;
}

const REPLACEMENT_UTF8 = "\u{FFFD}";

/// Lossy UTF-8 output of `bytes`, whose first ill-formed sequence starts at
/// `first_error`. Returns the output length, and writes the output to `out`
/// when it is given.
fn lossyUtf8(bytes: []const u8, first_error: usize, out: ?[]u8) usize {
    if (out) |o| @memcpy(o[0..first_error], bytes[0..first_error]);
    var written = first_error;
    var i = first_error;
    while (i < bytes.len) {
        i += lossyReplacedLen(bytes, i);
        if (out) |o| @memcpy(o[written..][0..REPLACEMENT_UTF8.len], REPLACEMENT_UTF8);
        written += REPLACEMENT_UTF8.len;

        const rest = bytes[i..];
        const valid_len = if (validateUtf8(rest)) |err| err.index else rest.len;
        if (out) |o| @memcpy(o[written..][0..valid_len], rest[0..valid_len]);
        written += valid_len;
        i += valid_len;
    }
    return written;
}

/// Number of bytes one U+FFFD replaces for the ill-formed sequence starting at
/// `start` (see `fromUtf8Lossy`).
fn lossyReplacedLen(bytes: []const u8, start: usize) usize {
    const announced: usize = switch (bytes[start]) {
        0xC0...0xDF => 2,
        0xE0...0xEF => 3,
        0xF0...0xF7 => 4,
        0x00...0x7F => unreachable, // ASCII bytes are always well-formed, so no ill-formed sequence starts with one
        0x80...0xBF, 0xF8...0xFF => {
            var end = start + 1;
            while (end < bytes.len and isUtf8InvalidLeadByte(bytes[end])) end += 1;
            return end - start;
        },
    };
    for (1..announced) |k| {
        if (start + k == bytes.len or !isUtf8Continuation(bytes[start + k])) return k;
    }
    return announced;
}

fn isUtf8Continuation(byte: u8) bool {
    return byte & 0xC0 == 0x80;
}

/// Bytes that neither are ASCII nor announce a sequence length.
fn isUtf8InvalidLeadByte(byte: u8) bool {
    return (byte >= 0x80 and byte <= 0xBF) or byte >= 0xF8;
}

/// Convert borrowed bytes to an owned string, or report the first ill-formed
/// UTF-8 sequence (see `validateUtf8`).
pub fn fromUtf8(
    list: RocList,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) FromUtf8Try {
    if (list.len() == 0) {
        return FromUtf8Try{
            .is_ok = true,
            .string = RocStr.empty(),
            .byte_index = 0,
            .problem_code = Utf8ByteProblem.InvalidStartByte,
        };
    }
    const bytes = @as([*]const u8, @ptrCast(list.bytes))[0..list.len()];

    if (validateUtf8(bytes)) |err| {
        return FromUtf8Try{
            .is_ok = false,
            .string = RocStr.empty(),
            .byte_index = @intCast(err.index),
            .problem_code = err.problem,
        };
    }
    return FromUtf8Try{
        .is_ok = true,
        .string = fromValidUtf8List(list, update_mode, roc_ops),
        .byte_index = 0,
        .problem_code = Utf8ByteProblem.InvalidStartByte,
    };
}

/// Retain a validated, nonempty byte list for an independently owned string.
fn fromValidUtf8List(list: RocList, update_mode: UpdateMode, roc_ops: *RocOps) RocStr {
    // Increment first so `fromSubListUnsafe` cannot take over a unique
    // allocation that still belongs to the caller's borrowed list.
    list.incref(1, false, roc_ops);
    return RocStr.fromSubListUnsafe(list, 0, list.len(), update_mode, roc_ops);
}

pub const Utf8ByteProblem = utf8.Utf8ByteProblem;
pub const Utf8Error = utf8.Utf8Error;

/// The first ill-formed UTF-8 sequence in `bytes`, or null for well-formed
/// UTF-8 (see `utf8.validate`).
pub fn validateUtf8(bytes: []const u8) ?Utf8Error {
    return utf8.validate(bytes);
}

/// TODO
pub fn validateUtf8Bytes(
    bytes: [*]u8,
    length: usize,
    roc_ops: *RocOps,
) FromUtf8Try {
    return fromUtf8(RocList{ .bytes = bytes, .length = length, .capacity_or_alloc_ptr = RocList.encodeCapacity(length) }, .Immutable, roc_ops);
}

/// TODO
pub fn sliceHelp(
    bytes: [*]const u8,
    length: usize,
    roc_ops: *RocOps,
) RocList {
    if (length == 0) return RocList.empty();
    var list = RocList.list_allocate(RocStr.alignment, length, @sizeOf(u8), false, roc_ops);
    var list_bytes = list.bytes orelse unreachable; // list_allocate returns non-null bytes for the nonzero length checked above
    @memcpy(list_bytes[0..length], bytes[0..length]);
    list.length = length;

    return list;
}

/// TODO
pub fn toErrUtf8ByteResponse(index: usize, problem: Utf8ByteProblem) FromUtf8Try {
    return FromUtf8Try{ .is_ok = false, .string = RocStr.empty(), .byte_index = @as(u64, @intCast(index)), .problem_code = problem };
}

// NOTE on memory: the validate function consumes a RC token of the input. Since
// we freshly created it (in `sliceHelp`), it has only one RC token, and input list will be deallocated.
//
// If we tested with big strings, we'd have to deallocate the output string, but never the input list

/// TODO
pub fn isWhitespace(codepoint: u21) bool {
    // https://www.unicode.org/Public/UCD/latest/ucd/PropList.txt
    return switch (codepoint) {
        0x0009...0x000D => true, // control characters
        0x0020 => true, // space
        0x0085 => true, // control character
        0x00A0 => true, // no-break space
        0x1680 => true, // ogham space
        0x2000...0x200A => true, // en quad..hair space
        0x200E...0x200F => true, // left-to-right & right-to-left marks
        0x2028 => true, // line separator
        0x2029 => true, // paragraph separator
        0x202F => true, // narrow no-break space
        0x205F => true, // medium mathematical space
        0x3000 => true, // ideographic space

        else => false,
    };
}

/// Str.trim - removes leading and trailing whitespace.
///
/// ## Ownership
/// - `input_string`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** or **seamless-slice** depending on input
///
/// Behavior depends on input state:
/// - Empty string: returns empty (decrefs input if heap-allocated)
/// - Small string: creates new small string with trimmed bytes
/// - Unique with no leading whitespace: shrinks in place (same allocation)
/// - Otherwise: creates seamless slice pointing to trimmed region
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the big-string runtime uniqueness check is skipped.
pub fn strTrim(
    input_string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return trimWhitespace(true, true, input_string, update_mode, roc_ops);
}

/// Str.trim_start - removes leading whitespace.
///
/// ## Ownership
/// - `input_string`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** or **seamless-slice** depending on input
///
/// Behavior depends on input state:
/// - Empty string: returns empty (decrefs input if heap-allocated)
/// - Small string: creates new small string with trimmed bytes
/// - Unique with no leading whitespace: returns same allocation unchanged
/// - Otherwise: creates seamless slice pointing to trimmed region
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the big-string runtime uniqueness check is skipped.
pub fn strTrimStart(
    input_string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return trimWhitespace(true, false, input_string, update_mode, roc_ops);
}

/// Str.trim_end - removes trailing whitespace.
///
/// ## Ownership
/// - `input_string`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** - may be same allocation if unique
///
/// Behavior depends on input state:
/// - Empty string: returns empty (decrefs input if heap-allocated)
/// - Small string: creates new small string with trimmed bytes
/// - Unique: shrinks length in place (same allocation)
/// - Shared: creates seamless slice pointing to trimmed region
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the big-string runtime uniqueness check is skipped.
pub fn strTrimEnd(
    input_string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return trimWhitespace(false, true, input_string, update_mode, roc_ops);
}

/// Shared body of `strTrim`, `strTrimStart`, and `strTrimEnd`, removing
/// leading whitespace when `trim_start` and trailing whitespace when `trim_end`.
inline fn trimWhitespace(
    comptime trim_start: bool,
    comptime trim_end: bool,
    input_string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) RocStr {
    var string = input_string;

    if (string.isEmpty()) {
        string.decref(roc_ops);
        return RocStr.empty();
    }

    const bytes_ptr = string.asU8ptrMut();
    const original_len = string.len();

    const leading_bytes = if (trim_start) countLeadingWhitespaceBytes(string) else 0;
    if (trim_start and original_len == leading_bytes) {
        string.decref(roc_ops);
        return RocStr.empty();
    }

    const trailing_bytes = if (trim_end) countTrailingWhitespaceBytes(string) else 0;
    if (!trim_start and original_len == trailing_bytes) {
        string.decref(roc_ops);
        return RocStr.empty();
    }

    const new_len = original_len - leading_bytes - trailing_bytes;

    if (string.isSmallStr()) {
        // Just create another small string of the correct bytes.
        // No need to decref because it is a small string.
        return smallStringFromPtr(string.asU8ptr() + leading_bytes, new_len);
    } else if (leading_bytes == 0 and string.canReuseAllocation(update_mode)) {
        // Big and unique with no leading bytes to remove.
        // Just take ownership and shrink the length.
        var new_string = string;
        new_string.length = new_len;

        return new_string;
    } else if (string.isSeamlessSlice()) {
        // Already a seamless slice, just update the range.
        return RocStr{
            .bytes = bytes_ptr + leading_bytes,
            .capacity_or_alloc_ptr = string.capacity_or_alloc_ptr,
            .length = new_len,
        };
    } else {
        // Not unique or removing leading bytes, just make a slice.
        return RocStr{
            .bytes = bytes_ptr + leading_bytes,
            .capacity_or_alloc_ptr = RocStr.encodeSliceAllocationPtr(bytes_ptr),
            .length = new_len,
        };
    }
}

fn countLeadingWhitespaceBytes(string: RocStr) usize {
    var byte_count: usize = 0;

    const bytes = string.asU8ptr()[0..string.len()];
    var iter = unicode.Utf8View.initUnchecked(bytes).iterator();
    while (iter.nextCodepoint()) |codepoint| {
        if (isWhitespace(codepoint)) {
            byte_count += unicode.utf8CodepointSequenceLength(codepoint) catch break;
        } else {
            break;
        }
    }

    return byte_count;
}

fn countTrailingWhitespaceBytes(string: RocStr) usize {
    var byte_count: usize = 0;

    const bytes = string.asU8ptr()[0..string.len()];
    var iter = ReverseUtf8View.initUnchecked(bytes).iterator();
    while (iter.nextCodepoint()) |codepoint| {
        if (isWhitespace(codepoint)) {
            byte_count += unicode.utf8CodepointSequenceLength(codepoint) catch break;
        } else {
            break;
        }
    }

    return byte_count;
}

/// Shared body of `strWithAsciiLowercased` and `strWithAsciiUppercased`,
/// mapping every byte through `convert`.
inline fn strWithAsciiCase(
    comptime convert: fn (u8) u8,
    string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) RocStr {
    // Exclusive seamless slices may edit bytes inside their visible window: Str
    // elements are plain bytes, and refcount 1 means no other value can observe
    // the backing allocation. This is not an allocation-reuse decision.
    var new_str = if (string.isExclusive(update_mode))
        string
    else
        string.copyKeepingCapacity(string.len(), roc_ops);

    const new_str_bytes = new_str.asU8ptrMut()[0..string.len()];
    for (new_str_bytes) |*c| {
        c.* = convert(c.*);
    }
    return new_str;
}

/// Str.with_ascii_lowercased
///
/// Returns a string with all ASCII letters converted to lowercase.
///
/// ## Ownership
/// - `string`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** - may be same allocation if input was unique
///
/// If the input string is unique, modifies in place and returns it.
/// If shared, decrefs the input and allocates a new string.
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the runtime uniqueness check is skipped. Small strings always report
/// unique, so the mode changes nothing for them.
pub fn strWithAsciiLowercased(
    string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return strWithAsciiCase(ascii.toLower, string, update_mode, roc_ops);
}

/// Str.with_ascii_uppercased
///
/// Returns a string with all ASCII letters converted to uppercase.
///
/// ## Ownership
/// - `string`: **consumes** - caller loses ownership
/// - Returns: **copy-on-write** - may be same allocation if input was unique
///
/// If the input string is unique, modifies in place and returns it.
/// If shared, decrefs the input and allocates a new string.
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the runtime uniqueness check is skipped. Small strings always report
/// unique, so the mode changes nothing for them.
pub fn strWithAsciiUppercased(
    string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    return strWithAsciiCase(ascii.toUpper, string, update_mode, roc_ops);
}

/// TODO: Document strCaselessAsciiEquals.
pub fn strCaselessAsciiEquals(self: RocStr, other: RocStr) callconv(.c) bool {
    if (self.bytes == other.bytes and
        self.capacity_or_alloc_ptr == other.capacity_or_alloc_ptr and
        self.length == other.length)
    {
        return true;
    }

    const self_len = self.len();
    if (self_len != other.len()) return false;

    if (self_len > 0 and self_len < @sizeOf(u64) and self.isSmallStr() and other.isSmallStr()) {
        const left_word = std.mem.readInt(u64, self.asU8ptr()[0..@sizeOf(u64)], .little);
        const right_word = std.mem.readInt(u64, other.asU8ptr()[0..@sizeOf(u64)], .little);
        const active = (@as(u64, 1) << @intCast(self_len * 8)) - 1;
        return wordCaselessAsciiEqualMasked(left_word, right_word, active);
    }

    return bytesCaselessAsciiEqualFast(self.asU8ptr(), other.asU8ptr(), self_len);
}

inline fn bytesCaselessAsciiEqualFast(left: [*]const u8, right: [*]const u8, len: usize) bool {
    const word_size = @sizeOf(u64);

    var index: usize = 0;
    while (index + word_size <= len) : (index += word_size) {
        const left_word = std.mem.readInt(u64, left[index..][0..word_size], .little);
        const right_word = std.mem.readInt(u64, right[index..][0..word_size], .little);
        if (left_word != right_word and !wordCaselessAsciiEqual(left_word, right_word)) return false;
    }

    const tail_len = len - index;
    if (tail_len != 0) {
        const active = (@as(u64, 1) << @intCast(tail_len * 8)) - 1;
        const left_word = readTailU64(left, len, index, tail_len);
        const right_word = readTailU64(right, len, index, tail_len);
        return wordCaselessAsciiEqualMasked(left_word, right_word, active);
    }

    return true;
}

inline fn wordCaselessAsciiEqual(left: u64, right: u64) bool {
    return wordCaselessAsciiEqualMasked(left, right, std.math.maxInt(u64));
}

// SWAR = SIMD Within A Register. These routines compare eight independent byte
// lanes inside one u64. This is deliberately written in terms of fixed u64
// masks and shifts, not slice loops or higher-level ASCII helpers, because this
// is on a hot path for record-field dispatch in parsers such as HTTP headers.
//
// The machine shape we want is:
//   1. one unaligned 8-byte load from each string,
//   2. one xor to find differing bytes,
//   3. a small fixed sequence of integer mask operations,
//   4. no per-byte branch unless we are in the rare short non-small tail path.
//
// ASCII case-insensitive equality per byte is:
//   - equal bytes are always equal, even for punctuation, underscores, UTF-8
//     continuation bytes, or bytes with the high bit set;
//   - differing bytes must differ by exactly 0x20;
//   - bytes that differ by 0x20 are equal only when they are ASCII letters.
//
// This is intentionally narrower than "can I lowercase both whole words with
// bit 0x20?" We do not need to prove that exact-equal bytes are lowercase-safe.
// That matters for field names such as "x_auth_token" and for UTF-8 bytes that
// are identical on both sides.
//
// `MonoLlvmCodeGen.emitSwarCaselessAsciiEqualMasked` deliberately re-emits this
// exact bit-twiddle as inline LLVM IR for static record-field dispatch rather
// than calling this builtin. The two must agree byte-for-byte;
// `swar_caseless_word_vectors` pins this Zig side, and the LLVM emitter is
// pinned end-to-end through caseless field dispatch by
// `src/cli/test/http_header_decoder_platform_test.zig`.
const SWAR_ONES: u64 = 0x0101010101010101;
const SWAR_LOW7: u64 = 0x7f7f7f7f7f7f7f7f;
const SWAR_HIGHS: u64 = 0x8080808080808080;
const SWAR_ASCII_CASE: u64 = 0x2020202020202020;

inline fn swarSplat(byte: u8) u64 {
    return @as(u64, byte) * SWAR_ONES;
}

// Return 0x80 in each byte lane where that lane is zero, else 0x00.
//
// This is the classic has-zero-byte trick, expressed so the optimizer sees a
// fixed u64 dataflow. Masking with SWAR_LOW7 keeps carries inside each 7-bit
// lane from depending on the input high bit; OR-ing the original word back in
// makes non-ASCII bytes non-zero for this predicate.
inline fn swarZeroHigh(word: u64) u64 {
    return ~(((word & SWAR_LOW7) + SWAR_LOW7) | word) & SWAR_HIGHS;
}

// Return 0x80 in each byte lane equal to `byte`, else 0x00.
inline fn swarByteEq(word: u64, byte: u8) u64 {
    return swarZeroHigh(word ^ swarSplat(byte));
}

// Return 0x80 in each ASCII byte lane >= `lo`, else 0x00. High-bit bytes are
// always rejected. This is used only after the xor has proved that a lane differs
// by 0x20, so the only remaining question is whether that lane is a letter.
inline fn swarByteGeAscii(word: u64, lo: u8) u64 {
    return ((word & SWAR_LOW7) + swarSplat(0x80 - lo)) & ~word & SWAR_HIGHS;
}

// Return 0x80 in each ASCII byte lane <= `hi`, else 0x00. High-bit bytes are
// always rejected.
inline fn swarByteLeAscii(word: u64, hi: u8) u64 {
    return ~(((word & SWAR_LOW7) + swarSplat(0x7f - hi)) | word) & SWAR_HIGHS;
}

inline fn swarByteInAsciiRange(word: u64, lo: u8, hi: u8) u64 {
    return swarByteGeAscii(word, lo) & swarByteLeAscii(word, hi);
}

inline fn wordCaselessAsciiEqualMasked(left: u64, right: u64, active: u64) bool {
    // `active` has 0xff in the byte lanes that belong to the logical string and
    // 0x00 in ignored lanes. Full 8-byte chunks pass all ones; tails pass a low
    // byte mask. Masking the xor here means inactive tail bytes behave exactly
    // like equal bytes and disappear from all later predicates.
    const diff = (left ^ right) & active;
    if (diff == 0) return true;

    // Convert the active byte mask into one high bit per active lane. All SWAR
    // predicates below produce the same shape: 0x80 for "this lane passed."
    const active_highs = active & SWAR_HIGHS;

    // First prove that every active byte lane is either identical or differs by
    // exactly the ASCII case bit. If any lane differs by another amount, the
    // words cannot be caseless-ASCII-equal. This rejects cases such as "_" vs
    // "\x7f" before any alphabetic range test can accidentally accept them.
    const exact_bytes = swarZeroHigh(diff) & active_highs;
    const case_diff_bytes = swarByteEq(diff, 0x20) & active_highs;
    if ((exact_bytes | case_diff_bytes) != active_highs) return false;

    // Only lanes that differ by 0x20 need to be letters. Exact-equal lanes can
    // be anything at all, including underscores, dashes, digits, punctuation, or
    // non-ASCII UTF-8 bytes.
    //
    // It is enough to test `left | 0x20` because a byte pair whose xor is 0x20
    // has the same lowercase value on either side if it is an ASCII letter.
    const left_lower = left | SWAR_ASCII_CASE;
    const left_alpha = swarByteInAsciiRange(left_lower, 'a', 'z') & active_highs;
    return (case_diff_bytes & ~left_alpha) == 0;
}

/// One shared caseless-ASCII-equality test vector. `left` and `right` are the
/// eight bytes of each SWAR word (lane 0 first, little-endian); `active_len` is
/// how many low lanes carry real string bytes—the remaining high lanes are
/// ignored, exactly as a partial-word tail mask ignores them. `expected` is the
/// caseless-ASCII-equal answer. This set drives `wordCaselessAsciiEqualMasked`
/// here and documents the exact behavior the LLVM emitter
/// (`MonoLlvmCodeGen.emitSwarCaselessAsciiEqualMasked`) must reproduce.
pub const CaselessWordVector = struct {
    left: [8]u8,
    right: [8]u8,
    active_len: u8,
    expected: bool,
};

/// Word-at-a-time caseless-equality vectors covering equal bytes, ASCII letters
/// differing by case in both directions, bytes differing only in the 0x20 bit
/// that are NOT letters (must be unequal), high-bit bytes, embedded NULs, and
/// partial-word masks. Both the Zig builtin and the inline LLVM emitter must
/// agree with every row.
pub const swar_caseless_word_vectors = [_]CaselessWordVector{
    // Fully identical words are equal, punctuation and digits included.
    .{ .left = "abcdefgh".*, .right = "abcdefgh".*, .active_len = 8, .expected = true },
    .{ .left = "12_-+={}".*, .right = "12_-+={}".*, .active_len = 8, .expected = true },
    // ASCII letters differing only by case fold in both directions per lane.
    .{ .left = "aBcDeFgH".*, .right = "AbCdEfGh".*, .active_len = 8, .expected = true },
    .{ .left = "Hello123".*, .right = "hELLO123".*, .active_len = 8, .expected = true },
    // Case-fold at the alphabet boundaries a/z.
    .{ .left = "azAZazAZ".*, .right = "AZazAZaz".*, .active_len = 8, .expected = true },
    // Bytes differing by 0x20 that are NOT ASCII letters must be unequal:
    // '[' (0x5B) vs '{' (0x7B) sit just outside the letter range.
    .{ .left = "[bcdefgh".*, .right = "{bcdefgh".*, .active_len = 8, .expected = false },
    // '@' (0x40) vs '`' (0x60): just below 'A'/'a'.
    .{ .left = "@bcdefgh".*, .right = "`bcdefgh".*, .active_len = 8, .expected = false },
    // '_' (0x5F) vs DEL (0x7F): differ by 0x20, neither a letter.
    .{ .left = "_bcdefgh".*, .right = .{ 0x7F, 'b', 'c', 'd', 'e', 'f', 'g', 'h' }, .active_len = 8, .expected = false },
    // A lane differing by something other than 0x20 is unequal.
    .{ .left = "abcdefgh".*, .right = "abcdifgh".*, .active_len = 8, .expected = false },
    // High-bit bytes: identical high-bit bytes are equal (exact-equal lanes
    // accept anything), but high-bit bytes differing by 0x20 are not letters.
    .{ .left = .{ 0x80, 0x81, 0x82, 0x83, 0x84, 0x85, 0x86, 0x87 }, .right = .{ 0x80, 0x81, 0x82, 0x83, 0x84, 0x85, 0x86, 0x87 }, .active_len = 8, .expected = true },
    .{ .left = .{ 0x80, 'b', 'c', 'd', 'e', 'f', 'g', 'h' }, .right = .{ 0xA0, 'b', 'c', 'd', 'e', 'f', 'g', 'h' }, .active_len = 8, .expected = false },
    // Embedded NULs: equal NUL lanes are equal; NUL (0x00) vs space (0x20)
    // differ by 0x20 but are not letters, so unequal.
    .{ .left = .{ 'a', 0x00, 'c', 0x00, 'e', 'f', 'g', 'h' }, .right = .{ 'a', 0x00, 'c', 0x00, 'e', 'f', 'g', 'h' }, .active_len = 8, .expected = true },
    .{ .left = .{ 0x00, 'b', 'c', 'd', 'e', 'f', 'g', 'h' }, .right = .{ 0x20, 'b', 'c', 'd', 'e', 'f', 'g', 'h' }, .active_len = 8, .expected = false },
    // Digit vs control byte differing by 0x20: '0' (0x30) vs DLE (0x10).
    .{ .left = "0bcdefgh".*, .right = .{ 0x10, 'b', 'c', 'd', 'e', 'f', 'g', 'h' }, .active_len = 8, .expected = false },
    // Partial-word masks: only the active low lanes participate. Here the
    // inactive high lanes differ arbitrarily but must be ignored.
    .{ .left = "abcABCDE".*, .right = "ABCzzzzz".*, .active_len = 3, .expected = true },
    // A non-letter case-bit difference inside the active window is unequal even
    // when the inactive lanes would match.
    .{ .left = "ab[defgh".*, .right = "ab{defgh".*, .active_len = 4, .expected = false },
    // Zero active lanes: nothing participates, so the words are equal even
    // though every byte differs.
    .{ .left = "abcdefgh".*, .right = "ABCDEFGH".*, .active_len = 0, .expected = true },
    .{ .left = "abcdefgh".*, .right = "zzzzzzzz".*, .active_len = 0, .expected = true },
};

/// Build the `active` mask `wordCaselessAsciiEqualMasked` expects from a count
/// of active low byte lanes: 0xff in each active lane, 0x00 above it.
pub fn caselessActiveMask(active_len: u8) u64 {
    if (active_len >= 8) return std.math.maxInt(u64);
    if (active_len == 0) return 0;
    return (@as(u64, 1) << @intCast(active_len * 8)) - 1;
}

inline fn readTailU64(bytes: [*]const u8, len: usize, index: usize, tail_len: usize) u64 {
    // For any string with at least one full u64, load the final u64 ending at
    // `len` and shift the requested tail down to byte lane 0. This avoids a
    // byte-building loop without reading past the logical end of an owned string
    // or seamless slice.
    if (len >= @sizeOf(u64)) {
        const load_index = len - @sizeOf(u64);
        const shift = (index - load_index) * 8;
        const word = std.mem.readInt(u64, bytes[load_index..][0..@sizeOf(u64)], .little);
        return word >> @intCast(shift);
    }

    // The only remaining case is a non-small string/slice shorter than 8 bytes.
    // A short seamless slice may sit at the end of its allocation, and RocStr
    // does not store the original allocation capacity for string slices, so do
    // not over-read here.
    return readTailU64ZeroPadded(bytes, index, tail_len);
}

inline fn readTailU64ZeroPadded(bytes: [*]const u8, index: usize, tail_len: usize) u64 {
    var word: u64 = 0;
    var i: usize = 0;
    while (i < tail_len) : (i += 1) {
        word |= @as(u64, bytes[index + i]) << @intCast(i * 8);
    }
    return word;
}

/// A backwards version of Utf8View from std.unicode
pub const ReverseUtf8View = struct {
    bytes: []const u8,

    pub fn initUnchecked(s: []const u8) ReverseUtf8View {
        return ReverseUtf8View{ .bytes = s };
    }

    pub fn iterator(s: ReverseUtf8View) ReverseUtf8Iterator {
        return ReverseUtf8Iterator{
            .bytes = s.bytes,
            .i = if (s.bytes.len > 0) s.bytes.len - 1 else null,
        };
    }
};

/// A backwards version of Utf8Iterator from std.unicode
const ReverseUtf8Iterator = struct {
    bytes: []const u8,
    // NOTE null signifies complete/empty
    i: ?usize,

    pub fn nextCodepointSlice(it: *ReverseUtf8Iterator) ?[]const u8 {
        if (it.i) |index| {
            var i = index;

            // NOTE this relies on the string being valid utf8 to not run off the end
            while (!utf8BeginByte(it.bytes[i])) {
                i -= 1;
            }

            const cp_len = unicode.utf8ByteSequenceLength(it.bytes[i]) catch unreachable; // RocStr bytes are valid UTF-8 and the loop above stopped on a start byte
            const slice = it.bytes[i .. i + cp_len];

            it.i = if (i == 0) null else i - 1;

            return slice;
        } else {
            return null;
        }
    }

    pub fn nextCodepoint(it: *ReverseUtf8Iterator) ?u21 {
        const slice = it.nextCodepointSlice() orelse return null;

        return switch (slice.len) {
            1 => @as(u21, slice[0]),
            2 => unicode.utf8Decode2([2]u8{ slice[0], slice[1] }) catch unreachable, // RocStr bytes are valid UTF-8
            3 => unicode.utf8Decode3([3]u8{ slice[0], slice[1], slice[2] }) catch unreachable, // RocStr bytes are valid UTF-8
            4 => unicode.utf8Decode4([4]u8{ slice[0], slice[1], slice[2], slice[3] }) catch unreachable, // RocStr bytes are valid UTF-8
            else => unreachable, // utf8ByteSequenceLength returns only lengths 1 through 4
        };
    }
};

fn utf8BeginByte(byte: u8) bool {
    return switch (byte) {
        0b1000_0000...0b1011_1111 => false,
        else => true,
    };
}

/// Ensures the RocStr has at least the specified spare capacity, reallocating if necessary.
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the big-string runtime uniqueness check inside the reallocation is skipped.
pub fn reserveC(
    string: RocStr,
    spare_u64: u64,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    // Clamp rather than wrap on 32-bit targets; the allocation guard rejects it.
    const spare: usize = @intCast(@min(spare_u64, @as(u64, std.math.maxInt(usize))));
    return reserve(string, spare, update_mode, roc_ops);
}

/// See reserveC.
pub fn reserve(
    string: RocStr,
    spare: usize,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) RocStr {
    const old_length = string.len();

    // Saturate so an impossible request reaches the allocation guard instead
    // of wrapping below the capacity and becoming a no-op.
    const desired_length = old_length +| spare;

    // Only a string nobody else holds may be handed back as the result: the
    // op's `result_unique` claim (`base/LowLevel.zig`) lets ARC treat it as
    // freshly owned, and static data records capacity it has no room for.
    if (string.getCapacity() >= desired_length and string.isExclusive(update_mode)) {
        return string;
    } else {
        var output = string.reallocate(desired_length, update_mode, roc_ops);
        output.setLen(old_length);
        return output;
    }
}

/// The text `Str.inspect` renders for a string: the string wrapped in double
/// quotes, with a backslash before each `"` and each backslash it contains.
///
/// ## Ownership
/// - `string`: **borrows** - caller retains ownership
/// - Returns: **independent** - a small string or a new allocation
pub fn strEscapeAndQuote(
    string: RocStr,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    const slice = string.asSlice();

    var extra: usize = 0;
    for (slice) |ch| {
        if (ch == '\\' or ch == '"') extra += 1;
    }

    const result_len = slice.len + extra + 2;
    const small_string_size = @sizeOf(RocStr);

    if (result_len < small_string_size) {
        var buf: [small_string_size]u8 = @splat(0);
        buf[0] = '"';
        var pos: usize = 1;
        for (slice) |ch| {
            if (ch == '\\' or ch == '"') {
                buf[pos] = '\\';
                pos += 1;
            }
            buf[pos] = ch;
            pos += 1;
        }
        buf[pos] = '"';
        buf[small_string_size - 1] = @intCast(result_len | 0x80);
        return std.mem.bytesToValue(RocStr, &buf);
    }

    const heap_ptr = utils.allocateWithRefcountC(result_len, 1, false, roc_ops);
    heap_ptr[0] = '"';
    var pos: usize = 1;
    for (slice) |ch| {
        if (ch == '\\' or ch == '"') {
            heap_ptr[pos] = '\\';
            pos += 1;
        }
        heap_ptr[pos] = ch;
        pos += 1;
    }
    heap_ptr[pos] = '"';
    return .{ .bytes = heap_ptr, .capacity_or_alloc_ptr = RocStr.encodeCapacity(result_len), .length = result_len };
}

test "strEscapeAndQuote quotes through the host operations it is given" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const cases = [_]struct { input: []const u8, expected: []const u8 }{
        .{ .input = "", .expected = "\"\"" },
        .{ .input = "hi", .expected = "\"hi\"" },
        .{ .input = "a\"b\\c", .expected = "\"a\\\"b\\\\c\"" },
        .{ .input = "a string too long to be stored inline", .expected = "\"a string too long to be stored inline\"" },
        .{ .input = "a \"quoted\" string too long to store inline", .expected = "\"a \\\"quoted\\\" string too long to store inline\"" },
    };
    for (cases) |case| {
        const input = RocStr.fromSlice(case.input, ops);
        defer input.decref(ops);
        const quoted = strEscapeAndQuote(input, ops);
        defer quoted.decref(ops);
        try std.testing.expectEqualStrings(case.expected, quoted.asSlice());
    }
}

/// Creates a new RocStr with the specified capacity.
pub fn withCapacityC(
    capacity: u64,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    // Clamp rather than wrap on 32-bit targets; the allocation guard rejects it.
    var str = RocStr.allocate(@intCast(@min(capacity, @as(u64, std.math.maxInt(usize)))), roc_ops);
    str.setLen(0);
    return str;
}

/// Release excess capacity
///
/// An `.InPlace` update mode means the caller proved the string unique, so
/// the big-string runtime uniqueness check is skipped. Small strings have no
/// excess capacity and return unchanged regardless of mode.
pub fn strReleaseExcessCapacity(
    string: RocStr,
    update_mode: UpdateMode,
    roc_ops: *RocOps,
) callconv(.c) RocStr {
    const old_length = string.len();
    // We use the direct list.capacity_or_alloc_ptr to make sure both that there is no extra capacity and that it isn't a seamless slice.
    if (string.isSmallStr()) {
        // SmallStr has no excess capacity.
        return string;
    } else if (string.canReuseAllocation(update_mode) and string.getCapacity() == old_length) {
        return string;
    } else if (old_length == 0) {
        string.decref(roc_ops);
        return RocStr.empty();
    } else {
        var output = RocStr.allocate(old_length, roc_ops);
        const source_ptr = string.asU8ptr();
        const dest_ptr = output.asU8ptrMut();

        @memcpy(dest_ptr[0..old_length], source_ptr[0..old_length]);
        string.decref(roc_ops);

        return output;
    }
}

fn expectOk(result: FromUtf8Try) error{TestExpectedEqual}!void {
    try std.testing.expectEqual(result.is_ok, true);
}

test "isSmallStr: returns true for empty string" {
    const str = RocStr.empty();
    try std.testing.expect(str.isSmallStr());
}

test "RocStr.eq: small, not equal, different length" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1_len = 4;
    var str1: [str1_len]u8 = "abcd".*;
    const str1_ptr: [*]u8 = &str1;
    var roc_str1 = RocStr.init(str1_ptr, str1_len, test_env.getOps());

    const str2_len = 3;
    var str2: [str2_len]u8 = "abc".*;
    const str2_ptr: [*]u8 = &str2;
    var roc_str2 = RocStr.init(str2_ptr, str2_len, test_env.getOps());

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
    }

    try std.testing.expect(!roc_str1.eql(roc_str2));
}

test "RocStr.eq: all small lengths compare by bytes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var left_buf: [SMALL_STR_MAX_LENGTH]u8 = undefined;
    var right_buf: [SMALL_STR_MAX_LENGTH]u8 = undefined;

    for (0..SMALL_STR_MAX_LENGTH) |i| {
        left_buf[i] = @as(u8, @intCast('a' + (i % 26)));
        right_buf[i] = left_buf[i];
    }

    for (0..SMALL_STR_MAX_LENGTH + 1) |len| {
        const equal_left = RocStr.init(&left_buf, len, test_env.getOps());
        const equal_right = RocStr.init(&right_buf, len, test_env.getOps());

        try std.testing.expect(equal_left.isSmallStr());
        try std.testing.expect(equal_right.isSmallStr());
        try std.testing.expect(equal_left.eql(equal_right));

        equal_left.decref(test_env.getOps());
        equal_right.decref(test_env.getOps());

        if (len == 0) continue;

        right_buf[len - 1] ^= 1;
        const unequal_left = RocStr.init(&left_buf, len, test_env.getOps());
        const unequal_right = RocStr.init(&right_buf, len, test_env.getOps());

        try std.testing.expect(unequal_left.isSmallStr());
        try std.testing.expect(unequal_right.isSmallStr());
        try std.testing.expect(!unequal_left.eql(unequal_right));

        unequal_left.decref(test_env.getOps());
        unequal_right.decref(test_env.getOps());
        right_buf[len - 1] = left_buf[len - 1];
    }
}

fn packStaticSmallForTest(text: []const u8) [3]u64 {
    var words = [3]u64{ 0, 0, 0 };
    for (text, 0..) |byte, index| {
        words[index / @sizeOf(u64)] |= @as(u64, byte) << @intCast((index % @sizeOf(u64)) * 8);
    }
    return words;
}

test "RocStr.eqStaticSmall: all static lengths compare by bytes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var buf: [24]u8 = undefined;
    for (&buf, 0..) |*byte, index| {
        byte.* = @as(u8, @intCast('A' + (index % 26)));
    }

    for (0..25) |len| {
        const text = buf[0..len];
        const words = packStaticSmallForTest(text);
        const roc_str = RocStr.init(text.ptr, text.len, test_env.getOps());
        defer roc_str.decref(test_env.getOps());

        try std.testing.expect(roc_str.eqlStaticSmall(len, words[0], words[1], words[2]));

        if (len > 0) {
            var changed = buf;
            changed[len - 1] ^= 1;
            const changed_words = packStaticSmallForTest(changed[0..len]);
            try std.testing.expect(!roc_str.eqlStaticSmall(len, changed_words[0], changed_words[1], changed_words[2]));
        }
    }
}

test "RocStr.eqStaticSmall: short seamless slice at allocation end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const backing_text = "abcdefghijklmnopqrstuvxy";
    var backing = RocStr.init(backing_text, backing_text.len, test_env.getOps());
    defer backing.decref(test_env.getOps());

    const slice = substringUnsafe(backing, backing_text.len - 2, 2, test_env.getOps());

    const words = packStaticSmallForTest("xy");
    const mismatch = packStaticSmallForTest("xz");

    try std.testing.expect(slice.eqlStaticSmall(2, words[0], words[1], words[2]));
    try std.testing.expect(!slice.eqlStaticSmall(2, mismatch[0], mismatch[1], mismatch[2]));
}

test "RocStr.eqStaticSmall: rejects long static metadata" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const text = "abcdefghijklmnopqrstuvwx";
    const roc_str = RocStr.init(text, text.len, test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    try std.testing.expect(!roc_str.eqlStaticSmall(25, 0, 0, 0));
}

test "RocStr.staticSmallWordEq: compares selected full lanes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const text = "cacheControlUserIdValue";
    const roc_str = RocStr.init(text, text.len, test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    const words = packStaticSmallForTest(text);
    try std.testing.expect(roc_str.staticSmallWordEq(0, 8, words[0]));
    try std.testing.expect(roc_str.staticSmallWordEq(8, 8, words[1]));
    try std.testing.expect(roc_str.staticSmallWordEq(16, text.len - 16, words[2]));
    try std.testing.expect(!roc_str.staticSmallWordEq(8, 8, words[1] ^ 0x01));
}

test "RocStr.staticSmallWordEq: short seamless slice at allocation end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const backing_text = "abcdefghijklmnopqrstuvxyz";
    var backing = RocStr.init(backing_text, backing_text.len, test_env.getOps());
    defer backing.decref(test_env.getOps());

    const slice = substringUnsafe(backing, backing_text.len - 3, 3, test_env.getOps());
    const words = packStaticSmallForTest("xyz");
    const mismatch = packStaticSmallForTest("xyZ");

    try std.testing.expect(slice.staticSmallWordEq(0, 3, words[0]));
    try std.testing.expect(!slice.staticSmallWordEq(0, 3, mismatch[0]));
}

test "RocStr.staticSmallWordEq: rejects out-of-range lanes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.init("abc", 3, test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    const words = packStaticSmallForTest("abc");
    try std.testing.expect(!roc_str.staticSmallWordEq(0, 9, words[0]));
    try std.testing.expect(!roc_str.staticSmallWordEq(4, 1, words[0]));
    try std.testing.expect(!roc_str.staticSmallWordEq(2, 2, words[0]));
}

test "RocStr.staticSmallWordCaselessEq: compares selected lanes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.fromSlice("Content-Length", test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    const words = packStaticSmallForTest("content-length");
    const mismatch = packStaticSmallForTest("lengxh");

    try std.testing.expect(roc_str.staticSmallWordCaselessEq(0, 8, words[0]));
    try std.testing.expect(roc_str.staticSmallWordCaselessEq(8, 6, words[1]));
    try std.testing.expect(!roc_str.staticSmallWordCaselessEq(8, 6, mismatch[0]));
}

test "RocStr.staticSmallWordCaselessEq: compares Cache-Control tail lane" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.fromSlice("Cache-Control", test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    const words = packStaticSmallForTest("cache-control");
    const mismatch = packStaticSmallForTest("contrxl");

    try std.testing.expect(roc_str.staticSmallWordCaselessEq(0, 8, words[0]));
    try std.testing.expect(roc_str.staticSmallWordCaselessEq(8, 5, words[1]));
    try std.testing.expect(!roc_str.staticSmallWordCaselessEq(8, 5, mismatch[0]));
}

test "RocStr.staticSmallWordCaselessEq: exact ineligible bytes and unicode lanes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const roc_str = RocStr.fromSlice("A_\x7Fé-Z9", test_env.getOps());
    defer roc_str.decref(test_env.getOps());

    const words = packStaticSmallForTest("a_\x7Fé-z9");
    try std.testing.expectEqual(@as(usize, 8), roc_str.len());
    try std.testing.expect(roc_str.staticSmallWordCaselessEq(0, 8, words[0]));
}

test "RocStr.staticSmallWordCaselessEq: rejects punctuation case-bit pairs" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const leading = RocStr.fromSlice("_abc", test_env.getOps());
    defer leading.decref(test_env.getOps());
    try std.testing.expect(!leading.staticSmallWordCaselessEq(0, 4, packStaticSmallForTest("\x7FABC")[0]));

    const trailing = RocStr.fromSlice("abc_", test_env.getOps());
    defer trailing.decref(test_env.getOps());
    try std.testing.expect(!trailing.staticSmallWordCaselessEq(0, 4, packStaticSmallForTest("ABC\x7F")[0]));
}

test "RocStr.staticSmallWordCaselessEq: short seamless slice at allocation end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const backing_text = "012345678901234567890123456789aBc";
    var backing = RocStr.init(backing_text, backing_text.len, test_env.getOps());
    defer backing.decref(test_env.getOps());

    const slice = substringUnsafe(backing, backing_text.len - 3, 3, test_env.getOps());
    const words = packStaticSmallForTest("AbC");
    const mismatch = packStaticSmallForTest("AbD");

    try std.testing.expect(slice.staticSmallWordCaselessEq(0, 3, words[0]));
    try std.testing.expect(!slice.staticSmallWordCaselessEq(0, 3, mismatch[0]));
}

test "RocStr.eq: embedded nul bytes use byte equality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const text = "ab\x00cd";
    const same = "ab\x00cd";
    const different = "ab\x00ce";

    const roc_str1 = RocStr.init(text, text.len, test_env.getOps());
    const roc_str2 = RocStr.init(same, same.len, test_env.getOps());
    const roc_str3 = RocStr.init(different, different.len, test_env.getOps());

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
        roc_str3.decref(test_env.getOps());
    }

    try std.testing.expect(roc_str1.eql(roc_str2));
    try std.testing.expect(!roc_str1.eql(roc_str3));
}

test "RocStr.eq: utf8 content uses exact byte equality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const composed = "caf\xc3\xa9";
    const same = "caf\xc3\xa9";
    const decomposed = "cafe\xcc\x81";

    const roc_str1 = RocStr.init(composed, composed.len, test_env.getOps());
    const roc_str2 = RocStr.init(same, same.len, test_env.getOps());
    const roc_str3 = RocStr.init(decomposed, decomposed.len, test_env.getOps());

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
        roc_str3.decref(test_env.getOps());
    }

    try std.testing.expect(roc_str1.eql(roc_str2));
    try std.testing.expect(!roc_str1.eql(roc_str3));
}

test "unchecked UTF-8 byte access reads SSO and heap strings" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const small = RocStr.fromSlice("A\x00\xc3\xa9", test_env.getOps());
    const large = RocStr.fromSlice("012345678901234567890123456789\xf0\x9f\x8e\x89", test_env.getOps());
    defer small.decref(test_env.getOps());
    defer large.decref(test_env.getOps());

    try std.testing.expect(small.isSmallStr());
    try std.testing.expect(!large.isSmallStr());
    try std.testing.expectEqual(@as(u8, 0), getUnsafeC(small, 1));
    try std.testing.expectEqual(@as(u8, 0xc3), getUnsafeC(small, 2));
    try std.testing.expectEqual(@as(u8, 0xf0), getUnsafeC(large, 30));
    try std.testing.expectEqual(@as(u8, 0x89), getUnsafeC(large, 33));
}

test "unchecked substrings cover SSO and retained heap slices" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const small = RocStr.fromSlice("abcdef", test_env.getOps());
    const small_middle = substringUnsafeC(small, 2, 3, test_env.getOps());
    try std.testing.expect(small_middle.eqlSlice("cde"));
    try std.testing.expect(small.eqlSlice("abcdef"));

    const source = RocStr.fromSlice("012345678901234567890123456789", test_env.getOps());
    source.incref(1, test_env.getOps());
    const middle = substringUnsafeC(source, 5, 20, test_env.getOps());
    try std.testing.expect(middle.isSeamlessSlice());
    source.decref(test_env.getOps());
    try std.testing.expect(middle.eqlSlice("56789012345678901234"));

    const empty = substringUnsafeC(middle, middle.len(), 0, test_env.getOps());
    try std.testing.expect(empty.isEmpty());
    middle.decref(test_env.getOps());
}

test "RocStr.eq: boundary between small and heap strings" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var small_buf: [SMALL_STR_MAX_LENGTH]u8 = undefined;
    var heap_buf: [SMALL_STRING_SIZE]u8 = undefined;

    for (&small_buf, 0..) |*byte, i| {
        byte.* = @as(u8, @intCast('a' + (i % 26)));
    }
    for (&heap_buf, 0..) |*byte, i| {
        byte.* = @as(u8, @intCast('a' + (i % 26)));
    }

    const small1 = RocStr.init(&small_buf, small_buf.len, test_env.getOps());
    const small2 = RocStr.init(&small_buf, small_buf.len, test_env.getOps());
    const heap1 = RocStr.init(&heap_buf, heap_buf.len, test_env.getOps());
    const heap2 = RocStr.init(&heap_buf, heap_buf.len, test_env.getOps());

    defer {
        small1.decref(test_env.getOps());
        small2.decref(test_env.getOps());
        heap1.decref(test_env.getOps());
        heap2.decref(test_env.getOps());
    }

    try std.testing.expect(small1.isSmallStr());
    try std.testing.expect(!heap1.isSmallStr());
    try std.testing.expect(small1.eql(small2));
    try std.testing.expect(heap1.eql(heap2));
    try std.testing.expect(!small1.eql(heap1));
}

test "RocStr.eq: short seamless slice at allocation end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const source = RocStr.fromSlice("012345678901234567890123456789abc", test_env.getOps());
    const str1 = substringUnsafeC(source, source.len() - 3, 3, test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("abc", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const str3 = RocStr.fromSlice("abX", test_env.getOps());
    defer str3.decref(test_env.getOps());

    try std.testing.expect(str1.isSeamlessSlice());
    try std.testing.expect(str1.eql(str2));
    try std.testing.expect(!str1.eql(str3));
}

test "RocStr.eq: large, different lengths, unequal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const content1 = "012345678901234567890123456789";
    const roc_str1 = RocStr.init(content1, content1.len, test_env.getOps());
    const content2 = "012345678901234567890";
    const roc_str2 = RocStr.init(content2, content2.len, test_env.getOps());

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
    }

    try std.testing.expect(!roc_str1.eql(roc_str2));
}

test "RocStr.eq: large, different content, unequal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const content1 = "012345678901234567890123456789!!";
    const roc_str1 = RocStr.init(content1, content1.len, test_env.getOps());
    const content2 = "012345678901234567890123456789--";
    const roc_str2 = RocStr.init(content2, content2.len, test_env.getOps());

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
    }

    try std.testing.expect(!roc_str1.eql(roc_str2));
}

test "RocStr.eq: large, garbage after end, equal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const content = "012345678901234567890123456789";
    const roc_str1 = RocStr.init(content, content.len, test_env.getOps());
    const roc_str2 = RocStr.init(content, content.len, test_env.getOps());
    try std.testing.expect(roc_str1.bytes != roc_str2.bytes);

    // Insert garbage after the end of each string
    roc_str1.bytes.?[30] = '!';
    roc_str1.bytes.?[31] = '!';
    roc_str2.bytes.?[30] = '-';
    roc_str2.bytes.?[31] = '-';

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
    }

    try std.testing.expect(roc_str1.eql(roc_str2));
}

test "strSplitHelp: empty delimiter" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "abc" "" == ["abc"]
    const str_arr = "abc";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    var array: [1]RocStr = undefined;
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const expected = [1]RocStr{
        str,
    };

    defer {
        for (array) |roc_str| {
            roc_str.decref(test_env.getOps());
        }

        for (expected) |roc_str| {
            roc_str.decref(test_env.getOps());
        }

        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
}

test "strSplitHelp: no delimiter" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "abc" "!" == ["abc"]
    const str_arr = "abc";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "!";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    var array: [1]RocStr = undefined;
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const expected = [1]RocStr{
        str,
    };

    defer {
        for (array) |roc_str| {
            roc_str.decref(test_env.getOps());
        }

        for (expected) |roc_str| {
            roc_str.decref(test_env.getOps());
        }

        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
}

test "strSplitHelp: empty start" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str_arr = "/a";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "/";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    const array_len: usize = 2;
    var array: [array_len]RocStr = [_]RocStr{
        undefined,
        undefined,
    };
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const one = RocStr.init("a", 1, test_env.getOps());

    const expected = [2]RocStr{
        RocStr.empty(), one,
    };

    defer {
        for (array) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        for (expected) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
    try std.testing.expect(array[1].eql(expected[1]));
}

test "strSplitHelp: empty end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str_arr = "1---- ---- ---- ---- ----2---- ---- ---- ---- ----";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "---- ---- ---- ---- ----";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    const array_len: usize = 3;
    var array: [array_len]RocStr = [_]RocStr{
        undefined,
        undefined,
        undefined,
    };
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const one = RocStr.init("1", 1, test_env.getOps());
    const two = RocStr.init("2", 1, test_env.getOps());

    const expected = [3]RocStr{
        one, two, RocStr.empty(),
    };

    defer {
        for (array) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        for (expected) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
    try std.testing.expect(array[1].eql(expected[1]));
    try std.testing.expect(array[2].eql(expected[2]));
}

test "strSplitHelp: string equals delimiter" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str_delimiter_arr = "/";
    const str_delimiter = RocStr.init(str_delimiter_arr, str_delimiter_arr.len, test_env.getOps());

    const array_len: usize = 2;
    var array: [array_len]RocStr = [_]RocStr{
        undefined,
        undefined,
    };
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str_delimiter, str_delimiter, test_env.getOps());

    const expected = [2]RocStr{ RocStr.empty(), RocStr.empty() };

    defer {
        for (array) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        for (expected) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        str_delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
    try std.testing.expect(array[1].eql(expected[1]));
}

test "strSplitHelp: delimiter on sides" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str_arr = "tttghittt";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "ttt";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    const array_len: usize = 3;
    var array: [array_len]RocStr = [_]RocStr{
        undefined,
        undefined,
        undefined,
    };
    const array_ptr: [*]RocStr = &array;
    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const ghi_arr = "ghi";
    const ghi = RocStr.init(ghi_arr, ghi_arr.len, test_env.getOps());

    const expected = [3]RocStr{
        RocStr.empty(), ghi, RocStr.empty(),
    };

    defer {
        for (array) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        for (expected) |rocStr| {
            rocStr.decref(test_env.getOps());
        }

        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
    try std.testing.expect(array[1].eql(expected[1]));
    try std.testing.expect(array[2].eql(expected[2]));
}

test "strSplitHelp: three pieces" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "a!b!c" "!" == ["a", "b", "c"]
    const str_arr = "a!b!c";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "!";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    const array_len: usize = 3;
    var array: [array_len]RocStr = undefined;
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const a = RocStr.init("a", 1, test_env.getOps());
    const b = RocStr.init("b", 1, test_env.getOps());
    const c = RocStr.init("c", 1, test_env.getOps());

    const expected_array = [array_len]RocStr{
        a, b, c,
    };

    defer {
        for (array) |roc_str| {
            roc_str.decref(test_env.getOps());
        }

        for (expected_array) |roc_str| {
            roc_str.decref(test_env.getOps());
        }

        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    try std.testing.expectEqual(expected_array.len, array.len);
    try std.testing.expect(array[0].eql(expected_array[0]));
    try std.testing.expect(array[1].eql(expected_array[1]));
    try std.testing.expect(array[2].eql(expected_array[2]));
}

test "strSplitHelp: overlapping delimiter 1" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "aaa" "aa" == ["", "a"]
    const str_arr = "aaa";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "aa";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    var array: [2]RocStr = undefined;
    const array_ptr: [*]RocStr = &array;

    strSplitOnHelp(array_ptr, str, delimiter, test_env.getOps());

    const expected = [2]RocStr{
        RocStr.empty(),
        RocStr.init("a", 1, test_env.getOps()),
    };

    // strings are all small so we ignore freeing the memory

    try std.testing.expectEqual(array.len, expected.len);
    try std.testing.expect(array[0].eql(expected[0]));
    try std.testing.expect(array[1].eql(expected[1]));
}

test "countSegments: long delimiter" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "str" "delimiter" == ["str"]
    // 1 segment
    const str_arr = "str";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "delimiter";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    defer {
        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    const segments_count = countSegments(str, delimiter);
    try std.testing.expectEqual(segments_count, 1);
}

test "countSegments: delimiter at start" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "hello there" "hello" == ["", " there"]
    // 2 segments
    const str_arr = "hello there";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "hello";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    defer {
        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    const segments_count = countSegments(str, delimiter);

    try std.testing.expectEqual(segments_count, 2);
}

test "countSegments: delimiter interspered" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "a!b!c" "!" == ["a", "b", "c"]
    // 3 segments
    const str_arr = "a!b!c";
    const str = RocStr.init(str_arr, str_arr.len, test_env.getOps());

    const delimiter_arr = "!";
    const delimiter = RocStr.init(delimiter_arr, delimiter_arr.len, test_env.getOps());

    defer {
        str.decref(test_env.getOps());
        delimiter.decref(test_env.getOps());
    }

    const segments_count = countSegments(str, delimiter);

    try std.testing.expectEqual(segments_count, 3);
}

test "countSegments: string equals delimiter" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "/" "/" == ["", ""]
    // 2 segments
    const str_delimiter_arr = "/";
    const str_delimiter = RocStr.init(str_delimiter_arr, str_delimiter_arr.len, test_env.getOps());

    defer {
        str_delimiter.decref(test_env.getOps());
    }

    const segments_count = countSegments(str_delimiter, str_delimiter);

    try std.testing.expectEqual(segments_count, 2);
}

test "countSegments: overlapping delimiter 1" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Str.splitOn "aaa" "aa" == ["", "a"]
    const segments_count = countSegments(
        RocStr.init("aaa", 3, test_env.getOps()),
        RocStr.init("aa", 2, test_env.getOps()),
    );

    try std.testing.expectEqual(segments_count, 2);
}

test "substringUnsafe: start" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str = RocStr.fromSlice("abcdef", test_env.getOps());
    defer str.decref(test_env.getOps());

    const expected = RocStr.fromSlice("abc", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const actual = substringUnsafe(str, 0, 3, test_env.getOps());

    try std.testing.expect(RocStr.eql(actual, expected));
}

test "substringUnsafe: middle" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str = RocStr.fromSlice("abcdef", test_env.getOps());
    defer str.decref(test_env.getOps());

    const expected = RocStr.fromSlice("bcd", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const actual = substringUnsafe(str, 1, 3, test_env.getOps());

    try std.testing.expect(RocStr.eql(actual, expected));
}

test "substringUnsafe: end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str = RocStr.fromSlice("a string so long it is heap-allocated", test_env.getOps());
    defer str.decref(test_env.getOps());

    const expected = RocStr.fromSlice("heap-allocated", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const actual = substringUnsafe(str, 23, 37 - 23, test_env.getOps());

    try std.testing.expect(RocStr.eql(actual, expected));
}

test "RocStr shrink operations keep unique seamless slices as slices" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const backing1 = RocStr.fromSlice("0123456789abcdefghijklmnopqrstuvwxyz", test_env.getOps());
    const slice1 = substringUnsafe(backing1, 5, 20, test_env.getOps());
    try std.testing.expect(slice1.isSeamlessSlice());
    try std.testing.expect(slice1.isExclusive(.Immutable));
    try std.testing.expect(!slice1.canReuseAllocation(.Immutable));

    const slice1_bytes = slice1.bytes;
    const slice1_alloc = slice1.capacity_or_alloc_ptr;
    const shortened = substringUnsafe(slice1, 0, 12, test_env.getOps());
    defer shortened.decref(test_env.getOps());

    try std.testing.expect(shortened.isSeamlessSlice());
    try std.testing.expect(shortened.bytes == slice1_bytes);
    try std.testing.expectEqual(slice1_alloc, shortened.capacity_or_alloc_ptr);
    try std.testing.expect(shortened.eqlSlice("56789abcdefg"));

    const backing2 = RocStr.fromSlice("prefix   middle value suffix", test_env.getOps());
    const slice2 = substringUnsafe(backing2, 6, "   middle value suffix".len, test_env.getOps());
    const trimmed_start = strTrimStart(slice2, .Immutable, test_env.getOps());
    defer trimmed_start.decref(test_env.getOps());

    try std.testing.expect(trimmed_start.isSeamlessSlice());
    try std.testing.expect(trimmed_start.eqlSlice("middle value suffix"));

    const prefix3 = "012345678901234567890123456789";
    const backing3 = RocStr.fromSlice(prefix3 ++ "middle value   yy", test_env.getOps());
    const slice3 = substringUnsafe(backing3, prefix3.len, "middle value   ".len, test_env.getOps());
    const slice3_bytes = slice3.bytes;
    const slice3_alloc = slice3.capacity_or_alloc_ptr;
    const trimmed_end = strTrimEnd(slice3, .Immutable, test_env.getOps());
    defer trimmed_end.decref(test_env.getOps());

    try std.testing.expect(trimmed_end.isSeamlessSlice());
    try std.testing.expect(trimmed_end.bytes == slice3_bytes);
    try std.testing.expectEqual(slice3_alloc, trimmed_end.capacity_or_alloc_ptr);
    try std.testing.expect(trimmed_end.eqlSlice("middle value"));

    const prefix4 = "abcdefghijklmnopqrstuvwx";
    const backing4 = RocStr.fromSlice(prefix4 ++ "  middle value  yy", test_env.getOps());
    const slice4 = substringUnsafe(backing4, prefix4.len, "  middle value  ".len, test_env.getOps());
    const slice4_alloc = slice4.capacity_or_alloc_ptr;
    const trimmed = strTrim(slice4, .Immutable, test_env.getOps());
    defer trimmed.decref(test_env.getOps());

    try std.testing.expect(trimmed.isSeamlessSlice());
    try std.testing.expectEqual(slice4_alloc, trimmed.capacity_or_alloc_ptr);
    try std.testing.expect(trimmed.eqlSlice("middle value"));
}

test "startsWith: food starts with foo" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const food = RocStr.fromSlice("food", test_env.getOps());
    const foo = RocStr.fromSlice("foo", test_env.getOps());
    try std.testing.expect(startsWith(food, foo));
}

test "endsWith: foo ends with oo" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const foo = RocStr.init("foo", 3, test_env.getOps());
    const oo = RocStr.init("oo", 2, test_env.getOps());
    defer foo.decref(test_env.getOps());
    defer oo.decref(test_env.getOps());

    try std.testing.expect(endsWith(foo, oo));
}

test "RocStr.concat: small concat small" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1_len = 3;
    var str1: [str1_len]u8 = "foo".*;
    const str1_ptr: [*]u8 = &str1;
    var roc_str1 = RocStr.init(str1_ptr, str1_len, test_env.getOps());

    const str2_len = 3;
    var str2: [str2_len]u8 = "abc".*;
    const str2_ptr: [*]u8 = &str2;
    var roc_str2 = RocStr.init(str2_ptr, str2_len, test_env.getOps());

    const str3_len = 6;
    var str3: [str3_len]u8 = "fooabc".*;
    const str3_ptr: [*]u8 = &str3;
    var roc_str3 = RocStr.init(str3_ptr, str3_len, test_env.getOps());

    defer {
        roc_str1.decref(test_env.getOps());
        roc_str2.decref(test_env.getOps());
        roc_str3.decref(test_env.getOps());
    }

    const result = strConcat(roc_str1, roc_str2, .Immutable, test_env.getOps());

    defer result.decref(test_env.getOps());

    try std.testing.expect(roc_str3.eql(result));
}

test "RocStr.concat: a small first argument and every length, small and big results" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const roc_ops = test_env.getOps();
    const letters = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789";
    // A small string cut short keeps its old bytes past its length
    // (substringUnsafe sets the length alone), so the first argument is
    // one such: the result must not carry them.
    const first_full = RocStr.fromSliceSmall(letters[0 .. SMALL_STRING_SIZE - 1]);
    // The second argument of each length as a small string, and as a slice
    // of a big one (big, however short).
    const big = RocStr.fromSlice(letters, roc_ops);
    defer big.decref(roc_ops);

    for (0..SMALL_STRING_SIZE) |first_length| {
        for (0..SMALL_STRING_SIZE + 8) |second_length| {
            const first_bytes = letters[0..first_length];
            const second_bytes = letters[letters.len - second_length ..];
            const first = substringUnsafe(first_full, 0, first_length, roc_ops);
            try std.testing.expect(first.isSmallStr());
            const seconds = [2]RocStr{
                RocStr.fromSlice(second_bytes, roc_ops),
                substringUnsafe(big, letters.len - second_length, second_length, roc_ops),
            };
            for (seconds, 0..) |second, kind| {
                // The slice holds no count of its own: `big` is released once.
                defer if (kind == 0) second.decref(roc_ops);
                try std.testing.expect(second.isSmallStr() == (kind == 0 and second_length < SMALL_STRING_SIZE));

                const result = strConcat(first, second, .Immutable, roc_ops);
                defer result.decref(roc_ops);

                var expected_bytes: [2 * SMALL_STRING_SIZE + 8]u8 = undefined;
                @memcpy(expected_bytes[0..first_length], first_bytes);
                @memcpy(expected_bytes[first_length..][0..second_length], second_bytes);
                const expected = expected_bytes[0 .. first_length + second_length];

                try std.testing.expect(result.eqlSlice(expected));
                if (second_length == 0) {
                    // An empty second argument: the first is the result, as it
                    // is (the branch above the small path).
                    try std.testing.expectEqualSlices(u8, std.mem.asBytes(&first), std.mem.asBytes(&result));
                } else if (expected.len < SMALL_STRING_SIZE) {
                    // A small result is byte for byte the one fromSliceSmall
                    // makes: its length in the last byte, every byte past it zero.
                    const small = RocStr.fromSliceSmall(expected);
                    try std.testing.expectEqualSlices(u8, std.mem.asBytes(&small), std.mem.asBytes(&result));
                } else {
                    try std.testing.expect(!result.isSmallStr());
                }
            }
        }
    }
}

test "RocStr.concat: a small string's first byte is its first word's lowest" {
    // The layout the word arithmetic of `concatSmall` relies on, checked
    // from memory on the target the tests run on: each
    // byte of the string at its place in the words, the flag byte the last
    // word's highest.
    const text = "abcdefghijklmnopqrstuvw";
    const string = RocStr.fromSliceSmall(text[0 .. SMALL_STRING_SIZE - 1]);
    const words = smallWords(string);
    for (0..SMALL_STRING_SIZE - 1) |index| {
        const word = words[index / @sizeOf(usize)];
        const byte: u8 = @truncate(word >> @intCast(8 * (index % @sizeOf(usize))));
        try std.testing.expectEqual(text[index], byte);
    }
    const flag: u8 = @truncate(words[2] >> (word_bits - 8));
    try std.testing.expectEqual(RocStr.smallStrFlagByte(SMALL_STRING_SIZE - 1), flag);
}

test "RocStr.concat: concatSmall for every pair of lengths with a small result" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const roc_ops = test_env.getOps();
    const letters = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789";
    // Both arguments cut short from full small strings: each keeps its old
    // bytes past its length, and its flag byte says the cut length. The
    // result must carry neither.
    const first_full = RocStr.fromSliceSmall(letters[0 .. SMALL_STRING_SIZE - 1]);
    const second_full = RocStr.fromSliceSmall(letters[letters.len - (SMALL_STRING_SIZE - 1) ..]);
    for (0..SMALL_STRING_SIZE) |first_length| {
        for (0..SMALL_STRING_SIZE - first_length) |second_length| {
            const first = substringUnsafe(first_full, 0, first_length, roc_ops);
            const second = substringUnsafe(second_full, 0, second_length, roc_ops);
            try std.testing.expect(first.isSmallStr() and second.isSmallStr());
            const combined_length = first_length + second_length;
            const result = concatSmall(first, second, combined_length);
            var expected: [SMALL_STRING_SIZE - 1]u8 = undefined;
            @memcpy(expected[0..first_length], letters[0..first_length]);
            @memcpy(expected[first_length..][0..second_length], second_full.asSlice()[0..second_length]);
            // Byte for byte the small string fromSliceSmall makes: the bytes,
            // zeros past them, the flag byte with the length.
            const canonical = RocStr.fromSliceSmall(expected[0..combined_length]);
            try std.testing.expectEqualSlices(u8, std.mem.asBytes(&canonical), std.mem.asBytes(&result));
        }
    }
}

test "RocStr.concat: concat result fed into concat again" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const first_a = RocStr.fromSliceSmall("a");
    const first_b = RocStr.fromSliceSmall("b");
    const second = RocStr.fromSliceSmall("c");

    const first = strConcat(first_a, first_b, .Immutable, test_env.getOps());
    defer first.decref(test_env.getOps());

    const result = strConcat(first, second, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());

    const expected = RocStr.fromSliceSmall("abc");
    try std.testing.expect(expected.eql(result));
}

test "RocStr.concat: multi-byte appends grow geometrically" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const first = RocStr.fromSliceSmall("abcdefghijklmnopqrstuv");
    const second = RocStr.fromSliceSmall("12");
    const result = strConcat(first, second, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 24), result.len());
    try std.testing.expectEqual(utils.geometricGrowth(SMALL_STR_MAX_LENGTH, 1), result.getCapacity());
    try std.testing.expect(std.mem.eql(u8, result.asSlice(), "abcdefghijklmnopqrstuv12"));
}

test "RocStr.concat: unique big string takes a geometric growth step" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const first = RocStr.fromSlice("a string long enough to be heap allocated", test_env.getOps());
    const old_capacity = first.getCapacity();
    const second = RocStr.fromSliceSmall("12");
    const result = strConcat(first, second, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());

    try std.testing.expectEqual(utils.geometricGrowth(old_capacity, 1), result.getCapacity());
    try std.testing.expect(std.mem.eql(u8, result.asSlice(), "a string long enough to be heap allocated12"));
}

test "RocStr.reserve keeps an explicit request exact" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const first = RocStr.fromSlice("a string long enough to be heap allocated", test_env.getOps());
    const old_length = first.len();
    const result = reserve(first, 1, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());

    try std.testing.expectEqual(old_length, result.len());
    try std.testing.expectEqual(old_length + 1, result.getCapacity());
}

test "RocStr.concat: big concat overlapping seamless suffix" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original = RocStr.init("hello wonderful", 15, test_env.getOps());
    const prefix = RocStr.fromSliceSmall("hello ");
    const suffix = strDropPrefix(original, prefix, test_env.getOps());
    defer suffix.decref(test_env.getOps());

    const result = strConcat(original, suffix, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());

    const expected = RocStr.init("hello wonderfulwonderful", 24, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.eql(result));
}

test "RocStr.concat: big concat with self alias" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var original = RocStr.init("hello wonderful", 15, test_env.getOps());
    original.incref(1, test_env.getOps());

    const result = strConcat(original, original, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());

    const expected = RocStr.init("hello wonderfulhello wonderful", 30, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.eql(result));
}

test "RocStr.joinWith: result is big" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const sep_len = 2;
    var sep: [sep_len]u8 = ", ".*;
    const sep_ptr: [*]u8 = &sep;
    var roc_sep = RocStr.init(sep_ptr, sep_len, test_env.getOps());

    const elem_len = 13;
    var elem: [elem_len]u8 = "foobarbazspam".*;
    const elem_ptr: [*]u8 = &elem;
    var roc_elem = RocStr.init(elem_ptr, elem_len, test_env.getOps());

    const result_len = 43;
    var xresult: [result_len]u8 = "foobarbazspam, foobarbazspam, foobarbazspam".*;
    const result_ptr: [*]u8 = &xresult;
    var roc_result = RocStr.init(result_ptr, result_len, test_env.getOps());

    var elements: [3]RocStr = .{ roc_elem, roc_elem, roc_elem };
    const list = RocListStr{
        .list_length = 3,
        .list_capacity_or_alloc_ptr = RocList.encodeCapacity(3),
        .list_elements = @as([*]RocStr, @ptrCast(&elements)),
    };

    defer {
        roc_sep.decref(test_env.getOps());
        roc_elem.decref(test_env.getOps());
        roc_result.decref(test_env.getOps());
    }

    const result = strJoinWith(list, roc_sep, test_env.getOps());

    defer result.decref(test_env.getOps());

    try std.testing.expect(roc_result.eql(result));
}

test "joinedLength saturates instead of wrapping" {
    const max = std.math.maxInt(usize);
    const huge = RocStr{ .bytes = null, .length = max / 4 + 1, .capacity_or_alloc_ptr = 0 };
    const small = RocStr.fromSliceSmall("abc");

    try std.testing.expectEqual(@as(usize, 8), joinedLength(&.{ small, small }, 2));
    try std.testing.expectEqual(@as(usize, max), joinedLength(&.{ huge, huge, huge, huge }, 0));
    try std.testing.expectEqual(@as(usize, max), joinedLength(&.{ small, small, small }, max / 2 + 1));
}

test "strJoinWithC: consuming a unique heap List(Str) frees its element strings" {
    // Regression test: `strJoinWithC` consumes the list and must decref each
    // (heap) element string. A previous implementation did this through a
    // `&strDecref` function-pointer callback handed to `RocList.decref`; on
    // x64win the COFF linker misresolved that pointer (into `.rdata`), so the
    // element loop never ran and every heap element string leaked. The leak
    // checker in `std.testing.allocator` (via TestEnv.deinit) catches a
    // regression here.
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // 33-char literals are longer than SMALL_STRING_SIZE, so they allocate on
    // the heap rather than living inline in the RocStr.
    const a = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";
    const b = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb";
    const s1 = RocStr.init(a.ptr, a.len, test_env.getOps());
    const s2 = RocStr.init(b.ptr, b.len, test_env.getOps());
    try std.testing.expect(!s1.isSmallStr());
    try std.testing.expect(!s2.isSmallStr());

    // Build a unique heap List(Str) that takes ownership of the two element
    // strings (fromSlice copies the RocStr structs without incref'ing).
    const list = RocList.fromSlice(RocStr, &.{ s1, s2 }, true, test_env.getOps());

    var sep_bytes: [2]u8 = ", ".*;
    const sep = RocStr.init(&sep_bytes, sep_bytes.len, test_env.getOps());
    defer sep.decref(test_env.getOps());

    // Consumes `list`: frees both element strings and the backing allocation.
    const result = strJoinWithC(list, sep, test_env.getOps());
    defer result.decref(test_env.getOps());

    const expected = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa, bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb";
    try std.testing.expectEqualSlices(u8, expected, result.asSlice());
}

test "validateUtf8Bytes: ascii" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const raw = "abc";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    const str_result = fromUtf8(list, .Immutable, test_env.getOps());
    defer str_result.string.decref(test_env.getOps());
    try expectOk(str_result);
}

test "validateUtf8Bytes: unicode œ" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const raw = "œ";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    const str_result = fromUtf8(list, .Immutable, test_env.getOps());
    defer str_result.string.decref(test_env.getOps());
    try expectOk(str_result);
}

test "validateUtf8Bytes: unicode ∆" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const raw = "∆";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    const str_result = fromUtf8(list, .Immutable, test_env.getOps());
    defer str_result.string.decref(test_env.getOps());
    try expectOk(str_result);
}

test "validateUtf8Bytes: emoji" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const raw = "💖";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    const str_result = fromUtf8(list, .Immutable, test_env.getOps());
    defer str_result.string.decref(test_env.getOps());
    try expectOk(str_result);
}

test "validateUtf8Bytes: unicode ∆ in middle of array" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const raw = "œb∆c¬";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    const str_result = fromUtf8(list, .Immutable, test_env.getOps());
    defer str_result.string.decref(test_env.getOps());
    try expectOk(str_result);
}

test "fromUtf8Lossy: ascii, emoji" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, "r💖c", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r💖c", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "fromUtf8Lossy: valid input shares allocation and outlives borrowed list" {
    const inputs = [_][]const u8{ "a", "r💖c", "a long ASCII string exceeding inline capacity", "héllo wörld 💖 héllo wörld 💖" };
    for (inputs) |raw| {
        var test_env = TestEnv.init(std.testing.allocator);
        defer test_env.deinit();
        const ops = test_env.getOps();
        const list = RocList.fromSlice(u8, raw, false, ops);
        const res = fromUtf8Lossy(list, ops);
        defer res.decref(ops);

        try testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());
        try testing.expectEqual(@intFromPtr(list.bytes.?), @intFromPtr(res.asU8ptr()));
        try testing.expect(!list.isUnique(ops));
        list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
        try testing.expectEqualStrings(raw, res.asSlice());
    }
}

test "fromUtf8Lossy: valid seamless slice retains original allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    const raw = "héllo wörld 💖 héllo wörld 💖";
    const list = RocList.fromSlice(u8, "prefix:" ++ raw ++ ":suffix", false, ops);
    const slice = @import("list.zig").listSublistBorrowed(list, 1, 7, raw.len, false, ops);
    const res = fromUtf8Lossy(slice, ops);
    defer res.decref(ops);

    try testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());
    try testing.expectEqual(@intFromPtr(slice.bytes.?), @intFromPtr(res.asU8ptr()));
    try testing.expect(res.isSeamlessSlice());
    list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
    try testing.expectEqualStrings(raw, res.asSlice());
}

test "fromUtf8Lossy: shared input survives releasing result" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    const raw = "héllo wörld 💖 héllo wörld 💖";
    const list = RocList.fromSlice(u8, raw, false, ops);
    list.incref(1, false, ops);
    const res = fromUtf8Lossy(list, ops);
    try testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());
    try testing.expectEqual(@intFromPtr(list.bytes.?), @intFromPtr(res.asU8ptr()));
    res.decref(ops);
    list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
    try testing.expectEqualStrings(raw, list.bytes.?[0..list.len()]);
    list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
    try testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "fromUtf8Lossy: uppercase preserves borrowed bytes and seamless slices" {
    const inputs = [_][]const u8{ "abc", "abcdefghijklmnopqrstuvwxyz0123456789" };
    for (inputs) |raw| {
        for ([_]bool{ false, true }) |sliced| {
            var test_env = TestEnv.init(std.testing.allocator);
            defer test_env.deinit();
            const ops = test_env.getOps();
            const list = RocList.fromSlice(u8, raw, false, ops);
            defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
            const bytes = if (sliced)
                @import("list.zig").listSublistBorrowed(list, 1, 1, raw.len - 2, false, ops)
            else
                list;
            const expected = if (sliced) raw[1 .. raw.len - 1] else raw;
            const uppercased = strWithAsciiUppercased(fromUtf8Lossy(bytes, ops), .Immutable, ops);
            defer uppercased.decref(ops);

            try testing.expectEqualStrings(raw, list.bytes.?[0..list.len()]);
            const original = fromUtf8Lossy(bytes, ops);
            defer original.decref(ops);
            try testing.expectEqualStrings(expected, original.asSlice());
            try testing.expectEqual(expected.len, uppercased.len());
            for (expected, uppercased.asSlice()) |before, after| {
                try testing.expectEqual(ascii.toUpper(before), after);
            }
        }
    }
}

test "fromUtf8Lossy: empty input does not allocate" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const res = fromUtf8Lossy(RocList.empty(), test_env.getOps());
    defer res.decref(test_env.getOps());
    try testing.expectEqualStrings("", res.asSlice());
    try testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

fn expectErr(
    list: RocList,
    index: usize,
    problem: Utf8ByteProblem,
    test_env: *TestEnv,
) error{TestExpectedEqual}!void {
    const str_ptr = @as([*]u8, @ptrCast(list.bytes));
    const len = list.length;

    try std.testing.expectEqual(
        toErrUtf8ByteResponse(index, problem),
        validateUtf8Bytes(str_ptr, len, test_env.getOps()),
    );
}

test "validateUtf8Bytes: invalid start byte" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L426
    const raw = "ab\x80c";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        2,
        Utf8ByteProblem.InvalidStartByte,
        &test_env,
    );
}

test "validateUtf8Bytes: unexpected eof for 2 byte sequence" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L426
    const raw = "abc\xc2";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.UnexpectedEndOfSequence,
        &test_env,
    );
}

test "validateUtf8Bytes: expected continuation for 2 byte sequence" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L426
    const raw = "abc\xc2\x00";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.ExpectedContinuation,
        &test_env,
    );
}

test "validateUtf8Bytes: unexpected eof for 3 byte sequence" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L430
    const raw = "abc\xe0\x00";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.UnexpectedEndOfSequence,
        &test_env,
    );
}

test "validateUtf8Bytes: expected continuation for 3 byte sequence" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L430
    const raw = "abc\xe0\xa0\xc0";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.ExpectedContinuation,
        &test_env,
    );
}

test "validateUtf8Bytes: unexpected eof for 4 byte sequence" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L437
    const raw = "abc\xf0\x90\x00";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.UnexpectedEndOfSequence,
        &test_env,
    );
}

test "validateUtf8Bytes: expected continuation for 4 byte sequence" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L437
    const raw = "abc\xf0\x90\x80\x00";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.ExpectedContinuation,
        &test_env,
    );
}

test "validateUtf8Bytes: overlong" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L451
    const raw = "abc\xf0\x80\x80\x80";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.OverlongEncoding,
        &test_env,
    );
}

test "validateUtf8Bytes: codepoint out too large" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L465
    const raw = "abc\xf4\x90\x80\x80";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.CodepointTooLarge,
        &test_env,
    );
}

test "validateUtf8Bytes: surrogate halves" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // https://github.com/ziglang/zig/blob/0.7.x/lib/std/unicode.zig#L468
    const raw = "abc\xed\xa0\x80";
    const ptr: [*]const u8 = @as([*]const u8, @ptrCast(raw));
    const list = sliceHelp(ptr, raw.len, test_env.getOps());

    try expectErr(
        list,
        3,
        Utf8ByteProblem.EncodesSurrogateHalf,
        &test_env,
    );
}

const ExpectedUtf8Error = struct { index: usize, problem: Utf8ByteProblem };

/// The `fromUtf8` result specified by byte ranges: null for well-formed UTF-8,
/// otherwise the start index of the first ill-formed sequence and its problem.
/// A lead byte's length comes from its bit pattern alone (C0-DF: 2, E0-EF: 3,
/// F0-F7: 4). A sequence running past the end reports UnexpectedEndOfSequence
/// before its available bytes are inspected; then each continuation byte must be
/// 80-BF; then the lead and first continuation byte decide overlong encodings,
/// surrogates, and code points above U+10FFFF.
fn expectedUtf8Error(bytes: []const u8) ?ExpectedUtf8Error {
    var i: usize = 0;
    while (i < bytes.len) {
        const lead = bytes[i];
        const len: usize = switch (lead) {
            0x00...0x7F => 1,
            0xC0...0xDF => 2,
            0xE0...0xEF => 3,
            0xF0...0xF7 => 4,
            else => return .{ .index = i, .problem = .InvalidStartByte },
        };
        if (i + len > bytes.len) return .{ .index = i, .problem = .UnexpectedEndOfSequence };
        for (bytes[i + 1 .. i + len]) |byte| {
            if (byte & 0xC0 != 0x80) return .{ .index = i, .problem = .ExpectedContinuation };
        }
        if (len > 1) {
            const second = bytes[i + 1];
            const problem: ?Utf8ByteProblem = switch (lead) {
                0xC0, 0xC1 => .OverlongEncoding,
                0xE0 => if (second < 0xA0) .OverlongEncoding else null,
                0xED => if (second >= 0xA0) .EncodesSurrogateHalf else null,
                0xF0 => if (second < 0x90) .OverlongEncoding else null,
                0xF4 => if (second >= 0x90) .CodepointTooLarge else null,
                0xF5...0xF7 => .CodepointTooLarge,
                else => null,
            };
            if (problem) |p| return .{ .index = i, .problem = p };
        }
        i += len;
    }
    return null;
}

fn expectFromUtf8MatchesSpec(bytes: []const u8, ops: *RocOps) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    const list = RocList.fromSlice(u8, bytes, false, ops);
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
    const result = fromUtf8(list, .Immutable, ops);
    if (expectedUtf8Error(bytes)) |expected| {
        if (result.is_ok or result.byte_index != expected.index or result.problem_code != expected.problem) {
            result.string.decref(ops);
            std.debug.print("fromUtf8({x}) = is_ok: {}, index: {d}, problem: {s}; expected index {d}, {s}\n", .{
                bytes,
                result.is_ok,
                result.byte_index,
                @tagName(result.problem_code),
                expected.index,
                @tagName(expected.problem),
            });
            return error.TestUnexpectedResult;
        }
    } else {
        defer result.string.decref(ops);
        if (!result.is_ok) {
            std.debug.print("fromUtf8({x}) = Err(index: {d}, problem: {s}); expected Ok\n", .{
                bytes,
                result.byte_index,
                @tagName(result.problem_code),
            });
            return error.TestUnexpectedResult;
        }
        try testing.expectEqualStrings(bytes, result.string.asSlice());
    }
}

// Pins the exact `Str.from_utf8` error index and problem for every kind of
// ill-formed sequence, at positions inside and across word-sized ASCII chunks
// and near the end of the input, for the validator in
// https://github.com/roc-lang/roc/issues/13025.
test "fromUtf8: error index and problem match the byte-range specification" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    // Every two-byte input, alone.
    for (0..0x10000) |n| {
        const pair = [2]u8{ @intCast(n >> 8), @intCast(n & 0xFF) };
        try expectFromUtf8MatchesSpec(&pair, ops);
    }

    // Each non-ASCII lead byte, alone and followed by second bytes on both
    // sides of every second-byte range boundary, then by further continuation
    // and non-continuation bytes. Each sequence sits after ASCII and multi-byte
    // prefixes and before suffixes of several lengths.
    const seconds = [_]u8{ 0x00, 0x41, 0x7F, 0x80, 0x8F, 0x90, 0x9F, 0xA0, 0xBF, 0xC0, 0xF0, 0xFF };
    const thirds = [_]u8{ 0x41, 0x80, 0xBF };
    const fourths = [_]u8{ 0x41, 0x80 };
    const prefixes = [_][]const u8{ "", "abcdefg", "abcdefgh", "abcdefghi", "abcdefghijklmnopq", "\u{e9}\u{6f22}\u{1f389}ab" };
    const suffixes = [_][]const u8{ "", "z", "zzzzzzzzz", "\u{e9}" };

    var buf: [64]u8 = undefined;
    for (0x80..0x100) |lead_int| {
        const lead: u8 = @intCast(lead_int);
        var seqs: [1 + seconds.len * (1 + thirds.len * (1 + fourths.len))][4]u8 = undefined;
        var seq_lens: [seqs.len]usize = undefined;
        var count: usize = 0;
        seqs[count] = .{ lead, 0, 0, 0 };
        seq_lens[count] = 1;
        count += 1;
        for (seconds) |b1| {
            seqs[count] = .{ lead, b1, 0, 0 };
            seq_lens[count] = 2;
            count += 1;
            for (thirds) |b2| {
                seqs[count] = .{ lead, b1, b2, 0 };
                seq_lens[count] = 3;
                count += 1;
                for (fourths) |b3| {
                    seqs[count] = .{ lead, b1, b2, b3 };
                    seq_lens[count] = 4;
                    count += 1;
                }
            }
        }
        for (seqs[0..count], seq_lens[0..count]) |*seq, seq_len| {
            for (prefixes) |prefix| {
                for (suffixes) |suffix| {
                    var len: usize = 0;
                    @memcpy(buf[len..][0..prefix.len], prefix);
                    len += prefix.len;
                    @memcpy(buf[len..][0..seq_len], seq[0..seq_len]);
                    len += seq_len;
                    @memcpy(buf[len..][0..suffix.len], suffix);
                    len += suffix.len;
                    try expectFromUtf8MatchesSpec(buf[0..len], ops);
                }
            }
        }
    }

    try testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

/// Writes `len` bytes of well-formed text to `out`: ASCII, or a cycle of 2-, 3-
/// and 4-byte sequences padded with ASCII where the next one does not fit.
fn fillValidUtf8(out: []u8, multi_byte: bool) void {
    const cycle = "\u{e9}\u{6f22}\u{1f389}x";
    var i: usize = 0;
    var c: usize = 0;
    while (i < out.len) {
        const width: usize = if (!multi_byte) 1 else switch (cycle[c]) {
            0x00...0x7F => 1,
            0xC0...0xDF => 2,
            0xE0...0xEF => 3,
            else => 4,
        };
        if (width <= out.len - i) {
            @memcpy(out[i..][0..width], if (multi_byte) cycle[c..][0..width] else "a");
            i += width;
            c = (c + width) % cycle.len;
        } else {
            out[i] = 'a';
            i += 1;
        }
    }
}

// Every input length up to 80 with an ill-formed sequence at every position,
// after ASCII or multi-byte text, so errors land in each 16- and 32-byte block
// position, in the tail, and straddling block boundaries.
test "validateUtf8: errors at every position of every length up to 80" {
    const templates = [_][]const u8{
        "\x80",             "\xbf",             "\xf8",             "\xff",
        "\xc0\x80",         "\xc1\xbf",         "\xc2\x41",         "\xc2",
        "\xe0\x80\x80",     "\xe0\x9f\xbf",     "\xed\xa0\x80",     "\xe2\x82\x41",
        "\xe2\x41\x41",     "\xe2\x82",         "\xe2\x41",         "\xf0\x8f\xbf\xbf",
        "\xf4\x90\x80\x80", "\xf5\x80\x80\x80", "\xf1\x80\x80\x41", "\xf0\x9f\x98",
    };
    var buf: [80]u8 = undefined;
    for (0..buf.len + 1) |len| {
        for ([_]bool{ false, true }) |multi_byte| {
            fillValidUtf8(buf[0..len], multi_byte);
            try testing.expectEqual(@as(?Utf8Error, null), validateUtf8(buf[0..len]));
            for (templates) |template| {
                if (template.len > len) continue;
                for (0..len - template.len + 1) |pos| {
                    fillValidUtf8(buf[0..pos], multi_byte);
                    @memcpy(buf[pos..][0..template.len], template);
                    fillValidUtf8(buf[pos + template.len .. len], multi_byte);
                    const bytes = buf[0..len];
                    const expected = expectedUtf8Error(bytes).?;
                    const actual = validateUtf8(bytes) orelse {
                        std.debug.print("validateUtf8({x}) = null; expected index {d}, {s}\n", .{ bytes, expected.index, @tagName(expected.problem) });
                        return error.TestUnexpectedResult;
                    };
                    if (actual.index != expected.index or actual.problem != expected.problem) {
                        std.debug.print("validateUtf8({x}) = index {d}, {s}; expected index {d}, {s}\n", .{ bytes, actual.index, @tagName(actual.problem), expected.index, @tagName(expected.problem) });
                        return error.TestUnexpectedResult;
                    }
                }
            }
        }
    }
}

/// `Str.from_utf8_lossy` output specified by byte ranges. Well-formed sequences
/// (Unicode Table 3-7) are copied. Each ill-formed sequence becomes one U+FFFD:
/// a byte in 80-BF or F8-FF consumes itself and every directly following byte in
/// those ranges; a lead byte C0-F7 consumes itself and the continuation bytes
/// after it, up to its announced length (C0-DF: 2, E0-EF: 3, F0-F7: 4), stopping
/// early at a non-continuation byte or the end of the input. Returns the output
/// length and writes the output to `out`.
fn expectedLossyUtf8(bytes: []const u8, out: []u8) usize {
    var written: usize = 0;
    var i: usize = 0;
    while (i < bytes.len) {
        const lead = bytes[i];
        const len: usize = switch (lead) {
            0x00...0x7F => 1,
            0xC0...0xDF => 2,
            0xE0...0xEF => 3,
            0xF0...0xF7 => 4,
            else => 0,
        };
        if (len == 0) {
            i += 1;
            while (i < bytes.len and ((bytes[i] >= 0x80 and bytes[i] <= 0xBF) or bytes[i] >= 0xF8)) i += 1;
            @memcpy(out[written..][0..3], "\u{FFFD}");
            written += 3;
            continue;
        }
        var present: usize = 1;
        while (present < len and i + present < bytes.len and bytes[i + present] & 0xC0 == 0x80) present += 1;
        const well_formed = present == len and (len == 1 or switch (lead) {
            0xC0, 0xC1, 0xF5...0xF7 => false,
            0xE0 => bytes[i + 1] >= 0xA0,
            0xED => bytes[i + 1] <= 0x9F,
            0xF0 => bytes[i + 1] >= 0x90,
            0xF4 => bytes[i + 1] <= 0x8F,
            else => true,
        });
        if (well_formed) {
            @memcpy(out[written..][0..len], bytes[i..][0..len]);
            written += len;
        } else {
            @memcpy(out[written..][0..3], "\u{FFFD}");
            written += 3;
        }
        i += present;
    }
    return written;
}

fn expectFromUtf8LossyMatchesSpec(bytes: []const u8, ops: *RocOps) error{TestUnexpectedResult}!void {
    var expected_buf: [3 * 128]u8 = undefined;
    const expected = expected_buf[0..expectedLossyUtf8(bytes, &expected_buf)];
    const list = RocList.fromSlice(u8, bytes, false, ops);
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, ops);
    const result = fromUtf8Lossy(list, ops);
    defer result.decref(ops);
    if (!mem.eql(u8, expected, result.asSlice())) {
        std.debug.print("fromUtf8Lossy({x}) = {x}; expected {x}\n", .{ bytes, result.asSlice(), expected });
        return error.TestUnexpectedResult;
    }
}

test "fromUtf8Lossy: replacements match the byte-range specification" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    var buf: [80]u8 = undefined;

    // Random mostly-ASCII inputs with boundary bytes of every range mixed in.
    const alphabet = [_]u8{ 0x00, 0x41, 0x7F, 0x80, 0x8F, 0x90, 0x9F, 0xA0, 0xBF, 0xC0, 0xC1, 0xC2, 0xDF, 0xE0, 0xE1, 0xEC, 0xED, 0xEE, 0xEF, 0xF0, 0xF1, 0xF3, 0xF4, 0xF5, 0xF7, 0xF8, 0xFF };
    var prng = std.Random.DefaultPrng.init(13025);
    const random = prng.random();
    for (0..100_000) |_| {
        const len = random.uintLessThan(usize, buf.len + 1);
        const density = random.uintLessThan(u32, 4);
        for (buf[0..len]) |*byte| {
            byte.* = if (density != 0 and random.uintLessThan(u32, 4 * density) != 0) 'a' else alphabet[random.uintLessThan(usize, alphabet.len)];
        }
        try expectFromUtf8LossyMatchesSpec(buf[0..len], ops);
    }

    // Each non-ASCII lead byte followed by boundary bytes, truncated at every
    // length, between ASCII and multi-byte text.
    const seconds = [_]u8{ 0x00, 0x41, 0x7F, 0x80, 0x8F, 0x90, 0x9F, 0xA0, 0xBF, 0xC0, 0xF0, 0xFF };
    const laters = [_]u8{ 0x41, 0x80, 0xC0 };
    const prefixes = [_][]const u8{ "", "abcdefghijklmnopq", "\u{e9}\u{6f22}\u{1f389}ab" };
    const suffixes = [_][]const u8{ "", "\u{e9}", "\x80\x80" };
    for (0x80..0x100) |lead| {
        for (seconds) |b1| for (laters) |b2| for (laters) |b3| for (1..5) |seq_len| for (prefixes) |prefix| for (suffixes) |suffix| {
            const seq = [4]u8{ @intCast(lead), b1, b2, b3 };
            var len: usize = 0;
            @memcpy(buf[len..][0..prefix.len], prefix);
            len += prefix.len;
            @memcpy(buf[len..][0..seq_len], seq[0..seq_len]);
            len += seq_len;
            @memcpy(buf[len..][0..suffix.len], suffix);
            len += suffix.len;
            try expectFromUtf8LossyMatchesSpec(buf[0..len], ops);
        };
    }

    try testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "fromUtf8Lossy: invalid start byte" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, "r\x80c", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r�c", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "fromUtf8Lossy: adjacent invalid start bytes" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, "r\xFF\xFFc", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r�c", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "fromUtf8Lossy: overlong encoding" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, "r\xF0\x9F\x92\x96\x80c", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r💖�c", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "fromUtf8Lossy: expected continuation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, "r\xCFc", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r�c", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "fromUtf8Lossy: unexpected end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const list = RocList.fromSlice(u8, "r\xCF", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r�", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "fromUtf8Lossy: encodes surrogate" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // 0xd83d == 0b1101_1000_0011_1101
    //             wwww xxxx yyyy zzzz
    // becomes 0b1110_1101 0b10_1000_00 0b10_11_1101
    //           1110_wwww   10_xxxx_yy   10_yy_zzzz
    //         0xED        0x90         0xBD
    const list = RocList.fromSlice(u8, "r\xED\xA0\xBDc", false, test_env.getOps());
    defer list.decref(@alignOf(u8), @sizeOf(u8), false, null, &rcNone, test_env.getOps());

    const res = fromUtf8Lossy(list, test_env.getOps());
    defer res.decref(test_env.getOps());
    const expected = RocStr.fromSlice("r�c", test_env.getOps());
    defer expected.decref(test_env.getOps());
    try std.testing.expect(expected.eql(res));
}

test "isWhitespace" {
    try std.testing.expect(isWhitespace(' '));
    try std.testing.expect(isWhitespace('\u{00A0}'));
    try std.testing.expect(!isWhitespace('x'));
}

test "withAsciiLowercased: small str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original = RocStr.fromSlice("cOFFÉ", test_env.getOps());
    try std.testing.expect(original.isSmallStr());

    const expected = RocStr.fromSlice("coffÉ", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const str_result = strWithAsciiLowercased(original, .Immutable, test_env.getOps());
    defer str_result.decref(test_env.getOps());

    try std.testing.expect(str_result.isSmallStr());
    try std.testing.expect(str_result.eql(expected));
}

test "withAsciiLowercased: non small str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original = RocStr.fromSlice("cOFFÉ cOFFÉ cOFFÉ cOFFÉ cOFFÉ cOFFÉ", test_env.getOps());
    defer original.decref(test_env.getOps());
    try std.testing.expect(!original.isSmallStr());

    const expected = RocStr.fromSlice("coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const str_result = strWithAsciiLowercased(original, .Immutable, test_env.getOps());

    try std.testing.expect(!str_result.isSmallStr());
    try std.testing.expect(str_result.eql(expected));
}

test "withAsciiLowercased: seamless slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const l = RocStr.fromSlice("cOFFÉ cOFFÉ cOFFÉ cOFFÉ cOFFÉ cOFFÉ", test_env.getOps());
    const original = substringUnsafeC(l, 1, l.len() - 1, test_env.getOps());
    defer original.decref(test_env.getOps());

    try std.testing.expect(original.isSeamlessSlice());

    const expected = RocStr.fromSlice("offÉ coffÉ coffÉ coffÉ coffÉ coffÉ", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const str_result = strWithAsciiLowercased(original, .Immutable, test_env.getOps());

    try std.testing.expect(!str_result.isSmallStr());
    try std.testing.expect(str_result.eql(expected));
}

test "withAsciiUppercased: small str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original = RocStr.fromSlice("coffé", test_env.getOps());
    try std.testing.expect(original.isSmallStr());

    const expected = RocStr.fromSlice("COFFé", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const str_result = strWithAsciiUppercased(original, .Immutable, test_env.getOps());
    defer str_result.decref(test_env.getOps());

    try std.testing.expect(str_result.isSmallStr());
    try std.testing.expect(str_result.eql(expected));
}

test "withAsciiUppercased: non small str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original = RocStr.fromSlice("coffé coffé coffé coffé coffé coffé", test_env.getOps());
    defer original.decref(test_env.getOps());
    try std.testing.expect(!original.isSmallStr());

    const expected = RocStr.fromSlice("COFFé COFFé COFFé COFFé COFFé COFFé", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const str_result = strWithAsciiUppercased(original, .Immutable, test_env.getOps());

    try std.testing.expect(!str_result.isSmallStr());
    try std.testing.expect(str_result.eql(expected));
}

test "withAsciiUppercased: seamless slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const l = RocStr.fromSlice("coffé coffé coffé coffé coffé coffé", test_env.getOps());
    const original = substringUnsafeC(l, 1, l.len() - 1, test_env.getOps());
    defer original.decref(test_env.getOps());

    try std.testing.expect(original.isSeamlessSlice());

    const expected = RocStr.fromSlice("OFFé COFFé COFFé COFFé COFFé COFFé", test_env.getOps());
    defer expected.decref(test_env.getOps());

    const str_result = strWithAsciiUppercased(original, .Immutable, test_env.getOps());

    try std.testing.expect(!str_result.isSmallStr());
    try std.testing.expect(str_result.eql(expected));
}

test "wordCaselessAsciiEqualMasked matches shared SWAR vectors" {
    // These vectors are the shared contract between this builtin and the inline
    // LLVM emitter `MonoLlvmCodeGen.emitSwarCaselessAsciiEqualMasked`. Driving
    // them here pins the Zig side; a drift in either implementation against this
    // table is a failing test.
    for (swar_caseless_word_vectors, 0..) |vec, i| {
        const left = std.mem.readInt(u64, &vec.left, .little);
        const right = std.mem.readInt(u64, &vec.right, .little);
        const active = caselessActiveMask(vec.active_len);
        const got = wordCaselessAsciiEqualMasked(left, right, active);
        std.testing.expectEqual(vec.expected, got) catch |err| {
            std.debug.print(
                "SWAR vector #{d} failed: left={s} right={s} active_len={d} expected={} got={}\n",
                .{ i, &vec.left, &vec.right, vec.active_len, vec.expected, got },
            );
            return err;
        };
    }
}

test "caselessAsciiEquals: same str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("coFféÉ", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str1);
    try std.testing.expect(are_equal);
}

test "caselessAsciiEquals: differently capitalized non-ascii char" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("coffé", test_env.getOps());
    defer str1.decref(test_env.getOps());
    try std.testing.expect(str1.isSmallStr());

    const str2 = RocStr.fromSlice("coffÉ", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str2);
    try std.testing.expect(!are_equal);
}

test "caselessAsciiEquals: small str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("coffé", test_env.getOps());
    defer str1.decref(test_env.getOps());
    try std.testing.expect(str1.isSmallStr());

    const str2 = RocStr.fromSlice("COFFé", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str2);
    try std.testing.expect(are_equal);
}

test "caselessAsciiEquals: non small str" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("coffé coffé coffé coffé coffé coffé", test_env.getOps());
    defer str1.decref(test_env.getOps());
    try std.testing.expect(!str1.isSmallStr());

    const str2 = RocStr.fromSlice("COFFé COFFé COFFé COFFé COFFé COFFé", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str2);

    try std.testing.expect(are_equal);
}

test "caselessAsciiEquals: seamless slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const l = RocStr.fromSlice("coffé coffé coffé coffé coffé coffé", test_env.getOps());
    const str1 = substringUnsafeC(l, 1, l.len() - 1, test_env.getOps());
    defer str1.decref(test_env.getOps());

    try std.testing.expect(str1.isSeamlessSlice());

    const str2 = RocStr.fromSlice("OFFé COFFé COFFé COFFé COFFé COFFé", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str2);

    try std.testing.expect(are_equal);
}

test "caselessAsciiEquals: short seamless slice at allocation end" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const source = RocStr.fromSlice("012345678901234567890123456789aBc", test_env.getOps());
    const str1 = substringUnsafeC(source, source.len() - 3, 3, test_env.getOps());
    defer str1.decref(test_env.getOps());

    try std.testing.expect(str1.isSeamlessSlice());

    const str2 = RocStr.fromSlice("AbC", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str2);

    try std.testing.expect(are_equal);
}

test "caselessAsciiEquals: punctuation with ascii case bit is not equal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("@[\\]^_", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("`{|}~\x7F", test_env.getOps());
    defer str2.decref(test_env.getOps());

    const are_equal = strCaselessAsciiEquals(str1, str2);

    try std.testing.expect(!are_equal);
}

test "caselessAsciiEquals: exact u64 chunk with alnum dash" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("AbCd-123", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("aBcD-123", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 8), str1.len());
    try std.testing.expect(strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: masked tail with alnum dash" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("Content-Length", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("content-length", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 14), str1.len());
    try std.testing.expect(strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: different lengths are not equal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("Content-Length", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("content-lengths", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expect(!strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: underscore exact byte still matches with ascii case folding" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("x_auth_token", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("X_AUTH_TOKEN", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expect(strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: exact ineligible bytes do not block ascii case folding" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("A_\x7Fé-Z9", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("a_\x7Fé-z9", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 8), str1.len());
    try std.testing.expect(strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: underscore with ascii case-bit pair is not equal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("_abc", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("\x7FABC", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expect(!strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: trailing underscore with ascii case-bit pair is not equal" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("abc_", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("ABC\x7F", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expect(!strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: unicode fallback inside u64 chunk" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("café-AB", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("CAFé-ab", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 8), str1.len());
    try std.testing.expect(strCaselessAsciiEquals(str1, str2));
}

test "caselessAsciiEquals: unicode capitalization still differs" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str1 = RocStr.fromSlice("café-AB", test_env.getOps());
    defer str1.decref(test_env.getOps());

    const str2 = RocStr.fromSlice("CAFÉ-ab", test_env.getOps());
    defer str2.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 8), str1.len());
    try std.testing.expect(!strCaselessAsciiEquals(str1, str2));
}

test "dropPrefixCaselessAscii: small string success does not allocate" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const source = RocStr.fromSlice("Cache-Control: 0", test_env.getOps());
    const prefix = RocStr.fromSlice("cache-control", test_env.getOps());

    const result = strDropPrefixCaselessAscii(source, prefix, test_env.getOps());

    try std.testing.expect(result.found);
    try std.testing.expect(result.after.eql(RocStr.fromSlice(": 0", test_env.getOps())));
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "dropPrefixCaselessAscii: miss does not retain or allocate" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const source = RocStr.fromSlice("Cache-Control: 0", test_env.getOps());
    const prefix = RocStr.fromSlice("content-length", test_env.getOps());

    const result = strDropPrefixCaselessAscii(source, prefix, test_env.getOps());

    try std.testing.expect(!result.found);
    try std.testing.expect(result.after.eql(RocStr.empty()));
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "dropPrefixCaselessAscii: non-ascii bytes match exactly only" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const source = RocStr.fromSlice("café: 0", test_env.getOps());
    const same_accent = RocStr.fromSlice("CAFé", test_env.getOps());
    const different_accent = RocStr.fromSlice("CAFÉ", test_env.getOps());

    const found = strDropPrefixCaselessAscii(source, same_accent, test_env.getOps());
    const not_found = strDropPrefixCaselessAscii(source, different_accent, test_env.getOps());

    try std.testing.expect(found.found);
    try std.testing.expect(found.after.eql(RocStr.fromSlice(": 0", test_env.getOps())));
    try std.testing.expect(!not_found.found);
    try std.testing.expect(not_found.after.eql(RocStr.empty()));
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "dropPrefixCaselessAscii: punctuation case-bit pairs do not match" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const source = RocStr.fromSlice("X_Auth: 0", test_env.getOps());
    const exact_punctuation = RocStr.fromSlice("x_auth", test_env.getOps());
    const case_bit_punctuation = RocStr.fromSlice("x\x7Fauth", test_env.getOps());

    const found = strDropPrefixCaselessAscii(source, exact_punctuation, test_env.getOps());
    const not_found = strDropPrefixCaselessAscii(source, case_bit_punctuation, test_env.getOps());

    try std.testing.expect(found.found);
    try std.testing.expect(found.after.eql(RocStr.fromSlice(": 0", test_env.getOps())));
    try std.testing.expect(!not_found.found);
    try std.testing.expect(not_found.after.eql(RocStr.empty()));
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "strTrim: empty" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const trimmedEmpty = strTrim(RocStr.empty(), .Immutable, test_env.getOps());
    try std.testing.expect(trimmedEmpty.eql(RocStr.empty()));
}

test "strTrim: null byte" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const bytes = [_]u8{0};
    const original = RocStr.init(&bytes, 1, test_env.getOps());

    try std.testing.expectEqual(@as(usize, 1), original.len());
    try std.testing.expectEqual(@as(usize, SMALL_STR_MAX_LENGTH), original.getCapacity());

    const original_with_capacity = reserve(original, 40, .Immutable, test_env.getOps());
    defer original_with_capacity.decref(test_env.getOps());

    try std.testing.expectEqual(@as(usize, 1), original_with_capacity.len());
    try std.testing.expectEqual(@as(usize, 41), original_with_capacity.getCapacity());

    const trimmed = strTrim(original.clone(test_env.getOps()), .Immutable, test_env.getOps());
    defer trimmed.decref(test_env.getOps());

    try std.testing.expect(original.eql(trimmed));
}

test "strTrim: blank" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original_bytes = "   ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());

    const trimmed = strTrim(original, .Immutable, test_env.getOps());
    defer trimmed.decref(test_env.getOps());

    try std.testing.expect(trimmed.eql(RocStr.empty()));
}

test "strTrim: large to small sized slice" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original_bytes = "             hello         ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());

    try std.testing.expect(!original.isSmallStr());

    const expected_bytes = "hello";
    const expected = RocStr.init(expected_bytes, expected_bytes.len, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.isSmallStr());

    try std.testing.expect(original.isUnique());
    const trimmed = strTrim(original, .Immutable, test_env.getOps());
    defer trimmed.decref(test_env.getOps());

    try std.testing.expect(trimmed.eql(expected));
    try std.testing.expect(!trimmed.isSmallStr());
}

test "strTrim: small to small" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original_bytes = " hello ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());
    defer original.decref(test_env.getOps());

    try std.testing.expect(original.isSmallStr());

    const expected_bytes = "hello";
    const expected = RocStr.init(expected_bytes, expected_bytes.len, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.isSmallStr());

    const trimmed = strTrim(original, .Immutable, test_env.getOps());

    try std.testing.expect(trimmed.eql(expected));
    try std.testing.expect(trimmed.isSmallStr());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "strTrimStart: empty" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const trimmedEmpty = strTrimStart(RocStr.empty(), .Immutable, test_env.getOps());
    try std.testing.expect(trimmedEmpty.eql(RocStr.empty()));
}

test "strTrimStart: blank" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original_bytes = "   ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());
    defer original.decref(test_env.getOps());

    const trimmed = strTrimStart(original, .Immutable, test_env.getOps());

    try std.testing.expect(trimmed.eql(RocStr.empty()));
}

test "strTrimStart: large to small" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // `original` will be consumed by the concat; do not free explicitly
    const original_bytes = "                    hello ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());

    try std.testing.expect(!original.isSmallStr());

    const expected_bytes = "hello ";
    const expected = RocStr.init(expected_bytes, expected_bytes.len, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.isSmallStr());

    const trimmed = strTrimStart(original, .Immutable, test_env.getOps());
    defer trimmed.decref(test_env.getOps());

    try std.testing.expect(trimmed.eql(expected));
    try std.testing.expect(!trimmed.isSmallStr());
}

test "strTrimStart: small to small" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original_bytes = " hello ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());
    defer original.decref(test_env.getOps());

    try std.testing.expect(original.isSmallStr());

    const expected_bytes = "hello ";
    const expected = RocStr.init(expected_bytes, expected_bytes.len, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.isSmallStr());

    const trimmed = strTrimStart(original, .Immutable, test_env.getOps());

    try std.testing.expect(trimmed.eql(expected));
    try std.testing.expect(trimmed.isSmallStr());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "strTrimEnd: empty" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const trimmedEmpty = strTrimEnd(RocStr.empty(), .Immutable, test_env.getOps());
    try std.testing.expect(trimmedEmpty.eql(RocStr.empty()));
}

test "strTrimEnd: blank" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const original_bytes = "   ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());
    defer original.decref(test_env.getOps());

    const trimmed = strTrimEnd(original, .Immutable, test_env.getOps());

    try std.testing.expect(trimmed.eql(RocStr.empty()));
}

test "strTrimEnd: large to small" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // `original` will be consumed by the concat; do not free explicitly
    const original_bytes = " hello                    ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());

    try std.testing.expect(!original.isSmallStr());

    const expected_bytes = " hello";
    const expected = RocStr.init(expected_bytes, expected_bytes.len, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.isSmallStr());

    const trimmed = strTrimEnd(original, .Immutable, test_env.getOps());
    defer trimmed.decref(test_env.getOps());

    try std.testing.expect(trimmed.eql(expected));
    try std.testing.expect(!trimmed.isSmallStr());
}

test "strTrimEnd: small to small" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const original_bytes = " hello ";
    const original = RocStr.init(original_bytes, original_bytes.len, test_env.getOps());
    defer original.decref(test_env.getOps());

    try std.testing.expect(original.isSmallStr());

    const expected_bytes = " hello";
    const expected = RocStr.init(expected_bytes, expected_bytes.len, test_env.getOps());
    defer expected.decref(test_env.getOps());

    try std.testing.expect(expected.isSmallStr());

    const trimmed = strTrimEnd(original, .Immutable, test_env.getOps());

    try std.testing.expect(trimmed.eql(expected));
    try std.testing.expect(trimmed.isSmallStr());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "ReverseUtf8View: hello world" {
    const original_bytes = "hello world";
    const expected_bytes = "dlrow olleh";

    var i: usize = 0;
    var iter = ReverseUtf8View.initUnchecked(original_bytes).iterator();
    while (iter.nextCodepoint()) |codepoint| {
        try std.testing.expect(expected_bytes[i] == codepoint);
        i += 1;
    }
}

test "ReverseUtf8View: empty" {
    const original_bytes = "";

    var iter = ReverseUtf8View.initUnchecked(original_bytes).iterator();
    while (iter.nextCodepoint()) |_| {
        try std.testing.expect(false);
    }
}

test "capacity: small string" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data_bytes = "foobar";
    var data = RocStr.init(data_bytes, data_bytes.len, test_env.getOps());
    defer data.decref(test_env.getOps());

    try std.testing.expectEqual(data.getCapacity(), SMALL_STR_MAX_LENGTH);
}

test "capacity: big string" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const data_bytes = "a string so large that it must be heap-allocated";
    var data = RocStr.init(data_bytes, data_bytes.len, test_env.getOps());
    defer data.decref(test_env.getOps());

    try std.testing.expect(data.getCapacity() >= data_bytes.len);
}

test "RocStr single-thread incref/decref pair frees on zero" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const str = RocStr.fromSlice("a string long enough to require a heap allocation", test_env.getOps());
    try std.testing.expect(!str.isSmallStr());
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    str.increfWithAtomicity(2, .single_thread, test_env.getOps());
    str.decrefWithAtomicity(.single_thread, test_env.getOps());
    str.decrefWithAtomicity(.single_thread, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    str.decrefWithAtomicity(.single_thread, test_env.getOps());
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "strConcat InPlace reuses the unique big allocation without a uniqueness check" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const base = RocStr.fromSlice("a string long enough to be heap allocated", test_env.getOps());
    try std.testing.expect(!base.isSmallStr());
    const with_capacity = reserve(base, 16, .Immutable, test_env.getOps());
    const original_bytes = with_capacity.bytes;

    const suffix = RocStr.fromSlice("!?", test_env.getOps());
    const result = strConcat(with_capacity, suffix, .InPlace, test_env.getOps());
    defer result.decref(test_env.getOps());

    try std.testing.expectEqual(original_bytes, result.bytes);
    try std.testing.expect(std.mem.eql(u8, result.asSlice(), "a string long enough to be heap allocated!?"));
}

test "strConcat Immutable copies a shared big allocation" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const base = RocStr.fromSlice("a string long enough to be heap allocated", test_env.getOps());
    try std.testing.expect(!base.isSmallStr());
    const original_bytes = base.bytes;

    // Hold a second reference so the checked path must copy.
    base.incref(1, test_env.getOps());

    const suffix = RocStr.fromSlice("!?", test_env.getOps());
    const result = strConcat(base, suffix, .Immutable, test_env.getOps());
    defer result.decref(test_env.getOps());
    defer base.decref(test_env.getOps());

    try std.testing.expect(result.bytes != original_bytes);
    try std.testing.expectEqual(utils.geometricGrowth(base.len(), 1), result.getCapacity());
    try std.testing.expect(std.mem.eql(u8, result.asSlice(), "a string long enough to be heap allocated!?"));
    try std.testing.expect(std.mem.eql(u8, base.asSlice(), "a string long enough to be heap allocated"));
}

test "default-platform RocStr view matches canonical RocStr layout" {
    // The freestanding default-platform runtimes cannot import this module, so
    // they read the RocStr encoding through `default_platform/roc_str_view.zig`.
    // Assert that view's layout stays byte-for-byte identical to the canonical
    // struct so the host boundary cannot silently drift.
    const View = @import("roc_str_view").RocStr;

    try std.testing.expectEqual(@sizeOf(RocStr), @sizeOf(View));
    try std.testing.expectEqual(@alignOf(RocStr), @alignOf(View));

    const canonical_info = @typeInfo(RocStr).@"struct";
    const view_info = @typeInfo(View).@"struct";
    try std.testing.expectEqual(canonical_info.field_names.len, view_info.field_names.len);
    inline for (canonical_info.field_names, canonical_info.field_types, view_info.field_names, view_info.field_types) |canonical_name, CanonicalType, view_name, ViewType| {
        try std.testing.expect(std.mem.eql(u8, canonical_name, view_name));
        try std.testing.expectEqual(CanonicalType, ViewType);
        try std.testing.expectEqual(@offsetOf(RocStr, canonical_name), @offsetOf(View, view_name));
    }
}

test "default-platform RocStr view constants match canonical representation" {
    const view = @import("roc_str_view");

    try std.testing.expectEqual(SEAMLESS_SLICE_TAG, view.seamless_slice_tag);
    try std.testing.expectEqual(RocStr.small_str_flag, view.small_str_flag);
    try std.testing.expectEqual(RocStr.capacity_shift, view.capacity_shift);
    try std.testing.expectEqual(RocList.capacity_shift, view.capacity_shift);
    try std.testing.expectEqual(utils.REFCOUNT_STATIC_DATA, view.static_refcount);
}

const default_platform_view_dealloc = struct {
    var released: ?*anyopaque = null;

    fn record(ptr: *anyopaque, _: usize) callconv(.c) void {
        std.debug.assert(released == null);
        released = ptr;
    }
};

fn defaultPlatformView(canonical: RocStr) @import("roc_str_view").RocStr {
    return std.mem.bytesToValue(@import("roc_str_view").RocStr, std.mem.asBytes(&canonical));
}

fn expectDefaultPlatformViewAgrees(canonical: RocStr) error{TestExpectedEqual}!void {
    const view = defaultPlatformView(canonical);

    try std.testing.expectEqual(canonical.isSmallStr(), view.isSmallStr());
    try std.testing.expectEqual(canonical.isSeamlessSlice(), view.isSeamlessSlice());
    try std.testing.expectEqual(canonical.len(), view.len());
    try std.testing.expectEqualStrings(canonical.asSlice(), view.asSlice());
    if (canonical.isSmallStr()) {
        try std.testing.expectEqual(@as(?[*]u8, null), view.allocationPtr());
    } else {
        try std.testing.expectEqual(canonical.getAllocationPtr(), view.allocationPtr());
    }
}

test "default-platform RocStr view agrees with canonical RocStr" {
    var env = TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    // Small strings, including the empty string and one filling every inline byte.
    try expectDefaultPlatformViewAgrees(RocStr.empty());
    try expectDefaultPlatformViewAgrees(RocStr.fromSliceSmall("small"));
    const full_small: [SMALL_STR_MAX_LENGTH]u8 = @splat('a');
    try expectDefaultPlatformViewAgrees(RocStr.fromSliceSmall(&full_small));

    // A big string, then a seamless slice into a list allocation.
    const big = RocStr.fromSlice("a string long enough to be heap allocated", ops);
    try expectDefaultPlatformViewAgrees(big);
    const list = RocList.fromSlice(u8, "a list long enough to back a seamless slice", false, ops);
    const slice = RocStr.fromSubListUnsafe(list, 2, 30, .Immutable, ops);
    try std.testing.expect(slice.isSeamlessSlice());
    try expectDefaultPlatformViewAgrees(slice);

    // A static-lifetime allocation.
    var static_storage: [8]usize = undefined;
    static_storage[0] = @bitCast(utils.REFCOUNT_STATIC_DATA);
    const static_bytes: [*]u8 = @ptrCast(&static_storage[1]);
    const static_text = "static bytes long enough to be big";
    @memcpy(static_bytes[0..static_text.len], static_text);
    const static_str = RocStr{
        .bytes = static_bytes,
        .capacity_or_alloc_ptr = RocStr.encodeCapacity(static_text.len),
        .length = static_text.len,
    };
    try expectDefaultPlatformViewAgrees(static_str);

    // Static data is never released, and its count is never touched.
    default_platform_view_dealloc.released = null;
    var static_view = defaultPlatformView(static_str);
    static_view.decref(&default_platform_view_dealloc.record);
    try std.testing.expectEqual(@as(?*anyopaque, null), default_platform_view_dealloc.released);
    try std.testing.expectEqual(@as(usize, @bitCast(utils.REFCOUNT_STATIC_DATA)), static_storage[0]);

    // Small strings own no allocation.
    var small_view = defaultPlatformView(RocStr.fromSliceSmall("small"));
    small_view.decref(&default_platform_view_dealloc.record);
    try std.testing.expectEqual(@as(?*anyopaque, null), default_platform_view_dealloc.released);

    // A shared slice drops to unique without releasing, as the canonical decref would.
    // The slice borrows the list's single reference, so sharing it takes one more.
    slice.incref(1, ops);
    var slice_view = defaultPlatformView(slice);
    slice_view.decref(&default_platform_view_dealloc.record);
    try std.testing.expectEqual(@as(?*anyopaque, null), default_platform_view_dealloc.released);
    try std.testing.expect(slice.isUnique());

    // Releasing the last reference frees the same allocation the canonical decref frees.
    const allocation_count = env.getAllocationCount();
    var big_view = defaultPlatformView(big);
    big_view.decref(&default_platform_view_dealloc.record);
    const released = default_platform_view_dealloc.released orelse return error.TestExpectedRelease;
    try std.testing.expect(env.allocation_map.contains(released));
    ops.roc_dealloc(ops, released, RocStr.alignment);
    try std.testing.expectEqual(allocation_count - 1, env.getAllocationCount());

    list.decref(1, 1, false, null, &rcNone, ops);
    try std.testing.expectEqual(@as(usize, 0), env.getAllocationCount());
}

test "validated UTF-8 construction: inline copies and retained heap ownership" {
    var env = TestEnv.init(std.testing.allocator);
    defer env.deinit();
    inline for (.{ "", "Roc🐦", "a longer valid UTF-8 string containing 🐦 and €" }) |text| {
        const list = RocList.fromSlice(u8, text, false, env.getOps());
        const result = fromUtf8Validated(list, env.getOps());
        try testing.expectEqualStrings(text, result.asSlice());
        if (text.len <= SMALL_STR_MAX_LENGTH) {
            try testing.expect(result.isSmallStr());
        } else {
            try testing.expectEqual(list.bytes, result.bytes);
            try testing.expectEqual(list.capacity_or_alloc_ptr, result.capacity_or_alloc_ptr);
        }
        list.decref(1, 1, false, null, &rcNone, env.getOps());
        // The returned string remains owned after the borrowed source is gone.
        try testing.expectEqualStrings(text, result.asSlice());
        result.decref(env.getOps());
        try testing.expectEqual(@as(usize, 0), env.allocation_map.count());
    }
}

test "validated UTF-8 construction: seamless slices retain their allocation" {
    var env = TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const text = "prefix: a long slice containing 🐦 and € survives its source";
    const list = RocList.fromSlice(u8, text, false, env.getOps());
    const slice = @import("list.zig").listSublistBorrowed(list, 1, 8, text.len - 8, false, env.getOps());
    const result = fromUtf8Validated(slice, env.getOps());
    try testing.expect(result.isSeamlessSlice());
    try testing.expectEqual(slice.bytes, result.bytes);
    list.decref(1, 1, false, null, &rcNone, env.getOps());
    try testing.expectEqualStrings(text[8..], result.asSlice());
    result.decref(env.getOps());
    try testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

/// Static storage for one test string: the static refcount word, then
/// `bytes`. `str` is the frozen form of a string holding those bytes with
/// room for `capacity`.
const StaticTestStr = struct {
    words: [9]usize,
    len: usize,

    fn init(bytes: []const u8) StaticTestStr {
        var result: StaticTestStr = .{ .words = @splat(0), .len = bytes.len };
        result.words[0] = @bitCast(utils.REFCOUNT_STATIC_DATA);
        const dest: [*]u8 = @ptrCast(&result.words[1]);
        @memcpy(dest[0..bytes.len], bytes);
        return result;
    }

    fn str(self: *StaticTestStr, capacity: usize) RocStr {
        return .{
            .bytes = @ptrCast(&self.words[1]),
            .capacity_or_alloc_ptr = RocStr.encodeCapacity(capacity),
            .length = self.len,
        };
    }
};

test "a static string is never unique and its copy keeps the recorded capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    var storage = StaticTestStr.init("ab");
    const static_str = storage.str(100);
    try std.testing.expect(static_str.isStaticData());
    try std.testing.expect(!static_str.isUnique());
    try std.testing.expectEqual(@as(usize, 100), static_str.copyCapacity());

    // Appending copies once, into the capacity the descriptor records.
    var appended = strConcat(static_str, RocStr.fromSliceSmall("cd"), .Immutable, ops);
    defer appended.decref(ops);
    try std.testing.expect(appended.isUnique());
    try std.testing.expect(!appended.isSmallStr());
    try std.testing.expectEqualStrings("abcd", appended.asSlice());
    try std.testing.expectEqual(@as(usize, 100), appended.getCapacity());
    const allocation = appended.bytes;
    appended = strConcat(appended, RocStr.fromSliceSmall("ef"), .Immutable, ops);
    try std.testing.expect(appended.bytes == allocation);
    // The static storage is untouched.
    try std.testing.expectEqual(@as(usize, @bitCast(utils.REFCOUNT_STATIC_DATA)), storage.words[0]);
    try std.testing.expectEqualStrings("ab", static_str.asSlice());
}

test "a static string with no bytes reserves its recorded capacity on the first append" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    // The frozen form of `Str.with_capacity(100)`.
    var storage = StaticTestStr.init("");
    const appended = strConcat(storage.str(100), RocStr.fromSliceSmall("x"), .Immutable, ops);
    defer appended.decref(ops);
    try std.testing.expectEqualStrings("x", appended.asSlice());
    try std.testing.expectEqual(@as(usize, 100), appended.getCapacity());
}

test "a static string outgrown by an append grows from its recorded capacity" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const text = "a literal long enough to be a big string";
    var storage = StaticTestStr.init(text);
    // A literal has no spare capacity, so the copy takes one geometric step
    // from its bytes, as a uniquely owned string of that length would.
    const appended = strConcat(storage.str(text.len), RocStr.fromSliceSmall("!"), .Immutable, ops);
    defer appended.decref(ops);
    try std.testing.expectEqual(utils.geometricGrowth(text.len, 1), appended.getCapacity());
}

test "Str.reserve hands back only a string nobody else holds" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    // Static data whose recorded capacity covers the request is still copied:
    // it has no room for the bytes the capacity promises.
    var storage = StaticTestStr.init("ab");
    const from_static = reserve(storage.str(100), 50, .Immutable, ops);
    defer from_static.decref(ops);
    try std.testing.expect(from_static.isUnique());
    try std.testing.expect(from_static.bytes != storage.str(100).bytes);
    try std.testing.expectEqual(@as(usize, 100), from_static.getCapacity());
    try std.testing.expectEqualStrings("ab", from_static.asSlice());

    // So is a string another reference holds.
    var shared = withCapacityC(100, ops);
    shared.incref(1, ops);
    defer shared.decref(ops);
    const from_shared = reserve(shared, 50, .Immutable, ops);
    defer from_shared.decref(ops);
    try std.testing.expect(from_shared.bytes != shared.bytes);
    try std.testing.expect(from_shared.isUnique());
    try std.testing.expectEqual(@as(usize, 50), from_shared.getCapacity());

    // A unique string with room keeps its allocation.
    const unique = withCapacityC(100, ops);
    const kept = reserve(unique, 50, .Immutable, ops);
    defer kept.decref(ops);
    try std.testing.expect(kept.bytes == unique.bytes);
}

test "smallStringFromPtr copies every length 0..SMALL_STRING_SIZE-1 exactly" {
    const alphabet = "0123456789abcdefghijklmno";
    for (0..SMALL_STRING_SIZE) |len| {
        const s = smallStringFromPtr(alphabet.ptr, len);
        try std.testing.expect(s.isSmallStr());
        try std.testing.expectEqual(len, s.len());
        try std.testing.expectEqualStrings(alphabet[0..len], s.asSlice());
    }
}

test "strSplitOn 1-byte delimiter: small, unique big, seamless slice, and >64 segments" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    const space = RocStr.fromSliceSmall(" ");
    const nl = RocStr.fromSliceSmall("\n");

    const freeSplitList = struct {
        fn run(list: RocList, roc_ops: *RocOps) void {
            if (list.bytes) |b| {
                const strs: [*]RocStr = @ptrCast(@alignCast(b));
                for (0..list.len()) |k| {
                    strs[k].decref(roc_ops);
                }
            }
            const noopDec = struct {
                fn dec(_: ?*anyopaque, _: ?[*]u8) callconv(.c) void {}
            }.dec;
            list.decref(@alignOf(RocStr), @sizeOf(RocStr), true, null, noopDec, roc_ops);
        }
    }.run;

    // 1. Small string cases: tokens, empty, delimiter-only, leading/trailing delimiters.
    {
        const s = RocStr.fromSliceSmall("7 6 4 2 1");
        const parts = strSplitOn(s, space, ops);
        defer freeSplitList(parts, ops);
        try std.testing.expectEqual(@as(usize, 5), parts.len());
        const strs: [*]const RocStr = @ptrCast(@alignCast(parts.bytes.?));
        try std.testing.expectEqualStrings("7", strs[0].asSlice());
        try std.testing.expectEqualStrings("6", strs[1].asSlice());
        try std.testing.expectEqualStrings("4", strs[2].asSlice());
        try std.testing.expectEqualStrings("2", strs[3].asSlice());
        try std.testing.expectEqualStrings("1", strs[4].asSlice());
    }
    {
        const s = RocStr.fromSliceSmall("");
        const parts = strSplitOn(s, space, ops);
        defer freeSplitList(parts, ops);
        try std.testing.expectEqual(@as(usize, 1), parts.len());
        const strs: [*]const RocStr = @ptrCast(@alignCast(parts.bytes.?));
        try std.testing.expectEqualStrings("", strs[0].asSlice());
    }
    {
        const parts = strSplitOn(space, space, ops);
        defer freeSplitList(parts, ops);
        try std.testing.expectEqual(@as(usize, 2), parts.len());
        const strs: [*]const RocStr = @ptrCast(@alignCast(parts.bytes.?));
        try std.testing.expectEqualStrings("", strs[0].asSlice());
        try std.testing.expectEqualStrings("", strs[1].asSlice());
    }
    {
        const s = RocStr.fromSliceSmall("  a ");
        const parts = strSplitOn(s, space, ops);
        defer freeSplitList(parts, ops);
        try std.testing.expectEqual(@as(usize, 4), parts.len());
        const strs: [*]const RocStr = @ptrCast(@alignCast(parts.bytes.?));
        try std.testing.expectEqualStrings("", strs[0].asSlice());
        try std.testing.expectEqualStrings("", strs[1].asSlice());
        try std.testing.expectEqualStrings("a", strs[2].asSlice());
        try std.testing.expectEqualStrings("", strs[3].asSlice());
    }

    // 2. Unique big string with leading delimiter + nested split of seamless slices (aoc_parse_960k shape).
    {
        const text = " first_line_is_here\n10 20 30 40 50\nalpha beta gamma";
        const big = RocStr.init(text, text.len, ops);
        defer big.decref(ops);
        const lines = strSplitOn(big, nl, ops);
        defer freeSplitList(lines, ops);
        try std.testing.expectEqual(@as(usize, 3), lines.len());
        const lstrs: [*]const RocStr = @ptrCast(@alignCast(lines.bytes.?));
        try std.testing.expectEqualStrings(" first_line_is_here", lstrs[0].asSlice());
        try std.testing.expectEqualStrings("10 20 30 40 50", lstrs[1].asSlice());
        try std.testing.expectEqualStrings("alpha beta gamma", lstrs[2].asSlice());

        // Split seamless slice `lstrs[1]` on " ".
        const nums = strSplitOn(lstrs[1], space, ops);
        defer freeSplitList(nums, ops);
        try std.testing.expectEqual(@as(usize, 5), nums.len());
        const nstrs: [*]const RocStr = @ptrCast(@alignCast(nums.bytes.?));
        try std.testing.expectEqualStrings("10", nstrs[0].asSlice());
        try std.testing.expectEqualStrings("50", nstrs[4].asSlice());

        // Split unique big string starting with delimiter (`start == 0, piece_len == 0` reuse path).
        const lead_text = " abcdefghijklmnopqrstuvwxyz_0123456789";
        const lead = RocStr.init(lead_text, lead_text.len, ops);
        defer lead.decref(ops);
        const lead_parts = strSplitOn(lead, space, ops);
        defer freeSplitList(lead_parts, ops);
        try std.testing.expectEqual(@as(usize, 2), lead_parts.len());
        const lp: [*]const RocStr = @ptrCast(@alignCast(lead_parts.bytes.?));
        try std.testing.expectEqualStrings("", lp[0].asSlice());
        try std.testing.expectEqualStrings("abcdefghijklmnopqrstuvwxyz_0123456789", lp[1].asSlice());
    }

    // 3. Exact 64/65 delimiter boundary (65 vs 66 segments) plus 80 segments.
    for ([_]usize{ 65, 66, 80 }) |seg_n| {
        var buf: [240]u8 = undefined;
        var len: usize = 0;
        for (0..seg_n) |k| {
            if (k > 0) {
                buf[len] = ',';
                len += 1;
            }
            buf[len] = @intCast('0' + (k % 10));
            len += 1;
        }
        const comma = RocStr.fromSliceSmall(",");
        const big = RocStr.init(&buf, len, ops);
        defer big.decref(ops);
        try std.testing.expectEqual(seg_n, countSegments(big, comma));
        const parts = strSplitOn(big, comma, ops);
        defer freeSplitList(parts, ops);
        try std.testing.expectEqual(seg_n, parts.len());
        const pstrs: [*]const RocStr = @ptrCast(@alignCast(parts.bytes.?));
        for (0..seg_n) |k| {
            try std.testing.expectEqual(@as(usize, 1), pstrs[k].len());
            try std.testing.expectEqual(@as(u8, @intCast('0' + (k % 10))), pstrs[k].asSlice()[0]);
        }
    }

    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}
