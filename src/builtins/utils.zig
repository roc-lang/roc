//! Core utility functions and types for the Roc runtime builtins.
//!
//! This module provides essential infrastructure for builtin operations,
//! including memory allocation interfaces, overflow detection utilities,
//! debug functions, and common types used throughout the builtin modules.
//!
//! It serves as the foundation layer that other builtin modules depend on
//! for low-level operations and host interface functions.
const std = @import("std");
const builtin = @import("builtin");
const stack_guard = @import("stack_guard.zig");

const host_abi = @import("host_abi.zig");
pub const RocOps = host_abi.RocOps;

inline fn debugPrint(comptime fmt: []const u8, args: anytype) void {
    if (comptime builtin.os.tag != .freestanding) {
        std.debug.print(fmt, args);
    }
}

/// A violated compiler invariant inside a builtin (design.md). Builds with
/// runtime safety crash through `roc_ops` with the message; optimized builds
/// treat the path as unreachable, so release builds carry no runtime check.
pub fn builtinInvariant(roc_ops: *RocOps, comptime message: []const u8) noreturn {
    if (std.debug.runtime_safety) roc_ops.crash("builtin invariant violated: " ++ message);
    unreachable; // only builds without runtime safety reach this, where design.md makes a violated invariant undefined
}

/// Performs a pointer cast with debug-mode alignment verification.
///
/// In debug builds, verifies that the pointer is properly aligned for the target type
/// and panics with detailed diagnostic information if alignment is incorrect.
/// In release builds, this is equivalent to `@ptrCast(@alignCast(ptr))`.
///
/// Usage:
/// ```
/// const typed_ptr: *usize = alignedPtrCast(*usize, raw_ptr, @src());
/// ```
///
/// The `src` parameter should always be `@src()` at the call site - this captures
/// the file, function, and line number to aid in reproducing alignment bugs.
pub inline fn alignedPtrCast(comptime T: type, ptr: anytype, src: std.builtin.SourceLocation) T {
    if (comptime builtin.mode == .debug) {
        const ptr_info = @typeInfo(T);
        if (ptr_info != .pointer) @compileError("alignedPtrCast target must be a pointer type");
        const alignment = ptr_info.pointer.attrs.@"align" orelse 0;
        const ptr_int = @intFromPtr(ptr);
        if (alignment > 0 and ptr_int % alignment != 0) {
            // No roc_ops is available here, so the @src() call site is printed before trapping.
            debugPrint("alignedPtrCast alignment failure at {s}:{d}\n", .{ src.file, src.line });
            unreachable; // callers pass only pointers aligned for T; this debug-only check names a caller that breaks that
        }
    }
    return @ptrCast(@alignCast(ptr));
}

/// Writes a typed value to a raw pointer with debug-mode alignment verification.
///
/// In debug builds, verifies that the pointer is properly aligned for the target type
/// and panics with diagnostic information if alignment is incorrect.
/// In release builds, this is equivalent to `@as(*T, @ptrCast(@alignCast(ptr))).* = value`.
///
/// Usage:
/// ```
/// writeAs(u64, raw_ptr, 42, @src());
/// ```
///
/// The `src` parameter should always be `@src()` at the call site - this captures
/// the file, function, and line number to aid in reproducing alignment bugs.
pub inline fn writeAs(comptime T: type, ptr: anytype, value: T, src: std.builtin.SourceLocation) void {
    alignedPtrCast(*T, ptr, src).* = value;
}

/// Tracks allocations for testing purposes with C ABI compatibility. Uses a single global testing allocator to track allocations. If we need multiple independent allocators we will need to modify this and use comptime.
pub const TestEnv = struct {
    const AllocationInfo = struct {
        size: usize,
        alignment: usize,
    };
    const AllocationMap = std.HashMap(*anyopaque, AllocationInfo, std.hash_map.AutoContext(*anyopaque), std.hash_map.default_max_load_percentage);

    allocation_map: AllocationMap,
    allocator: std.mem.Allocator,
    ops: ?RocOps,
    /// Every allocation made through `roc_alloc`, freed or not.
    total_allocations: usize = 0,

    pub fn init(allocator: std.mem.Allocator) TestEnv {
        return TestEnv{
            .allocation_map = AllocationMap.init(allocator),
            .allocator = allocator,
            .ops = null,
        };
    }

    pub fn getOps(self: *TestEnv) *RocOps {
        if (self.ops == null) {
            self.ops = RocOps{
                .env = @as(*anyopaque, @ptrCast(self)),
                .roc_alloc = rocAllocFn,
                .roc_dealloc = rocDeallocFn,
                .roc_realloc = rocReallocFn,
                .roc_dbg = rocDbgFn,
                .roc_expect_failed = rocExpectFailedFn,
                .roc_crashed = rocCrashedFn,
                .hosted_fns = .{ .count = 0, .fns = undefined }, // No host functions in tests
            };
        }
        return &self.ops.?;
    }

    pub fn deinit(self: *TestEnv) void {
        // Free any remaining allocations
        var iterator = self.allocation_map.iterator();
        while (iterator.next()) |entry| {
            const bytes: [*]u8 = @ptrCast(@alignCast(entry.key_ptr.*));
            const slice = bytes[0..entry.value_ptr.size];
            // For aligned allocations, we need to free them properly
            switch (entry.value_ptr.alignment) {
                1 => self.allocator.free(slice),
                2 => self.allocator.free(@as([]align(2) u8, @alignCast(slice))),
                4 => self.allocator.free(@as([]align(4) u8, @alignCast(slice))),
                8 => self.allocator.free(@as([]align(8) u8, @alignCast(slice))),
                16 => self.allocator.free(@as([]align(16) u8, @alignCast(slice))),
                else => {
                    debugPrint("Unsupported alignment in test deallocator cleanup: {d}\n", .{entry.value_ptr.alignment});
                    @trap();
                },
            }
        }

        self.allocation_map.deinit();
    }

    pub fn getAllocationCount(self: *const TestEnv) usize {
        return self.allocation_map.count();
    }

    fn rocAllocFn(ops: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
        const self: *TestEnv = @ptrCast(@alignCast(ops.env));

        // Allocate memory using the testing allocator with comptime alignment
        const ptr = switch (alignment) {
            1 => self.allocator.alignedAlloc(u8, std.mem.Alignment.@"1", length),
            2 => self.allocator.alignedAlloc(u8, std.mem.Alignment.@"2", length),
            4 => self.allocator.alignedAlloc(u8, std.mem.Alignment.@"4", length),
            8 => self.allocator.alignedAlloc(u8, std.mem.Alignment.@"8", length),
            16 => self.allocator.alignedAlloc(u8, std.mem.Alignment.@"16", length),
            else => {
                debugPrint("Unsupported alignment in test allocator: {d}\n", .{alignment});
                @trap();
            },
        } catch {
            debugPrint("Test allocation failed\n", .{});
            @trap();
        };

        // Cast the pointer to *anyopaque
        const result: *anyopaque = @ptrCast(ptr.ptr);
        self.total_allocations += 1;

        // Save the allocation in the map
        self.allocation_map.put(result, AllocationInfo{
            .size = length,
            .alignment = alignment,
        }) catch {
            self.allocator.free(ptr);
            debugPrint("Failed to track test allocation\n", .{});
            @trap();
        };

        return result;
    }

    fn rocDeallocFn(ops: *RocOps, ptr: *anyopaque, _: usize) callconv(.c) void {
        const self: *TestEnv = @ptrCast(@alignCast(ops.env));

        if (self.allocation_map.fetchRemove(ptr)) |entry| {
            const bytes: [*]u8 = @ptrCast(@alignCast(ptr));
            const slice = bytes[0..entry.value.size];
            // For aligned allocations, we need to free them properly
            switch (entry.value.alignment) {
                1 => self.allocator.free(slice),
                2 => self.allocator.free(@as([]align(2) u8, @alignCast(slice))),
                4 => self.allocator.free(@as([]align(4) u8, @alignCast(slice))),
                8 => self.allocator.free(@as([]align(8) u8, @alignCast(slice))),
                16 => self.allocator.free(@as([]align(16) u8, @alignCast(slice))),
                else => {
                    debugPrint("Unsupported alignment in test deallocator: {d}\n", .{entry.value.alignment});
                    @trap();
                },
            }
        }
    }

    fn rocReallocFn(ops: *RocOps, ptr: *anyopaque, new_length: usize, _: usize) callconv(.c) *anyopaque {
        const self: *TestEnv = @ptrCast(@alignCast(ops.env));

        // Look up the old allocation
        if (self.allocation_map.fetchRemove(ptr)) |entry| {
            const old_bytes: [*]u8 = @ptrCast(@alignCast(ptr));
            const old_slice = old_bytes[0..entry.value.size];

            // Reallocate with the same alignment
            const new_ptr = switch (entry.value.alignment) {
                1 => self.allocator.realloc(old_slice, new_length),
                2 => self.allocator.realloc(@as([]align(2) u8, @alignCast(old_slice)), new_length),
                4 => self.allocator.realloc(@as([]align(4) u8, @alignCast(old_slice)), new_length),
                8 => self.allocator.realloc(@as([]align(8) u8, @alignCast(old_slice)), new_length),
                16 => self.allocator.realloc(@as([]align(16) u8, @alignCast(old_slice)), new_length),
                else => {
                    debugPrint("Unsupported alignment in test reallocator: {d}\n", .{entry.value.alignment});
                    @trap();
                },
            } catch {
                debugPrint("Test reallocation failed\n", .{});
                @trap();
            };

            const result: *anyopaque = @ptrCast(new_ptr.ptr);

            // Update the allocation map with the new pointer and size
            self.allocation_map.put(result, AllocationInfo{
                .size = new_length,
                .alignment = entry.value.alignment,
            }) catch {
                self.allocator.free(new_ptr);
                debugPrint("Failed to track test reallocation\n", .{});
                @trap();
            };

            return result;
        } else {
            debugPrint("Test realloc: pointer not found in allocation map\n", .{});
            @trap();
        }
    }

    fn rocDbgFn(_: *RocOps, _: [*]const u8, _: usize) callconv(.c) void {}

    fn rocExpectFailedFn(_: *RocOps, _: [*]const u8, _: usize) callconv(.c) void {}

    fn rocCrashedFn(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
        const message = bytes[0..len];
        debugPrint("Roc crashed: {s}\n", .{message});
        @trap();
    }
};

/// Returns a struct type that holds a value of type T and a boolean indicating whether overflow occurred
/// Used for arithmetic operations that can detect overflow
pub fn WithOverflow(comptime T: type) type {
    return extern struct { value: T, has_overflowed: bool };
}

/// Function type for incrementing reference count
pub const Inc = fn (?[*]u8) callconv(.c) void;
/// Function type for incrementing reference count by a specific amount
pub const IncN = fn (?[*]u8, u64) callconv(.c) void;
/// Function type for decrementing reference count
pub const Dec = fn (?[*]u8) callconv(.c) void;
/// Special refcount value that marks data with whole-program lifetime.
/// When a refcount equals this value, it indicates static/constant data that should
/// never be decremented or freed. This is used for string literals, constant data,
/// and other values that live for the entire duration of the program.
///
/// The value 0 is chosen because:
/// - It's clearly distinct from normal refcounts (which start at 1)
/// - It makes the "constant" check very efficient
/// - It's safe since normal refcounts should never reach 0 while still being referenced
pub const REFCOUNT_STATIC_DATA: isize = 0;

/// The refcount word of an erased callable built in a procedure's frame
/// (design.md "Frame Callables"). The callable's erased-callable retain,
/// release, and free do nothing when they read it, and it is never unique,
/// so nothing repacks the frame's storage. It differs from
/// `REFCOUNT_STATIC_DATA` so a debug build can tell the two apart, and it is
/// negative, so the generic data-pointer operations, which a frame callable
/// never reaches, reject it in a debug build.
pub const REFCOUNT_FRAME: isize = std.math.minInt(isize);

/// `REFCOUNT_FRAME` for a target whose words are `target_word_size` bytes.
pub fn targetRefcountFrame(target_word_size: u32) i64 {
    std.debug.assert(target_word_size == 4 or target_word_size == 8);
    return if (target_word_size == 4) std.math.minInt(i32) else std.math.minInt(i64);
}

/// The refcount word of a `for` loop's step slot holding one reference
/// (design.md "Loop Step Slots"): frame storage the loop owns, into which
/// the call producing its iterator packs the step closure and each step
/// repacks its successor. A slot holding `k` references has the word
/// `REFCOUNT_FRAME + k`, so a slot is unique exactly when its word is this
/// value, and its last release turns the word into `REFCOUNT_FRAME`: the
/// release drops the capture and frees nothing.
pub const REFCOUNT_SLOT_UNIQUE: isize = REFCOUNT_FRAME + 1;

/// The largest number of references a slot may hold. A slot never leaves
/// the loop that owns it, so it holds at most a handful; the bound keeps
/// slot words far from every other refcount word, `POISON_VALUE` included.
pub const SLOT_MAX_REFS: isize = 1 << 15;

/// Whether `refcount` is the word of a slot holding at least one reference.
pub inline fn rcSlot(refcount: isize) bool {
    return refcount > REFCOUNT_FRAME and refcount <= REFCOUNT_FRAME + SLOT_MAX_REFS;
}

/// `REFCOUNT_SLOT_UNIQUE` for a target whose words are `target_word_size`
/// bytes.
pub fn targetRefcountSlotUnique(target_word_size: u32) i64 {
    return targetRefcountFrame(target_word_size) + 1;
}

comptime {
    std.debug.assert(!rcSlot(POISON_VALUE));
}

/// Low bits of a refcounted data pointer that may carry tag bits (for example a
/// recursive tag union's tag id). They are cleared before locating the refcount.
pub const DATA_PTR_TAG_MASK: usize = targetDataPtrTagMask(@sizeOf(usize));

/// `DATA_PTR_TAG_MASK` for a target whose words are `target_word_size` bytes:
/// the bits below the word alignment of the data pointer.
pub fn targetDataPtrTagMask(target_word_size: u32) u64 {
    return target_word_size - 1;
}

/// Byte offset of the refcount word from the (untagged) data pointer it
/// guards, on a target whose words are `target_word_size` bytes. The refcount
/// is the word immediately before the data.
pub fn targetRefcountOffset(target_word_size: u32) i32 {
    return -@as(i32, @intCast(target_word_size));
}

/// Scale the native byte offset of a word-sized field of an all-word extern
/// struct (such as `RocStr` or `RocList`) to a target whose words are
/// `target_word_size` bytes.
pub fn targetWordOffset(comptime native_offset: usize, target_word_size: u32) u32 {
    comptime std.debug.assert(native_offset % @sizeOf(usize) == 0);
    return @intCast(native_offset / @sizeOf(usize) * target_word_size);
}

/// Sentinel value written to freed refcount slots to detect use-after-free.
/// When memory is freed in debug mode, the refcount slot is poisoned with this value.
/// Any subsequent attempt to incref/decref this memory will trigger a panic.
/// This value is only used in debug builds and has zero overhead in release.
/// Uses a recognizable pattern that works on both 32-bit and 64-bit platforms.
pub const POISON_VALUE: isize = @bitCast(if (@sizeOf(usize) == 8)
    @as(usize, 0xDEADBEEFDEADBEEF)
else
    @as(usize, 0xDEADBEEF));
/// No-op reference count decrement function.
/// Used as a callback when elements don't contain refcounted data or in testing scenarios
/// where reference counting operations should be skipped. Matches the `Dec` function type
/// signature but performs no operations.
///
/// This is commonly passed to `decref` methods when:
/// - Testing with simple data types that don't need reference counting
/// - Working with primitive types that don't contain pointers to refcounted data
/// - As a placeholder when the decrement operation is handled elsewhere
pub fn rcNone(_: ?*anyopaque, _: ?[*]u8) callconv(.c) void {}

const Refcount = enum {
    none,
    normal,
    atomic,
};

const RC_TYPE: Refcount = .atomic;

/// How a refcount update is performed. `atomic` is always sound; callers pass
/// `single_thread` only for allocations the compiler proved no other thread
/// can ever touch, which lets the update use plain loads and stores.
pub const RcAtomicity = enum(u1) {
    atomic,
    single_thread,
};

/// Increments reference count of an RC pointer by specified amount,
/// using the given count-update atomicity.
pub fn increfRcPtr(ptr_to_refcount: *isize, amount: isize, atomicity: RcAtomicity, roc_ops: *RocOps) void {
    if (RC_TYPE == .none) return;

    // Ensure that the refcount is not whole program lifetime.
    const refcount: isize = loadRefcount(ptr_to_refcount, atomicity);

    // Debug-only assertions to catch refcount bugs early.
    if (builtin.mode == .debug) {
        if (refcount == POISON_VALUE) {
            if (builtin.os.tag != .freestanding) {
                DebugRefcountTracker.printHistory(@intFromPtr(ptr_to_refcount));
            }
            roc_ops.crash("Use-after-free: incref on already-freed memory");
        }
        if (refcount <= 0 and !rcConstant(refcount)) {
            roc_ops.crash("Invalid incref: incrementing non-positive refcount");
        }
    }

    if (!rcConstant(refcount)) {
        // Note: we assume that a refcount will never overflow.
        // As such, we do not need to cap incrementing.
        switch (atomicity) {
            .single_thread => {
                ptr_to_refcount.* = refcount +% amount;
            },
            .atomic => {
                const previous = @atomicRmw(isize, ptr_to_refcount, .Add, amount, .monotonic);
                const new_refcount = previous +% amount;
                if (new_refcount == POISON_VALUE) {
                    if (builtin.mode == .debug) {
                        if (builtin.os.tag != .freestanding) {
                            DebugRefcountTracker.printHistory(@intFromPtr(ptr_to_refcount));
                        }
                        roc_ops.crash("Use-after-free: incref on already-freed memory");
                    }
                    unreachable; // LIR ARC never increfs freed memory; only non-debug builds get past the crash above
                }
            },
        }
        if (comptime tracker_hooks_enabled) {
            DebugRefcountTracker.onIncref(@intFromPtr(ptr_to_refcount), amount);
        }
    }
}

/// Decrements the refcount pointed to directly by `bytes_or_null`,
/// using the given count-update atomicity.
pub fn decrefRcPtr(
    bytes_or_null: ?[*]isize,
    alignment: u32,
    elements_refcounted: bool,
    atomicity: RcAtomicity,
    roc_ops: *RocOps,
) void {
    // IMPORTANT: bytes_or_null is this case is expected to be a pointer to the refcount
    // (NOT the start of the data, or the start of the allocation)

    // this is of course unsafe, but we trust what we get from the llvm side
    const bytes = @as([*]isize, @ptrCast(bytes_or_null));

    return @call(
        .always_inline,
        decref_ptr_to_refcount,
        .{ bytes, alignment, elements_refcounted, atomicity, roc_ops, .decref_rc_ptr },
    );
}

/// Decrements reference count for a data pointer and frees memory if count
/// reaches zero, using the given count-update atomicity.
/// Handles tag bits in the pointer and extracts the reference count pointer.
pub fn decrefDataPtr(
    bytes_or_null: ?[*]u8,
    alignment: u32,
    elements_refcounted: bool,
    atomicity: RcAtomicity,
    roc_ops: *RocOps,
) void {
    const bytes = bytes_or_null orelse return;

    const data_ptr = @intFromPtr(bytes);

    const unmasked_ptr = data_ptr & ~DATA_PTR_TAG_MASK;
    if (unmasked_ptr == 0) return;

    // Verify alignment before @ptrFromInt
    if (comptime builtin.mode == .debug) {
        if (unmasked_ptr % @alignOf(isize) != 0) {
            roc_ops.crash("decrefDataPtr: unmasked pointer is not aligned");
        }
    }

    const isizes: [*]isize = @as([*]isize, @ptrFromInt(unmasked_ptr));
    const rc_ptr = isizes - 1;

    return decrefRcPtr(rc_ptr, alignment, elements_refcounted, atomicity, roc_ops);
}

/// Decrements reference count for a data pointer and frees memory if count reaches zero
/// Handles tag bits in the pointer and extracts the reference count pointer
/// Used for reference-counted data structures
pub fn decrefDataPtrC(
    bytes_or_null: ?[*]u8,
    alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) callconv(.c) void {
    return decrefDataPtr(bytes_or_null, alignment, elements_refcounted, .atomic, roc_ops);
}

/// Decrements reference count for a data pointer and frees memory if count
/// reaches zero, for allocations proven confined to a single thread.
/// Handles tag bits in the pointer and extracts the reference count pointer.
pub fn decrefDataPtrSingleThreadC(
    bytes_or_null: ?[*]u8,
    alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) callconv(.c) void {
    return decrefDataPtr(bytes_or_null, alignment, elements_refcounted, .single_thread, roc_ops);
}

/// Increments reference count for a data pointer by specified amount,
/// using the given count-update atomicity.
/// Handles tag bits in the pointer and extracts the reference count pointer.
pub fn increfDataPtr(
    bytes_or_null: ?[*]u8,
    inc_amount: isize,
    atomicity: RcAtomicity,
    roc_ops: *RocOps,
) void {
    const bytes = bytes_or_null orelse return;

    const ptr = @intFromPtr(bytes);

    // Strip tag bits from the pointer - recursive tag unions may store tag IDs in low bits
    const masked_ptr = ptr & ~DATA_PTR_TAG_MASK;
    if (masked_ptr == 0) return;
    const rc_addr = masked_ptr - @sizeOf(usize);

    // Verify alignment before @ptrFromInt
    if (comptime builtin.mode == .debug) {
        if (rc_addr % @alignOf(isize) != 0) {
            roc_ops.crash("increfDataPtr: refcount pointer is not aligned");
        }
    }

    const isizes: *isize = @as(*isize, @ptrFromInt(rc_addr));
    return increfRcPtr(isizes, inc_amount, atomicity, roc_ops);
}

/// Increments reference count for a data pointer by specified amount
/// Handles tag bits in the pointer and extracts the reference count pointer
/// Used for reference-counted data structures
pub fn increfDataPtrC(
    bytes_or_null: ?[*]u8,
    inc_amount: isize,
    roc_ops: *RocOps,
) callconv(.c) void {
    return increfDataPtr(bytes_or_null, inc_amount, .atomic, roc_ops);
}

/// Increments reference count for a data pointer by specified amount, for
/// allocations proven confined to a single thread.
/// Handles tag bits in the pointer and extracts the reference count pointer.
pub fn increfDataPtrSingleThreadC(
    bytes_or_null: ?[*]u8,
    inc_amount: isize,
    roc_ops: *RocOps,
) callconv(.c) void {
    return increfDataPtr(bytes_or_null, inc_amount, .single_thread, roc_ops);
}

/// Frees memory for a data pointer regardless of reference count
/// Handles tag bits in the pointer and extracts the reference count pointer
/// Used for reference-counted data structures
pub fn freeDataPtrC(
    bytes_or_null: ?[*]u8,
    alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) callconv(.c) void {
    const bytes = bytes_or_null orelse return;

    const ptr = @intFromPtr(bytes);
    const masked_ptr = ptr & ~DATA_PTR_TAG_MASK;
    if (masked_ptr == 0) return;

    const isizes: [*]isize = @as([*]isize, @ptrFromInt(masked_ptr));

    // we always store the refcount right before the data
    return freeRcPtrC(isizes - 1, alignment, elements_refcounted, roc_ops);
}

/// Frees memory for a reference count pointer regardless of current count
/// This bypasses reference counting and immediately frees the memory
/// Used internally for reference-counted allocations
pub fn freeRcPtrC(
    bytes_or_null: ?[*]isize,
    alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) callconv(.c) void {
    const bytes = bytes_or_null orelse return;
    return free_ptr_to_refcount(bytes, alignment, elements_refcounted, roc_ops);
}

/// Decrements reference count and potentially frees memory,
/// using the given count-update atomicity.
pub fn decref(
    bytes_or_null: ?[*]u8,
    data_bytes: usize,
    alignment: u32,
    elements_refcounted: bool,
    atomicity: RcAtomicity,
    roc_ops: *RocOps,
) void {
    if (data_bytes == 0) {
        return;
    }

    const bytes = bytes_or_null orelse return;

    const isizes: [*]isize = alignedPtrCast([*]isize, bytes, @src());

    decref_ptr_to_refcount(isizes - 1, alignment, elements_refcounted, atomicity, roc_ops, .decref_data_ptr);
}

inline fn free_ptr_to_refcount(
    refcount_ptr: [*]isize,
    element_alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) void {
    if (RC_TYPE == .none) return;

    // Debug-only: Track the free in the shadow refcount tracker.
    if (comptime tracker_hooks_enabled) {
        DebugRefcountTracker.onFree(@intFromPtr(refcount_ptr));
    }

    // Debug-only: Poison the refcount slot before freeing to detect use-after-free.
    // Any subsequent access to this refcount will see POISON_VALUE and panic.
    if (builtin.mode == .debug) {
        refcount_ptr[0] = POISON_VALUE;
    }

    const ptr_width = @sizeOf(usize);
    const required_space: usize = if (elements_refcounted) (2 * ptr_width) else ptr_width;
    const extra_bytes = @max(required_space, element_alignment);
    const allocation_ptr = @as([*]u8, @ptrCast(refcount_ptr)) - (extra_bytes - @sizeOf(usize));

    // Use the same alignment calculation as allocateWithRefcount
    const allocation_alignment = @max(ptr_width, element_alignment);

    // NOTE: we don't even check whether the refcount is "infinity" here!
    roc_ops.dealloc(allocation_ptr, allocation_alignment);
}

/// Reads a count for an update that follows. A count other threads may update
/// is read atomically; the value only selects the static-data and debug paths,
/// so it needs no ordering against those updates.
pub inline fn loadRefcount(refcount_ptr: *const isize, atomicity: RcAtomicity) isize {
    return switch (atomicity) {
        .single_thread => refcount_ptr.*,
        .atomic => @atomicLoad(isize, refcount_ptr, .monotonic),
    };
}

/// Releases one reference and reports whether it was the last one.
///
/// Every release path decides that an allocation is dying from this result and
/// from nothing else. A count read ahead of the decrement cannot answer that
/// question for a shared allocation: two threads holding the last two
/// references both read 2, and neither tears the allocation down.
///
/// When this returns true the caller owns the allocation exclusively. It
/// releases whatever the allocation holds and then frees it with
/// `freeRcPtrC` or `freeDataPtrC`; until then the count stays at zero.
///
/// The atomic decrement both releases and acquires. Releasing orders this
/// thread's earlier accesses to the allocation before the teardown performed
/// by whichever thread releases last, and acquiring is what lets that last
/// thread rely on the order.
inline fn release_ptr_to_refcount(
    refcount_ptr: *isize,
    atomicity: RcAtomicity,
    roc_ops: *RocOps,
    comptime site: DebugRefcountTracker.Site,
) bool {
    if (RC_TYPE == .none) return false;

    // Ensure that the refcount is not whole program lifetime.
    const refcount: isize = loadRefcount(refcount_ptr, atomicity);

    // Debug-only assertions to catch refcount bugs early.
    // Use roc_ops.crash() instead of @panic for WASM compatibility.
    if (builtin.mode == .debug) {
        if (refcount == POISON_VALUE) {
            if (builtin.os.tag != .freestanding) {
                DebugRefcountTracker.printHistory(@intFromPtr(refcount_ptr));
            }
            roc_ops.crash("Use-after-free: decref on already-freed memory");
        }
        if (refcount <= 0 and !rcConstant(refcount)) {
            if (builtin.os.tag != .freestanding) {
                DebugRefcountTracker.printHistory(@intFromPtr(refcount_ptr));
            }
            roc_ops.crash("Refcount underflow: decrementing non-positive refcount");
        }
    }

    if (comptime tracker_hooks_enabled) {
        DebugRefcountTracker.onDecref(@intFromPtr(refcount_ptr), site);
    }

    if (rcConstant(refcount)) return false;

    switch (atomicity) {
        .single_thread => {
            refcount_ptr.* = refcount -% 1;
            return refcount == 1;
        },
        .atomic => return @atomicRmw(isize, refcount_ptr, .Sub, 1, .acq_rel) == 1,
    }
}

/// Releases one reference through a pointer to the count itself, and reports
/// whether it was the last one. See `release_ptr_to_refcount` for what the
/// caller owes when it was.
pub fn releaseRcPtr(refcount_ptr: *isize, atomicity: RcAtomicity, roc_ops: *RocOps) bool {
    return release_ptr_to_refcount(refcount_ptr, atomicity, roc_ops, .decref_rc_ptr);
}

/// Releases one reference through a data pointer, and reports whether it was
/// the last one. Handles tag bits in the pointer; a null pointer holds no
/// reference. See `release_ptr_to_refcount` for what the caller owes when it
/// was the last one.
pub fn releaseDataPtr(bytes_or_null: ?[*]u8, atomicity: RcAtomicity, roc_ops: *RocOps) bool {
    const bytes = bytes_or_null orelse return false;

    const unmasked_ptr = @intFromPtr(bytes) & ~DATA_PTR_TAG_MASK;
    if (unmasked_ptr == 0) return false;

    // Verify alignment before @ptrFromInt
    if (comptime builtin.mode == .debug) {
        if (unmasked_ptr % @alignOf(isize) != 0) {
            roc_ops.crash("releaseDataPtr: unmasked pointer is not aligned");
        }
    }

    const rc_ptr: *isize = @ptrFromInt(unmasked_ptr - @sizeOf(usize));
    return release_ptr_to_refcount(rc_ptr, atomicity, roc_ops, .decref_data_ptr);
}

/// How a queued teardown takes its allocation: by releasing one reference
/// with the given count-update atomicity, or as an allocation the caller
/// already owns exclusively.
pub const DropMode = enum(u32) {
    decref_atomic,
    decref_single_thread,
    free,
};

/// The dying allocations a teardown in progress has yet to visit.
///
/// Tearing down a value of a recursive type meets more dying allocations of
/// the kind it is already tearing down: a list's elements hold lists, a box's
/// payload holds boxes. Visiting each one where it is met would nest one
/// native frame per level of the value, so a value the program built in a
/// loop could overflow the stack when dropped. A teardown instead owns a
/// queue. A dying allocation met while that teardown runs is pushed onto the
/// queue, and the teardown visits it after the allocation it is on, in a
/// loop, so native stack use does not grow with the depth of the value.
///
/// A queued allocation is exclusively owned and its count is zero, so its
/// refcount word is free: it holds the link to the next queued allocation.
/// Queuing therefore allocates nothing.
///
/// A queue takes allocations of one teardown only (`Teardown`). When a
/// teardown meets a dying allocation of a different one, that allocation
/// starts its own teardown, nested in the first and linked to it through
/// `outer`; the nested teardown finds the first one's queue through that
/// link when it meets the first kind again. Nesting is therefore bounded by
/// the number of distinct teardowns a type has, never by the size of a value.
pub const DropQueue = extern struct {
    /// The queue of the teardown this one runs inside, if any.
    outer: ?*DropQueue,
    /// Data pointer of the most recently queued allocation.
    head: ?[*]u8,
    teardown: Teardown,

    /// Everything that decides how an allocation is torn down. Allocations
    /// with equal teardowns are interchangeable to the loop that visits
    /// them, which is what lets them share a queue.
    pub const Teardown = extern struct {
        /// What releases each element or the payload: the address of a
        /// compiled helper, or any other value its owner compares by.
        child: usize,
        /// Width of one list element; zero for a box.
        element_width: usize,
        alignment: u32,
        kind: Kind,

        pub const Kind = enum(u8) { list, box };

        fn same(a: Teardown, b: Teardown) bool {
            return a.child == b.child and a.element_width == b.element_width and a.alignment == b.alignment and a.kind == b.kind;
        }
    };

    /// The queue, among `innermost` and the teardowns it runs inside, that
    /// takes allocations torn down as `teardown`.
    pub fn enclosing(innermost: ?*DropQueue, teardown: Teardown) ?*DropQueue {
        var candidate = innermost;
        while (candidate) |queue| : (candidate = queue.outer) {
            if (queue.teardown.same(teardown)) return queue;
        }
        return null;
    }

    /// Queue a dying allocation the caller owns exclusively.
    pub fn push(self: *DropQueue, data: [*]u8) void {
        const words: [*]usize = alignedPtrCast([*]usize, data, @src());
        (words - 1)[0] = @intFromPtr(self.head);
        self.head = data;
    }

    /// Take the most recently queued allocation, if any.
    pub fn pop(self: *DropQueue) ?[*]u8 {
        const data = self.head orelse return null;
        const words: [*]usize = alignedPtrCast([*]usize, data, @src());
        self.head = @ptrFromInt((words - 1)[0]);
        return data;
    }
};

/// Drops a box whose payload holds more boxes of its own teardown, without
/// nesting a native frame per box (see `DropQueue`).
///
/// `child` identifies what `dropPayload` does, for `DropQueue.Teardown`.
/// `dropPayload` releases what the payload holds and passes the queue it is
/// given to every queued teardown it reaches.
pub fn boxDropQueued(
    payload_ptr: ?[*]u8,
    alignment: u32,
    child: usize,
    outer: ?*DropQueue,
    mode: DropMode,
    context: anytype,
    comptime dropPayload: fn (@TypeOf(context), [*]u8, *DropQueue) void,
    roc_ops: *RocOps,
) void {
    if (mode == .decref_single_thread) {
        @branchHint(.likely);
        if (!releaseDataPtr(payload_ptr, .single_thread, roc_ops)) return;
    } else if (mode == .decref_atomic) {
        if (!releaseDataPtr(payload_ptr, .atomic, roc_ops)) return;
    }
    @call(.never_inline, boxDropQueuedSlow, .{ payload_ptr, alignment, child, outer, context, dropPayload, roc_ops });
}

fn boxDropQueuedSlow(
    payload_ptr: ?[*]u8,
    alignment: u32,
    child: usize,
    outer: ?*DropQueue,
    context: anytype,
    comptime dropPayload: fn (@TypeOf(context), [*]u8, *DropQueue) void,
    roc_ops: *RocOps,
) void {
    @branchHint(.cold);
    stack_guard.check();
    const data: [*]u8 = @ptrFromInt(@intFromPtr(payload_ptr) & ~DATA_PTR_TAG_MASK);
    if (@intFromPtr(data) == 0) return;
    const teardown: DropQueue.Teardown = .{ .child = child, .element_width = 0, .alignment = alignment, .kind = .box };
    if (DropQueue.enclosing(outer, teardown)) |queue| return queue.push(data);

    var queue: DropQueue = .{ .outer = outer, .head = null, .teardown = teardown };
    var dying = data;
    while (true) {
        dropPayload(context, dying, &queue);
        freeDataPtrC(dying, alignment, true, roc_ops);
        dying = queue.pop() orelse break;
    }
}

inline fn decref_ptr_to_refcount(
    refcount_ptr: [*]isize,
    element_alignment: u32,
    elements_refcounted: bool,
    atomicity: RcAtomicity,
    roc_ops: *RocOps,
    comptime site: DebugRefcountTracker.Site,
) void {
    if (release_ptr_to_refcount(&refcount_ptr[0], atomicity, roc_ops, site)) {
        free_ptr_to_refcount(refcount_ptr, element_alignment, elements_refcounted, roc_ops);
    }
}

/// Determines if a data pointer has a unique reference (refcount = 1)
/// Returns true for null pointers (they're conceptually uniquely owned)
/// Handles tag bits in the pointer and extracts the reference count
pub fn isUnique(
    bytes_or_null: ?[*]u8,
    _: *RocOps,
) callconv(.c) bool {
    const bytes = bytes_or_null orelse return true;

    const ptr = @intFromPtr(bytes);
    const masked_ptr = ptr & ~DATA_PTR_TAG_MASK;
    if (masked_ptr == 0) return true;

    const isizes: [*]isize = @as([*]isize, @ptrFromInt(masked_ptr));

    return rcUnique(loadRefcountForUniqueness(&(isizes - 1)[0]));
}

/// Reads a count to decide whether its allocation is uniquely owned. Another
/// thread holding a reference may be decrementing the count during this
/// read, so the read is atomic. It uses acquire ordering: a result of one
/// means every other thread has released its reference, and the read
/// synchronizes with those releasing decrements, so the accesses those
/// threads made through their references happen before whatever the caller
/// does with the allocation next, such as writing it in place.
pub inline fn loadRefcountForUniqueness(refcount_ptr: *const isize) isize {
    return @atomicLoad(isize, refcount_ptr, .acquire);
}

/// Checks if a reference count value indicates a unique reference (equals 1)
/// Used to determine if in-place mutation is safe for reference-counted data
pub inline fn rcUnique(refcount: isize) bool {
    switch (RC_TYPE) {
        .normal, .atomic => {
            return refcount == 1;
        },
        .none => {
            return false;
        },
    }
}

/// Checks if a reference count value indicates a constant (non-decrementable) reference
/// Constant references (REFCOUNT_MAX_ISIZE) are never freed when decremented
pub inline fn rcConstant(refcount: isize) bool {
    switch (RC_TYPE) {
        .normal, .atomic => {
            return refcount == REFCOUNT_STATIC_DATA;
        },
        .none => {
            return true;
        },
    }
}

// Growth roughly follows [fbvector](https://github.com/facebook/folly/blob/main/folly/docs/FBVector.md):
// an empty collection grows to at least 64 bytes, medium-sized ones grow by
// 1.5x, and very small or very large ones double.

/// The next capacity step in the geometric growth progression. Appends that
/// outgrow the current capacity reserve at least this much so a run of them
/// stays amortized-linear.
/// The step never exceeds `maxCollectionLen(element_width)`, so a collection
/// close to that limit can still grow to it.
pub inline fn geometricGrowth(old_capacity: usize, element_width: usize) usize {
    std.debug.assert(!collectionTooLarge(old_capacity, element_width));
    const step = if (element_width == 0)
        old_capacity
    else if (old_capacity == 0)
        64 / element_width
    else if (old_capacity < 4096 / element_width)
        old_capacity * 2
    else if (old_capacity > 4096 * 32 / element_width)
        old_capacity * 2
    else
        (old_capacity * 3 + 1) / 2;
    return if (collectionTooLarge(step, element_width)) maxCollectionLen(element_width) else step;
}

/// Crash message for an allocation whose size does not fit the address space.
pub const allocation_too_large_message = "Attempted to allocate a collection larger than the platform address space";

/// The most bytes, and the most elements, any string or list holds: the
/// largest signed pointer-sized integer. A capacity word is shifted left by
/// one to keep its low bit for the seamless-slice tag, and a string's length
/// word keeps its high bit for the small-string flag, so neither encodes more.
pub const max_collection_size: usize = std.math.maxInt(isize);

/// The most elements a string or list of `element_width`-byte elements holds.
/// Its bytes, and for zero-sized elements its count, stay within
/// `max_collection_size`.
pub inline fn maxCollectionLen(element_width: usize) usize {
    return max_collection_size / @max(element_width, 1);
}

/// Crash for a collection too large to hold. Roc-controlled sizes must crash
/// rather than wrap to a tiny allocation that the next write overruns, or to
/// a length its capacity word cannot encode. `noinline` keeps the cold path
/// out of callers.
pub noinline fn crashAllocationTooLarge(roc_ops: *RocOps) noreturn {
    roc_ops.crash(allocation_too_large_message);
}

/// Returns `count * element_width`, or crashes if the collection would exceed
/// `max_collection_size`.
///
/// A widened product rather than `@mulWithOverflow`: the builtins are inlined
/// as unoptimized bitcode, and LLVM cannot fold the intrinsic's `i1` flag once
/// it is spilled, so the guard would survive even for constant sizes. The
/// widened product is one multiply, and folds away for constant sizes.
pub inline fn checkedByteCount(count: usize, element_width: usize, roc_ops: *RocOps) usize {
    if (collectionTooLarge(count, element_width)) crashAllocationTooLarge(roc_ops);
    return count * element_width;
}

/// Whether a collection of `count` elements of `element_width` bytes would
/// exceed `max_collection_size`. Separate so tests can reach it without
/// crashing.
pub inline fn collectionTooLarge(count: usize, element_width: usize) bool {
    const Wide = @Int(.unsigned, 2 * @bitSizeOf(usize));
    return @as(Wide, count) * @max(element_width, 1) > max_collection_size;
}

/// Allocates memory with space for a reference count, for C compatibility
/// Thin wrapper around allocateWithRefcount that preserves the C calling convention
pub fn allocateWithRefcountC(
    data_bytes: usize,
    element_alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) callconv(.c) [*]u8 {
    return allocateWithRefcount(data_bytes, element_alignment, elements_refcounted, roc_ops);
}

/// Allocates memory with space for a reference count
/// Creates memory layout with refcount stored before the data pointer
/// Returns a pointer to the data portion, not the allocation start
/// Crashes if `data_bytes` exceeds `max_collection_size`.
pub fn allocateWithRefcount(
    data_bytes: usize,
    element_alignment: u32,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) [*]u8 {
    // If the element type is refcounted, we need to also allocate space to store the element count on the heap.
    // This is used so that a seamless slice can de-allocate the underlying list type.
    const ptr_width = @sizeOf(usize);
    const alignment = @max(ptr_width, element_alignment);
    const required_space: usize = if (elements_refcounted) (2 * ptr_width) else ptr_width;
    const extra_bytes = @max(required_space, element_alignment);
    // `data_bytes` is Roc-controlled. Bounded by `max_collection_size`, adding
    // the small header cannot overflow.
    if (data_bytes > max_collection_size) crashAllocationTooLarge(roc_ops);
    const length = data_bytes + extra_bytes;

    const new_bytes = @as([*]u8, @ptrCast(roc_ops.allocRaw(length, alignment)));

    const data_ptr = new_bytes + extra_bytes;

    const refcount_ptr: [*]usize = alignedPtrCast([*]usize, data_ptr - @sizeOf(usize), @src());
    refcount_ptr[0] = if (RC_TYPE == .none) REFCOUNT_STATIC_DATA else 1;

    if (comptime tracker_hooks_enabled) {
        DebugRefcountTracker.trackAlloc(@intFromPtr(refcount_ptr));
    }

    return data_ptr;
}

/// Reallocates memory for a list to accommodate growth
/// Preserves existing data and handles refcount placement
/// Returns a pointer to the data portion, not the allocation start
pub fn unsafeReallocate(
    source_ptr: [*]u8,
    element_alignment: u32,
    old_length: usize,
    new_length: usize,
    element_width: usize,
    elements_refcounted: bool,
    roc_ops: *RocOps,
) [*]u8 {
    const ptr_width: usize = @sizeOf(usize);
    const required_space: usize = if (elements_refcounted) (2 * ptr_width) else ptr_width;
    const extra_bytes = @max(required_space, element_alignment);

    // `new_length` is Roc-controlled.
    const new_width = checkedByteCount(new_length, element_width, roc_ops) + extra_bytes;

    // Callers only grow, so `old_width` is bounded by the checked `new_width`.
    std.debug.assert(old_length <= new_length);
    const old_width = extra_bytes + old_length * element_width;

    if (old_width >= new_width) {
        return source_ptr;
    }

    const old_allocation = source_ptr - extra_bytes;

    // Use the same alignment calculation as allocateWithRefcount
    const allocation_alignment = @max(ptr_width, element_alignment);

    const reallocated = roc_ops.realloc(old_allocation, new_width, allocation_alignment);

    const new_source = @as([*]u8, @ptrCast(reallocated)) + extra_bytes;
    if (comptime tracker_hooks_enabled) {
        const old_rc_addr = @intFromPtr(source_ptr - @sizeOf(usize));
        const new_rc_addr = @intFromPtr(new_source - @sizeOf(usize));
        DebugRefcountTracker.onRealloc(old_rc_addr, new_rc_addr);
    }
    return new_source;
}

/// States which comparison argument comes first, without coupling ordering to
/// "less than" or to Roc's `<` and `>` operators.
pub const Ordering = enum(u8) {
    After = 0,
    Before = 1,
    Same = 2,
};

/// Specifies whether updates should create new data or modify existing data
pub const UpdateMode = enum(u8) {
    Immutable = 0,
    InPlace = 1,
};

/// Explicit seed policy selected by the execution environment.
pub const DictSeedMode = enum { runtime, comptime_zero };

/// Generates a pseudo-random seed for dictionary hashing.
/// Uses the memory address of a function as the seed value, with the high
/// bit set as the internal runtime-seed marker. In a platform build that is the
/// host's `roc_alloc`: the program and the Boxy runtime each link their own copy
/// of the builtins, and must agree on the seed to look a key up in the same
/// dictionary. This:
/// - Changes between program runs on most OSes due to ASLR
/// - Prevents all dictionaries from using a predictable seed (avoiding DoS attacks)
/// - Provides more security than a fixed seed but less than true randomness
/// - Remains constant within a single program run
///
/// Note: On most operating systems, this will be affected by ASLR and different each run.
/// A function's address in WebAssembly is its table index, which is constant for
/// the entire build.
///
/// This says nothing about the target it is compiled for: LLVM output uses
/// builtins compiled for WebAssembly and retargeted, and a program must agree
/// with a runtime compiled for the target itself.
pub fn dictPseudoSeed() callconv(.c) u64 {
    const address: *const volatile *const anyopaque = &dict_seed_source.function;
    return @as(u64, @intCast(@intFromPtr(address.*))) | dict_runtime_seed_marker;
}

/// The function whose address is the seed. Nothing writes the variable. It
/// makes the address a word of data that code loads: code reaches the address
/// of another object's symbol through a global offset table, which an image
/// the compiler links itself does not have.
const dict_seed_source = struct {
    var function: *const anyopaque = switch (host_abi.host_role) {
        .platform => @ptrCast(host_abi.extern_host.roc_alloc),
        .in_process => @ptrCast(&dictPseudoSeed),
    };
};

const dict_runtime_seed_marker = @as(u64, 1) << 63;

test "Dict runtime seed carries its internal marker" {
    try std.testing.expect(dictPseudoSeed() & dict_runtime_seed_marker != 0);
}

/// Whether refcount operations report to `DebugRefcountTracker`. Release
/// builds compile the hooks out entirely.
const tracker_hooks_enabled = builtin.mode == .debug and builtin.os.tag != .freestanding;

/// Debug-only shadow refcount tracker.
///
/// Independently records all refcount operations and asserts consistency.
/// Active only in debug builds (zero overhead in release). Catches:
/// - Missing increfs/decrefs (shadow diverges from actual)
/// - Refcount leaks (allocations whose refcount never reaches 0)
/// - Operations on unknown/already-freed allocations
///
/// Uses static arrays (no allocator needed), following the StaticAlloc
/// pattern already used in DevRocEnv.
pub const DebugRefcountTracker = struct {
    const max_tracked = 4096;
    const max_ops = 8192;

    /// Where a refcount operation originated.
    pub const Site = enum(u8) {
        allocate_with_refcount,
        incref_rc_ptr,
        decref_rc_ptr,
        decref_data_ptr,
        decref_check_null,
        free_from_decref,
    };

    /// What one recorded refcount operation did to an allocation.
    ///
    /// `realloc` is logged against the *old* address: the allocation still
    /// exists, but its refcount now lives somewhere else, so readers holding
    /// the old address must stop reading it.
    pub const OpKind = enum(u8) { alloc, incref, decref, free, realloc };
    /// One recorded refcount operation.
    pub const OpEntry = struct {
        rc_addr: usize,
        kind: OpKind,
        /// For incref: the amount. For others: 0.
        amount: isize,
        /// Shadow refcount after this operation.
        shadow_after: isize,
        /// Where the operation originated.
        site: Site,
    };

    var rc_addrs: [max_tracked]usize = @as([max_tracked]usize, @splat(0));
    var shadow_rcs: [max_tracked]isize = @as([max_tracked]isize, @splat(0));
    var count: usize = 0;
    var active: bool = false;

    var op_log: [max_ops]OpEntry = undefined;
    var op_count: usize = 0;
    var overflowed: bool = false;
    var shadow_diagnostics: bool = true;

    pub fn enable() void {
        active = true;
        count = 0;
        op_count = 0;
        overflowed = false;
        shadow_diagnostics = true;
    }

    /// Turn off reports about the shadow counts.
    ///
    /// The shadow model follows an allocation from the address it was born
    /// with, through the increfs and decrefs that pass through this module. It
    /// does not see a count that is written directly, and reallocation moves a
    /// count to an address whose history starts empty—so a shadow count can
    /// read low even when the program is balanced. Consumers that read only
    /// the operation log (which records the events themselves, not a derived
    /// count) turn these reports off rather than print anomalies they know are
    /// artifacts.
    pub fn setShadowDiagnostics(enabled: bool) void {
        shadow_diagnostics = enabled;
    }

    pub fn disable() void {
        active = false;
    }

    /// Whether the address table is full. Once it is, new allocations go
    /// unrecorded, so readers of the log cannot tell a missing entry from an
    /// operation that never happened.
    pub fn isSaturated() bool {
        return count >= max_tracked;
    }

    /// The operations recorded since the last `clearLog`, oldest first.
    ///
    /// Callers that want to attribute operations to one region of execution
    /// clear the log on entry and read it on exit. The log holds at most
    /// `max_ops` entries and silently drops the rest, so `logOverflowed`
    /// reports whether what is here is the whole story.
    pub fn recordedOps() []const OpEntry {
        return op_log[0..op_count];
    }

    pub fn clearLog() void {
        op_count = 0;
        overflowed = false;
    }

    pub fn logOverflowed() bool {
        return overflowed;
    }

    fn logOp(rc_addr: usize, kind: OpKind, amount: isize, shadow_after: isize, site: Site) void {
        if (op_count < max_ops) {
            op_log[op_count] = .{
                .rc_addr = rc_addr,
                .kind = kind,
                .amount = amount,
                .shadow_after = shadow_after,
                .site = site,
            };
            op_count += 1;
        } else {
            overflowed = true;
        }
    }

    /// Find or insert a refcount address, return its index.
    fn findOrInsert(rc_addr: usize) ?usize {
        for (rc_addrs[0..count], 0..) |addr, i| {
            if (addr == rc_addr) return i;
        }
        if (count >= max_tracked) return null;
        rc_addrs[count] = rc_addr;
        shadow_rcs[count] = 0;
        count += 1;
        return count - 1;
    }

    fn find(rc_addr: usize) ?usize {
        for (rc_addrs[0..count], 0..) |addr, i| {
            if (addr == rc_addr) return i;
        }
        return null;
    }

    /// Called from allocateWithRefcount—initial refcount = 1
    pub fn trackAlloc(rc_addr: usize) void {
        if (!active) return;
        if (findOrInsert(rc_addr)) |idx| {
            shadow_rcs[idx] = 1;
            logOp(rc_addr, .alloc, 0, 1, .allocate_with_refcount);
        }
    }

    /// Called from increfRcPtr. Allocations born before tracking started are
    /// not followed: their shadow count would start from an unknown baseline
    /// and go negative on the first decref past it.
    pub fn onIncref(rc_addr: usize, amount: isize) void {
        if (!active) return;
        if (find(rc_addr)) |idx| {
            shadow_rcs[idx] += amount;
            logOp(rc_addr, .incref, amount, shadow_rcs[idx], .incref_rc_ptr);
        }
    }

    /// Called from decref_ptr_to_refcount (inline fn—site identifies the caller)
    pub fn onDecref(rc_addr: usize, site: Site) void {
        if (!active) return;
        if (find(rc_addr)) |idx| {
            shadow_rcs[idx] -= 1;
            logOp(rc_addr, .decref, 0, shadow_rcs[idx], site);
            if (shadow_diagnostics and shadow_rcs[idx] < 0) {
                debugPrint(
                    "DebugRefcountTracker: refcount underflow at rc_addr=0x{x}\n",
                    .{rc_addr},
                );
            }
        }
        // Unknown address = static data or pre-existing, skip
    }

    /// Called from free_ptr_to_refcount
    pub fn onFree(rc_addr: usize) void {
        if (!active) return;
        if (find(rc_addr)) |idx| {
            logOp(rc_addr, .free, 0, shadow_rcs[idx], .free_from_decref);
            shadow_rcs[idx] = -1; // mark as freed
        }
    }

    /// Called from unsafeReallocate when an allocation's address changes.
    pub fn onRealloc(old_rc_addr: usize, new_rc_addr: usize) void {
        if (!active) return;
        if (old_rc_addr == new_rc_addr) return;
        if (find(old_rc_addr)) |idx| {
            logOp(old_rc_addr, .realloc, 0, shadow_rcs[idx], .allocate_with_refcount);
            rc_addrs[idx] = new_rc_addr;
        }
    }

    /// Report leaks: allocations whose shadow refcount > 0 at end.
    /// Prints the full operation history for each leaking address.
    pub fn reportLeaks() usize {
        if (!active) return 0;
        var leak_count: usize = 0;
        for (rc_addrs[0..count], shadow_rcs[0..count]) |addr, rc| {
            if (rc > 0 and addr != 0) {
                debugPrint(
                    "LEAK: rc_addr=0x{x} shadow_rc={d}\n",
                    .{ addr, rc },
                );
                // Print operation history for this address
                for (op_log[0..op_count]) |op| {
                    if (op.rc_addr == addr) {
                        switch (op.kind) {
                            .alloc => debugPrint("  alloc(1)", .{}),
                            .incref => debugPrint("  incref(+{d})={d}", .{ op.amount, op.shadow_after }),
                            .decref => debugPrint("  decref={d}", .{op.shadow_after}),
                            .free => debugPrint("  free", .{}),
                            .realloc => debugPrint("  realloc (moved)", .{}),
                        }
                        debugPrint(" via {s}\n", .{@tagName(op.site)});
                    }
                }
                leak_count += 1;
            }
        }
        return leak_count;
    }

    pub fn printHistory(rc_addr: usize) void {
        if (!active) return;

        debugPrint("DebugRefcountTracker history for rc_addr=0x{x}\n", .{rc_addr});
        for (op_log[0..op_count]) |op| {
            if (op.rc_addr == rc_addr) {
                switch (op.kind) {
                    .alloc => debugPrint("  alloc(1)", .{}),
                    .incref => debugPrint("  incref(+{d})={d}", .{ op.amount, op.shadow_after }),
                    .decref => debugPrint("  decref={d}", .{op.shadow_after}),
                    .free => debugPrint("  free", .{}),
                    .realloc => debugPrint("  realloc (moved)", .{}),
                }
                debugPrint(" via {s}\n", .{@tagName(op.site)});
            }
        }
    }
};

test "increfC, refcounted data" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var mock_rc: isize = 17;
    const ptr_to_refcount: *isize = &mock_rc;
    @import("utils.zig").increfRcPtr(ptr_to_refcount, 2, .atomic, test_env.getOps());
    try std.testing.expectEqual(mock_rc, 19);
}

test "increfC, static data" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    var mock_rc: isize = @import("utils.zig").REFCOUNT_STATIC_DATA;
    const ptr_to_refcount: *isize = &mock_rc;
    @import("utils.zig").increfRcPtr(ptr_to_refcount, 2, .atomic, test_env.getOps());
    try std.testing.expectEqual(mock_rc, @import("utils.zig").REFCOUNT_STATIC_DATA);
}

test "single-thread incref/decref pair on a real allocation frees on zero" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const ops = test_env.getOps();

    const data_ptr = allocateWithRefcount(64, 8, false, ops);
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    const rc_ptr: *isize = @ptrCast(alignedPtrCast([*]isize, data_ptr, @src()) - 1);
    try std.testing.expectEqual(@as(isize, 1), rc_ptr.*);

    increfRcPtr(rc_ptr, 2, .single_thread, ops);
    try std.testing.expectEqual(@as(isize, 3), rc_ptr.*);

    decrefDataPtr(data_ptr, 8, false, .single_thread, ops);
    decrefDataPtr(data_ptr, 8, false, .single_thread, ops);
    try std.testing.expectEqual(@as(isize, 1), rc_ptr.*);
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    decrefDataPtr(data_ptr, 8, false, .single_thread, ops);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "TestEnv basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    // Should start with no allocations
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());

    // Get ops should work - verify we can get ops and it points back to our test env
    const ops = test_env.getOps();
    try std.testing.expectEqual(@as(*anyopaque, @ptrCast(&test_env)), ops.env);
}

test "TestEnv allocation tracking" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const ops = test_env.getOps();

    // Test allocation
    const allocated = ops.roc_alloc(ops, 32, 8);
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());

    // Test deallocation
    ops.roc_dealloc(ops, allocated, 8);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "collectionTooLarge bounds both the bytes and the element count" {
    const max = std.math.maxInt(usize);
    const widths = [_]usize{ 0, 1, 2, 3, 8, 16, 24, 4096, max / 2, max };
    const counts = [_]usize{ 0, 1, 2, 3, 7, 8, 1000, max / 4096, max / 2, max / 2 + 1, max - 1, max };
    for (widths) |width| {
        for (counts) |count| {
            const product = @mulWithOverflow(count, width);
            const expected = count > max_collection_size or product[1] != 0 or product[0] > max_collection_size;
            try std.testing.expectEqual(expected, collectionTooLarge(count, width));
        }
    }
}

test "checkedByteCount returns exact values at the largest collection" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    // An off-by-one in the guard would crash here.
    for ([_]usize{ 0, 1, 2, 3, 8, 4096 }) |width| {
        const largest = maxCollectionLen(width);
        try std.testing.expect(!collectionTooLarge(largest, width));
        try std.testing.expect(collectionTooLarge(largest + 1, width));
        try std.testing.expectEqual(largest * width, checkedByteCount(largest, width, ops));
    }
}

test "geometricGrowth stops at the largest collection" {
    for ([_]usize{ 1, 2, 3, 8, 4096 }) |width| {
        const largest = maxCollectionLen(width);
        try std.testing.expectEqual(largest, geometricGrowth(largest, width));
        try std.testing.expectEqual(largest, geometricGrowth(largest / 2 + 1, width));
    }
    try std.testing.expectEqual(max_collection_size, geometricGrowth(max_collection_size, 0));
}

test "allocateWithRefcount basic functionality" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const ops = test_env.getOps();

    // Allocate memory with refcount
    const ptr = allocateWithRefcount(64, 8, false, ops);
    try std.testing.expect(@intFromPtr(ptr) != 0);

    // Should have tracked the allocation
    try std.testing.expectEqual(@as(usize, 1), test_env.getAllocationCount());
}

test "isUnique with different scenarios" {
    var test_env = TestEnv.init(std.testing.allocator);
    defer test_env.deinit();

    const ops = test_env.getOps();

    // Test with null (should return true)
    try std.testing.expect(@import("utils.zig").isUnique(null, ops));

    // Test with allocated memory
    const ptr = allocateWithRefcount(64, 8, false, ops);
    try std.testing.expect(@import("utils.zig").isUnique(ptr, ops));
}
