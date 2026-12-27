//! Runtime ABI for boxed erased callables.
//!
//! A boxed erased callable is one ordinary Roc refcounted allocation. The Roc
//! value is the allocation's data pointer, like `Box(T)`. The allocation payload
//! starts with `Payload`, and the erased callable's hidden capture bytes live
//! inline at a fixed aligned offset after that header.

const std = @import("std");

const utils = @import("utils.zig");
const rc_callback_abi = @import("rc_callback_abi.zig");

pub const RocOps = utils.RocOps;

/// Uniform ABI of a boxed erased callable function pointer.
///
/// `args` points at the generated fixed-arity argument struct for this erased
/// call signature, or is null for arity 0. `ret` points at caller-owned result
/// storage, or is null for zero-sized results. `capture` is always the pointer
/// returned by `capturePtr(payload_data_ptr)`.
///
/// `reuse` is an optional ownership transfer from caller to callee. Null means
/// that no ownership is transferred. Non-null must be the data pointer of the
/// erased-callable allocation that contains `capture`, so
/// `capture == capturePtr(reuse)`; the uniform function pointer does not carry
/// enough layout metadata to safely reuse an unrelated allocation. Non-null
/// transfers exactly one owned reference to that allocation; the caller must
/// not decref or otherwise use that ownership unit after the call. The callee
/// must consume it on every normal return path, either by returning the
/// allocation as the one statically selected erased-callable result slot or by
/// decrefing it exactly once. A callee may return a fresh allocation when the
/// transferred allocation is shared at runtime. `capture` remains borrowed for
/// the duration of the call.
/// `out_desc` receives the exact descriptor of the returned bytes, or null for
/// descriptor-free results. The erased-call runtime passes a tagged address
/// here that names its pending cell (`native_callable.callerCell`): a host
/// passes an aligned pointer, and generated callees write nothing through it.
pub const ErasedCallableFn = *const fn (
    ops: *RocOps,
    ret: ?[*]u8,
    args: ?[*]const u8,
    capture: ?[*]u8,
    reuse: ?[*]u8,
    out_desc: *?*const anyopaque,
) callconv(.c) void;

/// Stored function-pointer field type in `Payload`.
pub const CallableFnPtr = ErasedCallableFn;

/// Final-drop callback for the inline hidden capture.
///
/// The callback receives a pointer to the first capture byte. It must recursively
/// decref/free any refcounted data contained inside the capture. It must not free
/// the erased callable allocation; the erased callable runtime does that after
/// this callback returns.
///
/// The ops argument is whatever the final release passed along. Compiled Roc
/// code carries no RocOps under the symbol ABI and passes null here, so a
/// host-installed callback must reach the host's RocOps through the host's
/// own storage, never through this parameter.
///
/// This is the one generated-callback slot that keeps the ops argument, because
/// glue publishes it to Zig, Rust, and C hosts. A compiler-generated helper
/// installed here is the layout's `host_drop` adapter, which carries this
/// signature and ignores the slot.
pub const OnDropFn = rc_callback_abi.HostDropFn;

/// Fixed header at the beginning of a boxed erased callable payload.
pub const Payload = extern struct {
    callable_fn_ptr: CallableFnPtr,
    on_drop: ?OnDropFn,
    /// The compiler's retain plan for independently copying a step capture,
    /// without retaining the enclosing allocation. A compiler-created step
    /// omits it only when no owned references need retaining. Host-created
    /// callables are not copied as raw step captures.
    on_copy: ?rc_callback_abi.RcIncrefFn = null,
    /// Capture bytes, excluding any private allocation suffix.
    capture_size: usize = 0,
};

/// Shim-only metadata stored at the beginning of a Roc-created erased
/// callable's capture bytes while the dev machine-code shim is running in hot
/// reload mode. The public erased-callable payload ABI remains unchanged:
/// hosts still see `Payload` followed by bytes at `capturePtr`.
pub const HotReloadCaptureHeader = extern struct {
    code_ref: ?*anyopaque,
    original_on_drop: ?OnDropFn,
    original_on_copy: ?rc_callback_abi.RcIncrefFn = null,
};

/// Captures are aligned to this boundary so any legal Roc capture layout can be
/// copied inline without an extra descriptor or runtime offset field.
pub const capture_alignment: u32 = 16;

/// Alignment used for the single Roc allocation that stores `Payload` plus the
/// inline capture bytes.
pub const payload_alignment: u32 = capture_alignment;

/// Fixed byte offset from the start of `Payload` to the first capture byte.
pub const capture_offset: u32 = captureOffset(@sizeOf(usize));

/// Fixed capture offset for a target's pointer width, including cross builds.
pub fn captureOffset(word_size: u32) u32 {
    return std.mem.alignForward(u32, 4 * word_size, capture_alignment);
}

/// Payload allocation size for a target's pointer width.
pub fn payloadSizeFor(word_size: u32, capture_size: usize) usize {
    return captureOffset(word_size) + capture_size;
}

/// Bytes reserved before the ordinary Roc capture in shim-execution erased
/// callables. This is aligned like captures so the adjusted capture pointer
/// keeps the same alignment guarantees as `capturePtr`.
pub const hot_reload_capture_prefix_size: u32 = @intCast(std.mem.alignForward(usize, @sizeOf(HotReloadCaptureHeader), capture_alignment));

comptime {
    std.debug.assert(capture_offset % capture_alignment == 0);
    std.debug.assert(payload_alignment == 16);
    std.debug.assert(hot_reload_capture_prefix_size % capture_alignment == 0);
}

/// The runtime allocation never relies on Roc's list-style element-count header.
/// Nested data in the capture is handled solely by `Payload.on_drop`.
pub const allocation_has_refcounted_children = false;

/// Return the payload byte count required for a capture with the given size.
pub fn payloadSize(capture_size: usize) usize {
    return capture_offset + capture_size;
}

/// Allocate the payload bytes for a boxed erased callable and initialize its
/// header. Capture bytes, when present, must be copied by the caller into
/// `capturePtr(data_ptr)`.
pub fn allocate(
    callable_fn_ptr: CallableFnPtr,
    on_drop: ?OnDropFn,
    capture_size: usize,
    roc_ops: *RocOps,
) [*]u8 {
    const data_ptr = utils.allocateWithRefcount(
        payloadSize(capture_size),
        payload_alignment,
        allocation_has_refcounted_children,
        roc_ops,
    );
    const payload = payloadPtr(data_ptr);
    payload.* = .{
        .callable_fn_ptr = callable_fn_ptr,
        .on_drop = on_drop,
        .capture_size = capture_size,
    };
    return data_ptr;
}

/// Prepare an erased callable allocation for a same-layout repack and write
/// the new callable header/capture into it.
///
/// `reuse` may be reused only when the caller has already established that the
/// old allocation has the same payload size and alignment as the new callable.
/// If `update_mode` is `.InPlace`, the caller has proven uniqueness. Otherwise
/// this helper performs the runtime uniqueness check and allocates a fresh
/// callable when the old value is shared.
pub fn repack(
    reuse: ?[*]u8,
    callable_fn_ptr: CallableFnPtr,
    on_drop: ?OnDropFn,
    capture_src: ?[*]const u8,
    capture_size: usize,
    update_mode: utils.UpdateMode,
    roc_ops: *RocOps,
) [*]u8 {
    const data_ptr = if (reuse) |old_ptr| blk: {
        if (repacksInPlace(old_ptr, capture_size, update_mode)) {
            const old_payload = payloadPtr(old_ptr);
            if (old_payload.on_drop) |old_on_drop| {
                old_on_drop(capturePtr(old_ptr), roc_ops);
            }
            break :blk old_ptr;
        }
        break :blk repackFresh(old_ptr, callable_fn_ptr, on_drop, capture_size, roc_ops);
    } else allocate(callable_fn_ptr, on_drop, capture_size, roc_ops);

    payloadPtr(data_ptr).* = .{
        .callable_fn_ptr = callable_fn_ptr,
        .on_drop = on_drop,
        .capture_size = capture_size,
    };

    if (capture_size > 0) {
        const src = capture_src orelse utils.builtinInvariant(roc_ops, "erased callable repack with a nonzero capture size has no capture source");
        @memcpy(capturePtr(data_ptr)[0..capture_size], src[0..capture_size]);
    }

    return data_ptr;
}

/// Whether `repack` writes a capture of `capture_size` bytes into `old_ptr`
/// itself: a loop step slot holding one reference whose capacity fits it, or
/// a heap callable the caller proved unique or that holds one reference.
inline fn repacksInPlace(old_ptr: [*]u8, capture_size: usize, update_mode: utils.UpdateMode) bool {
    const refcount = utils.loadRefcountForUniqueness(refcountPtr(old_ptr));
    if (utils.rcSlot(refcount)) return refcount == utils.REFCOUNT_SLOT_UNIQUE and capture_size <= slotCapacity(old_ptr);
    return update_mode == .InPlace or utils.rcUnique(refcount);
}

/// The fresh allocation `repack` packs into when `old_ptr` is shared or too
/// small, releasing `old_ptr`'s reference. Kept out of line so the in-place
/// path of every repack stays small enough to inline.
noinline fn repackFresh(old_ptr: [*]u8, callable_fn_ptr: CallableFnPtr, on_drop: ?OnDropFn, capture_size: usize, roc_ops: *RocOps) [*]u8 {
    @branchHint(.cold);
    const fresh = allocate(callable_fn_ptr, on_drop, capture_size, roc_ops);
    decref(old_ptr, roc_ops);
    return fresh;
}

/// Interpret a boxed-erased-callable data pointer as its payload header.
pub fn payloadPtr(data_ptr: [*]u8) *Payload {
    return @ptrCast(@alignCast(data_ptr));
}

/// Return the fixed inline capture pointer for a boxed-erased-callable payload.
pub fn capturePtr(data_ptr: [*]u8) [*]u8 {
    return data_ptr + capture_offset;
}

/// Acquire the capture record for an erased worker, without consuming its
/// reuse argument. Clearing only the capture drop leaves an ordinary owned
/// allocation: either a later repack or its final release consumes it.
pub fn takeCapture(capture: [*]u8, owner: ?[*]u8, retain: rc_callback_abi.RcIncrefFn, hot_reload: bool, _: *RocOps) [*]u8 {
    if (owner) |ptr| {
        if (isUnique(ptr)) {
            if (hot_reload) {
                // The generation reference is independent of Roc's captures.
                const header = hotReloadCaptureHeader(capturePtr(ptr)).?;
                header.original_on_drop = null;
                header.original_on_copy = null;
                if (header.code_ref != null) return capture;
            }
            // No generation to keep. This includes independently copied
            // frozen captures, whose drop uses the complete prefixed layout.
            payloadPtr(ptr).on_drop = null;
            payloadPtr(ptr).on_copy = null;
            return capture;
        }
    }
    retain(capture, 1);
    return capture;
}

/// Interpret a shim-execution erased-callable capture pointer as the hot-reload
/// prefix header. Only call this for payloads whose on_drop was set to the
/// shim hot-reload drop helper.
pub fn hotReloadCaptureHeader(capture_ptr: ?[*]u8) ?*HotReloadCaptureHeader {
    const ptr = capture_ptr orelse return null;
    return @ptrCast(@alignCast(ptr));
}

/// Return the ordinary Roc capture pointer after the shim-only hot-reload
/// prefix.
pub fn hotReloadAdjustedCapturePtr(capture_ptr: ?[*]u8) ?[*]u8 {
    const ptr = capture_ptr orelse return null;
    return ptr + hot_reload_capture_prefix_size;
}

/// Whether `data_ptr` is a callable built in a procedure's frame whose
/// references are not counted, or are all released
/// (`utils.REFCOUNT_FRAME`): its retains, releases and frees do nothing. `atomicity` is that of
/// the count update the caller is about to make: a heap callable's count may
/// be updated by other threads under `.atomic`, so its word is then read
/// atomically.
pub fn isFrame(data_ptr: ?[*]u8, atomicity: utils.RcAtomicity) bool {
    const ptr = data_ptr orelse return false;
    const rc_ptr: *const isize = @ptrCast(@alignCast(ptr - @sizeOf(usize)));
    return utils.loadRefcount(rc_ptr, atomicity) == utils.REFCOUNT_FRAME;
}

/// Mark the frame storage of a callable whose frame has ended. A debug
/// build's retain, release or call of it then fails as a use after free.
pub fn retireFrame(data_ptr: [*]u8) void {
    const rc_ptr: *isize = @ptrCast(@alignCast(data_ptr - @sizeOf(usize)));
    rc_ptr.* = utils.POISON_VALUE;
}

fn refcountPtr(data_ptr: [*]u8) *isize {
    return @ptrCast(@alignCast(data_ptr - @sizeOf(usize)));
}

/// Whether the erased callable `data_ptr` is uniquely owned: a heap
/// callable whose count is one, or a slot holding one reference
/// (`utils.REFCOUNT_SLOT_UNIQUE`). An uncounted frame callable or static
/// callable is never unique. A null pointer transfers nothing and is not unique.
pub fn isUnique(data_ptr: ?[*]u8) bool {
    const ptr = data_ptr orelse return false;
    const refcount = utils.loadRefcountForUniqueness(refcountPtr(ptr));
    return utils.rcUnique(refcount) or refcount == utils.REFCOUNT_SLOT_UNIQUE;
}

/// Whether the erased callable `data_ptr` is a loop step slot still holding
/// a reference (design.md "Loop Step Slots"). A slot never leaves the
/// thread of the loop that owns it, so its word is read without atomicity.
pub fn isSlot(data_ptr: ?[*]u8) bool {
    const ptr = data_ptr orelse return false;
    return utils.rcSlot(refcountPtr(ptr).*);
}

/// The capture bytes a loop step slot holds room for: the first word of its
/// 16-byte prefix, before its refcount word.
pub fn slotCapacity(data_ptr: [*]u8) usize {
    return @as(*const usize, @ptrCast(@alignCast(data_ptr - payload_alignment))).*;
}

/// Make the frame storage at `data_ptr` an empty loop step slot with room
/// for `capacity` capture bytes, hot-reload header included (design.md
/// "Loop Step Slots"). The storage is laid out as a frame callable's: 16
/// bytes ending in the refcount word, then the erased-callable header and
/// the capture. The slot holds one reference, owned by the loop, and nothing
/// to drop.
pub fn initSlot(data_ptr: [*]u8, capacity: usize) void {
    @as(*usize, @ptrCast(@alignCast(data_ptr - payload_alignment))).* = capacity;
    refcountPtr(data_ptr).* = utils.REFCOUNT_SLOT_UNIQUE;
    payloadPtr(data_ptr).* = .{
        .callable_fn_ptr = &emptySlot,
        .on_drop = null,
        .on_copy = null,
        .capture_size = capacity,
    };
}

/// Give the frame storage at `data_ptr` one counted reference to the
/// callable about to be built there (design.md "Frame Callables"). Its
/// capacity is zero, so nothing repacks it: only a callable that holds
/// reference-counted captures is counted, and its captures never fit.
pub fn initCountedFrame(data_ptr: [*]u8) void {
    @as(*usize, @ptrCast(@alignCast(data_ptr - payload_alignment))).* = 0;
    refcountPtr(data_ptr).* = utils.REFCOUNT_SLOT_UNIQUE;
}

/// Mark the callable about to be built in the frame storage at `data_ptr` as
/// uncounted: its retains, releases and frees do nothing.
pub fn initUncountedFrame(data_ptr: [*]u8) void {
    refcountPtr(data_ptr).* = utils.REFCOUNT_FRAME;
}

/// The entry of a slot no packing has filled. The producer of a loop's
/// iterator fills its slot or releases it, so nothing calls this.
fn emptySlot(ops: *RocOps, _: ?[*]u8, _: ?[*]const u8, _: ?[*]u8, _: ?[*]u8, _: *?*const anyopaque) callconv(.c) void {
    utils.builtinInvariant(ops, "a call reached an empty loop step slot");
}

/// A retain of an erased callable whose refcount word is negative: an
/// uncounted frame callable (`REFCOUNT_FRAME`), or a loop step slot or
/// counted frame callable, which counts its references (design.md "Loop Step
/// Slots", "Frame Callables"). A heap callable's word is never negative, so
/// the inlined retain of every heap callable tests only the word's sign. A
/// slot is retained and released a few times per loop or per packing, so
/// this stays out of line. In a debug
/// build a freed callable's word is `POISON_VALUE`, also negative, which the
/// heap path reports.
noinline fn increfFrameOrSlot(ptr: [*]u8, amount: isize, roc_ops: *RocOps) void {
    @branchHint(.cold);
    const rc = refcountPtr(ptr);
    if (rc.* == utils.REFCOUNT_FRAME) return;
    if (!utils.rcSlot(rc.*)) return utils.increfDataPtr(ptr, amount, .atomic, roc_ops);
    rc.* += amount;
    if (std.debug.runtime_safety and !utils.rcSlot(rc.*)) utils.builtinInvariant(roc_ops, "a loop step slot holds too many references");
}

/// A release of an erased callable whose refcount word is negative, as
/// `increfFrameOrSlot` retains one.
noinline fn decrefFrameOrSlot(ptr: [*]u8, atomicity: utils.RcAtomicity, roc_ops: *RocOps) void {
    @branchHint(.cold);
    const rc = refcountPtr(ptr);
    if (rc.* == utils.REFCOUNT_FRAME) return;
    if (!utils.rcSlot(rc.*)) {
        _ = utils.releaseDataPtr(ptr, atomicity, roc_ops);
        return;
    }
    if (rc.* == utils.REFCOUNT_SLOT_UNIQUE) return releaseSlot(ptr, roc_ops);
    rc.* -= 1;
}

/// The last release of a slot: drop its capture and leave the word at
/// `REFCOUNT_FRAME`, which every later retain, release and free ignores. The
/// storage belongs to the loop's frame and is never freed.
fn releaseSlot(ptr: [*]u8, roc_ops: *RocOps) void {
    refcountPtr(ptr).* = utils.REFCOUNT_FRAME;
    if (payloadPtr(ptr).on_drop) |on_drop| on_drop(capturePtr(ptr), roc_ops);
}

/// Increment the outer boxed-erased-callable allocation refcount.
pub fn incref(data_ptr: ?[*]u8, amount: isize, roc_ops: *RocOps) callconv(.c) void {
    increfWithAtomicity(data_ptr, amount, .atomic, roc_ops);
}

/// Increment the outer refcount using the given count-update atomicity.
pub fn increfWithAtomicity(data_ptr: ?[*]u8, amount: isize, atomicity: utils.RcAtomicity, roc_ops: *RocOps) void {
    const ptr = data_ptr orelse return;
    if (utils.loadRefcount(refcountPtr(ptr), atomicity) < 0) return increfFrameOrSlot(ptr, amount, roc_ops);
    utils.increfDataPtr(ptr, amount, atomicity, roc_ops);
}

/// Decrement the outer refcount, running `on_drop` if this was the final ref.
pub fn decref(data_ptr: ?[*]u8, roc_ops: *RocOps) callconv(.c) void {
    decrefWithAtomicity(data_ptr, .atomic, roc_ops);
}

/// Decrement the outer refcount using the given count-update atomicity,
/// running `on_drop` if this was the final ref.
pub fn decrefWithAtomicity(data_ptr: ?[*]u8, atomicity: utils.RcAtomicity, roc_ops: *RocOps) void {
    const ptr = data_ptr orelse return;
    if (utils.loadRefcount(refcountPtr(ptr), atomicity) < 0) return decrefFrameOrSlot(ptr, atomicity, roc_ops);
    if (utils.releaseDataPtr(ptr, atomicity, roc_ops)) freeHeap(ptr, roc_ops);
}

/// Run final-drop logic and free the boxed-erased-callable allocation.
pub fn free(data_ptr: ?[*]u8, roc_ops: *RocOps) callconv(.c) void {
    // A heap callable's caller owns its only reference, so no other thread
    // updates the count.
    if (isFrame(data_ptr, .single_thread)) return;
    if (isSlot(data_ptr)) return releaseSlot(data_ptr.?, roc_ops);
    if (data_ptr) |ptr| freeHeap(ptr, roc_ops);
}

/// Run `on_drop` and free the heap callable `ptr`, whose caller holds its
/// only reference.
fn freeHeap(ptr: [*]u8, roc_ops: *RocOps) void {
    const payload = payloadPtr(ptr);
    if (payload.on_drop) |on_drop| {
        on_drop(capturePtr(ptr), roc_ops);
    }
    utils.freeDataPtrC(ptr, payload_alignment, allocation_has_refcounted_children, roc_ops);
}

test "a frame callable's retains, releases and frees do nothing" {
    var test_env = utils.TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    RepackTestState.reset();
    var storage: [2 * payload_alignment + 16]u8 align(payload_alignment) = undefined;
    const data_ptr: [*]u8 = &storage;
    const callable = data_ptr + payload_alignment;
    @as(*isize, @ptrCast(@alignCast(callable - @sizeOf(usize)))).* = utils.REFCOUNT_FRAME;
    payloadPtr(callable).* = .{ .callable_fn_ptr = &RepackTestState.callable, .on_drop = &RepackTestState.oldDrop, .capture_size = 0 };
    try std.testing.expect(isFrame(callable, .atomic));
    incref(callable, 3, ops);
    increfWithAtomicity(callable, 1, .single_thread, ops);
    decref(callable, ops);
    decrefWithAtomicity(callable, .single_thread, ops);
    free(callable, ops);
    try std.testing.expect(isFrame(callable, .atomic));
    try std.testing.expect(!utils.isUnique(callable, ops));
    try std.testing.expectEqual(@as(usize, 0), RepackTestState.old_drop_count);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

const RepackTestState = struct {
    var old_drop_count: usize = 0;
    var new_drop_count: usize = 0;
    var old_drop_first_byte: u8 = 0;

    fn reset() void {
        old_drop_count = 0;
        new_drop_count = 0;
        old_drop_first_byte = 0;
    }

    fn callable(_: *RocOps, _: ?[*]u8, _: ?[*]const u8, _: ?[*]u8, _: ?[*]u8, _: *?*const anyopaque) callconv(.c) void {}

    fn oldDrop(capture: ?[*]u8, _: *RocOps) callconv(.c) void {
        old_drop_count += 1;
        old_drop_first_byte = if (capture) |ptr| ptr[0] else 0;
    }

    fn newDrop(_: ?[*]u8, _: *RocOps) callconv(.c) void {
        new_drop_count += 1;
    }
};

test "erased callable repack reuses unique allocation and drops old capture" {
    RepackTestState.reset();
    var test_env = utils.TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const old = allocate(&RepackTestState.callable, &RepackTestState.oldDrop, 4, ops);
    capturePtr(old)[0..4].* = .{ 11, 12, 13, 14 };

    var new_capture = [_]u8{ 21, 22, 23, 24 };
    const result = repack(
        old,
        &RepackTestState.callable,
        &RepackTestState.newDrop,
        &new_capture,
        new_capture.len,
        .InPlace,
        ops,
    );

    try std.testing.expectEqual(@intFromPtr(old), @intFromPtr(result));
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.old_drop_count);
    try std.testing.expectEqual(@as(u8, 11), RepackTestState.old_drop_first_byte);
    try std.testing.expectEqualSlices(u8, &new_capture, capturePtr(result)[0..new_capture.len]);

    free(result, ops);
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.new_drop_count);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "erased callable repack copies shared allocation and preserves old capture" {
    RepackTestState.reset();
    var test_env = utils.TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();

    const old = allocate(&RepackTestState.callable, &RepackTestState.oldDrop, 4, ops);
    capturePtr(old)[0..4].* = .{ 31, 32, 33, 34 };
    incref(old, 1, ops);

    var new_capture = [_]u8{ 41, 42, 43, 44 };
    const result = repack(
        old,
        &RepackTestState.callable,
        &RepackTestState.newDrop,
        &new_capture,
        new_capture.len,
        .Immutable,
        ops,
    );

    try std.testing.expect(@intFromPtr(old) != @intFromPtr(result));
    try std.testing.expectEqual(@as(usize, 0), RepackTestState.old_drop_count);
    try std.testing.expectEqual(@as(usize, 2), test_env.getAllocationCount());
    try std.testing.expectEqualSlices(u8, &new_capture, capturePtr(result)[0..new_capture.len]);
    try std.testing.expectEqualSlices(u8, &.{ 31, 32, 33, 34 }, capturePtr(old)[0..4]);

    decref(old, ops);
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.old_drop_count);
    try std.testing.expectEqual(@as(u8, 31), RepackTestState.old_drop_first_byte);

    free(result, ops);
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.new_drop_count);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "a loop step slot is repacked in place while it holds one reference and the capture fits" {
    RepackTestState.reset();
    var test_env = utils.TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    var storage: [payload_alignment + 64]u8 align(payload_alignment) = undefined;
    const slot: [*]u8 = @as([*]u8, &storage) + payload_alignment;
    initSlot(slot, 8);
    try std.testing.expect(isSlot(slot));
    try std.testing.expect(isUnique(slot));
    try std.testing.expect(!isFrame(slot, .atomic));

    var first = [_]u8{ 1, 2, 3, 4 };
    const filled = repack(slot, &RepackTestState.callable, &RepackTestState.oldDrop, &first, first.len, .Immutable, ops);
    try std.testing.expectEqual(@intFromPtr(slot), @intFromPtr(filled));
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());

    // Retaining and releasing a slot counts its references.
    incref(filled, 1, ops);
    try std.testing.expect(!isUnique(filled));
    decref(filled, ops);
    try std.testing.expect(isUnique(filled));

    var second = [_]u8{ 5, 6, 7, 8, 9, 10, 11, 12 };
    const refilled = repack(filled, &RepackTestState.callable, &RepackTestState.newDrop, &second, second.len, .Immutable, ops);
    try std.testing.expectEqual(@intFromPtr(slot), @intFromPtr(refilled));
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.old_drop_count);
    try std.testing.expectEqualSlices(u8, &second, capturePtr(refilled)[0..second.len]);

    // The last release drops the capture and frees nothing; the slot is then
    // inert.
    decref(refilled, ops);
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.new_drop_count);
    try std.testing.expect(isFrame(refilled, .atomic));
    decref(refilled, ops);
    free(refilled, ops);
    try std.testing.expectEqual(@as(usize, 1), RepackTestState.new_drop_count);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "a loop step slot too small or shared for a capture repacks into a fresh allocation" {
    RepackTestState.reset();
    var test_env = utils.TestEnv.init(std.testing.allocator);
    defer test_env.deinit();
    const ops = test_env.getOps();
    var storage: [payload_alignment + 64]u8 align(payload_alignment) = undefined;
    const slot: [*]u8 = @as([*]u8, &storage) + payload_alignment;

    initSlot(slot, 4);
    var wide = [_]u8{ 1, 2, 3, 4, 5, 6, 7, 8 };
    const moved = repack(slot, &RepackTestState.callable, &RepackTestState.newDrop, &wide, wide.len, .Immutable, ops);
    try std.testing.expect(@intFromPtr(slot) != @intFromPtr(moved));
    try std.testing.expect(isFrame(slot, .atomic));
    try std.testing.expectEqualSlices(u8, &wide, capturePtr(moved)[0..wide.len]);
    free(moved, ops);

    initSlot(slot, 8);
    incref(slot, 1, ops);
    var narrow = [_]u8{ 9, 10 };
    const copied = repack(slot, &RepackTestState.callable, &RepackTestState.newDrop, &narrow, narrow.len, .Immutable, ops);
    try std.testing.expect(@intFromPtr(slot) != @intFromPtr(copied));
    try std.testing.expect(isUnique(slot));
    decref(slot, ops);
    try std.testing.expect(isFrame(slot, .atomic));
    free(copied, ops);
    try std.testing.expectEqual(@as(usize, 2), RepackTestState.new_drop_count);
    try std.testing.expectEqual(@as(usize, 0), test_env.getAllocationCount());
}

test "erased capture take distinguishes a transfer from a unique shell" {
    const Counts = struct {
        var copies: usize = 0;
        var generations: usize = 0;

        fn copy(_: ?[*]u8, amount: isize) callconv(.c) void {
            copies += @intCast(amount);
        }

        fn releaseGeneration(capture: ?[*]u8, ops: *RocOps) callconv(.c) void {
            generations += 1;
            if (hotReloadCaptureHeader(capture).?.original_on_drop) |drop| drop(hotReloadAdjustedCapturePtr(capture), ops);
        }
    };
    Counts.copies = 0;
    Counts.generations = 0;
    RepackTestState.reset();
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();
    var storage: [payload_alignment + capture_offset + 1]u8 align(payload_alignment) = undefined;
    const non_heap: [*]u8 = @as([*]u8, &storage) + payload_alignment;
    payloadPtr(non_heap).* = .{ .callable_fn_ptr = &RepackTestState.callable, .on_drop = &RepackTestState.oldDrop };
    const rc: *isize = @ptrCast(@alignCast(non_heap - @sizeOf(isize)));
    for ([_]isize{ utils.REFCOUNT_FRAME, utils.REFCOUNT_STATIC_DATA }) |marker| {
        rc.* = marker;
        _ = takeCapture(capturePtr(non_heap), non_heap, &Counts.copy, false, ops);
        try std.testing.expect(payloadPtr(non_heap).on_drop != null);
    }
    try std.testing.expectEqual(@as(usize, 2), Counts.copies);
    Counts.copies = 0;

    const owner = allocate(&RepackTestState.callable, &Counts.releaseGeneration, hot_reload_capture_prefix_size + 1, ops);
    const prefix = capturePtr(owner);
    hotReloadCaptureHeader(prefix).?.* = .{ .code_ref = @ptrCast(&Counts.generations), .original_on_drop = &RepackTestState.oldDrop };
    const value = hotReloadAdjustedCapturePtr(prefix).?;
    value[0] = 42;

    _ = takeCapture(value, null, &Counts.copy, true, ops);
    incref(owner, 1, ops);
    _ = takeCapture(value, owner, &Counts.copy, true, ops);
    try std.testing.expectEqual(@as(usize, 2), Counts.copies);
    try std.testing.expect(hotReloadCaptureHeader(prefix).?.original_on_drop != null);
    decref(owner, ops);

    const moved = takeCapture(value, owner, &Counts.copy, true, ops);
    try std.testing.expectEqual(@as(u8, 42), moved[0]);
    try std.testing.expectEqual(@as(usize, 2), Counts.copies);
    // A worker that returns no callable releases the shell. Its remaining
    // drop is the generation reference, never the record the worker now owns.
    decref(owner, ops);
    try std.testing.expectEqual(@as(usize, 0), RepackTestState.old_drop_count);
    try std.testing.expectEqual(@as(usize, 1), Counts.generations);
    try std.testing.expectEqual(@as(usize, 0), env.getAllocationCount());
}
