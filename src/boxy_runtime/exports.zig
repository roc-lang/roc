//! The C-ABI entry points compiled code calls (design.md "Object Symbol
//! Names": the `roc_desc_*` symbols).
//!
//! Compiled code carries no `RocOps`, so these reach the host through
//! `in_process_host.ops()`: in a platform build the process-wide table over
//! the host's runtime symbols, in-process the ops the current thread entered.
//! Array operands are a count and a pointer to `extern` items; value operands
//! are the addresses of the values' bytes. `static_lib.zig` exports these
//! under their own names, and the dev backend calls them by address when it
//! runs code in the compiler's own process.

const std = @import("std");
const builtins = @import("builtins");
const desc_mod = @import("desc.zig");
const walk = @import("walk.zig");
const compiled = @import("compiled.zig");

const RocOps = builtins.host_abi.RocOps;
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;
const TypeDesc = desc_mod.TypeDesc;
const AdaptPlan = desc_mod.AdaptPlan;

fn ops() *RocOps {
    return builtins.in_process_host.ops();
}

/// Send what this runtime reports through its own copy of the builtins to
/// `diagnostics`. The machine-code shim calls this in an isolated-effects
/// process, where it records what the Roc code does (design.md "Isolated
/// Effects").
pub fn roc_desc_redirect_diagnostics(diagnostics: *const builtins.in_process_host.SymbolDiagnostics) callconv(.c) void {
    builtins.in_process_host.redirectSymbolDiagnostics(diagnostics.*);
}

fn items(comptime T: type, count: u32, ptr: ?[*]const T) []const T {
    if (count == 0) return &.{};
    return ptr.?[0..count];
}

fn valuePtr(ptr: ?[*]u8) [*]u8 {
    return ptr orelse walk.zeroSizedPtr();
}

/// The end of a run of `count` dynamic locals of type `desc` placed after
/// `offset` bytes of a procedure's frame region: the run starts at `offset`
/// rounded up to the type's alignment, and each local takes the type's size
/// rounded up to its alignment.
pub fn roc_desc_frame_run_size(desc: *const TypeDesc, count: u32, offset: usize) callconv(.c) usize {
    return frameRunStart(offset, desc) + frameStride(desc) * count;
}

/// Place a run of `count` dynamic locals of type `desc` in `region`, where
/// `roc_desc_frame_run_size` measured it, writing each local's address to
/// `slots[i]`, and return the run's end. A procedure places its frame as one
/// run per descriptor, so it makes one call and names one address slot array
/// per run rather than storing one address and one descriptor per local;
/// those stores would each be a stack access of the procedure's entry block,
/// which LLVM's WebAssembly register stackifier handles quadratically.
pub fn roc_desc_frame_place_run(desc: *const TypeDesc, count: u32, region: [*]u8, offset: usize, slots: [*][*]u8) callconv(.c) usize {
    const start = frameRunStart(offset, desc);
    const stride = frameStride(desc);
    for (slots[0..count], 0..) |*slot, i| slot.* = region + start + stride * i;
    return start + stride * count;
}

/// `offset` rounded up to `desc`'s alignment, a power of two.
fn frameRunStart(offset: usize, desc: *const TypeDesc) usize {
    const alignment: usize = desc.alignment;
    return (offset +% alignment -% 1) & (0 -% alignment);
}

/// The bytes between consecutive locals of type `desc` in a run.
fn frameStride(desc: *const TypeDesc) usize {
    return frameRunStart(desc.size, desc);
}

/// The C-ABI form of `compiled.adapt`.
pub fn roc_desc_adapt(plan: *const AdaptPlan, dst: ?[*]u8, src: ?[*]u8) callconv(.c) void {
    compiled.adapt(plan, valuePtr(dst), valuePtr(src), ops());
}

/// The C-ABI form of `walk.copy`.
pub fn roc_desc_copy(desc: *const TypeDesc, dst: ?[*]u8, src: ?[*]u8) callconv(.c) void {
    walk.copy(desc, valuePtr(dst), valuePtr(src));
}

/// The C-ABI form of `walk.incref`.
pub fn roc_desc_incref(desc: *const TypeDesc, ptr: ?[*]u8, count: isize) callconv(.c) void {
    walk.incref(desc, valuePtr(ptr), count, ops());
}

/// The C-ABI form of `walk.decref`.
pub fn roc_desc_decref(desc: *const TypeDesc, ptr: ?[*]u8) callconv(.c) void {
    walk.decref(desc, valuePtr(ptr), ops());
}

/// The C-ABI form of `walk.eq`.
pub fn roc_desc_eq(desc: *const TypeDesc, lhs: ?[*]u8, rhs: ?[*]u8) callconv(.c) bool {
    return walk.eq(desc, valuePtr(lhs), valuePtr(rhs), ops());
}

/// The C-ABI form of `walk.hash`.
pub fn roc_desc_hash(desc: *const TypeDesc, hasher: u64, ptr: ?[*]u8) callconv(.c) u64 {
    return walk.hash(desc, hasher, valuePtr(ptr), ops());
}

/// The C-ABI form of `walk.inspect`.
pub fn roc_desc_inspect(out: *RocStr, desc: *const TypeDesc, names: ?*const desc_mod.Names, ptr: ?[*]u8) callconv(.c) void {
    out.* = walk.inspect(desc, names, valuePtr(ptr), ops());
}

/// Inspect without either fractional formatter.
pub fn roc_desc_inspect_basic(out: *RocStr, desc: *const TypeDesc, names: ?*const desc_mod.Names, ptr: ?[*]u8) callconv(.c) void {
    out.* = walk.inspectWith(desc, names, valuePtr(ptr), ops(), .{});
}

/// Inspect with Dec formatting but without binary float tables.
pub fn roc_desc_inspect_dec(out: *RocStr, desc: *const TypeDesc, names: ?*const desc_mod.Names, ptr: ?[*]u8) callconv(.c) void {
    out.* = walk.inspectWith(desc, names, valuePtr(ptr), ops(), .{ .dec = &builtins.dec.RocDec.format_to_buf });
}

/// Inspect with binary float formatting but without Dec formatting.
pub fn roc_desc_inspect_float(out: *RocStr, desc: *const TypeDesc, names: ?*const desc_mod.Names, ptr: ?[*]u8) callconv(.c) void {
    out.* = walk.inspectWith(desc, names, valuePtr(ptr), ops(), .{ .float = &builtins.str.floatToStrBytes });
}

/// The `Payload.on_drop` of an erased callable whose capture record is
/// dynamic. Compiled code passes no ops in the second slot, so it is ignored.
pub fn roc_desc_capture_drop(capture: ?[*]u8, _: ?*RocOps) callconv(.c) void {
    walk.captureDrop(capture, ops());
}

/// Retain each reference in an independently copied dynamic capture record.
pub fn roc_desc_capture_copy(capture: ?[*]u8, amount: isize) callconv(.c) void {
    walk.captureIncref(capture, amount, ops());
}

/// The C-ABI form of `walk.elemIncref`.
pub fn roc_desc_elem_incref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    walk.elemIncref(context, element);
}

/// The C-ABI form of `walk.elemDecref`.
pub fn roc_desc_elem_decref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
    walk.elemDecref(context, element);
}

/// The C-ABI form of `compiled.fieldAddr`.
pub fn roc_desc_field_addr(desc: *const TypeDesc, base: ?[*]u8, field_index: u32) callconv(.c) [*]u8 {
    return compiled.fieldAddr(desc, valuePtr(base), field_index, ops());
}

/// The C-ABI form of `compiled.fieldReleaseBox`.
pub fn roc_desc_field_release_box(desc: *const TypeDesc, base: ?[*]u8, field_index: u32) callconv(.c) void {
    compiled.fieldReleaseBox(desc, valuePtr(base), field_index, ops());
}

/// The C-ABI form of `compiled.tagPayloadReleaseBox`.
pub fn roc_desc_tag_payload_release_box(desc: *const TypeDesc, base: ?[*]u8) callconv(.c) void {
    compiled.tagPayloadReleaseBox(desc, valuePtr(base), ops());
}

/// The C-ABI form of `compiled.listElemAddr`.
pub fn roc_desc_list_item_addr(elem: *const TypeDesc, list: *const RocList, index: u64) callconv(.c) [*]u8 {
    return compiled.listElemAddr(elem, list, index);
}

/// The C-ABI form of `compiled.boxPayloadAddr`.
pub fn roc_desc_box_payload_addr(desc: *const TypeDesc, box: *const usize) callconv(.c) [*]u8 {
    return compiled.boxPayloadAddr(desc, box);
}

/// The C-ABI form of `compiled.tagDiscriminant`.
pub fn roc_desc_tag_discriminant(desc: *const TypeDesc, base: ?[*]u8) callconv(.c) u32 {
    return compiled.tagDiscriminant(desc, valuePtr(base), ops());
}

/// The C-ABI form of `compiled.tagPayloadAddr`.
pub fn roc_desc_tag_payload_addr(desc: *const TypeDesc, base: ?[*]u8, payload_index: u32) callconv(.c) [*]u8 {
    return compiled.tagPayloadAddr(desc, valuePtr(base), payload_index, ops());
}

/// The C-ABI form of `compiled.buildRecord`.
pub fn roc_desc_build_record(desc: *const TypeDesc, dst: ?[*]u8, count: u32, fields: ?[*]const [*]const u8) callconv(.c) void {
    compiled.buildRecord(desc, valuePtr(dst), items([*]const u8, count, fields), ops());
}

/// The C-ABI form of `compiled.updateRecord`.
pub fn roc_desc_update_record(base_desc: *const TypeDesc, base: ?[*]u8, desc: *const TypeDesc, dst: ?[*]u8, plan: [*]const u32, count: u32, values: ?[*]const [*]const u8) callconv(.c) void {
    compiled.updateRecord(base_desc, valuePtr(base), desc, valuePtr(dst), plan, items([*]const u8, count, values), ops());
}

/// The C-ABI form of `compiled.buildTag`.
pub fn roc_desc_build_tag(desc: *const TypeDesc, discriminant: u32, dst: ?[*]u8, count: u32, payloads: ?[*]const [*]const u8) callconv(.c) void {
    compiled.buildTag(desc, discriminant, valuePtr(dst), items([*]const u8, count, payloads), ops());
}

/// The C-ABI form of `compiled.buildList`.
pub fn roc_desc_build_list(elem: *const TypeDesc, dst: *RocList, count: u32, elems: ?[*]const [*]const u8) callconv(.c) void {
    compiled.buildList(elem, dst, items([*]const u8, count, elems), ops());
}

/// The C-ABI form of `compiled.buildBox`.
pub fn roc_desc_build_box(desc: *const TypeDesc, dst: *usize, payload: ?[*]u8) callconv(.c) void {
    compiled.buildBox(desc, dst, valuePtr(payload), ops());
}

fn listEntry(comptime op: compiled.ListOp, comptime family: compiled.ListFamily) fn (*const compiled.ListOpRequest) callconv(.c) void {
    return struct {
        fn call(request: *const compiled.ListOpRequest) callconv(.c) void {
            compiled.listOp(op, family, request, ops());
        }
    }.call;
}

// As with the other exports, the static object, dev resolver and wasm
// signature table all consume these same declarations.
/// Read the list's capacity.
pub const roc_desc_list_capacity = listEntry(.capacity, .general);
/// Query the available slack of a unique list.
pub const roc_desc_list_slack_unique = listEntry(.slack_unique, .general);
/// Query whether the list has a unique owned allocation.
pub const roc_desc_list_owned_unique = listEntry(.owned_unique, .general);
/// Copy the bytes of an in-bounds item.
pub const roc_desc_list_get_unsafe = listEntry(.get_unsafe, .general);
/// Append into already reserved capacity.
pub const roc_desc_list_append_unsafe = listEntry(.append_unsafe, .general);
/// Concatenate two lists with the same item descriptor.
pub const roc_desc_list_concat = listEntry(.concat, .general);
/// Append a range of the list to itself.
pub const roc_desc_list_append_range_within = listEntry(.append_range_within, .general);
/// Copy a range within the list.
pub const roc_desc_list_copy_range_within = listEntry(.copy_range_within, .general);
/// Append a range of the list to itself into reserved capacity.
pub const roc_desc_list_append_range_within_unsafe = listEntry(.append_range_within_unsafe, .general);
/// Append a range from another list.
pub const roc_desc_list_append_sublist = listEntry(.append_sublist, .general);
/// Insert an item at the beginning.
pub const roc_desc_list_prepend = listEntry(.prepend, .general);
/// Exchange the items at two indices.
pub const roc_desc_list_swap = listEntry(.swap, .general);
/// Check item compatibility and allocation reuse for a map.
pub const roc_desc_list_map_can_reuse = listEntry(.map_can_reuse, .general);
/// Compare the item width with a byte limit.
pub const roc_desc_list_item_size_at_most = listEntry(.item_size_at_most, .general);
/// Reinterpret a reused map allocation as its output list.
pub const roc_desc_list_map_cast_unsafe = listEntry(.map_cast_unsafe, .general);
/// Extract an input item during an in-place map.
pub const roc_desc_list_map_extract_unsafe = listEntry(.map_extract_unsafe, .general);
/// Write an output item during an in-place map.
pub const roc_desc_list_map_write_unsafe = listEntry(.map_write_unsafe, .general);
/// Set the length after initializing the items.
pub const roc_desc_list_set_len_unsafe = listEntry(.set_len_unsafe, .general);
/// Take a sublist of a consumed list.
pub const roc_desc_list_sublist = listEntry(.sublist, .general);
/// Take a sublist of a borrowed list.
pub const roc_desc_list_sublist_borrowed = listEntry(.sublist_borrowed, .general);
/// Remove the item at an index.
pub const roc_desc_list_drop_at = listEntry(.drop_at, .general);
/// Replace an in-bounds item and return the displaced value.
pub const roc_desc_list_replace_unsafe = listEntry(.replace_unsafe, .general);
/// Replace an item and release the displaced value.
pub const roc_desc_list_set = listEntry(.set, .general);
/// Replace an in-bounds item in a unique list.
pub const roc_desc_list_set_in_place_unsafe = listEntry(.set_in_place_unsafe, .general);
/// Allocate capacity for items with this descriptor.
pub const roc_desc_list_with_capacity = listEntry(.with_capacity, .general);
/// Reserve the requested spare capacity.
pub const roc_desc_list_reserve = listEntry(.reserve, .general);
/// Reserve spare capacity with amortized growth.
pub const roc_desc_list_reserve_for_append = listEntry(.reserve_for_append, .general);
/// Remove all items.
pub const roc_desc_list_clear = listEntry(.clear, .general);
/// Release unused capacity.
pub const roc_desc_list_release_excess_capacity = listEntry(.release_excess_capacity, .general);
/// Reverse the item order.
pub const roc_desc_list_reverse = listEntry(.reverse, .general);

/// Plain-item `roc_desc_list_concat`.
pub const roc_desc_list_plain_concat = listEntry(.concat, .plain);
/// Plain-item `roc_desc_list_append_range_within`.
pub const roc_desc_list_plain_append_range_within = listEntry(.append_range_within, .plain);
/// Plain-item `roc_desc_list_copy_range_within`.
pub const roc_desc_list_plain_copy_range_within = listEntry(.copy_range_within, .plain);
/// Plain-item `roc_desc_list_append_range_within_unsafe`.
pub const roc_desc_list_plain_append_range_within_unsafe = listEntry(.append_range_within_unsafe, .plain);
/// Plain-item `roc_desc_list_append_sublist`.
pub const roc_desc_list_plain_append_sublist = listEntry(.append_sublist, .plain);
/// Plain-item `roc_desc_list_prepend`.
pub const roc_desc_list_plain_prepend = listEntry(.prepend, .plain);
/// Plain-item `roc_desc_list_swap`.
pub const roc_desc_list_plain_swap = listEntry(.swap, .plain);
/// Plain-item `roc_desc_list_sublist`.
pub const roc_desc_list_plain_sublist = listEntry(.sublist, .plain);
/// Plain-item `roc_desc_list_drop_at`.
pub const roc_desc_list_plain_drop_at = listEntry(.drop_at, .plain);
/// Plain-item `roc_desc_list_replace_unsafe`.
pub const roc_desc_list_plain_replace_unsafe = listEntry(.replace_unsafe, .plain);
/// Plain-item `roc_desc_list_set`.
pub const roc_desc_list_plain_set = listEntry(.set, .plain);
/// Plain-item `roc_desc_list_set_in_place_unsafe`.
pub const roc_desc_list_plain_set_in_place_unsafe = listEntry(.set_in_place_unsafe, .plain);
/// Plain-item `roc_desc_list_reserve`.
pub const roc_desc_list_plain_reserve = listEntry(.reserve, .plain);
/// Plain-item `roc_desc_list_reserve_for_append`.
pub const roc_desc_list_plain_reserve_for_append = listEntry(.reserve_for_append, .plain);
/// Plain-item `roc_desc_list_clear`.
pub const roc_desc_list_plain_clear = listEntry(.clear, .plain);
/// Plain-item `roc_desc_list_release_excess_capacity`.
pub const roc_desc_list_plain_release_excess_capacity = listEntry(.release_excess_capacity, .plain);
/// Plain-item `roc_desc_list_reverse`.
pub const roc_desc_list_plain_reverse = listEntry(.reverse, .plain);

const ListEntry = struct { symbol: []const u8, function: *const @TypeOf(roc_desc_list_capacity) };

/// Native execution calls the function directly. Object emission names
/// that same function in a relocation.
pub fn listEntries(comptime family: anytype) std.enums.EnumArray(compiled.ListOp, ListEntry) {
    var entries = std.enums.EnumArray(compiled.ListOp, ListEntry).initUndefined();
    for (std.enums.values(compiled.ListOp)) |op| {
        const symbol = op.symbol(family);
        entries.set(op, .{ .symbol = symbol, .function = &@field(@This(), symbol) });
    }
    return entries;
}

test "issue 14481: each descriptor list symbol enters exactly its compiled operation" {
    try std.testing.expect(!@hasDecl(@This(), "roc_desc_list_op"));
    inline for (comptime std.enums.values(compiled.ListOp)) |op| {
        inline for (comptime std.enums.values(compiled.ListFamily)) |family| {
            const entry = @field(@This(), op.symbol(family));
            const expected = listEntry(op, if (op.usesCallbacks()) family else .general);
            try std.testing.expect(&entry == &expected);
        }
    }
}

/// Storage for the dynamic arguments a frame-replacing call moves out of the
/// frame it replaces. The callee releases it with `roc_desc_carry_free`.
pub fn roc_desc_carry_alloc(size: usize) callconv(.c) [*]u8 {
    return @ptrCast(ops().allocRaw(@max(size, 1), carry_alignment));
}

/// Release storage `roc_desc_carry_alloc` returned; null is a no-op.
pub fn roc_desc_carry_free(carry: ?[*]u8) callconv(.c) void {
    ops().dealloc(@ptrCast(carry orelse return), carry_alignment);
}

const carry_alignment = 16;

/// A function value of the erased-record entry `callable_fn` whose capture
/// is the dynamic record at `record`, whose first word is the record's own
/// descriptor and whose second word this writes as the allocation's capture
/// capacity (design.md "Function Values"); the callable takes over the
/// record's references. With a hot-reload drop, the capture is preceded by
/// the hot-reload header holding `code_ref`, and that drop runs the record's
/// release after it.
pub fn roc_desc_closure(
    callable_fn: builtins.erased_callable.CallableFnPtr,
    record: [*]const u8,
    hot_reload_code_ref: ?*anyopaque,
    hot_reload_drop: ?builtins.erased_callable.OnDropFn,
    hot_reload_copy: ?builtins.rc_callback_abi.RcIncrefFn,
) callconv(.c) [*]u8 {
    const erased = builtins.erased_callable;
    const record_desc = captureRecordDesc(record);
    const prefix = hotReloadPrefix(hot_reload_drop);
    const data = erased.allocate(callable_fn, hot_reload_drop orelse &roc_desc_capture_drop, prefix + record_desc.size, ops());
    writeClosure(data, callable_fn, record, record_desc, record_desc.size, hot_reload_code_ref, hot_reload_drop, hot_reload_copy);
    return data;
}

/// `roc_desc_closure` repacking the consumed erased callable `reuse` in
/// place when it is unique (or `unique` says the compiler proved it) and
/// the record fits its capture capacity: its old capture is released by its
/// drop callback first, then the header and capture are overwritten. A
/// shared or too small allocation is released and the callable is fresh. A
/// null `reuse` transfers nothing.
pub fn roc_desc_closure_reuse(
    callable_fn: builtins.erased_callable.CallableFnPtr,
    record: [*]const u8,
    reuse: ?[*]u8,
    unique: u8,
    hot_reload_code_ref: ?*anyopaque,
    hot_reload_drop: ?builtins.erased_callable.OnDropFn,
    hot_reload_copy: ?builtins.rc_callback_abi.RcIncrefFn,
) callconv(.c) [*]u8 {
    const erased = builtins.erased_callable;
    const old = reuse orelse return roc_desc_closure(callable_fn, record, hot_reload_code_ref, hot_reload_drop, hot_reload_copy);
    const record_desc = captureRecordDesc(record);
    const prefix = hotReloadPrefix(hot_reload_drop);
    // A loop step slot's room is its own capacity word (design.md "Loop Step
    // Slots"), whatever it holds; a heap callable's is its record's.
    const capacity = if (erased.isSlot(old))
        erased.slotCapacity(old) -| prefix
    else
        readWord(erased.capturePtr(old) + prefix + @sizeOf(usize));
    if (record_desc.size <= capacity and (unique != 0 or erased.isUnique(old))) {
        const payload = erased.payloadPtr(old);
        if (payload.on_drop) |old_drop| old_drop(erased.capturePtr(old), ops());
        writeClosure(old, callable_fn, record, record_desc, capacity, hot_reload_code_ref, hot_reload_drop, hot_reload_copy);
        return old;
    }
    const fresh = roc_desc_closure(callable_fn, record, hot_reload_code_ref, hot_reload_drop, hot_reload_copy);
    erased.decref(old, ops());
    return fresh;
}

/// `roc_desc_closure` built in the frame storage whose data pointer is
/// `data` instead of an allocation (design.md "Frame Callables"): the
/// refcount word before `data` becomes `utils.REFCOUNT_FRAME`, so retains
/// and releases of the callable do nothing, and the record's references
/// stay with the record, which the procedure releases where the callable
/// dies. With a hot-reload drop, the capture is preceded by the hot-reload
/// header, with no code reference: the callable never outlives the frame
/// that built it, whose code image the hot-reload entry holds.
pub fn roc_desc_closure_frame(
    callable_fn: builtins.erased_callable.CallableFnPtr,
    record: [*]const u8,
    data: [*]u8,
    hot_reload_drop: ?builtins.erased_callable.OnDropFn,
    hot_reload_copy: ?builtins.rc_callback_abi.RcIncrefFn,
) callconv(.c) [*]u8 {
    const record_desc = captureRecordDesc(record);
    @as(*isize, @ptrCast(@alignCast(data - @sizeOf(usize)))).* = builtins.utils.REFCOUNT_FRAME;
    writeClosure(data, callable_fn, record, record_desc, record_desc.size, null, hot_reload_drop, hot_reload_copy);
    return data;
}

/// The closure of a site whose capture record's type this procedure knows
/// only by its descriptor, and which a callee may take over through the
/// erased call's reuse channel (design.md "Frame Callables"): built in the
/// frame storage at `data` as `roc_desc_closure_frame` builds it when the
/// record holds no reference-counted data, since a callee then gains nothing
/// from unshared captures; otherwise a fresh allocation, as
/// `roc_desc_closure` builds it, whose captures a callee can update in
/// place. `hot_reload_code_ref` is a retained code reference for the
/// allocation; a frame callable carries none, so it is released through
/// `hot_reload_release`.
pub fn roc_desc_closure_frame_or_heap(
    callable_fn: builtins.erased_callable.CallableFnPtr,
    record: [*]const u8,
    data: [*]u8,
    hot_reload_code_ref: ?*anyopaque,
    hot_reload_drop: ?builtins.erased_callable.OnDropFn,
    hot_reload_copy: ?builtins.rc_callback_abi.RcIncrefFn,
    hot_reload_release: ?*const fn (?*anyopaque) callconv(.c) void,
) callconv(.c) [*]u8 {
    if (captureRecordDesc(record).flags.contains_refcounted) {
        return roc_desc_closure(callable_fn, record, hot_reload_code_ref, hot_reload_drop, hot_reload_copy);
    }
    if (hot_reload_release) |release| release(hot_reload_code_ref);
    return roc_desc_closure_frame(callable_fn, record, data, hot_reload_drop, hot_reload_copy);
}

/// Copy an erased worker's dynamic capture record at `capture` into `dst`,
/// sized by the descriptor in its first word. With `take`, the copy also
/// acquires the record's references, as `erased_capture_take` acquires a
/// closed record's (`erased_callable.takeCapture`): when `owner`, the
/// allocation the record lives in, is unique, its capture drop is cleared
/// so its release or repack leaves the captures to the worker; otherwise
/// the record is retained through its descriptor. Without `take` the copy
/// borrows the record from `owner`.
pub fn roc_desc_capture_load(dst: [*]u8, capture: [*]u8, owner: ?[*]u8, take: u8, hot_reload: u8) callconv(.c) void {
    if (take != 0) _ = builtins.erased_callable.takeCapture(capture, owner, &roc_desc_capture_copy, hot_reload != 0, ops());
    const size = captureRecordDesc(capture).size;
    @memcpy(dst[0..size], capture[0..size]);
}

fn captureRecordDesc(record: [*]const u8) *const TypeDesc {
    return @ptrFromInt(readWord(record));
}

fn readWord(ptr: [*]const u8) usize {
    return @as(*align(1) const usize, @ptrCast(ptr)).*;
}

fn hotReloadPrefix(hot_reload_drop: ?builtins.erased_callable.OnDropFn) usize {
    return if (hot_reload_drop != null) builtins.erased_callable.hot_reload_capture_prefix_size else 0;
}

/// Write the header and capture of the closure `data` (an allocation of at
/// least `capacity` capture bytes after any hot-reload header): the record,
/// with the capacity in its second word.
fn writeClosure(
    data: [*]u8,
    callable_fn: builtins.erased_callable.CallableFnPtr,
    record: [*]const u8,
    record_desc: *const TypeDesc,
    capacity: usize,
    hot_reload_code_ref: ?*anyopaque,
    hot_reload_drop: ?builtins.erased_callable.OnDropFn,
    hot_reload_copy: ?builtins.rc_callback_abi.RcIncrefFn,
) void {
    const erased = builtins.erased_callable;
    erased.payloadPtr(data).* = .{
        .callable_fn_ptr = callable_fn,
        .on_drop = hot_reload_drop orelse &roc_desc_capture_drop,
        .on_copy = hot_reload_copy orelse &roc_desc_capture_copy,
        .capture_size = hotReloadPrefix(hot_reload_drop) + capacity,
    };
    const capture = erased.capturePtr(data);
    if (hot_reload_drop != null) {
        @as(*erased.HotReloadCaptureHeader, @ptrCast(@alignCast(capture))).* = .{
            .code_ref = hot_reload_code_ref,
            .original_on_drop = &roc_desc_capture_drop,
            .original_on_copy = &roc_desc_capture_copy,
        };
    }
    const prefix = hotReloadPrefix(hot_reload_drop);
    @memcpy((capture + prefix)[0..record_desc.size], record[0..record_desc.size]);
    @as(*align(1) usize, @ptrCast(capture + prefix + @sizeOf(usize))).* = capacity;
}
