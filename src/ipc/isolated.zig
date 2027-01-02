//! Shared-memory protocol between a compiler command and the isolated-effects
//! processes it starts (design.md "Isolated Effects").
//!
//! The parent publishes one program image and a `Control` block followed by
//! `slot_count` slots. Each child process is started for exactly one slot,
//! named by its coordination file. Before starting a child the parent resets
//! the slot and writes the ordinal of the entrypoint to run; the child
//! records what running it observed. The parent reads the slot once the child
//! has exited, so a slot is never read and written at the same time.

const std = @import("std");

/// Magic number identifying an isolated-effects control block ("ROCI" little-endian).
pub const MAGIC: u32 = 0x4943_4F52;

/// Version of the control block and slot layout.
pub const FORMAT_VERSION: u32 = 2;

/// Bytes each slot holds for recorded events.
pub const default_event_capacity: u32 = 256 * 1024;

/// Where a child process finds its slot. The parent writes these in the
/// child's coordination file.
pub const Assignment = struct {
    /// Offset of the `Control` block from the start of the shared mapping.
    control_offset: usize,
    /// The slot this process records into.
    slot: u32,
};

/// Fixed block that precedes the slots.
pub const Control = extern struct {
    magic: u32 = MAGIC,
    format_version: u32 = FORMAT_VERSION,
    slot_count: u32,
    /// Bytes of event storage that follow each `Slot` header.
    event_capacity: u32,
    /// How many `expect` sites the program image has. Each slot counts the
    /// executions of every one.
    expect_site_count: u32 = 0,
    reserved: u32 = 0,
    /// Offset of the program image from the start of the shared mapping.
    image_offset: u64,
    /// End of the program image, as an offset from the start of the mapping.
    image_end: u64,

    /// The sizes of each of this block's slots.
    pub fn layout(self: *const Control) Layout {
        return .{ .event_capacity = self.event_capacity, .expect_site_count = self.expect_site_count };
    }
};

/// How far the child got in running its entrypoint.
pub const State = enum(u32) {
    /// The parent assigned the entrypoint; the child has not reached
    /// `roc_isolated_run`.
    assigned = 0,
    /// The child entered the entrypoint.
    running = 1,
    /// The entrypoint returned and `result` holds its `Bool`.
    returned = 2,
    /// The Roc program crashed; the last `crashed` event holds the message.
    crashed = 3,
    /// The runner could not load or enter the program; the last `crashed`
    /// event says why.
    runner_failed = 4,
};

/// What one recorded event is.
pub const EventKind = enum(u8) {
    dbg = 0,
    expect_failed = 1,
    crashed = 2,
};

/// Source byte range of a `?` expression in the module the expect is in.
pub const ExpectErrRegion = struct {
    start: u32,
    end: u32,
};

/// How often one `expect` site of the program ran in a slot's process, by
/// what its condition was. Each count is two words, because a 32-bit target
/// has no 64-bit atomic to count with.
pub const ExpectCounts = extern struct {
    passed_low: u32 = 0,
    passed_high: u32 = 0,
    failed_low: u32 = 0,
    failed_high: u32 = 0,

    /// How often the site's condition held. For a slot whose child has
    /// exited.
    pub fn passed(self: ExpectCounts) u64 {
        return (@as(u64, self.passed_high) << 32) | self.passed_low;
    }

    /// How often the site's condition was false. For a slot whose child has
    /// exited.
    pub fn failed(self: ExpectCounts) u64 {
        return (@as(u64, self.failed_high) << 32) | self.failed_low;
    }
};

/// Add one to the count whose words are `low` and `high`. Threads that count
/// at once each carry into the high word exactly when their own increment
/// wrapped the low one, so the words agree once every thread has finished.
fn countOne(low: *u32, high: *u32) void {
    if (@atomicRmw(u32, low, .Add, 1, .monotonic) == std.math.maxInt(u32)) {
        _ = @atomicRmw(u32, high, .Add, 1, .monotonic);
    }
}

/// The sizes a control block gives every one of its slots.
pub const Layout = struct {
    event_capacity: u32,
    expect_site_count: u32,

    fn countsOffset(self: Layout) usize {
        return std.mem.alignForward(usize, @sizeOf(Slot) + @as(usize, self.event_capacity), @alignOf(ExpectCounts));
    }
};

/// Header of one slot. `event_capacity` bytes of event records follow it,
/// and then one `ExpectCounts` for each `expect` site of the program.
pub const Slot = extern struct {
    /// The entrypoint ordinal the parent assigned.
    ordinal: u32,
    state: u32,
    /// The entrypoint's `Bool` result, once `state` is `returned`.
    result: u32,
    /// Bytes of event records written so far.
    events_len: u32,
    /// Nonzero when an event did not fit and was dropped.
    events_truncated: u32,
    /// Nonzero once `expect_err_start` and `expect_err_end` are set.
    has_expect_err_region: u32,
    /// Source byte range of the `?` whose `Err` failed the expect.
    expect_err_start: u32,
    expect_err_end: u32,
    /// Nonzero once the Roc code reached code that checking rejected.
    checked_error_reached: u32,

    /// Prepare the slot for a child that runs `ordinal`. An unfinished event
    /// record is recognized by its zero bytes, so the records of the slot's
    /// previous child are cleared.
    pub fn assign(self: *Slot, layout: Layout, ordinal: u32) void {
        const capacity = layout.event_capacity;
        const used = @min(self.events_len, capacity);
        @memset(self.eventBytes(capacity)[0..used], 0);
        @memset(self.expectCounts(layout), .{});
        self.* = .{
            .ordinal = ordinal,
            .state = @backingInt(State.assigned),
            .result = 0,
            .events_len = 0,
            .events_truncated = 0,
            .has_expect_err_region = 0,
            .expect_err_start = 0,
            .expect_err_end = 0,
            .checked_error_reached = 0,
        };
    }

    /// Record that the crash that follows is at code checking rejected.
    pub fn recordCheckedError(self: *Slot) void {
        @atomicStore(u32, &self.checked_error_reached, 1, .release);
    }

    pub fn reachedCheckedError(self: *const Slot) bool {
        return @atomicLoad(u32, &self.checked_error_reached, .acquire) != 0;
    }

    /// Record the source range of the `?` whose `Err` is about to fail the
    /// expect. The crash that follows carries the message.
    pub fn recordExpectErrRegion(self: *Slot, start: u32, end: u32) void {
        self.expect_err_start = start;
        self.expect_err_end = end;
        @atomicStore(u32, &self.has_expect_err_region, 1, .release);
    }

    pub fn expectErrRegion(self: *const Slot) ?ExpectErrRegion {
        if (@atomicLoad(u32, &self.has_expect_err_region, .acquire) == 0) return null;
        return .{ .start = self.expect_err_start, .end = self.expect_err_end };
    }

    pub fn setState(self: *Slot, state: State) void {
        @atomicStore(u32, &self.state, @backingInt(state), .release);
    }

    /// Move a running slot to `state`, its final one. Returns false when
    /// another thread of the child finished it first, and leaves that
    /// thread's state in place.
    pub fn finishRunning(self: *Slot, state: State) bool {
        return @cmpxchgStrong(u32, &self.state, @backingInt(State.running), @backingInt(state), .acq_rel, .acquire) == null;
    }

    pub fn getState(self: *const Slot) ?State {
        return std.enums.fromInt(State, @atomicLoad(u32, &self.state, .acquire));
    }

    /// The slot's count of each `expect` site. A slot whose child is running
    /// is written through `observeExpect` only.
    pub fn expectCounts(self: *Slot, layout: Layout) []ExpectCounts {
        const base: [*]u8 = @ptrCast(self);
        const counts: [*]ExpectCounts = @ptrCast(@alignCast(base + layout.countsOffset()));
        return counts[0..layout.expect_site_count];
    }

    /// Count one execution of the `expect` at `site`. Safe to call from
    /// several threads of the child at once. A site the program image does
    /// not have is not counted.
    pub fn observeExpect(self: *Slot, layout: Layout, site: u32, passed: bool) void {
        if (site >= layout.expect_site_count) return;
        const counts = &self.expectCounts(layout)[site];
        if (passed) countOne(&counts.passed_low, &counts.passed_high) else countOne(&counts.failed_low, &counts.failed_high);
    }

    fn eventBytes(self: *Slot, capacity: u32) []u8 {
        const base: [*]u8 = @ptrCast(self);
        return base[@sizeOf(Slot)..][0..capacity];
    }

    /// Append one event record. Safe to call from several threads of the
    /// child at once. An event that does not fit is dropped and the slot
    /// marked truncated, except that a crash record is cut to the space
    /// that is left. The last `crashReserve` bytes take crash records only,
    /// so no number of other events keeps a crash from being reported.
    pub fn record(self: *Slot, capacity: u32, kind: EventKind, payload: []const u8) void {
        const limit: usize = switch (kind) {
            .crashed => capacity,
            .dbg, .expect_failed => capacity - crashReserve(capacity),
        };
        var start = @atomicLoad(u32, &self.events_len, .acquire);
        var stored: []const u8 = payload;
        while (true) {
            const available = limit -| @as(usize, start);
            stored = payload;
            if (available < event_header_len or stored.len > available - event_header_len) {
                @atomicStore(u32, &self.events_truncated, 1, .release);
                if (kind != .crashed or available < event_header_len) return;
                stored = payload[0 .. available - event_header_len];
            }
            const end: u32 = @intCast(start + event_header_len + stored.len);
            start = @cmpxchgWeak(u32, &self.events_len, start, end, .acq_rel, .acquire) orelse break;
        }
        const bytes = self.eventBytes(capacity)[start..][0 .. event_header_len + stored.len];
        // The kind is written last: a record whose kind byte is still the
        // reserved value was claimed by a thread that never finished it.
        std.mem.writeInt(u32, bytes[1..5], @intCast(stored.len), .little);
        @memcpy(bytes[event_header_len..], stored);
        @atomicStore(u8, &bytes[0], @backingInt(kind) + 1, .release);
    }

    /// Iterate the complete event records of a slot whose child has exited.
    pub fn events(self: *Slot, capacity: u32) EventIterator {
        const len = @min(@atomicLoad(u32, &self.events_len, .acquire), capacity);
        return .{ .bytes = self.eventBytes(capacity)[0..len] };
    }
};

const event_header_len = 5;

/// How much of an event buffer only crash records may use.
fn crashReserve(capacity: u32) u32 {
    return @min(capacity / 4, 16 * 1024);
}

/// One recorded event, borrowing the slot's bytes.
pub const Event = struct {
    kind: EventKind,
    payload: []const u8,
};

/// Reads a slot's event records in the order they were claimed.
pub const EventIterator = struct {
    bytes: []const u8,
    offset: usize = 0,

    pub fn next(self: *EventIterator) ?Event {
        while (self.offset + event_header_len <= self.bytes.len) {
            const record_bytes = self.bytes[self.offset..];
            const payload_len: usize = std.mem.readInt(u32, record_bytes[1..5], .little);
            if (payload_len > record_bytes.len - event_header_len) return null;
            // A zero kind byte marks a record its writer never finished,
            // because the process died first. Its length may not have been
            // written either, so nothing after it can be located.
            if (record_bytes[0] == 0) return null;
            self.offset += event_header_len + payload_len;
            const kind = std.enums.fromInt(EventKind, record_bytes[0] - 1) orelse continue;
            return .{ .kind = kind, .payload = record_bytes[event_header_len..][0..payload_len] };
        }
        return null;
    }
};

/// Bytes one slot occupies, header included.
pub fn slotSize(layout: Layout) usize {
    return std.mem.alignForward(usize, layout.countsOffset() + @as(usize, layout.expect_site_count) * @sizeOf(ExpectCounts), slot_alignment);
}

/// Every slot starts where an `ExpectCounts` may, so the counts that follow
/// its events are aligned however many slots precede it.
const slot_alignment = @max(@alignOf(Slot), @alignOf(ExpectCounts));

/// Bytes the control block and all its slots occupy.
pub fn regionSize(slot_count: u32, layout: Layout) usize {
    return controlSize() + @as(usize, slot_count) * slotSize(layout);
}

fn controlSize() usize {
    return std.mem.alignForward(usize, @sizeOf(Control), slot_alignment);
}

/// The slot at `index` of the control block at `control`.
pub fn slotAt(control: *Control, index: u32) *Slot {
    std.debug.assert(index < control.slot_count);
    const base: [*]u8 = @ptrCast(control);
    return @ptrCast(@alignCast(base + controlSize() + @as(usize, index) * slotSize(control.layout())));
}

/// The control block at `offset` of a mapping, when the mapping holds a
/// complete one there.
pub fn controlAt(mapping: []align(1) u8, offset: usize) ?*Control {
    if (offset > mapping.len or mapping.len - offset < @sizeOf(Control)) return null;
    if (!std.mem.isAligned(@intFromPtr(mapping.ptr) + offset, @alignOf(Control))) return null;
    const control: *Control = @ptrCast(@alignCast(mapping.ptr + offset));
    if (control.magic != MAGIC or control.format_version != FORMAT_VERSION) return null;
    const region = std.math.mul(usize, control.slot_count, slotSize(control.layout())) catch return null;
    if (region > mapping.len - offset - controlSize()) return null;
    if (control.image_offset > control.image_end or control.image_end > mapping.len) return null;
    return control;
}

test "slot records events and reads them back in order" {
    const capacity = 128;
    var storage: [regionSize(2, .{ .event_capacity = capacity, .expect_site_count = 0 })]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 2, .event_capacity = capacity, .image_offset = 0, .image_end = 0 };
    try std.testing.expect(controlAt(&storage, 0) == control);

    const slot = slotAt(control, 1);
    slot.assign(control.layout(), 7);
    try std.testing.expectEqual(State.assigned, slot.getState().?);
    slot.record(capacity, .dbg, "one");
    slot.record(capacity, .expect_failed, "");
    slot.record(capacity, .crashed, "three");

    var iterator = slot.events(capacity);
    const first = iterator.next().?;
    try std.testing.expectEqual(EventKind.dbg, first.kind);
    try std.testing.expectEqualStrings("one", first.payload);
    try std.testing.expectEqual(EventKind.expect_failed, iterator.next().?.kind);
    try std.testing.expectEqualStrings("three", iterator.next().?.payload);
    try std.testing.expect(iterator.next() == null);
    try std.testing.expectEqual(@as(u32, 0), slot.events_truncated);
    // The other slot is untouched.
    try std.testing.expectEqual(@as(u32, 0), slotAt(control, 0).events_len);
}

test "an event that does not fit is dropped and marks the slot truncated" {
    const capacity = 16;
    var storage: [regionSize(1, .{ .event_capacity = capacity, .expect_site_count = 0 })]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 1, .event_capacity = capacity, .image_offset = 0, .image_end = 0 };
    const slot = slotAt(control, 0);
    slot.assign(control.layout(), 0);
    slot.record(capacity, .dbg, "fits");
    slot.record(capacity, .dbg, "this one is too long to fit");
    var iterator = slot.events(capacity);
    try std.testing.expectEqualStrings("fits", iterator.next().?.payload);
    try std.testing.expect(iterator.next() == null);
    try std.testing.expectEqual(@as(u32, 1), slot.events_truncated);
}

test "a crash is recorded after other events have filled their share" {
    const capacity = 64;
    var storage: [regionSize(1, .{ .event_capacity = capacity, .expect_site_count = 0 })]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 1, .event_capacity = capacity, .image_offset = 0, .image_end = 0 };
    const slot = slotAt(control, 0);
    slot.assign(control.layout(), 0);
    var dbg_count: usize = 0;
    while (slot.events_truncated == 0) : (dbg_count += 1) slot.record(capacity, .dbg, "0123456789");
    // A crash message longer than what is left is cut, not dropped.
    slot.record(capacity, .crashed, "a crash message that is longer than the reserve");

    var iterator = slot.events(capacity);
    var seen: usize = 0;
    var crash: ?[]const u8 = null;
    while (iterator.next()) |event| switch (event.kind) {
        .dbg => seen += 1,
        .crashed => crash = event.payload,
        .expect_failed => return error.TestUnexpectedResult,
    };
    try std.testing.expectEqual(dbg_count - 1, seen);
    try std.testing.expect(crash.?.len != 0);
    try std.testing.expect(std.mem.startsWith(u8, "a crash message that is longer than the reserve", crash.?));
}

test "a reused slot shows nothing of its previous child" {
    const capacity = 64;
    var storage: [regionSize(1, .{ .event_capacity = capacity, .expect_site_count = 0 })]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 1, .event_capacity = capacity, .image_offset = 0, .image_end = 0 };
    const slot = slotAt(control, 0);
    slot.assign(control.layout(), 0);
    slot.record(capacity, .dbg, "from the first child");
    slot.recordCheckedError();
    slot.setState(.crashed);

    slot.assign(control.layout(), 1);
    try std.testing.expectEqual(State.assigned, slot.getState().?);
    try std.testing.expect(!slot.reachedCheckedError());
    // A record the second child claimed and never finished reads as
    // unfinished, not as the first child's bytes.
    slot.events_len = 12;
    var iterator = slot.events(capacity);
    try std.testing.expect(iterator.next() == null);
}

test "nothing is read past a record its writer never finished" {
    const capacity = 64;
    var storage: [regionSize(1, .{ .event_capacity = capacity, .expect_site_count = 0 })]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 1, .event_capacity = capacity, .image_offset = 0, .image_end = 0 };
    const slot = slotAt(control, 0);
    slot.assign(control.layout(), 0);
    slot.record(capacity, .dbg, "one");
    const unfinished_start = slot.events_len;
    slot.record(capacity, .dbg, "two");
    slot.record(capacity, .dbg, "three");
    slot.eventBytes(capacity)[unfinished_start] = 0;

    var iterator = slot.events(capacity);
    try std.testing.expectEqualStrings("one", iterator.next().?.payload);
    try std.testing.expect(iterator.next() == null);
}

test "a control block that overruns its mapping is rejected" {
    var storage: [regionSize(1, .{ .event_capacity = 16, .expect_site_count = 0 })]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 2, .event_capacity = 16, .image_offset = 0, .image_end = 0 };
    try std.testing.expect(controlAt(&storage, 0) == null);
    control.slot_count = 1;
    try std.testing.expect(controlAt(&storage, 0) != null);
    try std.testing.expect(controlAt(&storage, storage.len) == null);
}

test "a slot counts its expect sites apart from its neighbors" {
    // An event capacity that leaves the counts needing padding.
    const layout: Layout = .{ .event_capacity = 29, .expect_site_count = 3 };
    var storage: [regionSize(2, layout)]u8 align(@alignOf(Control)) = undefined;
    @memset(&storage, 0);
    const control: *Control = @ptrCast(&storage);
    control.* = .{ .slot_count = 2, .event_capacity = layout.event_capacity, .expect_site_count = layout.expect_site_count, .image_offset = 0, .image_end = 0 };
    try std.testing.expect(controlAt(&storage, 0) == control);

    const first = slotAt(control, 0);
    const second = slotAt(control, 1);
    first.assign(layout, 0);
    second.assign(layout, 1);
    first.record(layout.event_capacity, .dbg, "12345678");
    first.observeExpect(layout, 2, true);
    first.observeExpect(layout, 2, false);
    first.observeExpect(layout, 2, false);
    second.observeExpect(layout, 0, true);
    // A site the image does not have is not counted.
    second.observeExpect(layout, 3, true);

    try std.testing.expectEqual(@as(u64, 1), first.expectCounts(layout)[2].passed());
    try std.testing.expectEqual(@as(u64, 2), first.expectCounts(layout)[2].failed());
    try std.testing.expectEqual(ExpectCounts{}, first.expectCounts(layout)[0]);
    try std.testing.expectEqual(ExpectCounts{ .passed_low = 1 }, second.expectCounts(layout)[0]);
    try std.testing.expectEqual(ExpectCounts{}, second.expectCounts(layout)[2]);
    var events = first.events(layout.event_capacity);
    try std.testing.expectEqualStrings("12345678", events.next().?.payload);

    // A count carries into its high word.
    second.expectCounts(layout)[1].failed_low = std.math.maxInt(u32);
    second.observeExpect(layout, 1, false);
    try std.testing.expectEqual(@as(u64, 1) << 32, second.expectCounts(layout)[1].failed());

    // The next child of a slot starts from zero.
    first.assign(layout, 5);
    try std.testing.expectEqual(ExpectCounts{}, first.expectCounts(layout)[2]);
}
