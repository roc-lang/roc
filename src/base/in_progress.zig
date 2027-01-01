//! What every thread of the compiler is executing right now, and since when,
//! readable from any other thread (design.md "In-Progress Work").
//!
//! A unit of work (a module's parse, canonicalization or type check, a
//! post-check stage, one compile-time root's evaluation, one test's run)
//! calls `begin` when it starts and `Guard.end` when it ends. Each thread that
//! has work in progress owns one `Slot`, holding a small stack of frames: what
//! the work is, the file and source location it is at, a copy of its source
//! text where that helps find it, and when it started.
//!
//! The point is a report another thread prints when Roc is interrupted
//! (`src/cli/child_signals.zig`): a hung compile-time root or test is a thread
//! that never returns, so the report must be able to read the slot of a
//! thread that is stuck, or that finishes and frees what it was working on
//! while the report reads. A slot therefore holds inline copies of every
//! string and no pointers, and a sequence counter tells a reader whether the
//! copy it took was written over while it read.
//!
//! Timestamps come from the monotonic clock and stay in this process's
//! memory. Nothing here is written to a cache, an artifact or a test outcome
//! file, so builds stay reproducible.

const std = @import("std");
const builtin = @import("builtin");
const ice_context = @import("ice_context.zig");
const invariant = @import("invariant.zig").invariant;
const death_test = @import("death_test.zig");

const Allocator = std.mem.Allocator;

/// Whether this build records work. A target with no threads has no other
/// thread to report from, and a freestanding one no clock or signals.
pub const enabled = !builtin.single_threaded and builtin.os.tag != .freestanding and builtin.os.tag != .wasi;

/// What a frame's work is. The report phrases each kind its own way.
pub const Kind = enum(u8) {
    parse,
    canonicalize,
    type_check,
    /// A post-check stage; `Activity.name` is the stage.
    post_check,
    /// Restoring or building one module's unit (design.md "Per-Module
    /// Output"); `Activity.name` is the module.
    module_unit,
    /// A checked compile-time root; `Activity.name` is the value's name, when
    /// it has one.
    compile_time_root,
    /// A literal conversion root (design.md "Literal Arguments").
    literal_root,
    /// A top-level `expect`; `Activity.source` is its source text.
    test_root,
    /// A top-level `expect!`, run in a test process.
    effectful_test_root,
};

/// One unit of work, as its code describes it to `begin`. The strings are
/// copied into the thread's slot, so they need live only as long as the call.
pub const Activity = struct {
    kind: Kind,
    name: []const u8 = "",
    /// The source file the work is on, if any.
    path: []const u8 = "",
    /// 1-based position in `path`; 0 when the work has no source location.
    line: u32 = 0,
    column: u32 = 0,
    /// The source text to quote, if any.
    source: []const u8 = "",
};

/// How many frames a slot holds; nesting deeper is a compiler invariant
/// violation, since the frame a deeper `begin` would drop is the innermost
/// one, the one the report exists to name.
///
/// No recorded unit of work begins another inside itself except by waiting
/// in a post-check session and running one of that session's tasks, and a
/// thread nests at most four sessions (`max_lane_depth` in
/// `src/compile/coordinator.zig`, itself an invariant). One task records at
/// most two frames (a module unit and the stage it is in), so a thread holds
/// at most a coordinator task's frame plus two a session: nine. Recording
/// stores only the bytes present, so the unused depth costs nothing but
/// untouched memory.
pub const max_depth = 12;

/// How many bytes of `Activity.name` a frame keeps.
pub const name_capacity = 96;
/// How many bytes of `Activity.path` a frame keeps.
pub const path_capacity = 512;
/// How many bytes of `Activity.source` a frame keeps.
pub const source_capacity = 1024;

/// One recorded unit of work: plain bytes, so a reader can copy it word by
/// word.
pub const Frame = extern struct {
    started_ns: u64,
    kind: u8,
    name_len: u8,
    path_len: u16,
    source_len: u16,
    /// Bit 0: the name was cut to fit, bit 1: the path, bit 2: the source.
    truncated: u8,
    _reserved: u8 = 0,
    line: u32,
    column: u32,
    name_bytes: [name_capacity]u8,
    path_bytes: [path_capacity]u8,
    source_bytes: [source_capacity]u8,

    pub fn getKind(self: *const Frame) Kind {
        return @fromBackingInt(@intCast(self.kind));
    }

    pub fn name(self: *const Frame) []const u8 {
        return self.name_bytes[0..self.name_len];
    }

    pub fn path(self: *const Frame) []const u8 {
        return self.path_bytes[0..self.path_len];
    }

    pub fn source(self: *const Frame) []const u8 {
        return self.source_bytes[0..self.source_len];
    }

    pub fn nameTruncated(self: *const Frame) bool {
        return self.truncated & 1 != 0;
    }

    pub fn sourceTruncated(self: *const Frame) bool {
        return self.truncated & 4 != 0;
    }

    /// The frame `begin` records for `activity`. Only the bytes its lengths
    /// cover are defined.
    fn init(activity: Activity, started_ns: u64) Frame {
        var frame: Frame = undefined;
        const header = Header.init(activity, started_ns);
        @memcpy(std.mem.asBytes(&frame)[0..header_bytes], std.mem.asBytes(&header.words));
        @memcpy(frame.name_bytes[0..frame.name_len], activity.name[0..frame.name_len]);
        @memcpy(frame.path_bytes[0..frame.path_len], activity.path[0..frame.path_len]);
        @memcpy(frame.source_bytes[0..frame.source_len], activity.source[0..frame.source_len]);
        return frame;
    }
};

/// The fixed fields a frame starts with, as the words `begin` stores.
const header_bytes = @offsetOf(Frame, "name_bytes");
const header_words = header_bytes / @sizeOf(u64);

const Header = struct {
    words: [header_words]u64,
    name_len: usize,
    path_len: usize,
    source_len: usize,

    fn init(activity: Activity, started_ns: u64) Header {
        const name_len = fit(activity.name, name_capacity);
        const path_len = fit(activity.path, path_capacity);
        const source_len = fit(activity.source, source_capacity);
        var frame: Frame = undefined;
        frame.started_ns = started_ns;
        frame.kind = @backingInt(activity.kind);
        frame.name_len = @intCast(name_len);
        frame.path_len = @intCast(path_len);
        frame.source_len = @intCast(source_len);
        frame.truncated = @as(u8, @intFromBool(name_len < activity.name.len)) |
            @as(u8, @intFromBool(path_len < activity.path.len)) << 1 |
            @as(u8, @intFromBool(source_len < activity.source.len)) << 2;
        frame._reserved = 0;
        frame.line = activity.line;
        frame.column = activity.column;
        var header: Header = .{ .words = undefined, .name_len = name_len, .path_len = path_len, .source_len = source_len };
        @memcpy(std.mem.asBytes(&header.words), std.mem.asBytes(&frame)[0..header_bytes]);
        return header;
    }
};

/// Where each string of a frame starts, in words.
const name_word = @offsetOf(Frame, "name_bytes") / @sizeOf(u64);
const path_word = @offsetOf(Frame, "path_bytes") / @sizeOf(u64);
const source_word = @offsetOf(Frame, "source_bytes") / @sizeOf(u64);

comptime {
    for (.{ "name_bytes", "path_bytes", "source_bytes" }) |field| std.debug.assert(@offsetOf(Frame, field) % @sizeOf(u64) == 0);
    std.debug.assert(name_capacity % @sizeOf(u64) == 0 and path_capacity % @sizeOf(u64) == 0 and source_capacity % @sizeOf(u64) == 0);
}

fn wordsFor(len: usize) usize {
    return std.math.divCeil(usize, len, @sizeOf(u64)) catch unreachable; // the divisor is not zero
}

/// Store `text` into `target`, one release store a word, with the last word
/// padded with zeros.
fn storeText(target: []u64, text: []const u8) void {
    const whole = text.len / @sizeOf(u64);
    for (target[0..whole], 0..) |*word, i| {
        @atomicStore(u64, word, std.mem.readInt(u64, text[i * @sizeOf(u64) ..][0..@sizeOf(u64)], builtin.cpu.arch.endian()), .release);
    }
    const rest = text[whole * @sizeOf(u64) ..];
    if (rest.len == 0) return;
    var last: [@sizeOf(u64)]u8 = @splat(0);
    @memcpy(last[0..rest.len], rest);
    @atomicStore(u64, &target[whole], std.mem.readInt(u64, &last, builtin.cpu.arch.endian()), .release);
}

/// Copy the first `len` bytes' words of `source` into `target`.
fn loadText(target: []u8, source: []const u64, len: usize) void {
    const words: []align(@alignOf(u64)) u8 = @alignCast(target);
    const target_words = std.mem.bytesAsSlice(u64, words);
    for (target_words[0..wordsFor(len)], source[0..wordsFor(len)]) |*word, *from| word.* = @atomicLoad(u64, from, .acquire);
}

/// The longest prefix of `text` that fits in `capacity` bytes without
/// splitting a UTF-8 sequence.
fn fit(text: []const u8, capacity: usize) usize {
    if (text.len <= capacity) return text.len;
    var end = capacity;
    while (end > 0 and text[end] & 0xC0 == 0x80) end -= 1;
    return end;
}

const frame_words = @sizeOf(Frame) / @sizeOf(u64);
comptime {
    std.debug.assert(@sizeOf(Frame) % @sizeOf(u64) == 0);
    std.debug.assert(@alignOf(Frame) == @alignOf(u64));
}

/// The record of one thread's work in progress. Only the thread that claimed
/// it writes to it. `seq` is odd while that thread writes; a reader that sees
/// the same even value before and after copying has a consistent copy.
const Slot = struct {
    claimed: std.atomic.Value(bool) = .init(false),
    seq: std.atomic.Value(u32) = .init(0),
    depth: u32 = 0,
    frames: [max_depth][frame_words]u64 = undefined,
};

const slots_per_chunk = 16;

/// Slots are never freed, so a reader can walk them at any time. A process
/// with more threads at work than one chunk holds adds chunks.
const Chunk = struct {
    slots: [slots_per_chunk]Slot = @splat(.{}),
    next: std.atomic.Value(?*Chunk) = .init(null),
};

var first_chunk: Chunk = .{};

threadlocal var current: ?*Slot = null;
/// Frames begun on this thread and not ended, recorded or not.
threadlocal var depth: usize = 0;

/// Ends the unit of work `begin` started. `end` must run exactly once, in the
/// reverse order of `begin`; callers write `defer guard.end();`.
pub const Guard = struct {
    index: usize,

    pub fn end(self: Guard) void {
        if (comptime !enabled) return;
        std.debug.assert(depth == self.index + 1);
        depth = self.index;
        const slot = current orelse return;
        const seq = slot.seq.load(.monotonic);
        slot.seq.store(seq +% 1, .monotonic);
        @atomicStore(u32, &slot.depth, @intCast(self.index), .release);
        slot.seq.store(seq +% 2, .release);
        if (self.index == 0) {
            current = null;
            slot.claimed.store(false, .release);
        }
    }
};

/// Record that the calling thread has started `activity`, until the returned
/// guard's `end`.
pub fn begin(activity: Activity) Guard {
    if (comptime !enabled) return .{ .index = 0 };
    const index = depth;
    depth = index + 1;
    if (index == 0) current = claim();
    if (index >= max_depth) invariant("work in progress nested deeper than in_progress.max_depth", .{});
    const slot = current orelse return .{ .index = index };

    // Only the header and the bytes of the strings present are stored, so
    // the cost follows what is recorded.
    const header = Header.init(activity, nowNs());
    const target = &slot.frames[index];
    const seq = slot.seq.load(.monotonic);
    slot.seq.store(seq +% 1, .monotonic);
    // Each store is a release, so a reader that copies one of these words
    // also sees the odd `seq` stored before it.
    for (header.words, target[0..header_words]) |word, *word_target| @atomicStore(u64, word_target, word, .release);
    storeText(target[name_word..path_word], activity.name[0..header.name_len]);
    storeText(target[path_word..source_word], activity.path[0..header.path_len]);
    storeText(target[source_word..], activity.source[0..header.source_len]);
    @atomicStore(u32, &slot.depth, @intCast(index + 1), .release);
    slot.seq.store(seq +% 2, .release);
    return .{ .index = index };
}

/// Nanoseconds on the monotonic clock `begin` stamps frames with.
pub fn nowNs() u64 {
    if (comptime !enabled) return 0;
    const now = std.Io.Clock.awake.now(std.Options.debug_io).nanoseconds;
    return if (now > 0) @intCast(now) else 0;
}

/// A free slot for the calling thread, or null when there is none and no
/// memory for more, in which case the thread's work goes unrecorded.
fn claim() ?*Slot {
    var chunk: *Chunk = &first_chunk;
    while (true) {
        for (&chunk.slots) |*slot| {
            if (slot.claimed.load(.monotonic)) continue;
            if (slot.claimed.cmpxchgStrong(false, true, .acquire, .monotonic) == null) return slot;
        }
        if (chunk.next.load(.acquire)) |next| {
            chunk = next;
            continue;
        }
        const added = std.heap.page_allocator.create(Chunk) catch return null;
        added.* = .{};
        added.slots[0].claimed.raw = true;
        if (chunk.next.cmpxchgStrong(null, added, .acq_rel, .acquire)) |other| {
            // Another thread added a chunk first: use that one.
            std.heap.page_allocator.destroy(added);
            chunk = other.?;
            continue;
        }
        return &added.slots[0];
    }
}

/// A consistent copy of one thread's frames, outermost first.
pub const Entry = struct {
    depth: u32,
    frames: [max_depth]Frame,

    pub fn innermost(self: *const Entry) *const Frame {
        return &self.frames[self.depth - 1];
    }

    pub fn outer(self: *const Entry) []const Frame {
        return self.frames[0 .. self.depth - 1];
    }
};

/// Copy `slot`'s frames, or return null when its thread has none, or keeps
/// writing over them too fast to copy (which a stuck thread does not).
fn read(slot: *const Slot) ?Entry {
    var attempt: usize = 0;
    while (attempt < 1000) : (attempt += 1) {
        const before = slot.seq.load(.acquire);
        if (before % 2 == 1) {
            std.atomic.spinLoopHint();
            continue;
        }
        const slot_depth = @atomicLoad(u32, &slot.depth, .acquire);
        if (slot_depth == 0) return null;
        var entry: Entry = .{ .depth = @min(slot_depth, max_depth), .frames = undefined };
        for (entry.frames[0..entry.depth], slot.frames[0..entry.depth]) |*frame, *words| {
            const target: *[frame_words]u64 = @ptrCast(frame);
            for (target[0..header_words], words[0..header_words]) |*word, *source| word.* = @atomicLoad(u64, source, .acquire);
            // A copy taken while the owner wrote can hold any lengths; it is
            // thrown away below, but must not be read past its capacities.
            frame.name_len = @min(frame.name_len, name_capacity);
            frame.path_len = @min(frame.path_len, path_capacity);
            frame.source_len = @min(frame.source_len, source_capacity);
            loadText(&frame.name_bytes, words[name_word..path_word], frame.name_len);
            loadText(&frame.path_bytes, words[path_word..source_word], frame.path_len);
            loadText(&frame.source_bytes, words[source_word..], frame.source_len);
        }
        // The copies above are acquire loads, so this load cannot happen
        // before them.
        if (slot.seq.load(.monotonic) != before) continue;
        return entry;
    }
    return null;
}

/// Every thread's work in progress, longest-running first by the work each
/// thread is doing at its innermost frame. The caller frees the result.
pub fn snapshot(allocator: Allocator) Allocator.Error![]Entry {
    if (comptime !enabled) return allocator.alloc(Entry, 0);
    var entries = std.ArrayList(Entry).empty;
    errdefer entries.deinit(allocator);
    var chunk: ?*const Chunk = &first_chunk;
    while (chunk) |c| : (chunk = c.next.load(.acquire)) {
        for (&c.slots) |*slot| {
            if (!slot.claimed.load(.acquire)) continue;
            const entry = read(slot) orelse continue;
            try entries.append(allocator, entry);
        }
    }
    std.sort.pdq(Entry, entries.items, {}, startedEarlier);
    return entries.toOwnedSlice(allocator);
}

fn startedEarlier(_: void, a: Entry, b: Entry) bool {
    return a.innermost().started_ns < b.innermost().started_ns;
}

/// Write the report of `entries`, as `snapshot` returned them, at time
/// `now_ns`. Paths are shown relative to the absolute directory `cwd`.
/// `heading` is the report's first line.
pub fn writeReport(w: *std.Io.Writer, heading: []const u8, entries: []const Entry, now_ns: u64, cwd: ?[]const u8) std.Io.Writer.Error!void {
    try w.print("{s}\n", .{heading});
    for (entries) |*entry| {
        const frame = entry.innermost();
        try w.writeByte('\n');
        var elapsed_buf: [16]u8 = undefined;
        const elapsed = formatElapsed(&elapsed_buf, now_ns -| frame.started_ns);
        try w.splatByteAll(' ', elapsed_width -| elapsed.len);
        try w.print("{s}  ", .{elapsed});
        try writeDescription(w, frame, cwd);
        try w.writeByte('\n');
        if (frame.source().len != 0) try writeSource(w, frame);
        const outer = entry.outer();
        var index = outer.len;
        while (index > 0) {
            index -= 1;
            const enclosing = &outer[index];
            try w.splatByteAll(' ', detail_indent);
            try w.writeAll("while ");
            try writeDescription(w, enclosing, cwd);
            const enclosing_elapsed = formatElapsed(&elapsed_buf, now_ns -| enclosing.started_ns);
            try w.print(" ({s})\n", .{enclosing_elapsed});
        }
    }
}

/// Width of the elapsed-time column, which fits "59m 59s".
const elapsed_width = 7;
/// Where the lines beneath an entry's first line start.
const detail_indent = elapsed_width + 2;

fn writeDescription(w: *std.Io.Writer, frame: *const Frame, cwd: ?[]const u8) std.Io.Writer.Error!void {
    switch (frame.getKind()) {
        .parse => try w.writeAll("parsing"),
        .canonicalize => try w.writeAll("canonicalizing"),
        .type_check => try w.writeAll("type checking"),
        .post_check => try w.print("post-check stage {s}", .{frame.name()}),
        .module_unit => if (frame.path().len == 0) try w.print("compiling module {s}", .{frame.name()}) else try w.writeAll("compiling"),
        .compile_time_root => if (frame.name().len != 0)
            try w.print("compile-time evaluation of `{s}{s}`", .{ frame.name(), if (frame.nameTruncated()) "…" else "" })
        else
            try w.writeAll("compile-time evaluation of a constant"),
        .literal_root => try w.writeAll("compile-time conversion of a literal"),
        .test_root => try w.writeAll("expect"),
        .effectful_test_root => try w.writeAll("expect! (in a test process)"),
    }
    if (frame.path().len == 0) return;
    try w.writeAll(if (frame.line == 0) " " else " at ");
    try ice_context.writeRelativePath(w, cwd, frame.path());
    if (frame.line != 0) try w.print(":{d}:{d}", .{ frame.line, frame.column });
}

fn writeSource(w: *std.Io.Writer, frame: *const Frame) std.Io.Writer.Error!void {
    const text = std.mem.trimEnd(u8, frame.source(), " \t\r\n");
    var lines = std.mem.splitScalar(u8, text, '\n');
    while (lines.next()) |raw| {
        const line = std.mem.trimEnd(u8, raw, " \t\r");
        try w.splatByteAll(' ', detail_indent);
        try w.writeAll("| ");
        try w.writeAll(line);
        if (lines.peek() == null and frame.sourceTruncated()) try w.writeAll(" …");
        try w.writeByte('\n');
    }
}

/// "0.4s", "38.2s", "12m 05s", "2h 03m".
fn formatElapsed(buf: []u8, ns: u64) []const u8 {
    const tenths = ns / (std.time.ns_per_s / 10);
    const seconds = ns / std.time.ns_per_s;
    if (seconds < 60) return std.fmt.bufPrint(buf, "{d}.{d}s", .{ tenths / 10, tenths % 10 }) catch unreachable; // a u64 of seconds below 60 fits
    if (seconds < 60 * 60) return std.fmt.bufPrint(buf, "{d}m {d:0>2}s", .{ seconds / 60, seconds % 60 }) catch unreachable; // below an hour fits
    return std.fmt.bufPrint(buf, "{d}h {d:0>2}m", .{ seconds / 3600, seconds / 60 % 60 }) catch unreachable; // a u64 of nanoseconds is at most about 5.1 million hours, which fits
}

test "a frame's strings are copied and cut to fit" {
    const long_name: [name_capacity + 10]u8 = @splat('n');
    const frame = Frame.init(.{ .kind = .compile_time_root, .name = &long_name, .path = "/p/Foo.roc", .line = 4, .column = 2, .source = "x = 1" }, 7);
    try std.testing.expectEqual(Kind.compile_time_root, frame.getKind());
    try std.testing.expectEqual(name_capacity, frame.name().len);
    try std.testing.expect(frame.nameTruncated());
    try std.testing.expectEqualStrings("/p/Foo.roc", frame.path());
    try std.testing.expectEqualStrings("x = 1", frame.source());
    try std.testing.expect(!frame.sourceTruncated());

    // A multi-byte character that does not fit is left out whole.
    const prefix: [name_capacity - 1]u8 = @splat('a');
    const accented = prefix ++ "é";
    const cut = Frame.init(.{ .kind = .parse, .name = accented }, 0);
    try std.testing.expectEqualStrings(&prefix, cut.name());
}

test "begin and end record nested work, and end releases the slot" {
    if (comptime !enabled) return error.SkipZigTest;
    const outer = begin(.{ .kind = .type_check, .path = "/work/Foo.roc" });
    {
        const inner = begin(.{ .kind = .compile_time_root, .name = "table", .path = "/work/Foo.roc", .line = 41, .column = 1 });
        defer inner.end();
        const slot = current.?;
        const entry = read(slot).?;
        try std.testing.expectEqual(2, entry.depth);
        try std.testing.expectEqual(Kind.type_check, entry.frames[0].getKind());
        try std.testing.expectEqualStrings("table", entry.innermost().name());
        try std.testing.expect(entry.innermost().started_ns >= entry.frames[0].started_ns);
    }
    const slot = current.?;
    try std.testing.expectEqual(1, read(slot).?.depth);
    outer.end();
    try std.testing.expect(current == null);
    try std.testing.expect(!slot.claimed.load(.acquire));
    try std.testing.expect(read(slot) == null);
}

test "a slot holds max_depth frames, innermost included" {
    if (comptime !enabled) return error.SkipZigTest;
    var guards: [max_depth]Guard = undefined;
    for (&guards, 0..) |*guard, i| guard.* = begin(.{ .kind = .parse, .line = @intCast(i + 1) });
    const entry = read(current.?).?;
    try std.testing.expectEqual(max_depth, entry.depth);
    try std.testing.expectEqual(max_depth, entry.innermost().line);
    var i = guards.len;
    while (i > 0) {
        i -= 1;
        guards[i].end();
    }
    try std.testing.expect(current == null);
}

fn beginPastMaxDepth() error{}!void {
    for (0..max_depth + 1) |_| _ = begin(.{ .kind = .parse });
}

test "a frame deeper than a slot holds is a compiler invariant violation" {
    if (comptime !enabled) return error.SkipZigTest;
    try death_test.expectPanic("work in progress nested deeper than in_progress.max_depth", beginPastMaxDepth, .{});
}

test "another thread reads a slot while its owner is mid-task, and while it churns" {
    if (comptime !enabled) return error.SkipZigTest;

    const Owner = struct {
        started: std.atomic.Value(bool) = .init(false),
        release: std.atomic.Value(bool) = .init(false),
        churn_done: std.atomic.Value(bool) = .init(false),

        fn run(self: *@This()) void {
            // Free the strings `begin` copied: the slot must not depend on
            // them.
            var name_buf: [5]u8 = "stuck".*;
            const stuck = begin(.{ .kind = .test_root, .name = &name_buf, .path = "/t/Hang.roc", .line = 3, .column = 1, .source = "expect loop(0)" });
            @memset(&name_buf, 'X');
            self.started.store(true, .release);
            while (!self.release.load(.acquire)) std.Thread.yield() catch {};
            // Work beginning and ending on top of the stuck frame, as fast as
            // it can, while the reader reads.
            var i: u32 = 0;
            while (i < 20_000) : (i += 1) {
                const quick = begin(.{ .kind = .literal_root, .line = i + 1, .source = "quick" });
                quick.end();
            }
            self.churn_done.store(true, .release);
            stuck.end();
        }
    };

    var owner: Owner = .{};
    const thread = try std.Thread.spawn(.{}, Owner.run, .{&owner});
    while (!owner.started.load(.acquire)) std.Thread.yield() catch {};

    const found = try snapshot(std.testing.allocator);
    defer std.testing.allocator.free(found);
    var stuck: ?Entry = null;
    for (found) |entry| {
        if (std.mem.eql(u8, entry.innermost().path(), "/t/Hang.roc")) stuck = entry;
    }
    try std.testing.expect(stuck != null);
    try std.testing.expectEqualStrings("stuck", stuck.?.innermost().name());
    try std.testing.expectEqualStrings("expect loop(0)", stuck.?.innermost().source());

    owner.release.store(true, .release);
    // Every copy taken while the owner churns is one state it was in: the
    // stuck frame alone, or it with one quick frame on top.
    while (!owner.churn_done.load(.acquire)) {
        const entries = try snapshot(std.testing.allocator);
        defer std.testing.allocator.free(entries);
        for (entries) |entry| {
            if (!std.mem.eql(u8, entry.frames[0].path(), "/t/Hang.roc")) continue;
            try std.testing.expectEqualStrings("stuck", entry.frames[0].name());
            if (entry.depth == 2) {
                try std.testing.expectEqual(Kind.literal_root, entry.innermost().getKind());
                try std.testing.expectEqualStrings("quick", entry.innermost().source());
            } else {
                try std.testing.expectEqual(1, entry.depth);
            }
        }
    }
    thread.join();
}

test "the report lists work longest-running first, with its location, source and enclosing work" {
    var entries = [_]Entry{
        .{ .depth = 2, .frames = undefined },
        .{ .depth = 1, .frames = undefined },
        .{ .depth = 2, .frames = undefined },
    };
    entries[0].frames[0] = Frame.init(.{ .kind = .type_check, .path = "/work/app/Foo.roc" }, 0);
    entries[0].frames[1] = Frame.init(.{ .kind = .compile_time_root, .name = "table", .path = "/work/app/Foo.roc", .line = 41, .column = 1, .source = "table = build 0" }, 2 * std.time.ns_per_s);
    entries[1].frames[0] = Frame.init(.{ .kind = .test_root, .path = "/work/app/Bar.roc", .line = 12, .column = 1, .source = "expect\n    slow 3 == 4\n" }, 70 * std.time.ns_per_s);
    entries[2].frames[0] = Frame.init(.{ .kind = .module_unit, .name = "Baz", .path = "/work/app/Baz.roc" }, 75 * std.time.ns_per_s + 50 * std.time.ns_per_ms);
    entries[2].frames[1] = Frame.init(.{ .kind = .module_unit, .name = "Qux" }, 78 * std.time.ns_per_s + 50 * std.time.ns_per_ms);
    var out: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer out.deinit();
    try writeReport(&out.writer, "Still running:", &entries, 80 * std.time.ns_per_s + 250 * std.time.ns_per_ms, "/work");
    // Relative paths are shown with the host's separator.
    const app = "app" ++ std.fs.path.sep_str;
    try std.testing.expectEqualStrings("Still running:\n" ++
        "\n" ++
        " 1m 18s  compile-time evaluation of `table` at " ++ app ++ "Foo.roc:41:1\n" ++
        "         | table = build 0\n" ++
        "         while type checking " ++ app ++ "Foo.roc (1m 20s)\n" ++
        "\n" ++
        "  10.2s  expect at " ++ app ++ "Bar.roc:12:1\n" ++
        "         | expect\n" ++
        "         |     slow 3 == 4\n" ++
        "\n" ++
        "   2.2s  compiling module Qux\n" ++
        "         while compiling " ++ app ++ "Baz.roc (5.2s)\n", out.written());
}

test "elapsed times" {
    var buf: [16]u8 = undefined;
    try std.testing.expectEqualStrings("0.4s", formatElapsed(&buf, 400 * std.time.ns_per_ms));
    try std.testing.expectEqualStrings("59.9s", formatElapsed(&buf, 59_999 * std.time.ns_per_ms));
    try std.testing.expectEqualStrings("12m 05s", formatElapsed(&buf, (12 * 60 + 5) * std.time.ns_per_s));
    try std.testing.expectEqualStrings("2h 03m", formatElapsed(&buf, (2 * 3600 + 3 * 60 + 9) * std.time.ns_per_s));
    try std.testing.expectEqualStrings("5124095h 34m", formatElapsed(&buf, std.math.maxInt(u64)));
}
