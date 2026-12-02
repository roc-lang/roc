//! A u64 counter that remains usable on targets without native 64-bit atomics.

const std = @import("std");
const builtin = @import("builtin");

const use_scalar = builtin.single_threaded or
    builtin.target.os.tag == .freestanding or
    builtin.target.cpu.arch == .wasm32;
const use_atomic_u64 = !use_scalar and @bitSizeOf(usize) >= @bitSizeOf(u64);

/// A full-width unsigned counter for shared timing and memory statistics.
pub const ConcurrentU64 = if (use_scalar) struct {
    value: u64 = 0,

    pub fn init(value: u64) @This() {
        return .{ .value = value };
    }

    pub fn load(self: *const @This()) u64 {
        return self.value;
    }

    pub fn add(self: *@This(), amount: u64) void {
        self.value +%= amount;
    }

    pub fn min(self: *@This(), sample: u64) void {
        if (sample < self.value) self.value = sample;
    }

    pub fn max(self: *@This(), sample: u64) void {
        if (sample > self.value) self.value = sample;
    }

    pub fn loadAcquire(self: *const @This()) u64 {
        return self.load();
    }

    pub fn maxRelease(self: *@This(), sample: u64) void {
        self.max(sample);
    }
} else if (use_atomic_u64) struct {
    value: std.atomic.Value(u64) = std.atomic.Value(u64).init(0),

    pub fn init(value: u64) @This() {
        return .{ .value = std.atomic.Value(u64).init(value) };
    }

    pub fn load(self: *const @This()) u64 {
        return self.value.load(.monotonic);
    }

    pub fn add(self: *@This(), amount: u64) void {
        _ = self.value.fetchAdd(amount, .monotonic);
    }

    pub fn min(self: *@This(), sample: u64) void {
        var current = self.value.load(.monotonic);
        while (sample < current) {
            current = self.value.cmpxchgWeak(current, sample, .monotonic, .monotonic) orelse return;
        }
    }

    pub fn max(self: *@This(), sample: u64) void {
        var current = self.value.load(.monotonic);
        while (sample > current) {
            current = self.value.cmpxchgWeak(current, sample, .monotonic, .monotonic) orelse return;
        }
    }

    /// Read the counter with acquire ordering so the caller observes everything
    /// released by the `maxRelease` that wrote this value (and by earlier
    /// `maxRelease` updates in the same atomic read-modify-write release sequence).
    pub fn loadAcquire(self: *const @This()) u64 {
        return self.value.load(.acquire);
    }

    /// Raise the counter to at least `sample` with release ordering on write.
    /// Because updates are atomic read-modify-writes, later raises continue the
    /// release sequence of earlier `maxRelease` stores.
    pub fn maxRelease(self: *@This(), sample: u64) void {
        var current = self.value.load(.monotonic);
        while (sample > current) {
            current = self.value.cmpxchgWeak(current, sample, .release, .monotonic) orelse return;
        }
    }
} else struct {
    mutex: std.atomic.Mutex = .unlocked,
    value: u64 = 0,

    pub fn init(value: u64) @This() {
        return .{ .value = value };
    }

    pub fn load(self: *const @This()) u64 {
        const mutable: *@This() = @constCast(self);
        mutable.lock();
        defer mutable.unlock();
        return mutable.value;
    }

    pub fn add(self: *@This(), amount: u64) void {
        self.lock();
        defer self.unlock();
        self.value +%= amount;
    }

    pub fn min(self: *@This(), sample: u64) void {
        self.lock();
        defer self.unlock();
        if (sample < self.value) self.value = sample;
    }

    pub fn max(self: *@This(), sample: u64) void {
        self.lock();
        defer self.unlock();
        if (sample > self.value) self.value = sample;
    }

    /// `lock` acquires the spinlock, ordering this read after prior updates.
    pub fn loadAcquire(self: *const @This()) u64 {
        return self.load();
    }

    /// `unlock` releases the spinlock, publishing everything observed before the update.
    pub fn maxRelease(self: *@This(), sample: u64) void {
        self.max(sample);
    }

    fn lock(self: *@This()) void {
        while (!self.mutex.tryLock()) {
            std.atomic.spinLoopHint();
        }
    }

    fn unlock(self: *@This()) void {
        self.mutex.unlock();
    }
};

test "ConcurrentU64 supports totals and extrema" {
    var total = ConcurrentU64.init(1);
    total.add(2);
    total.add(3);
    try std.testing.expectEqual(@as(u64, 6), total.load());

    var min_value = ConcurrentU64.init(std.math.maxInt(u64));
    min_value.min(10);
    min_value.min(12);
    min_value.min(4);
    try std.testing.expectEqual(@as(u64, 4), min_value.load());

    var max_value = ConcurrentU64.init(0);
    max_value.max(10);
    max_value.max(4);
    max_value.max(12);
    try std.testing.expectEqual(@as(u64, 12), max_value.load());
}

test "ConcurrentU64 maxRelease and loadAcquire track the monotonic maximum" {
    var generation = ConcurrentU64.init(0);
    generation.maxRelease(7);
    generation.maxRelease(3);
    try std.testing.expectEqual(@as(u64, 7), generation.loadAcquire());
    generation.maxRelease((@as(u64, 1) << 32) + 1);
    try std.testing.expectEqual((@as(u64, 1) << 32) + 1, generation.loadAcquire());
}
