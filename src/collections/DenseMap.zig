//! Direct-indexed maps for dense compiler identifiers.
//!
//! Compiler IDs name rows in owning stores and are therefore array indices, not
//! hash keys. `DenseMap` keeps paged ID-to-position columns and stores only live
//! values in a compact dense column. Paging avoids materializing the untouched
//! prefix of a store-global ID domain for a short-lived local scope. Compact key
//! and value columns make clearing and iteration proportional to live entries
//! instead of the largest ID seen, without initializing value-sized sparse pages.
//! The type intentionally mirrors the small managed `AutoHashMap` surface used by
//! compiler passes so callers do not need to trade direct indexing for convenience.

const std = @import("std");

const Allocator = std.mem.Allocator;

/// A managed direct-indexed map whose keys are integer or enum IDs.
pub fn DenseMap(comptime K: type, comptime V: type) type {
    assertDenseKey(K);

    return struct {
        const Self = @This();

        const chunk_shift = 6;
        const chunk_len = 1 << chunk_shift;
        const chunk_mask = chunk_len - 1;

        /// A sparse slot stores its key's dense position plus one, so zero
        /// means absent and a fresh chunk is all zeros.
        const empty_position: u32 = 0;
        const SparseChunk = [chunk_len]u32;

        /// Entry returned by map iterators.
        pub const Entry = struct {
            key_ptr: *const K,
            value_ptr: *V,
        };

        /// Removed key-value pair returned by `fetchRemove`.
        pub const KV = struct {
            key: K,
            value: V,
        };

        /// Result returned by `getOrPut`.
        pub const GetOrPutResult = struct {
            value_ptr: *V,
            found_existing: bool,
        };

        allocator: Allocator,
        /// The chunk-pointer array. A slot is non-null exactly when its
        /// chunk number is in `placed`, so once a clear has taken every
        /// chunk out the whole array is null and can be moved to any key
        /// range without touching it.
        sparse_chunks: std.ArrayList(?*SparseChunk) = .empty,
        /// Chunk index of `sparse_chunks.items[0]`. The chunk-pointer array
        /// spans only the touched chunk range, so a map holding a few entries
        /// with large IDs costs a few slots rather than a slot for every
        /// chunk between ID zero and the highest touched ID.
        chunk_base: usize = 0,
        /// The chunk numbers of the chunks in the chunk-pointer array, in the
        /// order they were placed there.
        placed: std.ArrayList(usize) = .empty,
        /// Chunks a clear took out of the chunk-pointer array, linked
        /// through their first words and otherwise all zero. A first touch
        /// of a page takes one before allocating, so a map reused for key
        /// ranges that differ from one use to the next holds the pages of
        /// its largest single use rather than of every range it has seen.
        spare_chunks: ?*SparseChunk = null,
        /// Live keys, parallel to `values`. Keys are stored as given rather
        /// than as computed positions, which keeps a 32-bit ID at 4 bytes.
        active_keys: std.ArrayList(K) = .empty,
        values: std.ArrayList(V) = .empty,

        pub fn init(allocator: Allocator) Self {
            return .{ .allocator = allocator };
        }

        pub fn deinit(self: *Self) void {
            self.freeChunks();
            self.freeSpareChunks();
            self.sparse_chunks.deinit(self.allocator);
            self.placed.deinit(self.allocator);
            self.active_keys.deinit(self.allocator);
            self.values.deinit(self.allocator);
            self.* = undefined;
        }

        pub fn count(self: *const Self) usize {
            return self.active_keys.items.len;
        }

        pub fn capacity(self: *const Self) usize {
            return @min(self.active_keys.capacity, self.values.capacity);
        }

        /// The size of one page of the key-to-position index.
        pub const chunk_bytes = @sizeOf(SparseChunk);

        /// How many pages the chunk-pointer array holds.
        pub fn placedChunkCount(self: *const Self) usize {
            return self.placed.items.len;
        }

        /// How many pages a clear set aside for later first touches.
        pub fn spareChunkCount(self: *const Self) usize {
            var spares: usize = 0;
            var next = self.spare_chunks;
            while (next) |chunk| : (spares += 1) {
                next = @ptrFromInt(@as(usize, @bitCast(chunk[0..link_words].*)));
            }
            return spares;
        }

        pub fn contains(self: *const Self, key: K) bool {
            return self.getPtrConst(key) != null;
        }

        pub fn get(self: *const Self, key: K) ?V {
            const value = self.getPtrConst(key) orelse return null;
            return value.*;
        }

        pub fn getPtr(self: *Self, key: K) ?*V {
            const index = keyIndex(key);
            const position = self.densePosition(index) orelse return null;
            return &self.values.items[position];
        }

        pub fn getPtrConst(self: *const Self, key: K) ?*const V {
            const index = keyIndex(key);
            const position = self.densePosition(index) orelse return null;
            return &self.values.items[position];
        }

        pub fn put(self: *Self, key: K, value: V) Allocator.Error!void {
            const result = try self.getOrPut(key);
            result.value_ptr.* = value;
        }

        pub fn putNoClobber(self: *Self, key: K, value: V) Allocator.Error!void {
            const result = try self.getOrPut(key);
            std.debug.assert(!result.found_existing);
            result.value_ptr.* = value;
        }

        pub fn putAssumeCapacity(self: *Self, key: K, value: V) void {
            self.put(key, value) catch collectionsInvariant("{s}", .{"DenseMap.putAssumeCapacity exceeded reserved storage"});
        }

        pub fn getOrPut(self: *Self, key: K) Allocator.Error!GetOrPutResult {
            const index = keyIndex(key);
            // One page lookup serves both the hit and an insertion into a
            // page that already exists; only a missing page takes the
            // allocating path.
            const slot = if (self.sparseSlotPtr(index)) |existing_slot| blk: {
                if (existing_slot.* != empty_position) {
                    const existing: usize = existing_slot.* - 1;
                    std.debug.assert(existing < self.active_keys.items.len);
                    std.debug.assert(keyIndex(self.active_keys.items[existing]) == index);
                    return .{ .value_ptr = &self.values.items[existing], .found_existing = true };
                }
                break :blk existing_slot;
            } else try self.ensureSparseSlot(index);
            try self.active_keys.ensureUnusedCapacity(self.allocator, 1);
            try self.values.ensureUnusedCapacity(self.allocator, 1);
            const position: u32 = @intCast(self.active_keys.items.len);
            self.active_keys.appendAssumeCapacity(key);
            self.values.appendAssumeCapacity(undefined);
            slot.* = position + 1;
            return .{
                .value_ptr = &self.values.items[position],
                .found_existing = false,
            };
        }

        pub fn getOrPutAssumeCapacity(self: *Self, key: K) GetOrPutResult {
            return self.getOrPut(key) catch collectionsInvariant("{s}", .{"DenseMap.getOrPutAssumeCapacity exceeded reserved storage"});
        }

        /// Insert or find `key` without allocating: the key's page must
        /// already exist (an entry in it was added before) and the dense
        /// columns must have room, as after a removal of the same key.
        pub fn getOrPutInReservedPage(self: *Self, key: K) GetOrPutResult {
            const index = keyIndex(key);
            if (self.densePosition(index)) |existing| return .{
                .value_ptr = &self.values.items[existing],
                .found_existing = true,
            };
            const slot = self.sparseSlotPtr(index) orelse
                collectionsInvariant("{s}", .{"DenseMap.getOrPutInReservedPage reached a page no earlier entry reserved"});
            const position: u32 = @intCast(self.active_keys.items.len);
            self.active_keys.appendAssumeCapacity(key);
            self.values.appendAssumeCapacity(undefined);
            slot.* = position + 1;
            return .{
                .value_ptr = &self.values.items[position],
                .found_existing = false,
            };
        }

        pub fn getOrPutValue(self: *Self, key: K, value: V) Allocator.Error!GetOrPutResult {
            const result = try self.getOrPut(key);
            if (!result.found_existing) result.value_ptr.* = value;
            return result;
        }

        pub fn remove(self: *Self, key: K) bool {
            const index = keyIndex(key);
            const position = self.densePosition(index) orelse return false;
            self.removeActive(index, position);
            return true;
        }

        pub fn fetchRemove(self: *Self, key: K) ?KV {
            const index = keyIndex(key);
            const position = self.densePosition(index) orelse return null;
            const value = self.values.items[position];
            self.removeActive(index, position);
            return .{ .key = key, .value = value };
        }

        /// A copy holding the same entries, with its own storage.
        pub fn clone(self: *const Self) Allocator.Error!Self {
            var copy = Self.init(self.allocator);
            errdefer copy.deinit();
            try copy.sparse_chunks.appendNTimes(self.allocator, null, self.sparse_chunks.items.len);
            copy.chunk_base = self.chunk_base;
            try copy.placed.ensureTotalCapacityPrecise(self.allocator, self.placed.items.len);
            for (self.placed.items) |chunk_index| {
                const slot_index = chunk_index - self.chunk_base;
                const fresh = try self.allocator.create(SparseChunk);
                fresh.* = self.sparse_chunks.items[slot_index].?.*;
                copy.sparse_chunks.items[slot_index] = fresh;
                copy.placed.appendAssumeCapacity(chunk_index);
            }
            try copy.active_keys.appendSlice(self.allocator, self.active_keys.items);
            try copy.values.appendSlice(self.allocator, self.values.items);
            return copy;
        }

        pub fn ensureTotalCapacity(self: *Self, expected_count: usize) Allocator.Error!void {
            try self.active_keys.ensureTotalCapacity(self.allocator, expected_count);
            try self.values.ensureTotalCapacity(self.allocator, expected_count);
        }

        pub fn ensureUnusedCapacity(self: *Self, additional_count: usize) Allocator.Error!void {
            try self.active_keys.ensureUnusedCapacity(self.allocator, additional_count);
            try self.values.ensureUnusedCapacity(self.allocator, additional_count);
        }

        /// Empty the map, keeping its storage for the next use. Its pages
        /// become spares rather than staying at their keys' positions, so the
        /// next use places them over its own keys, wherever those lie.
        pub fn clearRetainingCapacity(self: *Self) void {
            for (self.active_keys.items) |key| self.sparseSlotPtr(keyIndex(key)).?.* = empty_position;
            for (self.placed.items) |chunk_index| {
                const slot = &self.sparse_chunks.items[chunk_index - self.chunk_base];
                self.keepSpareChunk(slot.*.?);
                slot.* = null;
            }
            self.placed.clearRetainingCapacity();
            self.active_keys.clearRetainingCapacity();
            self.values.clearRetainingCapacity();
        }

        pub fn clearAndFree(self: *Self) void {
            self.freeChunks();
            self.freeSpareChunks();
            self.chunk_base = 0;
            self.sparse_chunks.clearAndFree(self.allocator);
            self.placed.clearAndFree(self.allocator);
            self.active_keys.clearAndFree(self.allocator);
            self.values.clearAndFree(self.allocator);
        }

        pub fn iterator(self: *Self) Iterator {
            return .{ .map = self };
        }

        pub fn keyIterator(self: *Self) KeyIterator {
            return .{ .inner = .{ .map = self } };
        }

        pub fn constKeyIterator(self: *const Self) ConstKeyIterator {
            return .{ .map = self };
        }

        pub fn constIterator(self: *const Self) ConstIterator {
            return .{ .map = self };
        }

        pub fn valueIterator(self: *Self) ValueIterator {
            return .{ .map = self };
        }

        pub const Iterator = struct {
            map: *Self,
            position: usize = 0,
            key: K = undefined,

            pub fn next(self: *Iterator) ?Entry {
                if (self.position >= self.map.active_keys.items.len) return null;
                const position = self.position;
                self.position += 1;
                self.key = self.map.active_keys.items[position];
                return .{ .key_ptr = &self.key, .value_ptr = &self.map.values.items[position] };
            }
        };

        pub const KeyIterator = struct {
            inner: Iterator,

            pub fn next(self: *KeyIterator) ?*const K {
                const entry = self.inner.next() orelse return null;
                return entry.key_ptr;
            }
        };

        /// Entry returned by `ConstIterator`.
        pub const ConstEntry = struct {
            key_ptr: *const K,
            value_ptr: *const V,
        };

        /// Iterates the entries of a map it cannot change.
        pub const ConstIterator = struct {
            map: *const Self,
            position: usize = 0,
            key: K = undefined,

            pub fn next(self: *ConstIterator) ?ConstEntry {
                if (self.position >= self.map.active_keys.items.len) return null;
                const position = self.position;
                self.position += 1;
                self.key = self.map.active_keys.items[position];
                return .{ .key_ptr = &self.key, .value_ptr = &self.map.values.items[position] };
            }
        };

        /// Iterates the keys of a map it cannot change.
        pub const ConstKeyIterator = struct {
            map: *const Self,
            position: usize = 0,

            pub fn next(self: *ConstKeyIterator) ?K {
                if (self.position >= self.map.active_keys.items.len) return null;
                const key = self.map.active_keys.items[self.position];
                self.position += 1;
                return key;
            }
        };

        pub const ValueIterator = struct {
            map: *Self,
            position: usize = 0,

            pub fn next(self: *ValueIterator) ?*V {
                if (self.position >= self.map.values.items.len) return null;
                const position = self.position;
                self.position += 1;
                return &self.map.values.items[position];
            }
        };

        fn ensureSparseSlot(self: *Self, index: usize) Allocator.Error!*u32 {
            const chunk_index = index >> chunk_shift;
            if (self.sparse_chunks.items.len == 0) {
                try self.sparse_chunks.append(self.allocator, null);
                self.chunk_base = chunk_index;
            } else if (self.placed.items.len == 0) {
                // Every slot is null, so the array moves to this key's range
                // for free: centered on the key, it already covers a range as
                // wide as an earlier use needed, on both sides.
                self.chunk_base = chunk_index -| (self.sparse_chunks.items.len / 2);
            }
            if (chunk_index < self.chunk_base) {
                // Grow toward low IDs by at least the current span so
                // alternating low/high inserts stay amortized O(1) per slot.
                const needed = self.chunk_base - chunk_index;
                const grow = @min(self.chunk_base, @max(needed, self.sparse_chunks.items.len));
                const old_len = self.sparse_chunks.items.len;
                try self.sparse_chunks.resize(self.allocator, old_len + grow);
                std.mem.copyBackwards(
                    ?*SparseChunk,
                    self.sparse_chunks.items[grow..],
                    self.sparse_chunks.items[0..old_len],
                );
                @memset(self.sparse_chunks.items[0..grow], null);
                self.chunk_base -= grow;
            } else if (chunk_index - self.chunk_base >= self.sparse_chunks.items.len) {
                const old_len = self.sparse_chunks.items.len;
                try self.sparse_chunks.resize(self.allocator, chunk_index - self.chunk_base + 1);
                @memset(self.sparse_chunks.items[old_len..], null);
            }

            const slot_index = chunk_index - self.chunk_base;
            if (self.sparse_chunks.items[slot_index] == null) {
                try self.placed.ensureUnusedCapacity(self.allocator, 1);
                const chunk = self.takeSpareChunk() orelse blk: {
                    const fresh = try self.allocator.create(SparseChunk);
                    fresh.* = @splat(empty_position);
                    break :blk fresh;
                };
                self.sparse_chunks.items[slot_index] = chunk;
                self.placed.appendAssumeCapacity(chunk_index);
            }

            return &self.sparse_chunks.items[slot_index].?[index & chunk_mask];
        }

        fn sparseSlotPtr(self: *const Self, index: usize) ?*u32 {
            const chunk_index = index >> chunk_shift;
            if (chunk_index < self.chunk_base) return null;
            const slot_index = chunk_index - self.chunk_base;
            if (slot_index >= self.sparse_chunks.items.len) return null;
            const chunk = self.sparse_chunks.items[slot_index] orelse return null;
            return &chunk[index & chunk_mask];
        }

        fn densePosition(self: *const Self, index: usize) ?usize {
            const raw_position = (self.sparseSlotPtr(index) orelse return null).*;
            if (raw_position == empty_position) return null;
            const dense_position: usize = raw_position - 1;
            std.debug.assert(dense_position < self.active_keys.items.len);
            std.debug.assert(keyIndex(self.active_keys.items[dense_position]) == index);
            return dense_position;
        }

        fn removeActive(self: *Self, index: usize, position: usize) void {
            const last_position = self.active_keys.items.len - 1;
            if (position < last_position) {
                const last_key = self.active_keys.items[last_position];
                self.active_keys.items[position] = last_key;
                self.values.items[position] = self.values.items[last_position];
                self.sparseSlotPtr(keyIndex(last_key)).?.* = @intCast(position + 1);
            }
            _ = self.active_keys.pop().?;
            _ = self.values.pop().?;
            self.sparseSlotPtr(index).?.* = empty_position;
        }

        /// Free every chunk in the chunk-pointer array, leaving it all null.
        fn freeChunks(self: *Self) void {
            for (self.placed.items) |chunk_index| {
                const slot = &self.sparse_chunks.items[chunk_index - self.chunk_base];
                self.allocator.destroy(slot.*.?);
                slot.* = null;
            }
            self.placed.clearRetainingCapacity();
        }

        /// Set aside a chunk taken out of the chunk-pointer array. It must
        /// already be all zero: its live keys' slots were cleared first.
        fn keepSpareChunk(self: *Self, chunk: *SparseChunk) void {
            if (std.debug.runtime_safety) {
                for (chunk) |slot| std.debug.assert(slot == empty_position);
            }
            chunk[0..link_words].* = @bitCast(@intFromPtr(self.spare_chunks));
            self.spare_chunks = chunk;
        }

        /// The leading slots of a spare chunk that hold the next spare's address.
        const link_words = @sizeOf(usize) / @sizeOf(u32);

        /// A spare chunk, all zero, or null when there is none.
        fn takeSpareChunk(self: *Self) ?*SparseChunk {
            const chunk = self.spare_chunks orelse return null;
            const next: usize = @bitCast(chunk[0..link_words].*);
            self.spare_chunks = @ptrFromInt(next);
            chunk[0..link_words].* = @splat(empty_position);
            return chunk;
        }

        fn freeSpareChunks(self: *Self) void {
            while (self.takeSpareChunk()) |chunk| self.allocator.destroy(chunk);
        }
    };
}

/// A `DenseMap` that holds no allocator: like the standard unmanaged maps,
/// every call that allocates or frees takes one, and `.empty` is a ready map.
pub fn DenseMapUnmanaged(comptime K: type, comptime V: type) type {
    return struct {
        const Self = @This();

        /// The managed map this one stores, lent the caller's allocator for
        /// each call that may allocate or free.
        pub const Managed = DenseMap(K, V);
        /// Entry returned by map iterators.
        pub const Entry = Managed.Entry;
        /// Removed key-value pair returned by `fetchRemove`.
        pub const KV = Managed.KV;
        /// Result returned by `getOrPut`.
        pub const GetOrPutResult = Managed.GetOrPutResult;
        /// Iterates the entries of the map.
        pub const Iterator = Managed.Iterator;
        /// Iterates the keys of the map.
        pub const KeyIterator = Managed.KeyIterator;
        /// Iterates the entries of a map it cannot change.
        pub const ConstIterator = Managed.ConstIterator;
        /// Iterates the keys of a map it cannot change.
        pub const ConstKeyIterator = Managed.ConstKeyIterator;
        /// Iterates the values of the map.
        pub const ValueIterator = Managed.ValueIterator;

        map: Managed = .{ .allocator = undefined },

        /// A map holding no entries and no storage.
        pub const empty: Self = .{};

        fn lend(self: *Self, gpa: Allocator) *Managed {
            self.map.allocator = gpa;
            return &self.map;
        }

        pub fn deinit(self: *Self, gpa: Allocator) void {
            self.lend(gpa).deinit();
            self.* = undefined;
        }

        pub fn count(self: *const Self) usize {
            return self.map.count();
        }

        pub fn contains(self: *const Self, key: K) bool {
            return self.map.contains(key);
        }

        pub fn get(self: *const Self, key: K) ?V {
            return self.map.get(key);
        }

        pub fn getPtr(self: *Self, key: K) ?*V {
            return self.map.getPtr(key);
        }

        pub fn getPtrConst(self: *const Self, key: K) ?*const V {
            return self.map.getPtrConst(key);
        }

        pub fn put(self: *Self, gpa: Allocator, key: K, value: V) Allocator.Error!void {
            return self.lend(gpa).put(key, value);
        }

        pub fn putNoClobber(self: *Self, gpa: Allocator, key: K, value: V) Allocator.Error!void {
            return self.lend(gpa).putNoClobber(key, value);
        }

        pub fn getOrPut(self: *Self, gpa: Allocator, key: K) Allocator.Error!GetOrPutResult {
            return self.lend(gpa).getOrPut(key);
        }

        pub fn getOrPutValue(self: *Self, gpa: Allocator, key: K, value: V) Allocator.Error!GetOrPutResult {
            return self.lend(gpa).getOrPutValue(key, value);
        }

        /// See `DenseMap.getOrPutInReservedPage`. Capacity reserved by
        /// `ensureTotalCapacity` covers only the dense columns, never a new
        /// key's page, so there is no `getOrPutAssumeCapacity`.
        pub fn getOrPutInReservedPage(self: *Self, key: K) GetOrPutResult {
            return self.map.getOrPutInReservedPage(key);
        }

        /// `put` into a reserved page; see `getOrPutInReservedPage`.
        pub fn putInReservedPage(self: *Self, key: K, value: V) void {
            self.getOrPutInReservedPage(key).value_ptr.* = value;
        }

        pub fn remove(self: *Self, key: K) bool {
            return self.map.remove(key);
        }

        pub fn fetchRemove(self: *Self, key: K) ?KV {
            return self.map.fetchRemove(key);
        }

        /// A copy holding the same entries, with its own storage.
        pub fn clone(self: *const Self, gpa: Allocator) Allocator.Error!Self {
            var source = self.map;
            source.allocator = gpa;
            return .{ .map = try source.clone() };
        }

        pub fn ensureTotalCapacity(self: *Self, gpa: Allocator, expected_count: usize) Allocator.Error!void {
            return self.lend(gpa).ensureTotalCapacity(expected_count);
        }

        pub fn ensureUnusedCapacity(self: *Self, gpa: Allocator, additional_count: usize) Allocator.Error!void {
            return self.lend(gpa).ensureUnusedCapacity(additional_count);
        }

        pub fn clearRetainingCapacity(self: *Self) void {
            self.map.clearRetainingCapacity();
        }

        pub fn clearAndFree(self: *Self, gpa: Allocator) void {
            self.lend(gpa).clearAndFree();
        }

        pub fn iterator(self: *Self) Iterator {
            return self.map.iterator();
        }

        pub fn keyIterator(self: *Self) KeyIterator {
            return self.map.keyIterator();
        }

        pub fn constKeyIterator(self: *const Self) ConstKeyIterator {
            return self.map.constKeyIterator();
        }

        pub fn constIterator(self: *const Self) ConstIterator {
            return self.map.constIterator();
        }

        pub fn valueIterator(self: *Self) ValueIterator {
            return self.map.valueIterator();
        }
    };
}

/// A pool of reusable `DenseMap`s for passes that repeatedly need short-lived
/// maps over the same large ID domain. A fresh map must allocate and zero its
/// sparse chunks on every first touch, which dominates passes that create one
/// map per work item; pooled maps keep their chunks and dense capacity across
/// uses, so only the live entries of each use are ever cleared. The pool hands
/// out maps by value, so nested scopes may acquire further maps while an outer
/// one is still in use.
pub fn DenseMapPool(comptime K: type, comptime V: type) type {
    return struct {
        const Self = @This();

        pub const Map = DenseMap(K, V);

        /// Maps kept beyond this many are freed on release instead of pooled.
        const max_pooled = 8;

        allocator: Allocator,
        maps: [max_pooled]Map = undefined,
        len: usize = 0,

        pub fn init(allocator: Allocator) Self {
            return .{ .allocator = allocator };
        }

        pub fn deinit(self: *Self) void {
            for (self.maps[0..self.len]) |*map| map.deinit();
            self.* = undefined;
        }

        /// An empty map, reusing a pooled map's storage when one is available.
        pub fn acquire(self: *Self) Map {
            if (self.len > 0) {
                self.len -= 1;
                return self.maps[self.len];
            }
            return Map.init(self.allocator);
        }

        /// Return an acquired map to the pool. The caller's map is consumed.
        pub fn release(self: *Self, map: *Map) void {
            if (self.len == max_pooled) {
                map.deinit();
                return;
            }
            map.clearRetainingCapacity();
            self.maps[self.len] = map.*;
            self.len += 1;
            map.* = undefined;
        }
    };
}

/// Whether `K` is a packed struct ID that supplies its own bijection to a
/// dense index (`denseIndex` / `fromDenseIndex`).
fn isPackedDenseKey(comptime K: type) bool {
    const type_info = @typeInfo(K);
    return type_info == .@"struct" and type_info.@"struct".layout == .@"packed" and
        @hasDecl(K, "denseIndex") and @hasDecl(K, "fromDenseIndex");
}

fn assertDenseKey(comptime K: type) void {
    const type_info = @typeInfo(K);
    if (type_info != .int and type_info != .@"enum" and !isPackedDenseKey(K)) {
        @compileError("DenseMap keys must be integer or enum IDs, or packed IDs with a dense index bijection, not " ++ @typeName(K));
    }
}

fn keyIndex(key: anytype) usize {
    const K = @TypeOf(key);
    if (comptime isPackedDenseKey(K)) return key.denseIndex();
    if (comptime @typeInfo(K) == .@"enum" and @hasDecl(K, "denseIndex")) return key.denseIndex();
    if (comptime @typeInfo(K) == .int) return @intCast(key);
    if (comptime @typeInfo(K) == .@"enum") return @intCast(@backingInt(key));
    @compileError("DenseMap keys must be integer or enum IDs, not " ++ @typeName(K));
}

test "DenseMap directly indexes integer and enum IDs" {
    const TestId = enum(u32) { _ };
    var map = DenseMap(TestId, u32).init(std.testing.allocator);
    defer map.deinit();

    try map.put(@fromBackingInt(@intCast(7)), 42);
    try std.testing.expectEqual(@as(?u32, 42), map.get(@fromBackingInt(@intCast(7))));
    try std.testing.expectEqual(@as(?u32, null), map.get(@fromBackingInt(@intCast(6))));
    try std.testing.expectEqual(@as(usize, 1), map.count());

    const existing = try map.getOrPut(@fromBackingInt(@intCast(7)));
    try std.testing.expect(existing.found_existing);
    existing.value_ptr.* = 43;

    const inserted = try map.getOrPut(@fromBackingInt(@intCast(2)));
    try std.testing.expect(!inserted.found_existing);
    inserted.value_ptr.* = 11;

    var iterator = map.iterator();
    const first = iterator.next().?;
    try std.testing.expectEqual(TestId, @TypeOf(first.key_ptr.*));
    try std.testing.expectEqual(@as(u32, 43), first.value_ptr.*);
    const second = iterator.next().?;
    try std.testing.expectEqual(@as(u32, 11), second.value_ptr.*);
    try std.testing.expect(iterator.next() == null);

    try std.testing.expectEqual(@as(u32, 43), map.fetchRemove(@fromBackingInt(@intCast(7))).?.value);
    try std.testing.expect(!map.contains(@fromBackingInt(@intCast(7))));

    var integer_map = DenseMap(u32, bool).init(std.testing.allocator);
    defer integer_map.deinit();
    try integer_map.put(3, true);
    try std.testing.expectEqual(true, integer_map.get(3));

    var sparse_map = DenseMap(u32, u8).init(std.testing.allocator);
    defer sparse_map.deinit();
    try sparse_map.put(1_000_000, 9);
    try std.testing.expectEqual(@as(?u8, 9), sparse_map.get(1_000_000));
    // The chunk-pointer array is base-offset: one entry at a large ID costs
    // one slot, not a slot per chunk below it.
    try std.testing.expectEqual(@as(usize, 1), sparse_map.sparse_chunks.items.len);
    try std.testing.expectEqual(@as(usize, 1), sparse_map.values.items.len);
}

test "DenseMap sparse slots are zero when absent and position plus one when present" {
    var map = DenseMap(u32, u32).init(std.testing.allocator);
    defer map.deinit();
    try map.put(0, 10);
    try map.put(5, 15);
    const chunk = map.sparse_chunks.items[0].?;
    for (chunk, 0..) |slot, index| {
        const expected: u32 = switch (index) {
            0 => 1,
            5 => 2,
            else => 0,
        };
        try std.testing.expectEqual(expected, slot);
    }
    try std.testing.expectEqual(@as(?u32, 10), map.get(0));
    try std.testing.expect(map.remove(0));
    try std.testing.expectEqual(@as(u32, 0), chunk[0]);
    try std.testing.expectEqual(@as(u32, 1), chunk[5]);
    try std.testing.expectEqual(@as(?u32, 15), map.get(5));
    map.clearRetainingCapacity();
    for (chunk) |slot| try std.testing.expectEqual(@as(u32, 0), slot);
}

test "DenseMap chunk window grows toward low and high IDs" {
    var map = DenseMap(u32, u32).init(std.testing.allocator);
    defer map.deinit();

    try map.put(1_000_000, 1);
    try map.put(999_000, 2);
    try map.put(5, 3);
    try map.put(2_000_000, 4);
    try std.testing.expectEqual(@as(?u32, 1), map.get(1_000_000));
    try std.testing.expectEqual(@as(?u32, 2), map.get(999_000));
    try std.testing.expectEqual(@as(?u32, 3), map.get(5));
    try std.testing.expectEqual(@as(?u32, 4), map.get(2_000_000));
    try std.testing.expectEqual(@as(?u32, null), map.get(999_999));
    try std.testing.expectEqual(@as(?u32, null), map.get(0));
    try std.testing.expectEqual(@as(usize, 4), map.count());

    try std.testing.expect(map.remove(5));
    try std.testing.expectEqual(@as(?u32, null), map.get(5));
    map.clearRetainingCapacity();
    try std.testing.expectEqual(@as(?u32, null), map.get(1_000_000));
    try map.put(1_000_000, 7);
    try std.testing.expectEqual(@as(?u32, 7), map.get(1_000_000));

    // Regression: growing toward low IDs when the window is already wider
    // than the room below it must clamp instead of underflowing chunk_base.
    var low_map = DenseMap(u32, u32).init(std.testing.allocator);
    defer low_map.deinit();
    try low_map.put(300, 1);
    try low_map.put(5_000, 2);
    try low_map.put(10, 3);
    try std.testing.expectEqual(@as(?u32, 1), low_map.get(300));
    try std.testing.expectEqual(@as(?u32, 2), low_map.get(5_000));
    try std.testing.expectEqual(@as(?u32, 3), low_map.get(10));
}

test "DenseMap swap-removes and clears compact values" {
    const TestId = enum(u32) { _ };
    const LargeValue = [1024]u8;
    var map = DenseMap(TestId, LargeValue).init(std.testing.allocator);
    defer map.deinit();

    try map.put(@fromBackingInt(@intCast(300)), @as([1024]u8, @splat(1)));
    try map.put(@fromBackingInt(@intCast(700)), @as([1024]u8, @splat(2)));
    try std.testing.expectEqual(@as(usize, 2), map.values.items.len);
    try std.testing.expect(map.remove(@fromBackingInt(@intCast(300))));
    try std.testing.expectEqual(@as(usize, 1), map.values.items.len);
    try std.testing.expectEqual(@as(u8, 2), map.get(@fromBackingInt(@intCast(700))).?[0]);

    map.clearRetainingCapacity();
    try std.testing.expectEqual(@as(usize, 0), map.count());
    try std.testing.expectEqual(@as(?LargeValue, null), map.get(@fromBackingInt(@intCast(700))));

    try map.put(@fromBackingInt(@intCast(300)), @as([1024]u8, @splat(3)));
    try std.testing.expectEqual(@as(u8, 3), map.get(@fromBackingInt(@intCast(300))).?[0]);
    try std.testing.expectEqual(@as(usize, 1), map.values.items.len);

    var set = DenseMap(TestId, void).init(std.testing.allocator);
    defer set.deinit();
    try set.put(@fromBackingInt(@intCast(900)), {});
    try std.testing.expect(set.contains(@fromBackingInt(@intCast(900))));
    try std.testing.expect(set.remove(@fromBackingInt(@intCast(900))));
}

test "DenseMapPool reuses released map storage and supports nested acquires" {
    const TestId = enum(u32) { _ };
    var pool = DenseMapPool(TestId, u32).init(std.testing.allocator);
    defer pool.deinit();

    var outer = pool.acquire();
    try outer.put(@fromBackingInt(@intCast(5_000)), 1);
    const outer_chunks = outer.placedChunkCount();

    var inner = pool.acquire();
    try inner.put(@fromBackingInt(@intCast(5_000)), 2);
    try std.testing.expectEqual(@as(?u32, 1), outer.get(@fromBackingInt(@intCast(5_000))));
    pool.release(&inner);
    pool.release(&outer);

    var reused = pool.acquire();
    defer pool.release(&reused);
    try std.testing.expectEqual(@as(usize, 0), reused.count());
    try std.testing.expectEqual(@as(?u32, null), reused.get(@fromBackingInt(@intCast(5_000))));
    try std.testing.expectEqual(outer_chunks, reused.spareChunkCount());
    try reused.put(@fromBackingInt(@intCast(5_000)), 3);
    try std.testing.expectEqual(@as(usize, 0), reused.spareChunkCount());
    try std.testing.expectEqual(@as(?u32, 3), reused.get(@fromBackingInt(@intCast(5_000))));
}

/// Bytes a map still holds after `uses` uses, each touching four pages in a
/// key range of its own and then cleared, as a map reused from one procedure
/// to the next sees procedures whose ids lie in different ranges of a
/// store-wide domain.
fn liveBytesAfterDisjointUses(uses: usize) (Allocator.Error || error{TestExpectedEqual})!usize {
    var counted = std.testing.FailingAllocator.init(std.testing.allocator, .{});
    var map = DenseMap(u32, u32).init(counted.allocator());
    defer map.deinit();
    for (0..uses) |use| {
        const base: u32 = @intCast(use * 100_000);
        for (0..4) |page| {
            const key = base + @as(u32, @intCast(page * 64));
            try map.put(key, key);
            try std.testing.expectEqual(@as(?u32, key), map.get(key));
        }
        map.clearRetainingCapacity();
        try std.testing.expectEqual(@as(?u32, null), map.get(base));
    }
    return counted.allocated_bytes - counted.freed_bytes;
}

test "issue 13525: a map reused over disjoint key ranges keeps one use's pages" {
    const after_ten = try liveBytesAfterDisjointUses(10);
    const after_forty = try liveBytesAfterDisjointUses(40);
    try std.testing.expectEqual(after_ten, after_forty);
}

test "DenseMap reuses spare pages after removals and clears" {
    var map = DenseMap(u32, u32).init(std.testing.allocator);
    defer map.deinit();
    try map.put(10, 1);
    try map.put(200, 2);
    // A page whose only key was removed is still set aside on clear.
    try std.testing.expect(map.remove(200));
    map.clearRetainingCapacity();
    try std.testing.expectEqual(@as(usize, 2), map.spareChunkCount());
    // Spare pages come back zeroed: no stale entry shows through.
    for ([_]u32{ 7_000, 9_000 }) |key| {
        try std.testing.expectEqual(@as(?u32, null), map.get(key));
        try map.put(key, key);
    }
    try std.testing.expectEqual(@as(usize, 0), map.spareChunkCount());
    try std.testing.expectEqual(@as(?u32, 7_000), map.get(7_000));
    try std.testing.expectEqual(@as(?u32, null), map.get(7_001));
    try std.testing.expectEqual(@as(?u32, null), map.get(7_000 + 63));
    map.clearAndFree();
    try std.testing.expectEqual(@as(usize, 0), map.spareChunkCount());
}

/// A violated compiler invariant (design.md): builds with runtime safety
/// panic with this message, and optimized builds treat it as unreachable.
inline fn collectionsInvariant(comptime fmt: []const u8, args: anytype) noreturn {
    if (std.debug.runtime_safety) std.debug.panic(fmt, args);
    unreachable; // design.md: optimized builds carry no runtime check for a violated compiler invariant
}

test "DenseMapUnmanaged starts empty and takes its allocator per call" {
    const TestId = enum(u32) { _ };
    var map: DenseMapUnmanaged(TestId, u32) = .empty;
    defer map.deinit(std.testing.allocator);
    try map.put(std.testing.allocator, @fromBackingInt(9), 1);
    try std.testing.expectEqual(@as(?u32, 1), map.get(@fromBackingInt(9)));
    try std.testing.expect(map.remove(@fromBackingInt(9)));
    // A removed key's page and dense room remain reserved.
    map.putInReservedPage(@fromBackingInt(9), 2);
    try std.testing.expectEqual(@as(?u32, 2), map.get(@fromBackingInt(9)));
    var copy = try map.clone(std.testing.allocator);
    defer copy.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 1), copy.count());
}

test "DenseMap getOrPut finds, fills an existing page, and opens a missing one" {
    var map = DenseMap(u32, void).init(std.testing.allocator);
    defer map.deinit();
    try std.testing.expect(!(try map.getOrPut(3)).found_existing);
    try std.testing.expectEqual(@as(usize, 1), map.placedChunkCount());
    try std.testing.expect((try map.getOrPut(3)).found_existing);
    // Same page as key 3: no new page.
    try std.testing.expect(!(try map.getOrPut(60)).found_existing);
    try std.testing.expectEqual(@as(usize, 1), map.placedChunkCount());
    try std.testing.expect(!(try map.getOrPut(64)).found_existing);
    try std.testing.expectEqual(@as(usize, 2), map.placedChunkCount());
    try std.testing.expectEqual(@as(usize, 3), map.count());
    map.clearRetainingCapacity();
    try std.testing.expect(!(try map.getOrPut(60)).found_existing);
    try std.testing.expect((try map.getOrPut(60)).found_existing);
    try std.testing.expectEqual(@as(usize, 1), map.count());
}

fn exerciseGetOrPutAllocationFailures(gpa: Allocator) (Allocator.Error || error{TestUnexpectedResult})!void {
    var map = DenseMap(u32, u64).init(gpa);
    defer map.deinit();
    for ([_]u32{ 5, 70, 6, 5000, 70 }) |key| {
        const result = try map.getOrPut(key);
        if (!result.found_existing) result.value_ptr.* = key;
    }
    try std.testing.expect(map.get(5000) == 5000);
    try std.testing.expect(map.count() == 4);
}

test "DenseMap getOrPut leaves the map consistent when an allocation fails" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, exerciseGetOrPutAllocationFailures, .{});
}
