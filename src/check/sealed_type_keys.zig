//! Canonical type keys of a module's sealed source types, computed on first
//! demand.
//!
//! A build asks for the keys of a few percent of a module's variables, spread
//! over all of them. Each solver variable therefore owns one word, which is
//! zero until its key is computed and then names the key's row in one dense
//! list, so the keys take memory in proportion to how many were computed.
//!
//! A consumer that finds a key computed reads it with an acquire load and no
//! lock. Any other consumer takes the writer lock, computes the key unless
//! another consumer did while it waited, and publishes the row. Every
//! computation shares the one key writer, so a component type's key is
//! digested once per module however many roots contain it. Keys are never
//! serialized: a module loaded from a cache entry starts with none.
//!
//! Resolving a type from its key alone builds the module's key index on
//! first demand, through the module's index slot.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const type_key_engine = @import("type_key_engine.zig");
const can = @import("can");
const collections = @import("collections");
const types = @import("types");
const canonical = @import("canonical_names.zig");
const canonical_type_keys = @import("canonical_type_keys.zig");
const sealed_type_view = @import("sealed_type_view.zig");

const Allocator = std.mem.Allocator;
const ModuleEnv = can.ModuleEnv;
const Var = types.Var;
const TypeKeyInfo = canonical_type_keys.TypeKeyInfo;
const CheckedTypeId = @import("checked_ids.zig").CheckedTypeId;

/// One variable's word: zero until its key is computed, then one more than
/// the key's row, so the column can start on fresh zero pages.
const KeyRowSlot = struct {
    word: std.atomic.Value(u32) = .init(0),

    fn row(self: *const KeyRowSlot) ?u32 {
        const word = self.word.load(.acquire);
        return if (word == 0) null else word - 1;
    }

    fn publish(self: *KeyRowSlot, row_: u32) void {
        self.word.store(row_ + 1, .release);
    }
};

/// The computed keys, in the order they were computed. Rows are appended
/// under the writer lock and never move, so a consumer that read a row's
/// number from a variable's word reads the row itself without a lock.
const KeyRows = struct {
    /// Rows in the first chunk; each later chunk holds twice the one before.
    const first_chunk_rows = 64;
    /// Enough chunks for a key of every variable a `u32` can name.
    const chunk_count = 27;

    chunks: [chunk_count]?[*]TypeKeyInfo = @splat(null),
    len: u32 = 0,

    const Place = struct { chunk: u5, offset: usize };

    fn place(row: u32) Place {
        const chunk: u5 = @intCast(std.math.log2_int(u32, row / first_chunk_rows + 1));
        return .{ .chunk = chunk, .offset = @intCast(row - (chunkRows(chunk) - first_chunk_rows)) };
    }

    fn chunkRows(chunk: u5) u64 {
        return @as(u64, first_chunk_rows) << chunk;
    }

    fn get(self: *const KeyRows, row: u32) TypeKeyInfo {
        const at = place(row);
        return self.chunks[at.chunk].?[at.offset]; // a published row's chunk was allocated before the row was
    }

    fn append(self: *KeyRows, allocator: Allocator, info: TypeKeyInfo) Allocator.Error!u32 {
        const row = self.len;
        const at = place(row);
        if (self.chunks[at.chunk] == null) {
            const rows = std.math.cast(usize, chunkRows(at.chunk)) orelse return error.OutOfMemory;
            self.chunks[at.chunk] = (try allocator.alloc(TypeKeyInfo, rows)).ptr;
        }
        self.chunks[at.chunk].?[at.offset] = info; // allocated above when it was absent
        self.len = row + 1;
        return row;
    }

    fn deinit(self: *KeyRows, allocator: Allocator) void {
        for (self.chunks, 0..) |chunk, index| {
            const rows = chunk orelse break;
            allocator.free(rows[0..@intCast(chunkRows(@intCast(index)))]);
        }
    }

    fn allocatedBytes(self: *const KeyRows) usize {
        var bytes: usize = 0;
        for (self.chunks, 0..) |chunk, index| {
            if (chunk == null) break;
            bytes += @as(usize, @intCast(chunkRows(@intCast(index)))) * @sizeOf(TypeKeyInfo);
        }
        return bytes;
    }
};

const KeyIndex = std.AutoHashMapUnmanaged([32]u8, Var);

/// A canonical id memo in one atomic word. Zero is the empty slot, so the
/// column can start on fresh zero pages, and an id `n` is stored as `n + 1`.
/// An id whose `n + 1` overflows has no stored form: it is left unmemoized,
/// so its readers compute the same immutable answer each time.
pub const CanonicalIdSlot = struct {
    word: std.atomic.Value(u32) = .init(0),

    pub fn get(self: *const CanonicalIdSlot) ?CheckedTypeId {
        const word = self.word.load(.acquire);
        if (word == 0) return null;
        return @fromBackingInt(word - 1);
    }

    /// Concurrent publishers must publish the same immutable answer.
    pub fn put(self: *CanonicalIdSlot, id: CheckedTypeId) void {
        const stored = std.math.add(u32, @backingInt(id), 1) catch return;
        self.word.store(stored, .release);
    }
};

/// The keys of one module's sealed source types.
pub const SealedTypeKeys = struct {
    allocator: Allocator,
    io: std.Io,
    env: *const ModuleEnv,
    /// The row of each variable's key in `rows`.
    row_slots: collections.zeroed_pages.SparseSlice(KeyRowSlot),
    /// Appended to under `writer_mutex`.
    rows: KeyRows = .{},
    index: collections.OnceSlot(*KeyIndex, .sealed_type_key_index) = .empty,
    writer_mutex: std.Io.Mutex = .init,
    writer: ?canonical_type_keys.TypeWriter = null,
    /// Canonical ids of settled source types, recorded on first request.
    canonical: collections.zeroed_pages.SparseSlice(CanonicalIdSlot),

    /// The keys of `env`'s sealed store, none computed yet. `allocator` must be safe to use
    /// from every thread that reads the module's types.
    pub fn create(allocator: Allocator, io: std.Io, env: *const ModuleEnv) Allocator.Error!*SealedTypeKeys {
        const keys = try allocator.create(SealedTypeKeys);
        errdefer allocator.destroy(keys);
        const var_count: usize = @intCast(env.types.len());
        var canonical_ids = try collections.zeroed_pages.SparseSlice(CanonicalIdSlot).init(allocator, var_count);
        errdefer canonical_ids.deinit(allocator);
        const row_slots = try collections.zeroed_pages.SparseSlice(KeyRowSlot).init(allocator, var_count);
        keys.* = .{ .allocator = allocator, .io = io, .env = env, .row_slots = row_slots, .canonical = canonical_ids };
        return keys;
    }

    pub fn destroy(self: *SealedTypeKeys) void {
        const allocator = self.allocator;
        self.rows.deinit(allocator);
        self.row_slots.deinit(allocator);
        if (self.index.peek()) |index| {
            index.deinit(allocator);
            allocator.destroy(index);
        }
        if (self.writer) |*writer| writer.deinit();
        self.canonical.deinit(allocator);
        allocator.destroy(self);
    }

    /// Free the key writer and the classes and keys it kept between
    /// requests. Computed keys stay in their rows; a later request starts a
    /// fresh writer.
    pub fn releaseWriter(self: *SealedTypeKeys) void {
        self.writer_mutex.lockUncancelable(self.io);
        defer self.writer_mutex.unlock(self.io);
        if (self.writer) |*writer| writer.deinit();
        self.writer = null;
    }

    /// A diagnostic snapshot of this unique source-key owner. No allocations,
    /// key computations or memo changes. Shared views print the same owner
    /// address: consumers deduplicate by (phase, owner). `row_slot_bytes` is
    /// the size of the word column, whose untouched pages are never resident;
    /// heap_requested_bytes leaves it out.
    pub fn traceMemory(self: *SealedTypeKeys, phase: []const u8) void {
        if (!base.dev_diagnostics.isSet(.trace_boxy_work)) return;
        self.writer_mutex.lockUncancelable(self.io);
        defer self.writer_mutex.unlock(self.io);
        const memory: canonical_type_keys.TypeWriter.KeyMemory = if (self.writer) |*writer| writer.retainedKeyMemory() else .{};
        const row_slot_bytes = self.row_slots.items.len * @sizeOf(KeyRowSlot);
        const row_bytes = self.rows.allocatedBytes();
        const index_bytes = if (self.index.peek()) |index| @sizeOf(KeyIndex) + type_key_engine.hashRetainedBytes([32]u8, Var, index.*) else @as(usize, 0);
        const persistent = memory.engine.persistent();
        const scratch = memory.engine.scratch + memory.adapter_scratch;
        const total = @sizeOf(SealedTypeKeys) + row_bytes + index_bytes + persistent + scratch + memory.owned_ranks;
        // These owners are shared by both strategies; memory observations are
        // not evidence that a compilation performed Boxy lowering.
        std.debug.print("type-key-memory: phase={s} owner={x} vars={d} keys={d} owner_bytes={d} row_slot_bytes={d} row_bytes={d} index_bytes={d} writer_present={d} descriptions_bytes={d} class_index_bytes={d} summaries_bytes={d} identity_maps_bytes={d} persistent_bytes={d} engine_scratch_bytes={d} adapter_scratch_bytes={d} scratch_bytes={d} owned_rank_bytes={d} heap_requested_bytes={d} nodes={d} classes={d} summaries={d} map_nodes={d} module={s}\n", .{
            phase,                             @intFromPtr(self),          self.row_slots.items.len,  self.rows.len,
            @sizeOf(SealedTypeKeys),           row_slot_bytes,             row_bytes,                 index_bytes,
            @intFromBool(self.writer != null), memory.engine.descriptions, memory.engine.class_index, memory.engine.summaries,
            memory.engine.identity_maps,       persistent,                 memory.engine.scratch,     memory.adapter_scratch,
            scratch,                           memory.owned_ranks,         total,                     memory.nodes,
            memory.classes,                    memory.summaries,           memory.map_nodes,          self.env.module_name,
        });
    }

    /// The key of `var_`, a checked representative of the module's sealed
    /// store, and the facts its encoding found.
    pub fn info(self: *SealedTypeKeys, var_: Var) Allocator.Error!TypeKeyInfo {
        const slot = &self.row_slots.items[@backingInt(var_)];
        if (slot.row()) |row| return self.rows.get(row);
        self.writer_mutex.lockUncancelable(self.io);
        defer self.writer_mutex.unlock(self.io);
        // Another consumer may have computed the key while this one waited.
        if (slot.row()) |row| return self.rows.get(row);
        if (self.writer == null) {
            self.writer = canonical_type_keys.TypeWriter.init(self.allocator, &self.env.types, self.env);
            self.writer.?.retainComposedKeys();
        }
        const result = try self.writer.?.fromVar(var_);
        slot.publish(try self.rows.append(self.allocator, result));
        return result;
    }

    /// The previously recorded canonical id of a settled source type.
    pub fn knownCanonical(self: *const SealedTypeKeys, var_: Var) ?CheckedTypeId {
        return self.canonical.items[@backingInt(var_)].get();
    }

    /// Record the canonical id selected from the immutable source key index.
    pub fn recordCanonical(self: *SealedTypeKeys, var_: Var, id: CheckedTypeId) void {
        self.canonical.items[@backingInt(var_)].put(id);
    }

    /// The lowest reached checked representative of `view`'s store whose key
    /// is `key`, if any, preferring one whose type reaches no quantified tag
    /// tail: its key is that of the closed type it renders as.
    pub fn varForKey(self: *SealedTypeKeys, view: sealed_type_view.SealedTypeView, key: canonical.CanonicalTypeKey) Allocator.Error!?Var {
        const index = try self.index.getOrCompute(self.io, Allocator.Error, IndexRequest{ .keys = self, .view = view }, IndexRequest.build);
        return index.get(key.bytes);
    }

    const IndexRequest = struct {
        keys: *SealedTypeKeys,
        view: sealed_type_view.SealedTypeView,

        fn build(request: IndexRequest) Allocator.Error!*KeyIndex {
            const keys = request.keys;
            const allocator = keys.allocator;
            const index = try allocator.create(KeyIndex);
            index.* = .empty;
            errdefer {
                index.deinit(allocator);
                allocator.destroy(index);
            }
            for (request.view.var_facts, 0..) |facts, raw| {
                if (!facts.reached) continue;
                const var_: Var = @fromBackingInt(@intCast(raw));
                if (request.view.representative(var_) != var_) continue;
                const entry = try index.getOrPut(allocator, (try keys.info(var_)).key.bytes);
                if (!entry.found_existing or
                    (request.view.reachesUncommittedTagTail(entry.value_ptr.*) and !facts.uncommitted_tag_tail)) entry.value_ptr.* = var_;
            }
            return index;
        }
    };
};

test "canonical id slots distinguish unknown from every encodable id" {
    for ([_]u32{ 0, 1 << 31, std.math.maxInt(u32) - 1 }) |raw| {
        var slot: CanonicalIdSlot = .{};
        try std.testing.expect(slot.get() == null);
        const id: CheckedTypeId = @fromBackingInt(raw);
        slot.put(id);
        try std.testing.expectEqual(id, slot.get().?);
    }
}

test "a canonical id slot leaves the unencodable largest id unmemoized" {
    var slot: CanonicalIdSlot = .{};
    slot.put(@fromBackingInt(std.math.maxInt(u32)));
    try std.testing.expect(slot.get() == null);
    slot.put(@fromBackingInt(7));
    slot.put(@fromBackingInt(std.math.maxInt(u32)));
    try std.testing.expectEqual(@as(CheckedTypeId, @fromBackingInt(7)), slot.get().?);
}

test "the zero word is an empty canonical id slot of four bytes" {
    try std.testing.expectEqual(@as(usize, 4), @sizeOf(CanonicalIdSlot));
    // One column below the small-table threshold and one on fresh zero pages.
    const page_backed_len = collections.zeroed_pages.small_table_bytes / @sizeOf(CanonicalIdSlot) + 1;
    for ([_]usize{ 8, page_backed_len }) |len| {
        var column = try collections.zeroed_pages.SparseSlice(CanonicalIdSlot).init(std.testing.allocator, len);
        defer column.deinit(std.testing.allocator);
        for (column.items) |*slot| try std.testing.expect(slot.get() == null);
    }
}

/// Solver-assigned representatives with keys to share, and a redirect, which
/// is reached but must not become an index entry.
const KeyTestStore = struct {
    const count = 197;
    const flex_index = 128;
    const first_reached = 63;
    env: ModuleEnv,
    vars: [count]Var,
    redirect: Var,
    facts: [count + 1]sealed_type_view.SealedVarFacts,

    fn init(allocator: Allocator) Allocator.Error!KeyTestStore {
        var env = try ModuleEnv.init(allocator, "");
        errdefer env.deinit();
        var vars: [count]Var = undefined;
        for (&vars, 0..) |*var_, index| {
            const content: types.Content = if (index == count - 1)
                .err
            else if (index == flex_index)
                .{ .flex = types.Flex.init() }
            else
                .{ .structure = .empty_record };
            var_.* = try env.types.freshFromContent(content);
        }
        const redirect = try env.types.freshRedirect(vars[first_reached + 1]);
        try env.types.canonicalizeAndSeal(env.getIdentStoreConst(), env.types.len(), &env);
        var facts: [count + 1]sealed_type_view.SealedVarFacts = @splat(.{});
        for ([_]Var{ vars[first_reached], vars[first_reached + 1], vars[count - 1], redirect }) |var_| {
            facts[@backingInt(var_)].reached = true;
        }
        return .{ .env = env, .vars = vars, .redirect = redirect, .facts = facts };
    }

    fn deinit(self: *KeyTestStore) void {
        self.env.deinit();
    }

    fn view(self: *const KeyTestStore) sealed_type_view.SealedTypeView {
        return .{ .env = &self.env, .names = &.{}, .origins = &.{}, .nominals = &.{}, .var_facts = &self.facts, .capabilities = &.{} };
    }

    fn freshInfo(self: *const KeyTestStore, var_: Var) Allocator.Error!TypeKeyInfo {
        return canonical_type_keys.fromVarInfo(std.testing.allocator, &self.env.types, &self.env, var_);
    }
};

test "key rows keep their values and addresses as the list grows" {
    const allocator = std.testing.allocator;
    var rows: KeyRows = .{};
    defer rows.deinit(allocator);
    const count = KeyRows.first_chunk_rows * 7 + 3;
    var first_address: ?*const TypeKeyInfo = null;
    for (0..count) |index| {
        var info: TypeKeyInfo = .{ .key = .{ .bytes = @splat(0) }, .contains_identity_variables = index % 2 == 0, .composable = index % 3 == 0 };
        std.mem.writeInt(u32, info.key.bytes[0..4], @intCast(index), .little);
        try std.testing.expectEqual(@as(u32, @intCast(index)), try rows.append(allocator, info));
        if (first_address == null) first_address = &rows.chunks[0].?[0];
    }
    try std.testing.expectEqual(first_address.?, &rows.chunks[0].?[0]);
    for (0..count) |index| {
        const info = rows.get(@intCast(index));
        try std.testing.expectEqual(@as(u32, @intCast(index)), std.mem.readInt(u32, info.key.bytes[0..4], .little));
        try std.testing.expectEqual(index % 2 == 0, info.contains_identity_variables);
        try std.testing.expectEqual(index % 3 == 0, info.composable);
    }
}

test "every row number has a place, and chunks meet without a gap" {
    var first: u64 = 0;
    for (0..KeyRows.chunk_count) |index| {
        const chunk: u5 = @intCast(index);
        const last = first + KeyRows.chunkRows(chunk) - 1;
        if (first > std.math.maxInt(u32)) return error.TestUnexpectedResult;
        try std.testing.expectEqual(KeyRows.Place{ .chunk = chunk, .offset = 0 }, KeyRows.place(@intCast(first)));
        if (last > std.math.maxInt(u32)) return try std.testing.expectEqual(KeyRows.chunk_count - 1, index);
        try std.testing.expectEqual(chunk, KeyRows.place(@intCast(last)).chunk);
        first = last + 1;
    }
    return error.TestUnexpectedResult;
}

test "computed keys match a fresh computation and are read again without allocating" {
    const allocator = std.testing.allocator;
    var fixture = try KeyTestStore.init(allocator);
    defer fixture.deinit();
    var failing = std.testing.FailingAllocator.init(allocator, .{});
    const keys = try SealedTypeKeys.create(failing.allocator(), std.testing.io, &fixture.env);
    defer keys.destroy();

    const requested = [_]Var{ fixture.vars[0], fixture.vars[KeyTestStore.first_reached], fixture.vars[KeyTestStore.flex_index], fixture.vars[KeyTestStore.count - 1] };
    for (requested) |var_| try std.testing.expectEqual(try fixture.freshInfo(var_), try keys.info(var_));
    // Rows are kept for the requested keys, not for the store's variables.
    try std.testing.expectEqual(@as(u32, requested.len), keys.rows.len);
    try std.testing.expectEqual(@as(usize, KeyRows.first_chunk_rows * @sizeOf(TypeKeyInfo)), keys.rows.allocatedBytes());

    failing.fail_index = failing.alloc_index;
    failing.resize_fail_index = failing.resize_index;
    for (requested) |var_| try std.testing.expectEqual(try fixture.freshInfo(var_), try keys.info(var_));
    keys.releaseWriter();
    for (requested) |var_| try std.testing.expectEqual(try fixture.freshInfo(var_), try keys.info(var_));
    try std.testing.expectEqual(@as(u32, requested.len), keys.rows.len);
}

test "consumers racing for the same keys compute each one once" {
    if (builtin.single_threaded) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    const thread_count = 8;
    var fixture = try KeyTestStore.init(allocator);
    defer fixture.deinit();
    const keys = try SealedTypeKeys.create(allocator, io, &fixture.env);
    defer keys.destroy();
    const Shared = struct {
        keys: *SealedTypeKeys,
        vars: []const Var,
        results: [thread_count][KeyTestStore.count]Allocator.Error!TypeKeyInfo = undefined,

        fn run(self: *@This(), thread: usize) void {
            // Half the consumers walk the variables backwards, so that they
            // meet the others on keys computed and being computed.
            for (0..self.vars.len) |step| {
                const at = if (thread % 2 == 0) step else self.vars.len - 1 - step;
                self.results[thread][at] = self.keys.info(self.vars[at]);
            }
        }
    };
    const shared = try allocator.create(Shared);
    defer allocator.destroy(shared);
    shared.* = .{ .keys = keys, .vars = &fixture.vars };
    {
        // Hold the writer while the consumers start, so that they contend.
        keys.writer_mutex.lockUncancelable(io);
        var threads: [thread_count]std.Thread = undefined;
        var started: usize = 0;
        defer for (threads[0..started]) |thread| thread.join();
        defer keys.writer_mutex.unlock(io);
        for (&threads, 0..) |*thread, index| {
            thread.* = try std.Thread.spawn(.{}, Shared.run, .{ shared, index });
            started += 1;
        }
    }
    for (fixture.vars, 0..) |var_, at| {
        const expected = try fixture.freshInfo(var_);
        for (&shared.results) |*results| try std.testing.expectEqual(expected, try results[at]);
    }
    try std.testing.expectEqual(@as(u32, KeyTestStore.count), keys.rows.len);
}

test "a key whose computation ran out of memory is computed by the next request" {
    const allocator = std.testing.allocator;
    var fixture = try KeyTestStore.init(allocator);
    defer fixture.deinit();
    var failing = std.testing.FailingAllocator.init(allocator, .{});
    const keys = try SealedTypeKeys.create(failing.allocator(), std.testing.io, &fixture.env);
    defer keys.destroy();
    const first = fixture.vars[0];
    const expected = try fixture.freshInfo(first);

    failing.fail_index = failing.alloc_index;
    failing.resize_fail_index = failing.resize_index;
    try std.testing.expectError(error.OutOfMemory, keys.info(first));
    try std.testing.expectEqual(@as(u32, 0), keys.rows.len);
    failing.fail_index = std.math.maxInt(usize);
    failing.resize_fail_index = std.math.maxInt(usize);
    try std.testing.expectEqual(expected, try keys.info(first));
    try std.testing.expectEqual(expected, try keys.info(fixture.vars[KeyTestStore.first_reached + 1]));

    failing.fail_index = failing.alloc_index;
    try std.testing.expectError(error.OutOfMemory, keys.varForKey(fixture.view(), expected.key));
    try std.testing.expect(keys.index.peek() == null);
    failing.fail_index = std.math.maxInt(usize);
    try std.testing.expectEqual(@as(?Var, fixture.vars[KeyTestStore.first_reached]), try keys.varForKey(fixture.view(), expected.key));
}

fn allocationFailureCase(allocator: Allocator, fixture: *const KeyTestStore, expected: TypeKeyInfo) (Allocator.Error || error{ TestUnexpectedResult, TestExpectedEqual })!void {
    const keys = try SealedTypeKeys.create(allocator, std.testing.io, &fixture.env);
    defer keys.destroy();
    try std.testing.expectEqual(expected, try keys.info(fixture.vars[0]));
    const view = fixture.view();
    // The first computed root is unreached. The index must choose the
    // lowest reached representative, even when a later one was keyed first.
    try std.testing.expectEqual(expected, try keys.info(fixture.vars[KeyTestStore.first_reached + 1]));
    try std.testing.expectEqual(@as(?Var, fixture.vars[KeyTestStore.first_reached]), try keys.varForKey(view, expected.key));
    const error_info = try keys.info(fixture.vars[KeyTestStore.count - 1]);
    try std.testing.expectEqual(@as(?Var, fixture.vars[KeyTestStore.count - 1]), try keys.varForKey(view, error_info.key));
    try std.testing.expectEqual(@as(?Var, null), try keys.varForKey(view, .{ .bytes = @splat(0xff) }));
    try std.testing.expectEqual(fixture.vars[KeyTestStore.first_reached + 1], view.representative(fixture.redirect));
    try std.testing.expectEqual(@as(u32, 2), keys.index.peek().?.count());
    try std.testing.expect(keys.row_slots.items[@backingInt(fixture.redirect)].row() == null);
}

test "computing and indexing keys releases everything after any allocation failure" {
    var fixture = try KeyTestStore.init(std.testing.allocator);
    defer fixture.deinit();
    const expected = try fixture.freshInfo(fixture.vars[0]);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, allocationFailureCase, .{ &fixture, expected });
}
