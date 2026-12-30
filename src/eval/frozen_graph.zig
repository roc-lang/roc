//! The readonly node graph a frozen root is written into: symbol-addressed
//! byte nodes, the data relocations between them, shared allocation
//! reservations, and the final conversion into owned static-data exports.
//!
//! `native_root_export.zig` fills a graph by reading an evaluated value from
//! memory; `frozen_root_transcode.zig` fills one by reading another program's
//! frozen exports. Both write through this one target-width encoding.

const std = @import("std");
const compilerInvariant = @import("base").invariant;
const base_target = @import("base").target;
const SourceDigest = @import("base").SourceDigest;
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");
const static_data = @import("static_data");
const Allocator = std.mem.Allocator;
const Program = lir.Program;
const SymbolId = static_data.StaticDataSymbolId;

/// A byte position inside one node of the graph.
pub const Destination = struct {
    symbol: SymbolId,
    offset: usize = 0,

    /// The position `amount` bytes further into the same node.
    pub fn offsetBy(self: Destination, amount: usize) Destination {
        return .{ .symbol = self.symbol, .offset = self.offset + amount };
    }
};

/// One readonly data symbol being built. `name` and `bytes` are allocated
/// by the graph's `output` allocator and become the export's own slices.
pub const Node = struct {
    name: []const u8,
    bytes: []u8,
    alignment: u32,
    relocations: std.ArrayList(static_data.StaticDataRelocation) = .empty,
};

/// A graph for the root of `slot` in `program`. `AllocationKey` identifies a
/// source allocation together with the typed view it is frozen at, so a
/// shared or recursive allocation is written once; it declares `isErased`,
/// whether the allocation is an erased callable's.
///
/// Every data allocation the root reaches lies in one block node behind its
/// static header, so the graph has a node count independent of how many
/// allocations the value holds, as a stored image does (design.md "Stored
/// Images"). An erased callable's allocation is a node of its own: an
/// in-process consumer reserves inline context after each callable node
/// (`StaticDataImage.Options.callable_extra_bytes`).
pub fn Graph(comptime AllocationKey: type) type {
    return struct {
        const Self = @This();

        /// Scratch for building the graph, released by the caller.
        allocator: Allocator,
        /// Owner of every node's name and bytes, which `finish` hands to
        /// the exports; `deinit` frees them when the graph never finishes.
        output: Allocator,
        program: *const Program.Result,
        slot: lir.LIR.StaticDataId,
        nodes: std.ArrayList(Node) = .empty,
        allocations: std.AutoHashMapUnmanaged(AllocationKey, Destination) = .empty,
        /// The node holding every data allocation, once one is reserved;
        /// its bytes are `block` until `finish`.
        block_symbol: ?SymbolId = null,
        /// The bytes of the block node, owned by `output`.
        block: std.ArrayList(u8) = .empty,
        finished: bool = false,

        /// Free the node names and bytes `finish` did not hand out.
        pub fn deinit(self: *Self) void {
            if (self.finished) return;
            for (self.nodes.items) |built| {
                self.output.free(built.name);
                self.output.free(built.bytes);
            }
            self.block.deinit(self.output);
        }

        /// The target pointer width in bytes.
        pub fn word(self: *const Self) usize {
            return self.program.layouts.targetUsize().size();
        }

        /// The target size of `idx`.
        pub fn size(self: *const Self, idx: layout.Idx) usize {
            return self.program.layouts.layoutSize(self.program.layouts.getLayout(idx));
        }

        /// The target alignment of `idx`.
        pub fn alignment(self: *const Self, idx: layout.Idx) u32 {
            return @intCast(self.program.layouts.getLayout(idx).alignment(self.program.layouts.targetUsize()).toByteUnits());
        }

        /// The pointer width the graph's destinations are at: the program's.
        pub fn width(self: *const Self) base_target.TargetUsize {
            return self.program.layouts.targetUsize();
        }

        /// Append a zeroed node named `name`, which `output` allocated and
        /// the graph owns from here on, including when this fails.
        pub fn addNode(self: *Self, name: []const u8, byte_count: usize, alignment_: u32) Allocator.Error!SymbolId {
            errdefer self.output.free(name);
            // A node the target's address space cannot hold cannot exist there.
            if (self.word() == 4 and std.math.cast(u32, byte_count) == null) return error.OutOfMemory;
            const node_bytes = try self.output.alloc(u8, byte_count);
            errdefer self.output.free(node_bytes);
            @memset(node_bytes, 0);
            const symbol: SymbolId = @fromBackingInt(@intCast(self.nodes.items.len));
            try self.nodes.append(self.allocator, .{ .name = name, .bytes = node_bytes, .alignment = alignment_ });
            return symbol;
        }

        fn addChildNode(self: *Self, byte_count: usize, alignment_: u32) Allocator.Error!SymbolId {
            const name = try Program.staticDataNodeSymbolName(self.output, @backingInt(self.slot), @intCast(self.nodes.items.len));
            return self.addNode(name, byte_count, alignment_);
        }

        /// The node `dest` lies in.
        pub fn node(self: *Self, dest: Destination) *Node {
            return &self.nodes.items[@backingInt(dest.symbol)];
        }

        /// The `count` bytes at `dest`, valid until the next allocation is
        /// reserved.
        pub fn bytes(self: *Self, dest: Destination, count: usize) []u8 {
            const node_bytes = if (self.block_symbol != null and dest.symbol == self.block_symbol.?) self.block.items else self.node(dest).bytes;
            return node_bytes[dest.offset..][0..count];
        }

        /// Write one target-width little-endian word at `dest`. A value the
        /// target's word cannot hold, such as a length a 64-bit evaluation
        /// produced for a 32-bit target, is past what that target can address.
        pub fn writeWord(self: *Self, dest: Destination, value: u64) Allocator.Error!void {
            switch (self.word()) {
                4 => std.mem.writeInt(u32, self.bytes(dest, 4)[0..4], std.math.cast(u32, value) orelse return error.OutOfMemory, .little),
                8 => std.mem.writeInt(u64, self.bytes(dest, 8)[0..8], value, .little),
                else => invariant("unsupported target pointer width"),
            }
        }

        /// Make the word at `dest` point at `target`.
        pub fn relocate(self: *Self, dest: Destination, target: Destination) Allocator.Error!void {
            // Zero pointer bytes explicitly; only the relocation gives them meaning.
            try self.writeWord(dest, 0);
            try self.node(dest).relocations.append(self.allocator, .{
                .offset = dest.offset,
                .target_symbol_name = self.node(target).name,
                .target = .{ .data_symbol = target.symbol },
                .addend = @intCast(target.offset),
            });
        }

        /// The payload position of the allocation `key` names, reserving a
        /// fresh node behind its header the first time it is seen.
        pub fn reserveAllocation(self: *Self, key: AllocationKey, byte_count: usize, alignment_: u32, contains_refcounted: bool, element_count: ?usize) Allocator.Error!struct { dest: Destination, fresh: bool } {
            const entry = try self.allocations.getOrPut(self.allocator, key);
            if (entry.found_existing) return .{ .dest = entry.value_ptr.*, .fresh = false };
            errdefer _ = self.allocations.remove(key);
            const header_size: usize = (if (contains_refcounted) @as(usize, 2) else 1) * self.word();
            const payload_offset = std.mem.alignForward(usize, header_size, alignment_);
            const allocation_size = std.math.add(usize, payload_offset, byte_count) catch return error.OutOfMemory;
            const allocation_alignment: u32 = @intCast(@max(alignment_, self.word()));
            const start: Destination = if (key.isErased())
                .{ .symbol = try self.addChildNode(allocation_size, allocation_alignment) }
            else
                try self.extendBlock(allocation_size, allocation_alignment);
            const dest = start.offsetBy(payload_offset);
            // A zero RC header is the runtime's immutable/static allocation marker.
            if (contains_refcounted) try self.writeWord(.{ .symbol = dest.symbol, .offset = dest.offset - 2 * self.word() }, element_count orelse 0);
            entry.value_ptr.* = dest;
            return .{ .dest = dest, .fresh = true };
        }

        /// Reserve `byte_count` zeroed bytes at `alignment_` at the end of
        /// the block node, adding the node on first use.
        fn extendBlock(self: *Self, byte_count: usize, alignment_: u32) Allocator.Error!Destination {
            const symbol = self.block_symbol orelse symbol: {
                const symbol = try self.addChildNode(0, alignment_);
                self.block_symbol = symbol;
                break :symbol symbol;
            };
            const block_node = self.node(.{ .symbol = symbol });
            block_node.alignment = @max(block_node.alignment, alignment_);
            const start = std.mem.alignForward(usize, self.block.items.len, alignment_);
            const end = std.math.add(usize, start, byte_count) catch return error.OutOfMemory;
            // A node the target's address space cannot hold cannot exist there.
            if (self.word() == 4 and std.math.cast(u32, end) == null) return error.OutOfMemory;
            try self.block.appendNTimes(self.output, 0, end - self.block.items.len);
            return .{ .symbol = symbol, .offset = start };
        }

        /// Hand the graph to exports owned by `output`: each export takes
        /// its node's name and bytes. The first export is the requested slot.
        pub fn finish(self: *Self) Allocator.Error![]static_data.StaticDataExport {
            const allocator = self.output;
            if (self.block_symbol) |symbol| {
                const block_node = self.node(.{ .symbol = symbol });
                allocator.free(block_node.bytes);
                block_node.bytes = &.{};
                block_node.bytes = try self.block.toOwnedSlice(allocator);
            }
            const exports = try allocator.alloc(static_data.StaticDataExport, self.nodes.items.len);
            var done: usize = 0;
            errdefer {
                for (exports[0..done]) |export_| {
                    for (export_.relocations) |relocation| {
                        if (relocation.owns_target_symbol_name) allocator.free(relocation.target_symbol_name);
                    }
                    allocator.free(export_.relocations);
                }
                allocator.free(exports);
            }
            for (self.nodes.items, exports, 0..) |source, *dest, index| {
                const relocations = try allocator.dupe(static_data.StaticDataRelocation, source.relocations.items);
                errdefer allocator.free(relocations);
                // All names are assigned in a separate pass once every symbol exists.
                for (relocations) |*relocation| relocation.owns_target_symbol_name = false;
                dest.* = .{
                    .symbol_name = source.name,
                    .value_id = if (index == 0) self.slot else null,
                    .bytes = source.bytes,
                    .alignment = source.alignment,
                    .is_global = false,
                    .is_exported = false,
                    .relocations = relocations,
                };
                done += 1;
            }
            for (exports) |*export_| {
                const relocations: []static_data.StaticDataRelocation = @constCast(export_.relocations);
                for (relocations) |*relocation| {
                    switch (relocation.target) {
                        .data_symbol => |symbol| relocation.target_symbol_name = exports[@backingInt(symbol)].symbol_name,
                        .named => {
                            relocation.target_symbol_name = try allocator.dupe(u8, relocation.target_symbol_name);
                            relocation.owns_target_symbol_name = true;
                        },
                    }
                }
            }
            self.finished = true;
            return exports;
        }
    };
}

/// A frozen root written as one block, the stored image of a value that is
/// data alone (`check.ConstStore.ConstImage`): the root value at offset 0,
/// then each allocation it reaches behind its static header, and a list of
/// the words that point into the block, each holding the block offset it
/// points at. It has `Graph`'s interface, with every destination in the one
/// block, so the root freezer writes either form.
///
/// `AllocationKey` declares `hash`, the hash of a key.
pub fn ImageGraph(comptime AllocationKey: type) type {
    return struct {
        const Self = @This();
        /// An image holds no function, so the freezer never reaches the
        /// parts of its plans that name code.
        pub const is_image = true;

        /// The symbol of the root's destinations. An image is one block,
        /// which its destinations address by offset; each other destination
        /// names the allocation it lies in as its symbol, its index in
        /// `segments`, so a pointer word's target names its allocation.
        const root_symbol: SymbolId = @fromBackingInt(std.math.maxInt(u32));

        /// Scratch for the allocation table and the result.
        allocator: Allocator,
        program: *const Program.Result,
        block: std.ArrayList(u8) = .empty,
        pointers: std.ArrayList(u32) = .empty,
        /// The symbol of the target of each of `pointers`: the index of the
        /// allocation whose payload the word points at, or the root's. Empty
        /// once `finish` lays the allocations out again.
        pointer_targets: std.ArrayList(SymbolId) = .empty,
        /// The allocation each key names, by its index in `segments`, behind
        /// part of the key's hash (`AllocationEntry`).
        allocations: std.HashMapUnmanaged(AllocationEntry, void, AllocationIndex, std.hash_map.default_max_load_percentage) = .empty,
        /// The key of each allocation, in block order.
        allocation_keys: std.ArrayList(AllocationKey) = .empty,
        alignment_: u32 = 1,
        /// The allocations after the root, in block order.
        segments: std.ArrayList(Segment) = .empty,
        files: std.ArrayList(SourceDigest.Range) = .empty,
        /// Set only while copying a stored image through its plan. Evaluated
        /// memory has no file provenance.
        source_image: ?struct { base: usize, image: @import("check").ConstStore.ConstImageView } = null,

        /// An allocation of the block, from the first byte of its header at
        /// `start`, at `alignment`; `payload` is its first payload byte, what
        /// a pointer word holds. Block offsets are 32-bit (`extend`).
        const Segment = struct { start: u32, end: u32, alignment: u32, payload: u32 };

        /// An allocation of the table: the high half of its key's hash, by
        /// which the table grows without reading the keys, and its index.
        const AllocationEntry = packed struct(u64) { index: u32, hash: u32 };

        /// Hashes an allocation of the table by the part of its key's hash
        /// it holds.
        const AllocationIndex = struct {
            pub fn hash(_: AllocationIndex, entry: AllocationEntry) u64 {
                return spread(entry.hash);
            }

            pub fn eql(_: AllocationIndex, a: AllocationEntry, b: AllocationEntry) bool {
                return a.index == b.index;
            }
        };

        /// Finds an allocation of the table by its key.
        const KeyLookup = struct {
            keys: []const AllocationKey,
            key_hash: u32,

            pub fn hash(self: KeyLookup, _: AllocationKey) u64 {
                return spread(self.key_hash);
            }

            pub fn eql(self: KeyLookup, key: AllocationKey, entry: AllocationEntry) bool {
                return entry.hash == self.key_hash and std.meta.eql(key, self.keys[entry.index]);
            }
        };

        fn spread(key_hash: u32) u64 {
            return @as(u64, key_hash) *% 0x9E3779B97F4A7C15;
        }

        pub fn deinit(self: *Self) void {
            self.block.deinit(self.allocator);
            self.pointers.deinit(self.allocator);
            self.pointer_targets.deinit(self.allocator);
            self.allocations.deinit(self.allocator);
            self.allocation_keys.deinit(self.allocator);
            self.segments.deinit(self.allocator);
            self.files.deinit(self.allocator);
        }

        /// Images are at the 64-bit layout, whatever the evaluation's
        /// width.
        pub fn word(_: *const Self) usize {
            return 8;
        }

        pub fn width(_: *const Self) base_target.TargetUsize {
            return .u64;
        }

        /// The discriminant of the tag the value of layout `idx` at the start
        /// of `image` holds; none for a layout that is not a tag union.
        pub fn rootDiscriminant(self: *const Self, idx: layout.Idx, image: []const u8) collections.OptionalU32 {
            const layouts = &self.program.layouts;
            const physical = layouts.getLayout(idx);
            if (physical.tag != .tag_union) return .none;
            return .some(layouts.getTagUnionData(physical.getTagUnion().idx).readDiscriminant(image.ptr, self.width()));
        }

        pub fn size(self: *const Self, idx: layout.Idx) usize {
            return self.program.layouts.sizeAt(self.program.layouts.getLayout(idx), .u64);
        }

        pub fn alignment(self: *const Self, idx: layout.Idx) u32 {
            return @intCast(self.program.layouts.getLayout(idx).alignment(.u64).toByteUnits());
        }

        /// Reserve `byte_count` zeroed bytes at `alignment_` at the end of
        /// the block and return their offset.
        fn extend(self: *Self, byte_count: usize, alignment_: u32) Allocator.Error!usize {
            const start = std.mem.alignForward(usize, self.block.items.len, alignment_);
            const end = std.math.add(usize, start, byte_count) catch return error.OutOfMemory;
            // Pointer words and pointer-list entries are 32-bit block offsets.
            if (end > std.math.maxInt(u32)) return error.OutOfMemory;
            try self.block.appendNTimes(self.allocator, 0, end - self.block.items.len);
            self.alignment_ = @max(self.alignment_, alignment_);
            return start;
        }

        /// Start the block with the root value's `byte_count` bytes.
        pub fn root(self: *Self, byte_count: usize, alignment_: u32) Allocator.Error!Destination {
            if (self.block.items.len != 0) invariant("an image's root was reserved twice");
            _ = try self.extend(byte_count, alignment_);
            return .{ .symbol = root_symbol };
        }

        pub fn bytes(self: *Self, dest: Destination, count: usize) []u8 {
            return self.block.items[dest.offset..][0..count];
        }

        pub fn writeWord(self: *Self, dest: Destination, value: u64) Allocator.Error!void {
            std.mem.writeInt(u64, self.bytes(dest, 8)[0..8], value, .little);
        }

        /// Make the word at `dest` point at `target`: it holds the block
        /// offset of `target`, and the pointer list names it.
        pub fn relocate(self: *Self, dest: Destination, target: Destination) Allocator.Error!void {
            if (target.symbol != root_symbol and self.segments.items[@backingInt(target.symbol)].payload != target.offset) invariant("an image pointer did not point at its allocation's payload");
            try self.writeWord(dest, target.offset);
            try self.pointers.append(self.allocator, @intCast(dest.offset));
            try self.pointer_targets.append(self.allocator, target.symbol);
        }

        pub fn reserveAllocation(self: *Self, key: AllocationKey, byte_count: usize, alignment_: u32, contains_refcounted: bool, element_count: ?usize) Allocator.Error!struct { dest: Destination, fresh: bool } {
            const key_hash: u32 = @truncate(key.hash() >> 32);
            const entry = try self.allocations.getOrPutContextAdapted(self.allocator, key, KeyLookup{ .keys = self.allocation_keys.items, .key_hash = key_hash }, AllocationIndex{});
            if (entry.found_existing) {
                const index = entry.key_ptr.index;
                return .{ .dest = .{ .symbol = @fromBackingInt(index), .offset = self.segments.items[index].payload }, .fresh = false };
            }
            const index = std.math.cast(u32, self.segments.items.len) orelse {
                self.allocations.removeByPtr(entry.key_ptr);
                return error.OutOfMemory;
            };
            entry.key_ptr.* = .{ .index = index, .hash = key_hash };
            errdefer self.allocations.removeByPtr(entry.key_ptr);
            try self.allocation_keys.append(self.allocator, key);
            errdefer _ = self.allocation_keys.pop();
            const header_size: usize = (if (contains_refcounted) @as(usize, 2) else 1) * self.word();
            const payload_offset = std.mem.alignForward(usize, header_size, alignment_);
            const start = try self.extend(std.math.add(usize, payload_offset, byte_count) catch return error.OutOfMemory, @intCast(@max(alignment_, self.word())));
            const symbol: SymbolId = @fromBackingInt(index);
            const dest = Destination{ .symbol = symbol, .offset = start + payload_offset };
            // A zero RC header is the runtime's immutable/static allocation
            // marker; `extend` zeroed it.
            if (contains_refcounted) try self.writeWord(.{ .symbol = symbol, .offset = dest.offset - 2 * self.word() }, element_count orelse 0);
            // `extend` keeps every block offset 32-bit.
            try self.segments.append(self.allocator, .{ .start = @intCast(start), .end = @intCast(start + payload_offset + byte_count), .alignment = @intCast(@max(alignment_, self.word())), .payload = @intCast(dest.offset) });
            return .{ .dest = dest, .fresh = true };
        }

        /// A finished image: the block, its pointer words in ascending
        /// order, and its alignment, all owned by the graph.
        pub const Result = struct { bytes: []const u8, pointers: []const u32, alignment: u32, files: []const SourceDigest.Range };

        pub fn recordFile(self: *Self, dest: Destination, len: usize, digest: SourceDigest) Allocator.Error!void {
            if (len != 0) try self.files.append(self.allocator, .{ .offset = @intCast(dest.offset), .len = @intCast(len), .digest = digest.bytes });
        }

        pub fn copyFile(self: *Self, address: usize, dest: Destination, len: usize) Allocator.Error!void {
            const source = self.source_image orelse return;
            if (len == 0) return;
            if (source.image.fileAt(@intCast(address - source.base), len)) |digest| try self.recordFile(dest, len, digest);
        }

        fn fileLessThan(_: void, a: SourceDigest.Range, b: SourceDigest.Range) bool {
            return a.offset < b.offset;
        }

        pub fn finish(self: *Self) Allocator.Error!Result {
            // Every allocation is reserved.
            self.allocations.deinit(self.allocator);
            self.allocations = .empty;
            self.allocation_keys.deinit(self.allocator);
            self.allocation_keys = .empty;
            try self.sortPointers();
            try self.mergeEqualAllocations();
            std.mem.sortUnstable(SourceDigest.Range, self.files.items, {}, fileLessThan);
            var unique: usize = 0;
            for (self.files.items) |file| {
                if (unique != 0 and self.files.items[unique - 1].offset == file.offset) {
                    std.debug.assert(std.meta.eql(self.files.items[unique - 1], file));
                    continue;
                }
                self.files.items[unique] = file;
                unique += 1;
            }
            self.files.shrinkRetainingCapacity(unique);
            return .{ .bytes = self.block.items, .pointers = self.pointers.items, .alignment = self.alignment_, .files = self.files.items };
        }

        /// Sort the pointer words, each with its target.
        fn sortPointers(self: *Self) Allocator.Error!void {
            const pairs = try self.allocator.alloc(u64, self.pointers.items.len);
            defer self.allocator.free(pairs);
            for (pairs, self.pointers.items, self.pointer_targets.items) |*pair, at, target| pair.* = (@as(u64, at) << 32) | @backingInt(target);
            std.mem.sortUnstable(u64, pairs, {}, std.sort.asc(u64));
            for (pairs, self.pointers.items, self.pointer_targets.items) |pair, *at, *target| {
                at.* = @intCast(pair >> 32);
                target.* = @fromBackingInt(@as(u32, @truncate(pair)));
            }
        }

        /// Make allocations of equal content one, and put them in one order:
        /// an evaluation reads equal immutable data (two equal literals) from
        /// one static allocation, which its image holds once, so an image
        /// holds each content once, whichever producer wrote it, and in the
        /// order a breadth-first walk from the root reaches it, whichever
        /// order its producer visited it in. Two allocations are equal when
        /// their bytes are, with each pointer word naming an allocation of
        /// equal content; the first in block order is kept, and every pointer
        /// to another points to it.
        fn mergeEqualAllocations(self: *Self) Allocator.Error!void {
            const segments = self.segments.items;
            if (segments.len < 2) return;
            const gpa = self.allocator;

            // Each holder's run of the sorted pointer words: the root's is
            // `[0, holders[0])`, and segment `i`'s `[holders[i], holders[i + 1])`.
            const holders = try gpa.alloc(u32, segments.len + 1);
            defer gpa.free(holders);
            var next_pointer: usize = 0;
            for (segments, 0..) |segment, index| {
                while (next_pointer < self.pointers.items.len and self.pointers.items[next_pointer] < segment.start) next_pointer += 1;
                holders[index] = @intCast(next_pointer);
            }
            holders[segments.len] = @intCast(self.pointers.items.len);

            // Each segment's class of equal content, its children's first:
            // a value's allocations reach one another acyclically.
            const unassigned = std.math.maxInt(u32);
            const class = try gpa.alloc(u32, segments.len);
            defer gpa.free(class);
            @memset(class, unassigned);
            var class_first: std.ArrayList(u32) = .empty;
            defer class_first.deinit(gpa);
            try class_first.ensureTotalCapacityPrecise(gpa, segments.len);
            // The first segment of each class, keyed by its content
            // (`SegmentContent`), which is read in place.
            var classes: std.HashMapUnmanaged(u32, void, SegmentContent, std.hash_map.default_max_load_percentage) = .empty;
            defer classes.deinit(gpa);
            const content: SegmentContent = .{ .graph = self, .holders = holders, .class = class };
            try classes.ensureTotalCapacityContext(gpa, @intCast(segments.len), content);
            var stack: std.ArrayList(u32) = .empty;
            defer stack.deinit(gpa);
            for (0..segments.len) |first| {
                if (class[first] != unassigned) continue;
                try stack.append(gpa, @intCast(first));
                while (stack.items.len != 0) {
                    const index = stack.items[stack.items.len - 1];
                    if (class[index] != unassigned) {
                        _ = stack.pop();
                        continue;
                    }
                    var waiting = false;
                    for (self.pointer_targets.items[holders[index]..holders[index + 1]]) |target| {
                        if (target == root_symbol) continue;
                        const child = @backingInt(target);
                        if (class[child] != unassigned) continue;
                        try stack.append(gpa, child);
                        waiting = true;
                    }
                    if (waiting) continue;
                    _ = stack.pop();
                    const entry = classes.getOrPutAssumeCapacityContext(index, content);
                    if (entry.found_existing) {
                        class[index] = class[entry.key_ptr.*];
                        class_first.items[class[index]] = @min(class_first.items[class[index]], index);
                    } else {
                        class[index] = @intCast(class_first.items.len);
                        class_first.appendAssumeCapacity(index);
                    }
                }
            }
            const kept = try gpa.alloc(bool, segments.len);
            defer gpa.free(kept);
            for (kept, 0..) |*keep, index| keep.* = class_first.items[class[index]] == index;

            // The kept allocations in the order a breadth-first walk from the
            // root reaches them, each one's pointer words in block order: one
            // order for one value, whichever order its producer visited it in.
            var order: std.ArrayList(u32) = .empty;
            defer order.deinit(gpa);
            try order.ensureTotalCapacityPrecise(gpa, segments.len);
            const placed = try gpa.alloc(bool, segments.len);
            defer gpa.free(placed);
            @memset(placed, false);
            appendReached(self.pointer_targets.items[0..holders[0]], class, class_first.items, placed, &order);
            var next: usize = 0;
            while (next < order.items.len) : (next += 1) {
                const index = order.items[next];
                appendReached(self.pointer_targets.items[holders[index]..holders[index + 1]], class, class_first.items, placed, &order);
            }
            var in_place = order.items.len == segments.len;
            for (order.items, 0..) |index, position| {
                if (index != position) in_place = false;
            }
            if (in_place) return;

            // Lay the kept allocations out again, after the root, in that
            // order; a merged one moves to its kept equal.
            const new_start = try gpa.alloc(u32, segments.len);
            defer gpa.free(new_start);
            // The kept allocations, each aligned as it was, fit in the
            // block's own length but for the padding a new neighbour needs.
            var block: std.ArrayList(u8) = .empty;
            errdefer block.deinit(gpa);
            try block.ensureTotalCapacityPrecise(gpa, self.block.items.len);
            try block.appendSlice(gpa, self.block.items[0..segments[0].start]);
            for (order.items) |index| {
                const segment = segments[index];
                const start = std.mem.alignForward(usize, block.items.len, segment.alignment);
                new_start[index] = @intCast(start);
                try block.appendNTimes(gpa, 0, start - block.items.len);
                try block.appendSlice(gpa, self.block.items[segment.start..segment.end]);
            }
            for (kept, 0..) |keep, index| {
                if (!keep) new_start[index] = new_start[class_first.items[class[index]]];
            }
            // The pointer words of the root and then of each placed
            // allocation, in the new block order, so ascending. A target in
            // the root stays where it is, and a target allocation's payload
            // moves with it (a zero-byte allocation's payload is its end,
            // which no range lookup by start attributes to it).
            var pointers: std.ArrayList(u32) = .empty;
            errdefer pointers.deinit(gpa);
            try pointers.ensureTotalCapacity(gpa, self.pointers.items.len);
            for (0..order.items.len + 1) |position| {
                const holder: ?u32 = if (position == 0) null else order.items[position - 1];
                const run_start = if (holder) |index| holders[index] else 0;
                const run_end = if (holder) |index| holders[index + 1] else holders[0];
                for (self.pointers.items[run_start..run_end], self.pointer_targets.items[run_start..run_end]) |at, target| {
                    const moved_at = if (holder) |index| new_start[index] + (at - segments[index].start) else at;
                    const moved_target = if (target == root_symbol)
                        self.pointerTarget(at)
                    else
                        new_start[@backingInt(target)] + (segments[@backingInt(target)].payload - segments[@backingInt(target)].start);
                    std.mem.writeInt(u64, block.items[moved_at..][0..8], moved_target, .little);
                    pointers.appendAssumeCapacity(@intCast(moved_at));
                }
            }
            for (self.files.items) |*file| file.offset = @intCast(self.movedOffset(file.offset, new_start));
            self.block.deinit(gpa);
            self.block = block;
            self.pointers.deinit(gpa);
            self.pointers = pointers;
            // The targets name the allocations as they were laid out before.
            self.pointer_targets.clearRetainingCapacity();
        }

        /// Append to `order` the kept allocation of each allocation of
        /// `targets`, the targets of a run of pointer words, that `placed`
        /// does not hold yet. `order` has room for every allocation.
        fn appendReached(targets: []const SymbolId, class: []const u32, class_first: []const u32, placed: []bool, order: *std.ArrayList(u32)) void {
            for (targets) |target| {
                if (target == root_symbol) continue;
                const kept = class_first[class[@backingInt(target)]];
                if (placed[kept]) continue;
                placed[kept] = true;
                order.appendAssumeCapacity(kept);
            }
        }

        /// The block offset the pointer word at `at` holds.
        fn pointerTarget(self: *const Self, at: u32) usize {
            return @intCast(std.mem.readInt(u64, self.block.items[at..][0..8], .little));
        }

        /// The content of a segment, read in place, by which equal
        /// allocations are one: the payload's place behind the header, the
        /// alignment, and the bytes, with each pointer word naming the class
        /// of the allocation it points at (or, for a target in the root, its
        /// offset). Only segments whose children have classes are hashed.
        const SegmentContent = struct {
            graph: *const Self,
            /// Each holder's run of pointer words (`mergeEqualAllocations`).
            holders: []const u32,
            class: []const u32,

            /// What pointer word `pointer` names.
            fn named(self: SegmentContent, pointer: usize) u64 {
                const target = self.graph.pointer_targets.items[pointer];
                if (target == root_symbol) return self.graph.pointerTarget(self.graph.pointers.items[pointer]);
                return (@as(u64, 1) << 63) | self.class[@backingInt(target)];
            }

            pub fn hash(self: SegmentContent, index: u32) u64 {
                const segment = self.graph.segments.items[index];
                const block_bytes = self.graph.block.items;
                var hasher = std.hash.Wyhash.init(0);
                std.hash.autoHash(&hasher, segment.payload - segment.start);
                std.hash.autoHash(&hasher, segment.alignment);
                std.hash.autoHash(&hasher, segment.end - segment.start);
                var from = segment.start;
                for (self.holders[index]..self.holders[index + 1]) |pointer| {
                    const at = self.graph.pointers.items[pointer];
                    hasher.update(block_bytes[from..at]);
                    std.hash.autoHash(&hasher, at - segment.start);
                    std.hash.autoHash(&hasher, self.named(pointer));
                    from = at + 8;
                }
                hasher.update(block_bytes[from..segment.end]);
                return hasher.final();
            }

            pub fn eql(self: SegmentContent, a_index: u32, b_index: u32) bool {
                const a = self.graph.segments.items[a_index];
                const b = self.graph.segments.items[b_index];
                if (a.payload - a.start != b.payload - b.start or a.alignment != b.alignment or a.end - a.start != b.end - b.start) return false;
                const a_first = self.holders[a_index];
                const b_first = self.holders[b_index];
                const count = self.holders[a_index + 1] - a_first;
                if (count != self.holders[b_index + 1] - b_first) return false;
                const block_bytes = self.graph.block.items;
                var from: usize = 0;
                for (0..count) |pointer| {
                    const to = self.graph.pointers.items[a_first + pointer] - a.start;
                    if (to != self.graph.pointers.items[b_first + pointer] - b.start) return false;
                    if (!std.mem.eql(u8, block_bytes[a.start + from .. a.start + to], block_bytes[b.start + from .. b.start + to])) return false;
                    if (self.named(a_first + pointer) != self.named(b_first + pointer)) return false;
                    from = to + 8;
                }
                return std.mem.eql(u8, block_bytes[a.start + from .. a.end], block_bytes[b.start + from .. b.end]);
            }
        };

        /// The segment holding offset `offset`, or null in the root.
        fn segmentOf(self: *const Self, offset: usize) ?usize {
            const segments = self.segments.items;
            if (segments.len == 0 or offset < segments[0].start) return null;
            var low: usize = 0;
            var high: usize = segments.len;
            while (high - low > 1) {
                const mid = (low + high) / 2;
                if (segments[mid].start <= offset) low = mid else high = mid;
            }
            return low;
        }

        /// Where `offset` is once the kept segments are laid out again at
        /// `new_start`, a merged segment's being its kept equal's.
        fn movedOffset(self: *const Self, offset: usize, new_start: []const u32) usize {
            const index = self.segmentOf(offset) orelse return offset;
            return new_start[index] + (offset - self.segments.items[index].start);
        }
    };
}

fn invariant(comptime message: []const u8) noreturn {
    compilerInvariant("frozen graph invariant violated: {s}", .{message});
}

const TestKey = struct {
    id: u32,

    fn hash(key: TestKey) u64 {
        return key.id;
    }
};

test "ImageGraph.mergeEqualAllocations preserves RC headers for zero-byte allocations" {
    const gpa = std.testing.allocator;
    var graph = ImageGraph(TestKey){
        .allocator = gpa,
        .program = undefined,
    };
    defer graph.deinit();

    // Root holds 4 pointer words (offsets 0, 8, 16, 24) plus a nonzero trailing
    // word at offset 32 (mirrors a record whose last field ends with a nonzero
    // capacity word right before the first segment's RC header).
    const root_dest = try graph.root(40, 8);
    try graph.writeWord(root_dest.offsetBy(32), 0x1a68);

    // Three zero-byte allocations interleaved with one non-empty allocation:
    // seg 0 (0 bytes): start=40, payload=48, end=48 == seg 1 start
    // seg 1 (8 bytes): start=48, payload=56, end=64 == seg 2 start
    // seg 2 (0 bytes): start=64, payload=72, end=72 == seg 3 start
    // seg 3 (0 bytes): start=72, payload=80, end=80
    const s0 = try graph.reserveAllocation(.{ .id = 0 }, 0, 8, false, null);
    const s1 = try graph.reserveAllocation(.{ .id = 1 }, 8, 8, false, null);
    try graph.writeWord(s1.dest, 0xdeadbeefcafebabe);
    const s2 = try graph.reserveAllocation(.{ .id = 2 }, 0, 8, false, null);
    const s3 = try graph.reserveAllocation(.{ .id = 3 }, 0, 8, false, null);

    try graph.relocate(root_dest.offsetBy(0), s0.dest);
    try graph.relocate(root_dest.offsetBy(8), s1.dest);
    try graph.relocate(root_dest.offsetBy(16), s2.dest);
    try graph.relocate(root_dest.offsetBy(24), s3.dest);

    const finished = try graph.finish();

    const p0: usize = @intCast(std.mem.readInt(u64, finished.bytes[0..8], .little));
    const p1: usize = @intCast(std.mem.readInt(u64, finished.bytes[8..16], .little));
    const p2: usize = @intCast(std.mem.readInt(u64, finished.bytes[16..24], .little));
    const p3: usize = @intCast(std.mem.readInt(u64, finished.bytes[24..32], .little));

    // All three equal zero-byte allocations must merge to the same payload
    // offset, strictly behind an 8-byte zero static RC header (not pointing at
    // offset 40 where the word at offset 32 is 0x1a68).
    try std.testing.expectEqual(p0, p2);
    try std.testing.expectEqual(p0, p3);
    try std.testing.expect(p0 >= 48);
    try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, finished.bytes[p0 - 8 ..][0..8], .little));

    // The non-empty allocation must remain distinct with a zero RC header and
    // intact payload.
    try std.testing.expect(p1 != p0);
    try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, finished.bytes[p1 - 8 ..][0..8], .little));
    try std.testing.expectEqual(@as(u64, 0xdeadbeefcafebabe), std.mem.readInt(u64, finished.bytes[p1..][0..8], .little));
}

test "ImageGraph.mergeEqualAllocations preserves reordered and 16-byte-header zero-byte allocations" {
    const gpa = std.testing.allocator;
    var graph = ImageGraph(TestKey){
        .allocator = gpa,
        .program = undefined,
    };
    defer graph.deinit();

    // Root points at seg 1 (non-empty) before seg 0 (zero-byte with 16-byte
    // refcounted header), forcing `mergeEqualAllocations` to reorder segments.
    const root_dest = try graph.root(32, 8);
    try graph.writeWord(root_dest.offsetBy(24), 0xfeedface);

    const s0 = try graph.reserveAllocation(.{ .id = 0 }, 0, 16, true, 0);
    const s1 = try graph.reserveAllocation(.{ .id = 1 }, 8, 8, false, null);
    try graph.writeWord(s1.dest, 0x1122334455667788);
    const s2 = try graph.reserveAllocation(.{ .id = 2 }, 0, 16, true, 0);

    try graph.relocate(root_dest.offsetBy(0), s1.dest);
    try graph.relocate(root_dest.offsetBy(8), s0.dest);
    try graph.relocate(root_dest.offsetBy(16), s2.dest);

    const finished = try graph.finish();

    const p_nonempty: usize = @intCast(std.mem.readInt(u64, finished.bytes[0..8], .little));
    const p_empty0: usize = @intCast(std.mem.readInt(u64, finished.bytes[8..16], .little));
    const p_empty1: usize = @intCast(std.mem.readInt(u64, finished.bytes[16..24], .little));

    try std.testing.expectEqual(p_empty0, p_empty1);
    try std.testing.expect(p_empty0 % 16 == 0);
    // Both the element-count word (-16) and static RC word (-8) must be zero.
    try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, finished.bytes[p_empty0 - 16 ..][0..8], .little));
    try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, finished.bytes[p_empty0 - 8 ..][0..8], .little));
    // Non-empty allocation placed first must stay intact and distinct.
    try std.testing.expect(p_nonempty != p_empty0);
    try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, finished.bytes[p_nonempty - 8 ..][0..8], .little));
    try std.testing.expectEqual(@as(u64, 0x1122334455667788), std.mem.readInt(u64, finished.bytes[p_nonempty..][0..8], .little));
}
