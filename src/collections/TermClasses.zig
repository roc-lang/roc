//! Numbers terms so that two terms have one number exactly when they are
//! equal as infinite trees.
//!
//! A term has a label and parts. Its ordered parts are compared position by
//! position, and each of its runs of parts is compared as a set. Parts may
//! lead back to the term itself, so equality is the coarsest relation under
//! which equal terms have equal labels and equal parts.
//!
//! Every term a queried term reaches is visited once and keeps its class, so
//! numbering a group of terms costs what the terms they reach cost together,
//! however much they share. Strongly connected terms are closed together,
//! after everything they reach:
//!
//! - A term on no cycle is its label and its parts' classes, which one hash
//!   table maps to its class.
//! - The terms of a cycle are partitioned until every block agrees on its
//!   label and its parts' blocks. A cycle can repeat one numbered before it:
//!   a cycle its own terms reach (a cycle unrolled), or a separate one. So
//!   its terms are partitioned together with the classes of such a cycle, and
//!   take the classes they share a block with. The classes of a new cycle go
//!   in the same table as every other, which is how a term outside a cycle is
//!   found to equal one inside.

const std = @import("std");

const Allocator = std.mem.Allocator;

/// The class numbers of terms of type `Term`, which a caller's context
/// describes. `Term` must work as an automatic hash key, and equal values
/// must be one term. The context has:
///
/// - `label(term) Allocator.Error!u64`: a hash of the term's label;
/// - `labelsMatch(a, b) Allocator.Error!bool`: whether two terms whose hashes
///   are equal have one label, which fixes how many ordered parts and how
///   many runs a term has. A term that equals nothing but itself has no parts
///   and matches no other term;
/// - `parts(term, *Parts) Allocator.Error!void`: appends the term's parts.
pub fn TermClasses(comptime Term: type) type {
    return struct {
        const Self = @This();

        /// One term's parts.
        pub const Parts = struct {
            ordered: std.ArrayList(Term) = .empty,
            /// The parts of every run, one run after another.
            members: std.ArrayList(Term) = .empty,
            run_lens: std.ArrayList(u32) = .empty,

            pub fn clear(self: *Parts) void {
                self.ordered.clearRetainingCapacity();
                self.members.clearRetainingCapacity();
                self.run_lens.clearRetainingCapacity();
            }

            pub fn deinit(self: *Parts, allocator: Allocator) void {
                self.ordered.deinit(allocator);
                self.members.deinit(allocator);
                self.run_lens.deinit(allocator);
            }
        };

        /// Parts in a list of words: a word for each part, the ordered ones
        /// first and then each run's, followed by the length of each run.
        const Shape = struct {
            start: u32 = 0,
            ordered: u32 = 0,
            parts: u32 = 0,
            runs: u32 = 0,

            fn partsOf(self: Shape, words: []const u32) []const u32 {
                return words[self.start..][0..self.parts];
            }

            fn runsOf(self: Shape, words: []const u32) []const u32 {
                return words[self.start + self.parts ..][0..self.runs];
            }

            fn wordsOf(self: Shape, words: []const u32) []const u32 {
                return words[self.start..][0 .. self.parts + self.runs];
            }
        };

        /// A term reached so far, its parts named by node.
        const Node = struct {
            term: Term,
            label: u64 = 0,
            shape: Shape = .{},
            /// When the walk entered the node, counted from one, and the
            /// earliest entry its parts lead back to.
            entered: u32 = 0,
            low: u32 = 0,
            class: ?u32 = null,
            /// The node's position in the cycle being closed.
            position: u32 = 0,
        };

        /// A class, its parts named by class, each run sorted and without
        /// repeats.
        const Class = struct {
            term: Term,
            label: u64,
            shape: Shape,
            /// The next class whose label and parts have the same hash.
            next: ?u32,
            cycle: ?u32,
        };

        /// A cycle's classes, which are numbered consecutively.
        const Cycle = struct {
            first: u32,
            len: u32,
            /// The next cycle with the same signature.
            next: ?u32,
            /// The last cycle closed that looked at this one, counted from one.
            seen_by: u32 = 0,
            /// In the partition being made, the item of the first class.
            first_item: ?u32 = null,
        };

        /// What a partition divides: a node of the cycle being closed, or a
        /// class of a cycle it may repeat. A part names another item by
        /// `item_bit` and its index, and anything else by class.
        const Item = struct { term: Term, label: u64, shape: Shape, class: ?u32 };

        /// Items not told apart so far, by the first of them.
        const Block = struct { item: u32, shape: Shape, next: ?u32 };

        const Frame = struct { node: u32, next: u32 = 0 };

        const CycleLabel = struct { cycle: u32, label: u64 };

        const item_bit: u32 = 1 << 31;

        nodes: std.ArrayList(Node) = .empty,
        node_of: std.AutoHashMapUnmanaged(Term, u32) = .empty,
        node_words: std.ArrayList(u32) = .empty,
        classes: std.ArrayList(Class) = .empty,
        class_words: std.ArrayList(u32) = .empty,
        class_by_hash: std.AutoHashMapUnmanaged(u64, u32) = .empty,
        cycles: std.ArrayList(Cycle) = .empty,
        cycle_labels: std.AutoHashMapUnmanaged(CycleLabel, void) = .empty,
        cycle_by_signature: std.AutoHashMapUnmanaged(u64, u32) = .empty,

        // The walk.
        entered: u32 = 0,
        cycles_closed: u32 = 0,
        open: std.ArrayList(u32) = .empty,
        frames: std.ArrayList(Frame) = .empty,
        term_parts: Parts = .{},
        run_scratch: std.ArrayList(u32) = .empty,

        // The partition being made.
        near: std.ArrayList(u32) = .empty,
        items: std.ArrayList(Item) = .empty,
        item_words: std.ArrayList(u32) = .empty,
        block_of: std.ArrayList(u32) = .empty,
        next_block_of: std.ArrayList(u32) = .empty,
        blocks: std.ArrayList(Block) = .empty,
        block_words: std.ArrayList(u32) = .empty,
        block_by_hash: std.AutoHashMapUnmanaged(u64, u32) = .empty,
        signatures: std.ArrayList(u64) = .empty,
        next_signatures: std.ArrayList(u64) = .empty,
        signature_set: std.ArrayList(u64) = .empty,

        pub fn deinit(self: *Self, allocator: Allocator) void {
            self.nodes.deinit(allocator);
            self.node_of.deinit(allocator);
            self.node_words.deinit(allocator);
            self.classes.deinit(allocator);
            self.class_words.deinit(allocator);
            self.class_by_hash.deinit(allocator);
            self.cycles.deinit(allocator);
            self.cycle_labels.deinit(allocator);
            self.cycle_by_signature.deinit(allocator);
            self.open.deinit(allocator);
            self.frames.deinit(allocator);
            self.term_parts.deinit(allocator);
            self.run_scratch.deinit(allocator);
            self.near.deinit(allocator);
            self.items.deinit(allocator);
            self.item_words.deinit(allocator);
            self.block_of.deinit(allocator);
            self.next_block_of.deinit(allocator);
            self.blocks.deinit(allocator);
            self.block_words.deinit(allocator);
            self.block_by_hash.deinit(allocator);
            self.signatures.deinit(allocator);
            self.next_signatures.deinit(allocator);
            self.signature_set.deinit(allocator);
        }

        /// Forget every term, keeping the storage.
        pub fn clearRetainingCapacity(self: *Self) void {
            if (self.nodes.items.len == 0) return;
            self.nodes.clearRetainingCapacity();
            self.node_of.clearRetainingCapacity();
            self.node_words.clearRetainingCapacity();
            self.classes.clearRetainingCapacity();
            self.class_words.clearRetainingCapacity();
            self.class_by_hash.clearRetainingCapacity();
            if (self.cycles.items.len != 0) {
                self.cycles.clearRetainingCapacity();
                self.cycle_labels.clearRetainingCapacity();
                self.cycle_by_signature.clearRetainingCapacity();
            }
            self.entered = 0;
            self.cycles_closed = 0;
        }

        /// How many terms have been visited.
        pub fn termCount(self: *const Self) usize {
            return self.nodes.items.len;
        }

        /// The term visited `index`th.
        pub fn termAt(self: *const Self, index: usize) Term {
            return self.nodes.items[index].term;
        }

        /// The class of the term visited `index`th.
        pub fn classAt(self: *const Self, index: usize) u32 {
            return self.nodes.items[index].class.?;
        }

        /// The class of `term`. The classes of everything it reaches are
        /// found on the way, so the context must describe those terms the
        /// same way until the next `clearRetainingCapacity`.
        pub fn classOf(self: *Self, allocator: Allocator, context: anytype, term: Term) Allocator.Error!u32 {
            const root = try self.nodeOf(allocator, term);
            if (self.nodes.items[root].class) |class| return class;
            try self.enter(allocator, context, root);
            while (self.frames.items.len > 0) {
                const top = &self.frames.items[self.frames.items.len - 1];
                const node = &self.nodes.items[top.node];
                if (top.next < node.shape.parts) {
                    const part = node.shape.partsOf(self.node_words.items)[top.next];
                    top.next += 1;
                    const reached = &self.nodes.items[part];
                    if (reached.class != null) continue;
                    if (reached.entered == 0) {
                        try self.enter(allocator, context, part);
                    } else {
                        node.low = @min(node.low, reached.entered);
                    }
                    continue;
                }
                const closed = top.node;
                const low = node.low;
                self.frames.shrinkRetainingCapacity(self.frames.items.len - 1);
                if (self.frames.items.len > 0) {
                    const parent = &self.nodes.items[self.frames.items[self.frames.items.len - 1].node];
                    parent.low = @min(parent.low, low);
                }
                if (low != node.entered) continue;
                var start = self.open.items.len - 1;
                while (self.open.items[start] != closed) start -= 1;
                const cycle = self.open.items[start..];
                if (cycle.len == 1 and std.mem.findScalar(u32, node.shape.partsOf(self.node_words.items), closed) == null) {
                    try self.closeTerm(allocator, context, closed);
                } else {
                    try self.closeCycle(allocator, context, cycle);
                }
                self.open.shrinkRetainingCapacity(start);
            }
            return self.nodes.items[root].class.?;
        }

        fn nodeOf(self: *Self, allocator: Allocator, term: Term) Allocator.Error!u32 {
            const entry = try self.node_of.getOrPut(allocator, term);
            if (!entry.found_existing) {
                entry.value_ptr.* = try itemIndex(self.nodes.items.len);
                try self.nodes.append(allocator, .{ .term = term });
            }
            return entry.value_ptr.*;
        }

        fn enter(self: *Self, allocator: Allocator, context: anytype, index: u32) Allocator.Error!void {
            const term = self.nodes.items[index].term;
            const label = try context.label(term);
            const term_parts = &self.term_parts;
            term_parts.clear();
            try context.parts(term, term_parts);
            const words = &self.node_words;
            const shape: Shape = .{
                .start = try wordIndex(words.items.len),
                .ordered = try wordIndex(term_parts.ordered.items.len),
                .parts = try wordIndex(term_parts.ordered.items.len + term_parts.members.items.len),
                .runs = try wordIndex(term_parts.run_lens.items.len),
            };
            for (term_parts.ordered.items) |part| try words.append(allocator, try self.nodeOf(allocator, part));
            for (term_parts.members.items) |part| try words.append(allocator, try self.nodeOf(allocator, part));
            try words.appendSlice(allocator, term_parts.run_lens.items);

            self.entered += 1;
            const node = &self.nodes.items[index];
            node.label = label;
            node.shape = shape;
            node.entered = self.entered;
            node.low = self.entered;
            try self.open.append(allocator, index);
            try self.frames.append(allocator, .{ .node = index });
        }

        /// Append `shape` to `out` with `rename` applied to every part, and
        /// each run then sorted and without repeats.
        fn appendRenamed(self: *Self, allocator: Allocator, out: *std.ArrayList(u32), shape: Shape, words: []const u32, rename: anytype) Allocator.Error!Shape {
            const start = try wordIndex(out.items.len);
            const parts = shape.partsOf(words);
            for (parts[0..shape.ordered]) |part| try out.append(allocator, rename.name(part));
            const run_lens = &self.run_scratch;
            run_lens.clearRetainingCapacity();
            var at: usize = shape.ordered;
            for (shape.runsOf(words)) |len| {
                const run_start = out.items.len;
                for (parts[at..][0..len]) |part| try out.append(allocator, rename.name(part));
                at += len;
                const kept = sortedSet(u32, out.items[run_start..]);
                out.shrinkRetainingCapacity(run_start + kept);
                try run_lens.append(allocator, @intCast(kept));
            }
            const parts_len = out.items.len - start;
            try out.appendSlice(allocator, run_lens.items);
            _ = try wordIndex(out.items.len);
            return .{ .start = start, .ordered = shape.ordered, .parts = @intCast(parts_len), .runs = shape.runs };
        }

        /// Give the node at `index`, which is on no cycle, its class.
        fn closeTerm(self: *Self, allocator: Allocator, context: anytype, index: u32) Allocator.Error!void {
            const node = self.nodes.items[index];
            const start = self.class_words.items.len;
            const shape = try self.appendRenamed(allocator, &self.class_words, node.shape, self.node_words.items, NodeClass{ .nodes = self.nodes.items });
            const words = shape.wordsOf(self.class_words.items);
            const entry = try self.class_by_hash.getOrPut(allocator, hashWords(node.label, words));
            var next: ?u32 = if (entry.found_existing) entry.value_ptr.* else null;
            const first = next;
            while (next) |candidate| {
                const class = self.classes.items[candidate];
                if (class.label == node.label and shape.parts == class.shape.parts and
                    std.mem.eql(u32, words, class.shape.wordsOf(self.class_words.items)) and
                    try context.labelsMatch(class.term, node.term))
                {
                    self.class_words.shrinkRetainingCapacity(start);
                    self.nodes.items[index].class = candidate;
                    return;
                }
                next = class.next;
            }
            const class = try itemIndex(self.classes.items.len);
            try self.classes.append(allocator, .{ .term = node.term, .label = node.label, .shape = shape, .next = first, .cycle = null });
            entry.value_ptr.* = class;
            self.nodes.items[index].class = class;
        }

        const NodeClass = struct {
            nodes: []const Node,

            fn name(self: NodeClass, part: u32) u32 {
                return self.nodes[part].class.?;
            }
        };

        /// Give the strongly connected nodes `cycle` their classes.
        fn closeCycle(self: *Self, allocator: Allocator, context: anytype, cycle: []const u32) Allocator.Error!void {
            for (cycle, 0..) |index, position| self.nodes.items[index].position = @intCast(position);

            // A term equal to one it reaches past the cycle reaches that
            // term's cycle first by a part of one of these nodes.
            try self.findNearCycles(allocator, cycle);
            if (self.near.items.len > 0) {
                _ = try self.partition(allocator, context, cycle, self.near.items);
                if (self.takeClasses(cycle)) return;
            }

            // Otherwise the cycle's blocks are a whole cycle of classes, and
            // an equal cycle has the same blocks and so the same signature.
            const rounds = try self.partition(allocator, context, cycle, &.{});
            const signature = try self.signatureOf(allocator, rounds);
            const same_signature = self.cycle_by_signature.get(signature);
            var next = same_signature;
            while (next) |candidate| {
                next = self.cycles.items[candidate].next;
                if (self.cycles.items[candidate].seen_by == self.cycles_closed) continue;
                _ = try self.partition(allocator, context, cycle, &.{candidate});
                if (self.takeClasses(cycle)) return;
            }
            if (same_signature != null) _ = try self.partition(allocator, context, cycle, &.{});
            const added = try self.addCycle(allocator, cycle);
            self.cycles.items[added].next = same_signature;
            try self.cycle_by_signature.put(allocator, signature, added);
        }

        /// Collect in `near` the cycles that parts of `cycle` name classes of
        /// and that have every label `cycle` has.
        fn findNearCycles(self: *Self, allocator: Allocator, cycle: []const u32) Allocator.Error!void {
            self.cycles_closed += 1;
            self.near.clearRetainingCapacity();
            for (cycle) |index| {
                for (self.nodes.items[index].shape.partsOf(self.node_words.items)) |part| {
                    const class = self.nodes.items[part].class orelse continue;
                    const reached = self.classes.items[class].cycle orelse continue;
                    if (self.cycles.items[reached].seen_by == self.cycles_closed) continue;
                    self.cycles.items[reached].seen_by = self.cycles_closed;
                    const covers = for (cycle) |member| {
                        if (!self.cycle_labels.contains(.{ .cycle = reached, .label = self.nodes.items[member].label })) break false;
                    } else true;
                    if (covers) try self.near.append(allocator, reached);
                }
            }
        }

        /// Divide the nodes of `cycle` and the classes of `others` into the
        /// fewest blocks whose items agree on their labels and their parts'
        /// blocks. The nodes are the first items, so the blocks that hold any
        /// are the first blocks. Returns how many rounds that took.
        fn partition(self: *Self, allocator: Allocator, context: anytype, cycle: []const u32, others: []const u32) Allocator.Error!usize {
            const items = &self.items;
            items.clearRetainingCapacity();
            self.item_words.clearRetainingCapacity();
            var item_count = cycle.len;
            for (others) |other| {
                self.cycles.items[other].first_item = try itemIndex(item_count);
                item_count += self.cycles.items[other].len;
            }
            _ = try itemIndex(item_count);
            defer for (others) |other| {
                self.cycles.items[other].first_item = null;
            };
            const rename: ItemName = .{ .owner = self };
            for (cycle) |index| {
                const node = self.nodes.items[index];
                const shape = try self.appendRenamed(allocator, &self.item_words, node.shape, self.node_words.items, NodeName{ .classes = rename });
                try items.append(allocator, .{ .term = node.term, .label = node.label, .shape = shape, .class = null });
            }
            for (others) |other| {
                const found = self.cycles.items[other];
                for (found.first..found.first + found.len) |number| {
                    const class = self.classes.items[number];
                    const shape = try self.appendRenamed(allocator, &self.item_words, class.shape, self.class_words.items, rename);
                    try items.append(allocator, .{ .term = class.term, .label = class.label, .shape = shape, .class = @intCast(number) });
                }
            }

            const blocks = &self.blocks;
            blocks.clearRetainingCapacity();
            self.block_by_hash.clearRetainingCapacity();
            self.block_of.clearRetainingCapacity();
            for (items.items, 0..) |item, item_index| {
                const entry = try self.block_by_hash.getOrPut(allocator, item.label);
                const first: ?u32 = if (entry.found_existing) entry.value_ptr.* else null;
                var next = first;
                const block = while (next) |candidate| : (next = blocks.items[candidate].next) {
                    if (try context.labelsMatch(items.items[blocks.items[candidate].item].term, item.term)) break candidate;
                } else new: {
                    const added: u32 = @intCast(blocks.items.len);
                    try blocks.append(allocator, .{ .item = @intCast(item_index), .shape = .{}, .next = first });
                    entry.value_ptr.* = added;
                    break :new added;
                };
                try self.block_of.append(allocator, block);
            }

            var rounds: usize = 0;
            while (true) : (rounds += 1) {
                const before = blocks.items.len;
                if (before == items.items.len) return rounds;
                blocks.clearRetainingCapacity();
                self.block_words.clearRetainingCapacity();
                self.block_by_hash.clearRetainingCapacity();
                self.next_block_of.clearRetainingCapacity();
                for (items.items, 0..) |item, item_index| {
                    const start = self.block_words.items.len;
                    const old_block = self.block_of.items[item_index];
                    const shape = try self.appendRenamed(allocator, &self.block_words, item.shape, self.item_words.items, BlockName{ .block_of = self.block_of.items });
                    const words = shape.wordsOf(self.block_words.items);
                    const entry = try self.block_by_hash.getOrPut(allocator, hashWords(old_block, words));
                    const first: ?u32 = if (entry.found_existing) entry.value_ptr.* else null;
                    var next = first;
                    const block = while (next) |candidate| : (next = blocks.items[candidate].next) {
                        const other = blocks.items[candidate];
                        if (self.block_of.items[other.item] == old_block and shape.parts == other.shape.parts and
                            std.mem.eql(u32, words, other.shape.wordsOf(self.block_words.items)))
                        {
                            self.block_words.shrinkRetainingCapacity(start);
                            break candidate;
                        }
                    } else new: {
                        const added: u32 = @intCast(blocks.items.len);
                        try blocks.append(allocator, .{ .item = @intCast(item_index), .shape = shape, .next = first });
                        entry.value_ptr.* = added;
                        break :new added;
                    };
                    try self.next_block_of.append(allocator, block);
                }
                // Blocks are numbered by their first items, so a round that
                // divides nothing leaves the numbers as they were.
                if (blocks.items.len == before) return rounds;
                std.mem.swap(std.ArrayList(u32), &self.block_of, &self.next_block_of);
            }
        }

        /// Names a class by its item, if the partition has one for it.
        const ItemName = struct {
            owner: *const Self,

            fn name(self: ItemName, class: u32) u32 {
                const cycle = self.owner.cycles.items[self.owner.classes.items[class].cycle orelse return class];
                return item_bit | ((cycle.first_item orelse return class) + (class - cycle.first));
            }
        };

        const NodeName = struct {
            classes: ItemName,

            fn name(self: NodeName, part: u32) u32 {
                const node = &self.classes.owner.nodes.items[part];
                return if (node.class) |class| self.classes.name(class) else item_bit | node.position;
            }
        };

        const BlockName = struct {
            block_of: []const u32,

            fn name(self: BlockName, part: u32) u32 {
                return if (part & item_bit != 0) item_bit | self.block_of[part & ~item_bit] else part;
            }
        };

        const NewClass = struct {
            block_of: []const u32,
            first: u32,

            fn name(self: NewClass, part: u32) u32 {
                return if (part & item_bit != 0) self.first + self.block_of[part & ~item_bit] else part;
            }
        };

        /// Give the nodes of `cycle` the classes they share blocks with in
        /// the partition just made. If one does, they all do: a class's parts
        /// are classes, and every node of the cycle is reached from every
        /// other.
        fn takeClasses(self: *Self, cycle: []const u32) bool {
            const nodes_blocks = self.block_of.items[0..cycle.len];
            var taken: usize = 0;
            for (self.items.items[cycle.len..], self.block_of.items[cycle.len..]) |item, block| {
                // The first item of a block that holds a node is a node.
                const first = self.blocks.items[block].item;
                if (first >= cycle.len) continue;
                self.nodes.items[cycle[first]].class = item.class;
                taken += 1;
            }
            if (taken == 0) return false;
            for (cycle, nodes_blocks) |index, block| {
                self.nodes.items[index].class = self.nodes.items[cycle[self.blocks.items[block].item]].class.?;
            }
            return true;
        }

        /// A hash of the blocks of the partition just made, which divides one
        /// cycle and took `rounds`, that every equal cycle shares. The step
        /// past the rounds that told the blocks apart takes in every block's
        /// parts, so cycles that lead to different classes differ in it even
        /// when labels alone told their blocks apart.
        fn signatureOf(self: *Self, allocator: Allocator, rounds: usize) Allocator.Error!u64 {
            const signatures = &self.signatures;
            signatures.clearRetainingCapacity();
            for (self.blocks.items) |block| try signatures.append(allocator, self.items.items[block.item].label);
            const set = &self.signature_set;
            for (0..rounds + 1) |_| {
                self.next_signatures.clearRetainingCapacity();
                for (self.blocks.items, signatures.items) |block, own| {
                    var hash = std.hash.Wyhash.init(own);
                    const shape = self.items.items[block.item].shape;
                    const parts = shape.partsOf(self.item_words.items);
                    for (parts[0..shape.ordered]) |part| std.hash.autoHash(&hash, self.partSignature(part));
                    var at: usize = shape.ordered;
                    for (shape.runsOf(self.item_words.items)) |len| {
                        set.clearRetainingCapacity();
                        for (parts[at..][0..len]) |part| try set.append(allocator, self.partSignature(part));
                        at += len;
                        const kept = set.items[0..sortedSet(u64, set.items)];
                        std.hash.autoHash(&hash, kept.len);
                        hash.update(std.mem.sliceAsBytes(kept));
                    }
                    try self.next_signatures.append(allocator, hash.final());
                }
                std.mem.swap(std.ArrayList(u64), signatures, &self.next_signatures);
            }
            std.mem.sortUnstable(u64, signatures.items, {}, std.sort.asc(u64));
            return std.hash.Wyhash.hash(0, std.mem.sliceAsBytes(signatures.items));
        }

        fn partSignature(self: *const Self, part: u32) u64 {
            return if (part & item_bit != 0) self.signatures.items[self.block_of.items[part & ~item_bit]] else part;
        }

        /// Make each block of the partition just made, which divides `cycle`
        /// alone, a class.
        fn addCycle(self: *Self, allocator: Allocator, cycle: []const u32) Allocator.Error!u32 {
            const first = try itemIndex(self.classes.items.len);
            _ = try itemIndex(self.classes.items.len + self.blocks.items.len);
            const added = try itemIndex(self.cycles.items.len);
            for (self.blocks.items, 0..) |block, offset| {
                const item = self.items.items[block.item];
                const shape = try self.appendRenamed(allocator, &self.class_words, item.shape, self.item_words.items, NewClass{ .block_of = self.block_of.items, .first = first });
                const entry = try self.class_by_hash.getOrPut(allocator, hashWords(item.label, shape.wordsOf(self.class_words.items)));
                try self.classes.append(allocator, .{
                    .term = item.term,
                    .label = item.label,
                    .shape = shape,
                    .next = if (entry.found_existing) entry.value_ptr.* else null,
                    .cycle = added,
                });
                entry.value_ptr.* = first + @as(u32, @intCast(offset));
                try self.cycle_labels.put(allocator, .{ .cycle = added, .label = item.label }, {});
            }
            try self.cycles.append(allocator, .{ .first = first, .len = @intCast(self.blocks.items.len), .next = null });
            for (cycle, self.block_of.items) |index, block| self.nodes.items[index].class = first + block;
            return added;
        }

        fn wordIndex(len: usize) Allocator.Error!u32 {
            return std.math.cast(u32, len) orelse error.OutOfMemory;
        }

        fn itemIndex(len: usize) Allocator.Error!u32 {
            return if (len < item_bit) @intCast(len) else error.OutOfMemory;
        }

        fn hashWords(seed: u64, words: []const u32) u64 {
            return std.hash.Wyhash.hash(seed, std.mem.sliceAsBytes(words));
        }

        /// Sort `list` and move its distinct values to the front. Returns how
        /// many there are.
        fn sortedSet(comptime T: type, list: []T) usize {
            if (list.len < 2) return list.len;
            std.mem.sortUnstable(T, list, {}, std.sort.asc(T));
            var kept: usize = 1;
            for (list[1..]) |value| {
                if (value == list[kept - 1]) continue;
                list[kept] = value;
                kept += 1;
            }
            return kept;
        }
    };
}

/// A graph of terms for tests: each term is an index, with a label, ordered
/// parts, and one run.
const TestGraph = struct {
    const Classes = TermClasses(u32);
    const Vertex = struct { label: u8, ordered: []const u32 = &.{}, run: []const u32 = &.{} };

    vertices: []const Vertex,
    /// Counts the comparisons of two labels.
    label_comparisons: ?*usize = null,

    pub fn label(self: TestGraph, term: u32) Allocator.Error!u64 {
        // Labels collide in pairs, and `labelsMatch` tells them apart.
        const vertex = self.vertices[term];
        return @as(u64, vertex.label / 2) * 100 + vertex.ordered.len;
    }

    pub fn labelsMatch(self: TestGraph, a: u32, b: u32) Allocator.Error!bool {
        if (self.label_comparisons) |count| count.* += 1;
        return self.vertices[a].label == self.vertices[b].label and self.vertices[a].ordered.len == self.vertices[b].ordered.len;
    }

    pub fn parts(self: TestGraph, term: u32, out: *Classes.Parts) Allocator.Error!void {
        const gpa = std.testing.allocator;
        try out.ordered.appendSlice(gpa, self.vertices[term].ordered);
        try out.members.appendSlice(gpa, self.vertices[term].run);
        try out.run_lens.append(gpa, @intCast(self.vertices[term].run.len));
    }

    /// Whether every pair of terms is equal, found by taking pairs away
    /// until those left agree on their labels and parts.
    fn equalPairs(self: TestGraph, equal: []bool) void {
        const len = self.vertices.len;
        for (0..len) |a| for (0..len) |b| {
            equal[a * len + b] = self.vertices[a].label == self.vertices[b].label and self.vertices[a].ordered.len == self.vertices[b].ordered.len;
        };
        var changed = true;
        while (changed) {
            changed = false;
            for (0..len) |a| for (0..len) |b| {
                if (!equal[a * len + b] or self.partsAgree(equal, a, b)) continue;
                equal[a * len + b] = false;
                changed = true;
            };
        }
    }

    fn partsAgree(self: TestGraph, equal: []const bool, a: usize, b: usize) bool {
        const len = self.vertices.len;
        for (self.vertices[a].ordered, self.vertices[b].ordered) |left, right| if (!equal[left * len + right]) return false;
        return coveredBy(equal, len, self.vertices[a].run, self.vertices[b].run) and coveredBy(equal, len, self.vertices[b].run, self.vertices[a].run);
    }

    fn coveredBy(equal: []const bool, len: usize, run: []const u32, other: []const u32) bool {
        for (run) |member| {
            for (other) |candidate| {
                if (equal[member * len + candidate]) break;
            } else return false;
        }
        return true;
    }

    /// Checks the classes of `queries`, asked for in order, against
    /// `equalPairs`.
    fn check(self: TestGraph, classes: *Classes, queries: []const u32) (Allocator.Error || error{TestExpectedEqual})!void {
        const gpa = std.testing.allocator;
        const len = self.vertices.len;
        const equal = try gpa.alloc(bool, len * len);
        defer gpa.free(equal);
        self.equalPairs(equal);
        classes.clearRetainingCapacity();
        const found = try gpa.alloc(u32, queries.len);
        defer gpa.free(found);
        for (queries, found) |term, *class| class.* = try classes.classOf(gpa, self, term);
        for (queries, found, 0..) |term, class, index| {
            try std.testing.expectEqual(class, try classes.classOf(gpa, self, term));
            for (queries[0..index], found[0..index]) |other, other_class| {
                try std.testing.expectEqual(equal[term * len + other], class == other_class);
            }
        }
    }
};

test "terms on no cycle are one class exactly when they are equal" {
    var classes: TestGraph.Classes = .{};
    defer classes.deinit(std.testing.allocator);
    const graph: TestGraph = .{ .vertices = &.{
        .{ .label = 0 },
        .{ .label = 0 },
        .{ .label = 1 },
        .{ .label = 4, .ordered = &.{ 0, 2 } },
        .{ .label = 4, .ordered = &.{ 1, 2 } },
        .{ .label = 4, .ordered = &.{ 2, 0 } },
        .{ .label = 4, .run = &.{ 0, 2, 1 } },
        .{ .label = 4, .run = &.{ 2, 1 } },
        .{ .label = 4, .run = &.{ 0, 1 } },
    } };
    try graph.check(&classes, &.{ 0, 1, 2, 3, 4, 5, 6, 7, 8 });
    try graph.check(&classes, &.{ 8, 7, 6, 5, 4, 3, 2, 1, 0 });
}

test "a cycle unrolled, repeated, or entered from outside is the same cycle" {
    var classes: TestGraph.Classes = .{};
    defer classes.deinit(std.testing.allocator);
    const graph: TestGraph = .{
        .vertices = &.{
            .{ .label = 0, .ordered = &.{0} }, // A loop.
            .{ .label = 0, .ordered = &.{0} }, // The loop, entered from outside.
            .{ .label = 0, .ordered = &.{ 3, 0 } }, // Reaches itself and the loop.
            .{ .label = 0, .ordered = &.{ 2, 0 } },
            .{ .label = 0, .ordered = &.{5} }, // The loop unrolled twice, apart from it.
            .{ .label = 0, .ordered = &.{4} },
            .{ .label = 2, .ordered = &.{7} }, // Two labels in turn.
            .{ .label = 3, .ordered = &.{6} },
            .{ .label = 2, .ordered = &.{9} }, // The same, twice around.
            .{ .label = 3, .ordered = &.{10} },
            .{ .label = 2, .ordered = &.{11} },
            .{ .label = 3, .ordered = &.{8} },
            .{ .label = 0, .run = &.{ 12, 13 } }, // A cycle that reaches a cycle it equals.
            .{ .label = 0, .run = &.{13} },
        },
    };
    try graph.check(&classes, &.{ 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13 });
    try graph.check(&classes, &.{ 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0 });
}

test "random graphs have the classes that taking unequal pairs away leaves" {
    const gpa = std.testing.allocator;
    var classes: TestGraph.Classes = .{};
    defer classes.deinit(gpa);
    var prng = std.Random.DefaultPrng.init(0x5eed);
    const random = prng.random();
    var vertices: [14]TestGraph.Vertex = undefined;
    var ordered: [14][2]u32 = undefined;
    var runs: [14][3]u32 = undefined;
    var queries: [14]u32 = undefined;
    for (0..20_000) |_| {
        const len = random.intRangeAtMost(u32, 1, vertices.len);
        const label_count = random.intRangeAtMost(u8, 1, 3);
        // Leaning toward earlier terms makes separate cycles likelier.
        const near_only = random.boolean();
        for (0..len) |index| {
            const bound: u32 = if (near_only) @min(len, @as(u32, @intCast(index)) + 2) else len;
            for (&ordered[index]) |*part| part.* = random.uintLessThan(u32, bound);
            for (&runs[index]) |*part| part.* = random.uintLessThan(u32, bound);
            vertices[index] = .{
                .label = random.uintLessThan(u8, label_count),
                .ordered = ordered[index][0..random.uintAtMost(usize, ordered[index].len)],
                .run = runs[index][0..random.uintAtMost(usize, runs[index].len)],
            };
            queries[index] = @intCast(index);
        }
        random.shuffle(u32, queries[0..len]);
        try (TestGraph{ .vertices = vertices[0..len] }).check(&classes, queries[0..len]);
    }
}

test "a long chain of terms is numbered without recursion, visiting each term once" {
    const gpa = std.testing.allocator;
    var classes: TestGraph.Classes = .{};
    defer classes.deinit(gpa);
    const len = 100_000;
    const vertices = try gpa.alloc(TestGraph.Vertex, len);
    defer gpa.free(vertices);
    const parts = try gpa.alloc(u32, len);
    defer gpa.free(parts);
    for (vertices, parts, 0..) |*vertex, *part, index| {
        part.* = @intCast(index -| 1);
        vertex.* = .{ .label = 0, .ordered = if (index == 0) &.{} else part[0..1] };
    }
    const graph: TestGraph = .{ .vertices = vertices };
    _ = try classes.classOf(gpa, graph, len - 1);
    for (0..len) |index| _ = try classes.classOf(gpa, graph, @intCast(index));
    try std.testing.expectEqual(len, classes.termCount());
    try std.testing.expectEqual(len, classes.classes.items.len);
}

test "a cycle is compared with the cycles it may equal, not with every one of its labels" {
    const gpa = std.testing.allocator;
    var classes: TestGraph.Classes = .{};
    defer classes.deinit(gpa);
    // Each cycle is two terms of different labels, the first of which leads to
    // the cycle before it.
    const cycles = 2000;
    const vertices = try gpa.alloc(TestGraph.Vertex, 2 * cycles);
    defer gpa.free(vertices);
    const parts = try gpa.alloc([3]u32, cycles);
    defer gpa.free(parts);
    for (parts, 0..) |*part, index| {
        const first: u32 = @intCast(2 * index);
        part.* = .{ first + 1, first -| 2, first };
        vertices[first] = .{ .label = 0, .ordered = part[0..if (index == 0) 1 else 2] };
        vertices[first + 1] = .{ .label = 2, .ordered = part[2..] };
    }
    var comparisons: usize = 0;
    const graph: TestGraph = .{ .vertices = vertices, .label_comparisons = &comparisons };
    _ = try classes.classOf(gpa, graph, 2 * cycles - 2);
    try std.testing.expectEqual(2 * cycles, classes.termCount());
    try std.testing.expectEqual(2 * cycles, classes.classes.items.len);
    try std.testing.expectEqual(cycles, classes.cycles.items.len);
    try std.testing.expect(comparisons <= 8 * cycles);
}
