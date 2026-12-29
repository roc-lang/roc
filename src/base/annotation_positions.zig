//! Shared declaration-position equations for canonical checking and parse-only formatting.
const std = @import("std");
const Allocator = std.mem.Allocator;

/// Where one source formal occurs relative to its declaration's root. A
/// function's argument positions flip the surrounding polarity and its
/// return keeps it, so every occurrence stands either at the polarity of the
/// reference to the declaration (`same`) or at its flip (`opposite`).
pub const Positions = packed struct(u8) {
    /// The declaration body names this formal, including inside the retained
    /// argument storage of another reference.
    used: bool = false,
    /// An occurrence stands at the reference's own polarity.
    same: bool = false,
    /// An occurrence stands at the reference's flipped polarity.
    opposite: bool = false,
    /// An occurrence is the whole body of a transparent declaration, so an
    /// argument substituted for it stands exactly where the reference does.
    whole_body: bool = false,
    /// An occurrence stands after a record's `..`, so an argument substituted
    /// for it must be a record row.
    record_row: bool = false,
    /// An occurrence stands after a tag union's `..`, so an argument
    /// substituted for it must be a tag union row.
    tag_row: bool = false,
    padding: u2 = 0,

    fn join(self: Positions, other: Positions) Positions {
        return @bitCast(@as(u8, @bitCast(self)) | @as(u8, @bitCast(other)));
    }

    fn swap(self: Positions) Positions {
        return .{ .used = self.used, .same = self.opposite, .opposite = self.same };
    }

    /// The sides alone, for a child that stands inside the type at this
    /// position rather than being it.
    fn nested(self: Positions) Positions {
        return .{ .used = self.used, .same = self.same, .opposite = self.opposite };
    }

    /// Where an argument substituted for this formal stands, given where the
    /// reference itself stands.
    fn compose(self: Positions, reference: Positions) Positions {
        var result: Positions = .{};
        if (self.same) result = result.join(reference.nested());
        if (self.opposite) result = result.join(reference.nested().swap());
        result.whole_body = self.whole_body and reference.whole_body;
        result.record_row = self.record_row or (self.whole_body and reference.record_row);
        result.tag_row = self.tag_row or (self.whole_body and reference.tag_row);
        return result;
    }

    /// Whether two formals give their arguments the same polarities.
    pub fn sameSides(self: Positions, other: Positions) bool {
        return self.used == other.used and self.same == other.same and self.opposite == other.opposite;
    }

    /// Whether the declaration body never names this formal.
    pub fn isUnused(self: Positions) bool {
        return !self.used;
    }

    /// Whether occurrences stand on both sides. One row cannot be open on the
    /// output side and closed on the input side, and every row nested in an
    /// argument substituted for such a formal stands on both sides too, so
    /// the whole argument is generated as written, at every depth: a closing
    /// polarity alone would reopen one function argument position further in.
    pub fn isInvariant(self: Positions) bool {
        return self.same and self.opposite;
    }

    /// The polarity an argument substituted for this formal is generated at,
    /// given the polarity of the reference. An invariant formal's argument is
    /// generated closed (see `isInvariant` for its nested rows). A formal
    /// with no side at all (unused, or only carried through its own
    /// recursion) keeps the reference's polarity.
    pub fn polarity(self: Positions, reference: anytype) @TypeOf(reference) {
        if (self.isInvariant()) return .neg;
        if (self.opposite) return switch (reference) {
            .pos => .neg,
            .neg => .pos,
        };
        return reference;
    }
};

/// What a frontend already knows of a declaration's positions
/// (`Adapter.solved`).
pub const Solved = union(enum) {
    /// No analysis has solved this declaration.
    unknown,
    /// Its positions reach a rejected declaration, reference or arity.
    invalid,
    /// Its solved positions, borrowed from the frontend.
    positions: []const Positions,
};

/// Finite formal-flow solver; adapters supply only declaration and syntax facts.
///
/// One analysis solves every declaration its root reaches, and each one's
/// positions are the least solution of equations closed over the
/// declarations it references, so they are that declaration's own answer
/// whichever root reached it. The frontend files them all
/// (`Solver.Solution`) and hands back what it has filed (`Adapter.solved`),
/// which an analysis reads without walking the declaration's body again.
/// Solving a program's declarations in any order therefore walks each body
/// once per time its positions grow.
pub fn Solver(comptime Adapter: type) type {
    return struct {
        const Self = @This();
        /// Resolved application target, or explicit frontend uncertainty.
        pub const Reference = union(enum) { builtin, declaration: Adapter.Key, invalid };
        /// The syntax distinctions that affect formal positions.
        pub const Node = union(enum) {
            leaf,
            invalid,
            formal: usize,
            /// A parenthesized annotation, which stands where its contents do.
            group: Adapter.Annotation,
            children: []const Adapter.Annotation,
            /// A record's field types, and the annotation after its `..`.
            record: struct { fields: []const Adapter.Annotation, ext: ?Adapter.Annotation },
            /// A tag union's tags' payload types, and the annotation after
            /// its `..`.
            tag_union: struct { payloads: []const Adapter.Annotation, ext: ?Adapter.Annotation },
            function: struct { args: []const Adapter.Annotation, ret: Adapter.Annotation },
            apply: struct { reference: Reference, args: []const Adapter.Annotation },
        };
        const Declaration = struct {
            key: Adapter.Key,
            /// Null for a declaration an earlier analysis solved.
            body: ?Adapter.Annotation = null,
            /// Whether a reference stands for the body itself: an alias, but
            /// not a nominal type.
            transparent: bool = false,
            /// What an earlier analysis solved, borrowed from the frontend;
            /// null for a declaration this analysis solves.
            solved: ?[]const Positions = null,
            /// The positions this analysis solves.
            positions: []Positions = &.{},
            /// Declarations whose bodies reference this one, so they are
            /// re-solved whenever its positions grow.
            users: std.ArrayList(usize) = .empty,
            queued: bool = false,

            fn current(self: *const Declaration) []const Positions {
                return self.solved orelse self.positions;
            }
        };
        const Pending = struct { annotation: Adapter.Annotation, positions: Positions };
        const Phase = enum { discover, solve };

        allocator: Allocator,
        adapter: Adapter,
        declarations: std.ArrayList(Declaration) = .empty,
        by_declaration: std.AutoHashMapUnmanaged(Adapter.Key, usize) = .empty,
        pending: std.ArrayList(Pending) = .empty,
        worklist: std.ArrayList(usize) = .empty,
        invalid: bool = false,

        pub fn deinit(self: *Self) void {
            for (self.declarations.items) |*decl| {
                self.allocator.free(decl.positions);
                decl.users.deinit(self.allocator);
            }
            self.declarations.deinit(self.allocator);
            self.by_declaration.deinit(self.allocator);
            self.pending.deinit(self.allocator);
            self.worklist.deinit(self.allocator);
        }

        fn register(self: *Self, key: Adapter.Key) Allocator.Error!?usize {
            if (self.by_declaration.get(key)) |index| return index;
            const registered: Declaration = switch (self.adapter.solved(key)) {
                .invalid => return null,
                .positions => |positions| .{ .key = key, .solved = positions },
                .unknown => unsolved: {
                    const declaration = (try self.adapter.declaration(key)) orelse return null;
                    const positions = try self.allocator.alloc(Positions, declaration.formal_count);
                    @memset(positions, .{});
                    break :unsolved .{ .key = key, .body = declaration.body, .transparent = declaration.transparent, .positions = positions };
                },
            };
            errdefer self.allocator.free(registered.positions);
            const index = self.declarations.items.len;
            try self.by_declaration.put(self.allocator, key, index);
            try self.declarations.append(self.allocator, registered);
            return index;
        }

        fn push(self: *Self, annotation: Adapter.Annotation, positions: Positions) Allocator.Error!void {
            try self.pending.append(self.allocator, .{ .annotation = annotation, .positions = positions });
        }

        fn pushSlice(self: *Self, annotations: []const Adapter.Annotation, positions: Positions) Allocator.Error!void {
            for (annotations) |annotation| try self.push(annotation, positions);
        }

        /// Walk one declaration body. Discovery records usedness and the
        /// declarations each body references; solving joins every
        /// occurrence's position into the formal's equation and reports
        /// whether the declaration's positions grew. An argument whose formal
        /// has no side is still walked: it adds no side, and an application
        /// written there makes the same demands on its record rows.
        fn evaluate(self: *Self, index: usize, phase: Phase) Allocator.Error!bool {
            const key = self.declarations.items[index].key;
            var changed = false;
            self.pending.clearRetainingCapacity();
            try self.push(self.declarations.items[index].body.?, .{ .same = true, .whole_body = self.declarations.items[index].transparent });
            while (self.pending.pop()) |item| {
                switch (try self.adapter.node(key, item.annotation)) {
                    .formal => |formal| {
                        const positions = self.declarations.items[index].positions;
                        const old = positions[formal];
                        const joined = switch (phase) {
                            .discover => old.join(.{ .used = true }),
                            .solve => old.join(item.positions),
                        };
                        changed = changed or @as(u8, @bitCast(old)) != @as(u8, @bitCast(joined));
                        positions[formal] = joined;
                    },
                    .group => |inner| try self.push(inner, item.positions),
                    .children => |children| try self.pushSlice(children, item.positions.nested()),
                    .record => |record| {
                        const inside = item.positions.nested();
                        try self.pushSlice(record.fields, inside);
                        if (record.ext) |ext| {
                            var row = inside;
                            row.record_row = true;
                            try self.push(ext, row);
                        }
                    },
                    .tag_union => |tag_union| {
                        const inside = item.positions.nested();
                        try self.pushSlice(tag_union.payloads, inside);
                        if (tag_union.ext) |ext| {
                            var row = inside;
                            row.tag_row = true;
                            try self.push(ext, row);
                        }
                    },
                    .function => |func| {
                        try self.pushSlice(func.args, item.positions.nested().swap());
                        try self.push(func.ret, item.positions.nested());
                    },
                    .apply => |apply| switch (apply.reference) {
                        .builtin => try self.pushSlice(apply.args, item.positions.nested()),
                        .invalid => self.invalid = true,
                        .declaration => |target_key| {
                            const target_index = (try self.register(target_key)) orelse {
                                self.invalid = true;
                                continue;
                            };
                            if (phase == .discover and self.declarations.items[target_index].solved == null) {
                                const users = &self.declarations.items[target_index].users;
                                // Discovery walks one body at a time, so a
                                // repeated reference repeats the last user.
                                if (users.items.len == 0 or users.items[users.items.len - 1] != index) try users.append(self.allocator, index);
                            }
                            const target_positions = self.declarations.items[target_index].current();
                            if (target_positions.len != apply.args.len) {
                                self.invalid = true;
                                continue;
                            }
                            for (apply.args, target_positions) |arg, target| {
                                // An unused formal's actual is retained in the
                                // reference's argument storage at the
                                // reference's own position. Usedness is
                                // complete before solving begins.
                                const argument_positions = if (phase == .discover or target.isUnused()) item.positions.nested() else target.compose(item.positions);
                                try self.push(arg, argument_positions);
                            }
                        },
                    },
                    .leaf => {},
                    .invalid => self.invalid = true,
                }
            }
            return changed;
        }

        fn enqueue(self: *Self, index: usize) Allocator.Error!void {
            const decl = &self.declarations.items[index];
            if (decl.queued) return;
            decl.queued = true;
            try self.worklist.append(self.allocator, index);
        }

        fn solve(self: *Self) Allocator.Error!void {
            // Discover every declaration and every source-formal occurrence
            // before any position equation is solved, so an equation that is
            // still empty never reads as an unused formal.
            var index: usize = 0;
            while (index < self.declarations.items.len and !self.invalid) : (index += 1) {
                if (self.declarations.items[index].solved == null) _ = try self.evaluate(index, .discover);
            }
            if (self.invalid) return;
            // Least fixed point: positions only grow, each formal has two
            // sides and two row facts to gain, and a declaration is re-solved
            // only when one it references grew.
            for (self.declarations.items, 0..) |*decl, decl_index| {
                if (decl.solved == null) try self.enqueue(decl_index);
            }
            while (self.worklist.pop()) |decl_index| {
                self.declarations.items[decl_index].queued = false;
                if (!try self.evaluate(decl_index, .solve)) continue;
                for (self.declarations.items[decl_index].users.items) |user| try self.enqueue(user);
            }
            std.debug.assert(!self.invalid);
        }

        /// Solve the declarations `key` reaches that the frontend has not
        /// filed. False when `key` is rejected: its positions reach a
        /// rejected declaration, reference or arity, and the analysis solves
        /// nothing.
        pub fn analyze(self: *Self, key: Adapter.Key) Allocator.Error!bool {
            if (try self.register(key) == null) return false;
            try self.solve();
            return !self.invalid;
        }

        /// The declarations a successful analysis solved, the root first.
        pub fn solution(self: *Self) Solution {
            std.debug.assert(!self.invalid);
            return .{ .declarations = self.declarations.items };
        }

        /// Iterates the declarations an analysis solved.
        pub const Solution = struct {
            declarations: []Declaration,

            /// The next declaration's positions, whose ownership moves to
            /// the caller.
            pub fn next(self: *Solution) ?struct { key: Adapter.Key, positions: []Positions } {
                while (self.declarations.len != 0) {
                    const decl = &self.declarations[0];
                    self.declarations = self.declarations[1..];
                    if (decl.solved != null) continue;
                    const positions = decl.positions;
                    decl.positions = &.{};
                    return .{ .key = decl.key, .positions = positions };
                }
                return null;
            }
        };

        /// Create an analysis using a frontend's explicit declaration adapter.
        pub fn init(allocator: Allocator, adapter: Adapter) Self {
            return .{ .allocator = allocator, .adapter = adapter };
        }
    };
}

/// Only the entire signature's function return is adapter-reachable.
pub fn functionReturnReach(reach: anytype) @TypeOf(reach) {
    return if (reach == .signature) .result else .nested;
}

/// A program for the solver tests: declarations of one formal each.
const TestProgram = struct {
    /// The declaration each body applies to its formal, if any: declaration
    /// `i` is `Di(a) := Dj(a) -> a`, or `Di(a) := a -> a` for none.
    references: []const ?usize,
    filed: []?[]Positions,
    /// The annotations visited.
    visits: usize = 0,

    const Test = Solver(TestAdapter);
    const TestAdapter = struct {
        program: *TestProgram,

        pub const Key = usize;
        /// A declaration's body, the application it takes as its argument,
        /// or its formal.
        pub const Annotation = enum { body, reference, formal };

        pub fn solved(self: *const TestAdapter, key: Key) Solved {
            return if (self.program.filed[key]) |positions| .{ .positions = positions } else .unknown;
        }

        pub fn declaration(_: *TestAdapter, _: Key) Allocator.Error!?struct { body: Annotation, formal_count: usize, transparent: bool } {
            return .{ .body = .body, .formal_count = 1, .transparent = false };
        }

        pub fn node(self: *TestAdapter, key: Key, annotation: Annotation) Allocator.Error!Test.Node {
            self.program.visits += 1;
            return switch (annotation) {
                .body => .{ .function = .{ .args = if (self.program.references[key] != null) &.{.reference} else &.{.formal}, .ret = .formal } },
                .reference => .{ .apply = .{ .reference = .{ .declaration = self.program.references[key].? }, .args = &.{.formal} } },
                .formal => .{ .formal = 0 },
            };
        }
    };

    fn positionsOf(self: *TestProgram, allocator: Allocator, key: usize) Allocator.Error![]const Positions {
        if (self.filed[key]) |positions| return positions;
        var analysis = Test.init(allocator, .{ .program = self });
        defer analysis.deinit();
        if (!try analysis.analyze(key)) unreachable; // every reference in the test program is valid
        var solution = analysis.solution();
        while (solution.next()) |declared| {
            std.debug.assert(self.filed[declared.key] == null);
            self.filed[declared.key] = declared.positions;
        }
        return self.filed[key].?;
    }
};

test "solving every declaration of a chain visits each body a constant number of times" {
    const allocator = std.testing.allocator;
    const count = 200;
    var references: [count]?usize = undefined;
    for (&references, 0..) |*reference, index| reference.* = if (index + 1 < count) index + 1 else null;

    // Asking for the chain's head first solves every declaration in one
    // analysis; asking for its tail first solves each from the one before.
    for ([_]bool{ false, true }) |tail_first| {
        var filed: [count]?[]Positions = @splat(null);
        defer for (filed) |positions| if (positions) |slice| allocator.free(slice);
        var program: TestProgram = .{ .references = &references, .filed = &filed };
        for (0..count) |step| {
            const positions = try program.positionsOf(allocator, if (tail_first) count - 1 - step else step);
            try std.testing.expect(positions[0].isInvariant());
        }
        try std.testing.expect(program.visits <= 20 * count);
    }
}

test "declarations of a cycle get the same positions whichever is analyzed first" {
    const allocator = std.testing.allocator;
    const references = [_]?usize{ 1, 2, 0 };
    for (0..references.len) |first| {
        var filed: [references.len]?[]Positions = @splat(null);
        defer for (filed) |positions| if (positions) |slice| allocator.free(slice);
        var program: TestProgram = .{ .references = &references, .filed = &filed };
        for (0..references.len) |step| {
            const positions = try program.positionsOf(allocator, (first + step) % references.len);
            try std.testing.expect(positions[0].isInvariant());
        }
    }
}
