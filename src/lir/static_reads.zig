//! Folds reads of static data whose contents the program already states.
//!
//! A constant record, tuple or tag is one immutable datum that every use
//! reads (design.md "Compile-Time Evaluation"). Its initializer is
//! straight-line LIR that names each tag, field and number in it, so a read
//! of a discriminant, a number or a payload-free tag out of the datum is that
//! literal, and a switch on such a discriminant has one arm. `Shapes` holds
//! what the initializers say, computed once before any procedure is
//! rewritten; the rewrite then reads nothing outside its own procedure. It
//! follows a datum through the records and tags the procedure itself puts it
//! in, as a call's defaulted options are.
//!
//! Later passes see an ordinary literal or tag: the arms a known tag rules
//! out are gone before tag-case fusion, scalarization and range proving look
//! at the procedure. A read of anything else, such as a string or a list,
//! stays a read of the datum, which allocates nothing.
//!
//! The value of a selected root is what compile-time evaluation produced,
//! not what its initializer says, and its evaluation can fail, so such a
//! datum has no shape here (`StaticDataValue.compile_time_root`).

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const LirProgram = core.Program;

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

/// A value inside a static datum.
const NodeId = enum(u32) {
    /// A value nothing is known about.
    unknown = std.math.maxInt(u32),
    _,

    fn at(first: NodeId, offset: usize) NodeId {
        return @fromBackingInt(@intCast(@backingInt(first) + offset));
    }
};

const Node = struct {
    layout_idx: layout.Idx,
    content: union(enum) {
        unknown,
        number: LIR.LiteralValue,
        /// The fields are the nodes from `first`.
        fields: struct { first: NodeId, len: u32 },
        tag: struct {
            variant_index: u32,
            discriminant: u32,
            /// `unknown` for a tag without a payload.
            payload: NodeId,
        },
    },
};

/// What the program's initializers say each static datum holds.
pub const Shapes = struct {
    nodes: std.ArrayList(Node) = .empty,
    /// The node of each static data slot's whole value.
    roots: []NodeId = &.{},

    /// Read the shape of every aggregate datum an initializer builds.
    pub fn compute(allocator: Allocator, store: *const LirStore, layouts: *const layout.Store, values: []const LirProgram.StaticDataValue) Allocator.Error!Shapes {
        var self: Shapes = .{ .roots = try allocator.alloc(NodeId, values.len) };
        errdefer self.deinit(allocator);
        @memset(self.roots, .unknown);
        var definitions = collections.DenseMap(LocalId, CFStmtId).init(allocator);
        defer definitions.deinit();
        var pending = std.ArrayList(Pending).empty;
        defer pending.deinit(allocator);
        for (values, self.roots) |value, *root| {
            if (value.compile_time_root != null) continue;
            const initializer = value.initializer.get() orelse continue;
            switch (layouts.getLayout(value.layout_idx).tag) {
                .struct_, .tag_union => {},
                .scalar, .box, .box_of_zst, .list, .list_of_zst, .closure, .erased_callable, .zst, .ptr, .hole, .dynamic => continue,
            }
            definitions.clearRetainingCapacity();
            const result = try initializerResult(store, initializer, &definitions) orelse continue;
            root.* = @fromBackingInt(@intCast(self.nodes.items.len));
            try self.addNode(allocator, store, &pending, result);
            while (pending.pop()) |item| try self.fill(allocator, store, &definitions, &pending, item);
        }
        return self;
    }

    pub fn deinit(self: *Shapes, allocator: Allocator) void {
        self.nodes.deinit(allocator);
        allocator.free(self.roots);
        self.* = undefined;
    }

    const Pending = struct { local: LocalId, node: NodeId };

    /// The whole value of the static data slot `id`.
    fn rootOf(self: *const Shapes, id: LIR.StaticDataId) NodeId {
        return self.roots[@backingInt(id)];
    }

    /// The field `index` of the struct at `id`.
    fn fieldOf(self: *const Shapes, id: NodeId, index: u32) NodeId {
        if (id == .unknown) return .unknown;
        return switch (self.get(id).content) {
            .fields => |fields| if (index < fields.len) fields.first.at(index) else .unknown,
            .unknown, .number, .tag => .unknown,
        };
    }

    /// The payload of the tag at `id`, when it is of the variant `op` reads.
    fn payloadOf(self: *const Shapes, id: NodeId, op: LIR.RefOp) NodeId {
        return switch (self.get(id).content) {
            .tag => |tag| if (tag.variant_index == op.variant_index and tag.discriminant == op.tag_discriminant) tag.payload else .unknown,
            .unknown, .number, .fields => .unknown,
        };
    }

    fn get(self: *const Shapes, id: NodeId) Node {
        return self.nodes.items[@backingInt(id)];
    }

    fn addNode(self: *Shapes, allocator: Allocator, store: *const LirStore, pending: *std.ArrayList(Pending), local: LocalId) Allocator.Error!void {
        const node: NodeId = @fromBackingInt(@intCast(self.nodes.items.len));
        try self.nodes.append(allocator, .{ .layout_idx = store.getLocal(local).layout_idx, .content = .unknown });
        try pending.append(allocator, .{ .local = local, .node = node });
    }

    fn fill(
        self: *Shapes,
        allocator: Allocator,
        store: *const LirStore,
        definitions: *const collections.DenseMap(LocalId, CFStmtId),
        pending: *std.ArrayList(Pending),
        item: Pending,
    ) Allocator.Error!void {
        const definition = definitions.get(item.local) orelse return;
        const first: NodeId = @fromBackingInt(@intCast(self.nodes.items.len));
        const node = @backingInt(item.node);
        switch (store.getCFStmtImmediate(definition).*) {
            .assign_literal => |assign| switch (assign.value) {
                .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal => self.nodes.items[node].content = .{ .number = assign.value },
                .str_literal, .static_data, .bytes_literal, .proc_ref => {},
            },
            .assign_ref => |assign| if (assign.op.kind == .local and store.getLocal(assign.op.source).layout_idx == self.nodes.items[node].layout_idx) {
                try pending.append(allocator, .{ .local = assign.op.source, .node = item.node });
            },
            .assign_struct => |assign| {
                const fields = store.getLocalSpan(assign.fields);
                self.nodes.items[node].content = .{ .fields = .{ .first = first, .len = @intCast(fields.len) } };
                for (0..fields.len) |index| try self.addNode(allocator, store, pending, GuardedList.at(fields, index));
            },
            .assign_tag => |assign| {
                self.nodes.items[node].content = .{ .tag = .{
                    .variant_index = assign.variant_index,
                    .discriminant = assign.discriminant,
                    .payload = if (assign.payload == null) .unknown else first,
                } };
                if (assign.payload) |payload| try self.addNode(allocator, store, pending, payload);
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }

    /// The local a straight-line initializer returns, with every local's
    /// definition in `definitions`; null for a body of any other form.
    fn initializerResult(store: *const LirStore, initializer: LIR.LirProcSpecId, definitions: *collections.DenseMap(LocalId, CFStmtId)) Allocator.Error!?LocalId {
        var current = store.getProcSpecImmediate(initializer).body.get() orelse return null;
        while (true) {
            const stmt = store.getCFStmtImmediate(current).*;
            if (stmt == .ret) return stmt.ret.value;
            if (body_clone.definedTarget(stmt)) |target| {
                const entry = try definitions.getOrPut(target);
                if (entry.found_existing) return null;
                entry.value_ptr.* = current;
            }
            current = body_clone.linearNextOrNull(stmt) orelse return null;
        }
    }
};

/// Rewrite one procedure's reads of the data `shapes` describes, and take the
/// arm of each switch those reads decide.
pub fn runProc(store: *LirStore, shapes: *const Shapes, proc: LIR.LirProcSpecId, allocator: Allocator) Allocator.Error!void {
    const body = body_clone.rewritableProcBody(store, proc) orelse return;
    var defs: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) };
    defer defs.deinit();
    // Static reads, references, constructors and switches in walk order. Every use of a
    // local bound once is reached only through its definition, so the walk
    // lists the definition first.
    var noted = std.ArrayList(CFStmtId).empty;
    defer noted.deinit(allocator);
    var any_known = false;
    {
        var walk = try body_clone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id).*;
            try body_clone.addStmtDefs(store, &defs, stmt);
            switch (stmt) {
                .assign_literal => |assign| if (assign.value == .static_data and shapes.rootOf(assign.value.static_data.id) != .unknown) {
                    any_known = true;
                    try noted.append(allocator, stmt_id);
                },
                .assign_ref, .assign_struct, .assign_tag, .switch_stmt => try noted.append(allocator, stmt_id),
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .store_struct,
                .store_tag,
                .set_local,
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
    }
    if (!any_known) return;

    var pass: Pass = .{
        .store = store,
        .shapes = shapes,
        .values = collections.DenseMap(LocalId, Value).init(allocator),
        .discriminants = collections.DenseMap(LocalId, u64).init(allocator),
    };
    defer pass.values.deinit();
    defer pass.discriminants.deinit();
    var decided = std.ArrayList(Decided).empty;
    defer decided.deinit(allocator);
    for (noted.items) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id).*;
        if (stmt == .switch_stmt) {
            if (stmt.switch_stmt.continuation != null) continue;
            const value = pass.switchValue(stmt.switch_stmt.cond) orelse continue;
            try decided.append(allocator, .{ .switch_stmt = stmt_id, .arm = selectedArm(store, stmt.switch_stmt, value) });
        } else if (defs.get(body_clone.definedTarget(stmt).?) == 1) {
            try pass.noteDefinition(stmt_id, stmt);
        }
    }
    if (decided.items.len == 0) return;
    try takeDecidedArms(store, body, decided.items, allocator);
    try body_clone.syncJoinPoints(store, proc, allocator);
}

const Decided = struct { switch_stmt: CFStmtId, arm: CFStmtId };

/// Replace each switch with its one possible arm. An arm that another
/// statement also reaches is taken only when it is a bare jump, so no join
/// declaration becomes reachable twice.
fn takeDecidedArms(store: *LirStore, body: CFStmtId, decided: []const Decided, allocator: Allocator) Allocator.Error!void {
    var predecessors = collections.DenseMap(CFStmtId, u32).init(allocator);
    defer predecessors.deinit();
    for (decided) |item| try predecessors.put(item.arm, 0);
    var successors = std.ArrayList(CFStmtId).empty;
    defer successors.deinit(allocator);
    var walk = try body_clone.ReachableStmts.initWithAllocator(store, body, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        successors.clearRetainingCapacity();
        try body_clone.appendSuccessors(store, &successors, stmt_id, allocator);
        for (successors.items) |successor| {
            if (predecessors.getPtr(successor)) |count| count.* += 1;
        }
    }
    // In reverse walk order a switch inside a selected arm is replaced before
    // the switch above it copies that arm into its own place.
    var index = decided.len;
    while (index > 0) {
        index -= 1;
        const item = decided[index];
        const arm = store.getCFStmt(item.arm);
        if (arm != .jump and predecessors.get(item.arm).? != 1) continue;
        try store.replaceCFStmt(item.switch_stmt, arm, store.stmtOrigin(item.arm));
    }
}

fn selectedArm(store: *const LirStore, switch_stmt: @FieldType(LIR.CFStmt, "switch_stmt"), value: u64) CFStmtId {
    const branches = store.getCFSwitchBranches(switch_stmt.branches);
    for (0..branches.len) |index| {
        const branch = GuardedList.at(branches, index);
        if (branch.value == value) return branch.body;
    }
    return switch_stmt.default_branch;
}

/// What a local bound once holds.
const Value = union(enum) {
    /// Part of a static datum.
    static: NodeId,
    /// The struct or tag this statement builds.
    built: CFStmtId,
};

const Pass = struct {
    store: *LirStore,
    shapes: *const Shapes,
    /// What each local bound once holds, where that is known.
    values: collections.DenseMap(LocalId, Value),
    /// The known discriminant each local bound once was read as.
    discriminants: collections.DenseMap(LocalId, u64),

    fn noteDefinition(self: *Pass, stmt_id: CFStmtId, stmt: LIR.CFStmt) Allocator.Error!void {
        const target = body_clone.definedTarget(stmt).?;
        if (stmt == .assign_struct or stmt == .assign_tag) return self.values.put(target, .{ .built = stmt_id });
        if (stmt == .assign_literal) {
            return self.values.put(target, .{ .static = self.shapes.rootOf(stmt.assign_literal.value.static_data.id) });
        }
        const assign = stmt.assign_ref;
        const target_layout = self.store.getLocal(target).layout_idx;
        if (assign.op.kind == .local) {
            if (self.discriminants.get(assign.op.source)) |value| return self.discriminants.put(target, value);
        }
        const source = self.values.get(assign.op.source) orelse return;
        const value: Value = switch (source) {
            .static => |node| switch (assign.op.kind) {
                .local => source,
                .discriminant => return self.replaceDiscriminant(stmt_id, node, target_layout),
                .field => .{ .static = self.shapes.fieldOf(node, assign.op.index) },
                .tag_payload_struct => .{ .static = self.shapes.payloadOf(node, assign.op) },
                .tag_payload => .{ .static = self.shapes.fieldOf(self.shapes.payloadOf(node, assign.op), assign.op.index) },
                .list_reinterpret, .nominal => return,
            },
            .built => |build| if (assign.op.kind == .local) source else self.builtPart(build, assign.op) orelse return,
        };
        switch (value) {
            .built => |build| {
                const built_target = body_clone.definedTarget(self.store.getCFStmtImmediate(build).*).?;
                if (self.store.getLocal(built_target).layout_idx == target_layout) try self.values.put(target, value);
            },
            .static => |id| {
                if (id == .unknown) return;
                const node = self.shapes.get(id);
                if (node.layout_idx != target_layout) return;
                try self.values.put(target, value);
                switch (node.content) {
                    .number => |number| try self.replace(stmt_id, .{ .assign_literal = .{ .target = target, .value = number, .next = assign.next } }),
                    .tag => |tag| if (tag.payload == .unknown) try self.replace(stmt_id, .{ .assign_tag = .{
                        .target = target,
                        .variant_index = tag.variant_index,
                        .discriminant = tag.discriminant,
                        .payload = null,
                        .next = assign.next,
                    } }),
                    .unknown, .fields => {},
                }
            },
        }
    }

    /// What the part of a built struct or tag that `op` reads holds. Each
    /// component is a local, which holds one value only when it is bound
    /// once, as every local in `values` is.
    fn builtPart(self: *const Pass, build: CFStmtId, op: LIR.RefOp) ?Value {
        switch (self.store.getCFStmtImmediate(build).*) {
            .assign_struct => |assign| {
                if (op.kind != .field) return null;
                const fields = self.store.getLocalSpan(assign.fields);
                return if (op.index < fields.len) self.values.get(GuardedList.at(fields, op.index)) else null;
            },
            .assign_tag => |assign| {
                if (assign.variant_index != op.variant_index or assign.discriminant != op.tag_discriminant) return null;
                const payload = self.values.get(assign.payload orelse return null) orelse return null;
                return switch (op.kind) {
                    .tag_payload_struct => payload,
                    .tag_payload => switch (payload) {
                        .static => |node| .{ .static = self.shapes.fieldOf(node, op.index) },
                        .built => |inner| self.builtPart(inner, .field(op.source, op.index)),
                    },
                    .local, .discriminant, .field, .list_reinterpret, .nominal => null,
                };
            },
            else => unreachable, // `noteDefinition` records only struct and tag builds
        }
    }

    fn replaceDiscriminant(self: *Pass, stmt_id: CFStmtId, source: NodeId, target_layout: layout.Idx) Allocator.Error!void {
        const assign = self.store.getCFStmtImmediate(stmt_id).assign_ref;
        const discriminant = switch (self.shapes.get(source).content) {
            .tag => |tag| tag.discriminant,
            .unknown, .number, .fields => return,
        };
        try self.discriminants.put(assign.target, discriminant);
        try self.replace(stmt_id, .{ .assign_literal = .{
            .target = assign.target,
            .value = .{ .i64_literal = .{ .value = discriminant, .layout_idx = target_layout } },
            .next = assign.next,
        } });
    }

    fn replace(self: *Pass, stmt_id: CFStmtId, stmt: LIR.CFStmt) Allocator.Error!void {
        try self.store.replaceCFStmt(stmt_id, stmt, self.store.stmtOrigin(stmt_id));
        self.store.noteStmtShapes(stmt);
    }

    /// The value a switch on `cond` compares with its branches, when a static
    /// datum decides it.
    fn switchValue(self: *const Pass, cond: LocalId) ?u64 {
        if (self.discriminants.get(cond)) |value| return value;
        const source = switch (self.values.get(cond) orelse return null) {
            .static => |node| node,
            .built => return null,
        };
        return switch (self.shapes.get(source).content) {
            .tag => |tag| tag.discriminant,
            .number => |value| switch (value) {
                .i64_literal => |literal| std.math.cast(u64, literal.value),
                .i128_literal, .f64_literal, .f32_literal, .dec_literal => null,
                .str_literal, .static_data, .bytes_literal, .proc_ref => unreachable, // `Shapes.fill` keeps only numbers
            },
            .unknown, .fields => null,
        };
    }
};

test "static data reads declarations are referenced" {
    std.testing.refAllDecls(@This());
}

const testing = std.testing;

/// How `testStaticMatch` reads the datum.
const TestRead = enum {
    /// Straight from the static read.
    direct,
    /// From a record the procedure puts the datum in.
    through_record,
    /// From a datum compile-time evaluation produces.
    evaluated_root,
};

/// What the rewritten procedure still holds.
const TestResult = struct { switches: usize, returned: ?i64 };

/// `match config.limit { Some(n) => n, None => 9 }` where `config` is the
/// static datum `{ limit: Some(7) }`.
fn testStaticMatch(read: TestRead) Allocator.Error!TestResult {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const option = try layouts.putTagUnion(&.{ try layouts.ensureZstLayout(), .u64 });
    const config_layout = try layouts.putStructFields(&.{.{ .index = 0, .layout = option }});

    const seven = try store.addLocal(.{ .layout_idx = .u64 });
    const some = try store.addLocal(.{ .layout_idx = option });
    const built = try store.addLocal(.{ .layout_idx = config_layout });
    var next = try store.addCFStmt(.{ .ret = .{ .value = built } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_struct = .{ .target = built, .fields = try store.addLocalSpan(&.{some}), .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_tag = .{ .target = some, .variant_index = 1, .discriminant = 1, .payload = seven, .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_literal = .{ .target = seven, .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u64 } }, .next = next } }, .test_fixture);
    const initializer = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(next),
        .ret_layout = config_layout,
        .is_static_initializer = true,
    }, .none);

    const config = try store.addLocal(.{ .layout_idx = config_layout });
    const limit = try store.addLocal(.{ .layout_idx = option });
    const discriminant = try store.addLocal(.{ .layout_idx = .u8 });
    const number = try store.addLocal(.{ .layout_idx = .u64 });
    const nine = try store.addLocal(.{ .layout_idx = .u64 });
    const some_arm = try store.addCFStmt(.{ .assign_ref = .{
        .target = number,
        .op = .tagPayloadStruct(limit, 1, 1),
        .next = try store.addCFStmt(.{ .ret = .{ .value = number } }, .test_fixture),
    } }, .test_fixture);
    const none_arm = try store.addCFStmt(.{ .assign_literal = .{
        .target = nine,
        .value = .{ .i64_literal = .{ .value = 9, .layout_idx = .u64 } },
        .next = try store.addCFStmt(.{ .ret = .{ .value = nine } }, .test_fixture),
    } }, .test_fixture);
    next = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = discriminant,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = some_arm }}),
        .default_branch = none_arm,
    } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_ref = .{ .target = discriminant, .op = .discriminant(limit), .next = next } }, .test_fixture);
    if (read == .through_record) {
        const outer = try store.addLocal(.{ .layout_idx = try layouts.putStructFields(&.{.{ .index = 0, .layout = config_layout }}) });
        const inner = try store.addLocal(.{ .layout_idx = config_layout });
        next = try store.addCFStmt(.{ .assign_ref = .{ .target = limit, .op = .field(inner, 0), .next = next } }, .test_fixture);
        next = try store.addCFStmt(.{ .assign_ref = .{ .target = inner, .op = .field(outer, 0), .next = next } }, .test_fixture);
        next = try store.addCFStmt(.{ .assign_struct = .{ .target = outer, .fields = try store.addLocalSpan(&.{config}), .next = next } }, .test_fixture);
    } else {
        next = try store.addCFStmt(.{ .assign_ref = .{ .target = limit, .op = .field(config, 0), .next = next } }, .test_fixture);
    }
    const slot: LIR.StaticDataId = @fromBackingInt(0);
    next = try store.addCFStmt(.{ .assign_literal = .{ .target = config, .value = .{ .static_data = .{ .id = slot } }, .next = next } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = .empty(),
        .body = .some(next),
        .ret_layout = .u64,
    }, .none);

    var shapes = try Shapes.compute(allocator, &store, &layouts, &.{.{
        .initializer = .some(initializer),
        .layout_idx = config_layout,
        .compile_time_root = if (read == .evaluated_root) .{
            .module = .{ .bytes = @splat(0) },
            .root = undefined,
            .const_locator = null,
            .role = .{ .value = .{ .failure_slot = slot, .plan = undefined } },
        } else null,
    }});
    defer shapes.deinit(allocator);
    try runProc(&store, &shapes, proc, allocator);

    var result: TestResult = .{ .switches = 0, .returned = null };
    var walk = try body_clone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| switch (store.getCFStmtImmediate(stmt_id).*) {
        .switch_stmt => result.switches += 1,
        .assign_literal => |assign| if (assign.target == number) {
            result.returned = assign.value.i64_literal.value;
        },
        else => {},
    };
    return result;
}

test "a match on a tag in static data takes its one arm and reads the number in it" {
    const folded: TestResult = .{ .switches = 0, .returned = 7 };
    try testing.expectEqual(folded, try testStaticMatch(.direct));
    try testing.expectEqual(folded, try testStaticMatch(.through_record));
}

test "a match on a compile-time root's value stays, whatever its initializer says" {
    try testing.expectEqual(TestResult{ .switches = 1, .returned = null }, try testStaticMatch(.evaluated_root));
}
