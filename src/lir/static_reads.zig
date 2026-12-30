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
//! at the procedure. An empty list is likewise that literal, which owns no
//! allocation. A read of anything else, such as a string, stays a read of the
//! datum, which allocates nothing.
//!
//! A join parameter that is read by parts, such as a loop's state, may be
//! handed a whole datum. The passes that split such a parameter or fuse a
//! match on it work from the struct or tag each entry builds, so the datum is
//! built there from its parts: what the initializer states is a literal, and
//! the rest is read out of the datum.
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
    /// Whether some part of the value is stated by the initializer: a
    /// number, a tag or an empty list.
    stated: bool = false,
    /// Whether some part of the value is not.
    partial: bool = false,
    content: union(enum) {
        unknown,
        number: LIR.LiteralValue,
        empty_list,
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
        self.summarize();
        return self;
    }

    pub fn deinit(self: *Shapes, allocator: Allocator) void {
        self.nodes.deinit(allocator);
        allocator.free(self.roots);
        self.* = undefined;
    }

    /// Fill in `stated` and `partial`. A value's parts are added after it, so
    /// going backwards reaches them first.
    fn summarize(self: *Shapes) void {
        var index = self.nodes.items.len;
        while (index > 0) {
            index -= 1;
            const node = &self.nodes.items[index];
            switch (node.content) {
                .unknown => node.partial = true,
                .number, .empty_list => node.stated = true,
                .fields => |fields| for (0..fields.len) |field| {
                    const part = self.get(fields.first.at(field));
                    node.stated = node.stated or part.stated;
                    node.partial = node.partial or part.partial;
                },
                .tag => |tag| {
                    node.stated = true;
                    if (tag.payload != .unknown) node.partial = self.get(tag.payload).partial;
                },
            }
        }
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
            .unknown, .number, .empty_list, .tag => .unknown,
        };
    }

    /// The payload of the tag at `id`, when it is of the variant `op` reads.
    fn payloadOf(self: *const Shapes, id: NodeId, op: LIR.RefOp) NodeId {
        return switch (self.get(id).content) {
            .tag => |tag| if (tag.variant_index == op.variant_index and tag.discriminant == op.tag_discriminant) tag.payload else .unknown,
            .unknown, .number, .empty_list, .fields => .unknown,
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
            .assign_list => |assign| if (assign.elems.isEmpty()) {
                self.nodes.items[node].content = .empty_list;
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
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

/// Rewrite one procedure's reads of the data `shapes` describes, take the arm
/// of each switch those reads decide, and build the data that join parameters
/// read by parts are handed.
pub fn runProc(store: *LirStore, layouts: *const layout.Store, shapes: *const Shapes, proc: LIR.LirProcSpecId, allocator: Allocator) Allocator.Error!void {
    const body = body_clone.rewritableProcBody(store, proc) orelse return;
    var defs: body_clone.ReadCounts = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) };
    defer defs.deinit();
    // Static reads, references, constructors, switches and join parameter
    // writes in walk order. Every use of a local bound once is reached only
    // through its definition, so the walk lists the definition first.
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
                .set_local => |set| if (set.mode == .initialize_join_param) try noted.append(allocator, stmt_id),
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .store_struct,
                .store_tag,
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
        .layouts = layouts,
        .shapes = shapes,
        .values = collections.DenseMap(LocalId, Value).init(allocator),
        .discriminants = collections.DenseMap(LocalId, u64).init(allocator),
        .sources = collections.DenseMap(LocalId, CFStmtId).init(allocator),
    };
    defer pass.values.deinit();
    defer pass.discriminants.deinit();
    defer pass.sources.deinit();
    var decided = std.ArrayList(Decided).empty;
    defer decided.deinit(allocator);
    var writes = std.ArrayList(CFStmtId).empty;
    defer writes.deinit(allocator);
    for (noted.items) |stmt_id| {
        const stmt = store.getCFStmtImmediate(stmt_id).*;
        if (stmt == .set_local) {
            if (pass.values.contains(stmt.set_local.value)) try writes.append(allocator, stmt_id);
        } else if (stmt == .switch_stmt) {
            if (stmt.switch_stmt.continuation != null) continue;
            const value = pass.switchValue(stmt.switch_stmt.cond) orelse continue;
            try decided.append(allocator, .{ .switch_stmt = stmt_id, .arm = selectedArm(store, stmt.switch_stmt, value) });
        } else if (defs.get(body_clone.definedTarget(stmt).?) == 1) {
            try pass.noteDefinition(stmt_id, stmt);
        }
    }
    if (writes.items.len != 0) try pass.buildWrittenData(proc, noted.items, writes.items, allocator);
    if (decided.items.len == 0) return;
    try takeDecidedArms(store, body, decided.items, allocator);
    try body_clone.syncJoinPoints(store, proc, allocator);
}

/// The locals read by parts: by a field, payload or discriminant read of the
/// local itself, of an alias of it, or of a join parameter it is written to.
fn readByParts(store: *const LirStore, noted: []const CFStmtId, allocator: Allocator) Allocator.Error!collections.DenseMap(LocalId, void) {
    const Edge = struct { source: LocalId, next: ?usize };
    var by_parts = collections.DenseMap(LocalId, void).init(allocator);
    errdefer by_parts.deinit();
    var edges = std.ArrayList(Edge).empty;
    defer edges.deinit(allocator);
    // The edges to the locals each local's value is copied from.
    var first_edge = collections.DenseMap(LocalId, usize).init(allocator);
    defer first_edge.deinit();
    var pending = std.ArrayList(LocalId).empty;
    defer pending.deinit(allocator);
    for (noted) |stmt_id| {
        const target, const source = switch (store.getCFStmtImmediate(stmt_id).*) {
            .assign_ref => |assign| if (assign.op.kind == .local) .{ assign.target, assign.op.source } else {
                try pending.append(allocator, assign.op.source);
                continue;
            },
            .set_local => |set| .{ set.target, set.value },
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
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
            => continue,
        };
        const entry = try first_edge.getOrPut(target);
        try edges.append(allocator, .{ .source = source, .next = if (entry.found_existing) entry.value_ptr.* else null });
        entry.value_ptr.* = edges.items.len - 1;
    }
    while (pending.pop()) |local| {
        if ((try by_parts.getOrPut(local)).found_existing) continue;
        var next = first_edge.get(local);
        while (next) |index| {
            const edge = edges.items[index];
            try pending.append(allocator, edge.source);
            next = edge.next;
        }
    }
    return by_parts;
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
    layouts: *const layout.Store,
    shapes: *const Shapes,
    /// What each local bound once holds, where that is known.
    values: collections.DenseMap(LocalId, Value),
    /// The known discriminant each local bound once was read as.
    discriminants: collections.DenseMap(LocalId, u64),
    /// The statement that reads each local whose value is static, out of the
    /// datum or as all of it.
    sources: collections.DenseMap(LocalId, CFStmtId),

    fn noteDefinition(self: *Pass, stmt_id: CFStmtId, stmt: LIR.CFStmt) Allocator.Error!void {
        const target = body_clone.definedTarget(stmt).?;
        if (stmt == .assign_struct or stmt == .assign_tag) return self.values.put(target, .{ .built = stmt_id });
        if (stmt == .assign_literal) {
            try self.sources.put(target, stmt_id);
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
                try self.sources.put(target, if (assign.op.kind == .local) self.sources.get(assign.op.source).? else stmt_id);
                switch (node.content) {
                    .number => |number| try self.replace(stmt_id, .{ .assign_literal = .{ .target = target, .value = number, .next = assign.next } }),
                    .tag => |tag| if (tag.payload == .unknown) try self.replace(stmt_id, .{ .assign_tag = .{
                        .target = target,
                        .variant_index = tag.variant_index,
                        .discriminant = tag.discriminant,
                        .payload = null,
                        .next = assign.next,
                    } }),
                    .empty_list => try self.replace(stmt_id, .{ .assign_list = .{ .target = target, .elems = .empty(), .next = assign.next } }),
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
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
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
            => unreachable, // `noteDefinition` records only struct and tag builds
        }
    }

    fn replaceDiscriminant(self: *Pass, stmt_id: CFStmtId, source: NodeId, target_layout: layout.Idx) Allocator.Error!void {
        const assign = self.store.getCFStmtImmediate(stmt_id).assign_ref;
        const discriminant = switch (self.shapes.get(source).content) {
            .tag => |tag| tag.discriminant,
            .unknown, .number, .empty_list, .fields => return,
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
            .unknown, .empty_list, .fields => null,
        };
    }

    /// Build each static struct or tag that `writes` hand a join parameter
    /// read by parts, whole or as part of a value the procedure builds.
    fn buildWrittenData(self: *Pass, proc: LIR.LirProcSpecId, noted: []const CFStmtId, writes: []const CFStmtId, allocator: Allocator) Allocator.Error!void {
        var by_parts = try readByParts(self.store, noted, allocator);
        defer by_parts.deinit();
        var new_locals = std.ArrayList(LocalId).empty;
        defer new_locals.deinit(allocator);
        var seen = collections.DenseMap(CFStmtId, void).init(allocator);
        defer seen.deinit();
        // The statement that gives each datum built here its value.
        var built = collections.DenseMap(LocalId, CFStmtId).init(allocator);
        defer built.deinit();
        var pending = std.ArrayList(LocalId).empty;
        defer pending.deinit(allocator);
        for (writes) |write| {
            const set = self.store.getCFStmtImmediate(write).set_local;
            if (by_parts.contains(set.target)) try pending.append(allocator, set.value);
        }
        while (pending.pop()) |local| switch (self.values.get(local) orelse continue) {
            .built => |build| {
                if ((try seen.getOrPut(build)).found_existing) continue;
                switch (self.store.getCFStmtImmediate(build).*) {
                    .assign_struct => |assign| {
                        const fields = self.store.getLocalSpan(assign.fields);
                        for (0..fields.len) |index| try pending.append(allocator, GuardedList.at(fields, index));
                    },
                    .assign_tag => |assign| if (assign.payload) |payload| try pending.append(allocator, payload),
                    .init_uninitialized,
                    .assign_ref,
                    .assign_literal,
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
                    => unreachable, // `noteDefinition` records only struct and tag builds
                }
            },
            .static => {
                const source = self.sources.get(local).?;
                if ((try seen.getOrPut(source)).found_existing) continue;
                try self.buildDatum(source, &built, &new_locals, allocator);
            },
        };
        if (built.count() != 0) try self.buildTagsInParams(proc, writes, &built, allocator);
        if (new_locals.items.len == 0) return;
        try body_clone.addFrameLocals(self.store, self.layouts, proc, new_locals.items, allocator);
    }

    /// Have each tag in `built` that is only handed to a join parameter define
    /// that parameter itself, as lowering has every tag it hands to a join.
    /// Tag-case fusion reads an edge's variant from the statement that defines
    /// the parameter.
    fn buildTagsInParams(self: *Pass, proc: LIR.LirProcSpecId, writes: []const CFStmtId, built: *const collections.DenseMap(LocalId, CFStmtId), allocator: Allocator) Allocator.Error!void {
        var counted: ?body_clone.ReadCounts = null;
        defer if (counted) |*reads| reads.deinit();
        for (writes) |write| {
            const set = self.store.getCFStmtImmediate(write).set_local;
            if (set.mode != .initialize_join_param) continue;
            const build = built.get(set.value) orelse continue;
            var stmt = self.store.getCFStmtImmediate(build).*;
            if (stmt != .assign_tag or stmt.assign_tag.next != write) continue;
            if (self.store.getLocal(set.target).layout_idx != self.store.getLocal(set.value).layout_idx) continue;
            if (counted == null) counted = try body_clone.countReachableReadsWithAllocator(self.store, self.store.getProcSpecImmediate(proc).body.get().?, allocator);
            if (counted.?.get(set.value) != 1) continue;
            stmt.assign_tag.target = set.target;
            stmt.assign_tag.next = set.next;
            try self.replace(build, stmt);
        }
    }

    /// Replace the statement that reads a static struct or tag with one that
    /// builds it from its parts, when the initializer states any of them.
    /// `built` receives the statement that builds the whole.
    fn buildDatum(self: *Pass, source: CFStmtId, built: *collections.DenseMap(LocalId, CFStmtId), new_locals: *std.ArrayList(LocalId), allocator: Allocator) Allocator.Error!void {
        const Part = struct { node: NodeId, target: LocalId, read: LIR.CFStmt };
        const read = self.store.getCFStmtImmediate(source).*;
        const target = body_clone.definedTarget(read).?;
        const whole = self.values.get(target).?.static;
        switch (self.shapes.get(whole).content) {
            .fields => {},
            .tag => |tag| if (tag.payload == .unknown and read != .assign_literal) return, // already the literal tag
            .unknown, .number, .empty_list => return,
        }
        if (!self.shapes.get(whole).stated or self.shapes.get(whole).layout_idx != self.store.getLocal(target).layout_idx) return;

        // Reads run from the whole towards its parts, then builds from the
        // parts towards the whole.
        var reads = std.ArrayList(LIR.CFStmt).empty;
        defer reads.deinit(allocator);
        var builds = std.ArrayList(LIR.CFStmt).empty;
        defer builds.deinit(allocator);
        var pending = std.ArrayList(Part).empty;
        defer pending.deinit(allocator);
        var fields_scratch = std.ArrayList(LocalId).empty;
        defer fields_scratch.deinit(allocator);
        const next = body_clone.linearNext(read);
        try pending.append(allocator, .{ .node = whole, .target = target, .read = read });
        while (pending.pop()) |part| {
            const node = self.shapes.get(part.node);
            if (node.partial and !node.stated) {
                try builds.append(allocator, part.read);
                continue;
            }
            switch (node.content) {
                .unknown => unreachable, // `summarize` marks it partial and not stated
                .number => |number| try builds.append(allocator, .{ .assign_literal = .{ .target = part.target, .value = number, .next = next } }),
                .empty_list => try builds.append(allocator, .{ .assign_list = .{ .target = part.target, .elems = .empty(), .next = next } }),
                .fields => |fields| {
                    const datum = if (node.partial) try self.readWhole(part.read, node.layout_idx, &reads, new_locals, allocator) else part.target;
                    fields_scratch.clearRetainingCapacity();
                    for (0..fields.len) |index| {
                        const field = fields.first.at(index);
                        const local = try self.newLocal(self.shapes.get(field).layout_idx, new_locals, allocator);
                        try fields_scratch.append(allocator, local);
                        try pending.append(allocator, .{
                            .node = field,
                            .target = local,
                            .read = .{ .assign_ref = .{ .target = local, .op = .field(datum, @intCast(index)), .next = next } },
                        });
                    }
                    try builds.append(allocator, .{ .assign_struct = .{ .target = part.target, .fields = try self.store.addLocalSpan(fields_scratch.items), .next = next } });
                },
                .tag => |tag| {
                    const payload = if (tag.payload == .unknown) null else try self.newLocal(self.shapes.get(tag.payload).layout_idx, new_locals, allocator);
                    if (payload) |local| {
                        const datum = if (node.partial) try self.readWhole(part.read, node.layout_idx, &reads, new_locals, allocator) else part.target;
                        try pending.append(allocator, .{
                            .node = tag.payload,
                            .target = local,
                            .read = .{ .assign_ref = .{ .target = local, .op = .tagPayloadStruct(datum, @intCast(tag.variant_index), @intCast(tag.discriminant)), .next = next } },
                        });
                    }
                    try builds.append(allocator, .{ .assign_tag = .{
                        .target = part.target,
                        .variant_index = tag.variant_index,
                        .discriminant = tag.discriminant,
                        .payload = payload,
                        .next = next,
                    } });
                },
            }
        }

        const origin = self.store.stmtOrigin(source);
        var following = next;
        for (builds.items, 0..) |build, index| {
            var stmt = build;
            body_clone.setLinearNext(&stmt, following);
            const last = index + 1 == builds.items.len and reads.items.len == 0;
            if (last) try self.replace(source, stmt) else following = try self.store.addCFStmt(stmt, origin);
            // The whole is the first part taken up.
            if (index == 0) try built.put(target, if (last) source else following);
            if (last) return;
        }
        var index = reads.items.len;
        while (index > 0) {
            index -= 1;
            var stmt = reads.items[index];
            body_clone.setLinearNext(&stmt, following);
            if (index == 0) return self.replace(source, stmt);
            following = try self.store.addCFStmt(stmt, origin);
        }
    }

    /// Have `read` define a new local, for reading parts out of it.
    fn readWhole(self: *Pass, read: LIR.CFStmt, layout_idx: layout.Idx, reads: *std.ArrayList(LIR.CFStmt), new_locals: *std.ArrayList(LocalId), allocator: Allocator) Allocator.Error!LocalId {
        const local = try self.newLocal(layout_idx, new_locals, allocator);
        var stmt = read;
        switch (stmt) {
            .assign_literal => |*assign| assign.target = local,
            .assign_ref => |*assign| assign.target = local,
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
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
            => unreachable, // static data is read by these two statements only
        }
        try reads.append(allocator, stmt);
        return local;
    }

    fn newLocal(self: *Pass, layout_idx: layout.Idx, new_locals: *std.ArrayList(LocalId), allocator: Allocator) Allocator.Error!LocalId {
        const local = try self.store.addLocal(.{ .layout_idx = layout_idx });
        try new_locals.append(allocator, local);
        return local;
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
    const slot: LIR.StaticDataId = @fromBackingInt(1);
    next = try store.addCFStmt(.{ .assign_literal = .{ .target = config, .value = .{ .static_data = .{ .id = slot } }, .next = next } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = .empty(),
        .body = .some(next),
        .ret_layout = .u64,
    }, .none);

    var shapes = try Shapes.compute(allocator, &store, &layouts, &.{
        .{ .initializer = .none, .layout_idx = .str },
        .{
            .initializer = .some(initializer),
            .layout_idx = config_layout,
            .compile_time_root = if (read == .evaluated_root) .{
                .module = .{ .bytes = @splat(0) },
                .root = undefined,
                .const_locator = null,
                .role = .{ .value = .{ .failure_slot = slot, .plan = undefined } },
            } else null,
        },
    });
    defer shapes.deinit(allocator);
    try runProc(&store, &layouts, &shapes, proc, allocator);

    var result: TestResult = .{ .switches = 0, .returned = null };
    var walk = try body_clone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| switch (store.getCFStmtImmediate(stmt_id).*) {
        .switch_stmt => result.switches += 1,
        .assign_literal => |assign| if (assign.target == number) {
            result.returned = assign.value.i64_literal.value;
        },
        .init_uninitialized,
        .assign_ref,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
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

/// How `testStaticJoinState` uses the join parameter it hands a datum.
const TestParamUse = enum { by_parts, whole };

/// The statements that build or read the datum in the rewritten procedure.
const TestStateCounts = struct { structs: usize, tags: usize, empty_lists: usize, numbers: usize, field_reads: usize };

/// A join whose record parameter is handed the static datum
/// `{ items: [], name, step: Some(7) }`. The initializer reads `name` from
/// another datum, so it does not state it.
fn testStaticJoinState(use: TestParamUse) Allocator.Error!TestStateCounts {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const option = try layouts.putTagUnion(&.{ try layouts.ensureZstLayout(), .u64 });
    const items_layout = try layouts.insertList(.u64);
    const state_layout = try layouts.putStructFields(&.{
        .{ .index = 0, .layout = items_layout },
        .{ .index = 1, .layout = .str },
        .{ .index = 2, .layout = option },
    });

    const items = try store.addLocal(.{ .layout_idx = items_layout });
    const name = try store.addLocal(.{ .layout_idx = .str });
    const seven = try store.addLocal(.{ .layout_idx = .u64 });
    const step = try store.addLocal(.{ .layout_idx = option });
    const built = try store.addLocal(.{ .layout_idx = state_layout });
    var next = try store.addCFStmt(.{ .ret = .{ .value = built } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_struct = .{ .target = built, .fields = try store.addLocalSpan(&.{ items, name, step }), .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_tag = .{ .target = step, .variant_index = 1, .discriminant = 1, .payload = seven, .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_literal = .{ .target = seven, .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u64 } }, .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_literal = .{ .target = name, .value = .{ .static_data = .{ .id = @fromBackingInt(1) } }, .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_list = .{ .target = items, .elems = .empty(), .next = next } }, .test_fixture);
    const initializer = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(next),
        .ret_layout = state_layout,
        .is_static_initializer = true,
    }, .none);

    const datum = try store.addLocal(.{ .layout_idx = state_layout });
    const param = try store.addLocal(.{ .layout_idx = state_layout });
    const read = try store.addLocal(.{ .layout_idx = items_layout });
    const join: LIR.JoinPointId = @fromBackingInt(1);
    const result = if (use == .by_parts) read else param;
    var body = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    if (use == .by_parts) body = try store.addCFStmt(.{ .assign_ref = .{ .target = read, .op = .field(param, 0), .next = body } }, .test_fixture);
    var entry = try store.addCFStmt(.{ .jump = .{ .target = join } }, .test_fixture);
    entry = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = datum, .mode = .initialize_join_param, .next = entry } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = datum, .value = .{ .static_data = .{ .id = @fromBackingInt(1) } }, .next = entry } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = .empty(),
        .body = .some(try store.addCFStmt(.{ .join = .{ .id = join, .params = try store.addLocalSpan(&.{param}), .body = body, .remainder = entry } }, .test_fixture)),
        .frame_locals = try store.addLocalSpan(&.{ datum, param, read }),
        .ret_layout = store.getLocal(result).layout_idx,
    }, .none);

    var shapes = try Shapes.compute(allocator, &store, &layouts, &.{
        .{ .initializer = .none, .layout_idx = .str },
        .{ .initializer = .some(initializer), .layout_idx = state_layout },
    });
    defer shapes.deinit(allocator);
    try runProc(&store, &layouts, &shapes, proc, allocator);

    var counts: TestStateCounts = .{ .structs = 0, .tags = 0, .empty_lists = 0, .numbers = 0, .field_reads = 0 };
    var walk = try body_clone.ReachableStmts.initWithAllocator(&store, store.getProcSpecImmediate(proc).body.get().?, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| switch (store.getCFStmtImmediate(stmt_id).*) {
        .assign_struct => counts.structs += 1,
        .assign_tag => counts.tags += 1,
        .assign_list => counts.empty_lists += 1,
        .assign_literal => |assign| counts.numbers += @intFromBool(assign.value == .i64_literal),
        .assign_ref => |assign| counts.field_reads += @intFromBool(assign.target != read),
        .init_uninitialized,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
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
    };
    return counts;
}

test "a static datum handed to a join parameter read by parts is built from its parts" {
    const counts = try testStaticJoinState(.by_parts);
    try testing.expectEqual(1, counts.structs);
    try testing.expectEqual(1, counts.tags);
    try testing.expectEqual(1, counts.empty_lists);
    try testing.expectEqual(1, counts.numbers);
    // Only the string is read out of the datum.
    try testing.expectEqual(1, counts.field_reads);
}

test "a static datum handed to a join parameter used whole stays the datum" {
    const counts = try testStaticJoinState(.whole);
    try testing.expectEqual(0, counts.structs + counts.tags + counts.empty_lists + counts.numbers + counts.field_reads);
}

test "a static tag handed to a join parameter that is matched is built in the parameter" {
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const option = try layouts.putTagUnion(&.{ try layouts.ensureZstLayout(), .u64 });

    const seven = try store.addLocal(.{ .layout_idx = .u64 });
    const built = try store.addLocal(.{ .layout_idx = option });
    var next = try store.addCFStmt(.{ .ret = .{ .value = built } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_tag = .{ .target = built, .variant_index = 1, .discriminant = 1, .payload = seven, .next = next } }, .test_fixture);
    next = try store.addCFStmt(.{ .assign_literal = .{ .target = seven, .value = .{ .i64_literal = .{ .value = 7, .layout_idx = .u64 } }, .next = next } }, .test_fixture);
    const initializer = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = .empty(),
        .body = .some(next),
        .ret_layout = option,
        .is_static_initializer = true,
    }, .none);

    const datum = try store.addLocal(.{ .layout_idx = option });
    const param = try store.addLocal(.{ .layout_idx = option });
    const read = try store.addLocal(.{ .layout_idx = .u32 });
    const join: LIR.JoinPointId = @fromBackingInt(1);
    var body = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    body = try store.addCFStmt(.{ .assign_ref = .{ .target = read, .op = .discriminant(param), .next = body } }, .test_fixture);
    const jump = try store.addCFStmt(.{ .jump = .{ .target = join } }, .test_fixture);
    var entry = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = datum, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    entry = try store.addCFStmt(.{ .assign_literal = .{ .target = datum, .value = .{ .static_data = .{ .id = @fromBackingInt(1) } }, .next = entry } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = .empty(),
        .body = .some(try store.addCFStmt(.{ .join = .{ .id = join, .params = try store.addLocalSpan(&.{param}), .body = body, .remainder = entry } }, .test_fixture)),
        .frame_locals = try store.addLocalSpan(&.{ datum, param, read }),
        .ret_layout = .u32,
    }, .none);

    var shapes = try Shapes.compute(allocator, &store, &layouts, &.{
        .{ .initializer = .none, .layout_idx = .str },
        .{ .initializer = .some(initializer), .layout_idx = option },
    });
    defer shapes.deinit(allocator);
    try runProc(&store, &layouts, &shapes, proc, allocator);

    // The payload's literal, then the tag in the parameter, then the jump.
    const payload = store.getCFStmt(entry);
    try testing.expectEqual(7, payload.assign_literal.value.i64_literal.value);
    const tag = store.getCFStmt(payload.assign_literal.next).assign_tag;
    try testing.expectEqual(param, tag.target);
    try testing.expectEqual(payload.assign_literal.target, tag.payload.?);
    try testing.expectEqual(jump, tag.next);
}
