//! Productivity of SpecConstr's direct-call inlining, decided by crossing
//! queries.
//!
//! The value-aware clone simplifies a known value in a few places: a `match`
//! on a known tag selects its arm, a call of a known callable inlines the
//! callable, a loop entered with a known constructor scalarizes it, and a
//! field or item read of a known record or tuple takes the part without
//! building the aggregate. Inlining a direct call pays for its copied body
//! only when a known value crosses the call's boundary and meets such a
//! consumer on the other side: a known part of an argument or capture meets
//! one inside the callee's extent (or, through the callee's result, in the
//! caller's continuation), or a part the callee builds on every path that
//! returns meets one in the caller's continuation.
//!
//! Nothing is summarized for the whole program. `Index` is built once per
//! SpecConstr run, in time linear in the program: the call graph's strongly
//! connected components, each source expression's owning function, and every
//! use of every expression and local. A `Session` answers queries at call
//! sites, each one a forward walk from the crossing value that follows only
//! parts the clone actually knows. See design.md "SpecConstr And Loop
//! Scalarization".

const std = @import("std");
const collections = @import("collections");
const Common = @import("../common.zig");
const Ast = @import("ast.zig");
const Mono = @import("../monotype/ast.zig");
const WrapperBody = @import("wrapper_body.zig");
const names = @import("check").CheckedNames;

const Allocator = std.mem.Allocator;
const GuardedList = collections.GuardedList;

/// A consumer that gains when it meets a known value.
pub const Consumer = enum {
    match,
    call,
    /// A loop's initial value. The loop clone specializes its fixed point
    /// on a known tag or callable state. Join scalarization splits record-
    /// and tuple-typed loop state into its fields whatever they hold, so a
    /// known record or tuple gains nothing here; the walk follows its
    /// fields through the loop variable to the consumers that read them.
    loop,
    /// A field or item read, or a record or tuple pattern. Neither argument
    /// nor result field/item reads make an inline productive by themselves: a
    /// call-pattern worker already takes a known record or tuple argument
    /// apart, and returning a record or tuple of opaque values is a flat value
    /// return whose fields the caller reads directly. Records and tuples still
    /// count as `known_parts` so the walk descends through their fields to any
    /// `match`, `call`, or `loop` on a known tag or callable inside them.
    project,
};

/// A set of consumers.
pub const Consumers = std.EnumSet(Consumer);

/// The consumers a known argument or capture can meet.
pub const argument_consumers: Consumers = .initMany(&.{ .match, .call, .loop });

/// The consumers a part of a call's result can meet.
pub const result_consumers: Consumers = .initMany(&.{ .match, .call, .loop });

/// Every consumer. A part some consumer gains from is known structure, which
/// a walk follows into and through.
pub const known_parts: Consumers = .full;

/// One step from a value into a part of it. Field and tag labels are
/// interned, so equal labels have equal ids, and a read meets the part it
/// names by label whatever type a row coercion shows the part at.
pub const Step = struct {
    kind: Kind,
    label: u32,
    index: u32,

    /// What kind of part a step names.
    pub const Kind = enum(u8) { field, item, payload, capture };

    /// The record field `name`.
    pub fn field(name: names.RecordFieldNameId) Step {
        return .{ .kind = .field, .label = @backingInt(name), .index = 0 };
    }

    /// Item `index` of a tuple.
    pub fn item(index: u32) Step {
        return .{ .kind = .item, .label = 0, .index = index };
    }

    /// Payload `index` of tag `tag`.
    pub fn payload(tag: names.TagNameId, index: u32) Step {
        return .{ .kind = .payload, .label = @backingInt(tag), .index = index };
    }

    /// Capture slot `slot` of a value of function `fn_id`.
    pub fn capture(fn_id: Ast.FnId, slot: u32) Step {
        return .{ .kind = .capture, .label = @backingInt(fn_id), .index = slot };
    }

    /// Whether `a` and `b` name the same part.
    pub fn eql(a: Step, b: Step) bool {
        return a.kind == b.kind and a.label == b.label and a.index == b.index;
    }

    /// Whether this step names record field `name`.
    pub fn isField(self: Step, name: names.RecordFieldNameId) bool {
        return self.kind == .field and self.label == @backingInt(name);
    }

    /// Whether this step names tuple item `index`.
    pub fn isItem(self: Step, index: u32) bool {
        return self.kind == .item and self.index == index;
    }

    /// Whether this step names payload `index` of tag `tag`.
    pub fn isPayload(self: Step, tag: names.TagNameId, index: u32) bool {
        return self.kind == .payload and self.label == @backingInt(tag) and self.index == index;
    }
};

/// A parameter or capture of a function.
pub const Slot = struct {
    kind: Kind,
    index: u32,

    /// Whether a slot is a parameter or a capture.
    pub const Kind = enum(u8) { arg, capture };
};

/// An interned path of steps from a seed's root; `root` is the seed itself.
pub const PathId = enum(u32) { root = 0, _ };

/// How the code around an expression consumes its value. Lifted bodies share
/// expression nodes, within a body and across bodies, so a node can have
/// several parents; each use belongs to one body.
const Use = union(enum) {
    stop,
    /// The parent's value is this value.
    same: Ast.ExprId,
    /// The parent reads a part of this value: a field or tuple access.
    receiver: Ast.ExprId,
    /// The parent is a constructor holding this value at `step`. `loop` is
    /// the innermost loop enclosing the parent in this body, if any.
    operand: struct { parent: Ast.ExprId, step: Step, loop: collections.OptionalU32 },
    /// The parent is a record update of this value.
    update_base: struct { parent: Ast.ExprId, loop: collections.OptionalU32 },
    /// A pattern binds this value.
    pattern: Ast.PatId,
    /// A recursive binding's pattern binds this value, which may read the
    /// binding: a back edge.
    rec_pattern: Ast.PatId,
    scrutinee: Ast.ExprId,
    callee: Ast.ExprId,
    proc_arg: struct { call: Ast.ExprId, callee: Ast.FnId, slot: Slot },
    /// Argument `index` of a call of a function value.
    value_arg: struct { call: Ast.ExprId, index: u32 },
    loop_init: struct { loop: Ast.ExprId, local: Ast.LocalId },
    /// A jump or `continue` value. `loop` is the loop a back edge re-enters.
    into_local: struct { local: Ast.LocalId, loop: ?Ast.ExprId },
    result,
};

const UseRow = struct { body: u32, use: Use, next: collections.OptionalU32 };

const LocalUseRow = struct { body: u32, expr: Ast.ExprId, next: collections.OptionalU32 };

const LoopKey = struct { body: u32, loop: u32 };

const SlotKey = struct { body: u32, local: Ast.LocalId };

const ConstructionKey = struct { builder: u32, built: Ast.FnId };

/// The program-wide data every query reads. Built once, before any clone or
/// discovery task runs, and read-only afterwards, so tasks on any thread
/// share it.
pub const Index = struct {
    gpa: Allocator,
    /// Each original function's source body.
    bodies: []const ?Ast.ExprId,
    /// The first use of each source expression, by expression id, in a
    /// list of every body's uses of it; absent for an expression no body
    /// uses. Read for any expression a walk reaches, so it starts cleared
    /// to absent (zero).
    use_head: []collections.OptionalU32,
    uses: std.ArrayList(UseRow) = .empty,
    local_use_head: collections.DenseMapUnmanaged(Ast.LocalId, u32) = .empty,
    local_use_rows: std.ArrayList(LocalUseRow) = .empty,
    /// The loop enclosing each loop of each body, absent for an outermost one.
    enclosing_loop: std.AutoHashMapUnmanaged(LoopKey, collections.OptionalU32) = .empty,
    /// Locals bound once by a plain binding, to their value; null for a
    /// local bound more than once or recursively.
    defs: collections.DenseMapUnmanaged(Ast.LocalId, collections.OptionalId(Ast.ExprId)) = .empty,
    /// Each function's parameters and captures, by body. A lifted function's
    /// capture slots are the locals its enclosing body binds, so a local is
    /// a slot only of a particular body.
    slots: std.AutoHashMapUnmanaged(SlotKey, Slot) = .empty,
    /// The `return` values of each function.
    returns: []std.ArrayList(Ast.ExprId),
    /// Each function's strongly connected component of the call graph.
    scc: []u32,
    on_cycle: []bool,
    /// How many direct calls and function values in the source bodies name
    /// each function, one per body that holds the naming expression.
    references: []u32,
    /// The body holding the first of those references.
    first_referrer: []u32,
    /// Each pair of an original function and a function its source body
    /// builds a value of with `fn_ref`.
    constructions: std.AutoHashMapUnmanaged(ConstructionKey, void) = .empty,
    /// Whether each function always inlines as a wrapper (`WrapperBody`)
    /// that lies on no call cycle and passes none of its calls a value it
    /// builds where the callee consumes it.
    wrapper: []bool,

    /// Index the source bodies of `program`'s original functions.
    pub fn build(gpa: Allocator, program: *const Ast.Program, source_bodies: []const ?Ast.ExprId) Allocator.Error!*Index {
        const expr_count = program.exprCount();
        const self = try gpa.create(Index);
        errdefer gpa.destroy(self);
        self.* = .{
            .gpa = gpa,
            .bodies = try gpa.dupe(?Ast.ExprId, source_bodies),
            .use_head = try gpa.alloc(collections.OptionalU32, expr_count),
            .returns = try gpa.alloc(std.ArrayList(Ast.ExprId), source_bodies.len),
            .scc = try gpa.alloc(u32, source_bodies.len),
            .on_cycle = try gpa.alloc(bool, source_bodies.len),
            .references = try gpa.alloc(u32, source_bodies.len),
            .first_referrer = try gpa.alloc(u32, source_bodies.len),
            .wrapper = try gpa.alloc(bool, source_bodies.len),
        };
        @memset(self.use_head, .none);
        for (self.returns) |*list| list.* = .empty;
        @memset(self.wrapper, false);
        for (source_bodies, 0..) |maybe_body, index| {
            const body = maybe_body orelse continue;
            try self.indexFn(program, @fromBackingInt(@as(u32, @intCast(index))), body);
        }
        try self.computeSccs(program);
        return self;
    }

    /// Free the index.
    pub fn deinit(self: *Index) void {
        const gpa = self.gpa;
        gpa.free(self.bodies);
        gpa.free(self.use_head);
        self.uses.deinit(gpa);
        self.local_use_head.deinit(gpa);
        self.local_use_rows.deinit(gpa);
        self.enclosing_loop.deinit(gpa);
        self.defs.deinit(gpa);
        self.slots.deinit(gpa);
        for (self.returns) |*list| list.deinit(gpa);
        gpa.free(self.returns);
        gpa.free(self.scc);
        gpa.free(self.on_cycle);
        gpa.free(self.references);
        gpa.free(self.first_referrer);
        self.constructions.deinit(gpa);
        gpa.free(self.wrapper);
        gpa.destroy(self);
    }

    fn isOriginal(self: *const Index, fn_id: Ast.FnId) bool {
        return @backingInt(fn_id) < self.bodies.len;
    }

    /// Whether the source body of `fn_id` holds `expr`.
    pub fn bodyHolds(self: *const Index, fn_id: Ast.FnId, expr: Ast.ExprId) bool {
        const raw = @backingInt(expr);
        if (raw >= self.use_head.len) return false;
        var cursor = self.use_head[raw];
        while (cursor.get()) |row| : (cursor = self.uses.items[row].next) {
            if (self.uses.items[row].body == @backingInt(fn_id)) return true;
        }
        return false;
    }

    /// Whether `fn_id` always inlines as a wrapper.
    pub fn isWrapper(self: *const Index, fn_id: Ast.FnId) bool {
        const raw = @backingInt(fn_id);
        if (raw >= self.wrapper.len) Common.invariant("inline crossing was asked about a function created after it was indexed");
        return self.wrapper[raw];
    }

    /// Whether loop `inner` of `fn_id`'s body is `outer` or lies inside it.
    fn loopWithin(self: *const Index, fn_id: Ast.FnId, inner: collections.OptionalU32, outer: Ast.ExprId) bool {
        var current = inner;
        while (current.get()) |loop| : (current = self.enclosing_loop.get(.{ .body = @backingInt(fn_id), .loop = loop }) orelse
            Common.invariant("inline crossing met a loop its body did not index"))
        {
            if (loop == @backingInt(outer)) return true;
        }
        return false;
    }

    fn sameScc(self: *const Index, a: Ast.FnId, b: Ast.FnId) bool {
        if (!self.isOriginal(a) or !self.isOriginal(b)) return false;
        return self.scc[@backingInt(a)] == self.scc[@backingInt(b)];
    }

    /// Whether `a` and `b` are original functions in one strongly connected
    /// component of the call graph; a function is in its own component.
    pub fn inSameComponent(self: *const Index, a: Ast.FnId, b: Ast.FnId) bool {
        return self.sameScc(a, b);
    }

    /// How many direct calls and function values in the source bodies name
    /// the original function `fn_id`.
    pub fn referenceCount(self: *const Index, fn_id: Ast.FnId) u32 {
        const raw = @backingInt(fn_id);
        if (raw >= self.references.len) Common.invariant("inline crossing was asked about a function created after it was indexed");
        return self.references[raw];
    }

    /// The original function whose source body holds the first reference
    /// to `fn_id`, when one does.
    pub fn firstReferrer(self: *const Index, fn_id: Ast.FnId) ?Ast.FnId {
        const raw = @backingInt(fn_id);
        if (raw >= self.references.len) Common.invariant("inline crossing was asked about a function created after it was indexed");
        if (self.references[raw] == 0) return null;
        return @fromBackingInt(self.first_referrer[raw]);
    }

    /// Whether the source body of the original function `builder` builds a
    /// value of `built` with `fn_ref`.
    pub fn constructs(self: *const Index, builder: Ast.FnId, built: Ast.FnId) bool {
        if (!self.isOriginal(builder)) Common.invariant("inline crossing was asked about a function created after it was indexed");
        return self.constructions.contains(.{ .builder = @backingInt(builder), .built = built });
    }

    const IndexTask = union(enum) {
        expr: struct { id: Ast.ExprId, use: Use },
        stmt: Ast.StmtId,
        pop_loop,
    };

    const LoopFrame = struct { loop: Ast.ExprId, params: Ast.Span(Ast.TypedLocal) };

    /// Record a use of `expr` in body `body`; whether it is the body's first.
    fn addUse(self: *Index, body: u32, expr: Ast.ExprId, use: Use) Allocator.Error!bool {
        const raw = @backingInt(expr);
        var fresh = true;
        var cursor = self.use_head[raw];
        while (cursor.get()) |row| : (cursor = self.uses.items[row].next) {
            const existing = self.uses.items[row];
            if (existing.body != body) continue;
            fresh = false;
            if (std.meta.eql(existing.use, use)) return false;
        }
        try self.uses.append(self.gpa, .{ .body = body, .use = use, .next = self.use_head[raw] });
        self.use_head[raw] = .some(@intCast(self.uses.items.len - 1));
        return fresh;
    }

    fn noteDef(self: *Index, program: *const Ast.Program, pat: Ast.PatId, value: ?Ast.ExprId) Allocator.Error!void {
        switch (program.getPat(pat).data) {
            .bind => |local| {
                const gop = try self.defs.getOrPut(self.gpa, local);
                gop.value_ptr.* = if (gop.found_existing) .none else .of(value);
            },
            .wildcard, .as, .tag, .nominal, .list, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern, .record, .tuple => {},
        }
    }

    /// Record every use of every expression and local of one body.
    fn indexFn(self: *Index, program: *const Ast.Program, fn_id: Ast.FnId, body: Ast.ExprId) Allocator.Error!void {
        const gpa = self.gpa;
        const p = program;
        const raw_fn = @backingInt(fn_id);
        const f = p.getFn(fn_id);
        const args = p.typedLocalSpan(f.args);
        for (0..args.len) |i| try self.slots.put(gpa, .{ .body = raw_fn, .local = GuardedList.at(args, i).local }, .{ .kind = .arg, .index = @intCast(i) });
        const caps = p.typedLocalSpan(f.captures);
        for (0..caps.len) |i| try self.slots.put(gpa, .{ .body = raw_fn, .local = GuardedList.at(caps, i).local }, .{ .kind = .capture, .index = @intCast(i) });

        var tasks: std.ArrayList(IndexTask) = .empty;
        defer tasks.deinit(gpa);
        var loops: std.ArrayList(LoopFrame) = .empty;
        defer loops.deinit(gpa);
        var joins: collections.DenseMapUnmanaged(Mono.JoinPointId, Ast.Span(Ast.TypedLocal)) = .empty;
        defer joins.deinit(gpa);
        try tasks.append(gpa, .{ .expr = .{ .id = body, .use = .result } });
        while (tasks.pop()) |task| switch (task) {
            .pop_loop => _ = loops.pop() orelse Common.invariant("inline crossing loop stack underflow"),
            .stmt => |sid| switch (p.getStmt(sid)) {
                .let_ => |let_| {
                    try self.noteDef(p, let_.pat, if (let_.recursive) null else let_.value);
                    const use: Use = if (let_.recursive) .{ .rec_pattern = let_.pat } else .{ .pattern = let_.pat };
                    try tasks.append(gpa, .{ .expr = .{ .id = let_.value, .use = use } });
                },
                .expr, .expect, .dbg => |e| try tasks.append(gpa, .{ .expr = .{ .id = e, .use = .stop } }),
                .return_ => |ret| {
                    try self.returns[raw_fn].append(gpa, ret.value);
                    try tasks.append(gpa, .{ .expr = .{ .id = ret.value, .use = .result } });
                },
                .uninitialized => |pat| try self.noteDef(p, pat, null),
                .crash, .checked_error => {},
            },
            .expr => |item| {
                const e = item.id;
                const raw = @backingInt(e);
                if (raw >= self.use_head.len) Common.invariant("a source body held an expression created after indexing began");
                // A node this body already reached has its children indexed.
                if (!try self.addUse(raw_fn, e, item.use)) continue;
                const loop: collections.OptionalU32 = if (loops.getLastOrNull()) |l| .some(@backingInt(l.loop)) else .none;
                const push = struct {
                    fn push(t: *std.ArrayList(IndexTask), a: Allocator, id: Ast.ExprId, use: Use) Allocator.Error!void {
                        try t.append(a, .{ .expr = .{ .id = id, .use = use } });
                    }
                }.push;
                switch (p.getExpr(e).data) {
                    .local => |local| {
                        const gop = try self.local_use_head.getOrPut(gpa, local);
                        const next: collections.OptionalU32 = if (gop.found_existing) .some(gop.value_ptr.*) else .none;
                        try self.local_use_rows.append(gpa, .{ .body = raw_fn, .expr = e, .next = next });
                        gop.value_ptr.* = @intCast(self.local_use_rows.items.len - 1);
                    },
                    .typed_boundary => |b| try push(&tasks, gpa, b.value, .{ .same = e }),
                    .row_widen => |w| try push(&tasks, gpa, w.value, .{ .same = e }),
                    .nominal => |b| try push(&tasks, gpa, b, .{ .same = e }),
                    .static_data_candidate => |c| switch (c.value) {
                        .runtime => |r| try push(&tasks, gpa, r, .{ .same = e }),
                        .stored => {},
                    },
                    .tag => |tag| {
                        const ps = p.exprSpan(tag.payloads);
                        for (0..ps.len) |i| try push(&tasks, gpa, GuardedList.at(ps, i), .{ .operand = .{ .parent = e, .step = Step.payload(tag.name, @intCast(i)), .loop = loop } });
                    },
                    .record => |span| {
                        const fs = p.fieldExprSpan(span);
                        for (0..fs.len) |i| {
                            const fe = GuardedList.at(fs, i);
                            try push(&tasks, gpa, fe.value, .{ .operand = .{ .parent = e, .step = Step.field(fe.name), .loop = loop } });
                        }
                    },
                    .record_update => |u| {
                        const fs = p.fieldExprSpan(u.fields);
                        for (0..fs.len) |i| {
                            const fe = GuardedList.at(fs, i);
                            try push(&tasks, gpa, fe.value, .{ .operand = .{ .parent = e, .step = Step.field(fe.name), .loop = loop } });
                        }
                        try push(&tasks, gpa, u.base, .{ .update_base = .{ .parent = e, .loop = loop } });
                    },
                    .tuple => |span| {
                        const is = p.exprSpan(span);
                        for (0..is.len) |i| try push(&tasks, gpa, GuardedList.at(is, i), .{ .operand = .{ .parent = e, .step = Step.item(@intCast(i)), .loop = loop } });
                    },
                    .field_access => |a| try push(&tasks, gpa, a.receiver, .{ .receiver = e }),
                    .tuple_access => |a| try push(&tasks, gpa, a.tuple, .{ .receiver = e }),
                    .let_ => |let_| {
                        try self.noteDef(p, let_.bind, let_.value);
                        try push(&tasks, gpa, let_.value, .{ .pattern = let_.bind });
                        try push(&tasks, gpa, let_.rest, .{ .same = e });
                    },
                    .block => |block| {
                        const ss = p.stmtSpan(block.statements);
                        for (0..ss.len) |i| try tasks.append(gpa, .{ .stmt = GuardedList.at(ss, i) });
                        try push(&tasks, gpa, block.final_expr, .{ .same = e });
                    },
                    .if_ => |if_| {
                        const bs = p.ifBranchSpan(if_.branches);
                        for (0..bs.len) |i| {
                            const b = GuardedList.at(bs, i);
                            try push(&tasks, gpa, b.cond, .stop);
                            try push(&tasks, gpa, b.body, .{ .same = e });
                        }
                        try push(&tasks, gpa, if_.final_else, .{ .same = e });
                    },
                    .if_initialized_payload => |s| {
                        try push(&tasks, gpa, s.cond, .stop);
                        try push(&tasks, gpa, s.initialized, .{ .same = e });
                        try push(&tasks, gpa, s.uninitialized, .{ .same = e });
                    },
                    .match_ => |m| {
                        try push(&tasks, gpa, m.scrutinee, .{ .scrutinee = e });
                        const bs = p.branchSpan(m.branches);
                        for (0..bs.len) |i| {
                            const b = GuardedList.at(bs, i);
                            const bind = p.stmtSpan(b.bindings);
                            for (0..bind.len) |j| try tasks.append(gpa, .{ .stmt = GuardedList.at(bind, j) });
                            if (b.guard.get()) |g| try push(&tasks, gpa, g, .stop);
                            try push(&tasks, gpa, b.body, .{ .same = e });
                        }
                    },
                    // The clone binds the `Ok` payload as a runtime value, so
                    // nothing read through it reaches the tried expression.
                    .try_sequence => |s| {
                        try push(&tasks, gpa, s.try_expr, .stop);
                        try push(&tasks, gpa, s.ok_body, .{ .same = e });
                    },
                    .try_record_sequence => |s| {
                        try push(&tasks, gpa, s.try_expr, .stop);
                        try push(&tasks, gpa, s.ok_body, .{ .same = e });
                    },
                    .loop_ => |loop_expr| {
                        const params = p.typedLocalSpan(loop_expr.params);
                        const inits = p.exprSpan(loop_expr.initial_values);
                        if (params.len != inits.len) Common.invariant("loop initial values differ in count from its parameters");
                        for (0..inits.len) |i| try push(&tasks, gpa, GuardedList.at(inits, i), .{ .loop_init = .{ .loop = e, .local = GuardedList.at(params, i).local } });
                        try self.enclosing_loop.put(gpa, .{ .body = raw_fn, .loop = raw }, loop);
                        try tasks.append(gpa, .pop_loop);
                        try push(&tasks, gpa, loop_expr.body, .stop);
                        try loops.append(gpa, .{ .loop = e, .params = loop_expr.params });
                    },
                    .break_ => |maybe| if (maybe) |v| {
                        const l = loops.getLastOrNull() orelse Common.invariant("break outside a loop reached inline crossing");
                        try push(&tasks, gpa, v, .{ .same = l.loop });
                    },
                    .continue_ => |c| {
                        const l = loops.getLastOrNull() orelse Common.invariant("continue outside a loop reached inline crossing");
                        const vs = p.exprSpan(c.values);
                        const params = p.typedLocalSpan(l.params);
                        if (params.len != vs.len) Common.invariant("continue values differ in count from the loop parameters");
                        for (0..vs.len) |i| try push(&tasks, gpa, GuardedList.at(vs, i), .{ .into_local = .{ .local = GuardedList.at(params, i).local, .loop = l.loop } });
                    },
                    .join_point => |j| {
                        try joins.put(gpa, j.id, j.params);
                        try push(&tasks, gpa, j.remainder, .{ .same = e });
                        try push(&tasks, gpa, j.body, .{ .same = e });
                    },
                    .jump => |j| {
                        const params = p.typedLocalSpan(joins.get(j.target) orelse Common.invariant("jump to an undeclared join point reached inline crossing"));
                        const as = p.exprSpan(j.args);
                        if (params.len != as.len) Common.invariant("jump values differ in count from their target's parameters");
                        for (0..as.len) |i| try push(&tasks, gpa, GuardedList.at(as, i), .{ .into_local = .{ .local = GuardedList.at(params, i).local, .loop = null } });
                        const lps = p.typedLocalSpan(j.loop_params);
                        const lvs = p.exprSpan(j.loop_values);
                        if (lps.len != lvs.len) Common.invariant("jump loop values differ in count from their parameters");
                        const l = loops.getLastOrNull();
                        for (0..lvs.len) |i| try push(&tasks, gpa, GuardedList.at(lvs, i), .{ .into_local = .{
                            .local = GuardedList.at(lps, i).local,
                            .loop = if (l) |frame| frame.loop else Common.invariant("a jump rebound loop parameters outside a loop"),
                        } });
                    },
                    .return_ => |ret| {
                        try self.returns[raw_fn].append(gpa, ret.value);
                        try push(&tasks, gpa, ret.value, .result);
                    },
                    .fn_ref => |r| {
                        const ops = p.captureOperandSpan(r.captures);
                        for (0..ops.len) |i| {
                            const op = GuardedList.at(ops, i);
                            try push(&tasks, gpa, op.value, .{ .operand = .{ .parent = e, .step = Step.capture(r.fn_id, captureSlot(p, r.fn_id, op.id)), .loop = loop } });
                        }
                    },
                    .call_value => |call| {
                        try push(&tasks, gpa, call.callee, .{ .callee = e });
                        const as = p.exprSpan(call.args);
                        for (0..as.len) |i| try push(&tasks, gpa, GuardedList.at(as, i), .{ .value_arg = .{ .call = e, .index = @intCast(i) } });
                    },
                    .call_proc => |call| {
                        const as = p.exprSpan(call.args);
                        const ops = p.captureOperandSpan(call.captures);
                        if (Ast.localDirectCallee(call)) |callee| {
                            for (0..as.len) |i| try push(&tasks, gpa, GuardedList.at(as, i), .{ .proc_arg = .{ .call = e, .callee = callee, .slot = .{ .kind = .arg, .index = @intCast(i) } } });
                            for (0..ops.len) |i| {
                                const op = GuardedList.at(ops, i);
                                try push(&tasks, gpa, op.value, .{ .proc_arg = .{ .call = e, .callee = callee, .slot = .{ .kind = .capture, .index = captureSlot(p, callee, op.id) } } });
                            }
                        } else {
                            for (0..as.len) |i| try push(&tasks, gpa, GuardedList.at(as, i), .stop);
                            for (0..ops.len) |i| try push(&tasks, gpa, GuardedList.at(ops, i).value, .stop);
                        }
                    },
                    .dbg, .expect => |v| try push(&tasks, gpa, v, .stop),
                    .list => |span| {
                        const is = p.exprSpan(span);
                        for (0..is.len) |i| try push(&tasks, gpa, GuardedList.at(is, i), .stop);
                    },
                    .low_level, .structural_eq, .structural_hash, .expect_err, .literal_rejected => {
                        var children: std.ArrayList(Ast.ExprChild) = .empty;
                        defer children.deinit(gpa);
                        try Ast.appendChildren(gpa, p, e, &children);
                        for (children.items) |child| switch (child) {
                            .expr => |child_expr| try push(&tasks, gpa, child_expr, .stop),
                            .stmt => |s| try tasks.append(gpa, .{ .stmt = s }),
                        };
                    },
                    .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .comptime_value, .uninitialized, .uninitialized_payload, .crash, .checked_error, .comptime_exhaustiveness_failed => {},
                    .lambda, .def_ref, .fn_def => Common.invariant("pre-lift function expression reached inline crossing"),
                }
            },
        };
    }

    /// Tarjan's algorithm over direct calls and function values, on an
    /// explicit stack so call chains never become native call depth.
    fn noteReference(self: *Index, referenced: u32, referrer: u32) void {
        if (self.references[referenced] == 0) self.first_referrer[referenced] = referrer;
        self.references[referenced] +|= 1;
    }

    fn computeSccs(self: *Index, program: *const Ast.Program) Allocator.Error!void {
        const gpa = self.gpa;
        const n = self.bodies.len;
        const edges = try gpa.alloc(std.ArrayList(u32), n);
        defer {
            for (edges) |*list| list.deinit(gpa);
            gpa.free(edges);
        }
        for (edges) |*list| list.* = .empty;
        @memset(self.references, 0);
        var stack: std.ArrayList(Ast.ExprChild) = .empty;
        defer stack.deinit(gpa);
        for (self.bodies, 0..) |maybe_body, index| {
            const body = maybe_body orelse continue;
            stack.clearRetainingCapacity();
            try stack.append(gpa, .{ .expr = body });
            while (stack.pop()) |child| switch (child) {
                .stmt => |s| try Ast.appendStmtChildren(gpa, program, s, &stack),
                .expr => |e| {
                    switch (program.getExpr(e).data) {
                        .comptime_value => continue,
                        .call_proc => |call| if (Ast.localDirectCallee(call)) |callee| {
                            if (@backingInt(callee) < n) {
                                try edges[index].append(gpa, @backingInt(callee));
                                self.noteReference(@backingInt(callee), @intCast(index));
                            }
                        },
                        .fn_ref => |r| {
                            try self.constructions.put(gpa, .{ .builder = @intCast(index), .built = r.fn_id }, {});
                            if (@backingInt(r.fn_id) < n) {
                                try edges[index].append(gpa, @backingInt(r.fn_id));
                                self.noteReference(@backingInt(r.fn_id), @intCast(index));
                            }
                        },
                        .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .call_value, .low_level, .field_access, .tuple_access, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => {},
                    }
                    try Ast.appendChildren(gpa, program, e, &stack);
                },
            };
        }
        const order = try gpa.alloc(u32, n);
        defer gpa.free(order);
        const low = try gpa.alloc(u32, n);
        defer gpa.free(low);
        const on_stack = try gpa.alloc(bool, n);
        defer gpa.free(on_stack);
        // Visit orders are issued from one, so zero marks an unvisited node.
        const unvisited: u32 = 0;
        @memset(order, unvisited);
        @memset(on_stack, false);
        @memset(self.on_cycle, false);
        const DfsFrame = struct { node: u32, next: u32 };
        var frames: std.ArrayList(DfsFrame) = .empty;
        defer frames.deinit(gpa);
        var component: std.ArrayList(u32) = .empty;
        defer component.deinit(gpa);
        var next_order: u32 = 1;
        var next_scc: u32 = 0;
        for (0..n) |root_index| {
            const root: u32 = @intCast(root_index);
            if (order[root] != unvisited) continue;
            order[root] = next_order;
            low[root] = next_order;
            next_order += 1;
            try component.append(gpa, root);
            on_stack[root] = true;
            try frames.append(gpa, .{ .node = root, .next = 0 });
            while (frames.items.len != 0) {
                const frame = &frames.items[frames.items.len - 1];
                const node = frame.node;
                if (frame.next < edges[node].items.len) {
                    const target = edges[node].items[frame.next];
                    frame.next += 1;
                    if (order[target] == unvisited) {
                        order[target] = next_order;
                        low[target] = next_order;
                        next_order += 1;
                        try component.append(gpa, target);
                        on_stack[target] = true;
                        try frames.append(gpa, .{ .node = target, .next = 0 });
                    } else if (on_stack[target]) {
                        low[node] = @min(low[node], order[target]);
                    }
                    continue;
                }
                _ = frames.pop();
                if (frames.items.len != 0) {
                    const parent = frames.items[frames.items.len - 1].node;
                    low[parent] = @min(low[parent], low[node]);
                }
                if (low[node] != order[node]) continue;
                const top = component.items.len;
                var start = top;
                while (true) {
                    start -= 1;
                    const member = component.items[start];
                    on_stack[member] = false;
                    self.scc[member] = next_scc;
                    if (member == node) break;
                }
                const members = component.items[start..top];
                if (members.len > 1) {
                    for (members) |member| self.on_cycle[member] = true;
                } else for (edges[node].items) |target| {
                    if (target == node) self.on_cycle[node] = true;
                }
                component.shrinkRetainingCapacity(start);
                next_scc += 1;
            }
        }
    }

    /// Decide which functions always inline as wrappers: a `WrapperBody`
    /// that lies on no call cycle, where inlining would only unroll the
    /// recursion, that is not a layout-resolved Builtin wrapper (which must
    /// stay a direct call until LIR lowering folds its `match`), and that
    /// passes none of its direct calls a value it builds itself where the
    /// callee's extent consumes it, which would inline that callee into every
    /// copy of the body.
    pub fn classifyWrappers(self: *Index, session: *Session) Allocator.Error!void {
        const gpa = self.gpa;
        const program = session.program;
        var stack: std.ArrayList(Ast.ExprChild) = .empty;
        defer stack.deinit(gpa);
        for (self.bodies, 0..) |maybe_body, index| {
            const body = maybe_body orelse continue;
            const fn_id: Ast.FnId = @fromBackingInt(@as(u32, @intCast(index)));
            if (self.on_cycle[index]) continue;
            if (Ast.layoutResolvedOpOf(program, body) != null) continue;
            if (try WrapperBody.wrapperBody(gpa, program, fn_id) == null) continue;
            self.wrapper[index] = !try self.bodySpecializesCall(session, fn_id, body, &stack);
        }
    }

    fn bodySpecializesCall(self: *const Index, session: *Session, body_fn: Ast.FnId, body: Ast.ExprId, stack: *std.ArrayList(Ast.ExprChild)) Allocator.Error!bool {
        const gpa = self.gpa;
        const program = session.program;
        stack.clearRetainingCapacity();
        try stack.append(gpa, .{ .expr = body });
        while (stack.pop()) |child| switch (child) {
            .stmt => |s| try Ast.appendStmtChildren(gpa, program, s, stack),
            .expr => |e| {
                switch (program.getExpr(e).data) {
                    .comptime_value => continue,
                    .call_proc => |call| if (Ast.localDirectCallee(call)) |callee| {
                        const args = program.exprSpan(call.args);
                        for (0..args.len) |i| {
                            var built: BuiltOracle = .{ .session = session, .body = body_fn, .expr = GuardedList.at(args, i) };
                            if (try session.calleeConsumes(built.oracle(), callee, .{ .kind = .arg, .index = @intCast(i) })) return true;
                        }
                        const ops = program.captureOperandSpan(call.captures);
                        for (0..ops.len) |i| {
                            const op = GuardedList.at(ops, i);
                            var built: BuiltOracle = .{ .session = session, .body = body_fn, .expr = op.value };
                            if (try session.calleeConsumes(built.oracle(), callee, .{ .kind = .capture, .index = captureSlot(program, callee, op.id) })) return true;
                        }
                    },
                    .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .fn_ref, .call_value, .low_level, .field_access, .tuple_access, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected => {},
                }
                try Ast.appendChildren(gpa, program, e, stack);
            },
        };
        return false;
    }
};

/// The capture slot of `fn_id` that receives capture operand `id`.
pub fn captureSlot(program: *const Ast.Program, fn_id: Ast.FnId, id: anytype) u32 {
    const slots = program.typedLocalSpan(program.getFn(fn_id).captures);
    for (0..slots.len) |slot| {
        if (program.captureIdOfLocal(GuardedList.at(slots, slot).local) == id) return @intCast(slot);
    }
    Common.invariant("capture operand named no capture slot of its target function");
}

/// What a function builds at one part of its result on every path that
/// returns normally: constructors serving `kinds`, or the part at `path` of
/// a parameter or capture it passes through.
pub const Built = struct {
    diverges: bool = false,
    kinds: Consumers = .{},
    passes: []const Pass = &.{},

    /// The part is the part at `path` of `slot`.
    pub const Pass = struct { slot: Slot, path: PathId };
};

/// Whether a query's seed is known at a path well enough for one of a set of
/// consumers.
pub const Oracle = struct {
    ctx: *anyopaque,
    known: *const fn (ctx: *anyopaque, path: []const Step, kinds: Consumers) Allocator.Error!bool,
};

/// A seed that knows exactly the parts an expression of `body` builds on
/// every path: the constructors of that body, with nothing known about the
/// body's own parameters.
const BuiltOracle = struct {
    session: *Session,
    body: Ast.FnId,
    expr: Ast.ExprId,

    fn oracle(self: *BuiltOracle) Oracle {
        return .{ .ctx = self, .known = known };
    }

    fn known(ctx: *anyopaque, path: []const Step, kinds: Consumers) Allocator.Error!bool {
        const self: *BuiltOracle = @ptrCast(@alignCast(ctx));
        const built = try self.session.builtExprAt(self.body, self.expr, try self.session.pathOf(path));
        return built.kinds.intersectWith(kinds).count() != 0;
    }
};

/// The inline frames a query's continuation climbs: for each, the function
/// whose body it inlines and the call it inlines, innermost last. A frame
/// with no call is a root context, such as a worker's own body: its result
/// leaves the query.
pub const RootFrame = struct { fn_id: Ast.FnId, call_expr: ?Ast.ExprId };

/// What a body binds a value to.
pub const Binding = union(enum) { pattern: Ast.PatId, local: Ast.LocalId };

/// Query state owned by one task. Its memo tables live as long as the task;
/// a query's walk state lives for one query.
pub const Session = struct {
    gpa: Allocator,
    index: *const Index,
    program: *const Ast.Program,
    paths: SeqTable(Step),
    suffix_memo: collections.DenseMapUnmanaged(PathId, PathId) = .empty,
    built_memo: std.AutoHashMapUnmanaged(BuiltKey, BuiltEntry) = .empty,
    /// Built passes, kept for the session's life.
    built_arena: collections.SingleThreadArena,
    reads_memo: std.AutoHashMapUnmanaged(ReadsKey, bool) = .empty,
    walk: Walk,

    /// Start a session over `index` reading `program`.
    pub fn init(gpa: Allocator, index: *const Index, program: *const Ast.Program) Allocator.Error!Session {
        return .{
            .gpa = gpa,
            .index = index,
            .program = program,
            .paths = try SeqTable(Step).init(gpa),
            .built_arena = collections.SingleThreadArena.init(gpa),
            .walk = .{ .arena = collections.SingleThreadArena.init(gpa) },
        };
    }

    /// Free the session.
    pub fn deinit(self: *Session) void {
        self.paths.deinit(self.gpa);
        self.suffix_memo.deinit(self.gpa);
        self.built_memo.deinit(self.gpa);
        self.built_arena.deinit();
        self.reads_memo.deinit(self.gpa);
        self.walk.arena.deinit();
    }

    /// The path of `steps`.
    pub fn pathOf(self: *Session, steps: []const Step) Allocator.Error!PathId {
        var id: PathId = .root;
        for (steps) |step| id = try self.paths.push(self.gpa, id, step);
        return id;
    }

    /// Replace `out` with the steps of `path`, root first.
    pub fn stepsOf(self: *const Session, allocator: Allocator, path: PathId, out: *std.ArrayList(Step)) Allocator.Error!void {
        try self.paths.items(allocator, path, out);
    }

    fn firstStep(self: *const Session, path: PathId) ?Step {
        if (path == .root) return null;
        var current = path;
        while (self.paths.parent(current) != .root) current = self.paths.parent(current);
        return self.paths.last(current);
    }

    /// `path` without its first step.
    fn suffix(self: *Session, path: PathId) Allocator.Error!PathId {
        if (path == .root) Common.invariant("the root path has no suffix");
        if (self.suffix_memo.get(path)) |cached| return cached;
        const parent = self.paths.parent(path);
        const result: PathId = if (parent == .root) .root else try self.paths.push(self.gpa, try self.suffix(parent), self.paths.last(path));
        try self.suffix_memo.put(self.gpa, path, result);
        return result;
    }

    /// `base` followed by every step of `tail`.
    fn appendPath(self: *Session, base: PathId, tail: PathId) Allocator.Error!PathId {
        if (tail == .root) return base;
        var steps: std.ArrayList(Step) = .empty;
        defer steps.deinit(self.gpa);
        try self.paths.items(self.gpa, tail, &steps);
        var id = base;
        for (steps.items) |step| id = try self.paths.push(self.gpa, id, step);
        return id;
    }

    /// An expression's key names the body it is read in: a local reads as
    /// a slot only of its own body.
    const BuiltKeyKind = enum(u8) { expr, result };
    const BuiltKey = struct { kind: BuiltKeyKind, id: u32, body: u32, path: PathId };
    const ActiveBuiltNode = struct { kind: BuiltKeyKind, id: u32, body: u32 };
    const BuiltEntry = union(enum) { in_progress, done: Built };

    fn activeNodeOf(key: BuiltKey) ActiveBuiltNode {
        return .{ .kind = key.kind, .id = key.id, .body = key.body };
    }

    /// What `fn_id` builds at `path` of its result on every path that
    /// returns normally. A function whose result reaches itself builds
    /// nothing there: the least fixed point.
    pub fn builtAt(self: *Session, fn_id: Ast.FnId, path: PathId) Allocator.Error!Built {
        if (!self.index.isOriginal(fn_id)) return .{};
        return self.evalBuilt(resultKey(fn_id, path));
    }

    /// What expression `expr` of the source body of `body` builds at `path`
    /// on every path that produces it.
    pub fn builtExprAt(self: *Session, body: Ast.FnId, expr: Ast.ExprId, path: PathId) Allocator.Error!Built {
        return self.evalBuilt(exprKey(@backingInt(body), expr, path));
    }

    /// Evaluate `root` and everything it needs on an explicit stack, so
    /// nesting and call chains never become native call depth. A node that
    /// needs an unfinished one is retried after it finishes; a node on the
    /// stack reads as building nothing at any path, bounding recursive field
    /// and item reads.
    fn evalBuilt(self: *Session, root: BuiltKey) Allocator.Error!Built {
        if (self.built_memo.get(root)) |entry| return switch (entry) {
            .done => |built| built,
            .in_progress => .{},
        };
        var stack: std.ArrayList(BuiltKey) = .empty;
        defer stack.deinit(self.gpa);
        var active: std.AutoHashMapUnmanaged(ActiveBuiltNode, void) = .empty;
        defer active.deinit(self.gpa);
        try stack.append(self.gpa, root);
        try self.built_memo.put(self.gpa, root, .in_progress);
        try active.put(self.gpa, activeNodeOf(root), {});
        while (stack.getLastOrNull()) |key| {
            var missing: ?BuiltKey = null;
            const result = try self.computeBuilt(key, &missing, &active);
            if (missing) |needed| {
                try self.built_memo.put(self.gpa, needed, .in_progress);
                try active.put(self.gpa, activeNodeOf(needed), {});
                try stack.append(self.gpa, needed);
                continue;
            }
            try self.built_memo.put(self.gpa, key, .{ .done = result });
            _ = active.remove(activeNodeOf(key));
            _ = stack.pop();
        }
        return self.built_memo.get(root).?.done;
    }

    fn child(self: *Session, key: BuiltKey, missing: *?BuiltKey, active: *const std.AutoHashMapUnmanaged(ActiveBuiltNode, void)) ?Built {
        if (self.built_memo.get(key)) |entry| return switch (entry) {
            .done => |built| built,
            .in_progress => Built{},
        };
        if (active.contains(activeNodeOf(key))) return Built{};
        if (missing.* == null) missing.* = key;
        return null;
    }

    fn meet(self: *Session, a: Built, b: Built) Allocator.Error!Built {
        if (a.diverges) return b;
        if (b.diverges) return a;
        var passes: std.ArrayList(Built.Pass) = .empty;
        for (a.passes) |x| for (b.passes) |y| {
            if (x.slot.kind == y.slot.kind and x.slot.index == y.slot.index and x.path == y.path) try passes.append(self.built_arena.allocator(), x);
        };
        return .{ .kinds = a.kinds.intersectWith(b.kinds), .passes = passes.items };
    }

    fn exprKey(body: u32, expr: Ast.ExprId, path: PathId) BuiltKey {
        return .{ .kind = .expr, .id = @backingInt(expr), .body = body, .path = path };
    }

    fn resultKey(fn_id: Ast.FnId, path: PathId) BuiltKey {
        return .{ .kind = .result, .id = @backingInt(fn_id), .body = @backingInt(fn_id), .path = path };
    }

    /// Compute `key` from finished children, or name a missing child.
    fn computeBuilt(self: *Session, key: BuiltKey, missing: *?BuiltKey, active: *const std.AutoHashMapUnmanaged(ActiveBuiltNode, void)) Allocator.Error!Built {
        const p = self.program;
        const path = key.path;
        const body_fn = key.body;
        switch (key.kind) {
            .result => {
                const body = self.index.bodies[key.id] orelse return .{};
                var result = self.child(exprKey(body_fn, body, path), missing, active) orelse return .{};
                for (self.index.returns[key.id].items) |ret| {
                    const value = self.child(exprKey(body_fn, ret, path), missing, active) orelse return .{};
                    result = try self.meet(result, value);
                }
                // A function that never returns normally builds nothing a
                // caller can consume.
                return if (result.diverges) .{} else result;
            },
            .expr => {},
        }
        const e: Ast.ExprId = @fromBackingInt(key.id);
        const first = self.firstStep(path);
        switch (p.getExpr(e).data) {
            .typed_boundary => |b| return self.child(exprKey(body_fn, b.value, path), missing, active) orelse .{},
            .row_widen => |w| return self.child(exprKey(body_fn, w.value, path), missing, active) orelse .{},
            .nominal => |b| return self.child(exprKey(body_fn, b, path), missing, active) orelse .{},
            .static_data_candidate => |c| switch (c.value) {
                .runtime => |r| return self.child(exprKey(body_fn, r, path), missing, active) orelse .{},
                // A stored candidate is an opaque leaf to the clone.
                .stored => return .{},
            },
            .local => |local| {
                // A slot of this body is its own value here, even where an
                // enclosing body binds the same local.
                if (self.index.slots.get(.{ .body = body_fn, .local = local })) |slot| {
                    const passes = try self.built_arena.allocator().alloc(Built.Pass, 1);
                    passes[0] = .{ .slot = slot, .path = path };
                    return .{ .passes = passes };
                }
                const maybe_def = self.index.defs.get(local) orelse return .{};
                const def = maybe_def.get() orelse return .{};
                return self.child(exprKey(body_fn, def, path), missing, active) orelse .{};
            },
            .let_ => |let_| return self.child(exprKey(body_fn, let_.rest, path), missing, active) orelse .{},
            .block => |block| return self.child(exprKey(body_fn, block.final_expr, path), missing, active) orelse .{},
            .if_ => |if_| {
                var result = self.child(exprKey(body_fn, if_.final_else, path), missing, active) orelse return .{};
                const bs = p.ifBranchSpan(if_.branches);
                for (0..bs.len) |i| {
                    const value = self.child(exprKey(body_fn, GuardedList.at(bs, i).body, path), missing, active) orelse return .{};
                    result = try self.meet(result, value);
                }
                return result;
            },
            .match_ => |m| {
                var result: Built = .{ .diverges = true };
                const bs = p.branchSpan(m.branches);
                for (0..bs.len) |i| {
                    const value = self.child(exprKey(body_fn, GuardedList.at(bs, i).body, path), missing, active) orelse return .{};
                    result = try self.meet(result, value);
                }
                return result;
            },
            .join_point => |j| {
                const body = self.child(exprKey(body_fn, j.body, path), missing, active) orelse return .{};
                const remainder = self.child(exprKey(body_fn, j.remainder, path), missing, active) orelse return .{};
                return self.meet(body, remainder);
            },
            .tag => |tag| {
                const step = first orelse return .{ .kinds = .initMany(&.{ .match, .loop }) };
                const ps = p.exprSpan(tag.payloads);
                for (0..ps.len) |i| {
                    if (step.isPayload(tag.name, @intCast(i))) return self.child(exprKey(body_fn, GuardedList.at(ps, i), try self.suffix(path)), missing, active) orelse .{};
                }
                return .{};
            },
            .record => |span| {
                const step = first orelse return .{ .kinds = .initOne(.project) };
                const fs = p.fieldExprSpan(span);
                for (0..fs.len) |i| {
                    const fe = GuardedList.at(fs, i);
                    if (step.isField(fe.name)) return self.child(exprKey(body_fn, fe.value, try self.suffix(path)), missing, active) orelse .{};
                }
                return .{};
            },
            .record_update => |u| {
                const step = first orelse return .{ .kinds = .initOne(.project) };
                const fs = p.fieldExprSpan(u.fields);
                for (0..fs.len) |i| {
                    const fe = GuardedList.at(fs, i);
                    if (step.isField(fe.name)) return self.child(exprKey(body_fn, fe.value, try self.suffix(path)), missing, active) orelse .{};
                }
                // The base's own parts are what the base builds, which this
                // summary does not see through.
                return .{};
            },
            .tuple => |span| {
                const step = first orelse return .{ .kinds = .initOne(.project) };
                const is = p.exprSpan(span);
                for (0..is.len) |i| {
                    if (step.isItem(@intCast(i))) return self.child(exprKey(body_fn, GuardedList.at(is, i), try self.suffix(path)), missing, active) orelse .{};
                }
                return .{};
            },
            .field_access => |a| {
                const segs = p.fieldAccessSegmentSpan(a.segments);
                var deeper: PathId = .root;
                for (0..segs.len) |i| deeper = try self.paths.push(self.gpa, deeper, Step.field(GuardedList.at(segs, i).field));
                deeper = try self.appendPath(deeper, path);
                return self.child(exprKey(body_fn, a.receiver, deeper), missing, active) orelse .{};
            },
            .tuple_access => |a| {
                const head = try self.paths.push(self.gpa, .root, Step.item(a.elem_index));
                const deeper = try self.appendPath(head, path);
                return self.child(exprKey(body_fn, a.tuple, deeper), missing, active) orelse .{};
            },
            .fn_ref => return if (first == null) .{ .kinds = .initMany(&.{ .call, .loop }) } else .{},
            .call_proc => |call| {
                const callee = Ast.localDirectCallee(call) orelse return .{};
                if (!self.index.isOriginal(callee)) return .{};
                const inner = self.child(resultKey(callee, path), missing, active) orelse return .{};
                var result: Built = .{ .kinds = inner.kinds };
                var passes: std.ArrayList(Built.Pass) = .empty;
                const as = p.exprSpan(call.args);
                const ops = p.captureOperandSpan(call.captures);
                for (inner.passes) |pass| {
                    const source = switch (pass.slot.kind) {
                        .arg => GuardedList.at(as, pass.slot.index),
                        .capture => for (0..ops.len) |i| {
                            const op = GuardedList.at(ops, i);
                            if (captureSlot(p, callee, op.id) == pass.slot.index) break op.value;
                        } else Common.invariant("direct call supplied no operand for a capture its callee passes through"),
                    };
                    const value = self.child(exprKey(body_fn, source, pass.path), missing, active) orelse return .{};
                    result.kinds.setUnion(value.kinds);
                    try passes.appendSlice(self.built_arena.allocator(), value.passes);
                }
                result.passes = passes.items;
                return result;
            },
            .@"unreachable", .return_, .jump, .break_, .continue_, .crash, .checked_error, .comptime_exhaustiveness_failed, .literal_rejected, .expect_err => return .{ .diverges = true },
            .unit, .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .comptime_value, .list, .call_value, .low_level, .structural_eq, .structural_hash, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .loop_, .dbg, .expect => return .{},
            .lambda, .def_ref, .fn_def => Common.invariant("pre-lift function expression reached inline crossing"),
        }
    }

    /// Whether every path through `fn_id` that returns reads the part at `part`
    /// of the parameter or capture at `slot`, where `part` steps through
    /// record fields and tuple items only. A direct call reads an operand when
    /// its callee does; a call within the body's own call cycle counts as no
    /// read, so the answer never depends on which function was asked about
    /// first.
    pub fn readsOnEveryPath(self: *Session, fn_id: Ast.FnId, slot: Slot, part: []const Step) Allocator.Error!bool {
        var query: PathReads = .{ .session = self };
        defer query.deinit();
        return query.run(.{ .fn_id = fn_id, .slot = slot, .part = try self.pathOf(part) });
    }

    /// Whether a known part of the value passed at `slot` meets an argument
    /// consumer inside `callee`'s extent.
    pub fn calleeConsumes(self: *Session, oracle: Oracle, callee: Ast.FnId, slot: Slot) Allocator.Error!bool {
        return self.crosses(oracle, argument_consumers, callee, &.{}, .{ .body = .{ .callee = callee, .slot = slot } });
    }

    /// Whether inlining the direct call `call_expr` to `callee` lets a known
    /// part of the value passed at `slot` meet an argument consumer: inside
    /// the callee's extent, or through its result in the caller's
    /// continuation up through `frames`, the inline frames the call sits in,
    /// innermost last, above the body of `root_fn`.
    pub fn argumentCrosses(self: *Session, oracle: Oracle, root_fn: ?Ast.FnId, frames: []const RootFrame, call_expr: Ast.ExprId, callee: Ast.FnId, slot: Slot) Allocator.Error!bool {
        return self.crosses(oracle, argument_consumers, root_fn, frames, .{ .argument = .{ .call = call_expr, .callee = callee, .slot = slot } });
    }

    /// Whether a known part of the value `binding` names meets an argument
    /// consumer in the innermost of `frames`' bodies, or, through that body's
    /// result, in the continuation up through `frames`, as for
    /// `argumentCrosses`.
    pub fn bindingCrosses(self: *Session, oracle: Oracle, root_fn: ?Ast.FnId, frames: []const RootFrame, binding: Binding) Allocator.Error!bool {
        return self.crosses(oracle, argument_consumers, root_fn, frames, .{ .binding = binding });
    }

    /// Whether a part of `call_expr`'s result that the oracle knows meets a
    /// result consumer in the caller's continuation up through `frames`, as
    /// for `argumentCrosses`.
    pub fn resultCrosses(self: *Session, oracle: Oracle, root_fn: ?Ast.FnId, frames: []const RootFrame, call_expr: Ast.ExprId) Allocator.Error!bool {
        return self.crosses(oracle, result_consumers, root_fn, frames, .{ .result = call_expr });
    }

    /// Solve one query. The walk that merges contexts reaches everything the
    /// walk that separates them reaches, in far fewer steps, so a query it
    /// answers with no needs no other walk.
    fn crosses(self: *Session, oracle: Oracle, counted: Consumers, root_fn: ?Ast.FnId, frames: []const RootFrame, start: Start) Allocator.Error!bool {
        if (!try oracle.known(oracle.ctx, &.{}, known_parts)) return false;
        for ([_]Contexts{ .merged, .separate }) |contexts| {
            try self.walk.begin(self, oracle, counted, root_fn, frames, contexts);
            defer self.walk.end();
            try self.walk.seed(start);
            if (!try self.walk.run()) return false;
        }
        return true;
    }
};

/// Where a query's known part enters its walk.
const Start = union(enum) {
    /// At `slot` of `callee`, whose exits nothing receives.
    body: struct { callee: Ast.FnId, slot: Slot },
    /// At `slot` of `callee`, called by `call` in the innermost root body.
    argument: struct { call: Ast.ExprId, callee: Ast.FnId, slot: Slot },
    /// At what `binding` names in the innermost root body.
    binding: Binding,
    /// At the result of this call in the innermost root body.
    result: Ast.ExprId,
};

/// How a walk tells apart the calls that enter one slot of a function.
const Contexts = enum {
    /// One entry stands for all of them, and every caller receives what any
    /// of them returns.
    merged,
    /// Each known part and stack top has its own entry, and a caller receives
    /// only what the entry it called returns.
    separate,
};

const ReadsKey = struct { fn_id: Ast.FnId, slot: Slot, part: PathId };

/// The evaluation of one `Session.readsOnEveryPath` query: an and-or tree over
/// the body, walked on an explicit stack. Code that runs in sequence reads the
/// part when any piece of it does, alternatives read it when each of them
/// does, and code that never returns satisfies every query.
const PathReads = struct {
    session: *Session,
    nodes: std.ArrayList(Node) = .empty,
    groups: std.ArrayList(Group) = .empty,
    /// The locals that hold the part, and where it lies in each.
    holders: std.AutoHashMapUnmanaged(Holder, PathId) = .empty,
    children: std.ArrayList(Ast.ExprChild) = .empty,
    steps: std.ArrayList(Step) = .empty,
    walks: u32 = 0,

    const Holder = struct { walk: u32, local: Ast.LocalId };

    const Node = union(enum) {
        expr: Ast.ExprId,
        stmt: Ast.StmtId,
        /// The branches of a match, one of which runs.
        match_arms: Ast.ExprId,
        match_arm: struct { match: Ast.ExprId, index: u32 },
        /// An `if` from condition `index` on.
        if_from: struct { if_: Ast.ExprId, index: u32 },
        /// Body `index` of an `if`, or everything after it.
        if_split: struct { if_: Ast.ExprId, index: u32 },
        /// Two expressions, one of which runs.
        either: [2]Ast.ExprId,
        /// A value holding the part, passed to a direct call.
        passed: ReadsKey,
    };

    /// The body a node lies in, and the walk of it the node belongs to.
    const Site = struct { body: Ast.FnId, walk: u32 };

    const Group = struct {
        /// Whether every child must read the part, rather than any.
        every: bool,
        first: u32,
        next: u32,
        site: Site,
        /// The query this group answers, if it is a whole body.
        answers: ?ReadsKey = null,
    };

    /// What an expression that only names a value or reads a part of it has to do with
    /// the part.
    const View = union(enum) {
        /// Not a local that holds the part, nor a field or item read from one.
        unrelated,
        /// The value holds the part, at this path.
        holds: PathId,
        /// The value lies inside the part.
        inside,
        /// The value was taken from beside the part.
        beside,
    };

    fn deinit(self: *PathReads) void {
        const gpa = self.session.gpa;
        self.nodes.deinit(gpa);
        self.groups.deinit(gpa);
        self.holders.deinit(gpa);
        self.children.deinit(gpa);
        self.steps.deinit(gpa);
    }

    fn run(self: *PathReads, key: ReadsKey) Allocator.Error!bool {
        var answer = try self.enterBody(key);
        while (self.groups.items.len != 0) {
            const group = &self.groups.items[self.groups.items.len - 1];
            // A sequence settles at its first read, alternatives at the first
            // one without a read.
            const settled = if (answer) |value| value != group.every else false;
            if (!settled and group.next < self.nodes.items.len) {
                const node = self.nodes.items[group.next];
                group.next += 1;
                answer = try self.enter(group.site, node);
                continue;
            }
            const value = if (settled) !group.every else group.every;
            if (group.answers) |answered| try self.session.reads_memo.put(self.session.gpa, answered, value);
            self.nodes.shrinkRetainingCapacity(group.first);
            _ = self.groups.pop();
            answer = value;
        }
        return answer.?;
    }

    /// Answer `key` at once, or push the group that will.
    fn enterBody(self: *PathReads, key: ReadsKey) Allocator.Error!?bool {
        const index = self.session.index;
        // A body this index does not hold may read anything it is passed.
        if (!index.isOriginal(key.fn_id)) return true;
        const body = index.bodies[@backingInt(key.fn_id)] orelse return true;
        if (self.session.reads_memo.get(key)) |value| return value;
        const p = self.session.program;
        const f = p.getFn(key.fn_id);
        const local = GuardedList.at(p.typedLocalSpan(switch (key.slot.kind) {
            .arg => f.args,
            .capture => f.captures,
        }), key.slot.index).local;
        const site: Site = .{ .body = key.fn_id, .walk = self.walks };
        self.walks += 1;
        try self.holders.put(self.session.gpa, .{ .walk = site.walk, .local = local }, key.part);
        try self.push(site, false, &.{.{ .expr = body }});
        self.groups.items[self.groups.items.len - 1].answers = key;
        return null;
    }

    fn push(self: *PathReads, site: Site, every: bool, nodes: []const Node) Allocator.Error!void {
        const first: u32 = @intCast(self.nodes.items.len);
        try self.nodes.appendSlice(self.session.gpa, nodes);
        try self.groups.append(self.session.gpa, .{ .every = every, .first = first, .next = first, .site = site });
    }

    fn addNode(self: *PathReads, node: Node) Allocator.Error!void {
        try self.nodes.append(self.session.gpa, node);
    }

    /// Push a sequence of everything directly beneath an expression.
    fn pushChildren(self: *PathReads, site: Site, expr: Ast.ExprId) Allocator.Error!void {
        self.children.clearRetainingCapacity();
        try Ast.appendChildren(self.session.gpa, self.session.program, expr, &self.children);
        try self.push(site, false, &.{});
        for (self.children.items) |child| try self.addNode(switch (child) {
            .expr => |id| .{ .expr = id },
            .stmt => |id| .{ .stmt = id },
        });
    }

    fn view(self: *PathReads, site: Site, expr: Ast.ExprId) Allocator.Error!View {
        const p = self.session.program;
        // The field and item reads around the local, outermost first.
        self.steps.clearRetainingCapacity();
        var current = expr;
        var path = while (true) {
            const data = p.getExpr(current).data;
            if (data == .local) {
                break self.holders.get(.{ .walk = site.walk, .local = data.local }) orelse return .unrelated;
            } else if (data == .field_access) {
                const segments = p.fieldAccessSegmentSpan(data.field_access.segments);
                var index = segments.len;
                while (index > 0) {
                    index -= 1;
                    try self.steps.append(self.session.gpa, Step.field(GuardedList.at(segments, index).field));
                }
                current = data.field_access.receiver;
            } else if (data == .tuple_access) {
                try self.steps.append(self.session.gpa, Step.item(data.tuple_access.elem_index));
                current = data.tuple_access.tuple;
            } else if (data == .typed_boundary) {
                current = data.typed_boundary.value;
            } else if (data == .row_widen) {
                current = data.row_widen.value;
            } else if (data == .nominal) {
                current = data.nominal;
            } else return .unrelated;
        };
        while (self.steps.pop()) |step| {
            const next = self.session.firstStep(path) orelse return .inside;
            if (!next.eql(step)) return .beside;
            path = try self.session.suffix(path);
        }
        return .{ .holds = path };
    }

    /// Bind a value holding the part at `path` to `pattern`: note the local
    /// that now holds the part, if any, and return whether the pattern itself
    /// reads the part.
    fn bind(self: *PathReads, site: Site, pattern: Ast.PatId, path: PathId) Allocator.Error!bool {
        const p = self.session.program;
        var current = pattern;
        var rest = path;
        while (true) switch (p.getPat(current).data) {
            .bind => |local| {
                try self.holders.put(self.session.gpa, .{ .walk = site.walk, .local = local }, rest);
                return false;
            },
            .as => |as_| {
                try self.holders.put(self.session.gpa, .{ .walk = site.walk, .local = as_.local }, rest);
                current = as_.pattern;
            },
            .nominal => |inner| current = inner,
            .wildcard => return false,
            .record => |span| {
                const step = self.session.firstStep(rest) orelse return true;
                const destructs = p.recordDestructSpan(span);
                current = for (0..destructs.len) |index| {
                    const destruct = GuardedList.at(destructs, index);
                    if (step.isField(destruct.name)) break destruct.pattern;
                } else return false;
                rest = try self.session.suffix(rest);
            },
            .tuple => |span| {
                const step = self.session.firstStep(rest) orelse return true;
                const items = p.patSpan(span);
                current = for (0..items.len) |index| {
                    if (step.isItem(@intCast(index))) break GuardedList.at(items, index);
                } else return false;
                rest = try self.session.suffix(rest);
            },
            .tag, .list, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern => return true,
        };
    }

    /// What binding `value` to `pattern` answers, or null when `value` is
    /// evaluated like any other expression.
    fn bindValue(self: *PathReads, site: Site, pattern: Ast.PatId, value: Ast.ExprId) Allocator.Error!?bool {
        return switch (try self.view(site, value)) {
            .unrelated => null,
            .holds => |path| try self.bind(site, pattern, path),
            .inside => true,
            .beside => false,
        };
    }

    /// Answer `node` at once, or push the group that will.
    fn enter(self: *PathReads, site: Site, node: Node) Allocator.Error!?bool {
        const p = self.session.program;
        switch (node) {
            .passed => |key| {
                if (self.session.index.sameScc(site.body, key.fn_id)) return false;
                return self.enterBody(key);
            },
            .match_arms => |match| {
                const count = p.branchSpan(p.getExpr(match).data.match_.branches).len;
                try self.push(site, true, &.{});
                for (0..count) |index| try self.addNode(.{ .match_arm = .{ .match = match, .index = @intCast(index) } });
            },
            .match_arm => |arm| {
                const branch = GuardedList.at(p.branchSpan(p.getExpr(arm.match).data.match_.branches), arm.index);
                try self.push(site, false, &.{});
                const bindings = p.stmtSpan(branch.bindings);
                for (0..bindings.len) |index| try self.addNode(.{ .stmt = GuardedList.at(bindings, index) });
                if (branch.guard.get()) |guard| try self.addNode(.{ .expr = guard });
                try self.addNode(.{ .expr = branch.body });
            },
            .if_from => |from| {
                const if_ = p.getExpr(from.if_).data.if_;
                const branches = p.ifBranchSpan(if_.branches);
                if (from.index == branches.len) return self.enter(site, .{ .expr = if_.final_else });
                try self.push(site, false, &.{
                    .{ .expr = GuardedList.at(branches, from.index).cond },
                    .{ .if_split = .{ .if_ = from.if_, .index = from.index } },
                });
            },
            .if_split => |split| try self.push(site, true, &.{
                .{ .expr = GuardedList.at(p.ifBranchSpan(p.getExpr(split.if_).data.if_.branches), split.index).body },
                .{ .if_from = .{ .if_ = split.if_, .index = split.index + 1 } },
            }),
            .either => |exprs| try self.push(site, true, &.{ .{ .expr = exprs[0] }, .{ .expr = exprs[1] } }),
            .stmt => |stmt| switch (p.getStmt(stmt)) {
                .let_ => |let_| return try self.bindValue(site, let_.pat, let_.value) orelse
                    self.enter(site, .{ .expr = let_.value }),
                .expr, .expect, .dbg => |expr| return self.enter(site, .{ .expr = expr }),
                .return_ => |ret| return self.enter(site, .{ .expr = ret.value }),
                .uninitialized => return false,
                .crash, .checked_error => return true,
            },
            .expr => |expr| switch (p.getExpr(expr).data) {
                .local, .field_access, .tuple_access, .typed_boundary, .row_widen, .nominal => switch (try self.view(site, expr)) {
                    .unrelated => try self.pushChildren(site, expr),
                    .holds, .inside => return true,
                    .beside => return false,
                },
                .record_update => |update| {
                    // Replacing the field that holds the part does not read it.
                    const fields = p.fieldExprSpan(update.fields);
                    const replaced = switch (try self.view(site, update.base)) {
                        .holds => |path| if (self.session.firstStep(path)) |step| for (0..fields.len) |index| {
                            if (step.isField(GuardedList.at(fields, index).name)) break true;
                        } else false else false,
                        .unrelated, .inside, .beside => false,
                    };
                    if (!replaced) {
                        try self.pushChildren(site, expr);
                        return null;
                    }
                    try self.push(site, false, &.{});
                    for (0..fields.len) |index| try self.addNode(.{ .expr = GuardedList.at(fields, index).value });
                },
                .match_ => |match| {
                    const branches = p.branchSpan(match.branches);
                    var scrutinee_read: ?bool = null;
                    for (0..branches.len) |index| {
                        // Every branch's pattern is a test the match may run.
                        const read = try self.bindValue(site, GuardedList.at(branches, index).pat, match.scrutinee) orelse break;
                        scrutinee_read = read or (scrutinee_read orelse false);
                    }
                    if (scrutinee_read) |read| if (read) return true;
                    try self.push(site, false, &.{});
                    if (scrutinee_read == null) try self.addNode(.{ .expr = match.scrutinee });
                    try self.addNode(.{ .match_arms = expr });
                },
                .if_ => return self.enter(site, .{ .if_from = .{ .if_ = expr, .index = 0 } }),
                .let_ => |let_| {
                    const bound = try self.bindValue(site, let_.bind, let_.value);
                    if (bound) |read| if (read) return true;
                    try self.push(site, false, &.{});
                    if (bound == null) try self.addNode(.{ .expr = let_.value });
                    try self.addNode(.{ .expr = let_.rest });
                },
                .if_initialized_payload => |payload| try self.push(site, false, &.{
                    .{ .expr = payload.cond },
                    .{ .either = .{ payload.initialized, payload.uninitialized } },
                }),
                // An `Err` leaves without running the rest.
                .try_sequence => |sequence| try self.push(site, false, &.{.{ .expr = sequence.try_expr }}),
                .try_record_sequence => |sequence| try self.push(site, false, &.{.{ .expr = sequence.try_expr }}),
                // A path leaves through the remainder or, after a jump,
                // through the join's body, which answers for it.
                .join_point => |join| return self.enter(site, .{ .either = .{ join.body, join.remainder } }),
                // A loop is left by the pass that breaks out of it, so a pass
                // that continues answers nothing.
                .continue_, .jump => return true,
                .@"unreachable", .crash, .checked_error, .comptime_exhaustiveness_failed, .literal_rejected, .expect_err => return true,
                .call_proc => |call| {
                    const callee = Ast.localDirectCallee(call) orelse {
                        try self.pushChildren(site, expr);
                        return null;
                    };
                    try self.push(site, false, &.{});
                    const args = p.exprSpan(call.args);
                    for (0..args.len) |index| try self.addOperand(site, GuardedList.at(args, index), callee, .{ .kind = .arg, .index = @intCast(index) });
                    const operands = p.captureOperandSpan(call.captures);
                    for (0..operands.len) |index| {
                        const operand = GuardedList.at(operands, index);
                        try self.addOperand(site, operand.value, callee, .{ .kind = .capture, .index = captureSlot(p, callee, operand.id) });
                    }
                },
                .unit,
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .static_data_candidate,
                .comptime_value,
                .uninitialized,
                .uninitialized_payload,
                => return false,
                .list,
                .tuple,
                .record,
                .tag,
                .fn_ref,
                .call_value,
                .low_level,
                .structural_eq,
                .structural_hash,
                .block,
                .loop_,
                .break_,
                .return_,
                .dbg,
                .expect,
                => try self.pushChildren(site, expr),
                .lambda, .def_ref, .fn_def => Common.invariant("pre-lift function expression reached inline crossing"),
            },
        }
        return null;
    }

    fn addOperand(self: *PathReads, site: Site, value: Ast.ExprId, callee: Ast.FnId, slot: Slot) Allocator.Error!void {
        try self.addNode(switch (try self.view(site, value)) {
            .holds => |part| .{ .passed = .{ .fn_id = callee, .slot = slot, .part = part } },
            .unrelated, .inside, .beside => .{ .expr = value },
        });
    }
};

/// Interned sequences; id 0 is the empty sequence.
fn SeqTable(comptime T: type) type {
    return struct {
        const Self = @This();
        const Node = struct { parent: PathId, elem: T, len: u32 };
        const Key = struct { parent: PathId, elem: T };
        nodes: std.ArrayList(Node) = .empty,
        map: std.AutoHashMapUnmanaged(Key, PathId) = .empty,

        fn init(gpa: Allocator) Allocator.Error!Self {
            var self: Self = .{};
            // The empty sequence has no element; it is never read.
            try self.nodes.append(gpa, .{ .parent = .root, .elem = undefined, .len = 0 });
            return self;
        }

        fn deinit(self: *Self, gpa: Allocator) void {
            self.nodes.deinit(gpa);
            self.map.deinit(gpa);
        }

        fn push(self: *Self, gpa: Allocator, parent_id: PathId, elem: T) Allocator.Error!PathId {
            const gop = try self.map.getOrPut(gpa, .{ .parent = parent_id, .elem = elem });
            if (!gop.found_existing) {
                gop.value_ptr.* = @fromBackingInt(@as(u32, @intCast(self.nodes.items.len)));
                try self.nodes.append(gpa, .{ .parent = parent_id, .elem = elem, .len = self.nodes.items[@backingInt(parent_id)].len + 1 });
            }
            return gop.value_ptr.*;
        }

        fn last(self: *const Self, id: PathId) T {
            return self.nodes.items[@backingInt(id)].elem;
        }

        fn parent(self: *const Self, id: PathId) PathId {
            return self.nodes.items[@backingInt(id)].parent;
        }

        fn items(self: *const Self, allocator: Allocator, id: PathId, out: *std.ArrayList(T)) Allocator.Error!void {
            const n = self.nodes.items[@backingInt(id)].len;
            try out.resize(allocator, n);
            var current = id;
            var i = n;
            while (i > 0) {
                i -= 1;
                out.items[i] = self.nodes.items[@backingInt(current)].elem;
                current = self.nodes.items[@backingInt(current)].parent;
            }
        }
    };
}

/// A wrap frame: a constructor step the walk has put around the known part,
/// or a record update whose replaced fields no longer come from it.
const Frame = union(enum) {
    step: Step,
    update: Ast.ExprId,
};

/// Where a walk stands in a body.
const Item = struct {
    kind: Kind,
    id: u32,
    /// For `access`, the number of the field access's segments already read.
    aux: u32,

    const Kind = enum(u8) { expr, local, pat, access };

    fn expr(id: Ast.ExprId) Item {
        return .{ .kind = .expr, .id = @backingInt(id), .aux = 0 };
    }

    fn local(id: Ast.LocalId) Item {
        return .{ .kind = .local, .id = @backingInt(id), .aux = 0 };
    }

    fn pat(id: Ast.PatId) Item {
        return .{ .kind = .pat, .id = @backingInt(id), .aux = 0 };
    }
};

/// The forward walk of one query: a pushdown reachability problem whose
/// stack is the wrap frames around the known part, solved by saturation.
///
/// A stack is never stored. A frame pushed at a constructor is a node keyed
/// by the push site, the frame, and the seed path; node 0 is the empty
/// stack. Each node keeps the set of nodes that can lie beneath it, so a
/// configuration (body position, seed path, top node) stands for every stack
/// whose top is that node. A pop resumes every node beneath, now and as
/// beneath-sets grow. Calls are summarized per entry (callee, slot, seed
/// path, top node): every caller of an entry receives each of its exits at
/// its own call site, so a walk returns where it was called from. A walk that
/// merges contexts summarizes a call by callee and slot alone.
///
/// An argument of a call of a function value enters every function the value
/// can be, which a trace finds by reading the callee backward: through the
/// plain bindings of its body, from a parameter to what each caller of the
/// entry passes, and from a capture to what each site that built the entry's
/// function value stores. An entry gains callers and builders as the walk
/// goes on, and each one resumes the traces that wait on the entry.
const Walk = struct {
    arena: collections.SingleThreadArena,
    session: *Session = undefined,
    oracle: Oracle = undefined,
    counted: Consumers = .{},
    frames: []const RootFrame = &.{},
    /// The body beneath every inline frame, when the walk may climb that far.
    root_fn: ?Ast.FnId = null,
    hit: bool = false,
    contexts: Contexts = .separate,

    nodes: std.ArrayList(Node) = .empty,
    node_map: std.AutoHashMapUnmanaged(NodeKey, u32) = .empty,
    below_set: std.AutoHashMapUnmanaged([2]u32, void) = .empty,
    escaped: std.AutoHashMapUnmanaged(u32, void) = .empty,
    watched: std.AutoHashMapUnmanaged(WatchKey, void) = .empty,
    entries: std.ArrayList(Entry) = .empty,
    entry_map: std.AutoHashMapUnmanaged(EntryKey, u32) = .empty,
    exit_set: std.AutoHashMapUnmanaged(ExitKey, void) = .empty,
    seen: std.AutoHashMapUnmanaged(Config, void) = .empty,
    work: std.ArrayList(Config) = .empty,
    applies: std.ArrayList(Apply) = .empty,
    traces: std.ArrayList(Trace) = .empty,
    traced: std.AutoHashMapUnmanaged(Trace, void) = .empty,

    const Node = struct {
        frame: Frame,
        site: Ast.ExprId,
        path: PathId,
        /// The body that pushed the frame, and the innermost loop around
        /// the push there, if any.
        body: Ast.FnId,
        loop: collections.OptionalU32,
        below: std.ArrayList(u32) = .empty,
        watchers: std.ArrayList(Watcher) = .empty,
        /// The entries that pushed the frame.
        pushers: std.ArrayList(u32) = .empty,
        /// For a capture frame, the entries made by calling the function
        /// value it is part of.
        called: std.ArrayList(u32) = .empty,
    };

    const NodeKey = struct { body: Ast.FnId, site: Ast.ExprId, frame: Frame, path: PathId };

    const Caller = struct { entry: u32, call: Ast.ExprId };

    const Entry = struct {
        fn_id: Ast.FnId,
        /// For a root entry, the number of inline frames beneath its body;
        /// absent for an entry a call made.
        root_depth: collections.OptionalU32,
        callers: std.ArrayList(Caller) = .empty,
        exits: std.ArrayList(Exit) = .empty,
        /// Where the function values this entry was called through are built.
        builders: std.ArrayList(Builder) = .empty,
        /// The traces that read one of this entry's parameters or captures.
        waiting: std.ArrayList(SlotTrace) = .empty,
    };

    /// The `fn_ref` expression `site`, read in `entry`.
    const Builder = struct { entry: u32, site: Ast.ExprId };

    /// The known part, at `path` under `node`, passed as argument `index` of
    /// a call of a function value.
    const ValueArg = struct { caller: Caller, index: u32, path: PathId, node: u32 };

    /// A search for the functions that the value at `part` of `expr`, read in
    /// `entry`, can be. `part` holds capture steps only.
    const Trace = struct { entry: u32, expr: Ast.ExprId, part: PathId, arg: ValueArg };

    const SlotTrace = struct { slot: Slot, part: PathId, arg: ValueArg };

    /// A root entry has a `root_depth` and no `slot`; a call's entry has a
    /// `slot` and no `root_depth`. `path` and `node` are the root path and the
    /// empty stack in every key of a walk that merges contexts.
    const EntryKey = struct { fn_id: Ast.FnId, slot_kind: Slot.Kind, slot: collections.OptionalU32, path: PathId, node: u32, root_depth: collections.OptionalU32 };

    const Exit = struct { path: PathId, node: u32 };

    const ExitKey = struct { entry: u32, path: PathId, node: u32 };

    const Config = struct { entry: u32, item: Item, path: PathId, node: u32 };

    const Watcher = union(enum) {
        /// The node's frame was popped: resume beneath it at `target`.
        pop: struct { entry: u32, target: Item },
        /// A field read passes through the node's record update frame: read
        /// the field of what lies beneath.
        descend: struct { entry: u32, target: Item, step: Step },
        /// The node's capture frame is called: enter the capture slot with
        /// what lies beneath, returning to `caller`.
        call_capture: struct { caller: ?Caller, target: Ast.FnId, slot: u32 },
        /// The node reached a function's result: any caller may call a
        /// function value wrapped around the known part.
        escape,
    };

    const Apply = struct { watcher: Watcher, node: u32, beneath: u32 };

    const WatchKey = struct { node: u32, watcher: Watcher };

    fn alloc(self: *Walk) Allocator {
        return self.arena.allocator();
    }

    fn begin(self: *Walk, session: *Session, oracle: Oracle, counted: Consumers, root_fn: ?Ast.FnId, frames: []const RootFrame, contexts: Contexts) Allocator.Error!void {
        self.session = session;
        self.contexts = contexts;
        self.root_fn = root_fn;
        self.oracle = oracle;
        self.counted = counted;
        self.frames = frames;
        self.hit = false;
        self.nodes = .empty;
        self.node_map = .empty;
        self.below_set = .empty;
        self.escaped = .empty;
        self.watched = .empty;
        self.entries = .empty;
        self.entry_map = .empty;
        self.exit_set = .empty;
        self.seen = .empty;
        self.work = .empty;
        self.applies = .empty;
        self.traces = .empty;
        self.traced = .empty;
        // Node 0, the empty stack, has no frame; its fields are never read.
        try self.nodes.append(self.alloc(), .{ .frame = undefined, .site = undefined, .path = .root, .body = undefined, .loop = .none });
    }

    fn seed(self: *Walk, start: Start) Allocator.Error!void {
        switch (start) {
            .body => |body| _ = try self.enterCall(null, body.callee, body.slot, .root, 0),
            .argument => |argument| {
                const root = try self.rootHolding(argument.call);
                _ = try self.enterCall(.{ .entry = root, .call = argument.call }, argument.callee, argument.slot, .root, 0);
            },
            .binding => |binding| try self.addConfig(try self.rootEntry(self.frames.len), switch (binding) {
                .pattern => |pat| Item.pat(pat),
                .local => |local| Item.local(local),
            }, .root, 0),
            .result => |call| try self.addConfig(try self.rootHolding(call), Item.expr(call), .root, 0),
        }
    }

    /// The innermost root entry, whose body holds `call`.
    fn rootHolding(self: *Walk, call: Ast.ExprId) Allocator.Error!u32 {
        const root = try self.rootEntry(self.frames.len);
        if (std.debug.runtime_safety and !self.session.index.bodyHolds(self.entries.items[root].fn_id, call)) {
            Common.invariant("a crossing query's call lies outside the body its inline frames name");
        }
        return root;
    }

    fn end(self: *Walk) void {
        _ = self.arena.reset(.retain_capacity);
    }

    fn known(self: *Walk, path: PathId, kinds: Consumers) Allocator.Error!bool {
        var steps: std.ArrayList(Step) = .empty;
        try self.session.stepsOf(self.alloc(), path, &steps);
        return self.oracle.known(self.oracle.ctx, steps.items, kinds);
    }

    fn consume(self: *Walk, config: Config, kind: Consumer) Allocator.Error!void {
        if (config.node != 0) return;
        if (!self.counted.contains(kind)) return;
        if (try self.known(config.path, .initOne(kind))) self.hit = true;
    }

    fn addConfig(self: *Walk, entry: u32, item: Item, path: PathId, node: u32) Allocator.Error!void {
        const config: Config = .{ .entry = entry, .item = item, .path = path, .node = node };
        if ((try self.seen.getOrPut(self.alloc(), config)).found_existing) return;
        try self.work.append(self.alloc(), config);
    }

    /// The root entry for the body `depth` inline frames deep: the body
    /// beneath every frame is `root_fn`'s.
    fn rootEntry(self: *Walk, depth: usize) Allocator.Error!u32 {
        const fn_id = if (depth == 0)
            self.root_fn orelse Common.invariant("a crossing walk climbed beneath its inline frames without a root body")
        else
            self.frames[depth - 1].fn_id;
        const key: EntryKey = .{ .fn_id = fn_id, .slot_kind = .arg, .slot = .none, .path = .root, .node = 0, .root_depth = .some(@intCast(depth)) };
        const gop = try self.entry_map.getOrPut(self.alloc(), key);
        if (!gop.found_existing) {
            gop.value_ptr.* = @intCast(self.entries.items.len);
            try self.entries.append(self.alloc(), .{ .fn_id = fn_id, .root_depth = .some(@intCast(depth)) });
        }
        return gop.value_ptr.*;
    }

    fn pushNode(self: *Walk, entry: u32, loop: collections.OptionalU32, site: Ast.ExprId, frame: Frame, path: PathId, beneath: u32) Allocator.Error!u32 {
        const body = self.entries.items[entry].fn_id;
        const key: NodeKey = .{ .body = body, .site = site, .frame = frame, .path = path };
        const gop = try self.node_map.getOrPut(self.alloc(), key);
        if (!gop.found_existing) {
            gop.value_ptr.* = @intCast(self.nodes.items.len);
            try self.nodes.append(self.alloc(), .{ .frame = frame, .site = site, .path = path, .body = body, .loop = loop });
        }
        const node = gop.value_ptr.*;
        if (std.mem.findScalar(u32, self.nodes.items[node].pushers.items, entry) == null) {
            try self.nodes.items[node].pushers.append(self.alloc(), entry);
            for (self.nodes.items[node].called.items) |called| try self.addBuilder(called, .{ .entry = entry, .site = site });
        }
        if (!(try self.below_set.getOrPut(self.alloc(), .{ node, beneath })).found_existing) {
            try self.nodes.items[node].below.append(self.alloc(), beneath);
            for (self.nodes.items[node].watchers.items) |watcher| {
                try self.applies.append(self.alloc(), .{ .watcher = watcher, .node = node, .beneath = beneath });
            }
        }
        return node;
    }

    fn watch(self: *Walk, node: u32, watcher: Watcher) Allocator.Error!void {
        if ((try self.watched.getOrPut(self.alloc(), .{ .node = node, .watcher = watcher })).found_existing) return;
        try self.nodes.items[node].watchers.append(self.alloc(), watcher);
        for (self.nodes.items[node].below.items) |beneath| {
            try self.applies.append(self.alloc(), .{ .watcher = watcher, .node = node, .beneath = beneath });
        }
    }

    /// Enter `callee` at `slot` with the known part at `path` under `node`.
    /// A caller, when there is one, receives the callee's exits. Returns the
    /// entry, or null when the walk does not follow the call.
    fn enterCall(self: *Walk, caller: ?Caller, callee: Ast.FnId, slot: Slot, path: PathId, node: u32) Allocator.Error!?u32 {
        const index = self.session.index;
        if (!index.isOriginal(callee)) return null;
        if (index.bodies[@backingInt(callee)] == null) return null;
        if (caller) |c| {
            // Within a call cycle, a part wrapped in a frame the cycle
            // itself pushed grows on every round, and the clone never
            // inlines a recursive call whose argument grows.
            if (node != 0 and index.sameScc(self.entries.items[c.entry].fn_id, callee) and
                index.sameScc(self.nodes.items[node].body, callee)) return null;
        }
        const key: EntryKey = .{
            .fn_id = callee,
            .slot_kind = slot.kind,
            .slot = .some(slot.index),
            .path = if (self.contexts == .separate) path else .root,
            .node = if (self.contexts == .separate) node else 0,
            .root_depth = .none,
        };
        const gop = try self.entry_map.getOrPut(self.alloc(), key);
        const entry: u32 = if (gop.found_existing) gop.value_ptr.* else blk: {
            const id: u32 = @intCast(self.entries.items.len);
            gop.value_ptr.* = id;
            try self.entries.append(self.alloc(), .{ .fn_id = callee, .root_depth = .none });
            break :blk id;
        };
        const f = self.session.program.getFn(callee);
        try self.addConfig(entry, Item.local(switch (slot.kind) {
            .arg => GuardedList.at(self.session.program.typedLocalSpan(f.args), slot.index).local,
            .capture => GuardedList.at(self.session.program.typedLocalSpan(f.captures), slot.index).local,
        }), path, node);
        const c = caller orelse return entry;
        for (self.entries.items[entry].callers.items) |existing| {
            if (existing.entry == c.entry and existing.call == c.call) return entry;
        }
        try self.entries.items[entry].callers.append(self.alloc(), c);
        for (self.entries.items[entry].exits.items) |exit| {
            try self.addConfig(c.entry, Item.expr(c.call), exit.path, exit.node);
        }
        for (self.entries.items[entry].waiting.items) |waiting| try self.traceIntoCaller(c, callee, waiting);
        return entry;
    }

    fn addBuilder(self: *Walk, entry: u32, builder: Builder) Allocator.Error!void {
        for (self.entries.items[entry].builders.items) |existing| {
            if (existing.entry == builder.entry and existing.site == builder.site) return;
        }
        try self.entries.items[entry].builders.append(self.alloc(), builder);
        for (self.entries.items[entry].waiting.items) |waiting| try self.traceIntoBuilder(builder, waiting);
    }

    fn addTrace(self: *Walk, trace: Trace) Allocator.Error!void {
        if ((try self.traced.getOrPut(self.alloc(), trace)).found_existing) return;
        try self.traces.append(self.alloc(), trace);
    }

    /// Continue a trace of a slot of `callee` at what `caller` passes there.
    fn traceIntoCaller(self: *Walk, caller: Caller, callee: Ast.FnId, trace: SlotTrace) Allocator.Error!void {
        const p = self.session.program;
        switch (p.getExpr(caller.call).data) {
            .call_proc => |call| switch (trace.slot.kind) {
                .arg => try self.addTrace(.{ .entry = caller.entry, .expr = GuardedList.at(p.exprSpan(call.args), trace.slot.index), .part = trace.part, .arg = trace.arg }),
                .capture => {
                    const ops = p.captureOperandSpan(call.captures);
                    for (0..ops.len) |i| {
                        const op = GuardedList.at(ops, i);
                        if (captureSlot(p, callee, op.id) != trace.slot.index) continue;
                        try self.addTrace(.{ .entry = caller.entry, .expr = op.value, .part = trace.part, .arg = trace.arg });
                    }
                },
            },
            .call_value => |call| switch (trace.slot.kind) {
                .arg => try self.addTrace(.{ .entry = caller.entry, .expr = GuardedList.at(p.exprSpan(call.args), trace.slot.index), .part = trace.part, .arg = trace.arg }),
                // The site that built the function value answers for its
                // captures.
                .capture => {},
            },
            .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .fn_ref, .low_level, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected, .comptime_value, .field_access, .tuple_access => Common.invariant("an inline crossing caller is not a call"),
        }
    }

    /// Continue a trace of a capture at what `builder` stores there.
    fn traceIntoBuilder(self: *Walk, builder: Builder, trace: SlotTrace) Allocator.Error!void {
        if (trace.slot.kind != .capture) return;
        const p = self.session.program;
        const built = p.getExpr(builder.site).data.fn_ref;
        const ops = p.captureOperandSpan(built.captures);
        for (0..ops.len) |i| {
            const op = GuardedList.at(ops, i);
            if (captureSlot(p, built.fn_id, op.id) != trace.slot.index) continue;
            try self.addTrace(.{ .entry = builder.entry, .expr = op.value, .part = trace.part, .arg = trace.arg });
        }
    }

    fn stepTrace(self: *Walk, t: Trace) Allocator.Error!void {
        const p = self.session.program;
        const index = self.session.index;
        const follow = struct {
            fn follow(walk: *Walk, from: Trace, expr: Ast.ExprId) Allocator.Error!void {
                try walk.addTrace(.{ .entry = from.entry, .expr = expr, .part = from.part, .arg = from.arg });
            }
        }.follow;
        switch (p.getExpr(t.expr).data) {
            .fn_ref => |built| {
                const builder: Builder = .{ .entry = t.entry, .site = t.expr };
                if (self.session.firstStep(t.part)) |first| {
                    if (first.label != @backingInt(built.fn_id)) return;
                    return self.traceIntoBuilder(builder, .{
                        .slot = .{ .kind = .capture, .index = first.index },
                        .part = try self.session.suffix(t.part),
                        .arg = t.arg,
                    });
                }
                const entry = try self.enterCall(t.arg.caller, built.fn_id, .{ .kind = .arg, .index = t.arg.index }, t.arg.path, t.arg.node) orelse return;
                try self.addBuilder(entry, builder);
            },
            .local => |local| {
                const e = &self.entries.items[t.entry];
                const fn_id = e.fn_id;
                const slot = index.slots.get(.{ .body = @backingInt(fn_id), .local = local }) orelse {
                    const maybe_def = index.defs.get(local) orelse return;
                    return follow(self, t, maybe_def.get() orelse return);
                };
                const waiting: SlotTrace = .{ .slot = slot, .part = t.part, .arg = t.arg };
                if (e.root_depth.get()) |depth| {
                    // The frame of an inlined body records the call that
                    // supplied its parameters and captures.
                    if (depth == 0) return;
                    const call = self.frames[depth - 1].call_expr orelse return;
                    const caller: Caller = .{ .entry = try self.rootEntry(depth - 1), .call = call };
                    const data = p.getExpr(call).data;
                    if (slot.kind == .arg or data != .call_value) return self.traceIntoCaller(caller, fn_id, waiting);
                    // The walk never saw the inlined function value being
                    // built, so its captures are parts of the callee. `part`
                    // deepens only here, so by at most the number of frames.
                    const part = try self.session.appendPath(try self.session.paths.push(self.session.gpa, .root, Step.capture(fn_id, slot.index)), t.part);
                    return self.addTrace(.{ .entry = caller.entry, .expr = data.call_value.callee, .part = part, .arg = t.arg });
                }
                try e.waiting.append(self.alloc(), waiting);
                // Following a caller or a builder only adds traces, so the
                // entry's lists hold still.
                for (e.callers.items) |caller| try self.traceIntoCaller(caller, fn_id, waiting);
                for (e.builders.items) |builder| try self.traceIntoBuilder(builder, waiting);
            },
            .typed_boundary => |b| try follow(self, t, b.value),
            .row_widen => |w| try follow(self, t, w.value),
            .nominal => |b| try follow(self, t, b),
            .static_data_candidate => |c| switch (c.value) {
                .runtime => |r| try follow(self, t, r),
                .stored => {},
            },
            .let_ => |let_| try follow(self, t, let_.rest),
            .block => |block| try follow(self, t, block.final_expr),
            .if_ => |if_| {
                const bs = p.ifBranchSpan(if_.branches);
                for (0..bs.len) |i| try follow(self, t, GuardedList.at(bs, i).body);
                try follow(self, t, if_.final_else);
            },
            .match_ => |m| {
                const bs = p.branchSpan(m.branches);
                for (0..bs.len) |i| try follow(self, t, GuardedList.at(bs, i).body);
            },
            // Any other callee names no function the walk can enter.
            .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .list, .tuple, .record, .record_update, .tag, .lambda, .def_ref, .fn_def, .call_value, .call_proc, .low_level, .structural_eq, .structural_hash, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected, .comptime_value, .field_access, .tuple_access => {},
        }
    }

    fn addExit(self: *Walk, entry: u32, path: PathId, node: u32) Allocator.Error!void {
        if ((try self.exit_set.getOrPut(self.alloc(), .{ .entry = entry, .path = path, .node = node })).found_existing) return;
        const e = &self.entries.items[entry];
        try e.exits.append(self.alloc(), .{ .path = path, .node = node });
        if (e.root_depth.get()) |depth| {
            // The result of a root body is the result of the innermost
            // inline frame beneath it, read at that frame's call.
            if (depth == 0) return;
            const call = self.frames[depth - 1].call_expr orelse return;
            const next = try self.rootEntry(depth - 1);
            try self.addConfig(next, Item.expr(call), path, node);
            return;
        }
        for (e.callers.items) |caller| try self.addConfig(caller.entry, Item.expr(caller.call), path, node);
    }

    /// Read the part at `step` of the value at hand.
    fn descend(self: *Walk, entry: u32, target: Item, path: PathId, node: u32, part: Step) Allocator.Error!void {
        if (node == 0) {
            const next = try self.session.paths.push(self.session.gpa, path, part);
            // A known part has known ancestors, so a walk never follows a
            // part the seed does not know.
            if (!try self.known(next, known_parts)) return;
            try self.addConfig(entry, target, next, 0);
            return;
        }
        switch (self.nodes.items[node].frame) {
            .step => |top| if (top.eql(part)) try self.watch(node, .{ .pop = .{ .entry = entry, .target = target } }),
            .update => |update| {
                if (part.kind == .field) {
                    const fs = self.session.program.fieldExprSpan(self.session.program.getExpr(update).data.record_update.fields);
                    for (0..fs.len) |i| {
                        if (part.label == @backingInt(GuardedList.at(fs, i).name)) return;
                    }
                }
                try self.watch(node, .{ .descend = .{ .entry = entry, .target = target, .step = part } });
            },
        }
    }

    fn escape(self: *Walk, node: u32) Allocator.Error!void {
        if (node == 0) return;
        if ((try self.escaped.getOrPut(self.alloc(), node)).found_existing) return;
        switch (self.nodes.items[node].frame) {
            .step => |top| if (top.kind == .capture) {
                return self.watch(node, .{ .call_capture = .{ .caller = null, .target = @fromBackingInt(top.label), .slot = top.index } });
            },
            .update => {},
        }
        try self.watch(node, .escape);
    }

    fn apply(self: *Walk, a: Apply) Allocator.Error!void {
        const path = self.nodes.items[a.node].path;
        switch (a.watcher) {
            .pop => |w| try self.addConfig(w.entry, w.target, path, a.beneath),
            .descend => |w| try self.descend(w.entry, w.target, path, a.beneath, w.step),
            .call_capture => |w| {
                const entry = try self.enterCall(w.caller, w.target, .{ .kind = .capture, .index = w.slot }, path, a.beneath) orelse return;
                const node = &self.nodes.items[a.node];
                if (std.mem.findScalar(u32, node.called.items, entry) != null) return;
                try node.called.append(self.alloc(), entry);
                for (node.pushers.items) |pusher| try self.addBuilder(entry, .{ .entry = pusher, .site = node.site });
            },
            .escape => try self.escape(a.beneath),
        }
    }

    fn run(self: *Walk) Allocator.Error!bool {
        while (!self.hit) {
            if (self.applies.pop()) |a| {
                try self.apply(a);
                continue;
            }
            if (self.traces.pop()) |trace| {
                try self.stepTrace(trace);
                continue;
            }
            const config = self.work.pop() orelse break;
            try self.step(config);
        }
        return self.hit;
    }

    fn step(self: *Walk, c: Config) Allocator.Error!void {
        const p = self.session.program;
        const index = self.session.index;
        switch (c.item.kind) {
            .local => {
                const body = @backingInt(self.entries.items[c.entry].fn_id);
                var link: collections.OptionalU32 = .some(index.local_use_head.get(@fromBackingInt(c.item.id)) orelse return);
                while (link.get()) |row| : (link = index.local_use_rows.items[row].next) {
                    const use = index.local_use_rows.items[row];
                    if (use.body == body) try self.addConfig(c.entry, Item.expr(use.expr), c.path, c.node);
                }
            },
            .pat => try self.stepPattern(c),
            .access => {
                const e: Ast.ExprId = @fromBackingInt(c.item.id);
                const access = p.getExpr(e).data.field_access;
                const segs = p.fieldAccessSegmentSpan(access.segments);
                if (c.item.aux == segs.len) return self.addConfig(c.entry, Item.expr(e), c.path, c.node);
                try self.consume(c, .project);
                const next: Item = .{ .kind = .access, .id = c.item.id, .aux = c.item.aux + 1 };
                try self.descend(c.entry, next, c.path, c.node, Step.field(GuardedList.at(segs, c.item.aux).field));
            },
            .expr => {
                const raw = c.item.id;
                if (raw >= index.use_head.len) Common.invariant("inline crossing walked an expression created after indexing");
                const body = @backingInt(self.entries.items[c.entry].fn_id);
                var cursor = index.use_head[raw];
                while (cursor.get()) |row| : (cursor = index.uses.items[row].next) {
                    const use = index.uses.items[row];
                    if (use.body == body) try self.stepUse(c, use.use);
                }
            },
        }
    }

    fn stepUse(self: *Walk, c: Config, use: Use) Allocator.Error!void {
        const p = self.session.program;
        switch (use) {
            .stop => {},
            .same => |parent| try self.addConfig(c.entry, Item.expr(parent), c.path, c.node),
            .receiver => |parent| switch (p.getExpr(parent).data) {
                .field_access => try self.addConfig(c.entry, .{ .kind = .access, .id = @backingInt(parent), .aux = 0 }, c.path, c.node),
                .tuple_access => |a| {
                    try self.consume(c, .project);
                    try self.descend(c.entry, Item.expr(parent), c.path, c.node, Step.item(a.elem_index));
                },
                .local, .unit, .@"unreachable", .int_lit, .frac_f32_lit, .frac_f64_lit, .dec_lit, .str_lit, .bytes_lit, .static_data_candidate, .typed_boundary, .row_widen, .list, .tuple, .record, .record_update, .tag, .nominal, .let_, .lambda, .def_ref, .fn_def, .fn_ref, .call_value, .call_proc, .low_level, .structural_eq, .structural_hash, .match_, .if_, .uninitialized, .uninitialized_payload, .if_initialized_payload, .try_sequence, .try_record_sequence, .block, .loop_, .break_, .continue_, .join_point, .jump, .return_, .crash, .checked_error, .comptime_exhaustiveness_failed, .dbg, .expect_err, .expect, .literal_rejected, .comptime_value => Common.invariant("a receiver use named a parent that reads no part"),
            },
            .operand => |o| {
                const node = try self.pushNode(c.entry, o.loop, o.parent, .{ .step = o.step }, c.path, c.node);
                try self.addConfig(c.entry, Item.expr(o.parent), c.path, node);
            },
            .update_base => |u| {
                const node = try self.pushNode(c.entry, u.loop, u.parent, .{ .update = u.parent }, c.path, c.node);
                try self.addConfig(c.entry, Item.expr(u.parent), c.path, node);
            },
            .pattern => |pat_id| try self.addConfig(c.entry, Item.pat(pat_id), c.path, c.node),
            // A recursive binding re-enters its own value: only an
            // unwrapped part can do so without growing.
            .rec_pattern => |pat_id| if (c.node == 0) try self.addConfig(c.entry, Item.pat(pat_id), c.path, c.node),
            .scrutinee => |m| {
                try self.consume(c, .match);
                const bs = p.branchSpan(p.getExpr(m).data.match_.branches);
                for (0..bs.len) |i| try self.addConfig(c.entry, Item.pat(GuardedList.at(bs, i).pat), c.path, c.node);
            },
            .callee => |call| {
                try self.consume(c, .call);
                // Calling a function value built around the known part
                // enters its body at the capture.
                if (c.node != 0) switch (self.nodes.items[c.node].frame) {
                    .step => |top| if (top.kind == .capture) try self.watch(c.node, .{ .call_capture = .{
                        .caller = .{ .entry = c.entry, .call = call },
                        .target = @fromBackingInt(top.label),
                        .slot = top.index,
                    } }),
                    .update => {},
                };
            },
            .value_arg => |va| try self.addTrace(.{
                .entry = c.entry,
                .expr = p.getExpr(va.call).data.call_value.callee,
                .part = .root,
                .arg = .{ .caller = .{ .entry = c.entry, .call = va.call }, .index = va.index, .path = c.path, .node = c.node },
            }),
            .proc_arg => |pa| _ = try self.enterCall(.{ .entry = c.entry, .call = pa.call }, pa.callee, pa.slot, c.path, c.node),
            .loop_init => |li| {
                try self.consume(c, .loop);
                try self.addConfig(c.entry, Item.local(li.local), c.path, c.node);
            },
            .into_local => |il| {
                // A back edge stops a part wrapped in a frame pushed inside
                // the loop it re-enters: such a structure grows on every
                // pass and is no loop fixed point.
                if (il.loop) |loop| if (c.node != 0) {
                    const node = self.nodes.items[c.node];
                    const body = self.entries.items[c.entry].fn_id;
                    if (node.body == body and self.session.index.loopWithin(body, node.loop, loop)) return;
                };
                try self.addConfig(c.entry, Item.local(il.local), c.path, c.node);
            },
            .result => {
                try self.addExit(c.entry, c.path, c.node);
                try self.escape(c.node);
            },
        }
    }

    fn stepPattern(self: *Walk, c: Config) Allocator.Error!void {
        const p = self.session.program;
        switch (p.getPat(@fromBackingInt(c.item.id)).data) {
            .bind => |local| try self.addConfig(c.entry, Item.local(local), c.path, c.node),
            .as => |as_| {
                try self.addConfig(c.entry, Item.local(as_.local), c.path, c.node);
                try self.addConfig(c.entry, Item.pat(as_.pattern), c.path, c.node);
            },
            .nominal => |inner| try self.addConfig(c.entry, Item.pat(inner), c.path, c.node),
            .tag => |tag| {
                try self.consume(c, .match);
                const ps = p.patSpan(tag.payloads);
                for (0..ps.len) |i| try self.descend(c.entry, Item.pat(GuardedList.at(ps, i)), c.path, c.node, Step.payload(tag.name, @intCast(i)));
            },
            .record => |span| {
                try self.consume(c, .project);
                const ds = p.recordDestructSpan(span);
                for (0..ds.len) |i| {
                    const d = GuardedList.at(ds, i);
                    try self.descend(c.entry, Item.pat(d.pattern), c.path, c.node, Step.field(d.name));
                }
            },
            .tuple => |span| {
                try self.consume(c, .project);
                const ps = p.patSpan(span);
                for (0..ps.len) |i| try self.descend(c.entry, Item.pat(GuardedList.at(ps, i)), c.path, c.node, Step.item(@intCast(i)));
            },
            // A list, literal, or string pattern reads no part a walk can
            // know.
            .wildcard, .list, .int_lit, .dec_lit, .frac_f32_lit, .frac_f64_lit, .str_lit, .str_pattern => {},
        }
    }
};

const Type = @import("../monotype/type.zig");
const checked = @import("check").CheckedModule;
const check_bodies = @import("check").CheckedBodies;

/// Builds small lifted programs whose every value has one zero-sized type:
/// the walk reads only expression shape and labels, never types.
const TestProgram = struct {
    program: Ast.Program,
    ty: Type.TypeId,
    next_symbol: u32 = 1,
    next_binder: u32 = 1,

    fn init(gpa: Allocator) Allocator.Error!TestProgram {
        var program = Ast.Program.init(
            gpa,
            names.NameStore.init(gpa),
            Type.Store.init(gpa),
            .empty, // const_fn_evidence
            .empty, // const_fn_evidence_targets
            .empty, // const_fn_evidence_structurals
            .empty, // const_fn_evidence_frames
            .empty, // exprs
            .empty, // pats
            .empty, // stmts
            .empty, // locals
            .empty, // expr_ids
            .empty, // pat_ids
            .empty, // typed_locals
            .empty, // stmt_ids
            .empty, // field_exprs
            .empty, // field_access_segments
            .empty, // fn_def_captures
            .empty, // capture_operands
            .empty, // record_destructs
            .empty, // str_pattern_steps
            .empty, // branches
            .empty, // if_branches
            .empty, // string_literals
            Mono.ProcDebugNameMap.init(gpa),
            .empty, // source_files
            .empty, // expr_locs
            .empty, // expr_regions
            .empty, // stmt_locs
            .empty, // stmt_regions
            .empty, // inline_scopes
            .empty, // expr_inline_scopes
            .empty, // stmt_inline_scopes
            .empty, // local_names
            .empty, // static_data_values
            .empty, // comptime_sites
            0, // next_symbol
        );
        const ty = try program.types.add(.zst);
        return .{ .program = program, .ty = ty };
    }

    fn deinit(self: *TestProgram) void {
        self.program.deinit();
    }

    fn symbol(self: *TestProgram) Common.Symbol {
        self.next_symbol += 1;
        return @fromBackingInt(self.next_symbol);
    }

    fn tagName(self: *TestProgram, text: []const u8) Allocator.Error!names.TagNameId {
        return self.program.names.internTagLabel(text);
    }

    fn fieldName(self: *TestProgram, text: []const u8) Allocator.Error!names.RecordFieldNameId {
        return self.program.names.internRecordFieldLabel(text);
    }

    fn local(self: *TestProgram) Allocator.Error!Ast.LocalId {
        return self.program.addLocal(self.symbol(), self.ty);
    }

    fn captureLocal(self: *TestProgram) Allocator.Error!Ast.LocalId {
        self.next_binder += 1;
        const binder: check_bodies.BinderId = @fromBackingInt(self.next_binder);
        const key = checked.CaptureId.fromBinder(binder);
        return self.program.addLocalWithCaptureIdentity(self.symbol(), self.ty, binder, key, key, .lexical);
    }

    fn expr(self: *TestProgram, data: Ast.ExprData) Allocator.Error!Ast.ExprId {
        return self.program.addExpr(.{ .ty = self.ty, .data = data });
    }

    fn ref(self: *TestProgram, l: Ast.LocalId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .local = l });
    }

    fn unit(self: *TestProgram) Allocator.Error!Ast.ExprId {
        return self.expr(.unit);
    }

    fn tag(self: *TestProgram, name: []const u8, payloads: []const Ast.ExprId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .tag = .{ .name = try self.tagName(name), .payloads = try self.program.addExprSpan(payloads) } });
    }

    fn record(self: *TestProgram, field: []const u8, value: Ast.ExprId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .record = try self.program.addFieldExprSpan(&.{.{ .name = try self.fieldName(field), .value = value }}) });
    }

    fn update(self: *TestProgram, base: Ast.ExprId, field: []const u8, value: Ast.ExprId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .record_update = .{
            .base = base,
            .fields = try self.program.addFieldExprSpan(&.{.{ .name = try self.fieldName(field), .value = value }}),
        } });
    }

    fn access(self: *TestProgram, receiver: Ast.ExprId, field: []const u8) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .field_access = .{
            .receiver = receiver,
            .segments = try self.program.addFieldAccessSegmentSpan(&.{.{ .field = try self.fieldName(field) }}),
        } });
    }

    fn call(self: *TestProgram, callee: Ast.FnId, args: []const Ast.ExprId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .call_proc = .{ .callee = .{ .lifted = callee }, .args = try self.program.addExprSpan(args) } });
    }

    fn callValue(self: *TestProgram, callee: Ast.ExprId, args: []const Ast.ExprId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .call_value = .{ .callee = callee, .args = try self.program.addExprSpan(args) } });
    }

    /// A value of `fn_id`, storing `values` in its capture slots `slots`.
    fn fnValue(self: *TestProgram, fn_id: Ast.FnId, slots: []const Ast.LocalId, values: []const Ast.ExprId) Allocator.Error!Ast.ExprId {
        var operands: std.ArrayList(Ast.CaptureOperand) = .empty;
        defer operands.deinit(self.program.allocator);
        for (slots, values) |slot, value| try operands.append(self.program.allocator, .{ .id = self.program.captureIdOfLocal(slot), .value = value });
        return self.expr(.{ .fn_ref = .{ .fn_id = fn_id, .captures = try self.program.addCaptureOperandSpan(operands.items) } });
    }

    /// `|a| match a { A => {}, _ => {} }`.
    fn matcher(self: *TestProgram) Allocator.Error!Ast.FnId {
        const a = try self.local();
        return self.function(&.{a}, &.{}, try self.matchOne(try self.ref(a), try self.tagPat("A", &.{}), try self.unit()));
    }

    /// `|a| { held: a }`.
    fn holder(self: *TestProgram) Allocator.Error!Ast.FnId {
        const a = try self.local();
        return self.function(&.{a}, &.{}, try self.record("held", try self.ref(a)));
    }

    fn bind(self: *TestProgram, l: Ast.LocalId) Allocator.Error!Ast.PatId {
        return self.program.addPat(.{ .ty = self.ty, .data = .{ .bind = l } });
    }

    fn wildcard(self: *TestProgram) Allocator.Error!Ast.PatId {
        return self.program.addPat(.{ .ty = self.ty, .data = .wildcard });
    }

    fn tagPat(self: *TestProgram, name: []const u8, payloads: []const Ast.PatId) Allocator.Error!Ast.PatId {
        return self.program.addPat(.{ .ty = self.ty, .data = .{ .tag = .{ .name = try self.tagName(name), .payloads = try self.program.addPatSpan(payloads) } } });
    }

    /// `match scrutinee { pat => body, _ => unit }`.
    fn matchOne(self: *TestProgram, scrutinee: Ast.ExprId, pat: Ast.PatId, body: Ast.ExprId) Allocator.Error!Ast.ExprId {
        const fallback = try self.unit();
        return self.expr(.{ .match_ = .{
            .scrutinee = scrutinee,
            .branches = try self.program.addBranchSpan(&.{
                .{ .pat = pat, .body = body },
                .{ .pat = try self.wildcard(), .body = fallback },
            }),
        } });
    }

    fn let(self: *TestProgram, l: Ast.LocalId, value: Ast.ExprId, rest: Ast.ExprId) Allocator.Error!Ast.ExprId {
        return self.expr(.{ .let_ = .{ .bind = try self.bind(l), .value = value, .rest = rest } });
    }

    fn function(self: *TestProgram, args: []const Ast.LocalId, captures: []const Ast.LocalId, body: Ast.ExprId) Allocator.Error!Ast.FnId {
        const id = try self.program.reserveFnSlot();
        try self.define(id, args, captures, body);
        return id;
    }

    fn define(self: *TestProgram, id: Ast.FnId, args: []const Ast.LocalId, captures: []const Ast.LocalId, body: Ast.ExprId) Allocator.Error!void {
        var arg_locals: std.ArrayList(Ast.TypedLocal) = .empty;
        defer arg_locals.deinit(self.program.allocator);
        for (args) |a| try arg_locals.append(self.program.allocator, .{ .local = a, .ty = self.ty });
        var capture_locals: std.ArrayList(Ast.TypedLocal) = .empty;
        defer capture_locals.deinit(self.program.allocator);
        for (captures) |c| try capture_locals.append(self.program.allocator, .{ .local = c, .ty = self.ty });
        self.program.setFn(id, .{
            .shapes = self.program.finishFnShapes(.{}),
            .symbol = self.symbol(),
            .args = try self.program.addTypedLocalSpan(arg_locals.items),
            .captures = try self.program.addTypedLocalSpan(capture_locals.items),
            .body = .{ .roc = body },
            .ret = self.ty,
        });
    }

    fn bodies(self: *TestProgram, gpa: Allocator) Allocator.Error![]?Ast.ExprId {
        const out = try gpa.alloc(?Ast.ExprId, self.program.fnCount());
        for (out, 0..) |*body, index| body.* = switch (self.program.getFnAt(index).body) {
            .roc => |b| b,
            .hosted => null,
        };
        return out;
    }
};

/// A seed that knows a constructor of each listed kind at each listed path.
const TestSeed = struct {
    known_paths: []const KnownPath,

    const KnownPath = struct { steps: []const Step, kinds: Consumers };

    fn oracle(self: *TestSeed) Oracle {
        return .{ .ctx = self, .known = known };
    }

    fn known(ctx: *anyopaque, path: []const Step, kinds: Consumers) Allocator.Error!bool {
        const self: *TestSeed = @ptrCast(@alignCast(ctx));
        outer: for (self.known_paths) |entry| {
            if (entry.steps.len != path.len) continue;
            for (entry.steps, path) |a, b| if (!a.eql(b)) continue :outer;
            if (entry.kinds.intersectWith(kinds).count() != 0) return true;
        }
        return false;
    }
};

const tag_kinds: Consumers = .initMany(&.{ .match, .loop });
const record_kinds: Consumers = .initOne(.project);

/// Whether the seed meets an argument consumer in `callee`'s extent, asked
/// of a freshly indexed `t`.
fn testConsumes(t: *TestProgram, seed: *TestSeed, callee: Ast.FnId) Allocator.Error!bool {
    const gpa = std.testing.allocator;
    const bodies = try t.bodies(gpa);
    defer gpa.free(bodies);
    const index = try Index.build(gpa, &t.program, bodies);
    defer index.deinit();
    var session = try Session.init(gpa, index, &t.program);
    defer session.deinit();
    return session.calleeConsumes(seed.oracle(), callee, .{ .kind = .arg, .index = 0 });
}

/// Whether every returning path of `fn_id` reads `part` of its last parameter,
/// asked of a freshly indexed `t`.
fn testReadsLast(t: *TestProgram, fn_id: Ast.FnId, part: []const Step) (Allocator.Error || error{TestExpectedEqual})!bool {
    const gpa = std.testing.allocator;
    const bodies = try t.bodies(gpa);
    defer gpa.free(bodies);
    const index = try Index.build(gpa, &t.program, bodies);
    defer index.deinit();
    var session = try Session.init(gpa, index, &t.program);
    defer session.deinit();
    const slot: Slot = .{ .kind = .arg, .index = @intCast(t.program.typedLocalSpan(t.program.getFn(fn_id).args).len - 1) };
    const first = try session.readsOnEveryPath(fn_id, slot, part);
    // The recorded answer agrees with the computed one.
    try std.testing.expectEqual(first, try session.readsOnEveryPath(fn_id, slot, part));
    return first;
}

test "a parameter read in one branch of a match is not read on every path" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const res = try t.local();
    const old = try t.local();
    const keep = try t.function(&.{ res, old }, &.{}, try t.matchOne(try t.ref(res), try t.tagPat("Err", &.{}), try t.ref(old)));
    try std.testing.expect(!try testReadsLast(&t, keep, &.{}));

    // Another name for the parameter is not a read of it.
    const res2 = try t.local();
    const old2 = try t.local();
    const alias = try t.local();
    const renamed = try t.function(&.{ res2, old2 }, &.{}, try t.let(
        alias,
        try t.ref(old2),
        try t.matchOne(try t.ref(res2), try t.tagPat("Err", &.{}), try t.ref(alias)),
    ));
    try std.testing.expect(!try testReadsLast(&t, renamed, &.{}));
}

test "a parameter read before a match, or in every branch that returns, is read on every path" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const res = try t.local();
    const old = try t.local();
    const held = try t.local();
    const before = try t.function(&.{ res, old }, &.{}, try t.let(
        held,
        try t.record("held", try t.ref(old)),
        try t.matchOne(try t.ref(res), try t.tagPat("Err", &.{}), try t.unit()),
    ));
    try std.testing.expect(try testReadsLast(&t, before, &.{}));

    const res2 = try t.local();
    const old2 = try t.local();
    const diverges = try t.function(&.{ res2, old2 }, &.{}, try t.expr(.{ .match_ = .{
        .scrutinee = try t.ref(res2),
        .branches = try t.program.addBranchSpan(&.{
            .{ .pat = try t.tagPat("Err", &.{}), .body = try t.ref(old2) },
            .{ .pat = try t.wildcard(), .body = try t.expr(.@"unreachable") },
        }),
    } }));
    try std.testing.expect(try testReadsLast(&t, diverges, &.{}));
}

test "a parameter passed to a direct call is read as its callee reads it" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const res = try t.local();
    const old = try t.local();
    const keep = try t.function(&.{ res, old }, &.{}, try t.matchOne(try t.ref(res), try t.tagPat("Err", &.{}), try t.ref(old)));
    const outer_res = try t.local();
    const outer_old = try t.local();
    const outer = try t.function(&.{ outer_res, outer_old }, &.{}, try t.call(keep, &.{ try t.ref(outer_res), try t.ref(outer_old) }));
    try std.testing.expect(!try testReadsLast(&t, outer, &.{}));

    const x = try t.local();
    const identity = try t.function(&.{x}, &.{}, try t.ref(x));
    const y = try t.local();
    const caller = try t.function(&.{y}, &.{}, try t.call(identity, &.{try t.ref(y)}));
    try std.testing.expect(try testReadsLast(&t, caller, &.{}));
}

test "a field read in one branch is not read on every path, whatever its record is" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const res = Step.field(try t.fieldName("res"));
    const old = Step.field(try t.fieldName("old"));

    // match s.res { Err => s.old, _ => {} }
    const s = try t.local();
    const reads = try t.function(&.{s}, &.{}, try t.matchOne(try t.access(try t.ref(s), "res"), try t.tagPat("Err", &.{}), try t.access(try t.ref(s), "old")));
    try std.testing.expect(try testReadsLast(&t, reads, &.{res}));
    try std.testing.expect(!try testReadsLast(&t, reads, &.{old}));

    // { res, old } = s
    const s2 = try t.local();
    const res2 = try t.local();
    const old2 = try t.local();
    const destructure = try t.program.addPat(.{ .ty = t.ty, .data = .{ .record = try t.program.addRecordDestructSpan(&.{
        .{ .name = try t.fieldName("res"), .pattern = try t.bind(res2) },
        .{ .name = try t.fieldName("old"), .pattern = try t.bind(old2) },
    }) } });
    const destructures = try t.function(&.{s2}, &.{}, try t.expr(.{ .let_ = .{
        .bind = destructure,
        .value = try t.ref(s2),
        .rest = try t.matchOne(try t.ref(res2), try t.tagPat("Err", &.{}), try t.ref(old2)),
    } }));
    try std.testing.expect(try testReadsLast(&t, destructures, &.{res}));
    try std.testing.expect(!try testReadsLast(&t, destructures, &.{old}));

    // The record passed on whole is read as the callee reads its field.
    const s3 = try t.local();
    const forwards = try t.function(&.{s3}, &.{}, try t.call(destructures, &.{try t.ref(s3)}));
    try std.testing.expect(try testReadsLast(&t, forwards, &.{res}));
    try std.testing.expect(!try testReadsLast(&t, forwards, &.{old}));

    // Replacing a field is no read of what it held.
    const s4 = try t.local();
    const replaces = try t.function(&.{s4}, &.{}, try t.update(try t.ref(s4), "old", try t.unit()));
    try std.testing.expect(try testReadsLast(&t, replaces, &.{res}));
    try std.testing.expect(!try testReadsLast(&t, replaces, &.{old}));
}

test "a parameter only a recursive call receives is not read" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const x = try t.local();
    const loop = try t.program.reserveFnSlot();
    try t.define(loop, &.{x}, &.{}, try t.call(loop, &.{try t.ref(x)}));
    try std.testing.expect(!try testReadsLast(&t, loop, &.{}));
}

test "a known part the callee only stores meets no consumer" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const x = try t.local();
    const callee = try t.function(&.{x}, &.{}, try t.record("held", try t.ref(x)));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(!try testConsumes(&t, &seed, callee));
}

test "a known tag the callee matches meets the match" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const x = try t.local();
    const callee = try t.function(&.{x}, &.{}, try t.matchOne(try t.ref(x), try t.tagPat("A", &.{}), try t.unit()));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(try testConsumes(&t, &seed, callee));
}

test "a node with two parents in one body is followed through both" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const x = try t.local();
    const held = try t.local();
    // One expression node is both the bound value and the scrutinee.
    const shared = try t.ref(x);
    const body = try t.let(held, shared, try t.matchOne(shared, try t.tagPat("A", &.{}), try t.record("held", try t.ref(held))));
    const callee = try t.function(&.{x}, &.{}, body);
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(try testConsumes(&t, &seed, callee));
}

test "a node two bodies share keeps each body's uses apart" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const x = try t.local();
    const shared = try t.tag("Wrap", &.{try t.ref(x)});
    // The callee only stores the node; another body matches the same node.
    const callee = try t.function(&.{x}, &.{}, try t.record("held", shared));
    const p = try t.local();
    _ = try t.function(&.{}, &.{}, try t.matchOne(shared, try t.tagPat("Wrap", &.{try t.bind(p)}), try t.matchOne(try t.ref(p), try t.tagPat("A", &.{}), try t.unit())));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(!try testConsumes(&t, &seed, callee));
}

test "a part wrapped by the caller crosses two calls to the read that unwraps it" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    // h(r) = match r.mode { A => {} }
    const r_h = try t.local();
    const h = try t.function(&.{r_h}, &.{}, try t.matchOne(try t.access(try t.ref(r_h), "mode"), try t.tagPat("A", &.{}), try t.unit()));
    // g(r) = h(r)
    const r_g = try t.local();
    const g = try t.function(&.{r_g}, &.{}, try t.call(h, &.{try t.ref(r_g)}));
    // f(x) = g({ mode: x })
    const x = try t.local();
    const f = try t.function(&.{x}, &.{}, try t.call(g, &.{try t.record("mode", try t.ref(x))}));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(try testConsumes(&t, &seed, f));
}

test "a record update hides the fields it replaces and passes the rest through" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const mode = Step.field(try t.fieldName("mode"));
    const kind = Step.field(try t.fieldName("kind"));
    var seed: TestSeed = .{ .known_paths = &.{
        .{ .steps = &.{}, .kinds = record_kinds },
        .{ .steps = &.{mode}, .kinds = tag_kinds },
        .{ .steps = &.{kind}, .kinds = tag_kinds },
    } };
    {
        // g(r) = match r.mode {..}; f(x) = g({ ..x, mode: B })
        const r = try t.local();
        const g = try t.function(&.{r}, &.{}, try t.matchOne(try t.access(try t.ref(r), "mode"), try t.tagPat("A", &.{}), try t.unit()));
        const x = try t.local();
        const f = try t.function(&.{x}, &.{}, try t.call(g, &.{try t.update(try t.ref(x), "mode", try t.tag("B", &.{}))}));
        try std.testing.expect(!try testConsumes(&t, &seed, f));
    }
    {
        // g(r) = match r.kind {..}; f(x) = g({ ..x, mode: B })
        const r = try t.local();
        const g = try t.function(&.{r}, &.{}, try t.matchOne(try t.access(try t.ref(r), "kind"), try t.tagPat("A", &.{}), try t.unit()));
        const x = try t.local();
        const f = try t.function(&.{x}, &.{}, try t.call(g, &.{try t.update(try t.ref(x), "mode", try t.tag("B", &.{}))}));
        try std.testing.expect(try testConsumes(&t, &seed, f));
    }
}

test "a loop that wraps the known part on every pass stops at the back edge" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const x = try t.local();
    const acc = try t.local();
    const q = try t.local();
    // loop (acc = Hold(x)) {
    //     match acc { Wrap(Wrap(Hold(q))) => match q { A => {} }, _ => continue Wrap(acc) }
    // }
    const unwrapped = try t.tagPat("Wrap", &.{try t.tagPat("Wrap", &.{try t.tagPat("Hold", &.{try t.bind(q)})})});
    const inner = try t.matchOne(try t.ref(q), try t.tagPat("A", &.{}), try t.unit());
    const again = try t.expr(.{ .continue_ = .{ .values = try t.program.addExprSpan(&.{try t.tag("Wrap", &.{try t.ref(acc)})}) } });
    const loop_body = try t.expr(.{ .match_ = .{
        .scrutinee = try t.ref(acc),
        .branches = try t.program.addBranchSpan(&.{
            .{ .pat = unwrapped, .body = inner },
            .{ .pat = try t.wildcard(), .body = again },
        }),
    } });
    const loop = try t.expr(.{ .loop_ = .{
        .params = try t.program.addTypedLocalSpan(&.{.{ .local = acc, .ty = t.ty }}),
        .initial_values = try t.program.addExprSpan(&.{try t.tag("Hold", &.{try t.ref(x)})}),
        .body = loop_body,
    } });
    const f = try t.function(&.{x}, &.{}, loop);
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(!try testConsumes(&t, &seed, f));
}

test "a function value that escapes through the result consumes its captures" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    // The closure's body matches its capture.
    const captured = try t.captureLocal();
    const closure = try t.function(&.{}, &.{captured}, try t.matchOne(try t.ref(captured), try t.tagPat("A", &.{}), try t.unit()));
    // f(x) = the closure, capturing x
    const x = try t.local();
    const capture_id = t.program.captureIdOfLocal(captured);
    const value = try t.expr(.{ .fn_ref = .{
        .fn_id = closure,
        .captures = try t.program.addCaptureOperandSpan(&.{.{ .id = capture_id, .value = try t.ref(x) }}),
    } });
    const f = try t.function(&.{x}, &.{}, value);
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(try testConsumes(&t, &seed, f));
}

test "an argument the callee returns meets the caller's match" {
    const gpa = std.testing.allocator;
    var t = try TestProgram.init(gpa);
    defer t.deinit();
    const x = try t.local();
    const identity = try t.function(&.{x}, &.{}, try t.ref(x));
    const r = try t.local();
    const call = try t.call(identity, &.{try t.tag("A", &.{})});
    const caller = try t.function(&.{}, &.{}, try t.let(r, call, try t.matchOne(try t.ref(r), try t.tagPat("A", &.{}), try t.unit())));
    const bodies = try t.bodies(gpa);
    defer gpa.free(bodies);
    const index = try Index.build(gpa, &t.program, bodies);
    defer index.deinit();
    var session = try Session.init(gpa, index, &t.program);
    defer session.deinit();
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(!try session.calleeConsumes(seed.oracle(), identity, .{ .kind = .arg, .index = 0 }));
    try std.testing.expect(try session.argumentCrosses(seed.oracle(), caller, &.{}, call, identity, .{ .kind = .arg, .index = 0 }));
}

test "what one call returns does not reach another call of the same function" {
    const gpa = std.testing.allocator;
    var t = try TestProgram.init(gpa);
    defer t.deinit();
    const y = try t.local();
    const identity = try t.function(&.{y}, &.{}, try t.ref(y));
    // The caller stores what the call on the known part returns, and matches
    // only what the call on a record holding it returns.
    const x = try t.local();
    const plain = try t.local();
    const wrapped = try t.local();
    const matched = try t.matchOne(try t.ref(wrapped), try t.tagPat("A", &.{}), try t.record("held", try t.ref(plain)));
    const second = try t.let(wrapped, try t.call(identity, &.{try t.record("held", try t.ref(x))}), matched);
    const callee = try t.function(&.{x}, &.{}, try t.let(plain, try t.call(identity, &.{try t.ref(x)}), second));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    const bodies = try t.bodies(gpa);
    defer gpa.free(bodies);
    const index = try Index.build(gpa, &t.program, bodies);
    defer index.deinit();
    var session = try Session.init(gpa, index, &t.program);
    defer session.deinit();
    const slot: Slot = .{ .kind = .arg, .index = 0 };
    try std.testing.expect(!try session.calleeConsumes(seed.oracle(), callee, slot));

    // The walk that merges both calls cannot tell them apart.
    try session.walk.begin(&session, seed.oracle(), argument_consumers, callee, &.{}, .merged);
    defer session.walk.end();
    try session.walk.seed(.{ .body = .{ .callee = callee, .slot = slot } });
    try std.testing.expect(try session.walk.run());
}

test "an argument of a called function value meets what the function does with it" {
    for ([_]bool{ true, false }) |matches| {
        var t = try TestProgram.init(std.testing.allocator);
        defer t.deinit();
        const target = if (matches) try t.matcher() else try t.holder();
        // apply(f, a) = f(a)
        const f = try t.local();
        const a = try t.local();
        const apply = try t.function(&.{ f, a }, &.{}, try t.callValue(try t.ref(f), &.{try t.ref(a)}));
        // outer(x) = { g = target; apply(g, x) }
        const x = try t.local();
        const g = try t.local();
        const outer = try t.function(&.{x}, &.{}, try t.let(g, try t.fnValue(target, &.{}, &.{}), try t.call(apply, &.{ try t.ref(g), try t.ref(x) })));
        var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
        try std.testing.expectEqual(matches, try testConsumes(&t, &seed, outer));
    }
}

test "a function value's captured function meets the captured value it is called with" {
    for ([_]bool{ true, false }) |matches| {
        var t = try TestProgram.init(std.testing.allocator);
        defer t.deinit();
        const target = if (matches) try t.matcher() else try t.holder();
        // step = || advance((state, {})), where the callee reads the tuple
        const advance = try t.captureLocal();
        const state = try t.captureLocal();
        const step = try t.function(&.{}, &.{ advance, state }, try t.callValue(try t.ref(advance), &.{try t.ref(state)}));
        // custom(s, f) = { step: a value of step capturing f and s }
        const s = try t.local();
        const f = try t.local();
        const custom = try t.function(&.{ s, f }, &.{}, try t.record("step", try t.fnValue(step, &.{ advance, state }, &.{ try t.ref(f), try t.ref(s) })));
        // outer(x) = custom(x, target)
        const x = try t.local();
        const outer = try t.function(&.{x}, &.{}, try t.call(custom, &.{ try t.ref(x), try t.fnValue(target, &.{}, &.{}) }));
        // The step function value leaves through `outer`'s result, so only
        // the site that built it says what `advance` is.
        var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
        try std.testing.expectEqual(matches, try testConsumes(&t, &seed, outer));
    }
}

test "what a called function value returns goes to its call" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const a = try t.local();
    const identity = try t.function(&.{a}, &.{}, try t.ref(a));
    // apply(f, b) = match f(b) { A => {}, _ => {} }
    const f = try t.local();
    const b = try t.local();
    const call = try t.callValue(try t.ref(f), &.{try t.ref(b)});
    const apply = try t.function(&.{ f, b }, &.{}, try t.matchOne(call, try t.tagPat("A", &.{}), try t.unit()));
    const x = try t.local();
    const outer = try t.function(&.{x}, &.{}, try t.call(apply, &.{ try t.fnValue(identity, &.{}, &.{}), try t.ref(x) }));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(try testConsumes(&t, &seed, outer));
}

test "a function value reached through inline frames is found where the outermost body builds it" {
    const gpa = std.testing.allocator;
    for ([_]bool{ true, false }) |matches| {
        var t = try TestProgram.init(gpa);
        defer t.deinit();
        const target = if (matches) try t.matcher() else try t.holder();
        const made = try t.function(&.{}, &.{}, try t.tag("A", &.{}));
        // step = || advance(made()), capturing advance
        const advance = try t.captureLocal();
        const make_call = try t.call(made, &.{});
        const step = try t.function(&.{}, &.{advance}, try t.callValue(try t.ref(advance), &.{make_call}));
        // run(s) = s()
        const s = try t.local();
        const step_call = try t.callValue(try t.ref(s), &.{});
        const run = try t.function(&.{s}, &.{}, step_call);
        // outer() = run(a value of step capturing target)
        const run_call = try t.call(run, &.{try t.fnValue(step, &.{advance}, &.{try t.fnValue(target, &.{}, &.{})})});
        const outer = try t.function(&.{}, &.{}, run_call);

        const bodies = try t.bodies(gpa);
        defer gpa.free(bodies);
        const index = try Index.build(gpa, &t.program, bodies);
        defer index.deinit();
        var session = try Session.init(gpa, index, &t.program);
        defer session.deinit();
        var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
        const frames = [_]RootFrame{ .{ .fn_id = run, .call_expr = run_call }, .{ .fn_id = step, .call_expr = step_call } };
        try std.testing.expectEqual(matches, try session.resultCrosses(seed.oracle(), outer, &frames, make_call));
    }
}

test "a function value passed on by a recursive function ends the search for what it is" {
    var t = try TestProgram.init(std.testing.allocator);
    defer t.deinit();
    const f = try t.local();
    const a = try t.local();
    const again = try t.program.reserveFnSlot();
    // again(f, a) = { f(a); again(f, a) }, and no caller names f
    const g = try t.local();
    try t.define(again, &.{ a, f }, &.{}, try t.let(g, try t.callValue(try t.ref(f), &.{try t.ref(a)}), try t.call(again, &.{ try t.ref(a), try t.ref(f) })));
    var seed: TestSeed = .{ .known_paths = &.{.{ .steps = &.{}, .kinds = tag_kinds }} };
    try std.testing.expect(!try testConsumes(&t, &seed, again));
}

test "a deep recursive walk over a wide recursive type follows only known structure" {
    // A checker over a union of many variants, each holding a record of
    // further nodes, the shape of a parser's syntax tree: a type with
    // thousands of parts. A seed that knows two levels of one node is
    // followed through those levels only.
    const gpa = std.testing.allocator;
    var t = try TestProgram.init(gpa);
    defer t.deinit();
    const variants = 200;
    const fields = [_][]const u8{ "left", "right", "body", "args" };
    const check_fn = try t.program.reserveFnSlot();
    const node = try t.local();
    var branches: std.ArrayList(Ast.Branch) = .empty;
    defer branches.deinit(gpa);
    var name_buf: [32]u8 = undefined;
    for (0..variants) |v| {
        const payload = try t.local();
        var calls: std.ArrayList(Ast.ExprId) = .empty;
        defer calls.deinit(gpa);
        for (fields) |field| try calls.append(gpa, try t.call(check_fn, &.{try t.access(try t.ref(payload), field)}));
        const name = try std.fmt.bufPrint(&name_buf, "V{d}", .{v});
        try branches.append(gpa, .{
            .pat = try t.tagPat(name, &.{try t.bind(payload)}),
            .body = try t.expr(.{ .tuple = try t.program.addExprSpan(calls.items) }),
        });
    }
    try t.define(check_fn, &.{node}, &.{}, try t.expr(.{ .match_ = .{
        .scrutinee = try t.ref(node),
        .branches = try t.program.addBranchSpan(branches.items),
    } }));
    // entry(r) = (check(r.left), check(r.right), check(r.body), check(r.args))
    const r = try t.local();
    var entry_calls: std.ArrayList(Ast.ExprId) = .empty;
    defer entry_calls.deinit(gpa);
    for (fields) |field| try entry_calls.append(gpa, try t.call(check_fn, &.{try t.access(try t.ref(r), field)}));
    const entry = try t.function(&.{r}, &.{}, try t.expr(.{ .tuple = try t.program.addExprSpan(entry_calls.items) }));
    const v7 = Step.payload(try t.tagName("V7"), 0);
    const left = Step.field(try t.fieldName("left"));
    const inner = Step.field(try t.fieldName("inner"));
    // A record whose `inner` is known reaches no consumer: no part the
    // checker reads is known.
    var stored: TestSeed = .{ .known_paths = &.{
        .{ .steps = &.{}, .kinds = record_kinds },
        .{ .steps = &.{inner}, .kinds = tag_kinds },
    } };
    try std.testing.expect(!try testConsumes(&t, &stored, entry));
    // A record whose `left` is a known `V7` node meets the checker's match.
    var read: TestSeed = .{ .known_paths = &.{
        .{ .steps = &.{}, .kinds = record_kinds },
        .{ .steps = &.{left}, .kinds = tag_kinds },
        .{ .steps = &.{ left, v7 }, .kinds = record_kinds },
    } };
    try std.testing.expect(try testConsumes(&t, &read, entry));
}

test "a projected record result is productive only when a known tag or callable inside it meets a consumer" {
    const gpa = std.testing.allocator;
    var t = try TestProgram.init(gpa);
    defer t.deinit();
    const field = Step.field(try t.fieldName("value"));
    const callee = try t.function(&.{}, &.{}, try t.unit());
    const call_plain = try t.call(callee, &.{});
    const caller_project = try t.function(&.{}, &.{}, try t.access(call_plain, "value"));
    const call_matched = try t.call(callee, &.{});
    const caller_match = try t.function(&.{}, &.{}, try t.matchOne(try t.access(call_matched, "value"), try t.tagPat("A", &.{}), try t.unit()));
    const bodies = try t.bodies(gpa);
    defer gpa.free(bodies);
    const index = try Index.build(gpa, &t.program, bodies);
    defer index.deinit();
    var session = try Session.init(gpa, index, &t.program);
    defer session.deinit();

    // Reading a field of a returned record of opaque values is not productive by itself.
    var opaque_record: TestSeed = .{ .known_paths = &.{
        .{ .steps = &.{}, .kinds = record_kinds },
    } };
    try std.testing.expect(!try session.resultCrosses(opaque_record.oracle(), caller_project, &.{}, call_plain));
    try std.testing.expect(!try session.resultCrosses(opaque_record.oracle(), caller_match, &.{}, call_matched));

    // A known tag inside the returned record still crosses through the field read to the match.
    var tagged_record: TestSeed = .{ .known_paths = &.{
        .{ .steps = &.{}, .kinds = record_kinds },
        .{ .steps = &.{field}, .kinds = tag_kinds },
    } };
    try std.testing.expect(!try session.resultCrosses(tagged_record.oracle(), caller_project, &.{}, call_plain));
    try std.testing.expect(try session.resultCrosses(tagged_record.oracle(), caller_match, &.{}, call_matched));
}

test "builtAt follows field reads when a constructor copies fields from a config record and terminates on recursive field reads" {
    const gpa = std.testing.allocator;
    var t = try TestProgram.init(gpa);
    defer t.deinit();

    // `custom = |config| { tag: config.tag }`
    const cfg = try t.local();
    const custom = try t.function(&.{cfg}, &.{}, try t.record("tag", try t.access(try t.ref(cfg), "tag")));
    // `make = || custom({ tag: A })`
    const make = try t.function(&.{}, &.{}, try t.call(custom, &.{try t.record("tag", try t.tag("A", &.{}))}));
    // `rec = || rec().tag` (recursive field read must terminate with empty Built)
    const rec = try t.program.reserveFnSlot();
    try t.define(rec, &.{}, &.{}, try t.access(try t.call(rec, &.{}), "tag"));

    const bodies = try t.bodies(gpa);
    defer gpa.free(bodies);
    const index = try Index.build(gpa, &t.program, bodies);
    defer index.deinit();
    var session = try Session.init(gpa, index, &t.program);
    defer session.deinit();

    const tag_step = Step.field(try t.fieldName("tag"));
    const built_make = try session.builtAt(make, try session.pathOf(&.{tag_step}));
    try std.testing.expect(built_make.kinds.contains(.match));

    const built_rec = try session.builtAt(rec, .root);
    try std.testing.expectEqual(@as(usize, 0), built_rec.kinds.count());
}
