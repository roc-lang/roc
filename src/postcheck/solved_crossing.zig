//! Direct calls that Solved inline analysis inlines because a known value
//! crosses them.
//!
//! A call is a candidate when its callee neither takes, captures nor returns
//! a value that can hold a function. Inlining such a call moves no callable
//! across a procedure boundary, so it cannot change a lambda set, and it is
//! decided here, after lambda solving, from the program's exact calls.
//! SpecConstr decides every call whose callee holds a function, and the
//! callable-free calls a callable is chosen by (`InlineCrossing.Scope`).
//!
//! Whether to inline one call depends on where its body is lowered: a value
//! an enclosing inlined call built can cross into it, and its result can
//! cross out into that call's own caller. A decision is therefore made for a
//! call in a context, the chain of inlined calls from a lowered procedure to
//! the body holding the call, and `Contexts` stores the chains that hold a
//! crossing call as a tree.
//!
//! `run` explores outward from the functions the program enters other than by
//! a direct call, following each call that stays a call to its callee, so
//! only procedures that are lowered are explored. The calls of each body come
//! from the count of procedure uses SpecConstr ends with, and a body is
//! indexed for crossing queries only once a query reads it. See design.md
//! "SpecConstr And Loop Scalarization".

const std = @import("std");
const collections = @import("collections");

const Common = @import("common.zig");
const Lifted = @import("monotype_lifted/ast.zig");
const InlineCrossing = @import("monotype_lifted/inline_crossing.zig");
const SpecConstr = @import("monotype_lifted/spec_constr.zig");
const Solved = @import("lambda_solved/ast.zig");
const Instances = @import("lambda_solved/instances.zig");
const SolvedInline = @import("solved_inline.zig");

const Allocator = std.mem.Allocator;
const GuardedList = collections.GuardedList;
const SpecFnId = Instances.SpecFnId;
const OptionalU32 = collections.OptionalU32;

/// Most lifted expressions a body copied by a crossing call can hold.
const callee_expr_limit: u32 = 200;
/// Most lifted expressions crossing calls can copy into one lowered procedure.
const procedure_growth_limit: u32 = 65536;

/// Where a body is lowered.
pub const Context = struct {
    /// The body's node, absent when neither it nor any body inlined beneath
    /// it holds a crossing call.
    node: OptionalU32 = .none,
    /// Whether a crossing call lies between the lowered procedure and the
    /// body. The body is then one of several copies, and a body the program
    /// calls once must not be inlined into it.
    copied: bool = false,
};

/// One body lowered in one place.
const Node = struct {
    callee: SpecFnId,
    /// The inlined body; absent for a lowered procedure's own.
    body: collections.OptionalId(Lifted.ExprId),
    /// Whether the call inlines because a value crosses it, rather than
    /// because of what its callee is (`SolvedInline.InlineKind`).
    crosses: bool,
};

const ChildKey = struct { parent: u32, call: Lifted.ExprId };

/// The inlined calls of every lowered procedure that lead to a crossing call.
/// Functions are named by the procedure they lower to
/// (`Instances.Table.specFnProcedure`), since lowering keeps one spec function
/// for all those that lower alike.
pub const Contexts = struct {
    nodes: std.ArrayList(Node) = .empty,
    children: std.AutoHashMapUnmanaged(ChildKey, u32) = .empty,
    /// The node of each lowered procedure that holds a crossing call.
    procedures: collections.DenseMapUnmanaged(SpecFnId, u32) = .empty,
    /// The bodies crossing calls inline.
    crossed: collections.DenseMapUnmanaged(SpecFnId, Lifted.ExprId) = .empty,

    /// Free the contexts.
    pub fn deinit(self: *Contexts, allocator: Allocator) void {
        self.nodes.deinit(allocator);
        self.children.deinit(allocator);
        self.procedures.deinit(allocator);
        self.crossed.deinit(allocator);
        self.* = .{};
    }

    /// A call that has a node in a context.
    pub const Call = struct { body: Lifted.ExprId, node: u32, crosses: bool };

    /// The context of the body of `fn_id`, lowered as a procedure.
    pub fn procedure(self: *const Contexts, fn_id: SpecFnId) Context {
        return .{ .node = if (self.procedures.get(fn_id)) |node| .some(node) else .none };
    }

    /// The node of `call` to `callee` in the body `context` stands for.
    pub fn callIn(self: *const Contexts, context: Context, call: Lifted.ExprId, callee: SpecFnId) ?Call {
        const parent = context.node.get() orelse return null;
        const node = self.children.get(.{ .parent = parent, .call = call }) orelse return null;
        const entry = self.nodes.items[node];
        if (entry.callee != callee) Common.invariant("an inline context named another callee than its call");
        const body = entry.body.get() orelse Common.invariant("an inlined call's context had no body");
        return .{ .body = body, .node = node, .crosses = entry.crosses };
    }

    /// The body of `fn_id`, if some crossing call inlines it.
    pub fn crossedBody(self: *const Contexts, fn_id: SpecFnId) ?Lifted.ExprId {
        return self.crossed.get(fn_id);
    }
};

/// Decide the crossing calls of every procedure `solved` lowers. `kinds` holds
/// what the plan inlines whatever crosses it, `usage` each function's uses,
/// both by spec function, and `calls` the program's direct calls.
pub fn run(
    allocator: Allocator,
    solved: *const Solved.Program,
    kinds: []const SolvedInline.InlineKind,
    usage: []const Instances.ProcedureUse,
    calls: []const SpecConstr.DirectCall,
) Allocator.Error!Contexts {
    if (calls.len == 0) return .{};
    const index = try InlineCrossing.Index.initOnDemand(allocator, &solved.lifted, solved.poly.fn_groups.items);
    defer index.deinit();
    var session = try InlineCrossing.Session.initOnDemand(allocator, index, &solved.lifted);
    defer session.deinit();
    var body_calls = try BodyCalls.init(allocator, solved.lifted.fnCount(), calls);
    defer body_calls.deinit(allocator);

    var explorer = Explorer{
        .allocator = allocator,
        .solved = solved,
        .kinds = kinds,
        .usage = usage,
        .session = &session,
        .body_calls = body_calls,
        .entered = try std.DynamicBitSetUnmanaged.initEmpty(allocator, kinds.len),
        .query_arena = collections.SingleThreadArena.init(allocator),
    };
    defer explorer.deinit();
    errdefer explorer.contexts.deinit(allocator);

    for (usage, 0..) |use, spec| {
        if (use.is_root or use.value_refs != 0) try explorer.enter(@fromBackingInt(@as(u32, @intCast(spec))));
    }
    for (solved.lifted.literalRootsView()) |root| try explorer.enter(@fromBackingInt(@backingInt(root.fn_id)));
    for (solved.layout_requests.items) |request| {
        if (request.fn_id) |fn_id| try explorer.enter(@fromBackingInt(@backingInt(fn_id)));
    }
    while (explorer.procedures.pop()) |fn_id| try explorer.explore(fn_id);
    return explorer.contexts;
}

/// The direct calls each lifted body holds.
const BodyCalls = struct {
    /// Where each function's calls start in `exprs`, and past the last
    /// function the end.
    starts: []u32,
    exprs: []Lifted.ExprId,

    fn init(allocator: Allocator, fn_count: usize, calls: []const SpecConstr.DirectCall) Allocator.Error!BodyCalls {
        const starts = try allocator.alloc(u32, fn_count + 1);
        errdefer allocator.free(starts);
        @memset(starts, 0);
        for (calls) |call| starts[@backingInt(call.owner)] += 1;
        var end: u32 = 0;
        for (starts) |*start| {
            end += start.*;
            start.* = end;
        }
        const exprs = try allocator.alloc(Lifted.ExprId, calls.len);
        // Each start counts down from its function's end as its calls are
        // placed.
        for (calls) |call| {
            const start = &starts[@backingInt(call.owner)];
            start.* -= 1;
            exprs[start.*] = call.expr;
        }
        return .{ .starts = starts, .exprs = exprs };
    }

    fn deinit(self: *BodyCalls, allocator: Allocator) void {
        allocator.free(self.starts);
        allocator.free(self.exprs);
    }

    fn of(self: BodyCalls, fn_id: Lifted.FnId) []const Lifted.ExprId {
        const raw = @backingInt(fn_id);
        return self.exprs[self.starts[raw]..self.starts[raw + 1]];
    }
};

const Explorer = struct {
    allocator: Allocator,
    solved: *const Solved.Program,
    kinds: []const SolvedInline.InlineKind,
    usage: []const Instances.ProcedureUse,
    session: *InlineCrossing.Session,
    body_calls: BodyCalls,
    contexts: Contexts = .{},
    /// The procedures entered, each once, and those not explored yet.
    entered: std.DynamicBitSetUnmanaged,
    procedures: std.ArrayList(SpecFnId) = .empty,
    /// The bodies from the procedure being explored to the one whose calls
    /// are being decided, and the same bodies as the session reads them.
    bodies: std.ArrayList(Body) = .empty,
    frames: std.ArrayList(InlineCrossing.RootFrame) = .empty,
    /// How many expressions crossing calls may still copy into the procedure
    /// being explored.
    growth: u32 = 0,
    /// Each function's body size, counted when a crossing call first reaches
    /// it.
    sizes: collections.DenseMapUnmanaged(Lifted.FnId, u32) = .empty,
    /// One query's storage.
    query_arena: collections.SingleThreadArena,

    const Body = struct {
        fn_id: SpecFnId,
        env: Instances.Env,
        node: u32,
        /// The call this body is inlined at, in the body before it.
        call: collections.OptionalId(Lifted.ExprId),
        crosses: bool,
        copied: bool,
        /// Whether this body or one inlined beneath it holds a crossing call.
        holds_crossing: bool = false,
        next_call: u32 = 0,
    };

    fn deinit(self: *Explorer) void {
        self.entered.deinit(self.allocator);
        self.procedures.deinit(self.allocator);
        self.bodies.deinit(self.allocator);
        self.frames.deinit(self.allocator);
        self.sizes.deinit(self.allocator);
        self.query_arena.deinit();
    }

    fn sourceOf(self: *const Explorer, fn_id: SpecFnId) Lifted.FnId {
        return self.solved.instances.specFnSource(fn_id);
    }

    /// Explore the procedure `spec_fn` lowers to, unless it was entered before.
    fn enter(self: *Explorer, spec_fn: SpecFnId) Allocator.Error!void {
        const fn_id = self.solved.instances.specFnProcedure(spec_fn);
        const raw = @backingInt(fn_id);
        if (self.entered.isSet(raw)) return;
        self.entered.set(raw);
        if (self.body_calls.of(self.sourceOf(fn_id)).len != 0) try self.procedures.append(self.allocator, fn_id);
    }

    /// Decide every call in `procedure` and in the bodies inlined into it. The
    /// inlined bodies are held on an explicit stack, so chains of calls never
    /// become native call depth.
    fn explore(self: *Explorer, procedure: SpecFnId) Allocator.Error!void {
        self.growth = procedure_growth_limit;
        try self.pushBody(procedure, .none, .none, false, false);
        while (self.bodies.items.len != 0) {
            const depth = self.bodies.items.len - 1;
            const body = &self.bodies.items[depth];
            const calls = self.body_calls.of(self.sourceOf(body.fn_id));
            if (body.next_call == calls.len) {
                try self.popBody();
                continue;
            }
            const call = calls[body.next_call];
            body.next_call += 1;
            try self.decide(call, body.env, body.copied);
        }
    }

    fn pushBody(self: *Explorer, fn_id: SpecFnId, call: collections.OptionalId(Lifted.ExprId), inlined: collections.OptionalId(Lifted.ExprId), crosses: bool, copied: bool) Allocator.Error!void {
        const node: u32 = @intCast(self.contexts.nodes.items.len);
        try self.contexts.nodes.append(self.allocator, .{ .callee = fn_id, .body = inlined, .crosses = crosses });
        try self.bodies.append(self.allocator, .{
            .fn_id = fn_id,
            .env = self.solved.instances.specFnEnv(fn_id),
            .node = node,
            .call = call,
            .crosses = crosses,
            .copied = copied,
        });
        if (call.get()) |call_expr| try self.frames.append(self.allocator, .{ .fn_id = self.sourceOf(fn_id), .call_expr = call_expr });
    }

    /// Finish the innermost body, keeping its node when lowering has to find
    /// it. A body no crossing call lies in or leads to is lowered alike in
    /// every context, and then every node made after its own is gone too.
    fn popBody(self: *Explorer) Allocator.Error!void {
        const body = self.bodies.pop() orelse Common.invariant("inline context exploration lost its innermost body");
        const parent: ?*Body = if (self.bodies.items.len == 0) null else &self.bodies.items[self.bodies.items.len - 1];
        if (parent != null) _ = self.frames.pop();
        if (!body.crosses and !body.holds_crossing) {
            if (self.contexts.nodes.items.len != body.node + 1) Common.invariant("a dropped inline context still had contexts beneath it");
            self.contexts.nodes.shrinkRetainingCapacity(body.node);
            return;
        }
        if (parent) |outer| {
            outer.holds_crossing = true;
            const call = body.call.get() orelse Common.invariant("an inlined body named no call");
            try self.contexts.children.put(self.allocator, .{ .parent = outer.node, .call = call }, body.node);
        } else {
            try self.contexts.procedures.put(self.allocator, body.fn_id, body.node);
        }
    }

    /// Decide `call`, which the innermost body holds, and queue its callee's
    /// body to be explored next where it inlines.
    fn decide(self: *Explorer, call_expr: Lifted.ExprId, env: Instances.Env, copied: bool) Allocator.Error!void {
        const program = &self.solved.lifted;
        const call = program.getExpr(call_expr).data.call_proc;
        const callee = Lifted.localDirectCallee(call) orelse Common.invariant("a recorded direct call named no local callee");
        const fn_id = self.solved.instances.specFnProcedure(self.solved.instances.specFn(callee, Instances.referenceEnv(self.solved, call_expr, callee, env)));
        const body = switch (program.getFn(callee).body) {
            .roc => |body| body,
            .hosted => return,
        };
        if (call.is_cold) return self.enter(fn_id);
        // A body can use one call expression in several places; they are one
        // call to every query, and lowering finds one node for them.
        const parent = self.bodies.items[self.bodies.items.len - 1].node;
        if (self.contexts.children.contains(.{ .parent = parent, .call = call_expr })) return;

        const inlines_always = switch (self.kinds[@backingInt(fn_id)]) {
            .none => false,
            .wrapper => true,
            .single_use => !copied,
            .source_single_use => Common.invariant("crossing calls were decided for a program that inlines by its modules' source"),
        };
        if (inlines_always) return self.pushBody(fn_id, .some(call_expr), .some(body), false, copied);
        if (try self.valueCrosses(call_expr, call, callee, fn_id, body)) {
            self.growth -= try self.sizeOf(callee, body);
            if (@import("base").dev_diagnostics.get(.crossing_experiment)) |v| if (v.len > 1) std.debug.print("CROSS depth={d} in={d} call={d} callee={d} size={d}\n", .{ self.bodies.items.len, @backingInt(self.sourceOf(self.bodies.items[self.bodies.items.len - 1].fn_id)), @backingInt(call_expr), @backingInt(callee), try self.sizeOf(callee, body) });
            try self.contexts.crossed.put(self.allocator, fn_id, body);
            return self.pushBody(fn_id, .some(call_expr), .some(body), true, true);
        }
        try self.enter(fn_id);
    }

    /// Whether the innermost body's call `call_expr` inlines because a known
    /// value crosses it: a known part of an operand reaches a `match` or a
    /// loop's state inside the callee, or through its result around the call,
    /// or a part the callee builds reaches one around the call.
    fn valueCrosses(self: *Explorer, call_expr: Lifted.ExprId, call: @FieldType(Lifted.ExprData, "call_proc"), callee: Lifted.FnId, fn_id: SpecFnId, body: Lifted.ExprId) Allocator.Error!bool {
        const program = &self.solved.lifted;
        // A demand-shaped callee's body is typed at its holes and layout
        // representatives (design.md "Specialization By Demand"), and a
        // layout-resolved wrapper stays a call so LIR lowering can fold its
        // `match`.
        if (call.demand_shaped) return false;
        // A body that uses `?` holds a `return` for each, and is inlined only
        // where it is the program's one call (`InlineKind.single_use`): such
        // bodies run in chains, a parser's steps for one, and a copy at every
        // call that matches a step's result would copy the chain beneath it.
        if (self.usage[@backingInt(fn_id)].contains_return) return false;
        if (Lifted.layoutResolvedOpOf(program, body) != null) return false;
        if (!try self.session.signatureIsCallableFree(callee)) return false;
        // Recursion stays a call.
        for (self.bodies.items) |outer| if (self.sourceOf(outer.fn_id) == callee) return false;
        const size = try self.sizeOf(callee, body);
        if (size > callee_expr_limit or size > self.growth) return false;

        defer _ = self.query_arena.reset(.retain_capacity);
        const root_fn = self.sourceOf(self.bodies.items[0].fn_id);
        const depth = self.bodies.items.len - 1;
        var result: ResultSeed = .{ .explorer = self, .depth = depth, .callee = callee, .call = call_expr };
        if (try self.session.resultCrosses(result.oracle(), .every, root_fn, self.frames.items, call_expr)) return true;
        const args = program.exprSpan(call.args);
        for (0..args.len) |index| {
            var operand: OperandSeed = .{ .explorer = self, .depth = depth, .expr = GuardedList.at(args, index) };
            const slot: InlineCrossing.Slot = .{ .kind = .arg, .index = @intCast(index) };
            if (try self.session.argumentCrosses(operand.oracle(), .every, root_fn, self.frames.items, call_expr, callee, slot)) return true;
        }
        const captures = program.captureOperandSpan(call.captures);
        for (0..captures.len) |index| {
            const capture = GuardedList.at(captures, index);
            var operand: OperandSeed = .{ .explorer = self, .depth = depth, .expr = capture.value };
            const slot: InlineCrossing.Slot = .{ .kind = .capture, .index = InlineCrossing.captureSlot(program, callee, capture.id) };
            if (try self.session.argumentCrosses(operand.oracle(), .every, root_fn, self.frames.items, call_expr, callee, slot)) return true;
        }
        return false;
    }

    fn sizeOf(self: *Explorer, fn_id: Lifted.FnId, body: Lifted.ExprId) Allocator.Error!u32 {
        const gop = try self.sizes.getOrPut(self.allocator, fn_id);
        if (!gop.found_existing) gop.value_ptr.* = try SolvedInline.exprSizeWithin(self.allocator, &self.solved.lifted, body, callee_expr_limit + 1);
        return gop.value_ptr.*;
    }

    /// A part of an expression in the body `depth` calls into the procedure.
    const Part = struct { depth: usize, expr: Lifted.ExprId, path: InlineCrossing.PathId };

    /// Whether the program builds `part` as a constructor serving `kinds` on
    /// every path: the body holding it does, or it is a parameter or capture
    /// of that body and the call the body is inlined at passes one that is.
    fn builds(self: *Explorer, part: Part, kinds: InlineCrossing.Consumers) Allocator.Error!bool {
        const arena = self.query_arena.allocator();
        var pending: std.ArrayList(Part) = .empty;
        var seen: std.AutoHashMapUnmanaged(Part, void) = .empty;
        try pending.append(arena, part);
        while (pending.pop()) |item| {
            if ((try seen.getOrPut(arena, item)).found_existing) continue;
            const body = self.bodies.items[item.depth];
            const built = try self.session.builtExprAt(self.sourceOf(body.fn_id), item.expr, item.path);
            if (built.kinds.intersectWith(kinds).count() != 0) return true;
            // A lowered procedure's callers are not known here.
            const call = body.call.get() orelse continue;
            for (built.passes) |pass| try pending.append(arena, .{
                .depth = item.depth - 1,
                .expr = self.operandAt(call, self.sourceOf(body.fn_id), pass.slot),
                .path = pass.path,
            });
        }
        return false;
    }

    /// The operand `call_expr` passes at `slot` of `callee`.
    fn operandAt(self: *const Explorer, call_expr: Lifted.ExprId, callee: Lifted.FnId, slot: InlineCrossing.Slot) Lifted.ExprId {
        const program = &self.solved.lifted;
        const call = program.getExpr(call_expr).data.call_proc;
        switch (slot.kind) {
            .arg => return GuardedList.at(program.exprSpan(call.args), slot.index),
            .capture => {
                const captures = program.captureOperandSpan(call.captures);
                for (0..captures.len) |index| {
                    const capture = GuardedList.at(captures, index);
                    if (InlineCrossing.captureSlot(program, callee, capture.id) == slot.index) return capture.value;
                }
                Common.invariant("a direct call supplied no operand for a capture its callee reads");
            },
        }
    }

    /// What the program knows of an operand of the innermost body's call.
    const OperandSeed = struct {
        explorer: *Explorer,
        depth: usize,
        expr: Lifted.ExprId,

        fn oracle(self: *OperandSeed) InlineCrossing.Oracle {
            return .{ .ctx = self, .known = known };
        }

        fn known(ctx: *anyopaque, path: []const InlineCrossing.Step, kinds: InlineCrossing.Consumers) Allocator.Error!bool {
            const self: *OperandSeed = @ptrCast(@alignCast(ctx));
            return self.explorer.builds(.{ .depth = self.depth, .expr = self.expr, .path = try self.explorer.session.pathOf(path) }, kinds);
        }
    };

    /// What the program knows of the result of the innermost body's call.
    const ResultSeed = struct {
        explorer: *Explorer,
        depth: usize,
        callee: Lifted.FnId,
        call: Lifted.ExprId,

        fn oracle(self: *ResultSeed) InlineCrossing.Oracle {
            return .{ .ctx = self, .known = known };
        }

        fn known(ctx: *anyopaque, path: []const InlineCrossing.Step, kinds: InlineCrossing.Consumers) Allocator.Error!bool {
            const self: *ResultSeed = @ptrCast(@alignCast(ctx));
            const explorer = self.explorer;
            const built = try explorer.session.builtAt(self.callee, try explorer.session.pathOf(path));
            if (built.kinds.intersectWith(kinds).count() != 0) return true;
            for (built.passes) |pass| {
                const operand = explorer.operandAt(self.call, self.callee, pass.slot);
                if (try explorer.builds(.{ .depth = self.depth, .expr = operand, .path = pass.path }, kinds)) return true;
            }
            return false;
        }
    };
};
