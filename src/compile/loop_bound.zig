//! A `while` loop is bounded when every path back to its condition strictly
//! changes a measure that cannot change forever. The measure is a `Fuel`
//! variable the condition requires to be nonempty, a list variable that only
//! grows, or an integer variable that only rises or only falls through checked
//! arithmetic: a list has a maximum length and an integer has a largest and a
//! smallest value, and passing either crashes.
//! A path also counts as leaving the loop when it sets a variable the
//! condition tests against a literal to a literal that fails the test,
//! provided the loop never sets that variable any other way: the condition is
//! then false the next time it is evaluated. Code that runs only when such a
//! variable already fails the condition has left the loop too.
//! Several such variables can bound one loop between them: when no write in
//! the loop can move any of them back, a path only has to change one of them.
//! A nested `while True` loop counts as a step of the loop around it when
//! every path to one of its `break`s changes the outer measure first: nothing
//! after the nested loop runs any other way. A nested loop with a condition
//! counts when the literals its variables were just declared with make the
//! condition hold on entry and every pass through its body changes the outer
//! measure.
//! An integer variable that only ever moves one way by a wrapping step of
//! exactly one takes every value of its type in turn, so it bounds the loop
//! when each step is directly followed by a test that leaves the loop once
//! the variable equals a value the loop cannot change.
//! No counter or check is added by the compiler. Only the checked builtin
//! operations on the exact binder establish progress, never a name or a value
//! of the same type.

const std = @import("std");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");
const Allocator = std.mem.Allocator;
const Artifact = check.CheckedArtifact.CheckedModuleArtifact;
const CIR = can.CIR;
const Expr = CIR.Expr.Idx;
const Binder = CIR.Pattern.Idx;
const Def = CIR.Def.Idx;
const Groups = collections.CsrGroups(u32);

pub const Operations = struct {
    builtin: check.CheckedArtifact.ModuleId,
    not: Def,
    is_empty: Def,
    decrement: Def,
    consume: Def,
    consume_at_least_one: Def,
    append: Def,
    append_range_within: Def,
    append_nonempty_range_within: Def,
    /// Checked addition and subtraction of each builtin integer type.
    plus: [int_count]Def,
    minus: [int_count]Def,
    plus_wrap: [int_count]Def,
    minus_wrap: [int_count]Def,
    is_eq: [int_count]Def,
    bool_is_eq: Def,
    /// Whether the integer type at the same index has no negative values.
    pub const int_unsigned = [int_count]bool{ true, false, true, false, true, false, true, false, true, false };
    pub const int_count = 10;
};

pub const Verdict = enum { bounded, unguarded, fuel_write, fuel_progress, list_write, list_progress, int_write, int_progress };

/// Which builtin operations change the measured binder. The binder's type
/// admits only one family, but a fuel operation must never count as list
/// growth, so the family is chosen by the measure rather than by the call.
/// An integer measure also fixes a direction: a variable that rises on one
/// path and falls on another can move forever.
/// `exits` measures nothing: the loop is bounded only if every path leaves it.
/// A wrapping measure moves by exactly one and needs an exit test after
/// every step.
const Measure = enum { exits, fuel, list, int_up, int_down, wrap_up, wrap_down };

/// A `Bool` or a whole number, written out.
const Literal = union(enum) {
    bool: bool,
    int: struct { negative: bool, digits: []const u8 },

    fn eql(a: Literal, b: Literal) bool {
        return switch (a) {
            .bool => |value| b == .bool and b.bool == value,
            .int => |value| b == .int and std.mem.eql(u8, value.digits, b.int.digits) and (value.negative == b.int.negative or value.digits.len == 0),
        };
    }
};

/// A comparison of a variable with a literal, true when the two being equal
/// is `equal`.
const Test = struct {
    binder: Binder,
    literal: Literal,
    equal: bool,

    fn passedBy(self: Test, value: Literal) bool {
        return self.literal.eql(value) == self.equal;
    }

    /// Whether this test passes wherever `known` does, if that is certain.
    fn passesWhere(self: Test, known: Test) ?bool {
        if (known.equal) return self.passedBy(known.literal);
        return if (self.literal.eql(known.literal)) !self.equal else null;
    }

    fn negated(self: Test) Test {
        // A `Bool` that is not one value is the other.
        if (self.literal == .bool) return .{ .binder = self.binder, .literal = .{ .bool = !self.literal.bool }, .equal = self.equal };
        return .{ .binder = self.binder, .literal = self.literal, .equal = !self.equal };
    }
};

const Outcome = enum { bounded, unsafe_write, no_progress };

// Ordered by the guarantee common to all paths returning a value. An exit
// (break, return, crash) imposes no obligation on a continuing path. For
// fuel, `strict` is smaller and `weak` is not larger; for a list, `strict`
// is longer and `weak` is not shorter; for an integer, `strict` is further in
// the measure's direction and `weak` is not behind.
const Level = enum(u8) { unknown, original, weak, strict, exits };

const Value = struct {
    level: Level = .unknown,
    /// The value is a `Try` whose `Ok` payload has `level`.
    in_ok: bool = false,

    const exits: Value = .{ .level = .exits };

    fn join(a: Value, b: Value) Value {
        if (a.level == .exits) return b;
        if (b.level == .exits) return a;
        if (a.in_ok != b.in_ok) return .{};
        return .{ .level = @fromBackingInt(@min(@backingInt(a.level), @backingInt(b.level))), .in_ok = a.in_ok };
    }
};

const Summary = struct {
    value: Value = .{},
    writes: bool = false,
    // Every path either exits or performs a strict update.
    progress: bool = false,
    // Some path reaches a `continue` of the analyzed loop before performing
    // a strict update. A `continue` returns to the condition, so unlike an
    // exit it needs the update to have happened already.
    early_continue: bool = false,
    // Some path reaches a `break` of the innermost loop around this node
    // before performing a strict update. Whatever follows that loop then
    // runs without the update.
    early_break: bool = false,

    fn alternative(self: *Summary, other: Summary) void {
        self.progress = self.progress and other.progress;
        self.early_continue = self.early_continue or other.early_continue;
        self.early_break = self.early_break or other.early_break;
        self.value = self.value.join(other.value);
    }
};

/// Module-local scratch. The parent index lets us check *all* writes, even
/// those in a nested loop, a condition, or a subexpression of another write.
pub const Analysis = struct {
    arena: Allocator,
    artifact: *const Artifact,
    ops: Operations,
    children: Groups,
    summaries: []Summary,
    // The loop's condition and body and all their descendants, each after
    // the node whose children include it.
    order: std.ArrayList(u32) = .empty,
    guards: std.ArrayList(Expr) = .empty,
    binders: std.ArrayList(Binder) = .empty,
    candidates: std.ArrayList(Binder) = .empty,
    // The condition's tests of variables that the loop only ever sets to a
    // failing literal.
    flags: std.ArrayList(Test) = .empty,
    // Whether every path through a node leaves the loop, by exiting or by
    // failing one of `flags`. Indexed like `summaries`.
    leaves: []bool,
    // An operation of the measure was applied to the binder.
    recognized: bool = false,
    // The reassignments that strictly changed the measure of the last pass.
    strict: std.ArrayList(u32) = .empty,
    // Reassignments that strictly change some measure no write in the loop
    // can move back.
    steps: std.ArrayList(u32) = .empty,

    pub fn init(arena: Allocator, artifact: *const Artifact, ops: Operations) Allocator.Error!Analysis {
        const index = artifact.bodies().index();
        return .{
            .arena = arena,
            .artifact = artifact,
            .ops = ops,
            .children = try Groups.fromKeyColumn(arena, index.parent_of.len, index.parent_of, 0),
            .summaries = try arena.alloc(Summary, index.parent_of.len),
            .leaves = try arena.alloc(bool, index.parent_of.len),
        };
    }

    const Call = struct { def: Def, first: Expr, second: ?Expr };

    fn builtinCall(self: *const Analysis, expr: Expr) ?Call {
        const store = &self.artifact.moduleEnvConst().store;
        var second: ?Expr = null;
        const first = switch (store.getExpr(expr)) {
            .e_call => |call| {
                const args = store.sliceExpr(call.args);
                if (args.len == 0) return null;
                const refs = &self.artifact.resolved_value_refs;
                const ref = refs.ref(refs.lookupIdByExpr(call.func) orelse return null);
                if (ref != .imported_proc) return null;
                const imported = ref.imported_proc.binding.imported;
                if (!imported.artifact.eql(self.ops.builtin)) return null;
                return .{ .def = imported.def, .first = args[0], .second = if (args.len > 1) args[1] else null };
            },
            .e_dispatch_call => |call| blk: {
                const args = store.sliceExpr(call.args);
                second = if (args.len > 0) args[0] else null;
                break :blk call.receiver;
            },
            .e_type_dispatch_call => |call| blk: {
                const args = store.sliceExpr(call.args);
                if (args.len == 0) return null;
                second = if (args.len > 1) args[1] else null;
                break :blk args[0];
            },
            .e_binop => |binop| blk: {
                second = binop.rhs;
                break :blk binop.lhs;
            },
            .e_method_eq => |compared| blk: {
                second = compared.rhs;
                break :blk compared.lhs;
            },
            else => return null,
        };
        const plans = &self.artifact.static_dispatch_plans;
        const id = plans.lookupByExpr(expr) orelse return null;
        const target = switch (plans.plans.items()[@backingInt(id)].resolution) {
            .direct_closed, .direct_parametric => |call| plans.evidenceNode(call.evidence).target,
            else => return null,
        };
        if (target.alias != null or target.kind != .procedure or !target.kind.procedure.proc.artifact.eql(self.ops.builtin)) return null;
        return .{ .def = target.def_idx, .first = first, .second = second };
    }

    /// A fuel guard takes precedence in the report: a loop that names one
    /// is meant to be bounded by it.
    pub fn verify(self: *Analysis, loop: CIR.Statement.Idx) Allocator.Error!Verdict {
        const store = &self.artifact.moduleEnvConst().store;
        const bodies = self.artifact.bodies();
        // `while True` is classified as one of the unconditional forms.
        const parts = switch (bodies.statementData(loop)) {
            .while_, .infinite_loop, .breakable_loop => |parts| parts,
            else => unreachable, // Only loops with a condition are verified.
        };
        self.order.clearRetainingCapacity();
        try self.order.appendSlice(self.arena, &.{ @backingInt(parts.cond), @backingInt(parts.body) });
        var i: usize = 0;
        while (i < self.order.items.len) : (i += 1) {
            try self.order.appendSlice(self.arena, self.children.group(self.order.items[i]));
        }

        // Only conjunctions require both operands to be true on entry.
        self.guards.clearRetainingCapacity();
        try self.guards.append(self.arena, parts.cond);
        var verdict: Verdict = .unguarded;
        self.flags.clearRetainingCapacity();
        self.steps.clearRetainingCapacity();
        var steps: std.ArrayList(u32) = .empty;
        while (self.guards.pop()) |guard| {
            if (self.literalTest(guard)) |flag| {
                try self.flags.append(self.arena, flag);
                continue;
            }
            if (store.exprKind(guard) == .e_if) {
                const if_ = store.exprView(guard).e_if.decode();
                if (if_.origin == .short_circuit_and) {
                    const branch = store.getIfBranch(store.sliceIfBranches(if_.branches)[0]);
                    try self.guards.appendSlice(self.arena, &.{ branch.cond, branch.body });
                }
                continue;
            }
            const negation = self.builtinCall(guard) orelse continue;
            if (negation.def != self.ops.not) continue;
            const empty = self.builtinCall(negation.first) orelse continue;
            if (empty.def != self.ops.is_empty) continue;
            const binder = self.variable(empty.first) orelse continue;
            verdict = switch (try self.verifyBinder(parts, binder, .fuel)) {
                .bounded => return .bounded,
                .unsafe_write => .fuel_write,
                .no_progress => .fuel_progress,
            };
            if (verdict == .fuel_progress) try steps.appendSlice(self.arena, self.strict.items);
        }

        try self.keepExitFlags();
        if (try self.verifyBinder(parts, null, .exits) == .bounded) return .bounded;
        for (self.order.items) |raw| self.leaves[raw] = self.summaries[raw].progress and !self.summaries[raw].early_continue;

        // A growing list or a rising or falling integer needs no guard: any
        // variable declared outside the loop and written inside it is a
        // candidate.
        self.candidates.clearRetainingCapacity();
        for (self.order.items) |raw| {
            if (bodies.index().nodeKind(raw) != .statement) continue;
            const update = switch (bodies.statementData(@fromBackingInt(raw))) {
                .reassign => |update| update,
                else => continue,
            };
            if (store.patternKind(update.pattern) != .var_assign) continue;
            if (std.mem.findScalar(Binder, self.candidates.items, update.pattern) != null or self.declaredInLoop(update.pattern)) continue;
            try self.candidates.append(self.arena, update.pattern);
        }
        var failure: ?Verdict = null;
        for (self.candidates.items) |binder| {
            for ([_]Measure{ .list, .int_up, .int_down, .wrap_up, .wrap_down }) |measure| {
                const outcome = try self.verifyBinder(parts, binder, measure);
                if (outcome == .bounded) return .bounded;
                if (outcome == .no_progress) try steps.appendSlice(self.arena, self.strict.items);
                if (self.recognized and failure == null) failure = switch (outcome) {
                    .bounded => unreachable, // Returned above.
                    .unsafe_write => if (measure == .list) .list_write else .int_write,
                    .no_progress => if (measure == .list) .list_progress else .int_progress,
                };
            }
        }
        // Measures that never move back can share the work: each is used up
        // after finitely many strict changes, so a loop whose every path
        // strictly changes one of them is bounded by all of them together.
        self.steps = steps;
        if (steps.items.len != 0 and try self.verifyBinder(parts, null, .exits) == .bounded) return .bounded;
        if (verdict != .unguarded) return verdict;
        return failure orelse .unguarded;
    }

    /// The `var` an expression reads, if it is exactly that.
    fn variable(self: *const Analysis, expr: Expr) ?Binder {
        const store = &self.artifact.moduleEnvConst().store;
        if (store.exprKind(expr) != .e_lookup_local) return null;
        const binder = store.exprView(expr).e_lookup_local.get(.pattern_idx);
        return if (store.patternKind(binder) == .var_assign) binder else null;
    }

    /// Drops every flag the loop sets to anything but a literal that fails
    /// its test. A flag that can be set back would let the loop go on.
    fn keepExitFlags(self: *Analysis) Allocator.Error!void {
        const bodies = self.artifact.bodies();
        for (self.order.items) |raw| {
            if (self.flags.items.len == 0) return;
            if (bodies.index().nodeKind(raw) != .statement) continue;
            const update = switch (bodies.statementData(@fromBackingInt(raw))) {
                .reassign => |update| update,
                else => continue,
            };
            self.binders.clearRetainingCapacity();
            try bodies.appendReassignedBinders(self.arena, update.pattern, &self.binders);
            const value = self.literalOf(update.expr);
            var i = self.flags.items.len;
            while (i != 0) {
                i -= 1;
                const flag = self.flags.items[i];
                if (std.mem.findScalar(Binder, self.binders.items, flag.binder) == null) continue;
                if (update.pattern != flag.binder or value == null or flag.passedBy(value.?)) _ = self.flags.swapRemove(i);
            }
        }
    }

    /// A `Bool` tag or a whole number, written out.
    fn literalOf(self: *const Analysis, expr: Expr) ?Literal {
        const bodies = self.artifact.bodies();
        const env = self.artifact.moduleEnvConst();
        if (env.numeralLiteralForNode(@fromBackingInt(@backingInt(expr)))) |numeral| {
            if (numeral.isFractional()) return null;
            const digits = env.numeralDigitsBefore(numeral);
            const start = std.mem.findNone(u8, digits, &.{0}) orelse digits.len;
            return .{ .int = .{ .negative = numeral.isNegative(), .digits = digits[start..] } };
        }
        var data = bodies.exprData(expr);
        if (data == .nominal) data = bodies.exprData(data.nominal.backing_expr);
        const name = switch (data) {
            .tag => |tag| if (tag.args.len == 0) tag.name else return null,
            .zero_argument_tag => |tag| tag.name,
            else => return null,
        };
        if (name.eql(env.idents.true_tag)) return .{ .bool = true };
        if (name.eql(env.idents.false_tag)) return .{ .bool = false };
        return null;
    }

    const FlagPasses = struct { body: ?bool = null, otherwise: ?bool = null };

    const Equality = struct { lhs: Expr, rhs: Expr, equal: bool };

    /// `==` or `!=` between two `Bool`s or two integers of a builtin type.
    fn equality(self: *const Analysis, expr: Expr) ?Equality {
        const store = &self.artifact.moduleEnvConst().store;
        const compared = switch (store.getExpr(expr)) {
            .e_method_eq => |compared| compared,
            else => return null,
        };
        const call = self.builtinCall(expr) orelse return null;
        if (call.def != self.ops.bool_is_eq and std.mem.findScalar(Def, &self.ops.is_eq, call.def) == null) return null;
        return .{ .lhs = compared.lhs, .rhs = compared.rhs, .equal = !compared.negated };
    }

    /// A `Bool` variable, its negation, or a variable compared with a
    /// literal on its right.
    fn literalTest(self: *const Analysis, expr: Expr) ?Test {
        if (self.variable(expr)) |binder| return .{ .binder = binder, .literal = .{ .bool = true }, .equal = true };
        if (self.equality(expr)) |compared| {
            const binder = self.variable(compared.lhs) orelse return null;
            const value = self.literalOf(compared.rhs) orelse return null;
            const tested: Test = .{ .binder = binder, .literal = value, .equal = true };
            return if (compared.equal) tested else tested.negated();
        }
        const negation = self.builtinCall(expr) orelse return null;
        if (negation.def != self.ops.not) return null;
        const binder = self.variable(negation.first) orelse return null;
        return .{ .binder = binder, .literal = .{ .bool = false }, .equal = true };
    }

    fn exitsByFlag(self: *const Analysis, pattern: Binder) bool {
        for (self.flags.items) |flag| {
            if (flag.binder == pattern) return true;
        }
        return false;
    }

    /// For a condition that is exactly a test of an exit flag, whether the
    /// flag still passes the loop condition where the condition holds and
    /// where it does not.
    fn flagTest(self: *const Analysis, cond: Expr) FlagPasses {
        const known = self.literalTest(cond) orelse return .{};
        for (self.flags.items) |flag| {
            if (flag.binder == known.binder) return .{ .body = flag.passesWhere(known), .otherwise = flag.passesWhere(known.negated()) };
        }
        return .{};
    }

    /// Whether the condition of a nested loop holds the first time it is
    /// evaluated: every conjunct tests a variable that one of the `var`
    /// statements directly before the loop declares with a passing literal.
    fn entered(self: *Analysis, loop: u32, cond: Expr) Allocator.Error!bool {
        const store = &self.artifact.moduleEnvConst().store;
        const bodies = self.artifact.bodies();
        const index = bodies.index();
        const parent = index.parent_of[loop];
        if (index.nodeKind(parent) != .expr) return false;
        const statements = switch (bodies.exprData(@fromBackingInt(parent))) {
            .block => |block| block.statements,
            else => return false,
        };
        var at: usize = 0;
        while (@backingInt(statements[at]) != loop) at += 1;
        const start = self.guards.items.len;
        defer self.guards.shrinkRetainingCapacity(start);
        try self.guards.append(self.arena, cond);
        while (self.guards.items.len > start) {
            const guard = self.guards.pop().?;
            if (store.exprKind(guard) == .e_if) {
                const if_ = store.exprView(guard).e_if.decode();
                if (if_.origin != .short_circuit_and) return false;
                const branch = store.getIfBranch(store.sliceIfBranches(if_.branches)[0]);
                try self.guards.appendSlice(self.arena, &.{ branch.cond, branch.body });
                continue;
            }
            const tested = self.literalTest(guard) orelse return false;
            var before = at;
            const passes = while (before != 0) {
                before -= 1;
                const declaration = switch (bodies.statementData(statements[before])) {
                    .var_ => |declaration| declaration,
                    else => break false,
                };
                const value = self.literalOf(declaration.expr) orelse break false;
                if (declaration.pattern == tested.binder) break tested.passedBy(value);
            } else false;
            if (!passes) return false;
        }
        return true;
    }

    /// Whether a wrapping step of `binder` is directly followed by an `if`
    /// that leaves the loop once the variable equals a value the loop cannot
    /// change. A step inside a nested loop has no such test: leaving that
    /// loop does not leave this one.
    fn testedAfter(self: *const Analysis, step: u32, binder: Binder, body: Expr) bool {
        const bodies = self.artifact.bodies();
        const index = bodies.index();
        var node = step;
        while (node != @backingInt(body)) {
            node = index.parent_of[node];
            switch (index.nodeKind(node)) {
                .statement => switch (bodies.statementData(@fromBackingInt(node))) {
                    .while_, .infinite_loop, .breakable_loop, .for_ => return false,
                    else => {},
                },
                .expr => switch (bodies.exprData(@fromBackingInt(node))) {
                    .lambda, .closure, .hosted_lambda, .for_ => return false,
                    else => {},
                },
                else => {},
            }
        }
        const parent = index.parent_of[step];
        if (index.nodeKind(parent) != .expr) return false;
        const block = switch (bodies.exprData(@fromBackingInt(parent))) {
            .block => |block| block,
            else => return false,
        };
        var at: usize = 0;
        while (@backingInt(block.statements[at]) != step) at += 1;
        const next = if (at + 1 == block.statements.len) block.final_expr else switch (bodies.statementData(block.statements[at + 1])) {
            .expr => |expr| expr,
            else => return false,
        };
        const if_ = switch (bodies.exprData(next)) {
            .if_ => |if_| if_,
            else => return false,
        };
        if (if_.branches.len != 1) return false;
        const branch = bodies.ifBranch(if_.branches[0]);
        return self.leaves[@backingInt(branch.body)] and self.equalsFixed(branch.cond, binder);
    }

    /// Whether a condition holds whenever the variable equals some value the
    /// loop cannot change: one of its `or` operands is that comparison.
    fn equalsFixed(self: *const Analysis, cond: Expr, binder: Binder) bool {
        const store = &self.artifact.moduleEnvConst().store;
        if (store.exprKind(cond) == .e_if) {
            const if_ = store.exprView(cond).e_if.decode();
            if (if_.origin != .short_circuit_or) return false;
            const branch = store.getIfBranch(store.sliceIfBranches(if_.branches)[0]);
            return self.equalsFixed(branch.cond, binder) or self.equalsFixed(if_.final_else, binder);
        }
        const compared = self.equality(cond) orelse return false;
        if (!compared.equal or self.variable(compared.lhs) != binder) return false;
        if (self.literalOf(compared.rhs) != null) return true;
        // A name bound outside the loop keeps its value; one bound inside
        // may differ on every pass.
        if (store.exprKind(compared.rhs) != .e_lookup_local) return false;
        const fixed = store.exprView(compared.rhs).e_lookup_local.get(.pattern_idx);
        return store.patternKind(fixed) == .assign and std.mem.findScalar(u32, self.order.items, @backingInt(fixed)) == null;
    }

    /// Whether a `var` statement within the loop declares the binder. A
    /// reassignment shares its pattern node with the declaration, so the
    /// pattern's parent does not locate the declaration.
    fn declaredInLoop(self: *const Analysis, binder: Binder) bool {
        const bodies = self.artifact.bodies();
        for (self.order.items) |raw| {
            if (bodies.index().nodeKind(raw) != .statement) continue;
            switch (bodies.statementData(@fromBackingInt(raw))) {
                .var_ => |declaration| if (declaration.pattern == binder) return true,
                .var_uninitialized => |declaration| if (declaration.pattern == binder) return true,
                else => {},
            }
        }
        return false;
    }

    fn verifyBinder(self: *Analysis, parts: check.CheckedBodies.ConditionLoop, binder: ?Binder, measure: Measure) Allocator.Error!Outcome {
        const bodies = self.artifact.bodies();
        const index = bodies.index();
        self.recognized = false;
        self.strict.clearRetainingCapacity();
        var unsafe = false;
        var remaining = self.order.items.len;
        while (remaining != 0) {
            remaining -= 1;
            const raw = self.order.items[remaining];
            var result: Summary = .{};
            for (self.children.group(raw)) |child| {
                result.writes = result.writes or self.summaries[child].writes;
                result.progress = result.progress or self.summaries[child].progress;
                result.early_continue = result.early_continue or self.summaries[child].early_continue;
                result.early_break = result.early_break or self.summaries[child].early_break;
            }
            switch (index.nodeKind(raw)) {
                .statement => switch (bodies.statementData(@fromBackingInt(raw))) {
                    .reassign => |update| {
                        // The condition is false the next time it is evaluated.
                        if (self.exitsByFlag(update.pattern)) result.progress = true;
                        if (std.mem.findScalar(u32, self.steps.items, raw) != null) result.progress = true;
                        self.binders.clearRetainingCapacity();
                        try bodies.appendReassignedBinders(self.arena, update.pattern, &self.binders);
                        if (binder != null and std.mem.findScalar(Binder, self.binders.items, binder.?) != null) {
                            const value = self.summary(update.expr).value;
                            // A nested write can change the current version after
                            // the receiver has already been read.
                            if (update.pattern != binder.? or result.writes or value.in_ok) {
                                unsafe = true;
                            } else switch (value.level) {
                                .unknown => unsafe = true,
                                .original, .weak => {},
                                .strict, .exits => if ((measure == .wrap_up or measure == .wrap_down) and !self.testedAfter(raw, binder.?, parts.body)) {
                                    unsafe = true;
                                } else {
                                    result.progress = true;
                                    try self.strict.append(self.arena, raw);
                                },
                            }
                            result.writes = true;
                        }
                    },
                    .expr => |expr| if (self.summary(expr).value.level == .exits) {
                        result.value = .exits;
                    },
                    .return_, .crash, .runtime_error => {
                        result.value = .exits;
                        result.progress = true;
                    },
                    .break_ => {
                        result.value = .exits;
                        result.progress = true;
                        result.early_break = true;
                    },
                    .continue_ => {
                        result.value = .exits;
                        result.progress = true;
                        result.early_continue = true;
                    },
                    // A nested loop's break or continue belongs to it, not
                    // to this loop. One with no condition never ends without
                    // a break, so nothing runs after it.
                    .infinite_loop => {
                        result.value = .exits;
                        result.progress = true;
                        result.early_continue = false;
                        result.early_break = false;
                    },
                    // What follows it runs only after one of its breaks.
                    .breakable_loop => |nested| {
                        result.progress = !self.summary(nested.body).early_break;
                        result.early_continue = false;
                        result.early_break = false;
                    },
                    // Every pass through the body of a loop that runs at
                    // least once has to change the measure, since the
                    // condition can end the loop after any of them.
                    .while_ => |nested| {
                        const pass = self.summary(nested.body);
                        result.progress = pass.progress and !pass.early_break and !pass.early_continue and try self.entered(raw, nested.cond);
                        result.early_continue = false;
                        result.early_break = false;
                    },
                    // A `for` loop can run zero times. Expects may be
                    // omitted.
                    .for_, .expect, .promoted_proc => {
                        result.progress = false;
                        result.early_continue = false;
                        result.early_break = false;
                    },
                    else => {},
                },
                .expr => {
                    const expr: Expr = @fromBackingInt(raw);
                    switch (bodies.exprData(expr)) {
                        .lookup_local => |pattern| if (binder != null and pattern == binder.?) {
                            result.value = .{ .level = .original };
                        },
                        .return_, .crash, .ellipsis, .runtime_error => {
                            result.value = .exits;
                            result.progress = true;
                        },
                        .break_ => {
                            result.value = .exits;
                            result.progress = true;
                            result.early_break = true;
                        },
                        .continue_ => {
                            result.value = .exits;
                            result.progress = true;
                            result.early_continue = true;
                        },
                        .run_low_level => |run| if (run.op == .crash) {
                            result.value = .exits;
                            result.progress = true;
                        },
                        .block => |block| {
                            result.value = self.summary(block.final_expr).value;
                            // Statements run in order, so a `continue` or
                            // `break` is early only if no statement before
                            // it made progress on every path.
                            var made_progress = false;
                            result.early_continue = false;
                            result.early_break = false;
                            for (block.statements) |statement| {
                                const step = self.summaries[@backingInt(statement)];
                                if (step.value.level == .exits) result.value = .exits;
                                if (!made_progress) {
                                    result.early_continue = result.early_continue or step.early_continue;
                                    result.early_break = result.early_break or step.early_break;
                                }
                                made_progress = made_progress or step.progress;
                            }
                            if (!made_progress) {
                                const last = self.summary(block.final_expr);
                                result.early_continue = result.early_continue or last.early_continue;
                                result.early_break = result.early_break or last.early_break;
                            }
                        },
                        .if_ => |if_| {
                            var paths = self.summary(if_.final_else);
                            // The side of a test of an exit flag that runs
                            // when the flag already fails the loop condition
                            // leaves the loop: nothing sets the flag back.
                            const passes: FlagPasses = if (if_.branches.len == 1) self.flagTest(bodies.ifBranch(if_.branches[0]).cond) else .{};
                            if (passes.otherwise == false) paths.progress = true;
                            var n = if_.branches.len;
                            while (n != 0) {
                                n -= 1;
                                const branch = bodies.ifBranch(if_.branches[n]);
                                var path = self.summary(branch.body);
                                if (passes.body == false) path.progress = true;
                                paths.alternative(path);
                                paths.progress = paths.progress or self.summary(branch.cond).progress;
                            }
                            result.value = paths.value;
                            result.progress = paths.progress;
                        },
                        .match_ => |match| {
                            const scrutinee = self.summary(match.cond).value;
                            var paths: Summary = .{ .value = .exits, .progress = true };
                            for (match.branches) |id| {
                                const branch = bodies.matchBranch(id);
                                var path = self.summary(branch.value);
                                if (scrutinee.in_ok and path.value.level != .exits and self.unwrapsOk(branch)) {
                                    path.value = .{ .level = scrutinee.level };
                                }
                                paths.alternative(path);
                            }
                            result.value = paths.value;
                            result.progress = paths.progress or self.summary(match.cond).progress;
                        },
                        .call, .dispatch_call, .type_dispatch_call => if (self.builtinCall(expr)) |call| {
                            const source = self.summary(call.first).value;
                            if (source.level != .unknown and !source.in_ok) {
                                result.value = self.apply(measure, call, source.level);
                                if (result.value.level != .unknown) self.recognized = true;
                            }
                        },
                        .lambda, .closure, .hosted_lambda, .for_, .expect => {
                            result.progress = false;
                            result.early_continue = false;
                            result.early_break = false;
                        },
                        else => {},
                    }
                },
                .pattern => {},
                .unreached => unreachable, // Only indexed children enter the walk.
            }
            self.summaries[raw] = result;
        }
        if (unsafe or self.summary(parts.cond).writes) return .unsafe_write;
        const body = self.summary(parts.body);
        return if (body.progress and !body.early_continue and !self.summary(parts.cond).early_continue) .bounded else .no_progress;
    }

    /// The value of a builtin call whose first argument derives from the
    /// binder at `source`.
    fn apply(self: *const Analysis, measure: Measure, call: Call, source: Level) Value {
        switch (measure) {
            .exits => {},
            .fuel => {
                if (call.def == self.ops.decrement or call.def == self.ops.consume_at_least_one) return .{ .level = .strict };
                if (call.def == self.ops.consume) return .{ .level = if (source == .strict) .strict else .weak };
            },
            .list => {
                if (call.def == self.ops.append) return .{ .level = .strict };
                if (call.def == self.ops.append_nonempty_range_within) return .{ .level = .strict, .in_ok = true };
                // A zero count returns the list unchanged.
                if (call.def == self.ops.append_range_within) return .{ .level = if (source == .strict) .strict else .weak, .in_ok = true };
            },
            .int_up, .int_down => {
                const steps = if (measure == .int_up) &self.ops.plus else &self.ops.minus;
                const int = std.mem.findScalar(Def, steps, call.def) orelse return .{};
                const amount = call.second orelse return .{};
                if (self.isPositiveLiteral(amount)) return .{ .level = .strict };
                // An unsigned amount cannot move the value backwards, and may be zero.
                if (Operations.int_unsigned[int]) return .{ .level = if (source == .strict) .strict else .weak };
            },
            .wrap_up, .wrap_down => {
                const steps = if (measure == .wrap_up) &self.ops.plus_wrap else &self.ops.minus_wrap;
                if (std.mem.findScalar(Def, steps, call.def) == null) return .{};
                const amount = self.literalOf(call.second orelse return .{}) orelse return .{};
                if (amount.eql(.{ .int = .{ .negative = false, .digits = &.{1} } })) return .{ .level = .strict };
            },
        }
        return .{};
    }

    /// An integer literal greater than zero.
    fn isPositiveLiteral(self: *const Analysis, expr: Expr) bool {
        const env = self.artifact.moduleEnvConst();
        const literal = env.numeralLiteralForNode(@fromBackingInt(@backingInt(expr))) orelse return false;
        if (literal.isNegative() or literal.isFractional()) return false;
        return std.mem.findNone(u8, env.numeralDigitsBefore(literal), &.{0}) != null;
    }

    /// A match branch `Ok(payload) => payload` with no guard.
    fn unwrapsOk(self: *const Analysis, branch: check.CheckedBodies.MatchBranch) bool {
        const bodies = self.artifact.bodies();
        const env = self.artifact.moduleEnvConst();
        if (branch.guard != null or branch.patterns.len != 1) return false;
        var pattern = bodies.matchBranchPattern(branch.patterns[0]).pattern;
        if (bodies.patternData(pattern) == .nominal) pattern = bodies.patternData(pattern).nominal.backing_pattern;
        const tag = switch (bodies.patternData(pattern)) {
            .applied_tag => |tag| tag,
            else => return false,
        };
        if (!tag.name.eql(env.idents.ok) or tag.args.len != 1 or env.store.patternKind(tag.args[0]) != .assign) return false;
        return switch (bodies.exprData(branch.value)) {
            .lookup_local => |used| used == tag.args[0],
            else => false,
        };
    }

    fn summary(self: *const Analysis, expr: Expr) Summary {
        return self.summaries[@backingInt(expr)];
    }
};
