//! Lowers arithmetic on a literal operand to multiplies, shifts and
//! comparisons, once, for every backend.
//!
//! This runs before ARC, after the procedure-local rewrites. It rewrites two
//! shapes, each only when the operand is a local whose one definition in its
//! procedure assigns a literal, directly or through `assign_ref .local`
//! copies:
//!
//! - A 128-bit integer division, remainder or modulo whose divisor is such a
//!   local. No target has a 128-bit divide instruction, so the general
//!   operation calls a division routine; dividing by a constant `d` is
//!   instead a multiply-high by a precomputed reciprocal and shifts
//!   (`division_by_constant.zig`). A signed operation divides magnitudes and
//!   restores the sign the operation specifies. The divisors 0 and, for a
//!   signed operation, -1 keep the general operation, which decides division
//!   by zero and the one quotient, `lowest // -1`, that does not fit.
//! - A Dec multiplication with such a local as one operand. A Dec is its
//!   value times 10^18, so multiplying by the literal `±m / 10^k` (its digits
//!   with trailing zeros removed) is `x * m / 10^k`, truncated toward zero:
//!   one 128-bit multiply and one division by a constant. That is exact
//!   while `|x| * m` fits in 128 bits and the quotient fits in a Dec, which
//!   one comparison of `|x|` against a bound computed here decides. A larger
//!   operand takes the general multiplication on a cold branch, which gives
//!   its result or its overflow crash.
//!
//! Every result, and every crash, equals the general operation's, so the
//! rewrite is the same whatever backend or optimization level consumes the
//! program.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const body_clone = @import("body_clone.zig");
const DivisionByConstant = @import("division_by_constant.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LowLevel = LIR.LowLevel;

/// Allocation failure raised while rewriting.
pub const ResourceError = Allocator.Error;

/// Rewrite every admitted procedure in the store.
pub fn run(store: *LirStore) ResourceError!void {
    var pass = Pass.init(store);
    defer pass.deinit();
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        // A rewrite needs a candidate operation and a 128-bit or Dec literal
        // defined in the same procedure.
        const shapes = store.getProcSpecImmediate(proc_id).shapes;
        const admitted = shapes.literal_operand_arithmetic and shapes.wide_literal;
        if (!admitted and builtin.mode != .debug) continue;
        const rewrote = try pass.rewriteProc(proc_id);
        if (rewrote and !admitted) base.invariant("{s}", .{"constant-operand pass rewrote a procedure whose shapes excluded it"});
    }
}

const Pass = struct {
    store: *LirStore,
    allocator: Allocator,
    /// How many times each local of the procedure is defined.
    definitions: collections.DenseMap(LocalId, u32),
    /// The value each literal-defined local holds: a 128-bit integer's value
    /// or a Dec's attos.
    literals: collections.DenseMap(LocalId, i128),
    /// The source of each `target = source` copy.
    copy_sources: collections.DenseMap(LocalId, LocalId),
    candidates: std.ArrayList(CFStmtId),
    /// Locals added to the procedure, in creation order.
    fresh: std.ArrayList(LocalId),
    /// Joins added to the procedure.
    fresh_joins: std.ArrayList(LIR.JoinPoint),
    /// A join-point id above every join the procedure lists or reaches.
    next_join: u32,

    fn init(store: *LirStore) Pass {
        return .{
            .store = store,
            .allocator = store.allocator,
            .definitions = collections.DenseMap(LocalId, u32).init(store.allocator),
            .literals = collections.DenseMap(LocalId, i128).init(store.allocator),
            .copy_sources = collections.DenseMap(LocalId, LocalId).init(store.allocator),
            .candidates = .empty,
            .fresh = .empty,
            .fresh_joins = .empty,
            .next_join = 0,
        };
    }

    fn deinit(self: *Pass) void {
        self.definitions.deinit();
        self.literals.deinit();
        self.copy_sources.deinit();
        self.candidates.deinit(self.allocator);
        self.fresh.deinit(self.allocator);
        self.fresh_joins.deinit(self.allocator);
    }

    fn noteDefinition(self: *Pass, local: LocalId) ResourceError!void {
        const entry = try self.definitions.getOrPut(local);
        entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
    }

    fn definedOnce(self: *const Pass, local: LocalId) bool {
        return (self.definitions.get(local) orelse 0) == 1;
    }

    /// The literal `local` holds at every read: its one definition assigns
    /// a literal, directly or through copies of the same layout, each the
    /// one definition of its target. A literal assigned by one of several
    /// definitions is not.
    fn literalOf(self: *const Pass, local: LocalId) ?i128 {
        const layout_idx = self.store.getLocal(local).layout_idx;
        var current = local;
        // A chain longer than the number of copies revisits a local, so it
        // is a cycle of copies, which holds no literal.
        var remaining = self.copy_sources.count();
        while (true) {
            if (!self.definedOnce(current)) return null;
            if (self.literals.get(current)) |value| return value;
            const source = self.copy_sources.get(current) orelse return null;
            if (remaining == 0 or self.store.getLocal(source).layout_idx != layout_idx) return null;
            remaining -= 1;
            current = source;
        }
    }

    fn rewriteProc(self: *Pass, proc_id: LIR.LirProcSpecId) ResourceError!bool {
        const body = body_clone.rewritableProcBody(self.store, proc_id) orelse return false;
        self.definitions.clearRetainingCapacity();
        self.literals.clearRetainingCapacity();
        self.copy_sources.clearRetainingCapacity();
        self.candidates.clearRetainingCapacity();
        self.fresh.clearRetainingCapacity();
        self.fresh_joins.clearRetainingCapacity();
        self.next_join = 0;
        const join_points = self.store.getJoinPointSpan(self.store.getProcSpecImmediate(proc_id).join_points);
        for (0..GuardedList.borrowLen(join_points)) |index| {
            self.next_join = @max(self.next_join, @backingInt(GuardedList.at(join_points, index).id) + 1);
        }

        const args = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).args);
        for (0..GuardedList.borrowLen(args)) |index| try self.noteDefinition(GuardedList.at(args, index));

        var walk = try body_clone.ReachableStmts.initWithAllocator(self.store, body, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            try body_clone.tryForEachStmtDef(self.store, stmt, self, noteDefinition);
            switch (stmt) {
                .assign_literal => |assign| if (self.literalValue(assign.target, assign.value)) |value| {
                    try self.literals.put(assign.target, value);
                },
                .assign_ref => |assign| if (assign.op.kind == .local) {
                    try self.copy_sources.put(assign.target, assign.op.source);
                },
                .assign_low_level => |assign| if (LirStore.isLiteralOperandCandidate(assign.op)) {
                    try self.candidates.append(self.allocator, stmt_id);
                },
                .join => |join| self.next_join = @max(self.next_join, @backingInt(join.id) + 1),
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .debug,
                .expect,
                .expect_err,
                .dyn,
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
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
        if (self.candidates.items.len == 0) return false;

        // The store records the shapes of the statements it adds; the ones
        // this procedure gains are merged into its shapes.
        const outer_shapes = self.store.shapes;
        self.store.shapes = .{};
        defer self.store.shapes = outer_shapes;
        var rewrote = false;
        for (self.candidates.items) |stmt_id| {
            if (try self.rewriteCandidate(stmt_id)) rewrote = true;
        }
        const spec = self.store.getProcSpecPtr(proc_id);
        spec.shapes = spec.shapes.merged(self.store.shapes);
        if (self.fresh.items.len != 0) try self.appendFrameLocals(proc_id);
        if (self.fresh_joins.items.len != 0) try self.appendJoinPoints(proc_id);
        return rewrote;
    }

    fn freshJoin(self: *Pass) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(self.next_join);
        self.next_join = std.math.add(u32, self.next_join, 1) catch base.invariant("{s}", .{"join-point id space exhausted"});
        return id;
    }

    fn appendJoinPoints(self: *Pass, proc_id: LIR.LirProcSpecId) ResourceError!void {
        const old = self.store.getJoinPointSpan(self.store.getProcSpecImmediate(proc_id).join_points);
        const old_len = GuardedList.borrowLen(old);
        const merged = try self.allocator.alloc(LIR.JoinPoint, old_len + self.fresh_joins.items.len);
        defer self.allocator.free(merged);
        for (0..old_len) |index| merged[index] = GuardedList.at(old, index);
        @memcpy(merged[old_len..], self.fresh_joins.items);
        const span = try self.store.addJoinPointSpan(merged);
        self.store.getProcSpecPtr(proc_id).join_points = span;
    }

    /// The value a literal assignment gives a 128-bit integer or Dec local.
    fn literalValue(self: *const Pass, target: LocalId, value: LIR.LiteralValue) ?i128 {
        return switch (value) {
            .i128_literal => |row| blk: {
                const literal = self.store.stmtRow(row);
                const wide = literal.layout_idx == .i128 or literal.layout_idx == .u128;
                break :blk if (wide and self.store.getLocal(target).layout_idx == literal.layout_idx) literal.value else null;
            },
            .dec_literal => |attos| if (self.store.getLocal(target).layout_idx == .dec) attos else null,
            .i64_literal, .f64_literal, .f32_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
        };
    }

    fn appendFrameLocals(self: *Pass, proc_id: LIR.LirProcSpecId) ResourceError!void {
        const old = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc_id).frame_locals);
        const old_len = GuardedList.borrowLen(old);
        const merged = try self.allocator.alloc(LocalId, old_len + self.fresh.items.len);
        defer self.allocator.free(merged);
        for (0..old_len) |index| merged[index] = GuardedList.at(old, index);
        // Fresh locals are the store's newest, so appending them keeps the
        // inventory sorted.
        @memcpy(merged[old_len..], self.fresh.items);
        const span = try self.store.addLocalSpan(merged);
        self.store.getProcSpecPtr(proc_id).frame_locals = span;
    }

    fn rewriteCandidate(self: *Pass, stmt_id: CFStmtId) ResourceError!bool {
        const assign = self.store.getCFStmt(stmt_id).assign_low_level;
        const args = self.store.getLocalSpan(assign.args);
        if (GuardedList.borrowLen(args) != 2) return false;
        const lhs = GuardedList.at(args, 0);
        const rhs = GuardedList.at(args, 1);
        const target_layout = self.store.getLocal(assign.target).layout_idx;

        var lowering = Lowering.init(self, self.store.stmtOrigin(stmt_id));
        defer lowering.deinit();
        if (assign.op == .dec_mul) {
            if (target_layout != .dec) return false;
            const x, const factor = if (self.decFactor(rhs)) |factor|
                .{ lhs, factor }
            else if (self.decFactor(lhs)) |factor|
                .{ rhs, factor }
            else
                return false;
            try lowering.decMulByLiteral(stmt_id, assign, x, factor);
            return true;
        }

        if (target_layout != .i128 and target_layout != .u128) return false;
        if (self.store.getLocal(lhs).layout_idx != target_layout or self.store.getLocal(rhs).layout_idx != target_layout) return false;
        const divisor = self.literalOf(rhs) orelse return false;
        if (divisor == 0 or (target_layout == .i128 and divisor == -1)) return false;
        const kind = divisionKind(assign.op);
        const result = if (target_layout == .u128)
            try lowering.unsignedDivisionByConstant(kind, lhs, @bitCast(divisor))
        else
            try lowering.signedDivisionByConstant(kind, lhs, rhs, divisor);
        try lowering.commit(stmt_id, assign.target, result, assign.next);
        return true;
    }

    /// The factor a Dec literal operand multiplies by, or null when `local`
    /// holds no Dec literal.
    fn decFactor(self: *const Pass, local: LocalId) ?DecFactor {
        if (self.store.getLocal(local).layout_idx != .dec) return null;
        const attos = self.literalOf(local) orelse return null;
        if (attos == 0) return null;
        var digits: u128 = @abs(attos);
        var places: u5 = 18;
        while (places > 0 and digits % 10 == 0) {
            digits /= 10;
            places -= 1;
        }
        const scale = std.math.powi(u128, 10, places) catch unreachable; // 10^18 fits in 128 bits
        // The largest magnitude whose product with `digits` fits in 128 bits
        // and whose quotient by `scale` is at most the largest Dec.
        const fits_u128 = std.math.maxInt(u128) / digits;
        const fits_dec = (@as(u256, 1 << 127) * scale - 1) / digits;
        return .{
            .negative = attos < 0,
            .digits = digits,
            .scale = scale,
            .fast_limit = @intCast(@min(fits_u128, fits_dec)),
        };
    }
};

/// A Dec literal `±digits / scale`, with `scale` a power of ten.
const DecFactor = struct {
    negative: bool,
    digits: u128,
    scale: u128,
    /// The largest magnitude of the other operand's attos whose product is
    /// computed as `magnitude * digits / scale` in 128 bits.
    fast_limit: u128,
};

const DivisionKind = enum { quotient, remainder, modulo };

/// What a candidate operation other than `dec_mul` computes.
fn divisionKind(op: LowLevel) DivisionKind {
    if (op == .num_div_by or op == .num_div_by_checked or op == .num_div_trunc_by or op == .num_div_trunc_by_checked) return .quotient;
    if (op == .num_rem_by or op == .num_rem_by_checked) return .remainder;
    if (op == .num_mod_by or op == .num_mod_by_checked) return .modulo;
    unreachable; // LirStore.isLiteralOperandCandidate admits only dec_mul and these divisions
}

/// One rewrite's statements, built in order and committed as a chain that
/// replaces the rewritten statement.
const Lowering = struct {
    pass: *Pass,
    origin: LIR.StmtOrigin,
    steps: std.ArrayList(Step),

    const Step = union(enum) {
        literal: struct { target: LocalId, value: LIR.LiteralValue },
        low_level: struct { target: LocalId, op: LowLevel, args: [2]LocalId, arg_count: u2 },
        copy: struct { target: LocalId, source: LocalId },
    };

    fn init(pass: *Pass, origin: LIR.StmtOrigin) Lowering {
        return .{ .pass = pass, .origin = origin, .steps = .empty };
    }

    fn deinit(self: *Lowering) void {
        self.steps.deinit(self.pass.allocator);
    }

    fn fresh(self: *Lowering, layout_idx: layout_mod.Idx) ResourceError!LocalId {
        const local = try self.pass.store.addLocal(.{ .layout_idx = layout_idx });
        try self.pass.fresh.append(self.pass.allocator, local);
        return local;
    }

    fn literal(self: *Lowering, layout_idx: layout_mod.Idx, value: i128) ResourceError!LocalId {
        const target = try self.fresh(layout_idx);
        const literal_value: LIR.LiteralValue = if (layout_idx == .u8)
            .{ .i64_literal = .{ .value = @intCast(value), .layout_idx = .u8 } }
        else
            .{ .i128_literal = try self.pass.store.addStmtRow(LIR.I128Literal, .{ .value = value, .layout_idx = layout_idx }) };
        try self.steps.append(self.pass.allocator, .{ .literal = .{ .target = target, .value = literal_value } });
        return target;
    }

    fn unsignedLiteral(self: *Lowering, value: u128) ResourceError!LocalId {
        return self.literal(.u128, @bitCast(value));
    }

    fn unary(self: *Lowering, layout_idx: layout_mod.Idx, op: LowLevel, arg: LocalId) ResourceError!LocalId {
        const target = try self.fresh(layout_idx);
        try self.steps.append(self.pass.allocator, .{ .low_level = .{ .target = target, .op = op, .args = .{ arg, arg }, .arg_count = 1 } });
        return target;
    }

    fn binary(self: *Lowering, layout_idx: layout_mod.Idx, op: LowLevel, lhs: LocalId, rhs: LocalId) ResourceError!LocalId {
        const target = try self.fresh(layout_idx);
        try self.steps.append(self.pass.allocator, .{ .low_level = .{ .target = target, .op = op, .args = .{ lhs, rhs }, .arg_count = 2 } });
        return target;
    }

    fn shiftRight(self: *Lowering, layout_idx: layout_mod.Idx, value: LocalId, amount: u7) ResourceError!LocalId {
        if (amount == 0) return value;
        const op: LowLevel = if (layout_idx == .i128) .num_shift_right_by else .num_shift_right_zf_by;
        return self.binary(layout_idx, op, value, try self.literal(.u8, amount));
    }

    /// `(value ^ mask) - mask` for a mask of all zeros or all ones: `value`
    /// itself, or its negation.
    fn negateWhere(self: *Lowering, layout_idx: layout_mod.Idx, value: LocalId, mask: LocalId) ResourceError!LocalId {
        const flipped = try self.binary(layout_idx, .num_bitwise_xor, value, mask);
        return self.binary(layout_idx, .num_int_sub_wrap, flipped, mask);
    }

    /// `numerator / divisor` for U128 locals and a constant divisor of at
    /// least 1.
    fn unsignedQuotient(self: *Lowering, numerator: LocalId, divisor: u128) ResourceError!LocalId {
        if (divisor == 1) return numerator;
        const magic = switch (DivisionByConstant.planFor(divisor)) {
            .shift => |shift| return self.shiftRight(.u128, numerator, shift),
            // The quotient is 1 exactly when `numerator >= divisor`. Such a
            // numerator has its top bit set and leaves a difference below
            // 2^127; a smaller numerator either has its top bit clear or
            // leaves a difference that wraps past 2^127.
            .compare => {
                const difference = try self.binary(.u128, .num_int_sub_wrap, numerator, try self.unsignedLiteral(divisor));
                const no_borrow = try self.unary(.u128, .num_bitwise_not, difference);
                const both = try self.binary(.u128, .num_bitwise_and, numerator, no_borrow);
                return self.shiftRight(.u128, both, 127);
            },
            .multiply => |magic| magic,
        };
        const shifted = try self.shiftRight(.u128, numerator, magic.pre_shift);
        var quotient = try self.binary(.u128, .u128_mul_high, shifted, try self.unsignedLiteral(magic.magic));
        if (magic.add) {
            const difference = try self.binary(.u128, .num_int_sub_wrap, numerator, quotient);
            const half = try self.shiftRight(.u128, difference, 1);
            quotient = try self.binary(.u128, .num_int_add_wrap, half, quotient);
        }
        return self.shiftRight(.u128, quotient, magic.post_shift);
    }

    /// `numerator - quotient * divisor`, the remainder of a U128 division.
    fn unsignedRemainder(self: *Lowering, numerator: LocalId, quotient: LocalId, divisor: u128) ResourceError!LocalId {
        const product = try self.binary(.u128, .num_int_mul_wrap, quotient, try self.unsignedLiteral(divisor));
        return self.binary(.u128, .num_int_sub_wrap, numerator, product);
    }

    fn unsignedDivisionByConstant(self: *Lowering, kind: DivisionKind, numerator: LocalId, divisor: u128) ResourceError!LocalId {
        const quotient = try self.unsignedQuotient(numerator, divisor);
        return switch (kind) {
            .quotient => quotient,
            // An unsigned modulo is the remainder.
            .remainder, .modulo => self.unsignedRemainder(numerator, quotient, divisor),
        };
    }

    /// An I128 division, remainder or modulo by a constant other than 0 and
    /// -1: the quotient truncates toward zero, the remainder takes the
    /// dividend's sign, and the modulo takes the divisor's.
    fn signedDivisionByConstant(self: *Lowering, kind: DivisionKind, numerator: LocalId, divisor_local: LocalId, divisor: i128) ResourceError!LocalId {
        // All ones exactly when the numerator is negative.
        const sign = try self.shiftRight(.i128, numerator, 127);
        const magnitude = try self.unary(.u128, .i128_to_u128_wrap, try self.negateWhere(.i128, numerator, sign));
        const divisor_magnitude: u128 = @abs(divisor);
        const quotient = try self.unsignedQuotient(magnitude, divisor_magnitude);
        if (kind == .quotient) {
            const quotient_sign = if (divisor < 0) try self.unary(.i128, .num_bitwise_not, sign) else sign;
            return self.negateWhere(.i128, try self.unary(.i128, .u128_to_i128_wrap, quotient), quotient_sign);
        }
        const remainder_magnitude = try self.unsignedRemainder(magnitude, quotient, divisor_magnitude);
        const remainder = try self.negateWhere(.i128, try self.unary(.i128, .u128_to_i128_wrap, remainder_magnitude), sign);
        if (kind == .remainder) return remainder;
        // A nonzero remainder whose sign differs from the divisor's moves
        // by the divisor. The remainder's magnitude is below the divisor's,
        // so negating it never overflows.
        const away_from_divisor = if (divisor < 0)
            try self.binary(.i128, .num_int_sub_wrap, try self.literal(.i128, 0), remainder)
        else
            remainder;
        const adjust_mask = try self.shiftRight(.i128, away_from_divisor, 127);
        const adjustment = try self.binary(.i128, .num_bitwise_and, divisor_local, adjust_mask);
        return self.binary(.i128, .num_int_add_wrap, remainder, adjustment);
    }

    /// Replace the Dec multiplication `stmt_id` of `x` by `factor` with
    ///
    ///     join done(target) = <the multiplication's continuation>
    ///     magnitude = |attos of x|
    ///     switch magnitude > fast_limit
    ///         false: target = ±(magnitude * digits / scale); jump done
    ///         else (cold): target = the multiplication itself; jump done
    ///
    /// Up to `fast_limit` the scaled product is exact and fits in a Dec, so
    /// it is the general multiplication's result. Past it, the general
    /// multiplication gives the result or the crash.
    fn decMulByLiteral(self: *Lowering, stmt_id: CFStmtId, assign: @FieldType(LIR.CFStmt, "assign_low_level"), x: LocalId, factor: DecFactor) ResourceError!void {
        const store = self.pass.store;
        const allocator = self.pass.allocator;
        const join_id = self.pass.freshJoin();
        const jump = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, self.origin);

        const attos = try self.unary(.i128, .dec_to_attos, x);
        const sign = try self.shiftRight(.i128, attos, 127);
        const magnitude = try self.unary(.u128, .i128_to_u128_wrap, try self.negateWhere(.i128, attos, sign));
        const too_large = try self.binary(.bool, .num_is_gt, magnitude, try self.unsignedLiteral(factor.fast_limit));
        const prefix_len = self.steps.items.len;

        // The scaled product, with the sign of the general result.
        const product = if (factor.digits == 1) magnitude else try self.binary(.u128, .num_int_mul_wrap, magnitude, try self.unsignedLiteral(factor.digits));
        const quotient = try self.unsignedQuotient(product, factor.scale);
        const result_sign = if (factor.negative) try self.unary(.i128, .num_bitwise_not, sign) else sign;
        const signed_attos = try self.negateWhere(.i128, try self.unary(.i128, .u128_to_i128_wrap, quotient), result_sign);
        const scaled = try self.unary(.dec, .dec_from_attos, signed_attos);
        const fast_tail = try store.addCFStmt(.{ .set_local = .{ .target = assign.target, .value = scaled, .mode = .initialize_join_param, .next = jump } }, self.origin);
        const fast = try self.chain(self.steps.items[prefix_len..], fast_tail);
        self.steps.shrinkRetainingCapacity(prefix_len);

        const general = try self.fresh(.dec);
        const general_tail = try store.addCFStmt(.{ .set_local = .{ .target = assign.target, .value = general, .mode = .initialize_join_param, .next = jump } }, self.origin);
        const general_mul = try store.addCFStmt(.{ .assign_low_level = .{
            .target = general,
            .op = assign.op,
            .rc_effect = assign.rc_effect,
            .args = assign.args,
            .extra = assign.extra,
            .next = general_tail,
        } }, self.origin);

        const choose = try store.addCFStmt(.{ .switch_stmt = .{
            .cond = too_large,
            .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = fast }}),
            .default_branch = general_mul,
            .default_is_cold = true,
        } }, self.origin);
        const params = try store.addLocalSpan(&.{assign.target});
        try self.pass.fresh_joins.append(allocator, .{ .id = join_id, .params = params, .body = assign.next });
        try store.replaceCFStmt(stmt_id, .{ .join = .{
            .id = join_id,
            .params = params,
            .body = assign.next,
            .remainder = try self.chain(self.steps.items, choose),
        } }, self.origin);
    }

    /// Replace `stmt_id` with the built statements, the last of which leaves
    /// `result` in `target`, followed by `next`.
    fn commit(self: *Lowering, stmt_id: CFStmtId, target: LocalId, result: LocalId, next: CFStmtId) ResourceError!void {
        const store = self.pass.store;
        const allocator = self.pass.allocator;
        // The step computing `result` writes `target` directly when it is
        // this rewrite's own last step; otherwise a copy does.
        const retargeted = if (self.steps.items.len != 0) switch (self.steps.items[self.steps.items.len - 1]) {
            .low_level => |*step| if (step.target == result) blk: {
                step.target = target;
                break :blk true;
            } else false,
            .literal, .copy => false,
        } else false;
        if (retargeted) {
            const fresh_locals = &self.pass.fresh;
            std.debug.assert(fresh_locals.items[fresh_locals.items.len - 1] == result);
            fresh_locals.items.len -= 1;
        } else {
            try self.steps.append(allocator, .{ .copy = .{ .target = target, .source = result } });
        }

        const steps = self.steps.items;
        try store.replaceCFStmt(stmt_id, try self.statement(steps[0], try self.chain(steps[1..], next)), self.origin);
    }

    /// Add `steps` as statements in order, the last continuing to `next`,
    /// and return the first; `next` when there are none.
    fn chain(self: *Lowering, steps: []const Step, next: CFStmtId) ResourceError!CFStmtId {
        var continuation = next;
        var index = steps.len;
        while (index > 0) {
            index -= 1;
            continuation = try self.pass.store.addCFStmt(try self.statement(steps[index], continuation), self.origin);
        }
        return continuation;
    }

    fn statement(self: *Lowering, step: Step, next: CFStmtId) ResourceError!LIR.CFStmt {
        const store = self.pass.store;
        return switch (step) {
            .literal => |literal_step| .{ .assign_literal = .{ .target = literal_step.target, .value = literal_step.value, .next = next } },
            .low_level => |low_level| .{ .assign_low_level = .{
                .target = low_level.target,
                .op = low_level.op,
                .rc_effect = try store.addRcEffect(low_level.op.rcEffect()),
                .args = try store.addLocalSpan(low_level.args[0..low_level.arg_count]),
                .next = next,
            } },
            .copy => |copy| .{ .assign_ref = .{ .target = copy.target, .op = LIR.RefOp.local(copy.source), .next = next } },
        };
    }
};
