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
//!   with trailing zeros removed) is `x * m / 10^k`, truncated toward zero.
//!   With `|x| = q * 10^k + r`, that is `q * m + (r * m) / 10^k`, where both
//!   divisions are by a constant and nothing overflows 128 bits until the
//!   final sum. A product that does not fit in a Dec crashes with the message
//!   the general multiplication crashes with.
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
const CheckedArithmetic = core.CheckedArithmetic;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LowLevel = LIR.LowLevel;

/// Allocation failure raised while rewriting.
pub const ResourceError = Allocator.Error;

/// Whether `op` is one this pass may rewrite, before looking at its
/// operands. `LirStore.noteStmtShapes` records procedures holding one.
pub fn isCandidateOp(op: LowLevel) bool {
    return switch (op) {
        .num_div_by,
        .num_div_by_checked,
        .num_div_trunc_by,
        .num_div_trunc_by_checked,
        .num_rem_by,
        .num_rem_by_checked,
        .num_mod_by,
        .num_mod_by_checked,
        .dec_mul,
        => true,
        else => false,
    };
}

/// Rewrite every admitted procedure in the store.
pub fn run(store: *LirStore) ResourceError!void {
    var pass = Pass.init(store);
    defer pass.deinit();
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        const admitted = store.getProcSpecImmediate(proc_id).shapes.literal_operand_arithmetic;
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
    /// `target = source` copies, resolved into `literals` once every
    /// definition is counted.
    copies: std.ArrayList(Copy),
    candidates: std.ArrayList(CFStmtId),
    /// Locals added to the procedure, in creation order.
    fresh: std.ArrayList(LocalId),

    const Copy = struct { target: LocalId, source: LocalId };

    fn init(store: *LirStore) Pass {
        return .{
            .store = store,
            .allocator = store.allocator,
            .definitions = collections.DenseMap(LocalId, u32).init(store.allocator),
            .literals = collections.DenseMap(LocalId, i128).init(store.allocator),
            .copies = .empty,
            .candidates = .empty,
            .fresh = .empty,
        };
    }

    fn deinit(self: *Pass) void {
        self.definitions.deinit();
        self.literals.deinit();
        self.copies.deinit(self.allocator);
        self.candidates.deinit(self.allocator);
        self.fresh.deinit(self.allocator);
    }

    fn noteDefinition(self: *Pass, local: LocalId) ResourceError!void {
        const entry = try self.definitions.getOrPut(local);
        entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
    }

    fn definedOnce(self: *const Pass, local: LocalId) bool {
        return (self.definitions.get(local) orelse 0) == 1;
    }

    /// The literal `local` holds at every read: its one definition assigns
    /// a literal, directly or through copies. A literal assigned by one of
    /// several definitions is not.
    fn literalOf(self: *const Pass, local: LocalId) ?i128 {
        if (!self.definedOnce(local)) return null;
        return self.literals.get(local);
    }

    fn rewriteProc(self: *Pass, proc_id: LIR.LirProcSpecId) ResourceError!bool {
        const body = body_clone.rewritableProcBody(self.store, proc_id) orelse return false;
        self.definitions.clearRetainingCapacity();
        self.literals.clearRetainingCapacity();
        self.copies.clearRetainingCapacity();
        self.candidates.clearRetainingCapacity();
        self.fresh.clearRetainingCapacity();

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
                    try self.copies.append(self.allocator, .{ .target = assign.target, .source = assign.op.source });
                },
                .assign_low_level => |assign| if (isCandidateOp(assign.op)) {
                    try self.candidates.append(self.allocator, stmt_id);
                },
                else => {},
            }
        }
        if (self.candidates.items.len == 0) return false;

        // A copy defined once of a literal-holding local holds that literal.
        // Each round resolves at least one more link of every chain, and a
        // round that resolves nothing ends the search.
        var resolved_any = true;
        while (resolved_any) {
            resolved_any = false;
            for (self.copies.items) |copy| {
                if (self.literals.contains(copy.target) or !self.definedOnce(copy.target)) continue;
                const value = self.literalOf(copy.source) orelse continue;
                if (self.store.getLocal(copy.target).layout_idx != self.store.getLocal(copy.source).layout_idx) continue;
                try self.literals.put(copy.target, value);
                resolved_any = true;
            }
        }

        var rewrote = false;
        for (self.candidates.items) |stmt_id| {
            if (try self.rewriteCandidate(stmt_id)) rewrote = true;
        }
        if (self.fresh.items.len != 0) try self.appendFrameLocals(proc_id);
        return rewrote;
    }

    /// The value a literal assignment gives a 128-bit integer or Dec local.
    fn literalValue(self: *const Pass, target: LocalId, value: LIR.LiteralValue) ?i128 {
        return switch (value) {
            .i128_literal => |row| blk: {
                const literal = self.store.stmtRow(row);
                break :blk switch (literal.layout_idx) {
                    .i128, .u128 => if (self.store.getLocal(target).layout_idx == literal.layout_idx) literal.value else null,
                    else => null,
                };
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
        const result = switch (assign.op) {
            .dec_mul => blk: {
                if (target_layout != .dec) return false;
                if (self.decFactor(rhs)) |factor| break :blk try lowering.decMulByLiteral(lhs, factor);
                if (self.decFactor(lhs)) |factor| break :blk try lowering.decMulByLiteral(rhs, factor);
                return false;
            },
            .num_div_by,
            .num_div_by_checked,
            .num_div_trunc_by,
            .num_div_trunc_by_checked,
            .num_rem_by,
            .num_rem_by_checked,
            .num_mod_by,
            .num_mod_by_checked,
            => blk: {
                if (target_layout != .i128 and target_layout != .u128) return false;
                if (self.store.getLocal(lhs).layout_idx != target_layout or self.store.getLocal(rhs).layout_idx != target_layout) return false;
                const divisor = self.literalOf(rhs) orelse return false;
                if (divisor == 0 or (target_layout == .i128 and divisor == -1)) return false;
                const kind: DivisionKind = switch (assign.op) {
                    .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked => .quotient,
                    .num_rem_by, .num_rem_by_checked => .remainder,
                    .num_mod_by, .num_mod_by_checked => .modulo,
                    else => unreachable, // the enclosing prong lists exactly these operations
                };
                break :blk if (target_layout == .u128)
                    try lowering.unsignedDivisionByConstant(kind, lhs, @bitCast(divisor))
                else
                    try lowering.signedDivisionByConstant(kind, lhs, rhs, divisor);
            },
            else => unreachable, // only isCandidateOp operations are collected
        };
        try lowering.commit(stmt_id, assign.target, result, assign.next);
        return true;
    }

    /// The factor a Dec literal operand multiplies by, or null when `local`
    /// holds no Dec literal this pass can multiply by.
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
        // `(|x| mod 10^places) * digits` must fit in 128 bits.
        _ = std.math.mul(u128, scale, digits) catch return null;
        return .{ .negative = attos < 0, .digits = digits, .scale = scale };
    }
};

/// A Dec literal `±digits / scale`, with `scale` a power of ten.
const DecFactor = struct {
    negative: bool,
    digits: u128,
    scale: u128,
};

const DivisionKind = enum { quotient, remainder, modulo };

const i128_max: u128 = std.math.maxInt(i128);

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
        /// Continue when `condition` is false; crash with the Dec
        /// multiplication overflow message when it is true.
        crash_if: LocalId,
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
        const literal_value: LIR.LiteralValue = switch (layout_idx) {
            .u8 => .{ .i64_literal = .{ .value = @intCast(value), .layout_idx = .u8 } },
            else => .{ .i128_literal = try self.pass.store.addStmtRow(LIR.I128Literal, .{ .value = value, .layout_idx = layout_idx }) },
        };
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

    fn crashIf(self: *Lowering, condition: LocalId) ResourceError!void {
        try self.steps.append(self.pass.allocator, .{ .crash_if = condition });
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

    /// `x * factor` for a Dec `x`, truncated toward zero, crashing exactly
    /// when the general multiplication does.
    fn decMulByLiteral(self: *Lowering, x: LocalId, factor: DecFactor) ResourceError!LocalId {
        const attos = try self.unary(.i128, .dec_to_attos, x);
        const sign = try self.shiftRight(.i128, attos, 127);
        const magnitude = try self.unary(.u128, .i128_to_u128_wrap, try self.negateWhere(.i128, attos, sign));

        // |x| = whole * scale + part, so |x| * digits / scale is
        // whole * digits + (part * digits) / scale.
        const whole = try self.unsignedQuotient(magnitude, factor.scale);
        const largest_whole = (@as(u128, 1) << 127) / factor.scale;
        var sum: LocalId = undefined;
        if (factor.digits == 1) {
            sum = whole;
        } else {
            const digits = try self.unsignedLiteral(factor.digits);
            if ((std.math.mul(u128, largest_whole, factor.digits) catch null) == null) {
                try self.crashIf(try self.binary(.bool, .num_int_mul_overflows, whole, digits));
            }
            sum = try self.binary(.u128, .num_int_mul_wrap, whole, digits);
            if (factor.scale != 1) {
                const part = try self.unsignedRemainder(magnitude, whole, factor.scale);
                const part_product = try self.binary(.u128, .num_int_mul_wrap, part, digits);
                const part_quotient = try self.unsignedQuotient(part_product, factor.scale);
                // The part's quotient is below `digits`.
                const largest_sum = std.math.mul(u128, largest_whole, factor.digits) catch null;
                const sum_may_overflow = if (largest_sum) |largest|
                    (std.math.add(u128, largest, factor.digits - 1) catch null) == null
                else
                    true;
                if (sum_may_overflow) {
                    try self.crashIf(try self.binary(.bool, .num_int_add_overflows, sum, part_quotient));
                }
                sum = try self.binary(.u128, .num_int_add_wrap, sum, part_quotient);
            }
        }

        // All ones exactly when the product is negative. A negative Dec
        // reaches one unit further than a positive one.
        const result_sign = if (factor.negative) try self.unary(.i128, .num_bitwise_not, sign) else sign;
        const result_mask = try self.unary(.u128, .i128_to_u128_wrap, result_sign);
        const limit = try self.binary(.u128, .num_int_sub_wrap, try self.unsignedLiteral(i128_max), result_mask);
        try self.crashIf(try self.binary(.bool, .num_is_gt, sum, limit));
        const signed_bits = try self.negateWhere(.u128, sum, result_mask);
        return self.unary(.dec, .dec_from_attos, try self.unary(.i128, .u128_to_i128_wrap, signed_bits));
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
            .literal, .copy, .crash_if => false,
        } else false;
        if (retargeted) {
            const fresh = &self.pass.fresh;
            std.debug.assert(fresh.items[fresh.items.len - 1] == result);
            fresh.items.len -= 1;
        } else {
            try self.steps.append(allocator, .{ .copy = .{ .target = target, .source = result } });
        }

        var continuation = next;
        var index = self.steps.items.len;
        while (index > 1) {
            index -= 1;
            continuation = try store.addCFStmt(try self.statement(self.steps.items[index], continuation), self.origin);
        }
        try store.replaceCFStmt(stmt_id, try self.statement(self.steps.items[0], continuation), self.origin);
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
            .crash_if => |condition| blk: {
                const crash = try store.addCFStmt(.{ .crash = .{
                    .msg = .{ .literal = try store.insertString(CheckedArithmetic.dec_mul_overflow_message) },
                } }, self.origin);
                break :blk .{ .switch_stmt = .{
                    .cond = condition,
                    .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = next }}),
                    .default_branch = crash,
                    .default_is_cold = true,
                } };
            },
        };
    }
};
