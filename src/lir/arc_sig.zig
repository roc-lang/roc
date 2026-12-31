//! Per-proc reference-count ownership signatures used by ARC insertion.
//!
//! A signature records, for one proc, which refcounted argument positions are
//! borrowed (the caller keeps ownership and the callee emits no RC statements
//! for them) versus owned (the caller transfers exactly one ownership unit per
//! position), plus the ownership mode of the return position. Signatures are
//! ARC-stage-local: they are solved before RC statement emission, consumed by
//! emission and by the debug borrow certifier, and dropped when ARC insertion
//! finishes. They never appear in LirImage or any later stage.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");

const LIR = core.LIR;
const GuardedList = collections.GuardedList;

/// Parameter positions represented in inferred signatures and mode demands.
/// Later positions follow the exact all-owned schedule.
pub const ParamMask = LIR.ParamMask;
/// Number of procedure argument positions represented by `ParamMask`.
pub const tracked_param_count = LIR.tracked_param_count;

/// Returns the represented bit for one procedure argument position.
pub fn paramBit(index: usize) ?ParamMask {
    if (index >= tracked_param_count) return null;
    return @as(ParamMask, 1) << @as(u4, @intCast(index));
}

/// Ownership mode of one refcounted position.
pub const Mode = enum(u1) {
    borrowed,
    owned,
};

/// One normally returned top-level tag outcome of a direct procedure.
///
/// `restituted_params` names owned argument positions whose exact entry
/// ownership units are present again after this discriminant. Rows are
/// ARC-stage-local calling-convention facts; no runtime representation is
/// added to the source result.
pub const Outcome = struct {
    discriminant: u32,
    restituted_params: ParamMask,

    /// The discriminant of the row that stands for every variant of the result
    /// type the procedure never returns, where there may be any. An arm for
    /// one never runs, so its caller has every owned argument back there. No
    /// union has this many variants, and the row sorts last.
    pub const never_returned: u32 = LIR.never_returned_outcome;
};

/// The rows of the variants a procedure does return.
pub fn returnedOutcomes(outcomes: []const Outcome) []const Outcome {
    if (outcomes.len == 0 or outcomes[outcomes.len - 1].discriminant != Outcome.never_returned) return outcomes;
    return outcomes[0 .. outcomes.len - 1];
}

/// Whether a procedure with these rows returns nothing to its caller on any
/// variant that comes back, so that its base signature can carry them.
pub fn handsNothingBack(outcomes: []const Outcome) bool {
    for (returnedOutcomes(outcomes)) |outcome| {
        if (outcome.restituted_params != 0) return false;
    }
    return true;
}

/// The parameters the row for the variants never returned holds.
fn neverReturnedMask(outcomes: []const Outcome) ParamMask {
    const returned = returnedOutcomes(outcomes);
    return if (returned.len == outcomes.len) 0 else outcomes[outcomes.len - 1].restituted_params;
}

/// Span of sorted, complete `Outcome` rows in `SigTable.outcomes`.
pub const OutcomeSpan = extern struct {
    start: u32 = 0,
    len: u32 = 0,

    pub const empty: OutcomeSpan = .{};

    pub fn isEmpty(self: OutcomeSpan) bool {
        return self.len == 0;
    }
};

/// Restituted parameters of the outcome row whose discriminant equals an
/// explicit switch arm's value, or null when no row names that value.
pub fn outcomeMaskForValue(outcomes: []const Outcome, value: u64) ?ParamMask {
    const discriminant = std.math.cast(u32, value) orelse return null;
    for (outcomes) |outcome| {
        if (outcome.discriminant == discriminant) return outcome.restituted_params;
    }
    return null;
}

/// The parameters a caller holds again on an explicit switch arm: those its
/// row hands back, or, where the arm's variant is never returned, all of them.
pub fn heldAtValue(outcomes: []const Outcome, value: u64) ParamMask {
    return outcomeMaskForValue(returnedOutcomes(outcomes), value) orelse neverReturnedMask(outcomes);
}

/// The parameters a caller holds again on a switch's default arm, which can be
/// one no returned variant reaches.
pub fn heldAtDefault(outcomes: []const Outcome, branches: anytype) ParamMask {
    return defaultOutcomeMask(returnedOutcomes(outcomes), branches) orelse neverReturnedMask(outcomes);
}

/// Parameters restituted on a switch's default arm: the intersection over
/// exactly the outcome rows no explicit arm in `branches` names, or null when
/// every row is named explicitly.
pub fn defaultOutcomeMask(outcomes: []const Outcome, branches: anytype) ?ParamMask {
    var mask: ParamMask = std.math.maxInt(ParamMask);
    var any = false;
    for (outcomes) |outcome| {
        if (outcomeHasExplicitArm(outcome, branches)) continue;
        any = true;
        mask &= outcome.restituted_params;
    }
    return if (any) mask else null;
}

/// Parameters some but not all of the outcomes reaching a switch's default
/// arm restitute. The arm cannot tell whether it received such a unit.
pub fn defaultOutcomeConflict(outcomes: []const Outcome, branches: anytype) ParamMask {
    var restituted_by_some: ParamMask = 0;
    const returned = returnedOutcomes(outcomes);
    for (returned) |outcome| {
        if (!outcomeHasExplicitArm(outcome, branches)) restituted_by_some |= outcome.restituted_params;
    }
    return restituted_by_some & ~(defaultOutcomeMask(returned, branches) orelse 0);
}

fn outcomeHasExplicitArm(outcome: Outcome, branches: anytype) bool {
    for (0..GuardedList.borrowLen(branches)) |index| {
        if (GuardedList.at(branches, index).value == outcome.discriminant) return true;
    }
    return false;
}

/// One conditionally unique part of a proc's returned value
/// (`LIR.RcRetCondition`, the form a proc spec persists). A part whose
/// uniqueness holds unconditionally is stated by `RcSig.ret_unique` or
/// `RcSig.ret_unique_fields` instead and never has a row.
pub const RetCondition = LIR.RcRetCondition;

/// Span of `RetCondition` rows in `SigTable.ret_conditions`.
pub const RetConditionSpan = extern struct {
    start: u32 = 0,
    len: u32 = 0,

    pub const empty: RetConditionSpan = .{};

    pub fn isEmpty(self: RetConditionSpan) bool {
        return self.len == 0;
    }
};

/// The ownership slots one product parameter's body may read: bit `i` names
/// ownership slot `i` of the parameter. A caller may pass a borrowed position
/// a container whose stored units in the other slots it has already given
/// away, and transfers no unit of them to an owned one (design.md "Borrowed
/// Read Slots").
pub const ParamReadSlots = struct {
    position: u32,
    slots: u64,
};

/// Span of `ParamReadSlots` rows in `SigTable.read_slots`, sorted by
/// position.
pub const ReadSlotSpan = extern struct {
    start: u32 = 0,
    len: u32 = 0,

    pub const empty: ReadSlotSpan = .{};

    pub fn isEmpty(self: ReadSlotSpan) bool {
        return self.len == 0;
    }
};

/// Solved ownership signature of one proc.
///
/// Argument positions are indexed by position in the proc's `args` span.
/// Positions at or beyond `tracked_param_count` are always owned.
/// Non-refcounted positions are reported as owned; their mode is never
/// consulted.
pub const RcSig = struct {
    /// Bit i set means argument position i is borrowed.
    borrowed_params: ParamMask = 0,
    ret_mode: Mode = .owned,
    /// For a borrowed return, bit i set means the result may borrow from
    /// argument position i. Unused when `ret_mode` is owned.
    ret_lenders: ParamMask = 0,
    /// The returned value's outermost allocation has count 1 on return:
    /// every `ret` in the proc returns a born-unique value that survives to
    /// the return with no other holder, so the return is the value's single
    /// consuming use. ABI-pinned signatures never claim a unique return; an
    /// external (object-cache) proc claims what its entry's producer solved,
    /// as it does for the three facts below.
    ret_unique: bool = false,
    /// For a returned aggregate, the refcounted fields whose stored
    /// allocation has count 1 on return: every `ret` returns a value whose
    /// field was stored from a born-unique local as that local's single
    /// consuming use. Bit i names original struct field i, or the single
    /// payload of a tag union at bit 0. A caller that takes such a field out
    /// of the dying result holds a born-unique value. ABI-pinned signatures
    /// claim none.
    ret_unique_fields: u64 = 0,
    /// Parts of the returned value that are unique on the condition that
    /// particular argument positions were passed unique dying values.
    /// ABI-pinned signatures claim none.
    ret_conditions: RetConditionSpan = .empty,
    /// Bit i set means borrowed argument position i is only read by the
    /// proc: no consuming use and no holder-adding occurrence, so a call
    /// leaves the caller's argument with exactly the holders it had.
    /// ABI-pinned signatures claim none.
    read_only_params: ParamMask = 0,
    /// Bit i set means owned argument position i may reach a runtime
    /// uniqueness check: the body consumes the parameter's unit, directly or
    /// through pure same-value aliases, at an operand an operation consumes
    /// and may check at runtime to mutate in place
    /// (`RcEffect.may_runtime_uniqueness_check_args`) or at an
    /// owned argument position of a direct callee whose signature sets that
    /// position's bit. A caller holding a borrow of the argument across the
    /// call keeps the argument's count above 1 there, and the check copies.
    checked_params: ParamMask = 0,
    /// Bit i set means argument position i is treated as born-unique inside
    /// the proc body: the call site proved its dying argument unique, so
    /// runtime uniqueness checks that consume the parameter go check-free.
    /// Only mode-specialized variants carry these bits; solved base
    /// signatures and pinned signatures are always zero.
    unique_params: ParamMask = 0,
    /// Complete normally-returned discriminants and their exact argument
    /// restitution masks. Empty means the proc has no conditional ownership
    /// convention. A solved base signature carries rows only when no variant
    /// the procedure returns hands anything back (`handsNothingBack`).
    outcomes: OutcomeSpan = .empty,

    pub const all_owned: RcSig = .{};

    pub fn paramMode(self: RcSig, index: usize) Mode {
        const bit = paramBit(index) orelse return .owned;
        return if ((self.borrowed_params & bit) != 0) .borrowed else .owned;
    }

    pub fn withBorrowedParam(self: RcSig, index: usize) RcSig {
        const bit = paramBit(index) orelse return self;
        var updated = self;
        updated.borrowed_params |= bit;
        return updated;
    }
};

/// Signature lookup for every proc in one LIR store. Procs without a solved
/// entry are all-owned, which is always a sound signature.
pub const SigTable = struct {
    sigs: []const RcSig = &.{},
    outcomes: []const Outcome = &.{},
    ret_conditions: []const RetCondition = &.{},
    read_slots: []const ParamReadSlots = &.{},
    /// Per procedure, its rows in `read_slots`: the product positions whose
    /// body reads only some of their refcounted ownership slots. A borrowed
    /// position's caller may have given the others away, and an owned one
    /// receives no unit of them. A position without a row may read every
    /// slot, and so may every position of a procedure past the end. A
    /// procedure's ownership variants share its body, and with it its rows.
    read_slot_spans: []const ReadSlotSpan = &.{},

    pub const all_owned: SigTable = .{};

    pub fn get(self: SigTable, proc: LIR.LirProcSpecId) RcSig {
        const idx = @backingInt(proc);
        if (idx >= self.sigs.len) return RcSig.all_owned;
        return self.sigs[idx];
    }

    pub fn outcomesOf(self: SigTable, sig: RcSig) []const Outcome {
        const start: usize = @intCast(sig.outcomes.start);
        const len: usize = @intCast(sig.outcomes.len);
        if (start > self.outcomes.len or len > self.outcomes.len - start) {
            base.invariant("ARC signature outcome span exceeded its table", .{});
        }
        return self.outcomes[start..][0..len];
    }

    pub fn retConditionsOf(self: SigTable, sig: RcSig) []const RetCondition {
        const start: usize = @intCast(sig.ret_conditions.start);
        const len: usize = @intCast(sig.ret_conditions.len);
        if (start > self.ret_conditions.len or len > self.ret_conditions.len - start) {
            base.invariant("ARC signature return-condition span exceeded its table", .{});
        }
        return self.ret_conditions[start..][0..len];
    }

    pub fn readSlotsOf(self: SigTable, proc: LIR.LirProcSpecId) []const ParamReadSlots {
        const index = @backingInt(proc);
        if (index >= self.read_slot_spans.len) return &.{};
        const span = self.read_slot_spans[index];
        const start: usize = @intCast(span.start);
        const len: usize = @intCast(span.len);
        if (start > self.read_slots.len or len > self.read_slots.len - start) {
            base.invariant("ARC read-slot span exceeded its table", .{});
        }
        return self.read_slots[start..][0..len];
    }

    /// The ownership slots position `position` of `proc` may read, or null
    /// when it may read every slot.
    pub fn paramReadSlots(self: SigTable, proc: LIR.LirProcSpecId, position: usize) ?u64 {
        for (self.readSlotsOf(proc)) |row| {
            if (row.position == position) return row.slots;
        }
        return null;
    }
};

test "all-owned signature reports owned for every position" {
    const sig = RcSig.all_owned;
    try std.testing.expectEqual(Mode.owned, sig.paramMode(0));
    try std.testing.expectEqual(Mode.owned, sig.paramMode(15));
    try std.testing.expectEqual(Mode.owned, sig.paramMode(16));
    try std.testing.expectEqual(Mode.owned, sig.paramMode(200));
    try std.testing.expectEqual(Mode.owned, sig.ret_mode);
    try std.testing.expectEqual(false, sig.ret_unique);
    try std.testing.expectEqual(@as(ParamMask, 0), sig.unique_params);
    try std.testing.expect(sig.outcomes.isEmpty());
}

test "borrowed param bits round-trip" {
    const sig = RcSig.all_owned.withBorrowedParam(0).withBorrowedParam(3).withBorrowedParam(15).withBorrowedParam(16);
    try std.testing.expectEqual(Mode.borrowed, sig.paramMode(0));
    try std.testing.expectEqual(Mode.owned, sig.paramMode(1));
    try std.testing.expectEqual(Mode.borrowed, sig.paramMode(3));
    try std.testing.expectEqual(Mode.borrowed, sig.paramMode(15));
    try std.testing.expectEqual(Mode.owned, sig.paramMode(16));
}

test "empty signature table answers all-owned" {
    const table = SigTable.all_owned;
    const sig = table.get(@fromBackingInt(@intCast(7)));
    try std.testing.expectEqual(@as(ParamMask, 0), sig.borrowed_params);
    try std.testing.expectEqual(Mode.owned, sig.ret_mode);
    try std.testing.expectEqual(false, sig.ret_unique);
    try std.testing.expectEqual(@as(ParamMask, 0), sig.unique_params);
    try std.testing.expect(sig.outcomes.isEmpty());
}

test "outcome spans expose exact restitution rows" {
    const sigs = [_]RcSig{.{ .outcomes = .{ .start = 1, .len = 2 } }};
    const outcomes = [_]Outcome{
        .{ .discriminant = 99, .restituted_params = 0 },
        .{ .discriminant = 0, .restituted_params = 1 },
        .{ .discriminant = 1, .restituted_params = 0 },
    };
    const table = SigTable{ .sigs = &sigs, .outcomes = &outcomes };
    const rows = table.outcomesOf(sigs[0]);
    try std.testing.expectEqual(@as(usize, 2), rows.len);
    try std.testing.expectEqual(@as(u32, 0), rows[0].discriminant);
    try std.testing.expectEqual(@as(ParamMask, 1), rows[0].restituted_params);
    try std.testing.expectEqual(@as(u32, 1), rows[1].discriminant);
}

test "a caller holds every argument again where the callee never returns" {
    const outcomes = [_]Outcome{
        .{ .discriminant = 0, .restituted_params = 0b01 },
        .{ .discriminant = 2, .restituted_params = 0 },
        .{ .discriminant = Outcome.never_returned, .restituted_params = 0b11 },
    };
    const Branch = struct { value: u64 };
    const every: []const Branch = &.{ .{ .value = 0 }, .{ .value = 2 } };
    const first = every[0..1];
    try std.testing.expectEqualSlices(Outcome, outcomes[0..2], returnedOutcomes(&outcomes));
    for ([_]ParamMask{ 0b01, 0b11, 0 }, 0..) |held, value| try std.testing.expectEqual(held, heldAtValue(&outcomes, value));
    // The default arm runs for whichever returned variants no arm names.
    try std.testing.expectEqual(@as(ParamMask, 0), heldAtDefault(&outcomes, first));
    try std.testing.expectEqual(@as(ParamMask, 0b11), heldAtDefault(&outcomes, every));
    try std.testing.expectEqual(@as(ParamMask, 0b01), defaultOutcomeConflict(&outcomes, every[0..0]));

    // A procedure that returns every variant has no row for the others.
    const all = outcomes[0..2];
    try std.testing.expectEqualSlices(Outcome, all, returnedOutcomes(all));
    try std.testing.expectEqual(@as(ParamMask, 0), heldAtValue(all, 1));
    try std.testing.expectEqual(@as(ParamMask, 0), heldAtDefault(all, every));
}

test "return-condition spans expose their rows" {
    const sigs = [_]RcSig{.{ .ret_conditions = .{ .start = 1, .len = 1 } }};
    const rows = [_]RetCondition{
        .{ .field = RetCondition.whole_value, .params = 0b10 },
        .{ .field = 0, .params = 0b1 },
    };
    const table = SigTable{ .sigs = &sigs, .ret_conditions = &rows };
    const conditions = table.retConditionsOf(sigs[0]);
    try std.testing.expectEqual(@as(usize, 1), conditions.len);
    try std.testing.expectEqual(@as(u8, 0), conditions[0].field);
    try std.testing.expectEqual(@as(ParamMask, 1), conditions[0].params);
    try std.testing.expectEqual(@as(usize, 0), SigTable.all_owned.retConditionsOf(RcSig.all_owned).len);
}
