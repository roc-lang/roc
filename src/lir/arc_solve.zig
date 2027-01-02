//! ARC borrow inference over ownership-neutral LIR.
//!
//! Solving runs before RC statement emission and decides, for every
//! refcounted local, whether its binding is owned (it carries exactly one
//! ownership unit that emission must move or release) or borrowed (it is an
//! alias into another value and emits no RC statements at all), and for every
//! proc, its ownership signature: which refcounted parameter positions are
//! borrowed and whether the return borrows from parameters.
//!
//! A binding solves to borrowed when all of the following hold:
//!
//! - its single defining statement is borrow-capable: a payload read
//!   (`assign_ref` with `.field`/`.tag_payload`/`.tag_payload_struct`), a
//!   local alias (`.local`, `.list_reinterpret`, `.nominal`), a low-level op
//!   whose `RcEffect.result_borrows_args` names exactly one refcounted
//!   argument, a call whose return borrows its arguments, an aggregate with
//!   exactly one refcounted operand (a same-value alias of it for ownership),
//!   or an immortal value: an image literal, an aggregate with no refcounted
//!   operand, or a call whose borrowed return names no lender. A join
//!   parameter is borrow-capable when every definition that writes it is.
//! - no occurrence of the binding demands ownership: it is never an owned
//!   call-argument position, a consumed or retained low-level argument, an
//!   operand of an aggregate holding several refcounted operands, a capture
//!   operand, a rebinding `set_local` source, or an owned return
//! - each lender is itself borrowed or is an owned local bound exactly once
//!
//! A borrowed binding's anchors are the owned locals and borrowed parameters
//! its lender chains end at, possibly none for an immortal value and possibly
//! several for a join parameter or a call result: emission keeps each owned
//! anchor live past the binding's last use, and a borrowed parameter lives
//! for the whole call. A borrowed join parameter's owned anchors must be
//! bound outside its join, or it owns its unit (design.md "Borrows Beyond
//! One Lender").
//!
//! Signatures solve interprocedurally in two phases. Phase A uses exact
//! reverse dependencies to take parameter modes to a fixpoint with returns
//! pessimistically owned: parameters start borrowed and flip to owned when
//! any occurrence demands a unit, so every parameter bit is queued at most
//! once. Phase B then marks returns borrowed when every returned value is a
//! borrow whose anchors are borrowed parameters (or none at all), and
//! re-solves binding modes so callers may borrow such results. Same-SCC
//! tail calls retain their ordinary
//! mode constraints and record the exact borrowed caller parameter, if any,
//! whose entry lifetime contains each argument occurrence. Emission transfers
//! ownership only when that anchor is absent or owned in the current variant,
//! so frame replacement preserves external borrows without leaving cleanup
//! after the call. After signatures settle,
//! unique returns solve to a fixpoint with the born-unique analysis: a
//! proc's return is unique when every `ret` returns a born-unique value
//! surviving to the return with no other holder, and a direct-call result
//! of a unique-returning callee is itself a unique birth in its caller.
//!
//! Pinned signatures are ABI contracts and never solve: root procs, hosted
//! procs, erased-callable procs, bodyless procs, and procs whose address
//! escapes through a `proc_ref` literal or packed erased callable.
//!
//! Everything else stays owned, which is always sound. The solution is
//! ARC-stage-local and is dropped when insertion ends.

const std = @import("std");
const invariant = @import("base").invariant;
const builtin = @import("builtin");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const arc_sig = @import("arc_sig.zig");
const body_clone = @import("body_clone.zig");
const DeterministicAllocator = @import("base").DeterministicAllocator;
const task_executor = @import("base").post_check_task_executor;

const LIR = core.LIR;
const LirStore = core.LirStore;
const DynOps = core.DynOps;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

/// Errors that can occur while constructing the ARC solver's internal tables.
pub const SolveError = std.mem.Allocator.Error;

/// Debug-only count of exact per-resource outcome work rows, used to pin the
/// polynomial state domain in scaling tests.
pub var outcome_solver_iterations: u64 = 0;

/// Debug-only number of scratch entries initialized or scanned by restitution.
pub var outcome_scratch_entries: u64 = 0;

// Deterministic work accounting for solver tests; compiled out of production.
const UseOrder = @import("use_order.zig").UseOrder;
const UseAnswers = @import("use_order.zig").UseAnswers;
threadlocal var uniqueness_analysis_rounds: usize = 0;
/// Place members the dead-lender queries visit, counted for scaling tests.
threadlocal var dead_lender_members: usize = 0;

/// Exact work performed by uniqueness settlements, accumulated by the coordinator.
pub const UniquenessMetrics = struct {
    settlements: u64 = 0,
    components: u64 = 0,
    component_runs: u64 = 0,
    task_submitted: u64 = 0,
    task_committed: u64 = 0,
    /// Row-table tasks of the use-order topology built on the executor's lanes.
    topology_tasks_submitted: u64 = 0,
    topology_tasks_committed: u64 = 0,
    signature_waves: u64 = 0,
    signature_changes: u64 = 0,
    statement_visits: u64 = 0,
    local_visits: u64 = 0,

    pub fn add(self: *UniquenessMetrics, other: UniquenessMetrics) void {
        inline for (@typeInfo(UniquenessMetrics).@"struct".field_names) |field_name| {
            @field(self, field_name) +|= @field(other, field_name);
        }
    }
};

/// A null executor uses the identical component solver on the calling thread.
pub const UniquenessOptions = struct {
    /// Settle the uniqueness analysis. Off, every mutation retains its runtime check.
    prove: bool = true,
    /// Whether `solveWithOptions` settles uniqueness (against no takes) before
    /// it returns. A caller that settles once itself, against the takes it
    /// commits after the solve, turns this off; the solution still carries
    /// the structure a settlement needs.
    settle_in_solve: bool = true,
    executor: ?*const task_executor.Executor = null,
    metrics: ?*UniquenessMetrics = null,
};

const OptionalU32 = collections.OptionalU32;
const WriteFirstSlice = collections.WriteFirstSlice;

/// Presence-bit condition guarding a payload local whose storage may not be
/// initialized on every path into a join.
pub const MaybeUninitializedCondition = struct {
    /// Local containing the presence bitset word.
    local: LIR.LocalId,
    /// Bits that must all be set before the payload local is initialized.
    mask: u64,
};

/// Producer-authored join-body fact collected while the solver walks one
/// ownership-neutral procedure. ARC emission consumes these facts directly
/// when resolving jumps; it never rediscovers joins from the graph.
pub const JoinBody = struct {
    id: LIR.JoinPointId,
    body: LIR.CFStmtId,
    jump_count: u32 = 0,
};

/// Exact lifetime fact for one direct call to a callee in the same call-graph
/// SCC whose result is immediately returned by the caller. Each represented
/// argument either names the caller parameter whose borrowed entry lifetime
/// contains the recursive call, or has no such anchor and must transfer an
/// ownership unit before the caller frame can be replaced.
pub const TailCallLifetime = struct {
    stmt: LIR.CFStmtId,
    /// Before the group's carry ABI is known: a forwarding edge becomes a
    /// transfer when its callee needs the owner of the incoming bytes.
    frame_call: LIR.FrameCall = .ordinary,
    /// Each argument's anchoring parameter position, absent when the
    /// argument has no anchor.
    anchor_params: [arc_sig.tracked_param_count]collections.OptionalU8 = @splat(.none),
    /// The callee positions that hold a demand hole. The callee reads only
    /// the bytes it is passed there, never an allocation they name, so the
    /// caller may release the argument before its frame is replaced
    /// (design.md "Specialization By Demand").
    bytes_only_params: arc_sig.ParamMask = 0,

    comptime {
        std.debug.assert(arc_sig.tracked_param_count < std.math.maxInt(u8));
    }

    pub fn anchorParam(self: *const TailCallLifetime, position: usize) ?usize {
        if (position >= arc_sig.tracked_param_count) return null;
        return if (self.anchor_params[position].get()) |anchor| anchor else null;
    }

    /// Whether the callee may borrow the argument across the frame
    /// replacement: it reads no allocation the argument names, or a borrowed
    /// parameter of the caller keeps them live.
    pub fn argumentOutlivesScc(
        self: *const TailCallLifetime,
        position: usize,
        caller_sig: arc_sig.RcSig,
    ) bool {
        if (arc_sig.paramBit(position)) |bit| {
            if ((self.bytes_only_params & bit) != 0) return true;
        }
        const anchor = self.anchorParam(position) orelse return false;
        return caller_sig.paramMode(anchor) == .borrowed;
    }
};

/// Per-local binding-mode solution, liveness groups, and per-proc ownership
/// signatures. A group is one leader local together with every borrowed
/// local whose liveness anchors on it; emission keeps the leader's ownership
/// unit alive until the last use of any group member.
pub const Solution = struct {
    allocator: Allocator,
    /// Bit set => the local's binding is borrowed (including borrowed
    /// parameters, which anchor their own groups and live for the whole
    /// call).
    borrowed: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => this borrowed local is a direct-call result and therefore
    /// needs its own value-use liveness bit in emission.
    borrowed_call_result: std.bit_set.DynamicBitSetUnmanaged,
    /// Pure list descriptor aliases with no allocation-dependent uses.
    /// Their saved representation survives independently of the buffer.
    representation_alias: std.bit_set.DynamicBitSetUnmanaged,
    /// Concrete struct field reads yielding a closed list whose every use
    /// reads only its saved list descriptor representation.
    representation_list_field: std.bit_set.DynamicBitSetUnmanaged,
    /// Owned leader anchoring each local's liveness; the local itself when
    /// the binding is owned or is a borrowed parameter.
    leader: []u32,
    /// Source local of each pure same-value alias, absent for any other
    /// local.
    alias_source: []OptionalU32,
    /// Immediate lender of each solved-borrowed local: the local whose value
    /// it borrows through (its alias source, the container of its field or
    /// payload read, or the argument a borrowed call result borrows from),
    /// absent for owned bindings and borrowed parameters.
    borrow_source: []OptionalU32,
    /// The anchors beyond `leader` of each borrowed local whose borrow
    /// depends on several (design.md "Borrows Beyond One Lender"), as ranges
    /// of `extra_anchor_items`; absent for every other local.
    extra_anchors: std.AutoHashMapUnmanaged(u32, SourceRange) = .empty,
    extra_anchor_items: []LIR.LocalId = &.{},
    /// Bit set => a borrowed join parameter or several-lender call result
    /// reads through this local: one of its lenders, or a link of their
    /// lender chains down to the anchors. Take solving leaves such a local's
    /// value whole, so the merged borrow's anchors stay the solved ones.
    merge_lender: std.bit_set.DynamicBitSetUnmanaged = .{},
    /// Immediate lenders of borrowed merged borrows (`join_param` and
    /// `borrow_many`), as ranges of `merge_source_items`; absent for every
    /// other local.
    merge_sources: std.AutoHashMapUnmanaged(u32, SourceRange) = .empty,
    merge_source_items: []LIR.LocalId = &.{},
    /// Solved ownership signature per proc.
    sigs: []arc_sig.RcSig,
    /// Flat complete outcome rows referenced by `RcSig.outcomes`.
    outcomes: []arc_sig.Outcome,
    /// Optional outcome-conditioned calling convention available for each
    /// source proc. Base signatures remain unconditional; eligible direct
    /// call sites explicitly demand one of these spans and therefore select
    /// a separately emitted variant.
    available_outcome_spans: []arc_sig.OutcomeSpan,
    /// Entry-parameter units that escape through this exact return/jump
    /// boundary under a proved outcome, indexed by ownership-neutral stmt.
    restitution_params_by_stmt: []arc_sig.ParamMask,
    /// Parameter positions whose values can reach a consuming low-level
    /// runtime uniqueness check in this proc's ownership-neutral body.
    unique_seed_masks: []arc_sig.ParamMask,
    /// Same-SCC tail-call lifetime facts, partitioned by source proc. These
    /// preserve the exact SCC-entry lender for each represented argument so
    /// variants can re-evaluate the constraint under their demanded ABI.
    tail_call_offsets: []u32,
    tail_call_lens: []u32,
    tail_calls: []TailCallLifetime,
    /// Join-body facts per source proc.
    join_bodies: ProcRows(JoinBody),
    /// Compact join and jump-site indices assigned by the sole structural
    /// lift, indexed directly by ownership-neutral statement id and absent
    /// for every other statement.
    join_index_by_stmt: []OptionalU32,
    jump_target_join_index_by_stmt: []OptionalU32,
    jump_site_index_by_stmt: []OptionalU32,
    switch_count_by_proc: []u32,
    switch_index_by_stmt: []OptionalU32,
    /// Bit set => the local is a join parameter. Join parameters carry one
    /// unit into the join body at every jump; their releases belong to the
    /// body, so emission must not end their lifetime from use scans alone.
    join_param: std.bit_set.DynamicBitSetUnmanaged,
    /// Bindings for which the structural lift cannot name one definition.
    /// Their incoming transfers are statement facts, never local-wide aliases.
    multiple_definitions: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => the local is a join parameter whose initial value may be
    /// uninitialized. These locals are released only after an explicit
    /// initialized-payload refinement.
    maybe_uninitialized_join_param: std.bit_set.DynamicBitSetUnmanaged,
    /// Condition local for each maybe-uninitialized join parameter. Written
    /// for exactly the locals `maybe_uninitialized_join_param` marks and read
    /// only for them.
    maybe_uninitialized_condition: WriteFirstSlice(u32),
    /// Presence mask for each maybe-uninitialized join parameter, written and
    /// read like `maybe_uninitialized_condition`.
    maybe_uninitialized_condition_mask: WriteFirstSlice(u64),
    /// Bit set => the local may hold an allocation the host can also touch,
    /// so its RC statements need atomic count updates.
    visible: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => the local's value's outermost allocation provably has
    /// count 1 at the local's definition and no statement can add another
    /// holder afterward.
    unique: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => some occurrence can add another holder to the local's
    /// value (or consume it a second time). A parameter a variant's demand
    /// vector seeds born-unique stays unique through its body only when
    /// this bit is clear.
    unique_destroyed: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => the local's origin is a unique birth under the condition
    /// in `unique_conds`: fresh allocation, or carried by unit transfers
    /// from births and from the parameters the condition names.
    unique_born: std.bit_set.DynamicBitSetUnmanaged,
    /// For each born local, the tracked parameter positions of its proc that
    /// must be seeded born-unique for the birth to hold; zero for a birth
    /// that holds in every emission of the proc.
    unique_conds: []arc_sig.ParamMask,
    /// Flat conditional-return rows referenced by `RcSig.ret_conditions`.
    ret_conditions: []arc_sig.RetCondition,
    /// Flat borrowed read-slot rows and each procedure's span of them
    /// (`arc_read_slots.solve`, `SigTable.read_slot_spans`).
    read_slots: []arc_sig.ParamReadSlots = &.{},
    read_slot_spans: []arc_sig.ReadSlotSpan = &.{},
    /// Bit set => the proc's signature is pinned by ABI (roots, hosted,
    /// erased-callable, bodyless, and address-escaping procs) or for
    /// stability (`LIR.LirProcSpec.stable_signature`). Pinned procs are never
    /// mode-specialized.
    pinned: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => the proc is pinned only for stability: its body is this
    /// program's, so code compiled with the same body may still call its
    /// outcome variant (`outcomeSpanForCall`).
    stability_pinned: std.bit_set.DynamicBitSetUnmanaged = .{},
    /// Every statement reachable from each proc, in the structural
    /// depth-first order of `collectProcStatements`.
    proc_statements: FrozenProcRows(LIR.CFStmtId) = .{},
    /// Every erased frame's capture record.
    capture_records: std.ArrayList(CaptureRecord) = .empty,
    /// Store-shaped settlement inputs built by the first uniqueness
    /// settlement and reused by every later one on this solution. Null when
    /// the solve does not prove uniqueness.
    uniqueness_structure: ?*UniquenessStructure = null,

    pub fn deinit(self: *Solution) void {
        self.capture_records.deinit(self.allocator);
        self.borrowed.deinit(self.allocator);
        self.borrowed_call_result.deinit(self.allocator);
        self.representation_alias.deinit(self.allocator);
        self.representation_list_field.deinit(self.allocator);
        self.allocator.free(self.leader);
        self.allocator.free(self.alias_source);
        self.allocator.free(self.borrow_source);
        self.extra_anchors.deinit(self.allocator);
        self.allocator.free(self.extra_anchor_items);
        self.merge_lender.deinit(self.allocator);
        self.merge_sources.deinit(self.allocator);
        self.allocator.free(self.merge_source_items);
        self.allocator.free(self.sigs);
        self.allocator.free(self.outcomes);
        self.allocator.free(self.ret_conditions);
        self.allocator.free(self.read_slots);
        self.allocator.free(self.read_slot_spans);
        self.allocator.free(self.proc_statements.starts);
        self.allocator.free(self.proc_statements.items);
        self.allocator.free(self.available_outcome_spans);
        self.allocator.free(self.restitution_params_by_stmt);
        self.allocator.free(self.unique_seed_masks);
        self.allocator.free(self.tail_call_offsets);
        self.allocator.free(self.tail_call_lens);
        self.allocator.free(self.tail_calls);
        self.join_bodies.deinit(self.allocator);
        self.allocator.free(self.join_index_by_stmt);
        self.allocator.free(self.jump_target_join_index_by_stmt);
        self.allocator.free(self.jump_site_index_by_stmt);
        self.allocator.free(self.switch_count_by_proc);
        self.allocator.free(self.switch_index_by_stmt);
        self.join_param.deinit(self.allocator);
        self.multiple_definitions.deinit(self.allocator);
        self.maybe_uninitialized_join_param.deinit(self.allocator);
        self.maybe_uninitialized_condition.deinit(self.allocator);
        self.maybe_uninitialized_condition_mask.deinit(self.allocator);
        self.visible.deinit(self.allocator);
        self.unique.deinit(self.allocator);
        self.unique_destroyed.deinit(self.allocator);
        self.unique_born.deinit(self.allocator);
        self.allocator.free(self.unique_conds);
        self.pinned.deinit(self.allocator);
        self.stability_pinned.deinit(self.allocator);
        if (self.uniqueness_structure) |structure| structure.destroy();
    }

    pub fn isJoinParam(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.leader.len) return false;
        return self.join_param.isSet(index);
    }

    pub fn maybeUninitializedCondition(self: *const Solution, local: LIR.LocalId) ?MaybeUninitializedCondition {
        const index = @backingInt(local);
        if (index >= self.maybe_uninitialized_condition.len()) return null;
        if (!self.maybe_uninitialized_join_param.isSet(index)) return null;
        return .{ .local = @fromBackingInt(self.maybe_uninitialized_condition.get(index)), .mask = self.maybe_uninitialized_condition_mask.get(index) };
    }

    pub fn isBorrowed(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.leader.len) return false;
        return self.borrowed.isSet(index);
    }

    pub fn isBorrowedCallResult(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.leader.len) return false;
        return self.borrowed_call_result.isSet(index);
    }

    pub fn isRepresentationAlias(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        return index < self.representation_alias.capacity() and self.representation_alias.isSet(index);
    }

    pub fn isRepresentationListField(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        return index < self.representation_list_field.capacity() and self.representation_list_field.isSet(index);
    }

    /// The binding whose representation `local` copies: `local` itself when
    /// it is no representation alias, otherwise the first local down its
    /// chain of representation aliases that is not one. A representation
    /// alias holds the same bytes, including the same residual shell.
    pub fn representationSourceOf(self: *const Solution, local: LIR.LocalId) LIR.LocalId {
        var cursor = local;
        var steps: usize = 0;
        while (self.isRepresentationAlias(cursor)) {
            const source = self.alias_source[@backingInt(cursor)].get() orelse
                solveInvariant("ARC representation alias has no alias source");
            cursor = @fromBackingInt(@intCast(source));
            steps += 1;
            if (steps > self.alias_source.len) solveInvariant("ARC alias-source chain contained a cycle");
        }
        return cursor;
    }

    /// True when RC statements touching this local's value must use atomic
    /// count updates: the value may hold an allocation a host thread can
    /// also touch.
    pub fn isVisible(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.leader.len) return true;
        return self.visible.isSet(index);
    }

    /// True when the local's value was born with its outermost allocation at
    /// count 1 and no statement can add another holder, so a runtime
    /// uniqueness check that consumes this local's unit is redundant.
    pub fn isUnique(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.leader.len) return false;
        return self.unique.isSet(index);
    }

    /// True when the local's value is unique in an emission of its proc
    /// whose demand vector seeds the parameter positions in `seeds`
    /// born-unique: its birth holds under those seeds and nothing adds a
    /// holder.
    pub fn isUniqueUnder(self: *const Solution, local: LIR.LocalId, seeds: arc_sig.ParamMask) bool {
        const index = @backingInt(local);
        if (index >= self.leader.len) return false;
        if (!self.unique_born.isSet(index) or self.unique_destroyed.isSet(index)) return false;
        return (self.unique_conds[index] & ~seeds) == 0;
    }

    /// `isUniqueUnder` for the value a runtime uniqueness check reads through
    /// `local`. A borrowed pure same-value alias that is only ever read is a
    /// view: it holds no unit and has no origin of its own, and the count the
    /// check reads is that of the value it views. The claim therefore holds
    /// when the local owning the viewed unit is unique under `seeds` and no
    /// link of the borrowed alias chain down to it adds a holder.
    pub fn isUniqueThroughViewsUnder(self: *const Solution, local: LIR.LocalId, seeds: arc_sig.ParamMask) bool {
        var cursor = @backingInt(local);
        var steps: usize = 0;
        while (cursor < self.alias_source.len and
            self.isBorrowed(@fromBackingInt(@intCast(cursor))))
        {
            const source = self.alias_source[cursor].get() orelse break;
            if (cursor >= self.leader.len or self.unique_destroyed.isSet(cursor)) return false;
            cursor = source;
            steps += 1;
            if (steps > self.alias_source.len) solveInvariant("ARC alias-source chain contained a cycle");
        }
        return self.isUniqueUnder(@fromBackingInt(@intCast(cursor)), seeds);
    }

    /// True when the proc's signature is pinned by ABI and must never be
    /// weakened or specialized.
    pub fn isPinnedProc(self: *const Solution, proc: LIR.LirProcSpecId) bool {
        const index = @backingInt(proc);
        if (index >= self.pinned.capacity()) return true;
        return self.pinned.isSet(index);
    }

    /// Every statement reachable from `proc`'s body, in the structural
    /// depth-first order of `collectProcStatements`.
    pub fn procStatements(self: *const Solution, proc: LIR.LirProcSpecId) []const LIR.CFStmtId {
        return self.proc_statements.of(@backingInt(proc));
    }

    pub fn leaderOf(self: *const Solution, local: LIR.LocalId) LIR.LocalId {
        const index = @backingInt(local);
        if (index >= self.leader.len) return local;
        return @fromBackingInt(@intCast(self.leader[index]));
    }

    /// The anchors of a borrowed local beyond its leader: empty unless its
    /// borrow depends on several. Emission keeps each of them live until the
    /// local's last use, as it does the leader.
    pub fn extraAnchorsOf(self: *const Solution, local: LIR.LocalId) []const LIR.LocalId {
        if (self.extra_anchors.count() == 0) return &.{};
        const range = self.extra_anchors.get(@backingInt(local)) orelse return &.{};
        return self.extra_anchor_items[range.start..][0..range.len];
    }

    /// Whether the values of `a` and `b` may share an allocation through
    /// their anchors: their anchor sets intersect.
    pub fn anchorsIntersect(self: *const Solution, a: LIR.LocalId, b: LIR.LocalId) bool {
        const a_leader = self.leaderOf(a);
        const b_leader = self.leaderOf(b);
        if (a_leader == b_leader) return true;
        const a_extras = self.extraAnchorsOf(a);
        const b_extras = self.extraAnchorsOf(b);
        if (std.mem.findScalar(LIR.LocalId, b_extras, a_leader) != null) return true;
        for (a_extras) |anchor| {
            if (anchor == b_leader or std.mem.findScalar(LIR.LocalId, b_extras, anchor) != null) return true;
        }
        return false;
    }

    pub fn isMergeLender(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        return index < self.merge_lender.capacity() and self.merge_lender.isSet(index);
    }

    /// Local whose ownership unit can be moved by an occurrence of `local`.
    /// Borrowed pure same-value aliases move their source's unit. Owned pure
    /// aliases already have their own retained unit, and field/payload borrows
    /// are not the same value as their liveness leader.
    pub fn unitLocalOf(self: *const Solution, local: LIR.LocalId) LIR.LocalId {
        var cursor = @backingInt(local);
        var steps: usize = 0;
        // Every owned binding has an independent unit, even when its value
        // came from another local. Only borrowed links forward that unit.
        while (cursor < self.alias_source.len and
            self.isBorrowed(@fromBackingInt(@intCast(cursor))))
        {
            cursor = self.alias_source[cursor].get() orelse break;
            steps += 1;
            if (steps > self.alias_source.len) solveInvariant("ARC alias-source chain contained a cycle");
        }
        return @fromBackingInt(@intCast(cursor));
    }

    /// The first local of `local`'s chain of pure same-value aliases: the
    /// binding every alias in the chain names the value of.
    pub fn aliasRootOf(self: *const Solution, local: LIR.LocalId) LIR.LocalId {
        var cursor = @backingInt(local);
        var steps: usize = 0;
        while (cursor < self.alias_source.len) {
            cursor = self.alias_source[cursor].get() orelse break;
            steps += 1;
            if (steps > self.alias_source.len) solveInvariant("ARC alias-source chain contained a cycle");
        }
        return @fromBackingInt(@intCast(cursor));
    }

    /// The local a solved-borrowed local borrows its value through, or null
    /// for owned bindings and borrowed parameters.
    pub fn borrowFacts(self: *const Solution) BorrowFacts {
        return .{ .borrowed = &self.borrowed, .leaders = self.leader };
    }

    pub fn borrowSourceOf(self: *const Solution, local: LIR.LocalId) ?LIR.LocalId {
        const index = @backingInt(local);
        if (index >= self.borrow_source.len) return null;
        const source = self.borrow_source[index].get() orelse return null;
        return @fromBackingInt(source);
    }

    pub fn mergeSourcesOf(self: *const Solution, local: LIR.LocalId) []const LIR.LocalId {
        const range = self.merge_sources.get(@backingInt(local)) orelse return &.{};
        return self.merge_source_items[range.start..][0..range.len];
    }

    /// Adopts the reads dismantle materialized as local aliases of their
    /// committed representative (`alias` -> `representative`), so the borrow
    /// facts describe the rewritten store: a borrowed alias borrows through
    /// its representative as a pure same-value alias and joins the
    /// representative's liveness group, and so does every borrow anchored
    /// through it. A borrowed local always shares its lender's leader, so
    /// only the groups an alias leaves are re-resolved, and only when some
    /// alias changes group.
    pub fn adoptProjectionAliases(
        self: *Solution,
        allocator: Allocator,
        aliases: *const collections.DenseMap(LIR.LocalId, LIR.LocalId),
    ) Allocator.Error!void {
        var left_groups: std.ArrayList(u32) = .empty;
        defer left_groups.deinit(allocator);
        var iter = aliases.constIterator();
        while (iter.next()) |entry| {
            const alias = @backingInt(entry.key_ptr.*);
            const representative = @backingInt(entry.value_ptr.*);
            if (!self.borrowed.isSet(alias) or self.representation_alias.isSet(alias) or self.representation_list_field.isSet(alias)) continue;
            self.borrow_source[alias] = .some(representative);
            self.alias_source[alias] = .some(representative);
            if (self.leader[alias] != self.leader[representative]) try left_groups.append(allocator, self.leader[alias]);
        }
        try self.reresolveLeftGroups(allocator, left_groups.items);
        if (builtin.mode == .debug) {
            var check = aliases.constIterator();
            while (check.next()) |entry| {
                const alias = @backingInt(entry.key_ptr.*);
                if (self.borrow_source[alias] == .none) continue;
                if (self.leader[alias] != self.leader[@backingInt(entry.value_ptr.*)]) {
                    solveInvariant("ARC materialized alias left its representative's liveness group");
                }
            }
        }
    }

    /// Adopts the bindings dismantle solved as takes while their binding is
    /// borrowed: a held view, a held tag-union field read, or a projected
    /// container that receives its root's unit. In the emissions its take
    /// applies to, such a binding holds a unit of its own, so it leads a
    /// liveness group of its own, together with every borrow anchored
    /// through it, and its container's group dies at the container's own
    /// last use. In the other emissions the binding holds nothing and its
    /// container is a borrowed parameter, which no release waits for, so one
    /// grouping serves every emission. The binding keeps its borrow source:
    /// the ownership-place query still follows it to the nearest binding the
    /// current emission makes owned.
    pub fn adoptHeldBindings(self: *Solution, allocator: Allocator, held: []const LIR.LocalId) Allocator.Error!void {
        var left_groups: std.ArrayList(u32) = .empty;
        defer left_groups.deinit(allocator);
        for (held) |local| {
            const index = @backingInt(local);
            if (!self.borrowed.isSet(index) or self.leader[index] == index) continue;
            // Take solving keeps every merge lender whole.
            if (builtin.mode == .debug and self.isMergeLender(local)) solveInvariant("ARC held a binding a merged borrow reads through");
            try left_groups.append(allocator, self.leader[index]);
            self.leader[index] = index;
        }
        try self.reresolveLeftGroups(allocator, left_groups.items);
    }

    /// Binds each dynamic capture record that borrows its owner, and each
    /// dynamic captured value that borrows its record, as a view of the bytes
    /// it borrows rather than a copy of them in the frame. A borrow keeps its
    /// record's bytes in place: the record is bound once, in the callable's
    /// allocation, whose owner outlives the borrow, or in the frame.
    ///
    /// An erased worker's signature is pinned, so it has no variant that
    /// could own one of these locals. Runs once `adoptHeldBindings` has
    /// settled which bindings hold a unit of their own.
    pub fn viewBorrowedCaptures(self: *const Solution, store: *LirStore) void {
        for (self.capture_records.items) |capture| {
            if (store.localDyn(capture.record) == null) continue;
            if (!self.isPinnedProc(capture.proc)) solveInvariant("ARC solved an erased worker without pinning its signature");
            if (self.borrowsLender(capture.record)) store.getLocalPtr(capture.record).dyn_storage = .view;
            for (self.procStatements(capture.proc)) |stmt| switch (store.getCFStmt(stmt)) {
                .assign_ref => |assign| {
                    if (assign.op.kind != .field or assign.op.source != capture.record) continue;
                    if (store.localDyn(assign.target) == null or !self.borrowsLender(assign.target)) continue;
                    store.getLocalPtr(assign.target).dyn_storage = .view;
                },
                .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
            };
        }
    }

    /// Whether `local`, bound by one statement, holds no unit of its own
    /// anywhere: another local's unit keeps its value alive.
    fn borrowsLender(self: *const Solution, local: LIR.LocalId) bool {
        const index = @backingInt(local);
        return self.borrowed.isSet(index) and self.leader[index] != index and !self.multiple_definitions.isSet(index);
    }

    /// Owns parameter positions of a solved signature after the solve:
    /// positions taken totally, or beneficial positions committed owned by
    /// the producer of an exported worker. Callers retain any argument they
    /// keep under the resulting ABI. The binding stays solved borrowed; emission
    /// overrides it to owned exactly as a demanded variant does.
    pub fn ownParams(self: *Solution, proc: LIR.LirProcSpecId, mask: arc_sig.ParamMask) void {
        const index = @backingInt(proc);
        if (index >= self.sigs.len) solveInvariant("ARC owned a parameter of a procedure without a solved signature");
        self.sigs[index].borrowed_params &= ~mask;
        self.sigs[index].read_only_params &= ~mask;
    }

    /// Re-resolves the leader of every member of the groups in `left_groups`
    /// through its lender chain; the groups' anchors keep their own leaders.
    fn reresolveLeftGroups(self: *Solution, allocator: Allocator, left_groups: []const u32) Allocator.Error!void {
        if (left_groups.len == 0) return;

        const local_count = self.leader.len;
        var left = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer left.deinit(allocator);
        for (left_groups) |leader| left.set(leader);
        var pending = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer pending.deinit(allocator);
        for (self.leader, 0..) |leader, index| {
            if (left.isSet(leader) and self.borrow_source[index] != .none) pending.set(index);
        }
        if (builtin.mode == .debug) {
            var pending_check = pending.iterator(.{});
            while (pending_check.next()) |index| {
                if (self.extra_anchors.contains(@intCast(index))) solveInvariant("ARC re-resolved the leader of a borrow with several anchors");
            }
        }
        var chain: std.ArrayList(u32) = .empty;
        defer chain.deinit(allocator);
        var pending_iter = pending.iterator(.{});
        while (pending_iter.next()) |start| {
            if (!pending.isSet(start)) continue;
            chain.clearRetainingCapacity();
            var cursor: u32 = @intCast(start);
            while (pending.isSet(cursor)) {
                if (chain.items.len > local_count) solveInvariant("ARC borrow-source chain contained a cycle");
                try chain.append(allocator, cursor);
                cursor = self.borrow_source[cursor].get().?;
            }
            const leader = self.leader[cursor];
            for (chain.items) |link| {
                self.leader[link] = leader;
                pending.unset(link);
            }
        }
    }

    pub fn sigTable(self: *const Solution) arc_sig.SigTable {
        return .{ .sigs = self.sigs, .outcomes = self.outcomes, .ret_conditions = self.ret_conditions, .read_slots = self.read_slots, .read_slot_spans = self.read_slot_spans };
    }

    pub fn sigOf(self: *const Solution, proc: LIR.LirProcSpecId) arc_sig.RcSig {
        return self.sigTable().get(proc);
    }

    /// The outcome span a call from `caller` to `callee` may demand. A stable
    /// procedure's outcome rows follow its current body, which code without
    /// a code key does not change with, so only a caller with one may demand
    /// them. A call within the callee's emission unit may demand them, and
    /// so may every call of a procedure whose object publishes its outcome
    /// variant (`publishesOutcomeVariant`).
    pub fn outcomeSpanForCall(self: *const Solution, store: *const LirStore, caller: LIR.LirProcSpecId, callee: LIR.LirProcSpecId) arc_sig.OutcomeSpan {
        const index = @backingInt(callee);
        if (index < self.stability_pinned.capacity() and self.stability_pinned.isSet(index) and store.getProcSpecImmediate(caller).code_key == null) return .empty;
        if (!sharesEmissionUnit(store, caller, callee) and !self.publishesOutcomeVariant(store, callee)) return .empty;
        return self.availableOutcomeSpanOf(callee);
    }

    /// Whether a call from any emission unit may demand `proc`'s
    /// outcome-restitution variant (design.md "Outcome-Conditioned Argument
    /// Restitution", published outcome variants): a publishing worker
    /// (`LIR.LirProcSpec.module_worker`) this program emits whose solved
    /// capability is nonempty and whose signature nothing pins, or an
    /// external procedure whose object published one
    /// (`LIR.LirProcSpec.rc_outcomes`).
    pub fn publishesOutcomeVariant(self: *const Solution, store: *const LirStore, proc: LIR.LirProcSpecId) bool {
        if (self.availableOutcomeSpanOf(proc).isEmpty()) return false;
        const spec = store.getProcSpec(proc);
        return spec.external or (spec.module_worker and !self.isPinnedProc(proc));
    }

    pub fn availableOutcomeSpanOf(self: *const Solution, proc: LIR.LirProcSpecId) arc_sig.OutcomeSpan {
        const index = @backingInt(proc);
        if (index >= self.available_outcome_spans.len) return .empty;
        return self.available_outcome_spans[index];
    }

    pub fn uniqueSeedMaskOf(self: *const Solution, proc: LIR.LirProcSpecId) arc_sig.ParamMask {
        const index = @backingInt(proc);
        if (index >= self.unique_seed_masks.len) solveInvariant("ARC uniqueness-seed lookup exceeded the solved proc table");
        return self.unique_seed_masks[index];
    }

    pub fn restitutionParamsAt(self: *const Solution, stmt: LIR.CFStmtId) arc_sig.ParamMask {
        const index = @backingInt(stmt);
        if (index >= self.restitution_params_by_stmt.len) return 0;
        return self.restitution_params_by_stmt[index];
    }

    pub fn tailCallsOf(self: *const Solution, proc: LIR.LirProcSpecId) []const TailCallLifetime {
        const index = @backingInt(proc);
        if (index >= self.tail_call_offsets.len) return &.{};
        const offset = self.tail_call_offsets[index];
        const len = self.tail_call_lens[index];
        return self.tail_calls[offset..][0..len];
    }

    pub fn tailCallAt(self: *const Solution, proc: LIR.LirProcSpecId, stmt: LIR.CFStmtId) ?*const TailCallLifetime {
        const tail_calls = self.tailCallsOf(proc);
        const stmt_index = @backingInt(stmt);
        var left: usize = 0;
        var right = tail_calls.len;
        while (left < right) {
            const middle = left + (right - left) / 2;
            const middle_index = @backingInt(tail_calls[middle].stmt);
            if (middle_index < stmt_index) {
                left = middle + 1;
            } else if (middle_index > stmt_index) {
                right = middle;
            } else {
                return &tail_calls[middle];
            }
        }
        return null;
    }

    pub fn joinBodiesOf(self: *const Solution, proc: LIR.LirProcSpecId) []const JoinBody {
        const index = @backingInt(proc);
        if (index >= self.join_bodies.procCount()) return &.{};
        return self.join_bodies.of(index);
    }

    pub fn joinIndexOfStmt(self: *const Solution, stmt: LIR.CFStmtId) u32 {
        const index = @backingInt(stmt);
        if (index >= self.join_index_by_stmt.len) solveInvariant("ARC statement did not have a lifted join index");
        return self.join_index_by_stmt[index].get() orelse solveInvariant("ARC statement did not have a lifted join index");
    }

    pub fn jumpSiteIndexOf(self: *const Solution, stmt: LIR.CFStmtId) u32 {
        const index = @backingInt(stmt);
        if (index >= self.jump_site_index_by_stmt.len) solveInvariant("ARC jump did not have a lifted contribution index");
        return self.jump_site_index_by_stmt[index].get() orelse solveInvariant("ARC jump did not have a lifted contribution index");
    }

    pub fn jumpTargetJoinIndexOf(self: *const Solution, stmt: LIR.CFStmtId) u32 {
        const index = @backingInt(stmt);
        if (index >= self.jump_target_join_index_by_stmt.len) solveInvariant("ARC jump did not have a lifted target-join index");
        return self.jump_target_join_index_by_stmt[index].get() orelse solveInvariant("ARC jump did not have a lifted target-join index");
    }

    pub fn switchCountOf(self: *const Solution, proc: LIR.LirProcSpecId) u32 {
        const index = @backingInt(proc);
        if (index >= self.switch_count_by_proc.len) solveInvariant("ARC requested switch count for an unknown source procedure");
        return self.switch_count_by_proc[index];
    }

    pub fn switchIndexOfStmt(self: *const Solution, stmt: LIR.CFStmtId) u32 {
        const index = @backingInt(stmt);
        if (index >= self.switch_index_by_stmt.len) solveInvariant("ARC continuation switch did not have a lifted compact index");
        return self.switch_index_by_stmt[index].get() orelse solveInvariant("ARC continuation switch did not have a lifted compact index");
    }
};

const DefKind = union(enum) {
    none,
    multi,
    fresh,
    borrow_capable: u32,
    /// A value with no lender: an image literal, an aggregate holding no
    /// refcounted operand, or the result of a call whose borrowed return
    /// names no lender. It borrows with no anchor unless demanded.
    immortal,
    /// A call result that borrows from several arguments:
    /// `Solver.many_sources[start..][0..len]`.
    borrow_many: SourceRange,

    /// Whether the kind binds its local exactly once, so an owned local of
    /// this kind can anchor borrows.
    fn boundOnce(self: DefKind) bool {
        return switch (self) {
            .fresh, .borrow_capable, .immortal, .borrow_many => true,
            .none, .multi => false,
        };
    }
};

const SourceRange = struct { start: u32, len: u32 };

/// One definition of a join parameter: the kind of value the defining
/// statement writes into it. `call` names the `Solver.unique_calls` row of a
/// direct call that writes it, whose kind depends on the solved return mode.
const JoinDef = struct {
    param: u32,
    kind: DefKind,
    call: OptionalU32 = .none,
};

/// Classify committed representations once, in local order. Constructors and
/// aliases preserve the RC shape already committed in layouts, so
/// classification requires no value-flow solve. Certification independently
/// classifies the final store.
pub fn computeLocalContainsRefcounted(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) SolveError![]bool {
    const local_count = store.localCount();
    const contains = try allocator.alloc(bool, local_count);
    errdefer allocator.free(contains);
    for (0..local_count) |index| {
        const local_id: LIR.LocalId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const local = store.getLocal(local_id);
        contains[index] = layouts.layoutIsCounted(local.layout_idx);
    }

    return contains;
}

/// A field read that yields no refcounted data, out of a concrete struct,
/// copies bytes of the struct's inline representation only. Like a
/// representation-only low-level operand, it needs neither the struct's
/// units nor those of the place the struct borrows from. The certifier
/// admits the same reads (`isInlineProductRepresentation`). A dynamic
/// product's field reads stay ordinary reads: releasing the product reads
/// its descriptor local, so its release may not move above that binding.
pub fn readsOnlyInlineRepresentation(store: *const LirStore, layouts: *const layout_mod.Store, op: LIR.RefOp, target: LIR.LocalId) bool {
    if (op.kind != .field) return false;
    if (layouts.layoutContainsRefcounted(layouts.getLayout(store.getLocal(target).layout_idx))) return false;
    return layouts.getLayout(store.getLocal(op.source).layout_idx).tag == .struct_;
}

/// Whether each local can lead to a counted allocation: it holds one, or it is
/// the address of memory that does. Host visibility flows through exactly
/// these; an address itself is never counted.
fn computeLocalCarriesRefcounted(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
) SolveError![]bool {
    const carries = try allocator.alloc(bool, store.localCount());
    errdefer allocator.free(carries);
    for (carries, 0..) |*carried, index| {
        const held = layouts.getLayout(store.getLocal(@fromBackingInt(@intCast(index))).layout_idx);
        const pointee = if (held.tag == .ptr) layouts.getLayout(held.getIdx()) else held;
        carried.* = layouts.layoutContainsRefcounted(pointee) and !layouts.layoutHoldsHole(store.getLocal(@fromBackingInt(@intCast(index))).layout_idx);
    }
    return carries;
}

/// Dense module-wide domain of locals that participate in ARC equations.
/// The producer-provided `rc_local` table is the exact membership rule; the
/// reverse table expands the final solution to LocalId-indexed consumer data
/// once, after every fixed point has settled.
const ArcLocalDomain = struct {
    /// ARC index of each local, absent for a local outside the domain.
    local_to_arc: []OptionalU32,
    arc_to_local: []u32,

    fn init(allocator: Allocator, rc_local: []const bool) SolveError!ArcLocalDomain {
        var count: usize = 0;
        for (rc_local) |is_rc| count += @intFromBool(is_rc);
        const arc_to_local = try allocator.alloc(u32, count);
        errdefer allocator.free(arc_to_local);

        // One sweep writes every row, so the column needs no fill.
        var local_to_arc = try WriteFirstSlice(OptionalU32).init(allocator, rc_local.len);
        errdefer local_to_arc.deinit(allocator);
        var next: u32 = 0;
        for (rc_local, 0..) |is_rc, local_index| {
            if (!is_rc) {
                local_to_arc.set(local_index, .none);
                continue;
            }
            local_to_arc.set(local_index, .some(next));
            arc_to_local[next] = @intCast(local_index);
            next += 1;
        }
        return .{ .local_to_arc = local_to_arc.finish(allocator), .arc_to_local = arc_to_local };
    }

    fn deinit(self: *ArcLocalDomain, allocator: Allocator) void {
        allocator.free(self.local_to_arc);
        allocator.free(self.arc_to_local);
    }

    fn indexOf(self: *const ArcLocalDomain, local: LIR.LocalId) ?u32 {
        const local_index = @backingInt(local);
        if (local_index >= self.local_to_arc.len) return null;
        return self.local_to_arc[local_index].get();
    }

    fn indexOfRaw(self: *const ArcLocalDomain, local_index: u32) ?u32 {
        if (local_index >= self.local_to_arc.len) return null;
        return self.local_to_arc[local_index].get();
    }

    fn localAt(self: *const ArcLocalDomain, arc_index: u32) u32 {
        if (arc_index >= self.arc_to_local.len) solveInvariant("ARC-local index exceeded its explicit domain");
        return self.arc_to_local[arc_index];
    }
};

const DirectCallFact = struct {
    caller: u32,
    stmt: LIR.CFStmtId,
    callee: LIR.LirProcSpecId,
    args: LIR.LocalSpan,
    target: LIR.LocalId,
    tail: bool,
};

/// One structurally distinct direct-call statement. A neutral LIR body can
/// back more than one proc spec, so caller-sensitive call-graph facts live in
/// `DirectCallFact` while definition and occurrence facts are counted once
/// here, exactly like every other shared statement fact.
const UniqueCallFact = struct {
    callee: LIR.LirProcSpecId,
    args: LIR.LocalSpan,
    target: LIR.LocalId,
    stmt: LIR.CFStmtId,
};

const OwnershipFlow = struct { target: LIR.LocalId, source: LIR.LocalId };

/// One operation at `stmt` of procedure `proc` whose result borrows its
/// input `flow.source` unless demanded, and takes that input's unit when
/// demanded.
const LenderBorrow = struct {
    flow: OwnershipFlow,
    stmt: LIR.CFStmtId,
    proc: u32,
};

/// One operand `local` that the operation at `stmt` of procedure `proc`
/// consumes, or consumes once `result` is demanded, and may check at runtime
/// to mutate in place.
const CheckedConsume = struct {
    local: LIR.LocalId,
    stmt: LIR.CFStmtId,
    proc: u32,
    /// The result whose demand makes the operation consume `local`, for an
    /// operation that otherwise runs as its borrowing variant (a slice
    /// borrows its list until its result is owned).
    result: ?LIR.LocalId = null,

    fn consumes(self: CheckedConsume, solver: *const Solver) bool {
        const result = self.result orelse return true;
        // The result shares its operand's allocation, so it is tracked
        // whenever the operand is.
        return solver.demand[solver.domain.indexOf(result).?];
    }
};

/// One erased frame's capture record, the reuse argument owning the
/// allocation it is loaded from, and the procedure loading it.
const CaptureRecord = struct { record: LIR.LocalId, owner: LIR.LocalId, proc: LIR.LirProcSpecId };

const BindingFact = union(enum) {
    fresh: LIR.LocalId,
    multi: LIR.LocalId,
    borrow: struct { target: LIR.LocalId, source: LIR.LocalId },
    alias: OwnershipFlow,
    /// A `set_local` write of `source` into the join parameter `target`. The
    /// parameter borrows the value when nothing demands it, and a demand on
    /// it is a demand on the value, as on a same-value alias.
    join_write: OwnershipFlow,
    demand: LIR.LocalId,
    /// An owned result selects the consuming primitive, so its input must
    /// supply a unit. This is ownership flow, not same-value aliasing.
    consuming_result: OwnershipFlow,
    /// The only payload of a dynamic tag union's active variant, read as an
    /// ownership-complete projection: it holds every refcounted byte of the
    /// union on that path, so an ownership demand on it is a demand on the
    /// union's unit, as on a same-value alias.
    complete_projection: OwnershipFlow,
    /// An image literal or an aggregate with no refcounted operand.
    immortal: LIR.LocalId,
    /// An aggregate with exactly one refcounted operand holds exactly that
    /// operand's ownership, so a demand on it is a demand on the operand.
    aggregate_unit: OwnershipFlow,
    /// The result of the direct call in `Solver.unique_calls[call]`, owned
    /// until return modes settle.
    call_result: struct { target: LIR.LocalId, call: u32 },
};

const VisibilityFact = union(enum) {
    link: struct { a: LIR.LocalId, b: LIR.LocalId },
    seed: LIR.LocalId,
};

const UniqueFact = union(enum) {
    /// A pure same-value alias definition at `stmt`.
    alias: struct { target: LIR.LocalId, source: LIR.LocalId, stmt: LIR.CFStmtId },
    join_target: LIR.LocalId,
    /// `set target := source` on an edge into a join, at `stmt`.
    join_incoming: struct { target: LIR.LocalId, source: LIR.LocalId, stmt: LIR.CFStmtId },
    /// A consuming use of `local` at `stmt`.
    consume: struct { local: LIR.LocalId, stmt: LIR.CFStmtId },
    destroy: LIR.LocalId,
    read: LIR.LocalId,
    /// A `.field` read out of a concrete struct yielding a closed list:
    /// records a read of `source` iff `target` has allocation-dependent uses.
    field_repr: struct { target: LIR.LocalId, source: LIR.LocalId },
};

const UniqueJoinIncoming = struct {
    target: u32,
    source: u32,
};

/// One pure same-value alias definition, resolved after the statement scan.
const AliasDef = struct {
    target: u32,
    source: u32,
    stmt: u32,
};

const ParamUseFact = struct {
    key: u32,
    argument: u32,
    /// Whether the call may select an ownership variant of its callee.
    selects_variant: bool,
};

const PendingJump = struct {
    proc: u32,
    stmt: LIR.CFStmtId,
    target: LIR.JoinPointId,
};

/// Rows appended procedure by procedure into one shared list: procedure `p`
/// owns `items[starts[p]..starts[p + 1]]`. Procedures open in ascending order,
/// and each row is appended while its procedure is the open one.
fn ProcRows(comptime T: type) type {
    return struct {
        const Self = @This();

        starts: std.ArrayList(u32) = .empty,
        items: std.ArrayList(T) = .empty,

        fn deinit(self: *Self, allocator: Allocator) void {
            self.starts.deinit(allocator);
            self.items.deinit(allocator);
        }

        /// Opens the next procedure's rows; earlier procedures are closed.
        fn open(self: *Self, allocator: Allocator) Allocator.Error!void {
            try self.starts.append(allocator, try rowCount(self.items.items.len));
        }

        /// Closes the last procedure after every procedure has opened.
        fn close(self: *Self, allocator: Allocator) Allocator.Error!void {
            try self.open(allocator);
        }

        fn append(self: *Self, allocator: Allocator, row: T) Allocator.Error!void {
            if (self.starts.items.len == 0) solveInvariant("ARC appended a procedure row before opening a procedure");
            try self.items.append(allocator, row);
        }

        /// Rows already appended for the open procedure.
        fn openRows(self: *Self) []T {
            return self.items.items[self.starts.items[self.starts.items.len - 1]..];
        }

        fn procCount(self: *const Self) usize {
            return self.starts.items.len -| 1;
        }

        fn of(self: *const Self, proc: usize) []const T {
            return self.items.items[self.starts.items[proc]..self.starts.items[proc + 1]];
        }

        fn ofMut(self: *Self, proc: usize) []T {
            return self.items.items[self.starts.items[proc]..self.starts.items[proc + 1]];
        }

        fn rowCount(len: usize) Allocator.Error!u32 {
            return std.math.cast(u32, len) orelse error.OutOfMemory;
        }
    };
}

/// Frozen per-procedure rows: procedure `p` owns `items[starts[p]..starts[p + 1]]`.
fn FrozenProcRows(comptime T: type) type {
    return struct {
        starts: []const u32 = &.{},
        items: []const T = &.{},

        fn of(self: @This(), proc: usize) []const T {
            return self.items[self.starts[proc]..self.starts[proc + 1]];
        }
    };
}

const Solver = struct {
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    consume_dead_boxes: bool,
    /// Run the host-visibility analysis. Off, every local is visible.
    thread_confined_rc: bool,
    domain: *const ArcLocalDomain,
    /// The locals host visibility flows through. Empty without thread-confined
    /// counts, whose solve records no visibility fact.
    carriers: *const ArcLocalDomain,
    sigs: []arc_sig.RcSig,
    pinned: std.bit_set.DynamicBitSetUnmanaged,
    stability_pinned: std.bit_set.DynamicBitSetUnmanaged,
    /// Call-graph SCC id per proc, for the tail-call rule.
    scc: []u32,
    defs: []DefKind,
    /// Ownership demands per local. Ordinary returned borrows pay a retain
    /// when the return signature is owned; allocation-transferring primitive
    /// results instead demand their input units so unique capacity survives.
    demand: []bool,
    /// Source local of each pure same-value alias (`.local`,
    /// `.list_reinterpret`, `.nominal`), absent otherwise. A demand on an alias
    /// is a demand on its source: the consuming occurrence takes the chain's
    /// single unit, so the whole chain must be owned for the unit to move
    /// through instead of paying a retain/release pair.
    alias_source: []OptionalU32,
    /// Parameter position per local when the local is a proc parameter
    /// (positions beyond the signature mask are recorded as owned-only).
    /// Written with `param_proc` and read only where that is present.
    param_position: WriteFirstSlice(u32),
    /// Proc owning each parameter local, absent for any other local.
    param_proc: []OptionalU32,
    /// Join parameters discovered during collection.
    join_param: std.bit_set.DynamicBitSetUnmanaged,
    maybe_uninitialized_join_param: std.bit_set.DynamicBitSetUnmanaged,
    /// Written for exactly the locals `maybe_uninitialized_join_param`
    /// marks and read only for them.
    maybe_uninitialized_condition: WriteFirstSlice(u32),
    /// Every reachable operand an operation consumes and may check at
    /// runtime to mutate in place (`RcEffect.may_runtime_uniqueness_check_args`
    /// within `consume_args`; a count query only reads), once per procedure
    /// the statement is reachable from.
    checked_consumes: std.ArrayList(CheckedConsume),
    /// Bit set => the local is the borrowed result of an operation that
    /// points into its lender's payload without sharing the lender's outer
    /// allocation (`result_borrows_args` without `result_shares_args`): an
    /// item of a list, the payload of a box. Owning it retains that
    /// component, never the lender's own allocation.
    component_borrow: std.bit_set.DynamicBitSetUnmanaged,
    maybe_uninitialized_condition_mask: WriteFirstSlice(u64),
    /// Exact reverse dependencies from one callee parameter position to the
    /// caller argument locals whose ownership demand changes when that
    /// position flips from borrowed to owned.
    param_uses: std.ArrayList(ParamUseFact),
    /// Static ARC facts projected during the sole reachable-statement lift.
    /// Later analyses consume these typed facts without decoding LIR again.
    binding_facts: std.ArrayList(BindingFact),
    /// Every reachable operation whose result may borrow its one input or own
    /// it at no extra cost: an operation whose owned result consumes its
    /// input (`list_sublist`) and a single-unit aggregate. Each carries the
    /// procedure it was lifted from, so the dead-lender transfer can ask
    /// what its lender does afterwards.
    lender_borrows: std.ArrayList(LenderBorrow),
    /// Every reachable operation that builds a single-unit aggregate from its
    /// operand or writes a value into a join parameter: the definitions
    /// through which a merged borrow takes a unit when it is demanded.
    merged_defs: std.ArrayList(LenderBorrow),
    /// Every erased frame's capture record. The record borrows its owner
    /// while nothing consumes it or a value read through it, and is otherwise
    /// acquired as an owned container of its own (`erased_capture_take`).
    capture_records: std.ArrayList(CaptureRecord),
    visibility_facts: std.ArrayList(VisibilityFact),
    unique_facts: std.ArrayList(UniqueFact),
    address_taken: std.bit_set.DynamicBitSetUnmanaged,
    /// Reachable returned locals and joins, partitioned by source proc.
    /// This is the sole structural walk of the ownership-neutral CFG. Every
    /// analysis below projects its exact facts from this shared inventory.
    proc_stmts: ProcRows(LIR.CFStmtId),
    proc_returns: ProcRows(u32),
    proc_join_bodies: ProcRows(JoinBody),
    join_index_by_stmt: []OptionalU32,
    jump_target_join_index_by_stmt: []OptionalU32,
    jump_site_index_by_stmt: []OptionalU32,
    switch_count_by_proc: []u32,
    switch_index_by_stmt: []OptionalU32,
    pending_jumps: std.ArrayList(PendingJump),
    /// Reachable direct calls, retained for the return-mode binding update
    /// and unique-return dependency solve.
    direct_calls: std.ArrayList(DirectCallFact),
    unique_calls: std.ArrayList(UniqueCallFact),
    stack: std.ArrayList(LIR.CFStmtId),
    /// Every definition of every unit-carrying join parameter, grouped by
    /// parameter through `join_def_offsets` once collection ends.
    join_defs: std.ArrayList(JoinDef) = .empty,
    join_def_offsets: []u32 = &.{},
    /// Lender lists of `DefKind.borrow_many` definitions.
    many_sources: std.ArrayList(u32) = .empty,
    /// The statement binding each ARC local: its first definition, or for a
    /// join parameter the join that binds it for the body, wherever its
    /// entry value is written. A parameter several joins bind lists the
    /// others in `extra_param_joins`.
    def_stmt: []OptionalU32 = &.{},
    extra_param_joins: std.AutoHashMapUnmanaged(u32, std.ArrayList(u32)) = .empty,
    /// The innermost join whose body or remainder holds each statement on
    /// the first path that reaches it. A statement shared between paths
    /// inside different joins lists its other innermost joins in
    /// `extra_enclosing_joins`.
    enclosing_join: []OptionalU32 = &.{},
    extra_enclosing_joins: std.AutoHashMapUnmanaged(u32, std.ArrayList(OptionalU32)) = .empty,
    /// The statement whose definitions `noteDefStmt` is recording.
    current_def_stmt: u32 = 0,
};

fn inferenceRcEffect(solver: *const Solver, op: anytype, declared: anytype) @TypeOf(declared) {
    if (!solver.consume_dead_boxes and op.deadLenderArg() != null) return op.arcLiveLenderRcEffect();
    return op.arcInferenceRcEffect(declared);
}

/// Solves binding modes and proc signatures for every local in the store.
pub fn solve(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    roots: []const LIR.LirProcSpecId,
    consume_dead_boxes: bool,
) SolveError!Solution {
    return solveWithOptions(allocator, store, layouts, rc_local, roots, consume_dead_boxes, true, .{});
}

/// Solves ARC with optional component-parallel uniqueness execution.
pub fn solveWithOptions(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    roots: []const LIR.LirProcSpecId,
    consume_dead_boxes: bool,
    thread_confined_rc: bool,
    options: UniquenessOptions,
) SolveError!Solution {
    const local_count = store.localCount();
    const proc_count = store.procSpecCount();
    var domain = try ArcLocalDomain.init(allocator, rc_local);
    defer domain.deinit(allocator);
    const arc_local_count = domain.arc_to_local.len;
    const carries: []const bool = if (thread_confined_rc) try computeLocalCarriesRefcounted(allocator, store, layouts) else &.{};
    defer allocator.free(carries);
    var carriers = try ArcLocalDomain.init(allocator, carries);
    defer carriers.deinit(allocator);

    var solver = Solver{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .rc_local = rc_local,
        .consume_dead_boxes = consume_dead_boxes,
        .thread_confined_rc = thread_confined_rc,
        .domain = &domain,
        .carriers = &carriers,
        .sigs = &.{},
        .pinned = .{},
        .stability_pinned = .{},
        .scc = &.{},
        .defs = &.{},
        .demand = &.{},
        .alias_source = &.{},
        .param_position = .empty,
        .param_proc = &.{},
        .join_param = .{},
        .maybe_uninitialized_join_param = .{},
        .maybe_uninitialized_condition = .empty,
        .maybe_uninitialized_condition_mask = .empty,
        .param_uses = .empty,
        .binding_facts = .empty,
        .lender_borrows = .empty,
        .merged_defs = .empty,
        .checked_consumes = .empty,
        .component_borrow = .{},
        .capture_records = .empty,
        .visibility_facts = .empty,
        .unique_facts = .empty,
        .address_taken = .{},
        .proc_stmts = .{},
        .proc_returns = .{},
        .proc_join_bodies = .{},
        .join_index_by_stmt = &.{},
        .jump_target_join_index_by_stmt = &.{},
        .jump_site_index_by_stmt = &.{},
        .switch_count_by_proc = &.{},
        .switch_index_by_stmt = &.{},
        .pending_jumps = .empty,
        .direct_calls = .empty,
        .unique_calls = .empty,
        .stack = std.ArrayList(LIR.CFStmtId).empty,
    };
    defer {
        solver.pinned.deinit(allocator);
        solver.stability_pinned.deinit(allocator);
        allocator.free(solver.scc);
        allocator.free(solver.defs);
        allocator.free(solver.demand);
        allocator.free(solver.alias_source);
        solver.param_position.deinit(allocator);
        allocator.free(solver.param_proc);
        solver.join_param.deinit(allocator);
        solver.maybe_uninitialized_join_param.deinit(allocator);
        solver.maybe_uninitialized_condition.deinit(allocator);
        solver.maybe_uninitialized_condition_mask.deinit(allocator);
        solver.param_uses.deinit(allocator);
        solver.binding_facts.deinit(allocator);
        solver.lender_borrows.deinit(allocator);
        solver.merged_defs.deinit(allocator);
        solver.checked_consumes.deinit(allocator);
        solver.component_borrow.deinit(allocator);
        solver.capture_records.deinit(allocator);
        solver.visibility_facts.deinit(allocator);
        solver.unique_facts.deinit(allocator);
        solver.address_taken.deinit(allocator);
        solver.proc_stmts.deinit(allocator);
        solver.proc_returns.deinit(allocator);
        solver.proc_join_bodies.deinit(allocator);
        allocator.free(solver.join_index_by_stmt);
        allocator.free(solver.jump_target_join_index_by_stmt);
        allocator.free(solver.jump_site_index_by_stmt);
        allocator.free(solver.switch_count_by_proc);
        allocator.free(solver.switch_index_by_stmt);
        solver.pending_jumps.deinit(allocator);
        solver.direct_calls.deinit(allocator);
        solver.unique_calls.deinit(allocator);
        solver.stack.deinit(allocator);
        solver.join_defs.deinit(allocator);
        allocator.free(solver.join_def_offsets);
        solver.many_sources.deinit(allocator);
        allocator.free(solver.def_stmt);
        var param_joins = solver.extra_param_joins.valueIterator();
        while (param_joins.next()) |joins| joins.deinit(allocator);
        solver.extra_param_joins.deinit(allocator);
        allocator.free(solver.enclosing_join);
        var extra_joins = solver.extra_enclosing_joins.valueIterator();
        while (extra_joins.next()) |joins| joins.deinit(allocator);
        solver.extra_enclosing_joins.deinit(allocator);
        allocator.free(solver.sigs);
    }

    // Register the sole owner before allocating, including partially built
    // nested inventories. Moved result tables are reset to empty at handoff.
    solver.sigs = try allocator.alloc(arc_sig.RcSig, proc_count);
    solver.pinned = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, proc_count);
    solver.stability_pinned = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, proc_count);
    solver.scc = try allocator.alloc(u32, proc_count);
    solver.defs = try allocator.alloc(DefKind, arc_local_count);
    solver.demand = try allocator.alloc(bool, arc_local_count);
    solver.alias_source = try allocator.alloc(OptionalU32, arc_local_count);
    solver.param_position = try .init(allocator, arc_local_count);
    solver.param_proc = try allocator.alloc(OptionalU32, arc_local_count);
    solver.join_param = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, arc_local_count);
    solver.component_borrow = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, arc_local_count);
    solver.maybe_uninitialized_join_param = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, arc_local_count);
    solver.maybe_uninitialized_condition = try .init(allocator, arc_local_count);
    solver.maybe_uninitialized_condition_mask = try .init(allocator, arc_local_count);
    solver.address_taken = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, proc_count);
    try solver.proc_stmts.starts.ensureTotalCapacity(allocator, proc_count + 1);
    try solver.proc_returns.starts.ensureTotalCapacity(allocator, proc_count + 1);
    try solver.proc_join_bodies.starts.ensureTotalCapacity(allocator, proc_count + 1);
    solver.join_index_by_stmt = try allocator.alloc(OptionalU32, store.cfStmtCount());
    solver.jump_target_join_index_by_stmt = try allocator.alloc(OptionalU32, store.cfStmtCount());
    solver.jump_site_index_by_stmt = try allocator.alloc(OptionalU32, store.cfStmtCount());
    solver.switch_count_by_proc = try allocator.alloc(u32, proc_count);
    solver.switch_index_by_stmt = try allocator.alloc(OptionalU32, store.cfStmtCount());
    // Joins, jumps and continuation switches are spread through every
    // procedure, so their index columns are written across most pages and
    // are cleared up front. A parameter's position and a join parameter's
    // condition are written exactly where their presence is recorded.
    @memset(solver.join_index_by_stmt, .none);
    @memset(solver.jump_target_join_index_by_stmt, .none);
    @memset(solver.jump_site_index_by_stmt, .none);
    @memset(solver.switch_count_by_proc, 0);
    @memset(solver.switch_index_by_stmt, .none);
    @memset(solver.param_proc, .none);
    solver.def_stmt = try allocator.alloc(OptionalU32, arc_local_count);
    @memset(solver.def_stmt, .none);
    solver.enclosing_join = try allocator.alloc(OptionalU32, store.cfStmtCount());
    @memset(solver.enclosing_join, .none);

    try liftReachableStatements(&solver);
    try resolveJumpIndices(&solver);
    try computePins(&solver, roots);
    try computeSccs(&solver);

    // Phase A: parameter-mode fixpoint with returns pessimistically owned.
    // Start non-pinned refcounted parameter positions borrowed; demands can
    // only flip positions to owned, so the borrowed set shrinks with each
    // queued change.
    var external_rows = std.ArrayList(arc_sig.RetCondition).empty;
    defer external_rows.deinit(allocator);
    for (0..store.procSpecCount()) |proc_index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        var sig = arc_sig.RcSig.all_owned;
        if (proc.external) {
            // The cache entry was compiled with this signature, and its
            // uniqueness facts are those its producer solved for this body;
            // the program that links it calls it exactly so.
            const words = store.getU32Span(proc.rc_ret_conditions);
            const rows_start = external_rows.items.len;
            for (0..GuardedList.borrowLen(words)) |index| {
                try external_rows.append(allocator, @bitCast(GuardedList.at(words, index)));
            }
            sig = .{
                .borrowed_params = @intCast(proc.rc_borrowed_params),
                .ret_mode = if (proc.rc_ret_borrowed) .borrowed else .owned,
                .ret_lenders = @intCast(proc.rc_ret_lenders),
                .ret_unique = proc.rc_ret_unique,
                .ret_unique_fields = proc.rc_ret_unique_fields,
                .ret_conditions = .{ .start = @intCast(rows_start), .len = @intCast(external_rows.items.len - rows_start) },
                .read_only_params = @intCast(proc.rc_read_only_params),
                .checked_params = @intCast(proc.rc_checked_params),
            };
        } else if (!solver.pinned.isSet(proc_index)) {
            const params = store.getLocalSpan(proc.args);
            for (0..GuardedList.borrowLen(params)) |position| {
                const param = GuardedList.at(params, position);
                if (layouts.layoutHoldsHole(store.getLocal(param).layout_idx)) sig = sig.withBorrowedParam(position);
                const param_index = domain.indexOf(param) orelse continue;
                solver.param_position.set(param_index, @intCast(position));
                solver.param_proc[param_index] = .some(@intCast(proc_index));
                if (position < arc_sig.tracked_param_count) {
                    sig = sig.withBorrowedParam(position);
                }
            }
        } else {
            // A pinned signature is the one the procedure's types determine,
            // and a parameter holding a demand hole is borrowed by its type:
            // it is plain bytes to the body, and the caller keeps the units
            // behind it (design.md "Specialization By Demand"). It is outside
            // the ARC domain, so no demand flips the position.
            const params = store.getLocalSpan(proc.args);
            for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
                const param = GuardedList.at(params, position);
                if (layouts.layoutHoldsHole(store.getLocal(param).layout_idx)) sig = sig.withBorrowedParam(position);
            }
        }
        solver.sigs[proc_index] = sig;
    }

    // Collect graph facts exactly once with the optimistic parameter modes.
    // Every later signature change has an explicit reverse dependency: one
    // callee parameter position points to precisely the caller arguments it
    // newly demands. Because parameter bits only flip borrowed -> owned, a
    // simple worklist reaches the same least fixpoint without rescanning any
    // procedure body.
    try collectAll(&solver);
    var representation_info = try solveRepresentationAliases(&solver, layouts);
    defer representation_info.deinit(allocator);
    var param_graph = try ParamModeGraph.init(&solver);
    defer param_graph.deinit(allocator);
    try solveParameterModes(&solver, &param_graph);

    // Phase B: returns become borrowed when every returned value is a borrow
    // anchored on a borrowed parameter of this proc.
    var binding = try resolveBindings(&solver);
    defer binding.deinit(allocator);
    for (0..store.procSpecCount()) |proc_index| {
        if (solver.pinned.isSet(proc_index)) continue;
        if (retLenders(&solver, &binding, proc_index)) |lenders| {
            solver.sigs[proc_index].ret_mode = .borrowed;
            solver.sigs[proc_index].ret_lenders = lenders;
        }
    }

    // Binding solve with the solved signatures: borrowed-return call results
    // become borrow-capable, and returned borrows of borrowed parameters
    // lose their return demand.
    var binding_updates: BindingUpdates = .{};
    defer binding_updates.deinit(allocator);
    var changed = std.ArrayList(u32).empty;
    defer changed.deinit(allocator);
    try updateDirectCallResultDefs(&solver, &changed);
    try updateBindings(&solver, &binding_updates, &binding, changed.items);

    // Merged borrows that a consumer would have to retain are demanded. A
    // demand can flip a parameter to owned, which can leave a borrowed
    // return without its lender; such a return becomes owned, its callers'
    // results become fresh, and the demands settle again. A demanded
    // dead-lender or mutation-crossing borrow anchors what borrows through
    // it, which can leave a join parameter without a qualifying lender; that
    // parameter owns its value, so its demand settles with the others.
    {
        var merged_borrows = try mergedBorrowTargets(&solver);
        defer merged_borrows.deinit(allocator);
        const call_of_target = try callOfTarget(&solver);
        defer allocator.free(call_of_target);
        var merged_defs = try lenderBorrowRows(&solver, solver.merged_defs.items, .target);
        defer merged_defs.deinit(allocator);
        var lender_inputs = try lenderBorrowRows(&solver, solver.lender_borrows.items, .source);
        defer lender_inputs.deinit(allocator);
        settle: while (true) {
            changed.clearRetainingCapacity();
            try demandConsumedMergedBorrows(&solver, &param_graph, &binding, &merged_borrows, &merged_defs, call_of_target, &changed);
            while (changed.items.len == 0) {
                if (!try demandDeadLenderBorrows(&solver, &binding_updates, &binding, &lender_inputs)) {
                    // A demanded slice result makes its slice consume the
                    // list, so any demand can add checked parameters.
                    try solveCheckedParams(&solver);
                    if (!try demandMutationCrossingBorrows(&solver, &binding_updates, &binding)) break :settle;
                }
                try demandOwnedJoinParams(&solver, &binding, &changed);
            }
            try propagateDemands(&solver, &param_graph, &changed);
            try updateBindings(&solver, &binding_updates, &binding, changed.items);
            if (try withdrawUnlentReturns(&solver, &binding)) {
                changed.clearRetainingCapacity();
                try updateDirectCallResultDefs(&solver, &changed);
                try updateBindings(&solver, &binding_updates, &binding, changed.items);
            }
        }
    }
    try collectMergeLenders(&solver, &binding);

    // Allocation-level cleanup ends at this ownership-transfer boundary.
    // Later failures are handled exclusively by Solution.deinit.
    var solution = solution: {
        var tail_call_table = try buildTailCallTable(&solver, &binding);
        errdefer tail_call_table.deinit(allocator);

        // Without thread-confined counts every local may be host-visible, so
        // every RC statement is atomic and no visibility fact is consulted.
        const initial_ret_conditions = try external_rows.toOwnedSlice(allocator);
        errdefer allocator.free(initial_ret_conditions);

        var visible = if (thread_confined_rc)
            try computeVisibilityFromFacts(allocator, &solver)
        else
            try std.bit_set.DynamicBitSetUnmanaged.initFull(allocator, local_count);
        errdefer visible.deinit(allocator);
        if (builtin.mode == .debug and thread_confined_rc) {
            var independently_visible = try computeVisibilityFromLift(allocator, store, carries, &solver.pinned, &solver.proc_stmts, &solver.proc_returns);
            defer independently_visible.deinit(allocator);
            if (!visible.eql(independently_visible)) solveInvariant("typed visibility facts disagreed with independent LIR analysis");
        }

        // Uniqueness is settled below against the solved signatures, once the
        // solution's tables exist for the settle to fill.
        var unique = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer unique.deinit(allocator);
        var unique_destroyed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer unique_destroyed.deinit(allocator);
        var unique_born = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer unique_born.deinit(allocator);
        const unique_conds = try allocator.alloc(arc_sig.ParamMask, local_count);
        errdefer allocator.free(unique_conds);
        @memset(unique_conds, 0);
        const unique_seed_masks = try allocator.alloc(arc_sig.ParamMask, proc_count);
        errdefer allocator.free(unique_seed_masks);
        @memset(unique_seed_masks, 0);

        // Expand the dense ARC solution exactly once for LocalId-indexed stage
        // consumers. Non-ARC locals are identity leaders with no ownership bits.
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer borrowed.deinit(allocator);
        var borrowed_call_result = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer borrowed_call_result.deinit(allocator);
        var representation_alias = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer representation_alias.deinit(allocator);
        var representation_list_field = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer representation_list_field.deinit(allocator);
        const leader = try allocator.alloc(u32, local_count);
        errdefer allocator.free(leader);
        // Every borrowed local with a lender and every pure alias records its
        // source, so both columns are written across most of their pages.
        const alias_source = try allocator.alloc(OptionalU32, local_count);
        errdefer allocator.free(alias_source);
        const borrow_source = try allocator.alloc(OptionalU32, local_count);
        errdefer allocator.free(borrow_source);
        var maybe_uninitialized_condition = try WriteFirstSlice(u32).init(allocator, local_count);
        errdefer maybe_uninitialized_condition.deinit(allocator);
        var maybe_uninitialized_condition_mask = try WriteFirstSlice(u64).init(allocator, local_count);
        errdefer maybe_uninitialized_condition_mask.deinit(allocator);
        var join_param = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer join_param.deinit(allocator);
        var multiple_definitions = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer multiple_definitions.deinit(allocator);
        var maybe_uninitialized_join_param = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer maybe_uninitialized_join_param.deinit(allocator);
        for (leader, 0..) |*entry, index| entry.* = @intCast(index);
        @memset(alias_source, .none);
        @memset(borrow_source, .none);
        for (domain.arc_to_local, 0..) |local_index, arc_index| {
            if (binding.borrowed.isSet(arc_index)) {
                borrowed.set(local_index);
                switch (solver.defs[arc_index]) {
                    .borrow_capable => |lender| borrow_source[local_index] = .some(domain.localAt(lender)),
                    .none, .multi, .fresh, .immortal, .borrow_many => {},
                }
            }
            leader[local_index] = domain.localAt(binding.leader[arc_index]);
            if (representation_info.aliases.isSet(arc_index)) {
                representation_alias.set(local_index);
                borrowed.set(local_index);
                leader[local_index] = local_index;
                borrow_source[local_index] = .none;
            }
            if (representation_info.list_fields.isSet(arc_index)) {
                representation_list_field.set(local_index);
                borrowed.set(local_index);
                leader[local_index] = local_index;
                borrow_source[local_index] = .none;
            }
            if (solver.alias_source[arc_index].get()) |source| alias_source[local_index] = .some(domain.localAt(source));
            if (solver.join_param.isSet(arc_index)) join_param.set(local_index);
            if (solver.defs[arc_index] == .multi) multiple_definitions.set(local_index);
            if (solver.maybe_uninitialized_join_param.isSet(arc_index)) {
                maybe_uninitialized_join_param.set(local_index);
                maybe_uninitialized_condition.set(local_index, solver.maybe_uninitialized_condition.get(arc_index));
                maybe_uninitialized_condition_mask.set(local_index, solver.maybe_uninitialized_condition_mask.get(arc_index));
            }
        }
        for (solver.unique_calls.items) |call| {
            const target = domain.indexOf(call.target) orelse continue;
            if (binding.borrowed.isSet(target)) borrowed_call_result.set(@backingInt(call.target));
        }
        var extra_anchors: std.AutoHashMapUnmanaged(u32, SourceRange) = .empty;
        errdefer extra_anchors.deinit(allocator);
        try extra_anchors.ensureTotalCapacity(allocator, binding.extras.count());
        const extra_anchor_items = try allocator.alloc(LIR.LocalId, binding.extra_items.items.len);
        errdefer allocator.free(extra_anchor_items);
        for (binding.extra_items.items, extra_anchor_items) |anchor, *item| item.* = @fromBackingInt(domain.localAt(anchor));
        var extras_iter = binding.extras.iterator();
        while (extras_iter.next()) |entry| {
            if (representation_info.aliases.isSet(entry.key_ptr.*) or representation_info.list_fields.isSet(entry.key_ptr.*)) continue;
            extra_anchors.putAssumeCapacity(domain.localAt(entry.key_ptr.*), entry.value_ptr.*);
        }
        var merge_lender = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        errdefer merge_lender.deinit(allocator);
        var merge_iter = binding.merge_lender.iterator(.{});
        while (merge_iter.next()) |arc_index| merge_lender.set(domain.localAt(@intCast(arc_index)));

        var merge_sources: std.AutoHashMapUnmanaged(u32, SourceRange) = .empty;
        errdefer merge_sources.deinit(allocator);
        var merge_source_items_list = std.ArrayList(LIR.LocalId).empty;
        errdefer merge_source_items_list.deinit(allocator);
        {
            var raw_sources = std.ArrayList(u32).empty;
            defer raw_sources.deinit(allocator);
            var merges = binding.borrowed.iterator(.{});
            while (merges.next()) |index| {
                const arc_index: u32 = @intCast(index);
                if (representation_info.aliases.isSet(arc_index) or representation_info.list_fields.isSet(arc_index)) continue;
                if (paramIsBorrowed(&solver, arc_index)) continue;
                if (!solver.join_param.isSet(arc_index) and solver.defs[arc_index] != .borrow_many) continue;
                raw_sources.clearRetainingCapacity();
                _ = try appendBorrowSources(&solver, arc_index, &raw_sources);
                if (raw_sources.items.len == 0) continue;
                std.mem.sort(u32, raw_sources.items, {}, std.sort.asc(u32));
                const start: u32 = @intCast(merge_source_items_list.items.len);
                var prev: ?u32 = null;
                for (raw_sources.items) |src| {
                    if (prev != null and prev.? == src) continue;
                    prev = src;
                    try merge_source_items_list.append(allocator, @fromBackingInt(domain.localAt(src)));
                }
                const len: u32 = @intCast(merge_source_items_list.items.len - start);
                try merge_sources.put(allocator, domain.localAt(arc_index), .{ .start = start, .len = len });
            }
        }
        const merge_source_items = try merge_source_items_list.toOwnedSlice(allocator);
        errdefer allocator.free(merge_source_items);

        const available_outcome_spans = try allocator.alloc(arc_sig.OutcomeSpan, proc_count);
        errdefer allocator.free(available_outcome_spans);
        const restitution_params_by_stmt = try allocator.alloc(arc_sig.ParamMask, store.cfStmtCount());
        errdefer allocator.free(restitution_params_by_stmt);
        @memset(restitution_params_by_stmt, 0);
        @memset(available_outcome_spans, .empty);
        break :solution Solution{
            .allocator = allocator,
            .borrowed = borrowed,
            .borrowed_call_result = borrowed_call_result,
            .representation_alias = representation_alias,
            .representation_list_field = representation_list_field,
            .leader = leader,
            .alias_source = alias_source,
            .borrow_source = borrow_source,
            .extra_anchors = extra_anchors,
            .extra_anchor_items = extra_anchor_items,
            .merge_lender = merge_lender,
            .merge_sources = merge_sources,
            .merge_source_items = merge_source_items,
            .sigs = solver.sigs,
            .outcomes = &.{},
            .available_outcome_spans = available_outcome_spans,
            .restitution_params_by_stmt = restitution_params_by_stmt,
            .unique_seed_masks = unique_seed_masks,
            .tail_call_offsets = tail_call_table.offsets,
            .tail_call_lens = tail_call_table.lens,
            .tail_calls = tail_call_table.facts,
            .join_bodies = join_bodies: {
                // The solution takes the lift's join bodies.
                const moved = solver.proc_join_bodies;
                solver.proc_join_bodies = .{};
                break :join_bodies moved;
            },
            .join_index_by_stmt = solver.join_index_by_stmt,
            .jump_target_join_index_by_stmt = solver.jump_target_join_index_by_stmt,
            .jump_site_index_by_stmt = solver.jump_site_index_by_stmt,
            .switch_count_by_proc = solver.switch_count_by_proc,
            .switch_index_by_stmt = solver.switch_index_by_stmt,
            .join_param = join_param,
            .multiple_definitions = multiple_definitions,
            .maybe_uninitialized_join_param = maybe_uninitialized_join_param,
            .maybe_uninitialized_condition = maybe_uninitialized_condition,
            .maybe_uninitialized_condition_mask = maybe_uninitialized_condition_mask,
            .visible = visible,
            .unique = unique,
            .unique_destroyed = unique_destroyed,
            .unique_born = unique_born,
            .unique_conds = unique_conds,
            .ret_conditions = initial_ret_conditions,
            .pinned = solver.pinned,
            .stability_pinned = solver.stability_pinned,
            .capture_records = solver.capture_records,
        };
    };
    solver.capture_records = .empty;
    solver.sigs = &.{};
    solver.pinned = .{};
    solver.stability_pinned = .{};
    solver.join_index_by_stmt = &.{};
    solver.jump_target_join_index_by_stmt = &.{};
    solver.jump_site_index_by_stmt = &.{};
    solver.switch_count_by_proc = &.{};
    solver.switch_index_by_stmt = &.{};
    errdefer solution.deinit();

    const statement_starts = try allocator.dupe(u32, solver.proc_stmts.starts.items);
    solution.proc_statements.starts = statement_starts;
    solution.proc_statements.items = try allocator.dupe(LIR.CFStmtId, solver.proc_stmts.items.items);
    if (options.prove) {
        solution.uniqueness_structure = try UniquenessStructure.build(allocator, store, rc_local, solution.proc_statements, &solver.proc_returns, options.executor, options.metrics);
        if (options.settle_in_solve) try settleUniquenessWithOptions(allocator, store, layouts, rc_local, &solution, .none, consume_dead_boxes, options);
    }
    try computeOutcomeRestitution(allocator, store, layouts, rc_local, consume_dead_boxes, &solution, &solver.proc_stmts);

    return solution;
}

/// What a path has done with one entry parameter's unit.
const EntryUnit = enum(u8) {
    /// The exact unit is untouched and can be handed back.
    present,
    /// Components read out of the parameter moved on, and their units with
    /// them, so the unit can no longer be handed back whole.
    components_spent,
    /// The unit itself moved on.
    spent,

    /// The state of a unit that is `self` on one path and `other` on another.
    fn meet(self: EntryUnit, other: EntryUnit) EntryUnit {
        return @fromBackingInt(@max(@backingInt(self), @backingInt(other)));
    }

    /// Whether an outcome in this state hands the unit back, where `worst` is
    /// the most a path may have done with a unit that goes back.
    fn handedBack(self: EntryUnit, worst: EntryUnit) bool {
        return @backingInt(self) <= @backingInt(worst);
    }
};

const OutcomeWalkState = struct {
    stmt: u32,
    unit: EntryUnit,
    /// The discriminant `witness` was last tagged with, absent when no
    /// fixed-discriminant constructor witnesses a returned local.
    discriminant: OptionalU32,
    /// The returned local `discriminant` describes. Meaningful only while
    /// `discriminant` is present, and zero otherwise.
    witness: u32,
};

/// One walk state a statement was entered with; `next` chains the other
/// states of the same statement.
const OutcomeSeenState = struct {
    unit: EntryUnit,
    discriminant: OptionalU32,
    witness: u32,
    next: OptionalU32,
};

/// The discriminant every walk reaching an escape returned with: none yet,
/// several different ones, or one, stored plus `first_discriminant`.
const EscapeDiscriminant = enum(u32) {
    none = 0,
    ambiguous = 1,
    _,

    const first_discriminant: u32 = 2;

    fn of(value: u32) EscapeDiscriminant {
        return @fromBackingInt(value + first_discriminant);
    }

    /// The one discriminant, or null for none or several.
    fn single(self: EscapeDiscriminant) ?u32 {
        if (@backingInt(self) < first_discriminant) return null;
        return @backingInt(self) - first_discriminant;
    }
};

/// Records `walk` as entered at its statement's inventory position, reporting
/// whether the statement was already entered with exactly this state.
fn enterOutcomeWalk(
    allocator: Allocator,
    heads: *collections.EpochColumn(u32, u32, .internal),
    states: *std.ArrayList(OutcomeSeenState),
    index: u32,
    walk: OutcomeWalkState,
) Allocator.Error!bool {
    const head = heads.get(index);
    var next = head;
    while (next) |cursor| {
        const state = states.items[cursor];
        if (state.unit == walk.unit and state.discriminant == walk.discriminant and state.witness == walk.witness) return true;
        next = state.next.get();
    }
    const position = try collections.nextBiasedId(states.items.len);
    try states.append(allocator, .{ .unit = walk.unit, .discriminant = walk.discriminant, .witness = walk.witness, .next = .of(head) });
    heads.set(index, position);
    return false;
}

const OutcomeAccum = struct {
    remaining_on_all_paths: arc_sig.ParamMask,
};

/// Pushes each flow successor of a statement in the outcome walk with the
/// state the statement leaves.
const OutcomeSuccessors = struct {
    stack: *std.ArrayList(OutcomeWalkState),
    allocator: Allocator,
    state: OutcomeWalkState,
    failure: ?Allocator.Error = null,

    fn push(self: *OutcomeSuccessors, successor: LIR.CFStmtId) void {
        if (self.failure != null) return;
        var updated = self.state;
        updated.stmt = @backingInt(successor);
        self.stack.append(self.allocator, updated) catch |err| {
            self.failure = err;
        };
    }
};

const OutcomeBitAccum = struct {
    /// The parameter's unit met over every path returning the discriminant.
    unit: EntryUnit,
};

/// Whether ARC's own statements may lie between a call and the switch that
/// refines its outcome. Insertion and field dismantling read the program
/// before ARC places any; certification reads it after. There, RC statements
/// may sit anywhere on the way, and the release of a partly taken container
/// the call read last sits before the result's discriminant is read. Neither
/// changes which switch refines.
pub const RefinementRcStatements = enum { absent, skipped };

/// Whether `start` reaches `stop` through nothing but the statements that
/// release what a partly taken container still holds: field reads and RC
/// statements.
fn onlyReleasesUntil(store: *const LirStore, start: LIR.CFStmtId, stop: LIR.CFStmtId) bool {
    var cursor = start;
    while (cursor != stop) {
        switch (store.getCFStmt(cursor)) {
            .assign_ref => |assign| switch (assign.op.kind) {
                .field => cursor = assign.next,
                .local, .discriminant, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return false,
            },
            inline .incref, .decref, .decref_if_initialized, .free => |rc| cursor = rc.next,
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .set_local,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => return false,
        }
    }
    return true;
}

/// Where control continues after the release of a partly taken tag union
/// whose discriminant read continues at `dispatch`: ARC switches on that
/// discriminant, and every arm only releases before reaching the switch's
/// continuation. Null when `dispatch` is anything else.
fn afterUnionRelease(store: *const LirStore, discriminant: LIR.LocalId, dispatch: LIR.CFStmtId) ?LIR.CFStmtId {
    const stmt = store.getCFStmtImmediate(dispatch);
    if (stmt.* != .switch_stmt or stmt.switch_stmt.cond != discriminant) return null;
    const continuation = stmt.switch_stmt.continuation orelse return null;
    const branches = store.getCFSwitchBranches(stmt.switch_stmt.branches);
    for (0..GuardedList.borrowLen(branches)) |index| {
        if (!onlyReleasesUntil(store, GuardedList.at(branches, index).body, continuation)) return null;
    }
    return if (onlyReleasesUntil(store, stmt.switch_stmt.default_branch, continuation)) continuation else null;
}

/// The switch that refines a direct call's outcome, when the result-control
/// relation is explicit in LIR: starting at `next`, the call result `target`
/// passes through pure same-value aliases and join declarations (a join
/// executes only its remainder), then exactly one discriminant read of the
/// result feeds that switch. Any other statement on the way, except ARC's own
/// where `rc_statements` skips them, leaves the call unrefined. Insertion,
/// field dismantling, and certification all key restitution on this one
/// statement.
pub fn findOutcomeRefinement(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    target: LIR.LocalId,
    next: LIR.CFStmtId,
    outcomes: arc_sig.OutcomeSpan,
    rc_statements: RefinementRcStatements,
) SolveError!?LIR.CFStmtId {
    if (outcomes.isEmpty()) return null;
    // A descriptor-backed callee may instantiate to a scalar-only union.
    // Such a result has no tracked RC value to carry a restitution receipt.
    if (!layouts.layoutContainsRefcounted(layouts.getLayout(store.getLocal(target).layout_idx))) return null;
    var aliases = std.ArrayList(LIR.LocalId).empty;
    defer aliases.deinit(allocator);
    try aliases.append(allocator, target);
    var discriminant: ?LIR.LocalId = null;
    var cursor = next;
    while (true) {
        switch (store.getCFStmt(cursor)) {
            .assign_ref => |assign| switch (assign.op.kind) {
                .local => {
                    if (discriminant != null) return null;
                    if (std.mem.findScalar(LIR.LocalId, aliases.items, assign.op.source) == null) return null;
                    if (std.mem.findScalar(LIR.LocalId, aliases.items, assign.target) == null) {
                        try aliases.append(allocator, assign.target);
                    }
                    cursor = assign.next;
                },
                .discriminant => {
                    if (discriminant != null) return null;
                    if (std.mem.findScalar(LIR.LocalId, aliases.items, assign.op.source) == null) {
                        cursor = switch (rc_statements) {
                            .absent => return null,
                            .skipped => afterUnionRelease(store, assign.target, assign.next) orelse return null,
                        };
                    } else {
                        discriminant = assign.target;
                        cursor = assign.next;
                    }
                },
                .field => switch (rc_statements) {
                    .absent => return null,
                    .skipped => {
                        if (discriminant != null) return null;
                        if (std.mem.findScalar(LIR.LocalId, aliases.items, assign.op.source) != null) return null;
                        cursor = assign.next;
                    },
                },
                .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => return null,
            },
            .dyn => |dyn_stmt| switch (store.stmtRow(dyn_stmt.data)) {
                // A result known by its descriptor reads its discriminant
                // through it; a union with a closed row switches on the same
                // constant positions its callee's `dyn.tag` constructs.
                .tag_discriminant => |read| {
                    if (discriminant != null) return null;
                    if (std.mem.findScalar(LIR.LocalId, aliases.items, read.base) == null) return null;
                    discriminant = dyn_stmt.target.?;
                    cursor = dyn_stmt.next;
                },
                .frame_alloc,
                .erased_slot,
                .table_entry,
                .copy,
                .field_addr,
                .list_item_addr,
                .box_payload_addr,
                .tag_payload_addr,
                .record,
                .record_update,
                .tag,
                .list,
                .box,
                .eq,
                .hash,
                .inspect,
                .call_erased,
                .closure,
                .view,
                .adapt,
                => return null,
            },
            .join => |join| {
                // A statement `match` over the result declares its merge join
                // before reading the discriminant and switches in the join's
                // remainder.
                if (discriminant != null) return null;
                cursor = join.remainder;
            },
            .switch_stmt => |switch_stmt| {
                const refined = discriminant orelse return null;
                return if (switch_stmt.cond == refined) cursor else null;
            },
            inline .incref, .decref, .decref_if_initialized, .free => |rc| switch (rc_statements) {
                .absent => return null,
                .skipped => cursor = rc.next,
            },
            .init_uninitialized,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .set_local,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => return null,
        }
    }
}

fn outcomeLessThan(_: void, lhs: arc_sig.Outcome, rhs: arc_sig.Outcome) bool {
    return lhs.discriminant < rhs.discriminant;
}

/// The same-value origins the outcome walk resolves for one procedure
/// (design.md "Outcome-Conditioned Argument Restitution"). A same-value
/// binding holds a unit of its source's own value: a pure alias, a list
/// reinterpretation, a nominal wrap, a dynamic copy, or a string-pattern
/// capture view, whose unit retains through the match source. The solver's
/// `alias_source` names the pure aliases with one definition; `view_source`
/// names each capture view with one definition; and `ambiguous` gives each
/// binding with more than one definition the entry parameters some
/// definition may carry, since its origin differs by path. `component_source`
/// is not a same-value relation: it names, for each refcounted field or tag
/// payload read with one definition, the value it was read out of.
const OutcomeOrigins = struct {
    solution: *const Solution,
    component_source: *const collections.DenseMap(LIR.LocalId, LIR.LocalId),
    view_source: *const collections.DenseMap(LIR.LocalId, LIR.LocalId),
    ambiguous: *const collections.DenseMap(LIR.LocalId, arc_sig.ParamMask),

    fn originOf(self: *const OutcomeOrigins, local: LIR.LocalId) LIR.LocalId {
        // Outcome solving asks which exact entry value a same-value binding
        // can move on this path, before emission chooses retain versus move.
        // Follow the producer-authored relation even when the
        // path-insensitive base binding is owned; the outcome mask then makes
        // that path's final-use decision explicit to emission.
        const alias_source = self.solution.alias_source;
        var cursor = local;
        var steps: usize = 0;
        while (true) {
            const index = @backingInt(cursor);
            const source: LIR.LocalId = if (index < alias_source.len and alias_source[index] != .none)
                @fromBackingInt(alias_source[index].get().?)
            else
                self.view_source.get(cursor) orelse return cursor;
            cursor = source;
            steps += 1;
            if (steps > alias_source.len + self.view_source.count()) solveInvariant("ARC outcome same-value origin chain contained a cycle");
        }
    }

    /// Whether `origin` was read, through any depth of fields and payloads,
    /// out of `container`.
    fn isComponentOf(self: *const OutcomeOrigins, origin: LIR.LocalId, container: LIR.LocalId) bool {
        var cursor = origin;
        var steps: usize = 0;
        while (self.component_source.get(cursor)) |source| {
            cursor = self.originOf(source);
            if (cursor == container) return true;
            steps += 1;
            if (steps > self.component_source.count()) solveInvariant("ARC outcome component chain contained a cycle");
        }
        return false;
    }

    /// The entry parameters, as a mask over `params`, whose unit an
    /// occurrence of `local` may move.
    fn carriedParams(self: *const OutcomeOrigins, params: anytype, local: LIR.LocalId) arc_sig.ParamMask {
        const origin = self.originOf(local);
        for (0..GuardedList.borrowLen(params)) |position| {
            const bit = arc_sig.paramBit(position) orelse break;
            if (GuardedList.at(params, position) == origin) return bit;
        }
        return self.ambiguous.get(origin) orelse 0;
    }
};

/// One entry parameter's view of an outcome walk's consumptions.
const OutcomeParam = struct {
    origins: *const OutcomeOrigins,
    local: LIR.LocalId,
    bit: arc_sig.ParamMask,

    /// Applies a consumption of `local` to the parameter's ownership row.
    /// False rejects the capability: the parameter itself was already spent
    /// on this path, or `local`'s same-value origin is ambiguous and may be
    /// the parameter.
    fn consume(self: *const OutcomeParam, unit: *EntryUnit, local: LIR.LocalId) bool {
        const origin = self.origins.originOf(local);
        if (origin != self.local) {
            if (unit.* == .present and self.origins.isComponentOf(origin, self.local)) unit.* = .components_spent;
            const carried = self.origins.ambiguous.get(origin) orelse 0;
            return (carried & self.bit) == 0;
        }
        if (unit.* == .spent) return false;
        unit.* = .spent;
        return true;
    }

    fn consumeSpan(self: *const OutcomeParam, store: *const LirStore, unit: *EntryUnit, span: LIR.LocalSpan) bool {
        const locals = store.getLocalSpan(span);
        for (0..GuardedList.borrowLen(locals)) |index| {
            if (!self.consume(unit, GuardedList.at(locals, index))) return false;
        }
        return true;
    }
};

const SameValueBinding = struct {
    target: LIR.LocalId,
    source: LIR.LocalId,
};

/// Collects a procedure's same-value bindings into `OutcomeOrigins`'s
/// columns.
const SameValueCollect = struct {
    allocator: Allocator,
    solution: *const Solution,
    view_source: *collections.DenseMap(LIR.LocalId, LIR.LocalId),
    ambiguous_bindings: *std.ArrayList(SameValueBinding),

    fn visit(self: *const SameValueCollect, target: LIR.LocalId, source: LIR.LocalId, is_view: bool) Allocator.Error!void {
        const index = @backingInt(target);
        const definitions = &self.solution.multiple_definitions;
        if (index < definitions.bit_length and definitions.isSet(index)) {
            try self.ambiguous_bindings.append(self.allocator, .{ .target = target, .source = source });
        } else if (is_view) {
            try self.view_source.put(target, source);
        }
    }
};

/// Calls `visit(context, target, source)` for each same-value binding `stmt`
/// defines (`OutcomeOrigins`); `is_view` marks string-pattern capture views.
fn forEachSameValueBinding(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    context: anytype,
    comptime visit: fn (@TypeOf(context), LIR.LocalId, LIR.LocalId, bool) Allocator.Error!void,
) Allocator.Error!void {
    switch (stmt) {
        .assign_ref => |assign| switch (assign.op.kind) {
            .local => if (assign.target != assign.op.source) try visit(context, assign.target, assign.op.source, false),
            .list_reinterpret, .nominal => try visit(context, assign.target, assign.op.source, false),
            .discriminant, .field, .tag_payload, .tag_payload_struct => {},
        },
        .dyn => |dyn_stmt| switch (DynOps.ownership(store.stmtRow(dyn_stmt.data))) {
            .alias => |source| if (dyn_stmt.target) |target| {
                if (target != source) try visit(context, target, source, false);
            },
            .none, .borrow_component, .borrow_operands, .construct, .call_erased => {},
        },
        .str_match => |str_match_stmt| {
            const steps = store.getStrMatchSteps(store.stmtRow(str_match_stmt.data).steps);
            for (0..GuardedList.borrowLen(steps)) |step_index| switch (GuardedList.at(steps, step_index).capture) {
                .discard => {},
                .view => |local| try visit(context, local, str_match_stmt.source, true),
            };
        },
        .str_match_set => |str_match_set| {
            const arms = store.getStrMatchArms(str_match_set.arms);
            for (0..GuardedList.borrowLen(arms)) |arm_index| {
                const steps = store.getStrMatchSteps(GuardedList.at(arms, arm_index).steps);
                for (0..GuardedList.borrowLen(steps)) |step_index| switch (GuardedList.at(steps, step_index).capture) {
                    .discard => {},
                    .view => |local| try visit(context, local, str_match_set.source, true),
                };
            }
        },
        .init_uninitialized, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .store_struct, .assign_tag, .store_tag, .set_local, .incref, .decref, .decref_if_initialized, .free, .jump, .ret, .assign_literal, .debug, .expect, .switch_stmt, .switch_initialized_payload, .join, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .crash => {},
    }
}

/// Derive the initial closed outcome-conditioned calling convention declared
/// in design.md. This analysis is deliberately exact: one unsupported normal
/// control/transfer shape rejects the whole proc and leaves its outcome span
/// empty.
fn computeOutcomeRestitution(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    consume_dead_boxes: bool,
    solution: *Solution,
    statements_by_proc: *const ProcRows(LIR.CFStmtId),
) SolveError!void {
    var all_outcomes = std.ArrayList(arc_sig.Outcome).empty;
    errdefer all_outcomes.deinit(allocator);

    // Reuse capacity across procedures, but address and initialize only the
    // active procedure's explicit statement inventory. The structural lift
    // has already collected it; restitution performs no reachability walk.
    var statement_indices = collections.DenseMap(LIR.CFStmtId, u32).init(allocator);
    defer statement_indices.deinit();
    var discriminant_buffer = std.ArrayList(EscapeDiscriminant).empty;
    defer discriminant_buffer.deinit(allocator);
    var mask_buffer = std.ArrayList(arc_sig.ParamMask).empty;
    defer mask_buffer.deinit(allocator);
    var bit_discriminant_buffer = std.ArrayList(EscapeDiscriminant).empty;
    defer bit_discriminant_buffer.deinit(allocator);
    var bit_unit_buffer = std.ArrayList(EntryUnit).empty;
    defer bit_unit_buffer.deinit(allocator);
    var returned_locals = collections.DenseMap(LIR.LocalId, void).init(allocator);
    defer returned_locals.deinit();
    var joins = collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId).init(allocator);
    defer joins.deinit();
    var view_source = collections.DenseMap(LIR.LocalId, LIR.LocalId).init(allocator);
    defer view_source.deinit();
    var component_source = collections.DenseMap(LIR.LocalId, LIR.LocalId).init(allocator);
    defer component_source.deinit();
    var ambiguous = collections.DenseMap(LIR.LocalId, arc_sig.ParamMask).init(allocator);
    defer ambiguous.deinit();
    var ambiguous_bindings = std.ArrayList(SameValueBinding).empty;
    defer ambiguous_bindings.deinit(allocator);
    var accum = std.AutoHashMap(u32, OutcomeAccum).init(allocator);
    defer accum.deinit();
    var bit_accum = std.AutoHashMap(u32, OutcomeBitAccum).init(allocator);
    defer bit_accum.deinit();
    var stack = std.ArrayList(OutcomeWalkState).empty;
    defer stack.deinit(allocator);
    // The walk states each statement was entered with, chained from that
    // statement's position in the procedure inventory.
    var seen_heads: collections.EpochColumn(u32, u32, .internal) = .{};
    defer seen_heads.deinit(allocator);
    var seen_states = std.ArrayList(OutcomeSeenState).empty;
    defer seen_states.deinit(allocator);

    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        const proc = store.getProcSpec(proc_id);
        if (proc.external) {
            // Another object defines this procedure and the outcome variant
            // it publishes; its capability is that variant's outcome table.
            try appendPublishedOutcomes(allocator, store, proc, &all_outcomes, &solution.available_outcome_spans[proc_index]);
            continue;
        }
        if (solution.isPinnedProc(proc_id) and !solution.stability_pinned.isSet(proc_index)) continue;
        const body = proc.arcBody() orelse continue;
        if (proc.dyn_result == .none) {
            const ret_layout = layouts.getLayout(proc.ret_layout);
            if (ret_layout.tag != .tag_union or layouts.getTagUnionInfo(ret_layout).variants.len < 2) continue;
        }

        const proc_stmts = statements_by_proc.of(proc_index);
        returned_locals.clearRetainingCapacity();
        const dyn_result = proc.dyn_result.get();
        var has_result_constructor = dyn_result == null;
        var return_shape_valid = true;
        for (proc_stmts) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (!has_result_constructor and stmt.* == .dyn and stmt.dyn.target == dyn_result) {
                has_result_constructor = body_clone.constructedDiscriminant(store, stmt.*) != null;
            }
            if (stmt.* != .ret) continue;
            const local = stmt.ret.value;
            const local_index = @backingInt(local);
            if ((dyn_result != null and dyn_result != local) or local_index >= rc_local.len or !rc_local[local_index]) {
                return_shape_valid = false;
                break;
            }
            try returned_locals.put(local, {});
        }
        if (!return_shape_valid or returned_locals.count() == 0 or !has_result_constructor) continue;

        var initial: arc_sig.ParamMask = 0;
        const params = store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |position| {
            const bit = arc_sig.paramBit(position) orelse break;
            if (solution.sigs[proc_index].paramMode(position) != .owned) continue;
            const param = GuardedList.at(params, position);
            const local_index = @backingInt(param);
            if (local_index >= rc_local.len or !rc_local[local_index]) continue;
            initial |= bit;
        }
        if (initial == 0) continue;

        statement_indices.clearRetainingCapacity();
        for (proc_stmts, 0..) |stmt, index| try statement_indices.putNoClobber(stmt, @intCast(index));
        try discriminant_buffer.resize(allocator, proc_stmts.len);
        try mask_buffer.resize(allocator, proc_stmts.len);
        try bit_discriminant_buffer.resize(allocator, proc_stmts.len);
        try bit_unit_buffer.resize(allocator, proc_stmts.len);
        try seen_heads.ensureLen(allocator, proc_stmts.len);
        const escape_discriminants = discriminant_buffer.items;
        const escape_masks = mask_buffer.items;
        const bit_escape_discriminants = bit_discriminant_buffer.items;
        const bit_escape_units = bit_unit_buffer.items;
        // Per-procedure scratch over its own statements, read by full scans.
        @memset(escape_discriminants, .none);
        @memset(escape_masks, 0);
        if (@import("builtin").mode == .debug) outcome_scratch_entries += proc_stmts.len + escape_discriminants.len + escape_masks.len;

        joins.clearRetainingCapacity();
        view_source.clearRetainingCapacity();
        component_source.clearRetainingCapacity();
        ambiguous.clearRetainingCapacity();
        ambiguous_bindings.clearRetainingCapacity();
        const collect: SameValueCollect = .{
            .allocator = allocator,
            .solution = solution,
            .view_source = &view_source,
            .ambiguous_bindings = &ambiguous_bindings,
        };
        for (proc_stmts) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            try forEachSameValueBinding(store, stmt.*, &collect, SameValueCollect.visit);
            if (stmt.* == .assign_ref) switch (stmt.assign_ref.op.kind) {
                .field, .tag_payload, .tag_payload_struct => {
                    const target = @backingInt(stmt.assign_ref.target);
                    if (target < rc_local.len and rc_local[target] and
                        (target >= solution.multiple_definitions.bit_length or !solution.multiple_definitions.isSet(target)))
                    {
                        try component_source.put(stmt.assign_ref.target, stmt.assign_ref.op.source);
                    }
                },
                .local, .discriminant, .list_reinterpret, .nominal => {},
            };
            if (stmt.* != .join) continue;
            const join_point = stmt.join;
            const entry = try joins.getOrPut(join_point.id);
            if (entry.found_existing) solveInvariant("ARC outcome solve saw duplicate join ids");
            entry.value_ptr.* = join_point.body;
        }
        const origins: OutcomeOrigins = .{ .solution = solution, .component_source = &component_source, .view_source = &view_source, .ambiguous = &ambiguous };
        // A binding with more than one definition carries every entry
        // parameter some definition's source may carry, through chains of
        // such bindings; each pass only adds bits.
        var carried_changed = ambiguous_bindings.items.len != 0;
        while (carried_changed) {
            carried_changed = false;
            for (ambiguous_bindings.items) |binding| {
                const carried = origins.carriedParams(params, binding.source) & initial;
                if (carried == 0) continue;
                const entry = try ambiguous.getOrPut(binding.target);
                const previous = if (entry.found_existing) entry.value_ptr.* else 0;
                if ((carried & ~previous) == 0) continue;
                entry.value_ptr.* = previous | carried;
                carried_changed = true;
            }
        }

        accum.clearRetainingCapacity();
        var valid = true;
        var solved_param_count: usize = 0;
        for (0..GuardedList.borrowLen(params)) |param_position| {
            const param_bit = arc_sig.paramBit(param_position) orelse break;
            if ((initial & param_bit) == 0) continue;
            const active_param = GuardedList.at(params, param_position);
            const active: OutcomeParam = .{ .origins = &origins, .local = active_param, .bit = param_bit };
            @memset(bit_escape_discriminants, .none);
            @memset(bit_escape_units, .spent);
            if (@import("builtin").mode == .debug) outcome_scratch_entries += bit_escape_discriminants.len + bit_escape_units.len;
            bit_accum.clearRetainingCapacity();
            stack.clearRetainingCapacity();
            seen_heads.reset();
            seen_states.clearRetainingCapacity();
            try stack.append(allocator, .{
                .stmt = @backingInt(body),
                .unit = .present,
                .discriminant = .none,
                .witness = 0,
            });
            while (stack.pop()) |walk| {
                const walk_index = statement_indices.get(@fromBackingInt(walk.stmt)) orelse
                    solveInvariant("ARC outcome walk left its lifted procedure inventory");
                if (try enterOutcomeWalk(allocator, &seen_heads, &seen_states, walk_index, walk)) continue;
                if (@import("builtin").mode == .debug) outcome_solver_iterations += 1;
                const current: LIR.CFStmtId = @fromBackingInt(@intCast(walk.stmt));
                const stmt = store.getCFStmtImmediate(current);
                var next_state = walk;
                // A constructor of a returned local with a fixed discriminant
                // establishes a new witness. Any other write of the witnessed
                // local kills the previous one.
                if (body_clone.writtenLocal(stmt.*)) |target| {
                    if (returned_locals.contains(target)) {
                        if (body_clone.constructedDiscriminant(store, stmt.*)) |discriminant| {
                            next_state.discriminant = .of(discriminant);
                            next_state.witness = @backingInt(target);
                        } else if (next_state.discriminant != .none and next_state.witness == @backingInt(target)) {
                            next_state.discriminant = .none;
                            next_state.witness = 0;
                        }
                    }
                }

                const pushNext = struct {
                    fn go(list: *std.ArrayList(OutcomeWalkState), alloc: Allocator, state: OutcomeWalkState, next: LIR.CFStmtId) Allocator.Error!void {
                        var updated = state;
                        updated.stmt = @backingInt(next);
                        try list.append(alloc, updated);
                    }
                }.go;

                switch (stmt.*) {
                    inline .assign_ref, .init_uninitialized => |assign| {
                        if (assign.target == active_param) {
                            valid = false;
                            break;
                        }
                    },
                    .assign_call => |assign| {
                        const callee_sig = solution.sigOf(assign.proc);
                        const args = store.getLocalSpan(assign.args);
                        for (0..GuardedList.borrowLen(args)) |position| {
                            if (callee_sig.paramMode(position) != .owned) continue;
                            if (!active.consume(&next_state.unit, GuardedList.at(args, position))) {
                                valid = false;
                                break;
                            }
                        }
                        if (!valid) break;
                    },
                    .assign_call_erased => |assign_stmt| {
                        // An erased call demands its closure's unit and owns
                        // its argument records, as an all-owned direct call
                        // does: neither returns to the caller on this path.
                        const assign = store.stmtRow(assign_stmt.data);
                        if (!active.consume(&next_state.unit, LIR.erasedCallOwner(assign)) or
                            !active.consumeSpan(store, &next_state.unit, assign.args))
                        {
                            valid = false;
                            break;
                        }
                    },
                    .assign_packed_erased_fn => |assign_stmt| {
                        const assign = store.stmtRow(assign_stmt.data);
                        if (assign.capture.get()) |capture| {
                            if (!active.consume(&next_state.unit, capture)) {
                                valid = false;
                                break;
                            }
                        }
                        if (assign.reuse.get()) |reuse| {
                            if (!active.consume(&next_state.unit, reuse)) {
                                valid = false;
                                break;
                            }
                        }
                    },
                    .assign_low_level => |assign| {
                        const effect = if (!consume_dead_boxes and assign.op.deadLenderArg() != null)
                            assign.op.arcLiveLenderRcEffect()
                        else
                            assign.op.arcInferenceRcEffect(store.stmtRow(assign.rc_effect));
                        // Stored arguments may move their entry unit into the
                        // result instead of retaining it, just like aggregate
                        // operands. Neither transfer can promise restitution.
                        const transferred_args = effect.consume_args | effect.retain_args;
                        const args = store.getLocalSpan(assign.args);
                        for (0..GuardedList.borrowLen(args)) |position| {
                            if (position >= 64) {
                                valid = false;
                                break;
                            }
                            const bit = @as(u64, 1) << @as(u6, @intCast(position));
                            if ((transferred_args & bit) == 0) continue;
                            if (!active.consume(&next_state.unit, GuardedList.at(args, position))) {
                                valid = false;
                                break;
                            }
                        }
                        if (!valid) break;
                    },
                    .assign_list => |assign| {
                        if (!active.consumeSpan(store, &next_state.unit, assign.elems)) {
                            valid = false;
                            break;
                        }
                    },
                    inline .assign_struct, .store_struct => |assign| {
                        if (!active.consumeSpan(store, &next_state.unit, assign.fields)) {
                            valid = false;
                            break;
                        }
                    },
                    .assign_tag => |assign| {
                        if (assign.payload) |payload| {
                            if (!active.consume(&next_state.unit, payload)) {
                                valid = false;
                                break;
                            }
                        }
                        if (assign.target == active_param) {
                            valid = false;
                            break;
                        }
                    },
                    .store_tag => |assign| {
                        if (assign.payload) |payload| {
                            if (!active.consume(&next_state.unit, payload)) {
                                valid = false;
                                break;
                            }
                        }
                    },
                    .set_local => |assign| {
                        if (assign.target != assign.value and
                            !active.consume(&next_state.unit, assign.value))
                        {
                            valid = false;
                            break;
                        }
                        if (assign.target == active_param) {
                            valid = false;
                            break;
                        }
                    },
                    .incref, .decref, .decref_if_initialized, .free => {
                        valid = false;
                        break;
                    },
                    .dyn => |dyn_stmt| {
                        if (dyn_stmt.target == active_param) {
                            valid = false;
                            break;
                        }
                        const op = store.stmtRow(dyn_stmt.data);
                        switch (DynOps.ownership(op)) {
                            .none, .borrow_component, .alias, .borrow_operands => {},
                            // Constructed operands move their entry unit into
                            // the result, which cannot promise restitution.
                            .construct => {
                                const Consume = struct {
                                    active: *const OutcomeParam,
                                    unit: *EntryUnit,
                                    valid: bool = true,

                                    fn visit(self: *@This(), value: LIR.LocalId) error{}!void {
                                        if (!self.active.consume(self.unit, value)) self.valid = false;
                                    }
                                };
                                var consume: Consume = .{ .active = &active, .unit = &next_state.unit };
                                DynOps.Operands.of(op).each(store, &consume, Consume.visit) catch |err| switch (err) {};
                                if (!consume.valid) {
                                    valid = false;
                                    break;
                                }
                            },
                            .call_erased => {
                                const call = op.call_erased;
                                if (!active.consume(&next_state.unit, LIR.erasedCallOwner(call))) {
                                    valid = false;
                                    break;
                                }
                                if (call.args) |args| if (!active.consume(&next_state.unit, args)) {
                                    valid = false;
                                    break;
                                };
                            },
                        }
                    },
                    .jump => |jump_stmt| {
                        const target = joins.get(jump_stmt.target) orelse {
                            valid = false;
                            break;
                        };
                        const target_stmt = store.getCFStmtImmediate(target);
                        if (next_state.discriminant.get()) |discriminant| {
                            if (target_stmt.* != .ret or @backingInt(target_stmt.ret.value) != next_state.witness) {
                                valid = false;
                                break;
                            }
                            const stmt_index = statement_indices.get(current) orelse
                                solveInvariant("ARC outcome escape was outside its lifted procedure inventory");
                            const old = bit_escape_discriminants[stmt_index];
                            if (old == .none) {
                                bit_escape_discriminants[stmt_index] = .of(discriminant);
                                bit_escape_units[stmt_index] = next_state.unit;
                            } else if (old == EscapeDiscriminant.of(discriminant)) {
                                bit_escape_units[stmt_index] = bit_escape_units[stmt_index].meet(next_state.unit);
                            } else {
                                bit_escape_discriminants[stmt_index] = .ambiguous;
                                bit_escape_units[stmt_index] = .spent;
                            }
                        }
                        try pushNext(&stack, allocator, next_state, target);
                    },
                    .ret => |ret_stmt| {
                        if (next_state.discriminant == .none or @backingInt(ret_stmt.value) != next_state.witness) {
                            valid = false;
                            break;
                        }
                        const discriminant: u32 = next_state.discriminant.get().?;
                        const entry = try bit_accum.getOrPut(discriminant);
                        if (entry.found_existing) {
                            entry.value_ptr.unit = entry.value_ptr.unit.meet(next_state.unit);
                        } else {
                            entry.value_ptr.* = .{ .unit = next_state.unit };
                        }
                        const stmt_index = statement_indices.get(current) orelse
                            solveInvariant("ARC outcome escape was outside its lifted procedure inventory");
                        const old = bit_escape_discriminants[stmt_index];
                        if (old == .none) {
                            bit_escape_discriminants[stmt_index] = .of(discriminant);
                            bit_escape_units[stmt_index] = next_state.unit;
                        } else if (old == EscapeDiscriminant.of(discriminant)) {
                            bit_escape_units[stmt_index] = bit_escape_units[stmt_index].meet(next_state.unit);
                        } else {
                            bit_escape_discriminants[stmt_index] = .ambiguous;
                            bit_escape_units[stmt_index] = .spent;
                        }
                    },
                    .assign_literal, .debug, .expect, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .crash => {},
                }
                if (!valid) break;
                // Every other statement continues along its flow edges with
                // the state it leaves.
                var successors: OutcomeSuccessors = .{ .stack = &stack, .allocator = allocator, .state = next_state };
                body_clone.forEachSuccessor(store, stmt, .{ .switch_edges = .arms_only, .join_body = false }, &successors, OutcomeSuccessors.push);
                if (successors.failure) |err| return err;
            }
            if (!valid) break;

            // An outcome that leaves the unit untouched hands it back, and the
            // paths that move components spend it. When no outcome does, each
            // component a path moves is retained instead, and the unit goes
            // back whole.
            var worst_handed_back: EntryUnit = .components_spent;
            var unit_iter = bit_accum.valueIterator();
            while (unit_iter.next()) |outcome| {
                if (outcome.unit == .present) worst_handed_back = .present;
            }

            if (solved_param_count == 0) {
                var bit_iter = bit_accum.iterator();
                while (bit_iter.next()) |entry| {
                    try accum.put(entry.key_ptr.*, .{
                        .remaining_on_all_paths = if (entry.value_ptr.unit.handedBack(worst_handed_back)) param_bit else 0,
                    });
                }
            } else {
                if (bit_accum.count() != accum.count()) {
                    valid = false;
                    break;
                }
                var combined_iter = accum.iterator();
                while (combined_iter.next()) |entry| {
                    const bit_result = bit_accum.get(entry.key_ptr.*) orelse {
                        valid = false;
                        break;
                    };
                    if (bit_result.unit.handedBack(worst_handed_back)) entry.value_ptr.remaining_on_all_paths |= param_bit;
                }
                if (!valid) break;
            }

            if (@import("builtin").mode == .debug) outcome_scratch_entries += bit_escape_discriminants.len;
            for (bit_escape_discriminants, 0..) |discriminant, stmt_index| {
                if (discriminant == .none) continue;
                const old = escape_discriminants[stmt_index];
                if (old == .none) {
                    escape_discriminants[stmt_index] = discriminant;
                } else if (old != discriminant) {
                    escape_discriminants[stmt_index] = .ambiguous;
                    escape_masks[stmt_index] = 0;
                    continue;
                }
                if (discriminant != .ambiguous and bit_escape_units[stmt_index].handedBack(worst_handed_back)) {
                    escape_masks[stmt_index] |= param_bit;
                }
            }
            solved_param_count += 1;
        }

        if (!valid or accum.count() == 0) {
            continue;
        }

        // A complete table can still return no ownership unit on any path.
        // Such a convention is identical to the base and cannot be demanded;
        // do not publish it as a variant capability or duplicate its liveness.
        var restituted_params: arc_sig.ParamMask = 0;
        var capabilities = accum.valueIterator();
        while (capabilities.next()) |outcome| restituted_params |= outcome.remaining_on_all_paths;
        if (restituted_params == 0) continue;

        const start = all_outcomes.items.len;
        var iter = accum.iterator();
        while (iter.next()) |entry| {
            try all_outcomes.append(allocator, .{
                .discriminant = entry.key_ptr.*,
                .restituted_params = entry.value_ptr.remaining_on_all_paths,
            });
        }
        std.mem.sort(arc_sig.Outcome, all_outcomes.items[start..], {}, outcomeLessThan);
        solution.available_outcome_spans[proc_index] = .{
            .start = std.math.cast(u32, start) orelse solveInvariant("ARC outcome table exceeded its span representation"),
            .len = std.math.cast(u32, all_outcomes.items.len - start) orelse solveInvariant("ARC outcome table exceeded its span representation"),
        };
        if (@import("builtin").mode == .debug) outcome_scratch_entries += escape_discriminants.len;
        for (escape_discriminants, 0..) |maybe_discriminant, stmt_index| {
            const discriminant = maybe_discriminant.single() orelse continue;
            const outcome = accum.get(@intCast(discriminant)) orelse
                solveInvariant("ARC outcome escape named an unreturned discriminant");
            solution.restitution_params_by_stmt[@backingInt(proc_stmts[stmt_index])] = escape_masks[stmt_index] & outcome.remaining_on_all_paths;
        }
    }

    solution.outcomes = try all_outcomes.toOwnedSlice(allocator);
}

/// Append the outcome table an external procedure's object published with
/// its outcome-restitution variant (`LIR.LirProcSpec.rc_outcomes`) and
/// record it as the procedure's available span; a procedure that publishes
/// none keeps an empty span.
fn appendPublishedOutcomes(
    allocator: Allocator,
    store: *const LirStore,
    proc: LIR.LirProcSpec,
    all_outcomes: *std.ArrayList(arc_sig.Outcome),
    span: *arc_sig.OutcomeSpan,
) Allocator.Error!void {
    const words = store.getU32Span(proc.rc_outcomes);
    const word_count = GuardedList.borrowLen(words);
    if (word_count == 0) return;
    if (word_count % 2 != 0) solveInvariant("ARC read a published outcome table with an incomplete row");
    const start = all_outcomes.items.len;
    var restituted: arc_sig.ParamMask = 0;
    var row: usize = 0;
    while (row < word_count) : (row += 2) {
        const mask = std.math.cast(arc_sig.ParamMask, GuardedList.at(words, row + 1)) orelse
            solveInvariant("ARC read a published outcome row naming an untracked parameter");
        const outcome: arc_sig.Outcome = .{ .discriminant = GuardedList.at(words, row), .restituted_params = mask };
        if (all_outcomes.items.len > start and !outcomeLessThan({}, all_outcomes.items[all_outcomes.items.len - 1], outcome)) {
            solveInvariant("ARC read a published outcome table out of discriminant order");
        }
        restituted |= outcome.restituted_params;
        try all_outcomes.append(allocator, outcome);
    }
    if (restituted == 0) solveInvariant("ARC read a published outcome table that restitutes nothing");
    span.* = .{ .start = @intCast(start), .len = @intCast(all_outcomes.items.len - start) };
}

/// Allocation demand over the already-lifted occurrence inventory. Each local
/// enters the worklist once, and pure alias edges are followed once. Only
/// independently copied list descriptors and struct representations qualify:
/// a struct alias read only for fields holding no refcounted data
/// (`readsOnlyInlineRepresentation`) records no allocation demand. Other
/// projections still require their container at the read, and call/join
/// boundaries keep their contracts.
const RepresentationAnalysis = struct {
    aliases: std.bit_set.DynamicBitSetUnmanaged,
    list_fields: std.bit_set.DynamicBitSetUnmanaged,

    fn deinit(self: *RepresentationAnalysis, allocator: Allocator) void {
        self.aliases.deinit(allocator);
        self.list_fields.deinit(allocator);
    }
};

fn solveRepresentationAliases(solver: *const Solver, layouts: *const layout_mod.Store) SolveError!RepresentationAnalysis {
    const allocator = solver.allocator;
    const domain = solver.domain;
    const count = domain.arc_to_local.len;
    var aliases = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    errdefer aliases.deinit(allocator);
    var list_fields = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    errdefer list_fields.deinit(allocator);
    const field_sources = try allocator.alloc(OptionalU32, count);
    defer allocator.free(field_sources);
    @memset(field_sources, .none);
    var required = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    defer required.deinit(allocator);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (solver.alias_source, 0..) |maybe_source, target| {
        const source = maybe_source.get() orelse continue;
        if (solver.defs[target] != .borrow_capable or solver.join_param.isSet(target)) continue;
        const target_layout = layouts.getLayout(solver.store.getLocal(@fromBackingInt(@intCast(domain.localAt(@intCast(target))))).layout_idx);
        const source_layout = layouts.getLayout(solver.store.getLocal(@fromBackingInt(@intCast(domain.localAt(source)))).layout_idx);
        if ((target_layout.tag == .list or target_layout.tag == .list_of_zst) and
            (source_layout.tag == .list or source_layout.tag == .list_of_zst)) aliases.set(target);
        // A struct alias whose every use reads only fields holding no
        // refcounted data, or closed list fields whose own uses are
        // representation-only, copies the struct's inline bytes and needs none
        // of its units.
        if (target_layout.tag == .struct_ and source_layout.tag == .struct_) aliases.set(target);
    }
    for (solver.unique_facts.items) |fact| switch (fact) {
        .field_repr => |repr| {
            const target = domain.indexOf(repr.target) orelse continue;
            if (solver.defs[target] != .borrow_capable or solver.join_param.isSet(target)) continue;
            const source = domain.indexOf(repr.source) orelse continue;
            list_fields.set(target);
            field_sources[target] = .some(source);
        },
        .alias, .join_target, .join_incoming, .consume, .destroy, .read => {},
    };
    const Seed = struct {
        fn add(s: *const Solver, bits: *std.bit_set.DynamicBitSetUnmanaged, queue: *std.ArrayList(u32), local: LIR.LocalId) SolveError!void {
            const index = s.domain.indexOf(local) orelse return;
            if (bits.isSet(index)) return;
            bits.set(index);
            try queue.append(s.allocator, index);
        }
    };
    for (solver.unique_facts.items) |fact| switch (fact) {
        .destroy, .read, .join_target => |local| try Seed.add(solver, &required, &work, local),
        .consume => |consume| try Seed.add(solver, &required, &work, consume.local),
        .alias => |alias| {
            const target = domain.indexOf(alias.target);
            if (target == null or !aliases.isSet(target.?)) try Seed.add(solver, &required, &work, alias.source);
        },
        .field_repr => |repr| {
            const target = domain.indexOf(repr.target);
            if (target == null or !list_fields.isSet(target.?)) try Seed.add(solver, &required, &work, repr.source);
        },
        .join_incoming => |incoming| try Seed.add(solver, &required, &work, incoming.source),
    };
    for (solver.unique_calls.items) |call| {
        const args = solver.store.getLocalSpan(call.args);
        for (0..GuardedList.borrowLen(args)) |index| try Seed.add(solver, &required, &work, GuardedList.at(args, index));
    }
    while (work.pop()) |target| {
        if (aliases.isSet(target)) {
            if (solver.alias_source[target].get()) |source| try Seed.add(solver, &required, &work, @fromBackingInt(@intCast(domain.localAt(source))));
        }
        if (list_fields.isSet(target)) {
            if (field_sources[target].get()) |source| try Seed.add(solver, &required, &work, @fromBackingInt(@intCast(domain.localAt(source))));
        }
    }
    required.toggleAll();
    aliases.setIntersection(required);
    list_fields.setIntersection(required);
    return .{ .aliases = aliases, .list_fields = list_fields };
}

const BindingResult = struct {
    borrowed: std.bit_set.DynamicBitSetUnmanaged,
    /// Each borrowed local's primary anchor (an owned anchor when it has
    /// one), the local itself when it is owned, a borrowed parameter, or a
    /// borrow with no anchor.
    leader: []u32,
    /// The anchors beyond `leader` of each borrowed local with several,
    /// as ranges of `extra_items`.
    extras: std.AutoHashMapUnmanaged(u32, SourceRange) = .empty,
    extra_items: std.ArrayList(u32) = .empty,
    /// Every local a borrowed join parameter or several-lender call result
    /// borrows through: its definitions' lenders and their lender chains
    /// down to the anchors.
    merge_lender: std.bit_set.DynamicBitSetUnmanaged = .{},

    fn deinit(self: *BindingResult, allocator: Allocator) void {
        self.borrowed.deinit(allocator);
        allocator.free(self.leader);
        self.extras.deinit(allocator);
        self.extra_items.deinit(allocator);
        self.merge_lender.deinit(allocator);
    }

    fn extrasOf(self: *const BindingResult, local: u32) []const u32 {
        if (self.extras.count() == 0) return &.{};
        const range = self.extras.get(local) orelse return &.{};
        return self.extra_items.items[range.start..][0..range.len];
    }
};

const TailCallTable = struct {
    offsets: []u32,
    lens: []u32,
    facts: []TailCallLifetime,

    fn deinit(self: *TailCallTable, allocator: Allocator) void {
        allocator.free(self.offsets);
        allocator.free(self.lens);
        allocator.free(self.facts);
    }
};

/// Anchor sets of the binding solve, interned. A `Ref` is the empty set, a
/// single anchor, or a row of `items` holding two or more sorted anchors.
const AnchorSets = struct {
    const Ref = enum(u32) {
        empty = 0,
        _,

        const single_bit: u32 = 1 << 31;

        fn single(anchor: u32) Ref {
            std.debug.assert(anchor < single_bit);
            return @fromBackingInt(@intCast(anchor | single_bit));
        }
    };

    rows: std.ArrayList(SourceRange) = .empty,
    items: std.ArrayList(u32) = .empty,
    scratch: std.ArrayList(u32) = .empty,

    fn deinit(self: *AnchorSets, allocator: Allocator) void {
        self.rows.deinit(allocator);
        self.items.deinit(allocator);
        self.scratch.deinit(allocator);
    }

    fn reset(self: *AnchorSets) void {
        self.rows.clearRetainingCapacity();
        self.items.clearRetainingCapacity();
    }

    fn members(self: *const AnchorSets, ref: Ref, single: *[1]u32) []const u32 {
        const raw = @backingInt(ref);
        if (raw == 0) return &.{};
        if ((raw & Ref.single_bit) != 0) {
            single[0] = raw & ~Ref.single_bit;
            return single[0..1];
        }
        const range = self.rows.items[raw - 1];
        return self.items.items[range.start..][0..range.len];
    }

    fn eql(self: *const AnchorSets, a: Ref, b: Ref) bool {
        if (a == b) return true;
        var a_single: [1]u32 = undefined;
        var b_single: [1]u32 = undefined;
        return std.mem.eql(u32, self.members(a, &a_single), self.members(b, &b_single));
    }

    /// Interns the union of the sets gathered in `scratch`.
    fn internScratch(self: *AnchorSets, allocator: Allocator) Allocator.Error!Ref {
        const gathered = self.scratch.items;
        std.mem.sort(u32, gathered, {}, std.sort.asc(u32));
        var len: usize = 0;
        for (gathered) |anchor| {
            if (len != 0 and gathered[len - 1] == anchor) continue;
            gathered[len] = anchor;
            len += 1;
        }
        if (len == 0) return .empty;
        if (len == 1) return Ref.single(gathered[0]);
        const start: u32 = @intCast(self.items.items.len);
        try self.items.appendSlice(allocator, gathered[0..len]);
        try self.rows.append(allocator, .{ .start = start, .len = @intCast(len) });
        return @fromBackingInt(@intCast(@as(u32, @intCast(self.rows.items.len))));
    }
};

/// Appends the lenders of `index`'s definition when the binding qualifies to
/// borrow under the current definitions and demands, and reports whether it
/// does. A join parameter qualifies when nothing demands it, it is
/// initialized on every entry, and each definition writing it borrows or is
/// immortal; its lenders are the union of theirs.
fn appendBorrowSources(solver: *const Solver, index: u32, sources: *std.ArrayList(u32)) Allocator.Error!bool {
    const allocator = solver.allocator;
    const start = sources.items.len;
    if (solver.join_param.isSet(index)) {
        if (solver.demand[index] or solver.maybe_uninitialized_join_param.isSet(index)) return false;
        for (solver.join_defs.items[solver.join_def_offsets[index]..solver.join_def_offsets[index + 1]]) |def| {
            switch (def.kind) {
                .borrow_capable => |source| if (source != index) try sources.append(allocator, source),
                .borrow_many => |range| try sources.appendSlice(allocator, solver.many_sources.items[range.start..][0..range.len]),
                .immortal => {},
                .none, .multi, .fresh => {
                    sources.shrinkRetainingCapacity(start);
                    return false;
                },
            }
        }
        return true;
    }
    if (solver.demand[index] and !isDynamicView(solver, index)) return false;
    switch (solver.defs[index]) {
        .borrow_capable => |source| try sources.append(allocator, source),
        .borrow_many => |range| try sources.appendSlice(allocator, solver.many_sources.items[range.start..][0..range.len]),
        .immortal => {},
        .none, .multi, .fresh => return false,
    }
    return true;
}

/// Whether an owned local can anchor borrows: it is bound exactly once, or
/// it is a join parameter initialized on every entry.
fn anchorCapable(solver: *const Solver, index: u32) bool {
    return leaderIsInitializedJoinParam(solver, index) or solver.defs[index].boundOnce();
}

/// Whether the owned `anchor` is bound outside every join that binds the
/// join parameter `param`: no statement binding it is one of those joins or
/// inside one's body or remainder. A procedure parameter is bound before
/// every statement.
fn anchorBoundOutsideJoins(solver: *const Solver, anchor: u32, param: u32) bool {
    const join = solver.def_stmt[param].get() orelse solveInvariant("ARC join parameter had no binding join");
    if (boundInsideJoin(solver, anchor, join)) return false;
    const extra = solver.extra_param_joins.get(param) orelse return true;
    for (extra.items) |extra_join| {
        if (boundInsideJoin(solver, anchor, extra_join)) return false;
    }
    return true;
}

/// Whether a statement binding `anchor` is `join` or inside its body or
/// remainder.
fn boundInsideJoin(solver: *const Solver, anchor: u32, join: u32) bool {
    const bound = solver.def_stmt[anchor].get() orelse return false;
    if (stmtInsideJoin(solver, bound, join)) return true;
    const extra = solver.extra_param_joins.get(anchor) orelse return false;
    for (extra.items) |extra_join| {
        if (stmtInsideJoin(solver, extra_join, join)) return true;
    }
    return false;
}

/// Whether some path reaches `stmt` as `join` itself or inside its body or
/// remainder.
fn stmtInsideJoin(solver: *const Solver, stmt: u32, join: u32) bool {
    if (stmt == join) return true;
    if (solver.enclosing_join[stmt].get()) |enclosing| {
        if (stmtInsideJoin(solver, enclosing, join)) return true;
    }
    const extra = solver.extra_enclosing_joins.get(stmt) orelse return false;
    for (extra.items) |context| {
        const enclosing = context.get() orelse continue;
        if (stmtInsideJoin(solver, enclosing, join)) return true;
    }
    return false;
}

/// The walk that records the innermost join around each reachable statement
/// on every path to it (`Solver.enclosing_join`). Statements are shared
/// between paths, so a statement can be reached inside different joins; each
/// distinct innermost join is recorded once, and the statements after it are
/// visited once per distinct innermost join reaching them.
const EnclosingJoinWalk = struct {
    reached: std.bit_set.DynamicBitSetUnmanaged,
    work: std.ArrayList(Visit) = .empty,
    successors: std.ArrayList(LIR.CFStmtId) = .empty,

    const Visit = struct { stmt: LIR.CFStmtId, enclosing: OptionalU32 };

    fn init(allocator: Allocator, stmt_count: usize) Allocator.Error!EnclosingJoinWalk {
        return .{ .reached = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, stmt_count) };
    }

    fn deinit(self: *EnclosingJoinWalk, allocator: Allocator) void {
        self.reached.deinit(allocator);
        self.work.deinit(allocator);
        self.successors.deinit(allocator);
    }

    /// Records `enclosing` as an innermost join around `stmt`, returning
    /// whether it was not recorded before.
    fn note(self: *EnclosingJoinWalk, solver: *Solver, stmt_index: u32, enclosing: OptionalU32) Allocator.Error!bool {
        if (!self.reached.isSet(stmt_index)) {
            self.reached.set(stmt_index);
            solver.enclosing_join[stmt_index] = enclosing;
            return true;
        }
        if (solver.enclosing_join[stmt_index] == enclosing) return false;
        const entry = try solver.extra_enclosing_joins.getOrPut(solver.allocator, stmt_index);
        if (!entry.found_existing) entry.value_ptr.* = .empty;
        if (std.mem.findScalar(OptionalU32, entry.value_ptr.items, enclosing) != null) return false;
        try entry.value_ptr.append(solver.allocator, enclosing);
        return true;
    }

    /// The innermost join around the successors of `stmt` when `enclosing`
    /// is the innermost join around `stmt`.
    fn inner(solver: *const Solver, stmt: LIR.CFStmtId, enclosing: OptionalU32) OptionalU32 {
        return if (solver.store.getCFStmtImmediate(stmt).* == .join) .some(@backingInt(stmt)) else enclosing;
    }

    /// Records `enclosing`, newly noted around the already walked `stmt`,
    /// around every statement after it.
    fn spread(self: *EnclosingJoinWalk, solver: *Solver, stmt: LIR.CFStmtId, enclosing: OptionalU32) SolveError!void {
        try self.pushSuccessors(solver, stmt, enclosing);
        while (self.work.pop()) |visit| {
            if (!try self.note(solver, @backingInt(visit.stmt), visit.enclosing)) continue;
            try self.pushSuccessors(solver, visit.stmt, visit.enclosing);
        }
    }

    fn pushSuccessors(self: *EnclosingJoinWalk, solver: *Solver, stmt: LIR.CFStmtId, enclosing: OptionalU32) SolveError!void {
        const allocator = solver.allocator;
        const successor_enclosing = inner(solver, stmt, enclosing);
        self.successors.clearRetainingCapacity();
        try body_clone.appendSuccessorsInOrder(solver.store, &self.successors, stmt, allocator, .{ .switch_edges = .arms_first });
        for (self.successors.items) |successor| try self.work.append(allocator, .{ .stmt = successor, .enclosing = successor_enclosing });
    }
};

/// Solves every local's binding mode and anchors against the current
/// definitions and demands (design.md "ARC Borrow Inference"). A
/// qualifying binding borrows when each of its lenders is itself borrowed or
/// is an owned local that can anchor; its anchors are the union of its
/// lenders' (an owned lender anchors itself), found as the least fixpoint
/// over back edges. A borrowed join parameter whose anchors include an owned
/// local bound inside its join is owned instead, and the anchors are solved
/// again, until no join parameter changes.
fn resolveBindings(solver: *Solver) SolveError!BindingResult {
    const allocator = solver.allocator;
    const local_count = solver.domain.arc_to_local.len;
    var result: BindingResult = .{
        .borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count),
        .leader = &.{},
    };
    errdefer result.deinit(allocator);
    result.leader = try allocator.alloc(u32, local_count);
    for (result.leader, 0..) |*entry, index| entry.* = @intCast(index);
    result.merge_lender = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    try solveBindingRegion(solver, &result, null);
    return result;
}

/// Each binding's possible borrowers: the bindings whose definitions borrow
/// through it under some solved return signature. A call result may borrow
/// from any of its call's arguments, and every other definition is fixed
/// once the facts are collected.
fn borrowDependents(solver: *const Solver) SolveError!collections.csr.Csr {
    const allocator = solver.allocator;
    const local_count = solver.domain.arc_to_local.len;
    const Edge = struct { source: u32, dependent: u32 };
    var edges = std.ArrayList(Edge).empty;
    defer edges.deinit(allocator);
    const Collect = struct {
        allocator: Allocator,
        edges: *std.ArrayList(Edge),
        fn edge(self: @This(), source: u32, dependent: u32) Allocator.Error!void {
            try self.edges.append(self.allocator, .{ .source = source, .dependent = dependent });
        }
    };
    try visitPossibleBorrows(solver, Collect{ .allocator = allocator, .edges = &edges });
    const starts = try allocator.alloc(u32, local_count + 1);
    errdefer allocator.free(starts);
    @memset(starts, 0);
    for (edges.items) |edge| starts[edge.source + 1] += 1;
    for (1..starts.len) |index| starts[index] += starts[index - 1];
    const targets = try allocator.alloc(u32, starts[local_count]);
    errdefer allocator.free(targets);
    // Fill each source's row from its start, advancing `starts[source]` to
    // its end, then shift the starts back.
    for (edges.items) |edge| {
        targets[starts[edge.source]] = edge.dependent;
        starts[edge.source] += 1;
    }
    var index = local_count;
    while (index > 0) : (index -= 1) starts[index] = starts[index - 1];
    starts[0] = 0;
    return .{ .starts = starts, .targets = targets };
}

/// Visits each edge from a source to a binding that may borrow through it
/// under some solved return signature: the binding's definitions' sources,
/// and every argument of a call that defines it.
fn visitPossibleBorrows(solver: *const Solver, visitor: anytype) Allocator.Error!void {
    var scratch = std.ArrayList(u32).empty;
    defer scratch.deinit(solver.allocator);
    for (0..solver.domain.arc_to_local.len) |index| {
        scratch.clearRetainingCapacity();
        try appendDefSources(solver, @intCast(index), &scratch);
        for (scratch.items) |source| try visitor.edge(source, @intCast(index));
    }
    for (solver.unique_calls.items) |call| {
        const target = solver.domain.indexOf(call.target) orelse continue;
        try visitCallArgs(solver, call, target, visitor);
    }
    for (solver.join_defs.items) |def| {
        const call = def.call.get() orelse continue;
        try visitCallArgs(solver, solver.unique_calls.items[call], def.param, visitor);
    }
}

fn visitCallArgs(solver: *const Solver, call: UniqueCallFact, dependent: u32, visitor: anytype) Allocator.Error!void {
    const args = solver.store.getLocalSpan(call.args);
    for (0..GuardedList.borrowLen(args)) |position| {
        const arg_index = solver.domain.indexOf(GuardedList.at(args, position)) orelse continue;
        try visitor.edge(arg_index, dependent);
    }
}

/// Re-solves the bindings after the definitions or demands of `changed`
/// changed (or a parameter among them changed mode): exactly those
/// bindings and every binding that may borrow through them, transitively.
/// A binding outside that closure reads only lenders outside it, so its
/// solution stands.
fn updateBindings(
    solver: *Solver,
    updates: *BindingUpdates,
    binding: *BindingResult,
    changed: []const u32,
) SolveError!void {
    if (changed.len == 0) return;
    const allocator = solver.allocator;
    const dependents = try updates.prepare(solver);

    var region: BindingRegion = .{ .slots = updates.slots };
    defer region.deinit(allocator);
    for (changed) |local| try region.add(allocator, local);
    var next: usize = 0;
    while (next < region.members.items.len) : (next += 1) {
        const local = region.members.items[next];
        for (dependents.targets[dependents.starts[local]..dependents.starts[local + 1]]) |dependent| {
            try region.add(allocator, dependent);
        }
    }
    try solveBindingRegion(solver, binding, &region);

    if (builtin.mode == .debug) {
        var independent = try resolveBindings(solver);
        defer independent.deinit(allocator);
        if (!binding.borrowed.eql(independent.borrowed) or
            !std.mem.eql(u32, binding.leader, independent.leader))
        {
            solveInvariant("incremental binding update disagreed with independent solve");
        }
        for (0..binding.leader.len) |index| {
            if (!std.mem.eql(u32, binding.extrasOf(@intCast(index)), independent.extrasOf(@intCast(index)))) {
                solveInvariant("incremental binding update disagreed with independent solve");
            }
        }
    }
}

/// What incremental binding updates read, built by the first update that
/// re-solves anything: each binding's possible borrowers, and a slot column
/// that every region borrows and clears when it ends.
const BindingUpdates = struct {
    dependents: ?collections.csr.Csr = null,
    slots: []OptionalU32 = &.{},

    fn deinit(self: *BindingUpdates, allocator: Allocator) void {
        if (self.dependents) |dependents| {
            allocator.free(dependents.starts);
            allocator.free(dependents.targets);
        }
        allocator.free(self.slots);
    }

    fn prepare(self: *BindingUpdates, solver: *const Solver) SolveError!*const collections.csr.Csr {
        if (self.dependents == null) {
            const local_count = solver.domain.arc_to_local.len;
            const slots = try solver.allocator.alloc(OptionalU32, local_count);
            errdefer solver.allocator.free(slots);
            @memset(slots, .none);
            self.dependents = try borrowDependents(solver);
            self.slots = slots;
        }
        return &self.dependents.?;
    }
};

/// The bindings an incremental binding solve re-solves, each at its slot.
/// `slots` holds the slot of each member and none for every other binding.
const BindingRegion = struct {
    members: std.ArrayList(u32) = .empty,
    slots: []OptionalU32,

    fn deinit(self: *BindingRegion, allocator: Allocator) void {
        for (self.members.items) |local| self.slots[local] = .none;
        self.members.deinit(allocator);
    }

    fn add(self: *BindingRegion, allocator: Allocator, local: u32) Allocator.Error!void {
        if (self.slots[local] != .none) return;
        try self.members.append(allocator, local);
        self.slots[local] = .some(@intCast(self.members.items.len - 1));
    }
};

/// The anchors of the bindings a binding solve reads: each member's by its
/// slot, and each lender outside the region's as `BindingResult` holds it.
const SolveAnchors = struct {
    region: ?*const BindingRegion,
    by_slot: []AnchorSets.Ref,
    outside: std.AutoHashMapUnmanaged(u32, AnchorSets.Ref) = .empty,

    fn slotOf(self: *const SolveAnchors, local: u32) ?u32 {
        const region = self.region orelse return local;
        return region.slots[local].get();
    }

    fn get(self: *const SolveAnchors, local: u32) AnchorSets.Ref {
        if (self.slotOf(local)) |slot| return self.by_slot[slot];
        return self.outside.get(local) orelse solveInvariant("ARC binding solve read a lender with no anchors");
    }

    /// The anchors a binding lends to a borrow of it: a borrowed binding's
    /// own anchors, or the owned binding itself.
    fn lendSet(self: *const SolveAnchors, borrowed: *const std.bit_set.DynamicBitSetUnmanaged, lender: u32) AnchorSets.Ref {
        return if (borrowed.isSet(lender)) self.get(lender) else AnchorSets.Ref.single(lender);
    }
};

/// Solves bindings into `result`: every binding when `region` is null,
/// otherwise the region's members, reading the bindings outside it as
/// `result` already holds them. The region must hold every binding whose
/// definitions may borrow through one of its members.
fn solveBindingRegion(
    solver: *Solver,
    result: *BindingResult,
    region: ?*const BindingRegion,
) SolveError!void {
    const allocator = solver.allocator;
    const borrowed = &result.borrowed;
    const member_count = if (region) |members| members.members.items.len else solver.domain.arc_to_local.len;
    if (region) |members| {
        for (members.members.items) |local| {
            borrowed.unset(local);
            result.leader[local] = local;
            _ = result.extras.remove(local);
        }
    }

    // Each qualifying member's lenders, flat by slot.
    const source_offsets = try allocator.alloc(u32, member_count + 1);
    defer allocator.free(source_offsets);
    var sources = std.ArrayList(u32).empty;
    defer sources.deinit(allocator);
    source_offsets[0] = 0;
    for (0..member_count) |slot| {
        const local = memberAt(region, slot);
        if (paramIsBorrowed(solver, local) or try appendBorrowSources(solver, local, &sources)) borrowed.set(local);
        source_offsets[slot + 1] = @intCast(sources.items.len);
    }

    // A binding with a lender that is owned and cannot anchor owns its
    // unit. It is itself bound once, so no binding lending from it changes.
    for (0..member_count) |slot| {
        const local = memberAt(region, slot);
        if (!borrowed.isSet(local) or paramIsBorrowed(solver, local)) continue;
        for (sources.items[source_offsets[slot]..source_offsets[slot + 1]]) |source| {
            if (borrowed.isSet(source) or anchorCapable(solver, source)) continue;
            borrowed.unset(local);
            break;
        }
    }

    var anchors: SolveAnchors = .{
        .region = region,
        .by_slot = try allocator.alloc(AnchorSets.Ref, member_count),
    };
    defer allocator.free(anchors.by_slot);
    defer anchors.outside.deinit(allocator);

    // The members borrowing from each member, by slot.
    const dependents = dependents: {
        if (region == null) break :dependents try collections.csr.transpose(allocator, source_offsets, sources.items);
        const lender_offsets = try allocator.alloc(u32, member_count + 1);
        defer allocator.free(lender_offsets);
        var lender_slots = std.ArrayList(u32).empty;
        defer lender_slots.deinit(allocator);
        lender_offsets[0] = 0;
        for (0..member_count) |slot| {
            for (sources.items[source_offsets[slot]..source_offsets[slot + 1]]) |source| {
                const lender_slot = anchors.slotOf(source) orelse continue;
                try lender_slots.append(allocator, lender_slot);
            }
            lender_offsets[slot + 1] = @intCast(lender_slots.items.len);
        }
        break :dependents try collections.csr.transpose(allocator, lender_offsets, lender_slots.items);
    };
    defer allocator.free(dependents.starts);
    defer allocator.free(dependents.targets);

    var sets: AnchorSets = .{};
    defer sets.deinit(allocator);
    var queued = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, member_count);
    defer queued.deinit(allocator);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    while (true) {
        sets.reset();
        @memset(anchors.by_slot, .empty);
        // Lenders outside the region keep the anchors `result` holds.
        if (region != null) {
            anchors.outside.clearRetainingCapacity();
            for (sources.items) |lender| {
                if (anchors.slotOf(lender) != null or !borrowed.isSet(lender)) continue;
                const entry = try anchors.outside.getOrPut(allocator, lender);
                if (entry.found_existing) continue;
                entry.value_ptr.* = try heldAnchors(solver, result, &sets, lender);
            }
        }
        var slot = member_count;
        while (slot > 0) {
            slot -= 1;
            const local = memberAt(region, slot);
            if (!borrowed.isSet(local)) continue;
            if (paramIsBorrowed(solver, local)) {
                anchors.by_slot[slot] = AnchorSets.Ref.single(local);
                continue;
            }
            queued.set(slot);
            try work.append(allocator, @intCast(slot));
        }
        while (work.pop()) |current| {
            queued.unset(current);
            const lenders = sources.items[source_offsets[current]..source_offsets[current + 1]];
            const updated: AnchorSets.Ref = if (lenders.len == 1)
                anchors.lendSet(borrowed, lenders[0])
            else updated: {
                sets.scratch.clearRetainingCapacity();
                for (lenders) |lender| {
                    var single: [1]u32 = undefined;
                    try sets.scratch.appendSlice(allocator, sets.members(anchors.lendSet(borrowed, lender), &single));
                }
                break :updated try sets.internScratch(allocator);
            };
            if (sets.eql(updated, anchors.by_slot[current])) continue;
            anchors.by_slot[current] = updated;
            for (dependents.targets[dependents.starts[current]..dependents.starts[current + 1]]) |dependent| {
                if (!borrowed.isSet(memberAt(region, dependent)) or queued.isSet(dependent)) continue;
                queued.set(dependent);
                try work.append(allocator, dependent);
            }
        }

        var owned_any = false;
        for (0..member_count) |param_slot| {
            const param = memberAt(region, param_slot);
            if (!solver.join_param.isSet(param) or !borrowed.isSet(param)) continue;
            var single: [1]u32 = undefined;
            for (sets.members(anchors.by_slot[param_slot], &single)) |anchor| {
                if (paramIsBorrowed(solver, anchor) or anchorBoundOutsideJoins(solver, anchor, param)) continue;
                borrowed.unset(param);
                owned_any = true;
                break;
            }
        }
        if (!owned_any) break;
    }

    for (0..member_count) |slot| {
        const local = memberAt(region, slot);
        if (!borrowed.isSet(local) or paramIsBorrowed(solver, local)) continue;
        var single: [1]u32 = undefined;
        const held = sets.members(anchors.by_slot[slot], &single);
        if (held.len == 0) continue;
        var primary = held[0];
        for (held) |anchor| {
            if (!paramIsBorrowed(solver, anchor)) {
                primary = anchor;
                break;
            }
        }
        result.leader[local] = primary;
        if (held.len == 1) continue;
        const start: u32 = @intCast(result.extra_items.items.len);
        for (held) |anchor| {
            if (anchor != primary) try result.extra_items.append(allocator, anchor);
        }
        try result.extras.put(allocator, local, .{ .start = start, .len = @intCast(held.len - 1) });
    }
}

/// The binding at `slot`: the region's member there, or the binding with
/// that index when the solve covers every binding.
fn memberAt(region: ?*const BindingRegion, slot: usize) u32 {
    const members = region orelse return @intCast(slot);
    return members.members.items[slot];
}

/// The anchors `result` holds for a borrowed binding, interned into `sets`.
fn heldAnchors(solver: *const Solver, result: *const BindingResult, sets: *AnchorSets, local: u32) Allocator.Error!AnchorSets.Ref {
    if (paramIsBorrowed(solver, local)) return AnchorSets.Ref.single(local);
    const leader = result.leader[local];
    if (leader == local) return .empty;
    const extras = result.extrasOf(local);
    if (extras.len == 0) return AnchorSets.Ref.single(leader);
    sets.scratch.clearRetainingCapacity();
    try sets.scratch.append(solver.allocator, leader);
    try sets.scratch.appendSlice(solver.allocator, extras);
    return sets.internScratch(solver.allocator);
}

/// Marks every local a borrowed join parameter or several-lender call
/// result borrows through: its definitions' lenders and their lender chains
/// down to the anchors.
fn collectMergeLenders(solver: *const Solver, binding: *BindingResult) Allocator.Error!void {
    const allocator = solver.allocator;
    var sources = std.ArrayList(u32).empty;
    defer sources.deinit(allocator);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    var merges = binding.borrowed.iterator(.{});
    while (merges.next()) |index| {
        const local: u32 = @intCast(index);
        if (paramIsBorrowed(solver, local)) continue;
        if (!solver.join_param.isSet(local) and solver.defs[local] != .borrow_many) continue;
        try markMergeLenders(solver, binding, local, &sources, &work);
    }
    while (work.pop()) |local| {
        if (!binding.borrowed.isSet(local) or paramIsBorrowed(solver, local)) continue;
        try markMergeLenders(solver, binding, local, &sources, &work);
    }
}

/// Marks the lenders of the borrowed binding `local` as merge lenders and
/// queues each newly marked one.
fn markMergeLenders(
    solver: *const Solver,
    result: *BindingResult,
    local: u32,
    scratch: *std.ArrayList(u32),
    work: *std.ArrayList(u32),
) Allocator.Error!void {
    scratch.clearRetainingCapacity();
    _ = try appendBorrowSources(solver, local, scratch);
    for (scratch.items) |source| {
        if (result.merge_lender.isSet(source)) continue;
        result.merge_lender.set(source);
        try work.append(solver.allocator, source);
    }
}

/// Builds the exact lifetime boundary facts for recursive tail calls after
/// parameter modes and borrowed-return lenders are final. A borrowed argument
/// outlives frame replacement exactly when its solved lender is a borrowed
/// entry parameter of this caller. Every other represented RC argument names
/// the local that must carry an ownership unit into a mandatory callee
/// variant.
fn buildTailCallTable(
    solver: *const Solver,
    binding: *const BindingResult,
) SolveError!TailCallTable {
    const allocator = solver.allocator;
    const proc_count = solver.sigs.len;
    const offsets = try allocator.alloc(u32, proc_count);
    errdefer allocator.free(offsets);
    const lens = try allocator.alloc(u32, proc_count);
    errdefer allocator.free(lens);
    @memset(lens, 0);

    for (solver.direct_calls.items) |call| {
        if (!call.tail) continue;
        if (solver.scc[call.caller] != solver.scc[@backingInt(call.callee)]) continue;
        lens[call.caller] += 1;
    }

    var fact_count: u32 = 0;
    for (lens, 0..) |len, proc_index| {
        offsets[proc_index] = fact_count;
        fact_count += len;
    }
    const facts = try allocator.alloc(TailCallLifetime, fact_count);
    errdefer allocator.free(facts);
    const fill = try allocator.dupe(u32, offsets);
    defer allocator.free(fill);

    for (solver.direct_calls.items) |call| {
        if (!call.tail) continue;
        if (solver.scc[call.caller] != solver.scc[@backingInt(call.callee)]) continue;

        var fact = TailCallLifetime{ .stmt = call.stmt, .frame_call = tailFrameCall(solver.store, call) };
        const args = solver.store.getLocalSpan(call.args);
        const params = solver.store.getLocalSpan(solver.store.getProcSpecImmediate(call.callee).args);
        for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
            if (solver.layouts.layoutHoldsHole(solver.store.getLocal(GuardedList.at(params, position)).layout_idx)) {
                fact.bytes_only_params |= arc_sig.paramBit(position).?;
                continue;
            }
            const argument = solver.domain.indexOf(GuardedList.at(args, position)) orelse continue;
            if (!binding.borrowed.isSet(argument)) continue;
            // A borrow of several anchors outlives the frame only through
            // all of them, which one anchoring position cannot name.
            if (binding.extrasOf(argument).len != 0) continue;
            const leader = binding.leader[argument];
            if (!paramIsBorrowed(solver, leader)) continue;
            if (solver.param_proc[leader] != OptionalU32.some(call.caller)) continue;
            const anchor = solver.param_position.get(leader);
            if (anchor >= arc_sig.tracked_param_count) continue;
            fact.anchor_params[position] = .some(@intCast(anchor));
        }

        facts[fill[call.caller]] = fact;
        fill[call.caller] += 1;
    }

    for (offsets, lens) |offset, len| {
        const start: usize = @intCast(offset);
        const count: usize = @intCast(len);
        std.mem.sort(TailCallLifetime, facts[start..][0..count], {}, tailCallLifetimeLessThan);
    }

    return .{ .offsets = offsets, .lens = lens, .facts = facts };
}

/// The storage proof is independent of the ownership of a parameter's
/// contents. It applies to every position, not just the tracked RC prefix.
fn tailFrameCall(store: *const LirStore, call: DirectCallFact) LIR.FrameCall {
    const caller = store.getProcSpecImmediate(@fromBackingInt(call.caller));
    const callee = store.getProcSpecImmediate(call.callee);
    if (caller.abi != .roc or callee.abi != .roc or callee.hosted.get() != null or
        store.getLocal(call.target).layout_idx != caller.ret_layout or callee.ret_layout != caller.ret_layout)
        return .ordinary;
    const params = store.getLocalSpan(callee.args);
    const args = store.getLocalSpan(call.args);
    for (0..params.len) |i| {
        if (store.localDyn(GuardedList.at(params, i)) == null) continue;
        const arg = store.localDyn(GuardedList.at(args, i)) orelse return .relocate;
        if (arg.storage != .param) return .relocate;
    }
    return .forward;
}

fn tailCallLifetimeLessThan(_: void, left: TailCallLifetime, right: TailCallLifetime) bool {
    return @backingInt(left.stmt) < @backingInt(right.stmt);
}

test "issue 13364: check frame views and closed slots beyond the RC prefix" {
    const allocator = std.testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, .native);
    defer layouts.deinit();
    const dynamic = try layouts.dynamicLayout();
    const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const target = try store.addLocal(.{ .layout_idx = .u64 });
    const param = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .param } });
    var args: [arc_sig.tracked_param_count + 1]LIR.LocalId = undefined;
    for (args[0 .. args.len - 1]) |*arg| arg.* = try store.addLocal(.{ .layout_idx = .u64 });
    args[args.len - 1] = param;
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&args),
        .ret_layout = .u64,
    }, .none);
    const view = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .view } });
    const frame = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .frame } });
    for ([_]LIR.LocalId{ param, view, frame, target }, [_]LIR.FrameCall{ .forward, .relocate, .relocate, .relocate }) |source, expected| {
        args[args.len - 1] = source;
        const call_args = try store.addLocalSpan(&args);
        const ret = try store.addCFStmt(.{ .ret = .{ .value = target } }, .test_fixture);
        const stmt = try store.addCFStmt(.{ .assign_call = .{ .target = target, .proc = proc, .args = call_args, .next = ret } }, .test_fixture);
        try std.testing.expectEqual(expected, tailFrameCall(&store, .{
            .caller = @backingInt(proc),
            .callee = proc,
            .args = call_args,
            .target = target,
            .stmt = stmt,
            .tail = true,
        }));
    }
}

fn paramIsBorrowed(solver: *const Solver, local_index: u32) bool {
    const proc_index = solver.param_proc[local_index].get() orelse return false;
    const position = solver.param_position.get(local_index);
    if (position >= arc_sig.tracked_param_count) return false;
    return solver.sigs[proc_index].paramMode(position) == .borrowed;
}

/// A dynamic view is an address inside its base's storage, which may be a
/// recursion box or a list's bytes. Holding a unit of the viewed value keeps
/// that value's contents alive, not those bytes, so a view stays borrowed
/// until its last read and each owning use retains what it reads.
fn isDynamicView(solver: *const Solver, index: u32) bool {
    const local: LIR.LocalId = @fromBackingInt(solver.domain.localAt(index));
    const dyn = solver.store.getLocal(local).dyn orelse return false;
    return dyn.storage == .view;
}

/// A join parameter carries exactly one ownership unit into the join body at
/// every jump, so it anchors borrows just like an owned local bound once.
/// A borrow anchored on it joins the parameter's liveness group: every read of
/// the borrow keeps the parameter's group live, so emission releases the
/// parameter only after the last read of the parameter or of any borrow it
/// anchors, and anchoring emits no retain/release pair. A maybe-uninitialized
/// join parameter may hold no unit on some entry, so it cannot anchor a borrow.
fn leaderIsInitializedJoinParam(solver: *const Solver, index: u32) bool {
    return solver.join_param.isSet(index) and !solver.maybe_uninitialized_join_param.isSet(index);
}

/// Reports the borrowed-parameter lender mask when every `ret` in the body
/// returns a borrow whose anchors are all borrowed parameters of this proc,
/// ignoring the return occurrence's own demand. A proc whose every return is
/// an immortal borrow returns a borrow with no lender. Returns null when any
/// path returns an owned or foreign value, or when the proc returns nothing
/// refcounted.
fn retLenders(
    solver: *const Solver,
    binding: *const BindingResult,
    proc_index: usize,
) ?arc_sig.ParamMask {
    var lenders: arc_sig.ParamMask = 0;
    var returns_refcounted = false;
    const returns = solver.proc_returns.of(proc_index);
    for (returns) |value_local| {
        const value_index = solver.domain.indexOfRaw(value_local) orelse continue;
        returns_refcounted = true;
        // The returned value must be a borrow whose anchors are borrowed
        // parameters of this proc, and its only ownership demand may be the
        // return itself.
        if (!binding.borrowed.isSet(value_index)) return null;
        if (solver.demand[value_index]) return null;
        const leader = binding.leader[value_index];
        // A borrow with no anchor leads itself; a borrowed parameter is its
        // own anchor.
        const anchorless = leader == value_index and !paramIsBorrowed(solver, value_index);
        if (anchorless) continue;
        lenders |= retLenderBit(solver, proc_index, leader) orelse return null;
        for (binding.extrasOf(value_index)) |anchor| {
            lenders |= retLenderBit(solver, proc_index, anchor) orelse return null;
        }
    }

    if (!returns_refcounted) return null;
    return lenders;
}

/// The signature bit of `anchor` when it is a borrowed tracked parameter of
/// `proc_index`, else null.
fn retLenderBit(solver: *const Solver, proc_index: usize, anchor: u32) ?arc_sig.ParamMask {
    if (!paramIsBorrowed(solver, anchor)) return null;
    if (solver.param_proc[anchor] != OptionalU32.some(@intCast(proc_index))) return null;
    return arc_sig.paramBit(solver.param_position.get(anchor));
}

/// Lifts each procedure's reachable ownership-neutral statements exactly
/// once. The lists are the producer-authored CFG projected into a stable
/// per-procedure inventory; pins, call SCCs, binding/signature facts,
/// visibility, uniqueness, returns, and joins all consume this same lift.
/// The same walk records each statement's enclosing joins.
fn liftReachableStatements(solver: *Solver) SolveError!void {
    var seen = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(solver.allocator, solver.store.cfStmtCount());
    defer seen.deinit(solver.allocator);
    var facts_seen = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(solver.allocator, solver.store.cfStmtCount());
    defer facts_seen.deinit(solver.allocator);
    var joins = try EnclosingJoinWalk.init(solver.allocator, solver.store.cfStmtCount());
    defer joins.deinit(solver.allocator);
    // The innermost join around each statement on `solver.stack`.
    var stack_enclosing = std.ArrayList(OptionalU32).empty;
    defer stack_enclosing.deinit(solver.allocator);

    for (0..solver.store.procSpecCount()) |proc_index| {
        const proc = solver.store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        const params = solver.store.getLocalSpan(proc.args);
        try solver.proc_stmts.open(solver.allocator);
        try solver.proc_returns.open(solver.allocator);
        try solver.proc_join_bodies.open(solver.allocator);
        const body = proc.arcBody() orelse continue;
        for (0..GuardedList.borrowLen(params)) |param_index| {
            try solver.binding_facts.append(solver.allocator, .{ .fresh = GuardedList.at(params, param_index) });
        }
        const stmts = &solver.proc_stmts;
        solver.stack.clearRetainingCapacity();
        stack_enclosing.clearRetainingCapacity();
        try solver.stack.append(solver.allocator, body);
        try stack_enclosing.append(solver.allocator, .none);
        while (solver.stack.pop()) |current| {
            const enclosing = stack_enclosing.pop().?;
            const stmt_index = @backingInt(current);
            const new_enclosing = try joins.note(solver, stmt_index, enclosing);
            if (seen.isSet(stmt_index)) {
                if (new_enclosing) try joins.spread(solver, current, enclosing);
                continue;
            }
            seen.set(stmt_index);
            try solver.proc_stmts.append(solver.allocator, current);
            try liftProcStmtFacts(solver, @intCast(proc_index), current);
            if (!facts_seen.isSet(stmt_index)) {
                facts_seen.set(stmt_index);
                try liftSharedStmtFacts(solver, @intCast(proc_index), current);
            }
            const successors_start = solver.stack.items.len;
            try body_clone.appendSuccessorsInOrder(solver.store, &solver.stack, current, solver.allocator, .{ .switch_edges = .arms_first });
            try stack_enclosing.appendNTimes(solver.allocator, EnclosingJoinWalk.inner(solver, current, enclosing), solver.stack.items.len - successors_start);
        }
        for (stmts.openRows()) |stmt| seen.unset(@backingInt(stmt));
    }
    try solver.proc_stmts.close(solver.allocator);
    try solver.proc_returns.close(solver.allocator);
    try solver.proc_join_bodies.close(solver.allocator);
}

/// Projects facts whose identity includes the proc spec using a neutral body.
/// The same statement may be visited here for several procs; statement-local
/// definition and occurrence facts are separately lifted exactly once below.
fn liftProcStmtFacts(
    solver: *Solver,
    proc_index: u32,
    current: LIR.CFStmtId,
) SolveError!void {
    switch (solver.store.getCFStmtImmediate(current).*) {
        .assign_call => |assign| try solver.direct_calls.append(solver.allocator, .{
            .caller = proc_index,
            .stmt = current,
            .callee = assign.proc,
            .args = assign.args,
            .target = assign.target,
            .tail = blk: {
                const next = solver.store.getCFStmtImmediate(assign.next);
                break :blk next.* == .ret and next.ret.value == assign.target;
            },
        }),
        .assign_low_level => |assign| {
            const result: ?LIR.LocalId = if (assign.op.arcOwnedResultConsumesLender()) assign.target else null;
            const declared = solver.store.stmtRow(assign.rc_effect);
            const rc_effect = if (result != null) declared else inferenceRcEffect(solver, assign.op, declared);
            // A count query reads its operand's count without an in-place
            // path; only a consumed operand's check can mutate or copy.
            const checked = rc_effect.may_runtime_uniqueness_check_args & rc_effect.consume_args;
            if (checked == 0) return;
            const args = solver.store.getLocalSpan(assign.args);
            for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                if ((checked & (@as(u64, 1) << @as(u6, @intCast(position)))) == 0) continue;
                const arg = GuardedList.at(args, position);
                if (solver.domain.indexOf(arg) == null) continue;
                try solver.checked_consumes.append(solver.allocator, .{ .local = arg, .stmt = current, .proc = proc_index, .result = result });
            }
        },
        .ret => |ret_stmt| try solver.proc_returns.append(solver.allocator, @backingInt(ret_stmt.value)),
        .join => |join_stmt| {
            const joins = &solver.proc_join_bodies;
            const join_index: u32 = @intCast(joins.openRows().len);
            const stmt_index = @backingInt(current);
            if (solver.join_index_by_stmt[stmt_index] == .none) {
                solver.join_index_by_stmt[stmt_index] = .some(join_index);
            } else if (solver.join_index_by_stmt[stmt_index] != OptionalU32.some(join_index)) {
                solveInvariant("shared ARC join statement had different structural indices across proc specs");
            }
            try joins.append(solver.allocator, .{
                .id = join_stmt.id,
                .body = join_stmt.body,
            });
        },
        .jump => |jump_stmt| try solver.pending_jumps.append(solver.allocator, .{
            .proc = proc_index,
            .stmt = current,
            .target = jump_stmt.target,
        }),
        .switch_stmt => |switch_stmt| if (switch_stmt.continuation != null) {
            const stmt_index = @backingInt(current);
            const switch_index = solver.switch_count_by_proc[proc_index];
            if (solver.switch_index_by_stmt[stmt_index] == .none) {
                solver.switch_index_by_stmt[stmt_index] = .some(switch_index);
            } else if (solver.switch_index_by_stmt[stmt_index] != OptionalU32.some(switch_index)) {
                solveInvariant("shared ARC switch statement had different structural indices across proc specs");
            }
            solver.switch_count_by_proc[proc_index] += 1;
        },
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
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
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .crash,
        .dyn,
        => {},
    }
}

/// Resolves every lifted jump to the compact join index and per-join
/// contribution slot assigned by the same structural lift. Join ids are
/// producer identities, not an indexing domain; downstream ARC code only
/// consumes these dense indices.
fn resolveJumpIndices(solver: *Solver) Allocator.Error!void {
    // Each procedure's joins by id, so a jump finds its join without scanning
    // every join of its procedure. A repeated id is recorded, and is an
    // invariant violation only for a jump that targets it. The lift appends
    // jumps procedure by procedure, so one map serves each procedure in turn.
    const JoinSlot = struct { index: u32, repeated: bool };
    var join_slots = collections.DenseMap(LIR.JoinPointId, JoinSlot).init(solver.allocator);
    defer join_slots.deinit();
    var pending_index: usize = 0;
    for (0..solver.proc_join_bodies.procCount()) |proc_index| {
        const joins = solver.proc_join_bodies.ofMut(proc_index);
        join_slots.clearRetainingCapacity();
        for (joins, 0..) |join, join_index| {
            const entry = try join_slots.getOrPut(join.id);
            if (entry.found_existing) {
                entry.value_ptr.repeated = true;
            } else {
                entry.value_ptr.* = .{ .index = @intCast(join_index), .repeated = false };
            }
        }
        while (pending_index < solver.pending_jumps.items.len and
            solver.pending_jumps.items[pending_index].proc == proc_index) : (pending_index += 1)
        {
            const pending = solver.pending_jumps.items[pending_index];
            const slot = join_slots.get(pending.target) orelse
                solveInvariant("ARC jump targeted a join absent from its lifted procedure");
            if (slot.repeated) solveInvariant("ARC lift found duplicate join ids in one procedure");
            const join_index = slot.index;
            const join = &joins[join_index];
            const stmt_index = @backingInt(pending.stmt);
            if (solver.jump_target_join_index_by_stmt[stmt_index] == .none) {
                solver.jump_target_join_index_by_stmt[stmt_index] = .some(join_index);
                solver.jump_site_index_by_stmt[stmt_index] = .some(join.jump_count);
            } else if (solver.jump_target_join_index_by_stmt[stmt_index] != OptionalU32.some(join_index) or
                solver.jump_site_index_by_stmt[stmt_index] != OptionalU32.some(join.jump_count))
            {
                solveInvariant("shared ARC jump statement had different structural indices across proc specs");
            }
            join.jump_count += 1;
        }
    }
    if (pending_index != solver.pending_jumps.items.len) solveInvariant("ARC lift appended jumps out of procedure order");
}

/// Exact reachable statement set used by independent ARC certifier mirrors.
/// The main solver retains the stronger per-proc inventory from its one lift.
fn reachableStatementSet(
    allocator: Allocator,
    store: *const LirStore,
    only_proc: ?LIR.LirProcSpecId,
) SolveError!std.bit_set.DynamicBitSetUnmanaged {
    var reachable = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, store.cfStmtCount());
    errdefer reachable.deinit(allocator);
    var stack = std.ArrayList(LIR.CFStmtId).empty;
    defer stack.deinit(allocator);

    if (only_proc) |proc_id| {
        if (store.getProcSpecImmediate(proc_id).arcBody()) |body| try stack.append(allocator, body);
    } else {
        for (0..store.procSpecCount()) |proc_index| {
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            if (proc.arcBody()) |body| try stack.append(allocator, body);
        }
    }
    while (stack.pop()) |current| {
        const stmt_index = @backingInt(current);
        if (reachable.isSet(stmt_index)) continue;
        reachable.set(stmt_index);
        try body_clone.appendSuccessorsInOrder(store, &stack, current, allocator, .{ .switch_edges = .arms_first });
    }
    return reachable;
}

/// Collect one procedure's exact reachable statement inventory without a
/// store-wide statement bitset. Final-LIR certifiers reuse this inventory for
/// proc-local analyses whose sibling variants share source LocalIds.
pub fn collectProcStatements(
    allocator: Allocator,
    store: *const LirStore,
    body: LIR.CFStmtId,
    stmts: *std.ArrayList(LIR.CFStmtId),
) SolveError!void {
    stmts.clearRetainingCapacity();
    try appendProcStatements(allocator, store, body, stmts);
}

/// `collectProcStatements` onto the end of `stmts`, keeping its rows.
fn appendProcStatements(
    allocator: Allocator,
    store: *const LirStore,
    body: LIR.CFStmtId,
    stmts: *std.ArrayList(LIR.CFStmtId),
) SolveError!void {
    var visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer visited.deinit();
    var stack = std.ArrayList(LIR.CFStmtId).empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, body);

    while (stack.pop()) |current| {
        const entry = try visited.getOrPut(current);
        if (entry.found_existing) continue;
        try stmts.append(allocator, current);
        try body_clone.appendSuccessorsInOrder(store, &stack, current, allocator, .{ .switch_edges = .arms_first });
    }
}

fn collectAll(solver: *Solver) SolveError!void {
    @memset(solver.defs, .none);
    @memset(solver.demand, false);
    @memset(solver.alias_source, .none);

    // A join parameter is bound by every jump to its join. Each definition
    // that writes it is recorded on its own, so a parameter whose writes
    // all borrow can borrow from all of their lenders.
    var join_params = solver.join_param.iterator(.{});
    while (join_params.next()) |param| solver.defs[param] = .multi;
    for (solver.binding_facts.items) |fact| switch (fact) {
        .fresh => |local| if (try noteJoinDef(solver, local, .fresh, .none)) {} else noteDef(solver, local, .fresh),
        .multi => |local| if (solver.domain.indexOf(local)) |index| {
            if (!try noteJoinDef(solver, local, .{ .borrow_capable = index }, .none)) noteDef(solver, local, .multi);
        },
        .borrow => |borrow| if (solver.domain.indexOf(borrow.target) != null and solver.join_param.isSet(solver.domain.indexOf(borrow.target).?)) {
            const source = solver.domain.indexOf(borrow.source) orelse
                solveInvariant("ARC borrow source of a join parameter was outside the ARC-local domain");
            _ = try noteJoinDef(solver, borrow.target, .{ .borrow_capable = source }, .none);
        } else noteBorrowDef(solver, borrow.target, borrow.source),
        .immortal => |local| if (try noteJoinDef(solver, local, .immortal, .none)) {} else noteDef(solver, local, .immortal),
        .call_result => |call| if (try noteJoinDef(solver, call.target, .fresh, .some(call.call))) {} else noteDef(solver, call.target, .fresh),
        .alias, .join_write => |alias| noteAlias(solver, alias.target, alias.source),
        .demand => |local| noteDemand(solver, local),
        .consuming_result, .complete_projection, .aggregate_unit => {},
    };
    // Group the join definitions by parameter.
    const local_count = solver.defs.len;
    solver.join_def_offsets = try solver.allocator.alloc(u32, local_count + 1);
    @memset(solver.join_def_offsets, 0);
    for (solver.join_defs.items) |def| solver.join_def_offsets[def.param + 1] += 1;
    for (1..solver.join_def_offsets.len) |index| solver.join_def_offsets[index] += solver.join_def_offsets[index - 1];
    {
        const grouped = try solver.allocator.alloc(JoinDef, solver.join_defs.items.len);
        defer solver.allocator.free(grouped);
        const fill = try solver.allocator.dupe(u32, solver.join_def_offsets[0..local_count]);
        defer solver.allocator.free(fill);
        for (solver.join_defs.items) |def| {
            grouped[fill[def.param]] = def;
            fill[def.param] += 1;
        }
        @memcpy(solver.join_defs.items, grouped);
    }

    // Direct-call demands depend on the current optimistic parameter
    // signatures and compose with primitive ownership-flow demands. Tailness never changes the
    // ownership relation: same-SCC tail arguments get a separate exact
    // lifetime fact after borrowed-return lenders settle.
    for (solver.direct_calls.items) |call| {
        const callee_sig = solver.sigs[@backingInt(call.callee)];
        const selects_variant = !solver.pinned.isSet(@backingInt(call.callee)) and
            sharesEmissionUnit(solver.store, @fromBackingInt(call.caller), call.callee);
        const args = solver.store.getLocalSpan(call.args);
        for (0..GuardedList.borrowLen(args)) |position| {
            const arg = GuardedList.at(args, position);
            const argument = solver.domain.indexOf(arg) orelse continue;
            if (position < arc_sig.tracked_param_count) {
                const key = @backingInt(call.callee) * arc_sig.tracked_param_count + position;
                try solver.param_uses.append(solver.allocator, .{
                    .key = @intCast(key),
                    .argument = argument,
                    .selects_variant = selects_variant,
                });
            }
            if (callee_sig.paramMode(position) == .borrowed) continue;
            noteDemand(solver, arg);
        }
    }
}

/// Records one definition of a join parameter and reports whether `local`
/// is one; any other local's definition is the caller's to note.
fn noteJoinDef(solver: *Solver, local: LIR.LocalId, kind: DefKind, call: OptionalU32) Allocator.Error!bool {
    const index = solver.domain.indexOf(local) orelse return false;
    if (!solver.join_param.isSet(index)) return false;
    try solver.join_defs.append(solver.allocator, .{ .param = index, .kind = kind, .call = call });
    return true;
}

/// A demand on a same-value alias, on a join parameter written from a
/// value, or on a single-unit aggregate is a demand on the value it holds;
/// a consuming result and a complete projection carry their input's unit.
fn bindingOwnershipFlow(solver: *const Solver, fact: BindingFact) ?OwnershipFlow {
    return switch (fact) {
        .alias => |edge| if (solver.domain.indexOf(edge.target)) |target|
            if (solver.defs[target] != .multi) edge else null
        else
            null,
        .consuming_result, .complete_projection, .aggregate_unit, .join_write => |edge| edge,
        .fresh, .multi, .borrow, .demand, .immortal, .call_result => null,
    };
}

/// One write of a pure same-value alias into a local bound more than once (a
/// join parameter, or a result local each branch writes before returning
/// it), as dense indices: the local and the value the write names.
const MultiDefWrite = struct { target: u32, source: u32 };

fn multiDefWrite(solver: *const Solver, fact: BindingFact) ?MultiDefWrite {
    const edge = switch (fact) {
        .alias, .join_write => |edge| edge,
        .fresh, .multi, .borrow, .demand, .consuming_result, .complete_projection, .immortal, .aggregate_unit, .call_result => return null,
    };
    const target = solver.domain.indexOf(edge.target) orelse return null;
    if (solver.defs[target] != .multi) return null;
    const source = solver.domain.indexOf(edge.source) orelse return null;
    return .{ .target = target, .source = source };
}

/// Settles the borrowed-parameter lattice from the facts collected above.
/// A work item is one newly demanded local. Ownership-flow adjacency supplies
/// its source demands; a parameter that flips owned supplies the exact caller
/// arguments that depend on that signature bit.
/// The demand edges of the parameter-mode solve, built once from the
/// collected facts. Each tracked callee parameter position names the caller
/// arguments it demands when it becomes owned, and each local names the
/// locals its ownership flows from.
const ParamModeGraph = struct {
    offsets: []u32,
    edges: []u32,
    /// The rows of `edges` whose call may select an ownership variant of its
    /// callee.
    variant_edges: std.bit_set.DynamicBitSetUnmanaged,
    flow_offsets: []u32,
    flow_sources: []u32,

    // Compact the collected edge facts into dense offsets. This preserves
    // exact dependency lookup without one allocation-capable list object for
    // every possible proc/parameter pair.
    fn init(solver: *const Solver) SolveError!ParamModeGraph {
        const allocator = solver.allocator;
        const key_count = solver.sigs.len * arc_sig.tracked_param_count;
        const offsets = try allocator.alloc(u32, key_count + 1);
        errdefer allocator.free(offsets);
        @memset(offsets, 0);
        for (solver.param_uses.items) |use| offsets[use.key + 1] += 1;
        for (1..offsets.len) |index| offsets[index] += offsets[index - 1];

        const edges = try allocator.alloc(u32, solver.param_uses.items.len);
        errdefer allocator.free(edges);
        var variant_edges = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, edges.len);
        errdefer variant_edges.deinit(allocator);
        const fill = try allocator.dupe(u32, offsets[0..key_count]);
        defer allocator.free(fill);
        for (solver.param_uses.items) |use| {
            edges[fill[use.key]] = use.argument;
            if (use.selects_variant) variant_edges.set(fill[use.key]);
            fill[use.key] += 1;
        }

        // Ownership-flow edges are separate from value aliases: a slice can
        // transfer its input's unit while changing the list descriptor.
        const local_count = solver.demand.len;
        const flow_offsets = try allocator.alloc(u32, local_count + 1);
        errdefer allocator.free(flow_offsets);
        @memset(flow_offsets, 0);
        for (solver.binding_facts.items) |fact| {
            const flow = bindingOwnershipFlow(solver, fact) orelse continue;
            const target = solver.domain.indexOf(flow.target) orelse continue;
            if (solver.domain.indexOf(flow.source) == null) continue;
            flow_offsets[target + 1] += 1;
        }
        for (1..flow_offsets.len) |index| flow_offsets[index] += flow_offsets[index - 1];
        const flow_sources = try allocator.alloc(u32, flow_offsets[local_count]);
        errdefer allocator.free(flow_sources);
        const flow_fill = try allocator.dupe(u32, flow_offsets[0..local_count]);
        defer allocator.free(flow_fill);
        for (solver.binding_facts.items) |fact| {
            const flow = bindingOwnershipFlow(solver, fact) orelse continue;
            const target = solver.domain.indexOf(flow.target) orelse continue;
            const source = solver.domain.indexOf(flow.source) orelse continue;
            flow_sources[flow_fill[target]] = source;
            flow_fill[target] += 1;
        }
        return .{ .offsets = offsets, .edges = edges, .variant_edges = variant_edges, .flow_offsets = flow_offsets, .flow_sources = flow_sources };
    }

    fn deinit(self: *ParamModeGraph, allocator: Allocator) void {
        allocator.free(self.offsets);
        allocator.free(self.edges);
        self.variant_edges.deinit(allocator);
        allocator.free(self.flow_offsets);
        allocator.free(self.flow_sources);
    }

    /// Appends the arguments that calls which may select an ownership variant
    /// of the callee pass at the tracked parameter `param`'s position.
    fn appendVariantArguments(self: *const ParamModeGraph, solver: *const Solver, param: u32, arguments: *std.ArrayList(u32)) Allocator.Error!void {
        const proc_index = solver.param_proc[param].get().?;
        const key = proc_index * arc_sig.tracked_param_count + solver.param_position.get(param);
        for (self.offsets[key]..self.offsets[key + 1]) |edge| {
            if (self.variant_edges.isSet(edge)) try arguments.append(solver.allocator, self.edges[edge]);
        }
    }
};

/// Solves the parameter modes from every demand the collected facts imply.
fn solveParameterModes(solver: *Solver, graph: *const ParamModeGraph) SolveError!void {
    const local_count = solver.demand.len;
    var consuming_results = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(solver.allocator, local_count);
    defer consuming_results.deinit(solver.allocator);
    for (solver.binding_facts.items) |fact| {
        if (fact != .consuming_result) continue;
        const flow = bindingOwnershipFlow(solver, fact) orelse continue;
        const target = solver.domain.indexOf(flow.target) orelse continue;
        if (solver.domain.indexOf(flow.source) == null) continue;
        consuming_results.set(target);
    }

    // A returned truncation must transfer ownership too: lending its input
    // and retaining at the return would discard a unique buffer's capacity.
    // The returned value reaches the truncation through pure same-value
    // aliases and through the locals bound more than once that they are
    // written into (a value join's parameters, and a result local each
    // branch writes before returning it), each write naming one alias
    // source of the local. Ordinary payload reads and same-value returns
    // retain their borrow rules.
    const def_offsets = try solver.allocator.alloc(u32, local_count + 1);
    defer solver.allocator.free(def_offsets);
    @memset(def_offsets, 0);
    for (solver.binding_facts.items) |fact| {
        const edge = multiDefWrite(solver, fact) orelse continue;
        def_offsets[edge.target + 1] += 1;
    }
    for (1..def_offsets.len) |index| def_offsets[index] += def_offsets[index - 1];
    const def_sources = try solver.allocator.alloc(u32, def_offsets[local_count]);
    defer solver.allocator.free(def_sources);
    const def_fill = try solver.allocator.dupe(u32, def_offsets[0..local_count]);
    defer solver.allocator.free(def_fill);
    for (solver.binding_facts.items) |fact| {
        const edge = multiDefWrite(solver, fact) orelse continue;
        def_sources[def_fill[edge.target]] = edge.source;
        def_fill[edge.target] += 1;
    }
    var returned_aliases = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(solver.allocator, local_count);
    defer returned_aliases.deinit(solver.allocator);
    var returned_work = std.ArrayList(u32).empty;
    defer returned_work.deinit(solver.allocator);
    for (solver.proc_returns.items.items) |local| {
        const start = solver.domain.indexOf(@fromBackingInt(@intCast(local))) orelse continue;
        try returned_work.append(solver.allocator, start);
    }
    while (returned_work.pop()) |start| {
        var cursor = start;
        while (!returned_aliases.isSet(cursor)) {
            returned_aliases.set(cursor);
            if (consuming_results.isSet(cursor)) {
                solver.demand[cursor] = true;
                break;
            }
            if (solver.defs[cursor] == .multi) {
                try returned_work.appendSlice(solver.allocator, def_sources[def_offsets[cursor]..def_offsets[cursor + 1]]);
                break;
            }
            cursor = solver.alias_source[cursor].get() orelse break;
        }
    }

    var demanded = std.ArrayList(u32).empty;
    defer demanded.deinit(solver.allocator);
    for (0..local_count) |local_index| {
        if (solver.demand[local_index] or multiBoundOwned(solver, @intCast(local_index))) {
            solver.demand[local_index] = true;
            try demanded.append(solver.allocator, @intCast(local_index));
        }
    }
    try propagateDemands(solver, graph, &demanded);
}

/// Flips the parameters the demanded locals require owned and demands what
/// each flip and each demanded local's ownership flow reach, to a fixpoint.
/// Every local in `demanded` is already demanded; each local this demands
/// is appended to it.
fn propagateDemands(solver: *Solver, graph: *const ParamModeGraph, demanded: *std.ArrayList(u32)) SolveError!void {
    var changed_params = std.ArrayList(u32).empty;
    defer changed_params.deinit(solver.allocator);
    var next: usize = 0;
    while (next < demanded.items.len) : (next += 1) {
        const local = demanded.items[next];
        changed_params.clearRetainingCapacity();
        try flipParamIfRequired(solver, local, &changed_params);
        for (changed_params.items) |key| {
            for (graph.edges[graph.offsets[key]..graph.offsets[key + 1]]) |arg| {
                if (solver.demand[arg]) continue;
                solver.demand[arg] = true;
                try demanded.append(solver.allocator, arg);
            }
        }
        for (graph.flow_sources[graph.flow_offsets[local]..graph.flow_offsets[local + 1]]) |source| {
            if (solver.demand[source]) continue;
            solver.demand[source] = true;
            try demanded.append(solver.allocator, source);
        }
    }
}

/// The single-unit aggregates, capture records, immortal values and join
/// parameters: the bindings that borrow only because borrowing is optional
/// for them, and that own their value when it is consumed. An immortal
/// value's unit is one no runtime count observes, so owning it from its
/// definition lets a consumer move it instead of retaining it.
fn mergedBorrowTargets(solver: *const Solver) SolveError!std.bit_set.DynamicBitSetUnmanaged {
    var targets = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(solver.allocator, solver.demand.len);
    errdefer targets.deinit(solver.allocator);
    for (solver.binding_facts.items) |fact| {
        const local = switch (fact) {
            .aggregate_unit => |unit| unit.target,
            .immortal => |local| local,
            .fresh, .multi, .borrow, .alias, .join_write, .demand, .consuming_result, .complete_projection, .call_result => continue,
        };
        const target = solver.domain.indexOf(local) orelse continue;
        targets.set(target);
    }
    for (solver.capture_records.items) |record| targets.set(solver.domain.indexOf(record.record) orelse continue);
    var join_params = solver.join_param.iterator(.{});
    while (join_params.next()) |index| targets.set(index);
    return targets;
}

/// Appends the sources a binding's definitions would borrow from, whatever
/// its demand: a single-source or merged borrow's sources, and every
/// borrowing definition of a join parameter.
fn appendDefSources(solver: *const Solver, index: u32, sources: *std.ArrayList(u32)) Allocator.Error!void {
    const allocator = solver.allocator;
    if (solver.join_param.isSet(index)) {
        for (solver.join_defs.items[solver.join_def_offsets[index]..solver.join_def_offsets[index + 1]]) |def| {
            switch (def.kind) {
                .borrow_capable => |source| if (source != index) try sources.append(allocator, source),
                .borrow_many => |range| try sources.appendSlice(allocator, solver.many_sources.items[range.start..][0..range.len]),
                .immortal, .none, .multi, .fresh => {},
            }
        }
        return;
    }
    switch (solver.defs[index]) {
        .borrow_capable => |source| try sources.append(allocator, source),
        .borrow_many => |range| try sources.appendSlice(allocator, solver.many_sources.items[range.start..][0..range.len]),
        .immortal, .none, .multi, .fresh => {},
    }
}

/// A merged borrow (a single-unit aggregate, a capture record, an immortal
/// value or a join parameter) borrows only while nothing consumes it or a
/// value read through it. A consumed borrow is retained where it is consumed
/// and its lenders are released at their own deaths; owning the merged borrow
/// instead moves its sources' units into it, so the consumer (or a complete
/// read of the aggregate's payload) can take that unit. A merged borrow the
/// solve leaves owned (no lender qualifies) is demanded too, so its sources
/// move their units into it as an owned aggregate or join parameter always
/// does. These consumptions demand a borrowed merged borrow:
///
/// - a demanded binding that borrows through it, directly or through other
///   borrowed bindings;
/// - a return of it, or of a borrowed binding that borrows through it, by a
///   proc whose return is owned;
/// - a return of it, or of a borrowed binding that borrows through it, by a
///   proc whose borrowed result a caller consumes (`appendLentReturns`);
/// - an argument of it, or of a borrowed binding that borrows through it, at
///   a borrowed position of a proc in the caller's emission unit whose
///   parameter is consumed: a demanded binding reads through it, or the proc
///   passes it, or a borrowed binding that borrows through it, to a position
///   that is itself one of these. Dismantle analysis may give that call an
///   owned variant that takes the read or forwards the unit to one that
///   does, and that variant takes the unit the merged borrow can hold. No
///   borrow in that chain is a component of its lender's allocation
///   (`Solver.component_borrow`), whose unit nobody can take from the lender.
///   This demands the merged borrow only where it outlives the other reads of
///   its operand (`OperandPlaces.takesUnit`): the callee may consume its
///   parameter on some paths and only a part of it, so owning a value whose
///   operand is needed afterwards anyway would pay more than the callee's own
///   retain;
/// - an argument of it, or of a borrowed binding that borrows through it, at
///   a borrowed position of a worker another module may call that dismantle
///   analysis may still commit owned (`openWorkerParams`): that convention is
///   selected after this solve, and an owned position takes the unit the
///   merged borrow can hold;
/// - for a capture record, a consumption of the allocation it is loaded from:
///   the frame repacks or hands on its reuse argument, which reads of a
///   borrowed record would hold shared.
///
/// A demand can flip a parameter to owned, which can make another proc's
/// return owned in turn, so the caller settles the demands to a fixpoint.
/// Appends each newly demanded binding to `demanded`.
fn demandConsumedMergedBorrows(
    solver: *Solver,
    graph: *const ParamModeGraph,
    binding: *const BindingResult,
    merged_borrows: *const std.bit_set.DynamicBitSetUnmanaged,
    merged_defs: *const EdgeRows,
    call_of_target: []const OptionalU32,
    demanded: *std.ArrayList(u32),
) SolveError!void {
    const allocator = solver.allocator;
    var visited = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, solver.demand.len);
    defer visited.deinit(allocator);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    var merged = merged_borrows.iterator(.{});
    while (merged.next()) |index| {
        if (solver.demand[index] or binding.borrowed.isSet(index)) continue;
        solver.demand[index] = true;
        try demanded.append(allocator, @intCast(index));
    }
    for (solver.capture_records.items) |record| {
        const target = solver.domain.indexOf(record.record) orelse continue;
        const owner = solver.domain.indexOf(record.owner) orelse continue;
        if (solver.demand[target] or !solver.demand[owner]) continue;
        solver.demand[target] = true;
        try demanded.append(allocator, target);
    }
    for (solver.direct_calls.items) |call| {
        const mask = openWorkerParams(solver, call.callee);
        if (mask == 0) continue;
        const args = solver.store.getLocalSpan(call.args);
        for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
            if ((mask & arc_sig.paramBit(position).?) == 0) continue;
            try work.append(allocator, solver.domain.indexOf(GuardedList.at(args, position)) orelse continue);
        }
    }
    // What a callee's owned variant could take a unit from: the work above,
    // and below everything whose unit a demanded binding can hold.
    var arguments = try work.clone(allocator);
    defer arguments.deinit(allocator);
    for (0..solver.demand.len) |index| {
        if (!solver.demand[index]) continue;
        try appendDefSources(solver, @intCast(index), &work);
        if (!solver.component_borrow.isSet(index)) try appendDefSources(solver, @intCast(index), &arguments);
    }
    var lent = std.ArrayList(u32).empty;
    defer lent.deinit(allocator);
    var passed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, solver.demand.len);
    defer passed.deinit(allocator);
    var places: OperandPlaces = .{ .solver = solver, .merged_borrows = merged_borrows, .merged_defs = merged_defs };
    defer places.deinit();
    var asked = std.ArrayList(OperandPlaces.Asked).empty;
    defer asked.deinit(allocator);
    while (true) {
        // Walk everything a consumed value borrows through.
        while (work.pop()) |source| {
            if (visited.isSet(source)) continue;
            visited.set(source);
            if (solver.demand[source] or !binding.borrowed.isSet(source)) continue;
            try appendDefSources(solver, source, &work);
            if (merged_borrows.isSet(source)) {
                solver.demand[source] = true;
                try demanded.append(allocator, source);
                try appendDefSources(solver, source, &arguments);
                continue;
            }
            try lent.append(allocator, source);
        }

        // A borrowed parameter whose unit a consumed value could hold is
        // consumed by its procedure, so an owned variant can take the unit of
        // the argument at that position: walk what each such argument borrows
        // through, and so on through any number of procedures that only
        // forward it. Nothing takes a unit through a component borrow: an item
        // of a list is retained where it is consumed whoever owns the list.
        while (arguments.pop()) |source| {
            if (passed.isSet(source)) continue;
            passed.set(source);
            if (paramIsBorrowed(solver, source)) {
                try graph.appendVariantArguments(solver, source, &arguments);
                continue;
            }
            if (solver.demand[source] or !binding.borrowed.isSet(source)) continue;
            if (merged_borrows.isSet(source)) {
                try asked.append(allocator, places.ask(source));
                continue;
            }
            if (solver.component_borrow.isSet(source)) continue;
            try appendDefSources(solver, source, &arguments);
            if (!visited.isSet(source)) try lent.append(allocator, source);
        }
        if (asked.items.len == 0) break;

        // Ask the merged borrows this pass reached in procedure order, so that
        // the pass orders the uses of each procedure once. One that takes a
        // unit consumes its sources.
        std.mem.sortUnstable(OperandPlaces.Asked, asked.items, {}, OperandPlaces.Asked.lessThan);
        for (asked.items) |merged_borrow| {
            if (!try places.takesUnit(merged_borrow.local)) continue;
            solver.demand[merged_borrow.local] = true;
            try demanded.append(allocator, merged_borrow.local);
            try appendDefSources(solver, merged_borrow.local, &work);
            try appendDefSources(solver, merged_borrow.local, &arguments);
        }
        asked.clearRetainingCapacity();
    }

    // Walk what a procedure returns: every value of an owned return, and
    // every value of a borrowed return whose result a consumed value borrows
    // through. A procedure that only returns a read of its parameter consumes
    // nothing of its argument: a caller that consumes the result reaches its
    // own argument through that result above.
    for (0..solver.store.procSpecCount()) |proc_index| {
        if (solver.sigs[proc_index].ret_mode == .borrowed) continue;
        for (solver.proc_returns.of(proc_index)) |value_local| {
            try work.append(allocator, solver.domain.indexOfRaw(value_local) orelse continue);
        }
    }
    for (lent.items) |source| try appendLentReturns(solver, call_of_target, source, &work);
    while (work.pop()) |source| {
        if (visited.isSet(source)) continue;
        visited.set(source);
        if (solver.demand[source] or !binding.borrowed.isSet(source)) continue;
        if (merged_borrows.isSet(source)) {
            solver.demand[source] = true;
            try demanded.append(allocator, source);
            continue;
        }
        try appendDefSources(solver, source, &work);
        try appendLentReturns(solver, call_of_target, source, &work);
    }
}

/// Asks whether a merged borrow should take a unit from its operand once a
/// callee may consume it. The operand names a place: a binding, and the
/// fields and payloads read out of it to reach the operand. When some use of
/// the merged borrow is the last read of that place, the place's unit is free
/// there: owned, the merged borrow hands it to the callee, and a container
/// that the same call or an earlier read uses last can be handed over too,
/// where a borrow would keep the container live and shared past its own last
/// read. When the place is read after every use, it keeps its unit
/// throughout, and owning would only add a retain. Reads of the container's
/// other parts need neither.
const OperandPlaces = struct {
    solver: *const Solver,
    merged_borrows: *const std.bit_set.DynamicBitSetUnmanaged,
    /// The indices of `Solver.merged_defs` by target.
    merged_defs: *const EdgeRows,
    /// The ordered uses of the procedure a query last asked about.
    order: ?UseOrder = null,
    order_proc: u32 = 0,
    /// The parts that lead from the current query's root to its operand.
    path: std.ArrayList(LIR.RefOp) = .empty,
    /// The place `reads` describes, which the order's marks are made from.
    read_root: OptionalU32 = .none,
    read_path: std.ArrayList(LIR.RefOp) = .empty,
    reads: std.ArrayList(u32) = .empty,
    /// The statements that read the merged borrow a query asks about.
    uses: std.ArrayList(u32) = .empty,
    /// The merged borrow a query asks about and the undemanded ones its
    /// operands are read out of.
    holders: std.AutoArrayHashMapUnmanaged(u32, void) = .empty,
    members: std.ArrayList(Member) = .empty,

    /// A merged borrow to ask about and the procedure defining it.
    const Asked = struct {
        local: u32,
        proc: u32,

        fn lessThan(_: void, a: Asked, b: Asked) bool {
            return if (a.proc != b.proc) a.proc < b.proc else a.local < b.local;
        }
    };

    /// A binding that reads part of a place's root: `depth` of the path's
    /// parts lead to it, or it is at or inside the place (or may overlap it)
    /// when `depth` is the path's length.
    const Member = struct { local: u32, depth: u32 };

    const Overlap = enum { same, disjoint, partial };

    fn deinit(self: *OperandPlaces) void {
        const allocator = self.solver.allocator;
        if (self.order) |*order| order.deinit();
        self.path.deinit(allocator);
        self.read_path.deinit(allocator);
        self.reads.deinit(allocator);
        self.uses.deinit(allocator);
        self.holders.deinit(allocator);
        self.members.deinit(allocator);
    }

    fn ask(self: *const OperandPlaces, local: u32) Asked {
        const defs = self.merged_defs.row(local);
        return .{ .local = local, .proc = if (defs.len == 0) 0 else self.solver.merged_defs.items[defs[0]].proc };
    }

    /// Whether `local` should take a unit at some definition. One that would
    /// take a unit on one path and retain on another is worth owning: its
    /// consumer can then take the unit on the first path, and pays one retain
    /// either way on the second.
    ///
    /// A unit is free where some use of `local` is the last read of the
    /// operand's place. An operand without a place never hands a unit over,
    /// and neither does one that is read after every use. An operand that is
    /// itself an undemanded merged borrow holds no unit of its own, so the
    /// question passes to each of its own operands. A capture record has no
    /// operand to wait for: `erased_capture_take` acquires its values apart
    /// from the allocation holding them, so their units are always free.
    fn takesUnit(self: *OperandPlaces, local: u32) SolveError!bool {
        const solver = self.solver;
        const first = self.merged_defs.row(local);
        if (first.len == 0) return true;
        try self.collectUses(local, solver.merged_defs.items[first[0]].proc);
        self.holders.clearRetainingCapacity();
        try self.holders.put(solver.allocator, local, {});
        var retains = false;
        var next: usize = 0;
        while (next < self.holders.count()) : (next += 1) {
            const holder = self.holders.keys()[next];
            if (self.isCaptureRecord(holder)) return true;
            const defs = self.merged_defs.row(holder);
            if (solver.join_param.isSet(holder) and self.boundToAUnit(holder, defs.len)) return true;
            for (defs) |index| {
                const source = solver.domain.indexOf(solver.merged_defs.items[index].flow.source) orelse continue;
                if (solver.defs[source] == .immortal) continue;
                const root = try self.resolve(source) orelse {
                    retains = true;
                    continue;
                };
                if (self.holders.contains(root)) continue;
                if (try self.readAfterEveryUse(root)) {
                    retains = true;
                    continue;
                }
                if (!self.merged_borrows.isSet(root) or solver.demand[root]) return true;
                try self.holders.put(solver.allocator, root, {});
            }
        }
        return !retains;
    }

    /// Whether `local` is an erased frame's capture record.
    fn isCaptureRecord(self: *const OperandPlaces, local: u32) bool {
        const stmt = self.solver.def_stmt[local].get() orelse return false;
        const defining = self.solver.store.getCFStmtImmediate(@fromBackingInt(@intCast(stmt))).*;
        return defining == .assign_low_level and defining.assign_low_level.op == .erased_capture_load;
    }

    /// Whether some statement binds the join parameter `param` directly to a
    /// value that may have a unit of its own, such as a call result. `written`
    /// of its definitions are the ones in `merged_defs`. A constant has no
    /// unit, and keeping the value it has gives the parameter no new one.
    fn boundToAUnit(self: *const OperandPlaces, param: u32, written: usize) bool {
        const solver = self.solver;
        var others: usize = 0;
        for (solver.join_defs.items[solver.join_def_offsets[param]..solver.join_def_offsets[param + 1]]) |def| {
            switch (def.kind) {
                .immortal => {},
                .borrow_capable => |source| others += @intFromBool(source != param),
                .none, .multi, .fresh, .borrow_many => others += 1,
            }
        }
        return others > written;
    }

    /// Collects the statements that read `local`, defined in `proc`, or an
    /// undemanded borrow of it.
    fn collectUses(self: *OperandPlaces, local: u32, proc: u32) SolveError!void {
        const solver = self.solver;
        const allocator = solver.allocator;
        if (self.order == null or self.order_proc != proc) {
            if (self.order) |*order| order.deinit();
            self.order = null;
            self.read_root = .none;
            self.order = try UseOrder.initFromStore(allocator, solver.store, @as(LIR.LirProcSpecId, @fromBackingInt(proc)));
            self.order_proc = proc;
        }
        self.uses.clearRetainingCapacity();
        self.members.clearRetainingCapacity();
        try self.members.append(allocator, .{ .local = local, .depth = 0 });
        while (self.members.pop()) |member| {
            const value: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(member.local)));
            for (self.order.?.topology.reads_of.row(value)) |read| {
                try self.uses.append(allocator, read);
                const result = self.borrowBuiltBy(read, member.local) orelse continue;
                try self.members.append(allocator, .{ .local = result, .depth = 0 });
            }
        }
    }

    /// Finds the place of `operand`: returns its root and leaves the parts
    /// that lead from there in `path`. A borrowed call result cannot move out
    /// of its lender, so its place is the whole lender. A component of its
    /// lender's allocation, or a part of one, has no place: nobody can take a
    /// unit of it from the lender.
    fn resolve(self: *OperandPlaces, operand: u32) SolveError!?u32 {
        const solver = self.solver;
        self.path.clearRetainingCapacity();
        var cursor = operand;
        while (!self.merged_borrows.isSet(cursor) and !solver.demand[cursor]) {
            if (solver.component_borrow.isSet(cursor)) return null;
            const lender = switch (solver.defs[cursor]) {
                .borrow_capable => |source| source,
                .borrow_many, .immortal, .none, .multi, .fresh => break,
            };
            if (self.partRead(cursor)) |op| {
                if (!isSameValue(op)) try self.path.append(solver.allocator, op);
            } else {
                self.path.clearRetainingCapacity();
            }
            cursor = lender;
        }
        std.mem.reverse(LIR.RefOp, self.path.items);
        // Name the root in every part, so that equal places have equal paths
        // whichever bindings read them.
        const root: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(cursor)));
        for (self.path.items) |*op| op.source = root;
        return cursor;
    }

    /// The reference operation that defines `local`, when one does.
    fn partRead(self: *const OperandPlaces, local: u32) ?LIR.RefOp {
        const stmt = self.solver.def_stmt[local].get() orelse return null;
        const defining = self.solver.store.getCFStmtImmediate(@fromBackingInt(@intCast(stmt))).*;
        return if (defining == .assign_ref) defining.assign_ref.op else null;
    }

    fn isSameValue(op: LIR.RefOp) bool {
        return switch (op.kind) {
            .local, .list_reinterpret, .nominal => true,
            .field, .tag_payload, .tag_payload_struct, .discriminant => false,
        };
    }

    /// How two parts read out of one value relate.
    fn overlap(a: LIR.RefOp, b: LIR.RefOp) Overlap {
        if (a == b.withSource(a.source)) return .same;
        if (a.kind == .field and b.kind == .field) return .disjoint;
        if (a.kind == .field or b.kind == .field) return .partial;
        // Two payloads: of different variants, or of one.
        if (a.variant_index != b.variant_index) return .disjoint;
        return if (a.kind == .tag_payload and b.kind == .tag_payload) .disjoint else .partial;
    }

    /// Whether the place at `path` of `root` is read after each of `uses`.
    fn readAfterEveryUse(self: *OperandPlaces, root: u32) SolveError!bool {
        const solver = self.solver;
        const local: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(root)));
        if (self.read_root != OptionalU32.some(root) or !std.mem.eql(LIR.RefOp, self.read_path.items, self.path.items)) {
            self.read_root = .none;
            try self.collectReads(root);
            try self.order.?.markHeldAmong(local, self.reads.items);
            self.read_path.clearRetainingCapacity();
            try self.read_path.appendSlice(solver.allocator, self.path.items);
            self.read_root = .some(root);
        }
        for (self.uses.items) |use| {
            if (!self.order.?.after(use, local)) return false;
        }
        return true;
    }

    /// Collects the statements that need the unit of the place at `path` of
    /// `root`. Reading a part out of a value into a borrow needs nothing;
    /// the reads of that borrow do. The reads of another merged borrow of
    /// the place are not counted: only building it is.
    fn collectReads(self: *OperandPlaces, root: u32) SolveError!void {
        const solver = self.solver;
        const allocator = solver.allocator;
        const place: u32 = @intCast(self.path.items.len);
        self.reads.clearRetainingCapacity();
        self.members.clearRetainingCapacity();
        try self.members.append(allocator, .{ .local = root, .depth = 0 });
        while (self.members.pop()) |member| {
            const local: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(member.local)));
            for (self.order.?.topology.reads_of.row(local)) |read| {
                const stmt = solver.store.getCFStmtImmediate(@fromBackingInt(@intCast(read))).*;
                var depth = place;
                if (stmt == .assign_ref and stmt.assign_ref.op.kind != .discriminant) {
                    const op = stmt.assign_ref.op;
                    // A part that holds no counted data is a copy of bytes.
                    const part = solver.domain.indexOf(stmt.assign_ref.target) orelse continue;
                    if (isSameValue(op)) {
                        depth = member.depth;
                    } else if (member.depth < place) {
                        switch (overlap(op, self.path.items[member.depth])) {
                            .same => depth = member.depth + 1,
                            .disjoint => continue,
                            .partial => {},
                        }
                    }
                    if (self.borrowsFrom(part, member.local)) {
                        try self.members.append(allocator, .{ .local = part, .depth = depth });
                        continue;
                    }
                }
                try self.reads.append(allocator, read);
                const result = self.borrowBuiltBy(read, member.local) orelse continue;
                try self.members.append(allocator, .{ .local = result, .depth = place });
            }
        }
    }

    /// The undemanded borrow of `lender`, other than a merged one, that the
    /// statement `read` defines, when it defines one.
    fn borrowBuiltBy(self: *const OperandPlaces, read: u32, lender: u32) ?u32 {
        const stmt = self.solver.store.getCFStmtImmediate(@fromBackingInt(@intCast(read))).*;
        const target = if (stmt == .assign_ref)
            stmt.assign_ref.target
        else if (stmt == .assign_call)
            stmt.assign_call.target
        else if (stmt == .assign_low_level)
            stmt.assign_low_level.target
        else
            return null;
        const local = self.solver.domain.indexOf(target) orelse return null;
        return if (self.borrowsFrom(local, lender)) local else null;
    }

    /// Whether `local` is an undemanded borrow of `lender` other than a
    /// merged one.
    fn borrowsFrom(self: *const OperandPlaces, local: u32, lender: u32) bool {
        if (self.merged_borrows.isSet(local) or self.solver.demand[local]) return false;
        return switch (self.solver.defs[local]) {
            .borrow_capable => |source| source == lender,
            .borrow_many, .immortal, .none, .multi, .fresh => false,
        };
    }
};

/// The direct call that defines each ARC local, by dense index: the call a
/// once-bound result names, absent for every other local. A join parameter's
/// call definitions are its `JoinDef.call`s.
fn callOfTarget(solver: *const Solver) Allocator.Error![]OptionalU32 {
    const result = try solver.allocator.alloc(OptionalU32, solver.demand.len);
    @memset(result, .none);
    for (solver.unique_calls.items, 0..) |call, call_index| {
        const target = solver.domain.indexOf(call.target) orelse continue;
        if (solver.defs[target] == .multi) continue;
        result[target] = .some(@intCast(call_index));
    }
    return result;
}

/// Appends the values the callee of each call defining `index` returns, when
/// that callee returns a borrow: a consumed result consumes what the callee
/// hands back through it, so a merged borrow the callee returns would be
/// retained by this caller rather than owning the unit its sources could
/// move into it.
fn appendLentReturns(solver: *const Solver, call_of_target: []const OptionalU32, index: u32, sources: *std.ArrayList(u32)) Allocator.Error!void {
    if (solver.join_param.isSet(index)) {
        for (solver.join_defs.items[solver.join_def_offsets[index]..solver.join_def_offsets[index + 1]]) |def| {
            try appendCalleeReturns(solver, def.call, sources);
        }
        return;
    }
    try appendCalleeReturns(solver, call_of_target[index], sources);
}

fn appendCalleeReturns(solver: *const Solver, call: OptionalU32, sources: *std.ArrayList(u32)) Allocator.Error!void {
    const call_index = call.get() orelse return;
    const callee: usize = @backingInt(solver.unique_calls.items[call_index].callee);
    if (solver.sigs[callee].ret_mode != .borrowed) return;
    for (solver.proc_returns.of(callee)) |value_local| {
        try sources.append(solver.allocator, solver.domain.indexOfRaw(value_local) orelse continue);
    }
}

/// The borrowed parameter positions of a worker another module may call
/// (`LIR.LirProcSpec.exported` or `module_worker`) that dismantle analysis
/// may still commit owned (design.md "Mode Specialization", the
/// cross-unit convention): every borrowed position of an unpinned worker
/// except a borrowed return's lenders and a position holding a demand hole.
fn openWorkerParams(solver: *const Solver, proc: LIR.LirProcSpecId) arc_sig.ParamMask {
    const index = @backingInt(proc);
    if (solver.pinned.isSet(index)) return 0;
    const spec = solver.store.getProcSpecImmediate(proc);
    if (!spec.exported and !spec.module_worker) return 0;
    const sig = solver.sigs[index];
    var mask = sig.borrowed_params;
    if (sig.ret_mode == .borrowed) mask &= ~sig.ret_lenders;
    const params = solver.store.getLocalSpan(spec.args);
    for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
        const bit = arc_sig.paramBit(position).?;
        if ((mask & bit) != 0 and solver.layouts.layoutHoldsHole(solver.store.getLocal(GuardedList.at(params, position)).layout_idx)) mask &= ~bit;
    }
    return mask;
}

/// Turns each borrowed return whose returned values no longer all borrow
/// from its borrowed parameters back to owned, and narrows the lender mask
/// of each that still does. Returns whether any return mode or lender mask
/// changed.
fn withdrawUnlentReturns(solver: *Solver, binding: *const BindingResult) SolveError!bool {
    var changed = false;
    for (0..solver.store.procSpecCount()) |proc_index| {
        if (solver.pinned.isSet(proc_index)) continue;
        const sig = &solver.sigs[proc_index];
        if (sig.ret_mode != .borrowed) continue;
        if (retLenders(solver, binding, proc_index)) |lenders| {
            if (lenders == sig.ret_lenders) continue;
            sig.ret_lenders = lenders;
        } else {
            sig.ret_mode = .owned;
            sig.ret_lenders = 0;
        }
        changed = true;
    }
    return changed;
}

/// A slice or single-unit aggregate solved as a borrow keeps its lender's
/// whole allocation live until the borrow's last read. When the lender is an
/// owned binding whose place is not read at or after some read of the
/// borrow, the borrow stretches the lender past its own last use: a slice
/// holds a buffer it may have dropped and the items it holds shared, and an
/// aggregate holds a value whose unit it could own, which a consumer could
/// then take (and a call could hand to an owned variant). Each such borrow
/// is demanded: the lender's unit (or, when the lender is read after the
/// borrow, one retain of it) moves into the operation, so a consuming slice
/// releases an emptied list, shrinks a unique list in place and releases the
/// items it drops at once, an aggregate owns its operand's unit, and the
/// lender is released at its own last use. A demand removes the borrow's
/// readers from its lender's place, which can leave another borrow of that
/// place outliving the rest of it in turn, so the caller settles the demands
/// to a fixpoint. Runs one round and returns whether it demanded any borrow.
/// `inputs` holds the rows of `solver.lender_borrows` by the input each borrows.
fn demandDeadLenderBorrows(solver: *Solver, updates: *BindingUpdates, binding: *BindingResult, inputs: *const EdgeRows) SolveError!bool {
    if (solver.lender_borrows.items.len == 0) return false;
    const allocator = solver.allocator;
    var demanded = std.ArrayList(u32).empty;
    defer demanded.deinit(allocator);
    // Locals holding the unit of a borrow this round demanded.
    var units = std.ArrayList(struct { local: u32, lender: u32 }).empty;
    defer units.deinit(allocator);
    var places = try BorrowPlaces.init(solver, binding);
    defer places.deinit(allocator);
    for (solver.lender_borrows.items) |slice| {
        const target = solver.domain.indexOf(slice.flow.target) orelse continue;
        if (solver.demand[target] or !binding.borrowed.isSet(target)) continue;
        const lender = binding.leader[target];
        if (binding.borrowed.isSet(lender)) continue;
        if (binding.extrasOf(target).len != 0) continue;
        if (!unitIsLenders(solver, slice.flow.source, lender)) continue;
        if (!try places.borrowOutlivesLender(slice, lender, target)) continue;
        try demandUnit(solver, &demanded, slice, lender, target);

        // The demanded borrow owns the unit from here on, so it is the
        // lender of the borrows that take their input from it, and the
        // same question decides each of them. Its place is its part of
        // the lender's, and a merge, which may leave that part, still
        // counts as a reader. That can only withhold a demand, which the
        // next round then makes. Asking here rather than in the next
        // round hands a unit down a chain of nested borrows in one round
        // instead of one round per link.
        units.clearRetainingCapacity();
        if (ownsOnceDemanded(solver, target)) try units.append(allocator, .{ .local = target, .lender = target });
        while (units.pop()) |unit| {
            for (inputs.row(unit.local)) |index| {
                const nested = solver.lender_borrows.items[index];
                const nested_target = solver.domain.indexOf(nested.flow.target) orelse continue;
                // A join parameter's other definitions decide with it.
                if (solver.join_param.isSet(nested_target)) continue;
                if (solver.demand[nested_target] or !binding.borrowed.isSet(nested_target)) continue;
                if (binding.extrasOf(nested_target).len != 0) continue;
                if (!try places.borrowOutlivesLender(nested, unit.lender, nested_target)) continue;
                try demandUnit(solver, &demanded, nested, unit.lender, nested_target);
                if (ownsOnceDemanded(solver, nested_target)) try units.append(allocator, .{ .local = nested_target, .lender = nested_target });
            }
            for (places.borrowers.row(unit.local)) |borrower| {
                if (solver.alias_source[borrower] == OptionalU32.some(unit.local)) {
                    try units.append(allocator, .{ .local = borrower, .lender = unit.lender });
                }
            }
        }
    }
    if (demanded.items.len == 0) return false;
    try updateBindings(solver, updates, binding, demanded.items);
    return true;
}

/// Demands each join parameter that owns its value although nothing demands
/// it, appending it to `demanded`. An owned parameter takes a unit from every
/// value written into it, so each of those values must be demanded too: one
/// left borrowed may borrow from the parameter's own previous value, which
/// the write releases.
fn demandOwnedJoinParams(solver: *Solver, binding: *const BindingResult, demanded: *std.ArrayList(u32)) Allocator.Error!void {
    var join_params = solver.join_param.iterator(.{});
    while (join_params.next()) |index| {
        if (solver.demand[index] or binding.borrowed.isSet(index)) continue;
        solver.demand[index] = true;
        try demanded.append(solver.allocator, @intCast(index));
    }
}

/// The indices of `borrows` by the local each names at `end` of its flow.
fn lenderBorrowRows(solver: *const Solver, borrows: []const LenderBorrow, comptime end: std.meta.FieldEnum(OwnershipFlow)) Allocator.Error!EdgeRows {
    const local_count = solver.domain.arc_to_local.len;
    const keys = try solver.allocator.alloc(u32, borrows.len);
    defer solver.allocator.free(keys);
    // A local outside the ARC domain neither lends nor borrows; its rows
    // follow the last local's.
    for (borrows, keys) |borrow, *key| {
        key.* = solver.domain.indexOf(@field(borrow.flow, @tagName(end))) orelse @intCast(local_count);
    }
    return EdgeRows.build(solver.allocator, local_count + 1, keys);
}

/// Whether demanding the borrowed `local` makes it an owned lender: a
/// dynamic view stays a borrow whatever demands it, and a local that cannot
/// anchor borrows lends to none.
fn ownsOnceDemanded(solver: *const Solver, local: u32) bool {
    return !isDynamicView(solver, local) and anchorCapable(solver, local);
}

/// Demands the borrow `target` that `slice` makes of `lender`'s unit. The
/// demand flows exactly as the ownership-flow edges carry it: into the
/// consumed input and along its pure aliases to the lender, which is already
/// owned, so no signature changes and a lender read after the slice is
/// retained for it.
fn demandUnit(solver: *Solver, demanded: *std.ArrayList(u32), slice: LenderBorrow, lender: u32, target: u32) Allocator.Error!void {
    solver.demand[target] = true;
    try demanded.append(solver.allocator, target);
    var cursor = solver.domain.indexOf(slice.flow.source).?;
    while (true) {
        if (!solver.demand[cursor]) {
            solver.demand[cursor] = true;
            try demanded.append(solver.allocator, cursor);
        }
        if (cursor == lender) break;
        cursor = solver.alias_source[cursor].get().?;
    }
}

/// Whether `source` holds the lender's own unit: it is the lender or a chain
/// of pure same-value aliases of it, so a demand on it moves that unit.
fn unitIsLenders(solver: *const Solver, source: LIR.LocalId, lender: u32) bool {
    var cursor = solver.domain.indexOf(source) orelse return false;
    while (cursor != lender) {
        cursor = solver.alias_source[cursor].get() orelse return false;
    }
    return true;
}

/// The places of one binding solution, each lender's borrows as a tree that
/// a query walks only as far as it needs.
const BorrowPlaces = struct {
    solver: *const Solver,
    binding: *const BindingResult,
    /// The bindings that borrow through each local alone.
    borrowers: EdgeRows,
    /// The borrows of each lender's place that merge several lenders.
    merges: EdgeRows,
    /// The ordered uses of the procedure a query last asked about.
    order: ?UseOrder = null,
    order_proc: u32 = 0,
    rest: std.ArrayList(u32) = .empty,
    through: std.ArrayList(u32) = .empty,

    fn init(solver: *const Solver, binding: *const BindingResult) SolveError!BorrowPlaces {
        const allocator = solver.allocator;
        const local_count = binding.leader.len;
        // A local in neither table takes the row past the last local.
        const absent: u32 = @intCast(local_count);
        const lenders = try allocator.alloc(u32, local_count);
        defer allocator.free(lenders);
        const merged = try allocator.alloc(u32, local_count);
        defer allocator.free(merged);
        for (lenders, merged, 0..) |*lender, *merge, index| {
            const local: u32 = @intCast(index);
            lender.* = absent;
            merge.* = absent;
            if (!binding.borrowed.isSet(local) or paramIsBorrowed(solver, local)) continue;
            // A borrow that merges several lenders reads through more than
            // any one of them, so it counts as a read of the whole place.
            if (solver.join_param.isSet(local)) {
                merge.* = binding.leader[local];
                continue;
            }
            switch (solver.defs[local]) {
                .borrow_capable => |source| lender.* = source,
                .borrow_many => merge.* = binding.leader[local],
                .immortal => {},
                .none, .multi, .fresh => solveInvariant("ARC borrowed binding had no lender link"),
            }
        }
        var borrowers = try EdgeRows.build(allocator, local_count + 1, lenders);
        errdefer borrowers.deinit(allocator);
        return .{
            .solver = solver,
            .binding = binding,
            .borrowers = borrowers,
            .merges = try EdgeRows.build(allocator, local_count + 1, merged),
        };
    }

    fn deinit(self: *BorrowPlaces, allocator: Allocator) void {
        if (self.order) |*order| order.deinit();
        self.borrowers.deinit(allocator);
        self.merges.deinit(allocator);
        self.rest.deinit(allocator);
        self.through.deinit(allocator);
    }

    /// Whether the borrow `target` that `slice` makes of `lender`, or a
    /// borrow anchored through it, has a read (or its definition) after
    /// which no other member of the lender's place is read, so that the
    /// borrow would keep the lender live past its own last use.
    fn borrowOutlivesLender(self: *BorrowPlaces, slice: LenderBorrow, lender: u32, target: u32) SolveError!bool {
        const allocator = self.solver.allocator;
        if (self.order == null or self.order_proc != slice.proc) {
            if (self.order) |*order| order.deinit();
            self.order = null;
            self.order = try UseOrder.initFromStore(allocator, self.solver.store, @as(LIR.LirProcSpecId, @fromBackingInt(slice.proc)));
            self.order_proc = slice.proc;
        }
        if (!try self.restReadAfter(lender, target, @backingInt(slice.stmt), false)) return true;
        self.through.clearRetainingCapacity();
        try self.through.append(allocator, target);
        while (self.through.pop()) |member| {
            if (builtin.is_test) dead_lender_members += 1;
            const local: LIR.LocalId = @fromBackingInt(@intCast(self.solver.domain.localAt(member)));
            for (self.order.?.topology.reads_of.row(local)) |read| {
                if (!try self.restReadAfter(lender, target, read, true)) return true;
            }
            try self.through.appendSlice(allocator, self.borrowers.row(member));
        }
        return false;
    }

    /// Whether a member of `lender`'s place that does not borrow through
    /// `target` is read after the statement `from`, or, when `inclusive`, by
    /// `from` itself.
    fn restReadAfter(self: *BorrowPlaces, lender: u32, target: u32, from: u32, inclusive: bool) SolveError!bool {
        const allocator = self.solver.allocator;
        self.rest.clearRetainingCapacity();
        try self.rest.appendSlice(allocator, self.merges.row(self.binding.leader[target]));
        try self.rest.append(allocator, lender);
        while (self.rest.pop()) |member| {
            if (member == target) continue;
            if (builtin.is_test) dead_lender_members += 1;
            const local: LIR.LocalId = @fromBackingInt(@intCast(self.solver.domain.localAt(member)));
            if (inclusive and self.order.?.reads(from, local)) return true;
            if (try self.order.?.usesAfter(from, local)) return true;
            try self.rest.appendSlice(allocator, self.borrowers.row(member));
        }
        return false;
    }
};

/// Whether a local bound more than once must own its unit whatever its
/// occurrences demand: a rebound local, or a join parameter that a fresh
/// allocation writes or that may be uninitialized on entry. Any other join
/// parameter may borrow (`appendBorrowSources`).
fn multiBoundOwned(solver: *const Solver, index: u32) bool {
    if (solver.defs[index] != .multi) return false;
    if (!solver.join_param.isSet(index)) return true;
    if (solver.maybe_uninitialized_join_param.isSet(index)) return true;
    for (solver.join_defs.items[solver.join_def_offsets[index]..solver.join_def_offsets[index + 1]]) |def| {
        if (def.kind == .fresh and def.call == .none) return true;
    }
    return false;
}

/// The tracked parameter bit of `proc` whose unit `local` carries: the root
/// of `local`'s chain of pure same-value aliases, when that root is one of
/// the procedure's tracked parameters.
fn paramBitOfUnit(solver: *const Solver, proc: u32, local: LIR.LocalId) ?arc_sig.ParamMask {
    var cursor = solver.domain.indexOf(local) orelse return null;
    while (solver.alias_source[cursor].get()) |source| cursor = source;
    const root = solver.domain.localAt(cursor);
    const params = solver.store.getLocalSpan(solver.store.getProcSpecImmediate(@fromBackingInt(proc)).args);
    for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
        if (@backingInt(GuardedList.at(params, position)) == root) return arc_sig.paramBit(position);
    }
    return null;
}

/// Solves `RcSig.checked_params` for every procedure with a body: the least
/// fixpoint of the parameters whose unit reaches a checked operand of the
/// body, and of those whose unit reaches an argument position the callee's
/// mask names. An external procedure's mask is the one its object solved.
fn solveCheckedParams(solver: *Solver) SolveError!void {
    const allocator = solver.allocator;
    const tracked = arc_sig.tracked_param_count;
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    for (solver.checked_consumes.items) |site| {
        if (!site.consumes(solver)) continue;
        const bit = paramBitOfUnit(solver, site.proc, site.local) orelse continue;
        solver.sigs[site.proc].checked_params |= bit;
    }
    for (solver.sigs, 0..) |sig, proc_index| {
        var bits = sig.checked_params;
        while (bits != 0) : (bits &= bits - 1) {
            try work.append(allocator, @intCast(proc_index * tracked + @ctz(bits)));
        }
    }

    // Propagate from each newly checked callee position to the direct calls
    // that pass an argument there, so only the arguments at checked
    // positions are traced back to the caller's parameters.
    if (work.items.len != 0 and solver.direct_calls.items.len != 0) {
        const proc_count = solver.sigs.len;
        const offsets = try allocator.alloc(u32, proc_count + 1);
        defer allocator.free(offsets);
        @memset(offsets, 0);
        for (solver.direct_calls.items) |call| offsets[@backingInt(call.callee) + 1] += 1;
        for (1..offsets.len) |index| offsets[index] += offsets[index - 1];
        const calls = try allocator.alloc(u32, solver.direct_calls.items.len);
        defer allocator.free(calls);
        const fill = try allocator.dupe(u32, offsets[0..proc_count]);
        defer allocator.free(fill);
        for (solver.direct_calls.items, 0..) |call, index| {
            calls[fill[@backingInt(call.callee)]] = @intCast(index);
            fill[@backingInt(call.callee)] += 1;
        }
        while (work.pop()) |key| {
            const callee = key / tracked;
            const position = key % tracked;
            for (calls[offsets[callee]..offsets[callee + 1]]) |call_index| {
                const call = solver.direct_calls.items[call_index];
                const args = solver.store.getLocalSpan(call.args);
                if (position >= GuardedList.borrowLen(args)) continue;
                const bit = paramBitOfUnit(solver, call.caller, GuardedList.at(args, position)) orelse continue;
                const caller_sig = &solver.sigs[call.caller];
                if ((caller_sig.checked_params & bit) != 0) continue;
                caller_sig.checked_params |= bit;
                try work.append(allocator, @intCast(call.caller * tracked + @ctz(bit)));
            }
        }
    }
    // A checked operand is consumed, and a demand on an alias is a demand on
    // its source, so every parameter whose unit reaches one is owned.
    for (solver.sigs) |sig| {
        if ((sig.checked_params & sig.borrowed_params) != 0) solveInvariant("ARC solved a borrowed parameter whose unit reaches a uniqueness check");
    }
}

/// A borrow of a component of an owned lender (an item of a list, the
/// payload of a box) keeps the lender live, and so shared, across every
/// statement up to the borrow's last read. When the lender's unit is
/// consumed at an operand that may check its count at runtime and only such
/// borrows are read afterwards, the borrow forces the check down its copy
/// path. Each such borrow is demanded: it retains its component, which
/// leaves the lender's own count untouched, and the lender's unit reaches
/// the check unshared. A borrow is detachable when the link of its lender
/// chain nearest the lender is a component borrow; a member of the lender's
/// place that is not (the lender, a pure alias of it, a slice sharing its
/// allocation, a borrow from a call, a borrow merging several lenders), or a
/// borrow with the lender among its further anchors, pins the lender, and
/// when one is read after the check nothing is demanded, since the check
/// copies either way.
/// Demands only flip false to true and every demanded local leaves its
/// lender's place, so the demands are settled to a fixpoint. Returns whether
/// any was demanded.
fn demandMutationCrossingBorrows(solver: *Solver, updates: *BindingUpdates, binding: *BindingResult) SolveError!bool {
    if (solver.component_borrow.count() == 0) return false;
    const allocator = solver.allocator;
    var sites = std.ArrayList(CheckedConsume).empty;
    defer sites.deinit(allocator);
    try sites.appendSlice(allocator, solver.checked_consumes.items);
    for (solver.direct_calls.items) |call| {
        const callee_sig = solver.sigs[@backingInt(call.callee)];
        const checked = callee_sig.checked_params & ~callee_sig.borrowed_params;
        if (checked == 0) continue;
        const args = solver.store.getLocalSpan(call.args);
        for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
            if ((checked & arc_sig.paramBit(position).?) == 0) continue;
            const arg = GuardedList.at(args, position);
            if (solver.domain.indexOf(arg) == null) continue;
            try sites.append(allocator, .{ .local = arg, .stmt = call.stmt, .proc = call.caller });
        }
    }
    if (sites.items.len == 0) return false;
    std.mem.sort(CheckedConsume, sites.items, {}, struct {
        fn lessThan(_: void, a: CheckedConsume, b: CheckedConsume) bool {
            return a.proc < b.proc;
        }
    }.lessThan);

    const Detachable = struct { root: u32, member: u32 };
    var pinned_members: std.ArrayList(u32) = .empty;
    defer pinned_members.deinit(allocator);
    var detachable: std.ArrayList(Detachable) = .empty;
    defer detachable.deinit(allocator);
    var anchors = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, binding.leader.len);
    defer anchors.deinit(allocator);
    var demanded: std.ArrayList(u32) = .empty;
    defer demanded.deinit(allocator);
    var any = false;
    while (true) {
        // Only a lender some borrowed component is anchored on can have a
        // detachable member; a site whose alias chain reaches none is
        // skipped without building the places.
        anchors.unsetAll();
        var components = solver.component_borrow.iterator(.{});
        while (components.next()) |component| {
            if (binding.borrowed.isSet(component) and !solver.demand[component]) anchors.set(binding.leader[component]);
        }
        var candidate = false;
        for (sites.items) |site| {
            if (site.consumes(solver) and anchoredAlongChain(solver, binding, &anchors, solver.domain.indexOf(site.local).?)) {
                candidate = true;
                break;
            }
        }
        if (!candidate) return any;
        var places = try EdgeRows.build(allocator, binding.leader.len, binding.leader);
        defer places.deinit(allocator);
        var further = try FurtherAnchorRows.build(allocator, binding);
        defer further.deinit(allocator);
        var order: ?UseOrder = null;
        defer if (order) |*active| active.deinit();
        var order_proc: u32 = 0;
        demanded.clearRetainingCapacity();
        for (sites.items) |site| {
            if (!site.consumes(solver)) continue;
            const consumed = solver.domain.indexOf(site.local).?;
            if (!anchoredAlongChain(solver, binding, &anchors, consumed)) continue;
            pinned_members.clearRetainingCapacity();
            detachable.clearRetainingCapacity();
            // The consumed unit is the operand's, carried to it through pure
            // aliases from each owned local along the alias chain; a borrow
            // of any of them keeps the unit shared.
            var lender = consumed;
            while (true) {
                try pinned_members.append(allocator, lender);
                for (places.row(lender)) |member| {
                    if (member == lender) continue;
                    if (detachRoot(solver, member, lender)) |root| {
                        try detachable.append(allocator, .{ .root = root, .member = member });
                    } else {
                        try pinned_members.append(allocator, member);
                    }
                }
                try pinned_members.appendSlice(allocator, further.row(lender));
                lender = solver.alias_source[lender].get() orelse break;
                if (binding.borrowed.isSet(lender)) break;
            }
            if (detachable.items.len == 0) continue;
            if (order == null or order_proc != site.proc) {
                if (order) |*active| active.deinit();
                order = null;
                order = try UseOrder.initFromStore(allocator, solver.store, @as(LIR.LirProcSpecId, @fromBackingInt(site.proc)));
                order_proc = site.proc;
            }
            if (try anyReadAfter(solver, &order.?, pinned_members.items, @backingInt(site.stmt))) continue;
            for (detachable.items) |entry| {
                if (solver.demand[entry.root]) continue;
                const local: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(entry.member)));
                if (!try order.?.usesAfter(@backingInt(site.stmt), local)) continue;
                solver.demand[entry.root] = true;
                try demanded.append(allocator, entry.root);
            }
        }
        if (demanded.items.len == 0) return any;
        any = true;
        try updateBindings(solver, updates, binding, demanded.items);
    }
}

/// Whether one of `members` is read after the statement `from`.
fn anyReadAfter(solver: *const Solver, order: *UseOrder, members: []const u32, from: u32) SolveError!bool {
    for (members) |member| {
        const local: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(member)));
        if (try order.usesAfter(from, local)) return true;
    }
    return false;
}

/// The borrowed locals with several anchors, listed under each anchor
/// beyond their `leader`: the members of other places that also read an
/// anchor's allocation.
const FurtherAnchorRows = struct {
    offsets: []u32,
    borrowers: []u32,

    fn build(allocator: Allocator, binding: *const BindingResult) Allocator.Error!FurtherAnchorRows {
        if (binding.extras.count() == 0) return .{ .offsets = &.{}, .borrowers = &.{} };
        const offsets = try allocator.alloc(u32, binding.leader.len + 1);
        errdefer allocator.free(offsets);
        @memset(offsets, 0);
        var entries = binding.extras.iterator();
        while (entries.next()) |entry| {
            for (binding.extrasOf(entry.key_ptr.*)) |anchor| offsets[anchor + 1] += 1;
        }
        for (1..offsets.len) |index| offsets[index] += offsets[index - 1];
        const borrowers = try allocator.alloc(u32, offsets[binding.leader.len]);
        errdefer allocator.free(borrowers);
        const fill = try allocator.dupe(u32, offsets[0..binding.leader.len]);
        defer allocator.free(fill);
        entries = binding.extras.iterator();
        while (entries.next()) |entry| {
            for (binding.extrasOf(entry.key_ptr.*)) |anchor| {
                borrowers[fill[anchor]] = entry.key_ptr.*;
                fill[anchor] += 1;
            }
        }
        return .{ .offsets = offsets, .borrowers = borrowers };
    }

    fn deinit(self: *FurtherAnchorRows, allocator: Allocator) void {
        allocator.free(self.offsets);
        allocator.free(self.borrowers);
    }

    fn row(self: *const FurtherAnchorRows, anchor: u32) []const u32 {
        if (self.offsets.len == 0) return &.{};
        return self.borrowers[self.offsets[anchor]..self.offsets[anchor + 1]];
    }
};

/// Whether `consumed` is owned and it, or an owned local its pure alias
/// chain leads back to, is in `anchors`.
fn anchoredAlongChain(solver: *const Solver, binding: *const BindingResult, anchors: *const std.bit_set.DynamicBitSetUnmanaged, consumed: u32) bool {
    var lender = consumed;
    while (!binding.borrowed.isSet(lender)) {
        if (anchors.isSet(lender)) return true;
        lender = solver.alias_source[lender].get() orelse return false;
    }
    return false;
}

/// The link of `member`'s lender chain nearest `lender` that is a
/// detachable component borrow, or null when the chain has none or merges
/// several lenders (a borrowed join parameter or a several-lender call
/// result) before reaching `lender`, since such a borrow reads more than one
/// component.
fn detachRoot(solver: *const Solver, member: u32, lender: u32) ?u32 {
    var root: ?u32 = null;
    var cursor = member;
    while (cursor != lender) {
        if (solver.join_param.isSet(cursor)) return null;
        if (solver.component_borrow.isSet(cursor) and !isDynamicView(solver, cursor)) root = cursor;
        cursor = switch (solver.defs[cursor]) {
            .borrow_capable => |source| source,
            .borrow_many => return null,
            .none, .multi, .fresh, .immortal => solveInvariant("ARC borrowed binding had no lender link"),
        };
    }
    return root;
}

fn flipParamIfRequired(solver: *Solver, local_index: u32, work: *std.ArrayList(u32)) SolveError!void {
    const proc_index = solver.param_proc[local_index].get() orelse return;
    const position = solver.param_position.get(local_index);
    if (position >= arc_sig.tracked_param_count) return;
    var sig = &solver.sigs[proc_index];
    if (sig.paramMode(position) == .owned) return;
    const required = solver.demand[local_index] or multiBoundOwned(solver, local_index);
    if (!required) return;
    if (solver.pinned.isSet(proc_index)) solveInvariant("ARC demanded a parameter its pinned signature borrows");
    sig.borrowed_params &= ~arc_sig.paramBit(position).?;
    try work.append(solver.allocator, proc_index * arc_sig.tracked_param_count + position);
}

/// Changes only the definition facts whose kind depends on solved return
/// modes: each direct-call result, or the join definition a call writes.
/// A call whose callee returns a borrow borrows from every refcounted
/// argument the return's lender mask names, and is immortal when it names
/// none. Multi-bound targets other than join parameters stay `.multi` under
/// every return signature. Appends each local whose definition changed: a
/// call's target, or the join parameter a changed join definition writes.
fn updateDirectCallResultDefs(solver: *Solver, changed: *std.ArrayList(u32)) SolveError!void {
    for (solver.unique_calls.items) |call| {
        const target = solver.domain.indexOf(call.target) orelse continue;
        if (solver.defs[target] == .multi) continue;
        const updated = try callResultDef(solver, call, solver.defs[target]);
        if (std.meta.eql(updated, solver.defs[target])) continue;
        solver.defs[target] = updated;
        try changed.append(solver.allocator, target);
    }
    for (solver.join_defs.items) |*def| {
        const call = def.call.get() orelse continue;
        const updated = try callResultDef(solver, solver.unique_calls.items[call], def.kind);
        if (std.meta.eql(updated, def.kind)) continue;
        def.kind = updated;
        if (changed.getLastOrNull() != def.param) try changed.append(solver.allocator, def.param);
    }
}

/// The definition a call's result has under its callee's current return
/// signature: `current` itself when that is already it.
fn callResultDef(solver: *Solver, call: UniqueCallFact, current: DefKind) SolveError!DefKind {
    const callee_sig = solver.sigs[@backingInt(call.callee)];
    if (callee_sig.ret_mode != .borrowed) return .fresh;
    const args = solver.store.getLocalSpan(call.args);
    const start: u32 = @intCast(solver.many_sources.items.len);
    for (0..GuardedList.borrowLen(args)) |position| {
        const bit = arc_sig.paramBit(position) orelse break;
        if ((callee_sig.ret_lenders & bit) == 0) continue;
        const arg_index = solver.domain.indexOf(GuardedList.at(args, position)) orelse continue;
        if (std.mem.findScalar(u32, solver.many_sources.items[start..], arg_index) != null) continue;
        try solver.many_sources.append(solver.allocator, arg_index);
    }
    const len: u32 = @intCast(solver.many_sources.items.len - start);
    switch (len) {
        0 => return .immortal,
        1 => {
            const source = solver.many_sources.items[start];
            solver.many_sources.shrinkRetainingCapacity(start);
            return .{ .borrow_capable = source };
        },
        else => {
            if (current == .borrow_many) {
                const range = current.borrow_many;
                if (std.mem.eql(u32, solver.many_sources.items[range.start..][0..range.len], solver.many_sources.items[start..])) {
                    solver.many_sources.shrinkRetainingCapacity(start);
                    return current;
                }
            }
            return .{ .borrow_many = .{ .start = start, .len = len } };
        },
    }
}

/// Records a pure same-value alias edge. A local bound more than once stops
/// propagating (its def degrades to `.multi` and it never borrows anyway).
fn noteAlias(solver: *Solver, target: LIR.LocalId, source: LIR.LocalId) void {
    const index = solver.domain.indexOf(target) orelse return;
    const source_index = solver.domain.indexOf(source) orelse
        solveInvariant("ARC pure-alias source was outside the ARC-local domain");
    solver.alias_source[index] = if (solver.alias_source[index] == .none and
        solver.defs[index] != .multi)
        .some(source_index)
    else
        .none;
}

/// Records one definition of `local`. A local defined more than once is
/// `.multi`: no single definition names its value, so it carries no pure
/// same-value alias edge either, whichever definition came first.
fn noteDef(solver: *Solver, local: LIR.LocalId, kind: DefKind) void {
    const index = solver.domain.indexOf(local) orelse return;
    solver.defs[index] = switch (solver.defs[index]) {
        .none => kind,
        .multi, .fresh, .borrow_capable, .immortal, .borrow_many => .multi,
    };
    if (solver.defs[index] == .multi) solver.alias_source[index] = .none;
}

fn noteBorrowDef(solver: *Solver, target: LIR.LocalId, source: LIR.LocalId) void {
    const source_index = solver.domain.indexOf(source) orelse {
        if (solver.domain.indexOf(target) != null) {
            invariant(
                "ARC borrow source was outside the ARC-local domain: target={d} source={d} target_rc={} source_rc={}",
                .{
                    @backingInt(target),
                    @backingInt(source),
                    solver.rc_local[@backingInt(target)],
                    solver.rc_local[@backingInt(source)],
                },
            );
        }
        return;
    };
    noteDef(solver, target, .{ .borrow_capable = source_index });
}

fn noteDemand(solver: *Solver, local: LIR.LocalId) void {
    const index = solver.domain.indexOf(local) orelse return;
    solver.demand[index] = true;
}

fn liftVisibilityLink(solver: *Solver, a: LIR.LocalId, b: LIR.LocalId) SolveError!void {
    if (!solver.thread_confined_rc or a == b) return;
    if (solver.carriers.indexOf(a) == null or solver.carriers.indexOf(b) == null) return;
    try solver.visibility_facts.append(solver.allocator, .{ .link = .{ .a = a, .b = b } });
}

fn liftVisibilitySeed(solver: *Solver, local: LIR.LocalId) SolveError!void {
    if (!solver.thread_confined_rc) return;
    if (solver.carriers.indexOf(local) == null) return;
    try solver.visibility_facts.append(solver.allocator, .{ .seed = local });
}

/// The binding facts of an `assign_struct` or `assign_tag`. Its layout is
/// by value, so the aggregate holds exactly the units of its refcounted
/// operands: with none it is immortal, with one it holds that operand's unit
/// and borrows from it unless demanded, and with more it is a fresh value
/// owning one unit of each.
fn liftAggregateBinding(solver: *Solver, proc_index: u32, current: LIR.CFStmtId, target: LIR.LocalId, operands: anytype) SolveError!void {
    const allocator = solver.allocator;
    var counted: ?LIR.LocalId = null;
    var counted_len: usize = 0;
    for (0..GuardedList.borrowLen(operands)) |index| {
        const operand = GuardedList.at(operands, index);
        if (solver.domain.indexOf(operand) == null) continue;
        counted = operand;
        counted_len += 1;
    }
    switch (counted_len) {
        0 => try solver.binding_facts.append(allocator, .{ .immortal = target }),
        1 => {
            try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = target, .source = counted.? } });
            try solver.binding_facts.append(allocator, .{ .aggregate_unit = .{ .target = target, .source = counted.? } });
            const built: LenderBorrow = .{ .flow = .{ .target = target, .source = counted.? }, .stmt = current, .proc = proc_index };
            try solver.lender_borrows.append(allocator, built);
            try solver.merged_defs.append(allocator, built);
        },
        else => {
            try solver.binding_facts.append(allocator, .{ .fresh = target });
            for (0..GuardedList.borrowLen(operands)) |index| {
                try solver.binding_facts.append(allocator, .{ .demand = GuardedList.at(operands, index) });
            }
        },
    }
}

/// Records `local` as bound by `stmt` unless an earlier statement of the
/// lift binds it.
fn noteDefStmt(solver: *Solver, local: LIR.LocalId) void {
    const index = solver.domain.indexOf(local) orelse return;
    if (solver.def_stmt[index] == .none) solver.def_stmt[index] = .some(solver.current_def_stmt);
}

/// Records `join` as binding its parameter `param`, in place of any
/// statement before the join that writes the parameter's entry value.
fn noteParamJoin(solver: *Solver, param: u32, join: LIR.CFStmtId) SolveError!void {
    if (solver.def_stmt[param].get()) |bound| {
        if (bound != @backingInt(join) and solver.store.getCFStmtImmediate(@fromBackingInt(bound)).* == .join) {
            const entry = try solver.extra_param_joins.getOrPut(solver.allocator, param);
            if (!entry.found_existing) entry.value_ptr.* = .empty;
            try entry.value_ptr.append(solver.allocator, @backingInt(join));
            return;
        }
    }
    solver.def_stmt[param] = .some(@backingInt(join));
}

fn liftSharedStmtFacts(solver: *Solver, proc_index: u32, current: LIR.CFStmtId) SolveError!void {
    const store = solver.store;
    const allocator = solver.allocator;
    solver.current_def_stmt = @backingInt(current);
    body_clone.forEachStmtDef(store, store.getCFStmtImmediate(current).*, solver, noteDefStmt);
    switch (store.getCFStmtImmediate(current).*) {
        .assign_ref => |assign| {
            switch (assign.op.kind) {
                .local => {
                    if (assign.target != assign.op.source) {
                        try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = assign.op.source } });
                        try solver.binding_facts.append(allocator, .{ .alias = .{ .target = assign.target, .source = assign.op.source } });
                    } else {
                        try solver.binding_facts.append(allocator, .{ .multi = assign.target });
                    }
                },
                .discriminant => try solver.binding_facts.append(allocator, .{ .fresh = assign.target }),
                .field => try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = assign.op.source } }),
                .tag_payload => try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = assign.op.source } }),
                .tag_payload_struct => {
                    try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = assign.op.source } });
                    if (solver.layouts.getLayout(store.getLocal(assign.op.source).layout_idx).tag == .dynamic) {
                        try solver.binding_facts.append(allocator, .{ .complete_projection = .{ .target = assign.target, .source = assign.op.source } });
                    }
                },
                inline .list_reinterpret, .nominal => {
                    try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = assign.op.source } });
                    try solver.binding_facts.append(allocator, .{ .alias = .{ .target = assign.target, .source = assign.op.source } });
                },
            }
            switch (assign.op.kind) {
                .local => {
                    try liftVisibilityLink(solver, assign.target, assign.op.source);
                    try solver.unique_facts.append(allocator, .{ .alias = .{ .target = assign.target, .source = assign.op.source, .stmt = current } });
                },
                inline .list_reinterpret, .nominal => {
                    try liftVisibilityLink(solver, assign.target, assign.op.source);
                    try solver.unique_facts.append(allocator, .{ .alias = .{ .target = assign.target, .source = assign.op.source, .stmt = current } });
                },
                inline .field, .tag_payload, .tag_payload_struct => |kind| {
                    try liftVisibilityLink(solver, assign.target, assign.op.source);
                    if (!readsOnlyInlineRepresentation(store, solver.layouts, assign.op, assign.target)) {
                        const target_tag = solver.layouts.getLayout(store.getLocal(assign.target).layout_idx).tag;
                        if (kind == .field and
                            solver.layouts.getLayout(store.getLocal(assign.op.source).layout_idx).tag == .struct_ and
                            (target_tag == .list or target_tag == .list_of_zst))
                        {
                            try solver.unique_facts.append(allocator, .{ .field_repr = .{ .target = assign.target, .source = assign.op.source } });
                        } else {
                            try solver.unique_facts.append(allocator, .{ .read = assign.op.source });
                        }
                    }
                },
                .discriminant => {
                    try solver.unique_facts.append(allocator, .{ .read = assign.op.source });
                },
            }
        },
        .assign_literal => |assign| {
            switch (assign.value) {
                // An image literal lives in the program image with a constant
                // count on every backend (design.md "Borrows Beyond One
                // Lender").
                .str_literal, .static_data, .bytes_literal => try solver.binding_facts.append(allocator, .{ .immortal = assign.target }),
                .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .proc_ref => try solver.binding_facts.append(allocator, .{ .fresh = assign.target }),
            }
            if (assign.value == .proc_ref) {
                solver.address_taken.set(@backingInt(assign.value.proc_ref));
            }
        },
        .init_uninitialized => {},
        .assign_call => |assign| {
            try solver.unique_calls.append(allocator, .{
                .callee = assign.proc,
                .args = assign.args,
                .target = assign.target,
                .stmt = current,
            });
            try solver.binding_facts.append(allocator, .{ .call_result = .{
                .target = assign.target,
                .call = @intCast(solver.unique_calls.items.len - 1),
            } });
            const args = store.getLocalSpan(assign.args);
            const callee = store.getProcSpec(assign.proc);
            if (callee.body == .none) {
                for (0..GuardedList.borrowLen(args)) |arg_index| {
                    try liftVisibilitySeed(solver, GuardedList.at(args, arg_index));
                }
                try liftVisibilitySeed(solver, assign.target);
            } else {
                const params = store.getLocalSpan(callee.args);
                for (0..GuardedList.borrowLen(args)) |position| {
                    if (position >= params.len) break;
                    try liftVisibilityLink(solver, GuardedList.at(args, position), GuardedList.at(params, position));
                }
            }
        },
        .assign_call_erased => |assign_stmt| {
            const assign = store.stmtRow(assign_stmt.data);
            if (assign.reuse_closure) solveInvariant("erased call was marked transferring before ARC");
            try solver.binding_facts.append(allocator, .{ .fresh = assign_stmt.target });
            // An erased call demands its closure's unit: where the unit dies
            // at the call, emission moves it into the callee, which reads the
            // captures out of it unshared and can repack it as its result.
            // Where it does not die there, the call borrows it.
            try solver.binding_facts.append(allocator, .{ .demand = LIR.erasedCallOwner(assign) });
            const args = store.getLocalSpan(assign.args);
            for (0..GuardedList.borrowLen(args)) |index| {
                const arg = GuardedList.at(args, index);
                try solver.binding_facts.append(allocator, .{ .demand = arg });
                try liftVisibilitySeed(solver, arg);
            }
            try liftVisibilitySeed(solver, assign.closure);
            try liftVisibilitySeed(solver, assign_stmt.target);
            if (assign.result_reuse) {
                try solver.unique_facts.append(allocator, .{ .consume = .{ .local = LIR.erasedCallOwner(assign), .stmt = current } });
            } else {
                try solver.unique_facts.append(allocator, .{ .destroy = assign.closure });
            }
            for (0..GuardedList.borrowLen(args)) |index| {
                try solver.unique_facts.append(allocator, .{ .destroy = GuardedList.at(args, index) });
            }
        },
        .assign_packed_erased_fn => |assign_stmt| {
            const assign = store.stmtRow(assign_stmt.data);
            solver.address_taken.set(@backingInt(assign.proc));
            try solver.binding_facts.append(allocator, .{ .fresh = assign_stmt.target });
            if (assign.capture.get()) |capture| try solver.binding_facts.append(allocator, .{ .demand = capture });
            if (assign.reuse.get()) |reuse| try solver.binding_facts.append(allocator, .{ .demand = reuse });
            if (assign.capture.get()) |capture| try liftVisibilityLink(solver, assign_stmt.target, capture);
            if (assign.capture.get()) |capture| try solver.unique_facts.append(allocator, .{ .destroy = capture });
            if (assign.reuse.get()) |reuse| try solver.unique_facts.append(allocator, .{ .consume = .{ .local = reuse, .stmt = current } });
        },
        .assign_low_level => |assign| {
            const rc_effect = inferenceRcEffect(solver, assign.op, store.stmtRow(assign.rc_effect));
            const args = store.getLocalSpan(assign.args);
            if (assign.op.arcBorrowedResultVariant() != null and assign.op.deadLenderArg() == null) {
                const consumed = store.stmtRow(assign.rc_effect).consume_args;
                for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                    if ((consumed & (@as(u64, 1) << @as(u6, @intCast(position)))) == 0) continue;
                    const flow: OwnershipFlow = .{
                        .target = assign.target,
                        .source = GuardedList.at(args, position),
                    };
                    try solver.binding_facts.append(allocator, .{ .consuming_result = flow });
                    try solver.lender_borrows.append(allocator, .{ .flow = flow, .stmt = current, .proc = proc_index });
                }
            }
            const borrow_source = lowLevelBorrowSource(solver.domain, rc_effect, args);
            if (rc_effect.retain_result and borrow_source != null) {
                const source: LIR.LocalId = @fromBackingInt(@intCast(solver.domain.localAt(borrow_source.?)));
                try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = source } });
                if (rc_effect.result_shares_args == 0) {
                    if (solver.domain.indexOf(assign.target)) |target| solver.component_borrow.set(target);
                }
            } else {
                try solver.binding_facts.append(allocator, .{ .fresh = assign.target });
            }
            for (0..GuardedList.borrowLen(args)) |index| {
                const arg = GuardedList.at(args, index);
                if (index >= 64) {
                    try solver.binding_facts.append(allocator, .{ .demand = arg });
                    continue;
                }
                const bit = @as(u64, 1) << @as(u6, @intCast(index));
                if ((rc_effect.consume_args & bit) != 0 or
                    (rc_effect.retain_args & bit) != 0)
                {
                    try solver.binding_facts.append(allocator, .{ .demand = arg });
                }
            }
            if (assign.op == .erased_capture_load) {
                try solver.capture_records.append(allocator, .{
                    .record = assign.target,
                    .owner = GuardedList.at(args, assign.op.deadLenderArg().?),
                    .proc = @fromBackingInt(@intCast(proc_index)),
                });
                try liftVisibilitySeed(solver, assign.target);
            } else {
                for (0..@min(GuardedList.borrowLen(args), 64)) |address| {
                    if ((rc_effect.args_stored_into & (@as(u64, 1) << @as(u6, @intCast(address)))) == 0) continue;
                    for (0..@min(GuardedList.borrowLen(args), 64)) |stored| {
                        if ((rc_effect.consume_args & (@as(u64, 1) << @as(u6, @intCast(stored)))) == 0) continue;
                        try liftVisibilityLink(solver, GuardedList.at(args, address), GuardedList.at(args, stored));
                    }
                }
                const shared = resultSharedArgs(assign.op, rc_effect);
                for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                    if ((shared & (@as(u64, 1) << @as(u6, @intCast(position)))) == 0) continue;
                    try liftVisibilityLink(solver, assign.target, GuardedList.at(args, position));
                }
            }
            for (0..GuardedList.borrowLen(args)) |position| {
                const arg = GuardedList.at(args, position);
                if (position >= 64) {
                    try solver.unique_facts.append(allocator, .{ .destroy = arg });
                    continue;
                }
                const bit = @as(u64, 1) << @as(u6, @intCast(position));
                var read_only = true;
                if ((rc_effect.consume_args & bit) != 0) {
                    try solver.unique_facts.append(allocator, .{ .consume = .{ .local = arg, .stmt = current } });
                    read_only = false;
                }
                if ((rc_effect.retain_args & bit) != 0) {
                    try solver.unique_facts.append(allocator, .{ .destroy = arg });
                    read_only = false;
                }
                if (read_only and (assign.op.representationArgs() & bit) == 0)
                    try solver.unique_facts.append(allocator, .{ .read = arg });
            }
        },
        .assign_list => |assign| {
            try solver.binding_facts.append(allocator, .{ .fresh = assign.target });
            const elems = store.getLocalSpan(assign.elems);
            for (0..GuardedList.borrowLen(elems)) |index| {
                const elem = GuardedList.at(elems, index);
                try solver.binding_facts.append(allocator, .{ .demand = elem });
                try liftVisibilityLink(solver, assign.target, elem);
                try solver.unique_facts.append(allocator, .{ .destroy = elem });
            }
        },
        .assign_struct => |assign| {
            const fields = store.getLocalSpan(assign.fields);
            try liftAggregateBinding(solver, proc_index, current, assign.target, fields);
            for (0..GuardedList.borrowLen(fields)) |index| {
                const field = GuardedList.at(fields, index);
                try liftVisibilityLink(solver, assign.target, field);
                try solver.unique_facts.append(allocator, .{ .consume = .{ .local = field, .stmt = current } });
            }
        },
        .assign_tag => |assign| {
            if (assign.payload) |payload| {
                try liftAggregateBinding(solver, proc_index, current, assign.target, &[_]LIR.LocalId{payload});
                try liftVisibilityLink(solver, assign.target, payload);
                try solver.unique_facts.append(allocator, .{ .consume = .{ .local = payload, .stmt = current } });
            } else {
                try liftAggregateBinding(solver, proc_index, current, assign.target, &[_]LIR.LocalId{});
            }
        },
        .store_struct => |assign| {
            try solver.binding_facts.append(allocator, .{ .demand = assign.dest });
            const fields = store.getLocalSpan(assign.fields);
            for (0..GuardedList.borrowLen(fields)) |index| {
                const field = GuardedList.at(fields, index);
                try solver.binding_facts.append(allocator, .{ .demand = field });
                try liftVisibilityLink(solver, assign.dest, field);
                try solver.unique_facts.append(allocator, .{ .consume = .{ .local = field, .stmt = current } });
            }
        },
        .store_tag => |assign| {
            try solver.binding_facts.append(allocator, .{ .demand = assign.dest });
            if (assign.payload) |payload| {
                try solver.binding_facts.append(allocator, .{ .demand = payload });
                try liftVisibilityLink(solver, assign.dest, payload);
                try solver.unique_facts.append(allocator, .{ .consume = .{ .local = payload, .stmt = current } });
            }
        },
        .set_local => |assign| {
            switch (assign.mode) {
                // A write into a join parameter is a flow edge: the parameter
                // borrows the value when nothing demands the parameter, and a
                // demand on it is a demand on the value.
                .initialize_join_param => if (assign.target != assign.value) {
                    try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = assign.target, .source = assign.value } });
                    const write: OwnershipFlow = .{ .target = assign.target, .source = assign.value };
                    try solver.binding_facts.append(allocator, .{ .join_write = write });
                    if (solver.domain.indexOf(assign.target) != null) {
                        try solver.merged_defs.append(allocator, .{ .flow = write, .stmt = current, .proc = proc_index });
                    }
                } else {
                    try solver.binding_facts.append(allocator, .{ .multi = assign.target });
                },
                .replace_existing => {
                    try solver.binding_facts.append(allocator, .{ .fresh = assign.target });
                    if (assign.target != assign.value) try solver.binding_facts.append(allocator, .{ .demand = assign.value });
                },
            }
            try liftVisibilityLink(solver, assign.target, assign.value);
            switch (assign.mode) {
                .initialize_join_param => if (assign.target != assign.value) {
                    try solver.unique_facts.append(allocator, .{ .join_incoming = .{
                        .target = assign.target,
                        .source = assign.value,
                        .stmt = current,
                    } });
                },
                .replace_existing => {
                    try solver.unique_facts.append(allocator, .{ .destroy = assign.target });
                    try solver.unique_facts.append(allocator, .{ .destroy = assign.value });
                },
            }
        },
        .debug => |debug_stmt| try solver.unique_facts.append(allocator, .{ .read = debug_stmt.message }),
        // The failure report takes ownership of the message.
        .expect_err => |expect_err_stmt| {
            try solver.binding_facts.append(allocator, .{ .demand = expect_err_stmt.message });
            try solver.unique_facts.append(allocator, .{ .consume = .{ .local = expect_err_stmt.message, .stmt = current } });
        },
        .expect => |expect_stmt| try solver.unique_facts.append(allocator, .{ .read = expect_stmt.condition }),
        .incref => |rc| try solver.unique_facts.append(allocator, .{ .destroy = rc.value }),
        .decref => {},
        .decref_if_initialized => |rc| {
            try solver.binding_facts.append(allocator, .{ .demand = rc.value });
            try solver.unique_facts.append(allocator, .{ .read = rc.cond });
        },
        .free => {},
        .switch_stmt => |switch_stmt| {
            try solver.unique_facts.append(allocator, .{ .read = switch_stmt.cond });
        },
        .switch_initialized_payload => |switch_stmt| try solver.unique_facts.append(allocator, .{ .read = switch_stmt.cond }),
        .str_match => |str_match_stmt| {
            const str_match = store.stmtRow(str_match_stmt.data);
            try solver.unique_facts.append(allocator, .{ .read = str_match_stmt.source });
            const steps = store.getStrMatchSteps(str_match.steps);
            for (0..GuardedList.borrowLen(steps)) |step_index| {
                const step = GuardedList.at(steps, step_index);
                switch (step.capture) {
                    .discard => {},
                    .view => |local| {
                        try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = local, .source = str_match_stmt.source } });
                        try liftVisibilityLink(solver, local, str_match_stmt.source);
                    },
                }
            }
        },
        .str_match_set => |str_match_set| {
            try solver.unique_facts.append(allocator, .{ .read = str_match_set.source });
            const arms = store.getStrMatchArms(str_match_set.arms);
            for (0..GuardedList.borrowLen(arms)) |arm_index| {
                const arm = GuardedList.at(arms, arm_index);
                const steps = store.getStrMatchSteps(arm.steps);
                for (0..GuardedList.borrowLen(steps)) |step_index| {
                    const step = GuardedList.at(steps, step_index);
                    switch (step.capture) {
                        .discard => {},
                        .view => |local| {
                            try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = local, .source = str_match_set.source } });
                            try liftVisibilityLink(solver, local, str_match_set.source);
                        },
                    }
                }
            }
        },
        .join => |join_stmt| {
            // Join parameters are bound by every jump; each definition that
            // writes one is its own fact (`noteJoinDef`).
            const params = store.getLocalSpan(join_stmt.params);
            for (0..GuardedList.borrowLen(params)) |param_index| {
                const param = GuardedList.at(params, param_index);
                if (solver.domain.indexOf(param)) |arc_index| {
                    try noteParamJoin(solver, arc_index, current);
                    solver.join_param.set(arc_index);
                }
                try solver.unique_facts.append(allocator, .{ .join_target = param });
            }
            const join_extra = store.stmtRowOrDefault(join_stmt.extra);
            const maybe_uninitialized_params = store.getLocalSpan(join_extra.maybe_uninitialized_params);
            const maybe_uninitialized_conditions = store.getLocalSpan(join_extra.maybe_uninitialized_conditions);
            const maybe_uninitialized_condition_masks = store.getU64Span(join_extra.maybe_uninitialized_condition_masks);
            if (maybe_uninitialized_params.len != maybe_uninitialized_conditions.len or maybe_uninitialized_params.len != maybe_uninitialized_condition_masks.len) {
                solveInvariant("maybe-uninitialized join metadata arity mismatch");
            }
            for (0..GuardedList.borrowLen(maybe_uninitialized_params)) |index| {
                const param = GuardedList.at(maybe_uninitialized_params, index);
                const condition = GuardedList.at(maybe_uninitialized_conditions, index);
                const mask = GuardedList.at(maybe_uninitialized_condition_masks, index);
                const param_index = solver.domain.indexOf(param) orelse continue;
                solver.maybe_uninitialized_join_param.set(param_index);
                solver.maybe_uninitialized_condition.set(param_index, @backingInt(condition));
                solver.maybe_uninitialized_condition_mask.set(param_index, mask);
            }
        },
        .ret => |ret_stmt| try solver.unique_facts.append(allocator, .{ .consume = .{ .local = ret_stmt.value, .stmt = current } }),
        .crash => |crash_stmt| if (crash_stmt.msg.localId()) |message| {
            try solver.binding_facts.append(allocator, .{ .demand = message });
            try solver.unique_facts.append(allocator, .{ .consume = .{ .local = message, .stmt = current } });
        },
        .jump => {},
        .runtime_error, .comptime_exhaustiveness_failed => {},
        .dyn => |dyn_stmt| try liftDynStmtFacts(solver, current, dyn_stmt.target, store.stmtRow(dyn_stmt.data)),
    }
}

/// Lifts the facts of one `dyn` statement from `DynOps.ownership`. Every
/// operand outside the ARC domain (descriptors, names, dictionaries, scalars)
/// carries no ownership, so a statement's refcounted operands are exactly its
/// value operands. A component read borrows from its base as a payload
/// `assign_ref` does, and a component of a base outside the domain (a
/// dictionary's method) is an immortal value, owned as a static literal is.
/// `copy` is a pure alias as `assign_ref .local` is; a construction consumes
/// its values into a fresh owned target as `assign_struct` does; an
/// operand-borrowing operation reads its values and defines a fresh target;
/// `call_erased` borrows the callable, consumes the argument record, and
/// defines a fresh foreign result.
fn liftDynStmtFacts(solver: *Solver, current: LIR.CFStmtId, target: ?LIR.LocalId, op: LIR.DynOp) SolveError!void {
    const allocator = solver.allocator;
    const Lift = struct {
        solver: *Solver,
        target: LIR.LocalId,

        fn consumed(self: *const @This(), value: LIR.LocalId) SolveError!void {
            if (self.solver.domain.indexOf(value) == null) return;
            try self.solver.binding_facts.append(self.solver.allocator, .{ .demand = value });
            try liftVisibilityLink(self.solver, self.target, value);
            try self.solver.unique_facts.append(self.solver.allocator, .{ .destroy = value });
        }

        fn borrowed(self: *const @This(), value: LIR.LocalId) SolveError!void {
            if (self.solver.domain.indexOf(value) == null) return;
            try liftVisibilityLink(self.solver, self.target, value);
            try self.solver.unique_facts.append(self.solver.allocator, .{ .read = value });
        }
    };
    switch (DynOps.ownership(op)) {
        .none => if (target) |defined| try solver.binding_facts.append(allocator, .{ .fresh = defined }),
        .borrow_component => |base| {
            const defined = target orelse solveInvariant("ARC dyn component read had no target");
            if (solver.domain.indexOf(base) == null) {
                try solver.binding_facts.append(allocator, .{ .fresh = defined });
                return;
            }
            try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = defined, .source = base } });
            try liftVisibilityLink(solver, defined, base);
            try solver.unique_facts.append(allocator, .{ .read = base });
        },
        .alias => |source| {
            const defined = target orelse solveInvariant("ARC dyn copy had no target");
            // A copy of a value with no reference-counted content (a closed
            // value stored into a dynamic local) holds none either: it is a
            // fresh value.
            if (solver.domain.indexOf(source) == null) {
                try solver.binding_facts.append(allocator, .{ .fresh = defined });
                return;
            }
            if (defined != source) {
                try solver.binding_facts.append(allocator, .{ .borrow = .{ .target = defined, .source = source } });
                try solver.binding_facts.append(allocator, .{ .alias = .{ .target = defined, .source = source } });
            } else {
                try solver.binding_facts.append(allocator, .{ .multi = defined });
            }
            try liftVisibilityLink(solver, defined, source);
            try solver.unique_facts.append(allocator, .{ .alias = .{ .target = defined, .source = source, .stmt = current } });
        },
        .construct => {
            const defined = target orelse solveInvariant("ARC dyn construction had no target");
            try solver.binding_facts.append(allocator, .{ .fresh = defined });
            const lift: Lift = .{ .solver = solver, .target = defined };
            try DynOps.Operands.of(op).each(solver.store, &lift, Lift.consumed);
        },
        .borrow_operands => {
            const defined = target orelse solveInvariant("ARC dyn operand read had no target");
            try solver.binding_facts.append(allocator, .{ .fresh = defined });
            const lift: Lift = .{ .solver = solver, .target = defined };
            try DynOps.Operands.of(op).each(solver.store, &lift, Lift.borrowed);
        },
        .call_erased => {
            const defined = target orelse solveInvariant("ARC dyn erased call had no target");
            const call = op.call_erased;
            if (call.reuse_closure) solveInvariant("erased call was marked transferring before ARC");
            try solver.binding_facts.append(allocator, .{ .fresh = defined });
            // As for `assign_call_erased`: the call demands its closure's unit.
            try solver.binding_facts.append(allocator, .{ .demand = LIR.erasedCallOwner(call) });
            if (call.args) |args| {
                try solver.binding_facts.append(allocator, .{ .demand = args });
                try liftVisibilitySeed(solver, args);
            }
            try liftVisibilitySeed(solver, call.closure);
            try liftVisibilitySeed(solver, defined);
            if (call.result_reuse) {
                try solver.unique_facts.append(allocator, .{ .consume = .{ .local = LIR.erasedCallOwner(call), .stmt = current } });
            } else {
                try solver.unique_facts.append(allocator, .{ .destroy = call.closure });
            }
            if (call.args) |args| try solver.unique_facts.append(allocator, .{ .destroy = args });
        },
    }
}

/// Returns the single refcounted argument named by `result_borrows_args`, or
/// null when the mask names zero or several refcounted arguments.
fn lowLevelBorrowSource(
    domain: *const ArcLocalDomain,
    rc_effect: LIR.LowLevel.RcEffect,
    args: anytype,
) ?u32 {
    if (rc_effect.result_borrows_args == 0) return null;
    var source: ?u32 = null;
    for (0..GuardedList.borrowLen(args)) |index| {
        const arg = GuardedList.at(args, index);
        if (index >= 64) break;
        const bit = @as(u64, 1) << @as(u6, @intCast(index));
        if ((rc_effect.result_borrows_args & bit) == 0) continue;
        const arg_index = domain.indexOf(arg) orelse continue;
        if (source != null and source != arg_index) return null;
        source = arg_index;
    }
    return source;
}

fn computePins(solver: *Solver, roots: []const LIR.LirProcSpecId) SolveError!void {
    fillPinnedProcContracts(solver.store, roots, &solver.pinned);
    fillStabilityPins(solver.store, roots, &solver.stability_pinned);
    debugAssertAddressTakenPinned(solver.store, &solver.address_taken, &solver.pinned);
}

/// A procedure whose address a value holds is always an erased-callable
/// specialization, a separate procedure from the one direct calls reach, so
/// its fixed all-owned convention never constrains the signature direct
/// callers see (design.md "Erased Callables Are Separate Specializations").
fn debugAssertAddressTakenPinned(
    store: *const LirStore,
    address_taken: *const std.bit_set.DynamicBitSetUnmanaged,
    pinned: *const std.bit_set.DynamicBitSetUnmanaged,
) void {
    if (@import("builtin").mode != .debug) return;
    var iter = address_taken.iterator(.{});
    while (iter.next()) |proc_index| {
        if (!pinned.isSet(proc_index)) {
            const proc = store.getProcSpec(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            invariant("ARC invariant violated: proc {d} with ABI {s} has its address taken without an erased-callable ABI", .{ proc_index, @tagName(proc.abi) });
        }
    }
}

/// Computes the pinned-proc set over a freshly allocated bit set; the
/// certifier mirrors the visibility analysis from this.
pub fn computePinnedProcs(
    allocator: Allocator,
    store: *const LirStore,
    roots: []const LIR.LirProcSpecId,
) SolveError!std.bit_set.DynamicBitSetUnmanaged {
    var pinned = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, store.procSpecCount());
    errdefer pinned.deinit(allocator);
    fillPinnedProcContracts(store, roots, &pinned);
    return pinned;
}

fn fillPinnedProcContracts(
    store: *const LirStore,
    roots: []const LIR.LirProcSpecId,
    pinned: *std.bit_set.DynamicBitSetUnmanaged,
) void {
    for (roots) |root| {
        pinned.set(@backingInt(root));
    }
    for (0..store.procSpecCount()) |proc_index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        // Code compiled against an earlier body of a stable procedure calls
        // it by identity; its signature is the one its types determine
        // (`LIR.LirProcSpec.stable_signature`).
        if (pinnedByAbi(proc) or proc.stable_signature) {
            pinned.set(proc_index);
        }
    }
}

fn pinnedByAbi(proc: *const LIR.LirProcSpec) bool {
    return proc.arcBody() == null or proc.hosted.get() != null or switch (proc.abi) {
        .roc => false,
        // The uniform erased-callable ABI, in either form, fixes an
        // all-owned convention: the argument record and result are owned.
        .erased_callable, .erased_record => true,
    };
}

/// The procedures pinned only because they are stable: no root and no ABI
/// pins them, and their body is this program's.
fn fillStabilityPins(
    store: *const LirStore,
    roots: []const LIR.LirProcSpecId,
    stability_pinned: *std.bit_set.DynamicBitSetUnmanaged,
) void {
    for (0..store.procSpecCount()) |proc_index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        if (proc.stable_signature and !pinnedByAbi(proc)) stability_pinned.set(proc_index);
    }
    for (roots) |root| stability_pinned.unset(@backingInt(root));
}

fn computeVisibilityFromFacts(
    allocator: Allocator,
    solver: *const Solver,
) SolveError!std.bit_set.DynamicBitSetUnmanaged {
    const domain = solver.carriers;
    const arc_count = domain.arc_to_local.len;
    var sets = try collections.DisjointSets.init(allocator, arc_count);
    defer sets.deinit(allocator);

    var seeds = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, arc_count);
    defer seeds.deinit(allocator);
    for (solver.visibility_facts.items) |fact| switch (fact) {
        .link => |link| sets.unite(domain.indexOf(link.a).?, domain.indexOf(link.b).?),
        .seed => |local| seeds.set(domain.indexOf(local).?),
    };

    // Direct-call return flow depends only on the lifted call and return
    // facts, but returns may be encountered after their callers during the
    // structural walk, so connect them after the lift is complete.
    for (solver.unique_calls.items) |call| {
        if (solver.store.getProcSpecImmediate(call.callee).body == .none) continue;
        const target = domain.indexOf(call.target) orelse continue;
        for (solver.proc_returns.of(@backingInt(call.callee))) |return_local| {
            const returned = domain.indexOfRaw(return_local) orelse continue;
            sets.unite(target, returned);
        }
    }

    // Pinned parameters and returns are the remaining producer-authored
    // visibility seeds.
    for (0..solver.store.procSpecCount()) |proc_index| {
        if (!solver.pinned.isSet(proc_index)) continue;
        const proc = solver.store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        const params = solver.store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |param_index| {
            if (domain.indexOf(GuardedList.at(params, param_index))) |index| seeds.set(index);
        }
        for (solver.proc_returns.of(proc_index)) |return_local| {
            if (domain.indexOfRaw(return_local)) |index| seeds.set(index);
        }
    }

    var visible_roots = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, arc_count);
    defer visible_roots.deinit(allocator);
    var seed_iter = seeds.iterator(.{});
    while (seed_iter.next()) |index| visible_roots.set(sets.find(@intCast(index)));

    var visible = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, solver.store.localCount());
    errdefer visible.deinit(allocator);
    for (domain.arc_to_local, 0..) |local, arc_index| {
        if (visible_roots.isSet(sets.find(@intCast(arc_index)))) visible.set(local);
    }
    return visible;
}

/// The argument positions whose allocations a low-level operation's result
/// may share, which host visibility flows through. When the operation's
/// ownership effect names none and consumes nothing, the operation's own
/// declaration says which ones the result may hold; a retained result holds
/// something the effect does not name, so it may share any of them.
fn resultSharedArgs(op: LIR.LowLevel, effect: LIR.LowLevel.RcEffect) u64 {
    const named = effect.result_aliases_consumed_args |
        effect.result_borrows_args |
        effect.retain_args |
        effect.result_shares_args;
    if (named != 0 or effect.consume_args != 0) return named;
    return if (effect.retain_result) std.math.maxInt(u64) else op.resultMayHoldArgMask();
}

/// Marks every local that may hold a host-visible allocation: a may-bit
/// propagated to a fixpoint over same-value, containment, call, and
/// low-level sharing edges, seeded from pinned procs' parameters and
/// returns and from call shapes the solver cannot see into. RC statements
/// on unmarked locals may update counts without atomics, because no other
/// thread can ever hold their allocations.
pub fn computeVisibility(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    pinned: *const std.bit_set.DynamicBitSetUnmanaged,
) SolveError!std.bit_set.DynamicBitSetUnmanaged {
    const carries = try computeLocalCarriesRefcounted(allocator, store, layouts);
    defer allocator.free(carries);
    return computeVisibilityFromLift(allocator, store, carries, pinned, null, null);
}

fn computeVisibilityFromLift(
    allocator: Allocator,
    store: *const LirStore,
    carries: []const bool,
    pinned: *const std.bit_set.DynamicBitSetUnmanaged,
    proc_stmts: ?*const ProcRows(LIR.CFStmtId),
    lifted_returns: ?*const ProcRows(u32),
) SolveError!std.bit_set.DynamicBitSetUnmanaged {
    const local_count = store.localCount();
    const proc_count = store.procSpecCount();

    var reachable = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, store.cfStmtCount());
    defer reachable.deinit(allocator);
    if (proc_stmts) |by_proc| {
        for (by_proc.items.items) |stmt| reachable.set(@backingInt(stmt));
    }

    var visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer visited.deinit();
    var stack = std.ArrayList(LIR.CFStmtId).empty;
    defer stack.deinit(allocator);

    var visible = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    errdefer visible.deinit(allocator);

    // Visibility flow is equality over an undirected sharing relation. Keep
    // that relation directly as disjoint sets instead of first doubling every
    // edge, compacting the doubled edges into CSR, and then rediscovering the
    // same connected components with a propagation worklist.
    var sets = try collections.DisjointSets.init(allocator, local_count);
    defer sets.deinit(allocator);

    // Per-proc return values, for linking call results to callee returns.
    var walked_returns: ProcRows(u32) = .{};
    defer walked_returns.deinit(allocator);
    const ret_values: *const ProcRows(u32) = if (lifted_returns) |returns_by_proc| returns_by_proc else walked: {
        for (0..proc_count) |proc_index| {
            try walked_returns.open(allocator);
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            const body = proc.arcBody() orelse continue;
            visited.clearRetainingCapacity();
            stack.clearRetainingCapacity();
            try stack.append(allocator, body);
            while (stack.pop()) |current| {
                if (visited.contains(current)) continue;
                try visited.put(current, {});
                reachable.set(@backingInt(current));
                switch (store.getCFStmtImmediate(current).*) {
                    .ret => |ret_stmt| try walked_returns.append(allocator, @backingInt(ret_stmt.value)),
                    .init_uninitialized,
                    .assign_ref,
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
                    .set_local,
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
                    .crash,
                    .dyn,
                    => {},
                }
                try body_clone.appendSuccessorsInOrder(store, &stack, current, allocator, .{ .switch_edges = .arms_first });
            }
        }
        try walked_returns.close(allocator);
        break :walked &walked_returns;
    };

    const seedLocal = struct {
        fn go(
            set: *std.bit_set.DynamicBitSetUnmanaged,
            rc: []const bool,
            index: u32,
        ) void {
            if (index >= rc.len or !rc[index]) return;
            set.set(index);
        }
    }.go;

    // Seeds: every pinned proc's parameters and returned values reach the
    // host or a caller the solver cannot see.
    for (0..store.procSpecCount()) |proc_index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        if (!pinned.isSet(proc_index)) continue;
        const params = store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |param_index| {
            const param = GuardedList.at(params, param_index);
            seedLocal(&visible, carries, @backingInt(param));
        }
        for (ret_values.of(proc_index)) |value| {
            seedLocal(&visible, carries, value);
        }
    }

    // Same-allocation relations. Unreachable statements only add relations
    // that widen the visible set, which is sound.
    const addEdge = struct {
        fn go(all: *collections.DisjointSets, rc: []const bool, a: u32, b: u32) void {
            if (a >= rc.len or !rc[a]) return;
            if (b >= rc.len or !rc[b]) return;
            all.unite(a, b);
        }
    }.go;

    for (0..store.cfStmtCount()) |stmt_index| {
        if (!reachable.isSet(stmt_index)) continue;
        const stmt = store.getCFStmtImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(stmt_index)))));
        switch (stmt.*) {
            .assign_ref => |assign| {
                const target = @backingInt(assign.target);
                switch (assign.op.kind) {
                    .local => addEdge(&sets, carries, target, @backingInt(assign.op.source)),
                    inline .list_reinterpret, .nominal => addEdge(&sets, carries, target, @backingInt(assign.op.source)),
                    .field => addEdge(&sets, carries, target, @backingInt(assign.op.source)),
                    .tag_payload => addEdge(&sets, carries, target, @backingInt(assign.op.source)),
                    .tag_payload_struct => addEdge(&sets, carries, target, @backingInt(assign.op.source)),
                    .discriminant => {},
                }
            },
            .assign_literal => {},
            .assign_struct => |assign| {
                const fields = store.getLocalSpan(assign.fields);
                for (0..GuardedList.borrowLen(fields)) |index| {
                    const field = GuardedList.at(fields, index);
                    addEdge(&sets, carries, @backingInt(assign.target), @backingInt(field));
                }
            },
            .assign_list => |assign| {
                const elems = store.getLocalSpan(assign.elems);
                for (0..GuardedList.borrowLen(elems)) |index| {
                    const elem = GuardedList.at(elems, index);
                    addEdge(&sets, carries, @backingInt(assign.target), @backingInt(elem));
                }
            },
            .assign_tag => |assign| {
                if (assign.payload) |payload| {
                    addEdge(&sets, carries, @backingInt(assign.target), @backingInt(payload));
                }
            },
            .store_struct => |assign| {
                const fields = store.getLocalSpan(assign.fields);
                for (0..GuardedList.borrowLen(fields)) |index| {
                    addEdge(&sets, carries, @backingInt(assign.dest), @backingInt(GuardedList.at(fields, index)));
                }
            },
            .store_tag => |assign| {
                if (assign.payload) |payload| addEdge(&sets, carries, @backingInt(assign.dest), @backingInt(payload));
            },
            .assign_packed_erased_fn => |assign_stmt| {
                const assign = store.stmtRow(assign_stmt.data);
                if (assign.capture.get()) |capture| {
                    addEdge(&sets, carries, @backingInt(assign_stmt.target), @backingInt(capture));
                }
            },
            .str_match => |str_match_stmt| {
                const str_match = store.stmtRow(str_match_stmt.data);
                const steps = store.getStrMatchSteps(str_match.steps);
                for (0..GuardedList.borrowLen(steps)) |step_index| {
                    const step = GuardedList.at(steps, step_index);
                    switch (step.capture) {
                        .discard => {},
                        .view => |local| addEdge(&sets, carries, @backingInt(local), @backingInt(str_match_stmt.source)),
                    }
                }
            },
            .str_match_set => |str_match_set| {
                const arms = store.getStrMatchArms(str_match_set.arms);
                for (0..GuardedList.borrowLen(arms)) |arm_index| {
                    const arm = GuardedList.at(arms, arm_index);
                    const steps = store.getStrMatchSteps(arm.steps);
                    for (0..GuardedList.borrowLen(steps)) |step_index| {
                        const step = GuardedList.at(steps, step_index);
                        switch (step.capture) {
                            .discard => {},
                            .view => |local| addEdge(&sets, carries, @backingInt(local), @backingInt(str_match_set.source)),
                        }
                    }
                }
            },
            .set_local => |assign| {
                addEdge(&sets, carries, @backingInt(assign.target), @backingInt(assign.value));
            },
            .assign_call => |assign| {
                const callee = store.getProcSpecImmediate(assign.proc);
                const args = store.getLocalSpan(assign.args);
                if (callee.body == .none) {
                    // No body to flow through: everything at the boundary is
                    // host-visible.
                    for (0..GuardedList.borrowLen(args)) |arg_index| {
                        const arg = GuardedList.at(args, arg_index);
                        seedLocal(&visible, carries, @backingInt(arg));
                    }
                    seedLocal(&visible, carries, @backingInt(assign.target));
                } else {
                    const params = store.getLocalSpan(callee.args);
                    for (0..GuardedList.borrowLen(args)) |position| {
                        const arg = GuardedList.at(args, position);
                        if (position >= params.len) break;
                        addEdge(&sets, carries, @backingInt(arg), @backingInt(GuardedList.at(params, position)));
                    }
                    for (ret_values.of(@backingInt(assign.proc))) |value| {
                        addEdge(&sets, carries, @backingInt(assign.target), value);
                    }
                }
            },
            .assign_call_erased => |assign_stmt| {
                const assign = store.stmtRow(assign_stmt.data);
                // The callee is unknown; the boundary is treated like a
                // pinned signature.
                seedLocal(&visible, carries, @backingInt(assign.closure));
                if (assign.reuse_source.get()) |reuse_source| seedLocal(&visible, carries, @backingInt(reuse_source));
                const args = store.getLocalSpan(assign.args);
                for (0..GuardedList.borrowLen(args)) |arg_index| {
                    const arg = GuardedList.at(args, arg_index);
                    seedLocal(&visible, carries, @backingInt(arg));
                }
                seedLocal(&visible, carries, @backingInt(assign_stmt.target));
            },
            .assign_low_level => |assign| {
                const target = @backingInt(assign.target);
                if (assign.op == .erased_capture_load) {
                    // The loaded capture shares the callable's allocation
                    // through the executing frame, which value flow cannot
                    // see; erased-callable procs are pinned, so the capture
                    // is host-visible by construction.
                    seedLocal(&visible, carries, target);
                    continue;
                }
                const effect = assign.op.arcInferenceRcEffect(store.stmtRow(assign.rc_effect));
                const args = store.getLocalSpan(assign.args);
                for (0..@min(GuardedList.borrowLen(args), 64)) |address| {
                    if ((effect.args_stored_into & (@as(u64, 1) << @as(u6, @intCast(address)))) == 0) continue;
                    for (0..@min(GuardedList.borrowLen(args), 64)) |stored| {
                        if ((effect.consume_args & (@as(u64, 1) << @as(u6, @intCast(stored)))) == 0) continue;
                        addEdge(&sets, carries, @backingInt(GuardedList.at(args, address)), @backingInt(GuardedList.at(args, stored)));
                    }
                }
                const shared = resultSharedArgs(assign.op, effect);
                for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                    if ((shared & (@as(u64, 1) << @as(u6, @intCast(position)))) == 0) continue;
                    addEdge(&sets, carries, target, @backingInt(GuardedList.at(args, position)));
                }
            },
            .dyn => |dyn_stmt| {
                const op = store.stmtRow(dyn_stmt.data);
                const Link = struct {
                    sets: *collections.DisjointSets,
                    rc: []const bool,
                    target: u32,

                    fn visit(self: *const @This(), value: LIR.LocalId) error{}!void {
                        addEdge(self.sets, self.rc, self.target, @backingInt(value));
                    }
                };
                switch (DynOps.ownership(op)) {
                    .none => {},
                    .borrow_component => |base| addEdge(&sets, carries, @backingInt(dyn_stmt.target.?), @backingInt(base)),
                    .alias => |source| addEdge(&sets, carries, @backingInt(dyn_stmt.target.?), @backingInt(source)),
                    .construct, .borrow_operands => {
                        const link: Link = .{ .sets = &sets, .rc = carries, .target = @backingInt(dyn_stmt.target.?) };
                        DynOps.Operands.of(op).each(store, &link, Link.visit) catch |err| switch (err) {};
                    },
                    .call_erased => {
                        // The callee is unknown; the boundary is treated
                        // like a pinned signature.
                        const call = op.call_erased;
                        seedLocal(&visible, carries, @backingInt(call.closure));
                        if (call.args) |args| seedLocal(&visible, carries, @backingInt(args));
                        seedLocal(&visible, carries, @backingInt(dyn_stmt.target.?));
                    },
                }
            },
            .init_uninitialized,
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
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }

    // A component is visible exactly when it contains a visibility seed.
    var visible_roots = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer visible_roots.deinit(allocator);
    var seed_iter = visible.iterator(.{});
    while (seed_iter.next()) |index| visible_roots.set(sets.find(@intCast(index)));
    visible.unsetAll();
    for (carries, 0..) |carried, index| {
        if (carried and visible_roots.isSet(sets.find(@intCast(index)))) visible.set(index);
    }

    return visible;
}

/// Result of the born-unique analysis, one bit triple per local.
pub const Uniqueness = struct {
    /// Bit set => every definition of the local binds a value whose
    /// outermost allocation originated at a unique birth: a fresh aggregate
    /// or non-static literal assignment, a low-level op whose `RcEffect` marks its
    /// result unique, a direct call whose callee's signature returns
    /// unique, or a pure same-value alias of a born-unique source. This is
    /// the origin property alone, independent of the holder accounting in
    /// `destroyed`, which keeps it stable across emission's statement
    /// cloning so the certifier can re-derive it from the final store.
    born_unique: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => born unique and no statement can add another holder, so
    /// the count is still 1 at the local's single consuming use.
    unique: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => some occurrence can add another holder (or consume the
    /// value a second time). Emission consults this for parameters a
    /// variant's demand vector seeds born-unique: the seed survives the
    /// body only when this bit is clear.
    destroyed: std.bit_set.DynamicBitSetUnmanaged,
    /// Per local, the refcounted fields of an aggregate value whose stored
    /// allocation has count 1 and no other holder: stored from a unique
    /// local as its single consuming use, and reachable through payload
    /// views and pure aliases. Bit i names original struct field i, or a
    /// tag union's single payload at bit 0.
    field_masks: []u64,
    /// Per born local, the tracked parameter positions of its proc that must
    /// be seeded born-unique for the birth to hold: a parameter's own
    /// position, carried along every unit transfer from it; zero for a
    /// birth that holds in every emission.
    conds: []arc_sig.ParamMask,
    /// The same conditions for the per-field origins in `field_masks`.
    field_conds: FieldConds,
    /// Bit set => some statement consumes the local's value (moves its
    /// unit, or would retain to do so).
    consumed: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => the local is used after a statement binds a result that
    /// holds the local's allocation without being a pure alias of it: a
    /// slice that consumed a unit of it, a result its operation gave
    /// handles into it, a borrowed view of it holding a unit of its own, or
    /// what a callee that does not only read it kept of it. Each such local
    /// is also in `destroyed`. Uses are ordered the same way
    /// in the emitted procedure, and it names each retain, so the certifier
    /// re-derives this bit from it.
    held_by_result: std.bit_set.DynamicBitSetUnmanaged,
    /// Bit set => some result holds, in one of those ways, the local's
    /// allocation or one reached from it (through a field read, or through
    /// a view, alias or join parameter it feeds), whether or not the local
    /// is used again. A borrowed parameter with this bit hands its caller's
    /// argument a second holder.
    shared_with_result: std.bit_set.DynamicBitSetUnmanaged,
    /// Per local whose every definition is a pure same-value alias or a
    /// read-only view of one source, the local it aliases. A runtime uniqueness
    /// check that only reads such a local reads the count of that source's
    /// value.
    read_source: []OptionalU32,
    pub fn deinit(self: *Uniqueness, allocator: Allocator) void {
        allocator.free(self.read_source);
        self.born_unique.deinit(allocator);
        self.unique.deinit(allocator);
        self.destroyed.deinit(allocator);
        allocator.free(self.field_masks);
        allocator.free(self.conds);
        self.field_conds.deinit(allocator);
        self.consumed.deinit(allocator);
        self.held_by_result.deinit(allocator);
        self.shared_with_result.deinit(allocator);
    }

    /// Resolves the condition mask under which a runtime uniqueness check
    /// reading `start` is born unique and undestroyed, following `read_source`
    /// through any read-only view chain (matching `Solution.isUniqueThroughViewsUnder`).
    fn checkCondition(self: *const Uniqueness, start: u32) ?arc_sig.ParamMask {
        var cursor = start;
        var steps: usize = 0;
        while (true) {
            if (self.destroyed.isSet(cursor)) return null;
            if (self.born_unique.isSet(cursor)) return self.conds[cursor];
            cursor = self.read_source[cursor].get() orelse return null;
            steps += 1;
            if (steps > self.read_source.len) solveInvariant("ARC uniqueness read-source chain contained a cycle");
        }
    }

    /// A copy owning no storage of this verdict.
    fn clone(self: *const Uniqueness, allocator: Allocator) Allocator.Error!Uniqueness {
        return .{
            .born_unique = try self.born_unique.clone(allocator),
            .unique = try self.unique.clone(allocator),
            .destroyed = try self.destroyed.clone(allocator),
            .field_masks = try allocator.dupe(u64, self.field_masks),
            .conds = try allocator.dupe(arc_sig.ParamMask, self.conds),
            .field_conds = .{
                .base = try allocator.dupe(OptionalU32, self.field_conds.base),
                .conds = try allocator.dupe(arc_sig.ParamMask, self.field_conds.conds),
            },
            .consumed = try self.consumed.clone(allocator),
            .held_by_result = try self.held_by_result.clone(allocator),
            .shared_with_result = try self.shared_with_result.clone(allocator),
            .read_source = try allocator.dupe(OptionalU32, self.read_source),
        };
    }
};

/// Conditions on per-field unique origins: a container with any field input
/// owns sixty-four parameter masks, one per field, at `base[container]`,
/// with no alternative representation for static data.
pub const FieldConds = struct {
    /// First slot of each container's masks, absent for a local that is not
    /// a container.
    base: []OptionalU32,
    conds: []arc_sig.ParamMask,

    pub fn get(self: FieldConds, container: u32, field: u32) arc_sig.ParamMask {
        const base = self.base[container].get() orelse return 0;
        return self.conds[base + field];
    }

    pub fn deinit(self: *FieldConds, allocator: Allocator) void {
        allocator.free(self.base);
        allocator.free(self.conds);
    }
};

/// Where the independent analysis learns which field reads move a stored
/// unit. A take is the one field read that consumes a dying container's
/// unit for that field, so only a take can carry a field's uniqueness to
/// its result.
pub const TakeSource = union(enum) {
    /// No read takes: field reads never inherit.
    none,
    /// The `take_kind` emission stamped on each `assign_ref`.
    stamped,
    /// The committed takes and complete-projection decisions, before
    /// emission.
    set: PlannedTakes,
};

/// What emission will do at the reads dismantle committed, decided before
/// emission runs.
pub const PlannedTakes = struct {
    /// Statements of committed unconditional takes.
    takes: *const std.bit_set.DynamicBitSetUnmanaged,
    /// Statements of complete projection reads whose root's ownership place
    /// is used again after the read. Emission retains the projected value
    /// right after such a read, exactly as the `incref` a stamped body
    /// carries there, so the value has a second owner.
    retaining_projections: *const std.bit_set.DynamicBitSetUnmanaged,
};

/// The solved binding facts the analysis reads views and ownership places
/// from.
pub const BorrowFacts = struct {
    /// Bit set => the local's binding is borrowed.
    borrowed: *const std.bit_set.DynamicBitSetUnmanaged,
    /// Each local's liveness-group leader (`Solution.leader`). A group is the
    /// ownership place of its leader: the leader and every borrowed local
    /// anchored on it, all of which need the leader's unit alive.
    leaders: []const u32,
};

const FieldStoreEdge = struct { source: u32, container: u32, field: u32, stmt: u32 };
/// One result bound at `stmt` that borrows `source` and is a view of
/// `source`'s own allocation: a count added to `target` is a count added to
/// `source`. `retained` when the emitted statement itself retains `source`
/// for the result.
const ViewResult = struct { target: u32, source: u32, stmt: u32, retained: bool };

/// One use of `source` at `stmt` after which another value may hold
/// `source`'s allocation without being a pure alias of it: a result that took
/// the unit `source` gave up, a result whose operation added counts of its
/// own, or whatever a callee that does not only read a borrowed argument
/// kept of it.
const SharedResult = struct { source: u32, stmt: u32 };
/// `target`, bound at `stmt`, stores the fields `source` stores: an aggregate
/// alias, a payload view, a union wrapping a struct payload, or a join
/// parameter receiving the value.
const MaskAliasEdge = struct { source: u32, target: u32, stmt: u32 };
const FieldReadEdge = struct {
    container: u32,
    target: u32,
    field: u32,
    stmt: u32,
    take: bool,
    /// A take whose value the next statement drops, which is how emission
    /// releases a dying field. It hands its value to no one, so no copy of
    /// the field or the container that reaches it can be observed through it.
    released: bool,

    /// Whether the read hands the container's stored unit on.
    fn moves(self: FieldReadEdge) bool {
        return self.take and !self.released;
    }
};
/// One definition's statement about a container's fields: the fields in
/// `mask` are born under no condition, the fields in `vetoed` are unborn,
/// and the rest are left to the container's other inputs.
const SeedMask = struct { local: u32, mask: u64, vetoed: u64 = 0 };
/// One call site's use of a callee's conditional-return row: the part of
/// the result the row names is born exactly when every argument in
/// `call_args[args_start..][0..args_len]` is, under their joined conditions.
const CallEdge = struct { target: u32, field: u8, args_start: u32, args_len: u32, stmt: u32 };

/// Field-level unique origins fed to the settle worklist alongside the
/// alias and join edges.
const FieldEdges = struct {
    stores: []const FieldStoreEdge = &.{},
    aliases: []const MaskAliasEdge = &.{},
    reads: []const FieldReadEdge = &.{},
    seeds: []const SeedMask = &.{},
    calls: []const CallEdge = &.{},
    call_args: []const u32 = &.{},
};

/// Rows of edge indices grouped by one key local.
const EdgeRows = struct {
    offsets: []u32,
    items: []u32,

    fn build(allocator: Allocator, local_count: usize, keys: []const u32) Allocator.Error!EdgeRows {
        const offsets = try allocator.alloc(u32, local_count + 1);
        errdefer allocator.free(offsets);
        @memset(offsets, 0);
        for (keys) |key| offsets[key + 1] += 1;
        for (0..local_count) |index| offsets[index + 1] += offsets[index];
        const items = try allocator.alloc(u32, keys.len);
        errdefer allocator.free(items);
        const fill = try allocator.dupe(u32, offsets[0..local_count]);
        defer allocator.free(fill);
        for (keys, 0..) |key, index| {
            items[fill[key]] = @intCast(index);
            fill[key] += 1;
        }
        return .{ .offsets = offsets, .items = items };
    }

    fn row(self: EdgeRows, key: u32) []const u32 {
        return self.items[self.offsets[key]..self.offsets[key + 1]];
    }

    fn deinit(self: *EdgeRows, allocator: Allocator) void {
        allocator.free(self.offsets);
        allocator.free(self.items);
    }
};

/// One consuming use of a local, positioned at the statement that performs
/// it. Whether it destroys the local's uniqueness is decided once every use
/// is known, by asking whether any other use can still execute after it.
const ConsumeAt = struct {
    index: u32,
    stmt: u32,
};

/// One transfer edge (alias definition or join-parameter initialization),
/// checked against one member `source` of the edge's source place. When that
/// member is used again after `stmt`, the target is foreign and `origin`,
/// the edge's source, holds a second reference.
const EdgeCheck = struct { source: LIR.LocalId, stmt: u32, target: u32, origin: u32 };

/// The ownership place of every analyzed local: its liveness group, the
/// leader together with every borrowed local anchored on it. Each member
/// reads the leader's allocation without a unit of its own, so a transfer
/// out of any member moves the place's unit only when no member is used
/// afterwards; otherwise emission retains the transferred value, which then
/// has a second owner. Without solved borrow facts every local is its own
/// place.
const OwnershipPlaces = struct {
    /// Dense index of each local's group leader, or empty when every local
    /// is its own place.
    group_of: []u32 = &.{},
    members: ?EdgeRows = null,

    fn init(allocator: Allocator, borrows: ?BorrowFacts, marks: anytype, index_to_local: []const u32) Allocator.Error!OwnershipPlaces {
        const facts = borrows orelse return .{};
        const group_of = try allocator.alloc(u32, index_to_local.len);
        errdefer allocator.free(group_of);
        var grouped = false;
        for (group_of, index_to_local, 0..) |*group, raw, index| {
            const leader = facts.leaders[raw];
            group.* = @intCast(index);
            if (leader != raw and marks.indexOf(@fromBackingInt(raw)) != null) {
                group.* = marks.indexOf(@fromBackingInt(leader)) orelse
                    solveInvariant("ARC uniqueness found a refcounted local whose liveness leader is outside its domain");
            }
            grouped = grouped or group.* != index;
        }
        if (!grouped) {
            allocator.free(group_of);
            return .{};
        }
        return .{ .group_of = group_of, .members = try EdgeRows.build(allocator, index_to_local.len, group_of) };
    }

    fn deinit(self: *OwnershipPlaces, allocator: Allocator) void {
        if (self.members) |*members| members.deinit(allocator);
        allocator.free(self.group_of);
    }

    fn membersOf(self: *const OwnershipPlaces, index: u32, single: *[1]u32) []const u32 {
        const members = self.members orelse {
            single[0] = index;
            return single;
        };
        return members.row(self.group_of[index]);
    }

    /// Resolves `out_used[i]` for whether the value some member of
    /// `indices[i]`'s place holds once `stmts[i]` has run is read afterwards,
    /// batching multi-member groups to avoid O(members * queries) scans. A
    /// member the statement itself defines (a borrowed result anchored on its
    /// operand) counts by the reads of what the statement gave it.
    fn batchUsedAfter(
        self: *const OwnershipPlaces,
        allocator: Allocator,
        order: *UseOrder,
        index_to_local: []const u32,
        indices: []const u32,
        stmts: []const u32,
        out_used: []bool,
    ) SolveError!void {
        std.debug.assert(indices.len == stmts.len and stmts.len == out_used.len);
        const members = self.members orelse {
            for (indices, stmts, out_used) |index, stmt, *used| {
                used.* = try order.valueUsedAfter(stmt, @fromBackingInt(@intCast(index_to_local[index])));
            }
            return;
        };

        const counts = try allocator.alloc(u32, index_to_local.len);
        defer allocator.free(counts);
        @memset(counts, 0);

        var multi_count: usize = 0;
        var active_groups = std.ArrayList(u32).empty;
        defer active_groups.deinit(allocator);
        for (indices, stmts, out_used) |index, stmt, *used| {
            const group = self.group_of[index];
            const row = members.row(group);
            if (row.len <= 1) {
                used.* = if (row.len == 1)
                    try order.valueUsedAfter(stmt, @fromBackingInt(@intCast(index_to_local[row[0]])))
                else
                    false;
                continue;
            }
            if (counts[group] == 0) try active_groups.append(allocator, group);
            counts[group] += 1;
            multi_count += 1;
        }
        if (multi_count == 0) return;

        const offsets = try allocator.alloc(u32, index_to_local.len + 1);
        defer allocator.free(offsets);
        offsets[0] = 0;
        for (0..index_to_local.len) |g| offsets[g + 1] = offsets[g] + counts[g];
        const fill = try allocator.dupe(u32, offsets[0..index_to_local.len]);
        defer allocator.free(fill);

        const q_stmts = try allocator.alloc(u32, multi_count);
        defer allocator.free(q_stmts);
        const q_out_idx = try allocator.alloc(u32, multi_count);
        defer allocator.free(q_out_idx);
        for (indices, stmts, 0..) |index, stmt, orig_idx| {
            const group = self.group_of[index];
            if (members.row(group).len <= 1) continue;
            const pos = fill[group];
            fill[group] += 1;
            q_stmts[pos] = stmt;
            q_out_idx[pos] = @intCast(orig_idx);
        }

        var group_locals = std.ArrayList(LIR.LocalId).empty;
        defer group_locals.deinit(allocator);
        var group_used = std.ArrayList(bool).empty;
        defer group_used.deinit(allocator);

        for (active_groups.items) |group| {
            const row = members.row(group);
            group_locals.clearRetainingCapacity();
            try group_locals.ensureTotalCapacity(allocator, row.len);
            for (row) |member| {
                group_locals.appendAssumeCapacity(@fromBackingInt(@intCast(index_to_local[member])));
            }
            const start = offsets[group];
            const end = offsets[group + 1];
            const g_stmts = q_stmts[start..end];
            const g_out_idx = q_out_idx[start..end];
            try group_used.resize(allocator, g_stmts.len);
            try order.anyValueUsedAfterBatch(allocator, group_locals.items, g_stmts, group_used.items);
            for (g_out_idx, group_used.items) |orig_idx, used| {
                out_used[orig_idx] = used;
            }
        }
    }

    /// One check per member of the source's place other than the target,
    /// for the transfer edge from `source` to `target` at `stmt`.
    fn appendEdgeChecks(
        self: *const OwnershipPlaces,
        allocator: Allocator,
        checks: *std.ArrayList(EdgeCheck),
        index_to_local: []const u32,
        source: u32,
        stmt: u32,
        target: u32,
    ) Allocator.Error!void {
        var single: [1]u32 = undefined;
        for (self.membersOf(source, &single)) |member| {
            if (member == target) continue;
            try checks.append(allocator, .{ .source = @fromBackingInt(@intCast(index_to_local[member])), .stmt = stmt, .target = target, .origin = source });
        }
    }
};

/// Decides every transfer edge's liveness with one marking per source local.
fn settleEdgeChecks(order: *UseOrder, checks: []EdgeCheck, ctx: anytype) SolveError!void {
    std.mem.sort(EdgeCheck, checks, {}, struct {
        fn lessThan(_: void, a: EdgeCheck, b: EdgeCheck) bool {
            return @backingInt(a.source) < @backingInt(b.source);
        }
    }.lessThan);
    for (checks) |check| {
        if (try order.valueUsedAfter(check.stmt, check.source)) ctx.dead(check.target, check.origin);
    }
}

/// A consuming use takes the value's single unit; a second consume that can
/// still execute after it finds the unit gone and destroys the local's
/// uniqueness. Reads after a consume are left to emission, whose facts for
/// the checked argument itself are path-sensitive.
fn destroyOrderedConsumes(
    allocator: Allocator,
    order: *UseOrder,
    consumes: []const ConsumeAt,
    index_to_local: []const u32,
    destroyed: *std.bit_set.DynamicBitSetUnmanaged,
) SolveError!void {
    // Consume statements grouped per local, sorted for membership tests.
    const sorted = try allocator.dupe(ConsumeAt, consumes);
    defer allocator.free(sorted);
    std.mem.sort(ConsumeAt, sorted, {}, struct {
        fn lessThan(_: void, a: ConsumeAt, b: ConsumeAt) bool {
            return a.index < b.index or (a.index == b.index and a.stmt < b.stmt);
        }
    }.lessThan);
    const stmts = try allocator.alloc(u32, sorted.len);
    defer allocator.free(stmts);
    for (sorted, 0..) |consume, position| stmts[position] = consume.stmt;
    var start: usize = 0;
    while (start < sorted.len) {
        var end = start;
        while (end < sorted.len and sorted[end].index == sorted[start].index) end += 1;
        const index = sorted[start].index;
        if (!destroyed.isSet(index)) {
            const among = stmts[start..end];
            // One statement consuming the local twice, or a consume that
            // can run again after another, holds a second unit. One walk
            // from every consume finds any consume that follows another.
            var twice = false;
            for (among[1..], among[0 .. among.len - 1]) |stmt, previous| twice = twice or stmt == previous;
            const local: LIR.LocalId = @fromBackingInt(@intCast(index_to_local[index]));
            if (!twice) try order.markHeldAmong(local, among);
            for (among) |stmt| {
                if (twice or order.after(stmt, local)) {
                    destroyed.set(index);
                    break;
                }
            }
        }
        start = end;
    }
}

/// The consuming-use relation is independent of return uniqueness. Its exact
/// input inventory is the invalidation key: changing a parameter mode or view
/// can change that inventory, while changing a conditional return row cannot.
const ConsumptionProof = struct {
    consumes: std.ArrayList(ConsumeAt) = .empty,
    destroyed: std.bit_set.DynamicBitSetUnmanaged = .{},
    valid: bool = false,
    rebuilds: usize = 0,

    fn deinit(self: *ConsumptionProof, allocator: Allocator) void {
        self.consumes.deinit(allocator);
        self.destroyed.deinit(allocator);
    }

    fn apply(
        self: *ConsumptionProof,
        allocator: Allocator,
        order: *UseOrder,
        consumes: []const ConsumeAt,
        index_to_local: []const u32,
        destroyed: *std.bit_set.DynamicBitSetUnmanaged,
    ) SolveError!void {
        var same = self.valid and self.consumes.items.len == consumes.len;
        if (same) for (self.consumes.items, consumes) |old, new| {
            if (old.index != new.index or old.stmt != new.stmt) {
                same = false;
                break;
            }
        };
        if (!same) {
            self.valid = false;
            if (self.destroyed.bit_length != index_to_local.len) {
                try self.destroyed.resize(allocator, index_to_local.len, false);
            }
            self.destroyed.setRangeValue(.{ .start = 0, .end = index_to_local.len }, false);
            self.consumes.clearRetainingCapacity();
            try self.consumes.appendSlice(allocator, consumes);
            // Compute just consumption's contribution; holder-adding uses
            // remain signature-dependent and are combined on every round.
            try destroyOrderedConsumes(allocator, order, consumes, index_to_local, &self.destroyed);
            self.valid = true;
            if (builtin.is_test) self.rebuilds += 1;
        }
        destroyed.setUnion(self.destroyed);
    }
};

/// Settles unique origins, their parameter conditions, per-field origins,
/// and holder-adding deadness over the alias, join, field, and call edges
/// as one greatest fixpoint.
///
/// Every derived local (an alias target, a join parameter, a committed take,
/// or a call result a conditional-return row describes) starts born under
/// the empty condition and is lowered by re-evaluation: an alias takes its
/// source's value, a join parameter the meet of its incoming edges, a take
/// the container's field, and a call part the meet of the arguments its row
/// names. A meet is unborn when any input is unborn and otherwise requires
/// every input's parameters. Values only descend, so a cycle with no
/// contradiction—a loop that hands one unit around through a callee that
/// returns its parameter—keeps the birth its entry edge brings, which is the
/// inductive fact the runtime obeys. Deadness ascends along the same edges:
/// a second holder of a source is a second holder of everything the source
/// flows into.
///
/// A value with a second holder has every stored field shared with that
/// holder, and so does every container viewing its fields. One bit per
/// value records this: it starts on the destroyed values, follows the
/// container views (`FieldEdges.aliases`) and every newly destroyed value,
/// and a field read through a value carrying it is dead whatever the
/// value's per-field masks say. Each value gains the bit at most once, so
/// sharing never re-runs per-field propagation.
fn settleUniqueOrigins(
    allocator: Allocator,
    born: *std.bit_set.DynamicBitSetUnmanaged,
    conds: []arc_sig.ParamMask,
    foreign: *const std.bit_set.DynamicBitSetUnmanaged,
    multi_def: *const std.bit_set.DynamicBitSetUnmanaged,
    multi_ok: *const std.bit_set.DynamicBitSetUnmanaged,
    destroyed: *std.bit_set.DynamicBitSetUnmanaged,
    alias_source: []const OptionalU32,
    alias_targets: []const u32,
    join_incoming: []const UniqueJoinIncoming,
    field_edges: FieldEdges,
    masks: []u64,
    dead_masks: []u64,
    field_conds: *FieldConds,
) SolveError!void {
    const local_count = alias_source.len;

    // Dependents of a local: its alias targets, the join parameters it
    // initializes, the containers it is stored into, and the call edges it
    // is an argument of. Inputs of a container: its stores, the containers
    // it views, its call field edges, and its unconditional seeds.
    const store_keys = try allocator.alloc(u32, field_edges.stores.len);
    defer allocator.free(store_keys);
    for (field_edges.stores, 0..) |edge, index| store_keys[index] = edge.source;
    var store_rows = try EdgeRows.build(allocator, local_count, store_keys);
    defer store_rows.deinit(allocator);
    for (field_edges.stores, 0..) |edge, index| store_keys[index] = edge.container;
    var store_inputs = try EdgeRows.build(allocator, local_count, store_keys);
    defer store_inputs.deinit(allocator);
    const mask_alias_keys = try allocator.alloc(u32, field_edges.aliases.len);
    defer allocator.free(mask_alias_keys);
    for (field_edges.aliases, 0..) |edge, index| mask_alias_keys[index] = edge.source;
    var mask_alias_rows = try EdgeRows.build(allocator, local_count, mask_alias_keys);
    defer mask_alias_rows.deinit(allocator);
    for (field_edges.aliases, 0..) |edge, index| mask_alias_keys[index] = edge.target;
    var mask_alias_inputs = try EdgeRows.build(allocator, local_count, mask_alias_keys);
    defer mask_alias_inputs.deinit(allocator);
    const read_keys = try allocator.alloc(u32, field_edges.reads.len);
    defer allocator.free(read_keys);
    for (field_edges.reads, 0..) |edge, index| read_keys[index] = edge.container;
    var read_rows = try EdgeRows.build(allocator, local_count, read_keys);
    defer read_rows.deinit(allocator);
    for (field_edges.reads, 0..) |edge, index| read_keys[index] = edge.target;
    var read_inputs = try EdgeRows.build(allocator, local_count, read_keys);
    defer read_inputs.deinit(allocator);
    const seed_keys = try allocator.alloc(u32, field_edges.seeds.len);
    defer allocator.free(seed_keys);
    for (field_edges.seeds, 0..) |seed, index| seed_keys[index] = seed.local;
    var seed_inputs = try EdgeRows.build(allocator, local_count, seed_keys);
    defer seed_inputs.deinit(allocator);
    const call_keys = try allocator.alloc(u32, field_edges.calls.len);
    defer allocator.free(call_keys);
    for (field_edges.calls, 0..) |edge, index| call_keys[index] = edge.target;
    var call_inputs = try EdgeRows.build(allocator, local_count, call_keys);
    defer call_inputs.deinit(allocator);
    // The arguments of the live call edges, compacted, each with its edge.
    var call_arg_total: usize = 0;
    for (field_edges.calls) |edge| call_arg_total += edge.args_len;
    const call_arg_keys = try allocator.alloc(u32, call_arg_total);
    defer allocator.free(call_arg_keys);
    const call_arg_edges = try allocator.alloc(u32, call_arg_total);
    defer allocator.free(call_arg_edges);
    var call_arg_fill: usize = 0;
    for (field_edges.calls, 0..) |edge, edge_index| {
        for (field_edges.call_args[edge.args_start..][0..edge.args_len]) |arg| {
            call_arg_keys[call_arg_fill] = arg;
            call_arg_edges[call_arg_fill] = @intCast(edge_index);
            call_arg_fill += 1;
        }
    }
    var call_arg_rows = try EdgeRows.build(allocator, local_count, call_arg_keys);
    defer call_arg_rows.deinit(allocator);

    const alias_lens = try allocator.alloc(u32, local_count);
    defer allocator.free(alias_lens);
    @memset(alias_lens, 0);
    for (alias_targets) |target| alias_lens[alias_source[target].get().?] += 1;
    const alias_offsets = try allocator.alloc(u32, local_count + 1);
    defer allocator.free(alias_offsets);
    alias_offsets[0] = 0;
    for (alias_lens, 0..) |len, index| alias_offsets[index + 1] = alias_offsets[index] + len;
    const alias_edges = try allocator.alloc(u32, alias_targets.len);
    defer allocator.free(alias_edges);
    const alias_fill = try allocator.dupe(u32, alias_offsets[0..local_count]);
    defer allocator.free(alias_fill);
    for (alias_targets) |target| {
        const source = alias_source[target].get().?;
        alias_edges[alias_fill[source]] = target;
        alias_fill[source] += 1;
    }

    const join_keys = try allocator.alloc(u32, join_incoming.len);
    defer allocator.free(join_keys);
    for (join_incoming, 0..) |incoming, index| join_keys[index] = incoming.source;
    var join_rows = try EdgeRows.build(allocator, local_count, join_keys);
    defer join_rows.deinit(allocator);
    for (join_incoming, 0..) |incoming, index| join_keys[index] = incoming.target;
    var join_inputs = try EdgeRows.build(allocator, local_count, join_keys);
    defer join_inputs.deinit(allocator);

    // Optimistic start: every derived local is born under no condition,
    // every container with an input has every field, and nothing is dead
    // beyond what the occurrence scan found.
    @memset(masks, 0);
    @memset(dead_masks, 0);
    var work = std.ArrayList(u32).empty;
    defer work.deinit(allocator);
    var queued = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer queued.deinit(allocator);
    var mask_work = std.ArrayList(u32).empty;
    defer mask_work.deinit(allocator);
    var mask_queued = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer mask_queued.deinit(allocator);
    var shared = try destroyed.clone(allocator);
    defer shared.deinit(allocator);
    var shared_work = std.ArrayList(u32).empty;
    defer shared_work.deinit(allocator);
    {
        var destroyed_iter = destroyed.iterator(.{});
        while (destroyed_iter.next()) |index| try shared_work.append(allocator, @intCast(index));
    }
    var container_count: u32 = 0;
    for (0..local_count) |index| {
        const local: u32 = @intCast(index);
        const derived = alias_source[local] != .none or join_inputs.row(local).len != 0 or
            read_inputs.row(local).len != 0 or call_inputs.row(local).len != 0;
        if (derived) {
            if (foreign.isSet(local) or (multi_def.isSet(local) and !multi_ok.isSet(local))) {
                born.unset(local);
            } else {
                born.set(local);
                conds[local] = 0;
            }
            queued.set(local);
            try work.append(allocator, local);
        }
        // A container keeps per-field origins only when every definition of
        // it is accounted for, as its own birth is: a definition that feeds
        // no field inputs (a procedure parameter that is also a tail loop's
        // join parameter, or a replaced value) brings fields of unknown origin.
        const all_defs_tracked = !multi_def.isSet(local) or multi_ok.isSet(local);
        const has_fields = all_defs_tracked and (store_inputs.row(local).len != 0 or mask_alias_inputs.row(local).len != 0 or
            seed_inputs.row(local).len != 0 or call_inputs.row(local).len != 0);
        if (has_fields) {
            masks[local] = std.math.maxInt(u64);
            field_conds.base[local] = .some(container_count * 64);
            container_count += 1;
            mask_queued.set(local);
            try mask_work.append(allocator, local);
        }
    }
    field_conds.conds = try allocator.alloc(arc_sig.ParamMask, @as(usize, container_count) * 64);
    @memset(field_conds.conds, 0);

    const Meet = struct {
        /// The condition under which every input so far is born, or null
        /// once one input is unborn.
        value: ?arc_sig.ParamMask = 0,
        any: bool = false,

        fn fromLocal(self: *@This(), b: *const std.bit_set.DynamicBitSetUnmanaged, c: []const arc_sig.ParamMask, index: u32) void {
            self.any = true;
            if (self.value) |value| self.value = if (b.isSet(index)) value | c[index] else null;
        }

        fn fromSlot(self: *@This(), m: []const u64, fc: *const FieldConds, container: u32, field: u32) void {
            self.any = true;
            const bit = @as(u64, 1) << @as(u6, @intCast(field));
            if (self.value) |value| self.value = if ((m[container] & bit) != 0) value | fc.get(container, field) else null;
        }

        fn isBorn(self: @This()) bool {
            return self.any and self.value != null;
        }
    };

    while (work.items.len != 0 or mask_work.items.len != 0 or shared_work.items.len != 0) {
        while (shared_work.pop()) |value| {
            for (mask_alias_rows.row(value)) |edge_index| {
                const target = field_edges.aliases[edge_index].target;
                if (shared.isSet(target)) continue;
                shared.set(target);
                try shared_work.append(allocator, target);
            }
            for (read_rows.row(value)) |edge_index| {
                const target = field_edges.reads[edge_index].target;
                if (!queued.isSet(target)) {
                    queued.set(target);
                    try work.append(allocator, target);
                }
            }
        }
        while (mask_work.pop()) |container| {
            mask_queued.unset(container);
            // Containers without tracked field origins keep an empty mask.
            const base = field_conds.base[container].get() orelse continue;
            var dead: u64 = dead_masks[container];
            var changed = false;
            // Per field: whether any input feeds it, whether some input is
            // unborn, and (for the fields in `joined`) the union of its born
            // inputs' conditions. A field is born when it has an input and
            // none is unborn; an untouched born field has the empty condition.
            var fed: u64 = 0;
            var unborn: u64 = 0;
            var joined: u64 = 0;
            var field_values: [64]arc_sig.ParamMask = undefined;
            for (store_inputs.row(container)) |edge_index| {
                const edge = field_edges.stores[edge_index];
                const bit = @as(u64, 1) << @as(u6, @intCast(edge.field));
                fed |= bit;
                if (born.isSet(edge.source)) {
                    if ((joined & bit) == 0) {
                        joined |= bit;
                        field_values[edge.field] = 0;
                    }
                    field_values[edge.field] |= conds[edge.source];
                } else unborn |= bit;
                if (destroyed.isSet(edge.source)) dead |= bit;
            }
            for (mask_alias_inputs.row(container)) |edge_index| {
                const source = field_edges.aliases[edge_index].source;
                // A viewed container feeds every field, born only where its
                // own mask is.
                fed = std.math.maxInt(u64);
                unborn |= ~masks[source];
                var bits = masks[source] & ~unborn;
                while (bits != 0) : (bits &= bits - 1) {
                    const field: u32 = @ctz(bits);
                    const bit = @as(u64, 1) << @as(u6, @intCast(field));
                    if ((joined & bit) == 0) {
                        joined |= bit;
                        field_values[field] = 0;
                    }
                    field_values[field] |= field_conds.get(source, field);
                }
                dead |= dead_masks[source];
            }
            for (seed_inputs.row(container)) |seed_index| {
                const seed = field_edges.seeds[seed_index];
                fed |= seed.mask | seed.vetoed;
                unborn |= seed.vetoed & ~seed.mask;
            }
            for (call_inputs.row(container)) |edge_index| {
                const edge = field_edges.calls[edge_index];
                if (edge.field == arc_sig.RetCondition.whole_value) continue;
                const bit = @as(u64, 1) << @as(u6, @intCast(edge.field));
                for (field_edges.call_args[edge.args_start..][0..edge.args_len]) |arg| {
                    fed |= bit;
                    if (born.isSet(arg)) {
                        if ((joined & bit) == 0) {
                            joined |= bit;
                            field_values[edge.field] = 0;
                        }
                        field_values[edge.field] |= conds[arg];
                    } else unborn |= bit;
                    if (destroyed.isSet(arg)) dead |= bit;
                }
            }
            if (dead != dead_masks[container]) changed = true;
            const mask = fed & ~unborn;
            var born_fields = mask;
            while (born_fields != 0) : (born_fields &= born_fields - 1) {
                const field: u32 = @ctz(born_fields);
                const value: arc_sig.ParamMask = if ((joined & (@as(u64, 1) << @as(u6, @intCast(field)))) != 0) field_values[field] else 0;
                const slot = base + field;
                if (field_conds.conds[slot] != value) {
                    field_conds.conds[slot] = value;
                    changed = true;
                }
            }
            if (mask != masks[container]) changed = true;
            if (!changed) continue;
            masks[container] = mask;
            dead_masks[container] = dead;
            for (mask_alias_rows.row(container)) |edge_index| {
                const target = field_edges.aliases[edge_index].target;
                if (!mask_queued.isSet(target)) {
                    mask_queued.set(target);
                    try mask_work.append(allocator, target);
                }
            }
            for (read_rows.row(container)) |edge_index| {
                const target = field_edges.reads[edge_index].target;
                if (!queued.isSet(target)) {
                    queued.set(target);
                    try work.append(allocator, target);
                }
            }
        }
        const local = work.pop() orelse continue;
        queued.unset(local);

        var meet = Meet{};
        var dead = destroyed.isSet(local);
        var changed = false;
        if (alias_source[local].get()) |source| {
            meet.fromLocal(born, conds, source);
            dead = dead or destroyed.isSet(source);
        } else if (join_inputs.row(local).len != 0 or read_inputs.row(local).len != 0) {
            for (join_inputs.row(local)) |edge_index| {
                const source = join_incoming[edge_index].source;
                meet.fromLocal(born, conds, source);
                dead = dead or destroyed.isSet(source);
            }
            // A join result cell's field takes are incoming edges alongside
            // its join edges.
            for (read_inputs.row(local)) |edge_index| {
                const read = field_edges.reads[edge_index];
                meet.fromSlot(masks, field_conds, read.container, read.field);
                dead = dead or shared.isSet(read.container) or
                    (dead_masks[read.container] & (@as(u64, 1) << @as(u6, @intCast(read.field)))) != 0;
            }
        } else {
            for (call_inputs.row(local)) |edge_index| {
                const edge = field_edges.calls[edge_index];
                if (edge.field != arc_sig.RetCondition.whole_value) continue;
                for (field_edges.call_args[edge.args_start..][0..edge.args_len]) |arg| {
                    meet.fromLocal(born, conds, arg);
                    dead = dead or destroyed.isSet(arg);
                }
            }
        }
        const stays_born = meet.isBorn() and !foreign.isSet(local) and (!multi_def.isSet(local) or multi_ok.isSet(local));
        if (born.isSet(local) != stays_born) {
            born.setValue(local, stays_born);
            changed = true;
        }
        if (stays_born and conds[local] != meet.value.?) {
            conds[local] = meet.value.?;
            changed = true;
        }
        if (dead and !destroyed.isSet(local)) {
            destroyed.set(local);
            changed = true;
            if (!shared.isSet(local)) {
                shared.set(local);
                try shared_work.append(allocator, local);
            }
        }
        if (!changed) continue;
        for (alias_edges[alias_offsets[local]..alias_offsets[local + 1]]) |target| {
            if (!queued.isSet(target)) {
                queued.set(target);
                try work.append(allocator, target);
            }
        }
        for (join_rows.row(local)) |edge_index| {
            const target = join_incoming[edge_index].target;
            if (!queued.isSet(target)) {
                queued.set(target);
                try work.append(allocator, target);
            }
        }
        for (store_rows.row(local)) |edge_index| {
            const container = field_edges.stores[edge_index].container;
            if (!mask_queued.isSet(container)) {
                mask_queued.set(container);
                try mask_work.append(allocator, container);
            }
        }
        for (call_arg_rows.row(local)) |slot| {
            const edge = field_edges.calls[call_arg_edges[slot]];
            if (edge.field == arc_sig.RetCondition.whole_value) {
                if (!queued.isSet(edge.target)) {
                    queued.set(edge.target);
                    try work.append(allocator, edge.target);
                }
            } else if (!mask_queued.isSet(edge.target)) {
                mask_queued.set(edge.target);
                try mask_work.append(allocator, edge.target);
            }
        }
    }
    var shared_iter = shared.iterator(.{});
    while (shared_iter.next()) |index| masks[index] = 0;
}

/// A local's position in its procedure's dense domain.
const DenseLocalId = enum(u32) { _ };
/// Dense-domain position of each store local, for one procedure's locals.
pub const DenseLocalColumn = collections.OptionalIndexColumn(DenseLocalId);

const ProcUniquenessDomain = struct {
    local_to_dense: DenseLocalColumn.View,
    count: usize,
    locals: ?[]const u32 = null,
    procs: ?[]const u32 = null,
    owners: ?[]const OptionalU32 = null,
    component: u32 = 0,

    fn indexOf(self: ProcUniquenessDomain, local: LIR.LocalId) ?u32 {
        const raw = @backingInt(local);
        if (raw >= self.local_to_dense.len()) return null;
        const dense = self.local_to_dense.get(raw) orelse return null;
        if (self.owners) |owners| std.debug.assert(owners[raw] == OptionalU32.some(self.component));
        return @backingInt(dense);
    }
};

/// Re-derives uniqueness from exactly one emitted procedure's explicit
/// statement and reference-counted-local inventories. ARC variants deliberately
/// share source LocalIds, so sibling definitions cannot affect this proof. The
/// dense proc domain and the caller's reusable `order_scratch` keep each proc's
/// work proportional to its own body, with no store-wide allocation or clearing.
pub fn computeProcUniqueness(
    allocator: Allocator,
    store: *const LirStore,
    rc_local: []const bool,
    sigs: arc_sig.SigTable,
    proc: LIR.LirProcSpecId,
    stmts: []const LIR.CFStmtId,
    local_to_dense: DenseLocalColumn.View,
    /// The local each dense index names, in dense order.
    dense_locals: []const LIR.LocalId,
    layouts: *const layout_mod.Store,
    order_scratch: *UseOrderScratch,
) SolveError!Uniqueness {
    return computeUniquenessDetailed(allocator, store, rc_local, sigs, proc, stmts, .{ .local_to_dense = local_to_dense, .count = dense_locals.len, .locals = @ptrCast(dense_locals) }, true, layouts, .stamped, null, null, order_scratch);
}

/// Store-indexed tables that `computeProcUniqueness` reuses across procedures.
pub const UseOrderScratch = UseOrder.Scratch;

/// Control flow and ordered-use topology depend on the body, not on the
/// signatures being settled. Keep them outside the signature fixed point.
/// Body changes require a new workspace; signature and take changes require
/// a fresh lattice analysis, not a fresh topology.
const UniquenessWorkspace = struct {
    allocator: Allocator,
    stmts: []const LIR.CFStmtId,
    order: UseOrder,
    use_answers: UseAnswers,
    consumption: ConsumptionProof = .{},
    scratch: collections.SingleThreadArena,
    iterations: usize = 0,

    fn init(allocator: Allocator, store: *const LirStore, lists: []const []const LIR.CFStmtId) SolveError!UniquenessWorkspace {
        var reachable = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, store.cfStmtCount());
        defer reachable.deinit(allocator);
        for (lists) |list| for (list) |stmt| reachable.set(@backingInt(stmt));
        const stmts = try allocator.alloc(LIR.CFStmtId, reachable.count());
        errdefer allocator.free(stmts);
        var iter = reachable.iterator(.{});
        var index: usize = 0;
        while (iter.next()) |raw| : (index += 1) stmts[index] = @fromBackingInt(@intCast(@as(u32, @intCast(raw))));
        return .{
            .allocator = allocator,
            .stmts = stmts,
            .order = try UseOrder.init(allocator, store, lists),
            .use_answers = UseAnswers.init(allocator),
            .scratch = collections.SingleThreadArena.init(allocator),
        };
    }

    fn deinit(self: *UniquenessWorkspace) void {
        self.scratch.deinit();
        self.use_answers.deinit();
        self.consumption.deinit(self.allocator);
        self.order.deinit();
        self.allocator.free(self.stmts);
    }

    fn analyze(
        self: *UniquenessWorkspace,
        store: *const LirStore,
        rc_local: []const bool,
        sigs: arc_sig.SigTable,
        consume_dead_boxes: bool,
        layouts: *const layout_mod.Store,
        takes: TakeSource,
        borrows: BorrowFacts,
    ) SolveError!Uniqueness {
        // No result from the previous round survives into this call.
        _ = self.scratch.reset(.retain_capacity);
        if (builtin.is_test) {
            self.iterations += 1;
            uniqueness_analysis_rounds += 1;
        }
        self.order.use_answers = &self.use_answers;
        return computeUniquenessDetailed(self.scratch.allocator(), store, rc_local, sigs, null, self.stmts, null, consume_dead_boxes, layouts, takes, borrows, self, null);
    }
};

/// Ownership components, unlike call SCCs, contain every procedure which can
/// affect the same base-analysis local or statement. Calls only invalidate.
/// Store-shaped inputs of a uniqueness settlement: every procedure's
/// statement list, the partition of procedures into components that share a
/// local or a statement, dense per-component numbering of locals and
/// statements, and the whole-store use-order topology. None of it depends on
/// the takes or the signatures a settlement starts from, so one solution
/// builds it once and every settlement on that solution reuses it.
const UniquenessStructure = struct {
    memory: collections.SingleThreadArena,
    store: *const LirStore,
    rc_local: []const bool,
    stmt_count: usize,
    local_count: usize,
    proc_count: usize,
    proc_stmts: FrozenProcRows(LIR.CFStmtId),
    returns: FrozenProcRows(LIR.LocalId),
    callers: FrozenProcRows(u32),
    /// Component of each refcounted local and reachable statement, absent
    /// for every other row.
    local_owner: []OptionalU32,
    stmt_owner: []OptionalU32,
    proc_component: []u32,
    components: []UniquenessComponent,
    local_to_dense: DenseLocalColumn.View,
    /// Position of each owned statement in its component, absent for every
    /// other statement.
    stmt_to_dense: []OptionalU32,
    topology: UseOrder.Topology,

    /// Builds the structure from the solver's reachable-statement lift, which
    /// lists each procedure's statements in `collectProcStatements` order and
    /// its returned locals in that statement order. The topology's tables may
    /// be built on the executor's lanes, so they never come from the
    /// structure's single-threaded arena.
    fn build(
        allocator: Allocator,
        store: *const LirStore,
        rc_local: []const bool,
        proc_stmts: FrozenProcRows(LIR.CFStmtId),
        lifted_returns: *const ProcRows(u32),
        executor: ?*const task_executor.Executor,
        metrics: ?*UniquenessMetrics,
    ) SolveError!*UniquenessStructure {
        const self = try allocator.create(UniquenessStructure);
        errdefer allocator.destroy(self);
        self.* = .{
            .memory = collections.SingleThreadArena.init(allocator),
            .store = store,
            .rc_local = &.{},
            .stmt_count = store.cfStmtCount(),
            .local_count = store.localCount(),
            .proc_count = store.procSpecCount(),
            .proc_stmts = .{},
            .returns = .{},
            .callers = .{},
            .local_owner = &.{},
            .stmt_owner = &.{},
            .proc_component = &.{},
            .components = &.{},
            .local_to_dense = .{},
            .stmt_to_dense = &.{},
            .topology = undefined,
        };
        errdefer self.memory.deinit();
        const arena = self.memory.allocator();
        // The caller's table may be freed before the next settlement; the
        // structure keeps its own copy for the reuse check.
        self.rc_local = try arena.dupe(bool, rc_local);
        const proc_count = store.procSpecCount();
        if (proc_stmts.starts.len != proc_count + 1 or lifted_returns.procCount() != proc_count) {
            solveInvariant("uniqueness structure received a lift for a different procedure count");
        }
        const return_locals = try arena.alloc(LIR.LocalId, lifted_returns.items.items.len);
        for (return_locals, lifted_returns.items.items) |*local, raw| local.* = @fromBackingInt(raw);
        const returns: FrozenProcRows(LIR.LocalId) = .{
            .starts = try arena.dupe(u32, lifted_returns.starts.items),
            .items = return_locals,
        };
        const caller_starts = try arena.alloc(u32, proc_count + 1);
        @memset(caller_starts, 0);
        const lists = try arena.alloc([]const LIR.CFStmtId, proc_count);
        // Every refcounted local and reachable statement gets an owner, and
        // the owner columns are scanned in full below.
        const local_owner = try arena.alloc(OptionalU32, store.localCount());
        @memset(local_owner, .none);
        const stmt_owner = try arena.alloc(OptionalU32, store.cfStmtCount());
        @memset(stmt_owner, .none);
        var partition = UniquenessPartition{ .sets = try collections.DisjointSets.init(arena, proc_count), .local_owner = local_owner, .rc_local = rc_local };
        var caller_count: usize = 0;
        for (0..proc_count) |proc_index| {
            partition.proc = @intCast(proc_index);
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            const args = store.getLocalSpan(proc.args);
            for (0..GuardedList.borrowLen(args)) |position| partition.local(GuardedList.at(args, position));
            lists[proc_index] = proc_stmts.of(proc_index);
            for (proc_stmts.of(proc_index)) |stmt_id| {
                const raw = @backingInt(stmt_id);
                if (stmt_owner[raw].get()) |owner| partition.sets.unite(@intCast(proc_index), owner) else stmt_owner[raw] = .some(@intCast(proc_index));
                const stmt = store.getCFStmtImmediate(stmt_id);
                body_clone.forEachStmtRead(store, stmt.*, &partition, UniquenessPartition.local);
                body_clone.forEachStmtDef(store, stmt.*, &partition, UniquenessPartition.local);
                if (stmt.* == .assign_call) {
                    caller_starts[@backingInt(stmt.assign_call.proc) + 1] += 1;
                    caller_count += 1;
                }
            }
        }
        // Callers are placed in procedure order, then statement order.
        if (std.math.cast(u32, caller_count) == null) return error.OutOfMemory;
        for (1..caller_starts.len) |index| caller_starts[index] += caller_starts[index - 1];
        const caller_items = try arena.alloc(u32, caller_count);
        const caller_fill = try arena.dupe(u32, caller_starts[0..proc_count]);
        for (0..proc_count) |proc_index| {
            for (proc_stmts.of(proc_index)) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* != .assign_call) continue;
                const cursor = &caller_fill[@backingInt(stmt.assign_call.proc)];
                caller_items[cursor.*] = @intCast(proc_index);
                cursor.* += 1;
            }
        }
        const proc_component = try arena.alloc(u32, proc_count);
        const root_component = try arena.alloc(OptionalU32, proc_count);
        @memset(root_component, .none);
        var component_count: u32 = 0;
        for (0..proc_count) |index| {
            const root = partition.sets.find(@intCast(index));
            if (root_component[root] == .none) {
                root_component[root] = .some(component_count);
                component_count += 1;
            }
            proc_component[index] = root_component[root].get().?;
        }
        const components = try arena.alloc(UniquenessComponent, component_count);
        // Each component's procedures, locals, statements, and unresolved
        // statements are ascending runs of shared columns, counted first and
        // then placed in ascending order.
        const proc_counts = try arena.alloc(u32, component_count);
        const local_counts = try arena.alloc(u32, component_count);
        const stmt_counts = try arena.alloc(u32, component_count);
        const unresolved_counts = try arena.alloc(u32, component_count);
        @memset(proc_counts, 0);
        @memset(local_counts, 0);
        @memset(stmt_counts, 0);
        @memset(unresolved_counts, 0);
        for (proc_component) |component| proc_counts[component] += 1;
        var topology_tasks: UseOrder.TopologyTaskMetrics = .{};
        const built_topology = UseOrder.initTopology(allocator, store, lists, .{ .owned = .without_marks }, executor, &topology_tasks);
        if (metrics) |counts| {
            counts.topology_tasks_submitted += topology_tasks.submitted;
            counts.topology_tasks_committed += topology_tasks.committed;
        }
        var topology = try built_topology;
        errdefer topology.deinit(allocator);
        var owned_local_count: usize = 0;
        for (local_owner) |*owner| {
            const proc = owner.get() orelse continue;
            const component = proc_component[proc];
            owner.* = .some(component);
            local_counts[component] += 1;
            owned_local_count += 1;
        }
        var owned_stmt_count: usize = 0;
        var unresolved_count: usize = 0;
        for (stmt_owner, 0..) |*owner, raw| {
            const proc = owner.get() orelse continue;
            const component = proc_component[proc];
            owner.* = .some(component);
            stmt_counts[component] += 1;
            owned_stmt_count += 1;
            if (topology.unresolved.isSet(raw)) {
                unresolved_counts[component] += 1;
                unresolved_count += 1;
            }
        }
        const component_procs = try arena.alloc(u32, proc_count);
        const component_locals = try arena.alloc(u32, owned_local_count);
        const component_stmts = try arena.alloc(LIR.CFStmtId, owned_stmt_count);
        const component_unresolved = try arena.alloc(u32, unresolved_count);
        var proc_cursor: usize = 0;
        var local_cursor: usize = 0;
        var stmt_cursor: usize = 0;
        var unresolved_cursor: usize = 0;
        // Each count becomes its component's first column position.
        for (components, proc_counts, local_counts, stmt_counts, unresolved_counts) |*component, *procs_at, *locals_at, *stmts_at, *unresolved_at| {
            component.* = .{
                .procs = component_procs[proc_cursor..][0..procs_at.*],
                .locals = component_locals[local_cursor..][0..locals_at.*],
                .stmts = component_stmts[stmt_cursor..][0..stmts_at.*],
                .unresolved = component_unresolved[unresolved_cursor..][0..unresolved_at.*],
            };
            proc_cursor += procs_at.*;
            local_cursor += locals_at.*;
            stmt_cursor += stmts_at.*;
            unresolved_cursor += unresolved_at.*;
            procs_at.* = @intCast(proc_cursor - procs_at.*);
            locals_at.* = @intCast(local_cursor - locals_at.*);
            stmts_at.* = @intCast(stmt_cursor - stmts_at.*);
            unresolved_at.* = @intCast(unresolved_cursor - unresolved_at.*);
        }
        const local_first = try arena.dupe(u32, local_counts);
        const stmt_first = try arena.dupe(u32, stmt_counts);
        for (proc_component, 0..) |component, index| {
            component_procs[proc_counts[component]] = @intCast(index);
            proc_counts[component] += 1;
        }
        var local_to_dense = try DenseLocalColumn.initFilled(arena, store.localCount());
        for (local_owner, 0..) |maybe_owner, raw| {
            const owner = maybe_owner.get() orelse continue;
            const position = local_counts[owner];
            local_to_dense.set(raw, @fromBackingInt(position - local_first[owner]));
            component_locals[position] = @intCast(raw);
            local_counts[owner] += 1;
        }
        // One sweep over every statement writes every row, so the column
        // needs no fill.
        var stmt_to_dense = try WriteFirstSlice(OptionalU32).init(arena, store.cfStmtCount());
        // Ascending statement ids reproduce the legacy whole-store deduplication.
        for (stmt_owner, 0..) |maybe_owner, raw| {
            const owner = maybe_owner.get() orelse {
                stmt_to_dense.set(raw, .none);
                continue;
            };
            const position = stmt_counts[owner];
            stmt_to_dense.set(raw, .some(position - stmt_first[owner]));
            component_stmts[position] = @fromBackingInt(@intCast(@as(u32, @intCast(raw))));
            stmt_counts[owner] += 1;
            if (topology.unresolved.isSet(raw)) {
                component_unresolved[unresolved_counts[owner]] = @intCast(raw);
                unresolved_counts[owner] += 1;
            }
        }
        self.proc_stmts = proc_stmts;
        self.returns = returns;
        self.callers = .{ .starts = caller_starts, .items = caller_items };
        self.local_owner = local_owner;
        self.stmt_owner = stmt_owner;
        self.proc_component = proc_component;
        self.components = components;
        self.local_to_dense = local_to_dense.view();
        self.stmt_to_dense = stmt_to_dense.finish(arena);
        self.topology = topology;
        return self;
    }

    fn destroy(self: *UniquenessStructure) void {
        for (self.components) |component| if (component.result) |result| result.deinit();
        const allocator = self.memory.child_allocator;
        self.topology.deinit(allocator);
        self.memory.deinit();
        allocator.destroy(self);
    }
};

/// One ownership component's ascending procedures, locals, statements, and
/// unresolved statements, as runs of the structure's shared columns.
const UniquenessComponent = struct {
    procs: []const u32 = &.{},
    locals: []const u32 = &.{},
    stmts: []const LIR.CFStmtId = &.{},
    unresolved: []const u32 = &.{},
    result: ?*UniquenessComponentResult = null,
};

const UniquenessProcUpdate = struct {
    sig: arc_sig.RcSig,
    rows: []const arc_sig.RetCondition,
    seeds: arc_sig.ParamMask,
};

/// A result's arenas belong to the allocator of the executing worker, never
/// its scratch allocator. Clean components retain these exact verdicts: each
/// wave resets the workspace's `scratch` arena and copies only the verdict and
/// the procedure updates into it, while the analysis's transient storage lives
/// in the executing task's scratch.
const UniquenessComponentResult = struct {
    allocator: Allocator,
    arena: collections.SingleThreadArena,
    workspace: UniquenessWorkspace,
    uniqueness: Uniqueness,
    updates: []UniquenessProcUpdate,

    fn deinit(self: *@This()) void {
        const allocator = self.allocator;
        self.workspace.scratch.deinit();
        self.arena.deinit();
        allocator.destroy(self);
    }
};

const UniquenessComponentTask = struct {
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    solution: *const Solution,
    takes: TakeSource,
    consume_dead_boxes: bool,
    component: *UniquenessComponent,
    domain: ProcUniquenessDomain,
    topology: *const UseOrder.Topology,
    stmt_to_dense: []const OptionalU32,
    stmt_owner: []const OptionalU32,
    proc_stmts: FrozenProcRows(LIR.CFStmtId),
    returns: FrozenProcRows(LIR.LocalId),
    failed: bool = false,
    completed: bool = false,
    analysis_started: bool = false,

    fn run(context: *anyopaque, worker: task_executor.Worker) ?*anyopaque {
        const self: *@This() = @ptrCast(@alignCast(context));
        self.execute(worker.allocator, worker.scratch) catch {
            self.failed = true;
        };
        return self;
    }

    fn countWork(self: *const @This(), metrics: *UniquenessMetrics) void {
        if (!self.analysis_started) return;
        metrics.component_runs += 1;
        metrics.statement_visits += @intCast(self.component.stmts.len);
        metrics.local_visits += @intCast(self.component.locals.len);
    }

    fn execute(self: *@This(), allocator: Allocator, scratch: Allocator) SolveError!void {
        const result = self.component.result orelse create: {
            const owner = try allocator.create(UniquenessComponentResult);
            errdefer allocator.destroy(owner);
            owner.* = .{
                .allocator = allocator,
                .arena = collections.SingleThreadArena.init(allocator),
                .workspace = undefined,
                .uniqueness = undefined,
                .updates = undefined,
            };
            errdefer owner.arena.deinit();
            const persistent = owner.arena.allocator();
            const order = UseOrder{
                .allocator = persistent,
                .topology = self.topology.*,
                .component = .{
                    .stmt_to_dense = self.stmt_to_dense,
                    .stmt_owner = self.stmt_owner,
                    .id = self.domain.component,
                    .unresolved = self.component.unresolved,
                },
                .marks = try .init(persistent, self.component.stmts.len),
                .marked_local = .none,
                .marked_uses = false,
                .marked_held = false,
                .work = .empty,
            };
            owner.workspace = .{
                .allocator = persistent,
                .stmts = self.component.stmts,
                .order = order,
                .use_answers = UseAnswers.init(persistent),
                .scratch = collections.SingleThreadArena.init(allocator),
            };
            owner.workspace.order.use_answers = &owner.workspace.use_answers;
            self.component.result = owner;
            break :create owner;
        };
        // Cached topology queries survive; no prior lattice fact survives.
        _ = result.workspace.scratch.reset(.retain_capacity);
        const arena = result.workspace.scratch.allocator();
        self.analysis_started = true;
        const computed = try computeUniquenessDetailed(
            scratch,
            self.store,
            self.rc_local,
            self.solution.sigTable(),
            null,
            self.component.stmts,
            self.domain,
            self.consume_dead_boxes,
            self.layouts,
            self.takes,
            self.solution.borrowFacts(),
            &result.workspace,
            null,
        );
        result.uniqueness = try computed.clone(arena);
        result.updates = try arena.alloc(UniquenessProcUpdate, self.component.procs.len);
        for (self.component.procs, result.updates) |proc, *update| {
            update.* = try self.derive(arena, proc, result.uniqueness);
        }
    }

    /// This is the base signature derivation, not the emitted-proc certifier.
    /// Unconditional capabilities accumulate; conditional rows are recomputed.
    fn derive(self: *const @This(), allocator: Allocator, proc_index: u32, uniqueness: Uniqueness) SolveError!UniquenessProcUpdate {
        var sig = self.solution.sigs[proc_index];
        var rows = std.ArrayList(arc_sig.RetCondition).empty;
        const pinned = self.solution.pinned.isSet(proc_index);
        // A pinned signature's rows are fixed input: none for an ABI
        // contract, and an object-cache entry's own for an external proc.
        if (pinned) try rows.appendSlice(allocator, self.solution.sigTable().retConditionsOf(sig));
        if (!pinned) {
            const proc = self.store.getProcSpecImmediate(@fromBackingInt(@intCast(proc_index)));
            const params = self.store.getLocalSpan(proc.args);
            var read_only: arc_sig.ParamMask = 0;
            for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
                if (sig.paramMode(position) != .borrowed) continue;
                const dense = self.domain.indexOf(GuardedList.at(params, position)) orelse continue;
                if (uniqueness.destroyed.isSet(dense) or uniqueness.consumed.isSet(dense) or uniqueness.shared_with_result.isSet(dense)) continue;
                read_only |= arc_sig.paramBit(position).?;
            }
            sig.read_only_params = read_only;
        }
        const returns = self.returns.of(proc_index);
        if (!pinned and returns.len != 0) {
            var all_born = true;
            var whole_params: arc_sig.ParamMask = 0;
            var fields: u64 = std.math.maxInt(u64);
            var field_params: [64]arc_sig.ParamMask = @splat(0);
            for (returns) |local| {
                const dense = self.domain.indexOf(local) orelse {
                    all_born = false;
                    fields = 0;
                    break;
                };
                // A value derived from a candidate read is not a unique
                // return: its birth is decided within this procedure.
                if (!uniqueness.born_unique.isSet(dense) or uniqueness.destroyed.isSet(dense)) {
                    all_born = false;
                } else {
                    whole_params |= uniqueness.conds[dense];
                }
                // A field derived from a candidate read is not a unique
                // return either: its birth is decided within this procedure.
                fields &= uniqueness.field_masks[dense];
                var born_fields = std.bit_set.IntegerBitSet(64){ .mask = uniqueness.field_masks[dense] };
                var iter = born_fields.iterator(.{});
                while (iter.next()) |field| field_params[field] |= uniqueness.field_conds.get(dense, @intCast(field));
            }
            if (all_born) {
                if (whole_params == 0) sig.ret_unique = true else try rows.append(allocator, .{
                    .field = arc_sig.RetCondition.whole_value,
                    .params = whole_params,
                });
            }
            var returned_fields = std.bit_set.IntegerBitSet(64){ .mask = fields };
            var iter = returned_fields.iterator(.{});
            while (iter.next()) |field| {
                if (field_params[field] == 0) {
                    sig.ret_unique_fields |= @as(u64, 1) << @as(u6, @intCast(field));
                } else {
                    try rows.append(allocator, .{ .field = @intCast(field), .params = field_params[field] });
                }
            }
        }
        var seeds: arc_sig.ParamMask = 0;
        for (self.proc_stmts.of(proc_index)) |stmt| {
            const node = self.store.getCFStmtImmediate(stmt);
            if (node.* == .assign_low_level) {
                const assign = node.assign_low_level;
                const effect = if (!self.consume_dead_boxes and assign.op.deadLenderArg() != null)
                    assign.op.arcLiveLenderRcEffect()
                else
                    assign.op.arcInferenceRcEffect(self.store.stmtRow(assign.rc_effect));
                const args = self.store.getLocalSpan(assign.args);
                for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                    if ((effect.may_runtime_uniqueness_check_args & (@as(u64, 1) << @as(u6, @intCast(position)))) == 0) continue;
                    const dense = self.domain.indexOf(GuardedList.at(args, position)) orelse continue;
                    seeds |= uniqueness.checkCondition(dense) orelse continue;
                }
            } else if (node.* == .assign_call) {
                // A value carried from a parameter into a callee position the
                // callee's seed mask names composes that seed: the variant
                // seeded here can demand the callee's.
                const assign = node.assign_call;
                const callee_seeds = self.solution.unique_seed_masks[@backingInt(assign.proc)];
                if (callee_seeds == 0) continue;
                const args = self.store.getLocalSpan(assign.args);
                for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
                    const param_bit = arc_sig.paramBit(position) orelse unreachable; // the loop bound keeps position below tracked_param_count
                    if ((callee_seeds & param_bit) == 0) continue;
                    const dense = self.domain.indexOf(GuardedList.at(args, position)) orelse continue;
                    if (!uniqueness.born_unique.isSet(dense) or uniqueness.destroyed.isSet(dense)) continue;
                    seeds |= uniqueness.conds[dense];
                }
            }
        }
        return .{ .sig = sig, .rows = rows.items, .seeds = seeds };
    }
};

const UniquenessPartition = struct {
    sets: collections.DisjointSets,
    local_owner: []OptionalU32,
    rc_local: []const bool,
    proc: u32 = 0,

    fn local(self: *@This(), id: LIR.LocalId) void {
        const raw = @backingInt(id);
        if (raw >= self.rc_local.len or !self.rc_local[raw]) return;
        if (self.local_owner[raw].get()) |owner| self.sets.unite(self.proc, owner) else self.local_owner[raw] = .some(self.proc);
    }
};

fn sameRetConditions(a: []const arc_sig.RetCondition, b: []const arc_sig.RetCondition) bool {
    if (a.len != b.len) return false;
    for (a, b) |left, right| if (left.field != right.field or left.params != right.params) return false;
    return true;
}

fn runUniquenessTasks(
    contexts: []UniquenessComponentTask,
    executor: *const task_executor.Executor,
    metrics: *UniquenessMetrics,
) SolveError!void {
    var session = try executor.begin();
    var submitted: usize = 0;
    var received: usize = 0;
    var failed = false;
    while (received < submitted or (!failed and submitted < contexts.len)) {
        while (!failed and submitted < contexts.len and session.canSubmit()) {
            session.submit(.{ .id = submitted, .context = &contexts[submitted], .run = UniquenessComponentTask.run }) catch {
                failed = true;
                break;
            };
            submitted += 1;
            metrics.task_submitted += 1;
        }
        if (received < submitted) {
            const completion = session.receive();
            if (completion.id >= submitted or completion.worker_id >= executor.lane_count) solveInvariant("uniqueness received invalid task identity");
            const context = &contexts[completion.id];
            if (context.completed or completion.value != @as(*anyopaque, @ptrCast(context))) solveInvariant("uniqueness received invalid task completion");
            context.completed = true;
            context.countWork(metrics);
            received += 1;
            if (context.failed) failed = true;
        }
    }
    session.end();
    if (failed) return error.OutOfMemory;
}

/// Settles uniqueness for the whole store against the solved signatures and
/// the given take source, iterating with the unique-return bits and the
/// conditional-return rows of every signature until they stop changing.
///
/// A proc's return is unique when every returned local is born unique and
/// never given another holder; the union of the returned locals' conditions
/// is the row's parameters, or, when empty, the unconditional bit. Returned
/// aggregates get the same per field. Rows only ever gain parts or lose
/// parameters between iterations, since a new row adds edges and adds no
/// contradiction, so the loop terminates. ARC insertion settles once, against
/// the takes it committed; a solve that settles itself
/// (`UniquenessOptions.settle_in_solve`) does so without takes. Either leaves
/// the verdict, the per-local conditions, and the per-proc seed masks in the
/// solution.
///
/// Exact ownership components run against frozen signatures in deterministic
/// waves, callees before their callers. Within a group of mutually calling
/// components, only callers of semantically changed signatures enter the next
/// wave.
/// Every invocation starts all components afresh, including post-take
/// settlement; only the store-shaped structure is retained between them.
pub fn settleUniquenessWithOptions(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    solution: *Solution,
    takes: TakeSource,
    consume_dead_boxes: bool,
    options: UniquenessOptions,
) SolveError!void {
    var memory = collections.SingleThreadArena.init(allocator);
    defer memory.deinit();
    const arena = memory.allocator();
    const proc_count = store.procSpecCount();
    const structure = solution.uniqueness_structure orelse solveInvariant("uniqueness settlement ran on a solution without its structure");
    if (builtin.mode == .debug and (structure.store != store or structure.stmt_count != store.cfStmtCount() or
        structure.local_count != store.localCount() or structure.proc_count != proc_count or
        !sameResourceTable(structure.rc_local, rc_local)))
    {
        solveInvariant("uniqueness settlement reused a structure built for a different store");
    }
    const callers = structure.callers;
    const local_owner = structure.local_owner;
    const stmt_owner = structure.stmt_owner;
    const proc_component = structure.proc_component;
    const components = structure.components;
    const local_to_dense = structure.local_to_dense;
    const topology = &structure.topology;
    const stmt_to_dense = structure.stmt_to_dense;
    const proc_stmts = structure.proc_stmts;
    const returns = structure.returns;
    defer for (components) |*component| if (component.result) |result| {
        result.deinit();
        component.result = null;
    };
    const contexts = try arena.alloc(UniquenessComponentTask, components.len);
    var dirty = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(arena, components.len);
    // Inline runs give each component the transient storage a worker's task
    // scratch would.
    var inline_scratch = collections.SingleThreadArena.init(allocator);
    defer inline_scratch.deinit();
    var local_metrics: UniquenessMetrics = .{};
    const metrics = options.metrics orelse &local_metrics;
    metrics.settlements += 1;
    metrics.components += @intCast(components.len);
    const proc_rows = try arena.alloc([]const arc_sig.RetCondition, proc_count);
    for (solution.sigs, proc_rows) |sig, *row| row.* = solution.sigTable().retConditionsOf(sig);
    var flat_rows = std.ArrayList(arc_sig.RetCondition).empty;
    defer flat_rows.deinit(allocator);
    var table_published = false;
    // Components are analyzed callees first: a component's level is one more
    // than the highest level among the components it calls, and components
    // that call each other share a level. Every component of a level sees the
    // final signatures of the levels below it, so it is re-analyzed only when
    // a signature of its own level changes.
    const component_level = try arena.alloc(u32, components.len);
    var level_count: u32 = 0;
    {
        var level_memory = std.heap.ArenaAllocator.init(allocator);
        defer level_memory.deinit();
        const level_arena = level_memory.allocator();
        const caller_starts = try level_arena.alloc(u32, components.len + 1);
        @memset(caller_starts, 0);
        for (proc_component, 0..) |component, proc| caller_starts[component + 1] += @intCast(callers.of(proc).len);
        for (1..caller_starts.len) |index| caller_starts[index] += caller_starts[index - 1];
        const caller_components = try level_arena.alloc(u32, caller_starts[components.len]);
        const fill = try level_arena.dupe(u32, caller_starts[0..components.len]);
        for (proc_component, 0..) |component, proc| {
            for (callers.of(proc)) |caller| {
                caller_components[fill[component]] = proc_component[caller];
                fill[component] += 1;
            }
        }
        const callees = try collections.csr.transpose(level_arena, caller_starts, caller_components);
        // Groups of mutually calling components; a caller's group is never
        // numbered below its callee's.
        const groups = try collections.scc.compute(level_arena, caller_starts, caller_components, callees.starts, callees.targets);
        const group_level = try level_arena.alloc(u32, groups.count());
        @memset(group_level, 0);
        for (0..groups.count()) |group| {
            level_count = @max(level_count, group_level[group] + 1);
            for (groups.membersOf(group)) |component| {
                component_level[component] = group_level[group];
                for (caller_components[caller_starts[component]..caller_starts[component + 1]]) |caller_component| {
                    const caller_group = groups.component_of[caller_component];
                    if (caller_group != group) group_level[caller_group] = @max(group_level[caller_group], group_level[group] + 1);
                }
            }
        }
    }
    var level: u32 = 0;
    while (level < level_count) : (level += 1) {
        for (component_level, 0..) |component_level_value, id| dirty.setValue(id, component_level_value == level);
        while (dirty.count() != 0) {
            metrics.signature_waves += 1;
            if (builtin.is_test) uniqueness_analysis_rounds += 1;
            var count: usize = 0;
            var iter = dirty.iterator(.{});
            while (iter.next()) |id| {
                const component = &components[id];
                // Rows in proc_rows are replaced below before publishing; workers
                // read the frozen global row table, never another owner's scratch.
                contexts[count] = .{
                    .store = store,
                    .layouts = layouts,
                    .rc_local = rc_local,
                    .solution = solution,
                    .takes = takes,
                    .consume_dead_boxes = consume_dead_boxes,
                    .component = component,
                    .topology = topology,
                    .domain = .{
                        .local_to_dense = local_to_dense,
                        .count = component.locals.len,
                        .locals = component.locals,
                        .procs = component.procs,
                        .owners = local_owner,
                        .component = @intCast(id),
                    },
                    .stmt_to_dense = stmt_to_dense,
                    .stmt_owner = stmt_owner,
                    .proc_stmts = proc_stmts,
                    .returns = returns,
                };
                count += 1;
            }
            dirty.setRangeValue(.{ .start = 0, .end = components.len }, false);
            if (options.executor) |executor| {
                try runUniquenessTasks(contexts[0..count], executor, metrics);
            } else {
                for (contexts[0..count]) |*context| {
                    defer context.countWork(metrics);
                    // The previous component's transient storage dies here,
                    // keeping its capacity for this one.
                    _ = inline_scratch.reset(.retain_capacity);
                    try context.execute(allocator, inline_scratch.allocator());
                }
            }
            for (contexts[0..count]) |context| if (context.failed) return error.OutOfMemory;
            // The first wave publishes the table in its flattened order; a later
            // wave republishes it only when a row changed.
            var rows_changed = !table_published;
            table_published = true;
            for (contexts[0..count]) |context| {
                const result = context.component.result.?;
                if (options.executor != null) metrics.task_committed += 1;
                for (context.component.procs, result.updates) |proc, update| {
                    const old = solution.sigs[proc];
                    // Caller uniqueness variants depend on callee seed masks.
                    const row_changed = !sameRetConditions(solution.sigTable().retConditionsOf(old), update.rows);
                    rows_changed = rows_changed or row_changed;
                    const changed = old.read_only_params != update.sig.read_only_params or
                        old.ret_unique != update.sig.ret_unique or old.ret_unique_fields != update.sig.ret_unique_fields or
                        solution.unique_seed_masks[proc] != update.seeds or row_changed;
                    solution.sigs[proc].read_only_params = update.sig.read_only_params;
                    solution.sigs[proc].ret_unique = update.sig.ret_unique;
                    solution.sigs[proc].ret_unique_fields = update.sig.ret_unique_fields;
                    solution.unique_seed_masks[proc] = update.seeds;
                    proc_rows[proc] = update.rows;
                    if (changed) {
                        metrics.signature_changes += 1;
                        // A caller outside this level is analyzed later,
                        // against this procedure's final signature.
                        for (callers.of(proc)) |caller| {
                            const caller_component = proc_component[caller];
                            if (component_level[caller_component] == level) dirty.set(caller_component);
                        }
                    }
                }
            }
            if (!rows_changed) continue;
            flat_rows.clearRetainingCapacity();
            for (proc_rows, solution.sigs) |row, *sig| {
                sig.ret_conditions = .{ .start = @intCast(flat_rows.items.len), .len = @intCast(row.len) };
                try flat_rows.appendSlice(allocator, row);
            }
            const published = try allocator.dupe(arc_sig.RetCondition, flat_rows.items);
            allocator.free(solution.ret_conditions);
            solution.ret_conditions = published;
        }
    }
    solution.unique.setRangeValue(.{ .start = 0, .end = solution.unique.bit_length }, false);
    solution.unique_destroyed.setRangeValue(.{ .start = 0, .end = solution.unique_destroyed.bit_length }, false);
    solution.unique_born.setRangeValue(.{ .start = 0, .end = solution.unique_born.bit_length }, false);
    @memset(solution.unique_conds, 0);
    for (components) |component| {
        const verdict = component.result.?.uniqueness;
        for (component.locals, 0..) |raw, dense| {
            solution.unique.setValue(raw, verdict.unique.isSet(dense));
            solution.unique_destroyed.setValue(raw, verdict.destroyed.isSet(dense));
            solution.unique_born.setValue(raw, verdict.born_unique.isSet(dense));
            solution.unique_conds[raw] = verdict.conds[dense];
        }
    }
}

/// Whether two per-local refcount tables describe the same locals.
fn sameResourceTable(retained: []const bool, requested: []const bool) bool {
    if (retained.len != requested.len) return false;
    for (retained, requested) |left, right| if (left != right) return false;
    return true;
}

/// Whole-store reference implementation, deliberately unavailable to production.
fn settleUniquenessOracle(
    allocator: Allocator,
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    rc_local: []const bool,
    solution: *Solution,
    takes: TakeSource,
    consume_dead_boxes: bool,
) SolveError!void {
    comptime std.debug.assert(builtin.is_test);
    const proc_count = store.procSpecCount();
    var proc_stmts: ProcRows(LIR.CFStmtId) = .{};
    defer proc_stmts.deinit(allocator);
    // The locals each proc returns, for the signature bits.
    var returns: ProcRows(LIR.LocalId) = .{};
    defer returns.deinit(allocator);
    for (0..proc_count) |proc_index| {
        try proc_stmts.open(allocator);
        try returns.open(allocator);
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        const body = proc.arcBody() orelse continue;
        try appendProcStatements(allocator, store, body, &proc_stmts.items);
        for (proc_stmts.openRows()) |stmt| {
            const node = store.getCFStmtImmediate(stmt);
            if (node.* == .ret) try returns.append(allocator, node.ret.value);
        }
    }
    try proc_stmts.close(allocator);
    try returns.close(allocator);

    const lists = try allocator.alloc([]const LIR.CFStmtId, proc_count);
    defer allocator.free(lists);
    for (lists, 0..) |*list, proc_index| list.* = proc_stmts.of(proc_index);
    var workspace = try UniquenessWorkspace.init(allocator, store, lists);
    defer workspace.deinit();
    var rows = std.ArrayList(arc_sig.RetCondition).empty;
    defer rows.deinit(allocator);
    const seed_scratch = try allocator.alloc(arc_sig.ParamMask, proc_count);
    defer allocator.free(seed_scratch);
    while (true) {
        const uniqueness = try workspace.analyze(store, rc_local, solution.sigTable(), consume_dead_boxes, layouts, takes, solution.borrowFacts());
        var changed = false;
        rows.clearRetainingCapacity();
        for (0..proc_count) |proc_index| {
            const list = returns.of(proc_index);
            const sig = &solution.sigs[proc_index];
            const old_rows = solution.sigTable().retConditionsOf(sig.*);
            const row_start = rows.items.len;
            if (solution.pinned.isSet(proc_index)) try rows.appendSlice(allocator, old_rows);
            // Borrowed positions the body only reads add no holder to the
            // caller's argument. A result holding the position's allocation
            // is such a holder, whether or not the body uses the position
            // again.
            if (!solution.pinned.isSet(proc_index)) {
                const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
                const params = store.getLocalSpan(proc.args);
                var read_only: arc_sig.ParamMask = 0;
                for (0..@min(GuardedList.borrowLen(params), arc_sig.tracked_param_count)) |position| {
                    if (sig.paramMode(position) != .borrowed) continue;
                    const raw = @backingInt(GuardedList.at(params, position));
                    if (raw >= rc_local.len or !rc_local[raw]) continue;
                    if (uniqueness.destroyed.isSet(raw) or uniqueness.consumed.isSet(raw) or uniqueness.shared_with_result.isSet(raw)) continue;
                    read_only |= arc_sig.paramBit(position).?;
                }
                if (read_only != sig.read_only_params) {
                    sig.read_only_params = read_only;
                    changed = true;
                }
            }
            if (!solution.pinned.isSet(proc_index) and list.len != 0) {
                var all_born = true;
                var whole_params: arc_sig.ParamMask = 0;
                var fields: u64 = std.math.maxInt(u64);
                var field_params: [64]arc_sig.ParamMask = @splat(0);
                for (list) |local| {
                    const raw = @backingInt(local);
                    if (raw >= rc_local.len or !rc_local[raw]) {
                        all_born = false;
                        fields = 0;
                        break;
                    }
                    if (!uniqueness.born_unique.isSet(raw) or uniqueness.destroyed.isSet(raw)) {
                        all_born = false;
                    } else {
                        whole_params |= uniqueness.conds[raw];
                    }
                    fields &= uniqueness.field_masks[raw];
                    var born_fields = std.bit_set.IntegerBitSet(64){ .mask = uniqueness.field_masks[raw] };
                    var born_field_iter = born_fields.iterator(.{});
                    while (born_field_iter.next()) |field| field_params[field] |= uniqueness.field_conds.get(@intCast(raw), @intCast(field));
                }
                if (all_born) {
                    if (whole_params == 0) {
                        if (!sig.ret_unique) {
                            sig.ret_unique = true;
                            changed = true;
                        }
                    } else {
                        try rows.append(allocator, .{ .field = arc_sig.RetCondition.whole_value, .params = whole_params });
                    }
                }
                var returned_fields = std.bit_set.IntegerBitSet(64){ .mask = fields };
                var returned_field_iter = returned_fields.iterator(.{});
                while (returned_field_iter.next()) |field| {
                    const bit = @as(u64, 1) << @as(u6, @intCast(field));
                    if (field_params[field] == 0) {
                        if ((sig.ret_unique_fields & bit) == 0) {
                            sig.ret_unique_fields |= bit;
                            changed = true;
                        }
                    } else {
                        try rows.append(allocator, .{ .field = @intCast(field), .params = field_params[field] });
                    }
                }
            }
            const new_rows = rows.items[row_start..];
            if (new_rows.len != old_rows.len) {
                changed = true;
            } else {
                for (new_rows, old_rows) |new_row, old_row| {
                    if (new_row.field != old_row.field or new_row.params != old_row.params) changed = true;
                }
            }
            sig.ret_conditions = .{ .start = @intCast(row_start), .len = @intCast(new_rows.len) };
        }
        const table = try allocator.dupe(arc_sig.RetCondition, rows.items);
        allocator.free(solution.ret_conditions);
        solution.ret_conditions = table;
        if (changed) continue;

        // Parameter positions whose seed would let a runtime check the
        // body performs on a value carried from them go check-free, and a
        // value carried into a callee position the callee's mask names
        // composes that seed. Propagate changed masks through callers.
        @memset(seed_scratch, 0);
        for (0..proc_count) |proc_index| {
            for (proc_stmts.of(proc_index)) |stmt| {
                const node = store.getCFStmtImmediate(stmt);
                if (node.* == .assign_low_level) {
                    const assign = node.assign_low_level;
                    const rc_effect = if (!consume_dead_boxes and assign.op.deadLenderArg() != null)
                        assign.op.arcLiveLenderRcEffect()
                    else
                        assign.op.arcInferenceRcEffect(store.stmtRow(assign.rc_effect));
                    const check_mask = rc_effect.may_runtime_uniqueness_check_args;
                    if (check_mask == 0) continue;
                    const args = store.getLocalSpan(assign.args);
                    for (0..@min(GuardedList.borrowLen(args), 64)) |position| {
                        if ((check_mask & (@as(u64, 1) << @as(u6, @intCast(position)))) == 0) continue;
                        const raw = @backingInt(GuardedList.at(args, position));
                        if (raw >= rc_local.len or !rc_local[raw]) continue;
                        seed_scratch[proc_index] |= uniqueness.checkCondition(raw) orelse continue;
                    }
                } else if (node.* == .assign_call) {
                    const assign = node.assign_call;
                    const callee_seeds = solution.unique_seed_masks[@backingInt(assign.proc)];
                    if (callee_seeds == 0) continue;
                    const args = store.getLocalSpan(assign.args);
                    for (0..@min(GuardedList.borrowLen(args), arc_sig.tracked_param_count)) |position| {
                        const param_bit = arc_sig.paramBit(position) orelse unreachable; // the loop bound keeps position below tracked_param_count
                        if ((callee_seeds & param_bit) == 0) continue;
                        const raw = @backingInt(GuardedList.at(args, position));
                        if (raw >= rc_local.len or !rc_local[raw]) continue;
                        if (!uniqueness.born_unique.isSet(raw) or uniqueness.destroyed.isSet(raw)) continue;
                        seed_scratch[proc_index] |= uniqueness.conds[raw];
                    }
                }
            }
        }
        if (!std.mem.eql(arc_sig.ParamMask, seed_scratch, solution.unique_seed_masks)) {
            @memcpy(solution.unique_seed_masks, seed_scratch);
            continue;
        }

        var unique = try uniqueness.unique.clone(allocator);
        errdefer unique.deinit(allocator);
        var destroyed = try uniqueness.destroyed.clone(allocator);
        errdefer destroyed.deinit(allocator);
        var born = try uniqueness.born_unique.clone(allocator);
        errdefer born.deinit(allocator);
        const conds = try allocator.dupe(arc_sig.ParamMask, uniqueness.conds);
        solution.unique.deinit(allocator);
        solution.unique_destroyed.deinit(allocator);
        solution.unique_born.deinit(allocator);
        allocator.free(solution.unique_conds);
        solution.unique = unique;
        solution.unique_destroyed = destroyed;
        solution.unique_born = born;
        solution.unique_conds = conds;
        return;
    }
}

/// Marks every local whose value's outermost allocation provably has count 1
/// at the local's definition with nothing later adding a holder: born unique
/// by a fresh allocation or a direct call to a unique-returning callee,
/// destroyed by any occurrence in the analyzed procedure set that can create another handle to the
/// allocation—an incref, an aggregate or capture operand, a `set_local`
/// value or target, or a second consuming use. Consuming uses (a consumed
/// low-level argument, an owned-position direct-call argument, a return)
/// take the value's single unit with them, so the first one preserves
/// uniqueness and any further one destroys it; borrowed-position call
/// arguments and erased-call arguments conservatively destroy. A pure
/// same-value alias (`.local`, `.list_reinterpret`, `.nominal`—not
/// payload reads, which name interior allocations of a possibly-shared
/// outer value) inherits uniqueness: its definition is the chain's
/// consuming use of the source, so the source's single unit moves through
/// to the target, and any other occurrence of the source—consuming,
/// holder-adding, or a mere read, before or after, since the analysis is
/// flow-insensitive—destroys the target's uniqueness (a read elsewhere
/// forces emission to give the alias its own unit, holding the count above
/// 1). A multi-bound alias target never inherits. Parameters are born on
/// the condition that their position is seeded, and the condition travels
/// with every transfer, so one analysis answers for every emission of a
/// proc: emission and the certifier test a local's condition against the
/// `RcSig.unique_params` of the variant at hand. Only reachable statements contribute;
/// the solver consumes its shared per-proc lift, while final-LIR
/// certification analyzes one emitted proc at a time because base and
/// specialized bodies deliberately share every source LocalId.
fn computeUniquenessDetailed(
    allocator: Allocator,
    store: *const LirStore,
    rc_local: []const bool,
    sigs: arc_sig.SigTable,
    only_proc: ?LIR.LirProcSpecId,
    exact_stmts: ?[]const LIR.CFStmtId,
    proc_domain: ?ProcUniquenessDomain,
    consume_dead_boxes: bool,
    layouts: *const layout_mod.Store,
    takes: TakeSource,
    borrows: ?BorrowFacts,
    workspace: ?*UniquenessWorkspace,
    order_scratch: ?*UseOrder.Scratch,
) SolveError!Uniqueness {
    const local_count = if (proc_domain) |domain| domain.count else store.localCount();

    var reachable: std.bit_set.DynamicBitSetUnmanaged = .{};
    defer reachable.deinit(allocator);
    if (exact_stmts == null) reachable = try reachableStatementSet(allocator, store, only_proc);

    var born = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    errdefer born.deinit(allocator);
    // A definition that is not a unique birth or a pure same-value alias
    // (parameters, payload reads, foreign calls, join params) poisons the
    // local outright.
    var foreign_def = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer foreign_def.deinit(allocator);
    var destroyed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    errdefer destroyed.deinit(allocator);
    // Consuming uses, resolved against `UseOrder` once every use is known:
    // a consume destroys uniqueness only when another consume of the local
    // can still execute after it.
    var consumes = std.ArrayList(ConsumeAt).empty;
    // Statements that give a local a unit beside the one its value already
    // has: each emitted `incref`, and each view of a union's payload that
    // holds a unit of its own while the payload stays in the union.
    var retains = std.ArrayList(ConsumeAt).empty;
    defer retains.deinit(allocator);
    // Views of a union's struct payload that leave the payload in the union.
    var payload_views = std.ArrayList(MaskAliasEdge).empty;
    defer payload_views.deinit(allocator);
    defer consumes.deinit(allocator);
    var has_def = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer has_def.deinit(allocator);
    var multi_def = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer multi_def.deinit(allocator);
    // Definitions and unique births per local. A join result cell that
    // every arm assigns a fresh value has several definitions and as many
    // births (plus the join that declares it); whichever arm ran, the
    // value is born.
    const def_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(def_counts);
    @memset(def_counts, 0);
    const birth_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(birth_counts);
    @memset(birth_counts, 0);
    // Definitions per local that state the uniqueness of the value's fields:
    // a struct or tag construction, a join declaration (whose incoming edges
    // carry the fields), an aggregate alias, a payload view, or a call (whose
    // callee signature names its unique fields). A field is born only when
    // every definition vouches for it, so a local with any other definition
    // among several has each field vetoed by that definition.
    const field_def_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(field_def_counts);
    @memset(field_def_counts, 0);
    // Each call definition's vouched fields, seeded once the definition
    // counts are known.
    var call_field_defs = std.ArrayList(SeedMask).empty;
    defer call_field_defs.deinit(allocator);
    // Join statements declaring each local as a parameter; a result cell
    // may be the parameter of several nested joins.
    const join_decl_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(join_decl_counts);
    @memset(join_decl_counts, 0);

    // Single pure-alias source per target (absent when the local is not an
    // alias target), plus the list of distinct alias targets to settle. The
    // defining statement is written with the source and read only for alias
    // targets.
    const alias_source = try allocator.alloc(OptionalU32, local_count);
    defer allocator.free(alias_source);
    @memset(alias_source, .none);
    var alias_stmt = try WriteFirstSlice(u32).init(allocator, local_count);
    defer alias_stmt.deinit(allocator);
    var alias_targets = std.ArrayList(u32).empty;
    defer alias_targets.deinit(allocator);
    // A solved-borrowed alias is a view of its source rather than a holder:
    // it moves no unit, so it is not a consuming use of the source, while a
    // consuming use of the view retains the source's allocation and counts
    // as a consume of the source at that statement.
    const view_source = try allocator.alloc(OptionalU32, local_count);
    defer allocator.free(view_source);
    @memset(view_source, .none);
    var view_defs = std.ArrayList(AliasDef).empty;
    defer view_defs.deinit(allocator);
    // Uses whose result may hold the argument's allocation and is not a pure
    // alias of it: a slice, or a value with slices of the argument inside.
    var shared_results = std.ArrayList(SharedResult).empty;
    defer shared_results.deinit(allocator);
    // Results that borrow an argument and view its own allocation.
    var view_results = std.ArrayList(ViewResult).empty;
    defer view_results.deinit(allocator);
    var join_incoming = std.ArrayList(UniqueJoinIncoming).empty;
    defer join_incoming.deinit(allocator);
    var join_incoming_stmts = std.ArrayList(u32).empty;
    defer join_incoming_stmts.deinit(allocator);
    var join_targets = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer join_targets.deinit(allocator);
    var returned = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer returned.deinit(allocator);
    var field_stores = std.ArrayList(FieldStoreEdge).empty;
    defer field_stores.deinit(allocator);
    var mask_aliases = std.ArrayList(MaskAliasEdge).empty;
    defer mask_aliases.deinit(allocator);
    var field_reads = std.ArrayList(FieldReadEdge).empty;
    defer field_reads.deinit(allocator);
    var seed_masks = std.ArrayList(SeedMask).empty;
    defer seed_masks.deinit(allocator);
    var call_edges = std.ArrayList(CallEdge).empty;
    defer call_edges.deinit(allocator);
    var call_args = std.ArrayList(u32).empty;
    defer call_args.deinit(allocator);
    // The condition each born local's birth holds under; a parameter's
    // birth needs its own position seeded.
    const conds = try allocator.alloc(arc_sig.ParamMask, local_count);
    errdefer allocator.free(conds);
    @memset(conds, 0);
    // Locals an emitted `incref` retains: a retained field read holds a
    // unit of the field's allocation.
    var retained = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer retained.deinit(allocator);

    const Marks = struct {
        rc: []const bool,
        domain: ?ProcUniquenessDomain,
        defs: []u32,
        births: []u32,

        fn indexOf(self: @This(), local: LIR.LocalId) ?u32 {
            const index = @backingInt(local);
            if (index >= self.rc.len or !self.rc[index]) return null;
            if (self.domain) |domain| {
                const dense = domain.indexOf(local);
                if (domain.owners != null) std.debug.assert(dense != null);
                return dense;
            }
            return @intCast(index);
        }

        fn noteBirth(self: @This(), set: *std.bit_set.DynamicBitSetUnmanaged, local: LIR.LocalId) void {
            const index = self.indexOf(local) orelse return;
            set.set(index);
            self.births[index] += 1;
        }

        fn destroy(self: @This(), set: *std.bit_set.DynamicBitSetUnmanaged, local: LIR.LocalId) void {
            const index = self.indexOf(local) orelse return;
            set.set(index);
        }

        fn trackDef(
            self: @This(),
            seen: *std.bit_set.DynamicBitSetUnmanaged,
            multi: *std.bit_set.DynamicBitSetUnmanaged,
            local: LIR.LocalId,
        ) void {
            const index = self.indexOf(local) orelse return;
            self.defs[index] += 1;
            if (seen.isSet(index)) {
                multi.set(index);
            } else {
                seen.set(index);
            }
        }

        fn consumeAt(
            self: @This(),
            alloc: Allocator,
            list: *std.ArrayList(ConsumeAt),
            local: LIR.LocalId,
            stmt: u32,
        ) SolveError!void {
            const index = self.indexOf(local) orelse return;
            try list.append(alloc, .{ .index = index, .stmt = stmt });
        }
    };
    const marks = Marks{ .rc = rc_local, .domain = proc_domain, .defs = def_counts, .births = birth_counts };

    const Alias = struct {
        /// Records a pure same-value alias definition at `stmt`. The
        /// definition is the chain's consuming use of the source, judged
        /// against the source's other uses by `UseOrder` when the chain
        /// settles; a non-refcounted or self-referential source poisons the
        /// target. Which alias definitions inherit is decided once the
        /// scan knows the join result cells, since an alias assigned into
        /// a cell is one of the cell's incoming edges.
        fn record(
            m: Marks,
            alloc: Allocator,
            defs: *std.ArrayList(AliasDef),
            foreign: *std.bit_set.DynamicBitSetUnmanaged,
            consumed: *std.ArrayList(ConsumeAt),
            target: LIR.LocalId,
            source: LIR.LocalId,
            stmt: u32,
        ) SolveError!void {
            const target_index = m.indexOf(target) orelse return;
            const source_index = m.indexOf(source) orelse {
                foreign.set(target_index);
                return;
            };
            if (source_index == target_index) {
                foreign.set(target_index);
                return;
            }
            try consumed.append(alloc, .{ .index = @intCast(source_index), .stmt = stmt });
            try defs.append(alloc, .{ .target = @intCast(target_index), .source = @intCast(source_index), .stmt = stmt });
        }
    };
    var alias_defs = std.ArrayList(AliasDef).empty;
    defer alias_defs.deinit(allocator);

    const component_procs = if (proc_domain) |domain| domain.procs else null;
    const only_proc_index: ?u32 = if (only_proc) |proc_id| @backingInt(proc_id) else null;
    const proc_slots = if (component_procs) |procs| procs.len else if (only_proc != null) 1 else store.procSpecCount();
    for (0..proc_slots) |proc_slot| {
        const proc_index = if (component_procs) |procs| procs[proc_slot] else only_proc_index orelse proc_slot;
        if (only_proc_index) |proc_id| {
            if (proc_index != proc_id) continue;
        }
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
        const params = store.getLocalSpan(proc.args);
        for (0..GuardedList.borrowLen(params)) |param_index| {
            const param = GuardedList.at(params, param_index);
            marks.trackDef(&has_def, &multi_def, param);
            // A tracked parameter is born unique on the condition that its
            // own position is seeded: a call site that proved its dying
            // argument unique hands over that argument's single unit.
            const seed = arc_sig.paramBit(param_index) orelse {
                marks.destroy(&foreign_def, param);
                continue;
            };
            if (marks.indexOf(param)) |index| {
                born.set(index);
                conds[index] = seed;
            }
        }
    }

    var reachable_iter = reachable.iterator(.{});
    var exact_stmt_index: usize = 0;
    stmt_loop: while (true) {
        const stmt_index = if (exact_stmts) |stmts| blk: {
            if (exact_stmt_index == stmts.len) break :stmt_loop;
            defer exact_stmt_index += 1;
            break :blk @backingInt(stmts[exact_stmt_index]);
        } else reachable_iter.next() orelse break;
        const stmt = store.getCFStmt(@fromBackingInt(@intCast(@as(u32, @intCast(stmt_index)))));
        switch (stmt) {
            .assign_ref => |assign| {
                marks.trackDef(&has_def, &multi_def, assign.target);
                const alias_of: ?LIR.LocalId = switch (assign.op.kind) {
                    .local => assign.op.source,
                    inline .list_reinterpret, .nominal => assign.op.source,
                    .discriminant, .field, .tag_payload, .tag_payload_struct => null,
                };
                const is_view = alias_of != null and borrows != null and
                    borrows.?.borrowed.isSet(@backingInt(assign.target));
                if (is_view) {
                    marks.destroy(&foreign_def, assign.target);
                    if (marks.indexOf(assign.target)) |target| if (marks.indexOf(alias_of.?)) |source| {
                        if (source != target) {
                            view_source[target] = .some(source);
                            try view_defs.append(allocator, .{ .target = target, .source = source, .stmt = @intCast(stmt_index) });
                        }
                    };
                }
                switch (assign.op.kind) {
                    .local => if (!is_view) try Alias.record(marks, allocator, &alias_defs, &foreign_def, &consumes, assign.target, assign.op.source, @intCast(stmt_index)),
                    .list_reinterpret => if (!is_view) try Alias.record(marks, allocator, &alias_defs, &foreign_def, &consumes, assign.target, assign.op.source, @intCast(stmt_index)),
                    .nominal => if (!is_view) try Alias.record(marks, allocator, &alias_defs, &foreign_def, &consumes, assign.target, assign.op.source, @intCast(stmt_index)),
                    // A payload or discriminant read names an interior
                    // value of a possibly-shared outer one; a field read
                    // inherits only through a take, decided below.
                    .discriminant => marks.destroy(&foreign_def, assign.target),
                    .field => {
                        marks.destroy(&foreign_def, assign.target);
                        try noteFieldRead(&field_reads, marks, takes, store, allocator, assign.target, assign.op.source, assign.op.index, @intCast(stmt_index));
                    },
                    .tag_payload => {
                        marks.destroy(&foreign_def, assign.target);
                        try noteFieldRead(&field_reads, marks, takes, store, allocator, assign.target, assign.op.source, assign.op.index, @intCast(stmt_index));
                    },
                    .tag_payload_struct => {
                        marks.destroy(&foreign_def, assign.target);
                        // A struct payload keeps its own field places behind
                        // the union, so its view names the union's fields.
                        // Any other payload is the union's single field, as
                        // the statement that builds the union stores it.
                        if (layouts.getLayout(store.getLocal(assign.target).layout_idx).tag != .struct_) {
                            try noteFieldRead(&field_reads, marks, takes, store, allocator, assign.target, assign.op.source, 0, @intCast(stmt_index));
                        } else if (marks.indexOf(assign.target)) |target| if (marks.indexOf(assign.op.source)) |source| {
                            try mask_aliases.append(allocator, .{ .source = source, .target = target, .stmt = @intCast(stmt_index) });
                            field_def_counts[target] += 1;
                            const take = switch (takes) {
                                .none => false,
                                .stamped => store.stmtRowOrDefault(assign.extra).take_kind == .take,
                                .set => |planned| planned.takes.isSet(stmt_index),
                            };
                            if (!take) try payload_views.append(allocator, .{ .source = source, .target = target, .stmt = @intCast(stmt_index) });
                        };
                    },
                }
                // A same-value alias of an aggregate views the same stored
                // fields.
                if (assign.op.kind == .local) {
                    if (marks.indexOf(assign.target)) |target| if (marks.indexOf(assign.op.source)) |source| if (target != source) {
                        try mask_aliases.append(allocator, .{ .source = source, .target = target, .stmt = @intCast(stmt_index) });
                        field_def_counts[target] += 1;
                    };
                }
                // A complete projection whose root stays in use is retained
                // right after the read, as a stamped body's `incref` there
                // says: the projected value has a second owner.
                switch (takes) {
                    .set => |planned| if (planned.retaining_projections.isSet(stmt_index)) {
                        marks.destroy(&destroyed, assign.target);
                        marks.destroy(&retained, assign.target);
                    },
                    .none, .stamped => {},
                }
            },
            .assign_literal => |assign| {
                marks.trackDef(&has_def, &multi_def, assign.target);
                switch (assign.value) {
                    .static_data => marks.destroy(&foreign_def, assign.target),
                    // Static-backed literals view backing whose count is the
                    // static sentinel, never 1, so they are not unique births
                    // and must never take in-place paths.
                    .str_literal, .bytes_literal => marks.destroy(&foreign_def, assign.target),
                    .i64_literal,
                    .i128_literal,
                    .f64_literal,
                    .f32_literal,
                    .dec_literal,
                    .proc_ref,
                    => marks.noteBirth(&born, assign.target),
                }
            },
            .assign_call => |assign| {
                marks.trackDef(&has_def, &multi_def, assign.target);
                const callee_sig = sigs.get(assign.proc);
                const rows = sigs.retConditionsOf(callee_sig);
                var whole_conditional = false;
                for (rows) |row| whole_conditional = whole_conditional or row.field == arc_sig.RetCondition.whole_value;
                if (callee_sig.ret_unique) {
                    marks.noteBirth(&born, assign.target);
                } else if (!whole_conditional) {
                    marks.destroy(&foreign_def, assign.target);
                }
                const args = store.getLocalSpan(assign.args);
                // The fields of the result a recorded row edge carries.
                var row_fields: u64 = 0;
                // Each row is an edge from the arguments it names to the
                // part of the result it names; an argument outside the
                // refcounted domain leaves that part unborn.
                if (marks.indexOf(assign.target)) |target| for (rows) |row| {
                    const args_start: u32 = @intCast(call_args.items.len);
                    var complete = true;
                    for (0..arc_sig.tracked_param_count) |position| {
                        const param_bit = arc_sig.paramBit(position) orelse unreachable; // the loop bound keeps position below tracked_param_count
                        if ((row.params & param_bit) == 0) continue;
                        const arg_index = if (position < GuardedList.borrowLen(args)) marks.indexOf(GuardedList.at(args, position)) else null;
                        const index = arg_index orelse {
                            complete = false;
                            break;
                        };
                        try call_args.append(allocator, index);
                    }
                    if (!complete) {
                        call_args.shrinkRetainingCapacity(args_start);
                        continue;
                    }
                    try call_edges.append(allocator, .{
                        .target = target,
                        .field = row.field,
                        .args_start = args_start,
                        .args_len = @intCast(call_args.items.len - args_start),
                        .stmt = @intCast(stmt_index),
                    });
                    if (row.field < 64) row_fields |= @as(u64, 1) << @as(u6, @intCast(row.field));
                };
                // The call states every field of its result: those its callee
                // returns unique are born, those a recorded row carries are
                // born under the row's arguments, and every other field is
                // unborn, even when the result is born unique as a whole.
                if (marks.indexOf(assign.target)) |target| {
                    field_def_counts[target] += 1;
                    try call_field_defs.append(allocator, .{
                        .local = target,
                        .mask = callee_sig.ret_unique_fields,
                        .vetoed = ~(callee_sig.ret_unique_fields | row_fields),
                    });
                }
                for (0..GuardedList.borrowLen(args)) |position| {
                    const arg = GuardedList.at(args, position);
                    if (callee_sig.paramMode(position) == .owned) {
                        // The callee receives the argument's single unit;
                        // passing it is one consuming use, exactly like a
                        // consumed low-level argument.
                        try marks.consumeAt(allocator, &consumes, arg, @intCast(stmt_index));
                    } else if ((callee_sig.read_only_params & (arc_sig.paramBit(position) orelse 0)) == 0) {
                        // A borrowed-position argument stays with the
                        // caller while the callee uses it; unless the
                        // callee only reads the position, it may retain a
                        // holder that outlives the call.
                        marks.destroy(&destroyed, arg);
                        if (marks.indexOf(arg)) |source| try shared_results.append(allocator, .{ .source = source, .stmt = @intCast(stmt_index) });
                    }
                }
            },
            .assign_call_erased => |assign_stmt| {
                const assign = store.stmtRow(assign_stmt.data);
                marks.trackDef(&has_def, &multi_def, assign_stmt.target);
                marks.destroy(&foreign_def, assign_stmt.target);
                if (assign.result_reuse) {
                    try marks.consumeAt(allocator, &consumes, LIR.erasedCallOwner(assign), @intCast(stmt_index));
                } else {
                    marks.destroy(&destroyed, assign.closure);
                }
                const args = store.getLocalSpan(assign.args);
                for (0..GuardedList.borrowLen(args)) |index| {
                    const arg = GuardedList.at(args, index);
                    marks.destroy(&destroyed, arg);
                    if (marks.indexOf(arg)) |source| try shared_results.append(allocator, .{ .source = source, .stmt = @intCast(stmt_index) });
                }
            },
            .assign_packed_erased_fn => |assign_stmt| {
                const assign = store.stmtRow(assign_stmt.data);
                marks.trackDef(&has_def, &multi_def, assign_stmt.target);
                marks.noteBirth(&born, assign_stmt.target);
                if (assign.capture.get()) |capture| marks.destroy(&destroyed, capture);
                if (assign.reuse.get()) |reuse| try marks.consumeAt(allocator, &consumes, reuse, @intCast(stmt_index));
            },
            // A capture is a view of the matched string's own allocation.
            // Emission retains the string at the head of the matching arm
            // for the captures that arm binds owned.
            .str_match => |str_match_stmt| {
                const str_match = store.stmtRow(str_match_stmt.data);
                const steps = store.getStrMatchSteps(str_match.steps);
                const retained_here = takes == .stamped and stmtRetains(store, str_match_stmt.on_match, str_match_stmt.source);
                for (0..GuardedList.borrowLen(steps)) |step_index| {
                    const step = GuardedList.at(steps, step_index);
                    switch (step.capture) {
                        .discard => {},
                        .view => |local| {
                            marks.trackDef(&has_def, &multi_def, local);
                            marks.destroy(&foreign_def, local);
                            if (marks.indexOf(str_match_stmt.source)) |source| if (marks.indexOf(local)) |target| {
                                if (source != target) try view_results.append(allocator, .{ .target = target, .source = source, .stmt = @intCast(stmt_index), .retained = retained_here });
                            };
                        },
                    }
                }
            },
            .str_match_set => |str_match_set| {
                const arms = store.getStrMatchArms(str_match_set.arms);
                for (0..GuardedList.borrowLen(arms)) |arm_index| {
                    const arm = GuardedList.at(arms, arm_index);
                    const steps = store.getStrMatchSteps(arm.steps);
                    const retained_here = takes == .stamped and stmtRetains(store, arm.on_match, str_match_set.source);
                    for (0..GuardedList.borrowLen(steps)) |step_index| {
                        const step = GuardedList.at(steps, step_index);
                        switch (step.capture) {
                            .discard => {},
                            .view => |local| {
                                marks.trackDef(&has_def, &multi_def, local);
                                marks.destroy(&foreign_def, local);
                                if (marks.indexOf(str_match_set.source)) |source| if (marks.indexOf(local)) |target| {
                                    if (source != target) try view_results.append(allocator, .{ .target = target, .source = source, .stmt = @intCast(stmt_index), .retained = retained_here });
                                };
                            },
                        }
                    }
                }
            },
            .assign_low_level => |assign| {
                // An operation whose owned result consumes its lender is
                // emitted as that consuming operation when the result is
                // owned and as its borrowing variant otherwise. An emitted
                // body names the operation chosen.
                const consumes_lender = assign.op.arcOwnedResultConsumesLender() and
                    (borrows == null or !borrows.?.borrowed.isSet(@backingInt(assign.target)));
                const views_lender = !consumes_lender and
                    (assign.op.arcBorrowedResultVariant() orelse assign.op).borrowedResult() == .lender_allocation;
                const rc_effect = if (!consume_dead_boxes and assign.op.deadLenderArg() != null)
                    assign.op.arcLiveLenderRcEffect()
                else if (consumes_lender)
                    store.stmtRow(assign.rc_effect)
                else
                    assign.op.arcInferenceRcEffect(store.stmtRow(assign.rc_effect));
                marks.trackDef(&has_def, &multi_def, assign.target);
                const args = store.getLocalSpan(assign.args);
                // An op that neither allocates nor checks and whose result
                // is the one consumed argument's own unit passes that value
                // through unchanged: the result is an alias of the argument.
                // A slicing op also hands the unit on, but as a new outer
                // value that must keep its check.
                const pass_through: ?usize = if (!rc_effect.result_unique and !rc_effect.may_allocate and
                    rc_effect.may_runtime_uniqueness_check_args == 0 and rc_effect.result_shares_args == 0 and
                    @popCount(rc_effect.result_aliases_consumed_args) == 1 and
                    (rc_effect.result_aliases_consumed_args & rc_effect.consume_args) != 0 and
                    @ctz(rc_effect.result_aliases_consumed_args) < GuardedList.borrowLen(args))
                    @ctz(rc_effect.result_aliases_consumed_args)
                else
                    null;
                if (rc_effect.result_unique) {
                    marks.noteBirth(&born, assign.target);
                } else if (pass_through) |position| {
                    try Alias.record(marks, allocator, &alias_defs, &foreign_def, &consumes, assign.target, GuardedList.at(args, position), @intCast(stmt_index));
                } else {
                    marks.destroy(&foreign_def, assign.target);
                }
                for (0..GuardedList.borrowLen(args)) |position| {
                    const arg = GuardedList.at(args, position);
                    if (position >= 64) {
                        marks.destroy(&destroyed, arg);
                        continue;
                    }
                    const bit = @as(u64, 1) << @as(u6, @intCast(position));
                    var read_only = true;
                    if ((rc_effect.consume_args & bit) != 0) {
                        if (pass_through != position) try marks.consumeAt(allocator, &consumes, arg, @intCast(stmt_index));
                        read_only = false;
                        // The unit taken from this argument lives on in a
                        // result that may be the argument's own allocation.
                        if (pass_through != position and !rc_effect.result_unique and
                            (rc_effect.result_aliases_consumed_args & bit) != 0)
                        {
                            if (marks.indexOf(arg)) |source| try shared_results.append(allocator, .{ .source = source, .stmt = @intCast(stmt_index) });
                        }
                    } else if ((rc_effect.result_shares_args & bit) != 0) {
                        // The operation leaves the argument with its owner
                        // and gives the result handles into its allocation.
                        if (marks.indexOf(arg)) |source| try shared_results.append(allocator, .{ .source = source, .stmt = @intCast(stmt_index) });
                    } else if (views_lender and (rc_effect.result_borrows_args & bit) != 0) {
                        if (marks.indexOf(arg)) |source| if (marks.indexOf(assign.target)) |target| {
                            if (source != target) try view_results.append(allocator, .{ .target = target, .source = source, .stmt = @intCast(stmt_index), .retained = false });
                        };
                    }
                    if ((rc_effect.retain_args & bit) != 0) {
                        marks.destroy(&destroyed, arg);
                        read_only = false;
                    }
                    if (read_only) {}
                }
            },
            .assign_list => |assign| {
                marks.trackDef(&has_def, &multi_def, assign.target);
                marks.noteBirth(&born, assign.target);
                const elems = store.getLocalSpan(assign.elems);
                for (0..GuardedList.borrowLen(elems)) |index| {
                    const elem = GuardedList.at(elems, index);
                    marks.destroy(&destroyed, elem);
                }
            },
            .assign_struct => |assign| {
                marks.trackDef(&has_def, &multi_def, assign.target);
                marks.noteBirth(&born, assign.target);
                if (marks.indexOf(assign.target)) |container| field_def_counts[container] += 1;
                const fields = store.getLocalSpan(assign.fields);
                for (0..GuardedList.borrowLen(fields)) |index| {
                    const field = GuardedList.at(fields, index);
                    // Storing into a fresh aggregate is the operand's
                    // consuming use; the field then holds its unit.
                    try marks.consumeAt(allocator, &consumes, field, @intCast(stmt_index));
                    if (index >= 64) continue;
                    if (marks.indexOf(assign.target)) |container| if (marks.indexOf(field)) |source| {
                        try field_stores.append(allocator, .{ .source = source, .container = container, .field = @intCast(index), .stmt = @intCast(stmt_index) });
                    };
                }
            },
            .assign_tag => |assign| {
                marks.trackDef(&has_def, &multi_def, assign.target);
                marks.noteBirth(&born, assign.target);
                // A variant without a refcounted payload has every payload
                // field vacuously unique: a payload read through another
                // variant's view never sees this value, so such a return
                // must not veto the fields the other variants do carry.
                if (marks.indexOf(assign.target)) |container| {
                    field_def_counts[container] += 1;
                    const rc_payload = if (assign.payload) |payload| marks.indexOf(payload) != null else false;
                    if (!rc_payload) try seed_masks.append(allocator, .{ .local = container, .mask = std.math.maxInt(u64) });
                }
                if (assign.payload) |payload| {
                    try marks.consumeAt(allocator, &consumes, payload, @intCast(stmt_index));
                    if (marks.indexOf(assign.target)) |container| if (marks.indexOf(payload)) |source| {
                        // A struct payload keeps its own field places
                        // behind the union; any other payload is the
                        // union's single field.
                        const payload_layout = layouts.getLayout(store.getLocal(payload).layout_idx);
                        if (payload_layout.tag == .struct_) {
                            try mask_aliases.append(allocator, .{ .source = source, .target = container, .stmt = @intCast(stmt_index) });
                        } else {
                            try field_stores.append(allocator, .{ .source = source, .container = container, .field = 0, .stmt = @intCast(stmt_index) });
                        }
                    };
                }
            },
            .store_struct => |assign| {
                const fields = store.getLocalSpan(assign.fields);
                for (0..GuardedList.borrowLen(fields)) |index| {
                    const field = GuardedList.at(fields, index);
                    try marks.consumeAt(allocator, &consumes, field, @intCast(stmt_index));
                }
            },
            .store_tag => |assign| {
                if (assign.payload) |payload| try marks.consumeAt(allocator, &consumes, payload, @intCast(stmt_index));
            },
            .set_local => |assign| {
                switch (assign.mode) {
                    .initialize_join_param => {
                        const target = marks.indexOf(assign.target);
                        const source = marks.indexOf(assign.value);
                        if (target != null and source != null) {
                            if (target.? != source.?) {
                                try join_incoming.append(allocator, .{ .target = target.?, .source = source.? });
                                try join_incoming_stmts.append(allocator, @intCast(stmt_index));
                                try marks.consumeAt(allocator, &consumes, assign.value, @intCast(stmt_index));
                                // The parameter receives the value with its
                                // stored fields; a record handed through a
                                // join keeps its per-field origins.
                                try mask_aliases.append(allocator, .{ .source = source.?, .target = target.?, .stmt = @intCast(stmt_index) });
                            }
                        } else {
                            marks.destroy(&foreign_def, assign.target);
                        }
                    },
                    .replace_existing => {
                        marks.trackDef(&has_def, &multi_def, assign.target);
                        marks.destroy(&foreign_def, assign.target);
                        marks.destroy(&destroyed, assign.target);
                        marks.destroy(&destroyed, assign.value);
                    },
                }
            },
            .incref => |rc| {
                marks.destroy(&destroyed, rc.value);
                marks.destroy(&retained, rc.value);
                if (marks.indexOf(rc.value)) |value| try retains.append(allocator, .{ .index = value, .stmt = @intCast(stmt_index) });
            },
            .join => |join_stmt| {
                const params = store.getLocalSpan(join_stmt.params);
                for (0..GuardedList.borrowLen(params)) |param_index| {
                    const param = GuardedList.at(params, param_index);
                    marks.trackDef(&has_def, &multi_def, param);
                    if (marks.indexOf(param)) |target| {
                        join_targets.set(target);
                        join_decl_counts[target] += 1;
                        field_def_counts[target] += 1;
                    }
                }
            },
            // Returning is the value's consuming use: the unit moves to the
            // caller, which feeds the per-proc unique-return solve.
            .ret => |ret_stmt| {
                try marks.consumeAt(allocator, &consumes, ret_stmt.value, @intCast(stmt_index));
                if (marks.indexOf(ret_stmt.value)) |value| returned.set(value);
            },
            .crash => |crash_stmt| if (crash_stmt.msg.localId()) |message| {
                try marks.consumeAt(allocator, &consumes, message, @intCast(stmt_index));
            },
            // A `dyn` statement reads as its `DynOps.ownership` analogue:
            // a component read as a payload read, `copy` as a pure alias, a
            // construction as a fresh aggregate whose operands lose their
            // uniqueness (its opaque contents are never taken back), and an
            // erased call as a foreign boundary.
            .dyn => |dyn_stmt| {
                const op = store.stmtRow(dyn_stmt.data);
                if (dyn_stmt.target) |target| marks.trackDef(&has_def, &multi_def, target);
                switch (DynOps.ownership(op)) {
                    .none => {},
                    .borrow_component, .borrow_operands => marks.destroy(&foreign_def, dyn_stmt.target.?),
                    .alias => |source| {
                        const target = dyn_stmt.target.?;
                        const is_view = borrows != null and borrows.?.borrowed.isSet(@backingInt(target));
                        if (is_view) {
                            marks.destroy(&foreign_def, target);
                            if (marks.indexOf(target)) |target_index| if (marks.indexOf(source)) |source_index| {
                                if (source_index != target_index) {
                                    view_source[target_index] = .some(source_index);
                                    try view_defs.append(allocator, .{ .target = target_index, .source = source_index, .stmt = @intCast(stmt_index) });
                                }
                            };
                        } else {
                            try Alias.record(marks, allocator, &alias_defs, &foreign_def, &consumes, target, source, @intCast(stmt_index));
                        }
                    },
                    .construct => {
                        marks.noteBirth(&born, dyn_stmt.target.?);
                        const Destroy = struct {
                            marks: @TypeOf(marks),
                            destroyed: *std.bit_set.DynamicBitSetUnmanaged,

                            fn visit(self: *const @This(), value: LIR.LocalId) error{}!void {
                                self.marks.destroy(self.destroyed, value);
                            }
                        };
                        const destroy: Destroy = .{ .marks = marks, .destroyed = &destroyed };
                        DynOps.Operands.of(op).each(store, &destroy, Destroy.visit) catch |err| switch (err) {};
                    },
                    .call_erased => {
                        const call = op.call_erased;
                        marks.destroy(&foreign_def, dyn_stmt.target.?);
                        marks.destroy(&destroyed, call.closure);
                        if (call.args) |args| marks.destroy(&destroyed, args);
                    },
                }
            },
            .debug => {},
            // The failure report is the message's consuming use.
            .expect_err => |expect_err_stmt| try marks.consumeAt(allocator, &consumes, expect_err_stmt.message, @intCast(stmt_index)),
            .expect => {},
            .init_uninitialized => {},
            .switch_stmt => {},
            .switch_initialized_payload => {},
            .decref_if_initialized => {},
            .decref, .free, .jump, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    // A call's unconditionally unique fields feed its result's fields.
    for (call_field_defs.items) |def| {
        if (def.mask != 0) try seed_masks.append(allocator, .{ .local = def.local, .mask = def.mask });
    }
    // Among several definitions, a field is unique only if whichever
    // definition ran made it so: a call vetoes the fields it does not state,
    // and a definition that states no field vetoes them all. A veto matters
    // only where another definition feeds the fields; without one they stay
    // unborn regardless.
    var field_fed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer field_fed.deinit(allocator);
    for (field_stores.items) |edge| field_fed.set(edge.container);
    for (mask_aliases.items) |edge| field_fed.set(edge.target);
    for (seed_masks.items) |seed| field_fed.set(seed.local);
    for (call_edges.items) |edge| field_fed.set(edge.target);
    for (call_field_defs.items) |def| {
        if (multi_def.isSet(def.local) and field_fed.isSet(def.local)) {
            try seed_masks.append(allocator, .{ .local = def.local, .mask = 0, .vetoed = def.vetoed });
        }
    }
    var multi_def_iter = multi_def.iterator(.{});
    while (multi_def_iter.next()) |index| {
        if (field_fed.isSet(index) and field_def_counts[index] < def_counts[index]) {
            try seed_masks.append(allocator, .{ .local = @intCast(index), .mask = 0, .vetoed = std.math.maxInt(u64) });
        }
    }

    // A view that some statement consumes is retained there and hands the
    // retained unit on, as a returned borrowed alias does; it follows the
    // alias rule, taking its source's unit at the definition when that is
    // the source's last use. A view that is only read stays a read. A
    // promoted view's definition consumes its own source, so a view whose
    // only consumer is another view is promoted in turn: the chain's unit
    // moves link by link to the consuming occurrence.
    var consumed_views = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer consumed_views.deinit(allocator);
    var promoted_views = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer promoted_views.deinit(allocator);
    var consumes_scanned: usize = 0;
    while (consumes_scanned < consumes.items.len) {
        for (consumes.items[consumes_scanned..]) |consume| {
            if (view_source[consume.index] != .none) consumed_views.set(consume.index);
        }
        consumes_scanned = consumes.items.len;
        for (view_defs.items) |def| {
            if (!consumed_views.isSet(def.target) or promoted_views.isSet(def.target)) continue;
            promoted_views.set(def.target);
            view_source[def.target] = .none;
            foreign_def.unset(def.target);
            try consumes.append(allocator, .{ .index = def.source, .stmt = def.stmt });
            try alias_defs.append(allocator, .{ .target = def.target, .source = def.source, .stmt = def.stmt });
        }
    }

    // An alias assigned into a join result cell is one of the cell's
    // incoming edges, alongside its explicit initializations; any other
    // alias target inherits from a single source, and distinct alias
    // definitions binding different sources never inherit. Several
    // definitions aliasing one source bind the same value whichever runs --
    // emission unshares a statement suffix that several paths reach into one
    // copy per path -- so each is its own transfer edge from that source.
    // A returned local bound more than once is the result cell of the
    // conditional whose arms each assign it and return it, exactly as a join
    // result cell is the parameter its arms assign before jumping.
    returned.setIntersection(multi_def);
    join_targets.setUnion(returned);

    const cell_edge_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(cell_edge_counts);
    @memset(cell_edge_counts, 0);
    const same_source_alias_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(same_source_alias_counts);
    @memset(same_source_alias_counts, 0);
    var repeated_alias_edges = std.ArrayList(AliasDef).empty;
    defer repeated_alias_edges.deinit(allocator);
    for (alias_defs.items) |def| {
        if (join_targets.isSet(def.target)) {
            try join_incoming.append(allocator, .{ .target = def.target, .source = def.source });
            try join_incoming_stmts.append(allocator, def.stmt);
            cell_edge_counts[def.target] += 1;
            continue;
        }
        if (alias_source[def.target] == .none) {
            alias_source[def.target] = .some(def.source);
            alias_stmt.set(def.target, def.stmt);
            try alias_targets.append(allocator, def.target);
            same_source_alias_counts[def.target] = 1;
        } else if (alias_source[def.target] != OptionalU32.some(def.source)) {
            foreign_def.set(def.target);
        } else {
            same_source_alias_counts[def.target] += 1;
            try repeated_alias_edges.append(allocator, def);
        }
    }
    // A local with several definitions keeps a tracked origin only when
    // every definition is a birth or, for a join result cell, an incoming
    // edge (the joins declaring the cell counted as well): whichever ran,
    // the cell's value is accounted for. Any other definition among
    // several leaves the origin untracked. A field take assigned into a cell
    // is one of its incoming edges, carrying the container's stored unit
    // exactly as an alias carries its source's; a take the use order later
    // rejects leaves the cell's definition foreign.
    for (field_reads.items) |read| {
        if (read.take and join_targets.isSet(read.target)) cell_edge_counts[read.target] += 1;
    }
    var multi_ok = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer multi_ok.deinit(allocator);
    var multi_ok_iter = multi_def.iterator(.{});
    while (multi_ok_iter.next()) |index| {
        if (birth_counts[index] + join_decl_counts[index] + cell_edge_counts[index] == def_counts[index] or
            same_source_alias_counts[index] == def_counts[index])
        {
            multi_ok.set(index);
        }
    }

    // A read-only view's holder-adding occurrences belong to the value it
    // views.
    for (consumes.items) |*consume| {
        var root = consume.index;
        var steps: usize = 0;
        while (view_source[root].get()) |source| : (steps += 1) {
            root = source;
            if (steps > local_count) solveInvariant("ARC uniqueness view chain contained a cycle");
        }
        consume.index = root;
    }
    for (0..local_count) |index| {
        if (view_source[index] == .none or !destroyed.isSet(index)) continue;
        var root: u32 = @intCast(index);
        var steps: usize = 0;
        while (view_source[root].get()) |source| : (steps += 1) {
            root = source;
            if (steps > local_count) solveInvariant("ARC uniqueness view chain contained a cycle");
        }
        destroyed.set(root);
    }

    // born_unique: every definition is a birth or a settled pure alias, and
    // no foreign definition. unique: born unique with no holder-adding
    // occurrence anywhere.
    var foreign_iter = foreign_def.iterator(.{});
    while (foreign_iter.next()) |index| born.unset(index);

    var multi_iter = multi_def.iterator(.{});
    while (multi_iter.next()) |index| {
        if (!multi_ok.isSet(index)) born.unset(index);
    }

    // An alias target's origin derives from its source, so a birth bit set
    // by another of its definitions must not stand on its own (the alias
    // definition may bind a non-unique value); and a multi-bound alias
    // target inherits only when every definition aliases its one source.
    for (alias_targets.items) |target| {
        born.unset(target);
        if (multi_def.isSet(target) and !multi_ok.isSet(target)) destroyed.set(target);
    }

    // Dense index back to the local it names, for the ordered-use queries.
    const index_to_local = try allocator.alloc(u32, local_count);
    defer allocator.free(index_to_local);
    if (proc_domain) |domain| {
        if (domain.locals) |locals| {
            @memcpy(index_to_local, locals);
        } else {
            for (0..domain.local_to_dense.len()) |raw| {
                if (domain.local_to_dense.get(raw)) |dense| index_to_local[@backingInt(dense)] = @intCast(raw);
            }
        }
    } else {
        for (index_to_local, 0..) |*slot, raw| slot.* = @intCast(raw);
    }

    var owned_order: ?UseOrder = null;
    defer if (owned_order) |*order| order.deinit();
    const order = if (workspace) |cached| &cached.order else blk: {
        if (exact_stmts) |stmts| {
            const lists = [_][]const LIR.CFStmtId{stmts};
            owned_order = if (order_scratch) |scratch|
                try UseOrder.initInScratch(allocator, store, &lists, scratch)
            else
                try UseOrder.init(allocator, store, &lists);
            break :blk &owned_order.?;
        }
        owned_order = try UseOrder.initFromStore(allocator, store, only_proc);
        break :blk &owned_order.?;
    };
    var places = try OwnershipPlaces.init(allocator, borrows, marks, index_to_local);
    defer places.deinit(allocator);
    {
        var checks = std.ArrayList(EdgeCheck).empty;
        defer checks.deinit(allocator);
        for (alias_targets.items) |target| {
            try places.appendEdgeChecks(allocator, &checks, index_to_local, alias_source[target].get().?, alias_stmt.get(target), target);
        }
        for (repeated_alias_edges.items) |def| {
            try places.appendEdgeChecks(allocator, &checks, index_to_local, def.source, def.stmt, def.target);
        }
        for (join_incoming.items, join_incoming_stmts.items) |incoming, stmt| {
            try places.appendEdgeChecks(allocator, &checks, index_to_local, incoming.source, stmt, incoming.target);
        }
        // A rejected edge leaves the target holding a retained reference to
        // the source's allocation, so the source (through any view chain,
        // its viewed root) gains a second holder as well.
        try settleEdgeChecks(order, checks.items, struct {
            foreign: *std.bit_set.DynamicBitSetUnmanaged,
            destroyed: *std.bit_set.DynamicBitSetUnmanaged,
            view_source: []const OptionalU32,
            fn dead(ctx: @This(), target: u32, origin: u32) void {
                ctx.foreign.set(target);
                var root = origin;
                var steps: usize = 0;
                while (ctx.view_source[root].get()) |source| : (steps += 1) {
                    root = source;
                    if (steps > ctx.view_source.len) solveInvariant("ARC uniqueness view chain contained a cycle");
                }
                ctx.destroyed.set(root);
            }
        }{ .foreign = &foreign_def, .destroyed = &destroyed, .view_source = view_source });
    }
    // A result that holds its argument's allocation without being a pure
    // alias of it is a second holder of that allocation from the statement
    // that binds it. A consuming slice keeps the unit it took; where the
    // argument is used again, emission retained the argument for the
    // operation. A sharing result holds the counts its operation added. A
    // callee that does not only read a borrowed argument may keep a holder
    // of it past the call. A borrowed view of the lender's own allocation
    // is one once it holds a unit of its own: an owned view is retained
    // where it is bound, and a borrowed one where a statement consumes it or
    // adds a holder to it. An emitted body states each of these as an
    // `incref` of the view, of a value aliasing it, or of the matched string
    // at the head of the arm that binds a capture.
    //
    // The holder shares the allocation with every value that names it: the
    // argument, the value the argument views or aliases, and the lender a
    // borrowed view was cut from, link by link. Each of those used again
    // after the holder is bound loses its uniqueness.
    var held_by_result = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    errdefer held_by_result.deinit(allocator);
    var shared_with_result = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    errdefer shared_with_result.deinit(allocator);
    var consumed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    errdefer consumed.deinit(allocator);
    for (consumes.items) |consume| consumed.set(consume.index);
    // Locals holding a unit an emitted `incref` added: the retained local
    // and each value it aliases, link by link.
    var retained_units = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
    defer retained_units.deinit(allocator);
    if (borrows == null and takes == .stamped) {
        // An `incref` of an alias retains the value the alias names, so the
        // statement is recorded for each link too.
        const emitted = retains.items.len;
        for (0..emitted) |retain_index| {
            const retain = retains.items[retain_index];
            var cursor: u32 = retain.index;
            var steps: usize = 0;
            while (true) : (steps += 1) {
                retained_units.set(cursor);
                if (cursor != retain.index) try retains.append(allocator, .{ .index = cursor, .stmt = retain.stmt });
                if (same_source_alias_counts[cursor] != def_counts[cursor]) break;
                cursor = alias_source[cursor].get() orelse break;
                if (steps > local_count) solveInvariant("ARC uniqueness alias chain contained a cycle");
            }
        }
    }
    // A read that leaves the field in its container and holds a unit of its
    // own is a second holder of the field's allocation: an owned read is
    // retained where it is bound, and a borrowed one where a statement
    // consumes it or another occurrence adds a holder. An emitted body
    // states each as an `incref` of the read or of a value aliasing it.
    var kept_reads = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, field_reads.items.len);
    defer kept_reads.deinit(allocator);
    for (field_reads.items, 0..) |read, read_index| {
        if (read.take) continue;
        const holds_unit = if (borrows) |facts|
            !facts.borrowed.isSet(index_to_local[read.target]) or consumed.isSet(read.target) or destroyed.isSet(read.target)
        else switch (takes) {
            .stamped => retained_units.isSet(read.target),
            .none, .set => true,
        };
        if (holds_unit) kept_reads.set(read_index);
    }
    // A view of a payload that stays in its union is such a holder of the
    // whole payload when it holds a unit of its own.
    const emitted_retains = retains.items.len;
    for (payload_views.items) |view| {
        const holds_unit = if (borrows) |facts|
            !facts.borrowed.isSet(index_to_local[view.target]) or consumed.isSet(view.target) or destroyed.isSet(view.target)
        else switch (takes) {
            .stamped => retained_units.isSet(view.target),
            .none, .set => true,
        };
        if (holds_unit) try retains.append(allocator, .{ .index = view.target, .stmt = view.stmt });
    }
    const kept_views = retains.items[emitted_retains..];
    if (shared_results.items.len != 0 or view_results.items.len != 0 or kept_reads.count() != 0 or kept_views.len != 0) {
        var view_units = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer view_units.deinit(allocator);
        if (borrows) |facts| {
            view_units.setUnion(destroyed);
            view_units.setUnion(consumed);
            for (view_results.items) |view| {
                if (!facts.borrowed.isSet(index_to_local[view.target])) view_units.set(view.target);
            }
        } else switch (takes) {
            .stamped => view_units.setUnion(retained_units),
            .none, .set => for (view_results.items) |view| view_units.set(view.target),
        }

        const view_keys = try allocator.alloc(u32, view_results.items.len);
        defer allocator.free(view_keys);
        for (view_results.items, 0..) |view, index| view_keys[index] = view.target;
        var lender_rows = try EdgeRows.build(allocator, local_count, view_keys);
        defer lender_rows.deinit(allocator);
        const view_def_keys = try allocator.alloc(u32, view_defs.items.len);
        defer allocator.free(view_def_keys);
        for (view_defs.items, 0..) |def, index| view_def_keys[index] = def.target;
        var view_def_rows = try EdgeRows.build(allocator, local_count, view_def_keys);
        defer view_def_rows.deinit(allocator);

        const HolderCheck = struct { local: u32, stmt: u32 };
        var checks = std.ArrayList(HolderCheck).empty;
        defer checks.deinit(allocator);
        var reached = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer reached.deinit(allocator);
        var frontier = std.ArrayList(u32).empty;
        defer frontier.deinit(allocator);
        var reached_list = std.ArrayList(u32).empty;
        defer reached_list.deinit(allocator);

        const holder_count = shared_results.items.len + view_results.items.len;
        for (0..holder_count) |holder_index| {
            const holder: struct { source: u32, stmt: u32 } = if (holder_index < shared_results.items.len) blk: {
                const shared = shared_results.items[holder_index];
                break :blk .{ .source = shared.source, .stmt = shared.stmt };
            } else blk: {
                const view = view_results.items[holder_index - shared_results.items.len];
                if (!view.retained and !view_units.isSet(view.target)) continue;
                break :blk .{ .source = view.source, .stmt = view.stmt };
            };
            reached_list.clearRetainingCapacity();
            reached.set(holder.source);
            try reached_list.append(allocator, holder.source);
            try frontier.append(allocator, holder.source);
            while (frontier.pop()) |local| {
                try checks.append(allocator, .{ .local = local, .stmt = holder.stmt });
                if (same_source_alias_counts[local] == def_counts[local]) if (alias_source[local].get()) |parent| {
                    if (!reached.isSet(parent)) {
                        reached.set(parent);
                        try reached_list.append(allocator, parent);
                        try frontier.append(allocator, parent);
                    }
                };
                // A view bound on several paths names whichever source its
                // path bound.
                if (view_source[local] != .none) for (view_def_rows.row(local)) |def_index| {
                    const parent = view_defs.items[def_index].source;
                    if (reached.isSet(parent)) continue;
                    reached.set(parent);
                    try reached_list.append(allocator, parent);
                    try frontier.append(allocator, parent);
                };
                for (lender_rows.row(local)) |view_index| {
                    const parent = view_results.items[view_index].source;
                    if (reached.isSet(parent)) continue;
                    reached.set(parent);
                    try reached_list.append(allocator, parent);
                    try frontier.append(allocator, parent);
                }
            }
            for (reached_list.items) |local| {
                reached.unset(local);
                shared_with_result.set(local);
            }
        }

        // The holder also holds part of what every local feeding those
        // values stores: each source a view or alias may name, each value
        // a join parameter receives, the container a value was read out of
        // without taking it, and every local that container's fields come
        // from. A kept read is such a holder of part of its container, and
        // a kept view of a payload is one of the whole payload. Such a local
        // keeps its own origin and its other fields; it is no longer only
        // read.
        {
            var kept_iter = kept_reads.iterator(.{});
            while (kept_iter.next()) |read_index| shared_with_result.set(field_reads.items[read_index].container);
            for (kept_views) |view| shared_with_result.set(view.index);
            var shared_iter = shared_with_result.iterator(.{});
            while (shared_iter.next()) |index| try frontier.append(allocator, @intCast(index));
        }
        if (frontier.items.len != 0) {
            const keys = try allocator.alloc(u32, @max(field_reads.items.len, mask_aliases.items.len));
            defer allocator.free(keys);
            for (field_reads.items, 0..) |read, index| keys[index] = read.target;
            var read_containers = try EdgeRows.build(allocator, local_count, keys[0..field_reads.items.len]);
            defer read_containers.deinit(allocator);
            for (mask_aliases.items, 0..) |edge, index| keys[index] = edge.target;
            var mask_sources = try EdgeRows.build(allocator, local_count, keys[0..mask_aliases.items.len]);
            defer mask_sources.deinit(allocator);
            while (frontier.pop()) |local| {
                if (alias_source[local].get()) |parent| {
                    if (!shared_with_result.isSet(parent)) {
                        shared_with_result.set(parent);
                        try frontier.append(allocator, parent);
                    }
                }
                for (view_def_rows.row(local)) |def_index| {
                    const parent = view_defs.items[def_index].source;
                    if (shared_with_result.isSet(parent)) continue;
                    shared_with_result.set(parent);
                    try frontier.append(allocator, parent);
                }
                for (read_containers.row(local)) |read_index| {
                    const read = field_reads.items[read_index];
                    if (read.take or shared_with_result.isSet(read.container)) continue;
                    shared_with_result.set(read.container);
                    try frontier.append(allocator, read.container);
                }
                for (mask_sources.row(local)) |edge_index| {
                    const parent = mask_aliases.items[edge_index].source;
                    if (shared_with_result.isSet(parent)) continue;
                    shared_with_result.set(parent);
                    try frontier.append(allocator, parent);
                }
            }
        }

        std.mem.sort(HolderCheck, checks.items, {}, struct {
            fn lessThan(_: void, a: HolderCheck, b: HolderCheck) bool {
                return a.local < b.local;
            }
        }.lessThan);
        const check_indices = try allocator.alloc(u32, checks.items.len);
        defer allocator.free(check_indices);
        const check_stmts = try allocator.alloc(u32, checks.items.len);
        defer allocator.free(check_stmts);
        const check_used = try allocator.alloc(bool, checks.items.len);
        defer allocator.free(check_used);
        for (checks.items, check_indices, check_stmts) |check, *index, *stmt| {
            index.* = check.local;
            stmt.* = check.stmt;
        }
        try places.batchUsedAfter(allocator, order, index_to_local, check_indices, check_stmts, check_used);
        for (checks.items, check_used) |check, used| {
            if (!used or held_by_result.isSet(check.local)) continue;
            destroyed.set(check.local);
            held_by_result.set(check.local);
        }
    }
    if (workspace) |cached| {
        try cached.consumption.apply(cached.allocator, order, consumes.items, index_to_local, &destroyed);
    } else {
        try destroyOrderedConsumes(allocator, order, consumes.items, index_to_local, &destroyed);
    }

    // A stored field holds the source's unit only when the store is the
    // source's last use.
    var live_stores = std.ArrayList(FieldStoreEdge).empty;
    defer live_stores.deinit(allocator);
    std.mem.sort(FieldStoreEdge, field_stores.items, {}, struct {
        fn lessThan(_: void, a: FieldStoreEdge, b: FieldStoreEdge) bool {
            return a.source < b.source;
        }
    }.lessThan);
    // A call carries an argument's unit into the callee only when the call
    // is the argument's last use; otherwise the callee holds a retained
    // copy and the row's part of the result has a second holder.
    var live_calls = std.ArrayList(CallEdge).empty;
    defer live_calls.deinit(allocator);
    {
        var call_arg_count: usize = 0;
        for (call_edges.items) |edge| call_arg_count += edge.args_len;
        const total_queries = field_stores.items.len + call_arg_count;
        const q_indices = try allocator.alloc(u32, total_queries);
        defer allocator.free(q_indices);
        const q_stmts = try allocator.alloc(u32, total_queries);
        defer allocator.free(q_stmts);
        const q_used = try allocator.alloc(bool, total_queries);
        defer allocator.free(q_used);
        for (field_stores.items, 0..) |edge, i| {
            q_indices[i] = edge.source;
            q_stmts[i] = edge.stmt;
        }
        var write_pos = field_stores.items.len;
        for (call_edges.items) |edge| {
            for (call_args.items[edge.args_start..][0..edge.args_len]) |arg| {
                q_indices[write_pos] = arg;
                q_stmts[write_pos] = edge.stmt;
                write_pos += 1;
            }
        }
        try places.batchUsedAfter(allocator, order, index_to_local, q_indices, q_stmts, q_used);
        for (field_stores.items, q_used[0..field_stores.items.len]) |edge, used| {
            if (!used) try live_stores.append(allocator, edge);
        }
        var read_pos = field_stores.items.len;
        for (call_edges.items) |edge| {
            var live = true;
            for (0..edge.args_len) |j| {
                if (q_used[read_pos + j]) live = false;
            }
            read_pos += edge.args_len;
            if (live) try live_calls.append(allocator, edge);
        }
    }
    // A take inherits the field's uniqueness unless a copy of the
    // container or of the field, holding its own unit, can reach it: a
    // consuming use of the container (which retains every field the
    // container keeps using), or another read of the same field that was
    // kept or whose allocation a result holds. The other read may go through
    // any container that can name the same stored fields.
    var eligible_reads = std.ArrayList(FieldReadEdge).empty;
    defer eligible_reads.deinit(allocator);
    if (field_reads.items.len != 0) {
        const consume_keys = try allocator.alloc(u32, consumes.items.len);
        defer allocator.free(consume_keys);
        for (consumes.items, 0..) |consume, index| consume_keys[index] = consume.index;
        var consume_rows = try EdgeRows.build(allocator, local_count, consume_keys);
        defer consume_rows.deinit(allocator);
        const read_keys = try allocator.alloc(u32, field_reads.items.len);
        defer allocator.free(read_keys);
        for (field_reads.items, 0..) |read, index| read_keys[index] = read.container;
        var read_rows = try EdgeRows.build(allocator, local_count, read_keys);
        defer read_rows.deinit(allocator);
        var killed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, field_reads.items.len);
        defer killed.deinit(allocator);
        for (field_reads.items, 0..) |read, read_index| {
            if (!read.take and shared_with_result.isSet(read.target)) kept_reads.set(read_index);
        }
        var sources = std.ArrayList(u32).empty;
        defer sources.deinit(allocator);
        // One walk per container from its consumes, and one per field from
        // the field's retained reads, stamps everything they reach.
        for (0..local_count) |container_index| {
            const reads = read_rows.row(@intCast(container_index));
            var any_take = false;
            for (reads) |read_index| any_take = any_take or field_reads.items[read_index].moves();
            if (!any_take) continue;
            const container: LIR.LocalId = @fromBackingInt(@intCast(index_to_local[container_index]));
            // Marks: the container's takes. A consume of the container
            // from which a take follows kills the container's takes.
            sources.clearRetainingCapacity();
            for (reads) |read_index| if (field_reads.items[read_index].moves()) try sources.append(allocator, field_reads.items[read_index].stmt);
            try order.markHeldAmong(container, sources.items);
            var container_killed = false;
            for (consume_rows.row(@intCast(container_index))) |consume_index| {
                if (order.after(consumes.items[consume_index].stmt, container)) {
                    container_killed = true;
                    break;
                }
            }
            if (container_killed) {
                for (reads) |read_index| if (field_reads.items[read_index].moves()) killed.set(read_index);
                continue;
            }
            // Per field: a retained read of the field from which a take of
            // that field follows kills the field's takes.
            for (reads) |take_index| {
                const take = field_reads.items[take_index];
                if (!take.moves() or killed.isSet(take_index)) continue;
                sources.clearRetainingCapacity();
                for (reads) |read_index| {
                    const read = field_reads.items[read_index];
                    if (read.moves() and read.field == take.field) try sources.append(allocator, read.stmt);
                }
                try order.markHeldAmong(container, sources.items);
                var field_killed = false;
                for (reads) |other_index| {
                    const other = field_reads.items[other_index];
                    if (other.field != take.field or !kept_reads.isSet(other_index)) continue;
                    if (order.after(other.stmt, container)) {
                        field_killed = true;
                        break;
                    }
                }
                if (field_killed) {
                    for (reads) |read_index| {
                        const read = field_reads.items[read_index];
                        if (read.moves() and read.field == take.field) killed.set(read_index);
                    }
                }
            }
        }
        try killTakesHeldThroughOtherContainers(allocator, order, &places, index_to_local, field_reads.items, read_rows, consumes.items, retains.items, takes == .stamped, mask_aliases.items, &kept_reads, &killed);
        // Takes into one join result cell stand or fall together: a cell
        // with any rejected take keeps that definition foreign.
        var rejected_cells = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer rejected_cells.deinit(allocator);
        for (field_reads.items, 0..) |read, index| {
            if (!read.take or !join_targets.isSet(read.target)) continue;
            if (killed.isSet(index) or read.field >= 64) rejected_cells.set(read.target);
        }
        for (field_reads.items, 0..) |read, index| {
            if (!read.take or killed.isSet(index) or read.field >= 64) continue;
            if (join_targets.isSet(read.target)) {
                if (rejected_cells.isSet(read.target)) continue;
            } else if (multi_def.isSet(read.target)) continue;
            foreign_def.unset(read.target);
            try eligible_reads.append(allocator, read);
        }
    }

    const field_masks = try allocator.alloc(u64, local_count);
    errdefer allocator.free(field_masks);
    const dead_masks = try allocator.alloc(u64, local_count);
    defer allocator.free(dead_masks);
    var field_conds = FieldConds{ .base = try allocator.alloc(OptionalU32, local_count), .conds = &.{} };
    errdefer field_conds.deinit(allocator);
    @memset(field_conds.base, .none);
    try settleUniqueOrigins(
        allocator,
        &born,
        conds,
        &foreign_def,
        &multi_def,
        &multi_ok,
        &destroyed,
        alias_source,
        alias_targets.items,
        join_incoming.items,
        .{
            .stores = live_stores.items,
            .aliases = mask_aliases.items,
            .reads = eligible_reads.items,
            .seeds = seed_masks.items,
            .calls = live_calls.items,
            .call_args = call_args.items,
        },
        field_masks,
        dead_masks,
        &field_conds,
    );
    for (field_masks, dead_masks) |*mask, dead| mask.* &= ~dead;

    // unique: born under no condition, with no holder-adding occurrence.
    var unique = try born.clone(allocator);
    errdefer unique.deinit(allocator);
    var destroyed_iter = destroyed.iterator(.{});
    while (destroyed_iter.next()) |index| unique.unset(index);
    var born_iter = born.iterator(.{});
    while (born_iter.next()) |index| {
        if (conds[index] != 0) unique.unset(index);
    }

    // The value a check that only reads `local` reads: the one source that
    // every definition binding it aliases or views. Emission unshares a
    // suffix that several paths reach into one copy per path, so one view of
    // the source can be bound by several definitions.
    const same_source_view_counts = try allocator.alloc(u32, local_count);
    defer allocator.free(same_source_view_counts);
    @memset(same_source_view_counts, 0);
    for (view_defs.items) |def| {
        if (view_source[def.target] == OptionalU32.some(def.source)) same_source_view_counts[def.target] += 1;
    }
    const read_source = try allocator.alloc(OptionalU32, local_count);
    for (read_source, 0..) |*slot, index| {
        slot.* = if (view_source[index] != .none and same_source_view_counts[index] == def_counts[index])
            view_source[index]
        else if (alias_source[index] != .none and same_source_alias_counts[index] == def_counts[index])
            alias_source[index]
        else
            .none;
    }

    const result = Uniqueness{
        .read_source = read_source,
        .born_unique = born,
        .unique = unique,
        .destroyed = destroyed,
        .field_masks = field_masks,
        .conds = conds,
        .field_conds = field_conds,
        .consumed = consumed,
        .held_by_result = held_by_result,
        .shared_with_result = shared_with_result,
    };
    return result;
}

/// Containers joined by `MaskAliasEdge`s view one set of stored fields: an
/// edge's target stores what its source stores. A kept read of a field
/// through one container is a second holder of what a take of that field
/// through another yields when both hold the same stored value. A second
/// unit of the whole value is a second holder of every field: a consuming
/// use of a container, which retains the value while it stays in use, and a
/// retained container, such as a view of a payload whose union stays in use.
/// The definition an edge names is a consuming use of its source that hands
/// the source's fields to the target, so it adds a unit only when the source,
/// or a value the source lends, is used again afterwards. An emitted body
/// states that as an `incref` (`stamped`); before emission the later use of
/// a member of the source's ownership place says it.
///
/// The value a container holds where one of those statements runs can be
/// held, at that statement, only by a container it shares stored fields
/// with: one its fields come from, or one those flow into. From there the
/// value moves on only through an edge whose statement reads a holder before
/// that holder is defined again. The search follows the value from holder to
/// holder this way, into a join's body when the holder is a parameter the
/// join declares, and rejects a take that reads a holder before that holder
/// is defined again. The caller orders a take against the reads and
/// consuming uses of its own container.
fn killTakesHeldThroughOtherContainers(
    allocator: Allocator,
    order: *UseOrder,
    places: *const OwnershipPlaces,
    index_to_local: []const u32,
    reads: []const FieldReadEdge,
    read_rows: EdgeRows,
    consumes: []const ConsumeAt,
    retains: []const ConsumeAt,
    stamped: bool,
    aliases: []const MaskAliasEdge,
    kept_reads: *const std.bit_set.DynamicBitSetUnmanaged,
    killed: *std.bit_set.DynamicBitSetUnmanaged,
) SolveError!void {
    if (aliases.len == 0) return;
    const local_count = index_to_local.len;

    // Containers connected by edges in either direction, and per group the
    // fields something takes and the fields something keeps. Only a group
    // with a taken field that is kept, or with a take and a consuming use,
    // can hold a take to reject.
    const group = try allocator.alloc(u32, local_count);
    defer allocator.free(group);
    for (group, 0..) |*slot, index| slot.* = @intCast(index);
    const Groups = struct {
        fn find(parents: []u32, start: u32) u32 {
            var cursor = start;
            while (parents[cursor] != cursor) {
                parents[cursor] = parents[parents[cursor]];
                cursor = parents[cursor];
            }
            return cursor;
        }
    };
    for (aliases) |edge| {
        const source = Groups.find(group, edge.source);
        const target = Groups.find(group, edge.target);
        if (source != target) group[@max(source, target)] = @min(source, target);
    }
    // Edges ordered by statement, to find the edges one statement makes.
    const by_stmt = try allocator.alloc(u32, aliases.len);
    defer allocator.free(by_stmt);
    for (by_stmt, 0..) |*slot, index| slot.* = @intCast(index);
    std.mem.sortUnstable(u32, by_stmt, aliases, struct {
        fn lessThan(edges: []const MaskAliasEdge, a: u32, b: u32) bool {
            return edges[a].stmt < edges[b].stmt;
        }
    }.lessThan);
    const taken = try allocator.alloc(u64, local_count);
    defer allocator.free(taken);
    @memset(taken, 0);
    for (reads, 0..) |read, read_index| {
        if (!read.take or read.field >= 64 or killed.isSet(read_index)) continue;
        taken[Groups.find(group, read.container)] |= @as(u64, 1) << @as(u6, @intCast(read.field));
    }

    const Holder = struct {
        container: u32,
        /// The container holds the value once this statement has run.
        stmt: u32,
        fields: u64,
    };
    const Seed = struct { container: u32, stmt: u32, fields: u64 };
    const EdgeStmt = struct {
        edges: []const MaskAliasEdge,
        stmt: u32,

        fn compare(self: @This(), edge_index: u32) std.math.Order {
            return std.math.order(self.stmt, self.edges[edge_index].stmt);
        }
    };
    var seeds = std.ArrayList(Seed).empty;
    defer seeds.deinit(allocator);
    for (reads, 0..) |read, read_index| {
        if (read.take or read.field >= 64 or !kept_reads.isSet(read_index)) continue;
        const fields = taken[Groups.find(group, read.container)] & (@as(u64, 1) << @as(u6, @intCast(read.field)));
        if (fields != 0) try seeds.append(allocator, .{ .container = read.container, .stmt = read.stmt, .fields = fields });
    }
    for (consumes) |consume| {
        const fields = taken[Groups.find(group, consume.index)];
        if (fields == 0) continue;
        const first_edge = std.sort.lowerBound(u32, by_stmt, EdgeStmt{ .edges = aliases, .stmt = consume.stmt }, EdgeStmt.compare);
        var edge_end = first_edge;
        while (edge_end < by_stmt.len and aliases[by_stmt[edge_end]].stmt == consume.stmt) edge_end += 1;
        const stmt_edges = by_stmt[first_edge..edge_end];
        if (stmt_edges.len != 0) {
            if (stamped) continue;
            // The source keeps a unit while the value of any member of
            // its ownership place other than the edge's own target is read
            // afterwards, in a later round of a loop that leaves the member
            // in place too.
            var single: [1]u32 = undefined;
            const kept = for (places.membersOf(consume.index, &single)) |member| {
                const is_target = for (stmt_edges) |edge_index| {
                    if (aliases[edge_index].source == consume.index and aliases[edge_index].target == member) break true;
                } else false;
                if (is_target) continue;
                if (try order.valueUsedAfter(consume.stmt, @fromBackingInt(@intCast(index_to_local[member])))) break true;
            } else false;
            if (!kept) continue;
        }
        try seeds.append(allocator, .{ .container = consume.index, .stmt = consume.stmt, .fields = fields });
    }
    for (retains) |retain| {
        const fields = taken[Groups.find(group, retain.index)];
        if (fields != 0) try seeds.append(allocator, .{ .container = retain.index, .stmt = retain.stmt, .fields = fields });
    }
    if (seeds.items.len == 0) return;

    const keys = try allocator.alloc(u32, aliases.len);
    defer allocator.free(keys);
    for (aliases, 0..) |edge, index| keys[index] = edge.target;
    var sources_of = try EdgeRows.build(allocator, local_count, keys);
    defer sources_of.deinit(allocator);
    for (aliases, 0..) |edge, index| keys[index] = edge.source;
    var targets_of = try EdgeRows.build(allocator, local_count, keys);
    defer targets_of.deinit(allocator);

    // Each seed's value is held, where the seed's statement runs, by the
    // containers its own container's fields come from and by everything
    // those flow into.
    var holders = std.ArrayList(Holder).empty;
    defer holders.deinit(allocator);
    {
        var above = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer above.deinit(allocator);
        var related = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer related.deinit(allocator);
        var above_list = std.ArrayList(u32).empty;
        defer above_list.deinit(allocator);
        var related_list = std.ArrayList(u32).empty;
        defer related_list.deinit(allocator);
        var frontier = std.ArrayList(u32).empty;
        defer frontier.deinit(allocator);
        for (seeds.items) |seed| {
            above_list.clearRetainingCapacity();
            related_list.clearRetainingCapacity();
            above.set(seed.container);
            try above_list.append(allocator, seed.container);
            try frontier.append(allocator, seed.container);
            while (frontier.pop()) |local| {
                for (sources_of.row(local)) |edge_index| {
                    const source = aliases[edge_index].source;
                    if (above.isSet(source)) continue;
                    above.set(source);
                    try above_list.append(allocator, source);
                    try frontier.append(allocator, source);
                }
            }
            for (above_list.items) |local| {
                above.unset(local);
                related.set(local);
                try related_list.append(allocator, local);
                try frontier.append(allocator, local);
            }
            while (frontier.pop()) |local| {
                for (targets_of.row(local)) |edge_index| {
                    const target = aliases[edge_index].target;
                    if (related.isSet(target)) continue;
                    related.set(target);
                    try related_list.append(allocator, target);
                    try frontier.append(allocator, target);
                }
            }
            for (related_list.items) |local| {
                related.unset(local);
                // A container the seed's statement defines holds, from there
                // on, what that statement gives it: the seed's value when
                // the statement is an edge into it, and a new value
                // otherwise, such as the result of the call that consumed
                // the seed's container.
                if (order.defines(seed.stmt, @fromBackingInt(@intCast(index_to_local[local])))) {
                    const from_edge = for (sources_of.row(local)) |edge_index| {
                        if (aliases[edge_index].stmt == seed.stmt) break true;
                    } else false;
                    if (!from_edge) continue;
                }
                try holders.append(allocator, .{ .container = local, .stmt = seed.stmt, .fields = seed.fields });
            }
        }
    }

    // The fields each edge has already carried on: an edge carries a field
    // once, so the search ends.
    const carried = try allocator.alloc(u64, aliases.len);
    defer allocator.free(carried);
    @memset(carried, 0);
    var batch = std.ArrayList(Holder).empty;
    defer batch.deinit(allocator);
    var take_stmts = std.ArrayList(u32).empty;
    defer take_stmts.deinit(allocator);
    while (holders.items.len != 0) {
        // One container's holders at a time, so each of its takes and edges
        // is marked once for all of them.
        const container = holders.items[holders.items.len - 1].container;
        batch.clearRetainingCapacity();
        var held: u64 = 0;
        var index: usize = 0;
        while (index < holders.items.len) {
            if (holders.items[index].container != container) {
                index += 1;
                continue;
            }
            const holder = holders.swapRemove(index);
            held |= holder.fields;
            try batch.append(allocator, holder);
        }
        const local: LIR.LocalId = @fromBackingInt(@intCast(index_to_local[container]));

        const own_reads = read_rows.row(container);
        var fields: u64 = 0;
        for (own_reads) |read_index| {
            const read = reads[read_index];
            if (read.take and read.field < 64 and !killed.isSet(read_index)) fields |= @as(u64, 1) << @as(u6, @intCast(read.field));
        }
        fields &= held;
        while (fields != 0) : (fields &= fields - 1) {
            const field: u32 = @ctz(fields);
            const bit = @as(u64, 1) << @as(u6, @intCast(field));
            take_stmts.clearRetainingCapacity();
            for (own_reads) |read_index| {
                const read = reads[read_index];
                if (read.take and read.field == field) try take_stmts.append(allocator, read.stmt);
            }
            try order.markHeldAmong(local, take_stmts.items);
            const reached = for (batch.items) |holder| {
                if ((holder.fields & bit) != 0 and order.after(holder.stmt, local)) break true;
            } else false;
            if (!reached) continue;
            for (own_reads) |read_index| {
                const read = reads[read_index];
                if (read.take and read.field == field) killed.set(read_index);
            }
        }

        for (targets_of.row(container)) |edge_index| {
            if ((held & ~carried[edge_index]) == 0) continue;
            const edge = aliases[edge_index];
            try order.markHeldAmong(local, &.{edge.stmt});
            var moved: u64 = 0;
            for (batch.items) |holder| {
                if ((holder.fields & ~carried[edge_index] & ~moved) == 0) continue;
                if (order.after(holder.stmt, local)) moved |= holder.fields;
            }
            moved &= ~carried[edge_index];
            if (moved == 0) continue;
            carried[edge_index] |= moved;
            try holders.append(allocator, .{ .container = edge.target, .stmt = edge.stmt, .fields = moved });
        }
    }
}

/// Whether the statement at `stmt` is an `incref` of `value`.
fn stmtRetains(store: *const LirStore, stmt: LIR.CFStmtId, value: LIR.LocalId) bool {
    const statement = store.getCFStmt(stmt);
    return statement == .incref and statement.incref.value == value;
}

/// Records a field or payload read for the take-conditioned inheritance
/// settled after the order is known.
fn noteFieldRead(
    reads: *std.ArrayList(FieldReadEdge),
    marks: anytype,
    takes: TakeSource,
    store: *const LirStore,
    allocator: Allocator,
    target_local: LIR.LocalId,
    container_local: LIR.LocalId,
    field: u32,
    stmt: u32,
) SolveError!void {
    const target = marks.indexOf(target_local) orelse return;
    const container = marks.indexOf(container_local) orelse return;
    var released = false;
    const take = switch (takes) {
        .none => false,
        .stamped => stamped: {
            const read = store.getCFStmtImmediate(@fromBackingInt(@intCast(stmt))).assign_ref;
            const next = store.getCFStmtImmediate(read.next);
            released = next.* == .decref and next.decref.value == target_local;
            break :stamped store.stmtRowOrDefault(read.extra).take_kind == .take;
        },
        .set => |set| set.takes.isSet(stmt),
    };
    try reads.append(allocator, .{
        .container = container,
        .target = target,
        .field = field,
        .stmt = stmt,
        .take = take,
        .released = take and released,
    });
}

/// Strongly connected components of the direct-call graph.
fn computeSccs(solver: *Solver) SolveError!void {
    var arena = std.heap.ArenaAllocator.init(solver.allocator);
    defer arena.deinit();
    const allocator = arena.allocator();
    const proc_count = solver.store.procSpecCount();
    const succ_starts = try allocator.alloc(u32, proc_count + 1);
    @memset(succ_starts, 0);
    for (solver.direct_calls.items) |call| succ_starts[call.caller + 1] += 1;
    for (1..proc_count + 1) |index| succ_starts[index] += succ_starts[index - 1];
    const succs = try allocator.alloc(u32, solver.direct_calls.items.len);
    const fill = try allocator.dupe(u32, succ_starts[0..proc_count]);
    for (solver.direct_calls.items) |call| {
        succs[fill[call.caller]] = @backingInt(call.callee);
        fill[call.caller] += 1;
    }
    const preds = try collections.csr.transpose(allocator, succ_starts, succs);
    const components = try collections.scc.compute(allocator, succ_starts, succs, preds.starts, preds.targets);
    @memcpy(solver.scc, components.component_of);
}

fn solveInvariant(comptime message: []const u8) noreturn {
    invariant(message, .{});
}

test "parts of one value overlap only where they share a slot" {
    const value: LIR.LocalId = @fromBackingInt(@as(u32, 1));
    const other: LIR.LocalId = @fromBackingInt(@as(u32, 2));
    const Case = struct { a: LIR.RefOp, b: LIR.RefOp, expected: OperandPlaces.Overlap };
    for ([_]Case{
        // The binding a part is read through does not matter.
        .{ .a = .field(value, 1), .b = .field(other, 1), .expected = .same },
        .{ .a = .field(value, 1), .b = .field(value, 2), .expected = .disjoint },
        .{ .a = .tagPayload(value, 0, 1, 1), .b = .tagPayload(other, 0, 1, 1), .expected = .same },
        .{ .a = .tagPayload(value, 0, 1, 1), .b = .tagPayload(value, 1, 1, 1), .expected = .disjoint },
        .{ .a = .tagPayload(value, 0, 1, 1), .b = .tagPayload(value, 0, 2, 2), .expected = .disjoint },
        // The whole payload struct holds every payload of its own variant.
        .{ .a = .tagPayloadStruct(value, 1, 1), .b = .tagPayload(value, 1, 1, 1), .expected = .partial },
        .{ .a = .tagPayloadStruct(value, 1, 1), .b = .tagPayload(value, 0, 2, 2), .expected = .disjoint },
    }) |case| {
        try std.testing.expectEqual(case.expected, OperandPlaces.overlap(case.a, case.b));
        try std.testing.expectEqual(case.expected, OperandPlaces.overlap(case.b, case.a));
    }
}

test "solve declarations are referenced" {
    std.testing.refAllDecls(@This());
}

/// Small ownership-neutral fixtures for exercising the solver without emission.
const UniquenessTest = struct {
    store: LirStore,
    static_data_values: std.ArrayList(@import("lir_core").Program.StaticDataValue) = .empty,
    layouts: layout_mod.Store,
    list: layout_mod.Idx,
    pair: layout_mod.Idx,

    fn init() SolveError!UniquenessTest {
        var layouts = try layout_mod.Store.init(std.testing.allocator, .u64);
        errdefer layouts.deinit();
        const list = try layouts.insertList(.i64);
        const pair = try layouts.putStructFields(&.{
            .{ .index = 0, .layout = list },
            .{ .index = 1, .layout = list },
        });
        return .{ .store = LirStore.init(std.testing.allocator), .layouts = layouts, .list = list, .pair = pair };
    }

    fn deinit(self: *@This()) void {
        self.static_data_values.deinit(std.testing.allocator);
        self.store.deinit();
        self.layouts.deinit();
    }

    fn staticData(self: *@This(), initializer: LIR.LirProcSpecId, layout: layout_mod.Idx) SolveError!LIR.StaticDataId {
        const id: LIR.StaticDataId = @fromBackingInt(@intCast(self.static_data_values.items.len));
        try self.static_data_values.append(std.testing.allocator, .{ .initializer = .some(initializer), .layout_idx = layout });
        return id;
    }

    fn local(self: *@This(), layout: layout_mod.Idx) SolveError!LIR.LocalId {
        return self.store.addLocal(.{ .layout_idx = layout });
    }

    fn ret(self: *@This(), value: LIR.LocalId) SolveError!LIR.CFStmtId {
        return self.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    }

    fn call(self: *@This(), target: LIR.LocalId, callee: LIR.LirProcSpecId, args: []const LIR.LocalId, next: LIR.CFStmtId) SolveError!LIR.CFStmtId {
        return self.store.addCFStmt(.{ .assign_call = .{ .target = target, .proc = callee, .args = try self.store.addLocalSpan(args), .next = next } }, .test_fixture);
    }

    fn proc(self: *@This(), args: []const LIR.LocalId, body: ?LIR.CFStmtId, layout: layout_mod.Idx) SolveError!LIR.LirProcSpecId {
        return self.store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(@intCast(self.store.procSpecCount())),
            .name = self.store.freshSyntheticSymbol(),
            .args = try self.store.addLocalSpan(args),
            .body = .of(body),
            .ret_layout = layout,
        }, .none);
    }

    /// Every local leads its own liveness group.
    fn borrowFacts(borrowed: *const std.bit_set.DynamicBitSetUnmanaged) BorrowFacts {
        const identity = comptime blk: {
            var leaders: [64]u32 = undefined;
            for (&leaders, 0..) |*leader, index| leader.* = index;
            break :blk leaders;
        };
        return .{ .borrowed = borrowed, .leaders = &identity };
    }

    fn expectSame(expected: Uniqueness, actual: Uniqueness) error{TestExpectedEqual}!void {
        const testing = std.testing;
        try testing.expectEqualSlices(u64, expected.field_masks, actual.field_masks);
        try testing.expectEqualSlices(arc_sig.ParamMask, expected.conds, actual.conds);
        for (0..expected.conds.len) |index| {
            try testing.expectEqual(expected.born_unique.isSet(index), actual.born_unique.isSet(index));
            try testing.expectEqual(expected.unique.isSet(index), actual.unique.isSet(index));
            try testing.expectEqual(expected.destroyed.isSet(index), actual.destroyed.isSet(index));
            try testing.expectEqual(expected.consumed.isSet(index), actual.consumed.isSet(index));
            try testing.expectEqual(expected.held_by_result.isSet(index), actual.held_by_result.isSet(index));
            try testing.expectEqual(expected.shared_with_result.isSet(index), actual.shared_with_result.isSet(index));
            for (0..64) |field| try testing.expectEqual(expected.field_conds.get(@intCast(index), @intCast(field)), actual.field_conds.get(@intCast(index), @intCast(field)));
        }
    }
};

test "ARC public solve cleans up every coordinator allocation failure" {
    var f = try UniquenessTest.init();
    defer f.deinit();
    const param = try f.local(f.list);
    const callee = try f.proc(&.{param}, try f.ret(param), f.list);
    const argument = try f.local(f.list);
    const result = try f.local(f.list);
    const caller = try f.proc(&.{argument}, try f.call(result, callee, &.{argument}, try f.ret(result)), f.list);
    const rc_local = try std.testing.allocator.alloc(bool, f.store.localCount());
    defer std.testing.allocator.free(rc_local);
    @memset(rc_local, true);

    const Probe = struct {
        fn run(allocator: Allocator, fixture: *const UniquenessTest, rc: []const bool, root: LIR.LirProcSpecId) SolveError!void {
            var solution = try solve(allocator, &fixture.store, &fixture.layouts, rc, &.{root}, true);
            defer solution.deinit();
        }
    };
    // Inputs outlive the entire sweep: every injected failure belongs to
    // public solver construction, analysis, publication, or result handoff.
    // Heap-layout dependent remaps would vary the allocation count between runs.
    var deterministic = DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), Probe.run, .{ &f, rc_local, caller });
}

test "binding: a borrow chain from a twice-bound local anchors on its first link in any local order" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const param = try f.local(f.list);
    const callee = try f.proc(&.{param}, try f.ret(param), f.list);

    // `result = callee(view)` borrows from `view` only once the callee's
    // return is solved as borrowed, so the incremental update resolves it
    // alone, and the full solve reaches it before `view`.
    const flag = try f.local(.u64);
    const result = try f.local(f.list);
    const view = try f.local(f.list);
    const list = try f.local(f.list);
    const rest = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = view,
        .op = .local(list),
        .next = try f.call(result, callee, &.{view}, try f.ret(flag)),
    } }, .test_fixture);
    const arms = [_]LIR.CFStmtId{
        try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = rest } }, .test_fixture),
        try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = rest } }, .test_fixture),
    };
    const caller = try f.proc(&.{flag}, try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = arms[0] }}),
        .default_branch = arms[1],
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture), .u64);

    const rc_local = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc_local);
    @memset(rc_local, true);
    rc_local[@backingInt(flag)] = false;
    var solution = try solve(allocator, &f.store, &f.layouts, rc_local, &.{caller}, true);
    defer solution.deinit();
    try testing.expect(!solution.isBorrowed(view));
    try testing.expect(solution.isBorrowed(result));
    try testing.expectEqual(view, solution.leaderOf(result));
}

/// A loop over the parameter `state` whose body reads `state` and either
/// returns or, when `rebinds`, continues with a list made in the body.
fn listLoop(f: *UniquenessTest, flag: LIR.LocalId, state: LIR.LocalId, rebinds: bool, id: u32, entry: ?LIR.LocalId) SolveError!LIR.CFStmtId {
    const join_id: LIR.JoinPointId = @fromBackingInt(id);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    var body = try f.ret(flag);
    if (rebinds) {
        const fresh = try f.local(f.list);
        const rebind = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = fresh, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
        const make = try f.store.addCFStmt(.{ .assign_list = .{ .target = fresh, .elems = LIR.LocalSpan.empty(), .next = rebind } }, .test_fixture);
        body = try listSwitch(f, flag, body, make);
    }
    return f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{state}),
        .body = try f.store.addCFStmt(.{ .expect = .{ .condition = state, .next = body } }, .test_fixture),
        .remainder = if (entry) |value|
            try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = value, .mode = .initialize_join_param, .next = jump } }, .test_fixture)
        else
            jump,
    } }, .test_fixture);
}

fn listSwitch(f: *UniquenessTest, cond: LIR.LocalId, one: LIR.CFStmtId, other: LIR.CFStmtId) SolveError!LIR.CFStmtId {
    return f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = cond,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = one }}),
        .default_branch = other,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);
}

/// Whether `state` solves borrowed in a procedure over `flag` and `list`.
fn solvesBorrowed(f: *UniquenessTest, flag: LIR.LocalId, list: LIR.LocalId, body: LIR.CFStmtId, state: LIR.LocalId) SolveError!bool {
    const allocator = std.testing.allocator;
    const root = try f.proc(&.{ flag, list }, body, .u64);
    const rc_local = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc_local);
    @memset(rc_local, true);
    rc_local[@backingInt(flag)] = false;
    var solution = try solve(allocator, &f.store, &f.layouts, rc_local, &.{root}, true);
    defer solution.deinit();
    return solution.isBorrowed(state);
}

test "binding: a loop parameter copied from a procedure parameter before the loop owns the lists its body makes" {
    for ([_]bool{ false, true }) |rebinds| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const flag = try f.local(.u64);
        const list = try f.local(f.list);
        const state = try f.local(f.list);
        const body = try f.store.addCFStmt(.{ .assign_ref = .{
            .target = state,
            .op = .local(list),
            .next = try listLoop(&f, flag, state, rebinds, 0, null),
        } }, .test_fixture);
        try std.testing.expectEqual(!rebinds, try solvesBorrowed(&f, flag, list, body, state));
    }
}

test "binding: a parameter two separate loops share owns the lists either loop's body makes" {
    for ([_][2]bool{ .{ false, false }, .{ false, true }, .{ true, false } }) |rebinds| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const flag = try f.local(.u64);
        const list = try f.local(f.list);
        const state = try f.local(f.list);
        const body = try listSwitch(
            &f,
            flag,
            try listLoop(&f, flag, state, rebinds[0], 0, list),
            try listLoop(&f, flag, state, rebinds[1], 1, list),
        );
        try std.testing.expectEqual(!rebinds[0] and !rebinds[1], try solvesBorrowed(&f, flag, list, body, state));
    }
}

/// Solves a procedure that wraps a list in `depth` nested one-field
/// aggregates and reads only the outermost, checks that each takes the unit
/// of the one inside it, and returns the place members visited.
fn nestedBorrowMembers(depth: usize) (SolveError || error{TestUnexpectedResult})!usize {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const wrapper = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
    const param = try f.local(wrapper);
    const reader = try f.proc(&.{param}, try f.ret(param), wrapper);

    const wrapped = try allocator.alloc(LIR.LocalId, depth + 1);
    defer allocator.free(wrapped);
    wrapped[0] = try f.local(f.list);
    for (wrapped[1..]) |*local| local.* = try f.local(wrapper);
    const result = try f.local(.u64);
    var body = try f.ret(result);
    body = try f.store.addCFStmt(.{ .assign_literal = .{ .target = result, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } }, .next = body } }, .test_fixture);
    const read = try f.local(wrapper);
    body = try f.call(read, reader, &.{wrapped[depth]}, body);
    var level = depth;
    while (level > 0) : (level -= 1) {
        body = try f.store.addCFStmt(.{ .assign_struct = .{
            .target = wrapped[level],
            .fields = try f.store.addLocalSpan(&.{wrapped[level - 1]}),
            .next = body,
        } }, .test_fixture);
    }
    body = try f.store.addCFStmt(.{ .assign_list = .{ .target = wrapped[0], .elems = LIR.LocalSpan.empty(), .next = body } }, .test_fixture);
    const root = try f.proc(&.{}, body, .u64);

    const rc_local = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc_local);
    @memset(rc_local, true);
    rc_local[@backingInt(result)] = false;
    const before = dead_lender_members;
    var solution = try solve(allocator, &f.store, &f.layouts, rc_local, &.{root}, true);
    defer solution.deinit();
    for (wrapped) |local| try std.testing.expect(!solution.isBorrowed(local));
    return dead_lender_members - before;
}

test "binding: a unit passes down a chain of nested borrows in work linear in the chain" {
    const small = try nestedBorrowMembers(32);
    const large = try nestedBorrowMembers(256);
    try std.testing.expect(small > 0);
    try std.testing.expect(large <= small * 9);
}

test "ordered-use inventory transfer cleans up on allocation failure" {
    var f = try UniquenessTest.init();
    defer f.deinit();
    const local = try f.local(f.list);
    _ = try f.proc(&.{local}, try f.ret(local), f.list);
    const Probe = struct {
        fn run(allocator: Allocator, store: *const LirStore) SolveError!void {
            var order = try UseOrder.initFromStore(allocator, store, null);
            defer order.deinit();
        }
    };
    try std.testing.checkAllAllocationFailures(std.testing.allocator, Probe.run, .{&f.store});
}

fn expectEmptyUseOrderScratch(scratch: *const UseOrder.Scratch) error{TestExpectedEqual}!void {
    for (0..scratch.jump_join.len()) |index| try std.testing.expectEqual(false, scratch.jump_join.isPresent(index));
    for (scratch.mark_gen) |mark| try std.testing.expectEqual(@as(u32, 0), mark);
    for ([_]*const UseOrder.RowIndex{ &scratch.reads_index, &scratch.defs_index, &scratch.preds_index }) |index| {
        for (index.len) |len| try std.testing.expectEqual(@as(u32, 0), len);
    }
    try std.testing.expectEqual(@as(usize, 0), scratch.seen.count());
    try std.testing.expectEqual(@as(usize, 0), scratch.unresolved.count());
}

test "per-procedure use orders in a shared scratch match standalone orders and restore it" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    // ARC variants share source locals while owning distinct statements.
    const x = try f.local(f.list);
    const y = try f.local(f.list);
    const cond = try f.local(.bool);
    const locals = [_]LIR.LocalId{ x, y, cond };
    var bodies: [4]LIR.CFStmtId = undefined;
    for (bodies[0..3], 0..) |*body, index| {
        const id: LIR.JoinPointId = @fromBackingInt(@intCast(index));
        const left = try f.store.addCFStmt(.{ .assign_ref = .{ .target = y, .op = .local(x), .next = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture) } }, .test_fixture);
        const right = try f.store.addCFStmt(.{ .assign_ref = .{ .target = y, .op = .local(x), .next = try f.store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture) } }, .test_fixture);
        const branch = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = cond,
            .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = left }}),
            .default_branch = right,
        } }, .test_fixture);
        body.* = try f.store.addCFStmt(.{ .join = .{ .id = id, .params = LIR.LocalSpan.empty(), .body = try f.ret(y), .remainder = branch } }, .test_fixture);
    }
    // A jump to no join in its procedure has unknown successors.
    bodies[3] = try f.store.addCFStmt(.{ .assign_ref = .{ .target = y, .op = .local(x), .next = try f.store.addCFStmt(.{ .jump = .{ .target = @fromBackingInt(@intCast(9)) } }, .test_fixture) } }, .test_fixture);
    var lists: [4]std.ArrayList(LIR.CFStmtId) = @splat(.empty);
    defer for (&lists) |*list| list.deinit(allocator);
    for (bodies, &lists) |body, *list| {
        _ = try f.proc(&.{ x, cond }, body, f.list);
        try collectProcStatements(allocator, &f.store, body, list);
    }

    var scratch = try UseOrder.Scratch.init(allocator, &f.store);
    defer scratch.deinit(allocator);
    for (0..2) |_| {
        for (&lists) |*list| {
            const inventories = [_][]const LIR.CFStmtId{list.items};
            var shared = try UseOrder.initInScratch(allocator, &f.store, &inventories, &scratch);
            var standalone = try UseOrder.init(allocator, &f.store, &inventories);
            defer standalone.deinit();
            try testing.expectEqualSlices(u32, standalone.topology.unresolved_list, shared.topology.unresolved_list);
            for (list.items) |stmt_id| {
                const stmt = @backingInt(stmt_id);
                for (locals) |local| {
                    try testing.expectEqual(standalone.reads(stmt, local), shared.reads(stmt, local));
                    try testing.expectEqual(standalone.defines(stmt, local), shared.defines(stmt, local));
                    try testing.expectEqual(try standalone.usesAfter(stmt, local), try shared.usesAfter(stmt, local));
                }
            }
            shared.deinit();
            try expectEmptyUseOrderScratch(&scratch);
        }
    }

    // A build that fails part way leaves no entries behind either.
    const Probe = struct {
        fn run(probe_allocator: Allocator, store: *const LirStore, tables: *UseOrder.Scratch, inventories: []const []const LIR.CFStmtId) (SolveError || error{TestExpectedEqual})!void {
            try expectEmptyUseOrderScratch(tables);
            var order = try UseOrder.initInScratch(probe_allocator, store, inventories, tables);
            order.deinit();
        }
    };
    const inventories = [_][]const LIR.CFStmtId{ lists[0].items, lists[3].items };
    try testing.checkAllAllocationFailures(allocator, Probe.run, .{ &f.store, &scratch, @as([]const []const LIR.CFStmtId, &inventories) });
    try expectEmptyUseOrderScratch(&scratch);
}

test "uniqueness workspace reuses topology and exact use queries across signature changes" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const param = try f.local(f.list);
    const result = try f.local(f.list);
    const alias = try f.local(f.list);
    const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
    const pair = try f.local(single_field);
    const taken = try f.local(f.list);
    const proc = try f.proc(&.{param}, null, f.list);
    const ret = try f.ret(taken);
    const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(pair, 0), .next = ret } }, .test_fixture);
    const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = pair, .fields = try f.store.addLocalSpan(&.{alias}), .next = read } }, .test_fixture);
    const alias_stmt = try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(result), .next = store } }, .test_fixture);
    const call = try f.call(result, proc, &.{param}, alias_stmt);
    f.store.setProcSpecBody(proc, call);
    var statements = std.ArrayList(LIR.CFStmtId).empty;
    defer statements.deinit(allocator);
    try collectProcStatements(allocator, &f.store, call, &statements);
    var workspace = try UniquenessWorkspace.init(allocator, &f.store, &.{statements.items});
    defer workspace.deinit();
    const topology = workspace.order.topology.preds.stmts.ptr;
    var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, 5);
    defer borrowed.deinit(allocator);
    var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer takes.deinit(allocator);
    takes.set(@backingInt(read));
    var no_projections = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer no_projections.deinit(allocator);
    const rc = @as([5]bool, @splat(true));
    var sigs = [_]arc_sig.RcSig{.all_owned};
    const conditions = [_]arc_sig.RetCondition{.{ .field = arc_sig.RetCondition.whole_value, .params = 1 }};
    for (0..3) |round| {
        // A recursive conditional return adds an exact argument dependency;
        // later an unconditional birth removes that condition.
        if (round == 1) sigs[0].ret_conditions = .{ .start = 0, .len = 1 };
        if (round == 2) {
            sigs[0].ret_conditions = .empty;
            sigs[0].ret_unique = true;
        }
        const table = arc_sig.SigTable{ .sigs = &sigs, .ret_conditions = &conditions };
        const actual = try workspace.analyze(&f.store, &rc, table, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &no_projections } }, UniquenessTest.borrowFacts(&borrowed));
        var expected = try computeUniquenessDetailed(allocator, &f.store, &rc, table, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &no_projections } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer expected.deinit(allocator);
        try UniquenessTest.expectSame(expected, actual);
        try testing.expectEqual(topology, workspace.order.topology.preds.stmts.ptr);
        try testing.expectEqual(round != 0, actual.born_unique.isSet(@backingInt(taken)));
        if (round == 1) try testing.expectEqual(@as(arc_sig.ParamMask, 1), actual.conds[@backingInt(taken)]);
        if (round == 2) try testing.expect(actual.unique.isSet(@backingInt(taken)));
        // Evict the current generation's local, not the immutable answers.
        // Re-querying all recorded edges must not walk a single predecessor.
        workspace.order.marked_local = .none;
        const visits = workspace.order.backward_visits;
        try testing.expect(workspace.use_answers.value_answers.count() != 0);
        var answer_iter = workspace.use_answers.value_answers.iterator();
        while (answer_iter.next()) |entry| {
            try testing.expectEqual(entry.value_ptr.*, try workspace.order.valueUsedAfter(@backingInt(entry.key_ptr.stmt), entry.key_ptr.local));
        }
        try testing.expectEqual(visits, workspace.order.backward_visits);
    }
    try testing.expectEqual(@as(usize, 3), workspace.iterations);
    try testing.expectEqual(@as(usize, 1), workspace.consumption.rebuilds);
    // A separate post-take proof cannot reuse the pre-take lattice verdict.
    const without_take = try workspace.analyze(&f.store, &rc, .{ .sigs = &sigs }, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed));
    try testing.expect(!without_take.born_unique.isSet(@backingInt(taken)));
}

test "uniqueness: a field taken through a retained complete projection is shared" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const list = try f.local(f.list);
    const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
    const pair = try f.local(single_field);
    const projected = try f.local(single_field);
    const taken = try f.local(f.list);
    // list = []; pair = { list }; projected = pair; taken = projected.0 (take)
    const ret = try f.ret(taken);
    const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(projected, 0), .next = ret } }, .test_fixture);
    const projection = try f.store.addCFStmt(.{ .assign_ref = .{ .target = projected, .op = .local(pair), .next = read } }, .test_fixture);
    const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = pair, .fields = try f.store.addLocalSpan(&.{list}), .next = projection } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
    _ = try f.proc(&.{}, body, f.list);
    var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, 4);
    defer borrowed.deinit(allocator);
    var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer takes.deinit(allocator);
    takes.set(@backingInt(read));
    var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer retaining.deinit(allocator);
    const rc = @as([4]bool, @splat(true));
    var sigs = [_]arc_sig.RcSig{.all_owned};
    for ([_]bool{ false, true }) |retained| {
        retaining.setValue(@backingInt(projection), retained);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        // A retained projection gives the projected value a second owner,
        // which shares every field it stores.
        try testing.expectEqual(!retained, uniqueness.unique.isSet(@backingInt(taken)));
        try testing.expectEqual(!retained, uniqueness.field_masks[@backingInt(projected)] != 0);
    }
}

test "uniqueness: a holder of a value read from a field is a holder of part of the container" {
    // record = parameter; first = record.0; kept = use(first); return kept.
    // A result that holds what `first` reads, or a callee that does not
    // only read it, gives the caller's record a second holder of that field.
    const testing = std.testing;
    const allocator = testing.allocator;
    const Use = enum { length, sharing_result, lending_call, reading_call };
    for ([_]Use{ .length, .sharing_result, .lending_call, .reading_call }) |use| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const callee_param = try f.local(f.list);
        const callee = try f.proc(&.{callee_param}, null, .str);
        const record = try f.local(single_field);
        const first = try f.local(f.list);
        const kept = try f.local(.str);
        const ret = try f.ret(kept);
        const used = switch (use) {
            .length, .sharing_result => try f.store.addCFStmt(.{ .assign_low_level = .{
                .target = kept,
                .op = if (use == .length) .list_len else .str_from_utf8_lossy,
                .rc_effect = try f.store.addRcEffect(if (use == .length) LIR.LowLevel.list_len.rcEffect() else LIR.LowLevel.str_from_utf8_lossy.rcEffect()),
                .args = try f.store.addLocalSpan(&.{first}),
                .next = ret,
            } }, .test_fixture),
            .lending_call, .reading_call => try f.call(kept, callee, &.{first}, ret),
        };
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = used } }, .test_fixture);
        _ = try f.proc(&.{record}, read, .str);
        const rc = @as([4]bool, @splat(true));
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(record));
        borrowed.set(@backingInt(first));
        var sigs = [_]arc_sig.RcSig{
            .{ .borrowed_params = 1, .read_only_params = if (use == .reading_call) 1 else 0 },
            .{ .borrowed_params = 1 },
        };
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        const held = use == .sharing_result or use == .lending_call;
        try testing.expectEqual(held, uniqueness.shared_with_result.isSet(@backingInt(first)));
        try testing.expectEqual(held, uniqueness.shared_with_result.isSet(@backingInt(record)));
        // The record's own origin is untouched: only part of what it stores
        // has the second holder.
        try testing.expect(!uniqueness.destroyed.isSet(@backingInt(record)));
        try testing.expect(!uniqueness.held_by_result.isSet(@backingInt(record)));
    }
}

test "uniqueness: a holder reaches every value its argument may name" {
    // A result sharing a join parameter shares the field read that
    // initialized it, and a result sharing a view bound on two branches
    // shares both branches' sources.
    const testing = std.testing;
    const allocator = testing.allocator;
    {
        // first = record.0; joined := first; jump; join: kept = share(joined)
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const record = try f.local(single_field);
        const first = try f.local(f.list);
        const joined = try f.local(f.list);
        const kept = try f.local(.str);
        const share = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = kept,
            .op = .str_from_utf8_lossy,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_from_utf8_lossy.rcEffect()),
            .args = try f.store.addLocalSpan(&.{joined}),
            .next = try f.ret(kept),
        } }, .test_fixture);
        var join_ids = body_clone.JoinParamIndex.init(allocator);
        defer join_ids.deinit();
        const join_id = join_ids.freshJoinPoint();
        const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
        const incoming = try f.store.addCFStmt(.{ .set_local = .{ .target = joined, .value = first, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = incoming } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .join = .{ .id = join_id, .params = try f.store.addLocalSpan(&.{joined}), .body = share, .remainder = read } }, .test_fixture);
        _ = try f.proc(&.{record}, body, .str);
        const rc = @as([4]bool, @splat(true));
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(record));
        borrowed.set(@backingInt(first));
        borrowed.set(@backingInt(joined));
        var sigs = [_]arc_sig.RcSig{.{ .borrowed_params = 1 }};
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expect(uniqueness.shared_with_result.isSet(@backingInt(first)));
        try testing.expect(uniqueness.shared_with_result.isSet(@backingInt(record)));
    }
    {
        // if flag { view = left } else { view = right }; kept = share(view)
        var f = try UniquenessTest.init();
        defer f.deinit();
        const flag = try f.local(.u64);
        const left = try f.local(f.list);
        const right = try f.local(f.list);
        const view = try f.local(f.list);
        const kept = try f.local(.str);
        var arms: [2]LIR.CFStmtId = undefined;
        for (&arms, [_]LIR.LocalId{ left, right }) |*arm, source| {
            const share = try f.store.addCFStmt(.{ .assign_low_level = .{
                .target = kept,
                .op = .str_from_utf8_lossy,
                .rc_effect = try f.store.addRcEffect(LIR.LowLevel.str_from_utf8_lossy.rcEffect()),
                .args = try f.store.addLocalSpan(&.{view}),
                .next = try f.ret(kept),
            } }, .test_fixture);
            arm.* = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(source), .next = share } }, .test_fixture);
        }
        const body = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = arms[0] }}),
            .default_branch = arms[1],
            .default_is_cold = false,
            .continuation = null,
        } }, .test_fixture);
        _ = try f.proc(&.{ flag, left, right }, body, .str);
        const rc = [_]bool{ false, true, true, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(left));
        borrowed.set(@backingInt(right));
        borrowed.set(@backingInt(view));
        var sigs = [_]arc_sig.RcSig{.{ .borrowed_params = 0b110 }};
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expect(uniqueness.shared_with_result.isSet(@backingInt(left)));
        try testing.expect(uniqueness.shared_with_result.isSet(@backingInt(right)));
    }
}

test "uniqueness: a field lent to a callee that may keep it is not taken unique afterwards" {
    // list = []; record = { list }; first = record.0; kept = callee(first);
    // taken = record.0 (take); return taken.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]arc_sig.ParamMask{ 0, 1 }) |read_only| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const callee_param = try f.local(f.list);
        const callee = try f.proc(&.{callee_param}, null, .str);
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const first = try f.local(f.list);
        const kept = try f.local(.str);
        const taken = try f.local(f.list);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(record, 0), .next = try f.ret(taken) } }, .test_fixture);
        const call = try f.call(kept, callee, &.{first}, take);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = call } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = read } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = @as([6]bool, @splat(true));
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(first));
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var sigs = [_]arc_sig.RcSig{ .{ .borrowed_params = 1, .read_only_params = read_only }, .all_owned };
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(read_only != 0, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a field kept through one view of a record is not taken unique through another" {
    // list = []; record = { list }; left = record; right = record;
    // first = <one container>.0; taken = <another container>.0 (take);
    // return taken. The containers name one record, so a kept `first` is a
    // second holder of what the take yields whichever pair the two reads go
    // through. A `first` that holds no unit is none, and neither is one bound
    // after the take.
    const testing = std.testing;
    const allocator = testing.allocator;
    const Through = enum { record_then_view, view_then_record, two_views };
    const Read = enum { kept, borrowed, kept_after_take };
    for ([_]Through{ .record_then_view, .view_then_record, .two_views }) |through| {
        for ([_]Read{ .kept, .borrowed, .kept_after_take }) |read_kind| {
            var f = try UniquenessTest.init();
            defer f.deinit();
            const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
            const list = try f.local(f.list);
            const record = try f.local(single_field);
            const left = try f.local(single_field);
            const right = try f.local(single_field);
            const first = try f.local(f.list);
            const taken = try f.local(f.list);
            const read_container = switch (through) {
                .record_then_view => record,
                .view_then_record, .two_views => left,
            };
            const take_container = switch (through) {
                .record_then_view, .two_views => right,
                .view_then_record => record,
            };
            const ret = try f.ret(taken);
            var take: LIR.CFStmtId = undefined;
            const reads = switch (read_kind) {
                .kept, .borrowed => blk: {
                    take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(take_container, 0), .next = ret } }, .test_fixture);
                    break :blk try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(read_container, 0), .next = take } }, .test_fixture);
                },
                .kept_after_take => blk: {
                    const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(read_container, 0), .next = ret } }, .test_fixture);
                    take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(take_container, 0), .next = read } }, .test_fixture);
                    break :blk take;
                },
            };
            const alias_right = try f.store.addCFStmt(.{ .assign_ref = .{ .target = right, .op = .local(record), .next = reads } }, .test_fixture);
            const alias_left = try f.store.addCFStmt(.{ .assign_ref = .{ .target = left, .op = .local(record), .next = alias_right } }, .test_fixture);
            const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = alias_left } }, .test_fixture);
            const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
            _ = try f.proc(&.{}, body, f.list);
            const rc = @as([6]bool, @splat(true));
            var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
            defer borrowed.deinit(allocator);
            borrowed.set(@backingInt(left));
            borrowed.set(@backingInt(right));
            if (read_kind == .borrowed) borrowed.set(@backingInt(first));
            var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
            defer takes.deinit(allocator);
            takes.set(@backingInt(take));
            var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
            defer retaining.deinit(allocator);
            var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
            defer uniqueness.deinit(allocator);
            try testing.expectEqual(read_kind != .kept, uniqueness.unique.isSet(@backingInt(taken)));
        }
    }
}

test "uniqueness: a field kept in one round of a loop is still taken unique from the next round's record" {
    // list = []; record = { list }; state := record; loop:
    //   if flag { view = state; first = view.0; state := <next>; again }
    //   else { other = state; taken = other.0 (take); return taken }
    // A round that hands the loop a new record leaves the kept `first`
    // holding the previous record's field, which no later take reads. A
    // round that hands the same record back through `view` leaves `first`
    // holding the field the take then yields.
    const testing = std.testing;
    const allocator = testing.allocator;
    const Next = enum { new_record, same_record, same_record_unkept };
    for ([_]Next{ .new_record, .same_record, .same_record_unkept }) |next_kind| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const flag = try f.local(.u64);
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const state = try f.local(single_field);
        const view = try f.local(single_field);
        const first = try f.local(f.list);
        const fresh = try f.local(f.list);
        const next_record = try f.local(single_field);
        const other = try f.local(single_field);
        const taken = try f.local(f.list);
        var join_ids = body_clone.JoinParamIndex.init(allocator);
        defer join_ids.deinit();
        const loop = join_ids.freshJoinPoint();

        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(other, 0), .next = try f.ret(taken) } }, .test_fixture);
        const leave = try f.store.addCFStmt(.{ .assign_ref = .{ .target = other, .op = .local(state), .next = take } }, .test_fixture);

        const again = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
        const hand_on = switch (next_kind) {
            .new_record => blk: {
                const write = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = next_record, .mode = .initialize_join_param, .next = again } }, .test_fixture);
                const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = next_record, .fields = try f.store.addLocalSpan(&.{fresh}), .next = write } }, .test_fixture);
                break :blk try f.store.addCFStmt(.{ .assign_list = .{ .target = fresh, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
            },
            .same_record, .same_record_unkept => try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = view, .mode = .initialize_join_param, .next = again } }, .test_fixture),
        };
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(view, 0), .next = hand_on } }, .test_fixture);
        const stay = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(state), .next = read } }, .test_fixture);

        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = stay }}),
            .default_branch = leave,
            .default_is_cold = false,
            .continuation = null,
        } }, .test_fixture);
        const enter = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
        const start = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = record, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
        const join = try f.store.addCFStmt(.{ .join = .{ .id = loop, .params = try f.store.addLocalSpan(&.{state}), .body = choose, .remainder = start } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = join } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{flag}, body, f.list);

        const rc = [_]bool{ false, true, true, true, true, true, true, true, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(view));
        borrowed.set(@backingInt(other));
        if (next_kind == .same_record_unkept) borrowed.set(@backingInt(first));
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(next_kind != .same_record, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a record copied into another loop variable by a round that leaves it in place has two holders" {
    // state := record; kept := other_record; loop:
    //   if flag { tmp = state; kept := tmp; again }
    //   else { taken = state.0 (take); first = kept.0; length = len(first); return taken }
    // The round that copies `state` into `kept` jumps without writing
    // `state`, so the next round's `state` is the record `kept` now holds
    // too. A round that writes `state` a new record leaves `kept` the only
    // holder of the old one.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |rewritten| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const flag = try f.local(.u64);
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const other_list = try f.local(f.list);
        const other_record = try f.local(single_field);
        const state = try f.local(single_field);
        const kept = try f.local(single_field);
        const tmp = try f.local(single_field);
        const fresh = try f.local(f.list);
        const next_record = try f.local(single_field);
        const taken = try f.local(f.list);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        var join_ids = body_clone.JoinParamIndex.init(allocator);
        defer join_ids.deinit();
        const loop = join_ids.freshJoinPoint();

        const measure = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = try f.ret(taken),
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(kept, 0), .next = measure } }, .test_fixture);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(state, 0), .next = read } }, .test_fixture);

        const again = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
        const hand_on = if (rewritten) blk: {
            const write = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = next_record, .mode = .initialize_join_param, .next = again } }, .test_fixture);
            const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = next_record, .fields = try f.store.addLocalSpan(&.{fresh}), .next = write } }, .test_fixture);
            break :blk try f.store.addCFStmt(.{ .assign_list = .{ .target = fresh, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        } else again;
        const keep = try f.store.addCFStmt(.{ .set_local = .{ .target = kept, .value = tmp, .mode = .initialize_join_param, .next = hand_on } }, .test_fixture);
        const copy = try f.store.addCFStmt(.{ .assign_ref = .{ .target = tmp, .op = .local(state), .next = keep } }, .test_fixture);

        const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = copy }}),
            .default_branch = take,
            .default_is_cold = false,
            .continuation = null,
        } }, .test_fixture);
        const enter = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
        const start_kept = try f.store.addCFStmt(.{ .set_local = .{ .target = kept, .value = other_record, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
        const start = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = record, .mode = .initialize_join_param, .next = start_kept } }, .test_fixture);
        const join = try f.store.addCFStmt(.{ .join = .{ .id = loop, .params = try f.store.addLocalSpan(&.{ state, kept }), .body = choose, .remainder = start } }, .test_fixture);
        const other_store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = other_record, .fields = try f.store.addLocalSpan(&.{other_list}), .next = join } }, .test_fixture);
        const other_body = try f.store.addCFStmt(.{ .assign_list = .{ .target = other_list, .elems = try f.store.addLocalSpan(&.{}), .next = other_store } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = other_body } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{flag}, body, f.list);

        const rc = [_]bool{ false, true, true, true, true, true, true, true, true, true, true, true, false };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(rewritten, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

/// A join over `state` and `kept` that a jump enters without writing
/// `state`. As a loop, each is given its value by a definition in place
/// before the join, the arm `flag` selects runs `keep` and jumps back through
/// `again`, and the other arm runs `leave`. Entered once, `state` is defined
/// in place before the join, `keep` runs before the jump that enters it and
/// defines `kept`, and the body is `leave`: nothing runs twice, so only the
/// order of `keep` and the body's reads relates them. A value's depth is the
/// number of single-field records around its list.
const SelfPassLoop = struct {
    const Shape = enum { loop, once };

    f: UniquenessTest,
    join_ids: body_clone.JoinParamIndex,
    loop: LIR.JoinPointId,
    shapes: [3]layout_mod.Idx,
    flag: LIR.LocalId,
    state: LIR.LocalId,
    kept: LIR.LocalId,
    state_depth: usize,
    kept_depth: usize,

    fn init(state_depth: usize, kept_depth: usize) SolveError!SelfPassLoop {
        var f = try UniquenessTest.init();
        errdefer f.deinit();
        const record = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const nested = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = record }});
        const shapes = [_]layout_mod.Idx{ f.list, record, nested };
        const flag = try f.local(.u64);
        const state = try f.local(shapes[state_depth]);
        const kept = try f.local(shapes[kept_depth]);
        var join_ids = body_clone.JoinParamIndex.init(std.testing.allocator);
        const loop = join_ids.freshJoinPoint();
        return .{
            .f = f,
            .join_ids = join_ids,
            .loop = loop,
            .shapes = shapes,
            .flag = flag,
            .state = state,
            .kept = kept,
            .state_depth = state_depth,
            .kept_depth = kept_depth,
        };
    }

    fn deinit(self: *SelfPassLoop) void {
        self.join_ids.deinit();
        self.f.deinit();
    }

    fn local(self: *SelfPassLoop, depth: usize) SolveError!LIR.LocalId {
        return self.f.local(self.shapes[depth]);
    }

    /// Defines `target` as a new value of `depth`, then runs `next`.
    fn fresh(self: *SelfPassLoop, target: LIR.LocalId, depth: usize, next: LIR.CFStmtId) SolveError!LIR.CFStmtId {
        if (depth == 0) {
            return self.f.store.addCFStmt(.{ .assign_list = .{ .target = target, .elems = try self.f.store.addLocalSpan(&.{}), .next = next } }, .test_fixture);
        }
        const inner = try self.local(depth - 1);
        const wrap = try self.f.store.addCFStmt(.{ .assign_struct = .{ .target = target, .fields = try self.f.store.addLocalSpan(&.{inner}), .next = next } }, .test_fixture);
        return self.fresh(inner, depth - 1, wrap);
    }

    /// Reads the length of `list`, then runs `next`.
    fn measure(self: *SelfPassLoop, list: LIR.LocalId, next: LIR.CFStmtId) SolveError!LIR.CFStmtId {
        return self.f.store.addCFStmt(.{ .assign_low_level = .{
            .target = try self.f.local(.u64),
            .op = .list_len,
            .rc_effect = try self.f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try self.f.store.addLocalSpan(&.{list}),
            .next = next,
        } }, .test_fixture);
    }

    /// The jump that ends `keep`: back to the loop's head, or into the join
    /// entered once. It leaves `state` in place unless `rewritten` defines a
    /// new value for it first.
    fn again(self: *SelfPassLoop, rewritten: bool) SolveError!LIR.CFStmtId {
        const jump = try self.f.store.addCFStmt(.{ .jump = .{ .target = self.loop } }, .test_fixture);
        return if (rewritten) self.fresh(self.state, self.state_depth, jump) else jump;
    }

    /// Solves the procedure the join makes. `takes` are the field reads that
    /// move their field out, and each of `views` is a borrowed alias followed
    /// by the local that leads its liveness group.
    fn solve(
        self: *SelfPassLoop,
        shape: Shape,
        keep: LIR.CFStmtId,
        leave: LIR.CFStmtId,
        takes: []const LIR.CFStmtId,
        views: []const [2]LIR.LocalId,
    ) SolveError!Uniqueness {
        const allocator = std.testing.allocator;
        const f = &self.f;
        const params = try f.store.addLocalSpan(&.{ self.state, self.kept });
        const body = switch (shape) {
            .loop => in_loop: {
                const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
                    .cond = self.flag,
                    .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = keep }}),
                    .default_branch = leave,
                    .default_is_cold = false,
                    .continuation = null,
                } }, .test_fixture);
                const enter = try f.store.addCFStmt(.{ .jump = .{ .target = self.loop } }, .test_fixture);
                const join = try f.store.addCFStmt(.{ .join = .{ .id = self.loop, .params = params, .body = choose, .remainder = enter } }, .test_fixture);
                break :in_loop try self.fresh(self.state, self.state_depth, try self.fresh(self.kept, self.kept_depth, join));
            },
            .once => try self.fresh(self.state, self.state_depth, try f.store.addCFStmt(.{ .join = .{ .id = self.loop, .params = params, .body = leave, .remainder = keep } }, .test_fixture)),
        };
        _ = try f.proc(&.{self.flag}, body, f.list);

        const local_count = f.store.localCount();
        const rc = try allocator.alloc(bool, local_count);
        defer allocator.free(rc);
        const leaders = try allocator.alloc(u32, local_count);
        defer allocator.free(leaders);
        for (rc, leaders, 0..) |*counted, *leader, index| {
            counted.* = f.store.getLocal(@fromBackingInt(@intCast(index))).layout_idx != .u64;
            leader.* = @intCast(index);
        }
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, local_count);
        defer borrowed.deinit(allocator);
        for (views) |view| {
            borrowed.set(@backingInt(view[0]));
            leaders[@backingInt(view[0])] = @backingInt(view[1]);
        }
        var take_set = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer take_set.deinit(allocator);
        for (takes) |take| take_set.set(@backingInt(take));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        return computeUniquenessDetailed(allocator, &f.store, rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &take_set, .retaining_projections = &retaining } }, .{ .borrowed = &borrowed, .leaders = leaders }, null, null);
    }
};

test "uniqueness: a list copied into another loop variable by a round that leaves it in place is unique in neither" {
    // loop(state, kept):
    //   if flag { tmp = state; kept := tmp; again }
    //   else { length = len(state); return kept }
    // The copying round jumps without defining `state`, so the next round
    // reads through `state` the list `kept` holds too. Entered once, the
    // copy runs before the jump and nothing else consumes the list, so only
    // the copy's own check finds the body's read.
    const Case = struct {
        fn run(shape: SelfPassLoop.Shape, rewritten: bool) SolveError![2]bool {
            var loop = try SelfPassLoop.init(0, 0);
            defer loop.deinit();
            const tmp = try loop.local(0);
            const leave = try loop.measure(loop.state, try loop.f.ret(loop.kept));
            const keep = try loop.f.store.addCFStmt(.{ .set_local = .{ .target = loop.kept, .value = tmp, .mode = .initialize_join_param, .next = try loop.again(rewritten) } }, .test_fixture);
            const copy = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = tmp, .op = .local(loop.state), .next = keep } }, .test_fixture);
            var uniqueness = try loop.solve(shape, copy, leave, &.{}, &.{});
            defer uniqueness.deinit(std.testing.allocator);
            return .{ uniqueness.unique.isSet(@backingInt(loop.kept)), uniqueness.unique.isSet(@backingInt(loop.state)) };
        }
    };
    for ([_]SelfPassLoop.Shape{ .loop, .once }) |shape| {
        try std.testing.expectEqual([2]bool{ false, false }, try Case.run(shape, false));
        try std.testing.expectEqual([2]bool{ true, true }, try Case.run(shape, true));
    }
}

test "uniqueness: a list stored in one round of a loop and returned by a later one is consumed twice" {
    // loop(state, kept):
    //   if flag { box = { state }; kept := box; again }
    //   else { return state }
    // The storing round leaves `state` in place, so the round that returns
    // it consumes the list the record already holds. Entered once, the
    // store and the return each run once, and the return follows the store.
    const Case = struct {
        fn run(shape: SelfPassLoop.Shape, rewritten: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(0, 1);
            defer loop.deinit();
            const box = try loop.local(1);
            const leave = try loop.f.ret(loop.state);
            const keep = try loop.f.store.addCFStmt(.{ .set_local = .{ .target = loop.kept, .value = box, .mode = .initialize_join_param, .next = try loop.again(rewritten) } }, .test_fixture);
            const store = try loop.f.store.addCFStmt(.{ .assign_struct = .{ .target = box, .fields = try loop.f.store.addLocalSpan(&.{loop.state}), .next = keep } }, .test_fixture);
            var uniqueness = try loop.solve(shape, store, leave, &.{}, &.{});
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(loop.state));
        }
    };
    for ([_]SelfPassLoop.Shape{ .loop, .once }) |shape| {
        try std.testing.expectEqual(false, try Case.run(shape, false));
        try std.testing.expectEqual(true, try Case.run(shape, true));
    }
}

test "uniqueness: a field stored from a list a later round of the loop still reads is not taken unique" {
    // loop(state, kept):
    //   if flag { box = { state }; kept := box; again }
    //   else { taken = kept.0 (take); length = len(state); return taken }
    // The storing round leaves `state` in place, so the store is not the
    // list's last use: the next round reads it, directly or through a
    // borrowed view in its ownership place. The same holds when another
    // local's place has the view, and when the store runs once before the
    // jump that enters the join.
    const Place = enum { alone, another_grouped, with_view };
    const Case = struct {
        fn run(shape: SelfPassLoop.Shape, place: Place, rewritten: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(0, 1);
            defer loop.deinit();
            const box = try loop.local(1);
            const taken = try loop.local(0);
            const view = try loop.local(0);
            const spare = try loop.local(0);
            const done = try loop.f.ret(taken);
            const viewed = switch (place) {
                .alone => loop.state,
                .another_grouped => spare,
                .with_view => loop.state,
            };
            var read = switch (place) {
                .alone => try loop.measure(loop.state, done),
                .another_grouped => try loop.measure(loop.state, try loop.measure(view, done)),
                .with_view => try loop.measure(view, done),
            };
            if (place != .alone) read = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(viewed), .next = read } }, .test_fixture);
            if (place == .another_grouped) read = try loop.fresh(spare, 0, read);
            const take = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(loop.kept, 0), .next = read } }, .test_fixture);
            const keep = try loop.f.store.addCFStmt(.{ .set_local = .{ .target = loop.kept, .value = box, .mode = .initialize_join_param, .next = try loop.again(rewritten) } }, .test_fixture);
            const store = try loop.f.store.addCFStmt(.{ .assign_struct = .{ .target = box, .fields = try loop.f.store.addLocalSpan(&.{loop.state}), .next = keep } }, .test_fixture);
            const views: []const [2]LIR.LocalId = if (place == .alone) &.{} else &.{.{ view, viewed }};
            var uniqueness = try loop.solve(shape, store, take, &.{take}, views);
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(taken));
        }
    };
    for ([_]Place{ .alone, .another_grouped, .with_view }) |place| {
        for ([_]SelfPassLoop.Shape{ .loop, .once }) |shape| {
            try std.testing.expectEqual(false, try Case.run(shape, place, false));
            try std.testing.expectEqual(true, try Case.run(shape, place, true));
        }
    }
}

test "uniqueness: a list sliced in one round of a loop and read by a later one is held by the slice" {
    // loop(state, kept):
    //   if flag { slice = sublist(state); kept := slice; again }
    //   else { length = len(state); return kept }
    // The slicing round leaves `state` in place, so the next round reads
    // the list whose allocation the slice holds. So does the body of a join
    // entered once after the slice.
    const Case = struct {
        fn run(shape: SelfPassLoop.Shape, rewritten: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(0, 0);
            defer loop.deinit();
            const slice = try loop.local(0);
            const leave = try loop.measure(loop.state, try loop.f.ret(loop.kept));
            const keep = try loop.f.store.addCFStmt(.{ .set_local = .{ .target = loop.kept, .value = slice, .mode = .initialize_join_param, .next = try loop.again(rewritten) } }, .test_fixture);
            const cut = try loop.f.store.addCFStmt(.{ .assign_low_level = .{
                .target = slice,
                .op = .list_sublist,
                .rc_effect = try loop.f.store.addRcEffect(LIR.LowLevel.list_sublist.rcEffect()),
                .args = try loop.f.store.addLocalSpan(&.{ loop.state, loop.flag }),
                .next = keep,
            } }, .test_fixture);
            var uniqueness = try loop.solve(shape, cut, leave, &.{}, &.{});
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(loop.state));
        }
    };
    for ([_]SelfPassLoop.Shape{ .loop, .once }) |shape| {
        try std.testing.expectEqual(false, try Case.run(shape, false));
        try std.testing.expectEqual(true, try Case.run(shape, true));
    }
}

test "uniqueness: a field of a record stored in one round of a loop is not taken unique by a later one" {
    // loop(state, kept):
    //   if flag { kept = { state }; again }
    //   else { taken = state.0 (take); inner = kept.0; first = inner.0; length = len(first); return taken }
    // The storing round leaves `state` in place, so the next round takes a
    // field of the record `kept` holds too. No local here shares stored
    // fields with another through an alias, so only the order of the store
    // and the take says so.
    const Case = struct {
        fn run(shape: SelfPassLoop.Shape, rewritten: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(1, 2);
            defer loop.deinit();
            const taken = try loop.local(0);
            const inner = try loop.local(1);
            const first = try loop.local(0);
            const measure = try loop.measure(first, try loop.f.ret(taken));
            const read = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(inner, 0), .next = measure } }, .test_fixture);
            const open = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = inner, .op = .field(loop.kept, 0), .next = read } }, .test_fixture);
            const take = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(loop.state, 0), .next = open } }, .test_fixture);
            const store = try loop.f.store.addCFStmt(.{ .assign_struct = .{ .target = loop.kept, .fields = try loop.f.store.addLocalSpan(&.{loop.state}), .next = try loop.again(rewritten) } }, .test_fixture);
            var uniqueness = try loop.solve(shape, store, take, &.{take}, &.{});
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(taken));
        }
    };
    for ([_]SelfPassLoop.Shape{ .loop, .once }) |shape| {
        try std.testing.expectEqual(false, try Case.run(shape, false));
        try std.testing.expectEqual(true, try Case.run(shape, true));
    }
}

test "uniqueness: a field kept in one round of a loop is not taken unique from the same record by a later one" {
    // loop(state, kept):
    //   if flag { kept = state.0; again }
    //   else { taken = state.0 (take); length = len(kept); return taken }
    // The reading round leaves `state` in place, so the next round takes
    // the field `kept` holds a unit of.
    const Case = struct {
        fn run(shape: SelfPassLoop.Shape, rewritten: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(1, 0);
            defer loop.deinit();
            const taken = try loop.local(0);
            const measure = try loop.measure(loop.kept, try loop.f.ret(taken));
            const take = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(loop.state, 0), .next = measure } }, .test_fixture);
            const read = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = loop.kept, .op = .field(loop.state, 0), .next = try loop.again(rewritten) } }, .test_fixture);
            var uniqueness = try loop.solve(shape, read, take, &.{take}, &.{});
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(taken));
        }
    };
    for ([_]SelfPassLoop.Shape{ .loop, .once }) |shape| {
        try std.testing.expectEqual(false, try Case.run(shape, false));
        try std.testing.expectEqual(true, try Case.run(shape, true));
    }
}

test "uniqueness: a field taken through a view of a record a union stored before the jump is not taken unique" {
    // state = { [] }; join(state, kept) { view = state; taken = view.0 (take); return taken }
    // remainder: tagged = Tag(state); kept = { [] }; jump
    // The union stores the record's fields, and `state` keeps a unit of
    // them only if it is read afterwards. Its one later read is the
    // borrowed view in the join's body, past the jump that leaves `state`
    // in place, and no alias of `state` is made. So only that read makes
    // the union a second holder of the field the take yields.
    const Case = struct {
        fn run(rewritten: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(1, 1);
            defer loop.deinit();
            const taken = try loop.local(0);
            const view = try loop.local(1);
            const tag_layout = try loop.f.layouts.putTagUnion(&.{ try loop.f.layouts.ensureZstLayout(), loop.shapes[1] });
            const tagged = try loop.f.local(tag_layout);
            const take = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = try loop.f.ret(taken) } }, .test_fixture);
            const look = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(loop.state), .next = take } }, .test_fixture);
            const store = try loop.f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = loop.state, .next = try loop.fresh(loop.kept, 1, try loop.again(rewritten)) } }, .test_fixture);
            var uniqueness = try loop.solve(.once, store, look, &.{take}, &.{.{ view, loop.state }});
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(taken));
        }
    };
    try std.testing.expectEqual(false, try Case.run(false));
    try std.testing.expectEqual(true, try Case.run(true));
}

test "uniqueness: a field kept before its record is handed to a join parameter is not taken unique from the parameter" {
    // state = { [] }; join(state, kept) { taken = kept.0 (take); return taken }
    // remainder: first = state.0; kept := state; jump
    // `first` holds a unit of the field, and the write hands the record to
    // `kept`. The take reads `kept` in the join's body, so only following
    // the value the write gave `kept` across the jump finds it.
    const Case = struct {
        fn run(kept_read: bool) SolveError!bool {
            var loop = try SelfPassLoop.init(1, 1);
            defer loop.deinit();
            const taken = try loop.local(0);
            const first = try loop.local(0);
            const take = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(loop.kept, 0), .next = try loop.f.ret(taken) } }, .test_fixture);
            const keep = try loop.f.store.addCFStmt(.{ .set_local = .{ .target = loop.kept, .value = loop.state, .mode = .initialize_join_param, .next = try loop.again(false) } }, .test_fixture);
            const read = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(loop.state, 0), .next = keep } }, .test_fixture);
            var uniqueness = try loop.solve(.once, if (kept_read) read else keep, take, &.{take}, &.{});
            defer uniqueness.deinit(std.testing.allocator);
            return uniqueness.unique.isSet(@backingInt(taken));
        }
    };
    try std.testing.expectEqual(true, try Case.run(false));
    try std.testing.expectEqual(false, try Case.run(true));
}

test "uniqueness: a field stored in a borrowed record that is read afterwards is not taken unique" {
    // state = []; join(state, kept) { taken = box.0 (take); return taken }
    // remainder: box = { state }; kept = []; jump
    // `box` is a borrowed view in the list's ownership place, and the store
    // is the last statement to read `state` itself. The take reads the
    // record the store defined, so the place is read after the store and
    // the store does not hold the list's unit.
    var loop = try SelfPassLoop.init(0, 0);
    defer loop.deinit();
    const box = try loop.local(1);
    const taken = try loop.local(0);
    const take = try loop.f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(box, 0), .next = try loop.f.ret(taken) } }, .test_fixture);
    const store = try loop.f.store.addCFStmt(.{ .assign_struct = .{ .target = box, .fields = try loop.f.store.addLocalSpan(&.{loop.state}), .next = try loop.fresh(loop.kept, 0, try loop.again(false)) } }, .test_fixture);
    var uniqueness = try loop.solve(.once, store, take, &.{take}, &.{.{ box, loop.state }});
    defer uniqueness.deinit(std.testing.allocator);
    try std.testing.expect(!uniqueness.unique.isSet(@backingInt(taken)));
}

test "uniqueness: a field of a record a callee took a copy of is not taken unique through a view" {
    // list = []; record = { list }; tagged = Tag(record);
    // kept = callee(tagged); view = payload of tagged;
    // taken = view.0 (take); return taken. A callee that takes the union
    // while its payload is still read holds a retained copy of every field.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |consumes| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const callee_param = try f.local(tag_layout);
        const callee = try f.proc(&.{callee_param}, null, .i64);
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const tagged = try f.local(tag_layout);
        const kept = try f.local(.i64);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = try f.ret(taken) } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(tagged, 1, 1), .next = take } }, .test_fixture);
        const call = try f.call(kept, callee, &.{tagged}, project);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = record, .next = call } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = make_tag } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = [_]bool{ true, true, true, true, false, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var sigs = [_]arc_sig.RcSig{ if (consumes) .all_owned else .{ .borrowed_params = 1, .read_only_params = 1 }, .all_owned };
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(!consumes, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a field of a payload a kept view holds is not taken unique through another view" {
    // list = []; record = { list }; tagged = Tag(record);
    // copy = payload of tagged; first = copy.0; length = len(first);
    // view = payload of tagged (take); taken = view.0 (take); return taken.
    // A view that holds a unit of its own while the payload stays in the
    // union is a second holder of the whole payload, and a field moved out
    // of it is a copy of the field the union still stores. A view that only
    // lends the payload is none.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |kept| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const tagged = try f.local(tag_layout);
        const copy = try f.local(single_field);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = try f.ret(taken) } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(tagged, 1, 1), .next = take } }, .test_fixture);
        const measure = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = project,
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(copy, 0), .next = measure } }, .test_fixture);
        const peek = try f.store.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .tagPayloadStruct(tagged, 1, 1), .next = read } }, .test_fixture);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = record, .next = peek } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = make_tag } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = [_]bool{ true, true, true, true, true, false, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        if (kept) {
            takes.set(@backingInt(read));
        } else {
            borrowed.set(@backingInt(copy));
            borrowed.set(@backingInt(first));
        }
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(!kept, uniqueness.unique.isSet(@backingInt(taken)));
        try testing.expect(!uniqueness.unique.isSet(@backingInt(first)));
    }
}

test "uniqueness: a field of a record wrapped in a union while it stays in use is not taken unique from the union" {
    // list = []; record = { list }; tagged = Tag(record);
    // [first = record.0; length = len(first);]
    // view = payload of tagged (take); taken = view.0 (take); return taken.
    // The union takes the record's unit. A record read again afterwards
    // keeps a unit of its own, so the union's payload has two holders; a
    // record the union was the last use of hands its unit over.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |read_after| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const tagged = try f.local(tag_layout);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = try f.ret(taken) } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(tagged, 1, 1), .next = take } }, .test_fixture);
        const measure = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = project,
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = measure } }, .test_fixture);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = record, .next = if (read_after) read else project } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = make_tag } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = [_]bool{ true, true, true, true, false, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(first));
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(!read_after, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a record wrapped in a union while a value lent from it stays in use keeps a unit" {
    // list = []; record = { list }; first = record.0 (lent by record);
    // [length = len(first);] tagged = Tag(record);
    // view = payload of tagged (take); taken = view.0 (take);
    // [length = len(first);] return taken.
    // `first` reads the record's allocation without a unit of its own, so
    // the record stays alive, with a unit the union does not get, for as
    // long as `first` is used.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |used_after| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        const tagged = try f.local(tag_layout);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        const done = try f.ret(taken);
        const measure_after = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = done,
        } }, .test_fixture);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = if (used_after) measure_after else done } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(tagged, 1, 1), .next = take } }, .test_fixture);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = record, .next = project } }, .test_fixture);
        const measure_before = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = make_tag,
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = if (used_after) make_tag else measure_before } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = read } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = [_]bool{ true, true, true, false, true, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(first));
        var leaders: [rc.len]u32 = undefined;
        for (&leaders, 0..) |*leader, index| leader.* = @intCast(index);
        leaders[@backingInt(first)] = @backingInt(record);
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, .{ .borrowed = &borrowed, .leaders = &leaders }, null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(!used_after, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a record moved into a union through a view of it has one holder" {
    // list = []; record = { list }; tmp = record (a view the record lends);
    // tagged = Tag(tmp); view = payload of tagged (take);
    // taken = view.0 (take); [first = record.0; length = len(first);]
    // return taken.
    // Storing the view in the union moves the record's unit there, through
    // `tmp`: the uses of `tmp` after it is bound are uses of that one unit,
    // so the record keeps none unless it is read again itself.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |record_read_after| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const tmp = try f.local(single_field);
        const tagged = try f.local(tag_layout);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        const done = try f.ret(taken);
        const measure = try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = done,
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = measure } }, .test_fixture);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = if (record_read_after) read else done } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(tagged, 1, 1), .next = take } }, .test_fixture);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = tmp, .next = project } }, .test_fixture);
        const lend = try f.store.addCFStmt(.{ .assign_ref = .{ .target = tmp, .op = .local(record), .next = make_tag } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = lend } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = [_]bool{ true, true, true, true, true, true, true, false };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(tmp));
        borrowed.set(@backingInt(first));
        var leaders: [rc.len]u32 = undefined;
        for (&leaders, 0..) |*leader, index| leader.* = @intCast(index);
        leaders[@backingInt(tmp)] = @backingInt(record);
        leaders[@backingInt(first)] = @backingInt(record);
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, .{ .borrowed = &borrowed, .leaders = &leaders }, null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(!record_read_after, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a field kept before its record is bound to a join parameter is not taken unique in the join's body" {
    // list = []; record = { list }; first = record.0;
    // join done(tagged) { view = payload of tagged (take); taken = view.0 (take); return taken }
    // tagged = Tag(record); jump done.
    // The statement that builds the union defines the join's parameter, and
    // the jump hands the body that value, with the field `first` copied.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |kept| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const first = try f.local(f.list);
        const tagged = try f.local(tag_layout);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        var join_ids = body_clone.JoinParamIndex.init(allocator);
        defer join_ids.deinit();
        const done = join_ids.freshJoinPoint();
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = try f.ret(taken) } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(tagged, 1, 1), .next = take } }, .test_fixture);
        const enter = try f.store.addCFStmt(.{ .jump = .{ .target = done } }, .test_fixture);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = tagged, .variant_index = 1, .discriminant = 1, .payload = record, .next = enter } }, .test_fixture);
        const join = try f.store.addCFStmt(.{ .join = .{ .id = done, .params = try f.store.addLocalSpan(&.{tagged}), .body = project, .remainder = make_tag } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(record, 0), .next = join } }, .test_fixture);
        const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = read } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
        const rc = [_]bool{ true, true, true, true, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        if (!kept) borrowed.set(@backingInt(first));
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(!kept, uniqueness.unique.isSet(@backingInt(taken)));
    }
}

test "uniqueness: a union's payload that is itself a union is the outer union's single field" {
    // record = { list }; inner = Tag(record); outer = Wrap(inner);
    // unwrapped = payload of outer (take); view = payload of unwrapped (take);
    // taken = view.0 (take); return taken.
    // The outer union stores the inner one as its one field, so what it
    // knows is whether the inner union is unique, not whether the record's
    // first field is. A `list` the caller may still hold stays foreign
    // however many unions wrap it.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |nested| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const wrap_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), tag_layout });
        const list = try f.local(f.list);
        const record = try f.local(single_field);
        const inner = try f.local(tag_layout);
        const outer = try f.local(wrap_layout);
        const unwrapped = try f.local(tag_layout);
        const view = try f.local(single_field);
        const taken = try f.local(f.list);
        const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(view, 0), .next = try f.ret(taken) } }, .test_fixture);
        const project = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .tagPayloadStruct(if (nested) unwrapped else inner, 1, 1), .next = take } }, .test_fixture);
        const unwrap = try f.store.addCFStmt(.{ .assign_ref = .{ .target = unwrapped, .op = .tagPayloadStruct(outer, 1, 1), .next = project } }, .test_fixture);
        const wrap = try f.store.addCFStmt(.{ .assign_tag = .{ .target = outer, .variant_index = 1, .discriminant = 1, .payload = inner, .next = unwrap } }, .test_fixture);
        const make_tag = try f.store.addCFStmt(.{ .assign_tag = .{ .target = inner, .variant_index = 1, .discriminant = 1, .payload = record, .next = if (nested) wrap else project } }, .test_fixture);
        const body = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = make_tag } }, .test_fixture);
        _ = try f.proc(&.{list}, body, f.list);
        const rc = [_]bool{ true, true, true, true, true, true, true };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        takes.set(@backingInt(take));
        takes.set(@backingInt(project));
        takes.set(@backingInt(unwrap));
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, arc_sig.SigTable.all_owned, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expect(!uniqueness.unique.isSet(@backingInt(list)));
        try testing.expect(!uniqueness.unique.isSet(@backingInt(taken)));
        if (nested) try testing.expect(uniqueness.unique.isSet(@backingInt(unwrapped)));
    }
}

test "uniqueness: a call that consumes a loop's record does not make its result a holder of that record" {
    // list = []; record = { list }; state := record; loop:
    //   if flag { next = step(state); state := next; again }
    //   else { other = state; taken = other.0 (take); return taken }
    // The call takes the record it is given and defines `next` with a new
    // value, which is all the next round's `state` holds.
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
    const callee_param = try f.local(single_field);
    const step = try f.proc(&.{callee_param}, null, single_field);
    const flag = try f.local(.u64);
    const list = try f.local(f.list);
    const record = try f.local(single_field);
    const state = try f.local(single_field);
    const next = try f.local(single_field);
    const other = try f.local(single_field);
    const taken = try f.local(f.list);
    var join_ids = body_clone.JoinParamIndex.init(allocator);
    defer join_ids.deinit();
    const loop = join_ids.freshJoinPoint();

    const take = try f.store.addCFStmt(.{ .assign_ref = .{ .target = taken, .op = .field(other, 0), .next = try f.ret(taken) } }, .test_fixture);
    const leave = try f.store.addCFStmt(.{ .assign_ref = .{ .target = other, .op = .local(state), .next = take } }, .test_fixture);
    const again = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    const hand_on = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = next, .mode = .initialize_join_param, .next = again } }, .test_fixture);
    const stay = try f.call(next, step, &.{state}, hand_on);
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = stay }}),
        .default_branch = leave,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);
    const enter = try f.store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    const start = try f.store.addCFStmt(.{ .set_local = .{ .target = state, .value = record, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    const join = try f.store.addCFStmt(.{ .join = .{ .id = loop, .params = try f.store.addLocalSpan(&.{state}), .body = choose, .remainder = start } }, .test_fixture);
    const store = try f.store.addCFStmt(.{ .assign_struct = .{ .target = record, .fields = try f.store.addLocalSpan(&.{list}), .next = join } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = try f.store.addLocalSpan(&.{}), .next = store } }, .test_fixture);
    _ = try f.proc(&.{flag}, body, f.list);

    const rc = [_]bool{ true, false, true, true, true, true, true, true };
    var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
    defer borrowed.deinit(allocator);
    borrowed.set(@backingInt(other));
    var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer takes.deinit(allocator);
    takes.set(@backingInt(take));
    var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer retaining.deinit(allocator);
    // The callee's result and its field are unique when its argument is.
    const conditions = [_]arc_sig.RetCondition{ .{ .field = arc_sig.RetCondition.whole_value, .params = 1 }, .{ .field = 0, .params = 1 } };
    var sigs = [_]arc_sig.RcSig{ .all_owned, .all_owned };
    sigs[0].ret_conditions = .{ .start = 0, .len = conditions.len };
    const table = arc_sig.SigTable{ .sigs = &sigs, .ret_conditions = &conditions };
    var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, table, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
    defer uniqueness.deinit(allocator);
    try testing.expect(uniqueness.unique.isSet(@backingInt(taken)));
}

test "uniqueness: a kept read of a field is a holder of part of every container the field came through" {
    // pick(record) = { view = record; first = view.0; return first } or
    // count(record) = { view = record; first = view.0; return len(first) }.
    // A `first` the body returns holds a unit of its own, whether it is bound
    // owned or retained where it is returned, and is a second holder of part
    // of the record, so the record is no longer only read. A `first` that is
    // only measured is none.
    const testing = std.testing;
    const allocator = testing.allocator;
    const Read = enum { owned_returned, borrowed_returned, borrowed_measured };
    for ([_]Read{ .owned_returned, .borrowed_returned, .borrowed_measured }) |read_kind| {
        const kept = read_kind != .borrowed_measured;
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const record = try f.local(single_field);
        const view = try f.local(single_field);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        const use = if (kept) try f.ret(first) else try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = try f.ret(length),
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(view, 0), .next = use } }, .test_fixture);
        const alias = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(record), .next = read } }, .test_fixture);
        _ = try f.proc(&.{record}, alias, if (kept) f.list else .u64);
        const rc = [_]bool{ true, true, true, false };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(record));
        borrowed.set(@backingInt(view));
        if (read_kind != .owned_returned) borrowed.set(@backingInt(first));
        var sigs = [_]arc_sig.RcSig{.{ .borrowed_params = 1 }};
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(kept, uniqueness.shared_with_result.isSet(@backingInt(view)));
        try testing.expectEqual(kept, uniqueness.shared_with_result.isSet(@backingInt(record)));
        try testing.expect(!uniqueness.destroyed.isSet(@backingInt(record)));
    }
}

test "uniqueness: a kept view of a parameter's payload is a holder of part of the parameter" {
    // pick(tagged) = { copy = payload of tagged; first = copy.0 (take); return first } or
    // count(tagged) = { copy = payload of tagged; first = copy.0; return len(first) }.
    // A view that holds a unit of its own gives up a copy of each field
    // moved out of it, so the union is no longer only read. A view that
    // lends the payload to a read is no holder.
    const testing = std.testing;
    const allocator = testing.allocator;
    for ([_]bool{ false, true }) |kept| {
        var f = try UniquenessTest.init();
        defer f.deinit();
        const single_field = try f.layouts.putStructFields(&.{.{ .index = 0, .layout = f.list }});
        const tag_layout = try f.layouts.putTagUnion(&.{ try f.layouts.ensureZstLayout(), single_field });
        const tagged = try f.local(tag_layout);
        const copy = try f.local(single_field);
        const first = try f.local(f.list);
        const length = try f.local(.u64);
        const use = if (kept) try f.ret(first) else try f.store.addCFStmt(.{ .assign_low_level = .{
            .target = length,
            .op = .list_len,
            .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_len.rcEffect()),
            .args = try f.store.addLocalSpan(&.{first}),
            .next = try f.ret(length),
        } }, .test_fixture);
        const read = try f.store.addCFStmt(.{ .assign_ref = .{ .target = first, .op = .field(copy, 0), .next = use } }, .test_fixture);
        const peek = try f.store.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .tagPayloadStruct(tagged, 1, 1), .next = read } }, .test_fixture);
        _ = try f.proc(&.{tagged}, peek, if (kept) f.list else .u64);
        const rc = [_]bool{ true, true, true, false };
        var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
        defer borrowed.deinit(allocator);
        borrowed.set(@backingInt(tagged));
        var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer takes.deinit(allocator);
        if (kept) {
            takes.set(@backingInt(read));
        } else {
            borrowed.set(@backingInt(copy));
            borrowed.set(@backingInt(first));
        }
        var retaining = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
        defer retaining.deinit(allocator);
        var sigs = [_]arc_sig.RcSig{.{ .borrowed_params = 1 }};
        var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .{ .set = .{ .takes = &takes, .retaining_projections = &retaining } }, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer uniqueness.deinit(allocator);
        try testing.expectEqual(kept, uniqueness.shared_with_result.isSet(@backingInt(tagged)));
        try testing.expect(!uniqueness.consumed.isSet(@backingInt(tagged)));
    }
}

test "uniqueness workspace reanalyzes read-only signatures through borrowed views" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const source = try f.local(f.list);
    const view = try f.local(f.list);
    const ignored = try f.local(.i64);
    const param = try f.local(f.list);
    const callee = try f.proc(&.{param}, null, .i64);
    const ret = try f.ret(source);
    const call = try f.call(ignored, callee, &.{view}, ret);
    const alias = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(source), .next = call } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_list = .{ .target = source, .elems = try f.store.addLocalSpan(&.{}), .next = alias } }, .test_fixture);
    _ = try f.proc(&.{}, body, f.list);
    var statements = std.ArrayList(LIR.CFStmtId).empty;
    defer statements.deinit(allocator);
    try collectProcStatements(allocator, &f.store, body, &statements);
    var workspace = try UniquenessWorkspace.init(allocator, &f.store, &.{ &.{}, statements.items });
    defer workspace.deinit();
    const rc = [_]bool{ true, true, false, true };
    var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
    defer borrowed.deinit(allocator);
    borrowed.set(@backingInt(view));
    var sigs = [_]arc_sig.RcSig{ .{ .borrowed_params = 1 }, .all_owned };
    for ([_]arc_sig.ParamMask{ 0, 1, 0 }) |read_only| {
        sigs[0].read_only_params = read_only;
        const table = arc_sig.SigTable{ .sigs = &sigs };
        const actual = try workspace.analyze(&f.store, &rc, table, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed));
        var expected = try computeUniquenessDetailed(allocator, &f.store, &rc, table, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer expected.deinit(allocator);
        try UniquenessTest.expectSame(expected, actual);
        try testing.expectEqual(read_only != 0, actual.unique.isSet(@backingInt(source)));
        try testing.expect(!actual.consumed.isSet(@backingInt(view)));
    }
    try testing.expectEqual(@as(usize, 1), workspace.consumption.rebuilds);
    sigs[0].read_only_params = 1;
    for ([_]bool{ true, false, true }, 1..) |is_view, rebuilds| {
        borrowed.setValue(@backingInt(view), is_view);
        const table = arc_sig.SigTable{ .sigs = &sigs };
        const actual = try workspace.analyze(&f.store, &rc, table, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed));
        var reference = try computeUniquenessDetailed(allocator, &f.store, &rc, table, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
        defer reference.deinit(allocator);
        try UniquenessTest.expectSame(reference, actual);
        // An owned alias adds a holder before the source's return. Restoring
        // the borrowed view must remove that obsolete consumption contribution.
        try testing.expectEqual(is_view, actual.unique.isSet(@backingInt(source)));
        try testing.expectEqual(!is_view, actual.destroyed.isSet(@backingInt(source)));
        try testing.expect(!actual.consumed.isSet(@backingInt(view)));
        try testing.expectEqual(rebuilds, workspace.consumption.rebuilds);
    }
    sigs[0].borrowed_params = 0;
    const table = arc_sig.SigTable{ .sigs = &sigs };
    const owned = try workspace.analyze(&f.store, &rc, table, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed));
    var expected = try computeUniquenessDetailed(allocator, &f.store, &rc, table, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
    defer expected.deinit(allocator);
    try UniquenessTest.expectSame(expected, owned);
    try testing.expectEqual(@as(usize, 4), workspace.consumption.rebuilds);
    try testing.expect(owned.consumed.isSet(@backingInt(view)));
    try testing.expect(!owned.unique.isSet(@backingInt(source)));
}

/// Builds `list = []` followed by `alias = list` on each of two exclusive
/// arms, or, with `sequential`, twice on one path, and returns whether
/// `alias` keeps `list`'s unique birth.
fn aliasBornUniqueAfterRepeatedDefinitions(sequential: bool) SolveError!bool {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const flag = try f.local(.u64);
    const list = try f.local(f.list);
    const alias = try f.local(f.list);
    const ret = try f.ret(alias);
    const body = if (sequential) blk: {
        const second = try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(list), .next = ret } }, .test_fixture);
        break :blk try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(list), .next = second } }, .test_fixture);
    } else blk: {
        const first = try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(list), .next = ret } }, .test_fixture);
        const second = try f.store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(list), .next = try f.ret(alias) } }, .test_fixture);
        const branches = try f.store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = first }});
        break :blk try f.store.addCFStmt(.{ .switch_stmt = .{
            .cond = flag,
            .branches = branches,
            .default_branch = second,
            .default_is_cold = false,
            .continuation = null,
        } }, .test_fixture);
    };
    const entry = try f.store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = body } }, .test_fixture);
    _ = try f.proc(&.{flag}, entry, f.list);
    const rc = [_]bool{ false, true, true };
    var sigs = [_]arc_sig.RcSig{.all_owned};
    var borrowed = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, rc.len);
    defer borrowed.deinit(allocator);
    var uniqueness = try computeUniquenessDetailed(allocator, &f.store, &rc, .{ .sigs = &sigs }, null, null, null, true, &f.layouts, .none, UniquenessTest.borrowFacts(&borrowed), null, null);
    defer uniqueness.deinit(allocator);
    return uniqueness.born_unique.isSet(@backingInt(alias));
}

test "uniqueness: identical alias definitions on exclusive paths keep their source's birth" {
    // Emission unshares a suffix two paths reach into one copy per path, so
    // the emitted procedure binds one alias target on each arm.
    try std.testing.expect(try aliasBornUniqueAfterRepeatedDefinitions(false));
}

test "uniqueness: identical alias definitions on one path lose their source's birth" {
    // The second definition reads the source after the first moved its unit.
    try std.testing.expect(!try aliasBornUniqueAfterRepeatedDefinitions(true));
}

test "uniqueness fixed point propagates fresh returns through a call diamond and chain" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const fresh = try f.local(f.list);
    const leaf_ret = try f.ret(fresh);
    const leaf_body = try f.store.addCFStmt(.{ .assign_list = .{ .target = fresh, .elems = try f.store.addLocalSpan(&.{}), .next = leaf_ret } }, .test_fixture);
    const leaf = try f.proc(&.{}, leaf_body, f.list);
    var branches: [2]LIR.LirProcSpecId = undefined;
    for (&branches) |*branch| {
        const result = try f.local(f.list);
        branch.* = try f.proc(&.{}, try f.call(result, leaf, &.{}, try f.ret(result)), f.list);
    }
    const left = try f.local(f.list);
    const right = try f.local(f.list);
    const pair = try f.local(f.pair);
    const ret = try f.ret(pair);
    const make_pair = try f.store.addCFStmt(.{ .assign_struct = .{ .target = pair, .fields = try f.store.addLocalSpan(&.{ left, right }), .next = ret } }, .test_fixture);
    const right_call = try f.call(right, branches[1], &.{}, make_pair);
    var chain = try f.proc(&.{}, try f.call(left, branches[0], &.{}, right_call), f.pair);
    for (0..8) |_| {
        const result = try f.local(f.pair);
        chain = try f.proc(&.{}, try f.call(result, chain, &.{}, try f.ret(result)), f.pair);
    }
    const rc = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc);
    @memset(rc, true);
    const builds_before = @import("use_order.zig").topology_builds;
    const rounds_before = uniqueness_analysis_rounds;
    var solution = try solve(allocator, &f.store, &f.layouts, rc, &.{}, true);
    defer solution.deinit();
    try testing.expectEqual(@as(usize, 1), @import("use_order.zig").topology_builds - builds_before);
    const solve_rounds = uniqueness_analysis_rounds - rounds_before;
    try testing.expect(solve_rounds > 8);
    for (solution.sigs) |sig| try testing.expect(sig.ret_unique);
    try testing.expectEqual(@as(u64, 3), solution.sigOf(chain).ret_unique_fields);
    try testing.expect(solution.isUnique(fresh));
    // Even settled signatures must receive the mandatory post-take analysis,
    // over the structure the first settlement retained on the solution.
    const settled_rounds = uniqueness_analysis_rounds;
    try settleUniquenessWithOptions(allocator, &f.store, &f.layouts, rc, &solution, .stamped, true, .{});
    try testing.expectEqual(@as(usize, 1), @import("use_order.zig").topology_builds - builds_before);
    try testing.expectEqual(solve_rounds, uniqueness_analysis_rounds - settled_rounds);
    try testing.expectEqual(@as(u64, 3), solution.sigOf(chain).ret_unique_fields);
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, rc, &solution, .none, &metrics);
}

/// Only the fields settlement owns are copied; binding/topology facts remain
/// frozen and borrowed from the fixture's solved base solution.
const UniquenessOracleState = struct {
    solution: Solution,

    fn init(source: *const Solution) SolveError!@This() {
        const allocator = std.testing.allocator;
        var result = source.*;
        result.sigs = try allocator.dupe(arc_sig.RcSig, source.sigs);
        errdefer allocator.free(result.sigs);
        result.ret_conditions = try allocator.dupe(arc_sig.RetCondition, source.ret_conditions);
        errdefer allocator.free(result.ret_conditions);
        result.unique_seed_masks = try allocator.dupe(arc_sig.ParamMask, source.unique_seed_masks);
        errdefer allocator.free(result.unique_seed_masks);
        result.unique = try source.unique.clone(allocator);
        errdefer result.unique.deinit(allocator);
        result.unique_born = try source.unique_born.clone(allocator);
        errdefer result.unique_born.deinit(allocator);
        result.unique_destroyed = try source.unique_destroyed.clone(allocator);
        errdefer result.unique_destroyed.deinit(allocator);
        result.unique_conds = try allocator.dupe(arc_sig.ParamMask, source.unique_conds);
        errdefer allocator.free(result.unique_conds);
        return .{ .solution = result };
    }

    fn deinit(self: *@This()) void {
        const allocator = std.testing.allocator;
        allocator.free(self.solution.sigs);
        allocator.free(self.solution.ret_conditions);
        allocator.free(self.solution.unique_seed_masks);
        self.solution.unique.deinit(allocator);
        self.solution.unique_born.deinit(allocator);
        self.solution.unique_destroyed.deinit(allocator);
        allocator.free(self.solution.unique_conds);
    }

    fn resetCapabilities(solution: *Solution) void {
        for (solution.sigs) |*sig| {
            sig.read_only_params = 0;
            sig.ret_unique = false;
            sig.ret_unique_fields = 0;
            sig.ret_conditions = .empty;
        }
        @memset(solution.unique_seed_masks, 0);
    }

    fn compare(f: *const UniquenessTest, rc: []const bool, solution: *Solution, takes: TakeSource, metrics: *UniquenessMetrics) (SolveError || error{TestExpectedEqual})!void {
        var oracle = try init(solution);
        defer oracle.deinit();
        try settleUniquenessOracle(std.testing.allocator, &f.store, &f.layouts, rc, &oracle.solution, takes, true);
        try settleUniquenessWithOptions(std.testing.allocator, &f.store, &f.layouts, rc, solution, takes, true, .{ .metrics = metrics });
        // Includes every signature field and exact flat span/row ordering.
        try std.testing.expectEqualDeep(oracle.solution.sigs, solution.sigs);
        try std.testing.expectEqualDeep(oracle.solution.ret_conditions, solution.ret_conditions);
        try std.testing.expectEqualSlices(arc_sig.ParamMask, oracle.solution.unique_seed_masks, solution.unique_seed_masks);
        try std.testing.expectEqualSlices(arc_sig.ParamMask, oracle.solution.unique_conds, solution.unique_conds);
        for (0..solution.unique.bit_length) |raw| {
            try std.testing.expectEqual(oracle.solution.unique.isSet(raw), solution.unique.isSet(raw));
            try std.testing.expectEqual(oracle.solution.unique_born.isSet(raw), solution.unique_born.isSet(raw));
            try std.testing.expectEqual(oracle.solution.unique_destroyed.isSet(raw), solution.unique_destroyed.isSet(raw));
        }
    }
};

test "component uniqueness preserves shared RC definitions shared statements and bodyless argument positions" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const shared = try f.local(f.list);
    const bodyless = try f.local(f.list);
    const scalar = try f.local(.i64);
    for (0..2) |_| {
        const body = try f.store.addCFStmt(.{ .assign_list = .{
            .target = shared,
            .elems = try f.store.addLocalSpan(&.{}),
            .next = try f.ret(shared),
        } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
    }
    _ = try f.proc(&.{ scalar, shared }, null, f.list);
    _ = try f.proc(&.{bodyless}, null, f.list);
    // A shared scalar is not an ownership overlap.
    for (0..2) |_| _ = try f.proc(&.{scalar}, try f.ret(scalar), .i64);
    // Sharing a statement is an overlap even without an RC local.
    const shared_body = try f.ret(scalar);
    for (0..2) |_| _ = try f.proc(&.{scalar}, shared_body, .i64);
    // The last proc's shared argument position wins, just as in the global
    // parameter scan; component formation must not reorder these definitions.
    _ = try f.proc(&.{shared}, null, f.list);
    const rc = [_]bool{ true, true, false };
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    try std.testing.expectEqual(@as(u64, 5), metrics.components);
    try std.testing.expectEqual(@as(u64, 5), metrics.component_runs);
    try std.testing.expectEqual(@as(u64, 2), metrics.local_visits);
    try std.testing.expectEqual(@as(u64, 7), metrics.statement_visits);
    try std.testing.expect(solution.unique_born.isSet(@backingInt(bodyless)));
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.unique_conds[@backingInt(bodyless)]);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.unique_conds[@backingInt(shared)]);
    // A pinned signature's capabilities and conditional rows are contracts
    // (an external proc's come from its cache entry): settlement keeps them
    // rather than inferring them.
    allocator.free(solution.ret_conditions);
    solution.ret_conditions = try allocator.dupe(arc_sig.RetCondition, &.{.{ .field = 0, .params = 1 }});
    solution.sigs[3].ret_conditions = .{ .start = 0, .len = 1 };
    solution.sigs[3].read_only_params = 1;
    solution.sigs[3].ret_unique = true;
    solution.sigs[3].ret_unique_fields = 1;
    metrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    const kept_rows = solution.sigTable().retConditionsOf(solution.sigs[3]);
    try std.testing.expectEqual(@as(usize, 1), kept_rows.len);
    try std.testing.expectEqual(@as(u8, 0), kept_rows[0].field);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), kept_rows[0].params);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.sigs[3].read_only_params);
    try std.testing.expect(solution.sigs[3].ret_unique);
    try std.testing.expectEqual(@as(u64, 1), solution.sigs[3].ret_unique_fields);
}

test "component uniqueness analyzes each component of a long chain once" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const leaf = try f.local(f.list);
    const birth = try f.store.addCFStmt(.{ .assign_list = .{
        .target = leaf,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = try f.ret(leaf),
    } }, .test_fixture);
    var callee = try f.proc(&.{}, birth, f.list);
    for (0..6) |_| {
        const local = try f.local(f.list);
        callee = try f.proc(&.{}, try f.call(local, callee, &.{}, try f.ret(local)), f.list);
    }
    for (0..10) |_| {
        const local = try f.local(f.list);
        const body = try f.store.addCFStmt(.{ .assign_list = .{
            .target = local,
            .elems = try f.store.addLocalSpan(&.{}),
            .next = try f.ret(local),
        } }, .test_fixture);
        _ = try f.proc(&.{}, body, f.list);
    }
    const rc = @as([17]bool, @splat(true));
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    // Callees settle before their callers, so no component is analyzed twice.
    try std.testing.expectEqual(@as(u64, 17), metrics.components);
    try std.testing.expectEqual(@as(u64, 17), metrics.component_runs);
    try std.testing.expectEqual(@as(u64, 17), metrics.local_visits);
    try std.testing.expectEqual(@as(u64, 34), metrics.statement_visits);
    for (solution.sigs) |sig| try std.testing.expect(sig.ret_unique);
    const waves = metrics.signature_waves;
    metrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .stamped, &metrics);
    try std.testing.expectEqual(@as(u64, 17), metrics.component_runs);
    try std.testing.expectEqual(waves, metrics.signature_waves);
}

test "component uniqueness ignores offset-only return condition changes" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    var params: [4]LIR.LocalId = undefined;
    var procs: [4]LIR.LirProcSpecId = undefined;
    for (&params, &procs) |*param, *proc| {
        param.* = try f.local(f.list);
        proc.* = try f.proc(&.{param.*}, null, f.list);
    }
    f.store.setProcSpecBody(procs[1], try f.ret(params[1]));
    f.store.setProcSpecBody(procs[2], try f.ret(params[2]));
    for ([_]usize{ 0, 3 }, [_]usize{ 2, 1 }) |caller, callee| {
        const result = try f.local(f.list);
        f.store.setProcSpecBody(procs[caller], try f.call(result, procs[callee], &.{params[caller]}, try f.ret(result)));
    }
    const rc = @as([6]bool, @splat(true));
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    // Owned inputs transfer their unit into the conditional-return edge, and
    // every binding then owns its own unit.
    for (solution.sigs) |*sig| {
        sig.borrowed_params = 0;
        sig.ret_mode = .owned;
    }
    solution.borrowed.unsetAll();
    for (solution.leader, 0..) |*leader, index| leader.* = @intCast(index);
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    try std.testing.expectEqual(@as(u64, 4), metrics.components);
    try std.testing.expectEqual(@as(u64, 2), metrics.signature_waves);
    try std.testing.expectEqual(@as(u64, 4), metrics.component_runs);
    for (solution.sigs, 0..) |sig, index| {
        try std.testing.expectEqual(@as(u32, @intCast(index)), sig.ret_conditions.start);
        try std.testing.expectEqual(@as(u32, 1), sig.ret_conditions.len);
    }
}

test "component uniqueness read-only return refinement revives a borrowed-view lender" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const source = try f.local(f.list);
    const view = try f.local(f.list);
    const ignored = try f.local(.i64);
    const param = try f.local(f.list);
    const scalar = try f.local(.i64);
    const callee_body = try f.store.addCFStmt(.{ .assign_literal = .{
        .target = scalar,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .i64 } },
        .next = try f.ret(scalar),
    } }, .test_fixture);
    const callee = try f.proc(&.{param}, callee_body, .i64);
    const call = try f.call(ignored, callee, &.{view}, try f.ret(source));
    const alias = try f.store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(source), .next = call } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .assign_list = .{
        .target = source,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = alias,
    } }, .test_fixture);
    _ = try f.proc(&.{}, body, f.list);
    const rc = [_]bool{ true, true, false, true, false };
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    try std.testing.expect(solution.borrowed.isSet(@backingInt(view)));
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    try std.testing.expectEqual(@as(u64, 2), metrics.components);
    try std.testing.expectEqual(@as(u64, 2), metrics.component_runs);
    try std.testing.expectEqual(@as(u64, 2), metrics.signature_waves);
    try std.testing.expect(solution.isUnique(source));
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.sigs[@backingInt(callee)].read_only_params);
}

test "component uniqueness recursive conditional fields restart after committed takes" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const param = try f.local(f.list);
    const called = try f.local(f.list);
    const pair = try f.local(f.pair);
    const taken = try f.local(f.list);
    const scalar = try f.local(.i64);
    const proc = try f.proc(&.{param}, null, f.list);
    const ret = try f.ret(taken);
    const read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = taken,
        .op = .field(pair, 0),
        .next = ret,
    } }, .test_fixture);
    const aggregate = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try f.store.addLocalSpan(&.{ called, scalar }),
        .next = read,
    } }, .test_fixture);
    f.store.setProcSpecBody(proc, try f.call(called, proc, &.{param}, aggregate));
    // The aggregate-producing peer exercises semantic field rows separately.
    // It wraps its parameter's own allocation, moved through an operation
    // that consumes it, so the pair owns the parameter's unit and the
    // return is owned.
    const field_param = try f.local(f.list);
    const returned_pair = try f.local(f.pair);
    const moved = try f.local(f.list);
    const wrap = try f.store.addCFStmt(.{ .assign_struct = .{
        .target = returned_pair,
        .fields = try f.store.addLocalSpan(&.{ moved, scalar }),
        .next = try f.ret(returned_pair),
    } }, .test_fixture);
    const field_body = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = moved,
        .op = .list_reverse,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.RcEffect.consumesArgsReturningConsumedArgs(1)),
        .args = try f.store.addLocalSpan(&.{field_param}),
        .next = wrap,
    } }, .test_fixture);
    const field_proc = try f.proc(&.{field_param}, field_body, f.pair);
    const rc = [_]bool{ true, true, true, true, false, true, true, true };
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    for (solution.sigs) |*sig| {
        sig.borrowed_params = 0;
        sig.ret_mode = .owned;
    }
    UniquenessOracleState.resetCapabilities(&solution);
    // A previously proved recursive contract is an input to this settlement.
    allocator.free(solution.ret_conditions);
    solution.ret_conditions = try allocator.dupe(arc_sig.RetCondition, &.{.{
        .field = arc_sig.RetCondition.whole_value,
        .params = 1,
    }});
    solution.sigs[@backingInt(proc)].ret_conditions = .{ .start = 0, .len = 1 };
    var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer takes.deinit(allocator);
    takes.set(@backingInt(read));
    var no_projections = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer no_projections.deinit(allocator);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .{ .set = .{ .takes = &takes, .retaining_projections = &no_projections } }, &metrics);
    try std.testing.expectEqual(@as(u64, 2), metrics.components);
    try std.testing.expect(solution.unique_born.isSet(@backingInt(taken)));
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.unique_conds[@backingInt(taken)]);
    const field_rows = solution.sigTable().retConditionsOf(solution.sigs[@backingInt(field_proc)]);
    try std.testing.expectEqual(@as(usize, 1), field_rows.len);
    try std.testing.expectEqual(@as(u32, 0), field_rows[0].field);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), field_rows[0].params);
    metrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    try std.testing.expect(!solution.unique_born.isSet(@backingInt(taken)));
    // Clearing the recursive row dirties its own component, not the field peer.
    try std.testing.expectEqual(@as(u64, 3), metrics.component_runs);
    try std.testing.expectEqual(@as(u64, 2), metrics.signature_waves);
}

test "component uniqueness inventories join parameters incoming transfers and nonzero seeds without frames" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const param = try f.local(f.list);
    const joined = try f.local(f.list);
    const result = try f.local(f.list);
    const mutate = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = result,
        .op = .list_reverse,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.RcEffect.runtimeUniqueness(1)),
        .args = try f.store.addLocalSpan(&.{joined}),
        .next = try f.ret(result),
    } }, .test_fixture);
    var join_ids = body_clone.JoinParamIndex.init(allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const incoming = try f.store.addCFStmt(.{ .set_local = .{
        .target = joined,
        .value = param,
        .mode = .initialize_join_param,
        .next = jump,
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{joined}),
        .body = mutate,
        .remainder = incoming,
    } }, .test_fixture);
    const proc = try f.proc(&.{param}, body, f.list);
    const rc = @as([3]bool, @splat(true));
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .none, &metrics);
    try std.testing.expectEqual(@as(u64, 1), metrics.components);
    try std.testing.expectEqual(@as(u64, 3), metrics.local_visits);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.unique_seed_masks[@backingInt(proc)]);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 1), solution.unique_conds[@backingInt(joined)]);
}

test "uniqueness seed masks compose through direct calls" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    // leaf(p) checks p; middle(a, b) hands b to leaf; top(x, y) hands x
    // to middle's second position. Each mask names the position whose seed
    // the check at the end of the chain would answer.
    const param = try f.local(f.list);
    const reversed = try f.local(f.list);
    const leaf = try f.proc(&.{param}, try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = reversed,
        .op = .list_reverse,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.RcEffect.runtimeUniqueness(1)),
        .args = try f.store.addLocalSpan(&.{param}),
        .next = try f.ret(reversed),
    } }, .test_fixture), f.list);
    const a = try f.local(f.list);
    const b = try f.local(f.list);
    const middle_result = try f.local(f.list);
    const middle = try f.proc(&.{ a, b }, try f.call(middle_result, leaf, &.{b}, try f.ret(middle_result)), f.list);
    const x = try f.local(f.list);
    const y = try f.local(f.list);
    const top_result = try f.local(f.list);
    const top = try f.proc(&.{ x, y }, try f.call(top_result, middle, &.{ y, x }, try f.ret(top_result)), f.list);
    const rc = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc);
    @memset(rc, true);
    var solution = try solve(allocator, &f.store, &f.layouts, rc, &.{}, true);
    defer solution.deinit();
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 0b01), solution.unique_seed_masks[@backingInt(leaf)]);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 0b10), solution.unique_seed_masks[@backingInt(middle)]);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 0b01), solution.unique_seed_masks[@backingInt(top)]);
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, rc, &solution, .none, &metrics);
    try std.testing.expectEqual(@as(arc_sig.ParamMask, 0b01), solution.unique_seed_masks[@backingInt(top)]);
}

test "uniqueness keeps the origin of a result each branch assigns and returns" {
    // An `if` whose value the procedure returns assigns its result in each
    // branch and returns it there: one branch aliases a fresh list, the
    // other builds one. Whichever branch ran, the returned value is fresh.
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const flag = try f.local(.u8);
    const fresh = try f.local(f.list);
    const result = try f.local(f.list);
    const aliased = try f.store.addCFStmt(.{ .assign_list = .{
        .target = fresh,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = try f.store.addCFStmt(.{ .assign_ref = .{ .target = result, .op = .local(fresh), .next = try f.ret(result) } }, .test_fixture),
    } }, .test_fixture);
    const built = try f.store.addCFStmt(.{ .assign_list = .{ .target = result, .elems = try f.store.addLocalSpan(&.{}), .next = try f.ret(result) } }, .test_fixture);
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = aliased }}),
        .default_branch = built,
        .continuation = null,
    } }, .test_fixture);
    const proc = try f.proc(&.{flag}, choose, f.list);

    const rc = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc);
    @memset(rc, true);
    rc[@backingInt(flag)] = false;
    var solution = try solve(allocator, &f.store, &f.layouts, rc, &.{}, true);
    defer solution.deinit();
    try settleUniquenessWithOptions(allocator, &f.store, &f.layouts, rc, &solution, .stamped, true, .{});
    try std.testing.expect(solution.sigOf(proc).ret_unique);
}

test "uniqueness keeps the fields of a record each branch assigns and returns" {
    // One branch returns a callee's fresh pair and the other builds a fresh
    // pair, each assigning the returned result directly: both fields are
    // fresh on either branch.
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const callee_first = try f.local(f.list);
    const callee_second = try f.local(f.list);
    const callee_pair = try f.local(f.pair);
    const callee_body = try f.store.addCFStmt(.{ .assign_list = .{
        .target = callee_first,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = try f.store.addCFStmt(.{ .assign_list = .{
            .target = callee_second,
            .elems = try f.store.addLocalSpan(&.{}),
            .next = try f.store.addCFStmt(.{ .assign_struct = .{ .target = callee_pair, .fields = try f.store.addLocalSpan(&.{ callee_first, callee_second }), .next = try f.ret(callee_pair) } }, .test_fixture),
        } }, .test_fixture),
    } }, .test_fixture);
    const callee = try f.proc(&.{}, callee_body, f.pair);

    const flag = try f.local(.u8);
    const first = try f.local(f.list);
    const second = try f.local(f.list);
    const result = try f.local(f.pair);
    const from_call = try f.call(result, callee, &.{}, try f.ret(result));
    const built = try f.store.addCFStmt(.{ .assign_list = .{
        .target = first,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = try f.store.addCFStmt(.{ .assign_list = .{
            .target = second,
            .elems = try f.store.addLocalSpan(&.{}),
            .next = try f.store.addCFStmt(.{ .assign_struct = .{ .target = result, .fields = try f.store.addLocalSpan(&.{ first, second }), .next = try f.ret(result) } }, .test_fixture),
        } }, .test_fixture),
    } }, .test_fixture);
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = built }}),
        .default_branch = from_call,
        .continuation = null,
    } }, .test_fixture);
    const proc = try f.proc(&.{flag}, choose, f.pair);

    const rc = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc);
    @memset(rc, true);
    rc[@backingInt(flag)] = false;
    var solution = try solve(allocator, &f.store, &f.layouts, rc, &.{}, true);
    defer solution.deinit();
    try settleUniquenessWithOptions(allocator, &f.store, &f.layouts, rc, &solution, .stamped, true, .{});
    try std.testing.expect(solution.sigOf(callee).ret_unique);
    try std.testing.expectEqual(@as(u64, 0b11), solution.sigOf(callee).ret_unique_fields);
    try std.testing.expect(solution.sigOf(proc).ret_unique);
    try std.testing.expectEqual(@as(u64, 0b11), solution.sigOf(proc).ret_unique_fields);
}

test "uniqueness vetoes a join cell's field that a call definition does not vouch for" {
    // Repro for https://github.com/roc-lang/roc/issues/12127: a cell is either
    // a fresh pair or a callee's fresh pair whose first field is an element
    // still held by the callee's list argument. The callee's result is born
    // unique as a whole, but only its second field is, so the cell's first
    // field is unique on neither definition and a take of it is not either.
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const lists = try f.layouts.insertList(f.list);

    const callee_lists = try f.local(lists);
    const callee_index = try f.local(.u64);
    const elem = try f.local(f.list);
    const fresh = try f.local(f.list);
    const built = try f.local(f.pair);
    const make_pair = try f.store.addCFStmt(.{ .assign_struct = .{ .target = built, .fields = try f.store.addLocalSpan(&.{ elem, fresh }), .next = try f.ret(built) } }, .test_fixture);
    const make_fresh = try f.store.addCFStmt(.{ .assign_list = .{ .target = fresh, .elems = try f.store.addLocalSpan(&.{}), .next = make_pair } }, .test_fixture);
    const get = try f.store.addCFStmt(.{ .assign_low_level = .{
        .target = elem,
        .op = .list_get_unsafe,
        .rc_effect = try f.store.addRcEffect(LIR.LowLevel.list_get_unsafe.rcEffect()),
        .args = try f.store.addLocalSpan(&.{ callee_lists, callee_index }),
        .next = make_fresh,
    } }, .test_fixture);
    const callee = try f.proc(&.{ callee_lists, callee_index }, get, f.pair);

    const caller_lists = try f.local(lists);
    const caller_index = try f.local(.u64);
    const flag = try f.local(.u8);
    const cell = try f.local(f.pair);
    const first = try f.local(f.list);
    const own_first = try f.local(f.list);
    const own_second = try f.local(f.list);
    var join_ids = body_clone.JoinParamIndex.init(allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();
    const take = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = first,
        .op = .field(cell, 0),
        .extra = try f.store.addOptionalStmtRow(LIR.RefExtra, .{
            .take_kind = .take,
        }),
        .next = try f.ret(first),
    } }, .test_fixture);
    const jump = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    const from_call = try f.call(cell, callee, &.{ caller_lists, caller_index }, jump);
    const own_pair = try f.store.addCFStmt(.{ .assign_struct = .{ .target = cell, .fields = try f.store.addLocalSpan(&.{ own_first, own_second }), .next = jump } }, .test_fixture);
    const own_lists = try f.store.addCFStmt(.{ .assign_list = .{
        .target = own_first,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = try f.store.addCFStmt(.{ .assign_list = .{ .target = own_second, .elems = try f.store.addLocalSpan(&.{}), .next = own_pair } }, .test_fixture),
    } }, .test_fixture);
    const choose = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = own_lists }}),
        .default_branch = from_call,
        .continuation = null,
    } }, .test_fixture);
    const join = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{cell}),
        .body = take,
        .remainder = choose,
    } }, .test_fixture);
    _ = try f.proc(&.{ caller_lists, caller_index, flag }, join, f.list);

    const rc = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc);
    @memset(rc, true);
    for ([_]LIR.LocalId{ callee_index, caller_index, flag }) |scalar| rc[@backingInt(scalar)] = false;
    var solution = try solve(allocator, &f.store, &f.layouts, rc, &.{}, true);
    defer solution.deinit();
    try settleUniquenessWithOptions(allocator, &f.store, &f.layouts, rc, &solution, .stamped, true, .{});
    try std.testing.expect(solution.sigOf(callee).ret_unique);
    try std.testing.expectEqual(@as(u64, 0b10), solution.sigOf(callee).ret_unique_fields);
    try std.testing.expect(!solution.isUniqueUnder(first, std.math.maxInt(arc_sig.ParamMask)));
    UniquenessOracleState.resetCapabilities(&solution);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, rc, &solution, .stamped, &metrics);
    try std.testing.expect(!solution.isUniqueUnder(first, std.math.maxInt(arc_sig.ParamMask)));
}

test "uniqueness gives a tail loop parameter no field origins from its back edge alone" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    // A tail-recursive procedure's parameter doubles as its loop's join
    // parameter: the entry edge carries the caller's value implicitly, and
    // only the back edge stores fresh fields into it.
    const param = try f.local(f.pair);
    const flag = try f.local(.u8);
    const taken = try f.local(f.list);
    const fresh = try f.local(f.list);
    const other = try f.local(f.list);
    const next = try f.local(f.pair);
    var join_ids = body_clone.JoinParamIndex.init(allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();
    const read = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = taken,
        .op = .field(param, 0),
        .next = try f.ret(taken),
    } }, .test_fixture);
    const back_edge = try f.store.addCFStmt(.{ .set_local = .{
        .target = param,
        .value = next,
        .mode = .initialize_join_param,
        .next = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
    } }, .test_fixture);
    const rebuild = try f.store.addCFStmt(.{ .assign_list = .{
        .target = fresh,
        .elems = try f.store.addLocalSpan(&.{}),
        .next = try f.store.addCFStmt(.{ .assign_list = .{
            .target = other,
            .elems = try f.store.addLocalSpan(&.{}),
            .next = try f.store.addCFStmt(.{ .assign_struct = .{
                .target = next,
                .fields = try f.store.addLocalSpan(&.{ fresh, other }),
                .next = back_edge,
            } }, .test_fixture),
        } }, .test_fixture),
    } }, .test_fixture);
    const body = try f.store.addCFStmt(.{ .switch_stmt = .{
        .cond = flag,
        .branches = try f.store.addCFSwitchBranches(&.{.{ .value = 1, .body = read }}),
        .default_branch = rebuild,
        .continuation = null,
    } }, .test_fixture);
    const loop = try f.store.addCFStmt(.{ .join = .{
        .id = join_id,
        .params = try f.store.addLocalSpan(&.{param}),
        .body = body,
        .remainder = try f.store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture),
    } }, .test_fixture);
    _ = try f.proc(&.{ param, flag }, loop, f.list);
    const rc = [_]bool{ true, false, true, true, true, true };
    var solution = try solve(allocator, &f.store, &f.layouts, &rc, &.{}, true);
    defer solution.deinit();
    UniquenessOracleState.resetCapabilities(&solution);
    var takes = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer takes.deinit(allocator);
    takes.set(@backingInt(read));
    var no_projections = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, f.store.cfStmtCount());
    defer no_projections.deinit(allocator);
    var metrics: UniquenessMetrics = .{};
    try UniquenessOracleState.compare(&f, &rc, &solution, .{ .set = .{ .takes = &takes, .retaining_projections = &no_projections } }, &metrics);
    // On the first iteration the field is whatever the caller stored, so a
    // take of it is not a unique birth under any seed.
    try std.testing.expect(!solution.unique_born.isSet(@backingInt(taken)));
}

test "ARC shared predicates have one definition across the ARC stage" {
    // Solve, dismantle, insertion, and certification must agree on these
    // predicates exactly, so each has a single owner the others import.
    const Module = struct { name: []const u8, source: []const u8 };
    const modules = [_]Module{
        .{ .name = "arc_sig.zig", .source = @embedFile("arc_sig.zig") },
        .{ .name = "arc_solve.zig", .source = @embedFile("arc_solve.zig") },
        .{ .name = "arc_dismantle.zig", .source = @embedFile("arc_dismantle.zig") },
        .{ .name = "arc.zig", .source = @embedFile("arc.zig") },
        .{ .name = "arc_certify.zig", .source = @embedFile("arc_certify.zig") },
    };
    // Names only: the declaration text is assembled at comptime so this test's
    // own source never matches it.
    const Predicate = struct { name: []const u8, owner: []const u8 };
    const predicates = [_]Predicate{
        .{ .name = "computeLocalContainsRefcounted", .owner = "arc_solve.zig" },
        .{ .name = "findOutcomeRefinement", .owner = "arc_solve.zig" },
        .{ .name = "outcomeMaskForValue", .owner = "arc_sig.zig" },
        .{ .name = "defaultOutcomeMask", .owner = "arc_sig.zig" },
        .{ .name = "defaultOutcomeConflict", .owner = "arc_sig.zig" },
    };
    inline for (predicates) |predicate| {
        const decl = "fn " ++ predicate.name ++ "(";
        for (modules) |module| {
            const expected: usize = if (std.mem.eql(u8, module.name, predicate.owner)) 1 else 0;
            try std.testing.expectEqual(expected, std.mem.count(u8, module.source, decl));
        }
    }
}

/// Whether a direct call from `caller` to `callee` may demand an ownership
/// variant of `callee`: the two share an emission unit (design.md "Mode
/// Specialization", emission units). A call across units adapts to the
/// callee's solved base signature, except that it may demand an outcome
/// variant the callee's object publishes (`Solution.outcomeSpanForCall`).
pub fn sharesEmissionUnit(store: *const LirStore, caller: LIR.LirProcSpecId, callee: LIR.LirProcSpecId) bool {
    return LIR.EmissionUnit.shares(store.getProcSpecImmediate(caller).emission_unit, store.getProcSpecImmediate(callee).emission_unit);
}

test "uniqueness never treats a completed static list as a fresh allocation" {
    const allocator = std.testing.allocator;
    var f = try UniquenessTest.init();
    defer f.deinit();
    const initialized = try f.local(f.list);
    const initializer = try f.proc(&.{}, try f.store.addCFStmt(.{ .assign_list = .{
        .target = initialized,
        .elems = .empty(),
        .next = try f.ret(initialized),
    } }, .test_fixture), f.list);
    const slot = try f.staticData(initializer, f.list);
    const read = try f.local(f.list);
    const alias = try f.local(f.list);
    const copy = try f.store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(read),
        .next = try f.ret(alias),
    } }, .test_fixture);
    const literal = try f.store.addCFStmt(.{ .assign_literal = .{
        .target = read,
        .value = .{ .static_data = .{ .id = slot } },
        .next = copy,
    } }, .test_fixture);
    const root = try f.proc(&.{}, literal, f.list);
    const rc = try allocator.alloc(bool, f.store.localCount());
    defer allocator.free(rc);
    @memset(rc, true);
    var solution = try solve(allocator, &f.store, &f.layouts, rc, &.{root}, true);
    defer solution.deinit();
    try std.testing.expect(!solution.isUniqueUnder(read, std.math.maxInt(arc_sig.ParamMask)));
    try std.testing.expect(!solution.isUniqueUnder(alias, std.math.maxInt(arc_sig.ParamMask)));
    try std.testing.expect(!solution.sigOf(root).ret_unique);
}
