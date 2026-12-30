//! This module implements Hindley-Milner style type unification with extensions for:
//!
//! * flex/rigid variables
//! * type aliases
//! * tuples
//! * builtins (List, Str, Box, etc)
//! * functions
//! * extensible row-based record types
//! * extensible tag unions
//! * custom, nominal types
//! * numbers (polymorphic & compacted)
//! * effect and purity tracking
//!
//! The primary entrypoint is `unify`, which takes two type variables (`Var`) and attempts
//! to unify their structure in the given `Store`, using a mutable `Scratch` context
//! to hold intermediate buffers and allocations.
//!
//! The `Scratch` struct is designed to be reused across many unification calls.
//! It owns internal scratch buffers for record fields, shared fields, and fresh variables.
//!
//! Each call to `unify` will reset the scratch buffer. If the unification succeeds,
//! the caller can access `scratch.fresh_vars` to retrieve all type variables created
//! during that unification pass. These fresh variables are useful for later type
//! generalization, let-binding, or monomorphization.
//!
//! NOTE: Subsequent calls to `unify` will reset `fresh_vars`. It is up to the caller
//! to use/store them if necessary.
//!
//! ### Example
//!
//! ```zig
//! const result = unify(&types_store, &scratch, a_var, b_var);
//! if (result == .unified) {
//!     for (scratch.fresh_vars.items()) |fresh| {
//!         // handle fresh type variable `fresh.var_`, created at `fresh.rank`
//!     }
//! }
//! ```
//!
//! After use, the scratch buffer should either be deinited or reused in
//! subsequent unification runs.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const tracy = @import("tracy");
const collections = @import("collections");
const types_mod = @import("types");
const instantiate_mod = types_mod.instantiate;
const problem_mod = @import("problem.zig");
const occurs = @import("occurs.zig");
const snapshot_mod = @import("snapshot.zig");

const Ident = base.Ident;
const MkSafeList = collections.SafeList;
const Allocator = std.mem.Allocator;

const ResolvedVarDescs = types_mod.ResolvedVarDescs;
const ResolvedVarDesc = types_mod.ResolvedVarDesc;
const ResolvedVarWord = types_mod.Store.ResolvedVarWord;
const MergeSide = types_mod.Store.MergeSide;

const Var = types_mod.Var;
const Rank = types_mod.Rank;
const Flex = types_mod.Flex;
const Rigid = types_mod.Rigid;
const Content = types_mod.Content;
const Alias = types_mod.Alias;
const NominalType = types_mod.NominalType;
const FlatType = types_mod.FlatType;
const Tuple = types_mod.Tuple;
const Func = types_mod.Func;
const RecordField = types_mod.RecordField;
const RecordFieldPresence = types_mod.RecordField.Presence;
const TagUnion = types_mod.TagUnion;
const Tag = types_mod.Tag;
const TwoTags = types_mod.TwoTags;
const StaticDispatchConstraint = types_mod.StaticDispatchConstraint;
const TwoStaticDispatchConstraints = types_mod.TwoStaticDispatchConstraints;

const VarSafeList = Var.SafeList;
const RecordFieldSafeMultiList = RecordField.SafeMultiList;
const RecordFieldSafeList = RecordField.SafeList;
const TagSafeList = Tag.SafeList;
const TwoTagsSafeList = TwoTags.SafeList;

const Problem = problem_mod.Problem;
const Context = problem_mod.Context;
const TypeMismatchEvidence = problem_mod.TypeMismatchEvidence;

const RawTypePair = struct {
    expected: Var,
    actual: Var,
};

/// Two requirements of one method on the same type whose method types do not
/// agree. A type has one method of each name, so no type can satisfy both.
const RawMethodConflict = struct {
    method_name: Ident.Idx,
    /// Whether one of the requirements came from an operator.
    from_operator: bool,
    /// The two variables whose requirements were being merged.
    receivers: RawTypePair,
    /// False when the requirements are an annotation's own, whose variable
    /// keeps the requirement it declared first.
    poison_receivers: bool,
    /// The two required method types.
    methods: RawTypePair,
};

/// The empty tag union ending each side's row that refused a tag the other
/// side's row has. `a` is the expected side.
pub const RefusedTagTails = struct {
    a: ?Var = null,
    b: ?Var = null,
};

const RawMismatchEvidence = struct {
    record: ?RawTypePair = null,
    /// The pair whose relation failed when the mismatch left the unifier,
    /// when that failure came from relating a pair of variables.
    leaf: ?RawTypePair = null,
    /// The occurrences the leaf pair was related at, unresolved, which say
    /// which position of the two types failed even where that position's
    /// class holds unrelated uses of the same type.
    leaf_occurrences: ?RawTypePair = null,
    /// The empty tag unions that refused the other side's tags in the leaf's
    /// relation, when that is how the leaf failed.
    refused_tag_tails: RefusedTagTails = .{},
    /// The first same-method requirement pair that failed to agree.
    method_conflict: ?RawMethodConflict = null,
    /// The row whose own repeated label failed to relate to its other
    /// occurrence (design.md "Row Union Normalization").
    repeated_label_row: ?Var = null,
    /// The declaration of a body-local type two of whose applications failed
    /// to relate at a context argument (design.md "Body-Local Types Stay In
    /// Their Context"): values of two instantiations of the functions its
    /// identity depends on met.
    local_context: ?types_mod.NominalDecl.Idx = null,
};

/// The whole record on the absorbing side, not its row extension or an outer literal.
pub const AbsorbedRecordDefault = struct {
    record_var: Var,
    name: Ident.Idx,
    default: types_mod.DefaultId,
    pub const SafeList = MkSafeList(@This());
};

const NominalDirection = enum {
    a_is_nominal,
    b_is_nominal,
};

/// The result of unification.
///
/// `unified` is evidence that the requested relation was established.
/// `suppressed_by_error` only says that an existing `.err` made another
/// diagnostic unnecessary; it is not evidence that the queried classes were
/// merged or otherwise related.
pub const Result = union(enum) {
    const Self = @This();

    /// The requested relation was established.
    unified,
    /// An existing `.err` stopped unification before the requested relation
    /// was established. This is accepted for diagnostic recovery only.
    suppressed_by_error,
    /// A mismatch recorded as a diagnostic.
    problem: Problem.Idx,
    /// A mismatch detected under `write_no_report`, or under
    /// `RepeatedLabelRows.return_row` when a row's repeated label stopped
    /// the relation (`Scratch.repeatedLabelRow`): nothing recorded and the
    /// top-level operands are not poisoned. Successful child unifications that
    /// completed before the mismatch remain committed.
    mismatch,

    /// Whether this result requires no additional type-mismatch diagnostic.
    pub fn isAccepted(self: Self) bool {
        return switch (self) {
            .unified, .suppressed_by_error => true,
            .problem, .mismatch => false,
        };
    }

    /// Whether this result proves that the requested relation was established.
    pub fn isEstablished(self: Self) bool {
        return self == .unified;
    }

    pub fn isProblem(self: Self) bool {
        switch (self) {
            .unified, .suppressed_by_error => return false,
            .problem, .mismatch => return true,
        }
    }
};

/// Borrowed bundle of the stable dependencies every unification needs.
/// All fields are borrowed; construct cheaply from the owner on each call.
pub const Env = struct {
    ident_store: *const Ident.Store,
    self_module_identity: base.ModuleIdentity.Idx,
    types: *types_mod.Store,
    problems: *problem_mod.Store,
    snapshots: *snapshot_mod.Store,
    type_writer: *types_mod.TypeWriter,
    unify_scratch: *Scratch,
    occurs_scratch: *occurs.Scratch,
    /// Links a deferred requirement callable to its copy before the unifier
    /// relates it (design.md "Whole-use replay").
    deferred_callables: ?DeferredCallableHook = null,
    /// Names the context variable of a body-local type a var is, for a
    /// reported mismatch's `local_type_escape`.
    context_variable_probe: ?ContextVariableProbe = null,
    /// Takes the type snapshots a reported mismatch shows.
    error_snapshots: ?ErrorSnapshotHook = null,

    fn snapshotForError(env: *const Env, var_: Var) std.mem.Allocator.Error!snapshot_mod.SnapshotContentIdx {
        if (env.error_snapshots) |hook| return hook.snapshot(hook.ctx, var_);
        return env.snapshots.snapshotVarForError(env.types, env.type_writer, var_);
    }
};

/// Lets the unifier have the checker snapshot a type for an error report,
/// which links the deferred callables the type may reach and shows a defaulted
/// number as the program wrote it (design.md "Diagnostics About Defaulted
/// Types").
pub const ErrorSnapshotHook = struct {
    ctx: *anyopaque,
    snapshot: *const fn (ctx: *anyopaque, var_: Var) std.mem.Allocator.Error!snapshot_mod.SnapshotContentIdx,
};

/// Lets the unifier ask the checker whether a var is a context variable of a
/// body-local type (design.md "Body-Local Type Context"), without the unifier
/// itself depending on the CIR.
pub const ContextVariableProbe = struct {
    ctx: *const anyopaque,
    /// The context variable's own annotation variable, or null.
    contextVariable: *const fn (ctx: *const anyopaque, var_: Var) ?Var,
};

/// Lets the unifier have the checker link a `deferred_callable`
/// placeholder to the callable it stands for before relating it.
pub const DeferredCallableHook = struct {
    ctx: *anyopaque,
    link: *const fn (ctx: *anyopaque, placeholder: Var) std.mem.Allocator.Error!void,
};

/// The semantic relation applied to the initial pair of a unification call.
/// Child pairs always use ordinary unification.
pub const RootRelation = enum {
    ordinary,
    /// An explicit nominal constructor has already chosen its wrapper. Its
    /// outer backing pair cannot be satisfied by lifting an already-nominal
    /// actual value through an anonymous expected backing.
    nominal_constructor_backing,
};

/// Whether the expected side of a constructor-backing pair is the anonymous
/// structure an already-nominal actual must not lift back through. `null` when
/// the alias walk found no shape to decide from.
///
/// A successful relation merges the two operands into one class, so this side's
/// verdict is only meaningful before the relation runs. The declaration fixes
/// the shape, so the pre-relation answer stays the right one afterwards.
pub fn constructorBackingIsAnonymous(types_store: *const types_mod.Store, expected: Var) ?bool {
    const expected_content = contentThroughAliasesOrNull(types_store, expected) orelse return null;
    return std.meta.activeTag(expected_content) == .structure and
        expected_content.unwrapNominalType() == null;
}

/// Whether the actual side of a constructor-backing pair has already lifted to
/// a nominal. `null` when the alias walk found no shape to decide from.
///
/// This is decided from the operand's solved shape, and unification can widen
/// that shape after the relation runs, so the checker re-decides this side
/// against the settled graph (see design.md, "Settled-State Re-Decision").
pub fn constructorBackingActualIsNominal(types_store: *const types_mod.Store, actual: Var) ?bool {
    const actual_content = contentThroughAliasesOrNull(types_store, actual) orelse return null;
    const nominal = actual_content.unwrapNominalType() orelse return false;
    return !types_store.nominalDeclIsInvalid(nominal);
}

/// Walking further than the store holds means the alias chain is cyclic, which
/// is a shape no decision can be read from; each caller states what it does
/// with that.
fn contentThroughAliasesOrNull(types_store: *const types_mod.Store, start: Var) ?Content {
    var current = start;
    var remaining = types_store.len();
    while (remaining > 0) : (remaining -= 1) {
        const content = types_store.resolveVar(current).desc.content;
        if (std.meta.activeTag(content) != .alias) return content;
        current = types_store.getAliasBackingVar(content.alias);
    }
    return null;
}

/// Whether a unification relation may add optional/defaulted fields while
/// checking a fresh record construction. Committed values and external
/// boundaries use `exact` so their fixed layouts cannot widen.
pub const RowWidthRelation = enum {
    construction,
    exact,
};

/// How field-kind pairs should be interpreted. A committed value cannot adopt
/// a construction-only default through a still-flex kind. A direct required
/// field access is only a demand that the slot is inline and always present,
/// so it preserves an existing defaulted declaration.
pub const FieldPresenceRelation = enum {
    ordinary,
    committed_value,
    required_access,
};

/// Which semantic side of an owning record diagnostic contains the nominal.
/// Alias expansion may reverse the unifier's algorithmic operand order, so
/// retained structural evidence must not infer this role from local ordering.
pub const NominalRecordMismatchRole = enum {
    none,
    expected,
    actual,
};

/// Controls what a top-level type mismatch does to the two operands.
pub const MismatchBehavior = enum {
    /// Merge both operands into a single `.err` type. This is the default: it
    /// stops the now-erroneous vars from producing cascading downstream errors
    /// (later relations against `.err` are accepted without reporting).
    poison_to_err,
    /// Merge on success exactly like a normal unify. On a top-level mismatch,
    /// keep successful child unifications, record nothing, and do not poison the
    /// top-level operands; return `Result.mismatch`. The caller owns the
    /// diagnostic (with correct expected/actual roles) and relates inside a
    /// probe (`Store.beginProbe`) when it explicitly needs to discard the writes.
    write_no_report,
};

/// Per-call options. All axes default to the common case.
pub const Options = struct {
    context: Context = .none,
    /// Fresh, unnamed tail introduced by a member demand, not a rest binder.
    member_tail: ?Var = null,
    on_mismatch: MismatchBehavior = .poison_to_err,
    root_relation: RootRelation = .ordinary,
    row_width_relation: RowWidthRelation = .construction,
    field_presence_relation: FieldPresenceRelation = .ordinary,
    /// Retain the outer nominal record opening with this semantic role if the
    /// relation rejects and its reporter needs the instantiated backing.
    nominal_record_mismatch_role: NominalRecordMismatchRole = .none,
    /// Set when the two operands are requirements of one method on the same
    /// type, so a mismatch is reported as that type needing two different
    /// methods of one name.
    method_requirements: ?MethodRequirements = null,
    /// The region of the actual operand, which a reported mismatch records,
    /// when the caller has it at hand. A caller that leaves it unset gives
    /// the mismatch its region once one is reported.
    actual_region: ?base.Region = null,
};

/// What a relation does when one operand's row repeats a label along its
/// extension chain and the occurrences do not relate.
pub const RepeatedLabelRows = enum {
    /// Treat it as a mismatch of the relation.
    mismatch,
    /// Return `Result.mismatch` with the row in `Scratch.repeatedLabelRow`,
    /// so the caller can normalize the row, which reports the conflict as the
    /// row's own, and relate the operands again.
    return_row,
};

/// The method whose two requirements on one annotation's type variable a
/// relation compares.
pub const MethodRequirements = struct {
    method_name: Ident.Idx,
    receiver: Var,
};

/// Unify two type variables.
///
/// * Resolves type variables & compresses paths
/// * Compares variable contents for equality
/// * Merges unified variables so 1 is "root" and the other is "redirect"
///
/// `opts` is read in place, so a caller relating the same operands again
/// passes the same options without copying them.
pub fn unify(env: *const Env, a: Var, b: Var, opts: *const Options, repeated_label_rows: RepeatedLabelRows) std.mem.Allocator.Error!Result {
    const trace = tracy.trace(@src());
    defer trace.end();

    // A speculative caller owns rollback and any diagnostic/recovery after the
    // store is pristine again. Requiring the non-poisoning mode at entry makes
    // that contract independent of whether this particular relation happens to
    // mismatch or whether its first operand is a checked representative.
    if (opts.on_mismatch == .poison_to_err) {
        env.types.assertNoProbeOpen();
    }
    const unifier_running = env.types.enterUnifier();
    defer env.types.leaveUnifier(unifier_running);

    // First reset the scratch store
    env.unify_scratch.reset();

    // Unify
    var unifier = Unifier.init(
        env.ident_store,
        env.self_module_identity,
        env.types,
        env.unify_scratch,
        env.occurs_scratch,
        opts.row_width_relation,
        opts.field_presence_relation,
        opts.nominal_record_mismatch_role,
    );
    unifier.member_tail = opts.member_tail;
    unifier.deferred_callables = env.deferred_callables;
    const root_mismatch: MismatchHandling = if (opts.method_requirements) |requirements| .{ .record_method_conflict = .{
        .method_name = requirements.method_name,
        .from_operator = false,
        .receivers = .{ .expected = requirements.receiver, .actual = requirements.receiver },
        .poison_receivers = false,
        .methods = .{ .expected = a, .actual = b },
    } } else .propagate;
    unifier.scheduleRootPair(a, b, opts.root_relation, root_mismatch) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
    };
    unifier.runWorkLoop() catch |err| {
        switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.ErroneousType => return .suppressed_by_error,
            error.TypeMismatch => {},
        }

        if (repeated_label_rows == .return_row and env.unify_scratch.repeatedLabelRow() != null) {
            return Result.mismatch;
        }

        // write_no_report: keep completed child writes, but do not record or
        // poison the top-level operands. The caller owns the mismatch.
        if (opts.on_mismatch == .write_no_report) return Result.mismatch;

        const expected_snapshot = try env.snapshotForError(a);
        const actual_snapshot = try env.snapshotForError(b);
        const evidence = try snapshotMismatchEvidence(env);
        const leaf = try snapshotMismatchLeaf(env);
        env.unify_scratch.rejected_roots = .{
            .expected = env.types.resolveThroughAliases(a).desc.content,
            .actual = env.types.resolveThroughAliases(b).desc.content,
        };
        const method_conflict = try snapshotMismatchMethodConflict(env);
        const local_type_escape = localTypeEscapeCause(env, a, b);
        const problem_idx = try env.problems.appendProblem(.{ .type_mismatch = .{
            .types = .{
                .expected_var = a,
                .expected_snapshot = expected_snapshot,
                .actual_var = b,
                .actual_snapshot = actual_snapshot,
            },
            .actual_region = opts.actual_region orelse base.Region.zero(),
            .context = opts.context,
            .evidence = evidence,
            .leaf = leaf,
            .method_conflict = method_conflict,
            .local_type_escape = local_type_escape,
            .record_tail_refusal = env.unify_scratch.record_tail_refusal,
            .row_kind_refusal = try snapshotRowKindRefusal(env),
        } });
        try env.types.poisonOnMismatch(a, b);
        try poisonMethodConflictReceivers(env);
        return Result{ .problem = problem_idx };
    };

    // Openings from a relation a probe may still discard must not outlive it.
    if (!env.types.probeOpen()) try env.unify_scratch.persistOpenings();
    // A refusal a mismatch handler absorbed did not reject this relation.
    env.unify_scratch.bounded_row_violation = null;
    env.unify_scratch.record_tail_refusal = null;
    env.unify_scratch.row_kind_refusal = null;
    return .unified;
}

/// A row variable whose kind refused the type the unifier related it to.
pub const RowKindRefusal = struct {
    variable: Var,
    kind: problem_mod.RowKind,
};

/// The current relation's row kind refusal, snapshotted for its report
/// before the mismatch poisons the operands.
pub fn snapshotRowKindRefusal(env: *const Env) std.mem.Allocator.Error!?problem_mod.RowKindRefusal {
    const refusal = env.unify_scratch.row_kind_refusal orelse return null;
    return .{
        .variable = try env.snapshotForError(refusal.variable),
        .kind = refusal.kind,
    };
}

/// The effect half of unifying a function whose effect is still unbound with
/// a pure or effectful function of the same shape: `target` takes the kind of
/// `kind_source`, exactly as `unify` would give it, while its own argument and
/// result variables stay in place. A caller that relates the arguments and
/// result itself (concrete dispatch replay) uses this so that `target` is never
/// merged with `kind_source`. A mismatch is returned without a report or
/// poisoning, keeping completed writes as `.write_no_report` does.
pub fn relateFunctionKind(env: *const Env, kind_source: Var, target: Var) std.mem.Allocator.Error!Result {
    const unifier_running = env.types.enterUnifier();
    defer env.types.leaveUnifier(unifier_running);
    env.unify_scratch.reset();
    var unifier = Unifier.init(
        env.ident_store,
        env.self_module_identity,
        env.types,
        env.unify_scratch,
        env.occurs_scratch,
        .construction,
        .ordinary,
        .none,
    );
    const vars = ResolvedVarDescs{
        .a = env.types.resolveVar(kind_source),
        .b = env.types.resolveVar(target),
    };
    const target_func = switch (vars.b.desc.content) {
        .structure => |flat| switch (flat) {
            .fn_unbound => |func| func,
            .fn_pure, .fn_effectful, .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => base.invariant("relateFunctionKind target is not a function whose effect is unbound", .{}),
        },
        .flex, .rigid, .alias, .field_presence, .err => base.invariant("relateFunctionKind target is not a function whose effect is unbound", .{}),
    };
    const selected: Content = switch (vars.a.desc.content) {
        .structure => |flat| switch (flat) {
            .fn_pure => blk: {
                unifier.demandPureEffectDeps(target_func.effect_deps) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.TypeMismatch, error.ErroneousType => return .mismatch,
                };
                break :blk .{ .structure = .{ .fn_pure = .{ .args = target_func.args, .ret = target_func.ret } } };
            },
            .fn_effectful => .{ .structure = .{ .fn_effectful = target_func } },
            .fn_unbound, .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => base.invariant("relateFunctionKind source is not a pure or effectful function", .{}),
        },
        .flex, .rigid, .alias, .field_presence, .err => base.invariant("relateFunctionKind source is not a pure or effectful function", .{}),
    };
    try env.types.setVarContent(vars.b.var_, try unifier.contentForMerge(&vars, selected));
    return .unified;
}

fn snapshotRawRecordEvidence(env: *const Env, raw: RawTypePair) std.mem.Allocator.Error!TypeMismatchEvidence {
    return .{ .record = .{
        .expected_snapshot = try env.snapshotForError(raw.expected),
        .actual_snapshot = try env.snapshotForError(raw.actual),
    } };
}

/// Snapshot exact mismatch operands retained by an owning relation. The raw
/// vars point at the already-instantiated structures the unifier compared, so
/// reporting never has to reopen a nominal declaration.
pub fn snapshotMismatchEvidence(env: *const Env) std.mem.Allocator.Error!TypeMismatchEvidence {
    const raw = env.unify_scratch.mismatch_evidence;
    return if (raw.record) |record|
        try snapshotRawRecordEvidence(env, record)
    else
        .none;
}

/// The body-local type whose escape a failed relation follows from (design.md
/// "Body-Local Types Stay In Their Context"): two of its applications
/// disagreed at a context argument, or a root operand or the failed leaf pair
/// holds one of its context variables, which only a value of it that left its
/// functions' bodies could have carried outside them.
pub fn localTypeEscapeCause(env: *const Env, a: Var, b: Var) ?problem_mod.LocalTypeEscapeCause {
    const evidence = env.unify_scratch.mismatch_evidence;
    if (evidence.local_context) |decl| return .{ .context_argument = decl };
    const probe = env.context_variable_probe orelse return null;
    for ([_]Var{ a, b }) |operand| {
        if (probe.contextVariable(probe.ctx, operand)) |variable| return .{ .context_variable = variable };
    }
    const leaf = evidence.leaf orelse return null;
    for ([_]Var{ leaf.expected, leaf.actual }) |operand| {
        if (probe.contextVariable(probe.ctx, operand)) |variable| return .{ .context_variable = variable };
    }
    return null;
}

/// Snapshot the pair whose relation failed, before the top-level operands are
/// poisoned, so a reporter that recognizes it can show the conflicting types.
pub fn snapshotMismatchLeaf(env: *const Env) std.mem.Allocator.Error!?problem_mod.TypePair {
    const raw = env.unify_scratch.mismatch_evidence.leaf orelse return null;
    return .{
        .expected_var = raw.expected,
        .expected_snapshot = try env.snapshotForError(raw.expected),
        .actual_var = raw.actual,
        .actual_snapshot = try env.snapshotForError(raw.actual),
    };
}

/// Record the method requirements whose disagreement rejected the relation, so
/// the report can say that no type has two different methods of one name.
pub fn snapshotMismatchMethodConflict(env: *const Env) std.mem.Allocator.Error!?problem_mod.MethodConflict {
    const raw = env.unify_scratch.mismatch_evidence.method_conflict orelse return null;
    return .{
        .method_name = raw.method_name,
        .from_operator = raw.from_operator,
        .first_type = try methodTypeDisplay(env, raw.methods.expected, raw.receivers.expected),
        .second_type = try methodTypeDisplay(env, raw.methods.actual, raw.receivers.actual),
    };
}

/// A method type's display text. Its where clause leaves out the receiver's
/// own requirements, which are the ones that conflict.
pub fn methodTypeDisplay(env: *const Env, method_var: Var, receiver: Var) std.mem.Allocator.Error!problem_mod.ExtraStringIdx {
    env.type_writer.writeMethodType(method_var, receiver) catch return error.OutOfMemory;
    return env.problems.putExtraString(env.type_writer.get());
}

/// A type whose requirements conflict is erroneous: no type satisfies them,
/// so later checks of it report nothing further.
pub fn poisonMethodConflictReceivers(env: *const Env) std.mem.Allocator.Error!void {
    const raw = env.unify_scratch.mismatch_evidence.method_conflict orelse return;
    if (!raw.poison_receivers) return;
    try env.types.poisonOnMismatch(raw.receivers.expected, raw.receivers.actual);
}

/// A temporary unification context used to unify two type variables within a `Store`.
///
/// `Unifier` is created per unification call and:
/// * Resolves and compresses type variables
/// * Applies unification logic across all supported `Content` variants
/// * Allocates new variables into the store (via `fresh`)
/// * Writes unified structure back into the store (via `merge`)
///
/// It works in tandem with `Scratch`, which owns reusable memory buffers
/// for intermediate field lists, shared record partitions, and fresh variables.
///
/// `Unifier` supports:
/// * flexible and rigid type variables
/// * type aliases
/// * extensible records with row polymorphism
/// * basic support for function, tuple, and number types
///
/// Callers are not expected to construct `Unifier`. Instead  call `unify(...)`.
///
/// Every in-place write it makes to the type store is one of the store's
/// unifier writes (`Store.unifierUnion` and the rest), which journal an
/// entry that predates an open probe before overwriting it.
const Unifier = struct {
    const Self = @This();

    ident_store: *const Ident.Store,
    self_module_identity: base.ModuleIdentity.Idx,
    types_store: *types_mod.Store,
    scratch: *Scratch,
    occurs_scratch: *occurs.Scratch,
    row_width_relation: RowWidthRelation,
    field_presence_relation: FieldPresenceRelation,
    nominal_record_mismatch_role: NominalRecordMismatchRole,
    member_tail: ?Var = null,
    /// The unresolved "actual" var before resolution, used for deferred constraint origin tracking.
    /// This allows error messages to point to the original expression rather than the resolved type.
    unresolved_a: ?Var,
    unresolved_b: ?Var,
    /// The checked record vars of the innermost record relation currently
    /// being unified. A row absorbed into an empty record names that empty row's
    /// var, which for a nested literal is the literal's internal extension var
    /// rather than the literal's own var; the enclosing pair is how the checker
    /// gets back to the construction expression that owns the omission.
    enclosing_records: ?[2]Var,
    deferred_callables: ?DeferredCallableHook = null,
    /// Init unifier
    pub fn init(
        ident_store: *const Ident.Store,
        self_module_identity: base.ModuleIdentity.Idx,
        types_store: *types_mod.Store,
        scratch: *Scratch,
        occurs_scratch: *occurs.Scratch,
        row_width_relation: RowWidthRelation,
        field_presence_relation: FieldPresenceRelation,
        nominal_record_mismatch_role: NominalRecordMismatchRole,
    ) Unifier {
        return .{
            .ident_store = ident_store,
            .self_module_identity = self_module_identity,
            .types_store = types_store,
            .scratch = scratch,
            .occurs_scratch = occurs_scratch,
            .row_width_relation = row_width_relation,
            .field_presence_relation = field_presence_relation,
            .nominal_record_mismatch_role = nominal_record_mismatch_role,
            .unresolved_a = null,
            .unresolved_b = null,
            .enclosing_records = null,
        };
    }

    fn getTypeIdentText(self: *const Self, idx: Ident.Idx) []const u8 {
        return self.ident_store.getText(idx);
    }

    // merge

    /// Link the variables & updated the content in the type_store
    /// In the old compiler, this function was called "merge"
    fn merge(self: *Self, vars: *const ResolvedVarDescs, new_content: Content) std.mem.Allocator.Error!void {
        const content = try self.contentForMerge(vars, new_content);
        try self.unionInto(vars.a.var_, vars.b.var_, .{
            .content = content,
            .rank = Rank.min(vars.a.desc.rank, vars.b.desc.rank),
        });
    }

    fn contentForMerge(self: *Self, vars: *const ResolvedVarDescs, content: Content) std.mem.Allocator.Error!Content {
        // If a row extension reaches the merge destination, union_ would overwrite
        // that destination and turn the extension into a self-cycle. Preserve the
        // destination's current row meaning before the overwrite happens.
        switch (content) {
            .structure => |flat_type| {
                switch (flat_type) {
                    .record => |record| {
                        return Content{ .structure = FlatType{ .record = try self.rowForMerge(.record, .of(vars), record) } };
                    },
                    .tag_union => |tag_union| {
                        return Content{ .structure = FlatType{ .tag_union = try self.rowForMerge(.tag_union, .of(vars), tag_union) } };
                    },
                    .fn_pure => |func| {
                        // A pure function's effect formula is discharged: every
                        // dependency it ever had was made pure when the two
                        // sides unified, so the merged type carries none.
                        return Content{ .structure = FlatType{ .fn_pure = .{ .args = func.args, .ret = func.ret } } };
                    },
                    .fn_effectful => |func| {
                        // An effectful function's effect is decided: no
                        // dependency can change it, so the merged type
                        // carries none. Kept, they would make the functions
                        // they name reachable from this type, holding them
                        // back from generalizing wherever it is shared.
                        return Content{ .structure = FlatType{ .fn_effectful = .{ .args = func.args, .ret = func.ret } } };
                    },
                    .fn_unbound => |func| {
                        return Content{ .structure = FlatType{ .fn_unbound = try self.funcForMerge(vars, func) } };
                    },
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .empty_tag_union,
                    => return content,
                }
            },
            .flex, .rigid, .alias, .field_presence, .err => return content,
        }
    }

    /// Merge two classes into the content `desc` states.
    fn unionInto(self: *Self, a_var: Var, b_var: Var, desc: types_mod.Descriptor) std.mem.Allocator.Error!void {
        try self.types_store.unifierUnion(a_var, b_var, desc);
        try self.takeAliasViews();
    }

    /// Merge two classes into the content `kept`'s stores.
    fn unionKeepingContent(self: *Self, a_var: Var, b_var: Var, kept: MergeSide, rank: Rank) std.mem.Allocator.Error!void {
        try self.types_store.unifierUnionKeepingContent(a_var, b_var, kept, rank);
        try self.takeAliasViews();
    }

    /// Merge two classes into `content`, a stored row.
    fn unionStoringContent(self: *Self, a_var: Var, b_var: Var, content: types_mod.Descriptor.Row, rank: Rank) std.mem.Allocator.Error!void {
        try self.types_store.unifierUnionStoringContent(a_var, b_var, content, rank);
        try self.takeAliasViews();
    }

    /// Take the aliases the last merge made for a class it kept apart from a
    /// frozen one into this unification's fresh variables, before anything
    /// creates another: variables get their regions in creation order.
    fn takeAliasViews(self: *Self) std.mem.Allocator.Error!void {
        const views = &self.types_store.minted_alias_views;
        if (views.items.len == 0) return;
        for (views.items) |view| try self.noteFresh(view, self.types_store.rankOf(view));
        views.clearRetainingCapacity();
    }

    /// Hand a variable created at `rank` to the caller of `unify`.
    fn noteFresh(self: *Self, var_: Var, rank: Rank) std.mem.Allocator.Error!void {
        _ = try self.scratch.fresh_vars.append(self.scratch.gpa, .{ .var_ = var_, .rank = rank });
    }

    /// Create a new type variable *in this pool*
    fn fresh(self: *Self, vars: *const ResolvedVarDescs, new_content: Content) std.mem.Allocator.Error!Var {
        return self.freshAtRank(Rank.min(vars.a.desc.rank, vars.b.desc.rank), new_content);
    }

    /// `fresh` for a pair whose merged rank is `rank`.
    fn freshAtRank(self: *Self, rank: Rank, new_content: Content) std.mem.Allocator.Error!Var {
        const var_ = try self.types_store.register(.{
            .content = new_content,
            .rank = rank,
        });
        try self.noteFresh(var_, rank);
        return var_;
    }

    /// A fresh node holding existing children: `content`'s direct children
    /// may come from the younger operand, so each is lowered to the node's
    /// rank. Ranks never increase going deeper (design.md "Def Checking
    /// Order"); a younger child left under this older node would be reached by
    /// no variable its own generalization visits, and would be quantified
    /// while the older node still refers to it. A node at generalized rank
    /// lowers nothing (`lowerRankTo`).
    fn freshParent(self: *Self, vars: *const ResolvedVarDescs, content: Content) std.mem.Allocator.Error!Var {
        return self.freshParentAtRank(Rank.min(vars.a.desc.rank, vars.b.desc.rank), content);
    }

    /// `freshParent` for a pair whose merged rank is `rank`.
    fn freshParentAtRank(self: *Self, rank: Rank, content: Content) std.mem.Allocator.Error!Var {
        const var_ = try self.freshAtRank(rank, content);
        switch (content) {
            .flex, .rigid, .field_presence, .err => {},
            .alias => |alias| for (self.types_store.sliceAliasAllArgs(alias)) |arg| try self.lowerRankTo(arg, rank),
            .structure => |flat_type| switch (flat_type) {
                .empty_record, .empty_tag_union => {},
                .tuple => |tuple| for (self.types_store.sliceVars(tuple.elems)) |elem| try self.lowerRankTo(elem, rank),
                .nominal_type => |nominal| for (self.types_store.sliceNominalArgs(nominal)) |arg| try self.lowerRankTo(arg, rank),
                .fn_pure, .fn_effectful, .fn_unbound => |func| {
                    for (self.types_store.sliceVars(func.args)) |arg| try self.lowerRankTo(arg, rank);
                    for (self.types_store.sliceVars(func.effect_deps)) |dep| try self.lowerRankTo(dep, rank);
                    try self.lowerRankTo(func.ret, rank);
                },
                .record => |record| {
                    for (self.types_store.getRecordFieldsSlice(record.fields).items(.presence)) |presence| {
                        try self.lowerRankTo(presence.typeVar(), rank);
                        if (presence.presenceVar()) |presence_var| try self.lowerRankTo(presence_var, rank);
                    }
                    try self.lowerRankTo(record.ext, rank);
                },
                .tag_union => |tag_union| {
                    for (self.types_store.getTagsSlice(tag_union.tags).items(.args)) |args| {
                        for (self.types_store.sliceVars(args)) |arg| try self.lowerRankTo(arg, rank);
                    }
                    try self.lowerRankTo(tag_union.ext, rank);
                },
            },
        }
        return var_;
    }

    /// Lower `var_` to the rank of a node that now holds it. A node at
    /// generalized rank is part of a scheme, which already quantifies every
    /// variable it means to: a child at an ordinary rank is one the scheme
    /// shares with every use of it (a weak binding's numeral, for example),
    /// and making that child generalized would quantify a variable no
    /// generalization chose. So a generalized node lowers nothing.
    fn lowerRankTo(self: *Self, var_: Var, rank: Rank) std.mem.Allocator.Error!void {
        if (rank == .generalized) return;
        const resolved = self.types_store.resolveVar(var_);
        if (@backingInt(resolved.desc.rank) > @backingInt(rank)) {
            try self.types_store.unifierSetDescRank(resolved.desc_idx, rank);
        }
    }

    /// Record a deferred constraint check for later verification.
    /// Always uses b's var for error regions (via unresolved_b) because b represents
    /// the "actual" type from the user's code, while a represents the "expected" type
    /// (e.g., from a function signature). When constraints aren't satisfied, we want
    /// to highlight where the user's code is, not the constraint's origin.
    fn recordDeferredConstraint(
        self: *Self,
        vars: *const ResolvedVarDescs,
        constraints: StaticDispatchConstraint.SafeList.Range,
    ) std.mem.Allocator.Error!void {
        const dispatcher_var = self.unresolved_b orelse vars.b.var_;
        return self.recordDeferredConstraintOn(dispatcher_var, constraints);
    }

    fn recordDeferredConstraintOn(
        self: *Self,
        dispatcher_var: Var,
        constraints: StaticDispatchConstraint.SafeList.Range,
    ) std.mem.Allocator.Error!void {
        if (constraints.len() > 0) {
            _ = try self.scratch.deferred_constraints.append(self.scratch.gpa, DeferredConstraintCheck{
                .var_ = dispatcher_var,
                .constraints = constraints,
            });
        }
    }

    /// Check if we're already unifying this pair of descriptors (recursion guard).
    /// This prevents infinite recursion on self-referential types.
    /// We check pairs because unifying (A, B) shouldn't block unifying (A, C).
    /// The in-flight pairs are indexed by their current resolved descriptors,
    /// re-indexed whenever a slot write may have changed a resolution, so a
    /// nested walk does not rescan the whole in-flight path per pair.
    /// `a_desc` and `b_desc` are the descriptors the pair resolves to now.
    fn isPairVisited(self: *Self, a_desc: types_mod.DescStoreIdx, b_desc: types_mod.DescStoreIdx) std.mem.Allocator.Error!bool {
        const scratch = self.scratch;
        // Visited vars are stored as pairs: [a1, b1, a2, b2, ...]
        const items = scratch.visited_vars.items();
        const pair_count = items.len / 2;
        if (pair_count <= visited_scan_limit) {
            // Few pairs are in flight in nearly every unification, and
            // scanning them is cheaper than keeping the index in step. The
            // index catches up from `visited_index_pairs` once it is needed.
            var i: usize = 0;
            while (i + 1 < items.len) : (i += 2) {
                const visited_a = self.types_store.resolveDescIdx(items[i]);
                const visited_b = self.types_store.resolveDescIdx(items[i + 1]);
                if ((a_desc == visited_a and b_desc == visited_b) or (a_desc == visited_b and b_desc == visited_a)) return true;
            }
            return false;
        }
        if (scratch.visited_index_generation != self.types_store.slot_generation or scratch.visited_index_pairs > pair_count) {
            scratch.visited_index.clearRetainingCapacity();
            scratch.visited_index_pairs = 0;
            scratch.visited_index_generation = self.types_store.slot_generation;
        }
        while (scratch.visited_index_pairs < pair_count) : (scratch.visited_index_pairs += 1) {
            const i = scratch.visited_index_pairs * 2;
            const key = self.visitedPairKey(items[i], items[i + 1]);
            const entry = try scratch.visited_index.getOrPut(scratch.gpa, key);
            entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
        }
        // Unordered keys match both orderings, since unify(A,B) is symmetric
        // with unify(B,A).
        return scratch.visited_index.contains(descPairKey(a_desc, b_desc));
    }

    /// In-flight pairs up to this many are scanned; more are looked up in
    /// the index.
    const visited_scan_limit = 16;

    fn visitedPairKey(self: *Self, a_var: Var, b_var: Var) VisitedPairKey {
        return descPairKey(self.types_store.resolveDescIdx(a_var), self.types_store.resolveDescIdx(b_var));
    }

    /// The key of the pair of classes that resolve to `a_desc` and `b_desc`,
    /// whichever way round.
    fn descPairKey(a_desc: types_mod.DescStoreIdx, b_desc: types_mod.DescStoreIdx) VisitedPairKey {
        const a = @backingInt(a_desc);
        const b = @backingInt(b_desc);
        return .{ .low = @min(a, b), .high = @max(a, b) };
    }

    /// Drop the in-flight pairs past `len` vars, keeping the index in step.
    fn truncateVisited(self: *Self, len: u32) void {
        const scratch = self.scratch;
        const items = scratch.visited_vars.items();
        const keep_pairs = len / 2;
        if (scratch.visited_index_generation == self.types_store.slot_generation) {
            while (scratch.visited_index_pairs > keep_pairs) {
                scratch.visited_index_pairs -= 1;
                const i = scratch.visited_index_pairs * 2;
                const key = self.visitedPairKey(items[i], items[i + 1]);
                const count = scratch.visited_index.getPtr(key).?;
                count.* -= 1;
                if (count.* == 0) _ = scratch.visited_index.remove(key);
            }
        }
        scratch.visited_vars.shrinkRetainingCapacity(len);
    }

    /// Check if a single var is already being unified in constraint unification (legacy mark-based behavior).
    /// This is used for constraint unification where we skip if EITHER var is visited.
    fn hasConstraintVisitedVar(self: *Self, var_: Var) bool {
        const resolved = self.types_store.resolveVar(var_);
        for (self.scratch.constraint_visited_vars.items()) |visited_var| {
            const visited_resolved = self.types_store.resolveVar(visited_var);
            if (resolved.sameClassAs(visited_resolved)) return true;
        }
        return false;
    }

    // unification

    const Error = std.mem.Allocator.Error || error{
        ErroneousType,
        TypeMismatch,
    };

    fn scheduleGuardedPair(self: *Self, a_var: Var, b_var: Var, on_mismatch: MismatchHandling) std.mem.Allocator.Error!void {
        try self.pushMismatchHandler(on_mismatch);
        try self.pushWorkFrame(.guarded_pair, .{
            .a = a_var,
            .b = b_var,
        });
    }

    fn scheduleRootPair(
        self: *Self,
        a_var: Var,
        b_var: Var,
        relation: RootRelation,
        on_mismatch: MismatchHandling,
    ) std.mem.Allocator.Error!void {
        try self.pushMismatchHandler(on_mismatch);
        try self.pushWorkFrame(.root_pair, .{
            .a = a_var,
            .b = b_var,
            .relation = relation,
        });
    }

    /// Push the handler for a mismatch raised by the frames pushed after it.
    /// A mismatch that propagates gets no frame: unwinding passes over such a
    /// frame and running it does nothing, so the stack behaves the same
    /// without it.
    fn pushMismatchHandler(self: *Self, on_mismatch: MismatchHandling) std.mem.Allocator.Error!void {
        if (on_mismatch == .propagate) return;
        try self.pushWorkFrame(.mismatch_handler, on_mismatch);
    }

    fn scheduleMerge(self: *Self, vars: ResolvedVarDescs, content: Content) std.mem.Allocator.Error!void {
        try self.pushWorkFrame(.merge, .{
            .vars = vars,
            .content = content,
        });
    }

    /// Schedule the merge of `vars` into the content `kept`'s class stores,
    /// for content `contentForMerge` returns as it is. `vars` was just
    /// resolved, so the row stored for that class is still the encoding of
    /// the content `vars` holds for it, and the frame carries the row in
    /// place of the two decoded descriptors.
    fn scheduleStoredMerge(self: *Self, vars: *const ResolvedVarDescs, kept: MergeSide) std.mem.Allocator.Error!void {
        const kept_resolved = switch (kept) {
            .a => vars.a,
            .b => vars.b,
        };
        try self.pushWorkFrame(.merge_stored, self.storedMerge(vars, kept_resolved));
    }

    /// The merge of `vars` into the content `kept`, one of the two, holds.
    fn storedMerge(self: *const Self, vars: *const ResolvedVarDescs, kept: ResolvedVarDesc) StoredMerge {
        const content = self.types_store.rowAt(kept.desc_idx);
        std.debug.assert(std.meta.eql(types_mod.Descriptor.decode(content, self.types_store).content, kept.desc.content));
        return .{
            .a = vars.a.var_,
            .b = vars.b.var_,
            .rank = Rank.min(vars.a.desc.rank, vars.b.desc.rank),
            .content = content,
        };
    }

    fn newMismatchFlag(self: *Self) std.mem.Allocator.Error!u32 {
        const flag_idx: u32 = @intCast(self.scratch.mismatch_flags.items().len);
        _ = try self.scratch.mismatch_flags.append(self.scratch.gpa, false);
        return flag_idx;
    }

    /// Push a `tag` frame carrying `payload`, built in its slot: only that
    /// variant is written, and the union is as large as its largest
    /// variant while most frames are small.
    fn pushWorkFrame(self: *Self, comptime tag: WorkFrame.FrameTag, payload: WorkFrame.Payload(tag)) std.mem.Allocator.Error!void {
        const slot = try self.scratch.unify_work_stack.addOne(self.scratch.gpa);
        slot.* = @unionInit(WorkFrame, @tagName(tag), payload);
    }

    /// Pop and run frames until the stack is empty. Each frame's payload is
    /// read out of its slot, and only its active variant, before the slot is
    /// released: the frames it pushes reuse the slot.
    fn runWorkLoop(self: *Self) Error!void {
        const stack = &self.scratch.unify_work_stack;
        while (stack.items().len != 0) {
            const top = stack.items().len - 1;
            switch (std.meta.activeTag(stack.items()[top])) {
                inline .mismatch_handler,
                .root_pair,
                .guarded_pair,
                .guard_handler,
                .restore_enclosing_records,
                .unify_vars,
                .merge,
                .merge_stored,
                .same_alias_after_args,
                .shared_fields_after_children,
                .shared_tags_after_children,
                => |tag| {
                    const payload = @field(stack.items()[top], @tagName(tag));
                    stack.shrinkRetainingCapacity(top);
                    self.scratch.frame_refused_tag_tails = .{};
                    self.processFrame(tag, payload) catch |err| switch (err) {
                        error.ErroneousType => return error.ErroneousType,
                        error.TypeMismatch => {
                            // The first failed pair is the leaf: a child mismatch a
                            // handler flags is raised again by its parent's frame,
                            // which relates no pair of its own.
                            const leaf_was_set = self.scratch.mismatch_evidence.leaf != null;
                            if (!leaf_was_set) {
                                self.scratch.mismatch_evidence.leaf = framePair(tag, payload);
                                self.scratch.mismatch_evidence.leaf_occurrences = self.frameOccurrences(tag, payload);
                                self.scratch.mismatch_evidence.refused_tag_tails = self.scratch.frame_refused_tag_tails;
                            }
                            if (try self.handleTypeMismatch() == .ignored and !leaf_was_set) {
                                self.scratch.mismatch_evidence.leaf = null;
                                self.scratch.mismatch_evidence.leaf_occurrences = null;
                                self.scratch.mismatch_evidence.refused_tag_tails = .{};
                            }
                        },
                        error.OutOfMemory => return error.OutOfMemory,
                    };
                },
            }
        }
    }

    /// The pair of variables a `tag` frame relates, if it relates one.
    fn framePair(comptime tag: WorkFrame.FrameTag, payload: WorkFrame.Payload(tag)) ?RawTypePair {
        return switch (tag) {
            .root_pair, .guarded_pair, .unify_vars, .merge_stored => .{ .expected = payload.a, .actual = payload.b },
            .merge => .{ .expected = payload.vars.a.var_, .actual = payload.vars.b.var_ },
            .mismatch_handler,
            .guard_handler,
            .restore_enclosing_records,
            .same_alias_after_args,
            .shared_fields_after_children,
            .shared_tags_after_children,
            => null,
        };
    }

    /// The unresolved variables a frame relates: its own when it is what
    /// resolves them, and otherwise the pair in flight (`enterGuardedPair`).
    fn frameOccurrences(self: *const Self, comptime tag: WorkFrame.FrameTag, payload: WorkFrame.Payload(tag)) ?RawTypePair {
        return switch (tag) {
            .root_pair, .guarded_pair => .{ .expected = payload.a, .actual = payload.b },
            .unify_vars, .merge, .merge_stored => .{ .expected = self.unresolved_a orelse return null, .actual = self.unresolved_b orelse return null },
            .mismatch_handler,
            .guard_handler,
            .restore_enclosing_records,
            .same_alias_after_args,
            .shared_fields_after_children,
            .shared_tags_after_children,
            => null,
        };
    }

    fn processFrame(self: *Self, comptime tag: WorkFrame.FrameTag, payload: WorkFrame.Payload(tag)) Error!void {
        switch (tag) {
            .mismatch_handler => {},
            .root_pair => try self.processRootPair(payload.a, payload.b, payload.relation),
            .guarded_pair => try self.processGuardedPair(payload.a, payload.b),
            .guard_handler => {
                self.truncateVisited(payload.visited_vars_len);
                self.unresolved_a = payload.saved_unresolved_a;
                self.unresolved_b = payload.saved_unresolved_b;
            },
            .restore_enclosing_records => self.enclosing_records = payload,
            .unify_vars => try self.unifyVars(&.{
                .a = self.types_store.resolvedAtRoot(payload.a, payload.a_desc),
                .b = self.types_store.resolvedAtRoot(payload.b, payload.b_desc),
            }),
            .merge => try self.merge(&payload.vars, payload.content),
            .merge_stored => try self.unionStoringContent(payload.a, payload.b, payload.content, payload.rank),
            .same_alias_after_args => try self.processSameAliasAfterArgs(payload),
            .shared_fields_after_children => try self.processSharedFieldsAfterChildren(payload),
            .shared_tags_after_children => try self.processSharedTagsAfterChildren(payload),
        }
    }

    fn processRootPair(self: *Self, a_var: Var, b_var: Var, relation: RootRelation) Error!void {
        if (relation == .nominal_constructor_backing and try self.constructorBackingWouldInverseLift(a_var, b_var)) {
            return error.TypeMismatch;
        }
        try self.processGuardedPair(a_var, b_var);
    }

    /// The root constructor-backing rule, decided against the operands as they
    /// stand now. A cyclic alias offers no shape to decide from, and a relation
    /// this unifier cannot decide does not unify, so it mismatches. The actual
    /// side goes first: it rules out the overwhelmingly common case without
    /// walking the expected side at all.
    fn constructorBackingWouldInverseLift(self: *Self, expected: Var, actual: Var) Error!bool {
        const actual_is_nominal = constructorBackingActualIsNominal(self.types_store, actual) orelse
            return error.TypeMismatch;
        if (!actual_is_nominal) return false;
        return constructorBackingIsAnonymous(self.types_store, expected) orelse error.TypeMismatch;
    }

    fn processGuardedPair(self: *Self, first_a_var: Var, first_b_var: Var) Error!void {
        var a_var = first_a_var;
        var b_var = first_b_var;
        while (true) {
            // Only the two classes' words are read here. Their content is
            // decoded when the pair's `unify_vars` frame runs, if it comes to
            // that.
            const a = self.types_store.unifierResolveVarWord(a_var);
            const b = self.types_store.unifierResolveVarWord(b_var);
            if (a.sameClassAs(b)) return;

            // Check kind before the plain-flex and same-content fast paths.
            // The class may occur in another argument or in a result row;
            // the relation that first fixes it to a non-row owns the error.
            if (a.word.requiresTagRow()) self.checkTagRowKind(b) catch |err| return self.refuseRowKind(err, a.var_, .tag_union);
            if (b.word.requiresTagRow()) self.checkTagRowKind(a) catch |err| return self.refuseRowKind(err, b.var_, .tag_union);
            if (a.word.requiresRecordRow()) self.checkRecordRowKind(a, b) catch |err| return self.refuseRowKind(err, a.var_, .record);
            if (b.word.requiresRecordRow()) self.checkRecordRowKind(b, a) catch |err| return self.refuseRowKind(err, b.var_, .record);
            // An uncommitted record tail is a record row too, and a literal's
            // type is never one.
            if (a.word.kind == .flex and b.word.kind == .flex) {
                if (a.word.flags().uncommitted_record_tail and self.isLiteralType(b)) return error.TypeMismatch;
                if (b.word.flags().uncommitted_record_tail and self.isLiteralType(a)) return error.TypeMismatch;
            }

            // A deferred requirement callable is linked to its copy before
            // anything relates it.
            if (a.word.flags().deferred_callable or b.word.flags().deferred_callable) {
                try self.linkDeferredCallable(a);
                try self.linkDeferredCallable(b);
                continue;
            }
            if (try self.isPairVisited(a.desc_idx, b.desc_idx)) {
                return;
            }

            if (self.storedContentMerge(a, b)) |kept| {
                return self.unionKeepingContent(a.var_, b.var_, kept, Rank.min(a.word.rank, b.word.rank));
            }

            switch (try self.relateThroughAlias(a_var, b_var, a, b)) {
                .related => return,
                .relate => |pair| {
                    a_var = pair.a;
                    b_var = pair.b;
                    continue;
                },
                .not_through_alias => {},
            }
            if (try self.relateSameNominalApplications(a_var, b_var, a, b)) return;
            switch (try self.relateSameTagRows(a_var, b_var, a, b)) {
                .related => return,
                .relate_exts => |exts| {
                    a_var = exts.a;
                    b_var = exts.b;
                    continue;
                },
                .not_same_rows => {},
            }

            try self.enterGuardedPair(a_var, b_var);
            try self.pushWorkFrame(.unify_vars, .{
                .a = a.var_,
                .a_desc = a.desc_idx,
                .b = b.var_,
                .b_desc = b.desc_idx,
            });
            return;
        }
    }

    /// Put the pair `a_var`, `b_var` in flight: until the frames pushed after
    /// this have run, the pair is not related again, and it is the pair whose
    /// unresolved variables a deferred constraint or a determined literal
    /// names.
    fn enterGuardedPair(self: *Self, a_var: Var, b_var: Var) std.mem.Allocator.Error!void {
        const visited_vars_len: u32 = @intCast(self.scratch.visited_vars.items().len);
        _ = try self.scratch.visited_vars.append(self.scratch.gpa, a_var);
        _ = try self.scratch.visited_vars.append(self.scratch.gpa, b_var);

        const saved_unresolved_a = self.unresolved_a;
        const saved_unresolved_b = self.unresolved_b;
        self.unresolved_a = a_var;
        self.unresolved_b = b_var;

        try self.pushWorkFrame(.guard_handler, .{
            .visited_vars_len = visited_vars_len,
            .saved_unresolved_a = saved_unresolved_a,
            .saved_unresolved_b = saved_unresolved_b,
        });
    }

    /// What relating a pair comes to when an alias is all that stands
    /// between it and its parts.
    const ThroughAlias = union(enum) {
        /// The pair is related, or its relation is scheduled.
        related,
        /// The pair is in flight, and relating it is relating this pair.
        relate: struct { a: Var, b: Var },
        /// The pair needs `unifyVars`.
        not_through_alias,
    };

    /// Relate the pair `a_var`, `b_var`, resolved as `a` and `b` and not in
    /// flight, when `unifyVars` would do nothing for it but look through an
    /// alias. These are its cases with an alias on either side whose other
    /// side is an alias, a rigid or a structure: no bounded row extension
    /// is involved and no literal is determined, since neither side is a
    /// flex.
    ///
    /// An alias is transparent, so the pair relates as the alias's backing
    /// and the other side do (`unifyAlias`, `unifyRigid`, `unifyStructure`),
    /// except that two uses of one alias relate argument by argument and then
    /// merge into `b`'s (`unifyTwoAliases`). Two uses whose arguments are
    /// already the same classes have no argument left to fail, so they go
    /// straight to what follows the arguments (`processSameAliasAfterArgs`).
    fn relateThroughAlias(self: *Self, a_var: Var, b_var: Var, a: ResolvedVarWord, b: ResolvedVarWord) std.mem.Allocator.Error!ThroughAlias {
        const store = self.types_store;
        if (a.word.kind != .alias) {
            if (b.word.kind != .alias or !relatesAsAliasBacking(a.word.kind)) return .not_through_alias;
            try self.enterGuardedPair(a_var, b_var);
            return .{ .relate = .{ .a = a.var_, .b = store.aliasBackingVarAt(b.desc_idx) } };
        }
        if (b.word.kind != .alias) {
            if (!relatesAsAliasBacking(b.word.kind)) return .not_through_alias;
            try self.enterGuardedPair(a_var, b_var);
            return .{ .relate = .{ .a = store.aliasBackingVarAt(a.desc_idx), .b = b.var_ } };
        }

        const a_alias = store.aliasAt(a.desc_idx);
        const b_alias = store.aliasAt(b.desc_idx);
        const a_backing_var = store.getAliasBackingVar(a_alias);
        const b_backing_var = store.getAliasBackingVar(b_alias);
        if (!sameAliasIdentity(a_alias, b_alias)) {
            try self.enterGuardedPair(a_var, b_var);
            return .{ .relate = .{ .a = a_backing_var, .b = b_backing_var } };
        }

        var a_args_range = a_alias.vars.nonempty;
        a_args_range.dropFirstElem();
        var b_args_range = b_alias.vars.nonempty;
        b_args_range.dropFirstElem();
        // A different number of arguments is a mismatch, which `unifyVars`
        // raises.
        if (a_args_range.len() != b_args_range.len()) return .not_through_alias;

        const merge_after: StoredMerge = .{
            .a = a.var_,
            .b = b.var_,
            .rank = Rank.min(a.word.rank, b.word.rank),
            .content = try self.mergedAliasRow(a_alias, b_alias, store.rowAt(b.desc_idx)),
        };
        if (!self.sameClasses(a_args_range, b_args_range)) {
            try self.enterGuardedPair(a_var, b_var);
            try self.scheduleSameAliasArgs(merge_after, a_args_range, b_args_range, a_backing_var, b_backing_var);
            return .related;
        }
        if (store.resolveDescIdx(a_backing_var) == store.resolveDescIdx(b_backing_var)) {
            try self.unionStoringContent(merge_after.a, merge_after.b, merge_after.content, merge_after.rank);
            return .related;
        }
        try self.enterGuardedPair(a_var, b_var);
        try self.pushWorkFrame(.merge_stored, merge_after);
        try self.pushMismatchHandler(.ignore);
        return .{ .relate = .{ .a = a_backing_var, .b = b_backing_var } };
    }

    /// Relate the pair `a_var`, `b_var`, resolved as `a` and `b` and not in
    /// flight, when they are two applications of one valid declaration with
    /// the same number of arguments, which is `unifyNominalType`'s successful
    /// case: the arguments relate pairwise and the pair merges into `b`'s
    /// application. Applications whose arguments are already the same classes
    /// merge at once. False when the pair needs `unifyVars`: any other pair,
    /// including every one that is a mismatch or involves an invalid
    /// declaration.
    fn relateSameNominalApplications(self: *Self, a_var: Var, b_var: Var, a: ResolvedVarWord, b: ResolvedVarWord) std.mem.Allocator.Error!bool {
        const store = self.types_store;
        if (a.word.kind != .nominal_type or b.word.kind != .nominal_type) return false;
        // One identity row is one declaration. Two rows can still name one
        // declaration (`sameNominalIdentity`), which `unifyVars` decides.
        if (store.nominalIdentityRowAt(a.desc_idx) != store.nominalIdentityRowAt(b.desc_idx)) return false;
        const a_type = store.nominalAt(a.desc_idx);
        const b_type = store.nominalAt(b.desc_idx);
        if (a_type.args.count != b_type.args.count) return false;
        const decl_idx = store.lookupNominalDecl(a_type);
        if (decl_idx) |decl| if (!store.getNominalDecl(decl).isValid()) return false;

        const rank = Rank.min(a.word.rank, b.word.rank);
        if (self.sameClasses(a_type.args, b_type.args)) {
            try self.unionKeepingContent(a.var_, b.var_, .b, rank);
            return true;
        }
        try self.enterGuardedPair(a_var, b_var);
        try self.pushWorkFrame(.merge_stored, .{
            .a = a.var_,
            .b = b.var_,
            .rank = rank,
            .content = try self.mergedNominalRow(a_type, b_type, store.rowAt(b.desc_idx)),
        });
        try self.scheduleNominalArgs(a_type, b_type, decl_idx);
        return true;
    }

    /// What relating two tag unions comes to when their stored rows hold the
    /// same tags.
    const SameTagRows = union(enum) {
        /// The pair is related.
        related,
        /// The pair is in flight with its tags scheduled, and what is left
        /// is relating these two extensions.
        relate_exts: struct { a: Var, b: Var },
        /// The pair needs `unifyVars`.
        not_same_rows,
    };

    /// Relate the pair `a_var`, `b_var`, resolved as `a` and `b` and not in
    /// flight, when they are two tag unions whose stored rows are each a
    /// whole row, with no further row or alias as extension, and hold the
    /// same names in the same order, already ordered by name, each with as
    /// many payloads on both sides. That is `unifyTwoTagUnions` when
    /// gathering finds each row as it is stored and partitioning finds every
    /// tag shared: the payloads relate pairwise, then the extensions, and the
    /// pair merges into a row of the shared tags over `a`'s extension. The
    /// shared tags are read from the two stored rows, and a pair whose
    /// payloads and extensions are already the same classes merges at once.
    fn relateSameTagRows(self: *Self, a_var: Var, b_var: Var, a: ResolvedVarWord, b: ResolvedVarWord) Error!SameTagRows {
        if (a.word.kind != .tag_union or b.word.kind != .tag_union) return .not_same_rows;
        const store = self.types_store;
        const a_row = store.tagUnionAt(a.desc_idx);
        const b_row = store.tagUnionAt(b.desc_idx);
        if (a_row.tags.count != b_row.tags.count) return .not_same_rows;
        if (!self.endsTagRow(a_row.ext) or !self.endsTagRow(b_row.ext)) return .not_same_rows;

        const in_both = &self.scratch.in_both_tags;
        const both_start: u32 = @intCast(in_both.len());
        var children_related = store.resolveDescIdx(a_row.ext) == store.resolveDescIdx(b_row.ext);
        {
            const a_tags = store.tags.sliceRange(a_row.tags);
            const b_tags = store.tags.sliceRange(b_row.tags);
            const a_names = a_tags.items(.name);
            for (a_names, b_tags.items(.name), a_tags.items(.args), b_tags.items(.args), 0..) |a_name, b_name, a_args, b_args, index| {
                if (!a_name.eql(b_name) or a_args.count != b_args.count) return .not_same_rows;
                if (index != 0 and Ident.textOrder(self.ident_store.getText(a_names[index - 1]), self.ident_store.getText(a_name)) == .gt) {
                    return .not_same_rows;
                }
                children_related = children_related and self.sameClasses(a_args, b_args);
            }
            try in_both.ensureUnusedCapacity(self.scratch.gpa, a_tags.len);
            for (0..a_tags.len) |index| {
                _ = in_both.appendAssumeCapacity(.{ .a = a_tags.get(index), .b = b_tags.get(index) });
            }
        }
        const shared = in_both.rangeToEnd(both_start);
        const pair: MergePair = .{ .a = a.var_, .b = b.var_, .rank = Rank.min(a.word.rank, b.word.rank) };
        // Each row is one part, and both merge into the row built here, so no
        // part keeps a tag the merged row copies.
        const no_marked_copies: u32 = @intCast(self.scratch.marked_tag_copies.items.len);

        if (children_related) {
            try self.processSharedTagsAfterChildren(.{
                .pair = pair,
                .shared_tags_range = shared,
                .both_extended = null,
                .ext = a_row.ext,
                .marked_copies_start = no_marked_copies,
                .marked_copies_end = no_marked_copies,
            });
            return .related;
        }
        try self.enterGuardedPair(a_var, b_var);
        try self.unifySharedTags(pair, shared, null, a_row.ext, no_marked_copies);
        return .{ .relate_exts = .{ .a = a_row.ext, .b = b_row.ext } };
    }

    /// Whether gathering a tag row stops at `ext`: its class is neither an
    /// alias, which gathering looks through, nor a further tag row.
    fn endsTagRow(self: *const Self, ext: Var) bool {
        return switch (self.types_store.kindOf(ext)) {
            .alias, .tag_union => false,
            .flex, .rigid, .field_presence, .err, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .empty_tag_union => true,
        };
    }

    /// Whether a class of this kind relates to an alias as it relates to the
    /// alias's backing, with nothing else to do first.
    fn relatesAsAliasBacking(kind: types_mod.types.ContentKind) bool {
        return switch (kind) {
            .rigid, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => true,
            // A flex that reaches here is not plain: it may be a bounded row
            // extension, carry a literal the relation determines, or defer
            // constraints. A presence fact never relates to an alias, and an
            // erroneous type relates to nothing.
            .flex, .field_presence, .err => false,
            // Two aliases relate by their identities.
            .alias => false,
        };
    }

    /// The variable a merged type holds for a part its two sides hold as
    /// `a_part` and `b_part`, which the merge relates: `kept`'s, unless only
    /// the other one names the whole type by an alias. The two are one type, and a merge drops
    /// no alias name a side was written with (design.md "Type Alias
    /// Invariant").
    fn keptPart(self: *const Self, kept: MergeSide, a_part: Var, b_part: Var) Var {
        const kept_part, const other_part = switch (kept) {
            .a => .{ a_part, b_part },
            .b => .{ b_part, a_part },
        };
        const store = self.types_store;
        if (store.kindOf(kept_part) != .alias and store.aliasNamesWholeType(other_part)) return other_part;
        return kept_part;
    }

    /// `keptPart` for each position of two ranges of the same length. The
    /// result is `kept`'s own range when every part is kept from it.
    fn keptParts(self: *Self, kept: MergeSide, a_parts: Var.SafeList.Range, b_parts: Var.SafeList.Range) std.mem.Allocator.Error!Var.SafeList.Range {
        std.debug.assert(a_parts.len() == b_parts.len());
        const store = self.types_store;
        const kept_parts = switch (kept) {
            .a => a_parts,
            .b => b_parts,
        };
        const count = kept_parts.len();
        var first: u32 = 0;
        while (first < count) : (first += 1) {
            const kept_part = store.getVarAt(kept_parts, first);
            if (self.keptPart(kept, store.getVarAt(a_parts, first), store.getVarAt(b_parts, first)) != kept_part) break;
        } else return kept_parts;

        const mixed = &self.scratch.kept_parts;
        mixed.clearRetainingCapacity();
        try mixed.ensureTotalCapacity(self.scratch.gpa, count);
        for (store.sliceVars(a_parts), store.sliceVars(b_parts)) |a_part, b_part| {
            mixed.appendAssumeCapacity(self.keptPart(kept, a_part, b_part));
        }
        return store.appendVars(mixed.items);
    }

    /// The stored row two applications of one declaration merge into: `b`'s,
    /// stored as `b_row`, over the arguments `keptParts` gives.
    fn mergedNominalRow(self: *Self, a_type: NominalType, b_type: NominalType, b_row: types_mod.Descriptor.Row) std.mem.Allocator.Error!types_mod.Descriptor.Row {
        const args = try self.keptParts(.b, a_type.args, b_type.args);
        if (args.start == b_type.args.start) return b_row;
        var merged = b_type;
        merged.args = args;
        return self.types_store.rowOfContent(.{ .structure = .{ .nominal_type = merged } });
    }

    /// The stored row two uses of one alias merge into: `b`'s, stored as
    /// `b_row`, over the backing and arguments `keptParts` gives.
    fn mergedAliasRow(self: *Self, a_alias: Alias, b_alias: Alias, b_row: types_mod.Descriptor.Row) std.mem.Allocator.Error!types_mod.Descriptor.Row {
        const parts = try self.keptParts(.b, a_alias.vars.nonempty, b_alias.vars.nonempty);
        if (parts.start == b_alias.vars.nonempty.start) return b_row;
        var merged = b_alias;
        merged.vars.nonempty = parts;
        return self.types_store.rowOfContent(.{ .alias = merged });
    }

    /// Whether each variable of `a_vars` is already in the class of the
    /// variable of `b_vars` at its position, so that relating the two ranges
    /// pairwise relates nothing. The ranges have the same length.
    fn sameClasses(self: *const Self, a_vars: Var.SafeList.Range, b_vars: Var.SafeList.Range) bool {
        std.debug.assert(a_vars.len() == b_vars.len());
        for (self.types_store.sliceVars(a_vars), self.types_store.sliceVars(b_vars)) |a_arg, b_arg| {
            if (self.types_store.resolveDescIdx(a_arg) != self.types_store.resolveDescIdx(b_arg)) return false;
        }
        return true;
    }

    /// Schedule the argument pairs of two uses of one alias, and what follows
    /// them: `merge` and the relation of the two backings.
    fn scheduleSameAliasArgs(
        self: *Self,
        merge_after: StoredMerge,
        a_args_range: Var.SafeList.Range,
        b_args_range: Var.SafeList.Range,
        a_backing_var: Var,
        b_backing_var: Var,
    ) std.mem.Allocator.Error!void {
        const did_arg_error_flag = try self.newMismatchFlag();
        // Rust compiler comment:
        // Don't report real_var mismatches, because they must always be surfaced higher, from the argument types.
        try self.pushWorkFrame(.same_alias_after_args, .{
            .merge = merge_after,
            .a_backing_var = a_backing_var,
            .b_backing_var = b_backing_var,
            .did_arg_error_flag = did_arg_error_flag,
        });

        var i: u32 = a_args_range.len();
        while (i > 0) {
            i -= 1;
            try self.scheduleGuardedPair(
                self.types_store.getVarAt(a_args_range, i),
                self.types_store.getVarAt(b_args_range, i),
                .{ .set_flag = did_arg_error_flag },
            );
        }
    }

    /// The side whose stored content is what relating `a` and `b` merges
    /// them into, when the relation is nothing more than that merge; null
    /// when the pair needs `unifyVars`.
    ///
    /// These are the `unifyVars` cases that end in `merge` with one side's
    /// own content and do nothing else. Either one side is a plain flex
    /// (`isPlainFlex`), so no constraint is deferred, no literal is
    /// determined and no row bound is checked, and the other side's content
    /// is one `contentForMerge` returns as it is (`mergeStoresContentOf`);
    /// or the two sides store the same content, of a kind that unifies with
    /// itself by merging (`sameContentMerges`).
    fn storedContentMerge(self: *Self, a: ResolvedVarWord, b: ResolvedVarWord) ?MergeSide {
        const a_plain = self.isPlainFlex(a);
        const b_plain = self.isPlainFlex(b);
        if (a_plain and b_plain) {
            // Two flexes merge into a flex with `a`'s name if it has one, else
            // `b`'s, and with the canonical empty constraint range.
            const a_flex = self.types_store.flexAt(a.desc_idx);
            const b_flex = self.types_store.flexAt(b.desc_idx);
            const kept: MergeSide = if (a_flex.name == null) .b else .a;
            const kept_constraints = switch (kept) {
                .a => a_flex.constraints,
                .b => b_flex.constraints,
            };
            const empty = StaticDispatchConstraint.SafeList.Range.empty();
            return if (kept_constraints.start == empty.start) kept else null;
        }
        if (a_plain) return if (self.mergeStoresContentOf(b, a)) .b else null;
        if (b_plain) return if (self.mergeStoresContentOf(a, b)) .a else null;
        return if (self.sameContentMerges(a, b)) .b else null;
    }

    /// Whether `a` and `b` store the same content and relating them merges
    /// them into it, relating nothing else and failing nowhere.
    fn sameContentMerges(self: *const Self, a: ResolvedVarWord, b: ResolvedVarWord) bool {
        if (a.word.kind != b.word.kind) return false;
        switch (a.word.kind) {
            .empty_record, .empty_tag_union => return true,
            // The same presence merges into itself.
            .field_presence => return self.types_store.sameStoredContent(a.desc_idx, b.desc_idx),
            // One application with the same arguments: every argument pair
            // is one variable. An application of an invalid declaration
            // merges to an erroneous type instead.
            .nominal_type => return self.types_store.sameStoredContent(a.desc_idx, b.desc_idx) and
                !self.types_store.nominalDeclIsInvalid(self.types_store.nominalAt(a.desc_idx)),
            // Two rigids never unify, two erroneous types do not merge, and
            // every other kind relates its parts or rewrites what it merges.
            .rigid, .err, .flex, .alias, .tuple, .record, .tag_union, .fn_pure, .fn_effectful, .fn_unbound => return false,
        }
    }

    /// Whether `resolved` is a flex that states nothing: it has no
    /// constraints and no literal marker, and it is not a bounded row
    /// extension or an uncommitted record tail (design.md "Uncommitted Record
    /// Tails").
    fn isPlainFlex(self: *const Self, resolved: ResolvedVarWord) bool {
        if (resolved.word.kind != .flex or resolved.word.literal() != .none) return false;
        const flags = resolved.word.flags();
        if (flags.bounded_row_ext or flags.uncommitted_record_tail or flags.uncommitted_copy) return false;
        return self.types_store.flexAt(resolved.desc_idx).constraints.len() == 0;
    }

    /// Whether the plain flex `flex` merging with `other` merges into
    /// `other`'s stored content exactly.
    fn mergeStoresContentOf(self: *Self, other: ResolvedVarWord, flex: ResolvedVarWord) bool {
        const targets: RowMergeTargets = .{ .a = flex.desc_idx, .b = other.desc_idx };
        return switch (other.word.kind) {
            .nominal_type, .tuple, .empty_record, .empty_tag_union, .alias, .rigid, .fn_effectful, .fn_unbound => true,
            // The merge discharges a pure function's effect dependencies.
            .fn_pure => self.types_store.funcAt(other.desc_idx).effect_deps.start == Var.SafeList.Range.empty().start,
            // A row is rewritten when its extension reaches the merged class.
            .record => !self.rowExtReachesDesc(.record, self.types_store.recordAt(other.desc_idx).ext, targets),
            .tag_union => !self.rowExtReachesDesc(.tag_union, self.types_store.tagUnionAt(other.desc_idx).ext, targets),
            // A committed value meeting a default takes `required` and leaves
            // the default unmerged.
            .field_presence => self.types_store.fieldPresenceAt(other.desc_idx) != .defaulted,
            // An erroneous type merges only with a flex that states no
            // requirement, and a flex that is not plain has constraints or a
            // literal to carry over.
            .err, .flex => false,
        };
    }

    /// How a handler absorbed a mismatch instead of propagating it.
    const AbsorbedMismatch = enum { ignored, flagged };

    fn handleTypeMismatch(self: *Self) Error!AbsorbedMismatch {
        const stack = &self.scratch.unify_work_stack;
        while (stack.items().len != 0) {
            const top = stack.items().len - 1;
            const frame = &stack.items()[top];
            switch (std.meta.activeTag(frame.*)) {
                .guard_handler => {
                    const handler = frame.guard_handler;
                    stack.shrinkRetainingCapacity(top);
                    self.truncateVisited(handler.visited_vars_len);
                    self.unresolved_a = handler.saved_unresolved_a;
                    self.unresolved_b = handler.saved_unresolved_b;
                },
                .restore_enclosing_records => {
                    const saved = frame.restore_enclosing_records;
                    stack.shrinkRetainingCapacity(top);
                    self.enclosing_records = saved;
                },
                .mismatch_handler => {
                    // Read before the slot is released: applying the handler
                    // may push frames into it.
                    const handler = frame.mismatch_handler;
                    stack.shrinkRetainingCapacity(top);
                    if (handler != .propagate) return try self.applyMismatchHandling(handler);
                },
                .root_pair,
                .guarded_pair,
                .unify_vars,
                .merge,
                .merge_stored,
                .same_alias_after_args,
                .shared_fields_after_children,
                .shared_tags_after_children,
                => stack.shrinkRetainingCapacity(top),
            }
        }

        return error.TypeMismatch;
    }

    fn applyMismatchHandling(self: *Self, handling: MismatchHandling) Error!AbsorbedMismatch {
        switch (handling) {
            .propagate => return error.TypeMismatch,
            .ignore => return .ignored,
            .set_flag => |flag_idx| {
                self.scratch.mismatch_flags.items()[flag_idx] = true;
                return .flagged;
            },
            .record_then_propagate => |record| {
                self.scratch.mismatch_evidence.record = record;
                return error.TypeMismatch;
            },
            .record_method_conflict => |conflict| {
                if (self.scratch.mismatch_evidence.method_conflict == null) {
                    self.scratch.mismatch_evidence.method_conflict = conflict;
                }
                return error.TypeMismatch;
            },
            .record_repeated_label_row => |row| {
                self.scratch.mismatch_evidence.repeated_label_row = row;
                return error.TypeMismatch;
            },
            .record_local_context => |decl| {
                self.scratch.mismatch_evidence.local_context = decl;
                return error.TypeMismatch;
            },
        }
    }

    fn isBoundedRowExt(self: *Self, var_: Var) bool {
        return self.types_store.flagsOf(var_).bounded_row_ext;
    }

    fn checkTagRowKind(self: *Self, other: ResolvedVarWord) Error!void {
        if (other.word.requiresTagRow()) return;
        var current = other;
        var remaining = self.types_store.len();
        while (remaining > 0) : (remaining -= 1) {
            switch (current.word.kind) {
                .flex, .rigid, .tag_union => {
                    if (current.word.flags().uncommitted_record_tail or current.word.requiresRecordRow()) return error.TypeMismatch;
                    // A literal's type is a number or a string, never a tag
                    // union.
                    if (current.word.kind == .flex and self.isLiteralType(current)) return error.TypeMismatch;
                    // A transparent alias keeps its own spelling. The
                    // obligation must reach its backing's independent uses.
                    if (other.word.kind == .alias) try self.types_store.unifierRequireTagRow(current.var_);
                    return;
                },
                .alias => current = self.types_store.resolveVarWord(self.types_store.aliasBackingVarAt(current.desc_idx)),
                .empty_tag_union, .err => return,
                .field_presence, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record => return error.TypeMismatch,
            }
        }
        return error.TypeMismatch;
    }

    /// A class that must stay a record row (`requires_record_row`: a record
    /// pattern's `..rest` binder, or a type variable an annotation writes
    /// after a record's `..`) relates only to a record row: a flex that is
    /// not a tag row or a literal's type, a rigid that is itself a record
    /// row, a record, the empty record, or an alias of one (design.md "Record
    /// Row Variables"). A rigid relates to no structure,
    /// so within its definition it stays a record row by itself: only its
    /// copies, which are flexes, are checked against what they meet, and the
    /// rigid only refuses to join a class that must be a tag row when it is
    /// not also one (an annotation that ends both rows with it, which
    /// checking reports where it writes the second, in
    /// `Check.requireAnnotatedRowExtKind`).
    fn checkRecordRowKind(self: *Self, required: ResolvedVarWord, other: ResolvedVarWord) Error!void {
        if (other.word.requiresRecordRow()) return;
        var current = other;
        var remaining = self.types_store.len();
        if (required.word.kind == .rigid) {
            if (required.word.requiresTagRow()) return;
            while (remaining > 0) : (remaining -= 1) {
                if (current.word.requiresTagRow()) return error.TypeMismatch;
                if (current.word.kind != .alias) return;
                current = self.types_store.resolveVarWord(self.types_store.aliasBackingVarAt(current.desc_idx));
            }
            return error.TypeMismatch;
        }
        while (remaining > 0) : (remaining -= 1) {
            switch (current.word.kind) {
                .flex, .rigid => {
                    if (current.word.requiresRecordRow()) return;
                    if (current.word.requiresTagRow()) return error.TypeMismatch;
                    // A rigid stands for any type its caller chooses unless
                    // its annotation writes it after a record's `..`.
                    if (current.word.kind == .rigid) return error.TypeMismatch;
                    // A literal's type is a number or a string, never a
                    // record.
                    if (current.word.kind == .flex and self.isLiteralType(current)) return error.TypeMismatch;
                    // A transparent alias keeps its own spelling. The
                    // obligation must reach its backing's independent uses.
                    if (other.word.kind == .alias) try self.types_store.unifierRequireRecordRow(current.var_);
                    return;
                },
                .alias => current = self.types_store.resolveVarWord(self.types_store.aliasBackingVarAt(current.desc_idx)),
                .record, .empty_record, .err => return,
                .field_presence, .tag_union, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_tag_union => return error.TypeMismatch,
            }
        }
        return error.TypeMismatch;
    }

    /// Whether a flex class is the still-undetermined type of a literal: it
    /// carries a literal marker or a literal conversion requirement.
    fn isLiteralType(self: *Self, flex: ResolvedVarWord) bool {
        if (flex.word.literal() != .none) return true;
        const constraints = self.types_store.flexAt(flex.desc_idx).constraints;
        for (self.types_store.sliceStaticDispatchConstraints(constraints)) |constraint| {
            if (constraint.origin.literalKind() != null) return true;
        }
        return false;
    }

    /// The bounded extension a row reaches along its extension chain, so that
    /// tags added at the end of the chain would extend it; null when the chain
    /// reaches none.
    fn boundedExtOfRow(self: *Self, tag_union: TagUnion) ?Var {
        var ext = tag_union.ext;
        var remaining = self.types_store.len();
        while (remaining > 0) : (remaining -= 1) {
            if (self.isBoundedRowExt(ext)) return self.types_store.resolveVar(ext).var_;
            switch (self.types_store.resolveVar(ext).desc.content) {
                .alias => |alias| ext = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .tag_union => |next| ext = next.ext,
                    .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .empty_tag_union => return null,
                },
                .flex, .rigid, .field_presence, .err => return null,
            }
        }
        base.invariant("checker invariant violated: a tag row's extension chain is cyclic", .{});
    }

    /// A bounded extension may close or stay open, never gain a tag. Joining
    /// a tagless row hands the bound to its flexible extension. A rigid tail
    /// is the caller's choice: the definition cannot promise it adds no tags.
    fn refuseTagsIntoBoundedExt(self: *Self, ext: ResolvedVarDesc, other: Var) Error!void {
        if (ext.desc.content != .flex or !ext.desc.flags.bounded_row_ext) return;
        var current = other;
        var saw_row = false;
        var remaining = self.types_store.len();
        while (remaining > 0) : (remaining -= 1) {
            switch (self.types_store.resolveVar(current).desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .tag_union => |tag_union| {
                        if (tag_union.tags.count != 0) return self.refuseBoundedRowTag(self.types_store.tags.get(tag_union.tags.start).name, ext.var_);
                        saw_row = true;
                        current = tag_union.ext;
                    },
                    .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .empty_tag_union => return,
                },
                .flex => {
                    // Direct flex merges already propagate the descriptor flag.
                    if (saw_row) try self.types_store.unifierMarkBoundedRowExt(current);
                    return;
                },
                .rigid => return error.TypeMismatch,
                .field_presence, .err => return,
            }
        }
        base.invariant("checker invariant violated: a tag row's extension chain is cyclic", .{});
    }

    fn refuseBoundedRowTag(self: *Self, tag: Ident.Idx, ext: Var) Error!void {
        if (self.scratch.bounded_row_violation == null) {
            self.scratch.bounded_row_violation = .{ .tag = tag, .ext = ext };
        }
        return error.TypeMismatch;
    }

    /// The deferred-literal marker of `content`, which only a flex carries.
    fn flexLiteral(content: Content) Flex.Literal {
        return switch (content) {
            .flex => |flex| flex.literal,
            .rigid, .alias, .structure, .field_presence, .err => .none,
        };
    }

    /// Whether a flex states a requirement of its own: a constraint, or the
    /// conversion a deferred literal's marker stands for (design.md "Deferred
    /// Literal Conversion"). An erroneous type relates to such a variable
    /// without replacing it.
    fn flexStatesRequirement(flex: Flex) bool {
        return flex.constraints.len() != 0 or flex.literal != .none;
    }

    fn unifyGuarded(self: *Self, a_var: Var, b_var: Var) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        try self.scheduleGuardedPair(a_var, b_var, .propagate);
    }

    /// `unifyGuarded` for the last pair a relation schedules, when nothing
    /// follows it that can fail. That pair's frame would be the next to run,
    /// so the pair is related now, above the frames already pushed, and gets
    /// no frame of its own.
    fn unifyGuardedNext(self: *Self, a_var: Var, b_var: Var) Error!void {
        try self.processGuardedPair(a_var, b_var);
    }

    /// Unify two vars
    /// Internal entry point for unification logic.
    fn unifyVars(self: *Self, vars: *const ResolvedVarDescs) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        try self.refuseTagsIntoBoundedExt(vars.a, vars.b.var_);
        try self.refuseTagsIntoBoundedExt(vars.b, vars.a.var_);

        // An erroneous type determines nothing: it leaves a marked variable
        // as it is.
        if (flexLiteral(vars.a.desc.content) != flexLiteral(vars.b.desc.content) and
            (vars.a.desc.content != .flex or vars.b.desc.content != .flex) and
            vars.a.desc.content != .err and vars.b.desc.content != .err)
        {
            _ = try self.scratch.determined_literals.append(self.scratch.gpa, self.unresolved_b orelse vars.b.var_);
        }

        switch (vars.a.desc.content) {
            .flex => |flex| {
                try self.unifyFlex(vars, flex, vars.b.desc.content);
            },
            .rigid => |rigid| {
                try self.unifyRigid(vars, rigid, vars.b.desc.content);
            },
            .alias => |a_alias| {
                try self.unifyAlias(vars, a_alias, vars.b.desc.content);
            },
            .field_presence => |a_field_presence| {
                try self.unifyFieldPresence(vars, a_field_presence, vars.b.desc.content);
            },
            .structure => |a_flat_type| {
                try self.unifyStructure(vars, a_flat_type, vars.b.desc.content);
            },
            .err => switch (vars.b.desc.content) {
                .flex => |b_flex| {
                    if (flexStatesRequirement(b_flex)) return error.ErroneousType;
                    try self.merge(vars, .err);
                },
                .rigid, .alias, .field_presence, .structure, .err => return error.ErroneousType,
            },
        }
    }

    /// Relate a field kind that is still a variable, `flex_var`, to the decided
    /// kind `presence` held by `vars`' other side. A committed value supplies
    /// every field it has, so it takes no construction-only default: its kind
    /// becomes `required` and the defaulted kind keeps its class, which a
    /// nominal declaration's backing shares with every opening of it (design.md
    /// "Defaulted Fields").
    fn unifyFlexWithFieldPresence(
        self: *Self,
        vars: *const ResolvedVarDescs,
        flex_var: Var,
        presence: types_mod.FieldPresence,
    ) Error!void {
        if (self.field_presence_relation == .committed_value and presence == .defaulted) {
            const required = try self.fresh(vars, .{ .field_presence = .required });
            try self.scheduleGuardedPair(flex_var, required, .propagate);
            return;
        }
        try self.merge(vars, .{ .field_presence = presence });
    }

    fn unifyFieldPresence(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_field_presence: types_mod.FieldPresence,
        b_content: Content,
    ) Error!void {
        switch (b_content) {
            .flex => |b_flex| {
                if (vars.b.desc.flags.uncommitted_record_tail) return error.TypeMismatch;
                try self.unifyFlexWithFieldPresence(vars, vars.b.var_, a_field_presence);
                // b should never have any static dispatch constraints, but if
                // it somehow does, ensure we record them (preserve soundness)
                std.debug.assert(b_flex.constraints.len() == 0);
                try self.recordDeferredConstraint(vars, b_flex.constraints);
            },
            .field_presence => |b_field_presence| {
                const merged: types_mod.FieldPresence = switch (a_field_presence) {
                    .required => switch (b_field_presence) {
                        .required => .required,
                        // A supplied field is required; the default stays
                        // with the kind that declared it, unmerged.
                        .defaulted => return,
                        .optional => return error.TypeMismatch,
                    },
                    .optional => switch (b_field_presence) {
                        .optional => .optional,
                        .required, .defaulted => return error.TypeMismatch,
                    },
                    .defaulted => |a_id| switch (b_field_presence) {
                        .required => return,
                        .defaulted => |b_id| if (a_id.eql(b_id))
                            types_mod.FieldPresence{ .defaulted = a_id }
                        else
                            return error.TypeMismatch,
                        .optional => return error.TypeMismatch,
                    },
                };
                try self.merge(vars, .{ .field_presence = merged });
            },
            // A poisoned presence var merges to err like every other content
            // (keeps kind unification commutative with the a-side err arm).
            .err => try self.merge(vars, .err),
            .rigid, .alias, .structure => return error.TypeMismatch,
        }
    }

    // Unify flex //

    /// Unify when `a` was a flex
    fn unifyFlex(self: *Self, vars: *const ResolvedVarDescs, a_flex: Flex, b_content: Content) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (vars.a.desc.flags.uncommitted_record_tail) {
            switch (b_content) {
                // Two row variables stay one uncommitted flex; the merge keeps
                // the mark.
                .flex => {},
                .structure => |b_flat| {
                    return self.unifyUncommittedWithStructure(vars, .a, b_flat);
                },
                .alias => |b_alias| return self.unifyGuarded(vars.a.var_, self.types_store.getAliasBackingVar(b_alias)),
                .rigid, .field_presence => return error.TypeMismatch,
                .err => {},
            }
        }

        switch (b_content) {
            .flex => |b_flex| {
                const mb_ident = blk: {
                    if (a_flex.name) |a_ident| {
                        break :blk a_ident;
                    } else {
                        break :blk b_flex.name;
                    }
                };

                const a_kept = try self.releaseHeldIntoBoundedRow(vars, vars.a.desc.flags.bounded_row_ext, vars.b.desc.flags.bounded_row_ext, a_flex.constraints);
                const b_kept = try self.releaseHeldIntoBoundedRow(vars, vars.b.desc.flags.bounded_row_ext, vars.a.desc.flags.bounded_row_ext, b_flex.constraints);
                const merged_constraints = try self.unifyStaticDispatchConstraints(
                    .{ .expected = vars.a.var_, .actual = vars.b.var_ },
                    a_kept,
                    b_kept,
                );
                try self.merge(vars, Content{ .flex = .{
                    .name = mb_ident,
                    .constraints = merged_constraints,
                    .literal = a_flex.literal.merged(b_flex.literal),
                } });
            },
            .rigid => |b_rigid| {
                try self.recordDeferredConstraint(vars, a_flex.constraints);
                try self.merge(vars, .{ .rigid = b_rigid });
            },
            .alias => |b_alias| {
                if (a_flex.constraints.len() == 0) {
                    try self.merge(vars, b_content);
                } else {
                    // Merge against backing var, so we don't loose static dispatch constraints
                    const backing_var = self.types_store.getAliasBackingVar(b_alias);
                    try self.unifyGuarded(vars.a.var_, backing_var);
                }
            },
            .structure => |b_flat| {
                try self.refuseRecordInOwnTail(vars, b_flat);
                try self.recordDeferredConstraint(vars, a_flex.constraints);
                try self.merge(vars, b_content);
            },
            .field_presence => |b_field_presence| {
                try self.unifyFlexWithFieldPresence(vars, vars.a.var_, b_field_presence);
                // a should never have any static dispatch constraints, but if
                // it somehow does, ensure we record them (preserve soundness)
                std.debug.assert(a_flex.constraints.len() == 0);
                try self.recordDeferredConstraint(vars, a_flex.constraints);
            },
            .err => {
                if (flexStatesRequirement(a_flex)) return error.ErroneousType;
                try self.merge(vars, .err);
            },
        }
    }

    /// A bounded row holds no requirement about the value it ends: the bound
    /// means no call supplies that value's type, so such a requirement is
    /// decided against the plain record or tag union (design.md "Methods On
    /// Open Rows"). When a row holding requirements joins a bounded row, the
    /// requirements it holds about its value are queued on the merged row,
    /// where the checker hands each to the value it is about, and only the
    /// rest stay on the merged class. Returns the constraints that stay.
    fn releaseHeldIntoBoundedRow(
        self: *Self,
        vars: *const ResolvedVarDescs,
        own_bounded: bool,
        other_bounded: bool,
        constraints: StaticDispatchConstraint.SafeList.Range,
    ) Error!StaticDispatchConstraint.SafeList.Range {
        if (own_bounded or !other_bounded) return constraints;
        const all = self.types_store.sliceStaticDispatchConstraints(constraints);
        const holds_any = for (all) |constraint| {
            if (constraint.receiver == .open_row_value) break true;
        } else false;
        if (!holds_any) return constraints;

        var held: std.ArrayListUnmanaged(StaticDispatchConstraint) = .empty;
        defer held.deinit(self.scratch.gpa);
        var kept: std.ArrayListUnmanaged(StaticDispatchConstraint) = .empty;
        defer kept.deinit(self.scratch.gpa);
        for (self.types_store.sliceStaticDispatchConstraints(constraints)) |constraint| {
            switch (constraint.receiver) {
                .open_row_value => try held.append(self.scratch.gpa, constraint),
                .holder => try kept.append(self.scratch.gpa, constraint),
            }
        }
        const held_range = try self.types_store.unifierAppendStaticDispatchConstraintsAfter(.empty(), held.items);
        try self.recordDeferredConstraint(vars, held_range);
        return try self.types_store.unifierAppendStaticDispatchConstraintsAfter(.empty(), kept.items);
    }

    // Unify rigid //

    /// Unify when `a` was a rigid
    fn unifyRigid(self: *Self, vars: *const ResolvedVarDescs, a_rigid: Rigid, b_content: Content) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        switch (b_content) {
            .flex => |b_flex| {
                // An uncommitted record tail never stands for a rigid row.
                if (vars.b.desc.flags.uncommitted_record_tail) return error.TypeMismatch;
                try self.recordDeferredConstraintOn(vars.a.var_, b_flex.constraints);
                try self.merge(vars, .{ .rigid = a_rigid });
            },
            .rigid => {
                // Distinct rigid vars are distinct opaque variables even when
                // their names match (the identical-var fast path has already
                // handled a rigid meeting itself).
                return error.TypeMismatch;
            },
            .alias => |b_alias| {
                // Aliases are transparent, so expand to the backing var and
                // unify that against the rigid. This mirrors the `.rigid` branch
                // of `unifyAlias`, keeping unification commutative.
                const backing_var = self.types_store.getAliasBackingVar(b_alias);
                try self.unifyGuarded(vars.a.var_, backing_var);
            },
            .structure => return error.TypeMismatch,
            .field_presence => return error.TypeMismatch,
            .err => return error.ErroneousType,
        }
    }

    // Unify alias //

    /// Unify when `a` was a alias
    fn unifyAlias(self: *Self, vars: *const ResolvedVarDescs, a_alias: Alias, b_content: Content) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        const backing_var = self.types_store.getAliasBackingVar(a_alias);

        switch (b_content) {
            .flex => |b_flex| {
                if (b_flex.constraints.len() == 0 and !vars.b.desc.flags.uncommitted_record_tail) {
                    try self.merge(vars, Content{ .alias = a_alias });
                } else {
                    // Merge against backing var, so we don't loose static dispatch constraints
                    try self.unifyGuarded(backing_var, vars.b.var_);
                }
            },
            .rigid => {
                try self.unifyGuarded(backing_var, vars.b.var_);
            },
            .alias => |b_alias| {
                const b_backing_var = self.types_store.getAliasBackingVar(b_alias);
                if (sameAliasIdentity(a_alias, b_alias)) {
                    try self.unifyTwoAliases(vars, a_alias, b_alias);
                } else {
                    try self.unifyGuarded(backing_var, b_backing_var);
                }
            },
            .structure => {
                // Structural aliases are transparent. The concrete structure
                // constrains the alias backing; alias spelling is checked
                // presentation data, not union-find representative shape.
                try self.unifyGuarded(backing_var, vars.b.var_);
            },
            // A presence fact is not a type: it can never unify with an alias
            // (two-axes invariant). Reaching here is a structural mismatch.
            .field_presence => return error.TypeMismatch,
            .err => return error.ErroneousType,
        }
    }

    /// Unify two aliases
    ///
    /// This function assumes the caller has already checked that the alias names match
    ///
    /// this checks:
    /// * that the arities are the same
    /// * that parallel arguments unify
    ///
    /// NOTE: the rust version of this function `unify_two_aliases` is *significantly* more
    /// complicated than the version here
    fn unifyTwoAliases(self: *Self, vars: *const ResolvedVarDescs, a_alias: Alias, b_alias: Alias) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        var a_args_range = a_alias.vars.nonempty;
        a_args_range.dropFirstElem();
        var b_args_range = b_alias.vars.nonempty;
        b_args_range.dropFirstElem();

        if (a_args_range.len() != b_args_range.len()) {
            return error.TypeMismatch;
        }

        var merge_after = self.storedMerge(vars, vars.b);
        merge_after.content = try self.mergedAliasRow(a_alias, b_alias, merge_after.content);
        try self.scheduleSameAliasArgs(
            merge_after,
            a_args_range,
            b_args_range,
            self.types_store.getAliasBackingVar(a_alias),
            self.types_store.getAliasBackingVar(b_alias),
        );
    }

    // Unify structure //

    /// Unify when `a` is a structure type
    fn unifyStructure(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_flat_type: FlatType,
        b_content: Content,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        switch (b_content) {
            .flex => |b_flex| {
                if (vars.b.desc.flags.uncommitted_record_tail) return self.unifyUncommittedWithStructure(vars, .b, a_flat_type);
                try self.refuseRecordInOwnTail(vars, a_flat_type);
                try self.recordDeferredConstraint(vars, b_flex.constraints);
                try self.merge(vars, Content{ .structure = a_flat_type });
            },
            .rigid => return error.TypeMismatch,
            .alias => |b_alias| {
                const backing_var = self.types_store.getAliasBackingVar(b_alias);
                // Structural aliases are transparent. The concrete structure
                // constrains the alias backing; alias spelling is checked
                // presentation data, not union-find representative shape.
                try self.unifyGuarded(vars.a.var_, backing_var);
            },
            .structure => |b_flat_type| {
                try self.unifyFlatType(vars, a_flat_type, b_flat_type);
            },
            // A presence fact is not a value structure: it can never unify with
            // a concrete type (two-axes invariant). This is a structural
            // mismatch.
            .field_presence => return error.TypeMismatch,
            .err => return error.ErroneousType,
        }
    }

    /// Unify when `a` is a structure type
    fn unifyFlatType(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_flat_type: FlatType,
        b_flat_type: FlatType,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        switch (a_flat_type) {
            .tuple => |a_tuple| {
                switch (b_flat_type) {
                    .tuple => |b_tuple| {
                        try self.unifyTuple(vars, a_tuple, b_tuple);
                    },
                    .record,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                }
            },
            .nominal_type => |a_type| {
                // An application of an invalid declaration merges to `.err`
                // successfully: the declaration error was already reported.
                const a_decl = self.types_store.lookupNominalDecl(a_type);
                if (a_decl) |decl| if (!self.types_store.getNominalDecl(decl).isValid()) {
                    try self.merge(vars, .err);
                    return;
                };

                switch (b_flat_type) {
                    .nominal_type => |b_type| {
                        // Two applications of one declaration share `a`'s
                        // declaration, which is valid.
                        if (!sameNominalIdentity(a_type, b_type) and self.types_store.nominalDeclIsInvalid(b_type)) {
                            try self.merge(vars, .err);
                            return;
                        }

                        try self.unifyNominalType(vars, a_type, b_type, a_decl);
                    },
                    .tag_union => |b_tag_union| {
                        // Try to unify nominal tag union (a) with anonymous tag union (b)
                        try self.unifyTagUnionWithNominal(vars, a_type, b_tag_union, .a_is_nominal);
                    },
                    // A closed row is committed: it never lifts (design.md
                    // "Uncommitted Record Tails").
                    .empty_tag_union => {
                        if (!vars.b.desc.flags.uncommitted_tag_tail) self.refusePlainRow(a_type, .tag_union, vars.b.var_, .a_is_nominal);
                        return error.TypeMismatch;
                    },
                    .record => |b_record| {
                        // Try to unify nominal record (a) with anonymous record (b)
                        try self.unifyRecordWithNominal(vars, a_type, b_record.fields, b_record.ext, .a_is_nominal);
                    },
                    .empty_record => {
                        self.refusePlainRow(a_type, .record, vars.b.var_, .a_is_nominal);
                        return error.TypeMismatch;
                    },
                    .tuple, .fn_pure, .fn_effectful, .fn_unbound => return error.TypeMismatch,
                }
            },
            .fn_pure => |a_func| {
                switch (b_flat_type) {
                    .fn_pure => |b_func| {
                        try self.unifyFunc(vars, a_func, b_func, .a);
                    },
                    .fn_unbound => |b_func| {
                        // pure unifies with unbound -> pure, which makes every
                        // function the unbound side's effect depends on pure
                        try self.demandPureEffectDeps(b_func.effect_deps);
                        try self.unifyFunc(vars, a_func, b_func, .a);
                    },
                    .fn_effectful => {
                        // pure cannot unify with effectful
                        return error.TypeMismatch;
                    },
                    .record,
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                }
            },
            .fn_effectful => |a_func| {
                switch (b_flat_type) {
                    .fn_effectful => |b_func| {
                        try self.unifyFunc(vars, a_func, b_func, .a);
                    },
                    .fn_unbound => |b_func| {
                        // effectful unifies with unbound -> effectful
                        try self.unifyFunc(vars, a_func, b_func, .a);
                    },
                    .fn_pure => {
                        // effectful cannot unify with pure
                        return error.TypeMismatch;
                    },
                    .record,
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                }
            },
            .fn_unbound => |a_func| {
                switch (b_flat_type) {
                    .fn_pure => |b_func| {
                        // unbound unifies with pure -> pure, which makes every
                        // function the unbound side's effect depends on pure
                        try self.demandPureEffectDeps(a_func.effect_deps);
                        try self.unifyFunc(vars, a_func, b_func, .b);
                    },
                    .fn_effectful => |b_func| {
                        // unbound unifies with effectful -> effectful
                        try self.unifyFunc(vars, a_func, b_func, .b);
                    },
                    .fn_unbound => |b_func| {
                        // unbound unifies with unbound -> unbound
                        try self.unifyFunc(vars, a_func, b_func, .a);
                    },
                    .record,
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                }
            },
            .record => |a_record| {
                switch (b_flat_type) {
                    .empty_record => {
                        try self.unifyRowWithEmptyRecord(self.unresolved_b.?, a_record.fields, a_record.ext);
                    },
                    .record => |b_record| {
                        try self.unifyTwoRecords(
                            vars,
                            a_record.fields,
                            a_record.ext,
                            b_record.fields,
                            b_record.ext,
                        );
                    },
                    .nominal_type => |b_type| {
                        // Try to unify anonymous record (a) with nominal record (b)
                        if (self.types_store.nominalDeclIsInvalid(b_type)) {
                            try self.merge(vars, .err);
                            return;
                        }
                        try self.unifyRecordWithNominal(vars, b_type, a_record.fields, a_record.ext, .b_is_nominal);
                    },
                    .tuple,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                }
            },
            .empty_record => {
                switch (b_flat_type) {
                    .empty_record => {
                        try self.merge(vars, Content{ .structure = .empty_record });
                    },

                    .record => |b_record| {
                        try self.unifyRowWithEmptyRecord(self.unresolved_a.?, b_record.fields, b_record.ext);
                    },
                    .nominal_type => |b_type| {
                        // The empty record is committed: it never lifts.
                        if (self.types_store.nominalDeclIsInvalid(b_type)) {
                            try self.merge(vars, .err);
                            return;
                        }
                        self.refusePlainRow(b_type, .record, vars.a.var_, .b_is_nominal);
                        return error.TypeMismatch;
                    },
                    .tuple,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                }
            },
            .tag_union => |a_tag_union| {
                switch (b_flat_type) {
                    .empty_tag_union => {
                        if (a_tag_union.tags.len() == 0) {
                            try self.unifyGuarded(a_tag_union.ext, vars.b.var_);
                        } else {
                            self.scratch.frame_refused_tag_tails.b = vars.b.var_;
                            return error.TypeMismatch;
                        }
                    },
                    .tag_union => |b_tag_union| {
                        try self.unifyTwoTagUnions(vars, a_tag_union, b_tag_union);
                    },
                    .nominal_type => |b_type| {
                        // Try to unify anonymous tag union (a) with nominal tag union (b)
                        if (self.types_store.nominalDeclIsInvalid(b_type)) {
                            try self.merge(vars, .err);
                            return;
                        }
                        try self.unifyTagUnionWithNominal(vars, b_type, a_tag_union, .b_is_nominal);
                    },
                    .tuple,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .record,
                    .empty_record,
                    => return error.TypeMismatch,
                }
            },
            .empty_tag_union => {
                switch (b_flat_type) {
                    .empty_tag_union => {
                        // An unlisted-tags tail stands for tags a declaration
                        // may gain, which a closed row has no room for, and
                        // two declarations' tails stand for different tags.
                        const a_unlisted = self.types_store.isUnlistedTagsTail(vars.a.var_);
                        if (a_unlisted != self.types_store.isUnlistedTagsTail(vars.b.var_)) return error.TypeMismatch;
                        if (a_unlisted) {
                            const a_decl = self.types_store.unlistedTagTailDecl(vars.a.var_);
                            const b_decl = self.types_store.unlistedTagTailDecl(vars.b.var_);
                            if (a_decl != null and b_decl != null and a_decl != b_decl) return error.TypeMismatch;
                        }
                        try self.merge(vars, Content{ .structure = .empty_tag_union });
                    },
                    .tag_union => |b_tag_union| {
                        if (b_tag_union.tags.len() == 0) {
                            try self.unifyGuarded(vars.a.var_, b_tag_union.ext);
                        } else {
                            self.scratch.frame_refused_tag_tails.a = vars.a.var_;
                            return error.TypeMismatch;
                        }
                    },
                    .nominal_type => |b_type| {
                        // A committed empty tag union never lifts.
                        if (self.types_store.nominalDeclIsInvalid(b_type)) {
                            try self.merge(vars, .err);
                            return;
                        }
                        if (!vars.a.desc.flags.uncommitted_tag_tail) self.refusePlainRow(b_type, .tag_union, vars.a.var_, .b_is_nominal);
                        return error.TypeMismatch;
                    },
                    .tuple,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .record,
                    .empty_record,
                    => return error.TypeMismatch,
                }
            },
        }
    }

    /// unify tuples
    ///
    /// this checks:
    /// * that the arities are the same
    /// * that parallel arguments unify
    fn unifyTuple(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_tuple: Tuple,
        b_tuple: Tuple,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (a_tuple.elems.len() != b_tuple.elems.len()) {
            return error.TypeMismatch;
        }

        // Unify element types first (recursion guard in unifyGuarded prevents infinite loops)
        var merge_after = self.storedMerge(vars, vars.b);
        const elems = try self.keptParts(.b, a_tuple.elems, b_tuple.elems);
        if (elems.start != b_tuple.elems.start) {
            merge_after.content = try self.types_store.rowOfContent(.{ .structure = .{ .tuple = .{ .elems = elems } } });
        }
        try self.pushWorkFrame(.merge_stored, merge_after);
        var i: u32 = a_tuple.elems.len();
        while (i > 0) {
            i -= 1;
            try self.scheduleGuardedPair(
                self.types_store.getVarAt(a_tuple.elems, i),
                self.types_store.getVarAt(b_tuple.elems, i),
                .propagate,
            );
        }
    }

    // Unify nominal type //

    /// Unify two nominal type applications: identity, arity, then actual
    /// args pairwise. Backing types are never inspected here—nominal
    /// identity is the whole contract (callers already short-circuited
    /// applications of invalid declarations to `.err`). `decl_idx` is `a`'s
    /// declaration, if it has one.
    fn unifyNominalType(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_type: NominalType,
        b_type: NominalType,
        decl_idx: ?types_mod.NominalDecl.Idx,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (!sameNominalIdentity(a_type, b_type)) {
            return error.TypeMismatch;
        }

        if (a_type.args.count != b_type.args.count) {
            return error.TypeMismatch;
        }

        var merge_after = self.storedMerge(vars, vars.b);
        merge_after.content = try self.mergedNominalRow(a_type, b_type, merge_after.content);
        try self.pushWorkFrame(.merge_stored, merge_after);
        try self.scheduleNominalArgs(a_type, b_type, decl_idx);
    }

    /// Schedule the argument pairs of two applications of the declaration
    /// `decl_idx`, if they have one, with the same number of arguments.
    fn scheduleNominalArgs(
        self: *Self,
        a_type: NominalType,
        b_type: NominalType,
        decl_idx: ?types_mod.NominalDecl.Idx,
    ) std.mem.Allocator.Error!void {
        // A body-local declaration's trailing context arguments (design.md
        // "Body-Local Type Context") name the instantiation of the enclosing
        // functions its values belong to.
        const context_len: u32 = if (decl_idx) |idx| self.types_store.getNominalDecl(idx).flags.context_len else 0;
        const declared_len = a_type.args.len() - context_len;
        var i: u32 = a_type.args.len();
        while (i > 0) {
            i -= 1;
            try self.scheduleGuardedPair(
                self.types_store.getVarAt(a_type.args, i),
                self.types_store.getVarAt(b_type.args, i),
                if (i < declared_len) .propagate else .{ .record_local_context = decl_idx.? },
            );
        }
    }

    /// The result of the unifier's declaration-backed opening operation.
    const OpenedNominal = union(enum) {
        /// The instantiated backing (template with actual args substituted).
        opened: Var,
        /// The application carries no source declaration, so there is no
        /// declaration to open (possible only for hand-constructed types).
        no_decl,
    };

    /// The explicit opening operation for the nominal-vs-structural lift
    /// (issue #9983): resolve the application's declaration in this store's
    /// declaration table and instantiate its backing template with the
    /// application's actual args substituted for the declaration's formals.
    /// Callers have already handled invalid declarations and enforced the
    /// opacity capability (`canLiftInner`).
    ///
    /// Freshly minted vars are recorded in `scratch.fresh_vars` so the caller
    /// of `unify` performs the same region/rank bookkeeping it does for every
    /// other var unification creates.
    fn openNominalBacking(self: *Self, vars: *const ResolvedVarDescs, nominal: NominalType, direction: NominalDirection) std.mem.Allocator.Error!OpenedNominal {
        const decl_idx = self.types_store.lookupNominalDecl(nominal) orelse {
            if (nominal.sourceDecl().present) {
                // Invariant: every keyed nominal application in a store can
                // resolve its declaration in that store.
                base.invariant("unify invariant violated: nominal application has a source declaration but no declaration table entry", .{});
            }
            return .no_decl;
        };
        const decl = self.types_store.getNominalDecl(decl_idx);
        std.debug.assert(decl.isValid());

        const args = self.types_store.sliceNominalArgs(nominal);

        // One opening per (declaration, resolved arg roots) per unify call:
        // reusing the first instantiated backing keeps the graph FIXED, so
        // the in-progress pair guard can terminate cyclic anonymous
        // structures lifting into recursive nominals (see `opened_nominals`).
        memo_check: for (self.scratch.opened_nominals.items) |memo| {
            if (memo.decl != decl_idx) continue;
            if (memo.args.count != args.len) continue;
            const memo_args = self.scratch.opened_nominal_args.sliceRange(memo.args);
            for (memo_args, args) |memo_arg, arg| {
                if (!self.types_store.sameClass(memo_arg, arg)) {
                    continue :memo_check;
                }
            }
            return .{ .opened = memo.opened };
        }

        const memo_args_range = blk: {
            const start: u32 = @intCast(self.scratch.opened_nominal_args.len());
            for (args) |arg| {
                _ = try self.scratch.opened_nominal_args.append(self.scratch.gpa, self.types_store.resolveVar(arg).var_);
            }
            break :blk VarSafeList.Range{ .start = @fromBackingInt(@intCast(start)), .count = @intCast(args.len) };
        };

        // An earlier call in this generalization scope may already have
        // opened this application; its backing is pure structure, so this
        // call unifies against the same graph.
        if (self.scratch.persistentOpening(.{
            .decl = decl_idx,
            .args = self.scratch.opened_nominal_args.sliceRange(memo_args_range),
        })) |opened| if (self.types_store.resolveVar(opened).desc.content == .structure) {
            try self.scratch.opened_nominals.append(self.scratch.gpa, .{
                .decl = decl_idx,
                .args = memo_args_range,
                .opened = opened,
            });
            try self.scratch.opened_nominal_persistable.append(self.scratch.gpa, false);
            return .{ .opened = opened };
        };

        const baseline: u32 = @intCast(self.types_store.len());
        const opening = try instantiate_mod.openNominalBackingRecorded(
            self.types_store,
            self.ident_store,
            &self.scratch.open_var_map,
            decl_idx,
            decl,
            args,
            Rank.min(vars.a.desc.rank, vars.b.desc.rank),
        );
        const opened = opening.opened;

        // Every var minted by the instantiation needs the caller's post-unify
        // bookkeeping (regions, rank pools), exactly like `fresh()` vars.
        const now: u32 = @intCast(self.types_store.len());
        try self.scratch.fresh_vars.ensureUnusedCapacity(self.scratch.gpa, now - baseline);
        var fresh_int: u32 = baseline;
        while (fresh_int < now) : (fresh_int += 1) {
            const minted: Var = @fromBackingInt(@intCast(fresh_int));
            _ = self.scratch.fresh_vars.appendAssumeCapacity(.{ .var_ = minted, .rank = self.types_store.rankOf(minted) });
        }
        try self.scratch.opened_applications.append(self.scratch.gpa, .{
            .minted_start = baseline,
            .minted_end = now,
            .application = switch (direction) {
                .a_is_nominal => vars.a.var_,
                .b_is_nominal => vars.b.var_,
            },
        });

        try self.scratch.opened_nominals.append(self.scratch.gpa, .{
            .decl = decl_idx,
            .args = memo_args_range,
            .opened = opened,
        });
        // Only an opening made of structure alone may be shared with later
        // calls: a minted variable would carry one call's bindings into the
        // next.
        const persistable = opening.structure_only;
        try self.scratch.opened_nominal_persistable.append(self.scratch.gpa, persistable);

        return .{ .opened = opened };
    }

    /// Schedule the merge that follows a structural value unifying with a
    /// nominal's backing, for when the children scheduled after it have been
    /// related: the result merges to the nominal side, so the nominal "wins"
    /// over the anonymous record/tag it lifted from.
    fn scheduleMergeToNominal(self: *Self, vars: *const ResolvedVarDescs, direction: NominalDirection) std.mem.Allocator.Error!void {
        try self.scheduleStoredMerge(vars, switch (direction) {
            .a_is_nominal => .a,
            .b_is_nominal => .b,
        });
    }

    /// The anonymous side of a nominal-versus-structure relation.
    fn anonSide(vars: *const ResolvedVarDescs, direction: NominalDirection) ResolvedVarDesc {
        return switch (direction) {
            .a_is_nominal => vars.b,
            .b_is_nominal => vars.a,
        };
    }

    fn processSameAliasAfterArgs(self: *Self, post: SameAliasAfterArgs) Error!void {
        if (self.scratch.mismatch_flags.items()[post.did_arg_error_flag]) {
            return error.TypeMismatch;
        }

        try self.pushWorkFrame(.merge_stored, post.merge);
        try self.scheduleGuardedPair(post.a_backing_var, post.b_backing_var, .ignore);
    }

    const RowMergeTargets = struct {
        a: types_mod.DescStoreIdx,
        b: types_mod.DescStoreIdx,

        fn contains(self: @This(), desc: types_mod.DescStoreIdx) bool {
            return desc == self.a or desc == self.b;
        }
    };

    fn rowExtMergeTargets(self: *Self, pair: MergePair) RowMergeTargets {
        // Both equivalence classes acquire the merged content, regardless of
        // which descriptor slot survives the union.
        return .{
            .a = self.types_store.resolveDescIdx(pair.a),
            .b = self.types_store.resolveDescIdx(pair.b),
        };
    }

    fn rowExtReachesDesc(self: *Self, comptime kind: RowKind, ext: Var, targets: RowMergeTargets) bool {
        var ext_var = ext;
        var guard = types_mod.debug.IterationGuard.init("rowExtReachesDesc");

        while (true) {
            guard.tick();

            const resolved = self.types_store.resolveVar(ext_var);
            if (targets.contains(resolved.desc_idx)) return true;

            switch (resolved.desc.content) {
                .alias => |alias| {
                    ext_var = self.types_store.getAliasBackingVar(alias);
                },
                .structure => |flat_type| {
                    const ext_row = kind.rowOf(flat_type) orelse return false;
                    ext_var = ext_row.ext;
                },
                .flex, .rigid, .field_presence, .err => return false,
            }
        }
    }

    /// A record's extension holds only its other fields (design.md "Row Union
    /// Normalization"), so a variable ending a record row that names a field
    /// never stands for that record: `r = { items : a, ..r }` has no solution.
    /// A tag row with such a tail is the row of its own tags (`rowForMerge`).
    fn refuseRecordInOwnTail(self: *Self, vars: *const ResolvedVarDescs, flat_type: FlatType) error{TypeMismatch}!void {
        if (flat_type != .record) return;
        var row = flat_type.record;
        var names_field = false;
        var guard = types_mod.debug.IterationGuard.init("refuseRecordInOwnTail");
        while (true) {
            names_field = names_field or row.fields.len() != 0;
            var ext = self.types_store.resolveVar(row.ext);
            while (ext.desc.content == .alias) {
                guard.tick();
                ext = self.types_store.resolveVar(self.types_store.getAliasBackingVar(ext.desc.content.alias));
            }
            if (ext.sameClassAs(vars.a) or ext.sameClassAs(vars.b)) {
                return if (names_field) error.TypeMismatch else {};
            }
            if (ext.desc.content != .structure or ext.desc.content.structure != .record) return;
            guard.tick();
            row = ext.desc.content.structure.record;
        }
    }

    fn mergeRowEntriesIntoScratch(self: *Self, comptime kind: RowKind, range: *kind.Entry().SafeList.Range, entries: kind.Entry().SafeMultiList.Range) std.mem.Allocator.Error!void {
        try self.scratch.mergeSortedExtension(
            kind,
            range,
            kind.storeEntries(self.types_store).sliceRange(entries),
            self.ident_store,
        );
    }

    fn finishRowForMerge(self: *Self, comptime kind: RowKind, range: kind.Entry().SafeList.Range, ext: Var) std.mem.Allocator.Error!kind.Row() {
        const entries = try kind.appendToStore(self.types_store, self.scratch.rowList(kind, "gathered_").sliceRange(range));
        return kind.row(entries, ext);
    }

    fn rowForMerge(self: *Self, comptime kind: RowKind, pair: MergePair, start: kind.Row()) std.mem.Allocator.Error!kind.Row() {
        const targets = self.rowExtMergeTargets(pair);
        if (!self.rowExtReachesDesc(kind, start.ext, targets)) return start;

        var range = try self.scratch.copyGatherFromMultiList(
            kind,
            kind.storeEntries(self.types_store),
            kind.entriesOf(start),
        );
        var ext_var = start.ext;
        var spliced_a = false;
        var spliced_b = false;
        var guard = types_mod.debug.IterationGuard.init("rowForMerge");

        while (true) {
            guard.tick();

            const resolved = self.types_store.resolveVar(ext_var);
            if (targets.contains(resolved.desc_idx)) {
                const spliced = if (std.meta.eql(resolved.desc_idx, targets.a)) &spliced_a else &spliced_b;
                if (spliced.*) {
                    return try self.finishRowForMerge(kind, range, try self.freshParentAtRank(pair.rank, resolved.desc.content));
                }

                spliced.* = true;
                const target_row = switch (resolved.desc.content) {
                    .structure => |flat_type| kind.rowOf(flat_type),
                    .flex, .rigid, .alias, .field_presence, .err => null,
                } orelse return try self.finishRowForMerge(kind, range, try self.freshParentAtRank(pair.rank, resolved.desc.content));
                try self.mergeRowEntriesIntoScratch(kind, &range, kind.entriesOf(target_row));
                ext_var = target_row.ext;
                continue;
            }

            switch (resolved.desc.content) {
                .alias => |alias| {
                    ext_var = self.types_store.getAliasBackingVar(alias);
                },
                .structure => |flat_type| {
                    const ext_row = kind.rowOf(flat_type) orelse return try self.finishRowForMerge(kind, range, ext_var);
                    // This part keeps its entries, and the merged row is
                    // about to hold copies of them.
                    if (comptime kind == .tag_union) {
                        const tags = self.types_store.tags.sliceRange(ext_row.tags);
                        for (tags.items(.name), tags.items(.pattern_only)) |name, pattern_only| {
                            if (pattern_only) try self.types_store.pattern_only_tag_copies.append(self.types_store.gpa, .{ .part = resolved.var_, .root = pair.a, .name = name });
                        }
                    }
                    try self.mergeRowEntriesIntoScratch(kind, &range, kind.entriesOf(ext_row));
                    ext_var = ext_row.ext;
                },
                .flex, .rigid, .field_presence, .err => return try self.finishRowForMerge(kind, range, ext_var),
            }
        }
    }

    fn processSharedFieldsAfterChildren(self: *Self, post: SharedFieldsAfterChildren) Error!void {
        if (self.scratch.mismatch_flags.items()[post.did_field_error_flag]) {
            return error.TypeMismatch;
        }

        const merged = &self.scratch.merged_fields;
        merged.clearRetainingCapacity();
        for (self.scratch.in_both_fields.sliceRange(post.shared_fields_range)) |shared| {
            const next_presence = shared.next_presence orelse
                base.invariant("type unifier invariant violated: shared record field had no merged presence", .{});

            _ = try merged.append(self.scratch.gpa, .{
                .name = shared.b.name,
                .presence = next_presence,
            });
        }

        try self.mergeRow(.record, post.pair, post.mb_a_extended_fields, post.mb_b_extended_fields, post.ext);
    }

    /// Gather the merged row's tags in name order: the shared tags, and when
    /// both sides extend, each side's own tags merged among them. The
    /// partition left each of the three groups in name order.
    fn processSharedTagsAfterChildren(self: *Self, post: SharedTagsAfterChildren) Error!void {
        const merged = &self.scratch.merged_tags;
        merged.clearRetainingCapacity();
        const shared = self.scratch.in_both_tags.sliceRange(post.shared_tags_range);

        if (post.both_extended) |extended| {
            const only_in_a = self.scratch.only_in_a_tags.sliceRange(extended.only_in_a);
            const only_in_b = self.scratch.only_in_b_tags.sliceRange(extended.only_in_b);
            var shared_i: usize = 0;
            var a_i: usize = 0;
            var b_i: usize = 0;
            while (true) {
                // The least name still to write. A name both rows hold is
                // written before a repeat of it that only one side holds.
                var group: ?enum { in_both, only_in_a, only_in_b } = null;
                var least: Tag = undefined;
                if (shared_i < shared.len) {
                    group = .in_both;
                    least = shared[shared_i].b;
                }
                if (a_i < only_in_a.len and (group == null or Tag.orderByName(self.ident_store, only_in_a[a_i], least) == .lt)) {
                    group = .only_in_a;
                    least = only_in_a[a_i];
                }
                if (b_i < only_in_b.len and (group == null or Tag.orderByName(self.ident_store, only_in_b[b_i], least) == .lt)) {
                    group = .only_in_b;
                }
                switch (group orelse break) {
                    .in_both => {
                        _ = try merged.append(self.scratch.gpa, try self.sharedTag(shared[shared_i]));
                        shared_i += 1;
                    },
                    .only_in_a => {
                        _ = try merged.append(self.scratch.gpa, only_in_a[a_i]);
                        a_i += 1;
                    },
                    .only_in_b => {
                        _ = try merged.append(self.scratch.gpa, only_in_b[b_i]);
                        b_i += 1;
                    },
                }
            }
        } else {
            for (shared) |tags| _ = try merged.append(self.scratch.gpa, try self.sharedTag(tags));
        }

        try self.mergeRow(.tag_union, post.pair, null, null, post.ext);

        // The merged row now holds its own entry for each of these tags, and
        // the part that held it before keeps its own.
        const copies = self.scratch.marked_tag_copies.items[post.marked_copies_start..post.marked_copies_end];
        try self.types_store.pattern_only_tag_copies.ensureUnusedCapacity(self.types_store.gpa, copies.len);
        for (copies) |copy| {
            self.types_store.pattern_only_tag_copies.appendAssumeCapacity(.{ .part = copy.part, .root = post.pair.a, .name = copy.name });
        }
    }

    /// The merged tag for a tag both rows hold.
    fn sharedTag(self: *Self, tags: TwoTags) std.mem.Allocator.Error!Tag {
        // A tag both rows hold is pattern-only exactly when both rows hold it
        // only because match patterns asked for it (design.md "Pattern-Only
        // Tags").
        return .{
            .name = tags.b.name,
            .args = try self.keptParts(.b, tags.a.args, tags.b.args),
            .pattern_only = tags.a.pattern_only and tags.b.pattern_only,
        };
    }

    /// Note every pattern-only tag among `tags`, which `part` holds, as one
    /// the relation being set up copies into its merged row.
    fn noteMarkedTagCopies(self: *Self, part: Var, tags: Tag.SafeMultiList.Range) std.mem.Allocator.Error!void {
        const slice = self.types_store.tags.sliceRange(tags);
        for (slice.items(.name), slice.items(.pattern_only)) |name, pattern_only| {
            if (pattern_only) try self.scratch.marked_tag_copies.append(self.scratch.gpa, .{ .part = part, .name = name });
        }
    }

    /// Add each side's unshared entries after the merged entries gathered in
    /// the kind's `merged_` scratch list, then merge the pair into the row of
    /// all of them over `ext`.
    fn mergeRow(
        self: *Self,
        comptime kind: RowKind,
        pair: MergePair,
        mb_a_extended: ?kind.Entry().SafeList.Range,
        mb_b_extended: ?kind.Entry().SafeList.Range,
        ext: Var,
    ) std.mem.Allocator.Error!void {
        const merged = self.scratch.rowList(kind, "merged_");
        if (mb_a_extended) |extended| {
            _ = try merged.appendSlice(self.scratch.gpa, self.scratch.rowList(kind, "only_in_a_").sliceRange(extended));
        }
        if (mb_b_extended) |extended| {
            _ = try merged.appendSlice(self.scratch.gpa, self.scratch.rowList(kind, "only_in_b_").sliceRange(extended));
        }

        const row_ = kind.row(try self.storedRowEntries(kind, pair, merged.items()), ext);
        try self.unionInto(pair.a, pair.b, .{
            .content = kind.content(try self.rowForMerge(kind, pair, row_)),
            .rank = pair.rank,
        });
    }

    /// A range of the store's entries holding exactly `entries`, in order.
    /// When the own row of either side of `pair` holds them already, that is
    /// its range: the store never rewrites an entry it holds, so a range is
    /// interchangeable with any other holding the same entries, and the
    /// side's row stays readable through the merged class as well. Otherwise
    /// `entries` are appended.
    fn storedRowEntries(
        self: *Self,
        comptime kind: RowKind,
        pair: MergePair,
        entries: []const kind.Entry(),
    ) std.mem.Allocator.Error!kind.Entry().SafeMultiList.Range {
        for ([_]Var{ pair.b, pair.a }) |side| {
            const own = switch (self.types_store.resolveVar(side).desc.content) {
                .structure => |flat_type| kind.rowOf(flat_type) orelse continue,
                .flex, .rigid, .alias, .field_presence, .err => continue,
            };
            const own_entries = kind.entriesOf(own);
            if (self.storeEntriesEql(kind, own_entries, entries)) return own_entries;
        }
        return try kind.appendToStore(self.types_store, entries);
    }

    /// Whether the store's entries in `range` are `entries`, in order.
    fn storeEntriesEql(self: *Self, comptime kind: RowKind, range: kind.Entry().SafeMultiList.Range, entries: []const kind.Entry()) bool {
        if (range.len() != entries.len) return false;
        if (entries.len == 0) return true;
        const stored = kind.storeEntries(self.types_store);
        for (entries, 0..) |entry, offset| {
            const stored_entry = stored.get(@fromBackingInt(@backingInt(range.start) + @as(u32, @intCast(offset))));
            if (!std.meta.eql(stored_entry, entry)) return false;
        }
        return true;
    }

    /// A fresh row holding `entries` over `ext`.
    fn freshRow(self: *Self, comptime kind: RowKind, vars: *const ResolvedVarDescs, entries: []const kind.Entry(), ext: Var) std.mem.Allocator.Error!Var {
        if (kind == .tag_union) try self.types_store.unifierRequireTagRow(ext);
        const range = try kind.appendToStore(self.types_store, entries);
        return try self.freshParent(vars, kind.content(kind.row(range, ext)));
    }

    fn unifyTagUnionWithNominal(
        self: *Self,
        vars: *const ResolvedVarDescs,
        nominal_type: NominalType,
        anon_tag_union: TagUnion,
        direction: NominalDirection,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        const unlisted_decl = self.unlistedTagsDecl(nominal_type);
        switch (self.types_store.rowLift(anonSide(vars, direction))) {
            .declared_backing => return error.TypeMismatch,
            .variable, .uncommitted_tail, .backing_tail => {},
            // A row ending in a declaration's own unlisted-tags tail lifts
            // into that declaration.
            .unlisted_tags_tail => |tail| if (unlisted_decl == null or self.types_store.unlistedTagTailDecl(tail) != unlisted_decl) {
                return self.refuseCommittedRow(vars, nominal_type, anon_tag_union.ext, .tag_union, direction);
            },
            .committed => return self.refuseCommittedRow(vars, nominal_type, anon_tag_union.ext, .tag_union, direction),
        }

        // If this nominal is opaque and we're not in the origin module, error
        if (!nominal_type.canLiftInner(self.self_module_identity)) {
            return error.TypeMismatch;
        }

        // Open the declaration: instantiate its backing template with this
        // application's actual args.
        const nominal_backing_var = switch (try self.openNominalBacking(vars, nominal_type, direction)) {
            .opened => |v| v,
            .no_decl => return error.TypeMismatch,
        };
        const nominal_backing_resolved = self.types_store.resolveVar(nominal_backing_var);

        // Check if the nominal's backing type is a tag union (including empty)
        const nominal_backing_content = nominal_backing_resolved.desc.content;
        if (nominal_backing_content == .err) {
            try self.merge(vars, .err);
            return;
        }
        if (nominal_backing_content != .structure) {
            return error.TypeMismatch;
        }

        const nominal_backing_flat = nominal_backing_content.structure;

        if (unlisted_decl) |decl_idx| {
            return self.liftIntoNonExhaustive(vars, nominal_type, decl_idx, nominal_backing_var, anon_tag_union, direction);
        }

        // Handle empty tag union case
        if (nominal_backing_flat == .empty_tag_union) {
            // The nominal's backing is an empty tag union []
            // The anon_tag_union should also be empty for unification to succeed
            if (anon_tag_union.tags.len() == 0) {
                // Both are empty - unify the extension variables
                try self.scheduleMergeToNominal(vars, direction);
                switch (direction) {
                    .a_is_nominal => try self.unifyGuarded(nominal_backing_var, anon_tag_union.ext),
                    .b_is_nominal => try self.unifyGuarded(anon_tag_union.ext, nominal_backing_var),
                }
                return;
            } else {
                // Anon has tags but nominal is empty
                return error.TypeMismatch;
            }
        }

        if (nominal_backing_flat != .tag_union) {
            // Nominal's backing is not a tag union (could be record, tuple, etc.)
            // Cannot unify anonymous tag union with non-tag-union nominal
            return error.TypeMismatch;
        }

        const nominal_backing_tag_union = nominal_backing_flat.tag_union;

        // Check if all tags in the anon union exist in the nominal union BEFORE
        // doing any modifications. This prevents corrupting type information when
        // unification fails (which would cause bad error messages).
        // Check that nominal has an open extension or all anon tags are in nominal
        const nominal_ext_resolved = self.types_store.resolveVar(nominal_backing_tag_union.ext);
        const nominal_is_closed = nominal_ext_resolved.desc.content == .structure and
            nominal_ext_resolved.desc.content.structure == .empty_tag_union;

        if (nominal_is_closed) {
            // For closed nominals, every tag in anon must exist in nominal
            const anon_tag_slice = self.types_store.tags.sliceRange(anon_tag_union.tags);
            const nominal_tag_slice = self.types_store.tags.sliceRange(nominal_backing_tag_union.tags);
            const anon_names = anon_tag_slice.items(.name);
            const nominal_names = nominal_tag_slice.items(.name);

            for (anon_names) |anon_name| {
                var found = false;
                for (nominal_names) |nominal_name| {
                    if (anon_name.eql(nominal_name)) {
                        found = true;
                        break;
                    }
                }
                if (!found) {
                    return error.TypeMismatch;
                }
            }
        }

        // Unification succeeded—the nominal type wins.
        try self.scheduleMergeToNominal(vars, direction);

        // Now safe to proceed with full unification, each side keeping the
        // role it has in `vars`.
        switch (direction) {
            .a_is_nominal => try self.unifyTwoTagUnions(vars, nominal_backing_tag_union, anon_tag_union),
            .b_is_nominal => try self.unifyTwoTagUnions(vars, anon_tag_union, nominal_backing_tag_union),
        }
    }

    /// The declaration of `nominal_type` when it ends its tag list with `..`.
    fn unlistedTagsDecl(self: *Self, nominal_type: NominalType) ?types_mod.NominalDecl.Idx {
        const decl_idx = self.types_store.lookupNominalDecl(nominal_type) orelse return null;
        return if (self.types_store.getNominalDecl(decl_idx).flags.non_exhaustive) decl_idx else null;
    }

    /// Lift an anonymous tag union into a non-exhaustive nominal type
    /// (design.md "Non-Exhaustive Nominal Tag Unions"). The anonymous row
    /// must still be open, or end in the declaration's own unlisted-tags
    /// tail: a row a match or pattern closed has exactly the tags its
    /// branches handle, and the type may gain others. The row's tags must be
    /// listed ones, and its tail becomes the listed tags it lacks followed by
    /// the declaration's unlisted-tags tail, so whatever else shares that
    /// tail sees a row that may gain tags, never one whose tags are exactly
    /// the declaration's.
    fn liftIntoNonExhaustive(
        self: *Self,
        vars: *const ResolvedVarDescs,
        nominal_type: NominalType,
        decl_idx: types_mod.NominalDecl.Idx,
        backing_var: Var,
        anon_tag_union: TagUnion,
        direction: NominalDirection,
    ) Error!void {
        if (!self.tagRowEndsOpen(anon_tag_union.ext, decl_idx)) {
            self.refuseRecordTail(.{ .closed_tags_non_exhaustive = nominal_type.ident.ident_idx });
            return error.TypeMismatch;
        }
        const listed: Tag.SafeMultiList.Range = switch (self.types_store.resolveVar(backing_var).desc.content.structure) {
            .tag_union => |tag_union| blk: {
                std.debug.assert(self.types_store.resolveVar(tag_union.ext).desc.content == .structure and
                    self.types_store.resolveVar(tag_union.ext).desc.content.structure == .empty_tag_union);
                break :blk tag_union.tags;
            },
            .empty_tag_union => .empty(),
            .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record => unreachable, // canonicalization gives a non-exhaustive declaration the closed union of its listed tags as its backing
        };
        // Refuse a tag the declaration does not list before relating
        // anything, so a refused row keeps the tags it was written with.
        if (!self.tagsAllListed(anon_tag_union, listed)) return error.TypeMismatch;
        const open_backing: TagUnion = .{ .tags = listed, .ext = self.types_store.unlistedTagTail(decl_idx) };

        try self.scheduleMergeToNominal(vars, direction);
        switch (direction) {
            .a_is_nominal => try self.unifyTwoTagUnions(vars, open_backing, anon_tag_union),
            .b_is_nominal => try self.unifyTwoTagUnions(vars, anon_tag_union, open_backing),
        }
    }

    /// Whether every tag of `row`, through its segments and aliases, is
    /// among `listed`.
    fn tagsAllListed(self: *Self, row: TagUnion, listed: Tag.SafeMultiList.Range) bool {
        const listed_names = self.types_store.tags.sliceRange(listed).items(.name);
        var tags = row.tags;
        var current = row.ext;
        var remaining = self.types_store.len();
        while (remaining > 0) : (remaining -= 1) {
            for (self.types_store.tags.sliceRange(tags).items(.name)) |name| {
                for (listed_names) |listed_name| {
                    if (name.eql(listed_name)) break;
                } else return false;
            }
            while (remaining > 0) : (remaining -= 1) {
                const resolved = self.types_store.resolveVar(current);
                switch (resolved.desc.content) {
                    .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                    .structure => |flat_type| switch (flat_type) {
                        .tag_union => |tag_union| {
                            tags = tag_union.tags;
                            current = tag_union.ext;
                            break;
                        },
                        .empty_tag_union, .record, .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound => return true,
                    },
                    .flex, .rigid, .field_presence, .err => return true,
                }
            }
        }
        base.invariant("checker invariant violated: a tag row's extension chain is cyclic", .{});
    }

    /// Whether the tag row extension `ext` ends, through its segments and
    /// aliases, in a flex variable or in the unlisted-tags tail of
    /// `decl_idx`.
    fn tagRowEndsOpen(self: *Self, ext: Var, decl_idx: types_mod.NominalDecl.Idx) bool {
        var current = ext;
        var remaining = self.types_store.len();
        while (remaining > 0) : (remaining -= 1) {
            const resolved = self.types_store.resolveVar(current);
            switch (resolved.desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .tag_union => |tag_union| current = tag_union.ext,
                    .empty_tag_union => return self.types_store.isUnlistedTagsTail(resolved.var_) and self.types_store.unlistedTagTailDecl(resolved.var_) == decl_idx,
                    .record, .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound => return false,
                },
                .flex => return true,
                .rigid, .field_presence, .err => return false,
            }
        }
        base.invariant("checker invariant violated: a tag row's extension chain is cyclic", .{});
    }

    fn unifyRecordWithNominal(
        self: *Self,
        vars: *const ResolvedVarDescs,
        nominal_type: NominalType,
        anon_record_fields: RecordField.SafeMultiList.Range,
        anon_record_ext: Var,
        direction: NominalDirection,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        switch (self.types_store.rowLift(anonSide(vars, direction))) {
            .declared_backing => return error.TypeMismatch,
            .variable, .backing_tail => {},
            .committed => return self.refuseCommittedRow(vars, nominal_type, anon_record_ext, .record, direction),
            .uncommitted_tail, .unlisted_tags_tail => unreachable, // only a tag row ends in either
        }

        // If this nominal is opaque and we're not in the origin module, error
        if (!nominal_type.canLiftInner(self.self_module_identity)) {
            return error.TypeMismatch;
        }

        // A use's record becomes a nominal type only when the nominal stores
        // exactly its fields the way the record does (design.md "Uncommitted
        // Record Tails").
        if (self.rowCopyTail(anon_record_ext)) |copy_tail| {
            if (self.types_store.lookupNominalDecl(nominal_type)) |decl_idx| {
                const decl = self.types_store.getNominalDecl(decl_idx);
                if (decl.flags.padded) {
                    self.refuseRecordTail(.{ .padded_nominal = .{
                        .nominal = nominal_type.ident.ident_idx,
                        .taken_apart = copy_tail.flags.record_pattern_tail,
                        .omits_omittable_field = self.backingOmittableFieldMissingFrom(decl.backing, anon_record_fields, anon_record_ext),
                    } });
                    return error.TypeMismatch;
                }
            }
        }

        // Open the declaration: instantiate its backing template with this
        // application's actual args.
        const opened_backing = switch (try self.openNominalBacking(vars, nominal_type, direction)) {
            .opened => |v| v,
            .no_decl => return error.TypeMismatch,
        };
        const nominal_backing_resolved = self.types_store.resolveVar(opened_backing);

        // Check if the nominal's backing type is a record (including empty)
        const nominal_backing_content = nominal_backing_resolved.desc.content;
        if (nominal_backing_content == .err) {
            try self.merge(vars, .err);
            return;
        }
        if (nominal_backing_content != .structure) {
            return error.TypeMismatch;
        }

        const nominal_backing_flat = nominal_backing_content.structure;

        // Handle empty record case
        if (nominal_backing_flat == .empty_record) {
            // The nominal's backing is an empty record {}
            // The anon record should also be empty for unification to succeed
            if (anon_record_fields.len() == 0) {
                // Both are empty—merge to the NOMINAL type, and the anonymous
                // row's tail commits to the empty record.
                try self.scheduleMergeToNominal(vars, direction);
                const empty_var = try self.fresh(vars, .{ .structure = .empty_record });
                try self.unifyGuarded(anon_record_ext, empty_var);
                return;
            } else {
                // Anon has fields but nominal is empty
                try self.retainOuterRecordMismatch(vars, opened_backing, direction);
                return error.TypeMismatch;
            }
        }

        if (nominal_backing_flat != .record) {
            // Nominal's backing is not a record (could be tag union, tuple, etc.)
            // Cannot unify anonymous record with non-record nominal
            return error.TypeMismatch;
        }

        const nominal_backing_record = nominal_backing_flat.record;

        if (self.rowCopyTail(anon_record_ext)) |copy_tail| {
            if (self.omittableFieldMissingFrom(nominal_backing_record.fields, anon_record_fields, anon_record_ext)) |field_name| {
                self.refuseRecordTail(.{ .added_field = .{
                    .field = field_name,
                    .nominal = nominal_type.ident.ident_idx,
                    .taken_apart = copy_tail.flags.record_pattern_tail,
                } });
                return error.TypeMismatch;
            }
        }

        // Unification succeeded—the nominal type wins.
        try self.scheduleMergeToNominal(vars, direction);

        // Unify the record fields
        try self.retainOuterRecordMismatch(vars, opened_backing, direction);

        // Each side keeps the role it has in `vars`.
        switch (direction) {
            .a_is_nominal => try self.unifyTwoRecords(
                vars,
                nominal_backing_record.fields,
                nominal_backing_record.ext,
                anon_record_fields,
                anon_record_ext,
            ),
            .b_is_nominal => try self.unifyTwoRecords(
                vars,
                anon_record_fields,
                anon_record_ext,
                nominal_backing_record.fields,
                nominal_backing_record.ext,
            ),
        }
    }

    /// Retain only the outer record relation owned by the active diagnostic.
    /// Nested nominal payloads belong to fields inside that record and must
    /// not replace its structural evidence.
    fn retainOuterRecordMismatch(
        self: *Self,
        vars: *const ResolvedVarDescs,
        opened_backing: Var,
        direction: NominalDirection,
    ) std.mem.Allocator.Error!void {
        if (self.nominal_record_mismatch_role == .none or self.enclosing_records != null) return;

        const anonymous_var = switch (direction) {
            .a_is_nominal => vars.b.var_,
            .b_is_nominal => vars.a.var_,
        };
        const evidence: RawTypePair = switch (self.nominal_record_mismatch_role) {
            .none => unreachable, // the early return above handles .none
            .expected => .{ .expected = opened_backing, .actual = anonymous_var },
            .actual => .{ .expected = anonymous_var, .actual = opened_backing },
        };
        try self.pushWorkFrame(.mismatch_handler, .{ .record_then_propagate = evidence });
    }

    /// unify func
    ///
    /// this checks:
    /// * that the arg arities are the same
    /// * that parallel args unify
    /// * that ret unifies
    /// Relate two functions and merge them into `kept`'s, whose effect the
    /// caller chose.
    fn unifyFunc(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_func: Func,
        b_func: Func,
        kept: MergeSide,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (a_func.args.len() != b_func.args.len()) {
            return error.TypeMismatch;
        }

        var content = switch (kept) {
            .a => vars.a.desc.content,
            .b => vars.b.desc.content,
        };
        switch (content.structure) {
            .fn_pure, .fn_effectful, .fn_unbound => |*func| {
                func.args = try self.keptParts(kept, a_func.args, b_func.args);
                func.ret = self.keptPart(kept, a_func.ret, b_func.ret);
            },
            .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => unreachable, // both sides are functions
        }
        try self.scheduleMerge(vars.*, content);
        try self.scheduleGuardedPair(a_func.ret, b_func.ret, .propagate);
        var i: u32 = a_func.args.len();
        while (i > 0) {
            i -= 1;
            try self.scheduleGuardedPair(
                self.types_store.getVarAt(a_func.args, i),
                self.types_store.getVarAt(b_func.args, i),
                .propagate,
            );
        }
    }

    fn validateAbsorbableRecordFields(
        self: *Self,
        fields: RecordFieldSafeMultiList.Range,
        owner_exists: bool,
    ) Error!void {
        var iter = self.types_store.iterRecordFields(fields);
        while (iter.next()) |field| {
            switch (field.presence.decode()) {
                .required => return error.TypeMismatch,
                .unknown => |unknown| switch (self.types_store.resolveVar(unknown.presence).desc.content) {
                    .field_presence => |presence| switch (presence) {
                        .optional => {},
                        // An absent optional field needs nothing written, but a
                        // defaulted one has a value that has to land in some
                        // construction. With no construction to write it to, the
                        // narrower record simply is not the wider one.
                        .defaulted => if (!owner_exists) return error.TypeMismatch,
                        .required => return error.TypeMismatch,
                    },
                    .flex, .rigid, .alias, .structure, .err => return error.TypeMismatch,
                },
            }
        }
    }

    fn recordAbsorbedRecordFields(
        self: *Self,
        record_var: Var,
        fields: RecordFieldSafeMultiList.Range,
    ) std.mem.Allocator.Error!void {
        var iter = self.types_store.iterRecordFields(fields);
        while (iter.next()) |field| {
            const unknown = switch (field.presence.decode()) {
                .required => unreachable, // validateAbsorbableRecordRow rejects required fields before recording
                .unknown => |unknown| unknown,
            };
            const presence = switch (self.types_store.resolveVar(unknown.presence).desc.content) {
                .field_presence => |presence| presence,
                .flex, .rigid, .alias, .structure, .err => unreachable, // validateAbsorbableRecordRow rejects unresolved field presences before recording
            };
            switch (presence) {
                .optional => {},
                .defaulted => |default| {
                    _ = try self.scratch.absorbed_record_defaults.append(self.scratch.gpa, .{
                        .record_var = record_var,
                        .name = field.name,
                        .default = default,
                    });
                },
                .required => unreachable, // validateAbsorbableRecordRow rejects required presences before recording
            }
        }
    }

    fn recordAbsorbedRecordDefaults(
        self: *Self,
        record_var: Var,
        fields: RecordFieldSafeMultiList.Range,
        row_ext: Var,
    ) std.mem.Allocator.Error!void {
        try self.recordAbsorbedRecordFields(record_var, fields);
        var ext = row_ext;
        var guard = types_mod.debug.IterationGuard.init("recordAbsorbedRecordDefaults");

        while (true) {
            guard.tick();
            switch (self.types_store.resolveVar(ext).desc.content) {
                .flex => return,
                .alias => |alias| ext = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .record => |record| {
                        try self.recordAbsorbedRecordFields(record_var, record.fields);
                        ext = record.ext;
                    },
                    .empty_record => return,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .tag_union,
                    .empty_tag_union,
                    => unreachable, // validateAbsorbableRecordRow rejects non-record row extensions before recording
                },
                .rigid, .field_presence, .err => unreachable, // validateAbsorbableRecordRow rejects these row extensions before recording
            }
        }
    }

    /// Validate the complete extension chain before width absorption mutates
    /// either equivalence class. A later failure must not leak head fields into
    /// the closed tail used to render field-difference diagnostics.
    fn validateAbsorbableRecordRow(
        self: *Self,
        fields: RecordFieldSafeMultiList.Range,
        row_ext: Var,
        owner_exists: bool,
    ) Error!void {
        try self.validateAbsorbableRecordFields(fields, owner_exists);
        var ext = row_ext;
        var guard = types_mod.debug.IterationGuard.init("validateAbsorbableRecordRow");

        while (true) {
            guard.tick();
            switch (self.types_store.resolveVar(ext).desc.content) {
                .flex => return,
                .rigid, .field_presence => return error.TypeMismatch,
                .err => return error.ErroneousType,
                .alias => |alias| ext = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .record => |record| {
                        try self.validateAbsorbableRecordFields(record.fields, owner_exists);
                        ext = record.ext;
                    },
                    .empty_record => return,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .tag_union,
                    .empty_tag_union,
                    => return error.TypeMismatch,
                },
            }
        }
    }

    /// A committed empty record meeting a record row: it relates only to a
    /// row that holds no field, whose tail then commits too. A closed record
    /// never absorbs a field (design.md "Uncommitted Record Tails").
    fn unifyRowWithEmptyRecord(
        self: *Self,
        record_var: Var,
        fields: RecordFieldSafeMultiList.Range,
        ext: Var,
    ) Error!void {
        if (fields.len() != 0) return error.TypeMismatch;
        try self.unifyGuarded(ext, record_var);
    }

    /// Which operand of a pair is the uncommitted record tail.
    const UncommittedSide = enum { a, b };

    /// An uncommitted record tail meeting structure (design.md "Uncommitted
    /// Record Tails"): it commits to the empty record, or, in a construction
    /// relation, absorbs a row of optional or defaulted fields and keeps an
    /// uncommitted tail of its own, unless it is lift-only. Anything else is
    /// a mismatch.
    fn unifyUncommittedWithStructure(
        self: *Self,
        vars: *const ResolvedVarDescs,
        side: UncommittedSide,
        flat: FlatType,
    ) Error!void {
        const tail = switch (side) {
            .a => vars.a,
            .b => vars.b,
        };
        const tail_var = switch (side) {
            .a => self.unresolved_a orelse vars.a.var_,
            .b => self.unresolved_b orelse vars.b.var_,
        };
        const constraints = tail.desc.content.flex.constraints;
        switch (flat) {
            .empty_record => {
                try self.recordDeferredConstraintOn(tail_var, constraints);
                try self.merge(vars, .{ .structure = .empty_record });
            },
            .record => |record| {
                try self.refuseRecordInOwnTail(vars, flat);
                if (record.fields.len() != 0) {
                    // A use's record is the one its binding built or took
                    // apart, and gains no field.
                    if (tail.desc.flags.uncommitted_copy) {
                        var iter = self.types_store.iterRecordFields(record.fields);
                        while (iter.next()) |field| {
                            if (!self.fieldIsOmittable(field)) continue;
                            self.refuseRecordTail(.{ .added_field = .{
                                .field = field.name,
                                .nominal = null,
                                .taken_apart = tail.desc.flags.record_pattern_tail,
                            } });
                            break;
                        }
                        return error.TypeMismatch;
                    }
                    if (self.row_width_relation == .exact) return error.TypeMismatch;
                    // Only a construction (not a pattern or generalized copy) can
                    // provide a default. The row relation names its whole record;
                    // the extension's variable does not identify a literal.
                    const owner: ?Var = if (self.enclosing_records) |pair|
                        if (tail.desc.flags.record_pattern_tail) null else pair[@intFromBool(side == .b)]
                    else
                        null;
                    try self.validateAbsorbableRecordRow(record.fields, record.ext, owner != null);
                    if (owner) |whole| try self.recordAbsorbedRecordDefaults(whole, record.fields, record.ext);
                }
                try self.recordDeferredConstraintOn(tail_var, constraints);
                const rank = Rank.min(vars.a.desc.rank, vars.b.desc.rank);
                const rest = try self.types_store.register(.{
                    .content = .{ .flex = Flex.init() },
                    .rank = rank,
                    .flags = .{
                        .uncommitted_record_tail = true,
                        .uncommitted_copy = tail.desc.flags.uncommitted_copy,
                        .record_pattern_tail = tail.desc.flags.record_pattern_tail,
                    },
                });
                try self.noteFresh(rest, rank);
                try self.merge(vars, .{ .structure = .{ .record = record } });
                try self.unifyGuarded(record.ext, rest);
            },
            .tuple,
            .nominal_type,
            .fn_pure,
            .fn_effectful,
            .fn_unbound,
            .tag_union,
            .empty_tag_union,
            => return error.TypeMismatch,
        }
    }

    /// The quantified-tail copy a record row ends in, followed through record
    /// segments and aliases: the row is the record of a use of a binding
    /// that quantified its tail (design.md "Uncommitted Record Tails").
    fn rowCopyTail(self: *Self, ext: Var) ?types_mod.Descriptor {
        var current = ext;
        var guard = types_mod.debug.IterationGuard.init("rowCopyTail");
        while (true) {
            guard.tick();
            const resolved = self.types_store.resolveVar(current);
            switch (resolved.desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .record => |record| current = record.ext,
                    .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union, .empty_tag_union => return null,
                },
                .flex => return if (resolved.desc.flags.uncommitted_copy) resolved.desc else null,
                .rigid, .field_presence, .err => return null,
            }
        }
    }

    /// Whether a field is optional or defaulted: one a construction may omit.
    fn fieldIsOmittable(self: *Self, field: RecordField) bool {
        return switch (field.presence.decode()) {
            .required => false,
            .unknown => |unknown| switch (self.types_store.resolveVar(unknown.presence).desc.content) {
                .field_presence => |presence| switch (presence) {
                    .optional, .defaulted => true,
                    .required => false,
                },
                .flex, .rigid, .alias, .structure, .err => false,
            },
        };
    }

    /// The name of the first optional or defaulted field of `fields` that
    /// the record row `row_fields` over `row_ext` lacks, if a required field
    /// of `fields` is not also missing (that mismatch is reported as such).
    fn omittableFieldMissingFrom(
        self: *Self,
        fields: RecordFieldSafeMultiList.Range,
        row_fields: RecordFieldSafeMultiList.Range,
        row_ext: Var,
    ) ?Ident.Idx {
        var found: ?Ident.Idx = null;
        var iter = self.types_store.iterRecordFields(fields);
        while (iter.next()) |field| {
            if (self.rowHasField(row_fields, row_ext, field.name)) continue;
            if (!self.fieldIsOmittable(field)) return null;
            if (found == null) found = field.name;
        }
        return found;
    }

    /// Whether the record backing of a nominal declaration, `backing`, has an
    /// optional or defaulted field that the record row `row_fields` over
    /// `row_ext` lacks.
    fn backingOmittableFieldMissingFrom(
        self: *Self,
        backing: Var,
        row_fields: RecordFieldSafeMultiList.Range,
        row_ext: Var,
    ) bool {
        var current = backing;
        var guard = types_mod.debug.IterationGuard.init("backingOmittableFieldMissingFrom");
        while (true) {
            guard.tick();
            switch (self.types_store.resolveVar(current).desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .record => |record| {
                        var iter = self.types_store.iterRecordFields(record.fields);
                        while (iter.next()) |field| {
                            if (self.fieldIsOmittable(field) and !self.rowHasField(row_fields, row_ext, field.name)) return true;
                        }
                        current = record.ext;
                    },
                    .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union, .empty_tag_union => return false,
                },
                .flex, .rigid, .field_presence, .err => return false,
            }
        }
    }

    /// Whether the record row `fields` over `ext` holds a field named `name`.
    fn rowHasField(self: *Self, fields: RecordFieldSafeMultiList.Range, ext: Var, name: Ident.Idx) bool {
        var segment = fields;
        var current = ext;
        var guard = types_mod.debug.IterationGuard.init("rowHasField");
        while (true) {
            guard.tick();
            var iter = self.types_store.iterRecordFields(segment);
            while (iter.next()) |field| {
                if (field.name.eql(name)) return true;
            }
            while (true) {
                const resolved = self.types_store.resolveVar(current);
                switch (resolved.desc.content) {
                    .alias => |alias| {
                        current = self.types_store.getAliasBackingVar(alias);
                        continue;
                    },
                    .structure => |flat_type| switch (flat_type) {
                        .record => |record| {
                            segment = record.fields;
                            current = record.ext;
                            break;
                        },
                        .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union, .empty_tag_union => return false,
                    },
                    .flex, .rigid, .field_presence, .err => return false,
                }
            }
        }
    }

    /// Whether a row ends, through record or tag segments and aliases, in the
    /// empty row an uncommitted tail committed to because its binding compared
    /// or hashed the value as a plain one (design.md "Methods On Open Rows").
    fn rowEndsComparedPlain(self: *Self, ext: Var) bool {
        var current = ext;
        var guard = types_mod.debug.IterationGuard.init("rowEndsComparedPlain");
        while (true) {
            guard.tick();
            const resolved = self.types_store.resolveVar(current);
            switch (resolved.desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .record => |record| current = record.ext,
                    .tag_union => |tag_union| current = tag_union.ext,
                    .empty_record, .empty_tag_union => return resolved.desc.flags.compared_plain,
                    .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound => return false,
                },
                .flex, .rigid, .field_presence, .err => return false,
            }
        }
    }

    /// Keep the first refusal of a use's record this relation meets.
    /// Keep the first row variable whose kind refused the type it was related
    /// to (design.md "Record Row Variables"), so the report can say what it
    /// stands for.
    fn refuseRowKind(self: *Self, err: Error, variable: Var, kind: problem_mod.RowKind) Error {
        switch (err) {
            error.TypeMismatch => if (self.scratch.row_kind_refusal == null) {
                self.scratch.row_kind_refusal = .{ .variable = variable, .kind = kind };
            },
            error.OutOfMemory, error.ErroneousType => {},
        }
        return err;
    }

    fn refuseRecordTail(self: *Self, refusal: problem_mod.RecordTailRefusal) void {
        if (self.scratch.record_tail_refusal == null) self.scratch.record_tail_refusal = refusal;
    }

    /// Fail a relation between `nominal_type` and an anonymous row, ending in
    /// `ext`, that may no longer lift into it, recording why.
    fn refuseCommittedRow(
        self: *Self,
        vars: *const ResolvedVarDescs,
        nominal_type: NominalType,
        ext: Var,
        comptime row: enum { record, tag_union },
        direction: NominalDirection,
    ) Error {
        if (self.rowEndsComparedPlain(ext)) {
            self.refuseRecordTail(switch (row) {
                .record => .{ .compared_plain = nominal_type.ident.ident_idx },
                .tag_union => .{ .compared_plain_tags = nominal_type.ident.ident_idx },
            });
        } else self.refusePlainRow(nominal_type, switch (row) {
            .record => .record,
            .tag_union => .tag_union,
        }, anonSide(vars, direction).var_, direction);
        return error.TypeMismatch;
    }

    /// Record why a nominal type over a record or tag union failed to relate
    /// to a committed plain one of the same kind: a plain record or tag union
    /// never becomes a nominal type, and a nominal type is never a plain one
    /// (design.md "Uncommitted Record Tails"). A nominal of another kind
    /// (`U64` against a record) is an ordinary mismatch.
    fn refusePlainRow(self: *Self, nominal_type: NominalType, comptime row: enum { record, tag_union }, plain: Var, direction: NominalDirection) void {
        const decl_idx = self.types_store.lookupNominalDecl(nominal_type) orelse return;
        const decl = self.types_store.getNominalDecl(decl_idx);
        const backing = self.types_store.resolveThroughAliases(decl.backing).desc.content;
        const same_kind = switch (backing) {
            .structure => |flat_type| switch (row) {
                .record => flat_type == .record or flat_type == .empty_record,
                .tag_union => flat_type == .tag_union or flat_type == .empty_tag_union,
            },
            .flex, .rigid, .alias, .field_presence, .err => false,
        };
        if (!same_kind) return;
        // The report says the two have the same fields or tags, and that
        // writing the nominal in the plain side's annotation fixes it, so
        // the refusal is recorded only when the plain row's labels fit the
        // nominal's: every field of each is the other's, except fields the
        // nominal may omit; and every tag of a plain value is one of the
        // nominal's, while a plain expected union has exactly its tags.
        const fits = switch (row) {
            .record => self.rowFieldsFitBacking(plain, decl.backing),
            .tag_union => self.rowTagsWithin(plain, decl.backing) and
                (direction == .a_is_nominal or self.rowTagsWithin(decl.backing, plain)),
        };
        if (!fits) return;
        const plain_row: problem_mod.RecordTailRefusal.PlainRow = .{
            .nominal = nominal_type.ident.ident_idx,
            // The relation's `a` side is the expected type.
            .plain_side = switch (direction) {
                .a_is_nominal => .actual,
                .b_is_nominal => .expected,
            },
            .nominal_padded = decl.flags.padded,
            .nominal_opaque = !nominal_type.canLiftInner(self.self_module_identity),
        };
        self.refuseRecordTail(switch (row) {
            .record => .{ .plain_record = plain_row },
            .tag_union => .{ .plain_tag_union = plain_row },
        });
    }

    /// The fields of the record row `row`, segment by segment, through
    /// aliases; the empty record has none.
    const RowFieldIterator = struct {
        unifier: *Self,
        segment: ?RecordField.SafeMultiList.Iterator,
        next_ext: ?Var,

        fn init(unifier: *Self, row: Var) RowFieldIterator {
            return .{ .unifier = unifier, .segment = null, .next_ext = row };
        }

        fn next(self: *RowFieldIterator) ?RecordField {
            while (true) {
                if (self.segment) |*segment| {
                    if (segment.next()) |field| return field;
                    self.segment = null;
                }
                const current = self.next_ext orelse return null;
                const resolved = self.unifier.types_store.resolveVar(current);
                switch (resolved.desc.content) {
                    .alias => |alias| self.next_ext = self.unifier.types_store.getAliasBackingVar(alias),
                    .structure => |flat_type| switch (flat_type) {
                        .record => |record| {
                            self.segment = self.unifier.types_store.iterRecordFields(record.fields);
                            self.next_ext = record.ext;
                        },
                        .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union, .empty_tag_union => self.next_ext = null,
                    },
                    .flex, .rigid, .field_presence, .err => self.next_ext = null,
                }
            }
        }
    };

    fn rowHasFieldNamed(self: *Self, row: Var, name: Ident.Idx) bool {
        var fields = RowFieldIterator.init(self, row);
        while (fields.next()) |field| {
            if (field.name.eql(name)) return true;
        }
        return false;
    }

    /// Whether the plain record row `plain` and the nominal backing `backing`
    /// name the same fields, apart from fields the backing may omit.
    fn rowFieldsFitBacking(self: *Self, plain: Var, backing: Var) bool {
        var plain_fields = RowFieldIterator.init(self, plain);
        while (plain_fields.next()) |field| {
            if (!self.rowHasFieldNamed(backing, field.name)) return false;
        }
        var backing_fields = RowFieldIterator.init(self, backing);
        while (backing_fields.next()) |field| {
            if (!self.fieldIsOmittable(field) and !self.rowHasFieldNamed(plain, field.name)) return false;
        }
        return true;
    }

    fn rowHasTagNamed(self: *Self, row: Var, name: Ident.Idx) bool {
        var current = row;
        var guard = types_mod.debug.IterationGuard.init("rowHasTagNamed");
        while (true) {
            guard.tick();
            const resolved = self.types_store.resolveVar(current);
            switch (resolved.desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .tag_union => |tag_union| {
                        for (self.types_store.tags.sliceRange(tag_union.tags).items(.name)) |tag_name| {
                            if (tag_name.eql(name)) return true;
                        }
                        current = tag_union.ext;
                    },
                    .empty_tag_union, .record, .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound => return false,
                },
                .flex, .rigid, .field_presence, .err => return false,
            }
        }
    }

    /// Whether every tag of the tag row `inner` is a tag of the row `outer`.
    fn rowTagsWithin(self: *Self, inner: Var, outer: Var) bool {
        var current = inner;
        var guard = types_mod.debug.IterationGuard.init("rowTagsWithin");
        while (true) {
            guard.tick();
            const resolved = self.types_store.resolveVar(current);
            switch (resolved.desc.content) {
                .alias => |alias| current = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| switch (flat_type) {
                    .tag_union => |tag_union| {
                        for (self.types_store.tags.sliceRange(tag_union.tags).items(.name)) |tag_name| {
                            if (!self.rowHasTagNamed(outer, tag_name)) return false;
                        }
                        current = tag_union.ext;
                    },
                    .empty_tag_union, .record, .empty_record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound => return true,
                },
                .flex, .rigid, .field_presence, .err => return true,
            }
        }
    }

    /// Retain the checked representatives of a record relation while its
    /// children run. A polymorphic call's raw operand may name a formal slot,
    /// whereas its checked representative still names the record construction.
    fn enterRecordRelation(self: *Self, vars: *const ResolvedVarDescs) std.mem.Allocator.Error!void {
        // Pushed before any child work so it pops once that work has drained;
        // a plain `defer` would restore while the children are still queued.
        try self.pushWorkFrame(.restore_enclosing_records, self.enclosing_records);
        self.enclosing_records = .{ vars.a.var_, vars.b.var_ };
    }

    /// Unify two extensible records.
    ///
    /// This function implements Elm-style record unification.
    ///
    /// Each record consists of:
    /// - a fixed set of known fields (`fields`)
    /// - an extensible tail variable (`ext`) that may point to additional unknown fields
    ///
    /// Given two records `a` and `b`, we:
    ///   1. Collect all known fields by unwrapping their `ext` chains.
    ///   2. Partition the field sets into:
    ///      - `in_both`: shared fields present in both `a` and `b`
    ///      - `only_in_a`: fields only present in `a`
    ///      - `only_in_b`: fields only present in `b`
    ///   3. Determine the relationship between the two records based on these partitions.
    ///
    /// Four cases follow:
    ///
    /// ---
    ///
    /// **Case 1: Exactly the Same Fields**
    ///
    /// a = { x, y, ..others_a }
    /// b = { x, y, ..others_b }
    ///
    /// - All fields are shared
    /// - We unify `others_a ~ others_b`
    /// - Then unify each shared field pair
    ///
    /// ---
    ///
    /// **Case 2: `a` Extends `b`**
    ///
    /// a = { x, y, z, ..others_a }
    /// b = { x, y, ..others_b }
    ///
    /// - `a` has additional fields not in `b`
    /// - We generate a new var `only_in_a_var = { z, ..others_a }`
    /// - Unify `only_in_a_var ~ others_b`
    /// - Then unify shared fields
    ///
    /// ---
    ///
    /// **Case 3: `b` Extends `a`**
    ///
    /// a = { x, y, ..others_a }
    /// b = { x, y, z, ..others_b }
    ///
    /// - Same as Case 2, but reversed
    /// - `b` has additional fields not in `a`
    /// - We generate a new var `only_in_b_var = { z, ..others_b }`
    /// - Unify `others_a ~ only_in_b_var`
    /// - Then unify shared fields
    ///
    /// ---
    ///
    /// **Case 4: Both Extend Each Other**
    ///
    /// a = { x, y, z, ..others_a }
    /// b = { x, y, w, ..others_b }
    ///
    /// - Each has unique fields the other lacks
    /// - Generate:
    ///     - shared_others = fresh flex_var
    ///     - only_in_a_var = { z, ..shared_others }
    ///     - only_in_b_var = { w, ..shared_others }
    /// - Unify:
    ///     - `others_a ~ only_in_b_var`
    ///     - `only_in_a_var ~ others_b`
    /// - Then unify shared fields into `{ x, y, ..shared_others }`
    ///
    /// ---
    ///
    /// All field unification is done using `unifySharedFields`, and new variables are created using `fresh`.
    ///
    /// This function does not attempt to deduplicate fields or reorder them—callers are responsible
    /// for providing consistent field names.
    fn unifyTwoRecords(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_fields: RecordField.SafeMultiList.Range,
        a_ext: Var,
        b_fields: RecordField.SafeMultiList.Range,
        b_ext: Var,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        try self.enterRecordRelation(vars);

        if (self.member_tail != null) {
            const a: types_mod.Record = .{ .fields = a_fields, .ext = a_ext };
            const b: types_mod.Record = .{ .fields = b_fields, .ext = b_ext };
            if (try self.relateMember(.record, vars, a, b)) return;
            if (try self.growMemberRow(.record, vars, a, b)) return;
        }

        // Every relation drains its chain duplicates before returning, so the
        // ones gathered here split exactly into `a`'s and then `b`'s.
        std.debug.assert(self.scratch.chain_duplicate_fields.items.len == 0);
        // First, unwrap all fields for record, erroring if we encounter an
        // invalid record ext var
        const a_gathered_fields = try self.gatherRow(.record, .{ .fields = a_fields, .ext = a_ext });
        const a_duplicates_end = self.scratch.chain_duplicate_fields.items.len;
        const b_gathered_fields = try self.gatherRow(.record, .{ .fields = b_fields, .ext = b_ext });
        try self.rejectChainDuplicateFields(vars, a_duplicates_end);

        // Then partition the fields
        const partitioned = try self.partitionRow(
            .record,
            self.scratch,
            a_gathered_fields.range,
            b_gathered_fields.range,
        );

        // Determine how the fields of a & b extend
        const a_has_uniq_fields = partitioned.only_in_a.len() > 0;
        const b_has_uniq_fields = partitioned.only_in_b.len() > 0;

        var fields_ext: RowExtension = .exactly_the_same;
        if (a_has_uniq_fields and b_has_uniq_fields) {
            fields_ext = .both_extend;
        } else if (a_has_uniq_fields) {
            fields_ext = .a_extends_b;
        } else if (b_has_uniq_fields) {
            fields_ext = .b_extends_a;
        }

        const a_gathered_ext = a_gathered_fields.ext;
        const b_gathered_ext = b_gathered_fields.ext;

        // Unify fields
        switch (fields_ext) {
            .exactly_the_same => {
                // Unify shared fields
                // This copies fields from scratch into type_store
                try self.unifySharedFields(
                    vars,
                    partitioned.in_both,
                    null,
                    null,
                    a_gathered_ext,
                );

                // Unify exts
                try self.unifyGuarded(a_gathered_ext, b_gathered_ext);
            },
            .a_extends_b => {
                // Create a new variable of a record with only a's uniq fields
                // This copies fields from scratch into type_store
                const only_in_a_var = try self.freshRow(.record, vars, self.scratch.only_in_a_fields.sliceRange(partitioned.only_in_a), a_gathered_ext);

                // Unify shared fields
                // This copies fields from scratch into type_store
                try self.unifySharedFields(
                    vars,
                    partitioned.in_both,
                    null,
                    null,
                    only_in_a_var,
                );

                // Unify the sub record with b's ext
                try self.unifyGuarded(only_in_a_var, b_gathered_ext);
            },
            .b_extends_a => {
                // Create a new variable of a record with only b's uniq fields
                // This copies fields from scratch into type_store
                const only_in_b_var = try self.freshRow(.record, vars, self.scratch.only_in_b_fields.sliceRange(partitioned.only_in_b), b_gathered_ext);

                // Unify shared fields
                // This copies fields from scratch into type_store
                try self.unifySharedFields(
                    vars,
                    partitioned.in_both,
                    null,
                    null,
                    only_in_b_var,
                );

                // Unify the sub record with a's ext
                try self.unifyGuarded(a_gathered_ext, only_in_b_var);
            },
            .both_extend => {
                // One tail would have to hold the fields of both rows, and so
                // repeat a field each of them names.
                const a_tail = self.types_store.resolveVar(a_gathered_ext);
                if (a_tail.desc.content == .flex and a_tail.sameClassAs(self.types_store.resolveVar(b_gathered_ext))) {
                    return error.TypeMismatch;
                }

                // Create a new ext var
                const new_ext_var = try self.fresh(vars, .{ .flex = Flex.init() });

                // Create a new variable of a record with only a's uniq fields
                // This copies fields from scratch into type_store
                const only_in_a_var = try self.freshRow(.record, vars, self.scratch.only_in_a_fields.sliceRange(partitioned.only_in_a), new_ext_var);

                // Create a new variable of a record with only b's uniq fields
                // This copies fields from scratch into type_store
                const only_in_b_var = try self.freshRow(.record, vars, self.scratch.only_in_b_fields.sliceRange(partitioned.only_in_b), new_ext_var);

                // Unify shared fields
                // This copies fields from scratch into type_store
                try self.unifySharedFields(
                    vars,
                    partitioned.in_both,
                    partitioned.only_in_a,
                    partitioned.only_in_b,
                    new_ext_var,
                );

                // Unify the sub records with exts
                // The order we unify is important! If these are flipped, then
                // you can get into weird partial-merge states
                try self.unifyGuarded(a_gathered_ext, only_in_b_var);
                try self.unifyGuarded(only_in_a_var, b_gathered_ext);
            },
        }
    }

    const RowExtension = enum { exactly_the_same, a_extends_b, b_extends_a, both_extend };

    /// A member demand's tail is existential. When the member already exists
    /// in a single row part, relate its payload and keep the receiver's row;
    /// no use names the remainder of that row.
    fn relateMember(self: *Self, comptime kind: RowKind, vars: *const ResolvedVarDescs, a: kind.Row(), b: kind.Row()) Error!bool {
        const private = self.member_tail orelse return false;
        const demand_a = a.ext == private;
        if (!demand_a and b.ext != private) return false;
        const demand = if (demand_a) a else b;
        const receiver = if (demand_a) b else a;
        if (receiver.ext == private or kind.entriesOf(demand).count != 1) return false;
        const store = self.types_store;
        if (store.resolveVarWord(private).word.kind != .flex) return false;
        // Chained parts need duplicate normalization. A nominal opening is
        // not the receiver itself and requires the ordinary nominal merge.
        const tail = store.resolveVarWord(receiver.ext).word.kind;
        if (tail != .flex and tail != .rigid and !(if (kind == .record) tail == .empty_record else tail == .empty_tag_union)) return false;
        const receiver_var = if (demand_a) vars.b else vars.a;
        if (receiver_var.desc.content != .structure or kind.rowOf(receiver_var.desc.content.structure) == null) return false;
        // Moving a younger row under an older parent must lower the other
        // entries too (`freshParent`); that relation is not just a lookup.
        if (Rank.min(vars.a.desc.rank, vars.b.desc.rank) != receiver_var.desc.rank) return false;

        const entries = kind.storeEntries(store);
        const wanted = entries.sliceRange(kind.entriesOf(demand)).get(0);
        const range = kind.entriesOf(receiver);
        // Equal singleton rows also relate their tails to one another.
        if (range.count <= 1) return false;
        const run = entries.sliceRange(range);
        const index = if (kind == .tag_union)
            Tag.findName(self.ident_store, run.items(.name), wanted.name)
        else
            try self.scratch.recordMemberIndex(store, range, wanted.name);
        if (!try self.bindMember(kind, vars, demand_a, wanted, run.get(index orelse return false))) return false;
        if (kind == .tag_union) try store.unifierRequireTagRow(receiver.ext);
        return true;
    }

    /// Relate a demanded member to the receiver's entry of the same name and
    /// keep the receiver's row, when relating them only binds the payload.
    fn bindMember(self: *Self, comptime kind: RowKind, vars: *const ResolvedVarDescs, demand_a: bool, wanted: kind.Entry(), found: kind.Entry()) Error!bool {
        const store = self.types_store;
        if (kind == .record) {
            if (wanted.presence.decode() != .required or found.presence.decode() != .required) return false;
            if (!self.memberBinding(wanted.presence.typeVar(), found.presence.typeVar())) return false;
        } else {
            if (!wanted.pattern_only and found.pattern_only) return false;
            if (wanted.args.count != found.args.count) return false;
            for (store.sliceVars(wanted.args), store.sliceVars(found.args)) |binder, payload| {
                if (!self.memberBinding(binder, payload)) return false;
            }
        }
        self.member_tail = null;
        try self.scheduleStoredMerge(vars, if (demand_a) .b else .a);
        if (kind == .record) {
            const av = if (demand_a) wanted.presence.typeVar() else found.presence.typeVar();
            const bv = if (demand_a) found.presence.typeVar() else wanted.presence.typeVar();
            try self.scheduleGuardedPair(av, bv, .propagate);
        } else {
            const ax = if (demand_a) wanted.args else found.args;
            const bx = if (demand_a) found.args else wanted.args;
            var i = ax.count;
            while (i != 0) {
                i -= 1;
                try self.scheduleGuardedPair(store.getVarAt(ax, i), store.getVarAt(bx, i), .propagate);
            }
        }
        return true;
    }

    // Only skip the residual when the payload relation keeps one shared
    // class. Two aliases, for example, can relate through their backings
    // without themselves merging. Keep the ordinary mismatch evidence and
    // operand selection for such relations.
    fn memberBinding(self: *Self, binder: Var, payload: Var) bool {
        const a = self.types_store.resolveVarWord(binder);
        const b = self.types_store.resolveVarWord(payload);
        return a.sameClassAs(b) or (self.isPlainFlex(a) and !a.word.requiresRowKind() and
            self.storedContentMerge(a, b) != null);
    }

    fn GatheredRow(comptime kind: RowKind) type {
        return struct { ext: Var, range: kind.Entry().SafeList.Range };
    }

    /// Relate a member demand to an inferred row that grows by one member
    /// per demand. A member the row lacks is added at every older reference
    /// to its open tail; coalescing equal-sized disjoint runs gives
    /// logarithmic chain depth without copying the whole row on each
    /// demand. A member one of the runs holds binds to that entry.
    fn growMemberRow(self: *Self, comptime kind: RowKind, vars: *const ResolvedVarDescs, a: kind.Row(), b: kind.Row()) Error!bool {
        const private = self.member_tail orelse return false;
        const demand_a = a.ext == private;
        if (!demand_a and b.ext != private) return false;
        const demand = if (demand_a) a else b;
        const owner = if (demand_a) vars.b else vars.a;
        const rank = owner.desc.rank;
        const store = self.types_store;
        if (store.probeOpen() or kind.entriesOf(demand).count != 1 or vars.a.desc.rank != vars.b.desc.rank or
            rowOfContent(kind, owner.desc.content) == null or vars.a.desc.flags.frozen or vars.b.desc.flags.frozen) return false;
        const wanted = kind.storeEntries(store).sliceRange(kind.entriesOf(demand)).get(0);
        const tail_word = store.resolveVarWord(private);
        if (!self.isPlainFlex(tail_word) or tail_word.word.rank != rank or tail_word.word.flags().frozen) return false;

        // Only the ranges, not roots or descriptors, certify disjointness.
        // Ranges are immutable. A changed chain needs general normalization.
        var part = owner;
        var row = if (demand_a) b else a;
        const first = kind.entriesOf(row);
        const starting = store.resolveVarWord(row.ext).word.kind == .flex;
        const growing = self.scratch.rowList(kind, "growing_");
        const only_first = [1]kind.Entry().SafeMultiList.Range{first};
        const runs: []const kind.Entry().SafeMultiList.Range = if (starting) &only_first else if (growing.getPtr(first)) |known| known.items else return false;
        const path = self.scratch.rowList(kind, "growth_path_");
        path.clearRetainingCapacity();
        var found: ?kind.Entry() = null;
        while (true) {
            const depth = path.items.len;
            const range = kind.entriesOf(row);
            if (depth >= runs.len or !std.meta.eql(range, runs[depth])) return false;
            if (part.desc.rank != rank or part.desc.flags.frozen or part.desc.flags.bounded_row_ext or part.desc.flags.nominal_backing_structure) return false;
            if (found == null) {
                const run = kind.storeEntries(store).sliceRange(range);
                const index = if (kind == .tag_union)
                    Tag.findName(self.ident_store, run.items(.name), wanted.name)
                else
                    try self.scratch.recordMemberIndex(store, range, wanted.name);
                if (index) |at| found = run.get(at);
            }
            try path.append(self.scratch.gpa, .{ .part = part.var_, .entries = range });
            part = store.resolveVar(row.ext);
            row = rowOfContent(kind, part.desc.content) orelse break;
        }
        if (path.items.len != runs.len) return false;
        const end = store.resolveVarWord(part.var_);
        if (!self.isPlainFlex(end) or end.word.rank != rank or end.word.flags().frozen or end.sameClassAs(tail_word)) return false;
        if (end.word.flags().deferred_callable or tail_word.word.flags().deferred_callable) return false;

        // A single run is `relateMember`'s to bind.
        if (found) |entry| return !starting and try self.bindMember(kind, vars, demand_a, wanted, entry);

        if (kind == .tag_union) {
            if (!wanted.pattern_only) return false;
            for (store.sliceVars(wanted.args)) |arg| if (!self.isFreshPayload(arg)) return false;
        } else {
            if (wanted.presence.decode() != .required or !self.isFreshPayload(wanted.presence.typeVar())) return false;
        }

        // The old tail really gains the member, even when another value
        // names that tail. The demand's private tail becomes its new open end.
        if (kind == .tag_union) try store.unifierRequireTagRow(private);
        if (starting) {
            var i: u32 = 0;
            while (i < first.count) : (i += 1) {
                const entry = kind.storeEntries(store).sliceRange(first).get(i);
                if (kind == .tag_union) {
                    for (store.sliceVars(entry.args)) |arg| try self.lowerRankTo(arg, rank);
                } else {
                    try self.lowerRankTo(entry.presence.typeVar(), rank);
                    if (entry.presence.presenceVar()) |presence_var| try self.lowerRankTo(presence_var, rank);
                }
            }
        }
        const singleton = try self.freshParent(vars, kind.content(demand));
        try self.unionKeepingContent(part.var_, singleton, .b, rank);
        var combined = kind.entriesOf(demand);
        var fuse_from = path.items.len;
        while (fuse_from != 0) {
            const prev = path.items[fuse_from - 1];
            if (prev.entries.count != combined.count) break;
            fuse_from -= 1;
            combined = try self.mergeDisjointRuns(kind, prev.entries, combined);
        }
        if (fuse_from != path.items.len) {
            const fuse_at = path.items[fuse_from].part;
            if (kind == .tag_union) {
                // A mark in a suffix and its copy in the fused part remain one
                // diagnostic fact if a producer later meets just one of them.
                try store.pattern_only_tag_copies.append(store.gpa, .{ .part = part.var_, .root = fuse_at, .name = wanted.name });
                for (path.items[fuse_from + 1 ..]) |absorbed| {
                    const tags = store.getTagsSlice(absorbed.entries);
                    for (tags.items(.name), tags.items(.pattern_only)) |name, marked| {
                        if (marked) try store.pattern_only_tag_copies.append(store.gpa, .{ .part = absorbed.part, .root = fuse_at, .name = name });
                    }
                }
            }
            try store.unifierSetVarContent(fuse_at, kind.content(kind.row(combined, private)));
        }
        // The row is remembered by its first run.
        {
            var remembered: std.ArrayList(kind.Entry().SafeMultiList.Range) = if (growing.fetchRemove(first)) |known| known.value else .empty;
            errdefer remembered.deinit(self.scratch.gpa);
            remembered.clearRetainingCapacity();
            try remembered.ensureTotalCapacity(self.scratch.gpa, fuse_from + 1);
            for (path.items[0..fuse_from]) |keep| remembered.appendAssumeCapacity(keep.entries);
            remembered.appendAssumeCapacity(combined);
            try growing.put(self.scratch.gpa, remembered.items[0], remembered);
        }
        self.member_tail = null;
        try self.unionKeepingContent(vars.a.var_, vars.b.var_, if (demand_a) .b else .a, rank);
        return true;
    }

    fn rowOfContent(comptime kind: RowKind, content: Content) ?kind.Row() {
        return switch (content) {
            .structure => |flat_type| kind.rowOf(flat_type),
            .flex, .rigid, .alias, .field_presence, .err => null,
        };
    }

    /// Whether a demanded member's payload variable states nothing yet, so
    /// adding the member to a row relates the variable to nothing.
    fn isFreshPayload(self: *const Self, payload: Var) bool {
        const word = self.types_store.resolveVarWord(payload);
        return self.isPlainFlex(word) and !word.word.flags().frozen and !word.word.requiresRowKind();
    }

    /// One stored run holding the members of two runs that share no name. Tag
    /// runs stay in name order.
    fn mergeDisjointRuns(self: *Self, comptime kind: RowKind, left: kind.Entry().SafeMultiList.Range, right: kind.Entry().SafeMultiList.Range) Error!kind.Entry().SafeMultiList.Range {
        const store = self.types_store;
        const entries = kind.storeEntries(store);
        const start: u32 = @intCast(entries.len());
        var i: u32 = 0;
        var j: u32 = 0;
        while (i < left.count or j < right.count) {
            const take_left = j == right.count or (i < left.count and
                (kind == .record or Tag.orderByName(self.ident_store, store.getTagAt(left, i), store.getTagAt(right, j)) == .lt));
            const entry = if (take_left) entries.sliceRange(left).get(i) else entries.sliceRange(right).get(j);
            _ = try kind.appendToStore(store, &.{entry});
            if (take_left) i += 1 else j += 1;
        }
        return entries.rangeToEnd(start);
    }
    /// A record row names each field once (design.md "Row Union
    /// Normalization"), so a field repeated along one row's extension chain is
    /// that row's conflict. The duplicates before `a_duplicates_end` repeat
    /// along `vars.a`'s chain and the rest along `vars.b`'s.
    fn rejectChainDuplicateFields(self: *Self, vars: *const ResolvedVarDescs, a_duplicates_end: usize) Error!void {
        const count = self.scratch.chain_duplicate_fields.items.len;
        if (count == 0) return;
        self.scratch.chain_duplicate_fields.clearRetainingCapacity();
        self.scratch.mismatch_evidence.repeated_label_row = repeatedLabelRow(vars, count - 1, a_duplicates_end);
        return error.TypeMismatch;
    }

    /// A tag repeated along one row's extension chain is the same tag: its
    /// payloads are equal (design.md "Row Union Normalization"). The
    /// duplicates from `duplicates_start` to `a_duplicates_end` repeat along
    /// `vars.a`'s chain and the rest along `vars.b`'s; a failure is that row's
    /// conflict.
    fn relateChainDuplicateTags(self: *Self, vars: *const ResolvedVarDescs, duplicates_start: usize, a_duplicates_end: usize) Error!void {
        while (self.scratch.chain_duplicate_tags.items.len > duplicates_start) {
            const duplicate = self.scratch.chain_duplicate_tags.pop().?;
            const row = repeatedLabelRow(vars, self.scratch.chain_duplicate_tags.items.len, a_duplicates_end);
            if (duplicate.first.len() != duplicate.repeated.len()) {
                self.scratch.mismatch_evidence.repeated_label_row = row;
                return error.TypeMismatch;
            }
            const on_mismatch: MismatchHandling = .{ .record_repeated_label_row = row };
            var arg_idx: u32 = duplicate.first.len();
            while (arg_idx > 0) {
                arg_idx -= 1;
                try self.scheduleGuardedPair(
                    self.types_store.getVarAt(duplicate.first, arg_idx),
                    self.types_store.getVarAt(duplicate.repeated, arg_idx),
                    on_mismatch,
                );
            }
        }
    }

    /// The operand row along whose chain the duplicate at `index` repeats.
    fn repeatedLabelRow(vars: *const ResolvedVarDescs, index: usize, a_duplicates_end: usize) Var {
        return if (index < a_duplicates_end) vars.a.var_ else vars.b.var_;
    }

    /// Recursively unwraps the entries of an extensible row, flattening all visible entries
    /// into the kind's gathered scratch list and following through:
    /// * aliases (by chasing `.backing_var`)
    /// * row extension chains (via nested `.ext`)
    ///
    /// Returns:
    /// * a `Range` indicating the location of the gathered entries in the gathered list
    /// * the final tail extension variable, which is either a flex var or an empty row
    ///
    /// An entry repeated along the chain keeps its first occurrence here;
    /// `rejectChainDuplicateFields` rejects the repeat and
    /// `relateChainDuplicateTags` relates each one to it.
    fn gatherRow(self: *Self, comptime kind: RowKind, start: kind.Row()) Error!GatheredRow(kind) {
        // first, copy from the store's MultiList into scratch's regular list,
        // capturing the insertion range
        var range = try self.scratch.copyGatherFromMultiList(
            kind,
            kind.storeEntries(self.types_store),
            kind.entriesOf(start),
        );

        // then loop gathering extension entries
        var ext = start.ext;
        var guard = types_mod.debug.IterationGuard.init("gatherRow");
        while (true) {
            guard.tick();
            const resolved = self.types_store.resolveVar(ext);
            switch (resolved.desc.content) {
                .alias => |alias| {
                    ext = self.types_store.getAliasBackingVar(alias);
                },
                .structure => |flat_type| {
                    const ext_row = kind.rowOf(flat_type) orelse return .{ .ext = ext, .range = range };
                    // The relation rebuilds the row flat over the chain's
                    // tail, and this part keeps its own entries.
                    if (comptime kind == .tag_union) try self.noteMarkedTagCopies(resolved.var_, ext_row.tags);
                    // Merge extension entries while maintaining sorted order
                    try self.mergeRowEntriesIntoScratch(kind, &range, kind.entriesOf(ext_row));
                    ext = ext_row.ext;
                },
                // A presence variable can never be a row extension tail.
                .flex, .rigid, .field_presence, .err => return .{ .ext = ext, .range = range },
            }
        }
    }

    fn PartitionedRow(comptime kind: RowKind) type {
        return struct {
            only_in_a: kind.Entry().SafeList.Range,
            only_in_b: kind.Entry().SafeList.Range,
            in_both: MkSafeList(kind.Two()).Range,
        };
    }

    /// Given two ranges of entries stored in the kind's gathered scratch list, this function:
    /// * sorts both slices in-place by name
    /// * partitions them into three disjoint groups:
    ///     - entries only in `a`
    ///     - entries only in `b`
    ///     - entries present in both (by name)
    ///
    /// These groups are stored into the kind's dedicated scratch buffers
    /// (`only_in_a_*`, `only_in_b_*`, `in_both_*`), and the result is a set
    /// of ranges that can be used to slice those buffers.
    ///
    /// The caller must not mutate the ranges between `gatherRow` and `partitionRow`.
    fn partitionRow(
        self: *const Self,
        comptime kind: RowKind,
        scratch: *Scratch,
        a_range: kind.Entry().SafeList.Range,
        b_range: kind.Entry().SafeList.Range,
    ) std.mem.Allocator.Error!PartitionedRow(kind) {
        const Entry = kind.Entry();
        const gathered = scratch.rowList(kind, "gathered_");
        const only_in_a = scratch.rowList(kind, "only_in_a_");
        const only_in_b = scratch.rowList(kind, "only_in_b_");
        const in_both = scratch.rowList(kind, "in_both_");

        // Sort the entries (gathering maintains partial order, but unification may create unsorted rows)
        const a_entries = gathered.sliceRange(a_range);
        self.sortRowByName(Entry, a_entries);
        const b_entries = gathered.sliceRange(b_range);

        // Get the start of index of the new range
        const a_start: u32 = @intCast(only_in_a.len());
        const b_start: u32 = @intCast(only_in_b.len());
        const both_start: u32 = @intCast(in_both.len());

        // Two rows that hold the same names in the same positions are in the
        // same order, which is `a`'s sorted order, and share every entry. An
        // identifier is its text's one interned index, so no text is compared
        // to see this.
        if (sameNamesInOrder(Entry, a_entries, b_entries)) {
            try in_both.ensureUnusedCapacity(scratch.gpa, a_entries.len);
            for (a_entries, b_entries) |a_next, b_next| {
                _ = in_both.appendAssumeCapacity(.{ .a = a_next, .b = b_next });
            }
            return .{
                .only_in_a = only_in_a.rangeToEnd(a_start),
                .only_in_b = only_in_b.rangeToEnd(b_start),
                .in_both = in_both.rangeToEnd(both_start),
            };
        }
        self.sortRowByName(Entry, b_entries);

        // Iterate over the entries in order, grouping them
        var a_i: usize = 0;
        var b_i: usize = 0;
        while (a_i < a_entries.len and b_i < b_entries.len) {
            const a_next = a_entries[a_i];
            const b_next = b_entries[b_i];
            const order: std.math.Order = if (a_next.name.eql(b_next.name))
                .eq
            else
                Entry.orderByName(self.ident_store, a_next, b_next);
            switch (order) {
                .eq => {
                    _ = try in_both.append(scratch.gpa, .{ .a = a_next, .b = b_next });
                    a_i += 1;
                    b_i += 1;
                },
                .lt => {
                    _ = try only_in_a.append(scratch.gpa, a_next);
                    a_i += 1;
                },
                .gt => {
                    _ = try only_in_b.append(scratch.gpa, b_next);
                    b_i += 1;
                },
            }
        }

        // If b was shorter, add the extra a elems
        while (a_i < a_entries.len) : (a_i += 1) {
            _ = try only_in_a.append(scratch.gpa, a_entries[a_i]);
        }

        // If a was shorter, add the extra b elems
        while (b_i < b_entries.len) : (b_i += 1) {
            _ = try only_in_b.append(scratch.gpa, b_entries[b_i]);
        }

        // Return the ranges
        return .{
            .only_in_a = only_in_a.rangeToEnd(a_start),
            .only_in_b = only_in_b.rangeToEnd(b_start),
            .in_both = in_both.rangeToEnd(both_start),
        };
    }

    /// Whether `a_entries` and `b_entries` hold the same names, position by
    /// position.
    fn sameNamesInOrder(comptime Entry: type, a_entries: []const Entry, b_entries: []const Entry) bool {
        if (a_entries.len != b_entries.len) return false;
        for (a_entries, b_entries) |a_entry, b_entry| {
            if (!a_entry.name.eql(b_entry.name)) return false;
        }
        return true;
    }

    /// Order entries by name text. A row gathered from one built by an
    /// earlier merge is already ordered, and a merge of two ordered rows is
    /// linear, so the ordered case is confirmed in one pass before sorting.
    fn sortRowByName(self: *const Self, comptime Entry: type, entries: []Entry) void {
        var ordered = true;
        var index: usize = 1;
        while (index < entries.len) : (index += 1) {
            if (Entry.orderByName(self.ident_store, entries[index - 1], entries[index]) == .gt) {
                ordered = false;
                break;
            }
        }
        if (ordered) return;
        std.mem.sort(Entry, entries, self.ident_store, comptime Entry.sortByNameAsc);
    }

    /// An effect-polymorphic function's effect is the disjunction of the
    /// effects of the functions in `deps`, so requiring it to be pure requires
    /// each of them to be pure. A dependency that is still effect-polymorphic
    /// becomes pure in place (and its own dependencies in turn), while one that
    /// has already become effectful cannot satisfy the requirement.
    fn demandPureEffectDeps(self: *Self, deps: Var.SafeList.Range) Error!void {
        var i: u32 = 0;
        while (i < deps.len()) : (i += 1) {
            try self.demandPureFunction(self.types_store.getVarAt(deps, i));
        }
    }

    fn demandPureFunction(self: *Self, dep_var: Var) Error!void {
        const pending = &self.scratch.pure_demands;
        const pending_base = pending.items.len;
        defer pending.shrinkRetainingCapacity(pending_base);
        self.demandPureStep(dep_var) catch |err| return self.undoPureDemands(pending_base, err);
        while (pending.items.len > pending_base) {
            const top = &pending.items[pending.items.len - 1];
            const deps = top.func.effect_deps;
            if (top.next == deps.len()) {
                _ = pending.pop();
                continue;
            }
            const next = self.types_store.getVarAt(deps, top.next);
            top.next += 1;
            self.demandPureStep(next) catch |err| return self.undoPureDemands(pending_base, err);
        }
    }

    /// A dependency that fails the demand fails every function waiting on
    /// it, and each of those functions' effects then still depends on it, so
    /// their pure writes are undone.
    fn undoPureDemands(self: *Self, pending_base: usize, err: Error) Error {
        const pending = &self.scratch.pure_demands;
        while (pending.items.len > pending_base) {
            const demand = pending.pop().?;
            try self.types_store.unifierSetVarContent(demand.var_, .{ .structure = .{ .fn_unbound = demand.func } });
        }
        return err;
    }

    /// Demands one function be pure. An effect-polymorphic function becomes
    /// pure in place and is queued so its own dependencies are demanded.
    fn demandPureStep(self: *Self, dep_var: Var) Error!void {
        const pending = &self.scratch.pure_demands;
        var current = dep_var;
        while (true) {
            const resolved = self.types_store.resolveVar(current);
            switch (resolved.desc.content) {
                .alias => |alias| {
                    current = self.types_store.getAliasBackingVar(alias);
                },
                .structure => |flat| switch (flat) {
                    .fn_pure => return,
                    .fn_effectful => return error.TypeMismatch,
                    .fn_unbound => |func| {
                        // Write the pure type before visiting the dependencies
                        // so a recursive group, whose members depend on each
                        // other, terminates at the member already made pure.
                        try pending.ensureUnusedCapacity(self.scratch.gpa, 1);
                        try self.types_store.unifierSetVarContent(resolved.var_, .{ .structure = .{ .fn_pure = .{ .args = func.args, .ret = func.ret } } });
                        pending.appendAssumeCapacity(.{ .var_ = resolved.var_, .func = func });
                        return;
                    },
                    .record,
                    .tuple,
                    .nominal_type,
                    .empty_record,
                    .tag_union,
                    .empty_tag_union,
                    => return,
                },
                .flex, .rigid, .field_presence => unreachable, // effect dependencies are recorded from calls, which already gave the callee a function shape
                .err => return,
            }
        }
    }

    /// Preserve every directed effect dependency when two representations of
    /// the same function type merge. Function argument and result types unify;
    /// their effect dependencies form a union because either side may carry
    /// body-derived information that the other side (for example an annotation)
    /// does not contain.
    fn funcForMerge(self: *Self, vars: *const ResolvedVarDescs, selected: Func) std.mem.Allocator.Error!Func {
        const a_func = vars.a.desc.content.unwrapFunc() orelse return selected;
        const b_func = vars.b.desc.content.unwrapFunc() orelse return selected;
        var merged = selected;
        if (a_func.effect_deps.len() == 0) {
            merged.effect_deps = b_func.effect_deps;
            return merged;
        }
        if (b_func.effect_deps.len() == 0 or std.meta.eql(a_func.effect_deps, b_func.effect_deps)) {
            merged.effect_deps = a_func.effect_deps;
            return merged;
        }

        // Dependency identity is the current solved root. This index belongs to
        // this merge only; no root identity survives a subsequent solver write.
        self.scratch.effect_dependency_seen.clearRetainingCapacity();
        self.scratch.effect_dependencies.clearRetainingCapacity();
        const capacity = a_func.effect_deps.len() + b_func.effect_deps.len();
        try self.scratch.effect_dependencies.ensureTotalCapacity(self.scratch.gpa, capacity);
        for ([_]Var.SafeList.Range{ a_func.effect_deps, b_func.effect_deps }) |range| {
            for (self.types_store.sliceVars(range)) |dep| {
                const dep_root = self.types_store.resolveVar(dep).var_;
                const entry = try self.scratch.effect_dependency_seen.getOrPut(dep_root);
                if (!entry.found_existing) {
                    entry.value_ptr.* = {};
                    self.scratch.effect_dependencies.appendAssumeCapacity(dep_root);
                }
            }
        }
        merged.effect_deps = try self.types_store.appendVars(self.scratch.effect_dependencies.items);
        return merged;
    }

    /// Given a list of shared fields & a list of extended fields, unify the shared
    /// Then merge a new record with both shared+extended fields
    fn unifySharedFields(
        self: *Self,
        vars: *const ResolvedVarDescs,
        shared_fields_range: TwoRecordFieldsSafeList.Range, // Into scratch.in_both_fields
        mb_a_extended_fields: ?RecordFieldSafeList.Range, // Into scratch.only_in_a_fields
        mb_b_extended_fields: ?RecordFieldSafeList.Range, // Into scratch.only_in_b_fields
        ext: Var,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        const did_field_error_flag = try self.newMismatchFlag();
        try self.pushWorkFrame(.shared_fields_after_children, .{
            .pair = .of(vars),
            .shared_fields_range = shared_fields_range,
            .mb_a_extended_fields = mb_a_extended_fields,
            .mb_b_extended_fields = mb_b_extended_fields,
            .ext = ext,
            .did_field_error_flag = did_field_error_flag,
        });

        var i: u32 = shared_fields_range.len();
        while (i > 0) {
            i -= 1;
            const idx: TwoRecordFieldsSafeList.Idx = @fromBackingInt(@intCast(@backingInt(shared_fields_range.start) + i));
            var shared = self.scratch.in_both_fields.get(idx).*;

            // Merge field presence
            const next_presence = try self.unifySharedFieldPresence(vars, shared.a.presence, shared.b.presence, did_field_error_flag);

            // Update the scratch with the unified
            shared.next_presence = next_presence;
            self.scratch.in_both_fields.get(idx).* = shared;
        }
    }

    /// Merge shared fields while scheduling their value and kind axes.
    fn unifySharedFieldPresence(self: *Self, vars: *const ResolvedVarDescs, a_presence: RecordFieldPresence, b_presence: RecordFieldPresence, did_field_error_flag: u32) Error!RecordFieldPresence {
        const mismatch_handler: MismatchHandling = .{ .set_flag = did_field_error_flag };
        switch (a_presence.decode()) {
            .required => |a_var| {
                switch (b_presence.decode()) {
                    .required => |b_var| {
                        try self.scheduleGuardedPair(a_var, b_var, mismatch_handler);
                        return .required(self.keptPart(.b, a_var, b_var));
                    },
                    .unknown => |b_unknown| {
                        try self.scheduleGuardedPair(a_var, b_unknown.var_, mismatch_handler);
                        if (self.field_presence_relation == .required_access) {
                            switch (self.types_store.resolveVar(b_unknown.presence).desc.content) {
                                .field_presence => |presence| switch (presence) {
                                    .defaulted => return .unknown(b_unknown.presence, self.keptPart(.b, a_var, b_unknown.var_)),
                                    .required, .optional => {},
                                },
                                .flex, .rigid, .alias, .structure, .err => {},
                            }
                        }
                        const a_pres_var = try self.fresh(vars, .{ .field_presence = .required });
                        try self.scheduleGuardedPair(a_pres_var, b_unknown.presence, mismatch_handler);
                        // Keep the presence variable as the merged kind source.
                        return .unknown(b_unknown.presence, self.keptPart(.a, a_var, b_unknown.var_));
                    },
                }
            },
            .unknown => |a_unknown| {
                switch (b_presence.decode()) {
                    .required => |b_var| {
                        try self.scheduleGuardedPair(a_unknown.var_, b_var, mismatch_handler);
                        if (self.field_presence_relation == .required_access) {
                            switch (self.types_store.resolveVar(a_unknown.presence).desc.content) {
                                .field_presence => |presence| switch (presence) {
                                    .defaulted => return .unknown(a_unknown.presence, self.keptPart(.a, a_unknown.var_, b_var)),
                                    .required, .optional => {},
                                },
                                .flex, .rigid, .alias, .structure, .err => {},
                            }
                        }
                        const b_pres_var = try self.fresh(vars, .{ .field_presence = .required });
                        try self.scheduleGuardedPair(a_unknown.presence, b_pres_var, mismatch_handler);
                        // Keep the wrapper (see the mirrored branch above).
                        return .unknown(a_unknown.presence, self.keptPart(.b, a_unknown.var_, b_var));
                    },
                    .unknown => |b_unknown| {
                        try self.scheduleGuardedPair(a_unknown.var_, b_unknown.var_, mismatch_handler);
                        try self.scheduleGuardedPair(a_unknown.presence, b_unknown.presence, mismatch_handler);
                        return .unknown(b_unknown.presence, self.keptPart(.b, a_unknown.var_, b_unknown.var_));
                    },
                }
            },
        }
    }

    /// Unify two extensible tag union.
    ///
    /// This function implements Elm-style record unification, but for tag unions.
    ///
    /// Each tag union consists of:
    /// - a fixed set of known tags (`tags`)
    /// - an extensible tail variable (`ext`) that may point to additional unknown tags
    ///
    /// Given two tag unions `a` and `b`, we:
    ///   1. Collect all known tags by unwrapping their `ext` chains.
    ///   2. Partition the tags sets into:
    ///      - `in_both`: shared fields present in both `a` and `b`
    ///      - `only_in_a`: fields only present in `a`
    ///      - `only_in_b`: fields only present in `b`
    ///   3. Determine the relationship between the two tag unions based on these partitions.
    ///
    /// Four cases follow:
    ///
    /// ---
    ///
    /// **Case 1: Exactly the Same Tags**
    ///
    /// a = [ X ]ext_a
    /// b = [ X ]ext_b
    ///
    /// - All tags are shared
    /// - We unify `ext_a ~ ext_b`
    /// - Then unify each shared tag pair
    ///
    /// ---
    ///
    /// **Case 2: `a` Extends `b`**
    ///
    /// a = [ X, Y, Z ]ext_a
    /// b = [ X, Y ]ext_b
    ///
    /// - `a` has additional tags not in `b`
    /// - We generate a new var `only_in_a_var = [ Z ]ext_a`
    /// - Unify `only_in_a_var ~ ext_b`
    /// - Then unify shared tags into `[ X, Y ]only_in_a_var`
    ///
    /// ---
    ///
    /// **Case 3: `b` Extends `a`**
    ///
    /// a = [ X, Y ]ext_a
    /// b = [ X, Y, Z ]ext_b
    ///
    /// - Same as Case 2, but reversed
    /// - `b` has additional tags not in `a`
    /// - We generate a new var `only_in_b_var = [ Z ]ext_b`
    /// - Unify `ext_a ~ only_in_b_var`
    /// - Then unify shared tags into `[ X, Y ]only_in_b_var`
    ///
    /// ---
    ///
    /// **Case 4: Both Extend Each Other**
    ///
    /// a = [ X, Y, Z ]ext_a
    /// b = [ X, Y, W ]ext_b
    ///
    /// - Each has unique tags the other lacks
    /// - Generate:
    ///     - shared_ext = fresh flex_var
    ///     - only_in_a_var = [ Z ]shared_ext
    ///     - only_in_b_var = [ W ]shared_ext
    /// - Unify:
    ///     - `ext_a ~ only_in_b_var`
    ///     - `only_in_a_var ~ ext_b`
    /// - Then unify shared tags into `[ X, Y ]shared_ext`
    ///
    /// ---
    ///
    /// All tag unification is done using `unifySharedTags`, and new variables are created using `fresh`.
    ///
    /// This function does not attempt to deduplicate tags or reorder them—callers are responsible
    /// for providing consistent tag names.
    fn unifyTwoTagUnions(
        self: *Self,
        vars: *const ResolvedVarDescs,
        a_tag_union: TagUnion,
        b_tag_union: TagUnion,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (self.member_tail != null) {
            if (try self.relateMember(.tag_union, vars, a_tag_union, b_tag_union)) return;
            if (try self.growMemberRow(.tag_union, vars, a_tag_union, b_tag_union)) return;
        }

        // Every relation drains the chain duplicates it gathers before
        // returning, so the ones gathered here split exactly into `a`'s and
        // then `b`'s, above those of a relation this one runs inside.
        const duplicates_start = self.scratch.chain_duplicate_tags.items.len;
        errdefer self.scratch.chain_duplicate_tags.shrinkRetainingCapacity(duplicates_start);
        const marked_copies_start: u32 = @intCast(self.scratch.marked_tag_copies.items.len);
        // Unwrap all fields for tag unions, erroring on invalid ext var
        const a_gathered_tags = try self.gatherRow(.tag_union, a_tag_union);
        const a_duplicates_end = self.scratch.chain_duplicate_tags.items.len;
        const b_gathered_tags = try self.gatherRow(.tag_union, b_tag_union);

        // Then partition the tags
        const partitioned = try self.partitionRow(
            .tag_union,
            self.scratch,
            a_gathered_tags.range,
            b_gathered_tags.range,
        );

        // Determine how the tags of a & b extend
        const a_has_uniq_tags = partitioned.only_in_a.len() > 0;
        const b_has_uniq_tags = partitioned.only_in_b.len() > 0;

        var tags_ext: RowExtension = .exactly_the_same;
        if (a_has_uniq_tags and b_has_uniq_tags) {
            tags_ext = .both_extend;
        } else if (a_has_uniq_tags) {
            tags_ext = .a_extends_b;
        } else if (b_has_uniq_tags) {
            tags_ext = .b_extends_a;
        }

        // Check if extensions are closed (empty_tag_union)
        const a_ext_resolved = self.types_store.resolveVar(a_gathered_tags.ext);
        const b_ext_resolved = self.types_store.resolveVar(b_gathered_tags.ext);
        const a_ext_is_closed = a_ext_resolved.desc.content == .structure and
            a_ext_resolved.desc.content.structure == .empty_tag_union;
        const b_ext_is_closed = b_ext_resolved.desc.content == .structure and
            b_ext_resolved.desc.content.structure == .empty_tag_union;

        // Fast-fail cases where unification will definitely fail (before any merging)
        // This prevents corrupting type information for better error messages
        if (tags_ext == .both_extend and (a_ext_is_closed or b_ext_is_closed)) {
            // If we have unique tags on both sides AND either side is closed,
            // unification cannot succeed - fail immediately
            if (a_ext_is_closed) self.scratch.frame_refused_tag_tails.a = a_ext_resolved.var_;
            if (b_ext_is_closed) self.scratch.frame_refused_tag_tails.b = b_ext_resolved.var_;
            return error.TypeMismatch;
        }
        if (tags_ext == .a_extends_b and b_ext_is_closed) {
            // a has unique tags but b is closed - can't extend
            self.scratch.frame_refused_tag_tails.b = b_ext_resolved.var_;
            return error.TypeMismatch;
        }
        if (tags_ext == .b_extends_a and a_ext_is_closed) {
            // b has unique tags but a is closed - can't extend
            self.scratch.frame_refused_tag_tails.a = a_ext_resolved.var_;
            return error.TypeMismatch;
        }
        // A bounded annotation row refuses unlisted tags exactly as a closed
        // row does, and for the same reason this check precedes any merge.
        if (tags_ext == .b_extends_a or tags_ext == .both_extend) {
            if (self.boundedExtOfRow(a_tag_union)) |bounded_ext| {
                return self.refuseBoundedRowTag(self.scratch.only_in_b_tags.sliceRange(partitioned.only_in_b)[0].name, bounded_ext);
            }
        }
        if (tags_ext == .a_extends_b or tags_ext == .both_extend) {
            if (self.boundedExtOfRow(b_tag_union)) |bounded_ext| {
                return self.refuseBoundedRowTag(self.scratch.only_in_a_tags.sliceRange(partitioned.only_in_a)[0].name, bounded_ext);
            }
        }

        // Unify tags (recursion guard in unifyGuarded prevents infinite loops,
        // and unifySharedTags handles the final merge)
        switch (tags_ext) {
            .exactly_the_same => {
                // Unify shared tags
                // This copies tags from scratch into type_store
                try self.unifySharedTags(
                    .of(vars),
                    partitioned.in_both,
                    null,
                    a_gathered_tags.ext,
                    marked_copies_start,
                );

                // Unify exts
                try self.unifyGuardedNext(a_gathered_tags.ext, b_gathered_tags.ext);
            },
            .a_extends_b => {
                // Create a new variable of a tag_union with only a's uniq tags
                // This copies tags from scratch into type_store
                const only_in_a_var = try self.freshRow(.tag_union, vars, self.scratch.only_in_a_tags.sliceRange(partitioned.only_in_a), a_gathered_tags.ext);

                // Unify shared tags
                // This copies tags from scratch into type_store
                try self.unifySharedTags(
                    .of(vars),
                    partitioned.in_both,
                    null,
                    only_in_a_var,
                    marked_copies_start,
                );

                // Unify the sub tag_union with b's ext
                try self.unifyGuardedNext(only_in_a_var, b_gathered_tags.ext);
            },
            .b_extends_a => {
                // Create a new variable of a tag_union with only b's uniq tags
                // This copies tags from scratch into type_store
                const only_in_b_var = try self.freshRow(.tag_union, vars, self.scratch.only_in_b_tags.sliceRange(partitioned.only_in_b), b_gathered_tags.ext);

                // Unify shared tags
                // This copies tags from scratch into type_store
                try self.unifySharedTags(
                    .of(vars),
                    partitioned.in_both,
                    null,
                    only_in_b_var,
                    marked_copies_start,
                );

                // Unify the sub tag_union with a's ext
                try self.unifyGuardedNext(a_gathered_tags.ext, only_in_b_var);
            },
            .both_extend => {
                // Create a shared extension variable first
                // This is critical: both only_in_a_var and only_in_b_var must use this
                // shared extension to avoid creating circular type references
                const new_ext_var = try self.fresh(vars, .{ .flex = Flex.init() });

                // Two rows that end in one tail name together what that tail
                // holds (design.md "Row Union Normalization"): it takes the
                // tags of both, as one chain of a's and then b's.
                const one_tail = a_ext_resolved.sameClassAs(b_ext_resolved);

                // Create a new variable of a tag_union with only b's uniq tags
                // Uses new_ext_var (not b_gathered_tags.ext) to prevent cycles
                const only_in_b_var = try self.freshRow(.tag_union, vars, self.scratch.only_in_b_tags.sliceRange(partitioned.only_in_b), new_ext_var);

                // Create a new variable of a tag_union with only a's uniq tags
                // Uses new_ext_var (not a_gathered_tags.ext) to prevent cycles
                const only_in_a_var = try self.freshRow(
                    .tag_union,
                    vars,
                    self.scratch.only_in_a_tags.sliceRange(partitioned.only_in_a),
                    if (one_tail) only_in_b_var else new_ext_var,
                );

                // Unify shared tags
                // Include all tags in the merged type - both shared and unique
                // The unique tags must be included because the merged type is what
                // callers see, and the extension chain via only_in_a_var/only_in_b_var
                // is for proper type equality, not for visibility
                // Each side's unique tags are stored both in the merged row
                // and in the part the other side's extension becomes.
                for (self.scratch.only_in_a_tags.sliceRange(partitioned.only_in_a)) |tag| {
                    if (tag.pattern_only) try self.scratch.marked_tag_copies.append(self.scratch.gpa, .{ .part = only_in_a_var, .name = tag.name });
                }
                for (self.scratch.only_in_b_tags.sliceRange(partitioned.only_in_b)) |tag| {
                    if (tag.pattern_only) try self.scratch.marked_tag_copies.append(self.scratch.gpa, .{ .part = only_in_b_var, .name = tag.name });
                }
                try self.unifySharedTags(
                    .of(vars),
                    partitioned.in_both,
                    .{
                        .only_in_a = partitioned.only_in_a,
                        .only_in_b = partitioned.only_in_b,
                    },
                    new_ext_var,
                    marked_copies_start,
                );

                // Unify the sub tag_unions with exts
                if (one_tail) {
                    try self.unifyGuardedNext(only_in_a_var, b_gathered_tags.ext);
                } else {
                    try self.unifyGuarded(only_in_a_var, b_gathered_tags.ext);
                    try self.unifyGuardedNext(a_gathered_tags.ext, only_in_b_var);
                }
            },
        }

        // Scheduled last, the repeated occurrences relate before the merge of
        // the two rows, which keeps one occurrence of each tag: a row whose
        // occurrences conflict still has them both when it is reported.
        try self.relateChainDuplicateTags(vars, duplicates_start, a_duplicates_end);
    }

    /// Given a list of shared tags & a list of extended tags, unify the shared tags.
    /// Then merge a new tag_union with both shared+extended tags
    fn unifySharedTags(
        self: *Self,
        pair: MergePair,
        shared_tags_range: TwoTags.SafeList.Range, // Into scratch.in_both_tags
        both_extended: ?BothExtendedTags,
        ext: Var,
        marked_copies_start: u32, // Into scratch.marked_tag_copies
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        try self.pushWorkFrame(.shared_tags_after_children, .{
            .pair = pair,
            .shared_tags_range = shared_tags_range,
            .both_extended = both_extended,
            .ext = ext,
            .marked_copies_start = marked_copies_start,
            .marked_copies_end = @intCast(self.scratch.marked_tag_copies.items.len),
        });

        var shared_idx: u32 = shared_tags_range.len();
        while (shared_idx > 0) {
            shared_idx -= 1;
            const idx: TwoTagsSafeList.Idx = @fromBackingInt(@intCast(@backingInt(shared_tags_range.start) + shared_idx));
            const tags = self.scratch.in_both_tags.get(idx).*;
            if (tags.a.args.len() != tags.b.args.len()) return error.TypeMismatch;

            var arg_idx: u32 = tags.a.args.len();
            while (arg_idx > 0) {
                arg_idx -= 1;
                try self.scheduleGuardedPair(
                    self.types_store.getVarAt(tags.a.args, arg_idx),
                    self.types_store.getVarAt(tags.b.args, arg_idx),
                    .propagate,
                );
            }
        }
    }

    // constraints //

    fn unifyStaticDispatchConstraints(
        self: *Self,
        receivers: RawTypePair,
        a_constraints: StaticDispatchConstraint.SafeList.Range,
        b_constraints: StaticDispatchConstraint.SafeList.Range,
    ) Error!StaticDispatchConstraint.SafeList.Range {
        const a_len = a_constraints.len();
        const b_len = b_constraints.len();

        // Early exits for empty ranges
        if (a_len == 0 and b_len == 0) {
            return .empty();
        } else if (a_len == 0 and b_len > 0) {
            return b_constraints;
        } else if (a_len > 0 and b_len == 0) {
            return a_constraints;
        }

        if (try self.joinConstraints(receivers, a_constraints, b_constraints)) |joined| return joined;

        // Partition constraints
        const partitioned = try self.partitionStaticDispatchConstraints(a_constraints, b_constraints);

        // Unify shared constraints
        // IMPORTANT: We must use index-based iteration here, not slice-based.
        // The unifyStaticDispatchConstraint call can recursively call back into
        // unifyStaticDispatchConstraints, which appends to the same scratch buffer.
        // If that append causes reallocation, a cached slice would be invalidated.
        if (partitioned.in_both.len() > 0) {
            const in_both_start: usize = @backingInt(partitioned.in_both.start);
            for (0..partitioned.in_both.len()) |i| {
                // Re-fetch on each iteration since the backing array may have moved
                const two_constraints = self.scratch.in_both_static_dispatch_constraints.items()[in_both_start + i];
                // TODO: Catch type mismatch and throw a custom error message?
                try self.unifyStaticDispatchConstraint(receivers, two_constraints.a, two_constraints.b);
            }
        }

        // A receiver gaining requirements one use at a time keeps every one
        // it had, so its list grows in place.
        // A receiver gaining requirements one use at a time keeps every one
        // it had: its list is reused as it is, or grows in place, rather
        // than being copied whole for each use.
        const kept_a = self.scratch.only_in_a_static_dispatch_constraints.sliceRange(partitioned.only_in_a);
        const kept_b = self.scratch.only_in_b_static_dispatch_constraints.sliceRange(partitioned.only_in_b);
        const a_whole = self.keptWhole(kept_a, a_constraints, partitioned.a_order, &self.scratch.a_static_dispatch_constraint_indices);
        const b_whole = self.keptWhole(kept_b, b_constraints, partitioned.b_order, &self.scratch.b_static_dispatch_constraint_indices);
        if (a_whole and kept_b.len == 0) return a_constraints;
        if (b_whole and kept_a.len == 0) return b_constraints;
        if (a_whole and a_len >= b_len) return try self.types_store.unifierAppendStaticDispatchConstraintsAfter(a_constraints, kept_b);
        if (b_whole) return try self.types_store.unifierAppendStaticDispatchConstraintsAfter(b_constraints, kept_a);

        const top: u32 = @intCast(self.types_store.static_dispatch_constraints.len());

        // Shared pairs validate callable compatibility. The partitioner places
        // every constraint that must survive into one of the retained ranges.
        const capacity = partitioned.only_in_a.len() + partitioned.only_in_b.len();
        try self.types_store.static_dispatch_constraints.ensureUnusedCapacity(
            self.types_store.gpa,
            capacity,
        );

        for (self.scratch.only_in_a_static_dispatch_constraints.sliceRange(partitioned.only_in_a)) |only_a| {
            _ = self.types_store.static_dispatch_constraints.appendAssumeCapacity(only_a);
        }
        for (self.scratch.only_in_b_static_dispatch_constraints.sliceRange(partitioned.only_in_b)) |only_b| {
            _ = self.types_store.static_dispatch_constraints.appendAssumeCapacity(only_b);
        }

        return self.types_store.static_dispatch_constraints.rangeToEnd(top);
    }

    /// Join the shorter of two requirement lists to the longer, a long one,
    /// reading the shorter and what is remembered of the longer
    /// (`ConstraintListSummary`) and never the rest of the longer. Each
    /// joining requirement meets the longer list's group of its name as the
    /// partition has it meet that group:
    ///
    /// - no group: it is kept;
    /// - a group of independent requirements: it is kept, once the group's
    ///   known callable heads agree with its own;
    /// - a group that is one literal's conversion: it is related to that
    ///   conversion and subsumed by it.
    ///
    /// The kept requirements follow the longer list, in evidence order
    /// among themselves. Null leaves the relation to the partition: a short
    /// list, an open probe, or a join that would change one of the longer
    /// list's own requirements.
    fn joinConstraints(
        self: *Self,
        receivers: RawTypePair,
        a_range: StaticDispatchConstraint.SafeList.Range,
        b_range: StaticDispatchConstraint.SafeList.Range,
    ) Error!?StaticDispatchConstraint.SafeList.Range {
        const store = self.types_store;
        const scratch = self.scratch;
        const longer_is_a = a_range.len() >= b_range.len();
        const longer = if (longer_is_a) a_range else b_range;
        const shorter = if (longer_is_a) b_range else a_range;
        if (longer.len() < min_summarized_constraints or store.probeOpen()) return null;
        if (builtin.is_test) scratch.test_constraint_reads += shorter.len();
        const summary = try self.constraintListSummary(longer);

        // The joining requirements, in evidence order.
        const order_top: usize = @intCast(scratch.b_static_dispatch_constraint_indices.len());
        defer scratch.b_static_dispatch_constraint_indices.shrinkRetainingCapacity(order_top);
        for (0..shorter.len()) |index| {
            _ = try scratch.b_static_dispatch_constraint_indices.append(scratch.gpa, @intCast(index));
        }
        const order = scratch.b_static_dispatch_constraint_indices.items()[order_top..];
        {
            const by_evidence = ConstraintOrder{ .unifier = self, .constraints = store.static_dispatch_constraints.sliceRange(shorter) };
            if (!std.sort.isSorted(u32, order, by_evidence, ConstraintOrder.lessThan)) {
                std.mem.sort(u32, order, by_evidence, ConstraintOrder.lessThan);
            }
        }

        // Decide whether the partition must relate these lists before
        // anything is recorded.
        {
            const joining = store.static_dispatch_constraints.sliceRange(shorter);
            const held = store.static_dispatch_constraints.sliceRange(longer);
            var start: usize = 0;
            while (start < order.len) {
                const first = joining[order[start]];
                var end = start + 1;
                while (end < order.len and joining[order[end]].fn_name.eql(first.fn_name)) end += 1;
                defer start = end;
                const group = summary.groups.getPtr(first.fn_name) orelse continue;
                // A group sorts its literal conversions first.
                const joins_literal = isFixedLiteralOrigin(first.origin);
                const position = group.literal orelse {
                    // A literal's conversion subsumes the group it joins.
                    if (joins_literal) return null;
                    continue;
                };
                if (group.members != 1 or (joins_literal and !longer_is_a)) return null;
                for (order[start..end]) |index| {
                    if (!isFixedLiteralOrigin(joining[index].origin)) break;
                    if (!literalConversionAbsorbs(store, held[position], joining[index])) return null;
                }
            }
        }

        const kept_top: usize = @intCast(scratch.only_in_b_static_dispatch_constraints.len());
        defer scratch.only_in_b_static_dispatch_constraints.shrinkRetainingCapacity(kept_top);
        const related_top: usize = @intCast(scratch.in_both_static_dispatch_constraints.len());
        defer scratch.in_both_static_dispatch_constraints.shrinkRetainingCapacity(related_top);
        errdefer self.forgetConstraintListSummary(longer);

        var start: usize = 0;
        while (start < order.len) {
            const name = store.static_dispatch_constraints.sliceRange(shorter)[order[start]].fn_name;
            var end = start + 1;
            while (end < order.len and store.static_dispatch_constraints.sliceRange(shorter)[order[end]].fn_name.eql(name)) end += 1;
            defer start = end;

            const entry = try summary.groups.getOrPut(scratch.gpa, name);
            if (!entry.found_existing) entry.value_ptr.* = .{};
            const group = entry.value_ptr;
            // The partition holds a group both lists hold to one arity and
            // one known effect mode. A group only one list holds is not
            // compared until the other gains a requirement of its name.
            for (order[start..end]) |index| {
                const joining = store.static_dispatch_constraints.sliceRange(shorter)[index];
                if (group.noteHead(self.staticDispatchCallableHead(joining))) continue;
                if (entry.found_existing) return error.TypeMismatch;
                group.conflict = true;
            }

            if (entry.found_existing) if (group.literal) |position| {
                const literal = store.static_dispatch_constraints.sliceRange(longer)[position];
                for (order[start..end]) |index| {
                    const joining = store.static_dispatch_constraints.sliceRange(shorter)[index];
                    if (!isFixedLiteralOrigin(joining.origin)) break;
                    try store.static_dispatch_relation_merges.append(store.gpa, .{ .dropped_fn_var = joining.fn_var, .retained_fn_var = literal.fn_var });
                }
                for (order[start..end]) |index| {
                    const joining = store.static_dispatch_constraints.sliceRange(shorter)[index];
                    _ = try scratch.in_both_static_dispatch_constraints.append(scratch.gpa, .{ .a = literal, .b = joining });
                }
                for (order[start..end]) |index| {
                    const joining = store.static_dispatch_constraints.sliceRange(shorter)[index];
                    if (isFixedLiteralOrigin(joining.origin)) continue;
                    try store.static_dispatch_relation_merges.append(store.gpa, .{ .dropped_fn_var = joining.fn_var, .retained_fn_var = literal.fn_var });
                }
                continue;
            };

            for (order[start..end]) |index| {
                const joining = store.static_dispatch_constraints.sliceRange(shorter)[index];
                const kept: usize = @as(usize, @intCast(scratch.only_in_b_static_dispatch_constraints.len())) - kept_top;
                group.add(joining, longer.len() + @as(u32, @intCast(kept)));
                _ = try scratch.only_in_b_static_dispatch_constraints.append(scratch.gpa, joining);
            }
        }

        // Relating a pair can append to the scratch list, so it is re-read
        // by index.
        const related_end: usize = @intCast(scratch.in_both_static_dispatch_constraints.len());
        for (related_top..related_end) |index| {
            const pair = scratch.in_both_static_dispatch_constraints.items()[index];
            try self.unifyStaticDispatchConstraint(receivers, pair.a, pair.b);
        }

        const kept = scratch.only_in_b_static_dispatch_constraints.items()[kept_top..];
        if (kept.len == 0) return longer;
        const joined = try store.unifierAppendStaticDispatchConstraintsAfter(longer, kept);
        if (joined.start != longer.start) {
            // Removing one entry leaves capacity for its replacement. The
            // summary owns its group index; never drop it on an OOM here.
            const moved = scratch.constraint_list_summaries.fetchRemove(@backingInt(longer.start)).?.value;
            scratch.constraint_list_summaries.putAssumeCapacityNoClobber(@backingInt(joined.start), moved);
        }
        scratch.constraint_list_summaries.getPtr(@backingInt(joined.start)).?.count = joined.len();
        return joined;
    }

    /// What is remembered of the requirement list `range`, reading the list
    /// only when nothing is.
    fn constraintListSummary(
        self: *Self,
        range: StaticDispatchConstraint.SafeList.Range,
    ) std.mem.Allocator.Error!*ConstraintListSummary {
        const scratch = self.scratch;
        const entry = try scratch.constraint_list_summaries.getOrPut(scratch.gpa, @backingInt(range.start));
        if (entry.found_existing) {
            if (entry.value_ptr.count == range.len()) return entry.value_ptr;
            entry.value_ptr.groups.clearRetainingCapacity();
        } else entry.value_ptr.* = .{ .count = 0 };
        const summary = entry.value_ptr;
        errdefer self.forgetConstraintListSummary(range);

        const list = self.types_store.static_dispatch_constraints.sliceRange(range);
        if (builtin.is_test) scratch.test_constraint_reads += list.len;
        for (list, 0..) |constraint, position| {
            const group = try summary.groups.getOrPut(scratch.gpa, constraint.fn_name);
            if (!group.found_existing) group.value_ptr.* = .{};
            if (!group.value_ptr.noteHead(self.staticDispatchCallableHead(constraint))) group.value_ptr.conflict = true;
            group.value_ptr.add(constraint, @intCast(position));
        }
        summary.count = range.len();
        return summary;
    }

    fn forgetConstraintListSummary(self: *Self, range: StaticDispatchConstraint.SafeList.Range) void {
        var forgotten = self.scratch.constraint_list_summaries.fetchRemove(@backingInt(range.start)) orelse return;
        forgotten.value.groups.deinit(self.scratch.gpa);
    }

    /// Evidence order over the positions of a requirement list: by method
    /// name, a literal's conversions before independent requirements, then
    /// by position.
    const ConstraintOrder = struct {
        unifier: *const Self,
        constraints: []const StaticDispatchConstraint,

        fn lessThan(context: @This(), a_index: u32, b_index: u32) bool {
            const a = context.constraints[a_index];
            const b = context.constraints[b_index];
            if (!a.fn_name.eql(b.fn_name)) {
                // Evidence order must survive import/copy remapping, but
                // Ident.Idx ordering is local to one interner.
                return Ident.textLessThan(
                    context.unifier.getTypeIdentText(a.fn_name),
                    context.unifier.getTypeIdentText(b.fn_name),
                );
            }

            // Put literal relations before independent relations so each
            // same-name group can be matched with a linear scan.
            const a_is_literal = isFixedLiteralOrigin(a.origin);
            const b_is_literal = isFixedLiteralOrigin(b.origin);
            if (a_is_literal != b_is_literal) return a_is_literal;

            // Preserve producer order within each semantic class.
            return a_index < b_index;
        }
    };

    /// Whether a partition kept every constraint of `range`, unchanged and in
    /// `range`'s own order: `kept` lists them in partition order, which
    /// `order` gives by position.
    fn keptWhole(
        self: *const Self,
        kept: []const StaticDispatchConstraint,
        range: StaticDispatchConstraint.SafeList.Range,
        order: u32Range,
        indices: anytype,
    ) bool {
        if (kept.len != range.len()) return false;
        const original = self.types_store.static_dispatch_constraints.sliceRange(range);
        const positions = indices.items()[order.start..][0..order.len];
        for (kept, positions, 0..) |constraint, position, index| {
            if (position != index or !std.meta.eql(constraint, original[position])) return false;
        }
        return true;
    }

    /// Unify two static dispatch constraints. A type has one method of each
    /// name, so two requirements of that method on the same type must agree;
    /// when they cannot, the mismatch records them as a method conflict.
    fn unifyStaticDispatchConstraint(
        self: *Self,
        receivers: RawTypePair,
        a_constraint: StaticDispatchConstraint,
        b_constraint: StaticDispatchConstraint,
    ) Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        // Self-referential constraints like `a.plus : a, a -> a` are valid and expected.
        // To prevent infinite recursion when unifying them, we track visited constraint
        // function variables in the scratch visited_vars list.
        //
        // This works together with the occurs check in occurs.zig which follows constraints
        // to detect truly infinite types.

        // Check if EITHER constraint function var is already being unified (legacy mark behavior)
        if (self.hasConstraintVisitedVar(a_constraint.fn_var) or self.hasConstraintVisitedVar(b_constraint.fn_var)) {
            // Already unifying one of these constraint functions - skip to prevent infinite recursion
            return;
        }

        // Track these vars as being unified (in separate list from general unification to match legacy mark semantics)
        _ = try self.scratch.constraint_visited_vars.append(self.scratch.gpa, a_constraint.fn_var);
        _ = try self.scratch.constraint_visited_vars.append(self.scratch.gpa, b_constraint.fn_var);
        defer self.scratch.constraint_visited_vars.shrinkRetainingCapacity(self.scratch.constraint_visited_vars.items().len - 2);

        // Unify the constraint function types
        try self.scheduleGuardedPair(a_constraint.fn_var, b_constraint.fn_var, .{ .record_method_conflict = .{
            .method_name = a_constraint.fn_name,
            .from_operator = a_constraint.origin.isOperator() or b_constraint.origin.isOperator(),
            .receivers = receivers,
            .poison_receivers = true,
            .methods = .{ .expected = a_constraint.fn_var, .actual = b_constraint.fn_var },
        } });
    }

    fn linkDeferredCallable(self: *Self, resolved: ResolvedVarWord) std.mem.Allocator.Error!void {
        if (!resolved.word.flags().deferred_callable) return;
        const hook = self.deferred_callables orelse base.invariant("a deferred requirement callable reached a unification with no checker to link it", .{});
        try hook.link(hook.ctx, resolved.var_);
    }

    /// A run of a scratch index list.
    const u32Range = struct { start: u32, len: u32 };

    const PartitionedStaticDispatchConstraints = struct {
        only_in_a: StaticDispatchConstraint.SafeList.Range,
        only_in_b: StaticDispatchConstraint.SafeList.Range,
        in_both: TwoStaticDispatchConstraints.SafeList.Range,
        /// `a`'s and `b`'s constraints by position, in partition order.
        a_order: u32Range,
        b_order: u32Range,
    };

    fn retainFixedLiteralStaticDispatchConstraint(
        self: *const Self,
        retained_group_start: usize,
        constraint: StaticDispatchConstraint,
    ) Error!void {
        for (self.scratch.only_in_a_static_dispatch_constraints.items()[retained_group_start..]) |*existing| {
            if (!sameFixedLiteralClass(existing.origin, constraint.origin)) continue;
            existing.* = try mergeStaticDispatchConstraintMetadata(self.types_store, constraint, existing.*);
            try self.types_store.static_dispatch_relation_merges.append(self.types_store.gpa, .{
                .dropped_fn_var = constraint.fn_var,
                .retained_fn_var = existing.fn_var,
            });
            return;
        }
        _ = try self.scratch.only_in_a_static_dispatch_constraints.append(
            self.scratch.gpa,
            constraint,
        );
    }

    /// Match relations that share one callable type while leaving independent
    /// same-name requirements separate. A number or string literal's
    /// conversion has one callable type for every literal of its kind, so a
    /// same-name group containing one unifies through one representative
    /// literal relation; relating them can neither fail nor bind anything
    /// else. Every other group stays separate, so each requirement can
    /// instantiate the selected rank-1 method scheme at its own type once the
    /// receiver resolves: a receiver whose `parser_for` one callee requires at
    /// `Json` and another at `Tiny`, or whose `+` one use applies to a `U8` and
    /// another to a `Str`, holds both requirements until then. Generalization
    /// relates a receiver's same-name requirements into one
    /// (`relateSameMethodRequirementsAtBoundary`).
    fn partitionStaticDispatchConstraints(
        self: *const Self,
        a_constraints_range: StaticDispatchConstraint.SafeList.Range,
        b_constraints_range: StaticDispatchConstraint.SafeList.Range,
    ) Error!PartitionedStaticDispatchConstraints {
        const scratch = self.scratch;

        const a_constraints = self.types_store.static_dispatch_constraints.sliceRange(a_constraints_range);
        const b_constraints = self.types_store.static_dispatch_constraints.sliceRange(b_constraints_range);
        if (builtin.is_test) scratch.test_constraint_reads += a_constraints.len + b_constraints.len;

        // Get the start of index of the new range
        const a_constraints_start: u32 = @intCast(scratch.only_in_a_static_dispatch_constraints.len());
        const b_constraints_start: u32 = @intCast(scratch.only_in_b_static_dispatch_constraints.len());
        const both_constraints_start: u32 = @intCast(scratch.in_both_static_dispatch_constraints.len());
        const a_indices_start: u32 = @intCast(scratch.a_static_dispatch_constraint_indices.len());
        const b_indices_start: u32 = @intCast(scratch.b_static_dispatch_constraint_indices.len());
        for (a_constraints, 0..) |_, i| {
            _ = try scratch.a_static_dispatch_constraint_indices.append(scratch.gpa, @intCast(i));
        }
        for (b_constraints, 0..) |_, i| {
            _ = try scratch.b_static_dispatch_constraint_indices.append(scratch.gpa, @intCast(i));
        }

        const a_indices = scratch.a_static_dispatch_constraint_indices.sliceRange(.{
            .start = @fromBackingInt(@intCast(a_indices_start)),
            .count = @intCast(a_constraints.len),
        });
        const b_indices = scratch.b_static_dispatch_constraint_indices.sliceRange(.{
            .start = @fromBackingInt(@intCast(b_indices_start)),
            .count = @intCast(b_constraints.len),
        });
        // Constraint lists are usually already in evidence order, so an
        // ordered pass costs one comparison per constraint where a sort
        // would compare each constraint's name text several times.
        const a_order = ConstraintOrder{ .unifier = self, .constraints = a_constraints };
        if (!std.sort.isSorted(u32, a_indices, a_order, ConstraintOrder.lessThan)) {
            std.mem.sort(u32, a_indices, a_order, ConstraintOrder.lessThan);
        }

        const b_order = ConstraintOrder{ .unifier = self, .constraints = b_constraints };
        if (!std.sort.isSorted(u32, b_indices, b_order, ConstraintOrder.lessThan)) {
            std.mem.sort(u32, b_indices, b_order, ConstraintOrder.lessThan);
        }

        var a_group_start: usize = 0;
        var b_group_start: usize = 0;
        while (a_group_start < a_indices.len and b_group_start < b_indices.len) {
            const a_name = a_constraints[a_indices[a_group_start]].fn_name;
            const b_name = b_constraints[b_indices[b_group_start]].fn_name;
            if (!a_name.eql(b_name)) {
                if (Ident.textLessThan(
                    self.getTypeIdentText(a_name),
                    self.getTypeIdentText(b_name),
                )) {
                    _ = try scratch.only_in_a_static_dispatch_constraints.append(
                        scratch.gpa,
                        a_constraints[a_indices[a_group_start]],
                    );
                    a_group_start += 1;
                    continue;
                } else {
                    _ = try scratch.only_in_b_static_dispatch_constraints.append(
                        scratch.gpa,
                        b_constraints[b_indices[b_group_start]],
                    );
                    b_group_start += 1;
                    continue;
                }
            }

            var a_group_end = a_group_start + 1;
            while (a_group_end < a_indices.len and
                a_name.eql(a_constraints[a_indices[a_group_end]].fn_name))
            {
                a_group_end += 1;
            }
            var b_group_end = b_group_start + 1;
            while (b_group_end < b_indices.len and
                b_name.eql(b_constraints[b_indices[b_group_end]].fn_name))
            {
                b_group_end += 1;
            }

            // A rank-1 method scheme has one fixed outer function shape. Its
            // quantified types may instantiate differently at each call, but
            // instantiation cannot change argument count or a known effect
            // mode. Reject this impossible conjunction before carrying it into
            // a scheme.
            var common_arity: ?u32 = null;
            var common_effectful: ?bool = null;
            for (a_indices[a_group_start..a_group_end]) |constraint_index| {
                if (self.staticDispatchCallableHead(a_constraints[constraint_index])) |head| {
                    if (common_arity) |expected| {
                        if (head.arity != expected) return error.TypeMismatch;
                    } else {
                        common_arity = head.arity;
                    }
                    if (head.effectful) |effectful| {
                        if (common_effectful) |expected| {
                            if (effectful != expected) return error.TypeMismatch;
                        } else {
                            common_effectful = effectful;
                        }
                    }
                }
            }
            for (b_indices[b_group_start..b_group_end]) |constraint_index| {
                if (self.staticDispatchCallableHead(b_constraints[constraint_index])) |head| {
                    if (common_arity) |expected| {
                        if (head.arity != expected) return error.TypeMismatch;
                    } else {
                        common_arity = head.arity;
                    }
                    if (head.effectful) |effectful| {
                        if (common_effectful) |expected| {
                            if (effectful != expected) return error.TypeMismatch;
                        } else {
                            common_effectful = effectful;
                        }
                    }
                }
            }

            var a_literal_end = a_group_start;
            while (a_literal_end < a_group_end and
                isFixedLiteralOrigin(a_constraints[a_indices[a_literal_end]].origin))
            {
                a_literal_end += 1;
            }
            var b_literal_end = b_group_start;
            while (b_literal_end < b_group_end and
                isFixedLiteralOrigin(b_constraints[b_indices[b_literal_end]].origin))
            {
                b_literal_end += 1;
            }

            const a_has_literal = a_literal_end > a_group_start;
            const b_has_literal = b_literal_end > b_group_start;
            if (a_has_literal or b_has_literal) {
                // A literal conversion has one callable type per literal kind,
                // so every same-name relation agrees with it. Retain one
                // metadata-bearing relation per literal kind, then validate
                // every callable against one representative. Independent
                // entries are subsumed by that relation; their function vars
                // remain unified with it.
                const representative = if (a_has_literal)
                    a_constraints[a_indices[a_group_start]]
                else
                    b_constraints[b_indices[b_group_start]];
                const retained_group_start: usize = @intCast(
                    scratch.only_in_a_static_dispatch_constraints.len(),
                );
                var a_literal = a_group_start;
                while (a_literal < a_literal_end) : (a_literal += 1) {
                    try self.retainFixedLiteralStaticDispatchConstraint(
                        retained_group_start,
                        a_constraints[a_indices[a_literal]],
                    );
                }
                var b_literal = b_group_start;
                while (b_literal < b_literal_end) : (b_literal += 1) {
                    try self.retainFixedLiteralStaticDispatchConstraint(
                        retained_group_start,
                        b_constraints[b_indices[b_literal]],
                    );
                }
                var a_index = if (a_has_literal) a_group_start + 1 else a_group_start;
                while (a_index < a_group_end) : (a_index += 1) {
                    _ = try scratch.in_both_static_dispatch_constraints.append(scratch.gpa, .{
                        .a = representative,
                        .b = a_constraints[a_indices[a_index]],
                    });
                }
                var b_index = if (a_has_literal) b_group_start else b_group_start + 1;
                while (b_index < b_group_end) : (b_index += 1) {
                    _ = try scratch.in_both_static_dispatch_constraints.append(scratch.gpa, .{
                        .a = representative,
                        .b = b_constraints[b_indices[b_index]],
                    });
                }
                for (a_indices[a_literal_end..a_group_end]) |constraint_index| {
                    try self.types_store.static_dispatch_relation_merges.append(self.types_store.gpa, .{
                        .dropped_fn_var = a_constraints[constraint_index].fn_var,
                        .retained_fn_var = representative.fn_var,
                    });
                }
                for (b_indices[b_literal_end..b_group_end]) |constraint_index| {
                    try self.types_store.static_dispatch_relation_merges.append(self.types_store.gpa, .{
                        .dropped_fn_var = b_constraints[constraint_index].fn_var,
                        .retained_fn_var = representative.fn_var,
                    });
                }
            } else {
                // Only independent relations: keep each side's requirements
                // separate so every use can instantiate the selected rank-1
                // method scheme at its own type.
                var a_index = a_group_start;
                while (a_index < a_group_end) : (a_index += 1) {
                    _ = try scratch.only_in_a_static_dispatch_constraints.append(
                        scratch.gpa,
                        a_constraints[a_indices[a_index]],
                    );
                }

                var b_index = b_group_start;
                while (b_index < b_group_end) : (b_index += 1) {
                    _ = try scratch.only_in_b_static_dispatch_constraints.append(
                        scratch.gpa,
                        b_constraints[b_indices[b_index]],
                    );
                }
            }

            a_group_start = a_group_end;
            b_group_start = b_group_end;
        }

        while (a_group_start < a_indices.len) : (a_group_start += 1) {
            _ = try scratch.only_in_a_static_dispatch_constraints.append(
                scratch.gpa,
                a_constraints[a_indices[a_group_start]],
            );
        }
        while (b_group_start < b_indices.len) : (b_group_start += 1) {
            _ = try scratch.only_in_b_static_dispatch_constraints.append(
                scratch.gpa,
                b_constraints[b_indices[b_group_start]],
            );
        }

        // Return the ranges
        return .{
            .only_in_a = scratch.only_in_a_static_dispatch_constraints.rangeToEnd(a_constraints_start),
            .only_in_b = scratch.only_in_b_static_dispatch_constraints.rangeToEnd(b_constraints_start),
            .in_both = scratch.in_both_static_dispatch_constraints.rangeToEnd(both_constraints_start),
            .a_order = .{ .start = a_indices_start, .len = @intCast(a_constraints.len) },
            .b_order = .{ .start = b_indices_start, .len = @intCast(b_constraints.len) },
        };
    }

    const StaticDispatchCallableHead = struct {
        arity: u32,
        /// Null is an effect-polymorphic callable.
        effectful: ?bool,
    };

    fn staticDispatchCallableHead(
        self: *const Self,
        constraint: StaticDispatchConstraint,
    ) ?StaticDispatchCallableHead {
        var callable_var = constraint.fn_var;
        var guard = types_mod.debug.IterationGuard.init("staticDispatchCallableHead");
        while (true) {
            guard.tick();
            const resolved = self.types_store.resolveVar(callable_var);
            switch (resolved.desc.content) {
                .alias => |alias| callable_var = self.types_store.getAliasBackingVar(alias),
                .structure => |flat_type| return switch (flat_type) {
                    .fn_pure => |func| .{ .arity = func.args.len(), .effectful = false },
                    .fn_effectful => |func| .{ .arity = func.args.len(), .effectful = true },
                    .fn_unbound => |func| .{ .arity = func.args.len(), .effectful = null },
                    .record,
                    .tuple,
                    .nominal_type,
                    .tag_union,
                    .empty_record,
                    .empty_tag_union,
                    => null,
                },
                .flex, .rigid, .field_presence, .err => return null,
            }
        }
    }
};

/// A number or string literal's conversion, whose callable type is the same
/// for every literal of its kind. Operators, interpolations, dot calls, and
/// instantiated where-clause requirements are independent uses of a rank-1
/// method scheme: an interpolation's callable mentions its parts' types.
fn isFixedLiteralOrigin(origin: StaticDispatchConstraint.Origin) bool {
    return switch (origin) {
        .from_literal => |literal| switch (literal) {
            .numeral, .quote => true,
            .interpolation => false,
        },
        .desugared_binop, .desugared_unaryop, .method_call, .where_clause => false,
    };
}

fn sameFixedLiteralClass(
    a: StaticDispatchConstraint.Origin,
    b: StaticDispatchConstraint.Origin,
) bool {
    const a_literal = a.literalKind() orelse return false;
    const b_literal = b.literalKind() orelse return false;
    return a_literal == b_literal;
}

fn mergeStaticDispatchConstraintMetadata(
    store: *types_mod.Store,
    other: StaticDispatchConstraint,
    retained: StaticDispatchConstraint,
) std.mem.Allocator.Error!StaticDispatchConstraint {
    var merged = retained;
    if (retained.origin.literalKind() == .numeral) {
        // Same-class numeral relations each carry their literal's facts.
        // Recorded facts are never mutated: copies of either constraint
        // share them, so a merge whose facts neither side already holds
        // records its own. Facts equal to the retained side's keep its row,
        // so the merged constraint stays equal to the retained one and the
        // receiver's list is kept whole.
        const other_info = store.constraintNumeralInfo(other).?;
        const retained_info = store.constraintNumeralInfo(retained).?;
        const merged_info = types_mod.NumeralInfo.merged(other_info, retained_info);
        if (!std.meta.eql(merged_info, retained_info)) {
            merged.extra = .ofNumeral(if (std.meta.eql(merged_info, other_info))
                other.numeralIdx()
            else
                try store.appendNumeralInfo(merged_info));
        }
    }

    // Provenance is excluded from constraint identity. Keep the retained
    // relation's metadata and fill any missing introducing site from the
    // equivalent relation being folded into it.
    if (merged.provenance.intro_expr == .none) {
        merged.provenance.intro_expr = other.provenance.intro_expr;
    }
    if (merged.origin.literalKind() == .interpolation and merged.interpolationIdx() == .none) {
        merged.extra = .ofInterpolation(other.interpolationIdx());
    }
    return merged;
}

/// A list of constraint that should apply to concrete type
pub const DeferredConstraintCheck = struct {
    var_: Var,
    constraints: StaticDispatchConstraint.SafeList.Range,
    /// The expression whose instantiation created this obligation. Ordinary
    /// definition-site constraints have no owner and report at their provenance.
    failure_expr: StaticDispatchConstraint.Provenance.OptExprIdx = .none,
    /// True when the constraint's method target resolved to an unchecked,
    /// unannotated local def and the checker re-deferred it for resolution at
    /// the enclosing binding group's generalization boundary. Such an entry is
    /// not "resolvable" for the literal-defaulting cascade even though its
    /// receiver is concrete—re-processing it before the target's group is
    /// checked would just re-defer it again.
    waiting_on_target_def: bool = false,
    /// True when the constraint's selection would repeat a same-target
    /// ancestor's state up to renaming, with variables its ancestor doesn't
    /// share. Selecting it now would decide on types still being inferred, so
    /// it waits for those variables. Such an entry is not "resolvable" for the
    /// literal-defaulting cascade even though its receiver is concrete.
    waiting_on_repeated_state: bool = false,
    /// The binding group whose checking created this obligation (for an
    /// instantiated scheme copy, the group that instantiated it), or null when
    /// it was created outside any group frame (REPL, expect bodies, module
    /// finalization). When the obligation's method target is an unchecked
    /// local def, this group's generalization boundary owns its resolution:
    /// only that frame records the target for checking, while nested frames
    /// leave the obligation waiting (Invariant D). The checker stamps this
    /// where an obligation enters the deferred queue.
    owner_group_index: ?u32 = null,
    /// For an obligation waiting on its target, the checker's waiting-context
    /// epoch when it was last re-deferred; while the epoch is unchanged the
    /// obligation would be re-deferred exactly as before.
    waiting_epoch: u32 = 0,
    /// Evidence from the last drain that put the entry back without relating
    /// any types. Either wait may start a skippable prefix of the queue.
    retained: union(enum) {
        none,
        unchanged_target,
        flex,
        plain_decision: PlainWait,
    } = .none,
    /// Set on an obligation waiting for the boundary of the definition that
    /// built the plain record or tag union it calls a method on.
    waiting_on_plain_decision: bool = false,
    /// Set on a requirement a row variable holds about a record or tag union
    /// in a formal parameter a call in progress has not yet related to its
    /// argument.
    waiting_on_call_argument: bool = false,
    /// The checker relation that queued this obligation; the problems its
    /// resolution records belong to that relation (`problem.RelationOwner`).
    relation_owner: problem_mod.RelationOwner = .none,
    /// The source region of `var_`, where the obligation's resolution reports
    /// and which the variables it instantiates take. A variable's region
    /// never changes, so the checker reads it once, where the obligation
    /// enters the deferred queue, and stamps it here.
    region: base.Region = base.Region.zero(),

    pub const SafeList = MkSafeList(@This());

    /// What a wait for a plain decision was read under.
    pub const PlainWait = struct {
        /// The watch generation (`types.Store.watchedClassGeneration`) of the
        /// types it was read from.
        generation: u64,
        /// How many watched tails had been quantified
        /// (`types.Store.watchedTailsQuantified`).
        tails_quantified: u64,
        /// The checker's bound on the ranks of undecided tails
        /// (`Check.plainDecisionBound`). The wait holds under any higher one.
        bound: u32,
    };
};

const MismatchHandling = union(enum) {
    propagate,
    ignore,
    set_flag: u32,
    record_then_propagate: RawTypePair,
    record_method_conflict: RawMethodConflict,
    /// A row's repeated label failed to relate to its other occurrence: the
    /// whole relation stops and reports the row.
    record_repeated_label_row: Var,
    /// A context argument of two applications of this body-local declaration
    /// failed to relate.
    record_local_context: types_mod.NominalDecl.Idx,
};

/// The merge of two classes into content one of them stored when the merge
/// was scheduled: `content`'s kind and payload, at `rank`.
const StoredMerge = struct {
    a: Var,
    b: Var,
    rank: Rank,
    content: types_mod.Descriptor.Row,
};

const SameAliasAfterArgs = struct {
    /// The merge into `b`'s alias, which runs once the backings are related.
    merge: StoredMerge,
    a_backing_var: Var,
    b_backing_var: Var,
    did_arg_error_flag: u32,
};

/// The two classes a merge relates and the rank it merges them at.
const MergePair = struct {
    a: Var,
    b: Var,
    rank: Rank,

    fn of(vars: *const ResolvedVarDescs) MergePair {
        return .{ .a = vars.a.var_, .b = vars.b.var_, .rank = Rank.min(vars.a.desc.rank, vars.b.desc.rank) };
    }
};

const SharedFieldsAfterChildren = struct {
    pair: MergePair,
    shared_fields_range: TwoRecordFieldsSafeList.Range,
    mb_a_extended_fields: ?RecordFieldSafeList.Range,
    mb_b_extended_fields: ?RecordFieldSafeList.Range,
    ext: Var,
    did_field_error_flag: u32,
};

/// The tags only one side of a both-extending tag relation holds, each side's
/// in name order (`Unifier.PartitionedRow`).
const BothExtendedTags = struct {
    only_in_a: Tag.SafeList.Range,
    only_in_b: Tag.SafeList.Range,
};

const SharedTagsAfterChildren = struct {
    pair: MergePair,
    shared_tags_range: TwoTags.SafeList.Range,
    both_extended: ?BothExtendedTags,
    ext: Var,
    /// Into scratch.marked_tag_copies
    marked_copies_start: u32,
    marked_copies_end: u32,
};

/// A row part that keeps its own entry for the pattern-only tag `name` while
/// a relation copies that tag into its merged row.
const MarkedTagCopy = struct {
    part: Var,
    name: Ident.Idx,
};

const WorkFrame = union(enum) {
    mismatch_handler: MismatchHandling,
    root_pair: struct {
        a: Var,
        b: Var,
        relation: RootRelation,
    },
    guarded_pair: struct {
        a: Var,
        b: Var,
    },
    guard_handler: struct {
        visited_vars_len: u32,
        saved_unresolved_a: ?Var,
        saved_unresolved_b: ?Var,
    },
    /// Restores the enclosing record pair once a record relation's scheduled
    /// children have drained. Pushed before those children so it pops after them.
    restore_enclosing_records: ?[2]Var,
    /// The checked representatives of two classes to relate and their
    /// descriptors, decoded when the frame runs: it runs right after it is
    /// pushed, so nothing has changed them, and the frame need not carry the
    /// decoded descriptors.
    unify_vars: struct {
        a: Var,
        a_desc: types_mod.DescStoreIdx,
        b: Var,
        b_desc: types_mod.DescStoreIdx,
    },
    merge: struct {
        vars: ResolvedVarDescs,
        content: Content,
    },
    merge_stored: StoredMerge,
    same_alias_after_args: SameAliasAfterArgs,
    shared_fields_after_children: SharedFieldsAfterChildren,
    shared_tags_after_children: SharedTagsAfterChildren,

    pub const SafeList = MkSafeList(@This());

    const FrameTag = std.meta.Tag(WorkFrame);

    fn Payload(comptime tag: FrameTag) type {
        return @FieldType(WorkFrame, @tagName(tag));
    }
};

/// Public helper function for tests
pub fn partitionRow(
    comptime kind: RowKind,
    ident_store: *const Ident.Store,
    self_module_identity: base.ModuleIdentity.Idx,
    types_store: *types_mod.Store,
    scratch: *Scratch,
    occurs_scratch: *occurs.Scratch,
    a_range: kind.Entry().SafeList.Range,
    b_range: kind.Entry().SafeList.Range,
) std.mem.Allocator.Error!Unifier.PartitionedRow(kind) {
    var unifier = Unifier.init(ident_store, self_module_identity, types_store, scratch, occurs_scratch, .construction, .ordinary, .none);
    return try unifier.partitionRow(kind, scratch, a_range, b_range);
}

const TwoRecordFields = struct {
    a: RecordField,
    b: RecordField,
    next_presence: ?RecordFieldPresence = null,
};
const TwoRecordFieldsSafeList = MkSafeList(TwoRecordFields);

/// The two row families the unifier gathers, partitions, and merges with the
/// same helpers: record fields and tag-union tags. A helper generic over the
/// family takes the kind at comptime and reaches the family's types, type
/// store list, and scratch lists through these accessors.
const RowKind = enum {
    record,
    tag_union,

    /// The row content: a range of entries in the type store plus an extension.
    fn Row(comptime kind: RowKind) type {
        return switch (kind) {
            .record => types_mod.Record,
            .tag_union => TagUnion,
        };
    }

    /// One named entry of a row.
    fn Entry(comptime kind: RowKind) type {
        return switch (kind) {
            .record => RecordField,
            .tag_union => Tag,
        };
    }

    /// What an entry carries besides its name.
    fn Payload(comptime kind: RowKind) type {
        return switch (kind) {
            .record => RecordField.Presence,
            .tag_union => Var.SafeList.Range,
        };
    }

    /// Same-named entries from the two operand rows.
    fn Two(comptime kind: RowKind) type {
        return switch (kind) {
            .record => TwoRecordFields,
            .tag_union => TwoTags,
        };
    }

    /// The entry field holding the payload.
    fn payloadField(comptime kind: RowKind) std.meta.FieldEnum(kind.Entry()) {
        return switch (kind) {
            .record => .presence,
            .tag_union => .args,
        };
    }

    /// The name of the row field holding its entries, which also suffixes the
    /// family's scratch lists (`gathered_fields` / `gathered_tags`, ...).
    fn suffix(comptime kind: RowKind) []const u8 {
        return switch (kind) {
            .record => "fields",
            .tag_union => "tags",
        };
    }

    fn payloadOf(comptime kind: RowKind, e: kind.Entry()) kind.Payload() {
        return @field(e, @tagName(kind.payloadField()));
    }

    fn row(comptime kind: RowKind, entries: kind.Entry().SafeMultiList.Range, ext: Var) kind.Row() {
        return switch (kind) {
            .record => .{ .fields = entries, .ext = ext },
            .tag_union => .{ .tags = entries, .ext = ext },
        };
    }

    fn entriesOf(comptime kind: RowKind, r: kind.Row()) kind.Entry().SafeMultiList.Range {
        return @field(r, kind.suffix());
    }

    /// The row of this kind that `flat_type` carries, if it is one.
    fn rowOf(comptime kind: RowKind, flat_type: FlatType) ?kind.Row() {
        return switch (flat_type) {
            .record => |record| if (kind == .record) record else null,
            .tag_union => |tag_union| if (kind == .tag_union) tag_union else null,
            .tuple,
            .nominal_type,
            .fn_pure,
            .fn_effectful,
            .fn_unbound,
            .empty_record,
            .empty_tag_union,
            => null,
        };
    }

    fn content(comptime kind: RowKind, r: kind.Row()) Content {
        return Content{ .structure = @unionInit(FlatType, @tagName(kind), r) };
    }

    /// The type store's list of this family's entries.
    fn storeEntries(comptime kind: RowKind, store: *types_mod.Store) *kind.Entry().SafeMultiList {
        return switch (kind) {
            .record => &store.record_fields,
            .tag_union => &store.tags,
        };
    }

    fn appendToStore(comptime kind: RowKind, store: *types_mod.Store, entries: []const kind.Entry()) std.mem.Allocator.Error!kind.Entry().SafeMultiList.Range {
        return switch (kind) {
            .record => store.appendRecordFields(entries),
            .tag_union => store.appendTags(entries),
        };
    }
};

/// The disjoint runs of each row `growMemberRow` is growing, in chain order
/// and keyed by the first.
fn GrowingRows(comptime kind: RowKind) type {
    const Range = kind.Entry().SafeMultiList.Range;
    return std.AutoHashMapUnmanaged(Range, std.ArrayList(Range));
}

/// The parts of one row's extension chain and the entries each holds.
fn GrowthPath(comptime kind: RowKind) type {
    return std.ArrayList(struct { part: Var, entries: kind.Entry().SafeMultiList.Range });
}

/// The shortest requirement list `joinConstraints` remembers.
const min_summarized_constraints = 16;

/// What the unifier remembers of a requirement list, by the list's start in
/// the store: how many requirements it summarized, and each same-name group
/// among them.
const ConstraintListSummary = struct {
    count: u32,
    groups: std.AutoArrayHashMapUnmanaged(Ident.Idx, ConstraintGroupSummary) = .empty,
};

/// One same-name group of a requirement list.
const ConstraintGroupSummary = struct {
    members: u32 = 0,
    /// Where in the list the group's first literal conversion is.
    literal: ?u32 = null,
    /// The arity and effect mode of the group's callables whose heads were
    /// known when they were noted.
    arity: ?u32 = null,
    effectful: ?bool = null,
    /// Whether two of those heads disagreed.
    conflict: bool = false,

    /// Count `constraint`, the list's requirement at `position`.
    fn add(self: *ConstraintGroupSummary, constraint: StaticDispatchConstraint, position: u32) void {
        self.members += 1;
        if (self.literal == null and isFixedLiteralOrigin(constraint.origin)) self.literal = position;
    }

    /// Note a member's callable head. False when it disagrees with the heads
    /// already noted, or two of those disagreed.
    fn noteHead(self: *ConstraintGroupSummary, mb_head: ?Unifier.StaticDispatchCallableHead) bool {
        if (self.conflict) return false;
        const head = mb_head orelse return true;
        if (self.arity) |arity| {
            if (arity != head.arity) return false;
        } else self.arity = head.arity;
        const effectful = head.effectful orelse return true;
        if (self.effectful) |known| {
            if (known != effectful) return false;
        } else self.effectful = effectful;
        return true;
    }
};

/// Whether folding the literal conversion `joining` into `retained`, as
/// `mergeStaticDispatchConstraintMetadata` does, leaves `retained` as it is.
fn literalConversionAbsorbs(store: *const types_mod.Store, retained: StaticDispatchConstraint, joining: StaticDispatchConstraint) bool {
    if (!sameFixedLiteralClass(retained.origin, joining.origin)) return false;
    if (retained.origin.literalKind() == .numeral) {
        const retained_info = store.constraintNumeralInfo(retained).?;
        const merged = types_mod.NumeralInfo.merged(store.constraintNumeralInfo(joining).?, retained_info);
        if (!std.meta.eql(merged, retained_info)) return false;
    }
    if (retained.provenance.intro_expr == .none and joining.provenance.intro_expr != .none) return false;
    return retained.interpolationIdx() != .none or joining.interpolationIdx() == .none;
}

/// An entry that reappears further along its row's extension chain.
fn ChainDuplicate(comptime kind: RowKind) type {
    return struct {
        first: kind.Payload(),
        repeated: kind.Payload(),
    };
}

/// A tag a unification refused to add to a bounded annotation extension, and
/// that extension.
pub const BoundedRowViolation = struct {
    tag: Ident.Idx,
    ext: Var,
};

/// An unordered pair of resolved type descriptors.
const VisitedPairKey = struct { low: u32, high: u32 };

/// A function made pure whose own dependencies are still being demanded.
const PureDemand = struct {
    var_: Var,
    func: Func,
    next: u32 = 0,
};

/// A type variable a unification created, and the rank it was created at.
/// The same unification can lower the variable, or merge it into an older
/// class, while its children stay at the rank it was created at, so the
/// generalization of that rank is the one that has to visit it (design.md
/// "Def Checking Order").
pub const FreshVar = struct {
    var_: Var,
    rank: Rank,

    pub const SafeList = collections.SafeList(FreshVar);
};

/// The contents of a reported mismatch's root operands before poisoning.
pub const RejectedRoots = struct {
    expected: Content,
    actual: Content,
};

/// A reusable memory arena used across unification calls to avoid per-call allocations.
///
/// `Scratch` owns several typed scratch arrays, each designed to hold a specific type of
/// temporary data needed during unification. These include:
///
/// * `fresh_vars`: type variables created during a unification pass
/// * For records
///   * `gathered_fields`: accumulated record fields from recursive extensions
///   * `only_in_a_fields`, `only_in_b_fields`: disjoint fields after `partitionRow`
///   * `in_both_fields`: shared fields with matching names
/// * For tag unions
///   * `gathered_tags`: accumulated tags from recursive extensions
///   * `only_in_a_tags`, `only_in_b_tags`: disjoint tags after `partitionRow`
///   * `in_both_tags`: shared tags with matching names
/// * For occurs:
///   * `occurs_scratch`: Scratch data need by occurs
/// * For errors:
///   * `err`: Data about the error thrown
///
/// `Scratch` should be initialized once and reused for many unification runs.
/// Each call to `unify` will reset the scratch buffer at the start.
///
/// Note that while the types store uses MultiLists for record fields & tags, this
/// struct uses regular safe list. There are several reasons for this:
/// 1. We have to sort tags/fields during unification, and MultiList doesn't
///    have a great way to do this
/// 2. These allocations are freed after this stage of compilation completes, so
///    while SafeLists waste some space compared to MultiList, the cost isn't too
///    high
///
/// NOTE: Record fields and tags are merged in sorted order during gathering
/// (via mergeSortedExtension). A tag union's own tags are always stored in
/// name order, but unification can create records whose own fields are not,
/// so partitionRow still confirms the order before partitioning.
pub const Scratch = struct {
    const Self = @This();

    // a scratch allocator.
    gpa: std.mem.Allocator,

    // used by caller of unify
    fresh_vars: FreshVar.SafeList,

    /// Linear, merge-local union of directed effect formulas.
    effect_dependency_seen: collections.DenseMap(Var, void),
    effect_dependencies: std.ArrayListUnmanaged(Var) = .empty,
    /// Functions made pure whose own dependencies a pure demand is still
    /// visiting.
    pure_demands: std.ArrayListUnmanaged(PureDemand) = .empty,

    // explicit unification work stack
    unify_work_stack: WorkFrame.SafeList,
    mismatch_flags: MkSafeList(bool),
    mismatch_evidence: RawMismatchEvidence,
    /// The empty tag unions that refused a tag in the frame being processed.
    frame_refused_tag_tails: RefusedTagTails,

    // records - used internal by unification
    member_indices: std.AutoHashMapUnmanaged(RecordField.SafeMultiList.Range, collections.DenseMapUnmanaged(u29, u32)) = .empty,
    growing_fields: GrowingRows(.record) = .empty,
    growing_tags: GrowingRows(.tag_union) = .empty,
    growth_path_fields: GrowthPath(.record) = .empty,
    growth_path_tags: GrowthPath(.tag_union) = .empty,
    gathered_fields: RecordFieldSafeList,
    only_in_a_fields: RecordFieldSafeList,
    only_in_b_fields: RecordFieldSafeList,
    in_both_fields: TwoRecordFieldsSafeList,
    /// The merged row a record relation builds before storing it.
    merged_fields: RecordFieldSafeList,
    /// Successful width-absorption facts consumed by the checker before the
    /// next unification call resets this scratch store.
    absorbed_record_defaults: AbsorbedRecordDefault.SafeList,

    /// A label repeated along one row's extension chain names one field or
    /// tag (design.md "Row Union Normalization"). Gathering keeps the first
    /// occurrence; these pairs relate each repeated occurrence to it.
    chain_duplicate_fields: std.ArrayListUnmanaged(ChainDuplicate(.record)),
    chain_duplicate_tags: std.ArrayListUnmanaged(ChainDuplicate(.tag_union)),
    /// Pattern-only tags a tag-union relation is about to copy into its merged
    /// row while the part holding each keeps its own entry. The relation's
    /// merge journals them (`Store.pattern_only_tag_copies`).
    marked_tag_copies: std.ArrayListUnmanaged(MarkedTagCopy),

    // records - used internal by unification
    gathered_tags: TagSafeList,
    /// The bounded extension and the tag the current unify call refused to add
    /// to it, when a refusal caused its mismatch.
    bounded_row_violation: ?BoundedRowViolation,
    /// The first refusal of a use's record to become more than its binding
    /// built (design.md "Uncommitted Record Tails").
    record_tail_refusal: ?problem_mod.RecordTailRefusal,
    /// The first row variable whose kind refused the type it was related to.
    row_kind_refusal: ?RowKindRefusal,
    /// The root operands' contents, read through aliases just before the
    /// reported mismatch of the current unify call poisoned them.
    rejected_roots: ?RejectedRoots,
    only_in_a_tags: TagSafeList,
    only_in_b_tags: TagSafeList,
    in_both_tags: TwoTagsSafeList,
    /// The merged row a tag-union relation builds before storing it.
    merged_tags: TagSafeList,

    // constraints
    deferred_constraints: DeferredConstraintCheck.SafeList,
    /// For each type this unification determined that was a deferred
    /// literal's (`Flex.literal`), the variable a conversion constraint on
    /// the literal would have been deferred on. The literal can now be
    /// decided.
    determined_literals: VarSafeList,

    /// The parts of one merged composite while `keptParts` gathers them.
    kept_parts: std.ArrayList(Var) = .empty,
    constraint_list_summaries: std.AutoHashMapUnmanaged(u32, ConstraintListSummary) = .empty,
    /// How many requirements relating two requirement lists read.
    test_constraint_reads: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},
    only_in_a_static_dispatch_constraints: StaticDispatchConstraint.SafeList,
    only_in_b_static_dispatch_constraints: StaticDispatchConstraint.SafeList,
    in_both_static_dispatch_constraints: TwoStaticDispatchConstraints.SafeList,
    a_static_dispatch_constraint_indices: MkSafeList(u32),
    b_static_dispatch_constraint_indices: MkSafeList(u32),

    // occurs
    occurs_scratch: occurs.Scratch,

    // Vars currently being unified (recursion guard for self-referential types)
    visited_vars: VarSafeList,
    /// `visited_vars` pairs indexed by their resolved descriptor pair, valid
    /// while the type store's `slot_generation` equals `visited_index_generation`
    /// and covering the first `visited_index_pairs` pairs.
    visited_index: std.AutoHashMapUnmanaged(VisitedPairKey, u32) = .empty,
    visited_index_generation: u64 = 0,
    visited_index_pairs: usize = 0,

    // Reusable formal->actual substitution map for the nominal-vs-structural
    // lift's declaration-backed opening operation.
    open_var_map: collections.EpochMap(types_mod.Var, types_mod.Var),

    // Memo of declaration openings performed during the CURRENT unify call:
    // one instantiated backing per (declaration, resolved arg roots). Without
    // this, a cyclic anonymous structure unifying with a recursive nominal
    // never converges—every lift would mint a fresh backing whose interior
    // recursive application is a new var, so the in-progress pair guard never
    // sees a repeat. Reusing the first opening restores the fixed graph the
    // guard needs. Reset per unify call; probes bracket whole unify calls, so a
    // discarded probe never leaves a memo entry dangling.
    opened_nominals: std.ArrayListUnmanaged(OpenedNominalMemo),

    /// The nominal application each opening of this unify call was made for,
    /// with the variables the opening minted (`repeatedLabelRow`).
    opened_applications: std.ArrayListUnmanaged(OpenedApplication),
    opened_nominal_args: VarSafeList,
    // Whether each entry of `opened_nominals` may outlive this unify call:
    // an opening whose minted vars are all structure carries no variable
    // state of its own, so later calls in the same generalization scope can
    // unify against the same backing instead of minting another copy.
    opened_nominal_persistable: std.ArrayListUnmanaged(bool),

    // Memo of persistable openings across unify calls, one per (declaration,
    // resolved arg roots at recording time), indexed for constant-time
    // lookup. Entries are recorded only from non-speculative calls that
    // unified, so no entry names a rolled-back var. `Check` clears the memo
    // at every generalization boundary: vars minted inside a scope must not
    // be reached from a later scope through the memo once they generalize.
    persistent_openings: std.ArrayListUnmanaged(OpenedNominalMemo),
    persistent_opening_args: VarSafeList,
    persistent_opening_index: std.HashMapUnmanaged(u32, void, PersistentOpeningContext, std.hash_map.default_max_load_percentage),

    // Constraint function vars currently being unified (separate from visited_vars to match legacy mark behavior)
    constraint_visited_vars: VarSafeList,

    /// A nominal application whose backing the current unify call opened, and the
    /// variables the opening minted.
    const OpenedApplication = struct {
        minted_start: u32,
        minted_end: u32,
        application: Var,
    };

    pub const OpenedNominalMemo = struct {
        decl: types_mod.NominalDecl.Idx,
        args: VarSafeList.Range,
        opened: types_mod.Var,
    };

    /// One persistent-opening lookup: a declaration and its resolved arg roots.
    pub const PersistentOpeningKey = struct {
        decl: types_mod.NominalDecl.Idx,
        args: []const types_mod.Var,
    };

    fn hashPersistentOpeningKey(key: PersistentOpeningKey) u64 {
        var hasher = std.hash.Wyhash.init(0);
        std.hash.autoHash(&hasher, key.decl);
        for (key.args) |arg| std.hash.autoHash(&hasher, arg);
        return hasher.final();
    }

    fn persistentOpeningKey(self: *const Scratch, entry_index: u32) PersistentOpeningKey {
        const entry = self.persistent_openings.items[entry_index];
        return .{ .decl = entry.decl, .args = self.persistent_opening_args.sliceRange(entry.args) };
    }

    fn persistentOpeningKeysEql(lhs: PersistentOpeningKey, rhs: PersistentOpeningKey) bool {
        if (lhs.decl != rhs.decl) return false;
        if (lhs.args.len != rhs.args.len) return false;
        for (lhs.args, rhs.args) |lhs_arg, rhs_arg| {
            if (lhs_arg != rhs_arg) return false;
        }
        return true;
    }

    pub const PersistentOpeningContext = struct {
        scratch: *const Scratch,

        pub fn hash(self: PersistentOpeningContext, entry_index: u32) u64 {
            return hashPersistentOpeningKey(self.scratch.persistentOpeningKey(entry_index));
        }

        pub fn eql(self: PersistentOpeningContext, lhs: u32, rhs: u32) bool {
            return persistentOpeningKeysEql(self.scratch.persistentOpeningKey(lhs), self.scratch.persistentOpeningKey(rhs));
        }
    };

    pub const PersistentOpeningKeyContext = struct {
        scratch: *const Scratch,

        pub fn hash(_: PersistentOpeningKeyContext, key: PersistentOpeningKey) u64 {
            return hashPersistentOpeningKey(key);
        }

        pub fn eql(self: PersistentOpeningKeyContext, key: PersistentOpeningKey, entry_index: u32) bool {
            return persistentOpeningKeysEql(key, self.scratch.persistentOpeningKey(entry_index));
        }
    };

    /// The persistent opening recorded for a declaration at these resolved
    /// argument roots, if any.
    pub fn persistentOpening(self: *const Scratch, key: PersistentOpeningKey) ?types_mod.Var {
        const entry_index = self.persistent_opening_index.getKeyAdapted(key, PersistentOpeningKeyContext{ .scratch = self }) orelse return null;
        return self.persistent_openings.items[entry_index].opened;
    }

    /// Record a persistable opening from the current call.
    fn recordPersistentOpening(self: *Scratch, memo: OpenedNominalMemo) std.mem.Allocator.Error!void {
        const key: PersistentOpeningKey = .{ .decl = memo.decl, .args = self.opened_nominal_args.sliceRange(memo.args) };
        if (self.persistent_opening_index.getKeyAdapted(key, PersistentOpeningKeyContext{ .scratch = self }) != null) return;
        const start: u32 = @intCast(self.persistent_opening_args.len());
        for (key.args) |arg| {
            _ = try self.persistent_opening_args.append(self.gpa, arg);
        }
        errdefer self.persistent_opening_args.shrinkRetainingCapacity(start);
        const entry_index: u32 = @intCast(self.persistent_openings.items.len);
        try self.persistent_openings.append(self.gpa, .{
            .decl = memo.decl,
            .args = .{ .start = @fromBackingInt(@intCast(start)), .count = @intCast(key.args.len) },
            .opened = memo.opened,
        });
        errdefer _ = self.persistent_openings.pop();
        try self.persistent_opening_index.putNoClobberContext(self.gpa, entry_index, {}, PersistentOpeningContext{ .scratch = self });
    }

    /// Move this call's persistable openings into the cross-call memo.
    pub fn persistOpenings(self: *Scratch) std.mem.Allocator.Error!void {
        for (self.opened_nominals.items, self.opened_nominal_persistable.items) |memo, persistable| {
            if (persistable) try self.recordPersistentOpening(memo);
        }
    }

    /// Forget every cross-call opening; the vars they name may generalize.
    pub fn clearPersistentOpenings(self: *Scratch) void {
        self.persistent_opening_index.clearRetainingCapacity();
        self.persistent_openings.clearRetainingCapacity();
        self.persistent_opening_args.clearRetainingCapacity();
    }

    /// Init scratch
    pub fn init(gpa: std.mem.Allocator) std.mem.Allocator.Error!Self {
        // Initial capacities are conservative estimates. Lists grow dynamically as needed.
        // These values handle common cases without reallocation:
        // - fresh_vars: 8 - most unifications create few fresh variables
        // - fields/tags: 32 - typical records/unions have fewer than 32 members
        // Future optimization: profile real codebases to tune these values.
        return .{
            .gpa = gpa,
            .fresh_vars = try FreshVar.SafeList.initCapacity(gpa, 8),
            .determined_literals = try VarSafeList.initCapacity(gpa, 2),
            .effect_dependency_seen = collections.DenseMap(Var, void).init(gpa),
            .unify_work_stack = try WorkFrame.SafeList.initCapacity(gpa, 32),
            .mismatch_flags = try MkSafeList(bool).initCapacity(gpa, 8),
            .mismatch_evidence = .{},
            .frame_refused_tag_tails = .{},
            .gathered_fields = try RecordFieldSafeList.initCapacity(gpa, 32),
            .only_in_a_fields = try RecordFieldSafeList.initCapacity(gpa, 32),
            .only_in_b_fields = try RecordFieldSafeList.initCapacity(gpa, 32),
            .in_both_fields = try TwoRecordFieldsSafeList.initCapacity(gpa, 32),
            .merged_fields = try RecordFieldSafeList.initCapacity(gpa, 32),
            .absorbed_record_defaults = try AbsorbedRecordDefault.SafeList.initCapacity(gpa, 4),
            .gathered_tags = try TagSafeList.initCapacity(gpa, 32),
            .bounded_row_violation = null,
            .record_tail_refusal = null,
            .row_kind_refusal = null,
            .rejected_roots = null,
            .only_in_a_tags = try TagSafeList.initCapacity(gpa, 32),
            .only_in_b_tags = try TagSafeList.initCapacity(gpa, 32),
            .in_both_tags = try TwoTagsSafeList.initCapacity(gpa, 32),
            .merged_tags = try TagSafeList.initCapacity(gpa, 32),
            .deferred_constraints = try DeferredConstraintCheck.SafeList.initCapacity(gpa, 32),
            .only_in_a_static_dispatch_constraints = try StaticDispatchConstraint.SafeList.initCapacity(gpa, 32),
            .only_in_b_static_dispatch_constraints = try StaticDispatchConstraint.SafeList.initCapacity(gpa, 32),
            .in_both_static_dispatch_constraints = try TwoStaticDispatchConstraints.SafeList.initCapacity(gpa, 32),
            .a_static_dispatch_constraint_indices = try MkSafeList(u32).initCapacity(gpa, 32),
            .b_static_dispatch_constraint_indices = try MkSafeList(u32).initCapacity(gpa, 32),
            .occurs_scratch = try occurs.Scratch.init(gpa),
            .visited_vars = try VarSafeList.initCapacity(gpa, 16),
            .open_var_map = collections.EpochMap(types_mod.Var, types_mod.Var).init(gpa),
            .opened_nominals = .empty,
            .opened_applications = .empty,
            .opened_nominal_persistable = .empty,
            .chain_duplicate_fields = .empty,
            .chain_duplicate_tags = .empty,
            .marked_tag_copies = .empty,
            .persistent_openings = .empty,
            .persistent_opening_args = try VarSafeList.initCapacity(gpa, 8),
            .persistent_opening_index = .empty,
            .opened_nominal_args = try VarSafeList.initCapacity(gpa, 8),
            .constraint_visited_vars = try VarSafeList.initCapacity(gpa, 16),
        };
    }

    /// Deinit scratch
    pub fn deinit(self: *Self) void {
        var indices = self.member_indices.valueIterator();
        while (indices.next()) |index| index.deinit(self.gpa);
        self.member_indices.deinit(self.gpa);
        inline for (.{ &self.growing_fields, &self.growing_tags }) |growing| {
            var runs = growing.valueIterator();
            while (runs.next()) |list| list.deinit(self.gpa);
            growing.deinit(self.gpa);
        }
        self.growth_path_fields.deinit(self.gpa);
        self.growth_path_tags.deinit(self.gpa);
        self.fresh_vars.deinit(self.gpa);
        self.determined_literals.deinit(self.gpa);
        self.kept_parts.deinit(self.gpa);
        self.effect_dependency_seen.deinit();
        self.effect_dependencies.deinit(self.gpa);
        self.pure_demands.deinit(self.gpa);
        self.unify_work_stack.deinit(self.gpa);
        self.mismatch_flags.deinit(self.gpa);
        var summaries = self.constraint_list_summaries.valueIterator();
        while (summaries.next()) |summary| summary.groups.deinit(self.gpa);
        self.constraint_list_summaries.deinit(self.gpa);
        self.gathered_fields.deinit(self.gpa);
        self.only_in_a_fields.deinit(self.gpa);
        self.only_in_b_fields.deinit(self.gpa);
        self.in_both_fields.deinit(self.gpa);
        self.merged_fields.deinit(self.gpa);
        self.absorbed_record_defaults.deinit(self.gpa);
        self.gathered_tags.deinit(self.gpa);
        self.only_in_a_tags.deinit(self.gpa);
        self.only_in_b_tags.deinit(self.gpa);
        self.in_both_tags.deinit(self.gpa);
        self.merged_tags.deinit(self.gpa);
        self.deferred_constraints.deinit(self.gpa);
        self.only_in_a_static_dispatch_constraints.deinit(self.gpa);
        self.only_in_b_static_dispatch_constraints.deinit(self.gpa);
        self.in_both_static_dispatch_constraints.deinit(self.gpa);
        self.a_static_dispatch_constraint_indices.deinit(self.gpa);
        self.b_static_dispatch_constraint_indices.deinit(self.gpa);
        self.occurs_scratch.deinit();
        self.visited_vars.deinit(self.gpa);
        self.visited_index.deinit(self.gpa);
        self.constraint_visited_vars.deinit(self.gpa);
        self.open_var_map.deinit();
        self.opened_nominals.deinit(self.gpa);
        self.opened_applications.deinit(self.gpa);
        self.opened_nominal_args.deinit(self.gpa);
        self.chain_duplicate_fields.deinit(self.gpa);
        self.chain_duplicate_tags.deinit(self.gpa);
        self.marked_tag_copies.deinit(self.gpa);
        self.opened_nominal_persistable.deinit(self.gpa);
        self.persistent_opening_index.deinit(self.gpa);
        self.persistent_openings.deinit(self.gpa);
        self.persistent_opening_args.deinit(self.gpa);
    }

    /// The row whose own repeated label stopped the last relation, when one
    /// did (design.md "Row Union Normalization"). A row the relation minted by
    /// opening a nominal application's backing belongs to that application,
    /// which is returned instead: every later relation of the application
    /// opens a row of its own that repeats the label.
    pub fn repeatedLabelRow(self: *const Scratch) ?Var {
        var row = self.mismatch_evidence.repeated_label_row orelse return null;
        // An opening's application can only be minted by an earlier opening.
        var index = self.opened_applications.items.len;
        while (index > 0) {
            index -= 1;
            const opening = self.opened_applications.items[index];
            const raw: u32 = @backingInt(row);
            if (raw >= opening.minted_start and raw < opening.minted_end) row = opening.application;
        }
        return row;
    }

    /// Reset the scratch arrays, retaining the allocated memory
    pub fn reset(self: *Scratch) void {
        self.unify_work_stack.clearRetainingCapacity();
        self.mismatch_flags.clearRetainingCapacity();
        self.mismatch_evidence = .{};
        self.frame_refused_tag_tails = .{};
        self.gathered_fields.clearRetainingCapacity();
        self.only_in_a_fields.clearRetainingCapacity();
        self.only_in_b_fields.clearRetainingCapacity();
        self.in_both_fields.clearRetainingCapacity();
        self.merged_fields.clearRetainingCapacity();
        self.absorbed_record_defaults.clearRetainingCapacity();
        self.gathered_tags.clearRetainingCapacity();
        self.bounded_row_violation = null;
        self.record_tail_refusal = null;
        self.row_kind_refusal = null;
        self.rejected_roots = null;
        self.only_in_a_tags.clearRetainingCapacity();
        self.only_in_b_tags.clearRetainingCapacity();
        self.in_both_tags.clearRetainingCapacity();
        self.merged_tags.clearRetainingCapacity();
        self.deferred_constraints.clearRetainingCapacity();
        self.determined_literals.clearRetainingCapacity();
        self.only_in_a_static_dispatch_constraints.clearRetainingCapacity();
        self.only_in_b_static_dispatch_constraints.clearRetainingCapacity();
        self.in_both_static_dispatch_constraints.clearRetainingCapacity();
        self.a_static_dispatch_constraint_indices.clearRetainingCapacity();
        self.b_static_dispatch_constraint_indices.clearRetainingCapacity();
        self.fresh_vars.clearRetainingCapacity();
        self.occurs_scratch.reset();
        self.visited_vars.clearRetainingCapacity();
        // Clearing a hash map rewrites its whole metadata array, so an empty
        // index is left alone rather than paying for its retained capacity.
        if (self.visited_index.count() != 0) self.visited_index.clearRetainingCapacity();
        self.visited_index_pairs = 0;
        self.constraint_visited_vars.clearRetainingCapacity();
        self.opened_nominals.clearRetainingCapacity();
        self.opened_applications.clearRetainingCapacity();
        self.opened_nominal_args.clearRetainingCapacity();
        self.opened_nominal_persistable.clearRetainingCapacity();
        self.chain_duplicate_fields.clearRetainingCapacity();
        self.chain_duplicate_tags.clearRetainingCapacity();
        self.marked_tag_copies.clearRetainingCapacity();
    }

    // helpers //

    /// Names and offsets in a stored range never change while checking. Do
    /// not remember ranges appended in probes, whose offsets can be reused.
    fn recordMemberIndex(self: *Self, store: *types_mod.Store, range: RecordField.SafeMultiList.Range, name: Ident.Idx) std.mem.Allocator.Error!?usize {
        const names = store.getRecordFieldsSlice(range).items(.name);
        if (names.len <= 8 or store.probeOpen()) {
            for (names, 0..) |n, i| if (n.eql(name)) return i;
            return null;
        }
        const slot = try self.member_indices.getOrPut(self.gpa, range);
        if (!slot.found_existing) {
            slot.value_ptr.* = .empty;
            for (names, 0..) |n, i| {
                const place = try slot.value_ptr.getOrPut(self.gpa, n.idx);
                if (!place.found_existing) place.value_ptr.* = @intCast(i);
            }
        }
        return @as(usize, slot.value_ptr.get(name.idx) orelse return null);
    }

    /// One of the kind's scratch lists, named by prefix: `gathered_`,
    /// `only_in_a_`, `only_in_b_`, `in_both_`, or `chain_duplicate_`.
    fn rowList(self: *Self, comptime kind: RowKind, comptime prefix: []const u8) *@FieldType(Self, prefix ++ kind.suffix()) {
        return &@field(self, prefix ++ kind.suffix());
    }

    /// Given a multi list of row entries and a range, copy from the multi list
    /// into the kind's gathered scratch list
    fn copyGatherFromMultiList(
        self: *Self,
        comptime kind: RowKind,
        multi_list: *const kind.Entry().SafeMultiList,
        range: kind.Entry().SafeMultiList.Range,
    ) std.mem.Allocator.Error!kind.Entry().SafeList.Range {
        const gathered = self.rowList(kind, "gathered_");
        const start_int = gathered.len();
        const slice = multi_list.sliceRange(range);
        try gathered.ensureUnusedCapacity(self.gpa, slice.len);
        // Whole entries are copied so a tag's pattern-only mark travels with it.
        for (0..slice.len) |index| {
            _ = gathered.appendAssumeCapacity(slice.get(index));
        }
        return gathered.rangeToEnd(@intCast(start_int));
    }

    /// Merge sorted extension entries into an already-sorted gathered range.
    /// Maintains sorted order; an entry already gathered keeps its first
    /// occurrence, and the repeat is recorded in the kind's chain-duplicate list.
    /// A repeated tag names the same tag, so the kept occurrence is
    /// pattern-only only when the repeat is too (design.md "Pattern-Only Tags").
    /// The range is updated in-place to reflect the new count.
    fn mergeSortedExtension(
        self: *Self,
        comptime kind: RowKind,
        range: *kind.Entry().SafeList.Range,
        ext_entries: kind.Entry().SafeMultiList.Slice,
        ident_store: *const Ident.Store,
    ) std.mem.Allocator.Error!void {
        if (ext_entries.len == 0) return;
        const ext_names = ext_entries.items(.name);

        const gathered = self.rowList(kind, "gathered_");
        const chain_duplicates = self.rowList(kind, "chain_duplicate_");

        // Get current gathered entries
        const current = gathered.sliceRange(range.*);
        const current_len = current.len;

        // Count the extension entries that are not already gathered, recording
        // each repeated one against its first occurrence.
        var new_count: usize = 0;
        for (0..ext_entries.len) |ext_index| {
            const ext_entry = ext_entries.get(ext_index);
            const first = for (current) |*existing| {
                if (existing.name.eql(ext_entry.name)) break existing;
            } else null;
            if (first) |existing| {
                if (comptime kind == .tag_union) existing.pattern_only = existing.pattern_only and ext_entry.pattern_only;
                try chain_duplicates.append(self.gpa, .{ .first = kind.payloadOf(existing.*), .repeated = kind.payloadOf(ext_entry) });
            } else new_count += 1;
        }

        if (new_count == 0) return;

        // Allocate space for merged result
        try gathered.ensureUnusedCapacity(self.gpa, new_count);

        // IMPORTANT: re-slice after the reserve—growing the gathered list can
        // reallocate its backing array, invalidating `current`.
        const current_after = gathered.sliceRange(.{ .start = range.start, .count = @intCast(current_len) });

        // We need to merge in-place. Strategy:
        // 1. Append all new (non-duplicate) extension entries to the end
        // 2. Then do an in-place merge of the two sorted regions

        // Append non-duplicate extension entries
        for (ext_names, 0..) |name, ext_index| {
            const is_dup = for (current_after) |existing| {
                if (existing.name.eql(name)) break true;
            } else false;
            if (!is_dup) {
                _ = gathered.appendAssumeCapacity(ext_entries.get(ext_index));
            }
        }

        // Now we have: [sorted_base | sorted_extension]
        // Do an in-place merge using the standard merge technique
        // Get the slice starting from range.start with the new total length
        const start_idx: usize = @backingInt(range.start);
        const total_len = current_len + new_count;
        const items = gathered.items()[start_idx..][0..total_len];

        // In-place merge: we have [sorted_left | sorted_right]
        inPlaceMergeRow(kind.Entry(), items, current_len, ident_store);

        // Update range count
        range.count = @intCast(total_len);
    }

    /// Exposed for tests
    pub fn appendSliceGathered(self: *Self, comptime kind: RowKind, entries: []const kind.Entry()) std.mem.Allocator.Error!kind.Entry().SafeList.Range {
        return try self.rowList(kind, "gathered_").appendSlice(self.gpa, entries);
    }
};

// Identity equality is two integer comparisons with no ident-store access:
// `origin_module` is an env-local index of the declaring module's deep
// CONTENT identity (see `base.module_identity`), so the answer never depends
// on which pipeline built an artifact, what the coordinator named a package,
// or what directory the build ran in. The within-module discriminator is the
// declaration: the packed source-decl statement when present (statement
// indices are stable across checked modules because equal content identities
// imply byte-identical module source), and the type ident only for
// declaration-less synthetic nominals. The ident comparison cannot replace
// the statement for decl-backed builtins, whose minted idents ("U8") and
// declared relative names ("Num.U8") are spelled differently.
fn sameAliasIdentity(a: Alias, b: Alias) bool {
    if (a.origin_module != b.origin_module) return false;
    if (a.source_decl.present or b.source_decl.present) {
        return a.source_decl.eql(b.source_decl);
    }
    return a.ident.ident_idx.eql(b.ident.ident_idx);
}

/// Whether two nominal types name one declaration: the same origin module
/// and the same declaring statement, or the same name when neither records a
/// statement.
pub fn sameNominalIdentity(a: NominalType, b: NominalType) bool {
    if (a.origin_module != b.origin_module) return false;
    const a_source_decl = a.sourceDecl();
    const b_source_decl = b.sourceDecl();
    if (a_source_decl.present or b_source_decl.present) {
        return a_source_decl.eql(b_source_decl);
    }
    return a.ident.ident_idx.eql(b.ident.ident_idx);
}

/// In-place merge of two sorted regions of row entries.
/// Given an array [left_sorted | right_sorted], produces [merged_sorted].
/// Uses insertion sort approach which is O(n*m) but efficient for small arrays.
fn inPlaceMergeRow(comptime Entry: type, items: []Entry, left_len: usize, ident_store: *const Ident.Store) void {
    if (left_len == 0 or left_len == items.len) return;

    // Simple approach: insertion sort the right portion into the left
    // This is O(n*m) but rows typically have few entries
    var i = left_len;
    while (i < items.len) : (i += 1) {
        const key = items[i];
        var j = i;
        // Shift elements right until we find the correct position
        while (j > 0 and Entry.orderByName(ident_store, items[j - 1], key) == .gt) {
            items[j] = items[j - 1];
            j -= 1;
        }
        items[j] = key;
    }
}
