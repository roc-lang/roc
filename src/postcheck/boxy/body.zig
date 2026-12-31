//! Lowering one worker's checked body to LIR (design.md "`.boxy` Runtime
//! Lowering", "Dynamic Values In LIR").
//!
//! Statements are emitted in execution order. The builder always holds the
//! statement "hole" the next statement goes into: a placeholder statement
//! that emitting replaces in place, leaving a fresh hole as the new
//! statement's successor. Control flow keeps one hole per pending successor.
//!
//! Pending work lives on an explicit task stack: an expression task lowers a
//! checked expression and pushes the local holding its value onto the value
//! stack; continuation tasks pop the values their expression's operands
//! left. Source depth never becomes native call depth.
//!
//! Descriptors a body needs are emitted into the worker's entry chain, which
//! runs before the dynamic frame region is allocated and before the body.

const std = @import("std");
const collections = @import("collections");
const OptionalLocal = collections.OptionalId(LocalId);
const base = @import("base");
const can = @import("can");
const check = @import("check");
const layout = @import("layout");
const lir_core = @import("lir_core");

const types = @import("types.zig");
const lower = @import("lower.zig");
const Codec = @import("codec.zig");
const StoredFn = @import("stored_fn.zig");
const Match = @import("match.zig");

const Allocator = std.mem.Allocator;
const CIR = can.CIR;
const checked = check.CheckedModule;
const checked_names = check.CheckedNames;
const static_dispatch = check.StaticDispatchRegistry;
const NumeralLiteral = can.ModuleEnv.NumeralLiteral;
const LIR = lir_core.LIR;
const LirStore = lir_core.LirStore;
const CheckedArithmetic = lir_core.CheckedArithmetic;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const TypeId = types.TypeId;
const ModuleIndex = types.ModuleIndex;
const Program = lower.Program;
const StaticDescs = @import("static_descs.zig").StaticDescs;
const Tables = @import("tables.zig");
const WorkerId = lower.WorkerId;
const TemplateKey = lower.TemplateKey;

/// A hidden word: a descriptor, dictionary, or literal thunk the body reads,
/// as a static word or as a recipe over the worker's inputs (`tables.zig`).
pub const Word = Tables.Operand;
const invariant = types.invariant;
const invariantFmt = types.invariantFmt;

const bodies_mod = check.CheckedBodies;
const ExprId = bodies_mod.ExprId;
const PatternId = bodies_mod.PatternId;
const StatementId = bodies_mod.StatementId;
const BinderId = bodies_mod.BinderId;

/// Lower worker `id`'s body into its procedure.
pub fn lowerWorker(program: *Program, id: WorkerId) Allocator.Error!void {
    var builder = try Builder.init(program, id);
    defer builder.deinit();
    // Statement emission records the procedure's calls and joins, from
    // which its finish proves the tail calls (design.md "Tail Return
    // Continuations").
    program.result.store.tail_call_builder = &builder.tail_calls;
    defer program.result.store.tail_call_builder = null;
    try builder.lowerBody();
    program.worker(id).needs = try builder.finishNeeds();
}

/// What reads a callable-eval binding's value, which supplies the
/// requirements its entry wrapper takes when the binding's type keeps a
/// variable one is on (design.md "Procedure Aliases").
const CallableEvalRead = union(enum) {
    /// A lookup of the binding: its site evidence.
    use: ExprId,
    /// A dispatch to a method bound to the binding: the evidence node
    /// checking resolved the dispatch to, whose nested evidence and literal
    /// edge instantiate the binding's scheme.
    dispatch: static_dispatch.EvidenceNodeId,
    /// The binding's dictionary entry (`WorkerKey.callable_eval_entry`),
    /// whose type table holds the inputs of the binding's entry wrapper at
    /// the instance the dictionary names.
    entry,
    /// A read no checked edge names (a codec's method, a root's body): the
    /// read's types, at which the requirements are derived as a
    /// callable-derived instance's are.
    types,
};

/// One unit of pending lowering work on the builder's task stack.
pub const Task = union(enum) {
    /// Lower an expression as its parent reads it: a row-coerced result
    /// through its coercion (`lowerRowCoercion`).
    expr: ExprId,
    /// Lower an expression's own value: the value a row coercion converts,
    /// or an expression a checked table names rather than a parent.
    own_expr: ExprId,
    stmt: StatementId,
    /// Lower the body of compile-time root `root` of this body's module
    /// (`lowerRootBody`).
    root_body: checked.ComptimeRootId,
    /// Pop the value of a hoisted pattern root's base expression, match it
    /// against the root's pattern, and push the root's value
    /// (`rootPatternMatch`).
    root_pattern_match: checked.ComptimeRootId,
    /// Push whether the value a custom literal pattern matches equals the
    /// pattern's literal converted at its type
    /// (`checked_bodies.LiteralPatternGuard`).
    literal_pattern_guard: PatternId,
    /// Push the value a custom literal pattern matches, which the pattern
    /// binds.
    literal_pattern_value: PatternId,
    /// Push a custom literal pattern's literal converted at the pattern's
    /// type.
    literal_pattern_conversion: PatternId,
    /// Pop the value of a `decl` statement's expression and bind its pattern.
    bind: struct { pattern: PatternId, ty: TypeId },
    /// Pop and drop one value.
    discard,
    /// Re-tag the popped ground value of type `from` into the open-row type
    /// `to`: each reached tag row's discriminant by its tag's name, under
    /// `to`'s descriptor.
    retag: struct { from: TypeId, to: TypeId },
    /// After a divergent statement: no statement is reached, and the value
    /// of its block, of this type or of no type when the checker gave it
    /// one holding the erroneous type, is never produced.
    diverged: ?TypeId,
    /// Crash as a dispatch that cannot run does; its value is of type
    /// `result`.
    dispatch_crash: struct { kind: lower.CrashDictionary, result: ?TypeId },
    /// Crash with a checked runtime error, whose value is of this type, or
    /// of no type when the checker gave it the erroneous type.
    runtime_error: ?TypeId,
    /// Pop the arguments of a call to `callee` and call it.
    /// `adapt` is set for a callee storing record fields of its signature
    /// in presence slots: the types its scheme takes and the arguments'.
    /// `hand_on` marks a call in result position of a promoted local
    /// procedure, which may receive the body's reuse allocation.
    /// `step_slot` marks the call producing a loop's iterable that is itself
    /// its iterator, which receives the loop's step slot.
    finish_call: struct { callee: WorkerId, hidden: []Word, bound: []const TypeId, arg_types: []const TypeId, ret: TypeId, result: TypeId, hand_on: bool = false, step_slot: bool = false },
    finish_erased_call: struct { fn_ty: TypeId, arg_count: u32, result: TypeId },
    /// `type_only_types` are the types of the operation's type-only
    /// operands (`LowLevel.typeOnlyOperands`), which have no values.
    finish_low_level: struct { op: LIR.LowLevel, arg_count: u32, result: TypeId, arg_types: []const TypeId = &.{}, type_only_types: []const TypeId = &.{} },
    /// Return to the enclosing expression's source region.
    restore_region: base.Region,
    finish_record: ExprId,
    finish_tuple: ExprId,
    finish_tag: ExprId,
    /// `finish_tag` at the type of the nominal the tag constructs.
    finish_tag_at: struct { expr: ExprId, ty: TypeId },
    finish_list: ExprId,
    finish_str: struct { count: u32 },
    finish_eq: struct { negated: bool, operand: TypeId, derivation: ?static_dispatch.GeneratedCodecDerivationId = null },
    /// Pop a Bool and check it as an `expect`.
    finish_expect: ExprId,
    /// Pop the condition of if-branch `index` of `expr`.
    /// A null `join` is a construct in tail position: each branch returns.
    if_test: struct { expr: ExprId, index: u32, join: ?LIR.JoinPointId, merge: ?MergeId },
    /// Pop a value and jump to `join` with it.
    jump: LIR.JoinPointId,
    /// Jump to a join that carries no value (a loop's head or exit).
    jump_without_value: LIR.JoinPointId,
    /// Push the `Numeral` argument of a `from_numeral` call.
    numeral_arg: struct { literal: NumeralLiteral, ty: TypeId },
    /// Pop a `for` loop's iterable and run the loop.
    for_start: struct { loop: u32, pattern: PatternId, body: ExprId, plan: static_dispatch.IteratorForPlanId, iterable_is_iterator: bool },
    /// Pop the operands of a `for` loop's iterator chain and run the loop
    /// over the chain.
    for_chain_start: struct { loop: u32, pattern: PatternId, body: ExprId, chain: []const Builder.ChainLayer },
    /// Rebind a merge's binders to their values where its branches start.
    restore_merge: MergeId,
    /// Rebind the binders a match guard reassigns to their versions after
    /// it, where its branch body starts.
    bind_guard_versions: []const GuardVersion,
    /// Rebind a merge's binders to its join's parameters.
    enter_merge: MergeId,
    /// Set whether the reuse allocation is unconsumed where the branch
    /// lowered next starts (`Builder.reuse_available`).
    set_reuse_available: bool,
    /// Continue after an `if` or `match` join: the reuse allocation is
    /// unconsumed there only if every branch reaching it left it so
    /// (`Builder.reuse_at_joins`).
    reuse_after_join: LIR.JoinPointId,
    /// Pop a loop condition: enter the body or leave the loop.
    loop_test: struct { body: ExprId, head: LIR.JoinPointId, exit: LIR.JoinPointId },
    end_loop,
    /// Leave the innermost scheme alias scope (`Builder.alias_scopes`).
    leave_alias_scope,
    /// Push the value the declaration a destructured alias use just lowered
    /// bound to `binder` (`lowerDestructuredAliasUse`).
    read_binder: BinderId,
    /// Leave the instantiation a destructured alias use lowered its
    /// declaration at.
    restore_env: types.Env,
    /// Leave a destructured alias use (`Builder.destructured_use`).
    restore_destructured_use: ?DestructuredUse,
    restore_pattern_base: ?PatternBase,
    /// Lower the forwarded lookup `expr` of a generalized scheme alias, in
    /// the alias's scope, at the function type `ty` of the alias's use
    /// (`Builder.lowerAliasUse`).
    forwarded_lookup: struct { expr: ExprId, ty: TypeId },
    /// Leave the frames a literal chain entered (`SavedScope`).
    restore_scope: SavedScope,
    /// A loop whose pattern checking rejected, its iterable evaluated:
    /// crash as the iterator dispatch that cannot run, or as rejected code.
    rejected_for: static_dispatch.IteratorForPlanId,
    /// Continue emitting at `hole`.
    resume_at: CFStmtId,
    finish_field_access: ExprId,
    /// Pop a tag union value and compare its discriminant with `tag`'s.
    finish_discriminant_eq: struct { value_ty: TypeId, tag: check.CheckedNames.TagLabelId, negated: bool },
    finish_tuple_access: ExprId,
    /// Pop a value of this type, report it through `dbg`, and push it back.
    finish_dbg: TypeId,
    /// Restore stored constant `node` at `ty`. `root` is the compile-time
    /// root whose own value the node is, when the restore reads one: a read
    /// of a failed root's value then fails as that root did, reported once
    /// by the root (`CrashExtra.failed_value`).
    restore: struct { source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId, root: ?checked.ComptimeRootId = null },
    /// Push the function value a callable-eval binding stored. `read` is
    /// what reads the binding, whose evidence supplies the requirements its
    /// entry wrapper takes.
    restore_callable_eval: struct { module: ModuleIndex, template: checked.CallableEvalTemplateId, ty: TypeId, read: CallableEvalRead = .types },
    /// Pop a restored closure's capture values and build it.
    /// `worker_ty` is the closure's type as its worker stores it, and `ty`
    /// the restored value's.
    /// Pop a stored function's captured values and pack them with its type
    /// table at `inputs` (`stored_fn.zig`).
    finish_stored_fn: struct { worker: WorkerId, shape: StoredFn.CaptureShape, inputs: []const Word, capture_types: []const TypeId, capture_descs: []const Word },
    /// Restore stored constant `node` at `ty` as static data alone: push
    /// its slot on `Builder.static_parts` and read nothing. A stored value
    /// built from parts is restored this way, so the body holds one read of
    /// the whole value however many parts it has.
    restore_part: struct { source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId },
    /// Pop a restored value and push the static data slot it reads.
    value_part,
    /// Pop a static data slot and push a read of it.
    read_static_part,
    /// Pop the static data slot of a stored discriminant-only tag `name` of
    /// `ty` and push the tag's construction (`Builder.enumConstant`).
    read_static_enum: struct { ty: TypeId, name: types.NameId },
    /// Pop the slots of a stored product's parts and push the product's.
    finish_restore_struct: struct { ty: TypeId, count: u32 },
    /// Pop the slots of a stored tag's payloads and push the tag's.
    finish_restore_tag: struct { ty: TypeId, name: types.NameId, count: u32 },
    /// Pop the slots of a stored list's items and push the list's.
    finish_static_list: struct { ty: TypeId, count: u32, capacity: u64 },
    /// Pop the slot of a stored box's payload and push the box's.
    finish_static_box: struct { ty: TypeId },
    remember_static_value: lower.Program.StoredValueKey,
    /// Record the slot on top of `Builder.static_parts` as the stored
    /// value's, leaving it there.
    remember_static_part: lower.Program.StoredValueKey,
    /// Push a value of `ty` for an expression whose evaluation diverged.
    unreachable_value: TypeId,
    /// Push the `{}` value of a construct whose value nothing reads.
    unreachable_or_unit,
    /// Pop a generalized local procedure call's explicit arguments and call
    /// its function value with them after its own scheme's words.
    /// `params` and `ret` are the procedure's signature, `arg_types` the
    /// call's arguments' types and `result` its result's.
    finish_local_call: struct { closure: LocalId, words: []const Word, params: []const TypeId, ret: TypeId, arg_types: []const TypeId, result: TypeId },
    /// Pop the arguments of a call of a local procedure only direct calls
    /// reach and call its worker `callee` with `captures`, the arguments
    /// (adapted from `arg_types` to `params` when `arg_types` is not empty),
    /// and its table at `inputs` (`finishDirectLocalCall`).
    finish_direct_local_call: struct { callee: WorkerId, captures: []const LocalId, inputs: []const Word, params: []const TypeId, arg_types: []const TypeId, ret: TypeId, result: TypeId, hand_on: bool = false, step_slot: bool = false },
    /// Push an interpolation's literal segments as the `List(Str)` of `ty`.
    segments_arg: struct { expr: ExprId, ty: TypeId },
    /// Pop an interpolation's assembler and call it with the interpolated
    /// values.
    finish_interpolation: ExprId,
    /// Pop a literal conversion's `Try` result and push the literal's value.
    finish_literal_conversion: FinishLiteralConversion,
    finish_interpolation_call: struct { assembler: LocalId, assembler_ty: TypeId, plan: static_dispatch.IteratorForPlanId, count: u32, result: TypeId },
    /// Pop a `Str` interpolation's values and write them once with its
    /// non-empty segments (`str_from_parts`); its assembler is not called.
    finish_str_from_parts: struct { expr: ExprId, count: u32, result: TypeId },
    /// Pop a value and a hasher and hash the value structurally.
    finish_hash: struct { value: TypeId, result: TypeId, derivation: ?static_dispatch.GeneratedCodecDerivationId = null },
    /// Pop an `expect`'s failing `?` value and fail the expect with it.
    finish_expect_err: struct { expr: ExprId, value: TypeId },
    /// Push the text of the string literal at this CIR node (an
    /// expression or a string literal pattern) as a `Str` value.
    push_value_quote: u32,
    /// Push `local` as a value.
    push_value: LocalId,
    /// Pop a value; the enclosing procedure returns it.
    ret,
    /// Pop the left operand of a short-circuit operator.
    short_circuit: struct { is_and: bool, rhs: ExprId, join: LIR.JoinPointId },
    /// Pop the scrutinee of a match and compile its branches. `binders` are
    /// what the match merges: those it reassigns that were bound before its
    /// scrutinee, which may declare more.
    match_start: struct { expr: ExprId, binders: []const BinderId },
    /// Continue a match's decision-tree emission with the statement that
    /// answers its outstanding request (null on its first step).
    match_advance: struct { state: *Match.State, input: ?CFStmtId },
    /// Pop a match guard's value into `cond`, continuing at `next`.
    match_guard_done: struct { cond: LocalId, next: CFStmtId, versions: []const GuardVersion },
};

/// A literal conversion the compile-time evaluator runs where the literal
/// is: the literal, its conversion's `Try` type, and the literal's type.
pub const FinishLiteralConversion = struct { node: u32, kind: LIR.LiteralRejectionKind, try_ty: TypeId, result: TypeId };

/// A literal a body converts: a literal expression, converted at its own
/// type, or a custom literal pattern's literal, converted at the pattern's.
pub const LiteralAt = union(enum) {
    expr: ExprId,
    pattern: PatternId,

    /// The literal's CIR node.
    pub fn node(self: LiteralAt) u32 {
        return switch (self) {
            .expr => |expr| @backingInt(expr),
            .pattern => |pattern| @backingInt(pattern),
        };
    }
};

/// A control-flow construct's merge of the binders it reassigns (a checked
/// state merge plan): their values where its branches start, and the join
/// parameters that carry their values after it.
pub const Merge = struct {
    binders: []const BinderId,
    /// The binders' values where the branches lowered next start: those the
    /// construct starts with, until an `if` level's condition, which runs
    /// before both of its sides, records the values it leaves.
    pre: []LocalId,
    params: []LocalId,
};

/// A local holding the version a match guard leaves of a binder its match
/// merges. The guarded body lowers before its guard, so it reads this local,
/// which the guard's path assigns once the guard is lowered.
pub const GuardVersion = struct {
    binder: BinderId,
    local: LocalId,
};

/// Names a `Merge` by its index among the builder's merges.
pub const MergeId = u32;

/// What a join's parameters are: an optional value, then the binders of its
/// merge.
pub const JoinInfo = struct {
    value: collections.OptionalId(LocalId),
    merge: collections.OptionalU32,
};

comptime {
    if (@sizeOf(usize) == 8) std.debug.assert(@sizeOf(JoinInfo) == 8);
}

/// A loop being lowered: its exit join, whether anything leaves through it
/// (a failed condition, or a break), and whether every break so far left
/// the reuse allocation unconsumed (`Builder.reuse_available`).
pub const LoopExit = struct { join: LIR.JoinPointId, reached: bool, breaks_leave_reuse: bool = true };

/// A value a pattern tests, with the value's type.
pub const PatternItem = struct { pattern: PatternId, value: LocalId, ty: TypeId };

/// A scheme alias's scope as one use instantiates it: the checked evidence
/// parameters its dictionaries stand for, those dictionaries, and the
/// environment it extends.
const AliasScope = struct {
    params: []const u32,
    /// The scope's requirements, by evidence parameter, with the module and
    /// types they are read at. Each dictionary of the scope stores its
    /// method as its requirement's callable type there
    /// (`Builder.scopeInterface`).
    requirements: Builder.ParamContext,
    dicts: []const Word,
    /// The scope's literal arguments, one per literal requirement (design.md
    /// "Literal Arguments"), unless `deferred` says where they come from.
    literals: []const Word = &.{},
    literal_requirements: []const checked.LiteralRequirement = &.{},
    /// A literal chain's frame reads few of a scheme's literal arguments, so
    /// composing them all would make the chains of a scheme with n literals
    /// n squared: each read composes the one it names.
    deferred: ?DeferredLiterals = null,
    /// A literal chain's frame reads few of a scheme's dictionaries, and its
    /// other requirements can name types only the scopes the chain never
    /// entered bind: each read composes the one it names.
    deferred_dicts: ?DeferredDictionaries = null,
    /// The declaration context whose callee's scope this is, for the scope a
    /// local procedure's own scheme is resolved in when it is built from one
    /// and for the scope an edge handing a captured requirement on is read
    /// in: its dictionaries are the context's (`frameDictionary`).
    declaration: ?*Declaration = null,
    /// The scope a literal chain frame is an instance of, which a frame of a
    /// local that scope declares is entered inside (`declaringFrame`).
    owner: FrameOwner = .alias,
    saved_env: types.Env,
};

/// What scheme an entered scope is an instance of.
const FrameOwner = union(enum) {
    /// A procedure template's own.
    template: TemplateKey,
    /// A generalized local's.
    local: struct { module: ModuleIndex, scope: checked.DispatchScopeId },
    /// A scheme alias's, or one no literal chain frame is entered inside.
    alias,
};

/// The scheme alias scopes a body has entered (`Builder.alias_scopes`). An
/// entry never moves and is never overwritten while it is live: entering
/// appends, and leaving drops the newest entry. The scopes in reach are the
/// chain of enclosing scopes from `innermost`, so reading in the scope that
/// holds a literal chain frame's edge (`viewBelow`) only moves `innermost`,
/// leaving the frames above it where they are. A position is an entry's
/// index; a count of scopes is a chain's height.
const AliasScopes = struct {
    entries: std.ArrayList(Entered) = .empty,
    innermost: ?u32 = null,
    entered: u32 = 0,

    const Entered = struct {
        scope: AliasScope,
        /// The scope this one is inside.
        enclosing: ?u32,
        /// The innermost scope when this one was entered, which holds the
        /// edge a literal chain frame instantiates. It is `enclosing` for
        /// every scope but the frame of a generalized local, which is inside
        /// the scope declaring the local wherever the edge stands.
        holder: ?u32,
        /// The scopes on its chain, itself included.
        height: u32,
        /// The lowest position from which every entry up to this one was
        /// entered directly over the entry before it, so a lookup through
        /// those entries is an index subtraction (`ancestor`).
        run_floor: u32,
        /// Names this entry among every scope the body ever enters.
        serial: u32,
    };

    /// Where `leaveTo` returns.
    const Mark = struct { len: u32, innermost: ?u32 };

    fn deinit(self: *AliasScopes, gpa: Allocator) void {
        self.entries.deinit(gpa);
    }

    /// The scopes in reach.
    fn count(self: *const AliasScopes) usize {
        return self.heightOf(self.innermost);
    }

    /// The serial of the innermost scope, which names every scope in reach,
    /// or null when there is none.
    fn innermostSerial(self: *const AliasScopes) ?u32 {
        const innermost = self.innermost orelse return null;
        return self.entries.items[innermost].serial;
    }

    fn mark(self: *const AliasScopes) Mark {
        return .{ .len = @intCast(self.entries.items.len), .innermost = self.innermost };
    }

    /// Enter `scope` inside the innermost scope.
    fn enter(self: *AliasScopes, gpa: Allocator, scope: AliasScope) Allocator.Error!void {
        return self.enterWithin(gpa, scope, self.innermost);
    }

    /// Enter `scope`, whose edge is in the innermost scope, inside the scope
    /// at `enclosing`.
    fn enterWithin(self: *AliasScopes, gpa: Allocator, scope: AliasScope, enclosing: ?u32) Allocator.Error!void {
        const position: u32 = @intCast(self.entries.items.len);
        const run_floor = if (enclosing) |outer|
            (if (outer + 1 == position) self.entries.items[outer].run_floor else position)
        else
            position;
        try self.entries.append(gpa, .{ .scope = scope, .enclosing = enclosing, .holder = self.innermost, .height = @intCast(self.heightOf(enclosing) + 1), .run_floor = run_floor, .serial = self.entered });
        self.entered += 1;
        self.innermost = position;
    }

    /// The scopes on the chain of the one at `position`.
    fn heightOf(self: *const AliasScopes, position: ?u32) usize {
        return self.entries.items[position orelse return 0].height;
    }

    /// Leave the innermost scope, the newest entered.
    fn leave(self: *AliasScopes) AliasScope {
        const left = self.entries.pop().?;
        std.debug.assert(self.innermost.? == self.entries.items.len);
        self.innermost = left.holder;
        return left.scope;
    }

    /// Leave every scope entered since `saved`.
    fn leaveTo(self: *AliasScopes, saved: Mark) void {
        self.entries.shrinkRetainingCapacity(saved.len);
        self.innermost = saved.innermost;
    }

    fn get(self: *const AliasScopes, position: usize) AliasScope {
        return self.entries.items[position].scope;
    }

    /// The position of the scope that was innermost where the scope at
    /// `position` was entered.
    fn holderOf(self: *const AliasScopes, position: usize) ?usize {
        const holder = self.entries.items[position].holder orelse return null;
        return holder;
    }

    /// The scopes that were in reach where the scope at `position` was
    /// entered.
    fn below(self: *const AliasScopes, position: usize) usize {
        return self.heightOf(self.entries.items[position].holder);
    }

    /// The position of the scope `depth` scopes out from the one at
    /// `from` on its chain.
    fn ancestor(self: *const AliasScopes, from: usize, depth: usize) usize {
        std.debug.assert(depth < self.entries.items[from].height);
        var at = from;
        var remaining = depth;
        while (true) {
            const run_floor = self.entries.items[at].run_floor;
            if (remaining <= at - run_floor) return at - remaining;
            remaining -= at - run_floor + 1;
            at = self.entries.items[run_floor].enclosing.?;
        }
    }

    /// The position of the scope in reach `depth` scopes out from the
    /// innermost.
    fn inReach(self: *const AliasScopes, depth: usize) usize {
        return self.ancestor(self.innermost.?, depth);
    }

    /// Put in reach the scopes that were where the scope at `position` was
    /// entered, until `restoreView` with the result.
    fn viewBelow(self: *AliasScopes, position: usize) ?u32 {
        const saved = self.innermost;
        self.innermost = self.entries.items[position].holder;
        return saved;
    }

    fn restoreView(self: *AliasScopes, saved: ?u32) void {
        self.innermost = saved;
    }
};

/// Where a literal chain frame's dictionaries come from: the evidence of the
/// edge that entered it, read in the scope holding the edge.
const DeferredDictionaries = struct {
    evidence: []const static_dispatch.CheckedEvidence,
    /// The requirements `evidence` stands for.
    context: Builder.ParamContext,
    /// Whether `evidence` fills every parameter, as an exact procedure
    /// alias's scope's and the procedure its chain reaches do. A parameter
    /// other evidence leaves out is resolved from the types `context` binds.
    covered: bool = false,
    module: ModuleIndex,
    view: *const types.ModuleView,
    env: types.Env,
    foreign_scopes: ?usize,
    /// Each parameter's dictionary, once read.
    composed: []?Word,
    /// The template worker whose call instance the frame is, whose body can
    /// declare local procedures its dictionaries call (`Declaration`).
    declaring: ?WorkerId = null,
    /// Only a declaration-context read needs the complete runtime instance.
    /// Ordinary literal conversion reads the substituted requirement interface.
    callable: Callable = .none,
    substitution: []const checked.CheckedTypeId = &.{},

    const Callable = union(enum) {
        none,
        function: checked.CheckedTypeId,
        /// A constant's entry wrapper takes no arguments and returns this type.
        value: checked.CheckedTypeId,
    };
};

/// Where a literal chain frame's literal arguments come from.
const DeferredLiterals = union(enum) {
    /// The arguments of an edge, resolved in the frames below this one, in
    /// the scope that holds the edge.
    edge: struct {
        args: []const checked.LiteralArgSource,
        module: ModuleIndex,
        view: *const types.ModuleView,
        env: types.Env,
    },
    /// The thunks of `owner`'s literal requirements at the types `bound`.
    thunks: struct { owner: WorkerId, bound: []const TypeId },
};

/// The declaration context of a call instance of worker `worker` while its
/// dictionaries are built (design.md "Dictionaries"): the hidden
/// descriptors, dictionaries, and literal arguments the instance passes, as
/// this body holds them. A dictionary such as a generated codec can call
/// local procedures of the callee's body, which is not this body's; their
/// function values are built from this context. The callee is a procedure
/// template or a generalized local procedure (`Scope.local`). A dictionary slot is built
/// when the instance or a procedure first reads it; a procedure reading a
/// slot still being built (the dictionary that captures the procedure)
/// captures its reserved recipe there, which is filled once the slot is built.
pub const Declaration = struct {
    worker: WorkerId,
    /// The types of the callee's variables (`Worker.scheme_vars`), in this
    /// body's variables.
    bound: []const TypeId,
    bound_ready: bool = true,
    /// The descriptors and literal arguments; a literal chain frame's are
    /// composed when a procedure first reads them (`declarationWords`).
    words: ?Words,
    /// By hidden dictionary position; null until built.
    dicts: []?Word,
    /// Which dictionary slots are being built.
    building: []bool,
    source: Source,
    outer: ?*Declaration,
    /// Names this context among every one the body ever builds.
    serial: u32,
    /// The evidence parameter of the slot being built, whose dictionary a
    /// local procedure reached while building it is part of.
    reading: ?u32 = null,
    /// The declaration contexts entered through the edges that hand the
    /// callee's captured requirements on, by parameter (`forwardedDeclaration`).
    forwards: std.ArrayListUnmanaged(Forward) = .empty,
    /// The contexts of generalized locals of the callee's body that nothing
    /// reached from this context instantiates, by scope (`unenteredScope`).
    unentered: UnenteredScopes = .empty,
    /// Whose scope the dictionaries are: `worker`'s own, the scope of
    /// the first alias of the alias chain a use enters, which reaches
    /// `worker` and has a slot for each of the alias's requirements, or the
    /// scope of a local scheme alias used in `worker`'s body.
    scope: Scope = .procedure,

    const Forward = struct { param: u32, declaration: *Declaration };

    const Scope = union(enum) {
        procedure,
        alias: AliasUse,
        local_alias: LocalAliasScope,
        local: LocalScope,
    };

    /// A generalized local procedure's own scope at one use of it: the
    /// context's words, dictionaries and literal arguments are those its own
    /// scheme adds to the scope `outer` that declares it.
    const LocalScope = struct {
        id: checked.DispatchScopeId,
        scheme: lower.LocalScheme,
        outer: LexicalScope,
    };

    /// The scope of a local scheme alias as one use of it, at function type
    /// `ty`, instantiates it. The use stands in `holder`, where the local
    /// procedures the alias's forwarded lookup `lookup` can reach are found.
    const LocalAliasScope = struct {
        scheme: lower.LocalScheme,
        lookup: ExprId,
        ty: TypeId,
        context: Builder.ParamContext,
        literals: []const Word,
        holder: LexicalScope,
    };

    /// A use's entry into an alias chain, as `aliasChainInstance` takes it.
    const AliasUse = struct {
        first: AliasStep,
        evidence: []const static_dispatch.CheckedEvidence,
        /// `first`'s scope at the use (`Builder.aliasParamContext`).
        context: Builder.ParamContext,
        literals: []const Word,
        literal_source: AliasLiterals,
        call_fn: TypeId,
    };

    const Source = union(enum) {
        /// The evidence of a call, read in `module`'s view `view`.
        call: struct {
            evidence: []const static_dispatch.CheckedEvidence,
            context: Builder.ParamContext,
            owner: ?*const types.ModuleView,
            site: ReadingScope,
        },
        /// The evidence of a use of a generalized local procedure, read in
        /// `view`'s view when it is another module's, or none, where each
        /// dictionary is resolved from the types `context` binds.
        local_use: struct {
            evidence: ?[]const static_dispatch.CheckedEvidence,
            context: Builder.ParamContext,
            view: ?*const types.ModuleView,
            site: ReadingScope,
        },
        /// A literal chain frame's dictionaries, at its position in
        /// `alias_scopes`; `composed` is its `DeferredDictionaries.composed`,
        /// which identifies it. A frame declaration lives only while its
        /// frame is composed (`frameDeclarationDictionary`), so the frame's
        /// entry is live wherever it is read.
        frame: struct { position: usize, composed: [*]?Word },
        /// All inputs of an already stored checked function are explicit.
        restored,
        /// The instance an edge of the outer context's callee's body
        /// instantiates, composed in full when the edge was entered.
        forwarded,
    };

    const Words = struct { descs: []const Word, literals: []const Word };
};

/// The scope evidence is read in, so that a dictionary first read inside
/// another scope is built where its evidence names its scopes.
const ReadingScope = struct {
    module: ModuleIndex,
    view: *const types.ModuleView,
    env: types.Env,
    foreign_scopes: ?usize,
    /// The innermost scope in reach (`AliasScopes.innermost`).
    innermost: ?u32,

    /// This scope read in `view`, when there is one (`localProcInstanceValue`).
    fn inView(self: ReadingScope, view: ?*const types.ModuleView) ReadingScope {
        const site = view orelse return self;
        var read = self;
        read.module = site.index;
        read.view = site;
        return read;
    }
};

/// A scope a local procedure is declared in: that of a worker of this
/// worker's chain, whose words this body received, or a declaration context,
/// whose words it composes.
const LexicalScope = union(enum) { worker: WorkerId, declaration: *Declaration };

const UnenteredScopes = collections.DenseMapUnmanaged(checked.DispatchScopeId, *Declaration);

/// The scope declaring a generalized local of a template's body: another
/// generalized local of it, or the template itself.
const EnclosingLocal = collections.OptionalId(checked.DispatchScopeId);

/// A generated codec constructor being composed: its family at the types
/// `bound` of the family's variables, and the declaration context each local
/// procedure it captures is built from (`localMethodDeclaration`), in
/// `Family.locals` order.
pub const CodecComposition = struct { family: u32, bound: []const TypeId, declarations: []const ?*Declaration, recipe: Tables.RecipeId };

/// The scope a local procedure's function value is built in: the worker
/// declaring it, the procedure's worker there, and the declaring worker's
/// scheme types and type table as this body holds them.
const LocalProcScope = struct {
    declaring: WorkerId,
    worker: WorkerId,
    bound: []const TypeId,
    /// The declaring worker's table, through which the procedure reads its
    /// scope; null for a declaring worker without inputs.
    table: ?Word,
    /// The declaration context the words come from, when the declaring
    /// body is not one this body is lowered in.
    declaration: ?*Declaration,

    fn lexical(self: LocalProcScope) LexicalScope {
        return if (self.declaration) |declaration| .{ .declaration = declaration } else .{ .worker = self.declaring };
    }
};

/// A `literal_argument` root of a module, whose thunk a body composes once.
const RootThunkKey = struct { module: ModuleIndex, root: checked.ComptimeRootId };

/// The position of each literal argument of a worker's scope by the literal
/// and its type in that scope's variables, which name it uniquely (design.md
/// "Literal Arguments").
const OwnLiterals = std.AutoHashMapUnmanaged(struct { site: checked.LiteralSite, ty: TypeId }, u32);

/// A destructuring scheme alias's lookup being lowered at a use of a name it
/// binds (`Builder.destructured_use`).
const DestructuredUse = struct { module: ModuleIndex, lookup: ExprId, use: ExprId };
const PatternBase = struct { module: ModuleIndex, lookup: ExprId, root: checked.ComptimeRootId };

/// The lowering state a literal chain restores once its tasks have run.
const SavedScope = struct {
    module: ModuleIndex,
    view: *const types.ModuleView,
    env: types.Env,
    foreign_scopes: ?usize,
    thunk_frames: ?usize,
    alias_scopes: AliasScopes.Mark,
};

/// One exact procedure alias of an alias chain: its forwarded lookup in
/// `module`, and the quantified variables, requirements, and literal
/// requirements of the scope the alias owns.
const AliasStep = struct {
    module: ModuleIndex,
    lookup: ExprId,
    /// The alias's scheme, when it has one.
    scheme: ?lower.SchemeSource,
    vars: []const checked.CheckedTypeId,
    /// The named row nodes of the alias's scheme.
    named_row_nodes: []const checked.CheckedTypeId = &.{},
    params: []const static_dispatch.EvidenceParamRecord,
    literal_requirements: []const checked.LiteralRequirement = &.{},
    /// The alias's function type over `vars`, which relates them to a use
    /// checking recorded no instantiation for.
    fn_ty: ?checked.CheckedTypeId = null,
};

/// Where the literal arguments of the procedure an alias chain reaches come
/// from.
const AliasLiterals = union(enum) {
    /// The arguments of the edge naming the target's instantiation composed
    /// through the chain, resolved in the scope holding the edge.
    edge: []const Word,
    /// Each alias's forwarded lookup is the edge of the scheme it names, read
    /// in that alias's scope, whose own literal arguments the edge before it
    /// supplies.
    scopes,
    /// Checking recorded no edge: they derive from the target's instantiation.
    derived,
};

/// A walk of an alias chain (`Builder.aliasChainInstance`), entering the
/// scope of `first`, which is `context` at the use.
const AliasChain = struct {
    callee: WorkerId,
    first: AliasStep,
    context: Builder.ParamContext,
    dicts: []const Word,
    literals: []const Word,
    literal_source: AliasLiterals,
    /// The function type of the use the chain serves: the use's own type,
    /// or the callable a dispatch edge instantiated the alias's scheme at
    /// (`EvidenceTargetInstantiation.alias`). Every alias of the chain has
    /// the type of its forwarded lookup, so this is the type the procedure
    /// the chain reaches is used at, which fills its row nodes
    /// (`Program.fillRowNodes`).
    call_fn: TypeId,
};

const StaticWordContext = struct {
    pub fn hash(_: @This(), word: StaticDescs.CaptureWord) u64 {
        var hasher = std.hash.Wyhash.init(0);
        StaticDescs.hashCaptureWord(&hasher, word);
        return hasher.final();
    }
    pub fn eql(_: @This(), a: StaticDescs.CaptureWord, b: StaticDescs.CaptureWord) bool {
        return StaticDescs.captureWordsEqual(a, b);
    }
};

/// Lowers one worker's checked body to LIR.
pub const Builder = struct {
    program: *Program,
    allocator: Allocator,
    worker_id: WorkerId,
    module: ModuleIndex,
    view: *const types.ModuleView,
    env: types.Env,
    store: *LirStore,
    /// Where the worker's body starts in the store: everything the builder
    /// appends from here on is the body's one chunk (`finishProc`).
    body_mark: LirStore.BodyMark,
    frame_locals: std.ArrayList(LocalId) = .empty,
    /// The first statement of the after-frame chain: what the entry chain
    /// runs once the dynamic frame region is placed. It reads a dynamic
    /// capture record (`emitCaptureRead`) and builds the closures made of
    /// its captures (`emitIntoAfterFrame`).
    after_frame_start: ?CFStmtId = null,
    /// The after-frame chain's end, while it has a start.
    after_frame_hole: CFStmtId = undefined,
    /// The locals the after-frame chain defines, which every statement of
    /// the body can read but the entry chain cannot.
    after_frame_locals: collections.DenseMapUnmanaged(LocalId, void) = .empty,
    /// Whether capture reads go to the after-frame chain.
    captures_after_frame: bool = false,
    binders: collections.DenseMapUnmanaged(BinderId, LocalId) = .empty,
    /// Where this worker's scope inputs are (`Tables.InputLayout`), once its
    /// table is taken (`beginTable`): the descriptors of its scope's
    /// variables, its dictionaries (`Worker.dict_scopes` order), then its
    /// literal arguments (`Worker.literal_scopes` order), each an immortal
    /// callable producing a literal's converted value (design.md "Literal
    /// Arguments"). Each is read on first use (`materialize`).
    layout: Tables.InputLayout = .{},
    /// The thunk composed for each `literal_argument` root this body reads.
    root_thunks: std.AutoHashMapUnmanaged(RootThunkKey, Word) = .empty,
    /// The literal arguments of this worker's scope, once an instantiation
    /// derived from its types reads them (`ownLiterals`).
    own_literals: ?OwnLiterals = null,
    /// While lowering a destructuring scheme alias's declaration at a use
    /// of a name it binds: its lookup is instantiated at that use, whose
    /// edge checking recorded (design.md "Polymorphic Constants").
    destructured_use: ?DestructuredUse = null,
    /// Each extraction or validation of the same base lookup instantiates
    /// it independently, even when it shares the expression with siblings.
    pattern_base: ?PatternBase = null,
    /// While lowering a literal thunk's or literal argument root's chain:
    /// how many of the scopes in reach lie outside its frames. An edge argument or
    /// dictionary naming a scope outside them is one the chain never reads.
    thunk_frames: ?usize = null,
    /// The scheme alias scopes entered while lowering an alias's right-hand
    /// side at one of its uses, innermost last. Each is a generalized scope
    /// nested inside the worker's own scopes.
    alias_scopes: AliasScopes = .{},
    /// What each lambda this body declares captured where it was declared:
    /// a `var`'s value then, whatever the `var` holds where the procedure is
    /// later used.
    declared_captures: collections.DenseMapUnmanaged(ExprId, []const LocalId) = .empty,
    /// While lowering an exact procedure alias's forwarded lookup in the
    /// alias's own module (`aliasChainInstance`): how many of the scopes in
    /// reach (`AliasScopes.count`) lie outside that alias's scopes. Its
    /// lookup reaches no scope outside them.
    foreign_scopes: ?usize = null,
    /// The innermost declaration context of the call instances whose
    /// dictionaries are being built (`Declaration`).
    declaration: ?*Declaration = null,
    /// The contexts of generalized locals this body is not nested in that
    /// nothing it builds instantiates, by scope, for those a worker of this
    /// worker's chain encloses (`unenteredScope`).
    unentered_scopes: UnenteredScopes = .empty,
    /// The emission states the immortal restores being lowered replaced,
    /// innermost last.
    type_descs: collections.DenseMapUnmanaged(TypeId, LocalId) = .empty,
    product_shapes: collections.DenseMapUnmanaged(TypeId, LIR.StmtRowId(LIR.ProductShape)) = .empty,

    constant_slots: collections.DenseMapUnmanaged(LocalId, LIR.StaticDataId) = .empty,
    /// The recipes of the hidden words this body reads (`tables.zig`).
    recipes: Tables.Recipes,
    /// The dictionary built for each requirement resolved from its types
    /// (`dictionaryFromType`), and for each requirement its methods have.
    requirement_dictionaries: std.AutoHashMapUnmanaged(RequirementKey, Word) = .empty,
    /// The local each recipe was materialized into (`materialize`).
    recipe_locals: collections.DenseMapUnmanaged(Tables.RecipeId, LocalId) = .empty,
    /// The local holding each static word other than a descriptor of a
    /// closed type (`type_descs`) or the null word (`zero_local`).
    static_word_locals: std.HashMapUnmanaged(StaticDescs.CaptureWord, LocalId, StaticWordContext, std.hash_map.default_max_load_percentage) = .empty,
    /// The local holding the null word, once materialized.
    zero_local: ?LocalId = null,
    /// The descriptor recipe of each type composed in this body.
    desc_recipes: collections.DenseMapUnmanaged(TypeId, Tables.RecipeId) = .empty,
    /// The override words of each nominal type this body composes a
    /// descriptor of (`overrideWords`).
    override_words: collections.DenseMapUnmanaged(TypeId, [3]?Word) = .empty,
    /// This worker's type table, its one hidden argument, for a worker with
    /// inputs (`beginTable`).
    table_local: ?LocalId = null,
    /// The recipe of each slot of this worker's tables after its inputs.
    slots: std.ArrayList(Tables.RecipeId) = .empty,
    /// Whether each recipe asked about reads an input (`readsInputs`).
    reads_inputs: collections.DenseMapUnmanaged(Tables.RecipeId, bool) = .empty,
    /// The evaluation of the recipes that read no input (`foldWord`).
    fold: ?Tables.Evaluation = null,
    /// The descriptor-guided operations this body performs on the
    /// descriptor each table word holds (`demandDescriptor`), by word.
    table_demand: std.AutoArrayHashMapUnmanaged(u32, StaticDescs.OpSet) = .empty,
    /// The locals the entry chain defines, which every statement of the
    /// body can read.
    entry_locals: collections.DenseMapUnmanaged(LocalId, void) = .empty,
    /// Whether straight-line statements currently go to the entry chain
    /// (`emitIntoEntry`), whose end is then the current hole.
    emitting_entry: bool = false,
    /// The compile-time root whose entry wrapper this body is: its own
    /// hoisted expression computes its value here rather than reading it.
    own_root: ?checked.ComptimeRootId = null,
    /// Whether this body is a compile-time root's own expression (an entry
    /// wrapper's body that is not a literal's conversion). A failed pattern
    /// test here at a checked exhaustiveness site ends in
    /// `comptime_exhaustiveness_failed`, so compile-time evaluation reports
    /// the site's empirical failure exactly as it does for `.lss` lowering
    /// (`comptimeFailure`).
    comptime_root_body: bool = false,
    /// The generated codec constructors being composed, innermost last
    /// (`codec.composeConstructor`).
    codec_compositions: std.ArrayList(CodecComposition) = .empty,
    /// The overrides of each derived comparison this body has read.
    comparison_overrides: std.AutoHashMapUnmanaged(ComparisonKey, []const Tables.ScopedOverride) = .empty,
    /// The declaration contexts this body has built (`Declaration.serial`).
    declarations_built: u32 = 0,
    /// The dictionaries of evidence nodes being built, innermost first.
    open_dictionaries: ?*OpenDictionary = null,
    /// The dictionary of each evidence node this body has built, for nodes
    /// their type does not determine.
    node_dictionaries: std.AutoHashMapUnmanaged(NodeDictionaryKey, Word) = .empty,
    /// Active immutable callable constructions, reserved before capture edges.
    static_callables: std.ArrayList(StaticCallable) = .empty,
    /// Expressions whose value is built at a row coercion's destination
    /// type rather than their own (design.md "Row Coercion Primitive"), as
    /// their parents read them: for a row-coerced result, the destination of
    /// its coercion.
    destination_types: collections.DenseMapUnmanaged(ExprId, TypeId) = .empty,
    /// The destination each row-coerced result's own value is built at: the
    /// type its coercion produces (`lowerRowCoercion`).
    coerced_destinations: collections.DenseMapUnmanaged(ExprId, TypeId) = .empty,
    /// The join value parameter each branch value of a joined construct
    /// flows to. A tag expression in that position is constructed in the
    /// parameter itself, so the parameter's definition on that path is the
    /// tag construction (design.md "Outcome-Conditioned Argument
    /// Restitution" reads a result discriminant from exactly that shape).
    /// An expression whose value is converted on its way to the join has no
    /// entry.
    value_destinations: collections.DenseMapUnmanaged(ExprId, LocalId) = .empty,
    /// The expressions whose value is the procedure's result, as their
    /// parents read them.
    tail_exprs: collections.DenseMapUnmanaged(ExprId, void) = .empty,
    /// The expressions whose value is the procedure's result or a part of
    /// the record, tuple, tag or nominal value the procedure returns: a
    /// call among them may receive the procedure's reuse allocation
    /// (`handOnReuse`).
    result_exprs: collections.DenseMapUnmanaged(ExprId, void) = .empty,
    /// The direct calls a match being lowered reads at the callee's own
    /// result type (`matchCallDirectly`).
    matched_calls: collections.DenseMapUnmanaged(ExprId, MatchedCall) = .empty,
    /// Set by a call task whose expression is in `result_exprs`, for the
    /// call it finishes next.
    hand_on_armed: bool = false,
    /// The result of the direct call emitted last.
    last_call_result: ?LocalId = null,
    /// The procedure's calls and joins as emitted, for its tail calls.
    tail_calls: lir_core.TailCallBuilder,
    /// The statement emitted last, while nothing follows it.
    last_stmt: ?CFStmtId = null,
    /// How many branching statements (terminals and joins) this body has
    /// emitted.
    branch_count: u32 = 0,
    entry_hole: CFStmtId = undefined,
    hole: ?CFStmtId = null,
    join_points: std.ArrayList(LIR.JoinPoint) = .empty,
    /// What each join of this body carries, by join id.
    join_infos: std.ArrayList(JoinInfo) = .empty,
    merges: std.ArrayList(Merge) = .empty,
    /// The exit joins of the loops being lowered, innermost last.
    loops: std.ArrayList(LoopExit) = .empty,
    next_join: u32 = 0,
    values: std.ArrayList(LocalId) = .empty,
    /// The static data slots of the stored values being restored as parts
    /// (`Task.restore_part`), which no statement of the body reads.
    static_parts: std.ArrayList(LIR.StaticDataId) = .empty,
    tasks: std.ArrayList(Task) = .empty,
    region: base.Region = base.Region.zero(),
    /// The source location `regionLoc` last resolved, with the module and
    /// region it is the location of.
    region_loc: ?struct { module: ModuleIndex, region: base.Region, loc: base.SourceLoc } = null,
    result_local: ?LocalId = null,
    /// An erased worker's reuse argument: the erased-callable allocation a
    /// caller transferred to it (design.md "Destination-Passing Results
    /// and Allocation Reuse"), owned by this body until a packing consumes
    /// it; `reuse_available` says none has yet.
    reuse_arg: ?LocalId = null,
    reuse_available: bool = false,
    /// For the join of each `if` and `match` whose value the body reads,
    /// whether every branch that has jumped to it so far left the reuse
    /// allocation unconsumed. Each branch starts from the availability its
    /// construct's branches start with, so a branch that consumes the
    /// allocation takes it from no other path.
    reuse_at_joins: collections.DenseMapUnmanaged(LIR.JoinPointId, bool) = .empty,
    /// What the transferred allocation holds, which is what this worker's
    /// own function value holds: a dynamic capture record with its
    /// capacity, which a dynamic packing repacks, or the closed capture
    /// layout `static`, which a packing of that same layout repacks.
    reuse_kind: ReuseKind = .none,
    /// Set while packing a closure that is in `result_exprs`: in a step slot
    /// variant, the one packing that fills the loop's step slot (design.md
    /// "Loop Step Slots").
    slot_packing: bool = false,
    /// The `for` loop iterables that are themselves the iterator the loop
    /// steps: the call producing one receives the loop's step slot.
    step_slot_exprs: collections.DenseMapUnmanaged(ExprId, void) = .empty,
    /// Set by a call task whose expression is in `step_slot_exprs`, for the
    /// call it finishes next.
    step_slot_armed: bool = false,

    pub const ReuseKind = lower.ReuseKind;

    /// The reuse argument for a packing emitted in the body, consumed:
    /// later packings start fresh. A step slot is consumed only by the
    /// packing of a result's closure (`slot_packing`), whatever its capture.
    pub fn takeReuse(self: *Builder, kind: enum { dynamic, static }) ?LocalId {
        if (!self.reuse_available or self.emitting_entry) return null;
        switch (self.reuse_kind) {
            .none => return null,
            .dynamic => if (kind != .dynamic) return null,
            .static => if (kind != .static) return null,
            .slot => if (!self.slot_packing) return null,
        }
        self.reuse_available = false;
        return self.reuse_arg;
    }

    /// Record how this step slot variant's body fills its slot.
    fn addSlotFill(self: *Builder, slot_fill: lower.SlotFill) Allocator.Error!void {
        try self.program.worker(self.worker_id).slot_fills.append(self.program.arena.allocator(), slot_fill);
    }

    /// Where the table of a call of `callee` at `inputs` is, for a step slot
    /// handed to it: none, a word of this worker's table when it reads this
    /// worker's inputs, or the static table it folds to.
    fn slotTable(self: *Builder, callee: WorkerId, inputs: []const Word) Allocator.Error!lower.SlotTable {
        if (inputs.len == 0 and self.program.inputCount(callee) == 0) return .none;
        const word = try self.tableWord(callee, inputs);
        const id = switch (word) {
            .static => |value| return .{ .static = staticTableNode(value) },
            .recipe => |named| self.recipes.resolve(named),
        };
        if (!try self.readsInputs(id)) return .{ .static = staticTableNode(try self.foldWord(id)) };
        // The call reads the table from where this worker holds it, which
        // the call's own arguments materialize next in either case.
        _ = try self.materialize(word);
        return switch (self.recipes.get(id)) {
            .input => |index| .{ .word = index },
            .scope_table, .inherited, .desc, .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => .{
                .word = @intCast(self.program.inputCount(self.worker_id) + (std.mem.findScalar(Tables.RecipeId, self.slots.items, id) orelse invariant("a hand-on table read from this worker's table has no slot of it"))),
            },
        };
    }

    /// The static table a folded table word names.
    fn staticTableNode(word: StaticDescs.CaptureWord) u32 {
        return switch (word) {
            .table => |table| table,
            .desc, .scoped_desc, .callable, .node, .zero, .int => invariant("a callee's type table folded to a word that is no table"),
        };
    }

    /// Hand this body's unconsumed reuse allocation to a direct call of
    /// `callee.*` whose result `ret` holds exactly one erased-callable
    /// slot: `callee.*` becomes the callee's variant that receives an
    /// allocation of this body's reuse kind as its last argument, which is
    /// returned. Only a local procedure only direct calls reach, or a
    /// top-level procedure's template this lowering defines, has such
    /// variants (`Program.takesReuse`).
    ///
    /// A step slot is handed to the callee's step slot variant
    /// (`Program.slotVariant`), imported ones included, and the hand-on is
    /// recorded as one way this body fills it, with the callee's table at
    /// `inputs`.
    pub fn handOnReuse(self: *Builder, hand_on: bool, callee: *WorkerId, ret: TypeId, inputs: []const Word) Allocator.Error!?LocalId {
        if (!hand_on or !self.reuse_available or self.emitting_entry or self.reuse_kind == .none) return null;
        if (try self.program.converter().erasedResultSlots(ret) != .single) return null;
        if (self.reuse_kind == .slot) {
            const variant = try self.program.slotVariant(callee.*) orelse return null;
            // A call of this body's own procedure fills the slot as this
            // body does.
            if (!self.isSelf(variant)) try self.addSlotFill(.{ .via = .{ .callee = variant, .table = try self.slotTable(variant, inputs) } });
            callee.* = variant;
        } else {
            if (!self.program.takesReuse(callee.*)) return null;
            callee.* = try self.program.reuseVariant(callee.*, self.reuse_kind);
        }
        self.reuse_available = false;
        return self.reuse_arg;
    }

    /// The step slot a loop hands to the direct call of `callee.*` producing
    /// its iterator, whose result `ret` holds exactly one erased-callable
    /// slot, with its table at `inputs` (design.md "Loop Step Slots"):
    /// `callee.*` becomes its step slot variant. Null when it has none, or
    /// when its table reads this worker's inputs, which leave the slot's
    /// size unknown until run time.
    fn handOnStepSlot(self: *Builder, callee: *WorkerId, ret: TypeId, inputs: []const Word) Allocator.Error!?LocalId {
        if (self.emitting_entry) return null;
        if (try self.program.converter().erasedResultSlots(ret) != .single) return null;
        // A call of this worker at its own inputs reads the table this
        // worker holds, which is known only at run time.
        if (self.isSelf(callee.*) and self.table_local != null and self.isOwnInputs(inputs)) return null;
        // A slot variant takes its original's inputs, so the original's
        // table decides before the variant is made.
        const table = try self.slotTable(callee.*, inputs);
        switch (table) {
            .none, .static => {},
            .word => return null,
        }
        const variant = try self.program.slotVariant(callee.*) orelse return null;
        const slot = try self.closedLocal(try self.erasedLayout());
        try self.emitDyn(slot, .{ .erased_slot = .{ .capacity = 0 } });
        const stmt = self.last_stmt orelse invariant("a step slot's statement was not the last emitted");
        try self.program.step_slots.append(self.allocator, .{ .stmt = stmt, .callee = variant, .table = table });
        callee.* = variant;
        return slot;
    }

    /// Record `root` and every expression whose value is a part of its
    /// value as a result: a block's final expression, every branch of an
    /// `if` or `match`, and the parts of a record, tuple, tag or nominal
    /// value (`result_exprs`).
    fn markResultExprs(self: *Builder, root: ExprId) Allocator.Error!void {
        var pending: std.ArrayList(ExprId) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, root);
        while (pending.pop()) |expr| {
            try self.result_exprs.put(self.allocator, expr, {});
            switch (self.bodies().exprDataKind(expr)) {
                .block => try pending.append(self.allocator, self.bodies().exprDataOf(expr, .block).final_expr),
                .if_ => {
                    const if_ = self.bodies().exprDataOf(expr, .if_);
                    for (if_.branches) |branch| try pending.append(self.allocator, self.bodies().ifBranch(branch).body);
                    try pending.append(self.allocator, if_.final_else);
                },
                .match_ => for (self.bodies().exprDataOf(expr, .match_).branches) |branch| try pending.append(self.allocator, self.bodies().matchBranch(branch).value),
                .tag => try pending.appendSlice(self.allocator, self.bodies().exprDataOf(expr, .tag).args),
                .tuple => try pending.appendSlice(self.allocator, self.bodies().exprDataOf(expr, .tuple)),
                .record => for (self.bodies().exprDataOf(expr, .record).fields) |field| try pending.append(self.allocator, self.bodies().recordField(field).value),
                .nominal => try pending.append(self.allocator, self.bodies().exprDataOf(expr, .nominal).backing_expr),
                .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .call, .empty_record, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
            }
        }
    }

    /// The reuse parameter of an erased worker: the trailing argument the
    /// uniform erased-callable ABI passes, after the capture pointer.
    pub fn beginReuseArg(self: *Builder, kind: ReuseKind) Allocator.Error!LocalId {
        const reuse = try self.closedLocal(try self.erasedLayout());
        self.reuse_arg = reuse;
        self.reuse_kind = kind;
        self.reuse_available = kind != .none;
        return reuse;
    }

    /// Finish an erased worker's procedure: its arguments are `args`, then
    /// the capture pointer and the reuse argument, which the procedure's
    /// markers name.
    pub fn finishErasedProc(self: *Builder, entry: CFStmtId, body_start: CFStmtId, args: []const LocalId, ret_layout: layout.Idx, capture_ptr: LocalId) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const reuse = self.reuse_arg orelse invariant("an erased worker finished without its reuse argument");
        const all = try std.mem.concat(self.allocator, LocalId, &.{ args, &.{ capture_ptr, reuse } });
        defer self.allocator.free(all);
        try self.finishProc(entry, body_start, all, ret_layout);
        const proc = self.store.getProcSpecPtr(worker.proc);
        proc.erased_capture_arg = .of(capture_ptr);
        proc.erased_reuse_arg = .of(reuse);
        proc.abi = .erased_record;
    }

    pub fn init(program: *Program, id: WorkerId) Allocator.Error!Builder {
        const worker = program.worker(id);
        try program.module(worker.module).bodies().demandIndex();
        // An integer list worker's body, and its lambdas', is lowered with
        // the list item variable bound to its integer type (design.md
        // "Pre-Specialized Integer List Workers"): every value of the item
        // type is static.
        const env = (try program.scopeEnv(id)).*;
        return .{
            .program = program,
            .allocator = program.allocator,
            .worker_id = id,
            .module = worker.module,
            .view = program.module(worker.module),
            .env = env,
            .store = &program.result.store,
            .body_mark = program.result.store.bodyMark(),
            .tail_calls = lir_core.TailCallBuilder.init(program.allocator, worker.proc),
            .recipes = Tables.Recipes.init(program.allocator),
        };
    }

    pub fn deinit(self: *Builder) void {
        self.frame_locals.deinit(self.allocator);
        self.after_frame_locals.deinit(self.allocator);
        self.binders.deinit(self.allocator);
        self.alias_scopes.deinit(self.allocator);
        self.declared_captures.deinit(self.allocator);
        self.root_thunks.deinit(self.allocator);
        if (self.own_literals) |*own| own.deinit(self.allocator);
        self.unentered_scopes.deinit(self.allocator);
        self.type_descs.deinit(self.allocator);
        self.product_shapes.deinit(self.allocator);
        self.constant_slots.deinit(self.allocator);
        self.static_parts.deinit(self.allocator);
        self.recipes.deinit();
        self.requirement_dictionaries.deinit(self.allocator);
        self.recipe_locals.deinit(self.allocator);
        self.static_word_locals.deinit(self.allocator);
        self.desc_recipes.deinit(self.allocator);
        self.override_words.deinit(self.allocator);
        self.slots.deinit(self.allocator);
        self.reads_inputs.deinit(self.allocator);
        if (self.fold) |*fold| fold.deinit();
        self.table_demand.deinit(self.allocator);
        self.entry_locals.deinit(self.allocator);
        self.codec_compositions.deinit(self.allocator);
        self.comparison_overrides.deinit(self.allocator);
        self.node_dictionaries.deinit(self.allocator);
        self.static_callables.deinit(self.allocator);
        self.join_points.deinit(self.allocator);
        self.join_infos.deinit(self.allocator);
        self.destination_types.deinit(self.allocator);
        self.coerced_destinations.deinit(self.allocator);
        self.value_destinations.deinit(self.allocator);
        self.tail_exprs.deinit(self.allocator);
        self.result_exprs.deinit(self.allocator);
        self.matched_calls.deinit(self.allocator);
        self.step_slot_exprs.deinit(self.allocator);
        self.reuse_at_joins.deinit(self.allocator);
        self.tail_calls.deinit();
        self.merges.deinit(self.allocator);
        self.loops.deinit(self.allocator);
        self.values.deinit(self.allocator);
        self.tasks.deinit(self.allocator);
    }

    pub fn currentWorker(self: *Builder) *lower.Worker {
        return self.program.worker(self.worker_id);
    }

    pub fn bodies(self: *const Builder) *const checked.CheckedBodies {
        return self.view.bodies();
    }

    /// The inline-expect mode the program's divergence data is read in.
    pub fn inlineExpectMode(self: *const Builder) checked.InlineExpectMode {
        return switch (self.program.input.inline_expects) {
            .run => .run,
            .omit => .omit,
        };
    }

    // -- Locals --

    pub fn addLocal(self: *Builder, local: LIR.Local) Allocator.Error!LocalId {
        const id = try self.store.addLocal(local);
        try self.frame_locals.append(self.allocator, id);
        return id;
    }

    pub fn closedLocal(self: *Builder, layout_idx: layout.Idx) Allocator.Error!LocalId {
        return self.addLocal(.{ .layout_idx = layout_idx });
    }

    /// Whether `local`'s layout can hold refcounted data: a dynamic local
    /// always can, since its descriptor decides at runtime.
    fn holdsRefcounted(self: *Builder, local: LocalId) bool {
        const layouts = &self.program.result.layouts;
        return layouts.layoutContainsRefcounted(layouts.getLayout(self.store.getLocal(local).layout_idx));
    }

    /// Payload `payload_index` of the active tag of the dynamic tag union
    /// `union_value`, the tag at position `variant` among its union's tags, into
    /// `target`; `only` is set when that payload is its tag's only one. A
    /// tag's only payload that can hold refcounted data is the whole active
    /// variant, so it is read as an ownership-complete tag payload read of
    /// the union (`tag_payload_struct`) into independent frame storage: ARC can
    /// move the union's unit into it and take its fields. Any other payload
    /// is a component address borrowed from the union.
    pub fn readDynamicTagPayloadInto(self: *Builder, target: LocalId, union_value: LocalId, desc: LocalId, variant: usize, payload_index: u32, only: bool, payload_ty: TypeId) Allocator.Error!void {
        // A product payload, through its nominal wrappers, stays inline even
        // on a size cycle: the committed layout puts recursion boxes in its
        // fields instead.
        const product = try self.program.layouts.isProduct(payload_ty);
        // A payload whose slot some instantiation stores in a recursion box
        // moves out whole, and the read that moves it releases the box. A
        // product would give up its fields one at a time through a view of
        // that box instead, so such a payload stays a borrowed component.
        const stored_inline = product or try self.program.layouts.alwaysInlineComponent(payload_ty);
        const target_local = self.store.getLocal(target);
        const moves_whole = target_local.product == .none and self.program.result.layouts.getLayout(target_local.layout_idx).tag != .struct_;
        if (only and self.holdsRefcounted(target) and (stored_inline or moves_whole)) {
            if (self.store.localDyn(target)) |dyn| {
                if (dyn.storage == .view) self.store.getLocalPtr(target).dyn_storage = .frame;
            }
            const index: layout.VariantIndex = @intCast(variant);
            return self.emitLinear(.{ .assign_ref = .{
                .target = target,
                .op = LIR.RefOp.tagPayloadStruct(union_value, index, index),
                .extra = try self.store.addOptionalStmtRow(LIR.RefExtra, .{ .payload_boxable = !stored_inline }),
                .next = undefined,
            } });
        }
        try self.emitDyn(target, .{ .tag_payload_addr = .{ .base = union_value, .desc = desc, .payload_index = payload_index } });
    }

    /// A local holding a value of `ty`: an ordinary local of its committed
    /// layout when `ty` is closed, otherwise a dynamic local of `storage`.
    pub fn localOf(self: *Builder, ty: TypeId, storage: LIR.DynStorage) Allocator.Error!LocalId {
        if (try self.closed(ty)) return self.closedLocal(try self.program.layouts.layoutOf(ty));
        const desc = try self.descOf(ty);
        return self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = desc, .storage = storage }, .product = try self.productShape(ty) });
    }

    /// Preserve checked product ownership without inventing a byte layout.
    /// The row is shared by locals of this type in this worker. Descriptors
    /// are already prepared at entry; ARC never discovers types or offsets.
    /// An open row's record has a field per field its row names and a last
    /// field holding the rest of the record (`LIR.ProductShape.positions`).
    fn productShape(self: *Builder, ty: TypeId) Allocator.Error!LIR.StmtRowId(LIR.ProductShape) {
        if (self.product_shapes.get(ty)) |shape| return shape;
        const structural = try self.structuralType(ty);
        const rest: ?TypeId = switch (self.program.store.get(structural)) {
            .record => |record| record.ext.get(),
            .tuple => null,
            .primitive, .empty_record, .tag_union, .list, .box, .nominal, .function, .variable => return .none,
        };
        const named = try self.structComponentTypes(structural);
        defer self.allocator.free(named);
        const components = if (rest) |rest_ty| try std.mem.concat(self.allocator, TypeId, &.{ named, &.{rest_ty} }) else try self.allocator.dupe(TypeId, named);
        defer self.allocator.free(components);
        // A field whose slot some instantiation stores in a recursion box
        // is marked boxable: a field read opens the box, so a take of the
        // field also releases the box it leaves behind. ARC moves or
        // releases such a field whole, never one of its slots through the
        // box, so a committed struct field keeps all its slots together.
        const boxable = try self.allocator.alloc(u32, components.len);
        defer self.allocator.free(boxable);
        var any_boxable = false;
        for (named, boxable[0..named.len]) |component, *mark| {
            const is_boxable = !try self.program.layouts.alwaysInlineComponent(component);
            mark.* = @intFromBool(is_boxable);
            if (is_boxable) any_boxable = true;
        }
        // The rest is the record's own bytes, never in a box of its own.
        if (rest != null) boxable[named.len] = 0;
        const positions: []const LocalId = if (rest != null) try self.openRowPositions(structural) else &.{};
        defer self.allocator.free(positions);
        const shape = try self.productShapeFields(0, components, if (any_boxable) boxable else &.{}, positions);
        try self.product_shapes.put(self.allocator, ty, shape);
        return shape;
    }

    /// Ownership fields of a complete product, in field-index order. Leading
    /// ABI words are opaque, non-owning fields; offsets still come from the
    /// producer's record descriptor, never from this ownership row.
    fn productShapeFields(self: *Builder, leading: usize, components: []const TypeId, boxable: []const u32, positions: []const LocalId) Allocator.Error!LIR.StmtRowId(LIR.ProductShape) {
        const count = leading + components.len;
        const field_layouts = try self.allocator.alloc(u32, count);
        defer self.allocator.free(field_layouts);
        const descriptors = try self.allocator.alloc(LocalId, count);
        defer self.allocator.free(descriptors);
        const slots = try self.allocator.alloc(u32, count + 1);
        defer self.allocator.free(slots);
        slots[0] = 0;
        if (leading != 0) {
            const descriptor = try self.closedLocal(.opaque_ptr);
            const slot = try self.program.static_descs.opaqueWordSlot();
            try self.emitEntry(.{ .assign_literal = .{ .target = descriptor, .value = .{ .static_data = .{ .id = slot } }, .next = undefined } });
            try self.constant_slots.put(self.allocator, descriptor, slot);
            for (0..leading) |index| {
                field_layouts[index] = @backingInt(layout.Idx.opaque_ptr);
                descriptors[index] = descriptor;
                slots[index + 1] = slots[index];
            }
        }
        for (components, field_layouts[leading..], descriptors[leading..], leading..) |component, *field_layout, *descriptor, index| {
            // An open row's rest is the record's own bytes, which its
            // descriptor, the last position, reads.
            const rest = positions.len != 0 and index + 1 == count;
            const field = if (!rest and try self.closed(component)) try self.program.layouts.layoutOf(component) else try self.program.result.layouts.dynamicLayout();
            field_layout.* = @backingInt(field);
            slots[index + 1] = slots[index] + self.program.result.layouts.ownershipSlotCount(field);
            descriptor.* = if (rest) positions[positions.len - 1] else try self.descOf(component);
        }
        return try self.store.addStmtRow(LIR.ProductShape, .{
            .layouts = try self.store.addU32Span(field_layouts),
            .slots = try self.store.addU32Span(slots),
            .descriptors = try self.store.addLocalSpan(descriptors),
            .boxable = try self.store.addU32Span(boxable),
            .positions = try self.store.addLocalSpan(positions),
        });
    }

    /// The positions of the open row's record `ty`: each named field's
    /// descriptor position, then the descriptor of its rest, the record's
    /// own with those fields as padding (`LIR.ProductShape.positions`).
    /// They are read at entry, as the shape's descriptors are.
    fn openRowPositions(self: *Builder, ty: TypeId) Allocator.Error![]LocalId {
        const record = switch (self.program.store.get(ty)) {
            .record => |record| record,
            .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("an open row's shape is asked of a type that is not a record"),
        };
        const fields = self.program.store.fieldSpan(record.fields);
        const positions = try self.allocator.alloc(LocalId, fields.len + 1);
        errdefer self.allocator.free(positions);
        const names = try self.allocator.alloc(types.NameId, fields.len);
        defer self.allocator.free(names);
        for (fields, names) |field, *name| name.* = field.name;
        for (fields, positions[0..fields.len]) |field, *position| {
            position.* = switch (try self.fieldIndex(ty, field.name)) {
                .local => |local| local,
                .immediate => |value| blk: {
                    const local = try self.closedLocal(.u32);
                    try self.emitEntry(.{ .assign_literal = .{ .target = local, .value = .{ .i64_literal = .{ .value = value, .layout_idx = .u32 } }, .next = undefined } });
                    break :blk local;
                },
            };
        }
        positions[fields.len] = try self.materialize(.{ .recipe = try self.recipes.intern(.{ .rest_desc = .{
            .desc = try self.descWord(ty),
            .names = names,
        } }) });
        return positions;
    }

    /// Whether values of `ty` have one committed layout (see
    /// `Converter.representationClosed`).
    pub fn closed(self: *Builder, ty: TypeId) Allocator.Error!bool {
        return self.program.converter().representationClosed(ty);
    }

    pub fn convert(self: *Builder, ty: checked.CheckedTypeId) Allocator.Error!TypeId {
        const positions = self.env.positions orelse return self.program.converter().convert(self.module, ty, self.env);
        const memo = &self.program.scope_conversions;
        if (memo.env != positions or memo.module != self.module) {
            memo.types.clearRetainingCapacity();
            memo.env = positions;
            memo.module = self.module;
        }
        if (memo.types.get(ty)) |known| return known;
        const converted = try self.program.converter().convert(self.module, ty, self.env);
        (try memo.types.getOrPut(self.program.allocator, ty)).value_ptr.* = converted;
        return converted;
    }

    /// The type of `expr`'s own value.
    pub fn exprType(self: *Builder, expr: ExprId) Allocator.Error!TypeId {
        const own = try self.convert(self.bodies().exprType(expr));
        // A value flowing to a destination of the same shape is built at the
        // destination's type; a diverging value's own type can differ in
        // shape, and it builds nothing. A value no construction builds
        // keeps its own type and is re-tagged into its destination
        // (`retagTarget`).
        if (self.ownDestination(expr)) |destination| {
            if (try self.retagTarget(expr, own) != null) return own;
            if (try types.compatible(self.allocator, &self.program.store, own, destination)) return destination;
        }
        return own;
    }

    /// The type `expr`'s parent reads its value at: the type its row
    /// coercion produces when checking recorded one, which converts the
    /// value as a read does (`retagInto`), and its own value's type
    /// otherwise.
    pub fn valueType(self: *Builder, expr: ExprId) Allocator.Error!TypeId {
        const wide = self.bodies().rowCoercion(expr) orelse return try self.exprType(expr);
        const own = try self.convert(wide);
        if (self.destination_types.get(expr)) |destination| {
            if (try self.retagInto(own, destination) != null) return own;
            if (try types.compatible(self.allocator, &self.program.store, own, destination)) return destination;
        }
        return own;
    }

    /// The destination `expr`'s own value is built at, if any: its
    /// coercion's type for a row-coerced result, and the destination its
    /// parent gives it otherwise.
    fn ownDestination(self: *Builder, expr: ExprId) ?TypeId {
        if (self.bodies().rowCoercion(expr) != null) return self.coerced_destinations.get(expr);
        return self.destination_types.get(expr);
    }

    /// Whether `expr`'s own value is the procedure's result. A row-coerced
    /// result is built at its coercion's row, so it is the procedure's result
    /// unless its destination converts it (`lowerRowCoercion`).
    pub fn isTail(self: *Builder, expr: ExprId) bool {
        return self.tail_exprs.contains(expr);
    }

    /// Whether tail `if` or `match` expression `construct` returns a closed
    /// tag that every one of its branches constructs. Such a construct joins
    /// its branches and returns the join's value parameter, so the procedure
    /// returns one local whose definition on each path is that path's tag
    /// construction (design.md "Outcome-Conditioned Argument Restitution").
    /// No branch ends in a call, so no tail call is given up.
    fn returnsConstructedTag(self: *Builder, construct: ExprId) Allocator.Error!bool {
        if (self.result_local != null) return false;
        switch (self.bodies().exprDataKind(construct)) {
            .if_ => {
                const if_ = self.bodies().exprDataOf(construct, .if_);
                for (if_.branches) |branch| if (!self.constructsTag(self.bodies().ifBranch(branch).body)) return false;
                if (!self.constructsTag(if_.final_else)) return false;
            },
            .match_ => for (self.bodies().exprDataOf(construct, .match_).branches) |branch| {
                if (!self.constructsTag(self.bodies().matchBranch(branch).value)) return false;
            },
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => unreachable, // only an `if` or a `match` asks how its branches return
        }
        const ty = try self.exprType(construct);
        if (!try self.closed(ty)) return false;
        return self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(ty)).tag == .tag_union;
    }

    /// Whether the value of `expr` is a tag expression's own construction:
    /// a tag, a nominal constructed from one, or a block ending in either.
    fn constructsTag(self: *Builder, expr: ExprId) bool {
        var current = expr;
        while (true) switch (self.bodies().exprDataKind(current)) {
            .tag, .zero_argument_tag => return true,
            .block => current = self.bodies().exprDataOf(current, .block).final_expr,
            .nominal => return switch (self.bodies().exprDataKind(self.bodies().exprDataOf(current, .nominal).backing_expr)) {
                .tag, .zero_argument_tag => true,
                .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .nominal, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => false,
            },
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return false,
        };
    }

    /// The destination a value of expression `expr` (of its own type `own`)
    /// is converted into: an expression that produces its value rather than
    /// building it (a read or a call) has the representation of its own
    /// type, which differs from its destination's where the destination
    /// widens a row of it (design.md "Row Coercion Primitive", "Sealed
    /// Result Rows").
    pub fn retagTarget(self: *Builder, expr: ExprId, own: TypeId) Allocator.Error!?TypeId {
        const destination = self.ownDestination(expr) orelse return null;
        if (destination == own) return null;
        switch (self.bodies().exprDataKind(expr)) {
            .block, .if_, .match_, .nominal, .dbg, .tag, .zero_argument_tag, .record, .empty_record, .tuple, .list, .empty_list, .numeral, .str_segment, .str, .interpolation, .lambda, .closure, .runtime_error, .crash, .return_ => return null,
            .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .call, .binop, .unary_minus, .field_access, .dispatch_call, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .expect_err, .expect, .ellipsis, .anno_only, .break_, .for_, .hosted_lambda, .run_low_level => {},
        }
        return try self.retagInto(own, destination);
    }

    /// The destination a value of type `own` produced rather than built is
    /// converted into, or null when the two need no conversion.
    fn retagInto(self: *Builder, own: TypeId, destination: TypeId) Allocator.Error!?TypeId {
        if (destination == own) return null;
        // Two closed types committing one layout need no conversion.
        if (try self.closed(own) and try self.closed(destination) and try self.program.layouts.layoutOf(own) == try self.program.layouts.layoutOf(destination)) return null;
        return destination;
    }

    /// The type a read of a stored constant restores its value at: the
    /// read's own, closed type, converted into its destination where that
    /// widens it, or else the type `exprType` gives it.
    pub fn constReadType(self: *Builder, expr: ExprId) Allocator.Error!TypeId {
        const own = try self.convert(self.bodies().exprType(expr));
        if (self.program.store.isClosed(own)) return own;
        return try self.exprType(expr);
    }

    /// The source region of the CIR node `raw_node` of this body's module.
    fn nodeRegion(self: *Builder, raw_node: u32) base.Region {
        return self.bodies().env.store.getNodeRegion(@fromBackingInt(raw_node));
    }

    pub fn patternType(self: *Builder, pattern: PatternId) Allocator.Error!TypeId {
        return self.convert(self.bodies().patternType(pattern));
    }

    // -- Statements --

    pub fn origin(self: *Builder, kind: LIR.OriginKind) LIR.StmtOrigin {
        return .{
            .loc = self.regionLoc(),
            .region = self.region,
            .inline_scope = LIR.InlineScopeId.none,
            .kind = kind,
        };
    }

    /// Locate the worker's procedure where its function is defined: the
    /// lambda it was written as, or the expression a worker that is not a
    /// lambda evaluates, as the specialized lowering locates a procedure
    /// (`Mono.Def.decl_loc`). Debug info names this as the procedure's
    /// declaration and scopes the body's statements to its file; glue
    /// workers, with no source definition, stay unlocated.
    fn locateProc(self: *Builder, definition: ExprId) void {
        const loc = self.program.sourceLoc(self.module, self.bodies().exprRegion(definition));
        self.store.setProcLoc(self.currentWorker().proc, loc);
    }

    /// The source location of the current region, resolved once for a run
    /// of statements lowered from one region rather than once per statement.
    fn regionLoc(self: *Builder) base.SourceLoc {
        if (self.region_loc) |known| {
            if (known.module == self.module and known.region.eq(self.region)) return known.loc;
        }
        const loc = self.program.sourceLoc(self.module, self.region);
        self.region_loc = .{ .module = self.module, .region = self.region, .loc = loc };
        return loc;
    }

    /// What a failed pattern test at checked exhaustiveness site
    /// `checked_site` reports. In a compile-time root's own body, outside
    /// every function it builds, it fails as the empirical failure of the
    /// site, as Monotype's lowering of the body does, and the program records
    /// the site beside the procedure (design.md "Compile-Time Failure
    /// Sites"); elsewhere it is a runtime error.
    pub fn comptimeFailure(self: *Builder, checked_site: ?checked.CheckedExhaustivenessSiteId) Allocator.Error!?Match.ComptimeFailure {
        if (!self.comptime_root_body) return null;
        const owner = self.program.lowering_module_ids[@backingInt(self.module)];
        if (checked_site) |site| {
            const record = self.view.view.exhaustiveness_sites.get(site);
            const kind: LIR.ComptimeSiteKind = switch (record.kind) {
                .match => .match,
                .destructure => .destructure,
            };
            _ = try self.program.result.addComptimeSite(kind, owner, record.region, site, self.currentWorker().proc);
        }
        return .{ .owner = owner, .checked_site = checked_site };
    }

    pub fn newHole(self: *Builder) Allocator.Error!CFStmtId {
        return self.store.addCFStmt(.runtime_error, self.origin(.lowering_glue));
    }

    /// Replace `hole` with `stmt`.
    pub fn fill(self: *Builder, hole: CFStmtId, stmt: LIR.CFStmt, kind: LIR.OriginKind) Allocator.Error!void {
        try self.store.replaceCFStmt(hole, stmt, self.origin(kind));
        self.store.noteStmtShapes(stmt);
    }

    /// The hole the next statement goes into. Code after a diverging
    /// statement is unreachable; it is still emitted, into a hole nothing
    /// reaches.
    pub fn currentHole(self: *Builder) Allocator.Error!CFStmtId {
        if (self.hole) |hole| return hole;
        const hole = try self.newHole();
        self.hole = hole;
        return hole;
    }

    /// Emit a straight-line statement built by `make(next)`.
    pub fn emitLinear(self: *Builder, stmt: LIR.CFStmt) Allocator.Error!void {
        const hole = try self.currentHole();
        const next = try self.newHole();
        var linked = stmt;
        setNext(&linked, next);
        try self.fill(hole, linked, .source);
        self.hole = next;
        self.last_stmt = hole;
    }

    /// Emit a terminal statement; nothing follows it.
    pub fn emitTerminal(self: *Builder, stmt: LIR.CFStmt) Allocator.Error!void {
        const hole = try self.currentHole();
        try self.fill(hole, stmt, .source);
        self.hole = null;
        self.branch_count += 1;
    }

    pub fn emitEntry(self: *Builder, stmt: LIR.CFStmt) Allocator.Error!void {
        if (definedLocal(stmt)) |target| try self.entry_locals.put(self.allocator, target, {});
        if (self.emitting_entry) return try self.emitLinear(stmt);
        const next = try self.newHole();
        var linked = stmt;
        setNext(&linked, next);
        try self.fill(self.entry_hole, linked, .scaffold);
        self.entry_hole = next;
    }

    /// The local a straight-line statement defines, if any.
    fn definedLocal(stmt: LIR.CFStmt) ?LocalId {
        return switch (stmt) {
            inline .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => |payload| blk: {
                const Payload = @TypeOf(payload);
                if (@typeInfo(Payload) != .@"struct" or !@hasField(Payload, "target")) break :blk null;
                if (@TypeOf(payload.target) != LocalId) break :blk null;
                break :blk payload.target;
            },
        };
    }

    /// Run `emit` (a function of `self` emitting straight-line statements)
    /// with its statements going to the entry chain, and record the locals
    /// they define as entry locals.
    pub fn emitIntoEntry(self: *Builder, comptime emit: anytype, args: anytype) Allocator.Error!LocalId {
        if (self.emitting_entry) {
            const nested = try @call(.auto, emit, .{self} ++ args);
            try self.entry_locals.put(self.allocator, nested, {});
            return nested;
        }
        const saved_hole = self.hole;
        const saved_last = self.last_stmt;
        self.hole = self.entry_hole;
        self.emitting_entry = true;
        const result = try @call(.auto, emit, .{self} ++ args);
        self.emitting_entry = false;
        self.entry_hole = self.hole orelse invariant("an entry-chain emission diverged");
        self.hole = saved_hole;
        self.last_stmt = saved_last;
        try self.entry_locals.put(self.allocator, result, {});
        return result;
    }

    pub fn setNext(stmt: *LIR.CFStmt, next: CFStmtId) void {
        switch (stmt.*) {
            inline .init_uninitialized,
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
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .dyn,
            => |*s| s.next = next,
            .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => invariant("asked to link the successor of a non-linear statement"),
        }
    }

    pub fn emitLowLevel(self: *Builder, target: LocalId, op: LIR.LowLevel, args: []const LocalId) Allocator.Error!void {
        try self.emitLinear(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.store.addRcEffect(op.rcEffect()),
            .args = try self.store.addLocalSpan(args),
            .next = undefined,
        } });
    }

    pub fn emitDyn(self: *Builder, target: ?LocalId, op: LIR.DynOp) Allocator.Error!void {
        try self.emitLinear(.{ .dyn = .{ .target = target, .data = try self.store.addStmtRow(LIR.DynOp, op), .next = undefined } });
    }

    pub fn freshJoin(self: *Builder) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(self.next_join);
        self.next_join += 1;
        return id;
    }

    /// How a merge ends: at a join whose parameters carry the binders' values
    /// out, or in tail position, where every branch returns and the merge
    /// only restores the binders' starting values for each branch.
    pub const MergeEnd = enum { joined, tail };

    /// Those of a construct's reassigned binders that are bound here, where
    /// the construct starts. One that isn't is declared inside it, and goes
    /// out of scope with it.
    fn boundBinders(self: *Builder, plan_binders: []const BinderId) Allocator.Error![]const BinderId {
        var bound: std.ArrayList(BinderId) = .empty;
        for (plan_binders) |binder| {
            if (self.binders.contains(binder)) try bound.append(self.program.arena.allocator(), binder);
        }
        return bound.items;
    }

    /// Start a merge of `binders`, recording their current values.
    pub fn beginMerge(self: *Builder, plan_binders: []const BinderId, end: MergeEnd) Allocator.Error!?MergeId {
        const arena = self.program.arena.allocator();
        const binders = try self.boundBinders(plan_binders);
        if (binders.len == 0) return null;
        const pre = try arena.alloc(LocalId, binders.len);
        for (binders, pre) |binder, *before| before.* = self.binders.get(binder).?;
        const params: []LocalId = switch (end) {
            .tail => &.{},
            .joined => blk: {
                const params = try arena.alloc(LocalId, binders.len);
                for (pre, params) |before, *param| param.* = try self.mergedVersionLocal(before);
                break :blk params;
            },
        };
        const id: MergeId = @intCast(self.merges.items.len);
        try self.merges.append(self.allocator, .{ .binders = binders, .pre = pre, .params = params });
        return id;
    }

    /// Declare a join carrying an optional value and a merge's binders; the
    /// builder continues in its remainder. Returns the join's body hole.
    pub fn declareMergeJoin(self: *Builder, id: LIR.JoinPointId, value: ?LocalId, merge: ?MergeId) Allocator.Error!CFStmtId {
        var params: std.ArrayList(LocalId) = .empty;
        defer params.deinit(self.allocator);
        if (value) |local| try params.append(self.allocator, local);
        if (merge) |m| try params.appendSlice(self.allocator, self.merges.items[m].params);
        const index = @backingInt(id);
        while (self.join_infos.items.len <= index) try self.join_infos.append(self.allocator, .{ .value = .none, .merge = .none });
        self.join_infos.items[index] = .{ .value = .of(value), .merge = .of(merge) };
        return try self.declareJoin(id, params.items);
    }

    /// A fresh frame local for another version of a merged binder whose
    /// version `before` is.
    fn mergedVersionLocal(self: *Builder, before: LocalId) Allocator.Error!LocalId {
        var local = self.store.getLocal(before);
        if (local.dyn) |*dyn| {
            dyn.storage = .frame;
        }
        return try self.addLocal(local);
    }

    /// For each guarded branch of a match merging `merge`, a local per merged
    /// binder its guard reassigns (the guard's checked state merge plan).
    fn reserveGuardVersions(self: *Builder, state: *Match.State, match: @FieldType(bodies_mod.ExprData, "match_"), merge: MergeId) Allocator.Error!void {
        const m = self.merges.items[merge];
        const arena = state.arena.allocator();
        for (match.branches) |branch_idx| {
            const branch = self.bodies().matchBranch(branch_idx);
            const guard = branch.guard orelse continue;
            const reassigned = try self.bodies().stateMergeBinders(guard);
            var versions: std.ArrayList(GuardVersion) = .empty;
            for (m.binders, m.pre) |binder, before| {
                if (std.mem.findScalar(BinderId, reassigned, binder) == null) continue;
                try versions.append(arena, .{ .binder = binder, .local = try self.mergedVersionLocal(before) });
            }
            if (versions.items.len == 0) continue;
            try state.guard_versions.put(arena, guard, versions.items);
            try state.guard_versions.put(arena, branch.value, versions.items);
        }
    }

    /// Record the merge's binders' current values as where its next
    /// branches start.
    pub fn markMergeStart(self: *Builder, merge: MergeId) void {
        const m = self.merges.items[merge];
        for (m.binders, m.pre) |binder, *start| {
            start.* = self.binders.get(binder) orelse invariant("a merged binder went out of scope inside its construct");
        }
    }

    pub fn restoreMerge(self: *Builder, merge: MergeId) Allocator.Error!void {
        const m = self.merges.items[merge];
        for (m.binders, m.pre) |binder, value| try self.binders.put(self.allocator, binder, value);
    }

    pub fn enterMerge(self: *Builder, merge: MergeId) Allocator.Error!void {
        const m = self.merges.items[merge];
        if (m.params.len != m.binders.len) invariant("a merge in tail position carries no binder out");
        for (m.binders, m.params) |binder, value| try self.binders.put(self.allocator, binder, value);
    }

    /// Declare join `id` with `params` here; continue in its remainder, and
    /// return the hole of its body.
    pub fn declareJoin(self: *Builder, id: LIR.JoinPointId, params: []const LocalId) Allocator.Error!CFStmtId {
        self.branch_count += 1;
        const hole = try self.currentHole();
        const body = try self.newHole();
        const remainder = try self.newHole();
        const span = try self.store.addLocalSpan(params);
        try self.fill(hole, .{ .join = .{ .id = id, .params = span, .body = body, .remainder = remainder } }, .lowering_glue);
        try self.join_points.append(self.allocator, .{ .id = id, .params = span, .body = body });
        self.hole = remainder;
        return body;
    }

    /// Jump to join `id`, assigning its parameters: `value` to its value
    /// parameter, and its merge's binders' current values to theirs.
    pub fn emitJump(self: *Builder, id: LIR.JoinPointId, value: ?LocalId) Allocator.Error!void {
        const index = @backingInt(id);
        const info: JoinInfo = if (index < self.join_infos.items.len) self.join_infos.items[index] else .{ .value = .none, .merge = .none };
        if (info.value.get()) |param| {
            const source = value orelse invariant("a jump to a value join carried no value");
            // A value constructed in the parameter itself is already there
            // (`value_destinations`).
            if (source != param) try self.emitLinear(.{ .set_local = .{ .target = param, .value = source, .mode = .initialize_join_param, .next = undefined } });
        }
        if (info.merge.get()) |merge| {
            const m = self.merges.items[merge];
            // The parameters take their values at once: a value that is one
            // of the parameters (a loop's carried value moving to another
            // carried position) or a view, which may point into one, is
            // read into a local of its own before any parameter is written.
            const sources = try self.allocator.alloc(LocalId, m.params.len);
            defer self.allocator.free(sources);
            var params: collections.DenseMapUnmanaged(LocalId, void) = .empty;
            defer params.deinit(self.allocator);
            for (m.params) |param| try params.put(self.allocator, param, {});
            for (m.binders, m.params, sources) |binder, param, *source| {
                const current = self.binders.get(binder) orelse invariant("a merged binder lost its value");
                source.* = current;
                if (current == param) continue;
                const dyn = self.store.localDyn(current);
                if (!params.contains(current) and (dyn == null or dyn.?.storage != .view)) continue;
                if (dyn) |dyn_info| {
                    const staged = try self.addLocal(.{ .layout_idx = self.store.getLocal(current).layout_idx, .dyn = .{ .desc = dyn_info.desc, .storage = .frame }, .product = self.store.getLocal(current).product });
                    try self.emitDyn(staged, .{ .copy = .{ .src = current, .desc = dyn_info.desc } });
                    source.* = staged;
                } else {
                    const staged = try self.closedLocal(self.store.getLocal(current).layout_idx);
                    try self.emitLinear(.{ .assign_ref = .{ .target = staged, .op = LIR.RefOp.local(current), .next = undefined } });
                    source.* = staged;
                }
            }
            for (m.params, sources) |param, source| {
                try self.emitLinear(.{ .set_local = .{ .target = param, .value = source, .mode = .initialize_join_param, .next = undefined } });
            }
        }
        try self.emitTerminal(.{ .jump = .{ .target = id } });
    }

    /// Emit `switch (cond) { 1 => then } else otherwise` and return the two
    /// holes.
    pub fn emitBoolSwitch(self: *Builder, cond: LocalId) Allocator.Error!struct { then: CFStmtId, otherwise: CFStmtId } {
        const then = try self.newHole();
        const otherwise = try self.newHole();
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = then }});
        try self.emitTerminal(.{ .switch_stmt = .{ .cond = cond, .branches = branches, .default_branch = otherwise } });
        return .{ .then = then, .otherwise = otherwise };
    }

    // -- Descriptors --

    /// The descriptor local of `root`, read in the entry chain on first
    /// use: a word (`descWord`), which is a static descriptor of a closed
    /// type, a scope variable's input, or a recipe of this worker's table
    /// (design.md "Type Tables").
    pub fn descOf(self: *Builder, root: TypeId) Allocator.Error!LocalId {
        if (self.type_descs.get(root)) |existing| return existing;
        const local = try self.materialize(try self.descWord(root));
        try self.type_descs.put(self.allocator, root, local);
        return local;
    }

    pub fn staticDesc(self: *Builder, ty: TypeId) Allocator.Error!LocalId {
        if (self.type_descs.get(ty)) |existing| return existing;
        const slot = try self.program.static_descs.descriptorSlot(ty);
        const local = try self.closedLocal(.opaque_ptr);
        try self.emitEntry(.{ .assign_literal = .{ .target = local, .value = .{ .static_data = .{ .id = slot } }, .next = undefined } });
        try self.type_descs.put(self.allocator, ty, local);
        try self.constant_slots.put(self.allocator, local, slot);
        return local;
    }

    // -- Positions and plans --

    /// The discriminant of the tag `name` under the tag union `ty`'s
    /// descriptor (through nominal wrappers), as an index operand.
    pub fn tagIndex(self: *Builder, ty: TypeId, name: types.NameId) Allocator.Error!LIR.DynIndex {
        if (try self.rowClosedUnion(ty)) |structural| {
            return .{ .immediate = try self.program.static_descs.variantPosition(structural, name) };
        }
        return try self.tagIndexIn(try self.descWord(ty), name);
    }

    /// The tag union `ty` (through nominal wrappers) when its row is closed
    /// in this worker, so every discriminant is a constant: only the row
    /// extension can change label order, and open payload types affect
    /// storage, not the discriminant.
    pub fn rowClosedUnion(self: *Builder, ty: TypeId) Allocator.Error!?TypeId {
        const structural = try self.structuralType(try self.program.rowNodesAsVariables(self.worker_id, ty));
        const represented = self.program.store.get(structural);
        return if (represented == .tag_union and represented.tag_union.ext == null) structural else null;
    }

    /// The discriminant of the tag `name` under the tag union the
    /// descriptor word `desc` describes, as an index operand.
    pub fn tagIndexIn(self: *Builder, desc: Word, name: types.NameId) Allocator.Error!LIR.DynIndex {
        return try self.indexOperand(.{ .tag_index = .{ .desc = desc, .name = name } });
    }

    /// The label-order index of the field `name` of the record `ty`'s
    /// descriptor (through nominal wrappers), as an index operand.
    pub fn fieldIndex(self: *Builder, ty: TypeId, name: types.NameId) Allocator.Error!LIR.DynIndex {
        return try self.indexOperand(.{ .field_index = .{ .desc = try self.descWord(ty), .name = name } });
    }

    /// The position recipe `recipe` as an index operand: its value where it
    /// reads no input, otherwise the `u32` local reading its slot of this
    /// worker's type table.
    fn indexOperand(self: *Builder, recipe: Tables.Recipe) Allocator.Error!LIR.DynIndex {
        const id = try self.recipes.intern(recipe);
        if (try self.readsInputs(id)) return .{ .local = try self.materialize(.{ .recipe = id }) };
        return switch (try self.foldWord(id)) {
            .int => |value| .{ .immediate = value },
            .desc, .scoped_desc, .callable, .table, .node, .zero => invariant("a position recipe's word is not a position"),
        };
    }

    /// Write the index operand `index` to the `u32` local `target`.
    pub fn assignIndex(self: *Builder, target: LocalId, index: LIR.DynIndex) Allocator.Error!void {
        switch (index) {
            .immediate => |value| try self.emitLinear(.{ .assign_literal = .{ .target = target, .value = .{ .i64_literal = .{ .value = value, .layout_idx = .u32 } }, .next = undefined } }),
            .local => |local| try self.emitLinear(.{ .assign_ref = .{ .target = target, .op = LIR.RefOp.local(local), .next = undefined } }),
        }
    }

    /// A `u32` local holding the index operand `index`.
    pub fn indexLocal(self: *Builder, index: LIR.DynIndex) Allocator.Error!LocalId {
        return switch (index) {
            .local => |local| local,
            .immediate => blk: {
                const local = try self.closedLocal(.u32);
                try self.assignIndex(local, index);
                break :blk local;
            },
        };
    }

    /// The local holding the coercion plan from `from`'s descriptor to
    /// `to`'s (`DynOp.adapt`).
    pub fn adaptPlan(self: *Builder, from: TypeId, to: TypeId) Allocator.Error!LocalId {
        return try self.adaptPlanIn(try self.descWord(from), try self.descWord(to));
    }

    /// The local holding the coercion plan between the descriptor words
    /// `from` and `to`.
    pub fn adaptPlanIn(self: *Builder, from: Word, to: Word) Allocator.Error!LocalId {
        return try self.materialize(.{ .recipe = try self.recipes.intern(.{ .adapt_plan = .{ .from = from, .to = to } }) });
    }

    /// The local holding the names block of `ty`'s descriptor, which an
    /// inspection of a value of `ty` reads its labels and tag names from.
    pub fn namesOf(self: *Builder, ty: TypeId) Allocator.Error!LocalId {
        return try self.namesIn(try self.descWord(ty));
    }

    /// The local holding the names block of the type the descriptor word
    /// `desc` describes.
    pub fn namesIn(self: *Builder, desc: Word) Allocator.Error!LocalId {
        return try self.materialize(.{ .recipe = try self.recipes.intern(.{ .names_block = .{ .desc = desc } }) });
    }

    /// Bind `target`, of type `to`, to the rest of record `src`, of type
    /// `from`: `src` itself when the rest has its structure (the pattern
    /// names no field). A record whose shape lists its fields gives the rest
    /// the ones it keeps by one read each, as an update's base does
    /// (`finishRecord`), so a dying record moves them. Any other record is
    /// read whole, by a coercion plan.
    pub fn emitRecordRest(self: *Builder, target: LocalId, src: LocalId, from: TypeId, to: TypeId) Allocator.Error!void {
        const from_structural = try self.structuralType(from);
        const to_structural = try self.structuralType(to);
        if (from_structural == to_structural) {
            return self.emitLinear(.{ .assign_ref = .{ .target = target, .op = LIR.RefOp.local(src), .next = undefined } });
        }
        const product = self.store.getLocal(src).product;
        const from_record = switch (self.program.store.get(from_structural)) {
            .record => |record| record,
            .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => return self.emitAdapt(target, src, from, to),
        };
        if (product == .none) return self.emitAdapt(target, src, from, to);

        const from_fields = try self.allocator.dupe(types.Field, self.program.store.fieldSpan(from_record.fields));
        defer self.allocator.free(from_fields);
        const kept_fields = switch (self.program.store.get(to_structural)) {
            .record => |record| try self.allocator.dupe(types.Field, self.program.store.fieldSpan(record.fields)),
            .variable, .empty_record => try self.allocator.alloc(types.Field, 0),
            .primitive, .tuple, .tag_union, .list, .box, .nominal, .function => invariant("a record pattern's rest is not a record"),
        };
        defer self.allocator.free(kept_fields);
        var names: std.ArrayList(types.NameId) = .empty;
        defer names.deinit(self.allocator);
        var values: std.ArrayList(LocalId) = .empty;
        defer values.deinit(self.allocator);
        for (kept_fields) |field| {
            const index = for (from_fields, 0..) |candidate, index| {
                if (candidate.name == field.name) break index;
            } else continue; // The plan reads it from the record's own rest.
            try names.append(self.allocator, field.name);
            try values.append(self.allocator, try self.readField(from_structural, src, @intCast(index), try self.program.layouts.fieldStorage(field)));
        }
        // Without a row variable, the rest is exactly the fields it names.
        if (from_record.ext == .none) {
            const kept = if (kept_fields.len == 0) try self.unitValue() else try self.buildStruct(to, values.items);
            return self.emitLinear(.{ .assign_ref = .{ .target = target, .op = LIR.RefOp.local(kept), .next = undefined } });
        }
        try self.emitUpdateFromRest(target, src, from_structural, from_fields.len, to, names.items, values.items);
    }

    /// Build `target`, of the open row's record type `to`, from the fields
    /// `names` with the values `values` and, for every other field, the rest
    /// of `base`: a record of type `base_ty` whose shape lists the
    /// `base_field_count` fields its row names and then that rest.
    fn emitUpdateFromRest(
        self: *Builder,
        target: LocalId,
        base_local: LocalId,
        base_ty: TypeId,
        base_field_count: usize,
        to: TypeId,
        names: []const types.NameId,
        values: []const LocalId,
    ) Allocator.Error!void {
        // The rest is the base's own bytes, which its descriptor reads with
        // the fields the row names as padding, so the plan reads the base's
        // other fields where the base has them.
        const shape = self.store.stmtRow(self.store.getLocal(base_local).product);
        const rest_desc = collections.GuardedList.at(self.store.getLocalSpan(shape.descriptors), @intCast(base_field_count));
        const rest = try self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = rest_desc, .storage = .frame } });
        try self.emitLinear(.{ .assign_ref = .{ .target = rest, .op = LIR.RefOp.field(base_local, @intCast(base_field_count)), .next = undefined } });
        const plan = try self.materialize(.{ .recipe = try self.recipes.intern(.{ .update_plan = .{
            .base = try self.descWord(base_ty),
            .result = try self.descWord(to),
            .names = names,
        } }) });
        try self.emitDyn(target, .{ .record_update = .{
            .base = rest,
            .base_desc = rest_desc,
            .desc = try self.descOf(to),
            .plan = plan,
            .values = try self.store.addLocalSpan(values),
        } });
    }

    /// Convert `src`, of type `from`, into `target`, of type `to`, by their
    /// coercion plan.
    pub fn emitAdapt(self: *Builder, target: LocalId, src: LocalId, from: TypeId, to: TypeId) Allocator.Error!void {
        try self.emitDyn(target, .{ .adapt = .{ .src = src, .plan = try self.adaptPlan(from, to) } });
    }

    // -- Words --

    /// The counts of this worker's scope inputs.
    pub fn scopeCounts(self: *const Builder) Tables.InputCounts {
        return self.layout.scopeCounts();
    }

    /// Scope input `index` of this worker: in scope order, the descriptors
    /// of its variables, its dictionaries, then its literal arguments. One
    /// its creator's scope holds is read through its creator's table.
    pub fn inputWord(self: *Builder, index: usize) Allocator.Error!Word {
        return .{ .recipe = switch (self.layout.locate(@intCast(index))) {
            .input => |input| try self.recipes.intern(.{ .input = input }),
            .inherited => |inherited| try self.recipes.intern(.{ .inherited = inherited }),
        } };
    }

    /// The input word of dictionary `position` of this worker's scope.
    pub fn dictInputWord(self: *Builder, position: usize) Allocator.Error!Word {
        const counts = self.scopeCounts();
        if (position >= counts.dicts) invariant("a dictionary input names a dictionary its worker does not take");
        return try self.inputWord(counts.descs + position);
    }

    /// The input word of literal argument `position` of this worker's scope.
    pub fn literalInputWord(self: *Builder, position: usize) Allocator.Error!Word {
        const counts = self.scopeCounts();
        if (position >= counts.literals) invariant("a literal input names a literal argument its worker does not take");
        return try self.inputWord(counts.descs + counts.dicts + position);
    }

    /// The input words of the descriptors of scope variables `start..end`.
    pub fn descInputWords(self: *Builder, start: usize, end: usize) Allocator.Error![]Word {
        const words = try self.program.arena.allocator().alloc(Word, end - start);
        for (words, start..) |*word, index| word.* = try self.inputWord(index);
        return words;
    }

    /// Every input word of this worker's table, in input order.
    pub fn allInputWords(self: *Builder) Allocator.Error![]Word {
        const words = try self.program.arena.allocator().alloc(Word, self.layout.inputCount());
        for (words, 0..) |*word, index| word.* = .{ .recipe = try self.recipes.intern(.{ .input = @intCast(index) }) };
        return words;
    }

    /// The input words of this worker's dictionaries from `start` on, then
    /// of its literal arguments from `literal_start` on.
    pub fn dictLiteralInputWords(self: *Builder, start: usize, literal_start: usize) Allocator.Error![]Word {
        const counts = self.scopeCounts();
        const words = try self.program.arena.allocator().alloc(Word, counts.dicts - start + counts.literals - literal_start);
        for (words[0 .. counts.dicts - start], start..) |*word, position| word.* = try self.dictInputWord(position);
        for (words[counts.dicts - start ..], literal_start..) |*word, position| word.* = try self.literalInputWord(position);
        return words;
    }

    /// The type table of worker `scope`, which is this worker or one of its
    /// chain of creators: a lambda's creator is `WorkerKey.lambda.outer`.
    /// Null for a worker without inputs, which has no table.
    pub fn scopeTableWord(self: *Builder, scope: WorkerId) Allocator.Error!?Word {
        if (self.program.inputCount(scope) == 0) return null;
        var levels: u32 = 0;
        var current = self.worker_id;
        while (current != scope) : (levels += 1) {
            switch (self.program.worker(current).key) {
                .lambda => |key| current = key.outer,
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a scope's table is read outside its chain of lambdas"),
            }
        }
        if (self.table_local == null) invariant("a worker without a type table read a scope's table");
        // One level up is this table's own first input.
        if (levels == 1) return .{ .recipe = try self.recipes.intern(.{ .input = 0 }) };
        return .{ .recipe = try self.recipes.intern(.{ .scope_table = levels }) };
    }

    /// The inputs of a lambda worker `callee`'s table: the table of its
    /// creator `scope_table` when the callee reads its creator's scope
    /// through one, then `own`, the inputs its own scope adds.
    pub fn lambdaInputs(self: *Builder, callee: WorkerId, scope_table: ?Word, own: []const Word) Allocator.Error![]const Word {
        const inputs_layout = self.program.inputLayout(callee);
        if (inputs_layout.scope_table != (scope_table != null)) invariant("a lambda's table is given its creator's table exactly when its creator has one");
        if (inputs_layout.own.total() != own.len) invariant("a lambda's own inputs differ from its scope's");
        const table = scope_table orelse return own;
        return try std.mem.concat(self.program.arena.allocator(), Word, &.{ &.{table}, own });
    }

    /// The inputs of worker `callee`'s table given its whole scope's inputs
    /// `scope` in scope order: for a lambda, its creator's table at the part
    /// of `scope` its creator's scope is, then the inputs its own scope
    /// adds. Its creator's table is composed here, and its creator's own
    /// creator's before that, which is how a function value restored from
    /// its stored inputs rebuilds the chain.
    pub fn scopeInputs(self: *Builder, callee: WorkerId, scope: []const Word) Allocator.Error![]const Word {
        const arena = self.program.arena.allocator();
        const counts = self.program.inputLayout(callee).scopeCounts();
        if (scope.len != counts.total()) invariant("a scope's inputs differ from its worker's");
        // The callee, then each creator whose scope it reads through a table.
        var chain: std.ArrayList(WorkerId) = .empty;
        defer chain.deinit(self.allocator);
        var current = callee;
        while (true) {
            try chain.append(self.allocator, current);
            if (!self.program.inputLayout(current).scope_table) break;
            current = self.program.worker(current).key.lambda.outer;
        }
        var creator_table: ?Word = null;
        var index = chain.items.len;
        while (index > 0) {
            index -= 1;
            const worker = chain.items[index];
            const worker_layout = self.program.inputLayout(worker);
            // A creator's scope is a part of each scope extending it: its
            // variables lead, and its dictionaries and literal arguments
            // trail.
            const part = worker_layout.scopeCounts();
            const descs = scope[0..part.descs];
            const dicts = scope[counts.descs + counts.dicts - part.dicts ..][0..part.dicts];
            const literals = scope[counts.descs + counts.dicts + counts.literals - part.literals ..];
            const own = try std.mem.concat(arena, Word, &.{ descs[worker_layout.inherited.descs..], dicts[0..worker_layout.own.dicts], literals[0..worker_layout.own.literals] });
            const inputs: []const Word = if (worker_layout.scope_table)
                try self.lambdaInputs(worker, creator_table, own)
            else if (worker_layout.inherited.total() == 0)
                own
            else
                invariant("a lambda inheriting a scope reads it through no table");
            if (index == 0) return inputs;
            creator_table = try self.tableWord(worker, inputs);
        }
        unreachable; // the chain holds the callee, which returns
    }

    /// The word of `ty`'s descriptor: a static descriptor of a closed type
    /// (unless a body must compose it, `Program.composedInBody`), a scope
    /// variable's input, or the recipe of a type over the worker's
    /// variables.
    pub fn descWord(self: *Builder, written: TypeId) Allocator.Error!Word {
        // A record or tag union of the signature whose row ends in a row
        // variable is described as a whole, by its own input.
        const ty = try self.program.rowNodesAsVariables(self.worker_id, written);
        if (try self.closed(ty) and !try self.program.composedInBody(ty)) return .{ .static = .{ .desc = ty } };
        switch (self.program.store.get(ty)) {
            .variable => |index| {
                if (index >= self.scopeCounts().descs) invariant("a scope variable's descriptor is not among its worker's inputs");
                return try self.inputWord(index);
            },
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => {},
        }
        return .{ .recipe = try self.descRecipe(ty) };
    }

    /// The word of the descriptor of `written` whose nominal types in reach
    /// take the methods `overrides` gives them. A scope variable's descriptor
    /// already carries what its caller gave it.
    fn descWordIn(self: *Builder, written: TypeId, overrides: []const Tables.ScopedOverride) Allocator.Error!Word {
        if (overrides.len == 0) return try self.descWord(written);
        const root = try self.program.rowNodesAsVariables(self.worker_id, written);
        var scoped: std.ArrayList(Tables.ScopedOverride) = .empty;
        defer scoped.deinit(self.allocator);
        if (!try self.reachedOverrides(root, overrides, &scoped)) return try self.descWord(written);
        return .{ .recipe = try self.recipes.intern(.{ .desc = .{ .ty = root, .scoped = scoped.items } }) };
    }

    /// Append to `scoped` the override words of every nominal type the
    /// composition of `root` reaches that a static descriptor does not hold:
    /// those only this body builds (`overrideWords`), and those `given`
    /// names. Returns whether it reached one of `given`.
    fn reachedOverrides(self: *Builder, root: TypeId, given: []const Tables.ScopedOverride, scoped: *std.ArrayList(Tables.ScopedOverride)) Allocator.Error!bool {
        var reached = false;
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, root);
        while (pending.pop()) |ty| {
            if ((try seen.getOrPut(self.allocator, ty)).found_existing) continue;
            // A component with a static descriptor holds its own overrides,
            // so only those given matter inside it.
            const static_component = ty != root and try self.closed(ty) and !try self.program.composedInBody(ty);
            if (static_component and given.len == 0) continue;
            if (self.program.store.get(ty) == .nominal) {
                var methods: [3]?Word = if (static_component) .{ null, null, null } else try self.overrideWords(ty) orelse .{ null, null, null };
                for (given) |override| {
                    if (override.nominal != ty) continue;
                    reached = true;
                    for (&methods, override.methods) |*method, word| method.* = word orelse method.*;
                }
                if (methods[0] != null or methods[1] != null or methods[2] != null) try scoped.append(self.allocator, .{ .nominal = ty, .methods = methods });
            }
            try self.program.appendDescriptorComponents(ty, &pending, self.allocator);
        }
        return reached;
    }

    /// The contract of a derived comparison or hash as the scope a body
    /// reads it in names it (`comparisonOverrides`).
    const ComparisonKey = struct {
        module: ModuleIndex,
        derivation: static_dispatch.GeneratedCodecDerivationId,
        /// The comparison's callable, whose operand holds every variable the
        /// contract's types name.
        callable: TypeId,
        /// The innermost declaration context (`Declaration.serial`).
        declaration: ?u32,
        /// The innermost entered scope and the first a foreign reader sees.
        scope: ?u32,
        foreign_scopes: ?usize,
    };

    /// The overrides the derived comparison (`Methods` slot 0) or hash (slot
    /// 1) with the contract `id`, recorded by this body's module, gives the
    /// nominal types it compares: the method each of its components
    /// dispatches to, where the component's type does not select the same one.
    /// `callable_ty` and `operand_ty` are its callable and operand where it is
    /// used. The overrides are recorded before their methods are built, so a
    /// method that compares through the same contract takes them.
    fn comparisonOverrides(
        self: *Builder,
        slot: usize,
        id: static_dispatch.GeneratedCodecDerivationId,
        callable_ty: checked.CheckedTypeId,
        operand_ty: checked.CheckedTypeId,
    ) Allocator.Error![]const Tables.ScopedOverride {
        const key = try self.comparisonKey(id, callable_ty);
        if (self.comparison_overrides.get(key)) |known| return known;
        var walk: OverrideWalk = .{};
        defer walk.deinit(self.allocator);
        try walk.seen.put(self.allocator, key, {});
        try self.appendContractSources(&walk, slot, id, callable_ty, operand_ty);
        return try self.overridesOf(&walk, key);
    }

    /// The contract `id` as this body's scope and environment name it at the
    /// callable `callable_ty`.
    fn comparisonKey(self: *Builder, id: static_dispatch.GeneratedCodecDerivationId, callable_ty: checked.CheckedTypeId) Allocator.Error!ComparisonKey {
        return .{
            .module = self.module,
            .derivation = id,
            .callable = try self.convert(callable_ty),
            .declaration = if (self.declaration) |declaration| declaration.serial else null,
            .scope = self.alias_scopes.innermostSerial(),
            .foreign_scopes = self.foreign_scopes,
        };
    }

    /// Append the components of the contract `id`, used at `callable_ty` and
    /// `operand_ty` in this environment, to `walk`.
    fn appendContractSources(
        self: *Builder,
        walk: *OverrideWalk,
        slot: usize,
        id: static_dispatch.GeneratedCodecDerivationId,
        callable_ty: checked.CheckedTypeId,
        operand_ty: checked.CheckedTypeId,
    ) Allocator.Error!void {
        const table = self.view.view.static_dispatch_plans;
        const contract = &table.generated_codec_derivations.items()[@backingInt(id)];
        // A codec's contract names its own copies of the scope's variables.
        const env = if (contract.constructor_ty == callable_ty and contract.shape_ty == operand_ty)
            self.env
        else
            try Codec.nestedDerivationEnv(self.program, self.program.arena.allocator(), self.module, table, self.env, operand_ty, callable_ty, id);
        for (contract.callsSlice(table)) |call| switch (call.resolution) {
            .pending => invariant("a derived comparison's contract retained an unlinked call"),
            // The component's descriptor carries what the scope's caller
            // gave it.
            .forwarded => {},
            .structural => |inner| try walk.sources.append(self.allocator, .{ .slot = slot, .env = env, .component = .{ .contract = inner } }),
            .callable => |node| try walk.sources.append(self.allocator, .{ .slot = slot, .env = env, .component = .{ .evidence = .{ .dispatcher_ty = call.dispatcher_ty, .resolution = .{ .direct = node } } } }),
            .checked_error => try walk.sources.append(self.allocator, .{ .slot = slot, .env = env, .component = .{ .evidence = .{ .dispatcher_ty = call.dispatcher_ty, .resolution = .checked_error } } }),
        };
    }

    /// The overrides the evidence vector `evidence` for `params`, read in
    /// this body's scope, gives nominal types: those its `is_eq` and
    /// `to_hash` entries compare and hash with, wherever the type itself does
    /// not select the same method and evidence. A callee compares and hashes
    /// the types its variables stand for through their descriptors, so each
    /// takes these.
    fn evidenceOverrides(self: *Builder, evidence: []const static_dispatch.CheckedEvidence, params: []const static_dispatch.EvidenceParamRecord) Allocator.Error![]const Tables.ScopedOverride {
        var walk: OverrideWalk = .{};
        defer walk.deinit(self.allocator);
        try self.appendOverrideSources(evidence, params, &walk);
        if (walk.sources.items.len == 0) return &.{};
        return try self.overridesOf(&walk, null);
    }

    /// What the `Methods` slot `slot` compares or hashes one component with,
    /// whose types name variables of `env`.
    const OverrideSource = struct {
        slot: usize,
        env: types.Env,
        component: union(enum) {
            evidence: static_dispatch.CheckedEvidence,
            contract: static_dispatch.GeneratedCodecDerivationId,
        },
    };

    /// The sources a walk for overrides has yet to read, and the contracts it
    /// has read. A recursive type's contracts are a cyclic graph.
    const OverrideWalk = struct {
        sources: std.ArrayList(OverrideSource) = .empty,
        seen: std.AutoHashMapUnmanaged(ComparisonKey, void) = .empty,

        fn deinit(walk: *OverrideWalk, allocator: Allocator) void {
            walk.sources.deinit(allocator);
            walk.seen.deinit(allocator);
        }
    };

    /// Append the entries of `evidence`, read in this environment, that
    /// compare or hash a type.
    fn appendOverrideSources(
        self: *Builder,
        evidence: []const static_dispatch.CheckedEvidence,
        params: []const static_dispatch.EvidenceParamRecord,
        walk: *OverrideWalk,
    ) Allocator.Error!void {
        for (params, 0..) |param, index| {
            if (index >= evidence.len) break;
            const slot = overrideSlot(param.structural.get()) orelse continue;
            try walk.sources.append(self.allocator, .{ .slot = slot, .env = self.env, .component = .{ .evidence = evidence[index] } });
        }
    }

    /// The `Methods` slot of a method with the structural kind `structural`.
    fn overrideSlot(structural: ?static_dispatch.StructuralKind) ?usize {
        return switch (structural orelse return null) {
            .equality => 0,
            .hash => 1,
            .parser, .encoder, .map, .map_effectful => null,
        };
    }

    /// The overrides the sources of `walk` give: the nominal type each
    /// dispatches on takes its method, a builtin container's elements give
    /// theirs, and a derived comparison its contract's. Overrides read under
    /// `key` are recorded for it before their methods are built, so a method
    /// that compares through the same contract takes them.
    fn overridesOf(self: *Builder, walk: *OverrideWalk, key: ?ComparisonKey) Allocator.Error![]const Tables.ScopedOverride {
        const table = self.view.view.static_dispatch_plans;
        const saved_env = self.env;
        defer self.env = saved_env;
        const Reserved = struct { slot: usize, env: types.Env, evidence: static_dispatch.CheckedEvidence, nominal: TypeId, recipe: Tables.RecipeId };
        var reserved: std.ArrayList(Reserved) = .empty;
        defer reserved.deinit(self.allocator);
        var given: std.AutoHashMapUnmanaged(struct { nominal: TypeId, slot: usize }, void) = .empty;
        defer given.deinit(self.allocator);
        var overrides: std.ArrayList(Tables.ScopedOverride) = .empty;
        defer overrides.deinit(self.allocator);
        while (walk.sources.pop()) |source| {
            self.env = source.env;
            const evidence = switch (source.component) {
                .evidence => |evidence| evidence,
                .contract => |id| {
                    const contract = &table.generated_codec_derivations.items()[@backingInt(id)];
                    try self.visitContract(walk, &overrides, source.slot, id, contract.constructor_ty, contract.shape_ty);
                    continue;
                },
            };
            switch (evidence.resolution) {
                // A variable's descriptor carries the overrides its caller
                // gave it, and the rest select no method a type does not.
                .constraint, .from_callable, .from_scheme, .unreachable_value => {},
                .structural => |structural| if (structural.generated_codec_derivation) |id| {
                    try self.visitContract(walk, &overrides, source.slot, id, structural.callable_ty, structural.dispatcher_ty);
                },
                .checked_error, .direct => {
                    const node: ?static_dispatch.EvidenceNode = switch (evidence.resolution) {
                        .direct => |id| table.evidenceNode(table.evidenceSource(id)),
                        .checked_error, .constraint, .structural, .from_callable, .from_scheme, .unreachable_value => null,
                    };
                    if (node) |known| if (known.determined_by_type) continue;
                    const ty = try self.convert(evidence.dispatcher_ty);
                    if (self.program.store.get(ty) == .nominal) {
                        if ((try given.getOrPut(self.allocator, .{ .nominal = ty, .slot = source.slot })).found_existing) continue;
                        const recipe = try self.recipes.reserve();
                        try reserved.append(self.allocator, .{ .slot = source.slot, .env = source.env, .evidence = evidence, .nominal = ty, .recipe = recipe });
                        var methods: [3]?Word = .{ null, null, null };
                        methods[source.slot] = .{ .recipe = recipe };
                        try overrides.append(self.allocator, .{ .nominal = ty, .methods = methods });
                        continue;
                    }
                    const container = node orelse continue;
                    const nested = switch (container.nested) {
                        .resolved => table.nestedEvidence(container),
                        .from_callable, .through_alias => continue,
                        .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                    };
                    switch (container.target.kind) {
                        .procedure => |procedure| {
                            const templates = self.program.moduleByKey(.{ .bytes = procedure.template.artifact.bytes }).view.checked_procedure_templates;
                            try self.appendOverrideSources(nested, templates.evidenceParams(&templates.templates.items()[@backingInt(procedure.template.template)]), walk);
                        },
                        .local_proc, .callable_binding, .structural => {},
                    }
                },
            }
        }
        const result = try self.program.arena.allocator().dupe(Tables.ScopedOverride, overrides.items);
        if (key) |comparison| try self.comparison_overrides.put(self.allocator, comparison, result);
        for (reserved.items) |override| {
            self.env = override.env;
            switch (try self.dictionaryOfAt(override.evidence, try self.program.overrideInterface(override.slot, override.nominal))) {
                .recipe => |recipe| self.recipes.setSame(override.recipe, recipe),
                .static => invariant("a comparison override has no callable recipe"),
            }
        }
        return result;
    }

    /// Add what the contract `id`, used at `callable_ty` and `operand_ty` in
    /// this environment, gives: its recorded overrides, or its components to
    /// `walk` unless `walk` has read it.
    fn visitContract(
        self: *Builder,
        walk: *OverrideWalk,
        overrides: *std.ArrayList(Tables.ScopedOverride),
        slot: usize,
        id: static_dispatch.GeneratedCodecDerivationId,
        callable_ty: checked.CheckedTypeId,
        operand_ty: checked.CheckedTypeId,
    ) Allocator.Error!void {
        const key = try self.comparisonKey(id, callable_ty);
        if (self.comparison_overrides.get(key)) |known| return try overrides.appendSlice(self.allocator, known);
        if ((try walk.seen.getOrPut(self.allocator, key)).found_existing) return;
        try self.appendContractSources(walk, slot, id, callable_ty, operand_ty);
    }

    /// The descriptor words of `tys`.
    pub fn descWords(self: *Builder, tys: []const TypeId) Allocator.Error![]Word {
        const words = try self.program.arena.allocator().alloc(Word, tys.len);
        for (words, tys) |*word, ty| word.* = try self.descWord(ty);
        return words;
    }

    /// The descriptor words of `tys` with the overrides `overrides`
    /// (`descWordIn`).
    fn descWordsIn(self: *Builder, tys: []const TypeId, overrides: []const Tables.ScopedOverride) Allocator.Error![]Word {
        const words = try self.program.arena.allocator().alloc(Word, tys.len);
        for (words, tys) |*word, ty| word.* = try self.descWordIn(ty, overrides);
        return words;
    }

    /// The descriptor recipe of `ty`, a type this body composes: with the
    /// override words of every nominal type its composition reaches, which
    /// only this body builds. It is reserved before those are built, since
    /// an override generic in its receiver captures this descriptor.
    fn descRecipe(self: *Builder, root: TypeId) Allocator.Error!Tables.RecipeId {
        if (self.desc_recipes.get(root)) |known| return known;
        const id = try self.recipes.reserve();
        try self.desc_recipes.put(self.allocator, root, id);
        var scoped: std.ArrayList(Tables.ScopedOverride) = .empty;
        defer scoped.deinit(self.allocator);
        _ = try self.reachedOverrides(root, &.{}, &scoped);
        try self.recipes.set(id, .{ .desc = .{ .ty = root, .scoped = scoped.items } });
        return id;
    }

    /// The override callables of the nominal type `ty`
    /// (`Program.nominalOverrides`) as words of this body, in `Methods`
    /// order, or null when it has none. A procedure's override is its
    /// dictionary entry capturing the descriptors of the types its scheme
    /// takes, the dictionaries of its requirements resolved from those
    /// types, and literal thunks derived from them (a descriptor records no
    /// checked edge, design.md "Literal Arguments"), where a `to_inspect`
    /// taking either is the entry of inspection's use instead
    /// (`lower.WorkerKey.inspect_use`); a method declared in a
    /// function body is its local procedure's function value at the method's
    /// interface. Each is reserved before its captures are built, since an
    /// override generic in its receiver captures `ty`'s descriptor.
    pub fn overrideWords(self: *Builder, ty: TypeId) Allocator.Error!?[3]?Word {
        if (self.override_words.get(ty)) |known| return known;
        const overrides = try self.program.nominalOverrides(ty);
        if (overrides[0] == null and overrides[1] == null and overrides[2] == null) return null;
        var reserved: [3]?Tables.RecipeId = .{ null, null, null };
        var words: [3]?Word = .{ null, null, null };
        for (overrides, &reserved, &words) |maybe, *id, *word| if (maybe != null) {
            id.* = try self.recipes.reserve();
            word.* = .{ .recipe = id.*.? };
        };
        try self.override_words.put(self.allocator, ty, words);
        for (overrides, reserved) |maybe, id| {
            const override = maybe orelse continue;
            switch (override) {
                .procedure => |procedure| {
                    const literal_count = self.program.worker(procedure.target).literal_params;
                    const hidden = try self.program.arena.allocator().alloc(Word, procedure.bound.len + procedure.dicts.len + literal_count);
                    for (procedure.bound, hidden[0..procedure.bound.len]) |bound_ty, *desc| desc.* = try self.descWord(bound_ty);
                    for (procedure.dicts, hidden[procedure.bound.len..][0..procedure.dicts.len]) |requirement, *dict| dict.* = try self.dictionaryOfGraph(.{ .requirement = requirement }, .checked_error);
                    try self.derivedLiteralArgs(procedure.target, procedure.bound, hidden[procedure.bound.len + procedure.dicts.len ..]);
                    try self.recipes.set(id.?, try self.dictionaryRecipe(procedure.entry, hidden));
                },
                // The local procedure's immortal callable is the override.
                .local => |local| {
                    if (local.module != self.module) invariant("a local-procedure override's descriptor is composed outside its declaring module");
                    const word = try self.localProcWord(local.binding, local.interface, null, null, &.{}, null);
                    self.recipes.setSame(id.?, word.recipe);
                },
            }
        }
        return words;
    }

    /// The immortal callable of `entry` capturing the hidden words
    /// `captures`, its inputs: an erased callable of the entry capturing
    /// the entry's type table at those inputs, or nothing for an entry with
    /// no inputs.
    pub fn composeDictionary(self: *Builder, entry: WorkerId, captures: []const Word) Allocator.Error!Word {
        return .{ .recipe = try self.recipes.intern(try self.dictionaryRecipe(entry, captures)) };
    }

    /// The recipe `composeDictionary` interns.
    fn dictionaryRecipe(self: *Builder, entry: WorkerId, inputs: []const Word) Allocator.Error!Tables.Recipe {
        if (std.debug.runtime_safety and self.program.inputCount(entry) != inputs.len) invariant("a dictionary's captures differ from its entry's inputs");
        if (inputs.len == 0) return .{ .callable = .{ .entry = entry, .captures = &.{} } };
        const captures = try self.program.arena.allocator().alloc(Word, 1);
        captures[0] = try self.tableWord(entry, inputs);
        return .{ .callable = .{ .entry = entry, .captures = captures } };
    }

    /// The word of `callee`'s type table at the inputs `inputs`.
    pub fn tableWord(self: *Builder, callee: WorkerId, inputs: []const Word) Allocator.Error!Word {
        if (std.debug.runtime_safety and self.program.inputCount(callee) != inputs.len) invariant("a type table's inputs differ from its worker's");
        // A reuse variant's body is its original's body, so the two share
        // one table, which every recipe names by the original
        // (`Program.reuseOriginal`): a variant's body demands exactly its
        // original's recipes, and an encoding never names a variant.
        const owner = self.program.reuseOriginal(callee);
        // This worker's table at its own inputs, in order, is the table it
        // holds, so a call of itself at its own instantiation passes that
        // table along unchanged (design.md "Tail Return Continuations").
        if (self.isSelf(callee) and self.table_local != null and self.isOwnInputs(inputs)) {
            return .{ .recipe = try self.recipes.intern(.{ .scope_table = 0 }) };
        }
        try self.program.demandBody(callee);
        if (owner != callee) try self.program.demandBody(owner);
        return .{ .recipe = try self.recipes.intern(.{ .table = .{ .worker = owner, .inputs = inputs } }) };
    }

    /// Whether `callee` is this worker or shares its table: a reuse variant
    /// and its original (`Program.reuseOriginal`) are one body.
    fn isSelf(self: *Builder, callee: WorkerId) bool {
        return self.program.reuseOriginal(callee) == self.program.reuseOriginal(self.worker_id);
    }

    /// Whether `inputs` are this worker's own table inputs, each read from
    /// where the worker received it, in the order it received them.
    fn isOwnInputs(self: *const Builder, inputs: []const Word) bool {
        if (inputs.len != self.layout.inputCount()) return false;
        for (inputs, 0..) |word, index| switch (word) {
            .static => return false,
            .recipe => |id| switch (self.recipes.get(self.recipes.resolve(id))) {
                .input => |input| if (input != index) return false,
                .inherited, .scope_table, .desc, .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => return false,
            },
        };
        return true;
    }

    /// A direct call's arguments: `explicit`, then `callee`'s type table at
    /// `inputs` when it takes one. Caller frees.
    pub fn callArgs(self: *Builder, explicit: []const LocalId, callee: WorkerId, inputs: []const Word) Allocator.Error![]LocalId {
        const table = try self.tableLocal(callee, inputs) orelse return try self.allocator.dupe(LocalId, explicit);
        return try std.mem.concat(self.allocator, LocalId, &.{ explicit, &.{table} });
    }

    /// The local holding `callee`'s type table at `inputs`, or null for a
    /// worker with no inputs, which takes no table.
    pub fn tableLocal(self: *Builder, callee: WorkerId, inputs: []const Word) Allocator.Error!?LocalId {
        if (inputs.len == 0 and self.program.inputCount(callee) == 0) return null;
        return try self.materialize(try self.tableWord(callee, inputs));
    }

    /// The local holding `word`, emitted in the entry chain on first use:
    /// an input read from where the worker received it; a recipe that
    /// reads no input, evaluated now and read from static data; any other
    /// recipe read from its slot of this worker's type table.
    pub fn materialize(self: *Builder, word: Word) Allocator.Error!LocalId {
        const named = switch (word) {
            .static => |static| return try self.staticWordLocal(static),
            .recipe => |named| named,
        };
        const id = self.recipes.resolve(named);
        if (self.recipe_locals.get(id)) |known| return known;
        const local = switch (self.recipes.get(id)) {
            .input => |index| try self.inputLocal(index),
            // This worker's own table is the hidden argument it holds.
            .scope_table => |levels| if (levels == 0) self.table_local orelse invariant("a worker without a type table read its own table") else try self.slotLocal(id),
            .inherited => try self.slotLocal(id),
            .desc, .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => if (try self.readsInputs(id))
                try self.slotLocal(id)
            else
                try self.staticWordLocal(try self.foldWord(id)),
        };
        try self.recipe_locals.put(self.allocator, id, local);
        return local;
    }

    /// The locals of `words`.
    pub fn materializeAll(self: *Builder, words: []const Word) Allocator.Error![]LocalId {
        const locals = try self.allocator.alloc(LocalId, words.len);
        errdefer self.allocator.free(locals);
        for (locals, words) |*local, word| local.* = try self.materialize(word);
        return locals;
    }

    /// Whether recipe `root` reads one of this worker's inputs: an input,
    /// or a descriptor of a type over its variables, which their
    /// descriptors determine.
    fn readsInputs(self: *Builder, root: Tables.RecipeId) Allocator.Error!bool {
        if (self.reads_inputs.get(root)) |known| return known;
        var seen: collections.DenseMapUnmanaged(Tables.RecipeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var pending: std.ArrayList(Tables.RecipeId) = .empty;
        defer pending.deinit(self.allocator);
        var operands: std.ArrayList(Word) = .empty;
        defer operands.deinit(self.allocator);
        try pending.append(self.allocator, root);
        const found = walk: while (pending.pop()) |named| {
            const id = self.recipes.resolve(named);
            if ((try seen.getOrPut(self.allocator, id)).found_existing) continue;
            if (self.reads_inputs.get(id)) |known| {
                if (known) break :walk true;
                continue;
            }
            const recipe = self.recipes.get(id);
            switch (recipe) {
                .input, .inherited, .scope_table => break :walk true,
                // A stored descriptor already belongs to its producer's scope:
                // its type is never instantiated at this worker's inputs, even
                // where it mentions a variable its representation never stores.
                .desc => |desc| if (desc.substitute_inputs and !self.program.store.isClosed(desc.ty)) break :walk true,
                .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => {},
            }
            operands.clearRetainingCapacity();
            try Tables.appendOperands(self.allocator, &operands, recipe);
            for (operands.items) |operand| switch (operand) {
                .recipe => |next| try pending.append(self.allocator, next),
                .static => {},
            };
        } else false;
        // A recipe that reads no input reaches only recipes that read none.
        if (!found) {
            var reached = seen.keyIterator();
            while (reached.next()) |id| try self.reads_inputs.put(self.allocator, id.*, false);
        }
        try self.reads_inputs.put(self.allocator, root, found);
        return found;
    }

    /// The word recipe `id`, which reads no input, is: evaluated now.
    fn foldWord(self: *Builder, id: Tables.RecipeId) Allocator.Error!StaticDescs.CaptureWord {
        if (self.fold == null) self.fold = Tables.Evaluation.init(self.program, .{ .building = &self.recipes }, &.{}, .{}, null);
        return try self.fold.?.word(id);
    }

    /// The local reading recipe `id`'s slot of this worker's type table,
    /// the slot given it now.
    fn slotLocal(self: *Builder, id: Tables.RecipeId) Allocator.Error!LocalId {
        const table = self.table_local orelse invariant("a worker without a type table read an input-dependent recipe");
        const slot: u32 = @intCast(self.program.inputCount(self.worker_id) + self.slots.items.len);
        try self.slots.append(self.allocator, id);
        const local = try self.closedLocal(switch (self.recipes.get(id)) {
            .callable => try self.erasedLayout(),
            .desc, .args_desc, .table, .scope_table, .update_plan, .rest_desc, .adapt_plan, .names_block => .opaque_ptr,
            // A descriptor, or a dictionary's or literal argument's callable.
            .inherited => |index| if (index < self.layout.inherited.descs) .opaque_ptr else try self.erasedLayout(),
            .tag_index, .field_index => .u32,
            .input => invariant("an input has no slot of its own"),
        });
        try self.emitEntry(.{ .dyn = .{ .target = local, .data = try self.store.addStmtRow(LIR.DynOp, .{ .table_entry = .{ .table = table, .index = slot } }), .next = undefined } });
        return local;
    }

    /// The local holding the static word `word`, read from static data.
    fn staticWordLocal(self: *Builder, word: StaticDescs.CaptureWord) Allocator.Error!LocalId {
        switch (word) {
            .desc => |ty| return try self.staticDesc(ty),
            .zero => {
                if (self.zero_local) |known| return known;
                const local = try self.nullWord();
                self.zero_local = local;
                return local;
            },
            .scoped_desc, .callable, .table, .node => {},
            .int => invariant("a position word is read as an operand, not from static data"),
        }
        if (self.static_word_locals.get(word)) |known| return known;
        const local = try self.closedLocal(if (word == .callable) try self.erasedLayout() else .opaque_ptr);
        const slot = try self.program.static_descs.wordSlot(word);
        try self.emitEntry(.{ .assign_literal = .{ .target = local, .value = .{ .static_data = .{ .id = slot } }, .next = undefined } });
        try self.constant_slots.put(self.allocator, local, slot);
        try self.static_word_locals.put(self.allocator, word, local);
        return local;
    }

    /// Take this worker's inputs from its type table `table`, its one
    /// hidden argument (`tables.zig`), each read in the entry chain on first
    /// use (`inputLocal`).
    pub fn beginTable(self: *Builder, table: LocalId) Allocator.Error!void {
        self.table_local = table;
        self.layout = self.program.inputLayout(self.worker_id);
    }

    /// The needs list of this worker's tables, once its body is lowered.
    pub fn finishNeeds(self: *Builder) Allocator.Error!?Tables.Needs {
        const input_count = self.program.inputCount(self.worker_id);
        if (input_count == 0) {
            if (self.slots.items.len != 0) invariant("a worker without inputs read a table slot");
            if (self.table_demand.count() != 0) invariant("a worker without inputs demanded a table word");
            return null;
        }
        const demand = try self.allocator.alloc(Tables.Demand, self.table_demand.count());
        defer self.allocator.free(demand);
        for (demand, self.table_demand.keys(), self.table_demand.values()) |*entry, word, ops| entry.* = .{ .word = word, .ops = ops };
        std.mem.sort(Tables.Demand, demand, {}, struct {
            fn lessThan(_: void, a: Tables.Demand, b: Tables.Demand) bool {
                return a.word < b.word;
            }
        }.lessThan);
        return try self.recipes.needs(self.program.arena.allocator(), self.allocator, input_count, self.slots.items, demand);
    }

    /// The local holding table input `index`, read from this worker's type
    /// table in the entry chain (`materialize` reads each once).
    fn inputLocal(self: *Builder, index: u32) Allocator.Error!LocalId {
        const table = self.table_local orelse invariant("a worker without a type table read an input");
        if (index >= self.layout.inputCount()) invariant("an input word names an input its worker does not take");
        const first_own: u32 = @intFromBool(self.layout.scope_table);
        // The creator's table, then descriptors, then callables.
        const local = try self.closedLocal(if (index < first_own + self.layout.own.descs) .opaque_ptr else try self.erasedLayout());
        try self.emitEntry(.{ .dyn = .{ .target = local, .data = try self.store.addStmtRow(LIR.DynOp, .{ .table_entry = .{ .table = table, .index = index } }), .next = undefined } });
        return local;
    }

    /// The local holding the descriptor of scope variable `index`.
    pub fn varDesc(self: *Builder, index: usize) Allocator.Error!LocalId {
        if (index >= self.scopeCounts().descs) invariant("a scope variable's descriptor is not among its worker's inputs");
        return try self.materialize(try self.inputWord(index));
    }

    /// The descriptor local of `ty` as the operand of the descriptor-guided
    /// operation `op`, whose demand on that descriptor is recorded
    /// (`demandDescriptor`).
    pub fn opDescOf(self: *Builder, ty: TypeId, op: StaticDescs.DescOp) Allocator.Error!LocalId {
        const local = try self.descOf(ty);
        try self.demandDescriptor(try self.descWord(ty), op);
        return local;
    }

    /// `opDescOf` for a derived comparison or hash, which has the contract
    /// `derivation` of this body's module unless `ty` determines its methods.
    fn comparedDescOf(self: *Builder, ty: TypeId, op: StaticDescs.DescOp, derivation: ?static_dispatch.GeneratedCodecDerivationId) Allocator.Error!LocalId {
        const id = derivation orelse return try self.opDescOf(ty, op);
        const contract = self.view.view.static_dispatch_plans.generated_codec_derivations.items()[@backingInt(id)];
        const word = try self.descWordIn(ty, try self.comparisonOverrides(@backingInt(op), id, contract.constructor_ty, contract.shape_ty));
        const local = try self.materialize(word);
        try self.demandDescriptor(word, op);
        return local;
    }

    /// The descriptor of scope variable `index` as the operand of the
    /// descriptor-guided operation `op` (`opDescOf`).
    pub fn opVarDesc(self: *Builder, index: usize, op: StaticDescs.DescOp) Allocator.Error!LocalId {
        const local = try self.varDesc(index);
        try self.demandDescriptor(try self.inputWord(index), op);
        return local;
    }

    /// Record that this body performs `op` on values the descriptor word
    /// `word` describes, which this body has materialized (design.md "Type
    /// Descriptors"): a static word, or a recipe that reads no input, is
    /// demanded now; an input or a table slot is demanded at each table
    /// this worker's needs fill.
    fn demandDescriptor(self: *Builder, word: Word, op: StaticDescs.DescOp) Allocator.Error!void {
        const id = switch (word) {
            .static => |static| return try self.program.static_descs.demandWord(static, op),
            .recipe => |named| self.recipes.resolve(named),
        };
        const table_word: u32 = switch (self.recipes.get(id)) {
            .input => |index| index,
            .scope_table => invariant("a descriptor demand named a scope table"),
            .inherited, .desc, .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => if (try self.readsInputs(id)) blk: {
                const position = std.mem.findScalar(Tables.RecipeId, self.slots.items, id) orelse invariant("a demanded descriptor recipe has no slot of its worker's table");
                break :blk self.program.inputCount(self.worker_id) + @as(u32, @intCast(position));
            } else return try self.program.static_descs.demandWord(try self.foldWord(id), op),
        };
        const entry = try self.table_demand.getOrPut(self.allocator, table_word);
        if (!entry.found_existing) entry.value_ptr.* = .empty;
        entry.value_ptr.insert(op);
    }

    // -- Body --

    pub fn lowerBody(self: *Builder) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const template = switch (worker.key) {
            .template => |key| self.view.view.checked_procedure_templates.templates.items()[@backingInt(key.template)],
            .lambda => |key| return try self.lowerLambdaBody(key.expr),
            .adapter => |key| return try self.lowerAdapterBody(key.from),
            .method_entry => |target| return try self.lowerMethodEntry(target),
            .structural => |method| return try self.lowerStructuralMethod(method),
            .structural_map => |map| return try self.lowerStructuralMap(map),
            .root => return try self.lowerRootWrapper(),
            .static_data => return try self.lowerStaticDataInitializer(),
            .inline_literal => |key| return try self.lowerInlineLiteralInitializer(key.expr),
            .default => |key| return try self.lowerDefaultBody(key.expr),
            .codec => |piece| return try Codec.lowerPiece(self, piece),
            .crash_dictionary => |kind| return try self.lowerCrashDictionary(kind),
            .callable_eval_entry => |binding| return try self.lowerCallableEvalEntry(binding),
            .inspect_use => |use| return try self.lowerInspectUse(use),
            .convert => |key| return try self.lowerConvertBody(key.from, key.to),
            .literal_thunk => |key| return try self.lowerLiteralThunkBody(key),
            .root_slot => |key| return try self.lowerRootSlotThunkBody(key),
            .root_restore => |key| return try self.lowerRootRestoreBody(key),
        };
        // Signature: explicit parameters, then the type table, which holds
        // the descriptors, dictionaries, and literal arguments.
        var args: std.ArrayList(LocalId) = .empty;
        defer args.deinit(self.allocator);
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        if (self.program.inputCount(self.worker_id) != 0) {
            const table = try self.closedLocal(.opaque_ptr);
            try self.beginTable(table);
        }
        const params = try self.allocator.alloc(LocalId, worker.params.len);
        defer self.allocator.free(params);
        for (params, worker.params) |*param, param_ty| param.* = try self.localOf(param_ty, .param);
        try args.appendSlice(self.allocator, params);
        if (self.table_local) |table| try args.append(self.allocator, table);
        // A reuse variant (`Program.reuseVariant`) takes the handed-on
        // allocation last.
        const reuse_kind = worker.key.template.reuse;
        const reuse_param: ?LocalId = if (reuse_kind != .none) try self.beginReuseArg(reuse_kind) else null;
        if (reuse_param) |param| try args.append(self.allocator, param);
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(worker.ret)) {
            ret_layout = try self.program.layouts.layoutOf(worker.ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(worker.ret, .result);
        }

        const body_start = try self.newHole();
        self.hole = body_start;
        switch (template.body) {
            .checked_body => |root_expr| {
                switch (self.bodies().exprDataKind(root_expr)) {
                    .lambda => {
                        const lambda = self.bodies().exprDataOf(root_expr, .lambda);
                        if (lambda.args.len != params.len) invariant("a template's lambda arity differs from its signature");
                        self.locateProc(root_expr);
                        for (lambda.args, params, worker.params) |pattern, param, param_ty| try self.bindPattern(pattern, param, param_ty);
                        try self.tasks.append(self.allocator, .ret);
                        // The body's value is built at the function's result
                        // type, which its rows join (design.md "Row Joins").
                        try self.destination_types.put(self.allocator, lambda.body, worker.ret);
                        try self.tail_exprs.put(self.allocator, lambda.body, {});
                        try self.markResultExprs(lambda.body);
                        try self.tasks.append(self.allocator, .{ .expr = lambda.body });
                    },
                    .hosted_lambda => {
                        // A hosted procedure is an extern at its declaration's
                        // own type (design.md "Host ABI").
                        if (worker.dictionary_params.len != 0) invariant("a hosted declaration has no where requirements, which checking rejects");
                        const key = worker.key.template;
                        const hosted = self.program.hosted.get(.{ .module = key.module, .template = key.template }) orelse
                            invariant("a hosted procedure has no host binding");
                        if (hosted.dispatch_index) |dispatch_index| {
                            if (worker.scheme_vars.len == 0) {
                                const proc = self.store.getProcSpecPtr(worker.proc);
                                proc.args = try self.store.addLocalSpan(params);
                                proc.ret_layout = ret_layout;
                                proc.hosted = .some(.{ .symbol = try self.store.insertString(hosted.symbol), .dispatch_index = dispatch_index });
                                return;
                            }
                            try self.callGenericExtern(hosted.symbol, dispatch_index, params, worker.params, worker.ret);
                        } else {
                            // The platform's hosted section omits it: it has
                            // no host slot, as checking reported.
                            const message = try self.store.insertString("a hosted function the platform does not provide was called");
                            try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = message }, .checked_error = true } });
                        }
                    },
                    .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .run_low_level => {
                        if (params.len != 0) invariant("a non-lambda template body has parameters");
                        self.locateProc(root_expr);
                        try self.tasks.append(self.allocator, .ret);
                        try self.tasks.append(self.allocator, .{ .own_expr = root_expr });
                    },
                }
            },
            .unimplemented => |unimplemented| {
                self.region = unimplemented.region;
                const message = try self.store.insertString(@import("../common.zig").unimplemented_declaration_crash);
                try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = message } } });
            },
            .intrinsic_wrapper => |wrapper| try Codec.lowerIntrinsic(self, self.view.view.intrinsic_wrappers.get(wrapper).intrinsic, params),
            .entry_wrapper => |wrapper_id| {
                const wrapper = self.view.view.entry_wrappers.get(wrapper_id);
                const root = self.view.view.compile_time_roots.root(wrapper.root);
                // A conversion root's body is its literal, whose own
                // conversion runs here (`restoreConversionRoot`); a
                // validation root's body is the destructure it validates,
                // whose unit result the evaluator discards.
                if (params.len != 0) invariant("an entry wrapper has parameters");
                self.own_root = wrapper.root;
                self.comptime_root_body = root.kind != .literal_argument and root.literalConversionKind() == null;
                try self.tasks.append(self.allocator, .ret);
                const forwards = root.kind == .callable_binding and if (root.pattern.get()) |pattern| blk: {
                    const id = self.program.callable_eval_by_pattern.get(.{ .module = self.module, .pattern = pattern }) orelse break :blk false;
                    break :blk self.view.view.callable_eval_templates.templates[@backingInt(id)].forwarded_lookup != .none;
                } else false;
                // Unit producers also supply factories for CTFE, and contextual
                // constants retain factory bodies. A construction whose type
                // needs its use context has no scheduled evaluator result; its
                // checked wrapper remains a generic runtime constructor. A whole
                // runtime program instead promises a completed value for every
                // requested closed root.
                const runtime_constructor = root.request_eligibility == .ineligible;
                if (self.program.moduleUnit() == null and !self.program.input.compile_time and root.payloadFor(.boxy) == .pending and
                    !runtime_constructor and !forwards)
                {
                    invariantFmt("a runtime entry wrapper has no completed Boxy value: module={d} root={d} kind={s} source={any} eligibility={s}", .{
                        @backingInt(self.module), @backingInt(root.id), @tagName(root.kind), root.source, @tagName(root.request_eligibility),
                    });
                }
                if (root.boxy_value) |stored| {
                    try self.push(.{ .restore = .{ .source = .{ .module = self.module }, .node = stored.node, .ty = self.currentWorker().ret } });
                } else switch (root.kind) {
                    .expect, .repl_expr, .callable_binding, .constant, .hoisted_constant, .numeral_conversion, .quote_conversion, .interpolation_conversion, .hoisted_validation => switch (root.payloadFor(.boxy)) {
                        // In a module's object, an evaluated root's wrapper
                        // produces the stored value: the object defines it
                        // for the other objects of a link that read the
                        // root. A program runs a root it is asked to run.
                        .const_node => |node| if (self.program.moduleUnit() != null)
                            try self.push(.{ .restore = .{ .source = .{ .module = self.module }, .node = node, .ty = self.currentWorker().ret, .root = wrapper.root } })
                        else
                            try self.tasks.append(self.allocator, .{ .root_body = wrapper.root }),
                        .fn_value => invariant("a Boxy root view exposed an LSS function"),
                        .pending, .unevaluated, .discarded, .expect, .runtime => try self.tasks.append(self.allocator, .{ .root_body = wrapper.root }),
                    },
                    // A literal argument's body is the conversion its root
                    // names, called on another module's literal.
                    .literal_argument => try self.lowerLiteralArgumentRoot(wrapper.root, root.literal_argument orelse invariant("a literal argument root names no literal")),
                }
            },
        }
        try self.run();

        self.tail_calls.loop_params = args.items;
        self.tail_calls.instance_start = params.len;
        defer self.tail_calls.loop_params = &.{};
        try self.finishProc(entry, body_start, args.items, ret_layout);
        if (reuse_param) |param| self.store.getProcSpecPtr(self.currentWorker().proc).erased_reuse_arg = .of(param);
    }

    /// The body of a generic hosted worker: a direct call of the extern at
    /// the declaration's own type. A variable slot sits inside a `Box`, a
    /// pointer whatever the variable is, so each value crosses as the bytes
    /// the calling Roc code holds, and the extern takes no descriptor
    /// (design.md "Host ABI").
    fn callGenericExtern(self: *Builder, symbol: []const u8, dispatch_index: u32, params: []const LocalId, param_types: []const TypeId, ret_ty: TypeId) Allocator.Error!void {
        const extern_args = try self.allocator.alloc(LocalId, params.len);
        defer self.allocator.free(extern_args);
        const extern_params = try self.allocator.alloc(LocalId, params.len);
        defer self.allocator.free(extern_params);
        for (params, param_types, extern_args, extern_params) |param, param_ty, *arg, *extern_param| {
            const abi = try self.program.layouts.hostAbiLayout(param_ty);
            extern_param.* = try self.closedLocal(abi);
            if (try self.closed(param_ty)) {
                arg.* = param;
                continue;
            }
            arg.* = try self.closedLocal(abi);
            try self.emitDyn(arg.*, .{ .copy = .{ .src = param, .desc = try self.descOf(param_ty) } });
        }
        const ret_abi = try self.program.layouts.hostAbiLayout(ret_ty);
        const extern_proc = try self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = self.program.programLocalIdentity("boxy.hosted_extern", @backingInt(self.worker_id)),
            .emission_unit = .isolated,
            .args = try self.store.addLocalSpan(extern_params),
            .ret_layout = ret_abi,
            .hosted = .some(.{ .symbol = try self.store.insertString(symbol), .dispatch_index = dispatch_index }),
        }, base.SourceLoc.none);
        const result = try self.closedLocal(ret_abi);
        try self.emitLinear(.{ .assign_call = .{ .target = result, .proc = extern_proc, .args = try self.store.addLocalSpan(extern_args), .next = undefined } });
        if (try self.closed(ret_ty)) {
            try self.pushValue(result);
        } else {
            const value = try self.localOf(ret_ty, .frame);
            try self.emitDyn(value, .{ .copy = .{ .src = result, .desc = try self.descOf(ret_ty) } });
            try self.pushValue(value);
        }
        try self.step(.ret);
    }

    /// Whether any local of this procedure lives in the dynamic frame region.
    fn hasDynamicFrame(self: *const Builder) bool {
        for (self.frame_locals.items) |local| {
            const dyn = self.store.localDyn(local) orelse continue;
            if (dyn.storage == .frame) return true;
        }
        return false;
    }

    /// Link the entry chain to the body and finish the procedure.
    pub fn finishProc(self: *Builder, entry: CFStmtId, body_start: CFStmtId, args: []const LocalId, ret_layout: layout.Idx) Allocator.Error!void {
        const worker = self.currentWorker().*;
        // A dynamic parameter that a self tail call changes is carried in
        // frame storage, so the call loops (design.md "Tail Return
        // Continuations"): the body's local for it becomes a frame local,
        // which the entry chain copies a fresh parameter into once the
        // region exists, and which each loop jump writes again.
        const changed = try self.allocator.alloc(bool, self.tail_calls.loop_params.len);
        defer self.allocator.free(changed);
        const carried = try self.tail_calls.changedDynamicParams(self.store, changed);
        const fresh_args = try self.allocator.dupe(LocalId, if (carried) args else &.{});
        defer self.allocator.free(fresh_args);
        const proc_args: []const LocalId = if (carried) fresh_args else args;
        if (carried) {
            if (args.ptr != self.tail_calls.loop_params.ptr) invariant("a procedure's loop parameters are not its parameters");
            for (args, changed, fresh_args) |param, is_changed, *proc_arg| {
                if (!is_changed) continue;
                const local = self.store.getLocal(param);
                const dyn = local.dyn orelse invariant("a carried loop parameter is not dynamic");
                if (dyn.storage != .param) invariant("a carried loop parameter is not a parameter");
                proc_arg.* = try self.addLocal(local);
                self.store.getLocalPtr(param).dyn_storage = .frame;
            }
        }
        const has_dynamic_frame = self.hasDynamicFrame();
        // Entry chain, then the dynamic frame region, then the body.
        if (has_dynamic_frame) {
            const frame_alloc: LIR.CFStmt = .{ .dyn = .{ .target = null, .data = try self.store.addStmtRow(LIR.DynOp, .frame_alloc), .next = undefined } };
            if (self.after_frame_start) |start| {
                // The frame region continues into the after-frame chain.
                var linked = frame_alloc;
                setNext(&linked, start);
                try self.fill(self.entry_hole, linked, .scaffold);
                self.entry_hole = self.after_frame_hole;
            } else try self.emitEntry(frame_alloc);
        } else if (self.after_frame_start != null) invariant("a dynamic capture record has no frame region");
        if (carried) {
            for (args, proc_args, changed) |param, proc_arg, is_changed| {
                if (!is_changed) continue;
                try self.emitEntry(.{ .dyn = .{ .target = param, .data = try self.store.addStmtRow(LIR.DynOp, .{ .copy = .{ .src = proc_arg, .desc = self.store.localDyn(param).?.desc } }), .next = undefined } });
            }
        }
        // The entry chain's last hole continues into the body: it becomes a
        // copy of the body's first statement.
        const proc_body: CFStmtId = if (entry == self.entry_hole) body_start else blk: {
            try self.store.replaceCFStmt(self.entry_hole, self.store.getCFStmt(body_start), self.store.stmtOrigin(body_start));
            // A self-tail loop re-enters the body after the entry chain,
            // whose descriptors every iteration shares.
            self.tail_calls.loop_entry = self.entry_hole;
            break :blk entry;
        };

        std.mem.sort(LocalId, self.frame_locals.items, {}, struct {
            fn lessThan(_: void, a: LocalId, b: LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lessThan);
        std.mem.sort(LIR.JoinPoint, self.join_points.items, {}, struct {
            fn lessThan(_: void, a: LIR.JoinPoint, b: LIR.JoinPoint) bool {
                return @backingInt(a.id) < @backingInt(b.id);
            }
        }.lessThan);
        const proc = self.store.getProcSpecPtr(worker.proc);
        proc.args = try self.store.addLocalSpan(proc_args);
        proc.ret_layout = ret_layout;
        proc.dyn_result = .of(self.result_local);
        proc.frame_locals = try self.store.addLocalSpan(self.frame_locals.items);
        proc.join_points = try self.store.addJoinPointSpan(self.join_points.items);
        proc.body = .some(proc_body);
        proc.shapes = self.store.shapes;
        self.store.shapes = .{};
        // A self call that passes every dynamic parameter along unchanged
        // reads no argument from the dynamic frame region, so with its
        // parameters known it loops even when the procedure has a region.
        if (has_dynamic_frame and self.tail_calls.loop_params.len == 0) self.tail_calls.self_calls = .replace_frame;
        var sites = try self.tail_calls.finish(self.store);
        if (carried) {
            if (sites) |*loop| loop.params = try self.store.addLocalSpan(args);
        }
        self.store.getProcSpecPtr(worker.proc).tail_calls = .of(sites);
        try self.store.recordBodyChunk(worker.proc, self.body_mark);
    }

    /// Crash with a checked runtime error; the value of type `ty` it stands
    /// for is never produced. A value whose type holds the erroneous type
    /// has no type of its own, and no reachable statement reads the
    /// zero-sized local standing for it.
    pub fn runtimeErrorValue(self: *Builder, ty: ?TypeId) Allocator.Error!void {
        const literal = try self.store.insertString("runtime error");
        try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal }, .checked_error = true } });
        try self.pushValue(if (ty) |value_ty| try self.localOf(value_ty, .frame) else try self.closedLocal(.zst));
    }

    /// A lambda worker in the uniform erased-callable ABI: its one argument
    /// is the packed argument record, and its captures hold the captured
    /// values followed by the outer worker's descriptors.
    pub fn lowerLambdaBody(self: *Builder, lambda_expr: ExprId) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const lambda = switch (self.bodies().exprDataKind(lambda_expr)) {
            .lambda => self.bodies().exprDataOf(lambda_expr, .lambda),
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a lambda worker's expression is not a lambda"),
        };
        self.locateProc(lambda_expr);
        if (worker.direct) return try self.lowerDirectLambdaBody(lambda);
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;

        // Captures: values, then the type table, unless the procedure's
        // calls pass it (`Program.perCall`).
        const capture_ptr = try self.closedLocal(.opaque_ptr);
        const per_call = self.program.perCall(self.worker_id);
        // A procedure whose calls pass its table reads it from its argument
        // record, before the captured values whose types it describes.
        const own_record: ?LocalId = if (per_call) try self.ownScopeArgs(worker) else null;
        const captured_words: usize = if (self.program.inputCount(self.worker_id) != 0 and !per_call) 1 else 0;
        const capture_count = worker.capture_types.len + captured_words;
        var capture_values: []LocalId = &.{};
        if (!try self.allClosed(worker.capture_types)) {
            _ = try self.beginReuseArg(.dynamic);
            capture_values = try self.dynamicCaptures(worker, capture_ptr, captured_words);
        } else if (capture_count != 0) {
            const capture_layout = try self.captureLayout(worker.capture_types, captured_words);
            _ = try self.beginReuseArg(.{ .static = capture_layout });
            // A record of zero-sized captures has no storage to read.
            const record: ?LocalId = if (capture_layout == .zst) null else try self.closedLocal(capture_layout);
            if (record) |loaded| try self.emitCaptureLoad(loaded, capture_ptr);
            capture_values = try self.allocator.alloc(LocalId, capture_count);
            for (capture_values, 0..) |*slot, index| {
                const field_layout = if (index < worker.capture_types.len)
                    try self.program.layouts.layoutOf(worker.capture_types[index])
                else
                    layout.Idx.opaque_ptr;
                slot.* = try self.closedLocal(field_layout);
                if (record) |loaded| {
                    try self.emitEntry(.{ .assign_ref = .{ .target = slot.*, .op = LIR.RefOp.field(loaded, @intCast(index)), .next = undefined } });
                } else {
                    if (field_layout != .zst) invariant("a zero-sized capture record holds a capture with storage");
                    try self.emitEntry(.{ .assign_struct = .{ .target = slot.*, .fields = LIR.LocalSpan.empty(), .next = undefined } });
                }
            }
        }
        if (captured_words != 0 and self.table_local == null) try self.beginTable(capture_values[worker.capture_types.len]);
        defer if (capture_count != 0) self.allocator.free(capture_values);
        for (worker.captures, 0..) |capture, index| try self.binders.put(self.allocator, capture.pattern, capture_values[index]);

        // The argument record.
        var args: std.ArrayList(LocalId) = .empty;
        defer args.deinit(self.allocator);
        var record_param: ?LocalId = null;
        const own_words: u32 = if (per_call) 1 else 0;
        if (own_record) |own| {
            record_param = own;
            try args.append(self.allocator, own);
        } else if (worker.params.len != 0) {
            record_param = try self.erasedParamLocal(worker.params);
            try args.append(self.allocator, record_param.?);
        }
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(worker.ret)) {
            ret_layout = try self.program.layouts.layoutOf(worker.ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(worker.ret, .result);
        }

        const body_start = try self.newHole();
        self.hole = body_start;
        if (lambda.args.len != worker.params.len) invariant("a lambda's arity differs from its type");
        for (lambda.args, worker.params, 0..) |pattern, param_ty, index| {
            const value = if (own_words != 0)
                try self.argsRecordField(record_param.?, @intCast(own_words + index), param_ty)
            else
                try self.erasedParamValue(record_param.?, worker.params, @intCast(index));
            try self.bindPattern(pattern, value, param_ty);
        }
        try self.tasks.append(self.allocator, .ret);
        try self.destination_types.put(self.allocator, lambda.body, worker.ret);
        try self.tail_exprs.put(self.allocator, lambda.body, {});
        try self.markResultExprs(lambda.body);
        try self.tasks.append(self.allocator, .{ .expr = lambda.body });
        try self.run();
        if (self.reuse_arg == null) _ = try self.beginReuseArg(.none);
        try self.finishErasedProc(entry, body_start, args.items, ret_layout, capture_ptr);
    }

    /// The body of a local procedure only direct calls reach
    /// (`Worker.direct`): an ordinary procedure whose parameters are its
    /// captured values, then its explicit parameters, then its type table
    /// when it has inputs.
    fn lowerDirectLambdaBody(self: *Builder, lambda: @FieldType(bodies_mod.ExprData, "lambda")) Allocator.Error!void {
        const worker = self.currentWorker().*;
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        // The table comes first: the parameters' descriptors are read from it.
        if (self.program.inputCount(self.worker_id) != 0) try self.beginTable(try self.closedLocal(.opaque_ptr));
        var args: std.ArrayList(LocalId) = .empty;
        defer args.deinit(self.allocator);
        for (worker.captures, worker.capture_types) |capture, capture_ty| {
            const param = try self.localOf(capture_ty, .param);
            try args.append(self.allocator, param);
            try self.binders.put(self.allocator, capture.pattern, param);
        }
        if (lambda.args.len != worker.params.len) invariant("a lambda's arity differs from its type");
        const params_start = args.items.len;
        for (worker.params) |param_ty| try args.append(self.allocator, try self.localOf(param_ty, .param));
        const instance_start = args.items.len;
        if (self.table_local) |table| try args.append(self.allocator, table);
        const reuse_kind = worker.key.lambda.reuse;
        const reuse_param: ?LocalId = if (reuse_kind != .none) try self.beginReuseArg(reuse_kind) else null;
        if (reuse_param) |param| try args.append(self.allocator, param);
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(worker.ret)) {
            ret_layout = try self.program.layouts.layoutOf(worker.ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(worker.ret, .result);
        }

        const body_start = try self.newHole();
        self.hole = body_start;
        for (lambda.args, worker.params, args.items[params_start..instance_start]) |pattern, param_ty, param| try self.bindPattern(pattern, param, param_ty);
        try self.tasks.append(self.allocator, .ret);
        try self.destination_types.put(self.allocator, lambda.body, worker.ret);
        try self.tail_exprs.put(self.allocator, lambda.body, {});
        try self.markResultExprs(lambda.body);
        try self.tasks.append(self.allocator, .{ .expr = lambda.body });
        try self.run();

        self.tail_calls.loop_params = args.items;
        self.tail_calls.instance_start = instance_start;
        defer self.tail_calls.loop_params = &.{};
        try self.finishProc(entry, body_start, args.items, ret_layout);
        if (reuse_param) |param| self.store.getProcSpecPtr(self.currentWorker().proc).erased_reuse_arg = .of(param);
    }

    /// An adapter's body (`WorkerKey.adapter`): each argument adapted to the
    /// called function's storage, the call, and its result adapted back.
    pub fn lowerAdapterBody(self: *Builder, from: TypeId) Allocator.Error!void {
        const worker = self.currentWorker().*;
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const capture_ptr = try self.closedLocal(.opaque_ptr);
        // Captures: the adapted function value, then the type table.
        const has_table = self.program.inputCount(self.worker_id) != 0;
        const capture_layout = try self.captureLayout(worker.capture_types, @intFromBool(has_table));
        const record = try self.closedLocal(capture_layout);
        _ = try self.beginReuseArg(.none);
        try self.emitCaptureLoad(record, capture_ptr);
        const inner = try self.closedLocal(try self.erasedLayout());
        try self.emitEntry(.{ .assign_ref = .{ .target = inner, .op = LIR.RefOp.field(record, 0), .next = undefined } });
        if (has_table) {
            const table = try self.closedLocal(.opaque_ptr);
            try self.emitEntry(.{ .assign_ref = .{ .target = table, .op = LIR.RefOp.field(record, 1), .next = undefined } });
            try self.beginTable(table);
        }
        var args: std.ArrayList(LocalId) = .empty;
        defer args.deinit(self.allocator);
        const record_param: ?LocalId = if (worker.params.len != 0) try self.erasedParamLocal(worker.params) else null;
        if (record_param) |param| try args.append(self.allocator, param);
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(worker.ret)) {
            ret_layout = try self.program.layouts.layoutOf(worker.ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(worker.ret, .result);
        }
        const body_start = try self.newHole();
        self.hole = body_start;
        const signature = switch (self.program.store.get(from)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("an adapted function value's type is not a function type"),
        };
        const from_params = try self.allocator.dupe(TypeId, self.program.store.span(signature.args));
        defer self.allocator.free(from_params);
        const adapted = try self.allocator.alloc(LocalId, worker.params.len);
        defer self.allocator.free(adapted);
        for (worker.params, from_params, adapted, 0..) |param_ty, from_ty, *value, index| {
            const arg = try self.erasedParamValue(record_param.?, worker.params, @intCast(index));
            value.* = try self.adaptValue(arg, param_ty, from_ty);
        }
        const result = try self.emitErasedCall(inner, from, adapted, signature.ret);
        try self.pushValue(try self.adaptValue(result, signature.ret, worker.ret));
        try self.tasks.append(self.allocator, .ret);
        try self.run();
        try self.finishErasedProc(entry, body_start, args.items, ret_layout, capture_ptr);
    }

    pub const StorageDifference = Program.StorageDifference;

    /// Where two types of one value differ (`Program.storageDifference`).
    pub fn storageDifference(self: *Builder, from_root: TypeId, to_root: TypeId) Allocator.Error!StorageDifference {
        return try self.program.storageDifference(from_root, to_root);
    }

    /// The value `value` of type `from` at type `to`, a type of the same
    /// value whose rows may be wider (design.md "Sealed Result Rows"):
    /// itself where the representations agree; converted between two closed
    /// types whose rows differ by the module's conversion worker; rebuilt by
    /// the descriptor-driven `adapt` where a row the body opens differs; and
    /// a function value adapting the calls where a function's signature does.
    pub fn adaptValue(self: *Builder, value: LocalId, from: TypeId, to: TypeId) Allocator.Error!LocalId {
        switch (try self.storageDifference(from, to)) {
            .none => {
                if (from != to and try self.closed(from) and try self.closed(to)) {
                    const from_layout = try self.program.layouts.layoutOf(from);
                    const to_layout = try self.program.layouts.layoutOf(to);
                    if (from_layout != to_layout) {
                        var from_text: std.Io.Writer.Allocating = .init(self.allocator);
                        defer from_text.deinit();
                        var to_text: std.Io.Writer.Allocating = .init(self.allocator);
                        defer to_text.deinit();
                        self.debugTypeText(from, &from_text.writer, 0) catch {};
                        self.debugTypeText(to, &to_text.writer, 0) catch {};
                        invariantFmt("types of one storage have different layouts: {s} vs {s}", .{ from_text.written(), to_text.written() });
                    }
                }
                return value;
            },
            .rows => {
                if (try self.closed(from) and try self.closed(to)) return try self.convertRows(value, from, to);
                const target = try self.localOf(to, .frame);
                try self.emitAdapt(target, value, from, to);
                return target;
            },
            .function => {
                const adapter = try self.program.adapterWorker(self.worker_id, from, to);
                const inputs = try self.descInputWords(0, self.program.descCount(adapter));
                const static_inputs = for (inputs) |word| {
                    if (word == .recipe and try self.readsInputs(word.recipe)) break false;
                } else true;
                if (static_inputs and self.constant_slots.contains(value)) return self.staticClosure(adapter, &.{value}, &.{from}, inputs, false, null);
                return try self.packClosure(adapter, &.{value}, &.{from}, inputs);
            },
        }
    }

    /// A produced value `value` of its own type `from` at its destination
    /// type `to` (`retagTarget`): between two closed types, `adaptValue`'s
    /// static conversion; otherwise a destination at least one of whose
    /// rows a type variable of the body opens, so the value is rebuilt by
    /// the descriptor-driven `adapt` in a local of the destination's kind,
    /// whatever the two types' difference (a closed value's bytes placed in
    /// dynamic storage, or a row re-tagged by name).
    pub fn retagValue(self: *Builder, value: LocalId, from: TypeId, to: TypeId) Allocator.Error!LocalId {
        if (try self.closed(from) and try self.closed(to)) return try self.adaptValue(value, from, to);
        const target = try self.localOf(to, .frame);
        try self.emitAdapt(target, value, from, to);
        return target;
    }

    /// `value` of the closed type `from` converted to the closed type `to`,
    /// whose rows widen `from`'s (design.md "Sealed Result Rows"): itself
    /// when the two types commit one layout, otherwise the result of this
    /// module's conversion worker for the pair. A direct call's own result is
    /// converted in place, so that its switch sees which outcome the callee
    /// returned.
    pub fn convertRows(self: *Builder, value: LocalId, from: TypeId, to: TypeId) Allocator.Error!LocalId {
        if (try self.program.layouts.layoutOf(from) == try self.program.layouts.layoutOf(to)) return value;
        if (self.last_call_result == value and !try self.hasNoValue(from)) return try self.convertValue(value, from, to);
        const worker = try self.program.convertWorker(self.module, from, to);
        const target = try self.localOf(to, .frame);
        try self.emitLinear(.{ .assign_call = .{ .target = target, .proc = self.program.worker(worker).proc, .args = try self.store.addLocalSpan(&.{value}), .next = undefined } });
        return target;
    }

    /// Whether `ty` is a tag union without a tag.
    fn hasNoValue(self: *Builder, ty: TypeId) Allocator.Error!bool {
        return switch (self.program.store.get(try self.structuralType(ty))) {
            .tag_union => |tag_union| self.program.store.tagSpan(tag_union.tags).len == 0,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => false,
        };
    }

    /// A conversion worker's body (`WorkerKey.convert`): its one parameter
    /// converted to its result type along the coercion's reach.
    pub fn lowerConvertBody(self: *Builder, from: TypeId, to: TypeId) Allocator.Error!void {
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const param = try self.localOf(from, .param);
        const ret_layout = try self.program.layouts.layoutOf(to);
        const body_start = try self.newHole();
        self.hole = body_start;
        const result = try self.convertValue(param, from, to);
        if (self.hole != null) try self.emitTerminal(.{ .ret = .{ .value = result } });
        try self.finishProc(entry, body_start, &.{param}, ret_layout);
    }

    /// `value` of `from` rebuilt at `to`, one reached row at a time: a
    /// switch on the source discriminant whose arm for each source variant
    /// builds the destination's variant of the same name, with each payload
    /// whose types differ converted in turn (`adaptValue`, which reaches
    /// the worker for that pair). Positions outside the reach are identical
    /// on both sides by the checker's rule.
    fn convertValue(self: *Builder, value: LocalId, from_raw: TypeId, to_raw: TypeId) Allocator.Error!LocalId {
        const store = &self.program.store;
        const from = try self.structuralType(from_raw);
        const to = try self.structuralType(to_raw);
        const from_union = switch (store.get(from)) {
            .tag_union => |union_ty| union_ty,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a row conversion's source is not a tag union"),
        };
        switch (store.get(to)) {
            .tag_union => {},
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a row conversion's destination is not a tag union"),
        }
        // Building payloads interns types, which may grow the store under
        // its own spans.
        const from_tags = try self.allocator.dupe(types.Tag, store.tagSpan(from_union.tags));
        defer self.allocator.free(from_tags);
        if (from_tags.len == 0) {
            // No value has the empty row, so no conversion of one runs.
            try self.emitTerminal(.runtime_error);
            return try self.localOf(to_raw, .frame);
        }
        const result = try self.localOf(to_raw, .frame);
        const join = self.freshJoin();
        const after = try self.declareMergeJoin(join, result, null);
        const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(from));
        const arms = try self.allocator.alloc(CFStmtId, from_tags.len);
        defer self.allocator.free(arms);
        if (from_tags.len > 1) {
            if (committed.tag != .tag_union) invariant("a tag union of several variants has no discriminant storage");
            const discriminant = try self.closedLocal(.u32);
            try self.emitLinear(.{ .assign_ref = .{ .target = discriminant, .op = LIR.RefOp.discriminant(value), .next = undefined } });
            for (arms) |*arm| arm.* = try self.newHole();
            const branches = try self.allocator.alloc(LIR.CFSwitchBranch, from_tags.len - 1);
            defer self.allocator.free(branches);
            for (branches, 0..) |*branch, index| branch.* = .{ .value = @intCast(index), .body = arms[index] };
            try self.emitTerminal(.{ .switch_stmt = .{ .cond = discriminant, .branches = try self.store.addCFSwitchBranches(branches), .default_branch = arms[from_tags.len - 1] } });
        } else {
            arms[0] = try self.currentHole();
        }
        for (from_tags, arms, 0..) |tag, arm, variant| {
            self.hole = arm;
            const payload_types = try self.allocator.dupe(TypeId, store.span(tag.payloads));
            defer self.allocator.free(payload_types);
            const destination = self.ownTag(to, tag.name, payload_types.len);
            const destination_payloads = try self.allocator.dupe(TypeId, store.span(destination.payloads));
            defer self.allocator.free(destination_payloads);
            const values = try self.allocator.alloc(LocalId, payload_types.len);
            defer self.allocator.free(values);
            var held: ?LocalId = null;
            for (values, payload_types, destination_payloads, 0..) |*slot, payload_ty, destination_ty, index| {
                const payload = try self.readTagPayload(value, from, variant, payload_types, index, &held);
                slot.* = try self.adaptValue(payload, payload_ty, destination_ty);
            }
            const built = try self.buildTag(to_raw, tag.name, values);
            try self.emitJump(join, built);
        }
        self.hole = after;
        return result;
    }

    /// Dictionary `dictionary` of callable type `from` adapted to `to`: an
    /// immortal callable of the adapter worker (`WorkerKey.adapter`)
    /// capturing the dictionary and this worker's descriptors, as an adapted
    /// function value captures them, where the two types store the
    /// function's signature differently.
    pub fn adaptDictionary(self: *Builder, dictionary: Word, from: TypeId, to: TypeId) Allocator.Error!Word {
        switch (try self.storageDifference(from, to)) {
            .none => return dictionary,
            .function => {
                // The adapter captures the dictionary, then its table.
                const adapter = try self.program.adapterWorker(self.worker_id, from, to);
                const descs = try self.descInputWords(0, self.program.descCount(adapter));
                var captures: [2]Word = .{ dictionary, undefined };
                const count: usize = if (descs.len == 0) 1 else 2;
                if (descs.len != 0) captures[1] = try self.tableWord(adapter, descs);
                return .{ .recipe = try self.recipes.intern(.{ .callable = .{ .entry = adapter, .captures = captures[0..count] } }) };
            },
            .rows => invariant("two callable types of a dictionary differ outside the signature of the function it is"),
        }
    }

    /// The argument record of a procedure whose calls pass its type table
    /// (`Program.perCall`): the table, which this reads first, then the
    /// explicit arguments.
    pub fn ownScopeArgs(self: *Builder, worker: lower.Worker) Allocator.Error!LocalId {
        // The table is read through the descriptor of just the leading word.
        // With no explicit arguments that is the whole record's descriptor,
        // defined before the record is addressed. Otherwise the record's
        // descriptor composes from the table, so it is defined right after
        // the table is read, in the entry chain. Every use of the record that
        // reads that descriptor still comes later: the body reads each
        // explicit argument out of the record (`argsRecordField`), so the
        // record's release follows those reads.
        const prefix_desc = try self.argsDesc(1, &.{});
        const desc = if (worker.params.len == 0) prefix_desc else try self.closedLocal(.opaque_ptr);
        const record = try self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = desc, .storage = .param } });
        const table = try self.closedLocal(.opaque_ptr);
        try self.emitEntry(.{ .dyn = .{ .target = table, .data = try self.store.addStmtRow(LIR.DynOp, .{ .field_addr = .{ .base = record, .desc = prefix_desc, .field_index = .{ .immediate = 0 } } }), .next = undefined } });
        try self.beginTable(table);
        if (worker.params.len != 0) {
            const full_desc = try self.argsDesc(1, try self.descWords(worker.params));
            try self.emitEntry(.{ .assign_ref = .{ .target = desc, .op = LIR.RefOp.local(full_desc), .next = undefined } });
        }
        // Computed before taking the record's pointer: materializing field
        // descriptors adds locals, which can move the local store.
        const product = try self.productShapeFields(1, worker.params, &.{}, &.{});
        self.store.getLocalPtr(record).product = product;
        return record;
    }

    /// Read a dynamic capture record at `capture_ptr`: its own descriptor
    /// and capacity, then `word_count` descriptor and dictionary words
    /// (which the captured values' descriptors compose from), then the
    /// captured values. Returns the values, then the words.
    pub fn dynamicCaptures(self: *Builder, worker: lower.Worker, capture_ptr: LocalId, word_count: usize) Allocator.Error![]LocalId {
        // The leading words own nothing and determine every descriptor, so
        // the entry chain reads them as a closed record of words.
        const leading = capture_record_leading_words + word_count;
        const prefix_fields = try self.allocator.alloc(layout.StructField, leading);
        defer self.allocator.free(prefix_fields);
        for (prefix_fields, 0..) |*field, index| field.* = .{ .index = @intCast(index), .layout = .opaque_ptr };
        const prefix = try self.closedLocal(try self.program.result.layouts.putStructFields(prefix_fields));
        try self.emitEntry(try self.captureLoadStmt(prefix, capture_ptr));
        const record_desc = try self.closedLocal(.opaque_ptr);
        try self.emitEntry(.{ .assign_ref = .{ .target = record_desc, .op = LIR.RefOp.field(prefix, 0), .next = undefined } });
        const values = try self.allocator.alloc(LocalId, worker.capture_types.len + word_count);
        for (0..word_count) |index| {
            const word = try self.closedLocal(.opaque_ptr);
            try self.emitEntry(.{ .assign_ref = .{ .target = word, .op = LIR.RefOp.field(prefix, @intCast(capture_record_leading_words + index)), .next = undefined } });
            values[worker.capture_types.len + index] = word;
        }
        // The captured values' types are read from the table, so it is read
        // before them, and before the record's ownership shape names their
        // descriptors.
        if (word_count != 0) try self.beginTable(values[worker.capture_types.len]);
        if (worker.capture_types.len == 0) return values;
        // The whole record is loaded as a closed one is, into frame storage
        // once the frame region exists: ARC borrows it from the allocation
        // the reuse argument holds, or takes it, so that the captures of a
        // closure handed over unshared reach the body unshared and its field
        // reads move them out.
        const record_product = try self.productShapeFields(leading, worker.capture_types, &.{}, &.{});
        const record = try self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = record_desc, .storage = .frame }, .product = record_product });
        self.captures_after_frame = true;
        try self.emitCaptureRead(try self.captureLoadStmt(record, capture_ptr));
        for (worker.capture_types, 0..) |ty, index| {
            const local = try self.localOf(ty, .frame);
            try self.emitCaptureRead(.{ .assign_ref = .{ .target = local, .op = LIR.RefOp.field(record, @intCast(leading + index)), .next = undefined } });
            values[index] = local;
        }
        return values;
    }

    pub fn erasedLayout(self: *Builder) Allocator.Error!layout.Idx {
        return self.program.result.layouts.insertErasedCallable();
    }

    /// Load an erased worker's capture record (closed fields of
    /// `field_layouts`) at the start of its entry chain, returning its fields.
    pub fn loadCaptures(self: *Builder, capture_ptr: LocalId, field_layouts: []const layout.Idx) Allocator.Error![]LocalId {
        const fields = try self.allocator.alloc(layout.StructField, field_layouts.len);
        defer self.allocator.free(fields);
        for (fields, field_layouts, 0..) |*field, field_layout, index| field.* = .{ .index = @intCast(index), .layout = field_layout };
        const record_layout = try self.program.result.layouts.putStructFields(fields);
        const values = try self.allocator.alloc(LocalId, field_layouts.len);
        if (record_layout == .zst) {
            // Zero-sized captures are stored nowhere; each is built empty.
            for (values, field_layouts) |*value, field_layout| {
                if (field_layout != .zst) invariant("a zero-sized capture record holds a capture with storage");
                value.* = try self.closedLocal(.zst);
                try self.emitEntry(.{ .assign_struct = .{ .target = value.*, .fields = LIR.LocalSpan.empty(), .next = undefined } });
            }
            return values;
        }
        const record = try self.closedLocal(record_layout);
        try self.emitCaptureLoad(record, capture_ptr);
        for (values, field_layouts, 0..) |*value, field_layout, index| {
            value.* = try self.closedLocal(field_layout);
            try self.emitEntry(.{ .assign_ref = .{ .target = value.*, .op = LIR.RefOp.field(record, @intCast(index)), .next = undefined } });
        }
        return values;
    }

    /// Read an erased worker's capture bytes at `capture_ptr` into `target`
    /// at the start of its entry chain. The worker's reuse argument names the
    /// allocation those bytes live in whenever the caller transferred it, so
    /// ARC reads the captures out of it as `Box.unbox` reads a payload out of
    /// its box.
    pub fn emitCaptureLoad(self: *Builder, target: LocalId, capture_ptr: LocalId) Allocator.Error!void {
        try self.emitEntry(try self.captureLoadStmt(target, capture_ptr));
    }

    fn captureLoadStmt(self: *Builder, target: LocalId, capture_ptr: LocalId) Allocator.Error!LIR.CFStmt {
        const owner = self.reuse_arg orelse invariant("an erased worker read its captures before its reuse argument");
        return .{ .assign_low_level = .{
            .target = target,
            .op = .erased_capture_load,
            .rc_effect = try self.store.addRcEffect(LIR.LowLevel.erased_capture_load.rcEffect()),
            .args = try self.store.addLocalSpan(&.{ capture_ptr, owner }),
            .next = undefined,
        } };
    }

    /// Emit a statement reading the worker's captures: into the entry
    /// chain, or, for a dynamic capture record (`dynamicCaptures`), after
    /// the dynamic frame region that holds the record is placed.
    fn emitCaptureRead(self: *Builder, stmt: LIR.CFStmt) Allocator.Error!void {
        if (!self.captures_after_frame) return self.emitEntry(stmt);
        if (definedLocal(stmt)) |target| try self.after_frame_locals.put(self.allocator, target, {});
        const hole = try self.afterFrameHole();
        const next = try self.newHole();
        var linked = stmt;
        setNext(&linked, next);
        try self.fill(hole, linked, .scaffold);
        self.after_frame_hole = next;
    }

    /// The after-frame chain's end, starting the chain if it has none.
    fn afterFrameHole(self: *Builder) Allocator.Error!CFStmtId {
        if (self.after_frame_start == null) {
            const start = try self.newHole();
            self.after_frame_start = start;
            self.after_frame_hole = start;
        }
        return self.after_frame_hole;
    }

    /// Run `emit` as `emitIntoEntry` does, with its own statements going to
    /// the after-frame chain instead, for a value made of after-frame locals.
    /// What it places in the entry chain still goes there.
    fn emitIntoAfterFrame(self: *Builder, comptime emit: anytype, args: anytype) Allocator.Error!LocalId {
        if (self.emitting_entry) invariant("the entry chain read a local the after-frame chain defines");
        const saved_hole = self.hole;
        const saved_last = self.last_stmt;
        self.hole = try self.afterFrameHole();
        const result = try @call(.auto, emit, .{self} ++ args);
        self.after_frame_hole = self.hole orelse invariant("an after-frame emission diverged");
        self.hole = saved_hole;
        self.last_stmt = saved_last;
        try self.after_frame_locals.put(self.allocator, result, {});
        return result;
    }

    /// Begin an erased-ABI worker whose captures are `field_layouts`: entry
    /// chain, capture pointer, argument record, and result. Returns what
    /// `finishErasedWorker` needs.
    pub const ErasedStart = struct {
        entry: CFStmtId,
        body_start: CFStmtId,
        capture_ptr: LocalId,
        captures: []LocalId,
        args: []LocalId,
        record: ?LocalId,
        ret_layout: layout.Idx,
    };

    /// The worker's reuse argument holds an allocation of kind `reuse`
    /// (`beginReuseArg`).
    pub fn beginErasedWorker(self: *Builder, field_layouts: []const layout.Idx, reuse: ReuseKind) Allocator.Error!ErasedStart {
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const capture_ptr = try self.closedLocal(.opaque_ptr);
        _ = try self.beginReuseArg(reuse);
        const captures = if (field_layouts.len == 0) try self.allocator.alloc(LocalId, 0) else try self.loadCaptures(capture_ptr, field_layouts);
        return .{
            .entry = entry,
            .body_start = undefined,
            .capture_ptr = capture_ptr,
            .captures = captures,
            .args = &.{},
            .record = null,
            .ret_layout = undefined,
        };
    }

    /// The entry of a template worker reached through a dictionary.
    /// A root's host-visible wrapper: its checked arguments, passed to the
    /// root's target with the hidden arguments the root's instantiation
    /// names, or to the function value compile-time evaluation stored.
    /// A static data initializer's body: the requested stored constant,
    /// restored at its type.
    pub fn lowerStaticDataInitializer(self: *Builder) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const request = worker.static_data_request.?;
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const ret_layout = try self.program.layouts.layoutOf(worker.ret);
        const body_start = try self.newHole();
        self.hole = body_start;
        const owner = self.program.moduleByKey(checked.constModuleId(request.const_locator));
        self.program.assertConstReadable(owner, request.const_locator);
        try self.tasks.append(self.allocator, .ret);
        if (rootOfConstRef(owner, request.const_locator)) |root_id| {
            if (owner.view.compile_time_roots.root(root_id).payloadFor(.boxy) == .pending) {
                try self.pendingValueRead(owner.index, root_id, worker.ret);
                try self.run();
                return try self.finishProc(entry, body_start, &.{}, ret_layout);
            }
        }
        const boxy_value = if (rootOfConstRef(owner, request.const_locator)) |root_id| owner.view.compile_time_roots.root(root_id).boxy_value else null;
        if (boxy_value) |stored| try self.tasks.append(self.allocator, .{ .restore = .{ .source = .{ .module = owner.index }, .node = stored.node, .ty = worker.ret } }) else switch (owner.view.const_templates.get(request.const_locator).state) {
            .stored_const => |stored| try self.tasks.append(self.allocator, .{ .restore = .{ .source = .{ .module = owner.index }, .node = request.node orelse stored.node, .ty = worker.ret } }),
            .unimplemented => |unimplemented| {
                self.region = unimplemented.region;
                try self.crashValue(@import("../common.zig").unimplemented_declaration_crash, worker.ret);
            },
            // A provided data export is a closed constant, which
            // compile-time evaluation stores before any runtime lowering.
            .eval_template, .reserved => invariant("a static data request names a constant compile-time evaluation did not store"),
        }
        try self.run();
        try self.finishProc(entry, body_start, &.{}, ret_layout);
    }

    pub fn lowerRootWrapper(self: *Builder) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const request = worker.root_request.?;
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const params = try self.allocator.alloc(LocalId, worker.params.len);
        defer self.allocator.free(params);
        for (params, worker.params) |*param, param_ty| param.* = try self.localOf(param_ty, .param);
        const ret_layout = try self.program.layouts.layoutOf(worker.ret);
        const body_start = try self.newHole();
        self.hole = body_start;

        const fn_ty = try self.program.store.intern(.{ .function = .{ .args = worker.params, .ret = worker.ret, .effectful = false } });
        // Null for a rejected binding: checking reported its error, and the
        // root crashes with the checked runtime error when called.
        const callee: ?Callee = if (request.procedure_template) |template|
            .{ .worker = try self.program.templateRefWorker(template) }
        else if (request.procedure_binding) |binding| switch (self.view.view.top_level_procedure_bindings.bindings.items()[@backingInt(binding)].body) {
            .direct_template => |direct| .{ .worker = try self.program.templateRefWorker(Program.directTemplate(direct.template)) },
            // An exact procedure alias calls what it names.
            .callable_eval_template => |template| if (self.view.view.callable_eval_templates.templates[@backingInt(template)].forwarded_lookup != .none)
                .{ .alias = try self.aliasCallee(self.module, template, .body) }
            else
                .{ .callable_eval = .{ .module = self.module, .template = template } },
            .checked_error => null,
        } else if (request.procedure_use) |use|
            try self.procedureUseCallee(use)
        else
            invariantFmt("a {s} root names no procedure", .{@tagName(request.kind)});

        try self.tasks.append(self.allocator, .ret);
        if (callee) |target_callee| switch (target_callee) {
            .worker => |target| {
                const target_worker = self.program.worker(target).*;
                const formal = try self.program.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
                const bound = try self.relateWorkerVariables(target, formal, fn_ty);
                defer self.allocator.free(bound);
                const hidden = try self.allocator.alloc(Word, bound.len + target_worker.dictionary_params.len + target_worker.literal_params);
                defer self.allocator.free(hidden);
                try self.derivedLiteralArgs(target, bound, hidden[bound.len + target_worker.dictionary_params.len ..]);
                var overrides: []const Tables.ScopedOverride = &.{};
                if (target_worker.dictionary_params.len != 0) {
                    const span = request.root_evidence orelse invariant("a root whose target takes dictionaries has no root evidence");
                    const owner = self.program.moduleByKey(span.checked_module);
                    if (owner.index != self.module) invariant("a root's evidence was recorded by another module");
                    const evidence = owner.view.static_dispatch_plans.evidence_refs.items()[span.span.start..][0..span.span.len];
                    const context = self.templateParamContext(target, bound);
                    overrides = try self.evidenceOverrides(evidence, context.params);
                    for (target_worker.dictionary_params, hidden[bound.len..][0..target_worker.dictionary_params.len]) |param_index, *dict| {
                        if (param_index >= evidence.len) invariant("a root's evidence does not cover its target's dictionaries");
                        dict.* = try self.paramDictionary(evidence, param_index, context);
                    }
                }
                for (bound, hidden[0..bound.len]) |ty, *desc| desc.* = try self.descWordIn(ty, overrides);
                for (params) |param| try self.pushValue(param);
                try self.finishCall(target, hidden, bound, worker.params, try self.program.signatureAt(target, target_worker.ret, bound), worker.ret);
            },
            .alias => |alias| {
                const evidence: []const static_dispatch.CheckedEvidence = if (request.root_evidence) |span| blk: {
                    const owner = self.program.moduleByKey(span.checked_module);
                    if (owner.index != self.module) invariant("a root's evidence was recorded by another module");
                    break :blk owner.view.static_dispatch_plans.evidence_refs.items()[span.span.start..][0..span.span.len];
                } else &.{};
                const instance = try self.aliasUseInstance(alias, &.{}, evidence, fn_ty, .literal);
                defer self.allocator.free(instance.hidden);
                for (params) |param| try self.pushValue(param);
                try self.finishCall(alias.target, instance.hidden, instance.bound, worker.params, instance.ret, worker.ret);
            },
            .callable_eval => |eval| {
                try self.tasks.append(self.allocator, .{ .finish_erased_call = .{ .fn_ty = fn_ty, .arg_count = @intCast(params.len), .result = worker.ret } });
                var index = params.len;
                while (index > 0) {
                    index -= 1;
                    try self.tasks.append(self.allocator, .{ .push_value = params[index] });
                }
                try self.tasks.append(self.allocator, .{ .restore_callable_eval = .{ .module = eval.module, .template = eval.template, .ty = fn_ty } });
            },
        } else try self.runtimeErrorValue(worker.ret);
        try self.run();
        try self.finishProc(entry, body_start, params, ret_layout);
    }

    /// A default expression's worker: the expression, in the scope of its
    /// own type's variables, whose descriptors are its parameters.
    pub fn lowerDefaultBody(self: *Builder, expr: ExprId) Allocator.Error!void {
        const worker = self.currentWorker().*;
        self.locateProc(expr);
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const has_table = self.program.inputCount(self.worker_id) != 0;
        var table_arg: [1]LocalId = undefined;
        if (has_table) {
            table_arg[0] = try self.closedLocal(.opaque_ptr);
            try self.beginTable(table_arg[0]);
        }
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(worker.ret)) {
            ret_layout = try self.program.layouts.layoutOf(worker.ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(worker.ret, .result);
        }
        const body_start = try self.newHole();
        self.hole = body_start;
        try self.tasks.append(self.allocator, .ret);
        try self.tasks.append(self.allocator, .{ .own_expr = expr });
        try self.run();
        try self.finishProc(entry, body_start, if (has_table) &table_arg else &.{}, ret_layout);
    }

    /// A value-form expression's initializer body (`WorkerKey.inline_literal`):
    /// the expression's own value, built from its literals.
    pub fn lowerInlineLiteralInitializer(self: *Builder, expr: ExprId) Allocator.Error!void {
        const worker = self.currentWorker().*;
        self.locateProc(expr);
        self.entry_hole = try self.newHole();
        const entry = self.entry_hole;
        const ret_layout = try self.program.layouts.layoutOf(worker.ret);
        const body_start = try self.newHole();
        self.hole = body_start;
        // The reader may construct this value at a wider row than its
        // checked expression. Freeze that representation, not the narrower
        // value the initializer would build without the reader's destination.
        if (self.bodies().rowCoercion(expr) != null) {
            try self.coerced_destinations.put(self.allocator, expr, worker.ret);
        } else {
            try self.destination_types.put(self.allocator, expr, worker.ret);
        }
        try self.tasks.append(self.allocator, .ret);
        try self.tasks.append(self.allocator, .{ .own_expr = expr });
        try self.run();
        try self.finishProc(entry, body_start, &.{}, ret_layout);
    }

    /// The value of the `??` default `default` for a field of type
    /// `field_ty`: its declaring module's default expression, evaluated now
    /// at the instantiation the field's type gives its variables.
    /// The construction's omission of the field is the edge instantiating
    /// the default's scheme, whose literal arguments it passes.
    pub fn defaultValue(self: *Builder, omitted: lower.OmittedDefault, field_ty: TypeId) Allocator.Error!LocalId {
        return self.fieldDefaultValue(try self.program.modules.fieldDefault(self.module, omitted.default), field_ty, .{ .omission = omitted.omission });
    }

    /// Materialize a default whose declaring module is already program-owned.
    /// Its literal arguments are `edge`'s, or, for a materialization checking
    /// recorded no edge for (a derived parser's missing field), derived from
    /// the field's type.
    pub fn fieldDefaultValue(self: *Builder, default: types.FieldDefault, field_ty: TypeId, edge: ?checked.LiteralEdge) Allocator.Error!LocalId {
        const worker_id = try self.program.defaultWorker(default.module, try self.program.defaultAt(default.module, default.ordinal));
        const worker = self.program.worker(worker_id).*;
        const fn_ty = try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = field_ty, .effectful = false } });
        const bound = try self.boundTypesAt(worker_id, &.{}, &.{}, fn_ty);
        defer self.allocator.free(bound);
        const inputs = try self.allocator.alloc(Word, bound.len + worker.literal_params);
        defer self.allocator.free(inputs);
        for (bound, inputs[0..bound.len]) |ty, *desc| desc.* = try self.descWord(ty);
        if (edge) |omission| {
            try self.fillLiteralArgs(worker_id, omission, inputs[bound.len..]);
        } else {
            try self.derivedLiteralArgs(worker_id, bound, inputs[bound.len..]);
        }
        const args = try self.callArgs(&.{}, worker_id, inputs);
        defer self.allocator.free(args);
        const ret = try self.program.signatureAt(worker_id, worker.ret, bound);
        const target = try self.localOf(ret, .frame);
        try self.emitLinear(.{ .assign_call = .{ .target = target, .proc = worker.proc, .args = try self.store.addLocalSpan(args), .next = undefined } });
        return try self.adaptValue(target, ret, field_ty);
    }

    pub fn lowerMethodEntry(self: *Builder, target: WorkerId) Allocator.Error!void {
        const worker = self.currentWorker().*;
        // The entry captures its type table, whose inputs are the target's:
        // its descriptors, then its dictionaries, then its literal
        // arguments.
        const has_table = self.program.inputCount(self.worker_id) != 0;
        var start = try self.beginErasedWorker(if (has_table) &.{.opaque_ptr} else &.{}, .none);
        defer self.allocator.free(start.captures);
        if (has_table) try self.beginTable(start.captures[0]);
        const inputs = try self.allInputWords();
        try self.runErasedBody(&start, worker.params, worker.ret, .{ .call = .{ .target = target, .inputs = inputs } });
    }

    /// A structural method over the one descriptor its dictionary captures.
    pub fn lowerStructuralMethod(self: *Builder, method: lower.StructuralMethod) Allocator.Error!void {
        const worker = self.currentWorker().*;
        var start = try self.beginErasedWorker(&.{.opaque_ptr}, .none);
        defer self.allocator.free(start.captures);
        try self.beginTable(start.captures[0]);
        try self.runErasedBody(&start, worker.params, worker.ret, .{ .structural = method });
    }

    /// A derived map over the tag union its first captured descriptor
    /// describes: the selected variant's payloads are read, its selected
    /// payload transformed, and the variant rebuilt under the output
    /// union's descriptor; any other variant is re-tagged by name, its
    /// payloads unchanged.
    pub fn lowerStructuralMap(self: *Builder, map: lower.StructuralMap) Allocator.Error!void {
        const worker = self.currentWorker().*;
        var start = try self.beginErasedWorker(&.{.opaque_ptr}, .none);
        defer self.allocator.free(start.captures);
        try self.beginTable(start.captures[0]);
        try self.runErasedBody(&start, worker.params, worker.ret, .{ .structural_map = map });
    }

    /// The two branches of a derived map over `input` (of the structural
    /// type parameter `input_ty`) with `transform`: each returns the
    /// worker's result of type `output_ty`.
    fn structuralMapBranches(self: *Builder, map: lower.StructuralMap, input: LocalId, transform: LocalId, input_ty: TypeId, output_ty: TypeId) Allocator.Error!void {
        const store = &self.program.store;
        const input_desc = try self.varDesc(0);
        const output_desc = try self.varDesc(1);
        const discriminant = try self.closedLocal(.u32);
        try self.emitDyn(discriminant, .{ .tag_discriminant = .{ .base = input, .desc = input_desc } });
        const selected = try self.indexLocal(try self.tagIndexIn(try self.inputWord(0), map.name));
        const is_selected = try self.closedLocal(.bool);
        try self.emitLowLevel(is_selected, .num_is_eq, &.{ discriminant, selected });
        const holes = try self.emitBoolSwitch(is_selected);

        self.hole = holes.then;
        const payloads = try self.allocator.alloc(LocalId, map.arity);
        defer self.allocator.free(payloads);
        for (payloads, 0..) |*payload, index| {
            const payload_ty = try store.variable(@intCast(2 + index));
            const view = try self.localOf(payload_ty, .view);
            try self.emitDyn(view, .{ .tag_payload_addr = .{ .base = input, .desc = input_desc, .payload_index = @intCast(index) } });
            const copy = try self.localOf(payload_ty, .frame);
            try self.emitDyn(copy, .{ .copy = .{ .src = view, .desc = try self.varDesc(2 + index) } });
            payload.* = copy;
        }
        const transform_ty = try store.intern(.{ .function = .{
            .args = &.{try store.variable(2 + map.payload_index)},
            .ret = try store.variable(2 + map.arity),
            .effectful = map.effectful,
        } });
        payloads[map.payload_index] = try self.emitErasedCall(transform, transform_ty, &.{payloads[map.payload_index]}, try store.variable(2 + map.arity));
        const mapped = try self.localOf(output_ty, .frame);
        try self.emitDyn(mapped, .{ .tag = .{ .desc = output_desc, .discriminant = try self.tagIndexIn(try self.inputWord(1), map.name), .payloads = try self.store.addLocalSpan(payloads) } });
        try self.pushValue(mapped);
        try self.step(.ret);

        self.hole = holes.otherwise;
        const unchanged = try self.localOf(output_ty, .frame);
        try self.emitDyn(unchanged, .{ .adapt = .{ .src = input, .plan = try self.adaptPlanIn(try self.descWord(input_ty), try self.inputWord(1)) } });
        try self.pushValue(unchanged);
        try self.step(.ret);
    }

    /// A crashing dictionary method: it crashes as the dispatch it stands
    /// for would.
    pub fn lowerCrashDictionary(self: *Builder, kind: lower.CrashDictionary) Allocator.Error!void {
        const start = try self.beginErasedWorker(&.{}, .none);
        defer self.allocator.free(start.captures);
        const body_start = try self.newHole();
        self.hole = body_start;
        try self.emitDispatchCrash(kind);
        try self.finishErasedProc(start.entry, body_start, &.{}, .zst, start.capture_ptr);
    }

    /// The crash of a dispatch that cannot run: a rejected one is checked-
    /// error code, an unreachable one an ordinary crash.
    pub fn emitDispatchCrash(self: *Builder, kind: lower.CrashDictionary) Allocator.Error!void {
        switch (kind) {
            .checked_error => {
                const literal = try self.store.insertString("method dispatch failed to check");
                try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal }, .checked_error = true } });
            },
            .unreachable_value => {
                const literal = try self.store.insertString("dispatch on a value that can never exist");
                try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal } } });
            },
        }
    }

    pub const ErasedBody = union(enum) {
        call: struct { target: WorkerId, inputs: []const Word },
        structural: lower.StructuralMethod,
        structural_map: lower.StructuralMap,
        /// A call of the function value of a computed callable binding.
        callable_eval: lower.CallableEvalBinding,
        /// A call of the method inspection uses, with that use's evidence.
        inspect_use: lower.InspectUse,
    };

    /// The erased entry of a method bound to a computed callable: it
    /// restores the binding's function value and calls it with its
    /// arguments (`WorkerKey.callable_eval_entry`). It captures its type
    /// table, whose inputs are the binding's entry wrapper's.
    pub fn lowerCallableEvalEntry(self: *Builder, binding: lower.CallableEvalBinding) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const has_table = self.program.inputCount(self.worker_id) != 0;
        var start = try self.beginErasedWorker(if (has_table) &.{.opaque_ptr} else &.{}, .none);
        defer self.allocator.free(start.captures);
        if (has_table) try self.beginTable(start.captures[0]);
        try self.runErasedBody(&start, worker.params, worker.ret, .{ .callable_eval = binding });
    }

    /// The erased entry of inspection's use of a `to_inspect` method that
    /// takes evidence (`WorkerKey.inspect_use`). It captures its type table,
    /// whose inputs are the descriptors of the owner's type variables and the
    /// literals they leave open.
    pub fn lowerInspectUse(self: *Builder, use: lower.InspectUse) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const has_table = self.program.inputCount(self.worker_id) != 0;
        var start = try self.beginErasedWorker(if (has_table) &.{.opaque_ptr} else &.{}, .none);
        defer self.allocator.free(start.captures);
        if (has_table) try self.beginTable(start.captures[0]);
        try self.runErasedBody(&start, worker.params, worker.ret, .{ .inspect_use = use });
    }

    pub fn runErasedBody(self: *Builder, start: *ErasedStart, params: []const TypeId, ret: TypeId, body: ErasedBody) Allocator.Error!void {
        var args: std.ArrayList(LocalId) = .empty;
        defer args.deinit(self.allocator);
        var record: ?LocalId = null;
        if (params.len != 0) {
            record = try self.erasedParamLocal(params);
            try args.append(self.allocator, record.?);
        }
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(ret)) {
            ret_layout = try self.program.layouts.layoutOf(ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(ret, .result);
        }
        const body_start = try self.newHole();
        self.hole = body_start;
        const values = try self.allocator.alloc(LocalId, params.len);
        defer self.allocator.free(values);
        for (values, 0..) |*value, index| value.* = try self.erasedParamValue(record.?, params, @intCast(index));
        const result: ?LocalId = switch (body) {
            .call => |call| blk: {
                const all = try self.callArgs(values, call.target, call.inputs);
                defer self.allocator.free(all);
                const target = try self.localOf(ret, .frame);
                try self.emitWorkerCall(target, call.target, 0, params, all);
                break :blk target;
            },
            .structural => |method| blk: {
                const target = try self.localOf(ret, .frame);
                switch (method) {
                    .is_eq => try self.emitDyn(target, .{ .eq = .{ .lhs = values[0], .rhs = values[1], .desc = try self.opVarDesc(0, .eq) } }),
                    .to_hash => try self.emitDyn(target, .{ .hash = .{ .hasher = values[1], .value = values[0], .desc = try self.opVarDesc(0, .hash) } }),
                    .to_inspect => try self.emitDyn(target, .{ .inspect = .{ .value = values[0], .desc = try self.opVarDesc(0, .inspect), .names = try self.namesIn(try self.inputWord(0)) } }),
                }
                break :blk target;
            },
            .callable_eval => |binding| blk: {
                const fn_ty = try self.program.store.intern(.{ .function = .{ .args = params, .ret = ret, .effectful = false } });
                const value = try self.callableEvalValueAt(binding, fn_ty, .entry);
                break :blk try self.emitErasedCall(value, fn_ty, values, ret);
            },
            .inspect_use => |use| blk: {
                const fn_ty = try self.program.store.intern(.{ .function = .{ .args = params, .ret = ret, .effectful = false } });
                const evidence = lower.Program.inspectOverrideOf(self.view.view, use).evidence;
                const node = self.view.view.static_dispatch_plans.evidenceNode(evidence);
                const method = try self.dictionaryOfAt(.{
                    .dispatcher_ty = node.dispatcher_ty.get() orelse invariant("inspection's use of a method names no owner"),
                    .resolution = .{ .direct = evidence },
                }, fn_ty);
                break :blk try self.emitErasedCall(try self.materialize(method), fn_ty, values, ret);
            },
            .structural_map => |map| blk: {
                try self.structuralMapBranches(map, values[0], values[1], params[0], ret);
                break :blk null;
            },
        };
        if (result) |value| {
            try self.pushValue(value);
            try self.step(.ret);
        }
        try self.finishErasedProc(start.entry, body_start, args.items, ret_layout, start.capture_ptr);
    }

    /// The closed layout of an erased worker's capture record: the captured
    /// values, then `word_count` pointer-sized words (its type table), in
    /// that order of checked field indices.
    pub fn captureLayout(self: *Builder, capture_types: []const TypeId, word_count: usize) Allocator.Error!layout.Idx {
        const fields = try self.allocator.alloc(layout.StructField, capture_types.len + word_count);
        defer self.allocator.free(fields);
        for (fields, 0..) |*field, index| {
            field.* = .{
                .index = @intCast(index),
                .layout = if (index < capture_types.len) try self.program.layouts.layoutOf(capture_types[index]) else .opaque_ptr,
            };
        }
        return try self.program.result.layouts.putStructFields(fields);
    }

    /// An erased entry owns one complete argument block. A sole argument
    /// is already that block: use its own descriptor and ownership unit.
    pub fn erasedParamLocal(self: *Builder, params: []const TypeId) Allocator.Error!LocalId {
        std.debug.assert(params.len != 0);
        if (params.len == 1) return self.localOf(params[0], .param);
        return self.argsRecordLocal(params, .param);
    }

    /// Bind the source parameter directly when it is the entire block.
    pub fn erasedParamValue(self: *Builder, block: LocalId, params: []const TypeId, index: u32) Allocator.Error!LocalId {
        std.debug.assert(index < params.len);
        if (params.len == 1) return block;
        return self.argsRecordField(block, index, params[index]);
    }

    /// The packed erased-call argument record of `params`: a declared-order
    /// struct when every parameter type is closed, a dynamic record read
    /// through its argument record descriptor (`argsDesc`) otherwise.
    pub fn argsRecordLocal(self: *Builder, params: []const TypeId, storage: LIR.DynStorage) Allocator.Error!LocalId {
        if (try self.allClosed(params)) return self.closedLocal(try self.argsRecordLayout(params));
        const desc = try self.argsRecordDesc(params);
        const product = try self.productShapeFields(0, params, &.{}, &.{});
        return self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = desc, .storage = storage }, .product = product });
    }

    pub fn allClosed(self: *Builder, tys: []const TypeId) Allocator.Error!bool {
        for (tys) |ty| {
            if (!try self.closed(ty)) return false;
        }
        return true;
    }

    pub fn argsRecordLayout(self: *Builder, params: []const TypeId) Allocator.Error!layout.Idx {
        const fields = try self.allocator.alloc(layout.StructField, params.len);
        defer self.allocator.free(fields);
        for (fields, params, 0..) |*field, param, index| field.* = .{ .index = @intCast(index), .layout = try self.program.layouts.layoutOf(param) };
        return try self.program.result.layouts.putNominalStructFields(fields);
    }

    pub fn argsRecordDesc(self: *Builder, params: []const TypeId) Allocator.Error!LocalId {
        return try self.argsDesc(0, try self.descWords(params));
    }

    /// The local holding the descriptor of an erased call's packed argument
    /// record: `leading` pointer-sized words, then values of the types
    /// whose descriptors `elems` are (`Tables.Recipe.args_desc`).
    fn argsDesc(self: *Builder, leading: u32, elems: []const Word) Allocator.Error!LocalId {
        return try self.materialize(.{ .recipe = try self.recipes.intern(.{ .args_desc = .{ .leading = leading, .elems = elems } }) });
    }

    /// Copy argument `index` into independent storage. The ABI transfers the
    /// contents, not ownership of the caller's argument buffer. ARC decides
    /// whether this complete field moves, is retained, or remains borrowed.
    pub fn argsRecordField(self: *Builder, record: LocalId, index: u32, param_ty: TypeId) Allocator.Error!LocalId {
        if (self.store.localDyn(record) != null and self.store.getLocal(record).product == .none)
            invariant("a complete dynamic argument record omitted its product ownership shape");
        const local = try self.localOf(param_ty, .frame);
        if (self.store.getLocal(record).layout_idx == .zst) {
            // A record of zero-sized arguments has no storage to read.
            try self.emitLinear(.{ .assign_struct = .{ .target = local, .fields = LIR.LocalSpan.empty(), .next = undefined } });
            return local;
        }
        try self.emitLinear(.{ .assign_ref = .{ .target = local, .op = LIR.RefOp.field(record, index), .next = undefined } });
        return local;
    }

    pub fn run(self: *Builder) Allocator.Error!void {
        while (self.tasks.pop()) |task| try self.step(task);
        if (self.values.items.len != 0) invariant("body lowering left values on its value stack");
        if (self.static_parts.items.len != 0) invariant("body lowering left static data slots on its parts stack");
    }

    pub fn push(self: *Builder, task: Task) Allocator.Error!void {
        try self.tasks.append(self.allocator, task);
    }

    pub fn popValue(self: *Builder) LocalId {
        return self.values.pop() orelse invariant("body lowering popped an empty value stack");
    }

    pub fn pushValue(self: *Builder, local: LocalId) Allocator.Error!void {
        try self.values.append(self.allocator, local);
    }

    pub fn step(self: *Builder, task: Task) Allocator.Error!void {
        switch (task) {
            // Code after a terminal is unreachable: nothing of it is
            // lowered, and an expression there stands for a value no
            // execution produces.
            .expr => |expr| if (self.hole == null) {
                const checked_ty = self.bodies().valueType(expr);
                try self.pushValue(if (try self.program.hasError(self.module, checked_ty)) try self.closedLocal(.zst) else try self.localOf(try self.valueType(expr), .frame));
            } else try self.stepExpr(expr),
            .own_expr => |expr| if (self.hole == null) {
                const checked_ty = self.bodies().exprType(expr);
                try self.pushValue(if (try self.program.hasError(self.module, checked_ty)) try self.closedLocal(.zst) else try self.localOf(try self.exprType(expr), .frame));
            } else try self.stepOwnExpr(expr),
            .root_body => |root| try self.lowerRootBody(root),
            .root_pattern_match => |root| try self.rootPatternMatch(root),
            .literal_pattern_guard => |pattern| if (self.hole == null) {
                const checked_ty = self.bodies().literalPatternGuard(pattern).?.equality_ty;
                try self.pushValue(if (try self.program.hasError(self.module, checked_ty)) try self.closedLocal(.zst) else try self.localOf(try self.convert(checked_ty), .frame));
            } else {
                try self.push(.{ .restore_region = self.region });
                try self.lowerLiteralPatternGuard(pattern);
            },
            .literal_pattern_value => |pattern| if (self.hole == null) {
                try self.pushValue(try self.literalPatternDeadValue(pattern));
            } else {
                try self.pushValue(self.binders.get(pattern) orelse invariant("a custom literal pattern's guard read a value the pattern never bound"));
            },
            .literal_pattern_conversion => |pattern| if (self.hole == null) {
                try self.pushValue(try self.literalPatternDeadValue(pattern));
            } else {
                try self.push(.{ .restore_region = self.region });
                self.region = self.nodeRegion(@backingInt(pattern));
                const conversion = self.bodies().literalConversion(@backingInt(pattern));
                switch (conversion.literal) {
                    .numeral => |literal| try self.lowerNumeral(.{ .pattern = pattern }, literal, conversion.plan, conversion.conversion_root),
                    .quote => |text| try self.lowerQuote(.{ .pattern = pattern }, text, conversion.plan, conversion.conversion_root),
                }
            },
            .stmt => |stmt| if (self.hole != null) try self.stepStmt(stmt),
            .bind => |bind| {
                const value = self.popValue();
                // A destructure that can miss has the checked site of the
                // pending diagnostic checking left it.
                const failure = if (self.view.view.exhaustiveness_sites.lookupByDestructurePattern(bind.pattern)) |site| try self.comptimeFailure(site) else null;
                const miss = try self.store.addCFStmt(try Match.ComptimeFailure.terminal(failure, self.store), self.origin(.lowering_glue));
                try self.testPattern(bind.pattern, value, bind.ty, miss);
            },
            .discard => _ = self.popValue(),
            .runtime_error => |ty| try self.runtimeErrorValue(ty),
            .retag => |retag| {
                const value = self.popValue();
                try self.pushValue(try self.retagValue(value, retag.from, retag.to));
            },
            .diverged => |ty| {
                if (self.hole != null) try self.emitTerminal(.runtime_error);
                try self.pushValue(if (ty) |value_ty| try self.localOf(value_ty, .frame) else try self.closedLocal(.zst));
            },
            .dispatch_crash => |crash| {
                try self.emitDispatchCrash(crash.kind);
                try self.pushValue(if (crash.result) |result_ty| try self.localOf(result_ty, .frame) else try self.closedLocal(.zst));
            },
            .push_value => |local| try self.pushValue(local),
            .unreachable_value => |ty| try self.pushValue(try self.localOf(ty, .frame)),
            .unreachable_or_unit => try self.pushValue(try self.unitValue()),
            .segments_arg => |arg| {
                const interpolation = self.bodies().exprDataOf(arg.expr, .interpolation);
                const elems = try self.allocator.alloc(LocalId, interpolation.segmentCount());
                defer self.allocator.free(elems);
                for (elems, 0..) |*elem, index| {
                    elem.* = switch (self.bodies().exprData(interpolation.segment(index))) {
                        .str_segment => |literal| try self.strLiteral(self.bodies().text(literal)),
                        .numeral, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("an interpolation segment is not a string segment"),
                    };
                }
                const list = try self.localOf(arg.ty, .frame);
                try self.emitLinear(.{ .assign_list = .{ .target = list, .elems = try self.store.addLocalSpan(elems), .next = undefined } });
                try self.pushValue(list);
            },
            .finish_interpolation => |expr| try self.finishInterpolation(expr),
            .finish_literal_conversion => |conversion| try self.finishLiteralConversion(conversion),
            .finish_interpolation_call => |call| {
                const values = try self.popValues(call.count);
                defer self.allocator.free(values);
                // The iterator the assembler receives: `iter` on the list of
                // the values. Every closure Boxy builds is boxed, so an
                // iterator over one list costs one allocation and a box per
                // step, where appending each value onto an empty list's
                // iterator would nest a boxed closure per value per step.
                const plan = self.view.view.static_dispatch_plans.iterator_for_plans.items()[@backingInt(call.plan)];
                const iterator_ty = try self.convert(plan.iterator_ty);
                const list = try self.buildList(try self.convert(plan.interpolationSite().seed_list_ty), values);
                const iterator = try self.emitDispatch(plan.iter.resolution, plan.iter.callable_ty, &.{list}, iterator_ty, false);
                try self.pushValue(try self.emitErasedCall(call.assembler, call.assembler_ty, &.{iterator}, call.result));
            },
            .finish_str_from_parts => |call| {
                const values = try self.popValues(call.count);
                defer self.allocator.free(values);
                const interpolation = self.bodies().exprDataOf(call.expr, .interpolation);
                var parts: std.ArrayList(LocalId) = .empty;
                defer parts.deinit(self.allocator);
                for (0..interpolation.segmentCount()) |i| {
                    const segment = interpolation.segment(i);
                    if (!self.bodies().isEmptyStrSegment(segment)) {
                        const text = switch (self.bodies().exprDataKind(segment)) {
                            .str_segment => self.bodies().text(self.bodies().exprDataOf(segment, .str_segment)),
                            .numeral, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("an interpolation segment is not a string segment"),
                        };
                        try parts.append(self.allocator, try self.strLiteral(text));
                    }
                    if (i < values.len) try parts.append(self.allocator, values[i]);
                }
                switch (parts.items.len) {
                    0 => try self.pushValue(try self.strLiteral("")),
                    1 => try self.pushValue(parts.items[0]),
                    else => {
                        const target = try self.localOf(call.result, .frame);
                        try self.emitLowLevel(target, .str_from_parts, parts.items);
                        try self.pushValue(target);
                    },
                }
            },
            .finish_local_call => |call| try self.finishLocalCall(call.closure, call.words, call.params, call.ret, call.arg_types, call.result),
            .finish_direct_local_call => |call| {
                self.hand_on_armed = call.hand_on;
                self.step_slot_armed = call.step_slot;
                try self.finishDirectLocalCall(call.callee, call.captures, call.inputs, call.params, call.arg_types, call.ret, call.result);
            },
            .finish_hash => |hash| {
                const hasher = self.popValue();
                const value = self.popValue();
                const target = try self.localOf(hash.result, .frame);
                try self.emitDyn(target, .{ .hash = .{ .hasher = hasher, .value = value, .desc = try self.comparedDescOf(hash.value, .hash, hash.derivation) } });
                try self.pushValue(target);
            },
            .push_value_quote => |node| try self.pushValue(try self.textLiteral(self.bodies().quoteText(node))),

            .resume_at => |hole| self.hole = hole,
            .ret => {
                const value = self.popValue();
                // Every branch of a construct in tail position returned.
                if (self.hole == null) return;
                if (self.result_local) |result| {
                    // An immediately returned call or constructor writes
                    // straight into the caller's result storage.
                    if (!try self.retargetLastProducer(value, result)) {
                        try self.emitDyn(result, .{ .copy = .{ .src = value, .desc = self.store.localDyn(result).?.desc } });
                    }
                    try self.emitTerminal(.{ .ret = .{ .value = result } });
                } else {
                    try self.emitTerminal(.{ .ret = .{ .value = value } });
                }
            },
            .jump => |join| {
                // A branch with no open hole has ended (a crash, return or
                // break) and never reaches the join.
                if (self.hole != null) if (self.reuse_at_joins.getPtr(join)) |left| {
                    left.* = left.* and self.reuse_available;
                };
                try self.emitJump(join, self.popValue());
            },
            .jump_without_value => |join| try self.emitJump(join, null),
            .restore_merge => |merge| try self.restoreMerge(merge),
            .bind_guard_versions => |versions| for (versions) |version| try self.binders.put(self.allocator, version.binder, version.local),
            .enter_merge => |merge| try self.enterMerge(merge),
            .set_reuse_available => |available| self.reuse_available = available,
            .reuse_after_join => |join| self.reuse_available = self.reuse_at_joins.get(join) orelse invariant("an if or match join has no recorded reuse availability"),
            .loop_test => |loop| try self.loopTest(loop.body, loop.head, loop.exit),
            .rejected_for => |plan_id| {
                _ = self.popValue();
                const plan = self.view.view.static_dispatch_plans.iterator_for_plans.items()[@backingInt(plan_id)];
                switch (plan.iter.resolution) {
                    .checked_error => try self.emitDispatchCrash(.checked_error),
                    .@"unreachable" => try self.emitDispatchCrash(.unreachable_value),
                    .direct_pending, .direct_closed, .direct_parametric, .evidence_dependent, .structural => {
                        const literal = try self.store.insertString("runtime error");
                        try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal }, .checked_error = true } });
                    },
                }
                try self.pushValue(try self.closedLocal(.zst));
            },
            .leave_alias_scope => {
                const scope = self.alias_scopes.leave();
                self.env = scope.saved_env;
            },
            .read_binder => |binder| try self.pushValue(self.binders.get(binder) orelse invariant("a destructured alias's declaration did not bind the binder its use reads")),
            .restore_env => |saved| self.env = saved,
            .restore_destructured_use => |saved| self.destructured_use = saved,
            .restore_pattern_base => |saved| self.pattern_base = saved,
            .forwarded_lookup => |lookup| if (self.hole == null) {
                try self.pushValue(try self.localOf(lookup.ty, .frame));
            } else {
                try self.push(.{ .restore_region = self.region });
                self.region = self.bodies().exprRegion(lookup.expr);
                if (self.bodies().resolvedRef(lookup.expr)) |id| {
                    try self.lowerResolvedValueAt(lookup.expr, self.resolvedRef(id).ref, lookup.ty);
                } else {
                    try self.lowerOwnExpr(lookup.expr);
                }
            },
            .restore_scope => |saved| {
                self.module = saved.module;
                self.view = saved.view;
                self.env = saved.env;
                self.foreign_scopes = saved.foreign_scopes;
                self.thunk_frames = saved.thunk_frames;
                self.alias_scopes.leaveTo(saved.alias_scopes);
            },
            .end_loop => {
                // A loop nothing leaves never reaches what follows it.
                const loop = self.loops.pop().?;
                if (!loop.reached) try self.emitTerminal(.runtime_error);
                // What follows is reached from the loop's head, whose
                // availability the body's end bounds, and from its breaks.
                self.reuse_available = self.reuse_available and loop.breaks_leave_reuse;
            },
            .for_start => |for_| try self.forStart(for_.loop, for_.pattern, for_.body, for_.plan, for_.iterable_is_iterator),
            .for_chain_start => |for_| try self.forChainStart(for_.loop, for_.pattern, for_.body, for_.chain),
            .numeral_arg => |arg| try self.pushValue(try self.numeralArgument(arg.literal, arg.ty)),
            .finish_call => |call| {
                defer self.allocator.free(call.hidden);
                self.hand_on_armed = call.hand_on;
                self.step_slot_armed = call.step_slot;
                try self.finishCall(call.callee, call.hidden, call.bound, call.arg_types, call.ret, call.result);
            },
            .finish_low_level => |ll| try self.finishLowLevel(ll.op, ll.arg_count, ll.result, ll.arg_types, ll.type_only_types),
            .restore_region => |region| self.region = region,
            .finish_record => |expr| try self.finishRecord(expr),
            .restore => |restore| try self.restoreStep(restore.source, restore.node, restore.ty, restore.root),
            .restore_callable_eval => |eval| {
                const owner = self.program.module(eval.module);
                const template = owner.view.callable_eval_templates.templates[@backingInt(eval.template)];
                const root = owner.view.compile_time_roots.root(template.root);
                if (root.boxy_value) |stored| return try self.push(.{ .restore = .{ .source = .{ .module = eval.module }, .node = stored.node, .ty = eval.ty } });
                const payload = root.payloadFor(.boxy);
                switch (payload) {
                    .fn_value => invariant("a Boxy callable root view exposed an LSS function"),
                    // Evaluation stored a value that is not a function: the
                    // crash a rejected binding is.
                    .const_node => |node| try self.push(.{ .restore = .{ .source = .{ .module = eval.module }, .node = node, .ty = eval.ty } }),
                    .pending, .unevaluated, .runtime => {
                        // An ineligible root is a checked instantiation
                        // template, not a value waiting for an evaluator.
                        // Its wrapper receives this use's type arguments.
                        // Eligible pending roots still require their producer.
                        if (payload == .pending and root.request_eligibility != .ineligible) {
                            return try self.pendingValueRead(eval.module, template.root, eval.ty);
                        }
                        const callee = try self.callableEvalWrapper(eval.module, eval.template);
                        // A polymorphic binding is the instance its use's
                        // edge names, or, read with no edge (a dictionary
                        // entry), the root of its instance at the read's
                        // closed type (design.md "Polymorphic Constants").
                        if (self.constantInstanceRequirement(callee)) |own| {
                            switch (eval.read) {
                                .use => |use| return try self.readConstantInstance(callee, self.useEdge(use), eval.ty),
                                .dispatch => |node| return try self.readConstantInstance(callee, .{ .node = node }, eval.ty),
                                // The instance is the wrapper's own literal
                                // argument, which this entry's table holds.
                                .entry => return try self.callInstanceThunk(try self.literalInputWord(own), eval.ty),
                                .types => {},
                            }
                            const site = self.program.worker(callee).literal_scopes[0][own].site;
                            const instance = try self.program.constantInstance(site, eval.ty) orelse
                                invariant("a polymorphic callable binding is read at a closed instance no compile-time root evaluates");
                            return try self.callInstanceThunk(try self.composeDictionary(try self.program.rootThunkEntry(instance.module, instance.root, eval.ty), &.{}), eval.ty);
                        }
                        const callee_worker = self.program.worker(callee).*;
                        if (callee_worker.params.len != 0) invariant("a callable-eval entry wrapper takes arguments");
                        const bound = try self.relateWorkerVariables(callee, callee_worker.ret, eval.ty);
                        defer self.allocator.free(bound);
                        if (eval.read == .entry) {
                            // The wrapper computes the value at the
                            // instance this entry's table holds.
                            const arena_bound = try self.program.arena.allocator().dupe(TypeId, bound);
                            try self.finishCall(callee, try self.allInputWords(), arena_bound, &.{}, try self.program.signatureAt(callee, callee_worker.ret, arena_bound), eval.ty);
                            return;
                        }
                        if (callee_worker.dictionary_params.len != 0) {
                            // The binding's type keeps a variable a
                            // requirement is on: the read supplies it, as it
                            // does a polymorphic constant's.
                            const table = self.view.view.static_dispatch_plans;
                            const arena_bound = try self.program.arena.allocator().dupe(TypeId, bound);
                            const instance = switch (eval.read) {
                                .use => |use| try self.callInstanceBound(callee, arena_bound, table.siteEvidence(use) orelse
                                    invariant("a read of a callable-eval binding whose entry wrapper takes requirements has no evidence"), .literal),
                                .dispatch => |node_id| blk: {
                                    const node = table.evidenceNode(node_id);
                                    break :blk switch (node.nested) {
                                        .resolved => try self.callInstanceBound(callee, arena_bound, table.nestedEvidence(node), .{ .node = node_id }),
                                        .from_callable => try self.typesDerivedInstance(callee, arena_bound),
                                        .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                                        .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
                                    };
                                },
                                .types => try self.typesDerivedInstance(callee, arena_bound),
                                .entry => invariant("an entry's read of its binding returned before its requirements are derived"),
                            };
                            defer self.allocator.free(instance.hidden);
                            try self.finishCall(callee, instance.hidden, instance.bound, &.{}, instance.ret, eval.ty);
                            return;
                        }
                        const hidden = try self.allocator.alloc(Word, bound.len + callee_worker.literal_params);
                        defer self.allocator.free(hidden);
                        for (bound, hidden[0..bound.len]) |ty, *desc| desc.* = try self.descWord(ty);
                        // A read of the binding's value has no edge of its
                        // own, so the wrapper's literal arguments derive
                        // from this use's types.
                        try self.derivedLiteralArgs(callee, bound, hidden[bound.len..]);
                        try self.finishCall(callee, hidden, bound, &.{}, try self.program.signatureAt(callee, callee_worker.ret, bound), eval.ty);
                    },
                    .discarded, .expect => invariant("a callable-eval binding's root holds a value, which no expect or discarded root does"),
                }
            },
            .finish_stored_fn => |stored| {
                const values = try self.popValues(@intCast(stored.shape.values.len));
                defer self.allocator.free(values);
                if (stored.shape.composed) {
                    if (values.len != 0) invariant("a stored dictionary captures values");
                    try self.pushValue(try self.materialize(try self.composeDictionary(stored.worker, stored.inputs)));
                } else {
                    try self.pushValue(try self.staticClosure(stored.worker, values, stored.capture_types, stored.inputs, !try self.allClosed(stored.shape.values), stored.capture_descs));
                }
            },
            .restore_part => |restore| try self.restorePartStep(restore.source, restore.node, restore.ty),
            .value_part => try self.static_parts.append(self.allocator, try self.constantSlot(self.popValue())),
            .read_static_part => try self.pushValue(try self.staticRead(self.popStaticPart())),
            .read_static_enum => |read| try self.pushValue(try self.enumConstant(read.ty, read.name, self.popStaticPart())),
            .finish_restore_struct => |restore| try self.finishStaticParts(restore.ty, restore.count, .product),
            .finish_restore_tag => |restore| {
                const structural = try self.structuralType(restore.ty);
                const tags = self.program.store.tagSpan(self.program.store.get(structural).tag_union.tags);
                const variant = for (tags, 0..) |tag, index| {
                    if (tag.name == restore.name) break index;
                } else invariant("a stored tag has no declared variant");
                try self.finishStaticParts(restore.ty, restore.count, .{ .tag = @intCast(variant) });
            },
            .finish_static_list => |value| try self.finishStaticParts(value.ty, value.count, .{ .list = value.capacity }),
            .finish_static_box => |value| try self.finishStaticParts(value.ty, 1, .box),
            .remember_static_value => |key| {
                const value = self.popValue();
                try self.program.stored_value_slots.put(self.allocator, key, try self.constantSlot(value));
                try self.pushValue(value);
            },
            .remember_static_part => |key| {
                const parts = self.static_parts.items;
                if (parts.len == 0) invariant("a stored value's restore left no static data slot to remember");
                try self.program.stored_value_slots.put(self.allocator, key, parts[parts.len - 1]);
            },
            .finish_field_access => |expr| try self.finishFieldAccess(expr),
            .finish_discriminant_eq => |eq| try self.finishDiscriminantEq(eq.value_ty, eq.tag, eq.negated),
            .finish_tuple_access => |expr| {
                const access = self.bodies().exprDataOf(expr, .tuple_access);
                const tuple = self.popValue();
                const tuple_ty = try self.structuralType(try self.valueType(access.tuple));
                const elems = switch (self.program.store.get(tuple_ty)) {
                    .tuple => |span| self.program.store.span(span),
                    .primitive, .empty_record, .record, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a tuple access's receiver is not a tuple"),
                };
                try self.pushValue(try self.readField(tuple_ty, tuple, access.elem_index, elems[access.elem_index]));
            },
            .finish_expect_err => |fail| {
                // A `?` inside an `expect` that evaluated an `Err`: the
                // expect fails with the rendered value.
                const value = self.popValue();
                const expr = self.bodies().expr(fail.expr);
                const rendered = try self.closedLocal(.str);
                try self.emitDyn(rendered, .{ .inspect = .{ .value = value, .desc = try self.opDescOf(fail.value, .inspect), .names = try self.namesOf(fail.value) } });
                const prefix_text = try base.expect_err_message.prefix(self.allocator, self.bodies().text(expr.data.expect_err.snippet));
                defer self.allocator.free(prefix_text);
                const with_value = try self.closedLocal(.str);
                try self.emitLowLevel(with_value, .str_append, &.{ try self.strLiteral(prefix_text), rendered });
                const message = try self.closedLocal(.str);
                try self.emitLowLevel(message, .str_append, &.{ with_value, try self.strLiteral(base.expect_err_message.suffix) });
                try self.emitTerminal(.{ .expect_err = .{ .message = message, .region = expr.source_region } });
                try self.pushValue(try self.localOf(try self.exprType(fail.expr), .frame));
            },
            .finish_dbg => |ty| {
                const value = self.popValue();
                const message = try self.closedLocal(.str);
                try self.emitDyn(message, .{ .inspect = .{ .value = value, .desc = try self.opDescOf(ty, .inspect), .names = try self.namesOf(ty) } });
                try self.emitLinear(.{ .debug = .{ .message = message, .next = undefined } });
                // `dbg` evaluates to `{}`.
                try self.pushValue(try self.unitValue());
            },
            .finish_erased_call => |call| try self.finishErasedCall(call.fn_ty, call.arg_count, call.result),
            .finish_tuple => |expr| try self.finishTuple(expr),
            .finish_tag => |expr| try self.finishTag(expr, null),
            .finish_tag_at => |at| try self.finishTag(at.expr, at.ty),
            .finish_list => |expr| try self.finishList(expr),
            .finish_str => |str| try self.finishStr(str.count),
            .finish_eq => |eq| try self.finishEq(eq.negated, eq.operand, eq.derivation),
            .finish_expect => {
                const cond = self.popValue();
                try self.emitLinear(.{ .expect = .{ .condition = cond, .site = try self.expectSite(), .next = undefined } });
                try self.pushValue(try self.unitValue());
            },
            .if_test => |test_| try self.ifTest(test_.expr, test_.index, test_.join, test_.merge),
            .match_start => |start| try self.matchStart(start.expr, start.binders),
            .short_circuit => |sc| try self.shortCircuit(sc.is_and, sc.rhs, sc.join),
            .match_advance => |advance| try self.matchAdvance(advance.state, advance.input),
            .match_guard_done => |done| {
                const value = self.popValue();
                for (done.versions) |version| {
                    const current = self.binders.get(version.binder) orelse invariant("a binder a match merges went out of scope in a guard");
                    try self.emitLinear(.{ .assign_ref = .{ .target = version.local, .op = LIR.RefOp.local(current), .next = undefined } });
                }
                try self.fill(try self.currentHole(), .{ .assign_ref = .{ .target = done.cond, .op = LIR.RefOp.local(value), .next = done.next } }, .source);
                self.hole = null;
            },
        }
    }

    pub fn popValues(self: *Builder, count: u32) Allocator.Error![]LocalId {
        const result = try self.allocator.alloc(LocalId, count);
        var index = count;
        while (index > 0) {
            index -= 1;
            result[index] = self.popValue();
        }
        return result;
    }

    pub fn expectSite(self: *Builder) Allocator.Error!?LIR.ExpectSiteId {
        if (!self.program.observe_expects) return null;
        return try self.program.result.addExpectSite(self.regionLoc(), self.region);
    }

    /// The `{}` value.
    pub fn unitValue(self: *Builder) Allocator.Error!LocalId {
        const local = try self.closedLocal(.zst);
        try self.emitLinear(.{ .assign_struct = .{ .target = local, .fields = LIR.LocalSpan.empty(), .next = undefined } });
        return local;
    }

    pub fn boolValue(self: *Builder, value: bool) Allocator.Error!LocalId {
        return self.boolValueInto(value, null);
    }

    /// `boolValue` constructed in `into` when given, a `Bool` local this
    /// construction defines.
    fn boolValueInto(self: *Builder, value: bool, into: ?LocalId) Allocator.Error!LocalId {
        const local = into orelse try self.closedLocal(.bool);
        if (self.store.getLocal(local).layout_idx != .bool) invariant("a Bool is constructed in a local of another layout");
        const discriminant = @import("../common.zig").boolDiscriminant(value);
        try self.emitLinear(.{ .assign_tag = .{ .target = local, .variant_index = discriminant, .discriminant = discriminant, .payload = null, .next = undefined } });
        return local;
    }

    pub fn crashValue(self: *Builder, message: []const u8, ty: TypeId) Allocator.Error!void {
        try self.pushValue(try self.crashLocal(message, ty));
    }

    /// Crash with `message`; the returned local of `ty` stands for the value
    /// no execution reaches.
    pub fn crashLocal(self: *Builder, message: []const u8, ty: TypeId) Allocator.Error!LocalId {
        const literal = try self.store.insertString(message);
        try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal } } });
        return try self.localOf(ty, .frame);
    }

    /// Lower `expr` now, at the current statement position, and return its
    /// value: the tasks it pushes run before this returns.
    pub fn lowerNow(self: *Builder, task: Task) Allocator.Error!LocalId {
        const base_tasks = self.tasks.items.len;
        try self.push(task);
        while (self.tasks.items.len > base_tasks) try self.step(self.tasks.pop().?);
        return self.popValue();
    }

    // -- Expressions --

    /// The stored value of the hoisted root `expr_id` is, when this body
    /// reads it instead of computing it: not the root this body computes,
    /// not a root whose evaluation failed (it runs in place), and not a
    /// guarded binding's root, whose declaration keeps its right-hand side.
    fn storedHoisted(self: *Builder, expr_id: ExprId) Allocator.Error!?HoistedRead {
        const entry = self.view.view.hoisted_constants.lookupByExpr(expr_id) orelse return null;
        if (self.own_root) |own| if (own == entry.root) return null;
        const root = self.view.view.compile_time_roots.root(entry.root);
        if (root.boxy_value) |stored| return .{ .stored = stored };
        if (root.payloadFor(.boxy) == .pending and self.view.view.const_templates.get(entry.const_ref).state == .stored_const) return .{ .pending = entry.root };
        if (root.payloadFor(.boxy) == .runtime) return null;
        if (entry.pattern != .none and root.guarded) return null;
        return switch (self.view.view.const_templates.get(entry.const_ref).state) {
            .stored_const => |stored| .{ .stored = stored },
            // A value this compile-time program evaluates is read from its
            // slot; a polymorphic hoisted value computes at its instance, as
            // its entry procedure would.
            .eval_template => if (try self.program.readsRootSlot(self.module, entry.root)) .{ .pending = entry.root } else null,
            // A compile-time evaluator reads a value its own level has not
            // completed only as a member of a group that reads itself.
            .reserved => if (self.program.input.compile_time) .{ .pending = entry.root } else invariant("a hoisted root reached runtime lowering without a stored value or an entry procedure"),
            .unimplemented => invariant("a hoisted root reached runtime lowering without a stored value or an entry procedure"),
        };
    }

    /// The static data slot a value-form expression its body keeps is read
    /// from (design.md "Value-Form Expressions Stay In Their Bodies"), or
    /// null where the expression is built in place: every other expression,
    /// the expression's own initializer, and an expression whose value is an
    /// immediate (a scalar, a discriminant-only tag, or a zero-sized value),
    /// which a construction holds with nothing to allocate.
    fn inlineLiteralRead(self: *Builder, expr_id: ExprId) Allocator.Error!?LIR.StaticDataId {
        if (!self.view.view.compile_time_roots.isInlineLiteral(expr_id)) return null;
        switch (self.currentWorker().key) {
            .inline_literal => |key| if (key.expr == expr_id and key.module == self.module) return null,
            .template, .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => {},
        }
        const ty = try self.exprType(expr_id);
        const layouts = &self.program.result.layouts;
        const value_layout = layouts.getLayout(try self.program.layouts.layoutOf(ty));
        const immediate = switch (value_layout.tag) {
            .scalar, .zst => true,
            .tag_union => layouts.getTagUnionInfo(value_layout).discriminant_offset == 0,
            .box, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .ptr, .hole, .dynamic => false,
        };
        if (immediate) return null;
        const discriminant: collections.OptionalU32 = if (value_layout.tag == .tag_union)
            try self.valueFormDiscriminant(expr_id, ty)
        else
            .none;
        return try self.program.inlineLiteralSlot(self.module, expr_id, ty, discriminant);
    }

    /// The discriminant at `ty` of the tag the value-form expression
    /// `expr_id` constructs, through its nominals and blocks.
    fn valueFormDiscriminant(self: *Builder, expr_id: ExprId, ty: TypeId) Allocator.Error!collections.OptionalU32 {
        var current = expr_id;
        const label = while (true) switch (self.bodies().exprData(current)) {
            .nominal => |nominal| current = nominal.backing_expr,
            .block => |block| current = block.final_expr,
            .tag => |tag| break tag.name,
            .zero_argument_tag => |tag| break tag.name,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return .none,
        };
        const name = try self.program.store.internName(self.view.nameStore().tagLabelText(self.bodies().tagLabel(label)));
        return .some(try self.program.static_descs.variantPosition(ty, name));
    }

    /// The compile-time root of a hoisted constant of this module, or null
    /// for a constant of another module or one no root computes.
    fn hoistedRootOfConstRef(self: *Builder, const_ref: checked.ConstRef) ?checked.ComptimeRootId {
        if (!std.mem.eql(u8, &const_ref.artifact.bytes, &self.view.key.bytes)) return null;
        return switch (const_ref.owner) {
            .hoisted_root => |hoisted| hoisted.root,
            .top_level_binding => |top_level| self.view.view.compile_time_roots.lookupIdByPattern(top_level.pattern),
        };
    }

    /// What a body reads for a hoisted root: its stored value, or, under a
    /// compile-time evaluator, a root the evaluator has not completed.
    const HoistedRead = union(enum) { stored: checked.StoredConstTemplate, pending: checked.ComptimeRootId };

    /// The read of a compile-time value the evaluator has not completed when
    /// the body is lowered: a root of the same compile-time program, read
    /// from its compile-time value slot (`Program.rootValueSlot`). The
    /// evaluator fills the slot when the root completes; until then a read
    /// fails as the recursion that evaluating the value in place would end
    /// in, and the evaluator reruns the reading root once the value
    /// completes (design.md "Compile-Time Evaluation Strategy").
    fn pendingValueRead(self: *Builder, module_index: ModuleIndex, root: checked.ComptimeRootId, ty: TypeId) Allocator.Error!void {
        if (!self.program.input.compile_time) invariant("a runtime body reads a root without its completed Boxy representation");
        if (self.program.evaluatesRoot(module_index, root)) {
            // The slot holds the value at the root's own type. A read in
            // another module is checked at that module's own copy of the
            // type, which can store the value differently (a record row
            // lifted into a padded nominal), so it converts the value as a
            // read of a stored value does (`pushStoredRestore`).
            const own = try self.program.rootValueType(module_index, root);
            if (!try self.closed(own)) invariant("a compile-time root's value has an open type");
            const slot = try self.program.rootValueSlot(module_index, root);
            const local = try self.closedLocal(try self.program.layouts.layoutOf(own));
            try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = .{ .static_data = .{ .id = slot } }, .next = undefined } });
            try self.pushValue(if (own == ty) local else try self.retagValue(local, own, ty));
            return;
        }
        // A value no program evaluates: the read fails as the recursion
        // evaluating it in place would end in.
        const message = try self.store.insertString(base.stack_overflow.program_message);
        try self.emitTerminal(.{ .crash = .{
            .msg = .{ .literal = message },
            .extra = try self.store.addStmtRow(LIR.CrashExtra, .{ .failed_value = .{
                .owner = self.program.lowering_module_ids[@backingInt(module_index)],
                .producer = .{ .checked = root },
            } }),
        } });
        try self.pushValue(try self.localOf(ty, .frame));
    }

    /// Lower an expression. What its enclosing expression emits after it,
    /// such as the call taking it as an argument, belongs to the enclosing
    /// expression's region.
    pub fn stepExpr(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        try self.push(.{ .restore_region = self.region });
        try self.lowerExpr(expr_id);
    }

    /// Lower an expression's own value. What its enclosing expression emits
    /// after it belongs to the enclosing expression's region.
    pub fn stepOwnExpr(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        try self.push(.{ .restore_region = self.region });
        try self.lowerOwnExpr(expr_id);
    }

    /// Lower an expression as its parent reads it.
    fn lowerExpr(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        if (self.bodies().rowCoercion(expr_id)) |wide| return try self.lowerRowCoercion(expr_id, wide);
        try self.lowerOwnExpr(expr_id);
    }

    /// The coercion of a row-coerced result into the widened type its
    /// parent reads it at: the value is built straight at the coercion's
    /// row (design.md "Row Coercion Primitive").
    fn lowerRowCoercion(self: *Builder, expr_id: ExprId, wide: checked.CheckedTypeId) Allocator.Error!void {
        self.region = self.nodeRegion(@backingInt(expr_id));
        if (self.destination_types.get(expr_id)) |destination| if (!try self.program.hasError(self.module, wide)) {
            const own = try self.convert(wide);
            if (try self.retagInto(own, destination)) |to| {
                _ = self.value_destinations.remove(expr_id);
                _ = self.tail_exprs.remove(expr_id);
                try self.push(.{ .retag = .{ .from = own, .to = to } });
            }
        };
        try self.coerced_destinations.put(self.allocator, expr_id, try self.valueType(expr_id));
        try self.push(.{ .own_expr = expr_id });
    }

    /// A strict expression that checking marked divergent is lowered as its
    /// divergent operand sequence (design.md "Divergent expressions evaluate
    /// their earlier operands"). Its operands evaluate in source order, each
    /// for its effect, up to and including the first divergent one, and an
    /// operand whose evaluation has no effect (`exprEvaluationHasNoEffect`)
    /// is skipped. A dispatch that cannot run and none of whose operands
    /// diverges crashes once they have evaluated. The call, comparison, or
    /// dispatch itself is never built: no callee, callable type, dispatch
    /// target, or operand representation is requested.
    fn lowerDivergentOperands(self: *Builder, expr_id: ExprId, expr: bodies_mod.Expr) Allocator.Error!bool {
        switch (expr.data) {
            .call, .structural_eq, .structural_hash, .run_low_level, .dispatch_call, .method_eq, .type_dispatch_call, .list, .tuple, .tag, .record => {},
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .empty_list, .match_, .if_, .empty_record, .block, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .interpolation, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda => return false,
        }
        const mode = self.inlineExpectMode();
        if (!try self.bodies().exprDiverges(expr_id, mode)) return false;

        var crash: ?lower.CrashDictionary = null;
        var operands: std.ArrayList(ExprId) = .empty;
        defer operands.deinit(self.allocator);
        switch (expr.data) {
            .call => |call| {
                try operands.append(self.allocator, call.func);
                try operands.appendSlice(self.allocator, call.args);
            },
            .structural_eq => |eq| try operands.appendSlice(self.allocator, &.{ eq.lhs, eq.rhs }),
            .structural_hash => |hash| try operands.appendSlice(self.allocator, &.{ hash.value, hash.hasher }),
            .list, .tuple => |items| try operands.appendSlice(self.allocator, items),
            .tag => |tag| try operands.appendSlice(self.allocator, tag.args),
            .record => |record| {
                if (record.ext) |base_expr| try operands.append(self.allocator, base_expr);
                for (record.fields) |field| try operands.append(self.allocator, self.bodies().recordFieldValue(field));
            },
            .run_low_level => |run_ll| try operands.appendSlice(self.allocator, run_ll.args[0 .. run_ll.args.len - run_ll.op.typeOnlyOperands()]),
            .dispatch_call, .method_eq, .type_dispatch_call => {
                const plan = self.dispatchPlan(self.bodies().dispatchPlan(@backingInt(expr_id)) orelse invariant("a dispatch had no checked plan"));
                crash = switch (plan.resolution) {
                    .checked_error => .checked_error,
                    .@"unreachable" => .unreachable_value,
                    .direct_closed, .direct_parametric, .evidence_dependent, .structural, .direct_pending => null,
                };
                for (plan.argsSlice(self.view.view.static_dispatch_plans)) |operand| switch (operand) {
                    .checked_expr => |operand_expr| try operands.append(self.allocator, operand_expr),
                    .generated_interpolation_segments => |interpolation_expr| {
                        const interpolation = self.bodies().exprDataOf(interpolation_expr, .interpolation);
                        try operands.append(self.allocator, interpolation.first);
                        try operands.appendSlice(self.allocator, interpolation.parts);
                    },
                    .generated_numeral, .generated_quote => {},
                    .literal_pattern_value, .literal_pattern_conversion => invariant("an expression's dispatch has a custom literal pattern operand"),
                };
            },
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .empty_list, .match_, .if_, .empty_record, .block, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .interpolation, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda => unreachable, // only a strict kind reaches here
        }
        const result: ?TypeId = if (try self.program.hasError(self.module, expr.ty)) null else try self.exprType(expr_id);
        if (for (operands.items, 0..) |operand, index| {
            if (try self.bodies().exprDiverges(operand, mode)) break index + 1;
        } else null) |len| {
            try self.push(.{ .diverged = result });
            try self.pushDiscardedOperands(operands.items[0..len]);
        } else if (crash) |kind| {
            try self.push(.{ .dispatch_crash = .{ .kind = kind, .result = result } });
            try self.pushDiscardedOperands(operands.items);
        } else {
            // The crash operation diverges by running, not through an operand.
            if (expr.data == .run_low_level) return false;
            invariant("checking marked a strict expression divergent with no divergent operand");
        }
        return true;
    }

    /// Push `operands` to evaluate in order, each for its effect, skipping
    /// those whose evaluation has no effect.
    fn pushDiscardedOperands(self: *Builder, operands: []const ExprId) Allocator.Error!void {
        var index = operands.len;
        while (index > 0) {
            index -= 1;
            const operand = operands[index];
            if (checked.exprEvaluationHasNoEffect(self.bodies().exprDataKind(operand))) continue;
            try self.push(.discard);
            try self.push(.{ .expr = operand });
        }
    }

    fn lowerOwnExpr(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const expr = self.bodies().expr(expr_id);
        if (self.ownDestination(expr_id)) |destination| try self.passDestination(expr.data, destination);
        self.region = expr.source_region;
        if (self.ownDestination(expr_id) != null and !try self.program.hasError(self.module, expr.ty)) {
            const own = try self.convert(expr.ty);
            if (try self.retagTarget(expr_id, own)) |destination| {
                _ = self.value_destinations.remove(expr_id);
                try self.push(.{ .retag = .{ .from = own, .to = destination } });
            }
        }
        // An expression compile-time evaluation hoisted and stored is read
        // (design.md "Runtime Programs Read Stored Values").
        if (try self.storedHoisted(expr_id)) |read| switch (read) {
            .stored => |stored| return try self.pushStoredRestore(.{ .module = self.module }, stored, try self.exprType(expr_id), if (self.view.view.hoisted_constants.lookupByExpr(expr_id)) |hoisted| hoisted.root else null),
            .pending => |root| return try self.pendingValueRead(self.module, root, try self.exprType(expr_id)),
        };
        if (try self.inlineLiteralRead(expr_id)) |slot| return try self.pushValue(try self.staticRead(slot));
        if (try self.lowerDivergentOperands(expr_id, expr)) return;
        const raw = @backingInt(expr_id);
        switch (expr.data) {
            .numeral => try self.lowerNumeral(.{ .expr = expr_id }, self.bodies().numeralLiteral(raw), self.bodies().numeralPlan(raw), self.bodies().literalConversionRoot(raw)),
            .str_segment => |literal| try self.pushValue(try self.strLiteral(self.bodies().text(literal))),
            .str => |segments| if (self.bodies().quoteIsCustom(raw))
                try self.lowerQuote(.{ .expr = expr_id }, .{ .quote = segments }, self.bodies().quotePlan(raw), self.bodies().literalConversionRoot(raw))
            else
                try self.lowerStrParts(.{ .rest = segments }),
            .lookup_local => |pattern| try self.lowerLookupLocal(expr_id, pattern, self.bodies().resolvedRef(expr_id)),
            .lookup_external => try self.lowerLookupExternal(expr_id, self.bodies().resolvedRef(expr_id) orelse invariant("an external lookup had no resolved reference")),
            .lookup_required => try self.lowerLookupExternal(expr_id, self.bodies().resolvedRef(expr_id) orelse invariant("a platform requirement lookup had no resolved reference")),
            .block => |block| {
                if (self.isTail(expr_id)) try self.tail_exprs.put(self.allocator, block.final_expr, {});
                if (self.value_destinations.get(expr_id)) |into| try self.value_destinations.put(self.allocator, block.final_expr, into);
                // A divergent statement leaves the rest of the block
                // unreachable: nothing after it is lowered, and the block's
                // value is never produced.
                const mode = self.inlineExpectMode();
                const diverges_at: ?usize = for (block.statements, 0..) |stmt, position| {
                    if (try self.bodies().statementDiverges(stmt, mode)) break position;
                    // A declaration whose value diverges binds nothing, so
                    // nothing after it is reached either.
                    switch (self.bodies().statementData(stmt)) {
                        .decl => |decl| if (try self.bodies().exprDiverges(decl.expr, mode)) break position,
                        .var_ => |var_| if (try self.bodies().exprDiverges(var_.expr, mode)) break position,
                        .promoted_proc, .var_uninitialized, .reassign, .crash, .dbg, .expr, .expect, .for_, .while_, .infinite_loop, .breakable_loop, .break_, .return_, .rejected_method_decl, .import_, .alias_decl, .where_alias_decl, .nominal_decl, .type_anno, .type_var_alias, .runtime_error => {},
                    }
                } else null;
                var index = if (diverges_at) |position| position + 1 else block.statements.len;
                if (diverges_at == null) {
                    try self.push(.{ .expr = block.final_expr });
                } else {
                    const block_ty = self.bodies().exprType(expr_id);
                    try self.push(.{ .diverged = if (try self.program.hasError(self.module, block_ty)) null else try self.exprType(expr_id) });
                }
                while (index > 0) {
                    index -= 1;
                    try self.push(.{ .stmt = block.statements[index] });
                }
            },
            .call => |call| try self.lowerCall(expr_id, call),
            .dispatch_call => try self.lowerDispatch(expr_id, self.bodies().dispatchPlan(raw) orelse invariant("a dispatch call had no checked plan")),
            .method_eq => try self.lowerDispatch(expr_id, self.bodies().dispatchPlan(raw) orelse invariant("a method equality had no checked plan")),
            .type_dispatch_call => try self.lowerDispatch(expr_id, self.bodies().dispatchPlan(raw) orelse invariant("a type dispatch call had no checked plan")),
            .run_low_level => |run_ll| {
                const runtime_count = run_ll.args.len - run_ll.op.typeOnlyOperands();
                const args = run_ll.args[0..runtime_count];
                const operand_types = try self.program.arena.allocator().alloc(TypeId, run_ll.args.len);
                for (run_ll.args, operand_types) |arg, *arg_ty| arg_ty.* = try self.valueType(arg);
                try self.push(.{ .finish_low_level = .{
                    .op = run_ll.op,
                    .arg_count = @intCast(args.len),
                    .result = try self.exprType(expr_id),
                    .arg_types = operand_types[0..runtime_count],
                    .type_only_types = operand_types[runtime_count..],
                } });
                try self.pushExprsReversed(args);
            },
            // An empty literal at a record type of optional fields builds
            // every field's slot as missing.
            .empty_record => try self.push(.{ .finish_record = expr_id }),
            .record => |record| {
                try self.push(.{ .finish_record = expr_id });
                var index = record.fields.len;
                while (index > 0) {
                    index -= 1;
                    try self.push(.{ .expr = self.bodies().recordFieldValue(record.fields[index]) });
                }
                // An update evaluates its base first.
                if (record.ext) |base_expr| try self.push(.{ .expr = base_expr });
            },
            .tuple => |items| {
                try self.push(.{ .finish_tuple = expr_id });
                try self.pushExprsReversed(items);
            },
            .tag => |tag| {
                try self.push(.{ .finish_tag = expr_id });
                try self.pushExprsReversed(tag.args);
            },
            .zero_argument_tag => try self.finishTag(expr_id, null),
            .list => |items| {
                if (try self.packedNumeralList(expr_id, items)) |packed_list| return try self.pushValue(packed_list);
                try self.push(.{ .finish_list = expr_id });
                try self.pushExprsReversed(items);
            },
            .empty_list => try self.finishList(expr_id),
            .nominal => |nominal| {
                // A tag constructing a nominal is built at the nominal's
                // declared backing row (design.md "Nominal Constructor
                // Backing Relation"), not at the tag's own narrower row.
                const backing = self.bodies().exprData(nominal.backing_expr);
                switch (backing) {
                    .tag => |tag| {
                        const nominal_ty = try self.exprType(expr_id);
                        try self.passDestination(backing, nominal_ty);
                        if (self.value_destinations.get(expr_id)) |into| try self.value_destinations.put(self.allocator, nominal.backing_expr, into);
                        try self.push(.{ .finish_tag_at = .{ .expr = nominal.backing_expr, .ty = nominal_ty } });
                        try self.pushExprsReversed(tag.args);
                    },
                    .zero_argument_tag => {
                        if (self.value_destinations.get(expr_id)) |into| try self.value_destinations.put(self.allocator, nominal.backing_expr, into);
                        try self.push(.{ .finish_tag_at = .{ .expr = nominal.backing_expr, .ty = try self.exprType(expr_id) } });
                    },
                    .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .nominal, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {
                        // The operand is the nominal's own backing, which a
                        // padded declaration lays out differently from the
                        // operand's record row.
                        try self.destination_types.put(self.allocator, nominal.backing_expr, try self.structuralType(try self.exprType(expr_id)));
                        try self.push(.{ .expr = nominal.backing_expr });
                    },
                }
            },
            .lambda => try self.lowerClosure(expr_id, expr_id, try self.program.siteCaptures(self.module, expr_id)),
            .closure => |closure| try self.lowerClosure(expr_id, closure.lambda, try self.program.siteCaptures(self.module, expr_id)),
            .structural_eq => |eq| {
                if (self.bodies().tagDiscriminantEquality(eq.lhs, eq.rhs)) |discriminant| {
                    try self.push(.{ .finish_discriminant_eq = .{ .value_ty = try self.valueType(discriminant.value), .tag = discriminant.tag, .negated = eq.negated } });
                    try self.push(.{ .expr = discriminant.value });
                    return;
                }
                try self.push(.{ .finish_eq = .{ .negated = eq.negated, .operand = try self.valueType(eq.lhs) } });
                try self.push(.{ .expr = eq.rhs });
                try self.push(.{ .expr = eq.lhs });
            },
            // An omitted inline expect evaluates nothing: its condition is
            // never lowered, and the expression is `{}`.
            .expect => |cond| switch (self.inlineExpectMode()) {
                .run => {
                    try self.push(.{ .finish_expect = expr_id });
                    try self.push(.{ .expr = cond });
                },
                .omit => try self.pushValue(try self.unitValue()),
            },
            .crash => |literal| try self.crashValue(self.bodies().text(literal), try self.exprType(expr_id)),
            .runtime_error => |runtime_error| {
                // A retired expression evaluates the operands it still
                // evaluates, each for its effects, then crashes.
                const checked_ty = self.bodies().exprType(expr_id);
                try self.push(.{ .runtime_error = if (try self.program.hasError(self.module, checked_ty)) null else try self.exprType(expr_id) });
                var index = runtime_error.evaluated.len;
                while (index > 0) {
                    index -= 1;
                    try self.push(.discard);
                    try self.push(.{ .expr = runtime_error.evaluated[index] });
                }
            },
            .if_ => |if_| {
                const first_cond = self.bodies().ifBranch(if_.branches[0]).cond;
                if (self.isTail(expr_id) and !try self.returnsConstructedTag(expr_id)) {
                    for (if_.branches) |branch| try self.tail_exprs.put(self.allocator, self.bodies().ifBranch(branch).body, {});
                    try self.tail_exprs.put(self.allocator, if_.final_else, {});
                    // Each branch returns; nothing reads the construct's
                    // own value, and each branch starts from the binder
                    // values its condition leaves.
                    const merge = try self.beginMerge(try self.bodies().stateMergeBinders(expr_id), .tail);
                    try self.push(.unreachable_or_unit);
                    try self.push(.{ .if_test = .{ .expr = expr_id, .index = 0, .join = null, .merge = merge } });
                    try self.push(.{ .expr = first_cond });
                    return;
                }
                const result_ty = try self.exprType(expr_id);
                const result = try self.localOf(result_ty, .frame);
                const join = self.freshJoin();
                const merge = try self.beginMerge(try self.bodies().stateMergeBinders(expr_id), .joined);
                const after = try self.declareMergeJoin(join, result, merge);
                for (if_.branches) |branch| try self.value_destinations.put(self.allocator, self.bodies().ifBranch(branch).body, result);
                try self.value_destinations.put(self.allocator, if_.final_else, result);
                try self.reuse_at_joins.put(self.allocator, join, true);
                try self.push(.{ .push_value = result });
                if (merge) |m| try self.push(.{ .enter_merge = m });
                try self.push(.{ .reuse_after_join = join });
                try self.push(.{ .resume_at = after });
                try self.push(.{ .if_test = .{ .expr = expr_id, .index = 0, .join = join, .merge = merge } });
                try self.push(.{ .expr = first_cond });
            },
            .match_ => |match| {
                // A match on a layout-resolved low-level whose answer is
                // known here is the branch that answer selects.
                if (try self.layoutResolvedBranch(match.cond, match.branches)) |value| {
                    try self.destination_types.put(self.allocator, value, try self.exprType(expr_id));
                    return try self.push(.{ .expr = value });
                }
                // A scrutinee that diverges leaves every branch unreachable;
                // checking relates no pattern to it, so it has no decision
                // tree.
                if (try self.bodies().exprDiverges(match.cond, self.inlineExpectMode())) {
                    const match_ty = self.bodies().exprType(expr_id);
                    try self.push(.{ .diverged = if (try self.program.hasError(self.module, match_ty)) null else try self.exprType(expr_id) });
                    try self.push(.discard);
                    return try self.push(.{ .expr = match.cond });
                }
                try self.push(.{ .match_start = .{ .expr = expr_id, .binders = try self.boundBinders(try self.bodies().stateMergeBinders(expr_id)) } });
                try self.push(if (try self.matchCallDirectly(expr_id, match)) .{ .own_expr = match.cond } else .{ .expr = match.cond });
            },
            .binop => |binop| switch (binop.op) {
                .@"and", .@"or" => try self.lowerShortCircuit(binop.op == .@"and", binop.lhs, binop.rhs),
                .add, .sub, .mul, .div, .rem, .lt, .gt, .le, .ge, .eq, .ne, .div_trunc, .range_exclusive, .range_inclusive => invariantFmt("binary operator {s} reached Boxy lowering outside a dispatch", .{@tagName(binop.op)}),
            },
            .for_ => |for_| try self.pushForLoop(raw, for_.pattern, for_.expr, for_.body, self.bodies().iteratorForPlan(raw)),
            .field_access => |access| {
                try self.push(.{ .finish_field_access = expr_id });
                try self.push(.{ .expr = access.receiver });
            },
            .tuple_access => |access| {
                try self.push(.{ .finish_tuple_access = expr_id });
                try self.push(.{ .expr = access.tuple });
            },
            .dbg => |inner| {
                try self.push(.{ .finish_dbg = try self.valueType(inner) });
                try self.push(.{ .expr = inner });
            },
            .interpolation => |interpolation| if (self.bodies().interpolationIsBuiltinStr(expr_id))
                try self.lowerStrParts(interpolation.strParts())
            else
                try self.lowerInterpolation(expr_id),
            .expect_err => |expect_err| {
                try self.push(.{ .finish_expect_err = .{ .expr = expr_id, .value = try self.valueType(expect_err.expr) } });
                try self.push(.{ .expr = expect_err.expr });
            },
            .return_ => |ret| {
                // The expression itself never produces a value; its successor
                // is unreachable.
                try self.push(.{ .unreachable_value = try self.exprType(expr_id) });
                try self.push(.ret);
                try self.destination_types.put(self.allocator, ret.expr, self.currentWorker().ret);
                try self.push(.{ .expr = ret.expr });
            },
            .structural_hash => |hash| {
                try self.push(.{ .finish_hash = .{ .value = try self.valueType(hash.value), .result = try self.exprType(expr_id) } });
                try self.push(.{ .expr = hash.hasher });
                try self.push(.{ .expr = hash.value });
            },
            .bytes_literal => |literal| {
                const bytes = self.bodies().text(literal);
                const local = try self.localOf(try self.exprType(expr_id), .frame);
                const backing = try self.store.insertStringAligned(bytes, 16);
                try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = .{ .bytes_literal = .{
                    .bytes = .{ .backing = backing, .offset = 0, .len = @intCast(bytes.len) },
                    .len = @intCast(bytes.len),
                } }, .next = undefined } });
                try self.pushValue(local);
            },
            .ellipsis => try self.crashValue("not implemented", try self.exprType(expr_id)),
            .break_ => {
                if (self.loops.items.len == 0) invariant("a break outside every loop reached Boxy lowering");
                const loop = &self.loops.items[self.loops.items.len - 1];
                loop.reached = true;
                loop.breaks_leave_reuse = loop.breaks_leave_reuse and self.reuse_available;
                try self.emitJump(loop.join, null);
                try self.push(.{ .unreachable_value = try self.exprType(expr_id) });
            },
            .unary_minus => invariant("a unary minus reached Boxy lowering without its checked dispatch"),
            .anno_only => invariant("an annotation-only declaration is read, which resolves to what it requests instead"),
            .hosted_lambda => invariant("a hosted lambda is a hosted template's body root, never a nested expression"),
        }
    }

    /// Hand an expression's destination type to the subexpressions whose
    /// value is its value.
    pub fn passDestination(self: *Builder, data: bodies_mod.ExprData, destination: TypeId) Allocator.Error!void {
        switch (data) {
            .block => |block| try self.destination_types.put(self.allocator, block.final_expr, destination),
            .if_ => |if_| {
                for (if_.branches) |branch| try self.destination_types.put(self.allocator, self.bodies().ifBranch(branch).body, destination);
                try self.destination_types.put(self.allocator, if_.final_else, destination);
            },
            .match_ => |match| for (match.branches) |branch| try self.destination_types.put(self.allocator, self.bodies().matchBranch(branch).value, destination),
            .nominal => |nominal| try self.destination_types.put(self.allocator, nominal.backing_expr, try self.structuralType(destination)),
            // A tag's payloads are reached positions of its destination's
            // row (design.md "Row Coercion Primitive").
            .tag => |tag| {
                const store = &self.program.store;
                const tag_union = switch (store.get(try self.structuralType(destination))) {
                    .tag_union => |value| value,
                    .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => return,
                };
                const name = try store.internName(self.view.nameStore().tagLabelText(self.bodies().tagLabel(tag.name)));
                for (store.tagSpan(tag_union.tags)) |candidate| {
                    if (candidate.name != name or candidate.payloads.len != tag.args.len) continue;
                    for (tag.args, store.span(candidate.payloads)) |arg, payload_ty| try self.destination_types.put(self.allocator, arg, payload_ty);
                    return;
                }
            },
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .call, .record, .empty_record, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
        }
    }

    /// A string concatenated from its parts in order.
    fn lowerStrParts(self: *Builder, parts: bodies_mod.StrParts) Allocator.Error!void {
        // An empty literal segment writes nothing: it is not a part.
        var count: u32 = 0;
        for (0..parts.len()) |index| count += @intFromBool(!self.bodies().isEmptyStrSegment(parts.at(index)));
        try self.push(.{ .finish_str = .{ .count = count } });
        var index = parts.len();
        while (index > 0) {
            index -= 1;
            if (!self.bodies().isEmptyStrSegment(parts.at(index))) try self.push(.{ .expr = parts.at(index) });
        }
    }

    pub fn pushExprsReversed(self: *Builder, exprs: []const ExprId) Allocator.Error!void {
        var index = exprs.len;
        while (index > 0) {
            index -= 1;
            try self.push(.{ .expr = exprs[index] });
        }
    }

    pub fn strLiteral(self: *Builder, text: []const u8) Allocator.Error!LocalId {
        const local = try self.closedLocal(.str);
        const backing = try self.store.insertString(text);
        try self.emitLinear(.{ .assign_literal = .{
            .target = local,
            .value = .{ .str_literal = .{ .backing = backing, .offset = 0, .len = @intCast(text.len) } },
            .next = undefined,
        } });
        return local;
    }

    /// A `Str` literal's `count` lowered parts (its non-empty segments and
    /// its values, in order) written once by `str_from_parts`.
    pub fn finishStr(self: *Builder, count: u32) Allocator.Error!void {
        const parts = try self.popValues(count);
        defer self.allocator.free(parts);
        switch (parts.len) {
            0 => try self.pushValue(try self.strLiteral("")),
            1 => try self.pushValue(parts[0]),
            else => {
                const target = try self.closedLocal(.str);
                try self.emitLowLevel(target, .str_from_parts, parts);
                try self.pushValue(target);
            },
        }
    }

    /// A list of builtin numerals at a numeric primitive element type, as one
    /// literal of the elements' packed bytes, exactly as Monotype lowers it
    /// (`lowerPackedNumeralList`), so the list's code does not grow with its
    /// length. Null for any other list, which builds its elements one by one.
    fn packedNumeralList(self: *Builder, expr_id: ExprId, items: []const ExprId) Allocator.Error!?LocalId {
        if (items.len == 0) return null;
        const ty = try self.exprType(expr_id);
        if (!try self.closed(ty)) return null;
        const elem = switch (self.program.store.get(try self.structuralType(ty))) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a list's type is not a List"),
        };
        const primitive = switch (self.program.store.get(elem)) {
            .primitive => |primitive| primitive,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => return null,
        };
        const width: usize = switch (primitive) {
            .u8, .i8 => 1,
            .u16, .i16 => 2,
            .u32, .i32, .f32 => 4,
            .u64, .i64, .f64 => 8,
            .u128, .i128, .dec => 16,
            .bool, .str, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => return null,
        };
        for (items) |item| switch (self.bodies().exprDataKind(item)) {
            .numeral => if (self.bodies().numeralPlan(@backingInt(item)) != null or self.bodies().literalConversionRoot(@backingInt(item)) != null) return null,
            .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return null,
        };
        const exact_numeral = checked.exact_numeral;
        const target: exact_numeral.Target = switch (primitive) {
            inline .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => |numeric| @field(exact_numeral.Target, @tagName(numeric)),
            .bool, .str, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // the width switch admits only scalar numerics
        };
        const bytes = try self.allocator.alloc(u8, items.len * width);
        defer self.allocator.free(bytes);
        for (items, 0..) |item, index| {
            const exact = self.view.view.module_env.exactNumeral(self.bodies().numeralLiteral(@backingInt(item)));
            const encoded = (try exact_numeral.encodeBits(self.allocator, exact, target, .little)) orelse return null;
            @memcpy(bytes[index * width ..][0..width], encoded[0..width]);
        }
        const local = try self.localOf(ty, .frame);
        const backing = try self.store.insertStringAligned(bytes, @intCast(width));
        try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = .{ .bytes_literal = .{
            .bytes = .{ .backing = backing, .offset = 0, .len = @intCast(bytes.len) },
            .len = @intCast(items.len),
        } }, .next = undefined } });
        return local;
    }

    /// A numeric literal at `at`: its conversion root's value, its
    /// conversion `plan`'s result, or a builtin number.
    pub fn lowerNumeral(self: *Builder, at: LiteralAt, literal: NumeralLiteral, plan: ?static_dispatch.StaticDispatchPlanId, conversion_root: ?checked.ComptimeRootId) Allocator.Error!void {
        if (conversion_root) |root| return try self.restoreConversionRoot(root, at, .numeral, plan);
        if (plan) |plan_id| return try self.lowerPlannedLiteral(at.node(), .numeral, plan_id, try self.literalType(at));
        const ty = try self.literalType(at);
        // Checking retires every numeral whose conversion it rejected, so a
        // numeral with no conversion plan is at a builtin number type.
        if (self.program.store.get(ty) != .primitive) invariant("a numeral with no conversion plan is not at a builtin type");
        try self.pushValue(try self.builtinNumeral(literal, ty));
    }

    /// A literal-only string at `at` whose target is custom or open: its
    /// conversion root's value, its conversion `plan`'s result, or the
    /// string itself at a `Str` target.
    pub fn lowerQuote(self: *Builder, at: LiteralAt, literal: bodies_mod.Text, plan: ?static_dispatch.StaticDispatchPlanId, conversion_root: ?checked.ComptimeRootId) Allocator.Error!void {
        if (conversion_root) |root| return try self.restoreConversionRoot(root, at, .quote, plan);
        if (plan) |plan_id| return try self.lowerPlannedLiteral(at.node(), .quote, plan_id, try self.literalType(at));
        const ty = try self.literalType(at);
        const is_str = switch (self.program.store.get(ty)) {
            .primitive => |primitive| primitive == .str,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => false,
        };
        // Checking retires every quote whose conversion it rejected, so a
        // quote with no conversion plan is at `Str`.
        if (!is_str) invariant("a quote with no conversion plan is not at Str");
        try self.pushValue(try self.textLiteral(literal));
    }

    /// The type a literal converts to: a literal expression's own, or a
    /// custom literal pattern's.
    fn literalType(self: *Builder, at: LiteralAt) Allocator.Error!TypeId {
        return switch (at) {
            .expr => |expr| try self.exprType(expr),
            .pattern => |pattern| try self.patternType(pattern),
        };
    }

    /// A `Str` value of `text`'s bytes.
    pub fn textLiteral(self: *Builder, text: bodies_mod.Text) Allocator.Error!LocalId {
        var bytes: std.ArrayList(u8) = .empty;
        defer bytes.deinit(self.allocator);
        try self.bodies().appendText(self.allocator, text, &bytes);
        return try self.strLiteral(bytes.items);
    }

    /// A literal whose conversion plan has no stored root value: converted
    /// by its instance's literal argument where the plan is open, in place
    /// where it is closed, and a crash where checking rejected the plan or
    /// found its value unreachable.
    fn lowerPlannedLiteral(self: *Builder, node: u32, kind: LIR.LiteralRejectionKind, plan_id: static_dispatch.StaticDispatchPlanId, lit_ty: TypeId) Allocator.Error!void {
        switch (self.dispatchPlan(plan_id).resolution) {
            .direct_closed => try self.lowerLiteralConversion(node, kind, plan_id, lit_ty),
            .direct_parametric, .evidence_dependent => try self.lowerInstanceLiteral(node, lit_ty),
            .checked_error => {
                try self.emitDispatchCrash(.checked_error);
                try self.pushValue(try self.localOf(lit_ty, .frame));
            },
            .@"unreachable" => {
                try self.emitDispatchCrash(.unreachable_value);
                try self.pushValue(try self.localOf(lit_ty, .frame));
            },
            .structural, .direct_pending => invariant("a literal's conversion plan has no callable resolution"),
        }
    }

    /// A numeric literal at the builtin numeric type `ty`.
    pub fn builtinNumeral(self: *Builder, literal: NumeralLiteral, ty: TypeId) Allocator.Error!LocalId {
        const primitive = switch (self.program.store.get(ty)) {
            .primitive => |primitive| primitive,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a builtin numeral's type is not a primitive"),
        };
        const exact = self.view.view.module_env.exactNumeral(literal);
        const exact_numeral = checked.exact_numeral;
        const local = try self.closedLocal(@import("layouts.zig").primitiveLayout(primitive));
        const value: LIR.LiteralValue = switch (primitive) {
            .u8, .u16, .u32, .u64, .i8, .i16, .i32, .i64, .u128, .i128 => blk: {
                const target: exact_numeral.Target = switch (primitive) {
                    inline .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128 => |p| @field(exact_numeral.Target, @tagName(p)),
                    .bool, .str, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => unreachable, // the enclosing prong admits only integers
                };
                const bits = exact_numeral.intBits(exact, target) orelse return try self.crashLocal("invalid numeric literal", ty);
                const wide: i128 = switch (bits) {
                    .i128 => |v| v,
                    .u128 => |v| @bitCast(v),
                };
                break :blk switch (primitive) {
                    .u128, .i128 => .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = wide, .layout_idx = @import("layouts.zig").primitiveLayout(primitive) }) },
                    .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .{ .i64_literal = .{ .value = @truncate(wide), .layout_idx = @import("layouts.zig").primitiveLayout(primitive) } },
                };
            },
            .f32 => .{ .f32_literal = try exact_numeral.floatBits(f32, self.allocator, exact) },
            .f64 => .{ .f64_literal = try exact_numeral.floatBits(f64, self.allocator, exact) },
            .dec => .{ .dec_literal = (try exact_numeral.decBits(self.allocator, exact)) orelse return try self.crashLocal("invalid numeric literal", ty) },
            .bool, .str, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => return try self.crashLocal("invalid numeric literal", ty),
        };
        try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = value, .next = undefined } });
        return local;
    }

    /// Call a literal's conversion (`from_numeral`, `from_quote`,
    /// `from_interpolation`) at the instance the body has there and unwrap
    /// its `Try` result: the `Ok` payload is the literal's value, and an
    /// `Err` crashes as the literal's rejection with the conversion's
    /// message. Only the compile-time evaluator's program converts this way;
    /// every evidence parameter of its workers is a dictionary, so the
    /// conversion's dispatch has its instance in scope. The conversion
    /// produces `Try(result_ty, row)`: checking unifies the plan's `Ok`
    /// payload with the literal's type, which is `result_ty` here, and fixes
    /// its error row to closed tags carrying the message.
    fn lowerLiteralConversion(self: *Builder, node: u32, kind: LIR.LiteralRejectionKind, plan_id: static_dispatch.StaticDispatchPlanId, result_ty: TypeId) Allocator.Error!void {
        const call_plan = self.dispatchPlan(plan_id);
        if (call_plan.result_mode != .value) invariant("a literal conversion plan has a non-value result mode");
        const checked_types = self.view.types();
        var ret = switch (checked_types.payload(call_plan.callable_ty)) {
            .function => |function| function.ret,
            .pending, .field_kind, .err, .flex, .rigid, .alias, .record, .tuple, .nominal, .empty_record, .tag_union, .empty_tag_union => invariant("a literal conversion's callable type is not a function type"),
        };
        const row = while (true) switch (checked_types.payload(ret)) {
            .alias => |alias| ret = alias.backing,
            .nominal => |nominal| {
                if (nominal.args.len != 2) invariant("a literal conversion's result is not a Try type");
                break nominal.args[1];
            },
            .pending, .field_kind, .err, .flex, .rigid, .function, .record, .tuple, .empty_record, .tag_union, .empty_tag_union => invariant("a literal conversion's result is not a Try type"),
        };
        const try_ty = try self.program.converter().nominalAt(self.module, ret, &.{ result_ty, try self.convert(row) });
        try self.push(.{ .finish_literal_conversion = .{ .node = node, .kind = kind, .try_ty = try_ty, .result = result_ty } });
        try self.lowerDispatchAt(plan_id, try_ty, null);
    }

    /// Pop a literal conversion's `Try` result: push its `Ok` payload at
    /// the literal's type, or crash as the literal's rejection with the
    /// `Err` payload's message. The checker fixes every conversion's error
    /// row to tags carrying the message (`[InvalidNumeral(Str)]`,
    /// `[BadQuotedBytes(Str)]`, `[InvalidInterpolation(Str)]`), so the row
    /// is closed even where the `Ok` payload is an open instance type.
    fn finishLiteralConversion(self: *Builder, conversion: FinishLiteralConversion) Allocator.Error!void {
        const store = &self.program.store;
        const try_value = self.popValue();
        const try_ty = try self.structuralType(conversion.try_ty);
        const ok_name = try store.internName("Ok");
        const err_name = try store.internName("Err");
        // Whether the result is `Ok`: its discriminant against `Ok`'s.
        const actual = try self.closedLocal(.u32);
        const expected = try self.closedLocal(.u32);
        if (try self.closed(try_ty)) {
            const ok_variant = try self.closedVariant(try_ty, ok_name);
            const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(try_ty));
            if (committed.tag == .tag_union) {
                try self.emitLinear(.{ .assign_ref = .{ .target = actual, .op = LIR.RefOp.discriminant(try_value), .next = undefined } });
            } else {
                try self.emitLinear(.{ .assign_literal = .{ .target = actual, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = undefined } });
            }
            try self.emitLinear(.{ .assign_literal = .{ .target = expected, .value = .{ .i64_literal = .{ .value = @intCast(ok_variant.index), .layout_idx = .u32 } }, .next = undefined } });
        } else {
            try self.emitDyn(actual, .{ .tag_discriminant = .{ .base = try_value, .desc = try self.descOf(try_ty) } });
            try self.assignIndex(expected, try self.tagIndex(try_ty, ok_name));
        }
        const is_ok = try self.closedLocal(.bool);
        try self.emitLowLevel(is_ok, .num_is_eq, &.{ actual, expected });
        const ok_hole = try self.newHole();
        const err_hole = try self.newHole();
        try self.emitTerminal(.{ .switch_stmt = .{
            .cond = is_ok,
            .branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = ok_hole }}),
            .default_branch = err_hole,
        } });
        // The `Err` arms crash, so what follows the conversion continues in
        // the `Ok` arm, reading the payload from the result it is part of.
        self.hole = err_hole;
        const err = try self.tagPayloadValue(try_value, conversion.try_ty, err_name, 0);
        const err_ty = try self.structuralType(err.ty);
        if (!try self.closed(err_ty)) invariant("a literal conversion's error row is open; the checker closes it");
        const tags = try self.allocator.dupe(types.Tag, switch (store.get(err_ty)) {
            .tag_union => |union_ty| store.tagSpan(union_ty.tags),
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a literal conversion's error type is not a tag union"),
        });
        defer self.allocator.free(tags);
        if (tags.len == 0) invariant("a literal conversion's error row has no tag");
        const site: LIR.LiteralRejectionSite = .{
            .owner = self.program.lowering_module_ids[@backingInt(self.module)],
            .node = conversion.node,
            .kind = conversion.kind,
        };
        // Each tag of the row carries the message as its one payload.
        const holes = try self.allocator.alloc(CFStmtId, tags.len);
        defer self.allocator.free(holes);
        if (tags.len == 1) {
            holes[0] = self.hole.?;
        } else {
            for (holes) |*hole| hole.* = try self.newHole();
            const branches = try self.allocator.alloc(LIR.CFSwitchBranch, tags.len - 1);
            defer self.allocator.free(branches);
            for (branches, holes[0..branches.len], 0..) |*branch, hole, position| branch.* = .{ .value = position, .body = hole };
            const discriminant = try self.closedLocal(.u32);
            try self.emitLinear(.{ .assign_ref = .{ .target = discriminant, .op = LIR.RefOp.discriminant(err.value), .next = undefined } });
            try self.emitTerminal(.{ .switch_stmt = .{ .cond = discriminant, .branches = try self.store.addCFSwitchBranches(branches), .default_branch = holes[holes.len - 1] } });
        }
        for (tags, holes, 0..) |tag, hole, index| {
            self.hole = hole;
            const payloads = store.span(tag.payloads);
            if (payloads.len != 1) invariant("a literal conversion's error tag does not carry one message");
            var held: ?LocalId = null;
            const message = try self.readTagPayload(err.value, err_ty, index, payloads, 0, &held);
            try self.emitTerminal(.{ .crash = .{
                .msg = .{ .local = message },
                .extra = try self.store.addStmtRow(LIR.CrashExtra, .{ .literal_rejection = site }),
            } });
        }
        self.hole = ok_hole;
        const ok = try self.tagPayloadValue(try_value, conversion.try_ty, ok_name, 0);
        try self.pushValue(try self.adaptValue(ok.value, ok.ty, conversion.result));
    }

    /// A literal with a conversion root of its own: the root's stored value
    /// (design.md "Runtime Programs Read Stored Values"). A root no
    /// evaluation completed is converted where the literal is, as an
    /// instance-dependent literal is: by the compile-time evaluator's own
    /// program, whose roots run before the discovery that evaluates
    /// conversion roots, or by a runtime program at the instance.
    // -- Literal arguments (design.md "Literal Arguments") --

    /// The literal argument in scope for literal requirement `index` (depth 0 is the
    /// innermost scope: an entered scheme's, then the worker's own): the
    /// immortal callable producing the literal's converted value.
    pub fn scopeLiteral(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!Word {
        if (self.foreign_scopes) |first| {
            // A frame of a literal thunk's chain that lies outside the
            // frames the thunk entered is one the chain never reads.
            if (index.depth >= self.alias_scopes.count() - first) {
                if (self.thunk_frames != null) return .{ .static = .zero };
                invariant("an exact procedure alias's lookup names a literal argument outside the alias's scope");
            }
            return try self.frameLiteral(self.alias_scopes.inReach(index.depth), index.index);
        }
        const aliases = self.alias_scopes.count();
        if (index.depth < aliases) return try self.frameLiteral(self.alias_scopes.inReach(index.depth), index.index);
        return try self.workerLiteral(index.depth - aliases, index.index);
    }

    /// Literal argument `index` of the worker's own scope `depth` scopes out
    /// from its innermost.
    fn workerLiteral(self: *Builder, depth: usize, index: u32) Allocator.Error!Word {
        const scopes = self.currentWorker().literal_scopes;
        if (depth >= scopes.len) invariant("an edge named a literal argument outside its worker's scopes");
        var offset: usize = 0;
        for (scopes[0..depth]) |scope| offset += scope.len;
        if (index >= scopes[depth].len) invariant("an edge named a literal argument its scope does not have");
        return try self.literalInputWord(offset + index);
    }

    /// Literal argument `index` of the frame at `position` of `alias_scopes`.
    /// A deferred argument is resolved in the scope holding the frame's edge.
    fn frameLiteral(self: *Builder, position: usize, index: u32) Allocator.Error!Word {
        return try self.scopeFrameLiteral(self.alias_scopes.get(position), position, index);
    }

    /// Literal argument `index` of `scope`, the frame at `position` of
    /// `alias_scopes`, whose frames below it are in place. A frame whose edge
    /// forwards a literal argument of the frame below it holds that frame's,
    /// so a chain of such frames is followed down to the frame that composes
    /// it.
    fn scopeFrameLiteral(self: *Builder, scope: AliasScope, position: usize, index: u32) Allocator.Error!Word {
        var at_scope = scope;
        var at = position;
        var at_index = index;
        while (self.forwardedFrameLiteral(at_scope, at, at_index)) |below| {
            at = below.position;
            at_index = below.index;
            at_scope = self.alias_scopes.get(at);
        }
        return try self.composeFrameLiteral(at_scope, at, at_index);
    }

    /// The frame and literal argument that literal argument `index` of
    /// `scope`, the frame at `position`, is, when its edge forwards one of
    /// the frame below it in the current chain.
    fn forwardedFrameLiteral(self: *const Builder, scope: AliasScope, position: usize, index: u32) ?struct { position: usize, index: u32 } {
        const deferred = scope.deferred orelse return null;
        const edge = switch (deferred) {
            .edge => |edge| edge,
            .thunks => return null,
        };
        if (index >= scope.literal_requirements.len) invariant("an edge named a literal argument its scope does not have");
        const forwarded = switch (edge.args[index]) {
            .forwarded => |forwarded| forwarded,
            .root, .unbound => return null,
        };
        if (self.alias_scopes.below(position) <= (self.foreign_scopes orelse 0)) return null;
        return .{ .position = self.alias_scopes.holderOf(position).?, .index = forwarded };
    }

    /// Literal argument `index` of `scope`, the frame at `position`, in the
    /// scope holding the frame's edge when it is deferred.
    fn composeFrameLiteral(self: *Builder, scope: AliasScope, position: usize, index: u32) Allocator.Error!Word {
        const deferred = scope.deferred orelse {
            if (index >= scope.literals.len) invariant("an edge named a literal argument its scope does not have");
            return scope.literals[index];
        };
        if (index >= scope.literal_requirements.len) invariant("an edge named a literal argument its scope does not have");
        switch (deferred) {
            .thunks => |thunks| return try self.composeLiteralThunk(try self.program.literalThunkWorker(thunks.owner, thunks.bound, index), thunks.bound),
            .edge => |edge| {
                const saved_module = self.module;
                const saved_view = self.view;
                const saved_env = self.env;
                // The edge's forwarded arguments name the frames below it.
                const saved_scopes = self.alias_scopes.viewBelow(position);
                defer {
                    self.module = saved_module;
                    self.view = saved_view;
                    self.env = saved_env;
                    self.alias_scopes.restoreView(saved_scopes);
                }
                self.module = edge.module;
                self.view = edge.view;
                self.env = edge.env;
                return switch (edge.args[index]) {
                    .root => |root| try self.composeRootThunk(root),
                    .forwarded => |forwarded| try self.scopeLiteral(.{ .depth = 0, .index = forwarded }),
                    .unbound => try self.unreadLiteralArg(),
                };
            },
        }
    }

    /// A word holding null, which no reference counting reads: the static
    /// word `zero`.
    fn nullWord(self: *Builder) Allocator.Error!LocalId {
        const local = try self.closedLocal(.opaque_ptr);
        try self.emitEntry(.{ .assign_literal = .{ .target = local, .value = .{ .static_data = .{ .id = try self.program.static_descs.nullWordSlot() } }, .next = undefined } });
        return local;
    }

    /// Fill `out` with the literal arguments of a call of `callee` at the
    /// edge `edge` of this body's module: one per literal requirement of the callee's
    /// scheme, from the checked edge arguments (`literalEdgeArgs`).
    pub fn fillLiteralArgs(self: *Builder, callee: ?WorkerId, edge: checked.LiteralEdge, out: []Word) Allocator.Error!void {
        if (out.len == 0) return;
        const args = self.edgeArgs(edge);
        if (args.len != out.len) invariantFmt("an edge's {d} literal arguments do not cover its callee's {d} literal requirements (caller {s}, callee {s}{s})", .{
            args.len,
            out.len,
            self.workerName(self.worker_id),
            if (callee) |id| self.workerName(id) else "a local procedure",
            if (callee) |id| (if (self.program.worker(id).imported) " of an imported module" else "") else "",
        });
        for (args, out) |source, *word| word.* = try self.literalArg(source);
    }

    /// The source name of a template worker's procedure, for diagnostics.
    pub fn workerName(self: *Builder, id: WorkerId) []const u8 {
        return switch (self.program.worker(id).key) {
            .template => |key| blk: {
                const view = self.program.module(key.module);
                const template = view.view.checked_procedure_templates.templates.items()[@backingInt(key.template)];
                const export_name = view.nameStore().procBase(template.proc_base).export_name.get() orelse break :blk "a template";
                break :blk view.nameStore().exportNameText(export_name);
            },
            inline .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => |_, kind| @tagName(kind),
        };
    }

    /// The literal argument an edge argument source denotes.
    fn literalArg(self: *Builder, source: checked.LiteralArgSource) Allocator.Error!Word {
        return switch (source) {
            .root => |root| try self.rootThunk(root),
            .forwarded => |index| try self.scopeLiteral(.{ .depth = 0, .index = index }),
            .unbound => try self.unreadLiteralArg(),
        };
    }

    /// The literal argument of a generalized lambda no use instantiated, or
    /// of an instantiation whose literal no value reaches (`.unbound`): like
    /// a `from_scheme` dictionary, a crash nothing reads.
    fn unreadLiteralArg(self: *Builder) Allocator.Error!Word {
        return try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, .unreachable_value), &.{});
    }

    /// The immortal callable of this body's module's `literal_argument`
    /// root `root`: its entry wrapper's dictionary entry, which restores the
    /// stored value, or converts the literal where none is stored.
    pub fn rootThunk(self: *Builder, root: checked.ComptimeRootId) Allocator.Error!Word {
        const key: RootThunkKey = .{ .module = self.module, .root = root };
        if (self.root_thunks.get(key)) |existing| return existing;
        const thunk = try self.composeRootThunk(root);
        try self.root_thunks.put(self.allocator, key, thunk);
        return thunk;
    }

    /// `rootThunk`'s callable.
    fn composeRootThunk(self: *Builder, root: checked.ComptimeRootId) Allocator.Error!Word {
        const argument = self.view.view.compile_time_roots.root(root).literal_argument orelse invariant("a literal argument root records no literal argument");
        return try self.composeDictionary(try self.program.rootThunkEntry(self.module, root, try self.convert(argument.ty)), &.{});
    }

    /// The literal arguments of `worker` whose scheme takes `bound`, for an
    /// instantiation checking recorded no edge for, captured scopes' after
    /// its own (design.md "Literal Arguments"): all of them, or those of its
    /// innermost scopes that `out` holds. A literal requirement this body's
    /// own scope has at the same type is that scope's literal argument; any
    /// other takes a thunk converting the literal at the type
    /// (`WorkerKey.literal_thunk`).
    pub fn derivedLiteralArgs(self: *Builder, worker_id: WorkerId, bound: []const TypeId, out: []Word) Allocator.Error!void {
        if (out.len == 0) return;
        const owners = try self.scopeOwners(worker_id);
        defer self.allocator.free(owners);
        var filled: usize = 0;
        for (owners) |owner| {
            if (filled == out.len) break;
            const scope = self.program.worker(owner).*;
            const scope_bound = bound[0..scope.scheme_vars.len];
            const requirements = scope.literal_scopes[0];
            if (requirements.len > out.len - filled) invariant("a worker's literal arguments differ from its scopes' literal_requirements");
            for (requirements, out[filled..][0..requirements.len], 0..) |requirement, *literal, index| {
                literal.* = if (try self.ownLiteralAt(requirement, scope.module, .{ .module = scope.module, .vars = scope.scheme_vars, .bound = scope_bound }, scope.generic_row_nodes)) |position|
                    try self.literalInputWord(position)
                else
                    try self.composeLiteralThunk(try self.program.literalThunkWorker(owner, scope_bound, @intCast(index)), scope_bound);
            }
            filled += requirements.len;
        }
        if (filled != out.len) invariant("a worker's literal arguments differ from its scopes' literal_requirements");
    }

    /// The literal argument this worker's scope has for `requirement`'s
    /// literal at the type `env` gives it, `row_nodes` of its scope at their
    /// whole values (`Program.typeAtUse`), or null when it has none or the
    /// type names no variable, where the conversion depends on no scope.
    fn ownLiteralAt(self: *Builder, requirement: checked.LiteralRequirement, module: ModuleIndex, env: types.Env, row_nodes: []const lower.RowNode) Allocator.Error!?u32 {
        const ty = try self.program.rowNodesAsVariables(self.worker_id, try self.program.typeAtUse(module, requirement.ty, env, row_nodes));
        if (self.program.store.isVariableFree(ty)) return null;
        return (try self.ownLiterals()).get(.{ .site = requirement.site, .ty = ty });
    }

    /// The position of each literal argument of this worker's scope by its
    /// literal and type, read once per body.
    fn ownLiterals(self: *Builder) Allocator.Error!*const OwnLiterals {
        if (self.own_literals) |*known| return known;
        self.own_literals = .empty;
        const own = &self.own_literals.?;
        const worker = self.currentWorker().*;
        const env = (try self.program.scopeEnv(self.worker_id)).*;
        var position: u32 = 0;
        for (worker.literal_scopes) |scope| for (scope) |requirement| {
            const ty = try self.program.rowNodesAsVariables(self.worker_id, try self.program.converter().convert(worker.module, requirement.ty, env));
            // An inner scope's argument for a literal its creator's scope
            // also takes at that type is the same value.
            const slot = try own.getOrPut(self.allocator, .{ .site = requirement.site, .ty = ty });
            if (!slot.found_existing) slot.value_ptr.* = position;
            position += 1;
        };
        return own;
    }

    /// The callable of literal argument `thunk` of a worker whose scheme takes
    /// `bound`: a thunk generic over its target's scheme
    /// (`WorkerKey.literal_thunk`), whose variables are the first of that
    /// worker's, captures the descriptors of the types they take, and any
    /// other captures nothing.
    fn composeLiteralThunk(self: *Builder, thunk: WorkerId, bound: []const TypeId) Allocator.Error!Word {
        const descs = self.program.inputLayout(thunk).own.descs;
        return try self.composeDictionary(thunk, if (descs == 0) &.{} else try self.descWords(bound[0..descs]));
    }

    /// The workers whose own scopes are the scopes of `worker_id`, innermost
    /// first: the worker itself where it has a scope of its own, then those
    /// of its outer chain. Each one's scheme variables are a prefix of the
    /// next inner one's.
    fn scopeOwners(self: *Builder, worker_id: WorkerId) Allocator.Error![]WorkerId {
        return try self.program.scopeOwners(self.allocator, worker_id);
    }

    /// A literal whose conversion depends on the instance the body runs at:
    /// the value its literal argument produces (design.md "Literal
    /// Arguments"). An interpolation's argument produces its assembler.
    pub fn lowerInstanceLiteral(self: *Builder, node: u32, lit_ty: TypeId) Allocator.Error!void {
        const index = self.ownLiteralRequirementIndex(node) orelse invariantFmt("a literal whose conversion depends on its instance has no literal_requirement in its scope (worker {s} #{d}, module {d}, expr {d}, alias scopes {d}, foreign {?}, literal scopes {d}, frames {?})", .{ @tagName(self.currentWorker().key), @backingInt(self.worker_id), @backingInt(self.module), node, self.alias_scopes.count(), self.foreign_scopes, self.currentWorker().literal_scopes.len, self.thunk_frames });
        const thunk = try self.literalThunkLocal(try self.scopeLiteral(.{ .depth = 0, .index = index }));
        const fn_ty = try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = lit_ty, .effectful = false } });
        try self.pushValue(try self.emitErasedCall(thunk, fn_ty, &.{}, lit_ty));
    }

    /// The local holding `word`, the thunk of the literal being lowered. A
    /// literal argument of this worker is read from its type table where its
    /// literal is, not in the entry chain: only that literal reads it, so
    /// the body holds each of its literal arguments only across the call
    /// that converts it, however many it takes (design.md "Literal
    /// Arguments").
    fn literalThunkLocal(self: *Builder, word: Word) Allocator.Error!LocalId {
        const index = switch (word) {
            .static => return try self.materialize(word),
            .recipe => |named| switch (self.recipes.get(self.recipes.resolve(named))) {
                .input => |index| index,
                // A literal argument of the creator's scope is read through
                // its table, like any other word of it.
                .inherited, .scope_table, .desc, .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => return try self.materialize(word),
            },
        };
        const table = self.table_local orelse invariant("a worker without a type table read a literal argument");
        const local = try self.closedLocal(try self.erasedLayout());
        try self.emitDyn(local, .{ .table_entry = .{ .table = table, .index = index } });
        return local;
    }

    /// The literal requirement of the innermost scope whose literal is at
    /// CIR node `node`.
    fn ownLiteralRequirementIndex(self: *Builder, node: u32) ?u32 {
        const literal_requirements: []const checked.LiteralRequirement = if (self.foreign_scopes != null or self.alias_scopes.count() != 0)
            self.alias_scopes.get(self.alias_scopes.innermost.?).literal_requirements
        else if (self.currentWorker().literal_scopes.len != 0)
            self.currentWorker().literal_scopes[0]
        else
            &.{};
        for (literal_requirements, 0..) |literal_requirement, index| {
            if (literal_requirement.edge == .literal and literal_requirement.site.node == node and literal_requirement.site.module.eql(self.view.key)) return @intCast(index);
        }
        return null;
    }

    /// The body of compile-time root `root_id`'s entry wrapper, where it
    /// computes the root's value: the root's expression; for a literal
    /// conversion root, the conversion of its literal; or, for a hoisted
    /// pattern root, the construct its `hoisted_body` describes. A rejected
    /// destructure binder's root crashes; an extraction or validation root
    /// matches its base expression against its pattern, crashing where the
    /// pattern does not match (`rootPatternMatch`).
    fn lowerRootBody(self: *Builder, root_id: checked.ComptimeRootId) Allocator.Error!void {
        const root = self.view.view.compile_time_roots.root(root_id);
        // An interpolation conversion root runs the conversion on the
        // literal's segments alone: its values are runtime data.
        if (root.kind == .interpolation_conversion) {
            const node = (root.literalNode() orelse invariant("an interpolation conversion root has no literal")).node();
            const plan = self.bodies().dispatchPlan(node) orelse invariant("an interpolation conversion root's literal has no conversion plan");
            return try self.lowerLiteralConversion(node, .interpolation, plan, self.currentWorker().ret);
        }
        if (root.literalNode()) |literal| return switch (literal) {
            .expr => |expr| try self.push(.{ .own_expr = expr }),
            .pattern => |pattern| try self.push(.{ .literal_pattern_conversion = pattern }),
        };
        if (root.evaluatedExpr()) |evaluated| return try self.push(.{ .own_expr = evaluated });
        const body = root.hoisted_body orelse invariant("a compile-time root that evaluates no expression has no hoisted body");
        switch (body) {
            .expr, .valueless_binding => invariant("a hoisted root evaluating its expression reached its pattern construct"),
            .pattern_error => |pattern| {
                try self.push(.{ .restore_region = self.region });
                self.region = self.nodeRegion(@backingInt(pattern));
                try self.push(.{ .runtime_error = if (try self.program.hasError(self.module, root.checked_type)) null else try self.convert(root.checked_type) });
            },
            .pattern_extraction => |extraction| try self.pushRootPatternMatch(root_id, extraction.scrutinee_pattern, extraction.base_expr),
            .pattern_validation => |validation| try self.pushRootPatternMatch(root_id, validation.scrutinee_pattern, validation.base_expr),
        }
    }

    /// Lower a hoisted pattern root's base expression, then match it
    /// against the root's pattern (`rootPatternMatch`).
    fn pushRootPatternMatch(self: *Builder, root_id: checked.ComptimeRootId, scrutinee_pattern: PatternId, base_expr: ExprId) Allocator.Error!void {
        try self.push(.{ .restore_region = self.region });
        self.region = self.nodeRegion(@backingInt(scrutinee_pattern));
        try self.push(.{ .root_pattern_match = root_id });
        try self.push(.{ .restore_pattern_base = self.pattern_base });
        self.pattern_base = .{ .module = self.module, .lookup = base_expr, .root = root_id };
        try self.push(.{ .own_expr = base_expr });
    }

    /// Pop a hoisted pattern root's base value and match it against the
    /// root's pattern: where it matches, an extraction root's value is its
    /// result binder's, and a validation root's is `{}`; where it does not,
    /// the root crashes.
    fn rootPatternMatch(self: *Builder, root_id: checked.ComptimeRootId) Allocator.Error!void {
        const root = self.view.view.compile_time_roots.root(root_id);
        const body = root.hoisted_body orelse invariant("a hoisted pattern root has no hoisted body");
        const scrutinee_pattern, const base_expr, const result_pattern: ?PatternId = switch (body) {
            .pattern_extraction => |extraction| .{ extraction.scrutinee_pattern, extraction.base_expr, extraction.result_pattern },
            .pattern_validation => |validation| .{ validation.scrutinee_pattern, validation.base_expr, null },
            .expr, .valueless_binding, .pattern_error => invariant("a hoisted root without a pattern match reached its pattern match"),
        };
        const scrutinee = self.popValue();
        if (self.hole == null) {
            try self.pushValue(if (try self.program.hasError(self.module, root.checked_type)) try self.closedLocal(.zst) else try self.localOf(try self.convert(root.checked_type), .frame));
            return;
        }
        // A miss fails as the destructure's checked site reports
        // (`comptimeFailure`).
        const failure = try self.comptimeFailure(self.view.view.exhaustiveness_sites.lookupByDestructurePattern(scrutinee_pattern));
        const miss = try self.store.addCFStmt(try Match.ComptimeFailure.terminal(failure, self.store), self.origin(.lowering_glue));
        try self.testPattern(scrutinee_pattern, scrutinee, try self.exprType(base_expr), miss);
        if (result_pattern) |pattern| {
            try self.pushValue(self.binders.get(pattern) orelse invariant("a hoisted extraction root's pattern never bound its result binder"));
        } else {
            try self.pushValue(try self.unitValue());
        }
    }

    /// The body of a `literal_argument` root's entry wrapper: the stored
    /// value restored, or, where evaluation stored none (the root is being
    /// evaluated, or its value holds a function), the literal's conversion
    /// at the root's edge.
    pub fn lowerLiteralArgumentRoot(self: *Builder, root_id: checked.ComptimeRootId, argument: checked.LiteralArgumentRoot) Allocator.Error!void {
        const worker = self.currentWorker().*;
        switch (self.view.view.compile_time_roots.root(root_id).payloadFor(.boxy)) {
            .const_node => |node| return try self.push(.{ .restore = .{ .source = .{ .module = self.module }, .node = node, .ty = worker.ret, .root = root_id } }),
            .pending, .unevaluated, .discarded => {},
            inline .fn_value, .expect, .runtime => |_, tag| invariantFmt("a literal argument root holding {s} reached lowering", .{@tagName(tag)}),
        }
        try self.beginLiteralChain();
        const literal_requirements = try self.enterEdge(argument.edge);
        try self.lowerLiteralChain(literal_requirements, argument.callee_requirement, worker.ret);
    }

    /// The body of a literal thunk (`WorkerKey.literal_thunk`): the
    /// worker's scopes entered at the thunk's types, then the literal requirement's
    /// literal converted there.
    pub fn lowerLiteralThunkBody(self: *Builder, key: @FieldType(lower.WorkerKey, "literal_thunk")) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const generic = self.program.inputCount(self.worker_id) != 0;
        const start = try self.beginErasedWorker(if (generic) &.{.opaque_ptr} else &.{}, .none);
        defer self.allocator.free(start.captures);
        if (generic) try self.beginTable(start.captures[0]);
        var ret_layout: layout.Idx = undefined;
        if (try self.closed(worker.ret)) {
            ret_layout = try self.program.layouts.layoutOf(worker.ret);
        } else {
            ret_layout = try self.program.result.layouts.dynamicLayout();
            self.result_local = try self.localOf(worker.ret, .result);
        }
        const body_start = try self.newHole();
        self.hole = body_start;
        const target = self.program.worker(key.target).*;
        const bound = switch (self.program.store.get(key.bound)) {
            .tuple => |items| self.program.store.span(items),
            .primitive, .empty_record, .record, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a literal thunk's types are not a tuple"),
        };
        if (bound.len != target.scheme_vars.len) invariant("a literal thunk's types differ from its target's scheme");
        // The thunk runs in the frames of every scope of the target, the
        // outermost entered first.
        try self.tasks.append(self.allocator, .ret);
        try self.beginLiteralChain();
        const owners = try self.scopeOwners(key.target);
        defer self.allocator.free(owners);
        var index = owners.len;
        while (index > 0) {
            index -= 1;
            const scope_owner = self.program.worker(owners[index]).*;
            try self.enterDerivedFrame(owners[index], bound[0..scope_owner.scheme_vars.len]);
        }
        if (target.literal_scopes.len == 0) invariant("a literal thunk's target has no scope");
        try self.lowerLiteralChain(target.literal_scopes[0], key.literal_requirement, worker.ret);
        try self.run();
        try self.finishErasedProc(start.entry, body_start, &.{}, ret_layout, start.capture_ptr);
    }

    /// The body of a root slot thunk (`WorkerKey.root_slot`): the read of
    /// the root's compile-time value slot (`pendingValueRead`).
    pub fn lowerRootSlotThunkBody(self: *Builder, key: @FieldType(lower.WorkerKey, "root_slot")) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const start = try self.beginErasedWorker(&.{}, .none);
        defer self.allocator.free(start.captures);
        const ret_layout = try self.program.layouts.layoutOf(worker.ret);
        const body_start = try self.newHole();
        self.hole = body_start;
        try self.tasks.append(self.allocator, .ret);
        try self.pendingValueRead(key.module, key.root, worker.ret);
        try self.run();
        try self.finishErasedProc(start.entry, body_start, &.{}, ret_layout, start.capture_ptr);
    }

    /// The body of a root restore thunk (`WorkerKey.root_restore`): the
    /// restore of the polymorphic constant instance its root stored.
    pub fn lowerRootRestoreBody(self: *Builder, key: @FieldType(lower.WorkerKey, "root_restore")) Allocator.Error!void {
        const worker = self.currentWorker().*;
        const node = switch (self.program.module(key.module).view.compile_time_roots.root(key.root).payloadFor(.boxy)) {
            .const_node => |node| node,
            .fn_value, .pending, .unevaluated, .discarded, .expect, .runtime => invariant("a root restore thunk's root stored no Boxy value"),
        };
        const start = try self.beginErasedWorker(&.{}, .none);
        defer self.allocator.free(start.captures);
        const ret_layout = try self.program.layouts.layoutOf(worker.ret);
        const body_start = try self.newHole();
        self.hole = body_start;
        try self.tasks.append(self.allocator, .ret);
        try self.push(.{ .restore = .{ .source = .{ .module = key.module }, .node = node, .ty = worker.ret, .root = key.root } });
        try self.run();
        try self.finishErasedProc(start.entry, body_start, &.{}, ret_layout, start.capture_ptr);
    }

    /// Begin a literal chain: the frames it enters are left once the
    /// pushed tasks have run (`restore_scope`), and an edge argument naming
    /// a scope outside them is unreachable.
    fn beginLiteralChain(self: *Builder) Allocator.Error!void {
        try self.push(.{ .restore_scope = .{
            .module = self.module,
            .view = self.view,
            .env = self.env,
            .foreign_scopes = self.foreign_scopes,
            .thunk_frames = self.thunk_frames,
            .alias_scopes = self.alias_scopes.mark(),
        } });
        self.thunk_frames = self.alias_scopes.count();
        self.foreign_scopes = self.alias_scopes.count();
    }

    /// Lower the conversion of literal requirement `index` of the innermost entered
    /// frame (`literal requirements`), following forwarded literal requirements into the
    /// frames of the schemes their edges instantiate, as the value of
    /// `result_ty`.
    fn lowerLiteralChain(self: *Builder, first: []const checked.LiteralRequirement, first_index: u32, result_ty: TypeId) Allocator.Error!void {
        var literal_requirements = first;
        var index = first_index;
        while (true) {
            if (index >= literal_requirements.len) invariant("a literal argument names an literal_requirement its scheme does not have");
            const literal_requirement = literal_requirements[index];
            switch (literal_requirement.edge) {
                .literal => {
                    if (!literal_requirement.site.module.eql(self.view.key)) invariant("a literal literal_requirement's literal is in another module than its scheme");
                    const node = literal_requirement.site.node;
                    // Forwarding can enter an imported scheme whose linked
                    // worker needed no body index. Reading its literal does.
                    try self.bodies().demandIndex();
                    // A polymorphic constant's own value is its entry
                    // wrapper's at the instance (design.md "Polymorphic
                    // Constants").
                    if (literal_requirement.site.kind == .constant_instance) return try self.callConstantWrapper(literal_requirement.site.constantRoot(), index, result_ty);
                    // A custom literal pattern's literal converts at the
                    // pattern's type.
                    if (self.bodies().index().nodeKind(node) == .pattern) {
                        const conversion = self.bodies().literalConversion(node);
                        const kind: LIR.LiteralRejectionKind = switch (conversion.literal) {
                            .numeral => .numeral,
                            .quote => .quote,
                        };
                        return try self.lowerLiteralConversion(node, kind, conversion.plan orelse invariant("a literal literal_requirement's pattern literal has no conversion plan"), result_ty);
                    }
                    return switch (self.bodies().exprDataKind(@fromBackingInt(node))) {
                        .numeral => try self.lowerLiteralConversion(node, .numeral, self.bodies().numeralPlan(node) orelse invariant("a literal literal_requirement's numeral has no conversion plan"), result_ty),
                        .str => try self.lowerLiteralConversion(node, .quote, self.bodies().quotePlan(node) orelse invariant("a literal literal_requirement's quote has no conversion plan"), result_ty),
                        .interpolation => try self.lowerLiteralConversion(node, .interpolation, self.bodies().dispatchPlan(node) orelse invariant("a literal literal_requirement's interpolation has no conversion plan"), result_ty),
                        .str_segment, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a literal literal_requirement's literal is not a literal expression"),
                    };
                },
                .node, .use, .pattern_base, .requirement, .canonical, .omission => {
                    literal_requirements = try self.enterEdge(literal_requirement.edge);
                    index = literal_requirement.callee_requirement;
                },
            }
        }
    }

    /// Call the entry wrapper of polymorphic constant `root` of the innermost
    /// entered frame's module, the frame being its scheme's at the instance
    /// whose value has type `result_ty`: the wrapper takes that instance's
    /// descriptors, the frame's dictionaries (a constant hoisted out of a
    /// generic function keeps the requirements of its variables) and
    /// literal arguments, and for its own requirement `own`, which its body
    /// never reads, a crash nothing calls. This is the instance root's
    /// evaluation, the only place a polymorphic constant's body runs.
    fn callConstantWrapper(self: *Builder, root: checked.ComptimeRootId, own: u32, result_ty: TypeId) Allocator.Error!void {
        const wrapper = self.program.wrapper_by_root.get(.{ .module = self.module, .root = root }) orelse
            invariant("a polymorphic constant's root has no entry wrapper");
        const callee = try self.program.templateRefWorker(wrapper);
        const callee_worker = self.program.worker(callee).*;
        if (callee_worker.params.len != 0) invariant("a polymorphic constant's entry wrapper takes arguments");
        // The entered frame is the wrapper's scheme at the instance: each
        // variable takes the frame's type for it, including one the value's
        // type does not mention, and each row node its position in the
        // value's type.
        const bound = try self.program.arena.allocator().alloc(TypeId, callee_worker.scheme_vars.len);
        const row_node_start = callee_worker.scheme_vars.len - callee_worker.row_nodes.len;
        for (callee_worker.scheme_vars[0..row_node_start], bound[0..row_node_start]) |variable, *slot| slot.* = try self.convert(variable);
        const captured = try self.allocator.alloc(lower.Related, callee_worker.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        if (callee_worker.row_nodes.len != 0) {
            const related = try self.program.relateVariablesCapturing(self.allocator, &.{.{ callee_worker.ret, result_ty }}, callee_worker.scheme_vars.len, null, callee_worker.row_nodes, captured);
            self.allocator.free(related);
            for (bound[row_node_start..]) |*slot| slot.* = try self.program.store.emptyRecord();
            try self.program.captureThroughTargetRequirements(callee, bound, captured);
        }
        try self.program.fillRowNodes(callee, bound, captured);
        const dictionaries = callee_worker.dictionary_params.len;
        const hidden = try self.allocator.alloc(Word, bound.len + dictionaries + callee_worker.literal_params);
        defer self.allocator.free(hidden);
        for (bound, hidden[0..bound.len]) |ty, *desc| desc.* = try self.descWord(ty);
        const frame: usize = self.alias_scopes.innermost.?;
        for (callee_worker.dictionary_params, hidden[bound.len..][0..dictionaries]) |param, *dictionary| dictionary.* = try self.frameDictionary(frame, param);
        for (hidden[bound.len + dictionaries ..], 0..) |*literal, index| {
            literal.* = if (index == own) try self.unreadLiteralArg() else try self.frameLiteral(frame, @intCast(index));
        }
        try self.finishCall(callee, hidden, bound, &.{}, try self.program.signatureAt(callee, callee_worker.ret, bound), result_ty);
    }

    /// Enter the frame of the scheme the edge `edge` of this body's module
    /// instantiates, at the edge's instantiation: the scheme's module,
    /// variables, dictionaries, and literal arguments become this body's
    /// innermost scope. Returns the scheme's literal requirements.
    fn enterEdge(self: *Builder, edge: checked.LiteralEdge) Allocator.Error![]const checked.LiteralRequirement {
        switch (edge) {
            .literal => invariant("a literal literal_requirement's own literal is no edge"),
            .node => |node_id| {
                const table = self.view.view.static_dispatch_plans;
                const node = table.evidenceNode(node_id);
                const procedure = switch (node.target.kind) {
                    .procedure => |procedure| procedure,
                    // A method bound to a polymorphic callable binding: the
                    // binding's entry wrapper at the substitution checking
                    // recorded for the dispatch.
                    .callable_binding => |target| {
                        const binding = self.program.callableEvalBinding(target);
                        const callee = try self.callableEvalWrapper(binding.module, binding.template);
                        const callable = switch (node.instantiation) {
                            .callable => |callable| callable,
                            .monomorphic, .alias, .derived_from_callable => invariant("a literal argument's edge to a callable binding has no callable"),
                        };
                        const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                        return try self.enterSubstitutedWorkerFrame(callee, subst, table.nestedEvidence(node), edge, .{ .value = callable });
                    },
                    // A method of a type declared in a function body.
                    .local_proc => |local| {
                        const declaring = self.program.moduleByKey(local.module);
                        const scope_id = local.dispatch_scope orelse invariant("a literal argument's edge selects a local procedure without a scheme");
                        return try self.enterLocalScopeFrame(declaring, scope_id, .{
                            .subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len],
                            .evidence = switch (node.nested) {
                                .resolved => table.nestedEvidence(node),
                                .from_callable => &.{},
                                .recursive => invariant("a recursive dispatch's literal arguments are those of the dispatch it repeats"),
                                .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
                            },
                            .args = self.edgeArgs(edge),
                            .use_ty = node.instantiation.callableType(),
                        });
                    },
                    .structural => invariant("a literal argument's edge instantiates no procedure"),
                };
                const callee = try self.program.templateRefScope(procedure.template);
                const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                return switch (node.instantiation) {
                    .alias => try self.enterLiteralAliasTarget(node, callee),
                    .monomorphic, .callable, .derived_from_callable => switch (node.nested) {
                        .resolved => try self.enterSubstitutedWorkerFrame(callee, subst, table.nestedEvidence(node), edge, switch (node.instantiation) {
                            .callable, .derived_from_callable => |callable| .{ .function = callable },
                            .monomorphic => .none,
                            .alias => unreachable, // the enclosing switch entered the alias-chain branch
                        }),
                        .from_callable, .recursive => invariant("callable-derived evidence carries no substitution, so checking records no literal edge for it"),
                        .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
                    },
                };
            },
            // A construction's omission of a defaulted field instantiates the
            // default's scheme at the substitution checking recorded for it
            // (design.md "Defaulted Fields").
            .omission => |omission| {
                const omitted = self.bodies().recordOmittedDefault(self.bodies().recordOmittedDefaults()[omission]);
                const default = try self.program.modules.fieldDefault(self.module, omitted.default);
                const callee = try self.program.defaultWorker(default.module, try self.program.defaultAt(default.module, default.ordinal));
                const instance = self.view.view.checked_procedure_templates.omissionDefault(omission);
                const subst = self.view.view.static_dispatch_plans.site_substitutions.items()[instance.subst_start..][0..instance.subst_len];
                return try self.enterSubstitutedWorkerFrame(callee, subst, &.{}, edge, .none);
            },
            // The instantiation every compilation evaluates a polymorphic
            // constant at (design.md "Polymorphic Constants"): its entry
            // wrapper's scheme with every variable sealed, as a scope that
            // binds none seals it; the frame derives its dictionaries and
            // literal arguments from those types.
            .canonical => |template| {
                const callee = try self.program.templateRefWorker(self.view.view.checked_procedure_templates.templateRef(self.view.key, template));
                const wrapper_template = self.view.view.checked_procedure_templates.templates.items()[@backingInt(template)];
                const sealed_fn = try self.program.converter().convert(self.module, wrapper_template.checked_fn_root, .{ .module = self.module, .vars = &.{}, .bound = &.{} });
                const owned = try self.boundTypesAt(callee, &.{}, &.{}, sealed_fn);
                defer self.allocator.free(owned);
                const bound = try self.program.arena.allocator().dupe(TypeId, owned);
                try self.enterDerivedFrame(callee, bound);
                const worker = self.program.worker(callee).*;
                return if (worker.literal_scopes.len == 0) &.{} else worker.literal_scopes[0];
            },
            // The platform's invocation of the app procedure: its frame
            // derives its dictionaries and literal arguments from its types,
            // as the invocation's literal thunks do.
            .requirement => |requirement| {
                const solution = self.view.view.platform_requirement_solutions.lookupByRequiredIndex(requirement.requires_idx) orelse
                    invariant("a requirement edge names no solution of its module");
                const callee = try self.program.templateRefScope(self.view.view.checked_procedure_templates.templateRef(self.view.key, requirement.template));
                const subst = self.view.view.static_dispatch_plans.site_substitutions.items()[solution.root_subst.start..][0..solution.root_subst.len];
                const invoked = try self.convert(solution.solved_root);
                const call_fn = switch (requirement.invokes) {
                    .procedure => invoked,
                    .entry_wrapper => try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = invoked, .effectful = false } }),
                };
                const owned = try self.boundTypesAt(callee, subst, &.{}, call_fn);
                defer self.allocator.free(owned);
                const bound = try self.program.arena.allocator().dupe(TypeId, owned);
                try self.enterDerivedFrame(callee, bound);
                const worker = self.program.worker(callee).*;
                return if (worker.literal_scopes.len == 0) &.{} else worker.literal_scopes[0];
            },
            .use, .pattern_base => {
                const expr = edge.useExpr(self.view.view.compile_time_roots);
                // A use of a name a destructuring scheme alias binds
                // instantiates the declaration's lookup at that use.
                if (self.destructuredLookup(expr)) |lookup| {
                    const saved = self.destructured_use;
                    defer self.destructured_use = saved;
                    self.destructured_use = .{ .module = self.module, .lookup = lookup, .use = if (saved) |outer| outer.use else expr };
                    return try self.enterEdge(.{ .use = lookup });
                }
                if (self.view.view.resolved_value_refs.lookupIdByExpr(expr)) |ref_id| {
                    const record = self.view.view.resolved_value_refs.get(ref_id);
                    switch (record.ref) {
                        .local_proc => |local| {
                            const scope_id = local.dispatch_scope orelse invariant("a literal argument's edge uses a local procedure without a scheme");
                            return try self.enterLocalScopeFrame(self.view, scope_id, self.siteLocalUse(expr, self.useType(expr)));
                        },
                        inline .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc, .platform_required_proc => |ref, tag| {
                            const use = if (tag == .platform_required_proc) ref.procedure else ref;
                            const callee = switch (try self.bindingCallee(use.binding, .scope)) {
                                .worker => |worker_id| worker_id,
                                .alias => |alias| {
                                    if (tag == .platform_required_proc) invariant("a platform requirement's use is no literal argument edge");
                                    return try self.enterAliasFrame(alias, expr);
                                },
                                // A use of a callable binding instantiates
                                // its entry wrapper's scheme, as a read of a
                                // constant does.
                                .callable_eval => |eval| return try self.enterSubstitutedWorkerFrame(try self.callableEvalWrapper(eval.module, eval.template), self.siteSubstitution(expr), self.view.view.static_dispatch_plans.siteEvidence(expr) orelse &.{}, edge, .{ .value = self.useType(expr) }),
                            };
                            if (tag == .platform_required_proc) invariant("a platform requirement's use is no literal argument edge");
                            return try self.enterSubstitutedWorkerFrame(callee, self.siteSubstitution(expr), self.view.view.static_dispatch_plans.siteEvidence(expr) orelse &.{}, edge, .{ .function = self.useType(expr) });
                        },
                        // A use of a constant instantiates its entry
                        // procedure's scheme, as a read of its value does.
                        inline .top_level_const, .imported_const, .selected_hoisted_const => |ref, tag| {
                            const use = if (tag == .selected_hoisted_const) ref.const_use else ref;
                            const owner = self.program.moduleByKey(use.const_ref.artifact);
                            const eval = switch (owner.view.const_templates.get(use.const_ref).state) {
                                .eval_template => |eval| eval,
                                .reserved, .stored_const, .unimplemented => invariant("a literal argument's edge uses a constant with no entry procedure"),
                            };
                            const callee = try self.program.templateRefScope(eval.entry_template);
                            return try self.enterSubstitutedWorkerFrame(callee, self.siteSubstitution(expr), self.view.view.static_dispatch_plans.siteEvidence(expr) orelse &.{}, edge, .{ .value = self.useType(expr) });
                        },
                        .local_param, .local_value, .local_mutable_version, .pattern_binder, .platform_required_const, .platform_required_declaration, .platform_required_checked_error => invariant("a literal argument's edge uses no procedure"),
                    }
                }
                // A generalized local function's construction: the scope
                // the function owns.
                for (self.view.view.checked_procedure_templates.dispatch_scopes.items(), 0..) |scope, scope_index| {
                    if (scope.checked_expr == expr) return try self.enterLocalScopeFrame(self.view, @fromBackingInt(@intCast(scope_index)), self.siteLocalUse(expr, self.view.view.static_dispatch_plans.siteInstanceType(expr)));
                }
                invariant("a literal argument's edge is neither a use nor a construction");
            },
        }
    }

    /// A literal frame borrows the checked substitution. It has no runtime
    /// arguments, result representation, or hidden descriptor table to build.
    fn enterSubstitutedWorkerFrame(self: *Builder, callee: WorkerId, subst: []const checked.CheckedTypeId, evidence: []const static_dispatch.CheckedEvidence, edge: checked.LiteralEdge, callable: DeferredDictionaries.Callable) Allocator.Error![]const checked.LiteralRequirement {
        const target = self.program.worker(callee).*;
        const arena = self.program.arena.allocator();
        const variables = target.scheme_vars[0 .. target.scheme_vars.len - target.row_nodes.len];
        const env = try types.LazySubstitution.init(arena, target.module, variables, try self.program.keptSubstitution(callee, subst), self.module, self.env, .{ .module = target.module, .vars = &.{}, .bound = &.{} }, try self.frameRows(target.module, switch (target.key) {
            .template => |key| .{ .template = key.template },
            .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => null,
        }, evidence, callable));
        const requirements: ParamContext = .{ .module = target.module, .params = if (target.dict_scope_params.len == 0) &.{} else target.dict_scope_params[0], .env = env };
        var dictionaries = try self.deferredDictionaries(evidence, requirements, target.dictionary_params.len);
        dictionaries.declaring = callee;
        dictionaries.callable = callable;
        dictionaries.substitution = subst;
        const literal_requirements: []const checked.LiteralRequirement = if (target.literal_scopes.len == 0) &.{} else target.literal_scopes[0];
        const args = self.edgeArgs(edge);
        if (args.len != target.literal_params) invariant("an edge's literal arguments do not cover its callee's literal requirements");
        const deferred: DeferredLiterals = .{ .edge = .{ .args = args, .module = self.module, .view = self.view, .env = self.env } };
        self.module = target.module;
        self.view = self.program.module(target.module);
        self.env = env;
        try self.alias_scopes.enter(self.allocator, .{
            .params = target.dictionary_params,
            .requirements = requirements,
            .dicts = &.{},
            .literal_requirements = literal_requirements,
            .deferred = deferred,
            .deferred_dicts = dictionaries,
            .owner = try self.frameOwner(callee),
            .saved_env = self.env,
        });
        return literal_requirements;
    }

    /// A dispatch through an exact alias retains every lexical evidence frame,
    /// but substitutes none of the aliases' unrelated type arguments.
    fn enterLiteralAliasTarget(self: *Builder, node: static_dispatch.EvidenceNode, callee: WorkerId) Allocator.Error![]const checked.LiteralRequirement {
        const table = self.view.view.static_dispatch_plans;
        var alias_step = self.aliasTargetFirstStep(node);
        var subst: []const checked.CheckedTypeId = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
        var evidence = table.aliasScopeEvidence(node);
        var use_ty = node.instantiation.callableType() orelse invariant("an alias instantiation records no callable");
        while (true) {
            const env = try types.LazySubstitution.init(self.program.arena.allocator(), alias_step.module, alias_step.vars, subst, self.module, self.env, .{ .module = alias_step.module, .vars = &.{}, .bound = &.{} }, try self.aliasFrameRows(alias_step, evidence, use_ty));
            const context: ParamContext = .{ .module = alias_step.module, .params = alias_step.params, .env = env };
            var dictionaries = try self.deferredDictionaries(evidence, context, alias_step.params.len);
            dictionaries.covered = true;
            self.module = alias_step.module;
            self.view = self.program.module(alias_step.module);
            self.env = env;
            try self.alias_scopes.enter(self.allocator, .{
                .params = try self.runtimeParams(alias_step.params),
                .requirements = context,
                .dicts = &.{},
                .deferred_dicts = dictionaries,
                .saved_env = env,
            });
            const lookup = alias_step.lookup;
            use_ty = self.bodies().exprType(lookup);
            subst = self.siteSubstitution(lookup);
            evidence = self.view.view.static_dispatch_plans.siteEvidence(lookup) orelse &.{};
            const ref_id = self.view.view.resolved_value_refs.lookupIdByExpr(lookup) orelse invariant("an alias's forwarded lookup has no resolved reference");
            const ref = self.view.view.resolved_value_refs.ref(ref_id);
            switch (ref) {
                .local_proc => |local| {
                    if (!local.is_alias) invariant("an alias chain reaches a non-alias local procedure");
                    alias_step = self.localAliasStep(self.module, local.expr, local.dispatch_scope);
                },
                .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |use| switch (try self.bindingCallee(use.binding, .scope)) {
                    .alias => |alias| alias_step = self.callableEvalAliasStep(alias.module, alias.template),
                    .worker => |target| {
                        if (target != callee) invariant("an alias's forwarded lookup reaches another target");
                        return try self.enterSubstitutedWorkerFrame(callee, subst, evidence, .{ .use = lookup }, .{ .function = self.bodies().exprType(lookup) });
                    },
                    .callable_eval => invariant("an exact procedure alias reaches a computed callable"),
                },
                .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc => invariant("an alias's forwarded lookup names no procedure"),
            }
        }
    }

    /// Enter the scope of exact procedure alias `alias` as the site `site`
    /// of this body's module instantiates it. Its literal requirements are
    /// those its forwarded lookup's scheme gives it.
    fn enterAliasFrame(self: *Builder, alias: AliasCallee, site: ExprId) Allocator.Error![]const checked.LiteralRequirement {
        const alias_step = self.callableEvalAliasStep(alias.module, alias.template);
        const evidence = self.view.view.static_dispatch_plans.siteEvidence(site) orelse &.{};
        const env = try types.LazySubstitution.init(self.program.arena.allocator(), alias_step.module, alias_step.vars, self.siteSubstitution(site), self.module, self.env, .{ .module = alias_step.module, .vars = &.{}, .bound = &.{} }, try self.aliasFrameRows(alias_step, evidence, self.useType(site)));
        const requirements: ParamContext = .{ .module = alias_step.module, .params = alias_step.params, .env = env };
        const deferred_dicts = try self.deferredDictionaries(evidence, requirements, alias_step.params.len);
        const args = self.view.view.checked_procedure_templates.literalEdgeArgs(self.useEdge(site));
        if (args.len != alias_step.literal_requirements.len) invariant("an alias's use has no literal arguments for its literal_requirements");
        const deferred: DeferredLiterals = .{ .edge = .{ .args = args, .module = self.module, .view = self.view, .env = self.env } };
        self.module = alias_step.module;
        self.view = self.program.module(alias_step.module);
        self.env = env;
        try self.alias_scopes.enter(self.allocator, .{
            .params = try self.runtimeParams(alias_step.params),
            .requirements = requirements,
            .dicts = &.{},
            .literal_requirements = alias_step.literal_requirements,
            .deferred = deferred,
            .deferred_dicts = deferred_dicts,
            .saved_env = self.env,
        });
        return alias_step.literal_requirements;
    }

    /// The type a use `expr` instantiates its scheme at: its own, or, at a use
    /// of a name a destructuring scheme alias binds, the type that use gives
    /// the declaration's lookup.
    fn useType(self: *const Builder, expr: ExprId) checked.CheckedTypeId {
        if (self.destructured_use) |destructured| {
            if (destructured.module == self.module and destructured.lookup == expr) {
                if (self.view.view.static_dispatch_plans.destructuredUseInstanceType(destructured.use)) |ty| return ty;
            }
        }
        return self.bodies().exprType(expr);
    }

    /// The row nodes of the scheme `source` of `module`, each at the whole
    /// value an edge of this body instantiating the scheme at `callable`, with
    /// `evidence` for its requirements, gives it
    /// (`types.LazySubstitution.rows`).
    fn frameRows(self: *Builder, module: ModuleIndex, source: ?lower.SchemeSource, evidence: []const static_dispatch.CheckedEvidence, callable: DeferredDictionaries.Callable) Allocator.Error!types.Env {
        const none: types.Env = .{ .module = module, .vars = &.{}, .bound = &.{} };
        const frame = try self.program.frameScheme(module, source orelse return none);
        if (frame.checked_nodes.len == 0) return none;
        const scope = &frame.scope;
        const captured = try self.allocator.alloc(lower.Related, scope.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        const pair: ?[2]TypeId = switch (callable) {
            .none => null,
            .function => |ty| .{ scope.fn_ty, try self.convert(ty) },
            .value => |ty| .{ self.program.functionResult(scope.fn_ty), try self.convert(ty) },
        };
        if (pair) |roots| self.allocator.free(try self.program.relateVariablesCapturing(self.allocator, &.{roots}, scope.vars.len, null, scope.row_nodes, captured));
        _ = try self.captureThroughEvidence(.{ .module = module, .vars = scope.vars, .row_nodes = scope.row_nodes, .params = frame.params }, evidence, captured);
        const arena = self.program.arena.allocator();
        var nodes: std.ArrayList(checked.CheckedTypeId) = .empty;
        var wholes: std.ArrayList(TypeId) = .empty;
        for (frame.checked_nodes) |node| {
            const ty = captured[node.node].get() orelse continue;
            try nodes.append(arena, node.ty);
            try wholes.append(arena, ty);
        }
        return try self.program.indexedEnv(module, nodes.items, wholes.items);
    }

    /// `frameRows` of the scheme of alias `alias_step` at a use of type
    /// `use_ty`: an alias bound by a root's entry wrapper is the value the
    /// wrapper returns.
    fn aliasFrameRows(self: *Builder, alias_step: AliasStep, evidence: []const static_dispatch.CheckedEvidence, use_ty: checked.CheckedTypeId) Allocator.Error!types.Env {
        const source = alias_step.scheme orelse return try self.frameRows(alias_step.module, null, evidence, .none);
        return try self.frameRows(alias_step.module, source, evidence, switch (source) {
            .template => .{ .value = use_ty },
            .scope => .{ .function = use_ty },
        });
    }

    /// What an edge that instantiates a generalized local recorded for it,
    /// read in the scope holding the edge.
    const LocalFrameUse = struct {
        subst: []const checked.CheckedTypeId,
        evidence: []const static_dispatch.CheckedEvidence,
        args: []const checked.LiteralArgSource,
        /// The type the edge instantiates the local's scheme at, where
        /// checking recorded one.
        use_ty: ?checked.CheckedTypeId,
    };

    /// The use or construction `site` makes of a generalized local, at type
    /// `use_ty`.
    fn siteLocalUse(self: *Builder, site: ExprId, use_ty: ?checked.CheckedTypeId) LocalFrameUse {
        return .{
            .subst = self.siteSubstitution(site),
            .evidence = self.view.view.static_dispatch_plans.siteEvidence(site) orelse &.{},
            .args = self.view.view.checked_procedure_templates.literalEdgeArgs(self.useEdge(site)),
            .use_ty = use_ty,
        };
    }

    /// Enter the frame of the generalized local scope `scope_id` of module
    /// `declaring` as `use` instantiates it, inside the frame of the scope
    /// declaring the local.
    fn enterLocalScopeFrame(self: *Builder, declaring: *const types.ModuleView, scope_id: checked.DispatchScopeId, use: LocalFrameUse) Allocator.Error![]const checked.LiteralRequirement {
        const arena = self.program.arena.allocator();
        const scheme = try self.program.localScheme(declaring.index, scope_id);
        const context: ParamContext = .{
            .module = declaring.index,
            .params = scheme.params,
            .env = try types.LazySubstitution.init(arena, declaring.index, scheme.scheme_vars, use.subst, self.module, self.env, self.env, try self.frameRows(declaring.index, .{ .scope = scope_id }, use.evidence, if (use.use_ty) |ty| .{ .function = ty } else .none)),
        };
        const deferred_dicts = try self.deferredDictionaries(use.evidence, context, scheme.dictionaries.len);
        if (use.args.len != scheme.literal_requirements.len) invariant("a local scope's use has no literal arguments for its literal_requirements");
        const deferred: DeferredLiterals = .{ .edge = .{ .args = use.args, .module = self.module, .view = self.view, .env = self.env } };
        const holder = self.alias_scopes.innermost;
        self.module = declaring.index;
        self.view = declaring;
        self.env = context.env;
        const enclosing = try self.declaringFrame(scope_id);
        self.alias_scopes.innermost = holder;
        try self.alias_scopes.enterWithin(self.allocator, .{
            .params = scheme.dictionaries,
            .requirements = context,
            .dicts = &.{},
            .literal_requirements = scheme.literal_requirements,
            .deferred = deferred,
            .deferred_dicts = deferred_dicts,
            .owner = .{ .local = .{ .module = declaring.index, .scope = scope_id } },
            .saved_env = self.env,
        }, enclosing);
        return scheme.literal_requirements;
    }

    /// The position of the literal chain frame of the scope that declares
    /// generalized local `scope_id` of this body's module, whose instance's
    /// types are this body's. Each enclosing scope the chain has not entered
    /// (one the local's type or value left, or one no literal of which was
    /// followed) is entered here at those types, its dictionaries derived
    /// from them.
    fn declaringFrame(self: *Builder, scope_id: checked.DispatchScopeId) Allocator.Error!?u32 {
        const templates = self.view.view.checked_procedure_templates;
        const scopes = templates.dispatch_scopes.items();
        // A local alias is used only within its own template.
        const expr = scopes[@backingInt(scope_id)].checked_expr;
        const owner: ?TemplateKey = switch (self.bodies().exprDataKind(expr)) {
            .lambda, .closure => try self.localProcOwnerTemplate(self.localProcLambda(expr)),
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => null,
        };
        var unentered: std.ArrayList(checked.DispatchScopeId) = .empty;
        defer unentered.deinit(self.allocator);
        var wanted = scopes[@backingInt(scope_id)].parent;
        while (true) {
            if (self.chainFrame(owner, wanted)) |position| {
                self.alias_scopes.innermost = position;
                break;
            }
            const parent = wanted.get() orelse {
                if (owner) |key| {
                    const params = templates.evidenceParams(&templates.templates.items()[@backingInt(key.template)]);
                    try self.enterTypedFrame(.{ .template = key }, params);
                }
                break;
            };
            try unentered.append(self.allocator, parent);
            wanted = scopes[@backingInt(parent)].parent;
        }
        while (unentered.pop()) |parent| try self.enterTypedFrame(.{ .local = .{ .module = self.module, .scope = parent } }, self.scopeParams(parent));
        return self.alias_scopes.innermost;
    }

    /// Enter the frame of the scope `owner`, whose requirements are `params`,
    /// at this body's types, with dictionaries derived from those types.
    fn enterTypedFrame(self: *Builder, owner: FrameOwner, params: []const static_dispatch.EvidenceParamRecord) Allocator.Error!void {
        const context: ParamContext = .{ .module = self.module, .params = params, .env = self.env };
        try self.alias_scopes.enter(self.allocator, .{
            .params = try self.runtimeParams(params),
            .requirements = context,
            .dicts = &.{},
            .deferred_dicts = try self.deferredDictionaries(&.{}, context, params.len),
            .owner = owner,
            .saved_env = self.env,
        });
    }

    /// The position of the literal chain frame in reach that is an instance
    /// of generalized local `wanted` of this body's module, or for none of
    /// template `owner`, a null `owner` being the innermost entered
    /// template's.
    fn chainFrame(self: *const Builder, owner: ?TemplateKey, wanted: EnclosingLocal) ?u32 {
        const first = self.foreign_scopes orelse 0;
        var next = self.alias_scopes.innermost;
        while (next) |position| {
            const entered = self.alias_scopes.entries.items[position];
            if (entered.height <= first) return null;
            switch (entered.scope.owner) {
                .template => |template| {
                    if (wanted != .none) return null;
                    const key = owner orelse return position;
                    return if (template.module == key.module and template.template == key.template) position else null;
                },
                .local => |local| if (wanted.get()) |scope_id| {
                    if (local.module == self.module and local.scope == scope_id) return position;
                },
                .alias => {},
            }
            next = entered.enclosing;
        }
        return null;
    }

    /// The scope worker `id`'s own scheme is.
    fn frameOwner(self: *Builder, id: WorkerId) Allocator.Error!FrameOwner {
        return switch (self.program.worker(id).key) {
            .template => |key| .{ .template = .{ .module = key.module, .template = key.template } },
            .lambda => |key| if (try self.program.localScope(key.module, key.expr)) |scope_id| .{ .local = .{ .module = key.module, .scope = scope_id } } else .alias,
            .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => .alias,
        };
    }

    /// Enter the own scope of `owner` (a worker of a literal thunk's target
    /// chain) at the types `bound`, its dictionaries and literal arguments
    /// derived from those types.
    fn enterDerivedFrame(self: *Builder, owner: WorkerId, bound: []const TypeId) Allocator.Error!void {
        const worker = self.program.worker(owner).*;
        const requirements: ParamContext = .{
            .module = worker.module,
            .params = if (worker.dict_scope_params.len == 0) &.{} else worker.dict_scope_params[0],
            .env = try self.program.frameEnv(owner, bound),
        };
        self.module = worker.module;
        self.view = self.program.module(worker.module);
        self.env = requirements.env;
        const literal_requirements: []const checked.LiteralRequirement = if (worker.literal_scopes.len == 0) &.{} else worker.literal_scopes[0];
        const params: []const u32 = if (worker.dict_scopes.len == 0) &.{} else worker.dict_scopes[0];
        try self.alias_scopes.enter(self.allocator, .{
            .params = params,
            .requirements = requirements,
            .dicts = &.{},
            .literal_requirements = literal_requirements,
            .deferred = .{ .thunks = .{ .owner = owner, .bound = bound } },
            .deferred_dicts = try self.deferredDictionaries(&.{}, requirements, params.len),
            .owner = try self.frameOwner(owner),
            .saved_env = self.env,
        });
    }

    pub fn restoreConversionRoot(self: *Builder, root_id: checked.ComptimeRootId, at: LiteralAt, kind: LIR.LiteralRejectionKind, plan_id: ?static_dispatch.StaticDispatchPlanId) Allocator.Error!void {
        switch (self.view.view.compile_time_roots.root(root_id).payloadFor(.boxy)) {
            .const_node => |node| try self.push(.{ .restore = .{ .source = .{ .module = self.module }, .node = node, .ty = try self.literalType(at), .root = root_id } }),
            // The literal converts where it is reached: as the root's own
            // evaluation, or at a site no evaluation converts (a literal in
            // a branch). Any other body of the compile-time program
            // evaluating the root reads the value from the root's slot once
            // it completes.
            .pending, .unevaluated => if ((self.own_root != null and self.own_root.? == root_id) or !self.program.evaluatesRoot(self.module, root_id))
                try self.lowerLiteralConversion(at.node(), kind, plan_id orelse invariant("a literal with a conversion root has no conversion plan"), try self.literalType(at))
            else
                try self.pendingValueRead(self.module, root_id, try self.literalType(at)),
            inline .fn_value, .discarded, .expect, .runtime => |_, tag| invariantFmt("a literal conversion root holding {s} reached runtime lowering", .{@tagName(tag)}),
        }
    }

    pub fn lowerInterpolation(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const plan_id = self.bodies().dispatchPlan(@backingInt(expr_id)) orelse invariant("an interpolation has no checked conversion plan");
        const plan = self.dispatchPlan(plan_id);
        switch (plan.resolution) {
            .direct_closed, .direct_parametric, .evidence_dependent => {},
            .checked_error => {
                try self.emitDispatchCrash(.checked_error);
                return try self.pushValue(try self.localOf(try self.exprType(expr_id), .frame));
            },
            .@"unreachable" => {
                try self.emitDispatchCrash(.unreachable_value);
                return try self.pushValue(try self.localOf(try self.exprType(expr_id), .frame));
            },
            .structural, .direct_pending => invariant("an interpolation's conversion plan has no callable resolution"),
        }
        // A `Str` literal: its segments and values are written once by
        // `str_from_parts`, exactly as a literal the checker already proved
        // to be `Str` is, and the assembler is not called.
        const dispatcher_is_str = switch (self.program.store.get(try self.convert(plan.dispatcher_ty))) {
            .primitive => |primitive| primitive == .str,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => false,
        };
        if (dispatcher_is_str) {
            const interpolation = self.bodies().exprDataOf(expr_id, .interpolation);
            try self.push(.{ .finish_str_from_parts = .{ .expr = expr_id, .count = @intCast(interpolation.valueCount()), .result = try self.exprType(expr_id) } });
            var index = interpolation.valueCount();
            while (index > 0) {
                index -= 1;
                try self.push(.{ .expr = interpolation.value(index) });
            }
            return;
        }
        const try_ty = switch (self.program.store.get(try self.dispatchCallable(plan.resolution, plan.callable_ty))) {
            .function => |function| function.ret,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("an interpolation's conversion type is not a function type"),
        };
        // The conversion produces the assembler: the interpolation's literal
        // argument, or, where its type is fixed, its conversion root's
        // value (design.md "Literal Arguments").
        const assembler_ty = try self.tryOkPayload(try_ty);
        try self.push(.{ .finish_interpolation = expr_id });
        switch (plan.resolution) {
            .direct_closed => try self.lowerLiteralConversion(@backingInt(expr_id), .interpolation, plan_id, assembler_ty),
            .direct_parametric, .evidence_dependent => try self.lowerInstanceLiteral(@backingInt(expr_id), assembler_ty),
            .checked_error, .@"unreachable", .structural, .direct_pending => unreachable, // handled above
        }
    }

    /// The `Ok` payload type of the `Try` type `try_ty`.
    fn tryOkPayload(self: *Builder, try_ty: TypeId) Allocator.Error!TypeId {
        const store = &self.program.store;
        const ok = try store.internName("Ok");
        const union_ty = switch (store.get(try self.structuralType(try_ty))) {
            .tag_union => |union_ty| union_ty,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a conversion's Try type is not a tag union"),
        };
        for (store.tagSpan(union_ty.tags)) |tag| {
            if (tag.name == ok and tag.payloads.len == 1) return store.span(tag.payloads)[0];
        }
        invariant("a conversion's Try type has no Ok payload");
    }

    pub fn finishInterpolation(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const assembler = self.popValue();
        const interpolation = self.bodies().exprDataOf(expr_id, .interpolation);
        const assembler_ty = try self.convert(self.bodies().interpolationAssemblerType(expr_id));
        const plan = self.bodies().iteratorForPlan(@backingInt(expr_id)) orelse invariant("an interpolation has no checked iterator plan");
        // The values are lowered after the assembler, in order.
        try self.push(.{ .finish_interpolation_call = .{ .assembler = assembler, .assembler_ty = assembler_ty, .plan = plan, .count = @intCast(interpolation.valueCount()), .result = try self.exprType(expr_id) } });
        var index = interpolation.valueCount();
        while (index > 0) {
            index -= 1;
            try self.push(.{ .expr = interpolation.value(index) });
        }
    }

    /// The `Numeral` value `from_numeral` receives for `literal`, at the
    /// argument type `ty`: `Literal({ is_negative, digits_before_pt,
    /// digits_after_pt, digits_after_pt_count })`.
    pub fn numeralArgument(self: *Builder, literal: NumeralLiteral, ty: TypeId) Allocator.Error!LocalId {
        const store = &self.program.store;
        const backing = try self.structuralType(ty);
        const name = try store.internName("Literal");
        const variant = try self.closedVariant(backing, name);
        if (variant.payloads.len != 1) invariant("the Numeral Literal tag does not carry one record");
        const record_ty = try self.structuralType(variant.payloads[0]);
        const fields = switch (store.get(record_ty)) {
            .record => |record| try self.allocator.dupe(types.Field, store.fieldSpan(record.fields)),
            .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("the Numeral Literal payload is not a record"),
        };
        defer self.allocator.free(fields);
        const env = self.view.view.module_env;
        const values = try self.allocator.alloc(LocalId, fields.len);
        defer self.allocator.free(values);
        for (fields, values) |field, *value| {
            const label = store.nameText(field.name);
            value.* = if (std.mem.eql(u8, label, "is_negative"))
                try self.boolValue(literal.isNegative())
            else if (std.mem.eql(u8, label, "digits_before_pt"))
                try self.byteList(env.numeralDigitsBefore(literal), field.ty)
            else if (std.mem.eql(u8, label, "digits_after_pt"))
                try self.byteList(env.numeralDigitsAfter(literal), field.ty)
            else if (std.mem.eql(u8, label, "digits_after_pt_count"))
                try self.intValue(literal.after_decimal_digit_count, field.ty)
            else
                invariant("the Numeral record has an unexpected field");
        }
        const record = try self.buildStruct(record_ty, values);
        return try self.buildTag(backing, name, &.{record});
    }

    /// A `List(U8)` (at `ty`) of `bytes`.
    pub fn byteList(self: *Builder, bytes: []const u8, ty: TypeId) Allocator.Error!LocalId {
        const elems = try self.allocator.alloc(LocalId, bytes.len);
        defer self.allocator.free(elems);
        for (bytes, elems) |byte, *elem| {
            elem.* = try self.closedLocal(.u8);
            try self.emitLinear(.{ .assign_literal = .{ .target = elem.*, .value = .{ .i64_literal = .{ .value = byte, .layout_idx = .u8 } }, .next = undefined } });
        }
        const list = try self.localOf(ty, .frame);
        try self.emitLinear(.{ .assign_list = .{ .target = list, .elems = try self.store.addLocalSpan(elems), .next = undefined } });
        return list;
    }

    /// An integer of the builtin integer type `ty`.
    pub fn intValue(self: *Builder, value: u64, ty: TypeId) Allocator.Error!LocalId {
        const primitive = switch (self.program.store.get(ty)) {
            .primitive => |primitive| primitive,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("an integer field's type is not a primitive"),
        };
        const prim_layout = @import("layouts.zig").primitiveLayout(primitive);
        const local = try self.closedLocal(prim_layout);
        const literal: LIR.LiteralValue = switch (primitive) {
            .u128, .i128 => .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = value, .layout_idx = prim_layout }) },
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .{ .i64_literal = .{ .value = @bitCast(value), .layout_idx = prim_layout } },
        };
        try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = literal, .next = undefined } });
        return local;
    }

    pub fn resolvedRef(self: *const Builder, id: checked.ResolvedValueRefId) checked.ResolvedValueRefRecord {
        return self.view.view.resolved_value_refs.get(id);
    }

    pub fn lowerLookupLocal(self: *Builder, expr_id: ExprId, pattern: PatternId, resolved: ?checked.ResolvedValueRefId) Allocator.Error!void {
        if (resolved) |id| return try self.lowerResolvedValue(expr_id, self.resolvedRef(id).ref);
        try self.pushValue(self.binders.get(pattern) orelse invariant("a local lookup named a binder this body never bound"));
    }

    pub fn lowerLookupExternal(self: *Builder, expr_id: ExprId, resolved: checked.ResolvedValueRefId) Allocator.Error!void {
        try self.lowerResolvedValue(expr_id, self.resolvedRef(resolved).ref);
    }

    /// The value a lookup `expr_id` resolved to `ref` reads.
    fn lowerResolvedValue(self: *Builder, expr_id: ExprId, ref: checked.ResolvedValueRef) Allocator.Error!void {
        try self.lowerResolvedValueAt(expr_id, ref, null);
    }

    /// `lowerResolvedValue` with a procedure the lookup names used at the
    /// function type `at`: for the forwarded lookup of a generalized scheme
    /// alias, the type of the alias's use, which is the lookup's at that use
    /// (`lowerAliasUse`), and otherwise (null) the lookup's own type.
    fn lowerResolvedValueAt(self: *Builder, expr_id: ExprId, ref: checked.ResolvedValueRef, at: ?TypeId) Allocator.Error!void {
        switch (ref) {
            .local_param, .local_value, .pattern_binder, .local_mutable_version => |binding| {
                if (self.bodies().index().destructuredAliasDecl(binding.binder)) |decl| return try self.lowerDestructuredAliasUse(expr_id, binding.binder, decl);
                return try self.pushValue(self.binders.get(binding.binder) orelse invariant("a local lookup named a binder this body never bound"));
            },
            .top_level_const, .imported_const => |use| return try self.restoreConstUse(expr_id, use, false, try self.constReadType(expr_id)),
            // A local binding compile-time evaluation hoisted is read as the
            // constant it stored; the root computing that constant reads
            // the binding its own body bound.
            .selected_hoisted_const => |selected| {
                if (self.own_root) |own| if (self.hoistedRootOfConstRef(selected.const_use.const_ref) == own) {
                    return try self.pushValue(self.binders.get(selected.local.binder) orelse invariant("a hoisted root's own binding was read before its body bound it"));
                };
                return try self.restoreConstUse(expr_id, selected.const_use, false, try self.constReadType(expr_id));
            },
            .local_proc => |local| {
                if (local.is_alias) {
                    if (self.binders.get(local.binder)) |value| return try self.pushValue(value);
                    return try self.lowerAliasUse(expr_id, local, at orelse try self.exprType(expr_id));
                }
                return try self.pushValue(try self.localProcUseValue(expr_id, local, at orelse try self.exprType(expr_id)));
            },
            .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |use| return try self.procedureValue(expr_id, use, null, at orelse try self.exprType(expr_id)),
            .platform_required_proc => |required| return try self.procedureValue(expr_id, required.procedure, required, at orelse try self.exprType(expr_id)),
            .platform_required_const => |required| return try self.restoreConstUse(expr_id, required.const_use, true, try self.constReadType(expr_id)),
            .platform_required_checked_error => return try self.crashValue("runtime error", at orelse try self.exprType(expr_id)),
            .platform_required_declaration => invariant("a platform requirement reached lowering unpaired with its app binding"),
        }
    }

    /// A use `expr_id` of `binder`, which the destructuring scheme alias
    /// declaration `stmt_id` binds: the declaration lowered as this use
    /// instantiates it, and the value it then binds to `binder`. The
    /// declaration's variables are those of its pattern's type that this
    /// body's scope does not bind; each takes the type the use's type gives
    /// it through the binder's type, and one the binder's type does not
    /// mention seals as a variable no use relates. The declaration's lookup
    /// resolves its own requirements at those types.
    fn lowerDestructuredAliasUse(self: *Builder, expr_id: ExprId, binder: BinderId, stmt_id: StatementId) Allocator.Error!void {
        const decl = switch (self.bodies().statementData(stmt_id)) {
            .decl => |decl| decl,
            .promoted_proc, .var_, .var_uninitialized, .reassign, .crash, .dbg, .expr, .expect, .for_, .while_, .infinite_loop, .breakable_loop, .break_, .return_, .rejected_method_decl, .import_, .alias_decl, .where_alias_decl, .nominal_decl, .type_anno, .type_var_alias, .runtime_error => invariant("a destructured alias binder's declaration is not a declaration"),
        };
        const converter = self.program.converter();
        const arena = self.program.arena.allocator();
        const mentioned = try converter.typeVariables(arena, self.module, self.bodies().patternType(decl.pattern));
        var own: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer own.deinit(self.allocator);
        for (mentioned) |variable| {
            if (std.mem.findScalar(checked.CheckedTypeId, self.env.vars, variable) == null) try own.append(self.allocator, variable);
        }
        const outer_count = self.env.vars.len;
        const vars = try std.mem.concat(arena, checked.CheckedTypeId, &.{ own.items, self.env.vars });
        const generic_bound = try self.allocator.alloc(TypeId, vars.len);
        defer self.allocator.free(generic_bound);
        for (generic_bound[0..own.items.len], 0..) |*slot, index| slot.* = try self.program.store.variable(@intCast(outer_count + index));
        for (generic_bound[own.items.len..], 0..) |*slot, index| slot.* = try self.program.store.variable(@intCast(index));
        const generic_binder = try converter.convert(self.module, self.bodies().patternType(binder), .{ .module = self.module, .vars = vars, .bound = generic_bound });
        const related = try self.relateVariablesPartial(&.{.{ generic_binder, try self.exprType(expr_id) }}, outer_count + own.items.len);
        defer self.allocator.free(related);
        const bound = try arena.alloc(TypeId, vars.len);
        for (bound[0..own.items.len], related[outer_count..], own.items) |*slot, ty, variable| {
            slot.* = ty.get() orelse try converter.sealedScheme(self.module, variable);
        }
        @memcpy(bound[own.items.len..], self.env.bound);
        try self.push(.{ .restore_env = self.env });
        self.env = .{ .module = self.module, .vars = vars, .bound = bound };
        // A use nested in an outer destructured use's declaration is
        // instantiated at the outer use, whose edge composes both.
        const outer_use = self.destructured_use;
        try self.push(.{ .restore_destructured_use = outer_use });
        self.destructured_use = .{
            .module = self.module,
            .lookup = decl.expr,
            .use = if (outer_use) |outer| outer.use else expr_id,
        };
        try self.push(.{ .read_binder = binder });
        try self.push(.{ .bind = .{ .pattern = decl.pattern, .ty = try self.valueType(decl.expr) } });
        try self.push(.{ .expr = decl.expr });
    }

    /// A use `expr_id`, at function type `use_ty`, of a scheme alias with a
    /// generalized scheme (one without is bound where it is declared): its
    /// right-hand side lowered in the alias's scope as this use instantiates
    /// it (its variables bound to the use's types, its
    /// dictionaries to the use's evidence). The right-hand side is the
    /// alias's forwarded lookup, whose type is the alias's own: at this use
    /// it is `use_ty`, so the procedure it names is used at `use_ty`, and
    /// each row node of that procedure takes the type at its position there
    /// (design.md "Procedure Aliases").
    fn lowerAliasUse(self: *Builder, expr_id: ExprId, local: checked.LocalProcedureBinding, use_ty: TypeId) Allocator.Error!void {
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) {
            std.debug.print("boxy-work: alias use module={d} alias={d} type={d}\n", .{ @backingInt(self.module), @backingInt(local.expr), @backingInt(use_ty) });
        }
        const evidence = self.view.view.static_dispatch_plans.siteEvidence(expr_id) orelse &.{};
        const alias = try self.localAliasDeclaration(.{ .worker = self.worker_id }, local, use_ty, self.siteSubstitution(expr_id), evidence, .{ .use = expr_id });
        try self.enterLocalAliasScope(alias);
        try self.push(.leave_alias_scope);
        try self.push(.{ .forwarded_lookup = .{ .expr = local.expr, .ty = use_ty } });
    }

    /// The declaration context of the scope of scheme alias `local` as its
    /// use at function type `use_ty` in the entered scope `holder`
    /// instantiates it, with `subst` over its variables, `evidence` for its
    /// requirements, and `edge` supplying its literal arguments. A captured
    /// codec requirement the alias's lookup hands on has a codec that calls
    /// local procedures of the procedure the lookup reaches, built from the
    /// instance it reaches there (`forwardedDeclaration`).
    fn localAliasDeclaration(self: *Builder, holder: LexicalScope, local: checked.LocalProcedureBinding, use_ty: TypeId, subst: []const checked.CheckedTypeId, evidence: []const static_dispatch.CheckedEvidence, edge: checked.LiteralEdge) Allocator.Error!*Declaration {
        const arena = self.program.arena.allocator();
        const scope_id = local.dispatch_scope orelse invariant("an alias without a generalized scheme is bound where it is declared");
        const scheme = try self.localScheme(scope_id);
        const declared: lower.DeclaredScheme = .{
            .scheme = scheme,
            .scope = try self.program.rowScope(self.module, self.env.vars, scheme.scheme_vars, scheme.named_row_nodes, self.bodies().exprType(local.expr), scheme.params),
        };
        const instance = try self.instantiateLocal(&declared, .{ .vars = self.env.vars, .bound = self.env.bound, .row_nodes = self.lexicalRowNodes(holder) }, .{ .use_ty = use_ty, .subst = subst, .evidence = evidence, .site = self.readingScope() });
        const literals = try arena.alloc(Word, scheme.literal_requirements.len);
        try self.fillLiteralArgs(null, edge, literals);
        const context = self.localParamContext(scheme, instance);
        return try self.scopeDeclaration(
            .{ .local_alias = .{ .scheme = scheme, .lookup = local.expr, .ty = use_ty, .context = context, .literals = literals, .holder = holder } },
            lexicalWorker(holder),
            instance.ownTypes(),
            scheme.dictionaries.len,
            .{ .descs = &.{}, .literals = literals },
            .{ .local_use = .{ .evidence = evidence, .context = context, .view = null, .site = self.readingScope() } },
        );
    }

    /// Enter the scope of a local scheme alias, `alias`'s, in the scope that
    /// holds its use. A dictionary still being built is its reserved recipe.
    fn enterLocalAliasScope(self: *Builder, alias: *Declaration) Allocator.Error!void {
        const scope = &alias.scope.local_alias;
        try self.alias_scopes.enter(self.allocator, .{
            .params = scope.scheme.dictionaries,
            .requirements = scope.context,
            .dicts = try self.declarationDictionaries(alias),
            .literals = scope.literals,
            .literal_requirements = scope.scheme.literal_requirements,
            .saved_env = self.env,
        });
        self.env = scope.context.env;
    }

    /// The function value a use `expr_id` of a local procedure denotes. A
    /// generalized local procedure whose calls pass its own scheme's
    /// instantiation is, as a value, instantiated where it is used: the
    /// value captures the use's descriptors and dictionaries of its scheme.
    pub fn localProcUseValue(self: *Builder, expr_id: ExprId, local: checked.LocalProcedureBinding, use_ty: TypeId) Allocator.Error!LocalId {
        // A use checking recorded no evidence for (one inside a rejected
        // expression, evaluated only for its effects) resolves the
        // procedure's dictionaries from its types.
        return try self.localProcInstanceValue(local, use_ty, self.view.view.static_dispatch_plans.siteEvidence(expr_id), .{ .use = expr_id }, self.siteSubstitution(expr_id), null);
    }

    /// What the function value of a local procedure at one use packs: the
    /// procedure's worker, the values it captures and their types, then its
    /// table's inputs (`Tables.InputLayout`). A generalized procedure instantiated at the use has the
    /// procedure's type there, `own_ty`, which the use's own type `use_ty`
    /// may store differently.
    pub const LocalProcClosure = struct {
        callee: WorkerId,
        values: []const LocalId,
        capture_types: []const TypeId,
        /// The callee's table's inputs; none for a procedure whose calls
        /// pass its table (`Program.perCall`).
        inputs: []const Word,
        /// The declaring worker's table, which a call passing the callee's
        /// table gives it.
        scope_table: ?Word,
        adapt: ?struct { own_ty: TypeId, use_ty: TypeId } = null,
        /// Static methods capture only other checked local procedures. Their
        /// edges are traversed after reserving the callable, never as LIR values.
        static_scope: ?LocalProcScope = null,
    };

    const StaticCallable = struct {
        closure: LocalProcClosure,
        inputs: []const Word,
        recipe: Tables.RecipeId,
    };

    /// The function value of local procedure `local` used at the function
    /// type `use_ty`, whose own scheme's dictionaries `evidence` supplies
    /// (or, when null, each dispatcher's type resolves). `edge` is the
    /// checked edge the use is (design.md "Literal Arguments"), whose literal
    /// arguments the procedure's own scheme's literal requirements take;
    /// null derives them from the use's types, as the dictionaries are
    /// derived when `evidence` is null. `subst` is the use's checked
    /// instantiation of the procedure's scheme, when it recorded one, for
    /// the variables its type does not relate. `site` owns the evidence and
    /// substitution when a dispatch selects an imported body-local method.
    pub fn localProcInstanceValue(self: *Builder, local: checked.LocalProcedureBinding, use_ty: TypeId, evidence: ?[]const static_dispatch.CheckedEvidence, edge: ?checked.LiteralEdge, subst: []const checked.CheckedTypeId, site: ?*const types.ModuleView) Allocator.Error!LocalId {
        const closure = (try self.localProcClosureAt(local, use_ty, evidence, edge, subst, site, false)) orelse return try self.localProcValue(local);
        const inputs = closure.inputs;
        const packed_closure = if (try self.allClosed(closure.capture_types))
            try self.packClosure(closure.callee, closure.values, closure.capture_types, inputs)
        else
            try self.packDynamicClosure(closure.callee, closure.values, closure.capture_types, inputs);
        const adapt = closure.adapt orelse return packed_closure;
        return try self.adaptValue(packed_closure, adapt.own_ty, adapt.use_ty);
    }

    /// The function value of local procedure `local` at the function type
    /// `use_ty` as an immortal callable: a method declared in a function
    /// body, which captures no values, as a descriptor's override or a
    /// dictionary holds it. `localProcInstanceValue` gives its arguments.
    pub fn localProcWord(self: *Builder, local: checked.LocalProcedureBinding, use_ty: TypeId, evidence: ?[]const static_dispatch.CheckedEvidence, edge: ?checked.LiteralEdge, subst: []const checked.CheckedTypeId, site: ?*const types.ModuleView) Allocator.Error!Word {
        const closure = (try self.localProcClosureAt(local, use_ty, evidence, edge, subst, site, true)) orelse try self.localProcClosureWithCaptures(local, true);
        return .{ .recipe = try self.immortalRecipe(closure) };
    }

    /// The immortal callable recipe of `closure`, adapted to its use's type.
    fn immortalRecipe(self: *Builder, closure: LocalProcClosure) Allocator.Error!Tables.RecipeId {
        if (closure.values.len != 0) invariant("an immortal function value captures a value, which methods never do");
        if (self.program.worker(closure.callee).direct) invariant("a function value was built of a local procedure only direct calls reach");
        const scope = closure.static_scope orelse invariant("a static callable has no producer capture context");
        const arena = self.program.arena.allocator();
        const inputs = closure.inputs;
        for (self.static_callables.items) |active| {
            if (active.closure.callee != closure.callee or active.closure.static_scope.?.declaration != scope.declaration or
                !std.meta.eql(active.closure.adapt, closure.adapt) or !std.mem.eql(TypeId, active.closure.capture_types, closure.capture_types) or
                active.inputs.len != inputs.len) continue;
            const same_inputs = for (active.inputs, inputs) |a, b| {
                if (!std.meta.eql(a, b)) break false;
            } else true;
            if (same_inputs) return active.recipe;
        }
        const reserved = try self.recipes.reserve();
        try self.static_callables.append(self.allocator, .{ .closure = closure, .inputs = inputs, .recipe = reserved });
        defer _ = self.static_callables.pop();
        const worker = self.program.worker(closure.callee).*;
        const has_table = !self.program.perCall(closure.callee) and inputs.len != 0;
        const captures = try arena.alloc(Word, worker.captures.len + @intFromBool(has_table));
        for (worker.captures, closure.capture_types, captures[0..worker.captures.len]) |capture, ty, *word| {
            const local = (try self.program.localProcBinding(self.module, capture.pattern)) orelse
                invariant("an immortal local method captures invocation-specific data rather than a local procedure");
            const use_ty = try self.program.substitute(self.allocator, ty, scope.bound);
            word.* = try self.localProcWord(local, use_ty, null, null, &.{}, null);
        }
        if (has_table) captures[worker.captures.len] = try self.tableWord(closure.callee, inputs);
        const callable = try self.recipes.intern(.{ .callable = .{ .entry = closure.callee, .captures = captures } });
        const result = if (closure.adapt) |adapt| switch (try self.adaptDictionary(.{ .recipe = callable }, adapt.own_ty, adapt.use_ty)) {
            .recipe => |id| id,
            .static => invariant("an adapted recipe became static"),
        } else callable;
        self.recipes.setSame(reserved, result);
        return reserved;
    }

    /// `localProcInstanceValue`'s closure for a generalized local procedure
    /// whose calls pass its own scheme's instantiation, instantiated at the
    /// use; null for any other local procedure, whose function value is the
    /// one its declaration bound (`localProcClosure`).
    fn localProcClosureAt(self: *Builder, local: checked.LocalProcedureBinding, use_ty: TypeId, evidence: ?[]const static_dispatch.CheckedEvidence, edge: ?checked.LiteralEdge, subst: []const checked.CheckedTypeId, site: ?*const types.ModuleView, comptime static_captures: bool) Allocator.Error!?LocalProcClosure {
        const arena = self.program.arena.allocator();
        const lambda_expr = switch (self.bodies().exprDataKind(local.expr)) {
            .lambda => local.expr,
            .closure => self.bodies().exprDataOf(local.expr, .closure).lambda,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a local procedure's expression is not a lambda or closure"),
        };
        const scope_id = (try self.program.localScope(self.module, lambda_expr)) orelse return null;
        const scheme = try self.localScheme(scope_id);
        if (!scheme.per_call or scheme.isEmpty()) return null;
        const scope = try self.localProcWorker(local, try self.localProcDeclaration(lambda_expr));
        const scope_worker = scope.declaring;
        const declaring = self.program.worker(scope_worker).*;
        const per_call_worker = self.program.worker(scope.worker).*;
        // What the use recorded is read in the scope the use stands in, and
        // what is derived from the procedure's types in the scope that
        // declares it.
        const use_site = self.readingScope();
        const recorded_site = use_site.inView(site);
        const saved_env = self.env;
        const saved_foreign = self.foreign_scopes;
        const saved_scopes = self.alias_scopes.mark();
        defer {
            self.env = saved_env;
            self.foreign_scopes = saved_foreign;
            self.alias_scopes.leaveTo(saved_scopes);
        }
        if (scope.declaration) |declaration| try self.enterLexicalScope(.{ .declaration = declaration });
        const declared_scheme = try self.program.declaredScheme(scope_worker, scope_id);
        const instance = try self.instantiateLocal(declared_scheme, .{
            .vars = declaring.scheme_vars,
            .bound = scope.bound,
            .row_nodes = self.lexicalRowNodes(scope.lexical()),
        }, .{ .use_ty = use_ty, .subst = subst, .evidence = evidence orelse &.{}, .site = recorded_site, .through_requirements = true });
        var captured_scheme = declared_scheme.*;
        captured_scheme.scheme.per_call = false;
        const callee = try self.program.lambdaWorker(scope_worker, lambda_expr, per_call_worker.captures, per_call_worker.capture_types, declared_scheme.scope.fn_ty, captured_scheme, null);
        const values = try arena.alloc(LocalId, if (static_captures) 0 else per_call_worker.captures.len);
        if (!static_captures) {
            const declared = self.declared_captures.get(lambda_expr);
            for (per_call_worker.captures, values, 0..) |capture, *value, index| {
                value.* = try self.localProcCaptureValue(capture, if (declared) |captured| captured[index] else null, scope.declaration);
            }
        }
        const context = self.localParamContext(scheme, instance);
        const own_descs = try self.descWordsIn(instance.ownTypes(), try self.siteOverrides(context, evidence, recorded_site));
        // The literal arguments of the procedure's own scheme; the declaring
        // scope's are in its table.
        const literals = try arena.alloc(Word, scheme.literal_requirements.len);
        if (edge) |use_edge| {
            const declared_site = self.readingScope();
            defer self.setReadingScope(declared_site);
            self.setReadingScope(recorded_site);
            try self.fillLiteralArgs(null, use_edge, literals);
        } else {
            try self.derivedLiteralArgs(callee, instance.bound, literals);
        }
        const dicts = try self.localSchemeDictionaries(scope, scope_id, scheme, context, instance.ownTypes(), .{ .descs = own_descs, .literals = literals }, evidence, if (evidence == null) self.readingScope() else use_site, site);
        const inputs = try self.lambdaInputs(callee, scope.table, try std.mem.concat(arena, Word, &.{ own_descs, dicts, literals }));
        // The procedure's type at this use, in this worker's variables.
        const procedure_ty = try self.program.wholeTypeAt(declared_scheme.scope.fn_ty, instance.row_nodes, instance.bound);
        return .{
            .callee = callee,
            .values = values,
            .capture_types = per_call_worker.capture_types,
            .inputs = inputs,
            .scope_table = scope.table,
            .adapt = .{ .own_ty = procedure_ty, .use_ty = use_ty },
            .static_scope = if (static_captures) scope else null,
        };
    }

    /// The scope a generalized local scheme is declared in, as the body
    /// instantiating the scheme holds it: its positions and their types.
    const LocalOuter = struct {
        vars: []const checked.CheckedTypeId,
        bound: []const TypeId,
        /// The scope's row nodes whose positions `bound` gives a use's whole
        /// values, over its variables, all generic (`lexicalRowNodes`).
        row_nodes: []const lower.RowNode = &.{},
    };

    /// What a use gives a generalized local scheme.
    const LocalUse = struct {
        /// The scheme's root type at the use.
        use_ty: TypeId,
        /// The use's checked instantiation of the scheme's variables, when
        /// it recorded one, read in `site`.
        subst: []const checked.CheckedTypeId,
        /// What the use recorded for the scheme's requirements, read in
        /// `site`, empty where it recorded nothing.
        evidence: []const static_dispatch.CheckedEvidence,
        site: ReadingScope,
        /// Whether the scheme's requirements relate variables the use's type
        /// does not.
        through_requirements: bool = false,
    };

    /// A generalized local scheme at one use: the positions of the scope
    /// declaring it, then the scheme's own (`lower.RowScope.vars`), the type
    /// each takes there, and the row nodes those give whole values.
    const LocalInstance = struct {
        vars: []const checked.CheckedTypeId,
        bound: []const TypeId,
        own_start: usize,
        row_nodes: []const lower.RowNode,

        /// The types the scheme's own positions take.
        fn ownTypes(self: LocalInstance) []const TypeId {
            return self.bound[self.own_start..];
        }
    };

    /// The row nodes a use of a generalized local scheme gives whole values,
    /// those of the scope declaring it and then the scheme's own, with the
    /// scheme's requirements, over the positions of both scopes.
    const LocalRows = struct {
        requirements: Program.RequirementScope,
        /// The whole value of each row node, as far as it is known.
        captured: []lower.Related,
    };

    /// The row nodes of `declared`, declared in `outer`, which gives its own
    /// their whole values. Caller frees `captured`.
    fn localRows(self: *Builder, declared: *const lower.DeclaredScheme, outer: LocalOuter) Allocator.Error!LocalRows {
        const arena = self.program.arena.allocator();
        const scope = &declared.scope;
        const row_nodes = try std.mem.concat(arena, lower.RowNode, &.{ outer.row_nodes, scope.row_nodes });
        const vars = try std.mem.concat(arena, checked.CheckedTypeId, &.{ outer.vars, scope.vars });
        const captured = try self.allocator.alloc(lower.Related, row_nodes.len);
        @memset(captured, .none);
        for (outer.row_nodes, captured[0..outer.row_nodes.len]) |node, *whole| whole.* = .some(outer.bound[node.index]);
        return .{
            .requirements = .{ .module = self.module, .vars = vars, .row_nodes = row_nodes, .params = declared.scheme.params },
            .captured = captured,
        };
    }

    /// The scheme `declared`, declared in the scope `outer`, as `use`
    /// instantiates it. Each variable takes what the use's type relates it
    /// to; where that relates nothing, the use's checked instantiation of
    /// it, or, the checker having fixed none, the variable sealed as one no
    /// use relates. Each row node takes the whole type at its position of
    /// the use's type, or, when only the scheme's requirements mention it, of
    /// what those are at the use, or the plain value (`Program.fillNodes`).
    fn instantiateLocal(self: *Builder, declared: *const lower.DeclaredScheme, outer: LocalOuter, use: LocalUse) Allocator.Error!LocalInstance {
        const scope = &declared.scope;
        const count = outer.vars.len + scope.vars.len;
        const rows = try self.localRows(declared, outer);
        defer self.allocator.free(rows.captured);
        const related = try self.program.relateVariablesCapturing(self.allocator, &.{.{ scope.fn_ty, use.use_ty }}, count, null, rows.requirements.row_nodes, rows.captured);
        defer self.allocator.free(related);
        const decided = Program.allRelated(rows.captured) or blk: {
            const declared_site = self.readingScope();
            defer self.setReadingScope(declared_site);
            self.setReadingScope(use.site);
            break :blk try self.captureThroughEvidence(rows.requirements, use.evidence, rows.captured);
        };
        if (use.through_requirements) {
            // A declaring variable the use's type does not reach, like the
            // type of a numeral only the body's methods fix, takes its
            // declaring type.
            for (related[0..outer.bound.len], outer.bound) |*slot, ty| {
                if (slot.* == .none) slot.* = .some(ty);
            }
            try self.program.relateThroughRequirements(rows.requirements, related, rows.captured);
        }
        const bound = try self.program.arena.allocator().alloc(TypeId, count);
        @memcpy(bound[0..outer.bound.len], outer.bound);
        const own = bound[outer.bound.len..];
        const own_related = related[outer.bound.len..];
        const variables = declared.scheme.scheme_vars;
        for (own[0..variables.len], own_related[0..variables.len], variables, 0..) |*own_ty, ty, variable, index| {
            own_ty.* = ty.get() orelse if (index < use.subst.len and use.site.view.types().payloadTag(use.subst[index]) != .err) blk: {
                const declared_site = self.readingScope();
                defer self.setReadingScope(declared_site);
                self.setReadingScope(use.site);
                break :blk try self.convert(use.subst[index]);
            } else try self.program.converter().sealedScheme(self.module, variable);
        }
        return try self.finishLocalInstance(declared, outer, rows, bound, decided);
    }

    /// The scheme `declared`, declared in `outer`, where a use gives its
    /// variables `bound`, which this completes: its kind variables at their
    /// fields' storage, and its row nodes at the whole values `rows` holds.
    /// Each it leaves out is its plain value where the use has `decided` them
    /// all, and otherwise what the scheme's requirements relate it to
    /// (`Program.captureThroughRequirements`).
    fn finishLocalInstance(self: *Builder, declared: *const lower.DeclaredScheme, outer: LocalOuter, rows: LocalRows, bound: []TypeId, decided: bool) Allocator.Error!LocalInstance {
        const requirements = rows.requirements;
        for (bound[outer.bound.len + declared.scheme.scheme_vars.len ..]) |*slot| slot.* = try self.program.store.emptyRecord();
        if (!decided) try self.program.captureThroughRequirements(requirements, bound, rows.captured);
        try self.program.resolveKindSlots(declared.scope.kinds, bound);
        @memcpy(bound[0..outer.bound.len], outer.bound);
        try self.program.fillNodes(requirements.row_nodes, bound, rows.captured);
        return .{
            .vars = requirements.vars,
            .bound = bound,
            .own_start = outer.bound.len,
            .row_nodes = requirements.row_nodes,
        };
    }

    /// The overrides a generalized-local scope's use gives the types its
    /// variables take (`evidenceOverrides`), from the use's `evidence`, read
    /// in the scope `site`, or none when checking recorded none, whose
    /// dictionaries the types determine.
    fn siteOverrides(self: *Builder, context: ParamContext, evidence: ?[]const static_dispatch.CheckedEvidence, site: ReadingScope) Allocator.Error![]const Tables.ScopedOverride {
        const entries = evidence orelse return &.{};
        const saved = self.readingScope();
        defer self.setReadingScope(saved);
        self.setReadingScope(site);
        return try self.evidenceOverrides(entries, context.params);
    }

    /// The dictionaries of the own scheme of a generalized local procedure
    /// declared in `scope`, at a use whose requirements `context` reads at the
    /// use's types: from the use's `evidence` (read in `view`, when there is
    /// one), or, when checking recorded none, resolved from those types.
    /// Either is read in the scope `site`. They are built in the use's
    /// declaration context, since one can call local procedures of the
    /// procedure's body. `own_types` and `words`
    /// are the use's types of the scheme's variables, with their descriptors
    /// and the scheme's literal arguments.
    fn localSchemeDictionaries(self: *Builder, scope: LocalProcScope, scope_id: checked.DispatchScopeId, scheme: lower.LocalScheme, context: ParamContext, own_types: []const TypeId, words: Declaration.Words, evidence: ?[]const static_dispatch.CheckedEvidence, site: ReadingScope, view: ?*const types.ModuleView) Allocator.Error![]const Word {
        if (scheme.dictionaries.len == 0) return &.{};
        const declaration = try self.localDeclaration(.{ .id = scope_id, .scheme = scheme, .outer = scope.lexical() }, scope.worker, scope.bound, own_types, words, .{ .local_use = .{ .evidence = evidence, .context = context, .view = view, .site = site } });
        return try self.declarationDictionaries(declaration);
    }

    /// The declaration context of worker `worker`, the generalized local
    /// procedure whose own scope is `local`, at one use of it: the declaring
    /// scope's variables take `outer_bound`, and its own take `own_types`.
    fn localDeclaration(self: *Builder, local: Declaration.LocalScope, worker: WorkerId, outer_bound: []const TypeId, own_types: []const TypeId, words: Declaration.Words, source: Declaration.Source) Allocator.Error!*Declaration {
        const bound = try std.mem.concat(self.program.arena.allocator(), TypeId, &.{ outer_bound, own_types });
        return try self.scopeDeclaration(.{ .local = local }, worker, bound, local.scheme.dictionaries.len, words, source);
    }

    /// A declaration context of `scope` inside this body's, whose `count`
    /// dictionaries are not built yet.
    fn scopeDeclaration(self: *Builder, scope: Declaration.Scope, worker: WorkerId, bound: []const TypeId, count: usize, words: Declaration.Words, source: Declaration.Source) Allocator.Error!*Declaration {
        const arena = self.program.arena.allocator();
        const dicts = try arena.alloc(?Word, count);
        @memset(dicts, null);
        const building = try arena.alloc(bool, count);
        @memset(building, false);
        const declaration = try arena.create(Declaration);
        declaration.* = .{
            .serial = self.nextDeclarationSerial(),
            .worker = worker,
            .bound = bound,
            .words = words,
            .dicts = dicts,
            .building = building,
            .source = source,
            .outer = self.declaration,
            .scope = scope,
        };
        return declaration;
    }

    fn nextDeclarationSerial(self: *Builder) u32 {
        defer self.declarations_built += 1;
        return self.declarations_built;
    }

    /// Every dictionary of `declaration`, by slot; one still being built is
    /// its reserved recipe.
    fn declarationDictionaries(self: *Builder, declaration: *Declaration) Allocator.Error![]const Word {
        const dicts = try self.program.arena.allocator().alloc(Word, declaration.dicts.len);
        for (dicts, 0..) |*dict, slot| dict.* = try self.declarationDictionary(declaration, slot);
        return dicts;
    }

    /// The scope this body is reading evidence in.
    fn readingScope(self: *const Builder) ReadingScope {
        return .{ .module = self.module, .view = self.view, .env = self.env, .foreign_scopes = self.foreign_scopes, .innermost = self.alias_scopes.innermost };
    }

    fn setReadingScope(self: *Builder, scope: ReadingScope) void {
        self.module = scope.module;
        self.view = scope.view;
        self.env = scope.env;
        self.foreign_scopes = scope.foreign_scopes;
        self.alias_scopes.innermost = scope.innermost;
    }

    /// The function value of the local procedure dispatch edge `node_id`
    /// selected, at the function type `fn_ty`. A method of a type declared
    /// in a function body is a local procedure of that body, which this
    /// body is, or is nested in.
    pub fn localMethodValue(self: *Builder, node_id: static_dispatch.EvidenceNodeId, fn_ty: TypeId) Allocator.Error!LocalId {
        const method = try self.localMethod(node_id);
        const site = self.view;
        const declaring = self.program.moduleByKey(method.module);
        self.enterSiteView(declaring);
        defer self.leaveSiteView(site.index, site);
        return try self.localProcInstanceValue(method.local, fn_ty, method.evidence, method.edge, method.subst, site);
    }

    /// `localMethodValue` as an immortal callable, which a dictionary holds.
    pub fn localMethodWord(self: *Builder, node_id: static_dispatch.EvidenceNodeId, fn_ty: TypeId) Allocator.Error!Word {
        const method = try self.localMethod(node_id);
        const site = self.view;
        const declaring = self.program.moduleByKey(method.module);
        self.enterSiteView(declaring);
        defer self.leaveSiteView(site.index, site);
        return try self.localProcWord(method.local, fn_ty, method.evidence, method.edge, method.subst, site);
    }

    /// The declaration context the local procedure dispatch edge `node_id`
    /// selected is built from here (`localProcDeclaration`).
    pub fn localMethodDeclaration(self: *Builder, node_id: static_dispatch.EvidenceNodeId) Allocator.Error!?*Declaration {
        const method = try self.localMethod(node_id);
        const site = self.view;
        self.enterSiteView(self.program.moduleByKey(method.module));
        defer self.leaveSiteView(site.index, site);
        return try self.localProcDeclaration(self.localProcLambda(method.local.expr));
    }

    /// The local procedure dispatch edge `node_id` selected, the module that
    /// declares it, and the edge's evidence, literal arguments, and
    /// substitution of its scheme.
    fn localMethod(self: *Builder, node_id: static_dispatch.EvidenceNodeId) Allocator.Error!struct { module: checked.ModuleId, local: checked.LocalProcedureBinding, evidence: ?[]const static_dispatch.CheckedEvidence, edge: ?checked.LiteralEdge, subst: []const checked.CheckedTypeId } {
        const table = self.view.view.static_dispatch_plans;
        const node = table.evidenceNode(node_id);
        const target = switch (node.target.kind) {
            .local_proc => |target| target,
            .procedure, .structural, .callable_binding => invariant("a local method value names a procedure that is not local"),
        };
        return .{
            .module = target.module,
            .local = .{ .binder = target.binder, .expr = target.expr, .dispatch_scope = target.dispatch_scope },
            .evidence = switch (node.nested) {
                .resolved => table.nestedEvidence(node),
                .from_callable => null,
                .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
            },
            // Callable-derived evidence carries no substitution, so checking
            // records no literal edge for it.
            .edge = if (node.nested == .from_callable) null else .{ .node = node_id },
            .subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len],
        };
    }

    /// Read in `site`'s view, when there is one (`localProcInstanceValue`).
    fn enterSiteView(self: *Builder, site: ?*const types.ModuleView) void {
        const view = site orelse return;
        self.module = view.index;
        self.view = view;
    }

    fn leaveSiteView(self: *Builder, module: ModuleIndex, view: *const types.ModuleView) void {
        self.module = module;
        self.view = view;
    }

    /// The declaration context a function value of the local procedure
    /// whose lambda is `lambda_expr` is built from: the one of the innermost
    /// scope that declares it (`lexicalScope`). There is none when this
    /// body is, or is nested in, that scope's body: a local procedure named
    /// in this body is then this body's own, even while it builds the
    /// dictionaries of a call of its own procedure.
    fn localProcDeclaration(self: *Builder, lambda_expr: ExprId) Allocator.Error!?*Declaration {
        const enclosing = try self.enclosingLocal(lambda_expr);
        if (enclosing == .none and self.declaration == null) return null;
        const owner = (try self.localProcOwnerTemplate(lambda_expr)) orelse return null;
        return switch (try self.lexicalScope(.{ .reached = owner }, enclosing)) {
            .worker => null,
            .declaration => |declaration| declaration,
        };
    }

    /// The generalized local whose body declares the local procedure whose
    /// lambda is `lambda_expr`, or none where it stands in no generalized
    /// local but its own scheme's.
    fn enclosingLocal(self: *Builder, lambda_expr: ExprId) Allocator.Error!EnclosingLocal {
        const site_index = (try self.program.nestedProcSite(self.module, lambda_expr)) orelse
            invariant("a local procedure has no nested procedure site");
        return try self.program.enclosingLocal(self.view, self.view.view.nested_proc_sites.sites.items()[site_index]);
    }

    /// Where `lexicalScope` looks for a scope.
    const ScopeSearch = union(enum) {
        /// Among the scopes of this template that this body is nested in or
        /// a dictionary being built instantiates (`reachedScope`).
        reached: TemplateKey,
        /// Among this scope and those that enclose it (`enclosingScope`).
        within: LexicalScope,
    };

    /// The scope of generalized local `wanted`, or for none the scope of the
    /// template, as `search` finds it.
    ///
    /// A type declared in a function body can be used outside a generalized
    /// local that encloses its declaration: its context names only the
    /// enclosing functions whose variables it depends on (design.md
    /// "Body-Local Type Context"), and a value or a requirement naming the
    /// type goes wherever those are in scope. So `wanted` can be a local
    /// that nothing found instantiates, when nothing read in it names a
    /// variable of its own. Each such local gets a context (`unenteredScope`)
    /// inside the innermost scope that is found.
    fn lexicalScope(self: *Builder, search: ScopeSearch, wanted: EnclosingLocal) Allocator.Error!LexicalScope {
        const scopes = self.view.view.checked_procedure_templates.dispatch_scopes.items();
        var unentered: std.ArrayList(checked.DispatchScopeId) = .empty;
        defer unentered.deinit(self.allocator);
        var at = wanted;
        var scope = while (true) {
            const found = switch (search) {
                .reached => |owner| try self.reachedScope(owner, at),
                .within => |inner| try self.enclosingScope(inner, at),
            };
            if (found) |reached| break reached;
            const scope_id = at.get() orelse invariant("a local procedure's function value is built outside its declaring body with no declaration context");
            try unentered.append(self.allocator, scope_id);
            at = scopes[@backingInt(scope_id)].parent;
        };
        while (unentered.pop()) |scope_id| {
            const declaration = try self.unenteredScope(scope, scope_id);
            scope = .{ .declaration = declaration };
        }
        return scope;
    }

    /// The scope of template `owner`'s generalized local `enclosing`, or its
    /// own scope for none, where this body is nested in it or a dictionary
    /// being built instantiates it. A caller building the dictionaries of a
    /// call has the callee's context. A captured codec requirement of a
    /// scheme can also be handed on to a scheme whose body instantiates the
    /// scope, and from there outward, so its codec is built by a caller of
    /// that scheme: the instance is then the one reached by entering, from
    /// the slot being built, each edge that handed the requirement on
    /// (`forwardedDeclaration`). A slot of a local procedure's use is built
    /// inside the slot the use stands in, whose requirement is followed
    /// when the use's own reaches no instance.
    fn reachedScope(self: *Builder, owner: TemplateKey, enclosing: EnclosingLocal) Allocator.Error!?LexicalScope {
        var chain = self.worker_id;
        while (true) {
            if (try self.isScopeOf(chain, owner, enclosing)) return .{ .worker = chain };
            switch (self.program.worker(chain).key) {
                .lambda => |key| chain = key.outer,
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => break,
            }
        }
        const innermost = self.declaration orelse return null;
        var next: ?*Declaration = innermost;
        while (next) |declaration| : (next = declaration.outer) {
            if (try self.isDeclarationOf(declaration, owner, enclosing)) return .{ .declaration = declaration };
        }
        var slot = innermost;
        while (true) {
            var current = slot;
            while (try self.forwardedDeclaration(current)) |forwarded| : (current = forwarded) {
                if (try self.isDeclarationOf(forwarded, owner, enclosing)) return .{ .declaration = forwarded };
            }
            slot = switch (slot.source) {
                .local_use => slot.outer orelse return null,
                .call, .frame, .restored, .forwarded => return null,
            };
        }
    }

    /// Whether worker `id` is template `owner`'s, or for an `enclosing`
    /// generalized local, that local's.
    fn isScopeOf(self: *Builder, id: WorkerId, owner: TemplateKey, enclosing: EnclosingLocal) Allocator.Error!bool {
        const scope_id = enclosing.get() orelse return self.isTemplateWorker(id, owner);
        return switch (self.program.worker(id).key) {
            .lambda => |key| key.module == owner.module and if (try self.program.localScope(key.module, key.expr)) |own| own == scope_id else false,
            .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => false,
        };
    }

    /// Whether `declaration` is a context of the scope `isScopeOf` tests for.
    fn isDeclarationOf(self: *Builder, declaration: *const Declaration, owner: TemplateKey, enclosing: EnclosingLocal) Allocator.Error!bool {
        return switch (declaration.scope) {
            .procedure, .local => try self.isScopeOf(declaration.worker, owner, enclosing),
            .alias, .local_alias => false,
        };
    }

    /// The scope of generalized local `scope_id`, declared in `outer`, where
    /// nothing instantiates it. The local's scheme quantifies its own
    /// variables, which are sealed here and whose dictionaries and literal
    /// arguments nothing reads, and any variable of an enclosing function its
    /// type names, which keeps the type, dictionaries and literal arguments
    /// it has in `outer`.
    fn unenteredScope(self: *Builder, outer: LexicalScope, scope_id: checked.DispatchScopeId) Allocator.Error!*Declaration {
        const known = switch (outer) {
            .worker => self.unentered_scopes.get(scope_id),
            .declaration => |declaration| declaration.unentered.get(scope_id),
        };
        if (known) |declaration| return declaration;
        const arena = self.program.arena.allocator();
        const saved = self.readingScope();
        defer self.setReadingScope(saved);
        const templates = self.view.view.checked_procedure_templates;
        const record = &templates.dispatch_scopes.items()[@backingInt(scope_id)];
        const expr = record.checked_expr;
        const lambda_expr = self.localProcLambda(expr);
        const owner = (try self.localProcOwnerTemplate(lambda_expr)) orelse invariant("a generalized local is declared in no template");
        const template = &templates.templates.items()[@backingInt(owner.template)];
        const scheme = try self.localScheme(scope_id);
        const outer_worker = lexicalWorker(outer);
        const outer_bound = try self.lexicalBound(outer);
        self.env = .{ .module = self.module, .vars = self.program.worker(outer_worker).scheme_vars, .bound = outer_bound };
        const own_types = (try self.unenteredInstance(try self.program.declaredScheme(outer_worker, scope_id), outer)).ownTypes();
        const literals = try self.unenteredLiterals(outer, template, record, scheme);
        const worker = try self.declaredLambdaWorker(outer_worker, lambda_expr, self.bodies().exprType(expr), try self.program.siteCaptures(self.module, expr));
        const declaration = try self.localDeclaration(.{ .id = scope_id, .scheme = scheme, .outer = outer }, worker, outer_bound, own_types, .{ .descs = try self.descWords(own_types), .literals = literals }, .forwarded);
        for (scheme.dictionaries, declaration.dicts) |param, *dict| dict.* = try self.unenteredDictionary(outer, template, record, &scheme.params[param]);
        switch (outer) {
            .worker => try self.unentered_scopes.put(self.allocator, scope_id, declaration),
            .declaration => |enclosing| try enclosing.unentered.put(arena, scope_id, declaration),
        }
        return declaration;
    }

    /// The scheme `declared`, declared in the entered scope `outer`, where
    /// nothing instantiates it: an enclosing function's variable keeps its
    /// type there, and the scheme's own seal.
    fn unenteredInstance(self: *Builder, declared: *const lower.DeclaredScheme, outer: LexicalScope) Allocator.Error!LocalInstance {
        const arena = self.program.arena.allocator();
        const holder: LocalOuter = .{ .vars = self.env.vars, .bound = self.env.bound, .row_nodes = self.lexicalRowNodes(outer) };
        const scope = &declared.scope;
        const bound = try arena.alloc(TypeId, holder.vars.len + scope.vars.len);
        @memcpy(bound[0..holder.bound.len], holder.bound);
        for (declared.scheme.scheme_vars, bound[holder.bound.len..][0..declared.scheme.scheme_vars.len]) |variable, *own_ty| {
            own_ty.* = self.env.lookup(self.module, variable) orelse try self.program.converter().sealedScheme(self.module, variable);
        }
        const rows = try self.localRows(declared, holder);
        defer self.allocator.free(rows.captured);
        return try self.finishLocalInstance(declared, holder, rows, bound, true);
    }

    /// The literal arguments of `scheme` in the scope `record` of `template`,
    /// declared in `outer`, that nothing instantiates: those of an enclosing
    /// function are its own, and nothing reads the others.
    fn unenteredLiterals(self: *Builder, outer: LexicalScope, template: *const checked.CheckedProcedureTemplate, record: *const checked.DispatchRefScope, scheme: lower.LocalScheme) Allocator.Error![]const Word {
        const templates = self.view.view.checked_procedure_templates;
        const literals = try self.program.arena.allocator().alloc(Word, scheme.literal_requirements.len);
        for (scheme.literal_requirements, literals) |*requirement, *literal| {
            literal.* = if (templates.enclosingLiteralRequirement(template, record, requirement)) |index|
                try self.lexicalLiteral(outer, index)
            else
                try self.unreadLiteralArg();
        }
        return literals;
    }

    /// The dictionary of requirement `param` of the scope `record` of
    /// `template`, declared in `outer`, that nothing instantiates: an
    /// enclosing function's is its own, and nothing reads any other.
    fn unenteredDictionary(self: *Builder, outer: LexicalScope, template: *const checked.CheckedProcedureTemplate, record: *const checked.DispatchRefScope, param: *const static_dispatch.EvidenceParamRecord) Allocator.Error!Word {
        if (self.view.view.checked_procedure_templates.enclosingEvidenceParam(template, record, param)) |index| return try self.lexicalDictionary(outer, index);
        return try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, .unreachable_value), &.{});
    }

    /// Enter the scope of local scheme alias `scope_id`, declared in the
    /// entered scope `outer`, as `unenteredScope` instantiates a local
    /// procedure's: an edge in it hands on a requirement of a function
    /// around the alias, which no use of the alias instantiates.
    fn enterUnenteredAlias(self: *Builder, outer: LexicalScope, scope_id: checked.DispatchScopeId) Allocator.Error!void {
        const record = &self.view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)];
        const template = self.lexicalTemplate(outer);
        const scheme = try self.localScheme(scope_id);
        const declared: lower.DeclaredScheme = .{
            .scheme = scheme,
            .scope = try self.program.rowScope(self.module, self.env.vars, scheme.scheme_vars, scheme.named_row_nodes, self.bodies().exprType(record.checked_expr), scheme.params),
        };
        const literals = try self.unenteredLiterals(outer, template, record, scheme);
        const dicts = try self.program.arena.allocator().alloc(Word, scheme.dictionaries.len);
        for (scheme.dictionaries, dicts) |param, *dict| dict.* = try self.unenteredDictionary(outer, template, record, &scheme.params[param]);
        const context = self.localParamContext(scheme, try self.unenteredInstance(&declared, outer));
        try self.alias_scopes.enter(self.allocator, .{
            .params = scheme.dictionaries,
            .requirements = context,
            .dicts = dicts,
            .literals = literals,
            .literal_requirements = scheme.literal_requirements,
            .saved_env = self.env,
        });
        self.env = context.env;
    }

    /// The template whose body `scope` is, or is declared in.
    fn lexicalTemplate(self: *Builder, scope: LexicalScope) *const checked.CheckedProcedureTemplate {
        var at = scope;
        const root = while (true) switch (at) {
            .worker => |id| switch (self.program.worker(id).key) {
                .lambda => |key| at = .{ .worker = key.outer },
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => break id,
            },
            .declaration => |declaration| switch (declaration.scope) {
                .procedure => break declaration.worker,
                .local => |local| at = local.outer,
                .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
            },
        };
        const key = switch (self.program.worker(root).key) {
            .template => |key| key,
            .lambda, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a scope handing a requirement on is declared in no template"),
        };
        return &self.program.module(key.module).view.checked_procedure_templates.templates.items()[@backingInt(key.template)];
    }

    /// The local scheme alias whose scope `scope` is, or null for a local
    /// procedure's scope or a template's own.
    fn localAliasScope(self: *Builder, scope: EnclosingLocal) ?checked.DispatchScopeId {
        const scope_id = scope.get() orelse return null;
        return switch (self.bodies().exprDataKind(self.view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)].checked_expr)) {
            .lambda, .closure => null,
            .lookup_local, .lookup_external, .lookup_required => scope_id,
            .numeral, .str_segment, .str, .bytes_literal, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a generalized local is neither a procedure nor an alias"),
        };
    }

    /// The dictionary of evidence parameter `index`, whose depth counts from
    /// `scope` outward.
    fn lexicalDictionary(self: *Builder, scope: LexicalScope, index: static_dispatch.EvidenceChainIndex) Allocator.Error!Word {
        var at = scope;
        var depth = index.depth;
        while (true) switch (at) {
            .worker => |id| {
                const own: static_dispatch.EvidenceChainIndex = .{ .depth = @intCast(self.currentWorker().dict_scopes.len - self.program.worker(id).dict_scopes.len + depth), .index = index.index };
                return (try self.workerDictionaryIfAny(own)) orelse try self.sealedWorkerDictionary(own);
            },
            .declaration => |declaration| switch (declaration.scope) {
                .procedure => {
                    if (depth != 0) invariant("a requirement names a scope outside its template");
                    const worker = self.program.worker(declaration.worker);
                    if (std.mem.findScalar(u32, worker.dictionary_params, index.index)) |slot| return try self.declarationDictionary(declaration, slot);
                    const param = worker.dict_scope_params[0][index.index];
                    try self.materializeDeclarationTypes(declaration);
                    return try self.paramDictionaryFromType(param, .{ .module = worker.module, .vars = worker.scheme_vars, .bound = declaration.bound }, worker.generic_row_nodes);
                },
                .local => |local| {
                    if (depth == 0) return try self.declarationDictionary(declaration, index.index);
                    depth -= 1;
                    at = local.outer;
                },
                .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
            },
        };
    }

    /// The literal argument of literal requirement `index`, whose depth
    /// counts from `scope` outward.
    fn lexicalLiteral(self: *Builder, scope: LexicalScope, index: static_dispatch.EvidenceChainIndex) Allocator.Error!Word {
        var at = scope;
        var depth = index.depth;
        while (true) switch (at) {
            .worker => |id| return try self.workerLiteral(self.currentWorker().literal_scopes.len - self.program.worker(id).literal_scopes.len + depth, index.index),
            .declaration => |declaration| {
                if (depth == 0) return (try self.declarationWords(declaration)).literals[index.index];
                depth -= 1;
                at = switch (declaration.scope) {
                    .procedure => invariant("a literal requirement names a scope outside its template"),
                    .local => |local| local.outer,
                    .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
                };
            },
        };
    }

    fn lexicalWorker(scope: LexicalScope) WorkerId {
        return switch (scope) {
            .worker => |id| id,
            .declaration => |declaration| declaration.worker,
        };
    }

    /// The types of the variables of `scope`, in this body's variables.
    fn lexicalBound(self: *Builder, scope: LexicalScope) Allocator.Error![]const TypeId {
        return switch (scope) {
            .worker => |id| (try self.program.scopeEnv(id)).bound,
            .declaration => |declaration| blk: {
                try self.materializeDeclarationTypes(declaration);
                break :blk declaration.bound;
            },
        };
    }

    /// The row nodes of `scope` whose positions `lexicalBound` gives a use's
    /// whole values: those of each declaration context. In the body of a
    /// worker of this worker's chain each is the row node it is.
    fn lexicalRowNodes(self: *Builder, scope: LexicalScope) []const lower.RowNode {
        const row_nodes = self.program.worker(lexicalWorker(scope)).generic_row_nodes;
        var at = scope;
        while (true) switch (at) {
            // A lambda worker's row nodes follow its creator's.
            .worker => |id| return row_nodes[self.program.worker(id).generic_row_nodes.len..],
            .declaration => |declaration| switch (declaration.scope) {
                .procedure => return row_nodes,
                .local => |local| at = local.outer,
                .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
            },
        };
    }

    /// The scope of generalized local `wanted`, or of the template for none,
    /// among `scope` and the scopes that enclose it, if it is one of them.
    fn enclosingScope(self: *Builder, scope: LexicalScope, wanted: EnclosingLocal) Allocator.Error!?LexicalScope {
        var at = scope;
        while (true) switch (at) {
            .worker => |id| switch (self.program.worker(id).key) {
                .lambda => |key| {
                    if (wanted.get()) |scope_id| if (try self.program.localScope(key.module, key.expr)) |own| if (own == scope_id) return at;
                    at = .{ .worker = key.outer };
                },
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => return if (wanted == .none) at else null,
            },
            .declaration => |declaration| switch (declaration.scope) {
                .procedure => return if (wanted == .none) at else null,
                .local => |local| {
                    if (wanted.get()) |scope_id| if (local.id == scope_id) return at;
                    at = local.outer;
                },
                .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
            },
        };
    }

    /// The type table of `scope`, whose words are its own inputs after the
    /// table of the scope declaring it, or null for a scope without inputs.
    fn lexicalTable(self: *Builder, scope: LexicalScope) Allocator.Error!?Word {
        const arena = self.program.arena.allocator();
        var inner: std.ArrayList(*Declaration) = .empty;
        defer inner.deinit(self.allocator);
        var at = scope;
        var table: ?Word = while (true) switch (at) {
            .worker => |id| break try self.scopeTableWord(id),
            .declaration => |declaration| {
                try inner.append(self.allocator, declaration);
                switch (declaration.scope) {
                    .procedure => break null,
                    .local => |local| at = local.outer,
                    .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
                }
            },
        };
        while (inner.pop()) |declaration| {
            const dicts = try self.declarationDictionaries(declaration);
            const words = try self.declarationWords(declaration);
            const own = try std.mem.concat(arena, Word, &.{ words.descs, dicts, words.literals });
            const inputs = switch (declaration.scope) {
                .procedure => own,
                .local => try self.lambdaInputs(declaration.worker, table, own),
                .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
            };
            table = if (inputs.len == 0) null else try self.tableWord(declaration.worker, inputs);
        }
        return table;
    }

    /// Enter `scope` and the scopes that enclose it, outermost first, as the
    /// scopes this body's reads name, in their module and at their types. No
    /// scope of this body's own is in reach inside them.
    fn enterLexicalScope(self: *Builder, scope: LexicalScope) Allocator.Error!void {
        const module = self.program.worker(lexicalWorker(scope)).module;
        self.module = module;
        self.view = self.program.module(module);
        try self.view.bodies().demandIndex();
        self.foreign_scopes = self.alias_scopes.count();
        var inner: std.ArrayList(*Declaration) = .empty;
        defer inner.deinit(self.allocator);
        var at = scope;
        while (true) switch (at) {
            .worker => |id| {
                try self.enterWorkerScopes(id);
                break;
            },
            .declaration => |declaration| {
                try inner.append(self.allocator, declaration);
                switch (declaration.scope) {
                    .procedure => break,
                    .local => |local| at = local.outer,
                    .alias, .local_alias => invariant("an alias's scope declares a local procedure"),
                }
            },
        };
        while (inner.pop()) |declaration| {
            const bound = try self.lexicalBound(.{ .declaration = declaration });
            const words = try self.declarationWords(declaration);
            const worker = self.program.worker(declaration.worker).*;
            self.env = .{ .module = module, .vars = worker.scheme_vars, .bound = bound };
            try self.alias_scopes.enter(self.allocator, .{
                .params = switch (declaration.scope) {
                    .procedure => worker.dictionary_params,
                    .local => |local| local.scheme.dictionaries,
                    .alias, .local_alias => unreachable, // the walk outward admits no alias's scope
                },
                .requirements = .{ .module = module, .params = if (worker.dict_scope_params.len == 0) &.{} else worker.dict_scope_params[0], .env = self.env, .row_nodes = self.lexicalRowNodes(.{ .declaration = declaration }) },
                .dicts = &.{},
                .literals = words.literals,
                .literal_requirements = if (worker.literal_scopes.len == 0) &.{} else worker.literal_scopes[0],
                .declaration = declaration,
                .saved_env = self.env,
            });
        }
    }

    /// Enter the scopes of `id`, a worker of this worker's chain, outermost
    /// first, their dictionaries and literal arguments the ones this body
    /// received.
    fn enterWorkerScopes(self: *Builder, id: WorkerId) Allocator.Error!void {
        const arena = self.program.arena.allocator();
        const own = self.currentWorker().*;
        const target = self.program.worker(id).*;
        self.env = (try self.program.scopeEnv(id)).*;
        // A scope's inputs follow those of the scopes inside it, so the
        // outermost scope's are the last.
        var dict_end: usize = 0;
        for (own.dict_scopes) |dicts| dict_end += dicts.len;
        var literal_end: usize = 0;
        for (own.literal_scopes) |literals| literal_end += literals.len;
        var index = target.dict_scopes.len;
        while (index > 0) {
            index -= 1;
            const dicts = try arena.alloc(Word, target.dict_scopes[index].len);
            dict_end -= dicts.len;
            for (dicts, dict_end..) |*dict, position| dict.* = try self.dictInputWord(position);
            const literals = try arena.alloc(Word, target.literal_scopes[index].len);
            literal_end -= literals.len;
            for (literals, literal_end..) |*literal, position| literal.* = try self.literalInputWord(position);
            try self.alias_scopes.enter(self.allocator, .{
                .params = target.dict_scopes[index],
                .requirements = .{ .module = target.module, .params = target.dict_scope_params[index], .env = self.env },
                .dicts = dicts,
                .literals = literals,
                .literal_requirements = target.literal_scopes[index],
                .saved_env = self.env,
            });
        }
    }

    /// The lambda of local procedure expression `expr`.
    fn localProcLambda(self: *Builder, expr: ExprId) ExprId {
        return switch (self.bodies().exprDataKind(expr)) {
            .lambda => expr,
            .closure => self.bodies().exprDataOf(expr, .closure).lambda,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a local procedure's expression is not a lambda or closure"),
        };
    }

    /// The template owning the site of the local procedure whose lambda is
    /// `lambda_expr`, when it has one.
    fn localProcOwnerTemplate(self: *Builder, lambda_expr: ExprId) Allocator.Error!?TemplateKey {
        const site_index = (try self.program.nestedProcSite(self.module, lambda_expr)) orelse
            invariant("a local procedure has no nested procedure site");
        const owner = switch (self.view.view.nested_proc_sites.sites.items()[site_index].owner) {
            .template => |ref| ref,
            .default_root => return null,
        };
        return .{ .module = self.program.moduleByKey(.{ .bytes = owner.artifact.bytes }).index, .template = owner.template };
    }

    /// Whether worker `id` is template `template`'s.
    fn isTemplateWorker(self: *Builder, id: WorkerId, template: TemplateKey) bool {
        return switch (self.program.worker(id).key) {
            .template => |key| key.module == template.module and key.template == template.template,
            .lambda, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => false,
        };
    }

    /// The declaration context of the instance the edge handing on the
    /// captured requirement `declaration` is building a slot for
    /// instantiates in its callee's body, the edge checking recorded
    /// (`EvidenceParamRecord.forwarded`), or null where the callee's body
    /// hands the requirement on to nothing. The edge is read in the scope
    /// holding it at the context's types, whose dictionaries are the
    /// context's, so a dictionary the edge hands on from that scope is
    /// adapted to the interface the instance's requirement names (design.md
    /// "Sealed Result Rows"). The instance's own slot for the requirement is
    /// the slot being built, which it reads as the reserved recipe.
    fn forwardedDeclaration(self: *Builder, declaration: *Declaration) Allocator.Error!?*Declaration {
        const param = declaration.reading orelse invariant("a declaration context builds no slot for the local procedure reached from it");
        for (declaration.forwards.items) |forward| {
            if (forward.param == param) return forward.declaration;
        }
        try self.materializeDeclarationTypes(declaration);
        const arena = self.program.arena.allocator();
        const params = switch (declaration.scope) {
            .procedure => self.templateParamContext(declaration.worker, declaration.bound).params,
            .local => |local| local.scheme.params,
            // The alias chain's first scope hands the requirement on through
            // each alias's forwarded lookup to the procedure it reaches.
            .alias => |alias| {
                const dicts = try arena.alloc(Word, declaration.dicts.len);
                for (dicts, 0..) |*dict, slot| dict.* = try self.declarationDictionary(declaration, slot);
                const instance = try self.aliasChainInstance(.{
                    .callee = declaration.worker,
                    .first = alias.first,
                    .context = alias.context,
                    .dicts = dicts,
                    .literals = alias.literals,
                    .literal_source = alias.literal_source,
                    .call_fn = alias.call_fn,
                });
                return try self.recordForwardedDeclaration(declaration, param, .{ .callee = declaration.worker, .instance = instance, .param = try self.aliasChainParam(alias.first, param) });
            },
            // The alias's scope hands the requirement on through its
            // forwarded lookup.
            .local_alias => |alias| {
                const saved = self.readingScope();
                const saved_scopes = self.alias_scopes.mark();
                defer {
                    self.alias_scopes.leaveTo(saved_scopes);
                    self.setReadingScope(saved);
                }
                self.setReadingScope(declaration.source.local_use.site);
                try self.enterLocalAliasScope(declaration);
                return try self.forwardedUse(declaration, param, alias.holder, alias.lookup, alias.ty, self.aliasLookupParam(self.module, alias.lookup, param));
            },
        };
        if (param >= params.len) invariant("a declaration context's slot names a parameter its scheme does not have");
        const forwarded = params[param].forwarded;
        if (forwarded.edge == .none) return null;
        const saved = self.readingScope();
        const saved_scopes = self.alias_scopes.mark();
        defer {
            self.alias_scopes.leaveTo(saved_scopes);
            self.setReadingScope(saved);
        }
        // The instance is composed in full, whatever frame reads it.
        self.module = self.program.worker(declaration.worker).module;
        self.view = self.program.module(self.module);
        // The requirement names no variable of a local between the scheme that
        // captured it and the edge.
        const alias_scope = self.localAliasScope(forwarded.scope);
        const holder = try self.lexicalScope(.{ .within = .{ .declaration = declaration } }, if (alias_scope) |scope_id|
            self.view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)].parent
        else
            forwarded.scope);
        try self.enterLexicalScope(holder);
        if (alias_scope) |scope_id| try self.enterUnenteredAlias(holder, scope_id);
        const reached: ForwardingTarget = switch (forwarded.edge) {
            .none => unreachable, // returned above
            .use => |expr| {
                const use: ExprId = @fromBackingInt(@backingInt(expr));
                // The use's function type, as its parent reads it; the
                // destinations this body's lowering records are another body's.
                const use_ty = if (self.bodies().rowCoercion(use)) |wide| try self.convert(wide) else try self.exprType(use);
                return try self.forwardedUse(declaration, param, holder, use, use_ty, forwarded.callee_param);
            },
            .node => |node_id| blk: {
                const table = self.view.view.static_dispatch_plans;
                const node = table.evidenceNode(node_id);
                if (node.target.kind == .local_proc) {
                    const method = try self.localMethod(node_id);
                    return try self.forwardedLocalDeclaration(declaration, param, holder, method.local, .{
                        .edge = .{ .node = node_id },
                        .ty = (try self.instantiationCallable(node.instantiation)) orelse invariant("a dispatch edge handing a requirement on instantiates no scheme"),
                        .subst = method.subst,
                        .evidence = method.evidence orelse invariant("a forwarding dispatch edge's evidence is not resolved at the edge"),
                        .param = forwarded.callee_param,
                    });
                }
                const callee = try self.methodTargetWorker(node.target);
                switch (node.instantiation) {
                    // The edge instantiated the scope of the alias the
                    // method is bound to, whose chain reaches the target.
                    .alias => break :blk .{
                        .callee = callee,
                        .instance = try self.aliasTargetInstance(node, callee, .{ .node = node_id }),
                        .param = try self.aliasChainParam(self.aliasTargetFirstStep(node), forwarded.callee_param),
                    },
                    .monomorphic, .callable, .derived_from_callable => {},
                }
                const nested = switch (node.nested) {
                    .resolved => table.nestedEvidence(node),
                    .from_callable, .recursive, .through_alias => invariant("a forwarding dispatch edge's evidence is not resolved at the edge"),
                };
                const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                break :blk .{ .callee = callee, .instance = try self.callInstanceAt(callee, subst, nested, try self.instantiationCallable(node.instantiation), .{ .node = node_id }), .param = forwarded.callee_param };
            },
        };
        return try self.recordForwardedDeclaration(declaration, param, reached);
    }

    /// The declaration context of the procedure the lookup `lookup`, at
    /// function type `use_ty` in the entered scope `holder`, instantiates
    /// where it hands slot `param` of `declaration` on as parameter
    /// `lookup_param` of the scheme it names, recorded as entered from that
    /// slot. A lookup of a local alias hands the requirement on to the
    /// alias's scope, whose own lookup, at the same type, hands it on in
    /// turn. That scope stays entered for the caller to leave.
    fn forwardedUse(self: *Builder, declaration: *Declaration, param: u32, holder: LexicalScope, lookup: ExprId, use_ty: TypeId, lookup_param: u32) Allocator.Error!*Declaration {
        var use = lookup;
        var callee_param = lookup_param;
        while (true) {
            const resolved = self.bodies().resolvedRef(use) orelse invariant("a forwarding edge's use resolves to nothing");
            const evidence = self.view.view.static_dispatch_plans.siteEvidence(use) orelse invariant("a forwarding edge's use has no evidence");
            const subst = self.siteSubstitution(use);
            const reached: ForwardingTarget = switch (self.resolvedRef(resolved).ref) {
                inline .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |ref| switch (try self.procedureUseCallee(ref)) {
                    .worker => |id| .{ .callee = id, .instance = try self.callInstanceAt(id, subst, evidence, use_ty, .{ .use = use }), .param = callee_param },
                    // The requirement reaches the procedure the alias
                    // chain forwards to through each alias's forwarded
                    // lookup.
                    .alias => |alias| .{
                        .callee = alias.target,
                        .instance = try self.aliasUseInstance(alias, subst, evidence, use_ty, .{ .use = use }),
                        .param = try self.aliasChainParam(self.callableEvalAliasStep(alias.module, alias.template), callee_param),
                    },
                    .callable_eval => invariant("a forwarding edge's use names a computed callable, which has no scheme to hand a requirement on to"),
                },
                .local_proc => |local| {
                    if (!local.is_alias) return try self.forwardedLocalDeclaration(declaration, param, holder, local, .{ .edge = .{ .use = use }, .ty = use_ty, .subst = subst, .evidence = evidence, .param = callee_param });
                    const alias = try self.localAliasDeclaration(holder, local, use_ty, subst, evidence, .{ .use = use });
                    alias.outer = declaration;
                    try self.enterLocalAliasScope(alias);
                    use = local.expr;
                    callee_param = self.aliasLookupParam(self.module, use, callee_param);
                    continue;
                },
                .platform_required_proc, .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .platform_required_declaration, .platform_required_checked_error, .platform_required_const => invariant("a forwarding edge's use names no procedure"),
            };
            return try self.recordForwardedDeclaration(declaration, param, reached);
        }
    }

    /// An edge that instantiates a generalized local procedure and hands a
    /// requirement on to its parameter `param`: the function type it uses
    /// the procedure at, the types it gives the variables of the procedure's
    /// scheme, and its evidence for the scheme's requirements.
    const ForwardingLocalUse = struct {
        edge: checked.LiteralEdge,
        ty: TypeId,
        subst: []const checked.CheckedTypeId,
        evidence: []const static_dispatch.CheckedEvidence,
        param: u32,
    };

    /// The declaration context of generalized local procedure `local` at its
    /// use `use` in the entered scope `holder`, recorded as entered from slot
    /// `param` of `declaration`.
    fn forwardedLocalDeclaration(self: *Builder, declaration: *Declaration, param: u32, holder: LexicalScope, local: checked.LocalProcedureBinding, use: ForwardingLocalUse) Allocator.Error!*Declaration {
        const arena = self.program.arena.allocator();
        const lambda_expr = self.localProcLambda(local.expr);
        const scope_id = (try self.program.localScope(self.module, lambda_expr)) orelse
            invariant("a local procedure that hands a captured requirement on has no scope of its own");
        const outer = try self.lexicalScope(.{ .within = holder }, self.view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)].parent);
        const outer_worker = lexicalWorker(outer);
        const outer_bound = try self.lexicalBound(outer);
        const declared_scheme = try self.program.declaredScheme(outer_worker, scope_id);
        const scheme = declared_scheme.scheme;
        const instance = try self.instantiateLocal(declared_scheme, .{
            .vars = self.program.worker(outer_worker).scheme_vars,
            .bound = outer_bound,
            .row_nodes = self.lexicalRowNodes(outer),
        }, .{ .use_ty = use.ty, .subst = use.subst, .evidence = use.evidence, .site = self.readingScope(), .through_requirements = true });
        const literals = try arena.alloc(Word, scheme.literal_requirements.len);
        try self.fillLiteralArgs(null, use.edge, literals);
        const worker = try self.declaredLambdaWorker(outer_worker, lambda_expr, self.bodies().exprType(local.expr), try self.program.siteCaptures(self.module, local.expr));
        const context = self.localParamContext(scheme, instance);
        const forwarded = try self.localDeclaration(.{ .id = scope_id, .scheme = scheme, .outer = outer }, worker, outer_bound, instance.ownTypes(), .{ .descs = try self.descWords(instance.ownTypes()), .literals = literals }, .{ .local_use = .{ .evidence = use.evidence, .context = context, .view = null, .site = self.readingScope() } });
        forwarded.outer = declaration;
        forwarded.reading = use.param;
        try declaration.forwards.append(arena, .{ .param = param, .declaration = forwarded });
        _ = try self.declarationDictionaries(forwarded);
        return forwarded;
    }

    /// The declaration context of `reached`'s instance, entered from slot
    /// `param` of `declaration`, recorded there for later reads.
    fn recordForwardedDeclaration(self: *Builder, declaration: *Declaration, param: u32, reached: ForwardingTarget) Allocator.Error!*Declaration {
        const arena = self.program.arena.allocator();
        const callee = reached.callee;
        const instance = reached.instance;
        defer self.allocator.free(instance.hidden);
        const target = self.program.worker(callee).*;
        const count = target.dictionary_params.len;
        if (std.mem.findScalar(u32, target.dictionary_params, reached.param) == null) invariant("a forwarding edge fills a parameter that is no dictionary of its callee");
        const dicts = try arena.alloc(?Word, count);
        for (dicts, instance.hidden[instance.bound.len..][0..count]) |*slot, word| slot.* = word;
        const building = try arena.alloc(bool, count);
        @memset(building, false);
        const forwarded = try arena.create(Declaration);
        forwarded.* = .{
            .serial = self.nextDeclarationSerial(),
            .worker = callee,
            .bound = instance.bound,
            .words = .{
                .descs = try arena.dupe(Word, instance.hidden[0..instance.bound.len]),
                .literals = try arena.dupe(Word, instance.hidden[instance.bound.len + count ..]),
            },
            .dicts = dicts,
            .building = building,
            .source = .forwarded,
            .outer = declaration,
            .reading = reached.param,
        };
        try declaration.forwards.append(arena, .{ .param = param, .declaration = forwarded });
        return forwarded;
    }

    /// The procedure the edges handing a captured requirement on reach, its
    /// instance there, and its parameter the requirement fills.
    const ForwardingTarget = struct { callee: WorkerId, instance: CallInstance, param: u32 };

    /// The parameter of the procedure an alias chain reaches that the chain
    /// fills with parameter `param` of the scope of its first alias, `first`:
    /// each alias's forwarded lookup is an edge whose evidence fills the next
    /// scheme's parameter with the alias's own, evidence naming the alias's
    /// scope at depth zero.
    fn aliasChainParam(self: *Builder, first: AliasStep, param: u32) Allocator.Error!u32 {
        var alias_step = first;
        var at = param;
        while (true) {
            if (at >= alias_step.params.len) invariant("an alias chain hands on a parameter its alias's scope does not have");
            at = self.aliasLookupParam(alias_step.module, alias_step.lookup, at);
            alias_step = (try self.nextAliasStep(alias_step)) orelse return at;
        }
    }

    /// The parameter of the scheme that alias lookup `lookup` of `module`
    /// names which the lookup fills with parameter `param` of the alias's
    /// own scope.
    fn aliasLookupParam(self: *Builder, module: ModuleIndex, lookup: ExprId, param: u32) u32 {
        const evidence = self.program.module(module).view.static_dispatch_plans.siteEvidence(lookup) orelse
            invariant("an alias's forwarded lookup has no evidence");
        var filled: ?u32 = null;
        for (evidence, 0..) |entry, index| switch (entry.resolution) {
            .constraint => |constraint| if (constraint.index.depth == 0 and constraint.index.index == param) {
                if (filled != null) invariant("an alias's forwarded lookup fills two parameters with one requirement");
                filled = @intCast(index);
            },
            .direct, .structural, .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
        };
        return filled orelse invariant("an alias's forwarded lookup does not hand its captured requirement on");
    }

    /// The alias the forwarded lookup of alias step `alias_step` names, or null
    /// when it names the procedure the chain reaches.
    fn nextAliasStep(self: *Builder, alias_step: AliasStep) Allocator.Error!?AliasStep {
        const view = self.program.module(alias_step.module);
        const ref_id = view.view.resolved_value_refs.lookupIdByExpr(alias_step.lookup) orelse
            invariant("a forwarded procedure alias lookup has no resolved reference");
        return switch (view.view.resolved_value_refs.ref(ref_id)) {
            .local_proc => |local| if (local.is_alias)
                self.localAliasStep(alias_step.module, local.expr, local.dispatch_scope)
            else
                invariant("an alias chain reaches a local procedure, which a forwarding alias never does"),
            inline .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |ref| blk: {
                const resolved = self.program.procedureBinding(ref.binding);
                break :blk switch (resolved.body) {
                    .callable_eval_template => |template_id| if (self.program.module(resolved.module).view.callable_eval_templates.templates[@backingInt(template_id)].forwarded_lookup != .none)
                        self.callableEvalAliasStep(resolved.module, template_id)
                    else
                        invariant("an alias chain reaches a computed callable, which a forwarding alias never does"),
                    .direct_template => null,
                    .checked_error => invariant("an alias chain reaches a rejected binding"),
                };
            },
            .platform_required_proc => null,
            .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .platform_required_declaration, .platform_required_checked_error, .platform_required_const => invariant("a procedure alias forwards only to a procedure, as checking requires"),
        };
    }

    /// The worker of local procedure `lambda_expr` (of closure expression
    /// `closure_expr`, capturing `captures`) declared in `outer`'s body,
    /// created now when that body was never lowered here: it ran at compile
    /// time, and a closure it built was stored.
    fn declaredLambdaWorker(self: *Builder, outer: WorkerId, lambda_expr: ExprId, closure_ty: checked.CheckedTypeId, captures: []const checked.CheckedCapture) Allocator.Error!WorkerId {
        const scope = self.program.worker(outer).*;
        const own: ?lower.DeclaredScheme = if (try self.program.localScope(self.module, lambda_expr)) |scope_id| blk: {
            const declared = try self.program.declaredScheme(outer, scope_id);
            break :blk if (declared.scheme.isEmpty()) null else declared.*;
        } else null;
        const vars = if (own) |declared| try std.mem.concat(self.allocator, checked.CheckedTypeId, &.{ scope.scheme_vars, declared.scope.vars }) else try self.allocator.dupe(checked.CheckedTypeId, scope.scheme_vars);
        defer self.allocator.free(vars);
        const bound = try self.allocator.alloc(TypeId, vars.len);
        defer self.allocator.free(bound);
        for (bound, 0..) |*slot, index| slot.* = try self.program.store.variable(@intCast(index));
        const env: types.Env = .{ .module = self.module, .vars = vars, .bound = bound };
        const fn_ty = try self.program.converter().convert(self.module, closure_ty, env);
        const capture_types = try self.allocator.alloc(TypeId, captures.len);
        defer self.allocator.free(capture_types);
        for (captures, capture_types) |capture, *capture_ty| capture_ty.* = try self.program.converter().convert(self.module, self.bodies().patternType(capture.pattern), env);
        return try self.program.lambdaWorker(outer, lambda_expr, captures, capture_types, fn_ty, own, null);
    }

    /// The scope a function value of local procedure `local` is built in.
    /// From `declaration`, it is the context's callee's; otherwise it is the
    /// worker of this worker's chain that declares the procedure, whose
    /// body this body is or is nested in.
    fn localProcWorker(self: *Builder, local: checked.LocalProcedureBinding, declaration: ?*Declaration) Allocator.Error!LocalProcScope {
        const closure_expr = self.bodies().expr(local.expr);
        const lambda_expr = switch (closure_expr.data) {
            .lambda => local.expr,
            .closure => |closure| closure.lambda,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a local procedure's expression is not a lambda or closure"),
        };
        const captures = try self.program.siteCaptures(self.module, local.expr);
        const context = declaration orelse {
            const enclosing = try self.enclosingLocal(lambda_expr);
            var scope_worker = self.worker_id;
            const found = while (true) {
                if (self.program.worker_ids.get(.{ .lambda = .{ .module = self.module, .expr = lambda_expr, .outer = scope_worker } })) |id| break id;
                switch (self.program.worker(scope_worker).key) {
                    // The chain's procedure declares it but never lowered
                    // its declaration here: the chain is a stored closure
                    // of that procedure, whose body ran at compile time.
                    .lambda => |key| {
                        if (enclosing.get()) |scope_id| if (try self.program.localScope(key.module, key.expr)) |own| if (own == scope_id)
                            break try self.declaredLambdaWorker(scope_worker, lambda_expr, closure_expr.ty, captures);
                        scope_worker = key.outer;
                    },
                    .template => if (if (try self.localProcOwnerTemplate(lambda_expr)) |owner| self.isTemplateWorker(scope_worker, owner) else false)
                        break try self.declaredLambdaWorker(scope_worker, lambda_expr, closure_expr.ty, captures)
                    else
                        invariant("a local procedure's function value is built outside its declaring body with no declaration context"),
                    .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a local procedure's function value is built outside its declaring body with no declaration context"),
                }
            };
            const declaring = self.program.worker(scope_worker).*;
            return .{
                .declaring = scope_worker,
                .worker = found,
                .bound = self.env.bound[0..declaring.scheme_vars.len],
                .table = try self.scopeTableWord(scope_worker),
                .declaration = null,
            };
        };
        // A procedure built from a declaration context is a method of a type
        // its callee's body declares. What it captures are the other local
        // procedures of that body it refers to (`localProcCaptureValue`).
        return .{
            .declaring = context.worker,
            .worker = try self.declaredLambdaWorker(context.worker, lambda_expr, closure_expr.ty, captures),
            .bound = try self.lexicalBound(.{ .declaration = context }),
            .table = try self.lexicalTable(.{ .declaration = context }),
            .declaration = context,
        };
    }

    /// What a function value of a local procedure captures for `capture`:
    /// the value its declaration captured (`declared`), when this body
    /// declared it; built from the declaration context `declaration`, the
    /// function value of the other local procedure of the callee's body it
    /// names, built from the same context, since a method of a type declared
    /// in a function body captures only the local procedures it refers to;
    /// otherwise the value visible here.
    fn localProcCaptureValue(self: *Builder, capture: checked.CheckedCapture, declared: ?LocalId, declaration: ?*Declaration) Allocator.Error!LocalId {
        if (declared) |value| return value;
        if (declaration != null) {
            const local = (try self.program.localProcBinding(self.module, capture.pattern)) orelse
                invariant("a local procedure built from a declaration context captures a value that is not a local procedure");
            return try self.localProcValue(local);
        }
        return self.binders.get(capture.pattern) orelse invariant("a local procedure's capture is not visible where the procedure is used");
    }

    /// The function value of a local procedure: the closure its declaration
    /// bound, or, inside the procedure's own body, the same closure rebuilt
    /// from the captures the body received (`localProcClosure`).
    pub fn localProcValue(self: *Builder, local: checked.LocalProcedureBinding) Allocator.Error!LocalId {
        const declaration = if (local.is_alias) null else try self.localProcDeclaration(switch (self.bodies().exprDataKind(local.expr)) {
            .lambda => local.expr,
            .closure => self.bodies().exprDataOf(local.expr, .closure).lambda,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a local procedure's expression is not a lambda or closure"),
        });
        if (declaration == null) {
            // The entry chain reads only values the entry chain defines.
            if (self.binders.get(local.binder)) |value| {
                if (!self.emitting_entry or self.entry_locals.contains(value)) return value;
            }
        }
        if (local.is_alias) invariant("an alias is used only after its declaration binds it");
        const closure = try self.localProcClosure(local);
        if (self.program.worker(closure.callee).direct) invariant("a function value was built of a local procedure only direct calls reach");
        // A procedure whose calls pass its table captures none.
        const inputs = closure.inputs;
        // A value built from entry locals only is built once, in the entry
        // chain, for every reference, and one that also reads after-frame
        // locals once, in the after-frame chain; one reading a value the
        // body computes is built where it is referenced.
        var placement: enum { entry, after_frame, reference } = .entry;
        for (closure.values) |value| {
            if (self.entry_locals.contains(value)) continue;
            if (self.after_frame_locals.contains(value)) {
                placement = .after_frame;
                continue;
            }
            placement = .reference;
            break;
        }
        const all_closed = try self.allClosed(closure.capture_types);
        const value = switch (placement) {
            .reference => return if (all_closed)
                try self.packClosure(closure.callee, closure.values, closure.capture_types, inputs)
            else
                try self.packDynamicClosure(closure.callee, closure.values, closure.capture_types, inputs),
            .entry => if (all_closed)
                try self.emitIntoEntry(packClosure, .{ closure.callee, closure.values, closure.capture_types, inputs })
            else
                try self.emitIntoEntry(packDynamicClosure, .{ closure.callee, closure.values, closure.capture_types, inputs }),
            .after_frame => if (all_closed)
                try self.emitIntoAfterFrame(packClosure, .{ closure.callee, closure.values, closure.capture_types, inputs })
            else
                try self.emitIntoAfterFrame(packDynamicClosure, .{ closure.callee, closure.values, closure.capture_types, inputs }),
        };
        if (declaration == null) try self.binders.put(self.allocator, local.binder, value);
        return value;
    }

    /// What the function value of a local procedure packs, referenced
    /// inside its own body or a nested function: its captures, which the
    /// checker makes visible wherever the procedure is, and the scope it was
    /// declared in, whose descriptors and dictionaries this body holds.
    fn localProcClosure(self: *Builder, local: checked.LocalProcedureBinding) Allocator.Error!LocalProcClosure {
        return try self.localProcClosureWithCaptures(local, false);
    }

    fn localProcClosureWithCaptures(self: *Builder, local: checked.LocalProcedureBinding, comptime static_captures: bool) Allocator.Error!LocalProcClosure {
        const lambda_expr = switch (self.bodies().exprDataKind(local.expr)) {
            .lambda => local.expr,
            .closure => self.bodies().exprDataOf(local.expr, .closure).lambda,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a local procedure's expression is not a lambda or closure"),
        };
        const scope = try self.localProcWorker(local, try self.localProcDeclaration(lambda_expr));
        const target = scope.worker;
        const target_worker = self.program.worker(target).*;
        const values = try self.program.arena.allocator().alloc(LocalId, if (static_captures) 0 else target_worker.captures.len);
        if (!static_captures) {
            const declared = self.declared_captures.get(target_worker.key.lambda.expr);
            for (target_worker.captures, values, 0..) |capture, *value, index| {
                value.* = try self.localProcCaptureValue(capture, if (declared) |captured| captured[index] else null, scope.declaration);
            }
        }
        // A procedure whose calls pass its table captures none.
        const inputs: []const Word = if (self.program.perCall(target)) &.{} else try self.lambdaInputs(target, scope.table, &.{});
        return .{
            .callee = target,
            .values = values,
            .capture_types = target_worker.capture_types,
            .inputs = inputs,
            .scope_table = scope.table,
            .static_scope = if (static_captures) scope else null,
        };
    }

    /// The own scheme of generalized-local scope `scope_id` of this body's
    /// module (`Program.localScheme`).
    pub fn localScheme(self: *Builder, scope_id: checked.DispatchScopeId) Allocator.Error!lower.LocalScheme {
        return try self.program.localScheme(self.module, scope_id);
    }

    /// A call of a generalized local procedure: its function value, called
    /// with an argument record of the call's instantiation of the
    /// procedure's own scheme (descriptors, then dictionaries) followed by
    /// the explicit arguments. A procedure only direct calls reach has no
    /// function value: its worker is called with the values it captures,
    /// the explicit arguments, and its table at that instantiation.
    pub fn lowerGeneralizedLocalCall(self: *Builder, expr_id: ExprId, call: @FieldType(bodies_mod.ExprData, "call"), local: checked.LocalProcedureBinding) Allocator.Error!void {
        const direct = try self.program.directCallsOnly(self.module, local.expr);
        const closure: ?LocalId = if (direct) null else try self.localProcValue(local);
        const evidence = self.view.view.static_dispatch_plans.siteEvidence(call.func) orelse &.{};
        // The procedure's own variables take the types the call's
        // instantiation of its type gives them; the enclosing scope's stay as
        // they are here.
        const scope_id = local.dispatch_scope orelse invariant("a generalized local procedure has no checked scheme scope");
        const place = try self.localProcWorker(local, try self.localProcDeclaration(self.localProcLambda(local.expr)));
        const declared_scheme = try self.program.declaredScheme(place.declaring, scope_id);
        const scheme = declared_scheme.scheme;
        const instance = try self.instantiateLocal(declared_scheme, .{
            .vars = self.program.worker(place.declaring).scheme_vars,
            .bound = place.bound,
            .row_nodes = self.lexicalRowNodes(place.lexical()),
        }, .{ .use_ty = try self.valueType(call.func), .subst = self.siteSubstitution(call.func), .evidence = evidence, .site = self.readingScope() });
        const own_types = instance.ownTypes();
        const fn_ty = try self.program.wholeTypeAt(declared_scheme.scope.fn_ty, instance.row_nodes, instance.bound);
        const params, const ret = switch (self.program.store.get(fn_ty)) {
            .function => |function| .{ try self.allocator.dupe(TypeId, self.program.store.span(function.args)), function.ret },
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a local procedure's type is not a function type"),
        };
        defer self.allocator.free(params);
        if (params.len != call.args.len) invariant("a local procedure call's arity differs from its type");
        const arg_types = try self.program.arena.allocator().alloc(TypeId, call.args.len);
        for (call.args, arg_types) |arg, *arg_ty| arg_ty.* = try self.valueType(arg);
        // The procedure's own scheme's descriptors, dictionaries and
        // literal arguments, which the call passes with its arguments.
        const own_words = own_types.len + scheme.dictionaries.len + scheme.literal_requirements.len;
        const words = try self.allocator.alloc(Word, own_words);
        defer self.allocator.free(words);
        const context = self.localParamContext(scheme, instance);
        const overrides = try self.evidenceOverrides(evidence, context.params);
        for (own_types, words[0..own_types.len]) |ty, *desc| desc.* = try self.descWordIn(ty, overrides);
        const literals = words[own_types.len + scheme.dictionaries.len ..];
        try self.fillLiteralArgs(null, .{ .use = call.func }, literals);
        if (scheme.dictionaries.len != 0) {
            const dicts = try self.localSchemeDictionaries(place, scope_id, scheme, context, own_types, .{ .descs = words[0..own_types.len], .literals = literals }, evidence, self.readingScope(), null);
            @memcpy(words[own_types.len..][0..scheme.dictionaries.len], dicts);
        }
        // The call passes the procedure's table: its inputs are the
        // declaring worker's table, then its own scheme's descriptors,
        // dictionaries and literal arguments.
        const declared = try self.localProcClosure(local);
        const target = self.program.worker(declared.callee).*;
        if (target.own_descs != own_types.len or target.own_dicts != scheme.dictionaries.len or target.own_literals != scheme.literal_requirements.len) invariant("a local procedure call's own words differ from its worker's");
        const table_inputs = try self.lambdaInputs(declared.callee, declared.scope_table, words);
        if (direct) {
            try self.push(.{ .finish_direct_local_call = .{
                .callee = declared.callee,
                .captures = declared.values,
                .inputs = try self.program.arena.allocator().dupe(Word, table_inputs),
                .params = try self.program.arena.allocator().dupe(TypeId, params),
                .arg_types = arg_types,
                .ret = ret,
                .result = try self.callResultType(expr_id, ret, try self.exprType(expr_id)),
                .hand_on = self.result_exprs.contains(expr_id),
                .step_slot = self.step_slot_exprs.contains(expr_id),
            } });
            return try self.pushExprsReversed(call.args);
        }
        try self.push(.{ .finish_local_call = .{
            .closure = closure.?,
            .words = try self.program.arena.allocator().dupe(Word, &.{try self.tableWord(declared.callee, table_inputs)}),
            .params = try self.program.arena.allocator().dupe(TypeId, params),
            .ret = ret,
            .arg_types = arg_types,
            .result = try self.exprType(expr_id),
        } });
        try self.pushExprsReversed(call.args);
    }

    pub fn finishLocalCall(self: *Builder, closure: LocalId, word_values: []const Word, params: []const TypeId, ret: TypeId, arg_types: []const TypeId, result_ty: TypeId) Allocator.Error!void {
        const words = try self.materializeAll(word_values);
        defer self.allocator.free(words);
        const args = try self.popValues(@intCast(params.len));
        defer self.allocator.free(args);
        // The procedure stores record fields its own way where its kinds
        // are its own scheme's (design.md "Field Kinds").
        for (args, arg_types, params) |*arg, arg_ty, param_ty| arg.* = try self.adaptValue(arg.*, arg_ty, param_ty);
        if (words.len == 0 and args.len == 1 and self.canPassUnaryArgument(closure, args[0])) {
            const target = try self.callErased(closure, args[0], ret);
            return self.pushValue(try self.adaptValue(target, ret, result_ty));
        }
        const desc = try self.argsDesc(@intCast(words.len), try self.descWords(params));
        const product = try self.productShapeFields(words.len, params, &.{}, &.{});
        const record = try self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = desc, .storage = .frame }, .product = product });
        const fields = try std.mem.concat(self.allocator, LocalId, &.{ words, args });
        defer self.allocator.free(fields);
        try self.emitDyn(record, .{ .record = .{ .desc = desc, .fields = try self.store.addLocalSpan(fields) } });
        const target = try self.callErased(closure, record, ret);
        try self.pushValue(try self.adaptValue(target, ret, result_ty));
    }

    /// A call of a local procedure only direct calls reach whose scheme is
    /// not its own (`NestedProcSite.direct_calls_only`): its worker called
    /// with the values it captures, the call's arguments at the call's
    /// function type, and its table, whose inputs are the declaring worker's
    /// table, as its function value would have captured them.
    fn lowerDirectLocalCall(self: *Builder, expr_id: ExprId, call: @FieldType(bodies_mod.ExprData, "call"), local: checked.LocalProcedureBinding) Allocator.Error!void {
        const closure = try self.localProcClosure(local);
        const function = switch (self.program.store.get(try self.valueType(call.func))) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a called value's type is not a function type"),
        };
        const params = try self.program.arena.allocator().dupe(TypeId, self.program.store.span(function.args));
        if (params.len != call.args.len) invariant("a local procedure call's arity differs from its type");
        try self.push(.{ .finish_direct_local_call = .{
            .callee = closure.callee,
            .captures = closure.values,
            .inputs = closure.inputs,
            .params = params,
            .arg_types = &.{},
            .ret = function.ret,
            .result = try self.callResultType(expr_id, function.ret, try self.exprType(expr_id)),
            .hand_on = self.result_exprs.contains(expr_id),
            .step_slot = self.step_slot_exprs.contains(expr_id),
        } });
        try self.pushExprsReversed(call.args);
    }

    /// Pop the arguments of a call of a local procedure only direct calls
    /// reach and call its worker `callee`: the values it captures, then the
    /// arguments, adapted from `arg_types` to the procedure's `params` when
    /// the call gives them (design.md "Field Kinds"), then its table at
    /// `inputs`. A call from the procedure's own body at its own inputs
    /// passes the table the body received, so a self tail call loops.
    pub fn finishDirectLocalCall(self: *Builder, callee: WorkerId, captures: []const LocalId, inputs: []const Word, params: []const TypeId, arg_types: []const TypeId, ret: TypeId, result_ty: TypeId) Allocator.Error!void {
        const args = try self.popValues(@intCast(params.len));
        defer self.allocator.free(args);
        if (arg_types.len != 0) {
            for (args, arg_types, params) |*arg, arg_ty, param_ty| arg.* = try self.adaptValue(arg.*, arg_ty, param_ty);
        }
        // A call whose result holds exactly one erased-callable slot hands
        // this body's unconsumed reuse allocation to the callee's variant
        // that receives one of its kind.
        var target_worker = callee;
        const hand_on = self.hand_on_armed;
        self.hand_on_armed = false;
        const step_slot = self.step_slot_armed;
        self.step_slot_armed = false;
        // A call producing a loop's iterable that is its iterator receives
        // the loop's step slot instead.
        const reuse = if (step_slot) try self.handOnStepSlot(&target_worker, ret, inputs) else try self.handOnReuse(hand_on, &target_worker, ret, inputs);
        const table: ?LocalId = if (self.isOwnTable(target_worker, inputs)) self.table_local else try self.tableLocal(target_worker, inputs);
        const all = try self.allocator.alloc(LocalId, captures.len + args.len + @intFromBool(table != null) + @intFromBool(reuse != null));
        defer self.allocator.free(all);
        @memcpy(all[0..captures.len], captures);
        @memcpy(all[captures.len..][0..args.len], args);
        if (table) |local| all[captures.len + args.len] = local;
        if (reuse) |local| all[all.len - 1] = local;
        const target = try self.localOf(ret, .frame);
        try self.emitWorkerCall(target, target_worker, captures.len, params, all);
        try self.pushValue(try self.adaptValue(target, ret, result_ty));
    }

    /// Emit a direct call of `callee` into `target`, with `args`: the
    /// `capture_count` values a local procedure captures, then the explicit
    /// arguments, values of `arg_types`, then the hidden ones.
    pub fn emitWorkerCall(self: *Builder, target: LocalId, callee: WorkerId, capture_count: usize, arg_types: []const TypeId, args: []const LocalId) Allocator.Error!void {
        const worker = self.program.worker(callee).*;
        if (worker.params.len != arg_types.len) invariant("a direct call's arity differs from its worker's");
        var groups: std.ArrayList(u32) = .empty;
        defer groups.deinit(self.allocator);
        // A captured value's type is its worker's own.
        for (worker.capture_types[0..capture_count], 0..) |ty, position| try self.appendParamSlots(&groups, position, args[position], ty, ty);
        for (arg_types, worker.params, capture_count..) |arg_ty, param_ty, position| try self.appendParamSlots(&groups, position, args[position], arg_ty, param_ty);
        try self.emitLinear(.{ .assign_call = .{
            .target = target,
            .proc = worker.proc,
            .args = try self.store.addLocalSpan(args),
            .extra = try self.store.addOptionalStmtRow(LIR.CallExtra, .{ .param_slots = try self.store.addU32Span(groups.items) }),
            .next = undefined,
        } });
        self.last_call_result = target;
    }

    /// Append to `groups` where the ownership slots of `arg`, a value of
    /// `arg_ty` passed at `position`, lie in a parameter of type `param_ty`
    /// (`LIR.CallExtra.param_slots`), when that parameter is a dynamic
    /// product. A field both types name, or both tuples have, is one field;
    /// any other field of the argument is in the parameter's rest. A field
    /// whose type is open in the parameter is one slot there.
    fn appendParamSlots(self: *Builder, groups: *std.ArrayList(u32), position: usize, arg: LocalId, arg_ty: TypeId, param_ty: TypeId) Allocator.Error!void {
        if (try self.closed(param_ty)) return;
        const param = try self.structuralType(param_ty);
        var param_has_rest = false;
        const param_names: []const types.Field = switch (self.program.store.get(param)) {
            .record => |record| blk: {
                param_has_rest = record.ext.get() != null;
                break :blk self.program.store.fieldSpan(record.fields);
            },
            .tuple => &.{},
            .primitive, .empty_record, .tag_union, .list, .box, .nominal, .function, .variable => return,
        };
        const layouts = &self.program.result.layouts;
        const value = self.store.getLocal(arg);
        const shape: ?LIR.ProductShape = if (value.product == .none) null else self.store.stmtRow(value.product);
        if (shape == null) {
            const arg_layout = layouts.getLayout(value.layout_idx);
            if (arg_layout.tag != .struct_ or !layouts.layoutContainsRefcounted(arg_layout)) return;
        }
        const slot_count = if (shape) |known| collections.GuardedList.at(self.store.getU32Span(known.slots), known.layouts.len) else layouts.ownershipSlotCount(value.layout_idx);

        const param_fields = try self.structComponentTypes(param);
        defer self.allocator.free(param_fields);
        const param_first = try self.allocator.alloc(u32, param_fields.len + 1);
        defer self.allocator.free(param_first);
        param_first[0] = 0;
        for (param_fields, 0..) |field, index| {
            const field_layout = if (try self.closed(field)) try self.program.layouts.layoutOf(field) else try layouts.dynamicLayout();
            param_first[index + 1] = param_first[index] + layouts.ownershipSlotCount(field_layout);
        }
        const rest_slot = param_first[param_fields.len];

        const given = try self.structuralType(arg_ty);
        const given_names: []const types.Field = switch (self.program.store.get(given)) {
            .record => |record| self.program.store.fieldSpan(record.fields),
            .tuple => &.{},
            .primitive, .empty_record, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a product parameter's argument is no product"),
        };
        const given_fields = try self.structComponentTypes(given);
        defer self.allocator.free(given_fields);

        const start = groups.items.len;
        try groups.appendSlice(self.allocator, &.{ @intCast(position), slot_count });
        // An open row's own rest, the argument's last slot, is in the
        // parameter's.
        try groups.appendNTimes(self.allocator, rest_slot, slot_count);
        const slots = groups.items[start + 2 ..];
        for (given_fields, 0..) |field, index| {
            const param_index = if (given_names.len == 0) index else for (param_names, 0..) |param_name, param_index| {
                if (param_name.name == given_names[index].name) break param_index;
            } else {
                if (!param_has_rest) invariant("a closed row's parameter lacks a field of its argument");
                continue;
            };
            const first = if (shape) |known| collections.GuardedList.at(self.store.getU32Span(known.slots), index) else layouts.ownershipSlotBase(value.layout_idx, @intCast(index));
            const count = if (shape) |known| collections.GuardedList.at(self.store.getU32Span(known.slots), index + 1) - first else layouts.ownershipSlotCount(try self.program.layouts.layoutOf(field));
            const whole = !try self.closed(param_fields[param_index]);
            if (!whole and count != param_first[param_index + 1] - param_first[param_index]) invariant("a closed field's slots differ between an argument and its parameter");
            for (slots[first..][0..count], 0..) |*slot, offset| slot.* = param_first[param_index] + if (whole) 0 else @as(u32, @intCast(offset));
        }
    }

    /// Whether the table of worker `callee` at `inputs` is this worker's own
    /// table: `callee` is this worker or the procedure it varies (`isSelf`),
    /// and each input is the same input of this worker's table.
    fn isOwnTable(self: *Builder, callee: WorkerId, inputs: []const Word) bool {
        if (!self.isSelf(callee) or self.table_local == null) return false;
        if (inputs.len != self.program.inputCount(callee)) return false;
        for (inputs, 0..) |word, index| {
            const named = switch (word) {
                .recipe => |named| named,
                .static => return false,
            };
            switch (self.recipes.get(self.recipes.resolve(named))) {
                .input => |input| if (input != index) return false,
                .inherited, .scope_table, .desc, .args_desc, .callable, .table, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => return false,
            }
        }
        return true;
    }

    /// A procedure used as a function value at function type `use_ty`: an
    /// immortal callable of its dictionary entry, capturing the use site's
    /// hidden arguments.
    pub fn procedureValue(self: *Builder, expr_id: ExprId, use: checked.ProcedureUseTemplate, required: ?checked.PlatformRequiredProcedureResolvedRef, use_ty: TypeId) Allocator.Error!void {
        const callee = try self.procedureUseCallee(use);
        if (callee == .callable_eval) return try self.push(.{ .restore_callable_eval = .{ .module = callee.callable_eval.module, .template = callee.callable_eval.template, .ty = use_ty, .read = .{ .use = expr_id } } });
        const target = callee.target();
        const instance = try self.procedureUseInstance(callee, expr_id, required, use_ty);
        defer self.allocator.free(instance.hidden);
        const value = try self.materialize(try self.composeDictionary(try self.program.methodEntryWorker(target), instance.hidden));
        // The procedure stores record fields its own way where its kinds are
        // its own scheme's (design.md "Field Kinds"); the value is adapted to
        // the representation its use calls it with.
        const target_worker = self.program.worker(target).*;
        const own_fn = try self.program.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
        try self.pushValue(try self.adaptValue(value, try self.program.signatureAt(target, own_fn, instance.bound), use_ty));
    }

    /// The instantiation of the procedure `callee` that use `expr_id`, at
    /// function type `use_ty`, names: of a platform requirement `required`
    /// when it is one, whose call checking recorded no edge for, so its
    /// literal arguments derive from the use's instantiation as its
    /// dictionaries do.
    fn procedureUseInstance(self: *Builder, callee: Callee, expr_id: ExprId, required: ?checked.PlatformRequiredProcedureResolvedRef, use_ty: TypeId) Allocator.Error!CallInstance {
        const subst = self.siteSubstitution(expr_id);
        const evidence = self.view.view.static_dispatch_plans.siteEvidence(expr_id) orelse &.{};
        return switch (callee) {
            .worker => |worker_id| if (required) |requirement|
                try self.requiredInstanceAt(worker_id, requirement, subst, use_ty, .literal)
            else
                try self.callInstanceAt(worker_id, subst, evidence, use_ty, .{ .use = expr_id }),
            .alias => |alias| if (required) |requirement|
                try self.requiredAliasInstance(alias, requirement, use_ty)
            else
                try self.aliasUseInstance(alias, subst, evidence, use_ty, .{ .use = expr_id }),
            .callable_eval => invariant("a computed callable has no instantiation"),
        };
    }

    /// A read of a stored constant: its immutable representation at `ty`
    /// (design.md "Compile-Time Evaluation Strategy").
    /// Restore stored constant `stored` read at `ty`: at `ty` when it is
    /// closed, and otherwise at the value's own stored type, re-tagged to
    /// `ty`.
    fn pushStoredRestore(self: *Builder, source: lower.ConstSource, stored: checked.StoredConstTemplate, ty: TypeId, root: ?checked.ComptimeRootId) Allocator.Error!void {
        if (root) |id| if (self.program.module(source.module).view.compile_time_roots.root(id).needsEvaluation(.boxy)) invariant("a stored root read bypassed strategy readiness");
        if (self.program.store.isClosed(ty)) return try self.push(.{ .restore = .{ .source = source, .node = stored.node, .ty = ty, .root = root } });
        const stored_ty = try self.constType(source, stored.root_type);
        try self.push(.{ .retag = .{ .from = stored_ty, .to = ty } });
        try self.push(.{ .restore = .{ .source = source, .node = stored.node, .ty = stored_ty, .root = root } });
    }

    /// The edge a use `expr` of this body's module instantiates its scheme
    /// at: its own, or, for a destructuring scheme alias's lookup lowered at
    /// a use of a name it binds, that use's.
    fn useEdge(self: *const Builder, expr: ExprId) checked.LiteralEdge {
        if (self.destructured_use) |destructured| {
            if (destructured.module == self.module and destructured.lookup == expr) return .{ .use = destructured.use };
        }
        if (self.pattern_base) |pattern| {
            if (pattern.module == self.module and pattern.lookup == expr) return .{ .pattern_base = pattern.root };
        }
        return .{ .use = expr };
    }

    /// The literal requirement of the scheme of `wrapper`, a polymorphic
    /// constant's entry wrapper, that is the constant's own value.
    fn constantInstanceRequirement(self: *Builder, wrapper: WorkerId) ?u32 {
        const worker = self.program.worker(wrapper).*;
        if (worker.literal_scopes.len == 0) return null;
        for (worker.literal_scopes[0], 0..) |requirement, index| {
            if (requirement.edge == .literal and requirement.site.kind == .constant_instance) return @intCast(index);
        }
        return null;
    }

    /// Push the value at `ty` of the polymorphic constant whose entry
    /// wrapper is `wrapper`, read through edge `edge` of this body: the
    /// stored instance a closed use's root holds, or the instance this
    /// body's own literal argument forwards (design.md "Polymorphic
    /// Constants"). Nothing computes the constant here.
    fn readConstantInstance(self: *Builder, wrapper: WorkerId, edge: checked.LiteralEdge, ty: TypeId) Allocator.Error!void {
        const own = self.constantInstanceRequirement(wrapper) orelse invariant("a read of a polymorphic constant names an entry wrapper that carries no instance");
        const args = self.edgeArgs(edge);
        if (own >= args.len) invariant("a read of a polymorphic constant has no instance argument");
        switch (args[own]) {
            .root => |root| {
                const instance = self.view.view.compile_time_roots.root(root);
                if (instance.boxy_value) |stored| return try self.pushStoredRestore(.{ .module = self.module }, stored, ty, root);
                switch (instance.payloadFor(.boxy)) {
                    .const_node => |node| {
                        // A weak variable can remain open in the reader, but
                        // storage always has the instance's sealed layout.
                        const restore_ty = if (self.program.store.isClosed(ty)) ty else blk: {
                            const sealed = try self.program.converter().convert(self.module, instance.checked_type, .{ .module = self.module, .vars = &.{}, .bound = &.{} });
                            try self.push(.{ .retag = .{ .from = sealed, .to = ty } });
                            break :blk sealed;
                        };
                        return try self.push(.{ .restore = .{ .source = .{ .module = self.module }, .node = node, .ty = restore_ty, .root = root } });
                    },
                    .pending, .unevaluated, .fn_value, .discarded, .expect, .runtime => {},
                }
            },
            .forwarded => {},
            // An instance whose variables no use fixes is a sealed root.
            .unbound => invariant("a polymorphic constant's instance is unbound"),
        }
        try self.callInstanceThunk(try self.literalArg(args[own]), ty);
    }

    /// Push the value of `ty` the immortal thunk `word` produces.
    fn callInstanceThunk(self: *Builder, word: Word, ty: TypeId) Allocator.Error!void {
        const thunk = try self.literalThunkLocal(word);
        const fn_ty = try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = ty, .effectful = false } });
        try self.pushValue(try self.emitErasedCall(thunk, fn_ty, &.{}, ty));
    }

    /// The entry wrapper worker of callable-eval binding `template` of
    /// `module`: the procedure computing the binding's value.
    fn callableEvalWrapper(self: *Builder, module: ModuleIndex, template: checked.CallableEvalTemplateId) Allocator.Error!WorkerId {
        const root = self.program.module(module).view.callable_eval_templates.templates[@backingInt(template)].root;
        const wrapper = self.program.wrapper_by_root.get(.{ .module = module, .root = root }) orelse
            invariant("a callable-eval binding's root has no entry wrapper");
        return try self.program.templateRefWorker(wrapper);
    }

    /// The compile-time root whose value a stored constant reference is.
    fn rootOfConstRef(owner: *const types.ModuleView, const_ref: checked.ConstRef) ?checked.ComptimeRootId {
        return switch (const_ref.owner) {
            .hoisted_root => |hoisted| hoisted.root,
            .top_level_binding => |top_level| owner.view.compile_time_roots.lookupIdByPattern(top_level.pattern),
        };
    }

    /// Read the constant `use` names at use `expr_id`. A platform's use of
    /// the app binding that satisfies a requirement (`required`) has no
    /// checked edge of its own: checking pairs the two after the platform's
    /// use, so the read's literal arguments derive from its instantiation,
    /// as those of a platform's use of an app procedure do
    /// (`requiredInstanceAt`).
    pub fn restoreConstUse(self: *Builder, expr_id: ExprId, use: checked.ConstUseTemplate, required: bool, ty: TypeId) Allocator.Error!void {
        const owner = self.program.moduleByKey(use.const_ref.artifact);
        self.program.assertConstReadable(owner, use.const_ref);
        const template = owner.view.const_templates.get(use.const_ref);
        if (rootOfConstRef(owner, use.const_ref)) |root_id| {
            const root = owner.view.compile_time_roots.root(root_id);
            if (root.boxy_value) |stored| return try self.pushStoredRestore(.{ .module = owner.index }, stored, ty, root_id);
            if (root.payloadFor(.boxy) == .pending and template.state == .stored_const) return try self.pendingValueRead(owner.index, root_id, ty);
        }
        switch (template.state) {
            .stored_const => |stored| try self.pushStoredRestore(.{ .module = owner.index }, stored, ty, rootOfConstRef(owner, use.const_ref)),
            // A polymorphic constant is the instance its use's edge names
            // (design.md "Polymorphic Constants"). A constant this
            // compile-time program evaluates is read from its slot. A
            // constant whose type is a platform's abstract type is its entry
            // procedure's value at the app's type, which no compile-time
            // evaluation of the platform could produce.
            .eval_template => |eval| {
                const wrapper = try self.program.templateRefWorker(eval.entry_template);
                // A required value never generalizes (design.md
                // "Platform-Required Values"), so it is never a polymorphic
                // constant's instance.
                if (self.constantInstanceRequirement(wrapper) != null) {
                    if (required) invariant("a platform-required value is a polymorphic constant");
                    return try self.readConstantInstance(wrapper, self.useEdge(expr_id), ty);
                }
                if (rootOfConstRef(owner, use.const_ref)) |root| if (try self.program.readsRootSlot(owner.index, root)) return try self.pendingValueRead(owner.index, root, ty);
                const read_ty = try self.exprType(expr_id);
                const fn_ty = try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = read_ty, .effectful = false } });
                const edge: checked.LiteralEdge = if (required) .literal else .{ .use = expr_id };
                const instance = try self.callInstanceAt(wrapper, self.siteSubstitution(expr_id), self.view.view.static_dispatch_plans.siteEvidence(expr_id) orelse &.{}, fn_ty, edge);
                defer self.allocator.free(instance.hidden);
                try self.finishCall(wrapper, instance.hidden, instance.bound, &.{}, instance.ret, read_ty);
            },
            .unimplemented => |unimplemented| {
                self.region = unimplemented.region;
                try self.crashValue(@import("../common.zig").unimplemented_declaration_crash, ty);
            },
            .reserved => {
                if (!self.program.input.compile_time) invariant("a constant read at runtime was not stored by compile-time evaluation");
                const root = switch (use.const_ref.owner) {
                    .top_level_binding => |top_level| owner.view.compile_time_roots.lookupIdByPattern(top_level.pattern) orelse invariant("a reserved constant has no compile-time root"),
                    .hoisted_root => |hoisted| hoisted.root,
                };
                try self.pendingValueRead(owner.index, root, ty);
            },
        }
    }

    /// Restore stored constant `node` of `module` at `ty`, pushing tasks for
    /// its components first.
    pub fn restoreStep(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, raw_ty: TypeId, root: ?checked.ComptimeRootId) Allocator.Error!void {
        const const_store = self.program.constStore(source);
        // Every restore starts at a closed type (`pushStoredRestore`), and a
        // closed type's components are closed. A completed function's
        // capture is restored at its own type, which may name a variable
        // its representation never stores (a phantom or function-only
        // nominal argument); its nominal's backing no longer names it.
        if (!try self.closed(raw_ty)) invariant("a stored value is restored at a type whose representation is open");
        const ty = try self.structuralType(raw_ty);
        const key: lower.Program.StoredValueKey = .{ .module = source.module, .node = node, .ty = raw_ty };
        if (const_store.imageOf(node)) |image| return try self.restoreImageStep(source, node, image, raw_ty);
        const data = const_store.get(node);
        // A discriminant-only tag is a scalar value: its read is its
        // construction (design.md "Compile-Time Evaluation").
        const enum_tag = try self.storedEnumTag(source, node, raw_ty);
        if (self.program.stored_value_slots.get(key)) |slot| {
            return self.pushValue(if (enum_tag) |name| try self.enumConstant(raw_ty, name, slot) else try self.staticRead(slot));
        }
        // A value built from parts is remembered where its parts are
        // restored (`restorePartStep`), and a failed value has no slot.
        const remembered_here = switch (data) {
            .image, .boxy_fn, .nominal, .fn_value => true,
            .pending, .crash, .checked_error, .box, .tuple, .record, .tag, .list => false,
        };
        if (remembered_here) try self.push(.{ .remember_static_value = key });
        switch (data) {
            .pending => invariant("a stored constant was never filled"),
            .crash => |message| {
                if (root) |failed| {
                    // The value is a root's whose evaluation failed and was
                    // reported: this read fails as that root did.
                    const literal = try self.store.insertString(const_store.strBytes(message));
                    try self.emitTerminal(.{ .crash = .{
                        .msg = .{ .literal = literal },
                        .extra = try self.store.addStmtRow(LIR.CrashExtra, .{ .failed_value = .{
                            .owner = self.program.lowering_module_ids[@backingInt(source.module)],
                            .producer = .{ .checked = failed },
                        } }),
                    } });
                    try self.pushValue(try self.localOf(raw_ty, .frame));
                } else {
                    try self.crashValue(const_store.strBytes(message), raw_ty);
                }
            },
            .checked_error => |message| {
                const literal = try self.store.insertString(const_store.strBytes(message));
                try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal }, .checked_error = true } });
                try self.pushValue(try self.localOf(raw_ty, .frame));
            },
            .boxy_fn => |function| try self.restoreStoredFn(source, const_store.strBytes(function.recipe), function.captures),
            .image => invariant("a stored image reached a node restore"),
            .nominal => |nominal| try self.push(.{ .restore = .{ .source = source, .node = nominal.backing, .ty = ty } }),
            // The body reads the whole value once: its parts are static
            // data, never values of this body.
            .box, .tuple, .record, .tag, .list => {
                try self.push(if (enum_tag) |name| .{ .read_static_enum = .{ .ty = raw_ty, .name = name } } else .read_static_part);
                try self.restorePartStep(source, node, raw_ty);
            },
            // Each strategy stores and restores only its own function
            // representation (design.md "Stored Function Values"): a `.boxy`
            // program's plans store every function as `.boxy_fn`
            // (`ConstStoreWriter.planFunctionStrategy`), and
            // `CompileTimeRoot.payloadFor(.boxy)` is `.pending` for an `.lss`
            // value containing functions, so Boxy evaluates that root itself.
            .fn_value => invariant("Boxy restored an .lss stored function value"),
        }
    }

    /// Restore stored number `scalar`, the value of `node` of `source`, at
    /// `ty` as its literal, whose immutable data is the node's slot.
    fn restoreScalar(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId, scalar: check.ConstStore.ConstScalar) Allocator.Error!void {
        const local = try self.localOf(ty, .frame);
        const value: LIR.LiteralValue = switch (scalar) {
            inline .i8, .i16, .i32, .i64, .u8, .u16, .u32 => |v| .{ .i64_literal = .{ .value = v, .layout_idx = self.store.getLocal(local).layout_idx } },
            .u64 => |v| .{ .i64_literal = .{ .value = @bitCast(v), .layout_idx = self.store.getLocal(local).layout_idx } },
            .i128 => |v| .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = v, .layout_idx = self.store.getLocal(local).layout_idx }) },
            .u128 => |v| .{ .i128_literal = try self.store.addStmtRow(LIR.I128Literal, .{ .value = @bitCast(v), .layout_idx = self.store.getLocal(local).layout_idx }) },
            .f32_bits => |bits| .{ .f32_literal = @bitCast(bits) },
            .f64_bits => |bits| .{ .f64_literal = @bitCast(bits) },
            .dec_bits => |bits| .{ .dec_literal = bits },
        };
        try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = value, .next = undefined } });
        const slot = try self.storedDataSlot(source, node, ty);
        try self.constant_slots.put(self.allocator, local, slot);
        try self.pushValue(local);
    }

    /// Restore root `node` of `source`, stored as image `image`, at
    /// `raw_ty` from its image alone (design.md "Stored Images"): a number
    /// or a discriminant-only tag is its literal, and every other value is
    /// one static datum.
    fn restoreImageStep(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, image: check.ConstStore.ConstImageId, raw_ty: TypeId) Allocator.Error!void {
        const names = self.program.constNames(source);
        const key: lower.Program.StoredValueKey = .{ .module = source.module, .node = node, .ty = raw_ty };
        const literal = self.program.constStore(source).imageLiteral(image);
        const enum_tag: ?types.NameId = if (literal) |decoded| switch (decoded) {
            .tag => |name| try self.enumTagOf(raw_ty, names.tagLabelText(name)),
            .scalar, .str => null,
        } else null;
        if (literal) |decoded| switch (decoded) {
            .scalar => |scalar| {
                try self.push(.{ .remember_static_value = key });
                return try self.restoreScalar(source, node, try self.structuralType(raw_ty), scalar);
            },
            .tag, .str => {},
        };
        if (self.program.stored_value_slots.get(key)) |slot| {
            return self.pushValue(if (enum_tag) |name| try self.enumConstant(raw_ty, name, slot) else try self.staticRead(slot));
        }
        try self.push(if (enum_tag) |name| .{ .read_static_enum = .{ .ty = raw_ty, .name = name } } else .read_static_part);
        try self.pushStoredDataPart(source, node, raw_ty);
    }

    /// The tag name of stored constant `node` when it is a payload-free tag,
    /// possibly inside nominal wrappers, of `ty`, whose representation is
    /// closed, when its committed tag union stores its discriminant alone.
    fn storedEnumTag(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId) Allocator.Error!?types.NameId {
        const const_store = self.program.constStore(source);
        var current = node;
        const tag = while (true) switch (const_store.get(current)) {
            .nominal => |nominal| current = nominal.backing,
            .tag => |tag| break tag,
            .image, .pending, .boxy_fn, .fn_value, .crash, .checked_error, .box, .tuple, .record, .list => return null,
        };
        if (tag.payloads.len != 0) return null;
        return try self.enumTagOf(ty, tag.tag_name);
    }

    /// The payload-free tag `tag_name` of `ty`, whose representation is
    /// closed, when its committed tag union stores its discriminant alone.
    fn enumTagOf(self: *Builder, ty: TypeId, tag_name: []const u8) Allocator.Error!?types.NameId {
        const layouts = &self.program.result.layouts;
        const committed = layouts.getLayout(try self.program.layouts.layoutOf(ty));
        if (committed.tag != .tag_union or layouts.getTagUnionInfo(committed).discriminant_offset != 0) return null;
        return try self.program.store.internName(tag_name);
    }

    /// The stored discriminant-only tag `name` of `ty` as its construction,
    /// which keeps the constant visible to the passes that read a tag's
    /// discriminant; `slot` is the value's immutable data for a use that
    /// stores it in other static data.
    fn enumConstant(self: *Builder, ty: TypeId, name: types.NameId, slot: LIR.StaticDataId) Allocator.Error!LocalId {
        const local = try self.buildTag(ty, name, &.{});
        try self.constant_slots.put(self.allocator, local, slot);
        return local;
    }

    /// Restore stored constant `node` of `source` at `raw_ty` as static data
    /// alone (`Task.restore_part`): push its slot on `static_parts`, with
    /// tasks for its parts first, and emit no statement for it.
    fn restorePartStep(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, raw_ty: TypeId) Allocator.Error!void {
        const const_store = self.program.constStore(source);
        const store = &self.program.store;
        if (!try self.closed(raw_ty)) invariant("a stored value is restored at a type whose representation is open");
        const ty = try self.structuralType(raw_ty);
        const key: lower.Program.StoredValueKey = .{ .module = source.module, .node = node, .ty = raw_ty };
        if (self.program.stored_value_slots.get(key)) |slot| return try self.static_parts.append(self.allocator, slot);
        const data = const_store.get(node);
        // A value that is data alone is its image, one slot however many
        // values it holds; a value stored as nodes holds a function.
        if (const_store.imageOf(node) != null) return try self.pushStoredDataPart(source, node, raw_ty);
        switch (data) {
            .pending => invariant("a stored constant was never filled"),
            .image => try self.pushStoredDataPart(source, node, raw_ty),
            // A function value is built by its own restore, and a failed
            // value fails where it is restored: each is restored as a value,
            // whose slot is the part.
            .crash, .checked_error, .boxy_fn, .fn_value => {
                try self.push(.value_part);
                try self.push(.{ .restore = .{ .source = source, .node = node, .ty = raw_ty } });
            },
            .nominal => |nominal| {
                try self.push(.{ .remember_static_part = key });
                try self.push(.{ .restore_part = .{ .source = source, .node = nominal.backing, .ty = ty } });
            },
            .box => |child| {
                const payload = switch (store.get(ty)) {
                    .box => |payload| payload,
                    .primitive, .empty_record, .record, .tuple, .tag_union, .list, .nominal, .function, .variable => invariant("a stored box restored at a non-Box type"),
                };
                try self.push(.{ .remember_static_part = key });
                try self.push(.{ .finish_static_box = .{ .ty = raw_ty } });
                try self.push(.{ .restore_part = .{ .source = source, .node = child, .ty = payload } });
            },
            .tuple, .record => |children| {
                const component_types: []const TypeId = switch (store.get(ty)) {
                    .tuple => |items| store.span(items),
                    .record => |record| blk: {
                        const fields = store.fieldSpan(record.fields);
                        const storage = try self.program.arena.allocator().alloc(TypeId, fields.len);
                        // An optional field's stored value is its presence
                        // slot's tag (design.md "Field Kinds").
                        for (fields, storage) |field, *slot| slot.* = try self.program.layouts.fieldStorage(field);
                        break :blk storage;
                    },
                    .empty_record => &.{},
                    .primitive, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a stored product restored at a non-product type"),
                };
                if (component_types.len != children.len) invariant("a stored product's arity differs from its type");
                try self.push(.{ .remember_static_part = key });
                try self.push(.{ .finish_restore_struct = .{ .ty = raw_ty, .count = @intCast(children.len) } });
                var index = children.len;
                while (index > 0) {
                    index -= 1;
                    try self.push(.{ .restore_part = .{ .source = source, .node = children[index], .ty = component_types[index] } });
                }
            },
            .tag => |tag| {
                const union_ty = switch (store.get(ty)) {
                    .tag_union => |union_ty| union_ty,
                    .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a stored tag restored at a non-tag-union type"),
                };
                const name = try store.internName(tag.tag_name);
                const tags = store.tagSpan(union_ty.tags);
                const variant = for (tags, 0..) |candidate, index| {
                    if (candidate.name == name and candidate.payloads.len == tag.payloads.len) break index;
                } else invariant("a stored tag is absent from its type");
                const payload_types = store.span(tags[variant].payloads);
                try self.push(.{ .remember_static_part = key });
                try self.push(.{ .finish_restore_tag = .{ .ty = raw_ty, .name = name, .count = @intCast(tag.payloads.len) } });
                var index = tag.payloads.len;
                while (index > 0) {
                    index -= 1;
                    try self.push(.{ .restore_part = .{ .source = source, .node = tag.payloads[index], .ty = payload_types[index] } });
                }
            },
            .list => |list| {
                const elem = switch (store.get(ty)) {
                    .list => |elem| elem,
                    .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a stored list restored at a non-List type"),
                };
                try self.push(.{ .remember_static_part = key });
                try self.push(.{ .finish_static_list = .{ .ty = raw_ty, .count = @intCast(list.items.len), .capacity = list.capacity } });
                try self.tasks.ensureUnusedCapacity(self.allocator, list.items.len);
                var index = list.items.len;
                while (index > 0) {
                    index -= 1;
                    self.tasks.appendAssumeCapacity(.{ .restore_part = .{ .source = source, .node = list.items[index], .ty = elem } });
                }
            },
        }
    }

    /// Push the slot of stored constant `node`, which static data holds as
    /// it is stored, and remember it as the value's.
    fn pushStoredDataPart(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId) Allocator.Error!void {
        const slot = try self.storedDataSlot(source, node, ty);
        try self.program.stored_value_slots.put(self.allocator, .{ .module = source.module, .node = node, .ty = ty }, slot);
        try self.static_parts.append(self.allocator, slot);
    }

    /// Restore a completed function as immutable code and capture references.
    pub fn restoreStoredFn(self: *Builder, source: lower.ConstSource, recipe: []const u8, captures: []const checked.ConstNodeId) Allocator.Error!void {
        const decoded = try StoredFn.decode(self, recipe);
        const shape = try StoredFn.captureShape(self.program, decoded.worker);
        const arena = self.program.arena.allocator();
        if (captures.len != shape.values.len) invariant("a stored function's captures differ from its worker's");
        if (!try self.allClosed(shape.values) and decoded.capture_descs.len != captures.len) invariant("a stored dynamic capture record has the wrong descriptor arity");
        const capture_types = try arena.alloc(TypeId, shape.values.len);
        for (shape.values, capture_types) |generic, *concrete| concrete.* = try self.program.substitute(self.allocator, generic, decoded.bound);
        try self.push(.{ .finish_stored_fn = .{ .worker = decoded.worker, .shape = shape, .inputs = decoded.inputs, .capture_types = capture_types, .capture_descs = decoded.capture_descs } });
        var index = shape.values.len;
        while (index > 0) {
            index -= 1;
            try self.push(.{ .restore = .{ .source = source, .node = captures[index], .ty = capture_types[index] } });
        }
    }

    /// The lambda worker of expression `lambda_expr` of the worker
    /// `owner_worker`, as a stored function names it: the closure's scheme
    /// and capture types in its owner's variables, which every construction
    /// of it shares.
    pub fn storedLambdaWorker(self: *Builder, owner_worker: WorkerId, lambda_expr: ExprId, captured_scheme: bool) Allocator.Error!WorkerId {
        const owner = self.program.worker(owner_worker).*;
        const owner_view = self.program.module(owner.module);
        const expr = owner_view.bodies().expr(lambda_expr);
        const captures = try self.program.siteCaptures(owner.module, lambda_expr);
        const own: ?lower.DeclaredScheme = if (try self.program.localScope(owner.module, lambda_expr)) |scope_id| blk: {
            var declared = (try self.program.declaredScheme(owner_worker, scope_id)).*;
            if (declared.scheme.isEmpty()) break :blk null;
            if (captured_scheme) declared.scheme.per_call = false;
            break :blk declared;
        } else null;
        const scope_vars = if (own) |declared| try std.mem.concat(self.allocator, checked.CheckedTypeId, &.{ owner.scheme_vars, declared.scope.vars }) else try self.allocator.dupe(checked.CheckedTypeId, owner.scheme_vars);
        defer self.allocator.free(scope_vars);
        const variables = try self.allocator.alloc(TypeId, scope_vars.len);
        defer self.allocator.free(variables);
        for (variables, 0..) |*variable, index| variable.* = try self.program.store.variable(@intCast(index));
        const generic: types.Env = .{ .module = owner.module, .vars = scope_vars, .bound = variables };
        const generic_fn = try self.program.converter().convert(owner.module, expr.ty, generic);
        const capture_types = try self.allocator.alloc(TypeId, captures.len);
        defer self.allocator.free(capture_types);
        for (captures, capture_types) |capture, *capture_ty| {
            capture_ty.* = try self.program.converter().convert(owner.module, owner_view.bodies().patternType(capture.pattern), generic);
        }
        return try self.program.lambdaWorker(owner_worker, lambda_expr, captures, capture_types, generic_fn, own, null);
    }

    /// A template worker's evidence parameters.
    pub fn templateEvidenceParams(self: *Builder, worker_id: WorkerId) []const static_dispatch.EvidenceParamRecord {
        const key = switch (self.program.worker(worker_id).key) {
            .template => |key| key,
            .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("evidence parameters of a worker that is not a procedure template's"),
        };
        const view = self.program.module(key.module).view;
        const template = view.checked_procedure_templates.templates.items()[@backingInt(key.template)];
        return lower.poolSlice(static_dispatch.EvidenceParamRecord, view.checked_procedure_templates.evidence_params_pool.items(), template.evidence_params);
    }

    /// A read of immutable target data. No runtime constructor exists.
    pub fn staticRead(self: *Builder, slot: LIR.StaticDataId) Allocator.Error!LocalId {
        const local = try self.closedLocal(self.program.result.static_data_values.items[@backingInt(slot)].layout_idx);
        const extra = try self.store.addOptionalStmtRow(LIR.LiteralExtra, .{
            .discriminant = self.program.result.static_data_values.items[@backingInt(slot)].discriminant.get(),
        });
        try self.emitLinear(.{ .assign_literal = .{ .target = local, .value = .{ .static_data = .{ .id = slot, .extra = extra } }, .next = undefined } });
        try self.constant_slots.put(self.allocator, local, slot);
        return local;
    }

    /// The discriminant of the tag stored constant `node` of `source` holds
    /// at `ty`, whose representation is closed, when `value_layout` stores it
    /// as a tag union.
    fn storedDiscriminant(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId, value_layout: layout.Idx) Allocator.Error!collections.OptionalU32 {
        if (self.program.result.layouts.getLayout(value_layout).tag != .tag_union) return .none;
        const const_store = self.program.constStore(source);
        var current = node;
        const tag_name = while (true) switch (const_store.get(current)) {
            .nominal => |nominal| current = nominal.backing,
            .tag => |tag| break tag.tag_name,
            .image => |image| break self.program.constNames(source).tagLabelText(const_store.imageRootTag(image) orelse return .none),
            .pending, .boxy_fn, .fn_value, .crash, .checked_error, .box, .tuple, .record, .list => return .none,
        };
        return .some(try self.program.static_descs.variantPosition(ty, try self.program.store.internName(tag_name)));
    }

    fn storedDataSlot(self: *Builder, source: lower.ConstSource, node: checked.ConstNodeId, ty: TypeId) Allocator.Error!LIR.StaticDataId {
        if (self.program.stored_value_slots.get(.{ .module = source.module, .node = node, .ty = ty })) |slot| return slot;
        const value_layout = try self.program.layouts.layoutOf(ty);
        const plan = try @import("const_schema.zig").constPlanOf(self.program, ty);
        const slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.program.result.static_data_values.items.len));
        try self.program.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = value_layout,
            .discriminant = try self.storedDiscriminant(source, node, ty, value_layout),
            .stored = .{ .module = self.program.module(source.module).key, .node = node, .plan = plan },
        });
        return slot;
    }

    pub fn constantSlot(self: *Builder, value: LocalId) Allocator.Error!LIR.StaticDataId {
        if (self.constant_slots.get(value)) |slot| return slot;
        invariant("a completed compile-time value has no immutable data slot");
    }

    /// The static data slot of a value of `value_layout` built from the
    /// parts `children`. Nothing reads the slot until a statement does
    /// (`staticRead`), so a part of a larger static value costs the body no
    /// statement.
    fn staticPartsSlot(self: *Builder, value_layout: layout.Idx, kind: @FieldType(lir_core.Program.StaticDataParts, "kind"), children: []const LIR.StaticDataId) Allocator.Error!LIR.StaticDataId {
        const owned = try self.allocator.dupe(LIR.StaticDataId, children);
        errdefer self.allocator.free(owned);
        const slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.program.result.static_data_values.items.len));
        try self.program.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = value_layout,
            .discriminant = if (kind == .tag and self.program.result.layouts.getLayout(value_layout).tag == .tag_union) .some(kind.tag) else .none,
            .parts = .{ .kind = kind, .children = owned },
        });
        return slot;
    }

    fn popStaticPart(self: *Builder) LIR.StaticDataId {
        return self.static_parts.pop() orelse invariant("body lowering popped an empty static parts stack");
    }

    /// Pop the slots of the `count` restored parts of a stored value of
    /// `ty` and push the value's own slot.
    fn finishStaticParts(self: *Builder, ty: TypeId, count: u32, kind: @FieldType(lir_core.Program.StaticDataParts, "kind")) Allocator.Error!void {
        const parts = self.static_parts.items;
        if (parts.len < count) invariant("a stored value's restore left fewer static data slots than the value has parts");
        const first = parts.len - count;
        const value_layout = try self.program.layouts.layoutOf(ty);
        // Box(function) has the callable's own representation, with no
        // second allocation or pointer around it: the box's slot is its
        // payload's.
        if (kind == .box and self.program.result.layouts.getLayout(value_layout).tag == .erased_callable) return;
        const slot = try self.staticPartsSlot(value_layout, kind, parts[first..]);
        self.static_parts.shrinkRetainingCapacity(first);
        try self.static_parts.append(self.allocator, slot);
    }

    /// What a procedure use calls: a template's worker, the worker an exact
    /// procedure alias forwards to, or a function value compile-time
    /// evaluation stored.
    pub const Callee = union(enum) {
        worker: WorkerId,
        alias: AliasCallee,
        callable_eval: struct { module: ModuleIndex, template: checked.CallableEvalTemplateId },

        /// The worker a procedure use reaches.
        fn target(self: Callee) WorkerId {
            return switch (self) {
                .worker => |worker_id| worker_id,
                .alias => |alias| alias.target,
                .callable_eval => invariant("a computed callable has no worker"),
            };
        }
    };

    /// The exact procedure alias whose callable-eval template is `template`
    /// of `module`, and the worker its chain reaches. A use instantiates the
    /// alias's scheme, not the worker's (design.md "Procedure Aliases").
    pub const AliasCallee = struct {
        target: WorkerId,
        module: ModuleIndex,
        template: checked.CallableEvalTemplateId,
    };

    pub fn procedureUseCallee(self: *Builder, use: checked.ProcedureUseTemplate) Allocator.Error!Callee {
        return try self.bindingCallee(use.binding, .body);
    }

    /// How much of a procedure a reference to it reaches: its body, which a
    /// call or a function value runs, or only its scope, which a literal
    /// chain frame enters to convert a literal there.
    pub const Reach = enum { body, scope };

    /// What a procedure binding calls: for an exact procedure alias, the
    /// alias and the worker its chain reaches.
    pub fn bindingCallee(self: *Builder, binding: @FieldType(checked.ProcedureUseTemplate, "binding"), reach: Reach) Allocator.Error!Callee {
        const resolved = self.program.procedureBinding(binding);
        switch (resolved.body) {
            .direct_template => |direct| return .{ .worker = try self.templateRefReached(Program.directTemplate(direct.template), reach) },
            .checked_error => invariant("a call reached a rejected procedure binding"),
            .callable_eval_template => |template_id| {
                const owner = self.program.module(resolved.module);
                const template = owner.view.callable_eval_templates.templates[@backingInt(template_id)];
                if (template.forwarded_lookup == .none) return .{ .callable_eval = .{ .module = resolved.module, .template = template_id } };
                return .{ .alias = try self.aliasCallee(resolved.module, template_id, reach) };
            },
        }
    }

    /// The worker of the template `ref` names, with its body queued for
    /// lowering when `reach` is its body.
    fn templateRefReached(self: *Builder, ref: checked_names.ProcedureTemplateRef, reach: Reach) Allocator.Error!WorkerId {
        return switch (reach) {
            .body => try self.program.templateRefWorker(ref),
            .scope => try self.program.templateRefScope(ref),
        };
    }

    /// The exact procedure alias `template_id` of `module`, with the worker
    /// its chain reaches. Checking forwards only to a procedure or another
    /// forwarding alias, so a chain ends in no computed callable.
    pub fn aliasCallee(self: *Builder, module: ModuleIndex, template_id: checked.CallableEvalTemplateId, reach: Reach) Allocator.Error!AliasCallee {
        var binding = self.forwardedBinding(module, template_id);
        while (true) {
            const resolved = self.program.procedureBinding(binding);
            switch (resolved.body) {
                .direct_template => |direct| return .{ .target = try self.templateRefReached(Program.directTemplate(direct.template), reach), .module = module, .template = template_id },
                .checked_error => invariant("a procedure alias forwards to a rejected binding"),
                .callable_eval_template => |next| binding = self.forwardedBinding(resolved.module, next),
            }
        }
    }

    /// The procedure binding that the exact procedure alias whose
    /// callable-eval template is `template_id` of `module` forwards to.
    fn forwardedBinding(self: *Builder, module: types.ModuleIndex, template_id: checked.CallableEvalTemplateId) @FieldType(checked.ProcedureUseTemplate, "binding") {
        const owner = self.program.module(module);
        const template = owner.view.callable_eval_templates.templates[@backingInt(template_id)];
        const forwarded = template.forwarded_lookup.get() orelse invariant("a callable-eval template that is no alias forwards nothing");
        const ref_id = owner.view.resolved_value_refs.lookupIdByExpr(forwarded) orelse
            invariant("a procedure alias's lookup has no resolved reference");
        var ref = owner.view.resolved_value_refs.ref(ref_id);
        while (true) switch (ref) {
            .local_proc => |local| {
                if (!local.is_alias) invariant("a top-level procedure alias names a top-level procedure, as checking forwards only those");
                const final = local.alias_target orelse invariant("a callable alias has no recorded target");
                ref = owner.view.resolved_value_refs.ref(final);
            },
            .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .top_level_proc, .imported_proc, .hosted_proc, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc, .promoted_top_level_proc => break,
        };
        return switch (ref) {
            .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |next| next.binding,
            .platform_required_proc => |required| required.procedure.binding,
            .local_param, .local_value, .local_mutable_version, .pattern_binder, .local_proc, .selected_hoisted_const, .top_level_const, .imported_const, .platform_required_declaration, .platform_required_checked_error, .platform_required_const => invariant("a procedure alias forwards only to a procedure, as checking requires"),
        };
    }

    pub fn lowerCall(self: *Builder, expr_id: ExprId, call: @FieldType(bodies_mod.ExprData, "call")) Allocator.Error!void {
        const func = self.bodies().expr(call.func);
        const resolved: ?checked.ResolvedValueRefId = switch (func.data) {
            .lookup_external => self.bodies().resolvedRef(call.func) orelse invariant("a call's external callee was unresolved"),
            .lookup_required => self.bodies().resolvedRef(call.func) orelse invariant("a call's platform requirement callee was unresolved"),
            .lookup_local => self.bodies().resolvedRef(call.func),
            .numeral, .str_segment, .str, .bytes_literal, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => null,
        };
        const callee: Callee = if (resolved) |id| switch (self.resolvedRef(id).ref) {
            inline .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc, .platform_required_proc => |ref, tag| try self.procedureUseCallee(if (tag == .platform_required_proc) ref.procedure else ref),
            .local_proc => |local| {
                if (local.is_alias) return try self.lowerValueCall(expr_id, call);
                if (local.dispatch_scope) |scope_id| {
                    const scheme = try self.localScheme(scope_id);
                    if (!scheme.isEmpty()) return try self.lowerGeneralizedLocalCall(expr_id, call, local);
                }
                if (try self.program.directCallsOnly(self.module, local.expr)) return try self.lowerDirectLocalCall(expr_id, call, local);
                return try self.lowerValueCall(expr_id, call);
            },
            .local_param, .local_value, .pattern_binder, .local_mutable_version, .platform_required_const, .top_level_const, .imported_const, .selected_hoisted_const, .platform_required_checked_error => return try self.lowerValueCall(expr_id, call),
            .platform_required_declaration => invariant("a platform requirement reached lowering unpaired with its app binding"),
        } else return try self.lowerValueCall(expr_id, call);
        const call_fn = try self.valueType(call.func);
        if (callee == .callable_eval) {
            const eval = callee.callable_eval;
            try self.push(.{ .finish_erased_call = .{ .fn_ty = call_fn, .arg_count = @intCast(call.args.len), .result = try self.exprType(expr_id) } });
            try self.pushExprsReversed(call.args);
            try self.push(.{ .restore_callable_eval = .{ .module = eval.module, .template = eval.template, .ty = call_fn, .read = .{ .use = call.func } } });
            return;
        }
        // A platform requirement's call of the app's binding is checked
        // before the two are paired, so checking records no edge at it.
        const required: ?checked.PlatformRequiredProcedureResolvedRef = if (resolved) |id| switch (self.resolvedRef(id).ref) {
            .platform_required_proc => |requirement| requirement,
            .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => null,
            .local_proc, .local_param, .local_value, .pattern_binder, .local_mutable_version, .platform_required_const, .top_level_const, .imported_const, .selected_hoisted_const, .platform_required_checked_error, .platform_required_declaration => invariant("a direct call's target is no procedure"),
        } else null;
        const instance = try self.procedureUseInstance(callee, call.func, required, call_fn);
        const arg_types = switch (self.program.store.get(call_fn)) {
            .function => |function| self.program.store.span(function.args),
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a called value's type is not a function type"),
        };
        if (arg_types.len != call.args.len) invariant("a call's argument count differs from its callable type");
        // A call of a top-level procedure in result position, including a
        // local procedure checking promoted to one, may hand on the reuse
        // allocation as a call of a local procedure does.
        const top_level = if (resolved) |id| switch (self.resolvedRef(id).ref) {
            .top_level_proc, .promoted_top_level_proc => true,
            .imported_proc, .hosted_proc, .platform_required_proc => false,
            .local_proc, .local_param, .local_value, .pattern_binder, .local_mutable_version, .platform_required_const, .top_level_const, .imported_const, .selected_hoisted_const, .platform_required_checked_error, .platform_required_declaration => invariant("a direct call's target is no procedure"),
        } else false;
        try self.push(.{ .finish_call = .{
            .callee = callee.target(),
            .hidden = instance.hidden,
            .bound = instance.bound,
            .arg_types = arg_types,
            .ret = instance.ret,
            .result = try self.callResultType(expr_id, instance.ret, try self.exprType(expr_id)),
            .hand_on = top_level and self.result_exprs.contains(expr_id),
            .step_slot = top_level and self.step_slot_exprs.contains(expr_id),
        } });
        try self.pushExprsReversed(call.args);
    }

    /// A call of a function value: evaluate the function, then its
    /// arguments, then call through the erased-callable ABI.
    pub fn lowerValueCall(self: *Builder, expr_id: ExprId, call: @FieldType(bodies_mod.ExprData, "call")) Allocator.Error!void {
        try self.push(.{ .finish_erased_call = .{ .fn_ty = try self.valueType(call.func), .arg_count = @intCast(call.args.len), .result = try self.exprType(expr_id) } });
        try self.pushExprsReversed(call.args);
        try self.push(.{ .expr = call.func });
    }

    /// The hidden arguments of a call of `callee` whose function type at the
    /// call is `call_fn`. A substitution entry the checker recorded as
    /// erroneous is a scheme variable the call's own type does not fix: it
    /// takes what the call's function type relates it to, or, related to
    /// nothing, what a variable no use relates seals to.
    pub fn hiddenArgsAt(self: *Builder, callee: WorkerId, subst: []const checked.CheckedTypeId, evidence: []const static_dispatch.CheckedEvidence, call_fn: ?TypeId, edge: checked.LiteralEdge) Allocator.Error![]Word {
        return (try self.callInstanceAt(callee, subst, evidence, call_fn, edge)).hidden;
    }

    /// One instantiation of a direct call of a template worker: its hidden
    /// arguments (owned by the caller), the types its scheme variables take
    /// (arena-owned), and the callee's result type at that instantiation.
    pub const CallInstance = struct { hidden: []Word, bound: []const TypeId, ret: TypeId };

    /// `hiddenArgsAt` with the instantiation it computed.
    pub fn callInstanceAt(self: *Builder, callee: WorkerId, subst: []const checked.CheckedTypeId, evidence: []const static_dispatch.CheckedEvidence, call_fn: ?TypeId, edge: checked.LiteralEdge) Allocator.Error!CallInstance {
        const owned = try self.boundTypesAt(callee, subst, evidence, call_fn);
        defer self.allocator.free(owned);
        const bound = try self.program.arena.allocator().dupe(TypeId, owned);
        return try self.callInstanceBound(callee, bound, evidence, edge);
    }

    /// The call instance of `callee` whose scheme variables take `bound`
    /// (arena-owned), its dictionaries from `evidence` and its literal
    /// arguments from the checked edge `edge` of this body's module
    /// (design.md "Literal Arguments").
    pub fn callInstanceBound(self: *Builder, callee: WorkerId, bound: []const TypeId, evidence: []const static_dispatch.CheckedEvidence, edge: checked.LiteralEdge) Allocator.Error!CallInstance {
        return try self.callInstanceFrom(callee, bound, evidence, null, edge);
    }

    /// The call instance of a use of platform requirement `required`, whose
    /// target is the app's binding `callee`. Checking pairs the two after the
    /// platform's use, so the use has no evidence of its own: the requirement
    /// carries the root evidence the app's table holds for the binding's
    /// complete scheme, captured codec requirements included (design.md
    /// "Platform/App Relation").
    pub fn requiredInstanceAt(self: *Builder, callee: WorkerId, required: checked.PlatformRequiredProcedureResolvedRef, subst: []const checked.CheckedTypeId, call_fn: ?TypeId, edge: checked.LiteralEdge) Allocator.Error!CallInstance {
        const owned = try self.boundTypesAt(callee, subst, &.{}, call_fn);
        defer self.allocator.free(owned);
        const bound = try self.program.arena.allocator().dupe(TypeId, owned);
        const span = required.root_evidence orelse return try self.callInstanceFrom(callee, bound, &.{}, null, edge);
        const owner = self.program.moduleByKey(span.checked_module);
        const evidence = owner.view.static_dispatch_plans.evidence_refs.items()[span.span.start..][0..span.span.len];
        return try self.callInstanceFrom(callee, bound, evidence, owner, edge);
    }

    /// `callInstanceBound` with evidence read from `evidence_owner`'s table
    /// when it is not this body's module's, resolved in that module at the
    /// instance's bindings of the callee's scheme.
    fn callInstanceFrom(self: *Builder, callee: WorkerId, bound: []const TypeId, evidence: []const static_dispatch.CheckedEvidence, evidence_owner: ?*const types.ModuleView, edge: checked.LiteralEdge) Allocator.Error!CallInstance {
        const target = self.program.worker(callee).*;
        const hidden = try self.allocator.alloc(Word, bound.len + target.dictionary_params.len + target.literal_params);
        errdefer self.allocator.free(hidden);
        const overrides: []const Tables.ScopedOverride = if (target.dictionary_params.len == 0) &.{} else blk: {
            const context = self.templateParamContext(callee, bound);
            const owner = evidence_owner orelse break :blk try self.evidenceOverrides(evidence, context.params);
            const saved = self.readingScope();
            defer self.setReadingScope(saved);
            self.enterForeignEvidence(owner, context.env);
            break :blk try self.evidenceOverrides(evidence, context.params);
        };
        for (bound, hidden[0..bound.len]) |ty, *desc| desc.* = try self.descWordIn(ty, overrides);
        const literals = hidden[bound.len + target.dictionary_params.len ..];
        if (edge == .literal) {
            // A call checking recorded no edge for (a platform requirement's
            // call of the app's binding) derives its literal arguments from
            // its instantiation, as it does its dictionaries.
            try self.derivedLiteralArgs(callee, bound, literals);
        } else {
            try self.fillLiteralArgs(callee, edge, literals);
        }
        if (target.dictionary_params.len != 0) {
            const count = target.dictionary_params.len;
            const dicts = try self.allocator.alloc(?Word, count);
            defer self.allocator.free(dicts);
            @memset(dicts, null);
            const building = try self.allocator.alloc(bool, count);
            defer self.allocator.free(building);
            @memset(building, false);
            var declaration: Declaration = .{
                .serial = self.nextDeclarationSerial(),
                .worker = callee,
                .bound = bound,
                .words = .{ .descs = hidden[0..bound.len], .literals = literals },
                .dicts = dicts,
                .building = building,
                .source = .{ .call = .{ .evidence = evidence, .context = self.templateParamContext(callee, bound), .owner = evidence_owner, .site = self.readingScope() } },
                .outer = self.declaration,
            };
            for (hidden[bound.len..][0..count], 0..) |*dict, slot| {
                dict.* = try self.declarationDictionary(&declaration, slot);
            }
        }
        return .{ .hidden = hidden, .bound = bound, .ret = try self.program.signatureAt(callee, target.ret, bound) };
    }

    /// Read evidence from `owner`'s table, at the bindings `env`, until the
    /// caller restores its reading scope.
    fn enterForeignEvidence(self: *Builder, owner: *const types.ModuleView, env: types.Env) void {
        self.module = owner.index;
        self.view = owner;
        self.env = env;
        self.foreign_scopes = self.alias_scopes.count();
    }

    /// Dictionary slot `slot`, with a reserved recipe for a recursive read.
    fn declarationDictionary(self: *Builder, declaration: *Declaration, slot: usize) Allocator.Error!Word {
        if (declaration.dicts[slot]) |dictionary| return dictionary;
        if (declaration.building[slot]) {
            const pending: Word = .{ .recipe = try self.recipes.reserve() };
            declaration.dicts[slot] = pending;
            return pending;
        }
        declaration.building[slot] = true;
        // The slot is built in the scope its instance's evidence is read
        // in, whose innermost declaration context is the instance's.
        const saved_declaration = self.declaration;
        self.declaration = declaration;
        defer self.declaration = saved_declaration;
        const param_index: u32 = switch (declaration.scope) {
            .procedure => self.program.worker(declaration.worker).dictionary_params[slot],
            .alias => @intCast(slot),
            .local_alias => |alias| alias.scheme.dictionaries[slot],
            .local => |local| local.scheme.dictionaries[slot],
        };
        const saved_reading = declaration.reading;
        declaration.reading = param_index;
        defer declaration.reading = saved_reading;
        const dictionary = switch (declaration.source) {
            .call => |call| blk: {
                if (param_index >= call.evidence.len) invariant("a call's evidence does not cover its target's dictionaries");
                const saved = self.readingScope();
                defer self.setReadingScope(saved);
                self.setReadingScope(call.site);
                if (call.owner) |owner| self.enterForeignEvidence(owner, call.context.env);
                break :blk try self.paramDictionary(call.evidence, param_index, call.context);
            },
            .local_use => |use| blk: {
                const saved = self.readingScope();
                defer self.setReadingScope(saved);
                self.setReadingScope(use.site);
                const evidence = use.evidence orelse break :blk try self.derivedParamDictionary(param_index, use.context);
                if (param_index >= evidence.len) invariant("a local procedure use's evidence does not cover its dictionaries");
                self.enterSiteView(use.view);
                break :blk try self.paramDictionary(evidence, param_index, use.context);
            },
            .frame => |frame| try self.frameDictionary(frame.position, param_index),
            .restored => invariant("a restored declaration context's dictionary is neither restored nor being composed"),
            .forwarded => invariant("a forwarded declaration context's dictionary was not composed when its edge was entered"),
        };
        self.completeDeclarationSlot(declaration, slot, dictionary);
        return dictionary;
    }

    /// Complete the reserved node before returning the dictionary's recipe.
    fn completeDeclarationSlot(self: *Builder, declaration: *Declaration, slot: usize, dictionary: Word) void {
        declaration.building[slot] = false;
        if (declaration.dicts[slot]) |pending| switch (dictionary) {
            .recipe => |recipe| self.recipes.setSame(pending.recipe, recipe),
            .static => invariant("a recursive dictionary resolves to no callable recipe"),
        };
        declaration.dicts[slot] = dictionary;
    }

    /// The descriptors and literal arguments of `declaration`, composed at
    /// the first read of a literal chain frame's.
    fn declarationWords(self: *Builder, declaration: *Declaration) Allocator.Error!Declaration.Words {
        if (declaration.words) |words| return words;
        try self.materializeDeclarationTypes(declaration);
        const frame = switch (declaration.source) {
            .frame => |frame| frame,
            .call, .local_use, .restored, .forwarded => invariant("a call's declaration context has no descriptors or literal arguments"),
        };
        const arena = self.program.arena.allocator();
        const descs = try arena.alloc(Word, declaration.bound.len);
        for (declaration.bound, descs) |ty, *desc| desc.* = try self.descWord(ty);
        const literals = try arena.alloc(Word, self.program.worker(declaration.worker).literal_params);
        for (literals, 0..) |*literal, index| literal.* = try self.scopeFrameLiteral(self.alias_scopes.get(frame.position), frame.position, @intCast(index));
        declaration.words = .{ .descs = descs, .literals = literals };
        return declaration.words.?;
    }

    /// The declaration context of the literal chain frame whose
    /// dictionaries are `composed`, when one is being built.
    fn frameDeclaration(self: *const Builder, composed: []?Word) ?*Declaration {
        var next = self.declaration;
        while (next) |declaration| : (next = declaration.outer) {
            switch (declaration.source) {
                .frame => |frame| if (frame.composed == composed.ptr) return declaration,
                .call, .local_use, .restored, .forwarded => {},
            }
        }
        return null;
    }

    /// The dictionaries of a literal chain frame with `count` parameters,
    /// whose edge is in the current scope: none is composed until it is read
    /// (`frameDictionary`).
    fn deferredDictionaries(self: *Builder, evidence: []const static_dispatch.CheckedEvidence, context: ParamContext, count: usize) Allocator.Error!DeferredDictionaries {
        const composed = try self.program.arena.allocator().alloc(?Word, count);
        @memset(composed, null);
        return .{
            .evidence = evidence,
            .context = context,
            .module = self.module,
            .view = self.view,
            .env = self.env,
            .foreign_scopes = self.foreign_scopes,
            .composed = composed,
        };
    }

    /// The function type an evidence edge instantiated its target at, when
    /// it recorded one.
    pub fn instantiationCallable(self: *Builder, instantiation: static_dispatch.EvidenceTargetInstantiation) Allocator.Error!?TypeId {
        return switch (instantiation) {
            .callable, .alias, .derived_from_callable => |callable| try self.convert(callable),
            .monomorphic => null,
        };
    }

    /// The function type a dispatch calls at, in this body's scope. A
    /// direct call's plan callable is specialized against its target, which
    /// renames every variable it leaves unsubstituted, so it cannot name this
    /// body's scheme variables; the edge's own callable relation does
    /// (design.md "Call Sites"). An edge with no
    /// callable relation has a monomorphic target, whose plan callable holds
    /// no variable of this body.
    pub fn dispatchCallable(self: *Builder, resolution: static_dispatch.CheckedCallResolution, callable_ty: checked.CheckedTypeId) Allocator.Error!TypeId {
        const direct = switch (resolution) {
            .direct_closed, .direct_parametric => |direct| direct,
            .direct_pending, .evidence_dependent, .structural, .checked_error, .@"unreachable" => return try self.convert(callable_ty),
        };
        const node = self.view.view.static_dispatch_plans.evidenceNode(direct.evidence);
        return (try self.instantiationCallable(node.instantiation)) orelse try self.convert(callable_ty);
    }

    /// The types the scheme variables of `callee` take at a call: the
    /// checked substitution's, where an erroneous entry takes what the call's
    /// function type `call_fn` relates it to, or seals. `evidence` is what
    /// checking recorded for the callee's requirements at the call, empty
    /// where it recorded none.
    pub fn boundTypesAt(self: *Builder, callee: WorkerId, checked_subst: []const checked.CheckedTypeId, evidence: []const static_dispatch.CheckedEvidence, call_fn: ?TypeId) Allocator.Error![]TypeId {
        const target = self.program.worker(callee).*;
        const subst = try self.program.keptSubstitution(callee, checked_subst);
        // A use the checker recorded no instantiation for (a platform's use
        // of a procedure the app provides) takes every variable from the
        // call's function type.
        const recorded = subst.len != 0;
        // The row nodes follow the variables; each takes the type at its
        // position of the call's function type, or, when only the callee's
        // requirements mention it, of what those are at the call, or the
        // plain value (`Program.fillRowNodes`).
        const first_node = target.scheme_vars.len - target.row_nodes.len;
        if (recorded and subst.len != first_node) invariant("a call's checked substitution differs from its target's scheme");
        const bound = try self.allocator.alloc(TypeId, target.scheme_vars.len);
        errdefer self.allocator.free(bound);
        // A row variable takes its open row's remainder of the call's row
        // representative, whose layout the caller's values have (design.md
        // "Row Joins").
        const row_vars = try self.allocator.alloc(bool, target.scheme_vars.len);
        defer self.allocator.free(row_vars);
        @memset(row_vars, false);
        const captured = try self.allocator.alloc(lower.Related, target.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        const related: []lower.Related = if (call_fn) |actual| blk: {
            const formal = try self.program.store.intern(.{ .function = .{ .args = target.params, .ret = target.ret, .effectful = false } });
            break :blk try self.program.relateVariablesCapturing(self.allocator, &.{.{ formal, actual }}, target.scheme_vars.len, row_vars, target.row_nodes, captured);
        } else try self.allocator.alloc(lower.Related, 0);
        defer self.allocator.free(related);
        // Without a recorded instantiation, a variable the function type
        // doesn't mention is one the target's own requirements fix.
        if (!recorded and related.len != 0) try self.program.relateThroughTargetRequirementsDefaulting(callee, related, captured);
        for (bound, 0..) |*slot, index| {
            const ty = if (index < related.len) related[index].get() else null;
            if (row_vars[index] and ty != null) {
                // The residual omits every tag the open row names, but the
                // variable's checked instance can list one of them again: a
                // composed `?` row's tail can be a method's error row that
                // repeats a tag the row's heads list (design.md "Row Union
                // Normalization"). The variable's other occurrences, such as
                // that method's requirement, need every tag of its instance.
                // A field's kind variable takes the field's storage instead.
                slot.* = if (recorded and target.kinds.payloads.get(index) == null and self.view.types().payloadTag(subst[index]) != .err)
                    try self.program.rowWithTagsOf(ty.?, try self.convert(subst[index]))
                else
                    ty.?;
                continue;
            }
            if (index >= first_node) {
                slot.* = try self.program.store.emptyRecord();
                continue;
            }
            if (recorded and self.view.types().payloadTag(subst[index]) != .err) {
                slot.* = try self.convert(subst[index]);
                continue;
            }
            slot.* = ty orelse try self.program.converter().sealedScheme(target.module, target.scheme_vars[index]);
        }
        if (recorded and !Program.allRelated(captured) and !try self.captureThroughEvidence(self.templateRequirementScope(callee), evidence, captured)) {
            try self.program.captureThroughTargetRequirements(callee, bound, captured);
        }
        try self.program.fillRowNodes(callee, bound, captured);
        try self.program.resolveKindSlots(target.kinds, bound);
        return bound;
    }

    /// Give each row node of `scope`, a scheme this body uses, that `captured`
    /// leaves out the whole value at its position in what `evidence` says the
    /// scheme's requirements are at the use: `ss.map(show)` in a callee is
    /// `List(Secret), (Secret -> Str) -> List(Str)` there. Returns whether
    /// every row node is decided: those `captured` still leaves out are the
    /// plain values.
    fn captureThroughEvidence(self: *Builder, scope: Program.RequirementScope, evidence: []const static_dispatch.CheckedEvidence, captured: []lower.Related) Allocator.Error!bool {
        if (scope.params.len == 0 or Program.allRelated(captured)) return true;
        if (evidence.len == 0) return false;
        if (evidence.len != scope.params.len) invariant("a use's evidence differs from its scheme's requirements");
        const plain = try self.allocator.alloc(bool, captured.len);
        defer self.allocator.free(plain);
        @memset(plain, false);
        const generic = try self.allocator.alloc(TypeId, scope.vars.len);
        defer self.allocator.free(generic);
        for (generic, 0..) |*slot, index| slot.* = try self.program.store.variable(@intCast(index));
        const env: types.Env = .{ .module = scope.module, .vars = scope.vars, .bound = generic };
        for (scope.params, evidence) |param, *entry| {
            const use = (try self.requirementUse(entry)).get() orelse continue;
            try self.program.captureWholeValues(scope, try self.program.converter().convert(scope.module, param.callable_ty, env), use, captured, plain);
            if (Program.allRelated(captured)) return true;
        }
        for (captured, plain) |whole, is_plain| {
            if (whole == .none and !is_plain) return false;
        }
        return true;
    }

    /// What the requirement that `evidence` answers is at the use holding
    /// the evidence: the method's function type there, naming each value's
    /// whole type. None where checking recorded no such type: the target
    /// takes no instantiation, the evidence derives from the use's types, or
    /// no value reaches the dispatch.
    fn requirementUse(self: *Builder, evidence: *const static_dispatch.CheckedEvidence) Allocator.Error!lower.Related {
        switch (evidence.resolution) {
            .direct => |node_id| {
                const node = self.view.view.static_dispatch_plans.evidenceNode(node_id);
                return .of(try self.instantiationCallable(node.instantiation));
            },
            .structural => |structural| return .some(try self.convert(structural.callable_ty)),
            .constraint => |constraint| {
                // A literal chain enters no scope its literal's type is
                // independent of.
                if (!self.chainHoldsScope(constraint.index.depth)) return .none;
                if (self.enteredScope(constraint.index.depth) == null and self.currentWorker().key == .codec) {
                    const ref_index = self.checkedEvidenceRefIndex(evidence) orelse return .none;
                    const slot = Codec.codecDictSlot(self.program, self.currentWorker().key.codec, ref_index) orelse return .none;
                    return .of(slot.fn_ty);
                }
                return .some(try self.scopeInterface(constraint.index));
            },
            .from_callable, .from_scheme, .checked_error, .unreachable_value => return .none,
        }
    }

    /// The evidence of `node`'s target's requirements, empty where the node
    /// leaves them to its callable.
    fn nodeEvidence(table: *const static_dispatch.StaticDispatchPlanTable, node: static_dispatch.EvidenceNode) []const static_dispatch.CheckedEvidence {
        return switch (node.nested) {
            .resolved => table.nestedEvidence(node),
            .from_callable, .through_alias => &.{},
            .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
        };
    }

    /// The worker of a method target: the procedure template the target
    /// names.
    pub fn methodTargetWorker(self: *Builder, target: static_dispatch.MethodTarget) Allocator.Error!WorkerId {
        return switch (target.kind) {
            .procedure => |procedure| try self.program.templateRefWorker(procedure.template),
            .local_proc => invariant("a method declared in a function body is a local procedure, called through its function value, never as a worker"),
            .callable_binding => invariant("a method bound to a computed callable is called through its function value, never as a worker"),
            .structural => invariant("a structural method reached a procedure dispatch"),
        };
    }

    /// The function value of the callable-eval binding `binding`, at `fn_ty`:
    /// the value its compile-time root evaluated, or, where this program
    /// evaluated none, the value its entry wrapper computes.
    pub fn callableEvalValueAt(self: *Builder, binding: lower.CallableEvalBinding, fn_ty: TypeId, read: CallableEvalRead) Allocator.Error!LocalId {
        return try self.lowerNow(.{ .restore_callable_eval = .{ .module = binding.module, .template = binding.template, .ty = fn_ty, .read = read } });
    }

    /// The function value of a method bound to a computed callable, at the
    /// callable type `fn_ty` a dispatch calls it at.
    pub fn callableBindingMethodValue(self: *Builder, binding: static_dispatch.CallableBindingTarget, fn_ty: TypeId) Allocator.Error!LocalId {
        return try self.callableEvalValueAt(self.program.callableEvalBinding(binding), fn_ty, .types);
    }

    /// The dictionary `evidence` denotes (design.md "Dictionaries").
    pub fn dictionaryOf(self: *Builder, evidence: static_dispatch.CheckedEvidence) Allocator.Error!Word {
        return try self.dictionaryOfAt(evidence, null);
    }

    /// `dictionaryOf`, its method adapted to the callable type `interface`
    /// its consumer calls it at when one is known (the parameter it fills).
    pub fn dictionaryOfAt(self: *Builder, evidence: static_dispatch.CheckedEvidence, interface: ?TypeId) Allocator.Error!Word {
        return try self.dictionaryOfRef(null, evidence, interface);
    }

    fn checkedEvidenceRefIndex(self: *const Builder, ref: *const static_dispatch.CheckedEvidence) ?u32 {
        const all = self.view.view.static_dispatch_plans.evidence_refs.items();
        if (all.len == 0) return null;
        const ptr = @intFromPtr(ref);
        const start = @intFromPtr(all.ptr);
        const end = start + all.len * @sizeOf(static_dispatch.CheckedEvidence);
        if (ptr < start or ptr >= end) return null;
        const offset = ptr - start;
        if (offset % @sizeOf(static_dispatch.CheckedEvidence) != 0) return null;
        return @intCast(offset / @sizeOf(static_dispatch.CheckedEvidence));
    }

    /// Resolve `evidence` (with optional `ref_index` in the current view's
    /// evidence table) to a dictionary word adapted to `interface`.
    pub fn dictionaryOfRef(self: *Builder, ref_index: ?u32, evidence: static_dispatch.CheckedEvidence, interface: ?TypeId) Allocator.Error!Word {
        const table = self.view.view.static_dispatch_plans;
        switch (evidence.resolution) {
            // A dictionary of a scope in reach, the worker's own or one it
            // entered, has the storage of the interface that scope's
            // requirement names (`scopeInterface`), at the types this edge
            // fixes its row tails to (`Program.dictionaryTypeAtEdge`). A
            // consumer whose requirement names another storage of that
            // signature (a result row the consumer's instantiation widens, a
            // record whose fields it stores in presence slots) takes it
            // adapted, as it takes any other method (design.md "Sealed
            // Result Rows"); a consumer whose requirement names the same
            // storage takes the dictionary itself, so forwarding one, to
            // another worker or around a recursive call, builds nothing.
            .constraint => |constraint| {
                if (self.enteredScope(constraint.index.depth) == null) {
                    if (self.currentWorker().key == .codec) {
                        if (ref_index) |idx| {
                            if (Codec.codecDictSlot(self.program, self.currentWorker().key.codec, idx)) |slot| {
                                const dictionary = try self.dictInputWord(slot.index);
                                const expected = interface orelse return dictionary;
                                const own = slot.fn_ty orelse return dictionary;
                                return try self.adaptDictionary(dictionary, own, expected);
                            }
                        }
                    }
                }
                const dictionary = try self.scopeDictionary(constraint.index);
                const expected = interface orelse return dictionary;
                const declared = try self.scopeInterface(constraint.index);
                const own = try self.program.dictionaryTypeAtEdge(self.allocator, declared, expected);
                return try self.adaptDictionary(dictionary, own, expected);
            },
            .direct => |node_id| return try self.nodeDictionary(table.evidenceSource(node_id), interface),
            .structural => |structural| {
                const method: lower.StructuralMethod = switch (structural.derivation) {
                    .equality => .is_eq,
                    .hash => .to_hash,
                    .parser, .encoder => return try Codec.dictionary(self, structural),
                    .map, .map_effectful => |plan| return try self.structuralMapDictionary(plan, structural.derivation == .map_effectful, try self.convert(structural.callable_ty)),
                };
                const entry = try self.program.structuralWorker(self.module, method);
                const overrides: []const Tables.ScopedOverride = if (structural.generated_codec_derivation) |id|
                    try self.comparisonOverrides(overrideSlot(structural.derivation.kind()).?, id, structural.callable_ty, structural.dispatcher_ty)
                else
                    &.{};
                return try self.composeDictionary(entry, &.{try self.descWordIn(try self.convert(structural.dispatcher_ty), overrides)});
            },
            .checked_error => return try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, .checked_error), &.{}),
            // A lambda stored with its own dictionaries takes them where it is
            // constructed. `from_scheme` there means no use instantiated it, so
            // nothing ever reads the dictionary.
            .unreachable_value, .from_scheme => return try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, .unreachable_value), &.{}),
            .from_callable => invariant("callable-derived evidence is resolved with the parameter it stands for (`paramDictionary`)"),
        }
    }

    /// The dictionary of a method an evidence node selects, while it is built.
    const OpenDictionary = struct {
        module: ModuleIndex,
        node: static_dispatch.EvidenceNodeId,
        env: types.Env,
        /// The callable type the dictionary is of, where the node or its
        /// consumer names one.
        callable: ?TypeId,
        /// The dictionary's recipe, reserved by the first entry that reads it.
        recipe: ?Tables.RecipeId = null,
        outer: ?*OpenDictionary,
    };

    /// An evidence node's dictionary as the scope a body reads it in names it
    /// (`nodeDictionary`).
    const NodeDictionaryKey = struct {
        module: ModuleIndex,
        node: static_dispatch.EvidenceNodeId,
        /// The tuple of the types the environment's variables take, which the
        /// node's own types name.
        bound: TypeId,
        /// The tuple of the types the node's substitution gives.
        subst: TypeId,
        /// The callable type the node's method was instantiated at.
        instantiated: ?TypeId,
        /// The callable type the dictionary is of.
        callable: ?TypeId,
        /// The innermost declaration context (`Declaration.serial`).
        declaration: ?u32,
        /// The innermost entered scope and the first a foreign reader sees.
        scope: ?u32,
        foreign_scopes: ?usize,
    };

    /// The dictionary of the method evidence node `node_id` selects, adapted
    /// to `interface` (`dictionaryOfAt`). Recursive dispatches make evidence
    /// a graph whose paths can far outnumber its nodes, so a body builds each
    /// node's dictionary once. A node its type determines has no recursive
    /// evidence, only callables to derive it from
    /// (`EvidencePass.sealDerivations`). A method whose evidence leads back
    /// to itself holds its own dictionary: at the node a recursive dispatch
    /// repeats, or, where the method is an exact procedure alias, at a node
    /// that selects the alias again at the same types.
    fn nodeDictionary(self: *Builder, node_id: static_dispatch.EvidenceNodeId, interface: ?TypeId) Allocator.Error!Word {
        const node = self.view.view.static_dispatch_plans.evidenceNode(node_id);
        if (node.determined_by_type) return try self.selectedDictionary(node_id, interface);
        const callable = switch (node.target.kind) {
            .local_proc => try self.instantiationCallable(node.instantiation),
            .procedure, .callable_binding, .structural => interface orelse try self.instantiationCallable(node.instantiation),
        };
        var next = self.open_dictionaries;
        while (next) |open| : (next = open.outer) {
            if (!try self.repeatsDictionary(open, node_id, node)) continue;
            const recipe = open.recipe orelse reserved: {
                open.recipe = try self.recipes.reserve();
                break :reserved open.recipe.?;
            };
            return try self.adaptDictionary(.{ .recipe = recipe }, open.callable orelse callable orelse return .{ .recipe = recipe }, callable orelse open.callable.?);
        }
        const key = try self.nodeDictionaryKey(node_id, node, callable);
        if (self.node_dictionaries.get(key)) |built| return built;
        var open: OpenDictionary = .{ .module = self.module, .node = node_id, .env = self.env, .callable = callable, .outer = self.open_dictionaries };
        self.open_dictionaries = &open;
        defer self.open_dictionaries = open.outer;
        const dictionary = try self.selectedDictionary(node_id, interface);
        if (open.recipe) |reserved| switch (dictionary) {
            .recipe => |recipe| self.recipes.setSame(reserved, recipe),
            .static => invariant("a method's dictionary has no callable recipe"),
        };
        try self.node_dictionaries.put(self.allocator, key, dictionary);
        return dictionary;
    }

    fn nodeDictionaryKey(self: *Builder, node_id: static_dispatch.EvidenceNodeId, node: static_dispatch.EvidenceNode, callable: ?TypeId) Allocator.Error!NodeDictionaryKey {
        const written = self.view.view.static_dispatch_plans.site_substitutions.items()[node.subst.start..][0..node.subst.len];
        const subst = try self.allocator.alloc(TypeId, written.len);
        defer self.allocator.free(subst);
        for (written, subst) |ty, *converted| converted.* = try self.convert(ty);
        return .{
            .module = self.module,
            .node = node_id,
            .bound = try self.program.store.intern(.{ .tuple = self.env.bound }),
            .subst = try self.program.store.intern(.{ .tuple = subst }),
            .instantiated = if (instantiatedCallable(node.instantiation)) |instantiated| try self.convert(instantiated) else null,
            .callable = callable,
            .declaration = if (self.declaration) |declaration| declaration.serial else null,
            .scope = self.alias_scopes.innermostSerial(),
            .foreign_scopes = self.foreign_scopes,
        };
    }

    /// Whether node `node_id` of this body's module selects the method whose
    /// dictionary `open` is, at the same types.
    fn repeatsDictionary(self: *Builder, open: *const OpenDictionary, node_id: static_dispatch.EvidenceNodeId, node: static_dispatch.EvidenceNode) Allocator.Error!bool {
        const opener = self.program.module(open.module).view.static_dispatch_plans;
        const opened = opener.evidenceNode(open.node);
        if (open.module != self.module or open.node != node_id) {
            const alias = node.target.alias orelse return false;
            if (!std.meta.eql(alias, opened.target.alias orelse return false)) return false;
        }
        const converter = self.program.converter();
        const own = self.view.view.static_dispatch_plans.site_substitutions.items()[node.subst.start..][0..node.subst.len];
        const others = opener.site_substitutions.items()[opened.subst.start..][0..opened.subst.len];
        if (own.len != others.len) return false;
        for (own, others) |ty, other| {
            if (try self.convert(ty) != try converter.convert(open.module, other, open.env)) return false;
        }
        const callable = instantiatedCallable(node.instantiation) orelse return instantiatedCallable(opened.instantiation) == null;
        const other = instantiatedCallable(opened.instantiation) orelse return false;
        return try self.convert(callable) == try converter.convert(open.module, other, open.env);
    }

    fn instantiatedCallable(instantiation: static_dispatch.EvidenceTargetInstantiation) ?checked.CheckedTypeId {
        return switch (instantiation) {
            .monomorphic => null,
            .callable, .alias, .derived_from_callable => |callable| callable,
        };
    }

    /// `nodeDictionary` built from the node's own evidence.
    fn selectedDictionary(self: *Builder, node_id: static_dispatch.EvidenceNodeId, interface: ?TypeId) Allocator.Error!Word {
        const table = self.view.view.static_dispatch_plans;
        const node = table.evidenceNode(node_id);
        if (node.target.kind == .local_proc) {
            const fn_ty = (try self.instantiationCallable(node.instantiation)) orelse try self.convert(node.target.callable_ty);
            return try self.localMethodWord(node_id, fn_ty);
        }
        if (node.target.kind == .callable_binding) {
            // The entry restores the value when called, so the
            // dictionary holds the entry at the instance of the
            // binding's entry wrapper this edge names, adapted to
            // the callable type it is called at.
            const binding = self.program.callableEvalBinding(node.target.kind.callable_binding);
            const entry = try self.program.callableEvalEntryWorker(self.module, binding);
            const wrapper = self.program.callableEvalWrapperId(binding);
            const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
            const callable = try self.instantiationCallable(node.instantiation);
            // The wrapper takes no arguments and returns the method.
            const wrapper_fn: ?TypeId = if (callable) |method| try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = method, .effectful = false } }) else null;
            const hidden = switch (node.nested) {
                .resolved => try self.hiddenArgsAt(wrapper, subst, table.nestedEvidence(node), wrapper_fn, .{ .node = node_id }),
                .from_callable => try self.callableDerivedHidden(wrapper, subst, wrapper_fn),
                .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
            };
            defer self.allocator.free(hidden);
            const dictionary = try self.composeDictionary(entry, hidden);
            const expected = interface orelse callable orelse return dictionary;
            const bound = try self.boundTypesAt(wrapper, subst, nodeEvidence(table, node), wrapper_fn);
            defer self.allocator.free(bound);
            return try self.adaptDictionary(dictionary, try self.program.signatureAt(wrapper, try self.program.entryFormal(entry), bound), expected);
        }
        const target = try self.methodTargetWorker(node.target);
        const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
        switch (node.instantiation) {
            // The target takes the instantiation its callable or its
            // alias chain gives it, and its dictionary is adapted
            // from the target's own type there to the type its
            // consumer calls it at, as any other target's is.
            .derived_from_callable, .alias => |callable| {
                const instance = if (node.instantiation == .alias)
                    try self.aliasTargetInstance(node, target, .{ .node = node_id })
                else
                    try self.callableDerivedInstance(target, &.{}, try self.convert(callable));
                defer self.allocator.free(instance.hidden);
                const dictionary = try self.composeDictionary(try self.program.methodEntryWorker(target), instance.hidden);
                const target_worker = self.program.worker(target).*;
                const own_fn = try self.program.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
                return try self.adaptDictionary(dictionary, try self.program.substitute(self.allocator, own_fn, instance.bound), interface orelse try self.convert(callable));
            },
            .monomorphic, .callable => {},
        }
        const callable = try self.instantiationCallable(node.instantiation);
        const hidden = switch (node.nested) {
            .resolved => try self.hiddenArgsAt(target, subst, table.nestedEvidence(node), callable, .{ .node = node_id }),
            .from_callable => try self.callableDerivedHidden(target, subst, callable),
            .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
            .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
        };
        defer self.allocator.free(hidden);
        const entry = try self.program.methodEntryWorker(target);
        const dictionary = try self.composeDictionary(entry, hidden);
        // A method whose signature stores record fields in presence
        // slots, or holds rows its consumers' type widens, is adapted
        // to the representation they call it with (design.md "Field
        // Kinds", "Row Coercion Primitive").
        const expected = interface orelse callable orelse return dictionary;
        const target_worker = self.program.worker(target).*;
        const bound = try self.boundTypesAt(target, subst, nodeEvidence(table, node), callable);
        defer self.allocator.free(bound);
        const own_fn = try self.program.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
        return try self.adaptDictionary(dictionary, try self.program.signatureAt(target, own_fn, bound), expected);
    }

    /// The evidence parameters a dictionary vector stands for, and the types
    /// their scheme takes where the vector is built.
    pub const ParamContext = struct {
        module: ModuleIndex,
        params: []const static_dispatch.EvidenceParamRecord,
        env: types.Env,
        /// The scheme's row nodes whose positions `env` binds, over its
        /// variables, all generic: a requirement naming one is on the whole
        /// value the use gives it (`Program.typeAtUse`).
        row_nodes: []const lower.RowNode = &.{},
    };

    /// The type `ty` of a requirement of `context`'s scheme, at the types
    /// the context binds.
    pub fn requirementType(self: *Builder, context: ParamContext, ty: checked.CheckedTypeId) Allocator.Error!TypeId {
        return try self.program.typeAtUse(context.module, ty, context.env, context.row_nodes);
    }

    /// The parameter context of template worker `callee` whose scheme takes
    /// `bound`.
    fn templateParamContext(self: *Builder, callee: WorkerId, bound: []const TypeId) ParamContext {
        const target = self.program.worker(callee).*;
        const key = switch (target.key) {
            .template => |key| key,
            .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a worker with dictionary parameters is not a template's"),
        };
        const templates = self.program.module(key.module).view.checked_procedure_templates;
        return .{
            .module = key.module,
            .params = lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), templates.templates.items()[@backingInt(key.template)].evidence_params),
            .env = .{ .module = key.module, .vars = target.scheme_vars, .bound = bound },
            .row_nodes = target.generic_row_nodes,
        };
    }

    /// The requirements of the scheme of template worker `callee`, over all
    /// of its positions.
    fn templateRequirementScope(self: *Builder, callee: WorkerId) Program.RequirementScope {
        const target = self.program.worker(callee).*;
        return .{
            .module = target.module,
            .vars = target.scheme_vars,
            .row_nodes = target.generic_row_nodes,
            .params = if (target.dict_scope_params.len == 0) &.{} else target.dict_scope_params[0],
        };
    }

    fn scopeParams(self: *Builder, scope_id: checked.DispatchScopeId) []const static_dispatch.EvidenceParamRecord {
        const templates = self.view.view.checked_procedure_templates;
        return lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), templates.dispatch_scopes.items()[@backingInt(scope_id)].evidence_params);
    }

    /// The parameter context of the generalized local scheme `scheme` of this
    /// body's module at `instance`.
    fn localParamContext(self: *const Builder, scheme: lower.LocalScheme, instance: LocalInstance) ParamContext {
        return .{
            .module = self.module,
            .params = scheme.params,
            .env = .{ .module = self.module, .vars = instance.vars, .bound = instance.bound },
            .row_nodes = instance.row_nodes,
        };
    }

    /// The dictionary for evidence parameter `index` of `context`. An entry
    /// the checker left to the concrete callable (`from_callable`) is the
    /// dictionary of the parameter's dispatcher at the types the context
    /// binds.
    pub fn paramDictionary(self: *Builder, evidence: []const static_dispatch.CheckedEvidence, index: u32, context: ParamContext) Allocator.Error!Word {
        switch (evidence[index].resolution) {
            // A literal chain reads only the requirements of the literal's
            // closed type, and evidence for a closed type names no scope
            // (design.md "Literal Arguments").
            .constraint => |constraint| if (!self.chainHoldsScope(constraint.index.depth)) invariant("a literal chain read evidence of a scope it never entered"),
            .from_callable => {
                if (index >= context.params.len) invariant("callable-derived evidence names a parameter its scheme does not have");
                return try self.derivedParamDictionary(index, context);
            },
            .direct, .structural, .from_scheme, .checked_error, .unreachable_value => {},
        }
        const interface = if (index < context.params.len) try self.requirementType(context, context.params[index].callable_ty) else null;
        return try self.dictionaryOfRef(self.checkedEvidenceRefIndex(&evidence[index]), evidence[index], interface);
    }

    /// Whether the scope `depth` frames out from the innermost entered one
    /// is a frame of the current literal chain. Outside a chain every scope
    /// is the worker's own.
    fn chainHoldsScope(self: *const Builder, depth: u32) bool {
        const first = self.foreign_scopes orelse return true;
        return depth < self.alias_scopes.count() - first;
    }

    /// The dictionary of scheme parameter `index`, resolved from the types
    /// its instantiation `context` binds its requirement at.
    fn derivedParamDictionary(self: *Builder, index: u32, context: ParamContext) Allocator.Error!Word {
        if (index >= context.params.len) invariant("a dictionary parameter names a requirement its scheme does not have");
        return try self.paramDictionaryFromType(context.params[index], context.env, context.row_nodes);
    }

    /// A requirement, and the module whose structural and crashing methods
    /// its dictionary names.
    const RequirementKey = struct { module: types.ModuleIndex, requirement: lower.DictRequirement };

    /// The dictionary of `root`, resolved from its dispatcher's type
    /// (`Program.resolveRequirement`), with each method target's own
    /// requirements resolved the same way (`Program.dictionaryGraph`). A
    /// body builds one per requirement: every recursive use of a method in
    /// its checked evidence asks for one, and methods that call one another
    /// have such a use on each path through them.
    pub fn dictionaryFromType(self: *Builder, root: lower.DictRequirement) Allocator.Error!Word {
        if (self.requirement_dictionaries.get(.{ .module = self.module, .requirement = root })) |built| return built;
        return try self.dictionaryOfGraph(.{ .requirement = root }, .invariant);
    }

    /// What a dictionary graph holds for a requirement on a scope variable
    /// that this body's scopes hold no dictionary for. A body's own dispatch
    /// never names one, since checking requires the dictionary in scope. A
    /// nominal's override does where the body composes the nominal's
    /// descriptor at its own variables without the override's `where`
    /// clause in scope; checking reports a missing method at any dispatch
    /// from this body that reaches that override, so it crashes as that
    /// checked error.
    const MissingScopeDictionary = enum { invariant, checked_error };

    /// The dictionary of the requirement graph `root`: a target's dictionary
    /// is its entry capturing the descriptors of the types its scheme takes,
    /// its children's dictionaries, and literal thunks derived from those
    /// types, each adapted to the callable its requirement names. Entries are
    /// built in completion order, so a target's children are built before it,
    /// and every requirement that shares a target takes the one dictionary
    /// built for it. A target its own requirements lead back to is reserved
    /// before its children are built, so the dictionaries of a requirement
    /// that reaches itself capture one another (`materializeCallable`).
    fn dictionaryOfGraph(self: *Builder, root: lower.DictionaryRoot, missing: MissingScopeDictionary) Allocator.Error!Word {
        const graph = try self.program.dictionaryGraph(root);
        const nodes = graph.nodes;
        // Each entry's dictionary, at the callable its requirement names.
        const words = try self.allocator.alloc(?Word, nodes.len);
        defer self.allocator.free(words);
        @memset(words, null);
        // Each target's dictionary at the target's own callable: the reserved
        // recipe of one its requirements lead back to, and otherwise the
        // dictionary built for it, null until it is.
        const targets = try self.allocator.alloc(?Word, nodes.len);
        defer self.allocator.free(targets);
        for (nodes, targets) |node, *target_word| target_word.* = switch (node.kind) {
            .target => |target| if (target.recursive) .{ .recipe = try self.recipes.reserve() } else null,
            .resolved, .shared => null,
        };
        for (graph.completion_order) |index| {
            const node = nodes[index];
            words[index] = switch (node.kind) {
                .resolved => |resolution| switch (resolution) {
                    .structural => |structural| try self.composeDictionary(try self.program.structuralWorker(self.module, structural.method), &.{try self.descWord(structural.over)}),
                    .crash => |kind| try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, kind), &.{}),
                    .scope_variable => |variable| try self.variableDictionary(variable, node.requirement.?) orelse switch (missing) {
                        .invariant => invariant("a scope variable's method requirement has no dictionary in its scope, which checking requires"),
                        .checked_error => try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, .checked_error), &.{}),
                    },
                    // A nominal's own override can require a method only a
                    // use's evidence names: a comparison or hash this body
                    // makes takes the override from that evidence instead (`descWordIn`).
                    .evidence_only => switch (missing) {
                        .invariant => invariant("a derived codec or map, or a method a local procedure implements, is resolved from a type alone, but checking records each at the dispatch it serves"),
                        .checked_error => try self.composeDictionary(try self.program.crashDictionaryWorker(self.module, .checked_error), &.{}),
                    },
                    .target, .callable_eval => invariant("a dictionary's target requirement is not a resolved node"),
                },
                .shared => |head| try self.adaptTargetDictionary(targets[head].?, nodes[head].kind.target, node.requirement.?.callable),
                .target => |target| blk: {
                    const worker = self.program.worker(target.target).*;
                    const bound = target.instance.bound;
                    const hidden = try self.program.arena.allocator().alloc(Word, bound.len + target.children.len + worker.literal_params);
                    for (bound, hidden[0..bound.len]) |ty, *desc| desc.* = try self.descWord(ty);
                    for (target.children, hidden[bound.len..][0..target.children.len]) |child, *dictionary| dictionary.* = words[child].?;
                    try self.derivedLiteralArgs(target.target, bound, hidden[bound.len + target.children.len ..]);
                    const entry = try self.program.targetEntry(target);
                    if (targets[index]) |reserved| {
                        try self.recipes.set(reserved.recipe, try self.dictionaryRecipe(entry, hidden));
                    } else {
                        targets[index] = try self.composeDictionary(entry, hidden);
                    }
                    const dictionary = targets[index].?;
                    break :blk if (node.requirement) |requirement| try self.adaptTargetDictionary(dictionary, target, requirement.callable) else dictionary;
                },
            };
        }
        // A graph that crashes where a scope holds no dictionary is not what
        // `dictionaryFromType` gives its requirements.
        if (missing == .invariant) {
            for (nodes, words) |node, word| {
                if (node.kind != .target) continue;
                const requirement = node.requirement orelse continue;
                try self.requirement_dictionaries.put(self.allocator, .{ .module = self.module, .requirement = requirement }, word.?);
            }
        }
        return words[0].?;
    }

    /// `dictionary`, of `target`'s entry, at the method's `callable`.
    fn adaptTargetDictionary(self: *Builder, dictionary: Word, target: lower.DictionaryNode.Target, callable: TypeId) Allocator.Error!Word {
        const own_fn = try self.program.targetFormal(target);
        return try self.adaptDictionary(dictionary, try self.program.signatureAt(target.target, own_fn, target.instance.bound), callable);
    }

    /// The dictionary this body's scopes hold for `requirement`'s method on
    /// scope variable `index`, as `requirement` calls it, or null when they
    /// hold none (`MissingScopeDictionary`). The worker's scope
    /// holds the dictionary at the interface its own requirement names, so
    /// a requirement naming another storage of that signature (the wider
    /// result row of a nominal override's or a target's own requirement)
    /// takes it adapted, as evidence handing the dictionary on does
    /// (`dictionaryOfAt`, design.md "Sealed Result Rows").
    fn variableDictionary(self: *Builder, index: u32, requirement: lower.DictRequirement) Allocator.Error!?Word {
        const worker = self.currentWorker().*;
        if (index >= worker.scheme_vars.len) invariant("a dispatcher variable is outside its worker's scope");
        const variable = worker.scheme_vars[index];
        const method_text = self.program.module(requirement.module).nameStore().methodNameText(requirement.method);
        const names = self.program.module(worker.module).nameStore();
        var offset: usize = 0;
        for (worker.dict_scopes, worker.dict_scope_params) |scope, params| {
            for (scope, 0..) |param_index, position| {
                const param = params[param_index];
                if (param.dispatcher_ty != variable or !std.mem.eql(u8, names.methodNameText(param.method), method_text)) continue;
                const dictionary = try self.dictInputWord(offset + position);
                const declared = try self.program.converter().convert(worker.module, param.callable_ty, (try self.program.scopeEnv(self.worker_id)).*);
                const own = try self.program.dictionaryTypeAtEdge(self.allocator, declared, requirement.callable);
                return try self.adaptDictionary(dictionary, own, requirement.callable);
            }
            offset += scope.len;
        }
        return null;
    }

    /// The dictionary of a derived map with the checked selection `plan`,
    /// at the function type `fn_ty` (`input, transform -> output`): its
    /// worker captures the descriptors of the input and output unions, of
    /// the selected variant's payloads, and of the transformed payload.
    pub fn structuralMapDictionary(self: *Builder, plan: static_dispatch.DerivedMapPlan, effectful: bool, fn_ty: TypeId) Allocator.Error!Word {
        const store = &self.program.store;
        const function = switch (store.get(fn_ty)) {
            .function => |value| value,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a derived map's callable type is not a function type"),
        };
        const args = try self.allocator.dupe(TypeId, store.span(function.args));
        defer self.allocator.free(args);
        if (args.len != 2) invariant("a derived map does not take a value and a transform");
        const transform = switch (store.get(args[1])) {
            .function => |value| value,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a derived map's transform is not a function"),
        };
        const mapped = transform.ret;
        const name = try store.internName(self.view.nameStore().tagLabelText(plan.tag));
        const input_union = switch (store.get(try self.structuralType(args[0]))) {
            .tag_union => |value| value,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a derived map's input is not a tag union"),
        };
        const payload_types: []const TypeId = for (store.tagSpan(input_union.tags)) |tag| {
            if (tag.name == name) break try self.allocator.dupe(TypeId, store.span(tag.payloads));
        } else invariant("a derived map's selected tag is not in its input row");
        defer self.allocator.free(payload_types);
        if (plan.payload_index >= payload_types.len) invariant("a derived map's selected payload is past its tag's payloads");
        const map: lower.StructuralMap = .{ .name = name, .payload_index = plan.payload_index, .arity = @intCast(payload_types.len), .effectful = effectful };
        const descs = try self.allocator.alloc(Word, 3 + payload_types.len);
        defer self.allocator.free(descs);
        descs[0] = try self.descWord(args[0]);
        descs[1] = try self.descWord(function.ret);
        for (payload_types, descs[2..][0..payload_types.len]) |ty, *desc| desc.* = try self.descWord(ty);
        descs[2 + payload_types.len] = try self.descWord(mapped);
        return try self.composeDictionary(try self.program.structuralMapWorker(self.module, map), descs);
    }

    /// The instantiation and hidden arguments of `callee`, the procedure a
    /// dispatch edge reached through the exact procedure alias the method is
    /// bound to (`EvidenceTargetInstantiation.alias`). The edge instantiated
    /// the alias's scope (`node.subst`) and resolved its requirements
    /// (`through_alias`); each alias's forwarded lookup recorded its own
    /// substitution and evidence over that scope, so lowering the lookup's
    /// in the scope so instantiated gives the next alias's, alias by alias,
    /// up to the procedure the chain reaches, whose instantiation the
    /// chain's last lookup gives.
    pub fn aliasTargetInstance(self: *Builder, node: static_dispatch.EvidenceNode, callee: WorkerId, edge: checked.LiteralEdge) Allocator.Error!CallInstance {
        const table = self.view.view.static_dispatch_plans;
        const alias = node.target.alias orelse invariant("an alias-instantiated target has no alias binding");
        const alias_module = self.program.moduleByKey(alias.module).index;
        const first = self.aliasTargetFirstStep(node);
        // The edge's instantiation of the first alias's scope, in this body.
        const node_subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
        if (node_subst.len != first.vars.len) invariant("an alias edge's substitution differs from its alias's scope");
        const bound = try self.program.arena.allocator().alloc(TypeId, node_subst.len);
        for (node_subst, bound) |checked_ty, *ty| ty.* = try self.convert(checked_ty);
        const evidence = table.aliasScopeEvidence(node);
        // The module holding the alias chain records the target's
        // instantiation composed through it (design.md "Literal Arguments").
        // A dispatch through another module's alias whose first scope takes
        // no literal argument reads each alias's forwarded lookup, an edge of
        // the alias's module, in that alias's scope, as a use of the alias
        // does; one whose first scope takes literal arguments derives them
        // from that instantiation.
        const literal_source: AliasLiterals = if (alias_module == self.module) blk: {
            const literals = try self.program.arena.allocator().alloc(Word, self.program.worker(callee).literal_params);
            try self.fillLiteralArgs(null, edge, literals);
            break :blk .{ .edge = literals };
        } else if (first.literal_requirements.len == 0) .scopes else .derived;
        const call_fn = try self.convert(node.instantiation.alias);
        const context = try self.aliasParamContext(first, bound, evidence, call_fn);
        return try self.aliasChainInstance(.{
            .callee = callee,
            .first = first,
            .context = context,
            .dicts = try self.aliasUseDictionaries(callee, bound, .{ .first = first, .evidence = evidence, .context = context, .literals = &.{}, .literal_source = literal_source, .call_fn = call_fn }),
            .literals = &.{},
            .literal_source = literal_source,
            .call_fn = call_fn,
        });
    }

    /// The first step of the alias chain of the alias the target of dispatch
    /// edge `node` is bound to.
    fn aliasTargetFirstStep(self: *Builder, node: static_dispatch.EvidenceNode) AliasStep {
        const alias = node.target.alias orelse invariant("an alias-instantiated target has no alias binding");
        const alias_module = self.program.moduleByKey(alias.module).index;
        return switch (alias.binding) {
            .top_level => |pattern| self.callableEvalAliasStep(alias_module, self.program.callable_eval_by_pattern.get(.{ .module = alias_module, .pattern = pattern }) orelse
                invariant("a method's alias binding has no callable-eval template")),
            .local => |local| self.localAliasStep(alias_module, local.lookup, local.dispatch_scope),
        };
    }

    /// The instantiation of the procedure a use reaches through exact
    /// procedure alias `alias`. The use instantiates the alias's scope, with
    /// `subst` over its variables (empty where checking recorded none, as
    /// `call_fn` then relates them) and `evidence` for its requirements, and
    /// `edge` supplies its literal arguments (`.literal` where checking
    /// recorded none).
    pub fn aliasUseInstance(self: *Builder, alias: AliasCallee, subst: []const checked.CheckedTypeId, evidence: []const static_dispatch.CheckedEvidence, call_fn: TypeId, edge: checked.LiteralEdge) Allocator.Error!CallInstance {
        const first = self.callableEvalAliasStep(alias.module, alias.template);
        const bound = try self.aliasScopeBound(first, subst, call_fn);
        const use: Declaration.AliasUse = .{
            .first = first,
            .evidence = evidence,
            .context = try self.aliasParamContext(first, bound, evidence, call_fn),
            .literals = try self.aliasLiteralArgs(first, edge),
            .literal_source = if (edge == .literal) .derived else .scopes,
            .call_fn = call_fn,
        };
        return try self.aliasChainInstance(.{
            .callee = alias.target,
            .first = first,
            .context = use.context,
            .dicts = try self.aliasUseDictionaries(alias.target, bound, use),
            .literals = use.literals,
            .literal_source = use.literal_source,
            .call_fn = call_fn,
        });
    }

    /// `aliasUseInstance` for a platform requirement `required` the app binds
    /// to `alias`. Checking pairs the two after the platform's use, so the
    /// use records no instantiation of the alias's scope: `call_fn` relates
    /// its variables and the requirement carries the app's root evidence for
    /// its scheme.
    fn requiredAliasInstance(self: *Builder, alias: AliasCallee, required: checked.PlatformRequiredProcedureResolvedRef, call_fn: TypeId) Allocator.Error!CallInstance {
        const first = self.callableEvalAliasStep(alias.module, alias.template);
        const scope = try self.requiredAliasScope(first, required, call_fn);
        return try self.aliasChainInstance(.{
            .callee = alias.target,
            .first = first,
            .context = scope.context,
            .dicts = scope.dicts,
            .literals = &.{},
            .literal_source = .derived,
            .call_fn = call_fn,
        });
    }

    /// The instantiation and dictionaries of the scope of alias `alias_step`
    /// that platform requirement `required` enters. The evidence is the app's,
    /// resolved in its module at the scope's types.
    fn requiredAliasScope(self: *Builder, alias_step: AliasStep, required: checked.PlatformRequiredProcedureResolvedRef, call_fn: TypeId) Allocator.Error!struct { context: ParamContext, dicts: []const Word } {
        const bound = try self.aliasScopeBound(alias_step, &.{}, call_fn);
        const span = required.root_evidence orelse {
            const context = try self.aliasParamContext(alias_step, bound, &.{}, call_fn);
            return .{ .context = context, .dicts = try self.scopeDictionaries(context, &.{}) };
        };
        const owner = self.program.moduleByKey(span.checked_module);
        const saved_module = self.module;
        const saved_view = self.view;
        const saved_env = self.env;
        const saved_foreign = self.foreign_scopes;
        defer {
            self.module = saved_module;
            self.view = saved_view;
            self.env = saved_env;
            self.foreign_scopes = saved_foreign;
        }
        self.module = owner.index;
        self.view = owner;
        self.env = .{ .module = alias_step.module, .vars = alias_step.vars, .bound = bound };
        self.foreign_scopes = self.alias_scopes.count();
        const evidence = owner.view.static_dispatch_plans.evidence_refs.items()[span.span.start..][0..span.span.len];
        const context = try self.aliasParamContext(alias_step, bound, evidence, call_fn);
        return .{ .context = context, .dicts = try self.scopeDictionaries(context, evidence) };
    }

    /// The types the variables of alias `alias_step`'s scope take at a use: those
    /// of the use's substitution `subst`, where an entry it left erroneous or
    /// did not record takes what the use's function type relates it to, or
    /// seals.
    fn aliasScopeBound(self: *Builder, alias_step: AliasStep, subst: []const checked.CheckedTypeId, call_fn: TypeId) Allocator.Error![]const TypeId {
        if (subst.len != 0 and subst.len != alias_step.vars.len) invariant("a use's substitution differs from its alias's scope");
        const bound = try self.program.arena.allocator().alloc(TypeId, alias_step.vars.len);
        var unrecorded = subst.len != alias_step.vars.len;
        for (subst) |checked_ty| unrecorded = unrecorded or self.view.types().payloadTag(checked_ty) == .err;
        if (!unrecorded) {
            for (subst, bound) |checked_ty, *ty| ty.* = try self.convert(checked_ty);
            return bound;
        }
        const generic = try self.allocator.alloc(TypeId, alias_step.vars.len);
        defer self.allocator.free(generic);
        for (generic, 0..) |*slot, index| slot.* = try self.program.store.variable(@intCast(index));
        const alias_fn = alias_step.fn_ty orelse invariant("an alias with an unrecorded use has no function type");
        const generic_fn = try self.program.converter().convert(alias_step.module, alias_fn, .{ .module = alias_step.module, .vars = alias_step.vars, .bound = generic });
        const related = try self.relateVariablesPartial(&.{.{ generic_fn, call_fn }}, alias_step.vars.len);
        defer self.allocator.free(related);
        for (bound, related, alias_step.vars, 0..) |*slot, ty, variable, index| {
            slot.* = if (index < subst.len and self.view.types().payloadTag(subst[index]) != .err)
                try self.convert(subst[index])
            else
                ty.get() orelse try self.program.converter().sealedScheme(alias_step.module, variable);
        }
        return bound;
    }

    /// The literal arguments the edge `edge` of this body's module gives the
    /// scope of alias `alias_step`.
    fn aliasLiteralArgs(self: *Builder, alias_step: AliasStep, edge: checked.LiteralEdge) Allocator.Error![]const Word {
        if (edge == .literal) return &.{};
        const literals = try self.program.arena.allocator().alloc(Word, alias_step.literal_requirements.len);
        try self.fillLiteralArgs(null, edge, literals);
        return literals;
    }

    /// Walk an alias chain from the scope `chain` enters up to the procedure
    /// it reaches: each alias's forwarded lookup, read in that alias's scope,
    /// gives the next alias's instantiation, and the last gives the target's.
    fn aliasChainInstance(self: *Builder, chain: AliasChain) Allocator.Error!CallInstance {
        const arena = self.program.arena.allocator();
        const callee = chain.callee;
        var alias_step = chain.first;
        var requirements = chain.context;
        var dicts = chain.dicts;
        var literals = chain.literals;
        var literal_source = chain.literal_source;

        const saved_module = self.module;
        const saved_view = self.view;
        const saved_env = self.env;
        const saved_foreign = self.foreign_scopes;
        const saved_scopes = self.alias_scopes.mark();
        const in_reach = self.alias_scopes.count();
        defer {
            self.module = saved_module;
            self.view = saved_view;
            self.env = saved_env;
            self.foreign_scopes = saved_foreign;
            self.alias_scopes.leaveTo(saved_scopes);
        }
        while (true) {
            self.module = alias_step.module;
            self.view = self.program.module(alias_step.module);
            self.env = requirements.env;
            self.alias_scopes.leaveTo(saved_scopes);
            try self.alias_scopes.enter(self.allocator, .{ .params = try self.runtimeParams(alias_step.params), .requirements = requirements, .dicts = dicts, .literals = literals, .literal_requirements = &.{}, .saved_env = self.env });
            self.foreign_scopes = in_reach;
            const lookup_subst = self.siteSubstitution(alias_step.lookup);
            const evidence = self.view.view.static_dispatch_plans.siteEvidence(alias_step.lookup) orelse &.{};
            const ref_id = self.view.view.resolved_value_refs.lookupIdByExpr(alias_step.lookup) orelse
                invariant("a forwarded procedure alias lookup has no resolved reference");
            const lookup_ref = self.view.view.resolved_value_refs.ref(ref_id);
            const next: AliasStep = switch (lookup_ref) {
                .local_proc => |local| if (local.is_alias)
                    self.localAliasStep(alias_step.module, local.expr, local.dispatch_scope)
                else
                    invariant("an alias chain reaches a local procedure, which a forwarding alias never does"),
                inline .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc, .platform_required_proc => |ref, tag| blk: {
                    const use = if (tag == .platform_required_proc) ref.procedure else ref;
                    const resolved = self.program.procedureBinding(use.binding);
                    switch (resolved.body) {
                        .callable_eval_template => |template_id| {
                            const template = self.program.module(resolved.module).view.callable_eval_templates.templates[@backingInt(template_id)];
                            if (template.forwarded_lookup != .none) break :blk self.callableEvalAliasStep(resolved.module, template_id);
                            invariant("an alias chain reaches a computed callable, which a forwarding alias never does");
                        },
                        .direct_template => {},
                        .checked_error => invariant("an alias chain reaches a rejected binding"),
                    }
                    // A platform requirement's lookup records no
                    // instantiation of the app's procedure.
                    if (tag == .platform_required_proc) return try self.requiredInstanceAt(callee, ref, lookup_subst, chain.call_fn, .literal);
                    // The procedure the chain reaches: its substitution and
                    // evidence are the lookup's.
                    const target = self.program.worker(callee).*;
                    const owned_bound = try self.boundTypesAt(callee, lookup_subst, evidence, chain.call_fn);
                    defer self.allocator.free(owned_bound);
                    const target_bound = try arena.dupe(TypeId, owned_bound);
                    const hidden = try self.allocator.alloc(Word, target_bound.len + target.dictionary_params.len + target.literal_params);
                    errdefer self.allocator.free(hidden);
                    const overrides: []const Tables.ScopedOverride = if (target.dictionary_params.len == 0) &.{} else try self.evidenceOverrides(evidence, self.templateParamContext(callee, target_bound).params);
                    for (target_bound, hidden[0..target_bound.len]) |ty, *desc| desc.* = try self.descWordIn(ty, overrides);
                    const target_literals = hidden[target_bound.len + target.dictionary_params.len ..];
                    switch (literal_source) {
                        .edge => |literal_args| @memcpy(target_literals, literal_args),
                        .scopes => try self.fillLiteralArgs(null, .{ .use = alias_step.lookup }, target_literals),
                        .derived => try self.derivedLiteralArgs(callee, target_bound, target_literals),
                    }
                    const ret = try self.program.signatureAt(callee, target.ret, target_bound);
                    if (target.dictionary_params.len == 0) return .{ .hidden = hidden, .bound = target_bound, .ret = ret };
                    const context = self.templateParamContext(callee, target_bound);
                    for (target.dictionary_params, hidden[target_bound.len..][0..target.dictionary_params.len]) |param_index, *dict| {
                        if (param_index >= evidence.len) invariant("an alias's forwarded lookup's evidence does not cover its target's dictionaries");
                        dict.* = try self.paramDictionary(evidence, param_index, context);
                    }
                    return .{ .hidden = hidden, .bound = target_bound, .ret = ret };
                },
                .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .platform_required_declaration, .platform_required_checked_error, .platform_required_const => invariant("a forwarded procedure alias lookup names no procedure"),
            };
            // A platform requirement bound to the app's alias enters that
            // alias's scope as a use with no recorded instantiation.
            if (lookup_ref == .platform_required_proc) {
                const scope = try self.requiredAliasScope(next, lookup_ref.platform_required_proc, chain.call_fn);
                requirements = scope.context;
                dicts = scope.dicts;
                literals = &.{};
                literal_source = .derived;
                alias_step = next;
                continue;
            }
            if (lookup_subst.len != next.vars.len) invariant("an alias's forwarded lookup's substitution differs from the next alias's scope");
            const next_bound = try arena.alloc(TypeId, lookup_subst.len);
            for (lookup_subst, next_bound) |checked_ty, *ty| ty.* = try self.convert(checked_ty);
            requirements = try self.aliasParamContext(next, next_bound, evidence, chain.call_fn);
            dicts = try self.scopeDictionaries(requirements, evidence);
            literals = switch (literal_source) {
                .scopes => try self.aliasLiteralArgs(next, .{ .use = alias_step.lookup }),
                .edge, .derived => &.{},
            };
            alias_step = next;
        }
    }

    /// The step of an alias chain through a local exact procedure alias of
    /// `module`, which owns generalized scope `dispatch_scope` when its
    /// scheme has one.
    fn localAliasStep(self: *Builder, module: ModuleIndex, lookup: ExprId, dispatch_scope: ?checked.DispatchScopeId) AliasStep {
        const scope_id = dispatch_scope orelse return .{ .module = module, .lookup = lookup, .scheme = null, .vars = &.{}, .params = &.{} };
        const templates = self.program.module(module).view.checked_procedure_templates;
        const scope = templates.dispatch_scopes.items()[@backingInt(scope_id)];
        return .{
            .module = module,
            .lookup = lookup,
            .scheme = .{ .scope = scope_id },
            .vars = lower.poolSlice(checked.CheckedTypeId, templates.scheme_vars_pool.items(), scope.scheme_vars),
            .named_row_nodes = templates.scopeNamedRowNodes(&scope),
            .params = lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), scope.evidence_params),
            .literal_requirements = templates.scopeLiteralRequirements(&scope),
        };
    }

    /// The step of an alias chain through the exact procedure alias
    /// `template_id` of `module_index`: its forwarded lookup in its entry
    /// wrapper's scope.
    fn callableEvalAliasStep(self: *Builder, module_index: ModuleIndex, template_id: checked.CallableEvalTemplateId) AliasStep {
        const view = self.program.module(module_index);
        const template = view.view.callable_eval_templates.templates[@backingInt(template_id)];
        const wrapper = self.program.wrapper_by_root.get(.{ .module = module_index, .root = template.root }) orelse
            invariant("a callable-eval template's root has no entry wrapper");
        const owner = self.program.moduleByKey(.{ .bytes = wrapper.artifact.bytes });
        const templates = owner.view.checked_procedure_templates;
        const wrapper_template = templates.templates.items()[@backingInt(wrapper.template)];
        return .{
            .module = module_index,
            .lookup = template.forwarded_lookup.get() orelse invariant("a method's alias binding is not an exact procedure alias"),
            .scheme = .{ .template = wrapper.template },
            .vars = lower.poolSlice(checked.CheckedTypeId, templates.scheme_vars_pool.items(), wrapper_template.scheme_vars),
            .named_row_nodes = templates.templateNamedRowNodes(&wrapper_template),
            .params = lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), wrapper_template.evidence_params),
            .literal_requirements = templates.templateLiteralRequirements(&wrapper_template),
            .fn_ty = template.checked_fn_root,
        };
    }

    /// The dictionaries of the scope of the first alias of a chain a use
    /// enters (`alias`), whose variables take `bound`, reaching procedure
    /// `target`: built in a declaration context of that scope, since a
    /// captured codec requirement the chain hands on to `target` has a codec
    /// that calls `target`'s local procedures, built from the instance the
    /// chain reaches (`forwardedDeclaration`).
    fn aliasUseDictionaries(self: *Builder, target: WorkerId, bound: []const TypeId, alias: Declaration.AliasUse) Allocator.Error![]const Word {
        const params = alias.first.params;
        if (alias.evidence.len != params.len) invariant("an alias scope's evidence differs from its requirements");
        const words = try self.program.arena.allocator().alloc(Word, params.len);
        if (params.len == 0) return words;
        const dicts = try self.allocator.alloc(?Word, params.len);
        defer self.allocator.free(dicts);
        @memset(dicts, null);
        const building = try self.allocator.alloc(bool, params.len);
        defer self.allocator.free(building);
        @memset(building, false);
        var declaration: Declaration = .{
            .serial = self.nextDeclarationSerial(),
            .worker = target,
            .bound = bound,
            .words = .{ .descs = &.{}, .literals = alias.literals },
            .dicts = dicts,
            .building = building,
            .source = .{ .call = .{
                .evidence = alias.evidence,
                .context = alias.context,
                .owner = null,
                .site = self.readingScope(),
            } },
            .outer = self.declaration,
            .scope = .{ .alias = alias },
        };
        for (words, 0..) |*word, slot| word.* = try self.declarationDictionary(&declaration, slot);
        return words;
    }

    /// The parameter context of the scope of alias `alias_step`, whose
    /// variables take `bound`, at a use of function type `call_fn` that
    /// recorded `evidence` for the scope's requirements: an alias has the type
    /// of the procedure it forwards to, so each row node of its scheme takes
    /// the whole type at its position there, or, when only its requirements
    /// mention it, of what those are at the use.
    fn aliasParamContext(self: *Builder, alias_step: AliasStep, bound: []const TypeId, evidence: []const static_dispatch.CheckedEvidence, call_fn: TypeId) Allocator.Error!ParamContext {
        const module = alias_step.module;
        const params = alias_step.params;
        const plain: ParamContext = .{ .module = module, .params = params, .env = .{ .module = module, .vars = alias_step.vars, .bound = bound } };
        if (params.len == 0) return plain;
        const root = alias_step.fn_ty orelse self.program.module(module).bodies().exprType(alias_step.lookup);
        const scope = try self.program.rowScope(module, &.{}, alias_step.vars, alias_step.named_row_nodes, root, params);
        if (scope.row_nodes.len == 0) return plain;
        const captured = try self.allocator.alloc(lower.Related, scope.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        try self.program.captureUseType(&scope, call_fn, captured);
        const decided = try self.captureThroughEvidence(.{ .module = module, .vars = scope.vars, .row_nodes = scope.row_nodes, .params = params }, evidence, captured);
        const at = try self.program.rowScopeAtUse(module, &scope, params, bound, captured, decided);
        return .{ .module = module, .params = params, .env = at.env, .row_nodes = at.row_nodes };
    }

    /// The dictionaries of an alias's scope, `context` at a use, from the
    /// use's `evidence`.
    fn scopeDictionaries(self: *Builder, context: ParamContext, evidence: []const static_dispatch.CheckedEvidence) Allocator.Error![]const Word {
        if (evidence.len != context.params.len) invariant("an alias scope's evidence differs from its requirements");
        const dicts = try self.program.arena.allocator().alloc(Word, context.params.len);
        for (dicts, 0..) |*dict, index| dict.* = try self.paramDictionary(evidence, @intCast(index), context);
        return dicts;
    }

    fn runtimeParams(self: *const Builder, params: []const static_dispatch.EvidenceParamRecord) Allocator.Error![]const u32 {
        var indices: std.ArrayList(u32) = .empty;
        for (params, 0..) |_, index| {
            try indices.append(self.program.arena.allocator(), @intCast(index));
        }
        return indices.items;
    }

    /// The hidden arguments of `callee` instantiated at `subst` (or, with
    /// none recorded, at what `call_fn` relates its variables to), its
    /// dictionaries derived from those types: each requirement dispatches on
    /// its dispatcher's type at the instantiation, as checking selects
    /// targets.
    pub fn callableDerivedHidden(self: *Builder, callee: WorkerId, subst: []const checked.CheckedTypeId, call_fn: ?TypeId) Allocator.Error![]Word {
        return (try self.callableDerivedInstance(callee, subst, call_fn)).hidden;
    }

    /// `callableDerivedHidden` with the instantiation it computed.
    pub fn callableDerivedInstance(self: *Builder, callee: WorkerId, subst: []const checked.CheckedTypeId, call_fn: ?TypeId) Allocator.Error!CallInstance {
        const owned = try self.boundTypesAt(callee, subst, &.{}, call_fn);
        defer self.allocator.free(owned);
        return try self.typesDerivedInstance(callee, try self.program.arena.allocator().dupe(TypeId, owned));
    }

    /// The call instance of `callee` whose scheme variables take `bound`
    /// (arena-owned), its dictionaries and literal arguments derived from
    /// those types.
    fn typesDerivedInstance(self: *Builder, callee: WorkerId, bound: []const TypeId) Allocator.Error!CallInstance {
        const target = self.program.worker(callee).*;
        const hidden = try self.allocator.alloc(Word, bound.len + target.dictionary_params.len + target.literal_params);
        errdefer self.allocator.free(hidden);
        for (bound, hidden[0..bound.len]) |ty, *desc| desc.* = try self.descWord(ty);
        const ret = try self.program.signatureAt(callee, target.ret, bound);
        try self.derivedLiteralArgs(callee, bound, hidden[bound.len + target.dictionary_params.len ..]);
        if (target.dictionary_params.len == 0) return .{ .hidden = hidden, .bound = bound, .ret = ret };
        const instance = try self.program.targetRequirements(callee, bound);
        for (instance.requirements, hidden[bound.len..][0..target.dictionary_params.len]) |requirement, *dict| dict.* = try self.dictionaryFromType(requirement);
        return .{ .hidden = hidden, .bound = bound, .ret = ret };
    }

    /// The Boxy type of a stored constant's type evidence `root` in the
    /// constant store of `source`.
    pub fn constType(self: *Builder, source: lower.ConstSource, root: check.ConstStore.ConstTypeId) Allocator.Error!TypeId {
        const const_types = &self.program.constStore(source).type_store;
        const names = self.program.constNames(source);
        const store = &self.program.store;
        var done: collections.DenseMapUnmanaged(check.ConstStore.ConstTypeId, TypeId) = .empty;
        defer done.deinit(self.allocator);
        const Frame = struct { id: check.ConstStore.ConstTypeId, expanded: bool };
        var stack: std.ArrayList(Frame) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, .{ .id = root, .expanded = false });
        while (stack.pop()) |frame| {
            if (done.contains(frame.id)) continue;
            const ty = const_types.get(frame.id);
            if (!frame.expanded) {
                try stack.append(self.allocator, .{ .id = frame.id, .expanded = true });
                switch (ty) {
                    .list, .box => |child| try stack.append(self.allocator, .{ .id = child, .expanded = false }),
                    .tuple => |range| for (const_types.typeSpan(range)) |child| try stack.append(self.allocator, .{ .id = child, .expanded = false }),
                    .record => |range| for (const_types.fieldSpan(range)) |field| {
                        try stack.append(self.allocator, .{ .id = field.ty, .expanded = false });
                        if (field.value_ty.get()) |value_ty| try stack.append(self.allocator, .{ .id = value_ty, .expanded = false });
                    },
                    .tag_union => |range| for (const_types.tagSpan(range)) |tag| {
                        for (const_types.typeSpan(tag.payloads)) |child| try stack.append(self.allocator, .{ .id = child, .expanded = false });
                    },
                    .func => |func| {
                        for (const_types.typeSpan(func.args)) |child| try stack.append(self.allocator, .{ .id = child, .expanded = false });
                        try stack.append(self.allocator, .{ .id = func.ret, .expanded = false });
                    },
                    .named => |named| {
                        for (const_types.typeSpan(named.args)) |child| try stack.append(self.allocator, .{ .id = child, .expanded = false });
                        // A stored alias is its backing.
                        if (named.kind == .alias) {
                            const backing = named.backing.get() orelse invariant("a stored alias has no backing type");
                            try stack.append(self.allocator, .{ .id = backing.ty, .expanded = false });
                        }
                    },
                    .primitive, .erased, .zst => {},
                }
                continue;
            }
            const converted: TypeId = switch (ty) {
                .primitive => |primitive| try store.primitive(primitive),
                .zst => try store.emptyRecord(),
                .list => |child| try store.intern(.{ .list = done.get(child).? }),
                .box => |child| try store.intern(.{ .box = done.get(child).? }),
                .tuple => |range| blk: {
                    const items = try self.allocator.alloc(TypeId, range.len);
                    defer self.allocator.free(items);
                    for (const_types.typeSpan(range), items) |child, *item| item.* = done.get(child).?;
                    break :blk try store.intern(.{ .tuple = items });
                },
                .record => |range| blk: {
                    const fields = try self.allocator.alloc(types.Field, range.len);
                    defer self.allocator.free(fields);
                    for (const_types.fieldSpan(range), fields) |field, *out| {
                        // An optional field is stored as its presence slot
                        // over the value type; a defaulted field is stored
                        // inline like a required one.
                        out.* = if (field.value_ty.get()) |value_ty|
                            .{ .name = try store.internName(names.recordFieldLabelText(field.name)), .ty = done.get(value_ty).?, .kind = .presence_slot }
                        else
                            .{ .name = try store.internName(names.recordFieldLabelText(field.name)), .ty = done.get(field.ty).?, .kind = .inline_slot };
                    }
                    std.mem.sort(types.Field, fields, store, struct {
                        fn lessThan(s: *types.Store, a: types.Field, b: types.Field) bool {
                            return s.nameLessThan(a.name, b.name);
                        }
                    }.lessThan);
                    break :blk if (fields.len == 0) try store.emptyRecord() else try store.intern(.{ .record = .{ .fields = fields, .ext = null } });
                },
                .tag_union => |range| blk: {
                    const tags = const_types.tagSpan(range);
                    const inputs = try self.allocator.alloc(types.TagInput, tags.len);
                    defer self.allocator.free(inputs);
                    var payload_store: std.ArrayList(TypeId) = .empty;
                    defer payload_store.deinit(self.allocator);
                    for (tags) |tag| {
                        for (const_types.typeSpan(tag.payloads)) |child| try payload_store.append(self.allocator, done.get(child).?);
                    }
                    var at: usize = 0;
                    for (tags, inputs) |tag, *input| {
                        input.* = .{ .name = try store.internName(names.tagLabelText(tag.checked_name)), .payloads = payload_store.items[at..][0..tag.payloads.len] };
                        at += tag.payloads.len;
                    }
                    std.mem.sort(types.TagInput, inputs, store, struct {
                        fn lessThan(s: *types.Store, a: types.TagInput, b: types.TagInput) bool {
                            return s.nameLessThan(a.name, b.name);
                        }
                    }.lessThan);
                    break :blk try store.intern(.{ .tag_union = .{ .tags = inputs, .ext = null } });
                },
                .func => |func| blk: {
                    const args = try self.allocator.alloc(TypeId, func.args.len);
                    defer self.allocator.free(args);
                    for (const_types.typeSpan(func.args), args) |child, *arg| arg.* = done.get(child).?;
                    break :blk try store.intern(.{ .function = .{ .args = args, .ret = done.get(func.ret).?, .effectful = false } });
                },
                // The stored definition names the nominal's declaration by
                // its declaring module's content identity and its source
                // statement, as Monotype reads it; the stored arguments are
                // what it is applied to. A stored type never names a type
                // store of another module: the program a value was evaluated
                // in need not be the one restoring it.
                .named => |named| blk: {
                    if (named.kind == .alias) break :blk done.get(named.backing.get().?.ty).?;
                    const identity = names.moduleIdentityBytes(named.def.module).*;
                    const declaring = self.program.modules.by_identity.get(identity) orelse
                        invariant("a stored type's declaring module is not in this lowering");
                    const source_decl = named.def.source_decl.get() orelse invariant("a stored nominal type names no declaring statement");
                    const view = self.program.module(declaring);
                    const declaration_id = try self.program.store.declarationBySourceDecl(view, source_decl) orelse
                        invariant("a stored type names a declaration its module does not make");
                    const declaration = view.types().nominalDeclarationById(declaration_id);
                    // A declaration in a function body takes its context
                    // arguments, which a stored type leaves out, from the
                    // restoring scope.
                    const context = declaration.contextFormalArgs(view.types());
                    const args = try self.allocator.alloc(TypeId, named.args.len + context.len);
                    defer self.allocator.free(args);
                    for (const_types.typeSpan(named.args), args[0..named.args.len]) |child, *arg| arg.* = done.get(child).?;
                    for (context, args[named.args.len..]) |formal, *arg| arg.* = try self.program.converter().convert(declaring, formal, self.env);
                    break :blk try self.program.converter().nominalAt(declaring, declaration.declaration_root, args);
                },
                // An erased function type is the type of an `.lss` function
                // value or of its captures, which Boxy never restores (design.md
                // "Stored Function Values").
                .erased => invariant("a stored type converted for Boxy holds an erased function type"),
            };
            try done.put(self.allocator, frame.id, converted);
        }
        return done.get(root).?;
    }

    /// The types that variables `0..count` of `formal` take in `actual`: each
    /// variable takes the component of `actual` at the position the variable
    /// has in `formal`. An open row's remainder variable takes the actual
    /// row's entries the formal row does not name.
    pub fn relateVariables(self: *Builder, formal_root: TypeId, actual_root: TypeId, count: usize) Allocator.Error![]TypeId {
        return try self.relateVariablesAll(&.{.{ formal_root, actual_root }}, count);
    }

    /// `relateVariables` for the scheme of worker `target`, whose row nodes
    /// take the actual types at their positions, or the whole values its
    /// requirements relate (`Worker.row_nodes`).
    pub fn relateWorkerVariables(self: *Builder, target: WorkerId, formal: TypeId, actual: TypeId) Allocator.Error![]TypeId {
        const target_worker = self.program.worker(target).*;
        const captured = try self.allocator.alloc(lower.Related, target_worker.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        const related = try self.program.relateVariablesCapturing(self.allocator, &.{.{ formal, actual }}, target_worker.scheme_vars.len, null, target_worker.row_nodes, captured);
        defer self.allocator.free(related);
        const result = try self.allocator.alloc(TypeId, related.len);
        const row_node_start = target_worker.scheme_vars.len - target_worker.row_nodes.len;
        for (related[0..row_node_start], result[0..row_node_start], 0..) |ty, *slot, index| slot.* = ty.get() orelse
            invariantFmt("a related type leaves variable {d} of {d} unrelated", .{ index, related.len });
        for (result[row_node_start..]) |*slot| slot.* = try self.program.store.emptyRecord();
        try self.program.captureThroughTargetRequirements(target, result, captured);
        try self.program.fillRowNodes(target, result, captured);
        return result;
    }

    /// `relateVariables` over several formal and actual type pairs at once.
    pub fn relateVariablesAll(self: *Builder, roots: []const [2]TypeId, count: usize) Allocator.Error![]TypeId {
        const bound = try self.relateVariablesPartial(roots, count);
        defer self.allocator.free(bound);
        const result = try self.allocator.alloc(TypeId, count);
        for (bound, result, 0..) |ty, *slot, index| slot.* = ty.get() orelse {
            var formal_text: std.Io.Writer.Allocating = .init(self.allocator);
            defer formal_text.deinit();
            var actual_text: std.Io.Writer.Allocating = .init(self.allocator);
            defer actual_text.deinit();
            for (roots) |pair| {
                self.debugTypeText(pair[0], &formal_text.writer, 0) catch {};
                formal_text.writer.writeAll("; ") catch {};
                self.debugTypeText(pair[1], &actual_text.writer, 0) catch {};
                actual_text.writer.writeAll("; ") catch {};
            }
            invariantFmt("a related type leaves variable {d} of {d} unrelated: formal {s} actual {s}", .{ index, count, formal_text.written(), actual_text.written() });
        };
        return result;
    }

    /// The relation of `relateVariablesAll`, leaving variables the types do
    /// not relate null.
    pub fn relateVariablesPartial(self: *Builder, roots: []const [2]TypeId, count: usize) Allocator.Error![]lower.Related {
        return try self.program.relateVariablesPartial(self.allocator, roots, count);
    }

    /// Reserve the constructor before following its local-method capture edges.
    /// Re-entry names that same node only where the local procedures it
    /// captures are built from the same declaration instances. A method whose
    /// own requirement is the codec calling it re-enters from the context of
    /// its use (`localSchemeDictionaries`), not from the one the composition
    /// began in.
    pub fn beginCodecComposition(self: *Builder, family: u32, bound: []const TypeId, declarations: []const ?*Declaration, actual: TypeId) Allocator.Error!union(enum) { composing: u32, back_edge: Word } {
        for (self.codec_compositions.items) |composition| {
            if (composition.family != family or !std.mem.eql(TypeId, composition.bound, bound) or !std.mem.eql(?*Declaration, composition.declarations, declarations)) continue;
            const formal = try self.program.substitute(self.allocator, self.program.codec.families.items[family].constructor_fn, bound);
            return .{ .back_edge = try self.adaptDictionary(.{ .recipe = composition.recipe }, formal, actual) };
        }
        const index: u32 = @intCast(self.codec_compositions.items.len);
        const recipe = try self.recipes.reserve();
        try self.codec_compositions.append(self.allocator, .{ .family = family, .bound = bound, .declarations = declarations, .recipe = recipe });
        return .{ .composing = index };
    }

    pub fn finishCodecComposition(self: *Builder, index: u32, composed: Word) void {
        if (self.codec_compositions.items.len != index + 1) invariant("generated codec constructor compositions did not nest");
        const composition = self.codec_compositions.pop().?;
        switch (composed) {
            .recipe => |recipe| self.recipes.setSame(composition.recipe, recipe),
            .static => invariant("a generated codec constructor has no callable recipe"),
        }
    }

    /// The position in `alias_scopes` of the entered scope `depth` scopes
    /// out from the innermost, or null when that scope is one of the
    /// worker's own.
    fn enteredScope(self: *const Builder, depth: u32) ?usize {
        if (self.foreign_scopes) |first| {
            if (depth >= self.alias_scopes.count() - first) invariant("an exact procedure alias's lookup names evidence outside the alias's scope");
            return self.alias_scopes.inReach(depth);
        }
        return if (depth < self.alias_scopes.count()) self.alias_scopes.inReach(depth) else null;
    }

    /// The callable type the requirement of evidence parameter `index` of
    /// the scopes in reach names, at the types its scope is read at: what
    /// its dictionary's method is called at. An entered scope (a scheme
    /// alias's, an exact procedure alias's, a literal chain frame's, a
    /// declaration context's) reads its requirements at the types it was
    /// entered with (`AliasScope.requirements`); the worker's own scopes
    /// read theirs at this body's types.
    pub fn scopeInterface(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!TypeId {
        if (self.enteredScope(index.depth)) |position| {
            const requirements = self.alias_scopes.get(position).requirements;
            if (index.index >= requirements.params.len) invariant("evidence named a parameter its scope does not have");
            return try self.requirementType(requirements, requirements.params[index.index].callable_ty);
        }
        const depth = index.depth - self.alias_scopes.count();
        const worker = self.currentWorker().*;
        if (depth >= worker.dict_scope_params.len) invariant("evidence named a generalized scope outside its worker's scopes");
        const params = worker.dict_scope_params[depth];
        if (index.index >= params.len) invariant("evidence named a parameter its scope does not have");
        return try self.convert(params[index.index].callable_ty);
    }

    /// The dictionary in scope for checked evidence parameter `index`, or
    /// null when the parameter is no dictionary of the worker's scopes: a
    /// requirement on a sealed scheme variable.
    pub fn scopeDictionaryIfAny(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!?Word {
        if (self.foreign_scopes != null) return try self.scopeDictionary(index);
        const aliases = self.alias_scopes.count();
        if (index.depth < aliases) return try self.scopeDictionary(index);
        return try self.workerDictionaryIfAny(.{ .depth = @intCast(index.depth - aliases), .index = index.index });
    }

    /// `scopeDictionaryIfAny` for a parameter of the worker's own scopes,
    /// whose depth counts from its innermost.
    fn workerDictionaryIfAny(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!?Word {
        const depth = index.depth;
        const scopes = self.currentWorker().dict_scopes;
        if (depth >= scopes.len) invariant("evidence named a generalized scope outside its worker's scopes");
        var offset: usize = 0;
        for (scopes[0..depth]) |scope| offset += scope.len;
        for (scopes[depth], 0..) |param_index, position| {
            if (param_index == index.index) return try self.dictInputWord(offset + position);
        }
        return null;
    }

    /// The dictionary of the requirement that evidence parameter `index`
    /// of the worker's scopes names, resolved from the sealed type of the
    /// variable it dispatches on.
    fn sealedScopeDictionary(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!Word {
        const aliases = self.alias_scopes.count();
        if (index.depth < aliases) invariant("a scheme alias scope's requirement has no dictionary");
        return try self.sealedWorkerDictionary(.{ .depth = @intCast(index.depth - aliases), .index = index.index });
    }

    /// `sealedScopeDictionary` for a parameter of the worker's own scopes,
    /// whose depth counts from its innermost.
    fn sealedWorkerDictionary(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!Word {
        const worker = self.currentWorker();
        if (index.depth >= worker.dict_scope_params.len) invariant("evidence named a generalized scope outside its worker's scopes");
        const params = worker.dict_scope_params[index.depth];
        if (index.index >= params.len) invariant("evidence named a parameter its scope does not have");
        return try self.paramDictionaryFromType(params[index.index], self.env, &.{});
    }

    /// The dictionary of requirement `param`, resolved from the types `env`
    /// binds its scheme's variables and the positions of `row_nodes` to
    /// (`Program.typeAtUse`).
    fn paramDictionaryFromType(self: *Builder, param: static_dispatch.EvidenceParamRecord, env: types.Env, row_nodes: []const lower.RowNode) Allocator.Error!Word {
        return try self.dictionaryFromType(.{
            .module = env.module,
            .method = param.method,
            .structural = param.structural.get(),
            .dispatcher = try self.program.typeAtUse(env.module, param.dispatcher_ty, env, row_nodes),
            .callable = try self.program.typeAtUse(env.module, param.callable_ty, env, row_nodes),
        });
    }

    /// Dictionary parameter `param` of the frame at `position` of
    /// `alias_scopes`. A literal chain frame's is composed at its first read,
    /// in the scope that holds the frame's edge. Composing one reads the
    /// dictionaries of the frames below it its evidence names, one frame per
    /// scheme a literal is forwarded through, so those are composed first,
    /// lowest first (`frameReads`): each composition then reads only
    /// dictionaries already composed.
    fn frameDictionary(self: *Builder, position: usize, param: u32) Allocator.Error!Word {
        var demands = std.ArrayList(FrameParam).empty;
        defer demands.deinit(self.allocator);
        try demands.append(self.allocator, .{ .position = position, .param = param });
        while (true) {
            const demand = demands.items[demands.items.len - 1];
            const dictionary = (try self.frameDictionaryAfterReads(demand, &demands)) orelse continue;
            _ = demands.pop();
            if (demands.items.len == 0) return dictionary;
        }
    }

    /// A dictionary parameter of the frame at `position` of `alias_scopes`.
    const FrameParam = struct { position: usize, param: u32 };

    /// The dictionary `demand` names, or null after appending to `demands`
    /// the uncomposed frame dictionaries composing it reads. Each frame
    /// composes through its own parameter interface, including when its
    /// evidence forwards a dictionary from a frame below it.
    fn frameDictionaryAfterReads(self: *Builder, demand: FrameParam, demands: *std.ArrayList(FrameParam)) Allocator.Error!?Word {
        const scope = self.alias_scopes.get(demand.position);
        const slot = std.mem.findScalar(u32, scope.params, demand.param) orelse invariant("evidence named a dictionary parameter its alias scope does not have");
        // A declaration context's frame holds the context's dictionaries,
        // a slot still being built standing for its reserved recipe.
        if (scope.declaration) |declaration| return try self.declarationDictionary(declaration, slot);
        const deferred = scope.deferred_dicts orelse return scope.dicts[slot];
        if (deferred.composed[slot]) |composed| return composed;
        const unread = demands.items.len;
        try self.frameReads(demand.position, deferred, demand.param, demands);
        if (demands.items.len != unread) return null;
        return try self.composeFrameDictionary(demand.position, demand.param, slot);
    }

    /// Append to `demands` each uncomposed literal chain frame dictionary
    /// that composing parameter `param` of the frame at `position`, whose
    /// dictionaries are `deferred`, reads through its evidence: a scope of the chain that a
    /// leaf of the evidence names, through the resolved evidence of each
    /// procedure dictionary's hidden dictionaries (`callInstanceFrom`).
    fn frameReads(self: *Builder, position: usize, deferred: DeferredDictionaries, param: u32, demands: *std.ArrayList(FrameParam)) Allocator.Error!void {
        if (param >= deferred.evidence.len) return;
        const table = deferred.view.view.static_dispatch_plans;
        var pending = std.ArrayList(static_dispatch.CheckedEvidence).empty;
        defer pending.deinit(self.allocator);
        var comparisons: collections.DenseMapUnmanaged(static_dispatch.GeneratedCodecDerivationId, void) = .empty;
        defer comparisons.deinit(self.allocator);
        try pending.append(self.allocator, deferred.evidence[param]);
        while (pending.pop()) |evidence| switch (evidence.resolution) {
            .constraint => |constraint| {
                const read = self.forwardedConstraint(position, deferred, constraint.index) orelse continue;
                const scope = self.alias_scopes.get(read.position);
                const below = scope.deferred_dicts orelse continue;
                const slot = std.mem.findScalar(u32, scope.params, read.param) orelse invariant("evidence named a dictionary parameter its alias scope does not have");
                if (below.composed[slot] == null) try demands.append(self.allocator, read);
            },
            .direct => |node_id| {
                const node = table.evidenceNode(table.evidenceSource(node_id));
                switch (node.target.kind) {
                    .procedure => {},
                    .local_proc, .callable_binding, .structural => continue,
                }
                switch (node.instantiation) {
                    .monomorphic, .callable => {},
                    .alias, .derived_from_callable => continue,
                }
                const nested = switch (node.nested) {
                    .resolved => table.nestedEvidence(node),
                    .from_callable, .through_alias => continue,
                    .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                };
                const target = self.program.worker(try self.methodTargetWorker(node.target)).*;
                for (target.dictionary_params) |param_index| {
                    if (param_index >= nested.len) invariant("a call's evidence does not cover its target's dictionaries");
                    try pending.append(self.allocator, nested[param_index]);
                }
            },
            // A codec reads its forwarded calls' dictionaries where its
            // contract is composed. A comparison reads those its components'
            // methods take.
            .structural => |structural| {
                const root = structural.generated_codec_derivation orelse continue;
                if (overrideSlot(structural.derivation.kind()) == null) continue;
                if ((try comparisons.getOrPut(self.allocator, root)).found_existing) continue;
                var nested_comparisons: std.ArrayList(static_dispatch.GeneratedCodecDerivationId) = .empty;
                defer nested_comparisons.deinit(self.allocator);
                try nested_comparisons.append(self.allocator, root);
                while (nested_comparisons.pop()) |id| {
                    for (table.generated_codec_derivations.items()[@backingInt(id)].callsSlice(table)) |call| switch (call.resolution) {
                        .callable => |node| try pending.append(self.allocator, .{ .dispatcher_ty = call.dispatcher_ty, .resolution = .{ .direct = node } }),
                        .structural => |inner| if (!(try comparisons.getOrPut(self.allocator, inner)).found_existing) try nested_comparisons.append(self.allocator, inner),
                        .pending, .forwarded, .checked_error => {},
                    };
                }
            },
            .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
        };
    }

    /// The frame dictionary that evidence `index`, read in the scope holding
    /// the edge of the frame at `position`, whose dictionaries are
    /// `deferred`, names: a frame below the edge, or null for a scope of the
    /// worker's own.
    fn forwardedConstraint(self: *const Builder, position: usize, deferred: DeferredDictionaries, index: static_dispatch.EvidenceChainIndex) ?FrameParam {
        const below = self.alias_scopes.below(position);
        if (deferred.foreign_scopes) |first| {
            if (index.depth >= below - first) invariant("a literal chain read evidence of a scope it never entered");
        } else if (index.depth >= below) return null;
        return .{ .position = self.alias_scopes.ancestor(self.alias_scopes.holderOf(position).?, index.depth), .param = index.index };
    }

    /// Compose dictionary `slot` (parameter `param`) of the literal chain
    /// frame at `position`, in the scope that holds the frame's edge.
    fn composeFrameDictionary(self: *Builder, position: usize, param: u32, slot: usize) Allocator.Error!Word {
        const deferred = self.alias_scopes.get(position).deferred_dicts.?;
        if (deferred.declaring) |declaring| if (self.frameDeclaration(deferred.composed) == null) {
            return try self.frameDeclarationDictionary(position, declaring, deferred, slot);
        };
        const saved_module = self.module;
        const saved_view = self.view;
        const saved_env = self.env;
        const saved_foreign = self.foreign_scopes;
        const saved_scopes = self.alias_scopes.viewBelow(position);
        defer {
            self.module = saved_module;
            self.view = saved_view;
            self.env = saved_env;
            self.foreign_scopes = saved_foreign;
            self.alias_scopes.restoreView(saved_scopes);
        }
        self.module = deferred.module;
        self.view = deferred.view;
        self.env = deferred.env;
        self.foreign_scopes = deferred.foreign_scopes;
        const dictionary = if (param < deferred.evidence.len)
            try self.paramDictionary(deferred.evidence, param, deferred.context)
        else if (deferred.covered)
            invariant("an alias's evidence does not cover the parameter a chain read")
        else
            try self.derivedParamDictionary(param, deferred.context);
        deferred.composed[slot] = dictionary;
        return dictionary;
    }

    /// Only a local procedure reading its declaration's runtime table needs
    /// the complete instance. Converting a literal's dictionary does not.
    fn materializeDeclarationTypes(self: *Builder, declaration: *Declaration) Allocator.Error!void {
        if (declaration.bound_ready) return;
        const frame = switch (declaration.source) {
            .frame => |frame| frame,
            .call, .local_use, .restored, .forwarded => invariant("a non-frame declaration has unmaterialized types"),
        };
        const deferred = self.alias_scopes.get(frame.position).deferred_dicts.?;
        declaration.bound = blk: {
            const saved_module = self.module;
            const saved_view = self.view;
            const saved_env = self.env;
            defer {
                self.module = saved_module;
                self.view = saved_view;
                self.env = saved_env;
            }
            self.module = deferred.module;
            self.view = self.program.module(self.module);
            self.env = deferred.env;
            const callable = switch (deferred.callable) {
                .none => null,
                .function => |ty| try self.convert(ty),
                .value => |ty| try self.program.store.intern(.{ .function = .{ .args = &.{}, .ret = try self.convert(ty), .effectful = false } }),
            };
            const owned = try self.boundTypesAt(declaration.worker, deferred.substitution, &.{}, callable);
            defer self.allocator.free(owned);
            break :blk try self.program.arena.allocator().dupe(TypeId, owned);
        };
        declaration.bound_ready = true;
    }

    /// Dictionary `slot` of the literal chain frame at `position`, a call
    /// instance of template worker `declaring`, built in the frame's
    /// declaration context.
    fn frameDeclarationDictionary(self: *Builder, position: usize, declaring: WorkerId, deferred: DeferredDictionaries, slot: usize) Allocator.Error!Word {
        const dicts = try self.allocator.dupe(?Word, deferred.composed);
        defer self.allocator.free(dicts);
        const building = try self.allocator.alloc(bool, dicts.len);
        defer self.allocator.free(building);
        @memset(building, false);
        var declaration: Declaration = .{
            .serial = self.nextDeclarationSerial(),
            .worker = declaring,
            .bound = deferred.context.env.bound,
            .bound_ready = false,
            .words = null,
            .dicts = dicts,
            .building = building,
            .source = .{ .frame = .{ .position = position, .composed = deferred.composed.ptr } },
            .outer = self.declaration,
        };
        return try self.declarationDictionary(&declaration, slot);
    }

    /// The dictionary in scope for checked evidence parameter `index`.
    /// Depth 0 is the innermost scope: an entered scheme alias's, then the
    /// worker's own.
    pub fn scopeDictionary(self: *Builder, index: static_dispatch.EvidenceChainIndex) Allocator.Error!Word {
        if (self.enteredScope(index.depth)) |position| return try self.frameDictionary(position, index.index);
        const depth = index.depth - self.alias_scopes.count();
        const scopes = self.currentWorker().dict_scopes;
        if (depth >= scopes.len) invariant("evidence named a generalized scope outside its worker's scopes");
        var offset: usize = 0;
        for (scopes[0..depth]) |scope| offset += scope.len;
        for (scopes[depth], 0..) |param_index, position| {
            if (param_index == index.index) return try self.dictInputWord(offset + position);
        }
        const worker = self.currentWorker().*;
        const named = self.workerName(self.worker_id);
        const evidence_params = if (worker.key == .template) self.templateEvidenceParams(self.worker_id) else &.{};
        var listing: [2048]u8 = undefined;
        var written: usize = 0;
        for (evidence_params, 0..) |param, position| {
            const text = std.fmt.bufPrint(listing[written..], " [{d}] {s}", .{ position, self.view.nameStore().methodNameText(param.method) }) catch break;
            written += text.len;
        }
        invariantFmt("evidence named dictionary parameter {d} at depth {d}, which worker {s} (scope depth {d} of {d}, {d} dictionaries, {d} sealed; evidence params:{s}) does not have", .{
            index.index,
            index.depth,
            named,
            depth,
            scopes.len,
            scopes[depth].len,
            worker.checked_scheme_count - worker.checked_slots.len,
            listing[0..written],
        });
    }

    pub fn siteSubstitution(self: *Builder, site: ExprId) []const checked.CheckedTypeId {
        // A destructuring scheme alias's lookup lowered at a use of a name it
        // binds is instantiated at that use (`destructured_use`), when the
        // lookup instantiates a scheme at all.
        if (self.destructured_use) |destructured| {
            if (destructured.module == self.module and destructured.lookup == site) {
                if (self.view.view.static_dispatch_plans.destructuredUseSubstitution(destructured.use)) |subst| return subst;
            }
        }
        return self.view.view.static_dispatch_plans.siteSubstitution(site) orelse &.{};
    }

    /// The lookup of the destructuring scheme alias that binds the name a
    /// use `expr` reads, when `expr` is such a use.
    fn destructuredLookup(self: *Builder, expr: ExprId) ?ExprId {
        if (self.view.view.static_dispatch_plans.destructuredUseFormals(expr) == null) return null;
        const ref_id = self.view.view.resolved_value_refs.lookupIdByExpr(expr) orelse invariant("a destructured use has no resolved reference");
        const binder = switch (self.view.view.resolved_value_refs.ref(ref_id)) {
            .pattern_binder, .local_value => |binding| binding.binder,
            .local_param, .local_mutable_version, .local_proc, .selected_hoisted_const, .top_level_const, .imported_const, .top_level_proc, .imported_proc, .hosted_proc, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc, .promoted_top_level_proc => invariant("a destructured use reads no local binder"),
        };
        const statement = self.bodies().index().destructuredAliasDecl(binder) orelse invariant("a destructured use's name is bound by no destructuring scheme alias");
        return switch (self.bodies().statement(statement).data) {
            .decl => |decl| decl.expr,
            .promoted_proc, .var_, .var_uninitialized, .reassign, .crash, .dbg, .expr, .expect, .for_, .while_, .infinite_loop, .breakable_loop, .break_, .return_, .rejected_method_decl, .import_, .alias_decl, .where_alias_decl, .nominal_decl, .type_anno, .type_var_alias, .runtime_error => invariant("a destructured alias binder's declaration is not a declaration"),
        };
    }

    /// The checked literal arguments of edge `edge` of this body's module,
    /// a destructuring scheme alias's lookup's being its use's.
    fn edgeArgs(self: *const Builder, edge: checked.LiteralEdge) []const checked.LiteralArgSource {
        const mapped: checked.LiteralEdge = switch (edge) {
            .use => |expr| self.useEdge(expr),
            .literal, .node, .pattern_base, .requirement, .canonical, .omission => edge,
        };
        return self.view.view.checked_procedure_templates.literalEdgeArgs(mapped);
    }

    /// Redirect an immediately returned call or constructor from its fresh
    /// dynamic frame local into the caller's result storage. Nothing has
    /// read the fresh local yet. Boxy calls supply separate result storage;
    /// forwarding that destination cannot overlap a constructor's operands.
    /// ARC sees the rewritten producer and assigns ownership normally.
    pub fn retargetLastProducer(self: *Builder, value: LocalId, result: LocalId) Allocator.Error!bool {
        const last = self.last_stmt orelse return false;
        const dyn = self.store.localDyn(value) orelse return false;
        if (dyn.storage != .frame) return false;
        var stmt = self.store.getCFStmt(last);
        switch (stmt) {
            .assign_call => |*call| {
                if (call.target != value or call.next != self.hole.?) return false;
                call.target = result;
            },
            .dyn => |*op| {
                if (op.target != value or op.next != self.hole.?) return false;
                switch (self.store.stmtRow(op.data)) {
                    .call_erased => {},
                    .record, .tag => {
                        // Adaptation to a different result representation
                        // must remain an explicit operation.
                        if (dyn.desc != self.store.localDyn(result).?.desc) return false;
                    },
                    .frame_alloc, .erased_slot, .table_entry, .copy, .field_addr, .count_field, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .record_update, .list, .box, .eq, .hash, .inspect, .closure, .view, .adapt => return false,
                }
                op.target = result;
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => return false,
        }
        try self.store.replaceCFStmt(last, stmt, self.store.stmtOrigin(last));
        const index = std.mem.findScalarLast(LocalId, self.frame_locals.items, value) orelse unreachable; // addLocal records every local a statement targets
        _ = self.frame_locals.orderedRemove(index);
        return true;
    }

    /// A direct call of `callee` with the hidden arguments `hidden`, whose
    /// result the callee writes at its own result type at this
    /// instantiation, `ret`; the call's own type `result_ty` may widen a
    /// sealed row of it, which the result is converted to (design.md
    /// "Sealed Result Rows").
    pub fn finishCall(self: *Builder, callee: WorkerId, hidden_words: []const Word, bound: []const TypeId, arg_types: []const TypeId, ret: TypeId, result_ty: TypeId) Allocator.Error!void {
        const explicit = try self.popValues(@intCast(arg_types.len));
        defer self.allocator.free(explicit);
        const hand_on = self.hand_on_armed;
        self.hand_on_armed = false;
        const step_slot = self.step_slot_armed;
        self.step_slot_armed = false;
        // Checking identifies compiler-provided operations explicitly. Emit
        // that operation at its checked instantiation, using the same path
        // as the wrapper's own body, rather than calling the wrapper.
        const worker = self.program.worker(callee).*;
        if (worker.key == .template) {
            const key = worker.key.template;
            const owner = self.program.module(key.module);
            const template = owner.view.checked_procedure_templates.templates.items()[@backingInt(key.template)];
            if (template.provided_low_level) |op| {
                // The wrapper's body drops its type-only operands, so this
                // path does too.
                const runtime_count = explicit.len - op.typeOnlyOperands();
                try self.emitLowLevelCall(op, explicit[0..runtime_count], ret, arg_types[0..runtime_count], arg_types[runtime_count..]);
                const value = self.popValue();
                return try self.pushValue(try self.adaptValue(value, ret, result_ty));
            }
        }
        // A `List` template called at a fixed-size integer item type calls
        // its integer list worker for that type, whose inputs are the
        // generic worker's.
        const direct = try self.program.directCallTarget(callee, bound);
        // A top-level procedure's call in result position hands this body's
        // unconsumed reuse allocation to the variant receiving it.
        var target_worker = direct;
        // A call producing a loop's iterable that is its iterator receives
        // the loop's step slot instead.
        const reuse = if (step_slot) try self.handOnStepSlot(&target_worker, ret, hidden_words) else try self.handOnReuse(hand_on, &target_worker, ret, hidden_words);
        // The callee's one hidden argument: its type table at the hidden
        // words.
        const call_args = try self.callArgs(explicit, target_worker, hidden_words);
        defer self.allocator.free(call_args);
        const args = if (reuse) |local| try std.mem.concat(self.allocator, LocalId, &.{ call_args, &.{local} }) else try self.allocator.dupe(LocalId, call_args);
        defer self.allocator.free(args);
        const target = try self.localOf(ret, .frame);
        try self.emitWorkerCall(target, target_worker, 0, arg_types, args);
        try self.pushValue(try self.adaptValue(target, ret, result_ty));
    }

    /// A debug rendering of `ty`, for invariant messages.
    fn debugTypeText(self: *Builder, ty: TypeId, writer: *std.Io.Writer, depth: u32) std.Io.Writer.Error!void {
        const store = &self.program.store;
        if (depth > 6) return try writer.writeAll("...");
        switch (store.get(ty)) {
            .primitive => |primitive| try writer.print("{s}", .{@tagName(primitive)}),
            .empty_record => try writer.writeAll("{}"),
            .variable => |index| try writer.print("var{d}", .{index}),
            .list => |elem| {
                try writer.writeAll("List(");
                try self.debugTypeText(elem, writer, depth + 1);
                try writer.writeAll(")");
            },
            .box => |payload| {
                try writer.writeAll("box(");
                try self.debugTypeText(payload, writer, depth + 1);
                try writer.writeAll(")");
            },
            .tuple => |items| {
                try writer.writeAll("(");
                for (store.span(items), 0..) |item, index| {
                    if (index != 0) try writer.writeAll(", ");
                    try self.debugTypeText(item, writer, depth + 1);
                }
                try writer.writeAll(")");
            },
            .record => |record| {
                try writer.writeAll("{");
                for (store.fieldSpan(record.fields), 0..) |field, index| {
                    if (index != 0) try writer.writeAll(", ");
                    try writer.print("{s}#{s}: ", .{ store.nameText(field.name), @tagName(field.kind) });
                    try self.debugTypeText(field.ty, writer, depth + 1);
                }
                if (record.ext.get()) |ext| {
                    try writer.writeAll(" | ");
                    try self.debugTypeText(ext, writer, depth + 1);
                }
                try writer.writeAll("}");
            },
            .tag_union => |tag_union| {
                try writer.writeAll("[");
                for (store.tagSpan(tag_union.tags), 0..) |tag, index| {
                    if (index != 0) try writer.writeAll(", ");
                    try writer.print("{s}(", .{store.nameText(tag.name)});
                    for (store.span(tag.payloads), 0..) |payload, payload_index| {
                        if (payload_index != 0) try writer.writeAll(", ");
                        try self.debugTypeText(payload, writer, depth + 1);
                    }
                    try writer.writeAll(")");
                }
                if (tag_union.ext) |ext| {
                    try writer.writeAll(" | ");
                    try self.debugTypeText(ext, writer, depth + 1);
                }
                try writer.writeAll("]");
            },
            .nominal => |nominal| {
                try writer.print("{s}#{d}.{?d}{s}{s}(", .{ store.nameText(nominal.name), @backingInt(nominal.decl.module), if (nominal.decl.decl.get()) |decl| @backingInt(decl) else null, if (nominal.is_opaque) "!" else "", if (nominal.has_backing) "" else "?" });
                for (store.nominalArgs(nominal), 0..) |arg, index| {
                    if (index != 0) try writer.writeAll(", ");
                    try self.debugTypeText(arg, writer, depth + 1);
                }
                try writer.writeAll(")");
            },
            .function => |function| {
                try writer.writeAll("(");
                for (store.span(function.args), 0..) |arg, index| {
                    if (index != 0) try writer.writeAll(", ");
                    try self.debugTypeText(arg, writer, depth + 1);
                }
                try writer.writeAll(" -> ");
                try self.debugTypeText(function.ret, writer, depth + 1);
                try writer.writeAll(")");
            },
        }
    }

    pub fn dispatchPlan(self: *const Builder, id: static_dispatch.StaticDispatchPlanId) static_dispatch.StaticDispatchCallPlan {
        return self.view.view.static_dispatch_plans.plans.items()[@backingInt(id)];
    }

    pub fn lowerDispatch(self: *Builder, expr_id: ExprId, plan_id: static_dispatch.StaticDispatchPlanId) Allocator.Error!void {
        try self.lowerDispatchAt(plan_id, try self.exprType(expr_id), expr_id);
    }

    /// The equality test of a custom literal pattern: its `is_eq` dispatch
    /// on the value the pattern matches and the pattern's literal converted
    /// at its type (`checked_bodies.LiteralPatternGuard`).
    fn lowerLiteralPatternGuard(self: *Builder, pattern: PatternId) Allocator.Error!void {
        const guard = self.bodies().literalPatternGuard(pattern) orelse invariant("a literal guard was asked of a pattern compared directly");
        self.region = self.nodeRegion(@backingInt(pattern));
        try self.lowerDispatchAt(guard.equality_plan orelse invariant("a custom literal pattern had no checked equality plan"), try self.convert(guard.equality_ty), null);
    }

    /// The value of a custom literal pattern's guard operand where no
    /// execution reaches it: a value of the pattern's type.
    fn literalPatternDeadValue(self: *Builder, pattern: PatternId) Allocator.Error!LocalId {
        if (try self.program.hasError(self.module, self.bodies().patternType(pattern))) return try self.closedLocal(.zst);
        return try self.localOf(try self.patternType(pattern), .frame);
    }

    /// Push a dispatch operand: a checked expression, a value the checker
    /// generated for a literal conversion, or an operand of a custom
    /// literal pattern's equality.
    pub fn pushOperand(self: *Builder, operand: static_dispatch.StaticDispatchOperand, ty: TypeId) Allocator.Error!void {
        switch (operand) {
            .checked_expr => |expr| try self.push(.{ .own_expr = expr }),
            .generated_numeral => |literal| try self.push(.{ .numeral_arg = .{ .literal = literal, .ty = ty } }),
            .generated_quote => |node| try self.push(.{ .push_value_quote = node }),
            .generated_interpolation_segments => |expr| try self.push(.{ .segments_arg = .{ .expr = expr, .ty = ty } }),
            .literal_pattern_value => |pattern| try self.push(.{ .literal_pattern_value = pattern }),
            .literal_pattern_conversion => |pattern| try self.push(.{ .literal_pattern_conversion = pattern }),
        }
    }

    /// The type of a structural equality's operand.
    fn operandType(self: *Builder, operand: static_dispatch.StaticDispatchOperand) Allocator.Error!TypeId {
        return switch (operand) {
            .checked_expr => |expr| try self.exprType(expr),
            .literal_pattern_value, .literal_pattern_conversion => |pattern| try self.patternType(pattern),
            .generated_interpolation_segments, .generated_numeral, .generated_quote => invariant("structural equality operand is not an expression"),
        };
    }

    pub fn operandTypes(self: *Builder, call_plan: static_dispatch.StaticDispatchCallPlan) Allocator.Error![]const TypeId {
        return switch (self.program.store.get(try self.dispatchCallable(call_plan.resolution, call_plan.callable_ty))) {
            .function => |function| self.program.store.span(function.args),
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a dispatch's callable type is not a function type"),
        };
    }

    /// Lower the dispatch `plan_id`, whose value is of `result_ty`. `expr` is
    /// the call expression it is, if any: one producing a loop's iterable
    /// that is itself its iterator receives the loop's step slot
    /// (`step_slot_exprs`), and one a match switches on directly gives its
    /// callee's own result (`callResultType`).
    pub fn lowerDispatchAt(self: *Builder, plan_id: static_dispatch.StaticDispatchPlanId, result_ty: TypeId, expr: ?ExprId) Allocator.Error!void {
        const step_slot = if (expr) |call| self.step_slot_exprs.contains(call) else false;
        const table = self.view.view.static_dispatch_plans;
        const call_plan = self.dispatchPlan(plan_id);
        const operands = call_plan.argsSlice(table);
        const operand_types = try self.allocator.dupe(TypeId, try self.operandTypes(call_plan));
        defer self.allocator.free(operand_types);
        if (operand_types.len != operands.len) invariant("a dispatch's operand count differs from its callable type");
        switch (call_plan.resolution) {
            .direct_closed, .direct_parametric => |direct| {
                const node_id = table.evidenceSource(direct.evidence);
                const node = table.evidenceNode(node_id);
                if (node.target.kind == .local_proc) {
                    // A method declared in a function body is a call of
                    // its local procedure's function value.
                    const fn_ty = try self.dispatchCallable(call_plan.resolution, call_plan.callable_ty);
                    const value = try self.localMethodValue(node_id, fn_ty);
                    switch (call_plan.result_mode) {
                        .value, .parser_for, .encoder_for, .hash, .map, .map_effectful => {},
                        .equality => |equality| if (equality.negated) {
                            try self.push(.{ .finish_low_level = .{ .op = .bool_not, .arg_count = 1, .result = result_ty } });
                        },
                    }
                    try self.push(.{ .finish_erased_call = .{ .fn_ty = fn_ty, .arg_count = @intCast(operands.len), .result = if (call_plan.result_mode == .equality) try self.program.store.primitive(.bool) else result_ty } });
                    var index = operands.len;
                    while (index > 0) {
                        index -= 1;
                        try self.pushOperand(operands[index], operand_types[index]);
                    }
                    try self.pushValue(value);
                    return;
                }
                if (node.target.kind == .callable_binding) {
                    // A method bound to a computed callable is a call of
                    // the function value its root evaluated.
                    const fn_ty = try self.dispatchCallable(call_plan.resolution, call_plan.callable_ty);
                    switch (call_plan.result_mode) {
                        .value, .parser_for, .encoder_for, .hash, .map, .map_effectful => {},
                        .equality => |equality| if (equality.negated) {
                            try self.push(.{ .finish_low_level = .{ .op = .bool_not, .arg_count = 1, .result = result_ty } });
                        },
                    }
                    try self.push(.{ .finish_erased_call = .{ .fn_ty = fn_ty, .arg_count = @intCast(operands.len), .result = if (call_plan.result_mode == .equality) try self.program.store.primitive(.bool) else result_ty } });
                    var index = operands.len;
                    while (index > 0) {
                        index -= 1;
                        try self.pushOperand(operands[index], operand_types[index]);
                    }
                    const binding = self.program.callableEvalBinding(node.target.kind.callable_binding);
                    try self.push(.{ .restore_callable_eval = .{ .module = binding.module, .template = binding.template, .ty = fn_ty, .read = .{ .dispatch = node_id } } });
                    return;
                }
                const callee = try self.methodTargetWorker(node.target);
                const call_fn = try self.dispatchCallable(call_plan.resolution, call_plan.callable_ty);
                const instance = switch (node.instantiation) {
                    // Reached through a procedure alias, the target takes the
                    // instantiation the call's callable type gives it.
                    .alias => try self.aliasTargetInstance(node, callee, .{ .node = node_id }),
                    .monomorphic, .callable, .derived_from_callable => blk: {
                        const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                        break :blk switch (node.nested) {
                            .resolved => try self.callInstanceAt(callee, subst, table.nestedEvidence(node), call_fn, .{ .node = node_id }),
                            .from_callable => try self.callableDerivedInstance(callee, subst, call_fn),
                            .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                            .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
                        };
                    },
                };
                switch (call_plan.result_mode) {
                    // A codec method is an ordinary call of its target.
                    .value, .parser_for, .encoder_for, .hash, .map, .map_effectful => {},
                    .equality => |equality| if (equality.negated) {
                        try self.push(.{ .finish_low_level = .{ .op = .bool_not, .arg_count = 1, .result = result_ty } });
                    },
                }
                try self.push(.{ .finish_call = .{ .callee = callee, .hidden = instance.hidden, .bound = instance.bound, .arg_types = try self.program.arena.allocator().dupe(TypeId, operand_types), .ret = instance.ret, .result = if (call_plan.result_mode == .equality) try self.program.store.primitive(.bool) else if (expr) |call| try self.callResultType(call, instance.ret, result_ty) else result_ty, .step_slot = step_slot } });
                var index = operands.len;
                while (index > 0) {
                    index -= 1;
                    try self.pushOperand(operands[index], operand_types[index]);
                }
            },
            .structural => |derivation| switch (derivation) {
                .hash => {
                    if (operands.len != 2) invariant("structural hashing has a value and a hasher");
                    try self.push(.{ .finish_hash = .{ .value = operand_types[0], .result = result_ty, .derivation = call_plan.generated_codec_derivation.get() } });
                    try self.pushOperand(operands[1], operand_types[1]);
                    try self.pushOperand(operands[0], operand_types[0]);
                },
                .equality => {
                    const negated = switch (call_plan.result_mode) {
                        .equality => |equality| equality.negated,
                        .value, .hash, .parser_for, .encoder_for, .map, .map_effectful => false,
                    };
                    if (operands.len != 2) invariant("structural equality has two operands");
                    switch (operands[1]) {
                        .checked_expr, .literal_pattern_value, .literal_pattern_conversion => {},
                        .generated_interpolation_segments, .generated_numeral, .generated_quote => invariant("structural equality operand is not an expression"),
                    }
                    try self.push(.{ .finish_eq = .{ .negated = negated, .operand = try self.operandType(operands[0]), .derivation = call_plan.generated_codec_derivation.get() } });
                    try self.pushOperand(operands[1], operand_types[1]);
                    try self.pushOperand(operands[0], operand_types[0]);
                },
                .parser, .encoder => try Codec.dispatch(self, call_plan, operands, operand_types, result_ty),
                .map, .map_effectful => |plan| {
                    // A derived map is a call of its dictionary.
                    const fn_ty = try self.convert(call_plan.callable_ty);
                    const dict = try self.structuralMapDictionary(plan, derivation == .map_effectful, fn_ty);
                    try self.push(.{ .finish_erased_call = .{ .fn_ty = fn_ty, .arg_count = @intCast(operands.len), .result = result_ty } });
                    var index = operands.len;
                    while (index > 0) {
                        index -= 1;
                        try self.pushOperand(operands[index], operand_types[index]);
                    }
                    try self.pushValue(try self.materialize(dict));
                },
            },
            .evidence_dependent => |dependent| {
                // A requirement on a sealed scheme variable is no
                // dictionary parameter (design.md "Sealed Result Rows"): its
                // dictionary is resolved from the variable's sealed type,
                // as a callable-derived requirement's is.
                const dict = try self.materialize((try self.scopeDictionaryIfAny(dependent.index)) orelse try self.sealedScopeDictionary(dependent.index));
                // The dictionary's method is called at the interface its
                // scope's requirement names; its result is read at the
                // dispatch's type.
                const fn_ty = try self.scopeInterface(dependent.index);
                switch (call_plan.result_mode) {
                    // A codec method is an ordinary call of its target.
                    .value, .parser_for, .encoder_for, .hash, .map, .map_effectful => {},
                    .equality => |equality| if (equality.negated) {
                        try self.push(.{ .finish_low_level = .{ .op = .bool_not, .arg_count = 1, .result = result_ty } });
                    },
                }
                const call_result = switch (self.program.store.get(try self.convert(call_plan.callable_ty))) {
                    .function => |function| function.ret,
                    .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a dispatch's callable type is not a function type"),
                };
                try self.push(.{ .finish_erased_call = .{ .fn_ty = fn_ty, .arg_count = @intCast(operands.len), .result = call_result } });
                var index = operands.len;
                while (index > 0) {
                    index -= 1;
                    try self.pushOperand(operands[index], operand_types[index]);
                }
                try self.pushValue(dict);
            },
            // A dispatch that cannot run evaluates its operands, each for its
            // effects, then crashes.
            .checked_error, .@"unreachable" => {
                try self.push(.{ .dispatch_crash = .{
                    .kind = if (call_plan.resolution == .checked_error) .checked_error else .unreachable_value,
                    .result = result_ty,
                } });
                var index = operands.len;
                while (index > 0) {
                    index -= 1;
                    try self.push(.discard);
                    try self.pushOperand(operands[index], operand_types[index]);
                }
            },
            .direct_pending => invariant("a checked module holds a pending dispatch resolution"),
        }
    }

    /// Emit a low-level operation. An operation over values of open types
    /// is a list operation, which takes the element descriptor of its list
    /// as a trailing argument (`LowLevelExtra.dyn_elem_desc`), or a box
    /// operation, which lowers to the dynamic box statements.
    pub fn finishLowLevel(self: *Builder, op: LIR.LowLevel, arg_count: u32, result_ty: TypeId, arg_types: []const TypeId, type_only_types: []const TypeId) Allocator.Error!void {
        const args = try self.popValues(arg_count);
        defer self.allocator.free(args);
        try self.emitLowLevelCall(op, args, result_ty, arg_types, type_only_types);
    }

    /// `type_only_types` are the types of `op`'s type-only operands
    /// (`LowLevel.typeOnlyOperands`), which `args` leaves out.
    fn emitLowLevelCall(self: *Builder, op: LIR.LowLevel, args: []const LocalId, result_ty: TypeId, arg_types: []const TypeId, type_only_types: []const TypeId) Allocator.Error!void {
        const store = &self.program.store;
        var open = !store.isClosed(result_ty);
        for (arg_types) |arg_ty| open = open or !store.isClosed(arg_ty);
        if (op == .list_map_can_reuse) {
            if (arg_types.len != 1 or type_only_types.len != 1) invariant("list_map_can_reuse takes a list and a type-only output list");
            return try self.pushValue(try self.listMapCanReuse(args, arg_types[0], type_only_types[0], result_ty));
        }
        if (op == .list_prefetched) {
            // The result is the list itself, so it is the argument; the
            // hint is a separate statement that borrows it.
            if (args.len != 2) invariant("list_prefetched reached Boxy lowering with the wrong arity");
            const hint = try self.closedLocal(.zst);
            if (open) {
                const elem = switch (store.get(arg_types[0])) {
                    .list => |elem| elem,
                    .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("list_prefetched's first operand is not a List"),
                };
                try self.emitLinear(.{ .assign_low_level = .{
                    .target = hint,
                    .op = .list_prefetch,
                    .rc_effect = try self.store.addRcEffect(LIR.LowLevel.list_prefetch.rcEffect()),
                    .extra = try self.store.addStmtRow(LIR.LowLevelExtra, .{ .dyn_elem_desc = true }),
                    .args = try self.store.addLocalSpan(&.{ args[0], args[1], try self.descOf(elem) }),
                    .next = undefined,
                } });
            } else {
                try self.emitLowLevel(hint, .list_prefetch, args);
            }
            return try self.pushValue(args[0]);
        }
        if (op == .crash) {
            // A crash ends its block; the result stands for the value no
            // execution reaches.
            try self.emitTerminal(.{ .crash = .{ .msg = .{ .local = args[0] } } });
            return try self.pushValue(try self.localOf(result_ty, .frame));
        }
        // `Box(function)` is the function's erased callable: boxing or
        // unboxing one is the callable itself.
        switch (op) {
            .dec_mul_saturated => {},
            .box_box => if (store.get(result_ty) == .box and store.get(store.get(result_ty).box) == .function) return try self.pushValue(args[0]),
            .box_unbox, .box_unbox_borrowed => if (store.get(result_ty) == .function) return try self.pushValue(args[0]),
            .str_is_eq, .str_static_small_word_caseless_eq, .str_concat, .str_append, .str_contains, .str_trim, .str_trim_start, .str_trim_end, .str_caseless_ascii_equals, .str_with_ascii_lowercased, .str_with_ascii_uppercased, .str_starts_with, .str_ends_with, .str_repeat, .str_drop_prefix, .str_drop_prefix_caseless_ascii, .str_drop_suffix, .str_split_first, .str_split_last, .str_count_utf8_bytes, .str_get_utf8_byte_unsafe, .str_substring_unsafe, .str_with_capacity, .str_reserve, .str_release_excess_capacity, .str_to_utf8, .str_from_utf8_lossy, .str_from_utf8_validated, .str_from_utf16_le_short, .str_from_utf16_be_short, .str_from_utf32_le_short, .str_from_utf32_be_short, .str_from_utf8, .str_split_on, .str_join_with, .str_from_parts, .str_from_parts_borrowed, .str_inspect, .u8_to_str, .i8_to_str, .u16_to_str, .i16_to_str, .u32_to_str, .i32_to_str, .u64_to_str, .i64_to_str, .u128_to_str, .i128_to_str, .dec_to_str, .f32_to_str, .f64_to_str, .list_len, .list_capacity, .list_get_unsafe, .list_prefetched, .list_prefetch, .list_append_unsafe, .list_concat, .list_append_range_within, .list_copy_range_within, .list_append_range_within_unsafe, .list_append_sublist, .list_append_le_bytes, .list_append_le_bytes_unsafe, .list_slack_unique, .list_owned_unique, .list_set_in_place_unsafe, .list_with_capacity, .list_drop_at, .list_sublist, .list_sublist_borrowed, .list_set, .list_replace_unsafe, .list_swap, .list_prepend, .list_reverse, .list_reserve, .list_reserve_for_append, .list_release_excess_capacity, .list_clear, .list_map_prepare_reuse, .list_map_can_reuse, .list_map_cast_unsafe, .list_map_extract_unsafe, .list_move_out_unsafe, .list_map_write_unsafe, .list_set_len_unsafe, .list_item_size_at_most, .bool_not, .bool_likely, .dict_pseudo_seed, .hasher_finish, .hasher_write_bool, .hasher_write_u8, .hasher_write_u16, .hasher_write_u32, .hasher_write_u64, .hasher_write_u128, .hasher_write_i8, .hasher_write_i16, .hasher_write_i32, .hasher_write_i64, .hasher_write_i128, .hasher_write_f32, .hasher_write_f64, .hasher_write_dec, .hasher_write_bytes, .hasher_write_str, .crypto_sha256_hash_bytes, .crypto_sha256_hasher_empty, .crypto_sha256_hasher_write, .crypto_sha256_hasher_finish, .crypto_blake3_hash_bytes, .crypto_blake3_hasher_empty, .crypto_blake3_hasher_write, .crypto_blake3_hasher_finish, .crypto_digest_is_eq, .num_is_eq, .num_is_gt, .num_is_gte, .num_is_lt, .num_is_lte, .num_negate, .num_abs, .num_abs_diff, .num_plus, .num_minus, .num_times, .num_int_add_wrap, .num_int_add_crash_on_overflow, .num_int_add_overflows, .num_int_add_proven_cannot_overflow, .num_int_sub_wrap, .num_int_sub_crash_on_overflow, .num_int_sub_overflows, .num_int_sub_proven_cannot_overflow, .num_int_mul_wrap, .num_int_mul_crash_on_overflow, .num_int_mul_overflows, .num_int_mul_proven_cannot_overflow, .u128_mul_high, .num_float_add, .num_float_sub, .num_float_mul, .dec_mul, .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked, .num_rem_by, .num_rem_by_checked, .num_mod_by, .num_mod_by_checked, .num_negate_checked, .num_abs_checked, .num_pow, .num_atan2, .num_sqrt, .num_sin, .num_cos, .num_tan, .num_asin, .num_acos, .num_atan, .num_floor, .num_ceiling, .f32_to_bits, .f32_from_bits, .f64_to_bits, .f64_from_bits, .num_shift_left_by, .num_shift_right_by, .num_shift_right_zf_by, .num_bitwise_and, .num_bitwise_or, .num_bitwise_xor, .num_bitwise_not, .num_count_one_bits, .num_count_leading_zero_bits, .num_count_trailing_zero_bits, .num_from_le_bytes_unchecked, .simd_load_16_unchecked, .simd_store_16_unchecked, .simd_append_16, .simd_splat, .simd_get_lane_unchecked, .simd_with_lane_unchecked, .simd_to_u128_bits, .simd_from_u128_bits, .simd_add_wrap, .simd_sub_wrap, .simd_add_sat, .simd_sub_sat, .simd_neg_wrap, .simd_abs_wrap, .simd_min, .simd_max, .simd_abs_diff, .simd_avg_rounded, .simd_mul_wrap, .simd_mul_high, .simd_mul_q15_sat, .simd_mul_wide_lo, .simd_mul_wide_hi, .simd_dot_pairs, .simd_dot_pairs_sat, .simd_sad, .simd_and, .simd_or, .simd_xor, .simd_not, .simd_bit_select, .simd_eq_lanes, .simd_gt_lanes, .simd_gte_lanes, .simd_bitmask, .simd_shl_wrap, .simd_shr_wrap, .simd_shr_zf_wrap, .simd_shr_rounded, .simd_interleave_lo, .simd_interleave_hi, .simd_even_lanes, .simd_odd_lanes, .simd_reverse_lanes, .simd_table_lookup, .simd_concat_shift_bytes, .simd_widen_lo, .simd_widen_hi, .simd_pairwise_add_widen, .simd_narrow_wrap, .simd_narrow_sat, .simd_sum_lanes, .simd_sum_lanes_wrap, .simd_clmul_lo, .simd_clmul_hi, .u8_from_str, .i8_from_str, .u16_from_str, .i16_from_str, .u32_from_str, .i32_from_str, .u64_from_str, .i64_from_str, .u128_from_str, .i128_from_str, .dec_from_str, .dec_to_attos, .dec_from_attos, .f32_from_str, .f64_from_str, .u8_from_str_prefix, .u8_from_utf8_prefix, .i8_from_str_prefix, .i8_from_utf8_prefix, .u16_from_str_prefix, .u16_from_utf8_prefix, .i16_from_str_prefix, .i16_from_utf8_prefix, .u32_from_str_prefix, .u32_from_utf8_prefix, .i32_from_str_prefix, .i32_from_utf8_prefix, .u64_from_str_prefix, .u64_from_utf8_prefix, .i64_from_str_prefix, .i64_from_utf8_prefix, .u128_from_str_prefix, .u128_from_utf8_prefix, .i128_from_str_prefix, .i128_from_utf8_prefix, .dec_from_str_prefix, .dec_from_utf8_prefix, .f32_from_str_prefix, .f32_from_utf8_prefix, .f64_from_str_prefix, .f64_from_utf8_prefix, .u8_to_i8_wrap, .u8_to_i8_try, .u8_to_i16, .u8_to_i32, .u8_to_i64, .u8_to_i128, .u8_to_u16, .u8_to_u32, .u8_to_u64, .u8_to_u128, .u8_to_f32, .u8_to_f64, .u8_to_dec, .i8_to_i16, .i8_to_i32, .i8_to_i64, .i8_to_i128, .i8_to_u8_wrap, .i8_to_u8_try, .i8_to_u16_wrap, .i8_to_u16_try, .i8_to_u32_wrap, .i8_to_u32_try, .i8_to_u64_wrap, .i8_to_u64_try, .i8_to_u128_wrap, .i8_to_u128_try, .i8_to_f32, .i8_to_f64, .i8_to_dec, .u16_to_i8_wrap, .u16_to_i8_try, .u16_to_i16_wrap, .u16_to_i16_try, .u16_to_i32, .u16_to_i64, .u16_to_i128, .u16_to_u8_wrap, .u16_to_u8_try, .u16_to_u32, .u16_to_u64, .u16_to_u128, .u16_to_f32, .u16_to_f64, .u16_to_dec, .i16_to_i8_wrap, .i16_to_i8_try, .i16_to_i32, .i16_to_i64, .i16_to_i128, .i16_to_u8_wrap, .i16_to_u8_try, .i16_to_u16_wrap, .i16_to_u16_try, .i16_to_u32_wrap, .i16_to_u32_try, .i16_to_u64_wrap, .i16_to_u64_try, .i16_to_u128_wrap, .i16_to_u128_try, .i16_to_f32, .i16_to_f64, .i16_to_dec, .u32_to_i8_wrap, .u32_to_i8_try, .u32_to_i16_wrap, .u32_to_i16_try, .u32_to_i32_wrap, .u32_to_i32_try, .u32_to_i64, .u32_to_i128, .u32_to_u8_wrap, .u32_to_u8_try, .u32_to_u16_wrap, .u32_to_u16_try, .u32_to_u64, .u32_to_u128, .u32_to_f32, .u32_to_f64, .u32_to_dec, .i32_to_i8_wrap, .i32_to_i8_try, .i32_to_i16_wrap, .i32_to_i16_try, .i32_to_i64, .i32_to_i128, .i32_to_u8_wrap, .i32_to_u8_try, .i32_to_u16_wrap, .i32_to_u16_try, .i32_to_u32_wrap, .i32_to_u32_try, .i32_to_u64_wrap, .i32_to_u64_try, .i32_to_u128_wrap, .i32_to_u128_try, .i32_to_f32, .i32_to_f64, .i32_to_dec, .u64_to_i8_wrap, .u64_to_i8_try, .u64_to_i16_wrap, .u64_to_i16_try, .u64_to_i32_wrap, .u64_to_i32_try, .u64_to_i64_wrap, .u64_to_i64_try, .u64_to_i128, .u64_to_u8_wrap, .u64_to_u8_try, .u64_to_u16_wrap, .u64_to_u16_try, .u64_to_u32_wrap, .u64_to_u32_try, .u64_to_u128, .u64_to_f32, .u64_to_f64, .u64_to_dec, .i64_to_i8_wrap, .i64_to_i8_try, .i64_to_i16_wrap, .i64_to_i16_try, .i64_to_i32_wrap, .i64_to_i32_try, .i64_to_i128, .i64_to_u8_wrap, .i64_to_u8_try, .i64_to_u16_wrap, .i64_to_u16_try, .i64_to_u32_wrap, .i64_to_u32_try, .i64_to_u64_wrap, .i64_to_u64_try, .i64_to_u128_wrap, .i64_to_u128_try, .i64_to_f32, .i64_to_f64, .i64_to_dec, .u128_to_i8_wrap, .u128_to_i8_try, .u128_to_i16_wrap, .u128_to_i16_try, .u128_to_i32_wrap, .u128_to_i32_try, .u128_to_i64_wrap, .u128_to_i64_try, .u128_to_i128_wrap, .u128_to_i128_try, .u128_to_u8_wrap, .u128_to_u8_try, .u128_to_u16_wrap, .u128_to_u16_try, .u128_to_u32_wrap, .u128_to_u32_try, .u128_to_u64_wrap, .u128_to_u64_try, .u128_to_f32, .u128_to_f64, .u128_to_dec_try_unsafe, .i128_to_i8_wrap, .i128_to_i8_try, .i128_to_i16_wrap, .i128_to_i16_try, .i128_to_i32_wrap, .i128_to_i32_try, .i128_to_i64_wrap, .i128_to_i64_try, .i128_to_u8_wrap, .i128_to_u8_try, .i128_to_u16_wrap, .i128_to_u16_try, .i128_to_u32_wrap, .i128_to_u32_try, .i128_to_u64_wrap, .i128_to_u64_try, .i128_to_u128_wrap, .i128_to_u128_try, .i128_to_f32, .i128_to_f64, .i128_to_dec_try_unsafe, .f32_to_i8_trunc, .f32_to_i8_try_unsafe, .f32_to_i16_trunc, .f32_to_i16_try_unsafe, .f32_to_i32_trunc, .f32_to_i32_try_unsafe, .f32_to_i64_trunc, .f32_to_i64_try_unsafe, .f32_to_i128_trunc, .f32_to_i128_try_unsafe, .f32_to_u8_trunc, .f32_to_u8_try_unsafe, .f32_to_u16_trunc, .f32_to_u16_try_unsafe, .f32_to_u32_trunc, .f32_to_u32_try_unsafe, .f32_to_u64_trunc, .f32_to_u64_try_unsafe, .f32_to_u128_trunc, .f32_to_u128_try_unsafe, .f32_to_f64, .f64_to_i8_trunc, .f64_to_i8_try_unsafe, .f64_to_i16_trunc, .f64_to_i16_try_unsafe, .f64_to_i32_trunc, .f64_to_i32_try_unsafe, .f64_to_i64_trunc, .f64_to_i64_try_unsafe, .f64_to_i128_trunc, .f64_to_i128_try_unsafe, .f64_to_u8_trunc, .f64_to_u8_try_unsafe, .f64_to_u16_trunc, .f64_to_u16_try_unsafe, .f64_to_u32_trunc, .f64_to_u32_try_unsafe, .f64_to_u64_trunc, .f64_to_u64_try_unsafe, .f64_to_u128_trunc, .f64_to_u128_try_unsafe, .f64_to_f32_wrap, .f64_to_f32_try_unsafe, .dec_to_i8_trunc, .dec_to_i8_try_unsafe, .dec_to_i16_trunc, .dec_to_i16_try_unsafe, .dec_to_i32_trunc, .dec_to_i32_try_unsafe, .dec_to_i64_trunc, .dec_to_i64_try_unsafe, .dec_to_i128_trunc, .dec_to_u8_trunc, .dec_to_u8_try_unsafe, .dec_to_u16_trunc, .dec_to_u16_try_unsafe, .dec_to_u32_trunc, .dec_to_u32_try_unsafe, .dec_to_u64_trunc, .dec_to_u64_try_unsafe, .dec_to_u128_trunc, .dec_to_u128_try_unsafe, .dec_to_f32_wrap, .dec_to_f32_try_unsafe, .dec_to_f64, .box_prepare_update, .erased_capture_load, .erased_capture_load_borrowed, .erased_capture_take, .ptr_alloca, .box_alloc_zeroed, .ptr_store, .ptr_load, .ptr_cast, .compare, .crash => {},
        }
        if (!open) {
            const target = try self.localOf(result_ty, .frame);
            // Source arithmetic commits to its operand type's behavior.
            const committed = if (args.len != 0) CheckedArithmetic.lowerOp(op, self.store.getLocal(args[0]).layout_idx) else op;
            try self.emitLowLevel(target, committed, args);
            return try self.pushValue(target);
        }
        switch (op) {
            .dec_mul_saturated => {},
            .box_box => {
                const target = try self.localOf(result_ty, .frame);
                try self.emitDyn(target, .{ .box = .{ .desc = try self.descOf(arg_types[0]), .payload = args[0] } });
                return try self.pushValue(target);
            },
            .box_unbox, .box_unbox_borrowed => {
                const view = try self.localOf(result_ty, .view);
                try self.emitDyn(view, .{ .box_payload_addr = .{ .box = args[0], .desc = try self.descOf(result_ty) } });
                const target = try self.localOf(result_ty, .frame);
                try self.emitDyn(target, .{ .copy = .{ .src = view, .desc = try self.descOf(result_ty) } });
                return try self.pushValue(target);
            },
            .str_is_eq, .str_static_small_word_caseless_eq, .str_concat, .str_append, .str_contains, .str_trim, .str_trim_start, .str_trim_end, .str_caseless_ascii_equals, .str_with_ascii_lowercased, .str_with_ascii_uppercased, .str_starts_with, .str_ends_with, .str_repeat, .str_drop_prefix, .str_drop_prefix_caseless_ascii, .str_drop_suffix, .str_split_first, .str_split_last, .str_count_utf8_bytes, .str_get_utf8_byte_unsafe, .str_substring_unsafe, .str_with_capacity, .str_reserve, .str_release_excess_capacity, .str_to_utf8, .str_from_utf8_lossy, .str_from_utf8_validated, .str_from_utf16_le_short, .str_from_utf16_be_short, .str_from_utf32_le_short, .str_from_utf32_be_short, .str_from_utf8, .str_split_on, .str_join_with, .str_from_parts, .str_from_parts_borrowed, .str_inspect, .u8_to_str, .i8_to_str, .u16_to_str, .i16_to_str, .u32_to_str, .i32_to_str, .u64_to_str, .i64_to_str, .u128_to_str, .i128_to_str, .dec_to_str, .f32_to_str, .f64_to_str, .list_len, .list_capacity, .list_get_unsafe, .list_prefetched, .list_prefetch, .list_append_unsafe, .list_concat, .list_append_range_within, .list_copy_range_within, .list_append_range_within_unsafe, .list_append_sublist, .list_append_le_bytes, .list_append_le_bytes_unsafe, .list_slack_unique, .list_owned_unique, .list_set_in_place_unsafe, .list_with_capacity, .list_drop_at, .list_sublist, .list_sublist_borrowed, .list_set, .list_replace_unsafe, .list_swap, .list_prepend, .list_reverse, .list_reserve, .list_reserve_for_append, .list_release_excess_capacity, .list_clear, .list_map_prepare_reuse, .list_map_can_reuse, .list_map_cast_unsafe, .list_map_extract_unsafe, .list_move_out_unsafe, .list_map_write_unsafe, .list_set_len_unsafe, .list_item_size_at_most, .bool_not, .bool_likely, .dict_pseudo_seed, .hasher_finish, .hasher_write_bool, .hasher_write_u8, .hasher_write_u16, .hasher_write_u32, .hasher_write_u64, .hasher_write_u128, .hasher_write_i8, .hasher_write_i16, .hasher_write_i32, .hasher_write_i64, .hasher_write_i128, .hasher_write_f32, .hasher_write_f64, .hasher_write_dec, .hasher_write_bytes, .hasher_write_str, .crypto_sha256_hash_bytes, .crypto_sha256_hasher_empty, .crypto_sha256_hasher_write, .crypto_sha256_hasher_finish, .crypto_blake3_hash_bytes, .crypto_blake3_hasher_empty, .crypto_blake3_hasher_write, .crypto_blake3_hasher_finish, .crypto_digest_is_eq, .num_is_eq, .num_is_gt, .num_is_gte, .num_is_lt, .num_is_lte, .num_negate, .num_abs, .num_abs_diff, .num_plus, .num_minus, .num_times, .num_int_add_wrap, .num_int_add_crash_on_overflow, .num_int_add_overflows, .num_int_add_proven_cannot_overflow, .num_int_sub_wrap, .num_int_sub_crash_on_overflow, .num_int_sub_overflows, .num_int_sub_proven_cannot_overflow, .num_int_mul_wrap, .num_int_mul_crash_on_overflow, .num_int_mul_overflows, .num_int_mul_proven_cannot_overflow, .u128_mul_high, .num_float_add, .num_float_sub, .num_float_mul, .dec_mul, .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked, .num_rem_by, .num_rem_by_checked, .num_mod_by, .num_mod_by_checked, .num_negate_checked, .num_abs_checked, .num_pow, .num_atan2, .num_sqrt, .num_sin, .num_cos, .num_tan, .num_asin, .num_acos, .num_atan, .num_floor, .num_ceiling, .f32_to_bits, .f32_from_bits, .f64_to_bits, .f64_from_bits, .num_shift_left_by, .num_shift_right_by, .num_shift_right_zf_by, .num_bitwise_and, .num_bitwise_or, .num_bitwise_xor, .num_bitwise_not, .num_count_one_bits, .num_count_leading_zero_bits, .num_count_trailing_zero_bits, .num_from_le_bytes_unchecked, .simd_load_16_unchecked, .simd_store_16_unchecked, .simd_append_16, .simd_splat, .simd_get_lane_unchecked, .simd_with_lane_unchecked, .simd_to_u128_bits, .simd_from_u128_bits, .simd_add_wrap, .simd_sub_wrap, .simd_add_sat, .simd_sub_sat, .simd_neg_wrap, .simd_abs_wrap, .simd_min, .simd_max, .simd_abs_diff, .simd_avg_rounded, .simd_mul_wrap, .simd_mul_high, .simd_mul_q15_sat, .simd_mul_wide_lo, .simd_mul_wide_hi, .simd_dot_pairs, .simd_dot_pairs_sat, .simd_sad, .simd_and, .simd_or, .simd_xor, .simd_not, .simd_bit_select, .simd_eq_lanes, .simd_gt_lanes, .simd_gte_lanes, .simd_bitmask, .simd_shl_wrap, .simd_shr_wrap, .simd_shr_zf_wrap, .simd_shr_rounded, .simd_interleave_lo, .simd_interleave_hi, .simd_even_lanes, .simd_odd_lanes, .simd_reverse_lanes, .simd_table_lookup, .simd_concat_shift_bytes, .simd_widen_lo, .simd_widen_hi, .simd_pairwise_add_widen, .simd_narrow_wrap, .simd_narrow_sat, .simd_sum_lanes, .simd_sum_lanes_wrap, .simd_clmul_lo, .simd_clmul_hi, .u8_from_str, .i8_from_str, .u16_from_str, .i16_from_str, .u32_from_str, .i32_from_str, .u64_from_str, .i64_from_str, .u128_from_str, .i128_from_str, .dec_from_str, .dec_to_attos, .dec_from_attos, .f32_from_str, .f64_from_str, .u8_from_str_prefix, .u8_from_utf8_prefix, .i8_from_str_prefix, .i8_from_utf8_prefix, .u16_from_str_prefix, .u16_from_utf8_prefix, .i16_from_str_prefix, .i16_from_utf8_prefix, .u32_from_str_prefix, .u32_from_utf8_prefix, .i32_from_str_prefix, .i32_from_utf8_prefix, .u64_from_str_prefix, .u64_from_utf8_prefix, .i64_from_str_prefix, .i64_from_utf8_prefix, .u128_from_str_prefix, .u128_from_utf8_prefix, .i128_from_str_prefix, .i128_from_utf8_prefix, .dec_from_str_prefix, .dec_from_utf8_prefix, .f32_from_str_prefix, .f32_from_utf8_prefix, .f64_from_str_prefix, .f64_from_utf8_prefix, .u8_to_i8_wrap, .u8_to_i8_try, .u8_to_i16, .u8_to_i32, .u8_to_i64, .u8_to_i128, .u8_to_u16, .u8_to_u32, .u8_to_u64, .u8_to_u128, .u8_to_f32, .u8_to_f64, .u8_to_dec, .i8_to_i16, .i8_to_i32, .i8_to_i64, .i8_to_i128, .i8_to_u8_wrap, .i8_to_u8_try, .i8_to_u16_wrap, .i8_to_u16_try, .i8_to_u32_wrap, .i8_to_u32_try, .i8_to_u64_wrap, .i8_to_u64_try, .i8_to_u128_wrap, .i8_to_u128_try, .i8_to_f32, .i8_to_f64, .i8_to_dec, .u16_to_i8_wrap, .u16_to_i8_try, .u16_to_i16_wrap, .u16_to_i16_try, .u16_to_i32, .u16_to_i64, .u16_to_i128, .u16_to_u8_wrap, .u16_to_u8_try, .u16_to_u32, .u16_to_u64, .u16_to_u128, .u16_to_f32, .u16_to_f64, .u16_to_dec, .i16_to_i8_wrap, .i16_to_i8_try, .i16_to_i32, .i16_to_i64, .i16_to_i128, .i16_to_u8_wrap, .i16_to_u8_try, .i16_to_u16_wrap, .i16_to_u16_try, .i16_to_u32_wrap, .i16_to_u32_try, .i16_to_u64_wrap, .i16_to_u64_try, .i16_to_u128_wrap, .i16_to_u128_try, .i16_to_f32, .i16_to_f64, .i16_to_dec, .u32_to_i8_wrap, .u32_to_i8_try, .u32_to_i16_wrap, .u32_to_i16_try, .u32_to_i32_wrap, .u32_to_i32_try, .u32_to_i64, .u32_to_i128, .u32_to_u8_wrap, .u32_to_u8_try, .u32_to_u16_wrap, .u32_to_u16_try, .u32_to_u64, .u32_to_u128, .u32_to_f32, .u32_to_f64, .u32_to_dec, .i32_to_i8_wrap, .i32_to_i8_try, .i32_to_i16_wrap, .i32_to_i16_try, .i32_to_i64, .i32_to_i128, .i32_to_u8_wrap, .i32_to_u8_try, .i32_to_u16_wrap, .i32_to_u16_try, .i32_to_u32_wrap, .i32_to_u32_try, .i32_to_u64_wrap, .i32_to_u64_try, .i32_to_u128_wrap, .i32_to_u128_try, .i32_to_f32, .i32_to_f64, .i32_to_dec, .u64_to_i8_wrap, .u64_to_i8_try, .u64_to_i16_wrap, .u64_to_i16_try, .u64_to_i32_wrap, .u64_to_i32_try, .u64_to_i64_wrap, .u64_to_i64_try, .u64_to_i128, .u64_to_u8_wrap, .u64_to_u8_try, .u64_to_u16_wrap, .u64_to_u16_try, .u64_to_u32_wrap, .u64_to_u32_try, .u64_to_u128, .u64_to_f32, .u64_to_f64, .u64_to_dec, .i64_to_i8_wrap, .i64_to_i8_try, .i64_to_i16_wrap, .i64_to_i16_try, .i64_to_i32_wrap, .i64_to_i32_try, .i64_to_i128, .i64_to_u8_wrap, .i64_to_u8_try, .i64_to_u16_wrap, .i64_to_u16_try, .i64_to_u32_wrap, .i64_to_u32_try, .i64_to_u64_wrap, .i64_to_u64_try, .i64_to_u128_wrap, .i64_to_u128_try, .i64_to_f32, .i64_to_f64, .i64_to_dec, .u128_to_i8_wrap, .u128_to_i8_try, .u128_to_i16_wrap, .u128_to_i16_try, .u128_to_i32_wrap, .u128_to_i32_try, .u128_to_i64_wrap, .u128_to_i64_try, .u128_to_i128_wrap, .u128_to_i128_try, .u128_to_u8_wrap, .u128_to_u8_try, .u128_to_u16_wrap, .u128_to_u16_try, .u128_to_u32_wrap, .u128_to_u32_try, .u128_to_u64_wrap, .u128_to_u64_try, .u128_to_f32, .u128_to_f64, .u128_to_dec_try_unsafe, .i128_to_i8_wrap, .i128_to_i8_try, .i128_to_i16_wrap, .i128_to_i16_try, .i128_to_i32_wrap, .i128_to_i32_try, .i128_to_i64_wrap, .i128_to_i64_try, .i128_to_u8_wrap, .i128_to_u8_try, .i128_to_u16_wrap, .i128_to_u16_try, .i128_to_u32_wrap, .i128_to_u32_try, .i128_to_u64_wrap, .i128_to_u64_try, .i128_to_u128_wrap, .i128_to_u128_try, .i128_to_f32, .i128_to_f64, .i128_to_dec_try_unsafe, .f32_to_i8_trunc, .f32_to_i8_try_unsafe, .f32_to_i16_trunc, .f32_to_i16_try_unsafe, .f32_to_i32_trunc, .f32_to_i32_try_unsafe, .f32_to_i64_trunc, .f32_to_i64_try_unsafe, .f32_to_i128_trunc, .f32_to_i128_try_unsafe, .f32_to_u8_trunc, .f32_to_u8_try_unsafe, .f32_to_u16_trunc, .f32_to_u16_try_unsafe, .f32_to_u32_trunc, .f32_to_u32_try_unsafe, .f32_to_u64_trunc, .f32_to_u64_try_unsafe, .f32_to_u128_trunc, .f32_to_u128_try_unsafe, .f32_to_f64, .f64_to_i8_trunc, .f64_to_i8_try_unsafe, .f64_to_i16_trunc, .f64_to_i16_try_unsafe, .f64_to_i32_trunc, .f64_to_i32_try_unsafe, .f64_to_i64_trunc, .f64_to_i64_try_unsafe, .f64_to_i128_trunc, .f64_to_i128_try_unsafe, .f64_to_u8_trunc, .f64_to_u8_try_unsafe, .f64_to_u16_trunc, .f64_to_u16_try_unsafe, .f64_to_u32_trunc, .f64_to_u32_try_unsafe, .f64_to_u64_trunc, .f64_to_u64_try_unsafe, .f64_to_u128_trunc, .f64_to_u128_try_unsafe, .f64_to_f32_wrap, .f64_to_f32_try_unsafe, .dec_to_i8_trunc, .dec_to_i8_try_unsafe, .dec_to_i16_trunc, .dec_to_i16_try_unsafe, .dec_to_i32_trunc, .dec_to_i32_try_unsafe, .dec_to_i64_trunc, .dec_to_i64_try_unsafe, .dec_to_i128_trunc, .dec_to_u8_trunc, .dec_to_u8_try_unsafe, .dec_to_u16_trunc, .dec_to_u16_try_unsafe, .dec_to_u32_trunc, .dec_to_u32_try_unsafe, .dec_to_u64_trunc, .dec_to_u64_try_unsafe, .dec_to_u128_trunc, .dec_to_u128_try_unsafe, .dec_to_f32_wrap, .dec_to_f32_try_unsafe, .dec_to_f64, .box_prepare_update, .erased_capture_load, .erased_capture_load_borrowed, .erased_capture_take, .ptr_alloca, .box_alloc_zeroed, .ptr_store, .ptr_load, .ptr_cast, .compare, .crash => {},
        }
        // Every Builtin low-level whose operands or result can mention a type
        // variable is a list or box operation; every other one is declared
        // at closed types (`BuiltinLowLevel`).
        if (!std.mem.startsWith(u8, @tagName(op), "list_")) {
            invariantFmt("low-level {s} over values of open types, which Builtin declares only at closed types", .{@tagName(op)});
        }
        // The element type of the operation's list: its first List operand's,
        // else its List result's.
        const elem = for (arg_types) |arg_ty| {
            if (store.get(arg_ty) == .list) break store.get(arg_ty).list;
        } else switch (store.get(result_ty)) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariantFmt("list low-level {s} has no List operand or result", .{@tagName(op)}),
        };
        const with_desc = try std.mem.concat(self.allocator, LocalId, &.{ args, &.{try self.descOf(elem)} });
        defer self.allocator.free(with_desc);
        const target = try self.localOf(result_ty, .frame);
        try self.emitLinear(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.store.addRcEffect(op.rcEffect()),
            .extra = try self.store.addStmtRow(LIR.LowLevelExtra, .{ .dyn_elem_desc = true }),
            .args = try self.store.addLocalSpan(with_desc),
            .next = undefined,
        } });
        try self.pushValue(target);
    }

    /// The branch of a match on `cond` that a layout-resolved low-level's
    /// statically known answer selects (as `.lss` folds it): `cond` calls a
    /// Builtin wrapper of `list_map_can_reuse` with local arguments, every
    /// branch tests an integer literal or nothing, and the answer is the
    /// same on every pointer width.
    fn layoutResolvedBranch(self: *Builder, cond: ExprId, branches: []const CIR.Expr.Match.Branch.Idx) Allocator.Error!?ExprId {
        const call = switch (self.bodies().exprDataKind(cond)) {
            .call => self.bodies().exprDataOf(cond, .call),
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return null,
        };
        const resolved = switch (self.bodies().exprDataKind(call.func)) {
            .lookup_external, .lookup_local => self.bodies().resolvedRef(call.func) orelse return null,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return null,
        };
        const use = switch (self.resolvedRef(resolved).ref) {
            .top_level_proc, .imported_proc => |use| use,
            .local_param, .local_value, .local_mutable_version, .pattern_binder, .local_proc, .selected_hoisted_const, .top_level_const, .imported_const, .hosted_proc, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc, .promoted_top_level_proc => return null,
        };
        const binding = self.program.procedureBinding(use.binding);
        const template_ref = switch (binding.body) {
            .direct_template => |direct| Program.directTemplate(direct.template),
            .callable_eval_template, .checked_error => return null,
        };
        const owner = self.program.moduleByKey(.{ .bytes = template_ref.artifact.bytes });
        const op = (owner.view.checked_procedure_templates.templates.items()[@backingInt(template_ref.template)].provided_low_level orelse return null).layoutResolved() orelse return null;
        for (call.args) |arg| switch (self.bodies().exprDataKind(arg)) {
            .lookup_local => {},
            .numeral, .str_segment, .str, .bytes_literal, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return null,
        };
        for (branches) |branch_idx| {
            const branch = self.bodies().matchBranch(branch_idx);
            if (branch.guard != null) return null;
            for (branch.patterns) |pattern| switch (self.bodies().patternDataKind(self.bodies().matchBranchPattern(pattern).pattern)) {
                .underscore => {},
                .numeral_literal => if (self.bodies().literalPatternIsCustom(self.bodies().matchBranchPattern(pattern).pattern)) return null,
                .assign, .as, .applied_tag, .nominal, .record_destructure, .list, .tuple, .str_literal, .str_interpolation, .runtime_error => return null,
            };
        }
        const arg_types = try self.allocator.alloc(TypeId, call.args.len);
        defer self.allocator.free(arg_types);
        for (call.args, arg_types) |arg, *ty| ty.* = try self.valueType(arg);
        const answer: u8 = switch (op) {
            .list_map_can_reuse => blk: {
                if (arg_types.len != 2) invariant("list_map_can_reuse takes a list and a type-only output list");
                break :blk switch (try self.listMapReuse(arg_types[0], arg_types[1])) {
                    .never => 0,
                    .layouts, .descriptors => return null,
                };
            },
            // Its answer is computed where it runs.
            .list_item_size_at_most => return null,
        };
        for (branches) |branch_idx| {
            const branch = self.bodies().matchBranch(branch_idx);
            for (branch.patterns) |pattern| switch (self.bodies().patternDataKind(self.bodies().matchBranchPattern(pattern).pattern)) {
                .underscore => return branch.value,
                .numeral_literal => {
                    const literal = self.bodies().numeralLiteral(@backingInt(self.bodies().matchBranchPattern(pattern).pattern));
                    const bits = checked.exact_numeral.intBits(self.view.view.module_env.exactNumeral(literal), .u8) orelse continue;
                    const value: i128 = switch (bits) {
                        .i128 => |value| value,
                        .u128 => |value| @bitCast(value),
                    };
                    if (value == answer) return branch.value;
                },
                .assign, .as, .applied_tag, .nominal, .record_destructure, .list, .tuple, .str_literal, .str_interpolation, .runtime_error => unreachable, // only literal and wildcard branches reach here
            };
        }
        return null;
    }

    /// Per pointer width, whether a `List.map` from a list of type
    /// `input_list` to its returned list, of type `output_list`, may reuse
    /// its input's allocation: never when the optimization is disabled,
    /// otherwise when the element layouts are interchangeable on that width.
    /// An open element type has no committed layout to compare where this
    /// body is lowered, so the descriptors of both decide where it runs.
    const ListMapReuse = union(enum) {
        never,
        layouts: struct { widths: layout.WidthValues(bool), output_elem: layout.Idx },
        descriptors: struct { input_elem: TypeId, output_elem: TypeId },
    };

    fn listMapReuse(self: *Builder, input_list: TypeId, output_list: TypeId) Allocator.Error!ListMapReuse {
        if (!self.program.list_in_place_map) return .never;
        const store = &self.program.store;
        const in_elem = switch (store.get(try self.structuralType(input_list))) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("list_map_can_reuse's first operand is not a List"),
        };
        const out_elem = switch (store.get(try self.structuralType(output_list))) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("list_map_can_reuse's output list operand is not a List"),
        };
        if (!try self.closed(in_elem) or !try self.closed(out_elem)) return .{ .descriptors = .{ .input_elem = in_elem, .output_elem = out_elem } };
        const layouts = &self.program.result.layouts;
        const in_idx = layouts.runtimeRepresentationLayoutIdx(try self.program.layouts.layoutOf(in_elem));
        const out_idx = layouts.runtimeRepresentationLayoutIdx(try self.program.layouts.layoutOf(out_elem));
        const widths = layout.WidthValues(bool).both(
            layouts.listItemsInterchangeableAt(in_idx, out_idx, .u32),
            layouts.listItemsInterchangeableAt(in_idx, out_idx, .u64),
        );
        if (!widths.get(.u32) and !widths.get(.u64)) return .never;
        return .{ .layouts = .{ .widths = widths, .output_elem = out_idx } };
    }

    /// Whether `List.map` may reuse its input's allocation: the input and
    /// output elements must be interchangeable in one allocation (the same
    /// rule `.lss` applies) before the runtime uniqueness check decides.
    pub fn listMapCanReuse(self: *Builder, args: []const LocalId, input_list: TypeId, output_list: TypeId, result_ty: TypeId) Allocator.Error!LocalId {
        if (args.len != 1) invariant("list_map_can_reuse takes one runtime operand, the list");
        const target = try self.localOf(result_ty, .frame);
        const extra: LIR.LowLevelExtra, const operands = switch (try self.listMapReuse(input_list, output_list)) {
            .never => {
                try self.emitLinear(.{ .assign_literal = .{ .target = target, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u8 } }, .next = undefined } });
                return target;
            },
            .layouts => |layouts| .{
                .{ .interchangeable = layouts.widths, .map_output_elem = .some(layouts.output_elem) },
                try self.store.addLocalSpan(args),
            },
            .descriptors => |elems| .{
                .{ .dyn_elem_desc = true },
                try self.store.addLocalSpan(&.{ args[0], try self.descOf(elems.output_elem), try self.descOf(elems.input_elem) }),
            },
        };
        try self.emitLinear(.{ .assign_low_level = .{
            .target = target,
            .op = .list_map_can_reuse,
            .rc_effect = try self.store.addRcEffect(LIR.LowLevel.list_map_can_reuse.rcEffect()),
            .extra = try self.store.addStmtRow(LIR.LowLevelExtra, extra),
            .args = operands,
            .next = undefined,
        } });
        return target;
    }

    /// The worker of a lambda or closure expression `expr_id` (whose lambda
    /// is `lambda_expr`, capturing `captures`) built in this body, the
    /// values it captures here, which the expression's declaration records
    /// (`declared_captures`), and their types (caller frees).
    const ClosureWorker = struct {
        callee: WorkerId,
        values: []const LocalId,
        capture_types: []TypeId,
        generalized: ?lower.DeclaredScheme,
        /// For a generalized lambda that is not a local procedure: its
        /// scheme at this construction, its only instantiation.
        instance: ?LocalInstance,
    };

    fn closureWorker(self: *Builder, expr_id: ExprId, lambda_expr: ExprId, captures: []const checked.CheckedCapture) Allocator.Error!ClosureWorker {
        // A generalized local procedure's type is converted with its own
        // scheme's variables in scope.
        const generalized: ?lower.DeclaredScheme = if (try self.program.localScope(self.module, lambda_expr)) |scope_id| blk: {
            const declared = try self.program.declaredScheme(self.worker_id, scope_id);
            break :blk if (declared.scheme.isEmpty()) null else declared.*;
        } else null;
        const fn_ty = if (generalized) |declared| declared.scope.fn_ty else try self.exprType(expr_id);
        // A generalized lambda that is not a local procedure is instantiated
        // where it is constructed, and nowhere else: its worker binds its own
        // variables to the types they take here.
        const instance: ?LocalInstance = if (generalized) |declared| (if (declared.scheme.per_call) null else try self.constructionInstance(expr_id, &declared)) else null;
        const capture_types = try self.allocator.alloc(TypeId, captures.len);
        errdefer self.allocator.free(capture_types);
        const values = try self.program.arena.allocator().alloc(LocalId, captures.len);
        for (captures, capture_types, values) |capture, *capture_ty, *value| {
            capture_ty.* = try self.patternType(capture.pattern);
            value.* = self.binders.get(capture.pattern) orelse invariant("a closure captured a binder this body never bound");
        }
        try self.declared_captures.put(self.allocator, lambda_expr, values);
        return .{
            .callee = try self.program.lambdaWorker(self.worker_id, lambda_expr, captures, capture_types, fn_ty, generalized, if (instance) |at| at.ownTypes() else null),
            .values = values,
            .capture_types = capture_types,
            .generalized = generalized,
            .instance = instance,
        };
    }

    /// The scheme `declared` of generalized lambda expression `expr_id` (not
    /// a local procedure's) at its construction. A variable the
    /// construction's checked instantiation fixes takes that type; one it
    /// fixes none for (no use relates the value's variables, or the
    /// requirement it carried was retired, leaving an erroneous type) seals
    /// as a variable no use relates. A row node, or a field's kind variable,
    /// takes what the checked type of the instance the construction stores
    /// has at its position, and a row node only the scheme's requirements
    /// mention takes what those are at the construction.
    fn constructionInstance(self: *Builder, expr_id: ExprId, declared: *const lower.DeclaredScheme) Allocator.Error!LocalInstance {
        const scope = &declared.scope;
        const variables = declared.scheme.scheme_vars;
        const subst = self.siteSubstitution(expr_id);
        if (subst.len != 0 and subst.len != variables.len) invariant("a generalized lambda's construction substitution differs from its scheme");
        const arena = self.program.arena.allocator();
        const outer_count = self.env.vars.len;
        const count = outer_count + scope.vars.len;
        const outer: LocalOuter = .{ .vars = self.env.vars, .bound = self.env.bound };
        const rows = try self.localRows(declared, outer);
        defer self.allocator.free(rows.captured);
        const related: []lower.Related = if (self.view.view.static_dispatch_plans.siteInstanceType(expr_id)) |instance_ty|
            try self.program.relateVariablesCapturing(self.allocator, &.{.{ scope.fn_ty, try self.convert(instance_ty) }}, count, null, scope.row_nodes, rows.captured)
        else
            try self.allocator.alloc(lower.Related, 0);
        defer self.allocator.free(related);
        const bound = try arena.alloc(TypeId, count);
        @memcpy(bound[0..outer_count], self.env.bound);
        for (bound[outer_count..][0..variables.len], variables, 0..) |*own_ty, variable, index| {
            const position = outer_count + index;
            const field: ?TypeId = if (position < related.len and scope.kinds.payloads.get(position) != null) related[position].get() else null;
            own_ty.* = field orelse if (index < subst.len and self.view.types().payloadTag(subst[index]) != .err)
                try self.convert(subst[index])
            else
                try self.program.converter().sealedScheme(self.module, variable);
        }
        const decided = try self.captureThroughEvidence(rows.requirements, self.view.view.static_dispatch_plans.siteEvidence(expr_id) orelse &.{}, rows.captured);
        return try self.finishLocalInstance(declared, outer, rows, bound, decided);
    }

    /// The declaration of a local procedure only direct calls reach, when
    /// `expr_id`, a declaration's value, is one (`NestedProcSite.direct_calls_only`):
    /// it binds no value, and only creates the procedure's worker and
    /// records the values it captures, which each call in this body passes.
    fn declareDirectLocalProc(self: *Builder, expr_id: ExprId) Allocator.Error!bool {
        const lambda_expr = switch (self.bodies().exprDataKind(expr_id)) {
            .lambda => expr_id,
            .closure => self.bodies().exprDataOf(expr_id, .closure).lambda,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return false,
        };
        if (!try self.program.directCallsOnly(self.module, expr_id)) return false;
        const made = try self.closureWorker(expr_id, lambda_expr, try self.program.siteCaptures(self.module, expr_id));
        self.allocator.free(made.capture_types);
        return true;
    }

    /// A function value: an erased callable of the lambda's worker, whose
    /// captures hold the captured values and this worker's descriptors.
    pub fn lowerClosure(self: *Builder, expr_id: ExprId, lambda_expr: ExprId, captures: []const checked.CheckedCapture) Allocator.Error!void {
        // rejectCapturingMethods removes methods that transitively capture
        // invocation-specific values before the registry records a target.
        // Only that checked proof authorizes immutable capture edges here.
        if (try self.program.localMethodBinding(self.module, lambda_expr)) |method| {
            const closure = try self.localProcClosureWithCaptures(method, true);
            return try self.pushValue(try self.materialize(.{ .recipe = try self.immortalRecipe(closure) }));
        }
        const made = try self.closureWorker(expr_id, lambda_expr, captures);
        defer self.allocator.free(made.capture_types);
        const callee = made.callee;
        if (self.program.worker(callee).direct) invariant("a function value was built of a local procedure only direct calls reach");
        const capture_types = made.capture_types;
        const values = made.values;
        // The function value captures the lambda's table, whose inputs are
        // this worker's table, through which it reads this scope, then the
        // inputs its own scope adds. A generalized lambda that is not a
        // local procedure is instantiated where it is constructed: its own
        // scheme's descriptors, dictionaries and literal arguments are those.
        var own_words: std.ArrayList(Word) = .empty;
        defer own_words.deinit(self.allocator);
        if (made.instance) |instance| {
            const scheme = made.generalized.?.scheme;
            const subst = self.siteSubstitution(expr_id);
            const evidence = self.view.view.static_dispatch_plans.siteEvidence(expr_id) orelse &.{};
            const context = self.localParamContext(scheme, instance);
            const overrides = try self.evidenceOverrides(evidence, context.params);
            for (instance.ownTypes()) |own_ty| try own_words.append(self.allocator, try self.descWordIn(own_ty, overrides));
            for (scheme.dictionaries) |param_index| {
                if (param_index >= evidence.len) invariant("a generalized lambda's construction evidence does not cover its dictionaries");
                try own_words.append(self.allocator, try self.paramDictionary(evidence, param_index, context));
            }
            // Its own scheme's literal arguments, from the construction's
            // edge. A construction with no checked instantiation has no
            // edge: no use instantiated the lambda, so nothing calls it, and
            // like a `from_scheme` dictionary each argument is a crash
            // nothing reads.
            const literal_args = self.view.view.checked_procedure_templates.literalEdgeArgs(.{ .use = expr_id });
            if (literal_args.len == scheme.literal_requirements.len) {
                for (literal_args) |source| try own_words.append(self.allocator, try self.literalArg(source));
            } else {
                if (subst.len != 0) invariant("a generalized lambda's instantiated construction has no literal arguments for its scheme's literal_requirements");
                for (scheme.literal_requirements) |_| try own_words.append(self.allocator, try self.unreadLiteralArg());
            }
        }
        // A procedure whose calls pass its table captures none.
        const inputs: []const Word = if (self.program.perCall(callee)) &.{} else try self.lambdaInputs(callee, try self.scopeTableWord(self.worker_id), own_words.items);
        // In a step slot variant, the result's closure fills the slot.
        self.slot_packing = self.reuse_kind == .slot and self.result_exprs.contains(expr_id);
        defer self.slot_packing = false;
        if (try self.allClosed(capture_types)) {
            try self.pushValue(try self.packClosure(callee, values[0..captures.len], capture_types, inputs));
        } else {
            try self.pushValue(try self.packDynamicClosure(callee, values[0..captures.len], capture_types, inputs));
        }
    }

    /// The descriptor of a dynamic capture record (design.md "Function
    /// Values"): a declared-order record of its own descriptor word, its
    /// allocation's capture capacity word, the descriptor and dictionary
    /// words, then the captured values.
    pub fn dynamicCaptureDesc(self: *Builder, capture_types: []const TypeId, word_count: usize) Allocator.Error!Tables.RecipeId {
        return try self.captureRecordRecipe(@intCast(capture_record_leading_words + word_count), try self.descWords(capture_types));
    }

    /// A capture record's purpose is explicit, including when its fields
    /// happen to match an ordinary argument buffer's fields.
    fn captureRecordRecipe(self: *Builder, leading: u32, elems: []const Word) Allocator.Error!Tables.RecipeId {
        return try self.recipes.intern(.{ .args_desc = .{ .leading = leading, .elems = elems, .capture_record = true } });
    }

    /// The words before a dynamic capture record's descriptor and
    /// dictionary words: its descriptor and its capture capacity.
    pub const capture_record_leading_words = 2;

    /// A function value whose captures include values of open types: the
    /// capture record is built in the dynamic frame region and moved into
    /// the callable. `capture_types` are the captured values' types in this
    /// body's scope.
    pub fn packDynamicClosure(self: *Builder, callee: WorkerId, captured: []const LocalId, capture_types: []const TypeId, inputs: []const Word) Allocator.Error!LocalId {
        var table_word: [1]LocalId = undefined;
        const words: []const LocalId = if (try self.capturedTable(callee, inputs)) |table| blk: {
            table_word[0] = table;
            break :blk &table_word;
        } else &.{};
        const desc_recipe = try self.dynamicCaptureDesc(capture_types, words.len);
        const record_desc = try self.materialize(.{ .recipe = desc_recipe });
        const record = try self.addLocal(.{ .layout_idx = try self.program.result.layouts.dynamicLayout(), .dyn = .{ .desc = record_desc, .storage = .frame } });
        // The capacity word is the runtime's to write when it packs the
        // callable; the record carries its descriptor there until then.
        const fields = try std.mem.concat(self.allocator, LocalId, &.{ &.{ record_desc, record_desc }, words, captured });
        defer self.allocator.free(fields);
        try self.emitDyn(record, .{ .record = .{ .desc = record_desc, .fields = try self.store.addLocalSpan(fields) } });
        const target = try self.closedLocal(try self.erasedLayout());
        const reuse = self.takeReuse(.dynamic);
        // A step slot is filled with the record its descriptor sizes.
        if (reuse != null and self.reuse_kind == .slot) {
            const id = self.recipes.resolve(desc_recipe);
            try self.addSlotFill(if (try self.readsInputs(id)) .{ .desc = .{
                .word = @intCast(self.program.inputCount(self.worker_id) + (std.mem.findScalar(Tables.RecipeId, self.slots.items, id) orelse invariant("a capture descriptor read from this worker's table has no slot of it"))),
            } } else .{ .bytes = self.program.static_descs.argsDescSize(switch (try self.foldWord(id)) {
                .node => |node| node,
                .desc, .scoped_desc, .callable, .table, .zero, .int => invariant("a capture record descriptor folded to a word that is no argument-record descriptor"),
            }) });
        }
        try self.emitDyn(target, .{ .closure = .{ .proc = self.program.worker(callee).proc, .capture = record, .reuse = reuse } });
        return target;
    }

    /// The type table an erased callable of `callee` captures at `inputs`:
    /// none for a worker without inputs, or one whose calls pass its table
    /// (`Program.perCall`), which takes no inputs here.
    pub fn capturedTable(self: *Builder, callee: WorkerId, inputs: []const Word) Allocator.Error!?LocalId {
        if (self.program.perCall(callee)) {
            if (inputs.len != 0) invariant("a procedure whose calls pass its table was packed with inputs");
            return null;
        }
        return try self.tableLocal(callee, inputs);
    }

    /// The erased callable of worker `callee` capturing `values` (of
    /// `capture_types`), then its type table at `inputs`.
    pub fn packClosure(self: *Builder, callee: WorkerId, captured: []const LocalId, capture_types: []const TypeId, inputs: []const Word) Allocator.Error!LocalId {
        var table_word: [1]LocalId = undefined;
        const words: []const LocalId = if (try self.capturedTable(callee, inputs)) |table| blk: {
            table_word[0] = table;
            break :blk &table_word;
        } else &.{};
        const values = try std.mem.concat(self.allocator, LocalId, &.{ captured, words });
        defer self.allocator.free(values);
        // Producer-authored constant slots prove that this environment has
        // no invocation-specific data, including the capture-free case.
        const all_static = for (values) |value| {
            if (!self.constant_slots.contains(value)) break false;
        } else true;
        if (all_static) return try self.staticClosure(callee, captured, capture_types, inputs, false, null);
        const target = try self.closedLocal(try self.erasedLayout());
        var capture: ?LocalId = null;
        var capture_layout: ?layout.Idx = null;
        var on_drop: LIR.ErasedCallableOnDrop = .none;
        if (values.len != 0) {
            const record_layout = try self.captureLayout(capture_types, words.len);
            const record = try self.closedLocal(record_layout);
            try self.emitStruct(record, values);
            capture = record;
            capture_layout = record_layout;
            const layouts = &self.program.result.layouts;
            if (layouts.layoutContainsRefcounted(layouts.getLayout(record_layout))) {
                on_drop = .{ .rc_helper = .{ .op = .host_drop, .layout_idx = record_layout } };
            }
        }
        // A transferred allocation of this worker's own closed capture
        // layout is repacked in place when unique, and a step slot is filled
        // with whatever capture the result's closure holds.
        const reuse: ?LocalId = if (capture_layout) |record_layout| switch (self.reuse_kind) {
            .none, .dynamic => null,
            .static => |static| if (static == record_layout) self.takeReuse(.static) else null,
            .slot => reuse: {
                const taken = self.takeReuse(.static) orelse break :reuse null;
                try self.addSlotFill(.{ .bytes = self.program.result.layouts.layoutSize(self.program.result.layouts.getLayout(record_layout)) });
                break :reuse taken;
            },
        } else null;
        try self.emitLinear(.{ .assign_packed_erased_fn = .{
            .target = target,
            .data = try self.store.addStmtRow(LIR.PackedErasedFnData, .{
                .proc = self.program.worker(callee).proc,
                .capture = .of(capture),
                .capture_layout = .of(capture_layout),
                .on_drop = on_drop,
                .on_copy = on_drop.copyCallback(),
                .frozen_capture_layout = switch (on_drop) {
                    .none => .none,
                    .rc_helper => |helper| .some(try self.program.result.layouts.putPrefixedCaptureLayout(helper.layout_idx, self.program.result.erased_capture_prefix)),
                },
                .reuse = .of(reuse),
            }),
            .next = undefined,
        } });
        return target;
    }

    /// Encode a completed callable and its captures as immutable target data.
    /// The layout follows the worker's declared ABI; no closure packing executes
    /// when the constant is read.
    fn staticClosure(self: *Builder, worker: WorkerId, captured: []const LocalId, capture_types: []const TypeId, inputs: []const Word, dynamic: bool, capture_descs: ?[]const Word) Allocator.Error!LocalId {
        const per_call = self.program.perCall(worker);
        if (per_call and inputs.len != 0) invariant("a completed per-call worker captures unexpected inputs");
        const table = if (per_call or (inputs.len == 0 and self.program.inputCount(worker) == 0)) null else table: {
            const word = try self.tableWord(worker, inputs);
            const static = switch (word) {
                .static => |value| value,
                .recipe => |id| value: {
                    if (try self.readsInputs(id)) invariant("a completed function's type table depends on runtime inputs");
                    break :value try self.foldWord(id);
                },
            };
            break :table try self.program.static_descs.wordSlot(static);
        };
        const table_count: usize = @intFromBool(table != null);
        // The callable's parts are static data slots: the body reads the
        // callable alone.
        var fields: std.ArrayList(LIR.StaticDataId) = .empty;
        defer fields.deinit(self.allocator);
        try fields.ensureTotalCapacity(self.allocator, capture_record_leading_words + table_count + captured.len);
        var record_layout: layout.Idx = .zst;
        if (dynamic) {
            const count = capture_record_leading_words + table_count + captured.len;
            const layouts = try self.allocator.alloc(layout.StructField, count);
            defer self.allocator.free(layouts);
            const words = capture_record_leading_words + table_count;
            for (layouts, 0..) |*field, i| {
                field.* = .{ .index = @intCast(i), .layout = if (i < words) .opaque_ptr else try self.program.layouts.layoutOf(capture_types[i - words]) };
            }
            record_layout = try self.program.result.layouts.putNominalStructFields(layouts);
            const record_desc = try self.constantSlot(try self.materialize(.{ .recipe = try self.captureRecordRecipe(@intCast(words), capture_descs orelse try self.descWords(capture_types)) }));
            const capacity = try self.staticPartsSlot(.opaque_ptr, .{ .word = self.program.result.layouts.layoutSize(self.program.result.layouts.getLayout(record_layout)) }, &.{});
            fields.appendSliceAssumeCapacity(&.{ record_desc, capacity });
            if (table) |slot| fields.appendAssumeCapacity(slot);
            for (captured) |value| fields.appendAssumeCapacity(try self.constantSlot(value));
        } else {
            record_layout = try self.captureLayout(capture_types, table_count);
            for (captured) |value| fields.appendAssumeCapacity(try self.constantSlot(value));
            if (table) |slot| fields.appendAssumeCapacity(slot);
        }
        const proc = self.program.worker(worker).proc;
        if (fields.items.len == 0) return self.staticRead(try self.staticPartsSlot(try self.erasedLayout(), .{ .callable = .{ .proc = proc } }, &.{}));
        const record = try self.staticPartsSlot(record_layout, .product, fields.items);
        const layouts = &self.program.result.layouts;
        const on_drop: LIR.ErasedCallableOnDrop = if (layouts.layoutContainsRefcounted(layouts.getLayout(record_layout)))
            .{ .rc_helper = .{ .op = .host_drop, .layout_idx = try layouts.putPrefixedCaptureLayout(record_layout, self.program.result.erased_capture_prefix) } }
        else
            .none;
        return self.staticRead(try self.staticPartsSlot(try self.erasedLayout(), .{ .callable = .{ .proc = proc, .on_drop = on_drop } }, &.{record}));
    }

    /// Pop a function value's arguments and the function value, and call it
    /// through the uniform erased-callable ABI.
    pub fn finishErasedCall(self: *Builder, fn_ty: TypeId, arg_count: u32, result_ty: TypeId) Allocator.Error!void {
        const args = try self.popValues(arg_count);
        defer self.allocator.free(args);
        const closure = self.popValue();
        try self.pushValue(try self.emitErasedCall(closure, fn_ty, args, result_ty));
    }

    /// Call the erased callable `closure` of type `fn_ty` with `args`.
    pub fn emitErasedCall(self: *Builder, closure: LocalId, fn_ty: TypeId, args: []const LocalId, result_ty: TypeId) Allocator.Error!LocalId {
        const params = switch (self.program.store.get(fn_ty)) {
            .function => |function| self.program.store.span(function.args),
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a called value's type is not a function type"),
        };
        var record: ?LocalId = null;
        if (args.len == 1 and self.canPassUnaryArgument(closure, args[0])) {
            record = args[0];
        } else if (args.len != 0) {
            const params_copy = try self.allocator.dupe(TypeId, params);
            defer self.allocator.free(params_copy);
            const local = try self.argsRecordLocal(params_copy, .frame);
            if (self.store.localDyn(local)) |dyn| {
                try self.emitDyn(local, .{ .record = .{ .desc = dyn.desc, .fields = try self.store.addLocalSpan(args) } });
            } else {
                try self.emitStruct(local, args);
            }
            record = local;
        }
        // The callee writes its result as the called type's result; a use
        // whose type rows it differently reads it re-tagged (design.md
        // "Row Joins").
        const ret = switch (self.program.store.get(fn_ty)) {
            .function => |function| function.ret,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => unreachable, // checked above
        };
        if (ret == result_ty) return try self.callErased(closure, record, result_ty);
        return try self.adaptValue(try self.callErased(closure, record, ret), ret, result_ty);
    }

    /// One complete argument has exactly the argument block's size and
    /// alignment, at offset zero. Its existing ownership unit is consumed by
    /// the call. A view must still be copied: deferred calls release the
    /// caller's owners before copying their argument bytes, potentially
    /// freeing the allocation containing a view. Frame and caller-provided
    /// storage remain valid until the invocation returns.
    fn canPassUnaryArgument(self: *Builder, closure: LocalId, arg: LocalId) bool {
        if (closure == arg) return false;
        return if (self.store.localDyn(arg)) |dyn| dyn.storage != .view else true;
    }

    /// Call the erased callable `closure` with the complete argument block
    /// `record` (possibly a single value), for a result of `result_ty`.
    pub fn callErased(self: *Builder, closure: LocalId, record: ?LocalId, result_ty: TypeId) Allocator.Error!LocalId {
        const target = try self.localOf(result_ty, .frame);
        // ARC transfers the callable's allocation into the call when it dies
        // there. A call whose result holds one erased-callable slot can
        // repack that allocation as its result, so it demands the unit
        // (design.md "Destination-Passing Results and Allocation Reuse").
        try self.emitDyn(target, .{ .call_erased = .{
            .closure = closure,
            .args = record,
            .reuse_source = .some(closure),
            .result_reuse = try self.program.converter().erasedResultSlots(result_ty) == .single,
        } });
        return target;
    }

    pub fn finishEq(self: *Builder, negated: bool, operand_ty: TypeId, derivation: ?static_dispatch.GeneratedCodecDerivationId) Allocator.Error!void {
        const rhs = self.popValue();
        const lhs = self.popValue();
        const result = try self.closedLocal(.bool);
        try self.emitDyn(result, .{ .eq = .{ .lhs = lhs, .rhs = rhs, .desc = try self.comparedDescOf(operand_ty, .eq, derivation) } });
        if (!negated) return try self.pushValue(result);
        const flipped = try self.closedLocal(.bool);
        try self.emitLowLevel(flipped, .bool_not, &.{result});
        try self.pushValue(flipped);
    }

    /// `a and b` evaluates `b` only when `a` is true; `a or b` only when
    /// `a` is false.
    pub fn lowerShortCircuit(self: *Builder, is_and: bool, lhs: ExprId, rhs: ExprId) Allocator.Error!void {
        const result = try self.closedLocal(.bool);
        const join = self.freshJoin();
        const after = try self.declareMergeJoin(join, result, null);
        try self.push(.{ .push_value = result });
        try self.push(.{ .resume_at = after });
        try self.push(.{ .short_circuit = .{ .is_and = is_and, .rhs = rhs, .join = join } });
        try self.push(.{ .expr = lhs });
    }

    pub fn shortCircuit(self: *Builder, is_and: bool, rhs: ExprId, join: LIR.JoinPointId) Allocator.Error!void {
        const holes = try self.emitBoolSwitch(self.popValue());
        // The side that decides the result alone jumps with the constant.
        self.hole = if (is_and) holes.otherwise else holes.then;
        try self.emitJump(join, try self.boolValue(!is_and));
        try self.push(.{ .jump = join });
        try self.push(.{ .expr = rhs });
        self.hole = if (is_and) holes.then else holes.otherwise;
    }

    // -- Aggregates --

    pub fn finishRecord(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const record: @FieldType(bodies_mod.ExprData, "record") = switch (self.bodies().exprDataKind(expr_id)) {
            .record => self.bodies().exprDataOf(expr_id, .record),
            .empty_record => .{ .fields = &.{}, .unsets = &.{}, .ext = null },
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a record construction is not a record expression"),
        };
        const ty = try self.exprType(expr_id);
        const values = try self.popValues(@intCast(record.fields.len));
        defer self.allocator.free(values);
        const update_base: ?LocalId = if (record.ext != null) self.popValue() else null;
        const record_ty = switch (self.program.store.get(try self.structuralType(ty))) {
            .record => |value| value,
            .empty_record => return try self.pushValue(try self.unitValue()),
            .primitive, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a record expression's type is not a record"),
        };
        const fields = try self.allocator.dupe(types.Field, self.program.store.fieldSpan(record_ty.fields));
        defer self.allocator.free(fields);
        // Values arrive in source order; store them by checked field index. An
        // optional field's slot holds `#Present(value)`, or `#Missing` when
        // the literal omits it (design.md "Field Kinds").
        const ordered = try self.allocator.alloc(OptionalLocal, fields.len);
        defer self.allocator.free(ordered);
        @memset(ordered, .none);
        const name_store = self.view.nameStore();
        for (record.fields, values) |field_id, value| {
            const field = self.bodies().recordField(field_id);
            const name = try self.program.store.internName(name_store.recordFieldLabelText(field.label));
            const position = for (fields, 0..) |candidate, index| {
                if (candidate.name == name) break index;
            } else invariant("a record expression's field is absent from its type");
            ordered[position] = .some(switch (fields[position].kind) {
                .inline_slot => value,
                .presence_slot => try self.buildTag(try self.program.layouts.presenceSlot(fields[position].ty), try self.program.store.internName(@import("layouts.zig").present_label), &.{value}),
                .variable_slot => blk: {
                    const storage = try self.program.layouts.fieldStorage(fields[position]);
                    const slot_local = try self.localOf(storage, .frame);
                    try self.emitAdapt(slot_local, value, fields[position].ty, storage);
                    break :blk slot_local;
                },
            });
        }
        // Unset fields (`name: _`) are missing.
        for (record.unsets) |unset| {
            const label = self.bodies().unsetField(unset);
            const name = try self.program.store.internName(name_store.recordFieldLabelText(label));
            for (fields, ordered) |field, *slot| {
                if (field.name != name) continue;
                if (field.kind != .presence_slot) invariant("an unset field is not optional");
                slot.* = .some(try self.buildTag(try self.program.layouts.presenceSlot(field.ty), try self.program.store.internName(@import("layouts.zig").missing_label), &.{}));
            }
        }
        // An update copies the fields it does not mention from its base.
        if (update_base) |base_value| {
            // A record of an open row takes the fields its update names and
            // the rest of its base's, which only its descriptor lists.
            if (record_ty.ext != .none) {
                var names: std.ArrayList(types.NameId) = .empty;
                defer names.deinit(self.allocator);
                var updated: std.ArrayList(LocalId) = .empty;
                defer updated.deinit(self.allocator);
                for (fields, ordered) |field, value| {
                    const local = value.get() orelse continue;
                    try names.append(self.allocator, field.name);
                    try updated.append(self.allocator, local);
                }
                const base_ty = try self.valueType(record.ext.?);
                // A base whose shape enumerates its row reads each field its
                // row names that the update keeps, and builds from the rest of
                // the record, so the update holds no field the base keeps
                // (design.md "Resources Over Layouts").
                const base_product = self.store.getLocal(base_value).product;
                if (base_product != .none) {
                    const base_structural = try self.structuralType(base_ty);
                    const base_record = switch (self.program.store.get(base_structural)) {
                        .record => |value| value,
                        .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a record update's base is not a record"),
                    };
                    const base_fields = try self.allocator.dupe(types.Field, self.program.store.fieldSpan(base_record.fields));
                    defer self.allocator.free(base_fields);
                    for (fields, ordered) |field, value| {
                        if (value != .none) continue;
                        const index = for (base_fields, 0..) |candidate, index| {
                            if (candidate.name == field.name) break index;
                        } else continue;
                        try names.append(self.allocator, field.name);
                        try updated.append(self.allocator, try self.readField(base_structural, base_value, @intCast(index), try self.program.layouts.fieldStorage(field)));
                    }
                    const result = try self.localOf(ty, .frame);
                    try self.emitUpdateFromRest(result, base_value, base_structural, base_fields.len, ty, names.items, updated.items);
                    return try self.pushValue(result);
                }
                const plan = try self.materialize(.{ .recipe = try self.recipes.intern(.{ .update_plan = .{
                    .base = try self.descWord(base_ty),
                    .result = try self.descWord(ty),
                    .names = names.items,
                } }) });
                const result = try self.localOf(ty, .frame);
                try self.emitDyn(result, .{ .record_update = .{
                    .base = base_value,
                    .base_desc = try self.descOf(base_ty),
                    .desc = try self.descOf(ty),
                    .plan = plan,
                    .values = try self.store.addLocalSpan(updated.items),
                } });
                return try self.pushValue(result);
            }
            const base_ty = try self.structuralType(try self.valueType(record.ext.?));
            const base_record = switch (self.program.store.get(base_ty)) {
                .record => |value| value,
                .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a record update's base is not a record"),
            };
            const base_fields = try self.allocator.dupe(types.Field, self.program.store.fieldSpan(base_record.fields));
            defer self.allocator.free(base_fields);
            for (fields, ordered) |field, *slot| {
                if (slot.* != .none) continue;
                const storage = try self.program.layouts.fieldStorage(field);
                const base_index = for (base_fields, 0..) |candidate, index| {
                    if (candidate.name == field.name) break index;
                } else null;
                if (base_index) |index| {
                    slot.* = .some(try self.readField(base_ty, base_value, @intCast(index), storage));
                } else {
                    if (base_record.ext == .none) invariant("a record update's field is absent from its base");
                    const local = try self.localOf(storage, .view);
                    try self.emitDyn(local, .{ .field_addr = .{ .base = base_value, .desc = try self.descOf(base_ty), .field_index = try self.fieldIndex(base_ty, field.name) } });
                    slot.* = .some(local);
                }
            }
        }
        const slots = try self.allocator.alloc(LocalId, fields.len);
        defer self.allocator.free(slots);
        for (fields, ordered, slots) |field, value, *slot| {
            slot.* = value.get() orelse switch (field.kind) {
                .presence_slot => try self.buildTag(try self.program.layouts.presenceSlot(field.ty), try self.program.store.internName(@import("layouts.zig").missing_label), &.{}),
                .inline_slot => try self.defaultValue((try self.program.omittedDefault(.{ .module = self.module, .expr = expr_id, .name = field.name })) orelse
                    invariant("a record construction omits a field it has no default for"), field.ty),
                .variable_slot => invariant("a record construction omits a field of undetermined kind"),
            };
        }
        try self.pushValue(try self.buildStruct(ty, slots));
    }

    /// Assign `target` the struct of `fields`. A struct whose committed
    /// layout is zero-sized stores no fields, so its `assign_struct` names
    /// none, as every LIR producer writes it and every consumer reads it.
    fn emitStruct(self: *Builder, target: LocalId, fields: []const LocalId) Allocator.Error!void {
        const stored = self.program.result.layouts.getLayout(self.store.getLocal(target).layout_idx).tag != .zst;
        const span = if (stored) try self.store.addLocalSpan(fields) else LIR.LocalSpan.empty();
        try self.emitLinear(.{ .assign_struct = .{ .target = target, .fields = span, .next = undefined } });
    }

    /// A record or tuple of `ty` from its fields in checked field order.
    pub fn buildStruct(self: *Builder, ty: TypeId, fields: []const LocalId) Allocator.Error!LocalId {
        const target = try self.localOf(ty, .frame);
        if (try self.closed(ty)) {
            const struct_layout = self.store.getLocal(target).layout_idx;
            const component_types = try self.structComponentTypes(ty);
            defer self.allocator.free(component_types);
            const slots = try self.allocator.alloc(LocalId, fields.len);
            defer self.allocator.free(slots);
            for (fields, slots, 0..) |field, *slot, index| {
                slot.* = if (component_types.len == fields.len and fields.len != 0)
                    try self.intoSlot(field, component_types[index], self.structFieldLayout(struct_layout, @intCast(index)))
                else
                    field;
            }
            try self.emitStruct(target, slots);
        } else {
            try self.emitDyn(target, .{ .record = .{ .desc = try self.descOf(ty), .fields = try self.store.addLocalSpan(fields) } });
        }
        return target;
    }

    pub fn finishTuple(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const items = self.bodies().exprDataOf(expr_id, .tuple);
        const ty = try self.exprType(expr_id);
        const values = try self.popValues(@intCast(items.len));
        defer self.allocator.free(values);
        try self.pushValue(try self.buildStruct(ty, values));
    }

    pub fn finishTag(self: *Builder, expr_id: ExprId, at_ty: ?TypeId) Allocator.Error!void {
        const expr = self.bodies().expr(expr_id);
        const label, const arg_count: usize = switch (expr.data) {
            .tag => |tag| .{ tag.name, tag.args.len },
            .zero_argument_tag => |tag| .{ tag.name, 0 },
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .nominal, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => unreachable, // only tag expressions finish as tags
        };
        const ty = at_ty orelse try self.exprType(expr_id);
        const values = try self.popValues(@intCast(arg_count));
        defer self.allocator.free(values);
        const name = try self.program.store.internName(self.view.nameStore().tagLabelText(self.bodies().tagLabel(label)));
        try self.pushValue(try self.buildTagInto(ty, name, values, self.value_destinations.get(expr_id)));
    }

    /// The tag `name` of the tag union `ty` (through nominal wrappers) with
    /// `values` as its payloads.
    pub fn buildTag(self: *Builder, ty: TypeId, name: types.NameId, values: []const LocalId) Allocator.Error!LocalId {
        return self.buildTagInto(ty, name, values, null);
    }

    /// `buildTag` whose closed result is constructed in `into` when given:
    /// a local of the tag's own layout that this construction defines.
    fn buildTagInto(self: *Builder, ty: TypeId, name: types.NameId, values: []const LocalId, into: ?LocalId) Allocator.Error!LocalId {
        if (!try self.closed(ty)) {
            const target = try self.localOf(ty, .frame);
            const union_ty = try self.structuralType(ty);
            try self.emitDyn(target, .{ .tag = .{ .desc = try self.descOf(union_ty), .discriminant = try self.tagIndex(union_ty, name), .payloads = try self.store.addLocalSpan(values) } });
            return target;
        }
        switch (self.program.store.get(try self.structuralType(ty))) {
            .tag_union => {},
            .primitive => |primitive| {
                if (primitive != .bool) invariant("a tag expression's type is a non-Bool primitive");
                return try self.boolValueInto(std.mem.eql(u8, self.program.store.nameText(name), "True"), into);
            },
            .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a tag expression's type is not a tag union"),
        }
        const selected = try self.selectVariant(try self.structuralType(ty), self.ownTag(try self.structuralType(ty), name, values.len));
        const variant = selected.index;
        const target = into orelse try self.localOf(ty, .frame);
        if (self.store.getLocal(target).layout_idx != try self.program.layouts.layoutOf(ty)) invariant("a tag is constructed in a local of another layout");
        const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(ty));
        const payload: ?LocalId = if (values.len == 0 or committed.tag != .tag_union) null else blk: {
            const payload_layout = try self.variantPayloadLayout(try self.structuralType(ty), variant);
            if (values.len == 1) break :blk try self.intoSlot(values[0], selected.payloads[0], payload_layout);
            // A payload of several values is a struct at the variant's
            // committed payload layout.
            const slots = try self.allocator.alloc(LocalId, values.len);
            defer self.allocator.free(slots);
            for (values, selected.payloads, slots, 0..) |value, payload_ty, *slot, index| {
                slot.* = try self.intoSlot(value, payload_ty, self.structFieldLayout(payload_layout, @intCast(index)));
            }
            const payload_struct = try self.closedLocal(payload_layout);
            try self.emitStruct(payload_struct, slots);
            break :blk payload_struct;
        };
        if (committed.tag != .tag_union) {
            // A single-variant union of zero-sized payloads has no tag storage.
            try self.emitLinear(.{ .assign_struct = .{ .target = target, .fields = LIR.LocalSpan.empty(), .next = undefined } });
        } else {
            try self.emitLinear(.{ .assign_tag = .{ .target = target, .variant_index = @intCast(variant), .discriminant = @intCast(variant), .payload = payload, .next = undefined } });
        }
        return target;
    }

    pub fn finishList(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const expr = self.bodies().expr(expr_id);
        const count: usize = switch (expr.data) {
            .list => |items| items.len,
            .empty_list => 0,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => unreachable, // only list expressions finish as lists
        };
        const ty = try self.exprType(expr_id);
        const values = try self.popValues(@intCast(count));
        defer self.allocator.free(values);
        try self.pushValue(try self.buildList(ty, values));
    }

    /// A list of `ty` holding `values`.
    pub fn buildList(self: *Builder, ty: TypeId, values: []const LocalId) Allocator.Error!LocalId {
        const target = try self.localOf(ty, .frame);
        if (try self.closed(ty)) {
            try self.emitLinear(.{ .assign_list = .{ .target = target, .elems = try self.store.addLocalSpan(values), .next = undefined } });
        } else {
            const elem = switch (self.program.store.get(try self.structuralType(ty))) {
                .list => |elem| elem,
                .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a list's type is not a List"),
            };
            try self.emitDyn(target, .{ .list = .{ .elem_desc = try self.descOf(elem), .elems = try self.store.addLocalSpan(values) } });
        }
        return target;
    }

    // -- Control flow --

    pub fn ifTest(self: *Builder, expr_id: ExprId, index: u32, join: ?LIR.JoinPointId, merge: ?MergeId) Allocator.Error!void {
        const if_ = self.bodies().exprDataOf(expr_id, .if_);
        const cond = self.popValue();
        const holes = try self.emitBoolSwitch(cond);
        // The condition runs before either side, so each side starts from the
        // binder values and the reuse availability it leaves, not those the
        // construct started with.
        if (merge) |m| self.markMergeStart(m);
        const reuse_start = self.reuse_available;
        // Pushed in reverse execution order: the then-branch runs first, then
        // the else side continues at its own hole.
        if (index + 1 < if_.branches.len) {
            try self.push(.{ .if_test = .{ .expr = expr_id, .index = index + 1, .join = join, .merge = merge } });
            try self.push(.{ .expr = self.bodies().ifBranch(if_.branches[index + 1]).cond });
        } else {
            try self.pushBranchEnd(join);
            try self.push(.{ .expr = if_.final_else });
        }
        if (merge) |m| try self.push(.{ .restore_merge = m });
        try self.push(.{ .set_reuse_available = reuse_start });
        try self.push(.{ .resume_at = holes.otherwise });
        try self.pushBranchEnd(join);
        try self.push(.{ .expr = self.bodies().ifBranch(if_.branches[index]).body });
        if (merge) |m| try self.restoreMerge(m);
        self.hole = holes.then;
    }

    /// Where a branch of a construct ends: a jump to its join, or, in tail
    /// position, a return.
    pub fn pushBranchEnd(self: *Builder, join: ?LIR.JoinPointId) Allocator.Error!void {
        try self.push(if (join) |id| .{ .jump = id } else .ret);
    }

    /// What a match reports when no branch matches (`comptimeFailure`).
    fn comptimeMatchFailure(self: *Builder, expr_id: ExprId, match: @FieldType(bodies_mod.ExprData, "match_")) Allocator.Error!?Match.ComptimeFailure {
        if (match.skip_exhaustiveness) return null;
        return try self.comptimeFailure(self.view.view.exhaustiveness_sites.lookupByMatchExpr(expr_id));
    }

    /// A direct call a match reads at the callee's own result type.
    pub const MatchedCall = struct {
        /// The match.
        match: ExprId,
        /// The type of the call's value as the match reads it.
        ty: TypeId,
    };

    /// Whether the match `expr_id` reads its scrutinee, a call, at the
    /// callee's own result type, whose rows the call's may widen: each branch
    /// tests a tag of it or nothing. The match then switches on the outcome
    /// the callee returned, and only a payload a branch reads is converted to
    /// the type the branch reads it at (design.md "Sealed Result Rows").
    fn matchCallDirectly(self: *Builder, expr_id: ExprId, match: @FieldType(bodies_mod.ExprData, "match_")) Allocator.Error!bool {
        switch (self.bodies().exprDataKind(match.cond)) {
            .call, .dispatch_call, .type_dispatch_call => {},
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .interpolation, .structural_eq, .structural_hash, .method_eq, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return false,
        }
        if (self.destination_types.contains(match.cond)) return false;
        if (try self.program.hasError(self.module, self.bodies().exprType(match.cond))) return false;
        const own = try self.exprType(match.cond);
        // The call's value is read without its row coercion.
        if (self.bodies().rowCoercion(match.cond) != null and !try self.testsTagsOf(expr_id, own)) return false;
        try self.matched_calls.put(self.allocator, match.cond, .{ .match = expr_id, .ty = own });
        return true;
    }

    /// The type a direct call `expr_id` of a callee returning `ret` gives its
    /// value at: `ret` where a match switches on the call directly and tests
    /// only tags of `ret`, and `result_ty`, the call's own type, otherwise.
    fn callResultType(self: *Builder, expr_id: ExprId, ret: TypeId, result_ty: TypeId) Allocator.Error!TypeId {
        const matched = self.matched_calls.getPtr(expr_id) orelse return result_ty;
        if (try self.storageDifference(ret, result_ty) != .rows) return result_ty;
        if (!try self.testsTagsOf(matched.match, ret)) return result_ty;
        matched.ty = ret;
        return ret;
    }

    /// Whether every pattern of the match `expr_id` tests a tag of `ty`,
    /// whose tags this body knows, or nothing.
    fn testsTagsOf(self: *Builder, expr_id: ExprId, ty: TypeId) Allocator.Error!bool {
        const structural = try self.structuralType(ty);
        const tags = switch (self.program.store.get(structural)) {
            .tag_union => |tag_union| tag_union.tags,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => return false,
        };
        if (!try self.closed(structural) and try self.rowClosedUnion(ty) == null) return false;
        const match = self.bodies().exprDataOf(expr_id, .match_);
        for (match.branches) |branch_idx| {
            for (self.bodies().matchBranch(branch_idx).patterns) |alternative_idx| {
                const alternative = self.bodies().matchBranchPattern(alternative_idx);
                if (alternative.degenerate) return false;
                const tested = self.testedPattern(alternative.pattern);
                switch (self.bodies().patternDataKind(tested)) {
                    .underscore => {},
                    .applied_tag => {
                        const tag = self.bodies().patternDataOf(tested, .applied_tag);
                        const name = try self.program.store.internName(self.view.nameStore().tagLabelText(self.bodies().tagLabel(tag.name)));
                        for (self.program.store.tagSpan(tags)) |candidate| {
                            if (candidate.name == name and candidate.payloads.len == tag.args.len) break;
                        } else return false;
                    },
                    .assign, .as, .nominal, .record_destructure, .list, .tuple, .numeral_literal, .str_literal, .str_interpolation, .runtime_error => return false,
                }
            }
        }
        return true;
    }

    /// The pattern a value `pattern` matches is tested against: its backing's
    /// for a nominal pattern.
    pub fn testedPattern(self: *Builder, pattern: PatternId) PatternId {
        var current = pattern;
        while (self.bodies().patternDataKind(current) == .nominal) current = self.bodies().patternDataOf(current, .nominal).backing_pattern;
        return current;
    }

    pub fn matchStart(self: *Builder, expr_id: ExprId, merge_binders: []const BinderId) Allocator.Error!void {
        const scrutinee = self.popValue();
        const match = self.bodies().exprDataOf(expr_id, .match_);
        const direct_call = self.matched_calls.fetchRemove(match.cond);
        const scrutinee_ty = if (direct_call) |call| call.value.ty else try self.valueType(match.cond);
        const tail = self.isTail(expr_id) and !try self.returnsConstructedTag(expr_id);
        const state = try self.program.arena.allocator().create(Match.State);
        state.* = .{
            .arena = std.heap.ArenaAllocator.init(self.allocator),
            .done = self.freshJoin(),
            .tail = tail,
            .merge = null,
            .remainder = undefined,
            .comptime_failure = try self.comptimeMatchFailure(expr_id, match),
            .reuse_start = self.reuse_available,
        };
        if (tail) {
            // Each branch returns; nothing reads the construct's own value,
            // and each branch starts from the binder values the construct
            // started with.
            for (match.branches) |branch| try self.tail_exprs.put(self.allocator, self.bodies().matchBranch(branch).value, {});
            state.merge = try self.beginMerge(merge_binders, .tail);
            try self.push(.unreachable_or_unit);
        } else {
            const result = try self.localOf(try self.exprType(expr_id), .frame);
            state.merge = try self.beginMerge(merge_binders, .joined);
            const after = try self.declareMergeJoin(state.done, result, state.merge);
            for (match.branches) |branch| try self.value_destinations.put(self.allocator, self.bodies().matchBranch(branch).value, result);
            try self.reuse_at_joins.put(self.allocator, state.done, true);
            try self.push(.{ .push_value = result });
            if (state.merge) |m| try self.push(.{ .enter_merge = m });
            try self.push(.{ .reuse_after_join = state.done });
            try self.push(.{ .resume_at = after });
        }
        if (state.merge) |m| try self.reserveGuardVersions(state, match, m);
        state.remainder = try self.currentHole();
        self.hole = null;

        // Every pattern of a branch is a row of the decision tree; rows of
        // one branch share its one lowered body.
        const arena = state.arena.allocator();
        const ctx: Match.Ctx = .{ .b = self, .state = state };
        if (direct_call != null) try ctx.readAtOwnType(match);
        var rows: std.ArrayList(Match.Compiler.Branch) = .empty;
        var remaps: std.ArrayList(checked.AlternativeBinderRemap) = .empty;
        for (match.branches, 0..) |branch_idx, index| {
            const branch = self.bodies().matchBranch(branch_idx);
            try state.alternatives.put(arena, branch.value, @intCast(branch.patterns.len));
            // A later alternative's binders read the locals of the
            // branch's first pattern's binders of the same names.
            if (branch.patterns.len > 1) {
                const representative = self.bodies().matchBranchPattern(branch.patterns[0]).pattern;
                for (branch.patterns[1..]) |alternative_idx| {
                    const alternative = self.bodies().matchBranchPattern(alternative_idx);
                    if (alternative.degenerate) continue;
                    remaps.clearRetainingCapacity();
                    try self.bodies().appendAlternativeBinderRemaps(arena, representative, alternative.pattern, &remaps);
                    for (remaps.items) |remap| {
                        try state.representatives.put(arena, remap.candidate_binder, remap.representative_binder);
                    }
                }
            }
            for (branch.patterns) |alternative_idx| try rows.append(arena, .{
                .pat = self.bodies().matchBranchPattern(alternative_idx).pattern,
                .guard = branch.guard,
                .body = branch.value,
                .branch_index = @intCast(index),
            });
        }
        try ctx.noteScrutinee(scrutinee, scrutinee_ty);
        const built = try Match.Compiler.build(arena, ctx, scrutinee_ty, rows.items);
        state.emitter = try Match.Compiler.Emitter.begin(arena, ctx, built, scrutinee);
        try self.push(.{ .match_advance = .{ .state = state, .input = null } });
    }

    /// Continue a match's decision-tree emission: lower the body, guard, or
    /// literal guard it asks for into a fresh hole, or link the finished
    /// tree into the match's place.
    pub fn matchAdvance(self: *Builder, state: *Match.State, input: ?CFStmtId) Allocator.Error!void {
        switch (try state.emitter.advance(input)) {
            .request => |request| switch (request) {
                .body => |body| {
                    const shared = (state.alternatives.get(body) orelse 1) > 1;
                    if (shared) {
                        if (state.shared_bodies.get(body)) |join| {
                            const jump = try self.store.addCFStmt(.{ .jump = .{ .target = join } }, self.origin(.lowering_glue));
                            return try self.push(.{ .match_advance = .{ .state = state, .input = jump } });
                        }
                    }
                    const body_hole = try self.newHole();
                    var answer = body_hole;
                    if (shared) {
                        // Several patterns' rows share the one lowering:
                        // each jumps to it, its binders bound on every path.
                        const join = self.freshJoin();
                        try state.shared_bodies.put(state.arena.allocator(), body, join);
                        try state.shared_joins.append(state.arena.allocator(), .{ .id = join, .body = body_hole });
                        answer = try self.store.addCFStmt(.{ .jump = .{ .target = join } }, self.origin(.lowering_glue));
                    }
                    try self.push(.{ .match_advance = .{ .state = state, .input = answer } });
                    try self.pushBranchEnd(if (state.tail) null else state.done);
                    try self.push(.{ .expr = body });
                    // A guarded body starts from the versions its guard leaves.
                    if (state.guard_versions.get(body)) |versions| try self.push(.{ .bind_guard_versions = versions });
                    if (state.merge) |m| try self.push(.{ .restore_merge = m });
                    try self.push(.{ .set_reuse_available = state.reuse_start });
                    try self.push(.{ .resume_at = body_hole });
                },
                .guard => |guard| {
                    const guard_hole = try self.newHole();
                    try self.push(.{ .match_advance = .{ .state = state, .input = guard_hole } });
                    try self.push(.{ .match_guard_done = .{ .cond = guard.cond, .next = guard.next, .versions = state.guard_versions.get(guard.guard) orelse &.{} } });
                    try self.push(.{ .expr = guard.guard });
                    if (state.merge) |m| try self.push(.{ .restore_merge = m });
                    // A guard that fails continues to other branches, which
                    // start from the availability the match starts with, so
                    // a guard never consumes the reuse allocation.
                    try self.push(.{ .set_reuse_available = false });
                    try self.push(.{ .resume_at = guard_hole });
                },
                .literal_guard => |guard| {
                    // The literal's checked equality reads the matched value
                    // through the pattern itself, its binder.
                    try self.binders.put(self.allocator, guard.pat, guard.value);
                    const guard_hole = try self.newHole();
                    try self.push(.{ .match_advance = .{ .state = state, .input = guard_hole } });
                    try self.push(.{ .match_guard_done = .{ .cond = guard.cond, .next = guard.next, .versions = &.{} } });
                    try self.push(.{ .literal_pattern_guard = guard.pat });
                    try self.push(.{ .resume_at = guard_hole });
                },
                // Checked branches bind nothing beyond their patterns.
                .bindings => |bindings| try self.push(.{ .match_advance = .{ .state = state, .input = bindings.next } }),
            },
            .done => |tree| {
                var head = tree;
                for (state.shared_joins.items) |shared| head = try self.addJoinStmt(shared.id, &.{}, shared.body, head);
                try self.fill(state.remainder, self.store.getCFStmt(head), .lowering_glue);
                state.arena.deinit();
            },
        }
    }

    /// A join statement of this body, registered among its join points.
    pub fn addJoinStmt(self: *Builder, id: LIR.JoinPointId, params: []const LocalId, body: CFStmtId, remainder: CFStmtId) Allocator.Error!CFStmtId {
        const span = try self.store.addLocalSpan(params);
        try self.join_points.append(self.allocator, .{ .id = id, .params = span, .body = body });
        return try self.store.addCFStmt(.{ .join = .{ .id = id, .params = span, .body = body, .remainder = remainder } }, self.origin(.lowering_glue));
    }

    /// Start emitting statements front to back for a caller that gives
    /// their successor afterward (`endBackward`).
    pub fn beginBackward(self: *Builder) Allocator.Error!Backward {
        const saved: Backward = .{ .start = try self.newHole(), .hole = self.hole, .last_stmt = self.last_stmt, .branches = self.branch_count };
        self.hole = saved.start;
        self.last_stmt = null;
        return saved;
    }

    /// End statements begun by `beginBackward` at `next`: the first of them,
    /// or `next` itself when none was emitted. A straight-line run links its
    /// last statement to `next`; one that branched reaches `next` through a
    /// join.
    pub fn endBackward(self: *Builder, saved: Backward, next: CFStmtId) Allocator.Error!CFStmtId {
        defer {
            self.hole = saved.hole;
            self.last_stmt = saved.last_stmt;
        }
        const end_hole = self.hole orelse return saved.start;
        if (end_hole == saved.start) return next;
        if (self.branch_count == saved.branches) {
            const last = self.last_stmt orelse invariant("a straight-line statement run recorded no last statement");
            var stmt = self.store.getCFStmt(last);
            setNext(&stmt, next);
            try self.store.replaceCFStmt(last, stmt, self.store.stmtOrigin(last));
            return saved.start;
        }
        const join = self.freshJoin();
        try self.fill(end_hole, .{ .jump = .{ .target = join } }, .lowering_glue);
        return try self.addJoinStmt(join, &.{}, next, saved.start);
    }

    /// End statements begun by `beginBackward` that ended in a terminal:
    /// the first of them.
    pub fn endBackwardTerminal(self: *Builder, saved: Backward) CFStmtId {
        if (self.hole != null) invariant("a statement run expected to end in a terminal falls through");
        self.hole = saved.hole;
        self.last_stmt = saved.last_stmt;
        return saved.start;
    }

    pub const Backward = struct { start: CFStmtId, hole: ?CFStmtId, last_stmt: ?CFStmtId, branches: u32 };

    /// Emit tests that `value` matches `pattern`, branching to `miss` when it
    /// does not, and bind the pattern's binders: a destructuring pattern
    /// outside a match (a parameter, a declaration, a loop's pattern).
    /// Continues in the matched path.
    pub fn testPattern(self: *Builder, root_pattern: PatternId, root_value: LocalId, root_ty: TypeId, miss: CFStmtId) Allocator.Error!void {
        var pending: std.ArrayList(PatternItem) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, .{ .pattern = root_pattern, .value = root_value, .ty = root_ty });
        while (pending.pop()) |item| {
            switch (self.bodies().patternDataKind(item.pattern)) {
                .assign => try self.binders.put(self.allocator, item.pattern, item.value),
                .underscore => {},
                .as => {
                    const as = self.bodies().patternDataOf(item.pattern, .as);
                    try self.binders.put(self.allocator, item.pattern, item.value);
                    try pending.append(self.allocator, .{ .pattern = as.pattern, .value = item.value, .ty = item.ty });
                },
                .nominal => try pending.append(self.allocator, .{ .pattern = self.bodies().patternDataOf(item.pattern, .nominal).backing_pattern, .value = item.value, .ty = try self.structuralType(item.ty) }),
                .applied_tag => {
                    const tag = self.bodies().patternDataOf(item.pattern, .applied_tag);
                    const ty = item.ty;
                    const name = try self.program.store.internName(self.view.nameStore().tagLabelText(self.bodies().tagLabel(tag.name)));
                    if (!try self.closed(ty)) {
                        try self.testDynamicTag(ty, name, tag.args, item.value, miss, &pending);
                        continue;
                    }
                    switch (self.program.store.get(try self.structuralType(ty))) {
                        .primitive => |primitive| {
                            if (primitive != .bool) invariant("a tag pattern's type is a non-Bool primitive");
                            const want_true = std.mem.eql(u8, self.program.store.nameText(name), "True");
                            const cond = if (want_true) item.value else blk: {
                                const negated = try self.closedLocal(.bool);
                                try self.emitLowLevel(negated, .bool_not, &.{item.value});
                                break :blk negated;
                            };
                            try self.branchOrMiss(cond, miss);
                        },
                        .tag_union => |union_ty| {
                            const tags = self.program.store.tagSpan(union_ty.tags);
                            const structural = try self.structuralType(ty);
                            const variant = (try self.selectVariant(structural, self.ownTag(structural, name, tag.args.len))).index;
                            const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(ty));
                            if (committed.tag == .tag_union and tags.len > 1) {
                                // A switch on the discriminant, which proves
                                // the variant its arm reads.
                                const discriminant = try self.closedLocal(.u32);
                                try self.emitLinear(.{ .assign_ref = .{ .target = discriminant, .op = LIR.RefOp.discriminant(item.value), .next = undefined } });
                                const then = try self.newHole();
                                const branches = try self.store.addCFSwitchBranches(&.{.{ .value = @intCast(variant), .body = then }});
                                try self.emitTerminal(.{ .switch_stmt = .{ .cond = discriminant, .branches = branches, .default_branch = miss } });
                                self.hole = then;
                            }
                            const payloads = self.program.store.span(tags[variant].payloads);
                            var held: ?LocalId = null;
                            for (tag.args, 0..) |arg_pattern, arg_index| {
                                const payload_local = try self.readTagPayload(item.value, structural, variant, payloads, arg_index, &held);
                                try pending.append(self.allocator, .{ .pattern = arg_pattern, .value = payload_local, .ty = payloads[arg_index] });
                            }
                        },
                        .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a tag pattern's type is not a tag union"),
                    }
                },
                .tuple => {
                    const items = self.bodies().patternDataOf(item.pattern, .tuple);
                    const ty = try self.structuralType(item.ty);
                    const elems = switch (self.program.store.get(ty)) {
                        .tuple => |span| self.program.store.span(span),
                        .primitive, .empty_record, .record, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a tuple pattern's type is not a tuple"),
                    };
                    for (items, 0..) |sub, index| {
                        const local = try self.readField(ty, item.value, @intCast(index), elems[index]);
                        try pending.append(self.allocator, .{ .pattern = sub, .value = local, .ty = elems[index] });
                    }
                },
                .record_destructure => {
                    const destruct_ids = self.bodies().patternDataOf(item.pattern, .record_destructure);
                    const ty = try self.structuralType(item.ty);
                    // The rest is read first: a coercion reads the record
                    // whole, and must not follow a named field's last read.
                    for (destruct_ids) |destruct_id| {
                        const rest = switch (self.bodies().recordDestruct(destruct_id).kind) {
                            .required, .sub_pattern => continue,
                            .rest => |rest| rest,
                        };
                        // `..` with nothing to bind reads nothing.
                        if (self.bodies().patternDataKind(rest) == .underscore) continue;
                        // The rest is the fields the pattern does not name.
                        const rest_ty = try self.patternType(rest);
                        const rest_value = try self.localOf(rest_ty, .frame);
                        try self.emitRecordRest(rest_value, item.value, item.ty, rest_ty);
                        try pending.append(self.allocator, .{ .pattern = rest, .value = rest_value, .ty = rest_ty });
                    }
                    const record = switch (self.program.store.get(ty)) {
                        .record => |record| record,
                        // The empty record has no field to name: a rest,
                        // bound above, is the only destruct it can have.
                        .empty_record => {
                            for (destruct_ids) |destruct_id| switch (self.bodies().recordDestruct(destruct_id).kind) {
                                .required, .sub_pattern => invariant("a record pattern names a field of the empty record"),
                                .rest => {},
                            };
                            continue;
                        },
                        .primitive, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a record pattern's type is not a record"),
                    };
                    const fields = self.program.store.fieldSpan(record.fields);
                    for (destruct_ids) |destruct_id| {
                        const destruct = self.bodies().recordDestruct(destruct_id);
                        const name = try self.program.store.internName(self.view.nameStore().recordFieldLabelText(destruct.label));
                        const sub = switch (destruct.kind) {
                            .required, .sub_pattern => |p| p,
                            .rest => continue,
                        };
                        const position = for (fields, 0..) |field, index| {
                            if (field.name == name) break index;
                        } else null;
                        if (position) |index| {
                            if (fields[index].kind == .presence_slot) {
                                // An optional field destructures to its
                                // presence as `Try(value, [MissingField])`.
                                const slot_ty = try self.program.layouts.presenceSlot(fields[index].ty);
                                const slot = try self.readField(ty, item.value, @intCast(index), slot_ty);
                                const try_ty = try self.patternType(sub);
                                const presence = try self.presenceTry(slot, slot_ty, try_ty);
                                try pending.append(self.allocator, .{ .pattern = sub, .value = presence, .ty = try_ty });
                                continue;
                            }
                            const local = try self.readField(ty, item.value, @intCast(index), fields[index].ty);
                            try pending.append(self.allocator, .{ .pattern = sub, .value = local, .ty = fields[index].ty });
                        } else {
                            // A field of an open row's remainder: only the
                            // record's descriptor knows where it is.
                            if (record.ext == .none) invariant("a record pattern's field is absent from its type");
                            const field_ty = try self.patternType(sub);
                            const local = try self.localOf(field_ty, .view);
                            try self.emitDyn(local, .{ .field_addr = .{ .base = item.value, .desc = try self.descOf(ty), .field_index = try self.fieldIndex(ty, name) } });
                            try pending.append(self.allocator, .{ .pattern = sub, .value = local, .ty = field_ty });
                        }
                    }
                },
                .list => list_blk: {
                    const list = self.bodies().patternDataOf(item.pattern, .list);
                    break :list_blk try self.testListPattern(item, list.patterns, list.rest, miss, &pending);
                },
                .numeral_literal => {
                    if (self.bodies().literalPatternIsCustom(item.pattern)) {
                        try self.literalPatternGuard(item, miss);
                    } else {
                        const expected = try self.builtinNumeral(self.bodies().numeralLiteral(@backingInt(item.pattern)), item.ty);
                        const matches = try self.closedLocal(.bool);
                        try self.emitLowLevel(matches, .num_is_eq, &.{ item.value, expected });
                        try self.branchOrMiss(matches, miss);
                    }
                },
                .str_literal => {
                    const literal = self.bodies().patternDataOf(item.pattern, .str_literal);
                    if (self.bodies().literalPatternIsCustom(item.pattern)) {
                        try self.literalPatternGuard(item, miss);
                    } else {
                        const expected = try self.strLiteral(self.bodies().text(literal));
                        const matches = try self.closedLocal(.bool);
                        try self.emitLowLevel(matches, .str_is_eq, &.{ item.value, expected });
                        try self.branchOrMiss(matches, miss);
                    }
                },
                .str_interpolation => {
                    const str = self.bodies().patternDataOf(item.pattern, .str_interpolation);
                    // The match binds each captured span as a `Str` view of
                    // the matched string.
                    const str_ty = try self.program.store.primitive(.str);
                    const steps = try self.allocator.alloc(LIR.StrMatchStep, str.steps.span.len);
                    defer self.allocator.free(steps);
                    for (steps, 0..) |*out, step_index| {
                        const str_step = self.bodies().strPatternStep(str.steps, @intCast(step_index));
                        const delimiter = self.bodies().text(str_step.delimiter);
                        const capture: LIR.StrMatchCapture = if (str_step.capture) |capture_pattern| blk: {
                            const local = try self.closedLocal(.str);
                            try pending.append(self.allocator, .{ .pattern = capture_pattern, .value = local, .ty = str_ty });
                            break :blk .{ .view = local };
                        } else .discard;
                        out.* = .{ .capture = capture, .delimiter = .{ .backing = try self.store.insertString(delimiter), .offset = 0, .len = @intCast(delimiter.len) } };
                    }
                    const prefix = self.bodies().text(str.prefix);
                    const then = try self.newHole();
                    try self.emitTerminal(.{ .str_match = .{
                        .source = item.value,
                        .data = try self.store.addStmtRow(LIR.StrMatchData, .{
                            .prefix = .{ .backing = try self.store.insertString(prefix), .offset = 0, .len = @intCast(prefix.len) },
                            .steps = try self.store.addStrMatchSteps(steps),
                            .end = switch (str.end) {
                                .exact => .exact,
                                .tail => .tail,
                            },
                        }),
                        .on_match = then,
                        .on_miss = miss,
                    } });
                    self.hole = then;
                },
                .runtime_error => invariant("an erroneous pattern reached Boxy pattern lowering, which code holding one never reaches"),
            }
        }
    }

    /// A list pattern: the length test (exact, or at least the items' count
    /// with a rest), then each item and the rest's sublist.
    pub fn testListPattern(self: *Builder, item: PatternItem, items: []const PatternId, rest: ?checked.CheckedListRestPattern, miss: CFStmtId, pending: *std.ArrayList(PatternItem)) Allocator.Error!void {
        const store = &self.program.store;
        const list_ty = try self.structuralType(item.ty);
        const elem_ty = switch (store.get(list_ty)) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a list pattern's value is not a List"),
        };
        const u64_ty = try store.primitive(.u64);
        const len = try self.closedLocal(.u64);
        try self.emitListLowLevel(len, .list_len, &.{item.value}, elem_ty, list_ty);
        const count = try self.intValue(items.len, u64_ty);
        const fits = try self.closedLocal(.bool);
        try self.emitLowLevel(fits, if (rest == null) .num_is_eq else .num_is_gte, &.{ len, count });
        try self.branchOrMiss(fits, miss);
        for (items, 0..) |sub, index| {
            const at = if (rest != null and index >= rest.?.index) blk: {
                // An item after the rest counts from the end.
                const from_end = try self.intValue(items.len - index, u64_ty);
                const position = try self.closedLocal(.u64);
                try self.emitLowLevel(position, .num_int_sub_wrap, &.{ len, from_end });
                break :blk position;
            } else try self.intValue(index, u64_ty);
            const elem = try self.localOf(elem_ty, .frame);
            try self.emitListLowLevel(elem, .list_get_unsafe, &.{ item.value, at }, elem_ty, list_ty);
            try pending.append(self.allocator, .{ .pattern = sub, .value = elem, .ty = elem_ty });
        }
        if (rest) |rest_info| if (rest_info.pattern) |rest_pattern| {
            if (self.bodies().patternDataKind(rest_pattern) == .underscore) return;
            const rest_len = try self.closedLocal(.u64);
            try self.emitLowLevel(rest_len, .num_int_sub_wrap, &.{ len, count });
            // `{ len, start }` in field-name order.
            const range_ty = try store.intern(.{ .record = .{ .fields = &.{
                .{ .name = try store.internName("len"), .ty = u64_ty, .kind = .inline_slot },
                .{ .name = try store.internName("start"), .ty = u64_ty, .kind = .inline_slot },
            }, .ext = null } });
            const range = try self.buildStruct(range_ty, &.{ rest_len, try self.intValue(rest_info.index, u64_ty) });
            const sublist = try self.localOf(list_ty, .frame);
            try self.emitListLowLevel(sublist, .list_sublist, &.{ item.value, range }, elem_ty, list_ty);
            try pending.append(self.allocator, .{ .pattern = rest_pattern, .value = sublist, .ty = item.ty });
        };
    }

    /// A list low-level over a list of `elem_ty`: an ordinary low-level for
    /// closed items, the descriptor-carrying form otherwise.
    pub fn emitListLowLevel(self: *Builder, target: LocalId, op: LIR.LowLevel, args: []const LocalId, elem_ty: TypeId, list_ty: TypeId) Allocator.Error!void {
        if (try self.closed(list_ty)) return try self.emitLowLevel(target, op, args);
        const with_desc = try std.mem.concat(self.allocator, LocalId, &.{ args, &.{try self.descOf(elem_ty)} });
        defer self.allocator.free(with_desc);
        try self.emitLinear(.{ .assign_low_level = .{
            .target = target,
            .op = op,
            .rc_effect = try self.store.addRcEffect(op.rcEffect()),
            .extra = try self.store.addStmtRow(LIR.LowLevelExtra, .{ .dyn_elem_desc = true }),
            .args = try self.store.addLocalSpan(with_desc),
            .next = undefined,
        } });
    }

    /// A literal pattern at a type whose literals convert through a method:
    /// the pattern, its own binder, holds the tested value, and the checked
    /// equality against the converted literal decides the match.
    pub fn literalPatternGuard(self: *Builder, item: PatternItem, miss: CFStmtId) Allocator.Error!void {
        try self.binders.put(self.allocator, item.pattern, item.value);
        const matches = try self.lowerNow(.{ .literal_pattern_guard = item.pattern });
        try self.branchOrMiss(matches, miss);
    }

    /// The `Try(value, [MissingField])` of type `try_ty` a presence slot
    /// holds: `Ok` of its payload, or `Err(MissingField)`.
    pub fn presenceTry(self: *Builder, slot: LocalId, slot_ty: TypeId, try_ty: TypeId) Allocator.Error!LocalId {
        const store = &self.program.store;
        const present = try store.internName(@import("layouts.zig").present_label);
        const try_union = try self.structuralType(try_ty);
        const result = try self.localOf(try_ty, .frame);
        const join = self.freshJoin();
        const after = try self.declareMergeJoin(join, result, null);
        const missing_hole = try self.newHole();
        try self.branchOnTag(slot, slot_ty, present, missing_hole);
        const payload = try self.tagPayloadValue(slot, slot_ty, present, 0);
        try self.emitJump(join, try self.buildTag(try_union, try store.internName("Ok"), &.{payload.value}));
        self.hole = missing_hole;
        const err_payload_ty = (try self.closedVariant(try_union, try store.internName("Err"))).payloads[0];
        const missing = try self.buildTag(try self.structuralType(err_payload_ty), try store.internName("MissingField"), &.{});
        try self.emitJump(join, try self.buildTag(try_union, try store.internName("Err"), &.{missing}));
        self.hole = after;
        return result;
    }

    /// Whether a tag union value holds the payload-free tag `label`: the
    /// checker's discriminant-only equality.
    pub fn finishDiscriminantEq(self: *Builder, value_ty: TypeId, label: check.CheckedNames.TagLabelId, negated: bool) Allocator.Error!void {
        const value = self.popValue();
        const name = try self.program.store.internName(self.view.nameStore().tagLabelText(label));
        const ty = try self.structuralType(value_ty);
        const actual = try self.closedLocal(.u32);
        const expected = try self.closedLocal(.u32);
        if (try self.closed(ty)) {
            const tags = switch (self.program.store.get(ty)) {
                .tag_union => |union_ty| self.program.store.tagSpan(union_ty.tags),
                .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a discriminant equality's operand is not a tag union"),
            };
            const variant = for (tags, 0..) |tag, index| {
                if (tag.name == name and tag.payloads.len == 0) break index;
            } else invariant("a discriminant equality's tag is absent from its operand's type");
            const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(ty));
            if (committed.tag == .tag_union) {
                try self.emitLinear(.{ .assign_ref = .{ .target = actual, .op = LIR.RefOp.discriminant(value), .next = undefined } });
            } else {
                try self.emitLinear(.{ .assign_literal = .{ .target = actual, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = undefined } });
            }
            try self.emitLinear(.{ .assign_literal = .{ .target = expected, .value = .{ .i64_literal = .{ .value = @intCast(variant), .layout_idx = .u32 } }, .next = undefined } });
        } else {
            try self.emitDyn(actual, .{ .tag_discriminant = .{ .base = value, .desc = try self.descOf(ty) } });
            try self.assignIndex(expected, try self.tagIndex(ty, name));
        }
        const result = try self.closedLocal(.bool);
        try self.emitLowLevel(result, .num_is_eq, &.{ actual, expected });
        if (!negated) return try self.pushValue(result);
        const flipped = try self.closedLocal(.bool);
        try self.emitLowLevel(flipped, .bool_not, &.{result});
        try self.pushValue(flipped);
    }

    /// A record field access: each segment reads one field of the record
    /// the previous segment produced.
    pub fn finishFieldAccess(self: *Builder, expr_id: ExprId) Allocator.Error!void {
        const access = self.bodies().exprDataOf(expr_id, .field_access);
        var value = self.popValue();
        var record_ty = try self.valueType(access.receiver);
        var misses: std.ArrayList(CFStmtId) = .empty;
        defer misses.deinit(self.allocator);
        const present = try self.program.store.internName(@import("layouts.zig").present_label);
        // A path with a `.?` segment is one flat `Try(value, [MissingField])`,
        // which every exit of the path delivers to one join.
        const segment_count = access.segments.len;
        const optional = for (0..segment_count) |position| {
            if (self.bodies().fieldAccessSegment(access.segments, @intCast(position)).mode == .optional) break true;
        } else false;
        var result_join: ?struct { join: LIR.JoinPointId, after: CFStmtId, result: LocalId } = null;
        if (optional) {
            const result = try self.localOf(try self.exprType(expr_id), .frame);
            const join = self.freshJoin();
            const after = try self.declareMergeJoin(join, result, null);
            result_join = .{ .join = join, .after = after, .result = result };
        }
        for (0..segment_count) |segment_position| {
            const segment = self.bodies().fieldAccessSegment(access.segments, @intCast(segment_position));
            const name = try self.program.store.internName(self.view.nameStore().recordFieldLabelText(segment.field_name));
            const structural = try self.structuralType(record_ty);
            const record = switch (self.program.store.get(structural)) {
                .record => |record| record,
                .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a field access's receiver is not a record"),
            };
            const fields = self.program.store.fieldSpan(record.fields);
            const position = for (fields, 0..) |field, index| {
                if (field.name == name) break index;
            } else null;
            const field_ty = try self.convert(segment.success_ty);
            // The stored type of the field: its value, or for an optional
            // segment its presence slot.
            const slot_ty = switch (segment.mode) {
                .required => field_ty,
                .optional => try self.program.layouts.presenceSlot(field_ty),
            };
            var stored: LocalId = undefined;
            if (record.ext != .none and position == null) {
                // A field of an open row's remainder: only the record's
                // descriptor knows where it is.
                stored = try self.localOf(slot_ty, .view);
                try self.emitDyn(stored, .{ .field_addr = .{ .base = value, .desc = try self.descOf(structural), .field_index = try self.fieldIndex(structural, name) } });
            } else {
                const index = position orelse invariant("a field access's field is absent from its record type");
                const expected_kind: types.FieldKind = switch (segment.mode) {
                    .required => .inline_slot,
                    .optional => .presence_slot,
                };
                if (fields[index].kind != expected_kind) invariant("a field access's mode differs from its field's kind");
                stored = try self.readField(structural, value, @intCast(index), slot_ty);
            }
            switch (segment.mode) {
                .required => value = stored,
                .optional => {
                    // `.?`: a missing field ends the path with an error.
                    const miss = try self.newHole();
                    try self.branchOnTag(stored, slot_ty, present, miss);
                    try misses.append(self.allocator, miss);
                    value = (try self.tagPayloadValue(stored, slot_ty, present, 0)).value;
                },
            }
            record_ty = field_ty;
        }
        const exit = result_join orelse return try self.pushValue(value);
        const join = exit.join;
        const try_union = try self.structuralType(try self.exprType(expr_id));
        const store = &self.program.store;
        const ok = try self.buildTag(try_union, try store.internName("Ok"), &.{value});
        try self.emitJump(join, ok);
        const err_payload_ty = (try self.closedVariant(try_union, try store.internName("Err"))).payloads[0];
        for (misses.items) |miss| {
            self.hole = miss;
            const missing = try self.buildTag(try self.structuralType(err_payload_ty), try store.internName("MissingField"), &.{});
            const err = try self.buildTag(try_union, try store.internName("Err"), &.{missing});
            try self.emitJump(join, err);
        }
        self.hole = exit.after;
        try self.pushValue(exit.result);
    }

    /// The stored types of a record's or tuple's components, by checked field
    /// index.
    pub fn structComponentTypes(self: *Builder, raw_ty: TypeId) Allocator.Error![]TypeId {
        const ty = try self.structuralType(raw_ty);
        return switch (self.program.store.get(ty)) {
            .tuple => |items| try self.allocator.dupe(TypeId, self.program.store.span(items)),
            .record => |record| blk: {
                const fields = self.program.store.fieldSpan(record.fields);
                const out = try self.allocator.alloc(TypeId, fields.len);
                for (fields, out) |field, *slot| slot.* = try self.program.layouts.fieldStorage(field);
                break :blk out;
            },
            .primitive, .empty_record, .tag_union, .list, .box, .nominal, .function, .variable => try self.allocator.alloc(TypeId, 0),
        };
    }

    /// `ty` with its nominal wrappers peeled: a nominal type shares its
    /// backing's representation, so a tag or record of a nominal type is
    /// built and matched at its backing.
    pub fn structuralType(self: *Builder, ty: TypeId) Allocator.Error!TypeId {
        var current = ty;
        while (self.program.store.get(current) == .nominal) current = try self.program.converter().backing(current);
        return current;
    }

    /// Field `field_index` (of type `field_ty`) of the record or tuple
    /// `base` of type `ty`, as a borrowed read.
    pub fn readField(self: *Builder, ty: TypeId, base_local: LocalId, field_index: u32, field_ty: TypeId) Allocator.Error!LocalId {
        const local = try self.localOf(field_ty, if (try self.closed(ty) or self.store.getLocal(base_local).product != .none) .frame else .view);
        try self.readFieldInto(local, ty, base_local, field_index, field_ty);
        return local;
    }

    /// `readField` into `target`.
    pub fn readFieldInto(self: *Builder, target: LocalId, ty: TypeId, base_local: LocalId, field_index: u32, field_ty: TypeId) Allocator.Error!void {
        if (try self.closed(ty)) {
            const base_layout = self.store.getLocal(base_local).layout_idx;
            if (base_layout == .zst) {
                // A zero-sized product has no stored fields. Its field is
                // the same zero-bit value, independent of how the base was
                // produced (including an immutable constant read).
                if (self.store.getLocal(target).layout_idx != .zst) invariant("a zero-sized record has a field with storage");
                return self.emitLinear(.{ .assign_ref = .{ .target = target, .op = LIR.RefOp.local(base_local), .next = undefined } });
            }
            if (self.program.result.layouts.getLayout(base_layout).tag != .struct_) {
                try self.emitLinear(.{ .assign_ref = .{ .target = target, .op = LIR.RefOp.field(base_local, field_index), .next = undefined } });
                return;
            }
            return try self.readSlotInto(target, LIR.RefOp.field(base_local, field_index), field_ty, self.structFieldLayout(base_layout, field_index));
        }
        if (self.store.getLocal(base_local).product != .none) {
            // Independent representation storage permits an ownership take;
            // retaining contents would not keep an interior address alive.
            if (self.store.localDyn(target)) |dyn| {
                if (dyn.storage == .view) self.store.getLocalPtr(target).dyn_storage = .frame;
            }
            return self.emitLinear(.{ .assign_ref = .{ .target = target, .op = LIR.RefOp.field(base_local, field_index), .next = undefined } });
        }
        // A field of an open row ranks among the remainder's fields too, so
        // its position is the instantiation's.
        switch (self.program.store.get(try self.structuralType(ty))) {
            .record => |record| if (record.ext != .none) {
                const name = self.program.store.fieldSpan(record.fields)[field_index].name;
                return try self.emitDyn(target, .{ .field_addr = .{ .base = base_local, .desc = try self.descOf(ty), .field_index = try self.fieldIndex(ty, name) } });
            },
            .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => {},
        }
        try self.emitDyn(target, .{ .field_addr = .{ .base = base_local, .desc = try self.descOf(ty), .field_index = .{ .immediate = field_index } } });
    }

    /// Test that the dynamic tag union `value` holds tag `name`, and queue
    /// its payloads against `args`.
    pub fn testDynamicTag(self: *Builder, nominal_ty: TypeId, name: types.NameId, args: []const PatternId, value: LocalId, miss: CFStmtId, pending: anytype) Allocator.Error!void {
        const store = &self.program.store;
        const ty = try self.structuralType(nominal_ty);
        const union_ty = switch (store.get(ty)) {
            .tag_union => |union_ty| union_ty,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a tag pattern's type is not a tag union"),
        };
        const desc = try self.descOf(ty);
        const actual = try self.closedLocal(.u32);
        try self.emitDyn(actual, .{ .tag_discriminant = .{ .base = value, .desc = desc } });
        const expected = try self.indexLocal(try self.tagIndex(ty, name));
        const matches = try self.closedLocal(.bool);
        try self.emitLowLevel(matches, .num_is_eq, &.{ actual, expected });
        try self.branchOrMiss(matches, miss);
        const tags = store.tagSpan(union_ty.tags);
        const variant = for (tags, 0..) |tag, position| {
            if (tag.name == name and tag.payloads.len == args.len) break position;
        } else invariant("a tag pattern's tag is absent from its type");
        const payload_types = store.span(tags[variant].payloads);
        for (args, payload_types, 0..) |arg, payload_ty, index| {
            const local = try self.localOf(payload_ty, .view);
            try self.readDynamicTagPayloadInto(local, value, desc, variant, @intCast(index), payload_types.len == 1, payload_ty);
            try pending.append(self.allocator, .{ .pattern = arg, .value = local, .ty = payload_ty });
        }
    }

    /// Continue when `cond` is true; otherwise continue at the enclosing
    /// match branch's shared `miss` continuation.
    pub fn branchOrMiss(self: *Builder, cond: LocalId, miss: CFStmtId) Allocator.Error!void {
        const then = try self.newHole();
        const branches = try self.store.addCFSwitchBranches(&.{.{ .value = 1, .body = then }});
        try self.emitTerminal(.{ .switch_stmt = .{ .cond = cond, .branches = branches, .default_branch = miss } });
        self.hole = then;
    }

    // -- Statements --

    pub fn stepStmt(self: *Builder, stmt_id: StatementId) Allocator.Error!void {
        const stmt = self.bodies().statement(stmt_id);
        self.region = stmt.source_region;
        switch (stmt.data) {
            .decl => |decl| {
                // An annotation-only declaration (a method requesting its
                // derivation) has no value, and every use of it resolves to
                // what it requests.
                if (self.bodies().exprDataKind(decl.expr) == .anno_only) return;
                // A local procedure only direct calls reach binds no value.
                if (try self.declareDirectLocalProc(decl.expr)) return;
                // A scheme alias with a generalized scheme binds nothing:
                // each use lowers its right-hand side at the use's
                // instantiation (`lowerAliasUse`). A scheme with no variable
                // is generalized too when the alias's type holds an
                // uncommitted tag tail, which each use copies and may lift
                // (the dispatch scope's `holds_uncommitted_tag_tail`).
                if (self.bodies().binder(decl.pattern).is_scheme_alias) {
                    if (try self.program.localScope(self.module, decl.expr)) |scope_id| {
                        const scheme = try self.localScheme(scope_id);
                        const scope = self.view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)];
                        if (std.debug.runtime_safety) std.debug.assert(scope.holds_uncommitted_tag_tail == try self.program.holdsUncommittedTagTail(self.module, self.bodies().exprType(decl.expr), self.scopeParams(scope_id)));
                        if (!scheme.isEmpty() or scope.holds_uncommitted_tag_tail) return;
                    }
                }
                // A destructuring scheme alias binds nothing either: each
                // use of one of its binders lowers the declaration at the
                // use's instantiation (`lowerDestructuredAliasUse`).
                if (self.bodies().index().isDestructuredAliasDecl(stmt_id)) return;
                // A value that diverges binds nothing.
                if (try self.bodies().exprDiverges(decl.expr, self.inlineExpectMode())) {
                    try self.push(.discard);
                } else {
                    try self.push(.{ .bind = .{ .pattern = decl.pattern, .ty = try self.valueType(decl.expr) } });
                }
                try self.push(.{ .expr = decl.expr });
            },
            .var_ => |var_| {
                if (try self.bodies().exprDiverges(var_.expr, self.inlineExpectMode())) {
                    try self.push(.discard);
                } else {
                    try self.push(.{ .bind = .{ .pattern = var_.pattern, .ty = try self.valueType(var_.expr) } });
                }
                try self.push(.{ .expr = var_.expr });
            },
            .reassign => |reassign| {
                try self.push(.{ .bind = .{ .pattern = reassign.pattern, .ty = try self.valueType(reassign.expr) } });
                try self.push(.{ .expr = reassign.expr });
            },
            .var_uninitialized => |var_| {
                const local = try self.localOf(try self.patternType(var_.pattern), .frame);
                try self.emitLinear(.{ .init_uninitialized = .{ .target = local, .next = undefined } });
                try self.bindPattern(var_.pattern, local, try self.patternType(var_.pattern));
            },
            .while_ => |loop| try self.lowerLoop(@backingInt(stmt_id), loop, true),
            // `while True`: the body runs unconditionally, and only a break
            // (in a breakable loop) leaves it.
            .infinite_loop, .breakable_loop => |loop| try self.lowerLoop(@backingInt(stmt_id), loop, false),
            .for_ => |for_| {
                try self.push(.discard);
                try self.pushForLoop(@backingInt(stmt_id), for_.pattern, for_.expr, for_.body, self.bodies().iteratorForPlan(@backingInt(stmt_id)));
            },
            .break_ => {
                if (self.loops.items.len == 0) invariant("a break outside every loop reached Boxy lowering");
                const loop = &self.loops.items[self.loops.items.len - 1];
                loop.reached = true;
                loop.breaks_leave_reuse = loop.breaks_leave_reuse and self.reuse_available;
                try self.emitJump(loop.join, null);
            },
            .expr => |expr| {
                try self.push(.discard);
                try self.push(.{ .expr = expr });
            },
            // An omitted inline expect evaluates nothing.
            .expect => |cond| switch (self.inlineExpectMode()) {
                .run => {
                    try self.push(.discard);
                    try self.push(.{ .finish_expect = cond });
                    try self.push(.{ .expr = cond });
                },
                .omit => {},
            },
            .crash => |literal| {
                const message = try self.store.insertString(self.bodies().text(literal));
                try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = message } } });
            },
            .runtime_error => {
                const literal = try self.store.insertString("runtime error");
                try self.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal }, .checked_error = true } });
            },
            .dbg => |expr| {
                try self.push(.discard);
                try self.push(.{ .finish_dbg = try self.valueType(expr) });
                try self.push(.{ .expr = expr });
            },
            .import_, .alias_decl, .where_alias_decl, .nominal_decl, .type_anno, .type_var_alias => {},
            .promoted_proc => {},
            // A method declaration checking rejected evaluates nothing.
            .rejected_method_decl => {},
            .return_ => |ret| {
                // The enclosing function returns the value; nothing after the
                // statement is reached.
                try self.push(.ret);
                try self.destination_types.put(self.allocator, ret.expr, self.currentWorker().ret);
                try self.push(.{ .expr = ret.expr });
            },
        }
    }

    /// A condition-driven loop: a head join carrying the loop's mutated
    /// binders, entered first with their current values, and an exit join
    /// carrying them out.
    /// A condition loop, the statement at CIR node `loop_node`.
    pub fn lowerLoop(self: *Builder, loop_node: u32, loop: bodies_mod.ConditionLoop, tests_condition: bool) Allocator.Error!void {
        const binders = try self.bodies().loopMutationBinders(loop_node);
        const exit_merge = try self.beginMerge(binders, .joined);
        const head_merge = try self.beginMerge(binders, .joined);
        const exit = self.freshJoin();
        const head = self.freshJoin();
        const after = try self.declareMergeJoin(exit, null, exit_merge);
        const head_body = try self.declareMergeJoin(head, null, head_merge);
        try self.emitJump(head, null);
        self.store.shapes.loop = true;
        // In the head: binders are the head's parameters.
        self.hole = head_body;
        if (head_merge) |m| try self.enterMerge(m);
        try self.loops.append(self.allocator, .{ .join = exit, .reached = tests_condition });
        try self.push(.end_loop);
        if (exit_merge) |m| try self.push(.{ .enter_merge = m });
        try self.push(.{ .resume_at = after });
        if (tests_condition) {
            try self.push(.{ .loop_test = .{ .body = loop.body, .head = head, .exit = exit } });
            try self.push(.{ .expr = loop.cond });
        } else {
            try self.push(.{ .jump_without_value = head });
            try self.push(.discard);
            try self.push(.{ .expr = loop.body });
        }
    }

    /// A `for` loop, the expression or statement at CIR node `loop_node`.
    pub fn pushForLoop(self: *Builder, loop_node: u32, pattern: PatternId, iterable: ExprId, body: ExprId, plan: ?static_dispatch.IteratorForPlanId) Allocator.Error!void {
        const plan_id = plan orelse invariant("a for loop has no checked iterator plan");
        // A loop whose pattern checking rejected evaluates its iterable,
        // then crashes where it would begin: its pattern binds nothing.
        const item_ty = self.view.view.static_dispatch_plans.iterator_for_plans.items()[@backingInt(plan_id)].item_ty;
        if (try self.program.hasError(self.module, item_ty) or try self.program.hasError(self.module, self.bodies().patternType(pattern))) {
            try self.push(.{ .rejected_for = plan_id });
            try self.push(.{ .expr = iterable });
            return;
        }
        // An iterable or iterator of an erroneous type takes the protocol
        // loop, which evaluates the iterable, then crashes before its
        // iterator is produced; only a loop whose types check runs a chain.
        const iterator_checked = self.view.view.static_dispatch_plans.iterator_for_plans.items()[@backingInt(plan_id)].iterator_ty;
        const iterable_checked = self.bodies().exprType(iterable);
        const types_checked = !try self.program.hasError(self.module, iterator_checked) and
            !try self.program.hasError(self.module, iterable_checked);
        if (types_checked) {
            if (try self.iteratorChain(plan_id)) |chain| {
                try self.push(.{ .unreachable_or_unit = {} });
                try self.push(.{ .for_chain_start = .{ .loop = loop_node, .pattern = pattern, .body = body, .chain = chain } });
                var index = chain.len;
                while (index > 0) {
                    index -= 1;
                    var buffer: [2]ExprId = undefined;
                    const operands = chain[index].operands(&buffer);
                    var operand = operands.len;
                    while (operand > 0) {
                        operand -= 1;
                        try self.push(.{ .expr = operands[operand] });
                    }
                }
                return;
            }
        }
        // A loop over an iterable that is itself the iterator it steps hands
        // its step slot to the call producing the iterable (design.md "Loop
        // Step Slots").
        const iterable_is_iterator = types_checked and
            try self.convert(iterator_checked) == try self.exprType(iterable);
        if (iterable_is_iterator) try self.step_slot_exprs.put(self.allocator, iterable, {});
        try self.push(.{ .unreachable_or_unit = {} });
        try self.push(.{ .for_start = .{ .loop = loop_node, .pattern = pattern, .body = body, .plan = plan_id, .iterable_is_iterator = iterable_is_iterator } });
        try self.push(.{ .expr = iterable });
    }

    /// One producer of a `for` loop's iterable, which the loop runs as a
    /// counter or index loop (design.md "Iterator `for`"): the source,
    /// yielding each item of a list, a string's bytes or an integer range,
    /// then the adapters over it, innermost first. Operands are checked
    /// expressions the loop evaluates in chain order before it starts.
    pub const ChainLayer = union(enum) {
        list: ChainListSource,
        list_rev: ChainListSource,
        str: struct { str: ExprId },
        /// `lower..<upper` or `lower..=upper` over the integer type `item_ty`.
        range: struct { lower: ExprId, upper: ExprId, inclusive: bool, item_ty: TypeId },
        map: struct { transform: ExprId, item_ty: TypeId },
        keep_if: struct { predicate: ExprId },
        drop_if: struct { predicate: ExprId },
        with_index: struct { item_ty: TypeId },
        take_first: struct { count: ExprId },
        drop_first: struct { count: ExprId },

        /// The checked expressions this layer evaluates, in order.
        fn operands(self: ChainLayer, buffer: *[2]ExprId) []const ExprId {
            switch (self) {
                .list, .list_rev => |source| buffer[0] = source.list,
                .str => |source| buffer[0] = source.str,
                .range => |source| {
                    buffer.* = .{ source.lower, source.upper };
                    return buffer[0..2];
                },
                .map => |adapter| buffer[0] = adapter.transform,
                .keep_if => |adapter| buffer[0] = adapter.predicate,
                .drop_if => |adapter| buffer[0] = adapter.predicate,
                .take_first => |adapter| buffer[0] = adapter.count,
                .drop_first => |adapter| buffer[0] = adapter.count,
                .with_index => return buffer[0..0],
            }
            return buffer[0..1];
        }
    };

    pub const ChainListSource = struct { list: ExprId, item_ty: TypeId };

    /// The chain a `for` loop's iterable is, innermost producer first, or
    /// null when the loop takes its steps through the `Iter` protocol. The
    /// plan's `iter` dispatch and every producer call are read from the
    /// checker's `IteratorProducer` stamps on their resolved targets, never
    /// from names or type shapes. A chain ends in a list, a reversed list, a
    /// string's bytes, or a range its loop builds; any other source, or an
    /// operand that diverges, leaves the loop to the protocol.
    fn iteratorChain(self: *Builder, plan_id: static_dispatch.IteratorForPlanId) Allocator.Error!?[]const ChainLayer {
        const plan = self.view.view.static_dispatch_plans.iterator_for_plans.items()[@backingInt(plan_id)];
        const iterable = plan.forLoopSite().iterable;
        var layers: std.ArrayList(ChainLayer) = .empty;
        defer layers.deinit(self.allocator);
        const iterator_item_ty = try self.iteratorItemType(try self.convert(plan.iterator_ty));
        switch (self.dispatchProducer(plan.iter.resolution) orelse return null) {
            .list_iter => try layers.append(self.allocator, .{ .list = .{ .list = iterable, .item_ty = iterator_item_ty } }),
            .list_iter_rev => try layers.append(self.allocator, .{ .list_rev = .{ .list = iterable, .item_ty = iterator_item_ty } }),
            .str_iter_utf8 => try layers.append(self.allocator, .{ .str = .{ .str = iterable } }),
            .range_iter => try layers.append(self.allocator, try self.rangeSource(iterable, iterator_item_ty) orelse return null),
            .iter_identity => {
                var current = iterable;
                walk: while (true) {
                    const call = try self.chainCall(current) orelse return null;
                    const operands = call.operands;
                    switch (call.producer) {
                        .iter_identity => current = operands[0],
                        .list_iter, .list_iter_rev => |tag| {
                            const source: ChainListSource = .{ .list = operands[0], .item_ty = try self.iteratorItemType(try self.exprType(current)) };
                            try layers.append(self.allocator, if (tag == .list_iter) .{ .list = source } else .{ .list_rev = source });
                            break :walk;
                        },
                        .str_iter_utf8 => {
                            try layers.append(self.allocator, .{ .str = .{ .str = operands[0] } });
                            break :walk;
                        },
                        .range_iter => {
                            try layers.append(self.allocator, try self.rangeSource(operands[0], try self.iteratorItemType(try self.exprType(current))) orelse return null);
                            break :walk;
                        },
                        .map => {
                            try layers.append(self.allocator, .{ .map = .{ .transform = operands[1], .item_ty = try self.iteratorItemType(try self.exprType(current)) } });
                            current = operands[0];
                        },
                        .keep_if => {
                            try layers.append(self.allocator, .{ .keep_if = .{ .predicate = operands[1] } });
                            current = operands[0];
                        },
                        .drop_if => {
                            try layers.append(self.allocator, .{ .drop_if = .{ .predicate = operands[1] } });
                            current = operands[0];
                        },
                        .with_index => {
                            try layers.append(self.allocator, .{ .with_index = .{ .item_ty = try self.iteratorItemType(try self.exprType(current)) } });
                            current = operands[0];
                        },
                        .take_first => {
                            try layers.append(self.allocator, .{ .take_first = .{ .count = operands[1] } });
                            current = operands[0];
                        },
                        .drop_first => {
                            try layers.append(self.allocator, .{ .drop_first = .{ .count = operands[1] } });
                            current = operands[0];
                        },
                        .range_exclusive_to, .range_inclusive_to => invariant("an iterator expression is a range constructor, whose result is a range"),
                    }
                }
            },
            .range_exclusive_to, .range_inclusive_to, .map, .keep_if, .drop_if, .with_index, .take_first, .drop_first => invariant("a for loop's iter dispatch resolved to a procedure that does not take its iterable"),
        }
        std.mem.reverse(ChainLayer, layers.items);
        // The operands run before the loop starts, where the producer calls
        // would have run them, so a diverging one is left to the protocol
        // lowering, which handles divergence while evaluating the iterable.
        const mode = self.inlineExpectMode();
        for (layers.items) |layer| {
            var buffer: [2]ExprId = undefined;
            for (layer.operands(&buffer)) |operand| {
                if (try self.bodies().exprDiverges(operand, mode)) return null;
            }
        }
        return try self.program.arena.allocator().dupe(ChainLayer, layers.items);
    }

    /// The range source `expr` builds when it is a stamped integer range
    /// constructor (`lower..<upper` or `lower..=upper`), or null.
    fn rangeSource(self: *Builder, expr: ExprId, item_ty: TypeId) Allocator.Error!?ChainLayer {
        const call = try self.chainCall(expr) orelse return null;
        const inclusive = switch (call.producer) {
            .range_exclusive_to => false,
            .range_inclusive_to => true,
            .iter_identity, .list_iter, .list_iter_rev, .str_iter_utf8, .range_iter, .map, .keep_if, .drop_if, .with_index, .take_first, .drop_first => return null,
        };
        switch (self.program.store.get(item_ty)) {
            .primitive => {},
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("an integer range constructor's items are not a primitive"),
        }
        return .{ .range = .{ .lower = call.operands[0], .upper = call.operands[1], .inclusive = inclusive, .item_ty = item_ty } };
    }

    /// The `IteratorProducer` the checker stamped on the procedure a
    /// dispatch resolves to, or null when it resolves to anything else.
    fn dispatchProducer(self: *Builder, resolution: static_dispatch.CheckedCallResolution) ?static_dispatch.IteratorProducer {
        const table = self.view.view.static_dispatch_plans;
        const node = switch (resolution) {
            .direct_closed, .direct_parametric => |direct| table.evidenceNode(direct.evidence),
            .evidence_dependent, .checked_error, .@"unreachable", .structural, .direct_pending => return null,
        };
        return switch (node.target.kind) {
            .procedure => |procedure| procedure.iterator_producer,
            .local_proc, .structural, .callable_binding => null,
        };
    }

    pub const ChainCall = struct { producer: static_dispatch.IteratorProducer, operands: []const ExprId };

    /// The stamped producer call `expr` is, with its checked operand
    /// expressions (the receiver first), or null for any other expression.
    fn chainCall(self: *Builder, expr: ExprId) Allocator.Error!?ChainCall {
        switch (self.bodies().expr(expr).data) {
            .dispatch_call, .type_dispatch_call => {},
            .numeral, .str, .str_segment, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .closure, .lambda, .binop, .unary_minus, .field_access, .interpolation, .structural_eq, .structural_hash, .method_eq, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => return null,
        }
        const plan_id = self.bodies().dispatchPlan(@backingInt(expr)) orelse invariant("a dispatch had no checked plan");
        const call_plan = self.dispatchPlan(plan_id);
        // A `map` dispatch on a type with a `map` method carries the map
        // result mode, which a direct resolution calls as a value does.
        switch (call_plan.result_mode) {
            .value, .map => {},
            .equality, .hash, .parser_for, .encoder_for, .map_effectful => return null,
        }
        const producer = self.dispatchProducer(call_plan.resolution) orelse return null;
        const operands = call_plan.argsSlice(self.view.view.static_dispatch_plans);
        const exprs = try self.program.arena.allocator().alloc(ExprId, operands.len);
        for (operands, exprs) |operand, *slot| {
            slot.* = switch (operand) {
                .checked_expr => |operand_expr| operand_expr,
                .generated_interpolation_segments, .generated_numeral, .generated_quote, .literal_pattern_value, .literal_pattern_conversion => return null,
            };
        }
        const expected_operands: usize = switch (producer) {
            .iter_identity, .list_iter, .list_iter_rev, .str_iter_utf8, .range_iter, .with_index => 1,
            .range_exclusive_to, .range_inclusive_to, .map, .keep_if, .drop_if, .take_first, .drop_first => 2,
        };
        if (exprs.len != expected_operands) invariant("a stamped iterator producer's checked operand count differs from its definition's");
        return .{ .producer = producer, .operands = exprs };
    }

    /// The item type of the iterator nominal `iterator_ty`: its one
    /// argument.
    fn iteratorItemType(self: *Builder, iterator_ty: TypeId) Allocator.Error!TypeId {
        const args = switch (self.program.store.get(iterator_ty)) {
            .nominal => |nominal| self.program.store.nominalArgs(nominal),
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => invariant("an iterator's type is not the iterator nominal"),
        };
        if (args.len != 1) invariant("the iterator nominal has one argument");
        return args[0];
    }

    /// `lhs op rhs` for an arithmetic `op`, a value of type `ty`.
    fn numOp(self: *Builder, op: LIR.LowLevel, ty: TypeId, lhs: LocalId, rhs: LocalId) Allocator.Error!LocalId {
        const local = try self.localOf(ty, .frame);
        try self.emitLowLevel(local, op, &.{ lhs, rhs });
        return local;
    }

    /// `lhs op rhs` for a comparison `op`, a `Bool`.
    fn numCompare(self: *Builder, op: LIR.LowLevel, lhs: LocalId, rhs: LocalId) Allocator.Error!LocalId {
        const local = try self.closedLocal(.bool);
        try self.emitLowLevel(local, op, &.{ lhs, rhs });
        return local;
    }

    /// Leave the loop through `exit` when `done` holds; continue otherwise.
    fn exitWhen(self: *Builder, done: LocalId, exit: LIR.JoinPointId) Allocator.Error!void {
        const holes = try self.emitBoolSwitch(done);
        self.hole = holes.then;
        try self.emitJump(exit, null);
        self.hole = holes.otherwise;
    }

    /// Continue when `holds`; leave the loop through `exit` otherwise.
    fn exitUnless(self: *Builder, holds: LocalId, exit: LIR.JoinPointId) Allocator.Error!void {
        const holes = try self.emitBoolSwitch(holds);
        self.hole = holes.otherwise;
        try self.emitJump(exit, null);
        self.hole = holes.then;
    }

    /// `for pattern in <chain> { body }`, run as a counter or index loop.
    /// The loop carries the chain's state (a list source's index, a reversed
    /// list's remaining count, a range's next value and, for an inclusive
    /// range, whether it has yielded its upper bound, and each counting
    /// adapter's count) in one tuple. Each iteration steps the source and
    /// runs the adapters over its item, innermost first, exactly as each
    /// producer's step does: a `take_first` at its count is done before the
    /// source steps, a `keep_if`, `drop_if` or `drop_first` skip continues
    /// with the state the inner producers advanced to, and a `with_index`
    /// counter advances only when its item is yielded.
    pub fn forChainStart(self: *Builder, loop_node: u32, pattern: PatternId, body: ExprId, chain: []const ChainLayer) Allocator.Error!void {
        const store = &self.program.store;
        var operand_count: u32 = 0;
        for (chain) |layer| {
            var buffer: [2]ExprId = undefined;
            operand_count += @intCast(layer.operands(&buffer).len);
        }
        const values = try self.popValues(operand_count);
        defer self.allocator.free(values);
        var next_value: usize = 0;

        const Evaluated = union(enum) {
            list: struct { list: LocalId, list_ty: TypeId, item_ty: TypeId, len: LocalId },
            str: struct { str: LocalId, len: LocalId },
            range: struct { upper: LocalId, item_ty: TypeId },
            map: struct { transform: LocalId, fn_ty: TypeId, item_ty: TypeId },
            keep_if: struct { predicate: LocalId, fn_ty: TypeId },
            drop_if: struct { predicate: LocalId, fn_ty: TypeId },
            with_index: struct { item_ty: TypeId },
            take_first,
            drop_first,
        };
        const evaluated = try self.allocator.alloc(Evaluated, chain.len);
        defer self.allocator.free(evaluated);
        // The loop's state tuple: each layer's carried slots, and their
        // initial values.
        var state_types: std.ArrayList(TypeId) = .empty;
        defer state_types.deinit(self.allocator);
        var state_init: std.ArrayList(LocalId) = .empty;
        defer state_init.deinit(self.allocator);
        const slot_of = try self.allocator.alloc(?usize, chain.len);
        defer self.allocator.free(slot_of);
        const u64_ty = try store.primitive(.u64);
        const bool_ty = try store.primitive(.bool);
        for (chain, evaluated, slot_of) |layer, *done, *slot| {
            slot.* = null;
            switch (layer) {
                .list, .list_rev => |source| {
                    const list = values[next_value];
                    next_value += 1;
                    const list_ty = try self.exprType(source.list);
                    const len = try self.closedLocal(.u64);
                    try self.emitListLowLevel(len, .list_len, &.{list}, source.item_ty, list_ty);
                    done.* = .{ .list = .{ .list = list, .list_ty = list_ty, .item_ty = source.item_ty, .len = len } };
                    slot.* = state_types.items.len;
                    try state_types.append(self.allocator, u64_ty);
                    try state_init.append(self.allocator, if (layer == .list) try self.intValue(0, u64_ty) else len);
                },
                .str => {
                    const str = values[next_value];
                    next_value += 1;
                    const len = try self.closedLocal(.u64);
                    try self.emitLowLevel(len, .str_count_utf8_bytes, &.{str});
                    done.* = .{ .str = .{ .str = str, .len = len } };
                    slot.* = state_types.items.len;
                    try state_types.append(self.allocator, u64_ty);
                    try state_init.append(self.allocator, try self.intValue(0, u64_ty));
                },
                .range => |source| {
                    const first = values[next_value];
                    const bound = values[next_value + 1];
                    next_value += 2;
                    done.* = .{ .range = .{ .upper = bound, .item_ty = source.item_ty } };
                    slot.* = state_types.items.len;
                    try state_types.append(self.allocator, source.item_ty);
                    try state_init.append(self.allocator, first);
                    if (source.inclusive) {
                        try state_types.append(self.allocator, bool_ty);
                        try state_init.append(self.allocator, try self.boolValue(false));
                    }
                },
                .map => |adapter| {
                    done.* = .{ .map = .{ .transform = values[next_value], .fn_ty = try self.exprType(adapter.transform), .item_ty = adapter.item_ty } };
                    next_value += 1;
                },
                .keep_if => |adapter| {
                    done.* = .{ .keep_if = .{ .predicate = values[next_value], .fn_ty = try self.exprType(adapter.predicate) } };
                    next_value += 1;
                },
                .drop_if => |adapter| {
                    done.* = .{ .drop_if = .{ .predicate = values[next_value], .fn_ty = try self.exprType(adapter.predicate) } };
                    next_value += 1;
                },
                .with_index => |adapter| {
                    done.* = .{ .with_index = .{ .item_ty = adapter.item_ty } };
                    slot.* = state_types.items.len;
                    try state_types.append(self.allocator, u64_ty);
                    try state_init.append(self.allocator, try self.intValue(0, u64_ty));
                },
                .take_first, .drop_first => {
                    done.* = if (layer == .take_first) .take_first else .drop_first;
                    slot.* = state_types.items.len;
                    try state_types.append(self.allocator, u64_ty);
                    try state_init.append(self.allocator, values[next_value]);
                    next_value += 1;
                },
            }
        }
        std.debug.assert(next_value == values.len);
        const state_ty = try store.intern(.{ .tuple = state_types.items });
        const initial = try self.buildStruct(state_ty, state_init.items);

        const binders = try self.bodies().loopMutationBinders(loop_node);
        const exit_merge = try self.beginMerge(binders, .joined);
        const head_merge = try self.beginMerge(binders, .joined);
        const exit = self.freshJoin();
        const head = self.freshJoin();
        const state = try self.localOf(state_ty, .frame);
        const after = try self.declareMergeJoin(exit, null, exit_merge);
        const head_body = try self.declareMergeJoin(head, state, head_merge);
        try self.emitJump(head, initial);
        self.store.shapes.loop = true;

        self.hole = head_body;
        if (head_merge) |m| try self.enterMerge(m);
        // The state this iteration advances to, slot by slot.
        const current = try self.allocator.alloc(LocalId, state_types.items.len);
        defer self.allocator.free(current);
        for (current, state_types.items, 0..) |*slot, slot_ty, index| slot.* = try self.readField(state_ty, state, @intCast(index), slot_ty);

        // A `take_first` at its count is done before anything steps.
        for (chain, slot_of) |layer, slot| {
            if (layer != .take_first) continue;
            try self.exitWhen(try self.numCompare(.num_is_eq, current[slot.?], try self.intValue(0, u64_ty)), exit);
        }

        // The source's item.
        var item: struct { value: LocalId, ty: TypeId } = undefined;
        const source_slot = slot_of[0].?;
        switch (evaluated[0]) {
            .list => |source| {
                const index = current[source_slot];
                const reversed = chain[0] == .list_rev;
                try self.exitWhen(try self.numCompare(.num_is_eq, index, if (reversed) try self.intValue(0, u64_ty) else source.len), exit);
                const one = try self.intValue(1, u64_ty);
                const at = if (reversed) try self.numOp(.num_int_sub_wrap, u64_ty, index, one) else index;
                const value = try self.localOf(source.item_ty, .frame);
                try self.emitListLowLevel(value, .list_get_unsafe, &.{ source.list, at }, source.item_ty, source.list_ty);
                item = .{ .value = value, .ty = source.item_ty };
                current[source_slot] = if (reversed) at else try self.numOp(.num_int_add_wrap, u64_ty, index, one);
            },
            .str => |source| {
                const index = current[source_slot];
                try self.exitWhen(try self.numCompare(.num_is_eq, index, source.len), exit);
                const value = try self.closedLocal(.u8);
                try self.emitLowLevel(value, .str_get_utf8_byte_unsafe, &.{ source.str, index });
                item = .{ .value = value, .ty = try store.primitive(.u8) };
                current[source_slot] = try self.numOp(.num_int_add_wrap, u64_ty, index, try self.intValue(1, u64_ty));
            },
            .range => |source| {
                // `range_iter_standard` with a step of one: the range yields
                // each value up to its upper bound, and an inclusive one
                // stops after its upper bound rather than stepping past it.
                const value = current[source_slot];
                const inclusive = chain[0].range.inclusive;
                if (inclusive) try self.exitWhen(current[source_slot + 1], exit);
                const within = try self.numCompare(if (inclusive) .num_is_lte else .num_is_lt, value, source.upper);
                try self.exitUnless(within, exit);
                item = .{ .value = value, .ty = source.item_ty };
                current[source_slot] = try self.numOp(.num_int_add_wrap, source.item_ty, value, try self.intValue(1, source.item_ty));
                if (inclusive) current[source_slot + 1] = try self.numCompare(.num_is_eq, value, source.upper);
            },
            .map, .keep_if, .drop_if, .with_index, .take_first, .drop_first => invariant("a chain does not start with a source"),
        }

        // The adapters, innermost first.
        for (evaluated[1..], slot_of[1..]) |layer, slot| {
            switch (layer) {
                .map => |adapter| item = .{ .value = try self.emitErasedCall(adapter.transform, adapter.fn_ty, &.{item.value}, adapter.item_ty), .ty = adapter.item_ty },
                .keep_if, .drop_if => {
                    const predicate, const fn_ty = switch (layer) {
                        .keep_if => |adapter| .{ adapter.predicate, adapter.fn_ty },
                        .drop_if => |adapter| .{ adapter.predicate, adapter.fn_ty },
                        .list, .str, .range, .map, .with_index, .take_first, .drop_first => unreachable, // this prong matches only keep_if and drop_if
                    };
                    const verdict = try self.emitErasedCall(predicate, fn_ty, &.{item.value}, bool_ty);
                    const holes = try self.emitBoolSwitch(verdict);
                    // A rejected item is skipped: the loop continues with the
                    // state the inner producers advanced to.
                    const keeps = layer == .keep_if;
                    self.hole = if (keeps) holes.otherwise else holes.then;
                    try self.emitJump(head, try self.buildStruct(state_ty, current));
                    self.hole = if (keeps) holes.then else holes.otherwise;
                },
                .with_index => |adapter| {
                    const index = current[slot.?];
                    item = .{ .value = try self.buildStruct(adapter.item_ty, &.{ index, item.value }), .ty = adapter.item_ty };
                    current[slot.?] = try self.numOp(.num_int_add_wrap, u64_ty, index, try self.intValue(1, u64_ty));
                },
                .take_first => current[slot.?] = try self.numOp(.num_int_sub_wrap, u64_ty, current[slot.?], try self.intValue(1, u64_ty)),
                .drop_first => {
                    const pending = current[slot.?];
                    const holes = try self.emitBoolSwitch(try self.numCompare(.num_is_eq, pending, try self.intValue(0, u64_ty)));
                    self.hole = holes.otherwise;
                    current[slot.?] = try self.numOp(.num_int_sub_wrap, u64_ty, pending, try self.intValue(1, u64_ty));
                    try self.emitJump(head, try self.buildStruct(state_ty, current));
                    current[slot.?] = pending;
                    self.hole = holes.then;
                },
                .list, .str, .range => invariant("a chain has one source, first"),
            }
        }

        const next_state = try self.buildStruct(state_ty, current);
        try self.bindPattern(pattern, item.value, item.ty);
        try self.loops.append(self.allocator, .{ .join = exit, .reached = true });
        try self.push(.end_loop);
        if (exit_merge) |m| try self.push(.{ .enter_merge = m });
        try self.push(.{ .resume_at = after });
        try self.push(.{ .jump = head });
        try self.push(.{ .push_value = next_state });
        try self.push(.discard);
        try self.push(.{ .expr = body });
    }

    /// `for pattern in iterable { body }`: the iterable's iterator is the
    /// loop's state; each step calls `next` and matches its Done, Skip, or
    /// One tag (design.md "Iterator `for`").
    pub fn forStart(self: *Builder, loop_node: u32, pattern: PatternId, body: ExprId, plan_id: static_dispatch.IteratorForPlanId, iterable_is_iterator: bool) Allocator.Error!void {
        const table = self.view.view.static_dispatch_plans;
        const plan = table.iterator_for_plans.items()[@backingInt(plan_id)];
        const iterable = self.popValue();
        const iterator_ty = try self.convert(plan.iterator_ty);
        const for_site = plan.forLoopSite();
        const step_ty = try self.convert(for_site.step_ty);
        // An iterable that is no iterator itself hands the loop's step slot
        // to the call producing its iterator; one that is hands it to the
        // call producing the iterable (`pushForLoop`).
        const iterator = try self.emitDispatch(plan.iter.resolution, plan.iter.callable_ty, &.{iterable}, iterator_ty, !iterable_is_iterator);

        const binders = try self.bodies().loopMutationBinders(loop_node);
        const exit_merge = try self.beginMerge(binders, .joined);
        const head_merge = try self.beginMerge(binders, .joined);
        const exit = self.freshJoin();
        const head = self.freshJoin();
        const state = try self.localOf(iterator_ty, .frame);
        const after = try self.declareMergeJoin(exit, null, exit_merge);
        const head_body = try self.declareMergeJoin(head, state, head_merge);
        try self.emitJump(head, iterator);
        self.store.shapes.loop = true;

        self.hole = head_body;
        if (head_merge) |m| try self.enterMerge(m);
        const step_value = try self.emitDispatch(plan.next.resolution, plan.next.callable_ty, &.{state}, step_ty, false);
        const names = self.view.nameStore();
        const done = try self.program.store.internName(names.tagLabelText(for_site.step_topology.done_tag));
        const skip = try self.program.store.internName(names.tagLabelText(for_site.step_topology.skip_tag));
        const one = try self.program.store.internName(names.tagLabelText(for_site.step_topology.one_tag));
        const item_name = try self.program.store.internName(names.recordFieldLabelText(for_site.step_topology.item_field));
        const rest_name = try self.program.store.internName(names.recordFieldLabelText(for_site.step_topology.rest_field));

        // Done: leave the loop.
        const not_done_hole = try self.newHole();
        try self.branchOnTag(step_value, step_ty, done, not_done_hole);
        try self.emitJump(exit, null);
        // Skip: continue with its rest.
        self.hole = not_done_hole;
        const one_hole = try self.newHole();
        try self.branchOnTag(step_value, step_ty, skip, one_hole);
        {
            const payload = try self.tagPayloadValue(step_value, step_ty, skip, 0);
            const rest = try self.recordFieldValue(payload.value, payload.ty, rest_name);
            try self.emitJump(head, rest.value);
        }
        // One: bind the item, run the body, continue with its rest.
        self.hole = one_hole;
        const payload = try self.tagPayloadValue(step_value, step_ty, one, 0);
        const item = try self.recordFieldValue(payload.value, payload.ty, item_name);
        const rest = try self.recordFieldValue(payload.value, payload.ty, rest_name);
        try self.bindPattern(pattern, item.value, item.ty);
        try self.loops.append(self.allocator, .{ .join = exit, .reached = true });
        try self.push(.end_loop);
        if (exit_merge) |m| try self.push(.{ .enter_merge = m });
        try self.push(.{ .resume_at = after });
        try self.push(.{ .jump = head });
        try self.push(.{ .push_value = rest.value });
        try self.push(.discard);
        try self.push(.{ .expr = body });
    }

    /// Continue at the next statement when `value` (of `ty`) holds tag
    /// `name`; otherwise continue at `miss`.
    pub fn branchOnTag(self: *Builder, value: LocalId, raw_ty: TypeId, name: types.NameId, miss: CFStmtId) Allocator.Error!void {
        const ty = try self.structuralType(raw_ty);
        const actual = try self.closedLocal(.u32);
        const expected = try self.closedLocal(.u32);
        if (try self.closed(ty)) {
            const variant = try self.closedVariant(ty, name);
            const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(ty));
            if (committed.tag == .tag_union) {
                try self.emitLinear(.{ .assign_ref = .{ .target = actual, .op = LIR.RefOp.discriminant(value), .next = undefined } });
            } else {
                try self.emitLinear(.{ .assign_literal = .{ .target = actual, .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u32 } }, .next = undefined } });
            }
            try self.emitLinear(.{ .assign_literal = .{ .target = expected, .value = .{ .i64_literal = .{ .value = @intCast(variant.index), .layout_idx = .u32 } }, .next = undefined } });
        } else {
            try self.emitDyn(actual, .{ .tag_discriminant = .{ .base = value, .desc = try self.descOf(ty) } });
            try self.assignIndex(expected, try self.tagIndex(ty, name));
        }
        const matches = try self.closedLocal(.bool);
        try self.emitLowLevel(matches, .num_is_eq, &.{ actual, expected });
        try self.branchOrMiss(matches, miss);
    }

    pub const ClosedVariant = struct { index: usize, payloads: []const TypeId };

    pub fn closedVariant(self: *Builder, ty: TypeId, name: types.NameId) Allocator.Error!ClosedVariant {
        const own = switch (self.program.store.get(ty)) {
            .tag_union => |union_ty| for (self.program.store.tagSpan(union_ty.tags)) |tag| {
                if (tag.name == name) break tag;
            } else invariant("a tag test's tag is absent from its type"),
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a tag test's value is not a tag union"),
        };
        return try self.selectVariant(ty, own);
    }

    /// The variant of the closed tag union `ty` that its tag `own` is: the
    /// one with its label and arity, which a checked row lists once.
    pub fn selectVariant(self: *Builder, ty: TypeId, own: types.Tag) Allocator.Error!ClosedVariant {
        const tags = switch (self.program.store.get(ty)) {
            .tag_union => |union_ty| self.program.store.tagSpan(union_ty.tags),
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a tag's type is not a tag union"),
        };
        for (tags, 0..) |tag, index| {
            if (tag.name != own.name or tag.payloads.len != own.payloads.len) continue;
            return .{ .index = index, .payloads = self.program.store.span(tag.payloads) };
        }
        invariant("a tag is absent from its row");
    }

    /// The tag of `ty` with label `name` and `arity` payloads.
    pub fn ownTag(self: *Builder, ty: TypeId, name: types.NameId, arity: usize) types.Tag {
        const union_ty = switch (self.program.store.get(ty)) {
            .tag_union => |union_ty| union_ty,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a tag's type is not a tag union"),
        };
        for (self.program.store.tagSpan(union_ty.tags)) |tag| {
            if (tag.name == name and tag.payloads.len == arity) return tag;
        }
        invariant("a tag is absent from its type");
    }

    pub const TypedValue = struct { value: LocalId, ty: TypeId };

    /// Payload `index` of tag `name` in `value`, which holds that tag.
    pub fn tagPayloadValue(self: *Builder, value: LocalId, raw_ty: TypeId, name: types.NameId, index: u32) Allocator.Error!TypedValue {
        const ty = try self.structuralType(raw_ty);
        if (!try self.closed(ty)) {
            const union_ty = self.program.store.get(ty).tag_union;
            const tags = self.program.store.tagSpan(union_ty.tags);
            const variant = for (tags, 0..) |tag, position| {
                if (tag.name == name) break position;
            } else invariant("a tag payload's tag is absent from its type");
            const payloads = self.program.store.span(tags[variant].payloads);
            const payload_ty = payloads[index];
            const local = try self.localOf(payload_ty, .view);
            try self.readDynamicTagPayloadInto(local, value, try self.descOf(ty), variant, index, payloads.len == 1, payload_ty);
            return .{ .value = local, .ty = payload_ty };
        }
        const variant = try self.closedVariant(ty, name);
        const payload_ty = variant.payloads[index];
        var held: ?LocalId = null;
        return .{ .value = try self.readTagPayload(value, ty, variant.index, variant.payloads, index, &held), .ty = payload_ty };
    }

    /// The committed layout a closed tag union stores variant `variant`'s
    /// payload in.
    pub fn variantPayloadLayout(self: *Builder, union_ty: TypeId, variant: usize) Allocator.Error!layout.Idx {
        const layouts = &self.program.result.layouts;
        const committed = layouts.getLayout(try self.program.layouts.layoutOf(union_ty));
        if (committed.tag != .tag_union) invariant("a stored tag payload's union has no storage");
        return layouts.getTagUnionInfo(committed).variants.get(variant).payload_layout;
    }

    /// Whether a component of type `ty` stored at `slot` is held in a box
    /// the committed layout inserted to break a recursive type.
    pub fn isRecursionBox(self: *Builder, slot: layout.Idx, ty: TypeId) Allocator.Error!bool {
        return try self.program.layouts.isRecursionBox(slot, ty);
    }

    /// `value` (of `ty`) as it is stored at `slot`: boxed when the slot is a
    /// recursion box.
    pub fn intoSlot(self: *Builder, value: LocalId, ty: TypeId, slot: layout.Idx) Allocator.Error!LocalId {
        if (!try self.isRecursionBox(slot, ty)) return value;
        const boxed = try self.closedLocal(slot);
        try self.emitLowLevel(boxed, .box_box, &.{value});
        return boxed;
    }

    /// Read the component at `op`, stored at `slot`, as a value of `ty`:
    /// unboxed when the slot is a recursion box.
    pub fn readSlot(self: *Builder, op: LIR.RefOp, ty: TypeId, slot: layout.Idx) Allocator.Error!LocalId {
        const local = try self.localOf(ty, .frame);
        try self.readSlotInto(local, op, ty, slot);
        return local;
    }

    /// `readSlot` into `target`.
    pub fn readSlotInto(self: *Builder, target: LocalId, op: LIR.RefOp, ty: TypeId, slot: layout.Idx) Allocator.Error!void {
        if (!try self.isRecursionBox(slot, ty)) {
            try self.emitLinear(.{ .assign_ref = .{ .target = target, .op = op, .next = undefined } });
            return;
        }
        const boxed = try self.closedLocal(slot);
        try self.emitLinear(.{ .assign_ref = .{ .target = boxed, .op = op, .next = undefined } });
        try self.emitLowLevel(target, .box_unbox, &.{boxed});
    }

    /// Payload `index` of variant `variant` (with payload types `payloads`)
    /// of the closed tag union `value` of type `union_ty`.
    pub fn readTagPayload(self: *Builder, value: LocalId, union_ty: TypeId, variant: usize, payloads: []const TypeId, index: usize, held: *?LocalId) Allocator.Error!LocalId {
        const local = try self.localOf(payloads[index], .frame);
        try self.readTagPayloadInto(local, value, union_ty, variant, payloads, index, held);
        return local;
    }

    /// `readTagPayload` into `target`. A union whose committed layout has no
    /// storage holds only zero-sized payloads, so its payload is the
    /// zero-sized value of the payload's type and reads nothing.
    ///
    /// `held` is the local that holds all the variant's payloads, once one of
    /// them was read out of it here. Reading the others out of the same one lets
    /// ARC take the union apart (design.md "Field Takes From Dying Aggregates").
    pub fn readTagPayloadInto(self: *Builder, target: LocalId, value: LocalId, union_ty: TypeId, variant: usize, payloads: []const TypeId, index: usize, held: *?LocalId) Allocator.Error!void {
        const committed = self.program.result.layouts.getLayout(try self.program.layouts.layoutOf(union_ty));
        if (committed.tag != .tag_union) {
            if (self.store.getLocal(target).layout_idx != .zst) invariant("a storage-free union has a payload with storage");
            try self.emitLinear(.{ .assign_struct = .{ .target = target, .fields = LIR.LocalSpan.empty(), .next = undefined } });
            return;
        }
        const payload_layout = try self.variantPayloadLayout(union_ty, variant);
        const whole = LIR.RefOp.tagPayloadStruct(value, @intCast(variant), @intCast(variant));
        if (payloads.len == 1) return try self.readSlotInto(target, whole, payloads[0], payload_layout);
        if (payload_layout == .zst) {
            // A variant whose payloads are all zero-sized commits a
            // zero-sized payload struct, which has no stored fields to read:
            // each payload is the zero-sized value of its type, as a field
            // of a zero-sized record is (`readFieldInto`).
            if (self.store.getLocal(target).layout_idx != .zst) invariant("a zero-sized variant payload has a payload with storage");
            try self.emitLinear(.{ .assign_struct = .{ .target = target, .fields = LIR.LocalSpan.empty(), .next = undefined } });
            return;
        }
        const payload_struct = held.* orelse whole: {
            const all = try self.closedLocal(payload_layout);
            try self.emitLinear(.{ .assign_ref = .{ .target = all, .op = whole, .next = undefined } });
            held.* = all;
            break :whole all;
        };
        const field_layout = self.structFieldLayout(payload_layout, @intCast(index));
        try self.readSlotInto(target, LIR.RefOp.field(payload_struct, @intCast(index)), payloads[index], field_layout);
    }

    /// The committed layout of field `index` (by checked field index) of the
    /// struct layout `struct_layout`. Every field of a zero-sized struct is
    /// zero-sized.
    pub fn structFieldLayout(self: *Builder, struct_layout: layout.Idx, index: u32) layout.Idx {
        const layouts = &self.program.result.layouts;
        const committed = layouts.getLayout(struct_layout);
        return switch (committed.tag) {
            .struct_ => layouts.getStructFieldLayoutByOriginalIndex(committed.getStruct().idx, index),
            .zst => .zst,
            .scalar, .box, .box_of_zst, .list, .list_of_zst, .closure, .erased_callable, .tag_union, .ptr, .hole, .dynamic => invariant("a component read names a field of a layout that is neither a struct nor zero-sized"),
        };
    }

    /// Field `name` of the record `value`.
    pub fn recordFieldValue(self: *Builder, value: LocalId, raw_ty: TypeId, name: types.NameId) Allocator.Error!TypedValue {
        const ty = try self.structuralType(raw_ty);
        const record = switch (self.program.store.get(ty)) {
            .record => |record| record,
            .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a record field read's value is not a record"),
        };
        const fields = self.program.store.fieldSpan(record.fields);
        const index = for (fields, 0..) |field, i| {
            if (field.name == name) break i;
        } else invariant("a record field read's field is absent from its type");
        const field_ty = fields[index].ty;
        return .{ .value = try self.readField(ty, value, @intCast(index), field_ty), .ty = field_ty };
    }

    /// Call the target a dispatch resolution names with already-lowered
    /// arguments.
    /// `step_slot` marks a loop's iterator call, which hands the loop's step
    /// slot to a direct callee (`handOnStepSlot`).
    pub fn emitDispatch(self: *Builder, resolution: static_dispatch.CheckedCallResolution, callable_ty: checked.CheckedTypeId, args: []const LocalId, result_ty: TypeId, step_slot: bool) Allocator.Error!LocalId {
        const table = self.view.view.static_dispatch_plans;
        switch (resolution) {
            .direct_closed, .direct_parametric => |direct| {
                const node_id = table.evidenceSource(direct.evidence);
                const node = table.evidenceNode(node_id);
                if (node.target.kind == .local_proc) {
                    const fn_ty = try self.dispatchCallable(resolution, callable_ty);
                    return try self.emitErasedCall(try self.localMethodValue(node_id, fn_ty), fn_ty, args, result_ty);
                }
                if (node.target.kind == .callable_binding) {
                    const fn_ty = try self.dispatchCallable(resolution, callable_ty);
                    const binding = self.program.callableEvalBinding(node.target.kind.callable_binding);
                    return try self.emitErasedCall(try self.callableEvalValueAt(binding, fn_ty, .{ .dispatch = node_id }), fn_ty, args, result_ty);
                }
                const callee = try self.methodTargetWorker(node.target);
                const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                const call_fn = try self.dispatchCallable(resolution, callable_ty);
                // Reached through a procedure alias, the target takes the
                // instantiation the call's callable type gives it.
                const instance = if (node.instantiation == .alias) try self.aliasTargetInstance(node, callee, .{ .node = node_id }) else switch (node.nested) {
                    .resolved => try self.callInstanceAt(callee, subst, table.nestedEvidence(node), call_fn, .{ .node = node_id }),
                    .from_callable => try self.callableDerivedInstance(callee, subst, call_fn),
                    .recursive => invariant("a recursive dispatch's evidence was read from its own node, not the one it repeats"),
                    .through_alias => invariant("alias-scope evidence accompanies only an alias instantiation"),
                };
                defer self.allocator.free(instance.hidden);
                var worker_id = try self.program.directCallTarget(callee, instance.bound);
                const slot = if (step_slot) try self.handOnStepSlot(&worker_id, instance.ret, instance.hidden) else null;
                const call_args = try self.callArgs(args, worker_id, instance.hidden);
                defer self.allocator.free(call_args);
                const all = if (slot) |local| try std.mem.concat(self.allocator, LocalId, &.{ call_args, &.{local} }) else try self.allocator.dupe(LocalId, call_args);
                defer self.allocator.free(all);
                const target = try self.localOf(instance.ret, .frame);
                const arg_types = switch (self.program.store.get(call_fn)) {
                    .function => |function| try self.allocator.dupe(TypeId, self.program.store.span(function.args)),
                    .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a dispatched call's callable type is not a function type"),
                };
                defer self.allocator.free(arg_types);
                try self.emitWorkerCall(target, worker_id, 0, arg_types, all);
                return try self.adaptValue(target, instance.ret, result_ty);
            },
            .evidence_dependent => |dependent| {
                const fn_ty = try self.scopeInterface(dependent.index);
                return try self.emitErasedCall(try self.materialize(try self.scopeDictionary(dependent.index)), fn_ty, args, result_ty);
            },
            .checked_error, .@"unreachable" => {
                try self.emitDispatchCrash(if (resolution == .checked_error) .checked_error else .unreachable_value);
                return try self.localOf(result_ty, .frame);
            },
            .structural => invariant("an iterator dispatch resolved to a structural derivation, which no iterator method has"),
            .direct_pending => invariant("a checked module holds a pending dispatch resolution"),
        }
    }

    pub fn loopTest(self: *Builder, body: ExprId, head: LIR.JoinPointId, exit: LIR.JoinPointId) Allocator.Error!void {
        const holes = try self.emitBoolSwitch(self.popValue());
        self.hole = holes.otherwise;
        try self.emitJump(exit, null);
        self.hole = holes.then;
        try self.push(.{ .jump_without_value = head });
        try self.push(.discard);
        try self.push(.{ .expr = body });
    }

    /// Bind a parameter's, `var`'s or loop's pattern to `value`.
    /// Destructuring binds through the same tests a match uses; a value the
    /// pattern does not cover fails as an unmatched value does.
    pub fn bindPattern(self: *Builder, pattern_id: PatternId, value: LocalId, ty: TypeId) Allocator.Error!void {
        const miss = try self.store.addCFStmt(try Match.ComptimeFailure.terminal(null, self.store), self.origin(.lowering_glue));
        try self.testPattern(pattern_id, value, ty, miss);
    }
};
