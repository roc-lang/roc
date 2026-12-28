//! Which type variables a method choice that is still open can decide
//! (design.md "Exhaustiveness Waits For Pending Method Choices"), and which
//! ones a caller, an open literal or an argument of a function can still pin
//! (design.md "Ambiguity Judgment Asks What Reaches A Receiver").
//!
//! A choice decides every variable its method's signature reaches. The index
//! keeps, for each type class, the choices whose signatures reach it, and
//! brings that up to date with what changed since it was last asked: the
//! choices the module gained, and the classes that gained content or joined
//! another (`types.Store.trackClass`). A question then costs what the choices
//! on one class cost, however many choices are open in the module.

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const types_mod = @import("types");
const ModuleEnv = @import("can").ModuleEnv;

const Allocator = std.mem.Allocator;
const Store = types_mod.Store;
const Var = types_mod.Var;
const Rank = types_mod.Rank;
const Content = types_mod.Content;
const ClassIdx = types_mod.store.ClassIdx;
const Constraints = types_mod.StaticDispatchConstraint.SafeList.Range;
const OptionalU32 = collections.OptionalU32;
const literal_defaulting = types_mod.literal_defaulting;

const PendingChoices = @This();

/// Append the parts of a type that is no variable: its components, and with
/// `scope` the solver-only dependencies of its effects and field kinds.
pub fn appendParts(store: *const Store, gpa: Allocator, content: Content, parts: *std.ArrayListUnmanaged(Var), comptime scope: bool) Allocator.Error!void {
    switch (content) {
        .flex, .rigid, .err, .field_presence => {},
        .alias => |alias| {
            try parts.appendSlice(gpa, store.sliceAliasArgs(alias));
            try parts.append(gpa, store.getAliasBackingVar(alias));
        },
        .structure => |flat| switch (flat) {
            .empty_record, .empty_tag_union => {},
            .tuple => |tuple| try parts.appendSlice(gpa, store.sliceVars(tuple.elems)),
            .nominal_type => |nominal| try parts.appendSlice(gpa, store.sliceNominalArgs(nominal)),
            .fn_pure, .fn_effectful, .fn_unbound => |func| {
                try parts.appendSlice(gpa, store.sliceVars(func.args));
                try parts.append(gpa, func.ret);
                if (scope) try parts.appendSlice(gpa, store.sliceVars(func.effect_deps));
            },
            .record => |record| {
                for (store.getRecordFieldsSlice(record.fields).items(.presence)) |presence| {
                    try parts.append(gpa, presence.typeVar());
                    if (scope) if (presence.presenceVar()) |kind| try parts.append(gpa, kind);
                }
                try parts.append(gpa, record.ext);
            },
            .tag_union => |tag_union| {
                for (store.getTagsSlice(tag_union.tags).items(.args)) |args| try parts.appendSlice(gpa, store.sliceVars(args));
                try parts.append(gpa, tag_union.ext);
            },
        },
    }
}

/// How many of the parts `appendParts` appends first are the arguments of an
/// alias. An alias is transparent to a caller, so an argument its backing does
/// not mention is no part of the type for one.
fn aliasArgCount(store: *const Store, content: Content) usize {
    return switch (content) {
        .alias => |alias| store.sliceAliasArgs(alias).len,
        .flex, .rigid, .structure, .field_presence, .err => 0,
    };
}

/// The static-dispatch constraints of a type variable.
pub fn constraintsOf(content: Content) ?Constraints {
    return switch (content) {
        .flex => |flex| flex.constraints,
        .rigid => |rigid| rigid.constraints,
        .alias, .structure, .field_presence, .err => null,
    };
}

/// Whose choices a question asks about.
pub const Scope = union(enum) {
    /// Every open choice.
    any,
    /// The choices the scopes enclosing the one at this rank make.
    enclosing: Rank,

    pub fn includes(self: Scope, receiver_rank: Rank) bool {
        return switch (self) {
            .any => receiver_rank != .generalized,
            .enclosing => |rank| receiver_rank != .generalized and @backingInt(receiver_rank) < @backingInt(rank),
        };
    }
};

/// A method choice. One on a constraint a type variable carries is open for as
/// long as the variable stays one; the checker says when any other is made.
const Choice = struct {
    /// The method's function type.
    fn_var: Var,
    source: Source,
    /// The choice was made, or `reissue` gave it another record.
    retired: bool = false,
    /// It converts a literal.
    literal: bool = false,

    const Source = union(enum) {
        /// The constraint at `position` of the class of `receiver`.
        constraint: struct { receiver: NodeIdx, position: u32 },
        /// A requirement a use copied and holds apart from its receiver
        /// (`Check.instantiation_dispatchers`).
        copied: u32,
        /// The receiver of such a requirement, or any other class that a
        /// choice outside its signature decides.
        copied_receiver: u32,
        /// A requirement that waits in a scope's queue to be related there, and
        /// its receiver.
        waiting: WaitingIdx,
        waiting_receiver: WaitingIdx,
        /// A generated-codec relation parked for the module's final pass.
        parked,
        /// No choice of a method: the type of a parameter of the lambda with
        /// this index (`Check.checked_lambda_params`).
        lambda_param: u32,
    };
};

/// What can pin a variable without the scope that is being judged.
pub const Pinned = enum {
    /// A caller, through the types the question was asked for.
    interface,
    /// A caller, or the default of a literal of the definition.
    interface_or_literal,
    /// An argument of a lambda of the definition.
    lambda_param,
};

/// A requirement that waits in the queue of the scope `env`.
const Waiting = struct { env: u32, receiver: Var, open: bool = true };
/// A requirement that waits, in the order the index learned of them.
pub const WaitingIdx = enum(u32) { _ };

const NodeIdx = enum(u32) { _ };
const ChoiceIdx = enum(u32) { _ };

/// What the index knows of one type class. A class without a node is reached
/// by no choice, or can hold no variable.
const Node = struct {
    class: ClassIdx,
    /// The class's content when its parts were last told of its choices.
    content: Content,
    /// The node of the class this one's joined.
    joined: collections.OptionalId(NodeIdx) = .none,
    /// The choices that reach the class, and the lambda parameters that do.
    /// A choice on one of the class's own constraints reaches the class through
    /// its method's receiver, which tells nothing of what else reaches the
    /// class, so those are in a list of their own, `own_reached_by`. One in
    /// `reached_by` whose receiver came to be this class goes there when a
    /// question meets it.
    ///
    /// The ones `pins` asks about, which reach the class directly from another
    /// class's constraint, come before the others in `reached_by`, so that
    /// question does not read the others.
    reached_by: Chain = .{},
    own_reached_by: Chain = .{},
    params: Chain = .{},
    /// At least one more than the index of every lambda in `params`.
    params_end: u32 = 0,
    /// The choices on the constraints the class carries, in their order.
    own: std.ArrayListUnmanaged(ChoiceIdx) = .empty,
    constraints: Constraints = .empty(),
    /// How many of `own` convert a literal, and one more than the index of the
    /// last literal of the class (`Check.open_literal_vars`).
    own_literals: u32 = 0,
    literals_end: u32 = 0,
    /// The checker recorded the class as a receiver (`Check.ambiguity_candidates`).
    receiver: bool = false,
    /// The class changed since its parts were last told of its choices.
    changed: bool = false,
    /// The content of a class that joined this one since, when it had parts.
    joined_content: ?Content = null,
    /// Classes of different shapes joined this one since.
    joined_shapes: bool = false,
    mark: u32 = 0,
    /// The question whose own types reach the class, or name it as a receiver.
    deferred_reach: u32 = 0,
    asked_receiver: u32 = 0,
    /// The question whose interfaces reach the class (`askPins`), and the
    /// answers for the class to the last one of each kind of `Pinned`.
    interface_reach: u32 = 0,
    pinned: [std.enums.values(Pinned).len]Answer = @splat(.{ .round = 0, .decided = false }),
    /// The question whose walk forward (`Forward`) last reached the class, for
    /// each kind of walk.
    walked: [std.enums.values(ForwardKind).len]u32 = @splat(0),
    /// The last answer for this class for each kind of `Scope`, which holds
    /// while `Answer.round` is that scope's.
    answers: [2]Answer = @splat(.{ .round = 0, .decided = false }),

    const Answer = struct { round: u32, decided: bool };
};

/// A list in `reaches`.
const Chain = struct { first: OptionalU32 = .none, last: OptionalU32 = .none, count: u32 = 0 };

/// A choice that reaches a class. It does so `directly` unless it reaches the
/// class through nothing but arguments of aliases. One is `superseded` when
/// another entry of the class's list records the same choice.
const Reach = struct { choice: ChoiceIdx, next: OptionalU32, directly: bool, superseded: bool = false };
const Step = struct { var_: Var, choice: ChoiceIdx, directly: bool = true };
const Join = struct { node: NodeIdx, choice: ChoiceIdx, directly: bool };
const Frame = struct { node: NodeIdx, previous: OptionalU32 = .none, next: OptionalU32 };
const Member = struct { node: NodeIdx, choice: ChoiceIdx };

nodes: std.ArrayListUnmanaged(Node) = .empty,
node_by_class: std.ArrayListUnmanaged(collections.OptionalId(NodeIdx)) = .empty,
choices: std.ArrayListUnmanaged(Choice) = .empty,
reaches: std.ArrayListUnmanaged(Reach) = .empty,
/// Where in `reaches` each choice is for each class it reaches.
members: std.AutoHashMapUnmanaged(Member, u32) = .empty,
/// How much of the checker's own lists the index has taken in.
receivers_taken: usize = 0,
copied_taken: usize = 0,
parked_taken: usize = 0,
literals_taken: Taken = .{},
lambdas_taken: Taken = .{},
waiting: std.ArrayListUnmanaged(Waiting) = .empty,
/// The scope whose queue the question is about, and the last one named.
env: u32 = 0,
last_env: u32 = 0,
/// The choices whose signatures may be deferred copies nothing has linked yet.
unlinked: std.ArrayListUnmanaged(ChoiceIdx) = .empty,
/// Classes a choice still has to be recorded on, with their parts.
steps: std.ArrayListUnmanaged(Step) = .empty,
/// The choices that reached a class which joined another, by the other's node.
joins: std.ArrayListUnmanaged(Join) = .empty,
changed_nodes: std.ArrayListUnmanaged(NodeIdx) = .empty,
frames: std.ArrayListUnmanaged(Frame) = .empty,
visited: std.ArrayListUnmanaged(NodeIdx) = .empty,
parts: std.ArrayListUnmanaged(Var) = .empty,
last_mark: u32 = 0,
/// The question being asked, and whether types of its own bear on it.
scope: Scope = .any,
question: u32 = 0,
question_has_types: bool = false,
/// The round whose answers `Node.answers` may repeat, for each kind of `Scope`.
rounds: [2]u32 = @splat(1),
/// The last question about what can pin a variable, and the definition's first
/// literal and lambda.
pin_question: u32 = 0,
first_literal: usize = 0,
first_lambda: usize = 0,
/// How often the index has taken in changed classes, and the count the last
/// question of each kind was asked at.
class_changes: u32 = 0,
pins_asked_at: u32 = 0,
relations_asked_at: u32 = 0,
/// The last question about what requirement relations reach (`askRelations`).
relation_question: u32 = 0,
/// The relations' receivers, each once, and the index of each.
relation_receivers: std.ArrayListUnmanaged(Var) = .empty,
relation_receiver_index: std.AutoHashMapUnmanaged(ClassIdx, u32) = .empty,
/// The classes the relations' own types reach, for the relations of each
/// receiver and for all of them.
relation_sources: std.AutoHashMapUnmanaged(RelationNode, void) = .empty,
relation_answers: std.AutoHashMapUnmanaged(RelationNode, bool) = .empty,
relations: std.ArrayListUnmanaged(Relation) = .empty,
/// The classes the walk forward from the relations of each receiver reached.
relation_walked: std.AutoHashMapUnmanaged(RelationNode, void) = .empty,
/// The walks forward from what the last questions start from.
forward: [std.enums.values(ForwardKind).len]Forward = @splat(.{}),
/// The interfaces the last question about pins names, and the ends of the
/// checker's literals and lambdas when it was asked.
pin_interfaces: std.ArrayListUnmanaged(Var) = .empty,
literals_end: usize = 0,
lambdas_end: usize = 0,
/// The names that make a requirement a literal's conversion.
literal_idents: ?literal_defaulting.LiteralMethodIdents = null,
/// How many recorded facts the index has read or written.
test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

pub fn deinit(self: *PendingChoices, gpa: Allocator) void {
    for (self.nodes.items) |*node| node.own.deinit(gpa);
    self.nodes.deinit(gpa);
    self.node_by_class.deinit(gpa);
    self.choices.deinit(gpa);
    self.reaches.deinit(gpa);
    self.members.deinit(gpa);
    self.waiting.deinit(gpa);
    self.unlinked.deinit(gpa);
    self.steps.deinit(gpa);
    self.joins.deinit(gpa);
    self.visited.deinit(gpa);
    self.changed_nodes.deinit(gpa);
    self.frames.deinit(gpa);
    self.parts.deinit(gpa);
    self.relation_receivers.deinit(gpa);
    self.relation_receiver_index.deinit(gpa);
    self.relation_sources.deinit(gpa);
    self.relation_answers.deinit(gpa);
    self.relations.deinit(gpa);
    self.relation_walked.deinit(gpa);
    for (&self.forward) |*walk| walk.pending.deinit(gpa);
    self.pin_interfaces.deinit(gpa);
    self.literals_taken.gaps.deinit(gpa);
    self.lambdas_taken.gaps.deinit(gpa);
}

/// How much of a list of the checker the index has taken in. A definition
/// needs only the entries from its own first one on, so the ones before it are
/// left as a gap until a definition that they belong to asks.
const Taken = struct {
    end: usize = 0,
    gaps: std.ArrayListUnmanaged(Range) = .empty,

    const Range = struct { start: usize, end: usize };

    /// The next entries to take in for a question that needs the ones from
    /// `start` to `end`, the end of the list.
    fn next(self: *Taken, gpa: Allocator, start: usize, end: usize) Allocator.Error!?Range {
        std.debug.assert(self.end <= end);
        if (self.gaps.getLastOrNull()) |gap| {
            if (gap.end > start) {
                const from = @max(gap.start, start);
                if (from == gap.start) {
                    self.gaps.items.len -= 1;
                } else self.gaps.items[self.gaps.items.len - 1].end = from;
                return .{ .start = from, .end = gap.end };
            }
        }
        if (self.end < start) try self.gaps.append(gpa, .{ .start = self.end, .end = start });
        const from = @max(self.end, start);
        self.end = end;
        return if (from < end) .{ .start = from, .end = end } else null;
    }
};

inline fn work(self: *PendingChoices) void {
    if (builtin.is_test) self.test_work += 1;
}

inline fn nodeAt(self: *PendingChoices, idx: NodeIdx) *Node {
    return &self.nodes.items[@backingInt(idx)];
}

inline fn choiceAt(self: *PendingChoices, idx: ChoiceIdx) *Choice {
    return &self.choices.items[@backingInt(idx)];
}

fn liveNode(self: *PendingChoices, idx: NodeIdx) NodeIdx {
    var root = idx;
    while (self.nodeAt(root).joined.get()) |next| root = next;
    var at = idx;
    while (self.nodeAt(at).joined.get()) |next| {
        self.nodeAt(at).joined = .some(root);
        at = next;
    }
    return root;
}

fn nodeOfClass(self: *const PendingChoices, class: ClassIdx) ?NodeIdx {
    const index: u32 = @backingInt(class);
    return if (index < self.node_by_class.items.len) self.node_by_class.items[index].get() else null;
}

fn setNodeOfClass(self: *PendingChoices, gpa: Allocator, class: ClassIdx, node: collections.OptionalId(NodeIdx)) Allocator.Error!void {
    const index: u32 = @backingInt(class);
    if (index >= self.node_by_class.items.len) try self.node_by_class.appendNTimes(gpa, .none, index + 1 - self.node_by_class.items.len);
    self.node_by_class.items[index] = node;
}

/// Whether a class holding `content` can hold a variable, or come to.
fn canHoldVariable(store: *const Store, content: Content, frozen: bool) bool {
    if (frozen) return false;
    return switch (content) {
        .flex, .rigid, .alias => true,
        .err, .field_presence => false,
        // No relation gives a nominal type arguments it does not have.
        .structure => |flat| flat != .nominal_type or store.sliceNominalArgs(flat.nominal_type).len != 0,
    };
}

/// The node of `var_`'s class, with the choices on the class's constraints
/// recorded, or null when the class can hold no variable.
fn nodeFor(self: *PendingChoices, gpa: Allocator, store: *Store, var_: Var) Allocator.Error!?NodeIdx {
    const resolved = store.resolveVar(var_);
    if (self.nodeOfClass(resolved.desc_idx)) |node| return node;
    if (!canHoldVariable(store, resolved.desc.content, resolved.desc.flags.frozen)) return null;
    const idx: NodeIdx = @fromBackingInt(@intCast(self.nodes.items.len));
    try self.nodes.append(gpa, .{ .class = resolved.desc_idx, .content = resolved.desc.content });
    try self.setNodeOfClass(gpa, resolved.desc_idx, .some(idx));
    try store.trackClass(.method_choices, resolved.desc_idx);
    if (constraintsOf(resolved.desc.content)) |constraints| try self.takeConstraints(gpa, store, idx, constraints);
    return idx;
}

fn addChoice(self: *PendingChoices, gpa: Allocator, fn_var: Var, source: Choice.Source) Allocator.Error!ChoiceIdx {
    const idx: ChoiceIdx = @fromBackingInt(@intCast(self.choices.items.len));
    try self.choices.append(gpa, .{ .fn_var = fn_var, .source = source });
    try self.steps.append(gpa, .{ .var_ = fn_var, .choice = idx });
    return idx;
}

/// Match the choices on the class of `node` to `constraints`, the ones the
/// class now carries. A list that only gained constraints at its end keeps the
/// choices it had.
fn takeConstraints(self: *PendingChoices, gpa: Allocator, store: *const Store, idx: NodeIdx, constraints: Constraints) Allocator.Error!void {
    const node = self.nodeAt(idx);
    const now = store.sliceStaticDispatchConstraints(constraints);
    const extended = constraints.start == node.constraints.start and now.len >= node.own.items.len;
    var kept: usize = if (extended) node.own.items.len else 0;
    if (!extended) {
        while (kept < node.own.items.len and kept < now.len) : (kept += 1) {
            self.work();
            if (self.choiceAt(node.own.items[kept]).fn_var != now[kept].fn_var) break;
        }
        for (node.own.items[kept..]) |choice| {
            self.choiceAt(choice).retired = true;
            if (self.choiceAt(choice).literal) node.own_literals -= 1;
        }
        node.own.shrinkRetainingCapacity(kept);
    }
    node.constraints = constraints;
    for (now[kept..], kept..) |constraint, position| {
        self.work();
        const choice = try self.addChoice(gpa, constraint.fn_var, .{ .constraint = .{ .receiver = idx, .position = @intCast(position) } });
        try self.nodeAt(idx).own.append(gpa, choice);
        if (literal_defaulting.constraintLiteralKind(self.literal_idents.?, constraint) != null) {
            self.choiceAt(choice).literal = true;
            self.nodeAt(idx).own_literals += 1;
        }
        if (self.nodeAt(idx).receiver) try self.unlinked.append(gpa, choice);
    }
}

fn retireOwn(self: *PendingChoices, idx: NodeIdx) void {
    const node = self.nodeAt(idx);
    for (node.own.items) |choice| self.choiceAt(choice).retired = true;
    node.own.clearRetainingCapacity();
    node.own_literals = 0;
    node.constraints = .empty();
}

/// Record a receiver whose method choice may be open.
fn addReceiver(self: *PendingChoices, gpa: Allocator, store: *Store, var_: Var) Allocator.Error!void {
    const resolved = store.resolveVar(var_);
    if (resolved.desc.rank == .generalized) return;
    const constraints = constraintsOf(resolved.desc.content) orelse return;
    if (constraints.len() == 0) return;
    const idx = (try self.nodeFor(gpa, store, var_)).?; // a variable's class always has a node
    if (self.nodeAt(idx).receiver) return;
    self.nodeAt(idx).receiver = true;
    self.forgetAnswers();
    try self.unlinked.appendSlice(gpa, self.nodeAt(idx).own.items);
}

fn forgetAnswers(self: *PendingChoices) void {
    for (&self.rounds) |*round| round.* += 1;
}

/// Start the answers for `scope` anew: something they depend on that the index
/// does not follow, such as a variable's rank, may have changed.
pub fn beginRound(self: *PendingChoices, scope: std.meta.Tag(Scope)) void {
    self.rounds[@backingInt(scope)] += 1;
}

fn hasParts(content: Content) bool {
    return switch (content) {
        .flex, .rigid, .err, .field_presence => false,
        .alias => true,
        .structure => |flat| flat != .empty_record and flat != .empty_tag_union,
    };
}

/// Whether a class that held `old` and now holds `new` still reaches what the
/// parts of `old` reached. Relating two types of one shape relates their
/// parts; a type lifted into a nominal one reaches that one's arguments.
fn keepsParts(old: Content, new: Content) bool {
    if (!hasParts(old)) return true;
    return switch (old) {
        .flex, .rigid, .err, .field_presence => true,
        .alias => |alias| new == .alias and std.meta.eql(alias.ident, new.alias.ident),
        .structure => |flat| new == .structure and switch (flat) {
            .fn_pure, .fn_effectful, .fn_unbound => switch (new.structure) {
                .fn_pure, .fn_effectful, .fn_unbound => true,
                .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => false,
            },
            .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => std.meta.activeTag(flat) == std.meta.activeTag(new.structure),
        },
    };
}

/// Take in what changed in the types.
fn updateClasses(self: *PendingChoices, checker: anytype) Allocator.Error!void {
    if (self.literal_idents == null) self.literal_idents = checker.literalMethodIdents();
    try self.takeClassEvents(checker.gpa, checker.types);
    try self.recordReaches(checker.gpa, checker.types);
}

/// Take in what changed in the types and the module's choices.
fn update(self: *PendingChoices, checker: anytype) Allocator.Error!void {
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    try self.updateClasses(checker);
    const receivers = checker.ambiguity_candidates.items;
    for (receivers[self.receivers_taken..]) |candidate| {
        self.work();
        try self.addReceiver(gpa, store, candidate.var_);
    }
    self.receivers_taken = receivers.len;
    const copied = checker.instantiation_dispatchers.items;
    for (copied[self.copied_taken..], self.copied_taken..) |dispatcher, index| {
        self.work();
        if (dispatcher.source != .scheme_requirement or dispatcher.deferred_enqueued) continue;
        _ = try self.addChoice(gpa, dispatcher.dispatcher_var, .{ .copied_receiver = @intCast(index) });
        for (store.sliceStaticDispatchConstraints(dispatcher.constraints)) |constraint| {
            try self.unlinked.append(gpa, try self.addChoice(gpa, constraint.fn_var, .{ .copied = @intCast(index) }));
        }
    }
    self.copied_taken = copied.len;
    const parked = checker.final_codec_dispatch_constraints.items;
    for (parked[self.parked_taken..]) |codec| {
        self.work();
        _ = try self.addChoice(gpa, codec.dispatcher_var, .parked);
        _ = try self.addChoice(gpa, codec.constraint.fn_var, .parked);
    }
    self.parked_taken = parked.len;
    try self.recordReaches(gpa, store);
}

/// The module's final pass made the choice of every parked relation.
pub fn releaseParked(self: *PendingChoices) void {
    if (self.parked_taken == 0) return;
    self.parked_taken = 0;
    for (self.choices.items) |*choice| {
        if (choice.source == .parked) choice.retired = true;
    }
    self.forgetAnswers();
}

fn takeClassEvents(self: *PendingChoices, gpa: Allocator, store: *Store) Allocator.Error!void {
    const events = store.classEvents(.method_choices);
    if (events.len == 0) return;
    self.class_changes += 1;
    for (events) |event| {
        self.work();
        switch (event) {
            .changed => |class| if (self.nodeOfClass(class)) |node| try self.noteChanged(gpa, node),
            // What reached the class through that variable no longer does.
            .left => |left| if (self.nodeOfClass(left.class)) |node| try self.reissueReaching(gpa, node),
            .merged => |merge| try self.joinNodes(gpa, merge.from, merge.into),
            .freed => |class| if (self.nodeOfClass(class)) |node| {
                self.retireOwn(node);
                try self.reissueReaching(gpa, node);
                try self.setNodeOfClass(gpa, class, .none);
            },
            .rejected => unreachable, // only the reader of failures gets rejections
        }
    }
    store.clearClassEvents(.method_choices);
    var index: usize = 0;
    while (index < self.changed_nodes.items.len) : (index += 1) {
        const idx = self.changed_nodes.items[index];
        if (self.indexed(idx)) try self.takeContent(gpa, store, idx);
    }
    self.changed_nodes.clearRetainingCapacity();
}

/// Whether `idx` is still the node of a class.
fn indexed(self: *PendingChoices, idx: NodeIdx) bool {
    return self.nodeOfClass(self.nodeAt(idx).class) == idx;
}

fn noteChanged(self: *PendingChoices, gpa: Allocator, idx: NodeIdx) Allocator.Error!void {
    if (self.nodeAt(idx).changed) return;
    self.nodeAt(idx).changed = true;
    try self.changed_nodes.append(gpa, idx);
}

fn reachCount(self: *PendingChoices, idx: NodeIdx) u32 {
    const node = self.nodeAt(idx);
    return node.reached_by.count + node.own_reached_by.count + node.params.count;
}

/// The class `from` joined `into`: a choice that reached either reaches both.
fn joinNodes(self: *PendingChoices, gpa: Allocator, from: ClassIdx, into: ClassIdx) Allocator.Error!void {
    const from_idx = self.nodeOfClass(from) orelse return;
    try self.setNodeOfClass(gpa, from, .none);
    const into_idx = self.nodeOfClass(into) orelse {
        self.nodeAt(from_idx).class = into;
        try self.setNodeOfClass(gpa, into, .some(from_idx));
        return self.noteChanged(gpa, from_idx);
    };
    const keeps_into = self.reachCount(into_idx) >= self.reachCount(from_idx);
    const kept_idx = if (keeps_into) into_idx else from_idx;
    const gone_idx = if (keeps_into) from_idx else into_idx;
    const kept = self.nodeAt(kept_idx);
    const gone = self.nodeAt(gone_idx);
    if (gone.own.items.len > kept.own.items.len) {
        const own = kept.own;
        kept.own = gone.own;
        gone.own = own;
        const constraints = kept.constraints;
        kept.constraints = gone.constraints;
        gone.constraints = constraints;
        const own_literals = kept.own_literals;
        kept.own_literals = gone.own_literals;
        gone.own_literals = own_literals;
        for (kept.own.items) |choice| self.choiceAt(choice).source.constraint.receiver = kept_idx;
    }
    self.retireOwn(gone_idx);
    gone.own.deinit(gpa);
    gone.own = .empty;
    kept.joined_shapes = kept.joined_shapes or gone.joined_shapes;
    for ([_]?Content{ gone.content, gone.joined_content }) |content| {
        const joined = content orelse continue;
        if (!hasParts(joined)) continue;
        if (kept.joined_content) |other| {
            if (!keepsParts(joined, other)) kept.joined_shapes = true;
        } else kept.joined_content = joined;
    }
    if (gone.receiver and !kept.receiver) {
        kept.receiver = true;
        try self.unlinked.appendSlice(gpa, kept.own.items);
    }
    kept.deferred_reach = @max(kept.deferred_reach, gone.deferred_reach);
    kept.asked_receiver = @max(kept.asked_receiver, gone.asked_receiver);
    kept.interface_reach = @max(kept.interface_reach, gone.interface_reach);
    kept.literals_end = @max(kept.literals_end, gone.literals_end);
    gone.joined = .some(kept_idx);
    kept.class = into;
    try self.setNodeOfClass(gpa, into, .some(kept_idx));
    for ([_]Chain{ gone.reached_by, gone.own_reached_by, gone.params }) |chain| {
        var next = chain.first;
        while (next.get()) |index| {
            self.work();
            const reach = self.reaches.items[index];
            next = reach.next;
            if (!reach.superseded and !self.choiceAt(reach.choice).retired) try self.joins.append(gpa, .{ .node = kept_idx, .choice = reach.choice, .directly = reach.directly });
        }
    }
    self.forgetAnswers();
    try self.noteChanged(gpa, kept_idx);
}

/// Take in the content the class of `idx` now holds.
fn takeContent(self: *PendingChoices, gpa: Allocator, store: *Store, idx: NodeIdx) Allocator.Error!void {
    const class = self.nodeAt(idx).class;
    const desc = store.resolveVar(store.classVar(class)).desc;
    const content = desc.content;
    self.nodeAt(idx).changed = false;
    if (constraintsOf(content)) |constraints| {
        try self.takeConstraints(gpa, store, idx, constraints);
    } else self.retireOwn(idx);
    if (!canHoldVariable(store, content, desc.flags.frozen)) {
        try self.reissueReaching(gpa, idx);
        store.untrackClass(.method_choices, class);
        return self.setNodeOfClass(gpa, class, .none);
    }

    const node = self.nodeAt(idx);
    const old = node.content;
    const keeps_parts = !node.joined_shapes and keepsParts(old, content) and
        (if (node.joined_content) |joined| keepsParts(joined, content) else true);
    node.content = content;
    node.joined_content = null;
    node.joined_shapes = false;
    if (!keeps_parts) return self.reissueReaching(gpa, idx);
    if (!hasParts(content)) return;

    // A part the class already had knows every choice that reaches the class,
    // and that it does so directly unless it was only an alias's argument.
    const as_argument = self.last_mark + 1;
    const as_part = self.last_mark + 2;
    self.last_mark = as_part;
    for ([_]Content{ old, content }, [_]bool{ true, false }) |parent, known| {
        self.parts.clearRetainingCapacity();
        try appendParts(store, gpa, parent, &self.parts, false);
        const arguments = aliasArgCount(store, parent);
        for (self.parts.items, 0..) |part, position| {
            self.work();
            const directly = position >= arguments;
            const part_idx = (if (known)
                self.nodeOfClass(store.resolveVar(part).desc_idx)
            else
                try self.nodeFor(gpa, store, part)) orelse continue;
            const mark = &self.nodeAt(part_idx).mark;
            if (mark.* == as_part or (mark.* == as_argument and !directly)) continue;
            mark.* = if (directly) as_part else as_argument;
            if (!known) try self.tellPart(gpa, idx, part, directly);
        }
    }
}

/// Tell `part`, a part of the class of `idx`, of every choice that reaches the
/// class.
fn tellPart(self: *PendingChoices, gpa: Allocator, idx: NodeIdx, part: Var, directly: bool) Allocator.Error!void {
    for ([_]Chain{ self.nodeAt(idx).reached_by, self.nodeAt(idx).own_reached_by, self.nodeAt(idx).params }) |chain| {
        var next = chain.first;
        while (next.get()) |index| {
            self.work();
            const reach = self.reaches.items[index];
            next = reach.next;
            if (reach.superseded) continue;
            try self.steps.append(gpa, .{ .var_ = part, .choice = reach.choice, .directly = directly and reach.directly });
        }
    }
}

/// The class of `idx` no longer has parts it had, so what the choices that
/// reach it reach is recorded anew.
fn reissueReaching(self: *PendingChoices, gpa: Allocator, idx: NodeIdx) Allocator.Error!void {
    const chains = [_]Chain{ self.nodeAt(idx).reached_by, self.nodeAt(idx).own_reached_by, self.nodeAt(idx).params };
    self.nodeAt(idx).reached_by = .{};
    self.nodeAt(idx).own_reached_by = .{};
    self.nodeAt(idx).params = .{};
    self.nodeAt(idx).params_end = 0;
    for (chains) |chain| {
        var next = chain.first;
        while (next.get()) |index| {
            self.work();
            const reach = self.reaches.items[index];
            next = reach.next;
            const old = self.choiceAt(reach.choice).*;
            if (reach.superseded or old.retired) continue;
            self.choiceAt(reach.choice).retired = true;
            const new = try self.addChoice(gpa, old.fn_var, old.source);
            self.choiceAt(new).literal = old.literal;
            switch (old.source) {
                .constraint => |constraint| self.nodeAt(self.liveNode(constraint.receiver)).own.items[constraint.position] = new,
                .copied, .copied_receiver, .waiting, .waiting_receiver, .parked, .lambda_param => {},
            }
        }
    }
    self.forgetAnswers();
}

/// Record each choice on every class its signature reaches that does not have
/// it yet. A class that has it told its parts of it then.
fn recordReaches(self: *PendingChoices, gpa: Allocator, store: *Store) Allocator.Error!void {
    for (self.joins.items) |join| {
        const idx = self.liveNode(join.node);
        if (self.indexed(idx) and !self.choiceAt(join.choice).retired) try self.addReach(gpa, store, idx, join.choice, join.directly);
    }
    self.joins.clearRetainingCapacity();
    while (self.steps.pop()) |step| {
        self.work();
        if (self.choiceAt(step.choice).retired) continue;
        const idx = try self.nodeFor(gpa, store, step.var_) orelse continue;
        try self.addReach(gpa, store, idx, step.choice, step.directly);
    }
}

fn addReach(self: *PendingChoices, gpa: Allocator, store: *const Store, idx: NodeIdx, choice: ChoiceIdx, directly: bool) Allocator.Error!void {
    const member = try self.members.getOrPut(gpa, .{ .node = idx, .choice = choice });
    if (member.found_existing) {
        const reach = &self.reaches.items[member.value_ptr.*];
        if (reach.directly or !directly) return;
        switch (self.choiceAt(choice).source) {
            .lambda_param => |lambda| self.nodeAt(idx).params_end = @max(self.nodeAt(idx).params_end, lambda + 1),
            .constraint => |constraint| if (self.liveNode(constraint.receiver) != idx) {
                reach.superseded = true;
                const index: u32 = @intCast(self.reaches.items.len);
                member.value_ptr.* = index;
                try self.reaches.append(gpa, .{ .choice = choice, .next = .none, .directly = true });
                self.prependReach(&self.nodeAt(idx).reached_by, index);
            },
            .copied, .copied_receiver, .waiting, .waiting_receiver, .parked => {},
        }
        self.reaches.items[member.value_ptr.*].directly = true;
    } else {
        const index: u32 = @intCast(self.reaches.items.len);
        member.value_ptr.* = index;
        try self.reaches.append(gpa, .{ .choice = choice, .next = .none, .directly = directly });
        const node = self.nodeAt(idx);
        switch (self.choiceAt(choice).source) {
            // The lambdas a question asks about are the last ones.
            .lambda_param => |lambda| {
                self.prependReach(&node.params, index);
                node.params_end = @max(node.params_end, lambda + 1);
            },
            .constraint => |constraint| {
                if (self.liveNode(constraint.receiver) == idx) {
                    self.appendReach(&node.own_reached_by, index);
                } else if (directly) {
                    self.prependReach(&node.reached_by, index);
                } else self.appendReach(&node.reached_by, index);
                self.forgetAnswers();
            },
            .copied, .copied_receiver, .waiting, .waiting_receiver, .parked => {
                self.appendReach(&node.reached_by, index);
                self.forgetAnswers();
            },
        }
    }
    const content = self.nodeAt(idx).content;
    self.parts.clearRetainingCapacity();
    try appendParts(store, gpa, content, &self.parts, false);
    const arguments = aliasArgCount(store, content);
    for (self.parts.items, 0..) |part, position| {
        self.work();
        try self.steps.append(gpa, .{ .var_ = part, .choice = choice, .directly = directly and position >= arguments });
    }
}

/// Put the reach at `index` at the start of `chain`.
fn prependReach(self: *PendingChoices, chain: *Chain, index: u32) void {
    self.reaches.items[index].next = chain.first;
    if (chain.first == .none) chain.last = .some(index);
    chain.first = .some(index);
    chain.count += 1;
}

/// Put the reach at `index` at the end of `chain`.
fn appendReach(self: *PendingChoices, chain: *Chain, index: u32) void {
    self.reaches.items[index].next = .none;
    if (chain.last.get()) |last| {
        self.reaches.items[last].next = .some(index);
    } else chain.first = .some(index);
    chain.last = .some(index);
    chain.count += 1;
}

/// Whether the class of `idx` has a choice on a constraint of its own whose
/// signature reaches it.
fn reachesItself(self: *PendingChoices, idx: NodeIdx) bool {
    const own = &self.nodeAt(idx).own_reached_by;
    while (own.first.get()) |index| {
        self.work();
        const reach = self.reaches.items[index];
        if (!self.choiceAt(reach.choice).retired) return true;
        self.unlinkReach(own, idx, .none, reach);
    }
    return false;
}

inline fn waitingAt(self: *PendingChoices, idx: WaitingIdx) *Waiting {
    return &self.waiting.items[@backingInt(idx)];
}

/// Take in the requirements at the start of the queue of `env` that stay in
/// place while they wait, and make it the scope the question is about.
fn takeWaiting(self: *PendingChoices, gpa: Allocator, store: *Store, env: anytype) Allocator.Error!void {
    if (env.asked_id == 0) {
        self.last_env += 1;
        env.asked_id = self.last_env;
    }
    if (self.env != env.asked_id) {
        self.env = env.asked_id;
        self.forgetAnswers();
    }
    if (env.asked.items.len > env.asked_len) {
        for (env.asked.items[env.asked_len..]) |waiting| {
            self.work();
            self.waitingAt(waiting).open = false;
        }
        env.asked.shrinkRetainingCapacity(env.asked_len);
        self.forgetAnswers();
    }
    if (env.asked_closed.items.len != 0) {
        for (env.asked_closed.items) |waiting| {
            self.work();
            self.waitingAt(waiting).open = false;
        }
        env.asked_closed.clearRetainingCapacity();
        self.forgetAnswers();
    }
    for (env.deferred_static_dispatch_constraints.items()[env.asked_len..@max(env.asked_len, env.parked_len)]) |entry| {
        self.work();
        const waiting: WaitingIdx = @fromBackingInt(@intCast(self.waiting.items.len));
        try self.waiting.append(gpa, .{ .env = env.asked_id, .receiver = entry.var_, .open = !entry.moved });
        try env.asked.append(gpa, waiting);
        env.asked_len += 1;
        if (entry.moved) continue;
        _ = try self.addChoice(gpa, entry.var_, .{ .waiting_receiver = waiting });
        for (store.sliceStaticDispatchConstraints(entry.constraints)) |constraint| {
            _ = try self.addChoice(gpa, constraint.fn_var, .{ .waiting = waiting });
        }
    }
    try self.recordReaches(gpa, store);
}

/// Prepare to ask which variables the open choices of `scope` decide, in the
/// scope of `env`, whose queued requirements wait to be related there. With
/// `links`, a choice whose signature is a deferred copy is linked first.
/// `values` are types whose own constrained variables count as receivers with
/// open choices, for the scope `any`.
pub fn ask(self: *PendingChoices, checker: anytype, scope: Scope, env: anytype, values: []const Var, links: bool) Allocator.Error!void {
    std.debug.assert(checker.probe_depth == 0);
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    try self.update(checker);
    if (links) while (try self.linkSignatures(checker)) try self.update(checker);
    try self.takeWaiting(gpa, store, env);

    self.scope = scope;
    self.question += 1;
    // Neither answers that types of an earlier question decided nor, for
    // every open choice, ones from before a receiver was quantified hold.
    if (scope == .any or self.question_has_types) self.beginRound(scope);
    self.question_has_types = false;
    self.parts.clearRetainingCapacity();
    for (env.deferred_static_dispatch_constraints.items()[env.asked_len..]) |waiting| {
        self.work();
        if (waiting.moved) continue;
        switch (scope) {
            .any => try self.parts.append(gpa, waiting.var_),
            .enclosing => {
                const receiver = store.resolveVar(waiting.var_).desc;
                if (constraintsOf(receiver.content) == null or !scope.includes(receiver.rank)) continue;
            },
        }
        for (store.sliceStaticDispatchConstraints(waiting.constraints)) |constraint| try self.parts.append(gpa, constraint.fn_var);
    }
    try self.walkTypes(gpa, store, .deferred_reach);
    try self.parts.appendSlice(gpa, values);
    try self.walkTypes(gpa, store, .asked_receiver);
    try self.recordReaches(gpa, store);
    if (self.question_has_types) self.beginRound(scope);
}

/// Mark every class the types in `parts` reach other than through a
/// constraint. A receiver reached so is marked only when the checker did not
/// record it as one whose choice is open.
fn walkTypes(self: *PendingChoices, gpa: Allocator, store: *Store, comptime field: enum { deferred_reach, asked_receiver, interface_reach }) Allocator.Error!void {
    self.last_mark += 1;
    const mark = self.last_mark;
    while (self.parts.pop()) |var_| {
        self.work();
        const idx = try self.nodeFor(gpa, store, var_) orelse continue;
        const node = self.nodeAt(idx);
        if (node.mark == mark) continue;
        node.mark = mark;
        switch (field) {
            .deferred_reach => {
                node.deferred_reach = self.question;
                self.question_has_types = true;
            },
            .asked_receiver => if (node.own.items.len != 0 and !(node.receiver and self.scope.includes(self.rankOf(store, idx)))) {
                node.asked_receiver = self.question;
                self.question_has_types = true;
            },
            .interface_reach => {
                node.interface_reach = self.pin_question;
                if (node.content == .alias) {
                    try self.parts.append(gpa, store.getAliasBackingVar(node.content.alias));
                    continue;
                }
            },
        }
        try appendParts(store, gpa, node.content, &self.parts, false);
    }
}

fn rankOf(self: *PendingChoices, store: *const Store, idx: NodeIdx) Rank {
    return store.resolveVarWord(store.classVar(self.nodeAt(idx).class)).word.rank;
}

/// Link the deferred callable of each choice still open, and return whether
/// there was one.
fn linkSignatures(self: *PendingChoices, checker: anytype) Allocator.Error!bool {
    var linked_any = false;
    for (self.unlinked.items) |idx| {
        self.work();
        const choice = self.choiceAt(idx).*;
        if (choice.retired) continue;
        const open = switch (choice.source) {
            .constraint => |constraint| Scope.includes(.any, self.rankOf(checker.types, self.liveNode(constraint.receiver))),
            .copied, .copied_receiver => |index| !checker.instantiation_dispatchers.items[index].deferred_enqueued,
            .parked => true,
            .waiting, .waiting_receiver, .lambda_param => unreachable, // `unlinked` holds only choices of methods no queue has
        };
        if (open and try checker.linkCallableUse(choice.fn_var)) linked_any = true;
    }
    self.unlinked.clearRetainingCapacity();
    return linked_any;
}

/// Whether a choice the current question (`ask`) covers decides `var_`.
pub fn decides(self: *PendingChoices, checker: anytype, var_: Var) Allocator.Error!bool {
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    // Closing a variable since `ask` can have changed a class.
    if (store.classEvents(.method_choices).len != 0) try self.update(checker);
    const start = self.nodeOfClass(store.resolveVar(var_).desc_idx) orelse return false;
    if (self.scope == .any and self.nodeAt(start).own.items.len != 0 and self.nodeAt(start).receiver and
        self.scope.includes(self.rankOf(store, start))) return true;

    const kind = @backingInt(std.meta.activeTag(self.scope));
    const round = self.rounds[kind];
    self.last_mark += 1;
    const mark = self.last_mark;
    self.frames.clearRetainingCapacity();
    self.visited.clearRetainingCapacity();
    var entering: ?NodeIdx = start;
    const decided = search: while (true) {
        if (entering) |idx| {
            entering = null;
            self.work();
            const node = self.nodeAt(idx);
            if (node.mark == mark) continue;
            node.mark = mark;
            if (node.answers[kind].round == round) {
                if (node.answers[kind].decided) break :search true;
                continue;
            }
            try self.frames.append(gpa, .{ .node = idx, .next = node.reached_by.first });
            try self.visited.append(gpa, idx);
            if (node.deferred_reach == self.question) break :search true;
            if (self.decidedAsReceiver(store, idx) and self.reachesItself(idx)) break :search true;
        }
        if (self.frames.items.len == 0) break :search false;
        const frame = &self.frames.items[self.frames.items.len - 1];
        const index = frame.next.get() orelse {
            self.frames.items.len -= 1;
            continue;
        };
        self.work();
        const reach = self.reaches.items[index];
        frame.next = reach.next;
        const choice = self.choiceAt(reach.choice);
        if (!reach.superseded) switch (choice.source) {
            .constraint, .parked => {},
            .lambda_param => unreachable, // lambda parameters are in `Node.params`
            .copied, .copied_receiver => |copied| if (checker.instantiation_dispatchers.items[copied].deferred_enqueued) {
                choice.retired = true;
            },
            .waiting, .waiting_receiver => |waiting| if (!self.waitingAt(waiting).open) {
                choice.retired = true;
            },
        };
        if (reach.superseded or choice.retired) {
            self.unlinkReach(&self.nodeAt(frame.node).reached_by, frame.node, frame.previous, reach);
            continue;
        }
        switch (choice.source) {
            .constraint => |constraint| {
                const receiver = self.liveNode(constraint.receiver);
                if (self.decidedAsReceiver(store, receiver)) break :search true;
                if (receiver == frame.node) {
                    self.moveToOwn(frame, index);
                    continue;
                }
                // A choice that is not this scope's own to answer for is
                // decided by whatever decides its receiver.
                entering = receiver;
            },
            .copied => |copied| switch (self.scope) {
                .any => break :search true,
                .enclosing => {
                    const receiver = store.resolveVar(checker.instantiation_dispatchers.items[copied].dispatcher_var).desc;
                    if (constraintsOf(receiver.content) != null and self.scope.includes(receiver.rank)) break :search true;
                },
            },
            .waiting => |waiting| if (self.waitingAt(waiting).env == self.env) switch (self.scope) {
                .any => break :search true,
                .enclosing => {
                    const receiver = store.resolveVar(self.waitingAt(waiting).receiver).desc;
                    if (constraintsOf(receiver.content) != null and self.scope.includes(receiver.rank)) break :search true;
                },
            },
            .waiting_receiver => |waiting| if (self.scope == .any and self.waitingAt(waiting).env == self.env) break :search true,
            .copied_receiver, .parked => if (self.scope == .any) break :search true,
            .lambda_param => unreachable, // lambda parameters are in `Node.params`
        }
        frame.previous = .some(index);
    };
    if (decided) {
        for (self.frames.items) |frame| self.nodeAt(frame.node).answers[kind] = .{ .round = round, .decided = true };
    } else {
        for (self.visited.items) |idx| self.nodeAt(idx).answers[kind] = .{ .round = round, .decided = false };
    }
    return decided;
}

/// Whether the question asks about the choices on the constraints of the class
/// of `idx`.
fn decidedAsReceiver(self: *PendingChoices, store: *const Store, idx: NodeIdx) bool {
    const node = self.nodeAt(idx);
    return (node.receiver and self.scope.includes(self.rankOf(store, idx))) or node.asked_receiver == self.question;
}

/// Move the reach at `index`, which `frame` met last, from the class's
/// `reached_by` to its `own_reached_by`.
fn moveToOwn(self: *PendingChoices, frame: *Frame, index: u32) void {
    const node = self.nodeAt(frame.node);
    unchain(self.reaches.items, &node.reached_by, frame.previous, self.reaches.items[index]);
    self.appendReach(&node.own_reached_by, index);
}

/// Take `reach`, which follows `previous`, out of `chain`, a list of the class
/// of `idx`, which it no longer reaches.
fn unlinkReach(self: *PendingChoices, chain: *Chain, idx: NodeIdx, previous: OptionalU32, reach: Reach) void {
    unchain(self.reaches.items, chain, previous, reach);
    if (!reach.superseded) _ = self.members.remove(.{ .node = idx, .choice = reach.choice });
}

fn unchain(reaches: []Reach, chain: *Chain, previous: OptionalU32, reach: Reach) void {
    if (previous.get()) |before| {
        reaches[before].next = reach.next;
    } else chain.first = reach.next;
    if (reach.next == .none) chain.last = previous;
    chain.count -= 1;
}

/// Prepare to ask what can pin a variable that a definition quantifies:
/// `interfaces` are the types its callers see, and `first_literal` and
/// `first_lambda` the first of the checker's literals and lambdas that are the
/// definition's.
pub fn askPins(self: *PendingChoices, checker: anytype, interfaces: []const Var, first_literal: usize, first_lambda: usize) Allocator.Error!void {
    std.debug.assert(checker.probe_depth == 0);
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    try self.updateClasses(checker);

    const literals = checker.open_literal_vars.items;
    while (try self.literals_taken.next(gpa, first_literal, literals.len)) |range| {
        for (literals[range.start..range.end], range.start..) |literal, index| {
            self.work();
            if (store.resolveVar(literal).desc.content != .flex) continue;
            const node = self.nodeAt((try self.nodeFor(gpa, store, literal)).?); // a variable's class always has a node
            node.literals_end = @max(node.literals_end, @as(u32, @intCast(index)) + 1);
        }
    }
    const lambdas = checker.checked_lambda_params.items;
    while (try self.lambdas_taken.next(gpa, first_lambda, lambdas.len)) |range| {
        for (lambdas[range.start..range.end], range.start..) |params, index| {
            for (checker.lambdaParamPatterns(params)) |param| {
                self.work();
                _ = try self.addChoice(gpa, ModuleEnv.varFrom(param), .{ .lambda_param = @intCast(index) });
            }
        }
    }
    self.first_literal = first_literal;
    self.first_lambda = first_lambda;
    self.pin_question += 1;
    self.pins_asked_at = self.class_changes;
    self.literals_end = literals.len;
    self.lambdas_end = lambdas.len;
    self.pin_interfaces.clearRetainingCapacity();
    try self.pin_interfaces.appendSlice(gpa, interfaces);
    for (std.enums.values(Pinned)) |by| self.forward[@backingInt(ForwardKind.of(by))].begin(self.pin_question);
    self.parts.clearRetainingCapacity();
    try self.parts.appendSlice(gpa, interfaces);
    try self.walkTypes(gpa, store, .interface_reach);
    try self.recordReaches(gpa, store);
}

/// Prepare to ask only whether `interfaces` reach a variable
/// (`Pinned.interface`), and return what names the question.
pub fn askInterfaces(self: *PendingChoices, checker: anytype, interfaces: []const Var) Allocator.Error!u32 {
    try self.askPins(checker, interfaces, checker.open_literal_vars.items.len, checker.checked_lambda_params.items.len);
    return self.pin_question;
}

/// Whether `question` (`askInterfaces`) is the one `pins` answers, about the
/// types as they are.
pub fn answers(self: *const PendingChoices, store: *const Store, question: u32) bool {
    return self.pin_question == question and self.pins_asked_at == self.class_changes and store.classEvents(.method_choices).len == 0;
}

/// Whether the index holds the class of `var_`.
pub fn holds(self: *const PendingChoices, store: *const Store, var_: Var) bool {
    return self.nodeOfClass(store.resolveVar(var_).desc_idx) != null;
}

/// Whether `by` can pin `var_`: its types reach it, through the signatures of
/// the requirements on the variables they reach.
pub fn pins(self: *PendingChoices, checker: anytype, var_: Var, by: Pinned) Allocator.Error!bool {
    const store: *Store = checker.types;
    std.debug.assert(store.classEvents(.method_choices).len == 0);
    const start = self.nodeOfClass(store.resolveVar(var_).desc_idx) orelse return false;

    const forward: ForwardKind = .of(by);
    if (self.walkedForward(forward, start)) |reached| return reached;
    return switch (try self.searchBackward(checker, start, forward, PinSearch{ .choices = self, .store = store, .by = by })) {
        .found, .walked_there => true,
        .not_found, .walked_all => false,
    };
}

/// The walks forward: what each `Pinned` pins, and what the relations of
/// `askRelations` reach.
const ForwardKind = enum {
    interface,
    interface_or_literal,
    lambda_param,
    relations,

    fn of(by: Pinned) ForwardKind {
        return switch (by) {
            .interface => .interface,
            .interface_or_literal => .interface_or_literal,
            .lambda_param => .lambda_param,
        };
    }
};

/// A walk forward from the types a question starts from, through the
/// signatures of the requirements on the variables they reach.
///
/// A search backward from a class can pass every definition that shares an
/// outer variable with the one being judged, when the question's own types
/// reach next to nothing, and the other way around. So each search takes the
/// walk forward one step for each of its own, and whichever ends first
/// answers: a question costs at most twice the shorter of the two. The walk
/// goes on from one search to the next for as long as the question is asked.
const Forward = struct {
    question: u32 = 0,
    ended: bool = true,
    /// How many of the types the question starts from the walk has taken.
    taken: usize = 0,
    /// Which relations the walk is following (`ForwardKind.relations`).
    of: RelationsOf = .all,
    pending: std.ArrayListUnmanaged(Pending) = .empty,

    const Pending = union(enum) {
        part: Var,
        /// The requirements of a class from the one at `next` on.
        requirements: struct { node: NodeIdx, next: u32 },
    };

    fn begin(self: *Forward, question: u32) void {
        self.question = question;
        self.ended = false;
        self.taken = 0;
        self.pending.clearRetainingCapacity();
    }
};

/// Whether the walk forward reaches the class of `idx`, if it already tells.
fn walkedForward(self: *PendingChoices, kind: ForwardKind, idx: NodeIdx) ?bool {
    const walk = &self.forward[@backingInt(kind)];
    if (self.nodeAt(idx).walked[@backingInt(kind)] == walk.question) return true;
    return if (walk.ended) false else null;
}

/// Take the walk forward one step.
fn stepForward(self: *PendingChoices, checker: anytype, kind: ForwardKind) Allocator.Error!void {
    const gpa = checker.gpa;
    const store: *const Store = checker.types;
    const walk = &self.forward[@backingInt(kind)];
    self.work();
    const pending = walk.pending.pop() orelse return self.startForward(checker, kind);
    const idx = switch (pending) {
        .requirements => |requirements| {
            const own = self.nodeAt(requirements.node).own.items;
            if (requirements.next + 1 < own.len) try walk.pending.append(gpa, .{ .requirements = .{ .node = requirements.node, .next = requirements.next + 1 } });
            return walk.pending.append(gpa, .{ .part = self.choiceAt(own[requirements.next]).fn_var });
        },
        // Nothing past a class without a node holds a variable.
        .part => |var_| self.nodeOfClass(store.resolveVar(var_).desc_idx) orelse return,
    };
    const node = self.nodeAt(idx);
    if (kind == .relations) {
        if (self.relation_receiver_index.get(node.class)) |receiver| {
            if (RelationsOf.receiver(receiver) == walk.of) return;
        }
        if ((try self.relation_walked.getOrPut(gpa, .{ .of = walk.of, .node = idx })).found_existing) return;
    } else if (node.walked[@backingInt(kind)] == walk.question) return;
    node.walked[@backingInt(kind)] = walk.question;
    if (node.own.items.len != 0) try walk.pending.append(gpa, .{ .requirements = .{ .node = idx, .next = 0 } });
    if (node.content == .alias) return walk.pending.append(gpa, .{ .part = store.getAliasBackingVar(node.content.alias) });
    self.parts.clearRetainingCapacity();
    try appendParts(store, gpa, node.content, &self.parts, false);
    for (self.parts.items) |part| try walk.pending.append(gpa, .{ .part = part });
}

/// Take the next type the question starts from into the walk forward, or end
/// the walk when it has taken all of them.
fn startForward(self: *PendingChoices, checker: anytype, kind: ForwardKind) Allocator.Error!void {
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    const walk = &self.forward[@backingInt(kind)];
    var index = walk.taken;
    walk.taken += 1;
    switch (kind) {
        .interface, .interface_or_literal => {
            if (index < self.pin_interfaces.items.len) return walk.pending.append(gpa, .{ .part = self.pin_interfaces.items[index] });
            index -= self.pin_interfaces.items.len;
            if (kind == .interface_or_literal and index < self.literals_end - self.first_literal) {
                const literal = checker.open_literal_vars.items[self.first_literal + index];
                const idx = self.nodeOfClass(store.resolveVar(literal).desc_idx) orelse return;
                if (self.isOpenLiteral(store, idx)) try walk.pending.append(gpa, .{ .part = literal });
                return;
            }
        },
        .lambda_param => if (index < self.lambdas_end - self.first_lambda) {
            for (checker.lambdaParamPatterns(checker.checked_lambda_params.items[self.first_lambda + index])) |param| {
                try walk.pending.append(gpa, .{ .part = ModuleEnv.varFrom(param) });
            }
            return;
        },
        .relations => if (index < self.relations.items.len) {
            const relation = self.relations.items[index];
            walk.of = .receiver(self.relation_receiver_index.get(store.resolveVar(relation.receiver_var).desc_idx).?); // `askRelations` recorded each relation's receiver
            return walk.pending.append(gpa, .{ .part = relation.fn_var });
        },
    }
    walk.ended = true;
}

/// What `pins` asks of each class on its way.
const PinSearch = struct {
    choices: *PendingChoices,
    store: *const Store,
    by: Pinned,

    fn answered(self: PinSearch, idx: NodeIdx) ?bool {
        const answer = self.choices.nodeAt(idx).pinned[@backingInt(self.by)];
        return if (answer.round == self.choices.pin_question) answer.decided else null;
    }

    fn remember(self: PinSearch, _: Allocator, idx: NodeIdx, pinned: bool) Allocator.Error!void {
        self.choices.nodeAt(idx).pinned[@backingInt(self.by)] = .{ .round = self.choices.pin_question, .decided = pinned };
    }

    fn isSource(self: PinSearch, idx: NodeIdx) bool {
        return self.choices.isPinSource(self.store, idx, self.by);
    }
};

const Searched = enum {
    found,
    not_found,
    /// The walk forward reached the class, or ended without reaching it, first.
    walked_there,
    walked_all,
};

/// Whether a source of `search` reaches the class of `start`: it is the class,
/// or it reaches the receiver of a requirement whose signature reaches the
/// class.
fn searchBackward(self: *PendingChoices, checker: anytype, start: NodeIdx, forward: ForwardKind, search: anytype) Allocator.Error!Searched {
    const gpa = checker.gpa;
    self.last_mark += 1;
    const mark = self.last_mark;
    self.frames.clearRetainingCapacity();
    self.visited.clearRetainingCapacity();
    var entering: ?NodeIdx = start;
    const found = search: while (true) {
        if (entering) |idx| {
            entering = null;
            self.work();
            const node = self.nodeAt(idx);
            if (node.mark == mark) continue;
            node.mark = mark;
            if (search.answered(idx)) |known| {
                if (known) break :search true;
                continue;
            }
            try self.frames.append(gpa, .{ .node = idx, .next = node.reached_by.first });
            try self.visited.append(gpa, idx);
            if (search.isSource(idx)) break :search true;
        }
        if (self.frames.items.len == 0) break :search false;
        const frame = &self.frames.items[self.frames.items.len - 1];
        const index = frame.next.get() orelse {
            self.frames.items.len -= 1;
            continue;
        };
        self.work();
        const reach = self.reaches.items[index];
        frame.next = reach.next;
        const choice = self.choiceAt(reach.choice);
        if (reach.superseded or choice.retired) {
            self.unlinkReach(&self.nodeAt(frame.node).reached_by, frame.node, frame.previous, reach);
            continue;
        }
        if (choice.source != .constraint or !reach.directly) {
            // Neither it nor what follows it is a requirement that reaches the
            // class for a caller.
            self.frames.items.len -= 1;
            continue;
        }
        const receiver = self.liveNode(choice.source.constraint.receiver);
        if (receiver == frame.node) {
            self.moveToOwn(frame, index);
            continue;
        }
        entering = receiver;
        frame.previous = .some(index);
        try self.stepForward(checker, forward);
        if (self.walkedForward(forward, start)) |reached| return if (reached) .walked_there else .walked_all;
    };
    if (found) {
        for (self.frames.items) |frame| try search.remember(gpa, frame.node, true);
    } else {
        for (self.visited.items) |idx| try search.remember(gpa, idx, false);
    }
    return if (found) .found else .not_found;
}

/// A requirement on `receiver_var` that a scheme holds, with its callable.
pub const Relation = struct { receiver_var: Var, fn_var: Var };

/// A class the relations `of` are asked about.
const RelationNode = struct { of: RelationsOf, node: NodeIdx };

/// The relations a search is about, which says what it may not pass through.
const RelationsOf = enum(u32) {
    /// All of them, through any class.
    all,
    /// All of them, through the receiver of none.
    all_around_receivers,
    /// The ones of the receiver at the index from here on in
    /// `relation_receivers`, not through that receiver.
    first_receiver,
    _,

    fn receiver(index: usize) RelationsOf {
        return @fromBackingInt(@backingInt(RelationsOf.first_receiver) + @as(u32, @intCast(index)));
    }
};

const RelationSearch = struct {
    choices: *PendingChoices,
    of: RelationsOf,

    fn answered(self: RelationSearch, idx: NodeIdx) ?bool {
        const receiver = self.choices.relation_receiver_index.get(self.choices.nodeAt(idx).class);
        const barred = switch (self.of) {
            .all => false,
            .all_around_receivers => receiver != null,
            .first_receiver, _ => receiver != null and RelationsOf.receiver(receiver.?) == self.of,
        };
        if (barred) return false;
        return self.choices.relation_answers.get(.{ .of = self.of, .node = idx });
    }

    fn remember(self: RelationSearch, gpa: Allocator, idx: NodeIdx, reached: bool) Allocator.Error!void {
        try self.choices.relation_answers.put(gpa, .{ .of = self.of, .node = idx }, reached);
    }

    fn isSource(self: RelationSearch, idx: NodeIdx) bool {
        const of: RelationsOf = if (self.of == .all_around_receivers) .all else self.of;
        return self.choices.relation_sources.contains(.{ .of = of, .node = idx });
    }
};

/// Prepare to ask whether one of `relations` reaches a variable without passing
/// through the relation's own receiver, and return what names the question.
pub fn askRelations(self: *PendingChoices, checker: anytype, relations: []const Relation) Allocator.Error!u32 {
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    try self.updateClasses(checker);
    self.relation_question += 1;
    self.relations_asked_at = self.class_changes;
    self.relation_receivers.clearRetainingCapacity();
    self.relation_receiver_index.clearRetainingCapacity();
    self.relation_sources.clearRetainingCapacity();
    self.relation_answers.clearRetainingCapacity();
    if (self.relation_walked.count() != 0) self.relation_walked.clearRetainingCapacity();
    self.forward[@backingInt(ForwardKind.relations)].begin(self.relation_question);
    self.relations.clearRetainingCapacity();
    try self.relations.appendSlice(gpa, relations);
    for (relations) |relation| {
        self.work();
        const receiver_class = store.resolveVar(relation.receiver_var).desc_idx;
        const known = try self.relation_receiver_index.getOrPut(gpa, receiver_class);
        if (!known.found_existing) {
            known.value_ptr.* = @intCast(self.relation_receivers.items.len);
            try self.relation_receivers.append(gpa, relation.receiver_var);
        }
        const of = RelationsOf.receiver(known.value_ptr.*);
        self.parts.clearRetainingCapacity();
        try self.parts.append(gpa, relation.fn_var);
        while (self.parts.pop()) |var_| {
            self.work();
            const idx = try self.nodeFor(gpa, store, var_) orelse continue;
            const node = self.nodeAt(idx);
            if (std.meta.eql(node.class, receiver_class)) continue;
            if ((try self.relation_sources.getOrPut(gpa, .{ .of = of, .node = idx })).found_existing) continue;
            try self.relation_sources.put(gpa, .{ .of = .all, .node = idx }, {});
            if (node.content == .alias) {
                try self.parts.append(gpa, store.getAliasBackingVar(node.content.alias));
            } else try appendParts(store, gpa, node.content, &self.parts, false);
        }
    }
    try self.recordReaches(gpa, store);
    return self.relation_question;
}

/// Whether `question` (`askRelations`) is the one `relationsReach` answers,
/// about the types as they are.
pub fn answersRelations(self: *const PendingChoices, store: *const Store, question: u32) bool {
    return self.relation_question == question and self.relations_asked_at == self.class_changes and store.classEvents(.method_choices).len == 0;
}

/// Whether a relation of the question reaches `var_` without passing through
/// its own receiver.
pub fn relationsReach(self: *PendingChoices, checker: anytype, var_: Var) Allocator.Error!bool {
    const store: *Store = checker.types;
    std.debug.assert(store.classEvents(.method_choices).len == 0);
    const start = self.nodeOfClass(store.resolveVar(var_).desc_idx) orelse return false;
    if (self.walkedForward(.relations, start)) |reached| return reached;
    // What reaches the variable around every receiver goes around each
    // relation's own, and what none reaches at all none reaches that way.
    // Only between the two does the answer depend on whose relation it is.
    switch (try self.searchBackward(checker, start, .relations, RelationSearch{ .choices = self, .of = .all_around_receivers })) {
        .found, .walked_there => return true,
        .walked_all => return false,
        .not_found => {},
    }
    switch (try self.searchBackward(checker, start, .relations, RelationSearch{ .choices = self, .of = .all })) {
        .walked_there => return true,
        .not_found, .walked_all => return false,
        .found => {},
    }
    for (0..self.relation_receivers.items.len) |index| {
        switch (try self.searchBackward(checker, start, .relations, RelationSearch{ .choices = self, .of = .receiver(index) })) {
            .found, .walked_there => return true,
            .walked_all => return false,
            .not_found => {},
        }
    }
    return false;
}

/// Whether a type `by` pins through reaches the class of `idx` other than
/// through a requirement.
fn isPinSource(self: *PendingChoices, store: *const Store, idx: NodeIdx, by: Pinned) bool {
    const node = self.nodeAt(idx);
    return switch (by) {
        .interface => node.interface_reach == self.pin_question,
        .interface_or_literal => node.interface_reach == self.pin_question or
            (node.literals_end > self.first_literal and self.isOpenLiteral(store, idx)),
        .lambda_param => node.params_end > self.first_lambda and self.lambdaReaches(idx),
    };
}

fn isOpenLiteral(self: *PendingChoices, store: *const Store, idx: NodeIdx) bool {
    const node = self.nodeAt(idx);
    return switch (store.resolveVar(store.classVar(node.class)).desc.content) {
        .flex => |flex| flex.literal != .none or node.own_literals != 0,
        .rigid, .alias, .structure, .field_presence, .err => false,
    };
}

/// Whether a parameter of one of the definition's lambdas reaches the class of
/// `idx`.
fn lambdaReaches(self: *PendingChoices, idx: NodeIdx) bool {
    const params = &self.nodeAt(idx).params;
    var params_end: u32 = 0;
    var previous: OptionalU32 = .none;
    var next = params.first;
    while (next.get()) |index| {
        self.work();
        const reach = self.reaches.items[index];
        next = reach.next;
        const choice = self.choiceAt(reach.choice);
        if (choice.retired) {
            self.unlinkReach(params, idx, previous, reach);
            continue;
        }
        previous = .some(index);
        if (!reach.directly) continue;
        if (choice.source.lambda_param >= self.first_lambda) return true;
        params_end = @max(params_end, choice.source.lambda_param + 1);
    }
    // Only parameters of lambdas before `params_end` are left. One that comes
    // to reach the class directly raises it again.
    self.nodeAt(idx).params_end = params_end;
    return false;
}
