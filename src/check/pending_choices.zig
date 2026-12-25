//! Which type variables a method choice that is still open can decide
//! (design.md "Exhaustiveness Waits For Pending Method Choices").
//!
//! A choice decides every variable its method's signature reaches. The index
//! keeps, for each type class, the choices whose signatures reach it, and
//! brings that up to date with what changed since it was last asked: the
//! choices the module gained, and the classes that gained content or joined
//! another (`types.Store.trackClass`). A question then costs what the choices
//! on one class cost, however many choices are open in the module.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const types_mod = @import("types");

const Allocator = std.mem.Allocator;
const Store = types_mod.Store;
const Var = types_mod.Var;
const Rank = types_mod.Rank;
const Content = types_mod.Content;
const ClassIdx = types_mod.store.ClassIdx;
const Constraints = types_mod.StaticDispatchConstraint.SafeList.Range;
const OptionalU32 = collections.OptionalU32;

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

    const Source = union(enum) {
        /// The constraint at `position` of the class of `receiver`.
        constraint: struct { receiver: NodeIdx, position: u32 },
        /// A requirement a use copied and holds apart from its receiver
        /// (`Check.instantiation_dispatchers`).
        copied: u32,
        /// The receiver of such a requirement, or any other class that a
        /// choice outside its signature decides.
        copied_receiver: u32,
        /// A generated-codec relation parked for the module's final pass.
        parked,
    };
};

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
    /// The choices that reach the class, chained in `reaches`.
    first_reach: OptionalU32 = .none,
    last_reach: OptionalU32 = .none,
    reach_count: u32 = 0,
    /// The choices on the constraints the class carries, in their order.
    own: std.ArrayListUnmanaged(ChoiceIdx) = .empty,
    constraints: Constraints = .empty(),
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
    /// The last answer for this class for each kind of `Scope`, which holds
    /// while `Answer.round` is that scope's.
    answers: [2]Answer = @splat(.{ .round = 0, .decided = false }),

    const Answer = struct { round: u32, decided: bool };
};

const Reach = struct { choice: ChoiceIdx, next: OptionalU32 };
const Step = struct { var_: Var, choice: ChoiceIdx };
const Join = struct { node: NodeIdx, choice: ChoiceIdx };
const Frame = struct { node: NodeIdx, previous: OptionalU32 = .none, next: OptionalU32 };
const Member = struct { node: NodeIdx, choice: ChoiceIdx };

nodes: std.ArrayListUnmanaged(Node) = .empty,
node_by_class: std.ArrayListUnmanaged(collections.OptionalId(NodeIdx)) = .empty,
choices: std.ArrayListUnmanaged(Choice) = .empty,
reaches: std.ArrayListUnmanaged(Reach) = .empty,
members: std.AutoHashMapUnmanaged(Member, void) = .empty,
/// How much of the checker's own lists the index has taken in.
receivers_taken: usize = 0,
copied_taken: usize = 0,
parked_taken: usize = 0,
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
/// Whether a class that can hold a variable became erroneous. Its parts keep
/// the choices that reached them through it.
met_error: bool = false,
/// How many recorded facts the index has read or written.
test_work: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},

pub fn deinit(self: *PendingChoices, gpa: Allocator) void {
    for (self.nodes.items) |*node| node.own.deinit(gpa);
    self.nodes.deinit(gpa);
    self.node_by_class.deinit(gpa);
    self.choices.deinit(gpa);
    self.reaches.deinit(gpa);
    self.members.deinit(gpa);
    self.unlinked.deinit(gpa);
    self.steps.deinit(gpa);
    self.joins.deinit(gpa);
    self.visited.deinit(gpa);
    self.changed_nodes.deinit(gpa);
    self.frames.deinit(gpa);
    self.parts.deinit(gpa);
}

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
    try store.trackClass(resolved.desc_idx);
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
        for (node.own.items[kept..]) |choice| self.choiceAt(choice).retired = true;
        node.own.shrinkRetainingCapacity(kept);
    }
    node.constraints = constraints;
    for (now[kept..], kept..) |constraint, position| {
        self.work();
        const choice = try self.addChoice(gpa, constraint.fn_var, .{ .constraint = .{ .receiver = idx, .position = @intCast(position) } });
        try self.nodeAt(idx).own.append(gpa, choice);
        if (self.nodeAt(idx).receiver) try self.unlinked.append(gpa, choice);
    }
}

fn retireOwn(self: *PendingChoices, idx: NodeIdx) void {
    const node = self.nodeAt(idx);
    for (node.own.items) |choice| self.choiceAt(choice).retired = true;
    node.own.clearRetainingCapacity();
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

/// Take in what changed in the types and the module's choices.
fn update(self: *PendingChoices, checker: anytype) Allocator.Error!void {
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    try self.takeClassEvents(gpa, store);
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
    for (store.classEvents()) |event| {
        self.work();
        switch (event) {
            .changed => |class| if (self.nodeOfClass(class)) |node| try self.noteChanged(gpa, node),
            .merged => |merge| try self.joinNodes(gpa, merge.from, merge.into),
            .freed => |class| if (self.nodeOfClass(class)) |node| {
                self.retireOwn(node);
                try self.setNodeOfClass(gpa, class, .none);
            },
        }
    }
    store.clearClassEvents();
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

/// The class `from` joined `into`: a choice that reached either reaches both.
fn joinNodes(self: *PendingChoices, gpa: Allocator, from: ClassIdx, into: ClassIdx) Allocator.Error!void {
    const from_idx = self.nodeOfClass(from) orelse return;
    try self.setNodeOfClass(gpa, from, .none);
    const into_idx = self.nodeOfClass(into) orelse {
        self.nodeAt(from_idx).class = into;
        try self.setNodeOfClass(gpa, into, .some(from_idx));
        return self.noteChanged(gpa, from_idx);
    };
    const keeps_into = self.nodeAt(into_idx).reach_count >= self.nodeAt(from_idx).reach_count;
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
    gone.joined = .some(kept_idx);
    kept.class = into;
    try self.setNodeOfClass(gpa, into, .some(kept_idx));
    var next = gone.first_reach;
    while (next.get()) |index| {
        self.work();
        const reach = self.reaches.items[index];
        next = reach.next;
        if (!self.choiceAt(reach.choice).retired) try self.joins.append(gpa, .{ .node = kept_idx, .choice = reach.choice });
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
        if (content == .err) self.met_error = true;
        store.untrackClass(class);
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

    // A part the class already had knows every choice that reaches the class.
    self.last_mark += 1;
    const mark = self.last_mark;
    self.parts.clearRetainingCapacity();
    try appendParts(store, gpa, old, &self.parts, false);
    for (self.parts.items) |part| {
        self.work();
        if (self.nodeOfClass(store.resolveVar(part).desc_idx)) |part_idx| self.nodeAt(part_idx).mark = mark;
    }
    self.parts.clearRetainingCapacity();
    try appendParts(store, gpa, content, &self.parts, false);
    for (self.parts.items) |part| {
        self.work();
        const part_idx = try self.nodeFor(gpa, store, part) orelse continue;
        if (self.nodeAt(part_idx).mark == mark) continue;
        self.nodeAt(part_idx).mark = mark;
        var next = self.nodeAt(idx).first_reach;
        while (next.get()) |index| {
            self.work();
            const reach = self.reaches.items[index];
            next = reach.next;
            try self.steps.append(gpa, .{ .var_ = part, .choice = reach.choice });
        }
    }
}

/// The class of `idx` no longer has parts it had, so what the choices that
/// reach it reach is recorded anew.
fn reissueReaching(self: *PendingChoices, gpa: Allocator, idx: NodeIdx) Allocator.Error!void {
    var next = self.nodeAt(idx).first_reach;
    self.nodeAt(idx).first_reach = .none;
    self.nodeAt(idx).last_reach = .none;
    self.nodeAt(idx).reach_count = 0;
    while (next.get()) |index| {
        self.work();
        const reach = self.reaches.items[index];
        next = reach.next;
        const old = self.choiceAt(reach.choice).*;
        if (old.retired) continue;
        self.choiceAt(reach.choice).retired = true;
        const new = try self.addChoice(gpa, old.fn_var, old.source);
        switch (old.source) {
            .constraint => |constraint| self.nodeAt(self.liveNode(constraint.receiver)).own.items[constraint.position] = new,
            .copied, .copied_receiver, .parked => {},
        }
    }
    self.forgetAnswers();
}

/// Record each choice on every class its signature reaches that does not have
/// it yet. A class that has it told its parts of it then.
fn recordReaches(self: *PendingChoices, gpa: Allocator, store: *Store) Allocator.Error!void {
    for (self.joins.items) |join| {
        const idx = self.liveNode(join.node);
        if (self.indexed(idx)) try self.addReach(gpa, store, idx, join.choice);
    }
    self.joins.clearRetainingCapacity();
    while (self.steps.pop()) |step| {
        self.work();
        if (self.choiceAt(step.choice).retired) continue;
        const idx = try self.nodeFor(gpa, store, step.var_) orelse continue;
        try self.addReach(gpa, store, idx, step.choice);
    }
}

fn addReach(self: *PendingChoices, gpa: Allocator, store: *const Store, idx: NodeIdx, choice: ChoiceIdx) Allocator.Error!void {
    if ((try self.members.getOrPut(gpa, .{ .node = idx, .choice = choice })).found_existing) return;
    const index: u32 = @intCast(self.reaches.items.len);
    try self.reaches.append(gpa, .{ .choice = choice, .next = .none });
    const node = self.nodeAt(idx);
    if (node.last_reach.get()) |last| {
        self.reaches.items[last].next = .some(index);
    } else node.first_reach = .some(index);
    node.last_reach = .some(index);
    node.reach_count += 1;
    self.forgetAnswers();
    self.parts.clearRetainingCapacity();
    try appendParts(store, gpa, node.content, &self.parts, false);
    for (self.parts.items) |part| {
        self.work();
        try self.steps.append(gpa, .{ .var_ = part, .choice = choice });
    }
}

/// Prepare to ask which variables the open choices of `scope` decide, in the
/// scope of `deferred`, the requirements waiting to be related there. With
/// `links`, a choice whose signature is a deferred copy is linked first.
/// `values` are types whose own constrained variables count as receivers with
/// open choices, for the scope `any`.
pub fn ask(self: *PendingChoices, checker: anytype, scope: Scope, deferred: anytype, values: []const Var, links: bool) Allocator.Error!void {
    std.debug.assert(checker.probe_depth == 0);
    const gpa = checker.gpa;
    const store: *Store = checker.types;
    try self.update(checker);
    if (links) while (try self.linkSignatures(checker)) try self.update(checker);

    self.scope = scope;
    self.question += 1;
    // Neither answers that types of an earlier question decided nor, for
    // every open choice, ones from before a receiver was quantified hold.
    if (scope == .any or self.question_has_types) self.beginRound(scope);
    self.question_has_types = false;
    self.parts.clearRetainingCapacity();
    for (deferred) |waiting| {
        self.work();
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
fn walkTypes(self: *PendingChoices, gpa: Allocator, store: *Store, comptime field: enum { deferred_reach, asked_receiver }) Allocator.Error!void {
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
    if (store.classEvents().len != 0) try self.update(checker);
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
            try self.frames.append(gpa, .{ .node = idx, .next = node.first_reach });
            try self.visited.append(gpa, idx);
            if (node.deferred_reach == self.question) break :search true;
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
        switch (choice.source) {
            .constraint, .parked => {},
            .copied, .copied_receiver => |copied| if (checker.instantiation_dispatchers.items[copied].deferred_enqueued) {
                choice.retired = true;
            },
        }
        if (choice.retired) {
            self.unlinkReach(frame, index, reach);
            continue;
        }
        frame.previous = .some(index);
        switch (choice.source) {
            .constraint => |constraint| {
                const receiver = self.liveNode(constraint.receiver);
                const node = self.nodeAt(receiver);
                if (node.receiver and self.scope.includes(self.rankOf(store, receiver))) break :search true;
                if (node.asked_receiver == self.question) break :search true;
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
            .copied_receiver, .parked => if (self.scope == .any) break :search true,
        }
    };
    if (decided) {
        for (self.frames.items) |frame| self.nodeAt(frame.node).answers[kind] = .{ .round = round, .decided = true };
    } else {
        for (self.visited.items) |idx| self.nodeAt(idx).answers[kind] = .{ .round = round, .decided = false };
    }
    return decided;
}

fn unlinkReach(self: *PendingChoices, frame: *const Frame, index: u32, reach: Reach) void {
    const node = self.nodeAt(frame.node);
    if (frame.previous.get()) |previous| {
        self.reaches.items[previous].next = reach.next;
    } else node.first_reach = reach.next;
    if (reach.next == .none) node.last_reach = frame.previous;
    node.reach_count -= 1;
    _ = self.members.remove(.{ .node = frame.node, .choice = self.reaches.items[index].choice });
}
