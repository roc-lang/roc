//! Generated structural codecs under `.boxy` (design.md "Dictionaries",
//! "Workers And Hidden Inputs", "Function Values"): the parser and
//! encoder workers of one checked generated-codec derivation, and the
//! compiler-owned serialization intrinsics they hand to format methods.
//!
//! A derivation is lowered once per content identity, as a *family* of
//! workers: an erased constructor (the dictionary entry of `parser_for` or
//! `encoder_for`), the runtime callable the constructor returns, one direct
//! helper per encoded or parsed type, and the erased callbacks the format's
//! container methods receive. Every format method call is the exact checked
//! call of the derivation's contract (or of a nested structural derivation's
//! contract the family reaches), selected by method name and subject type.
//!
//! The constructor evaluates `rename_field` for every record field the
//! family reaches, in the order the checked codec visits them, and the
//! runtime callable captures the encoding and those names. Every helper
//! takes the encoding and the names as trailing arguments.

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const check = @import("check");
const layout = @import("layout");
const lir_core = @import("lir_core");

const types = @import("types.zig");
const lower = @import("lower.zig");
const Body = @import("body.zig");
const layouts_mod = @import("layouts.zig");

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;
const static_dispatch = check.StaticDispatchRegistry;
const LIR = lir_core.LIR;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const TypeId = types.TypeId;
const NameId = types.NameId;
const ModuleIndex = types.ModuleIndex;
const Program = lower.Program;
const WorkerId = lower.WorkerId;
const Builder = Body.Builder;
const invariant = types.invariant;
const invariantFmt = types.invariantFmt;

const DerivationId = static_dispatch.GeneratedCodecDerivationId;

/// Whether a generated codec parses or encodes.
pub const Kind = enum(u8) { parser, encoder };

/// A contract call's selection key: its method and its subject type, or
/// null for a subject-free call.
const CallKey = struct { method: NameId, subject: ?TypeId };

/// What a contract call resolved to.
const Resolved = union(enum) {
    /// A procedure, through its checked evidence edge. One that reaches a
    /// local procedure (a method of a type declared in a function body) is
    /// the family's captured value `local`.
    callable: struct { node: static_dispatch.EvidenceNodeId, fn_ty: TypeId, checked_fn: checked.CheckedTypeId, env: types.Env, local: ?u32 = null },
    /// A nested generated derivation, walked structurally by this family.
    structural: DerivationId,
    /// A call checking rejected.
    checked_error: TypeId,
    /// A call on a type variable of the definition the contract was derived
    /// in, whose evidence the use supplies: the family's captured value
    /// `local`, of the call's callable type `fn_ty`.
    forwarded: struct { local: u32, fn_ty: TypeId },
};

const FamilyKey = struct { kind: Kind, digest: [32]u8 };

/// One renamed record field the constructor computes.
const NameEntry = struct { record: TypeId, label: NameId };

/// A function value the family captures, at the family's type `fn_ty`: the
/// target of contract call `call` of the family's module's table, which a
/// local procedure implements or whose evidence reaches one
/// (`EvidenceNode.reaches_local_procedure`), or the dictionary a use supplies
/// for a forwarded call, by the call's position in `forwardedRefs` order.
const LocalCall = struct {
    source: union(enum) { contract_call: u32, forwarded: u32 },
    fn_ty: TypeId,
};

/// A dictionary slot in a codec family's type table for a `.constraint`
/// evidence reference inside a `.callable` target's nested evidence.
const DictSlot = struct {
    forwarded_pos: u32,
    ref_index: u32,
    fn_ty: ?TypeId,
};

/// The generated codec workers of one derivation at one instantiation.
pub const Family = struct {
    module: ModuleIndex,
    /// The family's type variables (the derivation's), which every family
    /// worker takes as hidden descriptors.
    env: types.Env,
    kind: Kind,
    root: DerivationId,
    /// The value type the codec reads or writes.
    shape: TypeId,
    encoding: TypeId,
    state: TypeId,
    /// `encoding -> runtime`.
    constructor_fn: TypeId,
    /// The runtime callable's function type.
    runtime_fn: TypeId,
    calls: std.AutoHashMapUnmanaged(CallKey, Resolved) = .empty,
    names: std.ArrayList(NameEntry) = .empty,
    /// The first name of each record's fields, by record type.
    record_names: collections.DenseMapUnmanaged(TypeId, u32) = .empty,
    /// Explicit dict key route by dict type (`TypeId`) and key type (`TypeId`).
    dict_routes: collections.DenseMapUnmanaged(TypeId, static_dispatch.DictKeyRoute) = .empty,
    key_routes: collections.DenseMapUnmanaged(TypeId, static_dispatch.DictKeyRoute) = .empty,
    /// The function values the family calls: targets that reach a local
    /// procedure, whose values a use builds in its own body, where that
    /// procedure's context is in reach, and the dictionaries of forwarded
    /// calls, which a use supplies from its own evidence. The constructor
    /// captures them.
    locals: std.ArrayList(LocalCall) = .empty,
    /// Dictionaries of `.constraint` entries inside `.callable` calls'
    /// nested evidence, passed through the family's type table.
    dict_slots: std.ArrayList(DictSlot) = .empty,
    /// How many of `locals` are forwarded dictionaries.
    forwarded_count: u32 = 0,
    /// The tuple of every renamed name, then every captured function value
    /// (the empty record when there are none).
    names_ty: TypeId,
    /// A `Try` type whose declaration builds the family's other `Try`s.
    try_template: TypeId,
};

/// What one generated codec worker does.
pub const PieceKind = enum(u8) {
    /// The erased `parser_for`/`encoder_for` entry.
    constructor,
    /// The runtime callable the constructor returns.
    runtime,
    /// `a`: value type, `b`: result type.
    encode_helper,
    /// `a`: value type, `b`: result type.
    parse_helper,
    /// `a`: record type.
    record_body,
    /// `a`: tuple type.
    tuple_body,
    /// `a`: list type.
    list_body,
    /// `a`: dict type.
    dict_body,
    /// `a`: union type, `b`: tag name.
    tag_body,
    /// `a`: value type, `b`: writer function type.
    value_thunk,
    /// `a`: key type, `b`: writer function type.
    key_thunk,
    /// `a`: union type, `b`: the `parse_tag_union` function type.
    tag_spec,
    /// `a`: iterator type. Not part of a family.
    field_names_step,
};

/// One generated codec worker: its family (absent for a piece of none),
/// kind, and kind-specific operands.
pub const Piece = struct { family: collections.OptionalU32, kind: PieceKind, a: u32 = 0, b: u32 = 0 };

/// What a piece's `a` and `b` hold, for a stored function naming it.
pub const PieceOperands = enum { none, types, type_and_name, type_and_word };

/// What a piece of `kind` holds in its `a` and `b`.
pub fn pieceOperands(kind: PieceKind) PieceOperands {
    return switch (kind) {
        .constructor, .runtime => .none,
        .encode_helper, .parse_helper, .value_thunk, .key_thunk, .tag_spec => .types,
        .tag_body => .type_and_name,
        .record_body, .tuple_body, .list_body, .dict_body, .field_names_step => .type_and_word,
    };
}

/// The derivation of `piece`'s family, by which a stored function names the
/// family, absent for a piece of none.
pub fn pieceFamilyRoot(program: *const Program, piece: Piece) collections.OptionalU32 {
    const family = piece.family.get() orelse return .none;
    return .some(@backingInt(program.codec.families.items[family].root));
}

/// The worker of a piece a stored function names: `root` is its family's
/// derivation in `module`'s plans (`pieceFamilyRoot`).
pub fn restorePiece(program: *Program, module: ModuleIndex, root: collections.OptionalU32, kind: PieceKind, a: u32, b: u32, params: []const TypeId, ret: TypeId, captures: []const TypeId) Allocator.Error!WorkerId {
    const family: collections.OptionalU32 = if (root.get()) |derivation| .some(try familyFor(program, module, @fromBackingInt(derivation))) else .none;
    const erased = switch (kind) {
        .encode_helper, .parse_helper => false,
        .constructor, .runtime, .record_body, .tuple_body, .list_body, .dict_body, .tag_body, .value_thunk, .key_thunk, .tag_spec, .field_names_step => true,
    };
    return try pieceWorker(program, module, .{ .family = family, .kind = kind, .a = a, .b = b }, params, ret, captures, erased);
}

/// The program's generated codec families and workers.
pub const State = struct {
    families: std.ArrayList(Family) = .empty,
    family_ids: std.AutoHashMapUnmanaged(FamilyKey, u32) = .empty,
    pieces: std.ArrayList(Piece) = .empty,
    /// The captured value types of each piece's worker, by piece index.
    piece_captures: std.ArrayList([]const TypeId) = .empty,
    piece_ids: std.AutoHashMapUnmanaged(Piece, WorkerId) = .empty,

    pub fn deinit(self: *State, allocator: Allocator) void {
        for (self.families.items) |*family| {
            family.calls.deinit(allocator);
            family.names.deinit(allocator);
            family.record_names.deinit(allocator);
            family.dict_routes.deinit(allocator);
            family.key_routes.deinit(allocator);
            family.locals.deinit(allocator);
            family.dict_slots.deinit(allocator);
        }
        self.families.deinit(allocator);
        self.family_ids.deinit(allocator);
        self.pieces.deinit(allocator);
        self.piece_captures.deinit(allocator);
        self.piece_ids.deinit(allocator);
    }
};

// -- Families --

/// A contract type: its variables are the family's type variables, and its
/// undetermined field kinds commit to `required`, as no caller pins them.
fn convertIn(program: *Program, env: types.Env, ty: checked.CheckedTypeId) Allocator.Error!TypeId {
    var converter = program.converter();
    converter.seal_undetermined_kinds = true;
    return converter.convert(env.module, ty, env);
}

/// The type variables of a derivation: those its constructor type mentions
/// outside the value shape, in first-visit order, each bound to the family's
/// variable at its index. The shape's own variables (an uninhabited payload,
/// say) seal to their defaults: the shape is the contract's, and only the
/// results' rows vary with a use. A variable that seals to its row default is
/// no variable of the family either: no generated code can produce a value at
/// such a row's tail, so a use wider than the sealed row converts at
/// `constructorAt` (design.md "Sealed Result Rows"). Nor is a variable the
/// family's representation never holds: the phantom `_shape` argument of
/// `Encoding.FieldName.FieldNames` and `Encoding.FieldName` is no runtime
/// data (`types.nominalHoldsArguments`), so no use's type relates it and no
/// descriptor could describe a value of it.
fn contractEnv(program: *Program, module: ModuleIndex, constructor_ty: checked.CheckedTypeId, shape_ty: checked.CheckedTypeId, forwarded_subjects: []const checked.CheckedTypeId) Allocator.Error!types.Env {
    const allocator = program.allocator;
    const store = program.module(module).types();
    var vars: std.ArrayList(checked.CheckedTypeId) = .empty;
    defer vars.deinit(allocator);
    program.store.beginCheckedWalk();
    defer program.store.endCheckedWalk();
    var pending: std.ArrayList(checked.CheckedTypeId) = .empty;
    defer pending.deinit(allocator);
    // The shape's types are visited first and contribute no variables.
    try pending.append(allocator, constructor_ty);
    try pending.append(allocator, shape_ty);
    var shape_done = false;
    while (pending.pop()) |ty| {
        if (!shape_done and pending.items.len == 0 and ty == constructor_ty) shape_done = true;
        if (!try program.store.visitChecked(ty)) continue;
        const start = pending.items.len;
        switch (store.payload(ty)) {
            // A forwarded call's subject is a variable of the family even
            // inside the shape: each use supplies its type and its codec.
            .flex, .rigid => if ((shape_done or std.mem.findScalar(checked.CheckedTypeId, forwarded_subjects, ty) != null) and
                !store.payload(ty).variableSealsToRowDefault()) try vars.append(allocator, ty),
            .alias => |alias| try pending.append(allocator, alias.backing),
            .record => |record| {
                for (0..record.fields.len()) |field_index| {
                    const field = record.fields.get(field_index);
                    try pending.append(allocator, field.ty);
                }
                try pending.append(allocator, record.ext);
            },
            .tuple => |items| try pending.appendSlice(allocator, items),
            .nominal => |nominal| if (types.nominalHoldsArguments(nominal)) try pending.appendSlice(allocator, nominal.args),
            .function => |function| {
                try pending.appendSlice(allocator, function.args);
                try pending.append(allocator, function.ret);
            },
            .tag_union => |tag_union| {
                for (0..tag_union.tags.len()) |tag_index| {
                    const tag = tag_union.tags.get(tag_index);
                    try pending.appendSlice(allocator, tag.args);
                }
                try pending.append(allocator, tag_union.ext);
            },
            .empty_record, .empty_tag_union => {},
            .pending, .field_kind, .err => invariant("a generated codec contract's type is not a checked type"),
        }
        // Components are visited in source order.
        std.mem.reverse(checked.CheckedTypeId, pending.items[start..]);
    }
    const arena = program.arena.allocator();
    const bound = try arena.alloc(TypeId, vars.items.len);
    for (bound, 0..) |*slot, index| slot.* = try program.store.variable(@intCast(index));
    return .{ .module = module, .vars = try arena.dupe(checked.CheckedTypeId, vars.items), .bound = bound };
}

fn listElem(program: *Program, list_ty: TypeId) TypeId {
    return switch (program.store.get(list_ty)) {
        .list => |elem| elem,
        .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a generated codec's list operand is not a list"),
    };
}

fn functionOf(program: *Program, ty: TypeId) @FieldType(types.Node, "function") {
    return switch (program.store.get(ty)) {
        .function => |function| function,
        .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a generated codec's callable type is not a function type"),
    };
}

fn fnArgs(program: *Program, ty: TypeId) []const TypeId {
    return program.store.span(functionOf(program, ty).args);
}

fn fnRet(program: *Program, ty: TypeId) TypeId {
    return functionOf(program, ty).ret;
}

/// The family of derivation `id` of `module`'s plan table.
pub fn familyFor(program: *Program, module: ModuleIndex, id: DerivationId) Allocator.Error!u32 {
    const state = &program.codec;
    const allocator = program.allocator;
    const table = program.module(module).view.static_dispatch_plans;
    const derivation = table.generated_codec_derivations.items()[@backingInt(id)];
    const kind: Kind = switch (derivation.kind) {
        .parser => .parser,
        .encoder => .encoder,
        .equality, .hash => invariant("a derived comparison's contract named a codec family"),
    };
    const key: FamilyKey = .{ .kind = kind, .digest = derivation.content.bytes };
    if (state.family_ids.get(key)) |existing| return existing;

    const forwarded_refs = try forwardedRefs(allocator, table, id);
    defer allocator.free(forwarded_refs);
    const forwarded_subjects = try forwardedSubjects(program, module, table, id);
    defer allocator.free(forwarded_subjects);
    const env = try contractEnv(program, module, derivation.constructor_ty, derivation.shape_ty, forwarded_subjects);
    const constructor_fn = try convertIn(program, env, derivation.constructor_ty);
    if (fnArgs(program, constructor_fn).len != 1) invariant("a generated codec constructor does not take one encoding");
    const encoding_ty = fnArgs(program, constructor_fn)[0];
    const runtime_fn = fnRet(program, constructor_fn);
    const runtime_args = fnArgs(program, runtime_fn);
    const state_ty = switch (kind) {
        .parser => if (runtime_args.len == 1) runtime_args[0] else invariant("a generated parser's runtime does not take one state"),
        .encoder => if (runtime_args.len == 2) runtime_args[1] else invariant("a generated encoder's runtime does not take a value and a state"),
    };
    const shape = try convertIn(program, env, derivation.shape_ty);
    // The codec walks a value whose shape its contract fixes. The encoding
    // and the state can hold the family's variables: a format type declared
    // in a function body lists the variables of the function it depends on
    // as hidden arguments, which name the instance's types.
    // Only a forwarded call's subject, a variable of the family, can leave it
    // open.
    if (forwarded_subjects.len == 0 and !try program.converter().representationClosed(shape)) {
        invariant("a generated codec's value shape is open");
    }

    const index: u32 = @intCast(state.families.items.len);
    try state.families.append(allocator, .{
        .module = module,
        .env = env,
        .kind = kind,
        .root = id,
        .shape = shape,
        .encoding = encoding_ty,
        .state = state_ty,
        .constructor_fn = constructor_fn,
        .runtime_fn = runtime_fn,
        .names_ty = undefined,
        .try_template = fnRet(program, runtime_fn),
    });
    try state.family_ids.put(allocator, key, index);
    try collectCalls(program, index, forwarded_refs);
    try planNames(program, index);
    return index;
}

/// The method name of a call's selection key.
fn methodName(program: *Program, text: []const u8) Allocator.Error!NameId {
    return program.store.internName(text);
}

/// The selection-key form of a subject type: a format method's subject is
/// structural, so nominal layers that the codec walks through (user
/// nominals and `Try`) are peeled, and a padded nominal's backing is its
/// record row. A codec boundary method keeps its exact subject, whose nominal
/// identity selects the codec.
fn subjectKey(program: *Program, method: NameId, ty: TypeId) Allocator.Error!TypeId {
    const text = program.store.nameText(method);
    if (std.mem.eql(u8, text, "encoder_for") or std.mem.eql(u8, text, "parser_for")) return ty;
    var current = ty;
    while (true) {
        switch (program.store.get(current)) {
            .nominal => |nominal| {
                if (!peelable(nominal)) return current;
                current = try program.converter().backing(current);
            },
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => return try program.store.recordRow(current),
        }
    }
}

/// Whether a codec walks through a nominal to its backing: a user nominal
/// or `Try` (whose null and missing forms the codec reads first).
fn peelable(nominal: types.Nominal) bool {
    const builtin = nominal.builtin orelse return nominal.has_backing;
    return builtin == .try_;
}

fn appendNodeConstraintRefs(
    allocator: Allocator,
    table: *const static_dispatch.StaticDispatchPlanTable,
    root_node: static_dispatch.EvidenceNodeId,
    refs: *std.ArrayList(u32),
    refs_seen: *collections.DenseMapUnmanaged(u32, void),
    nodes_seen: *collections.DenseMapUnmanaged(static_dispatch.EvidenceNodeId, void),
    nested_codecs: *std.ArrayList(DerivationId),
    visited_codecs: *collections.DenseMapUnmanaged(DerivationId, void),
) Allocator.Error!void {
    const Task = union(enum) {
        node: static_dispatch.EvidenceNodeId,
        span: @TypeOf(@as(static_dispatch.EvidenceNested, undefined).resolved),
    };
    var stack: std.ArrayList(Task) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, .{ .node = root_node });
    while (stack.pop()) |task| switch (task) {
        .node => |node_id| {
            if ((try nodes_seen.getOrPut(allocator, node_id)).found_existing) continue;
            const node = table.evidenceNode(node_id);
            switch (node.nested) {
                .from_callable => {},
                .recursive => |repeated| try stack.append(allocator, .{ .node = repeated }),
                .resolved, .through_alias => |span| try stack.append(allocator, .{ .span = span }),
            }
        },
        .span => |span| {
            const slice = table.evidence_refs.items()[span.start..][0..span.len];
            for (slice, 0..) |ref, offset| {
                const ref_index: u32 = span.start + @as(u32, @intCast(offset));
                switch (ref.resolution) {
                    .constraint => if (!(try refs_seen.getOrPut(allocator, ref_index)).found_existing) {
                        try refs.append(allocator, ref_index);
                    },
                    .direct, .structural, .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
                }
            }
            var rev = slice.len;
            while (rev > 0) {
                rev -= 1;
                const ref = slice[rev];
                if (ref.callable_contracts.len != 0) {
                    try stack.append(allocator, .{ .span = ref.callable_contracts });
                }
                switch (ref.resolution) {
                    .direct => |nested_node| try stack.append(allocator, .{ .node = nested_node }),
                    .structural => |structural| if (structural.generated_codec_derivation) |nested| {
                        if (!(try visited_codecs.getOrPut(allocator, nested)).found_existing) {
                            try nested_codecs.append(allocator, nested);
                        }
                    },
                    .constraint, .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
                }
            }
        },
    };
}

/// The `evidence_refs` entries the forwarded calls and nested `.callable`
/// `.constraint` requirements of contract `root` and of the contracts it
/// nests name, in a fixed order: contracts in first-visit order of a
/// depth-first walk over nested calls, and each contract's calls in order.
/// Equal contracts list their forwarded calls in the same order, whichever
/// module recorded them, so a family's forwarded dictionaries are numbered by
/// it and a use supplies them in it.
fn forwardedRefs(allocator: Allocator, table: *const static_dispatch.StaticDispatchPlanTable, root: DerivationId) Allocator.Error![]u32 {
    var refs: std.ArrayList(u32) = .empty;
    errdefer refs.deinit(allocator);
    if (!table.generated_codec_derivations.items()[@backingInt(root)].forwarded) return try refs.toOwnedSlice(allocator);
    var refs_seen: collections.DenseMapUnmanaged(u32, void) = .empty;
    defer refs_seen.deinit(allocator);
    var nodes_seen: collections.DenseMapUnmanaged(static_dispatch.EvidenceNodeId, void) = .empty;
    defer nodes_seen.deinit(allocator);
    var pending: std.ArrayList(DerivationId) = .empty;
    defer pending.deinit(allocator);
    var visited: collections.DenseMapUnmanaged(DerivationId, void) = .empty;
    defer visited.deinit(allocator);
    try pending.append(allocator, root);
    try visited.put(allocator, root, {});
    while (pending.pop()) |id| {
        const calls = table.generated_codec_derivations.items()[@backingInt(id)].callsSlice(table);
        const nested_start = pending.items.len;
        for (calls) |call| switch (call.resolution) {
            .forwarded => |ref| if (!(try refs_seen.getOrPut(allocator, ref)).found_existing) try refs.append(allocator, ref),
            .callable => |node_id| try appendNodeConstraintRefs(
                allocator,
                table,
                node_id,
                &refs,
                &refs_seen,
                &nodes_seen,
                &pending,
                &visited,
            ),
            .structural, .pending, .checked_error => {},
        };
        for (calls) |call| switch (call.resolution) {
            .structural => |nested| if (!(try visited.getOrPut(allocator, nested)).found_existing) try pending.append(allocator, nested),
            .forwarded, .callable, .pending, .checked_error => {},
        };
        std.mem.reverse(DerivationId, pending.items[nested_start..]);
    }
    return try refs.toOwnedSlice(allocator);
}

const SnapshotPair = struct {
    outer: checked.CheckedTypeId,
    inner: checked.CheckedTypeId,
};

const SnapshotLeaves = collections.DenseMapUnmanaged(checked.CheckedTypeId, []const checked.CheckedTypeId);

fn unwrapCheckedAlias(
    store: *const checked.CheckedTypeStoreView,
    ty_in: checked.CheckedTypeId,
) checked.CheckedTypeId {
    var ty = ty_in;
    while (store.payload(ty) == .alias) {
        ty = store.payload(ty).alias.backing;
    }
    return ty;
}

fn findRecordFieldInRow(
    store: *const checked.CheckedTypeStoreView,
    record_in: checked.CheckedRecordType,
    name: anytype,
) ?checked.CheckedTypeId {
    var record = record_in;
    while (true) {
        for (0..record.fields.len()) |i| {
            const field = record.fields.get(i);
            if (field.name == name) return field.ty;
        }
        const ext = unwrapCheckedAlias(store, record.ext);
        const payload = store.payload(ext);
        if (payload != .record) return null;
        record = payload.record;
    }
}

fn findTagInUnion(
    store: *const checked.CheckedTypeStoreView,
    tu_in: checked.CheckedTagUnionType,
    name: anytype,
    arg_len: usize,
) ?[]const checked.CheckedTypeId {
    var tu = tu_in;
    while (true) {
        for (0..tu.tags.len()) |i| {
            const tag = tu.tags.get(i);
            if (tag.name == name and tag.args.len == arg_len) return tag.args;
        }
        const ext = unwrapCheckedAlias(store, tu.ext);
        const payload = store.payload(ext);
        if (payload != .tag_union) return null;
        tu = payload.tag_union;
    }
}

/// Correlate `inner`'s snapshot variables against `outer` by walking structural
/// components in parallel. Returns unique `(inner_var, outer_ty)` bindings in
/// first-visit order.
fn correlateCheckedRoots(
    allocator: Allocator,
    store: *const checked.CheckedTypeStoreView,
    initial_pairs: []const SnapshotPair,
    bindings: *std.ArrayList(SnapshotPair),
) Allocator.Error!void {
    var pending: std.ArrayList(SnapshotPair) = .empty;
    defer pending.deinit(allocator);
    var visited: std.AutoHashMapUnmanaged(SnapshotPair, void) = .empty;
    defer visited.deinit(allocator);
    var seen_inner: collections.DenseMapUnmanaged(checked.CheckedTypeId, void) = .empty;
    defer seen_inner.deinit(allocator);
    try pending.appendSlice(allocator, initial_pairs);
    while (pending.pop()) |pair| {
        if ((try visited.getOrPut(allocator, pair)).found_existing) continue;
        const inner_payload = store.payload(pair.inner);
        if (inner_payload == .alias) {
            try pending.append(allocator, .{ .outer = pair.outer, .inner = inner_payload.alias.backing });
            continue;
        }
        if (inner_payload == .flex or inner_payload == .rigid) {
            if (!inner_payload.variableSealsToRowDefault() and
                !(try seen_inner.getOrPut(allocator, pair.inner)).found_existing)
            {
                try bindings.append(allocator, pair);
            }
            continue;
        }
        const outer_payload = store.payload(pair.outer);
        if (outer_payload == .alias) {
            try pending.append(allocator, .{ .outer = outer_payload.alias.backing, .inner = pair.inner });
            continue;
        }
        switch (outer_payload) {
            .record => |outer_rec| if (inner_payload == .record) {
                const inner_rec = inner_payload.record;
                for (0..inner_rec.fields.len()) |i| {
                    const inner_field = inner_rec.fields.get(i);
                    if (findRecordFieldInRow(store, outer_rec, inner_field.name)) |outer_field_ty| {
                        try pending.append(allocator, .{ .outer = outer_field_ty, .inner = inner_field.ty });
                    }
                }
                try pending.append(allocator, .{ .outer = outer_rec.ext, .inner = inner_rec.ext });
            },
            .tag_union => |outer_tu| if (inner_payload == .tag_union) {
                const inner_tu = inner_payload.tag_union;
                for (0..inner_tu.tags.len()) |i| {
                    const inner_tag = inner_tu.tags.get(i);
                    if (findTagInUnion(store, outer_tu, inner_tag.name, inner_tag.args.len)) |outer_args| {
                        for (outer_args, inner_tag.args) |outer_arg, inner_arg| {
                            try pending.append(allocator, .{ .outer = outer_arg, .inner = inner_arg });
                        }
                    }
                }
                try pending.append(allocator, .{ .outer = outer_tu.ext, .inner = inner_tu.ext });
            },
            .tuple => |outer_items| if (inner_payload == .tuple and outer_items.len == inner_payload.tuple.len) {
                for (outer_items, inner_payload.tuple) |outer_item, inner_item| {
                    try pending.append(allocator, .{ .outer = outer_item, .inner = inner_item });
                }
            },
            .nominal => |outer_nom| if (inner_payload == .nominal) {
                const inner_nom = inner_payload.nominal;
                if (outer_nom.origin_module == inner_nom.origin_module and
                    outer_nom.source_decl == inner_nom.source_decl and
                    outer_nom.args.len == inner_nom.args.len)
                {
                    for (outer_nom.args, inner_nom.args) |outer_arg, inner_arg| {
                        try pending.append(allocator, .{ .outer = outer_arg, .inner = inner_arg });
                    }
                }
            },
            .function => |outer_fn| if (inner_payload == .function and outer_fn.args.len == inner_payload.function.args.len) {
                const inner_fn = inner_payload.function;
                for (outer_fn.args, inner_fn.args) |outer_arg, inner_arg| {
                    try pending.append(allocator, .{ .outer = outer_arg, .inner = inner_arg });
                }
                try pending.append(allocator, .{ .outer = outer_fn.ret, .inner = inner_fn.ret });
            },
            .flex, .rigid, .empty_record, .empty_tag_union, .pending, .field_kind, .err, .alias => {},
        }
    }
}

fn appendMappedSubjectLeaves(
    program: *Program,
    store: *const checked.CheckedTypeStoreView,
    snapshot_map: *const SnapshotLeaves,
    root_ty: checked.CheckedTypeId,
    leaves: *std.ArrayList(checked.CheckedTypeId),
) Allocator.Error!void {
    const allocator = program.allocator;
    var seen: collections.DenseMapUnmanaged(checked.CheckedTypeId, void) = .empty;
    defer seen.deinit(allocator);
    var pending: std.ArrayList(checked.CheckedTypeId) = .empty;
    defer pending.deinit(allocator);
    try pending.append(allocator, root_ty);
    while (pending.pop()) |ty| {
        if ((try seen.getOrPut(allocator, ty)).found_existing) continue;
        switch (store.payload(ty)) {
            .flex, .rigid => if (snapshot_map.get(ty)) |mapped| {
                try leaves.appendSlice(allocator, mapped);
            } else if (!store.payload(ty).variableSealsToRowDefault()) {
                try leaves.append(allocator, ty);
            },
            .alias => |alias| try pending.append(allocator, alias.backing),
            .record => |record| {
                for (0..record.fields.len()) |field_index| {
                    try pending.append(allocator, record.fields.get(field_index).ty);
                }
                try pending.append(allocator, record.ext);
            },
            .tuple => |items| try pending.appendSlice(allocator, items),
            .nominal => |nominal| if (types.nominalHoldsArguments(nominal)) try pending.appendSlice(allocator, nominal.args),
            .function => |function| {
                try pending.appendSlice(allocator, function.args);
                try pending.append(allocator, function.ret);
            },
            .tag_union => |tag_union| {
                for (0..tag_union.tags.len()) |tag_index| {
                    try pending.appendSlice(allocator, tag_union.tags.get(tag_index).args);
                }
                try pending.append(allocator, tag_union.ext);
            },
            .empty_record, .empty_tag_union => {},
            .pending, .field_kind, .err => invariant("a generated codec contract's subject is not a checked type"),
        }
    }
}

fn nestedSubjectLeaves(
    program: *Program,
    arena: Allocator,
    store: *const checked.CheckedTypeStoreView,
    table: *const static_dispatch.StaticDispatchPlanTable,
    parent_map: *const SnapshotLeaves,
    outer_subject_ty: ?checked.CheckedTypeId,
    outer_callable_ty: checked.CheckedTypeId,
    nested_id: DerivationId,
) Allocator.Error!SnapshotLeaves {
    const nested = table.generated_codec_derivations.items()[@backingInt(nested_id)];
    var initial_buf: [2]SnapshotPair = undefined;
    var initial_len: usize = 0;
    initial_buf[initial_len] = .{ .outer = outer_callable_ty, .inner = nested.constructor_ty };
    initial_len += 1;
    if (outer_subject_ty) |subject_ty| {
        initial_buf[initial_len] = .{ .outer = subject_ty, .inner = nested.shape_ty };
        initial_len += 1;
    }
    var bindings: std.ArrayList(SnapshotPair) = .empty;
    defer bindings.deinit(program.allocator);
    try correlateCheckedRoots(program.allocator, store, initial_buf[0..initial_len], &bindings);
    var child_map: SnapshotLeaves = .empty;
    for (bindings.items) |binding| {
        var mapped: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer mapped.deinit(program.allocator);
        try appendMappedSubjectLeaves(program, store, parent_map, binding.outer, &mapped);
        try child_map.put(arena, binding.inner, try arena.dupe(checked.CheckedTypeId, mapped.items));
    }
    return child_map;
}

const SubjectCodecTask = struct {
    id: DerivationId,
    map: SnapshotLeaves,
};

fn appendNodeConstraintSubjects(
    program: *Program,
    arena: Allocator,
    store: *const checked.CheckedTypeStoreView,
    table: *const static_dispatch.StaticDispatchPlanTable,
    parent_map: *const SnapshotLeaves,
    root_node: static_dispatch.EvidenceNodeId,
    subjects: *std.ArrayList(checked.CheckedTypeId),
    nodes_seen: *collections.DenseMapUnmanaged(static_dispatch.EvidenceNodeId, void),
    pending_codecs: *std.ArrayList(SubjectCodecTask),
    visited_codecs: *collections.DenseMapUnmanaged(DerivationId, void),
) Allocator.Error!void {
    const allocator = program.allocator;
    const Task = union(enum) {
        node: static_dispatch.EvidenceNodeId,
        span: @TypeOf(@as(static_dispatch.EvidenceNested, undefined).resolved),
    };
    var stack: std.ArrayList(Task) = .empty;
    defer stack.deinit(allocator);
    try stack.append(allocator, .{ .node = root_node });
    while (stack.pop()) |task| switch (task) {
        .node => |node_id| {
            if ((try nodes_seen.getOrPut(allocator, node_id)).found_existing) continue;
            const node = table.evidenceNode(node_id);
            switch (node.nested) {
                .from_callable => {},
                .recursive => |repeated| try stack.append(allocator, .{ .node = repeated }),
                .resolved, .through_alias => |span| try stack.append(allocator, .{ .span = span }),
            }
        },
        .span => |span| {
            for (table.evidence_refs.items()[span.start..][0..span.len]) |ref| {
                if (ref.callable_contracts.len != 0) try stack.append(allocator, .{ .span = ref.callable_contracts });
                switch (ref.resolution) {
                    .constraint => try appendMappedSubjectLeaves(program, store, parent_map, ref.dispatcher_ty, subjects),
                    .direct => |nested_node| try stack.append(allocator, .{ .node = nested_node }),
                    .structural => |structural| if (structural.generated_codec_derivation) |nested| {
                        if (!(try visited_codecs.getOrPut(allocator, nested)).found_existing) {
                            const nested_map = try nestedSubjectLeaves(
                                program,
                                arena,
                                store,
                                table,
                                parent_map,
                                structural.dispatcher_ty,
                                structural.callable_ty,
                                nested,
                            );
                            try pending_codecs.append(allocator, .{ .id = nested, .map = nested_map });
                        }
                    },
                    .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
                }
            }
        },
    };
}

/// The subject types of the forwarded calls and nested `.callable`
/// `.constraint` requirements of contract `root` and of the contracts it
/// nests, correlated back to `root`'s snapshot and expanded through aliases
/// and open rows to their variable leaves.
fn forwardedSubjects(program: *Program, module: ModuleIndex, table: *const static_dispatch.StaticDispatchPlanTable, root: DerivationId) Allocator.Error![]checked.CheckedTypeId {
    const allocator = program.allocator;
    const store = program.module(module).types();
    var subjects: std.ArrayList(checked.CheckedTypeId) = .empty;
    errdefer subjects.deinit(allocator);
    if (!table.generated_codec_derivations.items()[@backingInt(root)].forwarded) return try subjects.toOwnedSlice(allocator);
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    var nodes_seen: collections.DenseMapUnmanaged(static_dispatch.EvidenceNodeId, void) = .empty;
    defer nodes_seen.deinit(allocator);
    var pending: std.ArrayList(SubjectCodecTask) = .empty;
    defer pending.deinit(allocator);
    var visited: collections.DenseMapUnmanaged(DerivationId, void) = .empty;
    defer visited.deinit(allocator);
    try pending.append(allocator, .{ .id = root, .map = .empty });
    try visited.put(allocator, root, {});
    while (pending.pop()) |entry| {
        for (table.generated_codec_derivations.items()[@backingInt(entry.id)].callsSlice(table)) |call| switch (call.resolution) {
            .forwarded => try appendMappedSubjectLeaves(
                program,
                store,
                &entry.map,
                call.subject_ty.get() orelse invariant("a forwarded generated codec call has no subject"),
                &subjects,
            ),
            .callable => |node_id| try appendNodeConstraintSubjects(
                program,
                arena.allocator(),
                store,
                table,
                &entry.map,
                node_id,
                &subjects,
                &nodes_seen,
                &pending,
                &visited,
            ),
            .structural => |nested| if (!(try visited.getOrPut(allocator, nested)).found_existing) {
                const nested_map = try nestedSubjectLeaves(
                    program,
                    arena.allocator(),
                    store,
                    table,
                    &entry.map,
                    call.subject_ty.get(),
                    call.callable_ty,
                    nested,
                );
                try pending.append(allocator, .{ .id = nested, .map = nested_map });
            },
            .pending, .checked_error => {},
        };
    }
    return try subjects.toOwnedSlice(allocator);
}

/// The bindings, in the outer scope `outer_env`, of the variables contract
/// `nested_id` names, from the callable and subject types its use names.
pub fn nestedDerivationEnv(
    program: *Program,
    arena: Allocator,
    module: ModuleIndex,
    table: *const static_dispatch.StaticDispatchPlanTable,
    outer_env: types.Env,
    outer_subject_ty: ?checked.CheckedTypeId,
    outer_callable_ty: checked.CheckedTypeId,
    nested_id: DerivationId,
) Allocator.Error!types.Env {
    const store = program.module(module).types();
    const nested = table.generated_codec_derivations.items()[@backingInt(nested_id)];
    var initial_buf: [2]SnapshotPair = undefined;
    var initial_len: usize = 0;
    initial_buf[initial_len] = .{ .outer = outer_callable_ty, .inner = nested.constructor_ty };
    initial_len += 1;
    if (outer_subject_ty) |subject_ty| {
        initial_buf[initial_len] = .{ .outer = subject_ty, .inner = nested.shape_ty };
        initial_len += 1;
    }
    var bindings: std.ArrayList(SnapshotPair) = .empty;
    defer bindings.deinit(program.allocator);
    try correlateCheckedRoots(program.allocator, store, initial_buf[0..initial_len], &bindings);
    const vars = try arena.alloc(checked.CheckedTypeId, bindings.items.len);
    const bound = try arena.alloc(TypeId, bindings.items.len);
    for (bindings.items, vars, bound) |binding, *var_slot, *bound_slot| {
        var_slot.* = binding.inner;
        bound_slot.* = try convertIn(program, outer_env, binding.outer);
    }
    return .{ .module = module, .vars = vars, .bound = bound };
}

const NodeParamInfo = struct {
    module: ModuleIndex,
    params: []const static_dispatch.EvidenceParamRecord,
    env: types.Env,
    /// The scheme's row nodes whose positions `env` binds
    /// (`Program.typeAtUse`).
    row_nodes: []const lower.RowNode = &.{},
    bound: []TypeId,
};

/// The function type evidence `node` instantiates its target at: the one
/// checking recorded, or `call_fn` where it recorded none.
fn nodeCallable(program: *Program, env: types.Env, node: static_dispatch.EvidenceNode, call_fn: ?TypeId) Allocator.Error!?TypeId {
    return switch (node.instantiation) {
        .monomorphic => call_fn,
        .callable, .alias, .derived_from_callable => |ty| try convertIn(program, env, ty),
    };
}

fn nodeParamInfo(
    program: *Program,
    env: types.Env,
    module: ModuleIndex,
    table: *const static_dispatch.StaticDispatchPlanTable,
    node: static_dispatch.EvidenceNode,
    call_fn: ?TypeId,
) Allocator.Error!?NodeParamInfo {
    const allocator = program.allocator;
    switch (node.nested) {
        .from_callable, .recursive => return null,
        .resolved => switch (node.target.kind) {
            .procedure => |procedure| {
                const callee = try program.templateRefWorker(procedure.template);
                const target = program.worker(callee).*;
                const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                const bound = try program.boundTypesIn(module, env, callee, subst, try nodeCallable(program, env, node, call_fn));
                const key = target.key.template;
                const templates = program.module(key.module).view.checked_procedure_templates;
                const params = lower.poolSlice(
                    static_dispatch.EvidenceParamRecord,
                    templates.evidence_params_pool.items(),
                    templates.templates.items()[@backingInt(key.template)].evidence_params,
                );
                return .{
                    .module = key.module,
                    .params = params,
                    .env = .{ .module = key.module, .vars = target.scheme_vars, .bound = bound },
                    .row_nodes = target.generic_row_nodes,
                    .bound = bound,
                };
            },
            .local_proc => |local| {
                const scope_id = local.dispatch_scope orelse return null;
                const local_module = program.moduleByKey(local.module).index;
                const templates = program.module(local_module).view.checked_procedure_templates;
                const scope = templates.dispatch_scopes.items()[@backingInt(scope_id)];
                const vars = lower.poolSlice(checked.CheckedTypeId, templates.scheme_vars_pool.items(), scope.scheme_vars);
                const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                if (subst.len != vars.len) return null;
                const params = lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), scope.evidence_params);
                const bound = try allocator.alloc(TypeId, subst.len);
                errdefer allocator.free(bound);
                for (subst, bound) |checked_ty, *ty| ty.* = try convertIn(program, env, checked_ty);
                const root = program.module(local_module).bodies().exprType(local.expr);
                const at = try program.schemeAtUse(local_module, vars, templates.scopeNamedRowNodes(&scope), root, params, bound, try nodeCallable(program, env, node, call_fn));
                return .{
                    .module = local_module,
                    .params = params,
                    .env = at.env,
                    .row_nodes = at.row_nodes,
                    .bound = bound,
                };
            },
            .structural, .callable_binding => return null,
        },
        .through_alias => {
            const alias = node.target.alias orelse invariant("an alias-instantiated target has no alias binding");
            const alias_module = program.moduleByKey(alias.module).index;
            const alias_scope: struct {
                vars: []const checked.CheckedTypeId,
                named_row_nodes: []const checked.CheckedTypeId,
                root: checked.CheckedTypeId,
                params: []const static_dispatch.EvidenceParamRecord,
            } = switch (alias.binding) {
                .top_level => |pattern| blk: {
                    const template_id = program.callable_eval_by_pattern.get(.{ .module = alias_module, .pattern = pattern }) orelse
                        invariant("a method's alias binding has no callable-eval template");
                    const view = program.module(alias_module);
                    const template = view.view.callable_eval_templates.templates[@backingInt(template_id)];
                    const wrapper = program.wrapper_by_root.get(.{ .module = alias_module, .root = template.root }) orelse
                        invariant("a callable-eval template's root has no entry wrapper");
                    const owner = program.moduleByKey(.{ .bytes = wrapper.artifact.bytes });
                    const templates = owner.view.checked_procedure_templates;
                    const wrapper_template = templates.templates.items()[@backingInt(wrapper.template)];
                    break :blk .{
                        .vars = lower.poolSlice(checked.CheckedTypeId, templates.scheme_vars_pool.items(), wrapper_template.scheme_vars),
                        .named_row_nodes = templates.templateNamedRowNodes(&wrapper_template),
                        .root = template.checked_fn_root,
                        .params = lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), wrapper_template.evidence_params),
                    };
                },
                .local => |local| blk: {
                    const scope_id = local.dispatch_scope orelse return null;
                    const templates = program.module(alias_module).view.checked_procedure_templates;
                    const scope = templates.dispatch_scopes.items()[@backingInt(scope_id)];
                    break :blk .{
                        .vars = lower.poolSlice(checked.CheckedTypeId, templates.scheme_vars_pool.items(), scope.scheme_vars),
                        .named_row_nodes = templates.scopeNamedRowNodes(&scope),
                        .root = program.module(alias_module).bodies().exprType(local.lookup),
                        .params = lower.poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), scope.evidence_params),
                    };
                },
            };
            const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
            if (subst.len != alias_scope.vars.len) invariant("an alias edge's substitution differs from its alias's scope");
            const bound = try allocator.alloc(TypeId, subst.len);
            errdefer allocator.free(bound);
            for (subst, bound) |checked_ty, *ty| ty.* = try convertIn(program, env, checked_ty);
            const at = try program.schemeAtUse(alias_module, alias_scope.vars, alias_scope.named_row_nodes, alias_scope.root, alias_scope.params, bound, try nodeCallable(program, env, node, call_fn));
            return .{
                .module = alias_module,
                .params = alias_scope.params,
                .env = at.env,
                .row_nodes = at.row_nodes,
                .bound = bound,
            };
        },
    }
}

fn collectNodeDictSlots(
    program: *Program,
    arena: Allocator,
    family_index: u32,
    root_env: types.Env,
    module: ModuleIndex,
    table: *const static_dispatch.StaticDispatchPlanTable,
    root_node: static_dispatch.EvidenceNodeId,
    root_fn_ty: TypeId,
    forwarded_refs: []const u32,
    slots_seen: *collections.DenseMapUnmanaged(u32, void),
    codecs_seen: *collections.DenseMapUnmanaged(DerivationId, void),
) Allocator.Error!void {
    const Span = @TypeOf(@as(static_dispatch.EvidenceNested, undefined).resolved);
    const Task = union(enum) {
        node: struct { node: static_dispatch.EvidenceNodeId, call_fn: ?TypeId, env: types.Env },
        span: struct { span: Span, param_info: ?NodeParamInfo, owns_param_info: bool, env: types.Env },
        codec: struct { id: DerivationId, env: types.Env },
    };
    const allocator = program.allocator;
    var stack: std.ArrayList(Task) = .empty;
    defer {
        for (stack.items) |task| switch (task) {
            .span => |s| if (s.owns_param_info) if (s.param_info) |info| allocator.free(info.bound),
            .node, .codec => {},
        };
        stack.deinit(allocator);
    }
    var nodes_seen: collections.DenseMapUnmanaged(static_dispatch.EvidenceNodeId, void) = .empty;
    defer nodes_seen.deinit(allocator);
    try stack.append(allocator, .{ .node = .{ .node = root_node, .call_fn = root_fn_ty, .env = root_env } });
    while (stack.pop()) |task| switch (task) {
        .node => |entry| {
            if ((try nodes_seen.getOrPut(allocator, entry.node)).found_existing) continue;
            const node = table.evidenceNode(entry.node);
            const span = switch (node.nested) {
                .from_callable => continue,
                .recursive => |repeated| {
                    try stack.append(allocator, .{ .node = .{ .node = repeated, .call_fn = entry.call_fn, .env = entry.env } });
                    continue;
                },
                .resolved, .through_alias => |s| s,
            };
            const param_info = try nodeParamInfo(program, entry.env, module, table, node, entry.call_fn);
            try stack.append(allocator, .{ .span = .{ .span = span, .param_info = param_info, .owns_param_info = true, .env = entry.env } });
        },
        .span => |entry| {
            defer if (entry.owns_param_info) if (entry.param_info) |info| allocator.free(info.bound);
            const refs = table.evidence_refs.items()[entry.span.start..][0..entry.span.len];
            for (refs, 0..) |ref, offset| {
                const ref_index: u32 = entry.span.start + @as(u32, @intCast(offset));
                const param_fn: ?TypeId = if (entry.param_info) |info| blk: {
                    if (offset < info.params.len) {
                        break :blk try program.typeAtUse(info.module, info.params[offset].callable_ty, info.env, info.row_nodes);
                    }
                    break :blk null;
                } else null;
                if (ref.callable_contracts.len != 0) {
                    try stack.append(allocator, .{ .span = .{ .span = ref.callable_contracts, .param_info = null, .owns_param_info = false, .env = entry.env } });
                }
                switch (ref.resolution) {
                    .constraint => {
                        if (!(try slots_seen.getOrPut(allocator, ref_index)).found_existing) {
                            const pos = std.mem.findScalar(u32, forwarded_refs, ref_index) orelse
                                invariant("a codec callable constraint reference is outside its family's forwarded calls");
                            try program.codec.families.items[family_index].dict_slots.append(allocator, .{
                                .forwarded_pos = @intCast(pos),
                                .ref_index = ref_index,
                                .fn_ty = param_fn,
                            });
                        }
                    },
                    .direct => |nested_node| try stack.append(allocator, .{ .node = .{ .node = nested_node, .call_fn = param_fn, .env = entry.env } }),
                    .structural => |structural| if (structural.generated_codec_derivation) |nested| {
                        if (!(try codecs_seen.getOrPut(allocator, nested)).found_existing) {
                            const nested_env = try nestedDerivationEnv(
                                program,
                                arena,
                                module,
                                table,
                                entry.env,
                                structural.dispatcher_ty,
                                structural.callable_ty,
                                nested,
                            );
                            try stack.append(allocator, .{ .codec = .{ .id = nested, .env = nested_env } });
                        }
                    },
                    .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
                }
            }
        },
        .codec => |nested_entry| {
            const derivation = table.generated_codec_derivations.items()[@backingInt(nested_entry.id)];
            for (derivation.callsSlice(table)) |call| switch (call.resolution) {
                .forwarded => |ref_index| {
                    if (!(try slots_seen.getOrPut(allocator, ref_index)).found_existing) {
                        const pos = std.mem.findScalar(u32, forwarded_refs, ref_index) orelse
                            invariant("a codec nested derivation forwarded reference is outside its family's forwarded calls");
                        try program.codec.families.items[family_index].dict_slots.append(allocator, .{
                            .forwarded_pos = @intCast(pos),
                            .ref_index = ref_index,
                            .fn_ty = try convertIn(program, nested_entry.env, call.callable_ty),
                        });
                    }
                },
                .callable => |nested_node| try stack.append(allocator, .{ .node = .{
                    .node = nested_node,
                    .call_fn = try convertIn(program, nested_entry.env, call.callable_ty),
                    .env = nested_entry.env,
                } }),
                .structural => |sub_nested| if (!(try codecs_seen.getOrPut(allocator, sub_nested)).found_existing) {
                    const sub_env = try nestedDerivationEnv(
                        program,
                        arena,
                        module,
                        table,
                        nested_entry.env,
                        call.subject_ty.get(),
                        call.callable_ty,
                        sub_nested,
                    );
                    try stack.append(allocator, .{ .codec = .{ .id = sub_nested, .env = sub_env } });
                },
                .pending, .checked_error => {},
            };
        },
    };
}

/// Every call of the root derivation's contract and of each nested
/// structural derivation it reaches, by selection key.
fn collectCalls(program: *Program, family_index: u32, forwarded_refs: []const u32) Allocator.Error!void {
    const allocator = program.allocator;
    const module = program.codec.families.items[family_index].module;
    const root_env = program.codec.families.items[family_index].env;
    const table = program.module(module).view.static_dispatch_plans;
    const names = program.module(module).nameStore();
    const env_arena = program.arena.allocator();
    const VisitKey = struct { id: DerivationId, shape: TypeId };
    const CallDerivationTask = struct { id: DerivationId, env: types.Env, shape: TypeId };
    var visited: std.AutoHashMapUnmanaged(VisitKey, void) = .empty;
    defer visited.deinit(allocator);
    var pending: std.ArrayList(CallDerivationTask) = .empty;
    defer pending.deinit(allocator);
    var slots_seen: collections.DenseMapUnmanaged(u32, void) = .empty;
    defer slots_seen.deinit(allocator);
    var slot_codecs_seen: collections.DenseMapUnmanaged(DerivationId, void) = .empty;
    defer slot_codecs_seen.deinit(allocator);
    const root_id = program.codec.families.items[family_index].root;
    const root_shape = program.codec.families.items[family_index].shape;
    try pending.append(allocator, .{ .id = root_id, .env = root_env, .shape = root_shape });
    try visited.put(allocator, .{ .id = root_id, .shape = root_shape }, {});
    while (pending.pop()) |entry_task| {
        const derivation = table.generated_codec_derivations.items()[@backingInt(entry_task.id)];
        const env = entry_task.env;
        for (derivation.callsSlice(table), derivation.calls.start..) |call, call_index| {
            const method = try methodName(program, names.methodNameText(call.method));
            const raw_subject_mono: ?TypeId = if (call.subject_ty.get()) |subject_ty|
                try convertIn(program, env, subject_ty)
            else
                null;
            const subject: ?TypeId = if (raw_subject_mono) |subj_ty|
                try subjectKey(program, method, subj_ty)
            else
                null;
            const resolved: Resolved = switch (call.resolution) {
                .pending => invariant("a generated codec contract retained an unlinked call"),
                .checked_error => .{ .checked_error = try convertIn(program, env, call.callable_ty) },
                .callable => |node| .{ .callable = .{ .node = table.evidenceSource(node), .fn_ty = try convertIn(program, env, call.callable_ty), .checked_fn = call.callable_ty, .env = env } },
                .forwarded => |ref| .{ .forwarded = .{
                    .local = @intCast(std.mem.findScalar(u32, forwarded_refs, ref) orelse invariant("a forwarded generated codec call is outside its family's forwarded calls")),
                    .fn_ty = try convertIn(program, env, call.callable_ty),
                } },
                .structural => |nested| blk: {
                    const target_shape = raw_subject_mono orelse invariant("nested structural codec call lacked a subject");
                    if ((try visited.getOrPut(allocator, .{ .id = nested, .shape = target_shape })).found_existing == false) {
                        const nested_env = try nestedDerivationEnv(
                            program,
                            env_arena,
                            module,
                            table,
                            env,
                            call.subject_ty.get(),
                            call.callable_ty,
                            nested,
                        );
                        try pending.append(allocator, .{ .id = nested, .env = nested_env, .shape = target_shape });
                    }
                    break :blk .{ .structural = nested };
                },
            };
            const family = &program.codec.families.items[family_index];
            if (call.dict_key_route != .none) {
                const dict_ty = subject orelse invariant("generated dict key route call had no subject");
                const route_entry = try family.dict_routes.getOrPut(allocator, dict_ty);
                if (route_entry.found_existing) {
                    if (route_entry.value_ptr.* != call.dict_key_route) {
                        invariant("generated dict calls on one subject disagreed on dict key route");
                    }
                } else {
                    route_entry.value_ptr.* = call.dict_key_route;
                }
                const dict_args = builtinArgs(program, dict_ty, .dict) orelse invariant("dict key route subject was not a Dict nominal");
                const key_entry = try family.key_routes.getOrPut(allocator, dict_args[0]);
                if (key_entry.found_existing) {
                    if (key_entry.value_ptr.* != call.dict_key_route) {
                        invariant("generated dict calls on one key type disagreed on dict key route");
                    }
                } else {
                    key_entry.value_ptr.* = call.dict_key_route;
                }
            }
            const entry = try family.calls.getOrPut(allocator, .{ .method = method, .subject = subject });
            if (!entry.found_existing) {
                var value = resolved;
                switch (value) {
                    .callable => |*callable| if (table.evidenceNode(callable.node).reaches_local_procedure) {
                        callable.local = @intCast(family.locals.items.len);
                        try family.locals.append(allocator, .{ .source = .{ .contract_call = @intCast(call_index) }, .fn_ty = callable.fn_ty });
                    } else if (forwarded_refs.len != 0) {
                        try collectNodeDictSlots(program, env_arena, family_index, env, module, table, callable.node, callable.fn_ty, forwarded_refs, &slots_seen, &slot_codecs_seen);
                    },
                    .forwarded => |*forwarded| {
                        const position = forwarded.local;
                        forwarded.local = @intCast(family.locals.items.len);
                        try family.locals.append(allocator, .{ .source = .{ .forwarded = position }, .fn_ty = forwarded.fn_ty });
                        family.forwarded_count += 1;
                    },
                    .structural, .checked_error => {},
                }
                entry.value_ptr.* = value;
            }
        }
    }
}

fn lookupCall(program: *Program, family_index: u32, method_text: []const u8, subject: ?TypeId) Allocator.Error!Resolved {
    const method = try methodName(program, method_text);
    const key: CallKey = .{ .method = method, .subject = if (subject) |ty| try subjectKey(program, method, ty) else null };
    return program.codec.families.items[family_index].calls.get(key) orelse
        invariantFmt("a generated codec called {s}, which its checked contract does not record", .{method_text});
}

fn findCall(program: *Program, family_index: u32, method_text: []const u8, subject: TypeId) Allocator.Error!?Resolved {
    const method = try methodName(program, method_text);
    return program.codec.families.items[family_index].calls.get(.{ .method = method, .subject = try subjectKey(program, method, subject) });
}

// -- Shapes --

const Scalar = enum { bool, str, u8, i8, u16, i16, u32, i32, u64, i64, u128, i128, dec, f32, f64 };

const Shape = union(enum) {
    /// `Try(ok, [Null])`.
    null_try: struct { ok: TypeId },
    dict: struct { key: TypeId, value: TypeId },
    set: TypeId,
    /// A nominal whose codec is a checked procedure.
    custom: Resolved,
    /// The structural list type.
    list: TypeId,
    tuple: TypeId,
    box: TypeId,
    scalar: Scalar,
    /// A record or the empty record.
    record: TypeId,
    tag_union: TypeId,
};

fn scalarOf(program: *Program, ty: TypeId) ?Scalar {
    return switch (program.store.get(ty)) {
        .primitive => |primitive| switch (primitive) {
            inline .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .dec, .f32, .f64 => |tag| @field(Scalar, @tagName(tag)),
            .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => null,
        },
        .nominal => |nominal| if (nominal.builtin == .bool) .bool else null,
        .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => null,
    };
}

fn builtinArgs(program: *Program, ty: TypeId, builtin: checked.CheckedBuiltinNominal) ?[]const TypeId {
    return switch (program.store.get(ty)) {
        .nominal => |nominal| if (nominal.builtin == builtin) program.store.nominalArgs(nominal) else null,
        .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => null,
    };
}

fn tagByText(program: *Program, union_ty: TypeId, text: []const u8) ?types.Tag {
    const tag_union = switch (program.store.get(union_ty)) {
        .tag_union => |tag_union| tag_union,
        .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => return null,
    };
    for (program.store.tagSpan(tag_union.tags)) |tag| {
        if (std.mem.eql(u8, program.store.nameText(tag.name), text)) return tag;
    }
    return null;
}

/// Whether `ty` is the closed union of the one payload-free tag `text`.
fn isUnitTagUnion(program: *Program, ty: TypeId, text: []const u8) bool {
    const tag_union = switch (program.store.get(ty)) {
        .tag_union => |tag_union| tag_union,
        .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => return false,
    };
    if (tag_union.ext != null) return false;
    const tags = program.store.tagSpan(tag_union.tags);
    return tags.len == 1 and tags[0].payloads.len == 0 and std.mem.eql(u8, program.store.nameText(tags[0].name), text);
}

const TryParts = struct { union_ty: TypeId, ok: TypeId, err: TypeId };

fn tryParts(program: *Program, try_ty: TypeId) Allocator.Error!?TryParts {
    if (builtinArgs(program, try_ty, .try_) == null) return null;
    const backing = try program.converter().backing(try_ty);
    const ok = tagByText(program, backing, "Ok") orelse return null;
    const err = tagByText(program, backing, "Err") orelse return null;
    if (ok.payloads.len != 1 or err.payloads.len != 1) return null;
    return .{ .union_ty = backing, .ok = program.store.span(ok.payloads)[0], .err = program.store.span(err.payloads)[0] };
}

fn requireTry(program: *Program, try_ty: TypeId) Allocator.Error!TryParts {
    return (try tryParts(program, try_ty)) orelse invariant("a generated codec result is not a Try");
}

/// `Try(ok, [Missing])`, the optional record field form.
fn missingTryOk(program: *Program, ty: TypeId) Allocator.Error!?TypeId {
    const parts = (try tryParts(program, ty)) orelse return null;
    return if (isUnitTagUnion(program, parts.err, "Missing")) parts.ok else null;
}

/// How a family reads or writes values of `ty`.
fn classify(program: *Program, family_index: u32, ty: TypeId) Allocator.Error!Shape {
    const kind = program.codec.families.items[family_index].kind;
    const boundary = switch (kind) {
        .parser => "parser_for",
        .encoder => "encoder_for",
    };
    var current = ty;
    while (true) {
        if (try tryParts(program, current)) |parts| {
            if (isUnitTagUnion(program, parts.err, "Null")) return .{ .null_try = .{ .ok = parts.ok } };
        }
        if (builtinArgs(program, current, .dict)) |args| return .{ .dict = .{ .key = args[0], .value = args[1] } };
        if (builtinArgs(program, current, .set)) |args| return .{ .set = args[0] };
        if (try findCall(program, family_index, boundary, current)) |resolved| switch (resolved) {
            .callable, .checked_error, .forwarded => return .{ .custom = resolved },
            .structural => {},
        };
        if (scalarOf(program, current)) |scalar| return .{ .scalar = scalar };
        switch (program.store.get(current)) {
            .nominal => |nominal| {
                if (!peelable(nominal)) invariantFmt("a generated codec reached the nominal {s}, which it cannot walk", .{program.store.nameText(nominal.name)});
                current = try program.converter().backing(current);
            },
            .list => return .{ .list = current },
            .box => |payload| return .{ .box = payload },
            .tuple => return .{ .tuple = current },
            .record, .empty_record => return .{ .record = current },
            .tag_union => return .{ .tag_union = current },
            .primitive, .function, .variable => invariant("a generated codec reached a type no codec reads or writes"),
        }
    }
}

fn recordFields(program: *Program, record_ty: TypeId) []const types.Field {
    return switch (program.store.get(record_ty)) {
        .record => |record| program.store.fieldSpan(record.fields),
        .empty_record => &.{},
        .primitive, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a generated record codec's shape is not a record"),
    };
}

fn dictKeyRoute(program: *const Program, family_index: u32, dict_ty: TypeId) static_dispatch.DictKeyRoute {
    return program.codec.families.items[family_index].dict_routes.get(dict_ty) orelse
        invariant("a generated dict codec lacked a checker-authored dict_key_route");
}

fn dictKeyRouteForKey(program: *const Program, family_index: u32, key_ty: TypeId) static_dispatch.DictKeyRoute {
    return program.codec.families.items[family_index].key_routes.get(key_ty) orelse
        invariant("a generated dict key thunk lacked a checker-authored dict_key_route");
}

/// Record every record the family reaches, in the order the checked codec
/// visits them (`buildCodecPrecomputedPlan` order), with an explicit stack.
fn planNames(program: *Program, family_index: u32) Allocator.Error!void {
    const allocator = program.allocator;
    const kind = program.codec.families.items[family_index].kind;
    const Step = struct { ty: TypeId, field_payload: bool };
    var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
    defer seen.deinit(allocator);
    var pending: std.ArrayList(Step) = .empty;
    defer pending.deinit(allocator);
    try pending.append(allocator, .{ .ty = program.codec.families.items[family_index].shape, .field_payload = false });
    while (pending.pop()) |step| {
        var ty = step.ty;
        if (step.field_payload) {
            if (try missingTryOk(program, ty)) |ok| ty = ok;
        }
        if ((try seen.getOrPut(allocator, ty)).found_existing) continue;
        if (kind == .parser) {
            if (try missingTryOk(program, ty)) |ok| {
                try pending.append(allocator, .{ .ty = ok, .field_payload = false });
                continue;
            }
        }
        const start = pending.items.len;
        switch (try classify(program, family_index, ty)) {
            .null_try => |null_try| try pending.append(allocator, .{ .ty = null_try.ok, .field_payload = false }),
            .custom, .scalar => {},
            .set => |elem| try pending.append(allocator, .{ .ty = elem, .field_payload = false }),
            .dict => |dict| {
                try pending.append(allocator, .{ .ty = dict.value, .field_payload = false });
                if (dictKeyRoute(program, family_index, ty) == .codec_with_key_start) {
                    try pending.append(allocator, .{ .ty = dict.key, .field_payload = false });
                }
            },
            .list => |list_ty| try pending.append(allocator, .{ .ty = program.store.get(list_ty).list, .field_payload = false }),
            .box => |payload| try pending.append(allocator, .{ .ty = payload, .field_payload = false }),
            .tuple => |tuple_ty| for (program.store.span(program.store.get(tuple_ty).tuple)) |item| {
                try pending.append(allocator, .{ .ty = item, .field_payload = false });
            },
            .record => |record_ty| {
                const family = &program.codec.families.items[family_index];
                const names_entry = try family.record_names.getOrPut(allocator, record_ty);
                if (!names_entry.found_existing) {
                    names_entry.value_ptr.* = @intCast(family.names.items.len);
                    for (recordFields(program, record_ty)) |field| try family.names.append(allocator, .{ .record = record_ty, .label = field.name });
                }
                for (recordFields(program, record_ty)) |field| try pending.append(allocator, .{ .ty = field.ty, .field_payload = kind == .encoder });
            },
            .tag_union => |union_ty| for (program.store.tagSpan(program.store.get(union_ty).tag_union.tags)) |tag| {
                for (program.store.span(tag.payloads)) |payload| try pending.append(allocator, .{ .ty = payload, .field_payload = false });
            },
        }
        // Components pop in source order.
        std.mem.reverse(Step, pending.items[start..]);
    }
    const family = &program.codec.families.items[family_index];
    if (family.names.items.len == 0 and family.locals.items.len == 0) {
        family.names_ty = try program.store.emptyRecord();
    } else {
        const str = try program.store.primitive(.str);
        const items = try allocator.alloc(TypeId, family.names.items.len + family.locals.items.len);
        defer allocator.free(items);
        @memset(items[0..family.names.items.len], str);
        for (items[family.names.items.len..], family.locals.items) |*item, local| item.* = local.fn_ty;
        family.names_ty = try program.store.intern(.{ .tuple = items });
    }
}

// -- Pieces --

/// Mix what piece `index`'s worker is a function of into `hasher`, in terms
/// every lowering shares: its kind, its family's derivation, its operands
/// by content, and its signature's and captures' types
/// (`Program.generatedWorkerIdentity`).
pub fn hashPieceContent(program: *Program, hasher: *base.TypeDigestHasher, index: u32) Allocator.Error!void {
    const piece = program.codec.pieces.items[index];
    hasher.update(&[_]u8{@backingInt(piece.kind)});
    hasher.update(std.mem.asBytes(&pieceFamilyRoot(program, piece)));
    switch (pieceOperands(piece.kind)) {
        .none => {},
        .types => {
            hasher.update(&try program.typeContent(@fromBackingInt(piece.a)));
            hasher.update(&try program.typeContent(@fromBackingInt(piece.b)));
        },
        .type_and_name => {
            hasher.update(&try program.typeContent(@fromBackingInt(piece.a)));
            const text = program.store.nameText(@fromBackingInt(piece.b));
            hasher.update(std.mem.asBytes(&@as(u64, text.len)));
            hasher.update(text);
        },
        .type_and_word => {
            hasher.update(&try program.typeContent(@fromBackingInt(piece.a)));
            hasher.update(std.mem.asBytes(&piece.b));
        },
    }
    try program.hashTypes(hasher, program.codec.piece_captures.items[index]);
}

/// The worker of `piece`, created on first request.
fn pieceWorker(program: *Program, module: ModuleIndex, piece: Piece, params: []const TypeId, ret: TypeId, captures: []const TypeId, erased: bool) Allocator.Error!WorkerId {
    const scheme_vars: []const checked.CheckedTypeId = if (piece.family.get()) |family| program.codec.families.items[family].env.vars else &.{};
    const state = &program.codec;
    if (state.piece_ids.get(piece)) |existing| return existing;
    const arena = program.arena.allocator();
    const piece_index: u32 = @intCast(state.pieces.items.len);
    try state.pieces.append(program.allocator, piece);
    try state.piece_captures.append(program.allocator, try arena.dupe(TypeId, captures));
    const key: lower.WorkerKey = .{ .codec = piece_index };
    const id: WorkerId = @fromBackingInt(@intCast(program.workers.items.len));
    const proc = try program.result.store.addProcSpec(.{
        .name = program.result.store.freshSyntheticSymbol(),
        .identity = try program.generatedWorkerIdentity(key, module, @backingInt(id), try std.mem.concat(arena, TypeId, &.{ params, &.{ret} })),
        .emission_unit = .isolated,
        .args = .empty(),
        .ret_layout = .zst,
        .abi = if (erased) .erased_record else .roc,
    }, base.SourceLoc.none);
    try program.workers.append(program.allocator, .{
        .key = key,
        .proc = proc,
        .module = module,
        .scheme_vars = scheme_vars,
        .dictionary_params = &.{},
        .params = try arena.dupe(TypeId, params),
        .ret = ret,
        .capture_types = try arena.dupe(TypeId, captures),
    });
    try program.worker_ids.put(program.allocator, key, id);
    try program.worklist.append(program.allocator, id);
    try state.piece_ids.put(program.allocator, piece, id);
    return id;
}

fn localTypes(program: *Program, family_index: u32) Allocator.Error![]const TypeId {
    const family = program.codec.families.items[family_index];
    const types_ = try program.arena.allocator().alloc(TypeId, family.locals.items.len);
    for (types_, family.locals.items) |*ty, local| ty.* = local.fn_ty;
    return types_;
}

/// The constructor captures the family's function values.
fn constructorWorker(program: *Program, family_index: u32) Allocator.Error!WorkerId {
    const family = program.codec.families.items[family_index];
    return pieceWorker(program, family.module, .{ .family = .some(family_index), .kind = .constructor }, fnArgs(program, family.constructor_fn), family.runtime_fn, try localTypes(program, family_index), true);
}

fn runtimeCaptures(program: *Program, family_index: u32) Allocator.Error![]const TypeId {
    const family = program.codec.families.items[family_index];
    const captures = try program.arena.allocator().alloc(TypeId, 1 + family.names.items.len + family.locals.items.len);
    captures[0] = family.encoding;
    @memset(captures[1..][0..family.names.items.len], try program.store.primitive(.str));
    @memcpy(captures[1 + family.names.items.len ..], try localTypes(program, family_index));
    return captures;
}

fn runtimeWorker(program: *Program, family_index: u32) Allocator.Error!WorkerId {
    const family = program.codec.families.items[family_index];
    const runtime = functionOf(program, family.runtime_fn);
    return pieceWorker(program, family.module, .{ .family = .some(family_index), .kind = .runtime }, program.store.span(runtime.args), runtime.ret, try runtimeCaptures(program, family_index), true);
}

fn helperWorker(program: *Program, family_index: u32, kind: Kind, value_ty: TypeId, ret: TypeId) Allocator.Error!WorkerId {
    const family = program.codec.families.items[family_index];
    const params: []const TypeId = switch (kind) {
        .encoder => &.{ value_ty, family.state, family.encoding, family.names_ty },
        .parser => &.{ family.state, family.encoding, family.names_ty },
    };
    const piece_kind: PieceKind = switch (kind) {
        .encoder => .encode_helper,
        .parser => .parse_helper,
    };
    return pieceWorker(program, family.module, .{ .family = .some(family_index), .kind = piece_kind, .a = @backingInt(value_ty), .b = @backingInt(ret) }, params, ret, &.{}, false);
}

/// An erased callback of the family: `captures` are the captured value's
/// type (when it has one) followed by the encoding and the names.
fn callbackWorker(program: *Program, family_index: u32, piece: Piece, fn_ty: TypeId, values: []const TypeId) Allocator.Error!WorkerId {
    const family = program.codec.families.items[family_index];
    const captures = try std.mem.concat(program.allocator, TypeId, &.{ values, &.{ family.encoding, family.names_ty } });
    defer program.allocator.free(captures);
    const function = functionOf(program, fn_ty);
    return pieceWorker(program, family.module, piece, program.store.span(function.args), function.ret, captures, true);
}

// -- Hooks --

/// Number of forwarded `.constraint` dictionaries a codec piece's family takes in its type table.
pub fn pieceDictCount(program: *const Program, piece_index: u32) u32 {
    const piece = program.codec.pieces.items[piece_index];
    const family = piece.family.get() orelse return 0;
    return @intCast(program.codec.families.items[family].dict_slots.items.len);
}

/// Type-table dictionary slot and declared interface type for checked evidence reference `ref_index`, if forwarded by the piece's family.
pub fn codecDictSlot(program: *const Program, piece_index: u32, ref_index: u32) ?struct { index: u32, fn_ty: ?TypeId } {
    const piece = program.codec.pieces.items[piece_index];
    const family = piece.family.get() orelse return null;
    for (program.codec.families.items[family].dict_slots.items, 0..) |slot, index| {
        if (slot.ref_index == ref_index) return .{ .index = @intCast(index), .fn_ty = slot.fn_ty };
    }
    return null;
}

/// The dictionary of structural parser or encoder evidence: the erased
/// constructor of the evidence's derivation.
pub fn dictionary(b: *Builder, structural: static_dispatch.StructuralEvidence) Allocator.Error!Body.Word {
    const id = structural.generated_codec_derivation orelse invariant("structural codec evidence names no generated derivation");
    const family = try familyFor(b.program, b.module, id);
    return try constructorAt(b, family, id, try b.convert(structural.callable_ty));
}

/// The evidence node of each contract call the family captures, by the
/// call's index in the family's module's table, as contract `use_id` of
/// `b`'s module names it. The two contracts have the same content, so their
/// calls pair in order, but each names its own types and evidence: a use's
/// dictionaries are built from its own.
fn useNodes(b: *Builder, fam_: *const Family, use_id: DerivationId) Allocator.Error!std.AutoHashMapUnmanaged(u32, static_dispatch.EvidenceNodeId) {
    const allocator = b.allocator;
    var nodes: std.AutoHashMapUnmanaged(u32, static_dispatch.EvidenceNodeId) = .empty;
    errdefer nodes.deinit(allocator);
    const table = b.view.view.static_dispatch_plans;
    const family_table = b.program.module(fam_.module).view.static_dispatch_plans;
    for (fam_.locals.items) |local| switch (local.source) {
        .contract_call => |call| try nodes.put(allocator, call, family_table.evidenceSource(family_table.generated_codec_calls.items()[call].resolution.callable)),
        .forwarded => {},
    };
    if (nodes.count() == 0 or (fam_.module == b.module and fam_.root == use_id)) return nodes;
    const Pair = struct { family: DerivationId, use: DerivationId };
    var visited: collections.DenseMapUnmanaged(DerivationId, void) = .empty;
    defer visited.deinit(allocator);
    var pending: std.ArrayList(Pair) = .empty;
    defer pending.deinit(allocator);
    try pending.append(allocator, .{ .family = fam_.root, .use = use_id });
    try visited.put(allocator, fam_.root, {});
    while (pending.pop()) |pair| {
        const family_contract = &family_table.generated_codec_derivations.items()[@backingInt(pair.family)];
        const calls = table.generated_codec_derivations.items()[@backingInt(pair.use)].callsSlice(table);
        if (calls.len != family_contract.calls.len) invariant("contracts of one content differ in their calls");
        for (family_contract.callsSlice(family_table), calls, family_contract.calls.start..) |family_call, call, call_index| switch (family_call.resolution) {
            .callable => if (nodes.getPtr(@intCast(call_index))) |node| {
                node.* = table.evidenceSource(call.resolution.callable);
            },
            .structural => |nested| if (!(try visited.getOrPut(allocator, nested)).found_existing) {
                try pending.append(allocator, .{ .family = nested, .use = call.resolution.structural });
            },
            .forwarded, .pending, .checked_error => {},
        };
    }
    return nodes;
}

/// A family's constructor at a use whose constructor type is `actual`:
/// the immortal callable capturing the function values the use builds for the
/// family's calls that reach a local procedure and the dictionaries its
/// evidence supplies for the forwarded calls, then its variables'
/// descriptors, adapted to `actual`.
/// `use_id` is the derivation the use selected, in the use's module, whose
/// calls name the use's evidence.
fn constructorAt(b: *Builder, family: u32, use_id: DerivationId, actual: TypeId) Allocator.Error!Body.Word {
    const fam_ = b.program.codec.families.items[family];
    const bound = try b.relateVariables(fam_.constructor_fn, actual, fam_.env.vars.len);
    defer b.allocator.free(bound);
    var nodes = try useNodes(b, &fam_, use_id);
    defer nodes.deinit(b.allocator);
    const declarations = try b.allocator.alloc(?*Body.Declaration, fam_.locals.items.len);
    defer b.allocator.free(declarations);
    for (fam_.locals.items, declarations) |local, *declaration| declaration.* = switch (local.source) {
        .contract_call => |call| try b.methodDeclaration(nodes.get(call).?),
        // Its dictionary is fixed by the variable of the family it is of,
        // which `bound` gives.
        .forwarded => null,
    };
    const composition = switch (try b.beginCodecComposition(family, bound, declarations, actual)) {
        .back_edge => |word| return word,
        .composing => |index| index,
    };
    const captures = try b.allocator.alloc(Body.Word, fam_.locals.items.len + 1);
    defer b.allocator.free(captures);
    const dict_words = try b.allocator.alloc(Body.Word, fam_.dict_slots.items.len);
    defer b.allocator.free(dict_words);
    if (fam_.locals.items.len != 0 or fam_.dict_slots.items.len != 0) {
        const table = b.view.view.static_dispatch_plans;
        const use_refs = try forwardedRefs(b.allocator, table, use_id);
        defer b.allocator.free(use_refs);
        // The constructor is immortal, and so are the function values it
        // holds.
        for (fam_.locals.items, captures[0..fam_.locals.items.len]) |local, *value| {
            const fn_ty = try b.program.substitute(b.allocator, local.fn_ty, bound);
            value.* = switch (local.source) {
                .contract_call => |call| try b.methodWord(nodes.get(call).?, fn_ty),
                // The use's own evidence for the call's type variable.
                .forwarded => |position| try b.dictionaryOfRef(use_refs[position], table.evidence_refs.items()[use_refs[position]], fn_ty),
            };
        }
        for (fam_.dict_slots.items, dict_words) |slot, *dict_word| {
            const expected_fn = if (slot.fn_ty) |fn_ty| try b.program.substitute(b.allocator, fn_ty, bound) else null;
            dict_word.* = try b.dictionaryOfRef(use_refs[slot.forwarded_pos], table.evidence_refs.items()[use_refs[slot.forwarded_pos]], expected_fn);
        }
    }
    // The constructor captures the family's function values, then
    // its type table at the descriptors of its family's types and its
    // forwarded dictionaries.
    const constructor = try constructorWorker(b.program, family);
    const descs = try b.descWords(bound);
    const table_inputs = try b.program.arena.allocator().alloc(Body.Word, descs.len + dict_words.len);
    @memcpy(table_inputs[0..descs.len], descs);
    @memcpy(table_inputs[descs.len..], dict_words);
    const words: []const Body.Word = if (table_inputs.len == 0) captures[0..fam_.locals.items.len] else blk: {
        captures[fam_.locals.items.len] = try b.tableWord(constructor, table_inputs);
        break :blk captures[0 .. fam_.locals.items.len + 1];
    };
    const composed: Body.Word = .{ .recipe = try b.recipes.intern(.{ .callable = .{ .entry = constructor, .captures = words } }) };
    b.finishCodecComposition(composition, composed);
    return try b.adaptDictionary(composed, try b.program.substitute(b.allocator, fam_.constructor_fn, bound), actual);
}

/// A structural `parser_for`/`encoder_for` dispatch: the derivation's
/// constructor applied to the encoding operand.
pub fn dispatch(b: *Builder, call_plan: static_dispatch.StaticDispatchCallPlan, operands: []const static_dispatch.StaticDispatchOperand, operand_types: []const TypeId, result_ty: TypeId) Allocator.Error!void {
    const id = call_plan.generated_codec_derivation.get() orelse invariant("a structural codec dispatch names no generated derivation");
    if (operands.len != 1) invariant("a structural codec dispatch does not take one encoding");
    const family = try familyFor(b.program, b.module, id);
    const fn_ty = try b.convert(call_plan.callable_ty);
    const constructor = try b.materialize(try constructorAt(b, family, id, fn_ty));
    try b.push(.{ .finish_erased_call = .{ .fn_ty = fn_ty, .arg_count = 1, .result = result_ty } });
    try b.pushOperand(operands[0], operand_types[0]);
    try b.pushValue(constructor);
}

/// The modules whose bodies a module's stored values can come from, of those
/// this lowering holds, breadth first: the module, then each module's direct
/// imports in order, and after the lowering root's imports its platform
/// relation modules, since a platform's constant can hold a value its app
/// supplied for a requirement (design.md "Structural Serialization
/// Methods").
const StoredValueClosure = struct {
    program: *Program,
    allocator: Allocator,
    reached: std.AutoHashMapUnmanaged([32]u8, void) = .empty,
    pending: std.ArrayList(ModuleIndex) = .empty,
    at: usize = 0,

    fn deinit(self: *StoredValueClosure) void {
        self.reached.deinit(self.allocator);
        self.pending.deinit(self.allocator);
    }

    fn start(self: *StoredValueClosure, module: ModuleIndex) Allocator.Error!void {
        try self.reached.put(self.allocator, self.program.module(module).key.bytes, {});
        try self.pending.append(self.allocator, module);
    }

    fn next(self: *StoredValueClosure) Allocator.Error!?ModuleIndex {
        if (self.at == self.pending.items.len) return null;
        const module = self.pending.items[self.at];
        self.at += 1;
        for (self.program.module(module).view.direct_import_module_keys) |imported| {
            if ((try self.reached.getOrPut(self.allocator, imported.bytes)).found_existing) continue;
            try self.pending.append(self.allocator, self.program.modules.by_key.get(imported.bytes) orelse continue);
        }
        if (module == self.program.modules.views.items[0].index) {
            for (self.program.modules.relations.items) |relation| {
                if ((try self.reached.getOrPut(self.allocator, self.program.module(relation).key.bytes)).found_existing) continue;
                try self.pending.append(self.allocator, relation);
            }
        }
        return module;
    }
};

/// The module and family root under which a function value stored in
/// `store_module`'s constants names `piece` (`pieceFamilyRoot`). A family is
/// shared by every module whose derivation has its content, so its own
/// module can be one the storing module does not import. A piece of a
/// family is named by the first module of the storing module's stored-value
/// closure (`StoredValueClosure`) holding a derivation with the family's
/// content: the stored function was lowered from bodies that closure
/// reaches, so one of its modules recorded the derivation. A piece of no
/// family is named by the storing module.
pub fn storedPieceHome(program: *Program, allocator: Allocator, store_module: ModuleIndex, piece: Piece) Allocator.Error!struct { ModuleIndex, collections.OptionalU32 } {
    const family = program.codec.families.items[piece.family.get() orelse return .{ store_module, .none }];
    const owner = program.module(family.module).view.static_dispatch_plans.generated_codec_derivations.items()[@backingInt(family.root)];
    var closure = StoredValueClosure{ .program = program, .allocator = allocator };
    defer closure.deinit();
    try closure.start(store_module);
    while (try closure.next()) |module| {
        for (program.module(module).view.static_dispatch_plans.generated_codec_derivations.items(), 0..) |derivation, index| {
            if (derivation.kind == owner.kind and std.mem.eql(u8, &derivation.content.bytes, &owner.content.bytes)) return .{ module, .some(@intCast(index)) };
        }
    }
    invariant("a stored codec piece's derivation was not held by its storing module's stored-value closure");
}

/// The body of an intrinsic wrapper template's worker, whose explicit
/// parameters are `params`: the compiler-owned serialization values a
/// generated codec hands to format methods, and the descriptor-guided
/// inspection and equality.
pub fn lowerIntrinsic(b: *Builder, intrinsic: checked.IntrinsicId, params: []const LocalId) Allocator.Error!void {
    const worker = b.currentWorker().*;
    var gen: Gen = .{ .b = b, .family = .none, .piece = .none };
    const result = switch (intrinsic) {
        // A spec is the erased callable that parses its union's tags.
        .parse_tag_union => try b.emitErasedCall(params[0], try b.program.store.intern(.{ .function = .{ .args = worker.params[1..2], .ret = worker.ret, .effectful = false } }), params[1..2], worker.ret),
        .field_names_rename_fields => try gen.renameFields(params[0], params[1], worker.params[1], worker.ret),
        .field_names_shortest_name => try gen.nameBound(params[0], worker.params[0], .shortest),
        .field_names_longest_name => try gen.nameBound(params[0], worker.params[0], .longest),
        .field_names_iter => try gen.fieldNamesIter(params[0], null, worker.ret),
        .field_names_for_size => try gen.fieldNamesIter(params[0], params[1], worker.ret),
        .field_name => (try gen.field(params[0], worker.params[0], "name")).value,
        // The descriptor-guided walkers (design.md "Dynamic Values In LIR").
        .str_inspect => blk: {
            const text = try b.closedLocal(.str);
            try b.emitDyn(text, .{ .inspect = .{ .value = params[0], .desc = try b.opDescOf(worker.params[0], .inspect), .names = try b.namesOf(worker.params[0]) } });
            break :blk text;
        },
        .structural_eq => blk: {
            const equal = try b.closedLocal(.bool);
            try b.emitDyn(equal, .{ .eq = .{ .lhs = params[0], .rhs = params[1], .desc = try b.opDescOf(worker.params[0], .eq) } });
            break :blk equal;
        },
    };
    try b.push(.ret);
    try b.pushValue(result);
}

/// Lower piece `index` into the worker `b` builds.
pub fn lowerPiece(b: *Builder, index: u32) Allocator.Error!void {
    const piece = b.program.codec.pieces.items[index];
    var gen: Gen = .{ .b = b, .family = piece.family, .piece = .some(index) };
    switch (piece.kind) {
        .constructor => try gen.lowerConstructor(),
        .runtime => try gen.lowerRuntime(),
        .encode_helper => try gen.lowerEncodeHelper(@fromBackingInt(piece.a), @fromBackingInt(piece.b)),
        .parse_helper => try gen.lowerParseHelper(@fromBackingInt(piece.a), @fromBackingInt(piece.b)),
        .record_body => try gen.lowerRecordBody(@fromBackingInt(piece.a)),
        .tuple_body => try gen.lowerTupleBody(@fromBackingInt(piece.a)),
        .list_body => try gen.lowerListBody(.list),
        .dict_body => try gen.lowerListBody(.dict),
        .tag_body => try gen.lowerTagBody(@fromBackingInt(piece.a), @fromBackingInt(piece.b)),
        .value_thunk => try gen.lowerValueThunk(@fromBackingInt(piece.a)),
        .key_thunk => try gen.lowerKeyThunk(@fromBackingInt(piece.a)),
        .tag_spec => try gen.lowerTagSpec(@fromBackingInt(piece.a)),
        .field_names_step => try gen.lowerFieldNamesStep(@fromBackingInt(piece.a)),
    }
}

// -- Emission --

/// Where a failure goes: the procedure returns `Err` of its result type,
/// or a join takes the error payload.
const OnErr = union(enum) {
    ret: TypeId,
    join: struct { id: LIR.JoinPointId, param: LocalId, err_ty: TypeId },
};

const Typed = struct { value: LocalId, ty: TypeId };

const Gen = struct {
    b: *Builder,
    /// The family and piece being lowered; both absent for an intrinsic.
    family: collections.OptionalU32,
    piece: collections.OptionalU32,
    /// The encoding and names of the worker being lowered.
    encoding: LocalId = undefined,
    names: LocalId = undefined,
    /// While the constructor is lowered, the local procedures' function
    /// values it captures: the names tuple that holds them elsewhere is what
    /// the constructor builds.
    constructor_locals: ?[]const LocalId = null,

    fn program(self: *Gen) *Program {
        return self.b.program;
    }

    fn store(self: *Gen) *types.Store {
        return &self.b.program.store;
    }

    /// The family of the piece being lowered.
    fn familyIndex(self: *const Gen) u32 {
        return self.family.get().?;
    }

    fn fam(self: *Gen) *Family {
        return &self.b.program.codec.families.items[self.familyIndex()];
    }

    fn name(self: *Gen, text: []const u8) Allocator.Error!NameId {
        return self.store().internName(text);
    }

    fn layoutOf(self: *Gen, ty: TypeId) Allocator.Error!layout.Idx {
        return self.b.program.layouts.layoutOf(ty);
    }

    fn local(self: *Gen, ty: TypeId) Allocator.Error!LocalId {
        return self.b.localOf(ty, .frame);
    }

    fn u64Ty(self: *Gen) Allocator.Error!TypeId {
        return self.store().primitive(.u64);
    }

    fn strTy(self: *Gen) Allocator.Error!TypeId {
        return self.store().primitive(.str);
    }

    fn boolTy(self: *Gen) Allocator.Error!TypeId {
        return self.store().primitive(.bool);
    }

    fn u64Value(self: *Gen, value: u64) Allocator.Error!LocalId {
        return self.b.intValue(value, try self.u64Ty());
    }

    /// The length of `list`, of `list_ty`. Its items can hold a forwarded
    /// call's type variable, whose layout the family's descriptors decide.
    fn listLen(self: *Gen, list: LocalId, list_ty: TypeId) Allocator.Error!LocalId {
        const len = try self.b.closedLocal(.u64);
        try self.b.emitListLowLevel(len, .list_len, &.{list}, listElem(self.program(), list_ty), list_ty);
        return len;
    }

    fn lowLevelLayout(self: *Gen, op: LIR.LowLevel, args: []const LocalId, result_layout: layout.Idx) Allocator.Error!LocalId {
        const target = try self.b.closedLocal(result_layout);
        try self.b.emitLowLevel(target, op, args);
        return target;
    }

    fn isEq(self: *Gen, a: LocalId, b_local: LocalId) Allocator.Error!LocalId {
        return self.lowLevelLayout(.num_is_eq, &.{ a, b_local }, .bool);
    }

    fn addOne(self: *Gen, value: LocalId) Allocator.Error!LocalId {
        return self.lowLevelLayout(.num_int_add_wrap, &.{ value, try self.u64Value(1) }, .u64);
    }

    fn subOne(self: *Gen, value: LocalId) Allocator.Error!LocalId {
        return self.lowLevelLayout(.num_int_sub_wrap, &.{ value, try self.u64Value(1) }, .u64);
    }

    fn ret(self: *Gen, value: LocalId) Allocator.Error!void {
        const b = self.b;
        if (b.result_local) |result| {
            try b.emitDyn(result, .{ .copy = .{ .src = value, .desc = b.store.localDyn(result).?.desc } });
            try b.emitTerminal(.{ .ret = .{ .value = result } });
        } else {
            try b.emitTerminal(.{ .ret = .{ .value = value } });
        }
    }

    // -- Control flow --

    /// Declare join `id` with `params` (and `retained` ownership units);
    /// continue in its remainder and return its body's hole.
    fn declareJoin(self: *Gen, id: LIR.JoinPointId, params: []const LocalId, retained: []const LocalId) Allocator.Error!CFStmtId {
        const b = self.b;
        const hole = try b.currentHole();
        const body = try b.newHole();
        const remainder = try b.newHole();
        const span = try b.store.addLocalSpan(params);
        const extra: LIR.StmtRowId(LIR.JoinExtra) = if (retained.len == 0)
            .none
        else
            try b.store.addStmtRow(LIR.JoinExtra, .{ .retained = try b.store.addLocalSpan(retained) });
        try b.fill(hole, .{ .join = .{ .id = id, .params = span, .extra = extra, .body = body, .remainder = remainder } }, .lowering_glue);
        try b.join_points.append(b.allocator, .{ .id = id, .params = span, .body = body });
        b.hole = remainder;
        return body;
    }

    /// Assign `values` to `params` and jump to `id`.
    fn jump(self: *Gen, id: LIR.JoinPointId, params: []const LocalId, values: []const LocalId) Allocator.Error!void {
        for (params, values) |param, value| try self.setParam(param, value);
        try self.b.emitTerminal(.{ .jump = .{ .target = id } });
    }

    fn setParam(self: *Gen, param: LocalId, value: LocalId) Allocator.Error!void {
        try self.b.emitLinear(.{ .set_local = .{ .target = param, .value = value, .mode = .initialize_join_param, .next = undefined } });
    }

    /// A merge point carrying one value of `ty`: returns the join, its
    /// parameter, and the hole that continues after it. The builder
    /// continues where the merging paths are emitted.
    const Merge = struct { id: LIR.JoinPointId, param: LocalId, after: CFStmtId };

    fn merge(self: *Gen, ty: TypeId) Allocator.Error!Merge {
        const id = self.b.freshJoin();
        const param = try self.local(ty);
        const after = try self.declareJoin(id, &.{param}, &.{});
        return .{ .id = id, .param = param, .after = after };
    }

    /// Continue when `cond` holds; return the hole of the other path.
    fn branchIf(self: *Gen, cond: LocalId) Allocator.Error!CFStmtId {
        const holes = try self.b.emitBoolSwitch(cond);
        self.b.hole = holes.then;
        return holes.otherwise;
    }

    /// Continue when `value` holds tag `text`; return the hole of the other
    /// tags.
    fn branchTag(self: *Gen, value: LocalId, ty: TypeId, text: []const u8) Allocator.Error!CFStmtId {
        const miss = try self.b.newHole();
        try self.b.branchOnTag(value, ty, try self.name(text), miss);
        return miss;
    }

    fn payload(self: *Gen, value: LocalId, ty: TypeId, text: []const u8, index: u32) Allocator.Error!Typed {
        const typed = try self.b.tagPayloadValue(value, ty, try self.name(text), index);
        return .{ .value = typed.value, .ty = typed.ty };
    }

    fn field(self: *Gen, value: LocalId, ty: TypeId, text: []const u8) Allocator.Error!Typed {
        const typed = try self.b.recordFieldValue(value, ty, try self.name(text));
        return .{ .value = typed.value, .ty = typed.ty };
    }

    fn tag(self: *Gen, ty: TypeId, text: []const u8, payloads: []const LocalId) Allocator.Error!LocalId {
        return self.b.buildTag(ty, try self.name(text), payloads);
    }

    /// The tags of a tag union, through nominal wrappers.
    fn structuralTags(self: *Gen, ty: TypeId) Allocator.Error![]const types.Tag {
        return unionTags(self.program(), try self.b.structuralType(ty));
    }

    // -- Try --

    /// `Try(ok, err)` at the declaration of `template`.
    fn tryType(self: *Gen, template: TypeId, ok: TypeId, err: TypeId) Allocator.Error!TypeId {
        const nominal = switch (self.store().get(template)) {
            .nominal => |nominal| nominal,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => invariant("a generated codec's Try template is not a nominal"),
        };
        const ty = try self.store().intern(.{ .nominal = .{
            .decl = nominal.decl,
            .args = &.{ ok, err },
            .name = nominal.name,
            .is_opaque = nominal.is_opaque,
            .builtin = nominal.builtin,
            .has_backing = nominal.has_backing,
        } });
        if (std.debug.runtime_safety) {
            const parts = try requireTry(self.program(), ty);
            std.debug.assert(parts.ok == ok and parts.err == err);
        }
        return ty;
    }

    fn tryOk(self: *Gen, try_ty: TypeId, value: LocalId) Allocator.Error!LocalId {
        return self.tag(try_ty, "Ok", &.{value});
    }

    fn tryErr(self: *Gen, try_ty: TypeId, err: LocalId) Allocator.Error!LocalId {
        return self.tag(try_ty, "Err", &.{err});
    }

    /// The `Ok` payload of `value`; on `Err`, its payload goes to `on_err`.
    fn unwrap(self: *Gen, value: LocalId, try_ty: TypeId, on_err: OnErr) Allocator.Error!LocalId {
        const parts = try requireTry(self.program(), try_ty);
        const err_hole = try self.branchTag(value, try_ty, "Ok");
        const ok = try self.payload(value, try_ty, "Ok", 0);
        const ok_hole = self.b.hole;
        self.b.hole = err_hole;
        try self.fail(value, try_ty, parts.err, on_err);
        self.b.hole = ok_hole;
        return ok.value;
    }

    /// The failure path of an `Err` value of `try_ty`.
    fn fail(self: *Gen, value: LocalId, try_ty: TypeId, err_ty: TypeId, on_err: OnErr) Allocator.Error!void {
        if (isEmptyUnion(self.program(), try self.b.structuralType(err_ty))) {
            // A method whose error type is the closed empty row never returns
            // `Err`. Any other error type is a format's own, or a variable of
            // the family that each use binds, so its `Err` propagates.
            try self.b.emitTerminal(.runtime_error);
            return;
        }
        const err = try self.payload(value, try_ty, "Err", 0);
        try self.failWith(err.value, err_ty, on_err);
    }

    fn failWith(self: *Gen, err: LocalId, err_ty: TypeId, on_err: OnErr) Allocator.Error!void {
        switch (on_err) {
            .ret => |ret_ty| {
                const target = (try requireTry(self.program(), ret_ty)).err;
                const injected = try self.injectErr(err, err_ty, target);
                try self.ret(try self.tryErr(ret_ty, injected));
            },
            .join => |join| {
                const injected = try self.injectErr(err, err_ty, join.err_ty);
                try self.jump(join.id, &.{join.param}, &.{injected});
            },
        }
    }

    /// `err` (of union `from`) as a value of the union `to`, which includes
    /// every tag of `from` with the same payload types.
    fn injectErr(self: *Gen, err: LocalId, from: TypeId, to: TypeId) Allocator.Error!LocalId {
        if (from == to) return err;
        if (self.fam().kind == .parser) invariant("a checked parser operation changed the format error type");
        const from_structural = try self.b.structuralType(from);
        const tags = try self.b.allocator.dupe(types.Tag, try self.structuralTags(from_structural));
        defer self.b.allocator.free(tags);
        if (tags.len == 0) invariant("an empty error row was injected into another row");
        const merged = try self.merge(to);
        for (tags, 0..) |tag_info, index| {
            const miss: ?CFStmtId = if (index + 1 < tags.len) blk: {
                const hole = try self.b.newHole();
                try self.b.branchOnTag(err, from_structural, tag_info.name, hole);
                break :blk hole;
            } else null;
            const payload_count = tag_info.payloads.len;
            const payloads = try self.b.allocator.alloc(LocalId, payload_count);
            defer self.b.allocator.free(payloads);
            for (payloads, 0..) |*slot, payload_index| slot.* = (try self.b.tagPayloadValue(err, from_structural, tag_info.name, @intCast(payload_index))).value;
            const rebuilt = try self.b.buildTag(to, tag_info.name, payloads);
            try self.jump(merged.id, &.{merged.param}, &.{rebuilt});
            if (miss) |hole| self.b.hole = hole;
        }
        self.b.hole = merged.after;
        return merged.param;
    }

    /// `value` (a `Try` of `from`) as a `Try` of `to`, whose `Ok` payload
    /// type is the same and whose error row includes `from`'s.
    fn injectTry(self: *Gen, value: LocalId, from: TypeId, to: TypeId) Allocator.Error!LocalId {
        if (from == to) return value;
        const from_parts = try requireTry(self.program(), from);
        const merged = try self.merge(to);
        const err_hole = try self.branchTag(value, from, "Ok");
        const ok = try self.payload(value, from, "Ok", 0);
        try self.jump(merged.id, &.{merged.param}, &.{try self.tryOk(to, ok.value)});
        self.b.hole = err_hole;
        if ((try self.structuralTags(from_parts.err)).len == 0) {
            try self.b.emitTerminal(.runtime_error);
        } else {
            const err = try self.payload(value, from, "Err", 0);
            const injected = try self.injectErr(err.value, from_parts.err, (try requireTry(self.program(), to)).err);
            try self.jump(merged.id, &.{merged.param}, &.{try self.tryErr(to, injected)});
        }
        self.b.hole = merged.after;
        return merged.param;
    }

    // -- Calls --

    /// Call the contract's `method` for `subject` with `args`.
    fn callFormat(self: *Gen, method: []const u8, subject: ?TypeId, args: []const LocalId) Allocator.Error!Typed {
        const resolved = try lookupCall(self.program(), self.familyIndex(), method, subject);
        return self.callResolved(resolved, args);
    }

    fn callResolved(self: *Gen, resolved: Resolved, args: []const LocalId) Allocator.Error!Typed {
        const b = self.b;
        const program_ = self.program();
        switch (resolved) {
            .structural => invariant("a generated codec called a nested structural derivation as a procedure"),
            // The dictionary the use supplied: the value's own codec
            // constructor.
            .forwarded => |forwarded| {
                const value = try self.localValue(forwarded.local);
                const ret_ty = fnRet(program_, forwarded.fn_ty);
                return .{ .value = try b.emitErasedCall(value, forwarded.fn_ty, args, ret_ty), .ty = ret_ty };
            },
            .checked_error => |fn_ty| {
                const ret_ty = fnRet(program_, fn_ty);
                const literal = try b.store.insertString("runtime error");
                try b.emitTerminal(.{ .crash = .{ .msg = .{ .literal = literal }, .checked_error = true } });
                return .{ .value = try self.local(ret_ty), .ty = ret_ty };
            },
            .callable => |callable| {
                const table = program_.module(self.fam().module).view.static_dispatch_plans;
                const node = table.evidenceNode(callable.node);
                if (callable.local) |index| {
                    const value = try self.localValue(index);
                    const ret_ty = fnRet(program_, callable.fn_ty);
                    return .{ .value = try b.emitErasedCall(value, callable.fn_ty, args, ret_ty), .ty = ret_ty };
                }
                const template = switch (node.target.kind) {
                    .procedure => |procedure| procedure.template,
                    // A method bound to a computed callable is a call of the
                    // function value its root evaluated.
                    .callable_binding => |binding| {
                        const value = try b.callableBindingMethodValue(binding, callable.fn_ty);
                        const ret_ty = fnRet(program_, callable.fn_ty);
                        return .{ .value = try b.emitErasedCall(value, callable.fn_ty, args, ret_ty), .ty = ret_ty };
                    },
                    .local_proc => invariant("a generated codec's local procedure call has no captured value"),
                    .structural => invariant("a generated codec call's callable evidence names a structural target"),
                };
                const callee = try program_.templateRefWorker(template);
                // The edge's substitution names each scheme variable's
                // instantiation, and the target's own evidence is the edge's
                // nested evidence (design.md "Workers And Hidden Inputs").
                const target_worker = program_.worker(callee).*;
                const subst = table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
                const saved_env = b.env;
                b.env = callable.env;
                defer b.env = saved_env;
                const instance = switch (node.instantiation) {
                    .alias => blk: {
                        if (b.module != self.fam().module) invariant("a generated codec piece is lowered outside its family's module");
                        break :blk try b.aliasTargetInstance(node, callee, .{ .node = callable.node });
                    },
                    .derived_from_callable => |callable_ty| try b.callableDerivedInstance(callee, &.{}, try b.convert(callable_ty)),
                    .callable, .monomorphic => blk: {
                        const nested: []const static_dispatch.CheckedEvidence = if (target_worker.dictionary_params.len == 0) &.{} else switch (node.nested) {
                            .resolved => table.nestedEvidence(node),
                            .from_callable, .recursive, .through_alias => invariant("a generated codec call's evidence is not resolved"),
                        };
                        break :blk try b.callInstanceAt(callee, subst, nested, callable.fn_ty, .{ .node = callable.node });
                    },
                };
                defer b.allocator.free(instance.hidden);
                const ret_ty = fnRet(program_, callable.fn_ty);
                // The result is adapted to the call's own type, since a
                // sealed row of it may be widened here (design.md "Sealed
                // Result Rows").
                const all = try b.callArgs(args, callee, instance.hidden);
                defer b.allocator.free(all);
                const target = try self.local(instance.ret);
                try b.emitLinear(.{ .assign_call = .{ .target = target, .proc = target_worker.proc, .args = try b.store.addLocalSpan(all), .next = undefined } });
                return .{ .value = try b.adaptValue(target, instance.ret, ret_ty), .ty = ret_ty };
            },
        }
    }

    /// Call the family helper for `value_ty` at result type `ret_ty`.
    fn callHelper(self: *Gen, kind: Kind, value_ty: TypeId, ret_ty: TypeId, explicit: []const LocalId) Allocator.Error!LocalId {
        const worker = try helperWorker(self.program(), self.familyIndex(), kind, value_ty, ret_ty);
        const explicit_all = try std.mem.concat(self.b.allocator, LocalId, &.{ explicit, &.{ self.encoding, self.names } });
        defer self.b.allocator.free(explicit_all);
        const all = try self.b.callArgs(explicit_all, worker, try self.familyInputs());
        defer self.b.allocator.free(all);
        const target = try self.local(ret_ty);
        try self.b.emitLinear(.{ .assign_call = .{ .target = target, .proc = self.program().worker(worker).proc, .args = try self.b.store.addLocalSpan(all), .next = undefined } });
        return target;
    }

    /// Pack callback `worker` capturing `values` (of `value_types`), then
    /// the encoding and the names.
    fn packCallback(self: *Gen, worker: WorkerId, values: []const LocalId, value_types: []const TypeId) Allocator.Error!LocalId {
        const fam_ = self.fam().*;
        const captured = try std.mem.concat(self.b.allocator, LocalId, &.{ values, &.{ self.encoding, self.names } });
        defer self.b.allocator.free(captured);
        const capture_types = try std.mem.concat(self.b.allocator, TypeId, &.{ value_types, &.{ fam_.encoding, fam_.names_ty } });
        defer self.b.allocator.free(capture_types);
        return try self.packFamilyClosure(worker, captured, capture_types);
    }

    /// The inputs of the family's workers: the descriptors of its types and
    /// its forwarded `.callable` dictionaries, which this worker's are.
    fn familyInputs(self: *Gen) Allocator.Error![]Body.Word {
        const counts = self.b.scopeCounts();
        const words = try self.b.program.arena.allocator().alloc(Body.Word, counts.descs + counts.dicts);
        for (0..counts.descs) |i| words[i] = try self.b.inputWord(i);
        for (0..counts.dicts) |i| words[counts.descs + i] = try self.b.dictInputWord(i);
        return words;
    }

    /// Renamed name `index` of the family's names.
    fn renamed(self: *Gen, index: u32) Allocator.Error!LocalId {
        return self.b.readField(self.fam().names_ty, self.names, index, try self.strTy());
    }

    /// The family's captured function value `index`, which follows the names.
    fn localValue(self: *Gen, index: u32) Allocator.Error!LocalId {
        if (self.constructor_locals) |locals| return locals[index];
        const fam_ = self.fam();
        return self.b.readField(fam_.names_ty, self.names, @intCast(fam_.names.items.len + index), fam_.locals.items[index].fn_ty);
    }

    fn recordNameBase(self: *Gen, record_ty: TypeId) u32 {
        return self.fam().record_names.get(record_ty) orelse invariant("a generated codec reached a record whose names it never renamed");
    }

    // -- Worker frames --

    const Direct = struct { entry: CFStmtId, body_start: CFStmtId, params: []LocalId, ret_layout: layout.Idx };

    /// A worker's result layout: its committed layout, or a dynamic result
    /// written through the result local.
    fn resultLayout(self: *Gen, ret_ty: TypeId) Allocator.Error!layout.Idx {
        const b = self.b;
        if (try b.closed(ret_ty)) return self.layoutOf(ret_ty);
        b.result_local = try b.localOf(ret_ty, .result);
        return b.program.result.layouts.dynamicLayout();
    }

    fn beginDirect(self: *Gen) Allocator.Error!Direct {
        const b = self.b;
        const worker = b.currentWorker().*;
        b.entry_hole = try b.newHole();
        const entry = b.entry_hole;
        // Explicit parameters, then the type table, which holds the
        // family's descriptors.
        const has_table = b.program.inputCount(b.worker_id) != 0;
        const params = try b.allocator.alloc(LocalId, worker.params.len + @intFromBool(has_table));
        if (has_table) {
            params[worker.params.len] = try b.closedLocal(.opaque_ptr);
            try b.beginTable(params[worker.params.len]);
        }
        for (params[0..worker.params.len], worker.params) |*param, ty| param.* = try b.localOf(ty, .param);
        const ret_layout = try self.resultLayout(worker.ret);
        const body_start = try b.newHole();
        b.hole = body_start;
        return .{ .entry = entry, .body_start = body_start, .params = params, .ret_layout = ret_layout };
    }

    fn finishDirect(self: *Gen, frame: Direct) Allocator.Error!void {
        defer self.b.allocator.free(frame.params);
        try self.b.finishProc(frame.entry, frame.body_start, frame.params, frame.ret_layout);
    }

    const Erased = struct {
        start: Builder.ErasedStart,
        record: ?LocalId,
        ret_layout: layout.Idx,
        body_start: CFStmtId,
        args: []LocalId,
        captures: []LocalId,
    };

    fn beginErased(self: *Gen) Allocator.Error!Erased {
        const b = self.b;
        const worker = b.currentWorker().*;
        if (!try b.allClosed(worker.capture_types)) return try self.beginDynamicErased(worker);
        // Captured values, then the type table, which holds the family's
        // descriptors.
        const has_table = b.program.inputCount(b.worker_id) != 0;
        const capture_layouts = try b.allocator.alloc(layout.Idx, worker.capture_types.len + @intFromBool(has_table));
        defer b.allocator.free(capture_layouts);
        var all_zero_sized = true;
        for (capture_layouts, 0..) |*slot, index| {
            slot.* = if (index < worker.capture_types.len) try self.layoutOf(worker.capture_types[index]) else .opaque_ptr;
            if (slot.* != .zst) all_zero_sized = false;
        }
        // The reuse argument holds this worker's own callable, whose closed
        // capture record a packing of the same layout repacks.
        const reuse: Builder.ReuseKind = if (capture_layouts.len == 0)
            .none
        else
            .{ .static = try b.captureLayout(worker.capture_types, @intFromBool(has_table)) };
        // A capture record of zero-sized values has no storage to read.
        var start = try b.beginErasedWorker(if (all_zero_sized) &.{} else capture_layouts, reuse);
        if (all_zero_sized and capture_layouts.len != 0) {
            b.allocator.free(start.captures);
            start.captures = try b.allocator.alloc(LocalId, capture_layouts.len);
            for (start.captures) |*capture| {
                capture.* = try b.closedLocal(.zst);
                try b.emitEntry(.{ .assign_struct = .{ .target = capture.*, .fields = LIR.LocalSpan.empty(), .next = undefined } });
            }
        }
        if (has_table) try b.beginTable(start.captures[worker.capture_types.len]);
        return try self.finishErasedStart(worker, start);
    }

    /// An erased worker whose captures include a value of an open type (an
    /// encoding that holds the family's variables): its capture record is a
    /// dynamic one, of the family's descriptors, then the captured values.
    fn beginDynamicErased(self: *Gen, worker: lower.Worker) Allocator.Error!Erased {
        const b = self.b;
        b.entry_hole = try b.newHole();
        const capture_ptr = try b.closedLocal(.opaque_ptr);
        // The reuse argument holds this worker's own dynamic capture record,
        // which `dynamicCaptures` borrows or takes, so it exists before
        // them.
        _ = try b.beginReuseArg(.dynamic);
        const start: Builder.ErasedStart = .{
            .entry = b.entry_hole,
            .body_start = undefined,
            .capture_ptr = capture_ptr,
            .captures = try b.dynamicCaptures(worker, capture_ptr, @intFromBool(b.program.inputCount(b.worker_id) != 0)),
            .args = &.{},
            .record = null,
            .ret_layout = undefined,
        };
        return try self.finishErasedStart(worker, start);
    }

    fn finishErasedStart(self: *Gen, worker: lower.Worker, start: Builder.ErasedStart) Allocator.Error!Erased {
        const b = self.b;
        var record: ?LocalId = null;
        if (worker.params.len != 0) record = try b.erasedParamLocal(worker.params);
        const ret_layout = try self.resultLayout(worker.ret);
        const body_start = try b.newHole();
        b.hole = body_start;
        const args = try b.allocator.alloc(LocalId, worker.params.len);
        for (args, 0..) |*arg, index| arg.* = try b.erasedParamValue(record.?, worker.params, @intCast(index));
        return .{ .start = start, .record = record, .ret_layout = ret_layout, .body_start = body_start, .args = args, .captures = start.captures[0..worker.capture_types.len] };
    }

    /// A family callable of `worker` capturing `values` (of `value_types`),
    /// then the family's descriptors.
    fn packFamilyClosure(self: *Gen, worker: WorkerId, values: []const LocalId, value_types: []const TypeId) Allocator.Error!LocalId {
        const inputs = try self.familyInputs();
        if (try self.b.allClosed(value_types)) return try self.b.packClosure(worker, values, value_types, inputs);
        return try self.b.packDynamicClosure(worker, values, value_types, inputs);
    }

    fn finishErased(self: *Gen, frame: Erased) Allocator.Error!void {
        const b = self.b;
        defer b.allocator.free(frame.args);
        defer b.allocator.free(frame.start.captures);
        const args: []const LocalId = if (frame.record) |*record| record[0..1] else &.{};
        try b.finishErasedProc(frame.start.entry, frame.body_start, args, frame.ret_layout, frame.start.capture_ptr);
    }

    /// Bind a callback's trailing encoding and names captures.
    fn bindCallbackCaptures(self: *Gen, captures: []const LocalId) []const LocalId {
        self.encoding = captures[captures.len - 2];
        self.names = captures[captures.len - 1];
        return captures[0 .. captures.len - 2];
    }

    // -- Constructor and runtime --

    fn lowerConstructor(self: *Gen) Allocator.Error!void {
        const frame = try self.beginErased();
        const program_ = self.program();
        const encoding = frame.args[0];
        const entries = try self.b.allocator.dupe(NameEntry, self.fam().names.items);
        defer self.b.allocator.free(entries);
        const captured = try self.b.allocator.alloc(LocalId, 1 + entries.len + frame.captures.len);
        defer self.b.allocator.free(captured);
        captured[0] = encoding;
        @memcpy(captured[1 + entries.len ..], frame.captures);
        self.constructor_locals = frame.captures;
        defer self.constructor_locals = null;
        for (entries, captured[1..][0..entries.len]) |entry, *slot| {
            const label = try self.b.strLiteral(self.store().nameText(entry.label));
            slot.* = (try self.callFormat("rename_field", null, &.{ encoding, label })).value;
        }
        const runtime = try runtimeWorker(program_, self.familyIndex());
        const closure = try self.packFamilyClosure(runtime, captured, program_.worker(runtime).capture_types);
        try self.ret(closure);
        try self.finishErased(frame);
    }

    fn lowerRuntime(self: *Gen) Allocator.Error!void {
        const frame = try self.beginErased();
        const fam_ = self.fam().*;
        self.encoding = frame.captures[0];
        self.names = try self.b.buildStruct(fam_.names_ty, frame.captures[1..]);
        const runtime = functionOf(self.program(), fam_.runtime_fn);
        const result = switch (fam_.kind) {
            .encoder => try self.callHelper(.encoder, fam_.shape, runtime.ret, frame.args),
            .parser => try self.callHelper(.parser, fam_.shape, runtime.ret, frame.args),
        };
        try self.ret(result);
        try self.finishErased(frame);
    }

    // -- Encoders --

    fn lowerEncodeHelper(self: *Gen, value_ty: TypeId, ret_ty: TypeId) Allocator.Error!void {
        const frame = try self.beginDirect();
        self.encoding = frame.params[2];
        self.names = frame.params[3];
        const result = try self.encodeShape(value_ty, frame.params[0], frame.params[1], ret_ty);
        try self.ret(result);
        try self.finishDirect(frame);
    }

    /// Write `value` of `value_ty` into `state`, producing `ret_ty`.
    fn encodeShape(self: *Gen, value_ty: TypeId, value: LocalId, state: LocalId, ret_ty: TypeId) Allocator.Error!LocalId {
        const program_ = self.program();
        switch (try classify(program_, self.familyIndex(), value_ty)) {
            .null_try => |null_try| {
                const merged = try self.merge(ret_ty);
                const err_hole = try self.branchTag(value, value_ty, "Ok");
                const ok = try self.payload(value, value_ty, "Ok", 0);
                const written = try self.callHelper(.encoder, null_try.ok, ret_ty, &.{ ok.value, state });
                try self.jump(merged.id, &.{merged.param}, &.{written});
                self.b.hole = err_hole;
                const null_written = try self.callFormat("encode_null", null, &.{state});
                try self.jump(merged.id, &.{merged.param}, &.{try self.injectTry(null_written.value, null_written.ty, ret_ty)});
                self.b.hole = merged.after;
                return merged.param;
            },
            .dict => {
                const entries = try self.callFormat("to_list", value_ty, &.{value});
                const len = try self.listLen(entries.value, entries.ty);
                return try self.encodeContainer("encode_dict", value_ty, .dict_body, @backingInt(value_ty), 0, &.{entries.value}, &.{entries.ty}, &.{ state, len }, ret_ty);
            },
            .set => {
                const list = try self.callFormat("to_list", value_ty, &.{value});
                // A set is written as a list whose contract subject is the set.
                return try self.encodeList(list.ty, value_ty, list.value, state, ret_ty);
            },
            .custom => |resolved| {
                const encoder = try self.callResolved(resolved, &.{self.encoding});
                const runtime = functionOf(program_, encoder.ty);
                const written = try self.b.emitErasedCall(encoder.value, encoder.ty, &.{ value, state }, runtime.ret);
                return try self.injectTry(written, runtime.ret, ret_ty);
            },
            .list => |list_ty| return try self.encodeList(list_ty, list_ty, value, state, ret_ty),
            .tuple => |tuple_ty| {
                const count = try self.u64Value(program_.store.span(program_.store.get(tuple_ty).tuple).len);
                return try self.encodeContainer("encode_tuple", tuple_ty, .tuple_body, @backingInt(tuple_ty), 0, &.{value}, &.{tuple_ty}, &.{ state, count }, ret_ty);
            },
            .box => |payload_ty| {
                const unboxed = try self.local(payload_ty);
                try self.b.emitLowLevel(unboxed, .box_unbox, &.{value});
                return try self.callHelper(.encoder, payload_ty, ret_ty, &.{ unboxed, state });
            },
            .scalar => |scalar| {
                var buf: [32]u8 = undefined;
                const method = std.fmt.bufPrint(&buf, "encode_{s}", .{@tagName(scalar)}) catch unreachable; // scalar names are short
                const written = try self.callFormat(method, value_ty, &.{ value, state });
                return try self.injectTry(written.value, written.ty, ret_ty);
            },
            .record => |record_ty| {
                const count = try self.u64Value(recordFields(program_, record_ty).len);
                return try self.encodeContainer("encode_record", record_ty, .record_body, @backingInt(record_ty), 0, &.{value}, &.{record_ty}, &.{ state, count }, ret_ty);
            },
            .tag_union => |union_ty| return try self.encodeTagUnion(union_ty, value, state, ret_ty),
        }
    }

    fn encodeList(self: *Gen, list_ty: TypeId, subject: TypeId, list: LocalId, state: LocalId, ret_ty: TypeId) Allocator.Error!LocalId {
        const len = try self.listLen(list, list_ty);
        return try self.encodeContainer("encode_list", subject, .list_body, @backingInt(list_ty), 0, &.{list}, &.{list_ty}, &.{ state, len }, ret_ty);
    }

    /// Call container method `method` (for `subject`) with `leading`
    /// arguments and the body callback `body_kind` capturing `captured`.
    fn encodeContainer(
        self: *Gen,
        method: []const u8,
        subject: TypeId,
        body_kind: PieceKind,
        a: u32,
        b_arg: u32,
        captured: []const LocalId,
        captured_types: []const TypeId,
        leading: []const LocalId,
        ret_ty: TypeId,
    ) Allocator.Error!LocalId {
        const program_ = self.program();
        const resolved = try lookupCall(program_, self.familyIndex(), method, subject);
        const method_fn = switch (resolved) {
            .callable => |callable| callable.fn_ty,
            .checked_error => |fn_ty| fn_ty,
            .structural => invariant("a container encoder method resolved to a structural derivation"),
            .forwarded => invariant("a generated codec format method was forwarded"),
        };
        const method_args = fnArgs(program_, method_fn);
        const body_ty = method_args[method_args.len - 1];
        const body_worker = try callbackWorker(program_, self.familyIndex(), .{ .family = self.family, .kind = body_kind, .a = a, .b = b_arg }, body_ty, captured_types);
        const body = try self.packCallback(body_worker, captured, captured_types);
        const all = try std.mem.concat(self.b.allocator, LocalId, &.{ leading, &.{body} });
        defer self.b.allocator.free(all);
        const written = try self.callResolved(resolved, all);
        return try self.injectTry(written.value, written.ty, ret_ty);
    }

    fn encodeTagUnion(self: *Gen, union_ty: TypeId, value: LocalId, state: LocalId, ret_ty: TypeId) Allocator.Error!LocalId {
        const program_ = self.program();
        const tags = try self.b.allocator.dupe(types.Tag, unionTags(program_, union_ty));
        defer self.b.allocator.free(tags);
        var inhabited: std.ArrayList(types.Tag) = .empty;
        defer inhabited.deinit(self.b.allocator);
        for (tags) |tag_info| {
            if (!try tagUninhabited(program_, tag_info)) try inhabited.append(self.b.allocator, tag_info);
        }
        if (inhabited.items.len == 0) {
            // No value has a tag of this union.
            try self.b.emitTerminal(.runtime_error);
            return try self.local(ret_ty);
        }
        const merged = try self.merge(ret_ty);
        for (inhabited.items, 0..) |tag_info, index| {
            const miss: ?CFStmtId = if (index + 1 < inhabited.items.len) blk: {
                const hole = try self.b.newHole();
                try self.b.branchOnTag(value, union_ty, tag_info.name, hole);
                break :blk hole;
            } else null;
            const payload_types = try self.b.allocator.dupe(TypeId, program_.store.span(tag_info.payloads));
            defer self.b.allocator.free(payload_types);
            const payloads = try self.b.allocator.alloc(LocalId, payload_types.len);
            defer self.b.allocator.free(payloads);
            for (payloads, 0..) |*slot, payload_index| slot.* = (try self.b.tagPayloadValue(value, union_ty, tag_info.name, @intCast(payload_index))).value;
            const tag_name = try self.b.strLiteral(program_.store.nameText(tag_info.name));
            const count = try self.u64Value(payload_types.len);
            const written = try self.encodeContainer("encode_tag", union_ty, .tag_body, @backingInt(union_ty), @backingInt(tag_info.name), payloads, payload_types, &.{ state, tag_name, count }, ret_ty);
            try self.jump(merged.id, &.{merged.param}, &.{written});
            if (miss) |hole| self.b.hole = hole;
        }
        self.b.hole = merged.after;
        return merged.param;
    }

    /// A container body callback: `(container_state, writer) -> Try`.
    const BodyFrame = struct { frame: Erased, values: []const LocalId, state: LocalId, writer: LocalId, writer_ty: TypeId, ret_ty: TypeId };

    fn beginBody(self: *Gen) Allocator.Error!BodyFrame {
        const frame = try self.beginErased();
        const values = self.bindCallbackCaptures(frame.captures);
        const worker = self.b.currentWorker().*;
        return .{ .frame = frame, .values = values, .state = frame.args[0], .writer = frame.args[1], .writer_ty = worker.params[1], .ret_ty = worker.ret };
    }

    /// Write one item through `writer`: its value-writing thunk, preceded by
    /// `leading` arguments. Returns the container state after it.
    fn writeItem(self: *Gen, body: BodyFrame, state: LocalId, leading: []const LocalId, value: LocalId, value_ty: TypeId) Allocator.Error!LocalId {
        const program_ = self.program();
        const writer_args = fnArgs(program_, body.writer_ty);
        const thunk_ty = writer_args[writer_args.len - 1];
        const thunk_worker = try callbackWorker(program_, self.familyIndex(), .{ .family = self.family, .kind = .value_thunk, .a = @backingInt(value_ty), .b = @backingInt(thunk_ty) }, thunk_ty, &.{value_ty});
        const thunk = try self.packCallback(thunk_worker, &.{value}, &.{value_ty});
        const args = try std.mem.concat(self.b.allocator, LocalId, &.{ &.{state}, leading, &.{thunk} });
        defer self.b.allocator.free(args);
        const written = try self.b.emitErasedCall(body.writer, body.writer_ty, args, fnRet(program_, body.writer_ty));
        return try self.unwrap(written, fnRet(program_, body.writer_ty), .{ .ret = body.ret_ty });
    }

    fn finishBody(self: *Gen, body: BodyFrame, state: LocalId) Allocator.Error!void {
        try self.ret(try self.tryOk(body.ret_ty, state));
        try self.finishErased(body.frame);
    }

    fn lowerRecordBody(self: *Gen, record_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const body = try self.beginBody();
        const record = body.values[0];
        const fields = try self.b.allocator.dupe(types.Field, recordFields(program_, record_ty));
        defer self.b.allocator.free(fields);
        const base_index = self.recordNameBase(record_ty);
        var state = body.state;
        for (fields, 0..) |field_info, index| {
            const storage = try program_.layouts.fieldStorage(field_info);
            const stored = try self.b.readField(record_ty, record, @intCast(index), storage);
            const name_value = try self.renamed(base_index + @as(u32, @intCast(index)));
            const missing_ok = if (field_info.kind == .inline_slot) try missingTryOk(program_, field_info.ty) else null;
            if (field_info.kind == .inline_slot and missing_ok == null) {
                state = try self.writeItem(body, state, &.{name_value}, stored, field_info.ty);
                continue;
            }
            // A field that may be missing is written only when present.
            const state_ty = self.b.currentWorker().params[0];
            const merged = try self.merge(state_ty);
            const present_text = if (field_info.kind == .presence_slot) layouts_mod.present_label else "Ok";
            const missing_hole = try self.branchTag(stored, storage, present_text);
            const present = try self.payload(stored, storage, present_text, 0);
            const written = try self.writeItem(body, state, &.{name_value}, present.value, present.ty);
            try self.jump(merged.id, &.{merged.param}, &.{written});
            self.b.hole = missing_hole;
            try self.jump(merged.id, &.{merged.param}, &.{state});
            self.b.hole = merged.after;
            state = merged.param;
        }
        try self.finishBody(body, state);
    }

    fn lowerTupleBody(self: *Gen, tuple_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const body = try self.beginBody();
        const tuple = body.values[0];
        const items = try self.b.allocator.dupe(TypeId, program_.store.span(program_.store.get(tuple_ty).tuple));
        defer self.b.allocator.free(items);
        var state = body.state;
        for (items, 0..) |item_ty, index| {
            const item = try self.b.readField(tuple_ty, tuple, @intCast(index), item_ty);
            state = try self.writeItem(body, state, &.{}, item, item_ty);
        }
        try self.finishBody(body, state);
    }

    fn lowerTagBody(self: *Gen, union_ty: TypeId, tag_name: NameId) Allocator.Error!void {
        const body = try self.beginBody();
        const variant = try self.b.closedVariant(union_ty, tag_name);
        const payload_types = try self.b.allocator.dupe(TypeId, variant.payloads);
        defer self.b.allocator.free(payload_types);
        var state = body.state;
        for (payload_types, body.values) |payload_ty, payload_value| {
            state = try self.writeItem(body, state, &.{}, payload_value, payload_ty);
        }
        try self.finishBody(body, state);
    }

    const ListKind = enum { list, dict };

    /// A list's or dict's body: one writer call per element, in a loop.
    fn lowerListBody(self: *Gen, kind: ListKind) Allocator.Error!void {
        const program_ = self.program();
        const body = try self.beginBody();
        const list = body.values[0];
        const list_ty = self.b.currentWorker().capture_types[0];
        const elem_ty = switch (program_.store.get(list_ty)) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a generated list encoder's elements are not a list"),
        };
        const len = try self.listLen(list, list_ty);
        const head = self.b.freshJoin();
        const index = try self.b.closedLocal(.u64);
        const state_ty = self.b.currentWorker().params[0];
        const state = try self.local(state_ty);
        const head_body = try self.declareJoin(head, &.{ index, state }, &.{});
        try self.jump(head, &.{ index, state }, &.{ try self.u64Value(0), body.state });
        self.b.store.shapes.loop = true;
        self.b.hole = head_body;
        const more = try self.branchIf(try self.lowLevelLayout(.bool_not, &.{try self.isEq(index, len)}, .bool));
        const elem = try self.local(elem_ty);
        try self.b.emitListLowLevel(elem, .list_get_unsafe, &.{ list, index }, elem_ty, list_ty);
        const next_state = switch (kind) {
            .list => try self.writeItem(body, state, &.{}, elem, elem_ty),
            .dict => blk: {
                const items = program_.store.span(program_.store.get(elem_ty).tuple);
                const key_ty = items[0];
                const value_ty = items[1];
                const key = try self.b.readField(elem_ty, elem, 0, key_ty);
                const item_value = try self.b.readField(elem_ty, elem, 1, value_ty);
                const writer_args = fnArgs(program_, body.writer_ty);
                const key_writer_ty = writer_args[1];
                const key_worker = try callbackWorker(program_, self.familyIndex(), .{ .family = self.family, .kind = .key_thunk, .a = @backingInt(key_ty), .b = @backingInt(key_writer_ty) }, key_writer_ty, &.{key_ty});
                const key_thunk = try self.packCallback(key_worker, &.{key}, &.{key_ty});
                break :blk try self.writeItem(body, state, &.{key_thunk}, item_value, value_ty);
            },
        };
        try self.jump(head, &.{ index, state }, &.{ try self.addOne(index), next_state });
        self.b.hole = more;
        try self.finishBody(body, state);
    }

    fn lowerValueThunk(self: *Gen, value_ty: TypeId) Allocator.Error!void {
        const frame = try self.beginErased();
        const values = self.bindCallbackCaptures(frame.captures);
        const worker = self.b.currentWorker().*;
        const result = try self.callHelper(.encoder, value_ty, worker.ret, &.{ values[0], frame.args[0] });
        try self.ret(result);
        try self.finishErased(frame);
    }

    fn lowerKeyThunk(self: *Gen, key_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const frame = try self.beginErased();
        const values = self.bindCallbackCaptures(frame.captures);
        const worker = self.b.currentWorker().*;
        const key = values[0];
        const state = frame.args[0];
        const result = switch (dictKeyRouteForKey(program_, self.familyIndex(), key_ty)) {
            .scalar_key => blk: {
                const scalar = scalarOf(program_, key_ty) orelse invariant("scalar dict key route had a non-scalar key");
                var buf: [40]u8 = undefined;
                const method = std.fmt.bufPrint(&buf, "encode_key_{s}", .{@tagName(scalar)}) catch unreachable; // scalar names are short
                const written = try self.callFormat(method, key_ty, &.{ self.encoding, key, state });
                break :blk try self.injectTry(written.value, written.ty, worker.ret);
            },
            .unit_tag_key => blk: {
                const text = try self.unitTagName(key, key_ty);
                const written = try self.callFormat("encode_key_str", try self.strTy(), &.{ self.encoding, text, state });
                break :blk try self.injectTry(written.value, written.ty, worker.ret);
            },
            .codec_with_key_start => blk: {
                const started = try self.callFormat("encode_key_start", null, &.{ self.encoding, state });
                const opened = try self.unwrap(started.value, started.ty, .{ .ret = worker.ret });
                break :blk try self.callHelper(.encoder, key_ty, worker.ret, &.{ key, opened });
            },
            .none => invariant("generated dict encoder key had .none dict_key_route"),
        };
        try self.ret(result);
        try self.finishErased(frame);
    }

    /// The name of the payload-free tag `value` holds.
    fn unitTagName(self: *Gen, value: LocalId, union_ty: TypeId) Allocator.Error!LocalId {
        const program_ = self.program();
        const tags = try self.b.allocator.dupe(types.Tag, unionTags(program_, union_ty));
        defer self.b.allocator.free(tags);
        const merged = try self.merge(try self.strTy());
        for (tags, 0..) |tag_info, index| {
            const miss: ?CFStmtId = if (index + 1 < tags.len) blk: {
                const hole = try self.b.newHole();
                try self.b.branchOnTag(value, union_ty, tag_info.name, hole);
                break :blk hole;
            } else null;
            try self.jump(merged.id, &.{merged.param}, &.{try self.b.strLiteral(program_.store.nameText(tag_info.name))});
            if (miss) |hole| self.b.hole = hole;
        }
        self.b.hole = merged.after;
        return merged.param;
    }

    // -- Parsers --

    fn lowerParseHelper(self: *Gen, value_ty: TypeId, ret_ty: TypeId) Allocator.Error!void {
        const frame = try self.beginDirect();
        self.encoding = frame.params[1];
        self.names = frame.params[2];
        try self.parseShape(value_ty, frame.params[0], ret_ty);
        try self.finishDirect(frame);
    }

    /// The `{ rest, value }` record a parser returns.
    fn parsedType(self: *Gen, value_ty: TypeId) Allocator.Error!TypeId {
        const state_ty = self.fam().state;
        var fields = [_]types.Field{
            .{ .name = try self.name("rest"), .ty = state_ty, .kind = .inline_slot },
            .{ .name = try self.name("value"), .ty = value_ty, .kind = .inline_slot },
        };
        std.mem.sort(types.Field, &fields, self.store(), struct {
            fn lessThan(s: *types.Store, a: types.Field, b: types.Field) bool {
                return s.nameLessThan(a.name, b.name);
            }
        }.lessThan);
        return self.store().intern(.{ .record = .{ .fields = &fields, .ext = null } });
    }

    /// The result type of parsing `value_ty` with the errors of `ret_ty`.
    fn parseResultType(self: *Gen, value_ty: TypeId, ret_ty: TypeId) Allocator.Error!TypeId {
        return self.tryType(ret_ty, try self.parsedType(value_ty), (try requireTry(self.program(), ret_ty)).err);
    }

    /// `Ok({ rest, value })` of `ret_ty`.
    fn parsedOk(self: *Gen, ret_ty: TypeId, value: LocalId, rest: LocalId) Allocator.Error!LocalId {
        const parts = try requireTry(self.program(), ret_ty);
        const record_ty = parts.ok;
        const fields = recordFields(self.program(), try self.b.structuralType(record_ty));
        var values: [2]LocalId = undefined;
        for (fields, 0..) |field_info, index| {
            values[index] = if (std.mem.eql(u8, self.store().nameText(field_info.name), "rest")) rest else value;
        }
        return self.tryOk(ret_ty, try self.b.buildStruct(record_ty, &values));
    }

    const Parsed = struct { value: LocalId, rest: LocalId };

    /// The value and rest of a successful parse result `result` of
    /// `result_ty`; failures go to `on_err`.
    fn unwrapParsed(self: *Gen, result: LocalId, result_ty: TypeId, on_err: OnErr) Allocator.Error!Parsed {
        const ok = try self.unwrap(result, result_ty, on_err);
        const ok_ty = (try requireTry(self.program(), result_ty)).ok;
        return .{
            .value = (try self.field(ok, ok_ty, "value")).value,
            .rest = (try self.field(ok, ok_ty, "rest")).value,
        };
    }

    /// Parse a value of `value_ty` from `state` with the family helper.
    fn parseWith(self: *Gen, value_ty: TypeId, state: LocalId, ret_ty: TypeId, on_err: OnErr) Allocator.Error!Parsed {
        const result_ty = try self.parseResultType(value_ty, ret_ty);
        const result = try self.callHelper(.parser, value_ty, result_ty, &.{state});
        return try self.unwrapParsed(result, result_ty, on_err);
    }

    /// Branch on the tags `texts` of `value`: returns the hole of each tag's
    /// path, testing every tag but the last.
    fn switchTags(self: *Gen, value: LocalId, ty: TypeId, texts: []const []const u8, holes: []CFStmtId) Allocator.Error!void {
        for (texts, holes, 0..) |text, *hole, index| {
            if (index + 1 == texts.len) {
                hole.* = try self.b.currentHole();
                break;
            }
            const miss = try self.branchTag(value, ty, text);
            hole.* = try self.b.currentHole();
            self.b.hole = miss;
        }
    }

    fn scalarMethod(buf: []u8, prefix: []const u8, scalar: Scalar) []const u8 {
        return std.fmt.bufPrint(buf, "{s}{s}", .{ prefix, @tagName(scalar) }) catch unreachable; // scalar method names are short
    }

    /// Parse `value_ty` from `state`; every path returns `ret_ty`.
    fn parseShape(self: *Gen, value_ty: TypeId, state: LocalId, ret_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const on_err: OnErr = .{ .ret = ret_ty };
        switch (try classify(program_, self.familyIndex(), value_ty)) {
            .null_try => |null_try| {
                const parts = (try tryParts(program_, value_ty)).?;
                const nulled = try self.callFormat("parse_null", null, &.{ self.encoding, state });
                const err_hole = try self.branchTag(nulled.value, nulled.ty, "Ok");
                const rest = try self.payload(nulled.value, nulled.ty, "Ok", 0);
                const null_value = try self.tryErr(value_ty, try self.tag(parts.err, "Null", &.{}));
                try self.ret(try self.parsedOk(ret_ty, null_value, rest.value));
                self.b.hole = err_hole;
                const parsed = try self.parseWith(null_try.ok, state, ret_ty, on_err);
                try self.ret(try self.parsedOk(ret_ty, try self.tryOk(value_ty, parsed.value), parsed.rest));
            },
            .dict => |dict| try self.parseCounted(.{ .dict = .{ .key = dict.key, .value = dict.value } }, value_ty, state, ret_ty, null),
            .set => |elem| {
                const list_ty = try self.store().intern(.{ .list = elem });
                try self.parseCounted(.{ .list = elem }, list_ty, state, ret_ty, value_ty);
            },
            .custom => |resolved| {
                const parser = try self.callResolved(resolved, &.{self.encoding});
                const runtime = functionOf(program_, parser.ty);
                const result = try self.b.emitErasedCall(parser.value, parser.ty, &.{state}, runtime.ret);
                try self.ret(try self.injectTry(result, runtime.ret, ret_ty));
            },
            .list => |list_ty| try self.parseCounted(.{ .list = program_.store.get(list_ty).list }, list_ty, state, ret_ty, null),
            .tuple => |tuple_ty| try self.parseTuple(tuple_ty, value_ty, state, ret_ty),
            .box => |payload_ty| {
                const parsed = try self.parseWith(payload_ty, state, ret_ty, on_err);
                const boxed = try self.local(value_ty);
                try self.b.emitLowLevel(boxed, .box_box, &.{parsed.value});
                try self.ret(try self.parsedOk(ret_ty, boxed, parsed.rest));
            },
            .scalar => |scalar| {
                var buf: [40]u8 = undefined;
                const result = try self.callFormat(scalarMethod(&buf, "parse_", scalar), value_ty, &.{ self.encoding, state });
                try self.ret(try self.injectTry(result.value, result.ty, ret_ty));
            },
            .record => |record_ty| try self.parseRecord(record_ty, value_ty, state, ret_ty),
            .tag_union => |union_ty| {
                const resolved = try lookupCall(program_, self.familyIndex(), "parse_tag_union", union_ty);
                const method_fn = switch (resolved) {
                    .callable => |callable| callable.fn_ty,
                    .checked_error => |fn_ty| fn_ty,
                    .structural => invariant("parse_tag_union resolved to a structural derivation"),
                    .forwarded => invariant("a generated codec format method was forwarded"),
                };
                const worker = try callbackWorker(program_, self.familyIndex(), .{ .family = self.family, .kind = .tag_spec, .a = @backingInt(union_ty), .b = @backingInt(method_fn) }, try self.specType(method_fn), &.{});
                const spec = try self.packCallback(worker, &.{}, &.{});
                const result = try self.callResolved(resolved, &.{ self.encoding, spec, state });
                try self.ret(try self.injectTry(result.value, result.ty, ret_ty));
            },
        }
    }

    const Counted = union(enum) {
        list: TypeId,
        dict: struct { key: TypeId, value: TypeId },
    };

    /// A list or dict: the format says up front whether it knows the entry
    /// count (`Counted`), or answers after each entry (`Uncounted`). With
    /// `set_ty`, the parsed list becomes that set.
    fn parseCounted(self: *Gen, container: Counted, container_ty: TypeId, state: LocalId, ret_ty: TypeId, set_ty: ?TypeId) Allocator.Error!void {
        const on_err: OnErr = .{ .ret = ret_ty };
        const prefix = switch (container) {
            .list => "parse_list_",
            .dict => "parse_dict_",
        };
        var buf: [40]u8 = undefined;
        // A set is read as a list whose contract subject is the set.
        const subject = set_ty orelse container_ty;
        const start_method = std.fmt.bufPrint(&buf, "{s}start", .{prefix}) catch unreachable; // format method names are short
        const started = try self.callFormat(start_method, subject, &.{ self.encoding, state });
        const event = try self.unwrap(started.value, started.ty, on_err);
        const event_ty = (try requireTry(self.program(), started.ty)).ok;

        const head = self.b.freshJoin();
        const cursor = try self.local(self.fam().state);
        const acc = try self.local(container_ty);
        const counted = try self.b.closedLocal(.bool);
        const remaining = try self.b.closedLocal(.u64);
        const params = [_]LocalId{ cursor, acc, counted, remaining };
        const head_body = try self.declareJoin(head, &params, &.{});
        var holes: [2]CFStmtId = undefined;
        try self.switchTags(event, event_ty, &.{ "Counted", "Uncounted" }, &holes);
        self.b.hole = holes[0];
        {
            const payload_value = try self.payload(event, event_ty, "Counted", 0);
            const len = try self.field(payload_value.value, payload_value.ty, "len");
            const rest = try self.field(payload_value.value, payload_value.ty, "rest");
            try self.jump(head, &params, &.{ rest.value, try self.emptyContainer(container, container_ty, len.value), try self.b.boolValue(true), len.value });
        }
        self.b.hole = holes[1];
        {
            const rest = try self.payload(event, event_ty, "Uncounted", 0);
            const zero = try self.u64Value(0);
            try self.jump(head, &params, &.{ rest.value, try self.emptyContainer(container, container_ty, zero), try self.b.boolValue(false), zero });
        }
        self.b.store.shapes.loop = true;
        self.b.hole = head_body;
        const uncounted_hole = try self.branchIf(counted);
        // Counted: stop when no entry remains.
        const more_hole = try self.branchIf(try self.isEq(remaining, try self.u64Value(0)));
        try self.finishCounted(ret_ty, set_ty, acc, cursor);
        self.b.hole = more_hole;
        try self.parseEntry(container, container_ty, cursor, acc, head, &params, try self.subOne(remaining), true, ret_ty, set_ty);
        // Uncounted: ask the format whether another entry follows.
        self.b.hole = uncounted_hole;
        const next_method = std.fmt.bufPrint(&buf, "{s}next", .{prefix}) catch unreachable; // format method names are short
        const next = try self.callFormat(next_method, subject, &.{ self.encoding, cursor });
        const next_event = try self.unwrap(next.value, next.ty, on_err);
        const next_ty = (try requireTry(self.program(), next.ty)).ok;
        const item_text = switch (container) {
            .list => "Item",
            .dict => "Entry",
        };
        try self.switchTags(next_event, next_ty, &.{ item_text, "Done" }, &holes);
        self.b.hole = holes[1];
        const done_rest = try self.payload(next_event, next_ty, "Done", 0);
        try self.finishCounted(ret_ty, set_ty, acc, done_rest.value);
        self.b.hole = holes[0];
        const item_state = try self.payload(next_event, next_ty, item_text, 0);
        try self.parseEntry(container, container_ty, item_state.value, acc, head, &params, remaining, false, ret_ty, set_ty);
    }

    fn emptyContainer(self: *Gen, container: Counted, container_ty: TypeId, capacity: LocalId) Allocator.Error!LocalId {
        return switch (container) {
            .list => blk: {
                const list = try self.local(container_ty);
                try self.b.emitListLowLevel(list, .list_with_capacity, &.{capacity}, listElem(self.program(), container_ty), container_ty);
                break :blk list;
            },
            .dict => (try self.callFormat("with_capacity", container_ty, &.{capacity})).value,
        };
    }

    fn finishCounted(self: *Gen, ret_ty: TypeId, set_ty: ?TypeId, acc: LocalId, rest: LocalId) Allocator.Error!void {
        const value = if (set_ty) |set| (try self.callFormat("from_list", set, &.{acc})).value else acc;
        try self.ret(try self.parsedOk(ret_ty, value, rest));
    }

    /// One entry from `entry_state`, then the loop continues (or, uncounted,
    /// the format says it is done).
    fn parseEntry(
        self: *Gen,
        container: Counted,
        container_ty: TypeId,
        entry_state: LocalId,
        acc: LocalId,
        head: LIR.JoinPointId,
        params: []const LocalId,
        remaining: LocalId,
        counted: bool,
        ret_ty: TypeId,
        set_ty: ?TypeId,
    ) Allocator.Error!void {
        const on_err: OnErr = .{ .ret = ret_ty };
        var after_entry: LocalId = undefined;
        var next_acc: LocalId = undefined;
        switch (container) {
            .list => |elem_ty| {
                const parsed = try self.parseWith(elem_ty, entry_state, ret_ty, on_err);
                next_acc = try self.append(acc, container_ty, parsed.value);
                after_entry = parsed.rest;
            },
            .dict => |dict| {
                const key = try self.parseKey(container_ty, dict.key, entry_state, ret_ty);
                const separated = try self.callFormat("parse_dict_after_key", container_ty, &.{ self.encoding, key.rest });
                const value_state = try self.unwrap(separated.value, separated.ty, on_err);
                const parsed = try self.parseWith(dict.value, value_state, ret_ty, on_err);
                next_acc = (try self.callFormat("insert", container_ty, &.{ acc, key.value, parsed.value })).value;
                after_entry = parsed.rest;
            },
        }
        if (counted) {
            try self.jump(head, params, &.{ after_entry, next_acc, params[2], remaining });
            return;
        }
        const after_method = switch (container) {
            .list => "parse_list_after_item",
            .dict => "parse_dict_after_entry",
        };
        const after = try self.callFormat(after_method, set_ty orelse container_ty, &.{ self.encoding, after_entry });
        const event = try self.unwrap(after.value, after.ty, on_err);
        const event_ty = (try requireTry(self.program(), after.ty)).ok;
        var holes: [2]CFStmtId = undefined;
        try self.switchTags(event, event_ty, &.{ "Continue", "Done" }, &holes);
        self.b.hole = holes[0];
        const continued = try self.payload(event, event_ty, "Continue", 0);
        try self.jump(head, params, &.{ continued.value, next_acc, params[2], remaining });
        self.b.hole = holes[1];
        const done = try self.payload(event, event_ty, "Done", 0);
        try self.finishCounted(ret_ty, set_ty, next_acc, done.value);
    }

    fn append(self: *Gen, list: LocalId, list_ty: TypeId, elem: LocalId) Allocator.Error!LocalId {
        const elem_ty = listElem(self.program(), list_ty);
        const reserved = try self.local(list_ty);
        try self.b.emitListLowLevel(reserved, .list_reserve_for_append, &.{ list, try self.u64Value(1) }, elem_ty, list_ty);
        const appended = try self.local(list_ty);
        try self.b.emitListLowLevel(appended, .list_append_unsafe, &.{ reserved, elem }, elem_ty, list_ty);
        return appended;
    }

    /// A dict key: routed explicitly by the checker's `dict_key_route`.
    fn parseKey(self: *Gen, dict_ty: TypeId, key_ty: TypeId, state: LocalId, ret_ty: TypeId) Allocator.Error!Parsed {
        const program_ = self.program();
        const on_err: OnErr = .{ .ret = ret_ty };
        switch (dictKeyRoute(program_, self.familyIndex(), dict_ty)) {
            .scalar_key => {
                const scalar = scalarOf(program_, key_ty) orelse invariant("scalar dict key route had a non-scalar key");
                var buf: [40]u8 = undefined;
                const result = try self.callFormat(scalarMethod(&buf, "parse_key_", scalar), key_ty, &.{ self.encoding, state });
                return try self.unwrapParsed(result.value, result.ty, on_err);
            },
            .unit_tag_key => {
                const result = try self.callFormat("parse_key_str", try self.strTy(), &.{ self.encoding, state });
                const parsed = try self.unwrapParsed(result.value, result.ty, on_err);
                const tags = try self.b.allocator.dupe(types.Tag, unionTags(program_, key_ty));
                defer self.b.allocator.free(tags);
                const merged = try self.merge(key_ty);
                for (tags) |tag_info| {
                    const literal = try self.b.strLiteral(program_.store.nameText(tag_info.name));
                    const matches = try self.lowLevelLayout(.str_is_eq, &.{ parsed.value, literal }, .bool);
                    const miss = try self.branchIf(matches);
                    try self.jump(merged.id, &.{merged.param}, &.{try self.b.buildTag(key_ty, tag_info.name, &.{})});
                    self.b.hole = miss;
                }
                // A name no tag has is the one key failure the codec detects.
                const invalid = try self.callFormat("invalid_value", null, &.{ self.encoding, parsed.rest });
                try self.failWith(invalid.value, invalid.ty, on_err);
                self.b.hole = merged.after;
                return .{ .value = merged.param, .rest = parsed.rest };
            },
            .codec_with_key_start => {
                const started = try self.callFormat("parse_key_start", key_ty, &.{ self.encoding, state });
                const opened = try self.unwrap(started.value, started.ty, on_err);
                return try self.parseWith(key_ty, opened, ret_ty, on_err);
            },
            .none => invariant("generated dict parser key had .none dict_key_route"),
        }
    }

    /// A tuple has a static arity: the format is told the element count.
    fn parseTuple(self: *Gen, tuple_ty: TypeId, value_ty: TypeId, state: LocalId, ret_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const on_err: OnErr = .{ .ret = ret_ty };
        const items = try self.b.allocator.dupe(TypeId, program_.store.span(program_.store.get(tuple_ty).tuple));
        defer self.b.allocator.free(items);
        const len = try self.u64Value(items.len);
        const started = try self.callFormat("parse_tuple_start", tuple_ty, &.{ self.encoding, state, len });
        var cursor = try self.unwrap(started.value, started.ty, on_err);
        const values = try self.b.allocator.alloc(LocalId, items.len);
        defer self.b.allocator.free(values);
        for (items, values, 0..) |item_ty, *value, index| {
            if (index != 0) {
                const separated = try self.callFormat("parse_tuple_next", tuple_ty, &.{ self.encoding, cursor, try self.u64Value(index), len });
                cursor = try self.unwrap(separated.value, separated.ty, on_err);
            }
            const parsed = try self.parseWith(item_ty, cursor, ret_ty, on_err);
            value.* = parsed.value;
            cursor = parsed.rest;
        }
        const ended = try self.callFormat("parse_tuple_end", tuple_ty, &.{ self.encoding, cursor, len });
        const rest = try self.unwrap(ended.value, ended.ty, on_err);
        try self.ret(try self.parsedOk(ret_ty, try self.b.buildStruct(value_ty, values), rest));
    }

    /// A record: one loop over the format's field events. Each field's slot
    /// is `#Missing` until its value parses; each field's value parser is
    /// one join every matching event jumps to; every failure inside the loop
    /// reaches one error join that releases the slots and the field names.
    fn parseRecord(self: *Gen, record_ty: TypeId, value_ty: TypeId, state: LocalId, ret_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const b = self.b;
        const allocator = b.allocator;
        const err_ty = (try requireTry(program_, ret_ty)).err;
        const fields = try allocator.dupe(types.Field, recordFields(program_, record_ty));
        defer allocator.free(fields);
        const base_index = self.recordNameBase(record_ty);

        // The field set the format matches names against.
        const field_call = try lookupCall(program_, self.familyIndex(), "parse_record_field", record_ty);
        const field_fn = switch (field_call) {
            .callable => |callable| callable.fn_ty,
            .checked_error => |fn_ty| fn_ty,
            .structural => invariant("parse_record_field resolved to a structural derivation"),
            .forwarded => invariant("a generated codec format method was forwarded"),
        };
        const field_set_ty = fnArgs(program_, field_fn)[1];
        const handle_ty = switch (program_.store.get(field_set_ty)) {
            .list => |elem| elem,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a record parser's field set is not a list of field handles"),
        };
        const names = try allocator.alloc(LocalId, fields.len);
        defer allocator.free(names);
        const handles = try allocator.alloc(LocalId, fields.len);
        defer allocator.free(handles);
        for (names, handles, 0..) |*name_value, *handle, index| {
            name_value.* = try self.renamed(base_index + @as(u32, @intCast(index)));
            handle.* = try self.fieldHandle(handle_ty, @intCast(index), name_value.*);
        }
        const field_set = try self.local(field_set_ty);
        try b.emitLinear(.{ .assign_list = .{ .target = field_set, .elems = try b.store.addLocalSpan(handles), .next = undefined } });

        const started = try self.callFormat("parse_record_start", record_ty, &.{ self.encoding, state });
        const start_event = try self.unwrap(started.value, started.ty, .{ .ret = ret_ty });
        const start_ty = (try requireTry(program_, started.ty)).ok;

        // Loop state: cursor, done, counted, remaining, then one slot per field.
        const slot_types = try allocator.alloc(TypeId, fields.len);
        defer allocator.free(slot_types);
        for (fields, slot_types) |field_info, *slot_ty| slot_ty.* = try program_.layouts.presenceSlot(field_info.ty);
        const head = b.freshJoin();
        const params = try allocator.alloc(LocalId, 4 + fields.len);
        defer allocator.free(params);
        params[0] = try self.local(self.fam().state);
        params[1] = try b.closedLocal(.bool);
        params[2] = try b.closedLocal(.bool);
        params[3] = try b.closedLocal(.u64);
        for (params[4..], slot_types) |*param, slot_ty| param.* = try self.local(slot_ty);
        const cursor = params[0];
        const done = params[1];
        const counted = params[2];
        const remaining = params[3];
        const slots = params[4..];
        const head_body = try self.declareJoin(head, params, &.{});

        const initial = try allocator.alloc(LocalId, params.len);
        defer allocator.free(initial);
        var start_holes: [2]CFStmtId = undefined;
        try self.switchTags(start_event, start_ty, &.{ "Counted", "Uncounted" }, &start_holes);
        for (start_holes, 0..) |hole, which| {
            b.hole = hole;
            if (which == 0) {
                const counted_value = try self.payload(start_event, start_ty, "Counted", 0);
                initial[0] = (try self.field(counted_value.value, counted_value.ty, "rest")).value;
                initial[2] = try b.boolValue(true);
                initial[3] = (try self.field(counted_value.value, counted_value.ty, "len")).value;
            } else {
                initial[0] = (try self.payload(start_event, start_ty, "Uncounted", 0)).value;
                initial[2] = try b.boolValue(false);
                initial[3] = try self.u64Value(0);
            }
            initial[1] = try b.boolValue(false);
            for (initial[4..], slot_types) |*slot, slot_ty| slot.* = try self.tag(slot_ty, layouts_mod.missing_label, &.{});
            try self.jump(head, params, initial);
        }
        b.store.shapes.loop = true;
        b.hole = head_body;

        // The error join, which owns the field set, the field names, and the
        // slots, so each releases once rather than at every failing call.
        const err_join = b.freshJoin();
        const err_param = try self.local(err_ty);
        const retained = try std.mem.concat(allocator, LocalId, &.{ &.{field_set}, names, slots });
        defer allocator.free(retained);
        const err_body = try self.declareJoin(err_join, &.{err_param}, retained);
        const loop_hole = b.hole;
        b.hole = err_body;
        try self.ret(try self.tryErr(ret_ty, err_param));
        b.hole = loop_hole;
        const on_err: OnErr = .{ .join = .{ .id = err_join, .param = err_param, .err_ty = err_ty } };

        const next = try allocator.alloc(LocalId, params.len);
        defer allocator.free(next);

        // After an entry: counted records count it down; uncounted records
        // ask the format whether another follows.
        const entry_end = b.freshJoin();
        const entry_state = try self.local(self.fam().state);
        const entry_body = try self.declareJoin(entry_end, &.{entry_state}, &.{});
        const after_entries = b.hole;
        b.hole = entry_body;
        {
            const uncounted_hole = try self.branchIf(counted);
            @memcpy(next, params);
            next[0] = entry_state;
            next[3] = try self.subOne(remaining);
            try self.jump(head, params, next);
            b.hole = uncounted_hole;
            const after = try self.callFormat("parse_record_after_field", record_ty, &.{ self.encoding, entry_state });
            const event = try self.unwrap(after.value, after.ty, on_err);
            const event_ty = (try requireTry(program_, after.ty)).ok;
            var holes: [2]CFStmtId = undefined;
            try self.switchTags(event, event_ty, &.{ "Continue", "Done" }, &holes);
            for (holes, [_][]const u8{ "Continue", "Done" }, 0..) |hole, text, which| {
                b.hole = hole;
                @memcpy(next, params);
                next[0] = (try self.payload(event, event_ty, text, 0)).value;
                next[1] = try b.boolValue(which == 1);
                try self.jump(head, params, next);
            }
        }
        b.hole = after_entries;

        // An entry no field matches is skipped.
        const skip = b.freshJoin();
        const skip_state = try self.local(self.fam().state);
        const skip_body = try self.declareJoin(skip, &.{skip_state}, &.{});
        const after_skip = b.hole;
        b.hole = skip_body;
        {
            const skipped = try self.callFormat("skip_record_field", null, &.{ self.encoding, skip_state });
            const rest = try self.unwrap(skipped.value, skipped.ty, on_err);
            try self.jump(entry_end, &.{entry_state}, &.{rest});
        }
        b.hole = after_skip;

        // One value parser per field.
        const field_joins = try allocator.alloc(LIR.JoinPointId, fields.len);
        defer allocator.free(field_joins);
        const field_states = try allocator.alloc(LocalId, fields.len);
        defer allocator.free(field_states);
        for (fields, field_joins, field_states, slots, slot_types) |field_info, *join, *field_state, slot, slot_ty| {
            join.* = b.freshJoin();
            field_state.* = try self.local(self.fam().state);
            const body = try self.declareJoin(join.*, &.{field_state.*}, &.{});
            const after_field = b.hole;
            b.hole = body;
            const missing_ok = if (field_info.kind == .inline_slot) try missingTryOk(program_, field_info.ty) else null;
            const parsed = try self.parseWith(missing_ok orelse field_info.ty, field_state.*, ret_ty, on_err);
            const value = if (missing_ok != null) try self.tryOk(field_info.ty, parsed.value) else parsed.value;
            // The slot's old value is released before it is replaced.
            try self.setParam(slot, try self.tag(slot_ty, layouts_mod.present_label, &.{value}));
            try self.jump(entry_end, &.{entry_state}, &.{parsed.rest});
            b.hole = after_field;
        }

        // The loop head: finish, or read the next field event.
        const step_hole = try self.branchIf(try self.finished(done, counted, remaining));
        try self.finishRecord(value_ty, fields, slots, slot_types, names, cursor, ret_ty, on_err);
        b.hole = step_hole;
        const step = try self.callResolved(field_call, &.{ self.encoding, field_set, cursor });
        const event = try self.unwrap(step.value, step.ty, on_err);
        const event_ty = (try requireTry(program_, step.ty)).ok;
        var holes: [5]CFStmtId = undefined;
        const event_texts = [_][]const u8{ "Continue", "Done", "Field", "TryField", "TryFieldCaseless" };
        try self.switchTags(event, event_ty, &event_texts, &holes);
        // Continue: the format consumed a whole entry itself.
        b.hole = holes[0];
        {
            @memcpy(next, params);
            next[0] = (try self.payload(event, event_ty, "Continue", 0)).value;
            const uncounted_hole = try self.branchIf(counted);
            const continued = next[0];
            next[3] = try self.subOne(remaining);
            try self.jump(head, params, next);
            b.hole = uncounted_hole;
            @memcpy(next, params);
            next[0] = continued;
            try self.jump(head, params, next);
        }
        b.hole = holes[1];
        @memcpy(next, params);
        next[0] = (try self.payload(event, event_ty, "Done", 0)).value;
        next[1] = try b.boolValue(true);
        try self.jump(head, params, next);
        // Field: the format matched the name against the field set.
        b.hole = holes[2];
        {
            const payload_value = try self.payload(event, event_ty, "Field", 0);
            const rest = (try self.field(payload_value.value, payload_value.ty, "rest")).value;
            const handle = try self.field(payload_value.value, payload_value.ty, "field");
            if (fields.len == 0) {
                try self.jump(skip, &.{skip_state}, &.{rest});
            } else {
                const index = (try self.field(handle.value, handle.ty, "index")).value;
                for (field_joins, field_states, 0..) |join, field_state, field_index| {
                    if (field_index + 1 < fields.len) {
                        const miss = try self.branchIf(try self.isEq(index, try self.u64Value(field_index)));
                        try self.jump(join, &.{field_state}, &.{rest});
                        b.hole = miss;
                    } else {
                        try self.jump(join, &.{field_state}, &.{rest});
                    }
                }
            }
        }
        // TryField and TryFieldCaseless: match the name here.
        for ([_][]const u8{ "TryField", "TryFieldCaseless" }, [_]LIR.LowLevel{ .str_is_eq, .str_caseless_ascii_equals }, 3..) |text, compare, which| {
            b.hole = holes[which];
            const payload_value = try self.payload(event, event_ty, text, 0);
            const key = (try self.field(payload_value.value, payload_value.ty, "name")).value;
            const rest = (try self.field(payload_value.value, payload_value.ty, "rest")).value;
            for (field_joins, field_states, names) |join, field_state, name_value| {
                const miss = try self.branchIf(try self.lowLevelLayout(compare, &.{ key, name_value }, .bool));
                try self.jump(join, &.{field_state}, &.{rest});
                b.hole = miss;
            }
            try self.jump(skip, &.{skip_state}, &.{rest});
        }
    }

    /// `done or (counted and remaining == 0)`.
    fn finished(self: *Gen, done: LocalId, counted: LocalId, remaining: LocalId) Allocator.Error!LocalId {
        const merged = try self.merge(try self.boolTy());
        const not_done = try self.branchIf(done);
        try self.jump(merged.id, &.{merged.param}, &.{try self.b.boolValue(true)});
        self.b.hole = not_done;
        const uncounted = try self.branchIf(counted);
        try self.jump(merged.id, &.{merged.param}, &.{try self.isEq(remaining, try self.u64Value(0))});
        self.b.hole = uncounted;
        try self.jump(merged.id, &.{merged.param}, &.{try self.b.boolValue(false)});
        self.b.hole = merged.after;
        return merged.param;
    }

    /// Build the record from its slots, asking the format to report absent
    /// required fields before any slot is consumed.
    fn finishRecord(
        self: *Gen,
        value_ty: TypeId,
        fields: []const types.Field,
        slots: []const LocalId,
        slot_types: []const TypeId,
        names: []const LocalId,
        rest: LocalId,
        ret_ty: TypeId,
        on_err: OnErr,
    ) Allocator.Error!void {
        const program_ = self.program();
        const err_ty = (try requireTry(program_, ret_ty)).err;
        // Whether each missing field parses as `Ok` of its `Try` type.
        const optional = try self.b.allocator.alloc(bool, fields.len);
        defer self.b.allocator.free(optional);
        // A defaulted field never parsed takes its default (design.md
        // "Defaulted Fields").
        for (fields, slots, slot_types, names, optional) |field_info, slot, slot_ty, name_value, *missing_ok| {
            missing_ok.* = field_info.kind == .inline_slot and try missingTryOk(program_, field_info.ty) != null;
            if (field_info.kind == .presence_slot or missing_ok.* or field_info.default.get() != null) continue;
            const present_hole = try self.branchTag(slot, slot_ty, layouts_mod.missing_label);
            const missing = try self.callFormat("missing_field", null, &.{ self.encoding, name_value });
            try self.failWith(missing.value, err_ty, on_err);
            self.b.hole = present_hole;
        }
        const values = try self.b.allocator.alloc(LocalId, fields.len);
        defer self.b.allocator.free(values);
        for (fields, slots, slot_types, optional, values) |field_info, slot, slot_ty, missing_ok, *value| {
            if (field_info.kind == .presence_slot) {
                // The slot is the field's own storage.
                value.* = slot;
                continue;
            }
            if (field_info.default.get()) |field_default| {
                const merged = try self.merge(field_info.ty);
                const missing_hole = try self.branchTag(slot, slot_ty, layouts_mod.present_label);
                try self.jump(merged.id, &.{merged.param}, &.{(try self.payload(slot, slot_ty, layouts_mod.present_label, 0)).value});
                self.b.hole = missing_hole;
                try self.jump(merged.id, &.{merged.param}, &.{try self.b.fieldDefaultValue(field_default, field_info.ty, null)});
                self.b.hole = merged.after;
                value.* = merged.param;
                continue;
            }
            if (!missing_ok) {
                value.* = (try self.payload(slot, slot_ty, layouts_mod.present_label, 0)).value;
                continue;
            }
            const merged = try self.merge(field_info.ty);
            const missing_hole = try self.branchTag(slot, slot_ty, layouts_mod.present_label);
            try self.jump(merged.id, &.{merged.param}, &.{(try self.payload(slot, slot_ty, layouts_mod.present_label, 0)).value});
            self.b.hole = missing_hole;
            const err_union = (try requireTry(program_, field_info.ty)).err;
            try self.jump(merged.id, &.{merged.param}, &.{try self.tryErr(field_info.ty, try self.tag(err_union, "Missing", &.{}))});
            self.b.hole = merged.after;
            value.* = merged.param;
        }
        try self.ret(try self.parsedOk(ret_ty, try self.b.buildStruct(value_ty, values), rest));
    }

    /// `Encoding.FieldName` of field `index` named `name_value`.
    fn fieldHandle(self: *Gen, handle_ty: TypeId, index: u32, name_value: LocalId) Allocator.Error!LocalId {
        var fields_buf: [3]types.Field = undefined;
        const fields = fields_buf[0..recordFields(self.program(), handle_ty).len];
        @memcpy(fields, recordFields(self.program(), handle_ty));
        var values: [3]LocalId = undefined;
        for (fields, &values) |field_info, *value| {
            const text = self.store().nameText(field_info.name);
            value.* = if (std.mem.eql(u8, text, "index"))
                try self.u64Value(index)
            else if (std.mem.eql(u8, text, "name"))
                name_value
            else if (std.mem.eql(u8, text, "name_len"))
                try self.lowLevelLayout(.str_count_utf8_bytes, &.{name_value}, .u64)
            else
                invariant("a field handle has an unexpected field");
        }
        return self.b.buildStruct(handle_ty, &values);
    }

    /// The function type of a union's spec: the options record of
    /// `ParseTagUnionSpec.parse` at the format method's encoding, state,
    /// and error row, to the parse result.
    fn specType(self: *Gen, method_fn: TypeId) Allocator.Error!TypeId {
        const program_ = self.program();
        const encoding_ty = fnArgs(program_, method_fn)[0];
        const state_ty = fnArgs(program_, method_fn)[2];
        const result_ty = fnRet(program_, method_fn);
        const parts = try requireTry(program_, result_ty);
        const u64_ty = try self.u64Ty();
        const step_result = try self.tryType(result_ty, state_ty, parts.err);
        const start_fn = try self.store().intern(.{ .function = .{ .args = &.{ state_ty, u64_ty }, .ret = step_result, .effectful = false } });
        const next_fn = try self.store().intern(.{ .function = .{ .args = &.{ state_ty, u64_ty, u64_ty }, .ret = step_result, .effectful = false } });
        var fields = [_]types.Field{
            .{ .name = try self.name("encoding"), .ty = encoding_ty, .kind = .inline_slot },
            .{ .name = try self.name("finish_payloads"), .ty = start_fn, .kind = .inline_slot },
            .{ .name = try self.name("missing"), .ty = parts.err, .kind = .inline_slot },
            .{ .name = try self.name("next_payload"), .ty = next_fn, .kind = .inline_slot },
            .{ .name = try self.name("start_payloads"), .ty = start_fn, .kind = .inline_slot },
            .{ .name = try self.name("state"), .ty = state_ty, .kind = .inline_slot },
            .{ .name = try self.name("tag"), .ty = try self.strTy(), .kind = .inline_slot },
        };
        std.mem.sort(types.Field, &fields, self.store(), struct {
            fn lessThan(s: *types.Store, a: types.Field, b: types.Field) bool {
                return s.nameLessThan(a.name, b.name);
            }
        }.lessThan);
        const options = try self.store().intern(.{ .record = .{ .fields = &fields, .ext = null } });
        return self.store().intern(.{ .function = .{ .args = &.{options}, .ret = result_ty, .effectful = false } });
    }

    /// A union's spec: match the tag name the format read, then parse that
    /// tag's payloads between the format's payload callbacks.
    fn lowerTagSpec(self: *Gen, union_ty: TypeId) Allocator.Error!void {
        const program_ = self.program();
        const frame = try self.beginErased();
        _ = self.bindCallbackCaptures(frame.captures);
        const worker = self.b.currentWorker().*;
        const ret_ty = worker.ret;
        const options_ty = worker.params[0];
        const options = frame.args[0];
        const tag_name = (try self.field(options, options_ty, "tag")).value;
        self.encoding = (try self.field(options, options_ty, "encoding")).value;
        const state = (try self.field(options, options_ty, "state")).value;
        const start_fn = try self.field(options, options_ty, "start_payloads");
        const next_fn = try self.field(options, options_ty, "next_payload");
        const finish_fn = try self.field(options, options_ty, "finish_payloads");
        const missing = (try self.field(options, options_ty, "missing")).value;
        const on_err: OnErr = .{ .ret = ret_ty };
        const value_ty = for (recordFields(program_, try self.b.structuralType((try requireTry(program_, ret_ty)).ok))) |field_info| {
            if (std.mem.eql(u8, self.store().nameText(field_info.name), "value")) break field_info.ty;
        } else invariant("a tag-union spec's result has no value");
        const tags = try self.b.allocator.dupe(types.Tag, unionTags(program_, union_ty));
        defer self.b.allocator.free(tags);
        for (tags) |tag_info| {
            const literal = try self.b.strLiteral(program_.store.nameText(tag_info.name));
            const miss = try self.branchIf(try self.lowLevelLayout(.str_is_eq, &.{ tag_name, literal }, .bool));
            const payload_types = try self.b.allocator.dupe(TypeId, program_.store.span(tag_info.payloads));
            defer self.b.allocator.free(payload_types);
            const count = try self.u64Value(payload_types.len);
            const started = try self.b.emitErasedCall(start_fn.value, start_fn.ty, &.{ state, count }, fnRet(program_, start_fn.ty));
            var cursor = try self.unwrap(started, fnRet(program_, start_fn.ty), on_err);
            const payloads = try self.b.allocator.alloc(LocalId, payload_types.len);
            defer self.b.allocator.free(payloads);
            for (payload_types, payloads, 0..) |payload_ty, *payload_value, index| {
                const parsed = try self.parseWith(payload_ty, cursor, ret_ty, on_err);
                payload_value.* = parsed.value;
                cursor = parsed.rest;
                if (index + 1 < payload_types.len) {
                    const separated = try self.b.emitErasedCall(next_fn.value, next_fn.ty, &.{ cursor, try self.u64Value(index + 1), count }, fnRet(program_, next_fn.ty));
                    cursor = try self.unwrap(separated, fnRet(program_, next_fn.ty), on_err);
                }
            }
            const finished_try = try self.b.emitErasedCall(finish_fn.value, finish_fn.ty, &.{ cursor, count }, fnRet(program_, finish_fn.ty));
            const rest = try self.unwrap(finished_try, fnRet(program_, finish_fn.ty), on_err);
            try self.ret(try self.parsedOk(ret_ty, try self.b.buildTag(value_ty, tag_info.name, payloads), rest));
            self.b.hole = miss;
        }
        // A tag name the union lacks.
        try self.ret(try self.tryErr(ret_ty, missing));
        try self.finishErased(frame);
    }

    // -- Field sets --

    const Bound = enum { shortest, longest };

    /// Loop over the elements of `list` (of `list_ty`): `body` emits one
    /// element's work at `index` and returns the next `acc`. Returns the
    /// final `acc`.
    fn foldList(self: *Gen, list: LocalId, list_ty: TypeId, acc_ty: TypeId, init: LocalId, context: anytype, comptime body: fn (@TypeOf(context), *Gen, LocalId, LocalId, LocalId) Allocator.Error!LocalId) Allocator.Error!LocalId {
        const b = self.b;
        const elem_ty = self.store().get(list_ty).list;
        const len = try self.lowLevelLayout(.list_len, &.{list}, .u64);
        const head = b.freshJoin();
        const index = try b.closedLocal(.u64);
        const acc = try self.local(acc_ty);
        const exit = b.freshJoin();
        const result = try self.local(acc_ty);
        const after = try self.declareJoin(exit, &.{result}, &.{});
        const head_body = try self.declareJoin(head, &.{ index, acc }, &.{});
        try self.jump(head, &.{ index, acc }, &.{ try self.u64Value(0), init });
        b.store.shapes.loop = true;
        b.hole = head_body;
        const more = try self.branchIf(try self.isEq(index, len));
        try self.jump(exit, &.{result}, &.{acc});
        b.hole = more;
        const elem = try self.local(elem_ty);
        try b.emitLowLevel(elem, .list_get_unsafe, &.{ list, index });
        const next = try body(context, self, elem, acc, index);
        try self.jump(head, &.{ index, acc }, &.{ try self.addOne(index), next });
        b.hole = after;
        return result;
    }

    fn renameFields(self: *Gen, fields: LocalId, rename: LocalId, rename_ty: TypeId, ret_ty: TypeId) Allocator.Error!LocalId {
        const Context = struct { rename: LocalId, rename_ty: TypeId, list_ty: TypeId };
        const empty = try self.local(ret_ty);
        try self.b.emitLowLevel(empty, .list_with_capacity, &.{try self.lowLevelLayout(.list_len, &.{fields}, .u64)});
        return self.foldList(fields, ret_ty, ret_ty, empty, Context{ .rename = rename, .rename_ty = rename_ty, .list_ty = ret_ty }, struct {
            fn each(ctx: Context, gen: *Gen, handle: LocalId, acc: LocalId, _: LocalId) Allocator.Error!LocalId {
                const handle_ty = gen.store().get(ctx.list_ty).list;
                const old_name = (try gen.field(handle, handle_ty, "name")).value;
                const renamed_name = try gen.b.emitErasedCall(ctx.rename, ctx.rename_ty, &.{old_name}, try gen.strTy());
                const index = (try gen.field(handle, handle_ty, "index")).value;
                const renamed_handle = try gen.fieldHandleAt(handle_ty, index, renamed_name);
                return gen.append(acc, ctx.list_ty, renamed_handle);
            }
        }.each);
    }

    /// `Encoding.FieldName` at a runtime position.
    fn fieldHandleAt(self: *Gen, handle_ty: TypeId, index: LocalId, name_value: LocalId) Allocator.Error!LocalId {
        var fields_buf: [3]types.Field = undefined;
        const fields = fields_buf[0..recordFields(self.program(), handle_ty).len];
        @memcpy(fields, recordFields(self.program(), handle_ty));
        var values: [3]LocalId = undefined;
        for (fields, &values) |field_info, *value| {
            const text = self.store().nameText(field_info.name);
            value.* = if (std.mem.eql(u8, text, "index"))
                index
            else if (std.mem.eql(u8, text, "name"))
                name_value
            else if (std.mem.eql(u8, text, "name_len"))
                try self.lowLevelLayout(.str_count_utf8_bytes, &.{name_value}, .u64)
            else
                invariant("a field handle has an unexpected field");
        }
        return self.b.buildStruct(handle_ty, &values);
    }

    /// The shortest or longest name length of a field set; 0 when empty.
    fn nameBound(self: *Gen, fields: LocalId, fields_ty: TypeId, bound: Bound) Allocator.Error!LocalId {
        const u64_ty = try self.u64Ty();
        const Context = struct { bound: Bound, fields_ty: TypeId };
        // The accumulator is the bound so far. The first field's length
        // starts it, so an empty set keeps the initial 0.
        return self.foldList(fields, fields_ty, u64_ty, try self.u64Value(0), Context{ .bound = bound, .fields_ty = fields_ty }, struct {
            fn each(ctx: Context, gen: *Gen, handle: LocalId, acc: LocalId, index: LocalId) Allocator.Error!LocalId {
                const handle_ty = gen.store().get(ctx.fields_ty).list;
                const len = (try gen.field(handle, handle_ty, "name_len")).value;
                const merged = try gen.merge(try gen.u64Ty());
                const first = try gen.isEq(index, try gen.u64Value(0));
                const later = try gen.branchIf(first);
                try gen.jump(merged.id, &.{merged.param}, &.{len});
                gen.b.hole = later;
                const replaces = try gen.lowLevelLayout(switch (ctx.bound) {
                    .shortest => .num_is_lt,
                    .longest => .num_is_gt,
                }, &.{ len, acc }, .bool);
                const keep = try gen.branchIf(replaces);
                try gen.jump(merged.id, &.{merged.param}, &.{len});
                gen.b.hole = keep;
                try gen.jump(merged.id, &.{merged.param}, &.{acc});
                gen.b.hole = merged.after;
                return merged.param;
            }
        }.each);
    }

    /// The iterator over a field set's handles from `position`: all of them
    /// (with a known length), or those whose name has `size` bytes.
    fn fieldNamesIter(self: *Gen, fields: LocalId, size: ?LocalId, iter_ty: TypeId) Allocator.Error!LocalId {
        return self.iterFrom(fields, try self.u64Value(0), size orelse try self.u64Value(0), size != null, iter_ty);
    }

    fn iterFrom(self: *Gen, fields: LocalId, position: LocalId, size: LocalId, filtered: bool, iter_ty: TypeId) Allocator.Error!LocalId {
        const program_ = self.program();
        const backing = try program_.converter().backing(iter_ty);
        const iter_fields = try self.b.allocator.dupe(types.Field, recordFields(program_, backing));
        defer self.b.allocator.free(iter_fields);
        var step_fn: TypeId = undefined;
        var len_ty: TypeId = undefined;
        for (iter_fields) |field_info| {
            if (std.mem.eql(u8, self.store().nameText(field_info.name), "step")) step_fn = field_info.ty else len_ty = field_info.ty;
        }
        const fields_ty = try self.fieldsTypeOf(iter_ty);
        const u64_ty = try self.u64Ty();
        const worker = try pieceWorker(program_, self.b.module, .{ .family = .none, .kind = .field_names_step, .a = @backingInt(iter_ty), .b = @intFromBool(filtered) }, &.{}, fnRet(program_, step_fn), &.{ fields_ty, u64_ty, u64_ty }, true);
        const step = try self.b.packClosure(worker, &.{ fields, position, size }, &.{ fields_ty, u64_ty, u64_ty }, &.{});
        // `len_if_known : Try(U64, [Unknown])`.
        const len = if (filtered) blk: {
            const parts = (try tryParts(program_, len_ty)) orelse invariant("an iterator's len_if_known is not a Try");
            break :blk try self.tryErr(len_ty, try self.tag(parts.err, "Unknown", &.{}));
        } else try self.tryOk(len_ty, try self.lowLevelLayout(.num_int_sub_wrap, &.{ try self.lowLevelLayout(.list_len, &.{fields}, .u64), position }, .u64));
        var values: [2]LocalId = undefined;
        for (iter_fields, &values) |field_info, *value| {
            value.* = if (std.mem.eql(u8, self.store().nameText(field_info.name), "step")) step else len;
        }
        return self.b.buildStruct(iter_ty, &values);
    }

    /// The field set an iterator of field handles iterates.
    fn fieldsTypeOf(self: *Gen, iter_ty: TypeId) Allocator.Error!TypeId {
        const args = switch (self.store().get(iter_ty)) {
            .nominal => |nominal| self.store().nominalArgs(nominal),
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => invariant("a field set iterator is not an Iter"),
        };
        return self.store().intern(.{ .list = args[0] });
    }

    fn lowerFieldNamesStep(self: *Gen, iter_ty: TypeId) Allocator.Error!void {
        const filtered = self.b.program.codec.pieces.items[self.piece.get().?].b != 0;
        const frame = try self.beginErased();
        const worker = self.b.currentWorker().*;
        const fields = frame.captures[0];
        const position = frame.captures[1];
        const size = frame.captures[2];
        const step_ty = worker.ret;
        const fields_ty = worker.capture_types[0];
        const handle_ty = self.store().get(fields_ty).list;
        const b = self.b;
        const len = try self.lowLevelLayout(.list_len, &.{fields}, .u64);
        const head = b.freshJoin();
        const index = try b.closedLocal(.u64);
        const head_body = try self.declareJoin(head, &.{index}, &.{});
        try self.jump(head, &.{index}, &.{position});
        b.store.shapes.loop = true;
        b.hole = head_body;
        const more = try self.branchIf(try self.isEq(index, len));
        try self.ret(try self.tag(step_ty, "Done", &.{}));
        b.hole = more;
        const handle = try self.local(handle_ty);
        try b.emitLowLevel(handle, .list_get_unsafe, &.{ fields, index });
        if (filtered) {
            const name_len = (try self.field(handle, handle_ty, "name_len")).value;
            const matches = try self.branchIf(try self.lowLevelLayout(.bool_not, &.{try self.isEq(name_len, size)}, .bool));
            try self.jump(head, &.{index}, &.{try self.addOne(index)});
            b.hole = matches;
        }
        const rest = try self.iterFrom(fields, try self.addOne(index), size, filtered, iter_ty);
        const one = tagByText(self.program(), try b.structuralType(step_ty), "One") orelse invariant("an iterator step has no One tag");
        const one_ty = self.store().span(one.payloads)[0];
        var values: [2]LocalId = undefined;
        for (recordFields(self.program(), one_ty), &values) |field_info, *value| {
            value.* = if (std.mem.eql(u8, self.store().nameText(field_info.name), "item")) handle else rest;
        }
        try self.ret(try self.tag(step_ty, "One", &.{try b.buildStruct(one_ty, &values)}));
        try self.finishErased(frame);
    }
};

fn unionTags(program: *Program, ty: TypeId) []const types.Tag {
    return switch (program.store.get(ty)) {
        .tag_union => |tag_union| program.store.tagSpan(tag_union.tags),
        .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a generated codec expected a tag union"),
    };
}

/// Whether `ty` is the closed empty tag union, which no value inhabits.
fn isEmptyUnion(program: *Program, ty: TypeId) bool {
    return switch (program.store.get(ty)) {
        .tag_union => |tag_union| tag_union.ext == null and tag_union.tags.len == 0,
        .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => false,
    };
}

/// Whether a tag has a payload no value inhabits: the empty tag union.
fn tagUninhabited(program: *Program, tag_info: types.Tag) Allocator.Error!bool {
    for (program.store.span(tag_info.payloads)) |payload_ty| {
        if (isEmptyUnion(program, payload_ty)) return true;
    }
    return false;
}
