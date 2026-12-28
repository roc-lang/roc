//! Exact identities for generated codec proof graphs. Source contracts remain
//! intact for lowering; only equivalent contracts share specialization identity.

const std = @import("std");
const builtin = @import("builtin");
const checked = @import("checked_artifact.zig");
const dispatch = @import("static_dispatch_registry.zig");
const Allocator = std.mem.Allocator;
const TypeId = checked.CheckedTypeId;
const CodecId = dispatch.GeneratedCodecDerivationId;
const Span = @import("artifact_serialize.zig").Span;
const canonical = @import("canonical_names.zig");
const TypeDigestHasher = @import("base").TypeDigestHasher;
const type_roles = .{ "source_constructor_ty", "source_runtime_ty", "source_shape_ty", "source_body_shape_ty", "source_encoding_ty", "source_state_ty", "source_error_ty", "constructor_ty", "runtime_ty", "shape_ty", "body_shape_ty", "encoding_ty", "state_ty", "error_ty" };

/// Give equivalent completed contracts one identity: the first of them in table
/// order. Type and call keys select candidates; comparison of the proof graph
/// is the equality authority. A nested contract outside a contract's own
/// component is interned before it and reached through its identity, and a type
/// is reached through its encoding in `keys`, so a comparison never walks a
/// nested chain of contracts or types again. `keys` records exact variable
/// facts (`CheckedTypeKeys.initExact`).
pub fn intern(allocator: Allocator, keys: *checked.CheckedTypeKeys, components: *const Components, table: *dispatch.StaticDispatchPlanTable) Allocator.Error!void {
    var comparer = Comparer{ .allocator = allocator, .types = .{ .exact = keys }, .table = table };
    defer comparer.deinit();
    try internWith(&comparer, keys, components, table);
}

fn internWith(comparer: *Comparer, keys: *checked.CheckedTypeKeys, components: *const Components, table: *dispatch.StaticDispatchPlanTable) Allocator.Error!void {
    const allocator = comparer.allocator;
    const derivations = table.generated_codec_derivations.items();
    const types = keys.store.view();
    var buckets = std.AutoHashMap(u64, u32).init(allocator);
    defer buckets.deinit();
    const next = try allocator.alloc(?u32, derivations.len);
    defer allocator.free(next);
    var interned = try std.DynamicBitSetUnmanaged.initEmpty(allocator, derivations.len);
    defer interned.deinit(allocator);
    comparer.interned = &interned;
    defer comparer.interned = null;
    for (components.order) |raw| {
        if (interned.isSet(raw)) continue;
        const derivation = &derivations[raw];
        // Bucket selector only: the derivation's own types and method names
        // are package-controlled, but a Wyhash collision just adds a chain
        // step, because a candidate is accepted solely by `comparer.equal`.
        var hash = std.hash.Wyhash.init(@backingInt(derivation.kind));
        inline for (type_roles) |role| hash.update(&(try types.rootKey(@field(derivation, role))).bytes);
        hash.update(std.mem.asBytes(&derivation.calls.len));
        for (derivation.callsSlice(table)) |call| {
            std.hash.autoHash(&hash, call.method);
            std.hash.autoHash(&hash, call.method_role);
            std.hash.autoHash(&hash, std.meta.activeTag(call.resolution));
            hash.update(&(try types.rootKey(call.dispatcher_ty)).bytes);
            hash.update(&(try types.rootKey(call.callable_ty)).bytes);
            std.hash.autoHash(&hash, call.subject_ty != .none);
            if (call.subject_ty.get()) |subject| hash.update(&(try types.rootKey(subject)).bytes);
        }
        const key = hash.final();
        var candidate = buckets.get(key);
        while (candidate) |previous| {
            if (try comparer.equal(raw, previous)) break;
            candidate = next[previous];
        }
        if (candidate == null) {
            next[raw] = buckets.get(key);
            try buckets.put(key, raw);
            derivation.identity = @fromBackingInt(raw);
            interned.set(raw);
            continue;
        }
        // Finding two contracts equal found each pair of contracts on the way
        // equal too, so a component's contracts are all interned at once.
        var pairs = comparer.seen.keyIterator();
        while (pairs.next()) |pair| {
            if (pair.kind != .codec or interned.isSet(pair.left) or !interned.isSet(pair.right)) continue;
            derivations[pair.left].identity = derivations[pair.right].identity;
            interned.set(pair.left);
        }
    }

    // `next` serves as each class's first member from here on.
    @memset(next, null);
    for (derivations, 0..) |*derivation, index| {
        const first = &next[@backingInt(derivation.identity)];
        if (first.* == null) first.* = @intCast(index);
        derivation.identity = @fromBackingInt(first.*.?);
    }
}

/// Give each contract the content digest of its proof graph. Contracts that
/// `intern` placed in one class share the digest of the class's first member.
/// `owner` is the artifact recording the table, and `keys` the ones `intern`
/// compared with. Must run after `intern`.
pub fn digestContents(
    allocator: Allocator,
    owner: checked.ModuleId,
    keys: *checked.CheckedTypeKeys,
    names: *const canonical.CanonicalNameStore,
    components: *const Components,
    table: *dispatch.StaticDispatchPlanTable,
) Allocator.Error!void {
    const derivations = table.generated_codec_derivations.items();
    const own = try allocator.alloc(dispatch.GeneratedCodecContentDigest, derivations.len);
    defer allocator.free(own);
    var digester = ContentDigester{
        .allocator = allocator,
        .owner = owner,
        .names = names,
        .table = table,
        .keys = keys,
        .own = own,
        .component = components.component,
    };
    defer digester.deinit();
    // Every contract a component reaches outside itself is digested first.
    for (components.order) |codec| own[codec] = try digester.digest(codec);
    for (derivations) |*derivation| derivation.content = own[@backingInt(derivation.identity)];
}

/// No component or visit index assigned yet. Both are issued from one, so
/// their tables start cleared to zero.
const unassigned: u32 = 0;

/// The contracts of a table by strongly connected component of the graph of
/// which contract names which.
pub const Components = struct {
    /// Each contract's component.
    component: []u32,
    /// Every contract, component by component, each component after the ones
    /// its contracts reach.
    order: []u32,

    /// The table's codec calls are all resolved.
    pub fn init(allocator: Allocator, table: *const dispatch.StaticDispatchPlanTable) Allocator.Error!Components {
        const count = table.generated_codec_derivations.items().len;
        const component = try allocator.alloc(u32, count);
        errdefer allocator.free(component);
        @memset(component, unassigned);
        const order = try allocator.alloc(u32, count);
        errdefer allocator.free(order);
        const visit_index = try allocator.alloc(u32, count);
        defer allocator.free(visit_index);
        @memset(visit_index, unassigned);
        const low_link = try allocator.alloc(u32, count);
        defer allocator.free(low_link);
        var walk = ComponentWalk{ .allocator = allocator, .table = table, .component = component, .visit_index = visit_index, .low_link = low_link };
        defer walk.deinit();
        try walk.run(order);
        return .{ .component = component, .order = order };
    }

    pub fn deinit(self: *Components, allocator: Allocator) void {
        allocator.free(self.component);
        allocator.free(self.order);
        self.* = undefined;
    }
};

/// Finds `Components` by Tarjan's algorithm.
const ComponentWalk = struct {
    allocator: Allocator,
    table: *const dispatch.StaticDispatchPlanTable,
    component: []u32,
    visit_index: []u32,
    low_link: []u32,
    /// The contracts each visited contract names, as ranges of `nested`.
    nested: std.ArrayList(u32) = .empty,
    nested_seen: std.AutoHashMapUnmanaged(u32, void) = .empty,
    evidence_seen: std.AutoHashMapUnmanaged(u32, void) = .empty,
    tasks: std.ArrayList(Task) = .empty,
    component_stack: std.ArrayList(u32) = .empty,
    frames: std.ArrayList(Frame) = .empty,

    const Task = union(enum) { evidence: u32, refs: Span };

    /// A contract whose successors `nested[next..end]` are being visited.
    const Frame = struct { codec: u32, next: usize, end: usize };

    fn deinit(self: *ComponentWalk) void {
        self.nested.deinit(self.allocator);
        self.nested_seen.deinit(self.allocator);
        self.evidence_seen.deinit(self.allocator);
        self.tasks.deinit(self.allocator);
        self.component_stack.deinit(self.allocator);
        self.frames.deinit(self.allocator);
    }

    fn run(self: *ComponentWalk, order: []u32) Allocator.Error!void {
        var ordered: usize = 0;
        var next_index: u32 = 1;
        var next_component: u32 = 1;
        for (0..order.len) |start| {
            if (self.visit_index[start] != unassigned) continue;
            try self.enterFrame(@intCast(start), &next_index);
            while (self.frames.items.len > 0) {
                const frame = &self.frames.items[self.frames.items.len - 1];
                const codec = frame.codec;
                if (frame.next < frame.end) {
                    const nested = self.nested.items[frame.next];
                    frame.next += 1;
                    if (self.visit_index[nested] == unassigned) {
                        try self.enterFrame(nested, &next_index);
                    } else if (self.component[nested] == unassigned) {
                        self.low_link[codec] = @min(self.low_link[codec], self.visit_index[nested]);
                    }
                    continue;
                }
                self.frames.items.len -= 1;
                if (self.frames.items.len > 0) {
                    const parent = self.frames.items[self.frames.items.len - 1].codec;
                    self.low_link[parent] = @min(self.low_link[parent], self.low_link[codec]);
                }
                if (self.low_link[codec] != self.visit_index[codec]) continue;
                while (true) {
                    const member = self.component_stack.pop().?;
                    self.component[member] = next_component;
                    order[ordered] = member;
                    ordered += 1;
                    if (member == codec) break;
                }
                next_component += 1;
            }
        }
        std.debug.assert(ordered == order.len);
    }

    fn enterFrame(self: *ComponentWalk, codec: u32, next_index: *u32) Allocator.Error!void {
        self.visit_index[codec] = next_index.*;
        self.low_link[codec] = next_index.*;
        next_index.* += 1;
        try self.component_stack.append(self.allocator, codec);
        const start = self.nested.items.len;
        try self.appendNestedCodecs(codec);
        try self.frames.append(self.allocator, .{ .codec = codec, .next = start, .end = self.nested.items.len });
    }

    /// Append the contracts `codec`'s proof graph reaches without passing
    /// through another contract: the `.codec` children that
    /// `ContentDigester.writeCodec`, `writeEvidence`, and `writeRefs` queue
    /// below it.
    fn appendNestedCodecs(self: *ComponentWalk, codec: u32) Allocator.Error!void {
        self.nested_seen.clearRetainingCapacity();
        self.evidence_seen.clearRetainingCapacity();
        self.tasks.clearRetainingCapacity();
        for (self.table.generated_codec_derivations.items()[codec].callsSlice(self.table)) |call| switch (call.resolution) {
            .pending => unreachable, // every codec call is resolved before contracts are identified
            .checked_error => {},
            .callable => |node| try self.tasks.append(self.allocator, .{ .evidence = @backingInt(node) }),
            .structural => |nested| try self.appendNestedCodec(@backingInt(nested)),
            .forwarded => {},
        };
        while (self.tasks.pop()) |task| switch (task) {
            .evidence => |id| {
                if ((try self.evidence_seen.getOrPut(self.allocator, id)).found_existing) continue;
                const node = self.table.evidenceNode(@fromBackingInt(id));
                if (node.generated_codec_derivation.get()) |nested| try self.appendNestedCodec(@backingInt(nested));
                switch (node.nested) {
                    .from_callable => {},
                    .recursive => |repeated| try self.tasks.append(self.allocator, .{ .evidence = @backingInt(repeated) }),
                    .resolved, .through_alias => |span| try self.tasks.append(self.allocator, .{ .refs = span }),
                }
            },
            .refs => |span| for (self.table.evidence_refs.items()[span.start..][0..span.len]) |ref| {
                switch (ref.resolution) {
                    .direct => |node| try self.tasks.append(self.allocator, .{ .evidence = @backingInt(node) }),
                    .structural => |structural| if (structural.generated_codec_derivation) |nested| try self.appendNestedCodec(@backingInt(nested)),
                    .constraint, .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
                }
                try self.tasks.append(self.allocator, .{ .refs = ref.callable_contracts });
            },
        };
    }

    fn appendNestedCodec(self: *ComponentWalk, codec: u32) Allocator.Error!void {
        if ((try self.nested_seen.getOrPut(self.allocator, codec)).found_existing) return;
        try self.nested.append(self.allocator, codec);
    }
};

/// A depth-first canonical encoding of one contract's proof graph. Contracts
/// and evidence nodes are numbered by first visit, so shared and recursive
/// references encode as back-references. A nested contract outside the
/// contract's own strongly connected component encodes as its own digest,
/// computed first, so a chain of nested contracts is encoded once per
/// contract rather than once per contract above it. A type encodes as the key
/// writer encodes a reference to it after the types before it, its key plus
/// where its variables were defined, so variables shared between roots stay
/// shared. Methods encode by
/// name and targets by their owning artifacts; no module-local id is written.
const ContentDigester = struct {
    allocator: Allocator,
    owner: checked.ModuleId,
    names: *const canonical.CanonicalNameStore,
    table: *const dispatch.StaticDispatchPlanTable,
    keys: *checked.CheckedTypeKeys,
    /// Each contract's digest as the root of its own encoding.
    own: []dispatch.GeneratedCodecContentDigest,
    /// See `Components.component`.
    component: []const u32,
    hasher: TypeDigestHasher = undefined,
    /// The component of the contract being digested.
    root_component: u32 = unassigned,
    codec_ordinals: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    evidence_ordinals: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    /// The variables of the types written so far.
    variables: checked.CheckedTypeKeys.WalkState = .{},
    tasks: std.ArrayList(Task) = .empty,
    children: std.ArrayList(Task) = .empty,

    const Task = union(enum) { codec: u32, evidence: u32, refs: Span };

    fn deinit(self: *ContentDigester) void {
        self.codec_ordinals.deinit(self.allocator);
        self.evidence_ordinals.deinit(self.allocator);
        self.tasks.deinit(self.allocator);
        self.children.deinit(self.allocator);
    }

    fn digest(self: *ContentDigester, root: u32) Allocator.Error!dispatch.GeneratedCodecContentDigest {
        self.hasher = TypeDigestHasher.init();
        self.hasher.update("roc.generated_codec.content.v4");
        self.codec_ordinals.clearRetainingCapacity();
        self.evidence_ordinals.clearRetainingCapacity();
        self.variables = .{};
        self.root_component = self.component[root];
        self.tasks.clearRetainingCapacity();
        try self.tasks.append(self.allocator, .{ .codec = root });
        while (self.tasks.pop()) |task| {
            self.children.clearRetainingCapacity();
            switch (task) {
                .codec => |id| if (self.component[id] == self.root_component) {
                    try self.writeCodec(id);
                } else {
                    self.writeU8(2);
                    self.hasher.update(&self.own[id].bytes);
                },
                .evidence => |id| try self.writeEvidence(id),
                .refs => |span| try self.writeRefs(span),
            }
            // Children run in the order they were written, after this node.
            var index = self.children.items.len;
            while (index > 0) {
                index -= 1;
                try self.tasks.append(self.allocator, self.children.items[index]);
            }
        }
        return .{ .bytes = self.hasher.finalResult() };
    }

    /// Writes a back-reference and returns false when `id` was already
    /// visited; otherwise numbers it and returns true.
    fn firstVisit(self: *ContentDigester, ordinals: *std.AutoHashMapUnmanaged(u32, u32), id: u32) Allocator.Error!bool {
        const entry = try ordinals.getOrPut(self.allocator, id);
        if (entry.found_existing) {
            self.writeU8(0);
            self.writeU32(entry.value_ptr.*);
            return false;
        }
        entry.value_ptr.* = ordinals.count() - 1;
        self.writeU8(1);
        return true;
    }

    fn writeCodec(self: *ContentDigester, id: u32) Allocator.Error!void {
        if (!try self.firstVisit(&self.codec_ordinals, id)) return;
        const derivation = self.table.generated_codec_derivations.items()[id];
        self.writeU8(@backingInt(derivation.kind));
        inline for (type_roles) |role| try self.writeType(@field(derivation, role));
        const calls = derivation.callsSlice(self.table);
        self.writeU32(@intCast(calls.len));
        for (calls) |call| {
            self.writeText(self.names.methodNameText(call.method));
            self.writeU32(call.method_role);
            self.writeU32(@backingInt(call.dict_key_route));
            try self.writeType(call.dispatcher_ty);
            try self.writeType(call.callable_ty);
            try self.writeOptionalType(call.subject_ty.get());
            self.writeU8(@backingInt(std.meta.activeTag(call.resolution)));
            switch (call.resolution) {
                .pending => unreachable, // EvidencePass.linkGeneratedCodecCalls resolves every call before codec identities are computed
                .checked_error => {},
                .callable => |node| try self.children.append(self.allocator, .{ .evidence = @backingInt(node) }),
                .structural => |nested| try self.children.append(self.allocator, .{ .codec = @backingInt(nested) }),
                .forwarded => |ref_index| try self.children.append(self.allocator, .{ .refs = .{ .start = ref_index, .len = 1 } }),
            }
        }
    }

    fn writeEvidence(self: *ContentDigester, id: u32) Allocator.Error!void {
        if (!try self.firstVisit(&self.evidence_ordinals, id)) return;
        const node = self.table.evidenceNode(@fromBackingInt(id));
        self.writeTarget(node.target);
        try self.writeOptionalType(node.dispatcher_ty.get());
        self.writeU8(@backingInt(std.meta.activeTag(node.instantiation)));
        switch (node.instantiation) {
            .monomorphic => {},
            .callable, .alias, .derived_from_callable => |ty| try self.writeType(ty),
        }
        const subst = self.table.site_substitutions.items()[node.subst.start..][0..node.subst.len];
        self.writeU32(@intCast(subst.len));
        for (subst) |ty| try self.writeType(ty);
        self.writeU8(@intFromBool(node.generated_codec_derivation != .none));
        if (node.generated_codec_derivation.get()) |nested| try self.children.append(self.allocator, .{ .codec = @backingInt(nested) });
        self.writeU8(@backingInt(std.meta.activeTag(node.nested)));
        switch (node.nested) {
            .from_callable => {},
            .recursive => |repeated| try self.children.append(self.allocator, .{ .evidence = @backingInt(repeated) }),
            .resolved, .through_alias => |span| try self.children.append(self.allocator, .{ .refs = span }),
        }
    }

    /// A target is named by what identifies it in every artifact. Its
    /// `def_idx` indexes the module that registered it, and its `callable_ty`
    /// is its own declared type in the target module's store, so neither is
    /// written. A procedure is named by its owning artifact's refs, a local
    /// procedure by its lexical site in its declaring artifact and by the
    /// recording artifact, whose uses build its function value, and a
    /// structural target by its kind, which with the edge's dispatcher fixes
    /// its implementation.
    fn writeTarget(self: *ContentDigester, target: dispatch.MethodTarget) void {
        self.writeU8(@backingInt(std.meta.activeTag(target.kind)));
        switch (target.kind) {
            .procedure => |procedure| {
                self.hasher.update(&procedure.proc.artifact.bytes);
                self.writeU32(@backingInt(procedure.proc.proc_base));
                self.hasher.update(&procedure.template.artifact.bytes);
                self.writeU32(@backingInt(procedure.template.proc_base));
                self.writeU32(@backingInt(procedure.template.template));
            },
            .local_proc => |local| {
                self.hasher.update(&self.owner.bytes);
                self.hasher.update(&local.module.bytes);
                self.writeU32(@backingInt(local.binder));
                self.writeU32(@backingInt(local.expr));
                self.writeU32(@backingInt(local.context_anchor));
                self.writeU8(@intFromBool(local.dispatch_scope != null));
                if (local.dispatch_scope) |scope| self.writeU32(@backingInt(scope));
            },
            .callable_binding => |binding| {
                self.hasher.update(&binding.module.bytes);
                self.writeU32(@backingInt(binding.template));
            },
            .structural => |kind| self.writeU8(@backingInt(kind)),
        }
        self.writeU8(@intFromBool(target.alias != null));
        if (target.alias) |alias| {
            self.hasher.update(&alias.module.bytes);
            switch (alias.binding) {
                .top_level => |pattern| {
                    self.writeU8(0);
                    self.writeU32(@backingInt(pattern));
                },
                .local => |local| {
                    self.writeU8(1);
                    self.writeU32(@backingInt(local.lookup));
                },
            }
        }
    }

    fn writeRefs(self: *ContentDigester, span: Span) Allocator.Error!void {
        const refs = self.table.evidence_refs.items()[span.start..][0..span.len];
        self.writeU32(@intCast(refs.len));
        for (refs) |ref| {
            try self.writeType(ref.dispatcher_ty);
            self.writeU8(@backingInt(std.meta.activeTag(ref.resolution)));
            switch (ref.resolution) {
                .direct => |node| try self.children.append(self.allocator, .{ .evidence = @backingInt(node) }),
                .constraint => |constraint| {
                    self.writeOptionalU32(constraint.scheme_param);
                    self.writeU32(constraint.index.depth);
                    self.writeU32(constraint.index.index);
                    self.writeU8(@intFromBool(constraint.independent_callable));
                    self.writeU8(@intFromBool(constraint.reuse_slot_nested_evidence));
                    self.writeOptionalU32(constraint.callable_contract);
                },
                .structural => |structural| {
                    self.writeU8(@backingInt(std.meta.activeTag(structural.derivation)));
                    switch (structural.derivation) {
                        .map, .map_effectful => |plan| {
                            self.writeU32(@backingInt(plan.tag));
                            self.writeU32(plan.payload_index);
                        },
                        .equality, .hash, .parser, .encoder => {},
                    }
                    try self.writeType(structural.dispatcher_ty);
                    try self.writeType(structural.callable_ty);
                    self.writeU8(@intFromBool(structural.generated_codec_derivation != null));
                    if (structural.generated_codec_derivation) |nested| try self.children.append(self.allocator, .{ .codec = @backingInt(nested) });
                },
                .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
            }
            try self.children.append(self.allocator, .{ .refs = ref.callable_contracts });
        }
    }

    fn writeType(self: *ContentDigester, ty: TypeId) Allocator.Error!void {
        self.hasher.update(try self.keys.reference(&self.variables, ty));
    }

    fn writeOptionalType(self: *ContentDigester, ty: ?TypeId) Allocator.Error!void {
        self.writeU8(@intFromBool(ty != null));
        if (ty) |present| try self.writeType(present);
    }

    fn writeText(self: *ContentDigester, text: []const u8) void {
        self.writeU32(@intCast(text.len));
        self.hasher.update(text);
    }

    fn writeOptionalU32(self: *ContentDigester, value: ?u32) void {
        self.writeU8(@intFromBool(value != null));
        if (value) |present| self.writeU32(present);
    }

    fn writeU32(self: *ContentDigester, value: u32) void {
        var bytes: [4]u8 = undefined;
        std.mem.writeInt(u32, &bytes, value, .little);
        self.hasher.update(&bytes);
    }

    fn writeU8(self: *ContentDigester, value: u8) void {
        self.hasher.update(&.{value});
    }
};

/// Whether two calls of one generated codec body select the same method with
/// the same proof: equal checked types modulo transparent aliases and fresh
/// variable names, and equivalent resolution graphs. Repeated occurrences of a
/// subject each record their own edge, whose evidence nodes are distinct
/// allocations with the same content.
pub fn callsEquivalent(
    allocator: Allocator,
    types: *const checked.CheckedTypeStoreView,
    table: *const dispatch.StaticDispatchPlanTable,
    left: dispatch.GeneratedCodecCall,
    right: dispatch.GeneratedCodecCall,
) Allocator.Error!bool {
    var comparer = Comparer{ .allocator = allocator, .types = .{ .alias_transparent = types }, .table = table };
    defer comparer.deinit();
    if (left.method != right.method or
        left.dict_key_route != right.dict_key_route or
        std.meta.activeTag(left.resolution) != std.meta.activeTag(right.resolution)) return false;
    try comparer.typesPair(left.dispatcher_ty, right.dispatcher_ty);
    try comparer.typesPair(left.callable_ty, right.callable_ty);
    if (!try comparer.optionalTypes(left.subject_ty.get(), right.subject_ty.get())) return false;
    switch (left.resolution) {
        .pending => unreachable, // EvidencePass.linkGeneratedCodecCalls resolves every call before calls are compared
        .checked_error => {},
        .callable => |id| try comparer.work.append(allocator, .{ .kind = .evidence, .left = @backingInt(id), .right = @backingInt(right.resolution.callable) }),
        .structural => |id| if (!try comparer.codecs(id, right.resolution.structural)) return false,
        .forwarded => |index| if (!comparer.forwardedEql(index, right.resolution.forwarded)) return false,
    }
    return try comparer.run();
}

const Pair = struct { kind: enum { codec, evidence }, left: u32, right: u32 };
const Comparer = struct {
    allocator: Allocator,
    /// Specialization identity is exact; agreement between repeated
    /// occurrences of one role is modulo transparent aliases, like the role.
    types: union(enum) {
        exact: *checked.CheckedTypeKeys,
        alias_transparent: *const checked.CheckedTypeStoreView,
    },
    table: *const dispatch.StaticDispatchPlanTable,
    /// While interning, the contracts that already hold their identity. Two of
    /// them are equal exactly when their identities are.
    interned: ?*const std.DynamicBitSetUnmanaged = null,
    work: std.ArrayList(Pair) = .empty,
    seen: std.AutoHashMapUnmanaged(Pair, void) = .empty,
    left_types: std.ArrayList(TypeId) = .empty,
    right_types: std.ArrayList(TypeId) = .empty,
    /// How many pairs of contracts every comparison looked at, in tests.
    compared: if (builtin.is_test) u64 else void = if (builtin.is_test) 0 else {},

    fn deinit(self: *Comparer) void {
        self.work.deinit(self.allocator);
        self.seen.deinit(self.allocator);
        self.left_types.deinit(self.allocator);
        self.right_types.deinit(self.allocator);
    }

    fn typesPair(self: *Comparer, left: TypeId, right: TypeId) Allocator.Error!void {
        try self.left_types.append(self.allocator, left);
        try self.right_types.append(self.allocator, right);
    }

    fn optionalTypes(self: *Comparer, left: ?TypeId, right: ?TypeId) Allocator.Error!bool {
        if ((left == null) != (right == null)) return false;
        if (left) |ty| try self.typesPair(ty, right.?);
        return true;
    }

    fn codecs(self: *Comparer, left: ?CodecId, right: ?CodecId) Allocator.Error!bool {
        if ((left == null) != (right == null)) return false;
        const left_id = left orelse return true;
        const right_index = @backingInt(right.?);
        const left_index = @backingInt(left_id);
        if (self.interned) |interned| if (interned.isSet(left_index) and interned.isSet(right_index)) {
            const derivations = self.table.generated_codec_derivations.items();
            return derivations[left_index].identity == derivations[right_index].identity;
        };
        try self.work.append(self.allocator, .{ .kind = .codec, .left = left_index, .right = right_index });
        return true;
    }

    /// Compare two evidence reference spans, and the callable contracts
    /// they carry, from an explicit work list.
    fn refs(self: *Comparer, root_left: Span, root_right: Span) Allocator.Error!bool {
        var pending: std.ArrayList([2]Span) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, .{ root_left, root_right });
        while (pending.pop()) |pair| {
            if (!try self.refsSpan(pair[0], pair[1], &pending)) return false;
        }
        return true;
    }

    /// Compare one pair of evidence reference spans; the callable contracts
    /// each reference carries are queued.
    fn refsSpan(self: *Comparer, left: Span, right: Span, pending: *std.ArrayList([2]Span)) Allocator.Error!bool {
        if (left.len != right.len) return false;
        const left_refs = self.table.evidence_refs.items()[left.start..][0..left.len];
        const right_refs = self.table.evidence_refs.items()[right.start..][0..right.len];
        for (left_refs, right_refs) |a, b| {
            try pending.append(self.allocator, .{ a.callable_contracts, b.callable_contracts });
            if (std.meta.activeTag(a.resolution) != std.meta.activeTag(b.resolution)) return false;
            try self.typesPair(a.dispatcher_ty, b.dispatcher_ty);
            switch (a.resolution) {
                .direct => |id| try self.work.append(self.allocator, .{ .kind = .evidence, .left = @backingInt(id), .right = @backingInt(b.resolution.direct) }),
                .constraint => |ref| if (!std.meta.eql(ref, b.resolution.constraint)) return false,
                .structural => |value| {
                    const other = b.resolution.structural;
                    if (!std.meta.eql(value.derivation, other.derivation)) return false;
                    try self.typesPair(value.dispatcher_ty, other.dispatcher_ty);
                    try self.typesPair(value.callable_ty, other.callable_ty);
                    if (!try self.codecs(value.generated_codec_derivation, other.generated_codec_derivation)) return false;
                },
                .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
            }
        }
        return true;
    }

    fn reset(self: *Comparer) void {
        self.work.clearRetainingCapacity();
        self.seen.clearRetainingCapacity();
        self.left_types.clearRetainingCapacity();
        self.right_types.clearRetainingCapacity();
    }

    /// Two forwarded calls are equal when they name the same enclosing
    /// evidence parameter the same way.
    fn forwardedEql(self: *const Comparer, left: u32, right: u32) bool {
        return std.meta.eql(
            self.table.evidence_refs.items()[left].resolution.constraint,
            self.table.evidence_refs.items()[right].resolution.constraint,
        );
    }

    fn equal(self: *Comparer, left: u32, right: u32) Allocator.Error!bool {
        self.reset();
        try self.work.append(self.allocator, .{ .kind = .codec, .left = left, .right = right });
        return try self.run();
    }

    fn run(self: *Comparer) Allocator.Error!bool {
        while (self.work.pop()) |pair| {
            const visited = try self.seen.getOrPut(self.allocator, pair);
            if (visited.found_existing) continue;
            switch (pair.kind) {
                .codec => {
                    if (builtin.is_test) self.compared += 1;
                    const a = self.table.generated_codec_derivations.items()[pair.left];
                    const b = self.table.generated_codec_derivations.items()[pair.right];
                    if (a.kind != b.kind or a.calls.len != b.calls.len) return false;
                    inline for (type_roles) |field| {
                        try self.typesPair(@field(a, field), @field(b, field));
                    }
                    for (a.callsSlice(self.table), b.callsSlice(self.table)) |ac, bc| {
                        if (ac.method != bc.method or
                            ac.method_role != bc.method_role or
                            ac.dict_key_route != bc.dict_key_route or
                            std.meta.activeTag(ac.resolution) != std.meta.activeTag(bc.resolution)) return false;
                        try self.typesPair(ac.dispatcher_ty, bc.dispatcher_ty);
                        try self.typesPair(ac.callable_ty, bc.callable_ty);
                        if (!try self.optionalTypes(ac.subject_ty.get(), bc.subject_ty.get())) return false;
                        switch (ac.resolution) {
                            .pending => unreachable, // EvidencePass.linkGeneratedCodecCalls resolves every call before codec identities are computed
                            .checked_error => {},
                            .callable => |id| try self.work.append(self.allocator, .{ .kind = .evidence, .left = @backingInt(id), .right = @backingInt(bc.resolution.callable) }),
                            .structural => |id| if (!try self.codecs(id, bc.resolution.structural)) return false,
                            .forwarded => |index| if (!self.forwardedEql(index, bc.resolution.forwarded)) return false,
                        }
                    }
                },
                .evidence => {
                    const a = self.table.evidenceNode(@fromBackingInt(pair.left));
                    const b = self.table.evidenceNode(@fromBackingInt(pair.right));
                    if (!std.meta.eql(a.target, b.target) or std.meta.activeTag(a.instantiation) != std.meta.activeTag(b.instantiation) or std.meta.activeTag(a.nested) != std.meta.activeTag(b.nested) or a.subst.len != b.subst.len) return false;
                    if (!try self.optionalTypes(a.dispatcher_ty.get(), b.dispatcher_ty.get())) return false;
                    if (!try self.codecs(a.generated_codec_derivation.get(), b.generated_codec_derivation.get())) return false;
                    switch (a.instantiation) {
                        .monomorphic => {},
                        .callable => |ty| try self.typesPair(ty, b.instantiation.callable),
                        .alias => |ty| try self.typesPair(ty, b.instantiation.alias),
                        .derived_from_callable => |ty| try self.typesPair(ty, b.instantiation.derived_from_callable),
                    }
                    const left_subst = self.table.site_substitutions.items()[a.subst.start..][0..a.subst.len];
                    const right_subst = self.table.site_substitutions.items()[b.subst.start..][0..b.subst.len];
                    for (left_subst, right_subst) |at, bt| try self.typesPair(at, bt);
                    switch (a.nested) {
                        .from_callable => {},
                        .recursive => |repeated| try self.work.append(self.allocator, .{ .kind = .evidence, .left = @backingInt(repeated), .right = @backingInt(b.nested.recursive) }),
                        .resolved => |span| if (!try self.refs(span, b.nested.resolved)) return false,
                        .through_alias => |span| if (!try self.refs(span, b.nested.through_alias)) return false,
                    }
                },
            }
        }
        // One bijection covers all roots, including sharing across nested
        // evidence and source/frozen roles. Individual root equality is weaker.
        switch (self.types) {
            .exact => |keys| {
                // Each root encodes as a reference after the roots before it
                // in its own list, which says where every variable was
                // defined.
                var left_state: checked.CheckedTypeKeys.WalkState = .{};
                var right_state: checked.CheckedTypeKeys.WalkState = .{};
                for (self.left_types.items, self.right_types.items) |left, right| {
                    if (!try keys.referencesEqual(&left_state, left, &right_state, right)) return false;
                }
                return true;
            },
            .alias_transparent => |types| {
                var scratch = checked.CheckedTypeStoreView.EqualityScratch.init(self.allocator);
                defer scratch.deinit();
                return try types.rootsAliasTransparentAlphaEql(&scratch, self.left_types.items, self.right_types.items);
            },
        }
    }
};

test "codec identity preserves cross-root sharing, method roles, and recursive selections" {
    const gpa = std.testing.allocator;
    var types = checked.CheckedTypeStore{};
    defer types.deinit(gpa);
    types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(gpa, std.testing.io, 0));
    var variables: [3]TypeId = undefined;
    for (&variables) |*variable| {
        variable.* = try types.reserveSyntheticTypeRoot(gpa);
        try types.fillSyntheticTypeRoot(gpa, variable.*, .{ .flex = .{} });
    }
    var names = @import("canonical_names.zig").CanonicalNameStore.init(gpa);
    defer names.deinit();
    types.key_names = &names;
    const method = try names.internMethodName("to_encoder");
    var derivations: [5]dispatch.GeneratedCodecDerivation = undefined;
    var calls: [5]dispatch.GeneratedCodecCall = undefined;
    for (&derivations, &calls, 0..) |*derivation, *call, i| {
        const ty = variables[@min(i, 1)];
        derivation.* = .{
            .identity = @fromBackingInt(@intCast(@as(u32, @intCast(i)))),
            .kind = .encoder,
            .source_constructor_ty = ty,
            .source_runtime_ty = ty,
            .source_shape_ty = ty,
            .source_body_shape_ty = ty,
            .source_encoding_ty = ty,
            .source_state_ty = ty,
            .source_error_ty = ty,
            .constructor_ty = ty,
            .runtime_ty = ty,
            .shape_ty = ty,
            .body_shape_ty = ty,
            .encoding_ty = ty,
            .state_ty = ty,
            .error_ty = ty,
            .calls = .{ .start = @intCast(i), .len = 1 },
        };
        call.* = .{
            .method = method,
            .method_role = 0,
            .dispatcher_ty = ty,
            .callable_ty = ty,
            .resolution = .{ .structural = @fromBackingInt(@intCast(@as(u32, @intCast(i)))) },
        };
    }
    derivations[2].source_shape_ty = variables[2];
    calls[3].method_role = 1;
    calls[4].resolution = .checked_error;
    var table = dispatch.StaticDispatchPlanTable{
        .generated_codec_derivations = .fromBorrowedSlice(&derivations),
        .generated_codec_calls = .fromBorrowedSlice(&calls),
    };
    var keys = checked.CheckedTypeKeys.initExact(gpa, &names, &types);
    defer keys.deinit();
    var components = try Components.init(gpa, &table);
    defer components.deinit(gpa);
    try intern(gpa, &keys, &components, &table);
    try std.testing.expectEqual(derivations[0].identity, derivations[1].identity);
    for (derivations[2..], 2..) |derivation, i| try std.testing.expectEqual(@as(CodecId, @fromBackingInt(@intCast(@as(u32, @intCast(i))))), derivation.identity);
}

/// An encoder contract whose every role is `ty`, making the call at `call`.
fn testEncoder(ty: TypeId, call: u32) dispatch.GeneratedCodecDerivation {
    var derivation: dispatch.GeneratedCodecDerivation = undefined;
    derivation.identity = @fromBackingInt(call);
    derivation.kind = .encoder;
    inline for (type_roles) |role| @field(derivation, role) = ty;
    derivation.calls = .{ .start = call, .len = 1 };
    return derivation;
}

/// Two copies of a chain of contracts to intern. Each level's type holds the
/// type inside it, a variable every level holds, and one of its own.
const TestChains = struct {
    levels: u32,
    /// Whether the table lists each copy from its outermost level in.
    outermost_first: bool = false,
    /// Whether the innermost contract of each copy nests the copy's outermost.
    cyclic: bool = false,
    /// Whether the copies differ in their innermost contract alone.
    distinct: bool = false,

    /// The work of keying types for each level, and the pairs of contracts
    /// compared in all.
    const Work = struct { keying: u64, compared: u64 };

    /// Expects the copies to pair up unless they differ.
    fn intern(self: TestChains) (Allocator.Error || error{TestExpectedEqual})!Work {
        const gpa = std.testing.allocator;
        const levels = self.levels;
        var types = checked.CheckedTypeStore{};
        defer types.deinit(gpa);
        types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(gpa, std.testing.io, 0));
        var names = canonical.CanonicalNameStore.init(gpa);
        defer names.deinit();
        types.key_names = &names;
        const method = try names.internMethodName("to_encoder");
        const derivations = try gpa.alloc(dispatch.GeneratedCodecDerivation, 2 * levels);
        defer gpa.free(derivations);
        const calls = try gpa.alloc(dispatch.GeneratedCodecCall, 2 * levels);
        defer gpa.free(calls);
        for (0..2) |copy| {
            var fresh: [2]TypeId = undefined;
            for (&fresh) |*variable| {
                variable.* = try types.reserveSyntheticTypeRoot(gpa);
                try types.fillSyntheticTypeRoot(gpa, variable.*, .{ .flex = .{} });
            }
            const shared, var inner = fresh;
            for (0..levels) |level| {
                const own = try types.reserveSyntheticTypeRoot(gpa);
                try types.fillSyntheticTypeRoot(gpa, own, .{ .flex = .{} });
                inner = try types.appendSyntheticFunctionRoot(gpa, .pure, &.{ shared, inner }, own);
                const index = self.indexOf(copy, level);
                derivations[index] = testEncoder(inner, index);
                calls[index] = .{
                    .method = method,
                    .method_role = 0,
                    .dispatcher_ty = inner,
                    .callable_ty = inner,
                    .dict_key_route = if (self.distinct and level == 0 and copy == 1) .scalar_key else .none,
                    .resolution = if (level > 0)
                        .{ .structural = @fromBackingInt(self.indexOf(copy, level - 1)) }
                    else if (self.cyclic)
                        .{ .structural = @fromBackingInt(self.indexOf(copy, levels - 1)) }
                    else
                        .checked_error,
                };
            }
        }
        var table = dispatch.StaticDispatchPlanTable{
            .generated_codec_derivations = .fromBorrowedSlice(derivations),
            .generated_codec_calls = .fromBorrowedSlice(calls),
        };
        var keys = checked.CheckedTypeKeys.initExact(gpa, &names, &types);
        defer keys.deinit();
        var components = try Components.init(gpa, &table);
        defer components.deinit(gpa);
        var comparer = Comparer{ .allocator = gpa, .types = .{ .exact = &keys }, .table = &table };
        defer comparer.deinit();
        try internWith(&comparer, &keys, &components, &table);
        for (derivations, 0..) |derivation, index| {
            const first = if (self.distinct) index else index % levels;
            try std.testing.expectEqual(@as(u32, @intCast(first)), @backingInt(derivation.identity));
        }
        return .{ .keying = keys.digester.engine.work / levels, .compared = comparer.compared };
    }

    fn indexOf(self: TestChains, copy: usize, level: usize) u32 {
        return @intCast(copy * self.levels + if (self.outermost_first) self.levels - 1 - level else level);
    }
};

test "interning two chains or cycles of contracts costs the same for each level of them" {
    for ([_]bool{ false, true }) |outermost_first| {
        for ([_]TestChains{ .{ .levels = 0 }, .{ .levels = 0, .distinct = true }, .{ .levels = 0, .cyclic = true } }) |chains| {
            var few = chains;
            few.outermost_first = outermost_first;
            few.levels = 64;
            var many = few;
            many.levels = 512;
            const shallow = try few.intern();
            const deep = try many.intern();
            errdefer std.debug.print("{any}: {any}, then {any}\n", .{ few, shallow, deep });
            // Eight times the levels make the maps of variables three levels
            // deeper.
            try std.testing.expect(deep.keying <= 4 * shallow.keying);
            // One comparison for each contract of the second copy.
            try std.testing.expectEqual(@as(u64, few.levels), shallow.compared);
            try std.testing.expectEqual(@as(u64, many.levels), deep.compared);
        }
    }
}

test "contracts whose variables take different defaults have identities and contents of their own" {
    const gpa = std.testing.allocator;
    var types = checked.CheckedTypeStore{};
    defer types.deinit(gpa);
    types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(gpa, std.testing.io, 0));
    var names = canonical.CanonicalNameStore.init(gpa);
    defer names.deinit();
    types.key_names = &names;
    const method = try names.internMethodName("to_encoder");
    const variables = [_]checked.CheckedTypeVariableBuild{
        .{},
        .{ .numeric_default_phase = .mono_specialization },
        .{ .numeric_default_phase = .mono_specialization_str },
        .{ .row_default = .empty_tag_union },
        .{ .row_default = .empty_tag_union, .row_tail = .bounded },
        .{ .row_default = .empty_tag_union, .row_tail = .bounded },
    };
    var derivations: [variables.len]dispatch.GeneratedCodecDerivation = undefined;
    var calls: [variables.len]dispatch.GeneratedCodecCall = undefined;
    for (variables, &derivations, &calls, 0..) |variable, *derivation, *call, index| {
        const ty = try types.reserveSyntheticTypeRoot(gpa);
        try types.fillSyntheticTypeRoot(gpa, ty, .{ .flex = variable });
        derivation.* = testEncoder(ty, @intCast(index));
        call.* = .{ .method = method, .method_role = 0, .dispatcher_ty = ty, .callable_ty = ty, .resolution = .checked_error };
    }
    var table = dispatch.StaticDispatchPlanTable{
        .generated_codec_derivations = .fromBorrowedSlice(&derivations),
        .generated_codec_calls = .fromBorrowedSlice(&calls),
    };
    var keys = checked.CheckedTypeKeys.initExact(gpa, &names, &types);
    defer keys.deinit();
    var components = try Components.init(gpa, &table);
    defer components.deinit(gpa);
    try intern(gpa, &keys, &components, &table);
    try digestContents(gpa, .{}, &keys, &names, &components, &table);
    // Only the last two are alike.
    for (derivations, 0..) |derivation, index| {
        try std.testing.expectEqual(@as(u32, @intCast(@min(index, variables.len - 2))), @backingInt(derivation.identity));
        for (derivations[0..index]) |other| {
            try std.testing.expectEqual(derivation.identity == other.identity, std.meta.eql(derivation.content, other.content));
        }
    }
}

test "a contract in a cycle interns as the first contract of the table equal to it" {
    const gpa = std.testing.allocator;
    var types = checked.CheckedTypeStore{};
    defer types.deinit(gpa);
    types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(gpa, std.testing.io, 0));
    var names = canonical.CanonicalNameStore.init(gpa);
    defer names.deinit();
    types.key_names = &names;
    const ty = try types.reserveSyntheticTypeRoot(gpa);
    try types.fillSyntheticTypeRoot(gpa, ty, .{ .flex = .{} });
    const names_of = [_]canonical.MethodNameId{ try names.internMethodName("to_encoder"), try names.internMethodName("encoder_for") };
    // Two cycles of two alternating methods, then one contract that enters the
    // second, and one that differs from it only in where it enters.
    const nested = [_]u32{ 1, 0, 3, 2, 2, 3 };
    const methods = [_]u32{ 0, 1, 0, 1, 1, 1 };
    const expected = [_]u32{ 0, 1, 0, 1, 1, 5 };
    var derivations: [nested.len]dispatch.GeneratedCodecDerivation = undefined;
    var calls: [nested.len]dispatch.GeneratedCodecCall = undefined;
    for (nested, methods, &derivations, &calls, 0..) |inner, method, *derivation, *call, index| {
        derivation.* = testEncoder(ty, @intCast(index));
        call.* = .{ .method = names_of[method], .method_role = 0, .dispatcher_ty = ty, .callable_ty = ty, .resolution = .{ .structural = @fromBackingInt(inner) } };
    }
    var table = dispatch.StaticDispatchPlanTable{
        .generated_codec_derivations = .fromBorrowedSlice(&derivations),
        .generated_codec_calls = .fromBorrowedSlice(&calls),
    };
    var keys = checked.CheckedTypeKeys.initExact(gpa, &names, &types);
    defer keys.deinit();
    var components = try Components.init(gpa, &table);
    defer components.deinit(gpa);
    try intern(gpa, &keys, &components, &table);
    for (derivations, expected) |derivation, identity| try std.testing.expectEqual(identity, @backingInt(derivation.identity));
}

/// One encoder contract over two fresh variables, after `padding` unrelated
/// roots, so equal contracts sit at different ids in different stores. Every
/// role names the first variable except `shape_ty`, which names the second
/// unless `shared`.
fn digestTestContract(padding: usize, shared: bool) (Allocator.Error || error{NoSpaceLeft})!dispatch.GeneratedCodecContentDigest {
    const gpa = std.testing.allocator;
    var types = checked.CheckedTypeStore{};
    defer types.deinit(gpa);
    types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(gpa, std.testing.io, 0));
    var variables: [2]TypeId = undefined;
    for (0..padding + variables.len) |index| {
        const variable = try types.reserveSyntheticTypeRoot(gpa);
        try types.fillSyntheticTypeRoot(gpa, variable, .{ .flex = .{} });
        if (index >= padding) variables[index - padding] = variable;
    }
    var names = canonical.CanonicalNameStore.init(gpa);
    defer names.deinit();
    types.key_names = &names;
    for (0..padding) |index| {
        var text: [16]u8 = undefined;
        _ = try names.internMethodName(try std.fmt.bufPrint(&text, "padding_{d}", .{index}));
    }
    const ty = variables[0];
    var derivations = [_]dispatch.GeneratedCodecDerivation{.{
        .identity = undefined,
        .kind = .encoder,
        .source_constructor_ty = ty,
        .source_runtime_ty = ty,
        .source_shape_ty = ty,
        .source_body_shape_ty = ty,
        .source_encoding_ty = ty,
        .source_state_ty = ty,
        .source_error_ty = ty,
        .constructor_ty = ty,
        .runtime_ty = ty,
        .shape_ty = if (shared) ty else variables[1],
        .body_shape_ty = ty,
        .encoding_ty = ty,
        .state_ty = ty,
        .error_ty = ty,
        .calls = .{ .start = 0, .len = 1 },
    }};
    var calls = [_]dispatch.GeneratedCodecCall{.{
        .method = try names.internMethodName("to_encoder"),
        .method_role = 0,
        .dispatcher_ty = ty,
        .callable_ty = ty,
        .resolution = .checked_error,
    }};
    var table = dispatch.StaticDispatchPlanTable{
        .generated_codec_derivations = .fromBorrowedSlice(&derivations),
        .generated_codec_calls = .fromBorrowedSlice(&calls),
    };
    var keys = checked.CheckedTypeKeys.initExact(gpa, &names, &types);
    defer keys.deinit();
    var components = try Components.init(gpa, &table);
    defer components.deinit(gpa);
    try intern(gpa, &keys, &components, &table);
    try digestContents(gpa, .{}, &keys, &names, &components, &table);
    return derivations[0].content;
}

test "codec content digest is independent of the recording module's ids and keeps cross-root sharing" {
    const shared = try digestTestContract(0, true);
    try std.testing.expectEqual(shared, try digestTestContract(5, true));
    const distinct = try digestTestContract(0, false);
    try std.testing.expectEqual(distinct, try digestTestContract(3, false));
    try std.testing.expect(!std.meta.eql(shared, distinct));
}

/// A chain of encoder contracts in which each one's single call resolves to
/// the next, laid out in `order` (table position of each chain link, outermost
/// first). The innermost contract's call names `method` and resolves to a
/// checked error, or back to the outermost when `cyclic`. Returns the
/// outermost contract's digest.
fn digestTestChain(order: []const u32, comptime method: []const u8, cyclic: bool) Allocator.Error!dispatch.GeneratedCodecContentDigest {
    const gpa = std.testing.allocator;
    var types = checked.CheckedTypeStore{};
    defer types.deinit(gpa);
    types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(gpa, std.testing.io, 0));
    const ty = try types.reserveSyntheticTypeRoot(gpa);
    try types.fillSyntheticTypeRoot(gpa, ty, .{ .flex = .{} });
    var names = canonical.CanonicalNameStore.init(gpa);
    defer names.deinit();
    types.key_names = &names;
    const outer_method = try names.internMethodName("to_encoder");
    const inner_method = try names.internMethodName(method);
    var derivations: [4]dispatch.GeneratedCodecDerivation = undefined;
    var calls: [4]dispatch.GeneratedCodecCall = undefined;
    std.debug.assert(order.len == derivations.len);
    for (order, 0..) |position, link| {
        derivations[position] = .{
            .identity = @fromBackingInt(position),
            .kind = .encoder,
            .source_constructor_ty = ty,
            .source_runtime_ty = ty,
            .source_shape_ty = ty,
            .source_body_shape_ty = ty,
            .source_encoding_ty = ty,
            .source_state_ty = ty,
            .source_error_ty = ty,
            .constructor_ty = ty,
            .runtime_ty = ty,
            .shape_ty = ty,
            .body_shape_ty = ty,
            .encoding_ty = ty,
            .state_ty = ty,
            .error_ty = ty,
            .calls = .{ .start = position, .len = 1 },
        };
        const innermost = link + 1 == order.len;
        calls[position] = .{
            .method = if (innermost) inner_method else outer_method,
            .method_role = 0,
            .dispatcher_ty = ty,
            .callable_ty = ty,
            .resolution = if (!innermost)
                .{ .structural = @fromBackingInt(order[link + 1]) }
            else if (cyclic)
                .{ .structural = @fromBackingInt(order[0]) }
            else
                .checked_error,
        };
    }
    var table = dispatch.StaticDispatchPlanTable{
        .generated_codec_derivations = .fromBorrowedSlice(&derivations),
        .generated_codec_calls = .fromBorrowedSlice(&calls),
    };
    var keys = checked.CheckedTypeKeys.initExact(gpa, &names, &types);
    defer keys.deinit();
    var components = try Components.init(gpa, &table);
    defer components.deinit(gpa);
    try digestContents(gpa, .{}, &keys, &names, &components, &table);
    return derivations[order[0]].content;
}

test "codec content digest of a nested chain is independent of table order and reaches its innermost contract" {
    const outermost_first = try digestTestChain(&.{ 0, 1, 2, 3 }, "to_encoder", false);
    try std.testing.expectEqual(outermost_first, try digestTestChain(&.{ 3, 2, 1, 0 }, "to_encoder", false));
    try std.testing.expectEqual(outermost_first, try digestTestChain(&.{ 1, 3, 0, 2 }, "to_encoder", false));
    try std.testing.expect(!std.meta.eql(outermost_first, try digestTestChain(&.{ 0, 1, 2, 3 }, "encoder_for", false)));
}

test "codec content digest of a recursive cycle of contracts is independent of table order" {
    const cycle = try digestTestChain(&.{ 0, 1, 2, 3 }, "encoder_for", true);
    try std.testing.expectEqual(cycle, try digestTestChain(&.{ 2, 0, 3, 1 }, "encoder_for", true));
    try std.testing.expect(!std.meta.eql(cycle, try digestTestChain(&.{ 0, 1, 2, 3 }, "encoder_for", false)));
}
