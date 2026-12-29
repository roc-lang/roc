//! Static descriptors and names blocks (design.md "Type Descriptors", "Names
//! Blocks").
//!
//! Closed types reserve descriptors by type and override scope. After demand
//! settles, equal descriptor graphs share readonly static data at the target's
//! pointer width. A descriptor holds no names: a type's labels and tag names
//! are its names block, a separate node only an inspection reads, so a
//! program that prints no value of a type emits none of its names. Each
//! descriptor is a static-data slot whose value is the pointer to the
//! descriptor node, so a body reads it into an `opaque_ptr` local with an
//! ordinary `static_data` literal. Nodes
//! reference one another through relocations; recursive types make the node
//! graph cyclic, which needs no special treatment because every node is
//! reserved before any is filled.
//!
//! The same reserve-then-fill holds for the other static data of `.boxy`:
//! descriptors of erased-call argument records, immortal static callables
//! (dictionaries and literal thunks), and the type tables of generic workers
//! (`tables.zig`), which address descriptors, callables, and one another.

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const builtins = @import("builtins");
const layout = @import("layout");
const lir_core = @import("lir_core");
const boxy_runtime = @import("boxy_runtime");
const types = @import("types.zig");
const Common = @import("../common.zig");
const Layouts = @import("layouts.zig").Layouts;
const lower = @import("lower.zig");
const descriptor_graph = @import("descriptor_graph.zig");

const Allocator = std.mem.Allocator;
const LIR = lir_core.LIR;
const LirProgram = lir_core.Program;
const desc_format = boxy_runtime.desc;
const TypeId = types.TypeId;
const NameId = types.NameId;
const WorkerId = lower.WorkerId;

const StaticDataExport = LirProgram.StaticDataExport;
const StaticDataRelocation = LirProgram.StaticDataRelocation;
const ExportIndex = u32;
/// An export position as a typed index, for compact optional columns.
const ExportSlot = enum(u32) { _ };
/// A destination variant's position in its union.
const VariantPosition = enum(u32) { _ };
const OptionalName = collections.OptionalId(NameId);
const OptionalVariant = collections.OptionalId(VariantPosition);
const OptionalExport = collections.OptionalId(ExportSlot);

/// The static descriptors and dictionaries the program carries as static data.
pub const StaticDescs = struct {
    allocator: Allocator,
    store: *types.Store,
    layouts: *Layouts,
    result: *LirProgram.Result,
    width: desc_format.PointerWidth,
    exports: std.ArrayList(StaticDataExport) = .empty,
    descriptor_nodes: std.ArrayList(descriptor_graph.Node) = .empty,
    /// Type and scope reservations used until descriptor demand is complete.
    desc_slots: std.AutoHashMapUnmanaged(Key, Reserved) = .empty,
    name_nodes: collections.DenseMapUnmanaged(NameId, ExportIndex) = .empty,
    pending: std.ArrayList(Pending) = .empty,
    opaque_word: ?Reserved = null,
    null_word: ?LIR.StaticDataId = null,
    /// How many dictionary callables static callables have captured, which
    /// names each one's node.
    extra_nodes: u32 = 0,
    /// Each static dictionary, by its procedure and capture words.
    dictionaries: std.StringHashMapUnmanaged(Reserved) = .empty,
    /// The override scopes descriptors are emitted in (`ScopeId`); scope
    /// `none` is the empty one.
    scopes: std.ArrayList([]const ScopedMethods) = .empty,
    scope_ids: std.StringHashMapUnmanaged(ScopeId) = .empty,
    /// The part of each scope the reach of a type names (`restrictScope`).
    restricted_scopes: std.AutoHashMapUnmanaged(struct { scope: ScopeId, ty: TypeId }, ScopeId) = .empty,
    /// Each argument-record descriptor, by its words and element types.
    args_descs: std.StringHashMapUnmanaged(Reserved) = .empty,
    /// The byte size of the record each argument-record descriptor
    /// describes, by its node.
    args_desc_sizes: std.AutoHashMapUnmanaged(ExportIndex, u32) = .empty,
    /// Each type table, by its worker and inputs.
    tables: std.StringHashMapUnmanaged(Reserved) = .empty,
    /// The tables reserved, in reservation order; those from `next_unfilled`
    /// on have not been handed out for filling.
    unfilled_tables: std.ArrayList(UnfilledTable) = .empty,
    /// Producer records for immutable capture edges, retained only by programs
    /// that store function values. Export indices never leave this producer.
    captured_callables: std.AutoHashMapUnmanaged(ExportIndex, CapturedCallable) = .empty,
    /// Each reserved table's position in `unfilled_tables`, by its node,
    /// which a table read through its creator's table names
    /// (`tableRecord`) as a stored function's capture edge does.
    captured_tables: std.AutoHashMapUnmanaged(ExportIndex, u32) = .empty,
    captured_records: std.ArrayList(CapturedRecord) = .empty,
    /// Each retained capture-record descriptor's position in
    /// `captured_records`, by its node.
    captured_record_ordinals: std.AutoHashMapUnmanaged(ExportIndex, u32) = .empty,
    /// The procedure each static callable enters, from its reservation on.
    callable_procs: std.AutoHashMapUnmanaged(ExportIndex, LIR.LirProcSpecId) = .empty,
    next_unfilled: usize = 0,
    /// The root callable of each static dictionary graph, by its root.
    dictionary_graphs: std.StringHashMapUnmanaged(ExportIndex) = .empty,
    /// Whether the producer records of immutable capture edges are kept
    /// (`captured_callables`, `captured_records`): in a program that stores
    /// function values, and in a unit whose function metadata is recorded.
    retain_captures: bool = false,
    /// Whether each type table and capture-record descriptor ends with its
    /// ordinal among the reserved tables or the retained records, which
    /// reading a stored function value names (`StoredFn.Retained`), in a
    /// program that stores function values. A unit's metadata names them by
    /// their image symbols instead, so its data is the same whether or not
    /// anything reads that metadata.
    data_ordinals: bool = false,
    /// The words of each cyclic recipe group a table evaluated, by the
    /// group's content (`tables.Evaluation`), in the group's own order.
    groups: std.StringHashMapUnmanaged([]const CaptureWord) = .empty,
    /// The static-data slot whose value is each word (`wordSlot`).
    word_slots: std.HashMapUnmanaged(CaptureWord, LIR.StaticDataId, WordContext, std.hash_map.default_max_load_percentage) = .empty,
    /// Each record update plan, by its base, result, and updated fields.
    update_plans: std.StringHashMapUnmanaged(ExportIndex) = .empty,
    /// Each rest descriptor (`restDescriptor`), by its record's type and
    /// scope and the fields its row names.
    rest_descs: std.StringHashMapUnmanaged(ExportIndex) = .empty,
    /// Each coercion plan node, by the descriptors it converts between.
    adapt_plans: std.AutoHashMapUnmanaged(KeyPair, ExportIndex) = .empty,
    /// Whether each settled pair of descriptors represents its values alike
    /// (`alike`).
    alike_pairs: std.AutoHashMapUnmanaged(KeyPair, bool) = .empty,
    /// The pairs `alike` is deciding, by their depth on its path.
    alike_path: std.AutoHashMapUnmanaged(KeyPair, u32) = .empty,
    /// The pairs `alike` found alike on assumptions of pairs still on its
    /// path, in the order it decided them.
    alike_assumed: std.ArrayList(KeyPair) = .empty,
    /// Each names block, by its descriptor's type and recursion box; null
    /// for a type with no label in its reach.
    names_blocks: std.AutoHashMapUnmanaged(Key, ?ExportIndex) = .empty,
    /// Completed label-reachability proofs over append-only type nodes.
    /// Initialized on demand; negative cycles complete as one component.
    label_reachability: ?LabelWalk = null,
    /// The operations demanded of each descriptor (`demand`): the demand
    /// closure so far.
    demanded: std.AutoHashMapUnmanaged(Key, OpSet) = .empty,
    /// The demands whose consequences `drainDemand` has not followed yet.
    demand_queue: std.ArrayList(Demanded) = .empty,
    /// Union over all instantiations, not over all emitted descriptors.
    list_callbacks: bool = false,
    inspect_float: bool = false,
    inspect_dec: bool = false,
    /// The override callable of each demanded operation of a nominal or
    /// SIMD vector descriptor that has one, in the order first demanded:
    /// the slots of its `Methods` node (`writeMethods`).
    method_callables: std.AutoArrayHashMapUnmanaged(Key, [3]?ExportIndex) = .empty,

    /// A descriptor request: a type, or the recursion box around one, and
    /// the override scope that supplies the overrides of the nominal types
    /// in its reach that no static descriptor holds on its own.
    const Key = struct { ty: TypeId, recursive_box: bool, scope: ScopeId = .none };
    /// A pair of descriptors a coercion converts between.
    const KeyPair = struct { from: Key, to: Key };
    const LabelWalk = @import("check").CheckedReachability.AnyReachable(Key, StaticDescs);
    pub const Reserved = struct { slot: LIR.StaticDataId, node: ExportIndex };

    /// Names an override scope: the override callables of nominal types
    /// whose overrides a body supplies (a method declared in a function body,
    /// or one whose requirements the body's own dictionaries discharge).
    /// Scopes are interned by content and restricted to the nominal types a
    /// descriptor's reach names, so unrelated overrides do not fork a request.
    pub const ScopeId = enum(u32) { none = 0, _ };

    /// The override callables a scope gives the closed nominal type
    /// `nominal`, in `Methods` order; null where it has none.
    pub const ScopedMethods = struct { nominal: TypeId, methods: [3]?CaptureWord };

    /// The first three operations are in `Methods` order. List operations
    /// use the item layout directly and never demand a method.
    pub const DescOp = enum(u2) { eq = 0, hash = 1, inspect = 2, list_item = 3 };

    pub fn linkedCalls(self: *const StaticDescs) LirProgram.BoxyCalls {
        return .{
            .list = if (self.list_callbacks) .general else .plain,
            .inspect = if (self.inspect_float)
                (if (self.inspect_dec) .roc_desc_inspect else .roc_desc_inspect_float)
            else
                (if (self.inspect_dec) .roc_desc_inspect_dec else .roc_desc_inspect_basic),
        };
    }

    /// A set of descriptor-guided operations.
    pub const OpSet = std.EnumSet(DescOp);

    /// A table reserved by `table` whose words its worker's needs give.
    /// `index` is its position among the reserved tables.
    pub const UnfilledTable = struct { worker: WorkerId, inputs: []const CaptureWord, reserved: Reserved, index: u32 };

    pub const CapturedCallable = struct { identity: LIR.ProcIdentity, words: []const CaptureWord };
    pub const CapturedRecord = struct { leading: u32, elems: []const CaptureWord, reserved: Reserved };

    /// A descriptor to fill: the descriptor of `key`, or for a rest
    /// descriptor (`restDescriptor`) its record's with the fields `omit`
    /// as padding.
    const Pending = struct { key: Key, node: ExportIndex, omit: []const NameId = &.{} };
    const Demanded = struct { key: Key, op: DescOp };

    pub fn init(allocator: Allocator, store: *types.Store, layouts: *Layouts, result: *LirProgram.Result, target_usize: base.target.TargetUsize) StaticDescs {
        return .{
            .allocator = allocator,
            .store = store,
            .layouts = layouts,
            .result = result,
            .width = switch (target_usize) {
                .u32 => .u32,
                .u64 => .u64,
            },
        };
    }

    pub fn deinit(self: *StaticDescs) void {
        for (self.exports.items) |item| {
            self.allocator.free(item.symbol_name);
            self.allocator.free(item.bytes);
            for (item.relocations) |relocation| {
                if (relocation.owns_target_symbol_name) self.allocator.free(relocation.target_symbol_name);
            }
            self.allocator.free(item.relocations);
        }
        self.exports.deinit(self.allocator);
        self.descriptor_nodes.deinit(self.allocator);
        self.desc_slots.deinit(self.allocator);
        self.name_nodes.deinit(self.allocator);
        freeKeys(self.allocator, &self.dictionaries);
        for (self.scopes.items) |entries| self.allocator.free(entries);
        self.scopes.deinit(self.allocator);
        freeKeys(self.allocator, &self.scope_ids);
        self.restricted_scopes.deinit(self.allocator);
        freeKeys(self.allocator, &self.args_descs);
        self.args_desc_sizes.deinit(self.allocator);
        freeKeys(self.allocator, &self.tables);
        for (self.unfilled_tables.items) |unfilled| self.allocator.free(unfilled.inputs);
        self.unfilled_tables.deinit(self.allocator);
        var captured = self.captured_callables.valueIterator();
        while (captured.next()) |callable| self.allocator.free(callable.words);
        self.captured_callables.deinit(self.allocator);
        self.callable_procs.deinit(self.allocator);
        self.captured_tables.deinit(self.allocator);
        for (self.captured_records.items) |record| self.allocator.free(record.elems);
        self.captured_records.deinit(self.allocator);
        self.captured_record_ordinals.deinit(self.allocator);
        freeKeys(self.allocator, &self.dictionary_graphs);
        var groups = self.groups.iterator();
        while (groups.next()) |entry| {
            self.allocator.free(entry.key_ptr.*);
            self.allocator.free(entry.value_ptr.*);
        }
        self.groups.deinit(self.allocator);
        self.word_slots.deinit(self.allocator);
        freeKeys(self.allocator, &self.update_plans);
        freeKeys(self.allocator, &self.rest_descs);
        self.adapt_plans.deinit(self.allocator);
        self.alike_pairs.deinit(self.allocator);
        self.alike_path.deinit(self.allocator);
        self.alike_assumed.deinit(self.allocator);
        self.names_blocks.deinit(self.allocator);
        if (self.label_reachability) |*walk| walk.deinit();
        for (self.pending.items) |item| self.allocator.free(item.omit);
        self.pending.deinit(self.allocator);
        self.demanded.deinit(self.allocator);
        self.demand_queue.deinit(self.allocator);
        self.method_callables.deinit(self.allocator);
    }

    pub const WordContext = struct {
        pub fn hash(_: WordContext, word: CaptureWord) u64 {
            var hasher = std.hash.Wyhash.init(0);
            hashCaptureWord(&hasher, word);
            return hasher.final();
        }

        pub fn eql(_: WordContext, a: CaptureWord, b: CaptureWord) bool {
            return captureWordsEqual(a, b);
        }
    };

    /// The static-data slot whose value is `word`, which a body reads
    /// into a local with a `static_data` literal.
    pub fn wordSlot(self: *StaticDescs, word: CaptureWord) Allocator.Error!LIR.StaticDataId {
        if (self.word_slots.get(word)) |known| return known;
        const slot = try self.addSlot();
        // A callable word is an erased callable, and every read of its slot
        // has that layout: the one that takes the word and any later read
        // of a stored value the callable is (`Builder.staticRead`).
        if (word == .callable) self.result.static_data_values.items[@backingInt(slot)].layout_idx = try self.result.layouts.insertErasedCallable();
        const slot_export = try self.addExport(try LirProgram.staticDataSymbolName(self.allocator, slot), self.ptrSize(), self.ptrSize(), slot);
        if (try self.wordTarget(word)) |target| {
            try self.setRelocations(slot_export, &.{.{ .offset = 0, .target = target.node, .addend = target.addend }});
        }
        try self.drain();
        try self.word_slots.put(self.allocator, word, slot);
        return slot;
    }

    /// The words of the cyclic recipe group whose content is `key`, if a
    /// table evaluated it before.
    pub fn group(self: *const StaticDescs, key: []const u8) ?[]const CaptureWord {
        return self.groups.get(key);
    }

    /// Record `words` as the words of the cyclic recipe group `key`.
    pub fn putGroup(self: *StaticDescs, key: []const u8, words: []const CaptureWord) Allocator.Error!void {
        const owned_key = try self.allocator.dupe(u8, key);
        errdefer self.allocator.free(owned_key);
        const owned_words = try self.allocator.dupe(CaptureWord, words);
        errdefer self.allocator.free(owned_words);
        try self.groups.put(self.allocator, owned_key, owned_words);
    }

    /// The entries of override scope `scope_id`.
    pub fn scopeEntries(self: *const StaticDescs, scope_id: ScopeId) []const ScopedMethods {
        if (scope_id == .none) return &.{};
        return self.scopes.items[@backingInt(scope_id)];
    }

    /// An immortal callable of `proc` with `word_count` capture words,
    /// reserved: `fillCallable` gives its words once the callables it
    /// captures, which may capture it, are reserved too.
    pub fn reserveCallable(self: *StaticDescs, proc: LIR.LirProcSpecId, word_count: u32) Allocator.Error!ExportIndex {
        self.extra_nodes += 1;
        const node = try self.reserveStaticCallable(0, 16 + self.extra_nodes, word_count);
        try self.callable_procs.put(self.allocator, node, proc);
        return node;
    }

    /// The procedure the static callable `node` enters.
    pub fn callableProc(self: *const StaticDescs, node: ExportIndex) LIR.LirProcSpecId {
        return self.callable_procs.get(node) orelse types.invariant("a static callable has no procedure");
    }

    /// Fill the callable `reserveCallable` reserved.
    pub fn fillCallable(self: *StaticDescs, node: ExportIndex, proc: LIR.LirProcSpecId, words: []const CaptureWord) Allocator.Error!void {
        try self.fillStaticCallable(node, proc, words);
        try self.drain();
    }

    /// Free the owned byte keys of `map` and the map.
    fn freeKeys(allocator: Allocator, map: anytype) void {
        var keys = map.keyIterator();
        while (keys.next()) |key| allocator.free(key.*);
        map.deinit(allocator);
    }

    /// Hand the emitted exports to the program, once the demand closure is
    /// complete: each descriptor's `Methods` node is written first
    /// (`writeMethods`). The caller owns them after.
    pub fn takeExports(self: *StaticDescs) Allocator.Error![]StaticDataExport {
        try self.writeMethods();
        try descriptor_graph.intern(self.allocator, &self.exports, self.descriptor_nodes.items);
        return try self.exports.toOwnedSlice(self.allocator);
    }

    /// All descriptor headers, including rest and argument records. A
    /// capture record can carry its producer's ordinal after the header.
    fn addDescriptor(self: *StaticDescs, ends_with_ordinal: bool) Allocator.Error!Reserved {
        const header = desc_format.TypeDesc.layout(self.width);
        const size = header.size + @as(u32, if (ends_with_ordinal) @sizeOf(u32) else 0);
        const reserved = try self.addSlotWithNode(size, header.alignment);
        try self.descriptor_nodes.append(self.allocator, .{ .index = reserved.node, .kind = .descriptor });
        return reserved;
    }

    /// The static-data slot holding the descriptor of closed type `ty`.
    pub fn descriptorSlot(self: *StaticDescs, ty: TypeId) Allocator.Error!LIR.StaticDataId {
        const reserved = try self.reserveDescriptor(.{ .ty = ty, .recursive_box = false });
        try self.drain();
        return reserved.slot;
    }

    fn opaqueWord(self: *StaticDescs) Allocator.Error!Reserved {
        if (self.opaque_word) |reserved| return reserved;
        const desc_layout = desc_format.TypeDesc.layout(self.width);
        const reserved = try self.addDescriptor(false);
        const bytes = @constCast(self.exports.items[reserved.node].bytes);
        writeU32(bytes, desc_layout.of(.size), self.ptrSize());
        writeU32(bytes, desc_layout.of(.alignment), self.ptrSize());
        bytes[desc_layout.of(.kind)] = @backingInt(desc_format.Kind.scalar);
        bytes[desc_layout.of(.scalar)] = @backingInt(desc_format.Scalar.opaque_ptr);
        bytes[desc_layout.of(.sort_key)] = @backingInt(layout.SortKey.pointer);
        self.opaque_word = reserved;
        return reserved;
    }

    /// The override scope of `entries`, which name distinct nominal types.
    pub fn internScope(self: *StaticDescs, entries: []const ScopedMethods) Allocator.Error!ScopeId {
        if (entries.len == 0) return .none;
        const sorted = try self.allocator.dupe(ScopedMethods, entries);
        errdefer self.allocator.free(sorted);
        std.mem.sort(ScopedMethods, sorted, {}, struct {
            fn lessThan(_: void, a: ScopedMethods, b: ScopedMethods) bool {
                return @backingInt(a.nominal) < @backingInt(b.nominal);
            }
        }.lessThan);
        for (sorted[1..], sorted[0 .. sorted.len - 1]) |entry, previous| {
            if (entry.nominal == previous.nominal) types.invariant("an override scope names one nominal type twice");
        }
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        for (sorted) |entry| {
            try appendKeyWord(self.allocator, &key, @backingInt(entry.nominal));
            for (entry.methods) |method| {
                if (method) |word| {
                    try key.append(self.allocator, 1);
                    try appendCaptureWordKey(self.allocator, &key, word);
                } else try key.append(self.allocator, 0);
            }
        }
        if (self.scope_ids.get(key.items)) |existing| {
            self.allocator.free(sorted);
            return existing;
        }
        // Scope `none` is the first entry.
        if (self.scopes.items.len == 0) try self.scopes.append(self.allocator, &.{});
        try self.scopes.ensureUnusedCapacity(self.allocator, 1);
        const id: ScopeId = @fromBackingInt(@intCast(self.scopes.items.len));
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.scope_ids.put(self.allocator, owned_key, id);
        self.scopes.appendAssumeCapacity(sorted);
        return id;
    }

    /// The part of `scope_id` that names a nominal type in the reach of
    /// `root`: its structure, its nominal types' arguments, and their
    /// backings. Descriptors of types whose reach names no scoped nominal
    /// type share the scope-less key.
    pub fn restrictScope(self: *StaticDescs, scope_id: ScopeId, root: TypeId) Allocator.Error!ScopeId {
        if (scope_id == .none) return .none;
        if (self.restricted_scopes.get(.{ .scope = scope_id, .ty = root })) |known| return known;
        const entries = self.scopes.items[@backingInt(scope_id)];
        var kept: std.ArrayList(ScopedMethods) = .empty;
        defer kept.deinit(self.allocator);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, root);
        const store = self.store;
        while (pending.pop()) |ty| {
            if ((try seen.getOrPut(self.allocator, ty)).found_existing) continue;
            switch (store.get(ty)) {
                .primitive, .empty_record, .variable, .function => {},
                .record => |record| {
                    for (store.fieldSpan(record.fields)) |field| try pending.append(self.allocator, field.ty);
                    if (record.ext.get()) |ext| try pending.append(self.allocator, ext);
                    try pending.appendSlice(self.allocator, store.paddingTypes(record));
                },
                .tuple => |items| try pending.appendSlice(self.allocator, store.span(items)),
                .tag_union => |tag_union| {
                    for (store.tagSpan(tag_union.tags)) |tag| try pending.appendSlice(self.allocator, store.span(tag.payloads));
                    if (tag_union.ext) |ext| try pending.append(self.allocator, ext);
                },
                .list, .box => |child| try pending.append(self.allocator, child),
                .nominal => |nominal| {
                    for (entries) |entry| {
                        if (entry.nominal == ty) try kept.append(self.allocator, entry);
                    }
                    try pending.appendSlice(self.allocator, store.nominalArgs(nominal));
                    if (nominal.has_backing) try pending.append(self.allocator, try self.layouts.converter.backing(ty));
                },
            }
        }
        const restricted = if (kept.items.len == entries.len) scope_id else try self.internScope(kept.items);
        try self.restricted_scopes.put(self.allocator, .{ .scope = scope_id, .ty = root }, restricted);
        return restricted;
    }

    /// The overrides scope `scope_id` gives the nominal type `ty`, if any.
    fn scopedMethods(self: *const StaticDescs, scope_id: ScopeId, ty: TypeId) ?[3]?CaptureWord {
        if (scope_id == .none) return null;
        for (self.scopes.items[@backingInt(scope_id)]) |entry| {
            if (entry.nominal == ty) return entry.methods;
        }
        return null;
    }

    /// The descriptor of an erased call's packed argument record
    /// (`layout.erased_call_abi`): `leading` pointer-sized words that no
    /// reference counting reads, then values of the closed types `elems`, in
    /// declared order. `scope_id` supplies the overrides of the nominal types
    /// in the elements' reach that no static descriptor holds on its own.
    pub fn argsDescriptor(self: *StaticDescs, leading: u32, elems: []const TypeId, scope_id: ScopeId, capture_record: bool) Allocator.Error!Reserved {
        const ends_with_ordinal = capture_record and self.data_ordinals;
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try appendKeyWord(self.allocator, &key, leading);
        if (self.data_ordinals) try appendKeyWord(self.allocator, &key, @intFromBool(capture_record));
        try appendKeyWord(self.allocator, &key, @backingInt(scope_id));
        for (elems) |ty| try appendKeyWord(self.allocator, &key, @backingInt(ty));
        if (self.args_descs.get(key.items)) |existing| {
            if (capture_record) self.exports.items[existing.node].distinct = distinctId(existing);
            if (capture_record) _ = try self.retainCaptureRecord(existing, leading, elems, scope_id);
            return existing;
        }

        const count = leading + @as(u32, @intCast(elems.len));
        const fields = try self.allocator.alloc(layout.StructField, count);
        defer self.allocator.free(fields);
        for (fields, 0..) |*field, index| field.* = .{
            .index = @intCast(index),
            .layout = if (index < leading) .opaque_ptr else try self.layouts.layoutOf(elems[index - leading]),
        };
        const committed = try self.result.layouts.putNominalStructFields(fields);
        const desc_layout = desc_format.TypeDesc.layout(self.width);
        const reserved = try self.addDescriptor(ends_with_ordinal);
        // A stored function's capture record names this descriptor by address.
        self.exports.items[reserved.node].distinct = if (capture_record) distinctId(reserved) else null;
        if (capture_record) if (try self.retainCaptureRecord(reserved, leading, elems, scope_id)) |ordinal| {
            if (ends_with_ordinal) writeU32(@constCast(self.exports.items[reserved.node].bytes), desc_layout.size, ordinal);
        };
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        const committed_layout = self.layouts.layouts.getLayout(committed);
        try self.fillFields(reserved.node, &pointers, committed_layout, .{ .leading = leading, .types = elems, .scope = scope_id }, null, null, &.{});
        self.writeHeader(reserved.node, committed_layout, .{
            .kind = .tuple,
            .count = count,
            .flags = .{
                .contains_refcounted = self.layouts.layouts.layoutContainsRefcounted(committed_layout),
                .declared_order = true,
            },
        });
        try self.setRelocations(reserved.node, pointers.items);
        try self.drain();
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.args_descs.put(self.allocator, owned_key, reserved);
        try self.args_desc_sizes.put(self.allocator, reserved.node, self.layouts.layouts.layoutSize(committed_layout));
        return reserved;
    }

    /// The identity of the table or capture-record descriptor `reserved`: the
    /// position of its own slot, which it alone was reserved with.
    pub fn distinctId(reserved: Reserved) LirProgram.DistinctConstantId {
        return @fromBackingInt(@backingInt(reserved.slot));
    }

    /// Keep the producer record of the capture-record descriptor `reserved`,
    /// once, when capture edges are retained, and return its ordinal.
    fn retainCaptureRecord(self: *StaticDescs, reserved: Reserved, leading: u32, elems: []const TypeId, scope_id: ScopeId) Allocator.Error!?u32 {
        if (!self.retain_captures) return null;
        if (self.captured_record_ordinals.get(reserved.node)) |ordinal| return ordinal;
        const words = try self.allocator.alloc(CaptureWord, elems.len);
        errdefer self.allocator.free(words);
        for (elems, words) |ty, *word| {
            const scope = try self.restrictScope(scope_id, ty);
            word.* = if (scope == .none) .{ .desc = ty } else .{ .scoped_desc = .{ .ty = ty, .scope = scope } };
        }
        const ordinal: u32 = @intCast(self.captured_records.items.len);
        try self.captured_record_ordinals.ensureUnusedCapacity(self.allocator, 1);
        try self.captured_records.append(self.allocator, .{ .leading = leading, .elems = words, .reserved = reserved });
        self.captured_record_ordinals.putAssumeCapacity(reserved.node, ordinal);
        return ordinal;
    }

    /// The byte size of the record the argument-record descriptor at `node`
    /// describes.
    pub fn argsDescSize(self: *const StaticDescs, node: ExportIndex) u32 {
        return self.args_desc_sizes.get(node) orelse types.invariant("a step slot's capture descriptor is no argument-record descriptor");
    }

    /// The type table of `worker` at the inputs `inputs`, reserved on first
    /// request: its words are filled once its worker's needs are known
    /// (`fillTable`), and until then the table is one of the unfilled ones
    /// (`nextUnfilledTable`). Tables address one another and the
    /// dictionaries that capture them, so a table is reserved before any
    /// table it reaches is filled.
    pub fn table(self: *StaticDescs, worker: WorkerId, inputs: []const CaptureWord) Allocator.Error!Reserved {
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try appendKeyWord(self.allocator, &key, @backingInt(worker));
        for (inputs) |word| try appendCaptureWordKey(self.allocator, &key, word);
        if (self.tables.get(key.items)) |existing| return existing;
        const reserved = try self.addSlotWithNode(0, self.ptrSize());
        // A stored function's captures name this table by address.
        self.exports.items[reserved.node].distinct = distinctId(reserved);
        const owned_inputs = try self.allocator.dupe(CaptureWord, inputs);
        errdefer self.allocator.free(owned_inputs);
        try self.unfilled_tables.ensureUnusedCapacity(self.allocator, 1);
        try self.captured_tables.ensureUnusedCapacity(self.allocator, 1);
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.tables.put(self.allocator, owned_key, reserved);
        self.unfilled_tables.appendAssumeCapacity(.{ .worker = worker, .inputs = owned_inputs, .reserved = reserved, .index = @intCast(self.unfilled_tables.items.len) });
        self.captured_tables.putAssumeCapacity(reserved.node, @intCast(self.unfilled_tables.items.len - 1));
        return reserved;
    }

    /// The worker and inputs of the table at node `node`.
    pub fn tableRecord(self: *const StaticDescs, node: ExportIndex) UnfilledTable {
        const ordinal = self.captured_tables.get(node) orelse types.invariant("a table word names no reserved table");
        return self.unfilled_tables.items[ordinal];
    }

    /// The oldest reserved table not yet handed out for filling, or null.
    pub fn nextUnfilledTable(self: *StaticDescs) ?UnfilledTable {
        if (self.next_unfilled == self.unfilled_tables.items.len) return null;
        defer self.next_unfilled += 1;
        return self.unfilled_tables.items[self.next_unfilled];
    }

    /// Fill the reserved table `unfilled` with `words`, word `index` at
    /// `tables.entryOffset(index, pointer width)`. With `data_ordinals`, the
    /// table's ordinal follows them.
    pub fn fillTable(self: *StaticDescs, unfilled: UnfilledTable, words: []const CaptureWord) Allocator.Error!void {
        const node = unfilled.reserved.node;
        const item = &self.exports.items[node];
        if (item.bytes.len != 0) types.invariant("a type table was filled twice");
        const ordinary_bytes = words.len * self.ptrSize();
        const bytes = try self.allocator.alloc(u8, ordinary_bytes + @as(usize, if (self.data_ordinals) @sizeOf(u32) else 0));
        @memset(bytes, 0);
        if (self.data_ordinals) writeU32(bytes, @intCast(ordinary_bytes), unfilled.index);
        self.allocator.free(item.bytes);
        item.bytes = bytes;
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        for (words, 0..) |word, index| {
            const offset = LIR.tableEntryOffset(@intCast(index), self.ptrSize());
            switch (word) {
                .int => |value| {
                    writeU32(bytes, offset, value);
                    continue;
                },
                .desc, .scoped_desc, .callable, .table, .node, .zero => {},
            }
            const target = try self.wordTarget(word) orelse continue;
            try pointers.append(self.allocator, .{ .offset = offset, .target = target.node, .addend = target.addend });
        }
        try self.setRelocations(node, pointers.items);
        try self.drain();
    }

    /// The node a word addresses and the offset into it, or null for a
    /// null word or an integer.
    fn wordTarget(self: *StaticDescs, word: CaptureWord) Allocator.Error!?struct { node: ExportIndex, addend: u32 } {
        return switch (word) {
            .desc => |ty| .{ .node = (try self.reserveDescriptor(.{ .ty = ty, .recursive_box = false })).node, .addend = 0 },
            .scoped_desc => |scoped| .{ .node = (try self.reserveDescriptor(.{ .ty = scoped.ty, .recursive_box = false, .scope = try self.restrictScope(scoped.scope, scoped.ty) })).node, .addend = 0 },
            .callable => |callable| .{ .node = callable, .addend = static_callable_header },
            .table, .node => |node| .{ .node = node, .addend = 0 },
            .zero, .int => null,
        };
    }

    /// The static dictionary of `proc` capturing `words`: an immortal callable
    /// node, and the slot whose value points at its payload as a type table's
    /// dictionary word does.
    pub fn dictionary(self: *StaticDescs, proc: LIR.LirProcSpecId, words: []const CaptureWord) Allocator.Error!Reserved {
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try appendKeyWord(self.allocator, &key, @backingInt(proc));
        for (words) |word| try appendCaptureWordKey(self.allocator, &key, word);
        if (self.dictionaries.get(key.items)) |existing| return existing;

        const slot = try self.addSlot();
        const slot_export = try self.addExport(try LirProgram.staticDataSymbolName(self.allocator, slot), self.ptrSize(), self.ptrSize(), slot);
        const node = try self.staticCallableOf(@backingInt(slot), 1, proc, words);
        try self.setRelocations(slot_export, &.{.{ .offset = 0, .target = node, .addend = static_callable_header }});
        try self.drain();
        const reserved: Reserved = .{ .slot = slot, .node = node };
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.dictionaries.put(self.allocator, owned_key, reserved);
        return reserved;
    }

    fn ptrSize(self: *const StaticDescs) u32 {
        return self.width.bytes();
    }

    pub fn opaqueWordSlot(self: *StaticDescs) Allocator.Error!LIR.StaticDataId {
        return (try self.opaqueWord()).slot;
    }

    pub fn nullWordSlot(self: *StaticDescs) Allocator.Error!LIR.StaticDataId {
        if (self.null_word) |slot| return slot;
        const slot = try self.addSlot();
        _ = try self.addExport(try LirProgram.staticDataSymbolName(self.allocator, slot), self.ptrSize(), self.ptrSize(), slot);
        self.null_word = slot;
        return slot;
    }

    fn addSlot(self: *StaticDescs) Allocator.Error!LIR.StaticDataId {
        const id: LIR.StaticDataId = @fromBackingInt(@intCast(self.result.static_data_values.items.len));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = .opaque_ptr,
        });
        return id;
    }

    /// Append an export of `size` zero bytes and return its index.
    fn addExport(self: *StaticDescs, name: []u8, size: u32, alignment: u32, value_id: ?LIR.StaticDataId) Allocator.Error!ExportIndex {
        errdefer self.allocator.free(name);
        const bytes = try self.allocator.alloc(u8, size);
        @memset(bytes, 0);
        const index: ExportIndex = @intCast(self.exports.items.len);
        try self.exports.append(self.allocator, .{
            .symbol_name = name,
            .value_id = value_id,
            .bytes = bytes,
            .alignment = alignment,
            .is_global = false,
            .is_exported = false,
        });
        return index;
    }

    /// A slot whose value points at a fresh node of `node_size` bytes.
    fn addSlotWithNode(self: *StaticDescs, node_size: u32, node_alignment: u32) Allocator.Error!Reserved {
        const slot = try self.addSlot();
        const slot_export = try self.addExport(try LirProgram.staticDataSymbolName(self.allocator, slot), self.ptrSize(), self.ptrSize(), slot);
        const node = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, @backingInt(slot), 1), node_size, node_alignment, null);
        try self.setRelocations(slot_export, &.{.{ .offset = 0, .target = node }});
        return .{ .slot = slot, .node = node };
    }

    /// One pointer inside a node: at `offset`, the address of `target`.
    const Pointer = struct { offset: u32, target: ExportIndex, addend: u32 = 0 };

    fn setRelocations(self: *StaticDescs, owner: ExportIndex, pointers: []const Pointer) Allocator.Error!void {
        const relocations = try self.allocator.alloc(StaticDataRelocation, pointers.len);
        errdefer self.allocator.free(relocations);
        for (pointers, relocations) |pointer, *relocation| {
            relocation.* = .{
                .offset = pointer.offset,
                .target_symbol_name = self.exports.items[pointer.target].symbol_name,
                .target = .{ .data_symbol = @fromBackingInt(pointer.target) },
                .addend = pointer.addend,
            };
        }
        const item = &self.exports.items[owner];
        self.allocator.free(item.relocations);
        item.relocations = relocations;
    }

    fn program(self: *StaticDescs) *lower.Program {
        return @alignCast(@fieldParentPtr("static_descs", self));
    }

    /// Demand the operation `op` of the descriptor the descriptor word
    /// `word` names: a walker performs `op` on values it describes
    /// (design.md "Type Descriptors").
    pub fn demandWord(self: *StaticDescs, word: CaptureWord, op: DescOp) Allocator.Error!void {
        try self.demand(try self.wordKey(word), op);
    }

    /// Add `(key, op)` to the demand closure; `drainDemand` follows it.
    fn demand(self: *StaticDescs, key: Key, op: DescOp) Allocator.Error!void {
        const entry = try self.demanded.getOrPut(self.allocator, key);
        if (!entry.found_existing) entry.value_ptr.* = .empty;
        if (entry.value_ptr.contains(op)) return;
        entry.value_ptr.insert(op);
        try self.demand_queue.append(self.allocator, .{ .key = key, .op = op });
    }

    /// Follow every queued demand to the descriptors and override callables
    /// it reaches; whether there was any. An override callable built here
    /// reserves the tables and queues the workers its entry needs, which
    /// can bring further demand.
    pub fn drainDemand(self: *StaticDescs) Allocator.Error!bool {
        if (self.demand_queue.items.len == 0) return false;
        while (self.demand_queue.pop()) |item| try self.followDemand(item.key, item.op);
        return true;
    }

    /// The descriptors a walker performing `op` on a value `key` describes
    /// reads next, each demanded in turn, as `boxy_runtime.walk` reads them:
    /// a nominal type's override for `op` ends the walk there; a nominal
    /// type without one continues into its backing, except that inspection
    /// prints an opaque type without one as opaque; a record, tuple, tag
    /// payload, list item, box payload, or recursion box continues into its
    /// components; a function value ends it; a SIMD vector inspects
    /// through its `to_inspect`.
    fn followDemand(self: *StaticDescs, key: Key, op: DescOp) Allocator.Error!void {
        const ty = key.ty;
        if (op == .list_item) {
            const layouts = self.layouts.layouts;
            self.list_callbacks = self.list_callbacks or key.recursive_box or
                layouts.layoutContainsRefcounted(layouts.getLayout(try self.layouts.layoutOf(ty)));
            return;
        }
        if (!key.recursive_box) {
            switch (self.store.get(ty)) {
                .primitive => |primitive| return switch (primitive) {
                    .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => if (op == .inspect) {
                        _ = try self.overrideCallable(key, op) orelse types.invariant("a SIMD vector type has no to_inspect");
                    },
                    .f32, .f64 => self.inspect_float = self.inspect_float or op == .inspect,
                    .dec => self.inspect_dec = self.inspect_dec or op == .inspect,
                    .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128 => {},
                },
                .empty_record, .function => return,
                .box => |payload| if (self.store.isErasedBoxPayload(payload)) return,
                .nominal => |nominal| {
                    if (nominal.builtin == .bool) return;
                    if (try self.overrideCallable(key, op) != null) return;
                    if (op == .inspect and nominal.is_opaque) return;
                    const backing = try self.layouts.converter.backing(ty);
                    return try self.demand(.{ .ty = backing, .recursive_box = false, .scope = try self.restrictScope(key.scope, backing) }, op);
                },
                .list, .record, .tuple, .tag_union => {},
                .variable => types.invariant("a type variable reached descriptor demand"),
            }
        }
        const shape = try self.shapeOf(key);
        defer shape.deinit(self.allocator);
        switch (shape) {
            .list, .box, .recursive_box => |child| try self.demand(child, op),
            .record, .tuple => |fields| for (fields) |field| {
                if (!field.padding) try self.demand(field.key, op);
            },
            .tag_union => |tag_union| for (tag_union.variants) |variant| try self.demand(variant.payload, op),
            .leaf, .bool_, .nominal => types.invariant("a descriptor demand's structure disagrees with its type"),
        }
    }

    /// The override callable for `op` of the nominal or SIMD vector
    /// descriptor `key`, built and recorded for its `Methods` node, or null
    /// when it has none. Where the descriptor's override scope gives the
    /// type that method, it is that scope's callable; otherwise an
    /// immortal static callable of the method's dictionary entry, capturing
    /// the descriptors of the types the method's scheme takes.
    fn overrideCallable(self: *StaticDescs, key: Key, op: DescOp) Allocator.Error!?ExportIndex {
        const index = @backingInt(op);
        const owner = @backingInt((self.desc_slots.get(key) orelse types.invariant("a demanded descriptor was never reserved")).slot);
        const scoped: ?CaptureWord = if (self.scopedMethods(key.scope, key.ty)) |methods_words| methods_words[index] else null;
        const callable: ?ExportIndex = if (scoped) |word| switch (word) {
            .callable => |node| node,
            .desc, .scoped_desc, .table, .node, .zero, .int => types.invariant("an override scope's method is not a callable"),
        } else if ((try self.program().nominalOverrides(key.ty))[index]) |override| switch (override) {
            .procedure => |procedure| try self.staticCallable(owner, @as(u32, 4) + index, procedure),
            .local => types.invariant("a static descriptor's type holds a local-procedure override outside the override scope that supplies it"),
        } else null;
        const node = callable orelse return null;
        const entry = try self.method_callables.getOrPut(self.allocator, key);
        if (!entry.found_existing) entry.value_ptr.* = .{ null, null, null };
        entry.value_ptr[index] = node;
        return node;
    }

    /// Write the `Methods` node of each descriptor a demanded operation
    /// found an override in, holding exactly those overrides, and point
    /// the descriptor at it. Every other descriptor's `methods` is null.
    fn writeMethods(self: *StaticDescs) Allocator.Error!void {
        if (self.demand_queue.items.len != 0) types.invariant("static data was taken before the demand closure was complete");
        const desc_layout = desc_format.TypeDesc.layout(self.width);
        const methods_layout = desc_format.Methods.layout(self.width);
        const fields = [_]std.meta.FieldEnum(desc_format.Methods){ .is_eq, .to_hash, .to_inspect };
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        var entries = self.method_callables.iterator();
        while (entries.next()) |entry| {
            const reserved = self.desc_slots.get(entry.key_ptr.*).?;
            const methods = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, @backingInt(reserved.slot), 3), methods_layout.size, self.ptrSize(), null);
            try self.descriptor_nodes.append(self.allocator, .{ .index = methods, .kind = .methods });
            pointers.clearRetainingCapacity();
            inline for (fields, 0..) |field, index| {
                if (entry.value_ptr[index]) |node| try pointers.append(self.allocator, .{ .offset = methods_layout.of(field), .target = node, .addend = static_callable_header });
            }
            try self.setRelocations(methods, pointers.items);
            try self.appendRelocation(reserved.node, .{ .offset = desc_layout.of(.methods), .target = methods });
        }
        self.method_callables.clearRetainingCapacity();
    }

    /// Add one pointer to the relocations of `owner`.
    fn appendRelocation(self: *StaticDescs, owner: ExportIndex, pointer: Pointer) Allocator.Error!void {
        const item = &self.exports.items[owner];
        const relocations = try self.allocator.alloc(StaticDataRelocation, item.relocations.len + 1);
        @memcpy(relocations[0..item.relocations.len], item.relocations);
        relocations[item.relocations.len] = .{
            .offset = pointer.offset,
            .target_symbol_name = self.exports.items[pointer.target].symbol_name,
            .target = .{ .data_symbol = @fromBackingInt(pointer.target) },
            .addend = pointer.addend,
        };
        self.allocator.free(item.relocations);
        item.relocations = relocations;
    }

    /// Bytes before a static callable's payload: alignment padding, then the
    /// zero (static) refcount word immediately before the payload.
    const static_callable_header: u32 = @intCast(boxy_runtime.compiled.static_callable_header);

    /// One word a static callable or a type table holds: a descriptor of a
    /// closed type, one in an override scope, another static callable (a
    /// dictionary or literal thunk), a type table, an argument-record
    /// descriptor or a plan (`node`), a word no body reads, or a field's or
    /// variant's position (`int`), which only a type table holds.
    pub const CaptureWord = union(enum) {
        desc: TypeId,
        scoped_desc: struct { ty: TypeId, scope: ScopeId },
        callable: ExportIndex,
        table: ExportIndex,
        node: ExportIndex,
        zero,
        int: u32,
    };

    /// Mix `word` into `hasher`, as `captureWordsEqual` compares words.
    pub fn hashCaptureWord(hasher: *std.hash.Wyhash, word: CaptureWord) void {
        const tag: u32 = @backingInt(std.meta.activeTag(word));
        hasher.update(std.mem.asBytes(&tag));
        const operands: [2]u32 = switch (word) {
            .desc => |ty| .{ @backingInt(ty), 0 },
            .scoped_desc => |scoped| .{ @backingInt(scoped.ty), @backingInt(scoped.scope) },
            .callable, .table, .node => |node| .{ node, 0 },
            .zero => .{ 0, 0 },
            .int => |value| .{ value, 0 },
        };
        hasher.update(std.mem.asBytes(&operands));
    }

    /// Whether two words are the same word.
    pub fn captureWordsEqual(a: CaptureWord, b: CaptureWord) bool {
        return std.meta.eql(a, b);
    }

    /// An immortal erased callable of `override`'s entry, through
    /// `staticDictionaryGraph`.
    fn staticCallable(self: *StaticDescs, owner: u32, index: u32, override: @FieldType(lower.NominalOverride, "procedure")) Allocator.Error!ExportIndex {
        return try self.staticDictionaryGraph(owner, index, .{ .target = .{
            .target = override.target,
            .instance = .{ .bound = override.bound, .requirements = override.dicts },
        } }, override.entry);
    }

    /// The static dictionary in descriptor `owner` that crashes as `kind`.
    fn crashDictionary(self: *StaticDescs, owner: u32, module: types.ModuleIndex, kind: lower.CrashDictionary) Allocator.Error!ExportIndex {
        self.extra_nodes += 1;
        const program_ = self.program();
        const worker = program_.worker(try program_.crashDictionaryWorker(module, kind)).*;
        return try self.staticCallableOf(owner, 16 + self.extra_nodes, worker.proc, &.{});
    }

    /// The static dictionary of the closed requirement graph `root`
    /// (`Program.dictionaryGraph`): each target an immortal erased callable of
    /// its dictionary entry (`root_entry` for a target root, which may name
    /// another entry than the target's own), each resolved requirement a
    /// static callable of its structural or crashing method. A target's
    /// callable captures the type table of its entry at the descriptors of
    /// its scheme's types, then its dictionaries, then its literal thunks.
    ///
    /// Every callable is reserved before any is filled, so the dictionaries
    /// of a requirement that reaches itself capture one another. The graph is
    /// a function of its closed root, so it is emitted once per root: a
    /// dictionary capturing itself is the same static data wherever its root
    /// is asked for, and so are the tables keyed by it.
    pub fn staticDictionaryGraph(self: *StaticDescs, owner: u32, index: u32, root: lower.DictionaryRoot, root_entry: ?WorkerId) Allocator.Error!ExportIndex {
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try appendKeyWord(self.allocator, &key, @backingInt(collections.OptionalId(WorkerId).of(root_entry)));
        switch (root) {
            .requirement => |requirement| {
                try key.append(self.allocator, 0);
                try appendRequirementKey(self.allocator, &key, requirement);
            },
            .target => |target| {
                try key.append(self.allocator, 1);
                try appendKeyWord(self.allocator, &key, @backingInt(target.target));
                try appendKeyWord(self.allocator, &key, @intCast(target.instance.bound.len));
                for (target.instance.bound) |ty| try appendKeyWord(self.allocator, &key, @backingInt(ty));
                try appendKeyWord(self.allocator, &key, @intCast(target.instance.requirements.len));
                for (target.instance.requirements) |requirement| try appendRequirementKey(self.allocator, &key, requirement);
            },
        }
        if (self.dictionary_graphs.get(key.items)) |existing| return existing;

        const program_ = self.program();
        const graph = (try program_.dictionaryGraph(root)).nodes;
        const nodes = try self.allocator.alloc(ExportIndex, graph.len);
        defer self.allocator.free(nodes);
        const thunks = try self.allocator.alloc([]const WorkerId, graph.len);
        @memset(thunks, &.{});
        defer {
            for (thunks) |worker_thunks| self.allocator.free(worker_thunks);
            self.allocator.free(thunks);
        }
        const entries = try self.allocator.alloc(WorkerId, graph.len);
        defer self.allocator.free(entries);
        // A target precedes the entries it requires, so each node's module is known by
        // the time its requirements resolve; a requirement root's is its own.
        const modules = try self.allocator.alloc(types.ModuleIndex, graph.len);
        defer self.allocator.free(modules);
        switch (root) {
            .requirement => |requirement| modules[0] = requirement.module,
            .target => {},
        }
        for (graph, 0..) |node, position| {
            switch (node.kind) {
                .target => |target| {
                    entries[position] = if (position == 0 and root_entry != null) root_entry.? else try program_.targetEntry(target);
                    const entry = program_.worker(entries[position]).*;
                    modules[position] = entry.module;
                    for (target.children) |child| modules[child] = entry.module;
                    // Literal arguments follow the dictionaries: a static
                    // callable per literal thunk, capturing nothing
                    // (design.md "Literal Arguments").
                    thunks[position] = try program_.literalThunks(self.allocator, target.target, target.instance.bound);
                    const words: u32 = if (program_.inputCount(entries[position]) == 0) 0 else 1;
                    // Each node index past the slot's own names one callable.
                    const node_index: u32 = if (position == 0) index else blk: {
                        self.extra_nodes += 1;
                        break :blk 16 + self.extra_nodes;
                    };
                    nodes[position] = try self.reserveStaticCallable(owner, node_index, @intCast(words));
                },
                .resolved => |resolution| switch (resolution) {
                    .structural => |structural| {
                        self.extra_nodes += 1;
                        const structural_id = try program_.structuralWorker(modules[position], structural.method);
                        const worker = program_.worker(structural_id).*;
                        nodes[position] = try self.staticCallableOf(owner, 16 + self.extra_nodes, worker.proc, &.{.{ .table = (try self.table(structural_id, &.{.{ .desc = structural.over }})).node }});
                    },
                    .crash => |kind| nodes[position] = try self.crashDictionary(owner, modules[position], kind),
                    // The method needs one only a use's evidence names. A
                    // dispatch that performs it takes the method from that
                    // evidence, in the descriptor's override scope, so
                    // nothing calls it through this descriptor (design.md
                    // "Derived Comparison Evidence").
                    .evidence_only => nodes[position] = try self.crashDictionary(owner, modules[position], .checked_error),
                    .scope_variable => types.invariant("a closed requirement graph names a scope variable"),
                    .target, .callable_eval => types.invariant("a dictionary's target requirement is not a resolved node"),
                },
                .shared => |head| nodes[position] = nodes[head],
            }
        }
        // A target's dictionary, at the callable type its requirement names:
        // an adapter around the target's entry where the two store the
        // method's signature differently (`Program.storageDifference`), as
        // a body's dictionary of the same requirement is adapted.
        const adapted = try self.allocator.alloc(ExportIndex, graph.len);
        defer self.allocator.free(adapted);
        for (graph, adapted, 0..) |node, *adapted_node, position| {
            adapted_node.* = nodes[position];
            const requirement = node.requirement orelse continue;
            const target = switch (node.kind) {
                .target => |target| target,
                .shared => |head| graph[head].kind.target,
                .resolved => continue,
            };
            const own_ty = try program_.substitute(self.allocator, try program_.targetFormal(target), target.instance.bound);
            switch (try program_.storageDifference(own_ty, requirement.callable)) {
                .none => {},
                .function => {
                    // The adapter is in the target's variables: it captures
                    // the dictionary, then its table at their descriptors.
                    const adapter = try program_.adapterWorker(target.target, own_ty, requirement.callable);
                    const descs = try self.allocator.alloc(CaptureWord, target.instance.bound.len);
                    defer self.allocator.free(descs);
                    for (descs, target.instance.bound) |*desc, ty| desc.* = .{ .desc = ty };
                    var words: std.ArrayList(CaptureWord) = .empty;
                    defer words.deinit(self.allocator);
                    try words.append(self.allocator, .{ .callable = nodes[position] });
                    if (descs.len != 0) try words.append(self.allocator, .{ .table = (try self.table(adapter, descs)).node });
                    self.extra_nodes += 1;
                    adapted_node.* = try self.staticCallableOf(owner, 16 + self.extra_nodes, program_.worker(adapter).proc, words.items);
                },
                .rows => types.invariant("two callable types of a dictionary differ outside the signature of the function it is"),
            }
        }
        for (graph, 0..) |node, position| {
            const target = switch (node.kind) {
                .target => |target| target,
                .resolved, .shared => continue,
            };
            var words: std.ArrayList(CaptureWord) = .empty;
            defer words.deinit(self.allocator);
            for (target.instance.bound) |ty| try words.append(self.allocator, .{ .desc = ty });
            for (target.children) |child| try words.append(self.allocator, .{ .callable = adapted[child] });
            for (thunks[position]) |thunk| {
                self.extra_nodes += 1;
                const callable = try self.staticCallableOf(owner, 16 + self.extra_nodes, program_.worker(thunk).proc, &.{});
                try words.append(self.allocator, .{ .callable = callable });
            }
            const proc = program_.worker(entries[position]).proc;
            if (words.items.len == 0) {
                try self.fillStaticCallable(nodes[position], proc, &.{});
            } else {
                const entry_table = try self.table(entries[position], words.items);
                try self.fillStaticCallable(nodes[position], proc, &.{.{ .table = entry_table.node }});
            }
        }
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.dictionary_graphs.put(self.allocator, owned_key, adapted[0]);
        return adapted[0];
    }

    /// A static callable's export, sized for `word_count` capture words.
    fn reserveStaticCallable(self: *StaticDescs, owner: u32, index: u32, word_count: u32) Allocator.Error!ExportIndex {
        const size = static_callable_header + self.staticCallableCaptureOffset() + word_count * self.ptrSize();
        return try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, owner, index), size, static_callable_header, null);
    }

    fn staticCallableCaptureOffset(self: *const StaticDescs) u32 {
        return builtins.erased_callable.captureOffset(self.ptrSize());
    }

    fn staticCallableOf(self: *StaticDescs, owner: u32, index: u32, proc: LIR.LirProcSpecId, words: []const CaptureWord) Allocator.Error!ExportIndex {
        const node = try self.reserveStaticCallable(owner, index, @intCast(words.len));
        try self.fillStaticCallable(node, proc, words);
        return node;
    }

    fn fillStaticCallable(self: *StaticDescs, node: ExportIndex, proc: LIR.LirProcSpecId, words: []const CaptureWord) Allocator.Error!void {
        const known = try self.callable_procs.getOrPut(self.allocator, node);
        if (known.found_existing and known.value_ptr.* != proc) types.invariant("a static callable was reserved for another procedure");
        known.value_ptr.* = proc;
        if (self.retain_captures) {
            const owned = try self.allocator.dupe(CaptureWord, words);
            errdefer self.allocator.free(owned);
            const entry = try self.captured_callables.getOrPut(self.allocator, node);
            if (entry.found_existing) types.invariant("an immutable callable was filled twice");
            entry.value_ptr.* = .{ .identity = self.result.store.getProcSpecImmediate(proc).identity, .words = owned };
        }
        const ptr = self.ptrSize();
        const capture_offset = self.staticCallableCaptureOffset();
        writeU32(@constCast(self.exports.items[node].bytes), static_callable_header + 3 * ptr, @as(u32, @intCast(words.len)) * ptr);
        var relocation_count: usize = 1;
        for (words) |word| switch (word) {
            .zero => {},
            .int => types.invariant("a static callable captures a field's or variant's position"),
            .desc, .scoped_desc, .callable, .table, .node => relocation_count += 1,
        };
        const relocations = try self.allocator.alloc(StaticDataRelocation, relocation_count);
        errdefer self.allocator.free(relocations);
        relocations[0] = .{
            .offset = static_callable_header,
            // The procedure's identity names it, whatever id compaction
            // later gives it.
            .target_symbol_name = try self.result.store.getProcSpecImmediate(proc).identity.symbolName(self.allocator),
            .owns_target_symbol_name = true,
            .kind = .function_pointer,
            .procedure = .some(proc),
            .callable_capture_offset = .some(capture_offset),
        };
        var next: usize = 1;
        for (words, 0..) |word, position| {
            const target = try self.wordTarget(word) orelse continue;
            relocations[next] = .{
                .offset = static_callable_header + capture_offset + @as(u32, @intCast(position)) * ptr,
                .target_symbol_name = self.exports.items[target.node].symbol_name,
                .target = .{ .data_symbol = @fromBackingInt(target.node) },
                .addend = target.addend,
            };
            next += 1;
        }
        self.exports.items[node].relocations = relocations;
    }

    /// Only names entries point here, so a label needs no LIR value slot.
    fn nameNode(self: *StaticDescs, name: NameId) Allocator.Error!ExportIndex {
        if (self.name_nodes.get(name)) |existing| return existing;
        const text = self.store.nameText(name);
        self.extra_nodes += 1;
        const node = try self.addExport(
            try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes),
            desc_format.Name.size(text),
            @alignOf(desc_format.Name),
            null,
        );
        desc_format.Name.write(@constCast(self.exports.items[node].bytes), text);
        try self.name_nodes.put(self.allocator, name, node);
        return node;
    }

    fn reserveDescriptor(self: *StaticDescs, key: Key) Allocator.Error!Reserved {
        if (self.desc_slots.get(key)) |existing| return existing;
        const reserved = try self.addDescriptor(false);
        try self.desc_slots.put(self.allocator, key, reserved);
        try self.pending.append(self.allocator, .{ .key = key, .node = reserved.node });
        return reserved;
    }

    fn drain(self: *StaticDescs) Allocator.Error!void {
        while (self.pending.pop()) |item| {
            defer self.allocator.free(item.omit);
            try self.fill(item);
        }
    }

    /// The descriptor of the rest of an open row's record (design.md
    /// "Resources Over Layouts"): the descriptor of the record `word`
    /// describes with the fields `names` its row names as padding. The rest
    /// is the record's own bytes, so its descriptor reads exactly the
    /// record's remaining fields, each stored as the record stores it.
    pub fn restDescriptor(self: *StaticDescs, word: CaptureWord, names: []const NameId) Allocator.Error!ExportIndex {
        const described: TypeId, const scope: ScopeId = switch (word) {
            .desc => |ty| .{ ty, .none },
            .scoped_desc => |scoped| .{ scoped.ty, scoped.scope },
            .callable, .table, .node, .zero, .int => types.invariant("a rest descriptor's record word is not a descriptor"),
        };
        // A nominal over a record stores its backing record's bytes.
        const ty = try self.peelNominals(described);
        switch (self.store.get(ty)) {
            .record => {},
            // A row naming no fields over the empty record: the rest is the
            // whole empty record.
            .empty_record => {
                if (names.len != 0) types.invariant("an empty record's rest omits named fields");
                return (try self.reserveDescriptor(.{ .ty = ty, .recursive_box = false, .scope = try self.restrictScope(scope, ty) })).node;
            },
            .primitive, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => types.invariant("a rest descriptor's record is not a record"),
        }
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try appendKeyWord(self.allocator, &key, @backingInt(ty));
        try appendKeyWord(self.allocator, &key, @backingInt(scope));
        for (names) |name| try appendKeyWord(self.allocator, &key, @backingInt(name));
        if (self.rest_descs.get(key.items)) |existing| return existing;
        const reserved = try self.addDescriptor(false);
        const pending_key: Key = .{ .ty = ty, .recursive_box = false, .scope = try self.restrictScope(scope, ty) };
        const omit = try self.allocator.dupe(NameId, names);
        self.pending.append(self.allocator, .{ .key = pending_key, .node = reserved.node, .omit = omit }) catch |err| {
            self.allocator.free(omit);
            return err;
        };
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.rest_descs.put(self.allocator, owned_key, reserved.node);
        return reserved.node;
    }

    /// The descriptor node of a component stored at `committed`, in the
    /// part of the containing descriptor's override scope `scope_id` its
    /// reach names: the component type's own descriptor, or the recursion
    /// box around it when the committed layout boxed a component the type
    /// does not box.
    fn componentNode(self: *StaticDescs, ty: TypeId, committed: layout.Idx, scope_id: ScopeId) Allocator.Error!ExportIndex {
        return (try self.reserveDescriptor(.{
            .ty = ty,
            .recursive_box = try self.layouts.isRecursionBox(committed, ty),
            .scope = try self.restrictScope(scope_id, ty),
        })).node;
    }

    /// The header fields of a descriptor `writeHeader` writes besides those
    /// its committed layout gives.
    const Header = struct {
        kind: desc_format.Kind,
        scalar: desc_format.Scalar = .u8,
        flags: desc_format.Flags,
        count: u32 = 0,
        discriminant_offset: u32 = 0,
        discriminant_size: u32 = 0,
    };

    /// Write the header of descriptor `node`, whose committed layout is
    /// `committed_layout`.
    fn writeHeader(self: *StaticDescs, node: ExportIndex, committed_layout: layout.Layout, header: Header) void {
        const desc_layout = desc_format.TypeDesc.layout(self.width);
        const size_align = self.layouts.layouts.layoutSizeAlign(committed_layout);
        const bytes = @constCast(self.exports.items[node].bytes);
        writeU32(bytes, desc_layout.of(.size), size_align.size);
        writeU32(bytes, desc_layout.of(.alignment), @intCast(size_align.alignment.toByteUnits()));
        bytes[desc_layout.of(.kind)] = @backingInt(header.kind);
        bytes[desc_layout.of(.scalar)] = @backingInt(header.scalar);
        bytes[desc_layout.of(.sort_key)] = @backingInt(committed_layout.sortKey());
        bytes[desc_layout.of(.flags)] = @bitCast(header.flags);
        writeU32(bytes, desc_layout.of(.count), header.count);
        writeU32(bytes, desc_layout.of(.discriminant_offset), header.discriminant_offset);
        writeU32(bytes, desc_layout.of(.discriminant_size), header.discriminant_size);
    }

    fn fill(self: *StaticDescs, item: Pending) Allocator.Error!void {
        const desc_layout = desc_format.TypeDesc.layout(self.width);
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);

        if (item.key.recursive_box) {
            const payload = (try self.reserveDescriptor(.{ .ty = item.key.ty, .recursive_box = false, .scope = item.key.scope })).node;
            const bytes = @constCast(self.exports.items[item.node].bytes);
            writeU32(bytes, desc_layout.of(.size), self.ptrSize());
            writeU32(bytes, desc_layout.of(.alignment), self.ptrSize());
            bytes[desc_layout.of(.kind)] = @backingInt(desc_format.Kind.recursive_box);
            bytes[desc_layout.of(.sort_key)] = @backingInt(layout.SortKey.pointer);
            bytes[desc_layout.of(.flags)] = @bitCast(desc_format.Flags{ .contains_refcounted = true });
            try pointers.append(self.allocator, .{ .offset = desc_layout.of(.child), .target = payload });
            return try self.setRelocations(item.node, pointers.items);
        }

        const ty = item.key.ty;
        const scope_id = item.key.scope;
        const committed = try self.layouts.layoutOf(ty);
        const layouts = self.layouts.layouts;
        const committed_layout = layouts.getLayout(committed);
        var kind: desc_format.Kind = undefined;
        var scalar: desc_format.Scalar = .u8;
        var count: u32 = 0;
        var discriminant_offset: u32 = 0;
        var discriminant_size: u32 = 0;
        var flags: desc_format.Flags = .{
            .contains_refcounted = layouts.layoutContainsRefcounted(committed_layout),
        };

        switch (self.store.get(ty)) {
            .primitive => |primitive| switch (primitive) {
                .bool => {
                    kind = .bool;
                    discriminant_size = 1;
                },
                .str => kind = .str,
                .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => {
                    kind = .scalar;
                    scalar = scalarOf(primitive);
                },
            },
            .empty_record => kind = .record,
            .function => kind = .erased_callable,
            .list => |elem| {
                kind = .list;
                const elem_layout = switch (committed_layout.tag) {
                    .list => committed_layout.getIdx(),
                    .scalar, .box, .box_of_zst, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .hole, .dynamic => try self.layouts.layoutOf(elem),
                };
                try pointers.append(self.allocator, .{ .offset = desc_layout.of(.child), .target = try self.componentNode(elem, elem_layout, scope_id) });
            },
            // `Box(function)` is the function's erased callable, with the
            // function as its child so the value still inspects as a box.
            .box => |payload| if (self.store.isErasedBoxPayload(payload)) {
                kind = .erased_callable;
                try pointers.append(self.allocator, .{ .offset = desc_layout.of(.child), .target = (try self.reserveDescriptor(.{ .ty = payload, .recursive_box = false })).node });
            } else {
                kind = .box;
                const payload_layout = switch (committed_layout.tag) {
                    .box => committed_layout.getIdx(),
                    .scalar, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .hole, .dynamic => try self.layouts.layoutOf(payload),
                };
                try pointers.append(self.allocator, .{ .offset = desc_layout.of(.child), .target = try self.componentNode(payload, payload_layout, scope_id) });
            },
            .record => |record| {
                kind = .record;
                flags.declared_order = record.declared.get() != null;
                const fields = try self.allocator.dupe(types.Field, self.store.fieldSpan(record.fields));
                defer self.allocator.free(fields);
                const storage = try self.layouts.recordStorage(record);
                defer self.allocator.free(storage);
                count = @intCast(storage.len);
                // A rest descriptor reads the fields its row names as padding.
                const omitted = try self.allocator.alloc(bool, storage.len);
                defer self.allocator.free(omitted);
                @memset(omitted, false);
                for (fields, omitted[0..fields.len]) |field, *omit| omit.* = std.mem.findScalar(NameId, item.omit, field.name) != null;
                if (item.omit.len != 0) flags.contains_refcounted = try self.anyRefcountedField(storage[0..fields.len], omitted[0..fields.len]);
                try self.fillFields(item.node, &pointers, committed_layout, .{ .types = storage, .scope = scope_id }, fields.len, if (record.declared.get()) |declared| self.store.declaredSlots(declared) else null, omitted);
            },
            .tuple => |items_span| {
                kind = .tuple;
                const items = try self.allocator.dupe(TypeId, self.store.span(items_span));
                defer self.allocator.free(items);
                count = @intCast(items.len);
                try self.fillFields(item.node, &pointers, committed_layout, .{ .types = items, .scope = scope_id }, null, null, &.{});
            },
            .tag_union => |tag_union| {
                kind = .tag_union;
                flags.presence_slot = self.layouts.presenceSlotPayload(ty) != null;
                const tags = try self.allocator.dupe(types.Tag, self.store.tagSpan(tag_union.tags));
                defer self.allocator.free(tags);
                count = @intCast(tags.len);
                if (committed_layout.tag == .tag_union) {
                    const info = layouts.getTagUnionInfo(committed_layout);
                    discriminant_offset = info.discriminant_offset;
                    discriminant_size = info.data.discriminant_size;
                }
                try self.fillVariants(item.node, &pointers, committed_layout, tags, scope_id);
            },
            .nominal => |nominal| {
                if (nominal.builtin == .bool) {
                    kind = .bool;
                    discriminant_size = 1;
                } else {
                    kind = .nominal;
                    flags.inspect_opaque = nominal.is_opaque;
                    const backing = try self.layouts.converter.backing(ty);
                    const backing_node = (try self.reserveDescriptor(.{ .ty = backing, .recursive_box = false, .scope = try self.restrictScope(scope_id, backing) })).node;
                    try pointers.append(self.allocator, .{ .offset = desc_layout.of(.child), .target = backing_node });
                }
            },
            .variable => types.invariant("a type variable reached static descriptor emission"),
        }

        self.writeHeader(item.node, committed_layout, .{
            .kind = kind,
            .scalar = scalar,
            .flags = flags,
            .count = count,
            .discriminant_offset = discriminant_offset,
            .discriminant_size = discriminant_size,
        });
        try self.setRelocations(item.node, pointers.items);
    }

    /// The components of a record, tuple, or argument record, by storage
    /// index: `leading` pointer-sized words no reference counting reads,
    /// then a slot of each of `types`, in the override scope `scope`.
    const Components = struct {
        leading: u32 = 0,
        types: []const TypeId,
        scope: ScopeId,

        fn len(self: Components) usize {
            return self.leading + self.types.len;
        }
    };

    /// The descriptor node of component `index` of `components`, stored at
    /// `committed`.
    fn componentAt(self: *StaticDescs, components: Components, index: usize, committed: layout.Idx) Allocator.Error!ExportIndex {
        if (index < components.leading) return (try self.opaqueWord()).node;
        return try self.componentNode(components.types[index - components.leading], committed, components.scope);
    }

    /// The `Field` entries of a record or tuple, in the committed layout's
    /// memory order. `named_count` is a record's number of fields, null for
    /// a tuple or an argument record; `components` holds a slot for each
    /// field by storage index, and past them the slots of a padded record's
    /// unnamed fields, which `declared` orders.
    fn fillFields(
        self: *StaticDescs,
        owner: ExportIndex,
        pointers: *std.ArrayList(Pointer),
        committed_layout: layout.Layout,
        components: Components,
        named_count: ?usize,
        declared: ?[]const u32,
        omitted: []const bool,
    ) Allocator.Error!void {
        const storage_len = components.len();
        if (storage_len == 0) return;
        const layouts = self.layouts.layouts;
        const field_layout = desc_format.Field.layout(self.width);
        var refcounted_count: u32 = 0;
        if (committed_layout.tag == .struct_) {
            const struct_idx = committed_layout.getStruct().idx;
            const memory_count = layouts.getStructData(struct_idx).fields.count;
            var position: u32 = 0;
            while (position < memory_count) : (position += 1) {
                const field = layouts.getStructField(struct_idx, position);
                if (!isPadding(field.is_padding, omitted, field.index) and layouts.layoutContainsRefcounted(layouts.getLayout(field.layout))) refcounted_count += 1;
            }
        }
        const fields_size = field_layout.size * @as(u32, @intCast(storage_len));
        const trailer_size = if (refcounted_count == 0) 0 else (refcounted_count + 1) * @sizeOf(u32);
        const owner_slot = self.slotOfNode(owner);
        const entries = try self.addExport(
            try LirProgram.staticDataNodeSymbolName(self.allocator, @backingInt(owner_slot), 2),
            fields_size + trailer_size,
            field_layout.alignment,
            null,
        );
        try self.descriptor_nodes.append(self.allocator, .{ .index = entries, .kind = .fields });
        var entry_pointers: std.ArrayList(Pointer) = .empty;
        defer entry_pointers.deinit(self.allocator);
        if (refcounted_count != 0) writeU32(@constCast(self.exports.items[entries].bytes), fields_size, refcounted_count);
        var next_refcounted: u32 = 1;
        if (committed_layout.tag == .struct_) {
            const struct_idx = committed_layout.getStruct().idx;
            const memory_count = layouts.getStructData(struct_idx).fields.count;
            if (memory_count != storage_len) types.invariant("a record's committed layout disagrees with its field count");
            var position: u32 = 0;
            while (position < memory_count) : (position += 1) {
                const field = layouts.getStructField(struct_idx, position);
                const base_offset = position * field_layout.size;
                const bytes = @constCast(self.exports.items[entries].bytes);
                writeU32(bytes, base_offset + field_layout.of(.field_index), field.index);
                writeU32(bytes, base_offset + field_layout.of(.offset), layouts.getStructFieldOffset(struct_idx, position));
                const is_padding = isPadding(field.is_padding, omitted, field.index);
                writeU32(bytes, base_offset + field_layout.of(.is_padding), @intFromBool(is_padding));
                if (!is_padding and layouts.layoutContainsRefcounted(layouts.getLayout(field.layout))) {
                    writeU32(bytes, fields_size + next_refcounted * @sizeOf(u32), position);
                    next_refcounted += 1;
                }
                // The entry at memory position `field.index` names this slot.
                writeU32(bytes, field.index * field_layout.size + field_layout.of(.field_slot), position);
                try entry_pointers.append(self.allocator, .{ .offset = base_offset + field_layout.of(.desc), .target = try self.componentAt(components, field.index, field.layout) });
            }
        } else {
            // Every field is zero-sized: each sits at offset 0, in checked
            // field order or in the order its declaration gives.
            for (0..storage_len) |position| {
                const index: usize = if (declared) |slots| slots[position] else position;
                const base_offset: u32 = @as(u32, @intCast(position)) * field_layout.size;
                const bytes = @constCast(self.exports.items[entries].bytes);
                writeU32(bytes, base_offset + field_layout.of(.field_index), @intCast(index));
                writeU32(bytes, @as(u32, @intCast(index)) * field_layout.size + field_layout.of(.field_slot), @intCast(position));
                const is_padding = isPadding(if (named_count) |count| index >= count else false, omitted, @intCast(index));
                writeU32(bytes, base_offset + field_layout.of(.is_padding), @intFromBool(is_padding));
                const committed: layout.Idx = if (index < components.leading) .opaque_ptr else try self.layouts.layoutOf(components.types[index - components.leading]);
                try entry_pointers.append(self.allocator, .{ .offset = base_offset + field_layout.of(.desc), .target = try self.componentAt(components, index, committed) });
            }
        }
        try self.setRelocations(entries, entry_pointers.items);
        try pointers.append(self.allocator, .{ .offset = desc_format.TypeDesc.layout(self.width).of(.entries), .target = entries });
    }

    /// Whether a field entry is padding: a padded record's unnamed field, or
    /// one a rest descriptor omits.
    fn isPadding(padding: bool, omitted: []const bool, index: u32) bool {
        return padding or (index < omitted.len and omitted[index]);
    }

    /// Whether a record's named field other than those `omitted` holds a
    /// reference count. A padded record's unnamed fields are padding, which
    /// reference counting never visits.
    fn anyRefcountedField(self: *StaticDescs, storage: []const TypeId, omitted: []const bool) Allocator.Error!bool {
        for (storage, omitted) |ty, omit| {
            if (omit) continue;
            if (self.layouts.layouts.layoutContainsRefcounted(self.layouts.layouts.getLayout(try self.layouts.layoutOf(ty)))) return true;
        }
        return false;
    }

    fn fillVariants(
        self: *StaticDescs,
        owner: ExportIndex,
        pointers: *std.ArrayList(Pointer),
        committed_layout: layout.Layout,
        tags: []const types.Tag,
        scope_id: ScopeId,
    ) Allocator.Error!void {
        if (tags.len == 0) return;
        const layouts = self.layouts.layouts;
        const variant_layout = desc_format.Variant.layout(self.width);
        const owner_slot = self.slotOfNode(owner);
        const entries = try self.addExport(
            try LirProgram.staticDataNodeSymbolName(self.allocator, @backingInt(owner_slot), 2),
            variant_layout.size * @as(u32, @intCast(tags.len)),
            variant_layout.alignment,
            null,
        );
        try self.descriptor_nodes.append(self.allocator, .{ .index = entries, .kind = .variants });
        var entry_pointers: std.ArrayList(Pointer) = .empty;
        defer entry_pointers.deinit(self.allocator);
        const zst = try self.store.emptyRecord();
        for (tags, 0..) |tag, index| {
            const payloads = try self.allocator.dupe(TypeId, self.store.span(tag.payloads));
            defer self.allocator.free(payloads);
            const payload_ty = (try self.layouts.tagPayload(payloads)) orelse zst;
            const payload_layout = if (committed_layout.tag == .tag_union)
                layouts.getTagUnionInfo(committed_layout).variants.get(index).payload_layout
            else
                try self.layouts.layoutOf(payload_ty);
            const base_offset: u32 = @as(u32, @intCast(index)) * variant_layout.size;
            const bytes = @constCast(self.exports.items[entries].bytes);
            writeU32(bytes, base_offset + variant_layout.of(.discriminant), @intCast(index));
            writeU32(bytes, base_offset + variant_layout.of(.payload_count), @intCast(payloads.len));
            try entry_pointers.append(self.allocator, .{ .offset = base_offset + variant_layout.of(.payload), .target = try self.componentNode(payload_ty, payload_layout, scope_id) });
        }
        try self.setRelocations(entries, entry_pointers.items);
        try pointers.append(self.allocator, .{ .offset = desc_format.TypeDesc.layout(self.width).of(.entries), .target = entries });
    }

    // -- Names blocks --
    //
    // A type's labels and tag names are its names block (`desc_format.Names`),
    // parallel to its descriptor, which only an inspection reads: a body that
    // prints a value reads its type's block, and nothing else references one,
    // so a program that prints no value of a type emits none of its names.

    /// The names block word of the type the descriptor word `word`
    /// describes: a node, or the null word for a type with no label in its
    /// reach.
    pub fn namesWord(self: *StaticDescs, word: CaptureWord) Allocator.Error!CaptureWord {
        const key = try self.wordKey(word);
        const block = try self.namesBlock(.{ .ty = key.ty, .recursive_box = key.recursive_box });
        return if (block) |node| .{ .node = node } else .zero;
    }

    /// The names block of descriptor `key`, reserved before the blocks of its
    /// components so a recursive type's block reaches itself; null for a
    /// type with no label in its reach. Fill through a worklist so nesting
    /// depth never becomes native call depth.
    fn namesBlock(self: *StaticDescs, key: Key) Allocator.Error!?ExportIndex {
        var pending: std.ArrayList(Key) = .empty;
        defer pending.deinit(self.allocator);
        const root = try self.reserveNamesBlock(key, &pending);
        while (pending.pop()) |next| try self.fillNamesBlock(next, &pending);
        return root;
    }

    fn reserveNamesBlock(self: *StaticDescs, key: Key, pending: *std.ArrayList(Key)) Allocator.Error!?ExportIndex {
        if (self.names_blocks.get(key)) |known| return known;
        if (!try self.reachesLabel(key)) {
            try self.names_blocks.put(self.allocator, key, null);
            return null;
        }
        const names_layout = desc_format.Names.layout(self.width);
        self.extra_nodes += 1;
        const node = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes), names_layout.size, names_layout.alignment, null);
        try self.names_blocks.put(self.allocator, key, node);
        try pending.append(self.allocator, key);
        return node;
    }

    fn fillNamesBlock(self: *StaticDescs, key: Key, pending: *std.ArrayList(Key)) Allocator.Error!void {
        const node = self.names_blocks.get(key).?.?;
        const names_layout = desc_format.Names.layout(self.width);
        const shape = try self.shapeOf(key);
        defer shape.deinit(self.allocator);
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        switch (shape) {
            .leaf, .bool_ => types.invariant("a type without labels was given a names block"),
            .list, .box, .recursive_box, .nominal => |child| if (try self.reserveNamesBlock(child, pending)) |target| {
                try pointers.append(self.allocator, .{ .offset = names_layout.of(.child), .target = target });
            },
            .record, .tuple => |fields| {
                const labels = try self.allocator.alloc(OptionalName, fields.len);
                defer self.allocator.free(labels);
                const keys = try self.allocator.alloc(Key, fields.len);
                defer self.allocator.free(keys);
                for (fields, labels, keys) |field, *label, *child| {
                    label.* = .of(field.name);
                    child.* = field.key;
                }
                if (try self.namesEntries(labels, keys, pending)) |entries| try pointers.append(self.allocator, .{ .offset = names_layout.of(.entries), .target = entries });
            },
            .tag_union => |tag_union| {
                const labels = try self.allocator.alloc(OptionalName, tag_union.variants.len);
                defer self.allocator.free(labels);
                const keys = try self.allocator.alloc(Key, tag_union.variants.len);
                defer self.allocator.free(keys);
                for (tag_union.variants, labels, keys) |variant, *label, *child| {
                    label.* = .some(variant.name);
                    child.* = variant.payload;
                }
                if (try self.namesEntries(labels, keys, pending)) |entries| try pointers.append(self.allocator, .{ .offset = names_layout.of(.entries), .target = entries });
            },
        }
        try self.setRelocations(node, pointers.items);
    }

    /// The `NamesEntry` array of a names block: each component's label and
    /// its type's names block.
    fn namesEntries(self: *StaticDescs, labels: []const OptionalName, keys: []const Key, pending: *std.ArrayList(Key)) Allocator.Error!?ExportIndex {
        if (labels.len == 0) return null;
        const entry_layout = desc_format.NamesEntry.layout(self.width);
        self.extra_nodes += 1;
        const entries = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes), @as(u32, @intCast(labels.len)) * entry_layout.size, entry_layout.alignment, null);
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        for (labels, keys, 0..) |label, key, index| {
            const base_offset = @as(u32, @intCast(index)) * entry_layout.size;
            if (label.get()) |name| try pointers.append(self.allocator, .{ .offset = base_offset + entry_layout.of(.label), .target = try self.nameNode(name) });
            if (try self.reserveNamesBlock(key, pending)) |block| try pointers.append(self.allocator, .{ .offset = base_offset + entry_layout.of(.names), .target = block });
        }
        try self.setRelocations(entries, pointers.items);
        return entries;
    }

    /// Whether a record field or a tag is in the reach of descriptor `key`.
    fn reachesLabel(self: *StaticDescs, root: Key) Allocator.Error!bool {
        if (self.label_reachability == null) self.label_reachability = LabelWalk.init(self.allocator, self);
        const walk = &self.label_reachability.?;
        // Queries retain no active frames, so moving the enclosing producer
        // between queries does not leave its context pointing at the old owner.
        walk.context = self;
        return try walk.visit(root);
    }

    /// Edges of the label predicate for the shared SCC reachability walker.
    /// A type node's label meaning never changes as the type store grows.
    pub fn visit(self: *StaticDescs, children: anytype, key: Key) Allocator.Error!?bool {
        const shape = try self.shapeOf(key);
        defer shape.deinit(self.allocator);
        switch (shape) {
            .leaf, .bool_ => return false,
            .list, .box, .recursive_box, .nominal => |child| try children.add(child),
            .record, .tuple => |fields| {
                for (fields) |field| if (field.name != null) return true;
                for (fields) |field| try children.add(field.key);
            },
            .tag_union => |tag_union| return tag_union.variants.len != 0,
        }
        return null;
    }

    // -- Positions and plans --
    //
    // A generic body reaches a field or variant of an open row by the
    // position the instantiation's type gives it, and converts or updates a
    // value by a plan built from the two closed types (design.md "Type
    // Tables", "Coercion Plans"). Names are compared here, at compile time,
    // and never by the code these words drive.

    /// `ty` with its nominal wrappers peeled, as `compiled.backing` peels a
    /// descriptor's.
    fn peelNominals(self: *StaticDescs, ty: TypeId) Allocator.Error!TypeId {
        var current = ty;
        while (self.store.get(current) == .nominal) current = try self.layouts.converter.backing(current);
        return current;
    }

    /// The discriminant of the tag `name` of the fixed-row tag union `ty`
    /// (through nominal wrappers): its position among the union's tags,
    /// which is its variant's position in the union's descriptor.
    pub fn variantPosition(self: *StaticDescs, ty: TypeId, name: NameId) Allocator.Error!u32 {
        const union_ty = try self.peelNominals(ty);
        const tags = switch (self.store.get(union_ty)) {
            .tag_union => |tag_union| self.store.tagSpan(tag_union.tags),
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => types.invariant("a variant position is asked of a type that is not a tag union"),
        };
        var found: ?u32 = null;
        for (tags, 0..) |tag, index| {
            if (tag.name != name) continue;
            if (found != null) types.invariant("a variant position is asked of a union holding its tag twice");
            found = @intCast(index);
        }
        return found orelse types.invariant("a variant position is asked of a union without that tag");
    }

    /// The label-order index of the field `name` of the closed record `ty`
    /// (through nominal wrappers): its rank among the record's fields.
    pub fn fieldPosition(self: *StaticDescs, ty: TypeId, name: NameId) Allocator.Error!u32 {
        const record_ty = try self.peelNominals(ty);
        const fields = switch (self.store.get(record_ty)) {
            .record => |record| self.store.fieldSpan(record.fields),
            .primitive, .empty_record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => types.invariant("a field position is asked of a type that is not a record"),
        };
        for (fields, 0..) |field, index| {
            if (field.name == name) return @intCast(index);
        }
        types.invariant("a field position is asked of a record without that field");
    }

    /// The storage index of each memory slot of the closed record or tuple
    /// `ty`'s descriptor, in memory order, as `fillFields` lays its entries
    /// out. Caller frees.
    fn memoryOrder(self: *StaticDescs, ty: TypeId) Allocator.Error![]u32 {
        const layouts = self.layouts.layouts;
        const committed_layout = layouts.getLayout(try self.layouts.layoutOf(ty));
        const storage_len: usize, const declared: ?[]const u32 = switch (self.store.get(ty)) {
            .record => |record| blk: {
                const storage = try self.layouts.recordStorage(record);
                defer self.allocator.free(storage);
                break :blk .{ storage.len, if (record.declared.get()) |order| self.store.declaredSlots(order) else null };
            },
            .tuple => |items| .{ self.store.span(items).len, null },
            .empty_record => .{ 0, null },
            .primitive, .tag_union, .list, .box, .nominal, .function, .variable => types.invariant("a record plan is asked of a type that is not a record or tuple"),
        };
        const order = try self.allocator.alloc(u32, storage_len);
        errdefer self.allocator.free(order);
        if (committed_layout.tag == .struct_) {
            const struct_idx = committed_layout.getStruct().idx;
            if (layouts.getStructData(struct_idx).fields.count != storage_len) types.invariant("a record's committed layout disagrees with its field count");
            for (order, 0..) |*index, position| index.* = layouts.getStructField(struct_idx, @intCast(position)).index;
        } else {
            for (order, 0..) |*index, position| index.* = if (declared) |slots| slots[position] else @intCast(position);
        }
        return order;
    }

    /// The update plan of a record update whose base has the closed record
    /// type `base_ty` and whose result has the closed record type
    /// `result_ty`, the update setting the fields `names` in that order
    /// (`desc_format.update_value_flag`): a node of one `u32` per memory
    /// slot of the result's descriptor.
    pub fn updatePlan(self: *StaticDescs, base_ty: TypeId, result_ty: TypeId, names: []const NameId) Allocator.Error!ExportIndex {
        const base_record = try self.peelNominals(base_ty);
        const result_record = try self.peelNominals(result_ty);
        var key: std.ArrayList(u8) = .empty;
        defer key.deinit(self.allocator);
        try appendKeyWord(self.allocator, &key, @backingInt(base_record));
        try appendKeyWord(self.allocator, &key, @backingInt(result_record));
        for (names) |name| try appendKeyWord(self.allocator, &key, @backingInt(name));
        if (self.update_plans.get(key.items)) |existing| return existing;

        // An update can leave no field of an open row: its plan copies nothing.
        const result_fields = switch (self.store.get(result_record)) {
            .record => |record| try self.allocator.dupe(types.Field, self.store.fieldSpan(record.fields)),
            .empty_record => try self.allocator.alloc(types.Field, 0),
            .primitive, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => types.invariant("a record update's result is not a record"),
        };
        defer self.allocator.free(result_fields);
        const result_order = try self.memoryOrder(result_record);
        defer self.allocator.free(result_order);
        const base_order = try self.memoryOrder(base_record);
        defer self.allocator.free(base_order);
        self.extra_nodes += 1;
        const node = try self.addExport(
            try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes),
            @intCast(@max(result_order.len, 1) * @sizeOf(u32)),
            @alignOf(u32),
            null,
        );
        const bytes = @constCast(self.exports.items[node].bytes);
        for (result_order, 0..) |field_index, slot| {
            // A padding slot ranks past every named field; its entry is unread.
            if (field_index >= result_fields.len) continue;
            const name = result_fields[field_index].name;
            const entry: u32 = if (std.mem.findScalar(NameId, names, name)) |position|
                desc_format.update_value_flag | @as(u32, @intCast(position))
            else blk: {
                const base_index = try self.fieldPosition(base_record, name);
                break :blk @intCast(std.mem.findScalar(u32, base_order, base_index) orelse types.invariant("a record's memory order lacks one of its fields"));
            };
            writeU32(bytes, @intCast(slot * @sizeOf(u32)), entry);
        }
        const owned_key = try self.allocator.dupe(u8, key.items);
        errdefer self.allocator.free(owned_key);
        try self.update_plans.put(self.allocator, owned_key, node);
        return node;
    }

    /// One field of a descriptor's structure, as `fillFields` emits it.
    const FieldShape = struct { field_index: u32, offset: u32, padding: bool, key: Key, name: ?NameId };
    /// One variant of a tag union descriptor's structure, as `fillVariants`
    /// emits it.
    const VariantShape = struct { name: NameId, payload_count: u32, payload: Key };

    /// The structure of descriptor `key` that a coercion plan follows: its
    /// kind and the descriptors of its components, as `fill` emits them.
    const Shape = union(enum) {
        /// A descriptor of no components, which a conversion copies.
        leaf: desc_format.Kind,
        bool_,
        list: Key,
        box: Key,
        recursive_box: Key,
        nominal: Key,
        record: []const FieldShape,
        tuple: []const FieldShape,
        tag_union: struct { presence: bool, variants: []const VariantShape },

        fn kind(self: Shape) desc_format.Kind {
            return switch (self) {
                .leaf => |leaf_kind| leaf_kind,
                .bool_ => .bool,
                .list => .list,
                .box => .box,
                .recursive_box => .recursive_box,
                .nominal => .nominal,
                .record => .record,
                .tuple => .tuple,
                .tag_union => .tag_union,
            };
        }

        fn isPresenceSlot(self: Shape) bool {
            return switch (self) {
                .tag_union => |tag_union| tag_union.presence,
                .leaf, .bool_, .list, .box, .recursive_box, .nominal, .record, .tuple => false,
            };
        }

        fn deinit(self: Shape, allocator: Allocator) void {
            switch (self) {
                .record, .tuple => |fields| allocator.free(fields),
                .tag_union => |tag_union| allocator.free(tag_union.variants),
                .leaf, .bool_, .list, .box, .recursive_box, .nominal => {},
            }
        }
    };

    /// The descriptor key of a component stored at `committed`, in the part
    /// of `scope_id` its reach names (`componentNode`).
    fn componentKey(self: *StaticDescs, ty: TypeId, committed: layout.Idx, scope_id: ScopeId) Allocator.Error!Key {
        return .{
            .ty = ty,
            .recursive_box = try self.layouts.isRecursionBox(committed, ty),
            .scope = try self.restrictScope(scope_id, ty),
        };
    }

    /// The structure of descriptor `key` (`Shape`). Caller frees with
    /// `Shape.deinit`.
    fn shapeOf(self: *StaticDescs, key: Key) Allocator.Error!Shape {
        if (key.recursive_box) return .{ .recursive_box = .{ .ty = key.ty, .recursive_box = false, .scope = key.scope } };
        const ty = key.ty;
        const scope_id = key.scope;
        const layouts = self.layouts.layouts;
        const committed_layout = layouts.getLayout(try self.layouts.layoutOf(ty));
        return switch (self.store.get(ty)) {
            .primitive => |primitive| switch (primitive) {
                .bool => .bool_,
                .str => .{ .leaf = .str },
                .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .{ .leaf = .scalar },
            },
            .empty_record => .{ .record = &.{} },
            .function => .{ .leaf = .erased_callable },
            .list => |elem| blk: {
                const elem_layout = switch (committed_layout.tag) {
                    .list => committed_layout.getIdx(),
                    .scalar, .box, .box_of_zst, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .hole, .dynamic => try self.layouts.layoutOf(elem),
                };
                break :blk .{ .list = try self.componentKey(elem, elem_layout, scope_id) };
            },
            .box => |payload| if (self.store.isErasedBoxPayload(payload)) .{ .leaf = .erased_callable } else blk: {
                const payload_layout = switch (committed_layout.tag) {
                    .box => committed_layout.getIdx(),
                    .scalar, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .hole, .dynamic => try self.layouts.layoutOf(payload),
                };
                break :blk .{ .box = try self.componentKey(payload, payload_layout, scope_id) };
            },
            .record => |record| blk: {
                const names = try self.allocator.dupe(types.Field, self.store.fieldSpan(record.fields));
                defer self.allocator.free(names);
                const storage = try self.layouts.recordStorage(record);
                defer self.allocator.free(storage);
                break :blk .{ .record = try self.fieldShapes(committed_layout, storage, scope_id, names, if (record.declared.get()) |declared| self.store.declaredSlots(declared) else null) };
            },
            .tuple => |items_span| blk: {
                const items = try self.allocator.dupe(TypeId, self.store.span(items_span));
                defer self.allocator.free(items);
                break :blk .{ .tuple = try self.fieldShapes(committed_layout, items, scope_id, null, null) };
            },
            .tag_union => |tag_union| blk: {
                const tags = try self.allocator.dupe(types.Tag, self.store.tagSpan(tag_union.tags));
                defer self.allocator.free(tags);
                const variants = try self.allocator.alloc(VariantShape, tags.len);
                errdefer self.allocator.free(variants);
                const zst = try self.store.emptyRecord();
                for (tags, variants, 0..) |tag, *variant, index| {
                    const payloads = try self.allocator.dupe(TypeId, self.store.span(tag.payloads));
                    defer self.allocator.free(payloads);
                    const payload_ty = (try self.layouts.tagPayload(payloads)) orelse zst;
                    const payload_layout = if (committed_layout.tag == .tag_union)
                        layouts.getTagUnionInfo(committed_layout).variants.get(index).payload_layout
                    else
                        try self.layouts.layoutOf(payload_ty);
                    variant.* = .{ .name = tag.name, .payload_count = @intCast(payloads.len), .payload = try self.componentKey(payload_ty, payload_layout, scope_id) };
                }
                break :blk .{ .tag_union = .{ .presence = self.layouts.presenceSlotPayload(ty) != null, .variants = variants } };
            },
            .nominal => |nominal| if (nominal.builtin == .bool) .bool_ else blk: {
                const backing = try self.layouts.converter.backing(ty);
                break :blk .{ .nominal = .{ .ty = backing, .recursive_box = false, .scope = try self.restrictScope(scope_id, backing) } };
            },
            .variable => types.invariant("a type variable reached a coercion plan"),
        };
    }

    /// The fields of a record or tuple descriptor in memory order, as
    /// `fillFields` emits them: `storage` holds each field's stored type by
    /// storage index, `names` the record's fields (null for a tuple).
    fn fieldShapes(self: *StaticDescs, committed_layout: layout.Layout, storage: []const TypeId, scope_id: ScopeId, names: ?[]const types.Field, declared: ?[]const u32) Allocator.Error![]const FieldShape {
        const layouts = self.layouts.layouts;
        const fields = try self.allocator.alloc(FieldShape, storage.len);
        errdefer self.allocator.free(fields);
        if (committed_layout.tag == .struct_) {
            const struct_idx = committed_layout.getStruct().idx;
            if (layouts.getStructData(struct_idx).fields.count != storage.len) types.invariant("a record's committed layout disagrees with its field count");
            for (fields, 0..) |*shape, position| {
                const field = layouts.getStructField(struct_idx, @intCast(position));
                shape.* = .{
                    .field_index = field.index,
                    .offset = layouts.getStructFieldOffset(struct_idx, @intCast(position)),
                    .padding = field.is_padding,
                    .key = try self.componentKey(storage[field.index], field.layout, scope_id),
                    .name = if (names) |record_fields| if (field.is_padding) null else record_fields[field.index].name else null,
                };
            }
        } else {
            // Every field is zero-sized and sits at offset 0.
            for (fields, 0..) |*shape, position| {
                const index: u32 = if (declared) |slots| slots[position] else @intCast(position);
                const padding = if (names) |record_fields| index >= record_fields.len else false;
                shape.* = .{
                    .field_index = index,
                    .offset = 0,
                    .padding = padding,
                    .key = try self.componentKey(storage[index], try self.layouts.layoutOf(storage[index]), scope_id),
                    .name = if (names) |record_fields| if (padding) null else record_fields[index].name else null,
                };
            }
        }
        return fields;
    }

    /// The descriptor key a descriptor word names.
    fn wordKey(self: *StaticDescs, word: CaptureWord) Allocator.Error!Key {
        return switch (word) {
            .desc => |ty| .{ .ty = ty, .recursive_box = false },
            .scoped_desc => |scoped| .{ .ty = scoped.ty, .recursive_box = false, .scope = try self.restrictScope(scoped.scope, scoped.ty) },
            .callable, .table, .node, .zero, .int => types.invariant("a descriptor operand is not a descriptor"),
        };
    }

    /// The coercion plan converting a value the descriptor word `from`
    /// describes to one the descriptor word `to` describes
    /// (`desc_format.AdaptPlan`).
    pub fn adaptPlan(self: *StaticDescs, from: CaptureWord, to: CaptureWord) Allocator.Error!ExportIndex {
        const node = try self.planBetween(try self.wordKey(from), try self.wordKey(to));
        try self.drain();
        return node;
    }

    /// A plan node of `kind`, reserved: `finishPlanNode` gives its pointers.
    fn reservePlanNode(self: *StaticDescs, kind: desc_format.AdaptKind, count: u32, discriminant: u32) Allocator.Error!ExportIndex {
        const plan_layout = desc_format.AdaptPlan.layout(self.width);
        self.extra_nodes += 1;
        const node = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes), plan_layout.size, plan_layout.alignment, null);
        const bytes = @constCast(self.exports.items[node].bytes);
        bytes[plan_layout.of(.kind)] = @backingInt(kind);
        writeU32(bytes, plan_layout.of(.count), count);
        writeU32(bytes, plan_layout.of(.discriminant), discriminant);
        return node;
    }

    /// Point plan node `node` at its descriptors, child, and entries.
    fn finishPlanNode(self: *StaticDescs, node: ExportIndex, from: ?Key, to: ?Key, child: ?ExportIndex, entries: ?ExportIndex) Allocator.Error!void {
        const plan_layout = desc_format.AdaptPlan.layout(self.width);
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        if (from) |key| try pointers.append(self.allocator, .{ .offset = plan_layout.of(.from), .target = (try self.reserveDescriptor(key)).node });
        if (to) |key| try pointers.append(self.allocator, .{ .offset = plan_layout.of(.to), .target = (try self.reserveDescriptor(key)).node });
        if (child) |target| try pointers.append(self.allocator, .{ .offset = plan_layout.of(.child), .target = target });
        if (entries) |target| try pointers.append(self.allocator, .{ .offset = plan_layout.of(.entries), .target = target });
        try self.setRelocations(node, pointers.items);
    }

    /// The plan converting descriptor `from`'s values to descriptor `to`'s,
    /// in the order the conversion checks the two sides: two descriptors
    /// representing their values alike (`alike`) copy; a recursion box on
    /// one side alone unboxes or reboxes; a presence slot on one side alone
    /// wraps or unwraps; a nominal on one side alone is its backing; a tag
    /// union and Bool re-tag by the names `False` and `True`; otherwise the
    /// two sides are one kind of value, converted component by component.
    /// A pair of
    /// descriptors has one plan node, reserved before its components' plans
    /// are built, so a recursive type's plan reaches itself.
    fn planBetween(self: *StaticDescs, from: Key, to: Key) Allocator.Error!ExportIndex {
        if (self.adapt_plans.get(.{ .from = from, .to = to })) |known| return known;
        if (try self.alike(.{ .from = from, .to = to })) {
            const node = try self.reservePlanNode(.copy, 0, 0);
            try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
            try self.finishPlanNode(node, null, to, null, null);
            return node;
        }
        // A recursion box on one side alone holds what the other side
        // stores inline: the record holding it is on a size cycle and the
        // other is not.
        if (from.recursive_box != to.recursive_box) {
            const node = try self.reservePlanNode(if (from.recursive_box) .unbox else .rebox, 0, 0);
            try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
            var from_value = from;
            var to_value = to;
            from_value.recursive_box = false;
            to_value.recursive_box = false;
            try self.finishPlanNode(node, from, to, try self.planBetween(from_value, to_value), null);
            return node;
        }
        const from_shape = try self.shapeOf(from);
        defer from_shape.deinit(self.allocator);
        const to_shape = try self.shapeOf(to);
        defer to_shape.deinit(self.allocator);
        // A nominal on one side alone shares its backing's representation:
        // the pair's plan is its backing's.
        if (!from_shape.isPresenceSlot() and !to_shape.isPresenceSlot()) {
            if (from_shape == .nominal and to_shape != .nominal) return try self.aliasPlan(from, to, from_shape.nominal, to);
            if (to_shape == .nominal and from_shape != .nominal) return try self.aliasPlan(from, to, from, to_shape.nominal);
            if (from_shape == .nominal and to_shape == .nominal) return try self.aliasPlan(from, to, from_shape.nominal, to_shape.nominal);
        }
        if (to_shape.isPresenceSlot() and !from_shape.isPresenceSlot()) {
            // Wrap: `#Present` is the slot's second variant.
            const present = to_shape.tag_union.variants[1];
            const node = try self.reservePlanNode(.wrap, 0, 1);
            try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
            try self.finishPlanNode(node, null, to, try self.planBetween(from, present.payload), null);
            return node;
        }
        if (from_shape.isPresenceSlot() and !to_shape.isPresenceSlot()) {
            const present = from_shape.tag_union.variants[1];
            const node = try self.reservePlanNode(.unwrap, 0, 1);
            try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
            try self.finishPlanNode(node, from, null, try self.planBetween(present.payload, to), null);
            return node;
        }
        // Bool is the union `[False, True]` with its discriminant for a
        // value, and a row holding those tags re-tags to and from it.
        if (from_shape == .tag_union and to_shape == .bool_) {
            const sources = from_shape.tag_union.variants;
            const node = try self.reservePlanNode(.retag, @intCast(sources.len), 0);
            try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
            const targets = try self.allocator.alloc(OptionalVariant, sources.len);
            defer self.allocator.free(targets);
            for (sources, targets) |source, *target| target.* = .some(@fromBackingInt(@intFromBool(std.mem.eql(u8, self.store.nameText(source.name), "True"))));
            try self.finishPlanNode(node, from, to, null, try self.retagEntries(targets, null));
            return node;
        }
        if (from_shape == .bool_ and to_shape == .tag_union) {
            const node = try self.reservePlanNode(.retag, 2, 0);
            try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
            var targets: [2]OptionalVariant = .{ .none, .none };
            for (to_shape.tag_union.variants, 0..) |variant, index| {
                const text = self.store.nameText(variant.name);
                const position: VariantPosition = @fromBackingInt(@as(u32, @intCast(index)));
                if (std.mem.eql(u8, text, "False")) targets[0] = .some(position);
                if (std.mem.eql(u8, text, "True")) targets[1] = .some(position);
            }
            try self.finishPlanNode(node, from, to, null, try self.retagEntries(&targets, null));
            return node;
        }
        if (from_shape.kind() != to_shape.kind()) return try self.mismatchPlan(from, to);
        switch (to_shape) {
            .leaf, .bool_ => {
                const node = try self.reservePlanNode(.copy, 0, 0);
                try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
                try self.finishPlanNode(node, null, to, null, null);
                return node;
            },
            .nominal => unreachable, // a nominal on either side was handled above
            .record, .tuple => |to_fields| {
                const from_fields = switch (from_shape) {
                    .record, .tuple => |fields| fields,
                    .leaf, .bool_, .list, .box, .recursive_box, .nominal, .tag_union => unreachable, // the kinds are equal
                };
                var count: u32 = 0;
                for (to_fields) |field| count += @intFromBool(!field.padding);
                const node = try self.reservePlanNode(.record, count, 0);
                try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
                const field_layout = desc_format.AdaptField.layout(self.width);
                self.extra_nodes += 1;
                const entries = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes), @max(count, 1) * field_layout.size, field_layout.alignment, null);
                var entry_pointers: std.ArrayList(Pointer) = .empty;
                defer entry_pointers.deinit(self.allocator);
                var next: u32 = 0;
                for (to_fields) |to_field| {
                    if (to_field.padding) continue;
                    const source = sourceField(from_fields, to_field, to_shape == .tuple);
                    const base_offset = next * field_layout.size;
                    writeU32(@constCast(self.exports.items[entries].bytes), base_offset + field_layout.of(.to_offset), to_field.offset);
                    const plan = if (source) |found| blk: {
                        writeU32(@constCast(self.exports.items[entries].bytes), base_offset + field_layout.of(.from_offset), found.offset);
                        break :blk try self.planBetween(found.key, to_field.key);
                    } else try self.missingPlan(to_field.key);
                    try entry_pointers.append(self.allocator, .{ .offset = base_offset + field_layout.of(.plan), .target = plan });
                    next += 1;
                }
                try self.setRelocations(entries, entry_pointers.items);
                try self.finishPlanNode(node, null, to, null, if (count == 0) null else entries);
                return node;
            },
            .tag_union => |to_union| {
                const sources = from_shape.tag_union.variants;
                const node = try self.reservePlanNode(.retag, @intCast(sources.len), 0);
                try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
                // The destination's variant is the source's (`targetVariant`).
                const targets = try self.allocator.alloc(OptionalVariant, sources.len);
                defer self.allocator.free(targets);
                const payloads = try self.allocator.alloc(OptionalExport, sources.len);
                defer self.allocator.free(payloads);
                for (sources, targets, payloads) |source, *target, *payload| {
                    target.* = if (targetVariant(to_union.variants, source)) |index| .some(@fromBackingInt(@as(u32, @intCast(index)))) else .none;
                    payload.* = if (target.get()) |position| if (source.payload_count != 0)
                        .some(@fromBackingInt(try self.planBetween(source.payload, to_union.variants[@backingInt(position)].payload)))
                    else
                        .none else .none;
                }
                try self.finishPlanNode(node, from, to, null, try self.retagEntries(targets, payloads));
                return node;
            },
            .list => |to_elem| {
                const node = try self.reservePlanNode(.list, 0, 0);
                try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
                try self.finishPlanNode(node, from, to, try self.planBetween(from_shape.list, to_elem), null);
                return node;
            },
            .box, .recursive_box => |to_payload| {
                const from_payload = switch (from_shape) {
                    .box, .recursive_box => |payload| payload,
                    .leaf, .bool_, .list, .nominal, .record, .tuple, .tag_union => unreachable, // the kinds are equal
                };
                const node = try self.reservePlanNode(.box, 0, 0);
                try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
                try self.finishPlanNode(node, from, to, try self.planBetween(from_payload, to_payload), null);
                return node;
            },
        }
    }

    /// Whether the descriptors of `pair` represent every value of the
    /// conversion alike, so that its bytes, retained by the destination's
    /// descriptor, are the converted value: the pair `planBetween` would
    /// build a plan of only copies, record fields at their own offsets,
    /// and variants keeping their discriminants. One descriptor, and two
    /// leaves or two Bools, are alike. A nominal on one side alone is its
    /// backing. Two records or tuples of one size are alike when each
    /// destination field that is not padding is a source field at its
    /// own offset of a pair alike, and the source has no other field.
    /// Two lists, boxes, or recursion boxes are alike when their items'
    /// or payloads' descriptors are. Two tag unions of one size and one
    /// discriminant offset and size are alike when each source variant
    /// is the destination's variant of its own discriminant, with a
    /// payload of a pair alike. Every other pair, a presence slot on one
    /// side alone or Bool against a tag union among them, converts.
    ///
    /// Alikeness is the greatest relation closed under these rules, so a
    /// pair a recursive type's components reach again is assumed alike
    /// while it is decided. A pair alike on no assumption of a pair
    /// before it on the path settles; one alike on such an assumption
    /// settles with the shallowest pair it assumed, and is dropped with it
    /// when that pair is not alike.
    fn alike(self: *StaticDescs, pair: KeyPair) Allocator.Error!bool {
        var lowest: u32 = 0;
        return try self.alikeAt(pair, 0, &lowest);
    }

    /// `alike` for a pair at `depth` on the path, lowering `lowest` to the
    /// depth of the shallowest pair on the path the answer assumed alike.
    fn alikeAt(self: *StaticDescs, pair: KeyPair, depth: u32, lowest: *u32) Allocator.Error!bool {
        if (pair.from.ty == pair.to.ty and pair.from.recursive_box == pair.to.recursive_box) return true;
        if (self.alike_pairs.get(pair)) |settled| return settled;
        if (self.alike_path.get(pair)) |on_path| {
            lowest.* = @min(lowest.*, on_path);
            return true;
        }
        try self.alike_path.put(self.allocator, pair, depth);
        const assumed_start = self.alike_assumed.items.len;
        var reached: u32 = depth;
        const result = try self.alikeShapes(pair, depth, &reached);
        _ = self.alike_path.remove(pair);
        if (result and reached < depth) {
            // Alike on the assumption of a pair below it on the path: that
            // pair settles it.
            lowest.* = @min(lowest.*, reached);
            try self.alike_assumed.append(self.allocator, pair);
            return true;
        }
        // Settled: every pair it assumed alike since it was entered settles
        // with it, and is alike exactly when it is.
        for (self.alike_assumed.items[assumed_start..]) |assumed| {
            if (result) try self.alike_pairs.put(self.allocator, assumed, true);
        }
        self.alike_assumed.shrinkRetainingCapacity(assumed_start);
        try self.alike_pairs.put(self.allocator, pair, result);
        return result;
    }

    /// `alike`'s rules for the components of `pair`, at `depth` on the path.
    fn alikeShapes(self: *StaticDescs, pair: KeyPair, depth: u32, lowest: *u32) Allocator.Error!bool {
        const from_shape = try self.shapeOf(pair.from);
        defer from_shape.deinit(self.allocator);
        const to_shape = try self.shapeOf(pair.to);
        defer to_shape.deinit(self.allocator);
        if (from_shape.isPresenceSlot() != to_shape.isPresenceSlot()) return false;
        if (from_shape == .nominal or to_shape == .nominal) {
            const inner: KeyPair = .{
                .from = if (from_shape == .nominal) from_shape.nominal else pair.from,
                .to = if (to_shape == .nominal) to_shape.nominal else pair.to,
            };
            return try self.alikeAt(inner, depth + 1, lowest);
        }
        if (from_shape.kind() != to_shape.kind()) return false;
        switch (to_shape) {
            .leaf, .bool_ => return true,
            .nominal => unreachable, // a nominal on either side was handled above
            .record, .tuple => |to_fields| {
                const from_fields = switch (from_shape) {
                    .record, .tuple => |fields| fields,
                    .leaf, .bool_, .list, .box, .recursive_box, .nominal, .tag_union => unreachable, // the kinds are equal
                };
                if (try self.keySize(pair.from) != try self.keySize(pair.to)) return false;
                var from_count: usize = 0;
                for (from_fields) |field| from_count += @intFromBool(!field.padding);
                var to_count: usize = 0;
                for (to_fields) |to_field| {
                    if (to_field.padding) continue;
                    to_count += 1;
                    const source = sourceField(from_fields, to_field, to_shape == .tuple) orelse return false;
                    if (source.offset != to_field.offset) return false;
                    if (!try self.alikeAt(.{ .from = source.key, .to = to_field.key }, depth + 1, lowest)) return false;
                }
                return from_count == to_count;
            },
            .tag_union => |to_union| {
                const sources = from_shape.tag_union.variants;
                if (try self.keySize(pair.from) != try self.keySize(pair.to)) return false;
                if (!std.meta.eql(try self.discriminantPlace(pair.from.ty), try self.discriminantPlace(pair.to.ty))) return false;
                for (sources, 0..) |source, index| {
                    const position = targetVariant(to_union.variants, source) orelse return false;
                    if (position != index) return false;
                    if (source.payload_count != 0 and !try self.alikeAt(.{ .from = source.payload, .to = to_union.variants[position].payload }, depth + 1, lowest)) return false;
                }
                return true;
            },
            .list => |to_elem| return try self.alikeAt(.{ .from = from_shape.list, .to = to_elem }, depth + 1, lowest),
            .box, .recursive_box => |to_payload| {
                const from_payload = switch (from_shape) {
                    .box, .recursive_box => |payload| payload,
                    .leaf, .bool_, .list, .nominal, .record, .tuple, .tag_union => unreachable, // the kinds are equal
                };
                return try self.alikeAt(.{ .from = from_payload, .to = to_payload }, depth + 1, lowest);
            },
        }
    }

    /// The size in bytes of a value descriptor `key` describes.
    fn keySize(self: *StaticDescs, key: Key) Allocator.Error!u32 {
        if (key.recursive_box) return self.ptrSize();
        const layouts = self.layouts.layouts;
        return layouts.layoutSizeAlign(layouts.getLayout(try self.layouts.layoutOf(key.ty))).size;
    }

    /// Where a tag union of type `ty` stores its discriminant, as its
    /// descriptor's header records it (`fill`).
    fn discriminantPlace(self: *StaticDescs, ty: TypeId) Allocator.Error!struct { offset: u32, size: u32 } {
        const layouts = self.layouts.layouts;
        const committed_layout = layouts.getLayout(try self.layouts.layoutOf(ty));
        if (committed_layout.tag != .tag_union) return .{ .offset = 0, .size = 0 };
        const info = layouts.getTagUnionInfo(committed_layout);
        return .{ .offset = info.discriminant_offset, .size = info.data.discriminant_size };
    }

    /// The source field a destination field of a record or tuple plan reads:
    /// a record's field of the same name, or a tuple's element at the same
    /// position.
    fn sourceField(from_fields: []const FieldShape, to_field: FieldShape, tuple: bool) ?FieldShape {
        for (from_fields) |candidate| {
            if (candidate.padding) continue;
            const same = if (tuple) candidate.field_index == to_field.field_index else candidate.name.? == to_field.name.?;
            if (same) return candidate;
        }
        return null;
    }

    /// The destination variant of source variant `source` in a re-tag plan:
    /// the variant of the same tag name and payload count. A label a joined
    /// row holds at several payload types names the variant whose payload
    /// describes the same values.
    fn targetVariant(targets: []const VariantShape, source: VariantShape) ?usize {
        var found: ?usize = null;
        for (targets, 0..) |candidate, index| {
            if (candidate.name != source.name or candidate.payload_count != source.payload_count) continue;
            if (found != null) types.invariant("a re-tagged variant matches two destination variants");
            found = index;
        }
        return found;
    }

    /// The plan of the pair `from`, `to`, which is the plan of the pair
    /// `inner_from`, `inner_to` their nominal wrappers share.
    fn aliasPlan(self: *StaticDescs, from: Key, to: Key, inner_from: Key, inner_to: Key) Allocator.Error!ExportIndex {
        const node = try self.planBetween(inner_from, inner_to);
        try self.adapt_plans.put(self.allocator, .{ .from = from, .to = to }, node);
        return node;
    }

    /// The plan writing `#Missing` for a destination field the source
    /// lacks, or reaching the conversion's failure where that field is
    /// required.
    fn missingPlan(self: *StaticDescs, to: Key) Allocator.Error!ExportIndex {
        const shape = try self.shapeOf(to);
        defer shape.deinit(self.allocator);
        if (!shape.isPresenceSlot()) return try self.mismatchPlan(null, to);
        // `#Missing` is the slot's first variant.
        const node = try self.reservePlanNode(.missing, 0, 0);
        try self.finishPlanNode(node, null, to, null, null);
        return node;
    }

    /// The plan of a pair no conversion joins.
    fn mismatchPlan(self: *StaticDescs, from: ?Key, to: Key) Allocator.Error!ExportIndex {
        const node = try self.reservePlanNode(.mismatch, 0, 0);
        if (from) |key| try self.adapt_plans.put(self.allocator, .{ .from = key, .to = to }, node);
        try self.finishPlanNode(node, null, null, null, null);
        return node;
    }

    /// The `AdaptVariant` entries of a re-tag plan: for each source
    /// variant, the destination's discriminant (null where the destination
    /// lacks the variant) and its payload's plan.
    fn retagEntries(self: *StaticDescs, targets: []const OptionalVariant, payloads: ?[]const OptionalExport) Allocator.Error!?ExportIndex {
        if (targets.len == 0) return null;
        const variant_layout = desc_format.AdaptVariant.layout(self.width);
        self.extra_nodes += 1;
        const entries = try self.addExport(try LirProgram.staticDataNodeSymbolName(self.allocator, 0, 16 + self.extra_nodes), @as(u32, @intCast(targets.len)) * variant_layout.size, variant_layout.alignment, null);
        var pointers: std.ArrayList(Pointer) = .empty;
        defer pointers.deinit(self.allocator);
        for (targets, 0..) |target, index| {
            const base_offset = @as(u32, @intCast(index)) * variant_layout.size;
            writeU32(@constCast(self.exports.items[entries].bytes), base_offset + variant_layout.of(.discriminant), @backingInt(if (target.get()) |position| desc_format.TargetDiscriminant.of(@backingInt(position)) else .absent));
            const payload = if (payloads) |plans| plans[index].get() else null;
            if (payload) |plan| try pointers.append(self.allocator, .{ .offset = base_offset + variant_layout.of(.plan), .target = @backingInt(plan) });
        }
        try self.setRelocations(entries, pointers.items);
        return entries;
    }

    /// The slot a node export was created for: node `roc__d{slot}_1`
    /// directly follows its slot's export.
    fn slotOfNode(self: *const StaticDescs, node: ExportIndex) LIR.StaticDataId {
        return self.exports.items[node - 1].value_id orelse types.invariant("a descriptor node did not follow its slot");
    }
};

/// Append `value` to an interning key.
pub fn appendKeyWord(allocator: Allocator, key: *std.ArrayList(u8), value: u32) Allocator.Error!void {
    try key.appendSlice(allocator, std.mem.asBytes(&value));
}

/// Append `word` to an interning key.
pub fn appendCaptureWordKey(allocator: Allocator, key: *std.ArrayList(u8), word: StaticDescs.CaptureWord) Allocator.Error!void {
    try key.append(allocator, @backingInt(std.meta.activeTag(word)));
    switch (word) {
        .desc => |ty| try appendKeyWord(allocator, key, @backingInt(ty)),
        .scoped_desc => |scoped| {
            try appendKeyWord(allocator, key, @backingInt(scoped.ty));
            try appendKeyWord(allocator, key, @backingInt(scoped.scope));
        },
        .callable, .table, .node => |node| try appendKeyWord(allocator, key, node),
        .zero => {},
        .int => |value| try appendKeyWord(allocator, key, value),
    }
}

/// Append the requirement `requirement` to an interning key.
fn appendRequirementKey(allocator: Allocator, key: *std.ArrayList(u8), requirement: lower.DictRequirement) Allocator.Error!void {
    try appendKeyWord(allocator, key, @backingInt(requirement.module));
    try appendKeyWord(allocator, key, @backingInt(requirement.method));
    try appendKeyWord(allocator, key, @backingInt(collections.OptionalEnum(@TypeOf(requirement.structural.?)).of(requirement.structural)));
    try appendKeyWord(allocator, key, @backingInt(requirement.dispatcher));
    try appendKeyWord(allocator, key, @backingInt(requirement.callable));
}

fn writeU32(bytes: []u8, offset: u32, value: u32) void {
    std.mem.writeInt(u32, bytes[offset..][0..4], value, .little);
}

fn scalarOf(primitive: types.Primitive) desc_format.Scalar {
    return switch (primitive) {
        .u8 => .u8,
        .i8 => .i8,
        .u16 => .u16,
        .i16 => .i16,
        .u32 => .u32,
        .i32 => .i32,
        .u64 => .u64,
        .i64 => .i64,
        .u128 => .u128,
        .i128 => .i128,
        .f32 => .f32,
        .f64 => .f64,
        .dec => .dec,
        .u8x16 => .u8x16,
        .i8x16 => .i8x16,
        .u16x8 => .u16x8,
        .i16x8 => .i16x8,
        .u32x4 => .u32x4,
        .i32x4 => .i32x4,
        .u64x2 => .u64x2,
        .i64x2 => .i64x2,
        .bool, .str => unreachable, // `fill` gives Bool and Str their own kinds
    };
}

test "deep names blocks fill every nested tag without native recursion" {
    const allocator = std.testing.allocator;
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        var store = types.Store.init(allocator);
        defer store.deinit();
        var modules: types.Modules = .{ .allocator = allocator };
        defer modules.deinit();
        var result = try LirProgram.Result.init(allocator, width);
        defer result.deinit();
        var layouts: Layouts = .{
            .allocator = allocator,
            .store = &store,
            .converter = .{ .store = &store, .modules = &modules },
            .layouts = &result.layouts,
        };
        defer layouts.deinit();
        var descs = StaticDescs.init(allocator, &store, &layouts, &result, width);
        defer descs.deinit();
        const name = try store.internName("Nésted");
        var ty = try store.primitive(.u8);
        const depth = 4096;
        for (0..depth) |_| ty = try store.intern(.{ .tag_union = .{ .tags = &.{.{ .name = name, .payloads = &.{ty} }}, .ext = null } });
        const root = (try descs.namesBlock(.{ .ty = ty, .recursive_box = false })).?;
        const label_node = descs.name_nodes.get(name).?;
        const label = descs.exports.items[label_node];
        try std.testing.expectEqualSlices(u8, "\x07\x00\x00\x00Nésted", label.bytes);
        try std.testing.expectEqual(@as(usize, 0), label.relocations.len);
        const export_count = descs.exports.items.len;
        try std.testing.expectEqual(root, (try descs.namesBlock(.{ .ty = ty, .recursive_box = false })).?);
        try std.testing.expectEqual(export_count, descs.exports.items.len);
        var node: ?ExportIndex = root;
        var count: usize = 0;
        while (node) |current| {
            const block = descs.exports.items[current];
            try std.testing.expectEqual(@as(usize, 1), block.relocations.len);
            try std.testing.expectEqual(desc_format.Names.layout(descs.width).of(.entries), block.relocations[0].offset);
            const entries = descs.exports.items[@backingInt(block.relocations[0].target.data_symbol)];
            try std.testing.expectEqual(@as(usize, desc_format.NamesEntry.layout(descs.width).size), entries.bytes.len);
            try std.testing.expectEqual(desc_format.NamesEntry.layout(descs.width).of(.label), entries.relocations[0].offset);
            try std.testing.expectEqual(label_node, @backingInt(entries.relocations[0].target.data_symbol));
            node = null;
            for (entries.relocations) |relocation| {
                if (relocation.offset == desc_format.NamesEntry.layout(descs.width).of(.names)) {
                    node = @backingInt(relocation.target.data_symbol);
                }
            }
            count += 1;
            try std.testing.expect(count <= depth);
        }
        try std.testing.expectEqual(@as(usize, depth), count);
    }
}

test "unnamed wrapper names expand label reachability once per type" {
    var allocations = std.testing.FailingAllocator.init(std.testing.allocator, .{});
    const allocator = allocations.allocator();
    var store = types.Store.init(allocator);
    defer store.deinit();
    var modules: types.Modules = .{ .allocator = allocator };
    defer modules.deinit();
    var result = try LirProgram.Result.init(allocator, .u64);
    defer result.deinit();
    var layouts: Layouts = .{
        .allocator = allocator,
        .store = &store,
        .converter = .{ .store = &store, .modules = &modules },
        .layouts = &result.layouts,
    };
    defer layouts.deinit();
    var descs = StaticDescs.init(allocator, &store, &layouts, &result, .u64);
    defer descs.deinit();
    const number = try store.primitive(.u8);
    const label = try store.internName("value");
    var ty = try store.intern(.{ .record = .{ .fields = &.{.{ .name = label, .ty = number, .kind = .inline_slot }}, .ext = null } });
    const depth = 4096;
    for (0..depth) |_| ty = try store.intern(.{ .list = ty });
    const key = StaticDescs.Key{ .ty = ty, .recursive_box = false };
    const root = (try descs.namesBlock(key)).?;
    // The unnamed chain, labeled record, and scalar field are each expanded
    // once. The SCC walk retains no active continuations after completion.
    const walk = &descs.label_reachability.?;
    try std.testing.expectEqual(@as(usize, depth + 2), walk.nodes.items.len);
    try std.testing.expectEqual(@as(usize, 0), walk.frames.items.len);
    try std.testing.expectEqual(@as(usize, 0), walk.children.items.len);
    try std.testing.expectEqual(@as(usize, 0), walk.component.items.len);
    const before = allocations.alloc_index;
    try std.testing.expectEqual(root, (try descs.namesBlock(key)).?);
    try std.testing.expectEqual(before, allocations.alloc_index);
}

test "static reference field trailers use target width and physical field order" {
    const allocator = std.testing.allocator;
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        var store = types.Store.init(allocator);
        defer store.deinit();
        var modules: types.Modules = .{ .allocator = allocator };
        defer modules.deinit();
        var result = try LirProgram.Result.init(allocator, width);
        defer result.deinit();
        var layouts: Layouts = .{
            .allocator = allocator,
            .store = &store,
            .converter = .{ .store = &store, .modules = &modules },
            .layouts = &result.layouts,
        };
        defer layouts.deinit();
        var descs = StaticDescs.init(allocator, &store, &layouts, &result, width);
        defer descs.deinit();
        const text = try store.primitive(.str);
        const number = try store.primitive(.u64);
        for ([_]bool{ false, true }) |has_refs| {
            const ty = try store.intern(.{ .tuple = if (has_refs) &.{ text, number, text } else &.{ number, number, number } });
            _ = try descs.descriptorSlot(ty);
            const descriptor = descs.exports.items[descs.desc_slots.get(.{ .ty = ty, .recursive_box = false }).?.node];
            const desc_layout = desc_format.TypeDesc.layout(descs.width);
            const fields_node = for (descriptor.relocations) |relocation| {
                if (relocation.offset == desc_layout.of(.entries)) break @backingInt(relocation.target.data_symbol);
            } else return error.TestUnexpectedResult;
            const fields = descs.exports.items[fields_node];
            const fields_size = 3 * desc_format.Field.layout(descs.width).size;
            try std.testing.expectEqual(@as(usize, fields_size + @as(u32, if (has_refs) 12 else 0)), fields.bytes.len);
            try std.testing.expectEqual(@as(usize, 3), fields.relocations.len);
            if (has_refs) {
                try std.testing.expectEqual(@as(u32, 2), std.mem.readInt(u32, fields.bytes[fields_size..][0..4], .little));
                try std.testing.expectEqual(@as(u32, 1), std.mem.readInt(u32, fields.bytes[fields_size + 4 ..][0..4], .little));
                try std.testing.expectEqual(@as(u32, 2), std.mem.readInt(u32, fields.bytes[fields_size + 8 ..][0..4], .little));
            }
        }
    }
}

/// A `StaticDescs` over a fresh type store at one pointer width, for tests
/// that need no lowering.
const TestFixture = struct {
    store: types.Store,
    modules: types.Modules,
    result: LirProgram.Result,
    layouts: Layouts,
    descs: StaticDescs,

    /// Initialize in place: the parts point at one another.
    fn init(self: *TestFixture, width: base.target.TargetUsize) Allocator.Error!void {
        const allocator = std.testing.allocator;
        self.store = types.Store.init(allocator);
        self.modules = .{ .allocator = allocator };
        self.result = try LirProgram.Result.init(allocator, width);
        self.layouts = .{
            .allocator = allocator,
            .store = &self.store,
            .converter = .{ .store = &self.store, .modules = &self.modules },
            .layouts = &self.result.layouts,
        };
        self.descs = StaticDescs.init(allocator, &self.store, &self.layouts, &self.result, width);
    }

    fn deinit(self: *TestFixture) void {
        self.descs.deinit();
        self.layouts.deinit();
        self.result.deinit();
        self.modules.deinit();
        self.store.deinit();
    }

    /// The `Field` entries of descriptor node `node`, and its bytes.
    fn fieldsOf(self: *TestFixture, node: ExportIndex) error{TestUnexpectedResult}!StaticDataExport {
        const desc_layout = desc_format.TypeDesc.layout(self.descs.width);
        for (self.descs.exports.items[node].relocations) |relocation| {
            if (relocation.offset == desc_layout.of(.entries)) return self.descs.exports.items[@backingInt(relocation.target.data_symbol)];
        }
        return error.TestUnexpectedResult;
    }

    fn headerWord(self: *TestFixture, node: ExportIndex, comptime field: std.meta.FieldEnum(desc_format.TypeDesc)) u32 {
        const desc_layout = desc_format.TypeDesc.layout(self.descs.width);
        return std.mem.readInt(u32, self.descs.exports.items[node].bytes[desc_layout.of(field)..][0..4], .little);
    }

    fn headerByte(self: *TestFixture, node: ExportIndex, comptime field: std.meta.FieldEnum(desc_format.TypeDesc)) u8 {
        const desc_layout = desc_format.TypeDesc.layout(self.descs.width);
        return self.descs.exports.items[node].bytes[desc_layout.of(field)];
    }
};

test "issue 15255: one descriptor per runtime shape, including wrappers and their entry tables" {
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        var fixture: TestFixture = undefined;
        try fixture.init(width);
        defer fixture.deinit();
        const store = &fixture.store;
        const descs = &fixture.descs;
        const result = try store.primitive(.u64);
        var roots: [2]LIR.StaticDataId = undefined;
        for ([_]types.Primitive{ .u8, .str }, [_][]const u8{ "one", "two" }, &roots) |arg, label, *root| {
            const function = try store.intern(.{ .function = .{ .args = &.{try store.primitive(arg)}, .ret = result, .effectful = false } });
            const list = try store.intern(.{ .list = function });
            const boxed = try store.intern(.{ .box = function });
            const tuple = try store.intern(.{ .tuple = &.{ list, boxed } });
            const name = try store.internName(label);
            const record = try store.intern(.{ .record = .{ .fields = &.{.{ .name = name, .ty = tuple, .kind = .inline_slot }}, .ext = null } });
            const union_ty = try store.intern(.{ .tag_union = .{ .tags = &.{.{ .name = name, .payloads = &.{record} }}, .ext = null } });
            root.* = try descs.descriptorSlot(union_ty);
        }
        var data = LirProgram.FrozenStaticData{ .allocator = std.testing.allocator, .exports = try descs.takeExports() };
        defer data.deinit();
        // Six descriptors (Box(function) has an inspection child, unlike
        // function), two field tables with trailers and one variant table.
        var headers: usize = 0;
        var tables: usize = 0;
        var targets: [2]?LirProgram.StaticDataSymbolId = .{ null, null };
        for (data.exports) |item| {
            if (item.value_id) |slot| {
                for (roots, &targets) |root, *target| {
                    if (slot == root) target.* = item.relocations[0].target.data_symbol;
                }
            } else if (item.bytes.len == desc_format.TypeDesc.layout(descs.width).size) {
                headers += 1;
            } else {
                tables += 1;
            }
            for (item.relocations) |rel| {
                try std.testing.expectEqualStrings(data.exports[@backingInt(rel.target.data_symbol)].symbol_name, rel.target_symbol_name);
            }
        }
        try std.testing.expectEqual(6, headers);
        try std.testing.expectEqual(3, tables);
        try std.testing.expect(targets[0] != null and targets[0] == targets[1]);
    }
}

test "issue 15255: field indices still distinguish identical physical offsets" {
    var fixture: TestFixture = undefined;
    try fixture.init(.u32);
    defer fixture.deinit();
    const store = &fixture.store;
    const text = try store.primitive(.str);
    const flag = try store.primitive(.bool);
    const number = try store.primitive(.u64);
    for ([_][3]TypeId{ .{ number, text, flag }, .{ number, flag, text } }) |order| {
        const record = try store.intern(.{ .record = .{ .fields = &.{
            .{ .name = try store.internName("a"), .ty = order[0], .kind = .inline_slot },
            .{ .name = try store.internName("b"), .ty = order[1], .kind = .inline_slot },
            .{ .name = try store.internName("c"), .ty = order[2], .kind = .inline_slot },
        }, .ext = null } });
        _ = try fixture.descs.descriptorSlot(try store.intern(.{ .list = record }));
    }
    const count = fixture.descs.exports.items.len;
    var data = LirProgram.FrozenStaticData{ .allocator = std.testing.allocator, .exports = try fixture.descs.takeExports() };
    defer data.deinit();
    // Nothing merges: the tables have different semantic-to-memory maps,
    // and that difference reaches both records and the lists above them.
    try std.testing.expectEqual(count, data.exports.len);
}

test "issue 15255: equal-size scalar children and distinct capture identities survive descriptor sharing" {
    var fixture: TestFixture = undefined;
    try fixture.init(.u32);
    defer fixture.deinit();
    const descs = &fixture.descs;
    const store = &fixture.store;
    for ([_]types.Primitive{ .i64, .u64 }) |scalar| {
        const ty = try store.primitive(scalar);
        _ = try descs.descriptorSlot(try store.intern(.{ .list = ty }));
        const function = try store.intern(.{ .function = .{ .args = &.{ty}, .ret = ty, .effectful = false } });
        // A descriptor may first be reserved as an ordinary argument record.
        _ = try descs.argsDescriptor(1, &.{function}, .none, false);
        _ = try descs.argsDescriptor(1, &.{function}, .none, true);
    }
    var data = LirProgram.FrozenStaticData{ .allocator = std.testing.allocator, .exports = try descs.takeExports() };
    defer data.deinit();
    var captures: usize = 0;
    var headers: usize = 0;
    for (data.exports) |item| {
        if (item.distinct != null) captures += 1;
        if (item.bytes.len == desc_format.TypeDesc.layout(descs.width).size) headers += 1;
    }
    try std.testing.expectEqual(2, captures);
    // Two captures, two lists, two scalar leaves, one opaque word and one
    // shared erased callable.
    try std.testing.expectEqual(8, headers);
}

test "issue 14481: linked entry points follow descriptor demand, not descriptor presence" {
    var fixture: TestFixture = undefined;
    try fixture.init(.u32);
    defer fixture.deinit();
    const store = &fixture.store;
    const descs = &fixture.descs;
    const number = try store.primitive(.u64);
    const decimal = try store.primitive(.dec);
    const floats = try store.intern(.{ .list = try store.primitive(.f32) });
    const strings = try store.intern(.{ .tuple = &.{ number, try store.primitive(.str) } });
    for ([_]TypeId{ number, decimal, floats, strings }) |ty| _ = try descs.descriptorSlot(ty);
    try descs.demandWord(.{ .desc = floats }, .eq);
    try descs.demandWord(.{ .desc = decimal }, .hash);
    try descs.demandWord(.{ .desc = strings }, .inspect);
    try descs.demandWord(.{ .desc = number }, .list_item);
    _ = try descs.drainDemand();
    try std.testing.expect(descs.linkedCalls().list == .plain);
    try std.testing.expect(descs.linkedCalls().inspect == .roc_desc_inspect_basic);

    try descs.demandWord(.{ .desc = decimal }, .inspect);
    _ = try descs.drainDemand();
    try std.testing.expect(descs.linkedCalls().inspect == .roc_desc_inspect_dec);

    try descs.demandWord(.{ .desc = strings }, .list_item);
    try descs.demandWord(.{ .desc = floats }, .inspect);
    _ = try descs.drainDemand();
    try std.testing.expect(descs.linkedCalls().list == .general);
    try std.testing.expect(descs.linkedCalls().inspect == .roc_desc_inspect);
}

test "capture record descriptors retain producer records, and only a storing program's data names them" {
    const Keeps = enum { nothing, unit, storing_program };
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| for (std.enums.values(Keeps)) |keeps| {
        const retains = keeps != .nothing;
        const storing = keeps == .storing_program;
        var fixture: TestFixture = undefined;
        try fixture.init(width);
        defer fixture.deinit();
        fixture.descs.retain_captures = retains;
        fixture.descs.data_ordinals = storing;
        const ty = try fixture.store.primitive(.u64);
        // Identical shapes cannot confer capture-record purpose.
        const arguments = try fixture.descs.argsDescriptor(3, &.{ty}, .none, false);
        try std.testing.expectEqual(@as(usize, 0), fixture.descs.captured_records.items.len);
        const capture = try fixture.descs.argsDescriptor(3, &.{ty}, .none, true);
        const size = desc_format.TypeDesc.layout(fixture.descs.width).size;
        try std.testing.expectEqual(@as(usize, size), fixture.descs.exports.items[arguments.node].bytes.len);
        try std.testing.expectEqual(@as(usize, size + @as(u32, if (storing) @sizeOf(u32) else 0)), fixture.descs.exports.items[capture.node].bytes.len);
        try std.testing.expectEqual(@as(usize, @intFromBool(retains)), fixture.descs.captured_records.items.len);
        if (!storing) try std.testing.expectEqual(arguments, capture);
        try std.testing.expectEqual(capture, try fixture.descs.argsDescriptor(3, &.{ty}, .none, true));
        try std.testing.expectEqual(@as(usize, @intFromBool(retains)), fixture.descs.captured_records.items.len);
    };
}

test "argument record descriptors keep declared order at natural alignment" {
    var fixture: TestFixture = undefined;
    try fixture.init(.u64);
    defer fixture.deinit();
    const byte = try fixture.store.primitive(.u8);
    const word = try fixture.store.primitive(.u64);
    const args = try fixture.descs.argsDescriptor(0, &.{ byte, word, byte }, .none, false);
    try std.testing.expectEqual(args, try fixture.descs.argsDescriptor(0, &.{ byte, word, byte }, .none, false));
    try std.testing.expectEqual(@as(u32, 24), fixture.headerWord(args.node, .size));
    try std.testing.expectEqual(@as(u32, 3), fixture.headerWord(args.node, .count));
    try std.testing.expectEqual(@as(u8, @backingInt(desc_format.Kind.tuple)), fixture.headerByte(args.node, .kind));
    const flags: desc_format.Flags = @bitCast(fixture.headerByte(args.node, .flags));
    try std.testing.expect(flags.declared_order);
    try std.testing.expect(!flags.contains_refcounted);
    const fields = try fixture.fieldsOf(args.node);
    const field_layout = desc_format.Field.layout(fixture.descs.width);
    for ([_]u32{ 0, 8, 16 }, 0..) |offset, slot| {
        const base_offset: u32 = @as(u32, @intCast(slot)) * field_layout.size;
        try std.testing.expectEqual(@as(u32, @intCast(slot)), std.mem.readInt(u32, fields.bytes[base_offset + field_layout.of(.field_index) ..][0..4], .little));
        try std.testing.expectEqual(offset, std.mem.readInt(u32, fields.bytes[base_offset + field_layout.of(.offset) ..][0..4], .little));
    }
}

test "argument record descriptors lead with words no reference counting reads" {
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        var fixture: TestFixture = undefined;
        try fixture.init(width);
        defer fixture.deinit();
        const text = try fixture.store.primitive(.str);
        const args = try fixture.descs.argsDescriptor(2, &.{text}, .none, false);
        const ptr = width.size();
        try std.testing.expectEqual(@as(u32, 2 * ptr + 3 * ptr), fixture.headerWord(args.node, .size));
        try std.testing.expectEqual(@as(u32, 3), fixture.headerWord(args.node, .count));
        const fields = try fixture.fieldsOf(args.node);
        const fields_size = 3 * desc_format.Field.layout(fixture.descs.width).size;
        // One reference-counted slot, the string's, at memory position 2.
        try std.testing.expectEqual(@as(usize, fields_size + 8), fields.bytes.len);
        try std.testing.expectEqual(@as(u32, 1), std.mem.readInt(u32, fields.bytes[fields_size..][0..4], .little));
        try std.testing.expectEqual(@as(u32, 2), std.mem.readInt(u32, fields.bytes[fields_size + 4 ..][0..4], .little));
        // The leading words share the opaque word's descriptor.
        const opaque_node = (try fixture.descs.opaqueWord()).node;
        var opaque_words: u32 = 0;
        for (fields.relocations) |relocation| {
            if (@backingInt(relocation.target.data_symbol) == opaque_node) opaque_words += 1;
        }
        try std.testing.expectEqual(@as(u32, 2), opaque_words);
    }
}

test "type tables are reserved once per worker and inputs, then filled" {
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        var fixture: TestFixture = undefined;
        try fixture.init(width);
        defer fixture.deinit();
        const number = try fixture.store.primitive(.u64);
        const worker: WorkerId = @fromBackingInt(4);
        const inputs = [_]StaticDescs.CaptureWord{ .{ .desc = number }, .zero };
        const reserved = try fixture.descs.table(worker, &inputs);
        try std.testing.expectEqual(reserved, try fixture.descs.table(worker, &inputs));
        try std.testing.expect(!std.meta.eql(reserved, try fixture.descs.table(@fromBackingInt(5), &inputs)));
        const first = fixture.descs.nextUnfilledTable() orelse return error.TestUnexpectedResult;
        try std.testing.expectEqual(reserved, first.reserved);
        for (inputs, first.inputs) |expected, actual| try std.testing.expect(StaticDescs.captureWordsEqual(expected, actual));
        _ = fixture.descs.nextUnfilledTable() orelse return error.TestUnexpectedResult;
        try std.testing.expect(fixture.descs.nextUnfilledTable() == null);

        // A table reaching itself: its second word addresses it.
        const args = try fixture.descs.argsDescriptor(1, &.{number}, .none, false);
        try fixture.descs.fillTable(first, &.{ .{ .desc = number }, .zero, .{ .table = reserved.node }, .{ .node = args.node } });
        const filled = fixture.descs.exports.items[reserved.node];
        const ptr = width.size();
        try std.testing.expectEqual(@as(usize, 4 * ptr), filled.bytes.len);
        try std.testing.expectEqual(@as(usize, 3), filled.relocations.len);
        try std.testing.expectEqual(@as(u32, 0), filled.relocations[0].offset);
        try std.testing.expectEqual(fixture.descs.desc_slots.get(.{ .ty = number, .recursive_box = false }).?.node, @backingInt(filled.relocations[0].target.data_symbol));
        try std.testing.expectEqual(LIR.tableEntryOffset(2, ptr), filled.relocations[1].offset);
        try std.testing.expectEqual(reserved.node, @backingInt(filled.relocations[1].target.data_symbol));
        try std.testing.expectEqual(LIR.tableEntryOffset(3, ptr), filled.relocations[2].offset);
        try std.testing.expectEqual(args.node, @backingInt(filled.relocations[2].target.data_symbol));
    }
}

test "override scopes are interned by content and restricted to a type's reach" {
    var fixture: TestFixture = undefined;
    try fixture.init(.u64);
    defer fixture.deinit();
    const store = &fixture.store;
    const checked = @import("check").CheckedModule;
    const allocator = std.testing.allocator;
    var declarations: checked.CheckedTypeStore = .{};
    defer declarations.deinit(allocator);
    declarations.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(allocator, std.testing.io, 0));
    // These opaque nominals are compared by identity only: scope traversal
    // never opens a backing for these has_backing=false nodes.
    const unit = try declarations.appendSyntheticPayloadRoot(allocator, .empty_record);
    var empty: Common.EmptyCheckedModulesForTest = undefined;
    try empty.init(allocator);
    defer empty.deinit(allocator);
    // The nominals are declared by the empty module, under its own identity.
    const declaring_module = try empty.artifact.canonical_names.internModuleIdentity(&empty.artifact.module_identity.stable_hash);
    var declaration_ids: [2]checked.CheckedNominalDeclarationId = undefined;
    for (&declaration_ids, 0..) |*id, index| {
        id.* = @fromBackingInt(@intCast(declarations.nominal_declarations.items().len));
        try declarations.appendNominalDeclaration(allocator, .{
            .id = id.*,
            .nominal = .{ .module = declaring_module, .source_decl = @intCast(index) },
            .source_statement = @intCast(index),
            .declaration_root = unit,
            .backing = unit,
        });
    }
    var module_view = empty.view();
    module_view.checked_types = declarations.view();
    const module = try fixture.modules.add(&module_view);
    const name = try store.internName("Local");
    const local = try store.intern(.{ .nominal = .{
        .decl = .{ .module = module, .decl = .some(declaration_ids[0]) },
        .args = &.{},
        .name = name,
        .is_opaque = true,
        .builtin = null,
        .has_backing = false,
    } });
    const other = try store.intern(.{ .nominal = .{
        .decl = .{ .module = module, .decl = .some(declaration_ids[1]) },
        .args = &.{},
        .name = name,
        .is_opaque = true,
        .builtin = null,
        .has_backing = false,
    } });
    const local_methods: StaticDescs.ScopedMethods = .{ .nominal = local, .methods = .{ null, null, .{ .callable = 9 } } };
    const other_methods: StaticDescs.ScopedMethods = .{ .nominal = other, .methods = .{ .{ .callable = 7 }, null, null } };
    const both = try fixture.descs.internScope(&.{ local_methods, other_methods });
    try std.testing.expectEqual(both, try fixture.descs.internScope(&.{ other_methods, local_methods }));
    try std.testing.expectEqual(StaticDescs.ScopeId.none, try fixture.descs.internScope(&.{}));

    const number = try store.primitive(.u64);
    const holds_local = try store.intern(.{ .list = try store.intern(.{ .tuple = &.{ number, local } }) });
    try std.testing.expectEqual(StaticDescs.ScopeId.none, try fixture.descs.restrictScope(both, number));
    try std.testing.expectEqual(try fixture.descs.internScope(&.{local_methods}), try fixture.descs.restrictScope(both, holds_local));
    const holds_both = try store.intern(.{ .tuple = &.{ other, holds_local } });
    try std.testing.expectEqual(both, try fixture.descs.restrictScope(both, holds_both));
    try std.testing.expect(std.meta.eql(local_methods.methods, fixture.descs.scopedMethods(both, local).?));
    try std.testing.expect(fixture.descs.scopedMethods(both, number) == null);
}

test "coercion plans copy a pair of descriptors that represent values alike" {
    var fixture: TestFixture = undefined;
    try fixture.init(.u64);
    defer fixture.deinit();
    const store = &fixture.store;
    const number = try store.primitive(.u64);
    const a = try store.internName("A");
    const b = try store.internName("B");
    const c = try store.internName("C");
    // Widening `[A, B(U64)]` by `C`, which sorts last and has no payload,
    // keeps every discriminant and the union's size: a list of either is
    // the same bytes.
    const narrow = try store.intern(.{ .tag_union = .{ .tags = &.{ .{ .name = a, .payloads = &.{} }, .{ .name = b, .payloads = &.{number} } }, .ext = null } });
    const wide = try store.intern(.{ .tag_union = .{ .tags = &.{ .{ .name = a, .payloads = &.{} }, .{ .name = b, .payloads = &.{number} }, .{ .name = c, .payloads = &.{} } }, .ext = null } });
    const alike = try fixture.descs.adaptPlan(.{ .desc = try store.intern(.{ .list = narrow }) }, .{ .desc = try store.intern(.{ .list = wide }) });
    const plan_layout = desc_format.AdaptPlan.layout(.u64);
    try std.testing.expectEqual(@as(u8, @backingInt(desc_format.AdaptKind.copy)), fixture.descs.exports.items[alike].bytes[plan_layout.of(.kind)]);
    // Widening `[B(U64), C]` by `A`, which sorts first, moves `B` and `C`
    // to new discriminants: the list's items are re-tagged.
    const shifted_from = try store.intern(.{ .tag_union = .{ .tags = &.{ .{ .name = b, .payloads = &.{number} }, .{ .name = c, .payloads = &.{} } }, .ext = null } });
    const rebuilt = try fixture.descs.adaptPlan(.{ .desc = try store.intern(.{ .list = shifted_from }) }, .{ .desc = try store.intern(.{ .list = wide }) });
    try std.testing.expectEqual(@as(u8, @backingInt(desc_format.AdaptKind.list)), fixture.descs.exports.items[rebuilt].bytes[plan_layout.of(.kind)]);
}
