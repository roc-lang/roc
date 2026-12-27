//! Stored function values of `.boxy` compile-time evaluation (design.md
//! "Stored Function Values").
//!
//! A function value under `.boxy` is an erased callable: a worker's code and
//! what the worker captured, which is values, the descriptors of its scope's
//! type variables, and dictionaries, themselves erased callables. A stored
//! function records exactly that: a worker recipe, value captures as constant
//! store nodes, and an immutable graph of descriptors with their override
//! scopes, callable captures, and table inputs. Restoring it reserves the graph
//! before connecting its edges. No runtime constructor is emitted.
//!
//! The recipe is bytes the constant store keeps opaque but for its first
//! two tables: the modules it names, by checked key, each once, which the
//! store reads to name a stored function in an identity by its modules' link
//! names and to move it to the modules' current versions
//! (`ConstStore.recipeModuleKeys`), and the position of each template it
//! names, which the store leaves out of what names the function
//! (`ConstStore.recipeBody`). Then come a table of the types the recipe
//! names, generic where the worker's own types are, then the worker, then
//! the capture graph and its table-input and capture-descriptor roots. Every
//! module reference is an index into the first table. A worker is named as
//! its identity names it (`Program.workerIdentity`), but for its module: a
//! template by its name within its module (`Program.templateNameWithin`) and
//! an index into the positions table, a lambda by its owner and its place
//! among the owner's nested procedure sites, a default by its place among its
//! module's defaults. Nothing after the module table names a module itself,
//! as the lowering that stores a recipe and the one that reads it can name
//! modules differently.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const check = @import("check");
const layout = @import("layout");
const lir_core = @import("lir_core");
const boxy_runtime = @import("boxy_runtime");

const types = @import("types.zig");
const Tables = @import("tables.zig");
const lower = @import("lower.zig");
const const_schema = @import("const_schema.zig");
const const_store = check.ConstStore;
const Codec = @import("codec.zig");
const body = @import("body.zig");
const StaticDescs = @import("static_descs.zig").StaticDescs;

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;
const LIR = lir_core.LIR;
const checked_names = check.CheckedNames;
const LirProgram = lir_core.Program;
const TypeDesc = boxy_runtime.desc.TypeDesc;
const TypeId = types.TypeId;
const Program = lower.Program;
const WorkerId = lower.WorkerId;
const invariant = types.invariant;

/// What a worker's erased callable captures: `values`, then its type
/// table, which has `inputs` inputs, unless it has none.
pub const CaptureShape = struct {
    values: []const TypeId,
    inputs: u32,
    /// Where the descriptors of the variables `values` mention are: the
    /// callable's table first, then each creator's table its scope is read
    /// through (`Tables.InputLayout`).
    scope: []const ScopeLevel,
    /// The callable is an immortal dictionary (`Builder.composeDictionary`).
    composed: bool,
};

/// One table of a captured table's chain: whether its first input is its
/// creator's table, how many variables its creator's scope has, and how
/// many inputs describe the variables its own scope adds, which follow the
/// creator's table.
pub const ScopeLevel = struct { scope_table: bool, inherited_descs: u32, own_descs: u32 };

/// The capture shape of `id`, which is a worker some body packs as a
/// function value.
pub fn captureShape(program: *Program, id: WorkerId) Allocator.Error!CaptureShape {
    const worker = program.worker(id).*;
    const values: []const TypeId, const composed = switch (worker.key) {
        .lambda, .adapter => .{ worker.capture_types, false },
        .codec => |index| .{ worker.capture_types, program.codec.pieces.items[index].kind == .constructor },
        .method_entry, .structural, .structural_map, .crash_dictionary, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => .{ &.{}, true },
        .template, .default, .root, .static_data, .inline_literal, .convert => invariant("a worker that is no function value reached a stored function"),
    };
    // A procedure whose calls pass its table captures none.
    if (program.perCall(id)) return .{ .values = values, .inputs = 0, .scope = &.{}, .composed = composed };
    var scope: std.ArrayList(ScopeLevel) = .empty;
    var current = id;
    while (true) {
        const inputs = program.inputLayout(current);
        try scope.append(program.arena.allocator(), .{ .scope_table = inputs.scope_table, .inherited_descs = inputs.inherited.descs, .own_descs = inputs.own.descs });
        if (!inputs.scope_table) break;
        current = program.worker(current).key.lambda.outer;
    }
    return .{ .values = values, .inputs = program.inputCount(id), .scope = scope.items, .composed = composed };
}

/// The types the descriptors of a captured table's scope describe, by
/// variable: `roots` are the table's inputs in `graph`, and `scope` says
/// where each variable's descriptor is in them or in its creators' tables.
fn captureBinding(allocator: Allocator, graph: CaptureGraph, roots: []const u32, scope: []const ScopeLevel) Allocator.Error![]TypeId {
    if (scope.len == 0) return try allocator.alloc(TypeId, 0);
    const bound = try allocator.alloc(TypeId, scope[0].inherited_descs + scope[0].own_descs);
    errdefer allocator.free(bound);
    var refs = roots;
    for (scope) |level| {
        const first: u32 = @intFromBool(level.scope_table);
        for (0..level.own_descs) |index| bound[level.inherited_descs + index] = try captureType(graph, refs[first + index]);
        if (!level.scope_table) {
            if (level.inherited_descs != 0) invariant("a captured table inherits a scope through no table");
            break;
        }
        refs = switch (try graph.get(refs[0])) {
            .table => |table| table.inputs,
            .desc, .callable, .zero => invariant("a captured lambda table's first input is not its creator's table"),
        };
    }
    return bound;
}

/// One captured value of a stored function: read it at `ptr`, by `plan`,
/// at `layout_idx`.
pub const Capture = struct {
    plan: LirProgram.ConstPlanId,
    layout_idx: layout.Idx,
    /// The captured value's type, which the const store writer steps into
    /// the types of its parts (`partType`) and stores a part holding no
    /// function at (`storedType`).
    ty: TypeId,
    ptr: [*]u8,
};

/// A function value read from a compile-time program.
pub const Described = struct {
    /// Owned by the `allocator` `describe` was given.
    recipe: []const u8,
    /// Its value captures. Immutable table captures are explicit recipe edges.
    /// Owned by the same allocator.
    captures: []const Capture,
};

/// What a function value holds, by where its capture record holds it.
pub const Held = struct {
    /// The record's size in bytes.
    size: u32,
    /// The offsets of the record's words that name immutable data: a dynamic
    /// record's descriptor and capacity, then the type table's address.
    words: [body.Builder.capture_record_leading_words + 1]u32 = undefined,
    word_count: u32 = 0,
    /// The captured values. Owned by the allocator the read was given.
    captures: []const Capture,
};

/// A completed table's capture graph. These are producer records, not requests
/// to resolve methods from types. References may point forward or form cycles.
const CaptureNode = union(enum(u8)) {
    desc: struct { ty: TypeId, scoped: []const CaptureOverride },
    callable: struct { worker: CaptureWorker, captures: []const u32 },
    table: struct { worker: CaptureWorker, inputs: []const u32 },
    zero,
};
const CaptureOverride = struct { nominal: TypeId, methods: [3]?u32 };

/// A capture graph's nodes, by index.
const CaptureGraph = union(enum) {
    nodes: []const CaptureNode,
    imported: *ImportedMetadata,

    fn get(self: CaptureGraph, index: u32) Allocator.Error!CaptureNode {
        return switch (self) {
            .nodes => |nodes| nodes[index],
            .imported => |metadata| try metadata.node(index),
        };
    }
};
const CaptureWorker = union(enum) {
    local: WorkerId,
    encoded: struct { bytes: []const u8, modules: []const [32]u8, types: []const TypeId, imported: ?*ImportedMetadata, templates: []const u8, link_names: bool },

    fn reader(encoded: @FieldType(CaptureWorker, "encoded"), program: *Program) Decoder {
        return .{ .program = program, .bytes = encoded.bytes, .modules = encoded.modules, .table = @constCast(encoded.types), .imported = encoded.imported, .templates = encoded.templates, .link_names = encoded.link_names };
    }

    fn resolve(self: *const CaptureWorker, program: *Program) Allocator.Error!WorkerId {
        return switch (self.*) {
            .local => |id| id,
            .encoded => |encoded| blk: {
                var input = reader(encoded, program);
                break :blk try input.worker();
            },
        };
    }
};

const CaptureGraphBuilder = struct {
    retained: *Retained,
    /// Serialization-local storage; none of these edges escape the encoder.
    scratch: Allocator,
    nodes: std.ArrayList(CaptureNode) = .empty,
    words: std.HashMapUnmanaged(StaticDescs.CaptureWord, u32, StaticDescs.WordContext, std.hash_map.default_max_load_percentage) = .empty,

    fn deinit(self: *CaptureGraphBuilder) void {
        self.words.deinit(self.retained.allocator);
        self.nodes.deinit(self.retained.allocator);
    }

    fn word(self: *CaptureGraphBuilder, value: StaticDescs.CaptureWord) Allocator.Error!u32 {
        const allocator = self.retained.allocator;
        const scratch = self.scratch;
        const entry = try self.words.getOrPut(allocator, value);
        if (entry.found_existing) return entry.value_ptr.*;
        const index: u32 = @intCast(self.nodes.items.len);
        entry.value_ptr.* = index;
        try self.nodes.append(allocator, undefined);
        const producer = &self.retained.program.static_descs;
        const node: CaptureNode = switch (value) {
            .desc => |ty| .{ .desc = .{ .ty = ty, .scoped = &.{} } },
            .scoped_desc => |scoped| blk: {
                const entries = producer.scopeEntries(scoped.scope);
                const overrides = try scratch.alloc(CaptureOverride, entries.len);
                for (entries, overrides) |source, *override| {
                    override.* = .{ .nominal = source.nominal, .methods = undefined };
                    for (source.methods, &override.methods) |method, *out| out.* = if (method) |capture| try self.word(capture) else null;
                }
                break :blk .{ .desc = .{ .ty = scoped.ty, .scoped = overrides } };
            },
            .callable => |id| blk: {
                const callable = producer.captured_callables.get(id) orelse invariant("an immutable capture has no callable producer record");
                const worker = self.retained.workers.get(callable.identity) orelse invariant("an immutable capture has no worker producer record");
                break :blk .{ .callable = .{ .worker = .{ .local = worker }, .captures = try self.span(callable.words) } };
            },
            .table => |id| blk: {
                const ordinal = producer.captured_tables.get(id) orelse invariant("an immutable capture has no table producer record");
                const table = producer.unfilled_tables.items[ordinal];
                break :blk .{ .table = .{ .worker = .{ .local = table.worker }, .inputs = try self.span(table.inputs) } };
            },
            .zero => .zero,
            .node, .int => invariant("a function table input captures neither a descriptor nor a callable"),
        };
        self.nodes.items[index] = node;
        return index;
    }

    fn span(self: *CaptureGraphBuilder, values: []const StaticDescs.CaptureWord) Allocator.Error![]const u32 {
        const refs = try self.scratch.alloc(u32, values.len);
        for (refs, values) |*ref, value| ref.* = try self.word(value);
        return refs;
    }
};

fn encodeCaptureRefs(encoder: *Encoder, refs: []const u32) Allocator.Error!void {
    try encoder.word(@intCast(refs.len));
    for (refs) |ref| try encoder.word(ref);
}

fn encodeCaptureWorker(encoder: *Encoder, worker: CaptureWorker) Allocator.Error!void {
    const size_at = encoder.bytes.items.len;
    try encoder.word(0);
    const start = encoder.bytes.items.len;
    switch (worker) {
        .local => |id| try encoder.worker(id),
        .encoded => |encoded| {
            var input = CaptureWorker.reader(encoded, encoder.program);
            try encoder.importWorker(&input);
        },
    }
    std.mem.writeInt(u32, encoder.bytes.items[size_at..][0..4], @intCast(encoder.bytes.items.len - start), .little);
}

fn encodeCaptureGraph(encoder: *Encoder, graph: []const CaptureNode) Allocator.Error!void {
    try encoder.word(@intCast(graph.len));
    for (graph) |node| {
        try encoder.bytes.append(encoder.allocator, @backingInt(std.meta.activeTag(node)));
        switch (node) {
            .desc => |desc| {
                try encoder.typeOf(desc.ty);
                try encoder.word(@intCast(desc.scoped.len));
                for (desc.scoped) |override| {
                    try encoder.typeOf(override.nominal);
                    for (override.methods) |method| {
                        try encoder.bytes.append(encoder.allocator, @intFromBool(method != null));
                        if (method) |ref| try encoder.word(ref);
                    }
                }
            },
            .callable => |callable| {
                try encodeCaptureWorker(encoder, callable.worker);
                try encodeCaptureRefs(encoder, callable.captures);
            },
            .table => |table| {
                try encodeCaptureWorker(encoder, table.worker);
                try encodeCaptureRefs(encoder, table.inputs);
            },
            .zero => {},
        }
    }
}

fn decodeCaptureRefs(input: *Decoder) Allocator.Error![]const u32 {
    const refs = try input.program.arena.allocator().alloc(u32, input.word());
    for (refs) |*ref| ref.* = input.word();
    return refs;
}

fn decodeCaptureWorker(input: *Decoder, type_table: []const TypeId) CaptureWorker {
    const len = input.word();
    return .{ .encoded = .{ .bytes = input.take(len), .modules = input.modules, .types = type_table, .imported = input.imported, .templates = input.templates, .link_names = input.link_names } };
}

fn decodeCaptureGraph(input: *Decoder) Allocator.Error![]const CaptureNode {
    const arena = input.program.arena.allocator();
    const type_table = try arena.dupe(TypeId, input.table);
    const nodes = try arena.alloc(CaptureNode, input.word());
    for (nodes) |*node| node.* = try decodeCaptureNode(input, type_table);
    return nodes;
}

fn decodeCaptureNode(input: *Decoder, type_table: []const TypeId) Allocator.Error!CaptureNode {
    const tag: std.meta.Tag(CaptureNode) = @fromBackingInt(input.byte());
    return switch (tag) {
        .desc => blk: {
            const ty = try input.typeOf();
            const scoped = try input.program.arena.allocator().alloc(CaptureOverride, input.word());
            for (scoped) |*override| {
                override.* = .{ .nominal = try input.typeOf(), .methods = undefined };
                for (&override.methods) |*method| method.* = if (input.byte() != 0) input.word() else null;
            }
            break :blk .{ .desc = .{ .ty = ty, .scoped = scoped } };
        },
        .callable => blk: {
            const worker = decodeCaptureWorker(input, type_table);
            break :blk .{ .callable = .{ .worker = worker, .captures = try decodeCaptureRefs(input) } };
        },
        .table => blk: {
            const worker = decodeCaptureWorker(input, type_table);
            break :blk .{ .table = .{ .worker = worker, .inputs = try decodeCaptureRefs(input) } };
        },
        .zero => .zero,
    };
}

fn captureType(graph: CaptureGraph, index: u32) Allocator.Error!TypeId {
    return switch (try graph.get(index)) {
        .desc => |desc| desc.ty,
        .callable, .table, .zero => invariant("a table descriptor input has no type"),
    };
}

/// Keep only the completed value's reachable capture graph, in root order.
/// Unrelated tables of a cached producer are not part of the stored value.
const CaptureSelection = struct {
    allocator: Allocator,
    scratch: Allocator,
    source: CaptureGraph,
    domain: [32]u8 = @splat(0),
    nodes: std.ArrayList(CaptureNode) = .empty,
    indices: std.AutoHashMapUnmanaged(struct { domain: [32]u8, index: u32 }, u32) = .empty,

    fn deinit(self: *CaptureSelection) void {
        self.nodes.deinit(self.allocator);
        self.indices.deinit(self.allocator);
    }

    fn ref(self: *CaptureSelection, old: u32) Allocator.Error!u32 {
        const entry = try self.indices.getOrPut(self.allocator, .{ .domain = self.domain, .index = old });
        if (entry.found_existing) return entry.value_ptr.*;
        const index: u32 = @intCast(self.nodes.items.len);
        entry.value_ptr.* = index;
        try self.nodes.append(self.allocator, undefined);
        const node: CaptureNode = switch (try self.source.get(old)) {
            .desc => |desc| blk: {
                const scoped = try self.scratch.dupe(CaptureOverride, desc.scoped);
                for (scoped) |*override| for (&override.methods) |*method| {
                    if (method.*) |id| method.* = try self.ref(id);
                };
                break :blk .{ .desc = .{ .ty = desc.ty, .scoped = scoped } };
            },
            .callable => |callable| .{ .callable = .{ .worker = callable.worker, .captures = try self.span(callable.captures) } },
            .table => |table| .{ .table = .{ .worker = table.worker, .inputs = try self.span(table.inputs) } },
            .zero => .zero,
        };
        self.nodes.items[index] = node;
        return index;
    }

    fn span(self: *CaptureSelection, refs: []const u32) Allocator.Error![]const u32 {
        const out = try self.scratch.alloc(u32, refs.len);
        for (refs, out) |old, *new| new.* = try self.ref(old);
        return out;
    }
};

/// A lowered compile-time program's types and workers, kept for reading the
/// function values it evaluates to. `lir_result` of each call is where the
/// program's result lives after lowering moved it out of the `Program`.
pub const Retained = struct {
    allocator: Allocator,
    program: *Program,
    workers: std.AutoHashMapUnmanaged(LIR.ProcIdentity, WorkerId) = .empty,
    metadata: ?MetadataSource = null,
    imported: std.AutoHashMapUnmanaged([32]u8, *ImportedMetadata) = .empty,

    /// Free the retained program and everything read from it.
    pub fn deinit(self: *Retained) void {
        self.workers.deinit(self.allocator);
        self.imported.deinit(self.allocator);
        self.program.release();
        self.allocator.destroy(self.program);
        self.allocator.destroy(self);
    }

    /// The code of a function value: a procedure of this program, or a
    /// function of the linked object `owner`.
    pub const Code = union(enum) {
        proc: LIR.LirProcSpecId,
        external: struct { owner: [32]u8, identity: LIR.ProcIdentity },
    };

    /// Describe the function value of `code` whose capture record is at
    /// `capture`, stored in the constants of the module with checked key
    /// `store_module`.
    pub fn describe(self: *Retained, allocator: Allocator, result: *LirProgram.Result, store_module: checked.ModuleId, code: Code, capture: [*]u8) Allocator.Error!Described {
        self.program.result = result.*;
        defer result.* = self.program.result;
        const shape, const source = try self.recipeOf(code);
        return try self.describeCapture(allocator, self.program.moduleByKey(store_module).index, shape, source, capture);
    }

    /// What the function value of `code` whose capture record is at `capture`
    /// holds.
    pub fn holds(self: *Retained, allocator: Allocator, result: *LirProgram.Result, code: Code, capture: [*]u8) Allocator.Error!Held {
        self.program.result = result.*;
        defer result.* = self.program.result;
        const shape, const source = try self.recipeOf(code);
        return try self.heldBy(allocator, shape, source, capture);
    }

    fn recipeOf(self: *Retained, code: Code) Allocator.Error!struct { CaptureShape, Recipe } {
        switch (code) {
            .proc => |proc| {
                const worker_id = self.workers.get(self.program.result.store.getProcSpecImmediate(proc).identity) orelse
                    invariant("a stored function value's code is no worker of its program");
                return .{ try captureShape(self.program, worker_id), .{ .local = worker_id } };
            },
            .external => |external| {
                const imported = try self.importMetadata(external.owner);
                const function = try imported.function(external.identity) orelse invariant("a cached function's metadata has no such worker");
                return .{ function.shape, .{ .imported = .{ .metadata = imported, .function = function } } };
            },
        }
    }

    /// The type of a captured value (`Capture.ty`) and of its parts.
    pub const PartTypeId = TypeId;

    /// How a part of a stored value is reached from the value holding it,
    /// as the value's const plan reaches the part's plan
    /// (`const_schema.constPlanOf`).
    pub const PartStep = union(enum) {
        list_item,
        box_payload,
        /// A record's field, as its storage slot, or a tuple's item.
        component: u32,
        /// Payload `index` of the tag at position `variant` among its
        /// type's tags, the variant's discriminant in the type's plan.
        tag_payload: struct { variant: u32, index: u32 },
        nominal_backing,
    };

    /// The type of the part `step` reaches of a value of type `ty`.
    pub fn partType(self: *Retained, result: *LirProgram.Result, ty: TypeId, step: PartStep) Allocator.Error!TypeId {
        const program = self.program;
        program.result = result.*;
        defer result.* = program.result;
        const store = &program.store;
        return switch (step) {
            .nominal_backing => try program.layouts.converter.backing(ty),
            .list_item => switch (store.get(ty)) {
                .list => |item| item,
                .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => invariant("a stored list's type is no list"),
            },
            .box_payload => switch (store.get(ty)) {
                .box => |payload| payload,
                .primitive, .empty_record, .record, .tuple, .tag_union, .list, .nominal, .function, .variable => invariant("a stored box's type is no box"),
            },
            .component => |index| switch (store.get(ty)) {
                .tuple => |items| store.span(items)[index],
                .record => |record| try program.layouts.fieldStorage(store.fieldSpan(record.fields)[index]),
                .primitive, .empty_record, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a stored product's type is no product"),
            },
            .tag_payload => |payload| switch (store.get(ty)) {
                .tag_union => |tag_union| store.span(store.tagSpan(tag_union.tags)[payload.variant].payloads)[payload.index],
                .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => invariant("a stored tag's type is no tag union"),
            },
        };
    }

    /// Whether `ty` holds no type variable, a function type's included:
    /// its stored type names every type it holds.
    pub fn typeIsVariableFree(self: *Retained, result: *LirProgram.Result, ty: TypeId) bool {
        const program = self.program;
        program.result = result.*;
        defer result.* = program.result;
        return program.store.isVariableFree(ty);
    }

    /// The stored type of a part of type `ty` holding no function, in
    /// `result`'s types.
    pub fn storedType(self: *Retained, result: *LirProgram.Result, ty: TypeId) Allocator.Error!const_store.ConstTypeId {
        const program = self.program;
        program.result = result.*;
        defer result.* = program.result;
        return try const_schema.constTypeOf(program, ty);
    }

    /// The producer of the table or capture-record descriptor at `address`,
    /// or null for one of the retained program's own.
    fn importedData(self: *const Retained, address: [*]const u8) ?MetadataSource.DataOrigin {
        const source = self.metadata orelse return null;
        return source.dataAt(source.context, @intFromPtr(address));
    }

    fn importMetadata(self: *Retained, owner: [32]u8) Allocator.Error!*ImportedMetadata {
        if (self.imported.get(owner)) |loaded| return loaded;
        const source = self.metadata orelse invariant("a cached function has no metadata source");
        const loaded = try self.program.arena.allocator().create(ImportedMetadata);
        loaded.* = .{ .program = self.program, .index = try source.get(source.context, owner) };
        try self.imported.put(self.allocator, owner, loaded);
        return loaded;
    }

    const Recipe = union(enum) {
        local: WorkerId,
        imported: struct { metadata: *ImportedMetadata, function: ImportedFunction },
    };

    /// What the erased callable of a worker holds at `capture`, read from its
    /// producer's records. Freed with `deinit`.
    const OpenedCapture = struct {
        allocator: Allocator,
        capture: [*]u8,
        shape: CaptureShape,
        /// Whether the record is a dynamic one: its own descriptor and
        /// capacity, the type table, then the values. A closed record is its
        /// values, then the type table.
        open: bool,
        /// Where each value is, then the table's word when there is one.
        offsets: []u32,
        size: u32,
        /// Edge arrays of the graph, which no result keeps.
        scratch: std.heap.ArenaAllocator,
        local_graph: CaptureGraphBuilder,
        graph: CaptureGraph = .{ .nodes = &.{} },
        /// The table's inputs in `graph`.
        roots: []const u32 = &.{},
        domain: [32]u8 = @splat(0),
        /// The types of the variables the values' types mention.
        bound: []TypeId = &.{},

        fn deinit(self: *OpenedCapture) void {
            self.allocator.free(self.bound);
            self.local_graph.deinit();
            self.scratch.deinit();
            self.allocator.free(self.offsets);
            self.allocator.destroy(self);
        }

        /// The captured values. Owned by `allocator`.
        fn values(self: *const OpenedCapture, program: *Program, allocator: Allocator) Allocator.Error![]const Capture {
            const captures = try allocator.alloc(Capture, self.shape.values.len);
            errdefer allocator.free(captures);
            for (self.shape.values, captures, self.offsets[0..self.shape.values.len]) |generic, *slot, offset| {
                const concrete = try program.substitute(allocator, generic, self.bound);
                slot.* = .{
                    .plan = try const_schema.constPlanOf(program, concrete),
                    .layout_idx = try program.layouts.layoutOf(concrete),
                    .ty = concrete,
                    .ptr = self.capture + offset,
                };
            }
            return captures;
        }
    };

    fn openCapture(self: *Retained, allocator: Allocator, shape: CaptureShape, source: Recipe, capture: [*]u8) Allocator.Error!*OpenedCapture {
        const program = self.program;
        const has_table = shape.inputs != 0;
        const word_count: u32 = @intFromBool(has_table);
        const opened = try allocator.create(OpenedCapture);
        opened.* = .{
            .allocator = allocator,
            .capture = capture,
            .shape = shape,
            .open = undefined,
            .offsets = &.{},
            .size = 0,
            .scratch = .init(allocator),
            .local_graph = undefined,
        };
        opened.local_graph = .{ .retained = self, .scratch = opened.scratch.allocator() };
        errdefer opened.deinit();
        opened.open = !try allClosed(program, shape.values);
        opened.offsets = try allocator.alloc(u32, shape.values.len + word_count);
        const offsets = opened.offsets;
        if (opened.open) {
            const leading = body.Builder.capture_record_leading_words;
            const record_desc: *const TypeDesc = @ptrCast(@alignCast(readWord(capture)));
            for (0..word_count) |index| offsets[shape.values.len + index] = record_desc.fieldOffset(@intCast(leading + index));
            for (0..shape.values.len) |index| offsets[index] = record_desc.fieldOffset(@intCast(leading + word_count + index));
            opened.size = record_desc.size;
        } else if (offsets.len != 0) {
            const record = try closedRecordLayout(program, shape.values, word_count);
            if (record != .zst) {
                const layouts = &program.result.layouts;
                const record_layout = layouts.getLayout(record);
                const struct_idx = record_layout.getStruct().idx;
                for (offsets, 0..) |*offset, index| offset.* = layouts.getStructFieldOffsetByOriginalIndex(struct_idx, @intCast(index));
                opened.size = layouts.layoutSize(record_layout);
            } else {
                @memset(offsets, 0);
            }
        }

        // The table's producer supplies every immutable input and capture
        // edge. Its scope is data, including override callables, not a type
        // from which the receiving body reads the recorded overrides.
        if (!has_table) return opened;
        const address: [*]u8 = @ptrCast(@constCast(readWord(capture + offsets[shape.values.len])));
        if (self.importedData(address)) |origin| {
            const metadata = try self.importMetadata(origin.owner);
            opened.domain = origin.owner;
            opened.roots = try metadata.tableInputs(origin.ordinal);
            if (opened.roots.len != shape.inputs) invariant("an imported table has no matching producer inputs");
            opened.graph = .{ .imported = metadata };
        } else {
            const table_words = switch (source) {
                .local => |id| (program.worker(id).needs orelse invariant("a captured table has no declared needs")).wordCount(),
                .imported => |foreign| foreign.function.table_words,
            };
            const index = readOrdinal(address + LIR.tableEntryOffset(table_words, program.static_descs.width.bytes()));
            const tables = program.static_descs.unfilled_tables.items;
            if (index >= tables.len) invariant("a captured table has no producer record");
            const inputs = tables[index].inputs;
            if (inputs.len != shape.inputs) invariant("a captured table has the wrong input arity");
            opened.roots = try opened.local_graph.span(inputs);
            opened.graph = .{ .nodes = opened.local_graph.nodes.items };
        }
        opened.bound = try captureBinding(allocator, opened.graph, opened.roots, shape.scope);
        return opened;
    }

    fn heldBy(self: *Retained, allocator: Allocator, shape: CaptureShape, source: Recipe, capture: [*]u8) Allocator.Error!Held {
        const opened = try self.openCapture(allocator, shape, source, capture);
        defer opened.deinit();
        var held: Held = .{ .size = opened.size, .captures = try opened.values(self.program, allocator) };
        if (opened.open) for (0..body.Builder.capture_record_leading_words) |index| {
            held.words[index] = @intCast(index * @sizeOf(usize));
        };
        if (opened.open) held.word_count = body.Builder.capture_record_leading_words;
        if (shape.inputs != 0) {
            held.words[held.word_count] = opened.offsets[shape.values.len];
            held.word_count += 1;
        }
        return held;
    }

    fn describeCapture(self: *Retained, allocator: Allocator, store_module: types.ModuleIndex, shape: CaptureShape, source: Recipe, capture: [*]u8) Allocator.Error!Described {
        const program = self.program;
        const opened = try self.openCapture(allocator, shape, source, capture);
        defer opened.deinit();
        const local_graph = &opened.local_graph;

        var recipe = Encoder{ .allocator = allocator, .program = program, .store_module = store_module };
        defer recipe.deinit();
        switch (source) {
            .local => |worker_id| try recipe.worker(worker_id),
            .imported => |foreign| {
                var reader = foreign.metadata.reader(foreign.function.worker);
                try recipe.importWorker(&reader);
            },
        }
        var selected = CaptureSelection{ .allocator = allocator, .scratch = opened.scratch.allocator(), .source = opened.graph, .domain = opened.domain };
        defer selected.deinit();
        const inputs = try selected.span(opened.roots);
        var capture_descs: []const u32 = &.{};
        if (opened.open) {
            const address: [*]const u8 = @ptrCast(readWord(capture));
            const record: ImportedRecord = if (self.importedData(address)) |origin| blk: {
                const metadata = try self.importMetadata(origin.owner);
                selected.domain = origin.owner;
                selected.source = .{ .imported = metadata };
                break :blk try metadata.record(origin.ordinal);
            } else blk: {
                const index = readOrdinal(address + TypeDesc.layout(program.static_descs.width).size);
                const records = program.static_descs.captured_records.items;
                if (index >= records.len) invariant("a capture record descriptor has no producer record");
                const refs = try local_graph.span(records[index].elems);
                selected.domain = @splat(0);
                selected.source = .{ .nodes = local_graph.nodes.items };
                break :blk .{ .leading = records[index].leading, .elems = refs };
            };
            const word_count: u32 = @intFromBool(shape.inputs != 0);
            if (record.leading != body.Builder.capture_record_leading_words + word_count or record.elems.len != shape.values.len) invariant("a captured record has the wrong producer shape");
            capture_descs = try selected.span(record.elems);
        }
        try encodeCaptureGraph(&recipe, selected.nodes.items);
        try encodeCaptureRefs(&recipe, inputs);
        try encodeCaptureRefs(&recipe, capture_descs);

        const captures = try opened.values(program, allocator);
        errdefer allocator.free(captures);
        return .{ .recipe = try recipe.finish(), .captures = captures };
    }
};

/// A callable and its exact symbol index in the producer's native image.
pub const CompiledFunction = struct { identity: LIR.ProcIdentity, symbol: u32 };

/// View of one unit's portable producer records, which only this compiler
/// writes. Debug builds check that the bytes are records it
/// wrote (design.md "Cache storage"); checking performs no allocation and
/// follows only the encoded counts.
pub const MetadataView = struct {
    bytes: []const u8,
    tables_at: usize,
    table_count: u32,
    records_at: usize,
    record_count: u32,
    functions_at: usize,
    function_count: u32,

    pub fn init(bytes: []const u8) error{InvalidMetadata}!MetadataView {
        return try walk(bytes, struct {
            fn start(_: @This(), _: MetadataIndex.Kind, _: u32) error{}!void {}
            fn record(_: @This(), _: MetadataIndex.Kind, _: usize) void {}
        }{});
    }

    /// Read every record in `bytes`, giving `visitor` the count of each kind
    /// before the kind's first record, and where each record starts.
    fn walk(bytes: []const u8, visitor: anytype) (error{InvalidMetadata} || VisitorError(@TypeOf(visitor)))!MetadataView {
        var input = MetadataReader{ .bytes = bytes };
        input.modules = try input.word();
        _ = try input.takeProduct(input.modules, 32);
        const count = try input.word();
        if (checks and count > input.remaining()) return error.InvalidMetadata;
        try visitor.start(.type, count);
        for (0..count) |index| {
            input.types = @intCast(index);
            visitor.record(.type, input.at);
            try input.typeEntry();
        }
        input.types = count;
        const graph_count = try input.word();
        if (checks and graph_count > input.remaining()) return error.InvalidMetadata;
        try visitor.start(.node, graph_count);
        for (0..graph_count) |_| {
            visitor.record(.node, input.at);
            try input.captureNode(graph_count);
        }
        const tables = try input.word();
        if (checks and tables > input.remaining() / 8) return error.InvalidMetadata;
        const tables_at = input.at;
        try visitor.start(.table, tables);
        for (0..tables) |_| {
            visitor.record(.table, input.at);
            _ = try input.word(); // native image symbol
            try input.captureRefs(graph_count);
        }
        const records = try input.word();
        if (checks and records > input.remaining() / 12) return error.InvalidMetadata;
        const records_at = input.at;
        try visitor.start(.record, records);
        for (0..records) |_| {
            visitor.record(.record, input.at);
            _ = try input.word(); // native image symbol
            _ = try input.word(); // leading opaque words
            try input.captureRefs(graph_count);
        }
        const function_count = try input.word();
        if (checks and function_count > input.remaining() / 57) return error.InvalidMetadata;
        const at = input.at;
        try visitor.start(.function, function_count);
        for (0..function_count) |_| {
            visitor.record(.function, input.at);
            _ = try input.take(32);
            _ = try input.word(); // native image symbol
            try input.typeSpan();
            _ = try input.word(); // table input count
            const levels = try input.word();
            if (checks and levels > input.remaining() / 12) return error.InvalidMetadata;
            for (0..levels) |_| {
                _ = try input.word(); // whether the table reads its creator's
                _ = try input.word(); // the creator's scope's variables
                _ = try input.word(); // the variables the table's own inputs describe
            }
            _ = try input.word(); // table words
            try input.boolean();
            const len = try input.word();
            const worker_bytes = try input.take(len);
            if (checks) {
                var worker = MetadataReader{ .bytes = worker_bytes, .modules = input.modules, .types = input.types };
                try worker.worker();
                if (worker.remaining() != 0) return error.InvalidMetadata;
            }
        }
        if (checks and input.remaining() != 0) return error.InvalidMetadata;
        return .{ .bytes = bytes, .tables_at = tables_at, .table_count = tables, .records_at = records_at, .record_count = records, .functions_at = at, .function_count = function_count };
    }

    /// The image symbol of each type table the unit describes, by ordinal.
    pub fn tableSymbols(self: MetadataView) DataSymbolIterator {
        return .{ .input = .{ .bytes = self.bytes, .at = self.tables_at }, .left = self.table_count, .leading_words = 0 };
    }

    /// The image symbol of each capture-record descriptor the unit
    /// describes, by ordinal.
    pub fn recordSymbols(self: MetadataView) DataSymbolIterator {
        return .{ .input = .{ .bytes = self.bytes, .at = self.records_at }, .left = self.record_count, .leading_words = 1 };
    }

    pub const DataSymbolIterator = struct {
        input: MetadataReader,
        left: u32,
        /// The words between an entry's symbol and its graph references.
        leading_words: u32,

        pub fn next(self: *DataSymbolIterator) ?u32 {
            if (self.left == 0) return null;
            self.left -= 1;
            const symbol = self.input.word() catch unreachable; // MetadataView.init read every entry's symbol
            _ = self.input.takeProduct(self.leading_words, 4) catch unreachable; // MetadataView.init read every entry's leading words
            const refs = self.input.word() catch unreachable; // MetadataView.init read every entry's reference count
            _ = self.input.takeProduct(refs, 4) catch unreachable; // MetadataView.init read every entry's references
            return symbol;
        }
    };

    pub fn functions(self: MetadataView) FunctionIterator {
        return .{ .input = .{ .bytes = self.bytes, .at = self.functions_at }, .left = self.function_count };
    }

    pub const FunctionIterator = struct {
        input: MetadataReader,
        left: u32,
        pub fn next(self: *FunctionIterator) ?CompiledFunction {
            if (self.left == 0) return null;
            self.left -= 1;
            const identity_bytes = self.input.take(32) catch unreachable; // MetadataView.init validated every function identity
            const identity: LIR.ProcIdentity = .{ .bytes = identity_bytes[0..32].* };
            const symbol = self.input.word() catch unreachable; // MetadataView.init validated every function symbol word
            const values = self.input.word() catch unreachable; // MetadataView.init validated every capture-type count
            _ = self.input.takeProduct(values, 4) catch unreachable; // MetadataView.init validated the complete capture-type span
            _ = self.input.take(4) catch unreachable; // MetadataView.init validated every table input count
            const levels = self.input.word() catch unreachable; // MetadataView.init validated every scope level count
            _ = self.input.takeProduct(levels, 12) catch unreachable; // MetadataView.init validated the complete scope levels
            _ = self.input.take(5) catch unreachable; // MetadataView.init validated the table word count and composed flag
            const len = self.input.word() catch unreachable; // MetadataView.init validated every worker recipe length
            _ = self.input.take(len) catch unreachable; // MetadataView.init validated the complete worker recipe
            return .{ .identity = identity, .symbol = symbol };
        }
    };
};

/// The errors a `MetadataView.walk` visitor returns.
fn VisitorError(comptime Visitor: type) type {
    return @typeInfo(@typeInfo(@TypeOf(Visitor.start)).@"fn".return_type.?).error_union.error_set;
}

/// Where each record of one unit's metadata starts, made once for the unit:
/// a program storing a function value the unit compiled reads the records
/// that value reaches, and no others.
pub const MetadataIndex = struct {
    bytes: []const u8,
    modules: []const [32]u8,
    types: []u32 = &.{},
    graph: []u32 = &.{},
    tables: []u32 = &.{},
    records: []u32 = &.{},
    functions: std.AutoHashMapUnmanaged(LIR.ProcIdentity, u32) = .empty,

    const Kind = enum { type, node, table, record, function };

    /// Index `bytes`, which the index borrows and `MetadataView.init`
    /// accepts.
    pub fn init(allocator: Allocator, bytes: []const u8) Allocator.Error!MetadataIndex {
        const module_count = std.mem.readInt(u32, bytes[0..4], .little);
        var self = MetadataIndex{ .bytes = bytes, .modules = @as([*]const [32]u8, @ptrCast(bytes[4..].ptr))[0..module_count] };
        errdefer self.deinit(allocator);
        const Visitor = struct {
            allocator: Allocator,
            index: *MetadataIndex,
            read: *usize,

            fn start(visitor: @This(), kind: Kind, count: u32) Allocator.Error!void {
                visitor.read.* = 0;
                switch (kind) {
                    .function => try visitor.index.functions.ensureTotalCapacity(visitor.allocator, count),
                    .type => visitor.index.types = try visitor.allocator.alloc(u32, count),
                    .node => visitor.index.graph = try visitor.allocator.alloc(u32, count),
                    .table => visitor.index.tables = try visitor.allocator.alloc(u32, count),
                    .record => visitor.index.records = try visitor.allocator.alloc(u32, count),
                }
            }

            fn record(visitor: @This(), kind: Kind, at: usize) void {
                const starts = switch (kind) {
                    .function => return visitor.index.functions.putAssumeCapacity(.{ .bytes = visitor.index.bytes[at..][0..32].* }, @intCast(at)),
                    .type => visitor.index.types,
                    .node => visitor.index.graph,
                    .table => visitor.index.tables,
                    .record => visitor.index.records,
                };
                starts[visitor.read.*] = @intCast(at);
                visitor.read.* += 1;
            }
        };
        var read: usize = 0;
        _ = MetadataView.walk(bytes, Visitor{ .allocator = allocator, .index = &self, .read = &read }) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.InvalidMetadata => invariant("a loaded unit's function metadata does not read"),
        };
        return self;
    }

    pub fn deinit(self: *MetadataIndex, allocator: Allocator) void {
        allocator.free(self.types);
        allocator.free(self.graph);
        allocator.free(self.tables);
        allocator.free(self.records);
        self.functions.deinit(allocator);
    }
};

/// Whether `MetadataReader` checks the records it reads.
const checks = base.checks_cache_contents;

const MetadataReader = struct {
    bytes: []const u8,
    at: usize = 0,
    modules: u32 = 0,
    types: u32 = 0,

    fn remaining(self: MetadataReader) usize {
        return self.bytes.len - self.at;
    }
    fn take(self: *MetadataReader, len: usize) error{InvalidMetadata}![]const u8 {
        if (checks and len > self.remaining()) return error.InvalidMetadata;
        const bytes = self.bytes[self.at..][0..len];
        self.at += len;
        return bytes;
    }
    fn takeProduct(self: *MetadataReader, count: u32, size: usize) error{InvalidMetadata}![]const u8 {
        if (checks and count > self.remaining() / size) return error.InvalidMetadata;
        return try self.take(@as(usize, count) * size);
    }
    fn word(self: *MetadataReader) error{InvalidMetadata}!u32 {
        return std.mem.readInt(u32, (try self.take(4))[0..4], .little);
    }
    fn byte(self: *MetadataReader) error{InvalidMetadata}!u8 {
        return (try self.take(1))[0];
    }
    fn boolean(self: *MetadataReader) error{InvalidMetadata}!void {
        const value = try self.byte();
        if (checks and value > 1) return error.InvalidMetadata;
    }
    fn tag(self: *MetadataReader, comptime T: type) error{InvalidMetadata}!T {
        const value = try self.byte();
        if (!checks) return @fromBackingInt(@intCast(value));
        inline for (@typeInfo(T).@"enum".field_values) |field| if (value == field) return @fromBackingInt(field);
        return error.InvalidMetadata;
    }
    fn name(self: *MetadataReader) error{InvalidMetadata}!void {
        _ = try self.nameBytes();
    }
    fn nameBytes(self: *MetadataReader) error{InvalidMetadata}![]const u8 {
        const len = try self.word();
        return try self.take(len);
    }
    /// One field of a record's table entry, returning its label.
    fn recordField(self: *MetadataReader) error{InvalidMetadata}![]const u8 {
        const label = try self.nameBytes();
        try self.typeRef();
        _ = try self.tag(types.FieldKind);
        _ = try self.word();
        const has_default = try self.byte();
        if (checks and has_default > 1) return error.InvalidMetadata;
        if (has_default == 1) {
            try self.module();
            _ = try self.word();
        }
        return label;
    }
    /// A padded record's declaration entries, which the type store derives
    /// the record's slots from: every named entry is one of the record's
    /// `field_count` fields, read from `fields_at`, every padding position
    /// below `padding` appears, and no entry appears twice.
    fn declaredEntries(self: *MetadataReader, fields_at: usize, field_count: u32, padding: u32) error{InvalidMetadata}!void {
        const count = try self.word();
        if (checks and count > self.remaining() / 5) return error.InvalidMetadata;
        const entries_at = self.at;
        var paddings: u32 = 0;
        for (0..count) |_| {
            const entry_at = self.at;
            switch (try self.tag(std.meta.Tag(types.DeclaredEntry))) {
                .named => {
                    const label = try self.nameBytes();
                    if (!checks) continue;
                    var record_fields = self.*;
                    record_fields.at = fields_at;
                    const found = for (0..field_count) |_| {
                        if (std.mem.eql(u8, try record_fields.recordField(), label)) break true;
                    } else false;
                    if (checks and !found) return error.InvalidMetadata;
                },
                .padding => {
                    const position = try self.word();
                    if (checks and position >= padding) return error.InvalidMetadata;
                    paddings += 1;
                },
            }
            if (!checks) continue;
            const entry = self.bytes[entry_at..self.at];
            var earlier = MetadataReader{ .bytes = self.bytes, .at = entries_at };
            while (earlier.at < entry_at) {
                const earlier_at = earlier.at;
                switch (try earlier.tag(std.meta.Tag(types.DeclaredEntry))) {
                    .named => _ = try earlier.nameBytes(),
                    .padding => _ = try earlier.word(),
                }
                if (checks and std.mem.eql(u8, self.bytes[earlier_at..earlier.at], entry)) return error.InvalidMetadata;
            }
        }
        if (checks and paddings != padding) return error.InvalidMetadata;
    }
    fn module(self: *MetadataReader) error{InvalidMetadata}!void {
        const index = try self.word();
        if (checks and index >= self.modules) return error.InvalidMetadata;
    }
    fn typeRef(self: *MetadataReader) error{InvalidMetadata}!void {
        const index = try self.word();
        if (checks and index >= self.types) return error.InvalidMetadata;
    }
    fn typeSpan(self: *MetadataReader) error{InvalidMetadata}!void {
        const count = try self.word();
        if (checks and count > self.remaining() / 4) return error.InvalidMetadata;
        for (0..count) |_| try self.typeRef();
    }
    fn captureRef(self: *MetadataReader, count: u32) error{InvalidMetadata}!void {
        const index = try self.word();
        if (checks and index >= count) return error.InvalidMetadata;
    }
    fn captureRefs(self: *MetadataReader, nodes: u32) error{InvalidMetadata}!void {
        const count = try self.word();
        if (checks and count > self.remaining() / 4) return error.InvalidMetadata;
        for (0..count) |_| try self.captureRef(nodes);
    }
    /// One node of a capture graph of `count` nodes.
    fn captureNode(self: *MetadataReader, count: u32) error{InvalidMetadata}!void {
        switch (try self.tag(std.meta.Tag(CaptureNode))) {
            .desc => {
                try self.typeRef();
                const scoped = try self.word();
                if (checks and scoped > self.remaining() / 7) return error.InvalidMetadata;
                for (0..scoped) |_| {
                    try self.typeRef();
                    for (0..3) |_| {
                        const present = try self.byte();
                        if (checks and present > 1) return error.InvalidMetadata;
                        if (present != 0) try self.captureRef(count);
                    }
                }
            },
            .callable, .table => {
                const len = try self.word();
                const worker_bytes = try self.take(len);
                if (checks) {
                    var worker_input = MetadataReader{ .bytes = worker_bytes, .modules = self.modules, .types = self.types };
                    try worker_input.worker();
                    if (worker_input.remaining() != 0) return error.InvalidMetadata;
                }
                try self.captureRefs(count);
            },
            .zero => {},
        }
    }
    fn ext(self: *MetadataReader) error{InvalidMetadata}!void {
        const id = @as(OptionalTypeIndex, @fromBackingInt(try self.word())).get() orelse return;
        if (checks and id >= self.types) return error.InvalidMetadata;
    }
    fn typeEntry(self: *MetadataReader) error{InvalidMetadata}!void {
        switch (try self.tag(std.meta.Tag(types.Node))) {
            .primitive => {
                _ = try self.tag(types.Primitive);
            },
            .empty_record => {},
            .record => {
                const fields = try self.word();
                if (checks and fields > self.remaining() / 14) return error.InvalidMetadata;
                const fields_at = self.at;
                for (0..fields) |_| _ = try self.recordField();
                try self.ext();
                const declared = try self.byte();
                if (checks and declared > 1) return error.InvalidMetadata;
                if (declared == 1) {
                    const padding = try self.word();
                    if (checks and padding > self.remaining() / 4) return error.InvalidMetadata;
                    for (0..padding) |_| try self.typeRef();
                    try self.declaredEntries(fields_at, fields, padding);
                }
            },
            .tuple => try self.typeSpan(),
            .tag_union => {
                const tags = try self.word();
                if (checks and tags > self.remaining() / 8) return error.InvalidMetadata;
                for (0..tags) |_| {
                    try self.name();
                    try self.typeSpan();
                }
                try self.ext();
            },
            .list, .box => try self.typeRef(),
            .nominal => {
                try self.module();
                _ = try self.word();
                try self.typeSpan();
                try self.name();
                try self.boolean();
                const builtin = try self.byte();
                if (checks and builtin != 0) {
                    var valid = false;
                    inline for (@typeInfo(checked.CheckedBuiltinNominal).@"enum".field_values) |field| if (builtin - 1 == field) {
                        valid = true;
                    };
                    if (checks and !valid) return error.InvalidMetadata;
                }
                try self.boolean();
            },
            .function => {
                try self.typeSpan();
                try self.typeRef();
                try self.boolean();
            },
            .variable => {
                _ = try self.word();
            },
        }
    }
    fn worker(self: *MetadataReader) error{InvalidMetadata}!void {
        while (true) switch (try self.tag(Tag)) {
            .template => {
                try self.module();
                _ = try self.take(32);
                return;
            },
            .default => {
                try self.module();
                _ = try self.word();
                return;
            },
            .template_list_int => {
                try self.module();
                _ = try self.take(32);
                _ = try self.tag(lower.ListIntItem);
                return;
            },
            .lambda => {
                switch (try self.byte()) {
                    0 => {
                        try self.module();
                        _ = try self.take(32);
                    },
                    1 => {
                        try self.module();
                        _ = try self.word();
                    },
                    else => if (checks) return error.InvalidMetadata else unreachable, // only this compiler writes these bytes, which only Debug builds check
                }
                _ = try self.word();
                const flag = try self.word();
                if (checks and flag > 1) return error.InvalidMetadata;
            },
            .adapter => {
                try self.typeRef();
                try self.typeRef();
            },
            .method_entry => {},
            .literal_thunk => {
                try self.typeRef();
                _ = try self.word();
            },
            .root_slot, .constant_instance => {
                try self.module();
                _ = try self.word();
                try self.typeRef();
                return;
            },
            .callable_eval_entry => {
                try self.module();
                try self.module();
                _ = try self.word();
                return;
            },
            .inspect_use => {
                try self.module();
                _ = try self.word();
                return;
            },
            .structural => {
                try self.module();
                _ = try self.tag(@FieldType(lower.WorkerKey, "structural"));
                return;
            },
            .crash_dictionary => {
                try self.module();
                _ = try self.tag(@FieldType(lower.WorkerKey, "crash_dictionary"));
                return;
            },
            .structural_map => {
                try self.module();
                try self.name();
                _ = try self.word();
                _ = try self.word();
                const flag = try self.word();
                if (checks and flag > 1) return error.InvalidMetadata;
                return;
            },
            .codec => {
                try self.module();
                const kind = try self.tag(Codec.PieceKind);
                _ = try self.word();
                switch (Codec.pieceOperands(kind)) {
                    .none => {},
                    .types => {
                        try self.typeRef();
                        try self.typeRef();
                    },
                    .type_and_name => {
                        try self.typeRef();
                        try self.name();
                    },
                    .type_and_word => {
                        try self.typeRef();
                        _ = try self.word();
                    },
                }
                try self.typeSpan();
                try self.typeRef();
                try self.typeSpan();
                return;
            },
        };
    }
};

/// The unit owning `owner` supplies its immutable metadata, indexed.
pub const MetadataSource = struct {
    /// The table or capture record a unit's metadata lists at `ordinal` among
    /// its own kind.
    pub const DataOrigin = struct { owner: [32]u8, ordinal: u32 };

    /// The unit data at an address, or null for an address in no loaded unit.
    dataAt: *const fn (*anyopaque, usize) ?DataOrigin,
    context: *anyopaque,
    get: *const fn (*anyopaque, [32]u8) Allocator.Error!*const MetadataIndex,
};

const ImportedFunction = struct {
    shape: CaptureShape,
    worker: []const u8,
    table_words: u32,
};

const ImportedRecord = struct { leading: u32, elems: []const u32 };

/// A unit's metadata as one program reads it: each record the program's
/// function values reach is read when one first names it.
const ImportedMetadata = struct {
    program: *Program,
    index: *const MetadataIndex,
    /// The types read, by position in the unit's type table.
    types: std.AutoHashMapUnmanaged(u32, TypeId) = .empty,
    /// The capture nodes read, by position in the unit's capture graph.
    nodes: std.AutoHashMapUnmanaged(u32, CaptureNode) = .empty,

    fn reader(self: *ImportedMetadata, bytes: []const u8) Decoder {
        return .{ .program = self.program, .link_names = true, .bytes = bytes, .modules = self.index.modules, .imported = self };
    }

    /// A reader of the metadata from `offset`.
    fn readerAt(self: *ImportedMetadata, offset: u32) Decoder {
        var input = self.reader(self.index.bytes);
        input.at = offset;
        return input;
    }

    /// The type at `position` of the unit's type table, whose components are
    /// entries before it.
    fn typeAt(self: *ImportedMetadata, position: u32) Allocator.Error!TypeId {
        if (self.types.get(position)) |ty| return ty;
        var input = self.readerAt(self.index.types[position]);
        const ty = try input.tableEntry();
        try self.types.put(self.program.arena.allocator(), position, ty);
        return ty;
    }

    fn node(self: *ImportedMetadata, position: u32) Allocator.Error!CaptureNode {
        if (self.nodes.get(position)) |known| return known;
        var input = self.readerAt(self.index.graph[position]);
        const read = try decodeCaptureNode(&input, &.{});
        try self.nodes.put(self.program.arena.allocator(), position, read);
        return read;
    }

    /// The immutable inputs of the type table at `ordinal`, as graph
    /// positions.
    fn tableInputs(self: *ImportedMetadata, ordinal: u32) Allocator.Error![]const u32 {
        if (ordinal >= self.index.tables.len) invariant("an imported table has no producer record");
        var input = self.readerAt(self.index.tables[ordinal]);
        _ = input.word(); // native symbol belongs to the loader
        return try decodeCaptureRefs(&input);
    }

    fn record(self: *ImportedMetadata, ordinal: u32) Allocator.Error!ImportedRecord {
        if (ordinal >= self.index.records.len) invariant("an imported capture record descriptor has no producer record");
        var input = self.readerAt(self.index.records[ordinal]);
        _ = input.word(); // native symbol belongs to the loader
        const leading = input.word();
        return .{ .leading = leading, .elems = try decodeCaptureRefs(&input) };
    }

    fn function(self: *ImportedMetadata, identity: LIR.ProcIdentity) Allocator.Error!?ImportedFunction {
        var input = self.readerAt(self.index.functions.get(identity) orelse return null);
        _ = input.take(32); // the identity
        _ = input.word(); // native symbol belongs to the loader
        const values = try input.typeSpan();
        const inputs = input.word();
        const scope = try self.program.arena.allocator().alloc(ScopeLevel, input.word());
        for (scope) |*level| level.* = .{ .scope_table = input.word() != 0, .inherited_descs = input.word(), .own_descs = input.word() };
        const table_words = input.word();
        const composed = input.byte() != 0;
        const worker_len = input.word();
        return .{ .shape = .{ .values = values, .inputs = inputs, .scope = scope, .composed = composed }, .worker = input.take(worker_len), .table_words = table_words };
    }
};

/// Whether a worker of `key` can be a function value, whose code a stored
/// function names.
fn isFunctionValueWorker(key: lower.WorkerKey) bool {
    return switch (key) {
        .template, .default, .root, .static_data, .inline_literal, .convert => false,
        .lambda, .adapter, .method_entry, .structural, .structural_map, .crash_dictionary, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use, .codec => true,
    };
}

/// The unit image's symbol of each type table and capture-record descriptor
/// it holds, by identity (`StaticDescs.distinctId`). One it does not hold is
/// absent: nothing the unit emits reaches it.
pub const ImageSymbols = collections.DenseMapUnmanaged(LirProgram.DistinctConstantId, u32);

/// Record what reading a function value of the unit needs: the callable
/// workers the backend emitted, and the immutable inputs of the type tables
/// and capture-record descriptors its image holds. `compiled` is the backend
/// producer's procedure list, not a guessed reachability scan, and `symbols`
/// names the data its image holds.
pub fn encodeMetadata(retained: *Retained, result: *LirProgram.Result, compiled: []const CompiledFunction, symbols: *const ImageSymbols) Allocator.Error![]const u8 {
    const program = retained.program;
    program.result = result.*;
    defer result.* = program.result;
    const allocator = program.allocator;
    var encoder = Encoder{ .allocator = allocator, .program = program, .link_names = true, .link_templates = .exported };
    defer encoder.deinit();
    // Encoding copies these graph roots and edges into its owned result.
    var scratch = std.heap.ArenaAllocator.init(allocator);
    defer scratch.deinit();
    var graph = CaptureGraphBuilder{ .retained = retained, .scratch = scratch.allocator() };
    defer graph.deinit();
    const Table = struct { symbol: u32, inputs: []const u32 };
    const Record = struct { symbol: u32, leading: u32, elems: []const u32 };
    var tables: std.ArrayList(Table) = .empty;
    for (program.static_descs.unfilled_tables.items) |table| {
        const symbol = symbols.get(StaticDescs.distinctId(table.reserved)) orelse continue;
        try tables.append(scratch.allocator(), .{ .symbol = symbol, .inputs = try graph.span(table.inputs) });
    }
    var records: std.ArrayList(Record) = .empty;
    for (program.static_descs.captured_records.items) |record| {
        const symbol = symbols.get(StaticDescs.distinctId(record.reserved)) orelse continue;
        try records.append(scratch.allocator(), .{ .symbol = symbol, .leading = record.leading, .elems = try graph.span(record.elems) });
    }
    try encodeCaptureGraph(&encoder, graph.nodes.items);
    try encoder.word(@intCast(tables.items.len));
    for (tables.items) |table| {
        try encoder.word(table.symbol);
        try encodeCaptureRefs(&encoder, table.inputs);
    }
    try encoder.word(@intCast(records.items.len));
    for (records.items) |record| {
        try encoder.word(record.symbol);
        try encoder.word(record.leading);
        try encodeCaptureRefs(&encoder, record.elems);
    }
    const count_at = encoder.bytes.items.len;
    try encoder.word(0);
    var count: u32 = 0;
    // Lowering declares which workers can be function values. ARC may emit
    // additional direct-call ownership variants; those have no capture recipe
    // and do not belong in this table. Join the backend's emitted order with
    // the stable identity relation retained before LIR procedure compaction;
    // Worker.proc no longer indexes the same procedure in the finished store.
    for (compiled) |function| {
        const id = retained.workers.get(function.identity) orelse continue;
        const record = program.worker(id);
        if (!isFunctionValueWorker(record.key)) continue;
        const shape = try captureShape(program, id);
        try encoder.bytes.appendSlice(allocator, &function.identity.bytes);
        try encoder.word(function.symbol);
        try encoder.typeSpan(shape.values);
        try encoder.word(shape.inputs);
        try encoder.word(@intCast(shape.scope.len));
        for (shape.scope) |level| {
            try encoder.word(@intFromBool(level.scope_table));
            try encoder.word(level.inherited_descs);
            try encoder.word(level.own_descs);
        }
        try encoder.word(if (shape.inputs == 0) 0 else (record.needs orelse invariant("a captured function table has no declared needs")).wordCount());
        try encoder.bytes.append(allocator, @intFromBool(shape.composed));
        const size_at = encoder.bytes.items.len;
        try encoder.word(0);
        const start = encoder.bytes.items.len;
        try encoder.worker(id);
        std.mem.writeInt(u32, encoder.bytes.items[size_at..][0..4], @intCast(encoder.bytes.items.len - start), .little);
        count += 1;
    }
    std.mem.writeInt(u32, encoder.bytes.items[count_at..][0..4], count, .little);
    return try encoder.finish();
}

/// Keep `program` for reading the function values its program evaluates to.
pub fn retain(allocator: Allocator, program: *Program) Allocator.Error!*Retained {
    const retained = try allocator.create(Retained);
    errdefer allocator.destroy(retained);
    retained.* = .{ .allocator = allocator, .program = program };
    errdefer retained.workers.deinit(allocator);
    for (program.workers.items, 0..) |worker, index| {
        try retained.workers.put(allocator, program.result.store.getProcSpecImmediate(worker.proc).identity, @fromBackingInt(@intCast(index)));
    }
    return retained;
}

/// The ordinal a table or capture-record descriptor of a program storing
/// function values ends with (`StaticDescs.data_ordinals`).
fn readOrdinal(ptr: [*]const u8) u32 {
    return std.mem.readInt(u32, ptr[0..4], @import("builtin").cpu.arch.endian());
}

fn readWord(ptr: [*]const u8) *const anyopaque {
    return @ptrFromInt(std.mem.readInt(usize, ptr[0..@sizeOf(usize)], @import("builtin").cpu.arch.endian()));
}

fn allClosed(program: *Program, tys: []const TypeId) Allocator.Error!bool {
    var converter = program.converter();
    for (tys) |ty| {
        if (!try converter.representationClosed(ty)) return false;
    }
    return true;
}

/// A closed capture record's layout (`Builder.captureLayout`): `values`,
/// then `word_count` pointer-sized words.
fn closedRecordLayout(program: *Program, values: []const TypeId, word_count: u32) Allocator.Error!layout.Idx {
    const allocator = program.allocator;
    const fields = try allocator.alloc(layout.StructField, values.len + word_count);
    defer allocator.free(fields);
    for (fields, 0..) |*field, index| {
        field.* = .{
            .index = @intCast(index),
            .layout = if (index < values.len) try program.layouts.layoutOf(values[index]) else .opaque_ptr,
        };
    }
    return try program.result.layouts.putStructFields(fields);
}

const Tag = enum(u8) {
    template,
    lambda,
    adapter,
    default,
    method_entry,
    literal_thunk,
    root_slot,
    structural,
    structural_map,
    crash_dictionary,
    codec,
    callable_eval_entry,
    /// A template's integer list worker (`lower.TemplateBinding.list_int`):
    /// the module and template, then one byte naming the item type
    /// (`lower.ListIntItem`).
    template_list_int,
    /// Inspection's use of a method (`lower.WorkerKey.inspect_use`): the
    /// module, then the method's entry in its method registry.
    inspect_use,
    /// A polymorphic constant's instance: the constant's module, its
    /// compile-time root there, and the instance's type. It names the
    /// constant rather than an instance root, which can lie in any module
    /// reading the constant at that type, outside the import closure of the
    /// module storing the recipe. A lowering reading it takes the instance
    /// root its own modules hold (`Program.constantInstance`), as any read
    /// whose instance no edge names does. Written for a root restore thunk
    /// (`lower.WorkerKey.root_restore`) and for a root slot thunk of an
    /// instance root.
    constant_instance,
};

fn appendWord(allocator: Allocator, list: *std.ArrayList(u8), value: u32) Allocator.Error!void {
    var buffer: [4]u8 = undefined;
    std.mem.writeInt(u32, &buffer, value, .little);
    try list.appendSlice(allocator, &buffer);
}

/// A row extension's table word: an optional type table index.
const OptionalTypeIndex = collections.OptionalU32;

/// A nominal's builtin byte.
const OptionalBuiltin = collections.OptionalEnum(checked.CheckedBuiltinNominal);

const Encoder = struct {
    allocator: Allocator,
    link_names: bool = false,
    program: *Program,
    /// The module whose constants hold the recipe being written, or null for
    /// a unit's function metadata. Every module a recipe names lies in this
    /// module's reflexive import closure, which is all a lowering restoring
    /// the recipe is sure to hold: a generated worker whose key names no
    /// module is written under it, and a codec piece under the closure's
    /// module holding its family's derivation (`Codec.closureDerivation`).
    store_module: ?types.ModuleIndex = null,
    /// The table of modules, by checked key, each once.
    modules: std.ArrayList([32]u8) = .empty,
    module_index: std.AutoHashMapUnmanaged([32]u8, u32) = .empty,
    /// The table of types: each is a `types.Node` whose components are
    /// earlier entries, so a type shared across the recipe is written once.
    table: std.ArrayList(u8) = .empty,
    table_len: u32 = 0,
    table_index: collections.DenseMapUnmanaged(TypeId, u32) = .empty,
    /// For a recipe: the position of each template it names, which its
    /// references index (`templateRef`).
    template_positions: std.ArrayList(u32) = .empty,
    template_slots: std.AutoHashMapUnmanaged(struct { module: types.ModuleIndex, template: checked_names.CheckedProcedureTemplateId }, u32) = .empty,
    /// Whether the program's workers still name their own procedures, as
    /// they do until its lowering finishes: a template's identity is then
    /// read from its procedure rather than hashed again.
    proc_identities: bool = false,
    /// For a link's encoding that a unit exports (a needs list in an
    /// export record, its function metadata) or encodes to find the
    /// templates its object records (`recordExportedLinkTemplates`): every
    /// template it names is noted as it is written
    /// (`Program.noteLinkTemplate`), so the unit's records are exactly what
    /// its encodings name.
    link_templates: ?lower.LinkTemplateUse = null,
    bytes: std.ArrayList(u8) = .empty,

    fn deinit(self: *Encoder) void {
        self.modules.deinit(self.allocator);
        self.module_index.deinit(self.allocator);
        self.table.deinit(self.allocator);
        self.table_index.deinit(self.allocator);
        self.template_positions.deinit(self.allocator);
        self.template_slots.deinit(self.allocator);
        self.bytes.deinit(self.allocator);
    }

    fn finish(self: *Encoder) Allocator.Error![]const u8 {
        var out: std.ArrayList(u8) = .empty;
        errdefer out.deinit(self.allocator);
        try appendWord(self.allocator, &out, @intCast(self.modules.items.len));
        for (self.modules.items) |key| try out.appendSlice(self.allocator, &key);
        if (!self.link_names) {
            try appendWord(self.allocator, &out, @intCast(self.template_positions.items.len));
            for (self.template_positions.items) |position| try appendWord(self.allocator, &out, position);
        }
        try appendWord(self.allocator, &out, self.table_len);
        try out.appendSlice(self.allocator, self.table.items);
        try out.appendSlice(self.allocator, self.bytes.items);
        return try out.toOwnedSlice(self.allocator);
    }

    /// `index`'s entry of the module table.
    fn moduleEntry(self: *Encoder, index: types.ModuleIndex) Allocator.Error!u32 {
        const key = if (self.link_names) self.program.modules.linkName(index) else self.program.module(index).key.bytes;
        const entry = try self.module_index.getOrPut(self.allocator, key);
        if (!entry.found_existing) {
            entry.value_ptr.* = @intCast(self.modules.items.len);
            try self.modules.append(self.allocator, key);
        }
        return entry.value_ptr.*;
    }

    fn word(self: *Encoder, value: u32) Allocator.Error!void {
        try appendWord(self.allocator, &self.bytes, value);
    }

    fn tag(self: *Encoder, value: Tag) Allocator.Error!void {
        try self.bytes.append(self.allocator, @backingInt(value));
    }

    /// Polymorphic constant `site`'s instance at `ty`, by the constant
    /// (`Tag.constant_instance`).
    fn constantInstance(self: *Encoder, site: checked.LiteralSite, ty: TypeId) Allocator.Error!void {
        std.debug.assert(site.kind == .constant_instance);
        try self.tag(.constant_instance);
        try self.module(self.program.moduleByKey(site.module).index);
        try self.word(site.node);
        try self.typeOf(ty);
    }

    fn module(self: *Encoder, index: types.ModuleIndex) Allocator.Error!void {
        try self.word(try self.moduleEntry(index));
    }

    /// Module `module_index`'s template worker for `template` at `binding`,
    /// by what an edit elsewhere in the module leaves alone. A link's
    /// encoding (a needs list, function metadata) is read against modules
    /// built apart from it, so it names the worker by its identity, which a
    /// reader resolves through the worker's export record
    /// (`ExportInterface.template`); `identity` is that identity when the
    /// caller already has it. A stored constant's recipe is read by
    /// lowerings that name modules differently, so it names the template
    /// within its module (`Program.templateNameWithin`), and since it is
    /// read against the modules it was stored with, it also lists the
    /// template's position, once per template, in a table after its module
    /// table that the recipe's digest leaves out (`ConstStore.recipeBody`).
    fn templateRef(self: *Encoder, module_index: types.ModuleIndex, template: checked_names.CheckedProcedureTemplateId, binding: lower.TemplateBinding, identity: ?[32]u8) Allocator.Error!void {
        try self.module(module_index);
        if (self.link_names) {
            const bytes = identity orelse self.program.templateIdentity(module_index, template, binding).bytes;
            if (self.link_templates) |use| try self.program.noteLinkTemplate(module_index, template, .{ .bytes = bytes }, use);
            try self.bytes.appendSlice(self.allocator, &bytes);
            return;
        }
        try self.bytes.appendSlice(self.allocator, &self.program.templateNameWithin(module_index, template, binding));
        const slot = try self.template_slots.getOrPut(self.allocator, .{ .module = module_index, .template = template });
        if (!slot.found_existing) {
            slot.value_ptr.* = @intCast(self.template_positions.items.len);
            try self.template_positions.append(self.allocator, @backingInt(template));
        }
        try self.word(slot.value_ptr.*);
    }

    /// What owns a lambda's site: a template, or a default by its place
    /// among its module's defaults.
    fn siteOwner(self: *Encoder, owner: Program.SiteOwner) Allocator.Error!void {
        switch (owner) {
            .template => |template| {
                try self.bytes.append(self.allocator, 0);
                try self.templateRef(template.module, template.template, .generic, null);
            },
            .default => |default| {
                try self.bytes.append(self.allocator, 1);
                try self.module(default.module);
                try self.word(self.program.defaultOrdinal(default.module, default.expr));
            },
        }
    }

    fn typeOf(self: *Encoder, ty: TypeId) Allocator.Error!void {
        try self.word(try self.tableIndex(ty));
    }

    fn typeSpan(self: *Encoder, tys: []const TypeId) Allocator.Error!void {
        try self.word(@intCast(tys.len));
        for (tys) |ty| try self.typeOf(ty);
    }

    fn name(self: *Encoder, id: types.NameId) Allocator.Error!void {
        const text = self.program.store.nameText(id);
        try self.word(@intCast(text.len));
        try self.bytes.appendSlice(self.allocator, text);
    }

    /// `root`'s entry of the table, written along with its components'.
    fn tableIndex(self: *Encoder, root: TypeId) Allocator.Error!u32 {
        const Frame = struct { ty: TypeId, expanded: bool };
        var stack: std.ArrayList(Frame) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, .{ .ty = root, .expanded = false });
        const store = &self.program.store;
        while (stack.pop()) |frame| {
            if (self.table_index.contains(frame.ty)) continue;
            if (frame.expanded) {
                try self.tableEntry(frame.ty);
                try self.table_index.put(self.allocator, frame.ty, self.table_len);
                self.table_len += 1;
                continue;
            }
            try stack.append(self.allocator, .{ .ty = frame.ty, .expanded = true });
            const start = stack.items.len;
            switch (store.get(frame.ty)) {
                .record => |record| {
                    for (store.fieldSpan(record.fields)) |field| try stack.append(self.allocator, .{ .ty = field.ty, .expanded = false });
                    if (record.ext.get()) |ext| try stack.append(self.allocator, .{ .ty = ext, .expanded = false });
                    for (store.paddingTypes(record)) |padding| try stack.append(self.allocator, .{ .ty = padding, .expanded = false });
                },
                .tuple => |items| for (store.span(items)) |item| try stack.append(self.allocator, .{ .ty = item, .expanded = false }),
                .tag_union => |tag_union| {
                    for (store.tagSpan(tag_union.tags)) |entry| for (store.span(entry.payloads)) |payload| try stack.append(self.allocator, .{ .ty = payload, .expanded = false });
                    if (tag_union.ext) |ext| try stack.append(self.allocator, .{ .ty = ext, .expanded = false });
                },
                .list, .box => |child| try stack.append(self.allocator, .{ .ty = child, .expanded = false }),
                .nominal => |nominal| for (store.nominalArgs(nominal)) |arg| try stack.append(self.allocator, .{ .ty = arg, .expanded = false }),
                .function => |function| {
                    for (store.span(function.args)) |arg| try stack.append(self.allocator, .{ .ty = arg, .expanded = false });
                    try stack.append(self.allocator, .{ .ty = function.ret, .expanded = false });
                },
                .primitive, .empty_record, .variable => {},
            }
            std.mem.reverse(Frame, stack.items[start..]);
        }
        return self.table_index.get(root).?;
    }

    fn tableEntry(self: *Encoder, ty: TypeId) Allocator.Error!void {
        const store = &self.program.store;
        const node = store.get(ty);
        try self.table.append(self.allocator, @backingInt(std.meta.activeTag(node)));
        switch (node) {
            .primitive => |primitive| try self.table.append(self.allocator, @backingInt(primitive)),
            .empty_record => {},
            .record => |record| {
                const fields = store.fieldSpan(record.fields);
                try self.tableWord(@intCast(fields.len));
                for (fields) |field| {
                    try self.tableName(field.name);
                    try self.tableType(field.ty);
                    try self.table.append(self.allocator, @backingInt(field.kind));
                    try self.tableWord(field.slot_variable);
                    try self.table.append(self.allocator, @intFromBool(field.default.get() != null));
                    if (field.default.get()) |default| {
                        try self.tableWord(try self.moduleEntry(default.module));
                        try self.tableWord(default.ordinal);
                    }
                }
                try self.tableExt(record.ext.get());
                try self.table.append(self.allocator, @intFromBool(record.declared.get() != null));
                if (record.declared.get()) |declared| {
                    try self.tableTypes(store.span(declared.padding));
                    const entries = store.declaredEntries(declared);
                    try self.tableWord(@intCast(entries.len));
                    for (entries) |entry| {
                        try self.table.append(self.allocator, @backingInt(std.meta.activeTag(entry)));
                        switch (entry) {
                            .named => |label| try self.tableName(label),
                            .padding => |ordinal| try self.tableWord(ordinal),
                        }
                    }
                }
            },
            .tuple => |items| try self.tableTypes(store.span(items)),
            .tag_union => |tag_union| {
                const tags = store.tagSpan(tag_union.tags);
                try self.tableWord(@intCast(tags.len));
                for (tags) |entry| {
                    try self.tableName(entry.name);
                    try self.tableTypes(store.span(entry.payloads));
                }
                try self.tableExt(tag_union.ext);
            },
            .list, .box => |child| try self.tableType(child),
            .nominal => |nominal| {
                try self.tableWord(try self.moduleEntry(nominal.decl.module));
                try self.tableWord(@backingInt(nominal.decl.decl));
                try self.tableTypes(store.nominalArgs(nominal));
                try self.tableName(nominal.name);
                try self.table.append(self.allocator, @intFromBool(nominal.is_opaque));
                try self.table.append(self.allocator, @backingInt(OptionalBuiltin.of(nominal.builtin)));
                try self.table.append(self.allocator, @intFromBool(nominal.has_backing));
            },
            .function => |function| {
                try self.tableTypes(store.span(function.args));
                try self.tableType(function.ret);
                try self.table.append(self.allocator, @intFromBool(function.effectful));
            },
            .variable => |index| try self.tableWord(index),
        }
    }

    fn tableWord(self: *Encoder, value: u32) Allocator.Error!void {
        try appendWord(self.allocator, &self.table, value);
    }

    fn tableType(self: *Encoder, ty: TypeId) Allocator.Error!void {
        try self.tableWord(self.table_index.get(ty).?);
    }

    fn tableTypes(self: *Encoder, tys: []const TypeId) Allocator.Error!void {
        try self.tableWord(@intCast(tys.len));
        for (tys) |ty| try self.tableType(ty);
    }

    fn tableExt(self: *Encoder, ext: ?TypeId) Allocator.Error!void {
        try self.tableWord(@backingInt(OptionalTypeIndex.of(if (ext) |ty| self.table_index.get(ty).? else null)));
    }

    fn tableName(self: *Encoder, id: types.NameId) Allocator.Error!void {
        const text = self.program.store.nameText(id);
        try self.tableWord(@intCast(text.len));
        try self.table.appendSlice(self.allocator, text);
    }

    /// Copy the explicit recipe, remapping its module/type-table references.
    /// This never creates a worker or reads a source body.
    fn importWorker(self: *Encoder, input: *Decoder) Allocator.Error!void {
        const kind: Tag = @fromBackingInt(@intCast(input.byte()));
        try self.tag(kind);
        switch (kind) {
            .template => {
                const module_index = input.module();
                try self.templateRef(module_index, input.template(module_index, .generic), .generic, null);
            },
            .default => {
                try self.module(input.module());
                try self.word(input.word());
            },
            .template_list_int => {
                const module_index = input.module();
                const ref = input.listIntTemplate(module_index);
                try self.templateRef(module_index, ref.id, .{ .list_int = ref.item }, null);
                try self.bytes.append(self.allocator, @backingInt(ref.item));
            },
            .lambda => {
                try self.siteOwner(try input.siteOwner());
                try self.word(input.word());
                try self.word(input.word());
                try self.importWorker(input);
            },
            .adapter => {
                try self.typeOf(try input.typeOf());
                try self.typeOf(try input.typeOf());
                try self.importWorker(input);
            },
            .method_entry => try self.importWorker(input),
            .literal_thunk => {
                try self.typeOf(try input.typeOf());
                try self.word(input.word());
                try self.importWorker(input);
            },
            .root_slot, .constant_instance => {
                try self.module(input.module());
                try self.word(input.word());
                try self.typeOf(try input.typeOf());
            },
            .callable_eval_entry => {
                try self.module(input.module());
                try self.module(input.module());
                try self.word(input.word());
            },
            .inspect_use => {
                try self.module(input.module());
                try self.word(input.word());
            },
            .structural, .crash_dictionary => {
                try self.module(input.module());
                try self.bytes.append(self.allocator, input.byte());
            },
            .structural_map => {
                try self.module(input.module());
                try self.name(try input.name());
                try self.word(input.word());
                try self.word(input.word());
                try self.word(input.word());
            },
            .codec => {
                try self.module(input.module());
                const piece: Codec.PieceKind = @fromBackingInt(@intCast(input.byte()));
                try self.bytes.append(self.allocator, @backingInt(piece));
                try self.word(input.word());
                switch (Codec.pieceOperands(piece)) {
                    .none => {},
                    .types => {
                        try self.typeOf(try input.typeOf());
                        try self.typeOf(try input.typeOf());
                    },
                    .type_and_name => {
                        try self.typeOf(try input.typeOf());
                        try self.name(try input.name());
                    },
                    .type_and_word => {
                        try self.typeOf(try input.typeOf());
                        try self.word(input.word());
                    },
                }
                try self.typeSpan(try input.typeSpan());
                try self.typeOf(try input.typeOf());
                try self.typeSpan(try input.typeSpan());
            },
        }
    }

    fn worker(self: *Encoder, id: WorkerId) Allocator.Error!void {
        const program = self.program;
        const record = program.worker(id).*;
        switch (record.key) {
            .template => |key| {
                try self.tag(switch (key.binding) {
                    .generic => .template,
                    .list_int => .template_list_int,
                });
                // A finished program's procedures are compacted, so there
                // the identity comes from the key, not the worker's procedure.
                try self.templateRef(key.module, key.template, key.binding, if (self.proc_identities) record.identityBytes(program) else null);
                switch (key.binding) {
                    .generic => {},
                    .list_int => |item| try self.bytes.append(self.allocator, @backingInt(item)),
                }
            },
            .lambda => |key| {
                try self.tag(.lambda);
                const site = try program.lambdaSite(key.module, key.expr);
                try self.siteOwner(site.owner);
                try self.word(site.ordinal);
                try self.word(@intFromBool(key.captured_scheme));
                try self.worker(key.outer);
            },
            .adapter => |key| {
                try self.tag(.adapter);
                try self.typeOf(key.from);
                try self.typeOf(key.to);
                try self.worker(key.outer);
            },
            .default => |key| {
                try self.tag(.default);
                try self.module(key.module);
                try self.word(program.defaultOrdinal(key.module, key.expr));
            },
            .method_entry => |target| {
                try self.tag(.method_entry);
                try self.worker(target);
            },
            .literal_thunk => |key| {
                try self.tag(.literal_thunk);
                try self.typeOf(key.bound);
                try self.word(key.literal_requirement);
                try self.worker(key.target);
            },
            .root_slot => |key| {
                const argument = program.module(key.module).view.compile_time_roots.root(key.root).literal_argument orelse
                    invariant("a root slot thunk's root records no literal argument");
                if (argument.site.kind == .constant_instance) {
                    try self.constantInstance(argument.site, record.ret);
                } else {
                    try self.tag(.root_slot);
                    try self.module(key.module);
                    try self.word(@backingInt(key.root));
                    try self.typeOf(record.ret);
                }
            },
            .root_restore => |key| {
                const argument = program.module(key.module).view.compile_time_roots.root(key.root).literal_argument orelse
                    invariant("a root restore thunk's root records no literal argument");
                try self.constantInstance(argument.site, record.ret);
            },
            .structural => |method| {
                try self.tag(.structural);
                try self.module(self.store_module orelse record.module);
                try self.bytes.append(self.allocator, @backingInt(method));
            },
            .structural_map => |map| {
                try self.tag(.structural_map);
                try self.module(self.store_module orelse record.module);
                try self.name(map.name);
                try self.word(map.payload_index);
                try self.word(map.arity);
                try self.word(@intFromBool(map.effectful));
            },
            .crash_dictionary => |kind| {
                try self.tag(.crash_dictionary);
                try self.module(self.store_module orelse record.module);
                try self.bytes.append(self.allocator, @backingInt(kind));
            },
            .callable_eval_entry => |binding| {
                try self.tag(.callable_eval_entry);
                try self.module(self.store_module orelse record.module);
                try self.module(binding.module);
                try self.word(@backingInt(binding.template));
            },
            .inspect_use => |use| {
                try self.tag(.inspect_use);
                try self.module(use.module);
                try self.word(use.entry);
            },
            .codec => |index| {
                try self.tag(.codec);
                const piece = program.codec.pieces.items[index];
                const module_index, const root = if (self.store_module) |store_module|
                    try Codec.storedPieceHome(program, self.allocator, store_module, piece)
                else
                    .{ record.module, Codec.pieceFamilyRoot(program, piece) };
                try self.module(module_index);
                try self.bytes.append(self.allocator, @backingInt(piece.kind));
                try self.word(@backingInt(root));
                switch (Codec.pieceOperands(piece.kind)) {
                    .none => {},
                    .types => {
                        try self.typeOf(@fromBackingInt(piece.a));
                        try self.typeOf(@fromBackingInt(piece.b));
                    },
                    .type_and_name => {
                        try self.typeOf(@fromBackingInt(piece.a));
                        try self.name(@fromBackingInt(piece.b));
                    },
                    .type_and_word => {
                        try self.typeOf(@fromBackingInt(piece.a));
                        try self.word(piece.b);
                    },
                }
                try self.typeSpan(record.params);
                try self.typeOf(record.ret);
                try self.typeSpan(record.capture_types);
            },
            .root, .static_data, .inline_literal, .convert => invariant("a worker that is no function value reached a stored function"),
        }
    }
};

const Decoder = struct {
    program: *Program,
    link_names: bool = false,
    bytes: []const u8,
    at: usize = 0,
    modules: []const [32]u8 = &.{},
    table: []TypeId = &.{},
    /// For a unit's metadata: what reads the types its words index, in place
    /// of `table`.
    imported: ?*ImportedMetadata = null,
    /// For a recipe: the position of each template it names, as
    /// little-endian words (`Encoder.templateRef`).
    templates: []const u8 = &.{},

    fn take(self: *Decoder, len: usize) []const u8 {
        defer self.at += len;
        return self.bytes[self.at..][0..len];
    }

    fn word(self: *Decoder) u32 {
        return std.mem.readInt(u32, self.take(4)[0..4], .little);
    }

    fn byte(self: *Decoder) u8 {
        return self.take(1)[0];
    }

    fn module(self: *Decoder) types.ModuleIndex {
        const key = self.modules[self.word()];
        if (!self.link_names) return self.program.moduleByKey(.{ .bytes = key }).index;
        return self.program.modules.findLinkName(key) orelse
            invariant("stored-function metadata names a module outside its checked imports");
    }

    /// The table of modules, which `module` indexes.
    fn readModules(self: *Decoder) void {
        const count = self.word();
        const bytes = self.take(count * 32);
        self.modules = @as([*]const [32]u8, @ptrCast(bytes.ptr))[0..count];
        if (self.link_names) return;
        const template_count = self.word();
        self.templates = self.take(template_count * 4);
    }

    fn typeOf(self: *Decoder) Allocator.Error!TypeId {
        return try self.typeAt(self.word());
    }

    fn typeAt(self: *Decoder, position: u32) Allocator.Error!TypeId {
        if (self.imported) |metadata| return try metadata.typeAt(position);
        return self.table[position];
    }

    fn typeSpan(self: *Decoder) Allocator.Error![]const TypeId {
        const out = try self.program.arena.allocator().alloc(TypeId, self.word());
        for (out) |*ty| ty.* = try self.typeOf();
        return out;
    }

    fn ext(self: *Decoder) Allocator.Error!?TypeId {
        const index = @as(OptionalTypeIndex, @fromBackingInt(self.word())).get() orelse return null;
        return try self.typeAt(index);
    }

    fn readTable(self: *Decoder) Allocator.Error!void {
        self.table = try self.program.allocator.alloc(TypeId, self.word());
        errdefer self.program.allocator.free(self.table);
        for (self.table) |*ty| ty.* = try self.tableEntry();
    }

    /// One entry of the table, whose components are entries before it.
    fn tableEntry(self: *Decoder) Allocator.Error!TypeId {
        const program = self.program;
        const allocator = program.allocator;
        const store = &program.store;
        const node_tag: std.meta.Tag(types.Node) = @fromBackingInt(@intCast(self.byte()));
        return switch (node_tag) {
            .primitive => try store.intern(.{ .primitive = @fromBackingInt(@intCast(self.byte())) }),
            .empty_record => try store.intern(.empty_record),
            .record => blk: {
                const fields = try allocator.alloc(types.Field, self.word());
                defer allocator.free(fields);
                for (fields) |*field| {
                    const field_name = try self.name();
                    const ty = try self.typeOf();
                    const kind: types.FieldKind = @fromBackingInt(@intCast(self.byte()));
                    field.* = .{ .name = field_name, .ty = ty, .kind = kind, .slot_variable = self.word() };
                    if (self.byte() != 0) {
                        const module_index = self.module();
                        field.default = .some(.{ .module = module_index, .ordinal = self.word() });
                    }
                }
                const remainder = try self.ext();
                var declared: ?types.DeclaredOrderInput = null;
                if (self.byte() != 0) {
                    const padding = try self.typeSpan();
                    const entries = try program.arena.allocator().alloc(types.DeclaredEntry, self.word());
                    for (entries) |*entry| {
                        const kind: std.meta.Tag(types.DeclaredEntry) = @fromBackingInt(@intCast(self.byte()));
                        entry.* = switch (kind) {
                            .named => .{ .named = try self.name() },
                            .padding => .{ .padding = self.word() },
                        };
                    }
                    declared = .{ .padding = padding, .entries = entries };
                }
                break :blk try store.intern(.{ .record = .{ .fields = fields, .ext = remainder, .declared = declared } });
            },
            .tuple => blk: {
                const items = try self.typeSpan();
                break :blk try store.intern(.{ .tuple = items });
            },
            .tag_union => blk: {
                const tags = try allocator.alloc(types.TagInput, self.word());
                defer allocator.free(tags);
                for (tags) |*entry| {
                    const tag_name = try self.name();
                    entry.* = .{ .name = tag_name, .payloads = try self.typeSpan() };
                }
                break :blk try store.intern(.{ .tag_union = .{ .tags = tags, .ext = try self.ext() } });
            },
            .list => try store.intern(.{ .list = try self.typeOf() }),
            .box => try store.intern(.{ .box = try self.typeOf() }),
            .nominal => blk: {
                const module_index = self.module();
                const decl: collections.OptionalId(checked.CheckedNominalDeclarationId) = @fromBackingInt(self.word());
                const args = try self.typeSpan();
                const nominal_name = try self.name();
                const is_opaque = self.byte() != 0;
                const builtin = self.byte();
                break :blk try store.intern(.{ .nominal = .{
                    .decl = .{ .module = module_index, .decl = decl },
                    .args = args,
                    .name = nominal_name,
                    .is_opaque = is_opaque,
                    .builtin = @as(OptionalBuiltin, @fromBackingInt(builtin)).get(),
                    .has_backing = self.byte() != 0,
                } });
            },
            .function => blk: {
                const args = try self.typeSpan();
                const ret = try self.typeOf();
                break :blk try store.intern(.{ .function = .{ .args = args, .ret = ret, .effectful = self.byte() != 0 } });
            },
            .variable => try store.variable(self.word()),
        };
    }

    fn name(self: *Decoder) Allocator.Error!types.NameId {
        const len = self.word();
        return try self.program.store.internName(self.take(len));
    }

    /// The template of module `module_index` an encoding names at `binding`
    /// (`Encoder.templateRef`): in a link's encoding, by its worker's
    /// identity, at the position its export record gives it in the module's
    /// current checked module; in a recipe, by its name within the module,
    /// at the position the recipe lists.
    fn template(self: *Decoder, module_index: types.ModuleIndex, binding: lower.TemplateBinding) checked_names.CheckedProcedureTemplateId {
        const named = self.take(32)[0..32].*;
        if (self.link_names) {
            const unit = self.program.moduleUnit() orelse invariant("a link's encoding of a worker was read outside a module unit");
            const interface = unit.imports.get(.{ .bytes = named }) orelse
                invariant("a link's encoding names a template worker its module's object exports no record of");
            const template_raw = interface.template.get() orelse invariant("a link's encoding names a template worker whose record locates no template");
            const template_id: checked_names.CheckedProcedureTemplateId = @fromBackingInt(template_raw);
            if (std.debug.runtime_safety and !std.mem.eql(u8, &self.program.templateIdentity(module_index, template_id, binding).bytes, &named))
                invariant("a link's encoding of a template resolved to a template of another identity");
            return template_id;
        }
        const slot = self.word();
        if (slot >= self.templates.len / 4) invariant("a recipe names a template its table does not list");
        const template_id: checked_names.CheckedProcedureTemplateId = @fromBackingInt(std.mem.readInt(u32, self.templates[slot * 4 ..][0..4], .little));
        if (std.debug.runtime_safety and !std.mem.eql(u8, &self.program.templateNameWithin(module_index, template_id, binding), &named))
            invariant("a recipe's template resolved to a template of another name");
        return template_id;
    }

    /// An integer list worker's template and item type.
    fn listIntTemplate(self: *Decoder, module_index: types.ModuleIndex) struct { id: checked_names.CheckedProcedureTemplateId, item: lower.ListIntItem } {
        // The item follows the template's reference, whose name is of the
        // item's worker.
        const at = self.at;
        self.at += 32;
        if (!self.link_names) self.at += 4;
        const item: lower.ListIntItem = @fromBackingInt(self.byte());
        self.at = at;
        const id = self.template(module_index, .{ .list_int = item });
        _ = self.byte();
        return .{ .id = id, .item = item };
    }

    /// What owns a lambda's site (`Encoder.siteOwner`).
    fn siteOwner(self: *Decoder) Allocator.Error!Program.SiteOwner {
        return switch (self.byte()) {
            0 => blk: {
                const module_index = self.module();
                break :blk .{ .template = .{ .module = module_index, .template = self.template(module_index, .generic) } };
            },
            1 => blk: {
                const module_index = self.module();
                break :blk .{ .default = .{ .module = module_index, .expr = try self.program.defaultAt(module_index, self.word()) } };
            },
            else => invariant("a lambda's site owner is neither a template nor a default"),
        };
    }

    fn worker(self: *Decoder) Allocator.Error!WorkerId {
        return try self.workerAs(.value);
    }

    /// How a decoded worker is used: as the value the encoding stands for,
    /// or as the scope of another worker it names (an entry's or a thunk's
    /// target, an adapter's outer worker), which nothing here calls
    /// directly, so an imported one binds no interface, or as a stored
    /// lambda's owner, whose scope alone the lambda reads: the owner's body
    /// ran at compile time, and restoring the lambda lowers none of it (a
    /// constant's entry wrapper owns the lambdas of its value).
    const Role = enum { value, scope, lambda_owner };

    fn workerAs(self: *Decoder, role: Role) Allocator.Error!WorkerId {
        const program = self.program;
        const tag: Tag = @fromBackingInt(@intCast(self.byte()));
        switch (tag) {
            .template => {
                const module_index = self.module();
                const template_id = self.template(module_index, .generic);
                return switch (role) {
                    .value => try program.templateWorker(module_index, template_id),
                    .scope => try program.templateScopeWorker(module_index, template_id),
                    .lambda_owner => try program.templateScope(module_index, template_id),
                };
            },
            .template_list_int => {
                const module_index = self.module();
                const ref = self.listIntTemplate(module_index);
                return switch (role) {
                    .value => try program.listIntTemplateWorker(module_index, ref.id, ref.item),
                    .scope => try program.listIntTemplateScopeWorker(module_index, ref.id, ref.item),
                    .lambda_owner => try program.listIntTemplateScope(module_index, ref.id, ref.item),
                };
            },
            .lambda => {
                const owner = try self.siteOwner();
                const expr = try program.lambdaAt(owner, self.word());
                const captured_scheme = self.word() != 0;
                const outer = try self.workerAs(.lambda_owner);
                var builder = try body.Builder.init(program, outer);
                defer builder.deinit();
                return try builder.storedLambdaWorker(outer, expr, captured_scheme);
            },
            .adapter => {
                const from = try self.typeOf();
                const to = try self.typeOf();
                return try program.adapterWorker(try self.workerAs(.scope), from, to);
            },
            .default => {
                const module_index = self.module();
                return try program.defaultWorker(module_index, try program.defaultAt(module_index, self.word()));
            },
            .method_entry => return try program.methodEntryWorker(try self.workerAs(.scope)),
            .literal_thunk => {
                const bound_ty = try self.typeOf();
                const requirement = self.word();
                const bound = switch (program.store.get(bound_ty)) {
                    .tuple => |items| program.store.span(items),
                    .primitive, .empty_record, .record, .tag_union, .list, .box, .nominal, .function, .variable => invariant("a stored literal thunk's types are not a tuple"),
                };
                return try program.literalThunkWorker(try self.workerAs(.scope), try program.arena.allocator().dupe(TypeId, bound), requirement);
            },
            // The compile-time program read the root's slot; the root is
            // no polymorphic constant's instance, which is written as one
            // (`Tag.constant_instance`). It is restored by its wrapper.
            .root_slot => {
                const module_index = self.module();
                const root: checked.ComptimeRootId = @fromBackingInt(self.word());
                _ = try self.typeOf();
                const wrapper = program.rootWrapper(module_index, root) orelse
                    invariant("a literal argument root has no entry wrapper");
                return try program.methodEntryWorker(try program.templateRefScopeWorker(wrapper));
            },
            // A polymorphic constant's instance is read as any reader of it
            // reads it (`rootThunkEntry`) through the instance root this
            // lowering's modules hold: restored once stored, read from its
            // slot where this program evaluates it again because the
            // program that read its slot did not complete it, and computed
            // by its wrapper otherwise.
            .constant_instance => {
                const module_index = self.module();
                const node = self.word();
                const ty = try self.typeOf();
                const site: checked.LiteralSite = .{ .module = program.module(module_index).key, .node = node, .kind = .constant_instance };
                const instance = try program.constantInstance(site, ty) orelse
                    invariant("a stored polymorphic constant instance has no instance root in the lowering reading it");
                return try program.rootThunkEntry(instance.module, instance.root, ty);
            },
            .structural => {
                const module_index = self.module();
                return try program.structuralWorker(module_index, @fromBackingInt(@intCast(self.byte())));
            },
            .structural_map => {
                const module_index = self.module();
                const name_id = try self.name();
                const payload_index = self.word();
                const arity = self.word();
                return try program.structuralMapWorker(module_index, .{ .name = name_id, .payload_index = payload_index, .arity = arity, .effectful = self.word() != 0 });
            },
            .crash_dictionary => {
                const module_index = self.module();
                return try program.crashDictionaryWorker(module_index, @fromBackingInt(@intCast(self.byte())));
            },
            .callable_eval_entry => {
                const module_index = self.module();
                const binding_module = self.module();
                const binding_template: checked.CallableEvalTemplateId = @fromBackingInt(self.word());
                return try program.callableEvalEntryWorker(module_index, .{ .module = binding_module, .template = binding_template });
            },
            .inspect_use => {
                const module_index = self.module();
                return try program.inspectUseWorker(.{ .module = module_index, .entry = self.word() });
            },
            .codec => {
                const module_index = self.module();
                const kind: Codec.PieceKind = @fromBackingInt(@intCast(self.byte()));
                const root: collections.OptionalU32 = @fromBackingInt(self.word());
                var a: u32 = 0;
                var b_operand: u32 = 0;
                switch (Codec.pieceOperands(kind)) {
                    .none => {},
                    .types => {
                        a = @backingInt(try self.typeOf());
                        b_operand = @backingInt(try self.typeOf());
                    },
                    .type_and_name => {
                        a = @backingInt(try self.typeOf());
                        b_operand = @backingInt(try self.name());
                    },
                    .type_and_word => {
                        a = @backingInt(try self.typeOf());
                        b_operand = self.word();
                    },
                }
                const params = try self.typeSpan();
                const ret = try self.typeOf();
                const captures = try self.typeSpan();
                return try Codec.restorePiece(program, module_index, root, kind, a, b_operand, params, ret, captures);
            },
        }
    }
};

/// A stored function value's worker and the types its descriptors describe.
pub const Decoded = struct {
    worker: WorkerId,
    bound: []const TypeId,
    inputs: []const Tables.Operand,
    capture_descs: []const Tables.Operand,
};

fn captureOperands(arena: Allocator, words: []const Tables.Operand, refs: []const u32) Allocator.Error![]const Tables.Operand {
    const out = try arena.alloc(Tables.Operand, refs.len);
    for (out, refs) |*operand, ref| operand.* = words[ref];
    return out;
}

/// Read a stored function's recipe.
pub fn decode(b: *body.Builder, recipe: []const u8) Allocator.Error!Decoded {
    var decoder = Decoder{ .program = b.program, .bytes = recipe };
    decoder.readModules();
    try decoder.readTable();
    defer b.allocator.free(decoder.table);
    const worker = try decoder.worker();
    const graph = try decodeCaptureGraph(&decoder);
    const inputs = try decodeCaptureRefs(&decoder);
    const capture_descs = try decodeCaptureRefs(&decoder);
    const shape = try captureShape(b.program, worker);
    if (inputs.len != shape.inputs) invariant("a stored function's immutable inputs differ from its worker's");
    const arena = b.program.arena.allocator();
    const bound = try captureBinding(arena, .{ .nodes = graph }, inputs, shape.scope);
    const words = try arena.alloc(Tables.Operand, graph.len);
    // Reserve before connecting any edge. Scoped descriptors can capture
    // overrides that capture those descriptors, and dictionaries can cycle.
    for (graph, words) |node, *word| word.* = if (node == .zero) .{ .static = .zero } else .{ .recipe = try b.recipes.reserve() };
    for (graph, words) |node, word| {
        const recipe_node: Tables.Recipe = switch (node) {
            .desc => |desc| blk: {
                const scoped = try arena.alloc(Tables.ScopedOverride, desc.scoped.len);
                for (desc.scoped, scoped) |original, *override| {
                    override.* = .{ .nominal = original.nominal, .methods = undefined };
                    for (original.methods, &override.methods) |method, *out| out.* = if (method) |ref| words[ref] else null;
                }
                break :blk .{ .desc = .{ .ty = desc.ty, .scoped = scoped, .substitute_inputs = false } };
            },
            .callable => |callable| .{ .callable = .{ .entry = try callable.worker.resolve(b.program), .captures = try captureOperands(arena, words, callable.captures) } },
            .table => |table| .{ .table = .{ .worker = try table.worker.resolve(b.program), .inputs = try captureOperands(arena, words, table.inputs) } },
            .zero => continue,
        };
        try b.recipes.set(word.recipe, recipe_node);
    }
    return .{ .worker = worker, .bound = bound, .inputs = try captureOperands(arena, words, inputs), .capture_descs = try captureOperands(arena, words, capture_descs) };
}

/// Set up every worker stored function `recipe` names, exactly as restoring
/// it does (`decode`): its own worker and the workers of its capture
/// graph's callables and tables, appended to `out`. A unit whose module
/// stored the value lowers them for the readers that restore it.
pub fn recipeWorkers(program: *Program, recipe: []const u8, out: *std.ArrayList(WorkerId)) Allocator.Error!void {
    var decoder = Decoder{ .program = program, .bytes = recipe };
    decoder.readModules();
    try decoder.readTable();
    defer program.allocator.free(decoder.table);
    try out.append(program.allocator, try decoder.worker());
    for (try decodeCaptureGraph(&decoder)) |node| switch (node) {
        .callable => |callable| try out.append(program.allocator, try callable.worker.resolve(program)),
        .table => |table| try out.append(program.allocator, try table.worker.resolve(program)),
        .desc, .zero => {},
    };
}

test "stored type metadata preserves field defaults across module reindexing" {
    const allocator = std.testing.allocator;
    var source_program: lower.TestProgram = undefined;
    try source_program.init(allocator, .program);
    defer source_program.deinit();
    const source = source_program.program;
    var destination_program: lower.TestProgram = undefined;
    try destination_program.init(allocator, .program);
    defer destination_program.deinit();
    const destination = destination_program.program;
    var source_modules: [2]types.ModuleIndex = undefined;
    var destination_modules: [2]types.ModuleIndex = undefined;
    for (0..2) |index| {
        source_modules[index] = try source.module_set.addModule(&source_program.view(@intCast(index + 1)));
        destination_modules[index] = try destination.module_set.addModule(&destination_program.view(@intCast(2 - index)));
    }
    const name = try source.store.internName("count");
    const number = try source.store.primitive(.u8);
    var fields = [_]types.Field{.{ .name = name, .ty = number, .kind = .inline_slot }};
    const required = try source.store.intern(.{ .record = .{ .fields = &fields, .ext = null } });
    fields[0].default = .some(.{ .module = source_modules[0], .ordinal = 10 });
    const defaulted = try source.store.intern(.{ .record = .{ .fields = &fields, .ext = null } });
    const root = try source.store.intern(.{ .tuple = &.{ required, defaulted } });
    var encoder: Encoder = .{ .allocator = allocator, .program = source };
    defer encoder.deinit();
    const root_index = try encoder.tableIndex(root);
    const bytes = try encoder.finish();
    defer allocator.free(bytes);

    // Validate exactly the entries the encoder produced, including truncation.
    var reader: MetadataReader = .{ .bytes = encoder.table.items, .modules = @intCast(encoder.modules.items.len) };
    for (0..encoder.table_len) |_| {
        try reader.typeEntry();
        reader.types += 1;
    }
    try std.testing.expectEqual(@as(usize, 0), reader.remaining());
    if (base.checks_cache_contents) for (0..encoder.table.items.len) |len| {
        var truncated: MetadataReader = .{ .bytes = encoder.table.items[0..len], .modules = 1 };
        const result: error{InvalidMetadata}!void = blk: {
            for (0..encoder.table_len) |_| {
                truncated.typeEntry() catch |err| break :blk err;
                truncated.types += 1;
            }
        };
        try std.testing.expectError(error.InvalidMetadata, result);
    };

    var decoder: Decoder = .{ .program = destination, .bytes = bytes };
    decoder.readModules();
    try decoder.readTable();
    defer allocator.free(decoder.table);
    const restored = destination.store.span(destination.store.get(decoder.table[root_index]).tuple);
    try std.testing.expect(restored[0] != restored[1]);
    try std.testing.expectEqual(@as(?types.FieldDefault, null), destination.store.fieldSpan(destination.store.get(restored[0]).record.fields)[0].default.get());
    const restored_default = destination.store.fieldSpan(destination.store.get(restored[1]).record.fields)[0].default.get().?;
    try std.testing.expectEqual(destination_modules[1], restored_default.module);
    try std.testing.expectEqual(@as(u32, 10), restored_default.ordinal);
}

test "Debug builds check function unit metadata for the integer list template tag, its single module reference, and its item type" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    try std.testing.expectEqual(@as(u8, 11), @backingInt(Tag.callable_eval_entry));
    try std.testing.expectEqual(@as(u8, 12), @backingInt(Tag.template_list_int));
    // An integer list template recipe has one module, the worker's
    // identity, and an item type byte. Unlike the callable-entry recipe, it
    // has no second module reference.
    var bytes = [_]u8{ 12, 0, 0, 0, 0 } ++ @as([32]u8, @splat(23)) ++ [_]u8{@backingInt(lower.ListIntItem.u32)};
    const item_at = bytes.len - 1;
    for (std.enums.values(lower.ListIntItem)) |item| {
        bytes[item_at] = @backingInt(item);
        var reader = MetadataReader{ .bytes = &bytes, .modules = 1 };
        try reader.worker();
        try std.testing.expectEqual(@as(usize, 0), reader.remaining());
    }
    for (0..bytes.len) |len| {
        var truncated = MetadataReader{ .bytes = bytes[0..len], .modules = 1 };
        try std.testing.expectError(error.InvalidMetadata, truncated.worker());
    }
    bytes[item_at] = @intCast(@typeInfo(lower.ListIntItem).@"enum".field_values.len);
    var invalid_item = MetadataReader{ .bytes = &bytes, .modules = 1 };
    try std.testing.expectError(error.InvalidMetadata, invalid_item.worker());
    bytes[item_at] = @backingInt(lower.ListIntItem.u32);
    bytes[1] = 1;
    var invalid = MetadataReader{ .bytes = &bytes, .modules = 1 };
    try std.testing.expectError(error.InvalidMetadata, invalid.worker());
}

/// One declaration entry as `paddedRecordEntry` writes it: a named field by
/// its label text, or an unnamed field by its position in the padding.
const EncodedDeclaredEntry = union(enum) {
    named: []const u8,
    padding: u32,
};

/// The table entry of `Pad({ a : U64 })` for `Pad(r) := { z : U64, _ : U8, ..r }`,
/// with its declaration entries written by `entries`.
fn paddedRecordEntry(out: *std.ArrayList(u8), entries: []const EncodedDeclaredEntry) Allocator.Error!void {
    const allocator = std.testing.allocator;
    const Write = struct {
        fn word(bytes: *std.ArrayList(u8), value: u32) Allocator.Error!void {
            var encoded: [4]u8 = undefined;
            std.mem.writeInt(u32, &encoded, value, .little);
            try bytes.appendSlice(std.testing.allocator, &encoded);
        }
        fn name(bytes: *std.ArrayList(u8), text: []const u8) Allocator.Error!void {
            try word(bytes, @intCast(text.len));
            try bytes.appendSlice(std.testing.allocator, text);
        }
    };
    try out.append(allocator, @backingInt(std.meta.Tag(types.Node).record));
    try Write.word(out, 2);
    for ([_][]const u8{ "a", "z" }) |field| {
        try Write.name(out, field);
        try Write.word(out, 0);
        try out.append(allocator, @backingInt(types.FieldKind.inline_slot));
        try Write.word(out, 0);
        try out.append(allocator, 0); // no default
    }
    try Write.word(out, @backingInt(OptionalTypeIndex.none));
    try out.append(allocator, 1);
    try Write.word(out, 1); // one unnamed field
    try Write.word(out, 0);
    try Write.word(out, @intCast(entries.len));
    const EntryTag = std.meta.Tag(types.DeclaredEntry);
    for (entries) |entry| switch (entry) {
        .named => |label| {
            try out.append(allocator, @backingInt(EntryTag.named));
            try Write.name(out, label);
        },
        .padding => |ordinal| {
            try out.append(allocator, @backingInt(EntryTag.padding));
            try Write.word(out, ordinal);
        },
    };
}

test "Debug builds check function unit metadata for a padded record's declaration entries" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const Case = struct { entries: []const EncodedDeclaredEntry, valid: bool };
    const cases = [_]Case{
        .{ .entries = &.{ .{ .named = "z" }, .{ .padding = 0 } }, .valid = true },
        .{ .entries = &.{ .{ .named = "z" }, .{ .padding = 0 }, .{ .named = "a" } }, .valid = true },
        // A label the record does not have.
        .{ .entries = &.{ .{ .named = "y" }, .{ .padding = 0 } }, .valid = false },
        // A padding position past the unnamed fields.
        .{ .entries = &.{ .{ .named = "z" }, .{ .padding = 1 } }, .valid = false },
        // A field named twice.
        .{ .entries = &.{ .{ .named = "z" }, .{ .padding = 0 }, .{ .named = "z" } }, .valid = false },
        // An unnamed field with no entry.
        .{ .entries = &.{.{ .named = "z" }}, .valid = false },
    };
    for (cases) |case| {
        var bytes: std.ArrayList(u8) = .empty;
        defer bytes.deinit(allocator);
        try paddedRecordEntry(&bytes, case.entries);
        var reader = MetadataReader{ .bytes = bytes.items, .types = 1 };
        if (case.valid) {
            try reader.typeEntry();
            try std.testing.expectEqual(@as(usize, 0), reader.remaining());
        } else {
            try std.testing.expectError(error.InvalidMetadata, reader.typeEntry());
        }
    }
}

test "Debug builds check function unit metadata for both callable eval entry module references" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    var bytes = [_]u8{ @backingInt(Tag.callable_eval_entry), 0, 0, 0, 0, 1, 0, 0, 0, 23, 0, 0, 0 };
    var reader = MetadataReader{ .bytes = &bytes, .modules = 2 };
    try reader.worker();
    try std.testing.expectEqual(@as(usize, 0), reader.remaining());
    for (0..bytes.len) |len| {
        var truncated = MetadataReader{ .bytes = bytes[0..len], .modules = 2 };
        try std.testing.expectError(error.InvalidMetadata, truncated.worker());
    }
    for ([_]usize{ 1, 5 }) |offset| {
        const original = bytes[offset];
        bytes[offset] = 2;
        var invalid = MetadataReader{ .bytes = &bytes, .modules = 2 };
        try std.testing.expectError(error.InvalidMetadata, invalid.worker());
        bytes[offset] = original;
    }
}

test "Debug builds check function unit metadata for an inspection use's module reference" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    var bytes = [_]u8{ @backingInt(Tag.inspect_use), 1, 0, 0, 0, 23, 0, 0, 0 };
    var reader = MetadataReader{ .bytes = &bytes, .modules = 2 };
    try reader.worker();
    try std.testing.expectEqual(@as(usize, 0), reader.remaining());
    for (0..bytes.len) |len| {
        var truncated = MetadataReader{ .bytes = bytes[0..len], .modules = 2 };
        try std.testing.expectError(error.InvalidMetadata, truncated.worker());
    }
    bytes[1] = 2;
    var invalid = MetadataReader{ .bytes = &bytes, .modules = 2 };
    try std.testing.expectError(error.InvalidMetadata, invalid.worker());
}

test "function unit metadata reads its callables, and Debug builds reject truncated records and invalid type and module references" {
    const allocator = std.testing.allocator;
    var bytes: std.ArrayList(u8) = .empty;
    defer bytes.deinit(allocator);
    const Write = struct {
        fn word(out: *std.ArrayList(u8), value: u32) Allocator.Error!void {
            var encoded: [4]u8 = undefined;
            std.mem.writeInt(u32, &encoded, value, .little);
            try out.appendSlice(std.testing.allocator, &encoded);
        }
    };
    try Write.word(&bytes, 1); // one module
    try bytes.appendNTimes(allocator, 42, 32);
    try Write.word(&bytes, 1); // one type
    try bytes.append(allocator, @backingInt(std.meta.Tag(types.Node).empty_record));
    try Write.word(&bytes, 3); // descriptor -> override -> table -> descriptor
    try bytes.append(allocator, @backingInt(std.meta.Tag(CaptureNode).desc));
    const descriptor_ref = bytes.items.len;
    try Write.word(&bytes, 0); // its type
    try Write.word(&bytes, 1); // one scoped override
    try Write.word(&bytes, 0); // nominal type
    try bytes.append(allocator, 1);
    const scoped_ref = bytes.items.len;
    try Write.word(&bytes, 1); // forward callable reference
    try bytes.appendSlice(allocator, &.{ 0, 0 });
    for ([_]std.meta.Tag(CaptureNode){ .callable, .table }, [_]u32{ 2, 0 }) |tag, ref| {
        try bytes.append(allocator, @backingInt(tag));
        try Write.word(&bytes, 6);
        try bytes.append(allocator, @backingInt(Tag.structural));
        try Write.word(&bytes, 0);
        try bytes.append(allocator, @typeInfo(@FieldType(lower.WorkerKey, "structural")).@"enum".field_values[0]);
        try Write.word(&bytes, 1);
        try Write.word(&bytes, ref);
    }
    try Write.word(&bytes, 1); // one producer table
    try Write.word(&bytes, 29); // native image symbol
    try Write.word(&bytes, 1); // one descriptor input
    const origin_ref = bytes.items.len;
    try Write.word(&bytes, 0);
    try Write.word(&bytes, 1); // one capture-record descriptor
    try Write.word(&bytes, 31); // native image symbol
    try Write.word(&bytes, 3); // leading opaque words
    try Write.word(&bytes, 1); // one element descriptor
    try Write.word(&bytes, 0);
    try Write.word(&bytes, 1); // one callable
    const identity: LIR.ProcIdentity = .{ .bytes = @splat(19) };
    try bytes.appendSlice(allocator, &identity.bytes);
    try Write.word(&bytes, 23); // native image symbol
    try Write.word(&bytes, 1); // one capture
    try Write.word(&bytes, 0);
    try Write.word(&bytes, 0); // descriptors
    try Write.word(&bytes, 0); // dictionaries
    try Write.word(&bytes, 0); // table words
    try bytes.append(allocator, 0); // composed
    try Write.word(&bytes, 6); // structural worker: tag + module + operation
    try bytes.append(allocator, @backingInt(Tag.structural));
    const module_ref = bytes.items.len;
    try Write.word(&bytes, 0);
    try bytes.append(allocator, @typeInfo(@FieldType(lower.WorkerKey, "structural")).@"enum".field_values[0]);
    const view = try MetadataView.init(bytes.items);
    var functions = view.functions();
    try std.testing.expectEqual(CompiledFunction{ .identity = identity, .symbol = 23 }, functions.next().?);
    try std.testing.expectEqual(@as(?CompiledFunction, null), functions.next());
    var table_symbols = view.tableSymbols();
    try std.testing.expectEqual(@as(?u32, 29), table_symbols.next());
    try std.testing.expectEqual(@as(?u32, null), table_symbols.next());
    var record_symbols = view.recordSymbols();
    try std.testing.expectEqual(@as(?u32, 31), record_symbols.next());
    try std.testing.expectEqual(@as(?u32, null), record_symbols.next());
    var index = try MetadataIndex.init(allocator, bytes.items);
    defer index.deinit(allocator);
    try std.testing.expectEqualSlices([32]u8, &.{@splat(42)}, index.modules);
    try std.testing.expectEqual(@as(usize, 1), index.types.len);
    try std.testing.expectEqual(@as(usize, 3), index.graph.len);
    for (index.graph, [_]std.meta.Tag(CaptureNode){ .desc, .callable, .table }) |at, tag| try std.testing.expectEqual(@backingInt(tag), bytes.items[at]);
    for ([_][]const u32{ index.tables, index.records }, [_]usize{ view.tables_at, view.records_at }) |starts, at| try std.testing.expectEqualSlices(u32, &.{@intCast(at)}, starts);
    try std.testing.expectEqual(@as(?u32, @intCast(view.functions_at)), index.functions.get(identity));
    try std.testing.expectEqual(@as(u32, 1), index.functions.count());
    if (!base.checks_cache_contents) return;
    for (0..bytes.items.len) |len| try std.testing.expectError(error.InvalidMetadata, MetadataView.init(bytes.items[0..len]));
    bytes.items[origin_ref] = 3;
    try std.testing.expectError(error.InvalidMetadata, MetadataView.init(bytes.items));
    bytes.items[origin_ref] = 0;
    bytes.items[descriptor_ref] = 1;
    try std.testing.expectError(error.InvalidMetadata, MetadataView.init(bytes.items));
    bytes.items[descriptor_ref] = 0;
    bytes.items[scoped_ref] = 3;
    try std.testing.expectError(error.InvalidMetadata, MetadataView.init(bytes.items));
    bytes.items[scoped_ref] = 1;
    bytes.items[module_ref] = 1;
    try std.testing.expectError(error.InvalidMetadata, MetadataView.init(bytes.items));
    bytes.items[module_ref] = 0;
    try bytes.append(allocator, 0);
    try std.testing.expectError(error.InvalidMetadata, MetadataView.init(bytes.items));
}

/// Note every template of `program`'s unit that a link's encoding of one of
/// the workers it exports names (`Program.noteLinkTemplate`), by encoding
/// each as one is encoded and discarding the bytes. Every worker another
/// unit imports is one of these, so another unit's encoding naming one of
/// this unit's templates names it through such an encoding.
pub fn recordExportedLinkTemplates(program: *Program) Allocator.Error!void {
    var encoder = Encoder{ .allocator = program.allocator, .program = program, .link_names = true, .proc_identities = true, .link_templates = .collected };
    defer encoder.deinit();
    var index: usize = 0;
    while (index < program.workers.items.len) : (index += 1) {
        const record = program.workers.items[index];
        if (record.imported or !record.lowered or !Program.exportableKind(record.key)) continue;
        if (std.debug.runtime_safety and !program.result.store.getProcSpecImmediate(record.proc).exported) invariant("an exportable worker the unit lowered is not exported");
        encoder.bytes.clearRetainingCapacity();
        try encoder.worker(@fromBackingInt(@intCast(index)));
    }
}

/// What an encoded needs list is for: an export record another unit reads,
/// or a comparison of two lists within one lowering.
pub const NeedsUse = enum { exported, compared };

/// A worker's needs list (`tables.Needs`) as bytes another unit reads, in
/// the encoding of a stored function's recipe: its types and workers named
/// by module link identities, never by this lowering's ids or a checked
/// snapshot that can change while the native object stays reusable. Caller frees.
pub fn encodeNeeds(allocator: Allocator, program: *Program, needs: Tables.Needs, use: NeedsUse) Allocator.Error![]const u8 {
    var encoder = Encoder{ .allocator = allocator, .program = program, .link_names = true, .proc_identities = true, .link_templates = switch (use) {
        .exported => .exported,
        .compared => null,
    } };
    defer encoder.deinit();
    try encoder.word(needs.input_count);
    try encoder.word(@intCast(needs.recipes.len));
    for (needs.recipes) |recipe| {
        try encoder.bytes.append(allocator, @backingInt(std.meta.activeTag(recipe)));
        switch (recipe) {
            .input, .inherited, .scope_table => |index| try encoder.word(index),
            .desc => |desc| {
                try encoder.typeOf(desc.ty);
                try encoder.bytes.append(allocator, @intFromBool(desc.substitute_inputs));
                try encoder.word(@intCast(desc.scoped.len));
                for (desc.scoped) |override| {
                    try encoder.typeOf(override.nominal);
                    for (override.methods) |method| {
                        try encoder.bytes.append(allocator, @intFromBool(method != null));
                        if (method) |operand| try encodeOperand(&encoder, operand);
                    }
                }
            },
            .args_desc => |args| {
                try encoder.word(args.leading);
                try encoder.bytes.append(allocator, @intFromBool(args.capture_record));
                try encodeOperands(&encoder, args.elems);
            },
            .callable => |callable| {
                try encoder.worker(callable.entry);
                try encodeOperands(&encoder, callable.captures);
            },
            .table => |table| {
                try encoder.worker(table.worker);
                try encodeOperands(&encoder, table.inputs);
            },
            .tag_index => |tag| {
                try encodeOperand(&encoder, tag.desc);
                try encoder.name(tag.name);
            },
            .field_index => |field| {
                try encodeOperand(&encoder, field.desc);
                try encoder.name(field.name);
            },
            .update_plan => |update| {
                try encodeOperand(&encoder, update.base);
                try encodeOperand(&encoder, update.result);
                try encoder.word(@intCast(update.names.len));
                for (update.names) |name| try encoder.name(name);
            },
            .adapt_plan => |plan| {
                try encodeOperand(&encoder, plan.from);
                try encodeOperand(&encoder, plan.to);
            },
            .names_block => |block| try encodeOperand(&encoder, block.desc),
            .rest_desc => |rest| {
                try encodeOperand(&encoder, rest.desc);
                try encoder.word(@intCast(rest.names.len));
                for (rest.names) |name| try encoder.name(name);
            },
        }
    }
    try encoder.word(@intCast(needs.slots.len));
    for (needs.slots) |slot| try encoder.word(@backingInt(slot));
    try encoder.word(@intCast(needs.demand.len));
    for (needs.demand) |entry| {
        try encoder.word(entry.word);
        try encoder.bytes.append(allocator, @intCast(entry.ops.bits.mask));
    }
    return try encoder.finish();
}

fn encodeOperands(encoder: *Encoder, operands: []const Tables.Operand) Allocator.Error!void {
    try encoder.word(@intCast(operands.len));
    for (operands) |operand| try encodeOperand(encoder, operand);
}

/// An operand: another recipe, or a static word, which a recipe holds
/// only as a closed type's descriptor or the null word.
fn encodeOperand(encoder: *Encoder, operand: Tables.Operand) Allocator.Error!void {
    switch (operand) {
        .recipe => |id| {
            try encoder.bytes.append(encoder.allocator, 0);
            try encoder.word(@backingInt(id));
        },
        .static => |word| switch (word) {
            .desc => |ty| {
                try encoder.bytes.append(encoder.allocator, 1);
                try encoder.typeOf(ty);
            },
            .zero => try encoder.bytes.append(encoder.allocator, 2),
            .scoped_desc, .callable, .table, .node, .int => invariant("a recipe holds a static word other than a closed type's descriptor or the null word"),
        },
    }
}

/// Read the needs list `encodeNeeds` wrote, its types and workers in this
/// lowering, allocated in the program's arena. Its bytes are this
/// compiler's: complete entries are admitted by `boxy_object_cache.decodeView`.
/// Link identities bind the records to the current checked module graph.
pub fn decodeNeeds(program: *Program, bytes: []const u8) Allocator.Error!Tables.Needs {
    const arena = program.arena.allocator();
    var decoder = Decoder{ .program = program, .link_names = true, .bytes = bytes };
    decoder.readModules();
    try decoder.readTable();
    defer program.allocator.free(decoder.table);
    const input_count = decoder.word();
    const recipes = try arena.alloc(Tables.Recipe, decoder.word());
    for (recipes) |*recipe| {
        const tag: std.meta.Tag(Tables.Recipe) = @fromBackingInt(@intCast(decoder.byte()));
        recipe.* = switch (tag) {
            .input => .{ .input = decoder.word() },
            .inherited => .{ .inherited = decoder.word() },
            .scope_table => .{ .scope_table = decoder.word() },
            .desc => blk: {
                const ty = try decoder.typeOf();
                const substitute_inputs = decoder.byte() != 0;
                const scoped = try arena.alloc(Tables.ScopedOverride, decoder.word());
                for (scoped) |*override| {
                    override.* = .{ .nominal = try decoder.typeOf(), .methods = undefined };
                    for (&override.methods) |*method| method.* = if (decoder.byte() != 0) try decodeOperand(&decoder) else null;
                }
                break :blk .{ .desc = .{ .ty = ty, .scoped = scoped, .substitute_inputs = substitute_inputs } };
            },
            .args_desc => blk: {
                const leading = decoder.word();
                const capture_record = decoder.byte() != 0;
                break :blk .{ .args_desc = .{ .leading = leading, .elems = try decodeOperands(&decoder), .capture_record = capture_record } };
            },
            .callable => blk: {
                const entry = try decoder.worker();
                break :blk .{ .callable = .{ .entry = entry, .captures = try decodeOperands(&decoder) } };
            },
            .table => blk: {
                const worker = try decoder.worker();
                break :blk .{ .table = .{ .worker = worker, .inputs = try decodeOperands(&decoder) } };
            },
            .tag_index => blk: {
                const desc = try decodeOperand(&decoder);
                break :blk .{ .tag_index = .{ .desc = desc, .name = try decoder.name() } };
            },
            .field_index => blk: {
                const desc = try decodeOperand(&decoder);
                break :blk .{ .field_index = .{ .desc = desc, .name = try decoder.name() } };
            },
            .update_plan => blk: {
                const update_base = try decodeOperand(&decoder);
                const result = try decodeOperand(&decoder);
                const names = try arena.alloc(types.NameId, decoder.word());
                for (names) |*name| name.* = try decoder.name();
                break :blk .{ .update_plan = .{ .base = update_base, .result = result, .names = names } };
            },
            .adapt_plan => blk: {
                const from = try decodeOperand(&decoder);
                break :blk .{ .adapt_plan = .{ .from = from, .to = try decodeOperand(&decoder) } };
            },
            .names_block => .{ .names_block = .{ .desc = try decodeOperand(&decoder) } },
            .rest_desc => blk: {
                const desc = try decodeOperand(&decoder);
                const names = try arena.alloc(types.NameId, decoder.word());
                for (names) |*name| name.* = try decoder.name();
                break :blk .{ .rest_desc = .{ .desc = desc, .names = names } };
            },
        };
    }
    const slots = try arena.alloc(Tables.RecipeId, decoder.word());
    for (slots) |*slot| slot.* = @fromBackingInt(decoder.word());
    const demand = try arena.alloc(Tables.Demand, decoder.word());
    for (demand) |*entry| {
        const word = decoder.word();
        var ops: StaticDescs.OpSet = .empty;
        ops.bits.mask = @intCast(decoder.byte());
        entry.* = .{ .word = word, .ops = ops };
    }
    return .{ .input_count = input_count, .recipes = recipes, .slots = slots, .demand = demand };
}

fn decodeOperands(decoder: *Decoder) Allocator.Error![]const Tables.Operand {
    const operands = try decoder.program.arena.allocator().alloc(Tables.Operand, decoder.word());
    for (operands) |*operand| operand.* = try decodeOperand(decoder);
    return operands;
}

fn decodeOperand(decoder: *Decoder) Allocator.Error!Tables.Operand {
    return switch (decoder.byte()) {
        0 => .{ .recipe = @fromBackingInt(decoder.word()) },
        1 => .{ .static = .{ .desc = try decoder.typeOf() } },
        2 => .{ .static = .zero },
        else => invariant("an encoded needs list holds an operand of no kind"),
    };
}

/// Serialize the selected cyclic graph, then return only independent bytes.
/// Both temporary graphs are gone before the caller reads the result.
fn selectedCaptureMetadataForTest(allocator: Allocator, retained: *Retained) (Allocator.Error || error{TestExpectedEqual})![]const u8 {
    var scratch = std.heap.ArenaAllocator.init(allocator);
    defer scratch.deinit();
    var graph = CaptureGraphBuilder{ .retained = retained, .scratch = scratch.allocator() };
    defer graph.deinit();
    const roots = try graph.span(retained.program.static_descs.unfilled_tables.items[0].inputs);
    var selected = CaptureSelection{ .allocator = allocator, .scratch = scratch.allocator(), .source = .{ .nodes = graph.nodes.items } };
    defer selected.deinit();
    const inputs = try selected.span(roots);
    // A descriptor's override captures a table which points back to both
    // itself and the descriptor. Shared roots remain shared after selection.
    try std.testing.expectEqual(@as(usize, 3), selected.nodes.items.len);
    try std.testing.expectEqualSlices(u32, &.{ 0, 2 }, inputs);
    try std.testing.expectEqual(@as(?u32, 1), selected.nodes.items[0].desc.scoped[0].methods[0]);
    try std.testing.expectEqualSlices(u32, &.{2}, selected.nodes.items[1].callable.captures);
    try std.testing.expectEqualSlices(u32, &.{ 0, 2 }, selected.nodes.items[2].table.inputs);
    var encoder = Encoder{ .allocator = allocator, .program = retained.program, .link_names = true };
    defer encoder.deinit();
    try encodeCaptureGraph(&encoder, selected.nodes.items);
    try encoder.word(1);
    try encoder.word(0); // native image symbol
    try encodeCaptureRefs(&encoder, inputs);
    try encoder.word(0); // capture records
    try encoder.word(0); // compiled functions
    return try encoder.finish();
}

fn captureSerializationScratchCase(allocator: Allocator) (Allocator.Error || error{ InvalidMetadata, TestExpectedEqual })!void {
    const setup = std.testing.allocator;
    // The test installs explicit producer records; no runtime code is
    // needed to encode this graph.
    var test_program: lower.TestProgram = undefined;
    try test_program.init(setup, .program);
    defer test_program.deinit();
    const program = test_program.program;
    const module = try program.module_set.addModule(&test_program.view(9));
    const worker_id = try program.crashDictionaryWorker(module, .checked_error);
    const identity = program.result.store.getProcSpecImmediate(program.worker(worker_id).proc).identity;
    var retained = Retained{ .allocator = allocator, .program = program };
    defer retained.workers.deinit(setup);
    try retained.workers.put(setup, identity, worker_id);
    const ty = try program.store.emptyRecord();
    const producer = &program.static_descs;
    try producer.scopes.ensureUnusedCapacity(setup, 2);
    producer.scopes.appendAssumeCapacity(&.{});
    producer.scopes.appendAssumeCapacity(try setup.dupe(StaticDescs.ScopedMethods, &.{.{
        .nominal = ty,
        .methods = .{ .{ .callable = 7 }, null, null },
    }}));
    const desc: StaticDescs.CaptureWord = .{ .scoped_desc = .{ .ty = ty, .scope = @fromBackingInt(1) } };
    try producer.unfilled_tables.ensureUnusedCapacity(setup, 1);
    producer.unfilled_tables.appendAssumeCapacity(.{
        .worker = worker_id,
        .inputs = try setup.dupe(StaticDescs.CaptureWord, &.{ desc, .{ .table = 5 } }),
        .reserved = .{ .slot = @fromBackingInt(5), .node = 5 },
        .index = 0,
    });
    try producer.captured_tables.put(setup, 5, 0);
    try producer.captured_callables.ensureUnusedCapacity(setup, 1);
    producer.captured_callables.putAssumeCapacity(7, .{ .identity = identity, .words = try setup.dupe(StaticDescs.CaptureWord, &.{.{ .table = 5 }}) });
    try producer.captured_records.ensureUnusedCapacity(setup, 1);
    producer.captured_records.appendAssumeCapacity(.{ .leading = 2, .elems = try setup.dupe(StaticDescs.CaptureWord, &.{desc}), .reserved = .{ .slot = @fromBackingInt(6), .node = 6 } });
    // The unit's image holds both.
    var symbols: ImageSymbols = .empty;
    defer symbols.deinit(setup);
    try symbols.put(setup, @fromBackingInt(5), 2);
    try symbols.put(setup, @fromBackingInt(6), 3);

    // Failure injection covers serialization, after producer setup completes.
    program.allocator = allocator;
    defer program.allocator = setup;
    for (0..3) |_| {
        const bytes = encodeMetadata(&retained, &program.result, &.{}, &symbols) catch |err| {
            try std.testing.expectEqual(@as(usize, 0), program.arena.queryCapacity());
            return err;
        };
        defer allocator.free(bytes);
        // This is checked after the operation's local arena is destroyed.
        const view = try MetadataView.init(bytes);
        var table_symbols = view.tableSymbols();
        try std.testing.expectEqual(@as(?u32, 2), table_symbols.next());
        var record_symbols = view.recordSymbols();
        try std.testing.expectEqual(@as(?u32, 3), record_symbols.next());
        try std.testing.expectEqual(@as(usize, 0), program.arena.queryCapacity());
        const selected = selectedCaptureMetadataForTest(allocator, &retained) catch |err| {
            try std.testing.expectEqual(@as(usize, 0), program.arena.queryCapacity());
            return err;
        };
        defer allocator.free(selected);
        _ = try MetadataView.init(selected);
        var index = try MetadataIndex.init(allocator, selected);
        defer index.deinit(allocator);
        try std.testing.expectEqual(@as(usize, 3), index.graph.len);
        try std.testing.expectEqual(@as(usize, 0), program.arena.queryCapacity());
    }
}

test "capture serialization scratch does not accumulate in a retained program" {
    try captureSerializationScratchCase(std.testing.allocator);
}

test "capture serialization scratch releases cyclic graphs on every allocation failure" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, captureSerializationScratchCase, .{});
}
