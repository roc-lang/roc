//! `.boxy` lowering: checked modules directly to LIR, one worker per
//! reachable procedure template, lowered once at its checked definition type
//! (design.md "`.boxy` Runtime Lowering").
//!
//! The lowerer runs one worklist over reachable workers, seeded from the
//! requested roots and grown by the call targets, dictionary targets, and
//! function values the bodies it lowers name. Every memo is keyed by checked
//! identity. Body lowering keeps its pending work on explicit stacks (see
//! `body.zig`).

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const check = @import("check");
const can = @import("can");
const layout = @import("layout");
const host_boundary = layout.host_boundary_digest;
const lir_core = @import("lir_core");

const Common = @import("../common.zig");
const types = @import("types.zig");
const Layouts = @import("layouts.zig").Layouts;
const StaticDescs = @import("static_descs.zig").StaticDescs;
const Body = @import("body.zig");
const Codec = @import("codec.zig");
const const_schema = @import("const_schema.zig");
const StoredFn = @import("stored_fn.zig");
const Tables = @import("tables.zig");
const ConstSchema = const_schema.ConstSchema;

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;
const ExprId = check.CheckedBodies.ExprId;
const BinderId = check.CheckedBodies.BinderId;
const PatternId = check.CheckedBodies.PatternId;
const checked_names = check.CheckedNames;
const static_dispatch = check.StaticDispatchRegistry;
const LIR = lir_core.LIR;
const LirProgram = lir_core.Program;
const RootMetadata = lir_core.RootMetadata.RootMetadata;

const TypeId = types.TypeId;
const ModuleIndex = types.ModuleIndex;
const invariant = types.invariant;

/// Everything one `.boxy` lowering reads.
pub const Input = struct {
    modules: Common.CheckedModules,
    roots: Common.RootRequests,
    target_usize: base.target.TargetUsize,
    inline_expects: enum { run, omit } = .run,
    /// Allow `List.map` to reuse a unique input list's allocation (see
    /// `SolvedLirLower.Options.list_in_place_map`).
    list_in_place_map: bool = false,
    /// Record each platform entrypoint's host boundary digest.
    host_boundary_digests: bool = false,
    /// The lowering is a compile-time evaluator's: its roots are
    /// compile-time roots, each lowered with the plan and stored type the
    /// store writer keeps its value by (`LirProgram.ConstRootPlan`), and a
    /// read of a compile-time value no evaluation has completed crashes as
    /// a read of a failed value, which the evaluator retries once the value
    /// completes (design.md "Dependency-Ordered Compile-Time Evaluation").
    /// Its program runs before any literal table exists, so every evidence
    /// parameter is a dictionary (`Program.runtimeDictionary`) and each
    /// instance-dependent literal is converted where it is.
    compile_time: bool = false,
    /// The program evaluates roots holding function values: each type table
    /// names itself (`StaticDescs.data_ordinals`), and the lowering keeps
    /// the program for reading those values (`Output.retained`).
    stored_functions: bool = false,
    /// The unit's function metadata is recorded (`StoredFn.encodeMetadata`):
    /// the lowering keeps the program for encoding it (`Output.retained`).
    /// The unit's code and data do not depend on it.
    function_metadata: bool = false,
    /// What this lowering emits: one program, or one module's object.
    unit: Unit = .program,
    /// Receives step durations and worker counts when detailed timing is
    /// enabled; null records nothing.
    timing: ?*Timing = null,
};

/// Step durations and worker counts of one lowering, for detailed timing
/// output. One lowering runs on one thread, so the fields are plain.
pub const Timing = struct {
    std_io: std.Io,
    steps_ns: [step_count]u64 = @splat(0),
    /// Workers lowered, by `WorkerKey` kind.
    workers_by_kind: [worker_kind_count]u64 = @splat(0),
    /// Type tables filled.
    tables_filled: u64 = 0,

    /// A step that detailed timing itemizes.
    pub const Step = enum {
        /// Module registration, platform identities, source files, hosted
        /// procedures.
        setup,
        /// Queueing every worker a module unit defines.
        seed_workers,
        /// Lowering the requested roots' entry workers.
        roots,
        /// Lowering queued workers' bodies.
        bodies,
        /// Following descriptor operation demands to the descriptors and
        /// override callables they reach.
        demand,
        /// Filling reserved type tables.
        tables,
        /// Layout and static data requests.
        requests,
        /// Encoding exported workers' table needs.
        export_needs,
        /// Procedure names, expect sites, and runtime schemas.
        finish,
        /// Taking the static descriptors, dictionaries, and tables as
        /// static data exports.
        static_descriptors,
    };

    /// The number of `Step` members.
    pub const step_count = @typeInfo(Step).@"enum".field_names.len;
    /// The number of `WorkerKey` kinds.
    pub const worker_kind_count = @typeInfo(std.meta.Tag(WorkerKey)).@"enum".field_names.len;

    fn now(self: *const Timing) i96 {
        return std.Io.Timestamp.now(self.std_io, .awake).nanoseconds;
    }

    /// The time attributed so far to worker bodies, descriptor demand and
    /// type tables.
    fn drainedNs(self: *const Timing) u64 {
        return self.steps_ns[@backingInt(Step.bodies)] +| self.steps_ns[@backingInt(Step.demand)] +| self.steps_ns[@backingInt(Step.tables)];
    }

    /// Add the time since `started` to `step` and return the current time.
    fn lap(self: *Timing, started: i96, step: Step) i96 {
        const finished = self.now();
        self.steps_ns[@backingInt(step)] +|= @intCast(@max(0, finished - started));
        return finished;
    }
};

/// What one lowering emits (design.md "Per-Module Output").
pub const Unit = union(enum) {
    /// Every worker the roots reach, as one program: the interpreter paths,
    /// tests, and compile-time evaluation.
    program,
    /// One module's object: every worker of the module's templates, lowered
    /// as roots, with every other module's worker an imported symbol
    /// (`LIR.LirProcSpec.linked`) its own object defines.
    module: ModuleUnit,
};

/// The module one unit emits: the lowering's root module (`Input.modules`).
pub const ModuleUnit = struct {
    /// The export interface of every imported module's object (what its
    /// unit's ARC solved for each exported worker), by worker identity.
    imports: *ExportInterfaces,
    /// Whether this is the program's root unit: it lowers `Input.roots` as
    /// well, and the workers of every module with platform requirements,
    /// which are lowered at the app's types and belong to no module's own
    /// object (design.md "Host ABI").
    root: bool,
    /// The name each module of the link gives its workers and nominal types.
    names: *const types.ModuleNames,
    /// Resolved platform-header slots of this library unit. An empty slice
    /// means the selected platform binds none; null means no supplied plan.
    hosted_bindings: ?[]const checked.UnitHostedBinding = null,
    /// Whether this is a test unit (`roc test`): every inline expect it
    /// lowers gets a unit-local expect site, whether or not the unit lowers
    /// any test root (design.md "Unit-Image Test Execution").
    expect_sites: bool = false,
};

/// The ownership signature, tail-drive summary and tail carry a unit's ARC
/// solved for one exported worker: what a call to it from another object
/// compiles against (`LIR.LirProcSpec` `rc_*` fields, `may_leave_pending`
/// and `tail_carry`).
pub const ExportInterface = struct {
    rc_borrowed_params: u64 = 0,
    rc_ret_borrowed: bool = false,
    rc_ret_lenders: u64 = 0,
    rc_read_only_params: u64 = 0,
    rc_checked_params: u64 = 0,
    rc_ret_unique: bool = false,
    rc_ret_unique_fields: u64 = 0,
    rc_ret_conditions: []const u32 = &.{},
    may_leave_pending: bool = false,
    tail_carry: bool = false,
    /// The outcome table of the outcome-restitution variant the worker's
    /// object outputs (`LIR.LirProcSpec.rc_outcomes`); empty when it
    /// outputs none. That variant has an interface of its own, under the
    /// identity its demand names (`LIR.ProcIdentity.ownershipVariant`).
    rc_outcomes: []const u32 = &.{},
    /// The worker's function parameters that never outlive its call
    /// (`LIR.LirProcSpec.nonescaping_fn_params`), to which a caller may pass
    /// a callable built in its own frame.
    nonescaping_fn_params: u64 = 0,
    /// The worker's function parameters a call may hand over through the
    /// erased ABI's reuse channel (`LIR.LirProcSpec.capture_reuse_fn_params`).
    capture_reuse_fn_params: u64 = 0,
    /// For a worker that takes a type table: its encoded needs list
    /// (`StoredFn.encodeNeeds`), which an importer fills its tables from.
    table_needs: []const u8 = &.{},
    /// For a step slot variant: how it fills a loop's step slot
    /// (`Program.encodeSlotFills`), which an importer's loop sizes the slot
    /// from (design.md "Loop Step Slots").
    slot_fills: []const u32 = &.{},
    /// For a template's worker: its template's position in its module's
    /// checked table, which a needs list naming the worker by identity
    /// resolves it to (`LirProgram.BoxyExport.template`).
    template: collections.OptionalU32 = .none,
    /// Whether another unit may read this interface: the module's export
    /// digest covers only these (`LirProgram.BoxyExport.visible`).
    visible: bool = false,
    /// Whether the record is of a worker the module's object emits. A
    /// template the object names without emitting its worker
    /// (`LirProgram.BoxyScopeTemplate`) has a record that only locates it,
    /// and no unit calls it or fills its table.
    procedure: bool = true,
};

/// Why a link's encoding names a template (`Program.noteLinkTemplate`):
/// to find the templates the unit's object records, or in an encoding the
/// unit exports for other units to read.
pub const LinkTemplateUse = enum { collected, exported };

/// The export interfaces of every object a unit imports, by worker identity.
/// Units lowered in parallel read and record interfaces concurrently, so
/// every access takes the mutex; an interface, once recorded, never changes.
pub const ExportInterfaces = struct {
    allocator: Allocator,
    io: std.Io,
    map: std.AutoHashMapUnmanaged(LIR.ProcIdentity, ExportInterface) = .empty,
    arena: std.heap.ArenaAllocator,
    mutex: Mutex = .init,

    /// A mutex on hosts with threads; a freestanding compiler runs every
    /// unit on its one thread.
    const Mutex = if (@import("builtin").os.tag == .freestanding) struct {
        pub const init: @This() = .{};
        pub fn lockUncancelable(_: *@This(), _: std.Io) void {}
        pub fn unlock(_: *@This(), _: std.Io) void {}
    } else std.Io.Mutex;

    pub fn init(allocator: Allocator, io: std.Io) ExportInterfaces {
        return .{ .allocator = allocator, .io = io, .arena = std.heap.ArenaAllocator.init(allocator) };
    }

    pub fn deinit(self: *ExportInterfaces) void {
        self.map.deinit(self.allocator);
        self.arena.deinit();
    }

    /// Forget every interface. No unit may be running.
    pub fn clear(self: *ExportInterfaces) void {
        self.map.clearRetainingCapacity();
        _ = self.arena.reset(.retain_capacity);
    }

    /// Adopt the producer's calling contracts before compiling against its
    /// existing objects. A build may already share the producer's table;
    /// tests instead own a separate table which their instrumented units fill.
    pub fn copyFrom(self: *ExportInterfaces, source: *ExportInterfaces) Allocator.Error!void {
        if (self == source) return;
        // A fixed lock order also permits independent consumers to take
        // snapshots without introducing opposing lock acquisition orders.
        const first = if (@intFromPtr(self) < @intFromPtr(source)) self else source;
        const second = if (first == self) source else self;
        first.mutex.lockUncancelable(first.io);
        defer first.mutex.unlock(first.io);
        second.mutex.lockUncancelable(second.io);
        defer second.mutex.unlock(second.io);
        var entries = source.map.iterator();
        while (entries.next()) |entry| {
            var owned = entry.value_ptr.*;
            owned.rc_ret_conditions = try self.arena.allocator().dupe(u32, owned.rc_ret_conditions);
            owned.rc_outcomes = try self.arena.allocator().dupe(u32, owned.rc_outcomes);
            owned.table_needs = try self.arena.allocator().dupe(u8, owned.table_needs);
            owned.slot_fills = try self.arena.allocator().dupe(u32, owned.slot_fills);
            try self.map.put(self.allocator, entry.key_ptr.*, owned);
        }
    }

    /// Record `interface` for `identity`, copying its condition rows.
    pub fn put(self: *ExportInterfaces, identity: LIR.ProcIdentity, interface: ExportInterface) Allocator.Error!void {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        var owned = interface;
        owned.rc_ret_conditions = try self.arena.allocator().dupe(u32, interface.rc_ret_conditions);
        owned.rc_outcomes = try self.arena.allocator().dupe(u32, interface.rc_outcomes);
        owned.table_needs = try self.arena.allocator().dupe(u8, interface.table_needs);
        owned.slot_fills = try self.arena.allocator().dupe(u32, interface.slot_fills);
        try self.map.put(self.allocator, identity, owned);
    }

    /// Record the interface ARC solved for `proc` of `store`, with the
    /// worker's encoded needs list `table_needs` and step slot fills
    /// `slot_fills`, under the procedure's identity, and return it.
    pub fn putProc(self: *ExportInterfaces, store: *const lir_core.LirStore, proc: LIR.LirProcSpecId, table_needs: []const u8, slot_fills: []const u32, boxy_export: LirProgram.BoxyExport) Allocator.Error!ExportInterface {
        const spec = store.getProcSpec(proc);
        const words = store.getU32Span(spec.rc_ret_conditions);
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        const conditions = try self.arena.allocator().alloc(u32, collections.GuardedList.borrowLen(words));
        for (conditions, 0..) |*word, index| word.* = collections.GuardedList.at(words, index);
        const outcome_words = store.getU32Span(spec.rc_outcomes);
        const outcomes = try self.arena.allocator().alloc(u32, collections.GuardedList.borrowLen(outcome_words));
        for (outcomes, 0..) |*word, index| word.* = collections.GuardedList.at(outcome_words, index);
        const interface: ExportInterface = .{
            .rc_borrowed_params = spec.rc_borrowed_params,
            .rc_ret_borrowed = spec.rc_ret_borrowed,
            .rc_ret_lenders = spec.rc_ret_lenders,
            .rc_read_only_params = spec.rc_read_only_params,
            .rc_checked_params = spec.rc_checked_params,
            .rc_ret_unique = spec.rc_ret_unique,
            .rc_ret_unique_fields = spec.rc_ret_unique_fields,
            .rc_ret_conditions = conditions,
            .may_leave_pending = spec.may_leave_pending,
            .tail_carry = spec.tail_carry,
            .rc_outcomes = outcomes,
            .nonescaping_fn_params = spec.nonescaping_fn_params,
            .capture_reuse_fn_params = spec.capture_reuse_fn_params,
            .table_needs = try self.arena.allocator().dupe(u8, table_needs),
            .slot_fills = try self.arena.allocator().dupe(u32, slot_fills),
            .template = boxy_export.template,
            .visible = boxy_export.visible,
        };
        try self.map.put(self.allocator, spec.identity, interface);
        return interface;
    }

    /// Record the interface of every record a module unit's lowering `result`
    /// gives its object: each exported procedure's (`putProc`), with its
    /// needs list, step slot fills and export record, and each template the unit names
    /// without emitting its worker (`LirProgram.BoxyScopeTemplate`).
    pub fn putUnit(self: *ExportInterfaces, result: *const LirProgram.Result) Allocator.Error!void {
        for (result.exported_procs.items) |proc| {
            const identity = result.store.getProcSpec(proc).identity;
            const boxy_export = result.boxy_exports.get(identity) orelse
                invariant("an exported procedure has no export record of its unit");
            _ = try self.putProc(&result.store, proc, result.boxy_table_needs.get(identity) orelse &.{}, result.boxy_slot_fills.get(identity) orelse &.{}, boxy_export);
        }
        for (result.boxy_scope_templates.items) |scope| {
            try self.put(scope.identity, .{ .template = .some(scope.template), .procedure = false });
        }
    }

    pub fn get(self: *ExportInterfaces, identity: LIR.ProcIdentity) ?ExportInterface {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        return self.map.get(identity);
    }
};

test "export interface snapshot owns the complete calling contract" {
    const allocator = std.testing.allocator;
    var producer = ExportInterfaces.init(allocator, std.testing.io);
    defer producer.deinit();
    var consumer = ExportInterfaces.init(allocator, std.testing.io);
    defer consumer.deinit();
    const identity = LIR.ProcIdentity.forTest(1);
    const expected: ExportInterface = .{
        .rc_borrowed_params = 3,
        .rc_ret_borrowed = true,
        .rc_ret_lenders = 2,
        .rc_read_only_params = 1,
        .rc_checked_params = 2,
        .rc_ret_unique = true,
        .rc_ret_unique_fields = 4,
        .rc_ret_conditions = &.{ 7, 8, 9 },
        .may_leave_pending = true,
        .tail_carry = true,
        .rc_outcomes = &.{ 0, 0, 1, 2 },
        .nonescaping_fn_params = 5,
        .capture_reuse_fn_params = 4,
        .table_needs = "producer needs",
        .template = .some(4),
        .visible = true,
    };
    try producer.put(identity, expected);
    try consumer.copyFrom(&producer);
    producer.clear();
    try producer.put(identity, .{ .rc_ret_conditions = &.{ 10, 11, 12 }, .rc_outcomes = &.{ 3, 4 }, .table_needs = "replaced needs" });
    try std.testing.expectEqualDeep(expected, consumer.get(identity).?);
    try consumer.copyFrom(&consumer);
    try std.testing.expectEqualDeep(expected, consumer.get(identity).?);
}

/// The lowered program and the static data it carries.
pub const Output = struct {
    lir_result: LirProgram.Result,
    static_data: []LirProgram.StaticDataExport,
    runtime_schemas: @import("../runtime_schemas.zig").RuntimeSchemaStore,
    /// With `Input.stored_functions` or `Input.function_metadata`, the
    /// program's types and workers.
    retained: ?*StoredFn.Retained = null,
};

/// A worker's identity: what it lowers.
pub const WorkerKey = union(enum) {
    /// A procedure template, lowered at `binding`. `reuse` names the
    /// variant of a promoted local procedure's template that receives an
    /// erased-callable allocation of that kind as its last argument
    /// (`Program.reuseVariant`).
    template: struct { module: ModuleIndex, template: checked_names.CheckedProcedureTemplateId, binding: TemplateBinding = .generic, reuse: ReuseKind = .none },
    /// A function value of type `to` calling one of type `from`, which differ
    /// in the storage of record fields (design.md "Field Kinds"); both are
    /// in the variable space of the worker `outer`, whose descriptors the
    /// value captures after the called function.
    adapter: struct { outer: WorkerId, from: TypeId, to: TypeId },
    /// The `??` default expression `expr` of `module`, evaluated where a
    /// construction omits its field (design.md "Defaulted Fields").
    default: struct { module: ModuleIndex, expr: ExprId },
    /// A lambda or closure expression of the worker `outer`, whose scope
    /// (its type variables and their descriptors) it shares through its
    /// captures.
    /// `captured_scheme` is set for a local procedure's function value whose
    /// own scheme's instantiation it captures (a value compile-time
    /// evaluation stored) rather than taking per call.
    lambda: struct { module: ModuleIndex, expr: ExprId, outer: WorkerId, captured_scheme: bool = false, reuse: ReuseKind = .none },
    /// The erased-callable entry of a template worker that a dictionary
    /// names: it takes the method's arguments as its argument record, the
    /// target's hidden descriptors and dictionaries as its captures, and
    /// calls the target.
    method_entry: WorkerId,
    /// The thunk of literal requirement `literal requirement` of the own scope of worker
    /// `target` instantiated at the types `bound` (a tuple type of them):
    /// an erased worker with no arguments producing the literal's converted
    /// value (design.md "Literal Arguments"), for an instantiation checking
    /// recorded no edge for. A thunk whose value's type mentions a variable of
    /// the body composing it is generic over the target's scheme: `bound` is
    /// the scheme's own variables and row nodes, and it captures their
    /// descriptors (`literalThunkWorker`).
    literal_thunk: struct { target: WorkerId, bound: TypeId, literal_requirement: u32 },
    /// The thunk of literal argument root `root` of `module` in the
    /// compile-time program evaluating it: an erased worker with no
    /// arguments reading the root's compile-time value slot
    /// (`Program.rootValueSlot`), which readers call once the root completes.
    root_slot: struct { module: ModuleIndex, root: checked.ComptimeRootId },
    /// The thunk restoring the stored value of polymorphic constant
    /// instance root `root` of `module` (design.md "Polymorphic
    /// Constants"): an erased worker with no arguments producing the
    /// value, which a table word holding the instance calls. It is named by
    /// the stored value's content, so every unit restoring one instance
    /// defines one procedure.
    root_restore: struct { module: ModuleIndex, root: checked.ComptimeRootId },
    /// A compiler-derived structural method over the descriptor its
    /// dictionary captures.
    structural: StructuralMethod,
    /// A derived `map`/`map!` over the tag union its dictionary describes:
    /// the variant `name` of `arity` payloads has payload `payload_index`
    /// transformed, every other value is re-tagged unchanged.
    structural_map: StructuralMap,
    /// The host-visible wrapper of root request `index`: it takes the
    /// root's checked arguments, supplies the static descriptors and
    /// dictionaries the root's instantiation names, and calls its target
    /// (design.md "Host ABI").
    root: u32,
    /// A worker of a generated codec family (`Codec.Piece`, by index).
    codec: u32,
    /// The initializer of static data request `index`: it builds the
    /// requested constant at its type, for static data materialization.
    static_data: u32,
    /// The initializer of the static data a value-form expression of
    /// `module` that its body keeps reads (`CompileTimeRootTable.inline_literals`):
    /// it builds the expression's value at the reader's committed type.
    inline_literal: struct { module: ModuleIndex, expr: ExprId, ty: TypeId },
    /// The method of a dictionary whose checked evidence resolves its slot
    /// to a crash: a dispatch checking rejected, or one no value can reach
    /// (design.md "Static Dispatch In Monotype"). Calling it crashes.
    crash_dictionary: CrashDictionary,
    /// The erased entry of a method bound to a computed callable
    /// (`MethodTargetKind.callable_binding`): it takes the method's
    /// arguments as its argument record, restores the binding's function
    /// value, and calls it. Its type table is the binding's entry
    /// wrapper's, at the instance the composing dictionary names. A
    /// dictionary or descriptor holds this entry, so composing one never
    /// evaluates the binding's root (design.md "Procedure Aliases").
    callable_eval_entry: CallableEvalBinding,
    /// The erased entry of inspection's use of an inspect override that takes
    /// dictionaries or literal arguments: a `T -> Str` over the variables of
    /// the owner `T`, calling the method with what checking's evidence for
    /// that use supplies (design.md "Inspect Overrides").
    inspect_use: InspectUse,
    /// The static row conversion of `module` from the closed type `from` to
    /// the closed type `to`, whose rows widen `from`'s along the coercion's
    /// reach (design.md "Sealed Result Rows"). Each module converting a pair
    /// has its own worker for it.
    convert: struct { module: ModuleIndex, from: TypeId, to: TypeId },
};

/// What a template worker's scheme variables are bound to while its body is
/// lowered (design.md "Pre-Specialized Integer List Workers").
pub const TemplateBinding = union(enum) {
    /// Every scheme variable is a type variable: the template's one generic
    /// worker.
    generic,
    /// The list item variable of a `List` template (`Program.listItemSlot`)
    /// is the integer type; every other scheme variable is a type variable.
    list_int: ListIntItem,
};

/// The fixed-size integer types every `List` template with a checked body
/// has a pre-specialized worker for (design.md "Pre-Specialized Integer List
/// Workers"), in the declared order its module's unit lowers them in.
pub const ListIntItem = enum(u8) {
    u8,
    i8,
    u16,
    i16,
    u32,
    i32,
    u64,
    i64,
    u128,
    i128,

    /// The primitive type the list item variable is bound to.
    pub fn primitive(self: ListIntItem) types.Primitive {
        return switch (self) {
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
        };
    }

    /// The item type whose worker a call binding the list item variable to
    /// `value` targets, or null when `value` has none.
    pub fn ofPrimitive(value: types.Primitive) ?ListIntItem {
        return switch (value) {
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
            .bool, .str, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => null,
        };
    }

    /// The suffix of the worker's readable name (`Builtin.List.get@U32`).
    pub fn nameSuffix(self: ListIntItem) []const u8 {
        return switch (self) {
            .u8 => "@U8",
            .i8 => "@I8",
            .u16 => "@U16",
            .i16 => "@I16",
            .u32 => "@U32",
            .i32 => "@I32",
            .u64 => "@U64",
            .i64 => "@I64",
            .u128 => "@U128",
            .i128 => "@I128",
        };
    }
};

test "integer list worker identities distinguish all ten bindings and the generic worker" {
    const module_name: [32]u8 = @splat(7);
    const template: checked.TemplateName = .{ .definition = .{ .text = "List.get", .shadow = 0 } };
    const generic = templateWorkerIdentity(module_name, template);
    const items = std.enums.values(ListIntItem);
    try std.testing.expectEqual(@as(usize, 10), items.len);
    for (items, 0..) |item, index| {
        const identity = listIntTemplateWorkerIdentity(module_name, template, item);
        try std.testing.expect(!std.meta.eql(identity, generic));
        try std.testing.expectEqual(identity, listIntTemplateWorkerIdentity(module_name, template, item));
        try std.testing.expect(!std.meta.eql(identity, listIntTemplateWorkerIdentity(@splat(8), template, item)));
        try std.testing.expect(!std.meta.eql(identity, listIntTemplateWorkerIdentity(module_name, .{ .definition = .{ .text = "List.set", .shadow = 0 } }, item)));
        for (items[index + 1 ..]) |other| {
            try std.testing.expect(!std.meta.eql(identity, listIntTemplateWorkerIdentity(module_name, template, other)));
        }
    }
}

test "a template worker is named by its definition's name, not its position" {
    const module_name: [32]u8 = @splat(7);
    const named = templateWorkerIdentity(module_name, .{ .definition = .{ .text = "parse", .shadow = 0 } });
    try std.testing.expectEqual(named, templateWorkerIdentity(module_name, .{ .definition = .{ .text = "parse", .shadow = 0 } }));
    // A shadowed definition of the same name, a constant's entry of that
    // name, and the template at any position are other workers.
    try std.testing.expect(!std.meta.eql(named, templateWorkerIdentity(module_name, .{ .definition = .{ .text = "parse", .shadow = 1 } })));
    try std.testing.expect(!std.meta.eql(named, templateWorkerIdentity(module_name, .{ .constant = .{ .text = "parse", .shadow = 0 } })));
    try std.testing.expect(!std.meta.eql(named, templateWorkerIdentity(module_name, .{ .definition = .{ .text = "pars", .shadow = 0 } })));
    try std.testing.expect(!std.meta.eql(named, templateWorkerIdentity(@splat(8), .{ .definition = .{ .text = "parse", .shadow = 0 } })));
    try std.testing.expect(!std.meta.eql(templateWorkerIdentity(module_name, .{ .position = 3 }), templateWorkerIdentity(module_name, .{ .position = 4 })));
}

/// A worker's list item variable bound to an integer type: its position
/// among the worker's scheme variables, and the type.
pub const ListIntSlot = struct { slot: u32, item: ListIntItem };

/// Why a dictionary slot's method crashes.
pub const CrashDictionary = enum { checked_error, unreachable_value };

/// Where a stored constant lives: a checked module's constant store.
pub const ConstSource = union(enum) { module: ModuleIndex };

/// Whether `primitive` is a 128-bit SIMD vector.
fn descFormatIsVector(primitive: types.Primitive) bool {
    return switch (primitive) {
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => true,
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => false,
    };
}

/// An exported procedure binding's identity within its module.
pub const ExportedBindingKey = struct { module: ModuleIndex, def: @FieldType(checked.ImportedProcedureBindingRef, "def"), pattern: PatternId };

/// The structural methods a dictionary can denote.
pub const StructuralMethod = enum { is_eq, to_hash, to_inspect };

/// A derived map's checked payload selection. Its worker's descriptors are
/// the input union's, the output union's, the selected variant's `arity`
/// input payloads', and the transformed payload's output type's.
pub const StructuralMap = struct { name: types.NameId, payload_index: u32, arity: u32, effectful: bool };

/// Names a worker by its index among the program's workers.
pub const WorkerId = enum(u32) { _ };

/// A record or tag union of a worker's signature whose row ends in a row
/// variable or in a quantified uncommitted tail (`Worker.row_nodes`).
pub const RowNode = struct {
    /// Its descriptor's position among the worker's scheme variables.
    index: u32,
    /// The type as the worker's signature has it, over its variables.
    ty: TypeId,
};

/// The most entries a lookup scans in order: a longer list is indexed.
const scan_limit = 8;

/// Finds the row nodes of a list by their types.
const RowNodeIndex = struct {
    row_nodes: []const RowNode,
    /// The first position of each type, and after each position the next one
    /// with its type, or the list's length; empty for a list short enough to
    /// scan.
    heads: collections.DenseMapUnmanaged(TypeId, u32) = .empty,
    next: []u32 = &.{},

    fn init(allocator: Allocator, row_nodes: []const RowNode) Allocator.Error!RowNodeIndex {
        var self: RowNodeIndex = .{ .row_nodes = row_nodes };
        if (row_nodes.len <= scan_limit) return self;
        errdefer self.deinit(allocator);
        self.next = try allocator.alloc(u32, row_nodes.len);
        var position = row_nodes.len;
        while (position > 0) {
            position -= 1;
            const head = try self.heads.getOrPut(allocator, row_nodes[position].ty);
            self.next[position] = if (head.found_existing) head.value_ptr.* else @intCast(row_nodes.len);
            head.value_ptr.* = @intCast(position);
        }
        return self;
    }

    fn deinit(self: *RowNodeIndex, allocator: Allocator) void {
        self.heads.deinit(allocator);
        allocator.free(self.next);
    }

    /// The first position of the row node type `ty`.
    fn first(self: *const RowNodeIndex, ty: TypeId) ?usize {
        if (self.row_nodes.len > scan_limit) return self.heads.get(ty) orelse return null;
        return self.scan(ty, 0);
    }

    /// The next position after `position` with its type.
    fn after(self: *const RowNodeIndex, position: usize) ?usize {
        if (self.row_nodes.len > scan_limit) return if (self.next[position] == self.row_nodes.len) null else self.next[position];
        return self.scan(self.row_nodes[position].ty, position + 1);
    }

    fn scan(self: *const RowNodeIndex, ty: TypeId, from: usize) ?usize {
        for (self.row_nodes[from..], from..) |node, position| {
            if (node.ty == ty) return position;
        }
        return null;
    }
};

/// What an erased-callable allocation a worker receives for reuse holds:
/// a dynamic capture record with its capacity, which a dynamic packing
/// repacks, or the closed capture layout `static`, which a packing of that
/// same layout repacks (design.md "Destination-Passing Results and
/// Allocation Reuse"); or a `for` loop's step slot, which the packing of the
/// result's step closure fills, whatever its capture (design.md "Loop Step
/// Slots").
pub const ReuseKind = union(enum) { none, dynamic, static: layout.Idx, slot };

/// One way a step slot variant's body fills the slot a loop hands it
/// (design.md "Loop Step Slots"): the capacity a loop gives the slot is the
/// largest any of its callee's fills needs.
pub const SlotFill = union(enum) {
    /// A closed capture of this many bytes.
    bytes: u32,
    /// A dynamic capture record whose descriptor is word `word` of the table
    /// reached from the worker's own table through the table words `tables`,
    /// in order.
    desc: struct { tables: []const u32 = &.{}, word: u32 },
    /// Handed on to the slot variant `callee`, called with the table `table`.
    via: struct { callee: WorkerId, table: SlotTable },
};

/// Where the table of a call that hands a step slot on is: none, word `word`
/// of the caller's table, or the static table `static`.
pub const SlotTable = union(enum) { none, word: u32, static: u32 };

/// A step slot a loop hands to the slot variant `callee` called with the
/// table `table`: the `erased_slot` statement `stmt`, whose capacity is
/// filled in once every worker is lowered (`Program.fillStepSlots`).
pub const StepSlotSite = struct { stmt: LIR.CFStmtId, callee: WorkerId, table: SlotTable };

/// One worker: its procedure and the signature callers use.
pub const Worker = struct {
    key: WorkerKey,
    proc: LIR.LirProcSpecId,
    module: ModuleIndex,
    /// The checked scheme variables of the worker's scope, in hidden
    /// descriptor order. A template's sealed variables (design.md
    /// "Sealed Result Rows") are omitted: they seal to the empty row. The
    /// row nodes' positions follow the variables (`row_nodes`).
    scheme_vars: []const checked.CheckedTypeId,
    /// For a template worker: its scheme's kind variables.
    kinds: SchemeKinds = .{},
    /// The records and tag unions of the worker's signature whose rows end in
    /// a row variable or in a quantified uncommitted tail, each with the
    /// scheme position of the hidden descriptor that describes it as a
    /// whole, as the instantiation has it (a nominal type a caller supplied,
    /// or the plain record or tag union): design.md "Methods On Open Rows".
    /// A template worker's positions are the last of `scheme_vars`. A named
    /// row node's checked entry is the record or tag union itself, which the
    /// worker's scope converts to its own type marked with the position
    /// (`Store.tailNode`); any other's is its row variable's, so conversion
    /// never names it. Only descriptors read either.
    ///
    /// A lambda worker's are its creator's, then its own scheme's
    /// (`LocalScheme.row_nodes`), whose positions are the last its own scheme
    /// adds.
    row_nodes: []const RowNode = &.{},
    /// `row_nodes` over the scope's variables alone, none of them bound to a
    /// type its body binds (`list_int`, `own_bound`): the positions a type
    /// converted with every variable generic has them at (`typeAtUse`).
    generic_row_nodes: []const RowNode = &.{},
    /// For a template worker: the position in the template's checked
    /// `scheme_vars`, which a use's substitution is indexed by, of each of
    /// `scheme_vars` before the row nodes, and that checked list's length.
    checked_slots: []const u32 = &.{},
    checked_scheme_count: u32 = 0,
    /// For a template worker lowered at `TemplateBinding.list_int`, and for
    /// every lambda worker whose scope chain such a worker roots: the
    /// position among `scheme_vars` of the list item variable and the
    /// integer type the body binds it to. Its descriptor stays an input,
    /// filled with that type's, so the worker's inputs are the generic
    /// worker's.
    list_int: ?ListIntSlot = null,
    /// For a lambda worker instantiated where it is constructed (a
    /// generalized lambda that is not a local procedure, whose construction
    /// edge is its only instantiation): the types its own scheme variables
    /// take there, in its creator's scope, which its body binds them to. A
    /// row node's position, and each variable a row node's type mentions,
    /// stays the variable it is, so the body reads the record or tag union
    /// through the descriptor of the whole value the construction gives it
    /// (`row_nodes`). Every descriptor stays an input, filled with those
    /// types', so the worker's inputs are the generic worker's.
    own_bound: []const TypeId = &.{},
    /// Evidence parameters that are runtime dictionaries, in hidden
    /// dictionary order (indices into the template's params).
    dictionary_params: []const u32,
    params: []const TypeId,
    ret: TypeId,
    lowered: bool = false,
    /// Whether the worker's body is queued for lowering.
    queued: bool = false,
    /// Another module's object defines the worker: its procedure is a
    /// body-less `linked` symbol here (design.md "Per-Module Output").
    imported: bool = false,
    /// For a root wrapper: the root request it wraps.
    root_request: ?checked.RootRequest = null,
    /// For a static data initializer: the request it serves.
    static_data_request: ?Common.StaticDataRequest = null,
    /// For a lambda worker: the checked captures of its closure expression,
    /// whose values follow it in the capture record before the outer
    /// worker's descriptors.
    captures: []const checked.CheckedCapture = &.{},
    /// For a lambda worker: the stored type of each captured value.
    capture_types: []const TypeId = &.{},
    /// For a lambda worker of a local procedure only direct calls reach
    /// (`NestedProcSite.direct_calls_only`): an ordinary procedure taking
    /// its captured values, then its explicit parameters, then its type
    /// table, never packed as a function value (design.md "Function
    /// Values").
    direct: bool = false,
    /// The dictionaries in scope, by generalized scope, innermost first:
    /// each scope's runtime evidence-parameter indices. A template has its
    /// own scope; a lambda shares its outer worker's scopes; a generalized
    /// local procedure has its own scope inside its outer worker's.
    dict_scopes: []const []const u32 = &.{},
    /// Each of `dict_scopes`' scopes' evidence-parameter records, by
    /// parameter index.
    dict_scope_params: []const []const static_dispatch.EvidenceParamRecord = &.{},
    /// For a generalized local procedure: how many descriptors and
    /// dictionaries of its own scope its argument record carries before its
    /// explicit arguments (they vary per call, unlike its captures).
    own_descs: u32 = 0,
    /// For a structural worker: how many descriptors its dictionary captures,
    /// each standing for a structural type parameter (`types.Store.variable`
    /// by position) rather than a checked scheme variable.
    structural_descs: u32 = 0,
    own_dicts: u32 = 0,
    /// The literal arguments the worker takes after its dictionaries, one
    /// per literal requirement of its own scheme (design.md "Literal Arguments"):
    /// an immortal callable producing the literal's converted value.
    literal_params: u32 = 0,
    /// The literal requirements in scope, by generalized scope, innermost
    /// first, parallel to `dict_scopes`.
    literal_scopes: []const []const checked.LiteralRequirement = &.{},
    /// For a generalized local procedure: how many literal arguments of its
    /// own scope its argument record carries after its own dictionaries.
    own_literals: u32 = 0,
    /// For a lambda worker: where its scope inputs are, fixed when it is
    /// created from its creator's (`Program.inputLayout`).
    lambda_layout: Tables.InputLayout = .{},
    /// For a worker with inputs (`Program.inputCount`), once lowered or
    /// imported: what each word of its type tables is (`tables.zig`).
    needs: ?Tables.Needs = null,
    /// For a step slot variant, once lowered or imported: each way its body
    /// fills the slot (`SlotFill`), in the program's arena.
    slot_fills: std.ArrayList(SlotFill) = .empty,
    /// Whether a walk of slot fills is following this step slot variant's
    /// fills (`Program.flatSlotFills`, `Program.slotBytes`).
    slot_fills_visiting: bool = false,

    /// The bytes of the worker's procedure identity.
    pub fn identityBytes(self: *const Worker, program: *const Program) [32]u8 {
        return program.result.store.getProcSpecImmediate(self.proc).identity.bytes;
    }

    /// The dictionaries a lambda worker captures: every scope's but its own.
    pub fn capturedDictionaryCount(self: *const Worker) u32 {
        var count: u32 = 0;
        for (self.dict_scopes) |scope| count += @intCast(scope.len);
        return count - self.own_dicts;
    }

    /// The literal arguments a lambda worker captures: every scope's but
    /// its own.
    pub fn capturedLiteralCount(self: *const Worker) u32 {
        var count: u32 = 0;
        for (self.literal_scopes) |scope| count += @intCast(scope.len);
        return count - self.own_literals;
    }
};

fn hashWord(hasher: *base.TypeDigestHasher, value: u32) void {
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(u32, &bytes, value, .little);
    hasher.update(&bytes);
}

/// Mix `bytes` into `hasher` after their length, so no two splits of a key
/// into fields hash alike.
fn hashLengthPrefixed(hasher: *base.TypeDigestHasher, bytes: []const u8) void {
    var len: [8]u8 = undefined;
    std.mem.writeInt(u64, &len, bytes.len, .little);
    hasher.update(&len);
    hasher.update(bytes);
}

/// The content identity of the template worker of module `link_name`'s
/// template named `template` (`ImportedModuleView.templateName`,
/// `Program.workerIdentity`), a function of the checked module alone: what
/// names the worker in every object of the link. A definition's worker is
/// named by the definition's name, which an edit elsewhere in the module
/// leaves alone.
pub fn templateWorkerIdentity(link_name: [32]u8, template: checked.TemplateName) LIR.ProcIdentity {
    var hasher = base.TypeDigestHasher.init();
    hasher.update("roc.boxy.worker.v2");
    hasher.update("template");
    hasher.update(&link_name);
    hashTemplateName(&hasher, template);
    return .{ .bytes = hasher.finalResult() };
}

/// The content identity of the integer list worker for `item` of module
/// `link_name`'s template named `template` (`TemplateBinding.list_int`),
/// distinct from its generic worker's and its other item types' and the
/// same in every object of the link.
pub fn listIntTemplateWorkerIdentity(link_name: [32]u8, template: checked.TemplateName, item: ListIntItem) LIR.ProcIdentity {
    var hasher = base.TypeDigestHasher.init();
    hasher.update("roc.boxy.worker.v2");
    hasher.update("template_list_int");
    hasher.update(&link_name);
    hashTemplateName(&hasher, template);
    hasher.update(&.{@backingInt(item)});
    return .{ .bytes = hasher.finalResult() };
}

/// What names the worker at `binding` of the template named `template`
/// within its module, whatever names the module: a stored function's recipe
/// names a template's module by an entry of its module table, which the
/// constant store renames as the reading lowering names modules
/// (`ConstStore.hashGraph`), so the recipe's bytes after that table name
/// no module themselves.
pub fn templateNameDigest(template: checked.TemplateName, binding: TemplateBinding) [32]u8 {
    var hasher = base.TypeDigestHasher.init();
    hasher.update("roc.boxy.template_name.v1");
    hashTemplateName(&hasher, template);
    switch (binding) {
        .generic => hasher.update(&.{0}),
        .list_int => |item| hasher.update(&.{ 1, @backingInt(item) }),
    }
    return hasher.finalResult();
}

fn hashTemplateName(hasher: *base.TypeDigestHasher, template: checked.TemplateName) void {
    hasher.update(&.{@backingInt(std.meta.activeTag(template))});
    switch (template) {
        .definition, .constant => |named| {
            hashLengthPrefixed(hasher, named.text);
            hashWord(hasher, named.shadow);
        },
        .position => |index| hashWord(hasher, index),
    }
}

/// The types a substitution binds variables to, by variable index: every
/// variable below a length, or only some.
pub const Bindings = union(enum) {
    dense: []const TypeId,
    sparse: *const Map,

    pub const Map = collections.DenseMapUnmanaged(u32, TypeId);

    pub fn get(self: Bindings, index: u32) ?TypeId {
        return switch (self) {
            .dense => |bound| if (index < bound.len) bound[index] else null,
            .sparse => |map| map.get(index),
        };
    }
};

/// A scheme variable's related type, absent when no relation fixed it.
pub const Related = collections.OptionalId(TypeId);

/// The kind variables of a scheme (design.md "Field Kinds"): the value type of
/// each variable's field, null for a variable that is no kind, and the kind
/// variables, each after those its value type mentions.
pub const SchemeKinds = struct {
    payloads: collections.OptionalIndexColumn(TypeId).View = .{},
    order: []const u32 = &.{},
};

/// A generalized local procedure's own scheme: its quantified variables and
/// its runtime evidence-parameter indices.
pub const LocalScheme = struct {
    scheme_vars: []const checked.CheckedTypeId,
    /// The scope's named row nodes (`DispatchRefScope.named_row_nodes`).
    named_row_nodes: []const checked.CheckedTypeId = &.{},
    dictionaries: []const u32,
    /// The scope's evidence-parameter records, by parameter index.
    params: []const static_dispatch.EvidenceParamRecord = &.{},
    /// The scope's literal requirements (design.md "Literal Arguments").
    literal_requirements: []const checked.LiteralRequirement = &.{},
    /// Whether each call passes the scheme's descriptors and dictionaries (a
    /// local procedure's), or the function value captures them at its
    /// construction (any other generalized lambda's).
    per_call: bool,

    /// Whether the scope quantifies nothing and takes no hidden argument: no
    /// variable, row node, dictionary, or literal argument. Its procedure is called
    /// and stored like a monomorphic one, though it stays a link of the
    /// evidence chain (`Program.lambdaWorker`).
    pub fn isEmpty(self: *const LocalScheme) bool {
        return self.scheme_vars.len == 0 and self.named_row_nodes.len == 0 and self.dictionaries.len == 0 and self.literal_requirements.len == 0;
    }
};

/// A generalized local scheme as a scope inside the scope of the worker that
/// declares it: what a lambda worker of it adds to its creator's scope
/// (`Program.declaredScheme`).
pub const DeclaredScheme = struct {
    scheme: LocalScheme,
    /// The scheme's scope inside its creator's.
    scope: RowScope,
};

/// A scheme with its row nodes given scheme positions, as a scope inside
/// another worker's (or, for a scheme alias's, inside none).
pub const RowScope = struct {
    /// The positions the scope adds after its creator's: the scheme's
    /// variables, then its row nodes' positions, as a template worker's
    /// `scheme_vars` (`Worker.row_nodes`).
    vars: []const checked.CheckedTypeId,
    /// The scope's own row nodes, over the creator's variables and `vars`,
    /// all generic.
    row_nodes: []const RowNode,
    /// The scheme's kind variables, over the same.
    kinds: SchemeKinds,
    /// The scheme's root type, over the same.
    fn_ty: TypeId,
};

/// Names a checked scheme of a module.
pub const SchemeSource = union(enum) {
    template: checked_names.CheckedProcedureTemplateId,
    scope: checked.DispatchScopeId,
};

/// A checked record or tag union that is a row node of a scheme: the node's
/// place in the list of the scheme's row nodes, and its scheme position
/// (`RowNode.index`).
pub const CheckedRowNode = struct { ty: checked.CheckedTypeId, node: u32, index: u32 };

/// A checked scheme as a literal chain's frame instantiates it: its scope,
/// declared in no other, its requirements, and the checked types that are its
/// row nodes.
pub const FrameScheme = struct { scope: RowScope, params: []const static_dispatch.EvidenceParamRecord, checked_nodes: []const CheckedRowNode };

const FrameSchemeKey = struct { module: ModuleIndex, source: SchemeSource };

/// Names the scope a lambda's scheme is declared in and its dispatch scope.
const DeclaredSchemeKey = struct { creator: WorkerId, scope: checked.DispatchScopeId };

/// A nominal's method override, as its descriptor's `Methods` record holds
/// it.
pub const NominalOverride = union(enum) {
    /// A procedure's dictionary entry, its scheme taking `bound` and its
    /// requirements `dicts`; `target` is the procedure's own worker, whose
    /// literal requirements the entry's literal arguments are derived for. A
    /// `to_inspect` that takes dictionaries or literal arguments is called by
    /// its `WorkerKey.inspect_use`, which is then both `entry` and `target`.
    procedure: struct { entry: WorkerId, target: WorkerId, bound: []const TypeId, dicts: []const DictRequirement },
    /// A method declared in a function body that checking left a local
    /// procedure of the body (it names the body's type variables): its
    /// function value, at the method's interface `interface`, which only a
    /// body the declaring body encloses can build.
    local: struct { module: ModuleIndex, binding: checked.LocalProcedureBinding, interface: TypeId },
};

/// A callable-eval binding of module `module`: a function-valued top-level
/// binding whose compile-time root evaluates its callable.
pub const CallableEvalBinding = struct { module: ModuleIndex, template: checked.CallableEvalTemplateId };

/// Inspection's use of the `to_inspect` method that entry `entry` of module
/// `module`'s method registry holds (`MethodRegistry.inspectOverrideAt`).
pub const InspectUse = struct { module: ModuleIndex, entry: u32 };

/// A dispatch requirement resolved from its dispatcher's type: the method
/// named `method` (of module `module`'s names) on `dispatcher`, at the
/// interface `callable`, with the structural derivation checking permits
/// where the dispatcher registers no method.
pub const DictRequirement = struct {
    module: ModuleIndex,
    method: @FieldType(static_dispatch.EvidenceParamRecord, "method"),
    structural: ?static_dispatch.StructuralKind,
    dispatcher: TypeId,
    callable: TypeId,
};

/// What resolves a `DictRequirement`.
pub const RequirementResolution = union(enum) {
    /// The method a template implements; its own requirements remain.
    target: WorkerId,
    /// A structural method over a type's descriptor, which honors the
    /// type's own overrides.
    structural: struct { method: StructuralMethod, over: TypeId },
    /// A dictionary that crashes as the dispatch would.
    crash: CrashDictionary,
    /// The dictionary a body's scope holds for scope variable `index`.
    scope_variable: u32,
    /// A method bound to a computed callable: its binding's entry wrapper,
    /// whose own requirements remain, and the erased entry calling the
    /// wrapper's value (`WorkerKey.callable_eval_entry`).
    callable_eval: struct { wrapper: WorkerId, entry: WorkerId },
    /// A method only the evidence of the dispatch it serves supplies: a
    /// derived codec or map, whose plan checking records there, or a method a
    /// local procedure implements, which its declaring body instantiates.
    evidence_only,
};

/// A method target instantiated at a requirement's callable: the types its
/// scheme takes and the requirements of its dictionaries.
pub const TargetInstance = struct { bound: []const TypeId, requirements: []const DictRequirement };

/// One entry of a dictionary's requirement graph (`Program.dictionaryGraph`).
pub const DictionaryNode = struct {
    /// The requirement this entry resolves; null for a graph's root target.
    requirement: ?DictRequirement,
    kind: Kind,

    pub const Kind = union(enum) {
        /// A requirement no method target resolves.
        resolved: RequirementResolution,
        target: Target,
        /// A requirement resolving to the target instance at this earlier
        /// node. When that target is still open where this entry is reached,
        /// the dictionaries capture one another
        /// (`DictionaryGraph.completion_order`).
        shared: u32,
    };

    pub const Target = struct {
        target: WorkerId,
        /// The dictionary's code: the target's method entry when null.
        entry: ?WorkerId = null,
        instance: TargetInstance,
        /// The node of each of `instance.requirements`.
        children: []const u32,
        /// Whether this target's own requirements lead back to it.
        recursive: bool = false,
    };
};

/// The requirement graph of a dictionary (`Program.dictionaryGraph`).
pub const DictionaryGraph = struct {
    /// Every entry, each after the target that requires it. The root is first.
    nodes: []const DictionaryNode,
    /// The position of every entry, each target after the entries of its own
    /// requirements. An entry that shares a target appears after that target
    /// unless the target requires the entry, directly or not.
    completion_order: []const u32,
};

/// Where a dictionary's requirement graph starts.
pub const DictionaryRoot = union(enum) {
    requirement: DictRequirement,
    target: struct { target: WorkerId, instance: TargetInstance },
};

/// The overrides of a nominal type, in `Methods` order.
pub const NominalOverrides = [3]?NominalOverride;

/// A field a record construction omits.
pub const OmittedField = struct { module: ModuleIndex, expr: ExprId, name: types.NameId };

/// The default a construction's omitted field materializes, and the
/// omission's index in its module's `record_omitted_defaults`, which names
/// the omission's literal edge (`checked.LiteralEdge.omission`).
pub const OmittedDefault = struct { default: checked.CheckedFieldDefault, omission: u32 };

/// A checked expression by its module in this lowering.
pub const ExprKey = struct { module: ModuleIndex, expr: ExprId };

/// A pattern binder by its module in this lowering.
pub const BinderKey = struct { module: ModuleIndex, binder: BinderId };

/// A procedure template by its module in this lowering.
pub const TemplateKey = struct { module: ModuleIndex, template: checked_names.CheckedProcedureTemplateId };

/// A hosted procedure's external symbol and its slot in the host's dispatch
/// table, or null when the platform's hosted section omits it.
pub const HostedEntry = struct { symbol: []const u8, dispatch_index: ?u32 };

/// A worker and a type of its scope, keying `Program.row_node_reads`.
const RowNodeRead = struct { worker: WorkerId, ty: TypeId };

/// The conversion of each checked type of `module` asked about under the
/// worker scope environment whose positions are `env`. A scope environment
/// never changes once built (`Program.scopeEnv`), so neither do its
/// conversions; this answers them without the converter's own memo probes.
/// One map serves every body in turn, cleared when the environment changes,
/// so a body pays only for the entries it adds.
pub const ScopeConversions = struct {
    types: types.CheckedTypeMap(TypeId) = .empty,
    env: ?*const types.VarPositions = null,
    module: ModuleIndex = undefined,
};

/// One `.boxy` lowering: its workers, types, layouts, and output.
pub const Program = struct {
    pub const StoredValueKey = struct { module: ModuleIndex, node: checked.ConstNodeId, ty: TypeId };
    allocator: Allocator,
    input: Input,
    modules: types.Modules,
    /// Checked error proofs, owned only until this lowering returns.
    error_types: ?*types.ErrorTypes = null,
    store: types.Store,
    layouts: Layouts,
    result: LirProgram.Result,
    static_descs: StaticDescs,
    workers: std.ArrayList(Worker) = .empty,
    worker_ids: std.AutoHashMapUnmanaged(WorkerKey, WorkerId) = .empty,
    /// Different roots can store the same value at the same type. In a
    /// module unit those restores name one procedure, not one per root.
    restores_by_identity: std.AutoHashMapUnmanaged(LIR.ProcIdentity, WorkerId) = .empty,
    worklist: std.ArrayList(WorkerId) = .empty,
    /// The step slots loops hand to slot variants, whose capacities are
    /// filled in once every worker is lowered (`fillStepSlots`).
    step_slots: std.ArrayList(StepSlotSite) = .empty,
    /// The table holding or inheriting the scope inputs of each static
    /// table asked about (`scopeOwnerTable`).
    scope_owner_tables: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    /// The type environment each worker's body converts its types in, one
    /// per scope: a lambda whose scope adds no variable shares its
    /// creator's (`scopeEnv`). By worker; null where not yet asked for.
    scope_envs: std.ArrayList(?*const types.Env) = .empty,
    /// Each type's content digest (`typeContent`), once computed.
    type_contents: collections.DenseMapUnmanaged(TypeId, [32]u8) = .empty,
    /// `rowNodesAsVariables` of each worker with row nodes and type asked
    /// about. A worker's row nodes and scope never change once it exists,
    /// and interned nodes are immutable, so the rewrite of a type is the
    /// same every time.
    row_node_reads: std.AutoHashMapUnmanaged(RowNodeRead, TypeId) = .empty,
    /// `declaredScheme` of each scheme asked about.
    declared_schemes: std.AutoHashMapUnmanaged(DeclaredSchemeKey, *const DeclaredScheme) = .empty,
    /// `frameScheme` of each scheme asked about, and `workerRowNodes` of each
    /// worker.
    frame_schemes: std.AutoHashMapUnmanaged(FrameSchemeKey, *const FrameScheme) = .empty,
    worker_row_nodes: collections.DenseMapUnmanaged(WorkerId, []const CheckedRowNode) = .empty,
    /// The row nodes of each worker a type has been read in
    /// (`rowNodesAsVariables`), by type.
    row_node_indexes: collections.DenseMapUnmanaged(WorkerId, RowNodeIndex) = .empty,
    /// `convertIn`'s conversions under one worker scope environment.
    scope_conversions: ScopeConversions = .{},
    /// The Builtin module, found on first use (`builtinModule`).
    builtin_module: ?ModuleIndex = null,
    /// The templates the Builtin module registers as methods of `List`,
    /// collected on first use (`isListMethod`).
    list_methods: ?std.AutoHashMapUnmanaged(TemplateKey, void) = null,
    /// `listItemSlot` of each template asked about.
    list_item_slots: std.AutoHashMapUnmanaged(TemplateKey, ?u32) = .empty,
    /// The program-local source file of each module, by module index.
    source_files: []u32 = &.{},
    lowering_module_ids: []LIR.LoweringModuleId = &.{},
    /// The constant store plans and stored types of the compile-time roots
    /// this lowering evaluates (`ConstSchema`).
    const_schema: ConstSchema = .{},
    /// The app type each platform requirement identity variable takes
    /// (`types.Converter.platform_identities`).
    platform_identities: std.AutoHashMapUnmanaged(types.Converter.IdentityKey, TypeId) = .empty,
    /// The compile-time value slot a compile-time program reads a root it
    /// evaluates later from (`rootValueSlot`), by root.
    root_value_slots: std.AutoHashMapUnmanaged(RootSlotKey, LIR.StaticDataId) = .empty,
    stored_value_slots: std.AutoHashMapUnmanaged(StoredValueKey, LIR.StaticDataId) = .empty,
    /// The static data slot each value-form expression a body keeps reads
    /// (`inlineLiteralSlot`), by the expression's initializer worker.
    inline_literal_slots: collections.DenseMapUnmanaged(WorkerId, LIR.StaticDataId) = .empty,
    /// The compile-time roots this program evaluates (`Input.roots`), by
    /// module and root (`evaluatesRoot`), each with its request's checked
    /// type (`rootValueType`).
    requested_roots: std.AutoHashMapUnmanaged(RootSlotKey, checked.CheckedTypeId) = .empty,
    /// Every module's `constant_instance` roots, by the constant and the
    /// closed type each is the constant's value at (`constantInstance`),
    /// built at the first lookup.
    constant_instances: ?std.AutoHashMapUnmanaged(ConstantInstanceKey, RootSlotKey) = null,
    /// The Builtin `Hasher` type, once asked for (`defaultHasher`).
    default_hasher: ?TypeId = null,
    /// Each module's callable-eval templates, by their binding pattern.
    callable_eval_by_pattern: std.AutoHashMapUnmanaged(struct { module: ModuleIndex, pattern: PatternId }, checked.CallableEvalTemplateId) = .empty,
    /// Each module's entry wrappers, by the compile-time root they wrap.
    wrapper_by_root: std.AutoHashMapUnmanaged(struct { module: ModuleIndex, root: checked.ComptimeRootId }, checked_names.ProcedureTemplateRef) = .empty,
    /// Each module's exported procedure bindings, by their definition.
    exported_bindings: std.AutoHashMapUnmanaged(ExportedBindingKey, *const checked.ImportedProcedureBindingView) = .empty,
    observe_expects: bool,
    list_in_place_map: bool,
    arena: std.heap.ArenaAllocator,
    /// The host binding of each hosted procedure template.
    hosted: std.AutoHashMapUnmanaged(TemplateKey, HostedEntry) = .empty,
    /// Body metadata is indexed only when a consumer asks about that module.
    /// Imported code called only by symbol needs no local body lookup tables.
    body_indexed: []bool = &.{},
    /// Types explicitly named by emitted compile-time descriptor notes.
    /// The generalized-local scope a lambda or closure expression owns.
    local_scopes: std.AutoHashMapUnmanaged(ExprKey, checked.DispatchScopeId) = .empty,
    /// The lambda and closure expressions local procedures bind.
    local_procs: std.AutoHashMapUnmanaged(ExprKey, void) = .empty,
    /// Each local procedure by the binder that binds it.
    local_proc_bindings: std.AutoHashMapUnmanaged(BinderKey, checked.LocalProcedureBinding) = .empty,
    /// Method declarations are immutable callables, unlike ordinary closures.
    local_method_bindings: std.AutoHashMapUnmanaged(ExprKey, checked.LocalProcedureBinding) = .empty,
    /// `nominalOverrides` of each nominal type asked about.
    nominal_overrides: collections.DenseMapUnmanaged(TypeId, NominalOverrides) = .empty,
    /// `composedInBody` of each type asked about.
    composed_in_body: collections.DenseMapUnmanaged(TypeId, bool) = .empty,
    /// The pairs of types whose components a walk over two types in step
    /// paired, counted in tests.
    test_type_pairs: if (@import("builtin").is_test) usize else void = if (@import("builtin").is_test) 0 else {},
    /// The nested procedure site of each lambda and closure expression.
    sites_by_expr: std.AutoHashMapUnmanaged(ExprKey, u32) = .empty,
    /// The first nested procedure site each default expression owns: a
    /// default's sites are scanned together, after every template's.
    default_first_sites: std.AutoHashMapUnmanaged(ExprKey, u32) = .empty,
    /// The default a record construction that omits a field materializes.
    omitted_defaults: std.AutoHashMapUnmanaged(OmittedField, OmittedDefault) = .empty,
    /// The generated codec families and their workers.
    codec: Codec.State = .{},
    /// The work of `rewriteTypeWithRowNodes`, kept with its capacity for the
    /// next rewrite; empty between rewrites.
    rewrite_scratch: RewriteScratch = .{},

    const RewriteScratch = struct {
        const Frame = struct { ty: TypeId, expanded: bool };

        done: collections.DenseMapUnmanaged(TypeId, TypeId) = .empty,
        stack: std.ArrayList(Frame) = .empty,
        /// The converted children of the node being rebuilt.
        ids: std.ArrayList(TypeId) = .empty,
        fields: std.ArrayList(types.Field) = .empty,
        tags: std.ArrayList(types.TagInput) = .empty,

        fn clear(self: *RewriteScratch) void {
            self.done.clearRetainingCapacity();
            self.stack.clearRetainingCapacity();
            self.ids.clearRetainingCapacity();
            self.fields.clearRetainingCapacity();
            self.tags.clearRetainingCapacity();
        }

        fn deinit(self: *RewriteScratch, allocator: Allocator) void {
            self.done.deinit(allocator);
            self.stack.deinit(allocator);
            self.ids.deinit(allocator);
            self.fields.deinit(allocator);
            self.tags.deinit(allocator);
        }
    };

    /// Index the checked producer's exact scope, capture, local-procedure and
    /// omitted-default records once when their module is demanded. A missing
    /// lookup means the producer has no such record, never an unbuilt index.
    fn indexBodyMetadata(self: *Program, module_index: ModuleIndex) Allocator.Error!void {
        const module_slot = @backingInt(module_index);
        if (self.body_indexed[module_slot]) return;
        const program = self;
        const allocator = self.allocator;
        const view = self.module(module_index);
        const bodies = view.bodies();
        try bodies.demandIndex();
        for (view.view.checked_procedure_templates.dispatch_scopes.items(), 0..) |scope, index| {
            const id: checked.DispatchScopeId = @fromBackingInt(@intCast(index));
            try program.local_scopes.put(allocator, .{ .module = view.index, .expr = scope.checked_expr }, id);
            switch (bodies.exprDataKind(scope.checked_expr)) {
                .closure => try program.local_scopes.put(allocator, .{ .module = view.index, .expr = bodies.exprDataOf(scope.checked_expr, .closure).lambda }, id),
                .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
            }
        }
        for (view.view.nested_proc_sites.sites.items(), 0..) |site, site_index| {
            switch (site.owner) {
                .default_root => |default_expr| {
                    const first = try program.default_first_sites.getOrPut(allocator, .{ .module = view.index, .expr = default_expr });
                    if (!first.found_existing) first.value_ptr.* = @intCast(site_index);
                },
                .template => {},
            }
            const site_expr = site.checked_expr.get() orelse continue;
            try program.sites_by_expr.put(allocator, .{ .module = view.index, .expr = site_expr }, @intCast(site_index));
            // A closure's site is also its lambda's, which names its worker.
            const site_data = view.bodies().exprData(site_expr);
            if (site_data == .closure) try program.sites_by_expr.put(allocator, .{ .module = view.index, .expr = site_data.closure.lambda }, @intCast(site_index));
        }
        for (bodies.recordOmittedDefaults(), 0..) |source_omitted, omission| {
            const omitted = bodies.recordOmittedDefault(source_omitted);
            const name = try program.store.internName(view.nameStore().recordFieldLabelText(omitted.field_name));
            try program.omitted_defaults.put(allocator, .{ .module = view.index, .expr = omitted.expr, .name = name }, .{ .default = omitted.default, .omission = @intCast(omission) });
        }
        // A method of a type declared in a function body is a local
        // procedure its dispatches call, each at its own instantiation.
        for (view.view.method_registry.entries.items()) |entry| {
            const target = entry.target orelse continue;
            switch (target.kind) {
                .local_proc => |local| {
                    try program.local_procs.put(allocator, .{ .module = view.index, .expr = local.expr }, {});
                    try program.local_proc_bindings.put(allocator, .{ .module = view.index, .binder = local.binder }, .{ .binder = local.binder, .expr = local.expr, .dispatch_scope = local.dispatch_scope });
                    const binding: checked.LocalProcedureBinding = .{ .binder = local.binder, .expr = local.expr, .dispatch_scope = local.dispatch_scope };
                    try program.local_method_bindings.put(allocator, .{ .module = view.index, .expr = local.expr }, binding);
                    switch (bodies.exprDataKind(local.expr)) {
                        .closure => {
                            const closure = bodies.exprDataOf(local.expr, .closure);
                            try program.local_procs.put(allocator, .{ .module = view.index, .expr = closure.lambda }, {});
                            try program.local_method_bindings.put(allocator, .{ .module = view.index, .expr = closure.lambda }, binding);
                        },
                        .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
                    }
                },
                .procedure, .structural, .callable_binding => {},
            }
        }
        // A local procedure's uses all reach it through its binding, so its
        // own scheme's arguments are passed per call.
        var resolved_refs_2 = view.view.resolved_value_refs.iterator();
        while (resolved_refs_2.next()) |record| {
            const local = switch (record.ref) {
                .local_proc => |local| local,
                .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .top_level_proc, .imported_proc, .hosted_proc, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc, .promoted_top_level_proc => continue,
            };
            try program.local_procs.put(allocator, .{ .module = view.index, .expr = local.expr }, {});
            try program.local_proc_bindings.put(allocator, .{ .module = view.index, .binder = local.binder }, local);
            switch (bodies.exprDataKind(local.expr)) {
                .closure => try program.local_procs.put(allocator, .{ .module = view.index, .expr = bodies.exprDataOf(local.expr, .closure).lambda }, {}),
                .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
            }
        }
        self.body_indexed[module_slot] = true;
        base.dev_diagnostics.countTestWork(.boxy_body_index_prepared_modules, 1);
        base.dev_diagnostics.countTestWork(.boxy_body_index_rows, view.view.checked_procedure_templates.dispatch_scopes.items().len +
            view.view.nested_proc_sites.sites.items().len + bodies.recordOmittedDefaults().len +
            view.view.method_registry.entries.items().len + view.view.resolved_value_refs.len());
    }

    pub fn localScope(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!?checked.DispatchScopeId {
        try self.indexBodyMetadata(module_index);
        return self.local_scopes.get(.{ .module = module_index, .expr = expr });
    }

    /// The generalized local whose body holds nested procedure site `site`
    /// of `view`, or none where the site stands in no generalized local but
    /// the one it owns.
    pub fn enclosingLocal(self: *Program, view: *const types.ModuleView, site: checked.NestedProcSite) Allocator.Error!collections.OptionalId(checked.DispatchScopeId) {
        const scope_id = switch (site.lexical_scope) {
            .root => return .none,
            .generalized => |scope_id| scope_id,
        };
        const expr = site.checked_expr.get() orelse return .some(scope_id);
        if (try self.localScope(view.index, expr) != scope_id) return .some(scope_id);
        return view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)].parent;
    }

    pub fn localProcBinding(self: *Program, module_index: ModuleIndex, binder: BinderId) Allocator.Error!?checked.LocalProcedureBinding {
        try self.indexBodyMetadata(module_index);
        return self.local_proc_bindings.get(.{ .module = module_index, .binder = binder });
    }

    pub fn localMethodBinding(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!?checked.LocalProcedureBinding {
        try self.indexBodyMetadata(module_index);
        return self.local_method_bindings.get(.{ .module = module_index, .expr = expr });
    }

    pub fn nestedProcSite(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!?u32 {
        try self.indexBodyMetadata(module_index);
        return self.sites_by_expr.get(.{ .module = module_index, .expr = expr });
    }

    pub fn isLocalProc(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!bool {
        try self.indexBodyMetadata(module_index);
        return self.local_procs.contains(.{ .module = module_index, .expr = expr });
    }

    /// Whether the lambda or closure expression `expr` of `module_index` is
    /// a local procedure only direct calls reach, as checking recorded at
    /// its nested procedure site (`NestedProcSite.direct_calls_only`).
    pub fn directCallsOnly(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!bool {
        const site_index = (try self.nestedProcSite(module_index, expr)) orelse
            invariant("a lambda or closure has no nested procedure site");
        return self.module(module_index).view.nested_proc_sites.sites.items()[site_index].direct_calls_only;
    }

    pub fn omittedDefault(self: *Program, key: OmittedField) Allocator.Error!?OmittedDefault {
        try self.indexBodyMetadata(key.module);
        return self.omitted_defaults.get(key);
    }

    pub fn converter(self: *Program) types.Converter {
        return .{ .store = &self.store, .modules = &self.modules, .platform_identities = &self.platform_identities };
    }

    /// Whether this lowering emits the workers of module `index`: every
    /// module of a program, and for a module unit, the unit's module and,
    /// for the root unit, each module with platform requirements, whose
    /// workers are lowered at the app's types (design.md "Per-Module
    /// Output").
    pub fn ownsModule(self: *const Program, index: ModuleIndex) bool {
        const unit = switch (self.input.unit) {
            .program => return true,
            .module => |unit| unit,
        };
        if (index == self.modules.views.items[0].index) return true;
        return unit.root and self.module(index).view.platform_type_inputs.requirements.items().len != 0;
    }

    /// The content identity of a module's worker (design.md "Caching Under
    /// `.boxy`"): a digest of the declaring module's link name
    /// (`types.Modules.linkName`) and what names the worker within its
    /// module, the same in every lowering, so one object's reference to
    /// another's worker names it by symbol. A template is named by its
    /// definition's name (`ImportedModuleView.templateName`), a lambda by
    /// its outer worker and its place among its owner's nested procedure
    /// sites, a default by its place among its module's defaults: an edit
    /// elsewhere in the module leaves each alone.
    pub fn workerIdentity(self: *Program, key: WorkerKey) Allocator.Error!LIR.ProcIdentity {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.boxy.worker.v2");
        switch (key) {
            .template => |template| {
                const identity = self.templateIdentity(template.module, template.template, template.binding);
                if (template.reuse == .none) return identity;
                hasher.update("template");
                hasher.update(&identity.bytes);
                try self.hashReuseKind(&hasher, template.reuse);
            },
            .lambda => |lambda| {
                const site = try self.lambdaSite(lambda.module, lambda.expr);
                const outer = self.worker(lambda.outer);
                hasher.update("lambda");
                hasher.update(&outer.identityBytes(self));
                // The site's owner is most often the outer worker's own
                // template, which the outer worker's identity already
                // names; any other owner is named by its identity.
                const own_template = switch (outer.key) {
                    .template => |outer_key| switch (site.owner) {
                        .template => |owner| owner.module == outer_key.module and owner.template == outer_key.template,
                        .default => false,
                    },
                    .lambda, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => false,
                };
                if (own_template) {
                    hasher.update(&[_]u8{0});
                } else {
                    hasher.update(&[_]u8{1});
                    hasher.update(&(try self.siteOwnerIdentity(site.owner)).bytes);
                }
                hashWord(&hasher, site.ordinal);
                hasher.update(&[_]u8{@intFromBool(lambda.captured_scheme)});
                try self.hashReuseKind(&hasher, lambda.reuse);
            },
            .method_entry => |target| {
                hasher.update("method_entry");
                hasher.update(&self.worker(target).identityBytes(self));
            },
            .default => |default| return self.defaultIdentity(default.module, self.defaultOrdinal(default.module, default.expr)),
            .inspect_use => |use| {
                hasher.update("inspect_use");
                hasher.update(&self.modules.linkName(use.module));
                hashWord(&hasher, use.entry);
            },
            .adapter, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry => invariant("a worker no module's object exports has no content identity"),
        }
        return .{ .bytes = hasher.finalResult() };
    }

    /// Name a reuse variant by its kind; a closed capture layout by its
    /// content digest, which every lowering of the layout shares.
    fn hashReuseKind(self: *Program, hasher: anytype, reuse: ReuseKind) Allocator.Error!void {
        switch (reuse) {
            .none => {},
            .dynamic => hasher.update("reuse.dynamic"),
            .slot => hasher.update("reuse.slot"),
            .static => |static| {
                hasher.update("reuse.static");
                hasher.update(&(try self.layouts.layouts.contentDigest(static)));
            },
        }
    }

    /// The identity of module `module_index`'s template worker for
    /// `template` at `binding`.
    pub fn templateIdentity(self: *const Program, module_index: ModuleIndex, template: checked_names.CheckedProcedureTemplateId, binding: TemplateBinding) LIR.ProcIdentity {
        const name = self.module(module_index).view.templateName(template);
        return switch (binding) {
            .generic => templateWorkerIdentity(self.modules.linkName(module_index), name),
            .list_int => |item| listIntTemplateWorkerIdentity(self.modules.linkName(module_index), name, item),
        };
    }

    /// What names module `module_index`'s template worker for `template` at
    /// `binding` within the module (`templateNameDigest`).
    pub fn templateNameWithin(self: *const Program, module_index: ModuleIndex, template: checked_names.CheckedProcedureTemplateId, binding: TemplateBinding) [32]u8 {
        return templateNameDigest(self.module(module_index).view.templateName(template), binding);
    }

    /// The identity of the worker of module `module_index`'s default at
    /// `ordinal` among its defaults.
    fn defaultIdentity(self: *const Program, module_index: ModuleIndex, ordinal: u32) LIR.ProcIdentity {
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.boxy.worker.v2");
        hasher.update("default");
        hasher.update(&self.modules.linkName(module_index));
        hashWord(&hasher, ordinal);
        return .{ .bytes = hasher.finalResult() };
    }

    /// The position of default expression `expr` among its module's, which
    /// an edit elsewhere in the module leaves alone.
    pub fn defaultOrdinal(self: *const Program, module_index: ModuleIndex, expr: ExprId) u32 {
        const defaults = self.module(module_index).bodies().defaultExprs();
        const found = std.sort.binarySearch(u32, defaults, @as(u32, @backingInt(expr)), struct {
            fn order(target: u32, item: u32) std.math.Order {
                return std.math.order(target, item);
            }
        }.order) orelse invariant("a default worker's expression is no default expression of its module");
        return @intCast(found);
    }

    /// The default expression at `ordinal` among module `module_index`'s.
    pub fn defaultAt(self: *const Program, module_index: ModuleIndex, ordinal: u32) Allocator.Error!ExprId {
        const bodies = self.module(module_index).bodies();
        try bodies.demandIndex();
        const defaults = bodies.defaultExprs();
        if (ordinal >= defaults.len) invariant("a default ordinal is past its module's defaults");
        return @fromBackingInt(defaults[ordinal]);
    }

    /// What owns a nested procedure site: a template's body or a default
    /// expression (`checked.NestedProcSiteOwner`).
    pub const SiteOwner = union(enum) {
        template: struct { module: ModuleIndex, template: checked_names.CheckedProcedureTemplateId },
        default: struct { module: ModuleIndex, expr: ExprId },
    };

    /// A lambda's nested procedure site, named by its owner and its place
    /// among the owner's sites, which only an edit of the owner's own body
    /// changes.
    pub const LambdaSite = struct { owner: SiteOwner, ordinal: u32 };

    /// The site of the lambda or closure expression `expr` of module
    /// `module_index` (`nestedProcSite`).
    pub fn lambdaSite(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!LambdaSite {
        const site_index = (try self.nestedProcSite(module_index, expr)) orelse
            invariant("a lambda worker's expression has no nested procedure site");
        const view = self.module(module_index);
        const site = view.view.nested_proc_sites.sites.items()[site_index];
        switch (site.owner) {
            .template => |ref| {
                const owner_view = self.moduleByKey(.{ .bytes = ref.artifact.bytes });
                std.debug.assert(owner_view.index == module_index);
                const range = owner_view.view.checked_procedure_templates.get(ref.template).nested_proc_sites;
                const first = @backingInt(owner_view.view.nested_proc_sites.template_refs.items()[range.start]);
                const ordinal = site_index - first;
                // A template's sites are scanned together, so they are
                // consecutive and listed in order.
                std.debug.assert(ordinal < range.len and @backingInt(owner_view.view.nested_proc_sites.template_refs.items()[range.start + ordinal]) == site_index);
                return .{ .owner = .{ .template = .{ .module = owner_view.index, .template = ref.template } }, .ordinal = ordinal };
            },
            .default_root => |default_expr| {
                const first = self.default_first_sites.get(.{ .module = module_index, .expr = default_expr }) orelse
                    invariant("a default-root site's default has no first site");
                return .{ .owner = .{ .default = .{ .module = module_index, .expr = default_expr } }, .ordinal = site_index - first };
            },
        }
    }

    /// The lambda expression of the site at `ordinal` among `owner`'s.
    pub fn lambdaAt(self: *Program, owner: SiteOwner, ordinal: u32) Allocator.Error!ExprId {
        const module_index, const site_index = switch (owner) {
            .template => |template| blk: {
                try self.indexBodyMetadata(template.module);
                const view = self.module(template.module);
                const range = view.view.checked_procedure_templates.get(template.template).nested_proc_sites;
                if (ordinal >= range.len) invariant("a lambda's site ordinal is past its template's sites");
                break :blk .{ template.module, @backingInt(view.view.nested_proc_sites.template_refs.items()[range.start + ordinal]) };
            },
            .default => |default| blk: {
                try self.indexBodyMetadata(default.module);
                const first = self.default_first_sites.get(.{ .module = default.module, .expr = default.expr }) orelse
                    invariant("a default's lambda names a default with no sites");
                break :blk .{ default.module, first + ordinal };
            },
        };
        const view = self.module(module_index);
        const site = view.view.nested_proc_sites.sites.items()[site_index];
        const site_expr = site.checked_expr.get() orelse invariant("a lambda's site has no checked expression");
        return switch (view.bodies().exprDataKind(site_expr)) {
            .closure => view.bodies().exprDataOf(site_expr, .closure).lambda,
            .lambda => site_expr,
            .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => invariant("a lambda's site is not a lambda or closure"),
        };
    }

    /// The identity of what owns a site: its template's generic worker or
    /// its default's worker.
    fn siteOwnerIdentity(self: *Program, owner: SiteOwner) Allocator.Error!LIR.ProcIdentity {
        return switch (owner) {
            .template => |template| self.templateIdentity(template.module, template.template, .generic),
            .default => |default| self.defaultIdentity(default.module, self.defaultOrdinal(default.module, default.expr)),
        };
    }

    /// Whether workers of `key`'s kind are the workers a module's object
    /// defines for other objects, named by content identity.
    pub fn exportableKind(key: WorkerKey) bool {
        return switch (key) {
            .template, .lambda, .method_entry, .default, .inspect_use => true,
            .adapter, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry => false,
        };
    }

    /// The identity of a procedure that exists only within this lowering,
    /// whichever kind of worker it is. `raw` numbers it within this lowering
    /// alone, and a module unit's pieces meet other units' in one program,
    /// where one identity is one procedure, so a unit's numbers are named
    /// under the unit's link name.
    pub fn programLocalIdentity(self: *const Program, role: []const u8, raw: u64) LIR.ProcIdentity {
        const local = LIR.ProcIdentity.programLocal(role, raw);
        if (self.moduleUnit() == null) return local;
        return local.derived("boxy.unit", &self.modules.linkName(self.modules.views.items[0].index));
    }

    /// The identity of `key`'s worker, of a kind the lowering that reaches it
    /// defines rather than a module's object (an adapter, a structural
    /// method or map, a crash dictionary, a literal thunk, a codec piece,
    /// a computed-callable entry, or a row conversion). In a module unit it
    /// is a digest of what the worker's code is a function of: its role, its
    /// types by content, the
    /// workers it calls by identity, and, for a kind a program has one of
    /// per module, its module by link name. Every unit lowering the same
    /// worker therefore defines one procedure, which a link keeps once. In a
    /// program it is local to the program, as `raw` names it there.
    /// `signature` is the worker's parameter and result types where its key
    /// does not determine them (a codec piece's), and empty otherwise.
    pub fn generatedWorkerIdentity(self: *Program, key: WorkerKey, module_index: ModuleIndex, raw: u64, signature: []const TypeId) Allocator.Error!LIR.ProcIdentity {
        const role: []const u8 = switch (key) {
            .adapter => "boxy.adapter",
            .structural => "boxy.structural",
            .structural_map => "boxy.structural_map",
            .crash_dictionary => "boxy.crash_dictionary",
            .literal_thunk => "boxy.literal_thunk",
            .codec => "boxy.codec",
            .convert => "boxy.convert",
            .callable_eval_entry => "boxy.callable_eval_entry",
            .root_restore => "boxy.root_restore",
            .template, .lambda, .default, .method_entry, .inspect_use, .root, .static_data, .inline_literal, .root_slot => invariant("a worker a module's object defines has no generated identity"),
        };
        if (self.moduleUnit() == null) return LIR.ProcIdentity.programLocal(role, raw);
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.boxy.generated_worker.v1");
        hashLengthPrefixed(&hasher, role);
        switch (key) {
            .adapter => |adapter| {
                hasher.update(&self.worker(adapter.outer).identityBytes(self));
                hasher.update(&try self.typeContent(adapter.from));
                hasher.update(&try self.typeContent(adapter.to));
            },
            .structural => |method| hasher.update(&[_]u8{@backingInt(method)}),
            .structural_map => |map| {
                hashLengthPrefixed(&hasher, self.store.nameText(map.name));
                hashWord(&hasher, map.payload_index);
                hashWord(&hasher, map.arity);
                hasher.update(&[_]u8{@intFromBool(map.effectful)});
            },
            .crash_dictionary => |kind| hasher.update(&[_]u8{@backingInt(kind)}),
            .literal_thunk => |thunk| {
                hasher.update(&self.worker(thunk.target).identityBytes(self));
                hasher.update(&try self.typeContent(thunk.bound));
                hashWord(&hasher, thunk.literal_requirement);
            },
            .codec => |index| {
                // A piece belongs to its module's codec family.
                hasher.update(&self.modules.linkName(module_index));
                try Codec.hashPieceContent(self, &hasher, index);
            },
            .convert => |convert| {
                hasher.update(&self.modules.linkName(convert.module));
                hasher.update(&try self.typeContent(convert.from));
                hasher.update(&try self.typeContent(convert.to));
            },
            .callable_eval_entry => |binding| {
                // The binding determines the monomorphic signature and the
                // stored value restored by this capture-free entry.
                hasher.update(&self.modules.linkName(binding.module));
                hashWord(&hasher, @backingInt(binding.template));
            },
            // The value it restores, by content: the code restoring one
            // stored value at one type is the same wherever it is lowered.
            .root_restore => |value| try self.hashRootValue(&hasher, value.module, value.root),
            .template, .lambda, .default, .method_entry, .inspect_use, .root, .static_data, .inline_literal, .root_slot => unreachable, // rejected above
        }
        try self.hashTypes(&hasher, signature);
        return .{ .bytes = hasher.finalResult() };
    }

    /// Hash the value compile-time evaluation stored for root `root` of
    /// `module_index`: an image by its digest, a value holding functions by
    /// its graph, its modules named by checked key.
    fn hashRootValue(self: *Program, hasher: *base.TypeDigestHasher, module_index: ModuleIndex, root: checked.ComptimeRootId) Allocator.Error!void {
        const view = self.module(module_index);
        const node = switch (view.view.compile_time_roots.root(root).payloadFor(.boxy)) {
            .const_node => |node| node,
            .fn_value, .pending, .unevaluated, .discarded, .expect, .runtime => invariant("a restored root has no stored Boxy value"),
        };
        const Context = struct {
            module_key: [32]u8,
            pub fn moduleDigest(_: @This(), digest: anytype) [32]u8 {
                return digest.bytes;
            }
            pub fn fnValueDigest(context: @This(), _: check.ConstStore.ConstFnId) [32]u8 {
                return context.module_key;
            }
        };
        var value_hasher = base.Sha256.init(.{});
        try view.view.const_store.hashGraph(self.allocator, node, &value_hasher, Context{ .module_key = view.key.bytes });
        hasher.update(&value_hasher.finalResult());
    }

    /// The content digest of `ty`, the same in every lowering: its
    /// structure, its labels by text, a nominal type by its declaration's
    /// module link name and position, and a variable by its index.
    pub fn typeContent(self: *Program, ty: TypeId) Allocator.Error![32]u8 {
        if (self.type_contents.get(ty)) |known| return known;
        const store = &self.store;
        var hasher = base.TypeDigestHasher.init();
        hasher.update("roc.boxy.type_content.v1");
        const node = store.get(ty);
        hasher.update(&[_]u8{@backingInt(std.meta.activeTag(node))});
        switch (node) {
            .primitive => |primitive| hasher.update(&[_]u8{@backingInt(primitive)}),
            .empty_record => {},
            .record => |record| {
                const fields = store.fieldSpan(record.fields);
                hashWord(&hasher, @intCast(fields.len));
                for (fields) |field| {
                    hashLengthPrefixed(&hasher, store.nameText(field.name));
                    hasher.update(&try self.typeContent(field.ty));
                    hasher.update(&[_]u8{@backingInt(field.kind)});
                    hashWord(&hasher, field.slot_variable);
                    hasher.update(&[_]u8{@intFromBool(field.default.get() != null)});
                    if (field.default.get()) |default| {
                        hasher.update(&self.modules.get(default.module).view.module_identity.stable_hash);
                        hashWord(&hasher, default.ordinal);
                    }
                }
                try self.hashOptionalType(&hasher, record.ext.get());
                if (record.declared.get()) |declared| {
                    hasher.update(&[_]u8{1});
                    try self.hashTypes(&hasher, store.span(declared.padding));
                    // The entries identify the order; the slots derived
                    // from them can coincide for different entries.
                    const entries = store.declaredEntries(declared);
                    hashWord(&hasher, @intCast(entries.len));
                    for (entries) |entry| {
                        hasher.update(&[_]u8{@backingInt(std.meta.activeTag(entry))});
                        switch (entry) {
                            .named => |name| hashLengthPrefixed(&hasher, store.nameText(name)),
                            .padding => |ordinal| hashWord(&hasher, ordinal),
                        }
                    }
                } else hasher.update(&[_]u8{0});
            },
            .tuple => |items| try self.hashTypes(&hasher, store.span(items)),
            .tag_union => |tag_union| {
                const tags = store.tagSpan(tag_union.tags);
                hashWord(&hasher, @intCast(tags.len));
                for (tags) |tag| {
                    hashLengthPrefixed(&hasher, store.nameText(tag.name));
                    try self.hashTypes(&hasher, store.span(tag.payloads));
                }
                try self.hashOptionalType(&hasher, tag_union.ext);
            },
            .list, .box => |child| hasher.update(&try self.typeContent(child)),
            .nominal => |nominal| {
                hasher.update(&self.modules.linkName(nominal.decl.module));
                hashWord(&hasher, @backingInt(nominal.decl.decl));
                try self.hashTypes(&hasher, store.nominalArgs(nominal));
                hashLengthPrefixed(&hasher, store.nameText(nominal.name));
                hasher.update(&[_]u8{ @intFromBool(nominal.is_opaque), if (nominal.builtin) |builtin| @as(u8, @backingInt(builtin)) + 1 else 0, @intFromBool(nominal.has_backing) });
            },
            .function => |function| {
                try self.hashTypes(&hasher, store.span(function.args));
                hasher.update(&try self.typeContent(function.ret));
                hasher.update(&[_]u8{@intFromBool(function.effectful)});
            },
            .variable => |index| hashWord(&hasher, index),
        }
        const digest = hasher.finalResult();
        try self.type_contents.put(self.allocator, ty, digest);
        return digest;
    }

    /// Mix the content digests of `tys` into `hasher`, after their count.
    pub fn hashTypes(self: *Program, hasher: *base.TypeDigestHasher, tys: []const TypeId) Allocator.Error!void {
        hashWord(hasher, @intCast(tys.len));
        for (tys) |ty| hasher.update(&try self.typeContent(ty));
    }

    fn hashOptionalType(self: *Program, hasher: *base.TypeDigestHasher, ty: ?TypeId) Allocator.Error!void {
        if (ty) |present| {
            hasher.update(&[_]u8{1});
            hasher.update(&try self.typeContent(present));
        } else hasher.update(&[_]u8{0});
    }

    /// The module unit this lowering emits, or null for a program.
    pub fn moduleUnit(self: *const Program) ?ModuleUnit {
        return switch (self.input.unit) {
            .program => null,
            .module => |unit| unit,
        };
    }

    /// Whether this lowering emits a library unit, whose object the other
    /// objects of its link call into, rather than a program or the root unit
    /// that calls into the library units.
    pub fn libraryUnit(self: *const Program) bool {
        const unit = self.moduleUnit() orelse return false;
        return !unit.root;
    }

    /// Note that a link's encoding of this unit (`StoredFn.LinkTemplates`)
    /// writes `identity` for template `template` of module `module_index`,
    /// which every reader resolves through the records of the objects it
    /// imports (`StoredFn.Decoder.template`). A template of this unit's
    /// modules whose worker the unit does not export gets a record that only
    /// locates it (`LirProgram.BoxyScopeTemplate`), so the records of this
    /// unit's object are exactly the templates its encodings name. Another
    /// module's template is located by that module's object, whose own
    /// encodings recorded it; debug builds assert it did when this unit
    /// exports the encoding (`.exported`).
    pub fn noteLinkTemplate(self: *Program, module_index: ModuleIndex, template: checked_names.CheckedProcedureTemplateId, identity: LIR.ProcIdentity, use: LinkTemplateUse) Allocator.Error!void {
        const unit = self.moduleUnit() orelse invariant("a link's encoding of a template was written outside a module unit");
        if (!self.ownsModule(module_index)) {
            if (std.debug.runtime_safety and use == .exported) {
                const interface = unit.imports.get(identity) orelse
                    invariant("a link's encoding names a template of an imported module whose object records nothing of it");
                if (interface.template.get() != @backingInt(template)) invariant("a link's encoding names a template of an imported module whose record locates another template");
            }
            return;
        }
        if (self.result.boxy_exports.get(identity)) |record| {
            if (std.debug.runtime_safety and record.template.get() != @backingInt(template)) invariant("a link's encoding names a template by the identity of an exported worker of another template");
            return;
        }
        const scopes = &self.result.boxy_scope_templates;
        const ByIdentity = struct {
            fn order(target: LIR.ProcIdentity, scope: LirProgram.BoxyScopeTemplate) std.math.Order {
                return std.mem.order(u8, &target.bytes, &scope.identity.bytes);
            }
        };
        const at = std.sort.lowerBound(LirProgram.BoxyScopeTemplate, scopes.items, identity, ByIdentity.order);
        if (at < scopes.items.len and std.mem.eql(u8, &scopes.items[at].identity.bytes, &identity.bytes)) {
            if (std.debug.runtime_safety and scopes.items[at].template != @backingInt(template)) invariant("two templates of a unit share one worker identity");
            return;
        }
        try scopes.insert(self.result.store.allocator, at, .{ .identity = identity, .template = @backingInt(template) });
    }

    /// Give the proc of imported worker `id` the ownership signature its
    /// defining object solved (design.md "Per-Module Output"), once a direct
    /// call to it compiles against that signature.
    fn bindImportedInterface(self: *Program, id: WorkerId) void {
        const imported = self.worker(id);
        const unit = self.moduleUnit() orelse invariant("an imported worker outside a module unit");
        const proc = self.result.store.getProcSpecPtr(imported.proc);
        const interface = unit.imports.get(proc.identity) orelse
            invariant("a call reached a worker of an imported module whose object exports no such worker");
        if (std.debug.runtime_safety and !interface.procedure) invariant("a call reached a template its module's object names but does not emit (`recordScopeTemplates`)");
        if (std.debug.runtime_safety and !interface.visible) invariant("a call reached a worker its module's export digest leaves out (`recordExports`)");
        proc.rc_borrowed_params = interface.rc_borrowed_params;
        proc.rc_ret_borrowed = interface.rc_ret_borrowed;
        proc.rc_ret_lenders = interface.rc_ret_lenders;
        proc.rc_read_only_params = @intCast(interface.rc_read_only_params);
        proc.rc_checked_params = @intCast(interface.rc_checked_params);
        proc.rc_ret_unique = interface.rc_ret_unique;
        proc.rc_ret_unique_fields = interface.rc_ret_unique_fields;
        proc.may_leave_pending = interface.may_leave_pending;
        proc.tail_carry = interface.tail_carry;
        proc.nonescaping_fn_params = interface.nonescaping_fn_params;
        proc.capture_reuse_fn_params = interface.capture_reuse_fn_params;
        proc.rc_ret_conditions = self.result.store.addU32Span(interface.rc_ret_conditions) catch |err| switch (err) {
            error.OutOfMemory => invariant("out of memory binding an imported worker's interface"),
        };
        proc.rc_outcomes = self.result.store.addU32Span(interface.rc_outcomes) catch |err| switch (err) {
            error.OutOfMemory => invariant("out of memory binding an imported worker's interface"),
        };
        if (@import("builtin").mode == .debug and interface.rc_outcomes.len != 0) {
            // A call here may demand the worker's published outcome variant,
            // which its object exports under the identity that demand names.
            var variant = proc.identity.ownershipVariant(@intCast(interface.rc_borrowed_params), @intFromBool(!interface.rc_ret_borrowed), 0);
            var row: usize = 0;
            while (row < interface.rc_outcomes.len) : (row += 2) variant.outcome(interface.rc_outcomes[row], @intCast(interface.rc_outcomes[row + 1]));
            const published = unit.imports.get(variant.finish()) orelse invariant("an imported worker publishes an outcome variant its object does not export");
            if (!published.visible) invariant("a call may demand an outcome variant its module's export digest leaves out (`recordExports`)");
        }
    }

    /// The procedure of an imported worker: body-less, defined by its
    /// module's own object under its content identity, and reached with the
    /// backend's Roc convention (`LIR.LirProcSpec.linked`).
    fn addImportedProc(self: *Program, identity: LIR.ProcIdentity, module_index: ModuleIndex, abi: LIR.ProcAbi) Allocator.Error!LIR.LirProcSpecId {
        return try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = LIR.EmissionUnit.module(@backingInt(module_index)),
            .args = .empty(),
            .ret_layout = .zst,
            .abi = abi,
            .external = true,
            .linked = true,
        }, base.SourceLoc.none);
    }

    /// The immediate types whose descriptors compose `ty`'s. This is the
    /// same graph for caller preparation and the body's composition walk.
    pub fn appendDescriptorComponents(self: *Program, ty: TypeId, out: *std.ArrayList(TypeId), allocator: Allocator) Allocator.Error!void {
        const store = &self.store;
        switch (store.get(ty)) {
            .list, .box => |elem| try out.append(allocator, elem),
            .tuple => |items| try out.appendSlice(allocator, store.span(items)),
            .record => |record| {
                if (record.ext.get()) |ext| try out.append(allocator, ext);
                const storage = try self.layouts.recordStorage(record);
                defer self.allocator.free(storage);
                try out.appendSlice(allocator, storage);
            },
            .tag_union => |tag_union| {
                if (tag_union.ext) |ext| try out.append(allocator, ext);
                for (store.tagSpan(tag_union.tags)) |tag| try out.appendSlice(allocator, store.span(tag.payloads));
            },
            .nominal => try out.append(allocator, try self.converter().backing(ty)),
            .primitive, .empty_record, .function, .variable => {},
        }
    }

    /// Declare the signature of imported template worker `id`, exactly as
    /// its defining unit's body lowering declares it: explicit parameters,
    /// then its type table when it has inputs, and a dynamic result slot
    /// when the result is dynamic. A dynamic parameter's descriptor local
    /// is never read: the worker has no body here.
    fn declareImportedTemplateSignature(self: *Program, id: WorkerId) Allocator.Error!void {
        const imported = self.worker(id).*;
        const store = &self.result.store;
        var args: std.ArrayList(LIR.LocalId) = .empty;
        defer args.deinit(self.allocator);
        const dynamic_layout = try self.result.layouts.dynamicLayout();
        for (imported.params) |param_ty| {
            if (try self.converter().representationClosed(param_ty)) {
                try args.append(self.allocator, try store.addLocal(.{ .layout_idx = try self.layouts.layoutOf(param_ty) }));
            } else {
                const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
                try args.append(self.allocator, try store.addLocal(.{ .layout_idx = dynamic_layout, .dyn = .{ .desc = desc, .storage = .param } }));
            }
        }
        if (self.inputCount(id) != 0) try args.append(self.allocator, try store.addLocal(.{ .layout_idx = .opaque_ptr }));
        const proc = store.getProcSpecPtr(imported.proc);
        proc.args = try store.addLocalSpan(args.items);
        if (try self.converter().representationClosed(imported.ret)) {
            proc.ret_layout = try self.layouts.layoutOf(imported.ret);
        } else {
            proc.ret_layout = dynamic_layout;
            const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
            proc.dyn_result = .of(try store.addLocal(.{ .layout_idx = dynamic_layout, .dyn = .{ .desc = desc, .storage = .result } }));
        }
    }

    pub fn module(self: *const Program, index: ModuleIndex) *const types.ModuleView {
        return self.modules.get(index);
    }

    /// The checked graph and its module indices remain fixed during lowering.
    /// Allocate the exact reachability memo only if a consumer asks for it.
    pub fn hasError(self: *Program, module_index: ModuleIndex, root: checked.CheckedTypeId) Allocator.Error!bool {
        const errors = self.error_types orelse blk: {
            const created = try types.ErrorTypes.create(self.allocator, &self.modules);
            self.error_types = created;
            break :blk created;
        };
        return try errors.hasError(module_index, root);
    }

    fn releaseErrorTypes(self: *Program) void {
        if (self.error_types) |errors| errors.destroy();
        self.error_types = null;
    }

    fn finishErrorTypes(self: *Program) void {
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) {
            const stats = if (self.error_types) |errors| errors.stats() else types.ErrorTypes.Stats{};
            std.debug.print("boxy-work: hasError queries={d} unique_expanded_nodes={d} retained_array_capacity_bytes={d} index_capacity={d}\n", .{
                stats.queries, stats.unique_expanded_nodes, stats.retained_array_capacity_bytes, stats.index_capacity,
            });
        }
        self.releaseErrorTypes();
    }

    /// Free everything but the program's `result`, which lowering hands on.
    pub fn release(self: *Program) void {
        self.releaseErrorTypes();
        self.static_descs.deinit();
        self.layouts.deinit();
        self.store.deinit();
        self.modules.deinit();
        self.workers.deinit(self.allocator);
        self.worker_ids.deinit(self.allocator);
        self.restores_by_identity.deinit(self.allocator);
        self.scope_owner_tables.deinit(self.allocator);
        self.scope_envs.deinit(self.allocator);
        self.worklist.deinit(self.allocator);
        self.step_slots.deinit(self.allocator);
        self.type_contents.deinit(self.allocator);
        self.row_node_reads.deinit(self.allocator);
        self.declared_schemes.deinit(self.allocator);
        self.frame_schemes.deinit(self.allocator);
        self.worker_row_nodes.deinit(self.allocator);
        self.row_node_indexes.deinit(self.allocator);
        self.scope_conversions.types.deinit(self.allocator);
        if (self.list_methods) |*methods| methods.deinit(self.allocator);
        self.list_item_slots.deinit(self.allocator);
        self.exported_bindings.deinit(self.allocator);
        self.callable_eval_by_pattern.deinit(self.allocator);
        self.platform_identities.deinit(self.allocator);
        self.root_value_slots.deinit(self.allocator);
        self.stored_value_slots.deinit(self.allocator);
        self.inline_literal_slots.deinit(self.allocator);
        self.requested_roots.deinit(self.allocator);
        if (self.constant_instances) |*instances| instances.deinit(self.allocator);
        self.const_schema.deinit(self.allocator);
        self.wrapper_by_root.deinit(self.allocator);
        self.hosted.deinit(self.allocator);
        self.allocator.free(self.body_indexed);
        self.local_scopes.deinit(self.allocator);
        self.local_procs.deinit(self.allocator);
        self.local_proc_bindings.deinit(self.allocator);
        self.local_method_bindings.deinit(self.allocator);
        self.sites_by_expr.deinit(self.allocator);
        self.default_first_sites.deinit(self.allocator);
        self.nominal_overrides.deinit(self.allocator);
        self.composed_in_body.deinit(self.allocator);
        self.omitted_defaults.deinit(self.allocator);
        self.codec.deinit(self.allocator);
        self.rewrite_scratch.deinit(self.allocator);
        self.arena.deinit();
    }

    /// The constant store of `source`.
    pub fn constStore(self: *const Program, source: ConstSource) *const check.ConstStore.ConstStore {
        return switch (source) {
            .module => |index| self.module(index).view.const_store,
        };
    }

    /// The names `source`'s stored types intern.
    pub fn constNames(self: *const Program, source: ConstSource) *const checked_names.CanonicalNameStore {
        return switch (source) {
            .module => |index| self.module(index).nameStore(),
        };
    }

    pub fn moduleByKey(self: *const Program, key: checked.ModuleId) *const types.ModuleView {
        return self.modules.byKey(key);
    }

    /// The callable-eval binding a method bound to a computed callable names.
    pub fn callableEvalBinding(self: *const Program, binding: static_dispatch.CallableBindingTarget) CallableEvalBinding {
        return .{ .module = self.moduleByKey(binding.module).index, .template = binding.template };
    }

    /// The erased entry of the method bound to the computed callable
    /// `binding` (`WorkerKey.callable_eval_entry`), emitted with module
    /// `module_index`'s workers. The binding is monomorphic, so the entry
    /// takes exactly its function type's parameters.
    pub fn callableEvalEntryWorker(self: *Program, module_index: ModuleIndex, binding: CallableEvalBinding) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .callable_eval_entry = binding };
        if (self.worker_ids.get(key)) |existing| return existing;
        // The entry is the binding's value over its entry wrapper's scheme:
        // its type table holds the wrapper's inputs, which the dictionary
        // composing it supplies at the dispatch's instantiation.
        const wrapper = self.worker(try self.callableEvalWrapperScope(binding)).*;
        const function = switch (self.store.get(wrapper.ret)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a method bound to a computed callable has no function type"),
        };
        const params = try self.arena.allocator().dupe(TypeId, self.store.span(function.args));
        const id = try self.addErasedWorker(key, module_index, wrapper.scheme_vars, params, function.ret, "boxy.callable_eval_entry");
        // The entry runs in its wrapper's scopes, whose descriptors,
        // dictionaries, and literal arguments it captures.
        const entry = self.worker(id);
        entry.row_nodes = wrapper.row_nodes;
        entry.generic_row_nodes = wrapper.generic_row_nodes;
        entry.dict_scopes = wrapper.dict_scopes;
        entry.dict_scope_params = wrapper.dict_scope_params;
        entry.literal_scopes = wrapper.literal_scopes;
        return id;
    }

    /// The entry wrapper worker of callable-eval binding `binding`, the
    /// procedure computing the binding's value, as a scope: queued for
    /// lowering only when something calls it (`templateWorker`).
    pub fn callableEvalWrapperScope(self: *Program, binding: CallableEvalBinding) Allocator.Error!WorkerId {
        const ref = self.callableEvalWrapperRef(binding);
        return try self.templateScope(self.moduleByKey(.{ .bytes = ref.artifact.bytes }).index, ref.template);
    }

    /// The worker `callableEvalWrapperScope` made for `binding`'s entry
    /// wrapper, which exists once the binding's entry does.
    pub fn callableEvalWrapperId(self: *const Program, binding: CallableEvalBinding) WorkerId {
        const ref = self.callableEvalWrapperRef(binding);
        const key: WorkerKey = .{ .template = .{ .module = self.moduleByKey(.{ .bytes = ref.artifact.bytes }).index, .template = ref.template } };
        return self.worker_ids.get(key) orelse invariant("a computed callable's entry exists without its wrapper's worker");
    }

    fn callableEvalWrapperRef(self: *const Program, binding: CallableEvalBinding) checked_names.ProcedureTemplateRef {
        const root = self.module(binding.module).view.callable_eval_templates.templates[@backingInt(binding.template)].root;
        return self.wrapper_by_root.get(.{ .module = binding.module, .root = root }) orelse
            invariant("a callable-eval binding's root has no entry wrapper");
    }

    pub fn sourceLoc(self: *const Program, index: ModuleIndex, region: base.Region) base.SourceLoc {
        if (region.isEmpty()) return base.SourceLoc.none;
        const view = self.modules.get(index);
        const line_starts = view.view.module_env.common.getLineStartsAll();
        if (line_starts.len == 0) return base.SourceLoc.none;
        const offset = region.start.offset;
        const line = base.RegionInfo.lineIdx(line_starts, offset);
        const column = base.RegionInfo.columnIdx(line_starts, line, offset) catch
            invariant("checked node region resolved to an invalid line/column position");
        const user_line = if (view.view.module_env.staged_source_map) |map|
            map.userLineIdx(line, offset) orelse return base.SourceLoc.none
        else
            line;
        return .{ .file = .some(self.source_files[@backingInt(index)]), .line = user_line + 1, .column = column + 1 };
    }

    /// The source location a procedure template's worker reports: where the
    /// template's body begins. A wrapper the compiler provides has none.
    fn templateLoc(self: *const Program, module_index: ModuleIndex, template: checked.CheckedProcedureTemplate) base.SourceLoc {
        const region = switch (template.body) {
            .checked_body => |expr| self.module(module_index).bodies().env.store.getNodeRegion(@fromBackingInt(@backingInt(expr))),
            .unimplemented => |unimplemented| unimplemented.region,
            .intrinsic_wrapper, .entry_wrapper => return base.SourceLoc.none,
        };
        return self.sourceLoc(module_index, region);
    }

    /// The worker for a procedure template, requested if new.
    /// The worker of a procedure template, queued for lowering.
    pub fn templateWorker(self: *Program, module_index: ModuleIndex, template_id: checked_names.CheckedProcedureTemplateId) Allocator.Error!WorkerId {
        const id = try self.templateScope(module_index, template_id);
        if (self.worker(id).imported) {
            // A call compiles against the signature the worker's own object
            // solved.
            if (!self.worker(id).queued) {
                self.worker(id).queued = true;
                self.bindImportedInterface(id);
            }
            return id;
        }
        if (!self.worker(id).queued) {
            self.worker(id).queued = true;
            try self.worklist.append(self.allocator, id);
        }
        return id;
    }

    /// The worker of a procedure template another worker names as its
    /// scope or calls only through its entry (a lambda's outer worker, a
    /// dictionary entry's target): queued for lowering when this lowering
    /// emits it, and for an imported template its scope alone, since no
    /// call here compiles against its interface.
    pub fn templateScopeWorker(self: *Program, module_index: ModuleIndex, template_id: checked_names.CheckedProcedureTemplateId) Allocator.Error!WorkerId {
        const id = try self.templateScope(module_index, template_id);
        if (self.worker(id).imported) return id;
        return try self.templateWorker(module_index, template_id);
    }

    /// `templateScopeWorker` for an integer list worker.
    pub fn listIntTemplateScopeWorker(self: *Program, module_index: ModuleIndex, template_id: checked_names.CheckedProcedureTemplateId, item: ListIntItem) Allocator.Error!WorkerId {
        const id = try self.listIntTemplateScope(module_index, template_id, item);
        if (self.worker(id).imported) return id;
        return try self.listIntTemplateWorker(module_index, template_id, item);
    }

    /// The worker of a procedure template as a scope: of the lambdas it
    /// contains, or of a literal chain frame converting a literal there. It
    /// is lowered only when something calls the template itself or a type
    /// table names it (`demandBody`). The owner of a closure that
    /// compile-time evaluation stored is such a scope: its body ran at
    /// compile time.
    pub fn templateScope(self: *Program, module_index: ModuleIndex, template_id: checked_names.CheckedProcedureTemplateId) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .template = .{ .module = module_index, .template = template_id } };
        if (self.worker_ids.get(key)) |existing| return existing;
        const view = self.module(module_index);
        const template = view.view.checked_procedure_templates.templates.items()[@backingInt(template_id)];
        const checked_scheme_vars = poolSlice(checked.CheckedTypeId, view.view.checked_procedure_templates.scheme_vars_pool.items(), template.scheme_vars);
        // A sealed variable (design.md "Sealed Result Rows"), which checking
        // records (`CheckedProcedureTemplate.sealed_slots`), is no hidden
        // input: it seals to the empty row wherever the body mentions it, and
        // an evidence parameter dispatching on it is no dictionary.
        var scheme_vars: std.ArrayList(checked.CheckedTypeId) = .empty;
        var checked_slots: std.ArrayList(u32) = .empty;
        const templates = view.view.checked_procedure_templates;
        const evidence_params = templates.templateEvidenceParams(&template);
        const sealed_slots = templates.templateSealedSlots(&template);
        for (checked_scheme_vars, 0..) |variable, slot| {
            // A platform requirement's identity variable is the app type
            // this program lowers the platform at (`solvePlatformIdentities`):
            // every mention converts to that type, so it is no hidden
            // input either, and no sealed one.
            if (self.converter().platformIdentity(module_index, variable) != null) continue;
            if (std.mem.findScalar(u32, sealed_slots, @intCast(slot)) != null) continue;
            try scheme_vars.append(self.arena.allocator(), variable);
            try checked_slots.append(self.arena.allocator(), @intCast(slot));
        }
        const literal_requirements = templates.templateLiteralRequirements(&template);
        var dictionary_params: std.ArrayList(u32) = .empty;
        for (evidence_params, 0..) |param, index| {
            const sealed_dispatcher = if (param.slot.get()) |slot|
                std.mem.findScalar(u32, sealed_slots, slot) != null and self.converter().platformIdentity(module_index, checked_scheme_vars[slot]) == null
            else
                false;
            if (sealed_dispatcher) continue;
            try dictionary_params.append(self.arena.allocator(), @intCast(index));
        }
        // Each named row node of the signature (design.md "Methods On Open
        // Rows"), which checking publishes
        // (`CheckedProcedureTemplate.named_row_nodes`), takes a scheme
        // position after the variables, holding the checked record or tag
        // union itself, so it converts to its own type marked with that
        // position. An importing unit reads the same list.
        const real_count = scheme_vars.items.len;
        const named_row_nodes = templates.templateNamedRowNodes(&template);
        if (std.debug.runtime_safety) switch (template.uncommitted_tag_tail) {
            .none, .held, .no_scheme => try self.assertNamedRowNodes(module_index, template.checked_fn_root, evidence_params, checked_scheme_vars, sealed_slots, named_row_nodes),
            // A finished instance's type has no row nodes, whatever rows it
            // holds.
            .instance => std.debug.assert(named_row_nodes.len == 0),
        };
        try scheme_vars.appendSlice(self.arena.allocator(), named_row_nodes);
        const bound = try self.arena.allocator().alloc(TypeId, scheme_vars.items.len);
        for (bound, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
        // The signature and the evidence parameters' types share what they
        // convert (`types.Store.scheme_memo`).
        const positions = try self.arena.allocator().create(types.VarPositions);
        positions.* = try types.VarPositions.init(self.arena.allocator(), scheme_vars.items);
        const env: types.Env = .{ .module = module_index, .vars = scheme_vars.items, .bound = bound, .positions = positions };
        const fn_ty = try self.converter().convert(module_index, template.checked_fn_root, env);
        const signature = switch (self.store.get(fn_ty)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a procedure template's checked root is not a function type"),
        };
        const params = try self.arena.allocator().dupe(TypeId, self.store.span(signature.args));
        const kind_roots = try self.allocator.alloc(TypeId, 1 + 2 * evidence_params.len);
        defer self.allocator.free(kind_roots);
        kind_roots[0] = fn_ty;
        for (evidence_params, 0..) |param, index| {
            kind_roots[1 + 2 * index] = try self.converter().convert(module_index, param.callable_ty, env);
            kind_roots[2 + 2 * index] = try self.converter().convert(module_index, param.dispatcher_ty, env);
        }
        const row_nodes = try self.collectRowNodes(kind_roots, .{ .variables = 0, .named = @intCast(real_count), .open = @intCast(scheme_vars.items.len) });
        for (row_nodes) |node| {
            if (self.store.tailNode(node.ty) != null) continue;
            const row = self.rowVariableOf(node.ty);
            try scheme_vars.append(self.arena.allocator(), scheme_vars.items[row]);
        }
        const kinds = try self.schemeKinds(kind_roots, scheme_vars.items.len);

        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = try self.workerIdentity(key);
        const imported = !self.ownsModule(module_index);
        const proc = if (imported) try self.addImportedProc(identity, module_index, .roc) else try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = LIR.EmissionUnit.module(@backingInt(module_index)),
            .args = .empty(),
            .ret_layout = .zst,
        }, self.templateLoc(module_index, template));
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = scheme_vars.items,
            .kinds = kinds,
            .row_nodes = row_nodes,
            .generic_row_nodes = row_nodes,
            .checked_slots = checked_slots.items,
            .checked_scheme_count = @intCast(checked_scheme_vars.len),
            .dictionary_params = dictionary_params.items,
            .params = params,
            .ret = signature.ret,
            .dict_scopes = try self.arena.allocator().dupe([]const u32, &.{dictionary_params.items}),
            .dict_scope_params = try self.arena.allocator().dupe([]const static_dispatch.EvidenceParamRecord, &.{evidence_params}),
            .literal_params = @intCast(literal_requirements.len),
            .literal_scopes = try self.arena.allocator().dupe([]const checked.LiteralRequirement, &.{literal_requirements}),
            .imported = imported,
            .lowered = imported,
        });
        try self.worker_ids.put(self.allocator, key, id);
        if (imported) try self.declareImportedTemplateSignature(id);
        return id;
    }

    /// The integer list worker for `item` of a `List` template (design.md
    /// "Pre-Specialized Integer List Workers"), queued for lowering, or bound
    /// to the interface its own object solved when another module's object
    /// defines it.
    pub fn listIntTemplateWorker(self: *Program, module_index: ModuleIndex, template_id: checked_names.CheckedProcedureTemplateId, item: ListIntItem) Allocator.Error!WorkerId {
        const id = try self.listIntTemplateScope(module_index, template_id, item);
        if (!self.worker(id).queued) {
            self.worker(id).queued = true;
            if (self.worker(id).imported) {
                self.bindImportedInterface(id);
            } else {
                try self.worklist.append(self.allocator, id);
            }
        }
        return id;
    }

    /// The integer list worker for `item` of a `List` template: the generic
    /// worker's scope, inputs, and dictionaries, with the list item variable
    /// bound to `item` in its signature and body.
    pub fn listIntTemplateScope(self: *Program, module_index: ModuleIndex, template_id: checked_names.CheckedProcedureTemplateId, item: ListIntItem) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .template = .{ .module = module_index, .template = template_id, .binding = .{ .list_int = item } } };
        if (self.worker_ids.get(key)) |existing| return existing;
        const generic_id = try self.templateScope(module_index, template_id);
        const slot = (try self.listItemSlot(generic_id)) orelse invariant("an integer list worker was requested for a template with no list item variable");
        const generic = self.worker(generic_id).*;
        const view = self.module(module_index);
        const template = view.view.checked_procedure_templates.templates.items()[@backingInt(template_id)];
        const bound = try self.arena.allocator().alloc(TypeId, generic.scheme_vars.len);
        for (bound, 0..) |*entry, index| entry.* = try self.store.variable(@intCast(index));
        bound[slot] = try self.store.primitive(item.primitive());
        const env: types.Env = .{ .module = module_index, .vars = generic.scheme_vars, .bound = bound };
        const fn_ty = try self.converter().convert(module_index, template.checked_fn_root, env);
        const signature = switch (self.store.get(fn_ty)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a procedure template's checked root is not a function type"),
        };
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = try self.workerIdentity(key);
        const proc = if (generic.imported) try self.addImportedProc(identity, module_index, .roc) else try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = LIR.EmissionUnit.module(@backingInt(module_index)),
            .args = .empty(),
            .ret_layout = .zst,
        }, self.templateLoc(module_index, template));
        var int_worker = generic;
        int_worker.key = key;
        int_worker.proc = proc;
        int_worker.params = try self.arena.allocator().dupe(TypeId, self.store.span(signature.args));
        int_worker.ret = signature.ret;
        int_worker.list_int = .{ .slot = slot, .item = item };
        const int_nodes = try self.arena.allocator().alloc(RowNode, generic.row_nodes.len);
        for (int_nodes, generic.row_nodes) |*node, generic_node| node.* = .{ .index = generic_node.index, .ty = try self.substitute(self.allocator, generic_node.ty, bound) };
        int_worker.row_nodes = int_nodes;
        int_worker.queued = false;
        int_worker.lowered = generic.imported;
        int_worker.needs = null;
        try self.workers.append(self.allocator, int_worker);
        try self.worker_ids.put(self.allocator, key, id);
        if (generic.imported) try self.declareImportedTemplateSignature(id);
        return id;
    }

    /// The position among the scheme variables of generic template worker
    /// `id` of its list item variable, or null when the template has no
    /// integer list workers (design.md "Pre-Specialized Integer List
    /// Workers"):
    /// the template must be a method the Builtin module registers for
    /// `List`, have a checked body (a provided low-level operation is
    /// emitted at every direct call instead), and take as its first
    /// parameter `List(item)` for a scheme variable `item` that is not
    /// sealed.
    pub fn listItemSlot(self: *Program, id: WorkerId) Allocator.Error!?u32 {
        const target = self.worker(id).*;
        const key = switch (target.key) {
            .template => |key| key,
            .lambda, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => return null,
        };
        const template_key: TemplateKey = .{ .module = key.module, .template = key.template };
        if (self.list_item_slots.get(template_key)) |known| return known;
        const slot = try self.computeListItemSlot(template_key, &target);
        try self.list_item_slots.put(self.allocator, template_key, slot);
        return slot;
    }

    fn computeListItemSlot(self: *Program, key: TemplateKey, target: *const Worker) Allocator.Error!?u32 {
        const view = self.module(key.module);
        if (view.view.module_env.module_role != .builtin) return null;
        const template = view.view.checked_procedure_templates.templates.items()[@backingInt(key.template)];
        if (template.provided_low_level != null) return null;
        switch (template.body) {
            .checked_body => {},
            .intrinsic_wrapper, .unimplemented, .entry_wrapper => return null,
        }
        if (!try self.isListMethod(key)) return null;
        if (target.params.len == 0) return null;
        const item = switch (self.store.get(target.params[0])) {
            .list => |item| item,
            .primitive, .empty_record, .record, .tuple, .tag_union, .box, .nominal, .function, .variable => return null,
        };
        return switch (self.store.get(item)) {
            .variable => |index| index,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => null,
        };
    }

    /// Whether the Builtin module's method registry names template `key`
    /// as a method of `List`.
    fn isListMethod(self: *Program, key: TemplateKey) Allocator.Error!bool {
        if (self.list_methods == null) {
            var methods: std.AutoHashMapUnmanaged(TemplateKey, void) = .empty;
            errdefer methods.deinit(self.allocator);
            const builtin = self.builtinModule();
            for (builtin.view.method_registry.entries.items()) |entry| {
                switch (entry.key.owner) {
                    .builtin => |owner| if (owner != .list) continue,
                    .nominal => continue,
                }
                const method = entry.target orelse continue;
                const ref = switch (method.kind) {
                    .procedure => |procedure| procedure.template,
                    .local_proc, .structural, .callable_binding => continue,
                };
                const owner_view = self.moduleByKey(.{ .bytes = ref.artifact.bytes });
                try methods.put(self.allocator, .{ .module = owner_view.index, .template = ref.template }, {});
            }
            self.list_methods = methods;
        }
        return self.list_methods.?.contains(key);
    }

    /// The worker a direct call of template worker `callee` at the
    /// instantiation `bound` (one type per scheme variable) targets: the
    /// template's integer list worker for the type its list item variable
    /// takes when that is exactly one of the `ListIntItem` types, and
    /// `callee` itself otherwise (design.md "Pre-Specialized Integer List
    /// Workers").
    pub fn directCallTarget(self: *Program, callee: WorkerId, bound: []const TypeId) Allocator.Error!WorkerId {
        const target = self.worker(callee).*;
        const key = switch (target.key) {
            .template => |key| key,
            .lambda, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => return callee,
        };
        switch (key.binding) {
            .generic => {},
            .list_int => return callee,
        }
        const slot = (try self.listItemSlot(callee)) orelse return callee;
        if (bound.len != target.scheme_vars.len) invariant("a call's instantiation differs from its target's scheme");
        const item = switch (self.store.get(bound[slot])) {
            .primitive => |primitive| ListIntItem.ofPrimitive(primitive) orelse return callee,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function, .variable => return callee,
        };
        return try self.listIntTemplateWorker(key.module, key.template, item);
    }

    /// The entries of a use's checked substitution `subst` (indexed by the
    /// template's checked scheme variables) for the scheme variables of
    /// template worker `id`: the sealed variables' entries are dropped, since
    /// the worker takes no descriptor for them. An empty substitution (a use
    /// checking recorded none for) stays empty.
    pub fn keptSubstitution(self: *Program, id: WorkerId, subst: []const checked.CheckedTypeId) Allocator.Error![]const checked.CheckedTypeId {
        const target = self.worker(id).*;
        if (subst.len == 0 or target.key != .template) return subst;
        if (subst.len != target.checked_scheme_count) invariant("a use's checked substitution differs from its target's scheme");
        if (target.checked_slots.len == subst.len) return subst;
        const kept = try self.arena.allocator().alloc(checked.CheckedTypeId, target.checked_slots.len);
        for (kept, target.checked_slots) |*entry, slot| entry.* = subst[slot];
        return kept;
    }

    /// Where a scope's own positions are: its variables from `variables` up
    /// to `named`, its named row nodes from there up to `open`, and its
    /// other ones after them. Positions before `variables` are its creator's.
    const ScopePositions = struct { variables: u32, named: u32, open: u32 };

    /// The row nodes of the scope at `positions` that `roots` reach: the
    /// records and tag unions whose rows end in one of its variables, in the
    /// order a walk first reaches them, each given the next position from
    /// `positions.open`, and its named row nodes at the positions they are
    /// marked with (`Store.tailNode`, `Worker.row_nodes`).
    fn collectRowNodes(self: *Program, roots: []const TypeId, positions: ScopePositions) Allocator.Error![]const RowNode {
        var found: std.ArrayList(RowNode) = .empty;
        var open: u32 = 0;
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(self.allocator);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var index = roots.len;
        while (index > 0) {
            index -= 1;
            try pending.append(self.allocator, roots[index]);
        }
        while (pending.pop()) |ty| {
            if ((try seen.getOrPut(self.allocator, ty)).found_existing) continue;
            const start = pending.items.len;
            const named_position = self.store.tailNode(ty);
            if (named_position) |position| {
                if (position >= positions.named) try found.append(self.arena.allocator(), .{ .index = position, .ty = ty });
            }
            switch (self.store.get(ty)) {
                .record => |record| {
                    if (record.ext.get()) |ext| if (named_position == null and self.rowVariableIn(ext, positions)) {
                        try found.append(self.arena.allocator(), .{ .index = positions.open + open, .ty = ty });
                        open += 1;
                    };
                    for (self.store.fieldSpan(record.fields)) |field| try pending.append(self.allocator, field.ty);
                },
                .tag_union => |tag_union| {
                    if (tag_union.ext) |ext| if (named_position == null and self.rowVariableIn(ext, positions)) {
                        try found.append(self.arena.allocator(), .{ .index = positions.open + open, .ty = ty });
                        open += 1;
                    };
                    for (self.store.tagSpan(tag_union.tags)) |tag| try pending.appendSlice(self.allocator, self.store.span(tag.payloads));
                },
                .tuple => |items| try pending.appendSlice(self.allocator, self.store.span(items)),
                .list => |elem| try pending.append(self.allocator, elem),
                .box => |payload| try pending.append(self.allocator, payload),
                .nominal => |nominal| try pending.appendSlice(self.allocator, self.store.nominalArgs(nominal)),
                .function => |function| {
                    try pending.appendSlice(self.allocator, self.store.span(function.args));
                    try pending.append(self.allocator, function.ret);
                },
                .primitive, .empty_record, .variable => {},
            }
            std.mem.reverse(TypeId, pending.items[start..]);
        }
        return found.items;
    }

    /// Whether the row tail `ext` is a variable of the scope at `positions`.
    fn rowVariableIn(self: *const Program, ext: TypeId, positions: ScopePositions) bool {
        return switch (self.store.get(ext)) {
            .variable => |index| index >= positions.variables and index < positions.named,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => false,
        };
    }

    /// The generalized local scheme of dispatch scope `scope_id` as a scope
    /// inside the scope of worker `creator_id`, whose body declares it. It
    /// depends only on the checked scheme and its creator's scope, so every
    /// unit that names the scheme's worker gives it the same hidden inputs.
    pub fn declaredScheme(self: *Program, creator_id: WorkerId, scope_id: checked.DispatchScopeId) Allocator.Error!*const DeclaredScheme {
        const creator = self.reuseOriginal(creator_id);
        const key: DeclaredSchemeKey = .{ .creator = creator, .scope = scope_id };
        if (self.declared_schemes.get(key)) |known| return known;
        const creator_worker = self.worker(creator).*;
        const module_index = creator_worker.module;
        const view = self.module(module_index);
        const scope = view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)];
        const scheme = try self.localScheme(module_index, scope_id);
        const root = view.bodies().exprType(scope.checked_expr);
        if (std.debug.runtime_safety) try self.assertNamedRowNodes(module_index, root, scheme.params, scheme.scheme_vars, &.{}, scheme.named_row_nodes);

        const declared = try self.arena.allocator().create(DeclaredScheme);
        declared.* = .{ .scheme = scheme, .scope = try self.rowScope(module_index, creator_worker.scheme_vars, scheme.scheme_vars, scheme.named_row_nodes, root, scheme.params) };
        try self.declared_schemes.put(self.allocator, key, declared);
        return declared;
    }

    /// The scheme of root type `root` with the variables `own_vars`, named
    /// row nodes `named_row_nodes` and evidence parameters `params`, as a
    /// scope inside the one whose positions are `creator_vars`.
    pub fn rowScope(
        self: *Program,
        module_index: ModuleIndex,
        creator_vars: []const checked.CheckedTypeId,
        own_vars: []const checked.CheckedTypeId,
        named_row_nodes: []const checked.CheckedTypeId,
        root: checked.CheckedTypeId,
        params: []const static_dispatch.EvidenceParamRecord,
    ) Allocator.Error!RowScope {
        var scope_vars: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer scope_vars.deinit(self.allocator);
        try scope_vars.appendSlice(self.allocator, creator_vars);
        try scope_vars.appendSlice(self.allocator, own_vars);
        const named: u32 = @intCast(scope_vars.items.len);
        // A record or tag union the creator's signature shares is the
        // creator's row node, which this scope names it by.
        for (named_row_nodes) |node| {
            if (std.mem.findScalar(checked.CheckedTypeId, creator_vars, node) == null) try scope_vars.append(self.allocator, node);
        }
        const env = try self.genericEnv(module_index, try self.arena.allocator().dupe(checked.CheckedTypeId, scope_vars.items));
        const roots = try self.allocator.alloc(TypeId, 1 + 2 * params.len);
        defer self.allocator.free(roots);
        roots[0] = try self.converter().convert(module_index, root, env);
        for (params, 0..) |param, index| {
            roots[1 + 2 * index] = try self.converter().convert(module_index, param.callable_ty, env);
            roots[2 + 2 * index] = try self.converter().convert(module_index, param.dispatcher_ty, env);
        }
        const row_nodes = try self.collectRowNodes(roots, .{ .variables = @intCast(creator_vars.len), .named = named, .open = @intCast(scope_vars.items.len) });
        for (row_nodes) |node| {
            if (self.store.tailNode(node.ty) != null) continue;
            const row = self.rowVariableOf(node.ty);
            try scope_vars.append(self.allocator, scope_vars.items[row]);
        }
        return .{
            .vars = try self.arena.allocator().dupe(checked.CheckedTypeId, scope_vars.items[creator_vars.len..]),
            .row_nodes = row_nodes,
            .kinds = try self.schemeKinds(roots, scope_vars.items.len),
            .fn_ty = roots[0],
        };
    }

    /// The checked scheme `source` of `module_index`, in the parts its row
    /// nodes are found from.
    const SchemeParts = struct {
        vars: []const checked.CheckedTypeId,
        sealed_slots: []const u32,
        named_row_nodes: []const checked.CheckedTypeId,
        root: checked.CheckedTypeId,
        params: []const static_dispatch.EvidenceParamRecord,
    };

    fn schemeParts(self: *Program, module_index: ModuleIndex, source: SchemeSource) SchemeParts {
        const view = self.module(module_index);
        const templates = view.view.checked_procedure_templates;
        switch (source) {
            .template => |id| {
                const template = templates.templates.items()[@backingInt(id)];
                return .{
                    .vars = templates.scheme_vars_pool.items()[template.scheme_vars.start..][0..template.scheme_vars.len],
                    .sealed_slots = templates.templateSealedSlots(&template),
                    .named_row_nodes = templates.templateNamedRowNodes(&template),
                    .root = template.checked_fn_root,
                    .params = templates.templateEvidenceParams(&template),
                };
            },
            .scope => |id| {
                const scope = templates.dispatch_scopes.items()[@backingInt(id)];
                return .{
                    .vars = templates.scopeSchemeVars(&scope),
                    .sealed_slots = &.{},
                    .named_row_nodes = templates.scopeNamedRowNodes(&scope),
                    .root = view.bodies().exprType(scope.checked_expr),
                    .params = templates.scopeEvidenceParams(&scope),
                };
            },
        }
    }

    /// Append to `out` each checked record and tag union of the scheme
    /// `parts` that is one of `row_nodes`, the row nodes of the scope the
    /// environment `env` names, whose variables are all generic.
    fn appendCheckedRowNodes(self: *Program, parts: SchemeParts, env: types.Env, row_nodes: *const RowNodeIndex, out: *std.ArrayList(CheckedRowNode)) Allocator.Error!void {
        var walk: checked.NamedRowNodeWalk = .{ .allocator = self.allocator, .types = self.module(env.module).types().* };
        defer walk.deinit();
        var found: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer found.deinit(self.allocator);
        try walk.append(parts.root, parts.params, parts.vars, parts.sealed_slots, &found);
        for (walk.open.items) |row| try found.append(self.allocator, row.ty);
        for (found.items) |ty| {
            const converted = try self.converter().convert(env.module, ty, env);
            const node = row_nodes.first(converted) orelse continue;
            try out.append(self.arena.allocator(), .{ .ty = ty, .node = @intCast(node), .index = row_nodes.row_nodes[node].index });
        }
    }

    /// The scheme `source` of `module_index` as a literal chain's frame
    /// instantiates it.
    pub fn frameScheme(self: *Program, module_index: ModuleIndex, source: SchemeSource) Allocator.Error!*const FrameScheme {
        const key: FrameSchemeKey = .{ .module = module_index, .source = source };
        if (self.frame_schemes.get(key)) |known| return known;
        const parts = self.schemeParts(module_index, source);
        var vars: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer vars.deinit(self.allocator);
        for (parts.vars, 0..) |variable, slot| {
            if (std.mem.findScalar(u32, parts.sealed_slots, @intCast(slot)) == null) try vars.append(self.allocator, variable);
        }
        const scope = try self.rowScope(module_index, &.{}, vars.items, parts.named_row_nodes, parts.root, parts.params);
        var nodes: std.ArrayList(CheckedRowNode) = .empty;
        if (scope.row_nodes.len != 0) {
            var row_nodes = try RowNodeIndex.init(self.allocator, scope.row_nodes);
            defer row_nodes.deinit(self.allocator);
            try self.appendCheckedRowNodes(parts, try self.genericEnv(module_index, scope.vars), &row_nodes, &nodes);
        }
        const frame = try self.arena.allocator().create(FrameScheme);
        frame.* = .{ .scope = scope, .params = parts.params, .checked_nodes = nodes.items };
        try self.frame_schemes.put(self.allocator, key, frame);
        return frame;
    }

    /// The checked records and tag unions that are row nodes of the scopes of
    /// worker `id`, each with its position among the worker's scheme
    /// variables.
    fn workerRowNodes(self: *Program, id: WorkerId) Allocator.Error![]const CheckedRowNode {
        const target = self.worker(id).*;
        if (target.generic_row_nodes.len == 0) return &.{};
        if (self.worker_row_nodes.get(id)) |known| return known;
        const env = try self.genericEnv(target.module, target.scheme_vars);
        var row_nodes = try RowNodeIndex.init(self.allocator, target.generic_row_nodes);
        defer row_nodes.deinit(self.allocator);
        var nodes: std.ArrayList(CheckedRowNode) = .empty;
        const owners = try self.scopeOwners(self.allocator, id);
        defer self.allocator.free(owners);
        for (owners) |owner| {
            const source: SchemeSource = switch (self.worker(owner).key) {
                .template => |key| .{ .template = key.template },
                .lambda => |key| .{ .scope = (try self.localScope(key.module, key.expr)) orelse continue },
                .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => continue,
            };
            try self.appendCheckedRowNodes(self.schemeParts(target.module, source), env, &row_nodes, &nodes);
        }
        try self.worker_row_nodes.put(self.allocator, id, nodes.items);
        return nodes.items;
    }

    /// The environment of worker `id`'s scopes where its scheme positions
    /// take `bound`: each checked record or tag union that is a row node is
    /// the whole value at its position.
    pub fn frameEnv(self: *Program, id: WorkerId, bound: []const TypeId) Allocator.Error!types.Env {
        const target = self.worker(id).*;
        const nodes = try self.workerRowNodes(id);
        const arena = self.arena.allocator();
        const vars = try arena.alloc(checked.CheckedTypeId, target.scheme_vars.len + nodes.len);
        const types_at = try arena.alloc(TypeId, vars.len);
        @memcpy(vars[0..target.scheme_vars.len], target.scheme_vars);
        @memcpy(types_at[0..bound.len], bound);
        for (nodes, vars[target.scheme_vars.len..], types_at[bound.len..]) |node, *variable, *ty| {
            variable.* = node.ty;
            ty.* = bound[node.index];
        }
        return try self.indexedEnv(target.module, vars, types_at);
    }

    /// The environment of `module_index` binding `vars` to `bound`, both in
    /// the program's arena, with the variables indexed where they are too many
    /// to scan. The store remembers an indexed environment's conversions by
    /// its address, which the arena keeps (`types.Store.SchemeKey`).
    pub fn indexedEnv(self: *Program, module_index: ModuleIndex, vars: []const checked.CheckedTypeId, bound: []const TypeId) Allocator.Error!types.Env {
        const arena = self.arena.allocator();
        const positions: ?*types.VarPositions = if (vars.len <= scan_limit) null else try arena.create(types.VarPositions);
        if (positions) |index| index.* = try types.VarPositions.init(arena, vars);
        return .{ .module = module_index, .vars = vars, .bound = bound, .positions = positions };
    }

    /// The environment of `module_index` binding each of `vars`, in the
    /// program's arena, to its own position.
    fn genericEnv(self: *Program, module_index: ModuleIndex, vars: []const checked.CheckedTypeId) Allocator.Error!types.Env {
        const bound = try self.arena.allocator().alloc(TypeId, vars.len);
        for (bound, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
        return try self.indexedEnv(module_index, vars, bound);
    }

    /// The result type of the function type `fn_ty`.
    pub fn functionResult(self: *const Program, fn_ty: TypeId) TypeId {
        return switch (self.store.get(fn_ty)) {
            .function => |function| function.ret,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a root's entry wrapper's type is not a function type"),
        };
    }

    /// A scheme's environment at a use, with its row nodes, whose positions
    /// it binds to the use's whole values (`typeAtUse`).
    pub const UseEnv = struct { env: types.Env, row_nodes: []const RowNode };

    /// The environment of the scheme of root type `root` declared in no other
    /// scope, whose variables `vars` take `bound` at a use of type `use_ty`:
    /// each of its row nodes takes the whole type at its position of
    /// `use_ty`, or the one its requirements relate it to, or its plain value
    /// where there is none.
    pub fn schemeAtUse(
        self: *Program,
        module_index: ModuleIndex,
        vars: []const checked.CheckedTypeId,
        named_row_nodes: []const checked.CheckedTypeId,
        root: checked.CheckedTypeId,
        params: []const static_dispatch.EvidenceParamRecord,
        bound: []const TypeId,
        use_ty: ?TypeId,
    ) Allocator.Error!UseEnv {
        const plain: UseEnv = .{ .env = .{ .module = module_index, .vars = vars, .bound = bound }, .row_nodes = &.{} };
        if (params.len == 0) return plain;
        const scope = try self.rowScope(module_index, &.{}, vars, named_row_nodes, root, params);
        if (scope.row_nodes.len == 0) return plain;
        const captured = try self.allocator.alloc(Related, scope.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        if (use_ty) |actual| try self.captureUseType(&scope, actual, captured);
        return try self.rowScopeAtUse(module_index, &scope, params, bound, captured, false);
    }

    /// Record in `captured` the whole type at the position each row node of
    /// `scope`, declared in no other scope, has in the scheme's type at a use,
    /// `use_ty`.
    pub fn captureUseType(self: *Program, scope: *const RowScope, use_ty: TypeId, captured: []Related) Allocator.Error!void {
        self.allocator.free(try self.relateVariablesCapturing(self.allocator, &.{.{ scope.fn_ty, use_ty }}, scope.vars.len, null, scope.row_nodes, captured));
    }

    /// The environment of the scheme with the requirements `params` whose
    /// scope is `scope`, declared in no other, at a use whose types for its
    /// variables are `bound` and for its row nodes are `captured`. Each row
    /// node `captured` leaves out is its plain value where the use has
    /// `decided` them all, and otherwise what the requirements relate it to.
    pub fn rowScopeAtUse(self: *Program, module_index: ModuleIndex, scope: *const RowScope, params: []const static_dispatch.EvidenceParamRecord, bound: []const TypeId, captured: []Related, decided: bool) Allocator.Error!UseEnv {
        const whole = try self.arena.allocator().alloc(TypeId, scope.vars.len);
        @memcpy(whole[0..bound.len], bound);
        for (whole[bound.len..]) |*slot| slot.* = try self.store.emptyRecord();
        if (!decided) try self.captureThroughRequirements(.{ .module = module_index, .vars = scope.vars, .row_nodes = scope.row_nodes, .params = params }, whole, captured);
        try self.fillNodes(scope.row_nodes, whole, captured);
        return .{ .env = .{ .module = module_index, .vars = scope.vars, .bound = whole }, .row_nodes = scope.row_nodes };
    }

    /// The own scheme of generalized-local scope `scope_id` of
    /// `module_index`: its quantified variables, named row nodes and runtime
    /// evidence parameters.
    pub fn localScheme(self: *Program, module_index: ModuleIndex, scope_id: checked.DispatchScopeId) Allocator.Error!LocalScheme {
        const templates = self.module(module_index).view.checked_procedure_templates;
        const scope = templates.dispatch_scopes.items()[@backingInt(scope_id)];
        const evidence_params = templates.scopeEvidenceParams(&scope);
        const dictionaries = try self.arena.allocator().alloc(u32, evidence_params.len);
        for (dictionaries, 0..) |*dictionary, index| dictionary.* = @intCast(index);
        return .{
            .scheme_vars = templates.scopeSchemeVars(&scope),
            .named_row_nodes = templates.scopeNamedRowNodes(&scope),
            .dictionaries = dictionaries,
            .params = evidence_params,
            .literal_requirements = templates.scopeLiteralRequirements(&scope),
            .per_call = try self.isLocalProc(module_index, scope.checked_expr),
        };
    }

    /// Each of the first `count` scope variables as itself. Caller frees.
    fn genericBound(self: *Program, count: usize) Allocator.Error![]TypeId {
        const generic = try self.allocator.alloc(TypeId, count);
        errdefer self.allocator.free(generic);
        for (generic, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
        return generic;
    }

    /// Debug check that the named row nodes checking published for the
    /// signature `root` with `evidence_params` are those a walk of it finds
    /// (`checked.NamedRowNodeWalk`).
    fn assertNamedRowNodes(
        self: *Program,
        module_index: ModuleIndex,
        root: checked.CheckedTypeId,
        evidence_params: []const static_dispatch.EvidenceParamRecord,
        checked_scheme_vars: []const checked.CheckedTypeId,
        sealed_slots: []const u32,
        published: []const checked.CheckedTypeId,
    ) Allocator.Error!void {
        var walk: checked.NamedRowNodeWalk = .{ .allocator = self.allocator, .types = self.module(module_index).types().* };
        defer walk.deinit();
        var found: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer found.deinit(self.allocator);
        try walk.append(root, evidence_params, checked_scheme_vars, sealed_slots, &found);
        std.debug.assert(std.mem.eql(checked.CheckedTypeId, found.items, published));
    }

    /// Whether the scheme of a generalized local scope of `module_index`, of
    /// type `root` with the requirements `params`, holds a tag union with a
    /// tag whose row ends in an uncommitted tag tail
    /// (`CheckedTypeStoreView.uncommittedTagTail`), for a debug check of
    /// what checking publishes (`DispatchRefScope.holds_uncommitted_tag_tail`).
    pub fn holdsUncommittedTagTail(self: *Program, module_index: ModuleIndex, root: checked.CheckedTypeId, params: []const static_dispatch.EvidenceParamRecord) Allocator.Error!bool {
        const types_view = self.module(module_index).types();
        var pending: std.ArrayList(checked.CheckedTypeId) = .empty;
        defer pending.deinit(self.allocator);
        self.store.beginCheckedWalk();
        defer self.store.endCheckedWalk();
        try pending.append(self.allocator, root);
        for (params) |param| try pending.appendSlice(self.allocator, &.{ param.callable_ty, param.dispatcher_ty });
        while (pending.pop()) |ty| {
            if (!try self.store.visitChecked(ty)) continue;
            switch (types_view.payload(ty)) {
                .alias => |alias| try pending.append(self.allocator, alias.backing),
                .record => |record| {
                    for (0..record.fields.len()) |index| try pending.append(self.allocator, record.fields.get(index).ty);
                    try pending.append(self.allocator, record.ext);
                },
                .tag_union => |tag_union| {
                    var tags = tag_union.tags;
                    var current = tag_union.ext;
                    var tag_count: usize = 0;
                    while (true) {
                        tag_count += tags.len();
                        for (0..tags.len()) |index| try pending.appendSlice(self.allocator, tags.get(index).args);
                        tags = .empty;
                        switch (types_view.payload(current)) {
                            .alias => |alias| current = alias.backing,
                            .tag_union => |ext_union| {
                                tags = ext_union.tags;
                                current = ext_union.ext;
                            },
                            .pending, .err, .flex, .rigid, .tuple, .nominal, .function, .empty_record, .record, .empty_tag_union, .field_kind => break,
                        }
                    }
                    if (tag_count != 0 and types_view.uncommittedTagTail(current)) return true;
                },
                .tuple => |items| try pending.appendSlice(self.allocator, items),
                .function => |function| {
                    try pending.appendSlice(self.allocator, function.args);
                    try pending.append(self.allocator, function.ret);
                },
                .nominal => |nominal| try pending.appendSlice(self.allocator, nominal.args),
                .pending, .err, .flex, .rigid, .empty_record, .empty_tag_union, .field_kind => {},
            }
        }
        return false;
    }

    /// The scheme position of the row variable a row node's row ends in.
    fn rowVariableOf(self: *Program, node: TypeId) u32 {
        const ext = switch (self.store.get(node)) {
            .record => |record| record.ext.get().?,
            .tag_union => |tag_union| tag_union.ext.?,
            .primitive, .empty_record, .tuple, .list, .box, .nominal, .function, .variable => unreachable, // `collectRowNodes` keeps only records and tag unions
        };
        return self.store.get(ext).variable;
    }

    /// Give each row node of worker `id` its binding in `bound`: the whole
    /// value `captured` holds for it, by row node, otherwise the plain record
    /// or tag union: the node at the use's other bindings, with each row node
    /// inside it at its own.
    pub fn fillRowNodes(self: *Program, id: WorkerId, bound: []TypeId, captured: []const Related) Allocator.Error!void {
        try self.fillNodes(self.worker(id).row_nodes, bound, captured);
    }

    /// `fillRowNodes` for the row nodes `row_nodes` of a scope whose
    /// variables take `bound`.
    pub fn fillNodes(self: *Program, row_nodes: []const RowNode, bound: []TypeId, captured: []const Related) Allocator.Error!void {
        if (row_nodes.len == 0) return;
        for (row_nodes, captured) |node, whole| {
            if (whole.get()) |actual| bound[node.index] = actual;
        }
        // A type is interned after its parts, so in the order of their ids
        // every row node inside another is bound before it.
        var plain: std.ArrayList(RowNode) = .empty;
        defer plain.deinit(self.allocator);
        for (row_nodes, captured) |node, whole| {
            if (whole == .none) try plain.append(self.allocator, node);
        }
        std.mem.sortUnstable(RowNode, plain.items, {}, struct {
            fn before(_: void, left: RowNode, right: RowNode) bool {
                return @backingInt(left.ty) < @backingInt(right.ty);
            }
        }.before);
        if (plain.items.len != 0) {
            var by_type = try RowNodeIndex.init(self.allocator, row_nodes);
            defer by_type.deinit(self.allocator);
            for (plain.items) |node| bound[node.index] = try self.plainRowNode(&by_type, node, bound);
        }
        // Bool, primitive or builtin nominal, is the tag union `[False,
        // True]`, whose tags a body builds by position.
        for (row_nodes) |node| {
            if (self.store.get(node.ty) != .tag_union) continue;
            const is_bool = switch (self.store.get(bound[node.index])) {
                .primitive => |primitive| primitive == .bool,
                .nominal => |nominal| nominal.builtin == .bool,
                .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => false,
            };
            if (is_bool) bound[node.index] = try self.boolUnion();
        }
    }

    /// The plain record or tag union `node`, one of a scope's `row_nodes`,
    /// is at the bindings `bound`, with each other row node inside it at its
    /// own binding.
    fn plainRowNode(self: *Program, row_nodes: *const RowNodeIndex, node: RowNode, bound: []const TypeId) Allocator.Error!TypeId {
        return try self.substitute(self.allocator, try self.rewriteTypeWithRowNodes(self.allocator, node.ty, null, null, row_nodes, .parts, .strip), bound);
    }

    /// Whether `ty`, found at a row node's position by relating a method
    /// requirement, says more of the value than its record or tag union
    /// does: a nominal type, Bool included, or a named row node of the scope
    /// holding the use, which that scope's own input describes
    /// (`Store.tailNode`). Any other type there is the row node at the use's
    /// bindings (`plainRowNode`).
    fn describesWholeValue(self: *Program, ty: TypeId) bool {
        if (self.store.tailNode(ty) != null) return true;
        return switch (self.store.get(ty)) {
            .nominal => true,
            .primitive => |primitive| primitive == .bool,
            .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => false,
        };
    }

    pub fn allRelated(related: []const Related) bool {
        for (related) |ty| if (ty == .none) return false;
        return true;
    }

    /// Give each row node of `scope` that `captured` leaves out the whole
    /// value at its position in the type `at_use`, which `ty`, over the
    /// scope's variables, is at a use. `plain` marks, by row node, those a
    /// type at the use shows to be the plain record or tag union.
    pub fn captureWholeValues(self: *Program, scope: RequirementScope, ty: TypeId, at_use: TypeId, captured: []Related, plain: []bool) Allocator.Error!void {
        const found = try self.allocator.alloc(Related, scope.row_nodes.len);
        defer self.allocator.free(found);
        @memset(found, .none);
        self.allocator.free(try self.relateVariablesCapturing(self.allocator, &.{.{ ty, at_use }}, scope.vars.len, null, scope.row_nodes, found));
        for (captured, found, plain) |*slot, related, *is_plain| {
            if (slot.* != .none) continue;
            const whole = related.get() orelse continue;
            if (self.describesWholeValue(whole)) slot.* = .some(whole) else is_plain.* = true;
        }
    }

    /// Give each row node of `scope` that `captured` leaves out the whole
    /// value the methods answering the scope's requirements have at its
    /// position, where the scope's variables take `bound`.
    pub fn captureThroughRequirements(self: *Program, scope: RequirementScope, bound: []const TypeId, captured: []Related) Allocator.Error!void {
        if (scope.params.len == 0 or allRelated(captured)) return;
        const related = try self.relatedAt(scope.row_nodes, bound);
        defer self.allocator.free(related);
        try self.relateThroughRequirements(scope, related, captured);
    }

    /// `captureThroughRequirements` for the requirements of the dictionaries
    /// of template worker `id`.
    pub fn captureThroughTargetRequirements(self: *Program, id: WorkerId, bound: []const TypeId, captured: []Related) Allocator.Error!void {
        if (self.worker(id).dictionary_params.len == 0 or allRelated(captured)) return;
        const related = try self.relatedAt(self.worker(id).generic_row_nodes, bound);
        defer self.allocator.free(related);
        try self.relateThroughTargetRequirements(id, related, captured);
    }

    /// Each variable of a scope related to its type in `bound`, and each of
    /// the scope's `row_nodes` to nothing. Caller frees.
    fn relatedAt(self: *Program, row_nodes: []const RowNode, bound: []const TypeId) Allocator.Error![]Related {
        const related = try self.allocator.alloc(Related, bound.len);
        for (related, bound) |*slot, ty| slot.* = .some(ty);
        for (row_nodes) |node| related[node.index] = .none;
        return related;
    }

    /// `ty` with each of worker `id`'s row nodes read as its whole-value
    /// variable, for a descriptor of it (`Worker.row_nodes`).
    pub fn rowNodesAsVariables(self: *Program, id: WorkerId, ty: TypeId) Allocator.Error!TypeId {
        const target = self.worker(id).*;
        if (target.row_nodes.len == 0) return ty;
        const key: RowNodeRead = .{ .worker = id, .ty = ty };
        if (self.row_node_reads.get(key)) |known| return known;
        const by_type = try self.row_node_indexes.getOrPut(self.allocator, id);
        if (!by_type.found_existing) by_type.value_ptr.* = try RowNodeIndex.init(self.arena.allocator(), target.row_nodes);
        const read = try self.rewriteTypeWithRowNodes(self.allocator, ty, null, null, by_type.value_ptr, .root_and_parts, .keep);
        try self.row_node_reads.put(self.allocator, key, read);
        return read;
    }

    /// The checked type `ty` of a scheme of `module_index` at a use whose
    /// environment `env` binds the scheme's variables and the positions of
    /// its row nodes `row_nodes` (over those variables, all generic): each
    /// row node at the whole value the use gives it, a nominal type staying
    /// that nominal type (`Worker.row_nodes`).
    pub fn typeAtUse(self: *Program, module_index: ModuleIndex, ty: checked.CheckedTypeId, env: types.Env, row_nodes: []const RowNode) Allocator.Error!TypeId {
        if (row_nodes.len == 0) return try self.converter().convert(module_index, ty, env);
        const generic = try self.genericBound(env.vars.len);
        defer self.allocator.free(generic);
        const own = try self.converter().convert(module_index, ty, .{ .module = env.module, .vars = env.vars, .bound = generic });
        return try self.wholeTypeAt(own, row_nodes, env.bound);
    }

    /// `ty`, over a scope's variables, all generic, at the types `bound` a
    /// use gives them, each of `row_nodes` in it at its position's.
    pub fn wholeTypeAt(self: *Program, ty: TypeId, row_nodes: []const RowNode, bound: []const TypeId) Allocator.Error!TypeId {
        if (row_nodes.len == 0) return try self.substitute(self.allocator, ty, bound);
        var by_type = try RowNodeIndex.init(self.allocator, row_nodes);
        defer by_type.deinit(self.allocator);
        return try self.substitute(self.allocator, try self.readRowNodes(ty, &by_type), bound);
    }

    /// A type of worker `id`'s signature at the instantiation `bound`, its
    /// row nodes at their whole values (`Worker.row_nodes`).
    pub fn signatureAt(self: *Program, id: WorkerId, ty: TypeId, bound: []const TypeId) Allocator.Error!TypeId {
        return try self.substitute(self.allocator, try self.rowNodesAsVariables(id, ty), bound);
    }

    /// The type `ty` of `module_index` is in the scope `env`.
    pub fn convertIn(self: *Program, module_index: ModuleIndex, ty: checked.CheckedTypeId, env: types.Env) Allocator.Error!TypeId {
        const positions = env.positions orelse return self.converter().convert(module_index, ty, env);
        const memo = &self.scope_conversions;
        if (memo.env != positions or memo.module != module_index) {
            memo.types.clearRetainingCapacity();
            memo.env = positions;
            memo.module = module_index;
        }
        if (memo.types.get(ty)) |known| return known;
        const converted = try self.converter().convert(module_index, ty, env);
        (try memo.types.getOrPut(self.allocator, ty)).value_ptr.* = converted;
        return converted;
    }

    /// The types the scheme variables of `callee` take at a call in the scope
    /// `env` of `site_module` (`boundVariablesIn`). Each row node takes the
    /// type at its position of the call's function type, or, when only the
    /// callee's requirements mention it, of what those are at the call, or the
    /// plain value (`fillRowNodes`).
    pub fn boundTypesIn(
        self: *Program,
        site_module: ModuleIndex,
        env: types.Env,
        callee: WorkerId,
        checked_subst: []const checked.CheckedTypeId,
        call_fn: ?TypeId,
    ) Allocator.Error![]TypeId {
        const captured = try self.allocator.alloc(Related, self.worker(callee).row_nodes.len);
        defer self.allocator.free(captured);
        const variables = try self.boundVariablesIn(site_module, env, callee, checked_subst, call_fn, captured);
        errdefer self.allocator.free(variables.bound);
        if (variables.recorded) try self.captureThroughTargetRequirements(callee, variables.bound, captured);
        try self.fillBoundRowNodes(callee, variables.bound, captured);
        return variables.bound;
    }

    /// Complete `bound`, the variables `boundVariablesIn` bound of `callee`,
    /// with its row nodes' values and its kind variables' storage.
    pub fn fillBoundRowNodes(self: *Program, callee: WorkerId, bound: []TypeId, captured: []const Related) Allocator.Error!void {
        try self.fillRowNodes(callee, bound, captured);
        try self.resolveKindSlots(self.worker(callee).kinds, bound);
    }

    /// What `boundVariablesIn` binds.
    pub const BoundVariables = struct {
        /// The scheme's variables, then a placeholder for each row node.
        bound: []TypeId,
        /// Whether checking recorded an instantiation at the call.
        recorded: bool,
    };

    /// The types the scheme variables of `callee` take at a call in the scope
    /// `env` of `site_module`: the checked substitution's, where an erroneous
    /// entry takes what the call's function type `call_fn` relates it to, or
    /// seals. `captured` receives the type at the position each of the
    /// callee's row nodes has in the call's function type. Caller frees.
    pub fn boundVariablesIn(
        self: *Program,
        site_module: ModuleIndex,
        env: types.Env,
        callee: WorkerId,
        checked_subst: []const checked.CheckedTypeId,
        call_fn: ?TypeId,
        captured: []Related,
    ) Allocator.Error!BoundVariables {
        const target = self.worker(callee).*;
        const subst = try self.keptSubstitution(callee, checked_subst);
        // A use the checker recorded no instantiation for (a platform's use
        // of a procedure the app provides) takes every variable from the
        // call's function type.
        const recorded = subst.len != 0;
        // The row nodes follow the variables.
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
        @memset(captured, .none);
        const related: []Related = if (call_fn) |actual| blk: {
            const formal = try self.store.intern(.{ .function = .{ .args = target.params, .ret = target.ret, .effectful = false } });
            break :blk try self.relateVariablesCapturing(self.allocator, &.{.{ formal, actual }}, target.scheme_vars.len, row_vars, target.row_nodes, captured);
        } else try self.allocator.alloc(Related, 0);
        defer self.allocator.free(related);
        // Without a recorded instantiation, a variable the function type
        // doesn't mention is one the target's own requirements fix.
        if (!recorded and related.len != 0) try self.relateThroughTargetRequirementsDefaulting(callee, related, captured);
        const site_types = self.module(site_module).types();
        for (bound, 0..) |*slot, index| {
            const ty = if (index < related.len) related[index].get() else null;
            if (row_vars[index] and ty != null) {
                // A field's kind variable takes the field's storage instead.
                slot.* = if (recorded and target.kinds.payloads.get(index) == null)
                    try self.rowVariableAt(ty.?, site_module, subst[index], env)
                else
                    ty.?;
                continue;
            }
            if (index >= first_node) {
                slot.* = try self.store.emptyRecord();
                continue;
            }
            if (recorded and site_types.payloadTag(subst[index]) != .err) {
                slot.* = try self.convertIn(site_module, subst[index], env);
                continue;
            }
            slot.* = ty orelse try self.converter().sealedScheme(target.module, target.scheme_vars[index]);
        }
        return .{ .bound = bound, .recorded = recorded };
    }

    /// Assert that this lowering may read the constant `const_ref` of
    /// `owner`: any constant of a module it emits, and only an exposed
    /// constant of another module, whose value is the only kind another
    /// unit's key covers (`boxy_interface.Digests.hashConsts`). A Debug
    /// compiler fails on any other read.
    pub fn assertConstReadable(self: *const Program, owner: *const types.ModuleView, const_ref: checked.ConstRef) void {
        if (!std.debug.runtime_safety or self.ownsModule(owner.index)) return;
        if (owner.view.exported_const_templates.lookupByConstRef(const_ref) != null) return;
        invariant("a lowering read a constant of another module that the module does not expose");
    }

    /// `templateScope` of the template `ref` names.
    pub fn templateRefScope(self: *Program, ref: checked_names.ProcedureTemplateRef) Allocator.Error!WorkerId {
        const view = self.moduleByKey(.{ .bytes = ref.artifact.bytes });
        return try self.templateScope(view.index, ref.template);
    }

    /// Queue the body of worker `id`, which a type table names, when only
    /// its scope was reached so far: a table is filled from the needs its
    /// worker's lowering declares.
    pub fn demandBody(self: *Program, id: WorkerId) Allocator.Error!void {
        const target = self.worker(id);
        if (target.queued or target.imported) return;
        switch (target.key) {
            .template => |template| switch (template.binding) {
                .generic => _ = try self.templateWorker(template.module, template.template),
                .list_int => |item| _ = try self.listIntTemplateWorker(template.module, template.template, item),
            },
            .adapter, .default, .lambda, .method_entry, .literal_thunk, .root_slot, .root_restore, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .callable_eval_entry, .inspect_use, .convert => {},
        }
    }

    /// `templateScopeWorker` of the template `ref` names.
    pub fn templateRefScopeWorker(self: *Program, ref: checked_names.ProcedureTemplateRef) Allocator.Error!WorkerId {
        const view = self.moduleByKey(.{ .bytes = ref.artifact.bytes });
        return try self.templateScopeWorker(view.index, ref.template);
    }

    /// The row nodes among `row_nodes`, the own ones of a lambda
    /// instantiated where it is constructed, that its body reads through
    /// their descriptors (caller frees). `own_bound` holds the types the
    /// construction gives the lambda's own variables and row nodes, over its
    /// creator's scope, whose variables take `outer_bound`; each one the
    /// returned nodes mention becomes its variable again.
    ///
    /// A row node whose whole value at the construction is the plain record
    /// or tag union its variables spell has nothing its own type does not
    /// say, so it is that type, at its fixed layout. The body reads any
    /// other, which a nominal type stands for, through its descriptor, and so
    /// each node that shares a variable with it or holds it or is held by it,
    /// whose types would otherwise disagree on what they share.
    fn keepOpenRowNodes(self: *Program, outer_bound: []const TypeId, row_nodes: []const RowNode, own_bound: []TypeId) Allocator.Error![]RowNode {
        const bound = try std.mem.concat(self.allocator, TypeId, &.{ outer_bound, own_bound });
        defer self.allocator.free(bound);
        const kept = try self.allocator.alloc(bool, row_nodes.len);
        defer self.allocator.free(kept);
        // The positions of its own scope each node mentions.
        const mentioned = try self.allocator.alloc(TypeVariables, row_nodes.len);
        defer self.allocator.free(mentioned);
        @memset(mentioned, .{});
        defer for (mentioned) |*positions| positions.deinit(self.allocator);
        var open: std.ArrayList(u32) = .empty;
        defer open.deinit(self.allocator);
        for (row_nodes, kept) |node, *keep| keep.* = try self.plainValue(node.ty, bound) != bound[node.index];
        if (std.mem.findScalar(bool, kept, true) == null) return &.{};
        for (row_nodes, kept, mentioned) |node, *keep, *positions| {
            try self.appendTypeVariables(self.allocator, node.ty, .positions, positions);
            try positions.add(self.allocator, node.index);
            if (keep.*) try open.appendSlice(self.allocator, positions.list.items);
        }
        while (open.pop()) |index| {
            if (index < outer_bound.len) continue;
            const slot = &own_bound[index - outer_bound.len];
            const variable = try self.store.variable(index);
            if (slot.* == variable) continue;
            slot.* = variable;
            for (kept, mentioned) |*keep, *positions| {
                if (keep.* or !positions.found.contains(index)) continue;
                keep.* = true;
                try open.appendSlice(self.allocator, positions.list.items);
            }
        }
        var result: std.ArrayList(RowNode) = .empty;
        errdefer result.deinit(self.allocator);
        for (row_nodes, kept) |node, keep| {
            if (keep) try result.append(self.allocator, node);
        }
        return try result.toOwnedSlice(self.allocator);
    }

    /// The erased-callable worker of a lambda or closure expression of the
    /// worker `outer`.
    pub fn lambdaWorker(
        self: *Program,
        outer_creator: WorkerId,
        lambda_expr: ExprId,
        captures: []const checked.CheckedCapture,
        capture_types: []const TypeId,
        fn_ty: TypeId,
        own_scheme: ?DeclaredScheme,
        own_bound: ?[]const TypeId,
    ) Allocator.Error!WorkerId {
        const outer = self.reuseOriginal(outer_creator);
        const outer_worker = self.worker(outer).*;
        // A lambda that checking gave a dispatch scope is a link of every
        // evidence and literal chain that reaches through it, even when the
        // scope quantifies nothing: an empty scope takes an empty entry, so
        // a chain depth names the same scope here as in checking.
        const own: ?LocalScheme = if (own_scheme) |declared| declared.scheme else null;
        const own_scope: RowScope = if (own_scheme) |declared| declared.scope else .{ .vars = &.{}, .row_nodes = &.{}, .kinds = .{}, .fn_ty = fn_ty };
        const empty_scope: ?LocalScheme = if (own == null and try self.localScope(outer_worker.module, lambda_expr) != null)
            .{ .scheme_vars = &.{}, .dictionaries = &.{}, .per_call = false }
        else
            null;
        const scope = own orelse empty_scope;
        const key: WorkerKey = .{ .lambda = .{ .module = outer_worker.module, .expr = lambda_expr, .outer = outer, .captured_scheme = if (own) |scheme| scheme.per_call == false and (try self.isLocalProc(outer_worker.module, lambda_expr)) else false } };
        if (self.worker_ids.get(key)) |existing| return existing;
        const scheme_vars = if (own_scope.vars.len != 0) try std.mem.concat(self.arena.allocator(), checked.CheckedTypeId, &.{ outer_worker.scheme_vars, own_scope.vars }) else outer_worker.scheme_vars;
        // A lambda binds each variable its creator's scope binds (an integer
        // list worker's item variable, or an instantiated lambda's own
        // variables), and, when it is instantiated where it is constructed,
        // its own variables to the construction's types: in its signature
        // and captures as in its body.
        var lambda_ty = fn_ty;
        const stored_capture_types = try self.arena.allocator().dupe(TypeId, capture_types);
        const stored_own_bound: []TypeId = if (own_bound) |types_at| blk: {
            const scheme = own orelse invariant("a lambda's own variables were bound without a scheme of its own");
            if (scheme.per_call or types_at.len != own_scope.vars.len) invariant("an instantiated lambda's bound types differ from its scheme");
            break :blk try self.arena.allocator().dupe(TypeId, types_at);
        } else &.{};
        const own_row_nodes = if (own_bound == null)
            try self.allocator.dupe(RowNode, own_scope.row_nodes)
        else
            try self.keepOpenRowNodes((try self.scopeEnv(outer)).bound, own_scope.row_nodes, stored_own_bound);
        defer self.allocator.free(own_row_nodes);
        {
            const bound = try self.allocator.alloc(TypeId, scheme_vars.len);
            defer self.allocator.free(bound);
            const outer_bound = (try self.scopeEnv(outer)).bound;
            if (outer_bound.len != outer_worker.scheme_vars.len) invariant("a worker's scope binds a different number of variables than it has");
            @memcpy(bound[0..outer_bound.len], outer_bound);
            for (bound[outer_bound.len..], outer_bound.len..) |*entry, index| entry.* = try self.store.variable(@intCast(index));
            @memcpy(bound[outer_bound.len..][0..stored_own_bound.len], stored_own_bound);
            const binds = for (bound, 0..) |entry, index| {
                if (entry != try self.store.variable(@intCast(index))) break true;
            } else false;
            if (binds) {
                lambda_ty = try self.substitute(self.allocator, fn_ty, bound);
                for (stored_capture_types) |*capture_ty| capture_ty.* = try self.substitute(self.allocator, capture_ty.*, bound);
                for (own_row_nodes) |*node| node.ty = try self.substitute(self.allocator, node.ty, bound);
            }
        }
        const signature = switch (self.store.get(lambda_ty)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a lambda's type is not a function type"),
        };
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = try self.workerIdentity(key);
        // A local procedure only direct calls reach is an ordinary
        // procedure; every other lambda is an erased worker.
        const direct = try self.directCallsOnly(outer_worker.module, lambda_expr);
        if (direct and key.lambda.captured_scheme) invariant("a local procedure only direct calls reach has a stored function value");
        const abi: LIR.ProcAbi = if (direct) .roc else .erased_record;
        // A lambda of an imported worker is that worker's object's.
        const imported = outer_worker.imported;
        const proc = if (imported) try self.addImportedProc(identity, outer_worker.module, abi) else try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = LIR.EmissionUnit.module(@backingInt(outer_worker.module)),
            .args = .empty(),
            .ret_layout = .zst,
            .abi = abi,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = outer_worker.module,
            .scheme_vars = scheme_vars,
            .row_nodes = if (own_row_nodes.len != 0) try std.mem.concat(self.arena.allocator(), RowNode, &.{ outer_worker.row_nodes, own_row_nodes }) else outer_worker.row_nodes,
            .generic_row_nodes = if (own_row_nodes.len != 0) try std.mem.concat(self.arena.allocator(), RowNode, &.{ outer_worker.generic_row_nodes, own_scope.row_nodes }) else outer_worker.generic_row_nodes,
            .list_int = outer_worker.list_int,
            .own_bound = stored_own_bound,
            .dictionary_params = &.{},
            .params = try self.arena.allocator().dupe(TypeId, self.store.span(signature.args)),
            .ret = signature.ret,
            .captures = try self.arena.allocator().dupe(checked.CheckedCapture, captures),
            .capture_types = stored_capture_types,
            .direct = direct,
            .dict_scopes = if (scope) |scheme| try std.mem.concat(self.arena.allocator(), []const u32, &.{ &.{scheme.dictionaries}, outer_worker.dict_scopes }) else outer_worker.dict_scopes,
            .dict_scope_params = if (scope) |scheme| try std.mem.concat(self.arena.allocator(), []const static_dispatch.EvidenceParamRecord, &.{ &.{scheme.params}, outer_worker.dict_scope_params }) else outer_worker.dict_scope_params,
            .own_descs = if (own) |scheme| (if (scheme.per_call) @intCast(own_scope.vars.len) else 0) else 0,
            .own_dicts = if (own) |scheme| (if (scheme.per_call) @intCast(scheme.dictionaries.len) else 0) else 0,
            .literal_scopes = if (scope) |scheme| try std.mem.concat(self.arena.allocator(), []const checked.LiteralRequirement, &.{ &.{scheme.literal_requirements}, outer_worker.literal_scopes }) else outer_worker.literal_scopes,
            .own_literals = if (own) |scheme| (if (scheme.per_call) @intCast(scheme.literal_requirements.len) else 0) else 0,
            .imported = imported,
            .lowered = imported,
            .queued = imported,
        });
        // The lambda's scope extends its creator's, which it reads through
        // its creator's table when the creator has one.
        const created = &self.workers.items[@backingInt(id)];
        var counts: Tables.InputCounts = .{ .descs = @intCast(created.scheme_vars.len) };
        for (created.dict_scopes) |dicts| counts.dicts += @intCast(dicts.len);
        for (created.literal_scopes) |literals| counts.literals += @intCast(literals.len);
        const creator = self.inputLayout(outer);
        const inherited = creator.scopeCounts();
        if (inherited.descs > counts.descs or inherited.dicts > counts.dicts or inherited.literals > counts.literals) invariant("a lambda's scope does not extend its creator's");
        created.lambda_layout = .{
            .scope_table = creator.inputCount() != 0,
            .inherited = inherited,
            .own = .{ .descs = counts.descs - inherited.descs, .dicts = counts.dicts - inherited.dicts, .literals = counts.literals - inherited.literals },
        };
        try self.worker_ids.put(self.allocator, key, id);
        if (!imported) try self.worklist.append(self.allocator, id);
        return id;
    }

    /// The worker a reuse variant (`reuseVariant`) varies, or `id` itself:
    /// the lambdas and adapters of a variant's body are those of the
    /// procedure it varies, whose scope and tables are the variant's.
    pub fn reuseOriginal(self: *Program, id: WorkerId) WorkerId {
        var original = self.worker(id).key;
        switch (original) {
            .lambda => |*lambda| {
                if (lambda.reuse == .none) return id;
                lambda.reuse = .none;
            },
            .template => |*template| {
                if (template.reuse == .none) return id;
                template.reuse = .none;
            },
            .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => return id,
        }
        return self.worker_ids.get(original) orelse invariant("a reuse variant's original worker is missing");
    }

    /// Whether a direct call of worker `callee` in result position may hand
    /// it an erased worker's reuse allocation (design.md "Function Values"):
    /// `callee` is a local procedure only direct calls reach, or the
    /// template of a top-level procedure this lowering defines.
    pub fn takesReuse(self: *Program, callee: WorkerId) bool {
        const callee_worker = self.worker(callee);
        return switch (callee_worker.key) {
            .lambda => callee_worker.direct,
            .template => !callee_worker.imported,
            .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => false,
        };
    }

    /// The variant of `callee`, a worker `takesReuse` accepts, that receives
    /// an erased-callable allocation of kind `reuse` as its last argument,
    /// which its body's first packing of that kind repacks (design.md
    /// "Destination-Passing Results and Allocation Reuse").
    pub fn reuseVariant(self: *Program, callee: WorkerId, reuse: ReuseKind) Allocator.Error!WorkerId {
        const original = self.worker(callee).*;
        // The caller is lowered here, and `takesReuse` accepts only workers
        // this lowering defines.
        if (original.imported) invariant("a reuse variant was asked of an imported worker");
        var key = original.key;
        switch (key) {
            .lambda => |*lambda| {
                if (!original.direct) invariant("a reuse variant was asked of a lambda that is not a direct local procedure");
                lambda.reuse = reuse;
            },
            .template => |*template| template.reuse = reuse,
            .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a reuse variant was asked of a worker that is no local procedure"),
        }
        if (self.worker_ids.get(key)) |existing| return existing;
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = try self.workerIdentity(key);
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = LIR.EmissionUnit.module(@backingInt(original.module)),
            .args = .empty(),
            .ret_layout = .zst,
            .abi = .roc,
        }, base.SourceLoc.none);
        var variant = original;
        variant.key = key;
        variant.proc = proc;
        variant.lowered = false;
        variant.queued = false;
        variant.needs = null;
        try self.workers.append(self.allocator, variant);
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        return id;
    }

    /// Whether worker `id`'s result is an iterator, `Iter` or `Stream`: the
    /// value a `for` loop's iterable call produces.
    pub fn returnsIterator(self: *Program, id: WorkerId) bool {
        const ret = self.store.get(self.worker(id).ret);
        if (ret != .nominal) return false;
        const builtin = ret.nominal.builtin orelse return false;
        return builtin == .iter or builtin == .stream;
    }

    /// The step slot variant of `callee` (design.md "Loop Step Slots"): the
    /// variant receiving a loop's step slot as its last argument, which the
    /// packing of its result's step closure fills. Null when it has none: a
    /// worker `takesReuse` refuses, or an imported template whose object
    /// publishes no such variant.
    pub fn slotVariant(self: *Program, callee: WorkerId) Allocator.Error!?WorkerId {
        const original = self.worker(callee).*;
        if (!original.imported) {
            if (!self.takesReuse(callee)) return null;
            return try self.reuseVariant(callee, .slot);
        }
        var key = original.key;
        switch (key) {
            .template => |*template| template.reuse = .slot,
            .lambda, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => return null,
        }
        if (self.worker_ids.get(key)) |existing| return existing;
        const unit = self.moduleUnit() orelse invariant("an imported worker outside a module unit");
        const identity = try self.workerIdentity(key);
        const interface = unit.imports.get(identity) orelse return null;
        // A variant whose body fills no slot takes none.
        if (interface.slot_fills.len == 0) return null;
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        var variant = original;
        variant.key = key;
        variant.proc = try self.addImportedProc(identity, original.module, .roc);
        variant.needs = null;
        variant.slot_fills = .empty;
        variant.lowered = true;
        variant.queued = true;
        try self.workers.append(self.allocator, variant);
        try self.worker_ids.put(self.allocator, key, id);
        try self.declareImportedTemplateSignature(id);
        // The slot follows the explicit arguments and the table.
        const store = &self.result.store;
        const declared = store.getLocalSpan(store.getProcSpecImmediate(variant.proc).args);
        var args: std.ArrayList(LIR.LocalId) = .empty;
        defer args.deinit(self.allocator);
        for (0..collections.GuardedList.borrowLen(declared)) |index| try args.append(self.allocator, collections.GuardedList.at(declared, index));
        try args.append(self.allocator, try store.addLocal(.{ .layout_idx = try self.result.layouts.insertErasedCallable() }));
        store.getProcSpecPtr(variant.proc).args = try store.addLocalSpan(args.items);
        self.bindImportedInterface(id);
        try self.decodeSlotFills(id, interface.slot_fills);
        return id;
    }

    /// The fills slot variant `id`'s object publishes (`encodeSlotFills`).
    fn decodeSlotFills(self: *Program, id: WorkerId, words: []const u32) Allocator.Error!void {
        const arena = self.arena.allocator();
        var fills: std.ArrayList(SlotFill) = .empty;
        var at: usize = 0;
        while (at < words.len) {
            switch (words[at]) {
                0 => {
                    try fills.append(arena, .{ .bytes = words[at + 1] });
                    at += 2;
                },
                1 => {
                    const count = words[at + 1];
                    const tables = try arena.dupe(u32, words[at + 2 ..][0..count]);
                    try fills.append(arena, .{ .desc = .{ .tables = tables, .word = words[at + 2 + count] } });
                    at += 3 + count;
                },
                else => invariant("a published step slot fill has an unknown kind"),
            }
        }
        self.worker(id).slot_fills = fills;
    }

    /// The fills of slot variant `id` as its object publishes them: each
    /// hand-on followed to its callee's fills, a descriptor reached through
    /// a table word as a path from the variant's own table, and one reached
    /// through a static table as the size it is (`SlotFill`). Every worker
    /// is lowered and every table filled. Caller frees.
    pub fn encodeSlotFills(self: *Program, allocator: Allocator, id: WorkerId) Allocator.Error![]u32 {
        var flat: std.ArrayList(SlotFill) = .empty;
        defer flat.deinit(self.allocator);
        try self.flatSlotFills(id, &flat);
        var words: std.ArrayList(u32) = .empty;
        errdefer words.deinit(allocator);
        for (flat.items) |fill| switch (fill) {
            .bytes => |bytes| try words.appendSlice(allocator, &.{ 0, bytes }),
            .desc => |desc| {
                try words.appendSlice(allocator, &.{ 1, @intCast(desc.tables.len) });
                try words.appendSlice(allocator, desc.tables);
                try words.append(allocator, desc.word);
            },
            .via => unreachable, // `flatSlotFills` follows every hand-on
        };
        return try words.toOwnedSlice(allocator);
    }

    /// Append the fills of slot variant `id` to `out` with every hand-on
    /// followed. A hand-on that reaches a variant already being followed
    /// adds nothing: that variant's own fills are its path's.
    fn flatSlotFills(self: *Program, id: WorkerId, out: *std.ArrayList(SlotFill)) Allocator.Error!void {
        if (self.worker(id).slot_fills_visiting) return;
        self.worker(id).slot_fills_visiting = true;
        defer self.worker(id).slot_fills_visiting = false;
        var index: usize = 0;
        while (index < self.worker(id).slot_fills.items.len) : (index += 1) {
            const fill = self.worker(id).slot_fills.items[index];
            switch (fill) {
                .bytes, .desc => try out.append(self.allocator, fill),
                .via => |via| {
                    var inner: std.ArrayList(SlotFill) = .empty;
                    defer inner.deinit(self.allocator);
                    try self.flatSlotFills(via.callee, &inner);
                    for (inner.items) |inner_fill| switch (inner_fill) {
                        .bytes => try out.append(self.allocator, inner_fill),
                        .desc => |desc| switch (via.table) {
                            .none => invariant("a slot variant without a table fills its slot through a descriptor"),
                            .word => |word| try out.append(self.allocator, .{ .desc = .{
                                .tables = try std.mem.concat(self.arena.allocator(), u32, &.{ &.{word}, desc.tables }),
                                .word = desc.word,
                            } }),
                            .static => |table| try out.append(self.allocator, .{ .bytes = try self.slotDescBytes(table, desc.tables, desc.word) }),
                        },
                        .via => unreachable, // `flatSlotFills` follows every hand-on
                    };
                },
            }
        }
    }

    /// The bytes of the capture record whose descriptor is word `word` of
    /// the table reached from the static table `table` through the table
    /// words `tables`.
    fn slotDescBytes(self: *Program, table: u32, tables: []const u32, word: u32) Allocator.Error!u32 {
        var node = table;
        for (tables) |index| node = switch (try self.tableWordAt(node, index)) {
            .table => |next| next,
            .desc, .scoped_desc, .callable, .node, .zero, .int => invariant("a step slot's table path reads a word that is no table"),
        };
        return switch (try self.tableWordAt(node, word)) {
            .node => |desc| self.static_descs.argsDescSize(desc),
            .desc, .scoped_desc, .callable, .table, .zero, .int => invariant("a step slot's capture descriptor word is no argument-record descriptor"),
        };
    }

    /// Word `index` of the filled static table `table`, evaluated again
    /// from its worker's needs at its inputs, as `fillTable` evaluated it.
    fn tableWordAt(self: *Program, table: u32, index: u32) Allocator.Error!StaticDescs.CaptureWord {
        const record = self.static_descs.tableRecord(table);
        const needs = self.worker(record.worker).needs orelse invariant("a filled type table's worker has no needs");
        if (index < needs.input_count) return record.inputs[index];
        var evaluation = Tables.Evaluation.init(self, .{ .needs = &needs }, record.inputs, self.inputLayout(record.worker), .{ .table = table });
        defer evaluation.deinit();
        return try evaluation.word(needs.slots[index - needs.input_count]);
    }

    /// The capture bytes slot variant `id` called with the static table
    /// `table` (null when it takes none) needs: the most any of its fills
    /// needs, the hot-reload header excluded.
    fn slotBytes(self: *Program, id: WorkerId, table: ?u32) Allocator.Error!u32 {
        if (self.worker(id).slot_fills_visiting) return 0;
        self.worker(id).slot_fills_visiting = true;
        defer self.worker(id).slot_fills_visiting = false;
        var most: u32 = 0;
        var index: usize = 0;
        while (index < self.worker(id).slot_fills.items.len) : (index += 1) {
            const bytes = switch (self.worker(id).slot_fills.items[index]) {
                .bytes => |bytes| bytes,
                .desc => |desc| try self.slotDescBytes(table orelse invariant("a slot variant without a table fills its slot through a descriptor"), desc.tables, desc.word),
                .via => |via| try self.slotBytes(via.callee, switch (via.table) {
                    .none => null,
                    .word => |word| switch (try self.tableWordAt(table orelse invariant("a slot variant without a table hands its slot on through a table word"), word)) {
                        .table => |next| next,
                        .desc, .scoped_desc, .callable, .node, .zero, .int => invariant("a step slot's hand-on table word is no table"),
                    },
                    .static => |static| static,
                }),
            };
            most = @max(most, bytes);
        }
        return most;
    }

    /// Fill in each step slot's capacity (design.md "Loop Step Slots"): the
    /// most capture bytes any fill of its callee needs at the callee's table,
    /// with the hot-reload header, written into the `erased_slot` row in
    /// place. Every worker is lowered and every table filled.
    pub fn fillStepSlots(self: *Program) Allocator.Error!void {
        const store = &self.result.store;
        for (self.step_slots.items) |site| {
            const bytes = try self.slotBytes(site.callee, switch (site.table) {
                .none => null,
                .static => |table| table,
                .word => invariant("a loop handed a step slot to a call whose table reads its inputs"),
            });
            const capacity: u32 = if (bytes == 0) 0 else self.result.erased_capture_prefix + bytes;
            store.replaceStmtRow(store.getCFStmt(site.stmt).dyn.data, .{ .erased_slot = .{ .capacity = capacity } });
        }
    }

    /// The type an open tag row's variable takes at a use whose own row leaves
    /// it `remainder` and whose recorded instantiation of it is `instance`,
    /// read in the scope `env` of `site_module`. The remainder omits every tag
    /// the open row names, but the instance can list one of them again: a
    /// composed `?` row's tail can be a method's error row that repeats a tag
    /// the row names. The variable's other occurrences, such as that method's
    /// requirement, need every tag of its instance (design.md "Row Joins").
    pub fn rowVariableAt(self: *Program, remainder: TypeId, site_module: ModuleIndex, instance: checked.CheckedTypeId, env: types.Env) Allocator.Error!TypeId {
        // Checking left an erroneous instance no tags to add.
        if (self.module(site_module).types().payloadTag(instance) == .err) return remainder;
        return try self.rowWithTagsOf(remainder, try self.convertIn(site_module, instance, env));
    }

    /// The tag row `row` with every tag of the tag row `other` that it does
    /// not list. A label in both is one tag (design.md "Row Union
    /// Normalization").
    fn rowWithTagsOf(self: *Program, row: TypeId, other: TypeId) Allocator.Error!TypeId {
        // The instance usually repeats no tag, and is the remainder itself.
        if (row == other) return row;
        const store = &self.store;
        const own_tags: []const types.Tag, const own_ext: ?TypeId = switch (store.get(row)) {
            .tag_union => |tag_union| .{ store.tagSpan(tag_union.tags), tag_union.ext },
            // A caller's own row variable lists no tag and ends the row.
            .variable => .{ &.{}, row },
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function => invariant("a tag row's remainder is not a tag row"),
        };
        const other_tags = switch (store.get(other)) {
            .tag_union => |tag_union| store.tagSpan(tag_union.tags),
            // A caller's own row variable lists no tag.
            .variable => return row,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function => invariant("a row variable's checked instance is not a tag row"),
        };
        var tags: std.ArrayList(types.TagInput) = .empty;
        defer tags.deinit(self.allocator);
        try tags.ensureTotalCapacityPrecise(self.allocator, own_tags.len + other_tags.len);
        for ([_][]const types.Tag{ own_tags, other_tags }) |listed| {
            for (listed) |tag| tags.appendAssumeCapacity(.{ .name = tag.name, .payloads = store.span(tag.payloads) });
        }
        try mergeSortedRow(types.TagInput, self.allocator, store, &tags, own_tags.len);
        if (tags.items.len == own_tags.len) return row;
        return try store.intern(.{ .tag_union = .{ .tags = tags.items, .ext = own_ext } });
    }

    /// Bool's tags: the tag union `[False, True]` it is.
    pub fn boolUnion(self: *Program) Allocator.Error!TypeId {
        return try self.store.intern(.{ .tag_union = .{ .tags = &.{
            .{ .name = try self.store.internName("False"), .payloads = &.{} },
            .{ .name = try self.store.internName("True"), .payloads = &.{} },
        }, .ext = null } });
    }

    /// The relation of `relateVariablesAll`, leaving variables the types do
    /// not relate null.
    pub fn relateVariablesPartial(self: *Program, allocator: Allocator, roots: []const [2]TypeId, count: usize) Allocator.Error![]Related {
        return try self.relateVariablesRows(allocator, roots, count, null);
    }

    /// `relateVariablesPartial`, also marking in `row_vars` each variable
    /// related as an open tag row's remainder: the actual row's tags the open
    /// row does not name (design.md "Row Joins", `.boxy`).
    pub fn relateVariablesRows(self: *Program, allocator: Allocator, roots: []const [2]TypeId, count: usize, row_vars: ?[]bool) Allocator.Error![]Related {
        return try self.relateVariablesCapturing(allocator, roots, count, row_vars, &.{}, null);
    }

    /// `relateVariablesRows`, also recording in `captured` the actual type
    /// at each of `row_nodes`' positions, as a whole: a nominal type stays
    /// that nominal type (`Worker.row_nodes`).
    pub fn relateVariablesCapturing(self: *Program, allocator: Allocator, roots: []const [2]TypeId, count: usize, row_vars: ?[]bool, row_nodes: []const RowNode, captured: ?[]Related) Allocator.Error![]Related {
        return try self.relateVariablesAgreeing(allocator, roots, count, row_vars, row_nodes, captured, null, .checked, .{}) orelse
            invariant("a use's type does not relate to the type it uses, which checking relates");
    }

    /// What is known of two types `relateVariablesAgreeing` relates.
    const Relation = enum {
        /// Checking relates them, so they are not apart.
        checked,
        /// One is the type of a method taken by its name, which checking may
        /// never have related to the other: they may be apart anywhere.
        by_name,
    };

    /// Two types a walk over types in step visits together.
    const TypePairKey = struct { left: TypeId, right: TypeId };

    /// `relateVariablesCapturing`, also recording in `agreements` each
    /// variable the types relate at a second position to a different type:
    /// the pair of the two types it is related to, which a well-typed
    /// relation makes equal, is appended. A placeholder of `unresolved` on the
    /// actual side is read as its record or tag union where the formal side
    /// has parts. Null when the types are apart: at some position they are
    /// functions of different arity, tuples of different length, or different
    /// nominal types, so no instantiation makes them equal. Only a relation
    /// checking never made (`Relation.by_name`) is apart.
    ///
    /// Positions are visited left to right, and a variable, a field kind, and
    /// a row node each keep the type of their first position. Relating one
    /// pair of types again would relate nothing further, so each pair is
    /// related once, however many positions of the roots share it.
    fn relateVariablesAgreeing(self: *Program, allocator: Allocator, roots: []const [2]TypeId, count: usize, row_vars: ?[]bool, row_nodes: []const RowNode, captured: ?[]Related, agreements: ?*std.ArrayList([2]TypeId), relation: Relation, unresolved: UnresolvedRowNodes) Allocator.Error!?[]Related {
        const store = &self.store;
        const bound = try allocator.alloc(Related, count);
        defer allocator.free(bound);
        @memset(bound, .none);
        var pending: std.ArrayList([2]TypeId) = .empty;
        defer pending.deinit(allocator);
        // The pairs related so far whose formal type has components.
        var seen: std.AutoHashMapUnmanaged(TypePairKey, void) = .empty;
        defer seen.deinit(allocator);
        try pending.appendSlice(allocator, roots);
        std.mem.reverse([2]TypeId, pending.items);
        var by_type = try RowNodeIndex.init(allocator, row_nodes);
        defer by_type.deinit(allocator);
        if (std.debug.runtime_safety) for (row_nodes) |node| std.debug.assert(!store.isBindingFree(node.ty));
        while (pending.pop()) |pair| {
            // Neither a variable nor a row node is below such a type, so it
            // is walked only for a position where the two could be apart.
            if (store.isBindingFree(pair[0])) switch (relation) {
                .checked => continue,
                .by_name => if (pair[0] == pair[1]) continue,
            };
            if (captured) |out| {
                var position = by_type.first(pair[0]);
                while (position) |at| : (position = by_type.after(at)) {
                    if (out[at] == .none) out[at] = .some(pair[1]);
                }
            }
            const formal = store.get(pair[0]);
            if (formal == .variable) {
                if (bound[formal.variable].get()) |first| {
                    if (agreements) |out| if (first != pair[1]) try out.append(allocator, .{ first, pair[1] });
                } else bound[formal.variable] = .some(pair[1]);
                continue;
            }
            if ((try seen.getOrPut(allocator, .{ .left = pair[0], .right = pair[1] })).found_existing) continue;
            if (@import("builtin").is_test) self.test_type_pairs += 1;
            const start = pending.items.len;
            // The stack pops the last pair pushed first.
            defer std.mem.reverse([2]TypeId, pending.items[start..]);
            const other = store.get(pair[1]);
            if (std.meta.activeTag(formal) != std.meta.activeTag(other)) {
                // A nominal shares its backing's representation: relate a
                // structural position through the other side's backing.
                if (other == .nominal and other.nominal.has_backing and formal != .nominal) {
                    try pending.append(allocator, .{ pair[0], try self.converter().backing(pair[1]) });
                } else if (formal == .nominal and formal.nominal.has_backing and other != .nominal) {
                    try pending.append(allocator, .{ try self.converter().backing(pair[0]), pair[1] });
                } else if (formal == .tag_union and other == .primitive and other.primitive == .bool) {
                    // Bool is the tag union `[False, True]`.
                    try pending.append(allocator, .{ pair[0], try self.boolUnion() });
                } else if (other == .variable) {
                    if (unresolved.structureOf(other.variable)) |structure| try pending.append(allocator, .{ pair[0], structure });
                }
                continue;
            }
            switch (formal) {
                .list => |elem| try pending.append(allocator, .{ elem, other.list }),
                .box => |payload| try pending.append(allocator, .{ payload, other.box }),
                .tuple => |items| {
                    const own = store.span(items);
                    const others = store.span(other.tuple);
                    if (own.len != others.len) return null;
                    for (own, others) |a, b| try pending.append(allocator, .{ a, b });
                },
                .function => |function| {
                    const own = store.span(function.args);
                    const others = store.span(other.function.args);
                    if (own.len != others.len) return null;
                    for (own, others) |a, b| try pending.append(allocator, .{ a, b });
                    try pending.append(allocator, .{ function.ret, other.function.ret });
                },
                .nominal => |nominal| {
                    if (!std.meta.eql(nominal.decl, other.nominal.decl)) return null;
                    for (store.nominalArgs(nominal), store.nominalArgs(other.nominal)) |a, b| try pending.append(allocator, .{ a, b });
                },
                .record => |record| {
                    var residual: std.ArrayList(types.Field) = .empty;
                    defer residual.deinit(allocator);
                    for (store.fieldSpan(other.record.fields)) |candidate| {
                        var named = false;
                        for (store.fieldSpan(record.fields)) |field| {
                            if (candidate.name == field.name) {
                                named = true;
                                try pending.append(allocator, .{ field.ty, candidate.ty });
                                // A kind variable takes the field's storage
                                // on the other side.
                                if (field.kind == .variable_slot) {
                                    if (bound[field.slot_variable] == .none) bound[field.slot_variable] = .some(try self.layouts.fieldStorage(candidate));
                                    if (row_vars) |marks| {
                                        if (field.slot_variable < marks.len) marks[field.slot_variable] = true;
                                    }
                                }
                            }
                        }
                        if (!named) try residual.append(allocator, candidate);
                    }
                    if (record.ext.get()) |ext| {
                        const remainder = if (residual.items.len == 0)
                            other.record.ext.get() orelse try store.emptyRecord()
                        else
                            try store.intern(.{ .record = .{ .fields = residual.items, .ext = other.record.ext.get() } });
                        try pending.append(allocator, .{ ext, remainder });
                    }
                    if (record.declared.get() != null and other.record.declared.get() != null) {
                        for (store.paddingTypes(record), store.paddingTypes(other.record)) |a, b| try pending.append(allocator, .{ a, b });
                    }
                },
                .tag_union => |tag_union| {
                    var residual: std.ArrayList(types.TagInput) = .empty;
                    defer residual.deinit(allocator);
                    const actual = other.tag_union;
                    for (store.tagSpan(actual.tags)) |candidate| {
                        var named = false;
                        for (store.tagSpan(tag_union.tags)) |tag| {
                            if (candidate.name == tag.name and candidate.payloads.len == tag.payloads.len) {
                                named = true;
                                for (store.span(tag.payloads), store.span(candidate.payloads)) |a, b| try pending.append(allocator, .{ a, b });
                            }
                        }
                        if (!named) try residual.append(allocator, .{ .name = candidate.name, .payloads = store.span(candidate.payloads) });
                    }
                    // An open formal row's remainder is the actual row's
                    // tags it does not name.
                    if (tag_union.ext) |ext| {
                        if (row_vars) |marks| switch (store.get(ext)) {
                            .variable => |index| if (index < marks.len) {
                                marks[index] = true;
                            },
                            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => {},
                        };
                        const remainder = if (residual.items.len == 0 and actual.ext != null)
                            actual.ext.?
                        else
                            try store.intern(.{ .tag_union = .{ .tags = residual.items, .ext = actual.ext } });
                        try pending.append(allocator, .{ ext, remainder });
                    }
                },
                .primitive, .empty_record, .variable => {},
            }
        }
        return try allocator.dupe(Related, bound);
    }

    /// The kind variables among `count` scheme variables that the types
    /// `roots` over those variables mention (design.md "Field Kinds"). A
    /// kind variable's scheme relates it to one field, so to one value type.
    pub fn schemeKinds(self: *Program, roots: []const TypeId, count: usize) Allocator.Error!SchemeKinds {
        const arena = self.arena.allocator();
        var payloads = try collections.OptionalIndexColumn(TypeId).initFilled(arena, count);
        var found: std.ArrayList(u32) = .empty;
        defer found.deinit(self.allocator);
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(self.allocator);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        try pending.appendSlice(self.allocator, roots);
        while (pending.pop()) |ty| {
            if ((try seen.getOrPut(self.allocator, ty)).found_existing) continue;
            switch (self.store.get(ty)) {
                .record => |record| {
                    for (self.store.fieldSpan(record.fields)) |field| {
                        if (field.kind == .variable_slot and !payloads.isPresent(field.slot_variable)) {
                            payloads.set(field.slot_variable, field.ty);
                            try found.append(self.allocator, field.slot_variable);
                        }
                        try pending.append(self.allocator, field.ty);
                    }
                    if (record.ext.get()) |ext| try pending.append(self.allocator, ext);
                    try pending.appendSlice(self.allocator, self.store.paddingTypes(record));
                },
                .tuple => |items| try pending.appendSlice(self.allocator, self.store.span(items)),
                .tag_union => |tag_union| {
                    for (self.store.tagSpan(tag_union.tags)) |tag| try pending.appendSlice(self.allocator, self.store.span(tag.payloads));
                    if (tag_union.ext) |ext| try pending.append(self.allocator, ext);
                },
                .list => |elem| try pending.append(self.allocator, elem),
                .box => |payload| try pending.append(self.allocator, payload),
                .nominal => |nominal| try pending.appendSlice(self.allocator, self.store.nominalArgs(nominal)),
                .function => |function| {
                    try pending.appendSlice(self.allocator, self.store.span(function.args));
                    try pending.append(self.allocator, function.ret);
                },
                .primitive, .empty_record, .variable => {},
            }
        }
        // A kind whose value type mentions another comes after it.
        const order = try arena.alloc(u32, found.items.len);
        var placed: usize = 0;
        const done = try self.allocator.alloc(bool, count);
        defer self.allocator.free(done);
        @memset(done, false);
        while (placed < order.len) {
            const before = placed;
            for (found.items) |index| {
                if (done[index]) continue;
                const nested = try self.kindsMentioned(payloads.get(index).?, payloads.len());
                defer self.allocator.free(nested);
                const ready = for (nested) |other| {
                    if (!done[other]) break false;
                } else true;
                if (!ready) continue;
                done[index] = true;
                order[placed] = index;
                placed += 1;
            }
            if (placed == before) invariant("a field kind's value type mentions the kind itself, as no finite type does");
        }
        return .{ .payloads = payloads.view(), .order = order };
    }

    /// The kind variables `root` mentions.
    fn kindsMentioned(self: *Program, root: TypeId, count: usize) Allocator.Error![]u32 {
        if (self.store.isClosed(root)) return try self.allocator.alloc(u32, 0);
        const nested = try self.schemeKinds(&.{root}, count);
        return try self.allocator.dupe(u32, nested.order);
    }

    /// Turn each kind variable's binding in `bound` into the field's storage:
    /// the value type for a required kind, or for a kind nothing committed,
    /// which every strategy commits to `required`; the presence slot over it
    /// for an optional kind. A binding that already is a storage, or a
    /// variable of the enclosing scope, stays.
    pub fn resolveKindSlots(self: *Program, kinds: SchemeKinds, bound: []TypeId) Allocator.Error!void {
        for (kinds.order) |index| {
            const payload = kinds.payloads.get(index).?;
            if (self.store.committedKindOf(bound[index])) |kind| {
                const value = try self.substitute(self.allocator, payload, bound);
                bound[index] = switch (kind) {
                    .required => value,
                    .optional => try self.layouts.presenceSlot(value),
                };
            } else if (bound[index] == try self.store.emptyTagUnion()) {
                bound[index] = try self.substitute(self.allocator, payload, bound);
            }
        }
    }

    /// The indices of the variables `root`'s representation reads. A function
    /// type's variables are not among them: every function value is an erased
    /// callable.
    pub fn representationVariables(self: *Program, allocator: Allocator, root: TypeId) Allocator.Error![]const u32 {
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(allocator);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(allocator);
        var found: std.ArrayList(u32) = .empty;
        errdefer found.deinit(allocator);
        try pending.append(allocator, root);
        while (pending.pop()) |ty| {
            if ((try seen.getOrPut(allocator, ty)).found_existing) continue;
            switch (self.store.get(ty)) {
                .variable => |index| try found.append(allocator, index),
                .record => |record| {
                    for (self.store.fieldSpan(record.fields)) |field| {
                        if (field.kind == .variable_slot) try found.append(allocator, field.slot_variable);
                        try pending.append(allocator, field.ty);
                    }
                    if (record.ext) |ext| try pending.append(allocator, ext);
                    try pending.appendSlice(allocator, self.store.paddingTypes(record));
                },
                .tuple => |items| try pending.appendSlice(allocator, self.store.span(items)),
                .tag_union => |tag_union| {
                    for (self.store.tagSpan(tag_union.tags)) |tag| try pending.appendSlice(allocator, self.store.span(tag.payloads));
                    if (tag_union.ext) |ext| try pending.append(allocator, ext);
                },
                .list => |elem| try pending.append(allocator, elem),
                .box => |payload| try pending.append(allocator, payload),
                .nominal => |nominal| try pending.appendSlice(allocator, self.store.nominalArgs(nominal)),
                .primitive, .empty_record, .function => {},
            }
        }
        return try found.toOwnedSlice(allocator);
    }

    /// `ty` with each variable `i` replaced by `bound[i]`. A row whose
    /// remainder becomes a row takes that row's tags.
    pub fn substitute(self: *Program, allocator: Allocator, root: TypeId, bound: []const TypeId) Allocator.Error!TypeId {
        return try self.rewriteType(allocator, root, .{ .dense = bound }, null);
    }

    /// `substitute` with the variables bound by `bindings`.
    pub fn substituteIn(self: *Program, allocator: Allocator, root: TypeId, bindings: Bindings) Allocator.Error!TypeId {
        return try self.rewriteType(allocator, root, bindings, null);
    }

    /// `substituteRepresentation` with the variables bound by `bindings`.
    pub fn substituteRepresentationIn(self: *Program, allocator: Allocator, root: TypeId, bindings: Bindings) Allocator.Error!TypeId {
        return try self.rewriteType(allocator, root, bindings, try self.anyFunction());
    }

    /// The variables a type mentions, as nodes or as fields' kinds, with
    /// the types walked to find them.
    pub const TypeVariables = struct {
        seen: collections.DenseMapUnmanaged(TypeId, void) = .empty,
        found: collections.DenseMapUnmanaged(u32, void) = .empty,
        /// In the order first found.
        list: std.ArrayList(u32) = .empty,

        pub fn deinit(self: *TypeVariables, allocator: Allocator) void {
            self.seen.deinit(allocator);
            self.found.deinit(allocator);
            self.list.deinit(allocator);
        }

        fn add(self: *TypeVariables, allocator: Allocator, index: u32) Allocator.Error!void {
            if ((try self.found.getOrPut(allocator, index)).found_existing) return;
            try self.list.append(allocator, index);
        }
    };

    /// What `appendTypeVariables` finds in a type.
    pub const Mentions = enum {
        /// Each variable.
        variables,
        /// Each variable its representation depends on. A function type's
        /// arguments and result are not walked: its values are erased
        /// callables whatever they are (`substituteRepresentation`).
        representation,
        /// Each variable, and the position of each named row node
        /// (`Store.tailNode`).
        positions,
    };

    /// Add to `out` what `root` mentions, as `mentions` says.
    pub fn appendTypeVariables(self: *Program, allocator: Allocator, root: TypeId, mentions: Mentions, out: *TypeVariables) Allocator.Error!void {
        var stack: std.ArrayList(TypeId) = .empty;
        defer stack.deinit(allocator);
        try stack.append(allocator, root);
        while (stack.pop()) |ty| {
            if ((try out.seen.getOrPut(allocator, ty)).found_existing) continue;
            switch (mentions) {
                .variables, .representation => if (self.store.isVariableFree(ty)) continue,
                // A closed named row node mentions no variable.
                .positions => if (self.store.tailNode(ty)) |position| try out.add(allocator, position),
            }
            switch (self.store.get(ty)) {
                .record => |record| {
                    for (self.store.fieldSpan(record.fields)) |field| {
                        try stack.append(allocator, field.ty);
                        if (field.kind == .variable_slot) try out.add(allocator, field.slot_variable);
                    }
                    if (record.ext.get()) |ext| try stack.append(allocator, ext);
                    for (self.store.paddingTypes(record)) |padding| try stack.append(allocator, padding);
                },
                .tuple => |items| try stack.appendSlice(allocator, self.store.span(items)),
                .tag_union => |tag_union| {
                    for (self.store.tagSpan(tag_union.tags)) |tag| try stack.appendSlice(allocator, self.store.span(tag.payloads));
                    if (tag_union.ext) |ext| try stack.append(allocator, ext);
                },
                .list => |elem| try stack.append(allocator, elem),
                .box => |payload| try stack.append(allocator, payload),
                .nominal => |nominal| try stack.appendSlice(allocator, self.store.nominalArgs(nominal)),
                .function => |function| if (mentions != .representation) {
                    try stack.appendSlice(allocator, self.store.span(function.args));
                    try stack.append(allocator, function.ret);
                },
                .variable => |index| try out.add(allocator, index),
                .primitive, .empty_record => {},
            }
        }
    }

    /// `substitute` over `representationVariables`, for a type only its
    /// representation matters for: each function type becomes `anyFunction`.
    pub fn substituteRepresentation(self: *Program, allocator: Allocator, root: TypeId, bound: []const TypeId) Allocator.Error!TypeId {
        return try self.rewriteType(allocator, root, .{ .dense = bound }, try self.anyFunction());
    }

    /// A function type, standing for any function value, which is an erased
    /// callable whatever its type.
    pub fn anyFunction(self: *Program) Allocator.Error!TypeId {
        return try self.store.intern(.{ .function = .{ .args = &.{}, .ret = try self.store.emptyRecord(), .effectful = false } });
    }

    /// Merges a row's own fields or tags, `entries[0..own]`, with its
    /// remainder's, `entries[own..]`, by label, given that each run is sorted
    /// already. A label both name is listed once, as the row's own (design.md
    /// "Hidden Row Instances", "Row Union Normalization").
    fn mergeSortedRow(comptime Entry: type, allocator: Allocator, store: *const types.Store, entries: *std.ArrayList(Entry), own: usize) Allocator.Error!void {
        const items = entries.items;
        if (own == 0 or own == items.len) return;
        if (store.nameLessThan(items[own - 1].name, items[own].name)) return;
        const first = try allocator.dupe(Entry, items[0..own]);
        defer allocator.free(first);
        var left: usize = 0;
        var right: usize = own;
        var merged: usize = 0;
        while (left < first.len or right < items.len) : (merged += 1) {
            if (right == items.len or (left < first.len and !store.nameLessThan(items[right].name, first[left].name))) {
                if (right < items.len and items[right].name == first[left].name) right += 1;
                items[merged] = first[left];
                left += 1;
            } else {
                items[merged] = items[right];
                right += 1;
            }
        }
        entries.shrinkRetainingCapacity(merged);
    }

    fn rewriteType(self: *Program, allocator: Allocator, root: TypeId, bound: Bindings, function_as: ?TypeId) Allocator.Error!TypeId {
        return try self.rewriteTypeWithRowNodes(allocator, root, bound, function_as, &.{ .row_nodes = &.{} }, .root_and_parts, .keep);
    }

    /// `ty` of worker `id`'s scope at the instantiation `bound`, each named
    /// row node in it the plain record or tag union it marks
    /// (`Store.tailNode`): the whole value of a use that relates nothing to
    /// the node.
    pub fn plainValue(self: *Program, ty: TypeId, bound: []const TypeId) Allocator.Error!TypeId {
        return try self.rewriteTypeWithRowNodes(self.allocator, ty, .{ .dense = bound }, null, &.{ .row_nodes = &.{} }, .root_and_parts, .strip);
    }

    /// Whether a rewritten named row node keeps its position
    /// (`Store.tailNode`).
    const TailNodes = enum { keep, strip };

    /// What each type of a rewrite in progress becomes. A binding-free type
    /// (`Store.isBindingFree`) becomes itself, unless the rewrite also
    /// replaces function types, which such a type can contain.
    const Rewritten = struct {
        store: *const types.Store,
        done: *const collections.DenseMapUnmanaged(TypeId, TypeId),
        keeps_binding_free: bool,

        fn known(self: Rewritten, ty: TypeId) ?TypeId {
            if (self.keeps_binding_free and self.store.isBindingFree(ty)) return ty;
            return self.done.get(ty);
        }

        fn of(self: Rewritten, ty: TypeId) TypeId {
            return self.known(ty).?;
        }
    };

    /// Where a rewrite reads row nodes as their positions' variables.
    const RowNodeReach = enum {
        root_and_parts,
        /// The rewritten type itself is rewritten through its parts, even
        /// where it is a row node.
        parts,
    };

    /// `rewriteType`, reading each of `row_nodes` within `reach` as its
    /// variable. A null `bound` leaves every other variable itself.
    fn rewriteTypeWithRowNodes(self: *Program, allocator: Allocator, root: TypeId, bound: ?Bindings, function_as: ?TypeId, row_nodes: *const RowNodeIndex, reach: RowNodeReach, tail_nodes: TailNodes) Allocator.Error!TypeId {
        // Nothing below calls back into the program, so one scratch serves
        // every rewrite.
        const scratch = &self.rewrite_scratch;
        std.debug.assert(scratch.done.count() == 0 and scratch.stack.items.len == 0);
        defer scratch.clear();
        const done = &scratch.done;
        const stack = &scratch.stack;
        const ids = &scratch.ids;
        const gpa = self.allocator;
        const read: Rewritten = .{ .store = &self.store, .done = done, .keeps_binding_free = function_as == null };
        try stack.append(gpa, .{ .ty = root, .expanded = false });
        while (stack.pop()) |frame| {
            if (read.known(frame.ty) != null) continue;
            const node = self.store.get(frame.ty);
            if (!frame.expanded) {
                const row_node = if (reach == .parts and frame.ty == root) null else row_nodes.first(frame.ty);
                if (row_node) |position| {
                    try done.put(gpa, frame.ty, try self.store.variable(row_nodes.row_nodes[position].index));
                    continue;
                }
                try stack.append(gpa, .{ .ty = frame.ty, .expanded = true });
                switch (node) {
                    .record => |record| {
                        for (self.store.fieldSpan(record.fields)) |field| try stack.append(gpa, .{ .ty = field.ty, .expanded = false });
                        if (record.ext.get()) |ext| try stack.append(gpa, .{ .ty = ext, .expanded = false });
                        for (self.store.paddingTypes(record)) |padding| try stack.append(gpa, .{ .ty = padding, .expanded = false });
                    },
                    .tuple => |items| for (self.store.span(items)) |item| try stack.append(gpa, .{ .ty = item, .expanded = false }),
                    .tag_union => |tag_union| {
                        for (self.store.tagSpan(tag_union.tags)) |tag| for (self.store.span(tag.payloads)) |payload| try stack.append(gpa, .{ .ty = payload, .expanded = false });
                        if (tag_union.ext) |ext| try stack.append(gpa, .{ .ty = ext, .expanded = false });
                    },
                    .list => |elem| try stack.append(gpa, .{ .ty = elem, .expanded = false }),
                    .box => |payload| try stack.append(gpa, .{ .ty = payload, .expanded = false }),
                    .nominal => |nominal| for (self.store.nominalArgs(nominal)) |arg| try stack.append(gpa, .{ .ty = arg, .expanded = false }),
                    .function => |function| if (function_as == null) {
                        for (self.store.span(function.args)) |arg| try stack.append(gpa, .{ .ty = arg, .expanded = false });
                        try stack.append(gpa, .{ .ty = function.ret, .expanded = false });
                    },
                    .primitive, .empty_record, .variable => {},
                }
                continue;
            }
            const result: TypeId = switch (node) {
                .primitive, .empty_record => frame.ty,
                .variable => |index| if (bound) |bindings| bindings.get(index) orelse invariant("a substituted type names a variable past its bindings") else frame.ty,
                .list => |elem| try self.store.intern(.{ .list = read.of(elem) }),
                .box => |payload| try self.store.intern(.{ .box = read.of(payload) }),
                .tuple => |items| blk: {
                    ids.clearRetainingCapacity();
                    for (self.store.span(items)) |item| try ids.append(gpa, read.of(item));
                    break :blk try self.store.intern(.{ .tuple = ids.items });
                },
                .function => |function| function_as orelse blk: {
                    ids.clearRetainingCapacity();
                    for (self.store.span(function.args)) |arg| try ids.append(gpa, read.of(arg));
                    break :blk try self.store.intern(.{ .function = .{ .args = ids.items, .ret = read.of(function.ret), .effectful = function.effectful } });
                },
                .nominal => |nominal| blk: {
                    ids.clearRetainingCapacity();
                    for (self.store.nominalArgs(nominal)) |arg| try ids.append(gpa, read.of(arg));
                    var copy = nominal;
                    _ = &copy;
                    break :blk try self.store.intern(.{ .nominal = .{ .decl = nominal.decl, .args = ids.items, .name = nominal.name, .is_opaque = nominal.is_opaque, .builtin = nominal.builtin, .has_backing = nominal.has_backing } });
                },
                .record => |record| blk: {
                    const fields = &scratch.fields;
                    fields.clearRetainingCapacity();
                    for (self.store.fieldSpan(record.fields)) |field| {
                        const ty = read.of(field.ty);
                        if (field.kind == .variable_slot and bound != null) {
                            const slot_ty = bound.?.get(field.slot_variable) orelse invariant("a substituted field kind names a variable past its bindings");
                            try fields.append(gpa, self.store.instantiatedField(field.name, ty, slot_ty));
                        } else {
                            var substituted = field;
                            substituted.ty = ty;
                            try fields.append(gpa, substituted);
                        }
                    }
                    var ext: ?TypeId = if (record.ext.get()) |ext| read.of(ext) else null;
                    // The row's own fields stay sorted by label under
                    // substitution, and so do the remainder's, so a
                    // remainder that substituted to a record merges in.
                    if (ext) |ext_ty| switch (self.store.get(ext_ty)) {
                        .empty_record => ext = null,
                        .record => |ext_record| {
                            const own = fields.items.len;
                            try fields.appendSlice(gpa, self.store.fieldSpan(ext_record.fields));
                            try mergeSortedRow(types.Field, allocator, &self.store, fields, own);
                            ext = ext_record.ext.get();
                        },
                        .variable => {},
                        .primitive, .tuple, .tag_union, .list, .box, .nominal, .function => invariant("a record row's remainder substituted to a non-record type"),
                    };
                    // A padded record's store derives its slots from its
                    // entries, so the fields a remainder brings get slots
                    // just as they would had the row been closed already.
                    if (record.declared.get()) |declared| {
                        ids.clearRetainingCapacity();
                        for (self.store.span(declared.padding)) |ty| try ids.append(gpa, read.of(ty));
                        break :blk try self.store.intern(.{ .record = .{
                            .fields = fields.items,
                            .ext = ext,
                            .declared = .{ .padding = ids.items, .entries = self.store.declaredEntries(declared) },
                        } });
                    }
                    const tail_node: ?u32 = switch (tail_nodes) {
                        .keep => self.store.tailNode(frame.ty),
                        .strip => null,
                    };
                    if (fields.items.len == 0 and ext == null and tail_node == null) break :blk try self.store.emptyRecord();
                    break :blk try self.store.intern(.{ .record = .{ .fields = fields.items, .ext = ext, .tail_node = tail_node } });
                },
                .tag_union => |tag_union| blk: {
                    const tags = &scratch.tags;
                    tags.clearRetainingCapacity();
                    const payloads = ids;
                    payloads.clearRetainingCapacity();
                    const own = self.store.tagSpan(tag_union.tags);
                    for (own) |tag| for (self.store.span(tag.payloads)) |payload| try payloads.append(gpa, read.of(payload));
                    var at: usize = 0;
                    for (own) |tag| {
                        try tags.append(gpa, .{ .name = tag.name, .payloads = payloads.items[at..][0..tag.payloads.len] });
                        at += tag.payloads.len;
                    }
                    var ext: ?TypeId = if (tag_union.ext) |ext| read.of(ext) else null;
                    // The row's own tags stay sorted by label under
                    // substitution, and so do the remainder's, so a
                    // remainder that substituted to a tag union merges in.
                    if (ext) |ext_ty| switch (self.store.get(ext_ty)) {
                        .tag_union => |ext_union| {
                            for (self.store.tagSpan(ext_union.tags)) |tag| {
                                try tags.append(gpa, .{ .name = tag.name, .payloads = self.store.span(tag.payloads) });
                            }
                            try mergeSortedRow(types.TagInput, allocator, &self.store, tags, own.len);
                            ext = ext_union.ext;
                        },
                        .variable => {},
                        .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function => invariant("a tag row's remainder substituted to a non-tag type"),
                    };
                    break :blk try self.store.intern(.{ .tag_union = .{ .tags = tags.items, .ext = ext, .tail_node = switch (tail_nodes) {
                        .keep => self.store.tailNode(frame.ty),
                        .strip => null,
                    } } });
                },
            };
            try done.put(gpa, frame.ty, result);
        }
        return read.of(root);
    }

    /// The override method entries a nominal type's descriptor carries, in
    /// `Methods` order (`is_eq`, `to_hash`, `to_inspect`): each method's
    /// dictionary entry and the types its scheme takes at `nominal_ty`.
    pub fn nominalOverrides(self: *Program, nominal_ty: TypeId) Allocator.Error!NominalOverrides {
        if (self.nominal_overrides.get(nominal_ty)) |memo| return memo;
        const nominal = switch (self.store.get(nominal_ty)) {
            .nominal => |value| value,
            // A SIMD vector inspects through its builtin `to_inspect`.
            .primitive => |primitive| {
                var result: NominalOverrides = .{ null, null, null };
                if (descFormatIsVector(primitive)) {
                    const owner: static_dispatch.MethodOwner = .{ .builtin = checked.builtinOwnerForPrimitive(primitive) };
                    const root_module = self.modules.views.items[0].index;
                    const found = self.registeredMethod(root_module, null, owner, "to_inspect") orelse
                        invariant("a SIMD vector type registers no to_inspect, which Builtin declares for each");
                    const template = switch (found) {
                        .target => |target| switch (target.kind) {
                            .procedure => |procedure| procedure.template,
                            .local_proc, .structural, .callable_binding => invariant("a SIMD vector's to_inspect is a Builtin procedure"),
                        },
                        .rejected => invariant("Builtin's SIMD vector to_inspect is rejected"),
                    };
                    const worker_id = try self.templateRefWorker(template);
                    const target_worker = self.worker(worker_id).*;
                    const formal = try self.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
                    const instance = try self.instantiateTarget(worker_id, formal, try self.overrideInterface(2, nominal_ty)) orelse
                        invariant("a SIMD vector's to_inspect does not render the vector as a Str");
                    result[2] = .{ .procedure = .{ .entry = try self.methodEntryWorker(worker_id), .target = worker_id, .bound = instance.bound, .dicts = instance.requirements } };
                }
                try self.nominal_overrides.put(self.allocator, nominal_ty, result);
                return result;
            },
            .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => invariant("asked for the overrides of a non-nominal type"),
        };
        var result: NominalOverrides = .{ null, null, null };
        if (nominal.has_backing) {
            const view = self.module(nominal.decl.module);
            const declaration = view.types().nominalDeclarationById(nominal.decl.decl.get().?);
            const owner: static_dispatch.MethodOwner = if (nominal.builtin) |builtin| (if (builtin == .try_)
                .{ .nominal = declaration.nominal }
            else
                .{ .builtin = static_dispatch.builtinOwnerForCheckedBuiltin(builtin) }) else .{ .nominal = declaration.nominal };
            const registry = view.view.method_registry;
            const names = view.nameStore();
            const method_names = [_][]const u8{ "is_eq", "to_hash", "to_inspect" };
            for (method_names, &result, 0..) |method_name, *slot, method_index| {
                const method = names.lookupMethodName(method_name) orelse continue;
                const key: static_dispatch.MethodKey = .{ .owner = owner, .method = method };
                // Inspection calls only an eligible `to_inspect`.
                const inspection = if (std.mem.eql(u8, method_name, "to_inspect"))
                    registry.inspectOverride(key) orelse continue
                else
                    null;
                const target = if (inspection) |use| use.target else switch (registry.lookup(key) orelse continue) {
                    .rejected => {
                        slot.* = try self.uncallableOverride(nominal.decl.module);
                        continue;
                    },
                    .target => |found| found,
                };
                const template = switch (target.kind) {
                    .procedure => |procedure| procedure.template,
                    .structural => continue,
                    .local_proc => |local| {
                        const interface = try self.overrideInterface(method_index, nominal_ty);
                        slot.* = if (try self.methodRelates(nominal.decl.module, target.callable_ty, interface)) .{ .local = .{
                            .module = nominal.decl.module,
                            .binding = .{ .binder = local.binder, .expr = local.expr, .dispatch_scope = local.dispatch_scope },
                            .interface = interface,
                        } } else try self.uncallableOverride(nominal.decl.module);
                        continue;
                    },
                    // The entry restores the value when called, so the
                    // descriptor holds the entry at the wrapper's instance
                    // the override's interface relates: composing a
                    // descriptor never evaluates the binding's root.
                    .callable_binding => |binding| {
                        const eval = self.callableEvalBinding(binding);
                        const entry = try self.callableEvalEntryWorker(nominal.decl.module, eval);
                        const wrapper = self.callableEvalWrapperId(eval);
                        slot.* = if (try self.instantiateTarget(wrapper, try self.entryFormal(entry), try self.overrideInterface(method_index, nominal_ty))) |instance|
                            .{ .procedure = .{ .entry = entry, .target = wrapper, .bound = instance.bound, .dicts = instance.requirements } }
                        else
                            try self.uncallableOverride(nominal.decl.module);
                        continue;
                    },
                };
                const worker_id = try self.templateRefWorker(template);
                const target_worker = self.worker(worker_id).*;
                // Checking recorded the evidence of inspection's use, which
                // the method's dictionaries and literal arguments come from.
                if (inspection) |use| if (self.inspectedThroughUse(worker_id)) {
                    const entry = try self.inspectUseWorker(.{ .module = nominal.decl.module, .entry = use.entry });
                    const instance = try self.instantiateTarget(entry, try self.entryFormal(entry), try self.overrideInterface(method_index, nominal_ty)) orelse
                        invariant("inspection's use of a method does not render its owner as a Str, which checking relates");
                    slot.* = .{ .procedure = .{ .entry = entry, .target = entry, .bound = instance.bound, .dicts = instance.requirements } };
                    continue;
                };
                const formal = try self.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
                slot.* = if (try self.instantiateTarget(worker_id, formal, try self.overrideInterface(method_index, nominal_ty))) |instance|
                    .{ .procedure = .{ .entry = try self.methodEntryWorker(worker_id), .target = worker_id, .bound = instance.bound, .dicts = instance.requirements } }
                else
                    try self.uncallableOverride(nominal.decl.module);
            }
        }
        try self.nominal_overrides.put(self.allocator, nominal_ty, result);
        return result;
    }

    /// The `is_eq` or `to_hash` override of a type (declared in
    /// `module_index`) that no program checking accepts compares or hashes:
    /// checking rejected the method, or its type is apart from the
    /// override's interface at the type (`instantiateTarget`). It crashes as
    /// checked-error code.
    fn uncallableOverride(self: *Program, module_index: ModuleIndex) Allocator.Error!NominalOverride {
        const crash = try self.crashDictionaryWorker(module_index, .checked_error);
        return .{ .procedure = .{ .entry = crash, .target = crash, .bound = &.{}, .dicts = &.{} } };
    }

    /// Whether `callable_ty`, the type of a method of `module_index`, relates
    /// to `interface`: whether the two are not apart
    /// (`relateVariablesAgreeing`).
    fn methodRelates(self: *Program, module_index: ModuleIndex, callable_ty: checked.CheckedTypeId, interface: TypeId) Allocator.Error!bool {
        const vars = try self.converter().typeVariables(self.arena.allocator(), module_index, callable_ty);
        const bound = try self.allocator.alloc(TypeId, vars.len);
        defer self.allocator.free(bound);
        for (bound, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
        const formal = try self.converter().convert(module_index, callable_ty, .{ .module = module_index, .vars = vars, .bound = bound });
        const related = try self.relateVariablesAgreeing(self.allocator, &.{.{ formal, interface }}, vars.len, null, &.{}, null, null, .by_name, .{}) orelse return false;
        self.allocator.free(related);
        return true;
    }

    /// The Builtin `Hasher`: the hasher every runtime `hash` operation
    /// threads (its state is the `u64` the structural `to_hash` worker takes),
    /// and so the hasher a nominal's `to_hash` override is called with. It
    /// is the nominal its declaring module names `Builtin.Hasher`, as
    /// checking's builtin type table names it.
    pub fn defaultHasher(self: *Program) Allocator.Error!TypeId {
        if (self.default_hasher) |known| return known;
        const qualified = can.CIR.builtinTypeSpec("hasher_type").qualified_name;
        for (self.modules.views.items) |*view| {
            const env = view.view.module_env;
            const ident = env.common.findIdent(qualified) orelse continue;
            for (view.types().nominal_declarations) |declaration| {
                if (declaration.source_statement >= env.store.nodes.len()) continue;
                const node: can.CIR.Node.Idx = @fromBackingInt(@intCast(declaration.source_statement));
                if (env.store.nodes.get(node).tag != .statement_nominal_decl) continue;
                const statement_idx: can.CIR.Statement.Idx = @fromBackingInt(@intCast(declaration.source_statement));
                const header = switch (env.store.statementKind(statement_idx)) {
                    .s_nominal_decl => env.store.statementView(statement_idx).s_nominal_decl.get(.header),
                    .s_decl, .s_var, .s_var_uninitialized, .s_reassign, .s_crash, .s_dbg, .s_expr, .s_expect, .s_for, .s_while, .s_infinite_loop, .s_breakable_loop, .s_break, .s_return, .s_import, .s_alias_decl, .s_where_alias_decl, .s_type_anno, .s_type_var_alias, .s_runtime_error => continue,
                };
                if (!env.store.getTypeHeader(header).name.eql(ident)) continue;
                const hasher = try self.converter().convert(view.index, declaration.declaration_root, .{ .module = view.index, .vars = &.{}, .bound = &.{} });
                self.default_hasher = hasher;
                return hasher;
            }
        }
        invariant("no module of the program declares Builtin.Hasher, which every program imports");
    }

    /// Whether only a body can compose a descriptor of `root`, so no static
    /// descriptor describes it. That holds when its structure, its
    /// nominals' arguments or their backings reach a nominal type whose
    /// override is a local procedure (`NominalOverride.local`), which only a
    /// body the override's declaring body encloses can build, or a
    /// procedure whose scheme takes a type without one committed layout: the
    /// override's dictionary captures that type's descriptor, which the
    /// body's inputs give. A phantom argument leaves its nominal's layout
    /// committed but not the scheme of an override over it.
    pub fn composedInBody(self: *Program, root: TypeId) Allocator.Error!bool {
        if (self.composed_in_body.get(root)) |memo| return memo;
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, root);
        const store = &self.store;
        const found = walk: while (pending.pop()) |ty| {
            if (self.composed_in_body.get(ty)) |memo| {
                if (memo) break :walk true else continue;
            }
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
                    for (try self.nominalOverrides(ty)) |maybe| {
                        const override = maybe orelse continue;
                        switch (override) {
                            .local => break :walk true,
                            .procedure => |procedure| for (procedure.bound) |bound| {
                                if (!try self.converter().representationClosed(bound)) break :walk true;
                                try pending.append(self.allocator, bound);
                            },
                        }
                    }
                    try pending.appendSlice(self.allocator, store.nominalArgs(nominal));
                    if (nominal.has_backing) try pending.append(self.allocator, try self.converter().backing(ty));
                },
            }
        } else false;
        try self.composed_in_body.put(self.allocator, root, found);
        return found;
    }

    /// The type a nominal method override is called at: `is_eq` compares
    /// two values to a Bool, `to_hash` feeds one into the Builtin hasher,
    /// and `to_inspect` renders one as a Str.
    pub fn overrideInterface(self: *Program, method_index: usize, nominal_ty: TypeId) Allocator.Error!TypeId {
        return switch (method_index) {
            0 => try self.store.intern(.{ .function = .{ .args = &.{ nominal_ty, nominal_ty }, .ret = try self.store.primitive(.bool), .effectful = false } }),
            1 => blk: {
                const hasher = try self.defaultHasher();
                break :blk try self.store.intern(.{ .function = .{ .args = &.{ nominal_ty, hasher }, .ret = hasher, .effectful = false } });
            },
            2 => try self.store.intern(.{ .function = .{ .args = &.{nominal_ty}, .ret = try self.store.primitive(.str), .effectful = false } }),
            else => unreachable, // `Methods` has three overrides
        };
    }

    /// Whether `callable`, the type a requirement states, is the interface of
    /// `method` at `ty` (`overrideInterface`). A checked `Bool` converts to
    /// its nominal type, which the primitive represents.
    fn isOverrideInterface(self: *Program, method: StructuralMethod, ty: TypeId, callable: TypeId) Allocator.Error!bool {
        const function = switch (self.store.get(callable)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => return false,
        };
        if (function.effectful) return false;
        const args = self.store.span(function.args);
        return switch (method) {
            .is_eq => std.mem.eql(TypeId, args, &.{ ty, ty }) and switch (self.store.get(function.ret)) {
                .primitive => |primitive| primitive == .bool,
                .nominal => |nominal| nominal.builtin == .bool,
                .empty_record, .record, .tuple, .tag_union, .list, .box, .function, .variable => false,
            },
            .to_hash => blk: {
                const hasher = try self.defaultHasher();
                break :blk std.mem.eql(TypeId, args, &.{ ty, hasher }) and function.ret == hasher;
            },
            .to_inspect => std.mem.eql(TypeId, args, &.{ty}) and function.ret == try self.store.primitive(.str),
        };
    }

    /// `target` (a template's worker) whose scheme takes `bound`, with the
    /// requirements of its dictionaries at those types.
    pub fn targetRequirements(self: *Program, target: WorkerId, bound: []const TypeId) Allocator.Error!TargetInstance {
        const target_worker = self.worker(target).*;
        const requirements = try self.arena.allocator().alloc(DictRequirement, target_worker.dictionary_params.len);
        if (requirements.len == 0) return .{ .bound = bound, .requirements = requirements };
        const key = switch (target_worker.key) {
            .template => |key| key,
            .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a worker with dictionary parameters is not a template's"),
        };
        const templates = self.module(key.module).view.checked_procedure_templates;
        const params = poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), templates.templates.items()[@backingInt(key.template)].evidence_params);
        const env: types.Env = .{ .module = key.module, .vars = target_worker.scheme_vars, .bound = bound };
        for (target_worker.dictionary_params, requirements) |param_index, *requirement| {
            const param = params[param_index];
            requirement.* = .{
                .module = key.module,
                .method = param.method,
                .structural = param.structural.get(),
                .dispatcher = try self.typeAtUse(key.module, param.dispatcher_ty, env, target_worker.generic_row_nodes),
                .callable = try self.typeAtUse(key.module, param.callable_ty, env, target_worker.generic_row_nodes),
            };
        }
        return .{ .bound = bound, .requirements = requirements };
    }

    /// The requirements of the dictionary `root`, each method target's own
    /// requirements resolved the same way. A target instance is one entry
    /// however many requirements resolve to it, so methods that call one
    /// another add an entry per call rather than one per path of calls.
    /// Checking keeps the instances a chain of requirements reaches finite,
    /// so the graph is too.
    pub fn dictionaryGraph(self: *Program, root: DictionaryRoot) Allocator.Error!DictionaryGraph {
        var walk: DictionaryWalk = .{ .program = self };
        defer walk.deinit();
        switch (root) {
            .requirement => |requirement| try walk.visit(requirement),
            .target => |target| try walk.enter(null, target.target, null, target.instance),
        }
        while (walk.frames.items.len > 0) {
            const frame = &walk.frames.items[walk.frames.items.len - 1];
            const requirements = walk.nodes.items[frame.node].kind.target.instance.requirements;
            if (frame.next < requirements.len) {
                const requirement = requirements[frame.next];
                frame.next += 1;
                try walk.visit(requirement);
                continue;
            }
            const done = walk.frames.pop().?;
            const entry = &walk.nodes.items[done.node];
            entry.kind.target.children = done.children.items;
            try walk.complete(done.node);
        }
        return .{ .nodes = walk.nodes.items, .completion_order = walk.completion_order.items };
    }

    /// Whether the dictionary of `target` at the closed types `bound` holds a
    /// dictionary that captures itself.
    pub fn dictionaryCapturesItself(self: *Program, target: WorkerId, bound: []const TypeId) Allocator.Error!bool {
        const instance = try self.targetRequirements(target, bound);
        const graph = try self.dictionaryGraph(.{ .target = .{ .target = target, .instance = instance } });
        for (graph.nodes) |node| switch (node.kind) {
            .target => |entry| if (entry.recursive) return true,
            .resolved, .shared => {},
        };
        return false;
    }

    const DictionaryWalk = struct {
        program: *Program,
        nodes: std.ArrayList(DictionaryNode) = .empty,
        completion_order: std.ArrayList(u32) = .empty,
        frames: std.ArrayList(Frame) = .empty,
        /// The node of each target instance entered so far.
        entered: std.HashMapUnmanaged(Instance, u32, InstanceContext, std.hash_map.default_max_load_percentage) = .empty,

        const Instance = struct { target: WorkerId, bound: []const TypeId };

        const InstanceContext = struct {
            pub fn hash(_: InstanceContext, instance: Instance) u64 {
                return std.hash.Wyhash.hash(@backingInt(instance.target), std.mem.sliceAsBytes(instance.bound));
            }

            pub fn eql(_: InstanceContext, a: Instance, b: Instance) bool {
                return a.target == b.target and std.mem.eql(TypeId, a.bound, b.bound);
            }
        };

        const Frame = struct {
            node: u32,
            next: usize = 0,
            children: std.ArrayList(u32) = .empty,
        };

        fn deinit(self: *DictionaryWalk) void {
            self.frames.deinit(self.program.allocator);
            self.entered.deinit(self.program.allocator);
        }

        fn arena(self: *DictionaryWalk) Allocator {
            return self.program.arena.allocator();
        }

        /// Record that the entry at `node` and everything it requires has
        /// been added.
        fn complete(self: *DictionaryWalk, node: u32) Allocator.Error!void {
            try self.completion_order.append(self.arena(), node);
        }

        /// Add an entry that requires nothing more.
        fn addComplete(self: *DictionaryWalk, node: DictionaryNode) Allocator.Error!void {
            try self.complete(try self.add(node));
        }

        /// Add `node`, a child of the target on top of the path.
        fn add(self: *DictionaryWalk, node: DictionaryNode) Allocator.Error!u32 {
            const index: u32 = @intCast(self.nodes.items.len);
            try self.nodes.append(self.arena(), node);
            if (self.frames.items.len > 0) try self.frames.items[self.frames.items.len - 1].children.append(self.arena(), index);
            return index;
        }

        fn visit(self: *DictionaryWalk, requirement: DictRequirement) Allocator.Error!void {
            const resolution = try self.program.resolveRequirement(requirement);
            switch (resolution) {
                .target => |target| if (try self.program.targetAt(target, requirement.callable)) |instance|
                    return try self.enter(requirement, target, null, instance),
                // The wrapper's value is the method: the wrapper takes the
                // instantiation relating the entry's type to the callable.
                .callable_eval => |eval| if (try self.program.instantiateTarget(eval.wrapper, try self.program.entryFormal(eval.entry), requirement.callable)) |instance|
                    return try self.enter(requirement, eval.wrapper, eval.entry, instance),
                .structural, .crash, .scope_variable, .evidence_only => return try self.addComplete(.{ .requirement = requirement, .kind = .{ .resolved = resolution } }),
            }
            // The dispatcher's method cannot be called as the requirement
            // calls it, so the requirement is unsatisfied, as it is where
            // the dispatcher has no such method (`resolveRequirement`).
            try self.addComplete(.{ .requirement = requirement, .kind = .{ .resolved = .{ .crash = .checked_error } } });
        }

        fn enter(self: *DictionaryWalk, requirement: ?DictRequirement, target: WorkerId, entry: ?WorkerId, instance: TargetInstance) Allocator.Error!void {
            const entered = try self.entered.getOrPut(self.program.allocator, .{ .target = target, .bound = instance.bound });
            if (entered.found_existing) {
                const head = entered.value_ptr.*;
                const is_open = for (self.frames.items) |frame| {
                    if (frame.node == head) break true;
                } else false;
                if (is_open) self.nodes.items[head].kind.target.recursive = true;
                try self.addComplete(.{ .requirement = requirement, .kind = .{ .shared = head } });
                return;
            }
            entered.value_ptr.* = @intCast(self.nodes.items.len);
            const node = try self.add(.{ .requirement = requirement, .kind = .{ .target = .{
                .target = target,
                .entry = entry,
                .instance = instance,
                .children = &.{},
            } } });
            try self.frames.append(self.program.allocator, .{ .node = node });
        }
    };

    /// The function type of a dictionary entry, over its target's scheme
    /// variables: the method its dictionary is.
    pub fn entryFormal(self: *Program, entry: WorkerId) Allocator.Error!TypeId {
        const entry_worker = self.worker(entry).*;
        return try self.store.intern(.{ .function = .{ .args = entry_worker.params, .ret = entry_worker.ret, .effectful = false } });
    }

    /// The erased entry of the dictionary a requirement graph's target node
    /// builds.
    pub fn targetEntry(self: *Program, target: DictionaryNode.Target) Allocator.Error!WorkerId {
        return target.entry orelse try self.methodEntryWorker(target.target);
    }

    /// The function type of the dictionary a requirement graph's target node
    /// builds, over the target's scheme variables.
    pub fn targetFormal(self: *Program, target: DictionaryNode.Target) Allocator.Error!TypeId {
        return try self.entryFormal(target.entry orelse target.target);
    }

    /// `target` instantiated at the callable `callable` its requirement
    /// names (`instantiateTarget`).
    fn targetAt(self: *Program, target: WorkerId, callable: TypeId) Allocator.Error!?TargetInstance {
        const target_worker = self.worker(target).*;
        const formal = try self.store.intern(.{ .function = .{ .args = target_worker.params, .ret = target_worker.ret, .effectful = false } });
        return try self.instantiateTarget(target, formal, callable);
    }

    /// Where placeholder variables start: a variable at or past this index
    /// stands for a target's scheme variable `instantiateTarget` has not yet
    /// determined, never for a worker's scope variable.
    const placeholder_base: u32 = 1 << 30;

    /// The row nodes of a worker's scope. `relateThroughRequirements` names
    /// one whose whole value it has not found by its position's placeholder
    /// (`placeholder_base`).
    const UnresolvedRowNodes = struct {
        row_nodes: []const RowNode = &.{},
        /// Each row node's whole value where it is found, or else its record
        /// or tag union at what is related so far.
        structures: []const TypeId = &.{},

        /// The record or tag union the placeholder variable `index` stands
        /// for, or null when it stands for no row node.
        fn structureOf(self: UnresolvedRowNodes, index: u32) ?TypeId {
            if (index < placeholder_base) return null;
            for (self.row_nodes, self.structures) |node, structure| {
                if (node.index == index - placeholder_base) return structure;
            }
            return null;
        }
    };

    /// `target` (a template's worker) instantiated by relating its type
    /// `formal` (over its scheme variables) to `actual`, as checking relates
    /// a selected target's scheme to the callable it is used at. A variable
    /// `actual` leaves unrelated is one the target's own requirements fix: an
    /// requirement whose dispatcher is determined resolves to a method whose
    /// own type, related back to the requirement's callable, determines the
    /// variables that callable names, until no requirement determines more.
    /// A numeric variable nothing determines takes its default, from which
    /// the requirements determine more (`relateThroughTargetRequirementsDefaulting`);
    /// any other variable nothing determines seals as a variable no use relates.
    /// Null when `formal` and `actual` are apart (`relateVariablesAgreeing`):
    /// `target` was selected by its method's name alone, and no program
    /// checking accepts calls it at `actual`.
    fn instantiateTarget(self: *Program, target: WorkerId, formal: TypeId, actual: TypeId) Allocator.Error!?TargetInstance {
        const target_worker = self.worker(target).*;
        const count = target_worker.scheme_vars.len;
        const captured = try self.allocator.alloc(Related, target_worker.row_nodes.len);
        defer self.allocator.free(captured);
        @memset(captured, .none);
        const related = try self.relateVariablesAgreeing(self.allocator, &.{.{ formal, actual }}, count, null, target_worker.row_nodes, captured, null, .by_name, .{}) orelse return null;
        defer self.allocator.free(related);
        try self.relateThroughTargetRequirementsDefaulting(target, related, captured);
        const bound = try self.arena.allocator().alloc(TypeId, count);
        for (related, bound, target_worker.scheme_vars) |ty, *slot, variable| slot.* = ty.get() orelse try self.converter().sealedScheme(target_worker.module, variable);
        try self.fillRowNodes(target, bound, captured);
        try self.resolveKindSlots(target_worker.kinds, bound);
        return try self.targetRequirements(target, bound);
    }

    /// Fill the scheme variables of `target` that `related` leaves unrelated
    /// from the requirements of its own evidence parameters. `captured` holds
    /// the whole value the use gives each of its row nodes, and takes those
    /// the requirements relate.
    pub fn relateThroughTargetRequirements(self: *Program, target: WorkerId, related: []Related, captured: []Related) Allocator.Error!void {
        const target_worker = self.worker(target).*;
        if (target_worker.dictionary_params.len == 0) return;
        const key = switch (target_worker.key) {
            .template => |key| key,
            .adapter, .default, .lambda, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => invariant("a worker with dictionary parameters is not a template's"),
        };
        const templates = self.module(key.module).view.checked_procedure_templates;
        const all_params = poolSlice(static_dispatch.EvidenceParamRecord, templates.evidence_params_pool.items(), templates.templates.items()[@backingInt(key.template)].evidence_params);
        const params = try self.allocator.alloc(static_dispatch.EvidenceParamRecord, target_worker.dictionary_params.len);
        defer self.allocator.free(params);
        for (target_worker.dictionary_params, params) |param_index, *param| param.* = all_params[param_index];
        try self.relateThroughRequirements(.{ .module = key.module, .vars = target_worker.scheme_vars, .row_nodes = target_worker.generic_row_nodes, .params = params }, related, captured);
    }

    /// `relateThroughTargetRequirements`, then each variable still
    /// unrelated whose seal is its numeric default takes that default, and
    /// the requirements relate what it determines, until no variable is
    /// left to default: a literal whose type nothing fixes has its default
    /// type, as checking defaults it, and a type built from that literal's
    /// (the `List(b)` that `List.map` returns for a function returning the
    /// literal) has that default inside it, never a seal of its own.
    /// `captured` holds the whole value of each row node the use's type
    /// relates, by row node, and takes those the requirements relate.
    pub fn relateThroughTargetRequirementsDefaulting(self: *Program, target: WorkerId, related: []Related, captured: []Related) Allocator.Error!void {
        const target_worker = self.worker(target).*;
        while (true) {
            try self.relateThroughTargetRequirements(target, related, captured);
            var defaulted = false;
            for (related, target_worker.scheme_vars[0..related.len]) |*slot, variable| {
                if (slot.* != .none) continue;
                const numeric = try self.converter().numericDefault(target_worker.module, variable) orelse continue;
                slot.* = .some(numeric);
                defaulted = true;
            }
            if (!defaulted) return;
        }
    }

    /// Where a variable is still unrelated, give each of `row_nodes` that no
    /// requirement relates to a whole value its plain record or tag union,
    /// once its own variables are related, so that a type holding it can
    /// determine that variable. Returns whether any took one.
    fn settleRowNodes(self: *Program, row_nodes: *const RowNodeIndex, related: []Related) Allocator.Error!bool {
        var unrelated: usize = 0;
        for (related) |ty| unrelated += @intFromBool(ty == .none);
        for (row_nodes.row_nodes) |node| unrelated -= @intFromBool(related[node.index] == .none);
        if (unrelated == 0) return false;
        const partial = try self.allocator.alloc(TypeId, related.len);
        defer self.allocator.free(partial);
        try self.bindPlaceholders(related, partial);
        var settled = false;
        for (row_nodes.row_nodes) |node| {
            if (related[node.index] != .none) continue;
            const plain = try self.plainRowNode(row_nodes, node, partial);
            if (try self.mentionsPlaceholder(plain)) continue;
            related[node.index] = .some(plain);
            settled = true;
        }
        return settled;
    }

    /// The types `related` holds, each it leaves out a placeholder
    /// (`placeholder_base`).
    fn bindPlaceholders(self: *Program, related: []const Related, partial: []TypeId) Allocator.Error!void {
        for (related, partial, 0..) |ty, *slot, index| slot.* = ty.get() orelse try self.store.variable(placeholder_base + @as(u32, @intCast(index)));
    }

    /// A scheme's evidence parameters, and the scope their types are over.
    pub const RequirementScope = struct {
        module: ModuleIndex,
        vars: []const checked.CheckedTypeId,
        /// Row nodes of the scope, over `vars`, all generic.
        row_nodes: []const RowNode,
        params: []const static_dispatch.EvidenceParamRecord,
    };

    /// Fill the variables of `scope` that `related` leaves unrelated from the
    /// scope's requirements: a requirement whose dispatcher is determined
    /// resolves to a method whose own type, related back to the requirement's
    /// callable, determines the variables that callable names, until no
    /// requirement determines more. `captured` holds the whole value the use
    /// gives each row node of the scope, which a requirement naming the node
    /// is on. Each it leaves out takes the whole value the methods have at
    /// its position, when they have one (`describesWholeValue`): what a use
    /// supplies for a record or tag union only a requirement mentions, as
    /// `ss.map(show)` alone mentions the item of `ss`.
    pub fn relateThroughRequirements(self: *Program, scope: RequirementScope, related: []Related, captured: []Related) Allocator.Error!void {
        const row_nodes = scope.row_nodes;
        for (row_nodes, captured) |node, whole| {
            if (whole != .none) related[node.index] = whole;
        }
        if (allRelated(related)) return;
        var by_type = try RowNodeIndex.init(self.allocator, row_nodes);
        defer by_type.deinit(self.allocator);
        const requirements = try self.genericRequirements(scope, &by_type);
        defer self.allocator.free(requirements);
        while (true) {
            try self.relateGenericRequirements(scope, requirements, &by_type, related);
            if (!try self.settleRowNodes(&by_type, related)) break;
        }
        for (row_nodes, captured) |node, *whole| {
            if (whole.* != .none) continue;
            const ty = related[node.index].get() orelse continue;
            if (self.describesWholeValue(ty)) whole.* = .some(ty);
        }
    }

    /// A requirement's types over its scope's variables, all generic.
    const GenericRequirement = struct {
        /// With each row node read as its position's variable.
        dispatcher: TypeId,
        callable: TypeId,
        /// With each row node the record or tag union it is.
        structure: TypeId,
    };

    /// The types of `scope`'s requirements, whose row nodes are `row_nodes`.
    /// Caller frees.
    fn genericRequirements(self: *Program, scope: RequirementScope, row_nodes: *const RowNodeIndex) Allocator.Error![]GenericRequirement {
        const generic = try self.genericBound(scope.vars.len);
        defer self.allocator.free(generic);
        const env: types.Env = .{ .module = scope.module, .vars = scope.vars, .bound = generic };
        const requirements = try self.allocator.alloc(GenericRequirement, scope.params.len);
        errdefer self.allocator.free(requirements);
        for (scope.params, requirements) |param, *requirement| {
            const dispatcher = try self.converter().convert(scope.module, param.dispatcher_ty, env);
            const callable = try self.converter().convert(scope.module, param.callable_ty, env);
            requirement.* = .{
                .dispatcher = try self.readRowNodes(dispatcher, row_nodes),
                .callable = try self.readRowNodes(callable, row_nodes),
                .structure = callable,
            };
        }
        return requirements;
    }

    /// `ty`, over a scope's variables, with each of `row_nodes` in it read as
    /// its position's variable.
    fn readRowNodes(self: *Program, ty: TypeId, row_nodes: *const RowNodeIndex) Allocator.Error!TypeId {
        if (row_nodes.row_nodes.len == 0) return ty;
        return try self.rewriteTypeWithRowNodes(self.allocator, ty, null, null, row_nodes, .root_and_parts, .keep);
    }

    /// Relate what the requirements `requirements` of `scope` determine, until
    /// they determine no more (`relateThroughRequirements`).
    fn relateGenericRequirements(self: *Program, scope: RequirementScope, requirements: []const GenericRequirement, by_type: *const RowNodeIndex, related: []Related) Allocator.Error!void {
        const count = scope.vars.len;
        const row_nodes = scope.row_nodes;
        const partial = try self.allocator.alloc(TypeId, count);
        defer self.allocator.free(partial);
        const structures = try self.allocator.alloc(TypeId, row_nodes.len);
        defer self.allocator.free(structures);
        const unresolved: UnresolvedRowNodes = .{ .row_nodes = row_nodes, .structures = structures };
        var changed = true;
        while (changed and !allRelated(related)) {
            changed = false;
            // A whole value determines the variables of its record or tag
            // union.
            for (row_nodes) |node| {
                const whole = related[node.index].get() orelse continue;
                if (try self.relateDetermined(&.{.{ node.ty, whole }}, row_nodes, related)) changed = true;
            }
            try self.bindPlaceholders(related, partial);
            for (row_nodes, structures) |node, *structure| structure.* = related[node.index].get() orelse try self.plainRowNode(by_type, node, partial);
            for (scope.params, requirements) |param, requirement| {
                const dispatcher = try self.substitute(self.allocator, requirement.dispatcher, partial);
                if (try self.mentionsPlaceholder(dispatcher)) continue;
                const callable = try self.substitute(self.allocator, requirement.callable, partial);
                const method_target, const method_formal = switch (try self.resolveRequirement(.{ .module = scope.module, .method = param.method, .structural = param.structural.get(), .dispatcher = dispatcher, .callable = callable })) {
                    .target => |target| .{ target, try self.store.intern(.{ .function = .{ .args = self.worker(target).params, .ret = self.worker(target).ret, .effectful = false } }) },
                    .callable_eval => |eval| .{ eval.wrapper, try self.entryFormal(eval.entry) },
                    .structural, .crash, .scope_variable, .evidence_only => continue,
                };
                // The method's own type at the requirement's callable: its
                // variables the callable determines take those types, the
                // rest stay placeholders.
                const method_worker = self.worker(method_target).*;
                var agreements: std.ArrayList([2]TypeId) = .empty;
                defer agreements.deinit(self.allocator);
                const method_related = try self.relateVariablesAgreeing(self.allocator, &.{.{ method_formal, callable }}, method_worker.scheme_vars.len, null, &.{}, null, &agreements, .by_name, unresolved) orelse continue;
                defer self.allocator.free(method_related);
                // A method variable the callable names at two positions is
                // one type, so a placeholder at one of them is the type the
                // other holds there: `List.map` at the callable
                // `(List(Bool), (Bool -> e)) -> List(U8)` fixes `e` to `U8`.
                if (try self.relatePlaceholders(agreements.items, unresolved, related)) changed = true;
                const method_bound = try self.allocator.alloc(TypeId, method_related.len);
                defer self.allocator.free(method_bound);
                for (method_related, method_bound, 0..) |ty, *slot, index| slot.* = ty.get() orelse try self.store.variable(placeholder_base + @as(u32, @intCast(count + index)));
                const method_ty = try self.plainValue(method_formal, method_bound);
                if (try self.relateDetermined(&.{.{ requirement.structure, method_ty }}, row_nodes, related)) changed = true;
            }
        }
    }

    /// Fill what `related` leaves out from `pairs`, each a type over the
    /// variables `related` is indexed by and the type it is equal to: a
    /// variable takes the type at its position, and a row node of `row_nodes`
    /// the whole value at its own (`describesWholeValue`), once that type
    /// names no placeholder. The equal types come from methods taken by their
    /// names, so a pair can be apart (`Relation.by_name`), and then nothing is
    /// filled. Returns whether anything was filled.
    fn relateDetermined(self: *Program, pairs: []const [2]TypeId, row_nodes: []const RowNode, related: []Related) Allocator.Error!bool {
        const wholes = try self.allocator.alloc(Related, row_nodes.len);
        defer self.allocator.free(wholes);
        @memset(wholes, .none);
        const found = try self.relateVariablesAgreeing(self.allocator, pairs, related.len, null, row_nodes, wholes, null, .by_name, .{}) orelse return false;
        defer self.allocator.free(found);
        for (row_nodes, wholes) |node, whole| {
            const ty = whole.get() orelse continue;
            if (self.describesWholeValue(ty)) found[node.index] = whole;
        }
        var filled = false;
        for (related, found) |*slot, determined| {
            if (slot.* != .none) continue;
            const ty = determined.get() orelse continue;
            if (try self.mentionsPlaceholder(ty)) continue;
            slot.* = .some(ty);
            filled = true;
        }
        return filled;
    }

    /// Fill the variables `related` leaves unrelated from `pairs`, each a
    /// pair of types that are equal: where one side holds a variable's
    /// placeholder (`placeholder_base`), the variable is the type the other
    /// side holds at that position, once that type names no placeholder. The
    /// placeholder of a row node of `unresolved` takes only a whole value
    /// (`describesWholeValue`), and its record or tag union equals the other
    /// side too. Returns whether any variable was filled.
    fn relatePlaceholders(self: *Program, pairs: []const [2]TypeId, unresolved: UnresolvedRowNodes, related: []Related) Allocator.Error!bool {
        const store = &self.store;
        var filled = false;
        var pending: std.ArrayList([2]TypeId) = .empty;
        defer pending.deinit(self.allocator);
        // Comparing one pair again fills nothing further.
        var seen: std.AutoHashMapUnmanaged(TypePairKey, void) = .empty;
        defer seen.deinit(self.allocator);
        try pending.appendSlice(self.allocator, pairs);
        while (pending.pop()) |pair| {
            if (pair[0] == pair[1]) continue;
            if ((try seen.getOrPut(self.allocator, .{ .left = pair[0], .right = pair[1] })).found_existing) continue;
            if (@import("builtin").is_test) self.test_type_pairs += 1;
            const lhs = store.get(pair[0]);
            const rhs = store.get(pair[1]);
            const placeholder: ?struct { index: u32, ty: TypeId } = if (lhs == .variable and lhs.variable >= placeholder_base)
                .{ .index = lhs.variable - placeholder_base, .ty = pair[1] }
            else if (rhs == .variable and rhs.variable >= placeholder_base)
                .{ .index = rhs.variable - placeholder_base, .ty = pair[0] }
            else
                null;
            if (placeholder) |found| {
                if (found.index >= related.len) invariant("a placeholder names a variable past the relation");
                if (unresolved.structureOf(placeholder_base + found.index)) |structure| {
                    if (store.get(found.ty) == .variable) continue;
                    try pending.append(self.allocator, .{ structure, found.ty });
                    if (!self.describesWholeValue(found.ty)) continue;
                }
                if (related[found.index] != .none or try self.mentionsPlaceholder(found.ty)) continue;
                related[found.index] = .some(found.ty);
                filled = true;
                continue;
            }
            if (std.meta.activeTag(lhs) != std.meta.activeTag(rhs)) {
                // A nominal shares its backing's representation, and Bool is
                // the tag union `[False, True]`.
                if (lhs == .nominal and lhs.nominal.has_backing) {
                    try pending.append(self.allocator, .{ try self.converter().backing(pair[0]), pair[1] });
                } else if (rhs == .nominal and rhs.nominal.has_backing) {
                    try pending.append(self.allocator, .{ pair[0], try self.converter().backing(pair[1]) });
                } else if (lhs == .primitive and lhs.primitive == .bool and rhs == .tag_union) {
                    try pending.append(self.allocator, .{ try self.boolUnion(), pair[1] });
                } else if (rhs == .primitive and rhs.primitive == .bool and lhs == .tag_union) {
                    try pending.append(self.allocator, .{ pair[0], try self.boolUnion() });
                }
                continue;
            }
            switch (lhs) {
                .list => |elem| try pending.append(self.allocator, .{ elem, rhs.list }),
                .box => |payload| try pending.append(self.allocator, .{ payload, rhs.box }),
                .tuple => |items| {
                    const other = store.span(rhs.tuple);
                    if (store.span(items).len == other.len) for (store.span(items), other) |a, b| try pending.append(self.allocator, .{ a, b });
                },
                .function => |function| {
                    const other = rhs.function;
                    if (store.span(function.args).len == store.span(other.args).len) {
                        for (store.span(function.args), store.span(other.args)) |a, b| try pending.append(self.allocator, .{ a, b });
                        try pending.append(self.allocator, .{ function.ret, other.ret });
                    }
                },
                .nominal => |nominal| if (std.meta.eql(nominal.decl, rhs.nominal.decl)) {
                    for (store.nominalArgs(nominal), store.nominalArgs(rhs.nominal)) |a, b| try pending.append(self.allocator, .{ a, b });
                },
                .record => |record| {
                    const fields = store.fieldSpan(record.fields);
                    const other = store.fieldSpan(rhs.record.fields);
                    var matched: usize = 0;
                    for (fields) |field| for (other) |candidate| {
                        if (candidate.name != field.name) continue;
                        try pending.append(self.allocator, .{ field.ty, candidate.ty });
                        matched += 1;
                    };
                    // Rows naming the same fields have equal remainders.
                    if (matched == fields.len and matched == other.len) {
                        if (record.ext.get()) |ext| if (rhs.record.ext.get()) |other_ext| try pending.append(self.allocator, .{ ext, other_ext });
                    }
                },
                .tag_union => |tag_union| {
                    const tags = store.tagSpan(tag_union.tags);
                    const other = store.tagSpan(rhs.tag_union.tags);
                    var matched: usize = 0;
                    for (tags) |tag| for (other) |candidate| {
                        if (candidate.name != tag.name or store.span(candidate.payloads).len != store.span(tag.payloads).len) continue;
                        for (store.span(tag.payloads), store.span(candidate.payloads)) |a, b| try pending.append(self.allocator, .{ a, b });
                        matched += 1;
                    };
                    // Rows naming the same tags have equal remainders.
                    if (matched == tags.len and matched == other.len) {
                        if (tag_union.ext) |ext| if (rhs.tag_union.ext) |other_ext| try pending.append(self.allocator, .{ ext, other_ext });
                    }
                },
                .primitive, .empty_record, .variable => {},
            }
        }
        return filled;
    }

    /// Whether `root` names a placeholder variable (`placeholder_base`).
    fn mentionsPlaceholder(self: *Program, root: TypeId) Allocator.Error!bool {
        var visited: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer visited.deinit(self.allocator);
        var stack: std.ArrayList(TypeId) = .empty;
        defer stack.deinit(self.allocator);
        try stack.append(self.allocator, root);
        while (stack.pop()) |ty| {
            if ((try visited.getOrPut(self.allocator, ty)).found_existing) continue;
            switch (self.store.get(ty)) {
                .variable => |index| if (index >= placeholder_base) return true,
                .primitive, .empty_record => {},
                .record => |record| {
                    for (self.store.fieldSpan(record.fields)) |field| try stack.append(self.allocator, field.ty);
                    if (record.ext.get()) |ext| try stack.append(self.allocator, ext);
                    try stack.appendSlice(self.allocator, self.store.paddingTypes(record));
                },
                .tuple => |items| try stack.appendSlice(self.allocator, self.store.span(items)),
                .tag_union => |tag_union| {
                    for (self.store.tagSpan(tag_union.tags)) |tag| try stack.appendSlice(self.allocator, self.store.span(tag.payloads));
                    if (tag_union.ext) |ext| try stack.append(self.allocator, ext);
                },
                .list => |elem| try stack.append(self.allocator, elem),
                .box => |payload| try stack.append(self.allocator, payload),
                .nominal => |nominal| try stack.appendSlice(self.allocator, self.store.nominalArgs(nominal)),
                .function => |function| {
                    try stack.appendSlice(self.allocator, self.store.span(function.args));
                    try stack.append(self.allocator, function.ret);
                },
            }
        }
        return false;
    }

    /// What resolves `requirement`, seen from the module that states it: the
    /// method its dispatcher's owner registers; a structural derivation
    /// where the owner registers none; a crash where no value of the
    /// dispatcher can exist; a checked-error crash where the dispatcher has
    /// neither; and for a scope variable, a structural method over its
    /// descriptor for a method descriptors carry, at the interface they
    /// carry it at (`isOverrideInterface`), or else its scope's dictionary.
    pub fn resolveRequirement(self: *Program, requirement: DictRequirement) Allocator.Error!RequirementResolution {
        const method_text = self.module(requirement.module).nameStore().methodNameText(requirement.method);
        switch (self.store.get(requirement.dispatcher)) {
            .variable => |index| {
                // A descriptor carries these methods at their override
                // interfaces alone. A requirement naming one of them at any
                // other type is an ordinary method's.
                if (std.meta.stringToEnum(StructuralMethod, method_text)) |method| {
                    if (try self.isOverrideInterface(method, requirement.dispatcher, requirement.callable))
                        return .{ .structural = .{ .method = method, .over = requirement.dispatcher } };
                }
                return .{ .scope_variable = index };
            },
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => {},
        }
        if (self.methodOwner(requirement.dispatcher)) |owned| {
            if (self.registeredMethod(requirement.module, owned.module, owned.owner, method_text)) |found| switch (found) {
                .rejected => return .{ .crash = .checked_error },
                .target => |target| switch (target.kind) {
                    .procedure => |procedure| return .{ .target = try self.templateRefWorker(procedure.template) },
                    .structural => |kind| return structuralResolution(kind, requirement.dispatcher),
                    .callable_binding => |binding| {
                        const entry = try self.callableEvalEntryWorker(requirement.module, self.callableEvalBinding(binding));
                        return .{ .callable_eval = .{ .wrapper = self.callableEvalWrapperId(self.callableEvalBinding(binding)), .entry = entry } };
                    },
                    .local_proc => return .evidence_only,
                },
            };
        }
        var structural_ty = requirement.dispatcher;
        while (self.store.get(structural_ty) == .nominal) structural_ty = try self.converter().backing(structural_ty);
        const uninhabited = switch (self.store.get(structural_ty)) {
            .tag_union => |tag_union| tag_union.tags.len == 0 and tag_union.ext == null,
            .primitive, .empty_record, .record, .tuple, .list, .box, .nominal, .function, .variable => false,
        };
        if (uninhabited) return switch (static_dispatch.unpinnedDispatchResolution(requirement.structural)) {
            .structural => structuralResolution(requirement.structural.?, requirement.dispatcher),
            .unreachable_value => .{ .crash = .unreachable_value },
        };
        // A nominal's descriptor composes every override at the nominal's
        // arguments, including an override whose `where` clause those
        // arguments do not satisfy. Checking reports a missing method at
        // every dispatch that reaches such a requirement, so it crashes as
        // that checked error.
        const kind = requirement.structural orelse return .{ .crash = .checked_error };
        return structuralResolution(kind, requirement.dispatcher);
    }

    /// The structural resolution of derivation `kind` over `dispatcher`.
    fn structuralResolution(kind: static_dispatch.StructuralKind, dispatcher: TypeId) RequirementResolution {
        return switch (kind) {
            .equality, .hash => .{ .structural = .{ .method = structuralMethodOf(kind), .over = dispatcher } },
            .parser, .encoder, .map, .map_effectful => .evidence_only,
        };
    }

    /// The structural method of derivation `kind`. Derived codecs and maps
    /// are selected by checking at the dispatch they serve, so a requirement
    /// resolved from a type alone compares or hashes.
    fn structuralMethodOf(kind: static_dispatch.StructuralKind) StructuralMethod {
        return switch (kind) {
            .equality => .is_eq,
            .hash => .to_hash,
            .parser, .encoder, .map, .map_effectful => invariant("a structural codec or map requirement resolved from a type alone, which checking records at its dispatch"),
        };
    }

    /// The method owner of `ty`, with the module whose names the owner is
    /// expressed in (a builtin owner names no module's).
    fn methodOwner(self: *Program, ty: TypeId) ?struct { module: ?ModuleIndex, owner: static_dispatch.MethodOwner } {
        return switch (self.store.get(ty)) {
            .primitive => |primitive| .{ .module = null, .owner = .{ .builtin = checked.builtinOwnerForPrimitive(primitive) } },
            .list => .{ .module = null, .owner = .{ .builtin = .list } },
            .box => .{ .module = null, .owner = .{ .builtin = .box } },
            .nominal => |nominal| blk: {
                const view = self.module(nominal.decl.module);
                const declaration = view.types().nominalDeclarationById(nominal.decl.decl.get().?);
                break :blk .{ .module = nominal.decl.module, .owner = if (nominal.builtin) |builtin| (if (builtin == .try_)
                    .{ .nominal = declaration.nominal }
                else
                    .{ .builtin = static_dispatch.builtinOwnerForCheckedBuiltin(builtin) }) else .{ .nominal = declaration.nominal } };
            },
            .empty_record, .record, .tuple, .tag_union, .function, .variable => null,
        };
    }

    /// The registration of `owner.method_text`, as `scope_module` names the
    /// owner: an owner's methods live in its declaring module's registry
    /// alone, Builtin's for a builtin owner.
    fn registeredMethod(self: *Program, scope_module: ModuleIndex, owner_module: ?ModuleIndex, owner: static_dispatch.MethodOwner, method_text: []const u8) ?static_dispatch.CheckedMethodLookup {
        const owner_names = self.module(owner_module orelse scope_module).nameStore();
        const declaring = switch (owner) {
            .builtin => self.builtinModule(),
            .nominal => self.module(owner_module orelse scope_module),
        };
        return methodIn(declaring, owner_names, owner, method_text);
    }

    /// The Builtin module, which declares every builtin owner's methods.
    fn builtinModule(self: *Program) *const types.ModuleView {
        if (self.builtin_module) |index| return self.module(index);
        for (self.modules.views.items) |*view| {
            if (view.view.module_env.module_role == .builtin) {
                self.builtin_module = view.index;
                return view;
            }
        }
        invariant("a program reaches a builtin owner's method without the Builtin module");
    }

    fn methodIn(view: *const types.ModuleView, owner_names: anytype, owner: static_dispatch.MethodOwner, method_text: []const u8) ?static_dispatch.CheckedMethodLookup {
        const view_owner = static_dispatch.methodOwnerInImportedStore(owner_names, view.nameStore(), owner) orelse return null;
        const method = view.nameStore().lookupMethodName(method_text) orelse return null;
        return view.view.method_registry.lookup(.{ .owner = view_owner, .method = method });
    }

    /// The worker of an adapter function value (see `WorkerKey.adapter`) the
    /// body of `outer_creator` packs.
    pub fn adapterWorker(self: *Program, outer_creator: WorkerId, from: TypeId, to: TypeId) Allocator.Error!WorkerId {
        const outer = self.reuseOriginal(outer_creator);
        const key: WorkerKey = .{ .adapter = .{ .outer = outer, .from = from, .to = to } };
        if (self.worker_ids.get(key)) |existing| return existing;

        const outer_worker = self.worker(outer).*;
        const signature = switch (self.store.get(to)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("an adapted function value's type is not a function type"),
        };
        // An adapter between closed types takes no descriptor.
        const variable_free = self.store.isVariableFree(from) and self.store.isVariableFree(to);
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = try self.generatedWorkerIdentity(key, outer_worker.module, @backingInt(id), &.{}),
            .emission_unit = .isolated,
            .args = .empty(),
            .ret_layout = .zst,
            .abi = .erased_record,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = outer_worker.module,
            .scheme_vars = if (variable_free) &.{} else outer_worker.scheme_vars,
            .row_nodes = if (variable_free) &.{} else outer_worker.row_nodes,
            .generic_row_nodes = if (variable_free) &.{} else outer_worker.generic_row_nodes,
            .dictionary_params = &.{},
            .params = try self.arena.allocator().dupe(TypeId, self.store.span(signature.args)),
            .ret = signature.ret,
            .capture_types = try self.arena.allocator().dupe(TypeId, &.{from}),
        });
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        return id;
    }

    /// What the function value of lambda or closure expression `expr`
    /// captures: the binders of enclosing bodies whose values it needs,
    /// which are its own captures and those of the local procedures its
    /// body uses (`NestedProcSite.runtime_captures`).
    pub fn siteCaptures(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error![]const checked.CheckedCapture {
        try self.indexBodyMetadata(module_index);
        const site_index = self.sites_by_expr.get(.{ .module = module_index, .expr = expr }) orelse
            invariant("a lambda or closure has no nested procedure site");
        return try self.runtimeCaptures(self.module(module_index), site_index);
    }

    /// The runtime captures of nested procedure site `site_index` of `view`.
    /// A scheme alias owns no value: each of its uses lowers the callable it
    /// names, whose own captures the site lists, so it takes no capture. A
    /// promoted method of a body-declared type, which another local
    /// procedure refers to, is a top-level procedure and takes none either.
    pub fn runtimeCaptures(self: *Program, view: *const types.ModuleView, site_index: anytype) Allocator.Error![]const checked.CheckedCapture {
        const table = view.view.nested_proc_sites;
        const span = table.sites.items()[site_index].runtime_captures;
        const listed = table.runtime_captures.items()[span.start..][0..span.len];
        const bodies = view.bodies();
        try bodies.demandIndex();
        var kept: std.ArrayList(checked.CheckedCapture) = .empty;
        for (listed) |capture| {
            const binder = bodies.binder(capture.pattern);
            if (binder.is_scheme_alias or binder.is_promoted or binder.destructured_alias != null) continue;
            try kept.append(self.arena.allocator(), capture);
        }
        return kept.items;
    }

    /// The worker evaluating default expression `expr` of `module_index`.
    pub fn defaultWorker(self: *Program, module_index: ModuleIndex, expr: ExprId) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .default = .{ .module = module_index, .expr = expr } };
        if (self.worker_ids.get(key)) |existing| return existing;
        const view = self.module(module_index);
        // The default's type is the field's type at a fresh instantiation of
        // its declaration's parameters (design.md "Defaulted Fields"): each
        // construction takes the types its field gives those variables, the
        // variables of the default's checked scheme, whose literal
        // requirements are the worker's literal arguments.
        try view.bodies().demandIndex();
        const default_ty = view.bodies().exprType(expr);
        const table = view.view.checked_procedure_templates;
        const scheme = table.defaultScheme(@backingInt(expr));
        const scheme_vars = table.defaultSchemeVars(scheme);
        const literal_requirements = table.defaultLiteralRequirements(scheme);
        const bound = try self.arena.allocator().alloc(TypeId, scheme_vars.len);
        for (bound, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
        const ret = try self.converter().convert(module_index, default_ty, .{ .module = module_index, .vars = scheme_vars, .bound = bound });
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = try self.workerIdentity(key);
        const imported = !self.ownsModule(module_index);
        const proc = if (imported) try self.addImportedProc(identity, module_index, .roc) else try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = .isolated,
            .args = .empty(),
            .ret_layout = .zst,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = scheme_vars,
            .dictionary_params = &.{},
            .params = &.{},
            .ret = ret,
            .literal_params = @intCast(literal_requirements.len),
            .literal_scopes = try self.arena.allocator().dupe([]const checked.LiteralRequirement, &.{literal_requirements}),
            .imported = imported,
            .lowered = imported,
            .queued = true,
        });
        try self.worker_ids.put(self.allocator, key, id);
        if (imported) {
            // A default is called directly, with its variables' descriptors.
            try self.declareImportedTemplateSignature(id);
            self.bindImportedInterface(id);
        } else {
            try self.worklist.append(self.allocator, id);
        }
        return id;
    }

    /// The initializer of static data request `index` (see
    /// `WorkerKey.static_data`).
    pub fn staticDataWorker(self: *Program, index: u32, request: Common.StaticDataRequest, module_index: ModuleIndex) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .static_data = index };
        if (self.worker_ids.get(key)) |existing| return existing;
        const ret = try self.converter().convert(module_index, request.checked_type, .{ .module = module_index, .vars = &.{}, .bound = &.{} });
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = self.programLocalIdentity("boxy.static_data", @backingInt(id)),
            .emission_unit = .isolated,
            .args = .empty(),
            .ret_layout = .zst,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = &.{},
            .dictionary_params = &.{},
            .params = &.{},
            .ret = ret,
            .static_data_request = request,
        });
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        return id;
    }

    /// The static data slot holding the value of `expr`, a value-form
    /// expression of `module_index` that its body keeps
    /// (`CompileTimeRootTable.inline_literals`). Its initializer
    /// (`WorkerKey.inline_literal`) builds the expression once, and static
    /// data materialization freezes what it builds, so a read allocates
    /// nothing and the value's reference count is the static one.
    pub fn inlineLiteralSlot(self: *Program, module_index: ModuleIndex, expr: ExprId, ty: TypeId) Allocator.Error!LIR.StaticDataId {
        const key: WorkerKey = .{ .inline_literal = .{ .module = module_index, .expr = expr, .ty = ty } };
        if (self.worker_ids.get(key)) |existing| return self.inline_literal_slots.get(existing).?;
        if (!self.store.isClosed(ty)) invariant("a value-form expression a body keeps has an open type");
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = self.programLocalIdentity("boxy.inline_literal", @backingInt(id)),
            .emission_unit = .isolated,
            .args = .empty(),
            .ret_layout = .zst,
            .is_static_initializer = true,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = &.{},
            .dictionary_params = &.{},
            .params = &.{},
            .ret = ty,
        });
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        const slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.result.static_data_values.items.len));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .some(proc),
            .layout_idx = try self.layouts.layoutOf(ty),
        });
        try self.inline_literal_slots.put(self.allocator, id, slot);
        return slot;
    }

    /// The wrapper of root request `index` (see `WorkerKey.root`).
    pub fn rootWorker(self: *Program, index: u32, request: checked.RootRequest, module_index: ModuleIndex) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .root = index };
        if (self.worker_ids.get(key)) |existing| return existing;
        const fn_ty = try self.converter().convert(module_index, request.checked_type, .{ .module = module_index, .vars = &.{}, .bound = &.{} });
        const signature = switch (self.store.get(fn_ty)) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a procedure root's checked type is not a function type"),
        };
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = self.programLocalIdentity("boxy.root", @backingInt(id)),
            .emission_unit = .isolated,
            .args = .empty(),
            .ret_layout = .zst,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = &.{},
            .dictionary_params = &.{},
            .params = try self.arena.allocator().dupe(TypeId, self.store.span(signature.args)),
            .ret = signature.ret,
            .root_request = request,
        });
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        return id;
    }

    /// The workers whose scopes `worker_id` runs in and that own literal
    /// literal requirements, innermost first (the order the worker's literal
    /// arguments take): the worker itself where its own scope has
    /// literal requirements, then each enclosing lambda scope that does.
    pub fn scopeOwners(self: *Program, allocator: Allocator, worker_id: WorkerId) Allocator.Error![]WorkerId {
        var owners = std.ArrayList(WorkerId).empty;
        errdefer owners.deinit(allocator);
        var current = worker_id;
        while (true) {
            const scoped = self.worker(current).*;
            const outer: ?WorkerId = switch (scoped.key) {
                .lambda => |lambda| lambda.outer,
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => null,
            };
            const own = if (outer) |o| scoped.literal_scopes.len != self.worker(o).literal_scopes.len else scoped.literal_scopes.len != 0;
            if (own) try owners.append(allocator, current);
            current = outer orelse break;
        }
        return try owners.toOwnedSlice(allocator);
    }

    /// The literal thunks of `worker_id` whose scheme takes `bound`, each
    /// an erased worker taking no arguments, one per literal requirement of its
    /// scopes in literal argument order: what an instantiation checking
    /// recorded no edge for passes as the worker's literal arguments
    /// (design.md "Literal Arguments").
    pub fn literalThunks(self: *Program, allocator: Allocator, worker_id: WorkerId, bound: []const TypeId) Allocator.Error![]WorkerId {
        const owners = try self.scopeOwners(allocator, worker_id);
        defer allocator.free(owners);
        var thunks = std.ArrayList(WorkerId).empty;
        errdefer thunks.deinit(allocator);
        for (owners) |owner| {
            const owner_worker = self.worker(owner).*;
            const owner_bound = bound[0..owner_worker.scheme_vars.len];
            for (0..owner_worker.literal_scopes[0].len) |literal_requirement| {
                try thunks.append(allocator, try self.literalThunkWorker(owner, owner_bound, @intCast(literal_requirement)));
            }
        }
        return try thunks.toOwnedSlice(allocator);
    }

    /// The row conversion worker of `module_index` from `from` to `to` (see
    /// `WorkerKey.convert`).
    pub fn convertWorker(self: *Program, module_index: ModuleIndex, from: TypeId, to: TypeId) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .convert = .{ .module = module_index, .from = from, .to = to } };
        if (self.worker_ids.get(key)) |existing| return existing;
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = try self.generatedWorkerIdentity(key, module_index, @backingInt(id), &.{}),
            .emission_unit = LIR.EmissionUnit.module(@backingInt(module_index)),
            .args = .empty(),
            .ret_layout = .zst,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = &.{},
            .dictionary_params = &.{},
            .params = try self.arena.allocator().dupe(TypeId, &.{from}),
            .ret = to,
        });
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        return id;
    }

    /// An erased worker that the object of module `module_index` defines
    /// under `identity`.
    fn addImportedErasedWorker(self: *Program, key: WorkerKey, module_index: ModuleIndex, scheme_vars: []const checked.CheckedTypeId, params: []const TypeId, ret: TypeId, identity: LIR.ProcIdentity) Allocator.Error!WorkerId {
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.addImportedProc(identity, module_index, .erased_record);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = scheme_vars,
            .dictionary_params = &.{},
            .params = params,
            .ret = ret,
            .imported = true,
            .lowered = true,
            .queued = true,
        });
        try self.worker_ids.put(self.allocator, key, id);
        return id;
    }

    /// Whether inspection calls the `to_inspect` method `method` through its
    /// use's entry (`WorkerKey.inspect_use`): the method takes a dictionary or
    /// a literal argument, which only the use's evidence names.
    fn inspectedThroughUse(self: *Program, method: WorkerId) bool {
        const target = self.worker(method);
        return target.dictionary_params.len != 0 or target.literal_params != 0;
    }

    /// The erased entry of inspection's use `use`, a `T -> Str` over the
    /// owner's type variables and the literals they leave open
    /// (`WorkerKey.inspect_use`).
    pub fn inspectUseWorker(self: *Program, use: InspectUse) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .inspect_use = use };
        if (self.worker_ids.get(key)) |existing| return existing;
        const view = self.module(use.module).view;
        const override = inspectOverrideOf(view, use);
        const callable_ty = override.callable_ty;
        const arena = self.arena.allocator();
        const scheme_vars = try self.converter().typeVariables(arena, use.module, callable_ty);
        const bound = try arena.alloc(TypeId, scheme_vars.len);
        for (bound, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
        const function = switch (self.store.get(try self.converter().convert(use.module, callable_ty, .{ .module = use.module, .vars = scheme_vars, .bound = bound }))) {
            .function => |function| function,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("inspection's use of a method is no function"),
        };
        const params = try arena.dupe(TypeId, self.store.span(function.args));
        const identity = try self.workerIdentity(key);
        // The use reads its module's evidence and literal roots, so that
        // module's object defines the entry, and any other unit imports it.
        const id = if (self.ownsModule(use.module))
            try self.addErasedWorkerWithIdentity(key, use.module, scheme_vars, params, function.ret, identity, LIR.EmissionUnit.module(@backingInt(use.module)))
        else
            try self.addImportedErasedWorker(key, use.module, scheme_vars, params, function.ret, identity);
        // The use's own scope holds the literals the owner's type arguments
        // leave open (design.md "Literal Arguments").
        const literal_requirements = poolSlice(checked.LiteralRequirement, view.checked_procedure_templates.literal_requirements_pool.items(), override.literal_requirements);
        const entry = self.worker(id);
        entry.literal_params = @intCast(literal_requirements.len);
        entry.literal_scopes = try arena.dupe([]const checked.LiteralRequirement, &.{literal_requirements});
        return id;
    }

    /// The override whose use by inspection `use` names, in its module `view`.
    pub fn inspectOverrideOf(view: checked.ImportedModuleView, use: InspectUse) static_dispatch.InspectOverride {
        return view.method_registry.inspectOverrideAt(use.entry) orelse
            invariant("inspection's use of a method names a registry entry that holds no override");
    }

    /// The dictionary entry of template worker `target`.
    pub fn methodEntryWorker(self: *Program, target: WorkerId) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .method_entry = target };
        if (self.worker_ids.get(key)) |existing| return existing;
        const target_worker = self.worker(target).*;
        const identity = try self.workerIdentity(key);
        if (target_worker.imported) {
            // The entry of an imported template is its object's.
            const id = try self.addImportedErasedWorker(key, target_worker.module, target_worker.scheme_vars, target_worker.params, target_worker.ret, identity);
            const entry = self.worker(id);
            entry.row_nodes = target_worker.row_nodes;
            entry.generic_row_nodes = target_worker.generic_row_nodes;
            return id;
        }
        // The entry is its target module's own, emitted with the target, so
        // it shares that module's emission unit and its call demands the
        // target's ownership variants as any call inside the module does.
        const id = try self.addErasedWorkerWithIdentity(key, target_worker.module, target_worker.scheme_vars, target_worker.params, target_worker.ret, identity, LIR.EmissionUnit.module(@backingInt(target_worker.module)));
        // The entry runs in its target's scopes, whose descriptors,
        // dictionaries, and literal arguments it captures.
        const entry = self.worker(id);
        entry.row_nodes = target_worker.row_nodes;
        entry.generic_row_nodes = target_worker.generic_row_nodes;
        entry.dict_scopes = target_worker.dict_scopes;
        entry.dict_scope_params = target_worker.dict_scope_params;
        entry.literal_scopes = target_worker.literal_scopes;
        return id;
    }

    /// The thunk of literal requirement `literal requirement` of the own scope of `target`
    /// instantiated at `bound` (`WorkerKey.literal_thunk`).
    pub fn literalThunkWorker(self: *Program, target: WorkerId, bound: []const TypeId, literal_requirement: u32) Allocator.Error!WorkerId {
        {
            const target_worker = self.worker(target).*;
            if (target_worker.literal_scopes.len != 0 and literal_requirement < target_worker.literal_scopes[0].len) {
                const requirement = target_worker.literal_scopes[0][literal_requirement];
                // A polymorphic constant's instance is the compile-time root
                // of the constant at the instance's closed type. An instance
                // only inspection reaches has no root, and its thunk
                // computes the constant (design.md "Polymorphic Constants").
                if (requirement.site.kind == .constant_instance) {
                    const ty = try self.typeAtUse(target_worker.module, requirement.ty, .{ .module = target_worker.module, .vars = target_worker.scheme_vars, .bound = bound }, target_worker.generic_row_nodes);
                    if (try self.constantInstance(requirement.site, ty)) |instance| return try self.rootThunkEntry(instance.module, instance.root, ty);
                    if (@import("builtin").mode == .debug and !self.openInspectionReads(requirement.site)) {
                        invariant("a polymorphic constant is read at a closed instance no compile-time root evaluates");
                    }
                }
            }
        }
        const target_worker = self.worker(target).*;
        if (bound.len != target_worker.scheme_vars.len) invariant("a literal thunk's types differ from its target's scheme");
        if (target_worker.literal_scopes.len == 0 or literal_requirement >= target_worker.literal_scopes[0].len) invariant("a literal thunk names an literal_requirement its target's scope does not have");
        const requirement = target_worker.literal_scopes[0][literal_requirement];
        const ret_at_bound = try self.typeAtUse(target_worker.module, requirement.ty, .{ .module = target_worker.module, .vars = target_worker.scheme_vars, .bound = bound }, target_worker.generic_row_nodes);
        // A literal's conversion is its type's, so it has none at a variable.
        if (requirement.site.kind != .constant_instance and self.store.get(ret_at_bound) == .variable) invariant("a literal thunk converts its literal at a type variable");
        const generic = !try self.converter().representationClosed(ret_at_bound);
        const thunk_bound: []const TypeId = if (generic) blk: {
            const own = try self.arena.allocator().alloc(TypeId, bound.len);
            for (own, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
            // The thunk's body reads each row node as the record or tag
            // union it is, and only its descriptor as the whole value.
            for (target_worker.generic_row_nodes) |node| own[node.index] = node.ty;
            break :blk own;
        } else bound;
        const key: WorkerKey = .{ .literal_thunk = .{ .target = target, .bound = try self.store.intern(.{ .tuple = thunk_bound }), .literal_requirement = literal_requirement } };
        if (self.worker_ids.get(key)) |existing| return existing;
        if (!generic) return try self.addErasedWorker(key, target_worker.module, &.{}, &.{}, ret_at_bound, "boxy.literal_thunk");
        const ret = try self.typeAtUse(target_worker.module, requirement.ty, .{ .module = target_worker.module, .vars = target_worker.scheme_vars, .bound = thunk_bound }, target_worker.generic_row_nodes);
        const id = try self.addErasedWorker(key, target_worker.module, target_worker.scheme_vars, &.{}, ret, "boxy.literal_thunk");
        const thunk = self.worker(id);
        thunk.row_nodes = target_worker.generic_row_nodes;
        thunk.generic_row_nodes = target_worker.generic_row_nodes;
        return id;
    }

    /// The entry of the immortal callable of `literal_argument` root `root`
    /// of `module_index`, whose value has type `ty`. A polymorphic
    /// constant's stored instance is restored by a thunk of the reader's
    /// own (`rootRestoreWorker`). Otherwise it is the root's entry wrapper,
    /// which restores the stored value, or converts the literal where none
    /// is stored; in the compile-time program evaluating the root, the read
    /// of its slot once it completes (a validate-only root stores no value,
    /// so its wrapper converts for every reader).
    pub fn rootThunkEntry(self: *Program, module_index: ModuleIndex, root: checked.ComptimeRootId, ty: TypeId) Allocator.Error!WorkerId {
        const compile_time_root = self.module(module_index).view.compile_time_roots.root(root);
        const argument = compile_time_root.literal_argument orelse invariant("a literal argument root records no literal argument");
        const payload = compile_time_root.payloadFor(.boxy);
        if (argument.site.kind == .constant_instance and payload == .const_node)
            return try self.rootRestoreWorker(module_index, root, ty);
        if ((payload == .pending or payload == .unevaluated) and !argument.validate_only and self.evaluatesRoot(module_index, root))
            return try self.rootSlotThunkWorker(module_index, root, ty);
        const wrapper = self.wrapper_by_root.get(.{ .module = module_index, .root = root }) orelse
            invariant("a literal argument root has no entry wrapper");
        return try self.methodEntryWorker(try self.templateRefWorker(wrapper));
    }

    /// The thunk restoring the stored value of polymorphic constant
    /// instance root `root` of `module_index`, whose value has type `ty`
    /// (`WorkerKey.root_restore`).
    pub fn rootRestoreWorker(self: *Program, module_index: ModuleIndex, root: checked.ComptimeRootId, ty: TypeId) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .root_restore = .{ .module = module_index, .root = root } };
        if (self.worker_ids.get(key)) |existing| return existing;
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = try self.generatedWorkerIdentity(key, module_index, @backingInt(id), &.{ty});
        if (self.moduleUnit() != null) {
            const entry = try self.restores_by_identity.getOrPut(self.allocator, identity);
            if (entry.found_existing) {
                try self.worker_ids.put(self.allocator, key, entry.value_ptr.*);
                return entry.value_ptr.*;
            }
            entry.value_ptr.* = id;
        }
        return try self.addErasedWorkerWithIdentity(key, module_index, &.{}, &.{}, ty, identity, .isolated);
    }

    /// The thunk reading the compile-time value slot of literal argument root
    /// `root` of `module_index`, whose value has type `ty`
    /// (`WorkerKey.root_slot`).
    pub fn rootSlotThunkWorker(self: *Program, module_index: ModuleIndex, root: checked.ComptimeRootId, ty: TypeId) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .root_slot = .{ .module = module_index, .root = root } };
        if (self.worker_ids.get(key)) |existing| return existing;
        return try self.addErasedWorker(key, module_index, &.{}, &.{}, ty, "boxy.root_slot");
    }

    /// The structural method worker of `method`, generic over one type `a`
    /// whose descriptor it captures.
    pub fn structuralWorker(self: *Program, module_index: ModuleIndex, method: StructuralMethod) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .structural = method };
        if (self.worker_ids.get(key)) |existing| return existing;
        const a = try self.store.variable(0);
        const params: []const TypeId, const ret: TypeId = switch (method) {
            .is_eq => .{ try self.arena.allocator().dupe(TypeId, &.{ a, a }), try self.store.primitive(.bool) },
            .to_hash => blk: {
                const hasher = try self.store.primitive(.u64);
                break :blk .{ try self.arena.allocator().dupe(TypeId, &.{ a, hasher }), hasher };
            },
            .to_inspect => .{ try self.arena.allocator().dupe(TypeId, &.{a}), try self.store.primitive(.str) },
        };
        const id = try self.addErasedWorker(key, module_index, &.{}, params, ret, "boxy.structural");
        self.worker(id).structural_descs = 1;
        return id;
    }

    /// The worker of a derived map with the checked selection `map`.
    pub fn structuralMapWorker(self: *Program, module_index: ModuleIndex, map: StructuralMap) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .structural_map = map };
        if (self.worker_ids.get(key)) |existing| return existing;
        const input = try self.store.variable(0);
        const output = try self.store.variable(1);
        const selected = try self.store.variable(2 + map.payload_index);
        const mapped = try self.store.variable(2 + map.arity);
        const transform = try self.store.intern(.{ .function = .{ .args = &.{selected}, .ret = mapped, .effectful = map.effectful } });
        const params = try self.arena.allocator().dupe(TypeId, &.{ input, transform });
        const id = try self.addErasedWorker(key, module_index, &.{}, params, output, "boxy.structural_map");
        self.worker(id).structural_descs = 3 + map.arity;
        return id;
    }

    /// The method of a crashing dictionary slot (see
    /// `WorkerKey.crash_dictionary`). It reads no arguments and never
    /// returns.
    pub fn crashDictionaryWorker(self: *Program, module_index: ModuleIndex, kind: CrashDictionary) Allocator.Error!WorkerId {
        const key: WorkerKey = .{ .crash_dictionary = kind };
        if (self.worker_ids.get(key)) |existing| return existing;
        return try self.addErasedWorker(key, module_index, &.{}, &.{}, try self.store.emptyRecord(), "boxy.crash_dictionary");
    }

    fn addErasedWorker(self: *Program, key: WorkerKey, module_index: ModuleIndex, scheme_vars: []const checked.CheckedTypeId, params: []const TypeId, ret: TypeId, role: []const u8) Allocator.Error!WorkerId {
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const identity = switch (key) {
            // Only a compile-time program reads a root's slot.
            .root_slot => self.programLocalIdentity(role, @backingInt(id)),
            .root_restore => invariant("a root restore thunk names its identity by its value's type (`rootValueWorker`)"),
            .adapter, .structural, .structural_map, .crash_dictionary, .literal_thunk, .codec, .convert, .callable_eval_entry => try self.generatedWorkerIdentity(key, module_index, @backingInt(id), &.{}),
            .template, .lambda, .default, .method_entry, .inspect_use, .root, .static_data, .inline_literal => invariant("a worker a module's object defines is no generated erased worker"),
        };
        return try self.addErasedWorkerWithIdentity(key, module_index, scheme_vars, params, ret, identity, .isolated);
    }

    fn addErasedWorkerWithIdentity(self: *Program, key: WorkerKey, module_index: ModuleIndex, scheme_vars: []const checked.CheckedTypeId, params: []const TypeId, ret: TypeId, identity: LIR.ProcIdentity, emission_unit: LIR.EmissionUnit) Allocator.Error!WorkerId {
        const id: WorkerId = @fromBackingInt(@intCast(self.workers.items.len));
        const proc = try self.result.store.addProcSpec(.{
            .name = self.result.store.freshSyntheticSymbol(),
            .identity = identity,
            .emission_unit = emission_unit,
            .args = .empty(),
            .ret_layout = .zst,
            .abi = .erased_record,
        }, base.SourceLoc.none);
        try self.workers.append(self.allocator, .{
            .key = key,
            .proc = proc,
            .module = module_index,
            .scheme_vars = scheme_vars,
            .dictionary_params = &.{},
            .params = params,
            .ret = ret,
        });
        try self.worker_ids.put(self.allocator, key, id);
        try self.worklist.append(self.allocator, id);
        return id;
    }

    pub fn worker(self: *Program, id: WorkerId) *Worker {
        return &self.workers.items[@backingInt(id)];
    }

    /// The worker of a template reference, which names its module by digest.
    /// The body of the procedure binding a use names, and the module that
    /// owns it. A hosted binding is its hosted template's direct body.
    pub fn procedureBinding(self: *const Program, binding: checked.ProcedureBindingRef) struct { module: ModuleIndex, body: checked.ProcedureBindingBody } {
        return switch (binding) {
            .top_level => |top| blk: {
                const owner = self.moduleByKey(top.artifact);
                break :blk .{ .module = owner.index, .body = owner.view.top_level_procedure_bindings.bindings.items()[@backingInt(top.binding)].body };
            },
            .imported => |imported| blk: {
                const owner = self.moduleByKey(imported.artifact);
                const exported = self.exported_bindings.get(.{ .module = owner.index, .def = imported.def, .pattern = imported.pattern }) orelse
                    invariant("an imported procedure binding is not exported by its module");
                break :blk .{ .module = owner.index, .body = exported.body };
            },
            .platform_required => |required| blk: {
                const owner = self.moduleByKey(required.artifact);
                break :blk .{ .module = owner.index, .body = owner.view.top_level_procedure_bindings.bindings.items()[@backingInt(required.procedure_binding)].body };
            },
            .hosted => |hosted| .{ .module = self.moduleByKey(hosted.template.artifact).index, .body = .{ .direct_template = .{ .proc_value = hosted.proc, .template = .{ .checked = hosted.template } } } },
        };
    }

    /// The checked template a binding's direct body names. Checking binds
    /// every procedure to a checked template or a synthetic one wrapping it;
    /// lifted templates exist only after post-check lifting.
    pub fn directTemplate(template: checked_names.CallableProcedureTemplateRef) checked_names.ProcedureTemplateRef {
        return switch (template) {
            .checked => |ref| ref,
            .synthetic => |synthetic| synthetic.template,
            .lifted => invariant("a checked procedure binding names a lifted template, which only post-check lifting creates"),
        };
    }

    /// A compile-time root of a module of the program.
    pub const RootSlotKey = struct { module: ModuleIndex, root: checked.ComptimeRootId };

    /// A polymorphic constant, by its module and compile-time root, at a
    /// closed type.
    pub const ConstantInstanceKey = struct { module: [32]u8, constant: u32, ty: TypeId };

    /// The `constant_instance` root holding the value of the polymorphic
    /// constant `site` names at the closed type `ty` (design.md
    /// "Polymorphic Constants"), for a read whose instance no checked edge
    /// names: a frame deriving its literal arguments from its types, or a
    /// dictionary entry. Every root of one constant at one type holds one
    /// value, so the read takes one whose value this program has, stored or
    /// evaluated by this program. A root of a module whose evaluation comes
    /// after this program's (an app's root, read by the platform's
    /// evaluation) has neither, and is taken only where every root is such
    /// a one: code this program lowers can read an instance it does not
    /// evaluate, which the constant's wrapper computes where it is reached
    /// (`rootThunkEntry`). Among the roots it could take, the one chosen
    /// depends only on the modules' checked identities, never on the order
    /// the program lists them in (`precedesInstanceRoot`). A stored
    /// function value names the instance by its constant and type, never by
    /// this root (`stored_fn.Tag.constant_instance`). A sealed root is one
    /// of them: its type's variables no use fixes take their one sealed
    /// type here, as they do in the reading frame (design.md "Literal
    /// Arguments").
    pub fn constantInstance(self: *Program, site: checked.LiteralSite, ty: TypeId) Allocator.Error!?RootSlotKey {
        std.debug.assert(site.kind == .constant_instance);
        if (self.constant_instances == null) {
            var instances: std.AutoHashMapUnmanaged(ConstantInstanceKey, RootSlotKey) = .empty;
            errdefer instances.deinit(self.allocator);
            for (self.modules.views.items) |*view| {
                for (view.view.compile_time_roots.roots.items()) |root| {
                    const argument = root.literal_argument orelse continue;
                    if (argument.site.kind != .constant_instance) continue;
                    const root_ty = try self.converter().convert(view.index, root.checked_type, .{ .module = view.index, .vars = &.{}, .bound = &.{} });
                    const entry = try instances.getOrPut(self.allocator, .{ .module = argument.site.module.bytes, .constant = argument.site.node, .ty = root_ty });
                    const candidate: RootSlotKey = .{ .module = view.index, .root = root.id };
                    if (!entry.found_existing or self.precedesInstanceRoot(candidate, entry.value_ptr.*, argument.site.module.bytes))
                        entry.value_ptr.* = candidate;
                }
            }
            self.constant_instances = instances;
        }
        return self.constant_instances.?.get(.{ .module = site.module.bytes, .constant = site.node, .ty = ty });
    }

    /// Whether an inspection of some type can read an instance of the
    /// polymorphic constant `site` names that no compile-time root holds
    /// (`CheckedProcedureTemplateTable.inspectionLeavesInstanceOpen`).
    fn openInspectionReads(self: *const Program, site: checked.LiteralSite) bool {
        for (self.modules.views.items) |*reader| {
            if (reader.view.checked_procedure_templates.inspectionLeavesInstanceOpen(reader.view.method_registry, site.module, site.constantRoot())) return true;
        }
        return false;
    }

    /// Whether compile-time root `candidate` takes precedence over `held`
    /// as the instance root of a constant declared in module
    /// `constant_module` (`constantInstance`): a root whose value this
    /// program has first, then the roots of the constant's own module, then
    /// those of the module with the least checked key. Roots of one module
    /// keep their own order.
    fn precedesInstanceRoot(self: *const Program, candidate: RootSlotKey, held: RootSlotKey, constant_module: [32]u8) bool {
        const candidate_has_value = self.hasRootValue(candidate);
        if (candidate_has_value != self.hasRootValue(held)) return candidate_has_value;
        const candidate_key = self.module(candidate.module).key.bytes;
        const held_key = self.module(held.module).key.bytes;
        if (std.mem.eql(u8, &candidate_key, &held_key)) return false;
        if (std.mem.eql(u8, &held_key, &constant_module)) return false;
        if (std.mem.eql(u8, &candidate_key, &constant_module)) return true;
        return std.mem.order(u8, &candidate_key, &held_key) == .lt;
    }

    /// Whether this program has the value of compile-time root `key`: the
    /// root stores it, or this program evaluates the root.
    fn hasRootValue(self: *const Program, key: RootSlotKey) bool {
        return switch (self.module(key.module).view.compile_time_roots.root(key.root).payloadFor(.boxy)) {
            .const_node => true,
            .pending, .unevaluated => self.evaluatesRoot(key.module, key.root),
            .fn_value, .discarded, .expect, .runtime => false,
        };
    }

    /// Whether this program evaluates compile-time root `root` of module
    /// `module_index`: the root is one of the program's requests. A pending
    /// root no program evaluates (a literal in a branch, whose conversion
    /// runs where it is reached) has no value to read.
    pub fn evaluatesRoot(self: *const Program, module_index: ModuleIndex, root: checked.ComptimeRootId) bool {
        return self.requested_roots.contains(.{ .module = module_index, .root = root });
    }

    /// Whether a read of root `root` of module `module_index` reads its
    /// compile-time value slot: this program evaluates the root, at one
    /// type. A polymorphic constant computes at each instance it is read
    /// at, as its entry procedure's value.
    pub fn readsRootSlot(self: *const Program, module_index: ModuleIndex, root: checked.ComptimeRootId) Allocator.Error!bool {
        if (!self.evaluatesRoot(module_index, root)) return false;
        const view = self.module(module_index);
        return !try types.Converter.rootHasIdentityVariables(view, view.view.compile_time_roots.root(root).checked_type);
    }

    /// The type compile-time root `root` of module `module_index`, which
    /// this program evaluates, produces its value at: the result of its
    /// request's checked type, as its root worker returns it (`rootWorker`).
    pub fn rootValueType(self: *Program, module_index: ModuleIndex, root: checked.ComptimeRootId) Allocator.Error!TypeId {
        const checked_type = self.requested_roots.get(.{ .module = module_index, .root = root }) orelse
            invariant("a root value type was asked of a root the program does not evaluate");
        const fn_ty = try self.converter().convert(module_index, checked_type, .{ .module = module_index, .vars = &.{}, .bound = &.{} });
        return switch (self.store.get(fn_ty)) {
            .function => |function| function.ret,
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a compile-time root's checked type is not a function type"),
        };
    }

    /// The static data slot holding the value of compile-time root `root` of
    /// module `module_index` at its own type (`rootValueType`), once the
    /// evaluator completes it: a compile-time value slot with a failure
    /// record, which every read guards (`lir.ComptimeValueGuards`). The
    /// evaluator marks the slot failed before any root runs, so a read of a
    /// root not yet completed fails as the recursion evaluating the value in
    /// place would end in, and the evaluator reruns the reader once the root
    /// completes (design.md "Compile-Time Evaluation Strategy").
    pub fn rootValueSlot(self: *Program, module_index: ModuleIndex, root: checked.ComptimeRootId) Allocator.Error!LIR.StaticDataId {
        const key: RootSlotKey = .{ .module = module_index, .root = root };
        if (self.root_value_slots.get(key)) |slot| return slot;
        const ty = try self.rootValueType(module_index, root);
        const module_key = self.module(module_index).key;
        const failure_layout = try self.result.layouts.putStructFields(&.{
            .{ .index = 0, .layout = .u8 },
            .{ .index = 1, .layout = .str },
        });
        const struct_idx = self.result.layouts.getLayout(failure_layout).getStruct().idx;
        const failure_slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.result.static_data_values.items.len));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = failure_layout,
            .compile_time_root = .{
                .module = module_key,
                .root = .{ .checked = root },
                .const_locator = null,
                .role = .{ .failure_message = .{
                    .failed_field = 0,
                    .message_field = 1,
                    .failed_offset = self.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0),
                    .message_offset = self.result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1),
                } },
            },
        });
        const slot: LIR.StaticDataId = @fromBackingInt(@intCast(self.result.static_data_values.items.len));
        try self.result.static_data_values.append(self.allocator, .{
            .initializer = .none,
            .layout_idx = try self.layouts.layoutOf(ty),
            .compile_time_root = .{
                .module = module_key,
                .root = .{ .checked = root },
                .const_locator = null,
                .role = .{ .value = .{ .failure_slot = failure_slot, .plan = try const_schema.constPlanOf(self, ty) } },
            },
        });
        try self.root_value_slots.put(self.allocator, key, slot);
        return slot;
    }

    pub fn templateRefWorker(self: *Program, ref: checked_names.ProcedureTemplateRef) Allocator.Error!WorkerId {
        const view = self.moduleByKey(.{ .bytes = ref.artifact.bytes });
        return try self.templateWorker(view.index, ref.template);
    }

    /// Where two types of one value differ: nowhere; only in the tags of
    /// rows, one widening the other along the coercion's reach (design.md
    /// "Sealed Result Rows"); or inside the function type the value has.
    pub const StorageDifference = enum { none, rows, function };

    /// A padded nominal reaches a generic body as the whole value it is,
    /// described by its own descriptor (`Worker.row_nodes`), so no value is
    /// ever stored in two record orders within data.
    const record_order_in_data = "one value is stored in two record orders, though a padded nominal reaches a generic body as the whole value it is";

    /// A function value inside data is outside every row widening's reach
    /// (design.md "Row Coercion Primitive"), so both types of the value store
    /// such a function's signature alike.
    const nested_function_storage = "two types of one value store the signature of a function value inside data differently";

    pub fn storageDifference(self: *Program, from_root: TypeId, to_root: TypeId) Allocator.Error!StorageDifference {
        if (from_root == to_root) return .none;
        const store = &self.store;
        // Where a pair sits: in data, in the signature of the root function
        // or of a function its signature passes (each adapted by its own
        // adapter), in data such a signature passes, or in a function type
        // inside data.
        const Place = enum { data, root_function, signature_data, nested_function };
        const Pair = struct { from: TypeId, to: TypeId, place: Place };
        var pending: std.ArrayList(Pair) = .empty;
        defer pending.deinit(self.allocator);
        // One pair at one place differs alike at every position sharing it.
        var seen: std.AutoHashMapUnmanaged(Pair, void) = .empty;
        defer seen.deinit(self.allocator);
        try pending.append(self.allocator, .{ .from = from_root, .to = to_root, .place = .data });
        var result: StorageDifference = .none;
        while (pending.pop()) |pair| {
            if (pair.from == pair.to) continue;
            if ((try seen.getOrPut(self.allocator, pair)).found_existing) continue;
            if (@import("builtin").is_test) self.test_type_pairs += 1;
            const from = store.get(pair.from);
            const to = store.get(pair.to);
            if ((from == .variable) != (to == .variable)) {
                // A value whose type a variable of the body leaves open, flowing
                // into a tag row or out of one (a `?` return's error into the
                // function's composed row): the variable's tags are known
                // only at run time, so the value is re-tagged by name under
                // the destination's descriptor. Elsewhere a variable has the
                // one representation every type has.
                if (pair.place == .data and try self.isTagRow(if (from == .variable) pair.to else pair.from)) {
                    if (result == .none) result = .rows;
                }
                continue;
            }
            if (from == .variable) continue;
            if (std.meta.activeTag(from) != std.meta.activeTag(to)) {
                // A nominal shares its backing's representation.
                if (from == .nominal and from.nominal.has_backing) {
                    try pending.append(self.allocator, .{ .from = try self.converter().backing(pair.from), .to = pair.to, .place = pair.place });
                } else if (to == .nominal and to.nominal.has_backing) {
                    try pending.append(self.allocator, .{ .from = pair.from, .to = try self.converter().backing(pair.to), .place = pair.place });
                } else if (paddedAgainstEmpty(from, to)) {
                    switch (pair.place) {
                        .data => invariant(record_order_in_data),
                        .root_function, .signature_data => return .function,
                        .nested_function => invariant(nested_function_storage),
                    }
                }
                continue;
            }
            // The place of a component of a non-function type.
            const inner: Place = if (pair.place == .root_function) .signature_data else pair.place;
            switch (from) {
                .record => |record| {
                    if (!store.sameRecordOrder(record, to.record)) switch (pair.place) {
                        .data => invariant(record_order_in_data),
                        .root_function, .signature_data => return .function,
                        .nested_function => invariant(nested_function_storage),
                    };
                    for (store.fieldSpan(to.record.fields)) |to_field| {
                        for (store.fieldSpan(record.fields)) |from_field| {
                            if (from_field.name != to_field.name) continue;
                            if (from_field.kind != to_field.kind or from_field.slot_variable != to_field.slot_variable) {
                                invariant("two types of one value store a record field differently, though a field has one storage at an instantiation");
                            }
                            try pending.append(self.allocator, .{ .from = from_field.ty, .to = to_field.ty, .place = inner });
                        }
                    }
                    if (record.ext != .none and to.record.ext != .none) try pending.append(self.allocator, .{ .from = record.ext.get().?, .to = to.record.ext.get().?, .place = inner });
                },
                .tuple => |items| for (store.span(items), store.span(to.tuple)) |a, b| try pending.append(self.allocator, .{ .from = a, .to = b, .place = inner }),
                .tag_union => |tag_union| {
                    // A row the destination widens holds its tags under
                    // other discriminants: the value is converted.
                    if (tag_union.tags.len != to.tag_union.tags.len or (tag_union.ext == null) != (to.tag_union.ext == null)) switch (pair.place) {
                        .data => if (result == .none) {
                            result = .rows;
                        },
                        .root_function, .signature_data => return .function,
                        .nested_function => invariant(nested_function_storage),
                    };
                    for (store.tagSpan(to.tag_union.tags)) |to_tag| {
                        for (store.tagSpan(tag_union.tags)) |from_tag| {
                            if (from_tag.name != to_tag.name or from_tag.payloads.len != to_tag.payloads.len) continue;
                            for (store.span(from_tag.payloads), store.span(to_tag.payloads)) |a, b| try pending.append(self.allocator, .{ .from = a, .to = b, .place = inner });
                        }
                    }
                    if (tag_union.ext != null and to.tag_union.ext != null) try pending.append(self.allocator, .{ .from = tag_union.ext.?, .to = to.tag_union.ext.?, .place = inner });
                },
                .list => |elem| try pending.append(self.allocator, .{ .from = elem, .to = to.list, .place = inner }),
                .box => |payload| try pending.append(self.allocator, .{ .from = payload, .to = to.box, .place = inner }),
                .nominal => |nominal| for (store.nominalArgs(nominal), store.nominalArgs(to.nominal)) |a, b| try pending.append(self.allocator, .{ .from = a, .to = b, .place = inner }),
                .function => |function| {
                    const place: Place = switch (pair.place) {
                        .data => if (pair.from == from_root) .root_function else .nested_function,
                        .root_function => .root_function,
                        .signature_data, .nested_function => .nested_function,
                    };
                    for (store.span(function.args), store.span(to.function.args)) |a, b| try pending.append(self.allocator, .{ .from = a, .to = b, .place = place });
                    try pending.append(self.allocator, .{ .from = function.ret, .to = to.function.ret, .place = place });
                },
                .primitive, .empty_record, .variable => {},
            }
        }
        return result;
    }

    /// The callable type `from` a dictionary's method has in the scope that
    /// holds it, at the types the edge handing the dictionary to a consumer
    /// that calls it at `to` fixes its row tails to.
    ///
    /// The checker relates the two methods' results as a row coercion from
    /// `from`'s to `to`'s, and at every row in the coercion's reach (the
    /// result's own row, a tag payload of a reached row, the backing of a
    /// named type at a reached position) the destination lists every tag its
    /// source carries (design.md "Row Coercion Primitive"). So where a
    /// reached row of `to` is closed and names no tag its source row does
    /// not name, the source's tail variable holds no tag at any
    /// instantiation that reaches the edge: it is the empty row there. The
    /// result is `from` with each such variable bound to the empty row,
    /// which is `to` itself when the two differ in nothing else. A tail
    /// whose destination row names further tags, or is open, stays a
    /// variable: nothing fixes how many of those tags it holds.
    pub fn dictionaryTypeAtEdge(self: *Program, allocator: Allocator, from: TypeId, to: TypeId) Allocator.Error!TypeId {
        if (from == to) return from;
        const store = &self.store;
        const from_ret, const to_ret = switch (store.get(from)) {
            .function => |from_fn| switch (store.get(to)) {
                .function => |to_fn| .{ from_fn.ret, to_fn.ret },
                .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a dictionary's consumer calls it at a type that is not a function type"),
            },
            .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => invariant("a dictionary's method has a type that is not a function type"),
        };
        var empty_tails: std.ArrayList(u32) = .empty;
        defer empty_tails.deinit(allocator);
        var pending: std.ArrayList([2]TypeId) = .empty;
        defer pending.deinit(allocator);
        // A named type can reach itself through its backing.
        var seen: std.AutoHashMapUnmanaged(struct { source: TypeId, destination: TypeId }, void) = .empty;
        defer seen.deinit(allocator);
        try pending.append(allocator, .{ from_ret, to_ret });
        while (pending.pop()) |pair| {
            if (pair[0] == pair[1]) continue;
            if ((try seen.getOrPut(allocator, .{ .source = pair[0], .destination = pair[1] })).found_existing) continue;
            const source = store.get(pair[0]);
            const destination = store.get(pair[1]);
            if (source == .nominal and source.nominal.has_backing) {
                try pending.append(allocator, .{ try self.converter().backing(pair[0]), pair[1] });
                continue;
            }
            if (destination == .nominal and destination.nominal.has_backing) {
                try pending.append(allocator, .{ pair[0], try self.converter().backing(pair[1]) });
                continue;
            }
            // Every other position is outside the reach.
            if (source != .tag_union or destination != .tag_union) continue;
            const source_tags = store.tagSpan(source.tag_union.tags);
            var names_further_tags = false;
            for (store.tagSpan(destination.tag_union.tags)) |destination_tag| {
                const source_tag = for (source_tags) |candidate| {
                    if (candidate.name == destination_tag.name and candidate.payloads.len == destination_tag.payloads.len) break candidate;
                } else {
                    names_further_tags = true;
                    continue;
                };
                for (store.span(source_tag.payloads), store.span(destination_tag.payloads)) |a, b| try pending.append(allocator, .{ a, b });
            }
            if (names_further_tags or destination.tag_union.ext != null) continue;
            const tail = source.tag_union.ext orelse continue;
            switch (store.get(tail)) {
                .variable => |index| try empty_tails.append(allocator, index),
                .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .function => {},
            }
        }
        if (empty_tails.items.len == 0) return from;
        const bound = try allocator.alloc(TypeId, try self.variableCount(allocator, from));
        defer allocator.free(bound);
        for (bound, 0..) |*slot, index| slot.* = try store.variable(@intCast(index));
        const empty_row = try store.emptyTagUnion();
        for (empty_tails.items) |index| bound[index] = empty_row;
        return try self.substitute(allocator, from, bound);
    }

    /// One more than the greatest index of a variable `root` names, as a
    /// type or as a record field's kind.
    fn variableCount(self: *Program, allocator: Allocator, root: TypeId) Allocator.Error!usize {
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(allocator);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(allocator);
        var count: usize = 0;
        try pending.append(allocator, root);
        while (pending.pop()) |ty| {
            if ((try seen.getOrPut(allocator, ty)).found_existing) continue;
            switch (self.store.get(ty)) {
                .variable => |index| count = @max(count, @as(usize, index) + 1),
                .record => |record| {
                    for (self.store.fieldSpan(record.fields)) |field| {
                        if (field.kind == .variable_slot) count = @max(count, @as(usize, field.slot_variable) + 1);
                        try pending.append(allocator, field.ty);
                    }
                    if (record.ext.get()) |ext| try pending.append(allocator, ext);
                    try pending.appendSlice(allocator, self.store.paddingTypes(record));
                },
                .tuple => |items| try pending.appendSlice(allocator, self.store.span(items)),
                .tag_union => |tag_union| {
                    for (self.store.tagSpan(tag_union.tags)) |tag| try pending.appendSlice(allocator, self.store.span(tag.payloads));
                    if (tag_union.ext) |ext| try pending.append(allocator, ext);
                },
                .list => |elem| try pending.append(allocator, elem),
                .box => |payload| try pending.append(allocator, payload),
                .nominal => |nominal| try pending.appendSlice(allocator, self.store.nominalArgs(nominal)),
                .function => |function| {
                    try pending.appendSlice(allocator, self.store.span(function.args));
                    try pending.append(allocator, function.ret);
                },
                .primitive, .empty_record => {},
            }
        }
        return count;
    }

    /// Whether one of two nodes is the backing of a padded nominal of no named
    /// fields and the other the empty record, which has no storage.
    pub fn paddedAgainstEmpty(a: types.Node, b: types.Node) bool {
        return a == .empty_record and b == .record and b.record.declared.get() != null or
            b == .empty_record and a == .record and a.record.declared.get() != null;
    }

    /// Whether `ty` is a tag union, through the backing of a nominal.
    fn isTagRow(self: *Program, ty: TypeId) Allocator.Error!bool {
        return switch (self.store.get(ty)) {
            .tag_union => true,
            .nominal => |nominal| nominal.has_backing and try self.isTagRow(try self.converter().backing(ty)),
            .primitive, .empty_record, .record, .tuple, .list, .box, .function, .variable => false,
        };
    }

    /// Lower every queued worker, follow every descriptor demand, and fill
    /// every reserved type table, each once its worker's needs are known.
    /// Lowering a worker and filling a table demand descriptor operations;
    /// following a demand builds override callables, which reserve tables
    /// and queue workers; filling a table reserves the tables its words
    /// name. The three alternate until none has work, which completes the
    /// demand closure (design.md "Type Descriptors").
    fn drain(self: *Program) Allocator.Error!void {
        const timing = self.input.timing;
        var started: i96 = if (timing) |t| t.now() else 0;
        while (true) {
            while (self.worklist.pop()) |id| {
                if (self.worker(id).lowered) continue;
                self.worker(id).lowered = true;
                if (timing) |t| t.workers_by_kind[@backingInt(std.meta.activeTag(self.worker(id).key))] += 1;
                try Body.lowerWorker(self, id);
            }
            if (timing) |t| started = t.lap(started, .bodies);
            const demanded = try self.static_descs.drainDemand();
            if (timing) |t| started = t.lap(started, .demand);
            if (demanded) continue;
            const unfilled = self.static_descs.nextUnfilledTable() orelse {
                if (std.debug.runtime_safety) try self.assertVariantsShareNeeds();
                return;
            };
            try self.fillTable(unfilled);
            if (timing) |t| {
                t.tables_filled += 1;
                started = t.lap(started, .tables);
            }
        }
    }

    /// Every lowered reuse variant's needs are its original's: the two read
    /// one table (`Program.reuseOriginal`), which is filled by the
    /// original's needs.
    fn assertVariantsShareNeeds(self: *Program) Allocator.Error!void {
        for (0..self.workers.items.len) |index| {
            const id: WorkerId = @fromBackingInt(@intCast(index));
            const original = self.reuseOriginal(id);
            if (original == id) continue;
            const variant_needs = self.worker(id).needs orelse continue;
            const original_needs = self.worker(original).needs orelse invariant("a lowered reuse variant's original has no needs");
            const variant_bytes = try StoredFn.encodeNeeds(self.allocator, self, variant_needs, .compared);
            defer self.allocator.free(variant_bytes);
            const original_bytes = try StoredFn.encodeNeeds(self.allocator, self, original_needs, .compared);
            defer self.allocator.free(original_bytes);
            if (!std.mem.eql(u8, variant_bytes, original_bytes)) invariant("a reuse variant's table needs differ from its original's");
        }
    }

    /// Fill the reserved table `unfilled`: its worker's inputs, then each
    /// slot's recipe evaluated at them. Each descriptor operation the
    /// worker's needs demand of a word is demanded of the descriptor the
    /// word holds here.
    fn fillTable(self: *Program, unfilled: StaticDescs.UnfilledTable) Allocator.Error!void {
        // Tables are filled once the worklist is empty, so every worker
        // something called is lowered or imported.
        const target = self.worker(unfilled.worker);
        if (!target.lowered) invariant("a type table names a worker nothing lowers");
        // Another object's worker is filled from the needs its object
        // exports.
        if (target.imported and target.needs == null) {
            const unit = self.moduleUnit() orelse invariant("an imported worker outside a module unit");
            const interface = unit.imports.get(self.result.store.getProcSpecImmediate(target.proc).identity) orelse
                invariant("a type table names a worker of an imported module whose object exports no such worker");
            if (std.debug.runtime_safety and !interface.procedure) invariant("a type table names a template its module's object names but does not emit (`recordScopeTemplates`)");
            if (interface.table_needs.len == 0) invariant("an imported worker with inputs exports no needs");
            if (std.debug.runtime_safety and !interface.visible) invariant("a type table names a worker its module's export digest leaves out (`recordExports`)");
            const decoded = try StoredFn.decodeNeeds(self, interface.table_needs);
            self.worker(unfilled.worker).needs = decoded;
        }
        const needs = self.worker(unfilled.worker).needs orelse invariant("a type table names a worker without needs");
        if (unfilled.inputs.len != needs.input_count) invariant("a type table's inputs differ from its worker's");
        const words = try self.allocator.alloc(StaticDescs.CaptureWord, needs.wordCount());
        defer self.allocator.free(words);
        @memcpy(words[0..needs.input_count], unfilled.inputs);
        var evaluation = Tables.Evaluation.init(self, .{ .needs = &needs }, unfilled.inputs, self.inputLayout(unfilled.worker), .{ .table = unfilled.reserved.node });
        defer evaluation.deinit();
        for (words[needs.input_count..], needs.slots) |*slot_word, recipe| slot_word.* = try evaluation.word(recipe);
        try self.static_descs.fillTable(unfilled, words);
        for (needs.demand) |entry| {
            var ops = entry.ops.iterator();
            while (ops.next()) |op| try self.static_descs.demandWord(words[entry.word], op);
        }
    }

    /// The environment worker `id`'s body converts its checked types in:
    /// each of its scope's variables bound to its `variable` node, except an
    /// integer list worker's item variable, bound to its integer type
    /// (design.md "Pre-Specialized Integer List Workers"). Its variables are
    /// indexed, so a conversion's lookups do not scan the scope, and a lambda
    /// whose scope adds no variable shares its creator's environment, so the
    /// conversions they make are remembered once (`types.Store.scheme_memo`).
    pub fn scopeEnv(self: *Program, id: WorkerId) Allocator.Error!*const types.Env {
        if (self.scopeEnvOf(id)) |known| return known;
        var sharing: std.ArrayList(WorkerId) = .empty;
        defer sharing.deinit(self.allocator);
        var current = id;
        const env = while (true) {
            if (self.scopeEnvOf(current)) |known| break known;
            const target = self.worker(current).*;
            switch (target.key) {
                .lambda => |key| {
                    const outer = self.worker(key.outer).*;
                    if (outer.module == target.module and outer.scheme_vars.ptr == target.scheme_vars.ptr and outer.scheme_vars.len == target.scheme_vars.len and std.meta.eql(outer.list_int, target.list_int)) {
                        try sharing.append(self.allocator, current);
                        current = key.outer;
                        continue;
                    }
                },
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => {},
            }
            const arena = self.arena.allocator();
            const bound = try arena.alloc(TypeId, target.scheme_vars.len);
            for (bound, 0..) |*slot, index| slot.* = try self.store.variable(@intCast(index));
            if (target.list_int) |list_int| bound[list_int.slot] = try self.store.primitive(list_int.item.primitive());
            // A lambda's scope leads with its creator's, binding what that
            // binds, then its own variables, bound to their types at its
            // construction when it is instantiated there.
            switch (target.key) {
                .lambda => |key| {
                    const outer_bound = (try self.scopeEnv(key.outer)).bound;
                    @memcpy(bound[0..outer_bound.len], outer_bound);
                    @memcpy(bound[outer_bound.len..][0..target.own_bound.len], target.own_bound);
                },
                .template, .adapter, .default, .method_entry, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => {},
            }
            const positions = try arena.create(types.VarPositions);
            positions.* = try types.VarPositions.init(arena, target.scheme_vars);
            const built = try arena.create(types.Env);
            built.* = .{ .module = target.module, .vars = target.scheme_vars, .bound = bound, .positions = positions };
            try self.putScopeEnv(current, built);
            break built;
        };
        for (sharing.items) |shared| try self.putScopeEnv(shared, env);
        return env;
    }

    fn scopeEnvOf(self: *const Program, id: WorkerId) ?*const types.Env {
        const index = @backingInt(id);
        return if (index < self.scope_envs.items.len) self.scope_envs.items[index] else null;
    }

    fn putScopeEnv(self: *Program, id: WorkerId, env: *const types.Env) Allocator.Error!void {
        const index = @backingInt(id);
        if (index >= self.scope_envs.items.len) try self.scope_envs.appendNTimes(self.allocator, null, index + 1 - self.scope_envs.items.len);
        self.scope_envs.items[index] = env;
    }

    /// How many input words lead worker `id`'s tables (`Tables.InputLayout`).
    /// A worker with inputs takes the address of its type table as its one
    /// hidden argument (`tables.zig`).
    pub fn inputCount(self: *Program, id: WorkerId) u32 {
        return self.inputLayout(id).inputCount();
    }

    /// Where worker `id`'s scope inputs are: the descriptors of its
    /// variables, its dictionaries, then its literal arguments. A lambda
    /// worker's scope extends its creator's, whose inputs it reads through
    /// its creator's table (`Tables.InputLayout`).
    pub fn inputLayout(self: *Program, id: WorkerId) Tables.InputLayout {
        const target = self.worker(id).*;
        return switch (target.key) {
            .template, .default => Tables.InputLayout.flat(.{ .descs = @intCast(target.scheme_vars.len), .dicts = @intCast(target.dictionary_params.len), .literals = target.literal_params }),
            .lambda => target.lambda_layout,
            .codec => |piece| Tables.InputLayout.flat(.{
                .descs = @intCast(target.scheme_vars.len),
                .dicts = Codec.pieceDictCount(self, piece),
            }),
            .adapter => Tables.InputLayout.flat(.{ .descs = @intCast(target.scheme_vars.len) }),
            .inspect_use => Tables.InputLayout.flat(.{ .descs = @intCast(target.scheme_vars.len), .literals = target.literal_params }),
            .method_entry => |entry_target| self.inputLayout(entry_target),
            .structural, .structural_map => Tables.InputLayout.flat(.{ .descs = target.structural_descs }),
            // The entry's table is its binding's entry wrapper's
            // (`callableEvalEntryWorker`), which exists once the entry does.
            .callable_eval_entry => |binding| self.inputLayout(self.callableEvalWrapperId(binding)),
            // A thunk generic over its target's scheme takes the descriptors
            // of that scheme's variables; any other has no variables.
            .literal_thunk => Tables.InputLayout.flat(.{ .descs = @intCast(target.scheme_vars.len) }),
            .root_slot, .root_restore, .root, .static_data, .inline_literal, .crash_dictionary, .convert => .{},
        };
    }

    /// Whether worker `id` is a generalized local procedure whose calls
    /// pass its own scheme's instantiation, and with it its type table, in
    /// its argument record; its function value captures no table.
    pub fn perCall(self: *Program, id: WorkerId) bool {
        const target = self.worker(id).*;
        return target.key == .lambda and target.own_descs + target.own_dicts + target.own_literals != 0;
    }

    /// How many of worker `id`'s scope inputs are its variables'
    /// descriptors.
    pub fn descCount(self: *Program, id: WorkerId) u32 {
        return self.inputLayout(id).scopeCounts().descs;
    }

    /// The word of scope input `index` of the worker whose table is the
    /// static table `table`, read through the tables of its chain of
    /// creators (`Tables.InputLayout`).
    pub fn inheritedWord(self: *Program, table: u32, index: u32) Allocator.Error!StaticDescs.CaptureWord {
        var node = try self.scopeOwnerTable(table);
        var at = index;
        while (true) {
            const record = self.static_descs.tableRecord(node);
            switch (self.inputLayout(record.worker).locate(at)) {
                .input => |input| return record.inputs[input],
                .inherited => |inherited| {
                    node = try self.scopeOwnerTable(creatorTableOf(record));
                    at = inherited;
                },
            }
        }
    }

    /// The table `levels` steps up the chain of creators of the static
    /// table `table`, whose own table is step zero.
    pub fn ancestorTable(self: *Program, table: u32, levels: u32) Allocator.Error!StaticDescs.CaptureWord {
        var node = table;
        for (0..levels) |_| node = creatorTableOf(self.static_descs.tableRecord(node));
        return .{ .table = node };
    }

    /// The first table of `table`'s chain of creators, itself included,
    /// whose worker's scope is not its creator's scope unchanged
    /// (`Tables.InputLayout.passesThrough`): the table that holds or
    /// inherits its scope's inputs. Each table's is found once.
    fn scopeOwnerTable(self: *Program, table: u32) Allocator.Error!u32 {
        if (self.scope_owner_tables.get(table)) |known| return known;
        var pending: std.ArrayList(u32) = .empty;
        defer pending.deinit(self.allocator);
        var node = table;
        const owner = while (true) {
            if (self.scope_owner_tables.get(node)) |known| break known;
            const record = self.static_descs.tableRecord(node);
            if (!self.inputLayout(record.worker).passesThrough()) break node;
            try pending.append(self.allocator, node);
            node = creatorTableOf(record);
        };
        try self.scope_owner_tables.put(self.allocator, table, owner);
        for (pending.items) |passed| try self.scope_owner_tables.put(self.allocator, passed, owner);
        return owner;
    }

    fn creatorTableOf(record: StaticDescs.UnfilledTable) u32 {
        if (record.inputs.len == 0) invariant("a table inheriting its creator's scope has no inputs");
        return switch (record.inputs[0]) {
            .table => |node| node,
            .desc, .scoped_desc, .callable, .node, .zero, .int => invariant("a lambda table's first input is not its creator's table"),
        };
    }
};

/// Record the readable name of every worker of `program` under its
/// procedure's symbol, for the perf map (`base.dev_diagnostics.perf_map`).
fn recordPerfNames(program: *Program) Allocator.Error!void {
    var arena = std.heap.ArenaAllocator.init(program.allocator);
    defer arena.deinit();
    const names = try arena.allocator().alloc(?[]const u8, program.workers.items.len);
    @memset(names, null);
    var symbol: [LIR.ProcIdentity.symbol_name_len]u8 = undefined;
    for (program.workers.items, 0..) |worker, index| {
        const name = try perfNameOf(program, arena.allocator(), names, @fromBackingInt(@intCast(index)));
        const identity = program.result.store.getProcSpecImmediate(worker.proc).identity;
        base.dev_diagnostics.notePerfName(identity.writeSymbolName(&symbol), name);
    }
}

/// The readable name of worker `id`: a template's `<Module>.<def>`, and
/// every other worker named by what it is and, where it has one, the
/// worker it belongs to (`perfNameLabel`). `names` memoizes each worker's.
fn perfNameOf(program: *Program, a: Allocator, names: []?[]const u8, id: WorkerId) Allocator.Error![]const u8 {
    if (names[@backingInt(id)]) |known| return known;
    const worker = program.worker(id).*;
    const view = program.module(worker.module);
    const module_name = view.nameStore().moduleNameText(view.view.module_identity.module_name);
    const label: PerfNameLabel = switch (worker.key) {
        .template => |key| blk: {
            const template = view.view.checked_procedure_templates.templates.items()[@backingInt(key.template)];
            const name_store = view.nameStore();
            const suffix: []const u8 = switch (key.binding) {
                .generic => "",
                .list_int => |item| item.nameSuffix(),
            };
            break :blk if (name_store.procBase(template.proc_base).export_name.get()) |export_name|
                .{ .module = moduleUnlessPrefixed(module_name, name_store.exportNameText(export_name)), .text = name_store.exportNameText(export_name), .suffix = suffix }
            else
                .{ .module = module_name, .text = "template", .number = @backingInt(key.template), .suffix = suffix };
        },
        .lambda => |key| .{ .owner = try perfNameOf(program, a, names, key.outer), .text = "lambda@", .number = @backingInt(key.expr) },
        .method_entry => |target| .{ .owner = try perfNameOf(program, a, names, target), .text = "entry" },
        .default => |key| .{ .module = module_name, .text = "default@", .number = @backingInt(key.expr) },
        .adapter => |key| .{ .owner = try perfNameOf(program, a, names, key.outer), .text = "adapter" },
        .literal_thunk => |key| .{ .owner = try perfNameOf(program, a, names, key.target), .text = "literal_thunk", .number = key.literal_requirement },
        .structural => |method| .{ .text = "structural.", .suffix = @tagName(method) },
        .structural_map => |map| .{ .text = "structural_map.", .suffix = program.store.nameText(map.name) },
        .crash_dictionary => |kind| .{ .text = "crash_dictionary.", .suffix = @tagName(kind) },
        .codec => |index| .{ .module = module_name, .text = "codec.", .suffix = @tagName(program.codec.pieces.items[index].kind) },
        .convert => .{ .module = module_name, .text = "convert" },
        .callable_eval_entry => |binding| blk: {
            const owner = program.module(binding.module);
            break :blk .{ .module = owner.nameStore().moduleNameText(owner.view.module_identity.module_name), .text = "callable_eval_entry", .number = @backingInt(binding.template) };
        },
        .inspect_use => |use| .{ .module = module_name, .text = "inspect_use", .number = use.entry },
        .root => |index| .{ .text = "root", .number = index },
        .static_data => |index| .{ .text = "static_data", .number = index },
        .inline_literal => |key| .{ .module = module_name, .text = "inline_literal", .number = @backingInt(key.expr) },
        .root_slot => |key| .{ .module = module_name, .text = "root_slot", .number = @backingInt(key.root) },
        .root_restore => |key| .{ .module = module_name, .text = "root_restore", .number = @backingInt(key.root) },
    };
    const name = try perfNameLabel(a, label);
    names[@backingInt(id)] = name;
    return name;
}

/// The parts of a worker's readable name: `<owner or module>.<text><suffix
/// or number>`, the owner or module omitted where a worker has neither.
const PerfNameLabel = struct {
    owner: ?[]const u8 = null,
    module: ?[]const u8 = null,
    text: []const u8,
    suffix: []const u8 = "",
    number: ?u32 = null,
};

/// `module`, to prefix the export name `text` with, or null when `text`
/// already begins with `<module>.`.
fn moduleUnlessPrefixed(module: []const u8, text: []const u8) ?[]const u8 {
    const prefixed = text.len > module.len and std.mem.startsWith(u8, text, module) and text[module.len] == '.';
    return if (prefixed) null else module;
}

fn perfNameLabel(a: Allocator, label: PerfNameLabel) Allocator.Error![]const u8 {
    var out: std.ArrayList(u8) = .empty;
    if (label.owner orelse label.module) |prefix| {
        try out.appendSlice(a, prefix);
        try out.append(a, '.');
    }
    try out.appendSlice(a, label.text);
    try out.appendSlice(a, label.suffix);
    if (label.number) |number| try out.print(a, "{d}", .{number});
    return out.items;
}

test "a worker's readable name is its owner or module, then what it is" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    try std.testing.expectEqualStrings("Pdf.render", try perfNameLabel(a, .{ .module = "Pdf", .text = "render" }));
    try std.testing.expectEqualStrings("Pdf.render.lambda@42", try perfNameLabel(a, .{ .owner = "Pdf.render", .text = "lambda@", .number = 42 }));
    try std.testing.expectEqualStrings("Pdf.render.entry", try perfNameLabel(a, .{ .owner = "Pdf.render", .text = "entry" }));
    try std.testing.expectEqualStrings("structural.is_eq", try perfNameLabel(a, .{ .text = "structural.", .suffix = "is_eq" }));
    try std.testing.expectEqualStrings("Pdf.codec.record_body", try perfNameLabel(a, .{ .module = "Pdf", .text = "codec.", .suffix = "record_body" }));
}

test "an export name that already begins with its module is not prefixed again" {
    try std.testing.expect(moduleUnlessPrefixed("Builtin", "Builtin.Num.U8.plus") == null);
    try std.testing.expectEqualStrings("Pdf", moduleUnlessPrefixed("Pdf", "render").?);
    try std.testing.expectEqualStrings("Pdf", moduleUnlessPrefixed("Pdf", "Pdfs.render").?);
}

/// The items of `pool` that `span` names.
pub fn poolSlice(comptime T: type, pool: []const T, span: anytype) []const T {
    return pool[span.start..][0..span.len];
}

/// A program of `input`'s options with no module registered and nothing
/// lowered yet. The caller owns it: `Program.release` frees all but its
/// `result`.
fn createProgram(allocator: Allocator, input: Input) Allocator.Error!*Program {
    var result = try LirProgram.Result.init(allocator, input.target_usize);
    const program = allocator.create(Program) catch |err| {
        result.deinit();
        return err;
    };
    program.* = .{
        .allocator = allocator,
        .input = input,
        .modules = .{ .allocator = allocator, .link_names = switch (input.unit) {
            .program => null,
            .module => |unit| unit.names,
        } },
        .store = types.Store.init(allocator),
        .layouts = undefined,
        .result = result,
        .static_descs = undefined,
        .observe_expects = input.roots.test_plan_metadata.len != 0 or switch (input.unit) {
            .program => false,
            .module => |unit| unit.expect_sites,
        },
        .list_in_place_map = input.list_in_place_map,
        .arena = std.heap.ArenaAllocator.init(allocator),
    };
    program.result.store.runtime_contract = .boxy;
    program.layouts = .{
        .allocator = allocator,
        .store = &program.store,
        .converter = program.converter(),
        .layouts = &program.result.layouts,
    };
    program.static_descs = StaticDescs.init(allocator, &program.store, &program.layouts, &program.result, input.target_usize);
    program.static_descs.retain_captures = input.stored_functions or input.function_metadata;
    program.static_descs.data_ordinals = input.stored_functions;
    return program;
}

/// Register the program's modules (`Input.modules`) and index what each
/// declares that lowering looks up by module.
fn registerModules(program: *Program) Allocator.Error!void {
    const allocator = program.allocator;
    const input = program.input;
    _ = try program.modules.add(&checked.importedView(input.modules.root.module));
    for (input.modules.imports) |*view| _ = try program.modules.add(view);
    for (input.modules.root.relation_modules) |*view| {
        try program.modules.relations.append(allocator, try program.modules.add(view));
    }
    program.body_indexed = try allocator.alloc(bool, program.modules.views.items.len);
    @memset(program.body_indexed, false);
    try indexModules(program, 0);
}

/// Register with a schema program (`createSchemaProgram`) the modules of
/// `views` it does not hold yet. A root's schema reads only the modules its
/// type names, so a program holding more modules answers it exactly as one
/// holding fewer.
pub fn addSchemaModules(program: *Program, views: []const checked.ImportedModuleView) Allocator.Error!void {
    const first = program.modules.views.items.len;
    for (views) |*view| _ = try program.modules.add(view);
    const count = program.modules.views.items.len;
    if (count == first) return;
    program.body_indexed = try program.allocator.realloc(program.body_indexed, count);
    @memset(program.body_indexed[first..], false);
    try indexModules(program, first);
}

/// Index what each registered module from position `first` on declares that
/// lowering looks up by module.
fn indexModules(program: *Program, first: usize) Allocator.Error!void {
    const allocator = program.allocator;
    for (program.modules.views.items[first..]) |view| {
        for (view.view.exported_procedure_bindings.bindings) |*binding| {
            try program.exported_bindings.put(allocator, .{ .module = view.index, .def = binding.binding.def, .pattern = binding.binding.pattern }, binding);
        }
        for (view.view.callable_eval_templates.templates) |template| {
            try program.callable_eval_by_pattern.put(allocator, .{ .module = view.index, .pattern = template.pattern }, template.id);
        }
        for (view.view.entry_wrappers.wrappers.items()) |wrapper| {
            try program.wrapper_by_root.put(allocator, .{ .module = view.index, .root = wrapper.root }, wrapper.template);
        }
    }
}

/// A program of `modules` that lowers nothing, whose types, layouts and
/// constant schema answer how a value of a closed checked type is stored
/// (`ValueSchema`). Its types convert exactly as a compile-time program's
/// over the same modules do. `destroySchemaProgram` frees it.
pub fn createSchemaProgram(allocator: Allocator, modules: Common.CheckedModules, target_usize: base.target.TargetUsize) Allocator.Error!*Program {
    const program = try createProgram(allocator, .{ .modules = modules, .roots = .{}, .target_usize = target_usize, .compile_time = true });
    errdefer destroySchemaProgram(program);
    try registerModules(program);
    try solvePlatformIdentities(program);
    return program;
}

/// Free a program `createSchemaProgram` made.
pub fn destroySchemaProgram(program: *Program) void {
    const allocator = program.allocator;
    program.finishErrorTypes();
    program.release();
    program.result.deinit();
    allocator.destroy(program);
}

/// Lower the requested roots and everything they reach.
pub fn run(allocator: Allocator, input: Input) Allocator.Error!Output {
    base.dev_diagnostics.traceBoxyWork("boxy lowering");
    var step_started: i96 = if (input.timing) |timing| timing.now() else 0;
    const program = try createProgram(allocator, input);
    var retained = false;
    defer if (!retained) {
        program.release();
        allocator.destroy(program);
    };
    // Scratch must not follow a Program retained for function metadata.
    defer program.finishErrorTypes();
    errdefer program.result.deinit();

    try registerModules(program);
    base.dev_diagnostics.countTestWork(.boxy_body_index_available_modules, program.modules.views.items.len);
    try solvePlatformIdentities(program);
    try seedSourceFiles(program);
    try initHosted(program);
    if (input.timing) |timing| step_started = timing.lap(step_started, .setup);

    // A library unit lowers every worker of its module as a root: the
    // workers other objects reach by symbol (design.md "Per-Module Output").
    // The root unit and a compile-time program's unit lower only what their
    // roots reach: nothing links against them.
    // Seeding drains the worklist, which attributes its own time to worker
    // bodies and type tables; seeding keeps only the remainder.
    const drained_before: u64 = if (input.timing) |timing| timing.drainedNs() else 0;
    if (program.libraryUnit() and !input.compile_time) try seedUnitWorkers(program);
    if (input.timing) |timing| {
        const finished = timing.now();
        const elapsed: u64 = @intCast(@max(0, finished - step_started));
        timing.steps_ns[@backingInt(Timing.Step.seed_workers)] +|= elapsed -| (timing.drainedNs() - drained_before);
        step_started = finished;
    }

    var schema_roots: std.ArrayList(TypeId) = .empty;
    defer schema_roots.deinit(allocator);
    const requests = input.roots.requests;
    for (requests, 0..) |request, index| {
        const root_id = request.compile_time_root.get() orelse continue;
        const source_module = if (input.roots.source_modules.len == 0)
            program.modules.views.items[0].index
        else
            program.moduleByKey(input.roots.source_modules[index]).index;
        try program.requested_roots.put(allocator, .{ .module = source_module, .root = root_id }, request.checked_type);
    }
    for (requests, 0..) |request, index| {
        const source_module = if (input.roots.source_modules.len == 0)
            program.modules.views.items[0].index
        else
            program.moduleByKey(input.roots.source_modules[index]).index;
        const worker_id = try lowerRoot(program, request, @intCast(index), source_module);
        const proc = program.worker(worker_id).proc;
        try program.result.root_procs.append(allocator, proc);
        if (request.abi == .platform) {
            try schema_roots.appendSlice(allocator, program.worker(worker_id).params);
            try schema_roots.append(allocator, program.worker(worker_id).ret);
        }
        // A compile-time evaluator stores each root's value by the plan
        // and stored type of the root's own result type. A lowering that
        // evaluates none (a test lowering one constant's root) runs the
        // root as a procedure producing the value.
        if (request.abi == .compile_time and input.compile_time) {
            const ret = program.worker(worker_id).ret;
            // A validate-only root is evaluated for its outcome and
            // discarded: nothing stores its value (design.md "Literal
            // Arguments").
            const validate_only = if (request.compile_time_root.get()) |root_id|
                program.module(source_module).view.compile_time_roots.root(root_id).validateOnly()
            else
                false;
            const stored_ty = if (validate_only) try program.store.emptyRecord() else ret;
            try program.result.const_roots.append(allocator, .{
                .root_order = @intCast(index),
                .owner = program.lowering_module_ids[@backingInt(source_module)],
                .request = request,
                .proc = proc,
                .ret_layout = try program.layouts.layoutOf(ret),
                .ret_type = try const_schema.constTypeOf(program, stored_ty),
                .plan = try const_schema.constPlanOf(program, stored_ty),
            });
        }
        var metadata = RootMetadata.fromCheckedRoot(request);
        metadata.test_plan = Common.testPlanMetadataForRoot(input.roots, request.order, index);
        if (input.host_boundary_digests and request.abi == .platform) {
            metadata.host_boundary_digest = try hostBoundaryDigest(program, request, source_module);
        }
        try program.result.root_metadata.append(allocator, metadata);
    }
    if (input.timing) |timing| step_started = timing.lap(step_started, .roots);
    try program.drain();
    if (input.timing) |timing| step_started = timing.now();
    for (input.roots.layout_requests) |checked_ty| {
        const ty = try program.converter().convert(program.modules.views.items[0].index, checked_ty, .{ .module = program.modules.views.items[0].index, .vars = &.{}, .bound = &.{} });
        _ = try program.layouts.layoutOf(ty);
    }
    // Each static data request is served by an initializer that builds the
    // requested constant, which static data materialization evaluates.
    if (input.roots.static_data_requests.len != 0) {
        const root_module = program.modules.views.items[0].index;
        const initializers = try allocator.alloc(WorkerId, input.roots.static_data_requests.len);
        defer allocator.free(initializers);
        for (input.roots.static_data_requests, initializers, 0..) |request, *initializer, index| {
            initializer.* = try program.staticDataWorker(@intCast(index), request, root_module);
        }
        if (input.timing) |timing| step_started = timing.lap(step_started, .requests);
        try program.drain();
        if (input.timing) |timing| step_started = timing.now();
        for (input.roots.static_data_requests, initializers) |request, initializer| {
            const worker = program.worker(initializer).*;
            program.result.store.getProcSpecPtr(worker.proc).is_static_initializer = true;
            const plan: LirProgram.ConstPlanId = @fromBackingInt(@intCast(program.result.const_plans.items.len));
            try program.result.const_plans.append(allocator, .layout_only);
            try program.result.requested_layouts.append(allocator, .{
                .ty = try program.module(root_module).types().rootKey(request.checked_type),
                .checked_type = request.checked_type,
                .const_locator = request.const_locator,
                .layout_idx = try program.layouts.layoutOf(worker.ret),
                .plan = plan,
                .initializer = .some(worker.proc),
            });
        }
    }

    if (input.timing) |timing| step_started = timing.lap(step_started, .requests);
    try program.fillStepSlots();
    // The worker's cross-unit ownership contract is independent of whether
    // this lowering produces separate objects or one program.
    if (!program.libraryUnit()) {
        for (program.workers.items) |worker| {
            if (!Program.exportableKind(worker.key)) continue;
            program.result.store.getProcSpecPtr(worker.proc).module_worker = true;
        }
    }
    if (program.moduleUnit() != null and !input.compile_time) {
        for (program.workers.items) |worker| {
            if (worker.imported or !program.result.store.getProcSpecImmediate(worker.proc).exported) continue;
            // An importer fills the worker's tables from its needs.
            if (worker.needs) |needs| {
                const result_allocator = program.result.store.allocator;
                const bytes = try StoredFn.encodeNeeds(result_allocator, program, needs, .exported);
                errdefer result_allocator.free(bytes);
                try program.result.boxy_table_needs.put(result_allocator, program.result.store.getProcSpecImmediate(worker.proc).identity, bytes);
            }
            // An importer's loops size the step slots they hand it from its
            // fills.
            if (worker.key == .template and worker.key.template.reuse == .slot) {
                const result_allocator = program.result.store.allocator;
                const id = program.worker_ids.get(worker.key) orelse invariant("a lowered worker has no id");
                const words = try program.encodeSlotFills(result_allocator, id);
                errdefer result_allocator.free(words);
                try program.result.boxy_slot_fills.put(result_allocator, program.result.store.getProcSpecImmediate(worker.proc).identity, words);
            }
        }
    }

    if (input.timing) |timing| step_started = timing.lap(step_started, .export_needs);
    if (base.dev_diagnostics.isSet(.perf_map)) try recordPerfNames(program);

    // Each module's defaulted fields, read the first time one of its default
    // workers is named.
    var defaulted_fields = std.AutoHashMapUnmanaged(ModuleIndex, std.AutoHashMapUnmanaged(can.CIR.Expr.Idx, can.default_omissions.DefaultedField)).empty;
    for (program.workers.items) |worker| {
        // A template's worker carries its procedure's source name.
        const name: []const u8 = switch (worker.key) {
            .codec => |piece| switch (program.codec.pieces.items[piece].kind) {
                inline .constructor, .runtime, .encode_helper, .parse_helper, .record_body, .tuple_body, .list_body, .dict_body, .tag_body, .value_thunk, .key_thunk, .tag_spec, .field_names_step => |kind| "boxy.codec." ++ @tagName(kind),
            },
            .template => |key| blk: {
                const view = program.module(key.module);
                const names = view.nameStore();
                const source_name = view.view.checked_procedure_templates.sourceName(names, key.template) orelse break :blk switch (key.binding) {
                    .generic => "boxy.template",
                    .list_int => |item| try std.fmt.allocPrint(program.arena.allocator(), "boxy.template{s}", .{item.nameSuffix()}),
                };
                break :blk switch (key.binding) {
                    .generic => names.exportNameText(source_name),
                    .list_int => |item| try std.fmt.allocPrint(program.arena.allocator(), "{s}{s}", .{ names.exportNameText(source_name), item.nameSuffix() }),
                };
            },
            // A lambda's worker carries its nested procedure site's source name.
            .lambda => |key| blk: {
                const site_index = (try program.nestedProcSite(key.module, key.expr)) orelse
                    invariant("a lambda or closure has no nested procedure site");
                const view = program.module(key.module);
                const site = view.view.nested_proc_sites.sites.items()[site_index];
                break :blk view.nameStore().exportNameText(site.source_name.get() orelse invariant("a checked nested procedure site had no source name"));
            },
            // A default's worker is named for the field whose default it
            // evaluates: `<type>.<field>.default`.
            .default => |key| blk: {
                const env = program.module(key.module).bodies().env;
                const entry = try defaulted_fields.getOrPut(program.arena.allocator(), key.module);
                if (!entry.found_existing) entry.value_ptr.* = try can.default_omissions.defaultedFields(program.arena.allocator(), env);
                const field = entry.value_ptr.get(@fromBackingInt(@backingInt(key.expr))) orelse
                    invariant("a default worker's expression belonged to no nominal declaration's field");
                break :blk try std.fmt.allocPrint(program.arena.allocator(), "{s}.{s}.default", .{ env.common.idents.getText(field.type_name), env.common.idents.getText(field.field_name) });
            },
            inline .adapter, .method_entry, .structural, .structural_map, .root, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => |_, kind| "boxy." ++ @tagName(kind),
        };
        try program.result.store.setProcDebugName(worker.proc, name);
    }
    program.result.finishExpectSites();
    var runtime_schemas = try @import("runtime_schemas.zig").collect(program, schema_roots.items);
    errdefer runtime_schemas.deinit();
    if (input.timing) |timing| step_started = timing.lap(step_started, .finish);
    const static_data = try program.static_descs.takeExports();
    if (input.timing) |timing| _ = timing.lap(step_started, .static_descriptors);
    const kept = if (input.stored_functions or input.function_metadata) try StoredFn.retain(allocator, program) else null;
    retained = kept != null;
    return .{
        .lir_result = program.result,
        .static_data = static_data,
        .runtime_schemas = runtime_schemas,
        .retained = kept,
    };
}

/// Queue every worker a library unit's module defines for other objects:
/// each template and its dictionary entry (a template is a function value
/// wherever another module names it, and a method wherever one dispatches
/// to it), each `??` default expression, and the entry of inspection's use
/// of each override that takes evidence (design.md "Per-Module Output").
/// Finish this closure and publish its exports before lowering command roots,
/// whose private helpers are not an interface for importers.
fn seedUnitWorkers(program: *Program) Allocator.Error!void {
    var stored_value_workers: std.ArrayList(WorkerId) = .empty;
    defer stored_value_workers.deinit(program.allocator);
    for (program.modules.views.items) |*view| {
        if (!program.ownsModule(view.index)) continue;
        try view.bodies().demandIndex();
        // Checked procedure aliases forward directly to their targets. They
        // have no evaluated value, so their evaluator wrappers are not part
        // of the module's runtime interface.
        const forwarded_roots = try program.allocator.alloc(bool, view.view.compile_time_roots.roots.items().len);
        defer program.allocator.free(forwarded_roots);
        @memset(forwarded_roots, false);
        for (view.view.callable_eval_templates.templates) |callable| {
            if (callable.forwarded_lookup.get() != null) forwarded_roots[@backingInt(callable.root)] = true;
        }
        // A constant's entry procedure is called only where a read finds
        // the constant's template still names it (`ConstTemplateState.eval_template`).
        const templates = view.view.checked_procedure_templates.templates.items();
        const const_entries = try program.allocator.alloc(bool, templates.len);
        defer program.allocator.free(const_entries);
        @memset(const_entries, false);
        for (view.view.const_templates.templates.items()) |const_template| switch (const_template.state) {
            .eval_template => |eval| if (program.moduleByKey(.{ .bytes = eval.entry_template.artifact.bytes }).index == view.index) {
                const_entries[@backingInt(eval.entry_template.template)] = true;
            },
            .reserved, .stored_const, .unimplemented => {},
        };
        for (templates, 0..) |template, index| {
            if (!unitEmitsTemplate(view, template, forwarded_roots, const_entries[index])) continue;
            if (try templateRejected(program, view, template)) continue;
            const worker = try program.templateWorker(view.index, @fromBackingInt(@intCast(index)));
            _ = try program.methodEntryWorker(worker);
            // A `List` template's integer list workers are lowered with it,
            // in `ListIntItem` order: every importer's direct calls at those
            // types name them by symbol (design.md "Pre-Specialized Integer
            // List Workers").
            if (try program.listItemSlot(worker) != null) {
                for (std.enums.values(ListIntItem)) |item| {
                    const int_worker = try program.listIntTemplateWorker(view.index, @fromBackingInt(@intCast(index)), item);
                    if (program.returnsIterator(int_worker)) _ = try program.reuseVariant(int_worker, .slot);
                }
            }
            // A template whose result is an iterator has a step slot variant,
            // which an importer's loops hand their step slots to (design.md
            // "Loop Step Slots").
            if (program.returnsIterator(worker)) _ = try program.reuseVariant(worker, .slot);
        }
        var seeded_local_procedures: collections.DenseMapUnmanaged(ExprId, void) = .empty;
        defer seeded_local_procedures.deinit(program.allocator);
        for (view.view.method_registry.entries.items(), 0..) |entry, entry_index| {
            const target = entry.target orelse continue;
            const template = switch (target.kind) {
                .procedure => |procedure| procedure.template,
                .local_proc => |local| {
                    try seedLocalMethod(program, view, local.expr, &seeded_local_procedures);
                    continue;
                },
                .structural, .callable_binding => continue,
            };
            const owner = program.moduleByKey(.{ .bytes = template.artifact.bytes });
            if (try templateRejected(program, owner, owner.view.checked_procedure_templates.get(template.template))) continue;
            const worker = try program.templateRefWorker(template);
            // Every importer's descriptor of the owner names the entry of
            // inspection's use.
            if (view.view.method_registry.inspectOverrideAt(@intCast(entry_index)) != null and program.inspectedThroughUse(worker))
                _ = try program.inspectUseWorker(.{ .module = view.index, .entry = @intCast(entry_index) });
            if (program.worker(worker).imported) continue;
            _ = try program.methodEntryWorker(worker);
        }
        for (view.bodies().defaultExprs()) |default| {
            _ = try program.defaultWorker(view.index, @fromBackingInt(default));
        }
        try seedStoredValueWorkers(program, view, &stored_value_workers);
    }
    try program.drain();
    // The unit defines, and so exports, the workers it lowers. A template
    // only a stored lambda's restore names, as the lambda's owner, is a
    // scope here and has no body (`Decoder.workerAs(.lambda_owner)`).
    for (program.workers.items) |worker| {
        if (worker.imported or !worker.lowered or !Program.exportableKind(worker.key)) continue;
        const spec = program.result.store.getProcSpecPtr(worker.proc);
        spec.exported = true;
        spec.module_worker = true;
        try program.result.exported_procs.append(program.allocator, worker.proc);
    }
    try recordExports(program, stored_value_workers.items);
}

/// Set up the workers a function value of `method`, a local procedure that
/// is a method of a type `view` declares in a function body, is built from
/// in a declaration context. A caller of the declaring function in another
/// module builds one when a dictionary it passes calls the method, as a
/// lambda of the worker of the scope declaring it capturing the instantiation of the
/// method's scheme (`Builder.localProcDeclaration`), and with it the other
/// local procedures the method refers to. `seeded` holds the local procedures
/// of `view` already set up, so each is visited once however many methods
/// refer to it.
fn seedLocalMethod(program: *Program, view: *const types.ModuleView, method: ExprId, seeded: *collections.DenseMapUnmanaged(ExprId, void)) Allocator.Error!void {
    const bodies = view.bodies();
    var pending: std.ArrayList(ExprId) = .empty;
    defer pending.deinit(program.allocator);
    try pending.append(program.allocator, method);
    while (pending.pop()) |procedure| {
        if ((try seeded.getOrPut(program.allocator, procedure)).found_existing) continue;
        if (try program.hasError(view.index, bodies.exprType(procedure))) continue;
        const site_index = (try program.nestedProcSite(view.index, procedure)) orelse
            invariant("a local procedure has no nested procedure site");
        const site = view.view.nested_proc_sites.sites.items()[site_index];
        // A default's own local procedures are reached only in its body.
        const owner = switch (site.owner) {
            .template => |ref| ref,
            .default_root => continue,
        };
        if (try templateRejected(program, view, view.view.checked_procedure_templates.get(owner.template))) continue;
        for (try program.siteCaptures(view.index, procedure)) |capture| {
            const local = (try program.localProcBinding(view.index, capture.pattern)) orelse continue;
            try pending.append(program.allocator, local.expr);
        }
        // A procedure only direct calls reach has no function value.
        if (site.direct_calls_only) continue;
        // The generalized locals it is declared in, innermost first
        // (`Body.Builder.lexicalScope`).
        var enclosing: std.ArrayList(ExprId) = .empty;
        defer enclosing.deinit(program.allocator);
        var next = (try program.enclosingLocal(view, site)).get();
        while (next) |scope_id| {
            const scope = view.view.checked_procedure_templates.dispatch_scopes.items()[@backingInt(scope_id)];
            try enclosing.append(program.allocator, scope.checked_expr);
            next = scope.parent.get();
        }
        const template = try program.templateRefScope(owner);
        var builder = try Body.Builder.init(program, template);
        defer builder.deinit();
        var outer = template;
        while (enclosing.pop()) |scope_expr| outer = try builder.storedLambdaWorker(outer, procedureLambda(bodies, scope_expr), false);
        const lambda_expr = procedureLambda(bodies, procedure);
        _ = try builder.storedLambdaWorker(outer, lambda_expr, false);
        _ = try builder.storedLambdaWorker(outer, lambda_expr, true);
    }
}

/// The lambda of the procedure expression `expr`, a lambda or a closure.
fn procedureLambda(bodies: *const checked.CheckedBodies, expr: ExprId) ExprId {
    return if (bodies.exprDataKind(expr) == .closure) bodies.exprDataOf(expr, .closure).lambda else expr;
}

/// Set up the workers the stored function values of `view`'s compile-time
/// roots name, exactly as a reader's restore does (`StoredFn.recipeWorkers`),
/// appending them to `out`. No procedure restores a stored value for
/// another object (`unitEmitsTemplate`): each reader restores it, naming
/// these workers, so this unit lowers and exports them.
fn seedStoredValueWorkers(program: *Program, view: *const types.ModuleView, out: *std.ArrayList(WorkerId)) Allocator.Error!void {
    const store = view.view.const_store;
    var seen = try std.DynamicBitSetUnmanaged.initEmpty(program.allocator, store.nodeCount());
    defer seen.deinit(program.allocator);
    var pending: std.ArrayList(checked.ConstNodeId) = .empty;
    defer pending.deinit(program.allocator);
    for (view.view.compile_time_roots.roots.items()) |root| {
        if (!rootValueRestoredByReaders(root)) continue;
        switch (root.payloadFor(.boxy)) {
            .const_node => |node| try pending.append(program.allocator, node),
            .fn_value, .pending, .unevaluated, .discarded, .expect, .runtime => {},
        }
    }
    while (pending.pop()) |node| {
        if (seen.isSet(@backingInt(node))) continue;
        seen.set(@backingInt(node));
        switch (store.get(node)) {
            .pending, .image, .crash, .checked_error => {},
            .fn_value => invariant("a Boxy stored value holds an LSS function"),
            .list => |list| try pending.appendSlice(program.allocator, list.items),
            .box => |inner| try pending.append(program.allocator, inner),
            .tuple, .record => |items| try pending.appendSlice(program.allocator, items),
            .tag => |tag| try pending.appendSlice(program.allocator, tag.payloads),
            .nominal => |nominal| try pending.append(program.allocator, nominal.backing),
            .boxy_fn => |function| {
                try StoredFn.recipeWorkers(program, store.strBytes(function.recipe), out);
                try pending.appendSlice(program.allocator, function.captures);
            },
        }
    }
}

/// Whether readers restore the stored value of `root` themselves, so no
/// procedure of its module restores it for them: a constant's, a callable
/// binding's, or a polymorphic constant instance's stored value.
fn rootValueRestoredByReaders(root: checked.CompileTimeRoot) bool {
    return switch (root.kind) {
        .constant, .hoisted_constant, .callable_binding => true,
        .literal_argument => blk: {
            const argument = root.literal_argument orelse invariant("a literal argument root records no literal argument");
            break :blk argument.site.kind == .constant_instance;
        },
        .expect, .repl_expr, .interpolation_conversion, .hoisted_validation, .numeral_conversion, .quote_conversion => false,
    };
}

/// Record, for each worker the unit exports, what an importer resolves a
/// needs list's name of it to and whether it is importer-visible
/// (`LirProgram.BoxyExport`; design.md "Caching Under `.boxy`").
///
/// Another unit reads a worker's export record (its ownership signature
/// when it calls the worker, its needs when it fills the worker's table)
/// only for a worker it can name, and it names a worker of this module only
/// through what this module's checked interface or its records say:
///
/// - a template its checked module names to importers: an exposed
///   definition, an exposed binding's template or the template an exposed
///   procedure alias forwards to, a registered method, an exposed
///   constant's entry procedure, and the entry wrapper of a callable
///   binding, with each one's integer list workers;
/// - every worker a stored function value of a compile-time root names,
///   which a reader restoring the value names (`seedStoredValueWorkers`);
/// - every default, which a construction omitting its field calls;
/// - every entry of inspection's use of an override, which an importer's
///   descriptor of the owner holds;
/// - every lambda and dictionary entry that takes a type table: a function
///   value an importer's compile-time evaluation stored can be any of them,
///   and restoring it fills its table;
/// - every worker a visible worker's needs list names, whose table an
///   importer fills or whose callable it builds when it fills the visible
///   worker's table.
///
/// Everything else (a private helper, a lambda with no table, a template's
/// entry with no table) is named by another unit only by identity, and
/// nothing reads a record of it. Only visible records are in the module's
/// export digest, so an edit to anything else leaves its importers' keys
/// alone. The outcome-restitution variant ARC later publishes for a worker
/// gets a record as visible as the worker's (`finishLoweredOutput`), since
/// an importer demands it only through a call of the worker.
fn recordExports(program: *Program, stored_value_workers: []const WorkerId) Allocator.Error!void {
    const allocator = program.allocator;
    const visible = try allocator.alloc(bool, program.workers.items.len);
    defer allocator.free(visible);
    @memset(visible, false);
    var pending: std.ArrayList(WorkerId) = .empty;
    defer pending.deinit(allocator);
    const Visit = struct {
        program: *Program,
        visible: []bool,
        pending: *std.ArrayList(WorkerId),

        fn worker(self: @This(), id: WorkerId) Allocator.Error!void {
            const record = self.program.worker(id);
            if (record.imported or !record.lowered or !Program.exportableKind(record.key)) return;
            if (self.visible[@backingInt(id)]) return;
            self.visible[@backingInt(id)] = true;
            try self.pending.append(self.program.allocator, id);
        }

        fn template(self: @This(), module_index: ModuleIndex, ref: checked_names.ProcedureTemplateRef) Allocator.Error!void {
            const owner = self.program.moduleByKey(.{ .bytes = ref.artifact.bytes });
            if (owner.index != module_index) return;
            for ([_]ReuseKind{ .none, .slot }) |reuse| {
                if (self.program.worker_ids.get(.{ .template = .{ .module = module_index, .template = ref.template, .reuse = reuse } })) |id| try self.worker(id);
                for (std.enums.values(ListIntItem)) |item| {
                    if (self.program.worker_ids.get(.{ .template = .{ .module = module_index, .template = ref.template, .binding = .{ .list_int = item }, .reuse = reuse } })) |id| try self.worker(id);
                }
            }
        }

        /// The wrappers of the `literal_argument` roots of `module_index`
        /// that the edge of procedure alias lookup `lookup` reads: an
        /// importer dispatching through the alias reads them through the
        /// alias's scope (`Builder.aliasTargetInstance`).
        fn literalRoots(self: @This(), module_index: ModuleIndex, lookup: ExprId) Allocator.Error!void {
            for (self.program.module(module_index).view.checked_procedure_templates.literalEdgeArgs(.{ .use = lookup })) |source| switch (source) {
                .root => |root| if (self.program.wrapper_by_root.get(.{ .module = module_index, .root = root })) |wrapper| try self.template(module_index, wrapper),
                .forwarded, .unbound => {},
            };
        }

        /// The template a procedure binding of `module_index` calls,
        /// following procedure aliases to the binding they forward to.
        fn binding(self: @This(), module_index: ModuleIndex, body: checked.ProcedureBindingBody) Allocator.Error!void {
            var current = body;
            var current_module = module_index;
            while (true) switch (current) {
                .direct_template => |direct| return self.template(current_module, Program.directTemplate(direct.template)),
                .checked_error => return,
                .callable_eval_template => |template_id| {
                    const owner = self.program.module(current_module);
                    const callable = owner.view.callable_eval_templates.templates[@backingInt(template_id)];
                    const forwarded = callable.forwarded_lookup.get() orelse {
                        if (self.program.wrapper_by_root.get(.{ .module = current_module, .root = callable.root })) |wrapper| try self.template(current_module, wrapper);
                        return;
                    };
                    const ref_id = owner.view.resolved_value_refs.lookupIdByExpr(forwarded) orelse
                        invariant("a procedure alias's lookup has no resolved reference");
                    var ref = owner.view.resolved_value_refs.ref(ref_id);
                    while (true) switch (ref) {
                        .local_proc => |local| {
                            const final = local.alias_target orelse invariant("a callable alias has no recorded target");
                            ref = owner.view.resolved_value_refs.ref(final);
                        },
                        .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .top_level_proc, .imported_proc, .hosted_proc, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc, .promoted_top_level_proc => break,
                    };
                    const next: checked.ProcedureBindingRef = switch (ref) {
                        .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |target| target.binding,
                        .platform_required_proc => |required| required.procedure.binding,
                        .local_param, .local_value, .local_mutable_version, .pattern_binder, .local_proc, .selected_hoisted_const, .top_level_const, .imported_const, .platform_required_declaration, .platform_required_checked_error, .platform_required_const => invariant("a procedure alias forwards only to a procedure, as checking requires"),
                    };
                    const resolved = self.program.procedureBinding(next);
                    current_module = resolved.module;
                    current = resolved.body;
                },
            };
        }
    };
    const visit: Visit = .{ .program = program, .visible = visible, .pending = &pending };

    for (program.modules.views.items) |*view| {
        if (!program.ownsModule(view.index)) continue;
        const module_index = view.index;
        for (view.view.exported_procedure_bindings.bindings) |exported| try visit.binding(module_index, exported.body);
        for (view.view.callable_eval_templates.templates) |callable| {
            if (callable.forwarded_lookup.get()) |lookup| try visit.literalRoots(module_index, lookup);
        }
        for (view.view.method_registry.method_aliases.items()) |alias| switch (alias.binding) {
            .local => |local| try visit.literalRoots(module_index, local.lookup),
            .top_level => {},
        };
        for (view.view.method_registry.entries.items()) |entry| {
            const target = entry.target orelse continue;
            switch (target.kind) {
                .procedure => |procedure| try visit.template(module_index, procedure.template),
                .local_proc, .structural, .callable_binding => {},
            }
        }
        for (view.view.exported_const_templates.templates) |exported| switch (exported.template.state) {
            .eval_template => |eval_template| try visit.template(module_index, eval_template.entry_template),
            .reserved, .stored_const, .unimplemented => {},
        };
        for (view.view.compile_time_roots.roots.items()) |root| switch (root.kind) {
            .callable_binding => if (program.wrapper_by_root.get(.{ .module = module_index, .root = root.id })) |wrapper| try visit.template(module_index, wrapper),
            .constant, .hoisted_constant, .hoisted_validation, .expect, .numeral_conversion, .quote_conversion, .interpolation_conversion, .repl_expr, .literal_argument => {},
        };
    }
    // Every reader restoring a stored function value of these modules names
    // the workers its recipe names.
    for (stored_value_workers) |id| try visit.worker(id);
    for (program.workers.items, 0..) |worker, index| switch (worker.key) {
        .default, .inspect_use => try visit.worker(@fromBackingInt(@intCast(index))),
        .lambda, .method_entry => if (worker.needs != null) try visit.worker(@fromBackingInt(@intCast(index))),
        .template, .adapter, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry => {},
    };
    while (pending.pop()) |id| {
        const needs = program.worker(id).needs orelse continue;
        for (needs.recipes) |recipe| switch (recipe) {
            .callable => |callable| try visit.worker(callable.entry),
            .table => |table| try visit.worker(table.worker),
            .input, .inherited, .scope_table, .desc, .args_desc, .tag_index, .field_index, .update_plan, .rest_desc, .adapt_plan, .names_block => {},
        };
    }

    const result_allocator = program.result.store.allocator;
    try program.result.boxy_exports.ensureTotalCapacity(result_allocator, @intCast(program.result.exported_procs.items.len));
    for (program.workers.items, visible) |worker, is_visible| {
        if (worker.imported or !worker.lowered or !Program.exportableKind(worker.key)) continue;
        const template: collections.OptionalU32 = switch (worker.key) {
            .template => |key| .some(@backingInt(key.template)),
            .lambda, .method_entry, .default, .adapter, .structural, .structural_map, .root, .codec, .static_data, .inline_literal, .crash_dictionary, .convert, .literal_thunk, .root_slot, .root_restore, .callable_eval_entry, .inspect_use => .none,
        };
        program.result.boxy_exports.putAssumeCapacity(program.result.store.getProcSpecImmediate(worker.proc).identity, .{ .template = template, .visible = is_visible });
    }
    try recordScopeTemplates(program);
}

/// Record the position of every template of this unit's modules that a
/// link's encoding of one of its exported workers names but whose worker the
/// unit does not export (`LirProgram.BoxyScopeTemplate`).
///
/// A link's encoding (function metadata, a needs list) names a lambda by its
/// owner's template and its outer workers, and a template by its worker's
/// identity, which a reader resolves through the template's record
/// (`StoredFn.Decoder.template`). A lambda written in the body of a
/// constant, a callable binding or a polymorphic constant's instance whose
/// value is stored has that root's entry wrapper as its owner and its
/// outermost scope, and the unit neither lowers nor emits the wrapper
/// (design.md "Stored Function Values"), so no record of an emitted worker
/// locates it. Yet the function value such a lambda builds reaches another
/// unit's function metadata reader whenever that unit's compile-time
/// evaluation runs code of this module's object that restores the value, as
/// a constant reading an exposed constant that holds it does. A scope's
/// record carries its template's position and no calling contract, so no
/// unit calls the wrapper or fills a table through it; like every template
/// position it is no part of the export digest.
///
/// The encoder itself records them (`Program.noteLinkTemplate`), so the
/// records are the templates encodings write. Every encoding this unit
/// publishes records what it writes as it writes it, including any written
/// after this point, and here the unit encodes each worker it exports as a
/// link's encoding does and discards the bytes: an importer's encoding of
/// its own worker over one of this unit's (an adapter over its lambda) names
/// what this unit's encoding of that worker names, and this object's records
/// are final before any importer lowers. An importer reaches only exported
/// workers.
fn recordScopeTemplates(program: *Program) Allocator.Error!void {
    try StoredFn.recordExportedLinkTemplates(program);
}

/// Whether checking rejected `template`'s signature: it has no type to lower
/// at, and every use of it is a runtime error of its own. The signature is
/// the function type together with its where clause's method signatures
/// (the evidence parameters' callable and dispatcher types), every type
/// `Program.templateScope` converts; a rejected method signature makes the
/// whole annotation erroneous (design.md "Every Rejection Is Explicit
/// Recovery").
fn templateRejected(program: *Program, view: *const types.ModuleView, template: checked.CheckedProcedureTemplate) Allocator.Error!bool {
    if (try program.hasError(view.index, template.checked_fn_root)) return true;
    for (view.view.checked_procedure_templates.templateEvidenceParams(&template)) |param| {
        if (try program.hasError(view.index, param.callable_ty)) return true;
        if (try program.hasError(view.index, param.dispatcher_ty)) return true;
    }
    return false;
}

/// Whether a module unit emits `template` (design.md "Per-Module Output"):
/// every template another object may call or compose, which leaves out the
/// wrappers of `expect` and REPL roots, of literal conversion roots, and of
/// validation roots. Nothing reaches the first two but a test plan's or a
/// REPL's own roots, and each of those lowers as one program; nothing calls
/// a conversion root's wrapper at all, since every use restores the root's
/// stored value or converts its literal in place (`restoreConversionRoot`;
/// design.md "Literal Arguments"); and a validation root has no value for
/// any body to read.
/// Exact procedure aliases forward to their targets without evaluator wrappers.
/// A root whose value compile-time evaluation stored has no caller of its
/// wrapper either when every reader restores the value where it reads: a
/// constant's (unless its template still names the wrapper as its entry
/// procedure, `const_entry`), a callable binding's and a polymorphic
/// constant instance's (`rootValueRestoredByReaders`). The workers a stored
/// function value names are set up without the wrapper
/// (`seedStoredValueWorkers`).
fn unitEmitsTemplate(view: *const types.ModuleView, template: checked.CheckedProcedureTemplate, forwarded_roots: []const bool, const_entry: bool) bool {
    return switch (template.body) {
        .checked_body, .intrinsic_wrapper, .unimplemented => true,
        .entry_wrapper => |wrapper_id| blk: {
            const root_id = view.view.entry_wrappers.get(wrapper_id).root;
            if (forwarded_roots[@backingInt(root_id)]) break :blk false;
            const root = view.view.compile_time_roots.root(root_id);
            break :blk switch (root.kind) {
                .expect, .repl_expr, .interpolation_conversion, .hoisted_validation, .numeral_conversion, .quote_conversion => false,
                .constant, .hoisted_constant => const_entry or root.payloadFor(.boxy) != .const_node,
                .callable_binding, .literal_argument => !(rootValueRestoredByReaders(root) and root.payloadFor(.boxy) == .const_node),
            };
        },
    };
}

fn seedSourceFiles(program: *Program) Allocator.Error!void {
    const allocator = program.allocator;
    const count = program.modules.views.items.len;
    const order = try allocator.alloc(u32, count);
    defer allocator.free(order);
    for (order, 0..) |*slot, index| slot.* = @intCast(index);
    std.mem.sort(u32, order, program, struct {
        fn lessThan(p: *Program, a: u32, b: u32) bool {
            const a_view = &p.modules.views.items[a];
            const b_view = &p.modules.views.items[b];
            return std.mem.order(u8, &p.modules.linkName(a_view.index), &p.modules.linkName(b_view.index)) == .lt;
        }
    }.lessThan);
    program.source_files = try program.arena.allocator().alloc(u32, count);
    program.lowering_module_ids = try program.arena.allocator().alloc(LIR.LoweringModuleId, count);
    const files = try allocator.alloc(base.SourceFileEntry, count);
    defer allocator.free(files);
    for (order, 0..) |module_position, file_index| {
        const view = &program.modules.views.items[module_position];
        files[file_index] = .{
            .name = view.view.module_env.module_name,
            // Persisted unit metadata must be identical across checkouts.
            // In-process programs keep current workspace names for reporting;
            // cached unit locations rebind through module_identity instead.
            .qualified_name = switch (program.input.unit) {
                .module => if (program.input.compile_time) view.view.module_env.qualifiedModuleName() else view.view.module_env.module_name,
                .program => view.view.module_env.qualifiedModuleName(),
            },
            .module_identity = program.modules.linkName(view.index),
        };
        program.source_files[module_position] = @intCast(file_index);
        // A module unit's object outlives the compilation that built it, and
        // its key covers each module's link name but not its checked key.
        const failure_identity = if (program.moduleUnit() != null) program.modules.linkName(view.index) else view.key.bytes;
        program.lowering_module_ids[module_position] = try program.result.appendLoweringModule(view.key, failure_identity);
    }
    try program.result.store.setSourceFiles(files);
}

/// Bind every hosted procedure in scope to its external symbol and dispatch
/// slot: the platform header's hosted section, in order, when a platform is
/// in scope; otherwise every declaration in a stable order.
fn initHosted(program: *Program) Allocator.Error!void {
    const allocator = program.allocator;
    if (program.moduleUnit()) |unit| if (unit.hosted_bindings) |bindings| {
        const root = program.moduleByKey(program.input.modules.root.module.key.digest());
        for (root.view.hosted_procs.procs.items()) |proc| {
            try program.hosted.put(allocator, .{ .module = root.index, .template = proc.template.template }, .{
                .symbol = root.nameStore().externalSymbolNameText(proc.external_symbol_name),
                .dispatch_index = null,
            });
        }
        for (bindings) |binding| {
            program.hosted.getPtr(.{ .module = root.index, .template = binding.template }).?.* = .{
                .symbol = binding.symbol,
                .dispatch_index = binding.dispatch_index,
            };
        }
        return;
    };
    const DefKey = struct { module: ModuleIndex, def: u32 };
    var by_def: std.AutoHashMapUnmanaged(DefKey, TemplateKey) = .empty;
    defer by_def.deinit(allocator);
    const Ordered = struct { key: TemplateKey, order: []const u8, def: u32, digest: [32]u8 };
    var ordered: std.ArrayList(Ordered) = .empty;
    defer ordered.deinit(allocator);
    var platform: ?*const types.ModuleView = null;
    for (program.modules.views.items) |*view| {
        if (view.view.module_identity.kind == .platform) platform = view;
        for (view.view.hosted_procs.procs.items()) |proc| {
            const owner = program.moduleByKey(.{ .bytes = proc.template.artifact.bytes });
            const key: TemplateKey = .{ .module = owner.index, .template = proc.template.template };
            try program.hosted.put(allocator, key, .{
                .symbol = view.view.canonical_names.externalSymbolNameText(proc.external_symbol_name),
                .dispatch_index = null,
            });
            try by_def.put(allocator, .{ .module = view.index, .def = @backingInt(proc.def_idx) }, key);
            try ordered.append(allocator, .{ .key = key, .order = proc.orderKey(view.view.hosted_procs), .def = @backingInt(proc.def_idx), .digest = view.key.bytes });
        }
    }
    if (platform) |view| {
        for (view.view.hosted_bindings.bindings.items(), 0..) |binding, index| {
            const target = switch (program.input.unit) {
                .program => program.moduleByKey(binding.target_checked_module),
                // A unit binds the hosted functions of the modules it lowers;
                // a binding of another module's function is that module's
                // unit's.
                .module => program.modules.find(binding.target_checked_module) orelse continue,
            };
            const key = by_def.get(.{ .module = target.index, .def = @backingInt(binding.target_def) }) orelse
                invariant("a hosted section names a function with no hosted declaration in scope");
            program.hosted.getPtr(key).?.* = .{
                .symbol = view.view.canonical_names.externalSymbolNameText(binding.external_symbol_name),
                .dispatch_index = @intCast(index),
            };
        }
        return;
    }
    std.mem.sort(Ordered, ordered.items, {}, struct {
        fn lessThan(_: void, a: Ordered, b: Ordered) bool {
            return switch (std.mem.order(u8, a.order, b.order)) {
                .lt => true,
                .gt => false,
                .eq => if (a.def != b.def) a.def < b.def else std.mem.order(u8, &a.digest, &b.digest) == .lt,
            };
        }
    }.lessThan);
    for (ordered.items, 0..) |item, index| program.hosted.getPtr(item.key).?.dispatch_index = @intCast(index);
}

/// Bind each platform requirement identity variable to the app type the
/// app's checking solved it to: the platform's code is lowered at the types
/// the app provides for its requirements.
fn solvePlatformIdentities(program: *Program) Allocator.Error!void {
    const platform = for (program.modules.views.items) |*view| {
        if (view.view.platform_type_inputs.requirements.items().len != 0) break view;
    } else return;
    for (program.modules.views.items) |*app| {
        const table = app.view.platform_requirement_solutions;
        for (table.solutions.items()) |solution| {
            if (solution.requires_idx >= platform.view.platform_type_inputs.requirements.items().len) invariant("an app solves a requirement its platform does not declare");
            const requirement = platform.view.platform_type_inputs.requirements.items()[solution.requires_idx];
            const formals = platform.view.platform_type_inputs.identities.items()[requirement.identities.start..][0..requirement.identities.len];
            const solved = table.identity_solutions.items()[solution.identity_start..][0..solution.identity_len];
            if (formals.len != solved.len) invariant("an app's requirement solution differs from its requirement's identity variables");
            for (formals, solved) |formal, app_ty| {
                const ty = try program.converter().convert(app.index, app_ty, .{ .module = app.index, .vars = &.{}, .bound = &.{} });
                try program.platform_identities.put(program.allocator, .{ .module = platform.index, .ty = formal }, ty);
            }
        }
    }
}

/// A root's worker: its template's, which a host-shaped wrapper would call
/// with static hidden arguments when the worker has any.
fn lowerRoot(program: *Program, request: checked.RootRequest, index: u32, source_module: ModuleIndex) Allocator.Error!WorkerId {
    // A root whose target takes no hidden arguments is the target itself.
    const direct: ?checked_names.ProcedureTemplateRef = if (request.procedure_template) |template|
        template
    else if (request.procedure_binding) |binding| switch (program.module(source_module).view.top_level_procedure_bindings.bindings.items()[@backingInt(binding)].body) {
        .direct_template => |direct| Program.directTemplate(direct.template),
        // A rejected binding's root is a wrapper that crashes.
        .callable_eval_template, .checked_error => null,
    } else null;
    if (direct) |template| {
        const id = try program.templateRefWorker(template);
        const worker = program.worker(id);
        if (worker.scheme_vars.len == 0 and worker.dictionary_params.len == 0) return id;
    }
    return try program.rootWorker(index, request, source_module);
}

/// The host boundary digest of a platform entrypoint: the types and layouts
/// its root procedure takes and returns.
fn hostBoundaryDigest(program: *Program, request: checked.RootRequest, source_module: ModuleIndex) Allocator.Error!host_boundary.Digest {
    const allocator = program.allocator;
    const root_ty = try program.converter().convert(source_module, request.checked_type, .{ .module = source_module, .vars = &.{}, .bound = &.{} });
    var values: std.ArrayList(HostBoundaryGraph.Edge) = .empty;
    defer values.deinit(allocator);
    const graph: HostBoundaryGraph = .{ .program = program };
    switch (program.store.get(root_ty)) {
        .function => |function| try graph.abiValues(function.args, function.ret, &values),
        .primitive, .empty_record, .record, .tuple, .tag_union, .list, .box, .nominal, .variable => try values.append(allocator, .{ .node = root_ty, .position = 0, .layout = try program.layouts.layoutOf(root_ty) }),
    }
    var walk = host_boundary.Walk(TypeId, HostBoundaryGraph, Allocator.Error).init(allocator, &program.result.layouts, graph);
    defer walk.deinit();
    return try walk.signature(values.items);
}

/// The `.boxy` types a host boundary digest walks, numbered as their
/// committed layouts number fields and variants. Every function value is an
/// erased callable whose ABI is its function type's arguments and result.
const HostBoundaryGraph = struct {
    program: *Program,

    const Edge = host_boundary.Edge(TypeId);

    pub fn shape(self: HostBoundaryGraph, ty: TypeId, edges: *std.ArrayList(Edge)) Allocator.Error!host_boundary.Shape(TypeId) {
        const program = self.program;
        const allocator = program.allocator;
        switch (program.store.get(ty)) {
            .primitive, .empty_record => return .leaf,
            .variable => invariant("a type variable reached a host boundary"),
            .nominal => |nominal| return if (nominal.has_backing) .{ .transparent = try program.layouts.converter.backing(ty) } else .leaf,
            .list => |elem| try edges.append(allocator, .{ .node = elem, .position = 0 }),
            // `Box(function)` is the function's erased callable.
            .box => |payload| {
                if (program.store.get(payload) == .function) return .{ .transparent = payload };
                try edges.append(allocator, .{ .node = payload, .position = 0 });
            },
            .tuple => |items| for (program.store.span(items), 0..) |item, index| {
                try edges.append(allocator, .{ .node = item, .position = @intCast(index) });
            },
            .record => |record| {
                if (record.ext != .none) invariant("an open record reached a host boundary");
                // Storage interning can grow the store under its own spans.
                const fields = try allocator.dupe(types.Field, program.store.fieldSpan(record.fields));
                defer allocator.free(fields);
                for (fields, 0..) |field, index| {
                    try edges.append(allocator, .{ .node = try program.layouts.fieldStorage(field), .position = @intCast(index) });
                }
            },
            .tag_union => |tag_union| {
                if (tag_union.ext != null) invariant("an open tag union reached a host boundary");
                const tags = try allocator.dupe(types.Tag, program.store.tagSpan(tag_union.tags));
                defer allocator.free(tags);
                for (tags, 0..) |tag, index| {
                    const payloads = try allocator.dupe(TypeId, program.store.span(tag.payloads));
                    defer allocator.free(payloads);
                    const payload = try program.layouts.tagPayload(payloads) orelse continue;
                    try edges.append(allocator, .{ .node = payload, .position = @intCast(index) });
                }
            },
            .function => |function| {
                try self.abiValues(function.args, function.ret, edges);
                return .erased;
            },
        }
        return .container;
    }

    /// A function's ABI values: its arguments in order, then its result,
    /// each with its committed layout.
    fn abiValues(self: HostBoundaryGraph, args_span: types.Span, ret: TypeId, out: *std.ArrayList(Edge)) Allocator.Error!void {
        const program = self.program;
        const args = try program.allocator.dupe(TypeId, program.store.span(args_span));
        defer program.allocator.free(args);
        for (args, 0..) |arg, index| {
            try out.append(program.allocator, .{ .node = arg, .position = @intCast(index), .layout = try program.layouts.layoutOf(arg) });
        }
        try out.append(program.allocator, .{ .node = ret, .position = @intCast(args.len), .layout = try program.layouts.layoutOf(ret) });
    }
};

/// Test scaffolding: a Program from the real `createProgram` over an empty
/// checked-module set, with no module registered. Tests register the module
/// views they need, made by `view`. It is initialized in place because the
/// Program's input points at the set it holds.
pub const TestProgram = struct {
    allocator: Allocator,
    empty: Common.EmptyCheckedModulesForTest,
    program: *Program,

    pub fn init(self: *TestProgram, allocator: Allocator, unit: Unit) Allocator.Error!void {
        self.allocator = allocator;
        try self.empty.init(allocator);
        errdefer self.empty.deinit(allocator);
        self.program = try createProgram(allocator, .{
            .modules = self.empty.modules(),
            .roots = .{},
            .target_usize = .u64,
            .unit = unit,
        });
    }

    pub fn deinit(self: *TestProgram) void {
        destroySchemaProgram(self.program);
        self.empty.deinit(self.allocator);
    }

    /// The empty module's view under the identity whose bytes are all `byte`.
    pub fn view(self: *const TestProgram, byte: u8) checked.ImportedModuleView {
        var result = self.empty.view();
        result.key = .{ .bytes = @splat(byte) };
        result.module_identity.stable_hash = @splat(byte);
        return result;
    }
};

test "a generated worker's identity is its content, whatever lowering reaches it" {
    const allocator = std.testing.allocator;
    var export_interfaces = ExportInterfaces.init(allocator, std.testing.io);
    defer export_interfaces.deinit();
    var module_names: types.ModuleNames = .{};
    defer module_names.deinit(allocator);
    const unit: Unit = .{ .module = .{ .imports = &export_interfaces, .root = false, .names = &module_names } };
    var identities: [2][4]LIR.ProcIdentity = undefined;
    var record_ids: [2]TypeId = undefined;
    for (0..2) |round| {
        var test_program: TestProgram = undefined;
        try test_program.init(allocator, unit);
        defer test_program.deinit();
        const program = test_program.program;
        const module_index = try program.modules.add(&test_program.view(7));
        const store = &program.store;
        const number = try store.primitive(.u64);
        // The second lowering interns another type first, so the same
        // types get other ids there.
        if (round == 1) _ = try store.intern(.{ .tuple = &.{ number, number } });
        const name_x = try store.internName("x");
        const record = try store.intern(.{ .record = .{ .fields = &.{.{ .name = name_x, .ty = number, .kind = .inline_slot }}, .ext = null } });
        record_ids[round] = record;
        const function = try store.intern(.{ .function = .{ .args = &.{record}, .ret = number, .effectful = false } });
        // Both lowerings obtain the same target identity from the worker
        // producer; its WorkerId belongs to this lowering's inventory.
        const target_id = try program.structuralWorker(module_index, .to_hash);
        identities[round] = .{
            try program.generatedWorkerIdentity(.{ .structural = .is_eq }, module_index, round, &.{}),
            try program.generatedWorkerIdentity(.{ .structural = .to_hash }, module_index, round + 1, &.{}),
            try program.generatedWorkerIdentity(.{ .adapter = .{ .outer = target_id, .from = function, .to = function } }, module_index, round + 2, &.{}),
            try program.generatedWorkerIdentity(.{ .literal_thunk = .{ .target = target_id, .bound = record, .literal_requirement = 1 } }, module_index, round + 3, &.{}),
        };
        // A program's own worker is local to the program.
        program.input.unit = .program;
        const local = try program.generatedWorkerIdentity(.{ .structural = .is_eq }, module_index, round, &.{});
        try std.testing.expect(!std.meta.eql(identities[round][0], local));
    }
    try std.testing.expect(record_ids[0] != record_ids[1]);
    for (identities[0], identities[1]) |first, second| try std.testing.expectEqual(first, second);
    // Workers of different content have different identities.
    for (identities[0], 0..) |identity, index| {
        for (identities[0][index + 1 ..]) |other| try std.testing.expect(!std.meta.eql(identity, other));
    }
}

test "Boxy field default identity survives substitution and stable type digests" {
    const allocator = std.testing.allocator;
    var digests: [2][3][32]u8 = undefined;
    for (0..2) |round| {
        var test_program: TestProgram = undefined;
        try test_program.init(allocator, .program);
        defer test_program.deinit();
        const program = test_program.program;
        for (0..2) |index| {
            _ = try program.modules.add(&test_program.view(@intCast(if (round == 0) index + 1 else 2 - index)));
        }
        const store = &program.store;
        const name = try store.internName("count");
        const variable = try store.variable(0);
        const number = try store.primitive(.u8);
        var fields = [_]types.Field{.{ .name = name, .ty = variable, .kind = .inline_slot }};
        for (0..3) |variant| {
            fields[0].default = .of(if (variant == 0) null else .{ .module = @fromBackingInt(@intCast(round)), .ordinal = @intCast(variant * 10) });
            const generic = try store.intern(.{ .record = .{ .fields = &fields, .ext = null } });
            const concrete = try program.substitute(allocator, generic, &.{number});
            const field = store.fieldSpan(store.get(concrete).record.fields)[0];
            try std.testing.expectEqual(number, field.ty);
            try std.testing.expectEqual(fields[0].default, field.default);
            digests[round][variant] = try program.typeContent(concrete);
        }
    }
    for (digests[0], digests[1]) |first, second| try std.testing.expectEqual(first, second);
    for (digests[0], 0..) |first, index| {
        for (digests[0][index + 1 ..]) |second| try std.testing.expect(!std.mem.eql(u8, &first, &second));
    }
}

test "Boxy error reachability Program owns one lazy memo and releases it before retention" {
    const allocator = std.testing.allocator;
    var checked_types = checked.CheckedTypeStore{};
    defer checked_types.deinit(allocator);
    checked_types.attachSynthesizedKeys(try checked.SynthesizedTypeKeys.create(allocator, std.testing.io, 0));
    const bad = try checked_types.appendSyntheticPayloadRoot(allocator, .err);
    const root = try checked_types.appendSyntheticPayloadRoot(allocator, .{ .tuple = try allocator.dupe(checked.CheckedTypeId, &.{bad}) });
    // Exercise the actual consumer API and lowering's completion cleanup.
    var test_program: TestProgram = undefined;
    try test_program.init(allocator, .program);
    defer test_program.deinit();
    const program = test_program.program;
    var view = test_program.view(1);
    view.checked_types = checked_types.view();
    const module = try program.modules.add(&view);
    defer program.releaseErrorTypes();
    try std.testing.expect(program.error_types == null);
    // Even a lowering that never queried errors can finish without a memo.
    program.finishErrorTypes();
    try std.testing.expect(program.error_types == null);
    try std.testing.expect(try program.hasError(module, root));
    const errors = program.error_types.?;
    try std.testing.expect(try program.hasError(module, root));
    try std.testing.expect(try program.hasError(module, bad));
    try std.testing.expectEqual(errors, program.error_types.?);
    try std.testing.expectEqual(@as(usize, 3), errors.stats().queries);
    try std.testing.expectEqual(@as(usize, 2), errors.stats().unique_expanded_nodes);
    // `run` executes this defer even when StoredFn retains the Program.
    program.finishErrorTypes();
    try std.testing.expect(program.error_types == null);
    program.releaseErrorTypes(); // later destruction of a retained Program
}

test "a requirement is a descriptor method's only at that method's interface" {
    const allocator = std.testing.allocator;
    var test_program: TestProgram = undefined;
    try test_program.init(allocator, .program);
    defer test_program.deinit();
    const program = test_program.program;
    const module = try program.modules.add(&test_program.view(1));
    const store = &program.store;
    const ty = try store.variable(0);
    const other = try store.variable(1);
    const str = try store.primitive(.str);
    const primitive_bool = try store.primitive(.bool);
    // A requirement states `Bool` as the builtin nominal type.
    const nominal_bool = try store.intern(.{ .nominal = .{
        .decl = .{ .module = module, .decl = .none },
        .args = &.{},
        .name = try store.internName("Bool"),
        .is_opaque = false,
        .builtin = .bool,
        .has_backing = false,
    } });
    const Case = struct { method: StructuralMethod, args: []const TypeId, ret: TypeId, effectful: bool = false, expected: bool };
    for ([_]Case{
        .{ .method = .is_eq, .args = &.{ ty, ty }, .ret = primitive_bool, .expected = true },
        .{ .method = .is_eq, .args = &.{ ty, ty }, .ret = nominal_bool, .expected = true },
        .{ .method = .is_eq, .args = &.{ ty, ty }, .ret = nominal_bool, .effectful = true, .expected = false },
        .{ .method = .is_eq, .args = &.{ty}, .ret = nominal_bool, .expected = false },
        .{ .method = .is_eq, .args = &.{ ty, ty, ty }, .ret = nominal_bool, .expected = false },
        .{ .method = .is_eq, .args = &.{ ty, other }, .ret = nominal_bool, .expected = false },
        .{ .method = .is_eq, .args = &.{ ty, ty }, .ret = str, .expected = false },
        .{ .method = .to_inspect, .args = &.{ty}, .ret = str, .expected = true },
        .{ .method = .to_inspect, .args = &.{ ty, ty }, .ret = str, .expected = false },
        .{ .method = .to_inspect, .args = &.{ty}, .ret = nominal_bool, .expected = false },
    }) |case| {
        const callable = try store.intern(.{ .function = .{ .args = case.args, .ret = case.ret, .effectful = case.effectful } });
        try std.testing.expectEqual(case.expected, try program.isOverrideInterface(case.method, ty, callable));
    }
}

test "a method taken by its name is apart from an interface even where it names no variable" {
    const allocator = std.testing.allocator;
    var test_program: TestProgram = undefined;
    try test_program.init(allocator, .program);
    defer test_program.deinit();
    const program = test_program.program;
    const store = &program.store;
    const str = try store.primitive(.str);
    const boolean = try store.primitive(.bool);
    const pair = try store.intern(.{ .tuple = &.{ str, str } });
    const triple = try store.intern(.{ .tuple = &.{ str, str, str } });
    const variable = try store.variable(0);
    const Case = struct { method: []const TypeId, interface: []const TypeId, apart: bool };
    for ([_]Case{
        .{ .method = &.{ pair, pair }, .interface = &.{ pair, pair }, .apart = false },
        .{ .method = &.{pair}, .interface = &.{ pair, pair }, .apart = true },
        .{ .method = &.{ triple, pair }, .interface = &.{ pair, pair }, .apart = true },
        .{ .method = &.{ variable, pair }, .interface = &.{ pair, pair }, .apart = false },
        .{ .method = &.{ variable, triple }, .interface = &.{ pair, pair }, .apart = true },
    }) |case| {
        const method = try store.intern(.{ .function = .{ .args = case.method, .ret = boolean, .effectful = false } });
        const interface = try store.intern(.{ .function = .{ .args = case.interface, .ret = boolean, .effectful = false } });
        const related = try program.relateVariablesAgreeing(allocator, &.{.{ method, interface }}, 1, null, &.{}, null, null, .by_name, .{});
        defer if (related) |bound| allocator.free(bound);
        try std.testing.expectEqual(case.apart, related == null);
    }
}

// Repro for https://github.com/roc-lang/roc/issues/14365: walking two types in
// step pairs each two of their components once, however many paths through the
// types reach them.
test "issue 14365: walking two types in step stays bounded by their shared graph nodes" {
    const allocator = std.testing.allocator;
    for ([_]usize{ 8, 12, 16 }) |count| {
        var test_program: TestProgram = undefined;
        try test_program.init(allocator, .program);
        defer test_program.deinit();
        const program = test_program.program;
        const store = &program.store;
        const a = try store.internName("A");
        const b = try store.internName("B");
        // Each root holds the one before it twice, `count` levels deep.
        const number = try store.primitive(.u8);
        const leaves = [_]TypeId{
            try store.variable(0),
            try store.variable(Program.placeholder_base),
            number,
            try store.intern(.{ .tag_union = .{ .tags = &.{.{ .name = a, .payloads = &.{} }}, .ext = null } }),
            try store.intern(.{ .tag_union = .{ .tags = &.{ .{ .name = a, .payloads = &.{} }, .{ .name = b, .payloads = &.{} } }, .ext = null } }),
        };
        var roots = leaves;
        for (&roots) |*root| {
            for (0..count) |_| root.* = try store.intern(.{ .tuple = &.{ root.*, root.* } });
        }
        const formal, const placeholder, const actual, const narrow, const wide = roots;

        const related = try program.relateVariablesPartial(allocator, &.{.{ formal, actual }}, 1);
        defer allocator.free(related);
        try std.testing.expectEqual(number, related[0].get().?);
        try std.testing.expectEqual(count, program.test_type_pairs);

        program.test_type_pairs = 0;
        var filled = [_]Related{.none};
        try std.testing.expect(try program.relatePlaceholders(&.{.{ placeholder, actual }}, .{}, &filled));
        try std.testing.expectEqual(number, filled[0].get().?);
        // The placeholder and its type are the last pair.
        try std.testing.expectEqual(count + 1, program.test_type_pairs);

        program.test_type_pairs = 0;
        try std.testing.expectEqual(Program.StorageDifference.rows, try program.storageDifference(narrow, wide));
        // The two rows themselves are the last pair.
        try std.testing.expectEqual(count + 1, program.test_type_pairs);
    }
}

// A variable at two positions keeps the type of the first, whichever other
// positions repeat a pair of types.
test "relating two types gives a variable the type of its first position" {
    const allocator = std.testing.allocator;
    var test_program: TestProgram = undefined;
    try test_program.init(allocator, .program);
    defer test_program.deinit();
    const program = test_program.program;
    const store = &program.store;
    const variable = try store.variable(0);
    const number = try store.primitive(.u8);
    const text = try store.primitive(.str);
    const list = try store.intern(.{ .list = variable });
    const numbers = try store.intern(.{ .list = number });
    const texts = try store.intern(.{ .list = text });
    const formal = try store.intern(.{ .tuple = &.{ list, list, list } });
    const actual = try store.intern(.{ .tuple = &.{ numbers, texts, numbers } });
    const related = try program.relateVariablesPartial(allocator, &.{.{ formal, actual }}, 1);
    defer allocator.free(related);
    try std.testing.expectEqual(number, related[0].get().?);
}
