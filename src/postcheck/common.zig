//! Shared input and small ids for the post-check pipeline.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const layout = @import("layout");
const lir_core = @import("lir_core");

const checked = check.CheckedModule;
const LIR = lir_core.LIR;
const LiteralDemand = @import("literal_demand.zig");

/// The most parameters a demand-shaped procedure can have (design.md
/// "Specialization By Demand"). ARC borrows every parameter holding a demand
/// hole, and it owns every parameter past the positions it tracks.
pub const max_demand_shaped_params = LIR.tracked_param_count;

/// Span into one of a post-check IR's flat side tables.
///
/// The three post-check IRs all address their side tables the same way, so the
/// type and the append that produces it live here rather than once per store.
pub fn Span(comptime _: type) type {
    return extern struct {
        start: u32,
        len: u32,

        pub fn empty() @This() {
            return .{ .start = 0, .len = 0 };
        }
    };
}

/// Append `values` to a flat side table and return the span addressing them.
/// `list` is any table exposing `len()` and `appendSlice(allocator, values)`.
pub fn appendSpan(
    comptime T: type,
    list: anytype,
    allocator: std.mem.Allocator,
    values: []const T,
) std.mem.Allocator.Error!Span(T) {
    const start: u32 = @intCast(list.len());
    try list.appendSlice(allocator, values);
    return .{ .start = start, .len = @intCast(values.len) };
}

/// `appendSpan` for a table whose spans are never empty. An empty span there
/// would read as "no children" at every consumer, which is a different shape
/// from the one the producer meant, so it fails as an invariant rather than
/// being stored.
pub fn appendNonemptySpan(
    comptime T: type,
    list: anytype,
    allocator: std.mem.Allocator,
    values: []const T,
    comptime message: []const u8,
) std.mem.Allocator.Error!Span(T) {
    if (values.len == 0) invariant(message);
    return try appendSpan(T, list, allocator, values);
}

/// Resource failure while converting checked module data toward LIR.
pub const LowerError = std.mem.Allocator.Error;

/// Crash message for reaching a declaration that has a type annotation and no
/// implementation. Checking reports this as a diagnostic and keeps the declared
/// type, so the program still compiles and crashes only if the declaration is
/// actually reached at runtime.
pub const unimplemented_declaration_crash = "declaration has no implementation";

/// Root module plus imported modules visible to post-check stages.
pub const CheckedModules = struct {
    root: checked.LoweringModuleView,
    imports: []const checked.ImportedModuleView = &.{},

    /// The module in this set whose key is `key`: the root, one of the
    /// root's relation modules, or an import. Null when the set does not
    /// hold it.
    pub fn moduleByKey(self: CheckedModules, key: checked.ModuleId) ?checked.ImportedModuleView {
        if (self.root.module.key.digest().eql(key)) return checked.importedView(self.root.module);
        for (self.root.relation_modules) |view| if (view.key.digest().eql(key)) return view;
        for (self.imports) |view| if (view.key.digest().eql(key)) return view;
        return null;
    }

    /// Demand the body index of every module of the set, which a consumer
    /// does before it reads any of their bodies.
    pub fn demandBodyIndexes(self: CheckedModules) std.mem.Allocator.Error!void {
        try self.root.module.bodies().demandIndex();
        for (self.root.relation_modules) |*view| try view.checked_bodies.demandIndex();
        for (self.imports) |*view| try view.checked_bodies.demandIndex();
    }
};

/// Dense id of one checked module inside a single lowering's module set; see
/// `LIR.LoweringModuleId`, whose domain this is. Every post-check IR carries
/// the same `lowering_modules` table and the same ids into it.
pub const LoweringModuleId = LIR.LoweringModuleId;

/// How the program's app fills its platform's requirements: the app module
/// whose values fill them, and the relation key naming that filling. Which
/// app procedure a platform requirement resolves to is not determined by the
/// platform's source or types, so a procedure whose code reaches one digests
/// the relation into its identity (`Lifted.Program.fnSourceDigest`).
pub const PlatformRequirementFilling = struct {
    app_module: [32]u8,
    relation: [32]u8,
};

/// The source literal a `literal_rejected` expression reports; see
/// `LIR.LiteralRejectionSite`.
pub const LiteralRejectionSite = LIR.LiteralRejectionSite;

/// The kind of literal a `literal_rejected` expression reports.
pub const LiteralRejectionKind = LIR.LiteralRejectionKind;

/// Program-local literal root index; see `LIR.LiteralRootId`.
pub const LiteralRootId = LIR.LiteralRootId;

/// The producer of one compile-time value; see `LIR.ComptimeProducer`.
pub const ComptimeProducer = LIR.ComptimeProducer;

/// Explicit roots requested from checked module data.
pub const RootRequests = struct {
    requests: []const checked.RootRequest = &.{},
    /// Exact owner of each request checked-type id. Empty means the root module.
    source_modules: []const checked.ModuleId = &.{},
    layout_requests: []const checked.CheckedTypeId = &.{},
    static_data_requests: []const StaticDataRequest = &.{},
    test_plan_metadata: []const RootTestPlanMetadata = &.{},
    /// The requests from this position on are discovery roots: runtime roots
    /// lowered only to register the literal roots they reach, which no
    /// consumer of the program runs (design.md "Demand-Driven Compile-Time
    /// Specialization"). Null when the program has none.
    discovery_start: ?usize = null,
    /// Which specializations can register a literal root; present exactly
    /// when `discovery_start` is.
    literal_demand: ?*const LiteralDemand.LiteralDemand = null,
};

/// Checked const data that must produce a runtime layout and callable entries.
pub const StaticDataRequest = struct {
    const_locator: checked.ConstLocator,
    node: ?checked.ConstNodeId = null,
    checked_type: checked.CheckedTypeId,
};

/// Program-local descriptor index, not a checked module/root identity.
pub const ComptimeValueRootId = enum(u32) { _ };

/// Stable identity of one compile-time value: the module that owns its
/// producer, and the producer. Representation identity belongs to the typed
/// expression that carries this reference.
pub const ComptimeValueRoot = struct {
    module: checked.ModuleId,
    root: ComptimeProducer,
    const_locator: ?checked.ConstLocator,
};

/// Producer-owned storage requirements; only target lowering applies string ABI size.
pub const StaticDataStorage = union(enum(u8)) {
    aggregate,
    string_backing: u64,

    pub fn needsTargetStorage(self: StaticDataStorage, target_usize: base.target.TargetUsize) bool {
        return switch (self) {
            .aggregate => true,
            .string_backing => |bytes| bytes >= target_usize.size() * 3,
        };
    }
};

/// Stage-local readonly static-data value id.
pub const StaticDataId = enum(u32) { _ };

/// Optional command-level test-plan metadata for a checked root request.
pub const RootTestPlanMetadata = struct {
    /// Position in the execution subset (offset when CTFE prefixes its roots).
    request_index: u32,
    /// Original source root order; never renumbered by cache admission.
    root_order: u32,
    /// Slot in the complete reporting plan, including cached results.
    result_index: u32,
    /// Original source module index, independent of execution partitions.
    module_index: u32,
    /// Original root index within its source module.
    root_index: u32,
};

/// Return the command-level test-plan metadata for the checked root request at
/// `request_index`, whose root order is `root_order`.
pub fn testPlanMetadataForRoot(
    roots: RootRequests,
    root_order: u32,
    request_index: usize,
) ?lir_core.RootMetadata.RootMetadata.TestPlanMetadata {
    for (roots.test_plan_metadata) |metadata| {
        if (metadata.request_index != request_index) continue;
        std.debug.assert(metadata.root_order == root_order);
        return .{
            .result_index = metadata.result_index,
            .module_index = metadata.module_index,
            .root_index = metadata.root_index,
        };
    }
    return null;
}

/// Target settings carried through post-check lowering.
pub const Target = struct {
    target_usize: base.target.TargetUsize = base.target.TargetUsize.native,
    checked_module_state: CheckedModuleState = .complete,
};

/// Whether checking is complete or running compile-time finalization.
pub const CheckedModuleState = enum {
    complete,
    checking_finalization,
};

/// Stage-local symbol id for generated locals and procedures.
pub const Symbol = enum(u32) { _ };
/// Stage-local compile-time constant node id.
pub const ConstNodeId = enum(u32) { _ };
/// Stage-local finite callable set id.
pub const FnSetId = enum(u32) { _ };
/// Stage-local erased callable entry set id.
pub const ErasedFnsId = enum(u32) { _ };
/// `Bool` is the builtin tag union `[False, True]`, and a tag union numbers its
/// tags in `Ident.textOrder` of their names. Each Bool tag's discriminant is
/// therefore the number of Bool tags ordered before it.
pub const bool_false_discriminant: u32 = @intFromBool(base.Ident.textLessThan("True", "False"));
/// See `bool_false_discriminant`.
pub const bool_true_discriminant: u32 = @intFromBool(base.Ident.textLessThan("False", "True"));

/// The discriminant a `Bool` value is represented by.
pub fn boolDiscriminant(value: bool) u32 {
    return if (value) bool_true_discriminant else bool_false_discriminant;
}

/// The discriminant of the `Bool` tag named `tag_name`, or null when Bool has
/// no such tag.
pub fn boolTagDiscriminant(tag_name: []const u8) ?u32 {
    if (std.mem.eql(u8, tag_name, "False")) return bool_false_discriminant;
    if (std.mem.eql(u8, tag_name, "True")) return bool_true_discriminant;
    return null;
}

/// The storage layout of a primitive. This is the single source of truth
/// shared by every post-check layout producer; call it rather than writing a
/// second switch over `CheckedPrimitive`.
pub fn primitiveLayout(primitive: checked.CheckedPrimitive) layout.Idx {
    return switch (primitive) {
        .bool => .bool,
        .str => .str,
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
    };
}

/// The inspection operation for a primitive type.
pub const PrimitiveInspectLowering = union(enum) {
    low_level: LIR.LowLevel,
    builtin_method,
    bool_tag_union,
};

/// Inspection behavior is independent of primitive storage representation.
/// Both lowering strategies, including pre-freeze method preparation, consume
/// this exhaustive classification. SIMD uses its checked `to_inspect` body;
/// scalar inspection needs no method lookup.
pub fn primitiveInspectLowering(primitive: checked.CheckedPrimitive) PrimitiveInspectLowering {
    return switch (primitive) {
        .str => .{ .low_level = .str_inspect },
        .u8 => .{ .low_level = .u8_to_str },
        .i8 => .{ .low_level = .i8_to_str },
        .u16 => .{ .low_level = .u16_to_str },
        .i16 => .{ .low_level = .i16_to_str },
        .u32 => .{ .low_level = .u32_to_str },
        .i32 => .{ .low_level = .i32_to_str },
        .u64 => .{ .low_level = .u64_to_str },
        .i64 => .{ .low_level = .i64_to_str },
        .u128 => .{ .low_level = .u128_to_str },
        .i128 => .{ .low_level = .i128_to_str },
        .f32 => .{ .low_level = .f32_to_str },
        .f64 => .{ .low_level = .f64_to_str },
        .dec => .{ .low_level = .dec_to_str },
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .builtin_method,
        .bool => .bool_tag_union,
    };
}

/// The `Builtin.Hasher.write_*` low-level op that feeds a primitive scalar into
/// a Hasher. Aggregate types are decomposed before direct hash lowering, so only
/// primitive leaves ever reach this table. This is the single source of truth
/// shared by every post-check hash lowering; call it rather than writing a
/// second switch over `CheckedPrimitive`.
pub fn hasherWriteOp(primitive: checked.CheckedPrimitive) LIR.LowLevel {
    return switch (primitive) {
        .bool => .hasher_write_bool,
        .str => .hasher_write_str,
        .u8 => .hasher_write_u8,
        .i8 => .hasher_write_i8,
        .u16 => .hasher_write_u16,
        .i16 => .hasher_write_i16,
        .u32 => .hasher_write_u32,
        .i32 => .hasher_write_i32,
        .u64 => .hasher_write_u64,
        .i64 => .hasher_write_i64,
        .u128 => .hasher_write_u128,
        .i128 => .hasher_write_i128,
        .f32 => .hasher_write_f32,
        .f64 => .hasher_write_f64,
        .dec => .hasher_write_dec,
        .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => .hasher_write_u128,
    };
}

/// Panic in debug builds for a violated post-check invariant.
pub fn invariant(comptime message: []const u8) noreturn {
    if (@import("builtin").mode == .debug) {
        base.invariant("postcheck invariant violated: {s}", .{message});
    }
    unreachable; // callers only report compiler invariants, which design.md makes unreachable outside debug builds
}

/// `invariant` with runtime context formatted into the panic message.
pub fn invariantFmt(comptime fmt: []const u8, args: anytype) noreturn {
    if (@import("builtin").mode == .debug) {
        base.invariant("postcheck invariant violated: " ++ fmt, args);
    }
    unreachable; // callers only report compiler invariants, which design.md makes unreachable outside debug builds
}

/// Stop the build with a compiler-bug message in every build mode.
///
/// `invariant` compiles to `unreachable` outside debug builds, which is the
/// right cost for a consistency check whose violation cannot change the code
/// a release build emits. A violated host ABI contract is the other kind: the
/// extern would be emitted at a layout the host was never compiled against and
/// the host's return value would be misread at runtime, with no diagnostic and
/// no crash. That check has to hold in release builds too, so this one reports
/// and aborts instead of becoming undefined behavior.
pub fn compilerBug(message: []const u8) noreturn {
    base.invariant("compiler bug: {s}", .{message});
}

/// Monotonic symbol id generator for post-check stages.
pub const SymbolGen = struct {
    next: u32 = 0,

    pub fn fresh(self: *SymbolGen) Symbol {
        const symbol: Symbol = @fromBackingInt(@intCast(self.next));
        self.next += 1;
        return symbol;
    }
};

test "common declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "Bool discriminants are the positions of its tags in canonical tag order" {
    var tags = [_][]const u8{ "True", "False" };
    std.mem.sort([]const u8, &tags, {}, struct {
        fn lessThan(_: void, lhs: []const u8, rhs: []const u8) bool {
            return base.Ident.textLessThan(lhs, rhs);
        }
    }.lessThan);
    for (tags, 0..) |tag, position| {
        try std.testing.expectEqual(@as(?u32, @intCast(position)), boolTagDiscriminant(tag));
    }
    try std.testing.expectEqual(boolTagDiscriminant("True").?, boolDiscriminant(true));
    try std.testing.expectEqual(boolTagDiscriminant("False").?, boolDiscriminant(false));
    try std.testing.expectEqual(@as(?u32, null), boolTagDiscriminant("Maybe"));
}

test "string storage metadata applies the target threshold only at layout lowering" {
    const twelve: StaticDataStorage = .{ .string_backing = 12 };
    const twenty_three: StaticDataStorage = .{ .string_backing = 23 };
    const twenty_four: StaticDataStorage = .{ .string_backing = 24 };
    try std.testing.expect(twelve.needsTargetStorage(.u32));
    try std.testing.expect(!twelve.needsTargetStorage(.u64));
    try std.testing.expect(twenty_three.needsTargetStorage(.u32));
    try std.testing.expect(!twenty_three.needsTargetStorage(.u64));
    try std.testing.expect(twenty_four.needsTargetStorage(.u32));
    try std.testing.expect(twenty_four.needsTargetStorage(.u64));
}

test "test metadata uses explicit union request positions across equal root orders" {
    const root_order: u32 = 0;
    const roots: RootRequests = .{ .test_plan_metadata = &.{
        .{ .request_index = 2, .root_order = 0, .result_index = 11, .module_index = 4, .root_index = 3 },
        .{ .request_index = 3, .root_order = 0, .result_index = 29, .module_index = 7, .root_index = 5 },
    } };
    try std.testing.expect(testPlanMetadataForRoot(roots, root_order, 0) == null);
    try std.testing.expectEqual(@as(u32, 4), testPlanMetadataForRoot(roots, root_order, 2).?.module_index);
    try std.testing.expectEqual(@as(u32, 7), testPlanMetadataForRoot(roots, root_order, 3).?.module_index);
    try std.testing.expectEqual(@as(u32, 11), testPlanMetadataForRoot(roots, root_order, 2).?.result_index);
    try std.testing.expectEqual(@as(u32, 29), testPlanMetadataForRoot(roots, root_order, 3).?.result_index);
    try std.testing.expectEqual(@as(u32, 5), testPlanMetadataForRoot(roots, root_order, 3).?.root_index);
}

/// Test scaffolding: a checked-module set whose only module declares
/// nothing. Tests that drive a post-check stage without source code take
/// their checked-module inputs from it, so every input they hand the stage
/// is fully defined. It is initialized in place because its artifact points
/// at its own module environment.
pub const EmptyCheckedModulesForTest = struct {
    env: can.ModuleEnv,
    artifact: checked.CheckedModuleArtifact,

    pub fn init(self: *EmptyCheckedModulesForTest, allocator: std.mem.Allocator) std.mem.Allocator.Error!void {
        self.env = try can.ModuleEnv.init(allocator, "");
        errdefer self.env.deinit();
        self.artifact = try checked.emptyArtifactForTest(allocator, &self.env, 0);
    }

    pub fn deinit(self: *EmptyCheckedModulesForTest, allocator: std.mem.Allocator) void {
        self.artifact.deinitRetainingModuleEnv(allocator);
        self.env.deinit();
    }

    pub fn modules(self: *const EmptyCheckedModulesForTest) CheckedModules {
        return .{ .root = .{ .module = &self.artifact, .roots = &self.artifact.root_requests } };
    }

    pub fn view(self: *const EmptyCheckedModulesForTest) checked.ImportedModuleView {
        return checked.importedView(&self.artifact);
    }
};

test "empty checked-module test set exposes its one module as the root" {
    var empty: EmptyCheckedModulesForTest = undefined;
    try empty.init(std.testing.allocator);
    defer empty.deinit(std.testing.allocator);
    const modules = empty.modules();
    try std.testing.expect(modules.moduleByKey(empty.view().key.digest()) != null);
    try std.testing.expectEqual(@as(usize, 0), modules.imports.len);
}

/// A checked compile-time root, named by its module's identity bytes.
pub const ComptimeRootRead = extern struct {
    module: [32]u8,
    root: u32,
};
